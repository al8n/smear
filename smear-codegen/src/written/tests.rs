use smear_compiler::graphqlx::{
  Analysis, Def, DefId, Member, MemberId, Model, Namespace, TypeExpr,
};
use syn::parse_quote;
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel, VariantModel};

use super::{MemberState, Written};
use crate::{
  Base, CodegenOptions, Derives, DiagnosticKind, GenCx, Generated, Generator, HeldType,
  InterfaceOptions, Item, ItemBody, Items, Place, Plan, Plugin, PluginCx, Position, Run, RustType,
  TypeInfo, VariantOf,
  options::printed,
  test_support::{analyze_all, record_with, stating},
};

/// A schema of which two trees hold some things alike.
const SCHEMA: &str = "enum Color { RED GREEN }\n\
  type Range { min: Int!  max: Int! }\n\
  type Author { id: ID!  posts: [Post!]! }\n\
  type Post { id: ID! @rust(name: \"key\")  author: Author!  color: Color!  range: Range!  \
  related: [Post!] }\n\
  type Links { posts: [Post!]! }\n\
  input PostFilter { color: Color = RED }\n\
  input Paint { c: Color = GREEN }\n";

fn one(text: &str) -> Analysis {
  let text = format!("use ^::codegen::rust\n{text}");
  analyze_all(&[("app", &text)])
}

fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"))
}

/// The member `path` names: `Owner.member`.
fn member(model: &Model, path: &str) -> MemberId {
  let (owner, name) = path.split_once('.').expect("`Owner.member`");
  let owner = model.def(def(model, owner));
  owner
    .fields()
    .into_iter()
    .chain(owner.input_fields())
    .chain(owner.enum_values())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no member `{path}`"))
}

/// The base, but for its hooks: what a function makes of each field, of each enum value, of each
/// position's type and of the items of each definition.
struct Owner {
  options: CodegenOptions,
  field: fn(Member<'_>, FieldModel) -> Option<FieldModel>,
  value: fn(Member<'_>, VariantModel) -> Option<VariantModel>,
  rust_type: fn(&Position<'_>, &mut RustType),
  items: fn(Def<'_>, &mut Items),
}

impl Owner {
  fn new() -> Self {
    Self {
      options: stating(&[]),
      field: |_, field| Some(field),
      value: |_, variant| Some(variant),
      rust_type: |_, _| {},
      items: |_, _| {},
    }
  }
}

impl Generator for Owner {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_object(self, def);
    (self.items)(def, &mut items);
    items
  }

  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_enum(self, def);
    (self.items)(def, &mut items);
    items
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    let model = cx.default_field(self, owner, field)?;
    (self.field)(field, model)
  }

  fn enum_value(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    let model = cx.default_enum_value(self, owner, value)?;
    (self.value)(value, model)
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let judged = match &at {
      Position::Member(member) => Position::Member(*member),
      _ => return cx.default_rust_type(self, at),
    };
    let mut ty = cx.default_rust_type(self, at)?;
    (self.rust_type)(&judged, &mut ty);
    Some(ty)
  }

  /// What a plan may hold an `Author` as.
  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "Author" {
      return Items::new();
    }
    Items::new().with(Item::syn(
      def.location(),
      parse_quote! {
        #[derive(Debug, Clone, Copy)]
        pub struct AuthorRef(pub u64);
      },
    ))
  }
}

/// The run of `owner` over `analysis`, by a plan that says the tree is at `crate::<root>`, as `plan`
/// completes it.
fn run<'a>(
  analysis: &'a Analysis,
  owner: &dyn Generator<Options = CodegenOptions>,
  root: &str,
  plan: impl FnOnce(&mut Plan<'a>),
) -> Generated<'a> {
  let mut made = Plan::new(analysis);
  let root = quote::format_ident!("{root}");
  made.at(parse_quote!(crate::#root));
  plan(&mut made);
  record_with(owner, Run::new(owner).with_plan(made), analysis)
}

/// What `generated` wrote, with nothing reported.
fn written<'a>(generated: &Generated<'a>) -> Written<'a> {
  let reports = generated.output().diagnostics();
  assert!(reports.is_empty(), "{reports:#?}");
  generated.written().expect("a record").clone()
}

/// The file of `generated`, with no white space, which was written with nothing reported.
fn file(generated: &Generated<'_>) -> String {
  written(generated);
  let file = generated.output().file().expect("a file");
  file.chars().filter(|char| !char.is_whitespace()).collect()
}

/// Asserts that `generated` was refused with one `model-error` whose text holds each of `parts`, and
/// answers where it starts.
fn refused(generated: &Generated<'_>, parts: &[&str]) -> Option<usize> {
  assert!(generated.written().is_none(), "{parts:?}");
  let reports = generated.output().diagnostics();
  let [report] = reports.iter().collect::<Vec<_>>()[..] else {
    panic!("{parts:?}: not one report: {reports:#?}");
  };
  assert_eq!(report.code(), DiagnosticKind::ModelError.code(), "{report}");
  let text = format!("{report} {}", report.help().unwrap_or_default());
  for part in parts {
    assert!(text.contains(part), "no `{part}`: {text}");
  }
  report.primary().span().map(|span| span.start())
}

/// The state and the name of the member `path` in `record`.
fn state(record: &Written<'_>, model: &Model, path: &str) -> (MemberState, Option<String>) {
  let id = member(model, path);
  let item = record.def(model.member(id).owner()).expect("an item");
  let mut members = item.members().iter();
  let found = members.find(|found| found.id() == id).expect("the member");
  (found.state(), found.name().map(|name| name.to_string()))
}

fn path(record: &Written<'_>, model: &Model, name: &str) -> String {
  let item = record.def(def(model, name)).expect("an item");
  printed(&item.path(), "a path").replace(' ', "")
}

/// The plan of the first run, as the tree `rows` of the fixture has one.
fn rows(plan: &mut Plan<'_>, model: &Model) {
  plan
    .skip(def(model, "Paint"))
    .leave_out(member(model, "Author.posts"))
    .leave_out(member(model, "Post.related"))
    .leave_out(member(model, "Links.posts"))
    .hold_as(
      def(model, "Author"),
      HeldType::beside(parse_quote!(AuthorRef)).with_info(TypeInfo::new().with_copy(true)),
    );
}

#[test]
fn a_record_keeps_how_another_crates_item_reads_a_parameter() {
  let ops = "enum Unit { S @deprecated  MS }\ninput Pair<T> { a: T!  b: T }\n";
  let owner = Owner {
    options: stating(&[("ops", "::ops_items")]),
    ..Owner::new()
  };
  // An argument that `Pair` takes from no other tree; and a deprecated value of its own crate's enum.
  let refused = "input Filter { p: ^::ops::Pair<String> }\n";
  let named = "input Filter { u: ^::ops::Unit = S }\n";
  for app in [refused, named] {
    let analysis = analyze_all(&[("app", app), ("ops", ops)]);
    let model = analysis.model();
    let filter = def(model, "Filter");
    let first = run(&analysis, &owner, "rows", |plan| {
      plan.skip(filter);
    });
    let first = written(&first);
    let second = run(&analysis, &owner, "api", |plan| {
      for item in first.defs() {
        plan.find_in(item.id(), &first);
      }
    });
    if app == named {
      let alone = run(&analysis, &owner, "api", |_| {});
      let text = file(&second);
      assert_eq!(text, file(&alone));
      assert!(text.contains("#[allow(deprecated)]"), "{text}");
      continue;
    }
    let reports = second.output().diagnostics();
    let [report] = reports.iter().collect::<Vec<_>>()[..] else {
      panic!("not one report: {reports:#?}");
    };
    assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
    assert_eq!(
      report.primary().span().map(|span| span.start()),
      app.find("String")
    );
  }
}

#[test]
fn an_item_found_twice_is_where_its_own_run_was() {
  let analysis = one("type A { n: Int }\ntype Q { a: A }\n");
  let a = def(analysis.model(), "A");
  let owner = Owner::new();
  let first = written(&run(&analysis, &owner, "rows", |_| {}));
  // This one is not told where its tree is, and says of `A` what the first does.
  let mut plan = Plan::new(&analysis);
  plan.find_in(a, &first);
  let middle = record_with(&owner, Run::new(&owner).with_plan(plan), &analysis);
  let middle = written(&middle);
  let last = file(&run(&analysis, &owner, "api", |plan| {
    plan.find_in(a, &middle);
  }));
  assert!(last.contains("crate::rows::app::A"), "{last}");
}

#[test]
fn a_record_says_what_became_of_each_member() {
  use MemberState::{Held, HeldAs, LeftOut};
  let analysis = one(SCHEMA);
  let model = analysis.model();
  let owner = Owner::new();
  let record = written(&run(&analysis, &owner, "rows", |plan| rows(plan, model)));
  let named = |name: &str| Some(String::from(name));
  for (path, expected) in [
    // A name of `@rust(name:)` is the item's.
    ("Post.id", (Held, named("key"))),
    ("Post.author", (HeldAs, named("author"))),
    ("Post.color", (Held, named("color"))),
    ("Post.related", (LeftOut, None)),
    ("Color.RED", (Held, named("Red"))),
  ] {
    assert_eq!(state(&record, model, path), expected, "{path}");
  }
  assert!(record.def(def(model, "Paint")).is_none());

  // Read off the items, and not off the plan: a hook drops one field and renames another.
  let hooked = Owner {
    field: |member, field| match member.name() {
      "min" => None,
      "max" => Some(field.with_ident(FieldIdent::Named(parse_quote!(most)))),
      _ => Some(field),
    },
    ..Owner::new()
  };
  let record = written(&run(&analysis, &hooked, "rows", |plan| rows(plan, model)));
  for path in ["Range.min", "Range.max"] {
    assert_eq!(state(&record, model, path), (LeftOut, None), "{path}");
  }
}

#[test]
fn a_record_names_an_item_from_anywhere_once_its_tree_is_placed() {
  let analysis = one(&format!("{SCHEMA}union Any = Post | Links\n"));
  let model = analysis.model();
  let owner = Owner::new();
  let record = written(&run(&analysis, &owner, "rows", |_| {}));
  assert_eq!(path(&record, model, "Post"), "crate::rows::app::Post");
  assert_eq!(path(&record, model, "Any"), "crate::rows::app::Any");
  let ids: Vec<DefId> = record.defs().map(|item| item.id()).collect();
  assert!(ids.is_sorted() && ids.len() >= 8, "{ids:?}");

  let unplaced = Run::new(&owner).with_plan(Plan::new(&analysis));
  let record = written(&record_with(&owner, unplaced, &analysis));
  assert_eq!(path(&record, model, "Post"), "app::Post");
  assert_eq!(
    record.def(def(model, "Post")).map(|item| item.place()),
    Some(Place::Here)
  );
}

#[test]
fn an_interface_is_recorded_by_its_trait() {
  let analysis =
    one("interface Mark @marker\ninterface Node { id: ID! }\ntype A implements Node { id: ID! }\n");
  let model = analysis.model();
  let record = written(&run(&analysis, &Owner::new(), "rows", |_| {}));
  for (name, members) in [("Mark", 0), ("Node", 1)] {
    let item = record.def(def(model, name)).expect("a trait");
    assert_eq!(item.members().len(), members);
    assert_eq!(
      path(&record, model, name),
      format!("crate::rows::app::{name}")
    );
  }
}

#[test]
fn two_records_meet_at_the_member() {
  let analysis = one(SCHEMA);
  let model = analysis.model();
  let owner = Owner::new();
  let rows_record = written(&run(&analysis, &owner, "rows", |plan| rows(plan, model)));
  let api = written(&run(&analysis, &Owner::new(), "api", |_| {}));
  let names = [&rows_record, &api].map(|record| state(record, model, "Post.author"));
  assert_eq!(names[0], (MemberState::HeldAs, Some("author".into())));
  assert_eq!(names[1], (MemberState::Held, Some("author".into())));
}

#[test]
fn the_next_run_takes_the_record_in() {
  let analysis = one(SCHEMA);
  let model = analysis.model();
  let owner = Owner::new();
  let first = written(&run(&analysis, &owner, "rows", |plan| rows(plan, model)));
  let found = ["Color", "Range", "PostFilter"];
  let second = run(&analysis, &owner, "api", |plan| {
    for name in found {
      plan.find_in(def(model, name), &first);
    }
  });
  let text = file(&second);
  for name in found {
    assert!(!text.contains(&format!("struct{name}{{")), "{text}");
    assert!(!text.contains(&format!("enum{name}{{")), "{text}");
  }
  assert!(text.contains("color:crate::rows::app::Color"), "{text}");
  assert!(
    text.contains("::core::option::Option::Some(crate::rows::app::Color::Green)"),
    "{text}"
  );
  let record = written(&second);
  let color = record.def(def(model, "Color")).expect("an item");
  assert_eq!(color.place(), Place::OtherTree);
  assert_eq!(path(&record, model, "Color"), "crate::rows::app::Color");
}

/// The two runs have one schema, and two owners. What the second run reads of an item that it finds is
/// what the first one's hooks made of it, which the schema does not say.
#[test]
fn a_found_item_is_what_the_hooks_of_its_run_made_it() {
  let analysis = one(
    "enum Color { RED }\n\
     type Range { min: Int!  max: Int! }\n\
     type Post { color: Color!  range: Range! }\n",
  );
  let model = analysis.model();
  let changed = Owner {
    // `Range.min` is an `i64` there, and `Color` is not `Copy`.
    rust_type: |at, ty| {
      if matches!(at, Position::Member(member) if member.name() == "min") {
        ty.set_ty(parse_quote!(::core::primitive::i64));
      }
    },
    items: |def, items| {
      for item in items.iter_mut() {
        if let ItemBody::Model(ItemModel::Enum(item)) = item.body_mut()
          && def.name() == "Color"
        {
          let kept: Vec<_> = item
            .derives()
            .iter()
            .filter(|derive| !derive.is_ident("Copy"))
            .cloned()
            .collect();
          item.set_derives(kept);
        }
      }
    },
    ..Owner::new()
  };
  let first = run(&analysis, &changed, "rows", |_| {});
  let text = file(&first);
  assert!(text.contains("min:::core::primitive::i64"), "{text}");
  let record = written(&first);

  let plain = Owner::new();
  // The second run's options would derive `Copy`: alone, it lends its own `Color` by copy.
  let own = file(&run(&analysis, &plain, "api", |_| {}));
  assert!(own.contains("fncolor(&self,)->super::app::Color{"), "{own}");
  let second = file(&run(&analysis, &plain, "api", |plan| {
    plan
      .find_in(def(model, "Color"), &record)
      .find_in(def(model, "Range"), &record);
  }));
  assert!(
    second.contains("fncolor(&self,)->&crate::rows::app::Color{"),
    "{second}"
  );
  assert!(!second.contains("i64"), "{second}");

  // With `Debug` dropped from the found struct, no struct of the second run could derive it.
  let undebugged = Owner {
    items: |def, items| {
      for item in items.iter_mut() {
        if let ItemBody::Model(ItemModel::Struct(item)) = item.body_mut()
          && def.name() == "Range"
        {
          let kept: Vec<_> = item
            .derives()
            .iter()
            .filter(|derive| !derive.is_ident("Debug"))
            .cloned()
            .collect();
          item.set_derives(kept);
        }
      }
    },
    ..Owner::new()
  };
  let first = run(&analysis, &undebugged, "rows", |plan| {
    plan
      .leave_out(member(model, "Post.range"))
      .leave_out(member(model, "Post.color"));
  });
  let record = written(&first);
  let parts = [
    "`Range` is found at `crate::rows::app::Range`, which does not derive `Debug`",
    "`HeldType::new`",
  ];
  let second = run(&analysis, &plain, "api", |plan| {
    plan.find_in(def(model, "Range"), &record);
  });
  refused(&second, &parts);
  // A run that derives less finds it.
  let quiet = Owner {
    options: stating(&[]).with_derives(
      Derives::new()
        .with_structs([parse_quote!(Clone)])
        .with_value_enums([parse_quote!(Clone)]),
    ),
    ..Owner::new()
  };
  file(&run(&analysis, &quiet, "api", |plan| {
    plan.find_in(def(model, "Range"), &record);
  }));
}

#[test]
fn a_found_generic_item_keeps_the_form_it_was_written_in() {
  let analysis = one("type P<T> { a: T!  b: T }\ntype Q { p: P<Int> }\n");
  let model = analysis.model();
  let owner = Owner::new();
  let left = member(model, "P.b");
  // With `b` the parameter is read both ways; without it, only as `T!`.
  let first = run(&analysis, &owner, "rows", |plan| {
    plan.leave_out(left);
  });
  let record = written(&first);
  let second = file(&run(&analysis, &owner, "api", |plan| {
    plan.leave_out(left).find_in(def(model, "P"), &record);
  }));
  assert!(
    second.contains("p:::core::option::Option<crate::rows::app::P<::core::primitive::i32>>"),
    "{second}"
  );

  // One that carries the bound of its own tree takes no argument from this one.
  let record = written(&run(&analysis, &owner, "rows", |_| {}));
  let second = run(&analysis, &owner, "api", |plan| {
    plan.find_in(def(model, "P"), &record);
  });
  let reports: Vec<_> = second
    .output()
    .diagnostics()
    .iter()
    .map(Diagnose::code)
    .collect();
  assert_eq!(reports, [DiagnosticKind::Unsupported.code()]);
}

#[test]
fn a_found_item_has_one_shape_or_is_refused() {
  let analysis = one(
    "type Author { id: ID! }\n\
     scalar Money @extern(lang: \"rust\", type: \"u64\")\n\
     type Card { owner: Author!  price: Money!  notes: String }\n",
  );
  let model = analysis.model();
  let owner = Owner::new();
  let (author, card, money) = (
    def(model, "Author"),
    def(model, "Card"),
    def(model, "Money"),
  );
  let beside = || HeldType::beside(parse_quote!(AuthorRef));
  let record = written(&run(&analysis, &owner, "rows", |plan| {
    plan.hold_as(author, beside());
  }));
  let find = |more: &dyn Fn(&mut Plan<'_>)| {
    let mut plan = Plan::new(&analysis);
    plan.find_in(card, &record);
    more(&mut plan);
    record_with(&owner, Run::new(&owner).with_plan(plan), &analysis)
  };
  let shape = [
    "`Card` is found at `crate::rows::app::Card`, and `Author`, which it names",
    "find or hold `Author` as that run did",
  ];
  // This run writes its own `Author`; it has none; it holds one of its own beside.
  refused(&find(&|_| {}), &shape);
  refused(
    &find(&|plan| {
      plan.skip(author);
    }),
    &shape,
  );
  refused(
    &find(&|plan| {
      plan.hold_as(author, beside());
    }),
    &shape,
  );
  // A scalar that the two hold as two types.
  let held = || HeldType::new(parse_quote!(crate::rows::app::AuthorRef));
  refused(
    &find(&|plan| {
      plan
        .hold_as(author, held())
        .hold_as(money, HeldType::new(parse_quote!(crate::Cents)));
    }),
    &["and `Money`, which it names"],
  );
  file(&find(&|plan| {
    plan.hold_as(author, held());
  }));
}

#[test]
fn a_found_item_has_the_same_members_or_is_refused() {
  let text = "enum Color { RED GREEN }\ntype Card { id: ID!  notes: String }\n";
  let analysis = one(text);
  let model = analysis.model();
  let (card, color) = (def(model, "Card"), def(model, "Color"));
  let notes = member(model, "Card.notes");
  let plain = Owner::new();
  let drops = Owner {
    field: |member, field| (member.name() != "notes").then_some(field),
    value: |member, variant| match member.name() {
      "GREEN" => None,
      _ => Some(variant),
    },
    ..Owner::new()
  };
  let by_plan = written(&run(&analysis, &plain, "rows", |plan| {
    plan.leave_out(notes);
  }));
  let by_hook = written(&run(&analysis, &drops, "rows", |_| {}));
  let at = |name: &str| model_start(&analysis, member(model, name));
  for record in [&by_plan, &by_hook] {
    let second = run(&analysis, &plain, "api", |plan| {
      plan.find_in(card, record);
    });
    let parts = [
      "does not have `notes`, and this run's plan does not leave it out",
      "leave it out here too",
    ];
    assert_eq!(refused(&second, &parts), at("Card.notes"));
    file(&run(&analysis, &plain, "api", |plan| {
      plan.leave_out(notes).find_in(card, record);
    }));
  }
  // The reverse: the found item has what this run leaves out.
  let whole = written(&run(&analysis, &plain, "rows", |_| {}));
  let second = run(&analysis, &plain, "api", |plan| {
    plan.leave_out(notes).find_in(card, &whole);
  });
  refused(&second, &["has `notes`, and this run's plan leaves it out"]);

  let renames = Owner {
    value: |member, variant| {
      Some(if member.name() == "GREEN" {
        variant.with_ident(quote::format_ident!("Lime"))
      } else {
        variant
      })
    },
    ..Owner::new()
  };
  let renamed = written(&run(&analysis, &renames, "rows", |_| {}));
  for record in [&by_hook, &renamed] {
    let second = run(&analysis, &plain, "api", |plan| {
      plan.find_in(color, record);
    });
    let parts = [
      "does not have `GREEN`",
      "let this run write its own `Color`",
    ];
    assert_eq!(refused(&second, &parts), at("Color.GREEN"));
  }
}

/// Where `member` starts in its source.
fn model_start(analysis: &Analysis, member: MemberId) -> Option<usize> {
  let at = analysis.model().member(member).location();
  at.span().map(|span| span.start())
}

#[test]
fn a_record_that_cannot_be_used_is_refused() {
  let text = "enum Color { RED }\ninterface Node { id: ID! }\n\
              type A implements Node { id: ID! }\n";
  let (analysis, other) = (one(text), one(text));
  let model = analysis.model();
  let owner = Owner::new();
  let color = def(model, "Color");
  let find = |record: &Written<'_>, def: DefId| {
    let mut plan = Plan::new(&analysis);
    plan.find_in(def, record);
    record_with(&owner, Run::new(&owner).with_plan(plan), &analysis).into_output()
  };
  let says = |output: &crate::Output, part: &str| {
    assert!(output.file().is_none());
    let reports = output.diagnostics();
    assert!(
      reports
        .iter()
        .any(|report| report.to_string().contains(part)
          && report.code() == DiagnosticKind::ModelError.code()),
      "no `{part}`: {reports:#?}"
    );
  };

  let theirs = written(&run(&other, &owner, "rows", |_| {}));
  says(&find(&theirs, color), "over another analysis");

  let unplaced = Run::new(&owner).with_plan(Plan::new(&analysis));
  let unplaced = written(&record_with(&owner, unplaced, &analysis));
  says(
    &find(&unplaced, color),
    "the run that wrote `Color` was not told where its tree is",
  );

  let without = written(&run(&analysis, &owner, "rows", |plan| {
    plan.skip(color);
  }));
  says(&find(&without, color), "that run wrote no item for `Color`");

  let whole = written(&run(&analysis, &owner, "rows", |_| {}));
  says(
    &find(&whole, def(model, "Node")),
    "and `A`, which implements it, is not found there",
  );
}

#[test]
fn a_found_object_has_no_impl_of_this_trees_interfaces() {
  let analysis = one(
    "interface Node { id: ID! }\ninterface Named { id: ID! }\n\
     type A implements Node & Named { id: ID! }\ntype B { a: A!  b: A! }\n",
  );
  let model = analysis.model();
  let owner = Owner::new();
  let record = written(&run(&analysis, &owner, "rows", |_| {}));
  let second = run(&analysis, &owner, "api", |plan| {
    plan.find_in(def(model, "A"), &record);
  });
  let file_of = second.output().file().expect("a file");
  assert!(!file_of.contains("for crate::rows::app::A"), "{file_of}");
  // An impl of this tree's trait could not read the found object's fields.
  let reports: Vec<String> = second
    .output()
    .diagnostics()
    .iter()
    .map(|report| {
      assert_eq!(report.code(), DiagnosticKind::LeftOut.code(), "{report}");
      format!("{report} {}", report.help().unwrap_or_default())
    })
    .collect();
  assert_eq!(second.output().warning_count(), 2);
  for (report, name) in reports.iter().zip(["Node", "Named"]) {
    assert!(
      report.contains(&format!(
        "`A` does not implement `{name}` in this tree: its item is at `crate::rows::app::A`"
      )) && report.contains(&format!("skip `{name}` in this run's plan")),
      "{report}"
    );
  }
  file(&run(&analysis, &owner, "api", |plan| {
    plan
      .skip(def(model, "Node"))
      .skip(def(model, "Named"))
      .find_in(def(model, "A"), &record);
  }));
}

#[test]
fn a_marker_of_each_tree_is_for_a_found_item_too() {
  let analysis = one("interface Mark @marker\ntype A implements Mark { a: Int }\n");
  let model = analysis.model();
  let owner = Owner::new();
  let record = written(&run(&analysis, &owner, "rows", |_| {}));
  let text = file(&run(&analysis, &owner, "api", |plan| {
    plan.find_in(def(model, "A"), &record);
  }));
  assert!(
    text.contains("implsuper::app::Markforcrate::rows::app::A{}"),
    "{text}"
  );
}

#[test]
fn a_found_union_is_judged_by_what_its_members_name() {
  let analysis = one("type User { a: Int }\nunion Any = User\ntype Q { any: Any }\n");
  let model = analysis.model();
  let owner = Owner::new();
  let record = written(&run(&analysis, &owner, "rows", |_| {}));
  let (any, user) = (def(model, "Any"), def(model, "User"));
  let second = run(&analysis, &owner, "api", |plan| {
    plan.find_in(any, &record);
  });
  refused(
    &second,
    &["`Any` is found at", "and `User`, which it names"],
  );
  let text = file(&run(&analysis, &owner, "api", |plan| {
    plan.find_in(any, &record).find_in(user, &record);
  }));
  assert!(
    text.contains("any:::core::option::Option<crate::rows::app::Any>"),
    "{text}"
  );
}

#[test]
fn a_third_run_finds_through_the_second() {
  let analysis = one("enum Color { RED }\ntype A { c: Color }\n");
  let model = analysis.model();
  let owner = Owner::new();
  let color = def(model, "Color");
  let first = written(&run(&analysis, &owner, "rows", |_| {}));
  let second = written(&run(&analysis, &owner, "api", |plan| {
    plan.find_in(color, &first);
  }));
  let third = run(&analysis, &owner, "wire", |plan| {
    plan.find_in(color, &second);
  });
  assert!(file(&third).contains("crate::rows::app::Color"));
}

/// Adds nothing, and says of `Color` whether its items have what this plugin adds.
struct Asks(&'static str, bool);

impl Plugin for Asks {
  fn name(&self) -> &str {
    self.0
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "Color" {
      assert_eq!(cx.carries(def.id()), self.1, "{}", self.0);
    }
    Items::new()
  }
}

#[test]
fn a_found_item_carries_what_its_run_added() {
  let analysis = one("enum Color { RED }\n");
  let owner = Owner::new();
  let mut plan = Plan::new(&analysis);
  plan.at(parse_quote!(crate::rows));
  let first = Run::new(&owner)
    .with_plan(plan)
    .with_plugins(&[&Asks("codec", true)]);
  let record = written(&record_with(&owner, first, &analysis));
  let mut plan = Plan::new(&analysis);
  plan.find_in(def(analysis.model(), "Color"), &record);
  let second = Run::new(&owner)
    .with_plan(plan)
    .with_plugins(&[&Asks("codec", true), &Asks("columns", false)]);
  written(&record_with(&owner, second, &analysis));
}

#[test]
fn a_refused_run_has_no_record() {
  let analysis = one("type A implements MapKey { a: Int }\n");
  let base = Base::new(stating(&[]));
  let generated = record_with(&base, Run::new(&base), &analysis);
  assert!(generated.output().file().is_none() && generated.written().is_none());
}

/// Interfaces that a run finds, and what lists them.
const PRICED: &str = "interface Priced { cents: Int! }\n\
  interface Taxed implements Priced { cents: Int!  rate: Int! }\n\
  type Money implements Priced { cents: Int! }\n\
  type Fee implements Priced & Taxed { cents: Int!  rate: Int! }\n\
  union Charge = Money | Fee\n\
  type Order { id: ID!  charge: Charge!  priced: Priced }\n";

const ALL: [&str; 5] = ["Priced", "Taxed", "Money", "Fee", "Charge"];

/// The run of the tree `api` that finds each of `names` in `first`, and leaves out `Order.priced` when
/// `short`.
fn finding<'a>(
  analysis: &'a Analysis,
  first: &Written<'a>,
  names: &[&str],
  short: bool,
) -> Generated<'a> {
  let model = analysis.model();
  run(analysis, &Owner::new(), "api", |plan| {
    for name in names {
      plan.find_in(def(model, name), first);
    }
    if short {
      plan.leave_out(member(model, "Order.priced"));
    }
  })
}

/// Each report of `generated`: its code, the text of `schema` that it starts at, and its own.
fn told<'s>(generated: &Generated<'_>, schema: &'s str) -> Vec<(&'static str, &'s str, String)> {
  let prelude = "use ^::codegen::rust\n".len();
  let reports = generated.output().diagnostics().iter();
  reports
    .map(|report| {
      let start = report.primary().span().expect("a span").start();
      let code = report
        .code()
        .as_str()
        .trim_start_matches("smear::codegen::");
      let word = schema[start - prelude..]
        .split(|char: char| !(char.is_alphanumeric() || char == '_'))
        .next();
      (code, word.unwrap_or_default(), report.to_string())
    })
    .collect()
}

/// Asserts that a run that finds [`ALL`] in `first` writes `Order` over them, and no trait.
fn finds_whole<'a>(analysis: &'a Analysis, first: &Written<'a>) {
  let model = analysis.model();
  let mut plan = Plan::new(analysis);
  for name in ALL {
    plan.find_in(def(model, name), first);
  }
  let owner = Owner::new();
  let second = record_with(&owner, Run::new(&owner).with_plan(plan), analysis);
  let text = file(&second);
  assert!(text.contains("charge:crate::rows::app::Charge,"), "{text}");
  assert!(
    text.contains("priced:::core::option::Option<crate::rows::app::PricedValue>"),
    "{text}"
  );
  assert!(!text.contains("pubtrait"), "{text}");
}

#[test]
fn an_interface_is_found_whole() {
  let analysis = one(PRICED);
  let model = analysis.model();
  let first = written(&run(&analysis, &Owner::new(), "rows", |_| {}));

  finds_whole(&analysis, &first);

  // An object that is found with no trait has no impl here, and the enum would lack it.
  let some = ["Money", "Fee"];
  let second = finding(&analysis, &first, &some, false);
  assert!(second.output().file().is_none());
  let found = told(&second, PRICED);
  let mut kinds: Vec<_> = found.iter().map(|(code, at, _)| (*code, *at)).collect();
  kinds.sort_unstable();
  assert_eq!(
    kinds,
    [
      ("left-out", "Priced"),
      ("left-out", "Priced"),
      ("left-out", "Taxed"),
      ("value-enum-required", "Priced"),
    ]
  );
  let (.., text) = found
    .iter()
    .find(|(code, ..)| *code == "value-enum-required")
    .expect("the report");
  assert!(text.contains("`crate::rows::app::Money`"), "{text}");

  let second = finding(&analysis, &first, &some, true);
  assert_eq!(second.output().warning_count(), 3);
  let text: String = second
    .output()
    .file()
    .expect("a file")
    .split_whitespace()
    .collect();
  for part in [
    "pubtraitPriced:",
    "pubtraitTaxed:",
    "Money(crate::rows::app::Money)",
    "Fee(crate::rows::app::Fee)",
  ] {
    assert!(text.contains(part), "no `{part}`: {text}");
  }

  let errors = |second: &Generated<'_>| -> Vec<String> {
    assert!(second.output().file().is_none());
    let found = told(second, PRICED).into_iter();
    found
      .filter(|(code, ..)| *code == "model-error")
      .map(|(.., text)| text)
      .collect()
  };
  let found = errors(&finding(
    &analysis,
    &first,
    &["Priced", "Money", "Fee", "Charge"],
    false,
  ));
  let [text] = &found[..] else {
    panic!("{found:#?}");
  };
  assert!(
    text.contains("`Priced` is found at `crate::rows::app::Priced`, and `Taxed`"),
    "{text}"
  );

  let found = errors(&finding(
    &analysis,
    &first,
    &["Priced", "Taxed", "Money", "Charge"],
    false,
  ));
  assert_eq!(found.len(), 3, "{found:#?}");
  for name in ["Priced", "Taxed", "Charge"] {
    assert!(
      found
        .iter()
        .any(|text| text.contains(&format!("`{name}` is found at")) && text.contains("`Fee`")),
      "{name}: {found:#?}"
    );
  }

  // One that the first run was told to skip is found nowhere.
  let short = written(&run(&analysis, &Owner::new(), "rows", |plan| {
    plan
      .skip(def(model, "Taxed"))
      .skip(def(model, "Fee"))
      .skip(def(model, "Charge"))
      .leave_out(member(model, "Order.charge"))
      .leave_out(member(model, "Order.priced"));
  }));
  let second = finding(&analysis, &short, &["Priced", "Money"], false);
  let report = second
    .output()
    .diagnostics()
    .iter()
    .find(|report| report.code() == DiagnosticKind::ModelError.code())
    .expect("the report");
  assert!(
    report
      .to_string()
      .contains("the run that wrote it wrote no `Taxed`"),
    "{report}"
  );
  let help = report.help().unwrap_or_default();
  assert!(help.contains("let that run write `Taxed` too"), "{help}");

  let found = errors(&finding(&analysis, &first, &["Charge"], false));
  assert!(
    found.iter().any(|text| text.contains("`Money`")),
    "{found:#?}"
  );

  // What the first run held, the second reads off its record.
  let held = written(&run(&analysis, &Owner::new(), "rows", |plan| {
    plan
      .hold_as(
        def(model, "Money"),
        HeldType::new(parse_quote!(crate::Cents)),
      )
      .leave_out(member(model, "Order.priced"));
  }));
  let found = told(&finding(&analysis, &held, &ALL, false), PRICED);
  assert_eq!(found.len(), 2, "{found:#?}");
  assert!(found.iter().any(|(code, at, text)| {
    (*code, *at) == ("model-error", "Charge") && text.contains("`Money`")
  }));
  assert!(found.iter().any(|(code, _, text)| {
    *code == "value-enum-required"
      && text.contains("`Money` implements it, and is held as `crate::Cents`")
  }));

  let off = Owner {
    options: stating(&[]).with_interfaces(InterfaceOptions::new().with_value_enum(false)),
    ..Owner::new()
  };
  let without = written(&run(&analysis, &off, "rows", |plan| {
    plan.leave_out(member(model, "Order.priced"));
  }));
  let found = told(&finding(&analysis, &without, &ALL, false), PRICED);
  let [("value-enum-required", _, text)] = &found[..] else {
    panic!("{found:#?}");
  };
  assert!(
    text.contains("`InterfaceOptions::with_value_enum` turns it off"),
    "{text}"
  );

  // A getter that the first run left out leaves the field out of the trait there, and says nothing here.
  let more = PRICED
    .replacen("cents: Int! }", "cents: Int!  note: Int }", 1)
    .replacen(
      "cents: Int!  rate: Int! }",
      "cents: Int!  rate: Int!  note: Int }",
      1,
    )
    .replacen(
      "Money implements Priced { cents: Int! }",
      "Money implements Priced { cents: Int!  note: Int @repr(lang: \"rust\", type: \"u8\") }",
      1,
    )
    .replacen(
      "Taxed { cents: Int!  rate: Int! }",
      "Taxed { cents: Int!  rate: Int!  note: Int }",
      1,
    );
  let analysis = one(&more);
  let first = run(&analysis, &Owner::new(), "rows", |_| {});
  assert_eq!(first.output().warning_count(), 1);
  let first = first.written().expect("a record");
  assert_eq!(
    state(first, analysis.model(), "Priced.note"),
    (MemberState::LeftOut, None)
  );
  finds_whole(&analysis, first);
}

#[test]
fn a_getter_leans_on_no_impl_that_is_missing() {
  let text = "interface Titled { title: String! }\ninterface Shelf { top: Titled }\n\
              type Post implements Titled { title: String! }\n\
              type Rack implements Shelf { top: Post }\n";
  let analysis = one(text);
  let model = analysis.model();
  let owner = Owner::new();
  let first = written(&run(&analysis, &owner, "rows", |_| {}));
  let second = run(&analysis, &owner, "api", |plan| {
    plan.find_in(def(model, "Post"), &first);
  });
  let found = told(&second, text);
  let mut kinds: Vec<_> = found.iter().map(|(code, at, _)| (*code, *at)).collect();
  kinds.sort_unstable();
  assert_eq!(kinds, [("getter-left-out", "top"), ("left-out", "Titled")]);
  assert!(found.iter().any(|(.., text)| {
    text.contains("its item is at `crate::rows::app::Post`, which has no impl of this trait")
  }));
  let written = second.output().file().expect("a file");
  assert!(!written.contains("fn top(&self) -> ::core::option::Option<&dyn"));

  let second = run(&analysis, &owner, "api", |plan| {
    plan
      .find_in(def(model, "Post"), &first)
      .find_in(def(model, "Titled"), &first);
  });
  let written = file(&second);
  assert!(
    written.contains("fntop(&self)->::core::option::Option<&dyncrate::rows::app::Titled>"),
    "{written}"
  );
}

#[test]
fn a_generic_interface_is_not_found() {
  let analysis = one(
    "interface Edge<T> { node: T! }\ntype User { a: Int }\n\
     type UserEdge implements Edge<User> { node: User! }\n",
  );
  let model = analysis.model();
  let owner = Owner::new();
  let first = written(&run(&analysis, &owner, "rows", |_| {}));
  let edge = first.def(def(model, "Edge")).expect("its trait");
  assert!(edge.value_path().is_none() && edge.variants().is_empty());
  let second = run(&analysis, &owner, "api", |plan| {
    plan.find_in(def(model, "Edge"), &first);
  });
  refused(
    &second,
    &["`Edge`", "is written by each tree that needs it"],
  );

  let second = run(&analysis, &owner, "api", |plan| {
    plan
      .find_in(def(model, "UserEdge"), &first)
      .find_in(def(model, "User"), &first);
  });
  assert!(second.output().file().is_some());
  let [report] = second.output().diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("{:#?}", second.output().diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::LeftOut.code());
  let entry = model.def(def(model, "UserEdge")).implements()[0];
  assert_eq!(report.primary(), model.type_expr(entry).location());
}

/// The base, whose hook gives the union `Charge` a variant more, or drops its last.
struct Unions(CodegenOptions, bool);

impl Generator for Unions {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_union(self, def);
    for item in items.iter_mut() {
      if let ItemBody::Model(ItemModel::Enum(model)) = item.body_mut()
        && self.1
      {
        model.push_variant(VariantModel::new(parse_quote!(Free)));
      }
    }
    items
  }

  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    union: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    let variant = cx.default_union_member(self, union, member)?;
    (self.1 || variant.ident() != "Fee").then_some(variant)
  }
}

#[test]
fn a_record_names_each_variant() {
  let analysis = one(PRICED);
  let model = analysis.model();
  let listed = |record: &Written<'_>, name: &str| -> Vec<(String, Option<VariantOf>)> {
    let item = record.def(def(model, name)).expect("an item");
    let variants = item.variants().iter();
    variants
      .map(|variant| (variant.name().to_string(), variant.of()))
      .collect()
  };
  let record = written(&run(&analysis, &Owner::new(), "rows", |_| {}));
  let members = model.def(def(model, "Charge")).union_members();
  let of_members = [
    (String::from("Money"), Some(VariantOf::Member(members[0]))),
    (String::from("Fee"), Some(VariantOf::Member(members[1]))),
  ];
  assert_eq!(listed(&record, "Charge"), of_members);
  let objects = ["Money", "Fee"].map(|name| {
    let of = VariantOf::Implementor(def(model, name));
    (String::from(name), Some(of))
  });
  assert_eq!(listed(&record, "Priced"), objects);
  assert!(listed(&record, "Order").is_empty());
  let priced = record.def(def(model, "Priced")).expect("a trait");
  assert_eq!(path(&record, model, "Priced"), "crate::rows::app::Priced");
  let value = priced.value_path().expect("the enum");
  assert_eq!(
    printed(&value, "a path").replace(' ', ""),
    "crate::rows::app::PricedValue"
  );
  assert_eq!(
    state(&record, model, "Taxed.cents"),
    (MemberState::Held, Some("cents".into()))
  );

  let more = Unions(stating(&[]), true);
  let record = written(&run(&analysis, &more, "rows", |_| {}));
  let mut with_free = of_members.to_vec();
  with_free.push((String::from("Free"), None));
  assert_eq!(listed(&record, "Charge"), with_free);

  let fewer = Unions(stating(&[]), false);
  let record = written(&run(&analysis, &fewer, "rows", |_| {}));
  assert_eq!(listed(&record, "Charge"), of_members[..1]);
}
