use smear_compiler::graphqlx::{Analysis, Def, DefId, Member, MemberId, Model, Namespace};
use syn::parse_quote;
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel, VariantModel};

use super::{MemberState, Written};
use crate::{
  Base, CodegenOptions, Derives, DiagnosticKind, GenCx, Generated, Generator, HeldType, Item,
  ItemBody, Items, Place, Plan, Plugin, PluginCx, Position, Run, RustType, TypeInfo,
  options::printed,
  test_support::{analyze_all, record_with, stating},
};

/// The schema that the two trees of the fixture are made of.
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

/// The plan of the first run: what the tree `rows` of the fixture holds.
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
  for name in ["Mark", "Node"] {
    let item = record.def(def(model, name)).expect("a trait");
    assert!(item.members().is_empty());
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
    "this release finds none in another run's tree",
  );
  // An impl of this tree's trait could not read the found object's fields.
  says(
    &find(&whole, def(model, "A")),
    "an impl of this tree's `Node` cannot read its fields",
  );
}

#[test]
fn a_found_object_is_refused_once_for_the_interfaces_it_lists() {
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
  refused(&second, &["skip `Node` in this run's plan"]);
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
  let analysis = one("interface Node<T> { v: T }\n");
  let base = Base::new(stating(&[]));
  let generated = record_with(&base, Run::new(&base), &analysis);
  assert!(generated.output().file().is_none() && generated.written().is_none());
}
