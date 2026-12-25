use std::sync::Mutex;

use quote::{ToTokens, format_ident, quote};
use smear_compiler::graphqlx::{
  Analysis, Def, DefId, DefKind, Diagnostic, Member, Model, Namespace,
};
use syn::parse_quote;
use tokora::diagnostic::{Code, Diagnose, Severity};
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel, StructModel, StructShape};

use super::{Plugin, PluginCx, VariantOf};
use crate::{
  ArgumentOptions, CodegenOptions, DefItem, DiagnosticKind, ExternPackage, GenCx, Generator,
  InterfaceOptions, Item, Items, Output, Plan, Position, RustType, Shape,
  test_support::{analyze_all, run_with, stating},
};

type ItemsHook = fn(&mut GenCx<'_, '_>, Def<'_>, Items) -> Items;
type FieldHook = fn(&mut GenCx<'_, '_>, Member<'_>, FieldModel) -> Option<FieldModel>;

/// A layout owner that is the base but for the hooks it is given.
#[derive(Clone)]
struct Owner {
  options: CodegenOptions,
  object: ItemsHook,
  extra: fn(Def<'_>) -> Items,
  field: FieldHook,
  rust_type: fn(&mut GenCx<'_, '_>, Option<RustType>) -> Option<RustType>,
  singular: fn(&mut GenCx<'_, '_>, Member<'_>),
  program: fn(&Model) -> Items,
}

impl Owner {
  fn new() -> Self {
    Self {
      options: stating(&[]),
      object: |_, _, items| items,
      extra: |_| Items::new(),
      field: |_, _, field| Some(field),
      rust_type: |_, ty| ty,
      singular: |_, _| {},
      program: |_| Items::new(),
    }
  }
}

impl Generator for Owner {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let items = cx.default_object(self, def);
    (self.object)(cx, def, items)
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    let model = cx.default_field(self, owner, field)?;
    (self.field)(cx, field, model)
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let ty = cx.default_rust_type(self, at);
    (self.rust_type)(cx, ty)
  }

  fn singular(&self, cx: &mut GenCx<'_, '_>, field: Member<'_>) -> Option<syn::Ident> {
    (self.singular)(cx, field);
    cx.default_singular(self, field)
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    (self.extra)(def)
  }

  fn program(&self, _cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    (self.program)(model)
  }
}

/// A plugin that does what its functions do, and keeps the lines `read` answers.
struct Reader {
  name: &'static str,
  items: fn(&mut PluginCx<'_, '_>, Def<'_>) -> Items,
  root_items: fn(&mut PluginCx<'_, '_>) -> Items,
  read: fn(&PluginCx<'_, '_>, Def<'_>) -> Vec<String>,
  seen: Mutex<Vec<String>>,
}

impl Reader {
  fn new(name: &'static str) -> Self {
    Self {
      name,
      items: |_, _| Items::new(),
      root_items: |_| Items::new(),
      read: |_, def| vec![def.name().to_owned()],
      seen: Mutex::new(Vec::new()),
    }
  }

  fn seen(&self) -> Vec<String> {
    self.seen.lock().expect("no hook panicked").clone()
  }
}

impl Plugin for Reader {
  fn name(&self) -> &str {
    self.name
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let read = (self.read)(cx, def);
    self.seen.lock().expect("no hook panicked").extend(read);
    (self.items)(cx, def)
  }

  fn root_items(&self, cx: &mut PluginCx<'_, '_>) -> Items {
    (self.root_items)(cx)
  }
}

fn one(text: &str) -> Analysis {
  analyze_all(&[("app", text)])
}

fn run(owner: &Owner, plugins: &[&dyn Plugin], analysis: &Analysis) -> Output {
  run_with(owner, Plan::new(analysis), plugins, analysis)
}

/// `pub struct <def><suffix>;` for `def`.
fn unit(def: Def<'_>, suffix: &str) -> Items {
  let name = format_ident!("{}{suffix}", def.name());
  Items::new().with(Item::syn(def.location(), parse_quote!(pub struct #name;)))
}

/// The items of the root module that are structs, by name, or those of the module `app`.
fn structs(output: &Output, app: bool) -> Vec<String> {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let mut items = syn::parse_file(file).expect("the file parses").items;
  if app {
    items = items
      .into_iter()
      .find_map(|item| match item {
        syn::Item::Mod(module) if module.ident == "app" => module.content,
        _ => None,
      })
      .expect("`pub mod app`")
      .1;
  }
  items
    .into_iter()
    .filter_map(|item| match item {
      syn::Item::Struct(item) => Some(item.ident.to_string()),
      _ => None,
    })
    .collect()
}

fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"))
}

/// An error under a code of the plugin's or the owner's own.
fn failure(def: Def<'_>) -> Diagnostic {
  Diagnostic::builder(Code::new("test::refused"), def.location())
    .severity(Severity::Error)
    .message("refused")
    .build()
}

/// Each field of `def`'s item: its name, its member's name, its type, and whether the base knows it.
fn fields(cx: &PluginCx<'_, '_>, def: Def<'_>) -> Vec<String> {
  let Some(item) = cx.item(def.id()) else {
    return vec![format!("{}: no item", def.name())];
  };
  assert_eq!(item.def().id(), def.id());
  item
    .fields()
    .map(|field| {
      let name = match field.model().ident() {
        FieldIdent::Named(name) => name.to_string(),
        FieldIdent::Index(index) => index.to_string(),
      };
      let member = field.member().map_or("-", |member| member.name());
      let ty = field.model().ty().to_token_stream().to_string();
      let known = field.rust_type().is_some();
      format!("{name} {member} {} {known}", ty.replace(' ', ""))
    })
    .collect()
}

#[test]
fn items_follow_the_owners_in_the_definitions_module() {
  let owner = Owner {
    extra: |def| {
      if def.kind() == DefKind::Object {
        unit(def, "Extra")
      } else {
        Items::new()
      }
    },
    ..Owner::new()
  };
  let plugin = Reader {
    items: |_, def| {
      if def.kind() == DefKind::Object {
        unit(def, "Columns")
      } else {
        Items::new()
      }
    },
    ..Reader::new("columns")
  };
  let analysis = one("type A { n: Int }\ntype B { n: Int }\n");
  assert_eq!(
    structs(&run(&owner, &[&plugin], &analysis), true),
    ["A", "AExtra", "AColumns", "B", "BExtra", "BColumns"]
  );
}

#[test]
fn the_roots_items_stand_in_one_order() {
  let owner = Owner {
    options: stating(&[("ops", "::ops_items")]),
    program: |model| {
      let at = model.def(def(model, "A")).location();
      Items::new().with(Item::syn(
        at,
        parse_quote!(
          pub struct Program;
        ),
      ))
    },
    ..Owner::new()
  };
  fn root(cx: &PluginCx<'_, '_>, name: &str) -> Items {
    let model = cx.model();
    let name = format_ident!("{name}");
    let at = model.def(def(model, "A")).location();
    Items::new().with(Item::syn(at, parse_quote!(pub struct #name;)))
  }
  let first = Reader {
    items: |_, def| {
      if def.name() == "In" {
        unit(def, "First")
      } else {
        Items::new()
      }
    },
    root_items: |cx| root(cx, "RootFirst"),
    ..Reader::new("first")
  };
  let second = Reader {
    items: |_, def| {
      if def.name() == "In" {
        unit(def, "Second")
      } else {
        Items::new()
      }
    },
    root_items: |cx| root(cx, "RootSecond"),
    ..Reader::new("second")
  };
  let analysis = analyze_all(&[
    ("app", "type A { n: Int }\n"),
    ("ops", "input In { n: Int }\n"),
  ]);
  assert_eq!(
    structs(&run(&owner, &[&first, &second], &analysis), false),
    ["Program", "InFirst", "InSecond", "RootFirst", "RootSecond"]
  );
}

#[test]
fn a_plugin_reads_the_type_the_file_holds() {
  let analysis = one("type A { n: Int! }\n");
  let by_type = Owner {
    rust_type: |_, _| Some(RustType::new(parse_quote!(i64), Shape::Plain)),
    ..Owner::new()
  };
  let by_field = Owner {
    field: |_, _, field| Some(field.with_ty(parse_quote!(i64))),
    ..Owner::new()
  };
  for (owner, expected) in [(by_type, "n n i64 true"), (by_field, "n n i64 false")] {
    let plugin = Reader {
      read: |cx, def| {
        if def.name() == "A" {
          fields(cx, def)
        } else {
          Vec::new()
        }
      },
      ..Reader::new("columns")
    };
    assert!(run(&owner, &[&plugin], &analysis).file().is_some());
    assert_eq!(plugin.seen(), [expected]);
  }
}

#[test]
fn a_plugin_reads_a_definition_declared_later() {
  let plugin = Reader {
    read: |cx, def| {
      if def.name() != "A" {
        return Vec::new();
      }
      let model = cx.model();
      fields(cx, model.def(self::def(model, "B")))
    },
    ..Reader::new("columns")
  };
  let analysis = one("type A { b: B }\ntype B { n: Int! }\n");
  assert!(run(&Owner::new(), &[&plugin], &analysis).file().is_some());
  assert_eq!(plugin.seen(), ["n n ::core::primitive::i32 true"]);
}

#[test]
fn a_field_the_owner_added_has_no_member() {
  let owner = Owner {
    object: |_, _, mut items| {
      for item in items.iter_mut() {
        if let crate::ItemBody::Model(ItemModel::Struct(model)) = item.body_mut() {
          let extra = FieldModel::new(FieldIdent::Named(format_ident!("extra")), parse_quote!(u8));
          model.push_field(extra);
        }
      }
      items
    },
    field: |_, member, field| {
      if member.name() == "old" {
        return Some(field.with_ident(FieldIdent::Named(format_ident!("new_name"))));
      }
      Some(field)
    },
    ..Owner::new()
  };
  let plugin = Reader {
    read: |cx, def| {
      if def.name() == "P" {
        fields(cx, def)
      } else {
        Vec::new()
      }
    },
    ..Reader::new("columns")
  };
  let analysis = one(
    "use ^::codegen::rust\n\
     type P<T> { v: T  old: Int!  bio: Int! @rust(name: \"about\") }\n",
  );
  let output = run(&owner, &[&plugin], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(
    plugin.seen(),
    [
      "v v T true",
      "new_name - ::core::primitive::i32 false",
      "about bio ::core::primitive::i32 true",
      "__phantom - ::core::marker::PhantomData<fn()->(T,)> false",
      "extra - u8 false",
    ]
  );
}

#[test]
fn a_variant_has_its_member_and_its_type() {
  let plugin = Reader {
    read: |cx, def| {
      let Some(item) = cx.item(def.id()) else {
        return Vec::new();
      };
      assert_eq!(item.fields().count(), 0);
      item
        .variants()
        .map(|variant| {
          let member = variant.member().map_or("-", |member| member.name());
          let ty = variant.rust_type().map_or(String::from("-"), |ty| {
            ty.ty().to_token_stream().to_string().replace(' ', "")
          });
          format!("{} {member} {ty}", variant.model().ident())
        })
        .collect()
    },
    ..Reader::new("columns")
  };
  let analysis = one("enum E { ONE TWO }\ninput Pick @oneOf { a: Int  b: Boolean }\n");
  let output = run(&Owner::new(), &[&plugin], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(
    plugin.seen(),
    [
      "One ONE -",
      "Two TWO -",
      "A a ::core::primitive::i32",
      "B b ::core::primitive::bool"
    ]
  );
}

#[test]
fn a_variant_says_what_it_is_of() {
  /// Each variant of `item`: its name, what it is of, and the type it holds.
  fn listed(cx: &PluginCx<'_, '_>, item: DefItem<'_, '_>) -> Vec<String> {
    let variants = item.variants().map(|variant| {
      let of = match variant.of() {
        Some(VariantOf::Member(member)) => match cx.model().type_expr(member).path() {
          Some(_) => "member",
          None => "list",
        },
        Some(VariantOf::Implementor(object)) => cx.model().def(object).name(),
        None => "-",
      };
      let ty = variant.rust_type().map_or(String::from("-"), |ty| {
        ty.ty().to_token_stream().to_string().replace(' ', "")
      });
      format!("{} {} {of} {ty}", item.ident(), variant.model().ident())
    });
    variants.collect()
  }

  let plugin = || Reader {
    read: |cx, def| {
      let id = def.id();
      if def.kind() == DefKind::Interface {
        assert!(cx.item(id).is_none());
        let item = cx.value_enum(id);
        assert_eq!(cx.value_path(id).is_some(), item.is_some());
        return item.map_or_else(|| vec![String::from("none")], |item| listed(cx, item));
      }
      assert!(cx.value_enum(id).is_none());
      cx.item(id).map_or(Vec::new(), |item| listed(cx, item))
    },
    ..Reader::new("columns")
  };
  let analysis = one(
    "interface Priced { cents: Int! }\n\
                      type Money implements Priced { cents: Int! }\n\
                      type Fee implements Priced { cents: Int! }\n\
                      union Charge = Money | Fee\nenum E { A }\n",
  );
  let reader = plugin();
  let output = run(&Owner::new(), &[&reader], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(
    reader.seen(),
    [
      "PricedValue Money Money super::app::Money",
      "PricedValue Fee Fee super::app::Fee",
      "Charge Money member super::app::Money",
      "Charge Fee member super::app::Fee",
      "E A - -",
    ]
  );

  let off = InterfaceOptions::new().with_value_enum(false);
  let owner = Owner {
    options: stating(&[]).with_interfaces(off),
    ..Owner::new()
  };
  let reader = plugin();
  let output = run(&owner, &[&reader], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert!(reader.seen().contains(&String::from("none")));
}

#[test]
fn a_plugin_reads_each_value_enum() {
  let plugin = Reader {
    read: |cx, def| {
      if def.kind() != DefKind::Interface {
        return Vec::new();
      }
      assert!(cx.value_enum(def.id()).is_none() && cx.value_path(def.id()).is_none());
      let items = cx.value_enums(def.id()).map(|item| {
        let [arg] = item.args() else {
          panic!("one argument");
        };
        let non_null = cx.model().ty(*arg).non_null();
        let of: Vec<&str> = item
          .variants()
          .map(|variant| match variant.of() {
            Some(VariantOf::Implementor(object)) => cx.model().def(object).name(),
            _ => "-",
          })
          .collect();
        format!("{} {non_null} {}", item.ident(), of.join(" "))
      });
      items.collect()
    },
    ..Reader::new("columns")
  };
  let analysis = one(
    "interface S<T> { v: T }\ntype A implements S<Int> { v: Int }\n\
                      type B implements S<Int!> { v: Int! }\ntype Q { x: S<Int>  y: S<Int!> }\n",
  );
  let output = run(&Owner::new(), &[&plugin], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(
    plugin.seen(),
    ["SIntValue false A", "SIntNonNullValue true B"]
  );
}

#[test]
fn what_the_owner_dropped_has_no_item() {
  let analysis = one("type A { n: Int }\ntype B { n: Int }\n");
  let drops: [ItemsHook; 3] = [
    |_, def, items| {
      if def.name() == "B" {
        Items::new()
      } else {
        items
      }
    },
    |_, def, items| {
      if def.name() == "B" {
        unit(def, "")
      } else {
        items
      }
    },
    |_, def, items| {
      if def.name() != "B" {
        return items;
      }
      let model = StructModel::new(format_ident!("Other"), StructShape::Named);
      Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
    },
  ];
  for object in drops {
    let owner = Owner {
      object,
      ..Owner::new()
    };
    let plugin = Reader {
      read: |cx, def| {
        if def.name() == "B" {
          fields(cx, def)
        } else {
          Vec::new()
        }
      },
      ..Reader::new("columns")
    };
    let output = run(&owner, &[&plugin], &analysis);
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    assert_eq!(plugin.seen(), ["B: no item"]);
  }
}

#[test]
fn it_is_offered_every_definition() {
  let analysis = analyze_all(&[
    (
      "app",
      "directive @tag on OBJECT\n\
       type Kept { n: Int }\n\
       type Skipped { n: Int }\n\
       scalar Stamp @extern(lang: \"rust\", type: \"::t::Stamp\")\n",
    ),
    ("ops", "input In { n: Int }\n"),
  ]);
  let owner = Owner {
    options: stating(&[("ops", "::ops_items")]),
    ..Owner::new()
  };
  let plugin = Reader {
    read: |cx, def| {
      let place = cx.place(def.id());
      vec![format!(
        "{} {place:?} {}",
        def.name(),
        cx.module().is_some()
      )]
    },
    ..Reader::new("columns")
  };
  let model = analysis.model();
  let mut plan = Plan::new(&analysis);
  plan.skip(def(model, "Skipped"));
  let output = run_with(&owner, plan, &[&plugin], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());

  // In id order: the root, then the dependencies by name, the base's own first.
  let seen = plugin.seen();
  let (app, others) = seen.split_at(4);
  assert_eq!(
    app,
    [
      "tag Nowhere true",
      "Kept Here true",
      "Skipped Nowhere true",
      "Stamp Nowhere true"
    ]
  );
  let (base, ops) = others.split_at(3);
  let mut base = base.to_vec();
  base.sort_unstable();
  assert_eq!(
    base,
    [
      "DefaultLiteral Nowhere true",
      "default Nowhere true",
      "rust Nowhere true"
    ]
  );
  assert_eq!(ops, ["In OtherCrate false"]);
}

#[test]
fn the_order_of_plugins_moves_their_items_alone() {
  let first = Reader {
    items: |_, def| match def.kind() {
      DefKind::Object => unit(def, "First"),
      _ => Items::new(),
    },
    ..Reader::new("first")
  };
  let second = Reader {
    items: |_, def| match def.kind() {
      DefKind::Object => unit(def, "Second"),
      _ => Items::new(),
    },
    ..Reader::new("second")
  };
  let analysis = one("type A { n: Int }\n");
  let file = |plugins: &[&dyn Plugin]| {
    let output = run(&Owner::new(), plugins, &analysis);
    output.file().expect("a file").to_owned()
  };
  let forward = file(&[&first, &second]);
  assert_eq!(file(&[&first, &second]), forward);
  let back = file(&[&second, &first]);
  assert_ne!(back, forward);
  let swapped = back
    .replace("AFirst", "AThird")
    .replace("ASecond", "AFirst")
    .replace("AThird", "ASecond");
  assert_eq!(swapped, forward);
}

#[test]
fn no_plugin_runs_after_a_hooks_error() {
  let analysis = one("type A { n: Int  tags: [Int!]! }\n");
  let owners = [
    Owner {
      object: |cx, def, items| {
        cx.report(failure(def));
        items
      },
      ..Owner::new()
    },
    Owner {
      rust_type: |cx, ty| {
        let def = cx.model().def(def(cx.model(), "A"));
        cx.report(failure(def));
        ty
      },
      ..Owner::new()
    },
    Owner {
      singular: |cx, field| {
        let def = cx.model().def(field.owner());
        cx.report(failure(def));
      },
      ..Owner::new()
    },
    Owner {
      rust_type: |_, _| None,
      ..Owner::new()
    },
  ];
  for (index, owner) in owners.iter().enumerate() {
    let plugin = Reader::new("columns");
    let output = run(owner, &[&plugin], &analysis);
    assert!(output.file().is_none(), "{index}");
    assert!(plugin.seen().is_empty(), "{index}: {:?}", plugin.seen());
  }
}

#[test]
fn a_stages_own_error_does_not_stop_the_plugins() {
  for text in [
    "use ^::codegen::rust\nscalar S @rust(name: \"T\")\n",
    "use ^::codegen::rust\ntype A { n: Int @rust(item: \"one\") }\n",
  ] {
    let plugin = Reader::new("columns");
    let output = run(&Owner::new(), &[&plugin], &one(text));
    assert!(output.file().is_none(), "{text}");
    let codes: Vec<Code> = output.diagnostics().iter().map(Diagnose::code).collect();
    assert_eq!(codes, [DiagnosticKind::RustMisuse.code()], "{text}");
    assert!(!plugin.seen().is_empty(), "{text}");
  }
}

#[test]
fn one_plugins_error_does_not_stop_the_next() {
  let failing = |name| Reader {
    items: |cx, def| {
      if def.name() == "A" {
        cx.report(failure(def));
      }
      Items::new()
    },
    ..Reader::new(name)
  };
  let (first, second) = (failing("first"), failing("second"));
  let output = run(
    &Owner::new(),
    &[&first, &second],
    &one("type A { n: Int }\n"),
  );
  assert!(output.file().is_none());
  assert_eq!(first.seen(), second.seen());
  assert_eq!(output.diagnostics().error_count(), 2);
}

#[test]
fn a_refused_item_names_its_plugin() {
  // A model vitrina refuses, tokens that do not parse, and tokens no text spells.
  let refused: [fn(Def<'_>) -> Items; 3] = [
    |def| {
      let reserved = FieldIdent::Named(format_ident!("__vitrina_x"));
      let model = StructModel::new(format_ident!("Held"), StructShape::Named)
        .with_field(FieldModel::new(reserved, parse_quote!(u8)));
      Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
    },
    |def| {
      let item = syn::Item::Verbatim(quote!(this is not an item));
      Items::new().with(Item::syn(def.location(), item))
    },
    |def| {
      let doc: proc_macro2::Literal = format!("r\"safe{}unsafe\"", '\u{202e}')
        .parse()
        .expect("a literal");
      let item = parse_quote!(
        #[doc = #doc]
        pub struct D;
      );
      Items::new().with(Item::syn(def.location(), item))
    },
  ];
  let analysis = one("type A { n: Int }\n");
  let at = analysis.model().def(def(analysis.model(), "A")).location();
  let help = |output: &Output| {
    let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
      panic!("not one report: {:#?}", output.diagnostics());
    };
    assert_eq!(report.code(), DiagnosticKind::ModelError.code());
    assert_eq!(report.primary(), at);
    report.help().expect("a help").to_owned()
  };
  for (index, returned) in refused.into_iter().enumerate() {
    struct Returns(fn(Def<'_>) -> Items);
    impl Plugin for Returns {
      fn name(&self) -> &str {
        "columns"
      }
      fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
        if def.name() == "A" {
          (self.0)(def)
        } else {
          Items::new()
        }
      }
    }
    let by_plugin = help(&run(&Owner::new(), &[&Returns(returned)], &analysis));
    assert!(
      by_plugin.contains("the plugin `columns` returned the item"),
      "{index}: {by_plugin}"
    );
    // The owner's own keeps its help. Each other definition is the base's or a built-in.
    let owner = Owner {
      extra: returned,
      ..Owner::new()
    };
    let output = run(&owner, &[], &analysis);
    let helps: Vec<_> = output
      .diagnostics()
      .iter()
      .filter(|report| report.primary() == at)
      .filter_map(|report| report.help())
      .collect();
    assert_eq!(helps.len(), 1, "{index}: {:#?}", output.diagnostics());
    assert!(helps[0].contains("a hook returned the item"), "{index}");
  }
}

/// The owner of a tree, and a plugin of another's.
struct Both(CodegenOptions);

impl Generator for Both {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }
}

impl Plugin for Both {
  fn name(&self) -> &str {
    "both"
  }

  fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "A" {
      unit(def, "Both")
    } else {
      Items::new()
    }
  }
}

#[test]
fn one_value_is_the_owner_and_a_plugin() {
  let both = Both(stating(&[]));
  let analysis = one("type A { n: Int }\n");
  let output = run_with(&both, Plan::new(&analysis), &[&both], &analysis);
  assert_eq!(structs(&output, true), ["A", "ABoth"]);
}

/// A plugin that states packages, and answers `carries` and `require` for `Equal`.
struct Codec {
  name: &'static str,
  packages: Vec<ExternPackage>,
  requires: bool,
  seen: Mutex<Vec<String>>,
}

impl Codec {
  fn new(name: &'static str, packages: impl IntoIterator<Item = ExternPackage>) -> Self {
    Self {
      name,
      packages: packages.into_iter().collect(),
      requires: false,
      seen: Mutex::new(Vec::new()),
    }
  }
}

impl Plugin for Codec {
  fn name(&self) -> &str {
    self.name
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    if ["Equal", "A", "Skipped"].contains(&def.name()) {
      let path = cx.path_to(def.id()).map(|path| path.to_token_stream());
      let path = path.map_or(String::from("-"), |path| path.to_string().replace(' ', ""));
      let line = format!("{} {path} {}", def.name(), cx.carries(def.id()));
      self.seen.lock().expect("no hook panicked").push(line);
      if self.requires {
        assert_eq!(cx.require(def.id(), def.location()), cx.carries(def.id()));
      }
    }
    Items::new()
  }

  fn extern_packages(&self) -> &[ExternPackage] {
    &self.packages
  }
}

const OPS: (&str, &str) = ("ops", "input Equal { n: Int }\n");

fn ops(path: syn::Path) -> ExternPackage {
  ExternPackage::new("ops", path)
}

#[test]
fn it_asks_whether_its_items_are_there() {
  let analysis = analyze_all(&[("app", "type A { n: Int }\ntype Skipped { n: Int }\n"), OPS]);
  let skipped = def(analysis.model(), "Skipped");
  for (name, expected) in [("codec", true), ("rows", false)] {
    let statement = ops(parse_quote!(::ops_items)).with_plugins(["codec"]);
    let owner = Owner {
      options: stating(&[]).with_extern_packages([statement]),
      ..Owner::new()
    };
    let plugin = Codec {
      requires: true,
      ..Codec::new(name, [])
    };
    let mut plan = Plan::new(&analysis);
    plan.skip(skipped);
    let output = run_with(&owner, plan, &[&plugin], &analysis);
    assert_eq!(
      *plugin.seen.lock().expect("no hook panicked"),
      [
        String::from("A super::app::A true"),
        String::from("Skipped - false"),
        format!("Equal ::ops_items::Equal {expected}"),
      ]
    );

    let messages: Vec<String> = output
      .diagnostics()
      .iter()
      .map(|report| {
        assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
        report.to_string()
      })
      .collect();
    let mut wanted = vec!["`Skipped` has no item in this run"];
    if !expected {
      wanted
        .push("the plugin `rows` adds nothing to `Equal`, whose item is at `::ops_items::Equal`");
    }
    assert_eq!(messages.len(), wanted.len(), "{messages:#?}");
    for (message, wanted) in messages.iter().zip(wanted) {
      assert!(message.contains(wanted), "{message}");
    }
  }
}

#[test]
fn a_plugins_package_yields_to_the_options() {
  let analysis = analyze_all(&[("app", "type A { n: Int }\n"), OPS]);
  let shipped = || ops(parse_quote!(::ops)).with_plugins(["codec"]);
  let equal = |options: &[(&str, &str)], plugins: &[&Codec]| {
    let owner = Owner {
      options: stating(options),
      ..Owner::new()
    };
    let list: Vec<&dyn Plugin> = plugins
      .iter()
      .map(|&plugin| plugin as &dyn Plugin)
      .collect();
    let output = run(&owner, &list, &analysis);
    let seen = plugins[0].seen.lock().expect("no hook panicked").pop();
    (output, seen.unwrap_or_default())
  };

  // The plugin's own path; the options' over it; and one path said twice, with the names of both.
  let (output, seen) = equal(&[], &[&Codec::new("codec", [shipped()])]);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(seen, "Equal ::ops::Equal true");
  let (_, seen) = equal(
    &[("ops", "::renamed")],
    &[&Codec::new("codec", [shipped()])],
  );
  assert_eq!(seen, "Equal ::renamed::Equal true");
  let (_, seen) = equal(
    &[],
    &[
      &Codec::new("codec", [ops(parse_quote!(::ops))]),
      &Codec::new("rows", [shipped()]),
    ],
  );
  assert_eq!(seen, "Equal ::ops::Equal true");

  // A package this program does not have is not used.
  let absent = ExternPackage::new("opz", parse_quote!(::opz));
  let (output, _) = equal(&[], &[&Codec::new("codec", [absent])]);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());

  // Two paths, and nobody to choose.
  let (output, _) = equal(
    &[],
    &[
      &Codec::new("codec", [shipped()]),
      &Codec::new("rows", [ops(parse_quote!(::other))]),
    ],
  );
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::ModelError.code());
  assert!(
    report.to_string().contains(
      "the plugins `codec` and `rows` say that the items of `ops` are at `::ops` and at `::other`"
    ),
    "{report}"
  );
}

/// A plugin that reads the structs of fields' arguments, and asks for those of `requires`, each a type and
/// a field.
struct Arguments {
  needs: bool,
  requires: &'static [(&'static str, &'static str)],
  seen: Mutex<Vec<String>>,
}

impl Arguments {
  fn new(needs: bool) -> Self {
    Self {
      needs,
      requires: &[],
      seen: Mutex::new(Vec::new()),
    }
  }
}

impl Plugin for Arguments {
  fn name(&self) -> &str {
    "arguments"
  }

  fn needs_arguments(&self) -> bool {
    self.needs
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let mut seen = self.seen.lock().expect("no hook panicked");
    for field in def.fields() {
      let name = format!("{}.{}", def.name(), cx.model().member(field).name());
      let Some(item) = cx.arguments(field) else {
        seen.push(format!("{name} -"));
        continue;
      };
      assert_eq!(item.def().id(), def.id());
      assert_eq!(item.field().map(|field| field.id()), Some(field));
      let path = cx.arguments_path(field).expect("a path");
      let path = path.to_token_stream().to_string().replace(' ', "");
      assert_eq!(path, format!("super::app::{}", item.ident()));
      let arguments: Vec<String> = item
        .fields()
        .map(|argument| {
          assert!(argument.rust_type().is_some());
          let member = argument.member().expect("an argument");
          assert_eq!(member.parent(), Some(field));
          String::from(member.name())
        })
        .collect();
      seen.push(format!("{name} {} {}", item.ident(), arguments.join(" ")));
    }
    if let Some(item) = cx.item(def.id()) {
      assert!(item.field().is_none());
    }
    if def.name() == "Query" {
      for (owner, field) in self.requires {
        let model = cx.model();
        let owner = model.def(self::def(model, owner));
        let mut fields = owner.fields().into_iter();
        let field = fields.find(|&id| model.member(id).name() == *field);
        let held = cx.require_arguments(field.expect("a field"), def.location());
        seen.push(format!("{held}"));
      }
    }
    Items::new()
  }
}

const ARGUMENTS: &str = "type User { id: ID!  orders(first: Int! = 10, by: Int): Int }\n\
  interface Node { n(a: Int): Int }\ntype Query { a: Int }\n";

#[test]
fn a_plugin_that_needs_arguments_turns_them_on() {
  let analysis = one(ARGUMENTS);
  let input = ArgumentOptions::new().with_suffix("Input");
  let named = stating(&[]).with_arguments(Some(input));
  for (options, needs, expected) in [
    (stating(&[]), true, &["NodeNArgs", "UserOrdersArgs"][..]),
    (named, true, &["NodeNInput", "UserOrdersInput"][..]),
    (stating(&[]), false, &[][..]),
  ] {
    let owner = Owner {
      options,
      ..Owner::new()
    };
    let plugin = Arguments::new(needs);
    let mut found = structs(&run(&owner, &[&plugin], &analysis), true);
    found.retain(|name| !["User", "Query"].contains(&name.as_str()));
    found.sort();
    assert_eq!(found, expected);
  }
}

#[test]
fn a_plugin_reads_an_arguments_struct() {
  let plugin = Arguments::new(true);
  let output = run(&Owner::new(), &[&plugin], &one(ARGUMENTS));
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  let mut seen = plugin.seen.lock().expect("no hook panicked").clone();
  seen.sort();
  assert_eq!(
    seen,
    [
      "Node.n NodeNArgs a",
      "Query.a -",
      "User.id -",
      "User.orders UserOrdersArgs first by"
    ]
  );
}

#[test]
fn a_missing_struct_says_why() {
  let analysis = one(
    "type User { id: ID!  orders(first: Int): Int }\n\
     type Skipped { n(a: Int): Int }\ntype Query { a: Int }\n",
  );
  let skipped = def(analysis.model(), "Skipped");
  let ask = |needs: bool| {
    let plugin = Arguments {
      requires: &[("User", "id"), ("Skipped", "n"), ("User", "orders")],
      ..Arguments::new(needs)
    };
    let mut plan = Plan::new(&analysis);
    plan.skip(skipped);
    let output = run_with(&Owner::new(), plan, &[&plugin], &analysis);
    let seen = plugin.seen.lock().expect("no hook panicked");
    let answers = seen
      .iter()
      .filter(|line| ["true", "false"].contains(&line.as_str()));
    let answers: Vec<String> = answers.cloned().collect();
    let reports = output.diagnostics().iter();
    let reports: Vec<String> = reports
      .map(|report| {
        assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
        report.to_string()
      })
      .collect();
    (answers, reports)
  };
  let told = |reports: &[String], wanted: &[&str]| {
    assert_eq!(reports.len(), wanted.len(), "{reports:#?}");
    for (report, wanted) in reports.iter().zip(wanted) {
      assert!(report.contains(wanted), "{report}");
    }
  };
  // In the list's order: by the text, for reports of one place and one code.
  let why = [
    "`Skipped` has no item in this run",
    "`User.id` takes no argument",
    "this run writes no struct for the arguments of `User.orders`",
  ];
  let (answers, reports) = ask(true);
  assert_eq!(answers, ["false", "false", "true"]);
  told(&reports, &why[..2]);
  let (answers, reports) = ask(false);
  assert_eq!(answers, ["false", "false", "false"]);
  told(&reports, &why);
}
