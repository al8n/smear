use std::{cell::RefCell, collections::BTreeSet};

use smear_compiler::graphqlx::{Def, Member, Model, TypeExpr};
use syn::{Ident, parse_quote};
use vitrina_codegen::{FieldModel, ItemModel, VariantModel};

use super::PerDefinition;
use crate::{
  ArgumentOptions, Base, CodegenOptions, GenCx, Generator, Item, ItemBody, Items, Position,
  RustType,
  test_support::{analyze_all, generate_with, stating},
  tree,
};

const SCHEMA: &str = "enum Mine { A }\nenum Theirs { B }\n\
  type MineRow { a: Int!  list: [Int!]!  n(x: Int): Int }\ntype TheirsRow<T = Int> { b: Int!  t: T  list: [Int!]!  n(x: Int): Int }\n\
  union MineAny = MineRow\nunion TheirsAny = MineRow\n\
  input MineOne @oneOf { a: Int }\ninput TheirsOne @oneOf { b: Int }\n\
  interface MineFace { a: Int }\ninterface TheirsFace { b: Int }\n";

/// Records which definition each hook was called for.
struct Recorder {
  options: CodegenOptions,
  name: &'static str,
  called: RefCell<BTreeSet<(&'static str, String)>>,
}

impl Recorder {
  fn new(name: &'static str) -> Self {
    Self {
      options: stating(&[]).with_arguments(Some(ArgumentOptions::new())),
      name,
      called: RefCell::default(),
    }
  }

  fn record(&self, hook: &'static str, def: Def<'_>) {
    let name = String::from(def.name());
    self.called.borrow_mut().insert((hook, name));
  }
}

impl Generator for Recorder {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("object", def);
    cx.default_object(self, def)
  }

  fn input_object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("input_object", def);
    cx.default_input_object(self, def)
  }

  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("enumeration", def);
    cx.default_enum(self, def)
  }

  fn interface(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("interface", def);
    cx.default_interface(self, def)
  }

  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("union", def);
    cx.default_union(self, def)
  }

  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    self.record("field", owner);
    cx.default_field(self, owner, field)
  }

  fn arguments(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Items {
    self.record("arguments", owner);
    cx.default_arguments(self, owner, field)
  }

  fn argument(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    argument: Member<'_>,
  ) -> Option<FieldModel> {
    self.record("argument", owner);
    cx.default_argument(self, owner, argument)
  }

  fn enum_value(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    self.record("enum_value", owner);
    cx.default_enum_value(self, owner, value)
  }

  fn one_of_field(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Option<VariantModel> {
    self.record("one_of_field", owner);
    cx.default_one_of_field(self, owner, field)
  }

  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    self.record("union_member", owner);
    cx.default_union_member(self, owner, member)
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    match &at {
      Position::Member(member) => self.record("rust_type", cx.model().def(member.owner())),
      Position::UnionMember { union, .. } => self.record("rust_type_of_member", *union),
      Position::TypeParamDefault { def, .. } => self.record("rust_type_of_default", *def),
      _ => {}
    }
    cx.default_rust_type(self, at)
  }

  fn singular(&self, cx: &mut GenCx<'_, '_>, field: Member<'_>) -> Option<Ident> {
    self.record("singular", cx.model().def(field.owner()));
    cx.default_singular(self, field)
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.record("extra_items", def);
    Items::new()
  }

  fn program(&self, _cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    let name = quote::format_ident!("{}", self.name);
    let at = tree::package_source(model, model.root_package());
    Items::new().with(Item::syn(at, parse_quote!(pub struct #name;)))
  }
}

fn is_theirs(def: Def<'_>) -> bool {
  def.name().starts_with("Theirs")
}

#[test]
fn each_definition_has_one_owner() {
  let analysis = analyze_all(&[("app", SCHEMA)]);
  let (first, second) = (Recorder::new("First"), Recorder::new("Second"));
  let owner = PerDefinition::new(&first, &second, is_theirs);
  let output = generate_with(&owner, &analysis);
  let file = output
    .file()
    .unwrap_or_else(|| panic!("{:#?}", output.diagnostics()));

  let hooks = |recorder: &Recorder| -> BTreeSet<&'static str> {
    let called = recorder.called.borrow();
    called.iter().map(|&(hook, _)| hook).collect()
  };
  let theirs = second.called.borrow();
  assert!(
    theirs.iter().all(|(_, name)| name.starts_with("Theirs")),
    "{theirs:?}"
  );
  let mine = first.called.borrow();
  assert!(
    !mine.iter().any(|(_, name)| name.starts_with("Theirs")),
    "{mine:?}"
  );
  // Each kind of hook reached the second for its own.
  let every = [
    "object",
    "input_object",
    "enumeration",
    "interface",
    "union",
    "field",
    "arguments",
    "argument",
    "enum_value",
    "one_of_field",
    "union_member",
    "rust_type",
    "rust_type_of_member",
    "rust_type_of_default",
    "singular",
    "extra_items",
  ];
  assert_eq!(hooks(&second), BTreeSet::from(every));

  let at = |name: &str| file.find(name).unwrap_or_else(|| panic!("no `{name}`"));
  assert!(at("pub struct First;") < at("pub struct Second;"));
}

/// The base, but that each of its enums has a variant more, and each `b` is an `i64`.
struct Changes(CodegenOptions);

impl Generator for Changes {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_enum(self, def);
    for item in items.iter_mut() {
      if let ItemBody::Model(ItemModel::Enum(item)) = item.body_mut() {
        item.push_variant(VariantModel::new(parse_quote!(Other)));
      }
    }
    items
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let changed = matches!(&at, Position::Member(member) if member.ty().is_some());
    let mut ty = cx.default_rust_type(self, at)?;
    if changed {
      ty.set_ty(parse_quote!(::core::primitive::i64));
    }
    Some(ty)
  }
}

#[test]
fn a_choice_about_one_definition_stays_there() {
  let text = "enum Mine { A }\nenum Theirs { B }\n\
              type MineRow { a: Int! }\ntype TheirsRow { b: Int! }\n";
  let analysis = analyze_all(&[("app", text)]);
  let base = Base::new(stating(&[]));
  let changes = Changes(stating(&[]));
  let alone = generate_with(&base, &analysis);
  let owner = PerDefinition::new(&base, &changes, is_theirs);
  let both = generate_with(&owner, &analysis);
  let items = |output: &crate::Output, name: &str| -> Vec<String> {
    let file = output.file().expect("a file");
    let file = syn::parse_file(file).expect("the file parses");
    let app = file.items.into_iter().find_map(|item| match item {
      syn::Item::Mod(module) if module.ident == "app" => module.content,
      _ => None,
    });
    let app = app.expect("`pub mod app`").1;
    app
      .iter()
      .map(|item| quote::ToTokens::to_token_stream(item).to_string())
      .filter(|item| item.contains(name))
      .collect()
  };
  assert_eq!(items(&alone, "Mine"), items(&both, "Mine"));
  let theirs = items(&both, "Theirs").concat();
  assert!(
    theirs.contains("Other") && theirs.contains("i64"),
    "{theirs}"
  );
}

#[test]
fn every_hook_is_forwarded() {
  // The methods of the block that starts with `head`, each at the block's own indent.
  let methods = |text: &'static str, head: &str| -> BTreeSet<&'static str> {
    let from = text.find(head).unwrap_or_else(|| panic!("no `{head}`"));
    text[from..]
      .lines()
      .take_while(|line| *line != "}")
      .filter_map(|line| line.strip_prefix("  fn "))
      .filter_map(|line| line.split('(').next())
      .collect()
  };
  let hooks = methods(include_str!("../generator.rs"), "pub trait Generator {");
  let forwarded = methods(
    include_str!("../owners.rs"),
    "impl<A, B, F> Generator for PerDefinition",
  );
  assert!(hooks.len() > 15, "{hooks:?}");
  assert_eq!(forwarded, hooks);
}
