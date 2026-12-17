use smear_compiler::graphqlx::{Analysis, DefId, DirectiveLocation, Model, Namespace, TyKind};

use super::*;
use crate::{
  BaseNames,
  test_support::{analyze_with_base, begin},
};

/// The definition `canonical` names in `namespace`.
fn found(model: &Model, namespace: Namespace, canonical: &str) -> DefId {
  model
    .lookup(namespace, canonical)
    .unwrap_or_else(|| panic!("`{canonical}` is not defined"))
}

/// The name and the type, with its nullability, of each argument of `directive`, in order.
fn arguments(model: &Model, directive: DefId) -> Vec<(String, String, bool)> {
  model
    .def(directive)
    .arguments()
    .into_iter()
    .map(|id| {
      let member = model.member(id);
      let ty = model
        .type_expr(member.ty().expect("an argument has a type"))
        .ty();
      let ty = model.ty(ty);
      let TyKind::Named(named) = ty.kind() else {
        panic!("`{}` is not a named type", member.name());
      };
      (
        member.name().to_owned(),
        model.def(named.def()).name().to_owned(),
        ty.non_null(),
      )
    })
    .collect()
}

#[test]
fn the_package_analyzes_clean_in_both_forms() {
  // The package form: the root declares `codegen` and writes `use ^::codegen::rust`.
  let options = CodegenOptions::new();
  let text = "use ^::codegen::rust\ntype Query @rust(name: \"Root\") { a: Int }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let lookups = Lookups::find(analysis.model(), &options);
  assert_eq!(
    lookups.rust,
    Some(found(
      analysis.model(),
      Namespace::Directive,
      "@^::codegen::rust"
    ))
  );
  assert!(lookups.default.is_some());
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let query = found(analysis.model(), Namespace::Type, "^::app::Query");
  assert_eq!(
    tables
      .rust_attrs()
      .name(Place::Def(query))
      .map(ToString::to_string),
    Some(String::from("Root"))
  );

  // The file form: the root gains `codegen.graphqlx`, and `@^::app::rust` is found.
  let options = CodegenOptions::new().with_base_form(BaseForm::File);
  let text = "type Query @rust(name: \"Root\") { a: Int }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let lookups = Lookups::find(analysis.model(), &options);
  assert_eq!(
    lookups.rust,
    Some(found(
      analysis.model(),
      Namespace::Directive,
      "@^::app::rust"
    ))
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let query = found(analysis.model(), Namespace::Type, "^::app::Query");
  assert!(tables.rust_attrs().name(Place::Def(query)).is_some());
}

#[test]
fn a_schema_analyzed_without_the_base_has_no_lookups() {
  let analysis = crate::test_support::analyze(&[("schema.graphqlx", "type Query { a: Int }\n")]);
  let lookups = Lookups::find(analysis.model(), &CodegenOptions::new());
  assert_eq!(
    lookups,
    Lookups {
      rust: None,
      default: None
    }
  );
}

#[test]
fn the_package_defines_what_section_9_lists() {
  let options = CodegenOptions::new();
  let analysis = analyze_with_base(&[("schema.graphqlx", "type Query { a: Int }\n")], &options);
  let model = analysis.model();
  let string = model.def(model.builtins().string()).name();
  let boolean = model
    .def(found(model, Namespace::Type, "^::core::bool"))
    .name();

  let rust = found(model, Namespace::Directive, "@^::codegen::rust");
  let expected: Vec<(String, String, bool)> = [
    ("name", string),
    ("item", string),
    ("view", string),
    ("via", string),
    ("viaConst", boolean),
    ("copy", boolean),
    ("literal", string),
    ("literalConst", boolean),
    ("collection", boolean),
    ("default", string),
  ]
  .into_iter()
  .map(|(name, ty)| (name.to_owned(), ty.to_owned(), false))
  .collect();
  assert_eq!(arguments(model, rust), expected);
  assert_eq!(
    model.def(rust).locations(),
    [
      DirectiveLocation::Scalar,
      DirectiveLocation::Object,
      DirectiveLocation::Interface,
      DirectiveLocation::Union,
      DirectiveLocation::Enum,
      DirectiveLocation::InputObject,
      DirectiveLocation::FieldDefinition,
      DirectiveLocation::InputFieldDefinition,
      DirectiveLocation::EnumValue,
    ]
  );
  assert!(!model.def(rust).is_repeatable());

  // The scalar `DefaultLiteral`, and `@default(value: DefaultLiteral!)` on `FIELD_DEFINITION`.
  let literal = found(model, Namespace::Type, "^::codegen::DefaultLiteral");
  assert_eq!(model.def(literal).name(), "DefaultLiteral");
  let default = found(model, Namespace::Directive, "@^::codegen::default");
  assert_eq!(
    arguments(model, default),
    [(String::from("value"), String::from("DefaultLiteral"), true)]
  );
  assert_eq!(
    model.def(default).locations(),
    [DirectiveLocation::FieldDefinition]
  );
  assert!(!model.def(default).is_repeatable());
}

#[test]
fn the_default_rendering_is_the_file() {
  assert_eq!(BaseNames::new().text(), include_str!("codegen.graphqlx"));
  // Setting a name back to its default renders the file again.
  let names = BaseNames::new().with_rust("rs").with_rust("rust");
  assert_eq!(names.text(), include_str!("codegen.graphqlx"));
}

#[test]
fn renamed_names_are_the_ones_defined() {
  let names = BaseNames::new()
    .with_rust("rs")
    .with_default_directive("dflt")
    .with_default_literal("Lit")
    .with_file("gen.graphqlx");
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_base_names(names);
  let text = "type Query @rs(name: \"Root\") { a: Int }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  assert!(model.lookup(Namespace::Directive, "@^::app::rs").is_some());
  assert!(
    model
      .lookup(Namespace::Directive, "@^::app::dflt")
      .is_some()
  );
  assert!(
    model
      .lookup(Namespace::Directive, "@^::app::rust")
      .is_none()
  );
  assert!(
    model
      .lookup(Namespace::Directive, "@^::app::default")
      .is_none()
  );
  assert!(model.lookup(Namespace::Type, "^::app::Lit").is_some());
  assert!(
    model
      .lookup(Namespace::Type, "^::app::DefaultLiteral")
      .is_none()
  );

  // `@rs` still has an argument named `default`: a textual rename would have taken it too.
  let rs = found(model, Namespace::Directive, "@^::app::rs");
  let names: Vec<String> = arguments(model, rs)
    .into_iter()
    .map(|(name, ..)| name)
    .collect();
  assert!(names.iter().any(|name| name == "default"), "{names:?}");
  assert!(!names.iter().any(|name| name == "dflt"), "{names:?}");
  let dflt = found(model, Namespace::Directive, "@^::app::dflt");
  assert_eq!(
    arguments(model, dflt),
    [(String::from("value"), String::from("Lit"), true)]
  );

  // The lookups follow the names, and the descriptions keep `lang: "rust"`.
  let lookups = Lookups::find(model, &options);
  assert_eq!(lookups.rust, Some(rs));
  assert_eq!(lookups.default, Some(dflt));
  assert!(options.base_names().text().contains("lang: \\\"rust\\\""));
  assert!(options.base_names().text().contains("`@dflt`"));
}

#[test]
fn a_name_that_holds_a_placeholder_is_not_expanded() {
  let names = BaseNames::new()
    .with_rust("$DEFAULT$")
    .with_default_directive("d");
  assert!(
    names.text().contains("directive @$DEFAULT$("),
    "{}",
    names.text()
  );
}

#[test]
fn the_base_is_send_and_sync() {
  fn is<T: Send + Sync>() {}
  is::<BaseNames>();
  is::<CodegenOptions>();
  let _: Option<Analysis> = None;
}
