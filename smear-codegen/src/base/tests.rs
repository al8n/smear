use std::{collections::BTreeSet, panic::catch_unwind};

use smear_compiler::graphqlx::{
  Analysis, DefId, DefKind, DirectiveLocation, Layout, Limits, Model, Namespace, Options, Origin,
  Package, SourceFile, Tier, TyKind, ValueKind, analyze as analyze_packages,
};

use super::*;
use crate::{
  BaseNames,
  options::{BUILT_IN_SCALARS, SPECIFIED_DIRECTIVES},
  test_support::{analyze, analyze_with_base, begin},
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
  let analysis = analyze(&[("schema.graphqlx", "type Query { a: Int }\n")]);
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
fn a_name_graphql_gives_a_built_in_is_refused() {
  // In the File form the base's file stands in the root package's root module, where a definition
  // of such a name replaces GraphQL's own and keeps its place in `core`: `@^::app::skip` would name
  // nothing, and the base would read no application of it.
  for name in SPECIFIED_DIRECTIVES {
    assert!(
      catch_unwind(|| BaseNames::new().with_rust(name)).is_err(),
      "`with_rust(\"{name}\")` is accepted"
    );
    assert!(
      catch_unwind(|| BaseNames::new().with_default_directive(name)).is_err(),
      "`with_default_directive(\"{name}\")` is accepted"
    );
  }
  for name in BUILT_IN_SCALARS {
    assert!(
      catch_unwind(|| BaseNames::new().with_default_literal(name)).is_err(),
      "`with_default_literal(\"{name}\")` is accepted"
    );
  }
  // Their neighbours are names of the base's own: another case, and a built-in nothing replaces.
  let names = BaseNames::new()
    .with_rust("Skip")
    .with_default_directive("repr")
    .with_default_literal("string");
  assert_eq!(
    [
      names.rust(),
      names.default_directive(),
      names.default_literal()
    ],
    ["Skip", "repr", "string"]
  );
}

#[test]
fn a_default_literal_named_string_hides_the_type_of_rusts_arguments() {
  // Why `with_default_literal` refuses `String`: in the Package form, the base's own text writes
  // `name: String`, which then names the base's scalar, so the analysis is ok and the value is kept
  // as written, which stage 1 reads as nothing.
  let text = include_str!("template.graphqlx")
    .replace("$DEFAULT_LITERAL$", "String")
    .replace("$RUST$", "rust")
    .replace("$DEFAULT$", "default");
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "use ^::codegen::rust\ntype Query @rust(name: \"Root\") { a: Int }\n",
    )])
    .with_dependencies(["codegen"]);
  let codegen: Package<&str> = Package::new("codegen", Layout::Flat, Tier::Core)
    .with_files([SourceFile::new("codegen.graphqlx", text.as_str())]);
  let analysis = analyze_packages(&root, &[codegen], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let query = found(model, Namespace::Type, "^::app::Query");
  let application = model.application(model.def(query).applications()[0]);
  let value = model.value(application.arguments()[0].value());
  assert!(
    matches!(value.kind(), ValueKind::Literal(_)),
    "{:?}",
    value.kind()
  );
}

#[test]
fn the_refused_names_are_the_ones_the_analyzer_replaces() {
  // Read off the analyzer: of every name `core`, `alloc` and `std` define and GraphQL's five
  // scalars, which they hold as second names, a definition in the root package's root module
  // replaces exactly the built-ins the base refuses, and keeps no definition of its own.
  let bare = analyze(&[("schema.graphqlx", "type Query { ok: Int }\n")]);
  let model = bare.model();
  let mut directives: BTreeSet<String> = BTreeSet::new();
  let mut types: BTreeSet<String> = BUILT_IN_SCALARS
    .iter()
    .map(|&name| name.to_owned())
    .collect();
  for id in model.defs() {
    let def = model.def(id);
    if !matches!(def.origin(), Origin::BuiltIn | Origin::Compat) {
      continue;
    }
    if def.kind() == DefKind::Directive {
      directives.insert(def.name().to_owned());
    } else {
      types.insert(def.name().to_owned());
    }
  }
  let replaced = |namespace: Namespace, definition: String, canonical: String| -> bool {
    let text = format!("type Query {{ ok: Int }}\n{definition}\n");
    let analysis = analyze(&[("schema.graphqlx", text.as_str())]);
    analysis.model().lookup(namespace, canonical).is_none()
  };
  let replaced_directives: BTreeSet<&str> = directives
    .iter()
    .map(String::as_str)
    .filter(|name| {
      replaced(
        Namespace::Directive,
        format!("directive @{name} on OBJECT"),
        format!("@^::app::{name}"),
      )
    })
    .collect();
  assert_eq!(
    replaced_directives,
    SPECIFIED_DIRECTIVES.into_iter().collect::<BTreeSet<_>>()
  );
  let replaced_types: BTreeSet<&str> = types
    .iter()
    .map(String::as_str)
    .filter(|name| {
      replaced(
        Namespace::Type,
        format!("scalar {name}"),
        format!("^::app::{name}"),
      )
    })
    .collect();
  assert_eq!(
    replaced_types,
    BUILT_IN_SCALARS.into_iter().collect::<BTreeSet<_>>()
  );
}

#[test]
fn the_base_is_send_and_sync() {
  fn is<T: Send + Sync>() {}
  is::<BaseNames>();
  is::<CodegenOptions>();
  let _: Option<Analysis> = None;
}
