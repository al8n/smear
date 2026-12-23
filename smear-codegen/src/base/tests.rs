use std::{collections::BTreeSet, panic::catch_unwind};

use smear_compiler::graphqlx::{
  Analysis, DefId, DefKind, Diagnostic, DirectiveLocation, Layout, Limits, Model, Namespace,
  Options, Origin, Package, SourceFile, SourceId, Tier, TyKind, ValueKind,
  analyze as analyze_packages, schema,
};
use tokora::diagnostic::Diagnose;

use super::*;
use crate::{
  Base, BaseNames, Generator,
  build::Schema,
  options::{BUILT_IN_SCALARS, SPECIFIED_DIRECTIVES},
  test_support::{analyze, analyze_with_base, base_lookups, begin, begin_claiming, generate},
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
  let lookups = base_lookups(&analysis, &options);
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
  let lookups = base_lookups(&analysis, &options);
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
  let lookups = base_lookups(&analysis, &CodegenOptions::new());
  assert_eq!(
    lookups,
    Lookups {
      rust: None,
      default: None,
      literal: None,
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
    ("presence", boolean),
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
      DirectiveLocation::ArgumentDefinition,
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
  let lookups = base_lookups(&analysis, &options);
  assert_eq!(lookups.rust, Some(rs));
  assert_eq!(lookups.default, Some(dflt));
  assert!(options.base_names().text().contains("lang: \\\"rust\\\""));
  assert!(options.base_names().text().contains("`@dflt`"));
}

#[test]
fn a_name_graphql_gives_a_built_in_is_refused() {
  // In the File form the base's file stands in the root package, where a definition of such a name
  // in the root module replaces GraphQL's own: the schema's `@skip` would be the base's.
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
fn the_bases_argument_types_are_paths_no_scope_shadows() {
  // The base's text names `^::alloc::string`, so even a scalar of its own package named `String`,
  // rendered here past the setter that refuses the name, leaves `@rust(name:)` a string.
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
  let codegen: Package<&str> = Package::new("codegen", Layout::Flat, Tier::Alloc)
    .with_files([SourceFile::new("codegen.graphqlx", text.as_str())]);
  let analysis = analyze_packages(&root, &[codegen], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let query = found(model, Namespace::Type, "^::app::Query");
  let application = model.application(model.def(query).applications()[0]);
  let value = model.value(application.arguments()[0].value());
  assert!(
    matches!(value.kind(), ValueKind::String("Root")),
    "{:?}",
    value.kind()
  );

  // The File form, where the root package's own `String` names another scalar. The base's argument
  // is a string all the same, so its path is read, and refused.
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let text = "scalar Alias\nuse ~::Alias as String\n\
              scalar S @extern(lang: \"rust\", type: \"u8\") @rust(literal: \"bad path\")\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &options);
  let output = generate(&analysis, &options);
  let reported: Vec<_> = output
    .diagnostics()
    .iter()
    .map(|diagnostic| (diagnostic.code(), start(diagnostic)))
    .collect();
  assert_eq!(
    reported,
    [(
      DiagnosticKind::InvalidRustType.code(),
      text.find("literal:")
    )],
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

/// Where `diagnostic` starts in its source, or `None` for a whole source.
fn start(diagnostic: &Diagnostic) -> Option<usize> {
  diagnostic.primary().span().map(|span| span.start())
}

/// The base's text under the design's names, its built-ins spelled `String` and `Boolean` as a
/// scope resolves them: a text the base never renders.
fn relative_text() -> String {
  BaseNames::new()
    .text()
    .replace("^::alloc::string", "String")
    .replace("^::core::bool", "Boolean")
}

#[test]
fn a_base_whose_argument_types_name_another_definition_is_refused() {
  // The base's file at the base's path, with its built-ins spelled so that a scope resolves them,
  // and a root module whose `String` names its own scalar: the run is refused at that scalar, and
  // `@rust(literal:)`, whose value is kept as written, is refused, never silently kept.
  let options = CodegenOptions::new().with_base_form(BaseForm::File);
  let base = relative_text();
  let text = "scalar Alias\nuse ~::Alias as String\n\
              scalar S @extern(lang: \"rust\", type: \"u8\") @rust(literal: \"bad path\")\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", text),
    SourceFile::new("codegen.graphqlx", base.as_str()),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let codes: Vec<_> = analysis
    .diagnostics()
    .iter()
    .map(|diagnostic| diagnostic.code())
    .collect();
  assert_eq!(codes, [schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let (_, reported) = begin_claiming(&analysis, &options, source(&analysis, "codegen.graphqlx"));
  let reported: Vec<_> = reported
    .iter()
    .map(|diagnostic| (diagnostic.code(), start(diagnostic)))
    .collect();
  assert_eq!(
    reported,
    [
      (DiagnosticKind::ModelError.code(), text.find("Alias")),
      (DiagnosticKind::RustMisuse.code(), text.find("literal:")),
    ]
  );
}

#[test]
fn a_base_argument_of_a_list_type_is_refused_at_the_argument() {
  // A list in the type's place: no definition stands there, so the error is the argument's own,
  // and `@rust(name:)`, whose value is a list, is refused.
  let options = CodegenOptions::new().with_base_form(BaseForm::File);
  let base =
    BaseNames::new()
      .text()
      .replacen("  name: ^::alloc::string", "  name: [^::alloc::string]", 1);
  let text = "type O @rust(name: \"P\") { a: Int }\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", text),
    SourceFile::new("codegen.graphqlx", base.as_str()),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let (_, reported) = begin_claiming(&analysis, &options, source(&analysis, "codegen.graphqlx"));
  let reported: Vec<_> = reported
    .iter()
    .map(|diagnostic| {
      let path = analysis
        .sources()
        .source(SourceId::new(diagnostic.primary().source()))
        .path()
        .to_owned();
      (diagnostic.code(), path, start(diagnostic))
    })
    .collect();
  assert_eq!(
    reported,
    [
      (
        DiagnosticKind::ModelError.code(),
        String::from("codegen.graphqlx"),
        base.find("name: [")
      ),
      (
        DiagnosticKind::RustMisuse.code(),
        String::from("schema.graphqlx"),
        text.find("name:")
      ),
    ]
  );
}

#[test]
fn the_base_is_found_by_the_file_that_defines_it() {
  // A Directory package whose base file stands in `sub`, beside a file of that module that writes
  // `@rust` on a scalar and `@default` on a field. The root module defines a `@rust` of its own,
  // which is not the base's, and whose application is not judged. The directive that states a default
  // is one that a package's root module defines, and this is none: its application is unsupported.
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_base_names(BaseNames::new().with_file("sub/codegen.graphqlx"))
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let generator = Base::new(options.clone());
  let own = "directive @rust(name: String) on SCALAR\nscalar U @rust(name: \"fine\")\n";
  let subject = "scalar S @rust(name: \"Bad\")\ntype O { f: Int @default(value: 1) }\n";
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", own),
    SourceFile::new("sub/subject.graphqlx", subject),
  ]);
  let built = Schema::new(&generator, &root, &[]);
  let analysis = built.analyze(&Limits::new(), &Options::new());
  let model = analysis.model();
  let injected = injected(
    model,
    analysis.sources(),
    &built.bind(&analysis),
    generator.options(),
  );
  let lookups = Lookups::find(model, injected, generator.options());
  assert_eq!(
    lookups.rust,
    model.lookup(Namespace::Directive, "@^::app::sub::rust")
  );
  assert!(lookups.rust.is_some() && lookups.default.is_some() && lookups.literal.is_some());

  let output = built.generate(&analysis);
  let mut reported: Vec<_> = output
    .diagnostics()
    .iter()
    .map(|diagnostic| {
      let path = analysis
        .sources()
        .source(SourceId::new(diagnostic.primary().source()))
        .path()
        .to_owned();
      (diagnostic.code(), path, start(diagnostic))
    })
    .collect();
  reported.sort();
  let in_subject = |code, needle: &str| {
    (
      code,
      String::from("sub/subject.graphqlx"),
      subject.find(needle),
    )
  };
  let mut expected = vec![
    in_subject(DiagnosticKind::RustMisuse.code(), "name:"),
    in_subject(DiagnosticKind::Unsupported.code(), "@default"),
  ];
  expected.sort();
  assert_eq!(reported, expected, "{:#?}", output.diagnostics());
  assert!(output.file().is_none());
}

#[test]
fn a_schema_without_the_base_at_its_path_has_no_lookups() {
  // The base's text at another path than the options name is no base of theirs.
  let options = CodegenOptions::new().with_base_form(BaseForm::File);
  let names = BaseNames::new();
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", "type Query { a: Int }\n"),
    SourceFile::new("elsewhere.graphqlx", names.text()),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let lookups = base_lookups(&analysis, &options);
  assert_eq!(
    lookups,
    Lookups {
      rust: None,
      default: None,
      literal: None,
    }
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

/// The root package's source at `path` in `analysis`.
fn source(analysis: &Analysis, path: &str) -> SourceId {
  let model = analysis.model();
  model
    .package(model.root_package())
    .sources()
    .into_iter()
    .find(|&source| analysis.sources().source(source).path() == path)
    .expect("the root holds the file")
}

#[test]
fn a_bare_generation_claims_no_users_file_as_the_base() {
  // A root of the File form's own, analyzed without the injection, whose `codegen.graphqlx`
  // defines a `@default` of its own: no base, so nothing of it is judged.
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let generator = Base::new(options.clone());
  let own = "directive @default on SCALAR\nscalar Money @default\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("codegen.graphqlx", own)]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let output = crate::generate(&generator, &analysis, &analysis.sources().bind(&root, &[]));
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_some());

  // Nor a file of the base's very text, which the build did not add: in either form, an `@rust`
  // the base would refuse on a scalar is not judged.
  let text = BaseNames::new().text().to_owned();
  for form in [BaseForm::File, BaseForm::Package] {
    let options = CodegenOptions::new()
      .with_base_form(form)
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
    let generator = Base::new(options.clone());
    let subject = "scalar S @rust(name: \"Bad\")\n";
    let (root, dependencies): (Package<&str>, Vec<Package<&str>>) = match form {
      BaseForm::File => (
        Package::new("app", Layout::Flat, Tier::Std).with_files([
          SourceFile::new("schema.graphqlx", subject),
          SourceFile::new("codegen.graphqlx", text.as_str()),
        ]),
        Vec::new(),
      ),
      _ => (
        Package::new("app", Layout::Flat, Tier::Std)
          .with_files([SourceFile::new(
            "schema.graphqlx",
            "use ^::codegen::rust\nscalar S @rust(name: \"Bad\")\n",
          )])
          .with_dependencies(["codegen"]),
        vec![
          Package::new("codegen", Layout::Flat, Tier::Alloc)
            .with_files([SourceFile::new("codegen.graphqlx", text.as_str())]),
        ],
      ),
    };
    let analysis = analyze_packages(&root, &dependencies, &Limits::new(), &Options::new());
    let texts = analysis.sources().bind(&root, &dependencies);
    assert_eq!(
      injected(
        analysis.model(),
        analysis.sources(),
        &texts,
        generator.options()
      ),
      None,
      "{form:?}"
    );
    let output = crate::generate(&generator, &analysis, &texts);
    assert!(
      output.diagnostics().is_empty(),
      "{form:?}: {:#?}",
      output.diagnostics()
    );

    // The build's own injection of the same text is the base, and judges the scalar's `@rust`.
    let user_root = Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "schema.graphqlx",
      match form {
        BaseForm::File => subject,
        _ => "use ^::codegen::rust\nscalar S @rust(name: \"Bad\")\n",
      },
    )]);
    let built = Schema::new(&generator, &user_root, &[]);
    let analysis = built.analyze(&Limits::new(), &Options::new());
    let codes: Vec<_> = built
      .generate(&analysis)
      .diagnostics()
      .iter()
      .map(|diagnostic| diagnostic.code())
      .collect();
    assert_eq!(codes, [DiagnosticKind::RustMisuse.code()], "{form:?}");
  }
}

#[test]
fn a_cloned_generator_claims_the_base_its_original_injected() {
  // Codex's case: `@rust` renamed, so the text is rendered, in the File form; the build injects the
  // original's text and a clone generates. The clone shares the text's allocation, so it claims the
  // base, and refuses `name` on a scalar.
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_base_names(BaseNames::new().with_rust("native"))
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let generator = Base::new(options);
  let subject = "scalar Money @native(name: \"x\")\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", subject)]);
  let built = Schema::new(&generator, &root, &[]);
  let analysis = built.analyze(&Limits::new(), &Options::new());
  let texts = built.bind(&analysis);
  for one in [generator.clone(), generator.clone().clone()] {
    let codes: Vec<_> = crate::generate(&one, &analysis, &texts)
      .diagnostics()
      .iter()
      .map(|diagnostic| diagnostic.code())
      .collect();
    assert_eq!(codes, [DiagnosticKind::RustMisuse.code()]);
  }

  // A file of the same rendered text that the build did not add is never claimed, whichever
  // generator of those names reads it.
  let text = generator.options().base_names().text().to_owned();
  let own: Package<&str> = Package::new("app", Layout::Flat, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", subject),
    SourceFile::new("codegen.graphqlx", text.as_str()),
  ]);
  let analysis = analyze_packages(&own, &[], &Limits::new(), &Options::new());
  let texts = analysis.sources().bind(&own, &[]);
  for one in [generator.clone(), Base::new(generator.options().clone())] {
    let output = crate::generate(&one, &analysis, &texts);
    assert!(
      output.diagnostics().is_empty(),
      "{:#?}",
      output.diagnostics()
    );
  }
}

#[test]
fn a_name_set_to_itself_keeps_the_bases_identity() {
  // Codex's case: a File-form library analyzed with the base; its bound texts reused by cloned
  // options whose names passed through a setter given the name they hold. The text keeps its
  // allocation, so the clone claims the base, and refuses `name` on a scalar.
  let options = CodegenOptions::new()
    .with_base_form(BaseForm::File)
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let generator = Base::new(options.clone());
  let root: Package<&str> =
    Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "schema.graphqlx",
      "scalar S @rust(name: \"X\")\n",
    )]);
  let built = Schema::new(&generator, &root, &[]);
  let analysis = built.analyze(&Limits::new(), &Options::new());
  let texts = built.bind(&analysis);
  let names = options.base_names().clone();
  for same in [
    names.clone().with_rust("rust"),
    names.clone().with_default_directive("default"),
    names.clone().with_default_literal("DefaultLiteral"),
  ] {
    let reused = Base::new(options.clone().with_base_names(same));
    let codes: Vec<_> = crate::generate(&reused, &analysis, &texts)
      .diagnostics()
      .iter()
      .map(|diagnostic| diagnostic.code())
      .collect();
    assert_eq!(codes, [DiagnosticKind::RustMisuse.code()]);
  }
}
