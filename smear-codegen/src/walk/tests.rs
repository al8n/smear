use smear_compiler::graphqlx::{
  Analysis, Def, DefId, DefKind, Layout, Limits, Model, Namespace, Options, Origin, Package,
  SourceFile, Tier, analyze as analyze_packages, schema,
};
use syn::parse_quote;
use tokora::diagnostic::{Diagnose, Location, Severity};

use super::{Disposition, LeftOut};
use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Item, Items, Output,
  test_support::{Markers, analyze, begin, generate, generate_with},
};

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The definition `canonical` names in the type namespace.
fn type_def<'m>(model: &'m Model, canonical: &str) -> Def<'m> {
  let id = model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"));
  model.def(id)
}

/// `output`'s file, which must have been written, parsed.
fn parsed(output: &Output) -> syn::File {
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  syn::parse_file(file).expect("the file parses")
}

/// The items of the `pub mod` among `items` named `name`.
fn module<'f>(items: &'f [syn::Item], name: &str) -> &'f [syn::Item] {
  items
    .iter()
    .find_map(|item| match item {
      syn::Item::Mod(module) if module.ident == name => {
        module.content.as_ref().map(|(_, items)| items.as_slice())
      }
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `pub mod {name}`"))
}

/// The names of the structs among `items`, in order.
fn structs(items: &[syn::Item]) -> Vec<String> {
  items
    .iter()
    .filter_map(|item| match item {
      syn::Item::Struct(item) => Some(item.ident.to_string()),
      _ => None,
    })
    .collect()
}

/// Generates `analysis` with the generator that marks scalars and directives, which must write a
/// file and report nothing: what `extra_items` was called for, and the file.
fn marked(analysis: &Analysis) -> (Vec<String>, syn::File) {
  let markers = Markers::new(waive_query_root());
  let output = generate_with(&markers, analysis);
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  (markers.called(), parsed(&output))
}

#[test]
fn built_in_definitions_are_skipped_even_when_extended() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "directive @tag on SCALAR\nextend scalar string @tag\n",
  )]);
  let model = analysis.model();
  let string = model.def(model.builtins().string());
  let (tables, _) = begin(&analysis, &waive_query_root());
  assert_eq!(tables.disposition(string.id()), Disposition::Skip);

  let (called, file) = marked(&analysis);
  assert_eq!(called, ["tag"]);
  assert_eq!(structs(module(&file.items, "app")), ["tagMarker"]);
}

#[test]
fn introspection_types_are_skipped() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "directive @tag on OBJECT\nextend type __Type @tag\n",
  )]);
  let meta = type_def(analysis.model(), "^::core::__Type");
  let (tables, _) = begin(&analysis, &waive_query_root());
  assert_eq!(tables.disposition(meta.id()), Disposition::Skip);

  let (called, _) = marked(&analysis);
  assert_eq!(called, ["tag"]);
}

#[test]
fn metadata_is_left_out_in_silence() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "directive @d(x: Meta) on OBJECT\ninput Meta { a: Int }\n",
  )]);
  let meta = type_def(analysis.model(), "^::app::Meta");
  assert!(meta.is_metadata());
  let (tables, _) = begin(&analysis, &waive_query_root());
  assert_eq!(
    tables.disposition(meta.id()),
    Disposition::LeftOut(LeftOut::Metadata)
  );

  let (called, _) = marked(&analysis);
  assert_eq!(called, ["d"]);
}

#[test]
fn an_input_object_that_can_hold_a_typeref_is_left_out_with_a_warning() {
  // `FIELD` is an executable location, so neither input object is compile-time metadata.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "directive @d(r: WithRef) on FIELD\ninput WithRef { t: TypeRef }\n\
     input Outer { w: WithRef }\ndirective @e(o: Outer) on FIELD\n",
  )]);
  let model = analysis.model();
  let with_ref = type_def(model, "^::app::WithRef");
  let outer = type_def(model, "^::app::Outer");
  assert!(!with_ref.is_metadata() && !outer.is_metadata());

  let markers = Markers::new(waive_query_root());
  let output = generate_with(&markers, &analysis);
  let mut left_out: Vec<Location> = Vec::new();
  for diagnostic in output.diagnostics() {
    assert_eq!(diagnostic.code(), DiagnosticKind::LeftOut.code());
    assert_eq!(diagnostic.severity(), Severity::Warning);
    left_out.push(diagnostic.primary());
  }
  assert_eq!(left_out, [with_ref.location(), outer.location()]);
  assert_eq!(markers.called(), ["d", "e"]);
  assert!(output.file().is_some(), "a warning stops no file");
}

#[test]
fn what_can_hold_a_typeref_is_smears_reach() {
  // A scalar that is no collection hides its arguments, so `Filter` holds no `TypeRef`, though
  // `Binding` does: it is emitted, and refused as unsupported in this release, never left out with
  // a warning. Its neighbours: a list's element, a collection's argument and an input object's
  // argument that its values hold reach `Binding`; an argument only a directive applied to the
  // input object names does not.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Binding { t: TypeRef }\n\
     scalar Token<T>\n\
     input Filter { value: Token<Binding> }\n\
     input Outer { f: Filter }\n\
     input Listed { b: [Binding] }\n\
     input Mapped { m: HashMap<string, Binding> }\n\
     input Wrap<T> { v: T }\n\
     input Wrapped { w: Wrap<Binding> }\n\
     directive @tag<T> on INPUT_OBJECT\n\
     input Empty<T> @tag<T> { n: Int }\n\
     input Phantom { e: Empty<Binding> }\n\
     union Either = Binding | Filter\n\
     input Chosen { e: Either }\n",
  )]);
  let reported: Vec<_> = analysis
    .diagnostics()
    .iter()
    .map(|diagnostic| diagnostic.code())
    .collect();
  assert_eq!(reported, [schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let model = analysis.model();
  let (tables, _) = begin(&analysis, &waive_query_root());
  let left_out = |name: &str| {
    let def = type_def(model, &format!("^::app::{name}"));
    tables.disposition(def.id()) == Disposition::LeftOut(LeftOut::TypeRef)
  };
  for name in ["Binding", "Listed", "Mapped", "Wrapped", "Either", "Chosen"] {
    assert!(left_out(name), "`{name}` can hold a `TypeRef`");
  }
  for name in ["Filter", "Outer", "Phantom", "Wrap", "Empty"] {
    assert!(!left_out(name), "`{name}` holds no `TypeRef`");
  }

  // Each input object is left out exactly when smear's answer holds it.
  let holders: Vec<DefId> = analysis
    .type_ref_holders()
    .into_iter()
    .map(|(def, _)| def)
    .collect();
  for id in model.defs() {
    let def = model.def(id);
    if def.kind() == DefKind::InputObject && def.origin() == Origin::User {
      assert_eq!(
        tables.disposition(id) == Disposition::LeftOut(LeftOut::TypeRef),
        holders.contains(&id),
        "`{}`",
        def.name()
      );
    }
  }

  // `Filter` reaches its hook (not left out with a warning), and its unmapped scalar field is
  // reported as `unmapped-type`.
  let output = generate(&analysis, &waive_query_root());
  let filter = type_def(model, "^::app::Filter");
  let value_ty = model
    .type_expr(
      model
        .member(filter.input_fields().into_iter().next().unwrap())
        .ty()
        .unwrap(),
    )
    .location();
  assert!(
    output.diagnostics().iter().any(|diagnostic| {
      diagnostic.code() == DiagnosticKind::UnmappedType.code() && diagnostic.primary() == value_ty
    }),
    "{:#?}",
    output.diagnostics()
  );
  assert!(
    !output.diagnostics().iter().any(|diagnostic| {
      diagnostic.code() == DiagnosticKind::LeftOut.code()
        && diagnostic.primary() == filter.location()
    }),
    "{:#?}",
    output.diagnostics()
  );
  assert!(output.file().is_none());
}

#[test]
fn generic_interfaces_and_generic_markers_are_unsupported() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "interface Node<T> { id: ID  v: T }\ninterface Mark<T> @marker\n",
  )]);
  let model = analysis.model();
  let output = generate(&analysis, &waive_query_root());
  for name in ["Node", "Mark"] {
    let at = type_def(model, &format!("^::app::{name}")).location();
    assert!(
      output.diagnostics().iter().any(|diagnostic| {
        diagnostic.code() == DiagnosticKind::Unsupported.code() && diagnostic.primary() == at
      }),
      "`{name}` is not unsupported: {:#?}",
      output.diagnostics()
    );
  }
  assert!(output.file().is_none());
}

#[test]
fn extra_items_reach_scalars_and_directives() {
  let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files([
    SourceFile::new("schema.graphqlx", "directive @audit on FIELD_DEFINITION\n"),
    SourceFile::new("models/money.graphqlx", "scalar Money\n"),
  ]);
  let analysis = analyze_packages(&root, &[], &Limits::new(), &Options::new());
  let (called, file) = marked(&analysis);
  assert_eq!(called, ["audit", "Money"]);

  let app = module(&file.items, "app");
  assert_eq!(structs(app), ["auditMarker"]);
  assert_eq!(structs(module(app, "models")), ["MoneyMarker"]);
}

/// A generator that marks each scalar and directive, and closes the root module with one item of
/// its own.
struct Program {
  markers: Markers,
}

impl Generator for Program {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    self.markers.options()
  }

  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self.markers.extra_items(cx, def)
  }

  fn program(&self, cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    assert_eq!(
      cx.module(),
      None,
      "`program` runs at the tree's root module"
    );
    let source = model
      .package(model.root_package())
      .sources()
      .into_iter()
      .next()
      .expect("every package has its package source");
    let at = Location::entire(source.get());
    Items::new().with(Item::syn(
      at,
      parse_quote!(
        pub const PROGRAM: () = ();
      ),
    ))
  }
}

#[test]
fn program_items_close_the_root_module() {
  let analysis = analyze(&[("schema.graphqlx", "scalar Money\n")]);
  let generator = Program {
    markers: Markers::new(waive_query_root()),
  };
  let file = parsed(&generate_with(&generator, &analysis));
  let shapes: Vec<String> = file
    .items
    .iter()
    .map(|item| match item {
      syn::Item::Enum(item) => format!("enum {}", item.ident),
      syn::Item::Mod(item) => format!("mod {}", item.ident),
      syn::Item::Const(item) => format!("const {}", item.ident),
      other => panic!("an unexpected item: {other:?}"),
    })
    .collect();
  assert_eq!(shapes, ["enum Scope", "mod app", "const PROGRAM"]);
  assert_eq!(structs(module(&file.items, "app")), ["MoneyMarker"]);
}
