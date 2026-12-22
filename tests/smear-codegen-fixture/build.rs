use std::{env, fs, path::Path, thread};

use smear_codegen::{
  Base, BaseForm, CodegenOptions, Derives, ExternPackage, GenCx, Generator, HeldType, Item, Items,
  Plan, Run, TypeInfo,
  build::{self, Directory, Schema},
  generate_run,
  graphqlx::{Def, DefId, Layout, Limits, MemberId, Namespace, Options, Tier, schema},
  syn::parse_quote,
};

/// The generator of the `planned` tree, which adds what the plan holds an `Author` as.
struct Planned(CodegenOptions);

impl Generator for Planned {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "Author" {
      return Items::new();
    }
    Items::new().with(Item::syn(
      def.location(),
      parse_quote! {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub struct AuthorRef(pub u64);
      },
    ))
  }
}

/// The text of the `planned` tree: a run by a plan, which needs the stack `generate` states.
fn planned(directory: &Directory) -> String {
  let generator = Planned(CodegenOptions::new());
  let package = directory.package();
  let packages = Schema::new(&generator, &package, &[]);
  let analysis = packages.analyze(&Limits::new(), &Options::new());
  let model = analysis.model();
  let def = |name: &str| -> DefId {
    model
      .lookup(Namespace::Type, format!("^::planned::{name}"))
      .unwrap_or_else(|| panic!("no type `{name}`"))
  };
  let field = |owner: &str, name: &str| -> MemberId {
    model
      .def(def(owner))
      .fields()
      .into_iter()
      .find(|&id| model.member(id).name() == name)
      .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
  };

  let mut plan = Plan::new(&analysis);
  plan
    .at(parse_quote!(crate::planned))
    .skip(def("Query"))
    .leave_out(field("Author", "posts"))
    .leave_out(field("Post", "related"))
    .leave_out(field("Links", "posts"))
    .hold_as(
      def("Author"),
      HeldType::beside(parse_quote!(AuthorRef)).with_info(TypeInfo::new().with_copy(true)),
    );
  let output = generate_run(
    Run::new(&generator).with_plan(plan),
    &analysis,
    &packages.bind(&analysis),
  );
  let (file, diagnostics) = output.into_parts();
  file.unwrap_or_else(|| panic!("the `planned` tree: {diagnostics:#?}"))
}

fn main() -> Result<(), build::Failed> {
  // 1. `app`: GraphQLx, Directory layout, with a `models/` submodule and every kind C1–C4 emit.
  let app_dir = Directory::read("app", "schemas/app", Layout::Directory, Tier::Std)
    .expect("schemas/app is readable");
  app_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let app_opts = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let app_gen = Base::new(app_opts);
  let app_pkg = app_dir.package();
  let app_schema = Schema::new(&app_gen, &app_pkg, &[]);
  build::write(&app_schema, &Limits::new(), &Options::new(), "app.rs")?;

  // 2. `legacy`: GraphQL, Flat layout, File form.
  let legacy_dir = Directory::read("legacy", "schemas/legacy", Layout::Flat, Tier::Std)
    .expect("schemas/legacy is readable");
  legacy_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let legacy_opts = CodegenOptions::new().with_base_form(BaseForm::File);
  let legacy_gen = Base::new(legacy_opts);
  let legacy_pkg = legacy_dir.package();
  let legacy_schema = Schema::new(&legacy_gen, &legacy_pkg, &[]);
  build::write(&legacy_schema, &Limits::new(), &Options::new(), "legacy.rs")?;

  // 3. `names`: Review Focus 2 — Rust keywords, prelude types, primitives, `str` module, and
  // dependency packages named `vitrina` and `packvec`.
  let names_dir = Directory::read("names", "schemas/names/root", Layout::Directory, Tier::Std)
    .expect("schemas/names/root is readable")
    .with_dependencies(["vitrina", "packvec"]);
  let vitrina_dir = Directory::read("vitrina", "schemas/names/vitrina", Layout::Flat, Tier::Std)
    .expect("schemas/names/vitrina is readable");
  let packvec_dir = Directory::read("packvec", "schemas/names/packvec", Layout::Flat, Tier::Std)
    .expect("schemas/names/packvec is readable");
  names_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  vitrina_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  packvec_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let names_opts = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let names_gen = Base::new(names_opts);
  let names_pkg = names_dir.package();
  let dep_pkgs = [vitrina_dir.package(), packvec_dir.package()];
  let names_schema = Schema::new(&names_gen, &names_pkg, &dep_pkgs);
  build::write(&names_schema, &Limits::new(), &Options::new(), "names.rs")?;

  // 4. `generic`: E16's Part 1 generic items, CG2's default fixture, and map/set collections.
  let generic_dir = Directory::read("generic", "schemas/generic", Layout::Flat, Tier::Std)
    .expect("schemas/generic is readable");
  generic_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let generic_gen = Base::new(CodegenOptions::new());
  let generic_pkg = generic_dir.package();
  let generic_schema = Schema::new(&generic_gen, &generic_pkg, &[]);
  build::write(
    &generic_schema,
    &Limits::new(),
    &Options::new(),
    "generic.rs",
  )?;

  // 5. `routes`: each form of a Rust type string, beside items and a type parameter that share a
  // name with what the strings mean.
  let routes_dir = Directory::read("routes", "schemas/routes", Layout::Flat, Tier::Std)
    .expect("schemas/routes is readable");
  routes_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let routes_gen = Base::new(CodegenOptions::new());
  let routes_pkg = routes_dir.package();
  let routes_schema = Schema::new(&routes_gen, &routes_pkg, &[]);
  build::write(&routes_schema, &Limits::new(), &Options::new(), "routes.rs")?;

  // 6. `patch`: an input object whose fields tell absent from null, read and written by serde.
  let patch_dir = Directory::read("patch", "schemas/patch", Layout::Flat, Tier::Std)
    .expect("schemas/patch is readable");
  patch_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let patch_derives = Derives::new().with_structs([
    parse_quote!(Debug),
    parse_quote!(Clone),
    parse_quote!(PartialEq),
    parse_quote!(::serde::Serialize),
    parse_quote!(::serde::Deserialize),
  ]);
  let patch_opts = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_derives(patch_derives);
  let patch_gen = Base::new(patch_opts);
  let patch_pkg = patch_dir.package();
  let patch_schema = Schema::new(&patch_gen, &patch_pkg, &[]);
  build::write(&patch_schema, &Limits::new(), &Options::new(), "patch.rs")?;

  // 7. `borrowed`: a tree that names the items `smear-codegen-ops` holds, at arguments that are
  // foreign to both crates.
  let borrowed_dir = Directory::read("borrowed", "schemas/borrowed", Layout::Flat, Tier::Std)
    .expect("schemas/borrowed is readable")
    .with_dependencies(["ops"]);
  let ops_dir = Directory::read(
    "ops",
    "../smear-codegen-ops/schemas/ops",
    Layout::Flat,
    Tier::Std,
  )
  .expect("the schemas of `smear-codegen-ops` are readable");
  borrowed_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  ops_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let borrowed_opts = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_extern_packages([ExternPackage::new(
      "ops",
      parse_quote!(::smear_codegen_ops::schema::ops),
    )]);
  let borrowed_gen = Base::new(borrowed_opts);
  let borrowed_pkg = borrowed_dir.package();
  let ops_pkgs = [ops_dir.package()];
  let borrowed_schema = Schema::new(&borrowed_gen, &borrowed_pkg, &ops_pkgs);
  build::write(
    &borrowed_schema,
    &Limits::new(),
    &Options::new(),
    "borrowed.rs",
  )?;

  // 8. `planned`: a tree by a plan, which no build helper takes.
  let planned_dir = Directory::read("planned", "schemas/planned", Layout::Flat, Tier::Std)
    .expect("schemas/planned is readable");
  planned_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let planned_text = thread::Builder::new()
    .stack_size(build::STACK)
    .spawn(move || planned(&planned_dir))
    .expect("the thread starts")
    .join()
    .expect("the `planned` tree is generated");
  let out = env::var_os("OUT_DIR").expect("cargo sets `OUT_DIR`");
  fs::write(Path::new(&out).join("planned.rs"), planned_text).expect("`OUT_DIR` is writable");

  // 9. `facts`: what `@rust` says of types of the fixture's own.
  let facts_dir = Directory::read("facts", "schemas/facts", Layout::Flat, Tier::Std)
    .expect("schemas/facts is readable");
  facts_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let facts_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let facts_pkg = facts_dir.package();
  let facts_schema = Schema::new(&facts_gen, &facts_pkg, &[]);
  build::write(&facts_schema, &Limits::new(), &Options::new(), "facts.rs")?;

  Ok(())
}
