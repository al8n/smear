use smear_codegen::{
  Base, BaseForm, CodegenOptions, Derives,
  build::{self, Directory, Schema},
  graphqlx::{Layout, Limits, Options, Tier, schema},
  syn::parse_quote,
};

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

  Ok(())
}
