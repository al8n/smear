use smear_codegen::{
  Base, CodegenOptions, ExternPackage,
  build::{self, Directory, Schema},
  graphqlx::{Layout, Limits, Options, Tier, schema},
  syn::parse_quote,
};

fn main() -> Result<(), build::Failed> {
  let directory = Directory::read("ops", "schemas/ops", Layout::Flat, Tier::Std)
    .expect("schemas/ops is readable");
  directory
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let options = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_extern_packages([ExternPackage::new(
      "ops",
      parse_quote!(::smear_codegen_ops::schema::ops),
    )]);
  let generator = Base::new(options);
  let package = directory.package();
  let ops = Schema::new(&generator, &package, &[]);
  build::write(&ops, &Limits::new(), &Options::new(), "ops.rs")?;
  Ok(())
}
