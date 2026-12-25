//! The `switches` tree: `default_impls`, `schema_defaults` and `display`, compiled and run.

use smear_codegen_fixture::switches::switches::{Color, Opts, Query};

#[test]
fn a_default_has_one_source() {
  let (by_default, by_new) = (Opts::default(), Opts::new());
  assert_eq!(by_default.limit(), by_new.limit());
  assert_eq!(by_default.color(), by_new.color());
  assert_eq!(by_default.tags(), by_new.tags());
  assert_eq!(by_default.s(), by_new.s());
  assert_eq!(by_new.limit(), Opts::default_limit());
  match by_new.limit() {
    Opts::DEFAULT_LIMIT => {}
    other => panic!("not the constant: {other}"),
  }
}

#[test]
fn a_cleared_struct_takes_the_schemas_defaults() {
  let mut opts = Opts::new();
  opts.set_limit(1);
  let mut query = Query::default();
  query.set_opts(opts);
  assert_eq!(query.opts().limit(), 1);
  query.clear_opts();
  assert_eq!(query.opts().limit(), Opts::DEFAULT_LIMIT);
}

#[test]
fn an_enum_is_read_from_its_value_names() {
  assert_eq!("RED".parse::<Color>().expect("a value name"), Color::Red);
  assert_eq!(Color::Green.to_string(), "GREEN");
  let error = Color::try_from("red").expect_err("no value name");
  assert!(error.to_string().contains("red"), "{error}");
}
