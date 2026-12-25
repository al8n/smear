use smear_codegen_fixture::constants::app;

/// A constant of the schema in a `const` of this crate's own.
const HERE: i32 = app::LIMIT;
const CALLED: i32 = app::limit();

#[test]
fn a_constant_stands_where_rust_asks_for_one() {
  assert_eq!((HERE, CALLED), (10, 10));
  let named = |limit: i32| match limit {
    app::LIMIT => "the limit",
    _ => "another",
  };
  assert_eq!((named(10), named(11)), ("the limit", "another"));
}

#[test]
fn a_function_answers_each_constant() {
  assert_eq!(app::region().as_str(), "us-east-1");
  let region = app::REGION;
  assert_eq!(region.as_str(), "us-east-1");
  assert_eq!(app::sizes(), [1, 10]);
  assert!(app::empty().is_empty());
  assert_eq!(app::counts().get("a"), Some(&Some(1)));
  assert_eq!(app::none(), None);
  assert_eq!(app::accent(), app::Color::Green);
  assert_eq!(app::first().limit(), 10);
  assert_eq!(app::moving().sizes(), &[1]);
}

#[test]
fn a_constant_of_the_module_is_no_parameter_of_new() {
  assert_eq!(app::Page::new(3).limit(), 3);
}
