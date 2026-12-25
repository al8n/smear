//! The `registered` trees: a scalar, a definition and a route that the build registers from Rust,
//! over a GraphQLx root and over a GraphQL one.

use smear_codegen_fixture::facts_types::Cents;

#[test]
fn a_registration_reaches_a_graphqlx_schema() {
  use smear_codegen_fixture::registered::{registered::Line, shop::Unit};

  let line = Line::new();
  assert_eq!(line.price(), Cents(5));
  assert_eq!(line.unit(), Unit::Pair);
  let name: &String = line.name_ref();
  assert_eq!(name, "item");
}

#[test]
fn a_registration_reaches_a_graphql_schema() {
  use smear_codegen_fixture::registered_graphql::registered::{Line, Unit};

  let line = Line::new();
  assert_eq!(line.price(), Cents(5));
  assert_eq!(line.unit(), Unit::Pair);
  let name: &String = line.name_ref();
  assert_eq!(name, "item");
}
