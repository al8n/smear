//! The `facts` tree: what `@rust` says of types of the fixture's own, compiled and run.

use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  facts::facts::{Page, Price},
  facts_types::{Cents, Table},
};

/// `new` is `const` when every constructor it calls is.
const PRICE: Price = Price::new();

#[test]
fn each_getter_answers_what_is_recorded() {
  assert_eq!(PRICE.amount(), Cents(5));

  let mut page = Page::new(Table::default());
  assert_eq!(page.home(), "https://a.example");
  assert_eq!(page.price(), Cents(5));
  assert_eq!(page.tagged().0, "x");
  assert_eq!(page.insert_row(Utf8Bytes::from("a"), 1), None);
  assert_eq!(page.table().0.len(), 1);
}
