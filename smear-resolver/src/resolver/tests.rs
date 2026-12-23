use core::{any::Any, error::Error, fmt};

use super::{Cx, Parts, Want, Wanted, line};
use crate::{Failure, Resolver};

struct Shop;

impl Resolver for Shop {
  type Context = String;
  type Error = Failure;
}

fn visitor() -> String {
  "Ada".into()
}

/// The names that a build puts on what is wanted of a `Product`.
#[derive(Clone, Copy)]
struct ProductWant<'w>(Want<'w>);

impl<'w> From<Want<'w>> for ProductWant<'w> {
  fn from(want: Want<'w>) -> Self {
    Self(want)
  }
}

impl<'w> ProductWant<'w> {
  fn id(self) -> bool {
    self.0.has(0)
  }

  fn price(self) -> Option<Want<'w>> {
    self.0.below(2)
  }
}

/// `{ price { currency } }`: the field 2, and below it the field 1.
struct Selected(&'static [(u32, Selected)]);

const PRICE: Selected = Selected(&[(2, Selected(&[(1, Selected(&[]))]))]);

impl Wanted for Selected {
  fn has(&self, field: u32) -> bool {
    self.0.iter().any(|(number, _)| *number == field)
  }

  fn below(&self, field: u32) -> Option<&dyn Wanted> {
    let (_, below) = self.0.iter().find(|(number, _)| *number == field)?;
    (!below.0.is_empty()).then_some(below)
  }
}

#[derive(Clone, Debug, PartialEq)]
struct Headers(u8);

impl Parts for Headers {
  fn part(&self, part: &mut dyn Any) {
    if let Some(headers) = part.downcast_mut() {
      *headers = Some(self.clone());
    }
  }
}

#[test]
fn a_test_lends_a_context_and_wants_everything() {
  let visitor = visitor();
  let cx: Cx<'_, Shop> = Cx::of(&visitor);
  assert_eq!(cx.context(), "Ada");
  let below = cx.want().below(7).and_then(|want| want.below(1));
  assert!(cx.want().has(90) && below.is_some_and(|want| want.has(3)));
  assert_eq!(cx.part::<Headers>(), None);
  let named: Cx<'_, Shop, ProductWant<'_>> = Cx::of(&visitor);
  assert!(named.want().id() && named.want().price().is_some());
}

#[test]
fn a_build_puts_names_on_what_is_wanted() {
  let visitor = visitor();
  let cx: Cx<'_, Shop> = Cx {
    context: &visitor,
    parts: &Headers(1),
    want: Want(&PRICE),
  };
  let named: Cx<'_, Shop, ProductWant<'_>> = cx.wanting();
  let price = named.want().price().expect("it is wanted");
  assert!(!named.want().id());
  assert_eq!(
    (price.has(0), price.has(1), price.below(1).is_some()),
    (false, true, false)
  );
  assert_eq!(
    (named.context().as_str(), named.part()),
    ("Ada", Some(Headers(1)))
  );
}

#[test]
fn a_part_is_there_over_one_transport_and_by_its_type() {
  let visitor = visitor();
  let cx: Cx<'_, Shop> = Cx {
    context: &visitor,
    parts: &Headers(3),
    want: Want(&PRICE),
  };
  assert_eq!(cx.part::<Headers>(), Some(Headers(3)));
  assert_eq!(cx.part::<u8>(), None);
}

#[test]
fn a_view_begins_with_a_clone_of_who_asks() {
  assert_eq!(Shop.begin(&visitor()), "Ada");
}

#[test]
fn what_is_printed_does_not_say_who_asks() {
  let visitor = visitor();
  let cx: Cx<'_, Shop> = Cx::of(&visitor);
  assert_eq!(format!("{cx:?} {:?}", cx.want()), "Cx { .. } Want { .. }");
}

#[derive(Debug)]
struct Wrapped(&'static str, Option<Box<Wrapped>>);

impl fmt::Display for Wrapped {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl Error for Wrapped {
  fn source(&self) -> Option<&(dyn Error + 'static)> {
    self.1.as_ref().map(|source| &**source as _)
  }
}

#[test]
fn a_report_is_one_line_with_every_cause() {
  let error = Wrapped(
    "no reviews",
    Some(Box::new(Wrapped(
      "no reply",
      Some(Box::new(Wrapped("timed out", None))),
    ))),
  );
  assert_eq!(
    line("Product.reviews", &error),
    "Product.reviews: no reviews: no reply: timed out"
  );
  assert_eq!(
    line("Query.product", &Wrapped("no disk", None)),
    "Query.product: no disk"
  );
  // An error's own text neither begins another line nor steers a terminal.
  assert_eq!(
    line("Query.product", &Wrapped("no\r\ndisk\u{1b}[2J", None)),
    "Query.product: no  disk [2J"
  );
}

/// An error that is its own source.
#[derive(Debug)]
struct Round;

impl fmt::Display for Round {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("round")
  }
}

impl Error for Round {
  fn source(&self) -> Option<&(dyn Error + 'static)> {
    Some(self)
  }
}

#[test]
fn a_report_of_sources_without_end_ends() {
  assert_eq!(
    line("Query.a", &Round),
    format!("Query.a{}", ": round".repeat(32))
  );
}

/// What a call lends goes with the future of its resolver.
const _: () = {
  const fn sent<T: Send + Copy>() {}
  sent::<Cx<'_, Shop>>();
  sent::<Cx<'_, Shop, ProductWant<'_>>>();
};
