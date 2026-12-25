//! The `type_defaults` tree: each `Default` holds what the schema says, compiled and run.

use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  facts_types::Cents,
  type_defaults::app::{Circle, Color, NamedValue, NoDefault, Page, Settings, ShapeValue},
};

/// `circle` is the one named `name`, with every other field at its default.
fn is_circle(circle: &Circle, name: &str) {
  assert_eq!(circle.name(), name);
  assert_eq!(circle.radius().to_bits(), 1.0f64.to_bits());
  assert_eq!(circle.fill(), Color::Green);
}

#[test]
fn a_struct_is_at_the_schemas_defaults() {
  let settings = Settings::default();
  // The Rust type's own is zero.
  assert_eq!(Cents::default(), Cents(0));
  assert_eq!(settings.wait(), Cents(30));
  let ShapeValue::Circle(shape) = settings.shape();
  is_circle(shape, "");
  let NamedValue::Circle(named) = settings.named();
  is_circle(named, "named");
  is_circle(settings.last(), "unit");
  // The literal's is the schema's, and the type's own is what `new` starts at.
  assert_eq!(settings.page().count(), 5);
  assert_eq!(settings.first().count(), 7);
  assert!(settings.first().sizes().is_empty());
  assert_eq!(Page::default().count(), 7);
}

#[test]
fn a_types_default_is_no_parameters() {
  is_circle(
    &Circle::new(Utf8Bytes::from_static("given"), Color::Green),
    "given",
  );
  assert_eq!(Color::default(), Color::Green);
}

#[test]
fn a_cleared_field_is_at_its_types_default() {
  let mut circle = Circle::new(Utf8Bytes::from_static("given"), Color::Red);
  circle.clear_fill();
  assert_eq!(circle.fill(), Color::Green);

  let mut none = NoDefault::new(Utf8Bytes::from_static("1"), Color::Red);
  none.clear_color();
  assert_eq!(none.color(), Color::Green);
}
