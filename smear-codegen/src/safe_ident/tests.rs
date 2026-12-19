use super::SafeIdent;

/// `name`'s spelling as a type's, or `None`.
fn written(name: &str) -> Option<String> {
  SafeIdent::as_written(name).map(|safe| safe.ident().to_string())
}

/// `name`'s spelling as a module's, or `None`.
fn snake(name: &str) -> Option<String> {
  SafeIdent::snake_case(name).map(|safe| safe.ident().to_string())
}

/// `name`'s spelling as a variant's, or `None`.
fn upper_camel(name: &str) -> Option<String> {
  SafeIdent::upper_camel_case(name).map(|safe| safe.ident().to_string())
}

#[test]
fn a_name_rust_takes_is_spelled_as_it_is() {
  for name in ["Foo", "foo", "_foo", "Foo_1", "self_", "Self_"] {
    assert_eq!(written(name).as_deref(), Some(name));
  }
  assert_eq!(snake("FooBar").as_deref(), Some("foo_bar"));
  assert_eq!(upper_camel("IN_PROGRESS").as_deref(), Some("InProgress"));
}

#[test]
fn a_keyword_a_raw_identifier_spells_is_written_raw() {
  for name in [
    "type", "gen", "async", "try", "match", "dyn", "yield", "abstract",
  ] {
    assert_eq!(written(name), Some(format!("r#{name}")));
  }
  assert_eq!(snake("Type").as_deref(), Some("r#type"));
  assert_eq!(snake("Gen").as_deref(), Some("r#gen"));
}

#[test]
fn a_name_no_raw_identifier_spells_takes_an_underscore() {
  for (name, spelled) in [
    ("self", "self_"),
    ("Self", "Self_"),
    ("super", "super_"),
    ("crate", "crate_"),
    ("_", "__"),
  ] {
    assert_eq!(written(name).as_deref(), Some(spelled), "{name}");
  }
  // In snake_case, `Self` is `self`, and snake_case leaves nothing of `_`.
  assert_eq!(snake("Self").as_deref(), Some("self_"));
  assert_eq!(snake("_").as_deref(), Some("__"));
  assert_eq!(snake("Crate").as_deref(), Some("crate_"));
  assert_eq!(upper_camel("Self").as_deref(), Some("Self_"));
  assert_eq!(upper_camel("self").as_deref(), Some("Self_"));
  assert_eq!(upper_camel("_").as_deref(), Some("__"));
}

#[test]
fn the_original_name_is_kept_and_equality_is_the_spellings() {
  let renamed = SafeIdent::snake_case("Self").expect("a spelling");
  assert_eq!(renamed.original(), "Self");
  assert_eq!(renamed, SafeIdent::as_written("self").expect("a spelling"));
  assert_ne!(renamed, SafeIdent::as_written("Self").expect("a spelling"));
  assert_eq!(written(""), None);
  assert_eq!(written("1a"), None);
}
