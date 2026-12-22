//! The manifest names every option.

/// The setters with no key, each with why.
const WITHOUT: [(&str, &str); 9] = [
  (
    "with_type_facts",
    "a scalar's `@rust` in the schema says the same",
  ),
  ("with_view", "a fact of `with_type_facts`"),
  ("with_const_view", "a fact of `with_type_facts`"),
  ("with_copy", "a fact of `with_type_facts`"),
  ("with_literal", "a fact of `with_type_facts`"),
  ("with_const_literal", "a fact of `with_type_facts`"),
  ("with_collection", "a fact of `with_type_facts`"),
  ("with_default", "a fact of `with_type_facts`"),
  ("with_field_attr", "a fact of `with_type_facts`"),
];

/// The public setters `source` declares.
fn setters(source: &str) -> impl Iterator<Item = &str> {
  source.lines().filter_map(|line| {
    let line = line.trim_start();
    let rest = line
      .strip_prefix("pub fn ")
      .or_else(|| line.strip_prefix("pub const fn "))?;
    let end = rest.find(|one: char| !(one == '_' || one.is_ascii_alphanumeric()))?;
    Some(&rest[..end]).filter(|name| name.starts_with("with_"))
  })
}

#[test]
fn every_option_has_a_key() {
  let manifest = include_str!("../src/manifest.rs");
  // A setter is used where its name stands whole.
  let used = |setter: &str| {
    manifest
      .split(|one: char| !(one == '_' || one.is_ascii_alphanumeric()))
      .any(|word| word == setter)
  };
  let sources = [
    include_str!("../../smear-codegen/src/options.rs"),
    include_str!("../../smear-compiler/src/graphqlx/options.rs"),
    include_str!("../../smear-compiler/src/graphqlx/limits.rs"),
  ];
  for source in sources {
    assert!(setters(source).next().is_some());
    for setter in setters(source) {
      let excused = WITHOUT.iter().any(|(name, _)| *name == setter);
      assert_ne!(used(setter), excused, "`{setter}`");
    }
  }
}
