use packvec::Utf8Bytes;
use smear_codegen_fixture::patch::patch::Patch;
use vitrina::Presence;

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

#[test]
fn absent_null_and_a_value_are_read_and_written_apart() {
  for (json, bio) in [
    (r#"{"id":"1"}"#, Presence::Absent),
    (r#"{"id":"1","bio":null}"#, Presence::Null),
    (r#"{"id":"1","bio":"x"}"#, Presence::Value("x")),
  ] {
    let patch: Patch = serde_json::from_str(json).expect(json);
    assert_eq!(patch.id(), "1");
    assert_eq!(patch.bio(), bio, "{json}");
    assert_eq!(serde_json::to_string(&patch).expect(json), json);
  }

  // Every other kind of field, a self-reference and its box included.
  let json = r#"{"id":"1","limit":null,"tags":["a","b"],"parent":{"id":"2","limit":3}}"#;
  let patch: Patch = serde_json::from_str(json).expect(json);
  assert_eq!(
    patch,
    Patch::new(text("1"))
      .maybe_with_limit(Presence::Null)
      .with_tags(vec![text("a"), text("b")])
      .with_parent(Box::new(Patch::new(text("2")).with_limit(3)))
  );
  assert_eq!(serde_json::to_string(&patch).expect(json), json);
}

#[test]
fn a_string_field_has_every_method() {
  let mut patch = Patch::new(text("1"));
  assert_eq!(patch.bio(), Presence::Absent);

  patch.set_bio(text("a"));
  assert_eq!(patch.bio(), Presence::Value("a"));
  assert_eq!(patch.bio_ref(), Presence::Value(&text("a")));
  if let Presence::Value(bio) = patch.bio_mut() {
    *bio = text("b");
  }
  assert_eq!(patch.bio(), Presence::Value("b"));
  if let Presence::Value(bio) = patch.bio_ref_mut() {
    *bio = text("c");
  }
  assert_eq!(patch.bio(), Presence::Value("c"));

  patch.maybe_set_bio(Presence::Null);
  assert!(patch.bio().is_null());
  patch.update_bio(|bio| *bio = Presence::Value(text("d")));
  assert_eq!(patch.take_bio(), Presence::Value(text("d")));
  assert!(patch.bio().is_absent());
  patch.set_bio(text("e")).clear_bio();
  assert!(patch.bio().is_absent());

  let patch = patch.with_bio(text("f"));
  assert_eq!(patch.bio(), Presence::Value("f"));
  let patch = patch.without_bio();
  assert!(patch.bio().is_absent());
  let patch = patch.maybe_with_bio(Presence::Value(text("g")));
  assert_eq!(patch.into_bio(), Presence::Value(text("g")));
}

#[test]
fn an_int_field_has_every_method() {
  let mut patch = Patch::new(text("1"));
  assert_eq!(patch.limit(), Presence::Absent);

  patch.set_limit(1);
  assert_eq!(patch.limit(), Presence::Value(1));
  assert_eq!(patch.limit_ref(), Presence::Value(&1));
  if let Presence::Value(limit) = patch.limit_mut() {
    *limit += 1;
  }
  assert_eq!(patch.limit(), Presence::Value(2));
  if let Presence::Value(limit) = patch.limit_ref_mut() {
    *limit += 1;
  }
  assert_eq!(patch.limit(), Presence::Value(3));

  patch.maybe_set_limit(Presence::Null);
  assert!(patch.limit().is_null());
  patch.update_limit(|limit| *limit = Presence::Value(4));
  assert_eq!(patch.take_limit(), Presence::Value(4));
  assert!(patch.limit().is_absent());
  patch.set_limit(5).clear_limit();
  assert!(patch.limit().is_absent());

  let patch = patch.with_limit(6);
  assert_eq!(patch.limit(), Presence::Value(6));
  let patch = patch.without_limit();
  assert!(patch.limit().is_absent());
  let patch = patch.maybe_with_limit(Presence::Value(7));
  assert_eq!(patch.into_limit(), Presence::Value(7));
}
