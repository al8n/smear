use super::{Source, below};

#[test]
fn a_target_is_what_stands_below_the_prefix() {
  for (prefix, target, expected) in [
    ("/files", "/files/a%2Fb?x=1", "a%2Fb?x=1"),
    ("/files/", "/files/a", "a"),
    ("/files", "/files", ""),
    ("/files", "/files/", ""),
    ("/files", "/files?x=1", "?x=1"),
    ("/files", "/files//a", "/a"),
    ("/", "/a/b", "a/b"),
    ("/", "", ""),
  ] {
    assert_eq!(below(prefix, target), expected, "{prefix} {target}");
  }
}

#[test]
fn a_source_is_released_once() {
  let mut asked = Source::Asked;
  assert!(!asked.release());
  let mut open = Source::Open;
  assert!(open.release());
  assert!(!open.release());
}
