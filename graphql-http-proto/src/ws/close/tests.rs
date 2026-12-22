use super::cut_reason;

#[test]
fn a_reason_is_cut_between_two_characters() {
  let long = "a".repeat(124);
  assert_eq!(cut_reason(&long).len(), 123);
  assert_eq!(cut_reason(&long[..123]).len(), 123);
  assert_eq!(cut_reason("Forbidden"), "Forbidden");
  let split = "a".repeat(122) + "\u{e9}";
  assert_eq!(cut_reason(&split), &split[..122]);
}
