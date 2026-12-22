use super::Ledger;

#[test]
fn the_total() {
  let ledger = Ledger::new(10, 10);
  assert!(ledger.take(b"a", 6));
  assert!(!ledger.take(b"b", 5));
  assert_eq!(ledger.taken(), (6, 1));
  ledger.give(b"a", 6);
  assert!(ledger.take(b"b", 5));
}

#[test]
fn the_share() {
  let ledger = Ledger::new(100, 10);
  assert!(ledger.take(b"a", 6));
  assert!(!ledger.take(b"a", 5));
  assert!(ledger.take(b"b", 5));
  assert!(ledger.take(b"a", 4));
}

#[test]
fn a_key_at_zero_leaves() {
  let ledger = Ledger::new(100, 100);
  assert!(ledger.take(b"a", 6));
  assert!(ledger.take(b"a", 6));
  ledger.give(b"a", 6);
  assert_eq!(ledger.taken(), (6, 1));
  ledger.give(b"a", 6);
  assert_eq!(ledger.taken(), (0, 0));
  assert!(!ledger.take(b"a", u64::MAX));
  assert!(!ledger.take(b"a", 101));
  assert_eq!(ledger.taken(), (0, 0));
}
