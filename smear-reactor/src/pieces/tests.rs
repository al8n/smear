use bytes_1::Bytes;

use super::{Pieces, SMALL};

/// Octets that differ from their neighbours, `len` of them behind the first `from`.
fn some(from: usize, len: usize) -> Bytes {
  (from..from + len)
    .map(|at| u8::try_from(at % 251).unwrap())
    .collect()
}

#[test]
fn small_pieces_join() {
  let ones = vec![1; 262_144];
  let large = vec![5_000; 20];
  let mixed: Vec<usize> = [1, 5_000, 4_095, 1, 4_096, 7].repeat(9);
  for lengths in [ones, large, mixed] {
    let mut pieces = Pieces::default();
    let mut total = 0;
    for &len in &lengths {
      pieces.push(some(total, len));
      total += len;
    }
    let large = lengths.iter().filter(|len| **len >= SMALL).count();
    assert_eq!(pieces.len(), u64::try_from(total).unwrap());
    assert!(pieces.buffers() <= total / SMALL + 1 + large);
    let mut all = Vec::new();
    while let Some(piece) = pieces.pop() {
      assert!(!piece.is_empty());
      all.extend_from_slice(&piece);
    }
    assert_eq!(all, some(0, total));
    assert_eq!(pieces.len(), 0);
  }
}

#[test]
fn what_comes_between_two_reads_keeps_its_order() {
  let mut pieces = Pieces::default();
  pieces.push(some(0, 3));
  pieces.push(some(3, 2));
  assert_eq!(pieces.pop(), Some(some(0, 3)));
  pieces.push(some(5, 4));
  pieces.push(some(9, SMALL));
  let mut all = Vec::new();
  while let Some(piece) = pieces.pop() {
    all.extend_from_slice(&piece);
  }
  assert_eq!(all, some(3, 6 + SMALL));
}
