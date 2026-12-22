//! How much of what the machine offers the harness writes at once.

/// How the harness writes.
#[derive(Clone, Copy, Debug)]
pub enum Ack {
  /// All that is offered.
  Whole,
  /// Nothing, until the row says so.
  Hold,
  /// From one octet to all that is offered, by `seed`.
  Pieces { seed: u64 },
  /// What a client at this rate has read, whenever `advance` stops.
  Paced { bytes_per_sec: u32 },
}

/// A small deterministic generator (SplitMix64).
pub struct Rng(u64);

impl Rng {
  pub fn new(seed: u64) -> Self {
    Self(seed)
  }

  /// A number in `1..=most`. `most` is not 0.
  pub fn up_to(&mut self, most: usize) -> usize {
    self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
    let mut z = self.0;
    z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    z ^= z >> 31;
    let most = u64::try_from(most).unwrap();
    usize::try_from(z % most).unwrap() + 1
  }
}
