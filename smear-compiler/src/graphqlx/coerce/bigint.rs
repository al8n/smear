//! Arbitrary-precision integer arithmetic over little-endian 64-bit limbs, for evaluating integer
//! expressions inside `const { … }` blocks at every width.
//!
//! Zero is represented canonically as `negative: false` with an empty limb vector (`limbs.len() ==
//! 0`), matching the limb count charged against `Limits::max_expression_steps`: a value has as
//! many limbs as its magnitude needs, and zero has none.

use core::{cmp::Ordering, fmt::Write as _};
use std::{format, string::String, vec, vec::Vec};

use super::number;

/// An arbitrary-precision signed integer stored in sign-magnitude form over little-endian 64-bit
/// limbs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct BigInt {
  /// Strictly below zero; always `false` when `limbs` is empty.
  negative: bool,
  /// Little-endian 64-bit limbs with no trailing zero limb.
  limbs: Vec<u64>,
}

/// Precomputed plan for [`BigInt::shl_rust_with_plan`]: whether the shift fits without truncation,
/// how many result limbs will be written, and the sign of the truncated result.
#[derive(Clone, Copy)]
pub(crate) struct ShlRustPlan {
  exact: bool,
  result_limbs: usize,
  result_neg: bool,
}

impl ShlRustPlan {
  /// Number of 64-bit limbs the planned shift will write.
  #[inline]
  pub(crate) const fn result_limbs(self) -> u64 {
    self.result_limbs as u64
  }
}

impl BigInt {
  /// The integer `0`.
  #[inline]
  pub(crate) const fn zero() -> Self {
    Self {
      negative: false,
      limbs: Vec::new(),
    }
  }

  /// An unsigned 64-bit integer.
  #[cfg(test)]
  pub(crate) fn from_u64(value: u64) -> Self {
    if value == 0 {
      Self::zero()
    } else {
      Self {
        negative: false,
        limbs: vec![value],
      }
    }
  }

  /// A signed 128-bit integer.
  #[cfg(test)]
  pub(crate) fn from_i128(value: i128) -> Self {
    if value == 0 {
      return Self::zero();
    }
    let negative = value < 0;
    let mag = value.unsigned_abs();
    let lo = mag as u64;
    let hi = (mag >> 64) as u64;
    let limbs = if hi == 0 { vec![lo] } else { vec![lo, hi] };
    Self { negative, limbs }
  }

  /// Constructs a `BigInt` from a sign and little-endian magnitude bytes.
  pub(crate) fn from_le_bytes(negative: bool, bytes: &[u8]) -> Self {
    let len = bytes
      .iter()
      .rposition(|&b| b != 0)
      .map_or(0, |last| last + 1);
    if len == 0 {
      return Self::zero();
    }
    let trimmed = &bytes[..len];
    let limb_count = len.div_ceil(8);
    let mut limbs = Vec::with_capacity(limb_count);
    let (chunks, rem) = trimmed.as_chunks::<8>();
    for &chunk in chunks {
      limbs.push(u64::from_le_bytes(chunk));
    }
    if !rem.is_empty() {
      let mut arr = [0u8; 8];
      arr[..rem.len()].copy_from_slice(rem);
      limbs.push(u64::from_le_bytes(arr));
    }
    let mut value = Self { negative, limbs };
    value.normalize();
    value
  }

  /// Encodes the magnitude into `out` as little-endian bytes with no trailing zero byte.
  pub(crate) fn write_le_bytes(&self, out: &mut Vec<u8>) {
    out.clear();
    if self.limbs.is_empty() {
      return;
    }
    out.reserve(self.limbs.len() * 8);
    for &limb in &self.limbs {
      out.extend_from_slice(&limb.to_le_bytes());
    }
    while out.last() == Some(&0) {
      out.pop();
    }
  }

  /// Whether this integer is `0`.
  #[inline]
  pub(crate) fn is_zero(&self) -> bool {
    self.limbs.is_empty()
  }

  /// Whether this integer is strictly below zero.
  #[inline]
  pub(crate) const fn is_negative(&self) -> bool {
    self.negative
  }

  /// How many 64-bit limbs its magnitude holds: `0` for zero.
  #[inline]
  pub(crate) fn limb_count(&self) -> u64 {
    self.limbs.len() as u64
  }

  /// How many bits its magnitude requires: `0` for zero.
  pub(crate) fn bit_length(&self) -> u64 {
    match self.limbs.split_last() {
      Some((&top, rest)) => (rest.len() as u64)
        .saturating_mul(64)
        .saturating_add(u64::from(64 - top.leading_zeros())),
      None => 0,
    }
  }

  /// Whether its magnitude is an exact power of two.
  pub(crate) fn is_power_of_two(&self) -> bool {
    match self.limbs.split_last() {
      Some((&top, rest)) => top.is_power_of_two() && rest.iter().all(|&l| l == 0),
      None => false,
    }
  }

  /// Whether this value fits in the integer type of `width` bits (signed when `signed`).
  pub(crate) fn fits(&self, signed: bool, width: u32) -> bool {
    number::fits(
      self.negative,
      self.bit_length(),
      self.is_power_of_two(),
      signed,
      width,
    )
  }

  /// Converts a non-negative integer in `0..=u32::MAX` to `u32`.
  pub(crate) fn to_u32(&self) -> Option<u32> {
    if self.negative {
      return None;
    }
    match self.limbs.as_slice() {
      [] => Some(0),
      [lo] => u32::try_from(*lo).ok(),
      _ => None,
    }
  }

  /// Converts to `i128`, or `None` when outside `i128::MIN..=i128::MAX`.
  pub(crate) fn to_i128(&self) -> Option<i128> {
    let mag = self.to_u128_magnitude()?;
    if self.negative {
      0i128.checked_sub_unsigned(mag)
    } else {
      i128::try_from(mag).ok()
    }
  }

  /// Converts a non-negative integer to `u128`, or `None` when negative or wider.
  pub(crate) fn to_u128(&self) -> Option<u128> {
    if self.negative {
      return None;
    }
    self.to_u128_magnitude()
  }

  fn to_u128_magnitude(&self) -> Option<u128> {
    match self.limbs.as_slice() {
      [] => Some(0),
      [lo] => Some(u128::from(*lo)),
      [lo, hi] => Some(u128::from(*lo) | (u128::from(*hi) << 64)),
      _ => None,
    }
  }

  /// Removes trailing zero limbs and clears `negative` on zero.
  fn normalize(&mut self) {
    trim(&mut self.limbs);
    if self.limbs.is_empty() {
      self.negative = false;
    }
  }

  /// Exact negation: `-self`.
  pub(crate) fn neg(&self) -> Self {
    if self.is_zero() {
      Self::zero()
    } else {
      Self {
        negative: !self.negative,
        limbs: self.limbs.clone(),
      }
    }
  }

  /// Signed bitwise complement: `!self = -self - 1`.
  pub(crate) fn not_signed(&self) -> Self {
    // `-a - 1 = -(a + 1)`
    let one = Self {
      negative: false,
      limbs: vec![1],
    };
    self.add(&one).neg()
  }

  /// How many limbs `not_unsigned` will write for an operand that fits `uN`, computed without
  /// allocating.
  pub(crate) fn not_unsigned_result_limbs(&self, width: u32) -> u64 {
    if width == 0 {
      return 0;
    }
    let full_limbs = (width / 64) as usize;
    let rem_bits = width % 64;
    let num_limbs = full_limbs + usize::from(rem_bits > 0);
    for idx in (0..num_limbs).rev() {
      let src = self.limbs.get(idx).copied().unwrap_or(0);
      let inv = if idx == full_limbs && rem_bits > 0 {
        (!src) & ((1u64 << rem_bits) - 1)
      } else {
        !src
      };
      if inv != 0 {
        return (idx + 1) as u64;
      }
    }
    0
  }

  /// Unsigned bitwise complement within `width` bits: `2^width - 1 - self`, reusing a precomputed
  /// `result_limbs` from [`not_unsigned_result_limbs`](Self::not_unsigned_result_limbs).
  /// Caller must verify `self.fits(false, width)` first.
  pub(crate) fn not_unsigned_with_limbs(&self, width: u32, result_limbs: usize) -> Self {
    if result_limbs == 0 {
      return Self::zero();
    }
    let full_limbs = (width / 64) as usize;
    let rem_bits = width % 64;
    let mut out = Vec::with_capacity(result_limbs);
    for idx in 0..result_limbs {
      let src = self.limbs.get(idx).copied().unwrap_or(0);
      let inv = if idx == full_limbs && rem_bits > 0 {
        (!src) & ((1u64 << rem_bits) - 1)
      } else {
        !src
      };
      out.push(inv);
    }
    let mut value = Self {
      negative: false,
      limbs: out,
    };
    value.normalize();
    value
  }

  /// Unsigned bitwise complement within `width` bits: `2^width - 1 - self`.
  /// Caller must verify `self.fits(false, width)` first.
  #[cfg(test)]
  pub(crate) fn not_unsigned(&self, width: u32) -> Self {
    let result_limbs = self.not_unsigned_result_limbs(width) as usize;
    self.not_unsigned_with_limbs(width, result_limbs)
  }

  /// Exact addition: `self + rhs`.
  pub(crate) fn add(&self, rhs: &Self) -> Self {
    add_signed(self.negative, &self.limbs, rhs.negative, &rhs.limbs)
  }

  /// Exact subtraction: `self - rhs`.
  pub(crate) fn sub(&self, rhs: &Self) -> Self {
    let rhs_neg = !rhs.limbs.is_empty() && !rhs.negative;
    add_signed(self.negative, &self.limbs, rhs_neg, &rhs.limbs)
  }

  /// Exact schoolbook multiplication: `self * rhs`.
  pub(crate) fn mul(&self, rhs: &Self) -> Self {
    if self.is_zero() || rhs.is_zero() {
      return Self::zero();
    }
    let a = &self.limbs;
    let b = &rhs.limbs;
    let mut out = vec![0u64; a.len() + b.len()];
    for (i, &ai) in a.iter().enumerate() {
      let mut carry: u128 = 0;
      let ai = u128::from(ai);
      for (j, &bj) in b.iter().enumerate() {
        let prod = ai * u128::from(bj) + u128::from(out[i + j]) + carry;
        out[i + j] = prod as u64;
        carry = prod >> 64;
      }
      out[i + b.len()] = carry as u64;
    }
    let mut value = Self {
      negative: self.negative ^ rhs.negative,
      limbs: out,
    };
    value.normalize();
    value
  }

  /// Truncated division and remainder: `(self / rhs, self % rhs)`.
  ///
  /// The quotient truncates toward zero and the remainder keeps `self`'s sign, satisfying
  /// `self == q * rhs + r` and `|r| < |rhs|`. Returns `None` when `rhs` is zero.
  pub(crate) fn div_rem(&self, rhs: &Self) -> Option<(Self, Self)> {
    if rhs.is_zero() {
      return None;
    }
    if self.is_zero() {
      return Some((Self::zero(), Self::zero()));
    }
    let (q_limbs, r_limbs) = div_rem_mag(&self.limbs, &rhs.limbs);
    let mut q = Self {
      negative: self.negative ^ rhs.negative,
      limbs: q_limbs,
    };
    q.normalize();
    let mut r = Self {
      negative: self.negative,
      limbs: r_limbs,
    };
    r.normalize();
    Some((q, r))
  }

  /// Exact bitwise AND over infinite sign-extended two's complement.
  pub(crate) fn bitand(&self, rhs: &Self) -> Self {
    bitwise_op(self, rhs, |a, b| a & b)
  }

  /// Exact bitwise OR over infinite sign-extended two's complement.
  pub(crate) fn bitor(&self, rhs: &Self) -> Self {
    bitwise_op(self, rhs, |a, b| a | b)
  }

  /// Exact bitwise XOR over infinite sign-extended two's complement.
  pub(crate) fn bitxor(&self, rhs: &Self) -> Self {
    bitwise_op(self, rhs, |a, b| a ^ b)
  }

  /// Exact left shift `self * 2^shift`, assuming the caller already verified that the shifted
  /// value fits the target type and paid for its result limbs.
  pub(crate) fn shl_exact(&self, shift: u32) -> Self {
    if self.is_zero() || shift == 0 {
      return self.clone();
    }
    let ws = (shift / 64) as usize;
    let bs = shift % 64;
    let extra = usize::from(bs > 0 && (self.limbs[self.limbs.len() - 1] >> (64 - bs)) != 0);
    let mut out = vec![0u64; ws + self.limbs.len() + extra];
    if bs == 0 {
      out[ws..ws + self.limbs.len()].copy_from_slice(&self.limbs);
    } else {
      let mut carry = 0u64;
      for (i, &limb) in self.limbs.iter().enumerate() {
        out[ws + i] = (limb << bs) | carry;
        carry = limb >> (64 - bs);
      }
      if extra != 0 {
        out[ws + self.limbs.len()] = carry;
      }
    }
    let mut value = Self {
      negative: self.negative,
      limbs: out,
    };
    value.normalize();
    value
  }

  /// Plans a truncating left shift under `IntegerArithmetic::Rust` without allocating, in work
  /// bounded by `self.limbs.len()` rather than `width / 64`.
  /// Caller must verify `shift < width` (which implies `width >= 1`).
  pub(crate) fn plan_shl_rust(&self, shift: u32, signed: bool, width: u32) -> ShlRustPlan {
    if width == 0 || self.is_zero() {
      return ShlRustPlan {
        exact: true,
        result_limbs: 0,
        result_neg: false,
      };
    }
    let shifted_bits = self.bit_length().saturating_add(u64::from(shift));
    if number::fits(
      self.negative,
      shifted_bits,
      self.is_power_of_two(),
      signed,
      width,
    ) {
      return ShlRustPlan {
        exact: true,
        result_limbs: shifted_bits.div_ceil(64) as usize,
        result_neg: self.negative,
      };
    }
    let num_limbs = width.div_ceil(64) as usize;
    let rem_bits = width % 64;
    let top_mask = if rem_bits == 0 {
      u64::MAX
    } else {
      (1u64 << rem_bits) - 1
    };
    let tc = TwosComp::new(self);
    let ws = (shift / 64) as usize;
    let bs = shift % 64;
    let sig = self.limbs.len();

    let shifted_limb = |k: usize| -> u64 {
      let raw = if k < ws {
        0
      } else {
        let src = k - ws;
        let lo = tc.limb(src) << bs;
        let hi = if bs == 0 || src == 0 {
          0
        } else {
          tc.limb(src - 1) >> (64 - bs)
        };
        lo | hi
      };
      if k + 1 == num_limbs {
        raw & top_mask
      } else {
        raw
      }
    };

    let top = shifted_limb(num_limbs - 1);
    let sign_bit = (width - 1) % 64;
    let result_neg = signed && ((top >> sign_bit) & 1) != 0;
    let upper = ws.saturating_add(sig).saturating_add(1);
    if !result_neg {
      if self.negative && num_limbs > upper {
        return ShlRustPlan {
          exact: false,
          result_limbs: num_limbs,
          result_neg: false,
        };
      }
      let hi = if self.negative {
        num_limbs
      } else {
        upper.min(num_limbs)
      };
      for k in (ws..hi).rev() {
        if shifted_limb(k) != 0 {
          return ShlRustPlan {
            exact: false,
            result_limbs: k + 1,
            result_neg: false,
          };
        }
      }
      return ShlRustPlan {
        exact: false,
        result_limbs: 0,
        result_neg: false,
      };
    }
    // Negative result: magnitude is `(~low_N & mask_N) + 1`.
    // Find the first non-zero limb of `low_N` starting at `ws`; for negative `self` every limb at
    // or past `upper` is all-ones, so this terminates in at most `sig + 2` steps.
    let first_nz = (ws..num_limbs).find(|&k| shifted_limb(k) != 0);
    let Some(first_nz) = first_nz else {
      return ShlRustPlan {
        exact: false,
        result_limbs: 0,
        result_neg: false,
      };
    };
    // For negative `self`, every limb above `upper` (and above `first_nz`) is all-ones, so its
    // complement is zero. For positive `self`, `num_limbs <= upper` already holds because `top`
    // has its sign bit set.
    let hi = upper.max(first_nz.saturating_add(1)).min(num_limbs);
    for k in (first_nz..hi).rev() {
      let limb = shifted_limb(k);
      let mag_limb = if k == first_nz {
        let m = limb.wrapping_neg();
        if k + 1 == num_limbs { m & top_mask } else { m }
      } else {
        let m = !limb;
        if k + 1 == num_limbs { m & top_mask } else { m }
      };
      if mag_limb != 0 {
        return ShlRustPlan {
          exact: false,
          result_limbs: k + 1,
          result_neg: true,
        };
      }
    }
    ShlRustPlan {
      exact: false,
      result_limbs: 0,
      result_neg: false,
    }
  }

  /// Truncating left shift under `IntegerArithmetic::Rust` using a precomputed [`ShlRustPlan`].
  /// Caller must verify `shift < width` (so `width >= 1`) and charge `plan.result_limbs()`.
  pub(crate) fn shl_rust_with_plan(&self, shift: u32, width: u32, plan: ShlRustPlan) -> Self {
    if plan.result_limbs == 0 || width == 0 || self.is_zero() {
      return Self::zero();
    }
    if plan.exact {
      return self.shl_exact(shift);
    }
    let num_limbs = width.div_ceil(64) as usize;
    let rem_bits = width % 64;
    let top_mask = if rem_bits == 0 {
      u64::MAX
    } else {
      (1u64 << rem_bits) - 1
    };
    let tc = TwosComp::new(self);
    let ws = (shift / 64) as usize;
    let bs = shift % 64;

    let shifted_limb = |k: usize| -> u64 {
      let raw = if k < ws {
        0
      } else {
        let src = k - ws;
        let lo = tc.limb(src) << bs;
        let hi = if bs == 0 || src == 0 {
          0
        } else {
          tc.limb(src - 1) >> (64 - bs)
        };
        lo | hi
      };
      if k + 1 == num_limbs {
        raw & top_mask
      } else {
        raw
      }
    };

    let result_limbs = plan.result_limbs;
    let mut out = Vec::with_capacity(result_limbs);
    if !plan.result_neg {
      for k in 0..result_limbs {
        out.push(shifted_limb(k));
      }
      let mut value = Self {
        negative: false,
        limbs: out,
      };
      value.normalize();
      return value;
    }
    // Negative result: magnitude is `(~low_N & mask_N) + 1`.
    let mut carry = 1u64;
    for k in 0..result_limbs {
      let limb = shifted_limb(k);
      let inv = if k + 1 == num_limbs {
        (!limb) & top_mask
      } else {
        !limb
      };
      let (sum, c) = inv.overflowing_add(carry);
      out.push(sum);
      carry = u64::from(c);
    }
    let mut value = Self {
      negative: true,
      limbs: out,
    };
    value.normalize();
    value
  }

  /// Truncating left shift under `IntegerArithmetic::Rust` (convenience wrapper for unit tests).
  #[cfg(test)]
  pub(crate) fn shl_rust(&self, shift: u32, signed: bool, width: u32) -> Self {
    let plan = self.plan_shl_rust(shift, signed, width);
    self.shl_rust_with_plan(shift, width, plan)
  }

  /// Arithmetic (flooring) right shift: `floor(self / 2^shift)`.
  pub(crate) fn shr_floor(&self, shift: u32) -> Self {
    if self.is_zero() || shift == 0 {
      return self.clone();
    }
    let ws = (shift / 64) as usize;
    let bs = shift % 64;
    if !self.negative {
      if ws >= self.limbs.len() {
        return Self::zero();
      }
      let out_len = self.limbs.len() - ws;
      let mut out = Vec::with_capacity(out_len);
      for i in 0..out_len {
        let lo = self.limbs[i + ws] >> bs;
        let hi = if bs > 0 && i + ws + 1 < self.limbs.len() {
          self.limbs[i + ws + 1] << (64 - bs)
        } else {
          0
        };
        out.push(lo | hi);
      }
      let mut value = Self {
        negative: false,
        limbs: out,
      };
      value.normalize();
      return value;
    }
    // Negative: `floor(-|a| / 2^s) = -((|a| >> s) + (any low `s` bits of |a| non-zero ? 1 : 0))`.
    let mut any_low = false;
    let low_words = ws.min(self.limbs.len());
    for &limb in &self.limbs[..low_words] {
      if limb != 0 {
        any_low = true;
        break;
      }
    }
    if !any_low && bs > 0 && ws < self.limbs.len() && (self.limbs[ws] & ((1u64 << bs) - 1)) != 0 {
      any_low = true;
    }
    if ws >= self.limbs.len() {
      // `self` is non-zero and negative, so some bit below `shift` is necessarily non-zero.
      return Self {
        negative: true,
        limbs: vec![1],
      };
    }
    let out_len = self.limbs.len() - ws;
    let mut out = Vec::with_capacity(out_len + 1);
    let mut carry = u64::from(any_low);
    for i in 0..out_len {
      let lo = self.limbs[i + ws] >> bs;
      let hi = if bs > 0 && i + ws + 1 < self.limbs.len() {
        self.limbs[i + ws + 1] << (64 - bs)
      } else {
        0
      };
      let (sum, c) = (lo | hi).overflowing_add(carry);
      out.push(sum);
      carry = u64::from(c);
    }
    if carry != 0 {
      out.push(carry);
    }
    let mut value = Self {
      negative: true,
      limbs: out,
    };
    value.normalize();
    value
  }

  /// Formats this integer for diagnostic messages: exact decimal up to 128 bits, bounded hex
  /// above 128 bits so diagnostic formatting stays O(1).
  pub(crate) fn format_bounded(&self) -> String {
    if let Some(v) = self.to_i128() {
      return format!("{v}");
    }
    if let Some(v) = self.to_u128() {
      return format!("{v}");
    }
    let mut out = String::new();
    if self.negative {
      out.push('-');
    }
    out.push_str("0x");
    let top = *self.limbs.last().unwrap_or(&0);
    let _ = write!(out, "{top:X}");
    if self.limbs.len() <= 4 {
      for &limb in self.limbs[..self.limbs.len() - 1].iter().rev() {
        let _ = write!(out, "{limb:016X}");
      }
    } else {
      let next = self.limbs[self.limbs.len() - 2];
      let _ = write!(out, "{next:016X}… ({} bits)", self.bit_length());
    }
    out
  }
}

/// Formats an integer type's range for diagnostic messages.
pub(crate) fn format_range(signed: bool, width: u32) -> String {
  if width == 0 {
    return String::from("0..=0");
  }
  if signed {
    if width <= 128 {
      let min = if width == 128 {
        i128::MIN
      } else {
        -(1i128 << (width - 1))
      };
      let max = if width == 128 {
        i128::MAX
      } else {
        (1i128 << (width - 1)) - 1
      };
      format!("{min}..={max}")
    } else {
      format!("-2^{}..2^{}", width - 1, width - 1)
    }
  } else if width <= 128 {
    let max = if width == 128 {
      u128::MAX
    } else {
      (1u128 << width) - 1
    };
    format!("0..={max}")
  } else {
    format!("0..2^{width}")
  }
}

/// Infinite two's-complement view of a [`BigInt`], indexing any limb in O(1).
struct TwosComp<'a> {
  negative: bool,
  limbs: &'a [u64],
  first_nz: usize,
}

impl<'a> TwosComp<'a> {
  fn new(value: &'a BigInt) -> Self {
    let first_nz = if value.negative {
      value
        .limbs
        .iter()
        .position(|&l| l != 0)
        .unwrap_or(value.limbs.len())
    } else {
      0
    };
    Self {
      negative: value.negative,
      limbs: &value.limbs,
      first_nz,
    }
  }

  #[inline]
  fn ext(&self) -> u64 {
    if self.negative { u64::MAX } else { 0 }
  }

  #[inline]
  fn limb(&self, i: usize) -> u64 {
    let raw = self.limbs.get(i).copied().unwrap_or(0);
    if !self.negative {
      raw
    } else if i < self.first_nz {
      0
    } else if i == self.first_nz {
      raw.wrapping_neg()
    } else {
      !raw
    }
  }
}

/// Applies `op` bitwise across infinite sign-extended two's complement representations.
fn bitwise_op(a: &BigInt, b: &BigInt, op: impl Fn(u64, u64) -> u64) -> BigInt {
  let len = a.limbs.len().max(b.limbs.len());
  let atc = TwosComp::new(a);
  let btc = TwosComp::new(b);
  let out_ext = op(atc.ext(), btc.ext());
  let out_neg = out_ext != 0;
  let mut out = Vec::with_capacity(len + usize::from(out_neg));
  if !out_neg {
    for i in 0..len {
      out.push(op(atc.limb(i), btc.limb(i)));
    }
    let mut value = BigInt {
      negative: false,
      limbs: out,
    };
    value.normalize();
    return value;
  }
  // Negative result: convert back from two's complement via `~out_tc + 1`.
  let mut carry = 1u64;
  for i in 0..len {
    let tc = op(atc.limb(i), btc.limb(i));
    let (sum, c) = (!tc).overflowing_add(carry);
    out.push(sum);
    carry = u64::from(c);
  }
  if carry != 0 {
    out.push(carry);
  }
  let mut value = BigInt {
    negative: true,
    limbs: out,
  };
  value.normalize();
  value
}

fn trim(limbs: &mut Vec<u64>) {
  while limbs.last() == Some(&0) {
    limbs.pop();
  }
}

fn cmp_mag(a: &[u64], b: &[u64]) -> Ordering {
  a.len().cmp(&b.len()).then_with(|| {
    for (&x, &y) in a.iter().rev().zip(b.iter().rev()) {
      match x.cmp(&y) {
        Ordering::Equal => {}
        ord => return ord,
      }
    }
    Ordering::Equal
  })
}

fn add_mag(a: &[u64], b: &[u64]) -> Vec<u64> {
  let len = a.len().max(b.len());
  let mut out = Vec::with_capacity(len + 1);
  let mut carry = 0u64;
  for i in 0..len {
    let x = a.get(i).copied().unwrap_or(0);
    let y = b.get(i).copied().unwrap_or(0);
    let (s1, c1) = x.overflowing_add(y);
    let (s2, c2) = s1.overflowing_add(carry);
    out.push(s2);
    carry = u64::from(c1) + u64::from(c2);
  }
  if carry != 0 {
    out.push(carry);
  }
  out
}

/// Computes `larger - smaller`, assuming `cmp_mag(larger, smaller) != Less`.
fn sub_mag(larger: &[u64], smaller: &[u64]) -> Vec<u64> {
  let mut out = Vec::with_capacity(larger.len());
  let mut borrow = 0u64;
  for (i, &x) in larger.iter().enumerate() {
    let y = smaller.get(i).copied().unwrap_or(0);
    let (d1, b1) = x.overflowing_sub(y);
    let (d2, b2) = d1.overflowing_sub(borrow);
    out.push(d2);
    borrow = u64::from(b1) + u64::from(b2);
  }
  trim(&mut out);
  out
}

fn add_signed(a_neg: bool, a: &[u64], b_neg: bool, b: &[u64]) -> BigInt {
  if a.is_empty() {
    let mut value = BigInt {
      negative: b_neg,
      limbs: b.to_vec(),
    };
    value.normalize();
    return value;
  }
  if b.is_empty() {
    let mut value = BigInt {
      negative: a_neg,
      limbs: a.to_vec(),
    };
    value.normalize();
    return value;
  }
  if a_neg == b_neg {
    let mut value = BigInt {
      negative: a_neg,
      limbs: add_mag(a, b),
    };
    value.normalize();
    return value;
  }
  match cmp_mag(a, b) {
    Ordering::Equal => BigInt::zero(),
    Ordering::Greater => {
      let mut value = BigInt {
        negative: a_neg,
        limbs: sub_mag(a, b),
      };
      value.normalize();
      value
    }
    Ordering::Less => {
      let mut value = BigInt {
        negative: b_neg,
        limbs: sub_mag(b, a),
      };
      value.normalize();
      value
    }
  }
}

/// Unsigned multi-limb division and remainder: `(u / v, u % v)`.
/// Caller guarantees `v` is non-empty with non-zero top limb and `u` has no trailing zero limb.
fn div_rem_mag(u: &[u64], v: &[u64]) -> (Vec<u64>, Vec<u64>) {
  match cmp_mag(u, v) {
    Ordering::Less => return (Vec::new(), u.to_vec()),
    Ordering::Equal => return (vec![1], Vec::new()),
    Ordering::Greater => {}
  }
  if v.len() == 1 {
    let d = u128::from(v[0]);
    let mut q = vec![0u64; u.len()];
    let mut rem: u128 = 0;
    for i in (0..u.len()).rev() {
      let cur = (rem << 64) | u128::from(u[i]);
      q[i] = (cur / d) as u64;
      rem = cur % d;
    }
    trim(&mut q);
    let r = if rem == 0 {
      Vec::new()
    } else {
      vec![rem as u64]
    };
    return (q, r);
  }

  // Knuth Algorithm D (TAOCP Vol. 2, §4.3.1), base B = 2^64.
  let n = v.len();
  let m = u.len() - n;
  let shift = v[n - 1].leading_zeros();

  // D1: Normalize so `vn[n - 1] >= 2^63`.
  let mut vn = vec![0u64; n];
  let mut un = vec![0u64; u.len() + 1];
  if shift == 0 {
    vn.copy_from_slice(v);
    un[..u.len()].copy_from_slice(u);
  } else {
    let mut carry = 0u64;
    for i in 0..n {
      vn[i] = (v[i] << shift) | carry;
      carry = v[i] >> (64 - shift);
    }
    carry = 0;
    for i in 0..u.len() {
      un[i] = (u[i] << shift) | carry;
      carry = u[i] >> (64 - shift);
    }
    un[u.len()] = carry;
  }

  let mut q = vec![0u64; m + 1];
  let den_hi = u128::from(vn[n - 1]);
  let den_lo = u128::from(vn[n - 2]);

  // D2..D7: Compute quotient limbs from most significant to least significant.
  for j in (0..=m).rev() {
    let num_hi = u128::from(un[j + n]);
    let num_lo = u128::from(un[j + n - 1]);
    let (mut qhat, mut rhat) = if num_hi >= den_hi {
      (u128::from(u64::MAX), num_lo + den_hi)
    } else {
      let num = (num_hi << 64) | num_lo;
      (num / den_hi, num % den_hi)
    };
    while rhat < (1u128 << 64) && qhat * den_lo > ((rhat << 64) | u128::from(un[j + n - 2])) {
      qhat -= 1;
      rhat += den_hi;
    }

    // D4: Multiply and subtract `un[j..=j + n] -= qhat * vn[0..n]`.
    let mut mul_carry: u128 = 0;
    let mut borrow: u64 = 0;
    for i in 0..n {
      let prod = qhat * u128::from(vn[i]) + mul_carry;
      let prod_lo = prod as u64;
      mul_carry = prod >> 64;
      let (d1, b1) = un[j + i].overflowing_sub(prod_lo);
      let (d2, b2) = d1.overflowing_sub(borrow);
      un[j + i] = d2;
      borrow = u64::from(b1) + u64::from(b2);
    }
    let (d1, b1) = un[j + n].overflowing_sub(mul_carry as u64);
    let (d2, b2) = d1.overflowing_sub(borrow);
    un[j + n] = d2;
    let negative = b1 || b2;

    // D5 & D6: Record quotient limb; add back if the estimate overshot by 1.
    q[j] = qhat as u64;
    if negative {
      q[j] -= 1;
      let mut carry = 0u64;
      for i in 0..n {
        let (s1, c1) = un[j + i].overflowing_add(vn[i]);
        let (s2, c2) = s1.overflowing_add(carry);
        un[j + i] = s2;
        carry = u64::from(c1) + u64::from(c2);
      }
      un[j + n] = un[j + n].wrapping_add(carry);
    }
  }

  // D8: Unnormalize remainder `un[0..n] >> shift`.
  let mut r = vec![0u64; n];
  if shift == 0 {
    r.copy_from_slice(&un[..n]);
  } else {
    for i in 0..n {
      let lo = un[i] >> shift;
      let hi = if i + 1 < n {
        un[i + 1] << (64 - shift)
      } else {
        0
      };
      r[i] = lo | hi;
    }
  }
  trim(&mut q);
  trim(&mut r);
  (q, r)
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn round_trip_bytes_and_fit() {
    let mut buf = Vec::new();
    let z = BigInt::from_le_bytes(true, &[0, 0, 0]);
    assert!(z.is_zero());
    assert!(!z.is_negative());
    assert_eq!(z.limb_count(), 0);
    z.write_le_bytes(&mut buf);
    assert!(buf.is_empty());

    let min_i8 = BigInt::from_i128(-128);
    assert!(min_i8.fits(true, 8));
    assert!(!min_i8.fits(false, 8));
    assert!(!BigInt::from_i128(128).fits(true, 8));
    assert!(BigInt::from_i128(128).fits(false, 8));

    let big = BigInt::from_i128(i128::MIN);
    assert!(big.fits(true, 128));
    big.write_le_bytes(&mut buf);
    assert_eq!(BigInt::from_le_bytes(true, &buf), big);
  }

  #[test]
  fn knuth_d_addback_and_identities() {
    // Classic Knuth Algorithm D D6 add-back trigger:
    // v = [u64::MAX, 1 << 63] (normalized top bit set, low limb all ones)
    // u = [0, u64::MAX - 1, 1 << 63]
    let v = BigInt {
      negative: false,
      limbs: vec![u64::MAX, 1u64 << 63],
    };
    let u = BigInt {
      negative: false,
      limbs: vec![0, u64::MAX - 1, 1u64 << 63],
    };
    let (q, r) = u.div_rem(&v).unwrap();
    assert_eq!(q.mul(&v).add(&r), u);
    assert_eq!(cmp_mag(&r.limbs, &v.limbs), Ordering::Less);

    // Multi-limb exact product & division past 128 bits.
    let a = BigInt {
      negative: true,
      limbs: vec![0xDEAD_BEEF_CAFE_BABE, 0x1234_5678_9ABC_DEF0, 0x7FFF_FFFF],
    };
    let b = BigInt {
      negative: false,
      limbs: vec![0xFFFF_FFFF_FFFF_FFFE, 0x8000_0000_0000_0001],
    };
    let prod = a.mul(&b);
    let (q, r) = prod.div_rem(&b).unwrap();
    assert_eq!(q, a);
    assert!(r.is_zero());

    // Signed division truncation & remainder sign, including MIN % -1 == 0.
    let min_i128 = BigInt::from_i128(i128::MIN);
    let neg_one = BigInt::from_i128(-1);
    let (q, r) = min_i128.div_rem(&neg_one).unwrap();
    assert_eq!(r, BigInt::zero());
    assert_eq!(q, min_i128.neg());
    assert!(!q.fits(true, 128));
    assert!(q.fits(false, 128));
  }

  #[test]
  fn bitwise_two_complement_with_carry_out() {
    // (-2^64) ^ ((2^64 - 1) * 2^64) == -2^128
    let a = BigInt {
      negative: true,
      limbs: vec![0, 1],
    };
    let b = BigInt {
      negative: false,
      limbs: vec![0, u64::MAX],
    };
    let expected = BigInt {
      negative: true,
      limbs: vec![0, 0, 1],
    };
    assert_eq!(a.bitxor(&b), expected);

    // Exhaustive spot-check against Rust i128.
    let vals = [
      i128::MIN,
      i128::MIN + 1,
      -(1i128 << 64),
      -(1i128 << 64) - 1,
      -(1i128 << 64) + 1,
      -256,
      -128,
      -1,
      0,
      1,
      127,
      255,
      1i128 << 64,
      (1i128 << 64) - 1,
      i128::MAX - 1,
      i128::MAX,
    ];
    for &x in &vals {
      let bx = BigInt::from_i128(x);
      assert_eq!(bx.not_signed().to_i128(), Some(!x));
      for &y in &vals {
        let by = BigInt::from_i128(y);
        assert_eq!(bx.bitand(&by).to_i128(), Some(x & y));
        assert_eq!(bx.bitor(&by).to_i128(), Some(x | y));
        assert_eq!(bx.bitxor(&by).to_i128(), Some(x ^ y));
      }
      for s in [0u32, 1, 7, 63, 64, 65, 127] {
        assert_eq!(bx.shr_floor(s).to_i128(), Some(x >> s));
      }
    }
  }

  #[test]
  fn shifts_and_unsigned_not() {
    // !0 at u65536 has 1024 limbs.
    let z = BigInt::zero();
    assert_eq!(z.not_unsigned_result_limbs(65536), 1024);
    let comp = z.not_unsigned(65536);
    assert_eq!(comp.limb_count(), 1024);
    assert!(comp.fits(false, 65536));
    assert_eq!(comp.not_unsigned(65536), BigInt::zero());

    // 1 << 65535 at u65536 has 1024 limbs.
    let one = BigInt::from_u64(1);
    let shifted = one.shl_exact(65535);
    assert_eq!(shifted.limb_count(), 1024);
    assert!(shifted.fits(false, 65536));
    assert_eq!(shifted.shr_floor(65535), one);

    // Rust truncating shl spot checks.
    assert_eq!(
      BigInt::from_u64(255).shl_rust(1, false, 8).to_u128(),
      Some(254)
    );
    assert_eq!(
      BigInt::from_u64(1).shl_rust(31, true, 32).to_i128(),
      Some(i32::MIN as i128)
    );
    assert_eq!(
      BigInt::from_i128(127).shl_rust(1, true, 8).to_i128(),
      Some(-2)
    );
    assert_eq!(
      BigInt::from_i128(-128).shl_rust(1, true, 8).to_i128(),
      Some(0)
    );
    assert_eq!(
      BigInt::from_i128(-1).shl_rust(1, true, 8).to_i128(),
      Some(-2)
    );
    assert_eq!(
      BigInt::from_u64(u32::MAX as u64)
        .shl_rust(4, false, 32)
        .to_u128(),
      Some(0xFFFF_FFF0)
    );
    assert_eq!(
      BigInt::from_u64(1).shl_rust(127, true, 128).to_i128(),
      Some(i128::MIN)
    );

    // Wide u65536 / i65536 Rust shifts: exact fast path and truncating limb planning.
    let p_exact = BigInt::from_u64(1).plan_shl_rust(0, false, 65536);
    assert!(p_exact.exact);
    assert_eq!(p_exact.result_limbs(), 1);
    assert_eq!(
      BigInt::from_u64(1).shl_rust_with_plan(0, 65536, p_exact),
      BigInt::from_u64(1)
    );

    let p_neg_exact = BigInt::from_i128(-1).plan_shl_rust(1, true, 65536);
    assert!(p_neg_exact.exact);
    assert_eq!(p_neg_exact.result_limbs(), 1);
    assert_eq!(
      BigInt::from_i128(-1).shl_rust_with_plan(1, 65536, p_neg_exact),
      BigInt::from_i128(-2)
    );

    let p_min_i65536 = BigInt::from_u64(1).plan_shl_rust(65535, true, 65536);
    assert!(!p_min_i65536.exact);
    assert_eq!(p_min_i65536.result_limbs(), 1024);
    let min_i65536 = BigInt::from_u64(1).shl_rust_with_plan(65535, 65536, p_min_i65536);
    assert!(min_i65536.is_negative());
    assert_eq!(min_i65536.limb_count(), 1024);
    assert_eq!(min_i65536.neg(), BigInt::from_u64(1).shl_exact(65535));

    // (-3) << 65534 in i65536 wraps to +2^65534; (-3) << 65535 wraps to -2^65535; (-2) << 65535 is 0.
    assert_eq!(
      BigInt::from_i128(-3).shl_rust(65534, true, 65536),
      BigInt::from_u64(1).shl_exact(65534)
    );
    assert_eq!(
      BigInt::from_i128(-3).shl_rust(65535, true, 65536),
      min_i65536
    );
    assert_eq!(
      BigInt::from_i128(-2).shl_rust(65535, true, 65536),
      BigInt::zero()
    );

    // Exhaustive spot-check of shl_rust against Rust wrapping_shl on i8/u8 and i128/u128.
    for x in [-128i8, -127, -3, -2, -1, 0, 1, 2, 3, 126, 127] {
      let bx = BigInt::from_i128(i128::from(x));
      for s in 0..8u32 {
        assert_eq!(
          bx.shl_rust(s, true, 8).to_i128(),
          Some(i128::from(x.wrapping_shl(s))),
          "i8: {x} << {s}"
        );
      }
    }
    for x in [0u8, 1, 2, 3, 127, 128, 254, 255] {
      let bx = BigInt::from_u64(u64::from(x));
      for s in 0..8u32 {
        assert_eq!(
          bx.shl_rust(s, false, 8).to_u128(),
          Some(u128::from(x.wrapping_shl(s))),
          "u8: {x} << {s}"
        );
      }
    }
    // Non-64-aligned multi-limb width (100 bits).
    let p_100 = BigInt::from_u64(1).plan_shl_rust(99, true, 100);
    assert_eq!(p_100.result_limbs(), 2);
    let r_100 = BigInt::from_u64(1).shl_rust_with_plan(99, 100, p_100);
    assert_eq!(r_100.to_i128(), Some(-(1i128 << 99)));

    // not_unsigned_with_limbs agrees with not_unsigned across boundary values.
    let max_u8 = BigInt::from_u64(255);
    assert_eq!(max_u8.not_unsigned_result_limbs(8), 0);
    assert_eq!(max_u8.not_unsigned_with_limbs(8, 0), BigInt::zero());
    assert_eq!(
      BigInt::from_u64(0x0F).not_unsigned_with_limbs(8, 1),
      BigInt::from_u64(0xF0)
    );
  }
}
