//! Numeric literal lowering: suffixed integers, shortest-width floats and `const` `NonZero`
//! matches, with range and finiteness checks at every primitive leaf (design §8.2; plan §1 row
//! 20, PG8).

use proc_macro2::Span;
use smear_compiler::graphqlx::IntValue;
use syn::{Expr, Ident, parse_quote};

use crate::rust_type::FloatWidth;

/// Lowers `int` to a suffixed integer literal (`10i32`, `-128i8`, …), returning `None` when `int`
/// lies outside the `(signed, width)` primitive's range (PG8).
pub(crate) fn lower_int(int: IntValue<'_>, signed: bool, width: u32) -> Option<Expr> {
  if signed {
    let value = int.to_i128()?;
    let fits = match width {
      8 => i8::try_from(value).is_ok(),
      16 => i16::try_from(value).is_ok(),
      32 => i32::try_from(value).is_ok(),
      64 => i64::try_from(value).is_ok(),
      128 => true,
      _ => return None,
    };
    if !fits {
      return None;
    }
    let text = format!("{value}i{width}");
    syn::parse_str::<Expr>(&text).ok()
  } else {
    let value = int.to_u128()?;
    let fits = match width {
      8 => u8::try_from(value).is_ok(),
      16 => u16::try_from(value).is_ok(),
      32 => u32::try_from(value).is_ok(),
      64 => u64::try_from(value).is_ok(),
      128 => true,
      _ => return None,
    };
    if !fits {
      return None;
    }
    let text = format!("{value}u{width}");
    syn::parse_str::<Expr>(&text).ok()
  }
}

/// Zero, as a literal of the integer primitive of `width` bits.
pub(crate) fn zero(signed: bool, width: u32) -> Option<Expr> {
  syn::parse_str(&format!("0{}{width}", if signed { "i" } else { "u" })).ok()
}

/// `int` in decimal digits, whichever width it has; `None` past 512 bits.
pub(crate) fn decimal(int: IntValue<'_>) -> Option<String> {
  /// The most bytes read: each digit costs a pass over them.
  const MOST: usize = 64;
  let mut rest = int.magnitude().to_vec();
  if rest.len() > MOST {
    return None;
  }
  let mut digits = Vec::new();
  while !rest.is_empty() {
    // The bytes, greatest first, divided by ten.
    let mut left = 0u16;
    for byte in rest.iter_mut().rev() {
      let wide = left << 8 | u16::from(*byte);
      *byte = u8::try_from(wide / 10).ok()?;
      left = wide % 10;
    }
    digits.push(char::from_digit(u32::from(left), 10)?);
    while rest.last() == Some(&0) {
      rest.pop();
    }
  }
  if digits.is_empty() {
    digits.push('0');
  }
  if int.is_negative() {
    digits.push('-');
  }
  Some(digits.into_iter().rev().collect())
}

/// Lowers `int` to a `const` `match` on `::core::num::NonZero::<prim>::new(lit)` whose `None` arm
/// panics (ruled out by smear's `nonzero-zero`), returning `None` when `int` is zero or out of
/// range (design §8.2, PG8).
pub(crate) fn lower_non_zero(int: IntValue<'_>, signed: bool, width: u32) -> Option<Expr> {
  let is_zero = if signed {
    int.to_i128()? == 0
  } else {
    int.to_u128()? == 0
  };
  if is_zero {
    return None;
  }
  let lit = lower_int(int, signed, width)?;
  let prim_name = format!("{}{}", if signed { "i" } else { "u" }, width);
  let prim = Ident::new(&prim_name, Span::call_site());
  Some(parse_quote! {
    match ::core::num::NonZero::<::core::primitive::#prim>::new(#lit) {
      ::core::option::Option::Some(value) => value,
      ::core::option::Option::None => ::core::panic!("non-zero schema default was zero"),
    }
  })
}

/// Lowers `value` to a suffixed float literal printed in the shortest form that reads back as the
/// exact value of `width`, returning `None` when `value` is not finite at `width` (design §8.2,
/// T9, PG8).
pub(crate) fn lower_float(value: f64, width: FloatWidth) -> Option<Expr> {
  if !value.is_finite() {
    return None;
  }
  let (digits, suffix) = match width {
    FloatWidth::F32 => {
      let narrow = value as f32;
      if !narrow.is_finite() {
        return None;
      }
      (shortest_f32(narrow), "f32")
    }
    FloatWidth::F64 => (shortest_f64(value), "f64"),
  };
  let text = format!("{digits}{suffix}");
  syn::parse_str::<Expr>(&text).ok()
}

/// Shortest Rust float literal stem for a finite `f32` (no suffix).
fn shortest_f32(value: f32) -> String {
  let raw = value.to_string();
  let dec = if raw.contains('.') || raw.contains(['e', 'E']) {
    raw
  } else {
    format!("{raw}.0")
  };
  let sci = format!("{value:e}");
  if sci.len() < dec.len() { sci } else { dec }
}

/// Shortest Rust float literal stem for a finite `f64` (no suffix).
fn shortest_f64(value: f64) -> String {
  let raw = value.to_string();
  let dec = if raw.contains('.') || raw.contains(['e', 'E']) {
    raw
  } else {
    format!("{raw}.0")
  };
  let sci = format!("{value:e}");
  if sci.len() < dec.len() { sci } else { dec }
}

#[cfg(test)]
mod tests;
