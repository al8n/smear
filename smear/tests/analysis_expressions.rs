//! Constant expressions (§5, §4.1, §6.8, §7.2–§7.3): evaluation grid against a Rust reference
//! across widths 8–128 under all three `Options::integer_arithmetic` values, wide-integer
//! identities past 128 bits, switch table & refused idioms (2M7, 2S8), exact operators, DC12 sign
//! folding, IEEE 754 float arithmetic & `Options::integer_operands_in_floats` (with 2M4 integer
//! exactness), booleans, by-value constants in expressions (2N10), `Value::is_in_range()`,
//! `b"…"` / `i"…"` prefixed strings (DC14), custom scalars (S5, DC36), block/paren transparency
//! in constants' graph (2M2), S4 extents & texts, limb-charged `Limits::max_expression_steps`
//! (M4, R2), 2^17 zero-recursion stack test (2S4), generics & D11 (DC24), layer agreement, and
//! liveness of all four Part 3 codes.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use std::fmt::Write as _;

use smear::{
  analysis::graphqlx::{
    Analysis, BinaryOp, Cx, DefId, Diagnostic, DiagnosticKind, Expr, IntegerArithmetic,
    IntegerProvider, Layout, Limits, LiteralKind, Model, Namespace, Options, Package, PackageId,
    Packages, PathRoot, SourceFile, SourceId, Tier, UnaryOp, ValueId, ValueKind, Visitor, analyze,
    test_support, visit,
  },
  diagnostic::{Diagnose, Location},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const DEFAULT: &str = "smear::schema::invalid-default-value";
const ARITH_OVERFLOW: &str = DiagnosticKind::ArithmeticOverflow.code().as_str();
const DIV_ZERO: &str = DiagnosticKind::DivisionByZero.code().as_str();
const SHIFT_RANGE: &str = DiagnosticKind::ShiftOutOfRange.code().as_str();
const INVALID_OP: &str = DiagnosticKind::InvalidOperand.code().as_str();
const INVALID_CONST: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const CONST_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const WIDTH: &str = DiagnosticKind::WidthOverflow.code().as_str();
const ZERO: &str = DiagnosticKind::NonZeroZero.code().as_str();
const COLLECTION: &str = DiagnosticKind::CollectionLiteral.code().as_str();
const AMBIGUOUS_GLOB: &str = DiagnosticKind::AmbiguousGlob.code().as_str();
const LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();

/// The analysis of `text` under the default limits. A short program is held to
/// [`whole_or_limited`] as it is analyzed, but not under Miri, where each analysis is slow.
fn analyze_text(text: &str) -> Analysis {
  let free = analyze_free(text);
  if text.len() <= 2048 && !cfg!(miri) {
    whole_or_limited(text, &free, 64);
  }
  free
}

fn analyze_free(text: &str) -> Analysis {
  analyze_opts(text, &Limits::new(), &Options::new())
}

/// The bounds each program is swept over: how each is set, with what `spent` says of it.
type Bound = (fn(Limits, u32) -> Limits, fn(test_support::Spent) -> u32);

/// What `Limits` calls a budget of steps or of values, each with what an analysis spent of it.
const BOUNDS: [Bound; 3] = [
  (
    |limits: Limits, most: u32| limits.with_max_value_steps(most),
    |spent: test_support::Spent| spent.value_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_expression_steps(most),
    |spent: test_support::Spent| spent.expression_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_values(most),
    |spent: test_support::Spent| spent.values,
  ),
];

/// Each code `analysis` reports, with where.
fn places(analysis: &Analysis) -> Vec<(&'static str, Location)> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| (d.code().as_str(), d.primary()))
    .collect()
}

/// Holds `text`, whose analysis under the default limits is `free`, to be whole or to say a limit
/// at each bound, `first` below it and then doubling, and where the free one stopped spending: the
/// same reports and the same model, or `resource-limit`.
fn whole_or_limited(text: &str, free: &Analysis, first: u32) {
  let expected = places(free);
  let spent = test_support::spent(free);
  for (set, spent_of) in BOUNDS {
    let most = spent_of(spent);
    let mut bounds: Vec<u32> = (0..=first).collect();
    let mut bound = first.max(1);
    while bound < most.saturating_mul(2) {
      bound *= 2;
      bounds.push(bound);
    }
    bounds.extend([most.saturating_sub(1), most]);
    for bound in bounds {
      let run = analyze_opts(text, &set(Limits::new(), bound), &Options::new());
      let found = places(&run);
      if found
        .iter()
        .any(|&(code, _): &(&'static str, Location)| code == LIMIT)
      {
        continue;
      }
      assert_eq!(found, expected, "at {bound} of {spent:?}: {text}");
      assert_eq!(run.model(), free.model(), "at {bound} of {spent:?}: {text}");
    }
  }
}

fn analyze_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], limits, options);
  assert!(
    !analysis
      .diagnostics()
      .iter()
      .any(|d: &Diagnostic| d.code() == DiagnosticKind::UnknownItem.code()),
    "every form of the language has its meaning: {text}"
  );
  analysis
}

fn analyze_wide(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)])
    .with_integers(IntegerProvider::numo());
  analyze(&root, &[], limits, options)
}

fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("schema.graphqlx")
}

fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|d: &&Diagnostic| d.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

fn codes(analysis: &Analysis) -> Vec<&'static str> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| d.code().as_str())
    .collect()
}

fn clean(analysis: &Analysis) -> bool {
  reported(analysis).is_empty()
}

fn at(source: SourceId, text: &str, needle: &str, occurrence: usize) -> Location {
  let start = text
    .match_indices(needle)
    .nth(occurrence)
    .unwrap_or_else(|| panic!("`{needle}` occurrence {occurrence} not found"))
    .0;
  Location::new(source.get(), SimpleSpan::new(start, start + needle.len()))
}

fn lookup_def(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("definition `{canonical}` not found"))
}

fn const_value(model: &Model, name: &str) -> ValueId {
  let def = lookup_def(model, &format!("^::app::{name}"));
  model
    .def(def)
    .constant()
    .unwrap_or_else(|| panic!("`{name}` is not a constant"))
    .value()
}

fn default_of(model: &Model, owner: &str, field: &str) -> ValueId {
  let def = lookup_def(model, &format!("^::app::{owner}"));
  let member = model
    .def(def)
    .input_fields()
    .into_iter()
    .find(|m| model.member(*m).name() == field)
    .unwrap_or_else(|| panic!("input field `{owner}.{field}` not found"));
  model
    .member(member)
    .default()
    .unwrap_or_else(|| panic!("default of `{owner}.{field}` not found"))
}

fn read_int_i128(model: &Model, id: ValueId) -> i128 {
  let ValueKind::Int(iv) = model.value(id).kind() else {
    panic!("expected Int, got {:?}", model.value(id).kind());
  };
  iv.to_i128().expect("fits i128")
}

fn read_int_u128(model: &Model, id: ValueId) -> u128 {
  let ValueKind::Int(iv) = model.value(id).kind() else {
    panic!("expected Int, got {:?}", model.value(id).kind());
  };
  iv.to_u128().expect("fits u128")
}

// ---------------------------------------------------------------------------------------------
// 1. Evaluation grid against Rust reference across widths 8, 16, 32, 64, 128 (2M5, N1, S14)
// ---------------------------------------------------------------------------------------------

/// Signed 256-bit exact integer for the test oracle (widths <= 128 never overflow this on
/// single-operator expressions).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct RefInt {
  neg: bool,
  mag: u128,
}

impl RefInt {
  fn from_i128(v: i128) -> Self {
    Self {
      neg: v < 0,
      mag: v.unsigned_abs(),
    }
  }

  fn fits(self, signed: bool, width: u32) -> bool {
    if signed {
      let limit_pos = if width == 128 {
        i128::MAX as u128
      } else {
        (1u128 << (width - 1)) - 1
      };
      let limit_neg = 1u128 << (width - 1);
      if self.neg {
        self.mag <= limit_neg
      } else {
        self.mag <= limit_pos
      }
    } else {
      let max = if width == 128 {
        u128::MAX
      } else {
        (1u128 << width) - 1
      };
      (!self.neg || self.mag == 0) && self.mag <= max
    }
  }
}

fn fits_i128_in(val: i128, signed: bool, width: u32) -> bool {
  RefInt::from_i128(val).fits(signed, width)
}

/// Reference evaluation of a single binary operator at `width` (<= 64) for signed types.
fn ref_signed_bin_le64(
  op: &str,
  a: i128,
  b: i128,
  width: u32,
  mode: IntegerArithmetic,
) -> Option<i128> {
  let min = -(1i128 << (width - 1));
  let max = (1i128 << (width - 1)) - 1;
  let mask = (1u128 << width) - 1;
  let fits = |v: i128| (min..=max).contains(&v);
  let res = match op {
    "+" => a.checked_add(b)?,
    "-" => a.checked_sub(b)?,
    "*" => a.checked_mul(b)?,
    "/" => {
      if b == 0 {
        return None;
      }
      a.checked_div(b)?
    }
    "%" => {
      if b == 0 {
        return None;
      }
      // Pinned exception (S14): MIN % -1 == 0 under every mode.
      if a == min && b == -1 {
        0
      } else {
        a.checked_rem(b)?
      }
    }
    "&" => a & b,
    "|" => a | b,
    "^" => a ^ b,
    "<<" => {
      if !(0..i128::from(width)).contains(&b) {
        return None;
      }
      let s = b as u32;
      if mode == IntegerArithmetic::Rust {
        let raw = ((a as u128).wrapping_shl(s)) & mask;
        let sign_bit = 1u128 << (width - 1);
        let signed_val = if raw & sign_bit != 0 {
          (raw as i128) - (1i128 << width)
        } else {
          raw as i128
        };
        return Some(signed_val);
      } else {
        // Exact product a * 2^s; must fit width.
        let prod = a.checked_mul(1i128.checked_shl(s)?)?;
        if !fits(prod) {
          return None;
        }
        return Some(prod);
      }
    }
    ">>" => {
      if !(0..i128::from(width)).contains(&b) {
        return None;
      }
      a >> (b as u32)
    }
    _ => unreachable!(),
  };
  if fits(res) { Some(res) } else { None }
}

/// Reference evaluation of a single binary operator at `width` (<= 64) for unsigned types.
fn ref_unsigned_bin_le64(
  op: &str,
  a: u128,
  b: u128,
  width: u32,
  mode: IntegerArithmetic,
) -> Option<u128> {
  let max = (1u128 << width) - 1;
  let fits = |v: u128| v <= max;
  let res = match op {
    "+" => a.checked_add(b)?,
    "-" => a.checked_sub(b)?,
    "*" => a.checked_mul(b)?,
    "/" => {
      if b == 0 {
        return None;
      }
      a / b
    }
    "%" => {
      if b == 0 {
        return None;
      }
      a % b
    }
    "&" => a & b,
    "|" => a | b,
    "^" => a ^ b,
    "<<" => {
      if b >= u128::from(width) {
        return None;
      }
      let s = b as u32;
      if mode == IntegerArithmetic::Rust {
        return Some((a.wrapping_shl(s)) & max);
      } else {
        let shifted = a.checked_shl(s)?;
        if !fits(shifted) {
          return None;
        }
        return Some(shifted);
      }
    }
    ">>" => {
      if b >= u128::from(width) {
        return None;
      }
      a >> (b as u32)
    }
    _ => unreachable!(),
  };
  if fits(res) { Some(res) } else { None }
}

fn ref_signed_bin_128(op: &str, a: i128, b: i128, mode: IntegerArithmetic) -> Option<i128> {
  match op {
    "+" => a.checked_add(b),
    "-" => a.checked_sub(b),
    "*" => a.checked_mul(b),
    "/" => a.checked_div(b),
    "%" => {
      if b == 0 {
        None
      } else if a == i128::MIN && b == -1 {
        Some(0)
      } else {
        a.checked_rem(b)
      }
    }
    "&" => Some(a & b),
    "|" => Some(a | b),
    "^" => Some(a ^ b),
    "<<" => {
      if !(0..128).contains(&b) {
        return None;
      }
      let s = b as u32;
      let shifted = a.checked_shl(s)?;
      if mode == IntegerArithmetic::Rust || (shifted >> s) == a {
        Some(shifted)
      } else {
        None
      }
    }
    ">>" => {
      if !(0..128).contains(&b) {
        None
      } else {
        a.checked_shr(b as u32)
      }
    }
    _ => unreachable!(),
  }
}

fn ref_unsigned_bin_128(op: &str, a: u128, b: u128, mode: IntegerArithmetic) -> Option<u128> {
  match op {
    "+" => a.checked_add(b),
    "-" => a.checked_sub(b),
    "*" => a.checked_mul(b),
    "/" => a.checked_div(b),
    "%" => a.checked_rem(b),
    "&" => Some(a & b),
    "|" => Some(a | b),
    "^" => Some(a ^ b),
    "<<" => {
      if b >= 128 {
        return None;
      }
      let s = b as u32;
      let shifted = a.checked_shl(s)?;
      if mode == IntegerArithmetic::Rust || (shifted >> s) == a {
        Some(shifted)
      } else {
        None
      }
    }
    ">>" => {
      if b >= 128 {
        None
      } else {
        a.checked_shr(b as u32)
      }
    }
    _ => unreachable!(),
  }
}

fn eval_batch(
  ty_name: &str,
  exprs: &[String],
  mode: IntegerArithmetic,
) -> Vec<Option<(bool, u128)>> {
  let mut src = String::from("type Query { ok: Int }\n");
  for (i, expr) in exprs.iter().enumerate() {
    let _ = writeln!(src, "const C{i}: {ty_name} = const {{ {expr} }}");
  }
  let options = Options::new().with_integer_arithmetic(mode);
  let analysis = analyze_opts(&src, &Limits::new(), &options);
  let model = analysis.model();
  (0..exprs.len())
    .map(|i| {
      let id = const_value(model, &format!("C{i}"));
      match model.value(id).kind() {
        ValueKind::Int(iv) => {
          let mag = iv
            .to_u128()
            .or_else(|| iv.to_i128().map(i128::unsigned_abs))
            .expect("grid value fits u128 magnitude");
          Some((iv.is_negative(), mag))
        }
        ValueKind::Unresolved => None,
        other => panic!("unexpected value kind for C{i} (`{}`): {other:?}", exprs[i]),
      }
    })
    .collect()
}

fn to_signed_pair(v: i128) -> (bool, u128) {
  (v < 0, v.unsigned_abs())
}

fn to_unsigned_pair(v: u128) -> (bool, u128) {
  (false, v)
}

#[test]
fn evaluation_grid_matches_rust_reference_across_widths_and_modes() {
  let modes = [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ];
  let bin_ops = ["+", "-", "*", "/", "%", "&", "|", "^", "<<", ">>"];

  // Signed widths 8, 16, 32, 64.
  for width in [8u32, 16, 32, 64] {
    let ty_name = format!("i{width}");
    let min = -(1i128 << (width - 1));
    let max = (1i128 << (width - 1)) - 1;
    let vals = [min, min + 1, -2, -1, 0, 1, 2, max - 1, max];
    let shifts = [0i128, 1, i128::from(width - 1), i128::from(width)];

    let mut exprs: Vec<String> = Vec::new();
    let mut expected: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];

    // Unary ops: -(a) and !a (use `a + 0` inside `-` to exercise unary Neg operator, not DC12).
    for &a in &vals {
      exprs.push(format!("-({a} + 0)"));
      let neg = a
        .checked_neg()
        .filter(|&v| fits_i128_in(v, true, width))
        .map(to_signed_pair);
      for exp in &mut expected {
        exp.push(neg);
      }
      exprs.push(format!("!({a})"));
      for exp in &mut expected {
        exp.push(Some(to_signed_pair(!a)));
      }
    }

    // Binary ops.
    for &op in &bin_ops {
      let rhs_slice: &[i128] = if matches!(op, "<<" | ">>") {
        &shifts
      } else {
        &vals
      };
      for &a in &vals {
        for &b in rhs_slice {
          exprs.push(format!("({a}) {op} ({b})"));
          for (mi, &mode) in modes.iter().enumerate() {
            expected[mi].push(ref_signed_bin_le64(op, a, b, width, mode).map(to_signed_pair));
          }
        }
      }
    }

    let mut got: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];
    for (mi, &mode) in modes.iter().enumerate() {
      got[mi] = eval_batch(&ty_name, &exprs, mode);
      for (idx, (actual, want)) in got[mi].iter().zip(expected[mi].iter()).enumerate() {
        assert_eq!(
          actual, want,
          "{ty_name} {mode:?} expr `{}`: got {actual:?}, want {want:?}",
          exprs[idx]
        );
      }
    }

    // Cross-mode invariants (N1): agreement whenever any two accept; EveryStep subset of others.
    for (idx, expr) in exprs.iter().enumerate() {
      let (fv, es, rs) = (got[0][idx], got[1][idx], got[2][idx]);
      if let Some(v) = es {
        assert_eq!(fv, Some(v), "EveryStep vs FinalValue on `{expr}`");
        assert_eq!(rs, Some(v), "EveryStep vs Rust on `{expr}`");
      }
      if let (Some(a), Some(b)) = (fv, rs) {
        assert_eq!(a, b, "FinalValue vs Rust disagreement on `{expr}`");
      }
    }
  }

  // Unsigned widths 8, 16, 32, 64.
  for width in [8u32, 16, 32, 64] {
    let ty_name = format!("u{width}");
    let max = (1u128 << width) - 1;
    let vals = [0u128, 1, 2, max / 2, max - 1, max];
    let shifts = [0u128, 1, u128::from(width - 1), u128::from(width)];

    let mut exprs: Vec<String> = Vec::new();
    let mut expected: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];

    for &a in &vals {
      exprs.push(format!("-({a} + 0)"));
      let neg = (a == 0).then_some((false, 0u128));
      for exp in &mut expected {
        exp.push(neg);
      }
      exprs.push(format!("!({a})"));
      for exp in &mut expected {
        exp.push(Some(to_unsigned_pair(max - a)));
      }
    }

    for &op in &bin_ops {
      let rhs_slice: &[u128] = if matches!(op, "<<" | ">>") {
        &shifts
      } else {
        &vals
      };
      for &a in &vals {
        for &b in rhs_slice {
          exprs.push(format!("({a}) {op} ({b})"));
          for (mi, &mode) in modes.iter().enumerate() {
            expected[mi].push(ref_unsigned_bin_le64(op, a, b, width, mode).map(to_unsigned_pair));
          }
        }
      }
    }

    let mut got: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];
    for (mi, &mode) in modes.iter().enumerate() {
      got[mi] = eval_batch(&ty_name, &exprs, mode);
      for (idx, (actual, want)) in got[mi].iter().zip(expected[mi].iter()).enumerate() {
        assert_eq!(
          actual, want,
          "{ty_name} {mode:?} expr `{}`: got {actual:?}, want {want:?}",
          exprs[idx]
        );
      }
    }

    for (idx, expr) in exprs.iter().enumerate() {
      let (fv, es, rs) = (got[0][idx], got[1][idx], got[2][idx]);
      if let Some(v) = es {
        assert_eq!(fv, Some(v), "EveryStep vs FinalValue on `{expr}`");
        assert_eq!(rs, Some(v), "EveryStep vs Rust on `{expr}`");
      }
      if let (Some(a), Some(b)) = (fv, rs) {
        assert_eq!(a, b, "FinalValue vs Rust disagreement on `{expr}`");
      }
    }
  }

  // Signed 128-bit grid (2N5: single-op expressions match Rust reference, MIN % -1 == 0).
  {
    let vals = [
      i128::MIN,
      i128::MIN + 1,
      -2,
      -1,
      0,
      1,
      2,
      i128::MAX - 1,
      i128::MAX,
    ];
    let shifts = [0i128, 1, 63, 127, 128];
    let mut exprs: Vec<String> = Vec::new();
    let mut expected: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];

    for &op in &bin_ops {
      let rhs_slice: &[i128] = if matches!(op, "<<" | ">>") {
        &shifts
      } else {
        &vals
      };
      for &a in &vals {
        for &b in rhs_slice {
          exprs.push(format!("({a}) {op} ({b})"));
          for (mi, &mode) in modes.iter().enumerate() {
            expected[mi].push(ref_signed_bin_128(op, a, b, mode).map(to_signed_pair));
          }
        }
      }
    }

    for (mi, &mode) in modes.iter().enumerate() {
      let got = eval_batch("i128", &exprs, mode);
      for (idx, (actual, want)) in got.iter().zip(expected[mi].iter()).enumerate() {
        assert_eq!(
          actual, want,
          "i128 {mode:?} expr `{}`: got {actual:?}, want {want:?}",
          exprs[idx]
        );
      }
    }
  }

  // Unsigned 128-bit grid.
  {
    let vals = [0u128, 1, 2, u128::MAX / 2, u128::MAX - 1, u128::MAX];
    let shifts = [0u128, 1, 64, 127, 128];
    let mut exprs: Vec<String> = Vec::new();
    let mut expected: [Vec<Option<(bool, u128)>>; 3] = [Vec::new(), Vec::new(), Vec::new()];

    for &op in &bin_ops {
      let rhs_slice: &[u128] = if matches!(op, "<<" | ">>") {
        &shifts
      } else {
        &vals
      };
      for &a in &vals {
        for &b in rhs_slice {
          exprs.push(format!("({a}) {op} ({b})"));
          for (mi, &mode) in modes.iter().enumerate() {
            expected[mi].push(ref_unsigned_bin_128(op, a, b, mode).map(to_unsigned_pair));
          }
        }
      }
    }

    for (mi, &mode) in modes.iter().enumerate() {
      let got = eval_batch("u128", &exprs, mode);
      for (idx, (actual, want)) in got.iter().zip(expected[mi].iter()).enumerate() {
        assert_eq!(
          actual, want,
          "u128 {mode:?} expr `{}`: got {actual:?}, want {want:?}",
          exprs[idx]
        );
      }
    }
  }

  // FinalValue multi-step intermediate overflow then cancel at i128 and u128.
  let wide_cancel = format!(
    "const U: u128 = const {{ {umax} + {umax} - {umax} }}\n\
     const S: i128 = const {{ ({imax} + {imax}) - {imax} }}\n\
     const P: u128 = const {{ ({umax} * 3) / 3 }}\n\
     type Query {{ ok: Int }}\n",
    umax = u128::MAX,
    imax = i128::MAX
  );
  let analysis = analyze_text(&wide_cancel);
  assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  assert_eq!(read_int_u128(model, const_value(model, "U")), u128::MAX);
  assert_eq!(read_int_i128(model, const_value(model, "S")), i128::MAX);
  assert_eq!(read_int_u128(model, const_value(model, "P")), u128::MAX);
}

// ---------------------------------------------------------------------------------------------
// 2. Identities past 128 bits (u256 / i256)
// ---------------------------------------------------------------------------------------------

#[test]
fn wide_integer_identities_past_128_bits() {
  let text = "\
    const A: u256 = 0x123456789ABCDEF0_FEDCBA9876543210_0123456789ABCDEF_1122334455667788\n\
    const B: u256 = 0x0000000000000001_0000000000000002_0000000000000003_0000000000000005\n\
    const MUL_DIV: u256 = const { (A * B) / B }\n\
    const ADD_SUB: u256 = const { A + B - B }\n\
    const NOT_NOT: u256 = const { !!A }\n\
    const SHL_SHR: u256 = const { ((A >> 100) << 100) >> 100 }\n\
    const A_SHR: u256 = const { A >> 100 }\n\
    const S_MIN: i256 = const { -1 << 255 }\n\
    const S_REM: i256 = const { S_MIN % -1 }\n\
    const S_NOT_NOT: i256 = const { !!S_MIN }\n\
    const S_ADD_SUB: i256 = const { S_MIN + S_MIN - S_MIN }\n\
    type Query { ok: Int }\n";
  let analysis = analyze_wide(text, &Limits::new(), &Options::new());
  assert!(clean(&analysis), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let bytes_of = |name: &str| {
    let ValueKind::Int(iv) = model.value(const_value(model, name)).kind() else {
      panic!("{name} is not int");
    };
    (iv.is_negative(), iv.magnitude().to_vec())
  };
  assert_eq!(bytes_of("MUL_DIV"), bytes_of("A"));
  assert_eq!(bytes_of("ADD_SUB"), bytes_of("A"));
  assert_eq!(bytes_of("NOT_NOT"), bytes_of("A"));
  assert_eq!(bytes_of("SHL_SHR"), bytes_of("A_SHR"));
  assert_eq!(bytes_of("S_REM"), (false, vec![]));
  assert_eq!(bytes_of("S_NOT_NOT"), bytes_of("S_MIN"));
  assert_eq!(bytes_of("S_ADD_SUB"), bytes_of("S_MIN"));

  // Under EveryStep, `(A * B) / B` overflows at `*`.
  let es = analyze_wide(
    text,
    &Limits::new(),
    &Options::new().with_integer_arithmetic(IntegerArithmetic::EveryStep),
  );
  assert!(codes(&es).contains(&ARITH_OVERFLOW));
}

// ---------------------------------------------------------------------------------------------
// 3. Switch table row-by-row & refused shift idioms (2M7, 2S8)
// ---------------------------------------------------------------------------------------------

#[test]
fn integer_arithmetic_switch_table_and_refused_idioms() {
  let fv = Options::new().with_integer_arithmetic(IntegerArithmetic::FinalValue);
  let es = Options::new().with_integer_arithmetic(IntegerArithmetic::EveryStep);
  let rs = Options::new().with_integer_arithmetic(IntegerArithmetic::Rust);

  // `200 + 100 - 100` at u8: 200 / refused at `+` / refused at `+`.
  let t1 = "const X: u8 = const { 200 + 100 - 100 }\ntype Query { ok: Int }\n";
  let a = analyze_opts(t1, &Limits::new(), &fv);
  assert!(clean(&a), "{:#?}", a.diagnostics());
  assert_eq!(read_int_u128(a.model(), const_value(a.model(), "X")), 200);
  for opts in [&es, &rs] {
    let r = analyze_opts(t1, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    assert_eq!(
      reported(&r)[0].primary(),
      at(schema_file(&r), t1, "+", 0),
      "overflow must point at `+`"
    );
  }

  // `255 << 1` at u8: refused at `<<` / refused at `<<` / 254.
  let t2 = "const X: u8 = const { 255 << 1 }\ntype Query { ok: Int }\n";
  for opts in [&fv, &es] {
    let r = analyze_opts(t2, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), t2, "<<", 0));
  }
  let r = analyze_opts(t2, &Limits::new(), &rs);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_u128(r.model(), const_value(r.model(), "X")), 254);

  // `!0 << 4` at u32: refused at `<<` / refused at `<<` / 0xFFFF_FFF0.
  let t3 = "const X: u32 = const { !0 << 4 }\ntype Query { ok: Int }\n";
  for opts in [&fv, &es] {
    let r = analyze_opts(t3, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), t3, "<<", 0));
  }
  let r = analyze_opts(t3, &Limits::new(), &rs);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(
    read_int_u128(r.model(), const_value(r.model(), "X")),
    0xFFFF_FFF0
  );

  // `1 << 31` at i32: refused at `<<` / refused at `<<` / -2147483648.
  let t4 = "const X: i32 = const { 1 << 31 }\ntype Query { ok: Int }\n";
  for opts in [&fv, &es] {
    let r = analyze_opts(t4, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), t4, "<<", 0));
  }
  let r = analyze_opts(t4, &Limits::new(), &rs);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(
    read_int_i128(r.model(), const_value(r.model(), "X")),
    i128::from(i32::MIN)
  );

  // `(255 << 1) >> 1` at u8: refused at `<<` / refused at `<<` / 127.
  let t5 = "const X: u8 = const { (255 << 1) >> 1 }\ntype Query { ok: Int }\n";
  for opts in [&fv, &es] {
    let r = analyze_opts(t5, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), t5, "<<", 0));
  }
  let r = analyze_opts(t5, &Limits::new(), &rs);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_u128(r.model(), const_value(r.model(), "X")), 127);

  // `(1 << 31) - 1` at i32 (2S8): refused at `<<` under FinalValue & EveryStep (with help naming
  // `!(-1 << 31)`, `0x7FFF_FFFF`, `!0xF`, `Options::integer_arithmetic`), refused at `-` under Rust.
  let t6 = "const X: i32 = const { (1 << 31) - 1 }\ntype Query { ok: Int }\n";
  for opts in [&fv, &es] {
    let r = analyze_opts(t6, &Limits::new(), opts);
    assert_eq!(codes(&r), [ARITH_OVERFLOW]);
    let diag = reported(&r)[0];
    assert_eq!(diag.primary(), at(schema_file(&r), t6, "<<", 0));
    let help = diag.help().expect("shift overflow help");
    assert!(help.contains("!(-1 << 31)"), "{help}");
    assert!(help.contains("0x7FFF_FFFF"), "{help}");
    assert!(help.contains("!0xF"), "{help}");
    assert!(help.contains("Options::integer_arithmetic"), "{help}");
  }
  let r = analyze_opts(t6, &Limits::new(), &rs);
  assert_eq!(codes(&r), [ARITH_OVERFLOW]);
  assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), t6, "-", 0));

  // `!(-1 << 31)` at i32 == 2147483647 and `!0xF` at u32 == 0xFFFF_FFF0 under all three modes.
  let t7 = "const MAX32: i32 = const { !(-1 << 31) }\n\
            const MASK: u32 = const { !0xF }\n\
            type Query { ok: Int }\n";
  for opts in [&fv, &es, &rs] {
    let r = analyze_opts(t7, &Limits::new(), opts);
    assert!(clean(&r), "{opts:?}: {:#?}", r.diagnostics());
    assert_eq!(
      read_int_i128(r.model(), const_value(r.model(), "MAX32")),
      i128::from(i32::MAX)
    );
    assert_eq!(
      read_int_u128(r.model(), const_value(r.model(), "MASK")),
      0xFFFF_FFF0
    );
  }
}

// ---------------------------------------------------------------------------------------------
// 4. Exact operators, shift amounts (DC18), NonZero, literal codes (DC19)
// ---------------------------------------------------------------------------------------------

#[test]
fn exact_operators_shift_amounts_nonzero_and_literal_codes() {
  // `!` of an operand outside an unsigned type is refused; at signed, `-a - 1` works for any `a`.
  let bad_not = "const X: u8 = const { !(200 + 100) }\ntype Query { ok: Int }\n";
  let r = analyze_text(bad_not);
  assert_eq!(codes(&r), [ARITH_OVERFLOW]);
  assert_eq!(
    reported(&r)[0].primary(),
    at(schema_file(&r), bad_not, "!", 0)
  );

  let ok_signed_not = "const X: i8 = const { !(200 + 100) + 301 }\ntype Query { ok: Int }\n";
  let r = analyze_text(ok_signed_not);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_i128(r.model(), const_value(r.model(), "X")), 0);

  // `>>` floors negative values, and `&`, `|`, `^` act on two's complement exact values.
  let exact = "\
    const A: i8 = const { -1 >> 1 }\n\
    const B: i8 = const { -3 >> 1 }\n\
    const C: i8 = const { -8 >> 2 }\n\
    const D: u16 = const { -1 & 0xFF }\n\
    const E: u8 = const { (1 - 2) & 0xFF }\n\
    const F: i8 = const { (0 - 1) | 0 }\n\
    const G: i8 = const { (0 - 1) ^ (0 - 1) }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(exact);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  assert_eq!(read_int_i128(m, const_value(m, "A")), -1);
  assert_eq!(read_int_i128(m, const_value(m, "B")), -2);
  assert_eq!(read_int_i128(m, const_value(m, "C")), -2);
  assert_eq!(read_int_u128(m, const_value(m, "D")), 255);
  assert_eq!(read_int_u128(m, const_value(m, "E")), 255);
  assert_eq!(read_int_i128(m, const_value(m, "F")), -1);
  assert_eq!(read_int_i128(m, const_value(m, "G")), 0);

  // Shift amount >= width is `shift-out-of-range` under all 3 modes, even when operand would overflow.
  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let opts = Options::new().with_integer_arithmetic(mode);
    for (src, op) in [
      (
        "const X: u8 = const { 0 << 8 }\ntype Query { ok: Int }\n",
        "<<",
      ),
      (
        "const X: u8 = const { 1 >> 8 }\ntype Query { ok: Int }\n",
        ">>",
      ),
      (
        "const X: u8 = const { 255 << 8 }\ntype Query { ok: Int }\n",
        "<<",
      ),
      (
        "const X: u8 = const { 1 << (4 + 4) }\ntype Query { ok: Int }\n",
        "<<",
      ),
    ] {
      let r = analyze_opts(src, &Limits::new(), &opts);
      assert_eq!(codes(&r), [SHIFT_RANGE], "{mode:?}: {src}");
      assert_eq!(reported(&r)[0].primary(), at(schema_file(&r), src, op, 0));
    }
  }

  // Shift RHS is typed `u32` as a position of its own (DC18).
  let r = analyze_text("const X: u8 = const { 1 << 2u32 }\ntype Query { ok: Int }\n");
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_u128(r.model(), const_value(r.model(), "X")), 4);

  let r = analyze_text("const X: u8 = const { 1 << 2u8 }\ntype Query { ok: Int }\n");
  assert_eq!(codes(&r), [INVALID_OP]);

  // Negative or oversized shift amounts report `shift-out-of-range` at the shift operator with
  // both operand labels (§5.3, DC18).
  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let opts = Options::new().with_integer_arithmetic(mode);
    for (src, op) in [
      (
        "const X: u8 = const { 1 << -1 }\ntype Query { ok: Int }\n",
        "<<",
      ),
      (
        "const X: u8 = const { 1 >> -1 }\ntype Query { ok: Int }\n",
        ">>",
      ),
      (
        "const NEG: i8 = -1\nconst X: u8 = const { 1 << NEG }\ntype Query { ok: Int }\n",
        "<<",
      ),
      (
        "const X: u8 = const { 1 << 5000000000 }\ntype Query { ok: Int }\n",
        "<<",
      ),
      (
        "const X: u8 = const { 1 << 99999999999999999999999999999999 }\ntype Query { ok: Int }\n",
        "<<",
      ),
    ] {
      let r = analyze_opts(src, &Limits::new(), &opts);
      assert_eq!(codes(&r), [SHIFT_RANGE], "{mode:?}: {src}");
      let diag = reported(&r)[0];
      assert_eq!(diag.primary(), at(schema_file(&r), src, op, 0));
      assert!(
        diag.labels() >= 2,
        "{mode:?}: expected both operand labels: {diag:#?}"
      );
    }
  }

  let r = analyze_text("const X: u8 = const { 1 << (1 - 2) }\ntype Query { ok: Int }\n");
  assert_eq!(codes(&r), [SHIFT_RANGE]);
  assert_eq!(
    reported(&r)[0].primary(),
    at(
      schema_file(&r),
      "const X: u8 = const { 1 << (1 - 2) }\ntype Query { ok: Int }\n",
      "<<",
      0
    )
  );
  assert!(reported(&r)[0].labels() >= 2);

  // Division and remainder by zero.
  for src in [
    "const X: i32 = const { 1 / 0 }\ntype Query { ok: Int }\n",
    "const X: i32 = const { 1 % 0 }\ntype Query { ok: Int }\n",
    "const X: i32 = const { 10 / (3 - 3) }\ntype Query { ok: Int }\n",
  ] {
    let r = analyze_text(src);
    assert_eq!(codes(&r), [DIV_ZERO], "{src}");
  }

  // NonZero<P>: zero final result -> `nonzero-zero`, non-zero -> ok.
  let nz_zero = "const X: NonZero<u8> = const { 1 - 1 }\ntype Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(nz_zero)), [ZERO]);

  let nz_ok = "const X: NonZero<u8> = const { 200 + 100 - 100 }\ntype Query { ok: Int }\n";
  let r = analyze_text(nz_ok);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_u128(r.model(), const_value(r.model(), "X")), 200);

  // Final check overflow names exact value and type range in message.
  let fin = "const X: u8 = const { 200 + 100 }\ntype Query { ok: Int }\n";
  let r = analyze_text(fin);
  assert_eq!(codes(&r), [ARITH_OVERFLOW]);
  let msg = reported(&r)[0].to_string();
  assert!(msg.contains("300"), "{msg}");
  assert!(msg.contains("u8"), "{msg}");

  // DC19: literal alone in a block keeps literal's codes (`width-overflow`), and suffixed literal
  // operand checks its own width even under `FinalValue`.
  assert_eq!(
    codes(&analyze_text(
      "const X: u8 = const { 300 }\ntype Query { ok: Int }\n"
    )),
    [WIDTH]
  );
  assert_eq!(
    codes(&analyze_text(
      "const X: u8 = const { 300u8 - 100u8 }\ntype Query { ok: Int }\n"
    )),
    [WIDTH]
  );
}

// ---------------------------------------------------------------------------------------------
// 5. DC12 sign folding
// ---------------------------------------------------------------------------------------------

#[test]
fn dc12_sign_folding_in_blocks() {
  let ok_src = "\
    const A: i8 = const { -128 }\n\
    const B: i8 = const { -128i8 }\n\
    const C: i8 = const { -(128) }\n\
    const D: i8 = const { - -1 }\n\
    const E: f32 = const { -1.5f32 }\n\
    type Query { ok: Int }\n";
  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let r = analyze_opts(
      ok_src,
      &Limits::new(),
      &Options::new().with_integer_arithmetic(mode),
    );
    assert!(clean(&r), "{mode:?}: {:#?}", r.diagnostics());
    let m = r.model();
    for name in ["A", "B", "C"] {
      let id = const_value(m, name);
      assert_eq!(read_int_i128(m, id), -128, "{mode:?} {name}");
      assert!(
        m.value(id).expr().is_none(),
        "{mode:?} {name}: folded sign must be a literal with expr() == None"
      );
    }
    let d_id = const_value(m, "D");
    assert_eq!(read_int_i128(m, d_id), 1, "{mode:?} D");
    let Some(Expr::Unary(u)) = m.value(d_id).expr() else {
      panic!("{mode:?} D: expected Unary Neg");
    };
    assert_eq!(u.op(), UnaryOp::Neg);
    assert_eq!(read_int_i128(m, u.operand()), -1);
    assert!(m.value(u.operand()).expr().is_none());

    let e_id = const_value(m, "E");
    assert!(m.value(e_id).expr().is_none());
    let ValueKind::Float(fv) = m.value(e_id).kind() else {
      panic!("E is not float");
    };
    assert_eq!(fv.to_f64(), -1.5);
  }

  // `-(-128)` at i8 overflows (negating -128 gives +128).
  let ov = "const X: i8 = const { -(-128) }\ntype Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(ov)), [ARITH_OVERFLOW]);
}

// ---------------------------------------------------------------------------------------------
// 6. Floats & Options::integer_operands_in_floats + 2M4 integer exactness
// ---------------------------------------------------------------------------------------------

#[test]
fn float_expressions_and_options() {
  // Distinct f32 vs f64 IEEE 754 rounding, remainder, and -0.0.
  let src = "\
    const F32_ROUND: f32 = const { 16777216.0 + 1.0 }\n\
    const F64_ROUND: f64 = const { 16777216.0 + 1.0 }\n\
    const F32_ADD: f32 = const { 0.1 + 0.2 }\n\
    const F64_ADD: f64 = const { 0.1 + 0.2 }\n\
    const F32_DIV: f32 = const { 1.0 / 3.0 }\n\
    const F64_DIV: f64 = const { 1.0 / 3.0 }\n\
    const F64_REM: f64 = const { 5.5 % 2.0 }\n\
    const F64_NREM: f64 = const { -1.5 % 1.0 }\n\
    const NEG_ZERO: f64 = const { -1.0 * 0.0 }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(src);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let fval = |name: &str| {
    let ValueKind::Float(fv) = m.value(const_value(m, name)).kind() else {
      panic!("{name} is not float");
    };
    fv.to_f64()
  };
  assert_eq!(fval("F32_ROUND"), f64::from(16777216.0_f32 + 1.0_f32));
  assert_eq!(fval("F64_ROUND"), 16777216.0_f64 + 1.0_f64);
  assert_ne!(fval("F32_ROUND"), fval("F64_ROUND"));
  assert_eq!(fval("F32_ADD"), f64::from(0.1_f32 + 0.2_f32));
  assert_eq!(fval("F64_ADD"), 0.1_f64 + 0.2_f64);
  assert_ne!(fval("F32_ADD"), fval("F64_ADD"));
  assert_eq!(fval("F32_DIV"), f64::from(1.0_f32 / 3.0_f32));
  assert_eq!(fval("F64_DIV"), 1.0_f64 / 3.0_f64);
  assert_eq!(fval("F64_REM"), 1.5);
  assert_eq!(fval("F64_NREM"), -0.5);
  assert!(fval("NEG_ZERO") == 0.0 && fval("NEG_ZERO").is_sign_negative());

  // Overflow to infinity and division/remainder by zero.
  assert_eq!(
    codes(&analyze_text(
      "const X: f32 = const { 1e38 * 10.0 }\ntype Query { ok: Int }\n"
    )),
    [ARITH_OVERFLOW]
  );
  assert_eq!(
    codes(&analyze_text(
      "const X: f64 = const { 1e308 * 10.0 }\ntype Query { ok: Int }\n"
    )),
    [ARITH_OVERFLOW]
  );
  for s in [
    "const X: f64 = const { 1.0 / 0.0 }\ntype Query { ok: Int }\n",
    "const X: f64 = const { 1.0 % 0.0 }\ntype Query { ok: Int }\n",
    "const X: f32 = const { 0.0 / 0.0 }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(s)), [DIV_ZERO], "{s}");
  }

  // Disallowed bitwise operators on floats.
  for s in [
    "const X: f64 = const { 1.0 << 1 }\ntype Query { ok: Int }\n",
    "const X: f64 = const { 1.0 & 2.0 }\ntype Query { ok: Int }\n",
    "const X: f64 = const { !1.0 }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(s)), [INVALID_OP], "{s}");
  }

  // `2 * PI` refused by default with help naming `2.0` / `2f64`, accepted under
  // `Options::integer_operands_in_floats`.
  let mix = "const PI: f64 = 3.141592653589793\n\
             const TWO: u32 = 2\n\
             const TAU: f64 = const { 2 * PI }\n\
             const TAU2: f64 = const { TWO * PI }\n\
             type Query { ok: Int }\n";
  let r = analyze_text(mix);
  assert_eq!(codes(&r), [INVALID_OP, INVALID_OP]);
  let help = reported(&r)[0].help().expect("help for 2 * PI");
  assert!(help.contains("2.0") || help.contains("2f64"), "{help}");

  let allow_int_in_float = Options::new().with_integer_operands_in_floats(true);
  let r = analyze_opts(mix, &Limits::new(), &allow_int_in_float);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let ValueKind::Float(tau) = m.value(const_value(m, "TAU")).kind() else {
    panic!("TAU is not float");
  };
  assert_eq!(tau.to_f64(), 2.0 * core::f64::consts::PI);

  // 2M4: integer constant past 2^53 is NEVER rounded even when both switches are on.
  let exact_int = "const BIG: u64 = 9007199254740993\n\
                   const F: f64 = const { BIG + 0.0 }\n\
                   type Query { ok: Int }\n";
  let both = Options::new()
    .with_integer_operands_in_floats(true)
    .with_rounded_float_constants(true);
  let r = analyze_opts(exact_int, &Limits::new(), &both);
  assert_eq!(codes(&r), [INVALID_CONST]);

  // Float constant `PI: f64` in `f32` expression: refused by default, rounded under
  // `rounded_float_constants`.
  let round_f = "const PI: f64 = 3.141592653589793\n\
                 const HALF: f32 = const { PI / 2.0 }\n\
                 type Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(round_f)), [INVALID_CONST]);
  let r = analyze_opts(
    round_f,
    &Limits::new(),
    &Options::new().with_rounded_float_constants(true),
  );
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let ValueKind::Float(half) = r.model().value(const_value(r.model(), "HALF")).kind() else {
    panic!("HALF is not float");
  };
  assert_eq!(
    half.to_f64(),
    f64::from((core::f64::consts::PI as f32) / 2.0_f32)
  );
}

// ---------------------------------------------------------------------------------------------
// 7. Booleans
// ---------------------------------------------------------------------------------------------

#[test]
fn boolean_expressions() {
  let ok = "\
    const FLAG: bool = true\n\
    const A: bool = const { !true }\n\
    const B: bool = const { !!false }\n\
    const C: bool = const { !FLAG }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(ok);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  assert!(matches!(
    m.value(const_value(m, "A")).kind(),
    ValueKind::Bool(false)
  ));
  assert!(matches!(
    m.value(const_value(m, "B")).kind(),
    ValueKind::Bool(false)
  ));
  assert!(matches!(
    m.value(const_value(m, "C")).kind(),
    ValueKind::Bool(false)
  ));

  for bad in [
    "const X: bool = const { -true }\ntype Query { ok: Int }\n",
    "const X: bool = const { true + false }\ntype Query { ok: Int }\n",
    "const X: bool = const { true & false }\ntype Query { ok: Int }\n",
    "const X: bool = const { true | false }\ntype Query { ok: Int }\n",
    "const X: bool = const { true ^ false }\ntype Query { ok: Int }\n",
    "const X: bool = const { !1 }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(bad)), [INVALID_OP], "{bad}");
  }
}

// ---------------------------------------------------------------------------------------------
// 8. By-value constants in expressions (2N10) & Value::is_in_range() (DC22)
// ---------------------------------------------------------------------------------------------

#[test]
fn by_value_constants_and_is_in_range() {
  let src = "\
    const KB: u32 = 1024\n\
    const EIGHTH: u8 = const { KB / 8 }\n\
    const WIDE: u64 = const { 4 * KB }\n\
    const MID: u8 = const { 200 + 100 - 100 }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(src);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let kb_def = lookup_def(m, "^::app::KB");

  // `KB / 8` at u8 == 128; `KB` operand is out of u8 range, keeps Expr::Constant(KB) and text "1024".
  let eighth = const_value(m, "EIGHTH");
  assert_eq!(read_int_u128(m, eighth), 128);
  assert!(m.value(eighth).is_in_range());
  let Some(Expr::Binary(div)) = m.value(eighth).expr() else {
    panic!("expected Binary Div");
  };
  assert_eq!(div.op(), BinaryOp::Div);
  let kb_op = m.value(div.left());
  assert!(
    !kb_op.is_in_range(),
    "KB=1024 is out of u8 range under FinalValue"
  );
  let Some(Expr::Constant(cuse)) = kb_op.expr() else {
    panic!("expected Expr::Constant on KB operand");
  };
  assert_eq!(cuse.def(), kb_def);
  let path = kb_op.path().expect("KB path");
  assert_eq!(path.root(), PathRoot::Relative);
  assert_eq!(m.name(path.segments()[0]), "KB");
  let ValueKind::Int(kb_int) = kb_op.kind() else {
    panic!("KB operand not int");
  };
  assert_eq!(kb_int.to_u128(), Some(1024));
  assert_eq!(kb_int.text(), "1024");

  assert_eq!(read_int_u128(m, const_value(m, "WIDE")), 4096);

  // `200 + 100 - 100` at u8: `200 + 100` has is_in_range() == false; root and leaves true.
  let mid = const_value(m, "MID");
  assert_eq!(read_int_u128(m, mid), 200);
  assert!(m.value(mid).is_in_range());
  let Some(Expr::Binary(sub)) = m.value(mid).expr() else {
    panic!("expected Binary Sub");
  };
  let add_val = m.value(sub.left());
  assert_eq!(read_int_u128(m, sub.left()), 300);
  assert!(!add_val.is_in_range());
  assert!(m.value(sub.right()).is_in_range());
  let Some(Expr::Binary(add)) = add_val.expr() else {
    panic!("expected Binary Add");
  };
  assert!(m.value(add.left()).is_in_range());
  assert!(m.value(add.right()).is_in_range());

  // Under EveryStep and Rust, `KB / 8` at u8 is refused because KB (1024) is not in u8.
  let kb_div =
    "const KB: u32 = 1024\nconst EIGHTH: u8 = const { KB / 8 }\ntype Query { ok: Int }\n";
  for mode in [IntegerArithmetic::EveryStep, IntegerArithmetic::Rust] {
    let opts = Options::new().with_integer_arithmetic(mode);
    let r = analyze_opts(kb_div, &Limits::new(), &opts);
    assert!(!r.is_ok(), "{mode:?} must refuse KB / 8 at u8");
  }
}

// ---------------------------------------------------------------------------------------------
// 9. Prefixed byte and id strings (DC14), bytes list expressions, set/map duplicates
// ---------------------------------------------------------------------------------------------

#[test]
fn prefixed_strings_and_bytes_list_expressions() {
  let ok = "\
    const PNG: bytes = const { b\"\\x89PNG\\r\\n\" }\n\
    const UTF8: bytes = const { b\"é\" }\n\
    const EMOJI1: bytes = const { b\"\\u{1F600}\" }\n\
    const EMOJI2: bytes = const { b\"\\uD83D\\uDE00\" }\n\
    const RAW_BLOCK: bytes = const { b\"\"\"\\x41\"\"\" }\n\
    const ID1: id = const { i\"7\" }\n\
    const ID2: id = const { i\"\"\"hello\"\"\" }\n\
    const LIST_EXPR: bytes = const { [1 + 2, 0xFF, 200 + 100 - 100] }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(ok);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let bytes_of = |name: &str| {
    let ValueKind::Bytes(b) = m.value(const_value(m, name)).kind() else {
      panic!("{name} is not Bytes");
    };
    b.to_vec()
  };
  assert_eq!(bytes_of("PNG"), b"\x89PNG\r\n");
  assert_eq!(bytes_of("UTF8"), "é".as_bytes());
  assert_eq!(bytes_of("EMOJI1"), [0xF0, 0x9F, 0x98, 0x80]);
  assert_eq!(bytes_of("EMOJI2"), [0xF0, 0x9F, 0x98, 0x80]);
  assert_eq!(bytes_of("RAW_BLOCK"), b"\\x41");
  assert_eq!(bytes_of("LIST_EXPR"), [3, 255, 200]);

  let ValueKind::String(id1) = m.value(const_value(m, "ID1")).kind() else {
    panic!("ID1 is not String");
  };
  assert_eq!(id1, "7");
  let ValueKind::String(id2) = m.value(const_value(m, "ID2")).kind() else {
    panic!("ID2 is not String");
  };
  assert_eq!(id2, "hello");

  // Wrong-type refusals.
  for bad in [
    "const X: string = const { b\"x\" }\ntype Query { ok: Int }\n",
    "const X: id = const { b\"x\" }\ntype Query { ok: Int }\n",
    "const X: string = const { i\"7\" }\ntype Query { ok: Int }\n",
    "const X: bytes = const { i\"7\" }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(bad)), [INVALID_CONST], "{bad}");
  }

  // Overflow in bytes list expression.
  assert_eq!(
    codes(&analyze_text(
      "const X: bytes = const { [200 + 100] }\ntype Query { ok: Int }\n"
    )),
    [ARITH_OVERFLOW]
  );

  // Duplicate detection across prefixed strings / expressions in sets.
  for dup in [
    "scalar BytesSet<T> @set\ninput I { s: BytesSet<bytes> = set!{ const { b\"x\" }, \"x\" } }\ntype Query { ok: Int }\n",
    "use ^::std::HashSet\ninput I { s: HashSet<id> = set!{ const { i\"7\" }, 7 } }\ntype Query { ok: Int }\n",
    "use ^::std::HashSet\ninput I { s: HashSet<u8> = set!{ const { 1 + 2 }, 3 } }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(dup)), [COLLECTION], "{dup}");
  }
}

// ---------------------------------------------------------------------------------------------
// 10. Custom scalars S5 / DC36 & blocks at non-arithmetic types
// ---------------------------------------------------------------------------------------------

#[test]
fn custom_scalars_s5_dc36_and_blocks_at_other_types() {
  // Directly at a custom scalar: any block is `invalid-operand` at the block (S5).
  for src in [
    "scalar Json\ninput I { x: Json = const { 1 } }\ntype Query { ok: Int }\n",
    "scalar Json\ninput I { x: Json = const { 1 + 2 } }\ntype Query { ok: Int }\n",
    "scalar Json\nconst META: Json = { a: 1 }\ninput I { x: Json = const { META } }\ntype Query { ok: Int }\n",
    "scalar Json\ninput I { x: Json = const { null } }\ntype Query { ok: Int }\n",
  ] {
    let r = analyze_text(src);
    assert_eq!(codes(&r), [INVALID_OP], "{src}");
    let block_start = src.find("const {").unwrap();
    let block_end = block_start + src[block_start..].find('}').unwrap() + 1;
    assert_eq!(
      reported(&r)[0].primary(),
      Location::new(
        schema_file(&r).get(),
        SimpleSpan::new(block_start, block_end)
      ),
      "{src}"
    );
  }

  // Inside a block at a custom scalar element/field: literal is `invalid-operand` at the value;
  // outside a block accepted; constant of scalar's own type inside block accepted (DC36)!
  let bad_list = "scalar Json\ninput I { xs: [Json] = const { [1] } }\ntype Query { ok: Int }\n";
  let r = analyze_text(bad_list);
  assert_eq!(codes(&r), [INVALID_OP]);
  assert_eq!(
    reported(&r)[0].primary(),
    at(schema_file(&r), bad_list, "1", 0)
  );

  let bad_field = "scalar Json\ninput W { meta: Json }\ninput I { w: W = const { { meta: { a: 1 } } } }\ntype Query { ok: Int }\n";
  let r = analyze_text(bad_field);
  assert_eq!(codes(&r), [INVALID_OP]);
  assert_eq!(
    reported(&r)[0].primary(),
    at(schema_file(&r), bad_field, "{ a: 1 }", 0)
  );

  let ok_dc36 = "\
    scalar Json\n\
    const META: Json = { a: 1 }\n\
    input W { n: u8  meta: Json }\n\
    input I {\n\
      outside_list: [Json] = [1]\n\
      outside_field: W = { n: 1, meta: { a: 1 } }\n\
      in_block_list: [Json] = const { [META] }\n\
      in_block_field: W = const { { n: 1 + 2, meta: META } }\n\
      in_block_null: W = const { { n: 1, meta: null } }\n\
    }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(ok_dc36);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let meta_def = lookup_def(m, "^::app::META");
  let list_val = default_of(m, "I", "in_block_list");
  let ValueKind::List(elems) = m.value(list_val).kind() else {
    panic!("expected list");
  };
  let elem = m.value(elems[0]);
  let ValueKind::Literal(lit) = elem.kind() else {
    panic!("expected copied literal");
  };
  assert_eq!(lit.text(), "{ a: 1 }");
  let Some(Expr::Constant(cuse)) = elem.expr() else {
    panic!("expected Expr::Constant(META)");
  };
  assert_eq!(cuse.def(), meta_def);

  // Operator at non-arithmetic types -> `invalid-operand` at operator.
  for bad in [
    "const X: string = const { \"a\" + \"b\" }\ntype Query { ok: Int }\n",
    "const X: id = const { i\"a\" + i\"b\" }\ntype Query { ok: Int }\n",
    "const X: bytes = const { b\"a\" + b\"b\" }\ntype Query { ok: Int }\n",
    "const X: char = const { 'a' + 'b' }\ntype Query { ok: Int }\n",
  ] {
    assert_eq!(codes(&analyze_text(bad)), [INVALID_OP], "{bad}");
  }

  // Block without operator at aggregate/scalar types, and lone-value list coercion.
  let ok_other = "\
    enum Color { RED }\n\
    input Pt { x: i32  y: i32 }\n\
    input I {\n\
      s: string = const { \"hi\" }\n\
      c: char = const { 'a' }\n\
      e: Color = const { Color::RED }\n\
      xs: [u8] = const { [1, 1 + 2] }\n\
      lone: [u8] = const { 1 + 2 }\n\
      pt: Pt = const { { x: 1, y: 2 - 5 } }\n\
    }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(ok_other);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let ValueKind::List(lone) = m.value(default_of(m, "I", "lone")).kind() else {
    panic!("expected list for lone");
  };
  assert_eq!(lone.len(), 1);
  assert_eq!(read_int_u128(m, lone[0]), 3);
}

// ---------------------------------------------------------------------------------------------
// 11. Block and paren transparent in constants' graph (2M2, gate S5)
// ---------------------------------------------------------------------------------------------

#[test]
fn block_and_paren_transparent_in_constants_graph() {
  for src in [
    "const ROOTS: [Node] = const { [{}] }\ninput Node { next: [Node] = ROOTS }\ntype Query { ok: Int }\n",
    "const ROOTS: [Node] = const { ([{}]) }\ninput Node { next: [Node] = ROOTS }\ntype Query { ok: Int }\n",
  ] {
    let r = analyze_text(src);
    assert_eq!(codes(&r), [CONST_CYCLE], "{src}");
    assert_eq!(
      reported(&r)[0].primary(),
      at(schema_file(&r), src, "ROOTS", 0)
    );
  }
}

// ---------------------------------------------------------------------------------------------
// 12. S4 extents, texts, precedence & left associativity
// ---------------------------------------------------------------------------------------------

#[test]
fn s4_extents_texts_and_precedence() {
  let src = "\
    const A: u32 = const { (1 + 2) * 3 }\n\
    const B: u32 = const { 1 + 2 * 3 }\n\
    const C: i32 = const { 10 - 3 - 2 }\n\
    const D: i32 = const { 24 / 6 / 2 }\n\
    const E: u32 = const { 16 >> 2 >> 1 }\n\
    const F: u32 = const { 1 | 2 ^ 3 & 4 << 1 + 2 * 3 }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(src);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let file = schema_file(&r);

  // `(1 + 2) * 3`
  let a = const_value(m, "A");
  assert_eq!(read_int_u128(m, a), 9);
  assert_eq!(
    m.value(a).location(),
    at(file, src, "const { (1 + 2) * 3 }", 0)
  );
  let ValueKind::Int(a_iv) = m.value(a).kind() else {
    panic!("A not int");
  };
  assert_eq!(a_iv.text(), "const { (1 + 2) * 3 }");
  let Some(Expr::Binary(mul)) = m.value(a).expr() else {
    panic!("A not Binary");
  };
  assert_eq!(mul.op(), BinaryOp::Mul);
  let left = m.value(mul.left());
  assert_eq!(left.location(), at(file, src, "(1 + 2)", 0));
  let ValueKind::Int(l_iv) = left.kind() else {
    panic!("left not int");
  };
  assert_eq!(l_iv.text(), "(1 + 2)");
  assert_eq!(l_iv.to_u128(), Some(3));
  assert_eq!(m.value(mul.right()).location(), at(file, src, "3", 1));

  // `1 + 2 * 3`
  let b = const_value(m, "B");
  assert_eq!(read_int_u128(m, b), 7);
  assert_eq!(
    m.value(b).location(),
    at(file, src, "const { 1 + 2 * 3 }", 0)
  );
  let Some(Expr::Binary(add)) = m.value(b).expr() else {
    panic!("B not Binary");
  };
  assert_eq!(add.op(), BinaryOp::Add);
  let right = m.value(add.right());
  assert_eq!(right.location(), at(file, src, "2 * 3", 0));
  let ValueKind::Int(r_iv) = right.kind() else {
    panic!("right not int");
  };
  assert_eq!(r_iv.text(), "2 * 3");
  assert_eq!(r_iv.to_u128(), Some(6));

  // Left associativity & full 7-level Rust precedence.
  assert_eq!(read_int_i128(m, const_value(m, "C")), 5);
  assert_eq!(read_int_i128(m, const_value(m, "D")), 2);
  assert_eq!(read_int_u128(m, const_value(m, "E")), 2);
  // 1 | (2 ^ (3 & (4 << (1 + (2 * 3))))) = 1 | (2 ^ (3 & (4 << 7))) = 1 | (2 ^ 0) = 3.
  assert_eq!(read_int_u128(m, const_value(m, "F")), 3);
}

// ---------------------------------------------------------------------------------------------
// 13. Cost tests: limb charges, budgets, memory bound, constant IntRow reuse (M4, R2)
// ---------------------------------------------------------------------------------------------

#[test]
fn cost_budgets_limb_charges_and_memory_bounds() {
  // `2 * 3` costs exactly 3 steps at u8 and at u65536 alike.
  for ty in ["u8", "u65536"] {
    let src = format!("const X: {ty} = const {{ 2 * 3 }}\ntype Query {{ ok: Int }}\n");
    let ok = analyze_wide(
      &src,
      &Limits::new().with_max_expression_steps(3),
      &Options::new(),
    );
    assert!(clean(&ok), "{ty} at 3 steps: {:#?}", ok.diagnostics());
    let fail = analyze_wide(
      &src,
      &Limits::new().with_max_expression_steps(2),
      &Options::new(),
    );
    assert_eq!(codes(&fail), [LIMIT], "{ty} at 2 steps");
  }

  // `!0` at u65536 costs exactly 1,025 steps (1 + 0 + 1024).
  let not0 = "const X: u65536 = const { !0 }\ntype Query { ok: Int }\n";
  let ok = analyze_wide(
    not0,
    &Limits::new().with_max_expression_steps(1025),
    &Options::new(),
  );
  assert!(clean(&ok), "{:#?}", ok.diagnostics());
  let fail = analyze_wide(
    not0,
    &Limits::new().with_max_expression_steps(1024),
    &Options::new(),
  );
  assert_eq!(codes(&fail), [LIMIT]);

  // `1 << 65535` at u65536 costs exactly 1,027 steps (1 + 1 + 1 + 1024).
  let shl = "const X: u65536 = const { 1 << 65535 }\ntype Query { ok: Int }\n";
  let ok = analyze_wide(
    shl,
    &Limits::new().with_max_expression_steps(1027),
    &Options::new(),
  );
  assert!(clean(&ok), "{:#?}", ok.diagnostics());
  let fail = analyze_wide(
    shl,
    &Limits::new().with_max_expression_steps(1026),
    &Options::new(),
  );
  assert_eq!(codes(&fail), [LIMIT]);

  // At `max_expression_steps = 0`, no operator evaluates, while a block without an operator does.
  let no_op = "const X: u8 = const { 42 }\ntype Query { ok: Int }\n";
  assert!(clean(&analyze_opts(
    no_op,
    &Limits::new().with_max_expression_steps(0),
    &Options::new()
  )));
  let with_op = "const X: u8 = const { 1 + 1 }\ntype Query { ok: Int }\n";
  assert_eq!(
    codes(&analyze_opts(
      with_op,
      &Limits::new().with_max_expression_steps(0),
      &Options::new()
    )),
    [LIMIT]
  );

  // 512-limb product: 1 + 512 * 512 + 1024 = 263,169 steps.
  let hex_512 = format!("0x{}", "F".repeat(8192));
  let one_prod = format!(
    "const H: u65536 = {hex_512}\n\
     const P1: u65536 = const {{ H * H }}\n\
     type Query {{ ok: Int }}\n"
  );
  let ok = analyze_wide(
    &one_prod,
    &Limits::new().with_max_expression_steps(263_169),
    &Options::new(),
  );
  assert!(clean(&ok), "{:#?}", ok.diagnostics());
  let fail = analyze_wide(
    &one_prod,
    &Limits::new().with_max_expression_steps(263_168),
    &Options::new(),
  );
  assert_eq!(codes(&fail), [LIMIT]);

  // 3 products of 512 limbs succeed under default 2^20; 4th is refused.
  let three_prods = format!(
    "const H: u65536 = {hex_512}\n\
     const P1: u65536 = const {{ H * H }}\n\
     const P2: u65536 = const {{ H * H }}\n\
     const P3: u65536 = const {{ H * H }}\n\
     type Query {{ ok: Int }}\n"
  );
  let ok3 = analyze_wide(&three_prods, &Limits::new(), &Options::new());
  assert!(clean(&ok3), "{:#?}", ok3.diagnostics());

  let four_prods = format!(
    "{three_prods}\
     const P4: u65536 = const {{ H * H }}\n"
  );
  let fail4 = analyze_wide(&four_prods, &Limits::new(), &Options::new());
  assert_eq!(codes(&fail4), [LIMIT]);

  // Full u65536 product (1024 limbs * 1024 limbs = 1 + 1,048,576 + 2,048 > 2^20) refused under default.
  let hex_1024 = format!("0x{}", "F".repeat(16384));
  let full_prod = format!(
    "const F: u65536 = {hex_1024}\n\
     const BIG: u65536 = const {{ F * F }}\n\
     type Query {{ ok: Int }}\n"
  );
  let fail_full = analyze_wide(&full_prod, &Limits::new(), &Options::new());
  assert_eq!(codes(&fail_full), [LIMIT]);

  // Growing product chain under FinalValue stopped by budget (not memory).
  let mut chain = String::from("const A: u64 = 0xFFFF_FFFF_FFFF_FFFF\n");
  chain.push_str("const G: u64 = const { (((((((((((A * A) * (A * A)) * ((A * A) * (A * A))) * (((A * A) * (A * A)) * ((A * A) * (A * A)))) * ((((A * A) * (A * A)) * ((A * A) * (A * A))) * (((A * A) * (A * A)) * ((A * A) * (A * A))))) / 1) / 1) / 1) / 1) / 1) / 1) & 1 }\ntype Query { ok: Int }\n");
  let grow = analyze_opts(
    &chain,
    &Limits::new().with_max_expression_steps(200),
    &Options::new(),
  );
  assert!(codes(&grow).contains(&LIMIT), "{:#?}", grow.diagnostics());

  // Magnitude memory bound: computed magnitudes <= 8 bytes per charged step.
  let budget = 2000u32;
  let mem_src = "const A: u65536 = const { !0 }\ntype Query { ok: Int }\n";
  let r = analyze_wide(
    mem_src,
    &Limits::new().with_max_expression_steps(budget),
    &Options::new(),
  );
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let ValueKind::Int(iv) = m.value(const_value(m, "A")).kind() else {
    panic!("A not int");
  };
  assert!(
    iv.magnitude().len() <= 8 * (budget as usize),
    "magnitude {} bytes exceeded 8 * {budget}",
    iv.magnitude().len()
  );

  // Constant copy reuses IntRow until `max_values` stops copies cleanly.
  let mut uses = format!("const BIG: u65536 = {hex_512}\ninput I {{\n");
  for i in 0..20 {
    let _ = writeln!(uses, "  f{i}: u65536 = BIG");
  }
  uses.push_str("}\ntype Query { ok: Int }\n");
  let r_ok = analyze_wide(&uses, &Limits::new(), &Options::new());
  assert!(clean(&r_ok), "{:#?}", r_ok.diagnostics());
  let r_lim = analyze_wide(&uses, &Limits::new().with_max_values(10), &Options::new());
  assert!(codes(&r_lim).contains(&LIMIT));
}

// ---------------------------------------------------------------------------------------------
// 14. 2S4: zero recursion — chain of 2^17 operators on a 2 MiB thread under all 3 modes
// ---------------------------------------------------------------------------------------------

#[test]
fn zero_recursion_2_pow_17_chain_on_2mib_thread() {
  const OPS: usize = 1 << 17;
  let mut src = String::with_capacity(OPS * 4 + 128);
  src.push_str("const BIG: u64 = const { 1");
  for _ in 0..OPS {
    src.push_str("+1");
  }
  src.push_str(" }\nconst USE1: u64 = BIG\nconst USE2: u64 = BIG\ntype Query { ok: Int }\n");

  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let text = src.clone();
    let handle = std::thread::Builder::new()
      .name(format!("z3-2s4-{mode:?}"))
      .stack_size(2 * 1024 * 1024)
      .spawn(move || {
        // Default max_values (2^20) holds 2^18+3 rows, and default max_expression_steps (2^20)
        // holds 2^17 * 4 = 2^19 steps (half the default).
        let opts = Options::new().with_integer_arithmetic(mode);
        let analysis = analyze_opts(&text, &Limits::new(), &opts);
        assert!(clean(&analysis), "{mode:?}: {:#?}", analysis.diagnostics());
        let model = analysis.model();
        let want = (OPS + 1) as u128;
        assert_eq!(read_int_u128(model, const_value(model, "BIG")), want);
        assert_eq!(read_int_u128(model, const_value(model, "USE1")), want);
        assert_eq!(read_int_u128(model, const_value(model, "USE2")), want);

        // Walk the full chain with a Visitor on the same 2 MiB thread.
        struct CountValues(usize);
        impl Visitor for CountValues {
          fn value(&mut self, _cx: &mut Cx<'_>, _value: ValueId) {
            self.0 += 1;
          }
        }
        let mut counter = CountValues(0);
        let diags = visit(&analysis, Packages::Root, &mut counter);
        assert!(diags.is_empty());
        assert_eq!(counter.0, 2 * OPS + 1 + 2);
      })
      .expect("spawn 2 MiB thread");
    handle
      .join()
      .expect("2 MiB thread panicked or overflowed stack");
  }
}

// ---------------------------------------------------------------------------------------------
// 15. Generic instantiations (written + D11 derived) & DC24
// ---------------------------------------------------------------------------------------------

#[test]
fn generic_instantiations_written_derived_and_dc24() {
  let ok = "\
    input Box<T = u8> { x: T = const { 1 + 2 } }\n\
    type Query { f(b: Box<u8>): Int }\n";
  let r = analyze_text(ok);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let def_val = m.value(default_of(m, "Box", "x"));
  assert!(
    def_val.expr().is_none(),
    "DC24: uninstantiated block has expr() == None"
  );
  let ValueKind::Literal(lit) = def_val.kind() else {
    panic!("DC24: expected Literal(Block)");
  };
  assert_eq!(lit.kind(), LiteralKind::Block);
  assert_eq!(lit.text(), "const { 1 + 2 }");

  // Written instantiations that fail (generic instantiation reports the site's code at the
  // written occurrence, labelled at the value inside the generic definition).
  assert_eq!(
    codes(&analyze_text(
      "input Box<T = u8> { x: T = const { 1 + 2 } }\ntype Query { f(b: Box<string>): Int }\n"
    )),
    [DEFAULT]
  );
  assert_eq!(
    codes(&analyze_text(
      "scalar Json\ninput Box<T = u8> { x: T = const { 1 + 2 } }\ntype Query { f(b: Box<Json>): Int }\n"
    )),
    [DEFAULT]
  );
  assert_eq!(
    codes(&analyze_text(
      "input Over<T = u16> { x: T = const { 200 + 200 } }\ntype Query { f(b: Over<u8>): Int }\n"
    )),
    [DEFAULT]
  );
  assert!(clean(&analyze_text(
    "input Over<T = u16> { x: T = const { 200 + 200 } }\ntype Query { f(b: Over<u16>): Int }\n"
  )));

  // D11 derived instantiation reports at written occurrence `Wrap<string>`.
  let derived = "\
    input Box<T = u8> { x: T = const { 1 + 2 } }\n\
    input Wrap<T> { b: Box<T> }\n\
    type Query { f(w: Wrap<string>): Int }\n";
  let r = analyze_text(derived);
  assert_eq!(codes(&r), [DEFAULT]);
  assert_eq!(
    reported(&r)[0].primary(),
    at(schema_file(&r), derived, "Wrap<string>", 0)
  );

  // `max_expression_steps` exhaustion is `resource-limit` once, where the default is written:
  // `Box<u8>` reads it as `Box` itself does.
  let r = analyze_opts(
    ok,
    &Limits::new().with_max_expression_steps(0),
    &Options::new(),
  );
  assert_eq!(codes(&r), [LIMIT]);

  // Filling an omitted generic default copies the computed expression value cleanly.
  let fill = "\
    input Box<T = u8> { x: T = const { 1 + 2 } }\n\
    input Use { b: Box<u8> = {} }\n\
    type Query { ok: Int }\n";
  let r = analyze_text(fill);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  let m = r.model();
  let ValueKind::Object(fields) = m.value(default_of(m, "Use", "b")).kind() else {
    panic!("expected Object");
  };
  assert_eq!(fields.len(), 1);
  assert_eq!(read_int_u128(m, fields[0].value()), 3);
}

// ---------------------------------------------------------------------------------------------
// 16. Both layers agree & liveness / silence beside a phase error
// ---------------------------------------------------------------------------------------------

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree_on_expressions() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for src in [
    "const X: u8 = const { 200 + 100 - 100 }\ntype Query { ok: Int }\n",
    "const X: i8 = const { -128i8 }\ntype Query { ok: Int }\n",
    "const X: i32 = const { (1 << 31) - 1 }\ntype Query { ok: Int }\n",
    "const X: i32 = const { 1 / 0 }\ntype Query { ok: Int }\n",
    "const X: u8 = const { 1 << 8 }\ntype Query { ok: Int }\n",
    "const X: string = const { \"a\" + \"b\" }\ntype Query { ok: Int }\n",
    "const B: bytes = const { b\"\\x89PNG\" }\nconst I: id = const { i\"7\" }\ntype Query { ok: Int }\n",
    "scalar Json\ninput I { x: Json = const { 1 + 2 } }\ntype Query { ok: Int }\n",
  ] {
    let syn = analyze_text(src);
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", src)]);
    let (lossless, _) = analyze_with(
      &Lossless::new(),
      &root,
      &[],
      &Limits::new(),
      &Options::new(),
    );
    let syn_pairs: Vec<_> = reported(&syn)
      .into_iter()
      .map(|d| (d.code().as_str(), d.primary()))
      .collect();
    let los_pairs: Vec<_> = reported(&lossless)
      .into_iter()
      .map(|d| (d.code().as_str(), d.primary()))
      .collect();
    assert_eq!(los_pairs, syn_pairs, "{src}");
  }
}

#[test]
fn all_four_expression_codes_are_live_and_silent_beside_unresolved_type() {
  let live = [
    (
      ARITH_OVERFLOW,
      "const X: u8 = const { 200 + 200 }\ntype Query { ok: Int }\n",
    ),
    (
      DIV_ZERO,
      "const X: u8 = const { 1 / 0 }\ntype Query { ok: Int }\n",
    ),
    (
      SHIFT_RANGE,
      "const X: u8 = const { 1 << 8 }\ntype Query { ok: Int }\n",
    ),
    (
      INVALID_OP,
      "const X: string = const { \"a\" + \"b\" }\ntype Query { ok: Int }\n",
    ),
  ];
  for (want, src) in live {
    assert_eq!(codes(&analyze_text(src)), [want], "{src}");
  }

  // Beside an unresolved type (a phase error), coercion emits none of the expression codes.
  let beside = "const X: Missing = const { 1 / 0 }\ntype Query { ok: Int }\n";
  let found = codes(&analyze_text(beside));
  assert_eq!(found, ["smear::schema::undefined-type"]);
}

// ---------------------------------------------------------------------------------------------
// 17. Codex R1 regressions (ambiguity in nonmaterializing/generic blocks, generic bytes
//     storage, nested blocks in custom scalars, wide Rust shift planning)
// ---------------------------------------------------------------------------------------------

#[test]
fn ambiguous_glob_in_nonmaterializing_and_generic_blocks_reports() {
  // Two glob-imported modules supplying `K` must report `ambiguous-glob` even inside a bytes
  // list expression or a generic input default (never silently succeed).
  let src = "\
    mod a { const K: u8 = 1 }\n\
    mod b { const K: u8 = 2 }\n\
    use a::*\n\
    use b::*\n\
    const BAD_EXPR: bytes = [const { K + 1 }]\n\
    const BAD_DIRECT: bytes = [K]\n\
    input G<T = u8> { x: T = const { K + 1 } }\n\
    type Query { ok(g: G<u8>): Int }\n";
  let r = analyze_text(src);
  let found = codes(&r);
  assert!(
    found.iter().filter(|&&c| c == AMBIGUOUS_GLOB).count() >= 3,
    "expected ambiguous-glob for all three sites, got {found:?}"
  );
}

#[test]
fn generic_instantiation_judgment_does_not_bloat_model_magnitudes() {
  // Judging generic defaults carrying a 1 KiB `bytes` string, a `b"..."` prefixed byte string,
  // an expression-bearing `bytes` list, and a `String`-to-`bytes` constant copy across many
  // distinct wrapper instantiations must not append duplicate bytes to `model.magnitudes`.
  let payload = "a".repeat(1024);
  let mut src = format!(
    "const BIG_STR: String = \"{payload}\"\n\
     input Inner<A = bytes, B = bytes, C = bytes, D = bytes> {{\n\
       plain: A = \"{payload}\"\n\
       prefixed: B = const {{ b\"{payload}\" }}\n\
       expr_bytes: C = [const {{ 1 + 2 }}, const {{ 3 + 4 }}]\n\
       from_str: D = BIG_STR\n\
     }}\n\
     input Wrap<Tag, X> {{\n\
       tag: Tag\n\
       inner: Inner<X, X, X, X>\n\
     }}\n\
     type Query {{\n"
  );
  for i in 0..32 {
    let _ = writeln!(src, "  g{i}(v: Wrap<S{i}, bytes>): Int");
  }
  src.push_str("}\n");
  for i in 0..32 {
    let _ = writeln!(src, "scalar S{i}");
  }
  let r = analyze_text(&src);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(
    test_support::magnitudes_len(r.model()),
    0,
    "generic instantiation judgment must not retain byte payloads in model.magnitudes"
  );
}

#[test]
fn custom_scalar_refuses_nested_const_block_in_all_contexts() {
  for src in [
    "scalar Json\nconst META: Json = { n: const { 1 / 0 } }\ntype Query { ok: Int }\n",
    "scalar Json\nconst META: Json = [const { 1 + 1 }]\ntype Query { ok: Int }\n",
    "scalar Json\ninput I { j: Json = { n: const { 1 + 2 } } }\ntype Query { ok: Int }\n",
    "scalar Json\ninput G<T = Json> { j: T = { n: const { 1 + 2 } } }\ntype Query { ok(g: G<Json>): Int }\n",
  ] {
    let r = analyze_text(src);
    let found = codes(&r);
    assert!(
      found.contains(&INVALID_OP) || found.contains(&DEFAULT),
      "nested const block in custom scalar must be refused: {src} -> {found:?}"
    );
    assert!(
      !clean(&r),
      "nested const block in custom scalar must not pass cleanly: {src}"
    );
  }
}

#[test]
fn wide_rust_shift_chain_scales_with_actual_limbs() {
  // 256 chained `1 << 0` operations at `u65536` under `IntegerArithmetic::Rust` have 1-limb
  // operands and 1-limb results, so 256 * 3 = 768 steps must suffice and run fast.
  let mut expr = String::from("1");
  for _ in 0..256 {
    expr.push_str(" << 0");
  }
  let src = format!("const X: u65536 = const {{ {expr} }}\ntype Query {{ ok: Int }}\n");
  let opts = Options::new().with_integer_arithmetic(IntegerArithmetic::Rust);
  let r = analyze_wide(&src, &Limits::new().with_max_expression_steps(768), &opts);
  assert!(clean(&r), "{:#?}", r.diagnostics());
  assert_eq!(read_int_u128(r.model(), const_value(r.model(), "X")), 1);

  let capped = analyze_wide(&src, &Limits::new().with_max_expression_steps(767), &opts);
  assert_eq!(codes(&capped), [LIMIT]);
}

// ---------------------------------------------------------------------------------------------
// What an instantiation judges is read once for each type, and paid for by each reading
// ---------------------------------------------------------------------------------------------

/// Holds the work an analysis of `make(n)` takes to a multiple of `n`: twice the program is no
/// more than about twice the work.
fn linear(make: impl Fn(usize) -> String) {
  let n = 256;
  let small = test_support::work(&analyze_free(&make(n)));
  let large = test_support::work(&analyze_free(&make(2 * n)));
  assert!(small > 0, "nothing was counted");
  assert!(
    large * 10 <= small * 22,
    "{small} turns at {n}, and {large} at twice that"
  );
}

/// `definitions`, then a query field for each of `n` scalars, whose argument is of the type
/// `argument` gives the scalar's name.
fn over_scalars(definitions: &str, n: usize, argument: impl Fn(&str) -> String) -> String {
  let mut text = String::from(definitions);
  for i in 0..n {
    let _ = writeln!(text, "scalar S{i}");
  }
  text.push_str("type Query {\n");
  for i in 0..n {
    let _ = writeln!(text, "  f{i}(a: {}): Int", argument(&format!("S{i}")));
  }
  text.push_str("}\n");
  text
}

/// `n` instantiations of a default that holds an expression of `operators` operators which fails
/// at its first operand.
fn failing(n: usize, operators: usize) -> String {
  let definitions = format!(
    "input Inner<T> {{ n: i32  t: T }}\n\
     input Outer<T = S0> {{ inner: Inner<T> = {{ n: const {{ false{} }} }} }}\n",
    " + 1".repeat(operators)
  );
  over_scalars(&definitions, n, |scalar: &str| format!("Outer<{scalar}>"))
}

#[test]
fn a_failing_expression_is_read_once_for_a_type() {
  let found = analyze_text(&failing(256, 256));
  assert_eq!(codes(&found), [DEFAULT; 256]);
  linear(|n: usize| failing(n, n));
}

#[test]
fn a_judged_bytes_list_is_read_once() {
  // The list stands under a type each instantiation makes its own, so each is a reading that meets
  // the one list again.
  let make = |n: usize| {
    let definitions = format!(
      "input Inner<A, B> {{ a: A  b: B }}\n\
       input Outer<A = S0, B = bytes> {{ p: Inner<A, B> = {{ b: [const {{ 1 + 2 }}{}] }} }}\n",
      " 0".repeat(n)
    );
    over_scalars(&definitions, n, |scalar: &str| {
      format!("Outer<{scalar}, bytes>")
    })
  };
  let found = analyze_text(&make(256));
  assert!(clean(&found), "{:#?}", found.diagnostics());
  linear(make);
}

#[test]
fn each_reading_pays_an_expressions_steps_again() {
  // `Inner<S0, u8>` to `Inner<S9, u8>` are ten types, and the default is read at each, and once
  // more by its own definition, at `Inner<i32, u8>`. `1 + 2` costs four steps: one, a limb of each
  // operand, and a limb of the result.
  let text = over_scalars(
    "input Inner<A, B> { s: A  n: B }\n\
     input Outer<A = i32, B = u8> { p: Inner<A, B> = { n: const { 1 + 2 } } }\n",
    10,
    |scalar: &str| format!("Outer<{scalar}, u8>"),
  );
  let paid = analyze_opts(
    &text,
    &Limits::new().with_max_expression_steps(44),
    &Options::new(),
  );
  assert!(clean(&paid), "{:#?}", paid.diagnostics());
  assert_eq!(test_support::spent(&paid).expression_steps, 44);

  let short = analyze_opts(
    &text,
    &Limits::new().with_max_expression_steps(43),
    &Options::new(),
  );
  assert_eq!(codes(&short), [LIMIT]);
  assert_eq!(
    reported(&short)[0].primary(),
    at(schema_file(&short), &text, "Outer<S9, u8>", 0)
  );
}

#[test]
fn instantiations_that_read_a_default_alike_pay_once() {
  // Ten instantiations that give the default one type, `u8`, are one reading, and `Box`'s own
  // definition reads it so too: it alone says that no step was left.
  let text = over_scalars(
    "input Box<A, B = u8> { a: A  x: B = const { 1 + 2 } }\n",
    10,
    |scalar: &str| format!("Box<{scalar}, u8>"),
  );
  let paid = analyze_opts(
    &text,
    &Limits::new().with_max_expression_steps(4),
    &Options::new(),
  );
  assert!(clean(&paid), "{:#?}", paid.diagnostics());

  let short = analyze_opts(
    &text,
    &Limits::new().with_max_expression_steps(3),
    &Options::new(),
  );
  assert_eq!(codes(&short), [LIMIT]);
  assert_eq!(
    reported(&short)[0].primary(),
    at(schema_file(&short), &text, "const { 1 + 2 }", 0)
  );
}

#[test]
fn a_long_expression_is_paid_by_the_node_in_a_check() {
  // A value against a type that names a type parameter is kept as written, so the walk never reads
  // the expression, and `Outer`'s own check, under its default type `S0`, is its first reader.
  let text = failing(1, 500);
  let short = analyze_opts(
    &text,
    &Limits::new().with_max_value_steps(100),
    &Options::new(),
  );
  assert_eq!(codes(&short), [LIMIT]);
}

#[test]
#[cfg_attr(miri, ignore = "analyzes a long program many times")]
fn a_long_program_is_whole_or_says_a_limit() {
  let text = format!(
    "const X: i32 = const {{ 0{} }}\ntype Query {{ ok: Int }}\n",
    " + 1 - 1".repeat(1 << 16)
  );
  let free = analyze_free(&text);
  whole_or_limited(&text, &free, 1);
}

// ---------------------------------------------------------------------------------------------
// A cycle through what the evaluator reads in one go
// ---------------------------------------------------------------------------------------------

#[test]
fn a_cycle_through_an_operand() {
  let own = "const K: Int = const { K + 1 }\ntype Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(own)), [CONST_CYCLE]);

  let two = "const A: Int = const { B + 1 }\n\
             const B: Int = const { A + 1 }\n\
             type Query { ok: Int }\n";
  let found = analyze_text(two);
  assert_eq!(codes(&found), [CONST_CYCLE]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), two, "A", 0)
  );
}

#[test]
fn a_cycle_through_a_bytes_list() {
  let text = "const A: bytes = [B]\nconst B: u8 = A\ntype Query { ok: Int }\n";
  let found = analyze_text(text);
  assert_eq!(codes(&found), [CONST_CYCLE]);
  assert_eq!(
    reported(&found)[0].primary(),
    at(schema_file(&found), text, "A", 0)
  );
}

#[test]
fn a_cycle_the_evaluator_never_reaches() {
  let text = "const K: Int = X\nconst X: Int = const { 1 / 0 + K }\ntype Query { ok: Int }\n";
  let found = analyze_text(text);
  let place = at(schema_file(&found), text, "K", 0);
  assert!(
    places(&found).contains(&(CONST_CYCLE, place)),
    "{:#?}",
    found.diagnostics()
  );
}

#[test]
fn a_name_under_an_operator_nothing_evaluates_is_no_need() {
  assert_eq!(
    codes(&analyze_text(
      "const S: string = const { S + 1 }\ntype Query { ok: Int }\n"
    )),
    [INVALID_OP]
  );
}
