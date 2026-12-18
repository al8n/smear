//! Draft §6.1 variable coercion and draft §3.5–§3.11 / §6.4.1 literal coercion.
//!
//! `graphql-proto` owns the coercion control flow and raises the errors the specification defines;
//! the driver owns its value representation through [`Build`]. Request values enter through
//! [`Input`] (implemented for [`crate::json::Value`] here, and by the server machine for
//! multipart-mapped inputs); GraphQL AST literals and schema defaults enter through one shared
//! [`Literal`] trait so literal coercion is written once.

mod json;
mod literal;

#[cfg(all(test, feature = "std"))]
mod tests;

use core::fmt;

use std::{
  borrow::Cow,
  boxed::Box,
  collections::BTreeMap,
  format,
  string::{String, ToString as _},
  vec,
  vec::Vec,
};

use derive_more::IsVariant;
use smear_compiler::schema::{MAX_WRAPPERS, PackedType, Schema, Sym, TypeId, TypeKind};
use smear_lexer::{DecimalFloat, NORMALIZED_FLOAT_LEN, Sign, normalize_decimal_float};
use smear_parser::graphql::ast::{Name, OperationDefinition, Type};
use tokora::SimpleSpan;

use crate::{Limits, RequestError, RequestErrorResult};

/// The kind of a request [`Input`] value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum InputKind {
  /// JSON `null`.
  Null,
  /// JSON `true` or `false`.
  Bool,
  /// JSON number, kept as its lexical spelling.
  Number,
  /// JSON string, decoded.
  String,
  /// JSON array.
  List,
  /// JSON object.
  Object,
  /// An application-level placeholder (for example, an upload index in a multipart request).
  Opaque(u32),
}

/// A request value: JSON from the reader, or a view with uploads mapped in.
///
/// Children are returned by value as `Self`. This trait is intentionally open so transport crates
/// can implement it for their own views.
pub trait Input: Sized {
  /// Returns which kind of value this node holds.
  fn kind(&self) -> InputKind;
  /// Returns the boolean value when [`kind`](Self::kind) is [`InputKind::Bool`].
  fn as_bool(&self) -> Option<bool>;
  /// Returns the number's lexical spelling when [`kind`](Self::kind) is [`InputKind::Number`].
  fn as_number(&self) -> Option<&str>;
  /// Returns the decoded string when [`kind`](Self::kind) is [`InputKind::String`].
  fn as_str(&self) -> Option<&str>;
  /// Iterates the elements of a list when [`kind`](Self::kind) is [`InputKind::List`].
  fn elements(&self) -> Option<impl Iterator<Item = Self> + '_>;
  /// Iterates the `(name, value)` members of an object when [`kind`](Self::kind) is
  /// [`InputKind::Object`].
  fn members(&self) -> Option<impl Iterator<Item = (&str, Self)> + '_>;
}

/// A refusal returned by [`Build::custom_scalar`] or [`Build::custom_scalar_literal`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal {
  message: Box<str>,
}

impl Refusal {
  /// Creates a custom-scalar refusal carrying `message`.
  #[inline]
  pub fn new(message: impl Into<Box<str>>) -> Self {
    Self {
      message: message.into(),
    }
  }

  /// Returns the refusal message.
  #[inline]
  pub fn message(&self) -> &str {
    &self.message
  }
}

impl fmt::Display for Refusal {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.message)
  }
}

impl core::error::Error for Refusal {}

/// The driver's value builder for coerced variables and literals.
///
/// Built-in scalars never see [`InputKind::Opaque`]. An [`InputKind::Opaque`] that is a custom
/// scalar's whole value is passed to [`custom_scalar`](Self::custom_scalar), which accepts or
/// refuses it by the scalar's name. Any [`InputKind::Opaque`] nested inside a list or object
/// handed to a custom scalar is refused before [`custom_scalar`](Self::custom_scalar) is called.
pub trait Build {
  /// The driver's owned value representation.
  type Value;

  /// Builds a GraphQL `null` value.
  fn null(&mut self) -> Self::Value;
  /// Builds a GraphQL `Int` value.
  fn int(&mut self, v: i32) -> Self::Value;
  /// Builds a GraphQL `Float` value (guaranteed finite).
  fn float(&mut self, v: f64) -> Self::Value;
  /// Builds a GraphQL `String` (or coerced `ID`) value.
  fn string(&mut self, v: &str) -> Self::Value;
  /// Builds a GraphQL `Boolean` value.
  fn boolean(&mut self, v: bool) -> Self::Value;
  /// Builds a GraphQL enum value, verified against the schema.
  fn enum_value(&mut self, name: &str) -> Self::Value;
  /// Builds a GraphQL list value.
  fn list(&mut self, items: Vec<Self::Value>) -> Self::Value;
  /// Builds a GraphQL input object value; field names are schema-defined names.
  fn object(&mut self, fields: Vec<(&str, Self::Value)>) -> Self::Value;
  /// Coerces a custom scalar from a request [`Input`].
  fn custom_scalar(&mut self, name: &str, input: &impl Input) -> Result<Self::Value, Refusal>;
  /// Coerces a custom scalar from a GraphQL [`Literal`].
  ///
  /// A compound literal (list or object) passed here may contain [`LiteralKind::Variable`] nodes
  /// below its root; top-level variables are resolved by [`coerce_literal`] before calling this
  /// method. The builder resolves any nested variable references from the request's [`Coerced`]
  /// map or returns a [`Refusal`]. [`coerce_literal`] charges each referenced variable's work,
  /// byte, and depth budget as one copy before invoking this method.
  fn custom_scalar_literal(
    &mut self,
    name: &str,
    literal: &impl Literal,
  ) -> Result<Self::Value, Refusal>;
}

/// The kind of a GraphQL [`Literal`] value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum LiteralKind {
  /// The `null` literal.
  Null,
  /// An integer literal.
  Int,
  /// A floating-point literal.
  Float,
  /// A string literal (inline or block).
  String,
  /// `true` or `false`.
  Boolean,
  /// An enum value literal.
  Enum,
  /// A list literal.
  List,
  /// An input object literal.
  Object,
  /// A variable reference (`$name`).
  Variable,
}

/// A GraphQL literal: either an executable/constant AST node or a schema default's
/// [`DefaultNode`](smear_compiler::schema::DefaultNode).
///
/// One trait covers both so draft §6.4.1 and §3.10 coercion share a single implementation.
pub trait Literal: Sized {
  /// Child view yielded by [`elements`](Self::elements) and [`fields`](Self::fields).
  type Child<'a>: Literal
  where
    Self: 'a;

  /// Returns which kind of literal this node holds.
  fn kind(&self) -> LiteralKind;
  /// Returns the boolean value when [`kind`](Self::kind) is [`LiteralKind::Boolean`].
  fn as_bool(&self) -> Option<bool>;
  /// Returns the integer's spelling when [`kind`](Self::kind) is [`LiteralKind::Int`].
  fn as_int(&self) -> Option<&str>;
  /// Returns the float's spelling when [`kind`](Self::kind) is [`LiteralKind::Float`].
  fn as_float(&self) -> Option<&str>;
  /// Returns the decoded (cooked) string value when [`kind`](Self::kind) is
  /// [`LiteralKind::String`].
  fn as_str(&self) -> Option<Cow<'_, str>>;
  /// Returns the decoded byte length of the string value when [`kind`](Self::kind) is
  /// [`LiteralKind::String`], without allocating a cooked buffer when possible.
  ///
  /// The default implementation delegates to [`as_str`](Self::as_str); AST literal
  /// implementations measure the spelling directly so oversized escaped or block strings are
  /// refused by the coercion byte budget before any cooked buffer is reserved.
  fn str_len(&self) -> Option<usize> {
    self.as_str().map(|s| s.len())
  }
  /// Returns the raw (uncooked) source byte length of a leaf literal when known in `O(1)` without
  /// scanning or decoding, or `None` when the implementation has no separate raw spelling.
  ///
  /// AST literal implementations return `Some(spelling.len())` so coercion meters raw source
  /// bytes against its byte budget before validating UTF-8, measuring cooked lengths, or decoding
  /// strings (including blank or heavily escaped block strings).
  #[inline]
  fn raw_source_len(&self) -> Option<usize> {
    None
  }
  /// Returns the enum value's name when [`kind`](Self::kind) is [`LiteralKind::Enum`].
  fn as_enum(&self) -> Option<&str>;
  /// Returns the variable's name (without `$`) when [`kind`](Self::kind) is
  /// [`LiteralKind::Variable`].
  fn as_variable(&self) -> Option<&str>;
  /// Iterates the elements of a list literal when [`kind`](Self::kind) is [`LiteralKind::List`].
  fn elements(&self) -> Option<impl Iterator<Item = Self::Child<'_>> + '_>;
  /// Iterates the `(name, value)` fields of an input object literal when [`kind`](Self::kind) is
  /// [`LiteralKind::Object`].
  fn fields(&self) -> Option<impl Iterator<Item = (&str, Self::Child<'_>)> + '_>;
  /// Iterates the `(raw_name_bytes, value)` fields of an input object literal without validating
  /// UTF-8 ahead of the caller's byte budget.
  ///
  /// The default implementation delegates to [`fields`](Self::fields) via [`str::as_bytes`]; AST
  /// literal implementations override this to yield raw source bytes so coercion charges key
  /// bytes before UTF-8 validation and rejects malformed names.
  fn fields_raw(&self) -> Option<impl Iterator<Item = (&[u8], Self::Child<'_>)> + '_> {
    self
      .fields()
      .map(|iter| iter.map(|(name, child)| (name.as_bytes(), child)))
  }
}

/// One coerced variable entry inside [`Coerced`].
#[derive(Clone)]
struct CoercedEntry<V> {
  value: V,
  /// Declared schema type the variable was coerced against, checked before cloning on substitution.
  ty: PackedType,
  /// Set for non-null variables whose declared type is `Int` or `Int!`, read by `cost::measure`.
  int: Option<i32>,
  /// Whether this variable's coerced value is `null`.
  is_null: bool,
  /// Coercion work units spent building this value, charged again if `coerce_literal` clones it.
  work_units: usize,
  /// Payload bytes spent building this value, charged again if `coerce_literal` clones it.
  byte_units: usize,
  /// Maximum nesting depth reached while building this value (including implicit list wrapping and
  /// schema defaults), composed with the substitution site's depth before cloning.
  max_depth: usize,
}

/// The variable values coerced for one operation by [`coerce_variable_values`].
///
/// Keys are stored in a deterministic `BTreeMap` without a hasher. Beside each driver value, every
/// `Int`-typed non-null variable keeps its integer so `cost::measure` reads the coerced value
/// directly without asking the driver.
#[derive(Clone)]
pub struct Coerced<V> {
  entries: BTreeMap<Box<str>, CoercedEntry<V>>,
}

impl<V> Default for Coerced<V> {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl<V> Coerced<V> {
  /// Creates an empty variable map.
  #[inline]
  pub const fn new() -> Self {
    Self {
      entries: BTreeMap::new(),
    }
  }

  /// Returns the coerced value for `name`, or `None` when the variable was omitted and had no
  /// default.
  #[inline]
  pub fn get(&self, name: &str) -> Option<&V> {
    self.entries.get(name).map(|entry| &entry.value)
  }

  /// Returns the integer value of `name` when the variable's declared type is `Int` or `Int!` and
  /// its coerced value is not `null`.
  #[inline]
  pub fn int(&self, name: &str) -> Option<i32> {
    self.entries.get(name).and_then(|entry| entry.int)
  }

  /// Resolves `name` in one lookup, distinguishing an absent entry (`None`), a present non-integer
  /// or `null` entry (`Some(None)`), and a present non-null `Int`/`Int!` entry (`Some(Some(n))`).
  #[inline]
  pub(crate) fn entry_int(&self, name: &str) -> Option<Option<i32>> {
    self.entries.get(name).map(|entry| entry.int)
  }

  /// Returns how many variables have entries in this map.
  #[inline]
  pub fn len(&self) -> usize {
    self.entries.len()
  }

  /// Returns whether this map holds no entries.
  #[inline]
  pub fn is_empty(&self) -> bool {
    self.entries.is_empty()
  }
}

impl<V> fmt::Debug for Coerced<V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let mut map = f.debug_map();
    for (name, entry) in &self.entries {
      match (entry.is_null, entry.int) {
        (true, _) => {
          map.entry(name, &"null");
        }
        (false, Some(n)) => {
          map.entry(name, &n);
        }
        (false, None) => {
          map.entry(name, &"<value>");
        }
      }
    }
    map.finish()
  }
}

/// One variable coercion failure, anchored at its variable definition's span.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VariableError {
  message: Box<str>,
  span: SimpleSpan,
}

impl VariableError {
  #[inline]
  fn new(message: impl AsRef<str>, span: SimpleSpan) -> Self {
    Self {
      message: truncate_to_bytes(message.as_ref(), MAX_ERROR_MESSAGE_BYTES).into(),
      span,
    }
  }

  /// Returns the error message.
  #[inline]
  pub fn message(&self) -> &str {
    &self.message
  }

  /// Returns the source span of the variable definition (or operation when the provided variables
  /// container itself is invalid).
  #[inline]
  pub const fn span(&self) -> SimpleSpan {
    self.span
  }
}

impl fmt::Display for VariableError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.message)
  }
}

impl core::error::Error for VariableError {}

/// Non-empty list of draft §6.1 variable coercion errors returned by [`coerce_variable_values`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VariableErrors {
  entries: Vec<VariableError>,
}

impl VariableErrors {
  /// Returns every variable coercion error in variable-definition order.
  #[inline]
  pub fn errors(&self) -> &[VariableError] {
    &self.entries
  }

  /// Returns the number of variable coercion errors (always at least one).
  #[inline]
  pub fn len(&self) -> usize {
    self.entries.len()
  }

  /// Returns `false`: a `VariableErrors` is non-empty by construction.
  #[inline]
  pub fn is_empty(&self) -> bool {
    self.entries.is_empty()
  }

  /// Converts these coercion errors into a draft §7.1.3 [`RequestErrorResult`] under `limits`,
  /// each entry located at its variable definition's span.
  ///
  /// Messages longer than [`Limits::max_request_error_message_bytes`] are truncated on a UTF-8
  /// character boundary, and entries past [`Limits::max_request_errors`] are dropped so the
  /// conversion is total under any [`Limits`].
  pub fn to_request_error_result<V>(&self, limits: &Limits) -> RequestErrorResult<V> {
    let max_bytes = limits.max_request_error_message_bytes().get() as usize;
    let mut iter = self.entries.iter();
    let (first_msg, first_span) = match iter.next() {
      Some(first) => (
        truncate_to_bytes(first.message(), max_bytes),
        Some(first.span()),
      ),
      None => (
        truncate_to_bytes("variable coercion failed", max_bytes),
        None,
      ),
    };
    let first_entry = match first_span {
      Some(span) => RequestError::new(limits, first_msg, &[span]),
      None => RequestError::new(limits, first_msg, &[]),
    }
    .expect("message and single location are clamped to limits");
    let mut result = RequestErrorResult::from_driver(limits, first_entry)
      .expect("entry built under the same limits fits");

    for error in iter {
      let msg = truncate_to_bytes(error.message(), max_bytes);
      let entry = RequestError::new(limits, msg, &[error.span()])
        .expect("message and single location are clamped to limits");
      if result.push(entry).is_err() {
        break;
      }
    }
    result
  }
}

impl<V> From<VariableErrors> for RequestErrorResult<V> {
  #[inline]
  fn from(errors: VariableErrors) -> Self {
    errors.to_request_error_result(&Limits::default())
  }
}

impl fmt::Display for VariableErrors {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    for (idx, entry) in self.entries.iter().enumerate() {
      if idx > 0 {
        f.write_str("; ")?;
      }
      f.write_str(entry.message())?;
    }
    Ok(())
  }
}

impl core::error::Error for VariableErrors {}

/// An error raised by [`coerce_literal`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LiteralError {
  message: Box<str>,
}

impl LiteralError {
  #[inline]
  fn new(message: impl AsRef<str>) -> Self {
    Self {
      message: truncate_to_bytes(message.as_ref(), MAX_ERROR_MESSAGE_BYTES).into(),
    }
  }

  /// Returns the error message.
  #[inline]
  pub fn message(&self) -> &str {
    &self.message
  }
}

impl fmt::Display for LiteralError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.message)
  }
}

impl core::error::Error for LiteralError {}

/// Maximum nesting depth across request values, AST literals, implicit list wrapping, and schema
/// default expansion (`128`, matching `serde_json`'s default recursion limit).
pub const MAX_COERCION_DEPTH: usize = 128;

/// Maximum total coercion work units (visited nodes, sparse input fields, expanded defaults, and
/// built or cloned values) across a single coercion call (`1_048_576`, `2^20`, derived from the
/// 1 MiB request body ceiling).
pub const MAX_COERCION_WORK: usize = 1_048_576;

/// Maximum total scalar and key payload bytes processed or cloned across a single coercion call
/// (`4 MiB`, four times the 1 MiB request body ceiling).
pub const MAX_COERCION_BYTES: usize = 4 * 1024 * 1024;

/// Maximum number of entries accumulated in [`VariableErrors`] before stopping, matching
/// [`Limits::default().max_request_errors()`](Limits::max_request_errors).
const MAX_VARIABLE_ERRORS: usize = 128;

/// Maximum byte length retained in one [`VariableError`] or [`LiteralError`] message, matching
/// [`Limits::default().max_request_error_message_bytes()`](Limits::max_request_error_message_bytes).
const MAX_ERROR_MESSAGE_BYTES: usize = 4096;

/// Maximum bytes of an untrusted name or spelling interpolated into a coercion error message.
const MAX_ERROR_SNIPPET_BYTES: usize = 128;

/// Maximum byte size of a single contiguous `Vec` allocation permitted during coercion.
const MAX_COERCION_ALLOC_BYTES: usize = isize::MAX as usize;

/// Point-in-time snapshot of remaining work and retained payload bytes, used to measure one
/// variable's clone cost.
#[derive(Clone, Copy)]
struct BudgetSnapshot {
  work_remaining: usize,
  retained_bytes: usize,
}

/// Shared work, byte, depth, and allocation-ceiling guard threaded through one coercion call.
struct CoercionBudget {
  work_remaining: usize,
  bytes_remaining: usize,
  retained_bytes: usize,
  max_depth: usize,
  max_alloc_bytes: usize,
  exhausted: bool,
}

impl CoercionBudget {
  #[inline]
  const fn new() -> Self {
    Self {
      work_remaining: MAX_COERCION_WORK,
      bytes_remaining: MAX_COERCION_BYTES,
      retained_bytes: 0,
      max_depth: 0,
      max_alloc_bytes: MAX_COERCION_ALLOC_BYTES,
      exhausted: false,
    }
  }

  #[cfg(all(test, feature = "std"))]
  #[inline]
  const fn with_alloc_limit(max_alloc_bytes: usize) -> Self {
    Self {
      max_alloc_bytes,
      ..Self::new()
    }
  }

  #[inline]
  fn begin_var(&mut self) -> BudgetSnapshot {
    self.max_depth = 0;
    BudgetSnapshot {
      work_remaining: self.work_remaining,
      retained_bytes: self.retained_bytes,
    }
  }

  #[inline]
  const fn finish_var(&self, before: BudgetSnapshot) -> (usize, usize, usize) {
    (
      before.work_remaining.saturating_sub(self.work_remaining),
      self.retained_bytes.saturating_sub(before.retained_bytes),
      self.max_depth,
    )
  }

  #[inline]
  const fn is_exhausted(&self) -> bool {
    self.exhausted
  }

  #[inline]
  fn charge_work(&mut self, units: usize) -> Result<(), &'static str> {
    match self.work_remaining.checked_sub(units) {
      Some(next) => {
        self.work_remaining = next;
        Ok(())
      }
      None => {
        self.work_remaining = 0;
        self.exhausted = true;
        Err("Input coercion exceeded maximum work budget.")
      }
    }
  }

  /// Charges transient source bytes scanned during coercion against the call's byte budget without
  /// adding them to [`Self::retained_bytes`] (used for variable clone accounting).
  #[inline]
  fn charge_source_bytes(&mut self, bytes: usize) -> Result<(), &'static str> {
    match self.bytes_remaining.checked_sub(bytes) {
      Some(next) => {
        self.bytes_remaining = next;
        Ok(())
      }
      None => {
        self.bytes_remaining = 0;
        self.exhausted = true;
        Err("Input coercion exceeded maximum byte budget.")
      }
    }
  }

  /// Charges retained payload bytes against both the call's byte budget and the retained clone
  /// counter.
  #[inline]
  fn charge_bytes(&mut self, bytes: usize) -> Result<(), &'static str> {
    self.charge_source_bytes(bytes)?;
    self.retained_bytes = self.retained_bytes.saturating_add(bytes);
    Ok(())
  }

  /// Records retained payload bytes whose cost was already deducted from `bytes_remaining` via
  /// [`Self::charge_source_bytes`].
  #[inline]
  fn record_retained_bytes(&mut self, bytes: usize) {
    self.retained_bytes = self.retained_bytes.saturating_add(bytes);
  }

  /// Deducts any excess `retained_len > raw_charged` from `bytes_remaining` and records
  /// `retained_len` (not `raw_charged`) into `retained_bytes` for clone accounting.
  #[inline]
  fn commit_retained_bytes(
    &mut self,
    raw_charged: usize,
    retained_len: usize,
  ) -> Result<(), &'static str> {
    self.charge_source_bytes(retained_len.saturating_sub(raw_charged))?;
    self.record_retained_bytes(retained_len);
    Ok(())
  }

  #[inline]
  fn descend(&mut self, depth: usize) -> Result<usize, &'static str> {
    if depth >= MAX_COERCION_DEPTH {
      self.exhausted = true;
      Err("Input coercion exceeded maximum nesting depth.")
    } else {
      let next = depth + 1;
      if next > self.max_depth {
        self.max_depth = next;
      }
      Ok(next)
    }
  }

  #[inline]
  fn check_combined_depth(
    &mut self,
    depth: usize,
    subtree_depth: usize,
  ) -> Result<(), &'static str> {
    let combined = depth.saturating_add(subtree_depth);
    if combined > MAX_COERCION_DEPTH {
      self.exhausted = true;
      Err("Input coercion exceeded maximum nesting depth.")
    } else {
      if combined > self.max_depth {
        self.max_depth = combined;
      }
      Ok(())
    }
  }

  /// Appends `value` to `vec` using bounded geometric growth capped at `self.max_alloc_bytes`
  /// (at most `isize::MAX` bytes) and `try_reserve_exact`, returning a coercion error and marking
  /// the budget exhausted rather than panicking on capacity overflow or allocator refusal.
  #[inline]
  fn try_push<T>(&mut self, vec: &mut Vec<T>, value: T) -> Result<(), &'static str> {
    if vec.len() == vec.capacity() {
      self.try_grow_vec(vec, false)?;
    }
    vec.push(value);
    Ok(())
  }

  /// Builds a single-element `Vec` using exact fallible reservation capped at
  /// `self.max_alloc_bytes`.
  #[inline]
  fn try_singleton<T>(&mut self, value: T) -> Result<Vec<T>, &'static str> {
    let mut vec = Vec::new();
    if core::mem::size_of::<T>() > 0 {
      self.try_grow_vec(&mut vec, true)?;
    }
    vec.push(value);
    Ok(vec)
  }

  #[cold]
  #[inline(never)]
  fn try_grow_vec<T>(&mut self, vec: &mut Vec<T>, exact_one: bool) -> Result<(), &'static str> {
    let elem_size = core::mem::size_of::<T>();
    if elem_size == 0 {
      if vec.len() == usize::MAX {
        self.exhausted = true;
        return Err("Input coercion exceeded allocation limit.");
      }
      return Ok(());
    }
    let max_bytes = self.max_alloc_bytes.min(MAX_COERCION_ALLOC_BYTES);
    let max_elems = max_bytes / elem_size;
    let len = vec.len();
    if len >= max_elems {
      self.exhausted = true;
      return Err("Input coercion exceeded allocation limit.");
    }
    // Match `RawVec::MIN_NON_ZERO_CAP` so wide values (> 1 KiB) start at capacity 1 rather than
    // multiplying singleton-list memory by 4x.
    let min_cap = if elem_size == 1 {
      8
    } else if elem_size <= 1024 {
      4
    } else {
      1
    };
    let target_cap = if exact_one {
      len + 1
    } else if len == 0 {
      min_cap.min(max_elems)
    } else {
      len.saturating_mul(2).min(max_elems)
    };
    let additional = target_cap - len;
    if vec.try_reserve_exact(additional).is_err() {
      self.exhausted = true;
      return Err("Input coercion exceeded allocation limit.");
    }
    Ok(())
  }
}

/// Builder plus shared coercion budget carried through one coercion call.
struct CoerceState<'b, B> {
  build: &'b mut B,
  budget: CoercionBudget,
}

impl<'b, B> CoerceState<'b, B> {
  #[inline]
  const fn with_budget(build: &'b mut B, budget: CoercionBudget) -> Self {
    Self { build, budget }
  }
}
