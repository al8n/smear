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

/// Draft §6.1 `CoerceVariableValues`: coerces `provided` against `operation`'s declared variable
/// definitions and `schema`, building driver values through `build`.
///
/// An [`InputKind::Null`] `provided` is treated as an empty variable map, matching GraphQL over
/// HTTP; any other non-object `provided` is refused.
///
/// # Errors
///
/// Returns [`VariableErrors`] with one entry per failing variable definition (anchored at that
/// variable definition's span), stopping after 128 entries or at the first exhausted coercion
/// budget. Returns a single entry at the operation's span if `provided` is neither an object nor
/// `null`, contains a duplicate top-level key, or exhausts a coercion budget while reading the
/// provided map.
///
/// A single coercion call enforces three fixed budgets:
///
/// - [`MAX_COERCION_DEPTH`] (`128`): maximum nesting depth across request values, default
///   literals, implicit list wrapping, and schema default expansion.
/// - [`MAX_COERCION_WORK`] (`1_048_576`): maximum total work units (visited nodes, sparse input
///   fields, expanded defaults, and built values).
/// - [`MAX_COERCION_BYTES`] (`4 MiB`): maximum total scalar and key payload bytes processed.
pub fn coerce_variable_values<S, B: Build>(
  schema: &Schema,
  operation: &OperationDefinition<S>,
  provided: &impl Input,
  build: &mut B,
) -> Result<Coerced<B::Value>, VariableErrors>
where
  S: AsRef<[u8]>,
{
  coerce_variable_values_with_budget(schema, operation, provided, build, CoercionBudget::new())
}

fn coerce_variable_values_with_budget<S, B: Build>(
  schema: &Schema,
  operation: &OperationDefinition<S>,
  provided: &impl Input,
  build: &mut B,
  budget: CoercionBudget,
) -> Result<Coerced<B::Value>, VariableErrors>
where
  S: AsRef<[u8]>,
{
  let mut state = CoerceState::with_budget(build, budget);

  let provided_map = match provided.kind() {
    InputKind::Null => BTreeMap::new(),
    InputKind::Object => {
      let Some(members) = provided.members() else {
        return Err(VariableErrors {
          entries: vec![VariableError::new(
            "Variables must be a JSON object or null.",
            *operation.span(),
          )],
        });
      };
      let mut map = BTreeMap::new();
      for (k, v) in members {
        if let Err(msg) = state
          .budget
          .charge_work(1)
          .and_then(|()| state.budget.charge_bytes(k.len()))
        {
          return Err(VariableErrors {
            entries: vec![VariableError::new(msg, *operation.span())],
          });
        }
        if map.insert(k, v).is_some() {
          return Err(VariableErrors {
            entries: vec![VariableError::new(
              format!(
                "Duplicate variable \"{}\" in provided variables.",
                Truncated(k)
              ),
              *operation.span(),
            )],
          });
        }
      }
      map
    }
    _ => {
      return Err(VariableErrors {
        entries: vec![VariableError::new(
          "Variables must be a JSON object or null.",
          *operation.span(),
        )],
      });
    }
  };

  let OperationDefinition::Named(named) = operation else {
    return Ok(Coerced::new());
  };
  let Some(var_defs) = named.variable_definitions() else {
    return Ok(Coerced::new());
  };

  let mut coerced = Coerced::new();
  let mut errors = Vec::new();

  for described in var_defs.variable_definitions() {
    let var_def = described.node();
    let span = *var_def.span();
    if let Err(msg) = state.budget.charge_work(1) {
      errors.push(VariableError::new(msg, span));
      break;
    }

    let raw_var_name = var_def.variable().name().source().as_ref();
    if let Err(msg) = state.budget.charge_source_bytes(raw_var_name.len()) {
      errors.push(VariableError::new(msg, span));
      break;
    }
    let Some(var_name) = crate::variable_key(raw_var_name) else {
      if push_var_error(&mut errors, "Variable has an invalid GraphQL name.", span) {
        break;
      }
      continue;
    };

    let ty = match pack_ast_type(schema, var_def.ty(), &mut state.budget) {
      Ok(Some(ty)) => ty,
      Ok(None) => {
        if push_var_error(
          &mut errors,
          format!(
            "Variable \"${}\" has an unknown or over-nested type.",
            Truncated(var_name)
          ),
          span,
        ) {
          break;
        }
        continue;
      }
      Err(msg) => {
        errors.push(VariableError::new(msg, span));
        break;
      }
    };
    if !schema.type_def(ty.base_id()).kind().is_input() {
      if push_var_error(
        &mut errors,
        format!(
          "Variable \"${}\" cannot be of non-input type \"{}\".",
          Truncated(var_name),
          DisplayType(schema, ty)
        ),
        span,
      ) {
        break;
      }
      continue;
    }

    let provided_value = provided_map.get(var_name);
    let has_value = provided_value.is_some();

    // Draft §6.1 step 3.f: absent variable with a default literal.
    if !has_value && let Some(default_val) = var_def.default_value() {
      let before = state.budget.begin_var();
      match coerce_literal_inner(schema, ty, default_val.value(), &NoVars, &mut state, 0) {
        Ok((value, int, is_null)) => {
          let (work_spent, byte_units, max_depth) = state.budget.finish_var(before);
          coerced.entries.insert(
            var_name.into(),
            CoercedEntry {
              value,
              ty,
              int: if is_int_type(schema, ty) { int } else { None },
              is_null,
              work_units: work_spent.max(1),
              byte_units,
              max_depth,
            },
          );
        }
        Err(err) => {
          if push_var_error(
            &mut errors,
            format!(
              "Variable \"${}\" default value is invalid: {err}",
              Truncated(var_name)
            ),
            span,
          ) || state.budget.is_exhausted()
          {
            break;
          }
        }
      }
      continue;
    }

    // Draft §6.1 step 3.g: absent variable (no default) or explicitly null.
    match provided_value {
      None => {
        if ty.is_non_null()
          && push_var_error(
            &mut errors,
            format!(
              "Variable \"${}\" of required type \"{}\" was not provided.",
              Truncated(var_name),
              DisplayType(schema, ty)
            ),
            span,
          )
        {
          break;
        }
      }
      Some(value) if value.kind() == InputKind::Null => {
        if ty.is_non_null() {
          if push_var_error(
            &mut errors,
            format!(
              "Variable \"${}\" of non-null type \"{}\" must not be null.",
              Truncated(var_name),
              DisplayType(schema, ty)
            ),
            span,
          ) {
            break;
          }
        } else {
          if let Err(msg) = state.budget.charge_work(1) {
            errors.push(VariableError::new(msg, span));
            break;
          }
          coerced.entries.insert(
            var_name.into(),
            CoercedEntry {
              value: state.build.null(),
              ty,
              int: None,
              is_null: true,
              work_units: 1,
              byte_units: 0,
              max_depth: 0,
            },
          );
        }
      }
      Some(value) => {
        // Draft §6.1 step 3.h: present non-null value.
        let before = state.budget.begin_var();
        match coerce_input_value(schema, ty, value, &mut state, 0) {
          Ok((val, int)) => {
            let (work_spent, byte_units, max_depth) = state.budget.finish_var(before);
            coerced.entries.insert(
              var_name.into(),
              CoercedEntry {
                value: val,
                ty,
                int: if is_int_type(schema, ty) { int } else { None },
                is_null: false,
                work_units: work_spent.max(1),
                byte_units,
                max_depth,
              },
            );
          }
          Err(msg) => {
            if push_var_error(
              &mut errors,
              format!(
                "Variable \"${}\" got invalid value: {msg}",
                Truncated(var_name)
              ),
              span,
            ) || state.budget.is_exhausted()
            {
              break;
            }
          }
        }
      }
    }
  }

  if errors.is_empty() {
    Ok(coerced)
  } else {
    Err(VariableErrors { entries: errors })
  }
}

/// Coerces a GraphQL [`Literal`] (AST value or schema default) against `ty` and `variables`,
/// building the driver's value through `build`.
///
/// A top-level [`LiteralKind::Variable`] that `variables` does not provide evaluates to `null`
/// (refused if `ty` is non-null). When coercing a field or directive argument, the argument's own
/// absence and default-value rule belongs to the caller: the executor's
/// [`ArgumentSource`](crate::ArgumentSource) decides that case first, so an absent top-level
/// variable with a schema default must not be passed here.
///
/// # Errors
///
/// Returns [`LiteralError`] when `ty` does not belong to `schema`, is not an input type, or is
/// malformed, or when `literal` cannot be coerced to `ty` (including a `null` or missing variable
/// at a non-null type, an out-of-range integer, a non-finite float, an unknown enum value or input
/// object field, a `@oneOf` violation, a custom scalar [`Refusal`], or exhaustion of any coercion
/// budget).
///
/// A single coercion call enforces three fixed budgets:
///
/// - [`MAX_COERCION_DEPTH`] (`128`): maximum nesting depth across literals, implicit list wrapping,
///   schema default expansion, and substituted variables' depths.
/// - [`MAX_COERCION_WORK`] (`1_048_576`): maximum total work units (visited nodes, sparse input
///   fields, expanded defaults, and cloned variable work).
/// - [`MAX_COERCION_BYTES`] (`4 MiB`): maximum total scalar and key payload bytes processed or
///   cloned (including variables referenced inside custom scalar literals).
pub fn coerce_literal<B: Build>(
  schema: &Schema,
  ty: PackedType,
  literal: &impl Literal,
  variables: &Coerced<B::Value>,
  build: &mut B,
) -> Result<B::Value, LiteralError>
where
  B::Value: Clone,
{
  coerce_literal_with_budget(schema, ty, literal, variables, build, CoercionBudget::new())
}

fn coerce_literal_with_budget<B: Build>(
  schema: &Schema,
  ty: PackedType,
  literal: &impl Literal,
  variables: &Coerced<B::Value>,
  build: &mut B,
  budget: CoercionBudget,
) -> Result<B::Value, LiteralError>
where
  B::Value: Clone,
{
  if !validate_packed_type(schema, ty) {
    return Err(LiteralError::new("Invalid or unknown schema type."));
  }
  if !schema.type_def(ty.base_id()).kind().is_input() {
    return Err(LiteralError::new(format!(
      "Type \"{}\" is not a valid GraphQL input type.",
      TruncatedSym(schema, ty.base())
    )));
  }
  let mut state = CoerceState::with_budget(build, budget);
  let (value, _, _) =
    coerce_literal_inner(schema, ty, literal, &WithVars(variables), &mut state, 0)?;
  Ok(value)
}

/// Validates that a caller-supplied [`PackedType`] resolves cleanly against `schema` and carries
/// well-formed wrapper codes so indexing and diagnostic rendering cannot panic.
fn validate_packed_type(schema: &Schema, ty: PackedType) -> bool {
  let Some(resolved) = schema.type_of_sym(ty.base()) else {
    return false;
  };
  if resolved != ty.base_id() || (resolved.get() as usize) >= schema.types().len() {
    return false;
  }
  let depth = ty.depth();
  if depth > MAX_WRAPPERS {
    return false;
  }
  let raw = ty.wrappers();
  if (raw >> (2 * depth)) != 0 {
    return false;
  }
  let mut prev_non_null = false;
  for level in 0..depth {
    match (raw >> (2 * level)) & 0b11 {
      0b01 => {
        if prev_non_null {
          return false;
        }
        prev_non_null = true;
      }
      0b10 => {
        prev_non_null = false;
      }
      _ => return false,
    }
  }
  true
}

/// Whether `ty` is bare `Int` or `Int!` (no list wrappers).
#[inline]
fn is_int_type(schema: &Schema, ty: PackedType) -> bool {
  let nullable = ty.nullable();
  nullable.depth() == 0 && schema.name_bytes(nullable.base()) == b"Int"
}

/// Flattens an AST [`Type`] into a schema [`PackedType`], iteratively, charging the base type
/// name's raw byte length before consulting [`Schema::sym`].
fn pack_ast_type<S: AsRef<[u8]>>(
  schema: &Schema,
  ty: &Type<Name<S>>,
  budget: &mut CoercionBudget,
) -> Result<Option<PackedType>, &'static str> {
  let mut list_required = [false; MAX_WRAPPERS as usize];
  let mut depth = 0usize;
  let mut cursor = ty;
  let named = loop {
    match cursor {
      Type::Name(named) => break named,
      Type::List(list) => {
        if depth >= list_required.len() {
          return Ok(None);
        }
        list_required[depth] = list.required();
        depth += 1;
        cursor = list.ty();
      }
    }
  };
  let raw_name = named.name().source().as_ref();
  budget.charge_source_bytes(raw_name.len())?;
  let Some(sym) = schema.sym(raw_name) else {
    return Ok(None);
  };
  let Some(id) = schema.type_of_sym(sym) else {
    return Ok(None);
  };
  let mut packed = PackedType::named(sym, id);
  if named.required() {
    let Some(next) = packed.push_non_null() else {
      return Ok(None);
    };
    packed = next;
  }
  for &required in list_required[..depth].iter().rev() {
    let Some(next) = packed.push_list() else {
      return Ok(None);
    };
    packed = next;
    if required {
      let Some(next) = packed.push_non_null() else {
        return Ok(None);
      };
      packed = next;
    }
  }
  Ok(Some(packed))
}

/// Checks whether a coerced variable's declared [`PackedType`] is compatible with a literal
/// substitution site's `target_ty`.
///
/// Allows outer nullability to widen or narrow (runtime `is_null` checks enforce non-null targets
/// while preserving valid draft §5.8.5 variable/location default exceptions), and enforces strict
/// compatibility on every inner list layer and the base named type.
fn is_var_type_compatible(var_ty: PackedType, target_ty: PackedType) -> bool {
  let mut var_cur = var_ty.nullable();
  let mut target_cur = target_ty.nullable();
  loop {
    match (var_cur.list_item(), target_cur.list_item()) {
      (Some(v_item), Some(t_item)) => {
        if t_item.is_non_null() && !v_item.is_non_null() {
          return false;
        }
        var_cur = v_item.nullable();
        target_cur = t_item.nullable();
      }
      (None, None) => {
        return var_cur.base_id() == target_cur.base_id() && var_cur.base() == target_cur.base();
      }
      _ => return false,
    }
  }
}

/// Charges a literal's raw source length (when available in `O(1)`) against `budget` before any
/// UTF-8 validation, cooked-length scan, or decoding runs, returning the bytes charged.
#[inline]
fn charge_raw_source<L: Literal>(
  literal: &L,
  budget: &mut CoercionBudget,
) -> Result<usize, &'static str> {
  if let Some(raw_len) = literal.raw_source_len() {
    budget.charge_source_bytes(raw_len)?;
    Ok(raw_len)
  } else {
    Ok(0)
  }
}

/// Coerces a request [`Input`] value against `ty`.
///
/// Returns `(value, maybe_int)` where `maybe_int` is `Some(n)` when `ty` (ignoring outer `!`) is
/// the built-in `Int` scalar.
fn coerce_input_value<I: Input, B: Build>(
  schema: &Schema,
  ty: PackedType,
  input: &I,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<(B::Value, Option<i32>), String> {
  state.budget.charge_work(1).map_err(str::to_string)?;

  if input.kind() == InputKind::Null {
    if ty.is_non_null() {
      return Err(format!(
        "Expected non-null value of type \"{}\", found null.",
        DisplayType(schema, ty)
      ));
    }
    return Ok((state.build.null(), None));
  }

  let nullable = ty.nullable();
  if let Some(item_ty) = nullable.list_item() {
    let next_depth = state.budget.descend(depth).map_err(str::to_string)?;
    if input.kind() == InputKind::List {
      let Some(elements) = input.elements() else {
        return Err(format!(
          "Expected list value for type \"{}\".",
          DisplayType(schema, ty)
        ));
      };
      let mut items = Vec::new();
      for elem in elements {
        let (val, _) = coerce_input_value(schema, item_ty, &elem, state, next_depth)?;
        state
          .budget
          .try_push(&mut items, val)
          .map_err(str::to_string)?;
      }
      return Ok((state.build.list(items), None));
    }
    // Draft §3.11 single-value-to-list input coercion.
    let (item, _) = coerce_input_value(schema, item_ty, input, state, next_depth)?;
    let items = state.budget.try_singleton(item).map_err(str::to_string)?;
    return Ok((state.build.list(items), None));
  }

  let type_id = nullable.base_id();
  let type_def = schema.type_def(type_id);
  let type_sym = type_def.name();

  match type_def.kind() {
    TypeKind::Scalar => coerce_input_scalar(schema, type_sym, input, state, depth),
    TypeKind::Enum => {
      if input.kind() != InputKind::String {
        return Err(format!(
          "Expected string for enum \"{}\".",
          TruncatedSym(schema, type_sym)
        ));
      }
      let Some(name) = input.as_str() else {
        return Err(format!(
          "Expected string for enum \"{}\".",
          TruncatedSym(schema, type_sym)
        ));
      };
      state
        .budget
        .charge_bytes(name.len())
        .map_err(str::to_string)?;
      let Some(sym) = schema.sym(name.as_bytes()) else {
        return Err(format!(
          "Value \"{}\" does not exist in \"{}\" enum.",
          Truncated(name),
          TruncatedSym(schema, type_sym)
        ));
      };
      if !schema.has_enum_value(type_id, sym) {
        return Err(format!(
          "Value \"{}\" does not exist in \"{}\" enum.",
          Truncated(name),
          TruncatedSym(schema, type_sym)
        ));
      }
      Ok((state.build.enum_value(schema.name(sym)), None))
    }
    TypeKind::InputObject => {
      let val = coerce_input_object(schema, type_id, input, state, depth)?;
      Ok((val, None))
    }
    TypeKind::Object | TypeKind::Interface | TypeKind::Union => Err(format!(
      "Type \"{}\" is not a valid GraphQL input type.",
      TruncatedSym(schema, type_sym)
    )),
  }
}

/// Coerces a scalar from a request [`Input`].
fn coerce_input_scalar<I: Input, B: Build>(
  schema: &Schema,
  type_sym: Sym,
  input: &I,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<(B::Value, Option<i32>), String> {
  match schema.name_bytes(type_sym) {
    b"Int" => {
      if input.kind() != InputKind::Number {
        return Err("Int cannot represent non-integer value.".to_string());
      }
      let Some(spelling) = input.as_number() else {
        return Err("Int cannot represent non-integer value.".to_string());
      };
      state
        .budget
        .charge_source_bytes(spelling.len())
        .map_err(str::to_string)?;
      let Some(n) = parse_json_int(spelling) else {
        return Err(format!(
          "Int cannot represent value: {}.",
          Truncated(spelling)
        ));
      };
      Ok((state.build.int(n), Some(n)))
    }
    b"Float" => {
      if input.kind() != InputKind::Number {
        return Err("Float cannot represent non-numeric value.".to_string());
      }
      let Some(spelling) = input.as_number() else {
        return Err("Float cannot represent non-numeric value.".to_string());
      };
      state
        .budget
        .charge_source_bytes(spelling.len())
        .map_err(str::to_string)?;
      let Some(v) = parse_json_float(spelling) else {
        return Err(format!(
          "Float cannot represent non-finite value: {}.",
          Truncated(spelling)
        ));
      };
      Ok((state.build.float(v), None))
    }
    b"String" => {
      if input.kind() != InputKind::String {
        return Err("String cannot represent a non-string value.".to_string());
      }
      let Some(s) = input.as_str() else {
        return Err("String cannot represent a non-string value.".to_string());
      };
      state.budget.charge_bytes(s.len()).map_err(str::to_string)?;
      Ok((state.build.string(s), None))
    }
    b"Boolean" => {
      if input.kind() != InputKind::Bool {
        return Err("Boolean cannot represent a non-boolean value.".to_string());
      }
      let Some(b) = input.as_bool() else {
        return Err("Boolean cannot represent a non-boolean value.".to_string());
      };
      Ok((state.build.boolean(b), None))
    }
    b"ID" => match input.kind() {
      InputKind::String => {
        let Some(s) = input.as_str() else {
          return Err("ID cannot represent a non-string value.".to_string());
        };
        state.budget.charge_bytes(s.len()).map_err(str::to_string)?;
        Ok((state.build.string(s), None))
      }
      InputKind::Number => {
        let Some(spelling) = input.as_number() else {
          return Err("ID cannot represent non-integer value.".to_string());
        };
        state
          .budget
          .charge_source_bytes(spelling.len())
          .map_err(str::to_string)?;
        let Some(digits) = parse_id_int(spelling) else {
          return Err(format!(
            "ID cannot represent value: {}.",
            Truncated(spelling)
          ));
        };
        state
          .budget
          .commit_retained_bytes(spelling.len(), digits.len())
          .map_err(str::to_string)?;
        Ok((state.build.string(digits), None))
      }
      _ => Err("ID cannot represent value; expected string or integer.".to_string()),
    },
    _ => {
      // An `Opaque` nested inside a list or object handed to a custom scalar is refused before
      // calling `Build::custom_scalar`; an `Opaque` as the whole value reaches `custom_scalar`.
      if scan_custom_scalar_input(input, &mut state.budget, depth).map_err(str::to_string)? {
        return Err(format!(
          "Opaque value is not allowed inside custom scalar \"{}\".",
          TruncatedSym(schema, type_sym)
        ));
      }
      state
        .budget
        .charge_bytes(schema.name_bytes(type_sym).len())
        .map_err(str::to_string)?;
      let custom = schema.name(type_sym);
      let val = state
        .build
        .custom_scalar(custom, input)
        .map_err(|refusal| {
          truncate_to_bytes(refusal.message(), MAX_ERROR_MESSAGE_BYTES).to_string()
        })?;
      Ok((val, None))
    }
  }
}

/// Accounts for the full subtree of a custom scalar request [`Input`] against `budget` (work,
/// payload bytes, and nesting depth) and returns whether [`InputKind::Opaque`] appears at any
/// depth below `root` itself.
///
/// The root node's own work unit is already charged by [`coerce_input_value`].
fn scan_custom_scalar_input<I: Input>(
  root: &I,
  budget: &mut CoercionBudget,
  root_depth: usize,
) -> Result<bool, &'static str> {
  let mut stack: Vec<(I, usize)> = Vec::new();
  match root.kind() {
    InputKind::String => {
      if let Some(s) = root.as_str() {
        budget.charge_bytes(s.len())?;
      }
      return Ok(false);
    }
    InputKind::Number => {
      if let Some(n) = root.as_number() {
        budget.charge_bytes(n.len())?;
      }
      return Ok(false);
    }
    InputKind::List => {
      let next_depth = budget.descend(root_depth)?;
      if let Some(elements) = root.elements() {
        for elem in elements {
          budget.charge_work(1)?;
          budget.try_push(&mut stack, (elem, next_depth))?;
        }
      }
    }
    InputKind::Object => {
      let next_depth = budget.descend(root_depth)?;
      if let Some(members) = root.members() {
        for (name, value) in members {
          budget.charge_work(1)?;
          budget.charge_bytes(name.len())?;
          budget.try_push(&mut stack, (value, next_depth))?;
        }
      }
    }
    _ => return Ok(false),
  }
  while let Some((node, depth)) = stack.pop() {
    match node.kind() {
      InputKind::Opaque(_) => return Ok(true),
      InputKind::String => {
        if let Some(s) = node.as_str() {
          budget.charge_bytes(s.len())?;
        }
      }
      InputKind::Number => {
        if let Some(n) = node.as_number() {
          budget.charge_bytes(n.len())?;
        }
      }
      InputKind::List => {
        let next_depth = budget.descend(depth)?;
        if let Some(elements) = node.elements() {
          for elem in elements {
            budget.charge_work(1)?;
            budget.try_push(&mut stack, (elem, next_depth))?;
          }
        }
      }
      InputKind::Object => {
        let next_depth = budget.descend(depth)?;
        if let Some(members) = node.members() {
          for (name, value) in members {
            budget.charge_work(1)?;
            budget.charge_bytes(name.len())?;
            budget.try_push(&mut stack, (value, next_depth))?;
          }
        }
      }
      _ => {}
    }
  }
  Ok(false)
}

/// Coerces an input object from a request [`Input`].
fn coerce_input_object<I: Input, B: Build>(
  schema: &Schema,
  type_id: TypeId,
  input: &I,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<B::Value, String> {
  let type_sym = schema.type_def(type_id).name();
  if input.kind() != InputKind::Object {
    return Err(format!(
      "Expected input object of type \"{}\".",
      TruncatedSym(schema, type_sym)
    ));
  }
  let Some(members) = input.members() else {
    return Err(format!(
      "Expected input object of type \"{}\".",
      TruncatedSym(schema, type_sym)
    ));
  };
  let next_depth = state.budget.descend(depth).map_err(str::to_string)?;

  let input_fields = schema.input_fields_of(type_id);
  let mut provided: BTreeMap<u32, (usize, I)> = BTreeMap::new();

  for (name, value) in members {
    state.budget.charge_work(1).map_err(str::to_string)?;
    state
      .budget
      .charge_bytes(name.len())
      .map_err(str::to_string)?;
    let Some(sym) = schema.sym(name.as_bytes()) else {
      return Err(format!(
        "Field \"{}\" is not defined by type \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      ));
    };
    let Ok(at) = input_fields.binary_search_by_key(&sym.get(), |f| f.name().get()) else {
      return Err(format!(
        "Field \"{}\" is not defined by type \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      ));
    };
    let rank = schema.input_field_rank(type_id, at).unwrap_or(at as u32);
    if provided.insert(rank, (at, value)).is_some() {
      return Err(format!(
        "Duplicate field \"{}\" in input object \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      ));
    }
  }

  let is_one_of = schema.type_def(type_id).is_one_of();
  if is_one_of && provided.len() != 1 {
    return Err(format!(
      "OneOf input object \"{}\" must specify exactly one field.",
      TruncatedSym(schema, type_sym)
    ));
  }

  let attention = schema.input_field_required_or_defaulted_of(type_id);
  let mut out_fields: Vec<(&str, B::Value)> = Vec::new();
  let mut prov_iter = provided.into_iter();
  let mut next_prov = prov_iter.next();
  let mut attn_idx = 0usize;

  loop {
    let next_attn = attention.get(attn_idx).map(|&at_u32| {
      let at = at_u32 as usize;
      let rank = schema.input_field_rank(type_id, at).unwrap_or(at_u32);
      (rank, at)
    });

    let (at, provided_val) = match (next_prov.take(), next_attn) {
      (None, None) => break,
      (Some((p_rank, (p_at, val))), Some((a_rank, _))) if p_rank <= a_rank => {
        if p_rank == a_rank {
          state.budget.charge_work(1).map_err(str::to_string)?;
          attn_idx += 1;
        }
        next_prov = prov_iter.next();
        (p_at, Some(val))
      }
      (Some((_, (p_at, val))), None) => {
        next_prov = prov_iter.next();
        (p_at, Some(val))
      }
      (prov, Some((_, a_at))) => {
        next_prov = prov;
        state.budget.charge_work(1).map_err(str::to_string)?;
        attn_idx += 1;
        (a_at, None)
      }
    };

    let field_def = input_fields[at];
    let field_sym = field_def.name();
    let field_ty = field_def.ty();

    if let Some(ref field_val) = provided_val {
      if field_val.kind() == InputKind::Null {
        if is_one_of {
          return Err(format!(
            "OneOf input object field \"{}.{}\" must not be null.",
            TruncatedSym(schema, type_sym),
            TruncatedSym(schema, field_sym)
          ));
        }
        if field_ty.is_non_null() {
          return Err(format!(
            "Field \"{}.{}\" of non-null type \"{}\" must not be null.",
            TruncatedSym(schema, type_sym),
            TruncatedSym(schema, field_sym),
            DisplayType(schema, field_ty)
          ));
        }
        state.budget.charge_work(1).map_err(str::to_string)?;
        let null_val = state.build.null();
        state
          .budget
          .try_push(&mut out_fields, (schema.name(field_sym), null_val))
          .map_err(str::to_string)?;
      } else {
        let (coerced_val, _) = coerce_input_value(schema, field_ty, field_val, state, next_depth)?;
        state
          .budget
          .try_push(&mut out_fields, (schema.name(field_sym), coerced_val))
          .map_err(str::to_string)?;
      }
    } else if let Some(default_val) = schema.input_field_default(type_id, at) {
      state
        .budget
        .charge_bytes(schema.name_bytes(field_sym).len())
        .map_err(str::to_string)?;
      let (coerced_val, _, _) = coerce_literal_inner(
        schema,
        field_ty,
        &default_val.root(),
        &NoVars,
        state,
        next_depth,
      )
      .map_err(|err| err.message().to_string())?;
      state
        .budget
        .try_push(&mut out_fields, (schema.name(field_sym), coerced_val))
        .map_err(str::to_string)?;
    } else if field_ty.is_non_null() {
      return Err(format!(
        "Field \"{}.{}\" of required type \"{}\" was not provided.",
        TruncatedSym(schema, type_sym),
        TruncatedSym(schema, field_sym),
        DisplayType(schema, field_ty)
      ));
    }
  }

  Ok(state.build.object(out_fields))
}

/// Variable accounting policy for [`LiteralKind::Variable`] nodes nested inside a custom scalar
/// literal.
trait CustomScalarVarPolicy {
  /// Charges a nested variable reference against `budget` (combined depth, work units, and
  /// retained byte units), or refuses it in a constant context.
  fn charge_var(
    &self,
    name: &str,
    budget: &mut CoercionBudget,
    depth: usize,
  ) -> Result<(), LiteralError>;
}

/// Variable lookup strategy for [`coerce_literal_inner`].
///
/// Constant defaults (`NoVars`) never need `V: Clone`, while executable literals (`WithVars`)
/// resolve `$variable` references out of [`Coerced`].
trait VarLookup<V>: CustomScalarVarPolicy {
  /// Returns `None` if the variable was not provided in the request, or `Some((value, int, is_null))`.
  fn lookup(
    &self,
    schema: &Schema,
    name: &str,
    target_ty: PackedType,
    budget: &mut CoercionBudget,
    depth: usize,
  ) -> Result<Option<(V, Option<i32>, bool)>, LiteralError>;
}

/// Charges one coerced variable entry's combined depth, work units, and retained bytes against
/// `budget`.
#[inline]
fn charge_coerced_entry<V>(
  entry: &CoercedEntry<V>,
  budget: &mut CoercionBudget,
  depth: usize,
) -> Result<(), LiteralError> {
  budget
    .check_combined_depth(depth, entry.max_depth)
    .map_err(LiteralError::new)?;
  budget
    .charge_work(entry.work_units)
    .map_err(LiteralError::new)?;
  budget
    .charge_bytes(entry.byte_units)
    .map_err(LiteralError::new)?;
  Ok(())
}

struct NoVars;

impl CustomScalarVarPolicy for NoVars {
  #[inline]
  fn charge_var(
    &self,
    name: &str,
    _budget: &mut CoercionBudget,
    _depth: usize,
  ) -> Result<(), LiteralError> {
    Err(LiteralError::new(format!(
      "Variable \"${}\" is not allowed in a constant literal.",
      Truncated(name)
    )))
  }
}

impl<V> VarLookup<V> for NoVars {
  #[inline]
  fn lookup(
    &self,
    _schema: &Schema,
    name: &str,
    _target_ty: PackedType,
    _budget: &mut CoercionBudget,
    _depth: usize,
  ) -> Result<Option<(V, Option<i32>, bool)>, LiteralError> {
    Err(LiteralError::new(format!(
      "Variable \"${}\" is not allowed in a constant literal.",
      Truncated(name)
    )))
  }
}

struct WithVars<'a, V>(&'a Coerced<V>);

impl<V> CustomScalarVarPolicy for WithVars<'_, V> {
  #[inline]
  fn charge_var(
    &self,
    name: &str,
    budget: &mut CoercionBudget,
    depth: usize,
  ) -> Result<(), LiteralError> {
    if let Some(entry) = self.0.entries.get(name) {
      charge_coerced_entry(entry, budget, depth)?;
    }
    Ok(())
  }
}

impl<V: Clone> VarLookup<V> for WithVars<'_, V> {
  #[inline]
  fn lookup(
    &self,
    schema: &Schema,
    name: &str,
    target_ty: PackedType,
    budget: &mut CoercionBudget,
    depth: usize,
  ) -> Result<Option<(V, Option<i32>, bool)>, LiteralError> {
    let Some(entry) = self.0.entries.get(name) else {
      return Ok(None);
    };
    if !is_var_type_compatible(entry.ty, target_ty) {
      return Err(LiteralError::new(format!(
        "Variable \"${}\" cannot be used where type \"{}\" is expected.",
        Truncated(name),
        DisplayType(schema, target_ty)
      )));
    }
    if entry.is_null && target_ty.is_non_null() {
      return Err(LiteralError::new(format!(
        "Variable \"${}\" of non-null type \"{}\" must not be null.",
        Truncated(name),
        DisplayType(schema, target_ty)
      )));
    }
    charge_coerced_entry(entry, budget, depth)?;
    Ok(Some((entry.value.clone(), entry.int, entry.is_null)))
  }
}

/// Shared literal coercion for AST [`InputValue`](smear_parser::graphql::ast::InputValue),
/// [`ConstInputValue`](smear_parser::graphql::ast::ConstInputValue), and schema
/// [`DefaultNode`](smear_compiler::schema::DefaultNode).
///
/// Returns `(value, maybe_int, is_null)`.
fn coerce_literal_inner<L, B, V>(
  schema: &Schema,
  ty: PackedType,
  literal: &L,
  vars: &V,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<(B::Value, Option<i32>, bool), LiteralError>
where
  L: Literal,
  B: Build,
  V: VarLookup<B::Value>,
{
  state.budget.charge_work(1).map_err(LiteralError::new)?;

  if literal.kind() == LiteralKind::Variable {
    let raw_charged = charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
    let Some(name) = literal.as_variable() else {
      return Err(LiteralError::new("Invalid variable name in literal."));
    };
    state
      .budget
      .charge_source_bytes(name.len().saturating_sub(raw_charged))
      .map_err(LiteralError::new)?;
    return match vars.lookup(schema, name, ty, &mut state.budget, depth)? {
      Some((val, int, is_null)) => Ok((val, int, is_null)),
      None => {
        if ty.is_non_null() {
          return Err(LiteralError::new(format!(
            "Variable \"${}\" of required type \"{}\" was not provided.",
            Truncated(name),
            DisplayType(schema, ty)
          )));
        }
        Ok((state.build.null(), None, true))
      }
    };
  }

  if literal.kind() == LiteralKind::Null {
    if ty.is_non_null() {
      return Err(LiteralError::new(format!(
        "Expected non-null value of type \"{}\", found null.",
        DisplayType(schema, ty)
      )));
    }
    return Ok((state.build.null(), None, true));
  }

  let nullable = ty.nullable();
  if let Some(item_ty) = nullable.list_item() {
    let next_depth = state.budget.descend(depth).map_err(LiteralError::new)?;
    if literal.kind() == LiteralKind::List {
      let Some(elements) = literal.elements() else {
        return Err(LiteralError::new(format!(
          "Expected list literal for type \"{}\".",
          DisplayType(schema, ty)
        )));
      };
      let mut items = Vec::new();
      for elem in elements {
        let (val, _, _) = coerce_literal_inner(schema, item_ty, &elem, vars, state, next_depth)?;
        state
          .budget
          .try_push(&mut items, val)
          .map_err(LiteralError::new)?;
      }
      return Ok((state.build.list(items), None, false));
    }
    // Draft §3.11 single-value-to-list coercion.
    let (item, _, _) = coerce_literal_inner(schema, item_ty, literal, vars, state, next_depth)?;
    let items = state
      .budget
      .try_singleton(item)
      .map_err(LiteralError::new)?;
    return Ok((state.build.list(items), None, false));
  }

  let type_id = nullable.base_id();
  let type_def = schema.type_def(type_id);
  let type_sym = type_def.name();

  match type_def.kind() {
    TypeKind::Scalar => {
      let (val, int) = coerce_literal_scalar(schema, type_sym, literal, vars, state, depth)?;
      Ok((val, int, false))
    }
    TypeKind::Enum => {
      if literal.kind() != LiteralKind::Enum {
        return Err(LiteralError::new(format!(
          "Expected enum value for \"{}\".",
          TruncatedSym(schema, type_sym)
        )));
      }
      let raw_charged = charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
      let Some(name) = literal.as_enum() else {
        return Err(LiteralError::new(format!(
          "Expected enum value for \"{}\".",
          TruncatedSym(schema, type_sym)
        )));
      };
      state
        .budget
        .commit_retained_bytes(raw_charged, name.len())
        .map_err(LiteralError::new)?;
      let Some(sym) = schema.sym(name.as_bytes()) else {
        return Err(LiteralError::new(format!(
          "Value \"{}\" does not exist in \"{}\" enum.",
          Truncated(name),
          TruncatedSym(schema, type_sym)
        )));
      };
      if !schema.has_enum_value(type_id, sym) {
        return Err(LiteralError::new(format!(
          "Value \"{}\" does not exist in \"{}\" enum.",
          Truncated(name),
          TruncatedSym(schema, type_sym)
        )));
      }
      Ok((state.build.enum_value(schema.name(sym)), None, false))
    }
    TypeKind::InputObject => {
      let val = coerce_literal_object(schema, type_id, literal, vars, state, depth)?;
      Ok((val, None, false))
    }
    TypeKind::Object | TypeKind::Interface | TypeKind::Union => Err(LiteralError::new(format!(
      "Type \"{}\" is not a valid GraphQL input type.",
      TruncatedSym(schema, type_sym)
    ))),
  }
}

/// Coerces a scalar from a GraphQL [`Literal`].
fn coerce_literal_scalar<L: Literal, B: Build, P: CustomScalarVarPolicy>(
  schema: &Schema,
  type_sym: Sym,
  literal: &L,
  vars: &P,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<(B::Value, Option<i32>), LiteralError> {
  match schema.name_bytes(type_sym) {
    b"Int" => {
      if literal.kind() != LiteralKind::Int {
        return Err(LiteralError::new(
          "Int cannot represent non-integer literal.",
        ));
      }
      let raw_charged = charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
      let Some(spelling) = literal.as_int() else {
        return Err(LiteralError::new(
          "Int cannot represent non-integer literal.",
        ));
      };
      state
        .budget
        .charge_source_bytes(spelling.len().saturating_sub(raw_charged))
        .map_err(LiteralError::new)?;
      let Some(n) = parse_graphql_int(spelling) else {
        return Err(LiteralError::new(format!(
          "Int cannot represent value: {}.",
          Truncated(spelling)
        )));
      };
      Ok((state.build.int(n), Some(n)))
    }
    b"Float" => {
      if !matches!(literal.kind(), LiteralKind::Float | LiteralKind::Int) {
        return Err(LiteralError::new(
          "Float cannot represent non-numeric literal.",
        ));
      }
      let raw_charged = charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
      let spelling = match literal.kind() {
        LiteralKind::Float => literal.as_float(),
        LiteralKind::Int => literal.as_int(),
        _ => None,
      };
      let Some(spelling) = spelling else {
        return Err(LiteralError::new(
          "Float cannot represent non-numeric literal.",
        ));
      };
      state
        .budget
        .charge_source_bytes(spelling.len().saturating_sub(raw_charged))
        .map_err(LiteralError::new)?;
      let Some(v) = parse_json_float(spelling) else {
        return Err(LiteralError::new(format!(
          "Float cannot represent non-finite value: {}.",
          Truncated(spelling)
        )));
      };
      Ok((state.build.float(v), None))
    }
    b"String" => {
      if literal.kind() != LiteralKind::String {
        return Err(LiteralError::new(
          "String cannot represent non-string literal.",
        ));
      }
      let raw_charged = charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
      let Some(len) = literal.str_len() else {
        return Err(LiteralError::new("String literal is malformed."));
      };
      state
        .budget
        .commit_retained_bytes(raw_charged, len)
        .map_err(LiteralError::new)?;
      let Some(cooked) = literal.as_str() else {
        return Err(LiteralError::new("String literal is malformed."));
      };
      Ok((state.build.string(&cooked), None))
    }
    b"Boolean" => {
      if literal.kind() != LiteralKind::Boolean {
        return Err(LiteralError::new(
          "Boolean cannot represent non-boolean literal.",
        ));
      }
      let Some(b) = literal.as_bool() else {
        return Err(LiteralError::new(
          "Boolean cannot represent non-boolean literal.",
        ));
      };
      Ok((state.build.boolean(b), None))
    }
    b"ID" => match literal.kind() {
      LiteralKind::String => {
        let raw_charged =
          charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
        let Some(len) = literal.str_len() else {
          return Err(LiteralError::new("ID string literal is malformed."));
        };
        state
          .budget
          .commit_retained_bytes(raw_charged, len)
          .map_err(LiteralError::new)?;
        let Some(cooked) = literal.as_str() else {
          return Err(LiteralError::new("ID string literal is malformed."));
        };
        Ok((state.build.string(&cooked), None))
      }
      LiteralKind::Int => {
        let raw_charged =
          charge_raw_source(literal, &mut state.budget).map_err(LiteralError::new)?;
        let Some(spelling) = literal.as_int() else {
          return Err(LiteralError::new(
            "ID cannot represent non-integer literal.",
          ));
        };
        let source_charged = raw_charged.max(spelling.len());
        state
          .budget
          .charge_source_bytes(spelling.len().saturating_sub(raw_charged))
          .map_err(LiteralError::new)?;
        let Some(digits) = parse_id_int(spelling) else {
          return Err(LiteralError::new(format!(
            "ID cannot represent value: {}.",
            Truncated(spelling)
          )));
        };
        state
          .budget
          .commit_retained_bytes(source_charged, digits.len())
          .map_err(LiteralError::new)?;
        Ok((state.build.string(digits), None))
      }
      _ => Err(LiteralError::new(
        "ID cannot represent value; expected string or integer literal.",
      )),
    },
    _ => {
      account_custom_scalar_literal(literal, vars, &mut state.budget, depth)?;
      state
        .budget
        .charge_bytes(schema.name_bytes(type_sym).len())
        .map_err(LiteralError::new)?;
      let custom = schema.name(type_sym);
      let val = state
        .build
        .custom_scalar_literal(custom, literal)
        .map_err(|refusal| LiteralError::new(refusal.message()))?;
      Ok((val, None))
    }
  }
}

/// Accounts for the full subtree of a custom scalar [`Literal`] against `budget` (work, payload
/// bytes, and nesting depth), including any nested [`LiteralKind::Variable`] references.
///
/// The root node's own work unit is already charged by [`coerce_literal_inner`].
fn account_custom_scalar_literal<L: Literal, P: CustomScalarVarPolicy>(
  literal: &L,
  vars: &P,
  budget: &mut CoercionBudget,
  depth: usize,
) -> Result<(), LiteralError> {
  match literal.kind() {
    LiteralKind::Null | LiteralKind::Boolean => Ok(()),
    LiteralKind::Int => {
      let raw_charged = charge_raw_source(literal, budget).map_err(LiteralError::new)?;
      if let Some(s) = literal.as_int() {
        budget
          .commit_retained_bytes(raw_charged, s.len())
          .map_err(LiteralError::new)?;
      }
      Ok(())
    }
    LiteralKind::Float => {
      let raw_charged = charge_raw_source(literal, budget).map_err(LiteralError::new)?;
      if let Some(s) = literal.as_float() {
        budget
          .commit_retained_bytes(raw_charged, s.len())
          .map_err(LiteralError::new)?;
      }
      Ok(())
    }
    LiteralKind::String => {
      let raw_charged = charge_raw_source(literal, budget).map_err(LiteralError::new)?;
      if let Some(len) = literal.str_len() {
        budget
          .commit_retained_bytes(raw_charged, len)
          .map_err(LiteralError::new)?;
      }
      Ok(())
    }
    LiteralKind::Enum => {
      let raw_charged = charge_raw_source(literal, budget).map_err(LiteralError::new)?;
      if let Some(s) = literal.as_enum() {
        budget
          .commit_retained_bytes(raw_charged, s.len())
          .map_err(LiteralError::new)?;
      }
      Ok(())
    }
    LiteralKind::Variable => {
      let raw_charged = charge_raw_source(literal, budget).map_err(LiteralError::new)?;
      let Some(name) = literal.as_variable() else {
        return Err(LiteralError::new("Invalid variable name in literal."));
      };
      budget
        .commit_retained_bytes(raw_charged, name.len())
        .map_err(LiteralError::new)?;
      vars.charge_var(name, budget, depth)?;
      Ok(())
    }
    LiteralKind::List => {
      let next_depth = budget.descend(depth).map_err(LiteralError::new)?;
      if let Some(elements) = literal.elements() {
        for elem in elements {
          budget.charge_work(1).map_err(LiteralError::new)?;
          account_custom_scalar_literal(&elem, vars, budget, next_depth)?;
        }
      }
      Ok(())
    }
    LiteralKind::Object => {
      let next_depth = budget.descend(depth).map_err(LiteralError::new)?;
      if let Some(fields) = literal.fields_raw() {
        for (raw_name, val) in fields {
          budget.charge_work(1).map_err(LiteralError::new)?;
          budget
            .charge_bytes(raw_name.len())
            .map_err(LiteralError::new)?;
          if core::str::from_utf8(raw_name).is_err() {
            return Err(LiteralError::new(
              "Invalid UTF-8 field name in object literal.",
            ));
          }
          account_custom_scalar_literal(&val, vars, budget, next_depth)?;
        }
      }
      Ok(())
    }
  }
}

/// Coerces an input object from a GraphQL [`Literal`].
fn coerce_literal_object<L, B, V>(
  schema: &Schema,
  type_id: TypeId,
  literal: &L,
  vars: &V,
  state: &mut CoerceState<'_, B>,
  depth: usize,
) -> Result<B::Value, LiteralError>
where
  L: Literal,
  B: Build,
  V: VarLookup<B::Value>,
{
  let type_sym = schema.type_def(type_id).name();
  if literal.kind() != LiteralKind::Object {
    return Err(LiteralError::new(format!(
      "Expected input object literal of type \"{}\".",
      TruncatedSym(schema, type_sym)
    )));
  }
  let Some(fields) = literal.fields_raw() else {
    return Err(LiteralError::new(format!(
      "Expected input object literal of type \"{}\".",
      TruncatedSym(schema, type_sym)
    )));
  };
  let next_depth = state.budget.descend(depth).map_err(LiteralError::new)?;

  let input_fields = schema.input_fields_of(type_id);
  let mut provided: BTreeMap<u32, (usize, L::Child<'_>)> = BTreeMap::new();

  for (raw_name, value) in fields {
    state.budget.charge_work(1).map_err(LiteralError::new)?;
    state
      .budget
      .charge_source_bytes(raw_name.len())
      .map_err(LiteralError::new)?;
    let Ok(name) = core::str::from_utf8(raw_name) else {
      return Err(LiteralError::new(format!(
        "Invalid UTF-8 field name in input object \"{}\".",
        TruncatedSym(schema, type_sym)
      )));
    };
    let Some(sym) = schema.sym(raw_name) else {
      return Err(LiteralError::new(format!(
        "Field \"{}\" is not defined by type \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      )));
    };
    let Ok(at) = input_fields.binary_search_by_key(&sym.get(), |f| f.name().get()) else {
      return Err(LiteralError::new(format!(
        "Field \"{}\" is not defined by type \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      )));
    };
    let rank = schema.input_field_rank(type_id, at).unwrap_or(at as u32);
    if provided.insert(rank, (at, value)).is_some() {
      return Err(LiteralError::new(format!(
        "Duplicate field \"{}\" in input object \"{}\".",
        Truncated(name),
        TruncatedSym(schema, type_sym)
      )));
    }
  }

  let is_one_of = schema.type_def(type_id).is_one_of();
  if is_one_of && provided.len() != 1 {
    return Err(LiteralError::new(format!(
      "OneOf input object \"{}\" must specify exactly one field.",
      TruncatedSym(schema, type_sym)
    )));
  }
  let mut effective_provided = 0usize;
  let attention = schema.input_field_required_or_defaulted_of(type_id);
  let mut out_fields: Vec<(&str, B::Value)> = Vec::new();
  let mut prov_iter = provided.into_iter();
  let mut next_prov = prov_iter.next();
  let mut attn_idx = 0usize;

  loop {
    let next_attn = attention.get(attn_idx).map(|&at_u32| {
      let at = at_u32 as usize;
      let rank = schema.input_field_rank(type_id, at).unwrap_or(at_u32);
      (rank, at)
    });

    let (at, provided_child) = match (next_prov.take(), next_attn) {
      (None, None) => break,
      (Some((p_rank, (p_at, child))), Some((a_rank, _))) if p_rank <= a_rank => {
        if p_rank == a_rank {
          state.budget.charge_work(1).map_err(LiteralError::new)?;
          attn_idx += 1;
        }
        next_prov = prov_iter.next();
        (p_at, Some(child))
      }
      (Some((_, (p_at, child))), None) => {
        next_prov = prov_iter.next();
        (p_at, Some(child))
      }
      (prov, Some((_, a_at))) => {
        next_prov = prov;
        state.budget.charge_work(1).map_err(LiteralError::new)?;
        attn_idx += 1;
        (a_at, None)
      }
    };

    let field_def = input_fields[at];
    let field_sym = field_def.name();
    let field_ty = field_def.ty();
    let was_provided_in_literal = provided_child.is_some();

    // Draft §3.10: an input object field whose value is a variable absent from `variables` is
    // treated as omitted (so it takes its schema default or is left out). Charge the variable
    // reference once before its single lookup and carry the resolved value forward.
    let resolved_provided = if let Some(ref child) = provided_child {
      if child.kind() == LiteralKind::Variable {
        state.budget.charge_work(1).map_err(LiteralError::new)?;
        let raw_charged = charge_raw_source(child, &mut state.budget).map_err(LiteralError::new)?;
        let Some(var_name) = child.as_variable() else {
          return Err(LiteralError::new("Invalid variable name in literal."));
        };
        state
          .budget
          .charge_source_bytes(var_name.len().saturating_sub(raw_charged))
          .map_err(LiteralError::new)?;
        vars
          .lookup(schema, var_name, field_ty, &mut state.budget, next_depth)?
          .map(|(val, _, is_null)| (val, is_null))
      } else {
        let (coerced_val, _, is_null) =
          coerce_literal_inner(schema, field_ty, child, vars, state, next_depth)?;
        Some((coerced_val, is_null))
      }
    } else {
      None
    };

    if let Some((coerced_val, is_null)) = resolved_provided {
      effective_provided += 1;
      if is_one_of && is_null {
        return Err(LiteralError::new(format!(
          "OneOf input object field \"{}.{}\" must not be null.",
          TruncatedSym(schema, type_sym),
          TruncatedSym(schema, field_sym)
        )));
      }
      state
        .budget
        .record_retained_bytes(schema.name_bytes(field_sym).len());
      state
        .budget
        .try_push(&mut out_fields, (schema.name(field_sym), coerced_val))
        .map_err(LiteralError::new)?;
    } else if let Some(default_val) = schema.input_field_default(type_id, at) {
      if !was_provided_in_literal {
        state
          .budget
          .charge_bytes(schema.name_bytes(field_sym).len())
          .map_err(LiteralError::new)?;
      } else {
        state
          .budget
          .record_retained_bytes(schema.name_bytes(field_sym).len());
      }
      let (coerced_val, _, _) = coerce_literal_inner(
        schema,
        field_ty,
        &default_val.root(),
        &NoVars,
        state,
        next_depth,
      )?;
      state
        .budget
        .try_push(&mut out_fields, (schema.name(field_sym), coerced_val))
        .map_err(LiteralError::new)?;
    } else if field_ty.is_non_null() {
      return Err(LiteralError::new(format!(
        "Field \"{}.{}\" of required type \"{}\" was not provided.",
        TruncatedSym(schema, type_sym),
        TruncatedSym(schema, field_sym),
        DisplayType(schema, field_ty)
      )));
    }
  }

  if is_one_of && effective_provided != 1 {
    return Err(LiteralError::new(format!(
      "OneOf input object \"{}\" must specify exactly one field.",
      TruncatedSym(schema, type_sym)
    )));
  }

  Ok(state.build.object(out_fields))
}

/// Validates an arbitrary-size GraphQL/JSON integer spelling for `ID` coercion and returns its
/// canonical decimal digits (normalizing `"-0"` to `"0"`).
///
/// Draft §3.5.5 accepts any integer input value for `ID` without `Int`'s 32-bit range bound,
/// while refusing numbers written as floats (such as `4.0` or `1e2`).
fn parse_id_int(spelling: &str) -> Option<&str> {
  let bytes = spelling.as_bytes();
  let rest = bytes.strip_prefix(b"-").unwrap_or(bytes);
  match rest {
    [b'0'] => Some("0"),
    [b'1'..=b'9', tail @ ..] if tail.iter().all(u8::is_ascii_digit) => Some(spelling),
    _ => None,
  }
}

/// Parses a GraphQL `IntValue` spelling into an `i32`.
///
/// Accepts `0`, `-0`, or an optional `-` followed by `[1-9][0-9]*` within `i32::MIN..=i32::MAX`.
pub(crate) fn parse_graphql_int(spelling: &str) -> Option<i32> {
  let bytes = spelling.as_bytes();
  let rest = bytes.strip_prefix(b"-").unwrap_or(bytes);
  match rest {
    [b'0'] => return Some(0),
    [b'1'..=b'9', tail @ ..] if tail.iter().all(u8::is_ascii_digit) => {}
    _ => return None,
  }
  spelling.parse::<i32>().ok()
}

/// Parsed components of an RFC 8259 §6 JSON number spelling.
struct JsonNumberParts<'a> {
  negative: bool,
  int_digits: &'a [u8],
  frac_digits: &'a [u8],
  exp_bytes: Option<&'a [u8]>,
}

/// Validates RFC 8259 §6 number syntax and splits it into its sign, integer, fractional, and
/// exponent slices.
fn split_json_number(spelling: &str) -> Option<JsonNumberParts<'_>> {
  let bytes = spelling.as_bytes();
  let (negative, rest) = match bytes.split_first() {
    Some((b'-', rest)) => (true, rest),
    _ => (false, bytes),
  };
  let int_len = match rest.first()? {
    b'0' => 1,
    b'1'..=b'9' => rest.iter().take_while(|b| b.is_ascii_digit()).count(),
    _ => return None,
  };
  let (int_digits, mut rest) = rest.split_at(int_len);
  let frac_digits = if let Some(after_dot) = rest.strip_prefix(b".") {
    let frac_len = after_dot.iter().take_while(|b| b.is_ascii_digit()).count();
    if frac_len == 0 {
      return None;
    }
    let (frac, tail) = after_dot.split_at(frac_len);
    rest = tail;
    frac
  } else {
    &[]
  };
  let exp_bytes = if let Some((b'e' | b'E', after_e)) = rest.split_first() {
    let digits = match after_e.first() {
      Some(b'+' | b'-') => &after_e[1..],
      _ => after_e,
    };
    if digits.is_empty() || !digits.iter().all(u8::is_ascii_digit) {
      return None;
    }
    rest = &[];
    Some(after_e)
  } else {
    None
  };
  if !rest.is_empty() {
    return None;
  }
  Some(JsonNumberParts {
    negative,
    int_digits,
    frac_digits,
    exp_bytes,
  })
}

/// Parses an RFC 8259 number spelling into an `i32` when it denotes an exact integer in range.
///
/// Accepts integer-valued decimal spellings such as `1.0`, `1e2`, `-0`, and `1.5e1`, while
/// rejecting fractional values (including values like `1e-400` or `2147483647.0000000000000001`
/// that would round to an integer in binary floating point) and values outside `i32::MIN..=i32::MAX`.
fn parse_json_int(spelling: &str) -> Option<i32> {
  const EXP_BOUND: i64 = 1 << 40;
  let JsonNumberParts {
    negative,
    int_digits,
    frac_digits,
    exp_bytes,
  } = split_json_number(spelling)?;
  let exp: i64 = match exp_bytes {
    None => 0,
    Some(eb) => {
      let (exp_neg, digits) = match eb.split_first() {
        Some((b'-', d)) => (true, d),
        Some((b'+', d)) => (false, d),
        _ => (false, eb),
      };
      let mut mag: i64 = 0;
      for &d in digits {
        mag = (mag * 10 + i64::from(d - b'0')).min(EXP_BOUND);
      }
      if exp_neg { -mag } else { mag }
    }
  };

  let int_len = int_digits.len() as i64;
  let mut first_pos: Option<i64> = None;
  let mut last_pos: i64 = 0;
  let mut sig_digits = [0u8; 10];
  let mut sig_count: usize = 0;

  for (idx, &d) in int_digits.iter().enumerate() {
    let pos = int_len - 1 - idx as i64;
    if first_pos.is_some() {
      if sig_count < sig_digits.len() {
        sig_digits[sig_count] = d - b'0';
        sig_count += 1;
      }
      if d != b'0' {
        last_pos = pos;
      }
    } else if d != b'0' {
      first_pos = Some(pos);
      last_pos = pos;
      sig_digits[0] = d - b'0';
      sig_count = 1;
    }
  }
  for (idx, &d) in frac_digits.iter().enumerate() {
    let pos = -(idx as i64) - 1;
    if first_pos.is_some() {
      if sig_count < sig_digits.len() {
        sig_digits[sig_count] = d - b'0';
        sig_count += 1;
      }
      if d != b'0' {
        last_pos = pos;
      }
    } else if d != b'0' {
      first_pos = Some(pos);
      last_pos = pos;
      sig_digits[0] = d - b'0';
      sig_count = 1;
    }
  }

  let Some(first_pos) = first_pos else {
    return Some(0);
  };

  let final_last = last_pos.saturating_add(exp);
  if final_last < 0 {
    return None;
  }
  let final_first = first_pos.saturating_add(exp);
  if final_first > 9 {
    return None;
  }

  let span = (first_pos - last_pos + 1) as usize;
  let mut mag: u64 = 0;
  for &digit in &sig_digits[..span] {
    mag = mag * 10 + u64::from(digit);
  }
  mag = mag.checked_mul(10u64.pow(final_last as u32))?;
  if negative {
    const NEG_LIMIT: u64 = (i32::MAX as u64) + 1;
    if mag > NEG_LIMIT {
      return None;
    }
    Some((-(mag as i64)) as i32)
  } else {
    i32::try_from(mag).ok()
  }
}

/// Parses an RFC 8259 / GraphQL decimal number spelling into a finite `f64`.
fn parse_json_float(spelling: &str) -> Option<f64> {
  split_json_number(spelling)?;
  let mut buffer = [0u8; NORMALIZED_FLOAT_LEN];
  match normalize_decimal_float(spelling.as_bytes(), &mut buffer)? {
    DecimalFloat::Zero(Sign::Positive) => Some(0.0),
    DecimalFloat::Zero(Sign::Negative) => Some(-0.0),
    DecimalFloat::Overflow(_) => None,
    DecimalFloat::Spelled(spelled) => spelled.parse::<f64>().ok().filter(|v| v.is_finite()),
    _ => None,
  }
}

/// Pushes one bounded [`VariableError`] and reports whether [`MAX_VARIABLE_ERRORS`] has been
/// reached so variable coercion stops accumulating entries before response limits apply.
#[inline]
fn push_var_error(
  errors: &mut Vec<VariableError>,
  message: impl AsRef<str>,
  span: SimpleSpan,
) -> bool {
  errors.push(VariableError::new(message, span));
  errors.len() >= MAX_VARIABLE_ERRORS
}

/// Truncates `s` to at most `max` bytes on a UTF-8 character boundary.
fn truncate_to_bytes(s: &str, max: usize) -> &str {
  if s.len() <= max {
    return s;
  }
  let mut end = max;
  while end > 0 && !s.is_char_boundary(end) {
    end -= 1;
  }
  &s[..end]
}

/// Displays at most [`MAX_ERROR_SNIPPET_BYTES`] bytes of an untrusted name or spelling, appending
/// `"..."` when truncated.
struct Truncated<'a>(&'a str);

impl fmt::Display for Truncated<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    if self.0.len() <= MAX_ERROR_SNIPPET_BYTES {
      f.write_str(self.0)
    } else {
      f.write_str(truncate_to_bytes(self.0, MAX_ERROR_SNIPPET_BYTES))?;
      f.write_str("...")
    }
  }
}

/// Returns at most `max_bytes` of valid UTF-8 prefix from `bytes` without scanning past
/// `max_bytes`, plus whether `bytes` was truncated.
fn truncated_name_bytes(bytes: &[u8], max_bytes: usize) -> (&str, bool) {
  if bytes.len() <= max_bytes {
    return (core::str::from_utf8(bytes).unwrap_or(""), false);
  }
  let mut end = max_bytes;
  while end > 0 && (bytes[end] & 0b1100_0000) == 0b1000_0000 {
    end -= 1;
  }
  (core::str::from_utf8(&bytes[..end]).unwrap_or(""), true)
}

/// Displays at most [`MAX_ERROR_SNIPPET_BYTES`] bytes of an interned schema symbol, appending
/// `"..."` when truncated without scanning the rest of the interned name.
struct TruncatedSym<'a>(&'a Schema, Sym);

impl fmt::Display for TruncatedSym<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let (prefix, truncated) =
      truncated_name_bytes(self.0.name_bytes(self.1), MAX_ERROR_SNIPPET_BYTES);
    f.write_str(prefix)?;
    if truncated {
      f.write_str("...")?;
    }
    Ok(())
  }
}

/// Formats a [`PackedType`] against its [`Schema`] for coercion error messages.
struct DisplayType<'a>(&'a Schema, PackedType);

impl fmt::Display for DisplayType<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let (prefix, _) =
      truncated_name_bytes(self.0.name_bytes(self.1.base()), MAX_ERROR_SNIPPET_BYTES);
    self.1.write(f, prefix)
  }
}
