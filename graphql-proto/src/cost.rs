//! Draft-execution query cost and depth estimation ([`PreparedCost`] and [`measure`]).
//!
//! Schema- and policy-dependent facts (introspection counts, resolved slicing and sized field
//! symbols, and per-field slicing summaries across concrete objects and interface implementors)
//! are computed once into an immutable, `Send + Sync` [`PreparedCost`]. [`measure`] then runs
//! after variable coercion, reading coerced integers from [`Coerced`] rather than raw request
//! input so defaulted slicing variables and schema argument defaults are accounted for identically
//! to draft §6.4.1 `CoerceArgumentValues`, with per-request work and memory bounded by the
//! operation (and, when a spread is reached, a single pass over the document).
//!
//! Each reachable fragment definition is evaluated once using an explicit stack and memoised as
//! three terms `(a, b, c)` with `cost(F, k) = a + k * b + max(k, assumed_list_size) * c`,
//! saturating at `u64::MAX`.

#[cfg(all(test, feature = "std"))]
mod tests;

use core::{
  fmt,
  num::{NonZeroU32, NonZeroU64},
  ops::{Index, IndexMut},
};

use std::{boxed::Box, vec, vec::Vec};

use derive_more::IsVariant;
use smear_compiler::schema::{
  FieldDef, PackedType, Range32, RootOperation, Schema, Sym, TypeId, TypeKind, builtin, is_reserved,
};
use smear_parser::graphql::ast::{
  Argument, ExecutableDefinition, ExecutableDocument, Field, FragmentDefinition, InputValue,
  OperationDefinition, OperationType, Selection,
};

use crate::coerce::{Coerced, Literal, LiteralKind, parse_graphql_int};

/// Maximum number of slicing-argument names a [`CostPolicy`] may configure.
///
/// Bounding the policy at six names keeps every field's precomputed slicing summary small (`<= 6`
/// entries) so [`PreparedCost::new`] and [`measure`] perform constant-bounded per-field work while
/// preserving exact interface summaries and the three-term complexity ceiling without exception.
pub const MAX_SLICING_ARGUMENTS: usize = 6;

/// Returned when [`CostPolicy::with_slicing_arguments`] receives more than
/// [`MAX_SLICING_ARGUMENTS`] slicing-argument names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TooManySlicingArguments {
  count: usize,
}

impl TooManySlicingArguments {
  /// Returns the number of slicing-argument names supplied.
  #[inline]
  pub const fn count(&self) -> usize {
    self.count
  }

  /// Returns the maximum permitted count ([`MAX_SLICING_ARGUMENTS`]).
  #[inline]
  pub const fn max(&self) -> usize {
    MAX_SLICING_ARGUMENTS
  }
}

impl fmt::Display for TooManySlicingArguments {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "slicing_arguments has {} entries, exceeding the maximum of {MAX_SLICING_ARGUMENTS}",
      self.count
    )
  }
}

impl core::error::Error for TooManySlicingArguments {}

const DEFAULT_MAX_DEPTH: NonZeroU32 = NonZeroU32::new(32).expect("32 is non-zero");
const DEFAULT_MAX_COMPLEXITY: NonZeroU64 = NonZeroU64::new(10_000).expect("10_000 is non-zero");
const DEFAULT_ASSUMED_LIST_SIZE: NonZeroU32 = NonZeroU32::new(10).expect("10 is non-zero");
const DEFAULT_INTROSPECTION: bool = true;

/// Policy governing [`measure`]: maximum depth, maximum estimated complexity, list multiplier
/// defaults, slicing arguments (at most [`MAX_SLICING_ARGUMENTS`]), sized fields, and
/// introspection admission.
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(deny_unknown_fields))]
pub struct CostPolicy {
  #[cfg_attr(feature = "serde", serde(default = "default_max_depth"))]
  max_depth: NonZeroU32,
  #[cfg_attr(feature = "serde", serde(default = "default_max_complexity"))]
  max_complexity: NonZeroU64,
  #[cfg_attr(feature = "serde", serde(default = "default_assumed_list_size"))]
  assumed_list_size: NonZeroU32,
  #[cfg_attr(
    feature = "serde",
    serde(
      default = "default_slicing_arguments",
      deserialize_with = "deserialize_slicing_arguments"
    )
  )]
  slicing_arguments: Vec<Box<str>>,
  #[cfg_attr(feature = "serde", serde(default = "default_sized_fields"))]
  sized_fields: Vec<Box<str>>,
  #[cfg_attr(feature = "serde", serde(default = "default_introspection"))]
  introspection: bool,
}

#[cfg(feature = "serde")]
fn deserialize_slicing_arguments<'de, D>(deserializer: D) -> Result<Vec<Box<str>>, D::Error>
where
  D: serde::Deserializer<'de>,
{
  struct RejectExtra;

  impl<'de> serde::de::DeserializeSeed<'de> for RejectExtra {
    type Value = ();

    fn deserialize<D>(self, _deserializer: D) -> Result<Self::Value, D::Error>
    where
      D: serde::Deserializer<'de>,
    {
      Err(serde::de::Error::custom(format_args!(
        "slicing_arguments has more than {MAX_SLICING_ARGUMENTS} entries"
      )))
    }
  }

  struct SlicingArgsVisitor;

  impl<'de> serde::de::Visitor<'de> for SlicingArgsVisitor {
    type Value = Vec<Box<str>>;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
      write!(
        f,
        "a sequence of at most {MAX_SLICING_ARGUMENTS} slicing argument names"
      )
    }

    fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
    where
      A: serde::de::SeqAccess<'de>,
    {
      let cap = seq.size_hint().unwrap_or(0).min(MAX_SLICING_ARGUMENTS);
      let mut out = Vec::with_capacity(cap);
      while out.len() < MAX_SLICING_ARGUMENTS {
        let Some(name) = seq.next_element::<Box<str>>()? else {
          return Ok(out);
        };
        out.push(name);
      }
      let _ = seq.next_element_seed(RejectExtra)?;
      Ok(out)
    }
  }

  deserializer.deserialize_seq(SlicingArgsVisitor)
}

#[inline(always)]
const fn default_max_depth() -> NonZeroU32 {
  DEFAULT_MAX_DEPTH
}

#[inline(always)]
const fn default_max_complexity() -> NonZeroU64 {
  DEFAULT_MAX_COMPLEXITY
}

#[inline(always)]
const fn default_assumed_list_size() -> NonZeroU32 {
  DEFAULT_ASSUMED_LIST_SIZE
}

fn default_slicing_arguments() -> Vec<Box<str>> {
  vec!["first".into(), "last".into(), "limit".into()]
}

fn default_sized_fields() -> Vec<Box<str>> {
  vec!["edges".into(), "nodes".into()]
}

#[inline(always)]
const fn default_introspection() -> bool {
  DEFAULT_INTROSPECTION
}

impl Default for CostPolicy {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl CostPolicy {
  /// Returns the default cost policy: depth 32, complexity 10 000, assumed list size 10, slicing
  /// arguments `["first", "last", "limit"]`, sized fields `["edges", "nodes"]`, and introspection
  /// enabled.
  pub fn new() -> Self {
    Self {
      max_depth: default_max_depth(),
      max_complexity: default_max_complexity(),
      assumed_list_size: default_assumed_list_size(),
      slicing_arguments: default_slicing_arguments(),
      sized_fields: default_sized_fields(),
      introspection: default_introspection(),
    }
  }

  /// Sets the maximum allowed selection depth.
  #[inline]
  #[must_use]
  pub fn with_max_depth(mut self, n: NonZeroU32) -> Self {
    self.max_depth = n;
    self
  }

  /// Sets the maximum allowed estimated complexity.
  #[inline]
  #[must_use]
  pub fn with_max_complexity(mut self, n: NonZeroU64) -> Self {
    self.max_complexity = n;
    self
  }

  /// Sets the assumed element count for unsliced list fields.
  #[inline]
  #[must_use]
  pub fn with_assumed_list_size(mut self, n: NonZeroU32) -> Self {
    self.assumed_list_size = n;
    self
  }

  /// Replaces the list of argument names treated as slicing arguments (when typed `Int` or `Int!`).
  ///
  /// # Errors
  ///
  /// Returns [`TooManySlicingArguments`] when `names.len() > MAX_SLICING_ARGUMENTS`.
  #[inline]
  pub fn with_slicing_arguments(
    mut self,
    names: Vec<Box<str>>,
  ) -> Result<Self, TooManySlicingArguments> {
    if names.len() > MAX_SLICING_ARGUMENTS {
      return Err(TooManySlicingArguments { count: names.len() });
    }
    self.slicing_arguments = names;
    Ok(self)
  }

  /// Replaces the list of list-field names that inherit a non-list parent's slicing multiplier.
  #[inline]
  #[must_use]
  pub fn with_sized_fields(mut self, names: Vec<Box<str>>) -> Self {
    self.sized_fields = names;
    self
  }

  /// Controls whether introspection fields (`__schema` and `__type`) are permitted.
  #[inline]
  #[must_use]
  pub fn with_introspection(mut self, on: bool) -> Self {
    self.introspection = on;
    self
  }

  /// Returns the maximum allowed selection depth.
  #[inline]
  pub const fn max_depth(&self) -> NonZeroU32 {
    self.max_depth
  }

  /// Returns the maximum allowed estimated complexity.
  #[inline]
  pub const fn max_complexity(&self) -> NonZeroU64 {
    self.max_complexity
  }

  /// Returns the assumed element count for unsliced list fields.
  #[inline]
  pub const fn assumed_list_size(&self) -> NonZeroU32 {
    self.assumed_list_size
  }

  /// Returns the configured slicing argument names.
  #[inline]
  pub fn slicing_arguments(&self) -> &[Box<str>] {
    &self.slicing_arguments
  }

  /// Returns the configured sized list-field names.
  #[inline]
  pub fn sized_fields(&self) -> &[Box<str>] {
    &self.sized_fields
  }

  /// Returns whether introspection fields (`__schema` and `__type`) are allowed.
  #[inline]
  pub const fn introspection(&self) -> bool {
    self.introspection
  }
}

/// Precomputed schema counts used to cost introspection list fields (`__Schema.types`,
/// `__Schema.directives`, `__Directive.locations`, and the six per-type/per-field maxima).
///
/// Folded into [`PreparedCost`] when preparing a `(Schema, CostPolicy)` pair for [`measure`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IntrospectionSizes {
  types: u64,
  directives: u64,
  locations: u64,
  fields: u64,
  args: u64,
  input_fields: u64,
  enum_values: u64,
  interfaces: u64,
  possible_types: u64,
}

impl IntrospectionSizes {
  /// Computes the type count, directive count, and introspection list maxima for `schema`.
  pub fn of(schema: &Schema) -> Self {
    let types = schema.types().len() as u64;
    let directives = schema.directives().len() as u64;
    let mut max_locations = 0u64;
    let mut max_fields = 0u64;
    let mut max_args = 0u64;
    let mut max_input_fields = 0u64;
    let mut max_enum_values = 0u64;
    let mut max_interfaces = 0u64;
    let mut max_possible_types = 0u64;

    for (idx, def) in schema.types().iter().enumerate() {
      let id = TypeId::new(idx as u32);
      match def.kind() {
        TypeKind::Object | TypeKind::Interface => {
          let mut field_count = 0u64;
          for field in schema.fields_of(id) {
            if !is_reserved(schema.name_bytes(field.name())) {
              field_count += 1;
              let arg_count = schema.inputs(field.args()).len() as u64;
              if arg_count > max_args {
                max_args = arg_count;
              }
            }
          }
          if field_count > max_fields {
            max_fields = field_count;
          }
          let iface_count = schema.interfaces_of(id).len() as u64;
          if iface_count > max_interfaces {
            max_interfaces = iface_count;
          }
          if def.kind() == TypeKind::Interface {
            let possible = schema
              .possible_objects(id)
              .map(|words| {
                words
                  .iter()
                  .map(|word| u64::from(word.count_ones()))
                  .sum::<u64>()
              })
              .unwrap_or(0);
            if possible > max_possible_types {
              max_possible_types = possible;
            }
          }
        }
        TypeKind::Union => {
          let possible = schema.members_of(id).len() as u64;
          if possible > max_possible_types {
            max_possible_types = possible;
          }
        }
        TypeKind::InputObject => {
          let input_count = schema.input_fields_of(id).len() as u64;
          if input_count > max_input_fields {
            max_input_fields = input_count;
          }
        }
        TypeKind::Enum => {
          let enum_count = schema.enum_values_of(id).len() as u64;
          if enum_count > max_enum_values {
            max_enum_values = enum_count;
          }
        }
        TypeKind::Scalar => {}
      }
    }

    for directive in schema.directives() {
      let arg_count = schema.inputs(directive.args()).len() as u64;
      if arg_count > max_args {
        max_args = arg_count;
      }
      let loc_count = u64::from(directive.locations().bits().count_ones());
      if loc_count > max_locations {
        max_locations = loc_count;
      }
    }

    Self {
      types,
      directives,
      locations: max_locations,
      fields: max_fields,
      args: max_args,
      input_fields: max_input_fields,
      enum_values: max_enum_values,
      interfaces: max_interfaces,
      possible_types: max_possible_types,
    }
  }

  /// Returns the number of types returned by `__Schema.types`.
  #[inline]
  pub const fn types(&self) -> u64 {
    self.types
  }

  /// Returns the number of directives returned by `__Schema.directives`.
  #[inline]
  pub const fn directives(&self) -> u64 {
    self.directives
  }

  /// Returns the largest location count across directive definitions (`__Directive.locations`).
  #[inline]
  pub const fn locations(&self) -> u64 {
    self.locations
  }

  /// Returns the largest non-reserved field count across object and interface types.
  #[inline]
  pub const fn fields(&self) -> u64 {
    self.fields
  }

  /// Returns the largest argument count across fields and directives.
  #[inline]
  pub const fn args(&self) -> u64 {
    self.args
  }

  /// Returns the largest input-field count across input object types.
  #[inline]
  pub const fn input_fields(&self) -> u64 {
    self.input_fields
  }

  /// Returns the largest enum-value count across enum types.
  #[inline]
  pub const fn enum_values(&self) -> u64 {
    self.enum_values
  }

  /// Returns the largest implemented-interface count across object and interface types.
  #[inline]
  pub const fn interfaces(&self) -> u64 {
    self.interfaces
  }

  /// Returns the largest possible-type count across union and interface types.
  #[inline]
  pub const fn possible_types(&self) -> u64 {
    self.possible_types
  }
}

/// Measured depth and estimated complexity of an accepted operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Shape {
  depth: u32,
  complexity: u64,
}

impl Shape {
  /// Returns the maximum selection depth reached by the operation.
  #[inline]
  pub const fn depth(&self) -> u32 {
    self.depth
  }

  /// Returns the estimated complexity of the operation.
  #[inline]
  pub const fn complexity(&self) -> u64 {
    self.complexity
  }
}

/// Why [`measure`] refused an operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum CostRefusal {
  /// Estimated complexity exceeded [`CostPolicy::max_complexity`].
  Complexity {
    /// The estimated complexity (saturated at `u64::MAX`).
    estimated: u64,
    /// The policy's ceiling.
    max: u64,
  },
  /// Selection depth exceeded [`CostPolicy::max_depth`].
  Depth {
    /// The measured selection depth.
    depth: u32,
    /// The policy's ceiling.
    max: u32,
  },
  /// The operation selected `__schema` or `__type` while [`CostPolicy::introspection`] is `false`.
  IntrospectionDisabled,
}

impl fmt::Display for CostRefusal {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match *self {
      Self::Complexity { estimated, max } => {
        write!(f, "estimated complexity {estimated} exceeds {max}")
      }
      Self::Depth { depth, max } => write!(f, "depth {depth} exceeds {max}"),
      Self::IntrospectionDisabled => f.write_str("introspection is disabled"),
    }
  }
}

impl core::error::Error for CostRefusal {}

/// Fixed power-of-two chunk size for segmented per-field tables in [`PreparedCost`] and its
/// preparation scratch buffers.
///
/// Keeping every individual allocation at most `CHUNK_LEN * size_of::<T>()` bytes prevents a
/// contiguous `Vec` from doubling past `isize::MAX` on 32-bit targets for wide preparation
/// structs while keeping indexed reads `O(1)` via two bit operations.
const CHUNK_SHIFT: u32 = 10;
const CHUNK_LEN: usize = 1 << CHUNK_SHIFT;
const CHUNK_MASK: usize = CHUNK_LEN - 1;

/// Growable segmented vector backed by fixed-size chunks of [`CHUNK_LEN`] elements.
struct ChunkedVec<T> {
  chunks: Vec<Vec<T>>,
  len: usize,
}

impl<T> ChunkedVec<T> {
  #[inline]
  const fn new() -> Self {
    Self {
      chunks: Vec::new(),
      len: 0,
    }
  }

  #[inline]
  const fn len(&self) -> usize {
    self.len
  }

  #[inline]
  const fn is_empty(&self) -> bool {
    self.len == 0
  }

  #[inline]
  fn clear(&mut self) {
    let used = self.len.div_ceil(CHUNK_LEN);
    for chunk in &mut self.chunks[..used] {
      chunk.clear();
    }
    self.len = 0;
  }

  #[inline]
  fn push(&mut self, value: T) {
    let chunk_idx = self.len >> CHUNK_SHIFT;
    if chunk_idx == self.chunks.len() {
      let cap = if chunk_idx == 0 { 0 } else { CHUNK_LEN };
      self.chunks.push(Vec::with_capacity(cap));
    }
    let chunk = &mut self.chunks[chunk_idx];
    if chunk.len() == chunk.capacity() && chunk.capacity() < CHUNK_LEN {
      let next_cap = if chunk.capacity() == 0 {
        4
      } else {
        (chunk.capacity() * 2).min(CHUNK_LEN)
      };
      chunk.reserve_exact(next_cap - chunk.len());
    }
    chunk.push(value);
    self.len += 1;
  }

  #[inline]
  fn last_mut(&mut self) -> Option<&mut T> {
    if self.len == 0 {
      return None;
    }
    let idx = self.len - 1;
    Some(&mut self.chunks[idx >> CHUNK_SHIFT][idx & CHUNK_MASK])
  }

  #[inline]
  fn pop(&mut self) -> Option<T> {
    if self.len == 0 {
      return None;
    }
    self.len -= 1;
    self.chunks[self.len >> CHUNK_SHIFT].pop()
  }

  #[inline]
  fn iter(&self) -> impl Iterator<Item = &T> {
    let used = self.len.div_ceil(CHUNK_LEN);
    self.chunks[..used].iter().flat_map(|chunk| chunk.iter())
  }

  #[inline]
  fn into_elements(self) -> impl Iterator<Item = T> {
    let used = self.len.div_ceil(CHUNK_LEN);
    self.chunks.into_iter().take(used).flat_map(Vec::into_iter)
  }
}

impl<T> Index<usize> for ChunkedVec<T> {
  type Output = T;

  #[inline]
  fn index(&self, index: usize) -> &Self::Output {
    &self.chunks[index >> CHUNK_SHIFT][index & CHUNK_MASK]
  }
}

impl<T> IndexMut<usize> for ChunkedVec<T> {
  #[inline]
  fn index_mut(&mut self, index: usize) -> &mut Self::Output {
    &mut self.chunks[index >> CHUNK_SHIFT][index & CHUNK_MASK]
  }
}

/// Immutable segmented slice produced from a [`ChunkedVec`], retaining `O(1)` indexed lookup.
#[derive(Debug, Clone)]
struct ChunkedSlice<T> {
  chunks: Box<[Box<[T]>]>,
  len: usize,
}

impl<T> ChunkedSlice<T> {
  #[inline]
  fn empty() -> Self {
    Self {
      chunks: Box::new([]),
      len: 0,
    }
  }

  fn from_chunked_vec(vec: ChunkedVec<T>) -> Self {
    let len = vec.len;
    let used = len.div_ceil(CHUNK_LEN);
    let chunks: Vec<Box<[T]>> = vec
      .chunks
      .into_iter()
      .take(used)
      .map(Vec::into_boxed_slice)
      .collect();
    Self {
      chunks: chunks.into_boxed_slice(),
      len,
    }
  }

  #[inline]
  fn get(&self, index: usize) -> Option<&T> {
    if index >= self.len {
      return None;
    }
    self
      .chunks
      .get(index >> CHUNK_SHIFT)?
      .get(index & CHUNK_MASK)
  }
}

impl<T> Index<usize> for ChunkedSlice<T> {
  type Output = T;

  #[inline]
  fn index(&self, index: usize) -> &Self::Output {
    &self.chunks[index >> CHUNK_SHIFT][index & CHUNK_MASK]
  }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct FieldKey {
  ty: TypeId,
  field: Sym,
}

/// Resolution of a schema argument's `DefaultValue` for a slicing argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum DefaultSlicing {
  None,
  Int(u64),
  ExplicitNull,
}

impl DefaultSlicing {
  #[inline]
  const fn effective_value(self, assumed: u64) -> Option<u64> {
    match self {
      Self::None => None,
      Self::Int(v) => Some(v),
      Self::ExplicitNull => Some(assumed),
    }
  }
}

#[derive(Debug, Clone, Copy)]
struct ConcreteSlicingArg {
  sym: Sym,
  default: DefaultSlicing,
}

#[derive(Debug, Clone)]
struct PreparedConcreteField {
  /// Declared `Int`/`Int!` slicing arguments on this concrete field, sorted by `sym`.
  args: Box<[ConcreteSlicingArg]>,
  /// Indices into `args` whose defaults yield a multiplier (`Int` or `ExplicitNull`), sorted in
  /// descending order of effective default value.
  default_order: Box<[u32]>,
}

#[derive(Debug, Clone, Copy)]
struct IfaceArgSummary {
  sym: Sym,
  max_default: Option<u64>,
}

#[derive(Debug, Clone)]
struct PreparedIfaceField {
  /// Interface-declared `Int`/`Int!` slicing arguments (at most [`MAX_SLICING_ARGUMENTS`]), sorted
  /// by `sym`.
  iface_args: Box<[IfaceArgSummary]>,
  /// Indices into `iface_args` with `max_default.is_some()`, sorted in descending order of
  /// `max_default`.
  default_order: Box<[u32]>,
  impl_only_max_default: Option<u64>,
  /// True iff some implementor declares at least one slicing argument and has no integer default,
  /// so omitting all slicing arguments yields `assumed_list_size` (`A`) on that implementor.
  always_gives_a: bool,
  /// True iff some implementor declares no slicing arguments at all, so sized fields inherit `k`
  /// on that implementor.
  always_inherits_k: bool,
}

impl PreparedIfaceField {
  #[inline]
  fn is_trivial(&self) -> bool {
    self.iface_args.is_empty()
      && self.impl_only_max_default.is_none()
      && !self.always_gives_a
      && self.always_inherits_k
  }
}

/// Immutable, `Send + Sync` cost plan prepared once per `(Schema, CostPolicy)` pair and shared
/// across requests in [`measure`].
///
/// Folds in [`IntrospectionSizes`], resolves the policy's slicing-argument and sized-field names
/// to schema symbols, and precomputes exact slicing summaries for concrete object fields and
/// interface fields so every call to [`measure`] performs work and allocation bounded by the
/// request's operation (and, when a spread is reached, a single pass over the request's document).
///
/// # Preconditions
///
/// A [`PreparedCost`] must only be passed to [`measure`] together with the [`Schema`] and
/// [`CostPolicy`] it was built from. Measuring with a [`Schema`] or [`CostPolicy`] other than the
/// ones it was built from is a logic error; the result is unspecified, though memory-safe.
#[derive(Debug, Clone)]
pub struct PreparedCost {
  policy: CostPolicy,
  introspection_sizes: IntrospectionSizes,
  introspection_lists: Box<[(FieldKey, u64)]>,
  /// `Sym`-indexed membership bitset for [`CostPolicy::sized_fields`] (`O(1)` lookup, linear
  /// build without comparison sorting).
  sized_bits: Box<[u64]>,
  /// Starting offset into `field_slots` for each `TypeId` (`u32::MAX` for non-composite types).
  type_field_offsets: Box<[u32]>,
  /// One slot per composite field in `schema`: index into `concrete_fields` (objects) or
  /// `iface_fields` (interfaces), or `u32::MAX` when absent/trivial.
  field_slots: Box<[u32]>,
  concrete_fields: ChunkedSlice<PreparedConcreteField>,
  iface_fields: ChunkedSlice<PreparedIfaceField>,
}

const _: () = {
  const fn assert_send_sync<T: Send + Sync>() {}
  assert_send_sync::<PreparedCost>();
  assert!(CHUNK_LEN.is_power_of_two());
  assert!(CHUNK_LEN * core::mem::size_of::<IfaceFieldBuilder>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<IfaceFieldAcc>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<PreparedIfaceField>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<PreparedConcreteField>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<RadixNode<'static, &'static str>>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<MemoState>() <= 1024 * 1024);
  assert!(CHUNK_LEN * core::mem::size_of::<Frame<'static, &'static str>>() <= 1024 * 1024);
};

impl PreparedCost {
  /// Prepares introspection counts, resolved policy symbols, and exact field slicing summaries for
  /// `(schema, policy)`.
  ///
  /// Because [`CostPolicy`] admits at most [`MAX_SLICING_ARGUMENTS`] (6) slicing-argument names,
  /// each prepared field summary holds at most six argument slots and is indexed directly by
  /// `(TypeId, field_ordinal)` for `O(1)` lookup in [`measure`].
  pub fn new(schema: &Schema, policy: CostPolicy) -> Self {
    let introspection_sizes = IntrospectionSizes::of(schema);
    let introspection_lists = prepare_introspection_lists(schema, &introspection_sizes);
    let assumed = u64::from(policy.assumed_list_size.get());

    let mut sized_bits: Vec<u64> = Vec::new();
    let word_count = (schema.symbol_count() as usize).div_ceil(64);
    for name in &policy.sized_fields {
      if let Some(sym) = schema.sym(name.as_bytes()) {
        if sized_bits.is_empty() {
          sized_bits.resize(word_count, 0);
        }
        let idx = sym.get() as usize;
        sized_bits[idx / 64] |= 1u64 << (idx % 64);
      }
    }
    let sized_bits = sized_bits.into_boxed_slice();

    let mut slicing_syms: Vec<Sym> = policy
      .slicing_arguments
      .iter()
      .filter_map(|name| schema.sym(name.as_bytes()))
      .collect();
    slicing_syms.sort_unstable();
    slicing_syms.dedup();
    debug_assert!(slicing_syms.len() <= MAX_SLICING_ARGUMENTS);

    let int_sym = schema.sym(b"Int");
    if slicing_syms.is_empty() || int_sym.is_none() {
      return Self {
        policy,
        introspection_sizes,
        introspection_lists,
        sized_bits,
        type_field_offsets: Box::new([]),
        field_slots: Box::new([]),
        concrete_fields: ChunkedSlice::empty(),
        iface_fields: ChunkedSlice::empty(),
      };
    }

    let mut type_field_offsets = vec![u32::MAX; schema.types().len()];
    let mut total_fields = 0usize;
    for (idx, def) in schema.types().iter().enumerate() {
      if def.kind().is_composite() {
        type_field_offsets[idx] = total_fields as u32;
        total_fields += schema.fields_of(TypeId::new(idx as u32)).len();
      }
    }
    let mut field_slots = vec![u32::MAX; total_fields];

    let prep = PrepareSlicing {
      schema,
      slicing_syms: &slicing_syms,
      int_sym,
      assumed,
    };
    let concrete = prepare_concrete_fields(prep, &type_field_offsets, &mut field_slots);
    let iface_fields =
      prepare_interface_fields(prep, &concrete, &type_field_offsets, &mut field_slots);

    Self {
      policy,
      introspection_sizes,
      introspection_lists,
      sized_bits,
      type_field_offsets: type_field_offsets.into_boxed_slice(),
      field_slots: field_slots.into_boxed_slice(),
      concrete_fields: concrete.fields,
      iface_fields,
    }
  }

  /// Returns the [`CostPolicy`] this plan was prepared with.
  #[inline]
  pub const fn policy(&self) -> &CostPolicy {
    &self.policy
  }

  /// Returns the [`IntrospectionSizes`] computed for the schema this plan was prepared from.
  #[inline]
  pub const fn introspection_sizes(&self) -> &IntrospectionSizes {
    &self.introspection_sizes
  }

  #[inline]
  fn is_sized_field(&self, field_sym: Sym) -> bool {
    let idx = field_sym.get() as usize;
    let Some(&word) = self.sized_bits.get(idx / 64) else {
      return false;
    };
    ((word >> (idx % 64)) & 1) != 0
  }

  #[inline]
  fn introspection_list_size(&self, ty: TypeId, field: Sym) -> Option<u64> {
    let key = FieldKey { ty, field };
    self
      .introspection_lists
      .binary_search_by_key(&key, |(k, _)| *k)
      .ok()
      .map(|idx| self.introspection_lists[idx].1)
  }

  #[inline]
  fn field_slot(&self, ty: TypeId, field_ord: usize) -> Option<usize> {
    let base = *self.type_field_offsets.get(ty.get() as usize)?;
    if base == u32::MAX {
      return None;
    }
    let idx = (base as usize).checked_add(field_ord)?;
    let slot = *self.field_slots.get(idx)?;
    (slot != u32::MAX).then_some(slot as usize)
  }

  #[inline]
  fn concrete_field(&self, ty: TypeId, field_ord: usize) -> Option<&PreparedConcreteField> {
    let idx = self.field_slot(ty, field_ord)?;
    self.concrete_fields.get(idx)
  }

  #[inline]
  fn iface_field(&self, ty: TypeId, field_ord: usize) -> Option<&PreparedIfaceField> {
    let idx = self.field_slot(ty, field_ord)?;
    self.iface_fields.get(idx)
  }
}

fn prepare_introspection_lists(
  schema: &Schema,
  sizes: &IntrospectionSizes,
) -> Box<[(FieldKey, u64)]> {
  let specs: [(&[u8], &[u8], u64); 10] = [
    (b"__Schema", b"types", sizes.types),
    (b"__Schema", b"directives", sizes.directives),
    (b"__Type", b"fields", sizes.fields),
    (b"__Type", b"interfaces", sizes.interfaces),
    (b"__Type", b"possibleTypes", sizes.possible_types),
    (b"__Type", b"enumValues", sizes.enum_values),
    (b"__Type", b"inputFields", sizes.input_fields),
    (b"__Field", b"args", sizes.args),
    (b"__Directive", b"args", sizes.args),
    (b"__Directive", b"locations", sizes.locations),
  ];
  let mut entries: Vec<(FieldKey, u64)> = Vec::with_capacity(specs.len());
  for (parent_bytes, field_bytes, size) in specs {
    if let Some((ty, _)) = schema.type_by_name(parent_bytes)
      && let Some(field) = schema.sym(field_bytes)
    {
      entries.push((FieldKey { ty, field }, size));
    }
  }
  entries.sort_unstable_by_key(|(key, _)| *key);
  entries.into_boxed_slice()
}

#[derive(Clone, Copy)]
struct PrepareSlicing<'a> {
  schema: &'a Schema,
  slicing_syms: &'a [Sym],
  int_sym: Option<Sym>,
  assumed: u64,
}

impl PrepareSlicing<'_> {
  #[inline]
  fn is_int_type(self, ty: PackedType) -> bool {
    let nullable = ty.nullable();
    nullable.depth() == 0 && Some(nullable.base()) == self.int_sym
  }
}

struct ConcretePrep {
  fields: ChunkedSlice<PreparedConcreteField>,
  syms: ChunkedVec<Sym>,
  obj_ranges: Vec<(usize, usize)>,
}

fn prepare_concrete_fields(
  prep: PrepareSlicing<'_>,
  type_field_offsets: &[u32],
  field_slots: &mut [u32],
) -> ConcretePrep {
  let schema = prep.schema;
  let mut fields: ChunkedVec<PreparedConcreteField> = ChunkedVec::new();
  let mut syms: ChunkedVec<Sym> = ChunkedVec::new();
  let mut obj_ranges: Vec<(usize, usize)> = vec![(0, 0); schema.types().len()];

  for &obj_id in schema.object_types() {
    let obj_idx = obj_id.get() as usize;
    let base = type_field_offsets[obj_idx] as usize;
    let range_start = fields.len();

    for (field_ord, field_def) in schema.fields_of(obj_id).iter().enumerate() {
      if is_reserved(schema.name_bytes(field_def.name())) {
        continue;
      }
      let field_ty = field_def.ty();
      if list_depth(field_ty) == 0 && !schema.type_def(field_ty.base_id()).kind().is_composite() {
        continue;
      }

      let args_range = field_def.args();
      let declared = schema.inputs(args_range);
      if declared.is_empty() {
        continue;
      }

      let mut args: Vec<ConcreteSlicingArg> = Vec::new();
      for (at, arg_def) in declared.iter().enumerate() {
        if prep.slicing_syms.binary_search(&arg_def.name()).is_err()
          || !prep.is_int_type(arg_def.ty())
        {
          continue;
        }
        args.push(ConcreteSlicingArg {
          sym: arg_def.name(),
          default: default_slicing_value(schema, args_range, at),
        });
      }
      if args.is_empty() {
        continue;
      }

      args.sort_unstable_by_key(|arg| arg.sym);

      let mut default_order: Vec<u32> = Vec::new();
      for (idx, arg) in args.iter().enumerate() {
        if !matches!(arg.default, DefaultSlicing::None) {
          default_order.push(idx as u32);
        }
      }
      default_order.sort_unstable_by(|&a, &b| {
        args[b as usize]
          .default
          .effective_value(prep.assumed)
          .cmp(&args[a as usize].default.effective_value(prep.assumed))
      });

      let c_idx = fields.len() as u32;
      fields.push(PreparedConcreteField {
        args: args.into_boxed_slice(),
        default_order: default_order.into_boxed_slice(),
      });
      syms.push(field_def.name());
      field_slots[base + field_ord] = c_idx;
    }

    obj_ranges[obj_idx] = (range_start, fields.len());
  }

  ConcretePrep {
    fields: ChunkedSlice::from_chunked_vec(fields),
    syms,
    obj_ranges,
  }
}

#[derive(Clone, Copy)]
struct IfaceFieldAcc {
  iface_max_defaults: [Option<u64>; MAX_SLICING_ARGUMENTS],
  impl_only_max_default: Option<u64>,
  always_gives_a: bool,
  always_inherits_k: bool,
}

impl IfaceFieldAcc {
  #[inline]
  const fn new() -> Self {
    Self {
      iface_max_defaults: [None; MAX_SLICING_ARGUMENTS],
      impl_only_max_default: None,
      always_gives_a: false,
      always_inherits_k: false,
    }
  }

  fn record_folded(
    &mut self,
    k: usize,
    iface_has_int_default: bool,
    impl_only_has_int_default: bool,
    impl_only_has_any_arg: bool,
  ) {
    if impl_only_has_int_default || iface_has_int_default {
      return;
    }
    if k > 0 || impl_only_has_any_arg {
      self.always_gives_a = true;
    } else {
      self.always_inherits_k = true;
    }
  }

  /// Folds one concrete implementor's precomputed slicing arguments (`<= MAX_SLICING_ARGUMENTS`)
  /// into this interface field accumulator without re-scanning `schema.inputs(...)`.
  fn fold_concrete(
    &mut self,
    prep: PrepareSlicing<'_>,
    concrete: &PreparedConcreteField,
    slots_mask: u8,
  ) {
    let k = slots_mask.count_ones() as usize;
    let mut iface_has_int_default = false;
    let mut impl_only_has_int_default = false;
    let mut impl_only_has_any_arg = false;

    for arg in &concrete.args {
      let Ok(slot) = prep.slicing_syms.binary_search(&arg.sym) else {
        continue;
      };
      let bit = 1u8 << slot;
      if (slots_mask & bit) != 0 {
        let iface_idx = (slots_mask & (bit - 1)).count_ones() as usize;
        match arg.default {
          DefaultSlicing::None => {}
          DefaultSlicing::Int(v) => {
            self.iface_max_defaults[iface_idx] =
              max_opt(self.iface_max_defaults[iface_idx], Some(v));
            iface_has_int_default = true;
          }
          DefaultSlicing::ExplicitNull => {
            self.iface_max_defaults[iface_idx] =
              max_opt(self.iface_max_defaults[iface_idx], Some(prep.assumed));
          }
        }
      } else {
        impl_only_has_any_arg = true;
        match arg.default {
          DefaultSlicing::None => {}
          DefaultSlicing::Int(v) => {
            self.impl_only_max_default = max_opt(self.impl_only_max_default, Some(v));
            impl_only_has_int_default = true;
          }
          DefaultSlicing::ExplicitNull => {
            self.impl_only_max_default = max_opt(self.impl_only_max_default, Some(prep.assumed));
          }
        }
      }
    }

    self.record_folded(
      k,
      iface_has_int_default,
      impl_only_has_int_default,
      impl_only_has_any_arg,
    );
  }

  /// Folds an interface's own field definition when the interface has no concrete implementors.
  fn fold_unimplemented_iface_field(
    &mut self,
    prep: PrepareSlicing<'_>,
    field_def: &FieldDef,
    slots_mask: u8,
  ) {
    let schema = prep.schema;
    let k = slots_mask.count_ones() as usize;
    let args_range = field_def.args();
    let mut iface_has_int_default = false;

    for (at, arg_def) in schema.inputs(args_range).iter().enumerate() {
      let Ok(slot) = prep.slicing_syms.binary_search(&arg_def.name()) else {
        continue;
      };
      if !prep.is_int_type(arg_def.ty()) {
        continue;
      }
      let bit = 1u8 << slot;
      if (slots_mask & bit) != 0 {
        let iface_idx = (slots_mask & (bit - 1)).count_ones() as usize;
        match default_slicing_value(schema, args_range, at) {
          DefaultSlicing::None => {}
          DefaultSlicing::Int(v) => {
            self.iface_max_defaults[iface_idx] =
              max_opt(self.iface_max_defaults[iface_idx], Some(v));
            iface_has_int_default = true;
          }
          DefaultSlicing::ExplicitNull => {
            self.iface_max_defaults[iface_idx] =
              max_opt(self.iface_max_defaults[iface_idx], Some(prep.assumed));
          }
        }
      }
    }

    self.record_folded(k, iface_has_int_default, false, false);
  }

  fn merge_from(&mut self, other: &Self) {
    for (dst, &src) in self
      .iface_max_defaults
      .iter_mut()
      .zip(other.iface_max_defaults.iter())
    {
      *dst = max_opt(*dst, src);
    }
    self.impl_only_max_default = max_opt(self.impl_only_max_default, other.impl_only_max_default);
    self.always_gives_a |= other.always_gives_a;
    self.always_inherits_k |= other.always_inherits_k;
  }
}

struct IfaceFieldBuilder {
  ty: TypeId,
  field_ord: usize,
  field_sym: Sym,
  slots_mask: u8,
  acc: IfaceFieldAcc,
}

fn finish_iface_field(
  prep: PrepareSlicing<'_>,
  slots_mask: u8,
  acc: &IfaceFieldAcc,
) -> PreparedIfaceField {
  let k = slots_mask.count_ones() as usize;
  let mut iface_args: Vec<IfaceArgSummary> = Vec::with_capacity(k);
  let mut rem = slots_mask;
  let mut idx = 0usize;
  while rem != 0 {
    let slot = rem.trailing_zeros() as usize;
    rem &= rem - 1;
    iface_args.push(IfaceArgSummary {
      sym: prep.slicing_syms[slot],
      max_default: acc.iface_max_defaults[idx],
    });
    idx += 1;
  }

  let mut default_order: Vec<u32> = iface_args
    .iter()
    .enumerate()
    .filter_map(|(i, arg)| arg.max_default.is_some().then_some(i as u32))
    .collect();
  default_order.sort_unstable_by(|&a, &b| {
    iface_args[b as usize]
      .max_default
      .cmp(&iface_args[a as usize].max_default)
  });

  PreparedIfaceField {
    iface_args: iface_args.into_boxed_slice(),
    default_order: default_order.into_boxed_slice(),
    impl_only_max_default: acc.impl_only_max_default,
    always_gives_a: acc.always_gives_a,
    always_inherits_k: acc.always_inherits_k,
  }
}

/// Partitions implementing concrete objects into exact groups sharing identical
/// `schema.interfaces_of(obj_id)` slices in strict `O(|types| + sum |interfaces_of(obj)|)` time.
fn partition_object_groups(schema: &Schema) -> Vec<Vec<TypeId>> {
  let mut initial: Vec<TypeId> = Vec::new();
  for &obj_id in schema.object_types() {
    if !schema.interfaces_of(obj_id).is_empty() {
      initial.push(obj_id);
    }
  }
  if initial.is_empty() {
    return Vec::new();
  }

  let mut groups: Vec<Vec<TypeId>> = Vec::new();
  if initial.len() == 1 {
    groups.push(initial);
    return groups;
  }

  let mut work: Vec<(usize, Vec<TypeId>)> = vec![(0, initial)];
  let mut bucket_head: Vec<u32> = vec![u32::MAX; schema.types().len()];
  let mut next_in_bucket: Vec<u32> = Vec::new();
  let mut touched_keys: Vec<usize> = Vec::new();
  let mut finished_here: Vec<TypeId> = Vec::new();

  while let Some((depth, objs)) = work.pop() {
    finished_here.clear();
    touched_keys.clear();
    next_in_bucket.clear();
    next_in_bucket.resize(objs.len(), u32::MAX);

    for (pos, &obj_id) in objs.iter().enumerate() {
      let ifaces = schema.interfaces_of(obj_id);
      if depth == ifaces.len() {
        finished_here.push(obj_id);
      } else {
        let key = ifaces[depth].get() as usize;
        let prev = bucket_head[key];
        if prev == u32::MAX {
          touched_keys.push(key);
        }
        next_in_bucket[pos] = prev;
        bucket_head[key] = pos as u32;
      }
    }

    if !finished_here.is_empty() {
      groups.push(core::mem::take(&mut finished_here));
    }

    for &key in &touched_keys {
      let mut sub: Vec<TypeId> = Vec::new();
      let mut cur = bucket_head[key];
      bucket_head[key] = u32::MAX;
      while cur != u32::MAX {
        sub.push(objs[cur as usize]);
        cur = next_in_bucket[cur as usize];
      }
      if sub.len() == 1 {
        groups.push(sub);
      } else {
        work.push((depth + 1, sub));
      }
    }
  }

  groups
}

fn prepare_interface_fields(
  prep: PrepareSlicing<'_>,
  concrete: &ConcretePrep,
  type_field_offsets: &[u32],
  field_slots: &mut [u32],
) -> ChunkedSlice<PreparedIfaceField> {
  let schema = prep.schema;
  // Group concrete objects by their sorted transitive interface closure in linear time first so
  // unimplemented interfaces are folded directly on the stack without allocating builders.
  let obj_groups = partition_object_groups(schema);
  let mut has_impl = vec![false; schema.types().len()];
  for group_objs in &obj_groups {
    for &iface_id in schema.interfaces_of(group_objs[0]) {
      has_impl[iface_id.get() as usize] = true;
    }
  }

  let mut entries: ChunkedVec<PreparedIfaceField> = ChunkedVec::new();
  let mut builders: ChunkedVec<IfaceFieldBuilder> = ChunkedVec::new();
  let mut iface_ranges: Vec<(usize, usize)> = vec![(0, 0); schema.types().len()];

  for (idx, def) in schema.types().iter().enumerate() {
    if def.kind() != TypeKind::Interface {
      continue;
    }
    let iface_id = TypeId::new(idx as u32);
    let base = type_field_offsets[idx] as usize;
    let implemented = has_impl[idx];
    let range_start = builders.len();
    for (field_ord, field_def) in schema.fields_of(iface_id).iter().enumerate() {
      if is_reserved(schema.name_bytes(field_def.name())) {
        continue;
      }
      let field_ty = field_def.ty();
      if list_depth(field_ty) == 0 && !schema.type_def(field_ty.base_id()).kind().is_composite() {
        continue;
      }

      let mut slots_mask = 0u8;
      for arg_def in schema.inputs(field_def.args()) {
        if let Ok(slot) = prep.slicing_syms.binary_search(&arg_def.name())
          && prep.is_int_type(arg_def.ty())
        {
          slots_mask |= 1u8 << slot;
        }
      }

      if !implemented {
        let mut acc = IfaceFieldAcc::new();
        acc.fold_unimplemented_iface_field(prep, field_def, slots_mask);
        let prepared = finish_iface_field(prep, slots_mask, &acc);
        if !prepared.is_trivial() {
          let iface_idx = entries.len() as u32;
          entries.push(prepared);
          field_slots[base + field_ord] = iface_idx;
        }
        continue;
      }

      builders.push(IfaceFieldBuilder {
        ty: iface_id,
        field_ord,
        field_sym: field_def.name(),
        slots_mask,
        acc: IfaceFieldAcc::new(),
      });
    }
    iface_ranges[idx] = (range_start, builders.len());
  }

  if builders.is_empty() {
    return ChunkedSlice::from_chunked_vec(entries);
  }

  // Fold each shared implementor group once per distinct `(field_sym, slots_mask)` run using
  // `O(1)` symbol-indexed lookup into `concrete.fields` rather than binary searching.
  let sym_count = schema.symbol_count() as usize;
  let mut sym_concrete: Vec<u32> = vec![u32::MAX; sym_count];
  let mut sym_builder_head: Vec<u32> = vec![u32::MAX; sym_count];
  let mut builder_ids: ChunkedVec<usize> = ChunkedVec::new();
  let mut builder_next: ChunkedVec<u32> = ChunkedVec::new();
  let mut touched_syms: ChunkedVec<Sym> = ChunkedVec::new();
  let mut mask_head: [u32; 1 << MAX_SLICING_ARGUMENTS] = [u32::MAX; 1 << MAX_SLICING_ARGUMENTS];
  let mut touched_masks: [u8; 1 << MAX_SLICING_ARGUMENTS] = [0; 1 << MAX_SLICING_ARGUMENTS];
  let mut runs: ChunkedVec<(Sym, u8, usize, usize)> = ChunkedVec::new();
  let mut run_builders: ChunkedVec<usize> = ChunkedVec::new();
  let mut run_accs: ChunkedVec<IfaceFieldAcc> = ChunkedVec::new();

  for group_objs in obj_groups {
    let ifaces = schema.interfaces_of(group_objs[0]);
    touched_syms.clear();
    builder_ids.clear();
    builder_next.clear();

    for &iface_id in ifaces {
      let (start, end) = iface_ranges[iface_id.get() as usize];
      for b_idx in start..end {
        let sym = builders[b_idx].field_sym;
        let sym_i = sym.get() as usize;
        let entry_pos = builder_ids.len() as u32;
        builder_ids.push(b_idx);
        let prev = sym_builder_head[sym_i];
        if prev == u32::MAX {
          touched_syms.push(sym);
        }
        builder_next.push(prev);
        sym_builder_head[sym_i] = entry_pos;
      }
    }

    if touched_syms.is_empty() {
      continue;
    }

    runs.clear();
    run_builders.clear();
    run_accs.clear();

    for &sym in touched_syms.iter() {
      let sym_i = sym.get() as usize;
      let mut cur = sym_builder_head[sym_i];
      sym_builder_head[sym_i] = u32::MAX;

      let mut touched_mask_len = 0usize;
      while cur != u32::MAX {
        let next = builder_next[cur as usize];
        let b_idx = builder_ids[cur as usize];
        let mask = builders[b_idx].slots_mask as usize;
        let prev = mask_head[mask];
        if prev == u32::MAX {
          touched_masks[touched_mask_len] = mask as u8;
          touched_mask_len += 1;
        }
        builder_next[cur as usize] = prev;
        mask_head[mask] = cur;
        cur = next;
      }

      for &mask in &touched_masks[..touched_mask_len] {
        let run_start = run_builders.len();
        let mut mcur = mask_head[mask as usize];
        mask_head[mask as usize] = u32::MAX;
        while mcur != u32::MAX {
          run_builders.push(builder_ids[mcur as usize]);
          mcur = builder_next[mcur as usize];
        }
        let run_end = run_builders.len();
        runs.push((sym, mask, run_start, run_end));
        run_accs.push(IfaceFieldAcc::new());
      }
    }

    for &obj_id in &group_objs {
      let (c_start, c_end) = concrete.obj_ranges[obj_id.get() as usize];
      for c_idx in c_start..c_end {
        sym_concrete[concrete.syms[c_idx].get() as usize] = c_idx as u32;
      }

      for (run_idx, &(field_sym, slots_mask, _, _)) in runs.iter().enumerate() {
        let c_slot = sym_concrete[field_sym.get() as usize];
        let acc = &mut run_accs[run_idx];
        if c_slot != u32::MAX {
          acc.fold_concrete(prep, &concrete.fields[c_slot as usize], slots_mask);
        } else {
          acc.record_folded(slots_mask.count_ones() as usize, false, false, false);
        }
      }

      for c_idx in c_start..c_end {
        sym_concrete[concrete.syms[c_idx].get() as usize] = u32::MAX;
      }
    }

    for (run_idx, &(_, _, run_start, run_end)) in runs.iter().enumerate() {
      let group_acc = &run_accs[run_idx];
      for rb in run_start..run_end {
        let b_idx = run_builders[rb];
        builders[b_idx].acc.merge_from(group_acc);
      }
    }
  }

  for builder in builders.into_elements() {
    let prepared = finish_iface_field(prep, builder.slots_mask, &builder.acc);
    if !prepared.is_trivial() {
      let iface_idx = entries.len() as u32;
      entries.push(prepared);
      let base = type_field_offsets[builder.ty.get() as usize] as usize;
      field_slots[base + builder.field_ord] = iface_idx;
    }
  }

  ChunkedSlice::from_chunked_vec(entries)
}
