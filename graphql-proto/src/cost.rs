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
