//! The obligation `poll_resolve` hands to the driver, and the argument view it carries.
//!
//! # Why the arguments are a decision and not a map
//!
//! Draft §6.4.1 `CoerceArgumentValues` is two things wearing one name. Its control flow — is there
//! a value at all, does it come from a literal or a variable, was the variable supplied, is a
//! missing value fatal because the type is non-null, does the schema's default apply — is
//! conformance, and getting it wrong is how a service accepts a query the specification rejects.
//! Its *result* is a map of coerced values in the service's own representation, and `proto` has
//! none.
//!
//! So the split follows the same line as everything else here: `proto` runs the control flow and
//! raises the three field errors §6.4.1 specifies, and the arguments that survive arrive as an
//! [`ArgumentSource`] — a statement of *which* of the sources supplies this argument, with the
//! literal the document or the schema already holds. The driver reads it; neither is copied and no
//! value is built.
//!
//! A bare variable is the one source that carries a value rather than a reference into the
//! document or the schema, because there is no text to point at: the value is the driver's own,
//! read once by step 5.d and moved through. That is not a copy the split introduced — it replaces
//! the second [`Values::variable`](super::Values::variable) call a name-only source would have
//! forced, and it is what makes the value the driver resolves with the value §6.4.1 checked.
//!
//! # Where that line falls, exactly
//!
//! The control flow `proto` runs is draft §6.4.1 step 5 over each argument *as a whole*: whether a
//! value reached it, whether that value is the request's or the schema's default, and whether a
//! non-null argument was handed `null` or a variable the request never supplied. Those are the
//! three field errors above, and they are raised before the field is ever offered.
//!
//! Step 5.j — "coerce {value} according to the input coercion rules of {argumentType}" — is not,
//! and cannot be: its product is a coerced value in the service's representation, which is the one
//! thing `proto` has no way to build. So the *contents* of a literal are the driver's, and with
//! them draft §3.10's and §3.11's rules about those contents. The reachable consequence is a
//! variable nested inside an input-object or list literal: `f(filter: {flag: $flag})` where
//! `flag` is `Boolean!` is a valid document even when `$flag` is nullable with a non-null default
//! (draft 5.8.5), and a request that supplies `null` for it puts a null at a non-null input field
//! that `proto` does not see. A driver walking the literal to build its value is where that is
//! caught, and [`handle_field_error`](super::Executor::handle_field_error) with
//! [`FieldRequest::path`] is how it is reported.
//!
//! [`ArgumentSource::SchemaDefault`] carries the default itself. The schema keeps each declared
//! default twice: as [`DefaultKind`](smear_compiler::schema::DefaultKind)'s two bits — present,
//! and null — which are all the validator and draft §6.4.1's decision read, and as the literal the
//! default was declared with, which a [`DefaultValue`](smear_compiler::schema::DefaultValue) reads.
//! `proto` decides on the first and
//! hands the driver the second, and building the driver's value from it is the driver's, as it is
//! for a written literal. The view borrows the schema for as long as the request does, so a driver
//! that keeps what it reads past that copies it, as it copies a variable's value.

use core::fmt;

use derive_more::{IsVariant, TryUnwrap, Unwrap};
use tokora::SimpleSpan;

#[cfg(target_has_atomic = "ptr")]
use smear_compiler::schema::DefaultValue;
use smear_compiler::schema::{FieldRow, PackedType, Schema, TypeId};
use smear_parser::graphql::ast::{Field, InputValue, SelectionSet};

#[cfg(target_has_atomic = "ptr")]
use super::hold::{Owned, OwnedRef, Ptr, Raw, StoredPtr, TOKEN};
use super::{
  hold::{Borrowed, Hold, Ref, Store, Token},
  response::{FlatRun, Path, Slot},
};

/// The error types for the request.
pub mod error;

/// Identifies an outstanding field request.
///
/// Tagged twice, because a stale id can be stale in two different ways and only one of them is
/// visible inside an operation.
///
/// The **generation** distinguishes this request from an earlier one that held the same slab
/// index: an id already answered, or one [`poll_abandoned`](super::Executor::poll_abandoned) has
/// retired, is recognised and ignored. A driver that answers a cancelled request late is a normal
/// occurrence, not a bug, and it must not be able to write into whatever request took its slot.
///
/// The **epoch** distinguishes one execution from the next. [`Executor::start`](super::Executor::start)
/// empties the slab, so without it the next execution would re-issue index 0 generation 0 and a
/// late answer from the one before could match a live slot by index and generation and land
/// on someone else's field.
///
/// One *execution* and not one operation, which draft §6.2.3 made a distinction: every
/// [`handle_source_event`](super::Executor::handle_source_event) empties the slab too, so an id
/// from the previous event is void the moment the next one is taken, and so is one still
/// outstanding when [`unsubscribe`](super::Executor::unsubscribe) or either source-stream
/// completion ends the subscription. A driver that answers a request belonging to an event that has
/// already produced its execution result is ignored, exactly as one answering a previous operation
/// is — which matters more here than there, because a stream gives it many more chances. Abandoned requests make that reachable without any driver misbehaviour
/// at all: [`poll_response`](super::Executor::poll_response) delivers while they are still
/// outstanding — deliberately, since they cannot affect the response — so a driver can be holding
/// them across the restart. The epoch is what makes every id from a previous operation
/// unconditionally rejectable, rather than making the driver's cancellation bookkeeping
/// load-bearing for correctness.
///
/// It is 64-bit so that the rejection is unconditional rather than nearly so: a 32-bit counter is
/// exhausted by 2^32 operations on one long-lived executor, and this is a `Copy` handle rather
/// than something stored per response node, so the four extra bytes buy the property outright.
///
/// The epoch orders operations on **one** executor. Two executors both begin at the same epoch,
/// and mixing ids between them is the same category of error as mixing indices between two slabs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ReqId {
  pub(super) epoch: u64,
  pub(super) index: u32,
  pub(super) generation: u32,
}

impl ReqId {
  /// Returns which [`start`](super::Executor::start) this id belongs to.
  #[inline]
  pub const fn epoch(&self) -> u64 {
    self.epoch
  }

  /// Returns the raw slab index.
  #[inline]
  pub const fn index(&self) -> u32 {
    self.index
  }

  /// Returns the generation that distinguishes this request from an earlier one at the same index.
  #[inline]
  pub const fn generation(&self) -> u32 {
    self.generation
  }
}

/// A variable the document wrote for an argument, and the value the request supplied for it.
///
/// [`ArgumentSource::Variable`]'s payload. Built with [`new`](Self::new); edited in place with the
/// `set_*` setters or by value with the `with_*` ones.
#[allow(private_bounds)] // `Store` stays sealed inside `hold`; widening it would expose `StoredPtr`.
pub struct NamedVariable<'h, V, St: Store<'h> = Ref<'h>> {
  name: St::Stored<str>,
  value: V,
}

#[allow(private_bounds)] // `Store` stays sealed inside `hold`.
impl<'h, V: Clone, St: Store<'h>> Clone for NamedVariable<'h, V, St> {
  #[inline]
  fn clone(&self) -> Self {
    Self {
      name: self.name,
      value: self.value.clone(),
    }
  }
}

#[allow(private_bounds)] // `Store` stays sealed inside `hold`.
impl<'h, V: Copy, St: Store<'h>> Copy for NamedVariable<'h, V, St> {}

#[allow(private_bounds)] // `Store` stays sealed inside `hold`.
impl<'h, V: fmt::Debug, St: Store<'h>> fmt::Debug for NamedVariable<'h, V, St>
where
  St::Stored<str>: fmt::Debug,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("NamedVariable")
      .field("name", &self.name)
      .field("value", &self.value)
      .finish()
  }
}

impl<'h, V, St: Store<'h>> NamedVariable<'h, V, St> {
  /// Creates a stored variable payload from a holder-kept name and the supplied value.
  #[inline]
  pub(crate) const fn from_stored(name: St::Stored<str>, value: V, _: Token) -> Self {
    Self { name, value }
  }

  /// Returns the supplied value generically across storage markers.
  #[inline]
  pub(crate) const fn value_ref(&self) -> &V {
    &self.value
  }
}

impl<'a, V> NamedVariable<'a, V> {
  /// Creates the payload from the variable's name, without the `$`, and its value.
  #[inline]
  pub const fn new(name: &'a str, value: V) -> Self {
    Self { name, value }
  }

  /// Returns the variable's name, without the `$`.
  #[inline]
  pub const fn name(&self) -> &'a str {
    self.name
  }

  /// Replaces the variable's name.
  #[inline]
  pub const fn set_name(&mut self, name: &'a str) -> &mut Self {
    self.name = name;
    self
  }

  /// Replaces the value.
  #[inline]
  pub fn set_value(&mut self, value: V) -> &mut Self {
    self.value = value;
    self
  }

  /// Returns the payload with its name replaced.
  #[inline]
  #[must_use]
  pub const fn with_name(mut self, name: &'a str) -> Self {
    self.name = name;
    self
  }

  /// Returns the payload with its value replaced.
  #[inline]
  #[must_use]
  pub fn with_value(mut self, value: V) -> Self {
    self.value = value;
    self
  }

  /// Returns the value, exactly as [`Values::variable`](super::Values::variable) returned it.
  #[inline]
  pub const fn value(&self) -> &V {
    &self.value
  }

  /// Returns the value, mutably.
  #[inline]
  pub const fn value_mut(&mut self) -> &mut V {
    &mut self.value
  }

  /// Returns the value, giving up the name.
  #[inline]
  pub fn into_value(self) -> V {
    self.value
  }

  /// Returns the name and the value, in that order.
  #[inline]
  pub fn into_parts(self) -> (&'a str, V) {
    (self.name, self.value)
  }
}

/// Where an argument's value comes from, after draft §6.4.1 has decided.
#[allow(private_bounds)] // `Store` stays sealed inside `hold`; widening it would expose `StoredPtr`.
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ArgumentSource<'h, S: 'h, V, St: Store<'h> = Ref<'h>> {
  /// The document wrote a literal. It may still be the `null` literal — for a nullable argument
  /// that is an explicit null, which §6.4.1 step 5.f keeps distinct from an absent one.
  ///
  /// It may also be an input object or a list holding variables, which reach the driver
  /// unsubstituted. Coercing the contents is step 5.j's and therefore the driver's; see this
  /// module's header for where that line falls and what it costs.
  ///
  /// # Reading a name out of one
  ///
  /// A driver walking these contents meets the same two key spaces the executor does, and must
  /// not answer the same question a different way. Turn a nested `$name`'s spelling into a lookup
  /// key with [`variable_key`](super::variable_key) — the function draft §6.4.1's own variable
  /// read uses — rather than with `from_utf8`, and specifically never with
  /// `from_utf8(..).unwrap_or("")`, which is al8n/smear#139: it maps every spelling it cannot read
  /// onto one readable one, so two variables become one and the driver is asked about a variable
  /// the document does not contain.
  ///
  /// The other names in here — an input object's field names, an enum value — are the schema's
  /// vocabulary rather than the request's, so the driver matches them against its own SDL and a
  /// spelling that is not a `Name` matches nothing. That is the same refusal by a different route,
  /// and it is the driver's because the schema is.
  Literal(St::Stored<InputValue<S>>),
  /// The document wrote `$name` and the request supplied a value for it: this value.
  ///
  /// # Why the value and not just the name
  ///
  /// Because draft §6.4.1 steps 5.d through 5.i.i already read it, to decide whether the argument
  /// has a value and whether that value is `null` at a non-null type. Handing the driver the name
  /// and letting it call [`Values::variable`](super::Values::variable) again would put a *second*
  /// read between the check and the use, and the second read is the one that reaches a typed
  /// argument position: a table that changed in between — a driver that consumes on read, an
  /// interner that recycles, a lazily populated map — delivers a value those steps never saw, so a
  /// non-null argument could be checked against a value and resolved against nothing with no error
  /// anywhere. Carrying it makes the checked value and the delivered value the same value by
  /// construction, and it is also one driver call fewer.
  ///
  /// The [`name`](NamedVariable::name) is still here because draft §6.4.1's own errors name the
  /// variable, and because a driver's tracing wants it.
  ///
  /// # How long the executor owns it
  ///
  /// Only while this request is the one being offered. The driver's next call in releases it —
  /// whether that call answers the request, reports a field error for it, retires it, takes the
  /// response or starts another operation — so a value that owns something, a wasm or FFI handle
  /// or a pooled buffer, is handed back inside the operation rather than at the end of it. A
  /// driver that needs it for longer takes its own copy while the request is readable, which the
  /// borrow already requires of anything read out of a [`FieldRequest`].
  Variable(NamedVariable<'h, V, St>),
  /// No value reached the argument and the schema declares a default, so draft §6.4.1 step 5.b
  /// or 5.d says the default applies: this one, the literal the schema declared it with.
  ///
  /// It is the literal as written, as [`Literal`](Self::Literal)'s is, so coercing it to the
  /// argument's type is the driver's too. It borrows from the schema, not from the document.
  SchemaDefault(St::Default),
}

#[allow(private_bounds)] // `Store` stays sealed inside `hold`.
impl<'h, S: 'h, V: fmt::Debug, St: Store<'h>> fmt::Debug for ArgumentSource<'h, S, V, St>
where
  St::Stored<InputValue<S>>: fmt::Debug,
  St::Stored<str>: fmt::Debug,
  St::Default: fmt::Debug,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Literal(value) => f.debug_tuple("Literal").field(value).finish(),
      Self::Variable(variable) => f.debug_tuple("Variable").field(variable).finish(),
      Self::SchemaDefault(default) => f.debug_tuple("SchemaDefault").field(default).finish(),
    }
  }
}

/// One argument of a field request.
#[allow(private_bounds)] // `Store` stays sealed inside `hold`; widening it would expose `StoredPtr`.
pub struct Argument<'h, S, V, St: Store<'h> = Ref<'h>> {
  name: St::Stored<str>,
  ty: PackedType,
  index: u32,
  source: ArgumentSource<'h, S, V, St>,
}

#[allow(private_bounds)] // `Store` stays sealed inside `hold`.
impl<'h, S: 'h, V: fmt::Debug, St: Store<'h>> fmt::Debug for Argument<'h, S, V, St>
where
  St::Stored<InputValue<S>>: fmt::Debug,
  St::Stored<str>: fmt::Debug,
  St::Default: fmt::Debug,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Argument")
      .field("name", &self.name)
      .field("ty", &self.ty)
      .field("source", &self.source)
      .finish()
  }
}

impl<'h, S: 'h, V, St: Store<'h>> Argument<'h, S, V, St> {
  /// Builds an argument entry from holder-kept parts.
  ///
  /// `index` is a place among the arguments that one field declares, of which the schema admits no
  /// more than [`MAX_FIELD_ARGUMENTS`](smear_compiler::schema::MAX_FIELD_ARGUMENTS), so it narrows.
  #[inline]
  pub(crate) const fn from_parts(
    index: usize,
    name: St::Stored<str>,
    ty: PackedType,
    source: ArgumentSource<'h, S, V, St>,
    _: Token,
  ) -> Self {
    Self {
      name,
      ty,
      index: index as u32,
      source,
    }
  }

  /// Returns the stored argument source generically across storage markers.
  #[inline]
  pub(crate) const fn stored_source(&self, _: Token) -> &ArgumentSource<'h, S, V, St> {
    &self.source
  }
}

impl<'a, S: 'a, V> Argument<'a, S, V> {
  /// Returns the argument's name, as the schema declares it.
  #[inline]
  pub const fn name(&self) -> &'a str {
    self.name
  }

  /// Returns the argument's place among those that the field declares:
  /// `schema.inputs(field.args())[index]`, with [`Schema::inputs`].
  ///
  /// It is no place among the arguments that are lent, since one that has no value is not lent.
  #[inline]
  pub const fn index(&self) -> usize {
    self.index as usize
  }

  /// Returns the argument's declared type.
  #[inline]
  pub const fn ty(&self) -> PackedType {
    self.ty
  }

  /// Returns where the value comes from.
  #[inline]
  pub const fn source(&self) -> &ArgumentSource<'a, S, V> {
    &self.source
  }
}

/// A borrowed view of a variable's name and value, lent by an [`Owned`] executor's
/// [`ArgumentSourceRef::Variable`].
#[cfg(target_has_atomic = "ptr")]
pub struct NamedVariableRef<'r, V> {
  name: &'r str,
  value: &'r V,
}

#[cfg(target_has_atomic = "ptr")]
impl<V> Clone for NamedVariableRef<'_, V> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<V> Copy for NamedVariableRef<'_, V> {}

#[cfg(target_has_atomic = "ptr")]
impl<V: fmt::Debug> fmt::Debug for NamedVariableRef<'_, V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("NamedVariableRef")
      .field("name", &self.name)
      .field("value", &self.value)
      .finish()
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, V> NamedVariableRef<'r, V> {
  #[inline]
  const fn new(name: &'r str, value: &'r V, _: Token) -> Self {
    Self { name, value }
  }

  /// Returns the variable's name, without the `$`.
  #[inline]
  pub const fn name(&self) -> &'r str {
    self.name
  }

  /// Returns the value, exactly as [`Values::variable`](super::Values::variable) returned it.
  #[inline]
  pub const fn value(&self) -> &'r V {
    self.value
  }
}

/// Where an argument's value comes from, lent by an [`Owned`] executor's [`ArgumentRef::source`].
#[cfg(target_has_atomic = "ptr")]
#[derive(IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ArgumentSourceRef<'r, S, V> {
  /// The document wrote a literal.
  Literal(OwnedRef<'r, InputValue<S>>),
  /// The document wrote `$name` and the request supplied a value for it.
  Variable(NamedVariableRef<'r, V>),
  /// No value reached the argument and the schema declares a default.
  SchemaDefault(DefaultValue<'r>),
}

#[cfg(target_has_atomic = "ptr")]
impl<S, V> Clone for ArgumentSourceRef<'_, S, V> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<S, V> Copy for ArgumentSourceRef<'_, S, V> {}

#[cfg(target_has_atomic = "ptr")]
impl<S: fmt::Debug, V: fmt::Debug> fmt::Debug for ArgumentSourceRef<'_, S, V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Literal(value) => f.debug_tuple("Literal").field(value).finish(),
      Self::Variable(variable) => f.debug_tuple("Variable").field(variable).finish(),
      Self::SchemaDefault(default) => f.debug_tuple("SchemaDefault").field(default).finish(),
    }
  }
}

/// One argument of an [`Owned`] executor's field request, loaded on read through its holder.
#[cfg(target_has_atomic = "ptr")]
pub struct ArgumentRef<'r, S: 'static, V> {
  holder: &'r Owned<S>,
  argument: &'r Argument<'static, S, V, Ptr>,
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static, V> Clone for ArgumentRef<'_, S, V> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static, V> Copy for ArgumentRef<'_, S, V> {}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static + fmt::Debug, V: fmt::Debug> fmt::Debug for ArgumentRef<'_, S, V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ArgumentRef")
      .field("name", &self.name())
      .field("ty", &self.ty())
      .field("source", &self.source())
      .finish()
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, S: 'static, V> ArgumentRef<'r, S, V> {
  #[inline]
  const fn new(holder: &'r Owned<S>, argument: &'r Argument<'static, S, V, Ptr>, _: Token) -> Self {
    Self { holder, argument }
  }

  /// Returns the argument's name, as the schema declares it.
  #[inline]
  pub fn name(&self) -> &'r str {
    Owned::<S>::get(self.holder.load(self.argument.name, TOKEN), TOKEN)
  }

  /// Returns the argument's place among those that the field declares:
  /// `schema.inputs(field.args())[index]`, with [`Schema::inputs`].
  ///
  /// It is no place among the arguments that are lent, since one that has no value is not lent.
  #[inline]
  pub const fn index(&self) -> usize {
    self.argument.index as usize
  }

  /// Returns the argument's declared type.
  #[inline]
  pub const fn ty(&self) -> PackedType {
    self.argument.ty
  }

  /// Returns where the value comes from.
  #[inline]
  pub fn source(&self) -> ArgumentSourceRef<'r, S, V> {
    match &self.argument.source {
      ArgumentSource::Literal(literal) => {
        ArgumentSourceRef::Literal(self.holder.load(*literal, TOKEN))
      }
      ArgumentSource::Variable(variable) => {
        let name = Owned::<S>::get(self.holder.load(variable.name, TOKEN), TOKEN);
        ArgumentSourceRef::Variable(NamedVariableRef::new(name, &variable.value, TOKEN))
      }
      ArgumentSource::SchemaDefault(at) => {
        let default = self
          .holder
          .schema()
          .input_default(at.args(), at.at() as usize)
          .expect("a DefaultAt is minted only where the holder's own schema answered Some");
        ArgumentSourceRef::SchemaDefault(default)
      }
    }
  }
}

/// The surviving arguments of an [`Owned`] executor's field request or source field.
#[cfg(target_has_atomic = "ptr")]
pub struct Arguments<'r, S: 'static, V> {
  holder: &'r Owned<S>,
  arguments: &'r [Argument<'static, S, V, Ptr>],
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static, V> Clone for Arguments<'_, S, V> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static, V> Copy for Arguments<'_, S, V> {}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static + fmt::Debug, V: fmt::Debug> fmt::Debug for Arguments<'_, S, V> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, S: 'static, V> Arguments<'r, S, V> {
  #[inline]
  const fn new(
    holder: &'r Owned<S>,
    arguments: &'r [Argument<'static, S, V, Ptr>],
    _: Token,
  ) -> Self {
    Self { holder, arguments }
  }

  /// Returns how many arguments survived draft §6.4.1.
  #[inline]
  pub const fn len(&self) -> usize {
    self.arguments.len()
  }

  /// Returns whether no arguments survived draft §6.4.1.
  #[inline]
  pub const fn is_empty(&self) -> bool {
    self.arguments.is_empty()
  }

  /// Returns the argument at `index`, if present.
  #[inline]
  pub fn get(&self, index: usize) -> Option<ArgumentRef<'r, S, V>> {
    self
      .arguments
      .get(index)
      .map(|argument| ArgumentRef::new(self.holder, argument, TOKEN))
  }

  /// Iterates the surviving arguments in the order of [`Schema::inputs`].
  #[inline]
  pub fn iter(
    &self,
  ) -> impl ExactSizeIterator<Item = ArgumentRef<'r, S, V>>
  + DoubleEndedIterator
  + core::iter::FusedIterator
  + 'r {
    let holder = self.holder;
    self
      .arguments
      .iter()
      .map(move |argument| ArgumentRef::new(holder, argument, TOKEN))
  }
}

/// Every field that merged into a response key, lent by an [`Owned`] executor.
#[cfg(target_has_atomic = "ptr")]
pub struct Merged<'r, S: 'static> {
  holder: &'r Owned<S>,
  fields: &'r [StoredPtr<Field<S>>],
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static> Clone for Merged<'_, S> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static> Copy for Merged<'_, S> {}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static + fmt::Debug> fmt::Debug for Merged<'_, S> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, S: 'static> Merged<'r, S> {
  #[inline]
  const fn new(holder: &'r Owned<S>, fields: &'r [StoredPtr<Field<S>>], _: Token) -> Self {
    Self { holder, fields }
  }

  /// Returns how many fields merged into this response key.
  #[inline]
  pub const fn len(&self) -> usize {
    self.fields.len()
  }

  /// Returns whether the merged field list is empty.
  #[inline]
  pub const fn is_empty(&self) -> bool {
    self.fields.is_empty()
  }

  /// Returns the merged field at `index`, if present.
  #[inline]
  pub fn get(&self, index: usize) -> Option<OwnedRef<'r, Field<S>>> {
    self
      .fields
      .get(index)
      .map(|&field| self.holder.load(field, TOKEN))
  }

  /// Iterates every merged field in document order.
  #[inline]
  pub fn iter(
    &self,
  ) -> impl ExactSizeIterator<Item = OwnedRef<'r, Field<S>>>
  + DoubleEndedIterator
  + core::iter::FusedIterator
  + 'r {
    let holder = self.holder;
    self
      .fields
      .iter()
      .map(move |&field| holder.load(field, TOKEN))
  }
}

/// A field the executor needs a value for.
///
/// Handed out by [`poll_resolve`](super::Executor::poll_resolve) and answered with
/// [`handle_resolved`](super::Executor::handle_resolved) or
/// [`handle_field_error`](super::Executor::handle_field_error). Borrowed from the executor, so it
/// must be consumed — or its [`id`](FieldRequest::id) kept — before the next call in.
///
/// # Calling an accessor by path
///
/// `location`, `arguments`, `selection_set` and `merged` are each defined once per holder under one
/// name: for a borrowed executor's request and, on targets with pointer-width atomics, for an owned
/// one's. A method call, `request.arguments()`, takes the one for the request's holder. Where both
/// exist, a path with no generic arguments, `FieldRequest::arguments(&request)`, leaves the holder
/// open and is ambiguous. A turbofish settles it: `FieldRequest::<_, _>::arguments(&request)` takes
/// the default, borrowed holder, and `FieldRequest::<_, _, Owned<_>>::arguments(&request)` names
/// the owned one.
pub struct FieldRequest<'r, 'h, S, V, H = Borrowed<'h, S>>
where
  H: Hold<'h, S> + 'r,
{
  id: ReqId,
  holder: H::Lend<'r>,
  schema: &'r Schema,
  slots: &'r [Slot<V>],
  names: &'r str,
  name_spans: &'r [FlatRun],
  slot: u32,
  merged: &'r [<H::Store as Store<'h>>::Stored<Field<S>>],
  row: FieldRow,
  parent_type: TypeId,
  parent_value: &'r V,
  field_type: PackedType,
  arguments: &'r [Argument<'h, S, V, H::Store>],
}

impl<'r, 'h, S, V, H> FieldRequest<'r, 'h, S, V, H>
where
  S: 'h,
  H: Hold<'h, S> + 'r,
{
  /// Builds a field request from one executor's holder lend and state slices.
  #[allow(clippy::too_many_arguments)]
  #[inline]
  pub(crate) const fn new(
    id: ReqId,
    holder: H::Lend<'r>,
    schema: &'r Schema,
    slots: &'r [Slot<V>],
    names: &'r str,
    name_spans: &'r [FlatRun],
    slot: u32,
    merged: &'r [<H::Store as Store<'h>>::Stored<Field<S>>],
    row: FieldRow,
    parent_type: TypeId,
    parent_value: &'r V,
    field_type: PackedType,
    arguments: &'r [Argument<'h, S, V, H::Store>],
    _: Token,
  ) -> Self {
    Self {
      id,
      holder,
      schema,
      slots,
      names,
      name_spans,
      slot,
      merged,
      row,
      parent_type,
      parent_value,
      field_type,
      arguments,
    }
  }

  /// Returns the id to answer this request with.
  #[inline]
  pub const fn id(&self) -> ReqId {
    self.id
  }

  /// Returns the field's name as the schema declares it.
  ///
  /// Not the response key: an aliased field reports the schema's name here and the alias in
  /// [`path`](FieldRequest::path), which is the distinction draft §6.4 draws between the field a
  /// driver resolves and the key the answer lands under.
  #[inline]
  pub fn name(&self) -> &'r str {
    field_name(self.schema, self.row)
  }

  /// Returns the field's row in the schema, which is a number below [`Schema::field_count`].
  ///
  /// A driver that keeps what answers each field in an array by it reads no name.
  /// [`Schema::field_at`] reads the row's definition.
  #[inline]
  pub const fn row(&self) -> FieldRow {
    self.row
  }

  /// Returns the object type the field was selected on.
  ///
  /// It is also the answer to draft §4.4's `__typename`, which is why no request is ever handed out
  /// for that field: the executor already holds this name and has already spent it deciding which
  /// fragments applied. See [`Values`](super::Values) for the other two meta-fields.
  #[inline]
  pub fn parent_type(&self) -> &'r str {
    self
      .schema
      .name(self.schema.type_def(self.parent_type).name())
  }

  /// Returns the field's declared type.
  #[inline]
  pub const fn field_type(&self) -> PackedType {
    self.field_type
  }

  /// Returns the value of the object this field is selected on — draft §6.4's `objectValue`.
  #[inline]
  pub const fn parent_value(&self) -> &'r V {
    self.parent_value
  }

  /// Returns the draft §7.1.2 response path this field will occupy.
  ///
  /// Available *before* the value is resolved, which is what lets a driver attach the path to its
  /// own tracing and to any error it reports back.
  #[inline]
  pub fn path(&self) -> Path<'r, V> {
    Path::new(self.slots, self.names, self.name_spans, self.slot)
  }
}

impl<'r, 'a, S, V> FieldRequest<'r, 'a, S, V, Borrowed<'a, S>>
where
  S: 'a,
  'a: 'r,
{
  /// Returns the span of the field draft §6.4 takes the name and arguments from.
  ///
  /// One span, and the *first* of possibly several: a response key that merged a group is as many
  /// places in the document as [`merged`](FieldRequest::merged) has entries, and that is where a
  /// driver attaching source positions to its own tracing should read them from. An error the
  /// executor raises about this field already carries all of them —
  /// [`Error::locations`](super::Error::locations).
  #[inline]
  pub fn location(&self) -> SimpleSpan {
    *self
      .merged
      .first()
      .expect("a field request carries at least one merged field")
      .span()
  }

  /// Returns the arguments that survived draft §6.4.1.
  ///
  /// Every argument §6.4.1 rejects *as a whole* — absent and required, explicitly `null` at a
  /// non-null type, or naming a variable the request did not supply — has already become a field
  /// error, so nothing here is an argument the driver should refuse to resolve with. For a bare
  /// variable that guarantee is about the value in
  /// [`ArgumentSource::Variable`](ArgumentSource::Variable) itself, not about whatever a fresh
  /// lookup of the same name would return.
  ///
  /// It is not a guarantee about a literal's contents. Step 5.j's input coercion is the driver's,
  /// for the reason this module's header gives, and a variable nested inside an input-object or
  /// list literal is checked there rather than here.
  #[inline]
  pub const fn arguments(&self) -> &'r [Argument<'a, S, V>] {
    self.arguments
  }

  /// Returns the field's own selection set, if it has one.
  ///
  /// Draft §6.4's `MergeSelectionSets` is not applied here: the sub-selections of *every* field
  /// that merged into this response key are what execution descends into, and that is
  /// [`merged`](FieldRequest::merged). This is the first one, which is the field §6.4 takes the
  /// name and arguments from.
  #[inline]
  pub fn selection_set(&self) -> Option<&'a SelectionSet<S>> {
    self.merged.first().and_then(|field| field.selection_set())
  }

  /// Returns every field that merged into this response key, in document order.
  ///
  /// Always at least one. More than one when draft §6.3 grouped several selections under the same
  /// response key — `{ a { x } a { y } }` — in which case §6.4's `MergeSelectionSets` is the
  /// concatenation of their selection sets, which the executor performs when the value comes back.
  #[inline]
  pub const fn merged(&self) -> &'r [&'a Field<S>] {
    self.merged
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, S: 'static, V> FieldRequest<'r, 'static, S, V, Owned<S>> {
  /// Returns the span of the field draft §6.4 takes the name and arguments from.
  #[inline]
  pub fn location(&self) -> SimpleSpan {
    let &field = self
      .merged
      .first()
      .expect("a field request carries at least one merged field");
    *self.holder.load(field, TOKEN).span()
  }

  /// Returns the arguments that survived draft §6.4.1.
  #[inline]
  pub const fn arguments(&self) -> Arguments<'r, S, V> {
    Arguments::new(self.holder, self.arguments, TOKEN)
  }

  /// Returns the field's own selection set, if it has one.
  #[inline]
  pub fn selection_set(&self) -> Option<OwnedRef<'r, SelectionSet<S>>> {
    let &field = self.merged.first()?;
    Owned::<S>::project_opt(
      self.holder.load(field, TOKEN),
      |field| field.selection_set(),
      TOKEN,
    )
  }

  /// Returns every field that merged into this response key, in document order.
  #[inline]
  pub const fn merged(&self) -> Merged<'r, S> {
    Merged::new(self.holder, self.merged, TOKEN)
  }
}

impl<'r, 'h, S, V, H> fmt::Debug for FieldRequest<'r, 'h, S, V, H>
where
  S: 'h,
  H: Hold<'h, S> + 'r,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FieldRequest")
      .field("id", &self.id)
      .field("parent_type", &self.parent_type())
      .field("path", &self.path())
      .finish()
  }
}

/// The one root field draft §6.2.3.1 `ResolveFieldEventStream` is to be called with.
///
/// Handed out by [`Executor::source_field`](super::Executor::source_field) while the response
/// stream is [`Creating`](super::ResponseStream::Creating), and answered by calling the driver's
/// own subscription resolver and then
/// [`handle_source_stream`](super::Executor::handle_source_stream). Borrowed from the executor, so
/// it must be consumed before the next call in.
///
/// # Why this is not a [`FieldRequest`]
///
/// Because its answer is not a value. `ResolveFieldEventStream(subscriptionType, rootValue,
/// fieldName, argumentValues)` returns an *event stream*, and every way of answering a
/// [`FieldRequest`] — [`handle_resolved`](super::Executor::handle_resolved) and
/// [`handle_field_error`](super::Executor::handle_field_error) — would run draft §6.4.3
/// `CompleteValue` on it. Sharing the type would mean a driver could answer this obligation with
/// the wrong call and get a plausible, silently wrong response rather than a compile error, which
/// is the reason this crate has one channel per obligation instead of one `Step` enum.
///
/// Two members of [`FieldRequest`] are therefore deliberately absent. There is no
/// [`ReqId`], because nothing is outstanding: §6.2.3.1 runs no execution, spends no
/// [`max_in_flight`](super::Limits::max_in_flight) slot, and has no request to retire. And there is
/// no `path`, because there is no response to have a position in — the first response a
/// subscription produces belongs to its first *event*, and this field's value never appears in one
/// at all.
///
/// # The name is the schema's, which §6.2.3.1 says twice
///
/// Step 7 is "Let {fieldName} be the name of the first entry in {fields}", with the note "This
/// value is unaffected if an alias is used" — so [`name`](SourceField::name) is the field's
/// declared name and an alias is nowhere in this type. That matches [`FieldRequest::name`], and for
/// the same reason: the alias is a response key, and a resolver is not being asked about a
/// response.
///
/// # Calling an accessor by path
///
/// As on [`FieldRequest`], `location`, `arguments` and `merged` are each defined once per holder
/// under one name. A method call, `source_field.arguments()`, takes the one for its holder. Where
/// both holders exist, a path with no generic arguments, `SourceField::arguments(&source_field)`,
/// is ambiguous. A turbofish settles it: `SourceField::<_, _>::arguments(&source_field)` takes the
/// default, borrowed holder, and `SourceField::<_, _, Owned<_>>::arguments(&source_field)` names
/// the owned one.
pub struct SourceField<'r, 'h, S, V, H = Borrowed<'h, S>>
where
  H: Hold<'h, S> + 'r,
{
  holder: H::Lend<'r>,
  schema: &'r Schema,
  field: <H::Store as Store<'h>>::Stored<Field<S>>,
  merged: &'r [<H::Store as Store<'h>>::Stored<Field<S>>],
  row: FieldRow,
  parent_type: TypeId,
  parent_value: &'r V,
  field_type: PackedType,
  arguments: &'r [Argument<'h, S, V, H::Store>],
}

impl<'r, 'h, S, V, H> SourceField<'r, 'h, S, V, H>
where
  S: 'h,
  H: Hold<'h, S> + 'r,
{
  /// Builds a subscription source field lend from one executor's holder lend and state slices.
  #[allow(clippy::too_many_arguments)]
  #[inline]
  pub(crate) const fn new(
    holder: H::Lend<'r>,
    schema: &'r Schema,
    field: <H::Store as Store<'h>>::Stored<Field<S>>,
    merged: &'r [<H::Store as Store<'h>>::Stored<Field<S>>],
    row: FieldRow,
    parent_type: TypeId,
    parent_value: &'r V,
    field_type: PackedType,
    arguments: &'r [Argument<'h, S, V, H::Store>],
    _: Token,
  ) -> Self {
    Self {
      holder,
      schema,
      field,
      merged,
      row,
      parent_type,
      parent_value,
      field_type,
      arguments,
    }
  }

  /// Returns draft §6.2.3.1's `fieldName`: the field's name as the schema declares it, unaffected
  /// by an alias.
  #[inline]
  pub fn name(&self) -> &'r str {
    field_name(self.schema, self.row)
  }

  /// Returns the field's row in the schema, which is a number below [`Schema::field_count`].
  ///
  /// A driver that keeps what answers each field in an array by it reads no name.
  /// [`Schema::field_at`] reads the row's definition.
  #[inline]
  pub const fn row(&self) -> FieldRow {
    self.row
  }

  /// Returns the root Subscription type the field was selected on.
  #[inline]
  pub fn parent_type(&self) -> &'r str {
    self
      .schema
      .name(self.schema.type_def(self.parent_type).name())
  }

  /// Returns the field's declared type.
  ///
  /// It is the type each *event*'s value will be completed against by draft §6.4.3, not the type of
  /// the stream: the schema has no way to spell an event stream, which is why §6.2.3.1 has a
  /// separate resolver algorithm at all.
  #[inline]
  pub const fn field_type(&self) -> PackedType {
    self.field_type
  }

  /// Returns draft §6.2.3.1's `initialValue` — the `root` given to
  /// [`start`](super::Executor::start), which `ResolveFieldEventStream` takes as its `rootValue`.
  ///
  /// Held only while the response stream is [`Creating`](super::ResponseStream::Creating):
  /// [`handle_source_stream`](super::Executor::handle_source_stream) releases it, because once the
  /// source stream exists the initial value can no longer be read by anything and a subscription
  /// lasts for as long as its client does.
  #[inline]
  pub const fn parent_value(&self) -> &'r V {
    self.parent_value
  }
}

impl<'r, 'a, S, V> SourceField<'r, 'a, S, V, Borrowed<'a, S>>
where
  S: 'a,
  'a: 'r,
{
  /// Returns draft §6.2.3.1 step 8's `argumentValues`: the arguments that survived §6.4.1.
  ///
  /// The guarantee is [`FieldRequest::arguments`]', with one difference in what a failure means.
  /// Every argument §6.4.1 rejects as a whole has already refused the **subscription** — §6.2.3.1
  /// runs `CoerceArgumentValues` inside `CreateSourceEventStream`, where there is no execution
  /// result for a field error to live in, so the refusal is a [`StartError`](super::StartError)
  /// and this value does not exist. Which one says who is at fault:
  /// [`SourceFieldArguments`](super::StartError::SourceFieldArguments) for a request that does not
  /// satisfy an argument the schema declares, and
  /// [`SourceFieldArgumentBudget`](super::StartError::SourceFieldArgumentBudget), carrying the
  /// ceiling, for a valid subscription whose written arguments ran the visit budget out.
  #[inline]
  pub const fn arguments(&self) -> &'r [Argument<'a, S, V>] {
    self.arguments
  }

  /// Returns the span of the field draft §6.2.3.1 takes the name and arguments from.
  ///
  /// The first of possibly several, exactly as [`FieldRequest::location`] is: draft §6.3 merges
  /// every selection sharing the response key, and [`merged`](SourceField::merged) has the rest.
  #[inline]
  pub const fn location(&self) -> SimpleSpan {
    *self.field.span()
  }

  /// Returns every field that merged into the source field's response key, in document order.
  ///
  /// Usually one. More than one when the root selection set wrote the same response key twice —
  /// `subscription { newMessage { a } newMessage { b } }` — which draft §6.2.3.1 step 5 counts as
  /// **one** entry, since §6.3 collects them into one field. That is the case a check counting
  /// *selections* rather than collected entries would refuse, and the specification does not.
  #[inline]
  pub const fn merged(&self) -> &'r [&'a Field<S>] {
    self.merged
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<'r, S: 'static, V> SourceField<'r, 'static, S, V, Owned<S>> {
  /// Returns draft §6.2.3.1 step 8's `argumentValues`: the arguments that survived §6.4.1.
  #[inline]
  pub const fn arguments(&self) -> Arguments<'r, S, V> {
    Arguments::new(self.holder, self.arguments, TOKEN)
  }

  /// Returns the span of the field draft §6.2.3.1 takes the name and arguments from.
  #[inline]
  pub fn location(&self) -> SimpleSpan {
    *self.holder.load(self.field, TOKEN).span()
  }

  /// Returns every field that merged into the source field's response key, in document order.
  #[inline]
  pub const fn merged(&self) -> Merged<'r, S> {
    Merged::new(self.holder, self.merged, TOKEN)
  }
}

impl<'r, 'h, S, V, H> fmt::Debug for SourceField<'r, 'h, S, V, H>
where
  S: 'h,
  H: Hold<'h, S> + 'r,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("SourceField")
      .field("name", &self.name())
      .field("parent_type", &self.parent_type())
      .field("arguments", &self.arguments.len())
      .finish()
  }
}

/// Returns the name of the field at `row`, or an empty one for a row that no field of `schema` has.
#[inline]
pub(super) fn field_name(schema: &Schema, row: FieldRow) -> &str {
  match schema.field_at(row) {
    Some(field) => schema.name(field.name()),
    None => "",
  }
}

/// Returns what [`field_name`] does, as the bytes the schema keeps.
#[inline]
pub(super) fn field_name_bytes(schema: &Schema, row: FieldRow) -> &[u8] {
  match schema.field_at(row) {
    Some(field) => schema.name_bytes(field.name()),
    None => &[],
  }
}

/// Returns a field's name as source bytes, for the schema lookup that resolves it.
#[inline]
pub(super) fn name_bytes<S>(field: &Field<S>) -> &[u8]
where
  S: AsRef<[u8]>,
{
  field.name().source().as_ref()
}
