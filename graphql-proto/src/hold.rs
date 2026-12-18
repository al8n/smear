//! Where an executor's schema and document live, and how it keeps references into them.
//!
//! An executor keeps references into its schema and its document between calls: a response
//! slot's field, the merged field group, a subscription's root selection set, the fragment table,
//! the stored arguments. [`Borrowed`] is today's executor: it borrows what the caller holds, and a
//! kept reference is a plain `&'a T`. [`Owned`] is for an executor that outlives the call that
//! parsed its document, which must then own its schema, its document and its source text. A Rust
//! value cannot hold references into data it owns, so the owned holder keeps raw pointers, and
//! loads them back only through itself.
//!
//! [`Hold`] is the family both implement. Everything it carries is reached through a sealed
//! supertrait whose every method takes a [`Token`](sealed::Token): a zero-sized value with a
//! private field, which no code outside this crate can name or build. So no code outside this crate
//! can call the family, which is one rule rather than a list of methods.
//!
//! # The one `unsafe` operation, and why it is sound
//!
//! This module holds all of the crate's `unsafe` outside its tests: one operation, the
//! `NonNull::as_ref` in `Owned`'s `load`, and the two `unsafe impl`s that make a stored pointer
//! `Send` and `Sync`. The crate root denies `unsafe_code` everywhere else. `load` turns a stored
//! pointer back into a `&'r T` for the borrow `'r` of the holder it is loaded through, and that
//! reference is valid because six premises hold:
//!
//! - **P1, provenance.** Every stored pointer points into data reachable from the holder's three
//!   `Arc` pointees (the schema, the document and the source), or into `'static` data. `store`
//!   takes an owned reference, and an owned reference is built only here: from the three roots
//!   (the schema, the document, and the source's checked view, which `capture` derives from the
//!   source through `as_ref` and `core::str::from_utf8`), from `load`, through the projections,
//!   and by `each`, one for each element of a lent slice.
//!
//!   A projection's closure is higher-ranked, `for<'x> FnOnce(&'x T) -> &'x U`, but it does not
//!   answer for every `'x`. `&'x T` is well formed only when `T: 'x`, and `&'x U` only when
//!   `U: 'x`, so when either carries a lifetime `'q`, the implied bound `'q: 'x` lets the closure
//!   answer only for each `'x` below `'q`, and it may then return a capture that lives for `'q`:
//!   a reference into the caller's frame, which `store` would keep past its life. What closes
//!   that is the owned family's `'h`, pinned at `'static`. `Owned<S>` implements `Hold` and `Raw`
//!   at `'static` alone, so every `T` and `U` it lends, projects or stores is `'static`. A
//!   `'static` `T` and a `'static` `U` grant the closure no bound, so it must answer for every
//!   `'x`, and what it returns is reachable from its input under a shared borrow, or is `'static`
//!   itself, which is never freed. So the only lifetime `store` erases is the lend's own `'r`, and
//!   no pointer rests on it: the pointee is the holder's, which `load`'s borrow of the holder keeps
//!   alive, or it is `'static`. Data that is not `'static` is held by [`Borrowed`] instead, whose
//!   every kept reference is a plain `&'a T` that the borrow checker sees.
//! - **P2, the loading holder is the storing holder.** Every owned reference and every stored
//!   pointer carries the brand of the holder that lent it: a value of a process-wide counter that
//!   no two holders of a process are given. `load` asserts, in every build, that the brand it is
//!   handed is its own, so a pointer kept through one holder and loaded through another panics
//!   instead of being read. Equal brands make P1 and P3 facts about the loading holder: the pointer
//!   is into this holder's data, and the loading borrow keeps that data alive. The callers keep P2
//!   as well, by construction: the source text's pointer is a private field of the holder that
//!   loads it, and an executor keeps one holder that it never replaces.
//! - **P3, the pointees live for `'r`.** `load` borrows the holder for `'r`, and the holder owns
//!   its three `Arc`s for its whole life.
//! - **P4, nothing writes, moves or drops a pointee while the holder lives.** The holder never
//!   asks its `Arc`s for a `&mut` and hands out no `&mut` to a pointee. A source type with
//!   interior mutability, such as `bytes::Bytes` with its `AtomicPtr`, cannot free, move or write
//!   through `&self` the bytes its `as_ref` lent, because it cannot know when that loan ends.
//! - **P5, the pointees do not move when the holder does.** An `Arc`'s allocation stays where it
//!   is, and moving an `Arc` does not retag its pointee under Stacked or Tree Borrows. A source
//!   kept inline in the holder would move with it, and one kept in a `Box` would be retagged by a
//!   typed move of the holder; the third `Arc` closes both.
//! - **P6, `Send` and `Sync` follow `&T`'s rule.** A stored pointer is `Send` and `Sync` exactly
//!   when its pointee is `Sync`, and the owned holder is `Send` only when its source is
//!   `Send + Sync`, because the source sits behind an `Arc`.
//!
//! # The source text, captured once
//!
//! The JSON writer turns spans into lines and columns, so the owned holder also lends the text
//! its document was parsed from, without a copy. [`Owned::new`] puts the source into its `Arc`
//! first, and only then calls `as_ref` on it, once, checks the bytes with `core::str::from_utf8`,
//! and stores the checked view. [`Owned::source`] is that pointer loaded: no second `as_ref` and no
//! unchecked conversion. A source whose `as_ref` would answer differently on a later call changes
//! nothing, because nothing asks it again.
//!
//! # The module's rules
//!
//! - `as_ref` is called on the source at one site, in `capture`.
//! - Nothing here asks the holder's `Arc`s for exclusive access or for their value back, and no
//!   `&mut` to a pointee leaves the holder.
//! - No unchecked UTF-8 conversion, here or anywhere in the crate.
//! - An owned reference's field is private, so no code outside this module turns a `&T` into one.
//!
//! # The plants
//!
//! Each of the defects these premises exclude is planted behind a `cfg` of its own, which swaps
//! the one piece of this module the defect names, and the plant's test in `hold/plants.rs` must
//! fail on its named lane:
//! - an inline source (`graphql_proto_plant_inline_holder`);
//! - a boxed source (`graphql_proto_plant_box_holder`);
//! - a source text re-derived on every read (`graphql_proto_plant_rederive_source`);
//! - a capture taken before the source is in its `Arc` (`graphql_proto_plant_capture_before_arc`);
//! - a pointer loaded through a second holder after the first is dropped
//!   (`graphql_proto_plant_cross_holder`), which the brand check must stop in every build;
//! - the same load with the brand check planted away (`graphql_proto_plant_unchecked_load`), which
//!   must then read freed memory;
//! - a projection whose closure returns a capture of the caller's
//!   (`graphql_proto_plant_projection_capture`), which P1's pin at `'static` must refuse to
//!   compile. That plant has no test: the build is what must fail.

use core::marker::PhantomData;

#[cfg(target_has_atomic = "ptr")]
use core::{fmt, ptr::NonNull};

#[cfg(target_has_atomic = "ptr")]
use std::sync::Arc;

use smear_compiler::schema::{DefaultValue, Schema};
use smear_parser::graphql::ast::ExecutableDocument;

#[cfg(target_has_atomic = "ptr")]
pub(crate) use sealed::{DefaultAt, Ptr, StoredPtr};
pub(crate) use sealed::{Raw, Store, TOKEN, Token};

// The brand mechanism, which the session's op ids share.
#[cfg(target_has_atomic = "ptr")]
pub(crate) mod brand;
#[cfg(target_has_atomic = "ptr")]
use brand::{Brand, BrandCounter};

#[cfg(any(
  graphql_proto_plant_inline_holder,
  graphql_proto_plant_box_holder,
  graphql_proto_plant_cross_holder,
  graphql_proto_plant_rederive_source,
  graphql_proto_plant_capture_before_arc,
  graphql_proto_plant_unchecked_load,
  graphql_proto_plant_projection_capture,
))]
mod plants;

// `std` as well as `test`: the cases build schemas from SDL and move holders through `Vec`s, and the
// controls name `std`'s `Mutex` and `Rc`.
#[cfg(all(test, feature = "std"))]
mod tests;

/// Where an executor's schema and document live.
///
/// Implemented by [`Borrowed`], which lends what its caller holds, and by [`Owned`], which keeps
/// them behind `Arc`s so that an executor can outlive the call that built it. `Borrowed<'a, S>`
/// implements it at its borrow, `'a`. `Owned<S>` implements it at `'static` alone, because it owns
/// what it lends, and every pointer it keeps must then point into its own data or into data that
/// is never freed (the module's P1). The trait is sealed:
/// no other type implements it, and no code outside this crate can call what it carries, because
/// every one of those methods takes a token that only this crate can name.
///
/// A method found through the bound still needs its token, by method syntax and by path:
///
/// ```compile_fail,E0061
/// use graphql_proto::Hold;
///
/// fn peek<'h, 'x, S: 'h, H: Hold<'h, S>>(holder: &'x H)
/// where
///   'h: 'x,
/// {
///   let _ = holder.schema();
/// }
/// ```
///
/// ```compile_fail,E0061
/// use graphql_proto::Hold;
///
/// fn peek<'h, 'x, S: 'h, H: Hold<'h, S>>(holder: &'x H)
/// where
///   'h: 'x,
/// {
///   let _ = H::schema(holder);
/// }
/// ```
///
/// And so does a load of a kept reference:
///
/// ```compile_fail,E0061
/// use graphql_proto::Hold;
///
/// fn peek<'h, 'x, S: 'h, H: Hold<'h, S>, K>(holder: &'x H, kept: K)
/// where
///   'h: 'x,
/// {
///   let _ = holder.load(kept);
/// }
/// ```
///
/// The token's type cannot be named:
///
/// ```compile_fail,E0603
/// use graphql_proto::hold::sealed::Token;
/// ```
///
/// And an owned reference cannot be taken apart, so a `&T` cannot be dressed up as one:
///
/// ```compile_fail,E0616
/// fn peek(o: graphql_proto::OwnedRef<'_, u8>) -> &u8 {
///   o.r
/// }
/// ```
pub trait Hold<'h, S: 'h>: Raw<'h, S> {}

mod sealed {
  //! The family's items. Each is `pub` in a private module, so no path outside this crate names
  //! one, and no crate outside it can implement `Raw`. That does not stop a caller with an
  //! `H: Hold<'h, S>` bound from calling `Raw`'s methods, which privacy reads as the trait's
  //! declared `pub`; the [`Token`] each method takes does.

  #[cfg(target_has_atomic = "ptr")]
  use core::ptr::NonNull;

  #[cfg(target_has_atomic = "ptr")]
  use smear_compiler::schema::Range32;
  use smear_compiler::schema::Schema;
  use smear_parser::graphql::ast::ExecutableDocument;

  /// The seal: a zero-sized value with a private field, so only this module can build one.
  #[derive(Clone, Copy)]
  pub struct Token(());

  /// The one token. The modules that reach the family name it; nothing outside the crate can.
  pub(crate) const TOKEN: Token = Token(());

  /// How a kept reference is represented, apart from which holder keeps it.
  ///
  /// [`Ref`](super::Ref) keeps a `&'h T`, so a value type that keeps references through its
  /// storage parameter is, at that parameter's default, exactly the type it was before. [`Ptr`]
  /// keeps a [`StoredPtr`].
  pub trait Store<'h> {
    /// A kept reference to a `T`.
    type Stored<T: ?Sized + 'h>: Copy;
    /// A kept schema default: the default itself for `Ref`, and where to find it again for
    /// `Ptr`, which keeps no pointer into a default.
    type Default: Copy;
  }

  /// The owned storage marker: a kept reference is a [`StoredPtr`].
  #[cfg(target_has_atomic = "ptr")]
  pub struct Ptr;

  /// What a holder can do, every method behind the [`Token`].
  ///
  /// Below, a kept reference is `<Self::Store as Store<'h>>::Stored<T>`.
  ///
  /// **`'h: 'r` on every lend.** A reference lent for `'r` is a `&'r T` underneath, which is well
  /// formed only when `T: 'r`. A `T: 'h` is a `T: 'r` once `'h: 'r`, and a lend never outlives
  /// the data the holder's `'h` names. Every caller that holds an executor has it for free:
  /// `&'r Executor<'h, …>` is well formed only when `'h: 'r`.
  pub trait Raw<'h, S: 'h>: Sized {
    /// A reference lent for `'r`: `&'a T` for `Borrowed<'a, S>`, an `OwnedRef<'r, T>` for
    /// `Owned<S>`.
    type Out<'r, T: ?Sized + 'h>: Copy + core::ops::Deref<Target = T>
    where
      Self: 'r,
      'h: 'r;
    /// How this holder keeps a reference across calls: `Ref<'a>` for `Borrowed<'a, S>`, `Ptr`
    /// for `Owned<S>`.
    type Store: Store<'h>;
    /// What a lend carries so that its accessors can load: `()` for `Borrowed`, whose kept
    /// references need no holder, and `&'r Owned<S>` for `Owned`.
    type Lend<'r>: Copy
    where
      Self: 'r;

    /// The schema: one of the roots, the only references not derived from another one.
    fn schema<'r>(&'r self, _: Token) -> Self::Out<'r, Schema>
    where
      'h: 'r;

    /// The document: the other root an executor reads.
    fn document<'r>(&'r self, _: Token) -> Self::Out<'r, ExecutableDocument<S>>
    where
      'h: 'r;

    /// What a lend carries.
    fn lend(&self, _: Token) -> Self::Lend<'_>;

    /// Keeps a lent reference across calls. It takes an `Out`, so it keeps only what the family
    /// lent: for `Owned`, data its roots reach or `'static` data, because the owned family is
    /// pinned at `'static` and a projection can return nothing shorter-lived (the module's P1).
    fn store<'r, T: ?Sized + 'h>(
      out: Self::Out<'r, T>,
      _: Token,
    ) -> <Self::Store as Store<'h>>::Stored<T>
    where
      Self: 'r,
      'h: 'r;

    /// Lends a kept reference again, for the borrow of the holder that kept it.
    ///
    /// # Panics
    ///
    /// The owned holder panics, in every build, when `stored` was kept through another holder.
    fn load<'r, T: ?Sized + 'h>(
      &'r self,
      stored: <Self::Store as Store<'h>>::Stored<T>,
      _: Token,
    ) -> Self::Out<'r, T>
    where
      'h: 'r;

    /// Derives a lent reference from another, through a shared borrow.
    fn project<'r, T: ?Sized + 'h, U: ?Sized + 'h>(
      o: Self::Out<'r, T>,
      f: impl for<'x> FnOnce(&'x T) -> &'x U,
      _: Token,
    ) -> Self::Out<'r, U>
    where
      Self: 'r,
      'h: 'r;

    /// [`project`](Self::project), for a child that may be absent.
    fn project_opt<'r, T: ?Sized + 'h, U: ?Sized + 'h>(
      o: Self::Out<'r, T>,
      f: impl for<'x> FnOnce(&'x T) -> Option<&'x U>,
      _: Token,
    ) -> Option<Self::Out<'r, U>>
    where
      Self: 'r,
      'h: 'r;

    /// [`project`](Self::project), to a slice.
    fn project_slice<'r, T: ?Sized + 'h, U: 'h>(
      o: Self::Out<'r, T>,
      f: impl for<'x> FnOnce(&'x T) -> &'x [U],
      _: Token,
    ) -> Self::Out<'r, [U]>
    where
      Self: 'r,
      'h: 'r;

    /// Lends each element of a lent slice.
    fn each<'r, U: 'h>(
      o: Self::Out<'r, [U]>,
      _: Token,
    ) -> impl Iterator<Item = Self::Out<'r, U>> + 'r
    where
      Self: 'r,
      'h: 'r;

    /// Whether two kept references are the same reference: pointer identity, address and
    /// metadata.
    fn same<T: ?Sized + 'h>(
      a: <Self::Store as Store<'h>>::Stored<T>,
      b: <Self::Store as Store<'h>>::Stored<T>,
      _: Token,
    ) -> bool;

    /// The plain reference a lent one stands for, for its whole `'r`.
    fn get<'r, T: ?Sized + 'h>(o: Self::Out<'r, T>, _: Token) -> &'r T
    where
      Self: 'r,
      'h: 'r;

    /// Reads a schema argument default in the form this holder keeps across calls.
    ///
    /// Safe on every holder: [`Borrowed`](super::Borrowed) calls `Schema::input_default` directly,
    /// and `Owned` checks that the schema declares a default at `(args, at)` and keeps only those
    /// coordinates in a `DefaultAt`, with no pointer and no `unsafe`.
    fn input_default<'r>(
      &'r self,
      args: smear_compiler::schema::Range32,
      at: usize,
      _: Token,
    ) -> Option<<Self::Store as Store<'h>>::Default>
    where
      'h: 'r;
  }

  /// A kept reference of the owned holder: the pointer of the `OwnedRef` it was stored from, and
  /// that reference's brand, which `load` checks.
  ///
  /// `pub` so that a value type's storage parameter can name it in a projection, and unnameable,
  /// because this module is private. Only the parent module builds or reads one, and its `Debug`
  /// prints the address, never the pointee.
  #[cfg(target_has_atomic = "ptr")]
  pub struct StoredPtr<T: ?Sized> {
    pub(super) ptr: NonNull<T>,
    pub(super) brand: super::Brand,
  }

  // By hand: a derive would bound `T: Clone`, which `str` and `[U]` are not.
  #[cfg(target_has_atomic = "ptr")]
  impl<T: ?Sized> Clone for StoredPtr<T> {
    #[inline]
    fn clone(&self) -> Self {
      *self
    }
  }

  #[cfg(target_has_atomic = "ptr")]
  impl<T: ?Sized> Copy for StoredPtr<T> {}

  #[cfg(target_has_atomic = "ptr")]
  impl<T: ?Sized> core::fmt::Debug for StoredPtr<T> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
      f.debug_tuple("StoredPtr")
        .field(&self.ptr.as_ptr().cast::<()>())
        .finish()
    }
  }

  // SAFETY: a `StoredPtr<T>` stands for a `&T` whose lifetime the holder proves (P1 to P5), and it
  // follows the rule `&T` follows: `Send` when `T: Sync`. Nothing reads through the pointer except
  // `Owned`'s `load`, which lends `&T` and never `&mut T`, so moving a `StoredPtr` to another thread
  // gives that thread shared access to a `T` at most, and `T: Sync` makes shared access from
  // several threads sound. A `StoredPtr` alone cannot be read at all: `load` reads it only through
  // the holder whose brand it carries, borrowed for the lend, so sending the pointer does not let
  // the pointee outlive it.
  #[cfg(target_has_atomic = "ptr")]
  unsafe impl<T: ?Sized + Sync> Send for StoredPtr<T> {}

  // SAFETY: `&StoredPtr<T>` gives a thread nothing but a copy of the pointer (it is `Copy`, and its
  // fields are private to this module), so sharing one is sending a copy, which the impl above
  // allows exactly when `T: Sync`. As for `&T`, `T: Send` is not needed: no `T` is ever moved
  // through the pointer.
  #[cfg(target_has_atomic = "ptr")]
  unsafe impl<T: ?Sized + Sync> Sync for StoredPtr<T> {}

  /// A schema default as the owned holder keeps it: the argument range and the position in it
  /// that `Schema::input_default` reads.
  ///
  /// No pointer: the owned path reads the default again from the holder's own schema each time,
  /// in safe code, so no stored pointer points into a default.
  #[cfg(target_has_atomic = "ptr")]
  #[derive(Clone, Copy, Debug, PartialEq, Eq)]
  pub struct DefaultAt {
    args: Range32,
    at: u32,
  }

  #[cfg(target_has_atomic = "ptr")]
  impl DefaultAt {
    /// Where a default is: `args` is a field's or a directive's argument range, and `at` a
    /// position in it, as `Schema::input_default` takes them.
    #[inline]
    pub const fn new(args: Range32, at: u32) -> Self {
      Self { args, at }
    }

    /// Returns the argument range.
    #[inline]
    pub const fn args(self) -> Range32 {
      self.args
    }

    /// Returns the position in the argument range.
    #[inline]
    pub const fn at(self) -> u32 {
      self.at
    }
  }
}

/// The borrowed holder: today's executor, over a schema and a document its caller holds.
///
/// Every method of the family is the identity here, marked `#[inline(always)]`, so the family
/// compiles away and a kept reference is a plain `&'a T`.
pub struct Borrowed<'a, S> {
  schema: &'a Schema,
  document: &'a ExecutableDocument<S>,
}

impl<'a, S> Borrowed<'a, S> {
  /// Creates the holder over a validated document and the schema it was validated against.
  #[inline]
  pub const fn new(schema: &'a Schema, document: &'a ExecutableDocument<S>) -> Self {
    Self { schema, document }
  }
}

impl<'a, S: 'a> Hold<'a, S> for Borrowed<'a, S> {}

impl<'a, S: 'a> Raw<'a, S> for Borrowed<'a, S> {
  type Out<'r, T: ?Sized + 'a>
    = &'a T
  where
    Self: 'r,
    'a: 'r;
  type Store = Ref<'a>;
  type Lend<'r>
    = ()
  where
    Self: 'r;

  #[inline(always)]
  fn schema<'r>(&'r self, _: Token) -> &'a Schema
  where
    'a: 'r,
  {
    self.schema
  }

  #[inline(always)]
  fn document<'r>(&'r self, _: Token) -> &'a ExecutableDocument<S>
  where
    'a: 'r,
  {
    self.document
  }

  #[inline(always)]
  fn lend(&self, _: Token) {}

  #[inline(always)]
  fn store<'r, T: ?Sized + 'a>(out: &'a T, _: Token) -> &'a T
  where
    Self: 'r,
    'a: 'r,
  {
    out
  }

  #[inline(never)]
  fn load<'r, T: ?Sized + 'a>(&'r self, stored: &'a T, _: Token) -> &'a T
  where
    'a: 'r,
  {
    core::hint::black_box(stored)
  }

  #[inline(always)]
  fn project<'r, T: ?Sized + 'a, U: ?Sized + 'a>(
    o: &'a T,
    f: impl for<'x> FnOnce(&'x T) -> &'x U,
    _: Token,
  ) -> &'a U
  where
    Self: 'r,
    'a: 'r,
  {
    f(o)
  }

  #[inline(always)]
  fn project_opt<'r, T: ?Sized + 'a, U: ?Sized + 'a>(
    o: &'a T,
    f: impl for<'x> FnOnce(&'x T) -> Option<&'x U>,
    _: Token,
  ) -> Option<&'a U>
  where
    Self: 'r,
    'a: 'r,
  {
    f(o)
  }

  #[inline(always)]
  fn project_slice<'r, T: ?Sized + 'a, U: 'a>(
    o: &'a T,
    f: impl for<'x> FnOnce(&'x T) -> &'x [U],
    _: Token,
  ) -> &'a [U]
  where
    Self: 'r,
    'a: 'r,
  {
    f(o)
  }

  #[inline(always)]
  fn each<'r, U: 'a>(o: &'a [U], _: Token) -> impl Iterator<Item = &'a U> + 'r
  where
    Self: 'r,
    'a: 'r,
  {
    o.iter()
  }

  #[inline(always)]
  fn same<T: ?Sized + 'a>(a: &'a T, b: &'a T, _: Token) -> bool {
    core::ptr::eq(a, b)
  }

  #[inline(always)]
  fn get<'r, T: ?Sized + 'a>(o: &'a T, _: Token) -> &'r T
  where
    Self: 'r,
    'a: 'r,
  {
    o
  }

  #[inline(always)]
  fn input_default<'r>(
    &'r self,
    args: smear_compiler::schema::Range32,
    at: usize,
    _: Token,
  ) -> Option<DefaultValue<'a>>
  where
    'a: 'r,
  {
    self.schema.input_default(args, at)
  }
}

/// The borrowed storage marker: a kept reference is a `&'h T`.
///
/// The default of every storage parameter, so that a value type generic over how it keeps
/// references is, at its default, exactly the type a borrowed executor has always lent.
pub struct Ref<'h>(PhantomData<&'h ()>);

impl<'h> Store<'h> for Ref<'h> {
  type Stored<T: ?Sized + 'h> = &'h T;
  type Default = DefaultValue<'h>;
}

#[cfg(target_has_atomic = "ptr")]
impl<'h> Store<'h> for Ptr {
  type Stored<T: ?Sized + 'h> = StoredPtr<T>;
  type Default = DefaultAt;
}

/// The process's holder brands, counted from zero. A holder's brand is taken once its construction
/// is sure to succeed, and every load checks it, in every build. Sessions count on a counter of
/// their own.
#[cfg(target_has_atomic = "ptr")]
static BRANDS: BrandCounter = BrandCounter::new(0);

#[cfg(target_has_atomic = "ptr")]
impl Brand {
  /// Takes a holder's brand from `counter`.
  ///
  /// # Panics
  ///
  /// When `counter` holds the last value: a holder's identity is never reused, so the count runs
  /// out rather than wraps, after 2⁶⁴ − 1 holders, which no process builds.
  fn next(counter: &BrandCounter) -> Self {
    let Some(brand) = Self::take(counter) else {
      panic!("hold: every holder brand of this process has been handed out");
    };
    brand
  }
}

/// A reference the owned holder lends for `'r`.
///
/// It dereferences to `T`. Its field is private and only this module builds one: from the
/// holder's three roots, from a load, through the projections and by `each`. A projection's
/// closure can return data its input does not reach only if that data is `'static`, because the
/// owned family is pinned at `'static` (the module's P1). So no code can have the holder keep a
/// reference into data that may be freed before the holder is.
#[cfg(target_has_atomic = "ptr")]
pub struct OwnedRef<'r, T: ?Sized> {
  r: &'r T,
  /// The brand of the holder this reference was lent by.
  brand: Brand,
}

// By hand, as for `StoredPtr`: a derive would bound `T: Clone`.
#[cfg(target_has_atomic = "ptr")]
impl<T: ?Sized> Clone for OwnedRef<'_, T> {
  #[inline]
  fn clone(&self) -> Self {
    *self
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<T: ?Sized> Copy for OwnedRef<'_, T> {}

#[cfg(target_has_atomic = "ptr")]
impl<T: ?Sized> core::ops::Deref for OwnedRef<'_, T> {
  type Target = T;

  #[inline]
  fn deref(&self) -> &T {
    self.r
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<T: ?Sized + fmt::Debug> fmt::Debug for OwnedRef<'_, T> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Debug::fmt(self.r, f)
  }
}

/// The source text given to [`Owned::new`] was not UTF-8.
#[cfg(target_has_atomic = "ptr")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct NotUtf8;

#[cfg(target_has_atomic = "ptr")]
impl fmt::Display for NotUtf8 {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("the source text is not UTF-8")
  }
}

#[cfg(target_has_atomic = "ptr")]
impl core::error::Error for NotUtf8 {}

/// The owned holder: a schema, a validated document and the text it was parsed from, each behind
/// an `Arc`, so that an executor can own them and outlive the call that built them.
///
/// Neither inline nor in a `Box`: an `Arc`'s pointee stays where it is when the holder moves,
/// which is what keeps a pointer into it valid. No `Clone`.
#[cfg(all(
  target_has_atomic = "ptr",
  not(any(graphql_proto_plant_inline_holder, graphql_proto_plant_box_holder))
))]
pub struct Owned<S> {
  schema: Arc<Schema>,
  document: Arc<ExecutableDocument<S>>,
  /// The source as the caller gave it: the third root, which owns the bytes `text` points at.
  /// Nothing reads it after the capture; it is kept for what it owns.
  #[allow(dead_code)]
  source: Arc<S>,
  /// The checked view of the source's bytes, captured once by [`Owned::new`].
  text: StoredPtr<str>,
  /// This holder's identity, which every reference it lends and every pointer kept from one
  /// carries.
  brand: Brand,
}

#[cfg(any(graphql_proto_plant_inline_holder, graphql_proto_plant_box_holder))]
pub use plants::Owned;

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static> Hold<'static, S> for Owned<S> {}

#[cfg(target_has_atomic = "ptr")]
impl<S: 'static> Raw<'static, S> for Owned<S> {
  type Out<'r, T: ?Sized + 'static>
    = OwnedRef<'r, T>
  where
    Self: 'r,
    'static: 'r;
  type Store = Ptr;
  type Lend<'r>
    = &'r Self
  where
    Self: 'r;

  #[inline]
  fn schema<'r>(&'r self, _: Token) -> OwnedRef<'r, Schema>
  where
    'static: 'r,
  {
    OwnedRef {
      r: &self.schema,
      brand: self.brand,
    }
  }

  #[inline]
  fn document<'r>(&'r self, _: Token) -> OwnedRef<'r, ExecutableDocument<S>>
  where
    'static: 'r,
  {
    OwnedRef {
      r: &self.document,
      brand: self.brand,
    }
  }

  #[inline]
  fn lend(&self, _: Token) -> &Self {
    self
  }

  /// The brand stored is the reference's, which is that of the holder it was lent by, so a
  /// reference lent by one holder and stored through another still fails the other's `load`.
  #[inline]
  fn store<'r, T: ?Sized + 'static>(out: OwnedRef<'r, T>, _: Token) -> StoredPtr<T>
  where
    Self: 'r,
    'static: 'r,
  {
    StoredPtr {
      ptr: NonNull::from(out.r),
      brand: out.brand,
    }
  }

  #[inline]
  fn load<'r, T: ?Sized + 'static>(&'r self, stored: StoredPtr<T>, _: Token) -> OwnedRef<'r, T>
  where
    'static: 'r,
  {
    self.check_brand(stored.brand);
    OwnedRef {
      // SAFETY: `NonNull::as_ref` needs a pointer to a live, initialised `T` that nothing mutates,
      // and nothing mutably borrows, for `'r`.
      //
      // - P2, checked on the line above in every build: `stored` carries this holder's brand,
      //   which no other holder of the process is given. So `stored` was made by `store` from an
      //   `OwnedRef` this holder lent, whatever the caller did with it in between.
      // - P1: such an `OwnedRef` is built only from this holder's three roots, by a load, through
      //   the projections, or by `each`. This impl is at `'static` alone, so every `T` and `U` a
      //   projection runs over is `'static`: its closure is granted no implied bound to return a
      //   shorter-lived capture under, and returns data its input reaches, or `'static` data. So
      //   `stored` points into data one of this holder's `Arc`s owns, or into data that is never
      //   freed.
      // - P3: `&'r self` keeps this holder, and with it its `Arc`s, alive for `'r`.
      // - P4: the holder never mutably borrows, writes, moves or drops a pointee while it lives,
      //   and a pointee's own interior mutability cannot reach what it has lent.
      // - P5: an `Arc`'s pointee does not move, and is not retagged, when the holder moves.
      r: unsafe { stored.ptr.as_ref() },
      brand: self.brand,
    }
  }

  #[inline]
  fn project<'r, T: ?Sized + 'static, U: ?Sized + 'static>(
    o: OwnedRef<'r, T>,
    f: impl for<'x> FnOnce(&'x T) -> &'x U,
    _: Token,
  ) -> OwnedRef<'r, U>
  where
    Self: 'r,
    'static: 'r,
  {
    OwnedRef {
      r: f(o.r),
      brand: o.brand,
    }
  }

  #[inline]
  fn project_opt<'r, T: ?Sized + 'static, U: ?Sized + 'static>(
    o: OwnedRef<'r, T>,
    f: impl for<'x> FnOnce(&'x T) -> Option<&'x U>,
    _: Token,
  ) -> Option<OwnedRef<'r, U>>
  where
    Self: 'r,
    'static: 'r,
  {
    f(o.r).map(|r| OwnedRef { r, brand: o.brand })
  }

  #[inline]
  fn project_slice<'r, T: ?Sized + 'static, U: 'static>(
    o: OwnedRef<'r, T>,
    f: impl for<'x> FnOnce(&'x T) -> &'x [U],
    _: Token,
  ) -> OwnedRef<'r, [U]>
  where
    Self: 'r,
    'static: 'r,
  {
    OwnedRef {
      r: f(o.r),
      brand: o.brand,
    }
  }

  #[inline]
  fn each<'r, U: 'static>(
    o: OwnedRef<'r, [U]>,
    _: Token,
  ) -> impl Iterator<Item = OwnedRef<'r, U>> + 'r
  where
    Self: 'r,
    'static: 'r,
  {
    let brand = o.brand;
    o.r.iter().map(move |r| OwnedRef { r, brand })
  }

  #[inline]
  fn same<T: ?Sized + 'static>(a: StoredPtr<T>, b: StoredPtr<T>, _: Token) -> bool {
    core::ptr::eq(a.ptr.as_ptr(), b.ptr.as_ptr())
  }

  #[inline]
  fn get<'r, T: ?Sized + 'static>(o: OwnedRef<'r, T>, _: Token) -> &'r T
  where
    Self: 'r,
    'static: 'r,
  {
    o.r
  }

  /// Safe: verifies that `self.schema` declares a default at `(args, at)` and refuses (`None`)
  /// when `at` does not fit `u32`, recording only `(args, at)` coordinates in `DefaultAt` with no
  /// pointer and no `unsafe`.
  #[inline]
  fn input_default<'r>(
    &'r self,
    args: smear_compiler::schema::Range32,
    at: usize,
    _: Token,
  ) -> Option<DefaultAt>
  where
    'static: 'r,
  {
    let at_u32 = u32::try_from(at).ok()?;
    self.schema.input_default(args, at)?;
    Some(DefaultAt::new(args, at_u32))
  }
}

/// Checks a source's bytes and keeps the checked view, once the source is in the `Arc` it will live
/// in, and only then takes the holder's brand from `brands`: a refused source spends none.
///
/// It sees the source only inside that `Arc`, so it cannot run before the value is at its final
/// address: the order is this signature's. `as_ref` is called here once, for the holder's whole
/// life, and `core::str::from_utf8` hands back the bytes it was given, so the view is of bytes the
/// source lent under a shared borrow, inside the `Arc`'s pointee or reached through it. That view,
/// stamped with the brand, is the holder's third root, and the one owned reference built here.
#[cfg(all(
  target_has_atomic = "ptr",
  not(any(
    graphql_proto_plant_inline_holder,
    graphql_proto_plant_box_holder,
    graphql_proto_plant_capture_before_arc
  ))
))]
fn capture<S: AsRef<[u8]> + 'static>(
  source: &Arc<S>,
  brands: &BrandCounter,
) -> Result<(StoredPtr<str>, Brand), NotUtf8> {
  let text = core::str::from_utf8(<S as AsRef<[u8]>>::as_ref(&**source)).map_err(|_| NotUtf8)?;
  let brand = Brand::next(brands);
  let root = OwnedRef { r: text, brand };
  Ok((<Owned<S> as Raw<'_, S>>::store(root, TOKEN), brand))
}

#[cfg(target_has_atomic = "ptr")]
impl<S: AsRef<[u8]> + 'static> Owned<S> {
  /// Creates the holder over a validated document, the schema it was validated against, and the
  /// source text it was parsed from.
  ///
  /// The source is kept as given, behind an `Arc` of its own, and its bytes are checked to be
  /// UTF-8 once, here: [`source`](Self::source) lends that checked view without reading the source
  /// again. That the text is the one the document was parsed from is the caller's to keep. Another
  /// text gives wrong lines and columns in a response, and nothing worse.
  ///
  /// `S` is `'static`: the holder owns its source, as it owns its schema and its document. A
  /// document over borrowed text is held by [`Borrowed`].
  ///
  /// # Errors
  ///
  /// [`NotUtf8`] when the source's bytes are not UTF-8.
  ///
  /// # Panics
  ///
  /// When the process has already built 2⁶⁴ − 1 holders. A holder's identity is never reused, so
  /// the count would run out rather than wrap, though no process builds that many. A refused
  /// construction spends none.
  #[cfg(not(any(
    graphql_proto_plant_inline_holder,
    graphql_proto_plant_box_holder,
    graphql_proto_plant_capture_before_arc
  )))]
  pub fn new(
    schema: Arc<Schema>,
    document: Arc<ExecutableDocument<S>>,
    source: S,
  ) -> Result<Self, NotUtf8> {
    // Into its `Arc` first, then the capture: a pointer into the value can only be taken once the
    // value is where it stays.
    let source = Arc::new(source);
    let (text, brand) = capture(&source, &BRANDS)?;
    Ok(Self {
      schema,
      document,
      source,
      text,
      brand,
    })
  }

  /// Returns the source text, as [`new`](Self::new) checked it: a pointer load, with no walk and
  /// no second look at the source.
  ///
  /// Debug and Miri builds check the bytes are still UTF-8, a premise the holder already proves;
  /// release builds do not.
  #[cfg(not(graphql_proto_plant_rederive_source))]
  pub fn source(&self) -> &str {
    let text = <Self as Raw<'_, S>>::get(<Self as Raw<'_, S>>::load(self, self.text, TOKEN), TOKEN);
    #[cfg(any(debug_assertions, miri))]
    assert!(
      core::str::from_utf8(text.as_bytes()).is_ok(),
      "hold: the source text is no longer the UTF-8 the holder checked"
    );
    text
  }
}

#[cfg(target_has_atomic = "ptr")]
impl<S> Owned<S> {
  /// Returns the schema this holder was built with.
  ///
  /// A shared reference into the holder's own `Arc`, for as long as the holder is borrowed.
  #[inline]
  pub fn schema(&self) -> &Schema {
    &self.schema
  }

  /// Returns the validated document this holder was built with.
  ///
  /// A shared reference into the holder's own `Arc`, for as long as the holder is borrowed.
  #[inline]
  pub fn document(&self) -> &ExecutableDocument<S> {
    &self.document
  }

  /// Refuses, in every build, a pointer kept through another holder.
  ///
  /// Equal brands say the pointer was kept from a reference this holder lent, so it points into
  /// this holder's own data, and the caller's borrow of this holder keeps that data alive: the
  /// identity and the liveness `load` needs. No two holders of a process share a brand, so a
  /// dropped holder's pointer matches no holder built after it.
  #[cfg(not(graphql_proto_plant_unchecked_load))]
  #[inline]
  fn check_brand(&self, brand: Brand) {
    assert!(
      brand == self.brand,
      "hold: a reference kept through one holder was loaded through another"
    );
  }
}
