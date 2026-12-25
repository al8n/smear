//! GraphQLx selection and field AST aliases.

use core::alloc::Allocator;
use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use std::alloc::Global;
use tokora::{
  SimpleSpan,
  span::{AsSpan, IntoSpan},
};

use super::{Arguments, Directives, FragmentTypePath, Name, Nested, Type, TypePath};
use crate::value::{Absent, NestNode, Nestable, Sealed, Worklist, node_traits};

/// A GraphQLx field alias (`Name :`).
pub type Alias<S, Span = SimpleSpan> = crate::selection::Alias<Name<S, Span>, Span>;

/// A GraphQLx fragment type condition with a path and optional type arguments.
pub type TypeCondition<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::selection::TypeCondition<TypePath<S, Span, A, Ty>, Span>;

/// A named GraphQLx fragment spread with a path and optional type arguments.
pub type FragmentSpread<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::selection::FragmentSpread<FragmentTypePath<S, Span, A, Ty>, Directives<S, Span, A>, Span>;

/// An inline GraphQLx fragment.
pub type InlineFragment<S, Span = SimpleSpan, A = Global, Ty = Type<S, Span, A>> =
  crate::selection::InlineFragment<
    TypeCondition<S, Span, A, Ty>,
    Directives<S, Span, A>,
    SelectionSet<S, Span, A>,
    Span,
  >;

/// A GraphQLx selection set containing one or more selections.
///
/// The container defaults to [`Nested`] rather than a `Vec`, and that is where the release of a
/// deeply nested selection lives: an [`InlineFragment`] owns another `SelectionSet` and a [`Field`]
/// owns an optional one, so a caller who grows the chain in a loop — every constructor these
/// carriers need is public — built something whose `Drop` glue descended one native frame per level
/// and aborted the process on the way out. [`Nested`]'s own documentation states the mechanism and
/// what it does and does not cover.
pub type SelectionSet<
  S,
  Span = SimpleSpan,
  A = Global,
  Container = Nested<Selection<S, Span, A>, A>,
> = crate::selection::SelectionSet<Selection<S, Span, A>, Span, Container>;

/// A GraphQLx selection.
#[derive(From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Selection<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A field selection.
  Field(Field<S, Span, A>),
  /// A named fragment spread.
  FragmentSpread(FragmentSpread<S, Span, A>),
  /// An inline fragment.
  InlineFragment(InlineFragment<S, Span, A>),
}

node_traits!(
  Selection<S, Span, A>,
  [S, Span] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Field, FragmentSpread, InlineFragment }
);

impl<S, Span, A: Allocator> Sealed for Selection<S, Span, A> {}

/// How the release reaches a selection's children.
///
/// The recursive positions are the two selection sets — a field's optional one and an inline
/// fragment's required one — and they are the only children handed over. Everything else an arm
/// owns is released with the selection: a name, a type condition, an argument list and a directive
/// list hold *values* and *types*, never a selection, and both of those already carry their own
/// iterative release. What they can still own is a node a caller stored in `S` or in `Span`, which
/// no implementation of this trait can hand over — see [`Nested`]'s documentation and
/// `al8n/smear#176`.
///
/// The match has no wildcard arm even though this enum is `#[non_exhaustive]`, which it can do
/// because the impl is inside the defining crate: a fourth variant is a compile error here rather
/// than a silent return to recursing.
// ── THE RANK EDGES, ASSERTED ────────────────────────────────────────────────────────────────────
//
// A selection hands over only the nested selection sets. Everything else is dropped with it, **in
// place**: the alias and the name are leaves; the arguments and directives hold `InputValue` nodes;
// and an inline fragment's type condition holds a `Type` node. This dialect therefore has edges into
// both lower trees.
//
// The invariant on `Nestable::unlink` says why that is allowed: a node of a *lower-ranked*
// tree releases iteratively on its own, so dropping one here costs *this* release O(1) native
// frames however deep it is — its recursive positions sit behind its own containers, not behind
// this call. (A caller's own payload destructor is a separate cost that `Leaf` does not bound;
// see `Nestable::unlink`.)
//
// Both directions are checked rather than trusted. One concrete instantiation each is enough:
// `RANK` does not depend on the payload parameters.
const _: () = assert!(
  <super::InputValue<&'static str> as Nestable>::RANK < <Selection<&'static str> as Nestable>::RANK,
  "a selection drops value nodes in place, so the value tree must rank below the selection tree",
);

const _: () = assert!(
  <Type<&'static str> as Nestable>::RANK < <Selection<&'static str> as Nestable>::RANK,
  "a selection drops a type condition in place, so the type tree must rank below the selection tree",
);

impl<S, Span, A: Allocator> Nestable for Selection<S, Span, A> {
  /// The selection tree: rank 2. It drops value nodes (arguments, directives) and, in
  /// GraphQLx, a type node (a type condition) in place — see the assertions above.
  const RANK: u8 = 2;

  type Node = Self;
  type Alloc = A;

  #[inline]
  fn unlink(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      Self::Field(field) => {
        if let Some(set) = field.selection_set_mut() {
          worklist.adopt(set.selections_mut());
        }
      }
      // A spread names a fragment; the selections it stands for are the fragment definition's.
      Self::FragmentSpread(_) => {}
      Self::InlineFragment(fragment) => {
        worklist.adopt(fragment.selection_set_mut().selections_mut());
      }
    }
  }

  #[inline]
  fn keep(&mut self, worklist: &mut Worklist<Self>) {
    match self {
      Self::Field(field) => {
        if let Some(set) = field.selection_set_mut() {
          worklist.leave(set.selections_mut());
        }
      }
      Self::FragmentSpread(_) => {}
      Self::InlineFragment(fragment) => {
        worklist.leave(fragment.selection_set_mut().selections_mut());
      }
    }
  }
}

/// A selection's children are selections, and a selection set holds them directly. Neither carrier
/// lane exists here: an object field and a map entry are *value* carriers.
impl<S, Span, A: Allocator> NestNode for Selection<S, Span, A> {
  type Field = Absent<Self>;
  type Entry = Absent<Self>;
}

impl<S, Span, A: Allocator> Selection<S, Span, A> {
  /// Returns the complete selection span.
  #[inline]
  pub const fn span(&self) -> &Span {
    match self {
      Self::Field(field) => field.span(),
      Self::FragmentSpread(spread) => spread.span(),
      Self::InlineFragment(fragment) => fragment.span(),
    }
  }
}

impl<S, Span, A: Allocator> AsSpan<Span> for Selection<S, Span, A> {
  #[inline]
  fn as_span(&self) -> &Span {
    self.span()
  }
}

impl<S, Span, A: Allocator> IntoSpan<Span> for Selection<S, Span, A> {
  #[inline]
  fn into_span(self) -> Span {
    match self {
      Self::Field(field) => field.into_span(),
      Self::FragmentSpread(spread) => spread.into_span(),
      Self::InlineFragment(fragment) => fragment.into_span(),
    }
  }
}

/// A GraphQLx field (`Alias? Name Arguments? Directives? SelectionSet?`).
pub type Field<S, Span = SimpleSpan, A = Global> = crate::selection::Field<
  Alias<S, Span>,
  Name<S, Span>,
  Arguments<S, Span, A>,
  Directives<S, Span, A>,
  SelectionSet<S, Span, A>,
  Span,
>;
