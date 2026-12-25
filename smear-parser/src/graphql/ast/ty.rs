use core::{alloc::Allocator, mem::needs_drop};
use std::{alloc::Global, boxed::Box, rc::Rc, sync::Arc, vec::Vec};

use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan as Span,
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use crate::value::{Nestable, Sealed, node_traits};

pub use crate::ty::{ListType, NamedType};

/// The pointer the `List` arm holds its element behind, and the two traits that decide what may
/// stand in it.
///
/// Re-exported here because [`Nest`] is the payload type of a public variant, so it reaches a
/// consumer's `match` whether or not they name it. It derefs to the [`ListType`] the arm used to
/// hold directly, which is why nothing that reads one had to change; what it adds is the iterative
/// release. Both traits are sealed.
pub use crate::value::{Nest, NestPtr, NewNestPtr, SoleNestPtr};

macro_rules! ty {
  // The last two are where the containers of the tree would have their memory from, and the type that
  // says so: an allocator of the tree's own, which is a parameter, or the heap of the program.
  ($(
    $(#[$meta:meta])*
    $name:ident<Name $(, $alloc:ident)?>: $ty:ty, $memory:ty
  );+ $(;)?) => {
      $(
        $(#[$meta])*
        ///
        /// # This enum declares no `Drop`, and that is load-bearing
        ///
        /// Releasing a deeply nested one used to abort the process, one native frame per level, and
        /// no parse was needed to build one: `From<ListType<Self>>` is public, so a caller can
        /// grow the chain in a loop and merely leaving scope was enough. The repair is [`Nest`],
        /// the pointer the `List` arm holds its element behind — **not** a `Drop` on this enum,
        /// which `E0509` would have charged every by-value `unwrap_*` and `try_unwrap_*` for, and
        /// which for this shape could not have been written at all. `Nest`'s own documentation
        /// derives why. Everything `derive_more` generated before is generated now.
        ///
        /// [`Nestable`] below is how the release reaches this enum's child. It reaches every
        /// child the *grammar* can put in a recursive position; it does not reach a node a caller
        /// stored in `Name`, for which see [`Nested`](crate::value::Nested)'s own documentation and
        /// `al8n/smear#176`.
        ///
        /// # What it does not repair
        ///
        /// `Drop` is one of four generated impls that descend one frame per level; the derived
        /// `Debug`, `Clone` and `PartialEq` still do. **This removes the only one of the four that
        /// fires without a call being made** — release happens to whoever holds the value, on scope
        /// exit, on unwind, in a caller's teardown of a collection, and it can be neither caught nor
        /// refused. The other three are chosen calls, and repairing them would land on this same
        /// pointer rather than on this enum.
        ///
        /// What standing [`Nest`] in the arm cost those three was measured on the [`Box`] member of
        /// this family in both profiles — the other two clone by refcount and so have no deep
        /// `Clone` to charge — and `value/nesting.rs`'s header has the table: **nothing in
        /// release**, where the forwarding impls inline away and `==` is not bounded by a stack at
        /// all, and in a debug build an unchanged `{:?}` ceiling against about 6% off `clone` and
        /// 17% off `==`.
        #[derive(From, IsVariant, Unwrap, TryUnwrap)]
        #[unwrap(ref, ref_mut)]
        #[try_unwrap(ref, ref_mut)]
        pub enum $name<Name $(, $alloc: Allocator = Global)?> {
          /// A named type referencing a schema-defined type.
          Name(NamedType<Name>),

          /// A list type containing elements of another type.
          List(Nest<$ty>),
        }

        impl<Name $(, $alloc: Allocator)?> Sealed for $name<Name $(, $alloc)?> {}

        impl<Name $(, $alloc: Allocator)?> Nestable for $name<Name $(, $alloc)?> {
          /// The type tree: rank 1. It holds no value node and no selection.
          const RANK: u8 = 1;

          const DROPS_PAYLOADS: bool = needs_drop::<(Name, $memory)>();

          type Alloc = $memory;
          type Children = Vec<Self, $memory>;

          /// There is no container to give: a type nests through its pointer alone.
          #[inline]
          fn unlink(&mut self) -> Option<Vec<Self, $memory>> {
            loop {
              let child = match self {
                // Holds no type of this crate's own. What it does hold is `Name` — at the crate's own
                // instantiation a source-slice name, and at a caller's whatever the caller chose,
                // including a node this loop cannot reach (al8n/smear#176).
                Self::Name(_) => return None,
                // There is none only when the pointer is shared and another owner remains, which is
                // the one case with nothing below it to release yet.
                Self::List(nest) => nest.take()?.into_components().ty,
              };
              *self = child;
            }
          }

          #[inline]
          fn relink(&mut self, children: Vec<Self, $memory>) -> Option<Vec<Self, $memory>> {
            Some(children)
          }
        }

        impl<Name $(, $alloc: Allocator)?> Sealed for ListType<$name<Name $(, $alloc)?>> {}

        /// The pointee side of the same walk: a list carrier is a span, an element and `required`,
        /// and only the element, its `ty`, holds a type.
        impl<Name $(, $alloc: Allocator)?> Nestable for ListType<$name<Name $(, $alloc)?>> {
          /// The type tree: rank 1. It holds no value node and no selection.
          const RANK: u8 = 1;

          const DROPS_PAYLOADS: bool = <$name<Name $(, $alloc)?> as Nestable>::DROPS_PAYLOADS;

          type Alloc = $memory;
          type Children = Vec<$name<Name $(, $alloc)?>, $memory>;

          #[inline]
          fn unlink(&mut self) -> Option<Self::Children> {
            self.ty_mut().unlink()
          }

          #[inline]
          fn relink(&mut self, children: Self::Children) -> Option<Self::Children> {
            self.ty_mut().relink(children)
          }
        }

        /// The pointer comes from the heap of the program. One in another memory is made there, and stands
        /// in the arm by [`Nest::from_pointer`].
        impl<Name> From<ListType<Self>> for $name<Name> {
          #[inline]
          fn from(ty: ListType<Self>) -> Self {
            Self::List(Nest::new(ty))
          }
        }

        impl<Name $(, $alloc: Allocator)?> AsSpan<Span> for $name<Name $(, $alloc)?> {
          #[inline]
          fn as_span(&self) -> &Span {
            match self {
              Self::Name(ty) => ty.span(),
              Self::List(ty) => ty.span(),
            }
          }
        }

        impl<Name $(, $alloc: Allocator)?> IntoSpan<Span> for $name<Name $(, $alloc)?> {
          #[inline]
          fn into_span(self) -> Span {
            match self {
              Self::Name(ty) => ty.into_span(),
              Self::List(ty) => *ty.span(),
            }
          }
        }

        impl<Name $(, $alloc: Allocator)?> $name<Name $(, $alloc)?> {
          /// Returns whether this type reference is non-null.
          #[inline]
          pub fn required(&self) -> bool {
            match self {
              Self::Name(ty) => ty.required(),
              Self::List(ty) => ty.required(),
            }
          }
        }
      )*
  };
}

ty!(
  /// GraphQL type using `Box` for recursive list types.
  Type<Name, A>: Box<ListType<Self>, A>, A;
  /// GraphQL type using `Rc` for recursive list types with reference counting.
  #[derive(Debug, Clone, PartialEq, Eq)]
  RcType<Name>: Rc<ListType<Self>>, Global;
  /// GraphQL type using `Arc` for recursive list types with atomic reference counting.
  #[derive(Debug, Clone, PartialEq, Eq)]
  ArcType<Name>: Arc<ListType<Self>>, Global;
);

node_traits!(
  Type<Name, A>,
  [Name] in A,
  [Debug, Clone, PartialEq, Eq],
  { enum Name, List }
);
