//! The combinator substrate: the generic vocabulary every parser atom is built from.
//!
//! # The Lego rule
//!
//! Atoms are Lego bricks. A brick knows the shape of its studs, never the colour
//! of the wall it ends up in. Concretely, code in this module and every atom
//! layered on top of it speaks only the *generic* vocabulary:
//!
//! - a context `C`, tokora's one name for a lexer, an error, an emitter and a language,
//! - the token *capability* traits that the lexer's tokens satisfy, and the marks that its kinds
//!   can be made of.
//!
//! It never names a concrete `SyntacticToken`, a concrete `SyntacticLexer`, or a
//! dialect error type. Those are studs the *consumer* plugs in when it picks a
//! context; keeping them out of the atoms is what lets one atom
//! serve GraphQL and GraphQL-like dialects over `str` and `[u8]` alike.
//!
//! [`SliceOf`] names the projection atoms reach for constantly, the source slice a lexer yields,
//! without spelling out the nested associated-type path each time.
//!
//! [`Equivalent`] is re-exported as the house
//! cross-flavor comparison trait, so a dispatch can byte-compare a source slice
//! against a spelling (`slice.equivalent("true")`) without an `AsRef<[u8]>`
//! detour that pins the source representation.
//!
//! A composite node takes the span from its first token's start to its last committed token's end:
//! `inp.here()` before the first, and `inp.since(start)` behind the last.

#[cfg(all(
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
mod enclosed;
#[cfg(all(
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
mod memory;
/// The same over the input layer that tokora replaces, for the productions that stand on it still.
#[doc(hidden)]
pub mod old;
mod token;

#[cfg(all(
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
pub(crate) use enclosed::{Enclosed, enclosed, not_closed};
#[cfg(all(any(feature = "std", feature = "alloc"), feature = "graphqlx"))]
pub(crate) use memory::list_of;
#[cfg(all(
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]
pub(crate) use memory::{list, make_room, nest};
pub use old::FromExpressionRefusals;
pub use smear_lexer::tk::SliceOf;
pub use token::*;
pub use tokora::utils::Equivalent;

#[cfg(all(test, any(feature = "std", feature = "alloc")))]
mod tests;
