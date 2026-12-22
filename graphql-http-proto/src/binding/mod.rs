//! The principal binding: under which principal, class and schema an operation runs.
//!
//! The application answers each HTTP exchange, and each WebSocket's `connection_init`, with a
//! principal, and the principal names its class. An operation has to run under exactly that
//! principal, against that class's schema, within that class's budgets, and no longer than that
//! answer's expiry allows. A slip here runs one client's operation with another's authority, so the
//! pairing is a fact of construction and not of care. Each step from the question to the open
//! operation is a value with private fields, made in one place out of the value before it:
//!
//! | value | made by | out of |
//! |---|---|---|
//! | `Pending` | `Ops::authenticate` | the ticket of the question it queues in the same call |
//! | `Authenticated` | `authenticated` | a `Pending`, and the answer that names its ticket |
//! | `BoundHandle` | `bind` | an `Authenticated`, and the class its principal names, asked once |
//! | `Validated` | `validate` | a `Parsed` document, and the `BoundHandle` it is valid under |
//! | `Prepared` | `prepare` | a `Validated`, its reserved operation and its transport |
//! | `RequestContext` | `Ops::open` | the `Prepared` it opens, and nothing else |
//!
//! None of them is `Clone` or `Default`, and neither [`Ticket`] nor [`SchemaClass`] has a
//! constructor, a public field, a `Default`, a `From` or a `serde` implementation. Resolvers run
//! under a `RequestContext` alone, so a session built anywhere else could run none of the
//! application's.
//!
//! # What the types do not prove
//!
//! **Read from the source**, by the binding census of `ci/source_census`:
//! - the session's types are named only here, apart from `Owned` in `Handler`'s bound, so a
//!   connection has one session and one space of operation ids;
//! - the machine makes up no answer: it builds no `Authorized`, and it redeems one only in
//!   `Connection::handle_authenticated`;
//! - only the connection's constructors build an `Ops`, so its tickets are counted once.
//!
//! **Kept by the connection**, and by nothing here:
//! - a `Pending` is dropped with the exchange or the socket that asked, so a late answer finds
//!   nothing to redeem;
//! - a `BoundHandle` ends with its exchange, so a kept-alive connection hands nothing on;
//! - a close, a revocation and an expiry drop every operation that has not opened;
//! - every call reads the wall clock against the current expiry.
//!
//! **The application's**: that a principal's class is the right one for its credential, and that
//! its `SchemaSet` holds the right schema for each class.

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod mint;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) use mint::{
  AuthRefused, Authenticated, BoundHandle, Misconfigured, Ops, Parsed, Pending, Prepared,
  Transport, Validated, authenticated, bind, parse, prepare, validate,
};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub use mint::{Authorized, ClassConfig, Expiry, RequestContext, SchemaSet};

/// A per-connection authentication ticket minted when the machine asks the application to
/// authenticate an HTTP exchange or a WebSocket `connection_init`.
///
/// A ticket is redeemed only with the matching pending authentication state, and is carried on the
/// resulting bound principal so `handle_revoke` can target it. Its field is private and there is
/// no public constructor, `Default`, `From`, or `serde` implementation.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Ticket(
  #[allow(dead_code, reason = "minted by the principal binding's ticket counter")] u64,
);

/// An opaque handle identifying one schema and policy class inside a schema set.
///
/// It pairs the schema set's identity with the class's index within that set, so a handle from one
/// set cannot index another and cannot fall out of range for its own. Its fields are private and
/// there is no public constructor, `Default`, `From`, or `serde` implementation.
#[derive(Clone, Copy)]
pub struct SchemaClass {
  #[allow(
    dead_code,
    reason = "minted and read by the principal binding's schema set"
  )]
  set: u64,
  #[allow(
    dead_code,
    reason = "minted and read by the principal binding's schema set"
  )]
  index: u32,
}

#[cfg(all(test, feature = "std"))]
mod tests;
