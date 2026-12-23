//! The principal binding: under which principal, class and schema an operation runs.
//!
//! The application answers each HTTP exchange, and each WebSocket's `connection_init`, with a
//! principal, and the principal names its class. An operation has to run under exactly that
//! principal, against that class's schema, within that class's budgets, and it may not begin once
//! that answer has expired. A slip here runs one client's operation with another's authority, so
//! the pairing is a fact of construction and not of care. Each step from the question to the open
//! operation is a value with private fields, made in one place out of the value before it:
//!
//! | value | made by | out of |
//! |---|---|---|
//! | `Pending` | `Ops::authenticate` | the ticket of the question it queues in the same call |
//! | `Authenticated` | `authenticated` | a `Pending`, and the answer that names its ticket |
//! | `BoundHandle` | `bind` | an `Authenticated`, and the class its principal names, asked once |
//! | `Prepared` | `Ops::prepare` | a `BoundHandle`, and a request that is valid under it |
//! | `RequestContext` | `Ops::open` | the `Prepared` it opens, and nothing else |
//!
//! None of them is `Clone` or `Default`, and neither [`Ticket`] nor [`SchemaClass`] has a
//! constructor, a public field, a `Default`, a `From` or a `serde` implementation. Resolvers run
//! under a `RequestContext` alone, so a session built anywhere else could run none of the
//! application's.
//!
//! # What the types do not prove
//!
//! **Taken as given by `Ops::prepare`**: that the reserved operation, the handle, the request and
//! the transport it is handed belong to one exchange. They are one value from there on, and this
//! call is where a mistake would pair one client's request with another's principal. Two things
//! are as true as those arguments:
//! - that a `GET` carries no mutation, which is judged by the transport given;
//! - that the head a resolver reads is the one the application authenticated, since the head comes
//!   with the request and not with the answer.
//!
//! **Read from the source**, by the binding census of `ci/source_census`:
//! - the session's types are named only here, apart from `Owned` in `Handler`'s bound, so a
//!   connection has one session and one space of operation ids;
//! - the machine makes up no answer: it never calls the constructor of `Authorized`, which is the
//!   one place that writes one out, and it redeems one only in `Connection::handle_authenticated`;
//! - only the connection's constructors build an `Ops`, so its tickets are counted once.
//!
//! **Kept by the connection**, and by nothing here:
//! - a `Pending` is dropped with the exchange or the socket that asked, so a late answer finds
//!   nothing to redeem;
//! - a `BoundHandle` ends with its exchange, so a kept-alive connection hands nothing on;
//! - a close and a revocation drop every operation that has not opened, after which nothing can
//!   open it. A revocation leaves no mark here, so a handle that is kept past one still prepares;
//! - an operation that is open when its principal expires or is revoked is ended, or is left to
//!   finish. The binding reads an expiry for whoever asks and ends nothing. `Ops::open` reads one
//!   for itself, so that nothing begins past it;
//! - a mutation that has begun keeps its own share when its client goes, for the time it was given.
//!   The connection keeps no ticket for it then, so a revocation names nothing, and no expiry is
//!   asked about.
//!
//! **The application's**: that a principal's class is the right one for its credential, and that
//! its `SchemaSet` holds the right schema for each class.

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod mint;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) use mint::{
  AuthRefused, Authenticated, BoundHandle, Misconfigured, OpenRefused, Ops, Pending,
  PrepareRefused, Prepared, Term, Transport, authenticated, bind,
};
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub use mint::{Authorized, ClassConfig, Expiry, RequestContext, SchemaSet};

/// An authentication ticket, minted when the machine asks the application to authenticate an HTTP
/// exchange or a WebSocket `connection_init`.
///
/// It is redeemed only with the matching pending authentication state, and is carried on the
/// resulting bound principal so `handle_revoke` can target it. It names its connection beside its
/// place in that connection's count, so no two connections of a process mint equal tickets, and an
/// answer handed to the wrong connection redeems nothing there. Its fields are private and there is
/// no public constructor, `Default`, `From`, or `serde` implementation.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Ticket {
  /// The connection's number: which of the process's counters gave it, and at what count.
  #[allow(dead_code, reason = "minted by the principal binding's ticket counter")]
  connection: (usize, u64),
  /// How many tickets the connection had minted before this one.
  #[allow(dead_code, reason = "minted by the principal binding's ticket counter")]
  count: u64,
}

/// An opaque handle identifying one schema and policy class inside a schema set.
///
/// It pairs the schema set's identity with the class's index within that set, so a handle from one
/// set names nothing in another, and a principal that brings one is refused. Its fields are private
/// and there is no public constructor, `Default`, `From`, or `serde` implementation.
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
