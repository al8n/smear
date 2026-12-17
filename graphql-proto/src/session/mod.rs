//! A connection's operations, and the one op-id space they share for the connection's whole life.
//!
//! An op is one GraphQL operation: an HTTP exchange's request, an SSE stream, or a
//! graphql-transport-ws subscription. The session identifies each by an [`OpId`], minted when the
//! op is reserved, and routes a resolver's late answer back to it through a [`ResolveToken`].
//! Neither can be made outside the session, and the session never mints the same id twice, so an
//! answer for an op that has ended lands in no other op. Each id also carries its session's brand,
//! so one handed to another session lands in none of its ops either: that session panics.

// Nothing in the crate calls the slab but its own tests yet, so outside a test build with `std`,
// the build that compiles them, its unused items are allowed. The allowance goes when the session
// calls the slab.
#[cfg_attr(not(all(test, feature = "std")), allow(dead_code))]
mod slots;

pub use slots::{OpId, ReserveRefusal, ResolveToken};
