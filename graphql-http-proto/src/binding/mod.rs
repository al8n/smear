//! Principal-binding tokens: [`Ticket`] and [`SchemaClass`].
//!
//! Neither type exposes a constructor, public field, `Default`, `From`, or `serde` implementation,
//! so only this module can mint one.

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
