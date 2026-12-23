//! Application-facing traits and authentication denial types.

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use core::fmt;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use std::boxed::Box;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use ::fulmar::proto::http_semantics::grammar::validate_field_value;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use bytes_1::Bytes;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use graphql_proto::{
  json::{Error as JsonError, Json},
  session::{Resolve, Space},
};

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
use crate::RequestContext;
use crate::SchemaClass;

/// An authenticated principal bound to an HTTP exchange or a WebSocket connection.
pub trait Principal {
  /// The schema and policy class under which this principal's operations run.
  fn class(&self) -> SchemaClass;

  /// The key identifying which spool share this principal's spooled uploads draw on.
  ///
  /// Principals with equal keys share one spool share, so every connection an application maps to
  /// the same principal counts against one share.
  fn share_key(&self) -> &[u8];
}

/// Serialises an application's leaf values into a GraphQL JSON response sink.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub trait WriteLeaf: Space {
  /// Writes one leaf `value` into `json`.
  ///
  /// # Errors
  ///
  /// Returns any [`JsonError`] reported by `json` (for example, when the sink refuses the write or
  /// when a floating-point value is not finite).
  fn write_leaf<W: fmt::Write>(
    &self,
    value: &Self::Value,
    json: &mut Json<W>,
  ) -> Result<(), JsonError>;
}

/// Type-level bundle of an application's GraphQL value, space, principal, and peer types.
///
/// None of them has to be `Send`. The machine does all its work inside the calls to it, so they
/// stay on the thread of its driver. A driver that moves a connection between threads asks for that
/// itself: a value and a space that are `Send`, and a principal that is `Send` and `Sync`.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub trait App: 'static {
  /// The application's GraphQL value representation.
  type Value: Clone;
  /// Per-operation value space returned by the handler for variable coercion, execution, and leaf
  /// serialisation.
  type Space: Space<Value = Self::Value> + WriteLeaf;
  /// The authenticated principal bound to each HTTP exchange or WebSocket connection.
  type Principal: Principal + Clone;
  /// Transport-level peer identity attached by the driver beside authentication inputs.
  type Peer: Clone;
}

/// What the application does for each operation: it says where the operation's values live, and it
/// resolves the operation's fields.
///
/// The resolver is the supertrait, [`Resolve`]. It runs under a [`RequestContext`], which only the
/// machine makes. The principal a resolver reads there is the one its operation's document was
/// validated for.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub trait Handler<A: App>:
  Resolve<'static, Bytes, A::Space, RequestContext<A>, graphql_proto::Owned<Bytes>>
{
  /// Begins one operation: returns the space its values live in, and draft §6's *initial value*,
  /// which its root fields are resolved from.
  ///
  /// It is called once for each operation that opens, before the operation is selected and its
  /// variables are coerced. An operation that is refused after this call resolves nothing, and what
  /// the call returned is dropped. One that was dropped before it could open, because its principal
  /// had expired or its client had completed it, gets no call.
  fn begin(&mut self, cx: &RequestContext<A>) -> (A::Space, A::Value);
}

/// Error returned by [`Challenge::new`] when a `WWW-Authenticate` challenge value is empty or
/// contains a byte outside RFC 9110 §5.5's field-value grammar.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct InvalidChallenge {
  offset: Option<usize>,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl InvalidChallenge {
  /// Byte offset of the first byte rejected by RFC 9110 §5.5's field-value grammar, or `None` when
  /// the input contained no challenge bytes (empty or whitespace-only).
  #[inline]
  pub const fn offset(&self) -> Option<usize> {
    self.offset
  }
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl fmt::Display for InvalidChallenge {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self.offset {
      Some(offset) => write!(
        f,
        "WWW-Authenticate challenge contains an invalid field-value byte at offset {offset}"
      ),
      None => {
        f.write_str("WWW-Authenticate challenge must contain at least one non-whitespace byte")
      }
    }
  }
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl core::error::Error for InvalidChallenge {}

/// A validated HTTP `WWW-Authenticate` field value sent on `401 Unauthorized` responses.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Challenge {
  value: Box<[u8]>,
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl Challenge {
  /// Validates `bytes` as an HTTP field value (RFC 9110 §5.5) containing at least one challenge
  /// byte (RFC 9110 §11.6.1) and stores an owned copy.
  ///
  /// # Errors
  ///
  /// Returns [`InvalidChallenge`] if `bytes` contains any control byte (including CR, LF, NUL, or
  /// DEL) rejected by `http-semantics`, or if `bytes` is empty or consists solely of SP/HTAB.
  pub fn new(bytes: &[u8]) -> Result<Self, InvalidChallenge> {
    if let Err(offset) = validate_field_value(bytes) {
      return Err(InvalidChallenge {
        offset: Some(offset),
      });
    }
    if bytes.iter().all(|&b| b == b' ' || b == b'\t') {
      return Err(InvalidChallenge { offset: None });
    }
    Ok(Self {
      value: Box::from(bytes),
    })
  }

  /// Returns the validated `WWW-Authenticate` field value bytes.
  #[inline]
  pub fn as_bytes(&self) -> &[u8] {
    &self.value
  }
}

/// Why an application refused to authenticate an HTTP exchange or WebSocket connection.
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Denial {
  /// Authentication is required or failed; answered `401 Unauthorized` with `WWW-Authenticate` on
  /// HTTP, or closed `4403` on WebSocket.
  Unauthenticated(Challenge),
  /// The caller is authenticated but not permitted; answered `403 Forbidden` on HTTP, or closed
  /// `4403` on WebSocket.
  Forbidden,
  /// The caller exceeded a rate or quota limit; answered `429 Too Many Requests` (with
  /// `Retry-After` when `retry_after` is `Some`) on HTTP, or closed `4403` on WebSocket.
  /// [`quota`](Self::quota) makes one.
  #[non_exhaustive]
  Quota {
    /// Optional delay in seconds for the `Retry-After` response header.
    retry_after: Option<u32>,
  },
}

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
impl Denial {
  /// A [`Quota`](Self::Quota) that is used up, for `retry_after` seconds where that is known.
  pub const fn quota(retry_after: Option<u32>) -> Self {
    Self::Quota { retry_after }
  }
}

#[cfg(all(test, feature = "std"))]
pub(crate) mod tests;
