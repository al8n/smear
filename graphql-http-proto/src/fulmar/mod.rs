//! Everything of fulmar that may change under its own performance work sits behind one adapter in
//! this module, so that a change to one of those surfaces is a change to one file. Nothing outside
//! it names `OwnedHead`.
//!
//! The rule is checked in every diff read, and it must print nothing:
//!
//! ```text
//! rg -n 'send_(interim|response|error_response|body|body_framing)\b|finish_body\b|OwnedHead|MessageAssembler|SliceAssembler|TextChunk|default_limits|ConnectionConfig|from_content_type_with_scratch' \
//!   graphql-http-proto/src --glob '!**/fulmar/**'
//! ```

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod build;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
mod head;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod respond;
#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub(crate) mod ws_message;

#[cfg(all(any(feature = "std", feature = "alloc"), target_has_atomic = "ptr"))]
pub use head::RequestHead;
