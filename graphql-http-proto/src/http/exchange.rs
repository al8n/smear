//! One request and its answer.

use core::num::NonZeroU64;
use std::sync::Arc;

use ::fulmar::proto::{
  h1::{Version, validate::parse_content_length},
  http_semantics::grammar::{Expectations, list_elements},
};

use crate::{ExchangeId, RequestHead};

/// How a request frames its content.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Content {
  /// It has none.
  None,
  /// It declares this many octets.
  Counted(NonZeroU64),
  /// It is chunked, and declares no length.
  Chunked,
}

impl Content {
  /// Reads the framing from a head that h1-proto took, so both fields are valid: the only coding is
  /// `chunked`, and every member of `Content-Length` is the same number.
  pub(crate) fn of(head: &RequestHead) -> Self {
    if head.header("Transfer-Encoding").is_some() {
      return Self::Chunked;
    }
    head
      .header("Content-Length")
      .and_then(|value| list_elements(value).next())
      .and_then(|member| parse_content_length(member).ok())
      .and_then(NonZeroU64::new)
      .map_or(Self::None, Self::Counted)
  }
}

/// What the request expects of the server.
pub(crate) fn expectations(head: &RequestHead) -> Expectations {
  let mut expectations = Expectations::new();
  for value in head.headers("Expect") {
    expectations.push(value);
  }
  expectations
}

/// One request and its answer, from the head until both are through.
pub(crate) struct Exchange {
  id: ExchangeId,
  head: Arc<RequestHead>,
  version: Version,
  content: Content,
  /// The request was read to its end.
  received: bool,
  /// The final response was queued.
  answered: bool,
}

impl Exchange {
  pub(crate) const fn new(
    id: ExchangeId,
    head: Arc<RequestHead>,
    version: Version,
    content: Content,
  ) -> Self {
    Self {
      id,
      head,
      version,
      content,
      received: false,
      answered: false,
    }
  }

  pub(crate) const fn id(&self) -> ExchangeId {
    self.id
  }

  pub(crate) fn head(&self) -> &RequestHead {
    &self.head
  }

  pub(crate) const fn version(&self) -> Version {
    self.version
  }

  pub(crate) const fn content(&self) -> Content {
    self.content
  }

  pub(crate) const fn is_received(&self) -> bool {
    self.received
  }

  pub(crate) const fn set_received(&mut self) {
    self.received = true;
  }

  pub(crate) const fn is_answered(&self) -> bool {
    self.answered
  }

  pub(crate) const fn set_answered(&mut self) {
    self.answered = true;
  }

  /// Whether some of the content has not been read.
  pub(crate) const fn has_more_to_come(&self) -> bool {
    !self.received && !matches!(self.content, Content::None)
  }

  /// Whether the body side takes the next item. The content of a request that was answered from its
  /// head is dropped as it comes, so it always does.
  pub(crate) const fn pulls(&self) -> bool {
    true
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
