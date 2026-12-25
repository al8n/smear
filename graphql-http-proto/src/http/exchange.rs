//! One request and its answer.

use core::num::NonZeroU64;
use std::{boxed::Box, sync::Arc, vec::Vec};

use ::fulmar::proto::{
  h1::{Version, validate::parse_content_length},
  http_semantics::grammar::{Expectations, list_elements},
};

use bytes_1::Bytes;
use graphql_proto::session::{OpId, OperationKind};

use crate::{
  App, ExchangeId, RequestHead,
  binding::{BoundHandle, Pending, Prepared},
  connection::outlive::Spared,
  http::{decide::Asks, download::Download, status::ReplyHead, upload::FormSide},
  response_headers::{Line, Slot},
};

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

/// What becomes of a request's content.
pub(crate) enum BodySide {
  /// It waits in the input buffer: the application has not said who sent the request, or all of it
  /// was read.
  Held,
  /// It is read into the request's one JSON text. It grows with what arrives and never with what
  /// was declared, which costs a client nothing to state.
  Json(Vec<u8>),
  /// It is read as a multipart form.
  Form(Box<FormSide>),
  /// It is read and dropped.
  Dropped,
}

/// What the machine does for the client of an exchange.
///
/// Each stage holds what the next is made of, so nothing of one request outlives its exchange.
#[allow(
  clippy::large_enum_variant,
  reason = "a connection has one exchange, which is not moved while an operation waits"
)]
pub(crate) enum Stage<A: App> {
  /// It asks for a WebSocket, and the rest of it is read. Whether the client `speaks` what this
  /// server speaks on one was read from its head.
  Upgrading { speaks: bool },
  /// The application was asked who sent the request.
  Asked { pending: Pending },
  /// The request is read under its principal.
  Reading { bound: BoundHandle<A> },
  /// Its operation waits to be opened.
  Ready {
    bound: BoundHandle<A>,
    prepared: Prepared<A>,
    /// The query, for the places its errors point at.
    source: Bytes,
  },
  /// The application serves a file for it.
  Download {
    bound: BoundHandle<A>,
    download: Download,
  },
  /// Its operation runs.
  Running { bound: BoundHandle<A>, run: Running },
  /// Nothing more is done for it.
  Answered,
}

/// An operation that opened.
pub(crate) struct Running {
  pub(crate) op: OpId,
  pub(crate) kind: OperationKind,
  /// The query, for the places in the errors of a source that fails.
  pub(crate) source: Bytes,
}

impl Running {
  /// Whether this is a mutation, which is spared when its principal's credential ends and when its
  /// client goes: it has begun, so ending it would leave half of its writes behind.
  pub(crate) const fn begun_mutation(&self) -> bool {
    matches!(self.kind, OperationKind::Mutation)
  }
}

/// One request and its answer, from the head until both are through.
pub(crate) struct Exchange<A: App> {
  pub(crate) id: ExchangeId,
  pub(crate) head: Arc<RequestHead>,
  pub(crate) version: Version,
  pub(crate) content: Content,
  /// The request was read to its end.
  pub(crate) received: bool,
  /// The request asks for a 100 (Continue) before its content, and was not sent one.
  pub(crate) awaits_continue: bool,
  /// How many octets the connection had queued once this exchange's 100 (Continue) was among them.
  /// The client may wait for it, so the time for its content starts when these are written.
  pub(crate) invited_at: u64,
  pub(crate) body: BodySide,
  pub(crate) stage: Stage<A>,
  /// Nobody asks any more whether the principal's credential has expired: it has, and its mutation
  /// runs on, or it is for a download, which an expiry does not end.
  pub(crate) outlives_expiry: bool,
  /// The time its operation still has, once it was given one. It says nothing any more once that
  /// operation has ended.
  pub(crate) spared: Option<Spared>,
  /// Nothing more of the request is read, although its operation runs on: it passed a limit, or its
  /// time.
  pub(crate) stopped: bool,
  /// The final response was queued, or at least its head.
  pub(crate) answered: bool,
  /// The final response is an event stream, and has not ended.
  pub(crate) streams: bool,
  /// What each answer to it states.
  pub(crate) reply: ReplyHead,
  /// What it asks for.
  pub(crate) asks: Asks,
}

impl<A: App> Exchange<A> {
  pub(crate) fn new(
    id: ExchangeId,
    head: Arc<RequestHead>,
    version: Version,
    reply: ReplyHead,
    asks: Asks,
  ) -> Self {
    let content = Content::of(&head);
    // An HTTP/1.0 client knows no interim response, and content that does not come needs none
    // (RFC 9110 §10.1.1).
    let awaits_continue = matches!(version, Version::Http11)
      && !matches!(content, Content::None)
      && expectations(&head).expects_continue();
    Self {
      id,
      head,
      version,
      content,
      received: false,
      awaits_continue,
      invited_at: 0,
      body: BodySide::Held,
      stage: Stage::Answered,
      outlives_expiry: false,
      spared: None,
      stopped: false,
      answered: false,
      streams: false,
      reply,
      asks,
    }
  }

  /// Whether some of the content has not been read.
  pub(crate) const fn has_more_to_come(&self) -> bool {
    !self.received && !matches!(self.content, Content::None)
  }

  /// Whether nothing more is said to the client of this request.
  pub(crate) const fn is_through(&self) -> bool {
    self.answered && !self.streams
  }

  /// Whether the body side takes the next item.
  pub(crate) fn pulls(&self) -> bool {
    match &self.body {
      _ if self.stopped => false,
      BodySide::Held => false,
      BodySide::Json(_) | BodySide::Dropped => true,
      BodySide::Form(form) => !form.waits(),
    }
  }

  /// The form its content is read as, if it is one.
  pub(crate) fn form(&self) -> Option<&FormSide> {
    match &self.body {
      BodySide::Form(form) => Some(form),
      BodySide::Held | BodySide::Json(_) | BodySide::Dropped => None,
    }
  }

  pub(crate) fn form_mut(&mut self) -> Option<&mut FormSide> {
    match &mut self.body {
      BodySide::Form(form) => Some(form),
      BodySide::Held | BodySide::Json(_) | BodySide::Dropped => None,
    }
  }

  /// The same, with the principal that its operation runs under.
  pub(crate) fn form_and_principal(&mut self) -> Option<(&mut FormSide, Option<&A::Principal>)> {
    let BodySide::Form(form) = &mut self.body else {
      return None;
    };
    let form: &mut FormSide = form;
    let principal = match &self.stage {
      Stage::Running { bound, .. } => Some(bound.principal()),
      _ => None,
    };
    Some((form, principal))
  }

  /// Whether an operation runs that came in a form. It is not ended by what becomes of the rest of
  /// its body: that ends the files that did not come whole.
  pub(crate) fn runs_a_form(&self) -> bool {
    self.run().is_some() && self.form().is_some()
  }

  /// How many octets of its content stand in the input although h1-proto has handed them over.
  pub(crate) fn tail(&self) -> usize {
    self.form().map_or(0, FormSide::tail)
  }

  /// Reads the content from here on.
  pub(crate) fn read_content(&mut self) {
    self.body = BodySide::Json(Vec::new());
  }

  /// Takes the next octets of the content. Answers how many of them it leaves in the input, where a
  /// form reads them by itself.
  pub(crate) fn take_content(&mut self, octets: &[u8]) -> usize {
    match &mut self.body {
      BodySide::Json(body) => {
        body.extend_from_slice(octets);
        0
      }
      BodySide::Form(form) => {
        form.hand_over(octets.len());
        octets.len()
      }
      BodySide::Held | BodySide::Dropped => 0,
    }
  }

  /// Leaves the stage for good, and hands over what it held.
  pub(crate) fn take_stage(&mut self) -> Stage<A> {
    core::mem::replace(&mut self.stage, Stage::Answered)
  }

  /// The operation that runs, if one does.
  pub(crate) const fn run(&self) -> Option<&Running> {
    match &self.stage {
      Stage::Running { run, .. } => Some(run),
      Stage::Upgrading { .. }
      | Stage::Asked { .. }
      | Stage::Reading { .. }
      | Stage::Ready { .. }
      | Stage::Download { .. }
      | Stage::Answered => None,
    }
  }

  /// Its operation, if that is a mutation that has begun.
  pub(crate) fn mutation(&self) -> Option<OpId> {
    let run = self.run().filter(|run| run.begun_mutation())?;
    Some(run.op)
  }

  /// The principal the request runs under, while the exchange holds it.
  pub(crate) const fn bound(&self) -> Option<&BoundHandle<A>> {
    match &self.stage {
      Stage::Reading { bound }
      | Stage::Ready { bound, .. }
      | Stage::Download { bound, .. }
      | Stage::Running { bound, .. } => Some(bound),
      Stage::Upgrading { .. } | Stage::Asked { .. } | Stage::Answered => None,
    }
  }

  /// Takes no more headers for the response from its operation, and hands out those that were
  /// added.
  ///
  /// Whatever leaves the stage of the exchange calls this. Its operation can run on without it, and
  /// would add to a response that nobody writes.
  pub(crate) fn close_headers(&self) -> Vec<Line> {
    let headers = self.bound().map(BoundHandle::headers);
    headers.map(Slot::close).unwrap_or_default()
  }

  /// Whether the application owes the exchange its next step.
  #[cfg(feature = "assert-contracts")]
  pub(crate) const fn waits_for_the_application(&self) -> bool {
    match &self.stage {
      Stage::Download { download, .. } => download.waits(),
      Stage::Asked { .. } | Stage::Ready { .. } | Stage::Running { .. } => true,
      Stage::Upgrading { .. } | Stage::Reading { .. } | Stage::Answered => false,
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
