//! What the application answers, and what it was asked.

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, AuthInput, Authorized, Connection, Denial, EndReason, ExchangeId, Expiry, Now, PartId,
  Ticket, UploadContentType, UploadError, UploadId,
};
use graphql_proto::session::{FieldError, OpId, ResolveToken};

use super::Harness;
use crate::app::{Class, Classes, Expires, TestApp, TestPrincipal, TestValue};

/// An answer to a question of who sent a request.
pub type Who = Result<Authorized<TestPrincipal>, Denial>;

/// A principal of `class` whose credential never expires.
pub fn who(class: Class) -> Who {
  who_until(class, None)
}

pub fn who_until(class: Class, expires: Option<Expiry>) -> Who {
  let mut answer = Authorized::new(Classes::get().principal(class));
  answer.expires = expires;
  Ok(answer)
}

/// An [`Action`] without what cannot be compared: its kind, what names the thing it is about, and
/// all that an upload's says.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Seen {
  Authenticate {
    ticket: Ticket,
  },
  /// The same, over a `connection_init`.
  Init {
    ticket: Ticket,
  },
  RoundOver {
    op: OpId,
  },
  SourceDemand {
    op: OpId,
  },
  OpEnded {
    op: OpId,
    reason: EndReason,
  },
  OpenDownload {
    exchange: ExchangeId,
  },
  ReadDownload {
    offset: u64,
    max: u32,
  },
  CloseDownload {
    exchange: ExchangeId,
  },
  UploadStart {
    upload: UploadId,
    filename: Option<Bytes>,
    content_type: UploadContentType,
  },
  UploadData {
    upload: UploadId,
    data: Bytes,
  },
  UploadEnd {
    upload: UploadId,
    result: Result<(), UploadError>,
  },
  UploadReplay {
    upload: UploadId,
    offset: u64,
    len: u64,
  },
  SpoolOpen {
    part: PartId,
  },
  SpoolWrite {
    part: PartId,
    offset: u64,
    data: Bytes,
  },
  SpoolFinish {
    part: PartId,
    len: u64,
  },
  SpoolDiscard {
    part: PartId,
  },
  Other,
}

impl From<&Action<TestApp>> for Seen {
  fn from(action: &Action<TestApp>) -> Self {
    match *action {
      Action::Authenticate {
        ticket,
        input: AuthInput::WsInit { .. },
      } => Self::Init { ticket },
      Action::Authenticate { ticket, .. } => Self::Authenticate { ticket },
      Action::RoundOver { op } => Self::RoundOver { op },
      Action::SourceDemand { op } => Self::SourceDemand { op },
      Action::OpEnded { op, reason } => Self::OpEnded { op, reason },
      Action::OpenDownload { exchange, .. } => Self::OpenDownload { exchange },
      Action::ReadDownload { offset, max, .. } => Self::ReadDownload {
        offset,
        max: max.get(),
      },
      Action::CloseDownload { exchange } => Self::CloseDownload { exchange },
      Action::UploadStart {
        upload,
        ref filename,
        ref content_type,
      } => Self::UploadStart {
        upload,
        filename: filename.clone(),
        content_type: content_type.clone(),
      },
      Action::UploadData { upload, ref data } => Self::UploadData {
        upload,
        data: data.clone(),
      },
      Action::UploadEnd { upload, result } => Self::UploadEnd { upload, result },
      Action::UploadReplay {
        upload,
        offset,
        len,
      } => Self::UploadReplay {
        upload,
        offset,
        len,
      },
      Action::SpoolOpen { part, .. } => Self::SpoolOpen { part },
      Action::SpoolWrite {
        part,
        offset,
        ref data,
      } => Self::SpoolWrite {
        part,
        offset,
        data: data.clone(),
      },
      Action::SpoolFinish { part, len } => Self::SpoolFinish { part, len },
      Action::SpoolDiscard { part } => Self::SpoolDiscard { part },
      _ => Self::Other,
    }
  }
}

impl Harness {
  /// How many questions of who sent a request are open.
  pub fn questions(&self) -> usize {
    self.open.len()
  }

  /// Answers the oldest question that is open.
  pub fn authenticate(&mut self, answer: Who) {
    let ticket = self.open.pop_front().expect("a question is open");
    self.authenticate_ticket(ticket, answer);
  }

  pub fn authenticate_ticket(&mut self, ticket: Ticket, answer: Who) {
    // The test application holds its principal to the ticket and the expiry it came with.
    let (mono, unix) = (self.clock.mono(), self.clock.now().unix);
    let answer = answer.map(|mut answer| {
      answer.principal.ticket = Some(ticket);
      answer.principal.expires = answer
        .expires
        .as_ref()
        .map(|expiry| Expires::answered(expiry.unix, mono, unix));
      answer
    });
    self.call(|connection, now| connection.handle_authenticated(now, ticket, answer));
    self.run();
  }

  /// Answers the field with the response key `field`.
  pub fn answer(&mut self, field: &str, value: TestValue) {
    let token = self.waiting(field);
    self.call(|connection, now| connection.handle_resolved(now, token, value));
    self.run();
  }

  /// Fails the field with the response key `field`.
  pub fn fail(&mut self, field: &str, message: &str) {
    let token = self.waiting(field);
    let error = FieldError::new(message);
    self.call(|connection, now| connection.handle_field_error(now, token, error));
    self.run();
  }

  /// Takes the token of the field with the response key `field`.
  pub fn waiting(&mut self, field: &str) -> ResolveToken {
    let mut waiting = self.handler.waiting.iter();
    let index = waiting
      .position(|waiting| waiting.key == field)
      .expect("the field was asked for");
    self.handler.waiting.remove(index).token
  }

  /// How many fields wait for a value.
  pub fn asked(&self) -> usize {
    self.handler.waiting.len()
  }

  /// The ticket of every question asked so far.
  pub fn tickets(&self) -> Vec<Ticket> {
    let seen = self.seen.iter();
    seen
      .filter_map(|seen| match seen {
        Seen::Authenticate { ticket } | Seen::Init { ticket } => Some(*ticket),
        _ => None,
      })
      .collect()
  }

  /// The operations that ended, each with why it did.
  pub fn ended(&self) -> Vec<(OpId, EndReason)> {
    let seen = self.seen.iter();
    seen
      .filter_map(|seen| match seen {
        Seen::OpEnded { op, reason } => Some((*op, *reason)),
        _ => None,
      })
      .collect()
  }

  pub fn actions(&self) -> &[Seen] {
    &self.seen
  }

  /// How often an operation began.
  pub fn begun(&self) -> usize {
    self.handler.begun
  }

  /// One call into the connection, and no turn of the loop after it.
  pub fn call<R>(&mut self, call: impl FnOnce(&mut Connection<TestApp>, Now) -> R) -> R {
    let out = call(&mut self.connection, self.clock.now());
    self.assert_invariants();
    out
  }
}
