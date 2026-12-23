//! What the machine tells of itself, as a row can write it out.

use graphql_http_proto::{self as machine, DropReason, ExchangeId, LimitKind, StaleKind};

/// A [`machine::Event`], with all that it says today. The machine alone makes one of those, so that
/// it can come to say more.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Event {
  ExchangeDone {
    exchange: ExchangeId,
    status: u16,
  },
  DownloadRefused {
    exchange: ExchangeId,
    why: &'static str,
  },
  WsClosed {
    code: u16,
  },
  LimitHit {
    limit: LimitKind,
  },
  Stale {
    what: StaleKind,
  },
  ClockWentBackwards,
  ClockUnreasonable,
  OpDropped {
    reason: DropReason,
  },
  Revoked {
    reason: &'static str,
  },
}

impl From<machine::Event> for Event {
  fn from(event: machine::Event) -> Self {
    match event {
      machine::Event::ExchangeDone {
        exchange, status, ..
      } => Self::ExchangeDone { exchange, status },
      machine::Event::DownloadRefused { exchange, why, .. } => {
        Self::DownloadRefused { exchange, why }
      }
      machine::Event::WsClosed { code, .. } => Self::WsClosed { code },
      machine::Event::LimitHit { limit, .. } => Self::LimitHit { limit },
      machine::Event::Stale { what, .. } => Self::Stale { what },
      machine::Event::ClockWentBackwards => Self::ClockWentBackwards,
      machine::Event::ClockUnreasonable => Self::ClockUnreasonable,
      machine::Event::OpDropped { reason, .. } => Self::OpDropped { reason },
      machine::Event::Revoked { reason, .. } => Self::Revoked { reason },
      event => panic!("the rows do not know {event:?}"),
    }
  }
}
