//! A file that the application serves beside its GraphQL endpoint.
//!
//! The application is asked to open what the request's target names. Its answer decides the head,
//! and then its octets are asked for, one piece at a time. What it opened is released once, however
//! the exchange ends.

use core::num::NonZeroU32;
use std::sync::Arc;

use bytes_1::Bytes;

use crate::{
  Action, App, Connection, DownloadError, DownloadMethod, EndReason, Event, ExchangeId,
  Representation, StaleKind,
  binding::BoundHandle,
  http::{
    exchange::Stage,
    status::{Answer, Status},
  },
};

mod body;
mod head;
mod splice;
mod window;

/// The download of one exchange.
pub(crate) struct Download {
  method: DownloadMethod,
  source: Source,
  /// What is left of the body. `None` until a head with a body was queued.
  window: Option<Window>,
  /// The head that was queued.
  sent: Option<Sent>,
}

/// The head of a download, once it was queued. There is never a second one.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Sent {
  status: Status,
  /// It says that the connection closes.
  close: bool,
}

/// What the application opens, from the question to its release.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Source {
  Asked,
  Open,
  Released,
}

impl Source {
  /// Releases what is open, and answers whether something was. It is the only way there, and
  /// whoever takes it tells the application.
  const fn release(&mut self) -> bool {
    let was_open = matches!(self, Self::Open);
    if was_open {
      *self = Self::Released;
    }
    was_open
  }
}

/// What is left of a body.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Window {
  /// The place of its next octet in the file.
  next: u64,
  /// The place behind its last one, or `None` for a file whose length nobody knows.
  end: Option<u64>,
  /// How many octets come next and are on their way: the application was asked for them, or they
  /// are spliced and were not all written.
  out: Option<NonZeroU32>,
  /// The driver puts the octets into the transport itself.
  splices: bool,
}

/// How a download was left.
pub(crate) struct Left {
  /// The application has something open, and is to be told that nobody reads it any more.
  pub(crate) releases: bool,
  /// The status of the head that was queued, if one was.
  pub(crate) status: Option<Status>,
}

impl Download {
  /// The download of an exchange whose question to the application was just asked.
  const fn asked(method: DownloadMethod) -> Self {
    Self {
      method,
      source: Source::Asked,
      window: None,
      sent: None,
    }
  }

  /// Whether the application owes an answer: what it opened, or some of its octets.
  #[cfg(feature = "assert-contracts")]
  pub(crate) const fn waits(&self) -> bool {
    matches!(self.source, Source::Asked)
      || matches!(
        self.window,
        Some(Window {
          out: Some(_),
          splices: false,
          ..
        })
      )
  }

  /// Whether its head was queued. What was sent since cannot be taken back.
  pub(crate) const fn has_head(&self) -> bool {
    self.sent.is_some()
  }

  /// Leaves it for good.
  pub(crate) fn leave(mut self) -> Left {
    Left {
      releases: self.source.release(),
      status: self.sent.map(|sent| sent.status),
    }
  }
}

impl<A: App> Connection<A> {
  /// Asks the application to open what the request in flight names, under `bound`.
  ///
  /// The content of the request stays in the input buffer until the download has ended. It means
  /// nothing (RFC 9110 §9.3.1), and read now it would start the client's timers, or could turn out
  /// to be broken, in the middle of the response.
  pub(crate) fn open_download(&mut self, bound: BoundHandle<A>, method: DownloadMethod) {
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let target = exchange
      .head
      .path_and_query()
      .zip(self.options.download_prefix())
      .map_or("", |(target, prefix)| below(prefix.as_str(), target));
    self.actions.push_back(Action::OpenDownload {
      exchange: exchange.id,
      target: target.into(),
      method,
      principal: bound.principal().clone(),
      head: Arc::clone(&exchange.head),
    });
    exchange.outlives_expiry = !self.options.expiry_ends_downloads();
    exchange.stage = Stage::Download {
      bound,
      download: Download::asked(method),
    };
  }

  /// The download of `exchange`, if it has not ended.
  fn download(&mut self, exchange: ExchangeId) -> Option<&mut Download> {
    let current = self.phase.exchange_mut()?;
    if current.id != exchange {
      return None;
    }
    match &mut current.stage {
      Stage::Download { download, .. } => Some(download),
      _ => None,
    }
  }

  /// Takes what the application opened for `exchange`, or why it did not.
  pub(crate) fn download_opened(
    &mut self,
    exchange: ExchangeId,
    result: Result<Representation, DownloadError>,
  ) {
    let Some(download) = self.download(exchange) else {
      // Nobody waits for it, and nobody else would release it.
      if result.is_ok() {
        self.actions.push_back(Action::CloseDownload { exchange });
      }
      self.stale_download();
      return;
    };
    if download.source != Source::Asked {
      self.taken(false);
      return;
    }
    let representation = match result {
      Ok(representation) => representation,
      Err(error) => {
        let status = match error {
          DownloadError::NotFound => Status::NOT_FOUND,
          DownloadError::Forbidden => Status::FORBIDDEN,
          DownloadError::Failed => Status::INTERNAL_SERVER_ERROR,
        };
        self.answer(&Answer::bare(status), EndReason::Closed);
        return;
      }
    };
    download.source = Source::Open;
    self.answer_download(exchange, &representation);
  }

  /// Takes the next octets of the file that is open for `exchange`.
  pub(crate) fn download_data(&mut self, exchange: ExchangeId, data: &Bytes) {
    match self.download(exchange) {
      Some(_) => self.send_octets(exchange, data),
      None => self.stale_download(),
    }
  }

  /// Takes the end of the file that is open for `exchange`.
  pub(crate) fn download_ended(&mut self, exchange: ExchangeId, result: Result<(), DownloadError>) {
    let Some(download) = self.download(exchange) else {
      self.stale_download();
      return;
    };
    let (Source::Open, Some(window)) = (download.source, download.window) else {
      self.taken(false);
      return;
    };
    match result {
      // No status can say so any more. The client can tell, since the response is not whole.
      Err(_) => self.cut(),
      // The length of a file that is spliced is known, and the machine sees its end.
      Ok(()) if window.splices || window.out.is_none() => {
        self.taken(false);
      }
      Ok(()) if window.end.is_none() => self.end_download(),
      // It is shorter than the application said.
      Ok(()) => self.cut(),
    }
  }

  /// Raises the event for an answer to an exchange whose download is over.
  fn stale_download(&mut self) {
    self.events.push_back(Event::Stale {
      what: StaleKind::Download,
    });
  }
}

/// What of `target` stands below `prefix`, less one slash between them. Nothing is decoded, and the
/// query is part of it.
fn below<'t>(prefix: &str, target: &'t str) -> &'t str {
  let rest = target.strip_prefix(prefix).unwrap_or(target);
  rest.strip_prefix('/').unwrap_or(rest)
}

#[cfg(all(test, feature = "std"))]
mod tests;
