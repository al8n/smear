//! A download on the wire: its head, and its octets one piece at a time.

use core::num::NonZeroU32;

use bytes_1::Bytes;

use crate::{
  Action, App, Connection, EndReason, Event, ExchangeId, Representation,
  fulmar::respond,
  http::{
    Http,
    download::{
      Sent, Window,
      head::{self, Parts},
      window::{self, Decision},
    },
    exchange::Stage,
    status::{self, Answer, Head, Status},
  },
};

/// The most octets asked for at once.
const READ_MAX: NonZeroU32 = NonZeroU32::MIN.saturating_add(65_535);

impl Window {
  /// How many octets come next, at most `most` of them. `None` while some are on their way, and
  /// when none are left.
  fn next_piece(&self, most: NonZeroU32) -> Option<NonZeroU32> {
    if self.out.is_some() {
      return None;
    }
    let left = self
      .end
      .map_or(u64::MAX, |end| end.saturating_sub(self.next));
    NonZeroU32::new(u32::try_from(left).map_or(most.get(), |left| left.min(most.get())))
  }
}

impl<A: App> Connection<A> {
  /// Answers the download of `exchange` from what the application has opened, `representation`.
  pub(super) fn answer_download(&mut self, exchange: ExchangeId, representation: &Representation) {
    let now = self.clock.unix();
    let checked = match head::check(representation, now) {
      Ok(checked) => checked,
      Err(why) => {
        self
          .events
          .push_back(Event::DownloadRefused { exchange, why });
        self.answer(
          &Answer::bare(Status::INTERNAL_SERVER_ERROR),
          EndReason::Closed,
        );
        return;
      }
    };
    let Some(method) = self.download(exchange).map(|download| download.method) else {
      return;
    };
    let close = !self.stays(false);
    let Some(current) = self.phase.exchange() else {
      return;
    };
    let decision = window::decide(&current.head, method, &checked, now);
    let range = head::content_range(decision, &checked);
    let Parts {
      status,
      own,
      content_type,
      length,
      plan,
    } = head::parts(
      decision,
      method,
      current.version,
      &checked,
      range.as_deref(),
    );
    let written = self.queue(|connection| {
      let Some(Http {
        h1,
        exchange: Some(exchange),
        ..
      }) = connection.phase.http_mut()
      else {
        return Ok(());
      };
      let head = Head {
        status,
        own: &own,
        cache_control: None,
        content_type,
        length,
        plan,
      };
      status::write_head(h1, &exchange.reply, &head, close, now, &mut connection.tx)
    });
    if !written {
      return;
    }
    if plan == respond::Plan::CloseDelimited
      && let Some(http) = self.phase.http_mut()
    {
      http.until_close = true;
    }
    let Some(download) = self.download(exchange) else {
      return;
    };
    download.sent = Some(Sent { status, close });
    let is_over = match decision {
      Decision::Send { from, end, .. } if plan != respond::Plan::Empty => {
        download.window = Some(Window {
          next: from,
          end,
          out: None,
          splices: checked.splices,
        });
        end == Some(from)
      }
      Decision::Send { .. } | Decision::Stop(_) => true,
    };
    if is_over {
      self.end_download();
    }
  }

  /// Asks for the next octets of the download in flight, or queues them as a splice point, if there
  /// is room for them and none are on their way. So of a file of any length one piece is in memory
  /// beside what is queued.
  pub(crate) fn move_download(&mut self) {
    if !self.tx.under_high_water() {
      return;
    }
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let id = exchange.id;
    let Stage::Download { download, .. } = &mut exchange.stage else {
      return;
    };
    let Some(window) = &mut download.window else {
      return;
    };
    let most = if window.splices {
      self.options.splice_chunk_max()
    } else {
      READ_MAX
    };
    let Some(max) = window.next_piece(most) else {
      return;
    };
    window.out = Some(max);
    let offset = window.next;
    if window.splices {
      self.queue_piece(id, offset, max);
    } else {
      self.actions.push_back(Action::ReadDownload {
        exchange: id,
        offset,
        max,
      });
    }
  }

  /// Sends `data`, the octets that the download of `exchange` was asked for last.
  pub(super) fn send_octets(&mut self, exchange: ExchangeId, data: &Bytes) {
    let window = self
      .download(exchange)
      .and_then(|download| download.window.as_mut());
    let Some((window, asked)) = window.and_then(|window| {
      if window.splices {
        return None;
      }
      let asked = window.out.take()?;
      Some((window, asked))
    }) else {
      self.taken(false);
      return;
    };
    let len = u32::try_from(data.len()).unwrap_or(u32::MAX);
    if len == 0 || len > asked.get() {
      // The client was told of other octets than these.
      self.cut();
      return;
    }
    window.next = window.next.saturating_add(u64::from(len));
    let is_over = window.end == Some(window.next);
    let written = self.queue(|connection| match connection.phase.http_mut() {
      Some(http) => respond::body(&mut http.h1, &[data], &mut connection.tx),
      None => Ok(()),
    });
    if written && is_over {
      self.end_download();
    }
  }

  /// Ends the download in flight behind its last octet: the file is released, and the connection
  /// goes on to the next request, or closes.
  pub(super) fn end_download(&mut self) {
    let Some(exchange) = self.phase.exchange() else {
      return;
    };
    let Stage::Download { download, .. } = &exchange.stage else {
      return;
    };
    let closes = download.sent.is_some_and(|sent| sent.close);
    if download.window.is_some() {
      let finished = self.queue(|connection| match connection.phase.http_mut() {
        Some(http) => respond::finish(&mut http.h1, &mut connection.tx),
        None => Ok(()),
      });
      if !finished {
        return;
      }
    }
    self.leave(EndReason::Complete);
    if let Some(exchange) = self.phase.exchange_mut() {
      exchange.answered = true;
    }
    // Asked again: the server may be shutting down by now, or the client's side have ended.
    let stays = self.stays(closes);
    self.drop_content();
    self.follow(stays);
  }

  /// Whether octets of a download could be asked for, and are not.
  #[cfg(feature = "assert-contracts")]
  pub(crate) fn leaves_octets(&self) -> bool {
    let window = match self.phase.exchange().map(|exchange| &exchange.stage) {
      Some(Stage::Download { download, .. }) => download.window,
      _ => None,
    };
    self.tx.under_high_water() && window.is_some_and(|window| window.next_piece(READ_MAX).is_some())
  }
}
