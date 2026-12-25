//! A file whose octets never enter the machine: it says where they go, and the driver puts them
//! there.
//!
//! One piece of it is in the transmit queue at a time, and the next is queued by the report that
//! the last one was written whole. The response ends, and the file is released, with the last of
//! those reports. A splice point holds no octets, so no high-water mark bounds how many are queued.
//! Were the response finished behind all of them, the next request on the connection would be read,
//! and a client that reads nothing could hold a file open for each of hundreds of requests.

use core::num::NonZeroU32;

use crate::{
  App, Connection, ExchangeId, Splice,
  fulmar::respond::{self, RespondError},
  http::{download::Download, exchange::Stage},
};

impl<A: App> Connection<A> {
  /// Queues the piece of `n` octets from `offset` on, of the file that is open for `exchange`.
  pub(super) fn queue_piece(&mut self, exchange: ExchangeId, offset: u64, n: NonZeroU32) {
    let n = u64::from(n.get());
    self.queue(|connection| {
      let Some(http) = connection.phase.http_mut() else {
        return Ok(());
      };
      let framing = respond::framing(&mut http.h1, n, &mut connection.tx)?;
      let splice = Splice {
        exchange,
        offset,
        n,
      };
      connection
        .tx
        .push_splice(splice)
        .map_err(|_| RespondError::InvalidState("a piece ends past the last offset there is"))?;
      // Right behind it, so that nothing comes between.
      connection.tx.push_run(framing.suffix);
      Ok(())
    });
  }

  /// The piece in the queue was written whole.
  pub(crate) fn piece_written(&mut self) {
    let exchange = self.phase.exchange_mut();
    let window = exchange.and_then(|exchange| match &mut exchange.stage {
      Stage::Download {
        download: Download {
          window: Some(window),
          ..
        },
        ..
      } => Some(window),
      _ => None,
    });
    let Some(window) = window else {
      self.sound(false);
      return;
    };
    let written = window.out.take().map_or(0, NonZeroU32::get);
    window.next = window.next.saturating_add(u64::from(written));
    if window.end == Some(window.next) {
      self.end_download();
    }
  }
}
