//! What the fuzz targets read of a harness, and the steps they take that no row takes.

#![allow(
  dead_code,
  reason = "the fuzz targets alone use these, and the rows compile this file too"
)]

use graphql_http_proto::{Body, DownloadError, ExchangeId, PartId, TransportState, UploadId};
use graphql_proto::session::{OpId, ResolveToken};

use super::{Harness, downloads::Due};

impl Harness {
  /// Turns the loop, where a call of the harness's did not.
  pub fn settle(&mut self) {
    self.run();
  }

  /// Has `big` answer with `most` octets at most. The input names a length, and could name any.
  pub fn bound_big(&mut self, most: usize) {
    self.handler.big_max = Some(most);
  }

  /// How many octets the client sent and the connection had no room for yet.
  pub fn unread(&self) -> usize {
    self.unread.len()
  }

  /// Whether the transport is over, in the words of `Connection::transport`: closed, or closing
  /// with nothing left to write.
  pub fn is_transport_over(&self) -> bool {
    match self.transport() {
      TransportState::Closed | TransportState::Abort => true,
      TransportState::CloseAfterFlush => self.queued() == 0,
      _ => false,
    }
  }

  /// The wall clock.
  pub fn unix(&self) -> i64 {
    self.clock.unix()
  }

  /// The response keys of the fields that wait for a value.
  pub fn waiting_keys(&self) -> Vec<&str> {
    let waiting = self.handler.waiting.iter();
    waiting.map(|waiting| waiting.key.as_str()).collect()
  }

  /// Takes the token of the field at `index` of those that wait.
  pub fn take_waiting(&mut self, index: usize) -> ResolveToken {
    self.handler.waiting.remove(index).token
  }

  /// Each operation that asked for a field or a source.
  pub fn ran(&self) -> &[OpId] {
    &self.handler.ran
  }

  /// How many sources a subscription asked for.
  pub fn sourced(&self) -> usize {
    self.handler.sourced
  }

  /// How many splice points were written.
  pub fn spliced(&self) -> usize {
    self.spliced
  }

  /// Every upload that a field attached to, or that the connection spoke of.
  pub fn known_uploads(&self) -> Vec<UploadId> {
    self.uploads.known.keys().copied().collect()
  }

  /// The uploads that started, and were not told of an end, offered a replay or let go.
  pub fn unsettled_uploads(&self) -> Vec<UploadId> {
    let known = self.uploads.known.iter();
    known
      .filter(|(_, upload)| {
        upload.started && upload.end.is_none() && !upload.released && upload.replay.is_none()
      })
      .map(|(id, _)| *id)
      .collect()
  }

  /// Every part that was spooled.
  pub fn spool_parts(&self) -> Vec<PartId> {
    self.spools.spools.keys().copied().collect()
  }

  /// Whether the spool of `part` was discarded.
  pub fn is_discarded(&self, part: PartId) -> bool {
    self
      .spools
      .spools
      .get(&part)
      .is_some_and(|spool| spool.discarded)
  }

  /// The exchanges whose file is open.
  pub fn open_exchanges(&self) -> Vec<ExchangeId> {
    let open = self.downloads.open.iter();
    open.map(|(exchange, _)| *exchange).collect()
  }

  /// Answers the oldest read that is held with at most `octets` octets, and at least one, or with
  /// the end of its file. Answers whether there was a read.
  pub fn answer_read(&mut self, octets: usize) -> bool {
    let is_read = |due: &Due| matches!(due, Due::Read { .. });
    let Some(index) = self.downloads.due.iter().position(is_read) else {
      return false;
    };
    let Some(Due::Read {
      exchange,
      offset,
      max,
    }) = self.downloads.due.remove(index)
    else {
      return false;
    };
    let Some((_, script)) = self
      .downloads
      .open
      .iter()
      .find(|(open, _)| *open == exchange)
    else {
      return false;
    };
    let from = usize::try_from(offset).unwrap().min(script.octets.len());
    let most = usize::try_from(max)
      .unwrap()
      .min(script.octets.len() - from);
    let data = script.octets[from..from + octets.clamp(1, most.max(1)).min(most)].to_vec();
    self.call(|connection, now| {
      if data.is_empty() {
        connection.handle_download_ended(now, exchange, Ok(()));
      } else {
        connection.handle_download_data(now, exchange, data.into());
      }
    });
    self.run();
    true
  }

  /// Ends a file whose length nobody knows, where a read of one is held. Answers whether one was.
  pub fn end_unknown_read(&mut self) -> bool {
    let unknown = |due: &Due| {
      let Due::Read { exchange, .. } = due else {
        return false;
      };
      self.downloads.open.iter().any(|(open, script)| {
        let body = script.representation.body;
        open == exchange && matches!(body, Body::Pull { length: None, .. })
      })
    };
    let Some(index) = self.downloads.due.iter().position(unknown) else {
      return false;
    };
    let Some(Due::Read { exchange, .. }) = self.downloads.due.remove(index) else {
      return false;
    };
    self.call(|connection, now| connection.handle_download_ended(now, exchange, Ok(())));
    self.run();
    true
  }

  /// The file of `exchange`, which is open, fails.
  pub fn fail_open(&mut self, exchange: ExchangeId) {
    self.call(|connection, now| {
      connection.handle_download_ended(now, exchange, Err(DownloadError::Failed));
    });
    self.run();
  }
}
