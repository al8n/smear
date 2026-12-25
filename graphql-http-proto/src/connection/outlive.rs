//! What runs on for a time of its own, whatever becomes of the client that asked for it.
//!
//! The root fields of a mutation run one after another, so one that is cut leaves half of its
//! writes behind. A client that sends it again then has half of it, and all of it. So a mutation
//! that has begun is spared when its client goes, as it is when its principal does. The transport
//! waits for none: it ends as it would without the mutation, whose record moves here first.

use std::vec::Vec;

use graphql_proto::session::OpId;

use crate::{
  App, Connection, EndReason,
  connection::waits::Bound,
  http::{op::unopened, upload::deliver::Files},
  ws::socket::Drain,
};

/// The time an operation still has once it is spared, and what it ends as when that is over.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Spared {
  pub(crate) until: Bound,
  pub(crate) why: EndReason,
}

/// The mutations that run on with nobody to hear of them. There is at least one, and nothing else
/// runs.
pub(crate) struct Outliving {
  ops: Vec<OpId>,
  spared: Spared,
  /// The files of the form that its one operation came in. Those that had come whole can still be
  /// read, and a report about any of them can still be on its way.
  files: Option<Files>,
}

impl Outliving {
  pub(crate) fn has(&self, op: OpId) -> bool {
    self.ops.contains(&op)
  }

  pub(crate) const fn files_mut(&mut self) -> Option<&mut Files> {
    self.files.as_mut()
  }

  #[cfg(feature = "assert-contracts")]
  pub(super) const fn files(&self) -> Option<&Files> {
    self.files.as_ref()
  }

  #[cfg(feature = "assert-contracts")]
  pub(super) fn count(&self) -> usize {
    self.ops.len()
  }
}

impl<A: App> Connection<A> {
  /// The time from now on of what ends as `why` when it is over. It is `abandoned_timeout` where
  /// the client has only closed its side, which is what ends an operation as `Cancelled` here, and
  /// `drain_timeout` for every other reason.
  pub(crate) fn spare(&self, why: EndReason) -> Spared {
    let length = if why == EndReason::Cancelled {
      self.options.abandoned_timeout()
    } else {
      self.options.drain_timeout()
    };
    Spared {
      until: Bound::after(length, self.clock.mono()),
      why,
    }
  }

  /// The time that runs for what was spared: what outlives its client, the socket's drain, or the
  /// operation of the request in flight.
  ///
  /// An exchange that was answered can stay for the rest of its content, so its time counts only
  /// while its operation runs.
  pub(crate) fn spared(&self) -> Option<Spared> {
    if let Some(outliving) = &self.outliving {
      return Some(outliving.spared);
    }
    if let Some(socket) = self.phase.socket() {
      return socket.drain().and_then(Drain::spared);
    }
    let exchange = self.phase.exchange();
    exchange
      .filter(|exchange| exchange.run().is_some())
      .and_then(|exchange| exchange.spared)
  }

  /// Lets `ops`, which are mutations that have begun, run on for the time `spared`.
  ///
  /// With no operation it does nothing: what outlives already keeps its record and its time. It is
  /// never given one while something outlives.
  ///
  /// `files` are those of the form that an operation came in, and so come with exactly one. Files
  /// that it cannot keep are ended here, or their spools would never be given up.
  pub(crate) fn outlive(&mut self, ops: Vec<OpId>, spared: Spared, files: Option<Files>) {
    self.expects(files.is_none() || ops.len() == 1);
    if ops.is_empty() {
      self.end_files(files);
      return;
    }
    self.expects(self.outliving.is_none());
    let before = self.outliving.replace(Outliving { ops, spared, files });
    self.end_files(before.and_then(|before| before.files));
    if spared.until == Bound::AtOnce {
      self.end_outliving(spared.why);
    }
  }

  /// Whether `op` runs on with nobody to hear of it.
  pub(crate) fn outlives(&self, op: OpId) -> bool {
    self
      .outliving
      .as_ref()
      .is_some_and(|outliving| outliving.has(op))
  }

  /// Forgets `op`, which has ended by itself or is about to be ended. Nothing else takes an
  /// operation out of what outlives its client, so the files of the last one end here, before it is
  /// reported.
  pub(crate) fn forget_outliving(&mut self, op: OpId) {
    let Some(outliving) = &mut self.outliving else {
      return;
    };
    outliving.ops.retain(|other| *other != op);
    if outliving.ops.is_empty() {
      let files = self.outliving.take().and_then(|outliving| outliving.files);
      self.end_files(files);
    }
  }

  /// Ends what outlives its client as `why`.
  pub(crate) fn end_outliving(&mut self, why: EndReason) {
    while let Some(op) = self
      .outliving
      .as_ref()
      .and_then(|outliving| outliving.ops.first().copied())
    {
      self.forget_outliving(op);
      let had_opened = self.end_op(op, why, unopened(why));
      self.expects(had_opened);
    }
  }

  /// Ends what was spared, whose time is over.
  pub(crate) fn drained(&mut self) {
    let Some(Spared { why, .. }) = self.spared() else {
      return;
    };
    if self.outliving.is_some() {
      self.end_outliving(why);
    } else if self.phase.socket().is_some() {
      self.end_drain();
    } else {
      self.end_request(why);
    }
  }
}
