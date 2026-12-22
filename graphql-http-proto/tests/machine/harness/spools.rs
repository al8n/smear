//! A driver's half for spools: a disk that writes by script.

use std::collections::BTreeMap;

use graphql_http_proto::{Action, PartId, SpoolError};

use super::{Harness, ack::Rng};
use crate::app::TestApp;

/// How the disk reports what it was given.
#[derive(Clone, Copy, Debug, Default)]
pub enum SpoolMode {
  /// All of it, at once.
  #[default]
  AtOnce,
  /// When the row says so.
  Hold,
  /// Some of one part at a time, by `seed`.
  Random { seed: u64 },
  /// A part that reaches this octet fails there.
  FailsAt { octets: u64, e: SpoolError },
}

/// The spool of one part.
#[derive(Default)]
pub(super) struct Spool {
  /// The place in the part of its first octet.
  from: Option<u64>,
  octets: Vec<u8>,
  written: u64,
  finished: bool,
  pub(super) discarded: bool,
}

impl Spool {
  fn len(&self) -> u64 {
    u64::try_from(self.octets.len()).unwrap()
  }

  /// How many octets it was given and has not reported.
  fn out(&self) -> u64 {
    if self.discarded {
      0
    } else {
      self.len() - self.written
    }
  }
}

pub struct Spools {
  mode: SpoolMode,
  rng: Rng,
  pub(super) spools: BTreeMap<PartId, Spool>,
}

impl Default for Spools {
  fn default() -> Self {
    Self {
      mode: SpoolMode::default(),
      rng: Rng::new(0),
      spools: BTreeMap::new(),
    }
  }
}

impl Spools {
  /// Takes what the connection asks of a spool, and checks that it may ask it now.
  pub fn take(&mut self, action: &Action<TestApp>) {
    match action {
      Action::SpoolOpen { part, .. } => {
        let before = self.spools.insert(*part, Spool::default());
        assert!(before.is_none(), "{part:?} is spooled twice");
      }
      Action::SpoolWrite { part, offset, data } => {
        let spool = self.spools.get_mut(part).expect("a spool is opened first");
        assert!(!spool.finished, "{part:?} is written behind its end");
        assert!(!spool.discarded, "{part:?} is written behind its discard");
        let next = spool.from.map_or(*offset, |from| from + spool.len());
        assert_eq!(*offset, next, "{part:?} is not written in one row");
        spool.from.get_or_insert(*offset);
        spool.octets.extend_from_slice(data);
      }
      Action::SpoolFinish { part, len } => {
        let spool = self.spools.get_mut(part).expect("a spool is opened first");
        assert!(!spool.finished, "{part:?} is finished twice");
        assert!(!spool.discarded, "{part:?} is finished behind its discard");
        assert_eq!(*len, spool.len());
        spool.finished = true;
      }
      Action::SpoolDiscard { part } => {
        let spool = self.spools.get_mut(part).expect("a spool is opened first");
        assert!(!spool.discarded, "{part:?} is discarded twice");
        spool.discarded = true;
      }
      Action::UploadReplay {
        upload,
        offset,
        len,
      } => {
        let spool = &self.spools[&upload.part()];
        assert!(spool.finished, "{upload:?} is replayed before the end");
        assert_eq!(
          spool.out(),
          0,
          "{upload:?} is replayed before it is written"
        );
        assert!(!spool.discarded, "{upload:?} is replayed out of nothing");
        assert_eq!(Some(*offset), spool.from);
        assert_eq!(*len, spool.len());
      }
      _ => {}
    }
  }

  /// The octets `[offset, offset + len)` of `part`. A reader holds the file, so it can be discarded
  /// by now.
  pub(super) fn replayed(&self, part: PartId, offset: u64, len: u64) -> &[u8] {
    let spool = &self.spools[&part];
    let from = usize::try_from(offset - spool.from.unwrap()).unwrap();
    &spool.octets[from..from + usize::try_from(len).unwrap()]
  }

  /// What the disk reports next, if it has something to report.
  fn next(&mut self) -> Option<(PartId, Result<u64, SpoolError>)> {
    let outs = self.spools.iter().filter(|(_, spool)| spool.out() > 0);
    let outs: Vec<PartId> = outs.map(|(part, _)| *part).collect();
    let &oldest = outs.first()?;
    match self.mode {
      SpoolMode::AtOnce => Some((oldest, Ok(self.spools[&oldest].out()))),
      SpoolMode::Hold => None,
      SpoolMode::Random { .. } => {
        let part = outs[self.rng.up_to(outs.len()) - 1];
        let out = usize::try_from(self.spools[&part].out()).unwrap();
        let octets = self.rng.up_to(out);
        Some((part, Ok(u64::try_from(octets).unwrap())))
      }
      SpoolMode::FailsAt { octets, e } => {
        let spool = &self.spools[&oldest];
        let report = if spool.len() >= octets {
          Err(e)
        } else {
          Ok(spool.out())
        };
        Some((oldest, report))
      }
    }
  }
}

impl Harness {
  /// The disk reports by `mode` from here on, and at once unless a row says so.
  pub fn spool(&mut self, mode: SpoolMode) {
    if let SpoolMode::Random { seed } = mode {
      self.spools.rng = Rng::new(seed);
    }
    self.spools.mode = mode;
    self.run();
  }

  /// The disk has written `n` more octets of `part`.
  pub fn written(&mut self, part: PartId, n: u64) {
    self.report(part, Ok(n));
    self.run();
  }

  /// The disk could not write `part`.
  pub fn spool_fails(&mut self, part: PartId, e: SpoolError) {
    self.report(part, Err(e));
    self.run();
  }

  /// How many octets of `part` the disk was given and has not reported.
  pub fn unreported(&self, part: PartId) -> u64 {
    self.spools.spools.get(&part).map_or(0, Spool::out)
  }

  fn report(&mut self, part: PartId, report: Result<u64, SpoolError>) {
    match report {
      Ok(n) => {
        let spool = self.spools.spools.get_mut(&part).unwrap();
        spool.written += n.min(spool.out());
        self.call(|connection, now| connection.handle_spool_written(now, part, n));
      }
      Err(e) => self.call(|connection, now| connection.handle_spool_failed(now, part, e)),
    }
  }

  /// Reports once, if the disk has something to report. Answers whether it had.
  pub(super) fn serve_spool(&mut self) -> bool {
    let Some((part, report)) = self.spools.next() else {
      return false;
    };
    self.report(part, report);
    true
  }
}
