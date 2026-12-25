//! The files the application serves, by script.

use std::collections::VecDeque;

use graphql_http_proto::{
  Action, Body, DownloadError, DownloadMethod, ExchangeId, Representation, Splice, Transmit,
};

use super::{Harness, Seen};
use crate::app::TestApp;

/// What the application opens for one request, and how it reads it.
#[derive(Clone, Debug)]
pub struct DownloadScript {
  pub representation: Representation,
  pub octets: Vec<u8>,
  pub reads: Reads,
}

/// How the application answers a read.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Reads {
  AtOnce,
  /// As at once, each when the row says so.
  Hold,
  /// With an error, once it is at this octet.
  FailAt {
    octet: u64,
  },
  /// With an end, once it is at this octet.
  EndAt {
    octet: u64,
  },
  /// With one octet more than it was asked for.
  TooMany,
  /// With no octet.
  Empty,
}

/// A question or a read that was not answered.
pub(super) enum Due {
  Open {
    exchange: ExchangeId,
  },
  Read {
    exchange: ExchangeId,
    offset: u64,
    max: u32,
  },
}

/// What an application knows of its downloads.
#[derive(Default)]
pub struct Downloads {
  /// The answers to the openings to come.
  scripts: VecDeque<Result<DownloadScript, DownloadError>>,
  pub(super) due: VecDeque<Due>,
  /// What is open.
  pub(super) open: Vec<(ExchangeId, DownloadScript)>,
  /// Every opening asked for: its target, its method and the path of its head.
  asked: Vec<(String, DownloadMethod)>,
  /// How many reads the row lets through.
  let_through: usize,
}

impl Downloads {
  /// Notes what the machine asks for, and panics at what it may never ask.
  pub fn take(&mut self, action: &Action<TestApp>) {
    match action {
      Action::OpenDownload {
        exchange,
        target,
        method,
        head,
        ..
      } => {
        assert!(head.path_and_query().unwrap().ends_with(&**target));
        self.asked.push((target.to_string(), *method));
        self.due.push_back(Due::Open {
          exchange: *exchange,
        });
      }
      Action::ReadDownload {
        exchange,
        offset,
        max,
      } => {
        let script = self.script(*exchange).expect("only what is open is read");
        let Body::Pull { length, .. } = script.representation.body else {
          panic!("a splice is not read");
        };
        assert!(length.is_none_or(|length| offset + u64::from(max.get()) <= length));
        let is_out =
          |due: &Due| matches!(due, Due::Read { exchange: other, .. } if other == exchange);
        assert!(!self.due.iter().any(is_out), "one read is out at a time");
        self.due.push_back(Due::Read {
          exchange: *exchange,
          offset: *offset,
          max: max.get(),
        });
      }
      Action::CloseDownload { exchange } => {
        let index = self.open.iter().position(|(open, _)| open == exchange);
        self
          .open
          .remove(index.expect("only what is open is closed"));
        self
          .due
          .retain(|due| !matches!(due, Due::Read { exchange: other, .. } if other == exchange));
      }
      _ => {}
    }
  }

  /// The octets that `splice` stands for. The file is still open.
  pub fn spliced(&self, splice: Splice) -> &[u8] {
    let script = self.script(splice.exchange);
    let script = script.expect("only what is open is spliced");
    assert!(matches!(script.representation.body, Body::Splice { .. }));
    let from = usize::try_from(splice.offset).unwrap();
    &script.octets[from..from + usize::try_from(splice.n).unwrap()]
  }

  fn script(&self, exchange: ExchangeId) -> Option<&DownloadScript> {
    let open = self.open.iter().find(|(open, _)| *open == exchange);
    open.map(|(_, script)| script)
  }

  /// The first thing that can be answered now, taken out.
  fn next(&mut self) -> Option<Due> {
    let index = self.due.iter().position(|due| match due {
      Due::Open { .. } => !self.scripts.is_empty(),
      Due::Read { exchange, .. } => {
        let script = self.script(*exchange).unwrap();
        script.reads != Reads::Hold || self.let_through > 0
      }
    })?;
    self.due.remove(index)
  }
}

impl Harness {
  /// The application answers the next [`Action::OpenDownload`] with `script`, or the one that
  /// waits.
  pub fn download(&mut self, script: Result<DownloadScript, DownloadError>) {
    self.downloads.scripts.push_back(script);
    self.run();
  }

  /// The application answers one read that it holds.
  pub fn read_download(&mut self) {
    self.downloads.let_through = 1;
    self.run();
    assert_eq!(self.downloads.let_through, 0, "no read was held");
  }

  /// The exchange of the last [`Action::OpenDownload`].
  pub fn last_download(&self) -> ExchangeId {
    let seen = self.seen.iter().rev();
    let mut opened = seen.filter_map(|seen| match seen {
      Seen::OpenDownload { exchange } => Some(*exchange),
      _ => None,
    });
    opened.next().expect("a file was asked for")
  }

  /// The application answers that action with `opening`, whether it was answered or not.
  pub fn call_opened(&mut self, opening: Result<DownloadScript, DownloadError>) {
    let exchange = self.last_download();
    self.answer_opening(exchange, opening);
    self.run();
  }

  /// The splice point that is written next, as its offset and its length.
  pub fn splice(&self) -> Option<(u64, u64)> {
    match self.connection.transmit() {
      Transmit::Splice(splice) => Some((splice.offset, splice.n)),
      Transmit::Bytes(_) | Transmit::Empty => None,
    }
  }

  /// Reports `n` octets of the splice point as written, and renders none of them.
  pub fn report_spliced(&mut self, n: u64) {
    self.call(|connection, now| connection.handle_spliced(now, n));
    self.run();
  }

  /// The file of the last [`Action::OpenDownload`] fails.
  pub fn fail_download(&mut self) {
    let exchange = self.last_download();
    self.call(|connection, now| {
      connection.handle_download_ended(now, exchange, Err(DownloadError::Failed));
    });
    self.run();
  }

  /// Every target that was asked for, and with which method.
  pub fn opened(&self) -> &[(String, DownloadMethod)] {
    &self.downloads.asked
  }

  /// How many files are open.
  pub fn open_files(&self) -> usize {
    self.downloads.open.len()
  }

  /// Answers one thing the machine asked about a file. Answers whether there was anything.
  pub(super) fn serve_download(&mut self) -> bool {
    match self.downloads.next() {
      None => false,
      Some(Due::Open { exchange }) => {
        let script = self.downloads.scripts.pop_front().unwrap();
        self.answer_opening(exchange, script);
        true
      }
      Some(Due::Read {
        exchange,
        offset,
        max,
      }) => {
        self.serve_read(exchange, offset, max);
        true
      }
    }
  }

  fn answer_opening(
    &mut self,
    exchange: ExchangeId,
    opening: Result<DownloadScript, DownloadError>,
  ) {
    let result = opening.map(|script| {
      let representation = script.representation.clone();
      self.downloads.open.push((exchange, script));
      representation
    });
    self.call(|connection, now| connection.handle_download_opened(now, exchange, result));
  }

  fn serve_read(&mut self, exchange: ExchangeId, offset: u64, max: u32) {
    self.downloads.let_through = 0;
    let script = self.downloads.script(exchange).unwrap();
    let from = usize::try_from(offset).unwrap();
    let most = usize::try_from(max).unwrap();
    let whole = script.octets.len();
    // A range can begin behind the octet a script fails at, and then it gets none.
    let until =
      |end: usize| script.octets[from..end.min(whole).min(from + most).max(from)].to_vec();
    let answer = match script.reads {
      Reads::Hold | Reads::AtOnce if from == whole => Err(Ok(())),
      Reads::Hold | Reads::AtOnce => Ok(until(whole)),
      Reads::FailAt { octet } if offset == octet => Err(Err(DownloadError::Failed)),
      Reads::EndAt { octet } if offset == octet => Err(Ok(())),
      Reads::FailAt { octet } | Reads::EndAt { octet } => {
        Ok(until(usize::try_from(octet).unwrap()))
      }
      Reads::TooMany => Ok(script.octets[from..=from + most].to_vec()),
      Reads::Empty => Ok(Vec::new()),
    };
    self.call(|connection, now| match answer {
      Ok(octets) => connection.handle_download_data(now, exchange, octets.into()),
      Err(end) => connection.handle_download_ended(now, exchange, end),
    });
  }
}
