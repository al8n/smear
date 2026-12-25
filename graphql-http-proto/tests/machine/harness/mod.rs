//! A deterministic driver. It does what a driver does and nothing more, and checks the connection
//! after every call, before the next one could settle what the last forgot.

mod ack;
mod answers;
mod clock;
mod downloads;
mod ends;
mod event;
mod headers;
mod probe;
mod socket;
mod source;
mod spools;
mod uploads;

use std::{collections::VecDeque, sync::Arc};

use graphql_http_proto::{
  Action, AuthInput, Connection, Options, Ticket, Transmit, TransportState,
};
use graphql_proto::session::OpId;

pub use ack::{Ack, Rng};
pub use answers::{Seen, Who, who, who_until};
use clock::{TestClock, millis};
pub use downloads::{DownloadScript, Reads};
pub use event::Event;
pub use socket::{Frame, closes, done, failed, next, subscribe, tick, ws_frame, ws_text};
pub use source::ticks;
pub use spools::SpoolMode;
pub use uploads::Reader;

use crate::app::{Classes, TestApp, TestHandler};

/// How many fields one poll may lend.
const BUDGET: usize = 32;

pub struct Harness {
  connection: Connection<TestApp>,
  clock: TestClock,
  ack: Ack,
  rng: Rng,
  /// When a paced client was last served, and what it may read since then, in thousandths of an
  /// octet.
  paced_at: u64,
  allowance: u64,
  /// What the client sent and the connection had no room for yet, as it would wait in the socket.
  unread: Vec<u8>,
  output: Vec<u8>,
  events: Vec<Event>,
  seen: Vec<Seen>,
  /// The questions that are open, the oldest first.
  open: VecDeque<Ticket>,
  /// What each `connection_init` was asked about with.
  inits: Vec<AuthInput>,
  /// The operations whose source was asked for an event, and has not given it.
  demanded: VecDeque<OpId>,
  downloads: downloads::Downloads,
  uploads: uploads::Uploads,
  spools: spools::Spools,
  handler: TestHandler,
  /// How many splice points were written.
  #[allow(dead_code, reason = "the fuzz targets alone read it")]
  spliced: usize,
}

impl Harness {
  pub fn new(options: Options) -> Self {
    let clock = TestClock::new();
    let schemas = Arc::clone(&Classes::get().set);
    let connection = Connection::new(Arc::new(options), schemas, clock.now());
    Self::drive(connection, clock)
  }

  pub fn refusing(options: Options) -> Self {
    let clock = TestClock::new();
    let connection = Connection::refusing(Arc::new(options), clock.now());
    Self::drive(connection, clock)
  }

  fn drive(connection: Connection<TestApp>, clock: TestClock) -> Self {
    let mut harness = Self {
      connection,
      clock,
      ack: Ack::Whole,
      rng: Rng::new(0),
      paced_at: 0,
      allowance: 0,
      unread: Vec::new(),
      output: Vec::new(),
      events: Vec::new(),
      seen: Vec::new(),
      open: VecDeque::new(),
      inits: Vec::new(),
      demanded: VecDeque::new(),
      downloads: downloads::Downloads::default(),
      uploads: uploads::Uploads::default(),
      spools: spools::Spools::default(),
      handler: TestHandler::default(),
      spliced: 0,
    };
    harness.assert_invariants();
    harness.run();
    harness
  }

  fn assert_invariants(&self) {
    #[cfg(feature = "assert-contracts")]
    self.connection.assert_invariants();
  }

  /// Polls once.
  fn poll(&mut self) -> usize {
    let now = self.clock.now();
    self.handler.mono = self.clock.mono();
    self.handler.unix = now.unix;
    let lent = self.connection.poll_resolve(now, &mut self.handler, BUDGET);
    self.assert_invariants();
    while let Some(action) = self.connection.poll_action() {
      let seen = Seen::from(&action);
      match seen {
        Seen::Authenticate { ticket } | Seen::Init { ticket } => self.open.push_back(ticket),
        Seen::SourceDemand { op } => self.demanded.push_back(op),
        _ => {}
      }
      self.seen.push(seen);
      self.downloads.take(&action);
      self.uploads.take(&action);
      self.spools.take(&action);
      if let Action::Authenticate {
        input: input @ AuthInput::WsInit { .. },
        ..
      } = action
      {
        self.inits.push(input);
      }
    }
    while let Some(event) = self.connection.poll_event() {
      self.events.push(event.into());
    }
    lent
  }

  /// Checks that there is nothing left to do: one more poll does nothing.
  fn assert_quiet(&mut self) {
    let before = (self.seen.len(), self.events.len(), self.queued());
    assert_eq!(self.poll(), 0, "a field was left to lend");
    let after = (self.seen.len(), self.events.len(), self.queued());
    assert_eq!(before, after, "a quiet connection had something to do");
  }

  /// One turn of the loop: what the machine asks for, then the level, then what it wants written.
  fn turn(&mut self) {
    loop {
      let mut polls = 0;
      while self.poll() == BUDGET || self.connection.wants_poll() {
        polls += 1;
        assert!(polls < 10_000, "a poll never does what it is wanted for");
      }
      // Whatever became of the client, the application and the disk go on.
      if self.serve_source() || self.serve_download() || self.serve_upload() || self.serve_spool() {
        continue;
      }
      if matches!(
        self.connection.transport(),
        TransportState::Closed | TransportState::Abort
      ) {
        return;
      }
      let offered = self.queued();
      if offered == 0 {
        return;
      }
      let n = match self.ack {
        Ack::Whole => offered,
        Ack::Hold | Ack::Paced { .. } => return,
        Ack::Pieces { .. } => self.rng.up_to(offered),
      };
      self.write(n);
    }
  }

  /// Writes the first `n` octets of what is offered, and reports them.
  fn write(&mut self, n: usize) {
    match self.connection.transmit() {
      Transmit::Bytes(bytes) => {
        self.output.extend_from_slice(&bytes[..n]);
        self.connection.handle_transmitted(self.clock.now(), n);
      }
      Transmit::Splice(splice) => {
        let octets = self.downloads.spliced(splice);
        self.output.extend_from_slice(&octets[..n]);
        let n = u64::try_from(n).unwrap();
        self.connection.handle_spliced(self.clock.now(), n);
        self.spliced += 1;
      }
      Transmit::Empty => panic!("there are no octets to write"),
    }
    self.assert_invariants();
  }

  /// Reads once from the socket, if something waits there and the connection has room.
  fn read(&mut self) -> bool {
    if self.unread.is_empty() {
      return false;
    }
    let Some(buffer) = self.connection.read_buffer() else {
      return false;
    };
    let n = buffer.len().min(self.unread.len());
    buffer[..n].copy_from_slice(&self.unread[..n]);
    self.unread.drain(..n);
    self.connection.handle_read(self.clock.now(), n);
    self.assert_invariants();
    true
  }

  /// Turns the loop until nothing is left to do. What waits in the socket is read before anything
  /// else, so that a loop that runs late reports it before it asks what else is due.
  fn run(&mut self) {
    loop {
      let read = self.read();
      self.turn();
      self.assert_quiet();
      if !read && (self.unread.is_empty() || !self.read_buffer_open()) {
        return;
      }
    }
  }

  /// The client sends `bytes`.
  pub fn feed(&mut self, bytes: &[u8]) {
    self.unread.extend_from_slice(bytes);
    self.run();
  }

  /// The client sends `bytes` in the pieces that `cuts` makes, which are offsets in order.
  pub fn feed_split(&mut self, bytes: &[u8], cuts: &[usize]) {
    let mut from = 0;
    for &cut in cuts {
      self.feed(&bytes[from..cut]);
      from = cut;
    }
    self.feed(&bytes[from..]);
  }

  /// The client's side ends. A driver reads the end of a socket only where it reads, so this panics
  /// while no buffer is offered.
  pub fn eof(&mut self) {
    assert!(self.read_buffer_open(), "a driver would not be reading");
    self.connection.handle_eof(self.clock.now());
    self.assert_invariants();
    self.run();
  }

  /// Writes what a paced client has read by now.
  fn pace(&mut self) {
    let Ack::Paced { bytes_per_sec } = self.ack else {
      return;
    };
    let now = self.clock.mono();
    self.allowance += u64::from(bytes_per_sec) * (now - self.paced_at);
    self.paced_at = now;
    let mut octets = usize::try_from(self.allowance / 1_000).unwrap();
    self.allowance %= 1_000;
    while octets > 0 && self.queued() > 0 {
      let n = octets.min(self.queued());
      self.write(n);
      octets -= n;
    }
  }

  /// Lets `ms` pass, and calls `handle_timeout` at each instant that `poll_timeout` names. Then it
  /// turns the loop once more, at the end.
  pub fn advance(&mut self, ms: u64) {
    let end = self.clock.mono() + ms;
    while let Some(at) = self.connection.poll_timeout().map(millis)
      && at <= end
    {
      self.clock.set_mono(at.max(self.clock.mono()));
      self.pace();
      self.tick();
    }
    self.clock.set_mono(end);
    self.pace();
    self.run();
  }

  /// When the connection wants to be told the time, in milliseconds.
  pub fn next_timeout(&self) -> Option<u64> {
    self.connection.poll_timeout().map(millis)
  }

  /// Lets `ms` pass and calls nothing, as a loop that runs late does.
  pub fn sleep(&mut self, ms: u64) {
    self.clock.set_mono(self.clock.mono() + ms);
  }

  /// Takes the monotonic clock back by `ms`, and calls nothing.
  pub fn rewind(&mut self, ms: u64) {
    self.clock.set_mono(self.clock.mono() - ms);
  }

  /// Calls `handle_timeout` now.
  pub fn tick(&mut self) {
    self.connection.handle_timeout(self.clock.now());
    self.assert_invariants();
    self.run();
  }

  /// Sets the wall clock, and calls nothing. The next call sees it.
  pub fn set_unix(&mut self, unix: i64) {
    self.clock.set_unix(unix);
  }

  pub fn set_ack(&mut self, ack: Ack) {
    if let Ack::Pieces { seed } = ack {
      self.rng = Rng::new(seed);
    }
    self.paced_at = self.clock.mono();
    self.ack = ack;
  }

  /// Writes the first `n` octets of what is offered, whatever the mode.
  pub fn ack(&mut self, n: usize) {
    self.write(n);
    self.run();
  }

  /// All that was written.
  pub fn output(&self) -> &[u8] {
    &self.output
  }

  /// All that was written since the last call, as text.
  pub fn take_output(&mut self) -> String {
    String::from_utf8(core::mem::take(&mut self.output)).unwrap()
  }

  pub fn events(&self) -> &[Event] {
    &self.events
  }

  pub fn transport(&self) -> TransportState {
    self.connection.transport()
  }

  pub fn read_buffer_open(&mut self) -> bool {
    let wants_read = self.connection.wants_read();
    assert_eq!(wants_read, self.connection.read_buffer().is_some());
    wants_read
  }

  /// How many octets are offered and not written: those of one run, or of one splice point.
  pub fn queued(&self) -> usize {
    match self.connection.transmit() {
      Transmit::Bytes(bytes) => bytes.len(),
      Transmit::Splice(splice) => usize::try_from(splice.n).unwrap(),
      Transmit::Empty => 0,
    }
  }
}

/// Runs `script` twice, and once under each of eight seeds of `Ack::Pieces`, and asks for
/// `expected` each time.
pub fn check(options: impl Fn() -> Options, script: impl Fn(&mut Harness), expected: &str) {
  let pieces = (0..8).map(|seed| Ack::Pieces { seed });
  for ack in [Ack::Whole, Ack::Whole].into_iter().chain(pieces) {
    let mut harness = Harness::new(options());
    harness.set_ack(ack);
    script(&mut harness);
    assert_output(&harness, expected, &format!("{ack:?}"));
  }
}

/// Asks for `expected` as all that was written.
pub fn assert_output(harness: &Harness, expected: &str, when: &str) {
  assert_eq!(
    String::from_utf8_lossy(harness.output()),
    expected,
    "{when}"
  );
}

/// Calls `check` with every single cut of `input`, then with 64 sets of cuts by `seed`.
pub fn every_split(input: &[u8], seed: u64, mut check: impl FnMut(&[usize])) {
  for cut in 1..input.len() {
    check(&[cut]);
  }
  let mut rng = Rng::new(seed);
  for _ in 0..64 {
    let count = rng.up_to(8);
    let mut cuts: Vec<usize> = (0..count).map(|_| rng.up_to(input.len() - 1)).collect();
    cuts.sort_unstable();
    cuts.dedup();
    check(&cuts);
  }
}
