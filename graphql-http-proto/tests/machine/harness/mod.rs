//! A deterministic driver. It does what a driver does and nothing more, and checks the connection
//! after every call, before the next one could settle what the last forgot.

mod ack;
mod clock;

use std::sync::Arc;

use graphql_http_proto::{Connection, Event, Options, SchemaSet, Transmit, TransportState};

pub use ack::Ack;
use ack::Rng;
use clock::{TestClock, millis};

use crate::app::TestApp;

pub struct Harness {
  connection: Connection<TestApp>,
  clock: TestClock,
  ack: Ack,
  rng: Rng,
  /// What the client sent and the connection had no room for yet, as it would wait in the socket.
  unread: Vec<u8>,
  output: Vec<u8>,
  events: Vec<Event>,
}

impl Harness {
  pub fn new(options: Options) -> Self {
    let clock = TestClock::new();
    let schemas = Arc::new(SchemaSet::new());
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
      unread: Vec::new(),
      output: Vec::new(),
      events: Vec::new(),
    };
    harness.assert_invariants();
    harness.run();
    harness
  }

  fn assert_invariants(&self) {
    #[cfg(feature = "assert-contracts")]
    self.connection.assert_invariants();
  }

  /// One turn of the loop: what the machine asks for, then the level, then what it wants written.
  fn turn(&mut self) {
    loop {
      assert!(
        self.connection.poll_action().is_none(),
        "a head asks nothing of the driver"
      );
      while let Some(event) = self.connection.poll_event() {
        self.events.push(event);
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
        Ack::Hold => return,
        Ack::Pieces { .. } => self.rng.up_to(offered),
      };
      self.write(n);
    }
  }

  /// Writes the first `n` octets of what is offered, and reports them.
  fn write(&mut self, n: usize) {
    let Transmit::Bytes(bytes) = self.connection.transmit() else {
      panic!("there are no octets to write");
    };
    self.output.extend_from_slice(&bytes[..n]);
    self.connection.handle_transmitted(self.clock.now(), n);
    self.assert_invariants();
  }

  /// Turns the loop, and gives the connection what waits in the socket while it has room.
  fn run(&mut self) {
    loop {
      self.turn();
      if self.unread.is_empty() {
        return;
      }
      let Some(buffer) = self.connection.read_buffer() else {
        return;
      };
      let n = buffer.len().min(self.unread.len());
      buffer[..n].copy_from_slice(&self.unread[..n]);
      self.unread.drain(..n);
      self.connection.handle_read(self.clock.now(), n);
      self.assert_invariants();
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

  /// Lets `ms` pass, and calls `handle_timeout` at each instant that `poll_timeout` names.
  pub fn advance(&mut self, ms: u64) {
    let end = self.clock.mono() + ms;
    while let Some(at) = self.connection.poll_timeout().map(millis)
      && at <= end
    {
      self.clock.set_mono(at.max(self.clock.mono()));
      self.tick();
    }
    self.clock.set_mono(end);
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

  pub fn events(&self) -> &[Event] {
    &self.events
  }

  pub fn transport(&self) -> TransportState {
    self.connection.transport()
  }

  pub fn read_buffer_open(&mut self) -> bool {
    self.connection.read_buffer().is_some()
  }

  /// How many octets are offered and not written.
  pub fn queued(&self) -> usize {
    match self.connection.transmit() {
      Transmit::Bytes(bytes) => bytes.len(),
      Transmit::Splice(splice) => panic!("nothing is spliced: {splice:?}"),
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
