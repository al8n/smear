use core::time::Duration;
use std::sync::Arc;

use super::{Connection, Transmit, TransportState};
use crate::{Event, Instant, Now, Options, SchemaSet, StaleKind, app::tests::MockApp};

const NOW: Now = Now {
  mono: Instant::from_duration(Duration::ZERO),
  unix: 1_700_000_000,
};

fn fresh() -> Connection<MockApp> {
  Connection::new(Arc::new(Options::new()), Arc::new(SchemaSet::new()), NOW)
}

/// The connection refused one report of octets, and was cut over it.
fn assert_cut(connection: &mut Connection<MockApp>) {
  assert_eq!(
    connection.poll_event(),
    Some(Event::Stale {
      what: StaleKind::Contract
    })
  );
  assert_eq!(connection.poll_event(), None);
  assert_eq!(connection.transport(), TransportState::Closed);
  assert_eq!(connection.transmit(), Transmit::Empty);
  assert_eq!(connection.poll_timeout(), None);
  assert!(connection.read_buffer().is_none());
  assert!(connection.is_finished());
}

#[test]
fn the_connection_is_send() {
  fn send<T: Send>() {}
  send::<Connection<MockApp>>();
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn a_drivers_mistake_is_not_taken_from_a_splice() {
  let mut connection = fresh();
  connection.handle_spliced(NOW, 1);
  assert_cut(&mut connection);
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn a_drivers_mistake_is_not_taken_from_a_read() {
  let mut connection = fresh();
  let offered = connection.read_buffer().unwrap().len();
  connection.handle_read(NOW, offered + 1);
  assert_cut(&mut connection);
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn a_call_takes_the_buffer_back() {
  let mut connection = fresh();
  connection.read_buffer().unwrap()[..3].copy_from_slice(b"GET");
  connection.handle_timeout(NOW);
  connection.handle_read(NOW, 3);
  assert_cut(&mut connection);
}

#[test]
#[cfg_attr(
  feature = "assert-contracts",
  should_panic(expected = "the driver reported what the connection never offered")
)]
fn a_drivers_mistake_is_not_taken_from_a_write() {
  let mut connection = fresh();
  connection.handle_transmitted(NOW, 1);
  assert_cut(&mut connection);
}

#[test]
fn octets_that_cross_a_cut_are_no_mistake() {
  let mut connection = fresh();
  connection.handle_reset(NOW);
  connection.handle_read(NOW, 1);
  connection.handle_transmitted(NOW, 1);
  connection.handle_spliced(NOW, 1);
  assert_eq!(connection.poll_event(), None);
  assert!(connection.is_finished());
}

#[test]
fn nothing_reported_is_no_mistake() {
  let mut connection = fresh();
  connection.handle_read(NOW, 0);
  connection.handle_transmitted(NOW, 0);
  connection.handle_spliced(NOW, 0);
  assert_eq!(connection.poll_event(), None);
  assert!(connection.poll_action().is_none());
}

#[test]
fn a_level_never_goes_back() {
  let mut connection = fresh();
  connection.raise(TransportState::CloseAfterFlush);
  connection.raise(TransportState::Lingering);
  assert_eq!(connection.transport(), TransportState::CloseAfterFlush);
  connection.raise(TransportState::Abort);
  connection.raise(TransportState::Closed);
  assert_eq!(connection.transport(), TransportState::Abort);
}
