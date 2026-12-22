use core::{num::NonZeroU32, time::Duration};

use super::{Options, OptionsError, nz};

const THREE: NonZeroU32 = nz(3);

#[test]
fn the_defaults() {
  let resolved = Options::default().resolve().unwrap();
  assert_eq!(resolved.max_connections.get(), 10_000);
  assert_eq!(resolved.max_connections_per_address.get(), 256);
  assert_eq!(resolved.max_refusing.get(), 64);
  assert_eq!(*resolved.machine, graphql_http_proto::Options::new());
}

#[test]
fn each_setter_sets_its_own() {
  let machine = graphql_http_proto::Options::new().with_idle_timeout(Duration::from_secs(7));
  let resolved = Options::new()
    .with_machine(machine.clone())
    .with_max_connections(THREE)
    .resolve()
    .unwrap();
  assert_eq!(*resolved.machine, machine);
  assert_eq!(resolved.max_connections, THREE);
  let resolved = Options::new()
    .with_max_connections_per_address(THREE)
    .resolve()
    .unwrap();
  assert_eq!(resolved.max_connections_per_address, THREE);
  let resolved = Options::new().with_max_refusing(THREE).resolve().unwrap();
  assert_eq!(resolved.max_refusing, THREE);
}

#[test]
fn a_refused_client_has_the_refusing_timeout() {
  let second = Duration::from_secs(1);
  let machine = graphql_http_proto::Options::new().with_plain_body_max(5);
  let resolved = Options::new()
    .with_machine(machine.clone())
    .with_refusing_timeout(second)
    .resolve()
    .unwrap();
  let refusing = machine
    .with_header_timeout(second)
    .with_idle_timeout(second)
    .with_linger_timeout(second)
    .with_write_stall_timeout(second)
    .with_rate_window(second);
  assert_eq!(*resolved.refusing, refusing);
}

#[test]
fn a_refusing_timeout_of_zero_is_refused() {
  let refused = Options::new()
    .with_refusing_timeout(Duration::ZERO)
    .resolve();
  assert_eq!(refused, Err(OptionsError::NoRefusingTimeout));
  let error: &dyn core::error::Error = &OptionsError::NoRefusingTimeout;
  assert!(!error.to_string().is_empty());
}

#[cfg(feature = "serde")]
mod serde {
  use ::serde::{
    Deserialize as _,
    de::value::{Error, MapDeserializer},
  };

  use super::{Options, THREE};

  /// Options with these fields, each a number.
  fn read(fields: &[(&str, u32)]) -> Result<Options, Error> {
    Options::deserialize(MapDeserializer::new(fields.iter().copied()))
  }

  #[test]
  fn nothing_said_is_the_default() {
    assert_eq!(read(&[]).unwrap(), Options::new());
  }

  #[test]
  fn a_field_is_read_and_no_other_is_known() {
    let expected = Options::new().with_max_refusing(THREE);
    assert_eq!(read(&[("max_refusing", 3)]).unwrap(), expected);
    assert!(read(&[("max_refused", 3)]).is_err());
  }
}
