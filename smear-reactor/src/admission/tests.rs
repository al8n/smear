use core::num::NonZeroU32;
use std::{net::IpAddr, sync::Arc};

use super::{Admission, Admitted, Permit};
use crate::Options;

/// `total` connections, of which one address has `each`, and `refusing` more.
fn admission(total: u32, each: u32, refusing: u32) -> Arc<Admission> {
  let some = |n| NonZeroU32::new(n).unwrap();
  let options = Options::new()
    .with_max_connections(some(total))
    .with_max_connections_per_address(some(each))
    .with_max_refusing(some(refusing));
  Arc::new(Admission::new(&options.resolve().unwrap()))
}

fn ip(address: &str) -> IpAddr {
  address.parse().unwrap()
}

fn served(admission: &Arc<Admission>, address: &str) -> Option<Permit> {
  match admission.admit(ip(address)) {
    Admitted::Serve(permit) => Some(permit),
    Admitted::Refuse(_) | Admitted::Close => None,
  }
}

#[test]
fn the_total() {
  let admission = admission(2, 2, 1);
  let first = served(&admission, "10.0.0.1").unwrap();
  let _second = served(&admission, "10.0.0.2").unwrap();
  assert!(served(&admission, "10.0.0.3").is_none());
  drop(first);
  assert!(served(&admission, "10.0.0.3").is_some());
}

#[test]
fn one_client() {
  let admission = admission(9, 2, 1);
  let _held = [(); 2].map(|()| served(&admission, "10.0.0.1").unwrap());
  assert!(served(&admission, "10.0.0.1").is_none());
  assert!(served(&admission, "10.0.0.2").is_some());
}

#[test]
fn an_ipv4_client_on_two_families_is_one() {
  let admission = admission(9, 1, 1);
  let _held = served(&admission, "10.0.0.1").unwrap();
  assert!(served(&admission, "::ffff:10.0.0.1").is_none());
  assert!(served(&admission, "::ffff:10.0.0.2").is_some());
}

#[test]
fn an_ipv6_network_is_one_client() {
  let admission = admission(9, 1, 1);
  let _held = served(&admission, "2001:db8:1:2::1").unwrap();
  assert!(served(&admission, "2001:db8:1:2:ffff::9").is_none());
  assert!(served(&admission, "2001:db8:1:3::1").is_some());
}

#[test]
fn the_refused() {
  let admission = admission(1, 1, 1);
  let _held = served(&admission, "10.0.0.1").unwrap();
  let refused = admission.admit(ip("10.0.0.2"));
  assert!(matches!(refused, Admitted::Refuse(_)));
  assert!(matches!(admission.admit(ip("10.0.0.2")), Admitted::Close));
  drop(refused);
  assert!(matches!(
    admission.admit(ip("10.0.0.2")),
    Admitted::Refuse(_)
  ));
}

#[test]
fn an_address_leaves_the_map() {
  let admission = admission(9, 9, 1);
  let held = [(); 2].map(|()| served(&admission, "10.0.0.1").unwrap());
  assert_eq!(admission.lock().clients.len(), 1);
  drop(held);
  assert!(admission.lock().clients.is_empty());
  assert_eq!(admission.lock().serving, 0);
}

#[test]
fn permits_come_back_in_any_order() {
  let admission = admission(3, 2, 1);
  let first = served(&admission, "10.0.0.1").unwrap();
  let other = served(&admission, "10.0.0.2").unwrap();
  let second = served(&admission, "10.0.0.1").unwrap();
  drop(first);
  drop(second);
  drop(other);
  let _held = [(); 2].map(|()| served(&admission, "10.0.0.1").unwrap());
  assert!(served(&admission, "10.0.0.1").is_none());
  assert!(served(&admission, "10.0.0.2").is_some());
}
