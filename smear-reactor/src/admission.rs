//! Which sockets are served, which are refused, and which are closed.

use core::num::NonZeroU32;
use std::{
  collections::HashMap,
  net::{IpAddr, Ipv6Addr},
  sync::{Arc, Mutex, MutexGuard, PoisonError},
};

use crate::Resolved;

/// Who has a socket: the total, each client, and the refused. One lock over the three.
pub(crate) struct Admission {
  max_connections: NonZeroU32,
  max_connections_per_address: NonZeroU32,
  max_refusing: NonZeroU32,
  held: Mutex<Held>,
}

#[derive(Default)]
struct Held {
  serving: u32,
  refusing: u32,
  /// How many of `serving` each client has. One that has none is not in it.
  clients: HashMap<IpAddr, u32>,
}

/// What becomes of a socket.
pub(crate) enum Admitted {
  Serve(Permit),
  /// It is told 503.
  Refuse(Permit),
  Close,
}

/// One place under the limits, which its drop gives back.
pub(crate) struct Permit {
  admission: Arc<Admission>,
  place: Place,
}

#[derive(Clone, Copy)]
enum Place {
  /// Of a connection of this client's.
  Serving(IpAddr),
  Refusing,
}

impl Admission {
  pub(crate) fn new(options: &Resolved) -> Self {
    Self {
      max_connections: options.max_connections,
      max_connections_per_address: options.max_connections_per_address,
      max_refusing: options.max_refusing,
      held: Mutex::default(),
    }
  }

  /// Finds a place for a socket from `address`.
  pub(crate) fn admit(self: &Arc<Self>, address: IpAddr) -> Admitted {
    let client = client(address);
    let mut held = self.lock();
    let of_client = held.clients.get(&client).copied().unwrap_or(0);
    let has_room = held.serving < self.max_connections.get();
    if has_room && of_client < self.max_connections_per_address.get() {
      held.serving = held.serving.saturating_add(1);
      held.clients.insert(client, of_client.saturating_add(1));
      return Admitted::Serve(self.permit(Place::Serving(client)));
    }
    if held.refusing < self.max_refusing.get() {
      held.refusing = held.refusing.saturating_add(1);
      return Admitted::Refuse(self.permit(Place::Refusing));
    }
    Admitted::Close
  }

  fn permit(self: &Arc<Self>, place: Place) -> Permit {
    Permit {
      admission: Arc::clone(self),
      place,
    }
  }

  /// Nothing under the lock can panic half-way.
  fn lock(&self) -> MutexGuard<'_, Held> {
    self.held.lock().unwrap_or_else(PoisonError::into_inner)
  }
}

impl Drop for Permit {
  fn drop(&mut self) {
    let mut held = self.admission.lock();
    let Place::Serving(client) = self.place else {
      held.refusing = held.refusing.saturating_sub(1);
      return;
    };
    held.serving = held.serving.saturating_sub(1);
    let left = held.clients.get(&client).copied().unwrap_or(0);
    match left.saturating_sub(1) {
      0 => held.clients.remove(&client),
      left => held.clients.insert(client, left),
    };
  }
}

/// The client that `address` is one address of.
///
/// An IPv4 client of a listener for both families is the same client on either. An IPv6 client is
/// counted by its first 64 bits: whoever has one network of that size has all of its addresses.
fn client(address: IpAddr) -> IpAddr {
  match address.to_canonical() {
    IpAddr::V6(address) => {
      let [a, b, c, d, ..] = address.segments();
      IpAddr::V6(Ipv6Addr::new(a, b, c, d, 0, 0, 0, 0))
    }
    address => address,
  }
}

#[cfg(test)]
mod tests;
