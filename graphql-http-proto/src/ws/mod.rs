//! The WebSocket phase of a connection: the upgrade, the socket, and graphql-transport-ws on it.

pub(crate) mod close;
mod drain;
mod message;
mod protocol;
pub(crate) mod socket;
pub(crate) mod upgrade;
