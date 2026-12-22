//! Fuzz targets for the server's protocol machine.
//!
//! The driver, the application and the requests are those of the rows in `tests/machine`, included
//! by path. They check the connection after every call and refuse what a connection may never ask
//! of a driver, so a target adds inputs and assertions and no second driver.

#[path = "../../tests/machine/app.rs"]
#[allow(dead_code)]
mod app;
#[path = "../../tests/machine/harness/mod.rs"]
#[allow(dead_code, unused_imports)]
mod harness;
#[path = "../../tests/machine/reply.rs"]
#[allow(dead_code)]
mod reply;

pub mod bytes;
mod check;
mod options;
mod read;
pub mod script;

pub use check::Reach;
