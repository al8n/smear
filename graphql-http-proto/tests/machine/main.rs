//! The connection as a driver sees it: octets and times in, octets and notices out. Each row states
//! the whole output it expects.

mod app;
mod clock;
mod cors;
mod harness;
mod heads;
mod reply;
mod rest;
mod timers;
