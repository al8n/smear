//! The connection as a driver sees it: octets and times in, octets and notices out. Each row states
//! the whole output it expects.

mod app;
mod auth;
mod clock;
mod cors;
mod credential;
mod get;
mod harness;
mod heads;
mod invite;
mod limits;
mod order;
mod post;
mod rates;
mod refused;
mod reply;
mod rest;
mod shutdown;
mod stream;
mod timers;
