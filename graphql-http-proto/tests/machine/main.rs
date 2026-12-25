//! The connection as a driver sees it: octets and times in, octets and notices out. Each row states
//! the whole output it expects.

mod app;
mod auth;
mod clock;
mod cors;
mod credential;
mod cuts;
mod downloads;
mod drain;
mod forms;
mod gate;
mod get;
mod harness;
mod headers;
mod heads;
mod invite;
mod limits;
mod order;
mod outlives;
mod post;
mod protocol;
mod rates;
mod refused;
mod reply;
mod rest;
mod rounds;
mod shutdown;
mod socket;
mod splices;
mod stream;
mod timers;
mod upgrade;
mod uploads;
