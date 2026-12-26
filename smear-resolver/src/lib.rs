#![doc = include_str!("../README.md")]
#![deny(missing_docs)]
// All of the crate's `unsafe` is in `held`, which is the one module that allows it.
#![deny(unsafe_code)]
#![cfg_attr(
  not(test),
  deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::panic_in_result_fn,
    clippy::indexing_slicing,
    clippy::integer_division,
    clippy::arithmetic_side_effects,
    clippy::unreachable,
    clippy::todo,
    clippy::unimplemented,
    clippy::string_slice
  )
)]

mod failure;
#[allow(unsafe_code)]
mod held;
mod input;
mod kind;
mod level;
#[cfg(doctest)]
mod refusals;
mod resolver;
#[cfg_attr(
  not(test),
  expect(dead_code, reason = "whoever serves a schema calls a table")
)]
mod table;
#[cfg(test)]
mod testing;
mod value;

pub use failure::Failure;
pub use held::{Held, Holds, Lent};
#[doc(hidden)]
pub use input::__has_unique_names;
pub use input::{Arguments, Fields, Input, Items, Member, Own, Shape, Written};
pub use kind::{Boxed, Boxes, Kind, Local, Shared, pin};
pub use level::{Each, Level};
pub use packvec_0_1::Utf8Bytes;
pub use resolver::{Cx, Resolver, Want};
pub use table::{
  Answer, Answers, ObjectAnswers, Root, blocking, lend, lend_option, level, now, object, read,
  root, try_lend, try_read,
};
#[doc(hidden)]
pub use value::OutputKind;
pub use value::{List, Object, ObjectType, Output, Type, Value};
