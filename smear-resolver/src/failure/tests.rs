use core::error::Error;
use std::io;

use crate::{Failure, Level};

#[test]
fn a_client_reads_what_is_stated() {
  let failure = Failure::new("there is no such product").with_code("NOT_FOUND");
  assert_eq!(failure.message(), "there is no such product");
  assert_eq!(failure.code(), Some("NOT_FOUND"));
  assert_eq!(failure.to_string(), "there is no such product");
  assert!(failure.cause().is_none() && failure.source().is_none());
  let made = Failure::new(format!("no {}", "tea"));
  assert_eq!((made.message(), made.code()), ("no tea", None));
}

#[test]
fn an_internal_error_is_hidden() {
  let failure = Failure::internal(io::Error::other("10.0.0.7 refused the password"));
  assert_eq!(
    (failure.message(), failure.code()),
    ("internal error", None)
  );
  assert_eq!(failure.to_string(), "internal error");
  let cause = failure.cause().map(ToString::to_string);
  assert_eq!(cause.as_deref(), Some("10.0.0.7 refused the password"));
  assert!(failure.source().is_some());
  // Text will do for an error that cannot leave its thread.
  let failure = Failure::internal("no disk".to_owned()).with_code("INTERNAL");
  assert_eq!(
    (failure.message(), failure.code()),
    ("internal error", Some("INTERNAL"))
  );
  assert_eq!(
    failure.cause().map(ToString::to_string).as_deref(),
    Some("no disk")
  );
}

#[test]
fn an_internal_error_at_a_place_keeps_its_cause() {
  let failure = Failure::internal(io::Error::other("10.0.0.7 refused the password")).at("after");
  assert_eq!(failure.message(), "`after`: internal error");
  assert_eq!(
    failure.cause().map(ToString::to_string).as_deref(),
    Some("10.0.0.7 refused the password")
  );
}

#[test]
fn what_is_printed_says_that_there_is_a_cause_and_not_which() {
  let hidden = Failure::internal(io::Error::other("10.0.0.7 refused the password"));
  assert_eq!(
    format!("{hidden:?}"),
    r#"Failure { message: "internal error", code: None, .. }"#
  );
  let stated = Failure::new("sold out").with_code("GONE");
  assert_eq!(
    format!("{stated:?}"),
    r#"Failure { message: "sold out", code: Some("GONE") }"#
  );
  let each = Level::of(&[&1]).try_map(|_| Err::<i32, _>(hidden.clone()));
  assert_eq!(format!("{each:?}"), format!("Each([Err({hidden:?})])"));
}

#[test]
fn a_clone_shares_what_it_says_and_a_code_is_of_one_alone() {
  let failure = Failure::internal("no disk");
  let clone = failure.clone();
  let causes = (failure.cause().unwrap(), clone.cause().unwrap());
  assert!(core::ptr::addr_eq(causes.0, causes.1));
  let coded = clone.with_code("DISK");
  assert_eq!((failure.code(), coded.code()), (None, Some("DISK")));
}

#[test]
fn it_is_one_word() {
  assert_eq!(size_of::<Option<Failure>>(), size_of::<usize>());
  assert_eq!(size_of::<Result<i32, Failure>>(), 2 * size_of::<usize>());
}
