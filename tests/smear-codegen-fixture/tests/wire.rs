//! The `wire` tree: its items under serde, in the JSON that GraphQL speaks.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{from_str, to_string};
use smear_codegen_fixture::wire::wire::{
  Color, Holder, NodeValue, Opts, Page, Patch, Pick, Range, Repo, Shelf, Taken, User,
};

/// What `json` reads as, written again.
fn read<T: Serialize + DeserializeOwned>(json: &str) -> String {
  let value: T = from_str(json).unwrap_or_else(|error| panic!("{json}: {error}"));
  to_string(&value).unwrap_or_else(|error| panic!("{json}: {error}"))
}

/// Why `json` is not read as a `T`.
fn refused<T: DeserializeOwned>(json: &str) -> String {
  match from_str::<T>(json) {
    Ok(_) => panic!("{json} was read"),
    Err(error) => error.to_string(),
  }
}

/// Asserts that `json` reads as a `T` that is written as `json`.
fn round<T: Serialize + DeserializeOwned>(json: &str) {
  assert_eq!(read::<T>(json), json);
}

#[test]
fn names_are_the_schemas_and_an_absent_value_is_null() {
  round::<User>(r#"{"userID":"7","name":null}"#);
  round::<Color>(r#""IN_PROGRESS""#);
  round::<Pick>(r#"{"id":"7"}"#);
  round::<Pick>(r#"{"byName":"a"}"#);
  assert_eq!(
    read::<User>(r#"{"userID":"7","more":1}"#),
    r#"{"userID":"7","name":null}"#
  );
  assert!(refused::<User>(r#"{"name":"a"}"#).contains("userID"));
  refused::<Pick>(r#"{"id":"7","byName":null}"#);
  refused::<Pick>(r#"{"byName":null}"#);
}

#[test]
fn an_inputs_default_is_what_a_missing_field_reads_as() {
  assert_eq!(read::<Opts>("{}"), r#"{"limit":10,"after":null}"#);
  refused::<Opts>(r#"{"limit":null}"#);
  assert_eq!(read::<Taken>("{}"), r#"{"limit":10,"default_limit":null}"#);
  assert_eq!(
    read::<Taken>(r#"{"limit":null}"#),
    r#"{"limit":null,"default_limit":null}"#
  );
}

#[test]
fn an_objects_default_is_not_read_into_it() {
  assert!(refused::<Repo>(r#"{"scores":{}}"#).contains("stars"));
}

#[test]
fn a_presence_tells_absent_from_null() {
  round::<Patch>("{}");
  round::<Patch>(r#"{"bio":null}"#);
  round::<Patch>(r#"{"bio":"a"}"#);
}

#[test]
fn a_generic_item_reads_what_its_arguments_read() {
  round::<Page<Option<i32>>>(r#"{"first":1,"maybe":null}"#);
  round::<Shelf<Option<i32>>>(r#"{"page":{"first":1,"maybe":2}}"#);
  round::<Range<Option<i32>>>(r#"{"max":null,"min":null}"#);
  assert!(refused::<Range<Option<i32>>>(r#"{"min":1}"#).contains("max"));
}

#[test]
fn a_union_and_an_interface_are_tagged_by_the_types_name() {
  round::<Holder>(
    r#"{"node":{"__typename":"Tag","key":"1"},"hit":{"__typename":"User","userID":"7","name":null},"color":"DONE"}"#,
  );
  round::<NodeValue>(r#"{"__typename":"Tag","key":"1"}"#);
  round::<Repo>(r#"{"stars":1,"scores":{"1":2}}"#);
  round::<Holder>(
    r#"{"node":null,"hit":{"__typename":"Repo","stars":1,"scores":{"1":2}},"color":"DONE"}"#,
  );
}
