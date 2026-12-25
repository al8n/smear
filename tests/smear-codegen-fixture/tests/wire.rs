//! The `wire` tree: its items under serde, in the JSON that GraphQL speaks.

use serde::{Serialize, de::DeserializeOwned};
use serde_json::{from_str, to_string};
use smear_codegen_fixture::wire::wire::{
  Both, Color, EdgeUserValue, Filter, Holder, Listed, NodeValue, Opts, Page, Patch, Pick, Range,
  Repo, Scores, Search, Shelf, Slot, Tag, Taken, User, Wrapped,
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
  assert!(refused::<Repo>("{}").contains("stars"));
  refused::<Repo>(r#"{"stars":null}"#);
  // A nullable field with a default reads a missing value as none.
  assert_eq!(read::<Repo>(r#"{"stars":1}"#), r#"{"stars":1,"note":null}"#);
  round::<Repo>(r#"{"stars":1,"note":null}"#);
}

#[test]
fn a_field_with_no_default_reads_what_its_type_reads() {
  // Non-null: a missing value is serde's error, and a null is the type's.
  refused::<User>(r#"{"userID":null}"#);
  // Nullable: both are none.
  assert_eq!(
    read::<User>(r#"{"userID":"7"}"#),
    r#"{"userID":"7","name":null}"#
  );
  round::<User>(r#"{"userID":"7","name":null}"#);
  // A bare parameter is what its argument is.
  assert_eq!(read::<Wrapped<Option<i32>>>("{}"), r#"{"v":null}"#);
  assert!(refused::<Wrapped<i32>>("{}").contains("`v`"));
  refused::<Wrapped<i32>>(r#"{"v":null}"#);
}

#[test]
fn a_default_of_rust_is_what_a_missing_field_reads() {
  assert_eq!(read::<Both>("{}"), r#"{"n":7}"#);
  round::<Both>(r#"{"n":null}"#);
}

#[test]
fn a_default_the_item_cannot_hold_makes_the_field_required() {
  assert!(refused::<Listed<i32>>("{}").contains("`l`"));
  round::<Listed<i32>>(r#"{"l":null}"#);
  round::<Listed<i32>>(r#"{"l":[2]}"#);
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
  round::<EdgeUserValue>(r#"{"__typename":"UserEdge","node":{"userID":"7","name":null}}"#);
  round::<Holder>(r#"{"node":null,"hit":{"__typename":"Repo","stars":1,"note":2},"color":"DONE"}"#);
}

#[test]
fn a_map_keyed_by_an_integer_reads_back_on_its_own_object() {
  round::<Scores>(r#"{"scores":{"1":2}}"#);
}

#[test]
fn an_input_union_reads_back() {
  round::<Filter>(r#"{"byName":{"name":"a"}}"#);
  round::<Filter>(r#"{"int":5}"#);
  round::<Filter>(r#"{"intList":[1]}"#);
  refused::<Filter>(r#"{"int":null}"#);
  refused::<Filter>(r#"{"int":5,"intList":[1]}"#);
  assert_eq!(
    read::<Search>("{}"),
    r#"{"filter":{"byName":{"name":"a"}}}"#
  );
}

#[test]
fn a_bounded_item_reads_back() {
  round::<Slot<Option<Tag>>>(r#"{"value":{"key":"1"}}"#);
  round::<Slot<Option<Tag>>>(r#"{"value":null}"#);
}
