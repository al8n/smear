//! The `arguments` tree: the struct of each field's arguments, compiled and run.

use packvec::Utf8Bytes;
use serde_json::{from_str, to_string};
use smear_codegen_fixture::arguments::app::{
  AnswersUserOrdersArgs, NodeRelatedArgs, Order, QueryUserArgs, Range, UserOrdersArgs,
  UserRelatedArgs,
};

fn tags() -> Vec<Utf8Bytes> {
  vec![Utf8Bytes::from_static("new")]
}

#[test]
fn each_argument_starts_at_its_default() {
  let args = UserOrdersArgs::new(tags());
  assert_eq!(args.first(), 10);
  assert!(args.after().is_none());
  assert_eq!(args.by(), Order::Newest);
  assert_eq!(args.tags(), tags());
  assert_eq!(args.within().from(), Some(1));
  assert_eq!(args.within().to(), 100);
  assert!(args.near().is_none());
}

#[test]
fn an_object_and_its_interface_have_each_their_own() {
  const NODE: NodeRelatedArgs = NodeRelatedArgs::new();
  const USER: UserRelatedArgs = UserRelatedArgs::new();
  assert_eq!(NODE.first(), 5);
  assert_eq!((USER.first(), USER.by()), (8, None));
}

#[test]
fn an_argument_is_set_as_an_input_field_is() {
  let mut args = UserOrdersArgs::new(tags())
    .with_first(3)
    .with_after(String::from("c1"))
    .with_within(Range::new().with_to(7));
  args.set_by(Order::Oldest);
  let copy = args.clone();
  assert_eq!(copy.first(), 3);
  assert_eq!(copy.after().map(ToString::to_string).as_deref(), Some("c1"));
  assert_eq!(copy.within().to(), 7);
  assert_eq!(copy.by(), Order::Oldest);
  let printed = format!("{copy:?}");
  assert!(printed.starts_with("UserOrdersArgs {"), "{printed}");
}

#[test]
fn a_required_argument_is_a_parameter() {
  let args = QueryUserArgs::new(Utf8Bytes::from_static("u1"));
  assert_eq!(args.id(), "u1");
}

#[test]
fn a_missing_argument_reads_its_default() {
  let args: UserOrdersArgs = from_str(r#"{"tags":["new"]}"#).expect("the arguments");
  assert_eq!(args.first(), 10);
  assert_eq!(args.by(), Order::Newest);
  assert_eq!(args.within().from(), Some(1));
  assert_eq!(
    to_string(&args).expect("JSON"),
    concat!(
      r#"{"first":10,"after":null,"by":"NEWEST","tags":["new"],"#,
      r#""within":{"from":1,"to":100},"near":null,"old":null}"#
    )
  );
  assert!(from_str::<UserOrdersArgs>("{}").is_err());
}

/// Answers how many orders it was asked for.
struct Orders;

impl AnswersUserOrdersArgs for Orders {
  fn answer(&self, args: &UserOrdersArgs) -> String {
    args.first().to_string()
  }
}

#[test]
fn a_plugin_names_the_struct() {
  assert_eq!(Orders.answer(&UserOrdersArgs::new(tags())), "10");
}
