use std::sync::Arc;

use ::fulmar::proto::h1::{Connection, General, Item, Server};
use bytes_1::Bytes;
use graphql_proto::{
  coerce::{Build, Input, InputKind, Literal, Refusal, coerce_variable_values},
  json::{DEFAULT_MAX_DEPTH, read},
};
use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{ExecutableDocument, OperationDefinition, TypeSystemDocument},
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use super::{Decoded, UploadTable, Variables, VariablesAt};
use crate::{ExchangeId, PartId, RequestHead, UploadId};

#[derive(Clone, Debug, PartialEq)]
enum TestVal {
  Null,
  Int(i32),
  Float(f64),
  Str(String),
  Bool(bool),
  List(Vec<TestVal>),
  Obj(Vec<(String, TestVal)>),
}

struct TestBuilder;

impl Build for TestBuilder {
  type Value = TestVal;

  fn null(&mut self) -> Self::Value {
    TestVal::Null
  }
  fn int(&mut self, v: i32) -> Self::Value {
    TestVal::Int(v)
  }
  fn float(&mut self, v: f64) -> Self::Value {
    TestVal::Float(v)
  }
  fn string(&mut self, v: &str) -> Self::Value {
    TestVal::Str(v.to_owned())
  }
  fn boolean(&mut self, v: bool) -> Self::Value {
    TestVal::Bool(v)
  }
  fn enum_value(&mut self, name: &str) -> Self::Value {
    TestVal::Str(name.to_owned())
  }
  fn list(&mut self, items: Vec<Self::Value>) -> Self::Value {
    TestVal::List(items)
  }
  fn object(&mut self, fields: Vec<(&str, Self::Value)>) -> Self::Value {
    TestVal::Obj(fields.into_iter().map(|(k, v)| (k.to_owned(), v)).collect())
  }
  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Self::Value, Refusal> {
    Err(Refusal::new("unsupported"))
  }
  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Self::Value, Refusal> {
    Err(Refusal::new("unsupported"))
  }
}

fn build_schema(sdl: &str) -> Schema {
  let doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .unwrap();
  Schema::build(&doc).unwrap()
}

fn parse_operation(src: &str) -> ExecutableDocument<&str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(src)
  .unwrap()
}

fn first_operation<'a>(doc: &'a ExecutableDocument<&'a str>) -> &'a OperationDefinition<&'a str> {
  graphql_proto::get_operation(doc, None).unwrap()
}

fn sample_exchange_and_head() -> (ExchangeId, Arc<RequestHead>) {
  let mut connection = Connection::<Server, General>::new();
  let mut items =
    connection.handle(b"POST /graphql HTTP/1.1\r\nHost: h\r\nContent-Length: 0\r\n\r\n");
  let Some(Item::Head { exchange, view, .. }) = items.next().unwrap() else {
    panic!("expected request head");
  };
  (exchange, Arc::new(RequestHead::keep(&view)))
}

#[test]
fn absent_variables_read_as_an_empty_object() {
  let absent = Variables::Absent;
  assert_eq!(absent.kind(), InputKind::Object);
  assert_eq!(absent.as_bool(), None);
  assert_eq!(absent.as_number(), None);
  assert_eq!(absent.as_str(), None);
  assert!(absent.elements().is_none());
  assert_eq!(absent.members().unwrap().count(), 0);

  let schema = build_schema("type Query { a(n: Int, opt: String): Int }");

  let with_default = parse_operation("query ($n: Int = 7, $opt: String) { a(n: $n, opt: $opt) }");
  let coerced = coerce_variable_values(
    &schema,
    first_operation(&with_default),
    &absent,
    &mut TestBuilder,
  )
  .unwrap();
  assert_eq!(coerced.int("n"), Some(7));
  assert_eq!(coerced.get("opt"), None);

  let required = parse_operation("query ($n: Int!) { a(n: $n) }");
  let err = coerce_variable_values(
    &schema,
    first_operation(&required),
    &absent,
    &mut TestBuilder,
  )
  .unwrap_err();
  assert_eq!(err.len(), 1);
}

#[test]
fn json_variables_delegate_every_input_kind() {
  let tape = read(
    r#"{"b":true,"n":42,"s":"ok","z":null,"arr":[1,"two"],"obj":{"k":3}}"#,
    DEFAULT_MAX_DEPTH,
  )
  .unwrap();
  let vars = Variables::Json(tape.root());
  assert_eq!(vars.kind(), InputKind::Object);
  assert!(vars.elements().is_none());

  let members: Vec<(&str, Variables<'_>)> = vars.members().unwrap().collect();
  assert_eq!(members.len(), 6);
  assert_eq!(members[0].0, "b");
  assert_eq!(members[0].1.kind(), InputKind::Bool);
  assert_eq!(members[0].1.as_bool(), Some(true));
  assert_eq!(members[1].0, "n");
  assert_eq!(members[1].1.kind(), InputKind::Number);
  assert_eq!(members[1].1.as_number(), Some("42"));
  assert_eq!(members[2].0, "s");
  assert_eq!(members[2].1.kind(), InputKind::String);
  assert_eq!(members[2].1.as_str(), Some("ok"));
  assert_eq!(members[3].0, "z");
  assert_eq!(members[3].1.kind(), InputKind::Null);

  let arr: Vec<Variables<'_>> = members[4].1.elements().unwrap().collect();
  assert_eq!(arr.len(), 2);
  assert_eq!(arr[0].as_number(), Some("1"));
  assert_eq!(arr[1].as_str(), Some("two"));

  let nested: Vec<(&str, Variables<'_>)> = members[5].1.members().unwrap().collect();
  assert_eq!(nested.len(), 1);
  assert_eq!(nested[0].0, "k");
  assert_eq!(nested[0].1.as_number(), Some("3"));

  let schema = build_schema("type Query { a(n: Int!, s: String): Int }");
  let op = parse_operation("query ($n: Int!, $s: String) { a(n: $n, s: $s) }");
  let coerced =
    coerce_variable_values(&schema, first_operation(&op), &vars, &mut TestBuilder).unwrap();
  assert_eq!(coerced.int("n"), Some(42));
  assert_eq!(coerced.get("s"), Some(&TestVal::Str("ok".to_owned())));
}

/// Catches variables that are read at the root of a text that holds the whole request.
#[test]
fn variables_are_read_where_they_stand() {
  const GET: &[&str] = &[];
  const POST: &[&str] = &["variables"];
  const SUBSCRIBE: &[&str] = &["payload", "variables"];
  let at = |text, path| VariablesAt::new(read(text, DEFAULT_MAX_DEPTH).unwrap(), path);

  for (text, path) in [
    (r#"{"n":42}"#, GET),
    (r#"{"query":"{ a }","variables":{"n":42}}"#, POST),
    (
      r#"{"type":"subscribe","payload":{"variables":{"n":42}}}"#,
      SUBSCRIBE,
    ),
  ] {
    let variables = at(text, path);
    let view = variables.view();
    let members: Vec<(&str, Variables<'_>)> = view.members().unwrap().collect();
    let [(name, value)] = &members[..] else {
      panic!("`{text}` has one variable");
    };
    assert_eq!((*name, value.as_number()), ("n", Some("42")), "{text}");
  }

  for (text, path) in [
    ("null", GET),
    (r#"{"query":"{ a }"}"#, POST),
    (r#"{"variables":null}"#, POST),
    (r#"[{"variables":{"n":42}}]"#, POST),
    (r#"{"type":"subscribe"}"#, SUBSCRIBE),
    (r#"{"payload":null}"#, SUBSCRIBE),
  ] {
    let variables = at(text, path);
    assert!(matches!(variables.view(), Variables::Absent), "{text}");
  }
  assert!(matches!(VariablesAt::none().view(), Variables::Absent));
}

#[test]
fn the_upload_table_maps_opaque_indexes() {
  let empty = UploadTable::empty();
  assert!(empty.is_empty());
  assert_eq!(empty.len(), 0);
  assert_eq!(empty.get(0), None);
  assert_eq!(empty.get(u32::MAX), None);
  assert_eq!(empty, UploadTable::from_uploads(Vec::new()));

  let (exchange, head) = sample_exchange_and_head();
  let p0 = PartId::new(exchange, 0);
  let p1 = PartId::new(exchange, 1);
  let u0 = UploadId::new(p0, 0);
  let u1 = UploadId::new(p0, 1);
  let u2 = UploadId::new(p1, 0);

  let table = UploadTable::from_uploads(vec![u0, u1, u2]);
  assert!(!table.is_empty());
  assert_eq!(table.len(), 3);
  assert_eq!(table.get(0), Some(u0));
  assert_eq!(table.get(1), Some(u1));
  assert_eq!(table.get(2), Some(u2));
  assert_eq!(table.get(3), None);
  assert_eq!(table.get(u32::MAX), None);

  let cloned = table.clone();
  assert_eq!(cloned, table);
  assert_eq!(cloned.get(1), Some(u1));
  assert!(!format!("{table:?}").is_empty());

  let decoded = Decoded {
    query: Bytes::from_static(b"{ hello }"),
    operation_name: Some(Box::from("Hello")),
    variables: VariablesAt::none(),
    head,
    uploads: table,
  };
  assert_eq!(decoded.variables().kind(), InputKind::Object);
  assert_eq!(decoded.uploads.get(2), Some(u2));
  assert_eq!(decoded.operation_name.as_deref(), Some("Hello"));
}

#[test]
fn a_decoded_requests_debug_prints_neither_its_variables_nor_its_query() {
  let (_, head) = sample_exchange_and_head();
  let decoded = Decoded {
    query: Bytes::from_static(b"mutation Enter { login(user: \"ada\", password: \"swordfish\") }"),
    operation_name: Some("Enter".into()),
    variables: VariablesAt::new(
      read(r#"{"token":"hunter2"}"#, DEFAULT_MAX_DEPTH).unwrap(),
      &[],
    ),
    head,
    uploads: UploadTable::empty(),
  };
  let rendered = format!("{decoded:?}");
  for secret in ["hunter2", "token", "swordfish", "login"] {
    assert!(!rendered.contains(secret), "{rendered}");
  }
  assert!(
    rendered.contains(r#"operation_name: Some("Enter")"#),
    "{rendered}"
  );
  assert!(rendered.contains("has_variables: true"), "{rendered}");
}
