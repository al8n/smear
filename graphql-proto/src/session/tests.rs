//! Unit tests for `graphql_proto::session`: opening operations, admission order, reservation
//! cleanup, `OpSpace`, and round-robin execution.

use core::num::NonZeroU32;
use std::{
  boxed::Box,
  rc::Rc,
  string::{String, ToString as _},
  sync::Arc,
  vec::Vec,
};

use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{ExecutableDocument, TypeSystemDocument},
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use super::{
  OpRequest, OpSpace, OpenRefusal, OperationKind, OperationKinds, ReserveRefusal, Session,
  SessionLimits, Space,
};
use crate::{
  Leaf, Limits, Owned, Values,
  coerce::{Build, Input, Literal, Refusal, coerce_variable_values},
  cost::{CostPolicy, PreparedCost},
  json::{DEFAULT_MAX_DEPTH, read as read_json},
  operation::get_operation,
};

#[derive(Debug, Clone, PartialEq)]
enum Val {
  Null,
  Bool(bool),
  Int(i32),
  Float(f64),
  Str(String),
  List(Vec<Val>),
  Obj(Vec<(String, Val)>),
}

#[derive(Default)]
struct TestSpace {
  build_calls: usize,
  value_calls: usize,
}

impl Build for TestSpace {
  type Value = Val;

  fn null(&mut self) -> Val {
    self.build_calls += 1;
    Val::Null
  }

  fn int(&mut self, v: i32) -> Val {
    self.build_calls += 1;
    Val::Int(v)
  }

  fn float(&mut self, v: f64) -> Val {
    self.build_calls += 1;
    Val::Float(v)
  }

  fn string(&mut self, v: &str) -> Val {
    self.build_calls += 1;
    Val::Str(v.to_owned())
  }

  fn boolean(&mut self, v: bool) -> Val {
    self.build_calls += 1;
    Val::Bool(v)
  }

  fn enum_value(&mut self, name: &str) -> Val {
    self.build_calls += 1;
    Val::Str(name.to_owned())
  }

  fn list(&mut self, items: Vec<Val>) -> Val {
    self.build_calls += 1;
    Val::List(items)
  }

  fn object(&mut self, fields: Vec<(&str, Val)>) -> Val {
    self.build_calls += 1;
    Val::Obj(fields.into_iter().map(|(k, v)| (k.to_owned(), v)).collect())
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Val, Refusal> {
    self.build_calls += 1;
    Ok(Val::Null)
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Val, Refusal> {
    self.build_calls += 1;
    Ok(Val::Null)
  }
}

impl Space for TestSpace {
  fn is_null(&self, value: &Val) -> bool {
    matches!(value, Val::Null)
  }

  fn as_bool(&self, value: &Val) -> Option<bool> {
    match value {
      Val::Bool(b) => Some(*b),
      _ => None,
    }
  }

  fn as_str<'a>(&'a self, value: &'a Val) -> Option<&'a str> {
    match value {
      Val::Str(s) => Some(s),
      _ => None,
    }
  }

  fn list_len(&self, value: &Val) -> Option<usize> {
    match value {
      Val::List(items) => Some(items.len()),
      _ => None,
    }
  }

  fn list_item(&mut self, value: &Val, index: usize) -> Val {
    self.value_calls += 1;
    match value {
      Val::List(items) => items[index].clone(),
      _ => Val::Null,
    }
  }

  fn type_name<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: Val, _: Leaf<'_>) -> Option<Val> {
    self.value_calls += 1;
    Some(value)
  }
}

fn build_schema(sdl: &str) -> Arc<Schema> {
  let doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .expect("fixture SDL parses");
  Arc::new(Schema::build(&doc).expect("fixture SDL builds"))
}

fn build_holder(schema: &Arc<Schema>, source: &'static str) -> Owned<&'static str> {
  let doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&'static str>,
    GraphqlErrors<&'static str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(source)
  .expect("fixture document parses");
  Owned::new(Arc::clone(schema), Arc::new(doc), source).expect("UTF-8 source")
}

#[test]
fn the_kind_check_comes_before_any_resolver() {
  // First: query-only schema (no Mutation root). If the kind check ran after `Executor::start`,
  // `start` would refuse with `OpenRefusal::Request(StartError::NoMutationRoot)` instead of
  // `KindNotAllowed(Mutation)`.
  let query_only = build_schema("type Query { a: String }");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");

  let op1 = session.reserve(None).expect("room");
  let req1 = OpRequest::new(
    build_holder(&query_only, "mutation { write }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  let err1 = session.open(op1, req1).expect_err("mutation is disallowed");
  assert!(
    matches!(err1, OpenRefusal::KindNotAllowed(OperationKind::Mutation)),
    "expected KindNotAllowed(Mutation), got {err1:?}"
  );

  // Second: schema with Mutation root and a variable default. If coercion ran before the kind
  // check, a failing variable would return `OpenRefusal::Variables` instead of `KindNotAllowed`.
  let full = build_schema("type Query { a: String } type Mutation { write(x: Int!): String }");
  let bad_vars = read_json(r#"{"x":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
  let op2 = session.reserve(None).expect("room");
  let req2 = OpRequest::new(
    build_holder(&full, "mutation ($x: Int!) { write(x: $x) }"),
    None,
    &bad_vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  let err2 = session
    .open(op2, req2)
    .expect_err("mutation is disallowed before coercion and execution");
  assert!(
    matches!(err2, OpenRefusal::KindNotAllowed(OperationKind::Mutation)),
    "expected KindNotAllowed(Mutation), got {err2:?}"
  );
  assert_eq!(session.live(), 0, "both refused opens released their slots");
}

#[test]
fn the_cost_refusal_is_its_own_step() {
  const COST_SDL: &str = r#"
    type Query {
      users(first: Int, last: Int): [User]
    }
    type User {
      name: String
      friends(first: Int): [User]
    }
  "#;
  let schema = build_schema(COST_SDL);
  let prepared = PreparedCost::new(&schema, CostPolicy::new());
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(
      &schema,
      "query ($n: Int = 100000) { users(first: $n) { friends(first: $n) { name } } }",
    ),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    Some(&prepared),
    Limits::default(),
  );
  let err = session.open(op, req).expect_err("cost must refuse");
  let OpenRefusal::Cost(result) = err else {
    panic!("expected OpenRefusal::Cost, got {err:?}");
  };
  let messages: Vec<String> = result.errors().map(|e| e.to_string()).collect();
  assert_eq!(messages, ["estimated complexity 20000100000 exceeds 10000"]);
  assert_eq!(session.live(), 0);
}

#[test]
fn a_coercion_refusal_is_variables() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json(r#"{"n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "query ($n: Int!) { a }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  let err = session
    .open(op, req)
    .expect_err("null for Int! must fail coercion");
  let OpenRefusal::Variables(result) = err else {
    panic!("expected OpenRefusal::Variables, got {err:?}");
  };
  assert_eq!(result.errors().len(), 1);
  assert_eq!(session.live(), 0);
}

#[test]
fn a_get_operation_refusal_is_request() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  // Two anonymous operations with no operation name -> AmbiguousOperation.
  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "{ a } { a }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::ALL,
    None,
    Limits::default(),
  );
  let err = session
    .open(op, req)
    .expect_err("ambiguous operations must refuse");
  let OpenRefusal::Request(result) = err else {
    panic!("expected OpenRefusal::Request, got {err:?}");
  };
  assert_eq!(result.error(), Some(crate::StartError::AmbiguousOperation));

  // Unknown operation name -> UnknownOperation.
  let op2 = session.reserve(None).expect("room");
  let req2 = OpRequest::new(
    build_holder(&schema, "query A { a }"),
    Some("Missing"),
    &vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::ALL,
    None,
    Limits::default(),
  );
  let err2 = session
    .open(op2, req2)
    .expect_err("unknown operation name must refuse");
  let OpenRefusal::Request(result2) = err2 else {
    panic!("expected OpenRefusal::Request, got {err2:?}");
  };
  assert_eq!(result2.error(), Some(crate::StartError::UnknownOperation));
  assert_eq!(session.live(), 0);
}

#[test]
fn open_returns_the_kind() {
  let schema = build_schema(
    "type Query { a: String } \
     type Mutation { m: String } \
     type Subscription { s: String }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(8));

  for (doc, expected) in [
    ("{ a }", OperationKind::Query),
    ("query Q { a }", OperationKind::Query),
    ("mutation M { m }", OperationKind::Mutation),
    ("subscription S { s }", OperationKind::Subscription),
  ] {
    let op = session.reserve(None).expect("room");
    let req = OpRequest::new(
      build_holder(&schema, doc),
      None,
      &vars.root(),
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    let kind = session.open(op, req).expect("operation opens");
    assert_eq!(kind, expected);
    session.cancel(op);
  }
  assert_eq!(session.live(), 0);
}

#[test]
fn a_reserved_op_cancelled_before_open_is_gone() {
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let op = session.reserve(Some(b"sub-1")).expect("room");
  assert_eq!(session.op_by_key(b"sub-1"), Some(op));
  assert_eq!(session.live(), 1);
  assert_eq!(
    session.reserve(Some(b"sub-1")),
    Err(ReserveRefusal::Duplicate)
  );

  session.cancel(op);
  assert_eq!(session.op_by_key(b"sub-1"), None);
  assert_eq!(session.live(), 0);

  let again = session
    .reserve(Some(b"sub-1"))
    .expect("key is free after cancel");
  assert_ne!(again, op);
  assert_eq!(session.op_by_key(b"sub-1"), Some(again));
}

#[test]
fn a_refused_open_releases_its_reservation_and_its_key() {
  let schema = build_schema("type Query { a: String } type Mutation { m: String }");
  let empty = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let bad_vars = read_json(r#"{"n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));

  // Keep `max_ops = 1` so re-reserving also proves the live count returned to 0.
  let before = session.live();
  assert_eq!(before, 0);

  // Refused with `KindNotAllowed`.
  let op1 = session.reserve(Some(b"1")).expect("room");
  assert_eq!(session.op_by_key(b"1"), Some(op1));
  let req1 = OpRequest::new(
    build_holder(&schema, "mutation { m }"),
    None,
    &empty.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op1, req1),
    Err(OpenRefusal::KindNotAllowed(OperationKind::Mutation))
  ));
  assert_eq!(session.op_by_key(b"1"), None);
  assert_eq!(session.live(), before);

  // Refused with `Variables`.
  let op2 = session
    .reserve(Some(b"1"))
    .expect("slot and key released after KindNotAllowed");
  assert_ne!(op2, op1);
  let req2 = OpRequest::new(
    build_holder(&schema, "query ($n: Int!) { a }"),
    None,
    &bad_vars.root(),
    TestSpace::default(),
    Val::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op2, req2),
    Err(OpenRefusal::Variables(_))
  ));
  assert_eq!(session.op_by_key(b"1"), None);
  assert_eq!(session.live(), before);

  // A third reserve with the same key succeeds.
  let op3 = session
    .reserve(Some(b"1"))
    .expect("slot and key released after Variables");
  assert_ne!(op3, op2);
  assert_eq!(session.op_by_key(b"1"), Some(op3));
}

#[test]
fn variables_reach_values_as_coerced() {
  let schema = build_schema("type Query { a(n: Int): String }");
  let doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str("query ($n: Int = 7, $absent: Int, $explicitNull: Int) { a(n: $n) }")
  .expect("document parses");
  let op = get_operation(&doc, None).expect("one operation");
  let tape = read_json(r#"{"explicitNull":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");

  let mut space = TestSpace::default();
  let coerced =
    coerce_variable_values(&schema, op, &tape.root(), &mut space).expect("coercion succeeds");
  let mut op_space = OpSpace::new(space, coerced);

  assert_eq!(op_space.variable("n"), Some(Val::Int(7)));
  assert_eq!(op_space.variable("absent"), None);
  assert_eq!(op_space.variable("explicitNull"), Some(Val::Null));
  assert_eq!(op_space.variable("undeclared"), None);
}

#[test]
fn open_on_already_open_op_leaves_live_op_untouched() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(Some(b"k")).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "{ a }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert_eq!(
    session.open(op, req).expect("first open"),
    OperationKind::Query
  );

  let req2 = OpRequest::new(
    build_holder(&schema, "{ a }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req2),
    Err(OpenRefusal::Request(_))
  ));
  assert_eq!(session.op_by_key(b"k"), Some(op));
  assert_eq!(session.live(), 1);
}

#[test]
fn open_on_stale_op_returns_request_refusal() {
  let schema = build_schema("type Query { a: String } type Mutation { m: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(Some(b"k")).expect("room");
  session.cancel(op);

  // Even when the document is a disallowed mutation under `OperationKinds::QUERY`, a stale op
  // refuses immediately as `Request`, not `KindNotAllowed`.
  let req = OpRequest::new(
    build_holder(&schema, "mutation { m }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req),
    Err(OpenRefusal::Request(_))
  ));
  assert_eq!(session.live(), 0);

  // Reuse the same slot index for a fresh reservation; attempting to open the stale `op` must not
  // touch or release the fresh reservation.
  let fresh = session.reserve(Some(b"k")).expect("reuses slot 0");
  assert_eq!(fresh.index(), op.index());
  assert_ne!(fresh, op);
  let req2 = OpRequest::new(
    build_holder(&schema, "{ a }"),
    None,
    &vars.root(),
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req2),
    Err(OpenRefusal::Request(_))
  ));
  assert_eq!(session.live(), 1);
  assert_eq!(session.op_by_key(b"k"), Some(fresh));
}

#[test]
fn session_limits_and_operation_kinds() {
  let limits = SessionLimits::new(32);
  assert_eq!(limits.max_ops(), 32);
  assert_eq!(limits.quantum().get(), 16);

  let custom = limits.with_quantum(NonZeroU32::new(4).expect("non-zero"));
  assert_eq!(custom.quantum().get(), 4);

  let qm = OperationKinds::QUERY.union(OperationKinds::MUTATION);
  assert!(qm.contains(OperationKind::Query));
  assert!(qm.contains(OperationKind::Mutation));
  assert!(!qm.contains(OperationKind::Subscription));
  assert!(OperationKinds::ALL.contains(OperationKind::Subscription));

  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));
  let _op1 = session.reserve(None).expect("one fits");
  assert_eq!(session.reserve(None), Err(ReserveRefusal::Full));
  session.set_max_ops(2);
  let _op2 = session.reserve(None).expect("second fits after raise");
  assert_eq!(session.live(), 2);
}

#[test]
fn session_send_bounds() {
  fn assert_send<T: Send>() {}
  assert_send::<Session<&'static str, TestSpace, Box<str>>>();

  // Compile-time check that non-Send context is allowed when Send is not required.
  let _local: Session<&'static str, TestSpace, Rc<u32>> = Session::new(SessionLimits::new(1));
}
