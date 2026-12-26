//! Unit tests for `graphql_proto::session`: opening operations, admission order, reservation
//! cleanup, `OpSpace`, and round-robin execution.

use core::num::NonZeroU32;
use std::{
  boxed::Box,
  collections::{BTreeMap, VecDeque},
  mem,
  rc::Rc,
  string::{String, ToString as _},
  sync::{Arc, Mutex},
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
  FieldCx, FieldError, Flow, OpId, OpRequest, OpSpace, OpState, OpenRefusal, OperationKind,
  OperationKinds, Output, ReserveRefusal, Resolution, Resolve, ResolveToken, Session,
  SessionAction, SessionLimits, SlotState, SourceEnd, Space,
};
use crate::{
  ArgumentSourceRef, Extensions, FieldRequest, Leaf, Limits, Owned, SourceField, Values,
  coerce::{Build, Input, Literal, Refusal, coerce_variable_values},
  cost::{CostPolicy, PreparedCost},
  json::{
    DEFAULT_MAX_DEPTH, Error as JsonError, Json, read as read_json,
    write_request_error_result_with, write_response_with,
  },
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
  let vars_root = vars.root();

  let op1 = session.reserve(None).expect("room");
  let req1 = OpRequest::new(
    build_holder(&query_only, "mutation { write }"),
    None,
    &vars_root,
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
  let bad_vars_root = bad_vars.root();
  let op2 = session.reserve(None).expect("room");
  let req2 = OpRequest::new(
    build_holder(&full, "mutation ($x: Int!) { write(x: $x) }"),
    None,
    &bad_vars_root,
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

  struct CountingResolver {
    calls: usize,
  }
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for CountingResolver {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      self.calls += 1;
      Resolution::Value(Val::Null)
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      self.calls += 1;
      Resolution::Value(())
    }
  }
  let mut resolver = CountingResolver { calls: 0 };
  assert_eq!(session.poll_resolve(&mut resolver, 8), 0);
  assert_eq!(resolver.calls, 0);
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
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(
      &schema,
      "query ($n: Int = 100000) { users(first: $n) { friends(first: $n) { name } } }",
    ),
    None,
    &vars_root,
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
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "query ($n: Int!) { a }"),
    None,
    &vars_root,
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
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  // Two anonymous operations with no operation name -> AmbiguousOperation.
  let op = session.reserve(None).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "{ a } { a }"),
    None,
    &vars_root,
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
    &vars_root,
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
  let vars_root = vars.root();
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
      &vars_root,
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
  let empty_root = empty.root();
  let bad_vars = read_json(r#"{"n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
  let bad_vars_root = bad_vars.root();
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
    &empty_root,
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
    &bad_vars_root,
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
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(Some(b"k")).expect("room");
  let req = OpRequest::new(
    build_holder(&schema, "{ a }"),
    None,
    &vars_root,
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
    &vars_root,
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req2),
    Err(OpenRefusal::NotReserved)
  ));
  assert_eq!(session.op_by_key(b"k"), Some(op));
  assert_eq!(session.live(), 1);
}

#[test]
fn open_on_stale_op_is_not_a_request_refusal() {
  let schema = build_schema("type Query { a: String } type Mutation { m: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(Some(b"k")).expect("room");
  session.cancel(op);

  // Even when the document is a disallowed mutation under `OperationKinds::QUERY`, a stale op
  // refuses immediately as `NotReserved`, not `KindNotAllowed`.
  let req = OpRequest::new(
    build_holder(&schema, "mutation { m }"),
    None,
    &vars_root,
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req),
    Err(OpenRefusal::NotReserved)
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
    &vars_root,
    TestSpace::default(),
    Val::Obj(Vec::new()),
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  assert!(matches!(
    session.open(op, req2),
    Err(OpenRefusal::NotReserved)
  ));
  assert_eq!(session.live(), 1);
  assert_eq!(session.op_by_key(b"k"), Some(fresh));
}

#[test]
fn is_reserved_until_the_op_opens_or_ends() {
  let schema = build_schema("type Query { a: String } type Mutation { m: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let request = |query| {
    OpRequest::new(
      build_holder(&schema, query),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::QUERY,
      None,
      Limits::default(),
    )
  };

  let opened = session.reserve(None).expect("room");
  assert!(session.is_reserved(opened));
  session
    .open(opened, request("{ a }"))
    .expect("a query opens");
  assert!(!session.is_reserved(opened));

  let refused = session.reserve(None).expect("room");
  assert!(session.open(refused, request("mutation { m }")).is_err());
  assert!(!session.is_reserved(refused));

  // The slot is reserved again, and the id that held it before is still not.
  let fresh = session.reserve(None).expect("reuses the slot");
  assert_eq!(fresh.index(), refused.index());
  assert!(session.is_reserved(fresh));
  assert!(!session.is_reserved(refused));
  session.cancel(fresh);
  assert!(!session.is_reserved(fresh));
}

/// Another session has reserved the same slot at the same generation.
#[test]
#[should_panic(expected = "an op id minted by one session was used on another")]
fn is_reserved_refuses_another_sessions_id() {
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));
  let mut other: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));
  let _own = session.reserve(None).expect("room");
  let foreign = other.reserve(None).expect("room");
  let _ = session.is_reserved(foreign);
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

fn write_val<W: core::fmt::Write>(value: &Val, json: &mut Json<W>) -> Result<(), JsonError> {
  match value {
    Val::Null => json.null(),
    Val::Bool(b) => json.bool(*b),
    Val::Int(n) => json.number(i64::from(*n)),
    Val::Float(f) => json.double(*f),
    Val::Str(s) => json.string(s),
    Val::List(items) => {
      let mut arr = json.array()?;
      for item in items {
        write_val(item, arr.element()?)?;
      }
      arr.end()
    }
    Val::Obj(entries) => {
      let mut obj = json.object()?;
      for (k, v) in entries {
        write_val(v, obj.key(k)?)?;
      }
      obj.end()
    }
  }
}

fn encode_next<S, C>(next: &super::Next<'_, S, TestSpace, C>) -> String {
  let mut out = String::new();
  write_response_with(&mut out, next.response(), next.source(), write_val)
    .expect("encoding response succeeds");
  out
}

fn encode_failed(failed: &super::Failed<'_, TestSpace>) -> String {
  let mut out = String::new();
  write_request_error_result_with(&mut out, failed.errors(), "", write_val)
    .expect("encoding request error result succeeds");
  out
}

fn drain_actions<S: 'static, C>(session: &mut Session<S, TestSpace, C>) -> Vec<SessionAction> {
  let mut out = Vec::new();
  while let Some(action) = session.poll_action() {
    out.push(action);
  }
  out
}

#[test]
fn the_visitor_always_encodes_what_it_is_handed() {
  let schema = build_schema("type Query { a: String b: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op0 = session.reserve(None).expect("room");
  session
    .open(
      op0,
      OpRequest::new(
        build_holder(&schema, "{ a }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("op0 opens");

  let op1 = session.reserve(None).expect("room");
  session
    .open(
      op1,
      OpRequest::new(
        build_holder(&schema, "{ b }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("op1 opens");

  struct SyncResolver;
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SyncResolver {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      let text = match field.name() {
        "a" => "alpha",
        "b" => "beta",
        other => other,
      };
      Resolution::Value(Val::Str(text.to_string()))
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  let mut resolver = SyncResolver;
  assert_eq!(session.poll_resolve(&mut resolver, 8), 2);
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());

  // Offer 1: encodes op0's Next, then returns Pause.
  let mut log: Vec<(OpId, String)> = Vec::new();
  let offered1 = session.poll_output(&mut |op, out| {
    let encoded = match out {
      Output::Next(next) => encode_next(&next),
      Output::Complete => "COMPLETE".to_string(),
      Output::Failed(f) => encode_failed(&f),
    };
    log.push((op, encoded));
    Flow::Pause
  });
  assert_eq!(offered1, 1);
  assert_eq!(log, [(op0, r#"{"data":{"a":"alpha"}}"#.to_string())]);
  assert!(session.has_ready_output());

  // Offer 2: next call offers op1's Next, then pauses.
  let offered2 = session.poll_output(&mut |op, out| {
    let encoded = match out {
      Output::Next(next) => encode_next(&next),
      Output::Complete => "COMPLETE".to_string(),
      Output::Failed(f) => encode_failed(&f),
    };
    log.push((op, encoded));
    Flow::Pause
  });
  assert_eq!(offered2, 1);
  assert_eq!(log[1], (op1, r#"{"data":{"b":"beta"}}"#.to_string()));

  // Offer 3+: Continue drains both Complete outputs and releases both ops.
  let offered3 = session.poll_output(&mut |op, out| {
    let encoded = match out {
      Output::Next(next) => encode_next(&next),
      Output::Complete => "COMPLETE".to_string(),
      Output::Failed(f) => encode_failed(&f),
    };
    log.push((op, encoded));
    Flow::Continue
  });
  assert_eq!(offered3, 2);
  assert_eq!(
    log,
    [
      (op0, r#"{"data":{"a":"alpha"}}"#.to_string()),
      (op1, r#"{"data":{"b":"beta"}}"#.to_string()),
      (op0, "COMPLETE".to_string()),
      (op1, "COMPLETE".to_string()),
    ]
  );
  assert!(!session.has_ready_output());
  assert_eq!(session.live(), 0);
  assert_eq!(
    drain_actions(&mut session),
    [SessionAction::Ended(op0), SessionAction::Ended(op1)]
  );
}

#[test]
fn answer_order_does_not_change_an_ops_bytes() {
  let schema = build_schema("type Query { a: String b: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");

  let run_with_order = |answer_b_first: bool| -> String {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "{ a b }"),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::QUERY,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct PendingCollector {
      tokens: BTreeMap<String, ResolveToken>,
    }
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for PendingCollector {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        self.tokens.insert(field.name().to_string(), cx.token());
        Resolution::Pending
      }

      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Pending
      }
    }

    let mut collector = PendingCollector {
      tokens: BTreeMap::new(),
    };
    assert_eq!(session.poll_resolve(&mut collector, 8), 2);
    let tok_a = collector.tokens["a"];
    let tok_b = collector.tokens["b"];

    if answer_b_first {
      session.handle_resolved(tok_b, Val::Str("two".to_string()));
      session.handle_resolved(tok_a, Val::Str("one".to_string()));
    } else {
      session.handle_resolved(tok_a, Val::Str("one".to_string()));
      session.handle_resolved(tok_b, Val::Str("two".to_string()));
    }

    let mut encoded = None;
    let mut completed = false;
    let offered = session.poll_output(&mut |got_op, out| {
      assert_eq!(got_op, op);
      match out {
        Output::Next(next) => encoded = Some(encode_next(&next)),
        Output::Complete => completed = true,
        Output::Failed(f) => panic!("unexpected failure: {f:?}"),
      }
      Flow::Continue
    });
    assert_eq!(offered, 2);
    assert!(completed);
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
    encoded.expect("Next was offered")
  };

  let ab = run_with_order(false);
  let ba = run_with_order(true);
  assert_eq!(ab, r#"{"data":{"a":"one","b":"two"}}"#);
  assert_eq!(ab, ba);
}

#[test]
fn a_stale_token_is_ignored() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  struct TakeOne {
    token: Option<ResolveToken>,
  }
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for TakeOne {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      self.token = Some(cx.token());
      Resolution::Pending
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Pending
    }
  }

  let op1 = session.reserve(Some(b"k")).expect("room");
  session
    .open(
      op1,
      OpRequest::new(
        build_holder(&schema, "{ a }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("op1 opens");
  let mut take1 = TakeOne { token: None };
  assert_eq!(session.poll_resolve(&mut take1, 4), 1);
  let tok1 = take1.token.expect("token minted");

  // End op1 and reuse the same slot index for op2.
  session.cancel(op1);
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op1)]);

  let op2 = session.reserve(Some(b"k")).expect("slot reused");
  assert_eq!(op2.index(), op1.index());
  assert_ne!(op2, op1);
  session
    .open(
      op2,
      OpRequest::new(
        build_holder(&schema, "{ a }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("op2 opens");
  let mut take2 = TakeOne { token: None };
  assert_eq!(session.poll_resolve(&mut take2, 4), 1);
  let tok2 = take2.token.expect("token2 minted");

  // Late answers for op1's token must not affect op2.
  session.handle_resolved(tok1, Val::Str("from-op1".to_string()));
  session.handle_field_error(tok1, FieldError::new("stale error"));
  assert!(!session.has_ready_output());
  assert_eq!(session.poll_output(&mut |_, _| Flow::Continue), 0);

  // Answering op2's own token completes op2 cleanly.
  session.handle_resolved(tok2, Val::Str("from-op2".to_string()));
  let mut encoded = None;
  let offered = session.poll_output(&mut |op, out| {
    assert_eq!(op, op2);
    if let Output::Next(next) = out {
      encoded = Some(encode_next(&next));
    }
    Flow::Continue
  });
  assert_eq!(offered, 2);
  assert_eq!(encoded.as_deref(), Some(r#"{"data":{"a":"from-op2"}}"#));
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op2)]);
}

#[test]
fn round_robin_shares_the_budget() {
  const DOC: &str = "{ \
    f0: a f1: a f2: a f3: a f4: a f5: a f6: a f7: a f8: a f9: a \
    f10: a f11: a f12: a f13: a f14: a f15: a f16: a f17: a f18: a f19: a \
    f20: a f21: a f22: a f23: a f24: a f25: a f26: a f27: a f28: a f29: a \
    f30: a f31: a f32: a f33: a f34: a f35: a f36: a f37: a f38: a f39: a \
  }";
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");

  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));
  let op0 = session.reserve(None).expect("room");
  let op1 = session.reserve(None).expect("room");
  assert_eq!(op0.index(), 0);
  assert_eq!(op1.index(), 1);

  for op in [op0, op1] {
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, DOC),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::QUERY,
          None,
          Limits::default(),
        ),
      )
      .expect("op opens");
  }

  struct TraceResolver {
    order: Vec<OpId>,
  }
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for TraceResolver {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      self.order.push(cx.op());
      Resolution::Value(Val::Str("ok".to_string()))
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  // Budget 32 with default quantum 16: first 16 go to op0, next 16 to op1, in index order.
  let mut trace = TraceResolver { order: Vec::new() };
  assert_eq!(session.poll_resolve(&mut trace, 32), 32);
  assert_eq!(trace.order.len(), 32);
  assert!(trace.order[..16].iter().all(|&id| id == op0));
  assert!(trace.order[16..32].iter().all(|&id| id == op1));
  assert!(session.has_ready_work());

  // Second budget 32: 16 more to op0, 16 more to op1.
  trace.order.clear();
  assert_eq!(session.poll_resolve(&mut trace, 32), 32);
  assert!(trace.order[..16].iter().all(|&id| id == op0));
  assert!(trace.order[16..32].iter().all(|&id| id == op1));

  // Final 16 fields (8 + 8).
  trace.order.clear();
  assert_eq!(session.poll_resolve(&mut trace, 32), 16);
  assert!(trace.order[..8].iter().all(|&id| id == op0));
  assert!(trace.order[8..16].iter().all(|&id| id == op1));
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());

  let mut completes = 0usize;
  let offered = session.poll_output(&mut |_, out| {
    if out.is_complete() {
      completes += 1;
    }
    Flow::Continue
  });
  assert_eq!(offered, 4);
  assert_eq!(completes, 2);
  assert_eq!(session.live(), 0);
}

#[test]
fn a_subscription_runs_its_life() {
  let schema = build_schema(
    "type Query { ok: String } \
     type Subscription { ticks(channel: String): Int }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

  let op = session.reserve(Some(b"sub-1")).expect("room");
  let kind = session
    .open(
      op,
      OpRequest::new(
        build_holder(
          &schema,
          r#"subscription ($ch: String = "main") { ticks(channel: $ch) }"#,
        ),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::SUBSCRIPTION,
        None,
        Limits::default(),
      ),
    )
    .expect("subscription opens");
  assert_eq!(kind, OperationKind::Subscription);
  assert!(session.has_ready_work());
  assert!(!session.has_ready_output());

  struct SubResolver {
    saw_source: bool,
    source_channel: Option<String>,
  }
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SubResolver {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      assert_eq!(field.name(), "ticks");
      Resolution::Value(field.parent_value().clone())
    }

    fn source(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      field: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      assert_eq!(field.name(), "ticks");
      assert_eq!(cx.try_token(), None);
      assert_eq!(
        cx.variables().get("ch"),
        Some(&Val::Str("main".to_string()))
      );
      let arg = field.arguments().get(0).expect("channel argument");
      assert_eq!(arg.name(), "channel");
      if let ArgumentSourceRef::Variable(v) = arg.source() {
        assert_eq!(v.name(), "ch");
        if let Val::Str(s) = v.value() {
          self.source_channel = Some(s.clone());
        }
      }
      self.saw_source = true;
      Resolution::Pending
    }
  }

  let mut resolver = SubResolver {
    saw_source: false,
    source_channel: None,
  };
  assert_eq!(session.poll_resolve(&mut resolver, 8), 1);
  assert!(resolver.saw_source);
  assert_eq!(resolver.source_channel.as_deref(), Some("main"));
  assert!(!session.has_ready_work());
  assert_eq!(drain_actions(&mut session), []);

  // Source finishes opening asynchronously -> emits SourceDemand once.
  session.handle_source_opened(op, Ok(()));
  assert_eq!(
    drain_actions(&mut session),
    [SessionAction::SourceDemand(op)]
  );

  // Event 1: resolve completes, but NO SourceDemand may be emitted while output waits untaken.
  session.handle_source_event(op, Val::Int(1));
  assert!(session.has_ready_work());
  assert_eq!(session.poll_resolve(&mut resolver, 8), 1);
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());
  assert_eq!(
    drain_actions(&mut session),
    [],
    "no SourceDemand before poll_output takes the event's Next"
  );

  let mut outputs = Vec::new();
  let offered = session.poll_output(&mut |got_op, out| {
    assert_eq!(got_op, op);
    if let Output::Next(next) = out {
      outputs.push(encode_next(&next));
    } else {
      panic!("expected Next, got {out:?}");
    }
    Flow::Continue
  });
  assert_eq!(offered, 1);
  assert_eq!(outputs, [r#"{"data":{"ticks":1}}"#]);
  assert_eq!(
    drain_actions(&mut session),
    [SessionAction::SourceDemand(op)]
  );

  // Event 2.
  session.handle_source_event(op, Val::Int(2));
  assert_eq!(session.poll_resolve(&mut resolver, 8), 1);
  assert_eq!(drain_actions(&mut session), []);
  let offered2 = session.poll_output(&mut |got_op, out| {
    assert_eq!(got_op, op);
    if let Output::Next(next) = out {
      outputs.push(encode_next(&next));
    }
    Flow::Continue
  });
  assert_eq!(offered2, 1);
  assert_eq!(
    outputs,
    [r#"{"data":{"ticks":1}}"#, r#"{"data":{"ticks":2}}"#]
  );
  assert_eq!(
    drain_actions(&mut session),
    [SessionAction::SourceDemand(op)]
  );

  // Cancel unsubscribes, releases the slot and key, and queues Ended.
  session.cancel(op);
  assert_eq!(session.live(), 0);
  assert_eq!(session.op_by_key(b"sub-1"), None);
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  // A second cancel on the stale id is a no-op and emits nothing.
  session.cancel(op);
  assert_eq!(drain_actions(&mut session), []);
}

#[test]
fn abandoned_fields_become_actions() {
  let schema = build_schema(
    "type Query { holder: Holder } \
     type Holder { fatal: String! siblingA: String siblingB: String }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(None).expect("room");
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, "{ holder { fatal siblingA siblingB } }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");

  struct B11Resolver {
    pending: BTreeMap<String, ResolveToken>,
  }
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for B11Resolver {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      if field.name() == "holder" {
        return Resolution::Value(Val::Obj(Vec::new()));
      }
      self.pending.insert(field.name().to_string(), cx.token());
      Resolution::Pending
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Pending
    }
  }

  let mut resolver = B11Resolver {
    pending: BTreeMap::new(),
  };
  assert_eq!(session.poll_resolve(&mut resolver, 16), 4);
  let fatal_tok = resolver.pending["fatal"];
  let sib_a_tok = resolver.pending["siblingA"];
  let sib_b_tok = resolver.pending["siblingB"];

  // Failing the non-null `fatal` field nulls `holder` and abandons both siblings.
  session.handle_field_error(fatal_tok, FieldError::new("boom"));
  let actions = drain_actions(&mut session);
  assert_eq!(actions.len(), 3);
  assert_eq!(actions[0], SessionAction::RoundOver(op));
  assert!(actions.contains(&SessionAction::Abandon(sib_a_tok)));
  assert!(actions.contains(&SessionAction::Abandon(sib_b_tok)));

  let mut next_json = None;
  let offered = session.poll_output(&mut |got_op, out| {
    assert_eq!(got_op, op);
    if let Output::Next(next) = out {
      next_json = Some(encode_next(&next));
    }
    Flow::Continue
  });
  assert_eq!(offered, 2);
  let body = next_json.expect("Next offered");
  assert!(body.contains(r#""message":"boom""#), "body={body}");
  assert!(body.contains(r#""data":{"holder":null}"#), "body={body}");
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
}

#[test]
fn subscription_source_end_and_failures() {
  let schema = build_schema("type Query { ok: String } type Subscription { ticks: Int }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");

  // 1. Synchronous Resolve::source error -> Output::Failed + Ended, no SourceDemand.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct FailSync;
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for FailSync {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        Resolution::Value(Val::Null)
      }

      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Error(FieldError::new("denied"))
      }
    }

    assert_eq!(session.poll_resolve(&mut FailSync, 4), 1);
    assert_eq!(drain_actions(&mut session), []);
    assert!(session.has_ready_output());

    let mut err_json = None;
    let offered = session.poll_output(&mut |got_op, out| {
      assert_eq!(got_op, op);
      let Output::Failed(failed) = out else {
        panic!("expected Failed, got {out:?}");
      };
      assert!(!failed.source_opened(), "the source never opened");
      err_json = Some(encode_failed(&failed));
      Flow::Continue
    });
    assert_eq!(offered, 1);
    assert_eq!(
      err_json.as_deref(),
      Some(r#"{"errors":[{"message":"denied"}]}"#)
    );
    assert_eq!(session.live(), 0);
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  }

  // 2. Async handle_source_opened(Err) with extensions -> Output::Failed preserves extensions.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct PendingOpen;
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for PendingOpen {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        Resolution::Value(Val::Null)
      }

      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Pending
      }
    }
    assert_eq!(session.poll_resolve(&mut PendingOpen, 4), 1);
    let mut ext = Extensions::new(&Limits::default());
    ext
      .insert("code", Val::Str("UNAUTH".to_string()))
      .expect("fits");
    session.handle_source_opened(op, Err(FieldError::new("unauth").with_extensions(ext)));

    let mut err_json = None;
    let offered = session.poll_output(&mut |_, out| {
      let Output::Failed(failed) = out else {
        panic!("expected Failed, got {out:?}");
      };
      assert!(!failed.source_opened(), "the source never opened");
      err_json = Some(encode_failed(&failed));
      Flow::Continue
    });
    assert_eq!(offered, 1);
    assert_eq!(
      err_json.as_deref(),
      Some(r#"{"errors":[{"message":"unauth","extensions":{"code":"UNAUTH"}}]}"#)
    );
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  }

  // 3. Sync source open + SourceEnd::Complete arriving mid-event sequences Next then Complete with
  //    no extra SourceDemand.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct SyncOpenAsyncField {
      token: Option<ResolveToken>,
    }
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SyncOpenAsyncField {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        self.token = Some(cx.token());
        Resolution::Pending
      }

      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }

    let mut resolver = SyncOpenAsyncField { token: None };
    assert_eq!(session.poll_resolve(&mut resolver, 4), 1);
    assert_eq!(
      drain_actions(&mut session),
      [SessionAction::SourceDemand(op)]
    );

    session.handle_source_event(op, Val::Int(9));
    assert_eq!(session.poll_resolve(&mut resolver, 4), 1);
    let tok = resolver.token.expect("field pending");

    // Source completes while the event's field is still in flight.
    session.handle_source_ended(op, SourceEnd::Complete);
    session.handle_resolved(tok, Val::Int(9));

    let mut events = Vec::new();
    let offered = session.poll_output(&mut |_, out| {
      match out {
        Output::Next(next) => events.push(encode_next(&next)),
        Output::Complete => events.push("COMPLETE".to_string()),
        Output::Failed(f) => panic!("unexpected failure: {f:?}"),
      }
      Flow::Continue
    });
    assert_eq!(offered, 2);
    assert_eq!(events, [r#"{"data":{"ticks":9}}"#, "COMPLETE"]);
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  }

  // 4. SourceEnd::Error mid-event sequences Next then Failed (carrying extensions) with no extra
  //    SourceDemand.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars.root(),
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct SyncAll;
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SyncAll {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        Resolution::Value(field.parent_value().clone())
      }

      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }

    assert_eq!(session.poll_resolve(&mut SyncAll, 4), 1);
    assert_eq!(
      drain_actions(&mut session),
      [SessionAction::SourceDemand(op)]
    );

    session.handle_source_event(op, Val::Int(42));
    assert_eq!(session.poll_resolve(&mut SyncAll, 4), 1);
    // Source fails before poll_output takes event 42's Next.
    let mut ext = Extensions::new(&Limits::default());
    ext
      .insert("reason", Val::Str("BROKEN".to_string()))
      .expect("fits");
    session.handle_source_ended(
      op,
      SourceEnd::Error(FieldError::new("stream failed").with_extensions(ext)),
    );

    let mut events = Vec::new();
    let offered = session.poll_output(&mut |_, out| {
      match out {
        Output::Next(next) => events.push(encode_next(&next)),
        Output::Failed(failed) => {
          assert!(failed.source_opened(), "the source opened synchronously");
          events.push(encode_failed(&failed));
        }
        Output::Complete => panic!("expected Failed, not Complete"),
      }
      Flow::Continue
    });
    assert_eq!(offered, 2);
    assert_eq!(
      events,
      [
        r#"{"data":{"ticks":42}}"#,
        r#"{"errors":[{"message":"stream failed","extensions":{"reason":"BROKEN"}}]}"#,
      ]
    );
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  }
}

/// A source that opens synchronously and ends before the first demand is polled leaves no
/// `SourceDemand` behind, so only `Failed::source_opened` can say that it had opened.
#[test]
fn a_source_that_fails_before_its_first_demand_is_polled_had_opened() {
  let schema = build_schema("type Query { ok: String } type Subscription { ticks: Int }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));
  let op = session.reserve(None).expect("room");
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, "subscription { ticks }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::SUBSCRIPTION,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");

  struct OpensAtOnce;
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for OpensAtOnce {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      panic!("no event was supplied")
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  assert_eq!(session.poll_resolve(&mut OpensAtOnce, 4), 1);
  session.handle_source_ended(op, SourceEnd::Error(FieldError::new("lost")));
  assert_eq!(drain_actions(&mut session), []);

  let mut opened = None;
  assert_eq!(
    session.poll_output(&mut |_, out| {
      let Output::Failed(failed) = out else {
        panic!("expected Failed, got {out:?}");
      };
      opened = Some(failed.source_opened());
      Flow::Continue
    }),
    1
  );
  assert_eq!(opened, Some(true));
}

/// Answers `big` with four objects at once, and keeps the token of every other field.
struct KeepsTokens {
  pending: Vec<(String, ResolveToken)>,
}

impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for KeepsTokens {
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
    field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<Val> {
    if field.name() == "big" {
      return Resolution::Value(Val::List((0..4).map(|_| Val::Obj(Vec::new())).collect()));
    }
    self.pending.push((field.name().to_string(), cx.token()));
    Resolution::Pending
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
    _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<()> {
    panic!("no subscription in this fixture")
  }
}

/// How many slots a readiness query of `op` could have to step over.
fn queued_slots(session: &Session<&'static str, TestSpace, ()>, op: OpId) -> usize {
  let super::SlotState::Open(active) = &session.ops[op.index() as usize] else {
    panic!("the operation is open");
  };
  active.executor.queued_slots()
}

/// A late field error leaves nothing discarded for `has_ready_work` and `has_ready_output` to walk.
#[test]
fn a_discard_leaves_no_slot_for_the_readiness_queries_to_step_over() {
  let schema = build_schema(
    "type Query { slow: String big: [Item!] } \
     type Item { a: String! b: String c: String } \
     type Mutation { first: String! second: String third: String }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let open = |session: &mut Session<&'static str, TestSpace, ()>, source, limits| {
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, source),
          None,
          &vars_root,
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::ALL,
          None,
          limits,
        ),
      )
      .expect("opens");
    op
  };

  // `slow` and the first item's `a` fill the ceiling, with eleven more leaves queued.
  let two = Limits::default().with_max_in_flight(NonZeroU32::new(2).expect("non-zero"));
  let query = open(&mut session, "{ slow big { a b c } }", two);
  let mut resolver = KeepsTokens {
    pending: Vec::new(),
  };
  assert_eq!(session.poll_resolve(&mut resolver, 16), 3);
  assert_eq!(queued_slots(&session, query), 11);
  assert!(!session.has_ready_work(), "the ceiling is reached");

  // The error nulls `big` whole, while `slow` keeps the operation going.
  let (name, a) = resolver.pending.pop().expect("two are pending");
  assert_eq!(name, "a");
  session.handle_field_error(a, FieldError::new("boom"));
  assert_eq!(queued_slots(&session, query), 0);
  assert!(!session.has_ready_work());
  assert!(!session.has_ready_output());
  assert_eq!(session.poll_resolve(&mut resolver, 16), 0);

  let (name, slow) = resolver.pending.pop().expect("one is pending");
  assert_eq!(name, "slow");
  session.handle_resolved(slow, Val::Str("done".to_string()));
  assert!(session.has_ready_output());
  assert_eq!(session.poll_output(&mut |_, _| Flow::Continue), 2);

  // A mutation's withheld fields go with a nulled root.
  let mutation = open(
    &mut session,
    "mutation { first second third }",
    Limits::default(),
  );
  assert_eq!(session.poll_resolve(&mut resolver, 16), 1);
  assert_eq!(queued_slots(&session, mutation), 2);
  let (_, first) = resolver.pending.pop().expect("`first` is pending");
  session.handle_field_error(first, FieldError::new("boom"));
  assert_eq!(queued_slots(&session, mutation), 0);
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());
}

/// Settling releases the next mutation field, and the queries agree with the poll that lends it.
#[test]
fn a_withheld_mutation_field_is_ready_once_the_one_before_it_is_answered() {
  let schema = build_schema("type Query { ok: String } type Mutation { a: String b: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(1));
  let op = session.reserve(None).expect("room");
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, "mutation { a b }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::MUTATION,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");
  let mut resolver = KeepsTokens {
    pending: Vec::new(),
  };
  for expected in ["a", "b"] {
    assert!(session.has_ready_work());
    assert!(!session.has_ready_output());
    assert_eq!(session.poll_resolve(&mut resolver, 16), 1);
    assert!(!session.has_ready_work());
    let (name, token) = resolver.pending.pop().expect("one is pending");
    assert_eq!(name, expected);
    session.handle_resolved(token, Val::Null);
  }
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());
}

/// A mutation whose key was given up runs to its own end, while the key names another operation.
#[test]
fn an_operation_runs_on_without_its_key() {
  let schema = build_schema("type Query { ok: String } type Mutation { write: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let open = |session: &mut Session<&'static str, TestSpace, ()>| {
    let op = session.reserve(Some(b"1")).expect("the key is free");
    let request = OpRequest::new(
      build_holder(&schema, "mutation { write }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::MUTATION,
      None,
      Limits::default(),
    );
    session.open(op, request).expect("opens");
    op
  };
  let mut resolver = KeepsTokens {
    pending: Vec::new(),
  };

  let first = open(&mut session);
  assert_eq!(session.poll_resolve(&mut resolver, 16), 1);
  assert!(session.release_key(first));
  assert_eq!(session.op_by_key(b"1"), None);

  let second = open(&mut session);
  assert_eq!(session.op_by_key(b"1"), Some(second));
  assert_eq!(session.live(), 2);
  assert_eq!(session.poll_action(), Some(SessionAction::RoundOver(first)));
  assert_eq!(session.poll_action(), None, "nothing has ended");

  let (_, token) = resolver.pending.pop().expect("`write` is pending");
  assert_eq!(token.op(), first);
  session.handle_resolved(token, Val::Str("done".to_string()));
  let mut log: Vec<(OpId, String)> = Vec::new();
  session.poll_output(&mut |op, out| {
    let encoded = match out {
      Output::Next(next) => encode_next(&next),
      Output::Complete => "COMPLETE".to_string(),
      Output::Failed(f) => encode_failed(&f),
    };
    log.push((op, encoded));
    Flow::Continue
  });
  assert_eq!(
    log,
    [
      (first, r#"{"data":{"write":"done"}}"#.to_string()),
      (first, "COMPLETE".to_string()),
    ]
  );
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(first)]);
  assert_eq!(session.op_by_key(b"1"), Some(second));
  assert_eq!(session.live(), 1);
}

#[test]
fn field_error_extensions_and_context_reach_output() {
  let schema = build_schema("type Query { syncErr: String asyncErr: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, &'static str> =
    Session::new(SessionLimits::new(2));

  let op = session.reserve(None).expect("room");
  let source = "{ syncErr asyncErr }";
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, source),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        "req-ctx-42",
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");

  struct MixedErrResolver {
    async_token: Option<ResolveToken>,
  }
  impl Resolve<'static, &'static str, TestSpace, &'static str, Owned<&'static str>>
    for MixedErrResolver
  {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, &'static str>,
      field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      assert_eq!(*cx.context(), "req-ctx-42");
      match field.name() {
        "syncErr" => {
          let mut ext = Extensions::new(&Limits::default());
          ext
            .insert("code", Val::Str("E1".to_string()))
            .expect("fits");
          Resolution::Error(FieldError::new("sync boom").with_extensions(ext))
        }
        "asyncErr" => {
          self.async_token = Some(cx.token());
          Resolution::Pending
        }
        other => panic!("unexpected field {other}"),
      }
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, &'static str>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  let mut resolver = MixedErrResolver { async_token: None };
  assert_eq!(session.poll_resolve(&mut resolver, 8), 2);
  let mut ext = Extensions::new(&Limits::default());
  ext
    .insert("code", Val::Str("E2".to_string()))
    .expect("fits");
  session.handle_field_error(
    resolver.async_token.expect("token"),
    FieldError::new("async boom").with_extensions(ext),
  );

  let mut body = None;
  let offered = session.poll_output(&mut |_, out| {
    if let Output::Next(next) = out {
      assert_eq!(*next.context(), "req-ctx-42");
      assert_eq!(next.source(), source);
      assert_eq!(next.space().build_calls, 0);
      body = Some(encode_next(&next));
    }
    Flow::Continue
  });
  assert_eq!(offered, 2);
  let body = body.expect("Next offered");
  assert!(body.contains(r#""message":"sync boom""#), "body={body}");
  assert!(body.contains(r#""code":"E1""#), "body={body}");
  assert!(body.contains(r#""message":"async boom""#), "body={body}");
  assert!(body.contains(r#""code":"E2""#), "body={body}");
}

#[test]
fn zero_field_query_has_ready_output_without_poll_resolve() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));

  let op = session.reserve(None).expect("room");
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, "{ __typename }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");
  assert!(!session.has_ready_work());
  assert!(session.has_ready_output());

  let mut body = None;
  let offered = session.poll_output(&mut |_, out| {
    if let Output::Next(next) = out {
      body = Some(encode_next(&next));
    }
    Flow::Continue
  });
  assert_eq!(offered, 2);
  assert_eq!(body.as_deref(), Some(r#"{"data":{"__typename":"Query"}}"#));
  assert!(!session.has_ready_output());
  assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
}

#[test]
#[should_panic(expected = "minted by one session was used on another")]
fn foreign_session_op_id_panics() {
  let mut s1: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let mut s2: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let op = s1.reserve(None).expect("room");
  s2.cancel(op);
}

#[test]
#[should_panic(expected = "minted by one session was used on another")]
fn foreign_session_token_panics() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut s1: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let mut s2: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let op = s1.reserve(None).expect("room");
  s1.open(
    op,
    OpRequest::new(
      build_holder(&schema, "{ a }"),
      None,
      &vars.root(),
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::QUERY,
      None,
      Limits::default(),
    ),
  )
  .expect("opens");

  struct Grab(Option<ResolveToken>);
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for Grab {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      self.0 = Some(cx.token());
      Resolution::Pending
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Pending
    }
  }
  let mut grab = Grab(None);
  assert_eq!(s1.poll_resolve(&mut grab, 4), 1);
  s2.handle_resolved(grab.0.expect("token"), Val::Null);
}

#[test]
#[should_panic(expected = "FieldCx::token() is only available in Resolve::field")]
fn calling_token_in_source_resolver_panics() {
  let schema = build_schema("type Query { a: String } type Subscription { s: Int }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
  let op = session.reserve(None).expect("room");
  session
    .open(
      op,
      OpRequest::new(
        build_holder(&schema, "subscription { s }"),
        None,
        &vars.root(),
        TestSpace::default(),
        Val::Obj(Vec::new()),
        (),
        OperationKinds::SUBSCRIPTION,
        None,
        Limits::default(),
      ),
    )
    .expect("opens");

  struct BadSource;
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for BadSource {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      Resolution::Pending
    }

    fn source(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      let _ = cx.token();
      Resolution::Pending
    }
  }
  let _ = session.poll_resolve(&mut BadSource, 4);
}

#[test]
fn queued_source_demand_is_invalidated_by_cancel_end_and_event() {
  let schema = build_schema(
    "type Query { holder: Holder } \
     type Holder { fatal: String! sibling: String } \
     type Subscription { ticks: Int }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  struct SubSync;
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SubSync {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      Resolution::Value(field.parent_value().clone())
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  // Case 1: Next returns Pause (queueing SourceDemand), then cancel runs before poll_action.
  // Also interleave an Abandon action from a second op to verify FIFO preservation.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));
    let sub_op = session.reserve(Some(b"sub")).expect("room");
    session
      .open(
        sub_op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars_root,
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("subscription opens");
    assert_eq!(session.poll_resolve(&mut SubSync, 4), 1);
    assert_eq!(
      drain_actions(&mut session),
      [SessionAction::SourceDemand(sub_op)]
    );

    // Event 1 completes; poll_output returns Pause after Next, queueing SourceDemand(sub_op).
    session.handle_source_event(sub_op, Val::Int(1));
    assert_eq!(session.poll_resolve(&mut SubSync, 4), 1);
    let mut saw_next = false;
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, sub_op);
        assert!(out.is_next());
        saw_next = true;
        Flow::Pause
      }),
      1
    );
    assert!(saw_next);

    // Trigger an Abandon on a second op while sub_op's SourceDemand is still queued.
    let q_op = session.reserve(None).expect("room");
    session
      .open(
        q_op,
        OpRequest::new(
          build_holder(&schema, "{ holder { fatal sibling } }"),
          None,
          &vars_root,
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::QUERY,
          None,
          Limits::default(),
        ),
      )
      .expect("query opens");
    struct QResolver {
      fatal: Option<ResolveToken>,
      sibling: Option<ResolveToken>,
    }
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for QResolver {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        match field.name() {
          "holder" => Resolution::Value(Val::Obj(Vec::new())),
          "fatal" => {
            self.fatal = Some(cx.token());
            Resolution::Pending
          }
          "sibling" => {
            self.sibling = Some(cx.token());
            Resolution::Pending
          }
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Pending
      }
    }
    let mut qr = QResolver {
      fatal: None,
      sibling: None,
    };
    assert_eq!(session.poll_resolve(&mut qr, 8), 3);
    let sib_tok = qr.sibling.expect("sibling token");
    session.handle_field_error(qr.fatal.expect("fatal token"), FieldError::new("boom"));

    // Cancel sub_op before draining actions, and immediately reuse its slot index.
    session.cancel(sub_op);
    let reused = session.reserve(Some(b"sub")).expect("slot reused");
    assert_eq!(reused.index(), sub_op.index());
    assert_ne!(reused, sub_op);

    // Action stream must omit SourceDemand(sub_op) and keep the others in order.
    assert_eq!(
      drain_actions(&mut session),
      [
        SessionAction::RoundOver(q_op),
        SessionAction::Abandon(sib_tok),
        SessionAction::Ended(sub_op)
      ]
    );
  }

  // Case 2: Idle handle_source_ended(Complete) and (Error) before draining queued SourceDemand.
  for end_with_error in [false, true] {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars_root,
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("subscription opens");
    assert_eq!(session.poll_resolve(&mut SubSync, 4), 1);

    // Do NOT drain the initial SourceDemand before source terminates idle.
    let end = if end_with_error {
      SourceEnd::Error(FieldError::new("idle failure"))
    } else {
      SourceEnd::Complete
    };
    session.handle_source_ended(op, end);
    assert_eq!(
      drain_actions(&mut session),
      [],
      "undelivered SourceDemand must be invalidated on idle SourceEnd"
    );

    let mut saw_terminal = false;
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        saw_terminal = if end_with_error {
          out.is_failed()
        } else {
          out.is_complete()
        };
        Flow::Continue
      }),
      1
    );
    assert!(saw_terminal);
    assert_eq!(drain_actions(&mut session), [SessionAction::Ended(op)]);
  }

  // Case 3: Accepting handle_source_event before draining queued SourceDemand scrubs the stale
  // demand so no extra demand is emitted while the event is executing or waiting in poll_output.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars_root,
          TestSpace::default(),
          Val::Obj(Vec::new()),
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("subscription opens");
    assert_eq!(session.poll_resolve(&mut SubSync, 4), 1);

    // Feed event without draining initial SourceDemand first.
    session.handle_source_event(op, Val::Int(7));
    assert_eq!(session.poll_resolve(&mut SubSync, 4), 1);
    assert_eq!(
      drain_actions(&mut session),
      [],
      "stale SourceDemand must not fire while event output waits untaken"
    );

    let mut body = None;
    assert_eq!(
      session.poll_output(&mut |_, out| {
        if let Output::Next(next) = out {
          body = Some(encode_next(&next));
        }
        Flow::Continue
      }),
      1
    );
    assert_eq!(body.as_deref(), Some(r#"{"data":{"ticks":7}}"#));
    assert_eq!(
      drain_actions(&mut session),
      [SessionAction::SourceDemand(op)]
    );
  }
}

#[test]
fn failed_output_lends_space_for_handle_backed_extensions() {
  #[derive(Debug, Clone, Copy, PartialEq, Eq)]
  struct Handle(usize);

  #[derive(Default)]
  struct ArenaSpace {
    strings: Vec<String>,
  }

  impl ArenaSpace {
    fn intern(&mut self, s: &str) -> Handle {
      let id = self.strings.len();
      self.strings.push(s.to_string());
      Handle(id)
    }

    fn write_leaf<W: core::fmt::Write>(
      &self,
      handle: &Handle,
      json: &mut Json<W>,
    ) -> Result<(), JsonError> {
      json.string(&self.strings[handle.0])
    }
  }

  impl Build for ArenaSpace {
    type Value = Handle;

    fn null(&mut self) -> Handle {
      self.intern("null")
    }
    fn int(&mut self, v: i32) -> Handle {
      self.intern(&v.to_string())
    }
    fn float(&mut self, v: f64) -> Handle {
      self.intern(&v.to_string())
    }
    fn string(&mut self, v: &str) -> Handle {
      self.intern(v)
    }
    fn boolean(&mut self, v: bool) -> Handle {
      self.intern(if v { "true" } else { "false" })
    }
    fn enum_value(&mut self, name: &str) -> Handle {
      self.intern(name)
    }
    fn list(&mut self, _: Vec<Handle>) -> Handle {
      self.intern("list")
    }
    fn object(&mut self, _: Vec<(&str, Handle)>) -> Handle {
      self.intern("obj")
    }
    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Handle, Refusal> {
      Ok(self.intern("scalar"))
    }
    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Handle, Refusal> {
      Ok(self.intern("scalar"))
    }
  }

  impl Space for ArenaSpace {
    fn is_null(&self, _: &Handle) -> bool {
      false
    }
    fn as_bool(&self, _: &Handle) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, value: &'a Handle) -> Option<&'a str> {
      self.strings.get(value.0).map(String::as_str)
    }
    fn list_len(&self, _: &Handle) -> Option<usize> {
      None
    }
    fn list_item(&mut self, value: &Handle, _: usize) -> Handle {
      *value
    }
    fn type_name<'a>(&'a self, _: &'a Handle) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: Handle, _: Leaf<'_>) -> Option<Handle> {
      Some(value)
    }
  }

  let schema = build_schema("type Query { ok: String } type Subscription { ticks: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  // Case 1: Async source open failure with handle-backed extension value interned in op's Space.
  {
    let mut session: Session<&'static str, ArenaSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    let mut space = ArenaSpace::default();
    let root = space.intern("root");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars_root,
          space,
          root,
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct OpenCapture {
      code_handle: Option<Handle>,
    }
    impl Resolve<'static, &'static str, ArenaSpace, (), Owned<&'static str>> for OpenCapture {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, ArenaSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Handle, Owned<&'static str>>,
      ) -> Resolution<Handle> {
        Resolution::Value(*field.parent_value())
      }
      fn source(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, ArenaSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Handle, Owned<&'static str>>,
      ) -> Resolution<()> {
        self.code_handle = Some(cx.space().intern("CODE_OPEN_ERR"));
        Resolution::Pending
      }
    }

    let mut resolver = OpenCapture { code_handle: None };
    assert_eq!(session.poll_resolve(&mut resolver, 4), 1);
    let mut ext = Extensions::new(&Limits::default());
    ext
      .insert("code", resolver.code_handle.expect("handle interned"))
      .expect("fits");
    session.handle_source_opened(op, Err(FieldError::new("open failed").with_extensions(ext)));

    let mut encoded = None;
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        let Output::Failed(failed) = out else {
          panic!("expected Failed, got {out:?}");
        };
        let mut out_str = String::new();
        write_request_error_result_with(&mut out_str, failed.errors(), "", |h, j| {
          failed.space().write_leaf(h, j)
        })
        .expect("encoding succeeds using failed.space()");
        encoded = Some(out_str);
        Flow::Continue
      }),
      1
    );
    assert_eq!(
      encoded.as_deref(),
      Some(r#"{"errors":[{"message":"open failed","extensions":{"code":"CODE_OPEN_ERR"}}]}"#)
    );
    assert_eq!(session.live(), 0);
  }

  // Case 2: Streaming SourceEnd::Error with handle-backed extension value interned in op's Space.
  {
    let mut session: Session<&'static str, ArenaSpace, ()> = Session::new(SessionLimits::new(2));
    let op = session.reserve(None).expect("room");
    let mut space = ArenaSpace::default();
    let root = space.intern("root");
    let stream_code = space.intern("CODE_STREAM_ERR");
    let ev_val = space.intern("hello");
    session
      .open(
        op,
        OpRequest::new(
          build_holder(&schema, "subscription { ticks }"),
          None,
          &vars_root,
          space,
          root,
          (),
          OperationKinds::SUBSCRIPTION,
          None,
          Limits::default(),
        ),
      )
      .expect("opens");

    struct SyncArena;
    impl Resolve<'static, &'static str, ArenaSpace, (), Owned<&'static str>> for SyncArena {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, ArenaSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Handle, Owned<&'static str>>,
      ) -> Resolution<Handle> {
        Resolution::Value(*field.parent_value())
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, ArenaSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Handle, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }

    assert_eq!(session.poll_resolve(&mut SyncArena, 4), 1);
    assert_eq!(session.poll_action(), Some(SessionAction::SourceDemand(op)));
    session.handle_source_event(op, ev_val);
    assert_eq!(session.poll_resolve(&mut SyncArena, 4), 1);

    let mut ext = Extensions::new(&Limits::default());
    ext.insert("code", stream_code).expect("fits");
    session.handle_source_ended(
      op,
      SourceEnd::Error(FieldError::new("stream broken").with_extensions(ext)),
    );

    let mut encoded = Vec::new();
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        let mut out_str = String::new();
        match out {
          Output::Next(next) => {
            write_response_with(&mut out_str, next.response(), next.source(), |h, j| {
              next.space().write_leaf(h, j)
            })
            .expect("next encodes");
          }
          Output::Failed(failed) => {
            write_request_error_result_with(&mut out_str, failed.errors(), "", |h, j| {
              failed.space().write_leaf(h, j)
            })
            .expect("failed encodes using failed.space()");
          }
          Output::Complete => panic!("expected Failed, not Complete"),
        }
        encoded.push(out_str);
        Flow::Continue
      }),
      2
    );
    assert_eq!(
      encoded,
      [
        r#"{"data":{"ticks":"hello"}}"#,
        r#"{"errors":[{"message":"stream broken","extensions":{"code":"CODE_STREAM_ERR"}}]}"#,
      ]
    );
    assert_eq!(session.live(), 0);
  }
}

#[test]
fn undelivered_abandonments_count_against_max_in_flight() {
  let schema = build_schema(
    "type Query { rows: [Row] } \
     type Row { slow: String fail: String! }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  // Case 1: synchronous abandonment inside one `poll_resolve` call with `max_in_flight = 2` and
  // budget 7 over three nullable rows `{ rows { slow fail } }`.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(None).expect("room");
    let limits = Limits::default().with_max_in_flight(NonZeroU32::new(2).expect("non-zero"));
    let req = OpRequest::new(
      build_holder(&schema, "{ rows { slow fail } }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::QUERY,
      None,
      limits,
    );
    assert_eq!(session.open(op, req).expect("opens"), OperationKind::Query);

    struct SyncAbandonResolver {
      slow_tokens: Vec<ResolveToken>,
      live_slow: usize,
      peak_slow: usize,
    }
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for SyncAbandonResolver {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        match field.name() {
          "rows" => Resolution::Value(Val::List(std::vec![
            Val::Obj(Vec::new()),
            Val::Obj(Vec::new()),
            Val::Obj(Vec::new()),
          ])),
          "slow" => {
            self.slow_tokens.push(cx.token());
            self.live_slow += 1;
            self.peak_slow = self.peak_slow.max(self.live_slow);
            Resolution::Pending
          }
          "fail" => Resolution::Error(FieldError::new("boom")),
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        unreachable!("query has no source")
      }
    }

    let mut resolver = SyncAbandonResolver {
      slow_tokens: Vec::new(),
      live_slow: 0,
      peak_slow: 0,
    };

    // One poll with budget 7: `rows` (1), row-0 `slow` (2, Pending), row-0 `fail` (3, Error ->
    // abandons row-0 `slow`, queued_abandoned = 1), row-1 `slow` (4, Pending -> live 1 + qa 1 = 2,
    // hits max_in_flight = 2 and stops before row-1 `fail` or row-2 `slow`).
    assert_eq!(session.poll_resolve(&mut resolver, 7), 4);
    assert_eq!(resolver.slow_tokens.len(), 2);
    assert_eq!(resolver.peak_slow, 2);
    assert!(!session.has_ready_work());
    assert_eq!(session.poll_resolve(&mut resolver, 7), 0);

    // Draining row-0's Abandon frees its slot so row-1 `fail` and row-2 `slow` can run.
    assert_eq!(
      session.poll_action(),
      Some(SessionAction::Abandon(resolver.slow_tokens[0]))
    );
    resolver.live_slow -= 1;
    assert!(session.has_ready_work());

    assert_eq!(session.poll_resolve(&mut resolver, 7), 2);
    assert_eq!(resolver.slow_tokens.len(), 3);
    assert_eq!(resolver.peak_slow, 2);
    assert!(!session.has_ready_work());

    // Drain row-1's Abandon, finish row-2 `fail`, then drain row-2's Abandon.
    assert_eq!(
      session.poll_action(),
      Some(SessionAction::Abandon(resolver.slow_tokens[1]))
    );
    resolver.live_slow -= 1;
    assert_eq!(session.poll_resolve(&mut resolver, 7), 1);
    assert_eq!(
      session.poll_action(),
      Some(SessionAction::Abandon(resolver.slow_tokens[2]))
    );
    resolver.live_slow -= 1;
    assert_eq!(resolver.live_slow, 0);
    assert_eq!(resolver.peak_slow, 2);

    let mut outputs = Vec::new();
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        match out {
          Output::Next(next) => {
            let mut s = String::new();
            write_response_with(&mut s, next.response(), next.source(), write_val)
              .expect("encodes");
            outputs.push(s);
          }
          Output::Complete => outputs.push("COMPLETE".to_owned()),
          Output::Failed(_) => panic!("unexpected Failed"),
        }
        Flow::Continue
      }),
      2
    );
    assert_eq!(outputs.len(), 2);
    assert!(outputs[0].contains(r#""data":{"rows":[null,null,null]}"#));
    assert_eq!(outputs[1], "COMPLETE");
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    assert_eq!(session.poll_action(), None);
  }

  // Case 2: asynchronous abandonment via `handle_field_error` also counts until `poll_action`.
  {
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(None).expect("room");
    let limits = Limits::default().with_max_in_flight(NonZeroU32::new(2).expect("non-zero"));
    let req = OpRequest::new(
      build_holder(&schema, "{ rows { slow fail } }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::QUERY,
      None,
      limits,
    );
    assert_eq!(session.open(op, req).expect("opens"), OperationKind::Query);

    struct AsyncResolver {
      slow: Vec<ResolveToken>,
      fail: Vec<ResolveToken>,
    }
    impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for AsyncResolver {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<Val> {
        match field.name() {
          "rows" => Resolution::Value(Val::List(std::vec![
            Val::Obj(Vec::new()),
            Val::Obj(Vec::new()),
          ])),
          "slow" => {
            self.slow.push(cx.token());
            Resolution::Pending
          }
          "fail" => {
            self.fail.push(cx.token());
            Resolution::Pending
          }
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
      ) -> Resolution<()> {
        unreachable!("query has no source")
      }
    }

    let mut resolver = AsyncResolver {
      slow: Vec::new(),
      fail: Vec::new(),
    };
    assert_eq!(session.poll_resolve(&mut resolver, 10), 3);
    assert_eq!(resolver.slow.len(), 1);
    assert_eq!(resolver.fail.len(), 1);
    assert!(!session.has_ready_work());

    // Failing row-0's `fail` abandons row-0's `slow` (`qa = 1`, `live = 0`). Only one new field
    // (`slow` for row-1) fits until `poll_action` delivers the queued `Abandon`.
    session.handle_field_error(resolver.fail[0], FieldError::new("async boom"));
    assert!(session.has_ready_work());
    assert_eq!(session.poll_resolve(&mut resolver, 10), 1);
    assert_eq!(resolver.slow.len(), 2);
    assert_eq!(resolver.fail.len(), 1);
    assert!(!session.has_ready_work());

    // Cancel `op` while row-0's `Abandon` is still queued, reuse the slot index for a fresh op,
    // and confirm draining stale actions never disturbs the new op.
    session.cancel(op);
    let fresh = session.reserve(None).expect("reuses slot");
    assert_eq!(fresh.index(), op.index());
    assert_ne!(fresh, op);
    let req2 = OpRequest::new(
      build_holder(&schema, "{ rows { slow fail } }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::QUERY,
      None,
      limits,
    );
    assert_eq!(
      session.open(fresh, req2).expect("fresh opens"),
      OperationKind::Query
    );
    assert_eq!(
      session.poll_action(),
      Some(SessionAction::Abandon(resolver.slow[0]))
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    assert_eq!(session.poll_action(), None);
    assert!(session.has_ready_work());
    session.cancel(fresh);
  }
}

#[test]
fn subscription_source_creation_failures_surface_as_failed_output() {
  let schema = build_schema(
    "type Query { ok: String } \
     type Subscription { ticks(n: Int!): Int }",
  );

  struct PanicResolver;
  impl Resolve<'static, &'static str, TestSpace, (), Owned<&'static str>> for PanicResolver {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      panic!("field resolver must not be called")
    }
    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, TestSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      panic!("source resolver must not be called when source creation failed")
    }
  }

  // Case 1: validated `subscription ($n: Int = 1) { ticks(n: $n) }` with explicit `{"n": null}`
  // passes §6.1 variable coercion and fails §6.2.3.1 step 8 with `SourceFieldArguments`.
  {
    let vars = read_json(r#"{"n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
    let vars_root = vars.root();
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

    let op = session.reserve(Some(b"sub-null")).expect("room");
    let req = OpRequest::new(
      build_holder(&schema, "subscription ($n: Int = 1) { ticks(n: $n) }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op, req).expect("opens into failed output"),
      OperationKind::Subscription
    );
    assert_eq!(session.live(), 1);
    assert_eq!(session.op_by_key(b"sub-null"), Some(op));
    assert!(!session.has_ready_work());
    assert_eq!(session.poll_resolve(&mut PanicResolver, 8), 0);
    assert!(session.has_ready_output());

    let mut failed_json = String::new();
    let mut saw_error = None;
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        let Output::Failed(failed) = out else {
          panic!("expected Output::Failed, got {out:?}");
        };
        assert!(!failed.source_opened(), "no source was created");
        saw_error = failed.errors().error();
        write_request_error_result_with(&mut failed_json, failed.errors(), "", write_val)
          .expect("encodes request error result");
        Flow::Continue
      }),
      1
    );
    assert_eq!(saw_error, Some(crate::StartError::SourceFieldArguments));
    assert!(failed_json.contains(r#""errors":[{"message":"#));
    assert!(!failed_json.contains(r#""data""#));
    assert_eq!(session.live(), 0);
    assert_eq!(session.op_by_key(b"sub-null"), None);
    assert!(!session.has_ready_output());
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    assert_eq!(session.poll_action(), None);
  }

  // Case 2: cancelling a subscription that opened into `PendingFailed` before `poll_output`
  // releases its slot/key and emits `Ended` without invoking `Resolve::source`.
  {
    let vars = read_json(r#"{"n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
    let vars_root = vars.root();
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

    let op = session.reserve(Some(b"sub-cancel")).expect("room");
    let req = OpRequest::new(
      build_holder(&schema, "subscription ($n: Int = 1) { ticks(n: $n) }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op, req).expect("opens into failed output"),
      OperationKind::Subscription
    );
    session.cancel(op);
    assert_eq!(session.live(), 0);
    assert_eq!(session.op_by_key(b"sub-cancel"), None);
    assert!(!session.has_ready_output());
    assert_eq!(session.poll_output(&mut |_, _| Flow::Continue), 0);
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    assert_eq!(session.poll_action(), None);
  }

  // Case 3: sibling `SourceSelectionRefused` (response slot ceiling during subscription root
  // collection) also surfaces as `Output::Failed` rather than `OpenRefusal::Request`, while a
  // genuine `GetOperation` refusal stays `OpenRefusal::Request`.
  {
    let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
    let vars_root = vars.root();
    let mut session: Session<&'static str, TestSpace, ()> = Session::new(SessionLimits::new(4));

    let op = session.reserve(Some(b"sub-budget")).expect("room");
    let tight = Limits::default().with_max_response_slots(NonZeroU32::new(1).expect("non-zero"));
    let req = OpRequest::new(
      build_holder(&schema, "subscription { ticks(n: 1) }"),
      None,
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::ALL,
      None,
      tight,
    );
    assert_eq!(
      session.open(op, req).expect("opens into failed output"),
      OperationKind::Subscription
    );
    assert_eq!(session.poll_resolve(&mut PanicResolver, 8), 0);
    let mut saw_error = None;
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        let Output::Failed(failed) = out else {
          panic!("expected Output::Failed, got {out:?}");
        };
        assert!(!failed.source_opened(), "no source was created");
        saw_error = failed.errors().error();
        Flow::Continue
      }),
      1
    );
    assert_eq!(saw_error, Some(crate::StartError::SourceSelectionRefused));
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    assert_eq!(session.poll_action(), None);

    // Genuine GetOperation refusal still returns `OpenRefusal::Request`.
    let op2 = session.reserve(Some(b"bad-name")).expect("room");
    let req2 = OpRequest::new(
      build_holder(&schema, "subscription S { ticks(n: 1) }"),
      Some("Wrong"),
      &vars_root,
      TestSpace::default(),
      Val::Obj(Vec::new()),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    let err = session
      .open(op2, req2)
      .expect_err("unknown operation name must refuse");
    let OpenRefusal::Request(result) = err else {
      panic!("expected OpenRefusal::Request, got {err:?}");
    };
    assert_eq!(result.error(), Some(crate::StartError::UnknownOperation));
    assert_eq!(session.live(), 0);
    assert_eq!(session.poll_action(), None);
  }
}

#[test]
fn delivered_outputs_release_values_and_extensions_immediately() {
  use core::cell::Cell;

  #[derive(Debug)]
  struct BufferLease {
    busy: Rc<Cell<bool>>,
  }

  impl Drop for BufferLease {
    fn drop(&mut self) {
      assert!(self.busy.get(), "buffer lease dropped while not busy");
      self.busy.set(false);
    }
  }

  fn acquire_buffer(busy: &Rc<Cell<bool>>) -> Rc<BufferLease> {
    assert!(
      !busy.get(),
      "single reusable buffer is still leased by a prior delivered response"
    );
    busy.set(true);
    Rc::new(BufferLease {
      busy: Rc::clone(busy),
    })
  }

  #[derive(Debug, Clone)]
  enum LeaseVal {
    Null,
    Obj,
    Str(String, Option<Rc<BufferLease>>),
  }

  #[derive(Default)]
  struct LeaseSpace;

  impl Build for LeaseSpace {
    type Value = LeaseVal;

    fn null(&mut self) -> LeaseVal {
      LeaseVal::Null
    }
    fn int(&mut self, _: i32) -> LeaseVal {
      LeaseVal::Null
    }
    fn float(&mut self, _: f64) -> LeaseVal {
      LeaseVal::Null
    }
    fn string(&mut self, v: &str) -> LeaseVal {
      LeaseVal::Str(v.to_owned(), None)
    }
    fn boolean(&mut self, _: bool) -> LeaseVal {
      LeaseVal::Null
    }
    fn enum_value(&mut self, name: &str) -> LeaseVal {
      LeaseVal::Str(name.to_owned(), None)
    }
    fn list(&mut self, _: Vec<LeaseVal>) -> LeaseVal {
      LeaseVal::Null
    }
    fn object(&mut self, _: Vec<(&str, LeaseVal)>) -> LeaseVal {
      LeaseVal::Obj
    }
    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<LeaseVal, Refusal> {
      Ok(LeaseVal::Null)
    }
    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<LeaseVal, Refusal> {
      Ok(LeaseVal::Null)
    }
  }

  impl Space for LeaseSpace {
    fn is_null(&self, value: &LeaseVal) -> bool {
      matches!(value, LeaseVal::Null)
    }
    fn as_bool(&self, _: &LeaseVal) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, value: &'a LeaseVal) -> Option<&'a str> {
      match value {
        LeaseVal::Str(s, _) => Some(s),
        _ => None,
      }
    }
    fn list_len(&self, _: &LeaseVal) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &LeaseVal, _: usize) -> LeaseVal {
      LeaseVal::Null
    }
    fn type_name<'a>(&'a self, _: &'a LeaseVal) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: LeaseVal, _: Leaf<'_>) -> Option<LeaseVal> {
      Some(value)
    }
  }

  fn write_lease_val<W: core::fmt::Write>(
    value: &LeaseVal,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    match value {
      LeaseVal::Null | LeaseVal::Obj => json.null(),
      LeaseVal::Str(s, lease) => {
        if let Some(lease) = lease {
          assert!(
            lease.busy.get(),
            "buffer lease must stay live while encoding"
          );
        }
        json.string(s)
      }
    }
  }

  let schema = build_schema(
    "type Query { leaf: String bad: String } \
     type Subscription { ticks: Tick } \
     type Tick { leaf: String bad: String row: Row } \
     type Row { slow: String fail: String! }",
  );
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  // Case 1: streaming subscription with a single reusable buffer leased by both a response leaf
  // and a per-error extension, verified under both `Flow::Continue` and `Flow::Pause`, while
  // preserving stale-token protection and queued abandonment accounting across events.
  {
    let busy = Rc::new(Cell::new(false));
    let mut session: Session<&'static str, LeaseSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(Some(b"sub-lease")).expect("room");
    let limits = Limits::default().with_max_in_flight(NonZeroU32::new(2).expect("non-zero"));
    let req = OpRequest::new(
      build_holder(
        &schema,
        "subscription { ticks { leaf bad row { slow fail } } }",
      ),
      None,
      &vars_root,
      LeaseSpace,
      LeaseVal::Obj,
      (),
      OperationKinds::ALL,
      None,
      limits,
    );
    assert_eq!(
      session.open(op, req).expect("opens"),
      OperationKind::Subscription
    );

    struct SubLeaseResolver {
      lease: Option<Rc<BufferLease>>,
      label: &'static str,
      slow_tokens: Vec<ResolveToken>,
      limits: Limits,
    }
    impl Resolve<'static, &'static str, LeaseSpace, (), Owned<&'static str>> for SubLeaseResolver {
      fn field(
        &mut self,
        cx: &mut FieldCx<'_, &'static str, LeaseSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, LeaseVal, Owned<&'static str>>,
      ) -> Resolution<LeaseVal> {
        match field.name() {
          "ticks" | "row" => Resolution::Value(LeaseVal::Obj),
          "leaf" => Resolution::Value(LeaseVal::Str(
            self.label.to_owned(),
            self.lease.as_ref().map(Rc::clone),
          )),
          "bad" => {
            let mut ext = Extensions::new(&self.limits);
            ext
              .insert(
                "detail",
                LeaseVal::Str("err".to_owned(), self.lease.as_ref().map(Rc::clone)),
              )
              .expect("fits");
            Resolution::Error(FieldError::new("field bad").with_extensions(ext))
          }
          "slow" => {
            self.slow_tokens.push(cx.token());
            Resolution::Pending
          }
          "fail" => Resolution::Error(FieldError::new("row boom")),
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, LeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, LeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }

    let mut resolver = SubLeaseResolver {
      lease: None,
      label: "ev1",
      slow_tokens: Vec::new(),
      limits,
    };

    assert_eq!(session.poll_resolve(&mut resolver, 8), 1);
    assert_eq!(session.poll_action(), Some(SessionAction::SourceDemand(op)));

    // Event 1: visitor returns `Flow::Continue`; buffer must drop before SourceDemand is consumed.
    resolver.lease = Some(acquire_buffer(&busy));
    session.handle_source_event(op, LeaseVal::Obj);
    assert_eq!(session.poll_resolve(&mut resolver, 16), 6);
    // Drop the resolver's handle so only the executor holds leases (leaf + error extension).
    resolver.lease = None;
    assert!(
      busy.get(),
      "executor holds event 1 leaf and error extension"
    );

    let mut body1 = String::new();
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(busy.get(), "buffer remains alive while visitor encodes");
        let Output::Next(next) = out else {
          panic!("expected Next, got {out:?}");
        };
        write_response_with(&mut body1, next.response(), next.source(), write_lease_val)
          .expect("encodes");
        Flow::Continue
      }),
      1
    );
    assert!(
      !busy.get(),
      "delivered event 1 leaf and error extension must be released immediately after Flow::Continue"
    );
    assert!(body1.contains(r#""leaf":"ev1""#));
    assert!(body1.contains(r#""detail":"err""#));

    // Drain event 1's Abandon, RoundOver and SourceDemand; late answers for event 1's token remain stale.
    let tok1 = resolver.slow_tokens[0];
    assert_eq!(session.poll_action(), Some(SessionAction::Abandon(tok1)));
    assert_eq!(session.poll_action(), Some(SessionAction::RoundOver(op)));
    assert_eq!(session.poll_action(), Some(SessionAction::SourceDemand(op)));
    assert_eq!(session.poll_action(), None);
    session.handle_resolved(tok1, LeaseVal::Str("late".to_owned(), None));
    assert!(!session.has_ready_work());
    assert!(!session.has_ready_output());

    // Event 2: acquires the same single buffer, visitor returns `Flow::Pause`, and we keep
    // event 2's Abandon undrained to verify queued_abandoned carries into event 3.
    resolver.label = "ev2";
    resolver.lease = Some(acquire_buffer(&busy));
    session.handle_source_event(op, LeaseVal::Obj);
    assert_eq!(session.poll_resolve(&mut resolver, 16), 6);
    resolver.lease = None;
    assert!(busy.get());

    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Next(_)));
        Flow::Pause
      }),
      1
    );
    assert!(
      !busy.get(),
      "delivered event 2 leaf and error extension must be released immediately after Flow::Pause"
    );

    // Event 3 starts while event 2's Abandon is still queued (`qa = 1`, `max_in_flight = 2`):
    // once `slow` is Pending (`live = 1`), `live + qa = 2` blocks `fail` until Abandon drains.
    resolver.label = "ev3";
    resolver.lease = Some(acquire_buffer(&busy));
    session.handle_source_event(op, LeaseVal::Obj);
    // ticks (1), leaf (2), bad (3), row (4), slow (5 -> Pending, live 1 + qa 1 = 2 -> stops).
    assert_eq!(session.poll_resolve(&mut resolver, 16), 5);
    assert!(!session.has_ready_work());
    let tok2 = resolver.slow_tokens[1];
    assert_eq!(session.poll_action(), Some(SessionAction::Abandon(tok2)));
    assert!(session.has_ready_work());
    assert_eq!(session.poll_resolve(&mut resolver, 16), 1);
    resolver.lease = None;
    assert!(busy.get());

    // Sibling Step::ToFailed under Flow::Pause: queue SourceEnd::Error behind event 3's Next,
    // pause on Next, and assert event 3's buffer lease is already released before Output::Failed.
    session.handle_source_ended(op, SourceEnd::Error(FieldError::new("stream failed")));
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Next(_)));
        Flow::Pause
      }),
      1
    );
    assert!(
      !busy.get(),
      "event 3 values must be released immediately on Step::ToFailed even after Flow::Pause"
    );
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Failed(_)));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.live(), 0);
  }

  // Case 2: sibling Step::ToCompleting under `Flow::Pause` on a query releases leaf and error
  // extension values immediately before the subsequent `Output::Complete` offer.
  {
    let busy = Rc::new(Cell::new(false));
    let mut session: Session<&'static str, LeaseSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(None).expect("room");
    let limits = Limits::default();
    let req = OpRequest::new(
      build_holder(&schema, "{ leaf bad }"),
      None,
      &vars_root,
      LeaseSpace,
      LeaseVal::Obj,
      (),
      OperationKinds::QUERY,
      None,
      limits,
    );
    assert_eq!(session.open(op, req).expect("opens"), OperationKind::Query);

    struct QueryLeaseResolver {
      lease: Option<Rc<BufferLease>>,
      limits: Limits,
    }
    impl Resolve<'static, &'static str, LeaseSpace, (), Owned<&'static str>> for QueryLeaseResolver {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, LeaseSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, LeaseVal, Owned<&'static str>>,
      ) -> Resolution<LeaseVal> {
        match field.name() {
          "leaf" => Resolution::Value(LeaseVal::Str(
            "q".to_owned(),
            self.lease.as_ref().map(Rc::clone),
          )),
          "bad" => {
            let mut ext = Extensions::new(&self.limits);
            ext
              .insert(
                "detail",
                LeaseVal::Str("qerr".to_owned(), self.lease.as_ref().map(Rc::clone)),
              )
              .expect("fits");
            Resolution::Error(FieldError::new("q bad").with_extensions(ext))
          }
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, LeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, LeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        unreachable!("query has no source")
      }
    }

    let mut resolver = QueryLeaseResolver {
      lease: Some(acquire_buffer(&busy)),
      limits,
    };
    assert_eq!(session.poll_resolve(&mut resolver, 8), 2);
    resolver.lease = None;
    assert!(busy.get());

    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Next(_)));
        Flow::Pause
      }),
      1
    );
    assert!(
      !busy.get(),
      "query values must be released immediately on Step::ToCompleting even after Flow::Pause"
    );
    assert_eq!(session.live(), 1);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Complete));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.live(), 0);
  }
}

#[test]
fn pending_source_open_and_terminal_states_release_leases_immediately() {
  use core::cell::Cell;

  #[derive(Debug)]
  struct Lease {
    live: Rc<Cell<usize>>,
  }

  impl Lease {
    fn acquire(live: &Rc<Cell<usize>>) -> Self {
      live.set(live.get() + 1);
      Self {
        live: Rc::clone(live),
      }
    }

    fn acquire_exclusive(live: &Rc<Cell<usize>>) -> Self {
      assert_eq!(live.get(), 0, "exclusive buffer lease is still held");
      Self::acquire(live)
    }
  }

  impl Clone for Lease {
    fn clone(&self) -> Self {
      self.live.set(self.live.get() + 1);
      Self {
        live: Rc::clone(&self.live),
      }
    }
  }

  impl Drop for Lease {
    fn drop(&mut self) {
      let cur = self.live.get();
      assert!(cur > 0, "lease count underflow");
      self.live.set(cur - 1);
    }
  }

  #[derive(Debug, Clone)]
  enum VarLeaseVal {
    Null,
    Int(i32),
    Obj(Option<Lease>),
    Blob(Lease),
    Str(String),
  }

  struct VarLeaseSpace {
    var_live: Rc<Cell<usize>>,
  }

  impl Build for VarLeaseSpace {
    type Value = VarLeaseVal;

    fn null(&mut self) -> VarLeaseVal {
      VarLeaseVal::Null
    }
    fn int(&mut self, v: i32) -> VarLeaseVal {
      VarLeaseVal::Int(v)
    }
    fn float(&mut self, _: f64) -> VarLeaseVal {
      VarLeaseVal::Null
    }
    fn string(&mut self, v: &str) -> VarLeaseVal {
      VarLeaseVal::Str(v.to_owned())
    }
    fn boolean(&mut self, _: bool) -> VarLeaseVal {
      VarLeaseVal::Null
    }
    fn enum_value(&mut self, name: &str) -> VarLeaseVal {
      VarLeaseVal::Str(name.to_owned())
    }
    fn list(&mut self, _: Vec<VarLeaseVal>) -> VarLeaseVal {
      VarLeaseVal::Null
    }
    fn object(&mut self, _: Vec<(&str, VarLeaseVal)>) -> VarLeaseVal {
      VarLeaseVal::Obj(None)
    }
    fn custom_scalar(&mut self, name: &str, _: &impl Input) -> Result<VarLeaseVal, Refusal> {
      assert_eq!(name, "Blob");
      Ok(VarLeaseVal::Blob(Lease::acquire(&self.var_live)))
    }
    fn custom_scalar_literal(
      &mut self,
      name: &str,
      _: &impl Literal,
    ) -> Result<VarLeaseVal, Refusal> {
      assert_eq!(name, "Blob");
      Ok(VarLeaseVal::Blob(Lease::acquire(&self.var_live)))
    }
  }

  impl Space for VarLeaseSpace {
    fn is_null(&self, value: &VarLeaseVal) -> bool {
      matches!(value, VarLeaseVal::Null)
    }
    fn as_bool(&self, _: &VarLeaseVal) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, value: &'a VarLeaseVal) -> Option<&'a str> {
      match value {
        VarLeaseVal::Str(s) => Some(s),
        _ => None,
      }
    }
    fn list_len(&self, _: &VarLeaseVal) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &VarLeaseVal, _: usize) -> VarLeaseVal {
      VarLeaseVal::Null
    }
    fn type_name<'a>(&'a self, _: &'a VarLeaseVal) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: VarLeaseVal, _: Leaf<'_>) -> Option<VarLeaseVal> {
      Some(value)
    }
  }

  fn write_var_lease_val<W: core::fmt::Write>(
    value: &VarLeaseVal,
    json: &mut Json<W>,
  ) -> Result<(), JsonError> {
    match value {
      VarLeaseVal::Null => json.null(),
      VarLeaseVal::Int(n) => json.number(i64::from(*n)),
      VarLeaseVal::Obj(lease) => {
        if let Some(lease) = lease {
          assert!(lease.live.get() > 0);
        }
        json.null()
      }
      VarLeaseVal::Blob(lease) => {
        assert!(lease.live.get() > 0);
        json.string("blob")
      }
      VarLeaseVal::Str(s) => json.string(s),
    }
  }

  let schema = build_schema(
    "scalar Blob \
     type Query { echo(b: Blob): String } \
     type Subscription { ticks(b: Blob, n: Int!): Tick } \
     type Tick { out(b: Blob): String }",
  );
  let vars_ok = read_json(r#"{"b":"x"}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_ok_root = vars_ok.root();

  // Case 1: Resolve::source -> Pending releases the sole root lease and source scratch_args
  // immediately, keeps OpSpace::variables alive for subsequent events, opens cleanly on
  // handle_source_opened(Ok), and clears variables immediately on idle SourceEnd::Complete.
  {
    let root_live = Rc::new(Cell::new(0usize));
    let var_live = Rc::new(Cell::new(0usize));
    let mut session: Session<&'static str, VarLeaseSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(Some(b"pending-ok")).expect("room");
    let req = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out(b: $b) } }",
      ),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op, req).expect("opens"),
      OperationKind::Subscription
    );
    assert_eq!(
      root_live.get(),
      1,
      "Stage::Creating holds initialValue root"
    );
    assert_eq!(
      var_live.get(),
      2,
      "OpSpace::variables and source scratch_args each hold a Blob lease"
    );

    struct PendingOpenResolver {
      root_live: Rc<Cell<usize>>,
      var_live: Rc<Cell<usize>>,
      saw_out_blob: bool,
    }
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>>
      for PendingOpenResolver
    {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        match field.name() {
          "ticks" => {
            if let VarLeaseVal::Obj(Some(lease)) = field.parent_value() {
              assert_eq!(lease.live.get(), 1);
            }
            Resolution::Value(VarLeaseVal::Obj(None))
          }
          "out" => {
            for arg in field.arguments().iter() {
              if arg.name() == "b"
                && let ArgumentSourceRef::Variable(v) = arg.source()
                && let VarLeaseVal::Blob(lease) = v.value()
              {
                assert!(lease.live.get() >= 1);
                self.saw_out_blob = true;
              }
            }
            Resolution::Value(VarLeaseVal::Str("ok".to_owned()))
          }
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        source: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        assert_eq!(self.root_live.get(), 1);
        assert_eq!(self.var_live.get(), 2);
        if let VarLeaseVal::Obj(Some(lease)) = source.parent_value() {
          assert_eq!(lease.live.get(), 1);
        } else {
          panic!("expected initialValue root lease");
        }
        Resolution::Pending
      }
    }

    let mut resolver = PendingOpenResolver {
      root_live: Rc::clone(&root_live),
      var_live: Rc::clone(&var_live),
      saw_out_blob: false,
    };
    assert_eq!(session.poll_resolve(&mut resolver, 4), 1);
    assert_eq!(
      root_live.get(),
      0,
      "initialValue root lease must be released immediately on Resolve::source -> Pending"
    );
    assert_eq!(
      var_live.get(),
      1,
      "source scratch_args lease must drop immediately while OpSpace::variables remains live"
    );

    // Deferred source setup can acquire and release the same exclusive buffer before opening.
    let setup_lease = Lease::acquire_exclusive(&root_live);
    drop(setup_lease);

    session.handle_source_opened(op, Ok(()));
    assert_eq!(session.poll_action(), Some(SessionAction::SourceDemand(op)));

    // Event 1 re-acquires the same exclusive buffer and still evaluates `$b` from variables.
    session.handle_source_event(
      op,
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
    );
    assert_eq!(session.poll_resolve(&mut resolver, 8), 2);
    assert!(resolver.saw_out_blob);
    assert_eq!(
      root_live.get(),
      0,
      "event 1 parent root expired after offer"
    );

    let mut body = String::new();
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        let Output::Next(next) = out else {
          panic!("expected Next, got {out:?}");
        };
        write_response_with(
          &mut body,
          next.response(),
          next.source(),
          write_var_lease_val,
        )
        .expect("encodes");
        Flow::Continue
      }),
      1
    );
    assert_eq!(body, r#"{"data":{"ticks":{"out":"ok"}}}"#);
    assert_eq!(session.poll_action(), Some(SessionAction::SourceDemand(op)));
    assert_eq!(var_live.get(), 1, "variables stay live while streaming");

    // Idle SourceEnd::Complete enters OpState::Completing and clears variables immediately.
    session.handle_source_ended(op, SourceEnd::Complete);
    assert_eq!(
      var_live.get(),
      0,
      "OpSpace::variables must clear immediately on idle SourceEnd::Complete"
    );
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Complete));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
  }

  // Case 2: Resolve::source -> Pending followed by handle_source_opened(Err) and by cancel.
  for cancel_instead_of_err in [false, true] {
    let root_live = Rc::new(Cell::new(0usize));
    let var_live = Rc::new(Cell::new(0usize));
    let mut session: Session<&'static str, VarLeaseSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(Some(b"pending-end")).expect("room");
    let req = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out } }",
      ),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op, req).expect("opens"),
      OperationKind::Subscription
    );

    struct OnlyPendingSource;
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>> for OnlyPendingSource {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        unreachable!("no field runs")
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Pending
      }
    }

    assert_eq!(session.poll_resolve(&mut OnlyPendingSource, 4), 1);
    assert_eq!(root_live.get(), 0);
    assert_eq!(var_live.get(), 1);

    if cancel_instead_of_err {
      session.cancel(op);
      assert_eq!(var_live.get(), 0);
      assert_eq!(session.live(), 0);
      assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    } else {
      session.handle_source_opened(op, Err(FieldError::new("open denied")));
      assert_eq!(
        var_live.get(),
        0,
        "OpSpace::variables must clear immediately on handle_source_opened(Err)"
      );
      assert_eq!(
        session.poll_output(&mut |got, out| {
          assert_eq!(got, op);
          assert!(matches!(out, Output::Failed(_)));
          Flow::Continue
        }),
        1
      );
      assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));
    }
  }

  // Case 3: terminal OpSpace::variables release across query Flow::Pause (Step::ToCompleting),
  // SourceFieldArguments in Session::open, sync Resolve::source Error, and idle SourceEnd::Error.
  {
    // 3a: Query Step::ToCompleting under Flow::Pause.
    let var_live = Rc::new(Cell::new(0usize));
    let mut session: Session<&'static str, VarLeaseSpace, ()> = Session::new(SessionLimits::new(4));
    let op = session.reserve(None).expect("room");
    let req = OpRequest::new(
      build_holder(&schema, "query ($b: Blob) { echo(b: $b) }"),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(None),
      (),
      OperationKinds::QUERY,
      None,
      Limits::default(),
    );
    assert_eq!(session.open(op, req).expect("opens"), OperationKind::Query);
    assert_eq!(var_live.get(), 1);

    struct SyncQuery;
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>> for SyncQuery {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        Resolution::Value(VarLeaseVal::Str("hi".to_owned()))
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        unreachable!()
      }
    }
    assert_eq!(session.poll_resolve(&mut SyncQuery, 4), 1);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Next(_)));
        Flow::Pause
      }),
      1
    );
    assert_eq!(
      var_live.get(),
      0,
      "query variables must clear immediately on Step::ToCompleting under Flow::Pause"
    );
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op);
        assert!(matches!(out, Output::Complete));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op)));

    // 3b: SourceFieldArguments in Session::open clears variables and root immediately.
    let root_live = Rc::new(Cell::new(0usize));
    let vars_null = read_json(r#"{"b":"x","n":null}"#, DEFAULT_MAX_DEPTH).expect("valid JSON");
    let vars_null_root = vars_null.root();
    let op2 = session.reserve(None).expect("room");
    let req2 = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out } }",
      ),
      None,
      &vars_null_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op2, req2).expect("opens into PendingFailed"),
      OperationKind::Subscription
    );
    assert_eq!(root_live.get(), 0);
    assert_eq!(var_live.get(), 0);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op2);
        assert!(matches!(out, Output::Failed(_)));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op2)));

    // 3c: Synchronous Resolve::source -> Resolution::Error clears root and variables immediately.
    let op3 = session.reserve(None).expect("room");
    let req3 = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out } }",
      ),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op3, req3).expect("opens"),
      OperationKind::Subscription
    );
    struct SyncErrSource;
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>> for SyncErrSource {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        unreachable!()
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Error(FieldError::new("sync source error"))
      }
    }
    assert_eq!(session.poll_resolve(&mut SyncErrSource, 4), 1);
    assert_eq!(root_live.get(), 0);
    assert_eq!(var_live.get(), 0);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op3);
        assert!(matches!(out, Output::Failed(_)));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op3)));

    // 3d: Idle SourceEnd::Error clears variables immediately before Output::Failed.
    let op4 = session.reserve(None).expect("room");
    let req4 = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out } }",
      ),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op4, req4).expect("opens"),
      OperationKind::Subscription
    );
    struct SyncOkSource;
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>> for SyncOkSource {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        unreachable!()
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }
    assert_eq!(session.poll_resolve(&mut SyncOkSource, 4), 1);
    assert_eq!(root_live.get(), 0);
    assert_eq!(var_live.get(), 1);
    session.handle_source_ended(op4, SourceEnd::Error(FieldError::new("idle err")));
    assert_eq!(var_live.get(), 0);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op4);
        assert!(matches!(out, Output::Failed(_)));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op4)));

    // 3e: Step::ToFailed under Flow::Pause clears variables immediately after Next before Failed.
    let op5 = session.reserve(None).expect("room");
    let req5 = OpRequest::new(
      build_holder(
        &schema,
        "subscription ($b: Blob, $n: Int = 1) { ticks(b: $b, n: $n) { out(b: $b) } }",
      ),
      None,
      &vars_ok_root,
      VarLeaseSpace {
        var_live: Rc::clone(&var_live),
      },
      VarLeaseVal::Obj(Some(Lease::acquire_exclusive(&root_live))),
      (),
      OperationKinds::ALL,
      None,
      Limits::default(),
    );
    assert_eq!(
      session.open(op5, req5).expect("opens"),
      OperationKind::Subscription
    );
    struct SyncSubEvent;
    impl Resolve<'static, &'static str, VarLeaseSpace, (), Owned<&'static str>> for SyncSubEvent {
      fn field(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        field: &FieldRequest<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<VarLeaseVal> {
        match field.name() {
          "ticks" => Resolution::Value(VarLeaseVal::Obj(None)),
          "out" => Resolution::Value(VarLeaseVal::Str("ev".to_owned())),
          other => panic!("unexpected field {other}"),
        }
      }
      fn source(
        &mut self,
        _: &mut FieldCx<'_, &'static str, VarLeaseSpace, ()>,
        _: &SourceField<'_, 'static, &'static str, VarLeaseVal, Owned<&'static str>>,
      ) -> Resolution<()> {
        Resolution::Value(())
      }
    }
    assert_eq!(session.poll_resolve(&mut SyncSubEvent, 4), 1);
    assert_eq!(
      session.poll_action(),
      Some(SessionAction::SourceDemand(op5))
    );
    session.handle_source_event(op5, VarLeaseVal::Obj(None));
    assert_eq!(session.poll_resolve(&mut SyncSubEvent, 4), 2);
    session.handle_source_ended(op5, SourceEnd::Error(FieldError::new("after next")));
    assert_eq!(var_live.get(), 1);
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op5);
        assert!(matches!(out, Output::Next(_)));
        Flow::Pause
      }),
      1
    );
    assert_eq!(
      var_live.get(),
      0,
      "Step::ToFailed under Flow::Pause must clear variables immediately before Output::Failed"
    );
    assert_eq!(
      session.poll_output(&mut |got, out| {
        assert_eq!(got, op5);
        assert!(matches!(out, Output::Failed(_)));
        Flow::Continue
      }),
      1
    );
    assert_eq!(session.poll_action(), Some(SessionAction::Ended(op5)));
  }
}

const ROUNDS_SDL: &str = "\
  type Query { rows: [Row] slow: String big: [Item!] } \
  type Row { now: Int later: Int fails: String! refused(x: Int!): String! } \
  type Item { a: String! b: String } \
  type Mutation { a: Strict b: Row } \
  type Strict { later: Int! } \
  type Subscription { ticks: Int }";

/// A session whose operations carry the length of the lists that [`Gathers`] answers them.
type RoundSession = Session<&'static str, TestSpace, usize>;

fn open_for_rounds(
  session: &mut RoundSession,
  schema: &Arc<Schema>,
  source: &'static str,
  rows: usize,
  max_in_flight: u32,
) -> OpId {
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();
  let ceiling = NonZeroU32::new(max_in_flight).expect("non-zero");
  let op = session.reserve(None).expect("room");
  let request = OpRequest::new(
    build_holder(schema, source),
    None,
    &vars_root,
    TestSpace::default(),
    Val::Obj(Vec::new()),
    rows,
    OperationKinds::ALL,
    None,
    Limits::default().with_max_in_flight(ceiling),
  );
  session.open(op, request).expect("opens");
  op
}

/// Answers a list, `now` and `fails` at once, and keeps the token of every other field.
#[derive(Default)]
struct Gathers {
  gathered: Vec<(String, ResolveToken)>,
}

impl Resolve<'static, &'static str, TestSpace, usize, Owned<&'static str>> for Gathers {
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, &'static str, TestSpace, usize>,
    field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<Val> {
    match field.name() {
      "rows" | "big" => Resolution::Value(Val::List(std::vec![
        Val::Obj(Vec::new());
        *cx.context()
      ])),
      "now" => Resolution::Value(Val::Int(1)),
      "fails" => Resolution::Error(FieldError::new("boom")),
      name => {
        self.gathered.push((name.to_string(), cx.token()));
        Resolution::Pending
      }
    }
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, &'static str, TestSpace, usize>,
    _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<()> {
    Resolution::Value(())
  }
}

/// A session under a driver that gathers, and that takes the actions behind each of its calls.
struct Rounds {
  schema: Arc<Schema>,
  session: RoundSession,
  resolver: Gathers,
}

impl Rounds {
  fn new() -> Self {
    let quantum = NonZeroU32::new(16).expect("non-zero");
    Self {
      schema: build_schema(ROUNDS_SDL),
      session: Session::new(SessionLimits::new(4).with_quantum(quantum)),
      resolver: Gathers::default(),
    }
  }

  fn open(&mut self, source: &'static str, rows: usize, max_in_flight: u32) -> OpId {
    open_for_rounds(&mut self.session, &self.schema, source, rows, max_in_flight)
  }

  /// Takes every action, and forgets what was abandoned.
  fn take_actions(&mut self) -> Vec<SessionAction> {
    let actions = drain_actions(&mut self.session);
    self
      .resolver
      .gathered
      .retain(|(_, token)| !actions.contains(&SessionAction::Abandon(*token)));
    actions
  }

  /// Polls once, and takes the outputs between the actions of the poll and their own. Returns how
  /// many fields were lent, and the actions.
  fn pass(&mut self, budget: usize) -> (usize, Vec<SessionAction>) {
    let lent = self.session.poll_resolve(&mut self.resolver, budget);
    let mut actions = self.take_actions();
    self.session.poll_output(&mut |_, _| Flow::Continue);
    actions.extend(self.take_actions());
    (lent, actions)
  }

  /// Makes passes while there is ready work, one at the least. Returns the actions of all.
  fn run(&mut self, budget: usize) -> Vec<SessionAction> {
    let mut actions = self.pass(budget).1;
    while self.session.has_ready_work() {
      actions.extend(self.pass(budget).1);
    }
    actions
  }

  /// The names of what is gathered, in the order lent.
  fn names(&self) -> Vec<&str> {
    let gathered = self.resolver.gathered.iter();
    gathered.map(|(name, _)| name.as_str()).collect()
  }

  /// Answers everything that is gathered, and takes the actions behind each answer. Returns those.
  fn answer(&mut self, value: &Val) -> Vec<SessionAction> {
    let mut actions = Vec::new();
    for (_, token) in mem::take(&mut self.resolver.gathered) {
      self.session.handle_resolved(token, value.clone());
      actions.extend(self.take_actions());
    }
    actions
  }
}

/// 15 and 127 rows spend a quantum and a pass exactly, so no turn of theirs ends with budget left.
#[test]
fn a_round_ends_behind_the_last_parent() {
  for (rows, lends) in [(3, 4), (15, 16), (16, 17), (32, 33), (127, 128)] {
    let mut rounds = Rounds::new();
    let op = rounds.open("{ rows { later } }", rows, 256);
    let (lent, actions) = rounds.pass(128);
    assert_eq!(lent, lends);
    assert_eq!(actions, [SessionAction::RoundOver(op)], "{rows} rows");
    assert_eq!(rounds.names().len(), rows);
    assert!(!rounds.session.has_ready_work());
  }
}

#[test]
fn a_pass_that_ends_in_a_level_ends_no_round() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later } }", 128, 256);
  assert_eq!(rounds.pass(128), (128, Vec::new()));
  assert!(rounds.session.has_ready_work());
  assert_eq!(
    rounds.pass(128),
    (1, std::vec![SessionAction::RoundOver(op)])
  );
  assert_eq!(rounds.names().len(), 128);
}

#[test]
fn the_ceiling_ends_a_round() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later } }", 250, 100);
  for level in [100, 100, 50] {
    assert_eq!(rounds.run(1_000), [SessionAction::RoundOver(op)]);
    assert_eq!(rounds.names().len(), level);
    assert_eq!(rounds.answer(&Val::Int(1)), []);
  }
  assert!(rounds.session.has_ready_output());
}

#[test]
fn a_ceiling_of_one() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later } }", 3, 1);
  for _ in 0..3 {
    assert_eq!(rounds.run(128), [SessionAction::RoundOver(op)]);
    assert_eq!(rounds.names(), ["later"]);
    assert_eq!(rounds.answer(&Val::Int(1)), []);
  }
  assert!(rounds.session.has_ready_output());
}

#[test]
fn a_late_error_ends_the_round_that_it_empties() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ slow big { a b } }", 4, 256);
  assert_eq!(rounds.pass(5), (5, Vec::new()));
  assert_eq!(rounds.names(), ["slow", "a", "b", "a"]);
  assert!(rounds.session.has_ready_work());

  // The error nulls `big`, with what is pending and what is ready below it.
  let tokens = rounds.resolver.gathered.iter().map(|(_, token)| *token);
  let tokens: Vec<ResolveToken> = tokens.collect();
  rounds
    .session
    .handle_field_error(tokens[1], FieldError::new("boom"));
  let actions = drain_actions(&mut rounds.session);
  assert_eq!(actions.len(), 3);
  assert!(actions[..2].contains(&SessionAction::Abandon(tokens[2])));
  assert!(actions[..2].contains(&SessionAction::Abandon(tokens[3])));
  assert_eq!(actions[2], SessionAction::RoundOver(op));
  assert!(!rounds.session.has_ready_work());
}

#[test]
fn a_round_ends_behind_its_abandonments() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later fails } }", 3, 256);
  assert_eq!(rounds.session.poll_resolve(&mut rounds.resolver, 128), 7);
  let later = rounds.resolver.gathered.clone();
  assert_eq!(
    rounds.take_actions(),
    [
      SessionAction::Abandon(later[0].1),
      SessionAction::Abandon(later[1].1),
      SessionAction::Abandon(later[2].1),
      SessionAction::RoundOver(op),
    ]
  );
  assert!(rounds.names().is_empty());
}

#[test]
fn a_refused_argument_ends_the_round_behind_its_abandonments() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later refused } }", 3, 256);
  assert_eq!(rounds.session.poll_resolve(&mut rounds.resolver, 128), 4);
  assert_eq!(rounds.names(), ["later", "later", "later"]);
  let later = rounds.resolver.gathered.clone();
  assert_eq!(
    rounds.take_actions(),
    [
      SessionAction::Abandon(later[0].1),
      SessionAction::Abandon(later[1].1),
      SessionAction::Abandon(later[2].1),
      SessionAction::RoundOver(op),
    ]
  );
  assert!(rounds.names().is_empty());
  assert!(!rounds.session.has_ready_work());
  assert!(rounds.session.has_ready_output());

  // The refusal alone in the next turn lends nothing, abandons its sibling, and ends the round.
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later refused } }", 1, 256);
  assert_eq!(rounds.pass(2), (2, Vec::new()));
  assert_eq!(rounds.names(), ["later"]);
  assert!(rounds.session.has_ready_work());
  let later = rounds.resolver.gathered[0].1;
  assert_eq!(rounds.session.poll_resolve(&mut rounds.resolver, 128), 0);
  assert_eq!(
    rounds.take_actions(),
    [SessionAction::Abandon(later), SessionAction::RoundOver(op)]
  );
  assert!(rounds.names().is_empty());
  assert!(!rounds.session.has_ready_work());
  assert!(rounds.session.has_ready_output());
}

#[test]
fn each_operation_ends_its_own_round() {
  let mut rounds = Rounds::new();
  let gathers = rounds.open("{ rows { later } }", 40, 256);
  let answers = rounds.open("{ rows { now } }", 300, 256);
  assert_eq!(
    rounds.pass(128),
    (128, std::vec![SessionAction::RoundOver(gathers)])
  );
  assert_eq!(rounds.names().len(), 40);
  assert!(rounds.session.has_ready_work());
  assert_eq!(rounds.pass(128), (128, Vec::new()));
  assert!(rounds.session.has_ready_work());
  assert_eq!(
    rounds.pass(128),
    (86, std::vec![SessionAction::Ended(answers)])
  );
}

#[test]
fn what_is_answered_at_once_ends_no_round() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { now } }", 40, 256);
  assert_eq!(rounds.pass(128), (41, std::vec![SessionAction::Ended(op)]));
}

#[test]
fn a_mutation_has_a_round_for_each_root_field() {
  let mut rounds = Rounds::new();
  let op = rounds.open("mutation { a { later } b { later } }", 0, 256);
  for name in ["a", "later", "b", "later"] {
    assert_eq!(rounds.run(128), [SessionAction::RoundOver(op)]);
    assert_eq!(rounds.names(), [name]);
    assert_eq!(rounds.answer(&Val::Obj(Vec::new())), []);
  }
  assert_eq!(rounds.run(128), [SessionAction::Ended(op)]);
}

#[test]
fn a_level_given_up_gives_way_to_the_next_root_field() {
  let mut rounds = Rounds::new();
  let op = rounds.open("mutation { a { later } b { later } }", 0, 256);
  assert_eq!(rounds.run(128), [SessionAction::RoundOver(op)]);
  assert_eq!(rounds.answer(&Val::Obj(Vec::new())), []);
  assert_eq!(rounds.run(128), [SessionAction::RoundOver(op)]);

  let (name, later) = rounds.resolver.gathered.pop().expect("`later` is pending");
  assert_eq!(name, "later");
  rounds
    .session
    .handle_field_error(later, FieldError::new("boom"));
  assert_eq!(rounds.take_actions(), []);
  assert!(rounds.session.has_ready_work());
  assert_eq!(
    rounds.pass(128),
    (1, std::vec![SessionAction::RoundOver(op)])
  );
  assert_eq!(rounds.names(), ["b"]);
}

#[test]
fn each_event_has_its_rounds() {
  let mut rounds = Rounds::new();
  let op = rounds.open("subscription { ticks }", 0, 256);
  assert_eq!(rounds.run(128), [SessionAction::SourceDemand(op)]);
  for event in 0..2 {
    rounds.session.handle_source_event(op, Val::Int(event));
    assert_eq!(rounds.run(128), [SessionAction::RoundOver(op)]);
    assert_eq!(rounds.names(), ["ticks"]);
    assert_eq!(rounds.answer(&Val::Int(event)), []);
    assert_eq!(rounds.run(128), [SessionAction::SourceDemand(op)]);
  }
}

#[test]
fn a_round_ends_for_no_operation_that_is_gone() {
  let mut rounds = Rounds::new();
  let op = rounds.open("{ rows { later } }", 3, 256);
  assert_eq!(rounds.session.poll_resolve(&mut rounds.resolver, 128), 4);
  assert_eq!(rounds.session.actions, [SessionAction::RoundOver(op)]);
  rounds.session.cancel(op);
  assert_eq!(rounds.take_actions(), [SessionAction::Ended(op)]);
}

const WALK_SDL: &str = "\
  type Query { a: Node b: Node } \
  type Mutation { a: Node b: Node } \
  type Subscription { tick: Node } \
  type Node { now: Int later: Int bad: Int! node: Node nodes: [Node] strict: [Node!]! }";

/// An xorshift generator, so that a seed makes the same walk everywhere.
struct Random(u64);

impl Random {
  fn new(seed: u64) -> Self {
    Self((seed + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15))
  }

  fn below(&mut self, bound: usize) -> usize {
    self.0 ^= self.0 << 13;
    self.0 ^= self.0 >> 7;
    self.0 ^= self.0 << 17;
    (self.0 >> 32) as usize % bound
  }

  fn one_in(&mut self, bound: usize) -> bool {
    self.below(bound) == 0
  }

  /// Writes the selection of a `Node`, with at most `below` levels of `Node`s under it.
  fn write_node(&mut self, out: &mut String, below: usize) {
    let start = out.len();
    for name in ["now", "later", "bad", "node", "nodes", "strict"] {
      let holds_nodes = matches!(name, "node" | "nodes" | "strict");
      if (holds_nodes && below == 0) || self.one_in(2) {
        continue;
      }
      out.push(' ');
      out.push_str(name);
      if holds_nodes {
        out.push_str(" {");
        self.write_node(out, below - 1);
        out.push_str(" }");
      }
    }
    if out.len() == start {
      out.push_str(" later");
    }
  }

  fn write_operation(&mut self) -> String {
    let (kind, roots): (_, &[_]) = match self.below(3) {
      0 => ("query", &["a", "b"]),
      1 => ("mutation", &["a", "b"]),
      _ => ("subscription", &["tick"]),
    };
    let mut out = String::from(kind);
    out.push_str(" {");
    for root in &roots[..1 + self.below(roots.len())] {
      out.push(' ');
      out.push_str(root);
      out.push_str(" {");
      self.write_node(&mut out, 3);
      out.push_str(" }");
    }
    out.push_str(" }");
    out
  }

  /// An answer for the field `name`.
  fn value(&mut self, name: &str) -> Val {
    match name {
      "now" | "later" | "bad" => Val::Int(1),
      "nodes" | "strict" => Val::List(std::vec![Val::Obj(Vec::new()); 1 + self.below(3)]),
      _ => Val::Obj(Vec::new()),
    }
  }
}

/// Makes `source` last as long as a document's text must, and reachable, so that it is no leak.
fn keep_source(source: String) -> &'static str {
  static KEPT: Mutex<Vec<&'static str>> = Mutex::new(Vec::new());
  let source: &'static str = source.leak();
  KEPT.lock().expect("nothing panics with it").push(source);
  source
}

/// The resolver of a [`Walk`]: it answers at once, or gathers, as its seed says.
struct WalkResolver {
  random: Random,
  gathered: Vec<(OpId, String, ResolveToken)>,
  /// The operations that left a field pending and have heard of no end of a round since.
  owes: Vec<OpId>,
  /// The operations whose round is over, and that had no answer and no event since.
  rested: Vec<OpId>,
}

impl Resolve<'static, &'static str, TestSpace, usize, Owned<&'static str>> for WalkResolver {
  fn field(
    &mut self,
    cx: &mut FieldCx<'_, &'static str, TestSpace, usize>,
    field: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<Val> {
    let op = cx.op();
    assert!(
      !self.rested.contains(&op),
      "a field is lent behind the end of its round, and no answer has come"
    );
    let name = field.name();
    let at_once = match name {
      "now" => true,
      "later" => false,
      "bad" if self.random.one_in(3) => return Resolution::Error(FieldError::new("boom")),
      _ => self.random.one_in(2),
    };
    if at_once {
      return Resolution::Value(self.random.value(name));
    }
    if !self.owes.contains(&op) {
      self.owes.push(op);
    }
    self.gathered.push((op, name.to_string(), cx.token()));
    Resolution::Pending
  }

  fn source(
    &mut self,
    _: &mut FieldCx<'_, &'static str, TestSpace, usize>,
    _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
  ) -> Resolution<()> {
    Resolution::Value(())
  }
}

/// One call of a [`Walk`]: a field of an operation, for all its gathered parents.
struct WalkCall {
  op: OpId,
  name: String,
  parents: VecDeque<ResolveToken>,
}

/// A connection under a driver that gathers, where the seed says what happens next.
struct Walk {
  session: RoundSession,
  resolver: WalkResolver,
  /// Whether the driver puts all answers of a call in before it takes the actions, and takes all of
  /// those before it sends. The other driver takes them behind each answer, and sends as it reads.
  batches: bool,
  live: Vec<OpId>,
  demands: Vec<OpId>,
  calls: Vec<WalkCall>,
  /// The parents that the call in hand has still to answer.
  answering: VecDeque<ResolveToken>,
  rounds: usize,
  abandoned: usize,
}

impl Walk {
  fn new(schema: &Arc<Schema>, seed: u64) -> Self {
    let batches = seed % 2 == 1;
    let max_in_flight = [1, 3, 256][(seed / 2 % 3) as usize];
    let quantum = [1, 16][(seed / 6 % 2) as usize];
    let quantum = NonZeroU32::new(quantum).expect("non-zero");
    let mut random = Random::new(seed);
    let mut session = Session::new(SessionLimits::new(2).with_quantum(quantum));
    let live = (0..=seed / 12 % 2)
      .map(|_| {
        let source = keep_source(random.write_operation());
        open_for_rounds(&mut session, schema, source, 0, max_in_flight)
      })
      .collect();
    Self {
      session,
      resolver: WalkResolver {
        random,
        gathered: Vec::new(),
        owes: Vec::new(),
        rested: Vec::new(),
      },
      batches,
      live,
      demands: Vec::new(),
      calls: Vec::new(),
      answering: VecDeque::new(),
      rounds: 0,
      abandoned: 0,
    }
  }

  fn run(&mut self) {
    for _ in 0..1_000_000 {
      if self.live.is_empty() {
        assert!(self.calls.is_empty() && self.resolver.gathered.is_empty());
        assert_eq!(self.session.live(), 0);
        return;
      }
      let mut next: Vec<fn(&mut Self)> = Vec::new();
      if self.session.has_ready_work() {
        next.push(Self::pass);
      }
      if self.session.has_ready_output() {
        next.push(Self::read);
      }
      if !self.calls.is_empty() {
        next.push(Self::answer);
      }
      if !self.demands.is_empty() {
        next.push(Self::event);
      }
      assert!(!next.is_empty(), "an operation waits for nobody");
      if self.resolver.random.one_in(100) {
        self.cancel();
        self.take_actions();
      } else {
        next[self.resolver.random.below(next.len())](self);
      }
    }
    panic!("the operations do not end");
  }

  /// A poll, with what can come between it and its actions.
  fn pass(&mut self) {
    let budget = [1, 2, 5, 16, 128][self.resolver.random.below(5)];
    let lent = self.session.poll_resolve(&mut self.resolver, budget);
    assert!(lent > 0, "there was ready work, and a pass lent nothing");
    if self.resolver.random.one_in(50) {
      self.cancel();
    }
    if self.resolver.random.one_in(2) {
      self.take_outputs();
    }
    self.take_actions();
  }

  fn read(&mut self) {
    self.take_outputs();
    self.take_actions();
  }

  /// Answers one of the calls whole. No parent of it fails, or the first, or the last, or both.
  fn answer(&mut self) {
    let index = self.resolver.random.below(self.calls.len());
    let WalkCall { op, name, parents } = self.calls.swap_remove(index);
    let first = parents.front().copied();
    let last = parents.back().copied();
    let fails = [
      first.filter(|_| self.resolver.random.one_in(2)),
      last.filter(|_| self.resolver.random.one_in(2)),
    ];
    self.answering = parents;
    while let Some(token) = self.answering.pop_front() {
      self.resolver.rested.retain(|rested| *rested != op);
      if fails.contains(&Some(token)) {
        self
          .session
          .handle_field_error(token, FieldError::new("boom"));
      } else {
        let value = self.resolver.random.value(&name);
        self.session.handle_resolved(token, value);
      }
      if !self.batches {
        self.take_actions();
      }
    }
    self.take_actions();
  }

  /// Answers one of the demands, with an event or with the end of the stream.
  fn event(&mut self) {
    let index = self.resolver.random.below(self.demands.len());
    let op = self.demands.swap_remove(index);
    if self.resolver.random.one_in(3) {
      self.session.handle_source_ended(op, SourceEnd::Complete);
    } else {
      self.resolver.rested.retain(|rested| *rested != op);
      self.session.handle_source_event(op, Val::Obj(Vec::new()));
    }
    self.take_actions();
  }

  fn cancel(&mut self) {
    let index = self.resolver.random.below(self.live.len());
    let op = self.live.swap_remove(index);
    self.session.cancel(op);
  }

  fn take_outputs(&mut self) {
    let pauses = self.resolver.random.one_in(2);
    let live = &mut self.live;
    self.session.poll_output(&mut |op, output| {
      if !output.is_next() {
        live.retain(|other| *other != op);
      }
      if pauses { Flow::Pause } else { Flow::Continue }
    });
  }

  fn take_actions(&mut self) {
    let mut over = Vec::new();
    let mut sent = Vec::new();
    while let Some(action) = self.session.poll_action() {
      match action {
        SessionAction::Abandon(token) => {
          assert!(
            !sent.contains(&token),
            "a call went out with a field that was given up"
          );
          self.abandoned += 1;
          self
            .resolver
            .gathered
            .retain(|(_, _, gathered)| *gathered != token);
          self.answering.retain(|parent| *parent != token);
          for call in &mut self.calls {
            call.parents.retain(|parent| *parent != token);
          }
          self.calls.retain(|call| !call.parents.is_empty());
        }
        SessionAction::RoundOver(op) => {
          assert!(
            self.live.contains(&op),
            "a round ends for an operation that is gone"
          );
          let owes = self.resolver.owes.iter().position(|owes| *owes == op);
          let owes = owes.expect("a round ends, and nothing was left pending since the last one");
          self.resolver.owes.swap_remove(owes);
          self.rounds += 1;
          if self.batches {
            over.push(op);
          } else {
            self.resolver.rested.push(op);
            self.send(op, &mut sent);
          }
        }
        SessionAction::SourceDemand(op) => self.demands.push(op),
        SessionAction::Ended(op) => {
          self.resolver.gathered.retain(|(of, _, _)| *of != op);
          self.demands.retain(|of| *of != op);
          self.calls.retain(|call| call.op != op);
        }
      }
    }
    for op in over {
      self.send(op, &mut sent);
    }
    for &(op, _, _) in &self.resolver.gathered {
      let has_work = self.session.slots.get(op).is_some()
        && match &self.session.ops[op.index() as usize] {
          SlotState::Open(active) => match active.state {
            OpState::Executing | OpState::Streaming { .. } => {
              active.executor.has_ready_resolve(active.queued_abandoned)
            }
            _ => false,
          },
          SlotState::Empty | SlotState::Reserved(_) => false,
        };
      assert!(
        has_work,
        "an operation has no ready work, and something of it is gathered that nobody will send"
      );
    }
  }

  /// Sends what is gathered of `op`, in one call for each field.
  fn send(&mut self, op: OpId, sent: &mut Vec<ResolveToken>) {
    let gathered = mem::take(&mut self.resolver.gathered);
    let mut calls: BTreeMap<String, VecDeque<ResolveToken>> = BTreeMap::new();
    for (of, name, token) in gathered {
      if of == op {
        sent.push(token);
        calls.entry(name).or_default().push_back(token);
      } else {
        self.resolver.gathered.push((of, name, token));
      }
    }
    let calls = calls.into_iter();
    self
      .calls
      .extend(calls.map(|(name, parents)| WalkCall { op, name, parents }));
  }
}

/// Says the seed of a walk that panics, in an assertion of the session as well.
struct SaysSeed(u64);

impl Drop for SaysSeed {
  fn drop(&mut self) {
    if std::thread::panicking() {
      std::eprintln!("the walk of seed {} failed", self.0);
    }
  }
}

/// No round is left open when nothing more is lent, and none ends early, twice, for an operation
/// that is gone, or in front of an abandonment.
#[test]
fn every_round_is_whole_and_ends() {
  let schema = build_schema(WALK_SDL);
  let seeds = if cfg!(miri) { 24 } else { 2_000 };
  let mut met = [(0, 0); 2];
  for seed in 0..seeds {
    let _seed = SaysSeed(seed);
    let mut walk = Walk::new(&schema, seed);
    walk.run();
    let (rounds, abandoned) = &mut met[usize::from(walk.batches)];
    *rounds += walk.rounds;
    *abandoned += walk.abandoned;
  }
  for (rounds, abandoned) in met {
    assert!(rounds > 0 && abandoned > 0, "the walk met too little");
  }
}

/// Unwinding in a parked parent value's destructor during `drain_abandoned` does not lose the
/// pending `RoundOver` obligation for a field that already returned `Resolution::Pending`.
#[test]
fn unwind_during_parked_root_drop_preserves_round_over() {
  use std::{
    panic::{AssertUnwindSafe, catch_unwind},
    sync::atomic::{AtomicBool, AtomicUsize, Ordering},
  };

  #[derive(Clone, Debug)]
  enum DropVal {
    Root { _guard: Arc<PanicOnceOnDrop> },
    Null,
  }

  #[derive(Debug)]
  struct PanicOnceOnDrop {
    armed: AtomicBool,
    dropped: AtomicUsize,
  }

  impl Drop for PanicOnceOnDrop {
    fn drop(&mut self) {
      self.dropped.fetch_add(1, Ordering::SeqCst);
      if self.armed.swap(false, Ordering::SeqCst) {
        panic!("root value destructor panicked once");
      }
    }
  }

  #[derive(Default)]
  struct DropSpace;

  impl Build for DropSpace {
    type Value = DropVal;

    fn null(&mut self) -> DropVal {
      DropVal::Null
    }
    fn int(&mut self, _: i32) -> DropVal {
      DropVal::Null
    }
    fn float(&mut self, _: f64) -> DropVal {
      DropVal::Null
    }
    fn string(&mut self, _: &str) -> DropVal {
      DropVal::Null
    }
    fn boolean(&mut self, _: bool) -> DropVal {
      DropVal::Null
    }
    fn enum_value(&mut self, _: &str) -> DropVal {
      DropVal::Null
    }
    fn list(&mut self, _: Vec<DropVal>) -> DropVal {
      DropVal::Null
    }
    fn object(&mut self, _: Vec<(&str, DropVal)>) -> DropVal {
      DropVal::Null
    }
    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<DropVal, Refusal> {
      Ok(DropVal::Null)
    }
    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<DropVal, Refusal> {
      Ok(DropVal::Null)
    }
  }

  impl Space for DropSpace {
    fn is_null(&self, value: &DropVal) -> bool {
      matches!(value, DropVal::Null)
    }
    fn as_bool(&self, _: &DropVal) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, _: &'a DropVal) -> Option<&'a str> {
      None
    }
    fn list_len(&self, _: &DropVal) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &DropVal, _: usize) -> DropVal {
      DropVal::Null
    }
    fn type_name<'a>(&'a self, _: &'a DropVal) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: DropVal, _: Leaf<'_>) -> Option<DropVal> {
      Some(value)
    }
  }

  struct DeferResolver {
    saved: Vec<ResolveToken>,
  }

  impl Resolve<'static, &'static str, DropSpace, (), Owned<&'static str>> for DeferResolver {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, DropSpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, DropVal, Owned<&'static str>>,
    ) -> Resolution<DropVal> {
      self.saved.push(cx.token());
      Resolution::Pending
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, DropSpace, ()>,
      _: &SourceField<'_, 'static, &'static str, DropVal, Owned<&'static str>>,
    ) -> Resolution<()> {
      unreachable!("query operation has no subscription source")
    }
  }

  let schema = build_schema("type Query { a: String }");
  let holder = build_holder(&schema, "{ a }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  let mut session: Session<&'static str, DropSpace, ()> = Session::new(SessionLimits::new(4));
  let op = session.reserve(None).expect("reserve op");

  let root = DropVal::Root {
    _guard: Arc::new(PanicOnceOnDrop {
      armed: AtomicBool::new(true),
      dropped: AtomicUsize::new(0),
    }),
  };

  let req = OpRequest::new(
    holder,
    None,
    &vars_root,
    DropSpace,
    root,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  session.open(op, req).expect("open op");

  let mut resolver = DeferResolver { saved: Vec::new() };
  let first_poll = catch_unwind(AssertUnwindSafe(|| session.poll_resolve(&mut resolver, 4)));
  assert!(
    first_poll.is_err(),
    "root destructor should panic once during poll_resolve"
  );
  assert_eq!(resolver.saved.len(), 1, "field `a` was deferred");

  let mut actions = Vec::new();
  while let Some(action) = session.poll_action() {
    actions.push(action);
  }
  // A subsequent `poll_resolve` settles the operation and emits the preserved `RoundOver`.
  let second_lent = session.poll_resolve(&mut resolver, 4);
  assert_eq!(second_lent, 0);
  while let Some(action) = session.poll_action() {
    actions.push(action);
  }
  assert_eq!(actions, vec![SessionAction::RoundOver(op)]);
  assert_eq!(session.live(), 1);
  assert!(!session.has_ready_work());
  assert!(!session.has_ready_output());
}
