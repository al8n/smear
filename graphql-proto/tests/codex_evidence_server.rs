//! Evidence tests for the server-surface findings in `graphql-proto`.
//!
//! Each test prints a single `EVIDENCE server#N: ...` line and asserts the expected contract
//! behavior so a confirmed defect fails loudly with its observed measurements.

#![cfg(feature = "std")]

use core::{
  cell::Cell,
  num::{NonZeroU32, NonZeroU64},
};
use std::{
  fmt::Write as _,
  panic::{AssertUnwindSafe, catch_unwind},
  sync::{
    Arc,
    atomic::{AtomicBool, AtomicUsize, Ordering},
  },
};

use graphql_proto::{
  Executor, FieldRequest, Kind, Leaf, Limits, Node, Owned, Resource, Segment, SourceField, Values,
  coerce::{Build, Coerced, Input, Literal, Refusal},
  cost::{CostPolicy, PreparedCost, measure},
  get_operation,
  json::{DEFAULT_MAX_DEPTH, Json, read as read_json, write_response_with},
  session::{
    FieldCx, OpRequest, OperationKinds, Resolution, Resolve, ResolveToken, Session, SessionAction,
    SessionLimits, Space,
  },
};
use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{
      Described, ExecutableDefinition, ExecutableDocument, Field, Leaf as AstLeaf, Name,
      OperationDefinition, Selection, SelectionSet, TypeSystemDocument,
    },
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};
use tokora::SimpleSpan;

fn parse_schema(sdl: &str) -> Schema {
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .expect("fixture SDL parses");
  Schema::build(&document).expect("fixture SDL builds")
}

fn parse_query(source: &str) -> ExecutableDocument<&str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(source)
  .expect("fixture query parses")
}

fn parse_static_query(source: &'static str) -> ExecutableDocument<&'static str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&'static str>,
    GraphqlErrors<&'static str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(source)
  .expect("fixture query parses")
}

// ============================================================================
// Finding #1 [high]: List rollback permits quadratic collection attempts under
// a six-visit budget (demonstrated on a small M x N size by counting).
// ============================================================================

#[test]
fn server_1_list_rollback_repeats_collections_past_visit_budget() {
  const OUTER_LEN: usize = 16;
  const INNER_LEN: usize = 16;
  const MAX_VISITS: u32 = 6;
  // Root (1) + `xs` (1) + `OUTER_LEN` outer-list element slots (16) = 18 slots occupied before
  // each inner list begins. Giving `OUTER_LEN + 2 + (INNER_LEN - 1)` = 33 slots lets each inner
  // list allocate `INNER_LEN - 1` = 15 row slots (each failing collection on 0 visits left), then
  // hit the slot ceiling on element 15 and roll back all 15 row slots + their errors so the next
  // outer element repeats the same 15 row collection attempts.
  const MAX_SLOTS: u32 = (OUTER_LEN + 2 + (INNER_LEN - 1)) as u32;

  #[derive(Clone, Copy, Debug)]
  enum Val {
    Root,
    OuterList,
    InnerList,
    Row,
  }

  struct CountingSpace {
    outer_items_fetched: usize,
    inner_items_fetched: usize,
  }

  impl Values for CountingSpace {
    type Value = Val;

    fn is_null(&self, _: &Val) -> bool {
      false
    }

    fn as_bool(&self, _: &Val) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
      None
    }

    fn list_len(&self, value: &Val) -> Option<usize> {
      match value {
        Val::OuterList => Some(OUTER_LEN),
        Val::InnerList => Some(INNER_LEN),
        Val::Root | Val::Row => None,
      }
    }

    fn list_item(&mut self, value: &Val, _: usize) -> Val {
      match value {
        Val::OuterList => {
          self.outer_items_fetched += 1;
          Val::InnerList
        }
        Val::InnerList => {
          self.inner_items_fetched += 1;
          Val::Row
        }
        Val::Root | Val::Row => unreachable!("only lists have elements"),
      }
    }

    fn type_name<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, value: Val, _: Leaf<'_>) -> Option<Val> {
      Some(value)
    }

    fn variable(&mut self, _: &str) -> Option<Val> {
      None
    }
  }

  let schema = parse_schema("type Query { xs: [[Row]] } type Row { k: Int }");
  let document = parse_query("{ xs { k } }");
  let limits = Limits::new()
    .with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap())
    .with_max_selection_visits(NonZeroU32::new(MAX_VISITS).unwrap());

  let mut space = CountingSpace {
    outer_items_fetched: 0,
    inner_items_fetched: 0,
  };
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Val::Root)
    .expect("operation starts under six-visit budget");

  let mut resolved_fields = 0usize;
  while let Some(req) = executor.poll_resolve(&mut space) {
    resolved_fields += 1;
    let id = req.id();
    assert_eq!(req.name(), "xs");
    executor.handle_resolved(&mut space, id, Val::OuterList);
  }

  let response = executor.poll_response().expect("response is ready");
  let error_count = response.error_count();
  let slot_budget_errors = response
    .errors()
    .filter(|err| {
      err.kind() == Kind::ExecutorBudget && err.resource() == Some(Resource::ResponseSlots)
    })
    .count();
  let outer_null_count = match response.data() {
    Node::Object(mut fields) => match fields.next() {
      Some((_, Node::List(items))) => items.filter(|(_, n)| matches!(n, Node::Null)).count(),
      _ => 0,
    },
    _ => 0,
  };

  let expected_max_inner_attempts = INNER_LEN - 1;
  eprintln!(
    "EVIDENCE server#1: max_selection_visits={MAX_VISITS} max_response_slots={MAX_SLOTS} \
     outer_len={OUTER_LEN} inner_len={INNER_LEN} resolved_fields={resolved_fields} \
     outer_items_fetched={} inner_row_attempts={} outer_nulls={outer_null_count} \
     errors={error_count} slot_budget_errors={slot_budget_errors} \
     (expected inner_row_attempts <= {expected_max_inner_attempts})",
    space.outer_items_fetched, space.inner_items_fetched,
  );

  // Under a six-visit budget, rollback must not refund work to repeat inner-row collection
  // attempts across every outer element (here 16 * 15 = 240 attempts vs <= 15).
  assert!(
    space.inner_items_fetched <= expected_max_inner_attempts,
    "rollback allowed {} inner-row collection attempts across {OUTER_LEN} outer elements \
     under max_selection_visits={MAX_VISITS} and max_response_slots={MAX_SLOTS} \
     (expected <= {expected_max_inner_attempts})",
    space.inner_items_fetched,
  );
}

// ============================================================================
// Finding #2 [medium]: An introspection refusal spends visits on unread words
// and nulls a sibling.
// ============================================================================

#[test]
fn server_2_introspection_refusal_charges_unread_words_and_nulls_sibling() {
  struct EmptySpace;

  impl Values for EmptySpace {
    type Value = ();

    fn is_null(&self, _: &()) -> bool {
      false
    }

    fn as_bool(&self, _: &()) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }

    fn list_len(&self, _: &()) -> Option<usize> {
      None
    }

    fn list_item(&mut self, _: &(), _: usize) {}

    fn type_name<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, (): (), _: Leaf<'_>) -> Option<()> {
      Some(())
    }

    fn variable(&mut self, _: &str) -> Option<()> {
      None
    }
  }

  let mut sdl = String::from(
    "interface I { x: Int @deprecated }\n\
     type A implements I { x: Int @deprecated }\n\
     type Query { i: I }\n",
  );
  for i in 0..260 {
    let _ = writeln!(sdl, "type F{i} {{ x: Int }}");
  }
  let schema = parse_schema(&sdl);
  let query = r#"{ t: __type(name: "I") { t: possibleTypes { name } fields { name } } }"#;
  let document = parse_query(query);

  let limits = Limits::new()
    .with_max_response_slots(NonZeroU32::new(4).unwrap())
    .with_max_selection_visits(NonZeroU32::new(24).unwrap());

  let mut space = EmptySpace;
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, ())
    .expect("introspection query starts");
  assert!(
    executor.poll_resolve(&mut space).is_none(),
    "pure introspection query needs no driver resolution"
  );

  let response = executor.poll_response().expect("response is ready");
  let mut rendered = String::new();
  write_response_with(&mut rendered, &response, query, |(), json: &mut Json<_>| {
    json.null()
  })
  .expect("response renders to JSON");

  let errors: Vec<(Kind, Option<Resource>, String)> = response
    .errors()
    .map(|err| (err.kind(), err.resource(), err.to_string()))
    .collect();

  let fields_is_empty_list = match response.data() {
    Node::Object(mut root) => match root.next() {
      Some((_, Node::Object(mut ty))) => ty.any(|(k, v)| {
        if k != Segment::Field("fields") {
          return false;
        }
        match v {
          Node::List(mut items) => items.next().is_none(),
          _ => false,
        }
      }),
      _ => false,
    },
    _ => false,
  };

  eprintln!(
    "EVIDENCE server#2: error_count={} errors={errors:?} fields_is_empty_list={fields_is_empty_list} \
     json={rendered} (expected 1 ResponseSlots error and data={{\"t\":{{\"t\":null,\"fields\":[]}}}})",
    errors.len(),
  );

  assert_eq!(
    errors.len(),
    1,
    "expected only the ResponseSlots refusal on `t.t`, got {} errors: {errors:?}",
    errors.len(),
  );
  assert_eq!(
    errors[0].1,
    Some(Resource::ResponseSlots),
    "expected ResponseSlots refusal, got {:?}",
    errors[0],
  );
  assert!(
    fields_is_empty_list,
    "expected sibling `fields` to resolve to `[]`, got json={rendered}",
  );
}

// ============================================================================
// Finding #3 [medium]: Unwinding during parked root drop loses the only
// `RoundOver` for a successfully deferred field.
// ============================================================================

#[test]
fn server_3_unwind_during_parked_root_drop_loses_round_over() {
  #[derive(Clone, Debug)]
  enum Val {
    Root { _drop_guard: Arc<PanicOnceOnDrop> },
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
  struct DummySpace;

  impl Build for DummySpace {
    type Value = Val;

    fn null(&mut self) -> Val {
      Val::Null
    }
    fn int(&mut self, _: i32) -> Val {
      Val::Null
    }
    fn float(&mut self, _: f64) -> Val {
      Val::Null
    }
    fn string(&mut self, _: &str) -> Val {
      Val::Null
    }
    fn boolean(&mut self, _: bool) -> Val {
      Val::Null
    }
    fn enum_value(&mut self, _: &str) -> Val {
      Val::Null
    }
    fn list(&mut self, _: Vec<Val>) -> Val {
      Val::Null
    }
    fn object(&mut self, _: Vec<(&str, Val)>) -> Val {
      Val::Null
    }
    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Val, Refusal> {
      Ok(Val::Null)
    }
    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Val, Refusal> {
      Ok(Val::Null)
    }
  }

  impl Space for DummySpace {
    fn is_null(&self, value: &Val) -> bool {
      matches!(value, Val::Null)
    }
    fn as_bool(&self, _: &Val) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
      None
    }
    fn list_len(&self, _: &Val) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &Val, _: usize) -> Val {
      Val::Null
    }
    fn type_name<'a>(&'a self, _: &'a Val) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: Val, _: Leaf<'_>) -> Option<Val> {
      Some(value)
    }
  }

  struct DeferResolver {
    saved: Vec<ResolveToken>,
  }

  impl Resolve<'static, &'static str, DummySpace, (), Owned<&'static str>> for DeferResolver {
    fn field(
      &mut self,
      cx: &mut FieldCx<'_, &'static str, DummySpace, ()>,
      _: &FieldRequest<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<Val> {
      self.saved.push(cx.token());
      Resolution::Pending
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, &'static str, DummySpace, ()>,
      _: &SourceField<'_, 'static, &'static str, Val, Owned<&'static str>>,
    ) -> Resolution<()> {
      unreachable!("query operation has no subscription source")
    }
  }

  let schema = Arc::new(parse_schema("type Query { a: String }"));
  let source = "{ a }";
  let doc = Arc::new(parse_static_query(source));
  let holder = Owned::new(schema, doc, source).expect("UTF-8 source");

  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  let mut session: Session<&'static str, DummySpace, ()> = Session::new(SessionLimits::new(4));
  let op = session.reserve(None).expect("reserve op");

  let root_drop_guard = Arc::new(PanicOnceOnDrop {
    armed: AtomicBool::new(true),
    dropped: AtomicUsize::new(0),
  });
  let root = Val::Root {
    _drop_guard: root_drop_guard,
  };

  let req = OpRequest::new(
    holder,
    None,
    &vars_root,
    DummySpace,
    root,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  session.open(op, req).expect("open op");

  let mut resolver = DeferResolver { saved: Vec::new() };
  let first_poll = catch_unwind(AssertUnwindSafe(|| session.poll_resolve(&mut resolver, 4)));
  let panicked = first_poll.is_err();

  let mut actions = Vec::new();
  while let Some(action) = session.poll_action() {
    actions.push(action);
  }
  let second_lent = session.poll_resolve(&mut resolver, 4);
  while let Some(action) = session.poll_action() {
    actions.push(action);
  }
  let live = session.live();
  let has_ready_work = session.has_ready_work();
  let has_ready_output = session.has_ready_output();
  let saw_round_over = actions.contains(&SessionAction::RoundOver(op));
  let saw_ended = actions.contains(&SessionAction::Ended(op));

  eprintln!(
    "EVIDENCE server#3: panicked={panicked} saved_tokens={} second_lent={second_lent} \
     live={live} has_ready_work={has_ready_work} has_ready_output={has_ready_output} \
     actions={actions:?} (expected RoundOver({op:?}) or Ended({op:?}))",
    resolver.saved.len(),
  );

  assert!(
    panicked,
    "root destructor should panic once during poll_resolve"
  );
  assert_eq!(
    resolver.saved.len(),
    1,
    "field `a` was deferred and token saved"
  );
  assert!(
    saw_round_over || saw_ended,
    "live deferred op {op:?} lost its RoundOver after root drop unwind: live={live}, \
     has_ready_work={has_ready_work}, has_ready_output={has_ready_output}, actions={actions:?}",
  );
}

// ============================================================================
// Finding #5 [low]: Cost classification reads a field spelling twice and can
// combine two different fields (debug panic vs release silent acceptance).
// ============================================================================

#[test]
fn server_5_cost_reads_field_spelling_twice_and_combines_fields() {
  /// A source carrier whose `AsRef<[u8]>` shifts from `__schema` on its 1st read to `mySchema`
  /// on its 2nd read, and returns `__schema` thereafter.
  struct ShiftingRootName {
    reads: Cell<usize>,
  }

  impl ShiftingRootName {
    const fn new() -> Self {
      Self {
        reads: Cell::new(0),
      }
    }
  }

  impl AsRef<[u8]> for ShiftingRootName {
    fn as_ref(&self) -> &[u8] {
      let n = self.reads.get();
      self.reads.set(n + 1);
      if n == 1 { b"mySchema" } else { b"__schema" }
    }
  }

  enum Source {
    Static(&'static [u8]),
    Shifting(ShiftingRootName),
  }

  impl AsRef<[u8]> for Source {
    fn as_ref(&self) -> &[u8] {
      match self {
        Self::Static(bytes) => bytes,
        Self::Shifting(shifting) => shifting.as_ref(),
      }
    }
  }

  impl AstLeaf for Source {}

  let span = SimpleSpan::new(0, 0);
  let static_name = |bytes: &'static [u8]| Name::new(span, Source::Static(bytes));

  let name_field = Field::new(span, None, static_name(b"name"), None, None, None);
  let types_field = Field::new(
    span,
    None,
    static_name(b"types"),
    None,
    None,
    Some(SelectionSet::new(
      span,
      vec![Selection::Field(name_field)].into(),
    )),
  );
  let root_field = Field::new(
    span,
    None,
    Name::new(span, Source::Shifting(ShiftingRootName::new())),
    None,
    None,
    Some(SelectionSet::new(
      span,
      vec![Selection::Field(types_field)].into(),
    )),
  );
  let document = ExecutableDocument::new(
    span,
    vec![Described::new(
      span,
      None,
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(SelectionSet::new(
        span,
        vec![Selection::Field(root_field)].into(),
      ))),
    )],
  );

  let schema = parse_schema(
    "type Query { mySchema: [Info] }\n\
     type Info { types: Item }\n\
     type Item { name: String }\n",
  );
  let policy = CostPolicy::new()
    .with_max_complexity(NonZeroU64::new(3).unwrap())
    .with_max_introspection_complexity(NonZeroU64::new(3).unwrap());
  let prepared = PreparedCost::new(&schema, policy);
  let op = get_operation(&document, None).expect("document has one operation");
  let vars: Coerced<()> = Coerced::new();

  let profile = if cfg!(debug_assertions) {
    "debug"
  } else {
    "release"
  };
  let outcome = catch_unwind(AssertUnwindSafe(|| {
    measure(&schema, &prepared, &document, op, &vars)
  }));

  let expected_intro_cost = 1u64 + 2u64 * (schema.types().len() as u64);
  match &outcome {
    Ok(Ok(shape)) => {
      eprintln!(
        "EVIDENCE server#5: profile={profile} outcome=Ok(depth={}, complexity={}, \
         introspection_complexity={}) schema_types={} expected=Err(refusal above ceiling 3; \
         ordinary=30, introspection={expected_intro_cost})",
        shape.depth(),
        shape.complexity(),
        shape.introspection_complexity(),
        schema.types().len(),
      );
    }
    Ok(Err(refusal)) => {
      eprintln!(
        "EVIDENCE server#5: profile={profile} outcome=Err({refusal:?}) \
         schema_types={} expected=Err(refusal above ceiling 3)",
        schema.types().len(),
      );
    }
    Err(payload) => {
      let msg = payload
        .downcast_ref::<&str>()
        .copied()
        .or_else(|| payload.downcast_ref::<String>().map(String::as_str))
        .unwrap_or("<non-string panic>");
      eprintln!(
        "EVIDENCE server#5: profile={profile} outcome=PANIC({msg:?}) \
         schema_types={} expected=Err(refusal above ceiling 3 without panic)",
        schema.types().len(),
      );
    }
  }

  let result = outcome.expect("cost::measure must not panic on a custom AsRef<[u8]> source");
  assert!(
    result.is_err(),
    "cost::measure ({profile}) accepted shifting field spelling with {result:?} under ceiling 3 \
     (ordinary mySchema costs 30; introspection __schema costs {expected_intro_cost})",
  );
}
