#![cfg(feature = "std")]

use core::{
  num::NonZeroU32,
  panic::AssertUnwindSafe,
  sync::atomic::{AtomicUsize, Ordering},
};
use std::{panic::catch_unwind, sync::Arc};

use graphql_proto::{
  Executor, Leaf, Limits, Owned, Values,
  coerce::{Build, Input, Literal, Refusal},
  json::{DEFAULT_MAX_DEPTH, read as read_json},
  session::{
    Flow, OpRequest, OperationKinds, Output, ReserveRefusal, Session, SessionAction, SessionLimits,
    Space,
  },
};
use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{
      Alias, Described, ExecutableDefinition, ExecutableDocument, Field, Leaf as AstLeaf, Name,
      Nested, OperationDefinition, Selection, SelectionSet, TypeSystemDocument,
    },
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser, SimpleSpan},
};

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

// ---------------------------------------------------------------------------
// Finding #7 (high): unmetered `name_key` scans over a long alias repeat once
// per list element even after the visit budget is too small to intern it.
// ---------------------------------------------------------------------------

#[derive(Clone, Debug)]
struct TrackedSource {
  bytes: Vec<u8>,
  reads: Arc<AtomicUsize>,
}

impl TrackedSource {
  fn untracked(text: &str) -> Self {
    Self {
      bytes: text.as_bytes().to_vec(),
      reads: Arc::new(AtomicUsize::new(0)),
    }
  }

  fn tracked(bytes: Vec<u8>, reads: Arc<AtomicUsize>) -> Self {
    Self { bytes, reads }
  }
}

impl AsRef<[u8]> for TrackedSource {
  fn as_ref(&self) -> &[u8] {
    self.reads.fetch_add(1, Ordering::Relaxed);
    &self.bytes
  }
}

impl AstLeaf for TrackedSource {}

#[derive(Clone, Debug)]
enum ListVal {
  Root,
  Items(usize),
  Item,
}

struct ListSpace;

impl Values for ListSpace {
  type Value = ListVal;

  fn is_null(&self, _: &ListVal) -> bool {
    false
  }

  fn as_bool(&self, _: &ListVal) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, _: &'a ListVal) -> Option<&'a str> {
    None
  }

  fn list_len(&self, value: &ListVal) -> Option<usize> {
    match value {
      ListVal::Items(n) => Some(*n),
      _ => None,
    }
  }

  fn list_item(&mut self, _: &ListVal, _: usize) -> ListVal {
    ListVal::Item
  }

  fn type_name<'a>(&'a self, _: &'a ListVal) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: ListVal, _: Leaf<'_>) -> Option<ListVal> {
    Some(value)
  }

  fn variable(&mut self, _: &str) -> Option<ListVal> {
    None
  }
}

#[test]
fn evidence_http_07_alias_name_key_unmetered_across_list_elements() {
  let schema = build_schema("type Query { xs: [Item] } type Item { v: String }");

  let alias_len: usize = 4_096;
  let list_len: usize = 50;
  let visit_budget: u32 = 60;

  let alias_reads = Arc::new(AtomicUsize::new(0));
  let span = SimpleSpan::new(0, 1);

  let alias = Alias::new(
    span,
    Name::new(
      span,
      TrackedSource::tracked(vec![b'a'; alias_len], Arc::clone(&alias_reads)),
    ),
  );
  let inner_field = Field::new(
    span,
    Some(alias),
    Name::new(span, TrackedSource::untracked("v")),
    None,
    None,
    None,
  );
  let inner_set = SelectionSet::new(span, Nested::new(vec![Selection::Field(inner_field)]));

  let outer_field = Field::new(
    span,
    None,
    Name::new(span, TrackedSource::untracked("xs")),
    None,
    None,
    Some(inner_set),
  );
  let root_set = SelectionSet::new(span, Nested::new(vec![Selection::Field(outer_field)]));
  let def = Described::new(
    span,
    None,
    ExecutableDefinition::Operation(OperationDefinition::Shorthand(root_set)),
  );
  let document: ExecutableDocument<TrackedSource> = ExecutableDocument::new(span, vec![def]);

  let limits = Limits::new().with_max_selection_visits(NonZeroU32::new(visit_budget).unwrap());
  let mut space = ListSpace;
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, ListVal::Root)
    .expect("root query starts within visit budget");

  let req_id = executor
    .poll_resolve(&mut space)
    .expect("xs field request offered")
    .id();
  executor.handle_resolved(&mut space, req_id, ListVal::Items(list_len));

  let response = executor.poll_response().expect("response ready");
  let reads = alias_reads.load(Ordering::Relaxed);
  let bytes_exposed = reads * alias_len;
  let error_count = response.error_count();

  eprintln!(
    "EVIDENCE http#7: alias_len={alias_len}, list_len={list_len}, \
     max_selection_visits={visit_budget} => alias_reads={reads}, \
     alias_bytes_exposed={bytes_exposed}, response_errors={error_count} \
     (expected alias_reads <= 1 once visit budget is exhausted)"
  );

  assert!(
    reads <= 1,
    "unmetered name_key scanned {alias_len}-byte alias {reads} times \
     ({bytes_exposed} bytes total) under max_selection_visits={visit_budget}"
  );
}

// ---------------------------------------------------------------------------
// Shared minimal Session space for #11 and #12
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq)]
enum SimpleVal {
  Null,
}

#[derive(Default)]
struct SimpleSpace;

impl Build for SimpleSpace {
  type Value = SimpleVal;

  fn null(&mut self) -> SimpleVal {
    SimpleVal::Null
  }

  fn int(&mut self, _: i32) -> SimpleVal {
    SimpleVal::Null
  }

  fn float(&mut self, _: f64) -> SimpleVal {
    SimpleVal::Null
  }

  fn string(&mut self, _: &str) -> SimpleVal {
    SimpleVal::Null
  }

  fn boolean(&mut self, _: bool) -> SimpleVal {
    SimpleVal::Null
  }

  fn enum_value(&mut self, _: &str) -> SimpleVal {
    SimpleVal::Null
  }

  fn list(&mut self, _: Vec<SimpleVal>) -> SimpleVal {
    SimpleVal::Null
  }

  fn object(&mut self, _: Vec<(&str, SimpleVal)>) -> SimpleVal {
    SimpleVal::Null
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<SimpleVal, Refusal> {
    Ok(SimpleVal::Null)
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<SimpleVal, Refusal> {
    Ok(SimpleVal::Null)
  }
}

impl Space for SimpleSpace {
  fn is_null(&self, _: &SimpleVal) -> bool {
    true
  }

  fn as_bool(&self, _: &SimpleVal) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, _: &'a SimpleVal) -> Option<&'a str> {
    None
  }

  fn list_len(&self, _: &SimpleVal) -> Option<usize> {
    None
  }

  fn list_item(&mut self, _: &SimpleVal, _: usize) -> SimpleVal {
    SimpleVal::Null
  }

  fn type_name<'a>(&'a self, _: &'a SimpleVal) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: SimpleVal, _: Leaf<'_>) -> Option<SimpleVal> {
    Some(value)
  }
}

// ---------------------------------------------------------------------------
// Finding #11 (medium): `Session::cancel` drops active state before queueing
// `SessionAction::Ended(op)`, permanently losing `Ended` if Drop panics.
// ---------------------------------------------------------------------------

struct PanicOnDrop(bool);

impl Drop for PanicOnDrop {
  fn drop(&mut self) {
    if self.0 {
      panic!("context drop panicked during Session::cancel");
    }
  }
}

#[test]
fn evidence_http_11_cancel_drop_panic_loses_ended_action() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  let mut session: Session<&'static str, SimpleSpace, PanicOnDrop> =
    Session::new(SessionLimits::new(2));
  let op = session.reserve(None).expect("reserve slot");
  let req = OpRequest::new(
    build_holder(&schema, "{ a }"),
    None,
    &vars_root,
    SimpleSpace,
    SimpleVal::Null,
    PanicOnDrop(true),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  session.open(op, req).expect("open operation");
  assert_eq!(session.live(), 1);

  let unwind = catch_unwind(AssertUnwindSafe(|| {
    session.cancel(op);
  }));
  assert!(unwind.is_err(), "context Drop must panic");

  let live_after = session.live();
  let action_after = session.poll_action();
  session.cancel(op);
  let action_after_retry = session.poll_action();

  let saw_ended = action_after == Some(SessionAction::Ended(op))
    || action_after_retry == Some(SessionAction::Ended(op));

  eprintln!(
    "EVIDENCE http#11: after Drop panic in cancel(op), live={live_after}, \
     poll_action={action_after:?}, retry_poll_action={action_after_retry:?} \
     (expected SessionAction::Ended(op))"
  );

  assert!(
    saw_ended,
    "SessionAction::Ended(op) was permanently lost after context Drop panicked in Session::cancel"
  );
}

// ---------------------------------------------------------------------------
// Finding #12 (medium): a panic inside `Session::poll_output`'s visitor leaves
// the executor response delivered while `OpState` remains `Executing`, wedging
// the slot permanently.
// ---------------------------------------------------------------------------

#[test]
fn evidence_http_12_poll_output_visitor_panic_leaks_slot() {
  let schema = build_schema("type Query { a: String }");
  let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
  let vars_root = vars.root();

  let mut session: Session<&'static str, SimpleSpace, ()> = Session::new(SessionLimits::new(1));
  let op = session.reserve(None).expect("reserve sole slot");
  let req = OpRequest::new(
    build_holder(&schema, "{ __typename }"),
    None,
    &vars_root,
    SimpleSpace,
    SimpleVal::Null,
    (),
    OperationKinds::QUERY,
    None,
    Limits::default(),
  );
  session.open(op, req).expect("open __typename query");
  assert!(
    session.has_ready_output(),
    "__typename response is ready immediately"
  );

  let unwind = catch_unwind(AssertUnwindSafe(|| {
    session.poll_output(&mut |_op, output| {
      if matches!(output, Output::Next(_)) {
        panic!("poll_output visitor panicked on Output::Next");
      }
      Flow::Continue
    });
  }));
  assert!(unwind.is_err(), "visitor must panic on Output::Next");

  let mut saw_complete = false;
  session.poll_output(&mut |_op, output| {
    if matches!(output, Output::Complete) {
      saw_complete = true;
    }
    Flow::Continue
  });

  let live = session.live();
  let ready_work = session.has_ready_work();
  let ready_output = session.has_ready_output();
  let action = session.poll_action();
  let reserve_next = session.reserve(None);

  eprintln!(
    "EVIDENCE http#12: after poll_output visitor panic and follow-up poll: \
     saw_complete={saw_complete}, live={live}, has_ready_work={ready_work}, \
     has_ready_output={ready_output}, poll_action={action:?}, reserve={reserve_next:?} \
     (expected slot released / Complete deliverable, not wedged live=1 ReserveRefusal::Full)"
  );

  assert!(
    live == 0 && reserve_next != Err(ReserveRefusal::Full),
    "operation slot permanently wedged after poll_output visitor panic \
     (live={live}, has_ready_work={ready_work}, has_ready_output={ready_output}, \
     reserve={reserve_next:?})"
  );
}
