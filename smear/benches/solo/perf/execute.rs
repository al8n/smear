//! The execute family: draft §6 execution through `smear::proto`, which `wall_clock` reads and
//! `peak_alloc` does not.
//!
//! # What the rows reach
//!
//! Thirteen workloads, each built to put one part of the executor on its hot path:
//!
//! | row | workload | what it exercises |
//! |---|---|---|
//! | `execute_leaves` | ten thousand trivial leaf fields | the completion loop |
//! | `execute_wide` | leaf fields of a type of sixty-four fields | finding a field's row |
//! | `execute_deep` | chains of fields nesting twenty deep | position metadata, descent |
//! | `execute_fragments` | eight fragments spread into every object | the fragment table |
//! | `execute_lists` | thousand-element lists of objects | list completion |
//! | `execute_events` | a thousand subscription events, one executor | the operation's phase |
//! | `execute_introspection` | the introspection query | the meta-fields |
//! | `execute_arguments` | a literal, a variable, a nested input object | argument coercion |
//! | `execute_duplicate_keys` | each response key written four times | merged fields |
//! | `execute_abstract` | a spread on an interface, four object types | type conditions |
//! | `execute_reverse` | every request answered in reverse order | the in-flight table |
//! | `execute_null_error` | a null-propagating error under each object | `poll_abandoned` |
//! | `execute_lends` | a resolver that reads every lend | the public lends |
//!
//! Each workload is two rows, one for each source type the document is parsed from, and the name
//! ends in it:
//!
//! - `_str` parses a `&str` and keeps `&str` slices;
//! - `_bytes` parses a `bytes::Bytes` that owns the text, through GraphQL's syntactic layer, so
//!   every slice the document keeps is a `Bytes` handle on it. That is `S = Bytes`, the source an
//!   owned body arrives as.
//!
//! The two share every line of the workload, generic over the source; only the parse differs, and
//! it is outside the region.
//!
//! Each workload declares two sizes, as every row of the lane does, and the axis it doubles is the
//! one its workload can double. Nesting cannot: the syntactic parser refuses past 24 levels of
//! brackets (`smear_lexer::limits::MAX_NESTING_DEPTH`), so `execute_deep` keeps its chains twenty
//! deep and doubles how many there are, as `parse_deep_values` does for the same reason. The
//! thousand-element lists keep their length and double their number. Each row's own comment says
//! what its `n` counts.
//!
//! # One executor, started again on every iteration
//!
//! The count reads one iteration's cost over iterations `n + 1` to `3n`, and holds how far the two
//! halves of that reading disagree to a quarter of the finest line the row is read against. These
//! rows are read against the half per cent `ci/perf/run.sh` calls J1, so their bound is 0.125%, and
//! a row past it at `n` and again at `4n` is NOT MEASURED, which fails the stage. Rows that build
//! and free many heap objects in an iteration spread by up to half a per cent, because what an
//! iteration costs then depends on where the allocator's free lists left the last one. Rows that
//! keep their buffers spread by nothing.
//!
//! So every row here keeps its buffers. The schema, the document and the executor are built before
//! the region, and each iteration starts the same executor again: `start` empties every container
//! the last operation filled and keeps its capacity, and the fragment table it built survives. The
//! driver's value owns nothing, so emptying a response frees nothing, and what the driver keeps
//! between calls lives in vectors built before the region too. After the first operation, which
//! runs before the region, an iteration allocates nothing.
//!
//! That first operation is also checked: it counts what the executor offered, retired and reported,
//! and the row refuses to run if the count is not the one its workload is written to produce. A row
//! whose document quietly stopped reaching its subject would otherwise read as a steady number.
//!
//! # Written against the surface a merge-base offers too
//!
//! The lane compiles this file over the merge-base's library as well as the head's. So it names no
//! executor and no lend type, and lets inference name them, and it reads `merged()` and
//! `arguments()` through `len()` and iteration alone. The driving loop is a macro for the same
//! reason: a function would have to name the executor's type.
//!
//! No row attaches an `Extensions` map. Under `std` its keys hash with `RandomState`, whose seed
//! differs from one process to the next, and a count would read that difference.

#[cfg(smear_perf_owned_rows)]
use std::sync::Arc;
use std::{fmt::Write as _, hint::black_box};

use bytes_1::Bytes;
#[cfg(smear_perf_owned_rows)]
use smear::{
  lexer::tokora::utils::IntoComponents as _,
  proto::{
    FieldRequest, Limits, Owned, SourceField,
    coerce::{Build, Input, Literal, Refusal},
    json::{DEFAULT_MAX_DEPTH, read as read_json},
    session::{
      FieldCx, Flow, OpRequest, OperationKinds, Output, Resolution, Resolve, Session,
      SessionLimits, Space as SessionSpace,
    },
  },
};
use smear::{
  parser::{
    graphql::{Syntactic, ast::ExecutableDocument},
    layer::Parsed,
  },
  proto::{Executor, Leaf, Values},
  validator::{Budget, First, Schema, Scratch, validate_executable},
};

use crate::perf::{Family, Region, Workload, parse_executable_document, parse_sdl};

/// Unstripped-binary control for `ci/perf/run.sh`'s structural `nm` check.
///
/// Called from `wall_clock`'s `main` so release LTO/GC retains the symbol; without it, `nm`
/// running over a stripped binary would print nothing and look clean.
#[inline(never)]
pub fn perf_marker() {
  black_box(());
}

pub const WORKLOADS: &[Workload] = &[
  Workload {
    name: "execute_leaves_str",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: leaves_str,
  },
  Workload {
    name: "execute_leaves_bytes",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: leaves_bytes,
  },
  Workload {
    name: "execute_wide_str",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: wide_str,
  },
  Workload {
    name: "execute_wide_bytes",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: wide_bytes,
  },
  Workload {
    name: "execute_deep_str",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: deep_str,
  },
  Workload {
    name: "execute_deep_bytes",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: deep_bytes,
  },
  Workload {
    name: "execute_fragments_str",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: fragments_str,
  },
  Workload {
    name: "execute_fragments_bytes",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: fragments_bytes,
  },
  Workload {
    name: "execute_lists_str",
    family: Family::Execute,
    lo: 2,
    hi: 4,
    run: lists_str,
  },
  Workload {
    name: "execute_lists_bytes",
    family: Family::Execute,
    lo: 2,
    hi: 4,
    run: lists_bytes,
  },
  Workload {
    name: "execute_events_str",
    family: Family::Execute,
    lo: 1_000,
    hi: 2_000,
    run: events_str,
  },
  Workload {
    name: "execute_events_bytes",
    family: Family::Execute,
    lo: 1_000,
    hi: 2_000,
    run: events_bytes,
  },
  Workload {
    name: "execute_introspection_str",
    family: Family::Execute,
    lo: 64,
    hi: 128,
    run: introspection_str,
  },
  Workload {
    name: "execute_introspection_bytes",
    family: Family::Execute,
    lo: 64,
    hi: 128,
    run: introspection_bytes,
  },
  Workload {
    name: "execute_arguments_str",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: arguments_str,
  },
  Workload {
    name: "execute_arguments_bytes",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: arguments_bytes,
  },
  Workload {
    name: "execute_duplicate_keys_str",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: duplicate_keys_str,
  },
  Workload {
    name: "execute_duplicate_keys_bytes",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: duplicate_keys_bytes,
  },
  Workload {
    name: "execute_abstract_str",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: abstract_str,
  },
  Workload {
    name: "execute_abstract_bytes",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: abstract_bytes,
  },
  Workload {
    name: "execute_reverse_str",
    family: Family::Execute,
    lo: 1_024,
    hi: 2_048,
    run: reverse_str,
  },
  Workload {
    name: "execute_reverse_bytes",
    family: Family::Execute,
    lo: 1_024,
    hi: 2_048,
    run: reverse_bytes,
  },
  Workload {
    name: "execute_null_error_str",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: null_error_str,
  },
  Workload {
    name: "execute_null_error_bytes",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: null_error_bytes,
  },
  Workload {
    name: "execute_lends_str",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: lends_str,
  },
  Workload {
    name: "execute_lends_bytes",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: lends_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_leaves_str_owned",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::leaves_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_leaves_bytes_owned",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::leaves_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_wide_str_owned",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::wide_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_wide_bytes_owned",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::wide_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_deep_str_owned",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: owned::deep_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_deep_bytes_owned",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: owned::deep_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_fragments_str_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::fragments_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_fragments_bytes_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::fragments_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_lists_str_owned",
    family: Family::Execute,
    lo: 2,
    hi: 4,
    run: owned::lists_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_lists_bytes_owned",
    family: Family::Execute,
    lo: 2,
    hi: 4,
    run: owned::lists_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_events_str_owned",
    family: Family::Execute,
    lo: 1_000,
    hi: 2_000,
    run: owned::events_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_events_bytes_owned",
    family: Family::Execute,
    lo: 1_000,
    hi: 2_000,
    run: owned::events_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_introspection_str_owned",
    family: Family::Execute,
    lo: 64,
    hi: 128,
    run: owned::introspection_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_introspection_bytes_owned",
    family: Family::Execute,
    lo: 64,
    hi: 128,
    run: owned::introspection_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_arguments_str_owned",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: owned::arguments_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_arguments_bytes_owned",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: owned::arguments_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_duplicate_keys_str_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::duplicate_keys_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_duplicate_keys_bytes_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::duplicate_keys_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_abstract_str_owned",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: owned::abstract_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_abstract_bytes_owned",
    family: Family::Execute,
    lo: 512,
    hi: 1_024,
    run: owned::abstract_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_reverse_str_owned",
    family: Family::Execute,
    lo: 1_024,
    hi: 2_048,
    run: owned::reverse_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_reverse_bytes_owned",
    family: Family::Execute,
    lo: 1_024,
    hi: 2_048,
    run: owned::reverse_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_null_error_str_owned",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: owned::null_error_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_null_error_bytes_owned",
    family: Family::Execute,
    lo: 128,
    hi: 256,
    run: owned::null_error_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_lends_str_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::lends_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "execute_lends_bytes_owned",
    family: Family::Execute,
    lo: 256,
    hi: 512,
    run: owned::lends_bytes,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "session_leaves_str",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::session_leaves_str,
  },
  #[cfg(smear_perf_owned_rows)]
  Workload {
    name: "session_leaves_bytes",
    family: Family::Execute,
    lo: 10_000,
    hi: 20_000,
    run: owned::session_leaves_bytes,
  },
];

// ---------------------------------------------------------------------------------------------
// the driver
// ---------------------------------------------------------------------------------------------

/// The driver's value. `Copy`, and it owns nothing, so a response's positions free nothing when
/// the next operation empties them.
#[derive(Clone, Copy, Debug)]
enum Value {
  /// What an operation, or one source event, starts from.
  Root,
  /// The answer for a position that asks the driver nothing about its value: a leaf, which
  /// `coerce_leaf` hands back as it came, or an object whose type the schema already declares.
  Plain,
  /// An object of the named type, for a position whose type is abstract.
  Object(&'static str),
  /// `len` objects, whose types repeat `types` in order.
  List {
    len: u32,
    types: &'static [&'static str],
  },
}

/// The value space. Every answer is a load or a compare, so a row's count is the executor's.
struct Space;

impl Values for Space {
  type Value = Value;

  fn is_null(&self, _: &Value) -> bool {
    false
  }

  fn as_bool(&self, _: &Value) -> Option<bool> {
    None
  }

  fn as_str<'a>(&'a self, _: &'a Value) -> Option<&'a str> {
    None
  }

  fn list_len(&self, value: &Value) -> Option<usize> {
    match *value {
      Value::List { len, .. } => Some(len as usize),
      _ => None,
    }
  }

  fn list_item(&mut self, value: &Value, index: usize) -> Value {
    match *value {
      Value::List { types, .. } => Value::Object(types[index % types.len()]),
      _ => Value::Plain,
    }
  }

  fn type_name<'a>(&'a self, value: &'a Value) -> Option<&'a str> {
    match *value {
      Value::Object(name) => Some(name),
      _ => None,
    }
  }

  fn coerce_leaf(&mut self, value: Value, _: Leaf<'_>) -> Option<Value> {
    Some(value)
  }

  /// `$v`, the one variable a row declares, in `execute_arguments`.
  fn variable(&mut self, name: &str) -> Option<Value> {
    (name == "v").then_some(Value::Plain)
  }
}

/// What one operation did, read off the first one before the region opens.
#[derive(Debug, Default, PartialEq, Eq)]
struct Tally {
  /// Requests `poll_resolve` offered.
  offered: usize,
  /// Entries in the `errors` of the responses taken.
  errors: usize,
  /// Requests `poll_abandoned` retired.
  abandoned: usize,
  /// The most requests the driver held at once.
  widest: usize,
  /// Response streams opened and then completed.
  streams: usize,
  /// What the resolver read through a lend: each field's name, each argument, each merged field,
  /// each segment of the path, and each selection set that was there.
  reads: usize,
}

/// Answers every request `poll_resolve` offers with what `$answer` makes of it, until it offers
/// none, and counts the offers.
///
/// A macro and not a function, because a function would have to name the executor's type.
macro_rules! resolve_each {
  ($executor:ident, $space:ident, $tally:ident, |$request:ident| $answer:expr $(,)?) => {
    while let Some($request) = $executor.poll_resolve(&mut $space) {
      let id = $request.id();
      let value = $answer;
      $executor.handle_resolved(&mut $space, id, value);
      $tally.offered += 1;
    }
  };
}

/// Builds a row's schema, outside every region.
fn build_schema(sdl: &str) -> Schema {
  Schema::build(&parse_sdl(sdl)).expect("an execute row's SDL is a schema")
}

/// Parses `source` through GraphQL's syntactic layer, outside every region.
///
/// `source` owns the text, so every slice the document keeps is a `Bytes` handle on it: the
/// document is an `ExecutableDocument<Bytes>`, and a row over it runs the executor at `S = Bytes`.
fn parse_bytes(source: &Bytes) -> Parsed<ExecutableDocument<Bytes>, ()> {
  Syntactic::new()
    .executable_document(source, &mut ())
    .expect("an execute row's document parses over `Bytes`")
}

/// The budget [`valid`] checks a row's document under: the default in every knob but draft 5.3.2's
/// merge work.
///
/// A row checks that its document is valid, which is the executor's precondition, and not that a
/// server's validation budget would admit it. The executor takes the document as given. So the one
/// knob these documents exhaust is raised to what they need, and the others stay at their defaults.
///
/// That knob is [`Budget::DEFAULT_MERGE_WORK`], 65,536 units, and three rows exceed it:
///
/// - **`execute_leaves`.** The merge engine charges each field of a flat selection set about
///   seventeen units:
///   - one to record it;
///   - eight or nine to intern its name and its alias, which pay a byte unit for each lookup and
///     insert, a unit for each bucket entry walked, and the table's relinks;
///   - one to expand it, and one when the memo compares the operation's rows again;
///   - five in the two passes: open and compare in the shape pass, and open, partition and
///     compare in the common-parent pass.
///
///   That is about 164,000 units at 10,000 fields, and about 339,000 at 20,000.
/// - **`execute_wide`.** The same set with sixty-four names in the place of one, which the interner
///   finds in as few steps: about 160,000 units at 10,000 fields, and about 320,000 at 20,000.
/// - **`execute_deep`.** A chain's sets sit 1 to 19 levels down, and the engine charges a set its
///   depth plus one to locate it: 209 units a chain for that alone. With each level's work in the
///   two passes, a chain costs about 545 units, so 128 chains spend about 70,000.
///
/// 2^19 admits the largest of them, `execute_leaves` at 20,000 fields, at about two thirds of it.
const VALID_BUDGET: Budget = Budget::new(Budget::DEFAULT_MERGE_DEPTH, 1 << 19);

/// Panics unless `document` is valid against `schema`, which is what the executor assumes of it,
/// and names the first rule it breaks.
fn valid<S>(row: &str, schema: &Schema, document: &ExecutableDocument<S>)
where
  S: AsRef<[u8]> + Clone,
{
  let mut first: First<S> = First::new();
  let outcome = validate_executable(
    schema,
    document,
    &mut Scratch::new(),
    &VALID_BUDGET,
    &mut first,
  );
  if outcome.is_ok() {
    return;
  }
  match first.get() {
    Some(diagnostic) => panic!(
      "`{row}`'s document is not valid against its schema: {:?}, {}",
      diagnostic.rule(),
      diagnostic.display(schema)
    ),
    None => {
      panic!("`{row}`'s document is not valid against its schema, and no diagnostic says why")
    }
  }
}

/// Panics unless the first operation did what `row` is written to make it do.
fn checked(row: &str, tally: Tally, expected: Tally) {
  assert_eq!(
    tally, expected,
    "`{row}` no longer does what it is written to measure"
  );
}

// ---------------------------------------------------------------------------------------------
// ten thousand trivial leaf fields: the completion loop
// ---------------------------------------------------------------------------------------------

const LEAF_SDL: &str = "type Query { leaf: Int }\n";

/// `n` aliases of one leaf field, so every position is a leaf the driver answers at once.
fn leaves_source(n: usize) -> String {
  let mut source = String::with_capacity(n * 16 + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = writeln!(source, "  a{i}: leaf");
  }
  source.push_str("}\n");
  source
}

/// `n` is the leaf fields, each offered once and answered as soon as it is offered.
fn leaves<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(LEAF_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn leaves_str(n: usize, region: &mut Region<'_>) {
  let source = leaves_source(n);
  leaves(
    "execute_leaves_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn leaves_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(leaves_source(n));
  leaves(
    "execute_leaves_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// leaf fields of a type of sixty-four: finding a field's row
// ---------------------------------------------------------------------------------------------

/// How many fields the wide type declares. A search for one takes about seven steps, where the
/// types that the other rows declare have one to eight fields.
const WIDTH: usize = 64;

/// A query type of `WIDTH` leaf fields, `f00` to `f63`.
fn wide_sdl() -> String {
  let mut sdl = String::from("type Query {");
  for k in 0..WIDTH {
    let _ = write!(sdl, " f{k:02}: Int");
  }
  sdl.push_str(" }\n");
  sdl
}

/// `n` aliases that take the wide type's fields in turns.
fn wide_source(n: usize) -> String {
  let mut source = String::with_capacity(n * 16 + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = writeln!(source, "  a{i}: f{:02}", i % WIDTH);
  }
  source.push_str("}\n");
  source
}

/// `n` is the leaf fields, answered as `execute_leaves` answers its own, so the two rows differ in
/// the width of the type.
fn wide<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(&wide_sdl());
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn wide_str(n: usize, region: &mut Region<'_>) {
  let source = wide_source(n);
  wide(
    "execute_wide_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn wide_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(wide_source(n));
  wide(
    "execute_wide_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// nesting twenty deep: each position's metadata, descent
// ---------------------------------------------------------------------------------------------

/// How deep each chain's selection sets nest, the operation's own included.
///
/// Under the syntactic parser's ceiling of 24 levels of brackets, which refuses thirty.
const DEPTH: usize = 20;

const DEEP_SDL: &str = "type Query { node: Node }\ntype Node { next: Node leaf: Int }\n";

/// `n` chains, each `DEPTH` selection sets deep with a leaf at the bottom: `node`, then `next`
/// until the sets are `DEPTH` deep, then `leaf`.
fn deep_source(n: usize) -> String {
  let mut source = String::with_capacity(n * (DEPTH * 9 + 16) + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = write!(source, "  c{i}: node {{");
    for _ in 2..DEPTH {
      source.push_str(" next {");
    }
    source.push_str(" leaf");
    for _ in 1..DEPTH {
      source.push_str(" }");
    }
    source.push('\n');
  }
  source.push_str("}\n");
  source
}

/// `n` is the chains. Each is `DEPTH` positions, one at each level: every object is collected and
/// descended into before its child is offered.
fn deep<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(DEEP_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n * DEPTH,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn deep_str(n: usize, region: &mut Region<'_>) {
  let source = deep_source(n);
  deep(
    "execute_deep_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn deep_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(deep_source(n));
  deep(
    "execute_deep_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// fragment-heavy reuse: the fragment table
// ---------------------------------------------------------------------------------------------

/// How many fragments every object spreads, each selecting one leaf.
const SPREADS: usize = 8;

/// A `Node` with one leaf for each fragment.
fn fragments_sdl() -> String {
  let mut sdl = String::from("type Query { node: Node }\ntype Node {");
  for k in 0..SPREADS {
    let _ = write!(sdl, " f{k}: Int");
  }
  sdl.push_str(" }\n");
  sdl
}

/// `n` objects, each spreading all `SPREADS` fragments, and the fragments.
fn fragments_source(n: usize) -> String {
  let mut source = String::with_capacity(n * (SPREADS * 6 + 16) + SPREADS * 32 + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = write!(source, "  n{i}: node {{");
    for k in 0..SPREADS {
      let _ = write!(source, " ...F{k}");
    }
    source.push_str(" }\n");
  }
  source.push_str("}\n");
  for k in 0..SPREADS {
    let _ = writeln!(source, "fragment F{k} on Node {{ f{k} }}");
  }
  source
}

/// `n` is the objects. Every object looks up `SPREADS` fragments in the table the first operation
/// built, so the table is probed `SPREADS * n` times an operation and filled by none of them.
fn fragments<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(&fragments_sdl());
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n * (1 + SPREADS),
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn fragments_str(n: usize, region: &mut Region<'_>) {
  let source = fragments_source(n);
  fragments(
    "execute_fragments_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn fragments_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(fragments_source(n));
  fragments(
    "execute_fragments_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// thousand-element object lists: list completion
// ---------------------------------------------------------------------------------------------

/// How many objects each list holds.
const LIST_LEN: u32 = 1_000;

const LIST_SDL: &str = "type Query { items: [Item!]! }\ntype Item { x: Int }\n";

/// `n` aliases of the list field, each selecting one leaf of every element.
fn lists_source(n: usize) -> String {
  let mut source = String::with_capacity(n * 24 + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = writeln!(source, "  l{i}: items {{ x }}");
  }
  source.push_str("}\n");
  source
}

/// `n` is the lists, each `LIST_LEN` objects long. The executor asks the driver for every element
/// and completes it as an object, whose leaf it then offers.
fn lists<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(LIST_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(
      executor,
      space,
      tally,
      |request| match request.parent_value() {
        Value::Root => Value::List {
          len: LIST_LEN,
          types: &["Item"],
        },
        _ => Value::Plain,
      }
    );
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n + n * LIST_LEN as usize,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn lists_str(n: usize, region: &mut Region<'_>) {
  let source = lists_source(n);
  lists(
    "execute_lists_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn lists_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(lists_source(n));
  lists(
    "execute_lists_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// a thousand subscription events through one executor: the operation's phase
// ---------------------------------------------------------------------------------------------

const EVENT_SDL: &str = "type Query { ok: Int }\ntype Subscription { event: Event }\n\
                         type Event { x: Int y: Int }\n";

const EVENT_DOCUMENT: &str = "subscription { event { x y } }\n";

/// `n` is the source events. Each iteration is one subscription: started, its source stream
/// opened, `n` events taken one at a time, each answered and its result taken, and the stream
/// completed, which is what lets the next iteration start the executor again.
fn events<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(EVENT_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the subscription starts");
    // The driver's `ResolveFieldEventStream` reads the source field; this one only needs it to be
    // there. Two statements, so the field's borrow ends before the stream is opened.
    let found = executor.source_field().is_some();
    let opened = found && executor.handle_source_stream();
    for _ in 0..n {
      executor
        .handle_source_event(&mut space, Value::Root)
        .expect("the stream is open and the last result was taken");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors += executor
        .poll_response()
        .expect("the event's requests were answered")
        .error_count();
    }
    let completed = executor.handle_source_complete();
    tally.streams = usize::from(opened && completed);
    tally
  };
  let expected = Tally {
    offered: n * 3,
    streams: 1,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn events_str(n: usize, region: &mut Region<'_>) {
  events(
    "execute_events_str",
    &parse_executable_document(EVENT_DOCUMENT),
    n,
    region,
  );
}

fn events_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from_static(EVENT_DOCUMENT.as_bytes());
  events(
    "execute_events_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// the introspection query: the meta-fields
// ---------------------------------------------------------------------------------------------

/// `getIntrospectionQuery`'s document, the fixture the introspection tests compare against
/// graphql-js with.
const INTROSPECTION_QUERY: &str =
  include_str!("../../../tests/fixtures/executables/introspection_query.graphql");

/// `n` object types, each with an argument-taking field over an input type, a list and an enum, so
/// that every part of `__Type` the query asks about has something to answer with.
fn introspection_sdl(n: usize) -> String {
  let mut sdl = String::with_capacity(n * 80 + 128);
  sdl.push_str(
    "type Query { root: T0 }\nenum Mode { A B C }\ninput Filter { mode: Mode limit: Int = 10 }\n",
  );
  for i in 0..n {
    let _ = writeln!(
      sdl,
      "type T{i} {{ a: Int b(filter: Filter, first: Int = 1): [T{next}!] c: Mode! }}",
      next = (i + 1) % n
    );
  }
  sdl
}

/// `n` is the schema's own object types. The executor answers the whole query itself and offers
/// the driver nothing; the built-in types and directives it also lists are the same at both
/// sizes, so the ratio reads under 2.
fn introspection<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(&introspection_sdl(n));
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("nothing was offered")
      .error_count();
    tally
  };
  checked(row, operation(), Tally::default());
  region(&mut || {
    black_box(operation());
  });
}

fn introspection_str(n: usize, region: &mut Region<'_>) {
  introspection(
    "execute_introspection_str",
    &parse_executable_document(INTROSPECTION_QUERY),
    n,
    region,
  );
}

fn introspection_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from_static(INTROSPECTION_QUERY.as_bytes());
  introspection(
    "execute_introspection_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// arguments: a literal, a variable, a nested input object
// ---------------------------------------------------------------------------------------------

const ARGUMENT_SDL: &str = "type Query { f(lit: Int, var: Int, obj: Outer): Int }\n\
                            input Outer { a: Int inner: Inner }\ninput Inner { b: Int }\n";

/// `n` aliases of a field written with all three kinds of argument.
fn arguments_source(n: usize) -> String {
  let mut source = String::with_capacity(n * 64 + 32);
  source.push_str("query Arguments($v: Int) {\n");
  for i in 0..n {
    let _ = writeln!(
      source,
      "  a{i}: f(lit: 1, var: $v, obj: {{a: 2, inner: {{b: 3}}}})"
    );
  }
  source.push_str("}\n");
  source
}

/// `n` is the fields. Draft §6.4.1 runs over three arguments for each before it is offered, reading
/// `$v` from the driver, and the resolver reads the three back.
fn arguments<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(ARGUMENT_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| {
      let arguments = request.arguments();
      tally.reads += arguments.len();
      for argument in arguments.iter() {
        black_box(argument);
      }
      Value::Plain
    });
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n,
    reads: n * 3,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn arguments_str(n: usize, region: &mut Region<'_>) {
  let source = arguments_source(n);
  arguments(
    "execute_arguments_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn arguments_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(arguments_source(n));
  arguments(
    "execute_arguments_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// duplicate response keys: merged fields, `MergeSelectionSets`
// ---------------------------------------------------------------------------------------------

/// The leaves of `Node`, one for each time a key is written.
const DUPLICATES: &[&str] = &["a", "b", "c", "d"];

const DUPLICATE_SDL: &str =
  "type Query { node: Node }\ntype Node { a: Int b: Int c: Int d: Int }\n";

/// `n` response keys, each written once for every leaf in `DUPLICATES`, selecting that leaf.
fn duplicate_keys_source(n: usize) -> String {
  let mut source = String::with_capacity(n * DUPLICATES.len() * 20 + 4);
  source.push_str("{\n");
  for i in 0..n {
    source.push(' ');
    for leaf in DUPLICATES {
      let _ = write!(source, " k{i}: node {{ {leaf} }}");
    }
    source.push('\n');
  }
  source.push_str("}\n");
  source
}

/// `n` is the keys. Each collects into one field whose selection sets the executor merges when its
/// value comes back, so each key is one object request and one leaf request per duplicate.
fn duplicate_keys<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(DUPLICATE_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| Value::Plain);
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n * (1 + DUPLICATES.len()),
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn duplicate_keys_str(n: usize, region: &mut Region<'_>) {
  let source = duplicate_keys_source(n);
  duplicate_keys(
    "execute_duplicate_keys_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn duplicate_keys_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(duplicate_keys_source(n));
  duplicate_keys(
    "execute_duplicate_keys_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// a spread on an abstract type: type conditions
// ---------------------------------------------------------------------------------------------

/// The object types behind the interface, in the order the list's elements take them.
const ABSTRACT_TYPES: &[&str] = &["A", "B", "C", "D"];

const ABSTRACT_SDL: &str = "type Query { nodes: [Node!]! }\ninterface Node { id: Int }\n\
                            type A implements Node { id: Int a: Int }\n\
                            type B implements Node { id: Int b: Int }\n\
                            type C implements Node { id: Int c: Int }\n\
                            type D implements Node { id: Int d: Int }\n";

/// A list of the interface, every element selected through a fragment on the interface that holds
/// an inline fragment on each of its object types.
const ABSTRACT_DOCUMENT: &str = "{ nodes { ...F } }\n\
                                 fragment F on Node { id ... on A { a } ... on B { b } \
                                 ... on C { c } ... on D { d } }\n";

/// `n` is the list's elements. The driver names each one's type, and the executor decides every
/// type condition against it: the spread's on the interface, then the four inline fragments'.
fn abstract_spread<S>(
  row: &str,
  document: &ExecutableDocument<S>,
  n: usize,
  region: &mut Region<'_>,
) where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(ABSTRACT_SDL);
  valid(row, &schema, document);
  let len = u32::try_from(n).expect("the list's length fits a u32");
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(
      executor,
      space,
      tally,
      |request| match request.parent_value() {
        Value::Root => Value::List {
          len,
          types: ABSTRACT_TYPES,
        },
        _ => Value::Plain,
      }
    );
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: 1 + n * 2,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn abstract_str(n: usize, region: &mut Region<'_>) {
  abstract_spread(
    "execute_abstract_str",
    &parse_executable_document(ABSTRACT_DOCUMENT),
    n,
    region,
  );
}

fn abstract_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from_static(ABSTRACT_DOCUMENT.as_bytes());
  abstract_spread(
    "execute_abstract_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// async answers in reverse order: the in-flight table
// ---------------------------------------------------------------------------------------------

/// `n` is the leaf fields of `execute_leaves`'s document. The driver takes every request the
/// executor will offer before it answers any, which is the in-flight ceiling's worth at the default
/// limits, and answers them last first; then it takes the next batch.
fn reverse<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(LEAF_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let ceiling = executor.limits().max_in_flight().get() as usize;
  let mut pending = Vec::with_capacity(ceiling);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    loop {
      pending.clear();
      while let Some(request) = executor.poll_resolve(&mut space) {
        pending.push(request.id());
      }
      if pending.is_empty() {
        break;
      }
      tally.offered += pending.len();
      tally.widest = tally.widest.max(pending.len());
      for &id in pending.iter().rev() {
        executor.handle_resolved(&mut space, id, Value::Plain);
      }
    }
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n,
    widest: ceiling.min(n),
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn reverse_str(n: usize, region: &mut Region<'_>) {
  let source = leaves_source(n);
  reverse(
    "execute_reverse_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn reverse_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(leaves_source(n));
  reverse(
    "execute_reverse_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// a null-propagating error: null propagation, `poll_abandoned`
// ---------------------------------------------------------------------------------------------

/// How many nullable leaves sit beside the failing non-null one under each object.
const SIBLINGS: usize = 7;

const NULL_ERROR_SDL: &str = "type Query { parent: Parent }\ntype Parent { bad: Int! s: Int }\n";

/// `n` objects, each selecting the non-null `bad` and then `SIBLINGS` aliases of a nullable leaf.
fn null_error_source(n: usize) -> String {
  let mut source = String::with_capacity(n * (SIBLINGS * 8 + 24) + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = write!(source, "  p{i}: parent {{ bad");
    for k in 0..SIBLINGS {
      let _ = write!(source, " s{k}: s");
    }
    source.push_str(" }\n");
  }
  source.push_str("}\n");
  source
}

/// `n` is the objects. The driver answers each object at once, then takes every leaf the executor
/// offers before answering any, as `execute_reverse` does. It reports a field error for each
/// non-null `bad` it holds, which nulls that object and abandons the siblings still in flight
/// under it, and then retires every abandoned request `poll_abandoned` names.
///
/// One object's leaves are `1 + SIBLINGS`, which divides the default in-flight ceiling, so every
/// batch holds whole objects and no sibling is left in flight past its object's error.
fn null_error<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(NULL_ERROR_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let ceiling = executor.limits().max_in_flight().get() as usize;
  assert_eq!(
    ceiling % (1 + SIBLINGS),
    0,
    "`{row}`'s batches must hold whole objects"
  );
  let mut pending = Vec::with_capacity(ceiling);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    loop {
      pending.clear();
      while let Some(request) = executor.poll_resolve(&mut space) {
        let object = matches!(request.parent_value(), Value::Root);
        let fatal = request.field_type().is_non_null();
        let id = request.id();
        tally.offered += 1;
        if object {
          executor.handle_resolved(&mut space, id, Value::Plain);
        } else {
          pending.push((id, fatal));
        }
      }
      if pending.is_empty() {
        break;
      }
      for &(id, fatal) in &pending {
        if fatal {
          executor.handle_field_error(id, "the parent is unavailable");
        }
      }
      while let Some(id) = executor.poll_abandoned() {
        black_box(id);
        tally.abandoned += 1;
      }
    }
    tally.errors = executor
      .poll_response()
      .expect("every request was answered or retired")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n * (2 + SIBLINGS),
    errors: n,
    abandoned: n * SIBLINGS,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn null_error_str(n: usize, region: &mut Region<'_>) {
  let source = null_error_source(n);
  null_error(
    "execute_null_error_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn null_error_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(null_error_source(n));
  null_error(
    "execute_null_error_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// a resolver that reads every lend: `arguments`, `selection_set`, `merged`, `path`
// ---------------------------------------------------------------------------------------------

const LEND_SDL: &str =
  "type Query { node(id: Int): Node }\ntype Node { child(k: Int): Node leaf(k: Int): Int }\n";

/// One entry's selection: a response key written twice, so that it merges, each time over a leaf
/// with an argument.
const LEND_SELECTION: &str = "c: child(k: 1) { l: leaf(k: 2) } c: child(k: 1) { m: leaf(k: 3) }";

/// `n` entries. Each is an object with an argument holding `LEND_SELECTION`, so its two leaves are
/// three segments down.
fn lends_source(n: usize) -> String {
  let mut source = String::with_capacity(n * 96 + 4);
  source.push_str("{\n");
  for i in 0..n {
    let _ = writeln!(source, "  e{i}: node(id: 1) {{ {} }}", LEND_SELECTION);
  }
  source.push_str("}\n");
  source
}

/// What one entry's four requests read: the entry's name, argument, set, field and segment; the
/// merged key's name, argument, set, two fields and two segments; and each leaf's name, argument,
/// field and three segments.
const LEND_READS: usize = 5 + 7 + 6 + 6;

/// `n` is the entries. Every request's resolver reads each lend it is handed in full.
fn lends<S>(row: &str, document: &ExecutableDocument<S>, n: usize, region: &mut Region<'_>)
where
  S: AsRef<[u8]> + Clone,
{
  let schema = build_schema(LEND_SDL);
  valid(row, &schema, document);
  let mut space = Space;
  let mut executor = Executor::new(&schema, document);
  let mut operation = || {
    let mut tally = Tally::default();
    executor
      .start(&mut space, None, Value::Root)
      .expect("the operation starts");
    resolve_each!(executor, space, tally, |request| {
      let arguments = request.arguments();
      tally.reads += arguments.len();
      for argument in arguments.iter() {
        black_box(argument);
      }
      tally.reads += usize::from(!black_box(request.name()).is_empty());
      tally.reads += usize::from(black_box(request.selection_set()).is_some());
      let merged = request.merged();
      tally.reads += merged.len();
      for field in merged.iter() {
        black_box(field);
      }
      for segment in request.path().ancestors() {
        black_box(segment);
        tally.reads += 1;
      }
      Value::Plain
    });
    tally.errors = executor
      .poll_response()
      .expect("every request was answered")
      .error_count();
    tally
  };
  let expected = Tally {
    offered: n * 4,
    reads: n * LEND_READS,
    ..Tally::default()
  };
  checked(row, operation(), expected);
  region(&mut || {
    black_box(operation());
  });
}

fn lends_str(n: usize, region: &mut Region<'_>) {
  let source = lends_source(n);
  lends(
    "execute_lends_str",
    &parse_executable_document(&source),
    n,
    region,
  );
}

fn lends_bytes(n: usize, region: &mut Region<'_>) {
  let source = Bytes::from(lends_source(n));
  lends(
    "execute_lends_bytes",
    parse_bytes(&source).document(),
    n,
    region,
  );
}

// ---------------------------------------------------------------------------------------------
// owned-holder twins, behind `--cfg smear_perf_owned_rows`
// ---------------------------------------------------------------------------------------------

#[cfg(smear_perf_owned_rows)]
mod owned {
  use super::*;

  fn build_owned<S>(
    row: &str,
    sdl: &str,
    document: ExecutableDocument<S>,
    source: S,
  ) -> Executor<'static, S, Space, Owned<S>>
  where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let schema = build_schema(sdl);
    valid(row, &schema, &document);
    let holder =
      Owned::new(Arc::new(schema), Arc::new(document), source).expect("benchmark source is UTF-8");
    Executor::from_holder(holder, Limits::default())
  }

  fn leaves<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, LEAF_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn leaves_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(leaves_source(n).into_boxed_str());
    leaves(
      "execute_leaves_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn leaves_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(leaves_source(n));
    let document = parse_bytes(&source).into_components().document;
    leaves("execute_leaves_bytes_owned", document, source, n, region);
  }

  fn wide<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, &wide_sdl(), document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn wide_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(wide_source(n).into_boxed_str());
    wide(
      "execute_wide_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn wide_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(wide_source(n));
    let document = parse_bytes(&source).into_components().document;
    wide("execute_wide_bytes_owned", document, source, n, region);
  }

  fn deep<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, DEEP_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n * DEPTH,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn deep_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(deep_source(n).into_boxed_str());
    deep(
      "execute_deep_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn deep_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(deep_source(n));
    let document = parse_bytes(&source).into_components().document;
    deep("execute_deep_bytes_owned", document, source, n, region);
  }

  fn fragments<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let sdl = fragments_sdl();
    let mut space = Space;
    let mut executor = build_owned(row, &sdl, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n * (1 + SPREADS),
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn fragments_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(fragments_source(n).into_boxed_str());
    fragments(
      "execute_fragments_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn fragments_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(fragments_source(n));
    let document = parse_bytes(&source).into_components().document;
    fragments("execute_fragments_bytes_owned", document, source, n, region);
  }

  fn lists<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, LIST_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(
        executor,
        space,
        tally,
        |request| match request.parent_value() {
          Value::Root => Value::List {
            len: LIST_LEN,
            types: &["Item"],
          },
          _ => Value::Plain,
        }
      );
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n + n * LIST_LEN as usize,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn lists_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(lists_source(n).into_boxed_str());
    lists(
      "execute_lists_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn lists_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(lists_source(n));
    let document = parse_bytes(&source).into_components().document;
    lists("execute_lists_bytes_owned", document, source, n, region);
  }

  fn events<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, EVENT_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the subscription starts");
      let found = executor.source_field().is_some();
      let opened = found && executor.handle_source_stream();
      for _ in 0..n {
        executor
          .handle_source_event(&mut space, Value::Root)
          .expect("the stream is open and the last result was taken");
        resolve_each!(executor, space, tally, |request| Value::Plain);
        tally.errors += executor
          .poll_response()
          .expect("the event's requests were answered")
          .error_count();
      }
      let completed = executor.handle_source_complete();
      tally.streams = usize::from(opened && completed);
      tally
    };
    let expected = Tally {
      offered: n * 3,
      streams: 1,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn events_str(n: usize, region: &mut Region<'_>) {
    events(
      "execute_events_str_owned",
      parse_executable_document(EVENT_DOCUMENT),
      EVENT_DOCUMENT,
      n,
      region,
    );
  }

  pub(super) fn events_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from_static(EVENT_DOCUMENT.as_bytes());
    let document = parse_bytes(&source).into_components().document;
    events("execute_events_bytes_owned", document, source, n, region);
  }

  fn introspection<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let sdl = introspection_sdl(n);
    let mut space = Space;
    let mut executor = build_owned(row, &sdl, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("nothing was offered")
        .error_count();
      tally
    };
    checked(row, operation(), Tally::default());
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn introspection_str(n: usize, region: &mut Region<'_>) {
    introspection(
      "execute_introspection_str_owned",
      parse_executable_document(INTROSPECTION_QUERY),
      INTROSPECTION_QUERY,
      n,
      region,
    );
  }

  pub(super) fn introspection_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from_static(INTROSPECTION_QUERY.as_bytes());
    let document = parse_bytes(&source).into_components().document;
    introspection(
      "execute_introspection_bytes_owned",
      document,
      source,
      n,
      region,
    );
  }

  fn arguments<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, ARGUMENT_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| {
        let arguments = request.arguments();
        tally.reads += arguments.len();
        for argument in arguments.iter() {
          black_box(argument);
        }
        Value::Plain
      });
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n,
      reads: n * 3,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn arguments_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(arguments_source(n).into_boxed_str());
    arguments(
      "execute_arguments_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn arguments_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(arguments_source(n));
    let document = parse_bytes(&source).into_components().document;
    arguments("execute_arguments_bytes_owned", document, source, n, region);
  }

  fn duplicate_keys<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, DUPLICATE_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| Value::Plain);
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n * (1 + DUPLICATES.len()),
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn duplicate_keys_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(duplicate_keys_source(n).into_boxed_str());
    duplicate_keys(
      "execute_duplicate_keys_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn duplicate_keys_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(duplicate_keys_source(n));
    let document = parse_bytes(&source).into_components().document;
    duplicate_keys(
      "execute_duplicate_keys_bytes_owned",
      document,
      source,
      n,
      region,
    );
  }

  fn abstract_spread<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let len = u32::try_from(n).expect("the list's length fits a u32");
    let mut space = Space;
    let mut executor = build_owned(row, ABSTRACT_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(
        executor,
        space,
        tally,
        |request| match request.parent_value() {
          Value::Root => Value::List {
            len,
            types: ABSTRACT_TYPES,
          },
          _ => Value::Plain,
        }
      );
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: 1 + n * 2,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn abstract_str(n: usize, region: &mut Region<'_>) {
    abstract_spread(
      "execute_abstract_str_owned",
      parse_executable_document(ABSTRACT_DOCUMENT),
      ABSTRACT_DOCUMENT,
      n,
      region,
    );
  }

  pub(super) fn abstract_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from_static(ABSTRACT_DOCUMENT.as_bytes());
    let document = parse_bytes(&source).into_components().document;
    abstract_spread("execute_abstract_bytes_owned", document, source, n, region);
  }

  fn reverse<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, LEAF_SDL, document, source);
    let ceiling = executor.limits().max_in_flight().get() as usize;
    let mut pending = Vec::with_capacity(ceiling);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      loop {
        pending.clear();
        while let Some(request) = executor.poll_resolve(&mut space) {
          pending.push(request.id());
        }
        if pending.is_empty() {
          break;
        }
        tally.offered += pending.len();
        tally.widest = tally.widest.max(pending.len());
        for &id in pending.iter().rev() {
          executor.handle_resolved(&mut space, id, Value::Plain);
        }
      }
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n,
      widest: ceiling.min(n),
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn reverse_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(leaves_source(n).into_boxed_str());
    reverse(
      "execute_reverse_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn reverse_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(leaves_source(n));
    let document = parse_bytes(&source).into_components().document;
    reverse("execute_reverse_bytes_owned", document, source, n, region);
  }

  fn null_error<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, NULL_ERROR_SDL, document, source);
    let ceiling = executor.limits().max_in_flight().get() as usize;
    assert_eq!(
      ceiling % (1 + SIBLINGS),
      0,
      "`{row}`'s batches must hold whole objects"
    );
    let mut pending = Vec::with_capacity(ceiling);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      loop {
        pending.clear();
        while let Some(request) = executor.poll_resolve(&mut space) {
          let object = matches!(request.parent_value(), Value::Root);
          let fatal = request.field_type().is_non_null();
          let id = request.id();
          tally.offered += 1;
          if object {
            executor.handle_resolved(&mut space, id, Value::Plain);
          } else {
            pending.push((id, fatal));
          }
        }
        if pending.is_empty() {
          break;
        }
        for &(id, fatal) in &pending {
          if fatal {
            executor.handle_field_error(id, "the parent is unavailable");
          }
        }
        while let Some(id) = executor.poll_abandoned() {
          black_box(id);
          tally.abandoned += 1;
        }
      }
      tally.errors = executor
        .poll_response()
        .expect("every request was answered or retired")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n * (2 + SIBLINGS),
      errors: n,
      abandoned: n * SIBLINGS,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn null_error_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(null_error_source(n).into_boxed_str());
    null_error(
      "execute_null_error_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn null_error_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(null_error_source(n));
    let document = parse_bytes(&source).into_components().document;
    null_error(
      "execute_null_error_bytes_owned",
      document,
      source,
      n,
      region,
    );
  }

  fn lends<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let mut space = Space;
    let mut executor = build_owned(row, LEND_SDL, document, source);
    let mut operation = || {
      let mut tally = Tally::default();
      executor
        .start(&mut space, None, Value::Root)
        .expect("the operation starts");
      resolve_each!(executor, space, tally, |request| {
        let arguments = request.arguments();
        tally.reads += arguments.len();
        for argument in arguments.iter() {
          black_box(argument);
        }
        tally.reads += usize::from(!black_box(request.name()).is_empty());
        tally.reads += usize::from(black_box(request.selection_set()).is_some());
        let merged = request.merged();
        tally.reads += merged.len();
        for field in merged.iter() {
          black_box(field);
        }
        for segment in request.path().ancestors() {
          black_box(segment);
          tally.reads += 1;
        }
        Value::Plain
      });
      tally.errors = executor
        .poll_response()
        .expect("every request was answered")
        .error_count();
      tally
    };
    let expected = Tally {
      offered: n * 4,
      reads: n * LEND_READS,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn lends_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(lends_source(n).into_boxed_str());
    lends(
      "execute_lends_str_owned",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn lends_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(lends_source(n));
    let document = parse_bytes(&source).into_components().document;
    lends("execute_lends_bytes_owned", document, source, n, region);
  }

  impl Build for Space {
    type Value = Value;

    fn null(&mut self) -> Value {
      Value::Plain
    }

    fn int(&mut self, _: i32) -> Value {
      Value::Plain
    }

    fn float(&mut self, _: f64) -> Value {
      Value::Plain
    }

    fn string(&mut self, _: &str) -> Value {
      Value::Plain
    }

    fn boolean(&mut self, _: bool) -> Value {
      Value::Plain
    }

    fn enum_value(&mut self, _: &str) -> Value {
      Value::Plain
    }

    fn list(&mut self, _: Vec<Value>) -> Value {
      Value::Plain
    }

    fn object(&mut self, _: Vec<(&str, Value)>) -> Value {
      Value::Plain
    }

    fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<Value, Refusal> {
      Ok(Value::Plain)
    }

    fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<Value, Refusal> {
      Ok(Value::Plain)
    }
  }

  impl SessionSpace for Space {
    fn is_null(&self, value: &Value) -> bool {
      <Self as Values>::is_null(self, value)
    }

    fn as_bool(&self, value: &Value) -> Option<bool> {
      <Self as Values>::as_bool(self, value)
    }

    fn as_str<'a>(&'a self, value: &'a Value) -> Option<&'a str> {
      <Self as Values>::as_str(self, value)
    }

    fn list_len(&self, value: &Value) -> Option<usize> {
      <Self as Values>::list_len(self, value)
    }

    fn list_item(&mut self, value: &Value, index: usize) -> Value {
      <Self as Values>::list_item(self, value, index)
    }

    fn type_name<'a>(&'a self, value: &'a Value) -> Option<&'a str> {
      <Self as Values>::type_name(self, value)
    }

    fn coerce_leaf(&mut self, value: Value, leaf: Leaf<'_>) -> Option<Value> {
      <Self as Values>::coerce_leaf(self, value, leaf)
    }
  }

  struct LeafResolver {
    offered: usize,
  }

  impl<S: AsRef<[u8]> + 'static> Resolve<'static, S, Space, (), Owned<S>> for LeafResolver {
    fn field(
      &mut self,
      _: &mut FieldCx<'_, S, Space, ()>,
      _: &FieldRequest<'_, 'static, S, Value, Owned<S>>,
    ) -> Resolution<Value> {
      self.offered += 1;
      Resolution::Value(Value::Plain)
    }

    fn source(
      &mut self,
      _: &mut FieldCx<'_, S, Space, ()>,
      _: &SourceField<'_, 'static, S, Value, Owned<S>>,
    ) -> Resolution<()> {
      Resolution::Value(())
    }
  }

  fn session_leaves<S>(
    row: &str,
    document: ExecutableDocument<S>,
    source: S,
    n: usize,
    region: &mut Region<'_>,
  ) where
    S: AsRef<[u8]> + Clone + 'static,
  {
    let schema = build_schema(LEAF_SDL);
    valid(row, &schema, &document);
    let schema = Arc::new(schema);
    let document = Arc::new(document);
    let vars = read_json("{}", DEFAULT_MAX_DEPTH).expect("valid JSON");
    let vars_root = vars.root();
    let mut session: Session<S, Space, ()> = Session::new(SessionLimits::new(1));
    let mut operation = || {
      let mut tally = Tally::default();
      let holder = Owned::new(Arc::clone(&schema), Arc::clone(&document), source.clone())
        .expect("benchmark source is UTF-8");
      let op = session.reserve(None).expect("session has room");
      let req = OpRequest::new(
        holder,
        None,
        &vars_root,
        Space,
        Value::Root,
        (),
        OperationKinds::QUERY,
        None,
        Limits::default(),
      );
      let _ = session.open(op, req).expect("operation opens");
      let mut resolver = LeafResolver { offered: 0 };
      while session.poll_resolve(&mut resolver, 256) > 0 {}
      tally.offered = resolver.offered;
      let _ = session.poll_output(&mut |_, output| {
        if let Output::Next(next) = output {
          tally.errors = next.response().error_count();
        }
        Flow::Continue
      });
      while let Some(action) = session.poll_action() {
        black_box(action);
      }
      tally
    };
    let expected = Tally {
      offered: n,
      ..Tally::default()
    };
    checked(row, operation(), expected);
    region(&mut || {
      black_box(operation());
    });
  }

  pub(super) fn session_leaves_str(n: usize, region: &mut Region<'_>) {
    let source: &'static str = Box::leak(leaves_source(n).into_boxed_str());
    session_leaves(
      "session_leaves_str",
      parse_executable_document(source),
      source,
      n,
      region,
    );
  }

  pub(super) fn session_leaves_bytes(n: usize, region: &mut Region<'_>) {
    let source = Bytes::from(leaves_source(n));
    let document = parse_bytes(&source).into_components().document;
    session_leaves("session_leaves_bytes", document, source, n, region);
  }
}
