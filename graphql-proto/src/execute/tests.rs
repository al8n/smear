//! What draft §6.4.4's discard does to the slots, rather than to the response.
//!
//! `smear/tests/proto_execute.rs` watches the same behaviour from outside, with a `Drop` counter,
//! and that is where the released-values cases belong. One property is not visible from there:
//! that a discard above an already-drained subtree *stops* at it instead of walking back in. A
//! second walk over a drained subtree releases nothing, changes no state and alters no response, so
//! no counter and no assertion on the response can tell the two apart — only a slot the walk would
//! have overwritten can, and reaching one means reaching into the executor.
//!
//! # Under Miri
//!
//! Twenty-one tests here carry `#[cfg_attr(miri, ignore)]`, and what each one's reason names is its
//! KIND. A cost gate — an assertion about units charged, steps taken, definitions walked or slots
//! retained — is not a Miri subject: Miri decides whether an execution has undefined behaviour,
//! and the arithmetic a gate checks is re-derived out of the same MIR with no `unsafe` in it to
//! find. Nor is a source census, which asserts on this crate's text and never runs the executor.
//! `a_colliding_set_of_document_variables_cannot_outrun_the_budget` is a cost gate whose fixture
//! also exhausts the 32-bit interpreted address space.
//!
//! A measurement found them and does not decide them. Every test was run alone under
//! `cargo miri test -p graphql-proto --lib -- --exact`, Stacked Borrows,
//! `-Zmiri-strict-provenance -Zmiri-disable-isolation -Zmiri-symbolic-alignment-check`, on
//! aarch64-apple-darwin, 2026-09-25, and every one that runs was run again under Tree Borrows.
//! Past five minutes under either model a test is a candidate, killed and recorded as `>300`; past
//! one minute under Stacked Borrows it is read for its kind as well. Among those a cost gate or a
//! census is skipped, and behaviour stays whatever it costs. A cost gate that neither detector
//! finds is not a candidate and runs.
//!
//! | skipped | kind | seconds |
//! |---|---|---|
//! | `a_colliding_fragment_table_costs_one_unit_per_definition_and_fragment` | cost | >300 |
//! | `a_colliding_set_of_document_variables_cannot_outrun_the_budget` | cost, address space | — |
//! | `a_condition_does_not_pay_for_the_arguments_after_if` | cost | 279.0 |
//! | `a_flat_fragment_chain_is_linear` | cost | >300 |
//! | `a_matched_argument_does_not_pay_for_the_arguments_after_it` | cost | >300 |
//! | `a_refused_index_pass_reserves_no_fragment_storage` | cost, allocation | 82.1 |
//! | `a_refused_operation_lookup_reads_nothing_past_the_ceiling` | cost | 101.4 |
//! | `a_refused_probe_run_stops_at_the_refusal` | cost | >300 |
//! | `a_repeated_response_key_charges_one_comparison_each_time` | cost | 26.2, TB >580 |
//! | `a_serial_release_does_not_grow_with_the_response` | cost | 111.4 |
//! | `a_skipped_selection_does_not_pay_for_the_directives_after_the_skip` | cost | >300 |
//! | `an_accepted_map_retains_no_capacity_the_executor_never_authorised` | allocation | >300 |
//! | `collection_scratch_cannot_outgrow_the_ceiling_that_refuses_it` | allocation | >300 |
//! | `distinct_response_keys_are_linear_however_they_are_spelled` | cost | >300 |
//! | `every_public_entry_point_declares_its_discharge_and_its_phases` | source census | 206.9 |
//! | `indexing_the_documents_fragments_is_charged` | cost | >300 |
//! | `the_collection_charge_tracks_the_bytes_a_name_costs` | cost | >300 |
//! | `the_declared_factor_is_bounded_at_the_schema_and_not_at_the_ledger` | cost | 109.6 |
//! | `the_index_pass_reads_each_definition_once` | cost | 114.1 |
//! | `the_operation_lookup_charges_one_unit_per_definition_read` | cost | 103.0 |
//! | `the_written_arguments_are_charged_and_the_declared_ones_are_not` | cost | >300 |
//!
//! The 34 that run took 242.0 s under the same flags and 614.2 s under Tree Borrows. Run
//! 35944196326 is where the five-minute ones were first seen, at the six-hour job ceiling of a cell
//! that ran every member at once.

use smear_compiler::schema::{MAX_FIELD_ARGUMENTS, Schema};
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{
      Argument, ArgumentList, Described, Directive, Directives, ExecutableDefinition,
      ExecutableDocument, Field, InputValue, Name, OperationDefinition, Selection, SelectionSet,
      TypeSystemDocument, VariableValue,
    },
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use crate::{
  Extensions, Kind, Leaf, Node, ReqId, ResponseStream, SourceEventError, StartError,
  UnattachedExtensions, Values,
};

// Neither this crate's `std` nor `smear-compiler`'s is implied by anything, so this module also
// compiles under `--no-default-features`, where `crate::std` is `alloc` and `ToString` is not in
// the prelude. The crate's other in-crate test modules that render a value spell it the same way.
use std::string::{String, ToString};

use core::num::NonZeroU32;

use super::{Executor, Limits, NONE, State, Visits, node};

const SDL: &str = r#"
type Query {
  nest: Wrap
}
type Wrap {
  boom: String!
  bulk: [Cell]
}
type Cell {
  text: String
  boom: String!
}
"#;

/// How many cells the list has: one that is discarded on its own, and two the discard above it
/// still has to reach.
const CELLS: usize = 3;

/// The smallest value space that can build a subtree.
#[derive(Debug)]
enum Value {
  Obj,
  List(usize),
  Text,
}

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
    match value {
      Value::List(len) => Some(*len),
      _ => None,
    }
  }

  fn list_item(&mut self, _: &Value, _: usize) -> Value {
    Value::Obj
  }

  fn type_name<'a>(&'a self, _: &'a Value) -> Option<&'a str> {
    None
  }

  fn coerce_leaf(&mut self, value: Value, _: Leaf<'_>) -> Option<Value> {
    Some(value)
  }

  fn variable(&mut self, _: &str) -> Option<Value> {
    None
  }
}

fn compile(query: &str) -> (Schema, ExecutableDocument<&str>) {
  compile_against(SDL, query)
}

fn compile_against<'q>(sdl: &str, query: &'q str) -> (Schema, ExecutableDocument<&'q str>) {
  let schema_document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .expect("the SDL parses");
  let schema = Schema::build(&schema_document).expect("the SDL is a schema");
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(query)
  .expect("the query parses");
  (schema, document)
}

/// A discard above an already-drained subtree does not walk back into it.
///
/// This is the property the amortised bound in [`Executor::discard`] rests on: without it, one
/// error per cell over a list of a million would re-walk the cells already discarded and the total
/// would be quadratic in the response rather than linear.
///
/// A value planted in the drained subtree is how the walk is caught. Every slot `discard` reaches
/// is overwritten with [`State::Null`], so a slot that still holds what the test put there after
/// the second discard is a slot the second discard did not reach — an assertion on *absence of
/// work*, which nothing observable from outside the crate can make.
#[test]
fn a_drained_subtree_is_not_walked_again() {
  let (schema, document) = compile("{ nest { bulk { text boom } boom } }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  let nest = executor.poll_resolve(&mut space).expect("nest").id();
  executor.handle_resolved(&mut space, nest, Value::Obj);
  let bulk = executor.poll_resolve(&mut space).expect("bulk").id();
  executor.handle_resolved(&mut space, bulk, Value::List(CELLS));
  let outer = executor.poll_resolve(&mut space).expect("nest.boom").id();

  // The first cell completes its `text` and then fails its `String!`, which discards the cell and
  // stops there: an element of `[Cell]` is a nullable position.
  let text = executor.poll_resolve(&mut space).expect("text").id();
  executor.handle_resolved(&mut space, text, Value::Text);
  let inner = executor
    .poll_resolve(&mut space)
    .expect("the cell's boom")
    .id();
  executor.handle_field_error(inner, "boom");

  let root = 0;
  let (nest_slot, bulk_slot, drained, planted) = {
    let slots = &executor.split_ref().1.slots;
    let nest_slot = slots[root].first_child;
    let bulk_slot = slots[nest_slot as usize].first_child;
    let drained = slots[bulk_slot as usize].first_child;
    let planted = slots[drained as usize].first_child;
    assert!(
      slots[drained as usize].discarded,
      "the failing cell is discarded"
    );
    assert!(
      slots[planted as usize].discarded,
      "and so is every slot under it, which is what a later discard stops at"
    );
    assert!(
      matches!(slots[planted as usize].state, State::Null),
      "the cell's own discard emptied it"
    );
    (nest_slot, bulk_slot, drained, planted)
  };
  let _ = (nest_slot, bulk_slot);

  // The remaining cells complete normally, and then `nest` is nulled over the top of the drained
  // one.
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  executor.split().1.slots[planted as usize].state = State::Leaf(Value::Text);
  executor.handle_field_error(outer, "boom");

  let slots = &executor.split_ref().1.slots;
  assert!(
    matches!(slots[planted as usize].state, State::Leaf(_)),
    "nulling `nest` walked over the drained cell and not through it"
  );
  let live = slots[drained as usize].next_sibling;
  assert!(
    matches!(slots[live as usize].state, State::Null),
    "while the cells that still held values were emptied"
  );

  let response = executor.poll_response().expect("nothing is outstanding");
  assert_eq!(response.error_count(), 2);
  let Node::Object(mut fields) = response.data() else {
    panic!("the root is an object")
  };
  let (key, value) = fields.next().expect("`nest`");
  assert_eq!(key.to_string(), "nest");
  assert!(
    matches!(value, Node::Null),
    "and the planted value is not readable, because `nest` answers null above it"
  );
}

/// The collection scratch cannot grow past what the ceiling that refuses the request permits.
///
/// # What was wrong, and why it needed a test from inside
///
/// Collection stages every surviving selection into `scratch_fields` before `expand` checks
/// `max_response_metadata`, so the buffer used to grow under the **visit** budget — the loosest
/// ceiling on the path — while the operation was refused by the metadata budget. `reset` reuses the
/// scratch rather than shrinking it, so one wide refused request left that capacity resident on a
/// long-lived executor, and a wide enough one could exhaust memory before producing the very budget
/// error that was going to refuse it.
///
/// Capacity is not observable through any public API — a leak and a limit produce the same response
/// — so this is the same reason `a_drained_subtree_is_not_walked_again` lives in here.
///
/// # The numbers, and which one makes it fire
///
/// `max_response_metadata` is **8**, so the root's collection may stage four selections: each
/// becomes two metadata entries when committed, and `(4 + 1) * 2 > 8` refuses the fifth. The query
/// asks for **4096** aliases of one field, all valid.
///
/// **4096 against a bound of 64 is what makes this discriminate.** Before the charge the buffer
/// reached the full width and its capacity with it, so the assertion fails by roughly sixty-four
/// times; after it, the buffer never holds more than four. A narrower query — anything under the
/// bound — would pass against the defect and prove nothing, which is the trap a sibling line hit
/// tonight with a fixture that was wide but not wide enough.
#[cfg_attr(
  miri,
  ignore = "AN ALLOCATION GATE, AND NOT A MIRI SUBJECT. What is asserted below is the staging \
            buffer's capacity against the metadata ceiling that refuses it, which is the shape of \
            an allocation, re-derived by an interpreter out of the same MIR, and not a question of \
            undefined behaviour. Its fixture is a 4 096-alias selection set. Found by the \
            five-minute detector's measurement: over five minutes under `cargo miri test` on \
            aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's header carries the \
            table. Declared in `ci/miri_scope.py`'s ignore table, which is what stops this from \
            being a coverage cut nobody chose."
)]
#[test]
fn collection_scratch_cannot_outgrow_the_ceiling_that_refuses_it() {
  const WIDTH: usize = 4096;
  const CAPACITY_BOUND: usize = 64;

  let mut query = std::string::String::from("{");
  for i in 0..WIDTH {
    query.push_str(&std::format!(" k{i}: nest {{ boom }}"));
  }
  query.push_str(" }");

  let (schema, document) = compile(&query);
  let limits =
    Limits::default().with_max_response_metadata(NonZeroU32::new(8).expect("eight is not zero"));
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  // Scoped, so the borrow ends before the scratch is read — `Response` borrows the executor.
  let errors = {
    let response = executor.poll_response().expect("nothing is outstanding");
    response.error_count()
  };
  assert_eq!(
    errors, 1,
    "the root's selection set is refused for metadata, which is the point of the fixture"
  );

  let scratch = &executor.split_ref().1.scratch;
  assert!(
    scratch.fields.capacity() <= CAPACITY_BOUND,
    "the staging buffer grew to {} entries against a ceiling that admits four; before the charge \
     it followed the {WIDTH}-wide selection set instead of the ceiling that refused it",
    scratch.fields.capacity()
  );
  assert!(
    scratch.groups_capacity() <= CAPACITY_BOUND,
    "groups grows at most one per selection, so bounding the selections bounds it — {} says \
     otherwise",
    scratch.groups_capacity()
  );
}

// ------------------------------------------------------------------------------------------
// Collection costs what it charges, and it charges what it costs
// ------------------------------------------------------------------------------------------
//
// al8n/smear#141 and the flat fragment chain are one defect wearing three faces: the response
// key's interner entry, the key's group and a spread's fragment were each found by a linear scan,
// once per selection, so `n` selections over `n` names cost `n²` before the first field request
// existed. Measured on this tree beforehand: 8,000 distinct keys spent 61 ms inside `start()` and
// a 50,000-link chain spent 2.1 s.
//
// # Why the gate is two-sided, and why it lives in here
//
// A quadratic collection and a linear one return the same response, so nothing outside the crate
// can tell them apart except a clock. What *is* observable from inside is the visit budget, whose
// unit is now one per selection examined, one per entry a name lookup compares, and one per
// definition and fragment the index pass handles — so the counter is the work count, and the
// fixtures below pin it from both directions:
//
// - the **upper** bound is red if a lookup goes back to scanning, because a scan charges what it
//   compares and a scan compares the document;
// - the **lower** bound is red if a lookup or a table's *population* stops charging — including a
//   scan that was reintroduced *and* left uncharged, which is the regression an upper bound alone
//   cannot see, since removing the count is the cheapest way to satisfy it.
//
// # Charging a lookup is half the question; the other half is where the table came from
//
// The fragment table was filled at executor construction, from names the document chooses, outside
// the budget entirely — so a charged lookup bounded a run an adversary had built for free, and the
// bound was hollow. Three of the fixtures below are about the population rather than the lookup:
// that indexing is charged, that its cost does not depend on the names, and that a run is
// abandoned at the ceiling instead of after it.
//
// The one lookup no bound reaches is the group, which is a direct index with no loop to charge. No
// counter can see work that declines to count itself; that one is held by review and by the
// timings, not by a gate.

/// A schema with one field, so a document can be as wide or as deep as the fixture wants.
const ONE_FIELD: &str = "type Query { a: String }";

/// Collects `query`'s root selection set and returns what it charged the visit budget.
fn collection_work(sdl: &str, query: &str) -> u32 {
  let (schema, document) = compile_against(sdl, query);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  executor.collection_work()
}

/// `n` repeats of one response key charge an exact total, and every term of it is named.
///
/// Exact rather than bounded because nothing about it depends on the hash: one key means one bucket
/// with one entry, so the first selection interns after comparing nothing and every later one
/// matches on its first comparison.
///
/// The terms, and the arithmetic is written out rather than folded so a moved number says which one
/// moved. The key is `a`, one byte, so every [`byte_units`] below is `1`.
///
/// - draft §6.1's lookup over the document's one definition;
/// - one visit per selection examined;
/// - the **first** intern: one pass to hash the key, no entry to compare, one pass to copy it into
///   the arena;
/// - each **later** intern: one pass to hash, one entry compared, and one pass to `memcmp` it —
///   reached only because the stored hash and the length agreed, which on a repeat of the same key
///   they always do;
/// - `expand`'s probe of the field's own spelling, once for the one group the repeats collapse to.
///
/// **The plants.** Delete the entry charge and the `n - 1` comparisons go. Delete either
/// `take_bytes` and the total stops moving with the key's length — which
/// `distinct_response_keys_are_linear_however_they_are_spelled` measures across lengths and this
/// one pins at one.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is the exact units 1 024 \
            repeats of one response key cost — one comparison per repeat after the first, which is \
            arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 26.2 s under \
            Stacked Borrows and over nine and a half minutes under Tree Borrows, alone under \
            `cargo miri test` on aarch64-apple-darwin, 2026-09-25. The file's header carries the \
            table. Declared in `ci/miri_scope.py`'s ignore table, which is what stops this from \
            being a coverage cut nobody chose."
)]
#[test]
fn a_repeated_response_key_charges_one_comparison_each_time() {
  use crate::collect::byte_units;

  const REPEATS: u32 = 1024;
  /// The document is one shorthand operation, which is what draft §6.1's lookup reads.
  const LOOKUP: u32 = 1;
  /// `a`, the one response key and also the one field name `expand` probes.
  const KEY: usize = 1;

  let mut query = std::string::String::from("{");
  for _ in 0..REPEATS {
    query.push_str(" a");
  }
  query.push_str(" }");

  let pass = byte_units(KEY);
  let first_intern = 2 * pass;
  let later_intern = (REPEATS - 1) * (2 * pass + 1);
  let expand_probe = pass;

  assert_eq!(
    collection_work(ONE_FIELD, &query),
    LOOKUP + REPEATS + first_intern + later_intern + expand_probe,
    "one definition read by draft §6.1, {REPEATS} selections examined, {} comparisons to find the \
     one interned key each time after the first, and {pass} unit(s) for every pass any of them \
     makes over the key's bytes; a smaller total means a name lookup is not charging what it \
     compares, or is charging entries where the work is bytes",
    REPEATS - 1
  );
}

/// `n` *distinct* response keys stay linear **however they are spelled**: al8n/smear#141,
/// al8n/smear#172 and al8n/smear#196 together.
///
/// Distinct on purpose, and a fixture edited to repeat a key destroys the case. A repeated key
/// interns once and then finds a one-entry table, so it measures like a fix whether or not
/// anything was fixed — against all three scans at once.
///
/// # One spelling is not a case, and five of them are not either
///
/// The version al8n/smear#141 shipped named its keys `k0 … k4095` and bounded the total by
/// `3 * KEYS`. It passed for a reason with nothing to do with the property under test: `k{i}` is
/// the one ordinary spelling the unfinalized multiply-fold happened to scatter. Substituting
/// `field{i}` — same count, same shape — measured **169,785** against that same 12,288 ceiling.
/// Honest input, no collision search, red by 13.8×.
///
/// al8n/smear#172 replaced it with five *named* spellings and an absolute two-sided count, and the
/// second half of that was right: a **ratio** cannot do this job, because the quantity it would
/// divide by is the one that depends on the spelling, and a denominator that grows with the defect
/// hides it. Time ratios are worse still — five interleaved passes spread 35%, while these integer
/// counts reproduce exactly.
///
/// The first half was the same mistake one round later. Five exemplars are five points, and what
/// the hash does is **positional**: it turns on how many values a byte position takes and on where
/// a chunk boundary falls among the varying bytes. All five named rows sat on one side of that
/// plane, and 4,096 eight-digit base-36 aliases — `x00000000 … x0000035r`, a document a generator
/// writes — charged **11,943** units against this ceiling of 8,192, with base-63 at **18,401**.
/// Two of the five named rows were already emitting duplicate hashes (4,004 and 3,996 for 4,096
/// names) and stayed green because the duplicates were few. al8n/smear#196.
///
/// # So the rows are generated by crossing the two axes that decide it
///
/// Radix — 10, 16, 36 and 63, the alphabets a counter is written in — against width, chosen so the
/// varying bytes land before, on and after **both** chunk boundaries. Twenty-four rows for six
/// lines of code, and the coordinates of a failure name the mechanism instead of naming a fixture:
/// the rows that fail without the fold between rounds are exactly widths 8 and 16 at radices 36 and
/// 63, which is "one byte past a boundary" written down.
///
/// The five named spellings stay above them. `k{i}` is the row that stayed green under every plant
/// this gate has had, and deleting it would delete the evidence for why one row is not a gate.
///
/// # The plants, and they land on different rows
///
/// Delete the `finalize` call from `smear_compiler::schema::hash_bytes`: `field{i}` reads 12,388 and the four
/// width-6 rows read 44,687, 114,177, 360,209 and **776,036** — short names, where the fold between
/// rounds cannot help because for eight bytes or fewer its loop body never runs. Delete
/// `h ^= h >> 32` instead: the width-8 and width-16 rows at radices 36 and 63 read 11,943, 11,766,
/// 18,401 and 17,568, and every width-6 row stays green. Each defect leaves the other one's rows
/// passing, which is the whole reason both axes are here.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that 4 096 distinct \
            response keys cost between a floor and one comparison per key in every spelling, which \
            is arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: over five \
            minutes under `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). \
            The file's header carries the table. Declared in `ci/miri_scope.py`'s ignore table, \
            which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn distinct_response_keys_are_linear_however_they_are_spelled() {
  const KEYS: u32 = 4096;

  /// The **comparisons**, over and above every term of the total that is not one.
  ///
  /// That subtraction is al8n/smear#172's doing and it makes the gate sharper, not looser. The
  /// ledger now also charges a pass over every key's bytes — hashing it and copying it into the
  /// arena — and those terms grow with the *width* axis this fixture varies on purpose, so a
  /// ceiling over the whole total would have had to be loose enough to admit the widest row and
  /// would then have admitted a clustering hash on the narrowest. `row` computes what a row owes
  /// before a single comparison, and these two bound what is left.
  ///
  /// The comparison term is what this gate is about, and it is under one per key: with the whole
  /// 64-bit hash mixed, every row below costs about three quarters of a comparison per key — summed
  /// over every table size the interner grows through, not just the last. One per key is that with
  /// room, and still three orders of magnitude under the scan.
  const CEILING: u32 = KEYS;

  /// A lookup that compares nothing costs exactly the overhead, so a floor above it catches a
  /// charge deleted outright — which `work > KEYS` alone did not.
  const FLOOR: u32 = KEYS / 2;

  const NAMED: [&str; 5] = [
    "k{i}",
    "field{i}",
    "h{i:0>8}",
    "user{i:0>4}Name",
    "pppp{i:04x}",
  ];
  const RADICES: [&[u8]; 4] = [
    b"0123456789",
    b"0123456789abcdef",
    b"0123456789abcdefghijklmnopqrstuvwxyz",
    b"0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_",
  ];
  /// A name is `x` plus the counter, so these are lengths 7, 8, 9, 16, 17 and 18.
  const WIDTHS: [usize; 6] = [6, 7, 8, 15, 16, 17];

  fn named(scheme: usize, index: u32) -> std::string::String {
    match scheme {
      0 => std::format!("k{index}"),
      1 => std::format!("field{index}"),
      2 => std::format!("h{index:0>8}"),
      3 => std::format!("user{index:0>4}Name"),
      _ => std::format!("pppp{index:04x}"),
    }
  }

  fn generated(radix: &[u8], width: usize, index: u32) -> std::string::String {
    let mut digits = std::vec![radix[0]; width];
    let mut rest = index as usize;
    for slot in (0..width).rev() {
      digits[slot] = radix[rest % radix.len()];
      rest /= radix.len();
    }
    let mut name = std::string::String::from("x");
    name.push_str(core::str::from_utf8(&digits).expect("ascii"));
    name
  }

  /// The query for one spelling, and everything its total costs that is **not** a comparison.
  ///
  /// Derived from the row's own names rather than written down, for the reason the collision search
  /// in `smear_compiler::graphql::scratch` gives: a term computed from the fixture moves when the
  /// fixture does, and a term copied out of a measurement goes stale silently.
  fn row(spell: impl Fn(u32) -> std::string::String) -> (std::string::String, u32) {
    use crate::collect::byte_units;

    let mut query = std::string::String::from("{");
    // Draft §6.1's one definition.
    let mut overhead = 1;
    for index in 0..KEYS {
      let key = spell(index);
      // One visit for the selection, two passes over the key's bytes to intern it — hashing it and
      // copying it into the arena, since a distinct key never reaches the `memcmp` — and one pass
      // over the field's own one-byte spelling for `expand`'s schema probe.
      overhead += 1 + 2 * byte_units(key.len()) + byte_units(1);
      query.push_str(&std::format!(" {key}: a"));
    }
    query.push_str(" }");
    (query, overhead)
  }

  let mut rows: std::vec::Vec<(std::string::String, std::string::String, u32)> =
    std::vec::Vec::new();
  for (scheme, label) in NAMED.iter().enumerate() {
    let (query, overhead) = row(|index| named(scheme, index));
    rows.push(((*label).into(), query, overhead));
  }
  for radix in RADICES {
    for width in WIDTHS {
      let (query, overhead) = row(|index| generated(radix, width, index));
      rows.push((
        std::format!("x{{i:radix {} width {width}}}", radix.len()),
        query,
        overhead,
      ));
    }
  }

  for (label, query, overhead) in &rows {
    let (floor, ceiling) = (overhead + FLOOR, overhead + CEILING);
    let work = collection_work(ONE_FIELD, query);
    assert!(
      work > floor,
      "{work} units for {KEYS} distinct keys spelled {label}, under a floor of {floor}. A probe \
       that succeeds or fails still compares something, and {overhead} is what interning them free \
       of charge reads as",
    );
    assert!(
      work <= ceiling,
      "{work} units for {KEYS} distinct keys spelled {label}, against a ceiling of {ceiling} — \
       {overhead} of which is the walk, the interning passes and the schema probes, so the \
       comparisons are {}. Scanning the names instead of probing them costs about {}; a total \
       between the two is the hash dropping an honest document's names into a handful of buckets, \
       which is what the avalanche step and the fold between rounds in `smear_compiler::schema::hash_bytes` \
       exist to stop",
      work.saturating_sub(*overhead),
      u64::from(KEYS) * u64::from(KEYS) / 2
    );
  }
}

/// A flat fragment chain stays linear, which is the other half of the same defect.
///
/// The chain's *depth* is already pinned by `a_flat_fragment_chain_no_longer_ends_the_process` in
/// `smear/tests/proto_execute.rs`, which is the regression for the abort. This is its *cost*: the
/// walk stopped spending native frames but still scanned every definition in the document once per
/// spread, so a chain that no longer killed the process still took quadratic time to answer.
///
/// Eight terms, all linear in the chain: draft §6.1's lookup over the definitions, the index pass
/// over them again, one push per fragment, one visit per selection, about one comparison per
/// spread, and — al8n/smear#172 — a pass over the bytes of each spread's name to hash it, another
/// over the one it matches, and one over each fragment's type condition before the schema is probed
/// with it. Every name here is short enough for a pass to be one unit, so the total is about eight
/// units a link.
///
/// The bound is two-sided and both sides are what matters: eight a link against the `LINKS² / 2`
/// that scanning the definitions per spread costs is three orders of magnitude, so a ceiling with
/// room in it still separates linear from quadratic.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that collecting a 4 \
            096-link fragment chain costs between six and ten units per link, which is arithmetic \
            an interpreter re-derives out of the same MIR rather than a question of undefined \
            behaviour. Found by the five-minute detector's measurement: over five minutes under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25), and still \
            running after 7 025 to 9 318 s in three Stacked Borrows cells of run 35944196326 when \
            the job ceiling cancelled them. The file's header carries the table. Declared in \
            `ci/miri_scope.py`'s ignore table, which is what stops this from being a coverage cut \
            nobody chose."
)]
#[test]
fn a_flat_fragment_chain_is_linear() {
  const LINKS: u32 = 4096;

  let work = collection_work(ONE_FIELD, &fragment_chain(LINKS));
  assert!(
    work >= 6 * LINKS,
    "the index pass alone is a definition and a fragment each, every spread is a visit, and \
     resolving one hashes its name and compares at least the entry it returns; {work} units for \
     {LINKS} links is short of that, which is what an unindexed table, an uncharged one, or one \
     charging entries where the work is bytes reads as"
  );
  assert!(
    work <= 10 * LINKS,
    "{work} units for a {LINKS}-link chain. Scanning the definitions per spread costs about {} \
     instead",
    u64::from(LINKS) * u64::from(LINKS) / 2
  );
}

/// A second operation on one executor charges exactly what the first charged.
///
/// # Why this is the general form of the escape, and the response-level fixture is not
///
/// `a_refused_request_is_refused_again_on_the_same_executor` in `tests/proto_execute.rs` is the
/// regression for the defect that was found: the fragment index survived `reset` and so did the
/// charge for building it, so the second `start` skipped the pass and a refused request was served.
/// That fixture compares *answers*, which means it can only fire when the budget happens to sit
/// between the two totals — it is tuned to one discrepancy, and it had to be, because the answer is
/// all a client can see.
///
/// This compares the totals. A charge that moves between operations turns it red whether or not any
/// ceiling is close enough for a caller to notice today, which is the difference between pinning
/// the bug that was found and pinning the class it belongs to: everything an operation pays for has
/// to be paid again by the next one, and the tables that *survive* `reset` are exactly where that
/// stops being automatic. Phases 2–8 will add more of them.
///
/// # It reads every cumulative ceiling, because reading one of them was a claim about four
///
/// The first version of this compared `collection_work()` — `max_selection_visits`, and nothing
/// else — under a residual that claimed the whole class. Three ceilings were outside it:
/// `max_response_slots`, `max_response_metadata` and `max_interned_bytes`. A structure kept across
/// `reset` that let a second operation reuse *positions*, *metadata* or *arena bytes* it had not
/// paid for was a defect of exactly the shape this fixture is named after, and every gate in the
/// suite was green on it. Comparing one number and asserting a property over four is the residual
/// form this program has lost the most rounds to.
///
/// So the comparison is `Charges`, which is one field per ceiling that accumulates, each read as
/// the quantity that ceiling's own check tests. `max_in_flight` is the one that is absent, and
/// `collect::Visits` says why and what else is left to review.
///
/// # Every row has to be able to move
///
/// A row whose value is zero in both runs cannot fail, so widening the comparison would otherwise
/// buy three assertions that always hold. The lower bounds below are what keep them live, and they
/// are also the fixture's maintenance obligation: this document is what decides which populations
/// the gate reaches, and a structure phases 2–8 add that no selection here exercises needs a
/// selection adding, or a gate of its own.
///
/// The document exercises the index pass over the definitions, a fragment lookup per spread, and
/// both a distinct and a repeated response key per selection — so every position, every metadata
/// entry and every arena byte the two runs compare is one this query asked for.
#[test]
fn a_second_operation_charges_what_the_first_did() {
  const LINKS: u32 = 64;
  const KEYS: u32 = 64;

  let mut query = std::string::String::from("{ ...F0 a a");
  for index in 0..KEYS {
    query.push_str(&std::format!(" k{index}: a"));
  }
  query.push_str(" }\n");
  for index in 0..LINKS {
    query.push_str(&std::format!(
      "fragment F{index} on Query {{ ...F{} }}\n",
      index + 1
    ));
  }
  query.push_str(&std::format!("fragment F{LINKS} on Query {{ a }}\n"));

  let (schema, document) = compile_against(ONE_FIELD, &query);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);

  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let first = executor.charges();
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves a second time");
  let second = executor.charges();

  assert!(
    first.visits > 3 * LINKS,
    "the fixture has to cost something: {first:?}"
  );
  assert!(
    first.slots > 0,
    "no position was created, so the slots row cannot tell two operations apart: {first:?}"
  );
  assert!(
    first.metadata > 0,
    "no metadata was committed, so that row cannot tell two operations apart: {first:?}"
  );
  assert!(
    first.interned > 0,
    "no name was interned, so the arena row cannot tell two operations apart: {first:?}"
  );
  assert_eq!(
    second, first,
    "the second operation charged {second:?} where the first charged {first:?}. Something this \
     executor kept from the first run is being reused by the second without being charged for, \
     which makes the ceiling a request meets depend on what the executor was asked before it"
  );
}

/// `{ ...F0 }` with `F0 → F1 → … → Fn`, every definition at nesting depth one.
fn fragment_chain(links: u32) -> std::string::String {
  let mut query = std::string::String::from("{ ...F0 }\n");
  for i in 0..links {
    query.push_str(&std::format!(
      "fragment F{i} on Query {{ ...F{} }}\n",
      i + 1
    ));
  }
  query.push_str(&std::format!("fragment F{links} on Query {{ a }}\n"));
  query
}

// ------------------------------------------------------------------------------------------
// The fragment table's population, which is where a charged lookup was resting on nothing
// ------------------------------------------------------------------------------------------

/// A refused index pass reserves no storage, which is a different property from refusing.
///
/// # The verdict is not what moves, so a fixture keyed on the verdict cannot see this
///
/// `Fragments::build` charges twice — the definitions, then the fragments — and a document can put
/// a ceiling between them. When the second charge is refused the answer is a refusal, on this call
/// and on every retry: `reset` rebuilds `Visits`, so the same document under the same limits pays
/// the same two amounts in the same order and hears the same no. Every assertion about the
/// *response* is therefore already satisfied by the defect, including
/// `a_refused_request_is_refused_again_on_the_same_executor`, which was written for the escape one
/// round earlier and passes over this one.
///
/// What moved was memory. `build` used to learn the fragment count by **populating** the table and
/// charging for what it had populated, clearing the vector when the charge was refused — and a
/// cleared vector keeps its capacity. The table is owned by the executor and kept across `reset` by
/// design, so a refused operation left a fragment-sized allocation that no ceiling had admitted,
/// no later operation could use, and no retry would free. An adversary could not change the answer;
/// it could make a refusal cost memory that outlived it.
///
/// So this reads capacity, and it reads it on both sides of the ceiling. The refused half is the
/// regression. **The served half is what keeps the refused half from being vacuous**: it says
/// `fragment_reserved()` is an observable that moves, so `== 0` is a statement about this run and
/// not about an accessor that always answers zero.
///
/// # The numbers
///
/// `fragment_chain(LINKS)` is `LINKS + 1` fragments in `LINKS + 2` definitions, spread from a root
/// selection set of one selection. The walk charges that selection, then the pass charges
/// `LINKS + 2` for the definitions and `LINKS + 1` for the fragments. A ceiling of `LINKS + 3`
/// admits the selection and the definitions **exactly**, leaving nothing for the population — which
/// is the one refusal this fixture is about. `spent()` is asserted to have reached the definitions
/// charge, so a fixture mis-tuned low enough to be refused at the *first* charge fails instead of
/// passing for the wrong reason.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is the exact units a \
            refused index pass spends and that it reserves no fragment storage — a charge and a \
            capacity, which is arithmetic an interpreter re-derives out of the same MIR rather \
            than a question of undefined behaviour. Found by the five-minute detector's \
            measurement: 82.1 s under `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, \
            2026-09-25). The file's header carries the table. Declared in `ci/miri_scope.py`'s \
            ignore table, which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_refused_index_pass_reserves_no_fragment_storage() {
  const LINKS: u32 = 256;
  /// Definitions in `fragment_chain(LINKS)`: the operation and `LINKS + 1` fragments.
  const DEFINITIONS: u32 = LINKS + 2;
  /// Draft §6.1's lookup, which reads every definition because no operation name is given.
  const LOOKUP: u32 = DEFINITIONS;
  /// The lookup, one selection, then one unit per definition the index pass walks. The fragment
  /// charge is what will not fit.
  const UP_TO_THE_POPULATION: u32 = LOOKUP + 1 + DEFINITIONS;

  let query = fragment_chain(LINKS);
  let (schema, document) = compile_against(ONE_FIELD, &query);

  let mut space = Space;
  let mut refused = Executor::with_limits(
    &schema,
    &document,
    Limits::default()
      .with_max_selection_visits(NonZeroU32::new(UP_TO_THE_POPULATION).expect("not zero")),
  );
  refused
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  let spent = refused.collection_work();
  assert_eq!(
    spent, UP_TO_THE_POPULATION,
    "the fixture only says anything if the index pass's definitions charge was accepted and the \
     fragment charge was the one refused. {spent} units against the {UP_TO_THE_POPULATION} this \
     ceiling admits means the run was refused somewhere earlier — at draft §6.1's own lookup, \
     which now spends {LOOKUP} of them before collection begins, or at the definitions charge \
     itself"
  );
  let errors = {
    let response = refused.poll_response().expect("nothing is outstanding");
    response.error_count()
  };
  assert_eq!(
    errors, 1,
    "and the request is refused, which is the state whose cost is under test"
  );
  assert_eq!(
    refused.fragment_reserved(),
    0,
    "the refused pass left room for {} fragment-table entries on an executor that keeps this table \
     across `reset`. The verdict is right and stays right — the retry is refused too — so nothing \
     about the response can show this: what a refusal costs is what moved, and it outlives every \
     retry",
    refused.fragment_reserved()
  );

  // The other side of the same ceiling, so that the zero above is a fact about a refusal rather
  // than about an accessor that cannot report anything else.
  let mut served = Executor::new(&schema, &document);
  served
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  assert!(
    served.fragment_reserved() >= (LINKS + 1) as usize,
    "an admitted pass indexes {} fragments, so it has to reserve at least that much; {} says the \
     capacity this fixture watches is not the capacity the pass allocates",
    LINKS + 1,
    served.fragment_reserved()
  );
}

/// The index pass reads each definition once, so a document of operations is not scanned twice.
///
/// # The totals cannot see this, for the same reason the refusal above could not
///
/// `Fragments::build` spends `definitions` for the walk that finds the fragments and `fragments`
/// for the pushes that index them, and it spends both **up front** — out of a slice length and a
/// count taken before either is used. The total is therefore a function of the document alone: it
/// reads the same whether the pass walks the definitions once or twice. The population used to walk
/// them a second time, `fill` taking the slice and sieving the fragments back out of it, and every
/// gate here was green over that — including the two exact-total ones, which are exact about a
/// number that did not move.
///
/// What moved is the work, and the second walk is the half of it that no charge bounds. A document
/// is free to be nearly all operations, so `definitions` and `fragments` can be as far apart as the
/// client likes: below, `DEFINITIONS + FRAGMENTS` units admit a pass that reads `2 × DEFINITIONS`
/// definitions — more definition reads than the entire operation has budget for.
///
/// `Fragments::walked` is the count taken at the read, and it is the only thing that separates the
/// two versions. That is the role `Fragments::compares` plays for a probe run charged after the
/// fact, one step further out: there, the charge and the count agreed under both versions; here the
/// charge is not even taken per item, so it agrees with itself twice over.
///
/// # The document and the ceiling
///
/// `OPERATIONS` named operations and one fragment, spread by the operation the run selects — which
/// is the **first**, so draft §6.1's lookup stops at it, reads one definition and contributes
/// nothing to the walk under test. The ceiling is what the request costs to the unit: that one
/// definition, the root's one spread, the pass, the one comparison that finds the fragment, and
/// the one field inside it. It sits in the window the defect lives in — above
/// `DEFINITIONS + FRAGMENTS`, so the pass is admitted and the request is served, and far below
/// `2 × DEFINITIONS + FRAGMENTS`, so the second walk is one nobody paid for.
///
/// **The `LOOKUP` term is one and not `DEFINITIONS`, which is the second thing this fixture pins.**
/// `Executor::operation_definition` charges before each definition it reads rather than for the
/// slice it may read, so a named lookup that matches on the first definition costs one — and a
/// version charging the length up front needs `DEFINITIONS` more units than this ceiling has and
/// refuses a request it had the budget to serve.
///
/// **The plant.** Give `Paid` the definitions slice back and let `fill` filter it into `defs`
/// instead of moving the selection in, counting what it reads as every reader in that module does.
/// `walked` doubles, and the response, all four totals in `Charges` and `fragment_reserved()` stay
/// exactly as they are.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that the index pass \
            reads each of 513 definitions once and spends exactly the budget it was given, which \
            is arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 114.1 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn the_index_pass_reads_each_definition_once() {
  /// Named operations, so that what the pass walks is overwhelmingly not fragments.
  const OPERATIONS: u32 = 512;
  /// The one fragment the selected operation spreads.
  const FRAGMENTS: u32 = 1;
  /// Hashing that fragment's name, which `Table::fill` does to decide its bucket. `F` is one byte,
  /// so the pass over it is one unit. al8n/smear#196.
  const FRAGMENT_NAMES: u32 = 1;
  /// What one walk of the document reads.
  const DEFINITIONS: u32 = OPERATIONS + FRAGMENTS;
  /// Draft §6.1's lookup, which matches `Op0` on the document's first definition and stops.
  const LOOKUP: u32 = 1;
  /// Everything the request costs that is not the lookup or the index pass, and every name in it
  /// is short enough that a pass over its bytes is one unit.
  ///
  /// The root's spread and the field inside the fragment are a visit each. Resolving the spread
  /// hashes `F` (one), compares the one entry it finds (one) and `memcmp`s it (one). The fragment's
  /// `on Query` condition is hashed before the schema is probed with it (one). Interning `a` hashes
  /// it and copies it (two), and `expand` hashes the same spelling again to resolve the field
  /// against the schema (one).
  const REST: u32 = 2 + 3 + 1 + 2 + 1;
  /// The whole request.
  const BUDGET: u32 = LOOKUP + DEFINITIONS + FRAGMENTS + FRAGMENT_NAMES + REST;

  let mut query = std::string::String::from("query Op0 { ...F }\n");
  for index in 1..OPERATIONS {
    query.push_str(&std::format!("query Op{index} {{ a }}\n"));
  }
  query.push_str("fragment F on Query { a }\n");

  let (schema, document) = compile_against(ONE_FIELD, &query);
  let mut space = Space;
  let mut executor = Executor::with_limits(
    &schema,
    &document,
    Limits::default().with_max_selection_visits(NonZeroU32::new(BUDGET).expect("not zero")),
  );
  executor
    .start(&mut space, Some("Op0"), Value::Obj)
    .expect("the operation resolves");
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }

  let spent = executor.collection_work();
  let walked = executor.fragment_definitions_walked();
  assert_eq!(
    spent, BUDGET,
    "the ceiling is meant to be this request's own cost to the unit, so that being served says the \
     budget was enough and not that it had slack; {spent} spent against {BUDGET} means the fixture \
     is no longer tuned to what it is watching"
  );
  let errors = {
    let response = executor.poll_response().expect("nothing is outstanding");
    response.error_count()
  };
  assert_eq!(
    errors, 0,
    "the request costs exactly what it was given, so it has to be served; a refusal here would \
     leave the count below measuring a pass that was abandoned rather than one that walked once"
  );
  assert_eq!(
    walked,
    u64::from(DEFINITIONS),
    "the pass read {walked} definitions under a ceiling of {BUDGET} units, every one of which this \
     request spent somewhere. One walk is what the `definitions` charge buys; a second is a scan of \
     the document's {OPERATIONS} operations, priced by nothing and bounded by nothing the fragment \
     count can express"
  );
}

/// How many fragments the colliding fixtures define.
///
/// Small because finding them costs about `COLLIDING × buckets` trial hashes, and the property
/// under test does not get truer with more of them: one bucket holding every name is the worst
/// case at any size.
const COLLIDING: usize = 512;

/// Definitions in a colliding fixture: its fragments, plus the operation that spreads one.
const COLLIDING_DEFINITIONS: u32 = COLLIDING as u32 + 1;

/// The index pass's charge for a colliding fixture: one per definition walked, one per fragment
/// pushed, and one `byte_units` for each name `Table::fill` hashes to decide its bucket.
///
/// Derived from the names rather than written down, for the reason `colliding_spread_cost` gives:
/// the search that produces them does not promise how long they are, and a term over their bytes
/// has to move when they do. A push is a constant and the hash in front of it is not — the count
/// charges alone left `fill` reading every spelling for free, which is the wrong-dimension defect
/// this module's other rows are about, at the one site where the charge in front was a count.
/// al8n/smear#196.
fn colliding_index_cost(names: &[std::string::String]) -> u32 {
  use crate::collect::byte_units;

  COLLIDING_DEFINITIONS
    + COLLIDING as u32
    + names.iter().map(|name| byte_units(name.len())).sum::<u32>()
}

/// Draft §6.1's lookup over a colliding fixture, which every one of them enters with no operation
/// name — so it reads every definition, because ambiguity is only decidable at the end.
const COLLIDING_LOOKUP: u32 = COLLIDING_DEFINITIONS;

/// `COLLIDING` fragment names that the index puts in **one** bucket, in the order it will see them.
fn colliding_fragment_names() -> std::vec::Vec<std::string::String> {
  colliding_names("f", (COLLIDING.next_power_of_two() * 2 - 1) as u32)
}

/// `COLLIDING` names beginning `prefix` that all land in one bucket of a table masked by `mask`.
///
/// Derived from the index's own hash rather than hardcoded, so it stays a colliding set if the hash
/// changes. That is the point: a list of literal names would silently stop colliding and the
/// fixtures would go on passing against a table they no longer stress.
///
/// **A set colliding under `mask` collides under every smaller one**, since a narrower mask keeps a
/// subset of the same bits. That is what lets the interner fixture pick one `mask` and have it hold
/// through every rehash the table does on its way to that size.
fn colliding_names(prefix: &str, mask: u32) -> std::vec::Vec<std::string::String> {
  colliding_names_of(prefix, mask, COLLIDING, 0)
}

/// `count` names that land in one bucket of `mask + 1`: `prefix`, then a counter zero-padded to at
/// least `width` digits.
///
/// The padding is what lets the *same* collision structure be searched for at several **lengths**,
/// which is the axis a ledger over entries cannot see. Searched again per width rather than padded
/// after the fact, because padding a name changes its hash and so changes its bucket.
fn colliding_names_of(
  prefix: &str,
  mask: u32,
  count: usize,
  width: usize,
) -> std::vec::Vec<std::string::String> {
  let mut by_bucket: std::vec::Vec<std::vec::Vec<std::string::String>> =
    std::vec![std::vec::Vec::new(); mask as usize + 1];
  for candidate in 0u64.. {
    let name = std::format!("{prefix}{candidate:0width$}");
    let at =
      smear_compiler::schema::bucket(smear_compiler::schema::hash_bytes(name.as_bytes()), mask)
        as usize;
    by_bucket[at].push(name);
    if by_bucket[at].len() == count {
      return core::mem::take(&mut by_bucket[at]);
    }
  }
  unreachable!("the search is over an unbounded range")
}

/// A document defining every name in `names` as a fragment, whose operation spreads `spread`.
fn colliding_document(names: &[std::string::String], spread: &str) -> std::string::String {
  let mut query = std::format!("{{ ...{spread} }}\n");
  for name in names {
    query.push_str(&std::format!("fragment {name} on Query {{ a }}\n"));
  }
  query
}

/// Everything a colliding fixture costs beyond draft §6.1's lookup and the index pass, when the
/// one spread finds its fragment on the **first** entry it compares.
///
/// Derived from `spread`'s own length rather than written down, because half of it is a charge over
/// bytes and the search that produces these names does not promise how long they are.
///
/// The terms: the root's spread and the field inside the fragment are a visit each; resolving the
/// spread hashes the spelling, compares the bucket head and `memcmp`s it; the fragment's `on Query`
/// condition is hashed before the schema is probed with it; interning the field's key `a` hashes it
/// and copies it into an empty arena, comparing nothing; and `expand` hashes `a` again to resolve
/// the field against the schema.
fn colliding_spread_cost(spread: &str) -> u32 {
  use crate::collect::byte_units;

  let visits = 2;
  let lookup = 2 * byte_units(spread.len()) + 1;
  let condition = byte_units("Query".len());
  let key = 2 * byte_units("a".len());
  let probe = byte_units("a".len());
  visits + lookup + condition + key + probe
}

/// Indexing the document's fragments is charged, so a budget too small to hold it refuses.
///
/// **The plant for the finding this section exists for.** The table used to be filled in
/// `Executor::with_limits`, outside every ceiling, which meant a service building an executor per
/// execution paid `executions × definitions` unbudgeted — and, worse, that the charged *lookup*
/// below was bounding a probe run an adversary had been allowed to build for free.
///
/// Delete the charge in `Fragments::build` and the first half goes green while the document is
/// indexed for nothing, which is exactly the state this closed.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that indexing a \
            document's fragments is charged — refused one unit short of its cost and served at it, \
            which is arithmetic an interpreter re-derives out of the same MIR rather than a \
            question of undefined behaviour. Its fixture is `colliding_fragment_names()`, a search \
            that keeps every candidate it rejects live until 512 names share one bucket of 1 024. \
            Found by the five-minute detector's measurement: over five minutes under `cargo miri \
            test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's header carries \
            the table. Declared in `ci/miri_scope.py`'s ignore table, which is what stops this \
            from being a coverage cut nobody chose."
)]
#[test]
fn indexing_the_documents_fragments_is_charged() {
  let names = colliding_fragment_names();
  // The last name defined is the head of the bucket, so the one spread below finds it on its first
  // comparison and the total is the index pass plus a constant.
  let head = names.last().expect("the set is not empty").clone();
  let query = colliding_document(&names, &head);
  let (schema, document) = compile_against(ONE_FIELD, &query);

  let index = colliding_index_cost(&names);
  let refused = collected_under(&schema, &document, COLLIDING_LOOKUP + index - 1);
  assert!(
    refused.is_some(),
    "a budget one unit short of the index pass must refuse rather than index for free"
  );

  let rest = colliding_spread_cost(&head);
  let served = collected_under(&schema, &document, COLLIDING_LOOKUP + index + rest);
  assert_eq!(
    served, None,
    "and {rest} units past it is enough for the spread, its one comparison, the passes each of \
     those makes over a name, and the field it reaches"
  );
}

/// The index pass costs the same whatever the names are, which is what chaining buys.
///
/// Open addressing made the *build* the sharper half of the same defect: inserting `n` colliding
/// names probes `n²/2` slots, in a constructor no ceiling watched. Chaining pushes at a bucket head
/// and never probes, so this total is exact and every term in it is a count of something the
/// document has — not of something the names did to each other.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is the exact charge a \
            colliding fragment table costs, one unit per definition and fragment, which is \
            arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Its fixture is `colliding_fragment_names()`, a search that keeps \
            every candidate it rejects live until 512 names share one bucket of 1 024. Found by \
            the five-minute detector's measurement: over five minutes under `cargo miri test` on \
            aarch64-apple-darwin (Stacked Borrows, 2026-09-25), and 11 625 s on \
            x86_64-unknown-linux-gnu under Stacked Borrows on run 35944196326, where no Tree \
            Borrows cell saw it return. The file's header carries the table. Declared in \
            `ci/miri_scope.py`'s ignore table, which is what stops this from being a coverage cut \
            nobody chose."
)]
#[test]
fn a_colliding_fragment_table_costs_one_unit_per_definition_and_fragment() {
  let names = colliding_fragment_names();
  let head = names.last().expect("the set is not empty").clone();
  let query = colliding_document(&names, &head);

  // Draft §6.1's lookup over every definition, the index pass, and the constant every one of these
  // fixtures pays to spread the bucket's head once. The index term is what this gate watches: it is
  // one unit per definition and one per fragment, and `COLLIDING` names in a single bucket must not
  // move it, because chaining pushes at a head and never probes.
  let expected = COLLIDING_LOOKUP + colliding_index_cost(&names) + colliding_spread_cost(&head);
  assert_eq!(
    collection_work(ONE_FIELD, &query),
    expected,
    "{COLLIDING} fragment names in one bucket must cost one unit each to index and no more; a \
     total above this is an insertion whose cost depends on the names"
  );
}

/// The collection ledger tracks the **bytes** a document-chosen name costs, not merely the entries
/// it walks past.
///
/// # Why a third gate, when the two above already price the pile-up and the chain
///
/// Those price *entries*: `k` colliding names walk `k²/2` of them and the budget records `k²/2`.
/// Neither says anything about `L`, the length of the names, and draft §2.1.9 puts no local ceiling
/// on one. Charging entries while running bytes recorded `O(k²)` and ran `O(k² · L)` — about 512
/// aliases of thirty-two kilobytes fit under the default `max_interned_bytes`, and their 130,816
/// charged comparisons moved roughly four gigabytes. It does not even need the pile-up: a single
/// long key looked up once per object position hashes and `memcmp`s its whole length for the one or
/// two units the entry costs, and positions are a factor the query never pays for. al8n/smear#172.
///
/// Four sites, one row each, so a repair reaching one and not the others cannot be green:
///
/// - the **response-key interner**, whose keys are the document's aliases;
/// - the **fragment index**, whose keys are the document's fragment names;
/// - the **schema probe** a type condition goes through, whose key is the document's spelling and
///   whose table is the schema's — the residual that cleared that one cleared the *run length* and
///   said nothing about the hash;
/// - the **schema probe `expand` makes with a field's name**, which collection cannot have charged
///   for, because what collection interned is the alias.
///
/// Each row is the same structure at three lengths: the same collision, the same number of entries
/// compared, the same number of selections. Only the spelling grows. A ledger over entries reads
/// the same number three times, which is the assertion below.
///
/// # And the totals are exact, which says *which* passes were charged
///
/// The interner row's total is written out term by term. The `k²/2` walk contributes no byte term
/// at all: the whole hash is stored beside each entry, so a bucket collision is rejected on two
/// integers and reads nothing. That absence is the second half of the repair and the reason the
/// first half is affordable.
///
/// **The plants.** Delete any one `take_bytes`/`spend_bytes` and that row's three totals collapse
/// onto each other. Drop the stored hash and compare bytes on every chain step instead: the
/// interner row's exact total gains a `k²/2 · byte_units` term and fails on the first width.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that the collection \
            charge grows with the bytes a name costs, row by row, which is arithmetic an \
            interpreter re-derives out of the same MIR rather than a question of undefined \
            behaviour. Its fixture runs `colliding_names_of` at three widths, up to 261-byte \
            spellings. Found by the five-minute detector's measurement: over five minutes under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn the_collection_charge_tracks_the_bytes_a_name_costs() {
  use crate::collect::byte_units;

  /// Names in one bucket. Small because the search costs about `RUN × buckets` trial hashes and is
  /// repeated at every width, and because one bucket holding every name is the worst case at any
  /// size.
  const RUN: usize = 64;
  /// One bucket of 128, and a set colliding under this mask collides under every narrower one the
  /// table grows through.
  const MASK: u32 = 127;
  /// Zero-padding widths, so the names are 5, 37 and 261 bytes: inside one hash chunk, several,
  /// and many.
  const WIDTHS: [usize; 3] = [4, 36, 260];

  let mut interner = std::vec::Vec::new();
  let mut fragments = std::vec::Vec::new();
  let mut conditions = std::vec::Vec::new();
  let mut field_names = std::vec::Vec::new();

  for width in WIDTHS {
    let names = colliding_names_of("k", MASK, RUN, width);
    let length = names[0].len();
    assert!(
      names.iter().all(|name| name.len() == length),
      "the search must produce names of one length, or the rows are not the same structure"
    );

    // Response keys: every name is interned, so the `RUN`th walks the `RUN - 1` already in its
    // bucket and rejects each on the stored hash without reading a byte.
    let mut query = std::string::String::from("{");
    for name in &names {
      query.push_str(&std::format!(" {name}: a"));
    }
    query.push_str(" }");
    let work = collection_work(ONE_FIELD, &query);
    // Draft §6.1's one definition; one visit per selection; two passes over each key — hashing it
    // and copying it into the arena — with no third, because a distinct key never reaches the
    // `memcmp`; the `RUN(RUN - 1)/2` entries the chains compare; and `expand`'s probe of the field's
    // own one-byte spelling, once per group.
    let walk = (RUN * (RUN - 1) / 2) as u32;
    let expected =
      1 + RUN as u32 + 2 * RUN as u32 * byte_units(length) + walk + RUN as u32 * byte_units(1);
    assert_eq!(
      work, expected,
      "{RUN} keys of {length} bytes in one bucket: each hashed once and copied once, {walk} \
       entries compared and none of them read"
    );
    interner.push((length, work));

    // Fragment names: one spread of the chain's *tail*, so the lookup walks every entry in the
    // bucket and `memcmp`s exactly the one that matches.
    let tail = names.first().expect("the set is not empty").clone();
    let query = colliding_document(&names, &tail);
    fragments.push((length, collection_work(ONE_FIELD, &query)));

    // Type conditions: inline fragments on a type the schema does not define, so each is hashed,
    // missed and skipped. The spelling is the only thing that grows.
    let mut query = std::string::String::from("{");
    for name in &names {
      query.push_str(&std::format!(" ... on {name} {{ a }}"));
    }
    query.push_str(" }");
    conditions.push((length, collection_work(ONE_FIELD, &query)));

    // Field names, which `expand` probes the schema with once per group and per object position.
    // The **alias** is what collection interns, so a short key beside a long field name is a charge
    // of one or two units in front of a hash of whatever the client wrote — and none of these names
    // being a field the schema defines changes nothing about what hashing one costs.
    let mut query = std::string::String::from("{");
    for (index, name) in names.iter().enumerate() {
      query.push_str(&std::format!(" k{index}: {name}"));
    }
    query.push_str(" }");
    field_names.push((length, collection_work(ONE_FIELD, &query)));
  }

  for (label, row) in [
    ("response keys", &interner),
    ("fragment names", &fragments),
    ("type conditions", &conditions),
    ("field names", &field_names),
  ] {
    assert!(
      row[0].1 < row[1].1 && row[1].1 < row[2].1,
      "{label}: the charge does not move with the length: {row:?}. The same collision at three \
       lengths costs three different amounts of work, and a ledger that counts entries reads the \
       same number three times"
    );
  }
}

/// A probe run that runs out of budget stops where the budget did, not at the end of the bucket.
///
/// **The plant against charging after the fact.** The charge used to be taken once, for the whole
/// run, after the run had finished — so a single valid spread into the tail of a 512-entry bucket
/// compared all 512 and only then heard it had no budget. Charging before each comparison abandons
/// it at the ceiling.
///
/// The budget cannot show this: comparisons are charged one for one, so the charge and the count
/// agree by construction under either version. Only a count taken independently of the charge —
/// `Fragments::compares` — can separate them, which is what it exists for.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that a refused probe \
            run stops charging at the refusal, which is arithmetic an interpreter re-derives out \
            of the same MIR rather than a question of undefined behaviour. Its fixture is \
            `colliding_fragment_names()`, a search that keeps every candidate it rejects live \
            until 512 names share one bucket of 1 024. Found by the five-minute detector's \
            measurement: over five minutes under `cargo miri test` on aarch64-apple-darwin \
            (Stacked Borrows, 2026-09-25). The file's header carries the table. Declared in \
            `ci/miri_scope.py`'s ignore table, which is what stops this from being a coverage cut \
            nobody chose."
)]
#[test]
fn a_refused_probe_run_stops_at_the_refusal() {
  /// Units left for probing once the index pass and the root's selection are paid for.
  const SLACK: u32 = 8;

  let names = colliding_fragment_names();
  // The *first* name defined sits at the tail of the bucket's chain, so finding it needs every
  // comparison the bucket can offer.
  let tail = names.first().expect("the set is not empty").clone();
  let query = colliding_document(&names, &tail);
  let (schema, document) = compile_against(ONE_FIELD, &query);

  let mut space = Space;
  let index = colliding_index_cost(&names);
  let budget = COLLIDING_LOOKUP + index + 1 + SLACK;
  let limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(budget).expect("not zero"));
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  // Everything but `SLACK` has to have been spent before the probe run begins, or the run is not
  // the thing the ceiling refused and the bound below holds for a reason the fixture is not about.
  let spent = executor.collection_work();
  assert!(
    spent > COLLIDING_LOOKUP + index,
    "{spent} units spent means this run was refused before it reached the bucket — at draft §6.1's \
     lookup or at the index pass — so the comparison bound below is vacuous"
  );

  let compares = executor.fragment_compares();
  assert!(
    compares <= u64::from(SLACK),
    "the run compared {compares} entries against a budget with {SLACK} units left for it; a run \
     charged at its end walks the whole {COLLIDING}-entry bucket before the refusal arrives"
  );
  let errors = {
    let response = executor.poll_response().expect("nothing is outstanding");
    response.error_count()
  };
  assert_eq!(
    errors, 1,
    "and the request is refused, rather than served by a run nobody paid for"
  );
}

/// Draft §6.3 step 3.a returns at the first `@skip` that says so, and the ledger stops there too.
///
/// **The regression for a charge in front of work the taken branch does not do.** `included` spent
/// the whole directive list's length before either pass, so a *valid* field whose first directive
/// removes it — one comparison, and then the collector is done with the selection — was refused
/// with `CollectionBudget` for a suffix nothing read. Charging first is what makes "units spent"
/// equal "work done"; charging for a branch that is not taken makes it "work the client wrote",
/// which is a different quantity and refuses operations this executor was about to serve.
///
/// Both halves are asserted, because either alone can be satisfied by the wrong mechanism: the
/// long list costs exactly what the short one costs, and the operation is then served under a
/// budget set to precisely that. At 555deb7 the first is `short + 1600`.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that a skipped \
            selection pays for the directive that skipped it and not for the 1 600 written after \
            it, which is arithmetic an interpreter re-derives out of the same MIR rather than a \
            question of undefined behaviour. Found by the five-minute detector's measurement: over \
            five minutes under `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, \
            2026-09-25). The file's header carries the table. Declared in `ci/miri_scope.py`'s \
            ignore table, which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_skipped_selection_does_not_pay_for_the_directives_after_the_skip() {
  /// Past any plausible slack in the budget below, so a refusal cannot be a near miss.
  const SUFFIX: usize = 1_600;
  const SDL: &str = "type Query { a: String b: String }\ndirective @custom repeatable on FIELD";

  let mut long = std::string::String::from("{ a @skip(if: true)");
  for _ in 0..SUFFIX {
    long.push_str(" @custom");
  }
  long.push_str(" b }");
  let short = "{ a @skip(if: true) b }";

  // The budget the suffix-free form needs, and nothing over: tight enough that one unit for one
  // unread directive crosses it, so being served is a statement about the charge and not slack.
  let spent_short = collection_work(SDL, short);

  let (schema, document) = compile_against(SDL, &long);
  let mut space = Space;
  let limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(spent_short).expect("not zero"));
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  let errors = {
    let response = executor.poll_response().expect("nothing is outstanding");
    response.error_count()
  };
  assert_eq!(
    errors, 0,
    "a valid operation was refused by a ceiling of {spent_short} — the exact cost of the same \
     operation without the {SUFFIX} directives step 3.a never reaches"
  );

  let spent_long = collection_work(SDL, &long);
  assert_eq!(
    spent_long, spent_short,
    "the same field, skipped by the same first directive, cost {spent_long} units with a \
     {SUFFIX}-directive suffix and {spent_short} without one. Step 3.a examined one directive in \
     both, so the difference is a charge for comparisons that never happened"
  );
}

/// The scan for `if` at one `@skip` usage stops at `if`, and the ledger stops there too.
///
/// The sibling of the test above, at the second charge the same round added. `condition_is_true`
/// spent the usage's whole argument list before a `find` that returns at the first `if`, so the
/// arguments after it were priced and never compared.
///
/// **The fixture is deliberately not a validated document**, and that is the point rather than a
/// gap: draft 5.4.1 and 5.7.3 leave a conforming `@skip` exactly one argument, so on validated
/// input there is no suffix and no difference to see. This executor does not validate — the whole
/// collection ledger exists because what reaches it is what the *client* wrote — so the population
/// with a suffix is the unvalidated one, and it is the one the charge has to be honest about.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that one `@skip` usage \
            costs the same units with 1 600 arguments written after `if` as with none, which is \
            arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 279.0 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25), and 321.5 to \
            405.1 s on run 35944196326. The file's header carries the table. Declared in \
            `ci/miri_scope.py`'s ignore table, which is what stops this from being a coverage cut \
            nobody chose."
)]
#[test]
fn a_condition_does_not_pay_for_the_arguments_after_if() {
  const SUFFIX: usize = 1_600;

  let mut long = std::string::String::from("{ a @skip(if: true");
  for index in 0..SUFFIX {
    long.push_str(&std::format!(" x{index}: 1"));
  }
  long.push_str(") }");
  let short = "{ a @skip(if: true) }";

  let spent_short = collection_work(ONE_FIELD, short);
  let spent_long = collection_work(ONE_FIELD, &long);
  assert_eq!(
    spent_long, spent_short,
    "one `@skip` usage cost {spent_long} units with {SUFFIX} arguments written after `if` and \
     {spent_short} with none. The scan compared one argument in both cases"
  );
}

// ------------------------------------------------------------------------------------------
// draft §2.1.9's pass over a variable spelling, metered as it reads
// ------------------------------------------------------------------------------------------

/// A schema with the three shapes a variable spelling can be written into.
const VARIABLES_SDL: &str =
  "type Query { ok: String opt(a: String): String need(a: String!): String }";

/// How long an unreadable spelling the fixtures assemble.
///
/// Only has to be past the budget the readable control needs; `byte_units` of this is 1,025, and
/// every ceiling below is under a hundred.
const SPELLING: usize = 8_192;

fn assembled_span() -> tokora::SimpleSpan {
  tokora::SimpleSpan::new(0, 0)
}

fn assembled_name(source: &[u8]) -> Name<&[u8]> {
  Name::new(assembled_span(), source)
}

fn assembled_variable(spelling: &[u8]) -> InputValue<&[u8]> {
  InputValue::Variable(VariableValue::new(
    assembled_span(),
    assembled_name(spelling),
  ))
}

fn assembled_document(selection: Selection<&[u8]>) -> ExecutableDocument<&[u8]> {
  ExecutableDocument::new(
    assembled_span(),
    std::vec![Described::new(
      assembled_span(),
      None,
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(SelectionSet::new(
        assembled_span(),
        std::vec![selection].into(),
      ))),
    )],
  )
}

/// `{ ok @skip(if: $spelling) }` — draft §6.3's condition, read during collection.
fn at_a_condition(spelling: &[u8]) -> ExecutableDocument<&[u8]> {
  assembled_document(Selection::Field(Field::new(
    assembled_span(),
    None,
    assembled_name(b"ok"),
    None,
    Some(Directives::new(
      assembled_span(),
      std::vec![Directive::new(
        assembled_span(),
        assembled_name(b"skip"),
        Some(ArgumentList::new(
          assembled_span(),
          std::vec![Argument::new(
            assembled_span(),
            assembled_name(b"if"),
            assembled_variable(spelling),
          )],
        )),
      )],
    )),
    None,
  )))
}

/// `{ field(a: $spelling) }` — draft §6.4.1 step 5.f's variable, read at resolution.
fn at_an_argument<'a>(field: &'a [u8], spelling: &'a [u8]) -> ExecutableDocument<&'a [u8]> {
  assembled_document(Selection::Field(Field::new(
    assembled_span(),
    None,
    assembled_name(field),
    Some(ArgumentList::new(
      assembled_span(),
      std::vec![Argument::new(
        assembled_span(),
        assembled_name(b"a"),
        assembled_variable(spelling),
      )],
    )),
    None,
    None,
  )))
}

/// What one assembled operation did: the ledger, the fields handed to the driver, and the errors.
struct Assembled {
  visits: u32,
  resolved: usize,
  kinds: std::vec::Vec<Kind>,
  messages: std::vec::Vec<String>,
}

fn drive<S: AsRef<[u8]>>(
  schema: &Schema,
  document: &ExecutableDocument<S>,
  limit: Option<u32>,
) -> Assembled {
  let mut space = Space;
  let limits = match limit {
    Some(limit) => {
      Limits::default().with_max_selection_visits(NonZeroU32::new(limit).expect("not zero"))
    }
    None => Limits::default(),
  };
  let mut executor = Executor::with_limits(schema, document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let mut resolved = 0;
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    resolved += 1;
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  let visits = executor.charges().visits;
  let response = executor.poll_response().expect("nothing is outstanding");
  Assembled {
    visits,
    resolved,
    kinds: response.errors().map(|error| error.kind()).collect(),
    messages: response.errors().map(|error| error.to_string()).collect(),
  }
}

/// An unreadable spelling costs the bytes draft §2.1.9's pass **read**, at draft §6.3's condition.
///
/// # The misclassification, not a slowdown
///
/// `condition_is_true` charged `byte_units(spelling.len())` and then called `variable_key`, whose
/// `is_name` returns at the first byte outside the production. So a spelling rejected at byte
/// **zero** did one byte of admission work and was billed for the whole assembled length — and a
/// caller who assembled a long enough one was told `CollectionBudget`, whose printed remedy is a
/// larger ceiling, where the finding is `ConditionFault::VariableMissing`: the request supplied no
/// such variable, and no ceiling anywhere would have changed that.
///
/// The control is the *same* rejection one byte long, so the ceiling below is a quantity the long
/// spelling's length cannot enter. At `33001c2` the long form costs `short + 1024` and is refused
/// under it; the assertion that the two costs are equal is the one that cannot be satisfied by a
/// harness that drives nothing.
#[test]
fn an_unreadable_condition_variable_is_charged_for_the_byte_that_refused_it() {
  let (schema, _) = compile_against(VARIABLES_SDL, "{ ok }");
  let mut long = std::vec![b'a'; SPELLING];
  long[0] = b'1';

  let short = drive(&schema, &at_a_condition(b"1"), None);
  let refused_at_the_first_byte = std::vec![Kind::DirectiveCondition];
  assert_eq!(
    short.kinds, refused_at_the_first_byte,
    "{:?}",
    short.messages
  );

  let tight = drive(&schema, &at_a_condition(&long), Some(short.visits));
  assert_eq!(
    tight.kinds, refused_at_the_first_byte,
    "a {SPELLING}-byte spelling rejected at its first byte reported {:?} under a ceiling of {} — \
     the exact cost of the same rejection one byte long",
    tight.messages, short.visits
  );
  assert_eq!(
    tight.visits, short.visits,
    "the ledger read {} units for a spelling whose scan examined one byte, and {} for the same \
     scan over one byte of spelling",
    tight.visits, short.visits
  );
}

/// The same spelling at draft §6.4.1 step 5.f, where the misclassification nulls a served field.
///
/// # Why this site is the sharper one
///
/// Step 5.d's answer for a spelling that names no variable is `hasValue = false`, and for an
/// **optional** argument with no default that is `continue` — the field is resolved, with that
/// argument absent, and the response carries it. The charge in front of `variable_key` turned that
/// request into `Coercion::Refused`: `ArgumentBudget`, the field nulled, and at a subscription's
/// source field `StartError::SourceFieldArgumentBudget` instead of a stream. A resource refusal for
/// a request the executor was about to serve, which is the `Coercion::FieldError`-versus-`Refused`
/// distinction this branch built being decided by a charge rather than by the work.
///
/// The three arms are asserted together, because the repair is that they stay *different*:
/// optional serves (`Coercion::Coerced`), non-null raises §6.4.1's own field error
/// (`Coercion::FieldError`, `ArgumentVariableMissing`), and neither names a ceiling.
#[test]
fn an_unreadable_argument_variable_serves_the_optional_argument_it_names() {
  let (schema, _) = compile_against(VARIABLES_SDL, "{ ok }");
  let mut long = std::vec![b'a'; SPELLING];
  long[0] = b'1';

  // The ceiling: what the same rejection costs one byte long, at the same position.
  let short = drive(&schema, &at_an_argument(b"opt", b"1"), None);
  assert_eq!(short.kinds, std::vec![], "{:?}", short.messages);
  assert_eq!(
    short.resolved, 1,
    "the control's optional argument was served"
  );

  let tight = drive(&schema, &at_an_argument(b"opt", &long), Some(short.visits));
  assert_eq!(
    tight.kinds,
    std::vec![],
    "a {SPELLING}-byte spelling rejected at its first byte reported {:?} for an OPTIONAL argument \
     under a ceiling of {}",
    tight.messages,
    short.visits
  );
  assert_eq!(
    tight.resolved, 1,
    "the field was nulled rather than resolved, so step 5.d's `hasValue = false` did not reach \
     step 5.h's `continue`"
  );
  assert_eq!(
    tight.visits, short.visits,
    "the ledger read {} units for a scan that examined one byte, and {} for the same scan over \
     one byte of spelling",
    tight.visits, short.visits
  );

  // The half a repair that simply stopped charging would also satisfy: a spelling that **is** a
  // name is read to its end by all three of `is_name`, the conversion and the driver's lookup, so
  // it still costs `byte_units` of its whole length — the number the header's measured ladder is
  // written in, unchanged by metering it a unit at a time.
  {
    use crate::collect::byte_units;

    let one = drive(&schema, &at_an_argument(b"opt", b"a"), None);
    let many = drive(
      &schema,
      &at_an_argument(b"opt", &std::vec![b'a'; SPELLING]),
      None,
    );
    assert_eq!(
      many.visits - one.visits,
      byte_units(SPELLING) - byte_units(1),
      "a readable {SPELLING}-byte spelling cost {} units where a one-byte one cost {}",
      many.visits,
      one.visits
    );
  }

  // The other arm of step 5.h: a non-null argument with no default is §6.4.1's own field error,
  // and it is *still* not a budget refusal at any length.
  let required = drive(
    &schema,
    &at_an_argument(b"need", &long),
    Some(short.visits + 8),
  );
  assert_eq!(
    required.kinds,
    std::vec![Kind::ArgumentVariableMissing],
    "{:?}",
    required.messages
  );
  assert_eq!(
    required.resolved, 0,
    "a field whose non-null argument has no value is not handed to the driver"
  );
}

/// Draft §6.4.1 step 5's scan stops at the argument it matches, and the ledger stops there too.
///
/// # The third charge the corrected question convicted
///
/// A whole-list charge over `written` stood in front of `written.iter().find(..)`. On a document
/// draft 5.4.1 admits it is honest in aggregate — every written argument is compared while the
/// scan looks for its own declared counterpart — and this executor does not validate, which is the
/// entire reason the ledger exists. On the unvalidated population the two come apart: the loop
/// below is over what the **schema** declares, so an undeclared entry is never read, and
/// `f(a: "v", j0: "v" … j1599: "v")` against `f(a: String)` compared **one** name and was charged
/// for 1,601. That is `ArgumentBudget` with the field nulled for a request this executor was about
/// to serve, which is the misclassification `metered_variable_key`'s header tabulates.
///
/// The repair is a high-water mark rather than a charge inside the scan, because a charge inside
/// the scan is `declared × written` — the schema's factor entering a caller's ledger, measured to
/// refuse a full-occupancy response at about thirteen declared arguments. Each entry pays once,
/// the first time any scan reaches it.
///
/// Both halves, because either alone is satisfiable by the wrong mechanism: the two costs are
/// equal, and the long form is then served under a ceiling set to precisely the short one's cost.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that step 5's scan pays \
            for the one entry it matches and not for the 1 600 written after it, and that the long \
            form is served under a ceiling set to the short form's exact cost, which is arithmetic \
            an interpreter re-derives out of the same MIR rather than a question of undefined \
            behaviour. Found by the five-minute detector's measurement: over five minutes under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_matched_argument_does_not_pay_for_the_arguments_after_it() {
  /// Past any plausible slack in the budget below, so a refusal cannot be a near miss.
  const SUFFIX: usize = 1_600;
  const SDL: &str = "type Query { f(a: String): String }";

  let mut long = std::string::String::from("{ f(a: \"v\"");
  for index in 0..SUFFIX {
    long.push_str(&std::format!(" j{index}: \"v\""));
  }
  long.push_str(") }");
  let short = "{ f(a: \"v\") }";

  let (schema, short_document) = compile_against(SDL, short);
  let spent_short = drive(&schema, &short_document, None);
  assert_eq!(spent_short.resolved, 1, "the control resolved the field");

  let (schema, long_document) = compile_against(SDL, &long);
  let spent_long = drive(&schema, &long_document, None);
  assert_eq!(
    spent_long.visits, spent_short.visits,
    "one declared argument matched at the first written entry cost {} units with a {SUFFIX}-entry \
     suffix and {} without one — the scan compared one name in both",
    spent_long.visits, spent_short.visits
  );

  let tight = drive(&schema, &long_document, Some(spent_short.visits));
  assert_eq!(
    tight.kinds,
    std::vec![],
    "a request whose undeclared entries §6.4.1 never reads was refused by a ceiling of {}: {:?}",
    spent_short.visits,
    tight.messages
  );
  assert_eq!(
    tight.resolved, 1,
    "the field was nulled rather than resolved"
  );
}

/// Draft §6.4.1 step 5's scan is charged for the bytes its comparison **reads**.
///
/// # The fourth charge the corrected question convicted, one notch further in
///
/// The round before this one moved the whole-list charge over `written` in front of the one
/// comparison that reads each entry, behind a high-water mark. That put the charge in the right
/// *place* and left it the wrong *amount*: `written.name() == name_bytes` is slice equality, which
/// rejects unequal lengths without reading either spelling and, on equal ones, stops at the first
/// byte that disagrees. So an entry no declared name can possibly equal — because no declared name
/// is that long — was charged `byte_units(L)` for two integer loads.
///
/// `f(<L bytes of undeclared name>: "v", a: "v")` against `f(a: String)` is the case: step 5's
/// scan for `a` reads one length, skips the entry, matches at the second, and serves the field.
/// At `eb641d2` the same request cost 8,193 units more than the one-byte control and was refused —
/// `ArgumentBudget`, the field nulled — under a ceiling the control fits in.
///
/// Both halves again, because either alone is satisfiable by the wrong mechanism: the costs are
/// equal, **and** the long form is served under a ceiling set to precisely the short one's cost.
#[test]
fn an_entry_of_another_length_is_charged_for_the_length_test_that_rejected_it() {
  const SDL: &str = "type Query { f(a: String): String }";

  // The control writes the same two entries with the same *shapes* and differs in one dimension
  // only: the first entry's length. One byte is what the length test costs, and the ceiling below
  // is therefore a quantity the padding cannot enter.
  let padded = "z".repeat(SPELLING);
  let long = std::format!("{{ f({padded}: \"v\", a: \"v\") }}");
  let short = "{ f(z: \"v\", a: \"v\") }";

  let (schema, short_document) = compile_against(SDL, short);
  let spent_short = drive(&schema, &short_document, None);
  assert_eq!(spent_short.resolved, 1, "the control resolved the field");
  assert_eq!(
    spent_short.kinds,
    std::vec![],
    "the control raised {:?}",
    spent_short.messages
  );

  let (schema, long_document) = compile_against(SDL, &long);
  let spent_long = drive(&schema, &long_document, None);
  #[cfg(feature = "std")]
  std::println!(
    "one written entry no declared name can equal: 1-byte {} units, {SPELLING}-byte {} units",
    spent_short.visits,
    spent_long.visits
  );
  assert_eq!(
    spent_long.visits, spent_short.visits,
    "a {SPELLING}-byte entry no declared name can equal cost {} units against the one-byte \
     control's {} — the scan compared two lengths in both",
    spent_long.visits, spent_short.visits
  );

  let tight = drive(&schema, &long_document, Some(spent_short.visits));
  assert_eq!(
    tight.kinds,
    std::vec![],
    "a request §6.4.1 serves was refused by a ceiling of {}: {:?}",
    spent_short.visits,
    tight.messages
  );
  assert_eq!(
    tight.resolved, 1,
    "the field was nulled rather than resolved"
  );
}

/// The metered scan and the whole-slice one admit exactly the same spellings.
///
/// [`scan_key`] applies draft §2.1.9's rule a run of bytes at a time so the ledger can stop in the
/// middle of it, and `is_name` applies it to the whole slice at once. The chunking is where those
/// two can disagree — a run boundary inside a name is not a name boundary — so the agreement is
/// asserted rather than argued, across every length that straddles one.
#[test]
fn the_metered_scan_admits_what_the_whole_slice_rule_admits() {
  use crate::collect::{Admission, metered_variable_key};

  let mut visits = Visits::new(u32::MAX);
  let mut check = |spelling: &[u8]| {
    let admitted = matches!(
      metered_variable_key(spelling, &mut visits),
      Admission::Key(_)
    );
    assert_eq!(
      admitted,
      smear_compiler::schema::is_name(spelling),
      "the two rules disagree about {spelling:?}"
    );
  };

  for spelling in [
    &b""[..],
    b"_",
    b"a",
    b"1",
    b"_0aZ",
    b"a b",
    b"a-b",
    "caf\u{e9}".as_bytes(),
    b"\xff\x9f",
  ] {
    check(spelling);
  }
  // Every length across three unit boundaries, with the one byte outside the production walked to
  // each position in turn — which is what a chunked scan can get wrong and a whole-slice one
  // cannot.
  for len in 1..=24usize {
    let name = std::vec![b'a'; len];
    check(&name);
    for at in 0..len {
      let mut broken = name.clone();
      broken[at] = b'-';
      check(&broken);
      let mut digit = name.clone();
      digit[at] = b'0';
      check(&digit);
    }
  }
}

/// A name interned out of the *document* is charged like any other, so a colliding set of them
/// cannot outrun the budget.
///
/// **The regression for the residual that was wrong in its justification.** The uncharged interner
/// entry point was documented as being reached only by schema and driver bytes — a universal over
/// callers, and two callers falsified it: both spellings of "the variable this argument wanted"
/// come out of the executable document. A client that names its variables into one bucket, then
/// makes every sibling field fail draft §6.4.1 with a distinct one, walks that bucket once per
/// failure. None of it is collection, so `max_selection_visits` never saw it.
///
/// The repair is not a better sentence. `Interner::intern` takes `&mut Visits`, so there is no
/// uncharged path for a future caller to find — and this fixture is what says the charge is
/// actually taken on the path that was missed.
///
/// Charging every insertion's probe run bounds the chain as well as the walk: an `L`th name into a
/// bucket first walks the `L - 1` there, so the run this document can build is `√(2 · budget)`
/// rather than one per field.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND ITS FIXTURE CANNOT FIT IN A 32-BIT INTERPRETED ADDRESS SPACE. What \
            is asserted below is `interner_compares()` against a ceiling — a claim about how much \
            work a colliding document can buy, not about whether that work has undefined \
            behaviour, and the interner's MIR is interpreted by every sibling in this file that \
            names a variable at all. What it costs is the search: `colliding_names` walks \
            candidates until 512 of them share one bucket of 2048, holding EVERY candidate it \
            rejected in `by_bucket` until it returns, which is on the order of a million live \
            `String` allocations at once. Under `i686-unknown-linux-gnu` that is `resource \
            exhaustion: there are no more free addresses in the address space`, and the whole \
            `-p graphql-proto --lib` binary dies with it — `ci/miri_sb.sh` already carries \
            `-Zmiri-address-reuse-rate=1.0` for that target and records it as measured \
            insufficient, and no reuse is possible inside one call where nothing has been freed \
            yet. At half the mask the same search fits: on run 35944196326 \
            `a_colliding_fragment_table_costs_one_unit_per_definition_and_fragment` completed on \
            that target in 13 594 s, which is what puts the peak in this call rather than in the \
            accumulation — and that gate and the other two over `colliding_fragment_names` are cost \
            gates too, skipped here for their kind. Declared in `ci/miri_scope.py`'s ignore table, \
            which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_colliding_set_of_document_variables_cannot_outrun_the_budget() {
  /// Wide enough that the uncharged version's `n²/2` is two orders of magnitude past the ceiling.
  const BUDGET: u32 = 4096;

  // Masked for a table twice the size this document can grow — `COLLIDING` response keys plus
  // `COLLIDING` variable spellings — so the set still shares a bucket at the end.
  let names = colliding_names("v", (4 * COLLIDING.next_power_of_two() - 1) as u32);
  let mut query = std::string::String::from("query (");
  for name in &names {
    query.push_str(&std::format!("${name}: String! "));
  }
  query.push_str(") {");
  for (index, name) in names.iter().enumerate() {
    query.push_str(&std::format!(" k{index}: arg(to: ${name})"));
  }
  query.push_str(" }");

  let (schema, document) = compile_against("type Query { arg(to: String!): String }", &query);
  let mut space = Space;
  let limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(BUDGET).expect("not zero"));
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  // No variable is supplied, so every field fails draft §6.4.1 step 5.f and interns the spelling it
  // could not find. `poll_resolve` moves to the next ready slot after each, which is what made this
  // a per-field cost rather than a one-off.
  while executor.poll_resolve(&mut space).is_some() {}

  let compares = executor.interner_compares();
  assert!(
    u64::from(BUDGET) >= compares,
    "the name table compared {compares} entries against a ceiling of {BUDGET}. Interning a \
     document-derived name without charging lets {COLLIDING} colliding spellings cost about {} \
     comparisons, none of them collection and none of them seen by any ceiling",
    COLLIDING * COLLIDING / 2
  );
}

// ------------------------------------------------------------------------------------------
// Draft §6.1's own walk, which was the last uncharged one
// ------------------------------------------------------------------------------------------
//
// al8n/smear#144. `Executor::operation_definition` walks the document's definitions once per
// `start` to find the operation, over a count the client chooses, and it used to be charged to
// nothing at all — outside both fences #143 built, in the one site those fences do not reach.
//
// It is charged now, one unit before each definition it reads. Two things about that cannot be
// seen from a verdict and are therefore pinned by a count taken at the read:
//
// - **the charge is per definition read, not for the slice it might read**, so a named lookup that
//   matches early is not refused for definitions it never touches — a version charging
//   `definitions.len()` up front refuses requests it had the budget to serve, and
//   `the_index_pass_reads_each_definition_once` is tuned to catch exactly that;
// - **the charge is taken before the read**, so a refused lookup stops at the ceiling. A version
//   that walked first and charged afterwards produces the same `OperationLookupRefused` for the
//   same document, having read the whole of it.

/// A document of `count` named operations, `Op0` first.
fn many_operations(count: u32) -> std::string::String {
  let mut query = std::string::String::new();
  for index in 0..count {
    query.push_str(&std::format!("query Op{index} {{ a }}\n"));
  }
  query
}

/// Draft §6.1's lookup charges one unit per definition it reads, and reads only what it needs.
///
/// Three exact totals over one document, which is what makes them a statement about the *walk*
/// rather than about a constant: the same 512 definitions cost 1, 512 and 512 units depending only
/// on which operation is asked for and whether ambiguity has to be decided.
///
/// **The plant.** Delete the `visits.take(1)` and the first total falls to one, the second to two
/// and the third to two, while every response in the file is unchanged.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that draft §6.1's \
            lookup charges one unit per definition it reads, over 512 operations, which is \
            arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 103.0 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn the_operation_lookup_charges_one_unit_per_definition_read() {
  const OPERATIONS: u32 = 512;
  /// What collecting the one field `a` costs once the lookup has finished: one visit for the
  /// selection, one pass over its one-byte key to hash it and one to copy it into the arena, and
  /// one over the same spelling for `expand`'s schema probe.
  const FIELD: u32 = 4;

  let query = many_operations(OPERATIONS);
  let (schema, document) = compile_against(ONE_FIELD, &query);
  let mut space = Space;

  // The first operation, by name: the walk stops on the definition that answers.
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, Some("Op0"), Value::Obj)
    .expect("the operation resolves");
  assert_eq!(
    executor.operation_definitions_walked(),
    1,
    "a named lookup that matches the first definition read one definition and no more"
  );
  assert_eq!(
    executor.collection_work(),
    1 + FIELD,
    "and it cost one unit for that definition plus {FIELD} for the field it collects"
  );

  // The last operation, by name: every definition before it has to be read.
  let wanted = std::format!("Op{}", OPERATIONS - 1);
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, Some(&wanted), Value::Obj)
    .expect("the operation resolves");
  assert_eq!(
    executor.operation_definitions_walked(),
    u64::from(OPERATIONS),
    "the last operation is behind every other definition, so the walk reads all of them"
  );
  assert_eq!(
    executor.collection_work(),
    OPERATIONS + FIELD,
    "and pays one unit for each, plus the {FIELD} the field costs"
  );

  // No name: the walk cannot stop early, because ambiguity is only decidable at the second
  // operation — which here is the second definition.
  let mut executor = Executor::new(&schema, &document);
  let refused = executor
    .start(&mut space, None, Value::Obj)
    .expect_err("the document holds more than one operation");
  assert_eq!(refused, StartError::AmbiguousOperation);
  assert_eq!(
    executor.operation_definitions_walked(),
    2,
    "ambiguity is decided by the second operation, so the walk stops there rather than at the end"
  );
}

/// With no operation name the walk reads the whole document, because it must.
///
/// The other of the lookup's two modes, and the one an index has to answer as carefully as the
/// named one: a single operation followed by fragments is only *unambiguous* once every definition
/// has been read, so there is nothing to stop early on and the charge is the document.
#[test]
fn an_unnamed_lookup_reads_every_definition_before_it_can_say_the_operation_is_the_only_one() {
  const LINKS: u32 = 64;
  /// `fragment_chain` is one operation and `LINKS + 1` fragments.
  const DEFINITIONS: u32 = LINKS + 2;

  let query = fragment_chain(LINKS);
  let (schema, document) = compile_against(ONE_FIELD, &query);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  assert_eq!(
    executor.operation_definitions_walked(),
    u64::from(DEFINITIONS),
    "one operation and {} fragments, and the lookup has to read every one of them to know the \
     operation is the only one",
    LINKS + 1
  );
}

/// A refused lookup stops at the ceiling instead of reading the document and refusing afterwards.
///
/// # The verdict cannot see this, which is the whole reason the count exists
///
/// `OperationLookupRefused` is the answer under both versions and on every retry: `reset` rebuilds
/// `Visits`, so the same document under the same ceiling reads the same no. What moves is how much
/// of the document a refusal reads — the work an adversary gets for a request that is going to be
/// turned away regardless, which is the same property `Fragments::compares` was added for one
/// table over.
///
/// **The plant.** Take the charge after the read instead of before it, or spend
/// `definitions.len()` up front. The first leaves `walked` at `OPERATIONS`, the second at zero;
/// the refusal, the message and every response in this file are identical under both.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that a lookup refused \
            at eight units walks exactly eight of 512 definitions and spends exactly that, which \
            is arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 101.4 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_refused_operation_lookup_reads_nothing_past_the_ceiling() {
  const OPERATIONS: u32 = 512;
  /// Definitions the ceiling has room for, which is what the walk must stop at.
  const BUDGET: u32 = 8;

  let query = many_operations(OPERATIONS);
  let (schema, document) = compile_against(ONE_FIELD, &query);
  let wanted = std::format!("Op{}", OPERATIONS - 1);
  let mut space = Space;
  let mut executor = Executor::with_limits(
    &schema,
    &document,
    Limits::default().with_max_selection_visits(NonZeroU32::new(BUDGET).expect("not zero")),
  );

  let refused = executor
    .start(&mut space, Some(&wanted), Value::Obj)
    .expect_err("the document has more definitions than the ceiling admits");
  assert_eq!(refused, StartError::OperationLookupRefused);
  assert_eq!(
    executor.operation_definitions_walked(),
    u64::from(BUDGET),
    "the walk read {} definitions against a ceiling of {BUDGET}; a charge taken after the read \
     lets the whole document be walked before the refusal arrives",
    executor.operation_definitions_walked()
  );
  assert_eq!(
    executor.collection_work(),
    BUDGET,
    "and it spent exactly what it read, which is what makes the two counts separable at all"
  );
}

/// Runs `document` under a chosen visit budget, returning the refusal message if there was one.
fn collected_under(
  schema: &Schema,
  document: &ExecutableDocument<&str>,
  visits: u32,
) -> Option<std::string::String> {
  let mut space = Space;
  let limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(visits).expect("not zero"));
  let mut executor = Executor::with_limits(schema, document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  // Drained, because the served case reaches a field and offers it: a response is only available
  // once nothing is outstanding, and a refused collection simply offers nothing to drain.
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  let response = executor.poll_response().expect("nothing is outstanding");
  response.errors().next().map(|error| error.to_string())
}

// ------------------------------------------------------------------------------------------
// draft §6.2.2's serial release: the product it would have been
// ------------------------------------------------------------------------------------------
//
// The spec's fourth sweep says a budget on one factor of a product bounds nothing, and names this
// path as one of the two places the shape was expected to recur. It is here to be built: the serial
// rule has to decide, once per offer, whether the previous top-level field is done with and which
// field comes next. Scanning the root's children for the answer makes that `offers × M`, with
// `offers` the driver's quantity — one document sub-selection becomes as many requests as
// `list_len` claims elements — and `M` the document's. `max_response_slots` bounds the first,
// itself and `max_response_metadata` bound the second, and neither reaches their product.
//
// The remedy here is not a fourth ceiling, because the cost is in a mechanism rather than in a
// population: withholding removes it. The withheld fields are the ready chain's own tail, so
// "which is next" is one link, and nothing that can still affect the response is on the chain or
// counted `live` outside the running subtree, so "is it done with" is two counters — the question
// being the weaker one, because draft §6.4.4 moves a discarded subtree's requests out of `live`
// and the release steps over them. `Executor::release_serial` carries that boundary.
//
// Which is unobservable from a response — a scanning implementation answers every mutation exactly
// as this one does — so the gate is the count, as it is for collection three sections up. The
// second fixture is the one that matters: it holds the *query* factor fixed and multiplies the
// *driver's*, which is the product's own shape.

/// A mutation root with one field, so a document can name it as often as it likes, and a list of
/// **objects**, so the driver decides how many requests the document's one sub-selection becomes.
///
/// Also the fixture for `a_withheld_top_level_field_is_in_the_tree_and_reads_as_null`, which needs
/// nothing from a schema but two top-level mutation fields.
///
/// The element type is an object and not a leaf, and that is the fixture's whole discriminating
/// power. A list of leaves grows *positions* with the driver's answer but not **offers** — the
/// elements are completed inside one `handle_resolved` and never handed out — so a `[String]`
/// version runs the same number of `poll_resolve` calls at every length, holds the wrong factor
/// fixed, and cannot see the product at all. That version was written first, and the planted scan
/// passed it.
const SERIAL_SDL: &str = r#"
type Query { a: String }
type Mutation { m: Cell }
type Cell { items: [Cell] text: String }
"#;

/// Runs a mutation of `fields` top-level aliases, each over a list of `elements` objects, and
/// returns what the serial release cost and how many requests the driver was offered.
///
/// Two numbers rather than one, because "the cost did not change" is only evidence if the thing it
/// was supposed to change with did.
fn serial_run(fields: usize, elements: usize) -> (u64, usize) {
  let mut query = std::string::String::from("mutation {");
  for field in 0..fields {
    query.push_str(&std::format!(" f{field}: m {{ items {{ text }} }}"));
  }
  query.push_str(" }");

  let (schema, document) = compile_against(SERIAL_SDL, &query);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let mut offers = 0usize;
  while let Some(request) = executor.poll_resolve(&mut space) {
    offers += 1;
    let id = request.id();
    let answer = match request.name() {
      "items" => Value::List(elements),
      "text" => Value::Text,
      _ => Value::Obj,
    };
    executor.handle_resolved(&mut space, id, answer);
  }
  assert!(
    executor.poll_response().is_some(),
    "the mutation runs to a response"
  );
  (executor.serial_steps(), offers)
}

/// The release costs one link per top-level field, and the first field costs none.
///
/// Exact rather than bounded: the cut leaves the head on the chain and parks the other `M - 1`, and
/// each of them is spliced back by following exactly one link.
///
/// **Measured against the plant.** Replacing the cursor with a walk of the root's children on every
/// call — the obvious implementation, and a correct one — takes this from 63 to **6,112**.
#[test]
fn a_serial_release_costs_one_step_per_top_level_field() {
  const FIELDS: usize = 64;

  let (steps, _) = serial_run(FIELDS, 1);
  assert_eq!(
    steps,
    FIELDS as u64 - 1,
    "{FIELDS} top-level fields, the first of which is never withheld; a larger total means the \
     release is searching for the next field rather than being handed it"
  );
}

/// **The constraint the spec predicted this path would trip.** The driver's answers do not multiply
/// the serial mechanism's cost.
///
/// The query factor is held fixed and the driver's is multiplied, which is the product's own shape:
/// an implementation that decided serial eligibility per offer grows with the second run and this
/// one does not move at all.
///
/// **Measured against the same plant**, and this is the number that says the shape is a product
/// rather than merely a cost. The two runs offer 192 and 4,224 requests over the same 64 top-level
/// fields; the cursor spends 63 links on both, and the planted walk spends **6,112 and 133,120** —
/// twenty-two times the driver's requests bought twenty-two times the serial gate's work, for a
/// document that did not change.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that a serial release \
            takes the same number of steps however many requests the driver's lists make, which is \
            arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Found by the five-minute detector's measurement: 111.4 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn a_serial_release_does_not_grow_with_the_response() {
  const FIELDS: usize = 64;
  const ELEMENTS: usize = 64;

  let (narrow_steps, narrow_offers) = serial_run(FIELDS, 1);
  let (wide_steps, wide_offers) = serial_run(FIELDS, ELEMENTS);

  assert!(
    wide_offers > narrow_offers * 8,
    "the fixture has to make the driver's factor big before it can say the cost ignores it: \
     {narrow_offers} requests against {wide_offers}"
  );
  assert_eq!(
    narrow_steps, wide_steps,
    "{wide_offers} requests against {narrow_offers}, and the same {narrow_steps} links; a total \
     that moved would be the serial gate charging the driver's quantity for the document's"
  );
}

// ------------------------------------------------------------------------------------------
// What a response would say about a field draft §6.2.2 is still withholding
// ------------------------------------------------------------------------------------------

/// A withheld top-level mutation field is **in** the response tree, and it reads as `null`.
///
/// The fact under [`Executor::release_serial`]'s account of what gating the release on `abandoned`
/// would cost a release build. That symptom is not a *missing* field, and the difference matters
/// because absence is something a driver can notice: §6.2.2's cut takes the field off the ready
/// chain and off nothing else, so its slot is still the root's child and still carries its
/// response key, and [`node`] renders [`State::Ready`] as [`Node::Null`]. What a gated
/// `release_serial` would hand back is the key present with a null under it and no error — a wrong
/// answer shaped like a legitimate one.
///
/// The two halves are asserted apart because either can go without the other. A later phase that
/// built the response tree lazily, or one that unlinked a withheld field rather than only
/// unchaining it, would drop the key; one that gave `Ready` a rendering of its own would keep the
/// key and change the value. Only the pair makes "null, not absent" true.
///
/// Read from the tree rather than from a delivered response, because the executor never delivers
/// one in this state — `poll_response` splices the cursor before it tests whether it is finished.
/// That is the same reason `a_drained_subtree_is_not_walked_again` is in here.
#[test]
fn a_withheld_top_level_field_is_in_the_tree_and_reads_as_null() {
  let (schema, document) = compile_against(
    SERIAL_SDL,
    "mutation { first: m { text } second: m { text } }",
  );
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  // `first` is answered and its own sub-selection is left outstanding, which is what holds the
  // release and keeps `second` withheld for the read below.
  let first = executor.poll_resolve(&mut space).expect("`first`").id();
  executor.handle_resolved(&mut space, first, Value::Obj);
  assert!(
    executor.poll_resolve(&mut space).is_some(),
    "`first.text`, never answered"
  );

  let (_, state) = executor.split_ref();
  let withheld = state.serial_next;
  assert_ne!(withheld, NONE, "`second` is parked on the withheld cursor");
  assert!(
    matches!(state.slots[withheld as usize].state, State::Ready),
    "and it is still `Ready`: withholding is a cut on `next_ready` and nothing else"
  );

  const ROOT: u32 = 0;
  let Node::Object(mut fields) = node(
    &schema,
    &state.slots,
    state.interner.names(),
    state.interner.spans(),
    ROOT,
  ) else {
    panic!("the root is an object")
  };
  let (key, value) = fields.next().expect("`first`");
  assert_eq!(key.to_string(), "first");
  assert!(
    matches!(value, Node::Object(_)),
    "the field that was released is an object, so the two keys below are distinguishable"
  );
  let (key, value) = fields
    .next()
    .expect("the withheld field is still the root's child");
  assert_eq!(
    key.to_string(),
    "second",
    "under its response key, which is what makes the symptom a null and not an absence"
  );
  assert!(
    matches!(value, Node::Null),
    "and it reads as `null`, with nothing in `errors` to account for it"
  );
  assert!(fields.next().is_none(), "and the root has no third child");
}

// ------------------------------------------------------------------------------------------
// the entry-point protocol, derived from this file rather than remembered
// ------------------------------------------------------------------------------------------

/// What discharges the entry-point obligation for one public or crate-visible `&mut self` method.
///
/// An enum rather than a boolean because the point of the table is that a method may not simply be
/// *omitted*: the only way out of `on_entry` is to name the alternative that does the same work.
/// `refactor/crate-split` learned the same lesson one level up, where an exemption table of pairs
/// to skip hid a real finding and became a table of twins to declare instead.
///
/// **It had a second variant, `Reset`, and losing it is a finding rather than a tidy.** `start`
/// opened with `self.reset()`, which discharges strictly more than `on_entry` — and that was
/// exactly the defect: the reset destroyed the draft §6.2.3.3 obligation an open response stream
/// was publishing, before `start` could refuse on it. The refusal has to read the phase first, so
/// `start`'s opening statement is now `on_entry` like every other entry point's, and every path
/// that goes on to begin an operation still resets. One variant, therefore — and a method that ever
/// needs a different discharge adds its own rather than being omitted.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Discharge {
  /// Calls `on_entry` first, which is every entry point.
  OnEntry,
}

impl Discharge {
  const fn statement(self) -> &'static str {
    match self {
      Self::OnEntry => "state.on_entry();",
    }
  }
}

/// Where one **execution** is when a driver calls in.
///
/// **The second axis of this table, and it was missing.** The first version enumerated what each
/// entry point *releases* and stopped, which is one attribute of the answer; a method can discharge
/// the release obligation perfectly and still be meaningless — or worse, silently lossy — in the
/// phase it was called from. `set_extensions` was both: it accepted a map before `start`, which the
/// next `start` then dropped, and after delivery, where no response could ever carry it. Neither is
/// a release bug and the release axis could not see either.
///
/// It is one *execution* and not one operation, which draft §6.2.3 made a distinction rather than a
/// synonym: a subscription runs one execution per source event, so its `Idle` is "between events"
/// and its `Delivered` is "this event's result has been taken". Which operation kind is running is
/// the third axis — see [`EntryPoint::stream`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
  /// `!started`: before the first `start`, after one that refused, or between two draft §6.2.3.2
  /// events.
  Idle,
  /// `started && !delivered`: an execution is under way.
  Running,
  /// `started && delivered`: `poll_response` has yielded, and it yields at most once per execution.
  Delivered,
}

const ALL_PHASES: [Phase; 3] = [Phase::Idle, Phase::Running, Phase::Delivered];

/// A phase test a body performs on the executor's own state.
///
/// The derivation reads *tests* rather than mentions: `start` writes `self.started = true` and
/// `poll_response` writes `self.delivered = true`, and an assignment is not a guard.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Guard {
  /// `self.started` is read, which is what keeps [`Phase::Idle`] out.
  Started,
  /// `self.delivered` is read, which is what keeps [`Phase::Delivered`] out.
  Delivered,
  /// `self.phase` is read: the operation-kind slot, which is what keeps a draft §6.2.3 call out of
  /// an operation that has no response stream, and out of a response stream in the wrong state.
  ///
  /// It excludes no [`Phase`], and that is not a hole — it is a *different axis*. The two flags say
  /// where one execution is; this says which operation is running. A row declaring it must name the
  /// [`ResponseStream`] states its test admits, and a row that does not must name none, which is
  /// what makes the column a check rather than a caption.
  Stream,
}

impl Guard {
  /// Every guard, which is what the reader scans for.
  ///
  /// A `const` rather than a literal at the scan site, because the scan site is where a third kind
  /// was forgotten: adding [`Stream`](Guard::Stream) to the enum left the loop iterating the two it
  /// already knew, so every declared `Stream` read as unperformed — loudly, as it happens, but only
  /// because a row claimed it. A guard added to the enum and to no row would have been silent.
  const ALL: [Self; 3] = [Self::Started, Self::Delivered, Self::Stream];

  const fn field(self) -> &'static str {
    match self {
      Self::Started => "state.started",
      Self::Delivered => "state.delivered",
      Self::Stream => "state.phase",
    }
  }

  /// The [`Phase`] this guard excludes, when it excludes one at all.
  const fn excludes(self) -> Option<Phase> {
    match self {
      Self::Started => Some(Phase::Idle),
      Self::Delivered => Some(Phase::Delivered),
      Self::Stream => None,
    }
  }
}

/// One public or crate-visible `&mut self` method, on all three axes.
struct EntryPoint {
  name: &'static str,
  /// How it settles the previous call's lends.
  discharge: Discharge,
  /// The execution phases in which a call can still affect or report state.
  meaningful: &'static [Phase],
  /// The draft §7.1.2 response-stream states this method's own `self.phase` test admits.
  ///
  /// **The third column, added with draft §6.2.3's five entry points rather than after them.**
  /// Empty means the method performs no operation-kind test at all: its legality is decided by the
  /// two execution flags, and it means the same thing under a query, a mutation and a
  /// subscription. Non-empty means it reads [`Guard::Stream`], and these are the states its test
  /// acts in.
  ///
  /// "Acts in" and not "admits", because two rows read the slot without gating on it. `start`
  /// **refuses** the states it does not name, so for it the column is the admitted set; and
  /// `poll_response` performs a *transition* in the state it names — a recorded §6.2.3.2 ending is
  /// discharged by the very call that takes the result it was queued behind. Both are the same
  /// claim the column exists to make: this method does not mean the same thing under every
  /// operation kind, and here is where it differs.
  ///
  /// The two claims are checked against each other, in both directions, for the reason the guard
  /// column is checked against the source: a column nothing compares to the code is a caption. What
  /// it cannot check is that the *set* is right — a row admitting `Streaming` when the body admits
  /// `Creating` passes here — so the behavioural half is the per-state cases below.
  stream: &'static [ResponseStream],
  /// The state tests the body performs, checked against the source.
  guards: &'static [Guard],
  /// Why an excluded phase that no guard covers needs none.
  ///
  /// Required whenever a phase is excluded without a guard, and held to the same minimum length
  /// `ci/source_census`'s exemption table uses, for the same reason: a reason that says nothing is
  /// an omission with punctuation.
  structural: &'static str,
}

/// The shortest structural reason this gate will accept, matching `ci/source_census`.
const MIN_REASON: usize = 40;

/// Every `pub` or `pub(…)` method in `execute/mod.rs` that takes `&mut self`, on both axes.
///
/// Kept in step with the source by the test below, in both directions: a method missing from here
/// fails, and an entry here matching no method fails too. The second direction is the live canary —
/// if the reader ever stops finding the surface, this table goes stale in the same instant rather
/// than reporting a clean file.
const ENTRY_PROTOCOL: &[EntryPoint] = &[
  // `on_entry` and not `reset`, and the difference is one refusal. Draft §6.2.3.3's obligation
  // travels on the phase, so the open-stream refusal has to be read *before* the reset that would
  // erase it — and a refusal that mutates nothing is not "doing something else" ahead of the
  // discharge. Every path that actually begins an operation still resets, which is strictly more.
  EntryPoint {
    name: "start",
    discharge: Discharge::OnEntry,
    meaningful: &ALL_PHASES,
    // The three endings, and no open one: a source stream the driver has not been told to cancel
    // is the one thing `start` cannot silently replace.
    stream: &[
      ResponseStream::Completed,
      ResponseStream::Failed,
      ResponseStream::Cancelled,
    ],
    guards: &[Guard::Stream],
    structural: "",
  },
  EntryPoint {
    name: "poll_resolve",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[Guard::Started],
    structural: "Delivered needs no test: `poll_response` only yields once the ready chain is \
                 empty and `live` is zero, so after it has there is nothing to offer and this \
                 answers `None` by construction rather than by check.",
  },
  EntryPoint {
    name: "handle_resolved",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[],
    structural: "Both excluded phases are covered by the `ReqId` itself: an id is validated by \
                 epoch and generation, `reset` moves the epoch, and delivery happens only once \
                 every entry is free — so a call in either phase carries an id that is already \
                 stale and is ignored.",
  },
  EntryPoint {
    name: "handle_field_error",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[],
    structural: "The same `ReqId` validation as `handle_resolved`: epoch and generation make an id \
                 from before a `reset`, or from after delivery, stale and ignored without any \
                 phase flag being read.",
  },
  EntryPoint {
    name: "handle_field_error_with",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[],
    structural: "The same `ReqId` validation as `handle_field_error`: epoch and generation make an \
                 id from before a `reset`, or from after delivery, stale — and a stale id records \
                 nothing and hands the map back as `UnattachedExtensions::Stale`, without any \
                 phase flag being read.",
  },
  EntryPoint {
    name: "poll_abandoned",
    discharge: Discharge::OnEntry,
    // Delivered on purpose: `poll_response` deliberately does not withhold on abandoned entries,
    // so retiring them afterwards is the channel working rather than a call out of phase.
    meaningful: &[Phase::Running, Phase::Delivered],
    stream: &[],
    guards: &[],
    structural: "Idle needs no test: `reset` sets the abandoned count to zero and empties the \
                 slab, so the count is the guard and the loop is never entered.",
  },
  EntryPoint {
    name: "set_extensions",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[Guard::Started, Guard::Delivered],
    structural: "",
  },
  EntryPoint {
    name: "take_extensions",
    discharge: Discharge::OnEntry,
    // Every phase, and truthfully in each: before an operation and after delivery there is no map,
    // so `None` is the right answer rather than an accepted call that cannot be honoured.
    meaningful: &ALL_PHASES,
    stream: &[],
    guards: &[],
    structural: "",
  },
  // The one row whose `self.phase` read is a *transition* rather than a legality test, and the
  // column is right to demand it: under a subscription whose source stream has already ended, this
  // call is what completes the response stream, so it no longer means the same thing under all
  // three operation kinds. The state named is the published one it acts in — a recorded ending is
  // still `Streaming` until the result it is queued behind is taken here.
  EntryPoint {
    name: "poll_response",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[ResponseStream::Streaming],
    guards: &[Guard::Started, Guard::Delivered, Guard::Stream],
    structural: "",
  },
  // One body serves both, so this row repeats the one above.
  EntryPoint {
    name: "poll_response_with_source",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[ResponseStream::Streaming],
    guards: &[Guard::Started, Guard::Delivered, Guard::Stream],
    structural: "",
  },
  // ── the crate-visible entry points a `Session` calls between polls ──────────────────────────
  EntryPoint {
    name: "settle_ready",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Running],
    stream: &[],
    guards: &[],
    structural: "Both excluded phases have nothing queued: `reset` empties the ready chain and the \
                 withheld run, and a response is delivered only once both are empty, so outside \
                 Running there is no slot to pop and none to release.",
  },
  // The phase is read to be written back, so that ending one event's execution does not end the
  // stream it belongs to.
  EntryPoint {
    name: "retire_delivered_response",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Delivered],
    stream: &[
      ResponseStream::Streaming,
      ResponseStream::Completed,
      ResponseStream::Failed,
    ],
    guards: &[Guard::Delivered, Guard::Stream],
    structural: "The delivered flag is tested the other way round here: the body returns unless \
                 it is set, and `reset` clears it with `started`, so the one test keeps out both \
                 Idle and Running.",
  },
  EntryPoint {
    name: "retire_source_offer",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Idle],
    stream: &[ResponseStream::Creating],
    guards: &[Guard::Stream],
    structural: "Running and Delivered are unreachable while the stream is Creating, as for \
                 `handle_source_stream`: draft §6.2.3.1 begins no execution, so nothing has set \
                 `started` yet.",
  },
  // ── draft §6.2.3, the five that read the operation-kind slot ─────────────────────────────────
  //
  // Every one of them names a stream state, and none of them tests `started` except the intake —
  // which is the shape to expect rather than a coincidence. A subscription's legality question is
  // "where is the response stream", and only §6.2.3.2's ordering also needs to know where *this
  // event* is.
  EntryPoint {
    name: "handle_source_stream",
    discharge: Discharge::OnEntry,
    meaningful: &[Phase::Idle],
    stream: &[ResponseStream::Creating],
    guards: &[Guard::Stream],
    structural: "Running and Delivered are unreachable while the stream is Creating, and the \
                 stream test is what keeps them out: draft §6.2.3.1 begins no execution, so \
                 `start` leaves `started` false for a subscription and only `handle_source_event` \
                 — which requires Streaming — ever sets it.",
  },
  EntryPoint {
    name: "handle_source_event",
    discharge: Discharge::OnEntry,
    // Idle is between events and after `handle_source_stream`; Delivered is the ordinary case, the
    // previous event's result having been taken.
    meaningful: &[Phase::Idle, Phase::Delivered],
    stream: &[ResponseStream::Streaming],
    guards: &[Guard::Started, Guard::Delivered, Guard::Stream],
    structural: "Running is excluded by the conjunction of both flags rather than by either alone, \
                 and that conjunction is draft §6.2.3.2's ordering: an execution begun and not \
                 delivered is the previous event's, so accepting this event would discard an \
                 execution result the specification requires to be emitted. It is reported as \
                 `SourceEventError::Outstanding`, with the event handed back.",
  },
  // The two endings that read *both* execution flags, and that pair is the whole of the repair.
  // Running is not excluded — a source stream ends when it ends, mid-event included — it is the
  // phase in which the ending is recorded rather than performed, so the accepted event's execution
  // result survives to be emitted.
  EntryPoint {
    name: "handle_source_complete",
    discharge: Discharge::OnEntry,
    // Every execution phase, because a source stream ends when it ends: between events, mid-event
    // with requests outstanding, and after a result has been taken are all reachable.
    meaningful: &ALL_PHASES,
    stream: &[ResponseStream::Streaming],
    guards: &[Guard::Started, Guard::Delivered, Guard::Stream],
    structural: "",
  },
  EntryPoint {
    name: "handle_source_error",
    discharge: Discharge::OnEntry,
    meaningful: &ALL_PHASES,
    stream: &[ResponseStream::Streaming],
    guards: &[Guard::Started, Guard::Delivered, Guard::Stream],
    structural: "",
  },
  EntryPoint {
    name: "unsubscribe",
    discharge: Discharge::OnEntry,
    // Draft §6.2.3.3 arrives when a client disconnects, which is to say at any moment.
    meaningful: &ALL_PHASES,
    stream: &[ResponseStream::Creating, ResponseStream::Streaming],
    guards: &[Guard::Stream],
    structural: "",
  },
];

/// This module's own source, which is where the method set comes from.
const SOURCE: &str = include_str!("./mod.rs");

/// One method taking `&mut self` that is visible outside the module: its name, and its body.
struct Entry<'s> {
  name: &'s str,
  body: &'s str,
}

/// Returns every `pub` or `pub(…)` method in `text` whose receiver is `&mut self`.
///
/// Text rather than `syn`, and the trade is stated because it is the risky half of this gate. What
/// keeps it honest is not the parser's cleverness, it is that the test plants a drift form for each
/// branch and requires every one to be caught — a checker proven against the one example it was
/// written for is the failure this repository has already met once.
///
/// Three things make the scan safe rather than merely lucky. It anchors on a newline followed by
/// exactly two spaces and `pub`, which is an inherent-impl method and cannot be reached from
/// inside a `///` line, whose prefix is `  /// `. The parameter list is found by paren depth. And
/// the body ends at the first line that is exactly two spaces and a closing brace, which is where
/// rustfmt puts the end of a method in an impl block and nowhere else — `cargo fmt --check` is a
/// gate in this repository, so that is a guarantee rather than a hope, and it avoids brace
/// balancing over string and char literals entirely.
fn entry_points(text: &str) -> std::vec::Vec<Entry<'_>> {
  /// A newline, the two-space indent of an inherent-impl method, and `pub`.
  const ANCHOR: &str = "\n  pub";
  /// The line rustfmt closes such a method with.
  const CLOSE: &str = "\n  }";

  let mut found = std::vec::Vec::new();
  let mut cursor = 0usize;
  while let Some(at) = text[cursor..].find(ANCHOR) {
    // Just past `pub`, where a restricted visibility has its parenthesis.
    cursor += at + ANCHOR.len();
    let after = &text[cursor..];
    let after = match after.strip_prefix('(') {
      Some(restricted) => match restricted.split_once(')') {
        Some((_, rest)) => rest,
        None => continue,
      },
      None => after,
    };

    // `pub fn`, `pub const fn`, `pub unsafe fn`, `pub async fn` — anything else at this indent is
    // not a method and is skipped. A form this list does not know about would be missed silently,
    // so `the_reader_finds_every_visibility_and_qualifier` plants one of each.
    let Some(signature) = after.strip_prefix(' ').and_then(|rest| {
      ["fn ", "const fn ", "unsafe fn ", "async fn "]
        .iter()
        .find_map(|prefix| rest.strip_prefix(prefix))
    }) else {
      continue;
    };
    let name_len = signature
      .find(|c: char| !c.is_alphanumeric() && c != '_')
      .unwrap_or(signature.len());
    let name = &signature[..name_len];
    let tail = &signature[name_len..];

    // The parameter list, by paren depth. Generic parameters come before it and open no paren.
    let Some(open) = tail.find('(') else { continue };
    let mut depth = 0usize;
    let mut close = None;
    for (index, character) in tail[open..].char_indices() {
      match character {
        '(' => depth += 1,
        ')' => {
          depth -= 1;
          if depth == 0 {
            close = Some(open + index);
            break;
          }
        }
        _ => {}
      }
    }
    let Some(close) = close else { continue };

    let receiver: std::string::String = tail[open + 1..close]
      .split_whitespace()
      .collect::<std::vec::Vec<_>>()
      .join(" ");
    if !receiver.starts_with("&mut self") {
      continue;
    }

    // The body starts at the first brace after the signature; a return type and a `where` clause
    // hold none.
    let Some(brace) = tail[close..].find('{') else {
      continue;
    };
    let body = &tail[close + brace + 1..];
    let body = match body.find(CLOSE) {
      Some(end) => &body[..end],
      None => body,
    };
    found.push(Entry { name, body });
  }
  found
}

/// Returns whether `body` splits the executor first and then opens with `statement`.
///
/// "Before it does anything else" is the obligation's actual wording, so `self.split()` followed
/// immediately by `statement` is what is checked rather than merely present. Line comments are
/// skipped because the release call is often introduced by one.
fn opens_with(body: &str, statement: &str) -> bool {
  let mut lines = body
    .lines()
    .map(str::trim)
    .filter(|line| !line.is_empty() && !line.starts_with("//"));
  let Some(first) = lines.next() else {
    return false;
  };
  let splits =
    first == "let (holder, state) = self.split();" || first == "let (_, state) = self.split();";
  if !splits {
    return false;
  }
  lines.next() == Some(statement)
}

/// Returns the phase flags `body` **reads**, which is not the same as the ones it mentions.
///
/// `start` writes `self.started = true` and `poll_response` writes `self.delivered = true`, and an
/// assignment is the opposite of a guard — it is the transition the guard exists to notice. So an
/// occurrence followed by a single `=` is skipped and one followed by anything else, `==` included,
/// is a read.
fn guards_read(body: &str) -> std::vec::Vec<Guard> {
  let mut found = std::vec::Vec::new();
  for guard in Guard::ALL {
    let field = guard.field();
    let mut cursor = 0usize;
    while let Some(at) = body[cursor..].find(field) {
      let rest = body[cursor + at + field.len()..].trim_start();
      cursor += at + field.len();
      let assignment = rest.starts_with('=') && !rest.starts_with("==");
      if !assignment {
        found.push(guard);
        break;
      }
    }
  }
  found.sort_unstable();
  found
}

/// Methods whose body is the shared remainder of more than one entry point.
///
/// Read as part of every entry point that calls one, so a guard that moved into the shared body is
/// still a guard each caller's row has to declare.
const SHARED_BODIES: &[&str] = &["finished_response"];

/// Returns the phase flags an entry point reads, in `body` or in a [`SHARED_BODIES`] method it
/// calls.
fn guards_performed(text: &str, body: &str) -> std::vec::Vec<Guard> {
  let mut found = guards_read(body);
  for name in SHARED_BODIES {
    if !body.contains(&std::format!("state.{name}(")) {
      continue;
    }
    let at = text
      .find(&std::format!("\n  fn {name}"))
      .unwrap_or_else(|| {
        panic!("`SHARED_BODIES` names `{name}`, which the source does not define")
      });
    let shared = &text[at + 1..];
    let end = shared
      .find("\n  }\n")
      .expect("rustfmt closes a method at its own indent");
    // The shared body is a method of the state itself, so what an entry point spells `state.` it
    // spells `self.`.
    found.extend(guards_read(&shared[..end].replace("self.", "state.")));
  }
  found.sort_unstable();
  found.dedup();
  found
}

/// The reader finds a method under every visibility and qualifier it can carry, and only a
/// `&mut self` one.
#[test]
fn the_reader_finds_every_visibility_and_qualifier() {
  const PLANTED: &str = "impl Executor {
  pub fn plain(&mut self) {
    body();
  }

  pub const fn constant(&mut self) {
    body();
  }

  pub(crate) fn crate_visible(&mut self) {
    body();
  }

  pub(super) fn parent_visible(&mut self) {
    body();
  }

  pub(crate) fn reads_only(&self) {
    body();
  }

  fn private(&mut self) {
    body();
  }
}
";
  let names: std::vec::Vec<&str> = entry_points(PLANTED)
    .iter()
    .map(|entry| entry.name)
    .collect();
  assert_eq!(
    names,
    ["plain", "constant", "crate_visible", "parent_visible"]
  );
}

/// Every public or crate-visible `&mut self` entry point declares how it settles the previous call
/// and which phases it is legal in, and the source agrees with both.
///
/// **Two axes, because one round of review found a defect on each and they were the same mistake.**
/// The release axis came first: `set_extensions` and `take_extensions` shipped without `on_entry`,
/// so a driver could drop a `FieldRequest`, call one of them, and leave the argument values and a
/// parked object value held. The phase axis came next: `set_extensions` also accepted a map before
/// `start` — which the next `start` then dropped — and after delivery, where no response could ever
/// carry it. Neither of those is a release bug, and a table that ranged only over releases was
/// complete along its own axis and blind along the other.
///
/// That is the shape to keep in mind when a ninth entry point arrives: this table is an enumeration
/// of *attributes of the answer*, and the failure mode is not a missing row, it is a missing
/// column.
#[cfg_attr(
  miri,
  ignore = "A SOURCE CENSUS, AND NOT A MIRI SUBJECT. What is asserted below is that every public \
            entry point in `execute.rs` opens with its declared discharge and reads exactly its \
            declared phase guards — a property of 5 133 lines of source read through \
            `include_str!`, and not of an execution: nothing here runs the executor, so an \
            interpreter has none of this crate's code to check. Read for its kind at 206.9 s under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25), 198.7 s under \
            Tree Borrows. The file's header carries the table. Declared in `ci/miri_scope.py`'s \
            ignore table, which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn every_public_entry_point_declares_its_discharge_and_its_phases() {
  let entries = entry_points(SOURCE);
  assert!(
    entries.len() >= ENTRY_PROTOCOL.len(),
    "the reader found {} visible `&mut self` methods and the table names {} — a reader that has \
     stopped finding the surface reports a clean file, so this fails instead",
    entries.len(),
    ENTRY_PROTOCOL.len()
  );

  for entry in &entries {
    let Some(declared) = ENTRY_PROTOCOL.iter().find(|row| row.name == entry.name) else {
      panic!(
        "`{}` is a visible `&mut self` entry point that `ENTRY_PROTOCOL` does not name. Every call \
         in must settle the previous one's lends before doing anything else, and must say which \
         phases it is legal in — see `Executor`'s header. Add the row, do not omit it.",
        entry.name
      );
    };

    // Axis 1: the release.
    assert!(
      opens_with(entry.body, declared.discharge.statement()),
      "`{}` declares `{:?}` but its body does not open with `{}`. The obligation is \"before it \
       does anything else\", so the call has to be first.",
      entry.name,
      declared.discharge,
      declared.discharge.statement()
    );

    // Axis 2: the phase. The declared guards must be exactly the flags the body reads.
    let read = guards_performed(SOURCE, entry.body);
    let mut named = declared.guards.to_vec();
    named.sort_unstable();
    assert_eq!(
      read, named,
      "`{}` declares the phase guards {:?} and its body reads {:?}. A guard the table claims and \
       the code does not perform is a phase nothing keeps out.",
      entry.name, named, read
    );

    // Every excluded phase is either guarded or argued for.
    for phase in ALL_PHASES {
      if declared.meaningful.contains(&phase) {
        continue;
      }
      let guarded = declared
        .guards
        .iter()
        .any(|guard| guard.excludes() == Some(phase));
      assert!(
        guarded || declared.structural.len() >= MIN_REASON,
        "`{}` is not meaningful in {phase:?}, performs no guard that excludes it, and gives no \
         structural reason of at least {MIN_REASON} bytes saying why none is needed. A phase kept \
         out by nothing and explained by nothing is the `set_extensions` defect again.",
        entry.name
      );
    }

    // Axis 3: the operation kind. Reading `self.phase` and naming the stream states it admits are
    // two halves of one claim, and each is the other's check — a row that names states while the
    // body tests nothing is a caption, and a body that tests the phase while the row names nothing
    // is a guard no column records.
    let reads_phase = declared.guards.contains(&Guard::Stream);
    assert_eq!(
      reads_phase,
      !declared.stream.is_empty(),
      "`{}` declares the stream states {:?} and {} `self.phase`. A draft §6.2.3 entry point is \
       exactly the one that reads the operation-kind slot, so the two have to agree.",
      entry.name,
      declared.stream,
      if reads_phase {
        "reads"
      } else {
        "does not read"
      }
    );

    // A method legal everywhere on *both* axes has nothing to guard and nothing to argue. The
    // stream column is part of the condition rather than beside it: draft §6.2.3's terminations are
    // legal in every execution phase and still refuse three of the five stream states, so a row
    // naming any stream state is performing a guard whatever its `meaningful` says.
    if declared.meaningful.len() == ALL_PHASES.len() && declared.stream.is_empty() {
      assert!(
        declared.guards.is_empty() && declared.structural.is_empty(),
        "`{}` is declared meaningful in every phase, under every operation kind, and yet carries a \
         guard or a structural reason. One of the two claims is wrong.",
        entry.name
      );
    }
  }

  for row in ENTRY_PROTOCOL {
    assert!(
      entries.iter().any(|entry| entry.name == row.name),
      "`ENTRY_PROTOCOL` names `{}`, which is no longer a visible `&mut self` method. Either it was \
       renamed and the table is stale, or the reader stopped finding the surface.",
      row.name
    );
  }
}

/// A driver value that says how many of itself are alive.
///
/// The in-crate twin of `smear/tests/proto_execute.rs`'s `Counted`, and it is here rather than only
/// there because this file is where the entry-point table lives: the behavioural half has to read
/// the same list as the derived half, and a list crossed with itself in two crates is a list that
/// drifts.
#[derive(Debug)]
struct Tracked {
  live: std::rc::Rc<core::cell::Cell<usize>>,
  payload: Value,
}

impl Tracked {
  fn new(live: &std::rc::Rc<core::cell::Cell<usize>>, payload: Value) -> Self {
    live.set(live.get() + 1);
    Self {
      live: std::rc::Rc::clone(live),
      payload,
    }
  }
}

impl Drop for Tracked {
  fn drop(&mut self) {
    self.live.set(self.live.get() - 1);
  }
}

/// A space whose variable table hands each value **over**, so a live count is the executor's.
struct Counting {
  mint: std::rc::Rc<core::cell::Cell<usize>>,
  variables: std::vec::Vec<(&'static str, Tracked)>,
}

impl Values for Counting {
  type Value = Tracked;

  fn is_null(&self, _: &Tracked) -> bool {
    false
  }
  fn as_bool(&self, _: &Tracked) -> Option<bool> {
    None
  }
  fn as_str<'a>(&'a self, _: &'a Tracked) -> Option<&'a str> {
    None
  }
  fn list_len(&self, value: &Tracked) -> Option<usize> {
    match value.payload {
      Value::List(len) => Some(len),
      _ => None,
    }
  }
  fn list_item(&mut self, _: &Tracked, _: usize) -> Tracked {
    Tracked::new(&self.mint, Value::Obj)
  }
  fn type_name<'a>(&'a self, _: &'a Tracked) -> Option<&'a str> {
    None
  }
  fn coerce_leaf(&mut self, value: Tracked, _: Leaf<'_>) -> Option<Tracked> {
    Some(value)
  }
  fn variable(&mut self, name: &str) -> Option<Tracked> {
    let index = self
      .variables
      .iter()
      .position(|(declared, _)| *declared == name)?;
    Some(self.variables.remove(index).1)
  }
}

const LEND_SDL: &str = r#"
type Query {
  nest: Wrap
}
type Wrap {
  echo(text: String): String
}
"#;

/// The one query that opens **both** lends at once.
///
/// `nest` has exactly one child, so offering `echo` is the last enqueued child departing and parks
/// `nest` in `deferred`; and `echo` takes a variable argument, so draft §6.4.1's checked value is
/// sitting in `scratch_args` at the same moment.
const LEND_QUERY: &str = r#"query ($text: String) { nest { echo(text: $text) } }"#;

/// Drives an executor to the point where a dropped `FieldRequest` has left both lends open, then
/// hands it to `call`.
///
/// Returns `(arguments still held, tree values still held)` after `call` returned.
fn with_both_lends_open(
  call: impl FnOnce(&mut Executor<'_, &str, Counting>, ReqId, &std::rc::Rc<core::cell::Cell<usize>>),
) -> (usize, usize) {
  let (schema, document) = compile_against(LEND_SDL, LEND_QUERY);
  with_both_lends_open_in(Executor::new(&schema, &document), call)
}

/// [`with_both_lends_open`], over an executor of [`LEND_QUERY`] the caller built.
fn with_both_lends_open_in<'h, S, H>(
  mut executor: Executor<'h, S, Counting, H>,
  call: impl FnOnce(&mut Executor<'h, S, Counting, H>, ReqId, &std::rc::Rc<core::cell::Cell<usize>>),
) -> (usize, usize)
where
  S: AsRef<[u8]> + 'h,
  H: crate::Hold<'h, S>,
{
  let arguments = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let tree = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let mut space = Counting {
    mint: std::rc::Rc::clone(&tree),
    variables: std::vec![(); 1]
      .into_iter()
      .map(|()| ("text", Tracked::new(&arguments, Value::Text)))
      .collect(),
  };
  executor
    .start(&mut space, None, Tracked::new(&tree, Value::Obj))
    .expect("the operation resolves");

  let nest = executor.poll_resolve(&mut space).expect("`nest`").id();
  executor.handle_resolved(&mut space, nest, Tracked::new(&tree, Value::Obj));
  let echo = executor.poll_resolve(&mut space).expect("`echo`").id();

  assert_eq!(
    arguments.get(),
    1,
    "the checked argument value is lent to the request just offered"
  );
  let parked = tree.get();
  assert!(
    parked > 0,
    "`nest` is parked in `deferred` and still holds its object value"
  );

  call(&mut executor, echo, &tree);
  (arguments.get(), tree.get())
}

/// Every public or crate-visible `&mut self` entry point closes the lends the previous call left
/// open.
///
/// The behavioural half of the protocol `Executor`'s header states, and the counterpart to
/// `every_public_entry_point_declares_its_discharge`: that one proves the *table* names every
/// method, this one proves the discharge each row claims actually happens. Neither is sufficient
/// alone — a table can be complete and wrong, and a release can be real and unlisted.
///
/// Both lends are opened at once so that a method settling only one of them fails here. That is not
/// hypothetical: `on_entry` is two calls, and the defect this whole gate exists for —
/// `set_extensions` shipping without it — left *both* held.
#[test]
fn every_public_entry_point_settles_the_previous_call() {
  // Each case drops the offered `FieldRequest` before calling in, which is what makes the two
  // lends stale rather than live.
  let covered: std::vec::Vec<&str> = std::vec::Vec::from([
    "start",
    "poll_resolve",
    "handle_resolved",
    "handle_field_error",
    "handle_field_error_with",
    "poll_abandoned",
    "set_extensions",
    "take_extensions",
    "poll_response",
    "poll_response_with_source",
    "settle_ready",
    "retire_delivered_response",
    "retire_source_offer",
    "handle_source_stream",
    "handle_source_event",
    "handle_source_complete",
    "handle_source_error",
    "unsubscribe",
  ]);
  let mut names: std::vec::Vec<&str> = ENTRY_PROTOCOL.iter().map(|row| row.name).collect();
  let mut expected = covered.clone();
  names.sort_unstable();
  expected.sort_unstable();
  assert_eq!(
    names, expected,
    "this test's cases and `ENTRY_PROTOCOL` must name the same methods, or one of the two halves \
     is watching a surface the other is not"
  );

  let after = |label: &str, held: (usize, usize)| {
    assert_eq!(
      held.0, 0,
      "`{label}` left the previous request's argument value held"
    );
  };

  after(
    "start",
    with_both_lends_open(|executor, _, tree| {
      let mut space = Counting {
        mint: std::rc::Rc::clone(tree),
        variables: std::vec::Vec::new(),
      };
      executor
        .start(&mut space, None, Tracked::new(tree, Value::Obj))
        .expect("a second operation resolves");
    }),
  );
  after(
    "poll_resolve",
    with_both_lends_open(|executor, _, tree| {
      let mut space = Counting {
        mint: std::rc::Rc::clone(tree),
        variables: std::vec::Vec::new(),
      };
      let _ = executor.poll_resolve(&mut space);
    }),
  );
  after(
    "handle_resolved",
    with_both_lends_open(|executor, echo, tree| {
      let mut space = Counting {
        mint: std::rc::Rc::clone(tree),
        variables: std::vec::Vec::new(),
      };
      executor.handle_resolved(&mut space, echo, Tracked::new(tree, Value::Text));
    }),
  );
  after(
    "handle_field_error",
    with_both_lends_open(|executor, echo, _| {
      executor.handle_field_error(echo, "no");
    }),
  );
  after(
    "handle_field_error_with",
    with_both_lends_open(|executor, echo, _| {
      let _ = executor.handle_field_error_with(echo, "no", Extensions::new(executor.limits()));
    }),
  );
  after(
    "poll_abandoned",
    with_both_lends_open(|executor, _, _| {
      let _ = executor.poll_abandoned();
    }),
  );
  after(
    "set_extensions",
    with_both_lends_open(|executor, _, _| {
      let _ = executor.set_extensions(Extensions::new(executor.limits()));
    }),
  );
  after(
    "take_extensions",
    with_both_lends_open(|executor, _, _| {
      let _ = executor.take_extensions();
    }),
  );
  after(
    "poll_response",
    with_both_lends_open(|executor, _, _| {
      let _ = executor.poll_response();
    }),
  );

  // The crate-visible ones. The two `retire_*` methods find nothing to retire in this phase, and
  // the release has to happen anyway.
  #[cfg(target_has_atomic = "ptr")]
  {
    use std::sync::Arc;

    let holder = crate::Owned::new(
      owned_support::build_schema(LEND_SDL),
      Arc::new(owned_support::parse_str_doc(LEND_QUERY)),
      LEND_QUERY,
    )
    .expect("the source is UTF-8");
    after(
      "poll_response_with_source",
      with_both_lends_open_in(
        Executor::from_holder(holder, Limits::default()),
        |executor, _, _| {
          let _ = executor.poll_response_with_source();
        },
      ),
    );
    after(
      "settle_ready",
      with_both_lends_open(|executor, _, _| executor.settle_ready()),
    );
    after(
      "retire_delivered_response",
      with_both_lends_open(|executor, _, _| executor.retire_delivered_response()),
    );
    after(
      "retire_source_offer",
      with_both_lends_open(|executor, _, _| executor.retire_source_offer()),
    );
  }

  // Draft §6.2.3's five, driven on the same *query* fixture as the other nine and on purpose. Each
  // of them refuses here — the phase is `Query`, so there is no response stream — and the release
  // has to happen anyway, because `on_entry` runs before the refusal for the reason
  // `set_extensions` does. A method that tested its phase first and released afterwards would pass
  // every subscription test and fail exactly this one.
  after(
    "handle_source_stream",
    with_both_lends_open(|executor, _, _| {
      assert!(
        !executor.handle_source_stream(),
        "a query has no draft §6.2.3.1 in progress"
      );
    }),
  );
  after(
    "handle_source_event",
    with_both_lends_open(|executor, _, tree| {
      let mut space = Counting {
        mint: std::rc::Rc::clone(tree),
        variables: std::vec::Vec::new(),
      };
      let refused = executor
        .handle_source_event(&mut space, Tracked::new(tree, Value::Obj))
        .expect_err("a query has no response stream to emit on");
      assert!(matches!(refused, SourceEventError::NotStreaming(_)));
      // The refusal hands the event back, so the value dies with this binding rather than inside
      // the executor — which is the whole reason the variant carries it.
      drop(refused.into_value());
    }),
  );
  after(
    "handle_source_complete",
    with_both_lends_open(|executor, _, _| {
      assert!(!executor.handle_source_complete(), "a query has no stream");
    }),
  );
  after(
    "handle_source_error",
    with_both_lends_open(|executor, _, _| {
      assert!(!executor.handle_source_error(), "a query has no stream");
    }),
  );
  after(
    "unsubscribe",
    with_both_lends_open(|executor, _, _| {
      assert!(
        !executor.unsubscribe(),
        "a query has no response stream to cancel"
      );
    }),
  );
}

/// The deferred object value, specifically, and not only the arguments.
///
/// Split out because `on_entry` is two releases and a method could plausibly do one. The count is
/// read against the same call made through a known-good entry point, so the assertion is "these two
/// agree" rather than a number written down by hand.
#[test]
fn the_extensions_entry_points_settle_the_deferred_object_too() {
  let through_poll = with_both_lends_open(|executor, _, _| {
    let _ = executor.poll_abandoned();
  });
  for (label, held) in [
    (
      "set_extensions",
      with_both_lends_open(|executor, _, _| {
        let _ = executor.set_extensions(Extensions::new(executor.limits()));
      }),
    ),
    (
      "take_extensions",
      with_both_lends_open(|executor, _, _| {
        let _ = executor.take_extensions();
      }),
    ),
    (
      "handle_field_error_with",
      with_both_lends_open(|executor, echo, _| {
        let _ = executor.handle_field_error_with(echo, "no", Extensions::new(executor.limits()));
      }),
    ),
  ] {
    assert_eq!(
      held, through_poll,
      "`{label}` must leave exactly what `poll_abandoned` leaves; it settled less"
    );
  }
}

/// How many entries the lax map is grown to before it is emptied.
///
/// The map's high-water mark lands on exactly this, so the overshoot against the strict ceiling
/// below is a number rather than an argument. Emptying the map from its first key shifts every
/// later entry down once per removal, so the fixture is quadratic in this; that cost is why it is
/// 4,096 and not a million, and it is a cost the *map's* ceilings bound and the executor's do not.
const GROWN_ENTRIES: usize = 4096;

/// A map grown under a lax `Limits` and emptied does not carry its allocation into a strict
/// executor.
///
/// The two ceilings `set_extensions` re-checks bound what the map *reports* — `len` and
/// `key_bytes` — and the resource being bounded is what it *holds*. `remove` gives the key bytes
/// back to the ceiling and gives no room back to the allocator, so an empty map can arrive holding
/// allocations no `Limits` this executor was built with ever authorised.
///
/// Read off the executor's own field rather than through
/// [`take_extensions`](Executor::take_extensions), because the claim is about what is *retained*:
/// taking the map back is one of the three things that ends the retention.
#[cfg_attr(
  miri,
  ignore = "AN ALLOCATION GATE, AND NOT A MIRI SUBJECT. What is asserted below is how many entry \
            slots the executor retains after accepting a map grown under laxer limits, which is \
            the shape of an allocation, re-derived by an interpreter out of the same MIR, and not \
            a question of undefined behaviour. Its fixture is `GROWN_ENTRIES` inserts and removes \
            on a map whose `remove` shifts every later entry, quadratic by design. Found by the \
            five-minute detector's measurement: over five minutes under `cargo miri test` on \
            aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's header carries the \
            table. Declared in `ci/miri_scope.py`'s ignore table, which is what stops this from \
            being a coverage cut nobody chose."
)]
#[test]
fn an_accepted_map_retains_no_capacity_the_executor_never_authorised() {
  let lax = Limits::default()
    .with_max_extension_entries(NonZeroU32::new(GROWN_ENTRIES as u32).expect("not zero"))
    .with_max_extension_key_bytes(NonZeroU32::new(1 << 20).expect("not zero"));
  // The key-byte ceiling is deliberately *above* the capacity being planted, and not a small
  // number chosen to look strict. There are two ceilings a repair could read here and only one of
  // them bounds entry slots; with the other one set low, a repair reading it would shrink anyway
  // and this case would pass a bound it never checked.
  let strict = Limits::default()
    .with_max_extension_entries(NonZeroU32::new(4).expect("not zero"))
    .with_max_extension_key_bytes(NonZeroU32::new(GROWN_ENTRIES as u32 * 2).expect("not zero"));

  let mut map: Extensions<Value> = Extensions::new(&lax);
  for index in 0..GROWN_ENTRIES {
    map
      .insert(&std::format!("k{index}"), Value::Text)
      .expect("the lax map has room");
  }
  let grown = map.capacity();
  assert!(
    grown >= GROWN_ENTRIES,
    "the map did not actually grow: {grown} slots"
  );
  for index in 0..GROWN_ENTRIES {
    map
      .remove(&std::format!("k{index}"))
      .expect("every key was inserted");
  }
  assert_eq!(map.len(), 0, "empty by every ceiling the executor reads");
  assert_eq!(map.key_bytes(), 0, "and by the other one");
  assert_eq!(
    map.capacity(),
    grown,
    "and still holding every slot: `remove` refunds the budget and never the allocation, which is \
     the whole gap this case is about"
  );

  let (schema, document) = compile("{ nest { boom } }");
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, strict);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  executor
    .set_extensions(map)
    .expect("nothing it reports is over a ceiling");

  let retained = executor
    .split_ref()
    .1
    .extensions
    .as_ref()
    .expect("the map was accepted")
    .capacity();
  let slot = core::mem::size_of::<(std::boxed::Box<str>, Value)>();
  assert!(
    retained as u64 <= u64::from(strict.max_extension_entries.get()),
    "the executor is holding {retained} entry slots ({} bytes) under a ceiling of {}, grown to \
     {grown} under a `Limits` it never agreed to",
    retained * slot,
    strict.max_extension_entries.get()
  );
}

/// The map [`take_extensions`](Executor::take_extensions) hands back re-enters through the same
/// gate.
///
/// A returned map still carries the ceilings it was *created* under — the lax ones, because
/// nothing rewrites them on acceptance — so a driver can grow it again well past anything this
/// executor authorised and attach it a second time. What closes that is not a second check: it is
/// that `set_extensions` is the only site in this file that writes `self.extensions`, so the round
/// trip has exactly one way back in and it is the normalizing one.
#[test]
fn a_map_taken_back_and_regrown_re_enters_through_the_same_gate() {
  /// Smaller than the first case's, because this half is about the path and not the size.
  const REGROWN: usize = 256;

  // One over, because the map keeps the entry it was first attached with while it regrows.
  let lax = Limits::default()
    .with_max_extension_entries(NonZeroU32::new(REGROWN as u32 + 1).expect("not zero"))
    .with_max_extension_key_bytes(NonZeroU32::new(1 << 20).expect("not zero"));
  // Above the regrown capacity, for the reason the case above states.
  let strict = Limits::default()
    .with_max_extension_entries(NonZeroU32::new(4).expect("not zero"))
    .with_max_extension_key_bytes(NonZeroU32::new(REGROWN as u32 * 8).expect("not zero"));

  let (schema, document) = compile("{ nest { boom } }");
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, strict);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  let mut map: Extensions<Value> = Extensions::new(&lax);
  map.insert("first", Value::Text).expect("room");
  executor.set_extensions(map).expect("one entry, under four");

  let mut back = executor.take_extensions().expect("the map comes back");
  for index in 0..REGROWN {
    back
      .insert(&std::format!("k{index}"), Value::Text)
      .expect("the ceilings that came back with it are still the lax ones");
  }
  assert!(
    back.capacity() > strict.max_extension_entries.get() as usize,
    "the second growth has to actually exceed the executor's ceiling, or this case proves nothing"
  );
  for index in 0..REGROWN {
    back
      .remove(&std::format!("k{index}"))
      .expect("every key was inserted");
  }

  executor
    .set_extensions(back)
    .expect("one entry again, under four");
  let retained = executor
    .split_ref()
    .1
    .extensions
    .as_ref()
    .expect("the map was accepted")
    .capacity();
  assert!(
    retained as u64 <= u64::from(strict.max_extension_entries.get()),
    "a second pass through the gate retained {retained} slots under a ceiling of {}",
    strict.max_extension_entries.get()
  );
}

// ---------------------------------------------------------------------------------------
// draft §7.1.6 per-error `extensions`
// ---------------------------------------------------------------------------------------

/// A nullable leaf to fail at the root, a non-null leaf under a nullable object to propagate from,
/// and a list a driver can answer with something that is not one.
const ERROR_MAP_SDL: &str = r#"
type Query {
  plain: String
  nest: Wrap
  bulk: [String]
}
type Wrap {
  text: String
  must: String!
}
"#;

/// A message the 16-byte arena in `a_map_reported_with_an_unstorable_message_is_kept` cannot hold
/// beside the five bytes of `plain`.
const UNSTORABLE: &str = "a message far longer than the sixteen bytes of arena this executor has";

/// A map holding one entry under `key`, built under `limits`.
fn one_entry(limits: &Limits, key: &str) -> Extensions<Value> {
  let mut map = Extensions::new(limits);
  map
    .insert(key, Value::Text)
    .expect("one short key is under every ceiling a case here builds a map with");
  map
}

/// Answers `id` with a one-entry map under `key`, and requires the stale outcome with the map in
/// it.
fn refused_as_stale(executor: &mut Executor<'_, &str, Space>, id: ReqId, key: &str) {
  let map = one_entry(executor.limits(), key);
  let Err(UnattachedExtensions::Stale(back)) = executor.handle_field_error_with(id, "late", map)
  else {
    panic!("the `{key}` answer named a stale id and was not refused as one");
  };
  assert!(
    back.get(key).is_some(),
    "the `{key}` map came back without its entry"
  );
}

/// A driver-reported error carries the map it was reported with, entry for entry and in the order
/// the driver inserted them.
#[test]
fn a_driver_error_carries_its_map_in_insertion_order() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  let plain = executor.poll_resolve(&mut space).expect("`plain`").id();
  // Not alphabetical, so a read-back that sorted would be caught.
  let mut map = Extensions::new(executor.limits());
  for key in ["zeta", "alpha", "mid"] {
    map.insert(key, Value::Text).expect("under the ceilings");
  }
  executor
    .handle_field_error_with(plain, "the resolver said no", map)
    .expect("a live id, and a map built under this executor's own ceilings");

  let response = executor.poll_response().expect("nothing is outstanding");
  let error = response.errors().next().expect("the one error");
  assert_eq!(error.kind(), Kind::Resolver);
  assert_eq!(error.to_string(), "the resolver said no");
  let carried = error.extensions().expect("the driver attached a map");
  let keys: std::vec::Vec<&str> = carried.iter().map(|(key, _)| key).collect();
  assert_eq!(keys, ["zeta", "alpha", "mid"]);
}

/// An empty map is a present entry and a report without one is an absent entry, on one response —
/// the two answers draft §7.1.6 tells apart, side by side.
#[test]
fn an_empty_map_is_present_and_a_plain_report_carries_none() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain nest { text } }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");

  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    if request.name() == "plain" {
      executor
        .handle_field_error_with(id, "with an empty map", Extensions::new(executor.limits()))
        .expect("an empty map is under every ceiling");
    } else if request.name() == "text" {
      executor.handle_field_error(id, "with no map");
    } else {
      executor.handle_resolved(&mut space, id, Value::Obj);
    }
  }

  let response = executor.poll_response().expect("nothing is outstanding");
  let errors: std::vec::Vec<_> = response.errors().collect();
  assert_eq!(errors.len(), 2, "both fields failed");
  assert!(
    errors[0].extensions().is_some_and(Extensions::is_empty),
    "an empty map is `Some` holding nothing, which a serialiser writes as `{{}}`"
  );
  assert!(
    errors[1].extensions().is_none(),
    "`handle_field_error` attaches nothing, which is an absent entry and not an empty one"
  );
}

/// A map over *this* executor's ceilings comes back whole, and the error it came with is recorded
/// without it.
///
/// One operation per ceiling, and each map is built under the defaults — which is what "built under
/// other `Limits`" means: the map's own ceilings admitted every entry this executor refuses.
#[test]
fn a_map_over_this_executors_ceilings_comes_back_and_the_error_is_still_recorded() {
  let strict = Limits::default()
    .with_max_extension_entries(NonZeroU32::new(2).expect("not zero"))
    .with_max_extension_key_bytes(NonZeroU32::new(8).expect("not zero"));
  let mut entries = Extensions::new(&Limits::default());
  for key in ["a", "b", "c"] {
    entries
      .insert(key, Value::Text)
      .expect("under the defaults");
  }
  let bytes = one_entry(&Limits::default(), "thirteen-byte");

  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain }");
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, strict);
  for (ceiling, map, len) in [("entries", entries, 3), ("key bytes", bytes, 1)] {
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation resolves");
    let plain = executor.poll_resolve(&mut space).expect("`plain`").id();
    let Err(UnattachedExtensions::TooLarge(back)) =
      executor.handle_field_error_with(plain, "no", map)
    else {
      panic!("a map over this executor's {ceiling} ceiling was not refused as `TooLarge`");
    };
    assert_eq!(
      back.len(),
      len,
      "the map over the {ceiling} ceiling came back whole"
    );
    assert!(
      executor.split_ref().1.error_extensions.is_empty(),
      "a map refused over the {ceiling} ceiling was retained anyway"
    );

    let response = executor
      .poll_response()
      .expect("the error ended the field, so nothing is outstanding");
    let error = response
      .errors()
      .next()
      .expect("the error is recorded although its map was not");
    assert_eq!(error.kind(), Kind::Resolver);
    assert_eq!(error.to_string(), "no");
    assert!(
      error.extensions().is_none(),
      "the error over the {ceiling} ceiling carries no map"
    );
  }
}

/// A stale id records nothing and hands the map back, for each of the three ways an id goes stale.
#[test]
fn a_stale_id_records_nothing_and_hands_the_map_back() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ nest { must text } }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let nest = executor.poll_resolve(&mut space).expect("`nest`").id();
  executor.handle_resolved(&mut space, nest, Value::Obj);
  let must = executor.poll_resolve(&mut space).expect("`must`").id();
  let text = executor.poll_resolve(&mut space).expect("`text`").id();

  // `must` is `String!`, so its error nulls `nest` and abandons `text`.
  executor
    .handle_field_error_with(must, "no", one_entry(executor.limits(), "first"))
    .expect("a live id");

  // A position draft §6.4.4 has discarded, whose request was abandoned.
  refused_as_stale(&mut executor, text, "abandoned");
  // An id already answered.
  refused_as_stale(&mut executor, must, "answered");
  assert_eq!(
    executor.split_ref().1.errors.len(),
    1,
    "a stale answer recorded an error"
  );
  assert_eq!(
    executor.split_ref().1.error_extensions.len(),
    1,
    "a stale answer attached a map"
  );

  // An id from the operation before.
  let _ = executor.poll_response().expect("nothing is outstanding");
  executor
    .start(&mut space, None, Value::Obj)
    .expect("a second operation resolves");
  refused_as_stale(&mut executor, nest, "earlier");
  assert!(
    executor.split_ref().1.errors.is_empty(),
    "an earlier operation's id recorded an error"
  );
  assert!(
    executor.split_ref().1.error_extensions.is_empty(),
    "an earlier operation's id attached a map"
  );
}

/// Draft §6.4.4 nulls past the failed field, and the error and its map both survive it: the map
/// rides with the error, not with the position.
#[test]
fn a_propagated_null_keeps_the_error_and_its_map() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ nest { must } }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let nest = executor.poll_resolve(&mut space).expect("`nest`").id();
  executor.handle_resolved(&mut space, nest, Value::Obj);
  let must = executor.poll_resolve(&mut space).expect("`must`").id();
  executor
    .handle_field_error_with(must, "no", one_entry(executor.limits(), "code"))
    .expect("a live id");

  let response = executor.poll_response().expect("nothing is outstanding");
  let Node::Object(mut fields) = response.data() else {
    panic!("the root is an object")
  };
  let (key, value) = fields.next().expect("`nest`");
  assert_eq!(key.to_string(), "nest");
  assert!(
    matches!(value, Node::Null),
    "`must` is `String!`, so its error nulls `nest`"
  );
  let error = response.errors().next().expect("the one error");
  assert_eq!(
    error.path().to_string(),
    "nest.must",
    "the path is the field that raised the error, not the position it nulled"
  );
  assert!(
    error.extensions().and_then(|map| map.get("code")).is_some(),
    "the map is the error's, so the null above it does not take it"
  );
}

/// A map whose error's position is discarded *afterwards* is kept with its row, and holds no driver
/// value once the next `start` has run.
///
/// `text` fails first and is nullable, so its map attaches to a row whose position is still in the
/// tree; `must` fails second and is `String!`, so draft §6.4.4 then discards `nest` and `text`'s
/// position with it. The row survives that, which is what keeps the map readable — and what makes
/// the next `start` the only thing left that can release it.
#[test]
fn a_map_on_a_discarded_positions_error_holds_nothing_after_the_next_start() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ nest { text must } }");
  let tree = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let maps = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let mut space = Counting {
    mint: std::rc::Rc::clone(&tree),
    variables: std::vec::Vec::new(),
  };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Tracked::new(&tree, Value::Obj))
    .expect("the operation resolves");
  let nest = executor.poll_resolve(&mut space).expect("`nest`").id();
  executor.handle_resolved(&mut space, nest, Tracked::new(&tree, Value::Obj));
  let text = executor.poll_resolve(&mut space).expect("`text`").id();
  let must = executor.poll_resolve(&mut space).expect("`must`").id();

  let mut map = Extensions::new(executor.limits());
  map
    .insert("trace", Tracked::new(&maps, Value::Text))
    .expect("under the ceilings");
  executor
    .handle_field_error_with(text, "no text", map)
    .expect("a live id");
  executor.handle_field_error(must, "no must");
  assert_eq!(
    maps.get(),
    1,
    "the map outlived its position, because the row that names it did"
  );

  {
    let response = executor.poll_response().expect("nothing is outstanding");
    let errors: std::vec::Vec<_> = response.errors().collect();
    assert_eq!(errors.len(), 2, "both fields failed");
    assert!(
      errors[0]
        .extensions()
        .and_then(|carried| carried.get("trace"))
        .is_some(),
      "`text`'s error still reads its map after `nest` was discarded over it"
    );
    assert!(
      errors[1].extensions().is_none(),
      "`must` was reported without one"
    );
  }

  let mut space = Counting {
    mint: std::rc::Rc::clone(&tree),
    variables: std::vec::Vec::new(),
  };
  executor
    .start(&mut space, None, Tracked::new(&tree, Value::Obj))
    .expect("a second operation resolves");
  assert_eq!(
    maps.get(),
    0,
    "the next `start` released the map along with the row that named it"
  );
}

/// A map grown under laxer ceilings and emptied with `remove` is accepted with a field error, with
/// its allocations re-derived: the per-error door's twin of the `set_extensions` cases above.
///
/// Nothing it reports is over a ceiling this executor reads, so the call accepts; what it holds is
/// room for every entry it ever had, and what the call must not do is keep that.
///
/// It used to build the map under this executor's *own* ceilings and count on `Vec`'s doubling to
/// leave eight slots under a ceiling of five. The map keeps its own high-water mark now, and a
/// map's own entry ceiling bounds that mark by construction, so a map built under this executor's
/// ceilings already holds no more than a constant multiple of them and is kept as it is. A laxer
/// `Limits` is the one way left to arrive holding more, so it is the fixture.
#[test]
fn a_map_emptied_under_laxer_ceilings_is_re_derived_on_the_error_path() {
  /// This executor's own entry ceiling.
  const CEILING: u32 = 5;
  /// What the lax map is grown to before it is emptied: four times the ceiling.
  const GROWN: u32 = 4 * CEILING;

  let own =
    Limits::default().with_max_extension_entries(NonZeroU32::new(CEILING).expect("not zero"));
  let lax = Limits::default().with_max_extension_entries(NonZeroU32::new(GROWN).expect("not zero"));
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain }");
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, own);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let plain = executor.poll_resolve(&mut space).expect("`plain`").id();

  let mut map = Extensions::new(&lax);
  for index in 0..GROWN {
    map
      .insert(&std::format!("k{index}"), Value::Text)
      .expect("up to the lax ceiling");
  }
  for index in 0..GROWN {
    map
      .remove(&std::format!("k{index}"))
      .expect("every key was inserted");
  }
  assert!(map.is_empty(), "emptied by every count the ceilings read");
  assert!(
    map.capacity() > CEILING as usize,
    "the map has to hold room past this executor's ceiling or this case proves nothing: it held \
     {} entries",
    map.capacity()
  );
  executor
    .handle_field_error_with(plain, "no", map)
    .expect("nothing the map reports is over a ceiling");

  let retained = executor.split_ref().1.error_extensions[0].capacity();
  assert!(
    retained as u64 <= u64::from(CEILING),
    "the executor is holding room for {retained} entries for one empty map under a ceiling of \
     {CEILING}"
  );
  let response = executor.poll_response().expect("nothing is outstanding");
  let error = response.errors().next().expect("the one error");
  assert!(
    error.extensions().is_some_and(Extensions::is_empty),
    "accepted, as the present empty map it is"
  );
}

/// A map reported with a message the arena refuses is kept: the text and the map answer to
/// different ceilings, and only the text's refused.
#[test]
fn a_map_reported_with_an_unstorable_message_is_kept() {
  let tight = Limits::default().with_max_interned_bytes(NonZeroU32::new(16).expect("not zero"));
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain }");
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, tight);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let plain = executor.poll_resolve(&mut space).expect("`plain`").id();
  executor
    .handle_field_error_with(plain, UNSTORABLE, one_entry(executor.limits(), "code"))
    .expect("the map is under its ceilings, whatever became of the text");

  let response = executor.poll_response().expect("nothing is outstanding");
  let error = response.errors().next().expect("the one error");
  assert_eq!(error.kind(), Kind::Resolver, "still the driver's error");
  assert!(
    error.to_string().contains("was not recorded"),
    "the message was refused, which is the case under test: {error}"
  );
  assert!(
    error.extensions().and_then(|map| map.get("code")).is_some(),
    "the map was kept although the message was not"
  );
}

/// An error the executor raises carries no map, even recorded after one that does.
///
/// The order is the point: a row that took "the latest map" instead of its own index would read
/// `plain`'s map back from `bulk`'s error.
#[test]
fn an_error_the_executor_raises_carries_no_map() {
  let (schema, document) = compile_against(ERROR_MAP_SDL, "{ plain bulk }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation resolves");
  let plain = executor.poll_resolve(&mut space).expect("`plain`").id();
  executor
    .handle_field_error_with(plain, "no", one_entry(executor.limits(), "code"))
    .expect("a live id");
  let bulk = executor.poll_resolve(&mut space).expect("`bulk`").id();
  // A list position answered with a value that is not a collection: draft §6.4.3 step 3, raised by
  // the executor.
  executor.handle_resolved(&mut space, bulk, Value::Text);

  let response = executor.poll_response().expect("nothing is outstanding");
  let errors: std::vec::Vec<_> = response.errors().collect();
  assert_eq!(errors.len(), 2, "both fields failed");
  assert_eq!(errors[0].kind(), Kind::Resolver);
  assert!(errors[0].extensions().is_some(), "`plain` carries its map");
  assert_eq!(errors[1].kind(), Kind::NotAList);
  assert!(
    errors[1].extensions().is_none(),
    "an executor-raised error carries no map, whatever was attached before it"
  );
}

// ---------------------------------------------------------------------------------------
// draft §6.2.3 Subscription, and draft §7.1.2 Response Stream
// ---------------------------------------------------------------------------------------

const SUB_SDL: &str = r#"
type Query {
  a: String
}
type Subscription {
  newMessage(roomId: ID!): Message
  other: String
}
type Message {
  sender: String
  text: String
}
"#;

/// The chat subscription draft §6.2.3 itself uses as its example, with a literal argument.
const SUB_QUERY: &str = r#"subscription NewMessages { newMessage(roomId: "123") { sender text } }"#;

/// A subscription whose event can be made as large as the ceilings admit, for the retained-buffer
/// census.
///
/// A list under the source field is what lets a *driver* quantity drive the response size, which is
/// the only way to reach the position and metadata ceilings from an event; `feed`'s two arguments
/// are the schema's widest list and therefore the bound on `scratch_args`.
const CENSUS_SDL: &str = r#"
type Query {
  a: String
}
type Subscription {
  feed(topic: ID!, since: String): Cell
}
type Cell {
  rows: [Row]
}
type Row {
  text: String
  other: String
}
"#;

/// Two fragments, so draft §6.3's `visitedFragments` and the fragment index are populated rather
/// than left at zero — a census row that is always empty checks nothing.
const CENSUS_QUERY: &str = r#"
subscription Feed { feed(topic: "t") { rows { ...Body } } }
fragment Body on Row { text ...Tail }
fragment Tail on Row { other }
"#;

/// One field with arguments, aliased enough times that a buffer accumulating across candidates
/// leaves the schema's widest argument list behind.
///
/// Twelve rather than three, because a `Vec`'s first allocation is four elements: a bound of two
/// and an accumulation of three are the same capacity, so a smaller fixture would go green under
/// the very fault this is for.
const ARGUMENTS_SDL: &str = r#"
type Query {
  a: String
}
type Subscription {
  feed(topic: ID!, since: String): Cell
}
type Cell {
  bad(pad: String, must: String!): String
}
"#;

/// Every alias supplies `must` from a variable [`Space`] does not answer, so draft §6.4.1 step 5.f
/// raises **after** `pad` has been pushed — which is the one shape that leaves anything behind.
const ARGUMENTS_QUERY: &str = r#"
subscription Feed($missing: String!) {
  feed(topic: "t", since: "s") {
    f1: bad(pad: "p", must: $missing)
    f2: bad(pad: "p", must: $missing)
    f3: bad(pad: "p", must: $missing)
    f4: bad(pad: "p", must: $missing)
    f5: bad(pad: "p", must: $missing)
    f6: bad(pad: "p", must: $missing)
    f7: bad(pad: "p", must: $missing)
    f8: bad(pad: "p", must: $missing)
    f9: bad(pad: "p", must: $missing)
    f10: bad(pad: "p", must: $missing)
    f11: bad(pad: "p", must: $missing)
    f12: bad(pad: "p", must: $missing)
  }
}
"#;

/// Runs one draft §6.2.3.2 event to its execution result, answering every field, and returns what
/// the event charged against the four cumulative ceilings.
fn drive_event(executor: &mut Executor<'_, &str, Space>, space: &mut Space) -> super::Charges {
  executor
    .handle_source_event(space, Value::Obj)
    .expect("the stream is open and the previous result was taken");
  while let Some(request) = executor.poll_resolve(space) {
    let id = request.id();
    executor.handle_resolved(space, id, Value::Text);
  }
  // Read before the response is taken, because a `Response` borrows the executor.
  let charges = executor.charges();
  let response = executor
    .poll_response()
    .expect("every field of the event was answered");
  assert_eq!(response.error_count(), 0, "the event resolved cleanly");
  charges
}

/// Draft §6.2.3.1 leaves the machine holding a source field and no execution.
#[test]
fn creating_a_source_event_stream_begins_no_execution() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");

  assert_eq!(executor.response_stream(), Some(ResponseStream::Creating));
  let source = executor.source_field().expect("§6.2.3.1 chose a field");
  assert_eq!(source.name(), "newMessage");
  assert_eq!(source.parent_type(), "Subscription");
  assert_eq!(source.arguments().len(), 1);
  assert_eq!(source.arguments()[0].name(), "roomId");

  // §6.2.3.1 runs `CollectFields` and `CoerceArgumentValues` and stops. Nothing is resolvable and
  // nothing is deliverable, because the first execution belongs to the first *event*.
  assert!(executor.poll_resolve(&mut space).is_none());
  assert!(executor.poll_response().is_none());
}

/// A no-op call in while draft §6.2.3.1 is still running does not empty the source field's
/// arguments.
///
/// **The fault this names is a silent wrong answer, not a leak.** Those arguments are step 8's,
/// coerced by `start` and lent by `source_field` for as long as the stream is `Creating`; every
/// entry point opens with `on_entry`, and `on_entry`'s ordinary job is to retire the arguments of
/// the request the *previous* call was answering. In `Creating` there is no such request, so an
/// unconditional retirement would empty `scratch_args` on the way through any of six calls that
/// otherwise do nothing at all — and `source_field` would then hand the driver a source field with
/// **no arguments**, indistinguishable from a field that has none. The driver would call
/// `ResolveFieldEventStream` for the wrong room.
///
/// Every one of the six is driven, because the condition lives in `on_entry` rather than in any of
/// them: a repair that special-cased one call would pass a one-call test.
#[test]
fn a_call_in_while_creating_keeps_the_source_field_arguments() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");

  let stale = ReqId {
    epoch: 0,
    index: 0,
    generation: 0,
  };
  let _ = executor.poll_resolve(&mut space);
  let _ = executor.poll_response();
  let _ = executor.poll_abandoned();
  let _ = executor.take_extensions();
  let _ = executor.set_extensions(Extensions::new(executor.limits()));
  executor.handle_resolved(&mut space, stale, Value::Text);
  executor.handle_field_error(stale, "no");

  let source = executor
    .source_field()
    .expect("draft §6.2.3.1 is still running");
  assert_eq!(
    source.arguments().len(),
    1,
    "six calls that do nothing must not have retired draft §6.2.3.1 step 8's answer"
  );
  assert_eq!(source.arguments()[0].name(), "roomId");
}

/// Draft §6.2.3.2 maps each source event to one execution result, and the intake is what makes that
/// true.
///
/// **The fault: a lost execution result and a stream out of order.** Without the gate, an event
/// pushed while the previous event's result is still undelivered resets over it — the response the
/// specification requires on the stream is discarded, and nothing anywhere says so. A driver
/// pulling from a source faster than it serialises would silently drop payloads.
#[test]
fn a_source_event_is_refused_while_the_previous_result_is_undelivered() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());
  assert_eq!(executor.response_stream(), Some(ResponseStream::Streaming));

  executor
    .handle_source_event(&mut space, Value::Obj)
    .expect("the first event is taken");

  // Mid-execution: a request is outstanding.
  let message = executor.poll_resolve(&mut space).expect("newMessage").id();
  let refused = executor
    .handle_source_event(&mut space, Value::Obj)
    .expect_err("the first event's result has not been taken");
  assert!(matches!(refused, SourceEventError::Outstanding(_)));

  // Still refused once every field is answered, because "answered" is not "delivered": the result
  // exists and no one has taken it.
  executor.handle_resolved(&mut space, message, Value::Obj);
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  assert!(matches!(
    executor.handle_source_event(&mut space, Value::Obj),
    Err(SourceEventError::Outstanding(_))
  ));

  assert!(executor.poll_response().is_some());
  executor
    .handle_source_event(&mut space, Value::Obj)
    .expect("the previous result has been taken");
}

/// Every draft §6.2.3.2 event pays exactly what the first one did.
///
/// `a_second_operation_charges_what_the_first_did` over a stream, reading the same four cumulative
/// quantities, and it is the bound a subscription needs and a query does not: a stream is unbounded
/// in time, so a ceiling that accumulated across it would fail event *N* for work event 1 did —
/// which is a bound a client clears by reconnecting rather than a bound at all.
///
/// **The fault: `handle_source_event` beginning an event without resetting.** The cumulative
/// ceilings are per operation and §6.2.3.2 makes each event one whole `ExecuteRootSelectionSet`, so
/// the reset is what re-arms them; it is also what releases the previous event's driver values.
/// Three events rather than two, so that a repair which merely halved the growth still fails.
#[test]
fn each_source_event_charges_what_the_first_did() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());

  let first = drive_event(&mut executor, &mut space);
  let second = drive_event(&mut executor, &mut space);
  let third = drive_event(&mut executor, &mut space);
  assert_eq!(
    first, second,
    "the second event must charge what the first did"
  );
  assert_eq!(second, third, "and so must every event after it");
}

/// Draft §6.2.3.1 step 5's request error, over every shape that reaches it.
///
/// **The fault: taking the first collected entry instead of requiring exactly one.** That is what
/// `graphql-js` 16.11.0 does — `[...rootFields.entries()][0]` — and the draft added the check
/// precisely because it silently streams one field of a subscription that asked for two. The
/// undefined-field row is the one a count of *positions* rather than of collected entries would
/// pass: `expand` creates no slot for a field the schema does not define, so `{ nope newMessage }`
/// is one position and two entries.
#[test]
fn a_subscription_root_must_name_exactly_one_field_with_an_event_stream() {
  for (query, why) in [
    (
      "subscription { newMessage(roomId: \"1\") { sender } other }",
      "two entries",
    ),
    (
      "subscription { nope }",
      "a field the schema does not define",
    ),
    (
      "subscription { nope newMessage(roomId: \"1\") { sender } }",
      "two entries, one of which creates no position",
    ),
    (
      "subscription { __typename }",
      "draft §4.4's meta-field, which has no event stream",
    ),
  ] {
    let (schema, document) = compile_against(SUB_SDL, query);
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    assert_eq!(
      executor.start(&mut space, None, Value::Obj),
      Err(StartError::NoSourceField),
      "{why}: {query}"
    );
    assert_eq!(
      executor.response_stream(),
      None,
      "a refused `start` runs no subscription, so there is no stream to report"
    );
  }
}

/// Draft §6.2.3.1 step 8's failure is a *request* error, and refusing leaves nothing behind.
///
/// **The fault: letting §6.4.1's ordinary field error stand.** Everywhere else in draft §6 an
/// argument refusal nulls the field and lands in the response's `errors`; here there is no response
/// yet, so the same code path would produce a §7.1.1 execution result with `"data": null` where
/// §7.1.3 requires a map with **no `data` entry at all**. `graphql-js` returns `{errors: [...]}`
/// from `createSourceEventStream` for exactly this case.
#[test]
fn a_source_field_argument_error_refuses_the_subscription() {
  let (schema, document) = compile_against(
    SUB_SDL,
    "subscription ($room: ID!) { newMessage(roomId: $room) { sender } }",
  );
  // `Space::variable` supplies nothing, which is draft §6.4.1 step 5.f's `hasValue` false at a
  // non-null argument with no default.
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  assert_eq!(
    executor.start(&mut space, None, Value::Obj),
    Err(StartError::SourceFieldArguments)
  );
  assert_eq!(executor.response_stream(), None);
  assert!(
    executor.source_field().is_none(),
    "a refused §6.2.3.1 has no source field"
  );
  assert!(
    executor.poll_response().is_none(),
    "and builds no response, because §7.1.3's result has no `data` to build"
  );
}

/// Collecting the subscription's root selection set can be refused by a ceiling, and that is a
/// different refusal from a root that names the wrong number of fields.
#[test]
fn a_refused_root_collection_is_its_own_request_error() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let one = NonZeroU32::new(1).expect("one is not zero");
  // One position is the root's, so there is no room for the source field's — a ceiling refusal
  // rather than a document that names the wrong number of fields.
  let mut executor = Executor::with_limits(
    &schema,
    &document,
    Limits::default().with_max_response_slots(one),
  );
  assert_eq!(
    executor.start(&mut space, None, Value::Obj),
    Err(StartError::SourceSelectionRefused),
    "the remedy is a larger budget, not a different document"
  );
  assert_eq!(executor.response_stream(), None);
}

/// A schema with no `subscription` root refuses before anything is collected.
#[test]
fn a_schema_with_no_subscription_root_refuses() {
  let (schema, document) = compile_against("type Query { a: String }", "subscription { a }");
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  assert_eq!(
    executor.start(&mut space, None, Value::Obj),
    Err(StartError::NoSubscriptionRoot)
  );
}

/// Draft §6.2.3.2's three completions are terminal, and each is its own state.
///
/// **The fault: a completed response stream that still takes events.** §6.2.3.2 completes the
/// response stream on each of the three, and an execution result emitted afterwards is one on a
/// stream the specification says has ended. The `Cancelled`/`Completed` distinction is the second
/// half: §6.2.3.2's cancellation arm also says "Cancel {sourceStream}", which is the driver's to
/// do and which it can only know it owes by reading a state that is not `Completed`.
#[test]
fn every_completion_is_terminal_and_says_which_one_it_was() {
  // The three are named rather than passed as function pointers: a `&dyn Fn` over a method of a
  // type with two lifetime parameters is not general enough for the loop's borrow, and the `match`
  // is exhaustive over the states that end a stream anyway.
  let ends = |executor: &mut Executor<'_, &str, Space>, end: ResponseStream| match end {
    ResponseStream::Completed => executor.handle_source_complete(),
    ResponseStream::Failed => executor.handle_source_error(),
    ResponseStream::Cancelled => executor.unsubscribe(),
    ResponseStream::Creating | ResponseStream::Streaming => {
      unreachable!("the two open states are not completions")
    }
  };
  for end in [
    ResponseStream::Completed,
    ResponseStream::Failed,
    ResponseStream::Cancelled,
  ] {
    let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the subscription resolves");
    assert!(executor.handle_source_stream());
    let _ = drive_event(&mut executor, &mut space);

    assert!(ends(&mut executor, end), "{end:?} ends an open stream");
    assert_eq!(executor.response_stream(), Some(end));
    assert!(!end.is_open());
    assert!(!ends(&mut executor, end), "{end:?} does not end twice");

    let refused = executor
      .handle_source_event(&mut space, Value::Obj)
      .expect_err("the response stream has completed");
    assert!(matches!(refused, SourceEventError::NotStreaming(_)));
  }
}

/// Draft §6.2.3.3 is legal before the source stream exists, and the two live states are the only
/// ones it accepts.
#[test]
fn unsubscribing_is_legal_while_the_source_stream_is_still_being_created() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert_eq!(executor.response_stream(), Some(ResponseStream::Creating));
  assert!(executor.unsubscribe());
  assert_eq!(executor.response_stream(), Some(ResponseStream::Cancelled));
  assert!(
    executor.source_field().is_none(),
    "a cancelled §6.2.3.1 has released the field it was offering"
  );
  assert!(
    !executor.handle_source_stream(),
    "and a stream reported afterwards belongs to nothing"
  );
}

/// A field error inside an event lands in that event's execution result and the stream goes on.
///
/// §6.2.3.2's note is the whole of it: `ExecuteSubscriptionEvent` "handles all *execution error*",
/// and the only condition that completes the response stream with an error is an internal one this
/// executor cannot raise. So an event that fails is an execution result with `errors`, exactly as a
/// query's would be, and the next event is taken normally.
#[test]
fn a_field_error_in_an_event_does_not_end_the_response_stream() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());

  executor
    .handle_source_event(&mut space, Value::Obj)
    .expect("the stream is open");
  let message = executor.poll_resolve(&mut space).expect("newMessage").id();
  executor.handle_field_error(message, "the room went away");
  let response = executor.poll_response().expect("nothing is outstanding");
  assert_eq!(response.error_count(), 1);
  assert!(matches!(response.data(), Node::Object(_)));

  assert_eq!(
    executor.response_stream(),
    Some(ResponseStream::Streaming),
    "an execution error is carried by the event, not by the stream"
  );
  let clean = drive_event(&mut executor, &mut space);
  assert!(clean.slots > 0, "and the next event executes normally");
}

/// Reporting the source stream releases everything draft §6.2.3.1 was holding.
///
/// **The fault: a driver handle held for the life of the subscription.** The `initialValue` is dead
/// the moment the source stream exists — each event brings its own root — and a subscription lasts
/// as long as its client does, so waiting for the first event to release it holds a wasm handle, a
/// pooled buffer or a database cursor open across a stream that may legitimately never produce one.
#[test]
fn reporting_the_source_stream_releases_the_initial_value() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let live = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let mut space = Counting {
    mint: std::rc::Rc::clone(&live),
    variables: std::vec::Vec::new(),
  };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Tracked::new(&live, Value::Obj))
    .expect("the subscription resolves");
  assert_eq!(
    live.get(),
    1,
    "draft §6.2.3.1's `initialValue` is held while the source field is offered"
  );

  assert!(executor.handle_source_stream());
  assert_eq!(
    live.get(),
    0,
    "and released the instant the source stream exists"
  );
}

/// A source stream that ends while an event's result is undelivered still emits that result.
/// An ending reported mid-event is a state the terminator cannot skip past.
///
/// **The fault: draft §6.2.3.2's one-result-per-event mapping, broken by the ordinary behaviour of
/// a push source.** A source that emits its final value and completes back to back reaches the
/// terminator with an event accepted and its execution result untaken, and the shipped draft
/// `reset` over it — data, errors, the §7.1.7 map and both execution flags — so `poll_response`
/// could never emit the result the specification requires. The ordering was a sentence in a
/// comment claiming the compiler enforced it; the borrow it appealed to never exists for a driver
/// that simply does not call `poll_response`.
///
/// So this drives the states the repair adds rather than only the result: the ending refuses to
/// happen twice, the intake still refuses, the event is still *running* enough to accept a §7.1.7
/// map, and the recorded ending arrives exactly when the result is taken. Both §6.2.3.2 arms,
/// because they are two bodies and a repair to one is not a repair to the other.
#[test]
fn an_ending_reported_mid_event_still_emits_that_events_result() {
  for end in [ResponseStream::Completed, ResponseStream::Failed] {
    let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the subscription resolves");
    assert!(executor.handle_source_stream());

    executor
      .handle_source_event(&mut space, Value::Obj)
      .expect("the stream is open");
    while let Some(request) = executor.poll_resolve(&mut space) {
      let id = request.id();
      executor.handle_resolved(&mut space, id, Value::Text);
    }

    let ended = match end {
      ResponseStream::Completed => executor.handle_source_complete(),
      _ => executor.handle_source_error(),
    };
    assert!(ended, "{end:?} ends an open stream");
    assert_eq!(
      executor.response_stream(),
      Some(ResponseStream::Streaming),
      "a stream that still owes an execution result has not completed"
    );
    assert!(
      !executor.handle_source_complete() && !executor.handle_source_error(),
      "and the ending does not happen twice"
    );
    // `NotStreaming` and not `Outstanding`, and the difference is the driver's remedy: the source
    // has ended, so no retry of this event can ever succeed and the thing to do is take the last
    // result. It is the one case where the refusal says "not streaming" while the stream reads
    // `Streaming`, and `SourceEventError::NotStreaming` records why the two agree.
    assert!(matches!(
      executor.handle_source_event(&mut space, Value::Obj),
      Err(SourceEventError::NotStreaming(_))
    ));

    // The event is still Running, which is what makes it able to owe a result at all — so draft
    // §7.1.7's setter still accepts, and the map reaches the response the ending was queued behind.
    let mut extensions = Extensions::new(executor.limits());
    extensions
      .insert("seq", Value::Text)
      .expect("well under the ceiling");
    executor
      .set_extensions(extensions)
      .expect("the event is running and its result is not delivered");

    {
      let response = executor
        .poll_response()
        .expect("the accepted event owes an execution result");
      assert!(matches!(response.data(), Node::Object(_)));
      assert!(response.extensions().is_some());
    }
    assert_eq!(
      executor.response_stream(),
      Some(end),
      "and taking it is the transition into the ending that was recorded"
    );
    assert!(matches!(
      executor.handle_source_event(&mut space, Value::Obj),
      Err(SourceEventError::NotStreaming(_))
    ));
  }
}

/// `start` over an open response stream refuses rather than orphaning the driver's source stream.
///
/// **The fault: one leaked pub-sub subscription, cursor or task per restart, with no observable.**
/// `start` reset before it looked at the phase, so an open `Streaming` was replaced without ever
/// passing through `Cancelled` — and `Cancelled` read off `response_stream()` is the only channel
/// draft §6.2.3.3's driver-side obligation travels on. The refusal is inert on purpose: the phase,
/// the event and the obligation are all exactly where they were, and `unsubscribe` is the way
/// through.
#[test]
fn a_start_refuses_while_a_response_stream_is_open() {
  let query = "query Plain { a } subscription NewMessages { newMessage(roomId: \"1\") { sender } }";
  let (schema, document) = compile_against(SUB_SDL, query);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, Some("NewMessages"), Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());
  executor
    .handle_source_event(&mut space, Value::Obj)
    .expect("the stream is open");

  let refused = executor
    .start(&mut space, Some("Plain"), Value::Obj)
    .expect_err("a live source stream would be orphaned");
  assert_eq!(refused, StartError::ResponseStreamOpen);
  assert_eq!(
    executor.response_stream(),
    Some(ResponseStream::Streaming),
    "the refusal changes nothing"
  );
  assert!(executor.unsubscribe());
  assert_eq!(executor.response_stream(), Some(ResponseStream::Cancelled));
  executor
    .start(&mut space, Some("Plain"), Value::Obj)
    .expect("the obligation was published and the query starts");

  // `Creating` is open too, and it is the leg a narrower repair would miss: the driver may already
  // have called its resolver and be holding the stream it has not reported yet, which is exactly
  // the window in which nothing else knows the stream exists.
  executor
    .start(&mut space, Some("NewMessages"), Value::Obj)
    .expect("the subscription resolves");
  assert_eq!(executor.response_stream(), Some(ResponseStream::Creating));
  assert_eq!(
    executor.start(&mut space, Some("Plain"), Value::Obj),
    Err(StartError::ResponseStreamOpen)
  );
  assert!(
    executor.source_field().is_some(),
    "and draft §6.2.3.1 is exactly where it was, arguments included"
  );
}

/// Draft §6.4.1's coerced arguments never hold more than one field's declared arguments.
///
/// **The bound the census names for `scratch_args`, at the mechanism that produces it.** No
/// [`Limits`] ceiling charges `coerce_arguments`; what bounds the buffer is that the function
/// *clears* and then pushes at most one entry per argument the schema declares on the one field it
/// is coercing, so the peak is the schema's widest argument list and nothing a request sends moves
/// it.
///
/// One `poll_resolve` call is where that could go wrong, and it is the only place: the loop walks
/// past every candidate draft §6.4.1 refuses, so without the clear each refusal's already-checked
/// arguments would stay and the buffer would grow with the *document's* field count instead. The
/// census gate cannot see it — its document has one field with arguments, which is one push either
/// way — and a bound with no gate at its own mechanism is a sentence.
#[test]
fn coerced_arguments_never_outgrow_one_fields_declared_arguments() {
  /// `feed` and `bad` both declare two, which is the whole schema's widest.
  const WIDEST: usize = 2;

  let (schema, document) = compile_against(ARGUMENTS_SDL, ARGUMENTS_QUERY);
  let mut space = Space;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());
  executor
    .handle_source_event(&mut space, Value::Obj)
    .expect("the stream is open");

  let feed = executor.poll_resolve(&mut space).expect("feed").id();
  executor.handle_resolved(&mut space, feed, Value::Obj);
  assert!(
    executor.poll_resolve(&mut space).is_none(),
    "every alias refuses coercion, so one call walks all twelve"
  );
  let response = executor.poll_response().expect("nothing is outstanding");
  assert_eq!(
    response.error_count(),
    12,
    "one draft §6.4.1 refusal per alias, which is what put the twelve candidates in one call"
  );

  let held = executor.split_ref().1.scratch_args.capacity();
  assert!(
    held <= 2 * WIDEST.max(4),
    "`scratch_args` is holding {held} after twelve refused coercions, against a schema whose \
     widest argument list is {WIDEST} — so it is accumulating across candidates rather than \
     clearing at each one, and its only bound is gone"
  );
}

/// A subscription that never ends retains no buffer that grows with it.
///
/// **The fault this names is one a charge model structurally cannot see.**
/// `each_source_event_charges_what_the_first_did` reads what an event *spent* — and `reset` puts
/// every spend back to zero while deliberately shrinking nothing, so a buffer that kept growing
/// would leave those four quantities identical event after event. A subscription is unbounded in
/// time, so "what is still allocated" is the question that decides whether this phase is safe, and
/// `Retained` is the only thing that asks it.
///
/// Two halves, and neither is sufficient. **Bounded**: every buffer is inside a quantity the client
/// cannot move — a [`Limits`] ceiling for all but three, and for those three the document's or the
/// schema's own size, which is the row `scratch_args` needed and did not have. **Not growing**: the
/// whole census is identical at event 2 and event 20, over events that deliberately vary, so a
/// buffer creeping upward by a constant per event fails here even though every ceiling still admits
/// it.
///
/// The `2 *` in the bounds is a `Vec`'s doubling and nothing else: a push past capacity reserves
/// twice what is there, so a length bound bounds the capacity within a constant factor. A constant
/// factor is what "bounded" means here; a *client* factor is what it must not be.
#[test]
fn no_buffer_a_subscription_retains_grows_with_the_stream() {
  const SLOTS: u32 = 48;
  const METADATA: u32 = 64;
  const IN_FLIGHT: u32 = 8;
  const INTERNED: u32 = 512;
  const VISITS: u32 = 4_096;
  /// Fragment definitions in `CENSUS_QUERY`, which is what `visited` and the index are sized by.
  const FRAGMENTS: usize = 2;
  /// The widest argument list the schema declares on any one field, which is what bounds
  /// `scratch_args` — no ceiling does.
  const SCHEMA_ARGUMENTS: usize = 2;

  let limits = Limits::default()
    .with_max_in_flight(NonZeroU32::new(IN_FLIGHT).expect("not zero"))
    .with_max_response_slots(NonZeroU32::new(SLOTS).expect("not zero"))
    .with_max_response_metadata(NonZeroU32::new(METADATA).expect("not zero"))
    .with_max_interned_bytes(NonZeroU32::new(INTERNED).expect("not zero"))
    .with_max_selection_visits(NonZeroU32::new(VISITS).expect("not zero"));
  let (schema, document) = compile_against(CENSUS_SDL, CENSUS_QUERY);
  let mut space = Space;
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());

  // Event 1 is the one that reaches every peak: its list is long enough to be refused by the
  // position ceiling, which is the largest response this executor can be made to build.
  let mut settled = None;
  for event in 0..20u32 {
    let rows = if event == 0 { usize::from(u8::MAX) } else { 1 };
    executor
      .handle_source_event(&mut space, Value::Obj)
      .expect("the stream is open and the last result was taken");
    while let Some(request) = executor.poll_resolve(&mut space) {
      let id = request.id();
      // Every event that reaches a row fails its `other` with a draft §7.1.6 map, so the side
      // table those maps live in has a growth site for its row below to bound — a census row that
      // is always empty checks nothing.
      if request.name() == "other" {
        let mut map = Extensions::new(executor.limits());
        map
          .insert("code", Value::Text)
          .expect("one entry is under the ceiling");
        executor
          .handle_field_error_with(id, "e", map)
          .expect("a live id, and a map built under this executor's own ceilings");
        continue;
      }
      let value = match request.name() {
        "rows" => Value::List(rows),
        "feed" => Value::Obj,
        _ => Value::Text,
      };
      executor.handle_resolved(&mut space, id, value);
    }
    while executor.poll_abandoned().is_some() {}
    assert!(executor.poll_response().is_some(), "event {event} resolved");
    if event == 1 {
      settled = Some(executor.retained());
    }
  }
  let settled = settled.expect("event 1 ran");
  assert_eq!(
    settled,
    executor.retained(),
    "eighteen more events, and not one buffer moved"
  );

  // And every one of them is inside something the client cannot choose. The comment on each row is
  // the bound's source, which is the half a number alone does not carry.
  let held = executor.retained();
  let ceiling = |bound: u64| -> u64 { 2 * bound.max(4) };
  for (what, capacity, bound) in [
    // `push_child`, the sole creator of a position, charged against the position ceiling.
    ("slots", held.slots, u64::from(SLOTS)),
    // One per position, pushed on the same line.
    ("meta", held.meta, u64::from(SLOTS)),
    // `expand`'s commit, charged against the metadata ceiling.
    ("merged", held.merged, u64::from(METADATA)),
    // `expand` and `fail_at`, both charged against the metadata ceiling.
    ("locations", held.locations, u64::from(METADATA)),
    // `Interner::insert`, refused past the arena ceiling. A name is at least one byte, so entries
    // cannot outrun bytes.
    (
      "interner entries",
      held.interner.entries,
      u64::from(INTERNED),
    ),
    ("interner bytes", held.interner.bytes, u64::from(INTERNED)),
    // `fail`/`fail_at`, derived: at most one row per position.
    ("errors", held.errors, u64::from(SLOTS)),
    // `handle_field_error_with`, derived: at most one map per error row, so one per position.
    ("error_extensions", held.error_extensions, u64::from(SLOTS)),
    // `poll_resolve`, which withholds at the in-flight ceiling.
    ("inflight", held.inflight, u64::from(IN_FLIGHT)),
    // The walk's staging buffer, charged against the metadata ceiling before each push.
    ("scratch.fields", held.scratch.fields, u64::from(METADATA)),
    // One per distinct response key, so at most one per staged field.
    ("scratch.groups", held.scratch.groups, u64::from(METADATA)),
    // Sparse over interner ids, and an id is only minted by an insertion the arena admitted.
    ("scratch.keys", held.scratch.keys, u64::from(INTERNED)),
    // Draft §6.3's `visitedFragments`: a bitset word per 64 fragment ordinals, and the ordinals
    // set. **The document's size, not a ceiling** — every ordinal comes from the fragment index.
    ("scratch.visited words", held.scratch.visited.words, 1),
    (
      "scratch.visited seen",
      held.scratch.visited.ordinals,
      FRAGMENTS as u64,
    ),
    // One frame per fragment spread or inline fragment, each charged a visit before it is taken.
    ("scratch.stack", held.scratch.stack, u64::from(VISITS)),
    // The sub-selection sets of one merged group, which is a slice of `merged`.
    ("scratch_sets", held.scratch_sets, u64::from(METADATA)),
    // **The one buffer no ceiling bounds.** `coerce_arguments` clears and then pushes at most one
    // entry per argument the *schema* declares on the one field being coerced, so the peak is the
    // schema's widest argument list — a deployment constant, like `MAX_WRAPPERS`.
    ("scratch_args", held.scratch_args, SCHEMA_ARGUMENTS as u64),
    // Draft §6.4.1's per-entry prefix high-water: one `u32` per *written* entry the scan admitted,
    // and an admission is one unit taken against the visit ceiling before the push. Cleared with
    // `scratch_args`, so its peak is one field's written list.
    ("arg_prefix", held.arg_prefix, u64::from(VISITS)),
    // The fragment index, kept across every reset on purpose. **The document's size**, and its
    // pass is charged: `defs` and `chain` are one entry per fragment and `heads` is a power-of-two
    // bucket table at a load factor of a half.
    ("fragments", held.fragments, 4 * FRAGMENTS as u64),
  ] {
    assert!(
      capacity as u64 <= ceiling(bound),
      "`{what}` is holding {capacity} against a bound of {bound}, which nothing a client sends can \
       move — so either the bound is wrong or the buffer has escaped it"
    );
  }
}

/// Draft §6.2.3.3 releases the event's values too, which is what §6.2.3.3 calls the point of it.
#[test]
fn unsubscribing_releases_the_events_values() {
  let (schema, document) = compile_against(SUB_SDL, SUB_QUERY);
  let live = std::rc::Rc::new(core::cell::Cell::new(0usize));
  let mut space = Counting {
    mint: std::rc::Rc::clone(&live),
    variables: std::vec::Vec::new(),
  };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Tracked::new(&live, Value::Obj))
    .expect("the subscription resolves");
  assert!(executor.handle_source_stream());

  executor
    .handle_source_event(&mut space, Tracked::new(&live, Value::Obj))
    .expect("the stream is open");
  let message = executor.poll_resolve(&mut space).expect("newMessage").id();
  executor.handle_resolved(&mut space, message, Tracked::new(&live, Value::Obj));
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Tracked::new(&live, Value::Text));
  }
  assert!(
    executor.poll_response().is_some(),
    "the event produced a result"
  );
  assert!(live.get() > 0, "whose leaves the executor is holding");

  assert!(executor.unsubscribe());
  assert_eq!(
    live.get(),
    0,
    "draft §6.2.3.3 is where the subscription's resources are cleaned up"
  );
}

/// The poison amount is refused, so the public maximum does not restore an unbounded byte pass.
///
/// # Arithmetic, because the input is thirty-two gibibytes
///
/// `byte_units` is `len / 8 + 1` and saturates at [`u32::MAX`], which a length of about thirty-two
/// gibibytes reaches — and **every larger length produces the same number**, so past that point the
/// charge has stopped being a function of the length at all. `Visits::take` used to be
/// `left.checked_sub(work)` and nothing else, which is a complete bound for every charge a *count*
/// can produce and not for that one: `Limits::max_selection_visits` is a `NonZeroU32` an operator
/// may set to `u32::MAX`, `left` therefore starts at `u32::MAX`, and the saturated charge fits
/// exactly once. `Schema::sym` then hashed the whole thing on a ledger that believed it had paid.
///
/// The name is not constructible in a test, so what is pinned here is the arithmetic that decides
/// it — the shipped expression against the replacement over the same inputs, exactly as
/// `an_overflowing_charge_refuses_at_the_largest_limit_too` pins `Work::take` one crate over. This
/// is that finding, in the sibling ledger: the byte charges that made a poison necessary were added
/// to both, and the poison to one. al8n/smear#196.
///
/// This half is the *amount*, and it is target-independent: `Visits::take` takes a `u32`, so
/// [`u32::MAX`] can be handed to it on any platform whatever a length could produce there. The
/// length that produces it is a separate fixture, because not every platform has one.
///
/// **The plant.** Delete the `work == u32::MAX` arm from `Visits::take` and the first assertion
/// reads `true` — the poison accepted, and every saturated charge accepted with it.
#[test]
fn the_poison_charge_is_refused_at_the_largest_limit_too() {
  use crate::collect::Visits;

  // The largest budget `Limits::max_selection_visits` accepts, which is where the defect lived.
  let mut visits = Visits::new(u32::MAX);
  assert!(
    !visits.take(u32::MAX),
    "the poison fits `checked_sub` exactly once at this limit, and admitting it is admitting a \
     pass whose size the ledger has stopped tracking"
  );
  assert_eq!(
    visits.spent(),
    0,
    "and the refusal spends nothing: the callers that degrade rather than raise depend on a \
     refused charge leaving the budget where it was, which is where this ledger differs from \
     `Work` and must go on differing"
  );

  // One unit below the poison is an ordinary charge and is still admitted. This ledger counts
  // *down*, so the whole budget is spendable and only the poison amount is not — which is the one
  // way it differs from `Work`, whose ceiling is a total it may not rest on.
  let mut visits = Visits::new(u32::MAX);
  assert!(
    visits.take(u32::MAX - 1),
    "one unit short of the ceiling is inside it"
  );
  assert!(visits.take(1), "and the last unit is still a unit");
  assert!(!visits.take(1), "and then there is nothing left");

  // Under an ordinary ceiling nothing moves: the limit refuses exactly where it always did.
  let mut visits = Visits::new(10);
  assert!(visits.take(10));
  assert!(!visits.take(1));
  let mut visits = Visits::new(10);
  assert!(!visits.take(u32::MAX));
  assert!(visits.take(10), "and the refusal left the budget intact");
}

/// The length that produces the poison, on the targets whose `usize` can hold one.
///
/// # Why this half carries a `cfg` and the half above does not
///
/// The smallest saturating length is `(u32::MAX - 1) * 8`, about thirty-four billion bytes. A
/// 32-bit `usize` tops out at 4,294,967,295 — **eight times smaller than the shortest name that
/// could saturate** — so on that target `byte_units` cannot return [`u32::MAX`] at all, and the
/// constant naming the boundary does not fit the type that would have to hold it. The sibling
/// fixture below asserts exactly that, so this is not a portability workaround: it is two
/// platforms, each pinned against its own arithmetic.
///
/// Deriving the constant in a wider integer and narrowing at the call site was the alternative and
/// would have been worse — it manufactures a `usize` the target cannot have, and pins arithmetic
/// no 32-bit build ever performs. A vacuous claim is better stated than simulated.
/// al8n/smear#196.
#[cfg(target_pointer_width = "64")]
#[test]
fn a_saturating_length_is_refused_at_the_largest_limit_too() {
  use crate::collect::{Visits, byte_units};

  /// The smallest length whose `byte_units` saturates: `len / 8 + 1 > u32::MAX`.
  const SATURATING: usize = (u32::MAX as usize) * 8;

  assert_eq!(
    byte_units(SATURATING),
    u32::MAX,
    "the fixture is aimed at the saturation and this length no longer reaches it"
  );
  assert_eq!(
    byte_units(SATURATING * 4),
    u32::MAX,
    "and four times the name costs the same, which is the whole reason the value is poison rather \
     than a quantity"
  );

  let mut visits = Visits::new(u32::MAX);
  assert!(
    !visits.take_bytes(SATURATING),
    "a saturated byte charge fits `checked_sub` exactly once at this limit, and admitting it is \
     admitting a pass whose size the ledger has stopped tracking"
  );
  assert_eq!(visits.spent(), 0, "and it spends nothing on the way out");
}

/// On a narrower target there is no saturating length to refuse, and that is the reason for the
/// `cfg` above rather than an excuse for it.
///
/// `byte_units` divides by eight before it adds one, so the widest value it can return is
/// `usize::MAX / 8 + 1`. On a 32-bit target that is 536,870,912 — an eighth of [`u32::MAX`], and
/// two orders of magnitude below the value the poison is about. The address space is smaller than
/// the shortest name that could saturate, so the boundary is not merely untested there: it does
/// not exist. al8n/smear#196.
#[cfg(not(target_pointer_width = "64"))]
#[test]
fn a_narrower_target_has_no_saturating_length_at_all() {
  use crate::collect::byte_units;

  assert!(
    byte_units(usize::MAX) < u32::MAX,
    "the whole address space charges {} units, and the poison is {}; if these ever met, the \
     fixture above would have to run here too",
    byte_units(usize::MAX),
    u32::MAX
  );
}

/// A count charge in front of a byte pass does not pay for it: the fragment name is priced.
///
/// # The one site where the charge in front was still a count
///
/// `Table::fill` hashes every fragment name to decide its bucket, and the two charges before it
/// counted *definitions* and *fragments*. The comment on that pass defended the count on the
/// grounds that it reads every name exactly once for the executor's whole life, with no factor a
/// client can apply to it. No factor is true; it is also not the question. Draft §2.1.9 puts no
/// ceiling on a name, so one pass over one name is still a pass whose length the client chose — and
/// a **valid** document of one long fragment and the spread that selects it exhausts those two
/// counts exactly, after which `fill` hashed the whole spelling before the metered lookup behind it
/// could refuse anything.
///
/// The row below is the same document at two name lengths. Only the spelling grows, so a ledger
/// over counts reads the same number twice. al8n/smear#196.
///
/// **The plants.** Delete the `name_units` charge in `Table::charge` and the two boundaries become
/// equal, and the exhaustion case hashes its whole name on a budget that had none for it.
#[test]
fn a_fragment_names_hashing_pass_is_charged_for_its_bytes() {
  use crate::collect::byte_units;

  /// One fragment of the given name, and the spread that selects it.
  fn document(name: &str) -> std::string::String {
    std::format!("{{ ...{name} }}\nfragment {name} on Query {{ a }}\n")
  }

  let short = "F";
  let long = "F".repeat(4_000);
  let long = long.as_str();

  // Every count in front of `fill`, to the unit: draft §6.1's lookup reads both definitions
  // because no operation name is given, the root's one spread is a selection examined, the index
  // pass walks both definitions, and one fragment is pushed. At exactly this budget the counts are
  // exhausted and nothing is left for the spelling — which is the construction, and it is one unit
  // rather than a comfortable margin because a fixture that stops short of `fill` proves nothing
  // about `fill`. Verified in both directions: with the byte charge deleted this same budget hashes
  // the whole name.
  const COUNTS: u32 = 2 + 1 + 2 + 1;

  for name in [short, long] {
    let source = document(name);
    let (schema, document) = compile_against(ONE_FIELD, &source);
    let mut space = Space;
    let mut executor = Executor::with_limits(
      &schema,
      &document,
      Limits::default().with_max_selection_visits(NonZeroU32::new(COUNTS).expect("not zero")),
    );
    let _ = executor.start(&mut space, None, Value::Obj);
    let hashed = executor.fragment_name_bytes_hashed();
    assert_eq!(
      hashed,
      0,
      "a budget that covers the counts and nothing else hashed {hashed} bytes of a \
       {}-byte fragment name",
      name.len()
    );
  }

  // And the total a served request pays moves with the spelling.
  let least = |name: &str| -> u32 {
    let source = document(name);
    let (schema, parsed) = compile_against(ONE_FIELD, &source);
    let clears = |limit: u32| collected_under(&schema, &parsed, limit).is_none();
    let (mut lo, mut hi) = (1u32, 1u32 << 20);
    assert!(clears(hi), "the fixture does not clear {hi} visits");
    while lo < hi {
      let mid = lo + (hi - lo) / 2;
      if clears(mid) {
        hi = mid;
      } else {
        lo = mid + 1;
      }
    }
    assert!(clears(lo) && !clears(lo - 1), "{lo} is not a boundary");
    lo
  };
  let narrow = least(short);
  let wide = least(long);
  #[cfg(feature = "std")]
  std::println!(
    "fragment name: {narrow} visits at 1 byte, {wide} at {}",
    long.len()
  );
  assert_eq!(
    wide - narrow,
    // The name is read three times over a served request — hashed into the index, hashed again by
    // the lookup, and `memcmp`d once the bucket agrees — and only the first of those was missing.
    3 * (byte_units(long.len()) - byte_units(short.len())),
    "the whole difference between {narrow} and {wide} is the passes over the spelling, and one of \
     the three is the index pass this fixture is about"
  );
}

/// The fragment index's charge does not depend on whether this executor already built it.
///
/// # A cached table saves the walking, and must not save the verdict
///
/// `Fragments::build` re-charges the pass when the table is already there, in the same amounts and
/// the same order, precisely so that the budget's remainder is a function of the operation and
/// never of the executor's history. The byte charge had to join that. Charging it on the build path
/// alone would refuse a request on an executor's first `start` and serve the identical request on
/// its second — the table having been left behind by the first — which is the defect
/// `Names::reset` closed one crate over, arriving by a different route. A ceiling a client clears
/// by sending the request twice is not a ceiling. al8n/smear#196.
///
/// **The plant.** Drop the `name_units` re-charge from the cached branch of `Fragments::build` and
/// the second boundary falls below the first by the fragment names' own bytes.
#[test]
fn a_warm_fragment_table_charges_what_a_cold_one_charges() {
  let name = "F".repeat(2_000);
  let source = std::format!("{{ ...{name} }}\nfragment {name} on Query {{ a }}\n");
  let (schema, document) = compile_against(ONE_FIELD, &source);

  // `runs` is how many times the same executor is asked for the same operation. The first leaves
  // the table behind whenever it got far enough to build it; the second is the one that must not
  // profit from it.
  let clears = |limit: u32, runs: usize| -> bool {
    let mut space = Space;
    let mut executor = Executor::with_limits(
      &schema,
      &document,
      Limits::default().with_max_selection_visits(NonZeroU32::new(limit).expect("not zero")),
    );
    let mut served = false;
    for _ in 0..runs {
      served = executor.start(&mut space, None, Value::Obj).is_ok();
      if !served {
        continue;
      }
      while let Some(request) = executor.poll_resolve(&mut space) {
        let id = request.id();
        executor.handle_resolved(&mut space, id, Value::Text);
      }
      served = executor
        .poll_response()
        .expect("nothing is outstanding")
        .error_count()
        == 0;
    }
    served
  };

  let least = |runs: usize| -> u32 {
    let (mut lo, mut hi) = (1u32, 1u32 << 20);
    assert!(clears(hi, runs), "the fixture does not clear {hi} visits");
    while lo < hi {
      let mid = lo + (hi - lo) / 2;
      if clears(mid, runs) {
        hi = mid;
      } else {
        lo = mid + 1;
      }
    }
    assert!(
      clears(lo, runs) && !clears(lo - 1, runs),
      "{lo} is not a boundary"
    );
    lo
  };

  let cold = least(1);
  let warm = least(2);
  #[cfg(feature = "std")]
  std::println!("fragment index: {cold} visits on the first start, {warm} on the second");
  assert_eq!(
    cold, warm,
    "the same document needs {cold} visits the first time this executor is asked and {warm} the \
     second; what a cached table saves is the walking, and it must not save the verdict"
  );

  // And the table really is being reused, so the equality above is not the equality of two cold
  // runs. At a limit that serves, the first start hashes the names and the second does not.
  let mut space = Space;
  let mut executor = Executor::with_limits(
    &schema,
    &document,
    Limits::default().with_max_selection_visits(NonZeroU32::new(cold).expect("not zero")),
  );
  assert!(executor.start(&mut space, None, Value::Obj).is_ok());
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  let _ = executor.poll_response();
  let after_first = executor.fragment_name_bytes_hashed();
  assert_eq!(
    after_first,
    name.len() as u64,
    "the first start must index the one fragment, or there is no warm state to test"
  );
  assert!(executor.start(&mut space, None, Value::Obj).is_ok());
  while let Some(request) = executor.poll_resolve(&mut space) {
    let id = request.id();
    executor.handle_resolved(&mut space, id, Value::Text);
  }
  let _ = executor.poll_response();
  assert_eq!(
    executor.fragment_name_bytes_hashed(),
    after_first,
    "the second start hashed the names again, so it is not the cached path this fixture is about"
  );
}

/// A name the arena cannot hold is not charged for the copy nobody makes.
///
/// # A charge in front of a step that can decline is a bill for work that may not happen
///
/// "Charge before the work" is this branch's whole posture, and it is right for work that *will*
/// happen. `intern` took it one step too far: after a complete lookup miss it deducted the copy's
/// bytes and **then** called `insert`, whose cap and `u32` endpoints can refuse the name before
/// `push_str` runs. The callers that meet `Unstored::Arena` degrade and carry on —
/// `handle_field_error` loses the message text and keeps the error — so an unstorable
/// thirty-two-megabyte driver message under the default sixteen-megabyte arena spent about 4.2
/// million visits it never used, and short fields behind it then failed with `CollectionBudget`
/// for a copy that never happened.
///
/// Preflight, refuse, charge, then perform a step that cannot decline. al8n/smear#196.
///
/// **The plant.** Move the `fit` call back below the copy's `take_bytes` — or restore the fallible
/// `insert` and its `ok_or` — and the refused half below spends two passes over the name instead
/// of one.
#[test]
fn a_name_the_arena_refuses_is_not_charged_for_its_copy() {
  use crate::collect::{Interner, Unstored, Visits, byte_units};

  /// An arena with room for a handful of short keys and nothing like the name below.
  const CAP: u32 = 16;

  let long = "n".repeat(4_096);
  let units = byte_units(long.len());

  // Refused by the arena: one pass over the name to hash it, and no second one.
  let mut interner = Interner::new(CAP);
  let mut visits = Visits::new(u32::MAX - 1);
  let refused = interner.intern(&long, &mut visits);
  assert!(
    matches!(refused, Err(Unstored::Arena(limit)) if limit == CAP),
    "the arena is what refuses a {}-byte name under a {CAP}-byte cap",
    long.len()
  );
  assert_eq!(
    visits.spent(),
    units,
    "a refused insertion copies nothing, so it owes one pass over the name and not two"
  );

  // And the accepted half, which is what keeps the assertion above from being a statement about a
  // name nothing reads: a name the arena *does* hold pays for the hash and for the copy.
  let short = "n";
  let mut interner = Interner::new(CAP);
  let mut visits = Visits::new(u32::MAX - 1);
  interner
    .intern(short, &mut visits)
    .expect("one byte fits a sixteen-byte arena");
  assert_eq!(
    visits.spent(),
    2 * byte_units(short.len()),
    "an insertion that happens is charged for the hash and for the copy"
  );
}

/// Draft §6.4.1 step 5's scan pays for what the **request** wrote.
///
/// # The product, and which factor was free
///
/// Step 5 iterates every argument the *schema* declares and asks, for each, whether the request
/// supplied it — `written.iter().find(..)` — so the scan is `declared × written` name comparisons
/// at every position. Both factors were free. Measured before the charge: thirty-two declared,
/// thirty-two written, eight positions — 8,192 name comparisons for **zero** units, and taking
/// `written` from zero to thirty-two moved the ledger not at all.
///
/// # Why only the caller's factor is charged
///
/// `declared` is the service's own design-time number. Pricing it would refuse a caller whose
/// document is *small* because the schema is *wide*: against the shipped defaults — `2^20` response
/// slots, `2^24` selection visits, and the ~4.6 units a position already costs — one unit per
/// declared argument per position refuses a full-occupancy response at about **eleven** declared
/// arguments. That is a false refusal of a legitimate response, and it is why al8n/smear#198's
/// first round deferred this rather than patching it.
///
/// Charging `written` refuses only a caller whose document grew: the same response needs eleven
/// arguments written at *every one* of a million positions, which is tens of megabytes of request.
/// And what stays uncharged is bounded — the comparison total is now `declared × (charged units)`,
/// a schema constant times the ledger, rather than a product with a free factor in it.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that written arguments \
            are charged and declared ones are not, which is arithmetic an interpreter re-derives \
            out of the same MIR rather than a question of undefined behaviour. Its fixture is six \
            documents, the largest writing 32 arguments at each of 64 positions against 32 \
            declared. Found by the five-minute detector's measurement: over five minutes under \
            `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's \
            header carries the table. Declared in `ci/miri_scope.py`'s ignore table, which is what \
            stops this from being a coverage cut nobody chose."
)]
#[test]
fn the_written_arguments_are_charged_and_the_declared_ones_are_not() {
  fn visits(declared: usize, written: usize, positions: usize) -> u32 {
    let mut sdl = String::from("type Query { f(");
    for index in 0..declared {
      sdl.push_str(&std::format!("a{index}: String "));
    }
    sdl.push_str("): String }\n");
    let mut query = String::from("{ ");
    for position in 0..positions {
      query.push_str(&std::format!("x{position}: f("));
      for index in 0..written {
        query.push_str(&std::format!("a{index}: \"v\" "));
      }
      query.push_str(") ");
    }
    query.push('}');
    let (schema, document) = compile_against(&sdl, &query);
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation resolves");
    while let Some(request) = executor.poll_resolve(&mut space) {
      let id = request.id();
      executor.handle_resolved(&mut space, id, Value::Text);
    }
    executor.charges().visits
  }

  // Written moves the ledger, and in proportion to the positions it was written at.
  let (bare, loaded) = (visits(32, 0, 8), visits(32, 32, 8));
  let wide = visits(32, 32, 64);
  #[cfg(feature = "std")]
  println!("visits: 0 written {bare}, 32 written {loaded}, 32 written x 64 positions {wide}");
  assert!(
    loaded > bare + 200,
    "thirty-two written arguments at eight positions cost {} units",
    loaded - bare
  );
  assert!(
    wide - visits(32, 0, 64) > (loaded - bare) * 4,
    "the written charge does not scale with the positions it is written at"
  );

  // And the schema's own width does not. A caller whose document is unchanged pays the same
  // whether the field declares four arguments or thirty-two. That is the *design* rather than a
  // gap, and it is only a design because the other factor is bounded elsewhere — see
  // `the_declared_factor_is_bounded_at_the_schema_and_not_at_the_ledger`, which is the half this
  // case cannot see.
  let (narrow, broad) = (visits(4, 0, 8), visits(32, 0, 8));
  assert_eq!(
    narrow, broad,
    "the schema's declared-argument count reached the request's ledger"
  );
}

/// Draft §6.4.1's scan is `positions × declared`, and its two factors are bounded in two places.
///
/// # The hole this closes, and why the ledger could not see it
///
/// `the_written_arguments_are_charged_and_the_declared_ones_are_not` pins that a request writing
/// the same arguments pays the same whatever the schema declares, and the comment that shipped
/// beside the charge said the remainder was bounded anyway, "because the total comparison count is
/// now `declared × (charged units)`". **That product is zero when the request writes no arguments,
/// and the work is not.** A small selection beneath a large resolved list runs the declared-argument
/// loop once per element for nothing: `{ bulk { f } }` over a driver list of 4,096 elements
/// measured **20,484 units at every one** of declared = 1, 4, 16, 64, 256, 1,024 and 4,096 — one
/// ledger reading across a 106× spread in wall time, 431 µs to 45.7 ms. An exemption argued in the
/// "is it bounded" column whose evidence vanishes at an endpoint is not an exemption.
///
/// # Which of the two repairs was taken, and what decided it
///
/// Charging a unit per declared iteration puts the charge in the work's own dimension, and makes
/// the *request* pay for the *service's* design-time width: measured against the shipped defaults,
/// `2^20` positions at ~2.5 units each leaves room for about **thirteen** declared arguments before
/// a full-occupancy response is refused, and public schemas write ten-argument fields. Keeping it
/// non-refusing would mean `max_selection_visits` around `2^27` — an eightfold loosening of the
/// ceiling whose job is bounding constructed hash pile-ups — or `max_response_slots` down near
/// `2^18`. Both pay for a schema-side quantity out of a client-side budget.
///
/// So the deployment's factor is bounded where the deployment writes it, once, at schema build.
/// The request's ledger keeps its meaning exactly, and the product closes because the *other*
/// factor is metered: positions cost this same ceiling on the way in — five units per element,
/// exactly linear, the third assertion below — and `max_response_slots` refuses past `2^20` of
/// them. What would reverse the choice is a position that costs nothing: if one could be created
/// without spending a ceiling, a schema-side constant would leave `unbounded × 64` and only a
/// charge in this ledger would close it.
///
/// # The differential
///
/// The first two assertions pass at `6c06ba6` as well — they are the shape of the hole, not the
/// repair. The last two are the repair: at `6c06ba6` a field of any width builds, so a fixture that
/// performs `positions × declared` work for zero units can be written at any `declared` a test
/// cares to type. It cannot any more.
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that the units charged \
            over a 512-element list do not move with a field's declared-argument count and do move \
            with the list, which is arithmetic an interpreter re-derives out of the same MIR \
            rather than a question of undefined behaviour. Found by the five-minute detector's \
            measurement: 109.6 s under `cargo miri test` on aarch64-apple-darwin (Stacked Borrows, \
            2026-09-25). The file's header carries the table. Declared in `ci/miri_scope.py`'s \
            ignore table, which is what stops this from being a coverage cut nobody chose."
)]
#[test]
fn the_declared_factor_is_bounded_at_the_schema_and_not_at_the_ledger() {
  fn sdl(declared: usize) -> String {
    let mut sdl = String::from("type Query { bulk: [Cell] }\ntype Cell { f(");
    for index in 0..declared {
      sdl.push_str(&std::format!("a{index}: String "));
    }
    sdl.push_str("): String }\n");
    sdl
  }

  fn build(sdl: &str) -> Result<Schema, smear_compiler::schema::SchemaErrors> {
    let document = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(sdl)
    .expect("the SDL parses");
    Schema::build(&document)
  }

  /// One `{ bulk { f } }` over a driver list of `elements`, with no argument written anywhere.
  fn visits(declared: usize, elements: usize) -> u32 {
    let (schema, document) = compile_against(&sdl(declared), "{ bulk { f } }");
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation resolves");
    while let Some(request) = executor.poll_resolve(&mut space) {
      let id = request.id();
      let value = if request.name() == "bulk" {
        Value::List(elements)
      } else {
        Value::Text
      };
      executor.handle_resolved(&mut space, id, value);
    }
    executor.charges().visits
  }

  const ELEMENTS: usize = 512;
  const WIDEST: usize = MAX_FIELD_ARGUMENTS as usize;

  // The hole. Identical ledger, `ELEMENTS × WIDEST` iterations apart.
  let (one, widest) = (visits(1, ELEMENTS), visits(WIDEST, ELEMENTS));
  assert_eq!(
    one, widest,
    "a request writing no arguments is charged for the schema's width"
  );

  // And the *other* factor is metered, which is what makes a schema-side constant enough. Read
  // across three sizes rather than against zero: an empty list interns no response key for `f`, so
  // the zero point sits one unit off the line every non-empty size is on.
  let (half, doubled) = (visits(1, ELEMENTS / 2), visits(1, ELEMENTS * 2));
  assert_eq!(
    doubled - one,
    (one - half) * 2,
    "positions are not charged in proportion to their number, so bounding the declared factor \
     alone would leave `unbounded × 64`"
  );
  assert!(
    one > half,
    "positions cost this ceiling nothing at all, which is the one measurement that would make a \
     schema-side constant the wrong repair"
  );

  // The differential. The widest field a schema may declare builds; one argument more does not.
  build(&sdl(WIDEST)).expect("a field at the ceiling is a schema");
  let refused = build(&sdl(WIDEST + 1)).expect_err("a field past the ceiling is not a schema");
  assert!(
    refused.contains_kind(smear_compiler::schema::SchemaErrorKind::TooManyFieldArguments),
    "a field past `MAX_FIELD_ARGUMENTS` was refused for some other reason: {:?}",
    refused.kinds()
  );
}

// ---------------------------------------------------------------------------------------
// Owned holder parity, lends, and Send/Sync bounds
// ---------------------------------------------------------------------------------------

#[cfg(target_has_atomic = "ptr")]
mod owned_support {
  use std::{string::String, sync::Arc, vec::Vec};

  use bytes_1::Bytes;
  use smear_compiler::schema::{DefaultValue, FieldRow, Schema};
  use smear_parser::{
    graphql::{
      GraphQL, Syntactic,
      ast::{ExecutableDocument, InputValue, TypeSystemDocument},
      error::GraphqlErrors,
      syntactic::{GraphqlLexer, executable_document, type_system_document},
    },
    lexer::tokora::{Parse as _, Parser},
  };
  use tokora::{span::AsSpan, utils::IntoComponents as _};

  use crate::{
    ArgumentSource, ArgumentSourceRef, Executor, Leaf, Owned, Values, json::write_response_with,
  };

  /// Moves a value by value through a function boundary so Stacked Borrows retags aggregates.
  #[inline(never)]
  pub(super) fn pass<T>(value: T) -> T {
    value
  }

  /// Moves an owned executor through a slab reallocation and then by value through a call.
  pub(super) fn move_owned<S: 'static, V: Values>(
    executor: Executor<'static, S, V, Owned<S>>,
  ) -> Executor<'static, S, V, Owned<S>> {
    let mut slab = Vec::with_capacity(1);
    slab.push(Some(executor));
    for _ in 0..4 {
      slab.push(None);
    }
    pass(slab.swap_remove(0).expect("executor stays placed"))
  }

  pub(super) fn build_schema(sdl: &str) -> Arc<Schema> {
    let doc = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(sdl)
    .expect("the SDL parses");
    Arc::new(Schema::build(&doc).expect("the SDL builds"))
  }

  pub(super) fn parse_str_doc(source: &'static str) -> ExecutableDocument<&'static str> {
    Parser::with_parser::<
      GraphqlLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(executable_document)
    .parse_str(source)
    .expect("the query parses")
  }

  pub(super) fn parse_bytes_doc(source: &Bytes) -> ExecutableDocument<Bytes> {
    Syntactic::new()
      .executable_document(source, &mut ())
      .expect("the query parses over Bytes")
      .into_components()
      .document
  }

  #[derive(Clone, Copy, Debug, PartialEq, Eq)]
  pub(super) enum ParityValue {
    Root,
    Null,
    Int(i32),
    Str(&'static str),
    Obj(&'static str),
    List(&'static [ParityValue]),
  }

  pub(super) struct ParitySpace {
    pub(super) var_int: Option<i32>,
  }

  impl Values for ParitySpace {
    type Value = ParityValue;

    fn is_null(&self, value: &ParityValue) -> bool {
      *value == ParityValue::Null
    }

    fn as_bool(&self, _: &ParityValue) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, value: &'a ParityValue) -> Option<&'a str> {
      match *value {
        ParityValue::Str(text) => Some(text),
        _ => None,
      }
    }

    fn list_len(&self, value: &ParityValue) -> Option<usize> {
      match *value {
        ParityValue::List(items) => Some(items.len()),
        _ => None,
      }
    }

    fn list_item(&mut self, value: &ParityValue, index: usize) -> ParityValue {
      match *value {
        ParityValue::List(items) => items[index],
        _ => ParityValue::Int(0),
      }
    }

    fn type_name<'a>(&'a self, value: &'a ParityValue) -> Option<&'a str> {
      match *value {
        ParityValue::Obj(name) => Some(name),
        _ => None,
      }
    }

    fn coerce_leaf(&mut self, value: ParityValue, _: Leaf<'_>) -> Option<ParityValue> {
      Some(value)
    }

    fn variable(&mut self, name: &str) -> Option<ParityValue> {
      (name == "v").then_some(self.var_int?).map(ParityValue::Int)
    }
  }

  pub(super) fn render_response(
    response: &crate::Response<'_, ParityValue>,
    source: &str,
  ) -> Vec<u8> {
    let mut out = String::new();
    write_response_with(&mut out, response, source, |value, json| match *value {
      ParityValue::Int(n) => json.int_leaf(i64::from(n)),
      ParityValue::Str(s) => json.string(s),
      ParityValue::Root | ParityValue::Null | ParityValue::Obj(_) | ParityValue::List(_) => {
        json.null()
      }
    })
    .expect("JSON writer succeeds");
    out.into_bytes()
  }

  #[derive(Debug, PartialEq, Eq)]
  pub(super) enum CapturedArgSource {
    Literal(tokora::SimpleSpan, Vec<u8>),
    Variable(String, ParityValue),
    SchemaDefault(String),
  }

  #[derive(Debug, PartialEq, Eq)]
  pub(super) struct CapturedArg {
    pub(super) name: String,
    pub(super) index: usize,
    pub(super) ty: smear_compiler::schema::PackedType,
    pub(super) source: CapturedArgSource,
  }

  #[derive(Debug, PartialEq, Eq)]
  pub(super) struct CapturedLend {
    pub(super) name: String,
    pub(super) row: FieldRow,
    pub(super) parent_type: String,
    pub(super) field_type: smear_compiler::schema::PackedType,
    pub(super) parent_value: ParityValue,
    pub(super) location: tokora::SimpleSpan,
    pub(super) selection_set: Option<(tokora::SimpleSpan, usize)>,
    pub(super) merged: Vec<(Vec<u8>, tokora::SimpleSpan)>,
    pub(super) arguments: Vec<CapturedArg>,
    pub(super) path: String,
  }

  fn describe_default(default: DefaultValue<'_>) -> String {
    std::format!("{default:?}")
  }

  fn input_value_bytes<S: AsRef<[u8]>>(value: &InputValue<S>) -> Vec<u8> {
    match value {
      InputValue::Int(v) => v.source().as_ref().to_vec(),
      InputValue::Float(v) => v.source().as_ref().to_vec(),
      InputValue::String(v) => v.source().as_ref().to_vec(),
      InputValue::Boolean(v) => {
        if v.value() {
          b"true".to_vec()
        } else {
          b"false".to_vec()
        }
      }
      InputValue::Enum(v) => v.source().as_ref().to_vec(),
      InputValue::Variable(v) => v.name().source().as_ref().to_vec(),
      InputValue::Null(_) => b"null".to_vec(),
      InputValue::List(_) => b"list".to_vec(),
      InputValue::Object(_) => b"object".to_vec(),
    }
  }

  pub(super) fn capture_borrowed_request<'a, S: AsRef<[u8]> + 'a>(
    request: &crate::FieldRequest<'_, 'a, S, ParityValue>,
  ) -> CapturedLend {
    let args = request.arguments();
    let mut captured_args = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
      assert!(args.get(index).is_some());
      let source = match arg.source() {
        ArgumentSource::Literal(val) => {
          CapturedArgSource::Literal(*val.as_span(), input_value_bytes(val))
        }
        ArgumentSource::Variable(v) => {
          CapturedArgSource::Variable(String::from(v.name()), *v.value())
        }
        ArgumentSource::SchemaDefault(def) => {
          CapturedArgSource::SchemaDefault(describe_default(*def))
        }
      };
      captured_args.push(CapturedArg {
        name: String::from(arg.name()),
        index: arg.index(),
        ty: arg.ty(),
        source,
      });
    }
    assert!(args.get(args.len()).is_none());

    let merged = request.merged();
    let mut captured_merged = Vec::with_capacity(merged.len());
    for (index, field) in merged.iter().enumerate() {
      assert!(merged.get(index).is_some());
      captured_merged.push((field.name().source().as_ref().to_vec(), *field.span()));
    }
    assert!(merged.get(merged.len()).is_none());

    CapturedLend {
      name: String::from(request.name()),
      row: request.row(),
      parent_type: String::from(request.parent_type()),
      field_type: request.field_type(),
      parent_value: *request.parent_value(),
      location: request.location(),
      selection_set: request
        .selection_set()
        .map(|set| (*set.span(), set.selections().len())),
      merged: captured_merged,
      arguments: captured_args,
      path: std::format!("{}", request.path()),
    }
  }

  pub(super) fn capture_owned_request<S: AsRef<[u8]> + 'static>(
    request: &crate::FieldRequest<'_, 'static, S, ParityValue, Owned<S>>,
  ) -> CapturedLend {
    let args = request.arguments();
    assert_eq!(args.is_empty(), args.iter().next().is_none());
    let mut captured_args = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
      let by_index = args.get(index).expect("in-bounds index yields Some");
      assert_eq!(by_index.name(), arg.name());
      assert_eq!(by_index.ty(), arg.ty());
      assert_eq!(by_index.index(), arg.index());
      let source = match arg.source() {
        ArgumentSourceRef::Literal(val) => {
          CapturedArgSource::Literal(*val.as_span(), input_value_bytes(&val))
        }
        ArgumentSourceRef::Variable(v) => {
          CapturedArgSource::Variable(String::from(v.name()), *v.value())
        }
        ArgumentSourceRef::SchemaDefault(def) => {
          CapturedArgSource::SchemaDefault(describe_default(def))
        }
      };
      captured_args.push(CapturedArg {
        name: String::from(arg.name()),
        index: arg.index(),
        ty: arg.ty(),
        source,
      });
    }
    assert!(args.get(args.len()).is_none());

    let merged = request.merged();
    assert_eq!(merged.is_empty(), merged.iter().next().is_none());
    let mut captured_merged = Vec::with_capacity(merged.len());
    for (index, field) in merged.iter().enumerate() {
      let by_index = merged
        .get(index)
        .expect("in-bounds merged index yields Some");
      assert_eq!(*by_index.span(), *field.span());
      captured_merged.push((field.name().source().as_ref().to_vec(), *field.span()));
    }
    assert!(merged.get(merged.len()).is_none());

    CapturedLend {
      name: String::from(request.name()),
      row: request.row(),
      parent_type: String::from(request.parent_type()),
      field_type: request.field_type(),
      parent_value: *request.parent_value(),
      location: request.location(),
      selection_set: request
        .selection_set()
        .map(|set| (*set.span(), set.selections().len())),
      merged: captured_merged,
      arguments: captured_args,
      path: std::format!("{}", request.path()),
    }
  }

  pub(super) fn capture_borrowed_source_field<'a, S: AsRef<[u8]> + 'a>(
    source_field: &crate::SourceField<'_, 'a, S, ParityValue>,
  ) -> CapturedLend {
    let args = source_field.arguments();
    let mut captured_args = Vec::with_capacity(args.len());
    for arg in args.iter() {
      let source = match arg.source() {
        ArgumentSource::Literal(val) => {
          CapturedArgSource::Literal(*val.as_span(), input_value_bytes(val))
        }
        ArgumentSource::Variable(v) => {
          CapturedArgSource::Variable(String::from(v.name()), *v.value())
        }
        ArgumentSource::SchemaDefault(def) => {
          CapturedArgSource::SchemaDefault(describe_default(*def))
        }
      };
      captured_args.push(CapturedArg {
        name: String::from(arg.name()),
        index: arg.index(),
        ty: arg.ty(),
        source,
      });
    }

    let merged = source_field.merged();
    let captured_merged = merged
      .iter()
      .map(|field| (field.name().source().as_ref().to_vec(), *field.span()))
      .collect();

    CapturedLend {
      name: String::from(source_field.name()),
      row: source_field.row(),
      parent_type: String::from(source_field.parent_type()),
      field_type: source_field.field_type(),
      parent_value: *source_field.parent_value(),
      location: source_field.location(),
      selection_set: None,
      merged: captured_merged,
      arguments: captured_args,
      path: String::new(),
    }
  }

  pub(super) fn capture_owned_source_field<S: AsRef<[u8]> + 'static>(
    source_field: &crate::SourceField<'_, 'static, S, ParityValue, Owned<S>>,
  ) -> CapturedLend {
    let args = source_field.arguments();
    assert_eq!(args.is_empty(), args.iter().next().is_none());
    let mut captured_args = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
      assert!(args.get(index).is_some());
      let source = match arg.source() {
        ArgumentSourceRef::Literal(val) => {
          CapturedArgSource::Literal(*val.as_span(), input_value_bytes(&val))
        }
        ArgumentSourceRef::Variable(v) => {
          CapturedArgSource::Variable(String::from(v.name()), *v.value())
        }
        ArgumentSourceRef::SchemaDefault(def) => {
          CapturedArgSource::SchemaDefault(describe_default(def))
        }
      };
      captured_args.push(CapturedArg {
        name: String::from(arg.name()),
        index: arg.index(),
        ty: arg.ty(),
        source,
      });
    }
    assert!(args.get(args.len()).is_none());

    let merged = source_field.merged();
    assert_eq!(merged.is_empty(), merged.iter().next().is_none());
    let mut captured_merged = Vec::with_capacity(merged.len());
    for (index, field) in merged.iter().enumerate() {
      assert!(merged.get(index).is_some());
      captured_merged.push((field.name().source().as_ref().to_vec(), *field.span()));
    }
    assert!(merged.get(merged.len()).is_none());

    CapturedLend {
      name: String::from(source_field.name()),
      row: source_field.row(),
      parent_type: String::from(source_field.parent_type()),
      field_type: source_field.field_type(),
      parent_value: *source_field.parent_value(),
      location: source_field.location(),
      selection_set: None,
      merged: captured_merged,
      arguments: captured_args,
      path: String::new(),
    }
  }

  /// Runs one query shape through a borrowed executor and an owned executor at both `&'static str`
  /// and `Bytes`, comparing `write_response_with` output byte for byte.
  macro_rules! run_query_parity {
    ($label:expr, $sdl:expr, $query:expr, $drive:ident) => {{
      let schema = build_schema($sdl);

      let str_doc = parse_str_doc($query);
      let borrowed_str = $drive(Executor::new(&schema, &str_doc), $query, false);
      let owned_holder =
        Owned::new(Arc::clone(&schema), Arc::new(str_doc), $query).expect("valid UTF-8");
      let owned_str = $drive(
        Executor::from_holder(owned_holder, Limits::default()),
        $query,
        true,
      );
      assert!(!borrowed_str.is_empty(), "{}: empty response", $label);
      assert_eq!(
        owned_str, borrowed_str,
        "{} (&str): owned and borrowed responses diverged",
        $label
      );

      let raw = Bytes::from_static($query.as_bytes());
      let bytes_doc = parse_bytes_doc(&raw);
      let borrowed_bytes = $drive(Executor::new(&schema, &bytes_doc), $query, false);
      let owned_holder =
        Owned::new(Arc::clone(&schema), Arc::new(bytes_doc), raw).expect("valid UTF-8");
      let owned_bytes = $drive(
        Executor::from_holder(owned_holder, Limits::default()),
        $query,
        true,
      );
      assert_eq!(
        owned_bytes, borrowed_bytes,
        "{} (Bytes): owned and borrowed responses diverged",
        $label
      );
      assert_eq!(
        owned_bytes, borrowed_str,
        "{} (Bytes vs &str): responses diverged",
        $label
      );
    }};
  }
  pub(super) use run_query_parity;
}

/// All twelve workload shapes from `smear/benches/solo/perf/execute.rs`, shrunk to small
/// sizes (every list and fan-out at most four elements so Miri runs every case), produce
/// byte-identical `write_response_with` output under `Borrowed` and `Owned` at both
/// `S = &'static str` and `S = Bytes`.
///
/// Three further shapes make the executor keep the two kinds of pointer the workload shapes never
/// do: a selection set `walk` suspends on its stack, reached through named and through inline
/// fragments, and the sub-selection sets introspection merges for a meta object.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn owned_and_borrowed_write_the_same_bytes() {
  use std::{sync::Arc, vec::Vec};

  use bytes_1::Bytes;
  use owned_support::{
    ParitySpace, ParityValue, build_schema, move_owned, parse_bytes_doc, parse_str_doc,
    render_response, run_query_parity,
  };

  use crate::{Executor, Limits, Owned};

  fn drive_leaves<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut n = 1;
    while let Some(req) = exec.poll_resolve(&mut space) {
      let id = req.id();
      exec.handle_resolved(&mut space, id, ParityValue::Int(n));
      n += 1;
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B1 leaves",
    "type Query { leaf: Int }",
    "{ a0: leaf a1: leaf a2: leaf a3: leaf }",
    drive_leaves
  );

  // Deep chains (4 deep, 2 chains)
  fn drive_deep<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    while let Some(req) = exec.poll_resolve(&mut space) {
      let val = if req.name() == "leaf" {
        ParityValue::Int(42)
      } else {
        ParityValue::Obj("Node")
      };
      let id = req.id();
      exec.handle_resolved(&mut space, id, val);
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B2 deep",
    "type Query { branch: Node } type Node { next: Node leaf: Int }",
    "{ c0: branch { next { next { next { leaf } } } } c1: branch { next { next { leaf } } } }",
    drive_deep
  );

  // Fragment-heavy reuse (4 fragments spread into 2 objects)
  run_query_parity!(
    "B3 fragments",
    "type Query { item: Item } type Item { a: Int b: Int c: Int d: Int }",
    "query { i0: item { ...F0 ...F1 ...F2 ...F3 } i1: item { ...F3 ...F2 ...F1 ...F0 } } \
     fragment F0 on Item { a } fragment F1 on Item { b } \
     fragment F2 on Item { c } fragment F3 on Item { d }",
    drive_leaves
  );

  // Object lists (2 lists of 4 elements each)
  const FOUR_ITEMS: &[ParityValue] = &[
    ParityValue::Obj("Item"),
    ParityValue::Obj("Item"),
    ParityValue::Obj("Item"),
    ParityValue::Obj("Item"),
  ];
  fn drive_lists<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut seq = 0;
    while let Some(req) = exec.poll_resolve(&mut space) {
      let val = match req.name() {
        "items" => ParityValue::List(FOUR_ITEMS),
        "id" => {
          seq += 1;
          ParityValue::Int(seq)
        }
        _ => ParityValue::Str("ok"),
      };
      let id = req.id();
      exec.handle_resolved(&mut space, id, val);
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B4 lists",
    "type Query { items: [Item] } type Item { id: Int name: String }",
    "{ l0: items { id name } l1: items { id name } }",
    drive_lists
  );

  // Subscription events (3 events through one executor, moving the owned executor mid-stream)
  {
    const SUB_SDL: &str = "type Query { ok: Int } type Subscription { tick(ch: String = \"main\"): Event } \
       type Event { id: Int }";
    const SUB_QUERY: &str = "subscription { tick { id } }";
    let schema = build_schema(SUB_SDL);

    let drive_sub = |run_owned: bool, use_bytes: bool| -> Vec<Vec<u8>> {
      let mut space = ParitySpace { var_int: None };
      if !run_owned {
        if !use_bytes {
          let doc = parse_str_doc(SUB_QUERY);
          let mut exec = Executor::new(&schema, &doc);
          exec
            .start(&mut space, None, ParityValue::Root)
            .expect("sub starts");
          assert_eq!(exec.source_field().expect("source field").name(), "tick");
          assert!(exec.handle_source_stream());
          let mut out = Vec::new();
          for n in 1..=3 {
            exec
              .handle_source_event(&mut space, ParityValue::Root)
              .expect("event");
            while let Some(req) = exec.poll_resolve(&mut space) {
              let id = req.id();
              let val = if req.name() == "tick" {
                ParityValue::Obj("Event")
              } else {
                ParityValue::Int(n)
              };
              exec.handle_resolved(&mut space, id, val);
            }
            let resp = exec.poll_response().expect("event response");
            out.push(render_response(&resp, SUB_QUERY));
          }
          assert!(exec.handle_source_complete());
          out
        } else {
          let raw = Bytes::from_static(SUB_QUERY.as_bytes());
          let doc = parse_bytes_doc(&raw);
          let mut exec = Executor::new(&schema, &doc);
          exec
            .start(&mut space, None, ParityValue::Root)
            .expect("sub starts");
          assert_eq!(exec.source_field().expect("source field").name(), "tick");
          assert!(exec.handle_source_stream());
          let mut out = Vec::new();
          for n in 1..=3 {
            exec
              .handle_source_event(&mut space, ParityValue::Root)
              .expect("event");
            while let Some(req) = exec.poll_resolve(&mut space) {
              let id = req.id();
              let val = if req.name() == "tick" {
                ParityValue::Obj("Event")
              } else {
                ParityValue::Int(n)
              };
              exec.handle_resolved(&mut space, id, val);
            }
            let resp = exec.poll_response().expect("event response");
            out.push(render_response(&resp, SUB_QUERY));
          }
          assert!(exec.handle_source_complete());
          out
        }
      } else if !use_bytes {
        let doc = parse_str_doc(SUB_QUERY);
        let holder = Owned::new(Arc::clone(&schema), Arc::new(doc), SUB_QUERY).expect("utf8");
        let mut exec = Executor::from_holder(holder, Limits::default());
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("sub starts");
        exec = move_owned(exec);
        assert_eq!(exec.source_field().expect("source field").name(), "tick");
        assert!(exec.handle_source_stream());
        let mut out = Vec::new();
        for n in 1..=3 {
          exec = move_owned(exec);
          exec
            .handle_source_event(&mut space, ParityValue::Root)
            .expect("event");
          while let Some(req) = exec.poll_resolve(&mut space) {
            let id = req.id();
            let val = if req.name() == "tick" {
              ParityValue::Obj("Event")
            } else {
              ParityValue::Int(n)
            };
            exec.handle_resolved(&mut space, id, val);
          }
          let resp = exec.poll_response().expect("event response");
          out.push(render_response(&resp, SUB_QUERY));
        }
        assert!(exec.handle_source_complete());
        out
      } else {
        let raw = Bytes::from_static(SUB_QUERY.as_bytes());
        let doc = parse_bytes_doc(&raw);
        let holder = Owned::new(Arc::clone(&schema), Arc::new(doc), raw).expect("utf8");
        let mut exec = Executor::from_holder(holder, Limits::default());
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("sub starts");
        exec = move_owned(exec);
        assert_eq!(exec.source_field().expect("source field").name(), "tick");
        assert!(exec.handle_source_stream());
        let mut out = Vec::new();
        for n in 1..=3 {
          exec = move_owned(exec);
          exec
            .handle_source_event(&mut space, ParityValue::Root)
            .expect("event");
          while let Some(req) = exec.poll_resolve(&mut space) {
            let id = req.id();
            let val = if req.name() == "tick" {
              ParityValue::Obj("Event")
            } else {
              ParityValue::Int(n)
            };
            exec.handle_resolved(&mut space, id, val);
          }
          let resp = exec.poll_response().expect("event response");
          out.push(render_response(&resp, SUB_QUERY));
        }
        assert!(exec.handle_source_complete());
        out
      }
    };

    let b_str = drive_sub(false, false);
    let o_str = drive_sub(true, false);
    let b_bytes = drive_sub(false, true);
    let o_bytes = drive_sub(true, true);
    assert_eq!(o_str, b_str, "B5 events (&str) diverged");
    assert_eq!(o_bytes, b_bytes, "B5 events (Bytes) diverged");
    assert_eq!(o_bytes, b_str, "B5 events (Bytes vs &str) diverged");
  }

  run_query_parity!(
    "B6 introspection",
    "type Query { hello(name: String = \"world\"): String @deprecated(reason: \"old\") }",
    "{ __schema { queryType { name } types { name kind fields(includeDeprecated: true) { name isDeprecated args { name defaultValue } } } directives { name locations } } \
       __type(name: \"Query\") { name kind } }",
    drive_leaves
  );

  // Arguments (literal, variable, nested input object, schema default)
  fn drive_args<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: Some(99) };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut seq = 1;
    while let Some(req) = exec.poll_resolve(&mut space) {
      let id = req.id();
      exec.handle_resolved(&mut space, id, ParityValue::Int(seq));
      seq += 1;
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B7 arguments",
    "type Query { f(lit: Int, var: Int, obj: Outer, def: Int = 7): Int } \
     input Outer { a: Int inner: Inner } input Inner { b: Int }",
    "query ($v: Int) { a0: f(lit: 1, var: $v, obj: {a: 2, inner: {b: 3}}) \
                       a1: f(lit: 4, var: $v, obj: {a: 5, inner: {b: 6}}) }",
    drive_args
  );

  // Duplicate response keys (merged selection sets)
  fn drive_merged<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut seq = 1;
    while let Some(req) = exec.poll_resolve(&mut space) {
      let val = if req.name() == "node" {
        ParityValue::Obj("Node")
      } else {
        let v = ParityValue::Int(seq);
        seq += 1;
        v
      };
      let id = req.id();
      exec.handle_resolved(&mut space, id, val);
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B8 duplicate_keys",
    "type Query { node: Node } type Node { a: Int b: Int c: Int d: Int }",
    "{ k0: node { a } k0: node { b } k0: node { c } k0: node { d } \
       k1: node { a } k1: node { b } }",
    drive_merged
  );

  // Fragment spreads on an abstract type (interface with 4 concrete object types)
  const FOUR_ABSTRACT: &[ParityValue] = &[
    ParityValue::Obj("A"),
    ParityValue::Obj("B"),
    ParityValue::Obj("C"),
    ParityValue::Obj("D"),
  ];
  fn drive_abstract<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut seq = 1;
    while let Some(req) = exec.poll_resolve(&mut space) {
      let val = if req.name() == "nodes" {
        ParityValue::List(FOUR_ABSTRACT)
      } else {
        let v = ParityValue::Int(seq);
        seq += 1;
        v
      };
      let id = req.id();
      exec.handle_resolved(&mut space, id, val);
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B9 abstract",
    "type Query { nodes: [Node] } interface Node { id: Int } \
     type A implements Node { id: Int a: Int } type B implements Node { id: Int b: Int } \
     type C implements Node { id: Int c: Int } type D implements Node { id: Int d: Int }",
    "{ nodes { __typename id ... on A { a } ... on B { b } ... on C { c } ... on D { d } } }",
    drive_abstract
  );

  // Async answers in reverse order
  fn drive_reverse<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut pending = Vec::new();
    while let Some(req) = exec.poll_resolve(&mut space) {
      pending.push(req.id());
    }
    for (i, id) in pending.into_iter().rev().enumerate() {
      exec.handle_resolved(&mut space, id, ParityValue::Int(i as i32 + 10));
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B10 reverse",
    "type Query { leaf: Int }",
    "{ a0: leaf a1: leaf a2: leaf a3: leaf }",
    drive_reverse
  );

  // Null-propagating error + poll_abandoned
  fn drive_null_error<'h, S: AsRef<[u8]> + 'h, H: crate::Hold<'h, S>>(
    mut exec: Executor<'h, S, ParitySpace, H>,
    source: &str,
    _owned: bool,
  ) -> Vec<u8> {
    let mut space = ParitySpace { var_int: None };
    exec
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let mut pending = Vec::new();
    loop {
      pending.clear();
      while let Some(req) = exec.poll_resolve(&mut space) {
        let is_root_child = *req.parent_value() == ParityValue::Root;
        let is_non_null = req.field_type().is_non_null();
        let id = req.id();
        if is_root_child {
          exec.handle_resolved(&mut space, id, ParityValue::Obj("Obj"));
        } else {
          pending.push((id, is_non_null));
        }
      }
      if pending.is_empty() {
        break;
      }
      for &(id, fatal) in &pending {
        if fatal {
          exec.handle_field_error(id, "boom");
        }
      }
      let mut retired = 0;
      while exec.poll_abandoned().is_some() {
        retired += 1;
      }
      assert!(retired > 0, "null propagation abandons sibling requests");
    }
    let resp = exec.poll_response().expect("response");
    render_response(&resp, source)
  }
  run_query_parity!(
    "B11 null_error",
    "type Query { o0: Obj o1: Obj } type Obj { bad: Int! s0: Int s1: Int s2: Int }",
    "{ o0 { bad s0 s1 s2 } o1 { bad s0 s1 s2 } }",
    drive_null_error
  );

  // Resolver reading lends (with owned executor moved mid-execution)
  {
    const LEND_SDL: &str =
      "type Query { node(id: Int): Node } type Node { child(k: Int): Node leaf(k: Int): Int }";
    const LEND_QUERY: &str =
      "{ e0: node(id: 1) { c: child(k: 1) { l: leaf(k: 2) } c: child(k: 1) { m: leaf(k: 3) } } }";
    let schema = build_schema(LEND_SDL);

    let drive_b12_borrowed = |use_bytes: bool| -> Vec<u8> {
      let mut space = ParitySpace { var_int: None };
      if !use_bytes {
        let doc = parse_str_doc(LEND_QUERY);
        let mut exec = Executor::new(&schema, &doc);
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("starts");
        while let Some(req) = exec.poll_resolve(&mut space) {
          let score = req.arguments().len()
            + usize::from(req.selection_set().is_some())
            + req.merged().len()
            + req.path().ancestors().count()
            + req.location().len();
          let val = if req.name() == "leaf" {
            ParityValue::Int(score as i32)
          } else {
            ParityValue::Obj("Node")
          };
          let id = req.id();
          exec.handle_resolved(&mut space, id, val);
        }
        render_response(&exec.poll_response().expect("response"), LEND_QUERY)
      } else {
        let raw = Bytes::from_static(LEND_QUERY.as_bytes());
        let doc = parse_bytes_doc(&raw);
        let mut exec = Executor::new(&schema, &doc);
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("starts");
        while let Some(req) = exec.poll_resolve(&mut space) {
          let score = req.arguments().len()
            + usize::from(req.selection_set().is_some())
            + req.merged().len()
            + req.path().ancestors().count()
            + req.location().len();
          let val = if req.name() == "leaf" {
            ParityValue::Int(score as i32)
          } else {
            ParityValue::Obj("Node")
          };
          let id = req.id();
          exec.handle_resolved(&mut space, id, val);
        }
        render_response(&exec.poll_response().expect("response"), LEND_QUERY)
      }
    };

    let drive_b12_owned = |use_bytes: bool| -> Vec<u8> {
      let mut space = ParitySpace { var_int: None };
      if !use_bytes {
        let doc = parse_str_doc(LEND_QUERY);
        let holder = Owned::new(Arc::clone(&schema), Arc::new(doc), LEND_QUERY).expect("utf8");
        let mut exec = Executor::from_holder(holder, Limits::default());
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("starts");
        loop {
          exec = move_owned(exec);
          let Some(req) = exec.poll_resolve(&mut space) else {
            break;
          };
          let score = req.arguments().len()
            + usize::from(req.selection_set().is_some())
            + req.merged().len()
            + req.path().ancestors().count()
            + req.location().len();
          let val = if req.name() == "leaf" {
            ParityValue::Int(score as i32)
          } else {
            ParityValue::Obj("Node")
          };
          let id = req.id();
          exec.handle_resolved(&mut space, id, val);
        }
        render_response(&exec.poll_response().expect("response"), LEND_QUERY)
      } else {
        let raw = Bytes::from_static(LEND_QUERY.as_bytes());
        let doc = parse_bytes_doc(&raw);
        let holder = Owned::new(Arc::clone(&schema), Arc::new(doc), raw).expect("utf8");
        let mut exec = Executor::from_holder(holder, Limits::default());
        exec
          .start(&mut space, None, ParityValue::Root)
          .expect("starts");
        loop {
          exec = move_owned(exec);
          let Some(req) = exec.poll_resolve(&mut space) else {
            break;
          };
          let score = req.arguments().len()
            + usize::from(req.selection_set().is_some())
            + req.merged().len()
            + req.path().ancestors().count()
            + req.location().len();
          let val = if req.name() == "leaf" {
            ParityValue::Int(score as i32)
          } else {
            ParityValue::Obj("Node")
          };
          let id = req.id();
          exec.handle_resolved(&mut space, id, val);
        }
        render_response(&exec.poll_response().expect("response"), LEND_QUERY)
      }
    };

    let b_str = drive_b12_borrowed(false);
    let o_str = drive_b12_owned(false);
    let b_bytes = drive_b12_borrowed(true);
    let o_bytes = drive_b12_owned(true);
    assert_eq!(o_str, b_str, "B12 lends (&str) diverged");
    assert_eq!(o_bytes, b_bytes, "B12 lends (Bytes) diverged");
    assert_eq!(o_bytes, b_str, "B12 lends (Bytes vs &str) diverged");
  }

  // A fragment entered from inside another, each with a selection still to come: `walk` caches one
  // suspended set, so the second entry stores the outer one on its stack and loads it back later.
  run_query_parity!(
    "nested fragment spreads",
    "type Query { item: Item } type Item { a: Int b: Int x: Int }",
    "{ item { ...A x } } fragment A on Item { ...B a } fragment B on Item { b }",
    drive_leaves
  );
  run_query_parity!(
    "nested inline fragments",
    "type Query { item: Item } type Item { a: Int b: Int x: Int }",
    "{ item { ... on Item { ... { b } a } x } }",
    drive_leaves
  );

  // One response key written twice under a meta object: each element of `types` merges both
  // sub-selection sets, which introspection stores before collecting them.
  run_query_parity!(
    "introspection merged sets",
    "type Query { ok: Int }",
    "{ __schema { types { name } types { kind } } }",
    drive_leaves
  );
}

/// Every lend accessor — `selection_set()`, `merged()`, `arguments()`, and `source()` including
/// `Literal`, `Variable`, and `SchemaDefault` at distinct argument positions — reads identically
/// under `Borrowed` and `Owned`, on both `FieldRequest` and `SourceField`, at `&'static str` and
/// `Bytes`.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn owned_lends_read_the_same_values() {
  use std::{sync::Arc, vec::Vec};

  use bytes_1::Bytes;
  use owned_support::{
    CapturedLend, ParitySpace, ParityValue, build_schema, capture_borrowed_request,
    capture_borrowed_source_field, capture_owned_request, capture_owned_source_field, move_owned,
    parse_bytes_doc, parse_str_doc,
  };

  use crate::{Executor, Limits, Owned};

  // Query covering FieldRequest with merged group, selection_set (Some and None), Literal,
  // Variable, and two distinct SchemaDefaults at indices 2 and 3.
  const QUERY_SDL: &str = "\
    type Query { node(lit: Int, var: Int, def1: Int = 7, def2: String = \"hi\"): Node } \
    type Node { a: Int b: Int }";
  const QUERY_SRC: &str =
    "query ($v: Int) { k: node(lit: 11, var: $v) { a } k: node(lit: 11, var: $v) { b } }";

  let query_schema = build_schema(QUERY_SDL);
  let collect_query_borrowed = |use_bytes: bool| -> Vec<CapturedLend> {
    let mut space = ParitySpace { var_int: Some(22) };
    let mut out = Vec::new();
    if !use_bytes {
      let doc = parse_str_doc(QUERY_SRC);
      let mut exec = Executor::new(&query_schema, &doc);
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      while let Some(req) = exec.poll_resolve(&mut space) {
        out.push(capture_borrowed_request(&req));
        let val = if req.name() == "node" {
          ParityValue::Obj("Node")
        } else {
          ParityValue::Int(1)
        };
        let id = req.id();
        exec.handle_resolved(&mut space, id, val);
      }
    } else {
      let raw = Bytes::from_static(QUERY_SRC.as_bytes());
      let doc = parse_bytes_doc(&raw);
      let mut exec = Executor::new(&query_schema, &doc);
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      while let Some(req) = exec.poll_resolve(&mut space) {
        out.push(capture_borrowed_request(&req));
        let val = if req.name() == "node" {
          ParityValue::Obj("Node")
        } else {
          ParityValue::Int(1)
        };
        let id = req.id();
        exec.handle_resolved(&mut space, id, val);
      }
    }
    out
  };
  let collect_query_owned = |use_bytes: bool| -> Vec<CapturedLend> {
    let mut space = ParitySpace { var_int: Some(22) };
    let mut out = Vec::new();
    if !use_bytes {
      let doc = parse_str_doc(QUERY_SRC);
      let holder = Owned::new(Arc::clone(&query_schema), Arc::new(doc), QUERY_SRC).expect("utf8");
      let mut exec = Executor::from_holder(holder, Limits::default());
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      loop {
        exec = move_owned(exec);
        let Some(req) = exec.poll_resolve(&mut space) else {
          break;
        };
        out.push(capture_owned_request(&req));
        let val = if req.name() == "node" {
          ParityValue::Obj("Node")
        } else {
          ParityValue::Int(1)
        };
        let id = req.id();
        exec.handle_resolved(&mut space, id, val);
      }
    } else {
      let raw = Bytes::from_static(QUERY_SRC.as_bytes());
      let doc = parse_bytes_doc(&raw);
      let holder = Owned::new(Arc::clone(&query_schema), Arc::new(doc), raw).expect("utf8");
      let mut exec = Executor::from_holder(holder, Limits::default());
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      loop {
        exec = move_owned(exec);
        let Some(req) = exec.poll_resolve(&mut space) else {
          break;
        };
        out.push(capture_owned_request(&req));
        let val = if req.name() == "node" {
          ParityValue::Obj("Node")
        } else {
          ParityValue::Int(1)
        };
        let id = req.id();
        exec.handle_resolved(&mut space, id, val);
      }
    }
    out
  };

  let qb_str = collect_query_borrowed(false);
  let qo_str = collect_query_owned(false);
  let qb_bytes = collect_query_borrowed(true);
  let qo_bytes = collect_query_owned(true);
  assert_eq!(qb_str.len(), 3, "node + a + b");
  assert_eq!(qb_str[0].merged.len(), 2, "merged group of 2");
  assert_eq!(qb_str[0].arguments.len(), 4, "lit + var + 2 defaults");
  assert!(qb_str[0].selection_set.is_some());
  assert!(qb_str[1].selection_set.is_none());
  assert_eq!(qo_str, qb_str, "FieldRequest (&str) lends diverged");
  assert_eq!(qo_bytes, qb_bytes, "FieldRequest (Bytes) lends diverged");
  assert_eq!(
    qo_bytes, qb_str,
    "FieldRequest (Bytes vs &str) lends diverged"
  );

  // Subscription covering SourceField with merged source field and all three argument sources.
  const SUB_SDL: &str = "\
    type Query { ok: Int } \
    type Subscription { feed(lit: Int, var: Int, def1: Int = 7, def2: String = \"hi\"): Event } \
    type Event { a: Int b: Int }";
  const SUB_SRC: &str =
    "subscription ($v: Int) { s: feed(lit: 3, var: $v) { a } s: feed(lit: 3, var: $v) { b } }";

  let sub_schema = build_schema(SUB_SDL);
  let collect_sub_borrowed = |use_bytes: bool| -> CapturedLend {
    let mut space = ParitySpace { var_int: Some(44) };
    if !use_bytes {
      let doc = parse_str_doc(SUB_SRC);
      let mut exec = Executor::new(&sub_schema, &doc);
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      capture_borrowed_source_field(&exec.source_field().expect("source field"))
    } else {
      let raw = Bytes::from_static(SUB_SRC.as_bytes());
      let doc = parse_bytes_doc(&raw);
      let mut exec = Executor::new(&sub_schema, &doc);
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      capture_borrowed_source_field(&exec.source_field().expect("source field"))
    }
  };
  let collect_sub_owned = |use_bytes: bool| -> CapturedLend {
    let mut space = ParitySpace { var_int: Some(44) };
    if !use_bytes {
      let doc = parse_str_doc(SUB_SRC);
      let holder = Owned::new(Arc::clone(&sub_schema), Arc::new(doc), SUB_SRC).expect("utf8");
      let mut exec = Executor::from_holder(holder, Limits::default());
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      exec = move_owned(exec);
      capture_owned_source_field(&exec.source_field().expect("source field"))
    } else {
      let raw = Bytes::from_static(SUB_SRC.as_bytes());
      let doc = parse_bytes_doc(&raw);
      let holder = Owned::new(Arc::clone(&sub_schema), Arc::new(doc), raw).expect("utf8");
      let mut exec = Executor::from_holder(holder, Limits::default());
      exec
        .start(&mut space, None, ParityValue::Root)
        .expect("starts");
      exec = move_owned(exec);
      capture_owned_source_field(&exec.source_field().expect("source field"))
    }
  };

  let sb_str = collect_sub_borrowed(false);
  let so_str = collect_sub_owned(false);
  let sb_bytes = collect_sub_borrowed(true);
  let so_bytes = collect_sub_owned(true);
  assert_eq!(sb_str.merged.len(), 2);
  assert_eq!(sb_str.arguments.len(), 4);
  assert_eq!(so_str, sb_str, "SourceField (&str) lends diverged");
  assert_eq!(so_bytes, sb_bytes, "SourceField (Bytes) lends diverged");
  assert_eq!(
    so_bytes, sb_str,
    "SourceField (Bytes vs &str) lends diverged"
  );
}

/// Each request's row is a row of the object the field was selected on, and the definition there
/// has the name the request says.
///
/// `id` is at another place in the interface's group than in either object's, so neither the
/// interface's row nor a place in a group passes for the object's row.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn a_request_names_the_row_of_its_field() {
  use owned_support::{ParitySpace, ParityValue, build_schema, parse_str_doc};

  const SDL: &str = "\
    type Query { aim: Int lives: Int nodes: [[Node]] first: Node } \
    interface Node { id: ID! name: String } \
    type Cat implements Node { aim: Int lives: Int id: ID! name: String } \
    type Dog implements Node { aim: Int id: ID! name: String }";
  const QUERY: &str = "\
    { all: nodes { id ...Names ... on Node { label: name } } \
      nodes { id } \
      all: nodes { again: id } \
      first { ... on Cat { lives } id } } \
    fragment Names on Node { name }";
  const NODES: &[ParityValue] = &[
    ParityValue::List(&[ParityValue::Obj("Cat"), ParityValue::Obj("Dog")]),
    ParityValue::List(&[ParityValue::Obj("Dog")]),
  ];

  let schema = build_schema(SDL);
  let type_id = |name: &str| schema.type_by_name(name.as_bytes()).expect("declared").0;
  let id = schema.sym(b"id").expect("declared");
  let place = |name: &str| {
    schema
      .fields_of(type_id(name))
      .iter()
      .position(|field| field.name() == id)
      .expect("declared")
  };
  let (node, cat, dog) = (place("Node"), place("Cat"), place("Dog"));
  assert!(node != cat && node != dog && cat != dog);

  let document = parse_str_doc(QUERY);
  let mut space = ParitySpace { var_int: None };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, ParityValue::Root)
    .expect("starts");
  let mut offered = 0;
  while let Some(request) = executor.poll_resolve(&mut space) {
    offered += 1;
    let row = request.row();
    let definition = schema.field_at(row).expect("the row is a field's");
    assert_eq!(schema.name(definition.name()), request.name());
    assert!(
      schema
        .field_rows(type_id(request.parent_type()))
        .any(|(of_parent, _)| of_parent == row),
      "`{}.{}` is not at {row:?}",
      request.parent_type(),
      request.name()
    );
    let value = match (request.parent_type(), request.name()) {
      ("Query", "nodes") => ParityValue::List(NODES),
      ("Query", _) => ParityValue::Obj("Cat"),
      _ => ParityValue::Int(1),
    };
    let id = request.id();
    executor.handle_resolved(&mut space, id, value);
  }
  // Three at the root, four and one under each of the three nodes, and two under `first`.
  assert_eq!(offered, 3 + 3 * (4 + 1) + 2);
  assert_eq!(executor.poll_response().expect("answered").error_count(), 0);
}

/// A subscription's source field has the row of its field, and so has the request that each event
/// makes for it.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn a_source_field_has_its_row_and_each_event_its_own() {
  use owned_support::{ParitySpace, ParityValue, build_schema, parse_str_doc};

  const SDL: &str = "\
    type Query { ok: Int } \
    type Subscription { other: Int changed(id: Int): Event } \
    type Event { other: Int id: Int }";

  let schema = build_schema(SDL);
  let row_of = |parent: &str, name: &str| {
    let (id, _) = schema.type_by_name(parent.as_bytes()).expect("declared");
    let name = schema.sym(name.as_bytes()).expect("declared");
    schema.field_row(id, name).expect("declared").0
  };
  let changed = row_of("Subscription", "changed");

  let document = parse_str_doc("subscription { a: changed(id: 1) { id } }");
  let mut space = ParitySpace { var_int: None };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, ParityValue::Root)
    .expect("starts");
  let source = executor
    .source_field()
    .expect("the stream is being created");
  assert_eq!((source.name(), source.row()), ("changed", changed));
  assert!(executor.handle_source_stream());

  executor
    .handle_source_event(&mut space, ParityValue::Root)
    .expect("the stream is open");
  let request = executor.poll_resolve(&mut space).expect("changed");
  assert_eq!((request.name(), request.row()), ("changed", changed));
  let id = request.id();
  executor.handle_resolved(&mut space, id, ParityValue::Obj("Event"));
  let request = executor.poll_resolve(&mut space).expect("id");
  assert_eq!(
    (request.name(), request.row()),
    ("id", row_of("Event", "id"))
  );
}

/// An argument's index is its place among those the field declares, whether or not the ones before
/// it have a value.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn an_argument_names_its_place_among_those_declared() {
  use owned_support::{ParitySpace, ParityValue, build_schema, parse_str_doc};

  let schema = build_schema("type Query { f(a: Int, b: Int = 2, c: Int, d: Int!): Int }");
  for (query, expected) in [
    ("{ f(d: 1, c: 3) }", &["b", "c", "d"][..]),
    ("query ($v: Int!) { f(d: $v) }", &["b", "d"][..]),
  ] {
    let document = parse_str_doc(query);
    let mut space = ParitySpace { var_int: Some(4) };
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, ParityValue::Root)
      .expect("starts");
    let request = executor.poll_resolve(&mut space).expect("f");
    let field = schema
      .field_at(request.row())
      .expect("the row is a field's");
    let declared = schema.inputs(field.args());
    let mut lent = std::vec::Vec::new();
    for argument in request.arguments() {
      let definition = &declared[argument.index()];
      assert_eq!(schema.name(definition.name()), argument.name(), "{query}");
      lent.push(argument.name());
    }
    lent.sort_unstable();
    assert_eq!(lent, expected, "{query}");
  }
}

/// An element of a list has the row of the list's field, so an error at an element names it.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn an_error_in_a_list_names_the_field_of_the_list() {
  use owned_support::{ParitySpace, ParityValue, build_schema, parse_str_doc};

  const GRID: &[ParityValue] = &[ParityValue::List(&[ParityValue::Int(1), ParityValue::Null])];

  let schema = build_schema("type Query { grid: [[Int!]!] }");
  let document = parse_str_doc("{ g: grid }");
  let mut space = ParitySpace { var_int: None };
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, ParityValue::Root)
    .expect("starts");
  let id = executor.poll_resolve(&mut space).expect("grid").id();
  executor.handle_resolved(&mut space, id, ParityValue::List(GRID));

  let response = executor.poll_response().expect("answered");
  let errors: std::vec::Vec<(String, String)> = response
    .errors()
    .map(|error| (error.to_string(), error.path().to_string()))
    .collect();
  assert_eq!(
    errors,
    [(
      String::from("Cannot return null for non-nullable field Query.grid."),
      String::from("g.0.1")
    )]
  );
}

/// An executor over a `!Sync` document is `!Send`, while an owned executor over a `Send + Sync`
/// source and a `Send` value space is `Send`.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn an_executor_over_a_non_sync_document_is_not_send() {
  use core::cell::Cell;
  use std::rc::Rc;

  use bytes_1::Bytes;

  use super::split::ExecState;
  use crate::{Executor, Leaf, Owned, Values};

  struct SendSpace;

  impl Values for SendSpace {
    type Value = u32;

    fn is_null(&self, _: &u32) -> bool {
      false
    }
    fn as_bool(&self, _: &u32) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, _: &'a u32) -> Option<&'a str> {
      None
    }
    fn list_len(&self, _: &u32) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &u32, _: usize) -> u32 {
      0
    }
    fn type_name<'a>(&'a self, _: &'a u32) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, value: u32, _: Leaf<'_>) -> Option<u32> {
      Some(value)
    }
    fn variable(&mut self, _: &str) -> Option<u32> {
      None
    }
  }

  fn send<T: Send + ?Sized>() {}

  trait NotSend<A> {
    fn check() {}
  }

  impl<T: ?Sized> NotSend<()> for T {}
  impl<T: ?Sized + Send> NotSend<u8> for T {}

  send::<Executor<'static, &'static str, SendSpace, Owned<&'static str>>>();
  send::<Executor<'static, Bytes, SendSpace, Owned<Bytes>>>();
  send::<Executor<'_, &'static str, SendSpace>>();

  // `Cell<u8>` is `Send` and `!Sync`, so a document over it is `!Sync` and its executor is `!Send`.
  <Executor<'static, Cell<u8>, SendSpace, Owned<Cell<u8>>> as NotSend<_>>::check();
  <Executor<'_, Cell<u8>, SendSpace> as NotSend<_>>::check();
  <Executor<'static, Rc<str>, SendSpace, Owned<Rc<str>>> as NotSend<_>>::check();
  // An executor's own handle on such a document, an `Arc` or a reference, is `!Send` by itself, so
  // the executor rows never reach the bound on a kept pointer's `Send`. The state alone holds kept
  // pointers and no handle.
  <ExecState<'static, Cell<u8>, SendSpace, Owned<Cell<u8>>> as NotSend<_>>::check();
  #[cfg(feature = "std")]
  <Executor<
    'static,
    std::sync::MutexGuard<'static, ()>,
    SendSpace,
    Owned<std::sync::MutexGuard<'static, ()>>,
  > as NotSend<_>>::check();
}

#[cfg(target_has_atomic = "ptr")]
#[derive(Clone)]
struct ReadCounter(std::sync::Arc<core::sync::atomic::AtomicUsize>);

#[cfg(target_has_atomic = "ptr")]
impl ReadCounter {
  fn new() -> Self {
    Self(std::sync::Arc::new(core::sync::atomic::AtomicUsize::new(0)))
  }

  fn next(&self) -> usize {
    self.0.fetch_add(1, core::sync::atomic::Ordering::Relaxed)
  }

  fn get(&self) -> usize {
    self.0.load(core::sync::atomic::Ordering::Relaxed)
  }
}

#[cfg(not(target_has_atomic = "ptr"))]
#[derive(Clone)]
struct ReadCounter(std::rc::Rc<core::cell::Cell<usize>>);

#[cfg(not(target_has_atomic = "ptr"))]
impl ReadCounter {
  fn new() -> Self {
    Self(std::rc::Rc::new(core::cell::Cell::new(0)))
  }

  fn next(&self) -> usize {
    let seen = self.0.get();
    self.0.set(seen + 1);
    seen
  }

  fn get(&self) -> usize {
    self.0.get()
  }
}

/// Safe `AsRef<[u8]>` backing whose slice alternates on every read while counting calls.
struct AlternatingSource {
  first: std::vec::Vec<u8>,
  second: std::vec::Vec<u8>,
  reads: ReadCounter,
}

impl AlternatingSource {
  fn constant(bytes: &[u8]) -> Self {
    Self {
      first: std::vec::Vec::from(bytes),
      second: std::vec::Vec::from(bytes),
      reads: ReadCounter::new(),
    }
  }

  fn alternating(first: std::vec::Vec<u8>, second: std::vec::Vec<u8>, reads: ReadCounter) -> Self {
    Self {
      first,
      second,
      reads,
    }
  }
}

impl smear_parser::graphql::ast::Leaf for AlternatingSource {}

impl AsRef<[u8]> for AlternatingSource {
  fn as_ref(&self) -> &[u8] {
    let seen = self.reads.next();
    if (seen & 1) == 0 {
      &self.first
    } else {
      &self.second
    }
  }
}

fn aliased_root_document(
  alias: AlternatingSource,
  field: AlternatingSource,
) -> ExecutableDocument<AlternatingSource> {
  use smear_parser::graphql::ast::Alias;

  ExecutableDocument::new(
    assembled_span(),
    std::vec![Described::new(
      assembled_span(),
      None,
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(SelectionSet::new(
        assembled_span(),
        std::vec![Selection::Field(Field::new(
          assembled_span(),
          Some(Alias::new(
            assembled_span(),
            Name::new(assembled_span(), alias),
          )),
          Name::new(assembled_span(), field),
          None,
          None,
          None,
        ))]
        .into(),
      ))),
    )],
  )
}

fn aliased_list_document(
  alias: AlternatingSource,
  field: AlternatingSource,
) -> ExecutableDocument<AlternatingSource> {
  use smear_parser::graphql::ast::Alias;

  let inner = SelectionSet::new(
    assembled_span(),
    std::vec![Selection::Field(Field::new(
      assembled_span(),
      Some(Alias::new(
        assembled_span(),
        Name::new(assembled_span(), alias),
      )),
      Name::new(assembled_span(), field),
      None,
      None,
      None,
    ))]
    .into(),
  );
  ExecutableDocument::new(
    assembled_span(),
    std::vec![Described::new(
      assembled_span(),
      None,
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(SelectionSet::new(
        assembled_span(),
        std::vec![Selection::Field(Field::new(
          assembled_span(),
          None,
          Name::new(assembled_span(), AlternatingSource::constant(b"items")),
          None,
          None,
          Some(inner),
        ))]
        .into(),
      ))),
    )],
  )
}

macro_rules! drive_aliased_exec {
  ($executor:expr, $list_len:expr) => {{
    let mut executor = $executor;
    let mut space = Space;
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation starts");
    let mut resolved = std::vec::Vec::new();
    while let Some(request) = executor.poll_resolve(&mut space) {
      let id = request.id();
      resolved.push(request.name().to_string());
      let list_len: Option<usize> = $list_len;
      let value = list_len.map_or(Value::Text, Value::List);
      executor.handle_resolved(&mut space, id, value);
    }
    let visits = executor.charges().visits;
    let response = executor.poll_response().expect("nothing is outstanding");
    let errors: std::vec::Vec<_> = response
      .errors()
      .map(|error| (error.kind(), error.resource()))
      .collect();
    (visits, resolved, errors)
  }};
}

const ALTERNATING_ALIASED_SDL: &str = "
  type Query {
    x: String
    field_one: String
    field_two: String
    items: [Item]
  }
  type Item {
    ok: String
  }
";

/// An aliased field's name is read once per commit before charging its bytes, so a safe
/// `AsRef<[u8]>` backing whose slice changes between calls hits the visit-budget refusal rather
/// than panicking in debug builds, and nullable list elements refuse without rereading the name.
#[test]
fn aliased_field_name_is_read_once_and_refused_under_budget() {
  const LONG_NAME: usize = 1024;
  const LIST_BUDGET: u32 = 64;
  const LIST_ELEMENTS: usize = 3;

  let (schema, _) = compile_against(ALTERNATING_ALIASED_SDL, "{ x }");

  // Baseline cost of `{ a: x }` where `x` is 1 byte (`byte_units(1) == 1`): reusing this visit
  // count as the limit leaves one visit unit remaining at `commit_groups`'s byte charge.
  let baseline_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::constant(b"x"),
  );
  let (one_unit_left_limit, resolved, errors) =
    drive_aliased_exec!(Executor::new(&schema, &baseline_doc), None);
  assert_eq!(resolved, std::vec!["x"]);
  assert!(errors.is_empty());

  // 1. Tight budget (1 unit remaining) + alternating backing: refuses on `byte_units(9) == 2`
  //    after reading `field_one` once, with no debug-build reread panic.
  let tight_reads = ReadCounter::new();
  let tight_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec::Vec::from(&b"field_one"[..]),
      std::vec::Vec::from(&b"field_two"[..]),
      tight_reads.clone(),
    ),
  );
  let tight_limits = Limits::default()
    .with_max_selection_visits(NonZeroU32::new(one_unit_left_limit).expect("not zero"));
  let (_, resolved, errors) = drive_aliased_exec!(
    Executor::with_limits(&schema, &tight_doc, tight_limits),
    None
  );
  assert!(resolved.is_empty());
  assert_eq!(
    errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits))]
  );
  assert_eq!(tight_reads.get(), 1);

  // 2. Ample budget + alternating backing: resolves the first-read field once without rereading.
  let ok_reads = ReadCounter::new();
  let ok_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec::Vec::from(&b"field_one"[..]),
      std::vec::Vec::from(&b"field_two"[..]),
      ok_reads.clone(),
    ),
  );
  let (_, resolved, errors) = drive_aliased_exec!(Executor::new(&schema, &ok_doc), None);
  assert_eq!(resolved, std::vec!["field_one"]);
  assert!(errors.is_empty());
  assert_eq!(ok_reads.get(), 1);

  // 3. Long alternating aliased field across nullable list elements: each element reads the name
  //    once and refuses cleanly under `LIST_BUDGET` (`byte_units(1024) == 129 > 64`).
  let list_reads = ReadCounter::new();
  let list_doc = aliased_list_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec![b'a'; LONG_NAME],
      std::vec![b'b'; LONG_NAME],
      list_reads.clone(),
    ),
  );
  let list_limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(LIST_BUDGET).expect("not zero"));
  let (_, resolved, errors) = drive_aliased_exec!(
    Executor::with_limits(&schema, &list_doc, list_limits),
    Some(LIST_ELEMENTS)
  );
  assert_eq!(resolved, std::vec!["items"]);
  assert_eq!(
    errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits)); LIST_ELEMENTS]
  );
  assert_eq!(list_reads.get(), LIST_ELEMENTS);
}

/// Owned-holder twin of `aliased_field_name_is_read_once_and_refused_under_budget`.
#[cfg(target_has_atomic = "ptr")]
#[test]
fn owned_aliased_field_name_is_read_once_and_refused_under_budget() {
  use std::sync::Arc;

  use crate::Owned;

  const LONG_NAME: usize = 1024;
  const LIST_BUDGET: u32 = 64;
  const LIST_ELEMENTS: usize = 3;

  let (schema, _) = compile_against(ALTERNATING_ALIASED_SDL, "{ x }");
  let schema = Arc::new(schema);

  let baseline_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::constant(b"x"),
  );
  let baseline_holder = Owned::new(
    Arc::clone(&schema),
    Arc::new(baseline_doc),
    AlternatingSource::constant(b""),
  )
  .expect("empty source is UTF-8");
  let (one_unit_left_limit, resolved, errors) = drive_aliased_exec!(
    Executor::from_holder(baseline_holder, Limits::default()),
    None
  );
  assert_eq!(resolved, std::vec!["x"]);
  assert!(errors.is_empty());

  let tight_reads = ReadCounter::new();
  let tight_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec::Vec::from(&b"field_one"[..]),
      std::vec::Vec::from(&b"field_two"[..]),
      tight_reads.clone(),
    ),
  );
  let tight_holder = Owned::new(
    Arc::clone(&schema),
    Arc::new(tight_doc),
    AlternatingSource::constant(b""),
  )
  .expect("empty source is UTF-8");
  let tight_limits = Limits::default()
    .with_max_selection_visits(NonZeroU32::new(one_unit_left_limit).expect("not zero"));
  let (_, resolved, errors) =
    drive_aliased_exec!(Executor::from_holder(tight_holder, tight_limits), None);
  assert!(resolved.is_empty());
  assert_eq!(
    errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits))]
  );
  assert_eq!(tight_reads.get(), 1);

  let ok_reads = ReadCounter::new();
  let ok_doc = aliased_root_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec::Vec::from(&b"field_one"[..]),
      std::vec::Vec::from(&b"field_two"[..]),
      ok_reads.clone(),
    ),
  );
  let ok_holder = Owned::new(
    Arc::clone(&schema),
    Arc::new(ok_doc),
    AlternatingSource::constant(b""),
  )
  .expect("empty source is UTF-8");
  let (_, resolved, errors) =
    drive_aliased_exec!(Executor::from_holder(ok_holder, Limits::default()), None);
  assert_eq!(resolved, std::vec!["field_one"]);
  assert!(errors.is_empty());
  assert_eq!(ok_reads.get(), 1);

  let list_reads = ReadCounter::new();
  let list_doc = aliased_list_document(
    AlternatingSource::constant(b"a"),
    AlternatingSource::alternating(
      std::vec![b'a'; LONG_NAME],
      std::vec![b'b'; LONG_NAME],
      list_reads.clone(),
    ),
  );
  let list_holder = Owned::new(
    Arc::clone(&schema),
    Arc::new(list_doc),
    AlternatingSource::constant(b""),
  )
  .expect("empty source is UTF-8");
  let list_limits =
    Limits::default().with_max_selection_visits(NonZeroU32::new(LIST_BUDGET).expect("not zero"));
  let (_, resolved, errors) = drive_aliased_exec!(
    Executor::from_holder(list_holder, list_limits),
    Some(LIST_ELEMENTS)
  );
  assert_eq!(resolved, std::vec!["items"]);
  assert_eq!(
    errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits)); LIST_ELEMENTS]
  );
  assert_eq!(list_reads.get(), LIST_ELEMENTS);
}

/// A response key's draft §2.1.9 scan is metered as it runs, and an accepted key credits its scan
/// to the interner's opening charge so a valid request pays the same visit total.
#[test]
fn a_refused_response_key_scan_stops_at_the_budget() {
  use crate::collect::byte_units;

  const ALIAS_LEN: usize = 1_024;
  const ELEMENTS: usize = 64;
  const EXTRA_UNITS: u32 = 10;

  let alias = "a".repeat(ALIAS_LEN);
  let query = std::format!("{{ nest {{ bulk {{ {alias}: text }} }} }}");
  let (schema, document) = compile(&query);

  // Measure the exact visits and key bytes scanned before the list elements are expanded.
  let (base_visits, base_scanned) = {
    let mut space = Space;
    let mut executor = Executor::new(&schema, &document);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation starts");
    let nest = executor.poll_resolve(&mut space).expect("nest").id();
    executor.handle_resolved(&mut space, nest, Value::Obj);
    let bulk = executor.poll_resolve(&mut space).expect("bulk").id();
    executor.handle_resolved(&mut space, bulk, Value::List(0));
    assert!(executor.poll_resolve(&mut space).is_none());
    let _ = executor.poll_response().expect("response ready");
    (executor.charges().visits, executor.key_bytes_scanned())
  };
  assert_eq!(base_scanned, ("nest".len() + "bulk".len()) as u64);

  // 1. Partial budget: element 0 pays its selection visit and `EXTRA_UNITS` scan units, then stops
  //    mid-key; the remaining nullable elements stop before reading the alias at all.
  let partial_limit = base_visits + 1 + EXTRA_UNITS;
  {
    let mut space = Space;
    let mut executor = Executor::with_limits(
      &schema,
      &document,
      Limits::default()
        .with_max_selection_visits(NonZeroU32::new(partial_limit).expect("not zero")),
    );
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation starts");
    let nest = executor.poll_resolve(&mut space).expect("nest").id();
    executor.handle_resolved(&mut space, nest, Value::Obj);
    let bulk = executor.poll_resolve(&mut space).expect("bulk").id();
    executor.handle_resolved(&mut space, bulk, Value::List(ELEMENTS));
    assert!(executor.poll_resolve(&mut space).is_none());
    let spent = executor.charges().visits;
    let alias_scanned = executor.key_bytes_scanned() - base_scanned;
    let response = executor.poll_response().expect("response ready");
    let errors: std::vec::Vec<_> = response
      .errors()
      .map(|error| (error.kind(), error.resource()))
      .collect();
    assert_eq!(
      errors,
      std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits)); ELEMENTS]
    );
    assert_eq!(spent, partial_limit);
    assert_eq!(
      alias_scanned,
      u64::from(EXTRA_UNITS) * 8 - 1,
      "scanning stopped past the bytes paid for by {EXTRA_UNITS} units"
    );
  }

  // 2. Zero budget left for the key scan: element 0 spends its selection visit and refuses before
  //    reading a single byte of the alias, and every later element stops at the selection visit.
  let zero_scan_limit = base_visits + 1;
  {
    let mut space = Space;
    let mut executor = Executor::with_limits(
      &schema,
      &document,
      Limits::default()
        .with_max_selection_visits(NonZeroU32::new(zero_scan_limit).expect("not zero")),
    );
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation starts");
    let nest = executor.poll_resolve(&mut space).expect("nest").id();
    executor.handle_resolved(&mut space, nest, Value::Obj);
    let bulk = executor.poll_resolve(&mut space).expect("bulk").id();
    executor.handle_resolved(&mut space, bulk, Value::List(ELEMENTS));
    assert!(executor.poll_resolve(&mut space).is_none());
    let alias_scanned = executor.key_bytes_scanned() - base_scanned;
    let response = executor.poll_response().expect("response ready");
    let errors: std::vec::Vec<_> = response
      .errors()
      .map(|error| (error.kind(), error.resource()))
      .collect();
    assert_eq!(
      errors,
      std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits)); ELEMENTS]
    );
    assert_eq!(alias_scanned, 0);
  }

  // 3. Accepted keys are not double-charged: on an empty interner, both a single aliased selection
  //    (insert) and a repeated aliased selection (insert + hit) scale by 2 * byte_units(len) per
  //    occurrence (scan/opening + copy on miss, scan/opening + metered_eq on hit), not 3x.
  let delta = byte_units(ALIAS_LEN) - byte_units(1);

  let single_short = collection_work(ONE_FIELD, "{ x: a }");
  let single_long = collection_work(ONE_FIELD, &std::format!("{{ {alias}: a }}"));
  assert_eq!(single_long - single_short, 2 * delta);

  let repeated_short = collection_work(ONE_FIELD, "{ x: a x: a }");
  let repeated_long = collection_work(ONE_FIELD, &std::format!("{{ {alias}: a {alias}: a }}"));
  assert_eq!(repeated_long - repeated_short, 4 * delta);
}

/// An unreadable response key and an exhausted visit budget remain distinct errors, and the scan
/// stops at the first offending byte or at the budget, whichever arrives first.
#[test]
fn an_unreadable_response_key_and_an_exhausted_budget_stay_distinct() {
  use smear_parser::graphql::ast::Alias;

  fn at_response_key(spelling: &[u8]) -> ExecutableDocument<&[u8]> {
    assembled_document(Selection::Field(Field::new(
      assembled_span(),
      Some(Alias::new(assembled_span(), assembled_name(spelling))),
      assembled_name(b"ok"),
      None,
      None,
      None,
    )))
  }

  fn run_key(
    schema: &Schema,
    spelling: &[u8],
    limit: Option<u32>,
  ) -> (u32, u64, std::vec::Vec<(Kind, Option<crate::Resource>)>) {
    let document = at_response_key(spelling);
    let mut space = Space;
    let limits = match limit {
      Some(limit) => {
        Limits::default().with_max_selection_visits(NonZeroU32::new(limit).expect("not zero"))
      }
      None => Limits::default(),
    };
    let mut executor = Executor::with_limits(schema, &document, limits);
    executor
      .start(&mut space, None, Value::Obj)
      .expect("the operation starts");
    let visits = executor.charges().visits;
    let scanned = executor.key_bytes_scanned();
    let response = executor.poll_response().expect("response ready");
    let errors = response
      .errors()
      .map(|error| (error.kind(), error.resource()))
      .collect();
    (visits, scanned, errors)
  }

  let (schema, _) = compile_against(VARIABLES_SDL, "{ ok }");

  // 1. Rejected at byte 0: both 1-byte and 1024-byte unreadable spellings spend the same visits,
  //    scan 1 byte, and report `ResponseKeyUnreadable`.
  let mut bad_start = std::vec![b'a'; 1_024];
  bad_start[0] = b'1';
  let (short_visits, short_scanned, short_errors) = run_key(&schema, b"1", None);
  assert_eq!(short_errors, std::vec![(Kind::ResponseKeyUnreadable, None)]);
  assert_eq!(short_scanned, 1);

  let (long_visits, long_scanned, long_errors) = run_key(&schema, &bad_start, Some(short_visits));
  assert_eq!(long_errors, std::vec![(Kind::ResponseKeyUnreadable, None)]);
  assert_eq!(long_visits, short_visits);
  assert_eq!(long_scanned, 1);

  // 2. Budget exhausted before byte 0 can be examined (`short_visits - 1` leaves 0 units for the
  //    key scan): reports `ExecutorBudget(SelectionVisits)` with 0 bytes scanned.
  let (_, zero_scanned, zero_errors) = run_key(&schema, &bad_start, Some(short_visits - 1));
  assert_eq!(
    zero_errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits))]
  );
  assert_eq!(zero_scanned, 0);

  // 3. Invalid byte past the first chunk boundary (at index 10): 1 scan unit stops at byte 7 with
  //    `ExecutorBudget`; 2 scan units reach byte 10 and report `ResponseKeyUnreadable`.
  let mut bad_mid = std::vec![b'a'; 1_024];
  bad_mid[10] = b'!';

  let (_, mid_refused_scanned, mid_refused_errors) = run_key(&schema, &bad_mid, Some(short_visits));
  assert_eq!(
    mid_refused_errors,
    std::vec![(Kind::ExecutorBudget, Some(crate::Resource::SelectionVisits))]
  );
  assert_eq!(mid_refused_scanned, 7);

  let (_, mid_bad_scanned, mid_bad_errors) = run_key(&schema, &bad_mid, Some(short_visits + 1));
  assert_eq!(
    mid_bad_errors,
    std::vec![(Kind::ResponseKeyUnreadable, None)]
  );
  assert_eq!(mid_bad_scanned, 11);
}

/// A missing `@skip`/`@include` variable is scanned once during condition evaluation and not
/// re-scanned when `fail_collection` interns it for the diagnostic.
#[test]
fn a_missing_condition_variable_is_scanned_once() {
  use crate::collect::byte_units;

  const NAME_LEN: usize = 1_024;

  let (schema, _) = compile_against(VARIABLES_SDL, "{ ok }");
  let long_name = std::vec![b'a'; NAME_LEN];
  let document = at_a_condition(&long_name);

  // Exact budget up through `metered_variable_key`: 1 op definition + 1 selection + 1 directive +
  // 1 directive argument + `byte_units(NAME_LEN)`, leaving 0 units when `fail_collection` tries
  // to intern the variable name for the error message.
  let exact_scan_limit = 4 + byte_units(NAME_LEN);
  let mut space = Space;
  let mut executor = Executor::with_limits(
    &schema,
    &document,
    Limits::default()
      .with_max_selection_visits(NonZeroU32::new(exact_scan_limit).expect("not zero")),
  );
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation starts");
  assert_eq!(executor.charges().visits, exact_scan_limit);
  assert_eq!(executor.key_bytes_scanned(), NAME_LEN as u64);
  let response = executor.poll_response().expect("response ready");
  let errors: std::vec::Vec<_> = response
    .errors()
    .map(|error| (error.kind(), error.resource(), error.to_string()))
    .collect();
  assert_eq!(errors.len(), 1);
  assert_eq!(errors[0].0, Kind::DirectiveCondition);
  assert_eq!(errors[0].1, None);
  assert!(
    errors[0]
      .2
      .contains("was provided a variable which was not provided a runtime value"),
    "expected shortened missing-variable message, got: {}",
    errors[0].2
  );

  // With ample budget the variable name is still scanned once, and the full name is quoted.
  let mut ample = Executor::new(&schema, &document);
  ample
    .start(&mut space, None, Value::Obj)
    .expect("the operation starts");
  assert_eq!(ample.key_bytes_scanned(), NAME_LEN as u64);
  let response = ample.poll_response().expect("response ready");
  let message = response
    .errors()
    .next()
    .expect("missing variable error")
    .to_string();
  let expected_quote = std::format!("\"${}\"", "a".repeat(NAME_LEN));
  assert!(
    message.contains(&expected_quote),
    "expected full variable name in message, got: {message}"
  );
}

/// Introspection's argument coercion error keeps the value span matched during coercion rather
/// than scanning `field.arguments()` by name a second time.
#[test]
fn an_introspection_argument_error_uses_the_span_captured_at_coercion() {
  struct NonStringVarSpace;

  impl Values for NonStringVarSpace {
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

    fn list_len(&self, _: &Value) -> Option<usize> {
      None
    }

    fn list_item(&mut self, _: &Value, _: usize) -> Value {
      unreachable!("no list in this fixture")
    }

    fn type_name<'a>(&'a self, _: &'a Value) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, value: Value, _: Leaf<'_>) -> Option<Value> {
      Some(value)
    }

    fn variable(&mut self, name: &str) -> Option<Value> {
      (name == "bad").then_some(Value::Obj)
    }
  }

  let (schema, _) = compile_against(ONE_FIELD, "{ a }");
  let field_span = tokora::SimpleSpan::new(2, 30);
  let value_span = tokora::SimpleSpan::new(15, 19);
  let arg_name_reads = ReadCounter::new();

  let arg_name = AlternatingSource::alternating(
    std::vec::Vec::from(&b"name"[..]),
    std::vec::Vec::from(&b"other"[..]),
    arg_name_reads.clone(),
  );
  let arg_value = InputValue::Variable(VariableValue::new(
    value_span,
    Name::new(value_span, AlternatingSource::constant(b"bad")),
  ));
  let inner = SelectionSet::new(
    assembled_span(),
    std::vec![Selection::Field(Field::new(
      assembled_span(),
      None,
      Name::new(assembled_span(), AlternatingSource::constant(b"name")),
      None,
      None,
      None,
    ))]
    .into(),
  );
  let document = ExecutableDocument::new(
    assembled_span(),
    std::vec![Described::new(
      assembled_span(),
      None,
      ExecutableDefinition::Operation(OperationDefinition::Shorthand(SelectionSet::new(
        assembled_span(),
        std::vec![Selection::Field(Field::new(
          field_span,
          None,
          Name::new(field_span, AlternatingSource::constant(b"__type")),
          Some(ArgumentList::new(
            assembled_span(),
            std::vec![Argument::new(
              assembled_span(),
              Name::new(assembled_span(), arg_name),
              arg_value,
            )],
          )),
          None,
          Some(inner),
        ))]
        .into(),
      ))),
    )],
  );

  let mut space = NonStringVarSpace;
  let mut executor = Executor::new(&schema, &document);
  executor
    .start(&mut space, None, Value::Obj)
    .expect("the operation starts");
  assert!(executor.poll_resolve(&mut space).is_none());
  let response = executor.poll_response().expect("response ready");
  let errors: std::vec::Vec<_> = response.errors().collect();
  assert_eq!(errors.len(), 1);
  assert_eq!(errors[0].kind(), Kind::ArgumentCoercion);
  assert_eq!(errors[0].locations(), &[value_span]);
  assert_eq!(arg_name_reads.get(), 1);
}

/// Repeated list rollbacks cannot exceed roughly twice `max_response_slots` in attempted
/// inner-list elements, even when `max_selection_visits` is already exhausted.
#[test]
fn list_rollback_stops_repeated_collections_once_given_back_exceeds_slot_ceiling() {
  const OUTER_LEN: usize = 16;
  const INNER_LEN: usize = 32;
  const MAX_VISITS: u32 = 6;
  // Root (1) + `xs` (1) + outer index 0 (1) + 30 inner elements = 33 slots; element 30 of inner
  // list 0 triggers rollback (`given_back = 30 <= 33`). Outer index 1 pushes slot 3 + 29 inner
  // elements = 33 slots; element 29 triggers rollback (`given_back = 59 > 33`). From outer index 2
  // onward, `given_back > MAX_SLOTS` refuses each inner list on entry before fetching element 0.
  const MAX_SLOTS: u32 = 33;

  #[derive(Clone, Copy, Debug)]
  enum NestedVal {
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
    type Value = NestedVal;

    fn is_null(&self, _: &NestedVal) -> bool {
      false
    }

    fn as_bool(&self, _: &NestedVal) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a NestedVal) -> Option<&'a str> {
      None
    }

    fn list_len(&self, value: &NestedVal) -> Option<usize> {
      match value {
        NestedVal::OuterList => Some(OUTER_LEN),
        NestedVal::InnerList => Some(INNER_LEN),
        NestedVal::Root | NestedVal::Row => None,
      }
    }

    fn list_item(&mut self, value: &NestedVal, _: usize) -> NestedVal {
      match value {
        NestedVal::OuterList => {
          self.outer_items_fetched += 1;
          NestedVal::InnerList
        }
        NestedVal::InnerList => {
          self.inner_items_fetched += 1;
          NestedVal::Row
        }
        NestedVal::Root | NestedVal::Row => unreachable!("only lists have elements"),
      }
    }

    fn type_name<'a>(&'a self, _: &'a NestedVal) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, value: NestedVal, _: Leaf<'_>) -> Option<NestedVal> {
      Some(value)
    }

    fn variable(&mut self, _: &str) -> Option<NestedVal> {
      None
    }
  }

  let (schema, document) = compile_against(
    "type Query { xs: [[Row]] } type Row { k: Int }",
    "{ xs { k } }",
  );
  let limits = Limits::new()
    .with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap())
    .with_max_selection_visits(NonZeroU32::new(MAX_VISITS).unwrap());

  let mut space = CountingSpace {
    outer_items_fetched: 0,
    inner_items_fetched: 0,
  };
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, NestedVal::Root)
    .expect("operation starts under six-visit budget");

  let mut resolved_fields = 0usize;
  while let Some(req) = executor.poll_resolve(&mut space) {
    resolved_fields += 1;
    let id = req.id();
    assert_eq!(req.name(), "xs");
    executor.handle_resolved(&mut space, id, NestedVal::OuterList);
  }

  assert_eq!(resolved_fields, 1);
  // Outer index 0 rolls back 30 inner slots (`given_back = 30 <= 33`); outer index 1 rolls back
  // 29 inner slots (`given_back = 59 > 33`). Behind outer index 1, the enclosing list observes
  // `rollback_exhausted()`, restores its two outer slots (`given_back = 61`), and fails `xs`.
  assert_eq!(space.outer_items_fetched, 2);
  assert_eq!(space.inner_items_fetched, 59);
  assert_eq!(executor.split_ref().1.given_back, 61);

  let response = executor.poll_response().expect("response is ready");
  let slot_budget_errors = response
    .errors()
    .filter(|err| {
      err.kind() == Kind::ExecutorBudget && err.resource() == Some(crate::Resource::ResponseSlots)
    })
    .count();
  assert_eq!(response.error_count(), 1);
  assert_eq!(slot_budget_errors, 1);
  let xs_is_null = match response.data() {
    Node::Object(mut fields) => matches!(fields.next(), Some((_, Node::Null))),
    _ => false,
  };
  assert!(xs_is_null, "outer list `xs` should be nulled on rollback");

  // `reset` clears `given_back`, so reusing the executor for a second operation reproduces the
  // exact same attempt count rather than carrying the prior operation's rollback total.
  let mut second_space = CountingSpace {
    outer_items_fetched: 0,
    inner_items_fetched: 0,
  };
  executor
    .start(&mut second_space, None, NestedVal::Root)
    .expect("second operation starts cleanly");
  while let Some(req) = executor.poll_resolve(&mut second_space) {
    let id = req.id();
    executor.handle_resolved(&mut second_space, id, NestedVal::OuterList);
  }
  assert_eq!(second_space.outer_items_fetched, 2);
  assert_eq!(second_space.inner_items_fetched, 59);
}

/// Repeated object-expansion rollbacks inside a single outer list stop expanding once `given_back`
/// crosses `max_response_slots`, keeping total positions built within about three times the
/// ceiling, and the widened counter remains effective at `u32::MAX`.
#[test]
fn object_list_rollbacks_are_bounded_by_max_response_slots() {
  const MAX_SLOTS: u32 = 100;
  const FIELDS: usize = 98;

  #[derive(Clone, Copy, Debug)]
  enum ObjListVal {
    Root,
    List(usize),
    Thing,
  }

  struct ObjListSpace {
    items_fetched: usize,
  }

  impl Values for ObjListSpace {
    type Value = ObjListVal;

    fn is_null(&self, _: &ObjListVal) -> bool {
      false
    }

    fn as_bool(&self, _: &ObjListVal) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a ObjListVal) -> Option<&'a str> {
      None
    }

    fn list_len(&self, value: &ObjListVal) -> Option<usize> {
      match value {
        ObjListVal::List(len) => Some(*len),
        ObjListVal::Root | ObjListVal::Thing => None,
      }
    }

    fn list_item(&mut self, value: &ObjListVal, _: usize) -> ObjListVal {
      match value {
        ObjListVal::List(_) => {
          self.items_fetched += 1;
          ObjListVal::Thing
        }
        ObjListVal::Root | ObjListVal::Thing => unreachable!("only lists have elements"),
      }
    }

    fn type_name<'a>(&'a self, _: &'a ObjListVal) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, value: ObjListVal, _: Leaf<'_>) -> Option<ObjListVal> {
      Some(value)
    }

    fn variable(&mut self, _: &str) -> Option<ObjListVal> {
      None
    }
  }

  let mut sdl = std::string::String::from("type Query { xs: [Thing] } type Thing {");
  let mut query = std::string::String::from("{ xs {");
  for i in 0..FIELDS {
    sdl.push_str(&std::format!(" f{i}: Int"));
    query.push_str(&std::format!(" f{i}"));
  }
  sdl.push_str(" }");
  query.push_str(" } }");

  let (schema, document) = compile_against(&sdl, &query);
  let limits = Limits::new().with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap());

  // Case 1: 98 nullable objects in one outer list.
  // Element 0 expands 97 children and restores them (`given_back = 97 <= 100`).
  // Element 1 expands 96 children and restores them (`given_back = 193 > 100`).
  // Behind element 1, the enclosing list observes `rollback_exhausted()`, restores elements 0 and
  // 1 (`given_back = 195`), and fails `xs` with one error without fetching elements 2..97.
  let mut space = ObjListSpace { items_fetched: 0 };
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, ObjListVal::Root)
    .expect("operation starts cleanly");
  while let Some(req) = executor.poll_resolve(&mut space) {
    let id = req.id();
    assert_eq!(req.name(), "xs");
    executor.handle_resolved(&mut space, id, ObjListVal::List(98));
  }

  assert_eq!(space.items_fetched, 2);
  assert_eq!(executor.split_ref().1.given_back, 195);
  assert_eq!(executor.split_ref().1.slots.len(), 2);
  let total_built = executor.split_ref().1.slots.len() as u64 + executor.split_ref().1.given_back;
  assert_eq!(total_built, 197);
  assert!(total_built < u64::from(MAX_SLOTS) * 3);

  let response = executor.poll_response().expect("response is ready");
  assert_eq!(response.error_count(), 1);
  let err = response.errors().next().expect("budget error");
  assert_eq!(err.kind(), Kind::ExecutorBudget);
  assert_eq!(err.resource(), Some(crate::Resource::ResponseSlots));

  // Case 2: a 1,000-element outer list stops at element 1 in the exact same way.
  let mut long_space = ObjListSpace { items_fetched: 0 };
  executor
    .start(&mut long_space, None, ObjListVal::Root)
    .expect("second operation starts cleanly");
  while let Some(req) = executor.poll_resolve(&mut long_space) {
    let id = req.id();
    executor.handle_resolved(&mut long_space, id, ObjListVal::List(1_000));
  }
  assert_eq!(long_space.items_fetched, 2);
  assert_eq!(executor.split_ref().1.given_back, 195);
  assert_eq!(executor.split_ref().1.slots.len(), 2);
  let long_response = executor.poll_response().expect("response is ready");
  assert_eq!(long_response.error_count(), 1);
  let err = long_response.errors().next().expect("budget error");
  assert_eq!(err.kind(), Kind::ExecutorBudget);
  assert_eq!(err.resource(), Some(crate::Resource::ResponseSlots));

  // Widened `u64` accounting stays effective even at `max_response_slots == u32::MAX`.
  let max_limits = Limits::new().with_max_response_slots(NonZeroU32::MAX);
  let mut max_executor: Executor<'_, &str, ObjListSpace> =
    Executor::with_limits(&schema, &document, max_limits);
  let (_, state) = max_executor.split();
  state.given_back = u64::from(u32::MAX);
  assert!(!state.rollback_exhausted());
  state.given_back = u64::from(u32::MAX) + 1;
  assert!(state.rollback_exhausted());
}

/// Five nested nullable lists cannot accumulate one full rollback per level; total positions
/// built stay strictly under three times `max_response_slots`.
#[test]
fn nested_lists_rollbacks_stay_under_three_times_slot_ceiling() {
  const MAX_SLOTS: u32 = 100;
  const LIST_LEN: usize = 100;

  #[derive(Clone, Copy, Debug)]
  enum DeepVal {
    Root,
    List(u8),
    Null,
  }

  struct DeepSpace {
    items_fetched: usize,
  }

  impl Values for DeepSpace {
    type Value = DeepVal;

    fn is_null(&self, value: &DeepVal) -> bool {
      matches!(value, DeepVal::Null)
    }

    fn as_bool(&self, _: &DeepVal) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a DeepVal) -> Option<&'a str> {
      None
    }

    fn list_len(&self, value: &DeepVal) -> Option<usize> {
      match value {
        DeepVal::List(_) => Some(LIST_LEN),
        DeepVal::Root | DeepVal::Null => None,
      }
    }

    fn list_item(&mut self, value: &DeepVal, index: usize) -> DeepVal {
      self.items_fetched += 1;
      match value {
        DeepVal::List(depth) if *depth > 1 && index == 0 => DeepVal::List(*depth - 1),
        DeepVal::List(_) => DeepVal::Null,
        DeepVal::Root | DeepVal::Null => unreachable!("only lists have elements"),
      }
    }

    fn type_name<'a>(&'a self, _: &'a DeepVal) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, value: DeepVal, _: Leaf<'_>) -> Option<DeepVal> {
      Some(value)
    }

    fn variable(&mut self, _: &str) -> Option<DeepVal> {
      None
    }
  }

  let (schema, document) = compile_against("type Query { xs: [[[[[String]]]]] }", "{ xs }");
  let limits = Limits::new().with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap());
  let mut space = DeepSpace { items_fetched: 0 };
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, DeepVal::Root)
    .expect("operation starts cleanly");
  while let Some(req) = executor.poll_resolve(&mut space) {
    let id = req.id();
    assert_eq!(req.name(), "xs");
    executor.handle_resolved(&mut space, id, DeepVal::List(5));
  }

  // Depth 1 rolls back 94 (`given_back = 94 <= 100`); depth 2 rolls back 95 (`given_back = 189
  // > 100`); depths 3, 4, and 5 each observe `rollback_exhausted()` immediately behind element 0
  // and roll back 1 slot apiece (`given_back = 192`, live slots = 2, total built = 194 < 300).
  assert_eq!(space.items_fetched, 192);
  assert_eq!(executor.split_ref().1.given_back, 192);
  assert_eq!(executor.split_ref().1.slots.len(), 2);
  let total_built = executor.split_ref().1.slots.len() as u64 + executor.split_ref().1.given_back;
  assert_eq!(total_built, 194);
  assert!(total_built < u64::from(MAX_SLOTS) * 3);

  let response = executor.poll_response().expect("response is ready");
  assert_eq!(response.error_count(), 1);
  let err = response.errors().next().expect("budget error");
  assert_eq!(err.kind(), Kind::ExecutorBudget);
  assert_eq!(err.resource(), Some(crate::Resource::ResponseSlots));
  let xs_is_null = match response.data() {
    Node::Object(mut fields) => matches!(fields.next(), Some((_, Node::Null))),
    _ => false,
  };
  assert!(xs_is_null, "outer list `xs` should be nulled");
}
