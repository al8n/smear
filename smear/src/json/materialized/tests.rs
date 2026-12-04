//! The value walk's gates: a value's depth on the native stack, which is survived, and on the heap,
//! which is counted, and what the walk answers when the allocator says no.
//!
//! # Why these are here and the writer's are not
//!
//! They were the fourth section of the JSON writer's unit tests while the writer was this crate's
//! module. The writer moved into `graphql-proto`, and the value walk stayed here, because
//! `materialized-numbers` is this crate's feature, so its gates stay beside it. The writer's own
//! gates — the escaping map, the cooking walks, the line and column arithmetic, and the three costs
//! a remote client chooses for a response — are `graphql_proto::json`'s.
//!
//! # Why a fourth axis, when the third said the list was closed
//!
//! It was closed over the wrong extent. The table in `json::response`'s header enumerated every
//! buffer THAT FILE grows and called the enumeration exhaustive; the defect that survived it grew
//! the NATIVE STACK, in a SIBLING MODULE, on a subject the response's own depth does not describe.
//! An axis list is only as good as the set of functions it is crossed with, and the census was
//! {heap} × {json::response} while the defect was at {native stack} × {json::materialized}.
//!
//! So the enumeration these gates stand for is the product, and it is in the writer's header,
//! where both modules are named. What is here is the pair of gates the product's fourth cell
//! needs: a value's depth on the native stack, which is survived, and a value's depth on the heap,
//! which is counted.
//!
//! # And why the allocation reading is not the one that sees the defect
//!
//! Said plainly so that nobody reads it as the gate for the recursion: the recursion allocated
//! NOTHING. Its whole cost was native frames. The allocation reading below is a gate on the
//! structure that REPLACED it — the frames must grow geometrically and not once per level — which is
//! the same relationship the response walk's frame-stack gate has to its native-stack gate, one
//! subject over. The gate that fails on the recursion is the small-stack one below, and it fails
//! LOUDLY: it does not assert anything at all — it aborts, the way the defect did.
//!
//! # The instrument
//!
//! A counting allocator that can say no, which is `graphql-proto`'s own shape again: a test binary
//! has one `#[global_allocator]`, a library test cannot import one from another crate, and this
//! crate's library tests are these.

use core::fmt;

use smear_lexer::tokora::{Parse as _, Parser, span::AsSpan};
use smear_parser::graphql::{
  GraphQL,
  ast::materialized as tree,
  error::GraphqlErrors,
  syntactic::{GraphqlLexer, value::materialized::const_value},
};

use crate::json::{Error, Json, WriteJson};

// ---------------------------------------------------------------------------------------------
// the instrument: a counting allocator that can say no
// ---------------------------------------------------------------------------------------------

thread_local! {
  /// Allocating events on this thread, whoever made them.
  static ALLOCATED: core::cell::Cell<u64> = const { core::cell::Cell::new(0) };
  /// The size at and above which [`Counting`] answers a request on this thread with null.
  ///
  /// Thread-local and not a global, because the harness runs these tests in parallel and a global
  /// switch would refuse whatever a neighbour happened to be doing.
  static REFUSE_AT_LEAST: core::cell::Cell<usize> = const { core::cell::Cell::new(usize::MAX) };
}

/// A pass-through global allocator that tallies every allocating event on the calling thread.
///
/// `realloc` counts, and counts as one event: geometric growth is mostly `realloc`, so an allocator
/// that forwarded it silently would report the defect this instrument exists for as one
/// allocation.
///
/// **Nothing may panic while a refusal is armed.** Rust's panic machinery allocates, so a panic
/// inside the window meets a refusal inside the code handling the first one. Every fixture here
/// arms immediately before the call under test, disarms immediately after, and asserts afterwards.
struct Counting;

// SAFETY: every method forwards to `System` with the layout it was given, unchanged, and returns
// exactly what `System` returned — or, when this thread has armed a refusal at or below the
// requested size, returns null without calling `System` at all, which `GlobalAlloc` defines as the
// answer for a request that cannot be served. A refused `realloc` therefore leaves the block it was
// given untouched and still the caller's. The tally and the threshold are `Cell`s in thread-local
// storage, reached through `try_with` so that an allocation made while that storage is being set
// up or torn down is left uncounted and unrefused rather than re-entering it.
unsafe impl core::alloc::GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: core::alloc::Layout) -> *mut u8 {
    allocate();
    if refused(layout.size()) {
      return core::ptr::null_mut();
    }
    unsafe { std::alloc::System.alloc(layout) }
  }

  unsafe fn alloc_zeroed(&self, layout: core::alloc::Layout) -> *mut u8 {
    allocate();
    if refused(layout.size()) {
      return core::ptr::null_mut();
    }
    unsafe { std::alloc::System.alloc_zeroed(layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: core::alloc::Layout, new_size: usize) -> *mut u8 {
    allocate();
    if refused(new_size) {
      return core::ptr::null_mut();
    }
    unsafe { std::alloc::System.realloc(ptr, layout, new_size) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: core::alloc::Layout) {
    unsafe { std::alloc::System.dealloc(ptr, layout) }
  }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// Records one allocating event.
fn allocate() {
  let _ = ALLOCATED.try_with(|allocated| allocated.set(allocated.get() + 1));
}

/// Returns how many allocating events this thread has caused.
fn allocations() -> u64 {
  ALLOCATED.with(core::cell::Cell::get)
}

/// Answers whether this thread has armed a refusal that covers a request of `size`.
fn refused(size: usize) -> bool {
  REFUSE_AT_LEAST
    .try_with(|threshold| size >= threshold.get())
    .unwrap_or(false)
}

/// Makes every allocation request of `size` bytes or more on this thread answer with null, until
/// [`allow_allocations`] puts it back.
fn refuse_allocations_of_at_least(size: usize) {
  REFUSE_AT_LEAST.with(|threshold| threshold.set(size));
}

/// Puts this thread's allocator back.
fn allow_allocations() {
  REFUSE_AT_LEAST.with(|threshold| threshold.set(usize::MAX));
}

/// A sink that allocates nothing, so every allocating event the counter sees is the walk's.
struct Void;

impl fmt::Write for Void {
  fn write_str(&mut self, _: &str) -> fmt::Result {
    Ok(())
  }
}

/// Runs `f` on a thread whose stack is `stack` bytes, so that spending more than that is fatal.
///
/// A walk that recurses spends some `c` bytes of native stack per level, so `N` levels need `N × c`
/// bytes and overflow a stack of `S` bytes whenever `c` exceeds `S / N`. Read the other way round:
/// **a walk that is written through `N` levels on `S` bytes spent fewer than `S / N` bytes per
/// level, whatever its frame layout, its inlining or the build profile.** An overflow does not
/// unwind — it aborts the whole test binary with `SIGABRT` — so there is no assertion to write,
/// nothing to read off, and no way for the failure to come out looking like a pass.
fn on_a_small_stack<T: Send>(stack: usize, f: impl FnOnce() -> T + Send) -> T {
  std::thread::scope(|scope| {
    std::thread::Builder::new()
      .stack_size(stack)
      .spawn_scoped(scope, f)
      .expect("a thread")
      .join()
      .expect("the walk panicked on the small stack")
  })
}

// ---------------------------------------------------------------------------------------------
// the fixtures
// ---------------------------------------------------------------------------------------------

/// The value tree these fixtures are built at.
///
/// **The width is arbitrary here and named once so that it reads that way.** What this module
/// measures is the *walk* — native frames, heap frames, what happens when the allocator says no —
/// and a walk over a list of lists never reaches an `Int` leaf at all. Either width would give the
/// same numbers; `i64` is the one the response writer's string branch is reachable at, so it is
/// the less trivial of the two to have chosen.
type ConstInputValue<S> = tree::ConstInputValue<S, i64>;
type ConstList<S> = tree::ConstList<S, i64>;

/// One value, parsed from the GraphQL literal that spells it.
fn leaf(literal: &'static str) -> ConstInputValue<&'static str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ConstInputValue<&'static str>,
    GraphqlErrors<&'static str>,
    _,
    GraphQL,
  >(const_value::<_, _, i64>)
  .parse_str(literal)
  .expect("the fixture is a constant GraphQL value")
}

/// A value `depth` lists deep with a `null` at the bottom.
///
/// **Built by wrapping and not by parsing**, and that is the finding rather than a convenience:
/// the parser has a nesting ceiling and is itself a recursive descent, so a literal this deep
/// would be refused before it could be built. `ConstList::new` is public, the variant is public,
/// and a driver's value does not come from this crate's parser at all — it comes from whatever
/// the driver resolved. Nothing between that constructor and the sink has ever looked at how
/// deep the result is.
fn deep(depth: usize) -> ConstInputValue<&'static str> {
  let mut value = leaf("null");
  let span = *value.as_span();
  for _ in 0..depth {
    value = ConstInputValue::List(ConstList::new(span, std::vec![value].into()));
  }
  value
}

/// Releases a fixture, which is now the ordinary thing to do with one.
///
/// # It used to take the value apart a level at a time, and that is the finding
///
/// `ConstInputValue`'s **derived** `Drop` glue recursed, so letting one of these fixtures fall
/// out of scope aborted the process at a depth well below the ones measured here — whether or
/// not the writer was ever called. Every fixture in this module therefore had to dismantle what
/// it built, and the comment that said so named the repair it was waiting for.
///
/// That repair landed: the tree carries a hand-written `Drop` that moves its children onto a
/// heap worklist, so releasing a value nested the way the grammar nests one spends a constant
/// native stack at any depth — which is what these fixtures are. (A value nested through a
/// caller-instantiated source type is a different shape and still aborts; `al8n/smear#176`, and
/// nothing here builds one.) **This function dropping its argument on the floor is the gate**,
/// and it is kept rather than inlined at the three call sites because a `dismantle` that went
/// back to being needed is the thing to notice.
fn dismantle(value: ConstInputValue<&'static str>) {
  drop(value);
}

// ---------------------------------------------------------------------------------------------
// the heap: the frames double rather than crawl
// ---------------------------------------------------------------------------------------------

/// The shallower of the two depths the allocation counts are taken at.
const SHALLOW: usize = 64;

/// The deeper one, sixteen times further down — the response walk's pair, kept the same so the
/// two subjects' numbers can be read side by side.
const DEEP: usize = 1024;

/// Allocating events one write of a `depth`-deep value costs.
fn allocated(depth: usize) -> u64 {
  let value = deep(depth);
  let mut sink = Void;
  let before = allocations();
  value
    .write_json(&mut Json::new(&mut sink))
    .expect("a value the allocator has room for is writable");
  let cost = allocations() - before;
  dismantle(value);
  cost
}

/// The frames a value walk grows are its only allocation, and they double rather than crawl.
///
/// # What this can and cannot see
///
/// It cannot see the defect it was written beside — a recursive walk allocates **zero** and
/// passes every bound below. What it pins is the structure that replaced the recursion, on the
/// axis the replacement moved the cost onto, which is exactly the relationship the response walk's
/// `the_frame_stack_is_one_allocation_however_deep_the_response` has to that walk.
///
/// The bound is logarithmic and not the constant the response walk gets, because the reservation
/// here cannot be exact: nothing recorded a value's depth and measuring one costs a walk with the
/// same stack. `json::materialized`'s header argues that at length. Measured on this tree: **5**
/// at depth 64 and **9** at depth 1 024. Measured with `try_reserve` replaced by
/// `try_reserve_exact(1)` — the reservation that is exact and therefore per level: **64** and
/// **1 024**.
#[test]
fn a_value_walks_frames_are_the_only_thing_it_allocates() {
  // A scalar opens no container, and `Vec::new` does not allocate — so the overwhelmingly common
  // leaf, the one a schema without a composite custom scalar has, costs nothing at all. Without
  // this the bound below could be met by a walk that allocated once for every value.
  for scalar in ["null", "true", r#""text""#, "1", "1.5", "ENUM"] {
    let value = leaf(scalar);
    let mut sink = Void;
    let before = allocations();
    value
      .write_json(&mut Json::new(&mut sink))
      .expect("writable");
    assert_eq!(
      allocations() - before,
      0,
      "writing the scalar {scalar} went to the allocator"
    );
  }

  for depth in [SHALLOW, DEEP] {
    // A doubling sequence from an empty `Vec`, plus room for the first request being for more
    // than one frame. Linear growth is `depth`, which no slack on a logarithm reaches.
    let bound = u64::from(depth.ilog2()) + 2;
    let cost = allocated(depth);
    assert!(
      cost <= bound,
      "writing a value {depth} lists deep cost {cost} allocating events against a bound of \
       {bound}; the frames are being grown once per level rather than doubled"
    );
    // And the counter is attached: a container cannot be opened on an empty stack without the
    // allocator being asked once, so a zero here is an instrument that sees nothing, under which
    // every bound above would pass.
    assert!(
      cost >= 1,
      "writing a value {depth} lists deep registered no allocating event; the counting \
       allocator is not the one this binary runs on"
    );
  }
}

// ---------------------------------------------------------------------------------------------
// the native stack: survived, not read
// ---------------------------------------------------------------------------------------------

/// The stack the value walk is written on: 512 KiB.
///
/// What it is sized from is on [`a_value_deeper_than_the_old_abort_writes_on_a_small_stack`].
const SMALL_STACK: usize = 512 * 1024;

/// How deep the survival gate's fixture is.
///
/// Deep enough that [`SMALL_STACK`] leaves less than a return address per level — more than
/// 131 072 levels for a four-byte pointer, 65 536 for an eight-byte one — and no deeper than the
/// fixture stays cheap to build, write and release on every run: measured, 200 000 levels take
/// about 70 ms in debug.
const PAST_THE_OLD_ABORT: usize = 200_000;

// A call saves its return address, which is a pointer wide, so no recursion spends less than
// that per level. The stack has to leave less than that per level of the fixture for surviving
// it to rule a recursion out, whatever the pointer width.
const _: () = assert!(
  SMALL_STACK < PAST_THE_OLD_ABORT * core::mem::size_of::<usize>(),
  "the fixture is no longer deep enough for its stack to rule a recursion out: the stack leaves \
   at least a return address per level"
);

/// A value far past the depth the recursion died at is built, written and released on a stack too
/// small for any recursion.
///
/// **The gate that fails the way the defect did**, and the only one this module has for the
/// native stack. A walk that recursed does not fail it — it aborts the whole test binary with
/// `SIGABRT`, which is the same signal the finding is about and is not a failure any assertion
/// can be written to be kinder about.
///
/// # What surviving proves
///
/// The fixture is [`PAST_THE_OLD_ABORT`] = 200 000 levels, built, written and released on
/// [`SMALL_STACK`] = 524 288 bytes, so a walk that survives spent fewer than 524 288 / 200 000 =
/// 2.62 bytes of native stack per level, whatever its frame layout. **No recursion spends that
/// little**: a call saves its return address, which is a pointer wide, and the assertion above
/// holds this arithmetic to that. Measured, the recursion this was checked against — `write_json`
/// planted as a recursive function over the same tree — spends 288 bytes per level in debug and
/// 128 in release, which is 110 and 49 times the bound, and aborts here in both. Building and
/// releasing the fixture are inside the same window, so a release that recursed fails it the
/// same way.
#[test]
fn a_value_deeper_than_the_old_abort_writes_on_a_small_stack() {
  let written = on_a_small_stack(SMALL_STACK, || {
    let value = deep(PAST_THE_OLD_ABORT);
    let mut out = String::new();
    value
      .write_json(&mut Json::new(&mut out))
      .expect("writable");
    dismantle(value);
    out
  });

  // And it is the right response and not merely a response: the surviving process is the
  // finding, but a walk that survived by stopping early would be a different defect at the same
  // signal.
  assert_eq!(written.len(), 2 * PAST_THE_OLD_ABORT + 4);
  let (open, rest) = written.split_at(PAST_THE_OLD_ABORT);
  let (leaf, close) = rest.split_at(4);
  assert!(open.bytes().all(|byte| byte == b'['), "{}", &open[..8]);
  assert_eq!(leaf, "null");
  assert!(close.bytes().all(|byte| byte == b']'), "{}", &close[..8]);
}

// ---------------------------------------------------------------------------------------------
// the door: what the walk answers when the allocator says no
// ---------------------------------------------------------------------------------------------

/// The size, in bytes, at and above which the armed allocator answers no.
///
/// Small enough that the fixture's frames are a request over it, and large enough that nothing
/// incidental is: the fixture writes into [`Void`], which allocates nothing.
const REFUSE_AT: usize = 4096;

/// Writes a 4 096-deep value with the allocator refusing any single request of `refuse_at` bytes
/// or more.
///
/// Straight through the trait, so the frames are the only request there is, and the refusal is not
/// a coincidence of one platform's layout: a frame holds a slice cursor, so it cannot be under two
/// words, and 4 096 of them are at least sixteen times the threshold. Nothing else in the window
/// asks the allocator for anything.
fn a_value_the_allocator_may_refuse(refuse_at: usize) -> Result<(), Error> {
  let value = deep(4096);
  let mut sink = Void;
  refuse_allocations_of_at_least(refuse_at);
  let outcome = value.write_json(&mut Json::new(&mut sink));
  allow_allocations();
  dismantle(value);
  outcome
}

/// The value walk's frames answer a refusal with [`Error::Allocation`], and the process lives.
///
/// The value walk's row of the writer's door gate,
/// `graphql_proto::json`'s `every_buffer_the_writer_grows_refuses_rather_than_aborts`, which is
/// where the argument for the instrument is: a count cannot tell `try_reserve` from `push`, so the
/// reading is that the call *returned at all*. **Both directions, because one of them is not a
/// reading**: a fixture that returned [`Error::Allocation`] for a reason of its own would satisfy
/// the armed half alone.
#[test]
fn the_value_walks_frames_refuse_rather_than_abort() {
  let armed = a_value_the_allocator_may_refuse(REFUSE_AT);
  let unarmed = a_value_the_allocator_may_refuse(usize::MAX);
  assert_eq!(
    armed,
    Err(Error::Allocation),
    "with the allocator refusing, the value walk's frames did not come back as a refusal"
  );
  assert_eq!(
    unarmed,
    Ok(()),
    "with the allocator answering, the same value is still not writable, so the refusal beside \
     it is not about the allocator"
  );
}
