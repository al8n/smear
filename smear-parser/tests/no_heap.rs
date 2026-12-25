//! A tree lies in the memory that its caller names, and nothing of it on the heap of the program.
//!
//! Every call to the heap on this thread is counted, and so is every block of an arena. The texts below
//! hold each kind of node that takes memory. Each is parsed into an arena of every size, from nothing
//! to enough: either there is the whole tree, or the parse stops with `Halt::Memory`. Nothing else
//! happens, the heap is never asked, and to release the tree gives back each block and asks for none.
//!
//! It counts through a global allocator, so it is a test binary of its own.

#![cfg(all(feature = "std", any(feature = "graphql", feature = "graphqlx")))]

use core::{
  alloc::{AllocError, Allocator, Layout},
  cell::{Cell, UnsafeCell},
  fmt::Debug,
  mem::MaybeUninit,
  ptr::NonNull,
};
use std::alloc::{GlobalAlloc, System};

use smear_lexer::tk::{Failure, Halt};

// ── the heap of the program, counted ──

thread_local! {
  static CALLS: Cell<u64> = const { Cell::new(0) };
}

struct Counting;

fn count() {
  // While the thread's locals are made or dropped there is nothing to count with.
  let _ = CALLS.try_with(|calls| calls.set(calls.get() + 1));
}

// SAFETY: everything is the system's.
unsafe impl GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    count();
    // SAFETY: the caller's promise.
    unsafe { System.alloc(layout) }
  }

  unsafe fn realloc(&self, piece: *mut u8, layout: Layout, size: usize) -> *mut u8 {
    count();
    // SAFETY: the caller's promise.
    unsafe { System.realloc(piece, layout, size) }
  }

  unsafe fn dealloc(&self, piece: *mut u8, layout: Layout) {
    count();
    // SAFETY: the caller's promise.
    unsafe { System.dealloc(piece, layout) }
  }
}

#[global_allocator]
static HEAP: Counting = Counting;

/// What `f` gives, which does nothing with the heap.
fn without_the_heap<T>(what: &str, f: impl FnOnce() -> T) -> T {
  let before = CALLS.with(Cell::get);
  let out = f();
  let calls = CALLS.with(Cell::get) - before;
  assert_eq!(calls, 0, "{what} called the heap");
  out
}

// ── an arena ──

const ARENA: usize = 1 << 17;

/// A block that is given out piece by piece, and is whole again when it is reset.
struct Arena {
  block: UnsafeCell<MaybeUninit<[u128; ARENA / 16]>>,
  used: Cell<usize>,
  size: Cell<usize>,
  /// How many pieces were given out, and how many are.
  given: Cell<usize>,
  live: Cell<usize>,
}

impl Arena {
  fn new() -> Box<Self> {
    Box::new(Self {
      block: UnsafeCell::new(MaybeUninit::uninit()),
      used: Cell::new(0),
      size: Cell::new(ARENA),
      given: Cell::new(0),
      live: Cell::new(0),
    })
  }

  /// All of it is free again, and `size` bytes may be used.
  fn reset(&mut self, size: usize) {
    self.used.set(0);
    self.size.set(size.min(ARENA));
    self.given.set(0);
    self.live.set(0);
  }
}

// SAFETY: no two pieces overlap, and all are there for as long as the arena is lent. It is reset only
// when it is not.
unsafe impl Allocator for &Arena {
  fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
    let start = self.used.get().next_multiple_of(layout.align());
    let end = start + layout.size();
    if end > self.size.get() || layout.align() > 16 {
      return Err(AllocError);
    }
    self.used.set(end);
    self.given.set(self.given.get() + 1);
    self.live.set(self.live.get() + 1);
    let block = NonNull::new(self.block.get().cast::<u8>()).ok_or(AllocError)?;
    // SAFETY: `start` lies in the block.
    let piece = unsafe { block.add(start) };
    Ok(NonNull::slice_from_raw_parts(piece, layout.size()))
  }

  unsafe fn deallocate(&self, _: NonNull<u8>, _: Layout) {
    self.live.set(self.live.get() - 1);
  }
}

/// Every size of the arena that is worth a run: each at first, and later one of a few.
fn sizes(needed: usize) -> impl Iterator<Item = usize> {
  let step = if cfg!(miri) { 997 } else { 1 + needed / 4_000 };
  (0..needed).step_by(step)
}

/// Holds one production over one text to what the head of this file says.
macro_rules! hold {
  ($text:expr, $syntactic:ident::$production:ident, $limits:expr) => {{
    let text: &str = $text;
    let what = concat!(stringify!($production), " of a tree in an arena");
    let expected = match $syntactic::parse($syntactic::$production, text) {
      Ok(tree) => shown(&tree),
      Err(errors) => panic!("{what}: {errors:?}"),
    };
    let mut arena = Arena::new();
    let mut run = |size: usize| {
      arena.reset(size);
      let lent = &*arena;
      let out = without_the_heap(what, || {
        $syntactic::parse_in($syntactic::$production, text, $limits, lent)
      });
      let (used, given) = (lent.used.get(), lent.given.get());
      let out = match out {
        Ok(tree) => {
          let shown = shown(&tree);
          without_the_heap(what, || drop(tree));
          assert_eq!(
            lent.given.get(),
            given,
            "{what}: its release asked for memory"
          );
          Ok(shown)
        }
        Err(Failure::Halt(halt)) => Err(halt),
        Err(Failure::Error(error)) => panic!("{what}, over {size} bytes: {error:?}"),
      };
      assert_eq!(
        lent.live.get(),
        0,
        "{what}: over {size} bytes a block is not given back"
      );
      (out, used)
    };
    let (out, needed) = run(ARENA);
    assert_eq!(out.as_ref(), Ok(&expected));
    let mut stops = 0;
    for size in sizes(needed) {
      match run(size).0 {
        Ok(tree) => assert_eq!(tree, expected, "{what}, over {size} bytes"),
        Err(Halt::Memory { .. }) => stops += 1,
        Err(halt) => panic!("{what}, over {size} bytes: {halt:?}"),
      }
    }
    assert!(stops > 0, "{what}: {needed} bytes are needed");
    assert_eq!(run(needed).0.as_ref(), Ok(&expected));
  }};
}

/// The tree as a text, without the names of types: a `PhantomData` is printed with its own, and that
/// has the allocator in it.
fn shown(tree: &impl Debug) -> String {
  let text = format!("{tree:?}");
  let mut parts = text.split("PhantomData<");
  let mut out = String::from(parts.next().unwrap_or_default());
  for part in parts {
    let mut depth = 1;
    let end = part.find(|c| {
      depth += i32::from(c == '<') - i32::from(c == '>');
      depth == 0
    });
    out.push_str(&part[end.expect("a type's name ends")..]);
  }
  out
}

#[cfg(feature = "graphql")]
mod graphql {
  use smear_lexer::limits::SyntacticLimits;
  use smear_parser::graphql::syntactic;

  use super::*;

  const EXECUTABLE: &str = r#"
    query Q($a: [[Int!]!] = [[1, -2], []], $b: P = {x: 1.5, y: [{z: "s"}, E], w: null} @v) @d(n: 1) {
      one: field(a: $a, o: {l: [1, {k: [[], [true]]}], m: {n: {}}}, last: "x") @e @f(g: [2]) {
        id ...F @g ... on T @h { a { b { c d } e } f } ... @i { j } last { k }
      }
      two
    }
    { short(a: [[[[0]]], 1]) }
    fragment F on T @j(k: {l: 1}) { m n(o: [$a]) { p } }
  "#;

  const TYPE_SYSTEM: &str = r#"
    schema @a(b: [1]) { query: Q mutation: M }
    "described" scalar Date @specifiedBy(url: "u")
    type T implements A & B @c { f(a: [Int!]! = [1, 2] @d, b: I = {c: [{}]}): [[T]!] @e g: Int }
    interface I implements A { f: Int }
    union U @f = | A | B | C
    enum E { A @g B @h(i: {j: 1}) }
    input P { x: Float = 1.5 y: [P!] = [{x: 1}, {y: []}] }
    directive @k(l: Int = 1, m: [String]) repeatable on | FIELD | QUERY | OBJECT
    extend schema @n { subscription: S }
    extend type T implements C @o { h: Int }
    extend union U = D
    extend enum E { C }
    extend input P { z: ID }
  "#;

  #[test]
  fn each_document() {
    let limits = SyntacticLimits::new;
    hold!(EXECUTABLE, syntactic::executable_document, limits());
    hold!(TYPE_SYSTEM, syntactic::type_system_document, limits());
    hold!(
      &format!("{EXECUTABLE}{TYPE_SYSTEM}"),
      syntactic::document,
      limits()
    );
  }

  #[test]
  fn a_text_that_is_refused_asks_for_nothing_else() {
    let arena = Arena::new();
    for text in [
      "{ a(b: [1, {c: }]) }",
      "{ a",
      "query Q($a: ) { b }",
      "{}",
      "type",
    ] {
      let out = without_the_heap(text, || {
        let limits = SyntacticLimits::new();
        syntactic::parse_in(syntactic::executable_document, text, limits, &*arena)
      });
      let Err(Failure::Error(error)) = out else {
        panic!("{text}: {out:?}");
      };
      let errors = syntactic::parse(syntactic::executable_document, text).unwrap_err();
      assert_eq!(
        format!("{:?}", [&error]),
        format!("{:?}", errors.iter().collect::<Vec<_>>())
      );
      assert_eq!(arena.live.get(), 0, "{text}");
    }
  }
}

#[cfg(feature = "graphqlx")]
mod graphqlx {
  use smear_lexer::limits::SyntacticLimits;
  use smear_parser::graphqlx::syntactic;

  use super::*;

  const EXECUTABLE: &str = r#"
    use ~::a::{b, c as d, e::{h::*, f::{g}}}
    query Q<T = [Map<K, [V!]>]>($a: a::List<[Int!]!> = set! {1, [2]}, $b: P = map! {{x: 1} => [1], k => {}}) @a::d(n: 1)
    where T: ~::Node & a::B<C> {
      one: field(a: $a, o: {l: [1, {k: [[], set! {true}]}]}, last: 'x') @e @f(g: map! {a => b}) {
        id ...a::F<T> @g ... on a::T<[U]> @h { a { b { c d } e } f } last { k }
      }
      two
    }
    fragment<U> F<U> on T<U> { m n(o: [$a]) { p } }
  "#;

  const TYPE_SYSTEM: &str = r#"
    use "./x"::{A as B, c::*}
    mod m { mod n { scalar Date = "now" use ^::x } type X { y: Int } const K: u8 = 1 }
    const C: Map<K, [V]> = const { map! { 1 + 2 => [3 * (4 - -5), Point { x: 1, y: Url("u") }], a::B => set! {} } }
    type Alias<T> = [Box<T>!] where T: Node
    schema { query: a::Q<T> }
    type T<A, B = [A]> implements ~::I<A> & J @c where A: K<L> & M, B: N {
      f(a: [Int!]! = [1, 2] @d, b: I = {c: [{}]}): a::R<[[T]!]> = Some(1) @e
      g: Int
    }
    interface I<T> implements A { f: Int }
    union U<T> = | A<T> | [B] | C
    enum E { A @g B @h(i: {j: 1}) }
    input P { x: Float = 1.5 y: [P!] = [{x: 1}, {y: []}] }
    directive @k(l: Int = 1) repeatable on | FIELD | QUERY
    extend type a::T<X> implements C @o { h: Int }
  "#;

  #[test]
  fn each_document() {
    let limits = SyntacticLimits::new;
    hold!(EXECUTABLE, syntactic::executable_document, limits());
    hold!(TYPE_SYSTEM, syntactic::type_system_document, limits());
    hold!(
      &format!("{EXECUTABLE}{TYPE_SYSTEM}"),
      syntactic::document,
      limits()
    );
  }
}
