//! Evidence test for finding #6: `parse_in` global heap allocations on valid `Bytes` input.
//!
//! Uses a dedicated test binary with a counting `#[global_allocator]` so allocations during
//! `parse_in(..., NoHeap)` are measured directly.

#![cfg(all(feature = "std", feature = "graphql", feature = "bytes_1"))]

use core::{alloc::Layout, cell::Cell};
use std::alloc::{GlobalAlloc, System};

thread_local! {
  static CALLS: Cell<u64> = const { Cell::new(0) };
}

struct Counting;

fn count() {
  let _ = CALLS.try_with(|calls| calls.set(calls.get() + 1));
}

// SAFETY: delegates every call directly to the system allocator.
unsafe impl GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    count();
    // SAFETY: forwarded from caller.
    unsafe { System.alloc(layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
    count();
    // SAFETY: forwarded from caller.
    unsafe { System.realloc(ptr, layout, new_size) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    count();
    // SAFETY: forwarded from caller.
    unsafe { System.dealloc(ptr, layout) }
  }
}

#[global_allocator]
static HEAP: Counting = Counting;

#[test]
fn switch_6_parse_in_no_heap_makes_zero_global_allocations_on_bytes() {
  use smear_parser::graphql::{ast, syntactic};

  let src = bytes_1::Bytes::from(vec![b'x'].into_boxed_slice());
  let before = CALLS.with(Cell::get);
  let result = syntactic::parse_in::<bytes_1::Bytes, _, _>(
    ast::Name::<bytes_1::Bytes>::graphql,
    &src,
    Default::default(),
    tokora::alloc::NoHeap,
  );
  let calls = CALLS.with(Cell::get) - before;
  let ok = result.is_ok();
  drop(result);

  eprintln!(
    "EVIDENCE switch#6: parse_in(Name::graphql, Bytes::from(Box<[u8]>), NoHeap) ok={ok}, global_alloc_calls={calls}; expected 0 global heap calls on valid input"
  );
  assert_eq!(
    calls, 0,
    "switch#6: parse_in with NoHeap performed {calls} global heap allocation call(s) on valid Bytes input (ok={ok})"
  );
}
