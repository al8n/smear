//! The schema build's arenas grow as a vector does, and then exactly, before they refuse.
//!
//! On a 32-bit target an arena past a gigabyte cannot double inside `isize::MAX`, though it can
//! still grow by the bytes it was asked for, so an arena that only ever doubled refused, or
//! aborted, a length its own ceiling admits. No test runs a 32-bit target with a gigabyte to
//! spare, so this file builds the same shape at a megabyte: its allocator refuses, on the test's
//! own thread and only inside [`refusing_past`], every allocation that would end past a ceiling
//! set between an arena's exact growth and its doubling.
//!
//! A refusal the build does not expect is an abort here rather than a failed assertion, because
//! the allocation that meets it is an infallible one.

// The door is `smear::validator`, which does not exist with the feature off, so with it off this
// file is an empty crate rather than a hard `E0433`.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "validator"))]
#![allow(missing_docs)]

use std::{
  alloc::{GlobalAlloc, Layout, System},
  cell::Cell,
  ptr::null_mut,
};

use smear::{
  lexer::tokora::{Parse as _, Parser},
  parser::graphql::{
    GraphQL,
    ast::TypeSystemDocument,
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, type_system_document},
  },
  validator::schema::{Schema, SchemaErrorKind},
};

// ---------------------------------------------------------------------------------------------
// the refusing allocator
// ---------------------------------------------------------------------------------------------

thread_local! {
  /// The largest allocation this thread may end with. Thread-local, so a test running beside the
  /// one that sets it allocates as it always does.
  static CEILING: Cell<usize> = const { Cell::new(usize::MAX) };
}

struct Refusing;

/// Forwards to the system allocator, and refuses any allocation, or any growth, that would end
/// past this thread's [`CEILING`].
unsafe impl GlobalAlloc for Refusing {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    if layout.size() > ceiling() {
      return null_mut();
    }
    unsafe { System.alloc(layout) }
  }

  unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
    if layout.size() > ceiling() {
      return null_mut();
    }
    unsafe { System.alloc_zeroed(layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
    if new_size > ceiling() {
      return null_mut();
    }
    unsafe { System.realloc(ptr, layout, new_size) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    unsafe { System.dealloc(ptr, layout) }
  }
}

#[global_allocator]
static GLOBAL: Refusing = Refusing;

fn ceiling() -> usize {
  CEILING.with(Cell::get)
}

/// Runs `f` with every allocation past `bytes` refused on this thread.
fn refusing_past<R>(bytes: usize, f: impl FnOnce() -> R) -> R {
  CEILING.with(|ceiling| ceiling.set(bytes));
  let result = f();
  CEILING.with(|ceiling| ceiling.set(usize::MAX));
  result
}

// ---------------------------------------------------------------------------------------------
// the documents
// ---------------------------------------------------------------------------------------------

/// What an arena holds before the growth under test: a megabyte, standing for a gigabyte.
const BIG: usize = 1 << 20;

/// A string small beside [`BIG`].
const SMALL: usize = 1 << 10;

/// The room the ceiling leaves above [`BIG`]: enough for a [`SMALL`] string, for every name and
/// description the built-ins add and for the build's own small tables, and nowhere near a doubling.
const SLACK: usize = 1 << 16;

fn parse(sdl: &str) -> TypeSystemDocument<&str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .expect("the SDL parses")
}

// ---------------------------------------------------------------------------------------------
// the tests
// ---------------------------------------------------------------------------------------------

/// The window stands for a 32-bit target: inside it a megabyte cannot double, and it can still
/// grow by a byte.
///
/// Without this, the build below could pass because nothing in the window refused anything.
#[test]
fn the_window_refuses_a_doubling_and_grants_an_exact_growth() {
  let mut text = String::with_capacity(BIG);
  text.push_str(&"x".repeat(BIG));
  assert_eq!(text.capacity(), BIG, "the string is full");

  let (doubled, exact) = refusing_past(BIG + SLACK, || {
    (
      text.try_reserve(1).is_ok(),
      text.try_reserve_exact(1).is_ok(),
    )
  });
  assert!(!doubled, "doubling a full megabyte passes the ceiling");
  assert!(exact, "growing it by one byte does not");
}

/// A build whose name arena and text arena each take a megabyte first, at its exact length, and
/// then grow by a small string completes: neither can double, and each grows by what it was
/// asked for.
///
/// The long type name is the name arena's first spelling and its description the text arena's
/// first string; the field's name and the field's description are then the growth under test, and
/// every name and description the built-ins add grows each arena the same way.
#[test]
fn an_arena_that_cannot_double_grows_by_what_it_was_asked_for() {
  let name = "A".repeat(BIG);
  let description = "d".repeat(BIG);
  let field = "e".repeat(SMALL);
  let sdl =
    format!("\"{description}\"\ntype {name} {{ ok: Int }}\ntype Query {{ \"{field}\" ok: Int }}\n");
  let document = parse(&sdl);

  let built = refusing_past(BIG + SLACK, || Schema::build(&document).map(drop));
  if let Err(errors) = built {
    panic!("a build whose every arena fits under the ceiling was refused: {errors}");
  }
}

/// Built-ins the allocator cannot hold refuse the build as a full arena does, rather than end the
/// process: their share is reserved best-effort, and each built-in is then admitted on its own.
///
/// The document's own text fits under the ceiling and the built-ins' few kilobytes do not, so the
/// share's reservation is refused, and so, a few built-ins in, is one of their exact growths.
#[test]
fn built_ins_the_allocator_cannot_hold_refuse_the_build() {
  let description = "d".repeat(BIG);
  let sdl = format!("\"{description}\"\ntype Query {{ ok: Int }}\n");
  let document = parse(&sdl);

  let built = refusing_past(BIG + SMALL, || Schema::build(&document).map(drop));
  let errors = built.expect_err("the built-ins' text does not fit under the ceiling");
  assert_eq!(
    errors.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes],
    "{errors}"
  );
}
