//! The defects the holder's premises exclude, each planted behind a `cfg` of its own, and the test
//! that must fail on the lane named beside it.
//!
//! A plant swaps the one piece of the holder its defect names, so that the plant is the defect
//! and nothing else. `.github/workflows/plants.yml` builds each with its `cfg`, runs its one test,
//! expects the failure and checks the failure's kind. No other build sets these `cfg`s.
//!
//! | `cfg` | The piece swapped | Must fail on | With |
//! |---|---|---|---|
//! | `graphql_proto_plant_inline_holder` | the source kept inline, with no `Arc` | Miri (both models), ASan | a read of the freed slab buffer |
//! | `graphql_proto_plant_box_holder` | the source in a `Box` | Miri, Stacked Borrows | a tag missing from the borrow stack |
//! | `graphql_proto_plant_cross_holder` | nothing: the test loads through a second holder after the first is dropped | `cargo test`, debug and release; Miri, Stacked Borrows | the brand's assertion, and nothing before it |
//! | `graphql_proto_plant_cross_holder` and `graphql_proto_plant_unchecked_load` | the load's brand check, removed | Miri (both models), ASan | a read of a freed allocation |
//! | `graphql_proto_plant_rederive_source` | `source()` reading the source again | `cargo test` | the text's equality assertion |
//! | `graphql_proto_plant_capture_before_arc` | the capture taken before `Arc::new` | Miri (both models) | a pointer into a dead stack slot |
//! | `graphql_proto_plant_projection_capture` | nothing: a function whose projection returns a capture of its own frame, which `store` would keep | `cargo check` | `E0597` at the capture, the build's only error |
//!
//! Tree Borrows leaves a reference retagged by a typed move `Reserved` under foreign reads, so the
//! boxed source is green there and runs on Stacked Borrows alone. No sanitizer sees a re-derived
//! text that is still UTF-8: only an assertion on the text does.
//!
//! The brand check holds in every build, so a load through the wrong holder is a panic, and the
//! cross-holder plant fails on the assertion in a release build as in a debug one. Under Miri it
//! must fail on the same assertion, which shows that the check runs before the pointer is read.
//! With the check planted away, the same test reads the first holder's freed source, which is
//! what the check exists to stop.
//!
//! The projection plant is the one whose defect is a program rather than a swapped piece: the
//! module's P1 says a projection cannot return a capture of its caller's, and the compiler is what
//! holds that, through the owned family's pin at `'static`. So its build must fail, with `E0597`
//! at the capture and no other error. Its control is the test module's
//! `a_projection_to_static_data_is_kept_and_loaded`, the same function without the capture, which
//! builds and runs.

/// The capture of [`capture`](super::capture), over a value wherever it is: the piece the inline,
/// boxed and early-capture plants need, because their source is not in an `Arc`.
#[cfg(any(
  graphql_proto_plant_inline_holder,
  graphql_proto_plant_box_holder,
  graphql_proto_plant_capture_before_arc
))]
fn capture_in_place<S: AsRef<[u8]> + 'static>(
  source: &S,
  brand: super::Brand,
) -> Result<super::StoredPtr<str>, super::NotUtf8> {
  use super::{Owned, OwnedRef, Raw, TOKEN};

  let root = OwnedRef { r: source, brand };
  let bytes = <Owned<S> as Raw<'_, S>>::project(root, <S as AsRef<[u8]>>::as_ref, TOKEN);
  let text =
    <Owned<S> as Raw<'_, S>>::project_opt(bytes, |bytes| core::str::from_utf8(bytes).ok(), TOKEN)
      .ok_or(super::NotUtf8)?;
  Ok(<Owned<S> as Raw<'_, S>>::store(text, TOKEN))
}

/// The plant's holder: the source kept inline, so it moves whenever the holder does.
#[cfg(graphql_proto_plant_inline_holder)]
pub struct Owned<S> {
  pub(super) schema: super::Arc<smear_compiler::schema::Schema>,
  pub(super) document: super::Arc<smear_parser::graphql::ast::ExecutableDocument<S>>,
  pub(super) source: S,
  pub(super) text: super::StoredPtr<str>,
  pub(super) brand: super::Brand,
}

#[cfg(graphql_proto_plant_inline_holder)]
impl<S: AsRef<[u8]> + 'static> Owned<S> {
  /// Creates the holder with its source inline and nothing captured yet.
  ///
  /// A capture here would point into this call's own frame, which is gone when it returns, so
  /// the plant captures once the holder is placed, in [`settle`](Self::settle), as a holder with
  /// no third `Arc` would have to.
  ///
  /// # Errors
  ///
  /// [`NotUtf8`](super::NotUtf8) when the source's bytes are not UTF-8.
  pub fn new(
    schema: super::Arc<smear_compiler::schema::Schema>,
    document: super::Arc<smear_parser::graphql::ast::ExecutableDocument<S>>,
    source: S,
  ) -> Result<Self, super::NotUtf8> {
    let brand = super::Brand::next(&super::BRANDS);
    let empty = super::StoredPtr {
      ptr: core::ptr::NonNull::from(""),
      brand,
    };
    Ok(Self {
      schema,
      document,
      source,
      text: empty,
      brand,
    })
  }

  /// Captures the source where the holder now sits. The next move of the holder leaves the
  /// pointer behind.
  pub(crate) fn settle(&mut self) {
    self.text = capture_in_place(&self.source, self.brand).expect("the plant's text is UTF-8");
  }
}

/// The plant's holder: the source in a `Box`, which a typed move of the holder retags.
#[cfg(graphql_proto_plant_box_holder)]
pub struct Owned<S> {
  pub(super) schema: super::Arc<smear_compiler::schema::Schema>,
  pub(super) document: super::Arc<smear_parser::graphql::ast::ExecutableDocument<S>>,
  /// Kept for what it owns, as the real holder's is: the capture read it before it was moved here.
  #[allow(dead_code)]
  pub(super) source: std::boxed::Box<S>,
  pub(super) text: super::StoredPtr<str>,
  pub(super) brand: super::Brand,
}

#[cfg(graphql_proto_plant_box_holder)]
impl<S: AsRef<[u8]> + 'static> Owned<S> {
  /// Creates the holder with its source in a `Box`, captured at once: the `Box`'s allocation
  /// does not move, but its pointer is retagged when the holder is moved by value.
  ///
  /// # Errors
  ///
  /// [`NotUtf8`](super::NotUtf8) when the source's bytes are not UTF-8.
  pub fn new(
    schema: super::Arc<smear_compiler::schema::Schema>,
    document: super::Arc<smear_parser::graphql::ast::ExecutableDocument<S>>,
    source: S,
  ) -> Result<Self, super::NotUtf8> {
    let brand = super::Brand::next(&super::BRANDS);
    let source = std::boxed::Box::new(source);
    let text = capture_in_place(&*source, brand)?;
    Ok(Self {
      schema,
      document,
      source,
      text,
      brand,
    })
  }
}

#[cfg(graphql_proto_plant_capture_before_arc)]
impl<S: AsRef<[u8]> + 'static> super::Owned<S> {
  /// The holder of the real design, with the capture taken before the source is in its `Arc`: the
  /// pointer is into this call's parameter, which `Arc::new` moves out of and the return frees.
  ///
  /// # Errors
  ///
  /// [`NotUtf8`](super::NotUtf8) when the source's bytes are not UTF-8.
  pub fn new(
    schema: super::Arc<smear_compiler::schema::Schema>,
    document: super::Arc<smear_parser::graphql::ast::ExecutableDocument<S>>,
    source: S,
  ) -> Result<Self, super::NotUtf8> {
    let brand = super::Brand::next(&super::BRANDS);
    let text = capture_in_place(&source, brand)?;
    let source = super::Arc::new(source);
    Ok(Self {
      schema,
      document,
      source,
      text,
      brand,
    })
  }
}

#[cfg(graphql_proto_plant_unchecked_load)]
impl<S> super::Owned<S> {
  /// The plant: the brand check, removed. `load` then trusts whatever pointer it is handed.
  pub(super) fn check_brand(&self, _: super::Brand) {}
}

#[cfg(graphql_proto_plant_rederive_source)]
impl<S: AsRef<[u8]> + 'static> super::Owned<S> {
  /// The holder of the real design, with a `source` that asks the source for its bytes again on
  /// every read instead of loading what `new` checked.
  pub fn source(&self) -> &str {
    // The checked view, left unread: that is the defect.
    let _captured = self.text;
    core::str::from_utf8(<S as AsRef<[u8]>>::as_ref(&self.source))
      .expect("the plant's texts are UTF-8")
  }
}

/// The projection plant: `keep` projects a capture of its own frame and stores it, so the stored
/// pointer would outlive `boxed`. The owned family's pin at `'static` must refuse it, with `E0597`
/// at the capture. `rustfmt::skip` keeps the function exactly as written.
#[cfg(graphql_proto_plant_projection_capture)]
#[allow(dead_code)]
#[rustfmt::skip]
mod projection_capture {
  use std::boxed::Box;

  use super::super::{Owned, Raw, StoredPtr, TOKEN};

  type H = Owned<&'static str>;
  static ZERO: u8 = 0;
  static ANCHOR: &u8 = &ZERO;

  fn keep(holder: &H) -> StoredPtr<u8> {
    let boxed = Box::new(7_u8);
    let local: &u8 = &boxed;
    let root = <H as Raw<'_, &str>>::schema(holder, TOKEN);
    let anchor = <H as Raw<'_, &str>>::project(root, |_| &ANCHOR, TOKEN);    // U = &'q u8
    let lent = <H as Raw<'_, &str>>::project(anchor, move |_| local, TOKEN); // T = &'q u8 grants 'q: 'x
    <H as Raw<'_, &str>>::store(lent, TOKEN)
  } // `boxed` is freed; then `holder.load(kept, TOKEN)` passes the brand check
}

#[cfg(all(test, feature = "std", graphql_proto_plant_inline_holder))]
#[test]
fn an_inline_source_dangles_when_the_slab_grows() {
  use super::tests::{InlineText, TEXT, document, schema};

  let mut slab = std::vec::Vec::with_capacity(1);
  slab.push(Owned::new(schema(), document(), InlineText::new(TEXT)).expect("UTF-8"));
  slab[0].settle();
  assert_eq!(slab[0].source(), TEXT);
  // The second push outgrows the slab: the first holder is copied out of the buffer that its
  // pointer still names, and that buffer is freed.
  slab.push(Owned::new(schema(), document(), InlineText::new(TEXT)).expect("UTF-8"));
  assert_eq!(slab[0].source(), TEXT);
}

#[cfg(all(test, feature = "std", graphql_proto_plant_box_holder))]
#[test]
fn a_boxed_source_is_retagged_by_a_typed_move() {
  use super::tests::{InlineText, TEXT, document, pass, schema};

  let holder = Owned::new(schema(), document(), InlineText::new(TEXT)).expect("UTF-8");
  let holder = pass(holder);
  assert_eq!(holder.source(), TEXT);
}

#[cfg(all(test, feature = "std", graphql_proto_plant_cross_holder))]
#[test]
fn a_reference_kept_by_one_holder_is_loaded_through_another() {
  use super::{
    Owned, Raw, TOKEN,
    tests::{InlineText, OTHER, TEXT, document, schema},
  };

  // Every `Arc` of the first holder is its own, so dropping it frees the allocation `kept`
  // points into.
  let first = Owned::new(schema(), document(), InlineText::new(TEXT)).expect("UTF-8");
  let kept = first.text;
  drop(first);
  let second = Owned::new(schema(), document(), InlineText::new(OTHER)).expect("UTF-8");
  let text = <Owned<InlineText> as Raw<'_, InlineText>>::get(second.load(kept, TOKEN), TOKEN);
  assert_eq!(text, TEXT);
}

#[cfg(all(test, feature = "std", graphql_proto_plant_rederive_source))]
#[test]
fn a_re_derived_source_text_follows_the_flip() {
  use super::{
    Owned,
    tests::{Flipping, OTHER, TEXT, document, schema},
  };

  let (source, flip) = Flipping::new(TEXT);
  let holder = Owned::new(schema(), document(), source).expect("UTF-8");
  flip.set(OTHER.as_bytes());
  assert_eq!(holder.source(), TEXT);
}

#[cfg(all(test, feature = "std", graphql_proto_plant_capture_before_arc))]
#[test]
fn a_capture_before_the_arc_points_into_a_dead_frame() {
  use super::{
    Owned,
    tests::{InlineText, TEXT, document, schema},
  };

  let holder = Owned::new(schema(), document(), InlineText::new(TEXT)).expect("UTF-8");
  assert_eq!(holder.source(), TEXT);
}
