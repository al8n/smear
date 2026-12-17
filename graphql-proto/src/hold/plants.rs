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
//! | `graphql_proto_plant_cross_holder` | nothing: the test loads through a second holder | Miri (both models) and ASan with `graphql_proto_unbranded`; `cargo test` with the brand in | a read of a freed allocation; the brand's assertion |
//! | `graphql_proto_plant_rederive_source` | `source()` reading the source again | `cargo test` | the text's equality assertion |
//! | `graphql_proto_plant_capture_before_arc` | the capture taken before `Arc::new` | Miri (both models) | a pointer into a dead stack slot |
//!
//! Tree Borrows leaves a reference retagged by a typed move `Reserved` under foreign reads, so the
//! boxed source is green there and runs on Stacked Borrows alone. No sanitizer sees a re-derived
//! text that is still UTF-8: only an assertion on the text does.

/// The capture of [`capture`](super::capture), over a value wherever it is: the piece the inline,
/// boxed and early-capture plants need, because their source is not in an `Arc`.
#[cfg(any(
  graphql_proto_plant_inline_holder,
  graphql_proto_plant_box_holder,
  graphql_proto_plant_capture_before_arc
))]
fn capture_in_place<S: AsRef<[u8]>>(
  source: &S,
  #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))] brand: super::Brand,
) -> Result<super::StoredPtr<str>, super::NotUtf8> {
  use super::{Owned, OwnedRef, Raw, TOKEN};

  let root = OwnedRef {
    r: source,
    #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
    brand,
  };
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
  #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
  pub(super) brand: super::Brand,
}

#[cfg(graphql_proto_plant_inline_holder)]
impl<S: AsRef<[u8]>> Owned<S> {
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
    #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
    let brand = super::Brand::mint();
    let empty = super::StoredPtr {
      ptr: core::ptr::NonNull::from(""),
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    };
    Ok(Self {
      schema,
      document,
      source,
      text: empty,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    })
  }

  /// Captures the source where the holder now sits. The next move of the holder leaves the
  /// pointer behind.
  pub(crate) fn settle(&mut self) {
    self.text = capture_in_place(
      &self.source,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      self.brand,
    )
    .expect("the plant's text is UTF-8");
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
  #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
  pub(super) brand: super::Brand,
}

#[cfg(graphql_proto_plant_box_holder)]
impl<S: AsRef<[u8]>> Owned<S> {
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
    #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
    let brand = super::Brand::mint();
    let source = std::boxed::Box::new(source);
    let text = capture_in_place(
      &*source,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    )?;
    Ok(Self {
      schema,
      document,
      source,
      text,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    })
  }
}

#[cfg(graphql_proto_plant_capture_before_arc)]
impl<S: AsRef<[u8]>> super::Owned<S> {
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
    #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
    let brand = super::Brand::mint();
    let text = capture_in_place(
      &source,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    )?;
    let source = super::Arc::new(source);
    Ok(Self {
      schema,
      document,
      source,
      text,
      #[cfg(all(any(debug_assertions, miri), not(graphql_proto_unbranded)))]
      brand,
    })
  }
}

#[cfg(graphql_proto_plant_rederive_source)]
impl<S: AsRef<[u8]>> super::Owned<S> {
  /// The holder of the real design, with a `source` that asks the source for its bytes again on
  /// every read instead of loading what `new` checked.
  pub fn source(&self) -> &str {
    // The checked view, left unread: that is the defect.
    let _captured = self.text;
    core::str::from_utf8(<S as AsRef<[u8]>>::as_ref(&self.source))
      .expect("the plant's texts are UTF-8")
  }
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
