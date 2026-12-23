//! The holder's controls: what must stay true however a holder is moved and whatever backs its
//! source text.
//!
//! Every control builds an owned holder, moves it by slab growth (a reallocation, which frees
//! the buffer the holder was in) and then by value through a call (a typed move, which Stacked
//! Borrows retags), and reads it at each place. Miri, under both aliasing models, and
//! AddressSanitizer run these as they are: a pointer that moved with the holder, or that a move
//! retagged, is a report there. The plants in `plants.rs` are the same moves over a holder that
//! breaks one premise each, and must be reported.
//!
//! The backings are chosen for where their bytes live. `&str` and `String` keep them apart from
//! the handle, so a moved handle proves nothing about them by itself. [`InlineText`], an inline
//! `hipstr` and an inline `packvec` keep them inside the handle, so they move with it unless the
//! handle is in the holder's `Arc`. `bytes::Bytes` writes its own handle when it is cloned, while
//! the captured pointer is live. [`Flipping`] answers `as_ref` differently after a flip.

use core::{cell::Cell, ptr};
use std::{
  rc::Rc,
  sync::{Arc, MutexGuard},
};

use bytes_1::Bytes;
use hipstr_0_8::HipStr;
use packvec_0_1::Vec as PackBytes;
use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::{ExecutableDocument, TypeSystemDocument},
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};
use tokora::SimpleSpan;

use super::{Borrowed, Brand, BrandCounter, Hold, NotUtf8, Owned, Raw, Store, StoredPtr, TOKEN};

/// The source text of most cases: short enough to be inline in every inline backing, an inline
/// `hipstr` on a 32-bit target included, where the inline capacity is 11 bytes.
pub(super) const TEXT: &str = "{ a }";

/// The text a flip or a second holder answers with: as long as [`TEXT`], and different.
pub(super) const OTHER: &str = "{ b }";

/// A document with two definitions, for the cases that keep references into a document.
const QUERY: &str = "{ a } query Q { a }";

/// A schema built from SDL, in an `Arc` of its own.
pub(super) fn schema() -> Arc<Schema> {
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str("type Query { a: Int }")
  .expect("the SDL parses");
  Arc::new(Schema::build(&document).expect("the SDL is a schema"))
}

/// An empty document over any source type, in an `Arc` of its own. The holder never reads a
/// document against its text, so an empty one serves every backing the parser has no layer for.
pub(super) fn document<S>() -> Arc<ExecutableDocument<S>> {
  Arc::new(<ExecutableDocument<S>>::new(
    SimpleSpan::default(),
    Vec::new(),
  ))
}

/// [`QUERY`], parsed.
fn parsed() -> ExecutableDocument<&'static str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(QUERY)
  .expect("the query parses")
}

/// Moves `value` by value through a call: a typed move, which Stacked Borrows retags.
#[inline(never)]
pub(super) fn pass<T>(value: T) -> T {
  value
}

/// Places `holder` in a slab, outgrows the slab so that it is moved and its first buffer freed,
/// then takes it out and moves it by value through a call, running `check` at each of the three
/// places.
fn move_about<S>(holder: Owned<S>, check: impl Fn(&Owned<S>)) -> Owned<S> {
  let mut slab = Vec::with_capacity(1);
  slab.push(Some(holder));
  check(slab[0].as_ref().expect("the holder is placed"));
  for _ in 0..8 {
    slab.push(None);
  }
  check(slab[0].as_ref().expect("the holder is still placed"));
  let holder = pass(slab.swap_remove(0).expect("the holder is still placed"));
  check(&holder);
  holder
}

/// Builds a holder over `source`, lets `after_construction` look at it, moves it about, and checks
/// at every place that it lends `text`.
fn moved<S: AsRef<[u8]> + 'static>(
  source: S,
  text: &str,
  after_construction: impl FnOnce(&Owned<S>),
) -> Owned<S> {
  let holder = Owned::new(schema(), document(), source).expect("the text is UTF-8");
  after_construction(&holder);
  move_about(holder, |holder| assert_eq!(holder.source(), text))
}

/// A source that keeps its bytes inside its own handle, so they move whenever the handle does.
pub(super) struct InlineText {
  len: u8,
  bytes: [u8; 23],
}

impl InlineText {
  pub(super) fn new(text: &str) -> Self {
    let mut bytes = [0; 23];
    bytes[..text.len()].copy_from_slice(text.as_bytes());
    Self {
      len: u8::try_from(text.len()).expect("23 bytes at most"),
      bytes,
    }
  }
}

impl AsRef<[u8]> for InlineText {
  fn as_ref(&self) -> &[u8] {
    &self.bytes[..usize::from(self.len)]
  }
}

/// A source whose `as_ref` answers from a cell that a test flips after the capture: a safe
/// `AsRef` that does not give the same answer twice.
pub(super) struct Flipping(Rc<Cell<&'static [u8]>>);

impl Flipping {
  /// The source, answering `text` until the returned cell is set.
  pub(super) fn new(text: &'static str) -> (Self, Rc<Cell<&'static [u8]>>) {
    let cell = Rc::new(Cell::new(text.as_bytes()));
    (Self(Rc::clone(&cell)), cell)
  }
}

impl AsRef<[u8]> for Flipping {
  fn as_ref(&self) -> &[u8] {
    self.0.get()
  }
}

#[test]
fn a_str_source_survives_every_move() {
  moved(TEXT, TEXT, |_| {});
}

#[test]
fn a_string_source_survives_every_move() {
  moved(String::from(TEXT), TEXT, |_| {});
}

/// Static, promotable and shared, each cloned after the capture. A promotable `Bytes` writes its
/// handle's `AtomicPtr` when it is first cloned, while the captured pointer is live; the bytes it
/// lent stay where they are.
#[test]
fn a_bytes_source_survives_every_move_and_a_clone_taken_after_the_capture() {
  let mut spare = Vec::with_capacity(TEXT.len() + 1);
  spare.extend_from_slice(TEXT.as_bytes());
  let sources = [
    ("static", Bytes::from_static(TEXT.as_bytes())),
    ("promotable", Bytes::from(TEXT.as_bytes().to_vec())),
    ("shared", Bytes::from(spare)),
  ];
  for (kind, source) in sources {
    let mut clone = None;
    let holder = moved(source, TEXT, |holder| {
      clone = Some(Bytes::clone(&holder.source));
    });
    assert_eq!(holder.source(), TEXT, "{kind}");
    drop(holder);
    assert_eq!(clone.as_deref(), Some(TEXT.as_bytes()), "{kind}");
  }
}

#[test]
fn an_inline_source_survives_every_move() {
  moved(InlineText::new(TEXT), TEXT, |_| {});
}

/// The two first-class backings that keep a short text inside their handle.
#[test]
fn an_inline_hipstr_and_an_inline_packvec_survive_every_move() {
  let source = HipStr::from(TEXT);
  assert!(source.is_inline(), "the case needs an inline hipstr");
  moved(source, TEXT, |holder| assert!(holder.source.is_inline()));

  let source = PackBytes::<u8>::copy_from_slice(TEXT.as_bytes());
  assert!(
    stays_in_its_handle(&source),
    "the case needs an inline packvec"
  );
  moved(source, TEXT, |holder| {
    assert!(stays_in_its_handle(&holder.source))
  });
}

/// Whether a packvec's bytes lie inside the handle itself, which has no public predicate: the
/// pointer of its slice falls in the handle's own address range.
fn stays_in_its_handle(source: &PackBytes<u8>) -> bool {
  let handle = ptr::from_ref(source) as usize;
  let bytes = source.as_ref().as_ptr() as usize;
  (handle..handle + size_of::<PackBytes<u8>>()).contains(&bytes)
}

/// `as_ref` was asked once, at the capture, so its later answers change nothing.
#[test]
fn a_flipped_source_still_lends_the_text_it_was_captured_with() {
  let (source, flip) = Flipping::new(TEXT);
  moved(source, TEXT, |_| flip.set(OTHER.as_bytes()));
  assert_eq!(flip.get(), OTHER.as_bytes(), "the flip took");
}

#[test]
fn an_empty_text_survives_every_move() {
  moved("", "", |_| {});
  moved(InlineText::new(""), "", |_| {});
}

#[test]
fn a_source_that_is_not_utf8_is_refused() {
  let refused = Owned::new(schema(), document(), &b"{ \xff }"[..]);
  assert_eq!(refused.err(), Some(NotUtf8));
}

/// The two readers hand out the `Arc`s' own contents, wherever the holder is.
#[test]
fn the_schema_and_the_document_are_their_arcs_contents_wherever_the_holder_moves() {
  let schema = schema();
  let document = document::<&'static str>();
  let schema_at = Arc::as_ptr(&schema);
  let document_at = Arc::as_ptr(&document);
  let holder = Owned::new(schema, document, TEXT).expect("the text is UTF-8");
  move_about(holder, |holder| {
    assert!(ptr::eq(holder.schema(), schema_at));
    assert!(ptr::eq(holder.document(), document_at));
  });
}

/// A reference kept into the document, as an executor keeps its fragment table, loads back to the
/// same definition however the holder moved.
#[test]
fn a_kept_reference_into_the_document_survives_every_move() {
  type H = Owned<&'static str>;

  let holder = Owned::new(schema(), Arc::new(parsed()), QUERY).expect("the text is UTF-8");
  let document = <H as Raw<'_, &str>>::document(&holder, TOKEN);
  let definitions =
    <H as Raw<'_, &str>>::project_slice(document, |document| document.definitions(), TOKEN);
  let kept: Vec<_> = <H as Raw<'_, &str>>::each(definitions, TOKEN)
    .map(|definition| <H as Raw<'_, &str>>::store(definition, TOKEN))
    .collect();
  assert_eq!(kept.len(), 2);
  assert!(<H as Raw<'_, &str>>::same(kept[0], kept[0], TOKEN));
  assert!(!<H as Raw<'_, &str>>::same(kept[0], kept[1], TOKEN));

  move_about(holder, |holder| {
    for (at, stored) in kept.iter().enumerate() {
      let loaded = <H as Raw<'_, &str>>::get(holder.load(*stored, TOKEN), TOKEN);
      assert!(ptr::eq(loaded, &holder.document().definitions()[at]));
    }
  });
}

/// The brand refuses a reference kept through one holder and loaded through another, in every
/// build, before it is read. Both holders are alive here, so the reference would still be valid;
/// the cross-holder plant drops the first.
#[test]
#[should_panic = "hold: a reference kept through one holder was loaded through another"]
fn the_brand_refuses_a_reference_kept_through_another_holder() {
  let first = Owned::new(schema(), document(), TEXT).expect("the text is UTF-8");
  let second = Owned::new(schema(), document(), OTHER).expect("the text is UTF-8");
  let _ = second.load(first.text, TOKEN);
}

/// The brand counter hands out the last value it may and then refuses, rather than wrap to a value
/// an earlier holder had. Run on a counter of its own, set to that last value: the 64-bit counter
/// of this target, native or `portable-atomic`'s, which is the one the holders use.
#[test]
#[should_panic = "hold: every holder brand of this process has been handed out"]
fn the_brand_counter_fails_closed_instead_of_wrapping() {
  let counter = BrandCounter::new(u64::MAX - 1);
  assert!(Brand::next(&counter) == Brand(u64::MAX - 1));
  let _ = Brand::next(&counter);
}

/// The brand is taken only once the source has been checked: a refused source leaves the counter
/// where it was, and the next accepted one takes the value it would have taken. Run on a counter of
/// its own, because the process's is shared with every test running beside this one.
#[cfg(not(any(
  graphql_proto_plant_inline_holder,
  graphql_proto_plant_box_holder,
  graphql_proto_plant_capture_before_arc
)))]
#[test]
fn a_refused_source_spends_no_brand() {
  use core::sync::atomic::Ordering::Relaxed;

  use super::capture;

  let brands = BrandCounter::new(7);
  assert_eq!(
    capture(&Arc::new(&b"{ \xff }"[..]), &brands).err(),
    Some(NotUtf8)
  );
  assert_eq!(brands.load(Relaxed), 7);
  let (_, brand) = capture(&Arc::new(TEXT), &brands).expect("the text is UTF-8");
  assert!(brand == Brand(7));
  assert_eq!(brands.load(Relaxed), 8);
}

/// Two holders never share a brand, a refused construction included.
#[test]
fn every_holder_has_a_brand_of_its_own() {
  let first = Owned::new(schema(), document(), TEXT).expect("the text is UTF-8");
  let refused = Owned::new(schema(), document(), &b"\xff"[..]);
  assert_eq!(refused.err(), Some(NotUtf8));
  let second = Owned::new(schema(), document(), TEXT).expect("the text is UTF-8");
  assert!(first.brand != second.brand);
}

/// The projection plant's control: the plant's `keep` without its capture. The second projection
/// returns the `'static` anchor rather than a local, so the function builds, and the plant's build
/// fails on the capture alone. The pointer it keeps names a static, so it loads back after `keep`
/// has returned.
#[test]
fn a_projection_to_static_data_is_kept_and_loaded() {
  type H = Owned<&'static str>;
  static ZERO: u8 = 0;
  static ANCHOR: &u8 = &ZERO;

  fn keep(holder: &H) -> StoredPtr<u8> {
    let root = <H as Raw<'_, &str>>::schema(holder, TOKEN);
    let anchor = <H as Raw<'_, &str>>::project(root, |_| &ANCHOR, TOKEN);
    let lent = <H as Raw<'_, &str>>::project(anchor, |_| ANCHOR, TOKEN);
    <H as Raw<'_, &str>>::store(lent, TOKEN)
  }

  let holder = Owned::new(schema(), document(), TEXT).expect("the text is UTF-8");
  let kept = keep(&holder);
  assert_eq!(
    *<H as Raw<'_, &str>>::get(holder.load(kept, TOKEN), TOKEN),
    0
  );
}

#[test]
fn the_borrowed_family_is_the_identity() {
  type H<'a> = Borrowed<'a, &'static str>;

  let schema = schema();
  let document = parsed();
  let holder = Borrowed::new(&schema, &document);
  assert!(ptr::eq(holder.schema(TOKEN), &*schema));

  let root = holder.document(TOKEN);
  assert!(ptr::eq(root, &document));
  let kept = H::<'_>::store(root, TOKEN);
  assert!(ptr::eq(holder.load(kept, TOKEN), &document));
  assert!(H::<'_>::same(kept, kept, TOKEN));

  let definitions = H::<'_>::project_slice(root, |document| document.definitions(), TOKEN);
  assert!(ptr::eq(definitions, document.definitions()));
  assert_eq!(H::<'_>::each(definitions, TOKEN).count(), 2);
  assert!(ptr::eq(H::<'_>::get(root, TOKEN), &document));
}

/// Compiles only when `T: Send`.
fn send<T: Send + ?Sized>() {}

/// Compiles only when `T: Sync`.
fn sync<T: Sync + ?Sized>() {}

/// `<T as NotSend<_>>::check` names one impl when `T` is not `Send`, and is ambiguous, which does
/// not compile, when it is.
trait NotSend<A> {
  fn check() {}
}

impl<T: ?Sized> NotSend<()> for T {}

impl<T: ?Sized + Send> NotSend<u8> for T {}

/// [`NotSend`], for `Sync`.
trait NotSync<A> {
  fn check() {}
}

impl<T: ?Sized> NotSync<()> for T {}

impl<T: ?Sized + Sync> NotSync<u8> for T {}

/// The rule `&T` follows: `Send` and `Sync` exactly when the pointee is `Sync`, whether or not it
/// is `Send`. Compile-time: the body only has to build.
#[test]
fn a_kept_pointer_is_send_and_sync_exactly_when_its_pointee_is_sync() {
  send::<StoredPtr<str>>();
  sync::<StoredPtr<str>>();
  // `Sync` and not `Send`.
  send::<StoredPtr<MutexGuard<'static, ()>>>();
  sync::<StoredPtr<MutexGuard<'static, ()>>>();
  // `Send` and not `Sync`.
  <StoredPtr<Cell<u8>> as NotSend<_>>::check();
  <StoredPtr<Cell<u8>> as NotSync<_>>::check();
}

/// The source sits behind an `Arc`, and `Arc<S>` is `Send` only when `S: Send + Sync`.
/// Compile-time: the body only has to build.
#[test]
fn an_owned_holder_is_send_exactly_when_its_source_is_send_and_sync() {
  send::<Owned<&'static str>>();
  sync::<Owned<&'static str>>();
  send::<Owned<Bytes>>();
  // `Send` and not `Sync`; `Sync` and not `Send`; neither.
  <Owned<Cell<u8>> as NotSend<_>>::check();
  <Owned<MutexGuard<'static, ()>> as NotSend<_>>::check();
  <Owned<Rc<str>> as NotSend<_>>::check();
}

/// The bodies of the three token fences on [`Hold`], each with the token it lacks there, so that
/// the token is the only thing between those fences and a build.
fn schema_by_method<'h, 'x, S: 'h, H: Hold<'h, S>>(holder: &'x H)
where
  'h: 'x,
{
  let _ = holder.schema(TOKEN);
}

fn schema_by_path<'h, 'x, S: 'h, H: Hold<'h, S>>(holder: &'x H)
where
  'h: 'x,
{
  let _ = H::schema(holder, TOKEN);
}

fn load_a_kept_reference<'h, 'x, S: 'h, H: Hold<'h, S>>(
  holder: &'x H,
  kept: <H::Store as Store<'h>>::Stored<Schema>,
) where
  'h: 'x,
{
  let _ = holder.load(kept, TOKEN);
}

/// Instantiated at both holders and never called: what they show is that they build. `'static`
/// throughout, because `'x` is bound early by its `where` clause.
#[test]
fn the_token_fences_build_once_the_token_is_passed() {
  let _: fn(&'static Borrowed<'static, &'static str>) = schema_by_method;
  let _: fn(&'static Owned<&'static str>) = schema_by_method;
  let _: fn(&'static Borrowed<'static, &'static str>) = schema_by_path;
  let _: fn(&'static Owned<&'static str>) = schema_by_path;
  let _: fn(&'static Borrowed<'static, &'static str>, &'static Schema) = load_a_kept_reference;
  let _: fn(&'static Owned<&'static str>, StoredPtr<Schema>) = load_a_kept_reference;
}
