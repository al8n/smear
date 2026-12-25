//! This dialect's doors: they run a document production over a text, and make a `rowan` tree of what it
//! took.

use smear_lexer::{
  graphqlx::{
    error::{LexerError, LexerErrorData, LexerErrors},
    lossless::{LosslessState, LosslessTokenKind},
  },
  limits::LosslessLimits,
};

use super::{GraphqlxLosslessErrorValue, GraphqlxLosslessErrors};
use crate::{
  graphqlx::{error::ErrorData, kinds::SyntaxKind as K},
  lossless::{
    LosslessSource, Refused,
    tk::cst::{CstProfile, KindValidator},
  },
};

/// What this dialect says of its tree: the kind of each token in it ([`kind_map`](super::kind_map)),
/// which kinds there are, and the two for a text that was passed over and for one that no token covers.
///
/// The kind of the root is none of it. That is named when the tree is made.
pub fn profile() -> CstProfile<LosslessTokenKind> {
  CstProfile::new(
    super::kind_map::mapper,
    KindValidator::new(|raw| K::from_raw(raw).is_some()),
    K::Error.raw(),
    K::Gap.raw(),
  )
}

crate::lossless::lossless_door! {
  dialect  = graphqlx::lossless;
  errors   = GraphqlxLosslessErrors;
  value    = GraphqlxLosslessErrorValue;
  document = document::document;
  schema   = document::type_system_document;
  request  = executable::executable_document;
}

/// The type-system root with the errors themselves: the parse of
/// [`parse_type_system_document_with_limits`], and `lend` is called once for each error of it, in the
/// order in which they were told.
///
/// It is what this dialect's lossless layer reads a type-system document through. A text longer than
/// [`Refused::MAX_SOURCE_LEN`] is a panic here, so its caller asks for the length first.
pub(crate) fn type_system_document_root_lending<'inp>(
  src: &'inp str,
  limits: LosslessLimits,
  lend: impl FnMut(&GraphqlxLosslessErrorValue<&'inp str>),
) -> Parse {
  parse_lossless_document(
    src,
    LosslessState::new(limits),
    super::document::type_system_document,
    lend,
  )
}

/// One diagnostic a GraphQLx lossless parse recorded. Nothing in it is of one dialect.
pub use crate::lossless::runner::Diagnostic;

/// The result of a GraphQLx lossless parse.
///
/// Not the type of GraphQL's: its language parameter is
/// [`GraphQLxLang`](crate::graphqlx::kinds::GraphQLxLang), so a GraphQLx tree cannot be handed to a
/// GraphQL typed wrapper. The two spaces do not even agree on what raw `0` means.
pub type Parse = crate::lossless::runner::Parse<crate::graphqlx::kinds::GraphQLxLang>;

/// Parse a source as a GraphQLx document, losslessly.
///
/// This is the **mixed** root: `use` items, executable definitions, type-system definitions and
/// extensions in any order, the tree [`ast::Document`](super::ast::Document) wraps.
///
/// A consumer that will only accept one half of the language has a root of its own rather than a
/// filter to write afterwards — see [`parse_type_system_document`] and
/// [`parse_executable_document`]. The difference is not cosmetic: those roots reject the other
/// half *at the parser's own position*, which a caller walking a mixed tree cannot reconstruct.
///
/// # The nesting ceiling
///
/// [`LosslessLimits::default`], so at most
/// [`MAX_NESTING_DEPTH`](smear_lexer::limits::MAX_NESTING_DEPTH) simultaneously open brackets;
/// the next one is reported. That default is derived against a 2 MiB stack, which is what
/// `std::thread::spawn`, a tokio worker and the libtest harness each give a thread. A caller on a
/// different stack, or with deeper documents, uses [`parse_document_with_limits`].
///
/// # The ceiling on kept diagnostics
///
/// Under [`LosslessLimits::default`] a parse keeps at most 32 768 diagnostics, the first it
/// records. Past that an error is counted in
/// [`refused_errors`](crate::lossless::runner::Parse::refused_errors) and not kept, and
/// [`has_errors`](crate::lossless::runner::Parse::has_errors) still reads it. A caller that wants
/// every record passes `LosslessLimits::new().with_max_diagnostics(usize::MAX)` to
/// [`parse_document_with_limits`].
///
/// # Holding something that is not a `&str`
///
/// [`parse_document_from`] is this door over any [`LosslessSource`] — `&[u8]`, `bytes::Bytes`,
/// `bstr::BStr`, `HipStr`, `HipByt`, the packvec forms — and answers byte-identically to this
/// one over the same bytes. It is a sibling rather than this signature because a generic parameter
/// cannot be inferred where a `&str` could be coerced; that door's own note says why.
///
/// It is fallible and this one is not, because a green tree requires two things of a source —
/// valid UTF-8, and a length it can address — and `&str` proves only the first. **This signature
/// therefore still has a precondition**: see below.
///
/// # One precondition, and the sibling is the way around it
///
/// A source longer than [`Refused::MAX_SOURCE_LEN`](crate::lossless::Refused::MAX_SOURCE_LEN)
/// panics at materialisation — `rowan` addresses text with `u32` — and this signature returns a
/// [`Parse`], so it has nowhere to report that. It applies to every concrete `&str` door; a caller
/// that cannot bound its input uses [`parse_document_from`], which classifies the length before it
/// scans and answers `Err`.
pub fn parse_document(src: &str) -> Parse {
  parse_document_with_limits(src, LosslessLimits::default())
}

/// [`parse_document`] under a caller-chosen resource budget.
///
/// The reason to reach for this is a stack that is not the 2 MiB
/// [`MAX_NESTING_DEPTH`](smear_lexer::limits::MAX_NESTING_DEPTH) is derived against — a server on
/// an 8 MiB main thread can afford roughly four times the depth, and a worker deliberately spawned
/// smaller can afford less. The cost of one level is measured on
/// [`MAX_NESTING_DEPTH`](smear_lexer::limits::MAX_NESTING_DEPTH) itself.
///
/// # The ceiling is clamped, and the clamp is not negotiable
///
/// What this installs as the parse's recursion budget is `min(limits.max_nesting_depth(),
/// `[`HARD_MAX_GRAPHQLX`](smear_lexer::limits::HARD_MAX_GRAPHQLX)`)`. A request above that maximum
/// is answered with a positioned diagnostic at the maximum rather than with the depth that was
/// asked for, because this function builds the parse's context and therefore owns whether it
/// returns or aborts — and smear cannot see the stack its caller is on. The **lexer's** own tally
/// still reads the unclamped number; see [`HARD_MAX`](smear_lexer::limits::HARD_MAX) for why only
/// one of the two has a native-stack cost behind it.
///
/// So a GraphQLx lossless nesting ceiling can be raised only to
/// [`HARD_MAX_GRAPHQLX`](smear_lexer::limits::HARD_MAX_GRAPHQLX), which is lower than the
/// [`HARD_MAX`](smear_lexer::limits::HARD_MAX) GraphQL's doors clamp to: GraphQLx's typed forms and
/// its `const { … }` blocks cost a lossless parse heavier native frames a level, and the wall keeps
/// the same 1.9x margin over the stack they need.
///
/// **That margin holds only where tokora and this crate are compiled at one optimisation level.**
/// tokora chooses the layout of the expression driver a block reads through by its own level, and
/// this crate instantiates it at this crate's. A build that optimises tokora alone, and not this
/// crate, keeps the large debug frames of the layout before tokora#399, and a chain through a
/// block returned about 80 to 96 levels on 2 MiB there, short of the wall. See
/// [`HARD_MAX_GRAPHQLX`](smear_lexer::limits::HARD_MAX_GRAPHQLX).
///
/// # One precondition, and the sibling is the way around it
///
/// A source longer than [`Refused::MAX_SOURCE_LEN`](crate::lossless::Refused::MAX_SOURCE_LEN)
/// panics at materialisation — `rowan` addresses text with `u32` — and this signature returns a
/// [`Parse`], so it has nowhere to report that. It applies to every concrete `&str` door; a caller
/// that cannot bound its input uses [`parse_document_from`], which classifies the length before it
/// scans and answers `Err`.
pub fn parse_document_with_limits(src: &str, limits: LosslessLimits) -> Parse {
  document_root(src, LosslessState::new(limits))
}

/// [`parse_document`] over any source [`LosslessSource`] admits.
///
/// `&str`, `&[u8]`, and every backing this crate ships an integration for: `bytes::Bytes`,
/// `bstr::BStr`, `HipStr`, `HipByt` and the packvec forms, plus `String`, `Vec<u8>`, a `Cow`, a
/// `Box`, an `Rc`, an `Arc` and a reference to any of them.
///
/// # Why this is a sibling and not the door itself
///
/// Because a generic parameter cannot be inferred where `&str` could be coerced. `String`
/// implements `AsRef<str>` **and** `AsRef<[u8]>`, and both targets are a [`LosslessSource`], so
/// `parse_document(s.as_ref())` — which compiles against the `&str` door — is `E0283` against a
/// generic one. So the concrete door keeps its signature and its callers, and the wide capability
/// sits beside it: nothing to choose unless you hold something that is not a `&str`.
///
/// # The parse is the same parse whichever you hand over
///
/// A source is borrowed as text or as bytes, a byte view is validated once, and one scanner runs
/// over the text either way — so this and [`parse_document`] return byte-identical trees,
/// diagnostics and verdicts over the same bytes, non-ASCII outside strings and comments included.
/// [`LosslessSource`] carries why there is only one scanner.
///
/// A green tree requires **two** things of a source and this door asks both once, before anything
/// is scanned: valid UTF-8, and no longer than [`Refused::MAX_SOURCE_LEN`] because `rowan`
/// addresses text with `u32`. They are independent — a 5 GiB `&str` is good text and still cannot
/// be materialised. Either failure is `Err(`[`Refused`]`)` naming which, with the numbers, and no
/// [`Parse`] for a consumer to reprint or to pair with a source.
///
/// # Both halves, compiled
///
/// The same bytes through this door and through [`parse_document`] are the same parse. `Parse` is
/// not `PartialEq` — it holds a green tree — so the comparison is over everything it publishes.
///
/// ```
/// # #[cfg(all(feature = "graphqlx", feature = "rowan_0_17"))] {
/// use smear_parser::graphqlx::lossless::{parse_document, parse_document_from};
///
/// let src = "type T { f: Int } query Q { f }";
///
/// let narrow = parse_document(src);
/// let wide = parse_document_from(src.as_bytes())
///   .expect("valid UTF-8, and short enough for a green tree to address");
///
/// assert_eq!(wide.green(), narrow.green());
/// assert_eq!(wide.diagnostics(), narrow.diagnostics());
/// assert_eq!(wide.has_errors(), narrow.has_errors());
/// # }
/// ```
///
/// And bytes that are not UTF-8 are an `Err` carrying both numbers — no `Parse`, so there is no
/// tree to reprint and nothing to hand a door that pairs a parse with a source.
///
/// ```
/// # #[cfg(all(feature = "graphqlx", feature = "rowan_0_17"))] {
/// use smear_parser::{graphqlx::lossless::parse_document_from, lossless::Refused};
///
/// // Nineteen bytes; byte 13 is not a UTF-8 lead.
/// let bad: &[u8] = b"query Q { f }\xFF\xFEmore";
///
/// match parse_document_from(bad) {
///   Ok(_) => panic!("a source that is not UTF-8 must not produce a parse"),
///   Err(Refused::NonUtf8Source(refusal)) => {
///     assert_eq!(refusal.valid_up_to(), 13);
///     assert_eq!(refusal.source_len(), 19);
///   }
///   Err(other) => panic!("unexpected refusal: {other}"),
/// }
/// # }
/// ```
pub fn parse_document_from<Src: LosslessSource + ?Sized>(src: &Src) -> Result<Parse, Refused> {
  parse_document_from_with_limits(src, LosslessLimits::default())
}

/// [`parse_document_from`] under a caller-chosen resource budget.
///
/// See [`parse_document_with_limits`] for when to reach for one.
pub fn parse_document_from_with_limits<Src: LosslessSource + ?Sized>(
  src: &Src,
  limits: LosslessLimits,
) -> Result<Parse, Refused> {
  document_root_from(src, LosslessState::new(limits))
}

/// Parse a source as a GraphQLx **type-system** (SDL-only) document, losslessly.
///
/// [`parse_document`]'s root without the executable half:
/// `TypeSystemItem+`, the tree
/// [`ast::TypeSystemDocument`](super::ast::TypeSystemDocument) wraps. `use` items stay in — a
/// GraphQLx schema is the thing that uses other modules — but an `operation`, a shorthand `{ … }`
/// or a `fragment` is **reported here**, with the span the parser was standing on, rather than
/// accepted into a mixed tree for the caller to find and reject with a position it has to
/// reconstruct.
///
/// Everything else is [`parse_document`]'s contract unchanged: the same lexer, the same profile,
/// the same [`Parse`], the same recovery. Only the root differs.
///
/// ```
/// # use smear_parser::graphqlx::lossless::{parse_document, parse_type_system_document};
/// // The mixed root takes it; the SDL-only root reports it.
/// assert!(!parse_document("query Q { f }").has_errors());
/// assert!(parse_type_system_document("query Q { f }").has_errors());
/// assert!(!parse_type_system_document("type T { f: Int }").has_errors());
/// ```
pub fn parse_type_system_document(src: &str) -> Parse {
  parse_type_system_document_with_limits(src, LosslessLimits::default())
}

/// [`parse_type_system_document`] under a caller-chosen resource budget.
///
/// See [`parse_document_with_limits`] for when to reach for one.
pub fn parse_type_system_document_with_limits(src: &str, limits: LosslessLimits) -> Parse {
  type_system_document_root(src, LosslessState::new(limits))
}

/// [`parse_type_system_document`] over any source [`LosslessSource`] admits.
///
/// See [`parse_document_from`] for why the wide form is a sibling rather than the door itself, and
/// what it accepts.
pub fn parse_type_system_document_from<Src: LosslessSource + ?Sized>(
  src: &Src,
) -> Result<Parse, Refused> {
  parse_type_system_document_from_with_limits(src, LosslessLimits::default())
}

/// [`parse_type_system_document_from`] under a caller-chosen resource budget.
///
/// See [`parse_document_with_limits`] for when to reach for one.
pub fn parse_type_system_document_from_with_limits<Src: LosslessSource + ?Sized>(
  src: &Src,
  limits: LosslessLimits,
) -> Result<Parse, Refused> {
  type_system_document_root_from(src, LosslessState::new(limits))
}

/// Parse a source as a GraphQLx **executable** document, losslessly.
///
/// [`parse_type_system_document`]'s mirror: `UseOrExecutableDefinition+`, the tree
/// [`ast::ExecutableDocument`](super::ast::ExecutableDocument) wraps. `use` items stay in here too;
/// every type-system definition and every `extend` is reported, at the parser's own position.
///
/// ```
/// # use smear_parser::graphqlx::lossless::{parse_document, parse_executable_document};
/// // The mixed root takes it; the executable-only root reports it.
/// assert!(!parse_document("type T { f: Int }").has_errors());
/// assert!(parse_executable_document("type T { f: Int }").has_errors());
/// assert!(!parse_executable_document("query Q { f }").has_errors());
/// ```
pub fn parse_executable_document(src: &str) -> Parse {
  parse_executable_document_with_limits(src, LosslessLimits::default())
}

/// [`parse_executable_document`] under a caller-chosen resource budget.
///
/// See [`parse_document_with_limits`] for when to reach for one.
pub fn parse_executable_document_with_limits(src: &str, limits: LosslessLimits) -> Parse {
  executable_document_root(src, LosslessState::new(limits))
}

/// [`parse_executable_document`] over any source [`LosslessSource`] admits.
///
/// See [`parse_document_from`] for why the wide form is a sibling rather than the door itself, and
/// what it accepts.
pub fn parse_executable_document_from<Src: LosslessSource + ?Sized>(
  src: &Src,
) -> Result<Parse, Refused> {
  parse_executable_document_from_with_limits(src, LosslessLimits::default())
}

/// [`parse_executable_document_from`] under a caller-chosen resource budget.
///
/// See [`parse_document_with_limits`] for when to reach for one.
pub fn parse_executable_document_from_with_limits<Src: LosslessSource + ?Sized>(
  src: &Src,
  limits: LosslessLimits,
) -> Result<Parse, Refused> {
  executable_document_root_from(src, LosslessState::new(limits))
}

/// Nodes that no production opens, for `tests/lossless_x_runner.rs`.
///
/// A production can name no kind outside of [`K::ALL`](crate::graphqlx::kinds::SyntaxKind::ALL), and
/// opens no node over a text of which it takes nothing. So only a test shows what the tree makes of
/// that. One of these two panics on purpose.
#[cfg(feature = "test-support")]
#[doc(hidden)]
pub mod test_support {
  use super::{DoorInput, LosslessEmitter, Parse, profile};
  use crate::{
    graphqlx::kinds::SyntaxKind as K,
    lossless::{
      KindSpace,
      runner::finish_parsed_root,
      tk::cst::{Cst, Sink},
    },
  };

  /// Opens a node of a raw `kind` over `src`, takes the text behind it, and makes the tree.
  ///
  /// # Panics
  ///
  /// With a `kind` that [`profile`] does not know: `K::ALL.len()` and all above it.
  pub fn open_raw_kind(src: &str, kind: u16) -> Parse {
    run(src, |inp| {
      open(inp, kind);
      let _ = inp.skip_while(|_| true);
    })
  }

  /// Opens a node of a raw `kind` over `src`, and takes nothing.
  ///
  /// # Panics
  ///
  /// If `src` is not empty: nodes over a text without one token are none that a parse has written down.
  /// The message names the dialect, and it is the only one that does.
  pub fn structure_without_tokens(src: &str, kind: u16) -> Parse {
    run(src, |inp| open(inp, kind))
  }

  fn open(inp: &mut DoorInput<'_>, kind: u16) {
    let mark = inp.cst_mark();
    inp.cst_start_at(mark, kind);
    inp.cst_finish(kind);
  }

  fn run<'inp>(src: &'inp str, f: impl FnOnce(&mut DoorInput<'inp>)) -> Parse {
    let mut inp = DoorInput::new(src, Sink::new(LosslessEmitter::default(), profile()));
    f(&mut inp);
    let cst = Cst::new(inp.into_emitter());
    finish_parsed_root(cst, K::ROOT.raw(), K::NAME, None).0
  }
}
