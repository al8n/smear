//! What a lossless parse gives, and how it is made of what the parse has written down.
//!
//! What names a lexer, an emitter or a kind space is not here: each dialect's own `runner` has it, and
//! its doors.

use core::marker::PhantomData;
use std::vec::Vec;

use tokora::SimpleSpan;

use super::{
  meter::Metered,
  tk::{
    Lexer, Verbose,
    alloc::Alloc,
    cst::{Cst, CstText, FinishError},
    emitter::{DiagnosticKind, Severity},
  },
};

/// One thing that a lossless parse has told, without the source and without the error's own value.
///
/// The error of a dialect holds pieces of the source, so with it a [`Parse`] could not outlive the text.
/// A consumer that keeps one for each file wants that, and needs these two: where, and how bad.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
  span: core::ops::Range<usize>,
  severity: Severity,
  skipped_tokens: Option<usize>,
}

impl Diagnostic {
  /// The bytes that it is about.
  pub fn span(&self) -> core::ops::Range<usize> {
    self.span.clone()
  }

  /// Whether it is an error.
  pub fn severity(&self) -> Severity {
    self.severity
  }

  /// How many tokens a recovery passed over there. `None` for an error and a warning.
  ///
  /// Such a region has [`Severity::Warning`], as a warning has, and this tells them apart.
  pub fn skipped_tokens(&self) -> Option<usize> {
    self.skipped_tokens
  }

  pub(crate) const fn new(
    span: core::ops::Range<usize>,
    severity: Severity,
    skipped_tokens: Option<usize>,
  ) -> Self {
    Self {
      span,
      severity,
      skipped_tokens,
    }
  }
}

/// The result of a lossless parse in `L`'s kind space.
///
/// Each dialect has an alias of it that names its own language.
pub struct Parse<L: rowan_0_17::Language> {
  green: rowan_0_17::GreenNode,
  diagnostics: Vec<Diagnostic>,
  refused_errors: usize,
  // A function pointer, so that `Parse` is `Send` and `Sync` whatever `L` is.
  language: PhantomData<fn() -> L>,
}

impl<L: rowan_0_17::Language> Parse<L> {
  pub(crate) const fn from_parts(
    green: rowan_0_17::GreenNode,
    diagnostics: Vec<Diagnostic>,
    refused_errors: usize,
  ) -> Self {
    Self {
      green,
      diagnostics,
      refused_errors,
      language: PhantomData,
    }
  }

  /// The raw `rowan` tree. Walk this for generic tooling — formatters, highlighters.
  pub fn syntax(&self) -> rowan_0_17::SyntaxNode<L> {
    rowan_0_17::SyntaxNode::new_root(self.green.clone())
  }

  /// The tree's green root.
  ///
  /// [`syntax`](Self::syntax) is for a consumer that wants rowan's cursor: parents, siblings, offsets.
  /// It clones an `Arc` and allocates. A walk that needs none of that reads the green tree, as the
  /// projection does (see [`Node`](super::project::Node)), and begins here at no cost.
  pub fn green(&self) -> &rowan_0_17::GreenNode {
    &self.green
  }

  /// The diagnostics the parse **kept**, in the order in which they were told: errors, warnings, and
  /// regions that a recovery passed over. They are at most as many as the ceiling the parse ran under,
  /// and one more if its budget of items was spent.
  pub fn diagnostics(&self) -> &[Diagnostic] {
    &self.diagnostics
  }

  /// How many errors the parse found past its ceiling on kept diagnostics.
  ///
  /// [`diagnostics`](Self::diagnostics) holds none of them, and [`has_errors`](Self::has_errors)
  /// counts them. A door's ceiling is the `LosslessLimits::max_diagnostics` of the limits it ran
  /// under. A caller that shows a parse's diagnostics shows that the list is cut when this is not 0.
  pub fn refused_errors(&self) -> usize {
    self.refused_errors
  }

  /// Whether the parse found an **error**, kept or [refused](Self::refused_errors).
  ///
  /// This is the verdict on the text, and the same one that the `syntactic` suite gives, though what the
  /// two suites tell of a text need not be the same. A warning is no rejection, and a region that a
  /// recovery passed over is none either: what was wrong there was told as an error.
  ///
  /// Every `Parse` is the parse of some text. For a source that no tree can be built of, a `_from` door
  /// gives [`Refused`](super::Refused), and there is no `Parse`.
  pub fn has_errors(&self) -> bool {
    self.refused_errors > 0
      || self
        .diagnostics
        .iter()
        .any(|d| d.severity == Severity::Error)
  }

  /// The node an extent belongs to: the smallest node whose range covers `span`, or the parent of
  /// the token that covers it.
  ///
  /// `None` for a span that does not lie inside the tree's text, which a span of this parse's own
  /// AST always does.
  pub fn covering_node(&self, span: SimpleSpan) -> Option<rowan_0_17::SyntaxNode<L>> {
    let start = rowan_0_17::TextSize::try_from(span.start()).ok()?;
    let end = rowan_0_17::TextSize::try_from(span.end()).ok()?;
    if start > end {
      return None;
    }
    let range = rowan_0_17::TextRange::new(start, end);
    let root = self.syntax();
    // `covering_element` asserts its precondition rather than answering `None` for it.
    if !root.text_range().contains_range(range) {
      return None;
    }
    match root.covering_element(range) {
      rowan_0_17::NodeOrToken::Node(node) => Some(node),
      rowan_0_17::NodeOrToken::Token(token) => token.parent(),
    }
  }
}

impl<L: rowan_0_17::Language> crate::layer::sealed::SealedTree for Parse<L> {}

/// The lookup a consumer that names no tree type offers through
/// [`SyntaxTree`](crate::layer::SyntaxTree): [`Parse::covering_node`].
impl<L: rowan_0_17::Language> crate::layer::SyntaxTree for Parse<L> {
  type Node = rowan_0_17::SyntaxNode<L>;

  #[inline]
  fn covering_node(&self, span: SimpleSpan) -> Option<Self::Node> {
    Parse::covering_node(self, span)
  }
}

/// Why [`finish_root`] made no [`Parse`] of a [`Cst`].
///
/// [`refusal`](Self::refusal) is tokora's own word for it, and what to do depends on it:
///
/// - **What was written down** breaks a rule: a node ends that none began, or as another kind, or there
///   are nodes over a source and no token. Whoever has written it has to be mended.
/// - **The tree is too deep** to be released: [`FinishError::TooDeep`]. Nothing else is wrong with it.
/// - **The source** cannot lie in a tree: it is no UTF-8, or it is longer than
///   [`Refused::MAX_SOURCE_LEN`](super::Refused::MAX_SOURCE_LEN).
/// - **The kind of the root** is none of the dialect's.
///
/// The enum is `#[non_exhaustive]`, and a later release of tokora may have more of them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MintError {
  space: &'static str,
  refusal: FinishError,
}

impl MintError {
  pub(crate) const fn new(space: &'static str, refusal: FinishError) -> Self {
    Self { space, refusal }
  }

  /// The kind-space name passed to [`finish_root`] as `space` — the dialect the caller says
  /// emitted the refused stream.
  #[inline]
  pub const fn space(&self) -> &'static str {
    self.space
  }

  /// The substrate's own refusal, which is what classifies it.
  #[inline]
  pub const fn refusal(&self) -> FinishError {
    self.refusal
  }
}

impl core::fmt::Display for MintError {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    write!(
      f,
      "the {} lossless event stream was refused: {}",
      self.space, self.refusal
    )
  }
}

// `Display` has the refusal's own message, so there is no `source` beside it.
impl core::error::Error for MintError {}

/// The tree of what a parse has written down, under a root of the kind `root`, with what the parse has
/// told.
///
/// It is for a parse of the caller's own: a dialect that is built on this crate's parts. The doors of the
/// two dialects here finish their parses themselves. `space` is a name for the dialect, and
/// [`MintError::space`] gives it back.
///
/// # A parse that ended early has a tree, too
///
/// The text of the tree is the source, whatever the parse has read of it. Where a limit ends a parse,
/// nodes are open and a text lies behind the last token. The nodes end there, and that text is one token
/// of the gap kind ([`Cst::finish_partial`]).
///
/// Such a parse does not go on behind the limit. A limit is no error of the text, and to go on there
/// would only meet it again. No text that someone has typed comes near it: of 472 documents in this
/// repository the deepest has eleven brackets open at once.
///
/// # What a [`Parse`] of this function does not promise
///
/// It need not come from a parser of this crate, so
///
/// - its bytes do not bound its nodes: a node may be empty;
/// - its depth is bounded by tokora's
///   [`MAX_TREE_DEPTH`](crate::lossless::tk::cst::MAX_TREE_DEPTH) alone, and not by a limit of the lexer;
/// - its diagnostics are those that the parse has told;
/// - its nodes may stand anywhere. A projection refuses a node that it does not expect, and reads none
///   as something else.
///
/// Every walk in [`project`](super::project) counts what it visits, and takes no stack for a level.
///
/// # Errors
///
/// A [`MintError`], if no tree can be made of it. This function does not panic for that.
pub fn finish_root<'inp, L, Lx, M, A>(
  cst: Cst<'inp, Lx, M, A>,
  root: u16,
  space: &'static str,
) -> Result<Parse<L>, MintError>
where
  L: rowan_0_17::Language,
  Lx: Lexer<'inp, Source: CstText, Offset: TryInto<u32>>,
  M: DiagnosticSource,
  A: Alloc,
{
  let (green, emitter) = cst.finish_partial(root);
  let green = green.map_err(|refusal| MintError::new(space, refusal))?;
  Ok(Parse::from_parts(
    green,
    emitter.collect_diagnostics(),
    emitter.refused_errors(),
  ))
}

/// [`finish_root`] for a parse of `src` by this crate, and the emitter besides, which has the errors
/// themselves.
///
/// `refused_at` is where the budget of items was spent. That is told behind all else, and whatever the
/// ceiling on diagnostics is: a parse that ends for it has to say so.
///
/// # A text whose tree would be too deep
///
/// None is known. A door holds the parse to [`MAX_DOOR_BRACKETS`](super::project::MAX_DOOR_BRACKETS)
/// brackets, each of them makes four levels of the tree at most, and nothing else makes any. But that is
/// counted from the productions. So if a text shows it wrong, or if there is no memory for the tree, the
/// answer is a tree without nodes, whose one token is the text, with a diagnostic over all of it, and
/// the refusal is given back for the door to tell.
///
/// # Panics
///
/// If the source is longer than [`Refused::MAX_SOURCE_LEN`](super::Refused::MAX_SOURCE_LEN). A door that
/// takes a `&str` has no other way to say that, and says so in its own words; a `_from` door asks for the
/// length before.
///
/// Nothing else that a production writes down is refused.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
pub(crate) fn finish_parsed_root<'inp, L, Lx, M, A>(
  src: &str,
  cst: Cst<'inp, Lx, M, A>,
  root: u16,
  space: &'static str,
  refused_at: Option<SimpleSpan>,
) -> (Parse<L>, M, Option<FinishError>)
where
  L: rowan_0_17::Language,
  Lx: Lexer<'inp, Source: CstText, Offset: TryInto<u32>>,
  M: DiagnosticSource,
  A: Alloc,
{
  let gap = cst.profile().gap_kind();
  let (green, emitter) = cst.finish_partial(root);
  let mut diagnostics = emitter.collect_diagnostics();
  let (green, refusal) = match green {
    Ok(green) => (green, None),
    Err(refusal @ (FinishError::TooDeep { .. } | FinishError::OutOfMemory)) => {
      diagnostics.push(Diagnostic::new(0..src.len(), Severity::Error, None));
      (undivided(src, root, gap), Some(refusal))
    }
    Err(refusal) => panic!(
      "{}. No production in this crate emits a stream that is refused",
      MintError::new(space, refusal)
    ),
  };
  if let Some(at) = refused_at {
    diagnostics.push(Diagnostic::new(at.start()..at.end(), Severity::Error, None));
  }
  let parse = Parse::from_parts(green, diagnostics, emitter.refused_errors());
  (parse, emitter, refusal)
}

/// The tree of `text` without nodes: a root of the kind `root`, and all of the text as one token of the
/// kind `gap`.
#[cfg(any(feature = "graphql", feature = "graphqlx"))]
#[cold]
#[inline(never)]
fn undivided(text: &str, root: u16, gap: u16) -> rowan_0_17::GreenNode {
  use rowan_0_17::{GreenNode, GreenToken, NodeOrToken, SyntaxKind};

  let token =
    (!text.is_empty()).then(|| NodeOrToken::Token(GreenToken::new(SyntaxKind(gap), text)));
  GreenNode::new(SyntaxKind(root), token)
}

/// An emitter that gives what it has kept.
pub trait DiagnosticSource {
  /// All of it, in the order in which it was told.
  fn collect_diagnostics(&self) -> Vec<Diagnostic>;

  /// How many errors it was told and has not kept, for a ceiling of its own. 0 if it has none.
  fn refused_errors(&self) -> usize;
}

impl<E, A: Alloc> DiagnosticSource for Verbose<E, SimpleSpan, A> {
  fn collect_diagnostics(&self) -> Vec<Diagnostic> {
    self
      .diagnostics()
      .map(|told| {
        let skipped = match told.kind() {
          DiagnosticKind::SkippedRegion(tokens) => Some(tokens),
          _ => None,
        };
        Diagnostic::new(
          told.span().start()..told.span().end(),
          told.severity(),
          skipped,
        )
      })
      .collect()
  }

  fn refused_errors(&self) -> usize {
    usize::try_from(Verbose::refused_errors(self)).unwrap_or(usize::MAX)
  }
}

impl<M: DiagnosticSource> DiagnosticSource for Metered<M> {
  fn collect_diagnostics(&self) -> Vec<Diagnostic> {
    self.inner_ref().collect_diagnostics()
  }

  fn refused_errors(&self) -> usize {
    self.inner_ref().refused_errors()
  }
}
