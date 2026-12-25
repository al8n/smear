//! GraphQLx syntactic productions over the concrete GraphQLx lexer.
//!
//! A production is a function over [`GraphqlxInput`] and generic in one thing, the context it runs
//! in. [`GraphqlxContext`] is what a production asks of that, and says it in one place: which lexer
//! reads the source, over `str`, `[u8]` or one of the source wrappers it supports, and into what the
//! errors of a production go. Whatever fits is such a context, with nothing to implement.
//!
//! [`parse`] and [`parse_with`] run a production over a source and end at its first error. A
//! consumer that goes on after one, or stops earlier, names a context of its own and drives an
//! input.
//!
//! Public AST methods use the `graphqlx` / `try_graphqlx` names. Their source slice is fixed by the
//! AST result, and the context's source has to give it.
//!
//! The lexer's state is [`SyntacticState`] in every such context: the production of a
//! `const { … }` block switches the lexer into the block's mode through it.

use core::num::NonZeroUsize;

use smear_lexer::{
  graphqlx::{
    ContextualKeyword,
    keyword::contextual_keyword,
    syntactic::{SyntacticLexer, SyntacticState, SyntacticToken, SyntacticTokenKind as Kind},
  },
  tk::{
    Context, Failure, FailureOf, Fatal, FatalContext, Input, Lexer, PResult, ParseAttempt, Parts,
    alloc::Alloc,
    problem::{TooFewOf, UnclosedOf, UnexpectedEndOf, UnexpectedTokenOf},
    punct::{Pair, Punct},
  },
};
use tokora::{SimpleSpan, Slice, Source};

use super::GraphQLx;
use crate::{
  combinator::{list_of, make_room},
  graphqlx::{
    ast,
    error::{Expectation, GraphqlxError as Error, GraphqlxErrors, expectation_from_token_kind},
  },
  value::Leaf,
};

/// The concrete lexer used by GraphQLx syntactic productions over `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlxLexer<'inp, Src: ?Sized> = SyntacticLexer<'inp, Src>;

/// The source slice emitted by [`GraphqlxLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlxSlice<'inp, Src: Source<usize> + ?Sized> = <Src as Source<usize>>::Slice<'inp>;

/// The concrete token emitted by [`GraphqlxLexer`] for `Src`.
#[allow(type_alias_bounds)]
pub type GraphqlxToken<'inp, Src: Source<usize> + ?Sized> =
  SyntacticToken<GraphqlxSlice<'inp, Src>>;

/// The error that a GraphQLx syntactic production in context `C` ends with.
#[allow(type_alias_bounds)]
pub type GraphqlxError<'inp, C: Context<'inp>> = C::Error;

/// A GraphQLx syntactic parser input in context `C`.
#[allow(type_alias_bounds)]
pub type GraphqlxInput<'inp, C: Context<'inp>> = Input<'inp, C>;

/// The context of a parse over `Src` that ends at its first error: what [`parse`] runs a production
/// in.
#[allow(type_alias_bounds)]
pub type GraphqlxFatalContext<'inp, Src: Source<usize> + ?Sized> =
  FatalContext<'inp, GraphqlxLexer<'inp, Src>, GraphqlxErrors<GraphqlxSlice<'inp, Src>>, GraphQLx>;

/// The context of a parse over `Src` whose memory comes from `A`: what [`parse_in`] runs a production
/// in.
///
/// It ends at its first error as well. That error is one and not a list of one, so a text that is
/// refused asks for no memory either.
#[allow(type_alias_bounds)]
pub type GraphqlxContextIn<'inp, Src: Source<usize> + ?Sized, A> =
  FatalContext<'inp, GraphqlxLexer<'inp, Src>, Error<GraphqlxSlice<'inp, Src>>, GraphQLx, A>;

/// What a GraphQLx syntactic production asks of the context it runs in, and all of it.
///
/// The lexer gives this dialect's tokens under its [`SyntacticState`], and the error takes each thing
/// that a production can find wrong with a text: what the dialect finds itself, as an
/// [`Error`](crate::graphqlx::error::Error), and what tokora's parsers of one token and of what
/// stands between two marks find.
///
/// Every context that fits is one:
///
/// ```rust,ignore
/// fn pair<'inp, C: GraphqlxContext<'inp>>(
///   inp: &mut GraphqlxInput<'inp, C>,
/// ) -> PResult<'inp, (Path<C::Slice, SimpleSpan, C::Alloc>, Type<C::Slice, SimpleSpan, C::Alloc>), C> {
///   Ok((Path::graphqlx(inp)?, Type::graphqlx(inp)?))
/// }
/// ```
pub trait GraphqlxContext<'inp>:
  Context<
    'inp,
    Lang = GraphQLx,
    Lexer: Lexer<
      'inp,
      Token = SyntacticToken<<Self as GraphqlxContext<'inp>>::Slice>,
      Source: Source<usize, Slice<'inp> = <Self as GraphqlxContext<'inp>>::Slice>,
      State = SyntacticState,
      Offset = usize,
      Span = SimpleSpan,
    >,
    Error: From<Error<<Self as GraphqlxContext<'inp>>::Slice>>
             + From<UnexpectedTokenOf<'inp, Self>>
             + From<UnexpectedEndOf<'inp, Self>>
             + From<UnclosedOf<'inp, Self>>
             + From<TooFewOf<'inp, Self>>,
  >
{
  /// A piece of the source, as an AST node holds it.
  type Slice: Slice<'inp> + Clone + Leaf + AsRef<[u8]> + 'inp;
}

impl<'inp, C, S> GraphqlxContext<'inp> for C
where
  S: Slice<'inp> + Clone + Leaf + AsRef<[u8]> + 'inp,
  C: Context<
      'inp,
      Lang = GraphQLx,
      Lexer: Lexer<
        'inp,
        Token = SyntacticToken<S>,
        Source: Source<usize, Slice<'inp> = S>,
        State = SyntacticState,
        Offset = usize,
        Span = SimpleSpan,
      >,
      Error: From<Error<S>>
               + From<UnexpectedTokenOf<'inp, C>>
               + From<UnexpectedEndOf<'inp, C>>
               + From<UnclosedOf<'inp, C>>
               + From<TooFewOf<'inp, C>>,
    >,
{
  type Slice = S;
}

pub mod argument;
pub mod definition;
pub mod directive;
pub mod document;
pub mod executable;
pub mod generic;
pub mod selection;
pub mod ty;
pub mod use_tree;
pub mod value;

pub use document::{document, document_item};

// The suite's three document roots, side by side, for the reason GraphQL's `syntactic/mod.rs`
// records: each alternate was already `pub` where it is defined, but only the mixed one was
// hoisted here, so the other two read as internals of the modules they happen to live in.
pub use definition::type_system_document;
pub use executable::executable_document;

/// Runs `production` over `source` and gives what it gives, or its first error.
///
/// `production` is one of this suite's functions, an AST type's `graphqlx`, or a closure over an
/// input. It need not come to the end of `source`; the three document roots do.
///
/// ```rust,ignore
/// use smear::parser::graphqlx::syntactic;
///
/// let document = syntactic::parse(syntactic::type_system_document, "scalar Id")?;
/// assert_eq!(document.definitions().len(), 1);
/// ```
///
/// The lexer begins in its state's default, which holds the nesting of brackets to
/// [`SyntacticLimits`](smear_lexer::limits::SyntacticLimits)'s: see [`parse_with`].
#[inline]
pub fn parse<'inp, Src, T>(
  production: impl FnOnce(
    &mut GraphqlxInput<'inp, GraphqlxFatalContext<'inp, Src>>,
  ) -> PResult<'inp, T, GraphqlxFatalContext<'inp, Src>>,
  source: &'inp Src,
) -> Result<T, GraphqlxErrors<GraphqlxSlice<'inp, Src>>>
where
  Src: Source<usize> + ?Sized + 'inp,
  GraphqlxSlice<'inp, Src>: Clone,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      State = SyntacticState,
      Offset = usize,
      Span = SimpleSpan,
    >,
{
  parse_with(production, source, SyntacticState::default())
}

/// As [`parse`], with the lexer begun in `state`: a [`SyntacticState`], or the
/// [`SyntacticLimits`](smear_lexer::limits::SyntacticLimits) that one is made of.
#[inline]
pub fn parse_with<'inp, Src, T>(
  production: impl FnOnce(
    &mut GraphqlxInput<'inp, GraphqlxFatalContext<'inp, Src>>,
  ) -> PResult<'inp, T, GraphqlxFatalContext<'inp, Src>>,
  source: &'inp Src,
  state: impl Into<SyntacticState>,
) -> Result<T, GraphqlxErrors<GraphqlxSlice<'inp, Src>>>
where
  Src: Source<usize> + ?Sized + 'inp,
  GraphqlxSlice<'inp, Src>: Clone,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      State = SyntacticState,
      Offset = usize,
      Span = SimpleSpan,
    >,
{
  let mut input = Input::with(source, state.into(), Default::default(), Default::default());
  production(&mut input).map_err(Failure::into_error)
}

/// As [`parse_with`], with all of the tree in the memory of `alloc`, and all that the parse needs
/// beside it. `&Arena` is one, and so is every other [`Allocator`](core::alloc::Allocator) that can be
/// cloned.
///
/// Where `alloc` refuses, the parse stops with [`Halt::Memory`](smear_lexer::tk::Halt::Memory), which
/// is apart from an error of the text by its type. The heap of the program is asked for nothing, but
/// for the lexer's own account of a text that is no token.
///
/// ```rust,ignore
/// let arena = Arena::with_capacity(1 << 16);
/// match syntactic::parse_in(syntactic::type_system_document, source, limits, &arena) {
///   Ok(document) => serve(&document),
///   Err(Failure::Error(error)) => refuse(error),
///   Err(Failure::Halt(_)) => give_up(),
/// }
/// ```
///
/// To release the tree gives each block of it back. An arena that frees nothing is spared that by
/// [`core::mem::forget`], where the slices of the source own nothing.
pub fn parse_in<'inp, Src, T, A>(
  production: impl FnOnce(
    &mut GraphqlxInput<'inp, GraphqlxContextIn<'inp, Src, A>>,
  ) -> PResult<'inp, T, GraphqlxContextIn<'inp, Src, A>>,
  source: &'inp Src,
  state: impl Into<SyntacticState>,
  alloc: A,
) -> PResult<'inp, T, GraphqlxContextIn<'inp, Src, A>>
where
  Src: Source<usize> + ?Sized + 'inp,
  GraphqlxSlice<'inp, Src>: Clone,
  GraphqlxLexer<'inp, Src>: Lexer<
      'inp,
      Source = Src,
      Token = GraphqlxToken<'inp, Src>,
      State = SyntacticState,
      Offset = usize,
      Span = SimpleSpan,
    >,
  A: Alloc + 'inp,
{
  let parts = Parts::starting_in(state.into(), Fatal, alloc);
  production(&mut Input::from_parts(source, parts))
}

// ── what the productions share ──────────────────────────────────────────────────────────────────

/// Refuses the head, which is not `expected` and stays, or the end of the source in its place. A
/// stop of the input is given as what it is.
///
/// The end of the source is told at the last token's end, and inside a `const { … }` block as
/// [`at_the_end`] tells it. So a helper that is no block's own refuses it where the block's
/// productions do.
#[cold]
#[inline(never)]
fn unexpected<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let (end, in_block) = (inp.offset(), inp.state().in_const_block());
  Failure::new(match inp.head() {
    Ok(Some(head)) => Error::unexpected_token(head.kind(), expected, head.span()),
    Ok(None) if in_block => return at_the_end(inp, expected),
    Ok(None) => Error::maybe_unexpected_token(None, expected, SimpleSpan::new(end, end)),
    Err(failure) => return failure,
  })
}

/// Refuses the end of the source where `expected` is wanted: past the last trivia, which is where the
/// lossless layer, having read across that trivia, meets the end. To be called after a look that
/// found no token.
#[cold]
#[inline(never)]
fn at_the_end<'inp, C: GraphqlxContext<'inp>>(
  inp: &GraphqlxInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let end = inp.source().len();
  let span = SimpleSpan::new(end, end);
  Failure::new(Error::maybe_unexpected_token(None, expected, span))
}

/// Takes the head, whose refusal is `refused`: a committed production of one token takes the token
/// that it gets.
#[cold]
#[inline(never)]
fn take_refused<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  refused: FailureOf<'inp, C>,
) -> FailureOf<'inp, C> {
  match inp.next() {
    Ok(_) => refused,
    Err(failure) => failure,
  }
}

/// Refuses and takes what stands where a committed production of one token wants `expected`. The end
/// of the source is told as that and not as a missing `expected`.
#[cold]
#[inline(never)]
fn refuse_token<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let end = inp.offset();
  match inp.is_end() {
    Ok(true) => Failure::new(Error::unexpected_end_of_input(SimpleSpan::new(end, end))),
    Ok(false) => {
      let refused = unexpected(inp, expected);
      take_refused(inp, refused)
    }
    Err(failure) => failure,
  }
}

/// As [`refuse_token`], for a literal or a keyword: the end of the source is told as a missing
/// `expected`.
#[cold]
#[inline(never)]
fn refuse_leaf<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
) -> FailureOf<'inp, C> {
  let refused = unexpected(inp, expected);
  take_refused(inp, refused)
}

/// Takes the token of `kind`, which an error calls `expected`. Another one stays.
#[inline(always)]
fn take<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Kind,
  expected: Expectation,
) -> PResult<'inp, SimpleSpan, C> {
  match inp.eat(kind)? {
    Some(span) => Ok(span),
    None => Err(unexpected(inp, expected)),
  }
}

/// Parses the mark of `kind`. It takes one token, whatever that is.
#[inline(always)]
fn mark<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  kind: Kind,
) -> PResult<'inp, SimpleSpan, C> {
  match inp.eat(kind)? {
    Some(span) => Ok(span),
    None => Err(refuse_token(inp, expectation_from_token_kind(kind))),
  }
}

/// Takes the name that the head is. To be called after a look that found one.
#[inline(always)]
fn name_at_head<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> ast::Name<C::Slice> {
  let span = inp.take();
  ast::Name::new(span, inp.text(&span))
}

/// Takes a name if one is there.
#[inline(always)]
fn eat_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ast::Name<C::Slice>>, C> {
  Ok(if inp.at(Kind::Identifier)? {
    Some(name_at_head(inp))
  } else {
    None
  })
}

/// Takes a name. Another token stays.
#[inline(always)]
fn take_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ast::Name<C::Slice>, C> {
  if inp.at(Kind::Identifier)? {
    Ok(name_at_head(inp))
  } else {
    Err(unexpected(inp, Expectation::Name))
  }
}

/// The keyword that the head spells, if it is a name that spells one.
#[inline(always)]
fn peek_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, Option<ContextualKeyword>, C> {
  Ok(match inp.head()? {
    Some(head) if head.kind() == Kind::Identifier => contextual_keyword(head.text().as_ref()),
    _ => None,
  })
}

/// Takes `keyword` if it is there.
#[inline]
fn eat_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, Option<SimpleSpan>, C> {
  Ok(if peek_keyword(inp)? == Some(keyword) {
    Some(inp.take())
  } else {
    None
  })
}

/// Takes `keyword`. Another token stays.
#[inline]
fn take_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
) -> PResult<'inp, SimpleSpan, C> {
  match eat_keyword(inp, keyword)? {
    Some(span) => Ok(span),
    None => Err(unexpected(inp, Expectation::Keyword(keyword.as_str()))),
  }
}

/// Parses `keyword`, which an error calls `expected`. It takes one token, whatever that is.
#[inline]
fn commit_keyword<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  keyword: ContextualKeyword,
  expected: Expectation,
) -> PResult<'inp, SimpleSpan, C> {
  match eat_keyword(inp, keyword)? {
    Some(span) => Ok(span),
    None => Err(refuse_leaf(inp, expected)),
  }
}

/// Tells that the marks of a list which needs an element are there with none between them: the one
/// that closes it stands where `expected` is wanted, and that is the place and the code that the
/// lossless layer reports too.
#[cold]
#[inline(never)]
fn refuse_empty<'inp, C, D>(
  inp: &mut GraphqlxInput<'inp, C>,
  closer: Option<SimpleSpan>,
  expected: Expectation,
) -> PResult<'inp, (), C>
where
  C: GraphqlxContext<'inp>,
  D: Pair<'inp, SyntacticToken<C::Slice>>,
{
  // Where a mark is missing that was told, and nothing is left to say.
  let Some(closer) = closer else { return Ok(()) };
  let error = Error::unexpected_token(D::Close::kind(), expected, closer);
  inp.emit(closer, error.into())
}

/// Tells that a document holds nothing: its end stands where `expected` is wanted.
#[cold]
#[inline(never)]
fn refuse_empty_document<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  expected: Expectation,
) -> PResult<'inp, (), C> {
  let end = inp.offset();
  let span = SimpleSpan::new(end, end);
  let error = Error::maybe_unexpected_token(None, expected, span);
  inp.emit(span, error.into())
}

/// Gives an AST type its `graphqlx` door, or the one that `as` names, and with `try` its
/// `try_graphqlx` door too.
macro_rules! graphqlx_api {
  ($(
    $(#[$meta:meta])*
    $slice:ident $(in $alloc:ident)?, $node:ty, $parser:path
      $(as $method:ident)? $(, try $try_parser:path)?;
  )+) => {
    $(graphqlx_api!(@door [$(#[$meta])*] [$($method)?] $slice $(in $alloc)?, $node, $parser);)+
    graphqlx_api!(@try $($slice $(in $alloc)?, $node $(, $try_parser)?;)+);
  };
  (@door $meta:tt [] $($node:tt)+) => {
    graphqlx_api!(@door $meta [graphqlx] $($node)+);
  };
  (@door [$(#[$meta:meta])*] [$method:ident]
    $slice:ident $(in $alloc:ident)?, $node:ty, $parser:path) => {
    impl<$slice $(, $alloc: ::core::alloc::Allocator + Clone)?> $node {
      $(#[$meta])*
      ///
      /// The context gives what the node holds: the slice is one of its source, and the memory its
      /// allocator's.
      #[inline]
      pub fn $method<'inp, C>(
        inp: &mut GraphqlxInput<'inp, C>,
      ) -> PResult<'inp, Self, C>
      where
        C: GraphqlxContext<'inp, Slice = $slice $(, Alloc = $alloc)?>,
        $slice: ::tokora::Slice<'inp> + Clone,
      {
        $parser(inp)
      }
    }
  };
  (@try) => {};
  (@try $slice:ident $(in $alloc:ident)?, $node:ty; $($rest:tt)*) => {
    graphqlx_api!(@try $($rest)*);
  };
  (@try $slice:ident $(in $alloc:ident)?, $node:ty, $try_parser:path; $($rest:tt)*) => {
    impl<$slice $(, $alloc: ::core::alloc::Allocator + Clone)?> $node {
      /// Attempts what [`graphqlx`](Self::graphqlx) parses, and declines without consuming where it
      /// does not begin.
      #[inline]
      pub fn try_graphqlx<'inp, C>(
        inp: &mut GraphqlxInput<'inp, C>,
      ) -> PResult<'inp, $crate::tk::ParseAttempt<Self>, C>
      where
        C: GraphqlxContext<'inp, Slice = $slice $(, Alloc = $alloc)?>,
        $slice: ::tokora::Slice<'inp> + Clone,
      {
        $try_parser(inp)
      }
    }
    graphqlx_api!(@try $($rest)*);
  };
}
use graphqlx_api;

/// Parses one committed GraphQLx name. It takes one token, whatever that is.
///
/// GraphQLx names use GraphQL's lexical `Name` shape; contextual spellings
/// remain valid names outside productions that ask for a keyword.
pub fn name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ast::Name<C::Slice>, C> {
  match eat_name(inp)? {
    Some(name) => Ok(name),
    None => Err(refuse_token(inp, Expectation::Unspecified)),
  }
}

/// Attempts one GraphQLx name without consuming on a head mismatch.
pub fn try_name<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ast::Name<C::Slice>>, C> {
  eat_name(inp).map(ParseAttempt::from)
}

/// Parses a committed GraphQLx path, `PathRoot? Name (:: Name)*`.
///
/// The root is `~ ::` (the own package), `^ ::` (a dependency, named by the first segment), or
/// `.. ::` once per parent level, and trivia may stand between a root's tokens. A `::` where the
/// path begins roots nothing — `::` only joins — so it is refused with
/// [`ErrorData::LeadingPathSeparator`](crate::graphqlx::error::ErrorData::LeadingPathSeparator),
/// whose help names `^::`. Once a separator has been consumed, the next name is committed.
///
/// Each refusal names what its position takes, at the token found there: a path whose first name
/// is missing, after its root or with none, is refused as a missing
/// [`Path`](crate::graphqlx::error::Expectation::Path), and a `::` with no name after it as a
/// missing [`Name`](crate::graphqlx::error::Expectation::Name). A scanner stop at either position
/// is still the stop.
pub fn path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ast::Path<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let root = path_root(inp)?;
  match eat_name(inp)? {
    Some(first) => path_after_first(inp, start, root, first),
    None => Err(unexpected(inp, Expectation::Path)),
  }
}

/// Attempts a GraphQLx path without consuming on a non-path head.
///
/// A path's heads are a name and the three root sigils `~`, `..` and `^`; a `::` is not one.
pub fn try_path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ParseAttempt<ast::Path<C::Slice, SimpleSpan, C::Alloc>>, C> {
  match inp.peek()? {
    Some(Kind::Identifier | Kind::Tilde | Kind::DotDot | Kind::Caret) => {
      path(inp).map(ParseAttempt::Accept)
    }
    _ => Ok(ParseAttempt::Decline),
  }
}

/// Takes the root a path starts with — nothing, `~ ::`, `^ ::`, or `.. ::` repeated — and refuses a
/// `::` where the path begins.
///
/// A root is a fixed pair of tokens per sigil, and the `.. ::` pairs are read in a loop rather than
/// by recursion, so a long chain costs no stack. Their count is bounded the way the `:: Name`
/// segments after them are: by the input, each pair consuming two tokens.
fn path_root<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, ast::PathRoot, C> {
  let start = inp.here()?;
  Ok(match inp.peek()? {
    Some(Kind::Tilde) => {
      inp.take();
      root_separator(inp)?;
      ast::PathRoot::Package(inp.since(start))
    }
    Some(Kind::Caret) => {
      inp.take();
      root_separator(inp)?;
      ast::PathRoot::Dependency(inp.since(start))
    }
    Some(Kind::DotDot) => {
      inp.take();
      root_separator(inp)?;
      let mut count = NonZeroUsize::MIN;
      while inp.eat(Kind::DotDot)?.is_some() {
        root_separator(inp)?;
        count = count.saturating_add(1);
      }
      ast::PathRoot::Parent(ast::ParentRoot::new(inp.since(start), count))
    }
    Some(Kind::PathSeparator) => return Err(leading_path_separator(inp)),
    _ => ast::PathRoot::Relative,
  })
}

/// Parses the `::` that ends a root's sigil.
///
/// The end of the source is refused as every [`mark`]'s is, and inside a `const { … }` block where
/// the block's own productions refuse it: see [`at_the_end`].
fn root_separator<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> PResult<'inp, (), C> {
  if inp.state().in_const_block() && inp.is_end()? {
    return Err(at_the_end(inp, Expectation::PathSeparator));
  }
  mark(inp, Kind::PathSeparator)?;
  Ok(())
}

/// Refuses the `::` at the head, where a path begins: a path's root is written before its first
/// `::`, so this one roots nothing. It stays.
#[cold]
#[inline(never)]
fn leading_path_separator<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
) -> FailureOf<'inp, C> {
  let end = inp.offset();
  match inp.head() {
    Ok(head) => {
      let span = head.map_or_else(|| SimpleSpan::new(end, end), |head| head.span());
      Failure::new(Error::leading_path_separator(span))
    }
    Err(failure) => failure,
  }
}

/// Parses what follows the root and the first name of a path that begins at `start`.
///
/// A `::` with no name after it is refused as a missing name, at the token found in its place.
#[inline]
fn path_after_first<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  start: usize,
  root: ast::PathRoot,
  first: ast::Name<C::Slice>,
) -> PResult<'inp, ast::Path<C::Slice, SimpleSpan, C::Alloc>, C> {
  let mut segments = list_of(inp, first)?;
  while inp.eat(Kind::PathSeparator)?.is_some() {
    make_room(inp, &mut segments)?;
    segments.push(take_name(inp)?);
  }
  Ok(ast::Path::new(inp.since(start), root, segments))
}

/// Parses the path that begins with `first`: one with no root, the only kind that a name begins.
#[inline]
fn relative_path<'inp, C: GraphqlxContext<'inp>>(
  inp: &mut GraphqlxInput<'inp, C>,
  first: ast::Name<C::Slice>,
) -> PResult<'inp, ast::Path<C::Slice, SimpleSpan, C::Alloc>, C> {
  let start = first.span().start();
  path_after_first(inp, start, ast::PathRoot::Relative, first)
}

graphqlx_api! {
  /// Parses one committed GraphQLx name.
  ///
  /// GraphQLx retains GraphQL's `Name` lexical production.
  ///
  /// See the [GraphQL Names specification](https://spec.graphql.org/draft/#sec-Names).
  S, ast::Name<S>, name, try try_name;

  /// Parses one committed GraphQLx path, root included.
  ///
  /// Rooted `::`-separated paths are a GraphQLx extension, so GraphQL has no
  /// corresponding grammar anchor. See [`path`].
  S in A, ast::Path<S, SimpleSpan, A>, path, try try_path;
}
