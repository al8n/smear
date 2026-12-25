//! What each dialect has of its own types and no two dialects write twice.
//!
//! A macro is here where a function cannot be: the items name a dialect's tokens, errors or keywords, and
//! this module names none. The text is the same for every dialect, and what it makes lies in the dialect.
//!
//! - `lossless_error_impls!`: the error of a dialect's lossless parse takes what tokora finds;
//! - `lossless_door!`: the functions that run a parse;
//! - `lossless_drivers!`: one production run by itself, for the tests;
//! - `directive_location_predicate!`, `description_head_predicate!`: two questions about a token whose
//!   answers both dialects share.

/// Generates a dialect's `is_directive_location` from the one list of twenty spellings.
///
/// They are the eight of `ExecutableDirectiveLocation` and the twelve of `TypeSystemDirectiveLocation`,
/// the same ones in both dialects. The keywords of the two are types that have nothing to do with each
/// other, so it is a macro and no function.
macro_rules! directive_location_predicate {
  ($kw:path) => {
    /// Whether `keyword` is one of the **twenty** spellings `DirectiveLocation` admits: the
    /// eight of `ExecutableDirectiveLocation` and the twelve of `TypeSystemDirectiveLocation`.
    ///
    /// The lexer already tells `QUERY` from `query` — they are different `ContextualKeyword`
    /// variants — so this is a membership test over the projection and never a string comparison.
    #[inline]
    fn is_directive_location(keyword: $kw) -> bool {
      use $kw as DirectiveLocationKeyword;
      ::core::matches!(
        keyword,
        DirectiveLocationKeyword::QueryLocation
          | DirectiveLocationKeyword::MutationLocation
          | DirectiveLocationKeyword::SubscriptionLocation
          | DirectiveLocationKeyword::FieldLocation
          | DirectiveLocationKeyword::FragmentDefinitionLocation
          | DirectiveLocationKeyword::FragmentSpreadLocation
          | DirectiveLocationKeyword::InlineFragmentLocation
          | DirectiveLocationKeyword::VariableDefinitionLocation
          | DirectiveLocationKeyword::SchemaLocation
          | DirectiveLocationKeyword::ScalarLocation
          | DirectiveLocationKeyword::ObjectLocation
          | DirectiveLocationKeyword::FieldDefinitionLocation
          | DirectiveLocationKeyword::ArgumentDefinitionLocation
          | DirectiveLocationKeyword::InterfaceLocation
          | DirectiveLocationKeyword::UnionLocation
          | DirectiveLocationKeyword::EnumLocation
          | DirectiveLocationKeyword::EnumValueLocation
          | DirectiveLocationKeyword::InputObjectLocation
          | DirectiveLocationKeyword::InputFieldDefinitionLocation
          | DirectiveLocationKeyword::DirectiveDefinitionLocation
      )
    }
  };
}

/// Generates a dialect's `starts_description`: the two kinds of a string are the same in both dialects.
macro_rules! description_head_predicate {
  ($kind:path) => {
    /// Whether `head` opens a description — the one two-kind test a definition file makes
    /// repeatedly, and which the document dispatchers make once each.
    #[inline]
    pub(crate) fn starts_description(head: ::core::option::Option<$kind>) -> bool {
      use $kind as DescriptionHeadKind;
      ::core::matches!(
        head,
        ::core::option::Option::Some(
          DescriptionHeadKind::InlineString | DescriptionHeadKind::BlockString
        )
      )
    }
  };
}

/// Lets a dialect's error take what tokora can find wrong with a text, and a stop.
///
/// `unclosed` gives the name of each pair and the function that makes the error for it. A pair that is
/// not in the list is none of the dialect's, and is still an error.
macro_rules! lossless_error_impls {
  (
    errors       = $errors:ident;
    value        = $value:ident;
    token        = $token:ident;
    kind         = $kind:ident;
    lexer_errors = $lexer_errors:ident;
    error_data   = $error_data:ident;
    expectation  = $expectation:ident;
    unclosed     = { $($pair:literal => $ctor:ident),+ $(,)? };
  ) => {
    /// The lexer's errors as they are. Their span is not known here: whoever tells them knows it.
    impl<S>
      ::core::convert::From<$lexer_errors<char, ::tokora::state::LimitExceeded>>
      for $errors<S>
    {
      #[inline]
      fn from(err: $lexer_errors<char, ::tokora::state::LimitExceeded>) -> Self {
        $value::new(
          ::tokora::SimpleSpan::new(0, 0),
          $error_data::Lexer(err),
        )
        .into()
      }
    }

    impl<S, Lang: ?Sized, Set: ::core::clone::Clone + 'static>
      ::core::convert::From<::tokora::error::UnexpectedEot<usize, Lang, Set>> for $errors<S>
    {
      #[inline]
      fn from(err: ::tokora::error::UnexpectedEot<usize, Lang, Set>) -> Self {
        let off = err.offset();
        let span = ::tokora::SimpleSpan::new(off, off);
        if err.is_terminal() {
          $value::terminal_end_of_input(span).into()
        } else {
          $value::unexpected_end_of_input(span).into()
        }
      }
    }

    impl<'a, S, Lang: ?Sized>
      ::core::convert::From<
        ::tokora::error::UnexpectedToken<'a, $token<S>, $kind, ::tokora::SimpleSpan, Lang>,
      > for $errors<S>
    {
      #[inline]
      fn from(
        err: ::tokora::error::UnexpectedToken<
          'a,
          $token<S>,
          $kind,
          ::tokora::SimpleSpan,
          Lang,
        >,
      ) -> Self {
        let (span, found, expected) = err.into_components();
        match found {
          ::core::option::Option::Some(token) => {
            $value::unexpected_token(token.kind(), $expectation(expected), span).into()
          }
          ::core::option::Option::None => $value::unexpected_end_of_input(span).into(),
        }
      }
    }

    impl<S, Delimiter, Lang: ?Sized>
      ::core::convert::From<::tokora::error::Unclosed<Delimiter, ::tokora::SimpleSpan, Lang>>
      for $errors<S>
    {
      #[inline]
      fn from(err: ::tokora::error::Unclosed<Delimiter, ::tokora::SimpleSpan, Lang>) -> Self {
        let span = err.span();
        match err.name_ref() {
          $($pair => $value::$ctor(span).into(),)+
          _ => $value::new(
            span,
            $error_data::Other(::std::borrow::Cow::Borrowed("unclosed delimiter")),
          )
          .into(),
        }
      }
    }

    /// A stop as an error, for a caller that wants one type for both.
    ///
    /// `TerminalEndOfInput` is whatever ended the reading and no more text mends. The levels and the
    /// items that a parse may have, and its memory, say so themselves. A source that is not whole ends as a short one.
    impl<S> ::core::convert::From<::tokora::Halt<usize>> for $errors<S> {
      #[inline]
      fn from(halt: ::tokora::Halt<usize>) -> Self {
        use ::tokora::Halt;

        let at = *halt.at();
        let span = ::tokora::SimpleSpan::new(at, at);
        match halt {
          Halt::Incomplete { .. } => $value::unexpected_end_of_input(span),
          Halt::Depth { .. } => $value::nesting_limit_exceeded(span),
          Halt::Budget { .. } => $value::token_budget_exhausted(span),
          Halt::Memory { .. } => $value::out_of_memory(span),
          _ => $value::terminal_end_of_input(span),
        }
        .into()
      }
    }
  };
}

/// Makes a dialect's doors: `parse_lossless_document`, which runs a production over a text and makes the
/// tree, and with `lossless_roots!` a pair of functions for each of the three roots.
///
/// It fixes every type to the dialect's own, and stands once in each dialect's `runner`.
macro_rules! lossless_door {
  (
    dialect  = $dm:ident::$dl:ident;
    errors   = $errors:ident;
    value    = $value:ident;
    document = $dmod:ident::$dfn:ident;
    schema   = $smod:ident::$sfn:ident;
    request  = $rmod:ident::$rfn:ident;
  ) => {
    /// Where the errors of a parse go: it keeps them, and counts what the parse takes.
    pub(crate) type LosslessEmitter<'inp> =
      $crate::lossless::meter::Metered<::tokora::Verbose<$errors<&'inp str>>>;

    /// The context that a door runs a production in.
    pub(crate) type DoorContext<'inp> = ::tokora::ParserContext<
      'inp,
      $crate::$dm::$dl::Lexer<'inp, str>,
      $errors<&'inp str>,
      ::tokora::cst::Sink<'inp, $crate::$dm::$dl::Lexer<'inp, str>, LosslessEmitter<'inp>>,
      $crate::$dm::$dl::Brand,
    >;

    /// The input that a door hands to a production.
    pub(crate) type DoorInput<'inp> = ::tokora::Input<'inp, DoorContext<'inp>>;

    /// Runs `root` over `src` within `limits`, and makes the tree of what it took.
    ///
    /// `lend` is shown each error that the parse keeps, in the order in which they were told, while they
    /// still have their pieces of the source. A [`Parse`] has them without.
    ///
    /// # How a parse ends
    ///
    /// - The root gives `Ok`, or an error of the text, which it has told: what it left goes into the tree
    ///   token by token.
    /// - Something stopped it. The rest of the text is one token of the gap kind, and nothing of it is
    ///   read: a stop is no error of the text, so nothing that comes behind it is told. It is told
    ///   itself, once, behind the last token that was taken. A limit of the lexer's is told by the lexer,
    ///   with the token that it would not give. A budget of items that is spent is the last thing told,
    ///   and is told whatever the ceiling on diagnostics is.
    ///
    /// # Panics
    ///
    /// If the text is longer than
    /// [`Refused::MAX_SOURCE_LEN`](crate::lossless::Refused::MAX_SOURCE_LEN).
    pub(crate) fn parse_lossless_document<'inp>(
      src: &'inp str,
      limits: $crate::$dm::$dl::LexerState,
      root: impl ::core::ops::FnOnce(
        &mut DoorInput<'inp>,
      ) -> ::tokora::PResult<'inp, (), DoorContext<'inp>>,
      mut lend: impl ::core::ops::FnMut(&$value<&'inp str>),
    ) -> Parse {
      use ::tokora::{Failure, Halt, Limits, Verbose, cst, emitter::DiagnosticKind};

      let emitter = LosslessEmitter::new(Verbose::with_max_diagnostics(limits.max_diagnostics()));
      let bounds = Limits::DEFAULT
        .with_items(limits.max_produce_events())
        .with_levels(limits.parse_ceiling());
      let mut inp = DoorInput::with(src, limits, cst::Sink::new(emitter, profile()), bounds);

      let mut out = root(&mut inp);
      if !::core::matches!(out, ::core::result::Result::Err(Failure::Halt(_))) {
        out = inp.skip_while(|_| true).map(|_| ());
      }

      let end = inp.offset();
      let end = ::tokora::SimpleSpan::new(end, end);
      let mut refused_at = ::core::option::Option::None;
      let stop: ::core::option::Option<$value<&'inp str>> = match out {
        ::core::result::Result::Err(Failure::Halt(halt)) => match halt {
          Halt::Lexer { .. } => ::core::option::Option::None,
          Halt::Budget { .. } => {
            refused_at = ::core::option::Option::Some(end);
            ::core::option::Option::None
          }
          Halt::Depth { .. } => ::core::option::Option::Some($value::nesting_limit_exceeded(end)),
          Halt::Memory { .. } => ::core::option::Option::Some($value::out_of_memory(end)),
          _ => ::core::option::Option::Some($value::terminal_end_of_input(end)),
        },
        _ => ::core::option::Option::None,
      };
      if let ::core::option::Option::Some(stop) = stop {
        // The emitter keeps it or counts it, and the parse is over either way.
        let _ = inp.emit(end, stop.into());
      }

      let (parse, emitter, refusal) = $crate::lossless::runner::finish_parsed_root(
        src,
        cst::Cst::new(inp.into_emitter()),
        <K as $crate::lossless::KindSpace>::ROOT.raw(),
        <K as $crate::lossless::KindSpace>::NAME,
        refused_at,
      );
      for told in emitter.inner_ref().diagnostics() {
        let DiagnosticKind::Error(errors) = told.kind() else {
          continue;
        };
        if errors.is_empty() {
          lend(&$value::new(
            *told.span(),
            ErrorData::Other(::std::borrow::Cow::Borrowed("invalid syntax")),
          ));
        }
        for error in errors.iter() {
          match positioned(*told.span(), error) {
            ::core::option::Option::Some(positioned) => lend(&positioned),
            ::core::option::Option::None => lend(error),
          }
        }
      }
      if let ::core::option::Option::Some(refusal) = refusal {
        let all = ::tokora::SimpleSpan::new(0, src.len());
        lend(&match refusal {
          cst::FinishError::TooDeep { .. } => $value::nesting_limit_exceeded(all),
          _ => $value::out_of_memory(all),
        });
      }
      if let ::core::option::Option::Some(at) = refused_at {
        lend(&$value::token_budget_exhausted(at));
      }
      parse
    }

    /// A limit of the lexer's with its place, if `error` is one without: the state that has met it knows
    /// no place, and the emitter was told of it with one, `span`.
    #[cold]
    #[inline(never)]
    fn positioned<'inp>(
      span: ::tokora::SimpleSpan,
      error: &$value<&'inp str>,
    ) -> ::core::option::Option<$value<&'inp str>> {
      let zero = ::tokora::SimpleSpan::new(0, 0);
      let ErrorData::Lexer(batch) = error.data() else {
        return ::core::option::Option::None;
      };
      let has_no_place = |error: &LexerError<char, ::tokora::state::LimitExceeded>| {
        error.span() == zero && ::core::matches!(error.data(), LexerErrorData::State(_))
      };
      if span.is_empty() || !batch.iter().any(has_no_place) {
        return ::core::option::Option::None;
      }
      let mut positioned = LexerErrors::with_capacity(batch.len());
      for error in batch.iter() {
        positioned.push(match error.data() {
          LexerErrorData::State(limit) if error.span() == zero => {
            LexerError::const_new(span, LexerErrorData::State(*limit))
          }
          _ => error.clone(),
        });
      }
      ::core::option::Option::Some($value::new(error.span(), ErrorData::Lexer(positioned)))
    }

    $crate::lossless::lossless_roots! {
      $dm::$dl;
      fn document_root / document_root_from => $dmod::$dfn;
      fn type_system_document_root / type_system_document_root_from => $smod::$sfn;
      fn executable_document_root / executable_document_root_from => $rmod::$rfn;
    }
  };
}

/// The pair of functions for each root: over a text, and over whatever may be one.
macro_rules! lossless_roots {
  (
    $dm:ident::$dl:ident;
    $(fn $name:ident / $from:ident => $pmod:ident::$pfn:ident;)*
  ) => {$(
    /// This root over a text.
    pub(crate) fn $name(src: &str, limits: $crate::$dm::$dl::LexerState) -> Parse {
      parse_lossless_document(src, limits, super::$pmod::$pfn, |_| {})
    }

    /// This root over a source that has a text, or is refused.
    pub(crate) fn $from<Src>(
      src: &Src,
      limits: $crate::$dm::$dl::LexerState,
    ) -> ::core::result::Result<Parse, $crate::lossless::Refused>
    where
      Src: $crate::lossless::LosslessSource + ?::core::marker::Sized,
    {
      $crate::lossless::LosslessSource::lossless_view(src)
        .as_text()
        .map(|text| $name(text, limits))
    }
  )*};
}

/// Makes a function for each production that runs it by itself over a text, for the tests: through the
/// dialect's own door, within the limits that it has by default.
///
/// `(mark)` behind the production is a mark that it is given, set in front of it. `[..]` holds its other
/// arguments.
macro_rules! lossless_drivers {
  (
    dialect = $dm:ident::$dl:ident;

    $(#[$modmeta:meta])*
    mod $modname:ident;
    $(
      $(#[$meta:meta])*
      fn $name:ident => $production:ident $(($mark:ident))? $([$($extra:expr),+ $(,)?])?;
    )*
  ) => {
    $(#[$modmeta])*
    #[cfg(feature = "test-support")]
    #[doc(hidden)]
    pub mod $modname {
      #[allow(unused_imports)]
      use super::super::value::Constness;

      $(
        $(#[$meta])*
        pub fn $name(src: &str) -> $crate::$dm::$dl::Parse {
          $crate::$dm::$dl::runner::parse_lossless_document(
            src,
            ::core::default::Default::default(),
            |inp| {
              $(let $mark = inp.cst_mark();)?
              super::$production(inp $(, $mark)? $($(, $extra)+)?)
            },
            |_| {},
          )
        }
      )*
    }
  };
}

pub(crate) use description_head_predicate;
pub(crate) use directive_location_predicate;
pub(crate) use lossless_door;
pub(crate) use lossless_drivers;
pub(crate) use lossless_error_impls;
pub(crate) use lossless_roots;
