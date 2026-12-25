//! What GraphQL's syntactic productions answer on `main`: see `run.sh`.

mod questions;

use questions::{Question, hash, run};
use smear_parser::lexer::tokora::{
  FatalContext, Parse as _, Parser, ParserContext, SimpleSpan,
  cache::DefaultCache,
  emitter::{DiagnosticKind, Verbose},
  input::TokenBudget,
};
use smear_parser::{
  graphql::{
    GraphQL,
    ast::*,
    error::GraphqlErrors,
    syntactic::{GraphqlInput, GraphqlLexer},
  },
  lexer::limits::SyntacticLimits,
};

type Lx<'inp, Src> = GraphqlLexer<'inp, Src>;
type Vx<'inp> = ParserContext<
  'inp,
  Lx<'inp, str>,
  Verbose<GraphqlErrors<&'inp str>, SimpleSpan, GraphQL>,
  DefaultCache<'inp, Lx<'inp, str>>,
  GraphQL,
>;
type Fx<'inp> = FatalContext<'inp, Lx<'inp, str>, GraphqlErrors<&'inp str>, GraphQL>;

macro_rules! doors {
  ($($root:ident),+; $($node:ident),+) => {
    const NAMES: &[&str] = &[$(stringify!($root),)+ $(stringify!($node),)+];
    const ROOTS: usize = [$(stringify!($root)),+].len();

    fn answer<'inp>(q: &Question<'inp>) -> String {
      let limits = q.depth.map_or_else(SyntacticLimits::default, SyntacticLimits::with_max_nesting_depth);
      let mut number = 0;
      $(doors!(@one $root, q, number, limits);)+
      $(doors!(@one $node, q, number, limits);)+
      let _ = number;
      unreachable!()
    }
  };
  (@one $node:ident, $q:ident, $number:ident, $limits:ident) => {
    if $q.production == $number {
      if $q.bytes {
        let out = Parser::with_parser::<Lx<'_, [u8]>, $node<&[u8]>, GraphqlErrors<&[u8]>, _, GraphQL>($node::<&[u8]>::graphql)
          .parse_slice_with_state($q.text.as_bytes(), $limits);
        return match out {
          Ok(tree) => hash(&tree),
          Err(errors) => format!("{errors:?}"),
        };
      }
      let budget = TokenBudget::with_limitation($q.items);
      let read = if $q.collects {
        Parser::with_parser_and_context::<Lx<'inp, str>, _, Vx<'inp>, _, GraphQL>(
          |inp: &mut GraphqlInput<'inp, '_, str, Vx<'inp>>| {
            let out = $node::<&str>::graphql(inp);
            let mut said = match out {
              Ok(tree) => hash(&tree),
              Err(errors) => format!("{errors:?}"),
            };
            let next = match inp.next_or_stop() {
              Ok(Some(token)) => format!(" next {:?}", token.span),
              Ok(None) => " end".to_owned(),
              Err(_) => " stopped".to_owned(),
            };
            for told in inp.emitter_ref().diagnostics() {
              if let DiagnosticKind::Error(errors) = told.kind() {
                said += &format!(" told {:?} {errors:?}", told.span());
              }
            }
            said += &next;
            Ok::<_, GraphqlErrors<&'inp str>>(said)
          },
          ParserContext::of(Verbose::default()).with_token_budget(budget),
        )
        .parse_str_with_state($q.text, $limits)
      } else {
        Parser::with_parser_and_context::<Lx<'inp, str>, _, Fx<'inp>, _, GraphQL>(
          |inp: &mut GraphqlInput<'inp, '_, str, Fx<'inp>>| {
            let out = $node::<&str>::graphql(inp);
            let mut said = match out {
              Ok(tree) => hash(&tree),
              Err(errors) => format!("{errors:?}"),
            };
            said += &match inp.next_or_stop() {
              Ok(Some(token)) => format!(" next {:?}", token.span),
              Ok(None) => " end".to_owned(),
              Err(_) => " stopped".to_owned(),
            };
            Ok::<_, GraphqlErrors<&'inp str>>(said)
          },
          Fx::<'inp>::of(Default::default()).with_token_budget(budget),
        )
        .parse_str_with_state($q.text, $limits)
      };
      return read.unwrap_or_else(|errors: GraphqlErrors<&str>| format!("outer {errors:?}"));
    }
    $number += 1;
  };
}
productions!(doors);

fn main() {
  run(NAMES, ROOTS, answer);
}
