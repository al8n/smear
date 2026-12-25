//! What GraphQLx's syntactic productions answer on this branch: see `run.sh`.

mod questions;

use questions::{Question, hash, run};
use smear_parser::lexer::tokora::emitter::DiagnosticKind;
use smear_parser::{
  graphqlx::{
    GraphQLx,
    ast::*,
    error::GraphqlxErrors,
    syntactic::{self, GraphqlxFatalContext, GraphqlxInput, GraphqlxLexer},
  },
  lexer::{graphqlx::syntactic::SyntacticState, limits::SyntacticLimits},
  tk::{Failure, Fatal, Limits, ParserContext, Verbose, parse::parse_with},
};

type Vx<'inp> = ParserContext<
  'inp,
  GraphqlxLexer<'inp, str>,
  GraphqlxErrors<&'inp str>,
  Verbose<GraphqlxErrors<&'inp str>>,
  GraphQLx,
>;
type Fx<'inp> = GraphqlxFatalContext<'inp, str>;

macro_rules! call {
  ($node:ident plain, $inp:ident) => {
    $node::graphqlx($inp)
  };
  ($node:ident $method:ident, $inp:ident) => {
    $node::<&str>::$method($inp)
  };
}

macro_rules! doors {
  ($($root:ident),+; $($node:ident $method:ident),+) => {
    const NAMES: &[&str] = &[$(stringify!($root),)+ $(concat!(stringify!($node), "_", stringify!($method)),)+];
    const ROOTS: usize = [$(stringify!($root)),+].len();

    fn answer<'inp>(q: &Question<'inp>) -> String {
      let limits = q.depth.map_or_else(SyntacticLimits::default, SyntacticLimits::with_max_nesting_depth);
      let limits = SyntacticState::new(limits);
      let mut number = 0;
      $(doors!(@one $root graphqlx, q, number, limits);)+
      $(doors!(@one $node $method, q, number, limits);)+
      let _ = number;
      unreachable!()
    }
  };
  (@one $node:ident $method:ident, $q:ident, $number:ident, $limits:ident) => {
    if $q.production == $number {
      if $q.bytes {
        return match syntactic::parse_with::<[u8], _>(Document::<&[u8]>::graphqlx, $q.text.as_bytes(), $limits) {
          Ok(tree) => hash(&tree),
          Err(errors) => format!("{errors:?}"),
        };
      }
      let items = Limits { items: $q.items, ..Limits::DEFAULT };
      if $q.collects {
        let ((said, next), emitter) = {
          let mut next = String::new();
          let (out, emitter) = parse_with::<Vx<'inp>, _>(
            |inp: &mut GraphqlxInput<'inp, Vx<'inp>>| {
              let out = call!($node $method, inp);
              let said = match out {
                Ok(tree) => hash(&tree),
                Err(failure) => format!("{:?}", Failure::into_error(failure)),
              };
              next = match inp.next() {
                Ok(Some(token)) => format!(" next {:?}", token.span),
                Ok(None) => " end".to_owned(),
                Err(_) => " stopped".to_owned(),
              };
              Ok(said)
            },
            $q.text,
            $limits,
            Verbose::default(),
            items,
          );
          ((out.unwrap_or_else(|_| "outer".to_owned()), next), emitter)
        };
        let mut said = said;
        for told in emitter.diagnostics() {
          if let DiagnosticKind::Error(errors) = told.kind() {
            said += &format!(" told {:?} {errors:?}", told.span());
          }
        }
        return said + &next;
      }
      let (out, _) = parse_with::<Fx<'inp>, _>(
        |inp: &mut GraphqlxInput<'inp, Fx<'inp>>| {
          let out = call!($node $method, inp);
          let mut said = match out {
            Ok(tree) => hash(&tree),
            Err(failure) => format!("{:?}", Failure::into_error(failure)),
          };
          said += &match inp.next() {
            Ok(Some(token)) => format!(" next {:?}", token.span),
            Ok(None) => " end".to_owned(),
            Err(_) => " stopped".to_owned(),
          };
          Ok(said)
        },
        $q.text,
        $limits,
        Fatal,
        items,
      );
      return out.unwrap_or_else(|_| "outer".to_owned());
    }
    $number += 1;
  };
}
productions!(doors);

fn main() {
  run(NAMES, ROOTS, answer);
}
