//! The four refusals of tokora's flat expression driver, as this dialect's containers hold them.
//!
//! No parse raises one, so each cell reads the value its conversion builds: where it stands, what
//! it expects, and whether it ends the parse.

use tokora::{
  SimpleSpan as Span,
  error::{MaybeTerminal, NonAssociativeChain, PrattStackFull, UnexpectedEoLhs, UnexpectedEoRhs},
};

use crate::graphqlx::{
  GraphQLx,
  error::{ErrorData, Expectation, GraphqlxErrors},
};

type Errs = GraphqlxErrors<&'static str>;

/// The expectation of a token refusal, and none for any other error.
fn expected<S, T, StateError>(
  data: &ErrorData<S, T, char, Expectation, StateError>,
) -> Option<Expectation> {
  match data {
    ErrorData::UnexpectedToken(refusal) => Some(*refusal.expected()),
    _ => None,
  }
}

#[test]
fn a_missing_operand_routes_on_its_terminal_mark() {
  let cases: [(Errs, Errs); 2] = [
    (
      UnexpectedEoLhs::<usize, GraphQLx>::eolhs_of(7).into(),
      UnexpectedEoLhs::<usize, GraphQLx>::eolhs_of(7)
        .into_terminal()
        .into(),
    ),
    (
      UnexpectedEoRhs::<usize, GraphQLx>::eorhs_of(7).into(),
      UnexpectedEoRhs::<usize, GraphQLx>::eorhs_of(7)
        .into_terminal()
        .into(),
    ),
  ];
  for (missing, stopped) in cases {
    assert_eq!(missing.len(), 1);
    assert_eq!(missing[0].span(), Span::new(7, 7));
    assert!(!missing.is_terminal());
    assert_eq!(
      expected(missing[0].data()),
      Some(Expectation::ConstInputValue)
    );
    assert_eq!(stopped.len(), 1);
    assert_eq!(stopped[0].span(), Span::new(7, 7));
    assert!(stopped.is_terminal());
  }
}

#[test]
fn a_repeated_non_associative_operator_is_a_token_refusal() {
  let errors: Errs = NonAssociativeChain::<usize, GraphQLx>::of(4).into();
  assert_eq!(errors.len(), 1);
  assert_eq!(errors[0].span(), Span::new(4, 4));
  assert!(!errors.is_terminal());
  assert_eq!(expected(errors[0].data()), Some(Expectation::Unspecified));
}

#[test]
fn a_full_operator_stack_ends_the_parse() {
  let errors: Errs = PrattStackFull::<usize, GraphQLx>::of(9, 32).into();
  assert_eq!(errors.len(), 1);
  assert_eq!(errors[0].span(), Span::new(9, 9));
  assert!(errors.is_terminal());
}

/// The lossless container holds each refusal as the syntactic one does.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn the_lossless_container_holds_each_refusal_alike() {
  type Lossless = crate::graphqlx::lossless::GraphqlxLosslessErrors<&'static str>;

  let cells: [(Lossless, usize, bool, Option<Expectation>); 5] = [
    (
      UnexpectedEoLhs::<usize, GraphQLx>::eolhs_of(7).into(),
      7,
      false,
      Some(Expectation::ConstInputValue),
    ),
    (
      UnexpectedEoRhs::<usize, GraphQLx>::eorhs_of(7).into(),
      7,
      false,
      Some(Expectation::ConstInputValue),
    ),
    (
      UnexpectedEoRhs::<usize, GraphQLx>::eorhs_of(7)
        .into_terminal()
        .into(),
      7,
      true,
      None,
    ),
    (
      NonAssociativeChain::<usize, GraphQLx>::of(4).into(),
      4,
      false,
      Some(Expectation::Unspecified),
    ),
    (
      PrattStackFull::<usize, GraphQLx>::of(9, 32).into(),
      9,
      true,
      None,
    ),
  ];
  for (errors, at, terminal, expectation) in cells {
    assert_eq!(errors.len(), 1);
    assert_eq!(errors[0].span(), Span::new(at, at));
    assert_eq!(errors.is_terminal(), terminal);
    assert_eq!(expected(errors[0].data()), expectation);
  }
}
