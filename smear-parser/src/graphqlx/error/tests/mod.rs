use crate::graphqlx::syntactic::{GraphqlxContext, GraphqlxFatalContext};

fn assert_context<'inp, C: GraphqlxContext<'inp>>() {}

#[test]
fn graphqlx_error_makes_a_context_over_str_and_slice() {
  assert_context::<GraphqlxFatalContext<'_, str>>();
  assert_context::<GraphqlxFatalContext<'_, [u8]>>();
}

mod expectation;
mod expression;
mod terminal;
