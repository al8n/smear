use std::{format, string::String};

use smear_parser::{
  graphql::{
    GraphQL,
    ast::ExecutableDocument,
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use super::{find, get_operation};
use crate::StartError;

fn parse_doc(source: &str) -> ExecutableDocument<&str> {
  Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(source)
  .unwrap_or_else(|errors| panic!("fixture document does not parse: {errors:?}\n---\n{source}"))
}

#[test]
fn get_operation_rows() {
  let single = parse_doc("{ a }");
  let op = get_operation(&single, None).expect("single anonymous operation resolves");
  assert!(op.is_shorthand());

  let two = parse_doc("query A { a } query B { b }");
  assert_eq!(
    get_operation(&two, None),
    Err(StartError::AmbiguousOperation)
  );
  assert_eq!(
    get_operation(&two, Some("x")),
    Err(StartError::UnknownOperation)
  );
  let op_b = get_operation(&two, Some("B")).expect("named operation resolves");
  assert_eq!(
    op_b.unwrap_named_ref().name().map(|name| *name.source()),
    Some("B")
  );

  let no_op = parse_doc("fragment F on Query { a }");
  assert_eq!(get_operation(&no_op, None), Err(StartError::NoOperation));
  assert_eq!(
    get_operation(&no_op, Some("x")),
    Err(StartError::UnknownOperation)
  );
}

#[test]
fn find_charges_one_unit_before_each_definition() {
  let mut source = String::new();
  for index in 0..512u32 {
    source.push_str(&format!("query q{index} {{ a }}\n"));
  }
  let doc = parse_doc(&source);

  // Admits 8 calls and refuses the 9th: q511 is refused after 9 calls and 8 admitted reads.
  let mut calls = 0u32;
  let mut admitted = 0u32;
  let refused = find(&doc, Some("q511"), || {
    calls += 1;
    if calls <= 8 {
      admitted += 1;
      true
    } else {
      false
    }
  });
  assert_eq!(refused, Err(StartError::OperationLookupRefused));
  assert_eq!(calls, 9);
  assert_eq!(admitted, 8);

  // Specifically target the 9th definition (q8): if a definition is read before charging,
  // `find` returns `Ok(q8)` instead of refusing on the 9th charge.
  let mut calls_q8 = 0u32;
  let refused_q8 = find(&doc, Some("q8"), || {
    calls_q8 += 1;
    calls_q8 <= 8
  });
  assert_eq!(refused_q8, Err(StartError::OperationLookupRefused));
  assert_eq!(calls_q8, 9);

  // Zero-admit charge refuses before reading q0.
  let mut calls_q0 = 0u32;
  let refused_q0 = find(&doc, Some("q0"), || {
    calls_q0 += 1;
    false
  });
  assert_eq!(refused_q0, Err(StartError::OperationLookupRefused));
  assert_eq!(calls_q0, 1);

  // Always-admit counting charge finds q511 after 512 calls and agrees with `get_operation`.
  let mut all_calls = 0u32;
  let found = find(&doc, Some("q511"), || {
    all_calls += 1;
    true
  })
  .expect("q511 exists");
  assert_eq!(all_calls, 512);
  let via_get = get_operation(&doc, Some("q511")).expect("get_operation finds q511");
  assert!(core::ptr::eq(found, via_get));
}
