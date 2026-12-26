//! Evidence tests for numeric lookahead scaling (#3) and const-block comma nesting check (#7).

#![cfg(all(feature = "std", feature = "graphqlx"))]

use smear_lexer::{
  Tokens,
  graphqlx::syntactic::{
    SyntacticLexer, SyntacticState, SyntacticToken, SyntacticTokenKind as Kind,
  },
  limits::SyntacticLimits,
};
use tokora::{Aside, ReadFrontier, Scan};

/// Counts the total bytes inspected by `number_frontier` across all hex literals in
/// `const {0x1+0x1+...+0x1}` with `operands` hex literals joined without spaces.
fn hex_frontier_bytes(operands: usize) -> (usize, usize) {
  let mut src = String::from("const {");
  for i in 0..operands {
    if i > 0 {
      src.push('+');
    }
    src.push_str("0x1");
  }
  src.push('}');

  let mut state = SyntacticState::default();
  let mut at = 0usize;
  let mut scratch = ();
  let mut hex_tokens = 0usize;
  let mut frontier_bytes = 0usize;
  loop {
    let mut aside = Aside::Empty;
    let scan = <SyntacticLexer<'_, str> as tokora::Lexer<'_>>::scan(
      src.as_str(),
      at,
      &mut state,
      &mut aside,
      &mut scratch,
    );
    match scan {
      Scan::End { .. } | Scan::Halt { .. } => break,
      Scan::Token { kind, end, .. } => {
        if kind == Kind::LBrace {
          state.enter_const_block();
        } else if kind == Kind::RBrace {
          state.leave_const_block();
        }
        at = end;
      }
      Scan::Looked {
        kind,
        start,
        end,
        read,
      } => {
        if kind == Kind::Int {
          hex_tokens += 1;
          if let ReadFrontier::ReadTo(frontier) = read {
            frontier_bytes += frontier.saturating_sub(start);
          }
        }
        at = end;
      }
      Scan::Error { end, .. } => {
        at = end;
      }
    }
  }
  (hex_tokens, frontier_bytes)
}

#[test]
fn switch_3_numeric_lookahead_is_linear() {
  let (small_hex, small_bytes) = hex_frontier_bytes(16);
  let (large_hex, large_bytes) = hex_frontier_bytes(64);
  assert_eq!(small_hex, 16, "expected 16 hex literals");
  assert_eq!(large_hex, 64, "expected 64 hex literals");
  let ratio = (large_bytes as f64) / (small_bytes.max(1) as f64);
  eprintln!(
    "EVIDENCE switch#3: n=16 hex_frontier_bytes={small_bytes} (2n^2+n=528), n=64 hex_frontier_bytes={large_bytes} (2n^2+n=8256), ratio={ratio:.2}x for 4x input; expected linear lookahead (<= 8 bytes/token or ReadFrontier::Unbounded)"
  );
  assert!(
    large_bytes <= 8 * 64,
    "switch#3: quadratic numeric frontier scan: n=16 scanned {small_bytes} bytes, n=64 scanned {large_bytes} bytes ({ratio:.2}x for 4x input)"
  );
}

#[test]
fn switch_7_const_block_comma_respects_exceeded_nesting_ceiling() {
  let mut limits = SyntacticLimits::with_max_nesting_depth(0);
  limits.increase();
  let mut state = SyntacticState::new(limits);
  state.enter_const_block();

  let mut tokens = Tokens::<SyntacticLexer<'_, str>>::resume(",", 0, state);
  let first = tokens.next();
  let second = tokens.next();
  let halted = tokens.halt().copied();
  let first_result: Option<Result<SyntacticToken<&str>, _>> =
    first.as_ref().map(|item| item.data.clone().into());
  let refused = matches!(first_result, Some(Err(_))) && halted.is_some();
  eprintln!(
    "EVIDENCE switch#7: first={first_result:?}, second_is_none={}, halt={halted:?}; expected Err refusal and halt for depth 1 > ceiling 0",
    second.is_none()
  );
  assert!(
    refused,
    "switch#7: comma in const block escaped already-exceeded nesting ceiling: first={first_result:?}, halt={halted:?}"
  );
}
