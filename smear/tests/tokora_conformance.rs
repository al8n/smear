//! Holds smear's four lexers to the contract that a parser's input rests on.
//!
//! tokora's kit scans each place of a text again, and gives the same text to a parse that goes
//! straight through, to one that looks far ahead and to one that goes back. Then it cuts the text at
//! every place, as a stream would, and goes on from there in another buffer: nothing may have been
//! given that more text changes. A lexer that surfaces trivia may leave no byte out, which the kit
//! asks of the two lossless ones by itself.

#![cfg(all(feature = "std", any(feature = "graphql", feature = "graphqlx")))]

use smear::lexer::tk::conformance::Harness;

/// Valid documents spanning query and schema shapes, plus small hand-written
/// edge cases (block strings, escapes, comments, commas, unicode).
const VALID: &[&str] = &[
  include_str!("fixtures/executables/bench_01_tiny_simple.graphql"),
  include_str!("fixtures/executables/bench_05_medium_fragments.graphql"),
  include_str!("fixtures/executables/kitchen-sink_canonical.graphql"),
  "",
  "   ",
  "\n\t\r\n",
  "# just a comment",
  "# comment with no trailing newline",
  "{a}",
  "{ a b c }",
  "query Q($v: Int = 3) @dir(a: 1.5e-3) { f(x: \"s\") { ...F } }",
  "\"\"\"block\nstring\"\"\"",
  "\"\"\"esc \\\"\"\" done\"\"\"",
  "\"inline \\u0041 \\n \\\\ \\\"\"",
  "\"\"\"\"\"\"",
  "1 -1 0 1.0 1e10 -1.5E-10",
  "a,b,,,c",
  "\u{feff}{ a }",
  "{ \u{00e9}\u{4e2d}\u{6587} }",
];

/// Malformed inputs: the contract must hold on the error paths too.
const INVALID: &[&str] = &[
  "\"unterminated",
  "\"\"\"unterminated block",
  "\"bad escape \\q\"",
  "\"\\u00\"",
  "1.2.3",
  "1e",
  "-",
  "..",
  "....",
  "$",
  "@",
  "!@#$%^&*",
  "\"\\u{110000}\"",
  "\u{0000}\u{0001}",
];

/// Texts that are one long item whole and shorter items when they are cut. They show whether a lexer
/// says how far it looked: `-` is a token of its own, `-.` is none, and `-.5` is one float, so a
/// lexer that gave the `-` of `-.` for sure would be wrong about `-.5`.
const FRONTIER: &[&str] = &[
  "-.5", "-.", "-.5e3", ".5", "0.", "-0.5", "1.0", "1e10", "1.5e-3", "0x1F", "0x1.8p3", "0b10",
];

/// Holds `$lexer`, which begins in `$state`, to its contract over the shared texts and `$more`.
macro_rules! holds {
  ($lexer:ty, $state:expr, $more:expr) => {
    for text in VALID.iter().chain(INVALID).chain(FRONTIER).chain($more) {
      let text: &str = text;
      let copy = String::from(text);
      let kit = Harness::<$lexer>::starting_in($state);
      kit.run(text);
      kit.run_moved(text, &copy);
    }
  };
}

#[cfg(feature = "graphql")]
mod graphql {
  use super::*;
  use smear::lexer::{
    graphql::{lossless::LosslessLexer, syntactic::SyntacticLexer},
    limits::{LosslessLimits, SyntacticLimits},
  };

  /// Texts that a low nesting ceiling refuses, each at another place.
  const DEEP: &[&str] = &["{a{b{c}}}", "((a", "[[[1]]]"];

  #[test]
  fn the_syntactic_lexer_keeps_its_contract() {
    holds!(SyntacticLexer<'_, str>, SyntacticLimits::new(), DEEP);
    holds!(
      SyntacticLexer<'_, str>,
      SyntacticLimits::with_max_nesting_depth(1),
      DEEP
    );
  }

  #[test]
  fn the_lossless_lexer_keeps_its_contract() {
    holds!(LosslessLexer<'_, &str>, LosslessLimits::new(), DEEP);
    holds!(
      LosslessLexer<'_, &str>,
      LosslessLimits::with_max_nesting_depth(1),
      DEEP
    );
  }
}

#[cfg(feature = "graphqlx")]
mod graphqlx {
  use super::*;
  use smear::lexer::graphqlx::{
    lossless::{LosslessLexer, LosslessState},
    syntactic::{SyntacticLexer, SyntacticState},
  };

  /// The dialect's own sources, each its cases joined by `\n`: typed numbers, a hexadecimal float's
  /// decimal exponent, `char` literals, `/`, `%` and `<<`, a name before a quote, every `>`, and
  /// every place a `-` stands.
  const DIALECT: &[&str] = &[
    "1u8\n-3i256\n0xFF_u32\n0b1010u8\n0o17i16\n0u0",
    "1.5f32\n1f64\n1e3_f32\n0x1p3f32",
    "0x1p10\n0x1p1_0\n0x1p1f\n-0x1p1A\n0x1.8p-1e\n0x1pf",
    "'a'\n'\\n'\n'\\u{1F600}'\n'\\''\n'\"'\n'\u{1}'\n''\n'ab'\n'\\u12'\n'a",
    "1 / 2 % 3",
    "b\"ab\"\nr\"x\"\nenum E { A\"d\" B }\nb'a'",
    "1 << 2 >> 3\nPage<Edge<User>>\nBox< <",
    "HOUR-1\nHOUR -1\n- 1\n1e-5\n-.5\n-0x\n-5\n-2.5\n-0xFF\n--5\n-x\n-",
  ];

  #[test]
  fn the_syntactic_lexer_keeps_its_contract() {
    let outside = SyntacticState::default();
    let mut block = outside;
    block.enter_const_block();
    holds!(SyntacticLexer<'_, str>, outside, DIALECT);
    holds!(SyntacticLexer<'_, str>, block, DIALECT);
  }

  #[test]
  fn the_lossless_lexer_keeps_its_contract() {
    let outside = LosslessState::default();
    let mut block = outside;
    block.enter_const_block();
    holds!(LosslessLexer<'_, &str>, outside, DIALECT);
    holds!(LosslessLexer<'_, &str>, block, DIALECT);
  }
}
