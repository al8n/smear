//! Draft §2.9's cooking, through the `Cow` conversions on the literal types.
//!
//! # Where the expectations come from
//!
//! Not from this crate. The block-string values below were read off `apollo-parser` 0.8.6 — a
//! different organisation's GraphQL implementation, already a dev-dependency of `smear`'s response
//! writer for exactly this purpose — driven over the same literals. Re-deriving them from draft
//! §2.9.4's prose would have reproduced whatever misreading wrote the algorithm in the first
//! place, which is how the worked example below came to be the case this crate got wrong.
//!
//! `apollo-parser` cannot be the oracle for the braced `\u{X…}` escape: it predates that spelling
//! and rejects the literal outright. That one is settled by the character it names.
//!
//! That provenance stays live rather than being a note about how these numbers were once obtained.
//! These conversions run the decoder's walks in `value`, which `smear`'s response writer runs too,
//! and `smear`'s `tests/json_writer.rs` holds that writer to `apollo-parser` on block strings and on
//! inline escapes — so a drift here has a gate to get past that is not this file.

use std::{borrow::Cow, format, string::String, vec::Vec};

use tokora::{
  SimpleSpan,
  logos::Lexer,
  utils::{Lexeme, PositionedChar},
};

use super::{
  LitBlockStr, LitComplexInlineStr, LitInlineStr, LitStr, SealedWrapper,
  inline::{BytesStringToken, StringToken, lex_inline_str_from_bytes, lex_inline_str_from_str},
};
use crate::{
  SyntaxErrorKind,
  error::{
    FixedUnicodeEscapeError, InvalidUnicodeHexDigits, InvalidUnicodeSequence, StringError,
    StringErrors, UnicodeError,
  },
};

/// Cooks a literal the way a consumer would: lex it, then convert.
fn cook(literal: &str) -> Cow<'_, str> {
  match LitStr::try_from(literal) {
    Ok(LitStr::Inline(inline)) => inline.into(),
    Ok(LitStr::Block(block)) => block.into(),
    Err(errors) => panic!("`{literal}` is a literal this lexer accepts: {errors:?}"),
  }
}

/// Whether the literal took the variant that costs nothing.
fn is_plain(literal: &str) -> bool {
  match LitStr::try_from(literal) {
    Ok(LitStr::Inline(inline)) => matches!(inline, LitInlineStr::Plain(_)),
    Ok(LitStr::Block(block)) => matches!(block, LitBlockStr::Plain(_)),
    Err(errors) => panic!("`{literal}` is a literal this lexer accepts: {errors:?}"),
  }
}

/// A braced escape is a character, and reaching it is not a panic.
///
/// `normalize_str_to_string`'s `read_hex4` used to read the `{` as a hex digit and abort, so this
/// conversion could not be asked about a literal `handle_braced_escape_unicode` — in the module
/// beside it — accepts. An astral one was the shortest way to say it.
#[test]
fn a_braced_unicode_escape_is_a_character() {
  assert_eq!(cook(r#""\u{1F600}""#), "\u{1f600}");
  assert_eq!(cook(r#""\u{41}""#), "A");
  assert_eq!(cook(r#""\u{a}""#), "\n");
  assert_eq!(cook(r#""\u{10FFFF}""#), "\u{10ffff}");
  assert_eq!(cook(r#""caf\u{e9} \u{1f600}""#), "caf\u{e9} \u{1f600}");

  // The braced form and the fixed-width forms name the same characters, so they cook the same.
  assert_eq!(cook(r#""\u{41}""#), cook(r#""A""#));
  assert_eq!(cook(r#""\u{1F600}""#), cook(r#""😀""#));
}

/// The rest of draft §2.9.1, so the arm the braced escape was added beside stays covered.
#[test]
fn every_other_escape_cooks_to_its_character() {
  assert_eq!(cook(r#""a\"b""#), "a\"b");
  assert_eq!(cook(r#""a\\b""#), "a\\b");
  assert_eq!(cook(r#""a\/b""#), "a/b");
  assert_eq!(cook(r#""\b\f\n\r\t""#), "\u{8}\u{c}\n\r\t");
  assert_eq!(cook(r#""A""#), "A");
  assert_eq!(cook(r#""é""#), "\u{e9}");
  // A surrogate pair is two escapes naming one character.
  assert_eq!(cook(r#""😀""#), "\u{1f600}");
  assert_eq!(cook(r#""aABb""#), "aABb");
  // The fixed-width spellings, one of them a surrogate PAIR naming a single character.
  assert_eq!(cook(r#""\u0041""#), "A");
  assert_eq!(cook(r#""\u00e9""#), "\u{e9}");
  assert_eq!(cook(r#""\ud83d\ude00""#), "\u{1f600}");
}

/// The two variants answer the same question, which is the only way this door means anything.
///
/// `Plain` used to hand back the source *with* its delimiters while `Complex` handed back a cooked
/// value, so one literal had two readings and nothing said which was intended. It is the value:
/// `as_str`, `Deref`, `AsRef` and `From<…> for &str` already answer the spelling, and a
/// `Cow` return type only earns its keep if `Plain` is the *borrowed* case of the same answer.
///
/// Every pair below spells one value two ways — once so the lexer calls it `Plain`, once so it
/// calls it `Complex` — and the discriminants are asserted so that a future change which routed
/// everything through one arm could not quietly leave the other untested.
#[test]
fn plain_and_complex_answer_the_same_question() {
  const PAIRS: &[(&str, &str, &str)] = &[
    // value        plain spelling             complex spelling
    ("A", r#""A""#, r#""\u0041""#),
    ("a/b", r#""a/b""#, r#""a\/b""#),
    ("\u{1f600}", "\"\u{1f600}\"", r#""\u{1F600}""#),
    ("a", r#""""a""""#, "\"\"\"\na\n\"\"\""),
    ("a\nb", "\"\"\"a\nb\"\"\"", "\"\"\"\na\nb\n\"\"\""),
  ];

  for (value, plain, complex) in PAIRS {
    assert!(is_plain(plain), "`{plain}` was expected to lex as `Plain`");
    assert!(
      !is_plain(complex),
      "`{complex}` was expected to lex as `Complex`"
    );
    assert_eq!(cook(plain), *value, "plain spelling `{plain}`");
    assert_eq!(cook(complex), *value, "complex spelling `{complex}`");
  }

  // The empty literals have no escaped twin, and they are where the old disagreement was loudest:
  // `Cow::from` of `""` was the two-character string `""`.
  assert_eq!(cook(r#""""#), "");
  assert_eq!(cook(r#""""""""#), "");
}

/// `Plain` borrows, which is the whole reason this conversion returns a [`Cow`].
#[test]
fn a_plain_literal_is_borrowed_and_not_rebuilt() {
  assert!(matches!(cook(r#""plain""#), Cow::Borrowed("plain")));
  assert!(matches!(cook(r#""""plain""""#), Cow::Borrowed("plain")));
}

/// Draft §2.9.4's own worked example, which is the case the old dedent got wrong.
///
/// Two separate mistakes met on it. The dedent skipped the first *kept* line, where step 4 exempts
/// only the first line of the raw split — a different line whenever the block opens with a
/// terminator, which this example does — so `Hello,` kept the four spaces the algorithm removes.
/// And the empty line that the *last* terminator opens was never counted as a line at all, so
/// step 6 could not drop it and the value ended in a stray line feed.
#[test]
fn the_worked_example_from_2_9_4() {
  const EXPECTED: &str = "Hello,\n  World!\n\nYours,\n  GraphQL.";

  // As the specification prints it, and again with the closing delimiter at column 0 — the second
  // shape is the one that makes the last line a blank the split has to produce before step 6 can
  // remove it.
  assert_eq!(
    cook("\"\"\"\n    Hello,\n      World!\n\n    Yours,\n      GraphQL.\n    \"\"\""),
    EXPECTED
  );
  assert_eq!(
    cook("\"\"\"\n    Hello,\n      World!\n\n    Yours,\n      GraphQL.\n\"\"\""),
    EXPECTED
  );
}

/// Step 4 dedents a *blank* line too, which is visible only when one carries more whitespace than
/// the common indent.
#[test]
fn a_blank_line_is_dedented_like_any_other() {
  // Common indent 2; the middle line's four spaces become two rather than staying four.
  assert_eq!(cook("\"\"\"\n  a\n    \n  b\n\"\"\""), "a\n  \nb");
  // Its own indent is all it can lose.
  assert_eq!(cook("\"\"\"\n    a\n  \n    b\n\"\"\""), "a\n\nb");
}

/// The last line of the raw split exists even though nothing terminates it.
///
/// `"""a\n"""` is two lines — `a` and `` — and the second is a trailing blank. Missing it made
/// this literal plain, so it took the borrowing arm and cooked to its own spelling, newline
/// and all.
#[test]
fn a_trailing_terminator_opens_a_line_that_gets_trimmed() {
  assert_eq!(cook("\"\"\"a\n\"\"\""), "a");
  assert_eq!(cook("\"\"\"\na\n\"\"\""), "a");
  assert_eq!(cook("\"\"\"\ncontent\n\n\"\"\""), "content");
  assert_eq!(cook("\"\"\"a\n  b\n    c\n\"\"\""), "a\nb\n  c");
  assert!(
    !is_plain("\"\"\"a\n\"\"\""),
    "a literal whose value is not its inner spelling cannot take the borrowing arm"
  );
}

/// The remaining §2.9.4 rules, so the two repairs above are not the only thing this file pins.
#[test]
fn the_rest_of_2_9_4() {
  assert_eq!(cook(r#""""plain""""#), "plain");
  // A tab is one indentation character, exactly as a space is.
  assert_eq!(cook("\"\"\"\n\t\ta\n\t\t\tb\n\"\"\""), "a\n\tb");
  // The first line of the raw split keeps its indentation.
  assert_eq!(
    cook("\"\"\"  keeps first line indent\n  and dedents this\n\"\"\""),
    "  keeps first line indent\nand dedents this"
  );
  // CR and CRLF are terminators, and every kept line is rejoined with one line feed.
  assert_eq!(cook("\"\"\"\r\n  a\r\n  b\r\n\"\"\""), "a\nb");
  assert_eq!(cook("\"\"\"a\r\nb\rc\n\"\"\""), "a\nb\nc");
  // Nothing but blank lines is the empty string.
  assert_eq!(cook("\"\"\"\n   \n  \n\"\"\""), "");
  // `\"""` is a block string's only escape; a backslash in front of anything else is a backslash.
  assert_eq!(cook(r#""""a\"""b""""#), "a\"\"\"b");
  assert_eq!(cook(r#""""a\nb""""#), "a\\nb");
}

/// A block of nothing but blank lines cooks to an owned empty string: steps 5 and 6 remove every line
/// of it, from either end, and nothing is reserved for a value that is not there.
#[test]
fn a_blank_block_is_empty() {
  const BLANK: &[&str] = &[
    "\"\"\"   \"\"\"",
    "\"\"\"\t \t\"\"\"",
    "\"\"\"\n\"\"\"",
    "\"\"\"\n   \n  \n\"\"\"",
    "\"\"\"  \r\n\t\r  \"\"\"",
  ];

  for literal in BLANK {
    let Ok(LitStr::Block(LitBlockStr::Complex(block))) = LitStr::try_from(*literal) else {
      panic!("{literal:?} was expected to lex as a `Complex` block");
    };
    assert_eq!(
      block.leading_blank_lines(),
      block.total_lines(),
      "{literal:?}"
    );
    assert_eq!(
      block.trailing_blank_lines(),
      block.total_lines(),
      "{literal:?}"
    );
    let cooked: Cow<'_, str> = LitBlockStr::Complex(block).into();
    assert!(
      matches!(cooked, Cow::Owned(ref value) if value.is_empty() && value.capacity() == 0),
      "{literal:?} cooked to {cooked:?}, not an owned empty string"
    );
  }
}

/// What a block string answers of its lines, and whether it is plain, held to draft §2.9.4's own
/// words over every short content that a text, a space, a tab, the terminators and the escape make.
#[test]
fn a_block_string_answers_of_its_lines_what_they_are() {
  const SYMBOLS: [&str; 6] = ["a", " ", "\t", "\n", "\r", "\\\"\"\""];
  const LONGEST: usize = if cfg!(miri) { 2 } else { 6 };

  fn check(content: &str) {
    let literal = format!("\"\"\"{content}\"\"\"");
    let Ok(LitStr::Block(block)) = LitStr::try_from(literal.as_str()) else {
      panic!("{literal:?} is a block string");
    };
    let value = cook(&literal);
    assert_eq!(
      matches!(block, LitBlockStr::Plain(_)),
      value == content,
      "{literal:?}"
    );
    let LitBlockStr::Complex(block) = block else {
      return;
    };

    let text = content.replace("\r\n", "\n").replace('\r', "\n");
    let lines: Vec<&str> = text.split('\n').collect();
    let indent = |line: &&str| line.len() - line.trim_start_matches([' ', '\t']).len();
    let blank = |line: &&&str| indent(line) == line.len();
    let leading = lines.iter().take_while(blank).count();
    let trailing = lines.iter().rev().take_while(blank).count();
    let common = lines[1..]
      .iter()
      .filter(|line| !blank(line))
      .map(indent)
      .min()
      .unwrap_or(0);
    let escaped = content.matches("\\\"\"\"").count();
    assert_eq!(block.total_lines(), lines.len(), "{literal:?}");
    assert_eq!(block.leading_blank_lines(), leading, "{literal:?}");
    assert_eq!(block.trailing_blank_lines(), trailing, "{literal:?}");
    assert_eq!(block.common_indent(), common, "{literal:?}");
    assert_eq!(
      block.has_cr_terminators(),
      content.contains('\r'),
      "{literal:?}"
    );
    assert_eq!(block.num_escaped_triple_quotes(), escaped, "{literal:?}");

    // What a blank line that is kept has beyond the common indentation stands in the value, and
    // what it loses of it is the one thing that the capacity does not take off.
    let lost: usize = lines
      .iter()
      .enumerate()
      .skip(leading.max(1))
      .take_while(|&(index, _)| index + trailing < lines.len())
      .filter(|(_, line)| blank(line))
      .map(|(_, line)| line.len().min(common))
      .sum();
    assert_eq!(block.required_capacity(), value.len() + lost, "{literal:?}");
  }

  fn grow(content: &mut String, left: usize) {
    check(content);
    if left == 0 {
      return;
    }
    for symbol in SYMBOLS {
      let len = content.len();
      content.push_str(symbol);
      grow(content, left - 1);
      content.truncate(len);
    }
  }

  grow(&mut String::new(), LONGEST);
}

/// The room a `Complex` literal asks for covers its value.
///
/// `required_capacity` is what a caller reserves before it writes the value. It is an upper bound
/// rather than an equality: a kept blank line deeper than the common indent loses that whitespace to
/// the dedent, which the bound does not take off.
#[test]
fn required_capacity_covers_the_cooked_value() {
  const CORPUS: &[&str] = &[
    r#""a\"b""#,
    r#""\b\f\n\r\t""#,
    r#""\u0041""#,
    r#""\ud83d\ude00""#,
    r#""\u{1F600}""#,
    r#""caf\u{e9} \u{1f600}""#,
    "\"\"\"\n    Hello,\n      World!\n\n    Yours,\n      GraphQL.\n\"\"\"",
    "\"\"\"\na\n\"\"\"",
    "\"\"\"a\n\"\"\"",
    "\"\"\"\ncontent\n\n\"\"\"",
    "\"\"\"\n  a\n    \n  b\n\"\"\"",
    "\"\"\"\r\n  a\r\n  b\r\n\"\"\"",
    r#""""a\"""b""""#,
    "\"\"\"\n   \n  \n\"\"\"",
  ];

  for literal in CORPUS {
    let capacity = match LitStr::try_from(*literal) {
      Ok(LitStr::Inline(LitInlineStr::Complex(c))) => c.required_capacity(),
      Ok(LitStr::Block(LitBlockStr::Complex(c))) => c.required_capacity(),
      Ok(_) => panic!("`{literal}` was expected to lex as `Complex`"),
      Err(errors) => panic!("`{literal}` is a literal this lexer accepts: {errors:?}"),
    };
    let cooked = cook(literal);
    assert!(
      cooked.len() <= capacity,
      "`{literal}` cooked to {} bytes against a capacity of {capacity}",
      cooked.len()
    );
  }
}

/// Reaches `Cow::from`'s `Complex` arm directly, bypassing the lexer entirely.
///
/// The real lexer never hands this conversion an escape draft §2.9.1 does not name — the test
/// below this one checks exactly that — which is why an external caller could never observe the
/// conversion's copy-through claim failing to hold. [`LitComplexInlineStr::new`] is `pub(crate)`,
/// so a test in this crate can still ask the conversion the question the lexer never gets to ask:
/// what does it do with a sequence only `u32::from_str_radix` — not the grammar — accepts.
fn force_complex_cook(source: &str) -> Cow<'_, str> {
  LitInlineStr::Complex(LitComplexInlineStr::new(source, source.len())).into()
}

/// `u32::from_str_radix` takes a leading `+` and, for the braced form, does not bound the digit
/// count — draft §2.9.1 names neither. `hex4` and the braced arm of `read_unicode_escape` used to
/// trust the parse to fail on everything the grammar excludes; it does not, so each sequence below
/// used to decode instead of taking the copy-through path its doc comment promises.
#[test]
fn an_escape_only_from_str_radix_accepts_is_copied_through_not_decoded() {
  // Fixed-width `\uXXXX`: a leading `+` ate one of the four hex slots and still parsed — `+123`
  // read as the 3-digit `123`, decoding U+0123 instead of being rejected.
  assert_eq!(force_complex_cook(r#""\u+123""#), r#"\u+123"#);

  // Braced `\u{X…}`: the same leading-`+` leniency, decoding U+0041 (`A`).
  assert_eq!(force_complex_cook(r#""\u{+41}""#), r#"\u{+41}"#);

  // Braced `\u{X…}`: `from_str_radix` has no digit-count limit, so an eleven-digit zero-padded
  // run past draft §2.9.1's maximum of six still parsed, decoding U+1F600 (an emoji).
  assert_eq!(
    force_complex_cook(r#""\u{0000001F600}""#),
    r#"\u{0000001F600}"#
  );

  // The same length leniency isolated from any particular value: seven digits is one past the
  // grammar's maximum even though `0x41` is a perfectly ordinary codepoint.
  assert_eq!(force_complex_cook(r#""\u{0000041}""#), r#"\u{0000041}"#);

  // Both leniencies at once.
  assert_eq!(
    force_complex_cook(r#""\u{+0000001F600}""#),
    r#"\u{+0000001F600}"#
  );
}

/// The premise behind reaching for `force_complex_cook` at all: every source above is a lex
/// error, not a `Complex` literal, so no caller outside this crate could ever have exercised the
/// bug the previous test pins.
#[test]
fn the_lexer_already_rejects_what_only_from_str_radix_would_accept() {
  for literal in [
    r#""\u+123""#,
    r#""\u{+41}""#,
    r#""\u{0000001F600}""#,
    r#""\u{0000041}""#,
    r#""\u{+0000001F600}""#,
  ] {
    assert!(
      LitStr::try_from(literal).is_err(),
      "`{literal}` was expected to be a lex error, not a literal this lexer accepts"
    );
  }
}

/// The three ordinarily lexed values that cost [`LitInlineStr`] and [`LitBlockStr`] their ordering
/// against a bare `str`/`[u8]`.
///
/// Derived `Ord` on an enum ranks the discriminant ahead of the fields, so `Plain < Complex`
/// whatever the bytes say, while a cross-type impl answers on the source alone. Two relations, and
/// [`PartialOrd`]'s requirements hold *across* implementations — so with `PartialOrd<str>` present
/// a third value fell between them: `plain "z" < complex "a\n"` by discriminant, `complex "a\n" <
/// "\"m\""` by bytes, and `plain "z" > "\"m\""` by bytes.
///
/// The impls are gone, so the break is no longer spellable — the `compile_fail` fences on the two
/// enums pin that. What this pins is the half that remains reachable and would bring the question
/// back: narrowing either enum's own `Ord` to source order is the other way to make the two
/// relations agree, and it is the one that makes `Plain` and `Complex` over the same bytes compare
/// equal in every `BTreeMap` and `sort`.
#[test]
fn a_literal_enum_orders_by_variant_before_bytes() {
  let LitStr::Inline(plain) = LitStr::try_from("\"z\"").unwrap() else {
    unreachable!()
  };
  let LitStr::Inline(complex) = LitStr::try_from("\"a\\n\"").unwrap() else {
    unreachable!()
  };
  assert!(matches!(plain, LitInlineStr::Plain(_)));
  assert!(matches!(complex, LitInlineStr::Complex(_)));
  assert!(
    plain < complex,
    "derived `Ord` ranks `Plain` ahead of `Complex`"
  );
  assert!(
    plain.as_str() > complex.as_str(),
    "and the sources say the reverse, which is the disagreement"
  );

  let LitStr::Block(plain) = LitStr::try_from("\"\"\"z\"\"\"").unwrap() else {
    unreachable!()
  };
  let LitStr::Block(complex) = LitStr::try_from("\"\"\"a\r\n\"\"\"").unwrap() else {
    unreachable!()
  };
  assert!(matches!(plain, LitBlockStr::Plain(_)));
  assert!(matches!(complex, LitBlockStr::Complex(_)));
  assert!(
    plain < complex,
    "derived `Ord` ranks `Plain` ahead of `Complex`"
  );
  assert!(
    plain.as_str() > complex.as_str(),
    "and the sources say the reverse, which is the disagreement"
  );
}

/// Walks every mixed triple over `carriers` and `probes`, in each of the three positions the probe
/// can take, and fails on the first one that is not transitive.
fn assert_mixed_transitive<C, P>(carriers: &[C], probes: &[&P])
where
  C: PartialOrd<C> + PartialOrd<P> + core::fmt::Debug,
  P: ?Sized + PartialOrd<C> + core::fmt::Debug,
{
  for a in carriers {
    for b in carriers {
      for probe in probes {
        let c: &P = probe;

        if a < b && PartialOrd::lt(b, c) {
          assert!(
            PartialOrd::lt(a, c),
            "{a:?} < {b:?} < {c:?}, but not {a:?} < {c:?}"
          );
        }
        if PartialOrd::lt(a, c) && PartialOrd::lt(c, b) {
          assert!(a < b, "{a:?} < {c:?} < {b:?}, but not {a:?} < {b:?}");
        }
        if PartialOrd::lt(c, a) && a < b {
          assert!(
            PartialOrd::lt(c, b),
            "{c:?} < {a:?} < {b:?}, but not {c:?} < {b:?}"
          );
        }
      }
    }
  }
}

/// Every mixed-type ordering a literal carrier still offers is part of one order.
///
/// The two complex carriers keep `PartialOrd<str>` and `PartialOrd<[u8]>` because their own
/// ordering *is* source order: [`variant_type!`](super::variant_type) declares `source` first, so
/// derived `Ord` compares it first and breaks ties on what the lexer measured on that same
/// source — no two carriers it mints reach that tie-break with different answers. This walks the
/// triples rather than asserting the layout, because the layout is the reason and the transitivity
/// is the promise. Probes are chosen to fall on both sides of, and exactly on, the sources below.
#[test]
fn mixed_type_ordering_is_transitive() {
  const COMPLEX_INLINE: [&str; 4] = [r#""a\n""#, r#""m\n""#, r#""z\n""#, r#""z\t\t""#];
  const COMPLEX_BLOCK: [&str; 3] = [
    "\"\"\"a\r\n\"\"\"",
    "\"\"\"m\r\n\"\"\"",
    "\"\"\"z\r\n\"\"\"",
  ];
  const STR_PROBES: [&str; 6] = ["", "\"", r#""a\n""#, "\"m\"", r#""z\n""#, "~"];

  let inline_str: Vec<_> = COMPLEX_INLINE
    .iter()
    .map(|literal| match LitStr::try_from(*literal) {
      Ok(LitStr::Inline(LitInlineStr::Complex(c))) => c,
      other => panic!("`{literal}` is a complex inline literal: {other:?}"),
    })
    .collect();
  let block_str: Vec<_> = COMPLEX_BLOCK
    .iter()
    .map(|literal| match LitStr::try_from(*literal) {
      Ok(LitStr::Block(LitBlockStr::Complex(c))) => c,
      other => panic!("`{literal}` is a complex block literal: {other:?}"),
    })
    .collect();

  assert_mixed_transitive(&inline_str, &STR_PROBES);
  assert_mixed_transitive(&block_str, &STR_PROBES);

  // Lexed again through the byte door rather than converted, so the `[u8]` half is the byte
  // lexer's own carriers and not a reslice of the `str` ones.
  let inline_bytes: Vec<_> = COMPLEX_INLINE
    .iter()
    .map(|literal| match LitStr::try_from(literal.as_bytes()) {
      Ok(LitStr::Inline(LitInlineStr::Complex(c))) => c,
      other => panic!("`{literal}` is a complex inline literal: {other:?}"),
    })
    .collect();
  let block_bytes: Vec<_> = COMPLEX_BLOCK
    .iter()
    .map(|literal| match LitStr::try_from(literal.as_bytes()) {
      Ok(LitStr::Block(LitBlockStr::Complex(c))) => c,
      other => panic!("`{literal}` is a complex block literal: {other:?}"),
    })
    .collect();
  let byte_probes: Vec<&[u8]> = STR_PROBES.iter().map(|p| p.as_bytes()).collect();

  assert_mixed_transitive(&inline_bytes, &byte_probes);
  assert_mixed_transitive(&block_bytes, &byte_probes);
}

/// The byte door's string literals must be UTF-8 (smear#246), inline and block alike, and each
/// ill-formed sequence is refused where it is.
#[test]
fn a_byte_literal_that_is_not_utf8_is_refused_in_place() {
  let unsupported = |start: usize, end: usize| {
    StringError::<u8>::UnsupportedCharacter(Lexeme::Range(SimpleSpan::new(start, end)))
  };
  let cases: [(&[u8], [StringError<u8>; 1]); 2] = [
    (b"\"\xff\"", [unsupported(1, 2)]),
    (b"\"\"\"a\xffb\"\"\"", [unsupported(4, 5)]),
  ];
  for (literal, want) in cases {
    let errors = LitStr::try_from(literal).expect_err("not UTF-8");
    assert_eq!(errors.as_slice(), &want, "{}", literal.escape_ascii());
  }
}

/// A backslash no escape rule takes is the same error from either door: an `IncompleteEscape` at
/// the backslash's own byte. The byte grammar keeps `UnsupportedCharacter` for the bytes after it
/// that are no prefix of any sequence, and swallows a truncated prefix into the backslash's token.
#[test]
fn a_dangling_backslash_reads_alike_from_text_and_bytes() {
  let text = LitStr::try_from("\"abc\\").expect_err("unterminated");
  assert_eq!(
    text.as_slice(),
    &[
      StringError::<char>::IncompleteEscape(SimpleSpan::new(4, 5)),
      StringError::unterminated_inline_string()
    ]
  );
  let bytes = LitStr::try_from(&b"\"abc\\"[..]).expect_err("unterminated");
  assert_eq!(
    bytes.as_slice(),
    &[
      StringError::<u8>::IncompleteEscape(SimpleSpan::new(4, 5)),
      StringError::unterminated_inline_string()
    ]
  );

  // The backslash's token ends where the byte after it stops being a prefix of any sequence, so
  // that byte is an error of its own.
  let bytes = LitStr::try_from(&b"\"\\\xff\""[..]).expect_err("not UTF-8");
  assert_eq!(
    bytes.as_slice(),
    &[
      StringError::IncompleteEscape(SimpleSpan::new(1, 2)),
      StringError::UnsupportedCharacter(Lexeme::Range(SimpleSpan::new(2, 3)))
    ]
  );

  // A truncated prefix is still a prefix when the quote arrives, so the backslash's token swallows
  // it: one error, and still at the backslash alone.
  let bytes = LitStr::try_from(&b"\"\\\xe4\xb8\""[..]).expect_err("not UTF-8");
  assert_eq!(
    bytes.as_slice(),
    &[StringError::IncompleteEscape(SimpleSpan::new(1, 2))]
  );
}

/// A `\u` before characters of three bytes each takes four of them whole, as its digits: the
/// escape's token ends on a character boundary, at the closing quote, and each digit is reported at
/// its own byte. The text source counted those characters as bytes, and ended the token inside the
/// second one, which its sub-lexer refuses with a panic. A byte source takes the same characters,
/// and reports each by its first byte.
#[test]
fn a_fixed_unicode_escape_before_wide_characters_takes_them_whole() {
  let errors = LitStr::try_from("\"\\u€€€€\"").expect_err("no hex digit");
  let digits = InvalidUnicodeHexDigits::from([
    PositionedChar::with_position('€', 3),
    PositionedChar::with_position('€', 6),
    PositionedChar::with_position('€', 9),
    PositionedChar::with_position('€', 12),
  ]);
  assert_eq!(
    errors.as_slice(),
    &[StringError::Unicode(
      UnicodeError::invalid_fixed_unicode_escape_sequence(digits, SimpleSpan::new(1, 15), 4)
    )]
  );

  // One wide character before the quote: the escape takes it and stops before the quote, which
  // closes the literal.
  let errors = LitStr::try_from("\"\\u€\"").expect_err("no hex digit");
  let digits = InvalidUnicodeHexDigits::from(PositionedChar::with_position('€', 3));
  assert_eq!(
    errors.as_slice(),
    &[StringError::Unicode(
      UnicodeError::invalid_fixed_unicode_escape_sequence(digits, SimpleSpan::new(1, 6), 1)
    )]
  );

  // The same two literals as bytes, each `€` reported by its first byte.
  let errors = LitStr::try_from("\"\\u€€€€\"".as_bytes()).expect_err("no hex digit");
  let digits: InvalidUnicodeHexDigits<u8> = InvalidUnicodeHexDigits::from([
    PositionedChar::with_position(0xE2, 3),
    PositionedChar::with_position(0xE2, 6),
    PositionedChar::with_position(0xE2, 9),
    PositionedChar::with_position(0xE2, 12),
  ]);
  assert_eq!(
    errors.as_slice(),
    &[StringError::Unicode(
      UnicodeError::invalid_fixed_unicode_escape_sequence(digits, SimpleSpan::new(1, 15), 4)
    )]
  );
  let errors = LitStr::try_from("\"\\u€\"".as_bytes()).expect_err("no hex digit");
  let digits: InvalidUnicodeHexDigits<u8> =
    InvalidUnicodeHexDigits::from(PositionedChar::with_position(0xE2, 3));
  assert_eq!(
    errors.as_slice(),
    &[StringError::Unicode(
      UnicodeError::invalid_fixed_unicode_escape_sequence(digits, SimpleSpan::new(1, 6), 1)
    )]
  );
}

/// The first byte of `ch`'s UTF-8 spelling: what a byte source reports a digit by.
fn lead(ch: char) -> u8 {
  let mut spelled = [0u8; 4];
  ch.encode_utf8(&mut spelled);
  spelled[0]
}

/// Text digits, each a character at its position, as a byte source reports them: by first byte.
fn by_lead(digits: &[(char, usize)]) -> Vec<(u8, usize)> {
  digits.iter().map(|&(ch, at)| (lead(ch), at)).collect()
}

/// `Incomplete` over `start..end`: a bare `\u` whose digits are all hex, and too few.
fn incomplete<Char>(start: usize, end: usize) -> StringError<Char> {
  StringError::Unicode(UnicodeError::incomplete_fixed_unicode_escape(
    Lexeme::Range(SimpleSpan::new(start, end)),
  ))
}

/// `InvalidSequence` over `start..end`: a bare `\u` that took `taken` units, with each digit that
/// is not hex at its position.
fn invalid<Char: Copy>(
  digits: &[(Char, usize)],
  start: usize,
  end: usize,
  taken: u8,
) -> StringError<Char> {
  let mut held = InvalidUnicodeHexDigits::default();
  for &(digit, at) in digits {
    held.push_fixed(PositionedChar::with_position(digit, at));
  }
  StringError::Unicode(UnicodeError::invalid_fixed_unicode_escape_sequence(
    held,
    SimpleSpan::new(start, end),
    taken,
  ))
}

/// The invalid fixed escape an error is.
fn sequence<Char: core::fmt::Debug>(error: &StringError<Char>) -> &InvalidUnicodeSequence<Char> {
  match error {
    StringError::Unicode(UnicodeError::Fixed(FixedUnicodeEscapeError::InvalidSequence(
      sequence,
    ))) => sequence,
    other => panic!("an invalid fixed escape, got {other:?}"),
  }
}

/// The record the text sub-lexer refuses the literal `src` opens with, and where the literal's
/// token ends. These are `LitStr::try_from`'s own steps, kept so the end can be read, and the
/// record is held to `LitStr::try_from`'s.
fn refused_text(src: &str) -> (StringErrors<char>, usize) {
  let mut lexer = Lexer::<StringToken>::new(src);
  lexer.bump(1);
  let errors = lex_inline_str_from_str(SealedWrapper::from_mut(&mut lexer))
    .expect_err("the literal is refused");
  assert_eq!(
    LitStr::try_from(src).expect_err("the literal is refused"),
    errors,
    "{src:?}"
  );
  (errors, lexer.span().end)
}

/// [`refused_text`] over a byte source.
fn refused_bytes(src: &[u8]) -> (StringErrors<u8>, usize) {
  let mut lexer = Lexer::<BytesStringToken>::new(src);
  lexer.bump(1);
  let errors = lex_inline_str_from_bytes(SealedWrapper::from_mut(&mut lexer))
    .expect_err("the literal is refused");
  assert_eq!(
    LitStr::try_from(src).expect_err("the literal is refused"),
    errors,
    "{src:?}"
  );
  (errors, lexer.span().end)
}

/// Holds the literal `src` opens with to its record over a byte source, and to where its token
/// ends.
fn check_bytes(src: &[u8], bytes: &[StringError<u8>], end: usize) {
  let (errors, at) = refused_bytes(src);
  assert_eq!(errors.as_slice(), bytes, "{src:?} as bytes");
  assert_eq!(at, end, "{src:?} as bytes: where the literal's token ends");
}

/// Holds the literal `src` opens with to its record over the text and over its bytes, and to where
/// its token ends, which the two share.
fn check(src: &str, text: &[StringError<char>], bytes: &[StringError<u8>], end: usize) {
  let (errors, at) = refused_text(src);
  assert_eq!(errors.as_slice(), text, "{src:?} as text");
  assert_eq!(at, end, "{src:?} as text: where the literal's token ends");
  check_bytes(src.as_bytes(), bytes, end);
}

/// Rule (B), row by row: a bare `\u` takes up to four units after the `u` as its digits, and stops
/// before a `"`, `\`, CR or LF, as the braced `\u{` does. Each row is the record a literal is
/// refused with and where its token ends, over the text and over its bytes, which report a digit
/// by its first byte. The last three rows are bytes alone: they hold sequences that are not UTF-8,
/// and the escape takes each maximal ill-formed one as one unit.
#[test]
fn a_bare_unicode_escape_takes_up_to_four_units_and_stops_before_a_delimiter() {
  // Four wide characters fill the four digits, and the quote after them closes the literal.
  let digits = [('€', 3), ('€', 6), ('€', 9), ('€', 12)];
  check(
    "\"\\u€€€€\"",
    &[invalid(&digits, 1, 15, 4)],
    &[invalid(&by_lead(&digits), 1, 15, 4)],
    16,
  );

  // One wide character, and the escape stops before the quote, which closes the literal.
  let digits = [('€', 3)];
  check(
    "\"\\u€\"",
    &[invalid(&digits, 1, 6, 1)],
    &[invalid(&by_lead(&digits), 1, 6, 1)],
    7,
  );

  // Hex digits before the quote are too few, and none is too few too.
  check("\"\\u12\"", &[incomplete(1, 5)], &[incomplete(1, 5)], 6);
  check("\"\\u\"", &[incomplete(1, 3)], &[incomplete(1, 3)], 4);

  // A backslash begins the next escape, here the valid `\n`.
  check("\"\\u\\n\"", &[incomplete(1, 3)], &[incomplete(1, 3)], 6);

  // Two digits that are not hex, then the next escape, which is unknown.
  check(
    "\"\\uzz\\q\"",
    &[
      invalid(&[('z', 3), ('z', 4)], 1, 5, 2),
      StringError::unexpected_escaped_character(SimpleSpan::new(5, 7), 'q', 6),
    ],
    &[
      invalid(&[(b'z', 3), (b'z', 4)], 1, 5, 2),
      StringError::unexpected_escaped_character(SimpleSpan::new(5, 7), b'q', 6),
    ],
    8,
  );

  // A line end stops the escape and ends the literal, as it always did.
  let digits = [('€', 3)];
  check(
    "\"\\u€\nx",
    &[
      invalid(&digits, 1, 6, 1),
      StringError::unterminated_inline_string(),
    ],
    &[
      invalid(&by_lead(&digits), 1, 6, 1),
      StringError::unterminated_inline_string(),
    ],
    6,
  );
  check(
    "\"\\u\r\nx",
    &[incomplete(1, 3), StringError::unterminated_inline_string()],
    &[incomplete(1, 3), StringError::unterminated_inline_string()],
    3,
  );

  // Ill-formed bytes: `E4 B8` is one unit, before the quote that closes the literal or at the end
  // of the input; `FF` and `FE` are a unit each, and `1` and `2` fill the four.
  check_bytes(b"\"\\u\xE4\xB8\"x\"", &[invalid(&[(0xE4, 3)], 1, 5, 1)], 6);
  check_bytes(
    b"\"\\u\xFF\xFE12\"",
    &[invalid(&[(0xFF, 3), (0xFE, 4)], 1, 7, 4)],
    8,
  );
  check_bytes(
    b"\"\\u\xE4\xB8",
    &[
      invalid(&[(0xE4, 3)], 1, 5, 1),
      StringError::unterminated_inline_string(),
    ],
    5,
  );

  // Four units at most: the fifth wide character is content.
  let digits = [('😀', 3), ('😀', 7), ('😀', 11), ('😀', 15)];
  check(
    "\"\\u😀😀😀😀😀\"",
    &[invalid(&digits, 1, 19, 4)],
    &[invalid(&by_lead(&digits), 1, 19, 4)],
    24,
  );
}

/// The measurement reads sixteen bytes after the `u`, which hold the four units it can take,
/// each whole, and nothing past them: four characters of four bytes end exactly at the sixteenth,
/// the window cuts a fifth character the escape never takes, and an ASCII unit shifts the rest.
#[test]
fn a_bare_unicode_escape_is_measured_in_a_window_of_sixteen_bytes() {
  let digits = [('😀', 3), ('😀', 7), ('😀', 11), ('😀', 15)];
  check(
    "\"\\u😀😀😀😀\"",
    &[invalid(&digits, 1, 19, 4)],
    &[invalid(&by_lead(&digits), 1, 19, 4)],
    20,
  );

  let digits = [('😀', 3), ('😀', 7), ('😀', 11), ('€', 15)];
  check(
    "\"\\u😀😀😀€😀\"",
    &[invalid(&digits, 1, 18, 4)],
    &[invalid(&by_lead(&digits), 1, 18, 4)],
    23,
  );

  let digits = [('z', 3), ('😀', 4), ('😀', 8), ('😀', 12)];
  check(
    "\"\\uz😀😀😀😀\"",
    &[invalid(&digits, 1, 16, 4)],
    &[invalid(&by_lead(&digits), 1, 16, 4)],
    21,
  );
}

/// `taken` is how many units a bare `\u` took, a wide character counting as one, and
/// `is_incomplete()` is fewer than four: `\u€€` took two, in eight bytes, and `\u1€` two, in six.
#[test]
fn an_invalid_unicode_sequence_counts_the_units_it_took() {
  for (src, digits, end, taken) in [
    ("\"\\u€€\"", &[('€', 3), ('€', 6)][..], 9, 2),
    ("\"\\u1€\"", &[('€', 4)][..], 7, 2),
    (
      "\"\\u€€€€\"",
      &[('€', 3), ('€', 6), ('€', 9), ('€', 12)][..],
      15,
      4,
    ),
    ("\"\\u12zz\"", &[('z', 5), ('z', 6)][..], 7, 4),
  ] {
    let text = LitStr::try_from(src).expect_err("an invalid escape");
    let bytes = LitStr::try_from(src.as_bytes()).expect_err("an invalid escape");
    assert_eq!(
      text.as_slice(),
      &[invalid(digits, 1, end, taken)],
      "{src:?}"
    );
    assert_eq!(
      bytes.as_slice(),
      &[invalid(&by_lead(digits), 1, end, taken)],
      "{src:?}"
    );
    for counted in [sequence(&text[0]).taken(), sequence(&bytes[0]).taken()] {
      assert_eq!(counted, taken, "{src:?}");
    }
    assert_eq!(sequence(&text[0]).is_incomplete(), taken < 4, "{src:?}");
    assert_eq!(sequence(&bytes[0]).is_incomplete(), taken < 4, "{src:?}");
  }
}

/// Holds a literal's record over the text and over its bytes to one reading: the same number of
/// errors, the same kinds and spans, the same count of units taken, and each digit at the same
/// position, the byte one its character's first byte.
fn assert_text_and_bytes_agree(src: &str) {
  let text = LitStr::try_from(src).expect_err("the literal is refused");
  let bytes = LitStr::try_from(src.as_bytes()).expect_err("the literal is refused");
  assert_eq!(
    text.len(),
    bytes.len(),
    "{src:?}: {text:?} against {bytes:?}"
  );
  for (text, bytes) in text.iter().zip(bytes.iter()) {
    assert_eq!(text.kind(), bytes.kind(), "{src:?}");
    match (text, bytes) {
      (
        StringError::Unicode(UnicodeError::Fixed(FixedUnicodeEscapeError::InvalidSequence(text))),
        StringError::Unicode(UnicodeError::Fixed(FixedUnicodeEscapeError::InvalidSequence(bytes))),
      ) => {
        assert_eq!(text.span(), bytes.span(), "{src:?}");
        assert_eq!(text.taken(), bytes.taken(), "{src:?}");
        let text: Vec<(usize, u8)> = text
          .digits_ref()
          .iter()
          .map(|digit| (digit.position(), lead(digit.char())))
          .collect();
        let bytes: Vec<(usize, u8)> = bytes
          .digits_ref()
          .iter()
          .map(|digit| (digit.position(), digit.char()))
          .collect();
        assert_eq!(text, bytes, "{src:?}");
      }
      (
        StringError::Unicode(UnicodeError::Fixed(FixedUnicodeEscapeError::Incomplete(
          Lexeme::Range(text),
        ))),
        StringError::Unicode(UnicodeError::Fixed(FixedUnicodeEscapeError::Incomplete(
          Lexeme::Range(bytes),
        ))),
      ) => assert_eq!(text, bytes, "{src:?}"),
      (StringError::Unterminated(text), StringError::Unterminated(bytes)) => {
        assert_eq!(text, bytes, "{src:?}");
      }
      other => panic!("{src:?}: a pair no probe here produces: {other:?}"),
    }
  }
}

/// Text and bytes read a bare `\u` alike, wide digits and line ends included. The last probe is the
/// control: its line end stops the escape before it takes a digit, which no reading of the escape
/// could change.
#[test]
fn a_bare_unicode_escape_reads_alike_from_text_and_bytes() {
  for src in [
    "\"\\u€€\" x",
    "\"\\u1€\" x",
    "\"\\u😀\" x",
    "\"\\u\u{e9}\" x",
    "\"\\u中文\" x",
    "\"\\u€\nx",
    "\"\\u12\"",
    "\"\\u\"",
    "\"\\u\r\nx",
  ] {
    assert_text_and_bytes_agree(src);
  }
}

/// A literal's record keeps its first sixteen errors, in the order found, and one entry counting
/// the rest, exactly, through either door: a thousand unknown escapes are sixteen and 984 more, and
/// one escape more makes it 985. A literal its line or the input ends closes its record with
/// `Unterminated` after the count, where no cap reaches it.
#[test]
fn an_inline_literal_keeps_sixteen_errors_and_counts_the_rest() {
  for (literal, omitted, unterminated) in [
    (format!("\"{}\"", "\\q".repeat(1000)), 984, false),
    (format!("\"{}\"", "\\q".repeat(1001)), 985, false),
    (format!("\"{}", "\\q".repeat(1000)), 984, true),
    (format!("\"{}\nx", "\\q".repeat(1000)), 984, true),
  ] {
    let len = if unterminated { 18 } else { 17 };

    let text = LitStr::try_from(literal.as_str()).expect_err("unknown escapes");
    assert_eq!(text.len(), len, "{omitted}");
    assert!(
      text[..16]
        .iter()
        .all(|error| error.kind() == SyntaxErrorKind::UnknownEscape),
      "{omitted}: {:?}",
      &text[..16]
    );
    assert_eq!(text[16], StringError::Omitted(omitted));
    if unterminated {
      assert_eq!(text[17], StringError::unterminated_inline_string());
    }

    let bytes = LitStr::try_from(literal.as_bytes()).expect_err("unknown escapes");
    assert_eq!(bytes.len(), len, "{omitted}");
    assert!(
      bytes[..16]
        .iter()
        .all(|error| error.kind() == SyntaxErrorKind::UnknownEscape),
      "{omitted}: {:?}",
      &bytes[..16]
    );
    assert_eq!(bytes[16], StringError::Omitted(omitted));
    if unterminated {
      assert_eq!(bytes[17], StringError::unterminated_inline_string());
    }
  }
}

/// A block literal in a byte source whose content is a thousand bytes that begin no UTF-8 sequence
/// keeps the first sixteen, each at its own byte, and counts the other 984.
#[test]
fn a_block_literal_keeps_sixteen_errors_and_counts_the_rest() {
  let mut literal = b"\"\"\"".to_vec();
  literal.resize(3 + 1000, 0xFF);
  literal.extend_from_slice(b"\"\"\"");
  let errors = LitStr::try_from(literal.as_slice()).expect_err("not UTF-8");
  assert_eq!(errors.len(), 17);
  for (at, error) in errors[..16].iter().enumerate() {
    assert_eq!(
      *error,
      StringError::UnsupportedCharacter(Lexeme::Range(SimpleSpan::new(3 + at, 4 + at)))
    );
  }
  assert_eq!(errors[16], StringError::Omitted(984));
}
