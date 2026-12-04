//! The reader against RFC 8259, row by row, and against its own bounds.
//!
//! The conformance tables are JSONTestSuite's `test_parsing` rows (nst/JSONTestSuite), written out
//! here by file name: every `y_` row must be accepted and every `n_` row refused. Two kinds of row
//! are not here. The `n_` rows whose point is a byte sequence that is not UTF-8 cannot be a `&str`,
//! so the type refuses them before the reader could. The `i_` rows are the implementation's to
//! decide, and the ones this reader decides on purpose — lone surrogates, and nesting past the
//! limit — are pinned in their own tests below. Two `y_` rows are refused on purpose, the
//! duplicated names, and are pinned beside the table rather than left out of it.
//!
//! Serde's reader is the differential oracle, in `smear`'s `tests/json_reader.rs`: it is a
//! dev-dependency there and not here.

use super::{
  DEFAULT_MAX_DEPTH, Entry, Name, ReadError, ReadErrorKind, Reader, Tape, Text, Value, read,
};

/// JSONTestSuite's `y_` rows: RFC 8259 texts every parser must accept.
const ACCEPTED: &[(&str, &str)] = &[
  ("y_array_arraysWithSpaces", "[[]   ]"),
  ("y_array_empty-string", r#"[""]"#),
  ("y_array_empty", "[]"),
  ("y_array_ending_with_newline", r#"["a"]"#),
  ("y_array_false", "[false]"),
  ("y_array_heterogeneous", r#"[null, 1, "1", {}]"#),
  ("y_array_null", "[null]"),
  ("y_array_with_1_and_newline", "[1\n]"),
  ("y_array_with_leading_space", " [1]"),
  ("y_array_with_several_null", "[1,null,null,null,2]"),
  ("y_array_with_trailing_space", "[2] "),
  ("y_number", "[123e65]"),
  ("y_number_0e+1", "[0e+1]"),
  ("y_number_0e1", "[0e1]"),
  ("y_number_after_space", "[ 4]"),
  (
    "y_number_double_close_to_zero",
    "[-0.000000000000000000000000000000000000000000000000000000000000000000000000000001]",
  ),
  ("y_number_int_with_exp", "[20e1]"),
  ("y_number_minus_zero", "[-0]"),
  ("y_number_negative_int", "[-123]"),
  ("y_number_negative_one", "[-1]"),
  ("y_number_negative_zero", "[-0]"),
  ("y_number_real_capital_e", "[1E22]"),
  ("y_number_real_capital_e_neg_exp", "[1E-2]"),
  ("y_number_real_capital_e_pos_exp", "[1E+2]"),
  ("y_number_real_exponent", "[123e45]"),
  ("y_number_real_fraction_exponent", "[123.456e78]"),
  ("y_number_real_neg_exp", "[1e-2]"),
  ("y_number_real_pos_exponent", "[1e+2]"),
  ("y_number_simple_int", "[123]"),
  ("y_number_simple_real", "[123.456789]"),
  ("y_object", r#"{"asd":"sdf", "dfg":"fgh"}"#),
  ("y_object_basic", r#"{"asd":"sdf"}"#),
  ("y_object_empty", "{}"),
  ("y_object_empty_key", r#"{"":0}"#),
  ("y_object_escaped_null_in_key", r#"{"foo\u0000bar": 42}"#),
  (
    "y_object_extreme_numbers",
    r#"{ "min": -1.0e+28, "max": 1.0e+28 }"#,
  ),
  (
    "y_object_long_strings",
    r#"{"x":[{"id": "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"}], "id": "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"}"#,
  ),
  ("y_object_simple", r#"{"a":[]}"#),
  (
    "y_object_string_unicode",
    r#"{"title":"\u041f\u043e\u043b\u0442\u043e\u0440\u0430 \u0417\u0435\u043c\u043b\u0435\u043a\u043e\u043f\u0430" }"#,
  ),
  ("y_object_with_newlines", "{\n\"a\": \"b\"\n}"),
  (
    "y_string_1_2_3_bytes_UTF-8_sequences",
    r#"["\u0060\u012a\u12AB"]"#,
  ),
  ("y_string_accepted_surrogate_pair", r#"["\uD801\udc37"]"#),
  (
    "y_string_accepted_surrogate_pairs",
    r#"["\ud83d\ude39\ud83d\udc8d"]"#,
  ),
  ("y_string_allowed_escapes", r#"["\"\\\/\b\f\n\r\t"]"#),
  ("y_string_backslash_and_u_escaped_zero", r#"["\\u0000"]"#),
  ("y_string_backslash_doublequotes", r#"["\""]"#),
  ("y_string_comments", r#"["a/*b*/c/*d//e"]"#),
  ("y_string_double_escape_a", r#"["\\a"]"#),
  ("y_string_double_escape_n", r#"["\\n"]"#),
  ("y_string_escaped_control_character", r#"["\u0012"]"#),
  ("y_string_escaped_noncharacter", r#"["\uFFFF"]"#),
  ("y_string_in_array", r#"["asd"]"#),
  ("y_string_in_array_with_leading_space", r#"[ "asd"]"#),
  ("y_string_last_surrogates_1_and_2", r#"["\uDBFF\uDFFF"]"#),
  ("y_string_nbsp_uescaped", r#"["new\u00A0line"]"#),
  ("y_string_nonCharacterInUTF-8_U+10FFFF", "[\"\u{10FFFF}\"]"),
  ("y_string_nonCharacterInUTF-8_U+FFFF", "[\"\u{FFFF}\"]"),
  ("y_string_null_escape", r#"["\u0000"]"#),
  ("y_string_one-byte-utf-8", r#"["\u002c"]"#),
  ("y_string_pi", "[\"\u{3C0}\"]"),
  (
    "y_string_reservedCharacterInUTF-8_U+1BFFF",
    "[\"\u{1BFFF}\"]",
  ),
  ("y_string_simple_ascii", r#"["asd "]"#),
  ("y_string_space", "\" \""),
  (
    "y_string_surrogates_U+1D11E_MUSICAL_SYMBOL_G_CLEF",
    r#"["\uD834\uDd1e"]"#,
  ),
  ("y_string_three-byte-utf-8", r#"["\u0821"]"#),
  ("y_string_two-byte-utf-8", r#"["\u0123"]"#),
  ("y_string_u+2028_line_sep", "[\"\u{2028}\"]"),
  ("y_string_u+2029_par_sep", "[\"\u{2029}\"]"),
  ("y_string_uEscape", r#"["\u0061\u30af\u30EA\u30b9"]"#),
  ("y_string_uescaped_newline", r#"["new\u000Aline"]"#),
  ("y_string_unescaped_char_delete", "[\"\u{7f}\"]"),
  ("y_string_unicode", r#"["\uA66D"]"#),
  ("y_string_unicodeEscapedBackslash", r#"["\u005C"]"#),
  ("y_string_unicode_2", "[\"\u{2342}\u{3234}\u{2342}\"]"),
  ("y_string_unicode_U+10FFFE_nonchar", r#"["\uDBFF\uDFFE"]"#),
  ("y_string_unicode_U+1FFFE_nonchar", r#"["\uD83F\uDFFE"]"#),
  ("y_string_unicode_U+200B_ZERO_WIDTH_SPACE", r#"["\u200B"]"#),
  ("y_string_unicode_U+2064_invisible_plus", r#"["\u2064"]"#),
  ("y_string_unicode_U+FDD0_nonchar", r#"["\uFDD0"]"#),
  ("y_string_unicode_U+FFFE_nonchar", r#"["\uFFFE"]"#),
  ("y_string_unicode_escaped_double_quote", r#"["\u0022"]"#),
  ("y_string_utf8", "[\"\u{20AC}\u{1D11E}\"]"),
  ("y_string_with_del_character", "[\"a\u{7f}a\"]"),
  ("y_structure_lonely_false", "false"),
  ("y_structure_lonely_int", "42"),
  ("y_structure_lonely_negative_real", "-0.1"),
  ("y_structure_lonely_null", "null"),
  ("y_structure_lonely_string", "\"asd\""),
  ("y_structure_lonely_true", "true"),
  ("y_structure_string_empty", "\"\""),
  ("y_structure_trailing_newline", "[\"a\"]\n"),
  ("y_structure_true_in_array", "[true]"),
  ("y_structure_whitespace_array", " [] "),
];

/// JSONTestSuite's two `y_` rows this reader refuses on purpose: a name repeated in one object.
///
/// RFC 8259 §4 says names SHOULD be unique and leaves a repeat's meaning to the receiver; the
/// suite counts these as texts a parser must accept. The reader refuses them rather than choose a
/// reading, so each is refused at the second `"a"`.
const REPEATED_NAMES: &[(&str, &str)] = &[
  ("y_object_duplicated_key", r#"{"a":"b","a":"c"}"#),
  ("y_object_duplicated_key_and_value", r#"{"a":"b","a":"b"}"#),
];

/// JSONTestSuite's `n_` rows that a `&str` can hold: texts every parser must refuse.
const REFUSED: &[(&str, &str)] = &[
  ("n_array_1_true_without_comma", "[1 true]"),
  ("n_array_colon_instead_of_comma", r#"["": 1]"#),
  ("n_array_comma_after_close", "[\"\"],"),
  ("n_array_comma_and_number", "[,1]"),
  ("n_array_double_comma", "[1,,2]"),
  ("n_array_double_extra_comma", r#"["x",,]"#),
  ("n_array_extra_close", r#"["x"]]"#),
  ("n_array_extra_comma", r#"["",]"#),
  ("n_array_incomplete", "[\"x\""),
  ("n_array_incomplete_invalid_value", "[x"),
  ("n_array_inner_array_no_comma", "[3[4]]"),
  ("n_array_items_separated_by_semicolon", "[1:2]"),
  ("n_array_just_comma", "[,]"),
  ("n_array_just_minus", "[-]"),
  ("n_array_missing_value", r#"[   , ""]"#),
  ("n_array_newlines_unclosed", "[\"a\",\n4\n,1,"),
  ("n_array_number_and_comma", "[1,]"),
  ("n_array_number_and_several_commas", "[1,,]"),
  ("n_array_spaces_vertical_tab_formfeed", "[\"\u{b}a\"\u{c}]"),
  ("n_array_star_inside", "[*]"),
  ("n_array_unclosed", "[\"\""),
  ("n_array_unclosed_trailing_comma", "[1,"),
  ("n_array_unclosed_with_new_lines", "[1,\n1\n,1"),
  ("n_array_unclosed_with_object_inside", "[{}"),
  ("n_incomplete_false", "[fals]"),
  ("n_incomplete_null", "[nul]"),
  ("n_incomplete_true", "[tru]"),
  ("n_multidigit_number_then_00", "123\u{0}"),
  ("n_number_++", "[++1234]"),
  ("n_number_+1", "[+1]"),
  ("n_number_+Inf", "[+Inf]"),
  ("n_number_-01", "[-01]"),
  ("n_number_-1.0.", "[-1.0.]"),
  ("n_number_-2.", "[-2.]"),
  ("n_number_-NaN", "[-NaN]"),
  ("n_number_.-1", "[.-1]"),
  ("n_number_.2e-3", "[.2e-3]"),
  ("n_number_0.1.2", "[0.1.2]"),
  ("n_number_0.3e+", "[0.3e+]"),
  ("n_number_0.3e", "[0.3e]"),
  ("n_number_0.e1", "[0.e1]"),
  ("n_number_0_capital_E+", "[0E+]"),
  ("n_number_0_capital_E", "[0E]"),
  ("n_number_0e+", "[0e+]"),
  ("n_number_0e", "[0e]"),
  ("n_number_1.0e+", "[1.0e+]"),
  ("n_number_1.0e-", "[1.0e-]"),
  ("n_number_1.0e", "[1.0e]"),
  ("n_number_1_000", "[1 000.0]"),
  ("n_number_1eE2", "[1eE2]"),
  ("n_number_2.e+3", "[2.e+3]"),
  ("n_number_2.e-3", "[2.e-3]"),
  ("n_number_2.e3", "[2.e3]"),
  ("n_number_9.e+", "[9.e+]"),
  ("n_number_Inf", "[Inf]"),
  ("n_number_NaN", "[NaN]"),
  ("n_number_U+FF11_fullwidth_digit_one", "[\u{FF11}]"),
  ("n_number_expression", "[1+2]"),
  ("n_number_hex_1_digit", "[0x1]"),
  ("n_number_hex_2_digits", "[0x42]"),
  ("n_number_infinity", "[Infinity]"),
  ("n_number_invalid+-", "[0e+-1]"),
  ("n_number_invalid-negative-real", "[-123.123foo]"),
  ("n_number_minus_infinity", "[-Infinity]"),
  ("n_number_minus_sign_with_trailing_garbage", "[-foo]"),
  ("n_number_minus_space_1", "[- 1]"),
  ("n_number_neg_int_starting_with_zero", "[-012]"),
  ("n_number_neg_real_without_int_part", "[-.123]"),
  ("n_number_neg_with_garbage_at_end", "[-1x]"),
  ("n_number_real_garbage_after_e", "[1ea]"),
  ("n_number_real_without_fractional_part", "[1.]"),
  ("n_number_starting_with_dot", "[.123]"),
  ("n_number_with_alpha", "[1.2a-3]"),
  ("n_number_with_alpha_char", "[1.8011670033376514H-308]"),
  ("n_number_with_leading_zero", "[012]"),
  ("n_object_bad_value", r#"["x", truth]"#),
  ("n_object_bracket_key", r#"{[: "x"}"#),
  ("n_object_comma_instead_of_colon", r#"{"x", null}"#),
  ("n_object_double_colon", r#"{"x"::"b"}"#),
  ("n_object_emoji", "{\u{1F1E8}\u{1F1ED}}"),
  ("n_object_garbage_at_end", r#"{"a":"a" 123}"#),
  ("n_object_key_with_single_quotes", "{key: 'value'}"),
  ("n_object_missing_colon", r#"{"a" b}"#),
  ("n_object_missing_key", r#"{:"b"}"#),
  ("n_object_missing_semicolon", r#"{"a" "b"}"#),
  ("n_object_missing_value", "{\"a\":"),
  ("n_object_no-colon", "{\"a\""),
  ("n_object_non_string_key", "{1:1}"),
  (
    "n_object_non_string_key_but_huge_number_instead",
    "{9999E9999:1}",
  ),
  ("n_object_repeated_null_null", "{null:null,null:null}"),
  ("n_object_several_trailing_commas", r#"{"id":0,,,,,}"#),
  ("n_object_single_quote", "{'a':0}"),
  ("n_object_trailing_comma", r#"{"id":0,}"#),
  ("n_object_trailing_comment", r#"{"a":"b"}/**/"#),
  ("n_object_trailing_comment_open", r#"{"a":"b"}/**//"#),
  ("n_object_trailing_comment_slash_open", r#"{"a":"b"}//"#),
  (
    "n_object_trailing_comment_slash_open_incomplete",
    r#"{"a":"b"}/"#,
  ),
  ("n_object_two_commas_in_a_row", r#"{"a":"b",,"c":"d"}"#),
  ("n_object_unquoted_key", r#"{a: "b"}"#),
  ("n_object_unterminated-value", "{\"a\":\"a"),
  ("n_object_with_single_string", r#"{ "foo" : "bar", "a" }"#),
  ("n_object_with_trailing_garbage", r#"{"a":"b"}#"#),
  ("n_single_space", " "),
  ("n_string_1_surrogate_then_escape", r#"["\uD800\"]"#),
  ("n_string_1_surrogate_then_escape_u", r#"["\uD800\u"]"#),
  ("n_string_1_surrogate_then_escape_u1", r#"["\uD800\u1"]"#),
  ("n_string_1_surrogate_then_escape_u1x", r#"["\uD800\u1x"]"#),
  ("n_string_accentuated_char_no_quotes", "[\u{E9}]"),
  ("n_string_backslash_00", "[\"\\\u{0}\"]"),
  ("n_string_escape_x", r#"["\x00"]"#),
  ("n_string_escaped_backslash_bad", r#"["\\\"]"#),
  ("n_string_escaped_ctrl_char_tab", "[\"\\\t\"]"),
  ("n_string_escaped_emoji", "[\"\\\u{1F300}\"]"),
  ("n_string_incomplete_escape", r#"["\"]"#),
  ("n_string_incomplete_escaped_character", r#"["\u00A"]"#),
  ("n_string_incomplete_surrogate", r#"["\uD834\uDd"]"#),
  (
    "n_string_incomplete_surrogate_escape_invalid",
    r#"["\uD800\uD800\x"]"#,
  ),
  ("n_string_invalid_backslash_esc", r#"["\a"]"#),
  ("n_string_invalid_unicode_escape", r#"["\uqqqq"]"#),
  ("n_string_leading_uescaped_thinspace", r#"[\u0020"asd"]"#),
  ("n_string_no_quotes_with_bad_escape", r#"[\n]"#),
  ("n_string_single_doublequote", "\""),
  ("n_string_single_quote", "['single quote']"),
  ("n_string_single_string_no_double_quotes", "abc"),
  ("n_string_start_escape_unclosed", "[\"\\"),
  ("n_string_unescaped_ctrl_char", "[\"a\u{0}a\"]"),
  ("n_string_unescaped_newline", "[\"new\nline\"]"),
  ("n_string_unescaped_tab", "[\"\t\"]"),
  ("n_string_unicode_CapitalU", r#""\UA66D""#),
  ("n_string_with_trailing_garbage", "\"\"x"),
  ("n_structure_U+2060_word_joined", "[\u{2060}]"),
  ("n_structure_UTF8_BOM_no_data", "\u{FEFF}"),
  ("n_structure_angle_bracket_.", "<.>"),
  ("n_structure_angle_bracket_null", "[<null>]"),
  ("n_structure_array_trailing_garbage", "[1]x"),
  ("n_structure_array_with_extra_array_close", "[1]]"),
  ("n_structure_array_with_unclosed_string", "[\"asd]"),
  ("n_structure_ascii-unicode-identifier", "a\u{E5}"),
  ("n_structure_capitalized_True", "[True]"),
  ("n_structure_close_unopened_array", "1]"),
  (
    "n_structure_comma_instead_of_closing_brace",
    "{\"x\": true,",
  ),
  ("n_structure_double_array", "[][]"),
  ("n_structure_end_array", "]"),
  ("n_structure_lone-open-bracket", "["),
  ("n_structure_no_data", ""),
  ("n_structure_null-byte-outside-string", "[\u{0}]"),
  ("n_structure_number_with_trailing_garbage", "2@"),
  ("n_structure_object_followed_by_closing_object", "{}}"),
  ("n_structure_object_unclosed_no_value", "{\"\":"),
  ("n_structure_object_with_comment", r#"{"a":/*comment*/"b"}"#),
  (
    "n_structure_object_with_trailing_garbage",
    "{\"a\": true} \"x\"",
  ),
  ("n_structure_open_array_apostrophe", "['"),
  ("n_structure_open_array_comma", "[,"),
  ("n_structure_open_array_open_object", "[{"),
  ("n_structure_open_array_open_string", "[\"a"),
  ("n_structure_open_array_string", "[\"a\""),
  ("n_structure_open_object", "{"),
  ("n_structure_open_object_close_array", "{]"),
  ("n_structure_open_object_comma", "{,"),
  ("n_structure_open_object_open_array", "{["),
  ("n_structure_open_object_open_string", "{\"a"),
  ("n_structure_open_object_string_with_apostrophes", "{'a'"),
  ("n_structure_open_open", r#"["\{["\{["\{["\{"#),
  ("n_structure_single_star", "*"),
  ("n_structure_trailing_#", r#"{"a":"b"}#{}"#),
  ("n_structure_uescaped_LF_before_string", r#"[\u000A""]"#),
  ("n_structure_unclosed_array", "[1"),
  ("n_structure_unclosed_array_partial_null", "[ false, nul"),
  (
    "n_structure_unclosed_array_unfinished_false",
    "[ true, fals",
  ),
  ("n_structure_unclosed_array_unfinished_true", "[ false, tru"),
  ("n_structure_unclosed_object", "{\"asd\":\"asd\""),
  ("n_structure_unicode-identifier", "\u{E5}"),
  ("n_structure_whitespace_U+2060_word_joiner", "[\u{2060}]"),
  ("n_structure_whitespace_formfeed", "[\u{c}]"),
];

/// Reads `input` at the default depth and expects it to be accepted.
fn accepted(name: &str, input: &str) -> Tape {
  read(input, DEFAULT_MAX_DEPTH)
    .unwrap_or_else(|error| panic!("{name}: {input:?} was refused: {error}"))
}

/// Reads `input` at the default depth and expects it to be refused; answers what and where.
fn refused(input: &str) -> (ReadErrorKind, usize) {
  match read(input, DEFAULT_MAX_DEPTH) {
    Ok(_) => panic!("{input:?} was accepted"),
    Err(error) => (error.kind(), error.offset()),
  }
}

/// A value, owned, so a test can compare a whole tree with one `assert_eq!`.
#[derive(Debug, PartialEq)]
enum Tree {
  Null,
  Bool(bool),
  Number(String),
  String(String),
  Array(Vec<Tree>),
  Object(Vec<(String, Tree)>),
}

/// Copies a view into a [`Tree`]. Recursive, which is fine for the shallow fixtures it is used on.
fn tree(value: Value<'_>) -> Tree {
  match value {
    Value::Null => Tree::Null,
    Value::Bool(value) => Tree::Bool(value),
    Value::Number(number) => Tree::Number(number.as_str().into()),
    Value::String(text) => Tree::String(text.into()),
    Value::Array(elements) => Tree::Array(elements.map(tree).collect()),
    Value::Object(members) => Tree::Object(
      members
        .map(|(name, value)| (String::from(name), tree(value)))
        .collect(),
    ),
  }
}

/// The two size bounds the reader's header states, read off a tape.
fn assert_bounded(name: &str, input: &str, tape: &Tape) {
  assert!(
    tape.entries.len() <= input.len(),
    "{name}: {} entries for {} input bytes",
    tape.entries.len(),
    input.len()
  );
  assert!(
    tape.arena.len() <= input.len(),
    "{name}: {} arena bytes for {} input bytes",
    tape.arena.len(),
    input.len()
  );
}

#[test]
fn every_y_row_is_accepted_and_bounded() {
  for &(name, input) in ACCEPTED {
    let tape = accepted(name, input);
    assert_bounded(name, input, &tape);
  }
}

#[test]
fn every_n_row_is_refused() {
  for &(name, input) in REFUSED {
    assert!(
      read(input, DEFAULT_MAX_DEPTH).is_err(),
      "{name}: {input:?} was accepted"
    );
  }
}

/// The suite's duplicated-name rows, refused at the repeat.
#[test]
fn a_repeated_name_is_refused_at_its_repeat() {
  for &(name, input) in REPEATED_NAMES {
    assert_eq!(
      refused(input),
      (ReadErrorKind::DuplicateKey, 9),
      "{name}: {input:?}"
    );
  }

  // Names compare as decoded: an escape that spells the same name is the same name.
  assert_eq!(
    refused(r#"{"a":1,"\u0061":2}"#),
    (ReadErrorKind::DuplicateKey, 7)
  );
  // The repeat need not be adjacent.
  assert_eq!(
    refused(r#"{"a":1,"b":2,"a":3}"#),
    (ReadErrorKind::DuplicateKey, 13)
  );
  // With two names repeated, the first name in document order to repeat an earlier one is
  // reported: `b` at 13, before `a` at 19.
  assert_eq!(
    refused(r#"{"b":1,"a":2,"b":3,"a":4}"#),
    (ReadErrorKind::DuplicateKey, 13)
  );
  // An object is checked when it closes, so a nested repeat is found before an outer one.
  assert_eq!(
    refused(r#"{"a":{"b":1,"b":2},"a":3}"#),
    (ReadErrorKind::DuplicateKey, 12)
  );

  // Names are an object's own: the same name in two objects, or in an object and the one inside
  // it, is no repeat.
  for input in [
    r#"[{"a":1},{"a":2}]"#,
    r#"{"a":{"a":{"a":null}}}"#,
    r#"{"a":1,"A":2,"a ":3,"\u0061\u0062":4}"#,
  ] {
    let tape = accepted("distinct names", input);
    assert_bounded("distinct names", input, &tape);
  }
}

/// A `\u` escape of half a surrogate pair is refused unless it is a high half followed at once by
/// a low one — JSONTestSuite's `i_` rows for lone surrogates, decided here as refusals.
#[test]
fn a_lone_surrogate_is_refused_at_its_escape() {
  for (input, offset) in [
    // i_string_1st_surrogate_but_2nd_missing
    (r#"["\uDADA"]"#, 2),
    // i_string_1st_valid_surrogate_2nd_invalid
    (r#"["\uD888\u1234"]"#, 2),
    // i_string_incomplete_surrogate_and_escape_valid
    (r#"["\uD800\n"]"#, 2),
    // i_string_incomplete_surrogate_pair
    (r#"["\uDd1ea"]"#, 2),
    // i_string_incomplete_surrogates_escape_valid
    (r#"["\uD800\uD800\n"]"#, 2),
    // i_string_inverted_surrogates_U+1D11E
    (r#"["\uDd1e\uD834"]"#, 2),
    // i_string_lonely_surrogate
    (r#"["\ud800"]"#, 2),
    // i_object_key_lone_2nd_surrogate
    (r#"{"\uDFAA":0}"#, 2),
    // a high half at the very end of a string, and a low half after text
    (r#""\uD800""#, 1),
    (r#""ab\uDC00""#, 3),
  ] {
    assert_eq!(
      refused(input),
      (ReadErrorKind::LoneSurrogate, offset),
      "{input:?}"
    );
  }

  // A pair decodes to the one character it names, past U+FFFF.
  let tape = accepted("pair", r#""\uD834\uDD1E\ud83d\ude00""#);
  assert_eq!(tape.root().unwrap_string(), "\u{1D11E}\u{1F600}");
}

/// An input that ends inside an escape is an end only while what has arrived could still be
/// completed, at the input's length. A byte that is there and rules the escape out is refused at
/// once, whatever might follow it: after a high half, a missing backslash or `u`, a low half's
/// first digit other than `D` or a second outside `C` to `F`; and a first escape whose two leading
/// digits name a low half. The reader's other fixed lookaheads decide the same way, and are pinned
/// beside them.
#[test]
fn a_text_cut_short_is_an_end_and_a_wrong_byte_is_a_refusal() {
  for (input, expected) in [
    // A high half, then the end, while a low half could still follow: before its backslash, after
    // it, and in its digits, in either case.
    (r#""\uD800"#, (ReadErrorKind::UnexpectedEnd, 7)),
    (r#""\uD800\"#, (ReadErrorKind::UnexpectedEnd, 8)),
    (r#""\uD800\u"#, (ReadErrorKind::UnexpectedEnd, 9)),
    (r#""\uD800\uD"#, (ReadErrorKind::UnexpectedEnd, 10)),
    (r#""\uD800\ud"#, (ReadErrorKind::UnexpectedEnd, 10)),
    (r#""\uD800\uDc"#, (ReadErrorKind::UnexpectedEnd, 11)),
    (r#""\uD800\uDC0"#, (ReadErrorKind::UnexpectedEnd, 12)),
    // A high half, then a byte that rules the low half out: a closing quote, another escape, text,
    // a first digit other than `D`, a second outside `C` to `F`, even with the input ending or a
    // bad digit after it.
    (r#""\uD800""#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800\"""#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800a""#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800\u0"#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800\uD8"#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800\ud8"#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD800\u0ZZZ""#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uDBFF\uDBFF""#, (ReadErrorKind::LoneSurrogate, 1)),
    // A byte that is no hexadecimal digit is its own escape's fault.
    (r#""\uD800\uZ"#, (ReadErrorKind::InvalidEscape, 7)),
    // A first escape whose two leading digits name a low half, at those digits; and, as controls,
    // a first escape that could still be a character or a high half.
    (r#""\uDC"#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\udf"#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uDCZZ""#, (ReadErrorKind::LoneSurrogate, 1)),
    (r#""\uD"#, (ReadErrorKind::UnexpectedEnd, 4)),
    (r#""\uDB"#, (ReadErrorKind::UnexpectedEnd, 5)),
    (r#""\uDBF"#, (ReadErrorKind::UnexpectedEnd, 6)),
    // The other fixed lookaheads: an escape's letter, a `\u`'s digits, a literal's letters and an
    // exponent's digits.
    (r#""\"#, (ReadErrorKind::UnexpectedEnd, 2)),
    (r#""\u00"#, (ReadErrorKind::UnexpectedEnd, 5)),
    (r#""\u00""#, (ReadErrorKind::InvalidEscape, 1)),
    ("nul", (ReadErrorKind::UnexpectedEnd, 3)),
    ("nulL", (ReadErrorKind::UnexpectedByte, 3)),
    ("1e", (ReadErrorKind::UnexpectedEnd, 2)),
    ("1e+", (ReadErrorKind::UnexpectedEnd, 3)),
    ("1e+x", (ReadErrorKind::InvalidNumber, 3)),
  ] {
    assert_eq!(refused(input), expected, "{input:?}");
  }
}

/// Each refusal names what was wrong and the byte it stopped at.
#[test]
fn a_refusal_names_its_kind_and_its_byte() {
  for (input, kind, offset) in [
    ("", ReadErrorKind::UnexpectedEnd, 0),
    (" \n", ReadErrorKind::UnexpectedEnd, 2),
    ("[1,", ReadErrorKind::UnexpectedEnd, 3),
    ("\"abc", ReadErrorKind::UnexpectedEnd, 4),
    ("tru", ReadErrorKind::UnexpectedEnd, 3),
    ("1.", ReadErrorKind::UnexpectedEnd, 2),
    ("-", ReadErrorKind::UnexpectedEnd, 1),
    ("[1,]", ReadErrorKind::UnexpectedByte, 3),
    ("[1 2]", ReadErrorKind::UnexpectedByte, 3),
    ("[nul]", ReadErrorKind::UnexpectedByte, 4),
    (r#"{"a" 1}"#, ReadErrorKind::UnexpectedByte, 5),
    ("{1:1}", ReadErrorKind::UnexpectedByte, 1),
    ("[] x", ReadErrorKind::TrailingContent, 3),
    ("1 2", ReadErrorKind::TrailingContent, 2),
    ("[01]", ReadErrorKind::InvalidNumber, 2),
    ("[-a]", ReadErrorKind::InvalidNumber, 2),
    ("[1.]", ReadErrorKind::InvalidNumber, 3),
    ("[1e+]", ReadErrorKind::InvalidNumber, 4),
    ("[\"a\tb\"]", ReadErrorKind::ControlCharacter, 3),
    (r#"["\x"]"#, ReadErrorKind::InvalidEscape, 2),
    (r#"["\u12G4"]"#, ReadErrorKind::InvalidEscape, 2),
    (r#"["\uD800\uZZZZ"]"#, ReadErrorKind::InvalidEscape, 8),
  ] {
    assert_eq!(refused(input), (kind, offset), "{input:?}");
  }
}

/// RFC 8259 §7's eight two-character escapes, `\u` in both cases, and a pair, each decoded.
#[test]
fn a_string_is_its_decoded_value() {
  for (input, expected) in [
    (r#""""#, ""),
    (r#""plain""#, "plain"),
    (r#""\"\\\/\b\f\n\r\t""#, "\"\\/\u{8}\u{c}\n\r\t"),
    (r#""\u0041\u00e9\u20AC""#, "A\u{e9}\u{20ac}"),
    (r#""\u0000""#, "\u{0}"),
    (
      r#""\ud83d\ude00 and \uD83D\uDE00""#,
      "\u{1f600} and \u{1f600}",
    ),
    ("\"caf\u{e9} \u{1f600}\"", "caf\u{e9} \u{1f600}"),
    ("\"\u{7f}\u{2028}\"", "\u{7f}\u{2028}"),
  ] {
    let tape = accepted(input, input);
    assert_eq!(tape.root().unwrap_string(), expected, "{input:?}");
  }
}

/// A number is its spelling: nothing about its range, precision or kind is decided by the reader.
#[test]
fn a_number_keeps_its_spelling() {
  for input in [
    "0",
    "-0",
    "1",
    "-1",
    "1.0",
    "1e2",
    "1E+2",
    "-1.5e-10",
    "0.000000000000000000000000000001",
    "123456789012345678901234567890",
    "1e400",
    "-0.0e-0",
  ] {
    let tape = accepted(input, input);
    assert_eq!(tape.root().unwrap_number().as_str(), input);
  }

  // Inside containers, and with whitespace around it, the spelling is still the number's alone.
  let tape = accepted("spans", "[ 1.0 , 2e3 ,\n-4 ]");
  let spellings: Vec<&str> = tape
    .root()
    .unwrap_array()
    .map(|value| value.unwrap_number().as_str())
    .collect();
  assert_eq!(spellings, ["1.0", "2e3", "-4"]);

  let tape = accepted("member", r#"{"n": 10.50}"#);
  let (name, value) = tape.root().unwrap_object().next().expect("one member");
  assert_eq!((name, value.unwrap_number().as_str()), ("n", "10.50"));
}

/// The depth bound, at the limit and one past it, for arrays and for objects.
#[test]
fn the_depth_bound_holds_at_its_limit_and_refuses_past_it() {
  assert_eq!(DEFAULT_MAX_DEPTH, 64);

  let arrays = |depth: usize| format!("{}{}", "[".repeat(depth), "]".repeat(depth));
  let at = arrays(DEFAULT_MAX_DEPTH);
  let tape = accepted("64 arrays", &at);
  assert_eq!(tape.entries.len(), DEFAULT_MAX_DEPTH);
  assert_bounded("64 arrays", &at, &tape);
  // The bracket that would open the 65th is where the refusal is.
  assert_eq!(
    refused(&arrays(DEFAULT_MAX_DEPTH + 1)),
    (ReadErrorKind::TooDeep, 64)
  );

  let objects = |depth: usize| format!("{}0{}", r#"{"a":"#.repeat(depth), "}".repeat(depth));
  let at = objects(DEFAULT_MAX_DEPTH);
  let tape = accepted("64 objects", &at);
  assert_bounded("64 objects", &at, &tape);
  // Each `{"a":` is five bytes, so the 65th brace is at 320.
  assert_eq!(
    refused(&objects(DEFAULT_MAX_DEPTH + 1)),
    (ReadErrorKind::TooDeep, 320)
  );

  // Depth is how many are open at once, not how many there are.
  let wide = format!("[{}[]]", "[],".repeat(100));
  accepted("wide", &wide);
  assert!(read(&wide, 2).is_ok());
  assert_eq!(
    read(&wide, 1).map(|_| ()).map_err(|error| error.kind()),
    Err(ReadErrorKind::TooDeep)
  );

  // The limit is the caller's: zero admits a scalar and nothing else.
  assert!(read("0", 0).is_ok());
  assert_eq!(
    read("[]", 0)
      .map(|_| ())
      .map_err(|error| (error.kind(), error.offset())),
    Err((ReadErrorKind::TooDeep, 0))
  );
  assert_eq!(
    read("{}", 0)
      .map(|_| ())
      .map_err(|error| (error.kind(), error.offset())),
    Err((ReadErrorKind::TooDeep, 0))
  );
  assert!(read("[[[]]]", 3).is_ok());
  assert_eq!(
    read("[[[]]]", 2)
      .map(|_| ())
      .map_err(|error| (error.kind(), error.offset())),
    Err((ReadErrorKind::TooDeep, 2))
  );

  // JSONTestSuite's `n_structure_100000_opening_arrays`: refused at the 65th bracket, having read
  // nothing past it, and with no native stack spent on the depth.
  assert_eq!(refused(&"[".repeat(100_000)), (ReadErrorKind::TooDeep, 64));
}

/// The entry bound — never more entries than input bytes — at its densest, which is equality.
///
/// It cannot be crossed, so there is no input over it to refuse: every entry has a byte of its
/// own. What is checked is the shapes that come closest. A lone digit is one entry for one byte,
/// the bound exactly; a wide array of digits is one entry per two bytes plus the array's own; and
/// an object of one-character names spends four bytes on each name and value pair.
#[test]
fn the_entry_bound_holds_at_its_densest() {
  let tape = accepted("digit", "7");
  assert_eq!((tape.entries.len(), "7".len()), (1, 1));

  let digits = format!("[{}0]", "0,".repeat(1000));
  let tape = accepted("digits", &digits);
  assert_eq!(tape.entries.len(), 1002);
  assert_bounded("digits", &digits, &tape);

  let mut names = String::from("{");
  for index in 0..26u8 {
    if index > 0 {
      names.push(',');
    }
    names.push('"');
    names.push(char::from(b'a' + index));
    names.push_str("\":0");
  }
  names.push('}');
  let tape = accepted("names", &names);
  assert_eq!(tape.entries.len(), 1 + 2 * 26);
  assert_bounded("names", &names, &tape);

  // The arena at its tightest: a string of escapes keeps one byte for every six it spends.
  let escapes = format!("\"{}\"", r"\u0041".repeat(100));
  let tape = accepted("escapes", &escapes);
  assert_eq!(tape.arena.len(), 100);
  assert_bounded("escapes", &escapes, &tape);
}

/// Reads `input` at the default depth, as [`read`] does, once `lower` has lowered the reader's
/// ceilings, which only a test does.
fn read_lowered(input: &str, lower: impl FnOnce(&mut Reader<'_>)) -> Result<Tape, ReadError> {
  let mut reader = Reader::new(input, DEFAULT_MAX_DEPTH);
  lower(&mut reader);
  reader.document()
}

/// [`read_lowered`], expected to refuse; answers what and where.
fn refused_lowered(input: &str, lower: impl FnOnce(&mut Reader<'_>)) -> (ReadErrorKind, usize) {
  match read_lowered(input, lower) {
    Ok(_) => panic!("{input:?} was accepted"),
    Err(error) => (error.kind(), error.offset()),
  }
}

/// Each of the reader's three vectors grows to its ceiling, once, and refuses one element more at
/// the byte where it begins. The ceilings are lowered, as only a test does, so that the last growth
/// and the refusal run on a few bytes rather than on gigabytes.
#[test]
fn each_table_grows_to_its_ceiling_and_refuses_past_it() {
  // The tape. `std` grows from four entries to eight; under a ceiling of five the second growth is
  // to five, and a sixth entry is refused at its first byte.
  let tape = read_lowered("[0,0,0,0]", |reader| reader.entry_limit = 5).expect("five entries");
  assert_eq!((tape.entries.len(), tape.entries.capacity()), (5, 5));
  assert_eq!(
    refused_lowered("[0,0,0,0,0]", |reader| reader.entry_limit = 5),
    (ReadErrorKind::TapeTooLarge, 8)
  );
  // A ceiling below `std`'s first capacity holds the first growth to it.
  let tape = read_lowered("[0]", |reader| reader.entry_limit = 2).expect("two entries");
  assert_eq!((tape.entries.len(), tape.entries.capacity()), (2, 2));
  // Every kind of entry is held to the ceiling and refused where the text commits to it: a
  // container, a string, a literal and a number at the comma that asks for one, a name at the
  // opening quote of its member.
  for (input, limit, offset) in [
    ("[0,[]]", 2, 2),
    ("[0,{}]", 2, 2),
    (r#"[0,"a"]"#, 2, 2),
    ("[0,true]", 2, 2),
    ("[0,null]", 2, 2),
    ("[0,-1]", 2, 2),
    (r#"{"a":0}"#, 1, 1),
    (r#"{"a":0}"#, 2, 1),
    (r#"{"a":0,"b":0}"#, 4, 6),
    ("0", 0, 0),
  ] {
    assert_eq!(
      refused_lowered(input, |reader| reader.entry_limit = limit),
      (ReadErrorKind::TapeTooLarge, offset),
      "{input:?} under a ceiling of {limit}"
    );
  }

  // The stack, under a depth limit that would admit more: two frames fit, and a third is refused
  // at its bracket by the ceiling, not as `TooDeep`.
  assert!(read_lowered("[{}]", |reader| reader.frame_limit = 2).is_ok());
  assert_eq!(
    refused_lowered(r#"[{"a":[]}]"#, |reader| reader.frame_limit = 2),
    (ReadErrorKind::TapeTooLarge, 6)
  );
  // An opener the stack refuses leaves the tape as it was: its vector is full here, and growing it
  // for an entry that is then refused would be a reservation the refusal could have spared.
  let mut reader = Reader::new("[[", DEFAULT_MAX_DEPTH);
  reader.frame_limit = 1;
  reader.entries = Vec::with_capacity(1);
  reader.open(0, false).expect("the first frame fits");
  let full = (reader.entries.len(), reader.entries.capacity());
  assert_eq!(full.0, full.1);
  let refused = reader.open(1, false).expect_err("the stack is full");
  assert_eq!(
    (refused.kind(), refused.offset()),
    (ReadErrorKind::TapeTooLarge, 1)
  );
  assert_eq!((reader.entries.len(), reader.entries.capacity()), full);

  // A member whose colon is missing or wrong is refused by the colon's own error, before either
  // vector grows: both are full here, and a reservation for an entry and a name that the refusal
  // then discards is what the check at the quote cannot see.
  for (input, expected) in [
    (r#"{"a""#, (ReadErrorKind::UnexpectedEnd, 4)),
    (r#"{"a"  "#, (ReadErrorKind::UnexpectedEnd, 6)),
    (r#"{"a" x"#, (ReadErrorKind::UnexpectedByte, 5)),
    (r#"{"a","b":0}"#, (ReadErrorKind::UnexpectedByte, 4)),
  ] {
    let mut reader = Reader::new(input, DEFAULT_MAX_DEPTH);
    reader.entries = Vec::with_capacity(1);
    reader.entries.push(Entry::Null);
    reader.names = Vec::with_capacity(1);
    reader.names.push(Name {
      text: Text { start: 0, end: 0 },
      at: 0,
    });
    reader.at = 1;
    let full = (
      (reader.entries.len(), reader.entries.capacity()),
      (reader.names.len(), reader.names.capacity()),
    );
    let ((entries_len, entries_capacity), (names_len, names_capacity)) = full;
    assert_eq!(entries_len, entries_capacity);
    assert_eq!(names_len, names_capacity);
    let refused = reader.name().expect_err(input);
    assert_eq!((refused.kind(), refused.offset()), expected, "{input:?}");
    assert_eq!(
      (
        (reader.entries.len(), reader.entries.capacity()),
        (reader.names.len(), reader.names.capacity()),
      ),
      full,
      "{input:?}"
    );
  }

  // The open objects' names: an inner object's names leave with it, so two at a time fit here,
  // and a third open at once is refused at its quote.
  assert!(read_lowered(r#"{"a":{"b":0},"c":0}"#, |reader| reader.name_limit = 2).is_ok());
  assert_eq!(
    refused_lowered(r#"{"a":{"b":0,"c":0}}"#, |reader| reader.name_limit = 2),
    (ReadErrorKind::TapeTooLarge, 11)
  );

  // A comma commits the text to another element: with no room for the smallest completion it is
  // refused at the comma, and an input that ends after it is not an end that more input could mend.
  // An array needs one entry for the next value; an object needs two, its name and its value, and
  // one name.
  for (input, limit) in [
    ("[0,", 2),
    ("[0, ", 2),
    ("[0,]", 2),
    (r#"{"a":0,"#, 4),
    (r#"{"a":0,"b"#, 4),
    (r#"{"a":0,"b":"#, 4),
    (r#"{"a":0, "#, 4),
    (r#"{"a":0,"#, 3),
  ] {
    let (kind, offset) = refused_lowered(input, |reader| reader.entry_limit = limit);
    assert_eq!(
      kind,
      ReadErrorKind::TapeTooLarge,
      "{input:?} under a ceiling of {limit}"
    );
    assert_eq!(input.as_bytes()[offset], b',', "{input:?}");
  }
  // The first member is committed to at its quote, which wants two entries beyond the object's.
  for input in [r#"{"a"#, r#"{"a":"#] {
    assert_eq!(
      refused_lowered(input, |reader| reader.entry_limit = 2),
      (ReadErrorKind::TapeTooLarge, 1),
      "{input:?}"
    );
  }
  // The same for the names of the open objects: a second member's comma wants one more.
  assert_eq!(
    refused_lowered(r#"{"a":0,"#, |reader| reader.name_limit = 1),
    (ReadErrorKind::TapeTooLarge, 6)
  );
  // And a text that fits to the slot still reads, one that ends short of its completion still ends.
  let tape = read_lowered(r#"{"a":0,"b":0}"#, |reader| reader.entry_limit = 5).expect("five slots");
  assert_eq!((tape.entries.len(), tape.entries.capacity()), (5, 5));
  assert!(read_lowered("[0,0]", |reader| reader.entry_limit = 3).is_ok());
  assert_eq!(
    refused_lowered("[0,", |reader| reader.entry_limit = 3),
    (ReadErrorKind::UnexpectedEnd, 3)
  );
  assert_eq!(
    refused_lowered(r#"{"a":0,"b"#, |reader| reader.entry_limit = 5),
    (ReadErrorKind::UnexpectedEnd, 9)
  );

  // A value or name the tape has no room for is refused at its first byte, before any of it is
  // read, so an input that ends inside one is not an end: no more input could make it fit.
  for input in ["[tru", r#"["ab"#, "[-", r#"{"a"#] {
    assert_eq!(
      refused_lowered(input, |reader| reader.entry_limit = 1),
      (ReadErrorKind::TapeTooLarge, 1),
      "{input:?}"
    );
  }
  assert_eq!(
    refused_lowered(r#"{"a":{"b"#, |reader| reader.name_limit = 1),
    (ReadErrorKind::TapeTooLarge, 6)
  );
}

/// The views: lengths known before the walk, children in document order, and a `Debug` that does
/// not walk.
#[test]
fn the_view_walks_in_document_order() {
  let tape = accepted(
    "mixed",
    r#"[1, "a", [2, 3], {"k": null, "j": [true]}, false]"#,
  );
  assert_eq!(
    tree(tape.root()),
    Tree::Array(Vec::from([
      Tree::Number("1".into()),
      Tree::String("a".into()),
      Tree::Array(Vec::from([
        Tree::Number("2".into()),
        Tree::Number("3".into())
      ])),
      Tree::Object(Vec::from([
        ("k".into(), Tree::Null),
        ("j".into(), Tree::Array(Vec::from([Tree::Bool(true)]))),
      ])),
      Tree::Bool(false),
    ]))
  );

  let mut elements = tape.root().unwrap_array();
  assert_eq!(elements.len(), 5);
  assert!(elements.next().is_some());
  assert_eq!(elements.len(), 4);
  assert_eq!(elements.by_ref().count(), 4);
  assert!(elements.next().is_none());

  // A view of a deep array prints as its length, not as its contents.
  let deep = format!("{}{}", "[".repeat(64), "]".repeat(64));
  let tape = accepted("deep", &deep);
  assert_eq!(
    format!("{:?}", tape.root()),
    "Array(Elements { remaining: 1 })"
  );
}

/// A tape owns what it read, so it outlives the text.
#[test]
fn a_tape_outlives_its_input() {
  let tape = {
    let input = String::from(r#"{"name": "\u0041da"}"#);
    read(&input, DEFAULT_MAX_DEPTH).expect("valid")
  };
  let (name, value) = tape.root().unwrap_object().next().expect("one member");
  assert_eq!((name, value.unwrap_string()), ("name", "Ada"));
}
