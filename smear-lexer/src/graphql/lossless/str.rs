// `"#[^\n\r]*?"` is the `Comment` rule's pattern over a text source. The rule matches the whole
// comment before its hook runs, so the token is the whole comment even when the token ceiling
// refuses it. It stays non-greedy: logos refuses an unbounded greedy repetition of a class that is
// all but a line terminator, and its DFA matches longest either way.

super::token!(str_token<'a>(&'a str, char, str, true, "#[^\n\r]*?",));

#[cfg(feature = "hipstr_0_8")]
super::token!(hipstr_token<'a>(hipstr_0_8::HipStr<'a>, char, str, true, "#[^\n\r]*?", &'a str));

#[cfg(feature = "packvec_0_1")]
super::token!(packvec_utf8_token[S: packvec_0_1::InlineSize](
  packvec_0_1::Utf8Vec<S>,
  char,
  str,
  true,
  "#[^\n\r]*?"
));
