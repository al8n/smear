//! The escaping of a GraphQL string, which the schema builder and the GraphQLx lowering both write.

/// The hex digits graphql-js's `\u00XX` escapes spell, upper case.
const HEX: [&str; 16] = [
  "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "A", "B", "C", "D", "E", "F",
];

/// `printString`'s escaping, without the quotes: the short forms for `\b` `\t` `\n` `\f` `\r` `"`
/// and `\`, and `\u00XX` for every other code point in U+0000–U+001F and U+007F–U+009F. `/` is left
/// alone, as graphql-js leaves it.
///
/// What it writes between two quotes is safe to hand the parser: a quote or a line terminator in
/// the text comes out escaped, so no text can close the literal it sits in. The output is handed to
/// `put` in pieces, and the first refusal ends it.
pub(crate) fn escape<E>(text: &str, mut put: impl FnMut(&str) -> Result<(), E>) -> Result<(), E> {
  let mut clean = 0;
  for (at, ch) in text.char_indices() {
    let short = match ch {
      '"' => Some("\\\""),
      '\\' => Some("\\\\"),
      '\u{8}' => Some("\\b"),
      '\t' => Some("\\t"),
      '\n' => Some("\\n"),
      '\u{c}' => Some("\\f"),
      '\r' => Some("\\r"),
      _ if ch <= '\u{1f}' || ('\u{7f}'..='\u{9f}').contains(&ch) => None,
      _ => continue,
    };
    put(&text[clean..at])?;
    match short {
      Some(short) => put(short)?,
      None => {
        // At most U+009F, so the high digit is at most 9.
        let code = u32::from(ch) as usize;
        put("\\u00")?;
        put(HEX[code >> 4])?;
        put(HEX[code & 0xf])?;
      }
    }
    clean = at + ch.len_utf8();
  }
  put(&text[clean..])
}
