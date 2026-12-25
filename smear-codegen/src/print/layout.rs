//! The layout of an item over lines, written from its own tokens, for an item whose text by
//! prettyplease does not read back as them.
//!
//! The writer adds whitespace and no other character, but for a doc attribute, written as the
//! `///` comment that lexes back to it. So it keeps every comma and every brace the item holds, and
//! adds none: where rustfmt would add a trailing comma or a block, the text stands without it.
//!
//! # Between two tokens on one line
//!
//! Two punctuation marks stand together or apart as the item holds them, which is no choice.
//! Every other space is taste ([`gap`]), read from the token before, the one after, and the one or
//! two before those.
//!
//! # Where a line ends
//!
//! - A block is always written over lines: a braced group that holds, at its own level, a `;`, a
//!   `=>`, an attribute or a braced group that is not empty, and any group that holds a block.
//! - Any other group stays on its line when it fits in [`WIDTH`] columns with what follows it, up
//!   to the next separator, closer or `{`. One that does not is broken: its contents stand on lines
//!   of their own, one level in, and its closer on its own line.
//! - An attribute's brackets are one line, as is a group [`DEEPEST`] broken groups deep, so that
//!   the indentation does not grow with the square of the nesting.
//! - In a broken group a line ends after a `;`, after a `,` outside `<…>`, and, in braces, after an
//!   attribute that begins its line and after a `}` that nothing continues.
//! - A `where` clause that fits on its line stays there. One that does not stands on lines of its
//!   own, each predicate one level in.
//!
//! # Cost
//!
//! One pass, with no recursion. Each look ahead stops once it is wider than a line, and each
//! delimiter knows its partner, so the tokens read for each token written are bounded.

use proc_macro2::Delimiter;
use rustc_literal_escaper::unescape_str;

use super::{
  INDENT, holds_controls,
  lexer::{self, Flat},
};

/// The columns a line aims at. A line with nowhere to end passes it.
const WIDTH: usize = 100;

/// The most broken groups that stand inside one another. A deeper group is written on one line.
const DEEPEST: usize = 24;

/// The tokens of an attribute `#[doc = "…"]`.
const DOC_TOKENS: usize = 6;

/// `emitted` laid out over lines, standing `depth` modules below the file's root: the tokens in
/// order, with whitespace between them and no other character, a doc attribute as its `///` comment
/// where [`doc`] answers one. The text ends in a newline. Each delimiter of `emitted` has its
/// partner, as [`lexer::flatten`] answers them.
pub(crate) fn write(emitted: &[Flat], depth: usize) -> String {
  let plan = plan(emitted);
  let mut page = Page {
    text: String::new(),
    col: 0,
  };
  let mut around = Around {
    level: depth,
    angle: 0,
    hang: false,
  };
  // Each broken group the token stands in: its closer, and what stands around the group.
  let mut broken: Vec<(usize, Around)> = Vec::new();
  // No line ends before this token: it follows a group or a clause written on one line.
  let mut whole = 0;
  // The token that begins the current line, and whether the next token begins one.
  let mut line = 0;
  let mut start = true;
  let mut i = 0;
  while let Some(token) = emitted.get(i) {
    if let Some((_, outer)) = broken.pop_if(|(closer, _)| *closer == i) {
      around = outer;
      page.newline(around);
      line = i;
      page.put(token);
    } else {
      if *token == Flat::Open(Delimiter::Brace) && i >= whole && around.angle == 0 {
        around.hang = false;
      }
      if start {
        page.newline(around);
        line = i;
        if let Some(text) = doc(&emitted[i..]) {
          page.text.push_str("///");
          page.text.push_str(&text);
          i += DOC_TOKENS;
          continue;
        }
      } else if i >= whole && is_word(token, "where") {
        let end = plan.clause(i);
        if page.col + plan.at[end] - plan.at[i] > WIDTH {
          page.newline(around);
          page.put(token);
          around.hang = true;
          start = true;
          i += 1;
          continue;
        }
        whole = end;
        page.space();
      } else if gap(emitted, i) {
        page.space();
      }
      page.put(token);
      if matches!(token, Flat::Open(_)) && i >= whole {
        let close = plan.pair[i];
        if close == i + 1
          || plan.attribute(i).is_some()
          || plan.fits(i, page.col - width(token))
          || broken.len() == DEEPEST
        {
          whole = close + 1;
        } else {
          broken.push((close, around));
          around = Around {
            level: around.level + 1 + usize::from(around.hang),
            angle: 0,
            hang: false,
          };
          start = true;
          i += 1;
          continue;
        }
      }
    }

    // Whether the line ends after the token, in the innermost broken group.
    start = false;
    if i + 1 >= whole {
      let braces = broken
        .last()
        .is_none_or(|(closer, _)| emitted[*closer] == Flat::Close(Delimiter::Brace));
      match token {
        Flat::Close(Delimiter::Bracket) if braces => {
          start = plan.attribute(plan.pair[i]) == Some(line);
        }
        Flat::Close(Delimiter::Brace) if braces && !continues(emitted.get(i + 1)) => {
          start = true;
          around.angle = 0;
        }
        Flat::Close(_) => {}
        // The last token of a clause written on one line.
        _ if i < whole => {}
        Flat::Punct('<', _) => around.angle += 1,
        Flat::Punct('>', _) if !ends_arrow(emitted, i) => {
          around.angle = around.angle.saturating_sub(1);
        }
        Flat::Punct(';', _) => {
          start = true;
          around.angle = 0;
          around.hang = false;
        }
        Flat::Punct(',', _) if around.angle == 0 => start = true,
        _ => {}
      }
    }
    i += 1;
  }
  page.text.push('\n');
  page.text
}

/// Where the writer stands in the innermost broken group.
#[derive(Clone, Copy)]
struct Around {
  /// The levels a line is indented.
  level: usize,
  /// The `<` not closed yet.
  angle: usize,
  /// Whether it is in a broken `where` clause, whose lines stand one level further in.
  hang: bool,
}

/// The text written, and the column its last line has reached.
struct Page {
  text: String,
  col: usize,
}

impl Page {
  /// Ends the line, if there is one, and indents the next.
  fn newline(&mut self, around: Around) {
    if !self.text.is_empty() {
      self.text.push('\n');
    }
    let levels = around.level + usize::from(around.hang);
    for _ in 0..levels {
      self.text.push_str(INDENT);
    }
    self.col = INDENT.len() * levels;
  }

  /// Writes a space.
  fn space(&mut self) {
    self.text.push(' ');
    self.col += 1;
  }

  /// Writes `token`.
  fn put(&mut self, token: &Flat) {
    match token {
      Flat::Open(delimiter) => self.text.push_str(match delimiter {
        Delimiter::Parenthesis => "(",
        Delimiter::Bracket => "[",
        Delimiter::Brace => "{",
        Delimiter::None => "",
      }),
      Flat::Close(delimiter) => self.text.push_str(match delimiter {
        Delimiter::Parenthesis => ")",
        Delimiter::Bracket => "]",
        Delimiter::Brace => "}",
        Delimiter::None => "",
      }),
      Flat::Ident(text) | Flat::Lifetime(text) | Flat::Literal(text) => self.text.push_str(text),
      Flat::Punct(mark, _) => self.text.push(*mark),
    }
    self.col += width(token);
  }
}

/// The characters `token` is written with.
fn width(token: &Flat) -> usize {
  match token {
    Flat::Open(Delimiter::None) | Flat::Close(Delimiter::None) => 0,
    Flat::Open(_) | Flat::Close(_) | Flat::Punct(..) => 1,
    Flat::Ident(text) | Flat::Lifetime(text) | Flat::Literal(text) => text.chars().count(),
  }
}

/// What one pass over an item's tokens reads ahead of the writing.
struct Plan<'t> {
  tokens: &'t [Flat],
  /// Each delimiter's partner.
  pair: Vec<usize>,
  /// Which opening delimiters begin a block, a group always written over lines.
  block: Vec<bool>,
  /// How wide the tokens before each one are on one line, and last how wide all of them are.
  at: Vec<usize>,
}

/// Reads the [`Plan`] of `tokens`.
fn plan(tokens: &[Flat]) -> Plan<'_> {
  let mut pair: Vec<usize> = (0..tokens.len()).collect();
  let mut block = vec![false; tokens.len()];
  let mut at = Vec::with_capacity(tokens.len() + 1);
  let mut end = 0;
  at.push(end);
  let mut opens: Vec<usize> = Vec::new();
  for (i, token) in tokens.iter().enumerate() {
    end += usize::from(gap(tokens, i)) + width(token);
    at.push(end);
    let (whole, in_braces) = match token {
      Flat::Open(_) => {
        opens.push(i);
        continue;
      }
      Flat::Close(delimiter) => {
        let Some(open) = opens.pop() else {
          continue;
        };
        pair[open] = i;
        pair[i] = open;
        (block[open], *delimiter == Delimiter::Brace && i > open + 1)
      }
      Flat::Punct(';', _) => (false, true),
      Flat::Punct('=', true) => (
        false,
        matches!(tokens.get(i + 1), Some(Flat::Punct('>', _))),
      ),
      Flat::Punct('#', _) => (
        false,
        matches!(tokens.get(i + 1), Some(Flat::Open(Delimiter::Bracket))),
      ),
      _ => continue,
    };
    // `whole` makes a block of any group around it, and `in_braces` of a braced one.
    if let Some(&outer) = opens.last()
      && (whole || (in_braces && tokens[outer] == Flat::Open(Delimiter::Brace)))
    {
      block[outer] = true;
    }
  }
  Plan {
    tokens,
    pair,
    block,
    at,
  }
}

impl Plan<'_> {
  /// The `#` of the attribute whose bracket opens at `open`, if one does.
  fn attribute(&self, open: usize) -> Option<usize> {
    if self.tokens[open] != Flat::Open(Delimiter::Bracket) {
      return None;
    }
    match (back(self.tokens, open, 2), back(self.tokens, open, 1)) {
      (_, Some(Flat::Punct('#', _))) => Some(open - 1),
      (Some(Flat::Punct('#', _)), Some(Flat::Punct('!', _))) => Some(open - 2),
      _ => None,
    }
  }

  /// Whether the group that opens at `open`, in column `col`, stays on its line: it is no block,
  /// and it fits with what follows it.
  fn fits(&self, open: usize, col: usize) -> bool {
    if self.block[open] {
      return false;
    }
    let end = self.through(self.pair[open]);
    let before = self.at[open] + usize::from(gap(self.tokens, open));
    col + self.at[end] - before <= WIDTH
  }

  /// The end of what stands on the line with the group that closes at `close`: up to a separator,
  /// a closer or an open brace. It stops once that is wider than a line.
  fn through(&self, close: usize) -> usize {
    let mut j = close + 1;
    while j < self.tokens.len() && self.at[j] - self.at[close] <= WIDTH {
      match &self.tokens[j] {
        Flat::Close(_) | Flat::Punct(',' | ';', _) => return j + 1,
        Flat::Open(delimiter) if *delimiter == Delimiter::Brace || self.block[j] => return j + 1,
        Flat::Open(_) => j = self.pair[j] + 1,
        _ => j += 1,
      }
    }
    j
  }

  /// The end of the `where` clause that starts at `start`: its `;` or its open brace. It stops as
  /// [`through`](Self::through) does.
  fn clause(&self, start: usize) -> usize {
    let mut j = start;
    while j < self.tokens.len() && self.at[j] - self.at[start] <= WIDTH {
      match &self.tokens[j] {
        Flat::Punct(';', _) | Flat::Open(Delimiter::Brace) => break,
        Flat::Open(_) => j = self.pair[j] + 1,
        _ => j += 1,
      }
    }
    j
  }
}

/// The token `by` before the one at `at`.
fn back(tokens: &[Flat], at: usize, by: usize) -> Option<&Flat> {
  tokens.get(at.checked_sub(by)?)
}

/// Whether a space stands before the token at `at` when it is on one line with the token before.
fn gap(tokens: &[Flat], at: usize) -> bool {
  let (Some(before), Some(after)) = (back(tokens, at, 1), tokens.get(at)) else {
    return false;
  };
  match (before, after) {
    // The item's own spacing, exactly.
    (Flat::Punct(_, joint), Flat::Punct(..)) => !joint,
    (Flat::Open(delimiter), _) => {
      *delimiter == Delimiter::Brace && !matches!(after, Flat::Close(_))
    }
    (_, Flat::Close(delimiter)) => *delimiter == Delimiter::Brace,
    (_, Flat::Open(Delimiter::Brace)) => true,
    (Flat::Punct(mark, _), _) => gap_after_mark(tokens, at, *mark, after),
    (_, Flat::Punct(mark, joint)) => match mark {
      // `for ::a::B`, against `a::b` and `a: b`.
      ':' => *joint && (matches!(before, Flat::Lifetime(_)) || is_keyword(before)),
      // `1 .max(2)`: `1.` is a float.
      '.' => is_number(before),
      // `if !x`, against `vec!`.
      '!' => is_keyword(before),
      ',' | ';' | '?' | '>' => false,
      '<' => {
        matches!(before, Flat::Literal(_))
          || (is_keyword(before)
            && !["fn", "for", "impl", "unsafe"]
              .iter()
              .any(|word| is_word(before, word)))
      }
      _ => true,
    },
    // `&'a [u8]` and `in (a)`, against `f(a)`, `fn(a)` and `pub(crate)`.
    (_, Flat::Open(_)) => {
      matches!(before, Flat::Lifetime(_))
        || (is_keyword(before) && !is_word(before, "fn") && !is_word(before, "pub"))
    }
    _ => true,
  }
}

/// [`gap`] after the mark `mark`, before the token `after` at `at`, which is no mark, no closer and
/// no open brace.
fn gap_after_mark(tokens: &[Flat], at: usize, mark: char, after: &Flat) -> bool {
  let before = back(tokens, at, 2);
  match mark {
    '.' | '$' | '~' | '<' => false,
    // `macro_rules! m`, against `!x` and `vec![x]`.
    '!' => {
      matches!(after, Flat::Ident(_))
        && before.is_some_and(|before| matches!(before, Flat::Ident(_)) && !is_keyword(before))
    }
    '#' => *after != Flat::Open(Delimiter::Bracket),
    // `a: b`, against `a::b`.
    ':' => !matches!(before, Some(Flat::Punct(':', true))),
    // Between two operands, or before one. `&&` is one operator: what stands before both decides.
    '&' | '*' | '-' | '?' => {
      let operand = match before {
        Some(Flat::Punct('&', true)) if mark == '&' => back(tokens, at, 3),
        before => before,
      };
      operand.is_some_and(|token| match token {
        Flat::Close(_) | Flat::Literal(_) => true,
        Flat::Ident(_) => !is_keyword(token),
        _ => false,
      })
    }
    '>' => !matches!(after, Flat::Open(_)),
    _ => true,
  }
}

/// Whether `token` is the identifier `word`.
fn is_word(token: &Flat, word: &str) -> bool {
  matches!(token, Flat::Ident(name) if name == word)
}

/// Whether `token` is a keyword, which the spacing around it reads as no name.
fn is_keyword(token: &Flat) -> bool {
  let Flat::Ident(name) = token else {
    return false;
  };
  matches!(
    name.as_str(),
    "as"
      | "break"
      | "const"
      | "dyn"
      | "else"
      | "enum"
      | "fn"
      | "for"
      | "if"
      | "impl"
      | "in"
      | "let"
      | "loop"
      | "match"
      | "mod"
      | "move"
      | "mut"
      | "pub"
      | "ref"
      | "return"
      | "static"
      | "struct"
      | "trait"
      | "type"
      | "unsafe"
      | "use"
      | "where"
      | "while"
  )
}

/// Whether `token` is a number.
fn is_number(token: &Flat) -> bool {
  matches!(token, Flat::Literal(text) if text.starts_with(|c: char| c.is_ascii_digit()))
}

/// Whether the `>` at `at` ends `->` or `=>`, and so closes no `<`.
fn ends_arrow(tokens: &[Flat], at: usize) -> bool {
  matches!(back(tokens, at, 1), Some(Flat::Punct('-' | '=', true)))
}

/// Whether `next`, after a `}`, stands on the brace's line.
fn continues(next: Option<&Flat>) -> bool {
  next.is_some_and(|next| match next {
    Flat::Punct(mark, _) => matches!(mark, ',' | ';' | '.' | '?' | '=' | '|'),
    Flat::Ident(name) => matches!(name.as_str(), "else" | "as"),
    Flat::Close(_) => true,
    _ => false,
  })
}

/// The text of the attribute `#[doc = "…"]` that `tokens` begin with, when `///` and the text lex
/// back to it: its literal is spelled as rustc spells a doc comment's ([`lexer::doc_text`]), and the
/// text holds no line feed and no control [`holds_controls`] finds, and does not begin with `/`,
/// since `////` opens no doc comment.
fn doc(tokens: &[Flat]) -> Option<String> {
  let [
    Flat::Punct('#', _),
    Flat::Open(Delimiter::Bracket),
    name,
    Flat::Punct('=', _),
    Flat::Literal(literal),
    Flat::Close(_),
    ..,
  ] = tokens
  else {
    return None;
  };
  if !is_word(name, "doc") {
    return None;
  }
  let contents = literal.strip_prefix('"')?.strip_suffix('"')?;
  let mut text = String::with_capacity(contents.len());
  let mut valid = true;
  unescape_str(contents, |_, read| match read {
    Ok(c) => text.push(c),
    Err(_) => valid = false,
  });
  let spelled = valid
    && lexer::doc_text(&text) == *literal
    && !text.contains('\n')
    && !text.starts_with('/')
    && !holds_controls(&text);
  spelled.then_some(text)
}

#[cfg(test)]
mod tests;
