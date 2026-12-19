//! Descriptions as rustdoc (design §10.3).
//!
//! A schema description is CommonMark, which rustdoc compiles and lints under `-D warnings`.
//! [`rustdoc`] rewrites a description with a line-based CommonMark scanner so that:
//!
//! - untagged fences, fences rustdoc would run as doctests, and indented code blocks become `text`
//!   fences;
//! - brackets outside code that do not open an external inline link are escaped (including inline
//!   links whose destination is a bare path with no `/` and no `.`, and reference links);
//! - `<` outside code that would open an HTML tag is escaped, while URI autolinks stay intact;
//! - bare `http://` and `https://` URLs outside code are wrapped in `<…>`.

/// Rewrites a GraphQL/GraphQLx description into rustdoc lines under design §10.3's policy.
pub(crate) fn rustdoc(text: &str) -> Vec<String> {
  let lines: Vec<&str> = text.lines().collect();
  let mut out = Vec::with_capacity(lines.len());
  let mut index = 0;
  let mut in_paragraph = false;

  while index < lines.len() {
    let line = lines[index];

    if let Some((lead, ch, len, info)) = parse_opening_fence(line) {
      let tag = if should_retag_text(info) {
        "text"
      } else {
        info.trim()
      };
      let fence_str: String = core::iter::repeat_n(ch, len).collect();
      out.push(format!("{lead}{fence_str}{tag}"));
      index += 1;
      while index < lines.len() {
        let inner = lines[index];
        out.push(inner.to_owned());
        index += 1;
        if is_closing_fence(inner, ch, len) {
          break;
        }
      }
      in_paragraph = false;
      continue;
    }

    if is_blank(line) {
      out.push(line.to_owned());
      index += 1;
      in_paragraph = false;
      continue;
    }

    if !in_paragraph && strip_four_columns(line).is_some() {
      let mut block: Vec<String> = Vec::new();
      let mut trailing_blanks: Vec<&str> = Vec::new();
      while index < lines.len() {
        let current = lines[index];
        if is_blank(current) {
          trailing_blanks.push(current);
          index += 1;
        } else if let Some(stripped) = strip_four_columns(current) {
          for blank in trailing_blanks.drain(..) {
            block.push(strip_four_columns(blank).unwrap_or("").to_owned());
          }
          block.push(stripped.to_owned());
          index += 1;
        } else {
          break;
        }
      }
      let fence_len = backtick_fence_len(&block);
      let fence: String = core::iter::repeat_n('`', fence_len).collect();
      out.push(format!("{fence}text"));
      out.extend(block);
      out.push(fence);
      for blank in trailing_blanks {
        out.push(blank.to_owned());
      }
      in_paragraph = false;
      continue;
    }

    out.push(rewrite_inline(line));
    in_paragraph = true;
    index += 1;
  }

  out
}

/// Whether `line` contains only spaces and tabs.
fn is_blank(line: &str) -> bool {
  line.bytes().all(|b| matches!(b, b' ' | b'\t'))
}

/// Parses a CommonMark opening code fence (`0..=3` leading spaces, then `>= 3` backticks or
/// tildes). A backtick fence's info string cannot contain backticks.
fn parse_opening_fence(line: &str) -> Option<(&str, char, usize, &str)> {
  let lead_len = line.bytes().take_while(|&b| b == b' ').count();
  if lead_len > 3 {
    return None;
  }
  let rest = &line[lead_len..];
  let first = rest.as_bytes().first().copied()?;
  if first != b'`' && first != b'~' {
    return None;
  }
  let fence_len = rest.bytes().take_while(|&b| b == first).count();
  if fence_len < 3 {
    return None;
  }
  let info = &rest[fence_len..];
  if first == b'`' && info.as_bytes().contains(&b'`') {
    return None;
  }
  Some((&line[..lead_len], first as char, fence_len, info))
}

/// Whether `line` closes a fence opened with `ch` repeated `min_len` times.
fn is_closing_fence(line: &str, ch: char, min_len: usize) -> bool {
  let lead_len = line.bytes().take_while(|&b| b == b' ').count();
  if lead_len > 3 {
    return false;
  }
  let rest = &line[lead_len..];
  let byte = ch as u8;
  let count = rest.bytes().take_while(|&b| b == byte).count();
  count >= min_len && rest[count..].bytes().all(|b| matches!(b, b' ' | b'\t'))
}

/// Whether a fence's info string is untagged or carries a tag rustdoc would compile as a doctest.
fn should_retag_text(info: &str) -> bool {
  let trimmed = info.trim();
  if trimmed.is_empty() {
    return true;
  }
  trimmed
    .split(|ch: char| ch == ',' || ch.is_ascii_whitespace())
    .filter(|token| !token.is_empty())
    .any(is_rustdoc_tag)
}

/// Whether `token` is a rustdoc doctest language or attribute token.
fn is_rustdoc_tag(token: &str) -> bool {
  let lower = token.to_ascii_lowercase();
  matches!(
    lower.as_str(),
    "rust"
      | "ignore"
      | "no_run"
      | "should_panic"
      | "compile_fail"
      | "test_harness"
      | "standalone_crate"
      | "allow_fail"
  ) || lower.starts_with("ignore-")
    || lower
      .strip_prefix("edition")
      .is_some_and(|digits| !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()))
}

/// Strips 4 columns of leading indentation (4 spaces or a tab) from `line`, returning `None` when
/// `line` has fewer than 4 columns of indentation.
fn strip_four_columns(line: &str) -> Option<&str> {
  let mut col = 0;
  for (offset, byte) in line.bytes().enumerate() {
    match byte {
      b' ' => {
        col += 1;
        if col == 4 {
          return Some(&line[offset + 1..]);
        }
      }
      b'\t' => {
        return Some(&line[offset + 1..]);
      }
      _ => return None,
    }
  }
  None
}

/// Minimum backtick fence length (at least 3) that cannot be closed by any line in `block`.
fn backtick_fence_len(block: &[String]) -> usize {
  let mut max_run = 2;
  for line in block {
    let trimmed = line.trim_start_matches(' ');
    let run = trimmed.bytes().take_while(|&b| b == b'`').count();
    if run > max_run {
      max_run = run;
    }
  }
  max_run + 1
}

/// Rewrites one non-code line under design §10.3's inline rules.
fn rewrite_inline(line: &str) -> String {
  let bytes = line.as_bytes();
  let mut out = String::with_capacity(line.len());
  let mut i = 0;

  while i < bytes.len() {
    match bytes[i] {
      b'\\' => {
        if i + 1 < bytes.len() && bytes[i + 1].is_ascii_punctuation() {
          out.push('\\');
          out.push(bytes[i + 1] as char);
          i += 2;
        } else {
          out.push('\\');
          i += 1;
        }
      }
      b'`' => {
        let ticks = bytes[i..].iter().take_while(|&&b| b == b'`').count();
        if let Some(close_end) = find_code_span_close(bytes, i + ticks, ticks) {
          out.push_str(&line[i..close_end]);
          i = close_end;
        } else {
          out.push_str(&line[i..i + ticks]);
          i += ticks;
        }
      }
      b'[' => {
        if let Some((label_end, link_end)) = match_external_inline_link(line, i) {
          out.push('[');
          out.push_str(&rewrite_inline(&line[i + 1..label_end]));
          out.push_str(&line[label_end..link_end]);
          i = link_end;
        } else {
          out.push_str("\\[");
          i += 1;
        }
      }
      b'<' => {
        if let Some(close_end) = match_autolink(line, i) {
          out.push_str(&line[i..close_end]);
          i = close_end;
        } else if opens_html_tag(bytes, i) {
          out.push_str("\\<");
          i += 1;
        } else {
          out.push('<');
          i += 1;
        }
      }
      b'h' if is_url_boundary(bytes, i) => {
        if let Some(url_end) = match_bare_url(line, i) {
          out.push('<');
          out.push_str(&line[i..url_end]);
          out.push('>');
          i = url_end;
        } else {
          out.push('h');
          i += 1;
        }
      }
      _ => {
        let ch = line[i..].chars().next().expect("valid UTF-8 boundary");
        out.push(ch);
        i += ch.len_utf8();
      }
    }
  }

  out
}

/// Finds the byte index immediately after a closing backtick run of exact length `ticks`, starting
/// at `start`.
fn find_code_span_close(bytes: &[u8], start: usize, ticks: usize) -> Option<usize> {
  let mut i = start;
  while i < bytes.len() {
    if bytes[i] == b'`' {
      let run = bytes[i..].iter().take_while(|&&b| b == b'`').count();
      if run == ticks {
        return Some(i + run);
      }
      i += run;
    } else {
      i += 1;
    }
  }
  None
}

/// Matches `[label](dest)` starting at `start` (where `line[start] == '['`) whose destination is
/// NOT a bare path (i.e. contains `/` or `.`). Returns `(index_of_closing_bracket, end_after_paren)`.
fn match_external_inline_link(line: &str, start: usize) -> Option<(usize, usize)> {
  let bytes = line.as_bytes();
  let mut i = start + 1;
  let mut depth = 0usize;
  let label_end = loop {
    if i >= bytes.len() {
      return None;
    }
    match bytes[i] {
      b'\\' if i + 1 < bytes.len() && bytes[i + 1].is_ascii_punctuation() => i += 2,
      b'`' => {
        let ticks = bytes[i..].iter().take_while(|&&b| b == b'`').count();
        if let Some(close_end) = find_code_span_close(bytes, i + ticks, ticks) {
          i = close_end;
        } else {
          i += ticks;
        }
      }
      b'[' => {
        depth += 1;
        i += 1;
      }
      b']' => {
        if depth == 0 {
          break i;
        }
        depth -= 1;
        i += 1;
      }
      _ => i += 1,
    }
  };

  if bytes.get(label_end + 1) != Some(&b'(') {
    return None;
  }

  let mut j = label_end + 2;
  let mut paren_depth = 0usize;
  let mut in_quote: Option<u8> = None;
  let paren_end = loop {
    if j >= bytes.len() {
      return None;
    }
    let byte = bytes[j];
    if let Some(quote) = in_quote {
      if byte == b'\\' && j + 1 < bytes.len() {
        j += 2;
        continue;
      }
      if byte == quote {
        in_quote = None;
      }
      j += 1;
      continue;
    }
    match byte {
      b'\\' if j + 1 < bytes.len() && bytes[j + 1].is_ascii_punctuation() => j += 2,
      b'"' | b'\'' => {
        in_quote = Some(byte);
        j += 1;
      }
      b'(' => {
        paren_depth += 1;
        j += 1;
      }
      b')' => {
        if paren_depth == 0 {
          break j;
        }
        paren_depth -= 1;
        j += 1;
      }
      _ => j += 1,
    }
  };

  let inside = line[label_end + 2..paren_end].trim();
  let dest = if let Some(rest) = inside.strip_prefix('<') {
    rest.split('>').next().unwrap_or("")
  } else {
    inside.split_whitespace().next().unwrap_or("")
  };
  if dest.contains('/') || dest.contains('.') {
    Some((label_end, paren_end + 1))
  } else {
    None
  }
}

/// Matches a CommonMark URI or email autolink `<…>` starting at `start`. Returns the byte index
/// immediately after the closing `>`.
fn match_autolink(line: &str, start: usize) -> Option<usize> {
  let rest = &line[start + 1..];
  let close = rest.find('>')?;
  let inner = &rest[..close];
  if inner.is_empty()
    || inner
      .bytes()
      .any(|b| b.is_ascii_whitespace() || b.is_ascii_control() || b == b'<')
  {
    return None;
  }
  let is_uri = inner.starts_with("http://")
    || inner.starts_with("https://")
    || inner.starts_with("ftp://")
    || inner.starts_with("mailto:");
  let is_email = inner.split_once('@').is_some_and(|(local, domain)| {
    !local.is_empty() && !domain.is_empty() && domain.contains('.') && !domain.contains('@')
  });
  if is_uri || is_email {
    Some(start + 1 + close + 1)
  } else {
    None
  }
}

/// Whether `<` at `index` would open an HTML tag, comment, or processing instruction under rustdoc.
fn opens_html_tag(bytes: &[u8], index: usize) -> bool {
  bytes
    .get(index + 1)
    .is_some_and(|&b| b.is_ascii_alphabetic() || matches!(b, b'/' | b'!' | b'?'))
}

/// Whether `index` is not immediately preceded by an ASCII alphanumeric character.
fn is_url_boundary(bytes: &[u8], index: usize) -> bool {
  index == 0 || !bytes[index - 1].is_ascii_alphanumeric()
}

/// Matches a bare `http://` or `https://` URL starting at `start`. Returns its end byte index.
fn match_bare_url(line: &str, start: usize) -> Option<usize> {
  let rest = &line[start..];
  let prefix_len = if rest.starts_with("https://") {
    "https://".len()
  } else if rest.starts_with("http://") {
    "http://".len()
  } else {
    return None;
  };
  let mut end = prefix_len;
  for byte in rest[prefix_len..].bytes() {
    if byte.is_ascii_whitespace()
      || byte.is_ascii_control()
      || matches!(byte, b'<' | b'>' | b'"' | b'\'' | b'`' | b'[' | b']')
    {
      break;
    }
    end += 1;
  }
  // Trim trailing sentence punctuation and unmatched closing parentheses.
  loop {
    let slice = &rest[..end];
    if slice.len() <= prefix_len {
      return None;
    }
    let last = slice.as_bytes()[slice.len() - 1];
    if matches!(last, b'.' | b',' | b';' | b':' | b'!' | b'?') {
      end -= 1;
      continue;
    }
    if last == b')' {
      let opens = slice.bytes().filter(|&b| b == b'(').count();
      let closes = slice.bytes().filter(|&b| b == b')').count();
      if closes > opens {
        end -= 1;
        continue;
      }
    }
    break;
  }
  if end <= prefix_len {
    return None;
  }
  Some(start + end)
}

#[cfg(test)]
mod tests;
