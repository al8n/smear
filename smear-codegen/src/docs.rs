//! Descriptions as rustdoc (design §10.3).
//!
//! A schema description is CommonMark, which rustdoc compiles and lints under `-D warnings`.
//! [`rustdoc`] rewrites a description with a linear, container-aware CommonMark scanner so that:
//!
//! - untagged fences, fences rustdoc would run as doctests (at top level or inside blockquotes and
//!   list items), and indented code blocks become `text` fences;
//! - brackets outside code that do not open an external inline link are escaped (including inline
//!   links whose destination is a bare path with no `/` and no `.`, and reference links);
//! - `<` outside code that would open an HTML tag is escaped, while URI autolinks stay intact;
//! - bare `http://` and `https://` URLs outside code are wrapped in `<…>`.

use std::collections::BTreeMap;

/// Maximum nested unescaped parentheses permitted inside an inline link destination (matches
/// CommonMark's `cmark` reference limit and keeps destination matching linear).
const MAX_DEST_PAREN_DEPTH: usize = 32;

/// Rewrites a GraphQL/GraphQLx description into rustdoc lines under design §10.3's policy.
pub(crate) fn rustdoc(text: &str) -> Vec<String> {
  let lines: Vec<&str> = text.lines().collect();
  let mut out = Vec::with_capacity(lines.len());
  let mut index = 0;
  let mut in_paragraph = false;
  let mut containers: Vec<ContainerLayer> = Vec::new();

  while index < lines.len() {
    let line = lines[index];
    let (matched, existing_end, _, extra_after_existing) =
      strip_existing_containers(line, &containers);
    containers.truncate(matched);

    let (container_end, extra, opened_container) =
      peel_new_containers(line, existing_end, extra_after_existing, &mut containers);
    if opened_container {
      in_paragraph = false;
    }

    let container_prefix = &line[..container_end];
    let rest = &line[container_end..];

    // 1. Fenced code block (at top level or inside any nesting of blockquotes and list items).
    if let Some((lead, ch, len, info)) = parse_opening_fence(rest, extra) {
      let tag = if should_retag_text(info) {
        "text"
      } else {
        info.trim()
      };
      let fence_str: String = core::iter::repeat_n(ch, len).collect();
      let extra_pad = " ".repeat(extra);
      out.push(format!(
        "{container_prefix}{extra_pad}{lead}{fence_str}{tag}"
      ));
      index += 1;
      while index < lines.len() {
        let inner = lines[index];
        let (inner_matched, _, inner_after, inner_extra) =
          strip_existing_containers(inner, &containers);
        if inner_matched < containers.len() {
          // CommonMark closes an open container (and any fence inside it) when its prefix stops.
          break;
        }
        out.push(inner.to_owned());
        index += 1;
        if is_closing_fence(inner_after, inner_extra, ch, len) {
          break;
        }
      }
      in_paragraph = false;
      continue;
    }

    // 2. Blank line (plain or inside active containers when no new list marker was opened).
    if is_blank(rest) && !opened_container {
      out.push(line.to_owned());
      index += 1;
      in_paragraph = false;
      continue;
    }

    // 3. Indented code block (at top level or inside blockquotes/lists, when not continuing a
    //    paragraph).
    if !in_paragraph && strip_four_columns(rest, extra).is_some() {
      let first_prefix = container_prefix;
      let cont_prefix = continuation_prefix(&containers);
      let mut block: Vec<String> = Vec::new();
      let mut trailing_blanks: Vec<&str> = Vec::new();
      let mut first_line = true;
      while index < lines.len() {
        let current = lines[index];
        let (cur_after, cur_extra) = if first_line {
          first_line = false;
          (rest, extra)
        } else {
          let (cur_matched, _, after, ex) = strip_existing_containers(current, &containers);
          if cur_matched < containers.len() {
            break;
          }
          (after, ex)
        };
        if is_blank(cur_after) {
          trailing_blanks.push(current);
          index += 1;
        } else if let Some(stripped) = strip_four_columns(cur_after, cur_extra) {
          for _ in trailing_blanks.drain(..) {
            block.push(String::new());
          }
          block.push(stripped.into_owned());
          index += 1;
        } else {
          break;
        }
      }
      let fence_len = backtick_fence_len(&block);
      let fence: String = core::iter::repeat_n('`', fence_len).collect();
      out.push(format!("{first_prefix}{fence}text"));
      for code_line in block {
        out.push(format!("{cont_prefix}{code_line}"));
      }
      out.push(format!("{cont_prefix}{fence}"));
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

/// One active CommonMark container layer surrounding the current block.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ContainerLayer {
  /// Blockquote marker (`0..=3` spaces, `>`, optional space/tab).
  Blockquote,
  /// List item continuation indentation (`content_col` leading columns).
  List { content_col: usize },
}

/// Builds the continuation prefix for lines inside `containers` (used when re-emitting indented
/// code blocks as fenced `text` blocks).
fn continuation_prefix(containers: &[ContainerLayer]) -> String {
  let mut prefix = String::new();
  for &layer in containers {
    match layer {
      ContainerLayer::Blockquote => prefix.push_str("> "),
      ContainerLayer::List { content_col } => {
        for _ in 0..content_col {
          prefix.push(' ');
        }
      }
    }
  }
  prefix
}

/// Strips as many leading `containers` layers from `line` as it carries. Returns
/// `(matched_layers, byte_end_of_matched, rest, extra_virtual_spaces)`.
fn strip_existing_containers<'a>(
  line: &'a str,
  containers: &[ContainerLayer],
) -> (usize, usize, &'a str, usize) {
  let bytes = line.as_bytes();
  let mut pos = 0usize;
  let mut extra = 0usize;
  let mut matched = 0usize;

  for &layer in containers {
    match layer {
      ContainerLayer::Blockquote => {
        let (lead_cols, lead_bytes) = leading_spaces_up_to(bytes, pos, extra, 3);
        if lead_cols <= 3 && bytes.get(pos + lead_bytes) == Some(&b'>') {
          pos += lead_bytes + 1;
          extra = 0;
          match bytes.get(pos) {
            Some(&b' ') => pos += 1,
            Some(&b'\t') => {
              pos += 1;
              extra = 2;
            }
            _ => {}
          }
          matched += 1;
        } else {
          break;
        }
      }
      ContainerLayer::List { content_col } => {
        if is_blank(&line[pos..]) {
          matched += 1;
          continue;
        }
        if let Some((next_pos, next_extra)) = consume_columns(bytes, pos, extra, content_col) {
          pos = next_pos;
          extra = next_extra;
          matched += 1;
        } else {
          break;
        }
      }
    }
  }

  (matched, pos, &line[pos..], extra)
}

/// Peels any newly opened CommonMark blockquote (`>`) and list item (`- `, `* `, `+ `, `1. `,
/// `1) `) markers starting at `(start_pos, start_extra)` in `line`, pushing them onto `containers`.
fn peel_new_containers(
  line: &str,
  start_pos: usize,
  start_extra: usize,
  containers: &mut Vec<ContainerLayer>,
) -> (usize, usize, bool) {
  let bytes = line.as_bytes();
  let mut pos = start_pos;
  let mut extra = start_extra;
  let mut opened = false;

  loop {
    let (lead_cols, lead_bytes) = leading_spaces_up_to(bytes, pos, extra, 3);
    if lead_cols <= 3 && bytes.get(pos + lead_bytes) == Some(&b'>') {
      pos += lead_bytes + 1;
      extra = 0;
      match bytes.get(pos) {
        Some(&b' ') => pos += 1,
        Some(&b'\t') => {
          pos += 1;
          extra = 2;
        }
        _ => {}
      }
      containers.push(ContainerLayer::Blockquote);
      opened = true;
      continue;
    }

    if lead_cols <= 3
      && let Some((next_pos, next_extra, content_col)) =
        match_list_marker(bytes, pos + lead_bytes, lead_cols)
    {
      pos = next_pos;
      extra = next_extra;
      containers.push(ContainerLayer::List { content_col });
      opened = true;
      continue;
    }

    break;
  }

  (pos, extra, opened)
}

/// Matches a CommonMark list item marker at `marker_start` (preceded by `lead_cols` <= 3 columns)
/// and returns `(next_byte_pos, next_extra_spaces, content_col)`.
fn match_list_marker(
  bytes: &[u8],
  marker_start: usize,
  lead_cols: usize,
) -> Option<(usize, usize, usize)> {
  let first = *bytes.get(marker_start)?;
  let after_marker = if matches!(first, b'-' | b'*' | b'+') {
    marker_start + 1
  } else if first.is_ascii_digit() {
    let digits = bytes[marker_start..]
      .iter()
      .take_while(|&&b| b.is_ascii_digit())
      .count();
    if digits == 0 || digits > 9 {
      return None;
    }
    if !matches!(bytes.get(marker_start + digits), Some(b'.' | b')')) {
      return None;
    }
    marker_start + digits + 1
  } else {
    return None;
  };

  let marker_len = after_marker - marker_start;
  let col_after_marker = lead_cols + marker_len;

  // End of line right after marker (empty list item).
  let Some(&first_after) = bytes.get(after_marker) else {
    return Some((after_marker, 0, col_after_marker + 1));
  };
  if !matches!(first_after, b' ' | b'\t') {
    return None;
  }

  // Count horizontal whitespace columns immediately following the marker.
  let mut p = after_marker;
  let mut ws_cols = 0usize;
  while let Some(&b) = bytes.get(p) {
    match b {
      b' ' => {
        ws_cols += 1;
        p += 1;
      }
      b'\t' => {
        let step = 4 - ((col_after_marker + ws_cols) % 4);
        ws_cols += step;
        p += 1;
      }
      _ => break,
    }
  }

  // CommonMark §5.2: if the rest of the line is blank or indented by >= 5 columns after the marker
  // (an indented code block on the marker line), only 1 space belongs to the marker prefix.
  if p == bytes.len() || ws_cols >= 5 {
    let (next_pos, next_extra) = if first_after == b' ' {
      (after_marker + 1, 0)
    } else {
      let step = 4 - (col_after_marker % 4);
      (after_marker + 1, step.saturating_sub(1))
    };
    Some((next_pos, next_extra, col_after_marker + 1))
  } else {
    Some((p, 0, col_after_marker + ws_cols))
  }
}

/// Counts leading space columns (including `extra` virtual spaces) up to `limit + 1`, stopping
/// before any tab or non-space character.
fn leading_spaces_up_to(bytes: &[u8], pos: usize, extra: usize, limit: usize) -> (usize, usize) {
  let mut cols = extra;
  let mut offset = 0usize;
  while cols <= limit && bytes.get(pos + offset) == Some(&b' ') {
    cols += 1;
    offset += 1;
  }
  (cols, offset)
}

/// Consumes `need` leading indentation columns (space = 1, tab = next multiple of 4) starting from
/// `extra` virtual spaces at `bytes[pos..]`. Returns `(next_pos, leftover_virtual_spaces)`.
fn consume_columns(bytes: &[u8], pos: usize, extra: usize, need: usize) -> Option<(usize, usize)> {
  if extra >= need {
    return Some((pos, extra - need));
  }
  let mut cols = extra;
  let mut p = pos;
  while let Some(&b) = bytes.get(p) {
    match b {
      b' ' => {
        cols += 1;
        p += 1;
      }
      b'\t' => {
        cols += 4 - (cols % 4);
        p += 1;
      }
      _ => break,
    }
    if cols >= need {
      return Some((p, cols - need));
    }
  }
  None
}

/// Whether `line` contains only spaces and tabs.
fn is_blank(line: &str) -> bool {
  line.bytes().all(|b| matches!(b, b' ' | b'\t'))
}

/// Parses a CommonMark opening code fence (`0..=3` leading spaces including `extra`, then `>= 3`
/// backticks or tildes). A backtick fence's info string cannot contain backticks.
fn parse_opening_fence(line: &str, extra: usize) -> Option<(&str, char, usize, &str)> {
  let lead_len = line.bytes().take_while(|&b| b == b' ').count();
  if extra + lead_len > 3 {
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
fn is_closing_fence(line: &str, extra: usize, ch: char, min_len: usize) -> bool {
  let lead_len = line.bytes().take_while(|&b| b == b' ').count();
  if extra + lead_len > 3 {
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

/// Strips 4 columns of leading indentation (including `extra` virtual spaces from a prior tab)
/// from `line`, returning `None` when `line` has fewer than 4 columns of indentation.
fn strip_four_columns(line: &str, extra: usize) -> Option<std::borrow::Cow<'_, str>> {
  let (next_pos, leftover) = consume_columns(line.as_bytes(), 0, extra, 4)?;
  if leftover == 0 {
    Some(std::borrow::Cow::Borrowed(&line[next_pos..]))
  } else {
    let mut owned = String::with_capacity(leftover + line.len() - next_pos);
    for _ in 0..leftover {
      owned.push(' ');
    }
    owned.push_str(&line[next_pos..]);
    Some(std::borrow::Cow::Owned(owned))
  }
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

/// Pre-scans all CommonMark backtick code spans in `bytes` in O(N) time. Returns a map from
/// opening byte index to closing byte index (immediately after the closing backtick run).
fn scan_code_spans(bytes: &[u8]) -> BTreeMap<usize, usize> {
  // Collect every unescaped backtick run grouped by its length.
  let mut runs: Vec<(usize, usize)> = Vec::new();
  let mut by_len: BTreeMap<usize, Vec<usize>> = BTreeMap::new();
  let mut i = 0usize;
  while i < bytes.len() {
    if bytes[i] == b'\\' && i + 1 < bytes.len() && bytes[i + 1].is_ascii_punctuation() {
      i += 2;
      continue;
    }
    if bytes[i] == b'`' {
      let ticks = bytes[i..].iter().take_while(|&&b| b == b'`').count();
      runs.push((i, ticks));
      by_len.entry(ticks).or_default().push(i);
      i += ticks;
    } else {
      i += 1;
    }
  }

  let mut cursors: BTreeMap<usize, usize> = BTreeMap::new();
  let mut spans = BTreeMap::new();
  let mut skip_until = 0usize;
  for (start, ticks) in runs {
    if start < skip_until {
      continue;
    }
    let positions = &by_len[&ticks];
    let cursor = cursors.entry(ticks).or_insert(0);
    while *cursor < positions.len() && positions[*cursor] <= start {
      *cursor += 1;
    }
    if let Some(&close_start) = positions.get(*cursor) {
      let close_end = close_start + ticks;
      spans.insert(start, close_end);
      skip_until = close_end;
    }
  }
  spans
}

/// Pairs valid external inline links `[label](dest)` in `line` iteratively in O(N) time.
///
/// CommonMark forbids links inside links, so once a valid external link closes, every earlier open
/// `[` on the delimiter stack is deactivated (and escaped in the rewrite pass).
fn scan_external_links(
  line: &str,
  code_spans: &BTreeMap<usize, usize>,
) -> BTreeMap<usize, (usize, usize)> {
  let bytes = line.as_bytes();
  // Suffix count of `)` bytes for O(1) early exit on unclosed link destinations.
  let mut suffix_close_parens = vec![0usize; bytes.len() + 1];
  let mut last_dquote = None;
  let mut last_squote = None;
  for idx in (0..bytes.len()).rev() {
    suffix_close_parens[idx] = suffix_close_parens[idx + 1] + usize::from(bytes[idx] == b')');
    if last_dquote.is_none() && bytes[idx] == b'"' {
      last_dquote = Some(idx);
    }
    if last_squote.is_none() && bytes[idx] == b'\'' {
      last_squote = Some(idx);
    }
  }

  let mut open_brackets: Vec<usize> = Vec::new();
  let mut valid_links: BTreeMap<usize, (usize, usize)> = BTreeMap::new();
  let mut i = 0usize;
  while i < bytes.len() {
    if let Some(&close_end) = code_spans.get(&i) {
      i = close_end;
      continue;
    }
    match bytes[i] {
      b'\\' if i + 1 < bytes.len() && bytes[i + 1].is_ascii_punctuation() => {
        i += 2;
      }
      b'[' => {
        open_brackets.push(i);
        i += 1;
      }
      b']' => {
        if let Some(open) = open_brackets.pop()
          && bytes.get(i + 1) == Some(&b'(')
          && let Some(link_end) =
            match_link_dest(line, i + 1, &suffix_close_parens, last_dquote, last_squote)
        {
          valid_links.insert(open, (i, link_end));
          // Links cannot contain links: deactivate every enclosing `[`.
          open_brackets.clear();
          i = link_end;
          continue;
        }
        i += 1;
      }
      _ => i += 1,
    }
  }
  valid_links
}

/// Matches the `(dest …)` part of an inline link starting at `open_paren` (where
/// `line[open_paren] == '('`). Enforces CommonMark's destination + optional title grammar so
/// every byte of `line` is scanned O(1) times across all candidate links, and returns the byte
/// index immediately after the closing `)` iff the destination is external (contains `/` or `.`).
fn match_link_dest(
  line: &str,
  open_paren: usize,
  suffix_close_parens: &[usize],
  last_dquote: Option<usize>,
  last_squote: Option<usize>,
) -> Option<usize> {
  let bytes = line.as_bytes();
  let mut j = open_paren + 1;
  while j < bytes.len() && matches!(bytes[j], b' ' | b'\t') {
    j += 1;
  }
  if j >= bytes.len() || suffix_close_parens[j] == 0 {
    return None;
  }

  // 1. Link destination: either `<…>` or bare non-whitespace with balanced `(` `)`.
  let dest = if bytes[j] == b'<' {
    let dest_start = j + 1;
    j += 1;
    let dest_end = loop {
      if j >= bytes.len() {
        return None;
      }
      match bytes[j] {
        b'\\' if j + 1 < bytes.len() && bytes[j + 1].is_ascii_punctuation() => j += 2,
        b'>' => {
          let end = j;
          j += 1;
          break end;
        }
        b'<' | b'\n' | b'\r' => return None,
        _ => j += 1,
      }
    };
    &line[dest_start..dest_end]
  } else {
    let dest_start = j;
    let mut paren_depth = 0usize;
    while j < bytes.len() {
      if paren_depth + 1 > suffix_close_parens[j] {
        return None;
      }
      match bytes[j] {
        b'\\' if j + 1 < bytes.len() && bytes[j + 1].is_ascii_punctuation() => j += 2,
        b'(' => {
          if paren_depth >= MAX_DEST_PAREN_DEPTH {
            return None;
          }
          paren_depth += 1;
          j += 1;
        }
        b')' => {
          if paren_depth == 0 {
            break;
          }
          paren_depth -= 1;
          j += 1;
        }
        b' ' | b'\t' => {
          if paren_depth == 0 {
            break;
          }
          return None;
        }
        b if b.is_ascii_control() => return None,
        _ => j += 1,
      }
    }
    &line[dest_start..j]
  };

  if !dest.contains('/') && !dest.contains('.') {
    return None;
  }

  // 2. After destination: optional whitespace, optional title, optional whitespace, then `)`.
  let ws_start = j;
  while j < bytes.len() && matches!(bytes[j], b' ' | b'\t') {
    j += 1;
  }
  if j >= bytes.len() {
    return None;
  }
  if bytes[j] == b')' {
    return Some(j + 1);
  }
  if j == ws_start {
    return None;
  }

  // 3. Optional CommonMark title (`"…"`, `'…'`, or `(…)`).
  let close_delim = match bytes[j] {
    b'"' => {
      if last_dquote.is_none_or(|last| last <= j) {
        return None;
      }
      b'"'
    }
    b'\'' => {
      if last_squote.is_none_or(|last| last <= j) {
        return None;
      }
      b'\''
    }
    b'(' => {
      if suffix_close_parens[j] < 2 {
        return None;
      }
      b')'
    }
    _ => return None,
  };
  j += 1;
  let mut closed = false;
  while j < bytes.len() {
    let byte = bytes[j];
    if byte == b'\\' && j + 1 < bytes.len() && bytes[j + 1].is_ascii_punctuation() {
      j += 2;
      continue;
    }
    if byte == close_delim {
      j += 1;
      closed = true;
      break;
    }
    if close_delim == b')' && byte == b'(' {
      return None;
    }
    j += 1;
  }
  if !closed {
    return None;
  }

  // 4. After title: only horizontal whitespace before the closing `)`.
  while j < bytes.len() && matches!(bytes[j], b' ' | b'\t') {
    j += 1;
  }
  if bytes.get(j) == Some(&b')') {
    Some(j + 1)
  } else {
    None
  }
}

/// Rewrites one non-code line iteratively into a single output buffer under design §10.3's inline
/// rules (linear time, constant call depth).
fn rewrite_inline(line: &str) -> String {
  let bytes = line.as_bytes();
  let code_spans = scan_code_spans(bytes);
  let valid_links = scan_external_links(line, &code_spans);

  let mut out = String::with_capacity(line.len());
  let mut pending_link_close: Option<(usize, usize)> = None;
  let mut i = 0usize;

  while i < bytes.len() {
    if let Some(&close_end) = code_spans.get(&i) {
      out.push_str(&line[i..close_end]);
      i = close_end;
      continue;
    }
    if let Some((close_bracket, link_end)) = pending_link_close
      && i == close_bracket
    {
      out.push_str(&line[i..link_end]);
      pending_link_close = None;
      i = link_end;
      continue;
    }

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
      b'[' => {
        if let Some(&(close_bracket, link_end)) = valid_links.get(&i) {
          out.push('[');
          pending_link_close = Some((close_bracket, link_end));
        } else {
          out.push_str("\\[");
        }
        i += 1;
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

/// Matches a CommonMark URI or email autolink `<…>` starting at `start`, stopping at the first
/// `>`, `<`, whitespace, or control character so unmatched `<` never scans quadratically.
fn match_autolink(line: &str, start: usize) -> Option<usize> {
  let bytes = line.as_bytes();
  let mut j = start + 1;
  while j < bytes.len() {
    let byte = bytes[j];
    if byte == b'>' {
      let inner = &line[start + 1..j];
      if inner.is_empty() {
        return None;
      }
      let is_uri = inner.starts_with("http://")
        || inner.starts_with("https://")
        || inner.starts_with("ftp://")
        || inner.starts_with("mailto:");
      let is_email = inner.split_once('@').is_some_and(|(local, domain)| {
        !local.is_empty() && !domain.is_empty() && domain.contains('.') && !domain.contains('@')
      });
      return if is_uri || is_email {
        Some(j + 1)
      } else {
        None
      };
    }
    if byte == b'<' || byte.is_ascii_whitespace() || byte.is_ascii_control() {
      return None;
    }
    j += 1;
  }
  None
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
  let mut opens = 0usize;
  let mut closes = 0usize;
  for byte in rest[prefix_len..].bytes() {
    if byte.is_ascii_whitespace()
      || byte.is_ascii_control()
      || matches!(byte, b'<' | b'>' | b'"' | b'\'' | b'`' | b'[' | b']')
    {
      break;
    }
    if byte == b'(' {
      opens += 1;
    } else if byte == b')' {
      closes += 1;
    }
    end += 1;
  }
  // Trim trailing sentence punctuation and unmatched closing parentheses in O(1) per trimmed byte.
  loop {
    if end <= prefix_len {
      return None;
    }
    let last = rest.as_bytes()[end - 1];
    if matches!(last, b'.' | b',' | b';' | b':' | b'!' | b'?') {
      end -= 1;
      continue;
    }
    if last == b')' && closes > opens {
      closes -= 1;
      end -= 1;
      continue;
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
