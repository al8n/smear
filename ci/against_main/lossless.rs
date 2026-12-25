//! The lossless doors of one dialect over texts, their neighbours, and pieces: the tree of each, and what
//! was told of it. The doors are the same on both sides, and so is this program.

#[allow(dead_code)]
mod questions;

use std::{fmt::Write as _, hash::Hasher as _, io::Write as _};

use questions::{PIECES, neighbours, tokens};
use smear_parser::{
  DIALECT::lossless::{
    Parse, SyntaxNode, parse_document_with_limits, parse_executable_document_with_limits,
    parse_type_system_document_with_limits,
  },
  lexer::limits::LosslessLimits,
};

type Door = fn(&str, LosslessLimits) -> Parse;

const DOORS: [(&str, Door); 3] = [
  ("mixed", parse_document_with_limits),
  ("schema", parse_type_system_document_with_limits),
  ("request", parse_executable_document_with_limits),
];

/// A tree as it is written down: its kinds, and the length of each token.
fn tree(node: &SyntaxNode, out: &mut String) {
  write!(out, "{:?}(", node.kind()).unwrap();
  for (n, child) in node.children_with_tokens().enumerate() {
    if n != 0 {
      out.push(' ');
    }
    match child.as_node() {
      Some(node) => tree(node, out),
      None => {
        let token = child.as_token().unwrap();
        write!(out, "{:?}{}", token.kind(), token.text().len()).unwrap();
      }
    }
  }
  out.push(')');
}

fn answer(text: &str, parse: &Parse) -> String {
  let root = parse.syntax();
  assert_eq!(root.text(), text, "the tree is not the text");
  let mut said = String::new();
  tree(&root, &mut said);
  if text.len() > 120 {
    let mut hasher = std::hash::DefaultHasher::new();
    hasher.write(said.as_bytes());
    said = format!("{:016x}", hasher.finish());
  }
  said.push_str(" |");
  for told in parse.diagnostics() {
    let span = told.span();
    write!(said, " {}..{}", span.start, span.end).unwrap();
    match told.skipped_tokens() {
      Some(tokens) => write!(said, "/{tokens}").unwrap(),
      None => write!(said, "{:?}", told.severity()).unwrap(),
    }
  }
  write!(said, " | {}", parse.refused_errors()).unwrap();
  said
}

fn main() {
  let mut arguments = std::env::args().skip(1);
  let out = arguments.next().expect("a file to write");
  let mut out = std::io::BufWriter::new(std::fs::File::create(out).unwrap());
  let mut files: Vec<String> = arguments.collect();
  files.sort();
  let mut asked = 0usize;
  let mut ask = |door: usize, text: &str, limits: LosslessLimits, how: &str, file: &str| {
    asked += 1;
    let (name, parse) = DOORS[door];
    let said = answer(text, &parse(text, limits));
    writeln!(out, "{name} {how} {file} {text:?} => {said}").unwrap();
  };
  let free = LosslessLimits::new();
  for file in &files {
    let Ok(text) = std::fs::read_to_string(file) else {
      continue;
    };
    let file = file.rsplit('/').next().unwrap();
    if text.len() > 1500 {
      continue;
    }
    let mut n = 0usize;
    neighbours(&text, 24, |text| {
      for door in 0..DOORS.len() {
        ask(door, text, free, "-", file);
      }
      // A limit somewhere in a broken text, at another place in each.
      n += 1;
      let limit = n * 7 % (tokens(text).len() * 2 + 3);
      let how = format!("t={limit}");
      ask(0, text, free.with_max_tokens(limit), &how, file);
    });
    for door in 0..DOORS.len() {
      for limit in 0..40 {
        let how = format!("t={limit}");
        ask(door, &text, free.with_max_tokens(limit), &how, file);
      }
      for limit in 0..6 {
        let limits = LosslessLimits::with_max_nesting_depth(limit);
        ask(door, &text, limits, &format!("d={limit}"), file);
      }
    }
  }
  for a in PIECES {
    for b in PIECES {
      for c in PIECES {
        let text = format!("{a} {b} {c}");
        for door in 0..DOORS.len() {
          ask(door, &text, free, "-", "pieces");
        }
      }
    }
  }
  // Longer ones, drawn by a generator that gives the same on both sides.
  let mut state = 0x9E37_79B9_7F4A_7C15_u64;
  let mut draw = |below: usize| {
    state ^= state << 13;
    state ^= state >> 7;
    state ^= state << 17;
    (state >> 33) as usize % below
  };
  for _ in 0..400_000 {
    let mut text = String::new();
    for _ in 0..4 + draw(14) {
      text.push_str(PIECES[draw(PIECES.len())]);
      text.push_str(["", " ", " ", "\n", ", "][draw(5)]);
    }
    let door = draw(DOORS.len());
    ask(door, &text, free, "-", "drawn");
    let limit = draw(24);
    let how = format!("t={limit}");
    ask(door, &text, free.with_max_tokens(limit), &how, "drawn");
  }
  eprintln!("{asked} questions");
}
