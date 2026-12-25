//! What both sides read, and how they write what they found: one line for each question.

use std::{fmt::Write as _, hash::Hasher, io::Write as _};

/// Splits a text into rough tokens: their borders.
pub fn tokens(text: &str) -> Vec<(usize, usize)> {
  let bytes = text.as_bytes();
  let mut out = Vec::new();
  let mut i = 0;
  while i < bytes.len() {
    let start = i;
    match bytes[i] {
      b' ' | b'\t' | b'\n' | b'\r' | b',' => {
        i += 1;
        continue;
      }
      b'#' => {
        while i < bytes.len() && bytes[i] != b'\n' {
          i += 1;
        }
        continue;
      }
      b'"' if bytes[i..].starts_with(b"\"\"\"") => {
        i += 3;
        while i < bytes.len() && !bytes[i..].starts_with(b"\"\"\"") {
          i += 1;
        }
        i = (i + 3).min(bytes.len());
      }
      b'"' => {
        i += 1;
        while i < bytes.len() && bytes[i] != b'"' && bytes[i] != b'\n' {
          i += if bytes[i] == b'\\' { 2 } else { 1 };
        }
        i = (i + 1).min(bytes.len());
      }
      b'.' if bytes[i..].starts_with(b"...") => i += 3,
      b'.' if bytes[i..].starts_with(b"..") => i += 2,
      b':' if bytes[i..].starts_with(b"::") => i += 2,
      b'=' if bytes[i..].starts_with(b"=>") => i += 2,
      b'<' if bytes[i..].starts_with(b"<<") => i += 2,
      b'\'' => {
        i += 1;
        while i < bytes.len() && bytes[i] != b'\'' && bytes[i] != b'\n' {
          i += if bytes[i] == b'\\' { 2 } else { 1 };
        }
        i = (i + 1).min(bytes.len());
      }
      c if c.is_ascii_alphanumeric() || c == b'_' || c == b'-' => {
        while i < bytes.len()
          && (bytes[i].is_ascii_alphanumeric() || matches!(bytes[i], b'_' | b'-' | b'+' | b'.'))
        {
          i += 1;
        }
      }
      _ => {
        i += 1;
        while i < bytes.len() && !text.is_char_boundary(i) {
          i += 1;
        }
      }
    }
    if text.is_char_boundary(i) && text.is_char_boundary(start) {
      out.push((start, i));
    }
  }
  out
}

pub const PIECES: &[&str] = &[
  "{",
  "}",
  "(",
  ")",
  "[",
  "]",
  ":",
  "=",
  "@",
  "$",
  "&",
  "|",
  "!",
  "...",
  "x",
  "on",
  "1",
  "-1.5",
  "\"s\"",
  "\"\"\"b\"\"\"",
  "true",
  "null",
  "?",
  "01",
  "\"",
  "extend",
  "type",
  "fragment",
  "query",
  "enum",
  "input",
  "union",
  "interface",
  "scalar",
  "schema",
  "directive",
  "implements",
  "FIELD",
  "repeatable",
  "<",
  ">",
  "::",
  "~",
  "..",
  "^",
  "=>",
  "set!",
  "map!{",
  "const",
  "const{",
  "where",
  "mod",
  "use",
  "as",
  "*",
  "'a'",
  "b\"x\"",
  "0x1F",
  "+",
  "-",
  "<<",
  "%",
  "/",
  "~::",
  "a::b",
  "T<U>",
  "- 1",
  ",",
];

/// A text and its neighbours: without a token, with one twice, with another in its place, and cut.
pub fn neighbours(text: &str, most: usize, mut each: impl FnMut(&str)) {
  each(text);
  let tokens = tokens(text);
  let step = tokens.len().div_ceil(most).max(1);
  for (k, &(start, end)) in tokens.iter().enumerate().step_by(step) {
    let mut one = String::with_capacity(text.len() + 16);
    one.push_str(&text[..start]);
    one.push_str(&text[end..]);
    each(&one);
    each(&text[..start]);
    each(&text[..end]);
    one.clear();
    one.push_str(&text[..end]);
    one.push(' ');
    one.push_str(&text[start..]);
    each(&one);
    // Not every piece at every place: a tenth of them, another tenth at each.
    for piece in PIECES.iter().skip(k % 10).step_by(10) {
      one.clear();
      one.push_str(&text[..start]);
      one.push_str(piece);
      one.push(' ');
      one.push_str(&text[end..]);
      each(&one);
      one.clear();
      one.push_str(&text[..start]);
      one.push_str(piece);
      one.push(' ');
      one.push_str(&text[start..]);
      each(&one);
    }
  }
}

pub fn hash(tree: &dyn std::fmt::Debug) -> String {
  /// It leaves out what is no part of a tree: the name of its type, which a `PhantomData` writes,
  /// and what `main`'s block string says of its lines beside its text.
  struct Sink {
    hasher: std::hash::DefaultHasher,
    left_out_to: Option<&'static str>,
    comma: bool,
  }
  impl std::fmt::Write for Sink {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
      if let Some(end) = self.left_out_to {
        if s != end {
          return Ok(());
        }
        self.left_out_to = None;
        if end == ">" {
          return Ok(());
        }
      }
      let comma = std::mem::replace(&mut self.comma, s == ", ");
      if s == "num_escaped_triple_quotes" {
        self.left_out_to = Some(" }");
        return Ok(());
      }
      if comma {
        self.hasher.write(b", ");
      }
      match s {
        "PhantomData<" => self.left_out_to = Some(">"),
        ", " => {}
        _ => self.hasher.write(s.as_bytes()),
      }
      Ok(())
    }
  }
  let mut sink = Sink {
    hasher: std::hash::DefaultHasher::new(),
    left_out_to: None,
    comma: false,
  };
  write!(sink, "{tree:?}").unwrap();
  format!("tree {:016x}", sink.hasher.finish())
}

/// Every question: which production over which text, how, and under which limits.
pub struct Question<'a> {
  pub production: usize,
  pub text: &'a str,
  pub collects: bool,
  pub bytes: bool,
  pub depth: Option<usize>,
  pub items: usize,
}

fn plain(production: usize, text: &str) -> Question<'_> {
  Question {
    production,
    text,
    collects: false,
    bytes: false,
    depth: None,
    items: usize::MAX,
  }
}

pub fn run(names: &[&str], roots: usize, answer: impl Fn(&Question<'_>) -> String) {
  let mut arguments = std::env::args().skip(1);
  let out = arguments.next().expect("a file to write");
  let mut out = std::io::BufWriter::new(std::fs::File::create(out).unwrap());
  let mut files: Vec<String> = arguments.collect();
  files.sort();
  let mut asked = 0usize;
  let mut ask = |q: Question<'_>, file: &str| {
    asked += 1;
    let said = answer(&q);
    writeln!(
      out,
      "{}{}{} d={:?} i={} {file} {:?} => {said}",
      names[q.production],
      if q.collects { " collects" } else { " fatal" },
      if q.bytes { " bytes" } else { "" },
      q.depth,
      q.items as isize,
      q.text,
    )
    .unwrap();
  };
  for file in &files {
    let Ok(text) = std::fs::read_to_string(file) else {
      continue;
    };
    let file = file.rsplit('/').next().unwrap();
    if text.len() > 1500 {
      continue;
    }
    // The document roots over the text and its neighbours.
    neighbours(&text, 24, |text| {
      for production in 0..roots {
        ask(plain(production, text), file);
        ask(
          Question {
            collects: true,
            ..plain(production, text)
          },
          file,
        );
      }
      ask(
        Question {
          bytes: true,
          ..plain(0, text)
        },
        file,
      );
    });
    // Limits: how deep, and how many items.
    for production in 0..roots {
      for limit in 0..5 {
        for collects in [false, true] {
          ask(
            Question {
              collects,
              depth: Some(limit),
              ..plain(production, &text)
            },
            file,
          );
        }
      }
      for items in (0..12).chain([20, 40, 80]) {
        for collects in [false, true] {
          ask(
            Question {
              collects,
              items,
              ..plain(production, &text)
            },
            file,
          );
        }
      }
    }
    // Every production from every place of a small text.
    if text.len() <= 400 {
      for (start, _) in tokens(&text) {
        for production in roots..names.len() {
          ask(plain(production, &text[start..]), file);
          ask(
            Question {
              collects: true,
              ..plain(production, &text[start..])
            },
            file,
          );
        }
      }
    }
  }
  // Every production over every short text of a few pieces.
  for a in PIECES {
    for b in PIECES {
      for c in ["", "}", "x"] {
        let text = format!("{a} {b} {c}");
        for production in 0..names.len() {
          ask(plain(production, &text), "pieces");
          ask(
            Question {
              collects: true,
              ..plain(production, &text)
            },
            "pieces",
          );
        }
      }
    }
  }
  eprintln!("{asked} questions");
}

/// The productions by name, the three document roots first.
#[macro_export]
macro_rules! productions {
  ($with:ident) => {
    $with! {
      Document, TypeSystemDocument, ExecutableDocument;
      Name graphqlx, Path graphqlx, IntValue graphqlx, FloatValue graphqlx, StringValue graphqlx,
      CharValue graphqlx, BooleanValue graphqlx, NullValue graphqlx, EnumValue graphqlx,
      VariableValue graphqlx, InputValue graphqlx, ConstInputValue graphqlx,
      ConstInputValue graphqlx_schema, List graphqlx, ConstList graphqlx, Set graphqlx,
      ConstSet graphqlx, MapEntry graphqlx, ConstMapEntry graphqlx, Map graphqlx, ConstMap graphqlx,
      ObjectField graphqlx, ConstObjectField graphqlx, Object graphqlx, ConstObject graphqlx,
      ConstBlock graphqlx, DefaultInputValue graphqlx, DefaultInputValue graphqlx_schema,
      Argument graphqlx, Arguments graphqlx, ConstArgument graphqlx, ConstArguments graphqlx,
      ConstArgument graphqlx_schema, ConstArguments graphqlx_schema, Directive graphqlx,
      Directives graphqlx, ConstDirective graphqlx, ConstDirectives graphqlx,
      ConstDirective graphqlx_schema, ConstDirectives graphqlx_schema, Type graphqlx,
      DefinitionTypeParam graphqlx, DefinitionTypeGenerics graphqlx, ExtensionTypeParam graphqlx,
      ExtensionTypeGenerics graphqlx, ExecutableDefinitionTypeGenerics graphqlx,
      DefinitionName graphqlx, ExtensionName graphqlx, ExecutableDefinitionName graphqlx,
      TypePath graphqlx, WherePredicate graphqlx, WhereClause graphqlx, SelectionSet graphqlx,
      Selection graphqlx, Field graphqlx, FragmentSpread graphqlx, InlineFragment graphqlx,
      TypeCondition graphqlx, VariableDefinition graphqlx, DescribedVariableDefinition graphqlx,
      VariablesDefinition graphqlx, OperationDefinition graphqlx, FragmentDefinition graphqlx,
      ExecutableDefinition graphqlx, DescribedExecutableDefinition graphqlx,
      UseOrExecutableDefinition graphqlx, UseTree graphqlx, UseDefinition graphqlx,
      ModDefinition graphqlx, ConstDefinition graphqlx, TypeAliasDefinition graphqlx,
      ObjectTypeDefinition graphqlx, InterfaceTypeDefinition graphqlx, UnionTypeDefinition graphqlx,
      UnionMemberTypes graphqlx, EnumTypeDefinition graphqlx, ScalarTypeDefinition graphqlx,
      InputObjectTypeDefinition graphqlx, ImplementInterfaces graphqlx, FieldsDefinition graphqlx,
      FieldDefinition graphqlx, ArgumentsDefinition graphqlx, InputFieldsDefinition graphqlx,
      InputValueDefinition graphqlx, EnumValuesDefinition graphqlx, EnumValueDefinition graphqlx,
      DirectiveDefinition graphqlx, SchemaDefinition graphqlx, RootOperationTypesDefinition graphqlx,
      RootOperationTypeDefinition graphqlx, TypeDefinition graphqlx, TypeExtension graphqlx,
      TypeSystemDefinition graphqlx, DescribedTypeSystemDefinition graphqlx,
      TypeSystemDefinitionOrExtension graphqlx, TypeSystemExtension graphqlx,
      TypeSystemItem graphqlx, DocumentItem graphqlx, DirectiveExtension graphqlx,
      SchemaExtension graphqlx, OperationType plain, Location plain, DirectiveLocations plain
    }
  };
}
