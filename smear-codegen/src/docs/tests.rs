use smear_compiler::graphqlx::{Layout, Limits, Options, Package, SourceFile, Tier, schema};

use super::{inline_code_span, rustdoc};
use crate::{Base, CodegenOptions, build::Schema};

#[test]
fn an_untagged_fence_is_tagged_text() {
  let input = "Example:\n\n```\nlet x = 1;\n```\n";
  assert_eq!(
    rustdoc(input),
    ["Example:", "", "```text", "let x = 1;", "```"]
  );
}

#[test]
fn an_indented_block_becomes_a_text_fence() {
  let input = "Intro:\n\n    let x = [a];\n    <b> https://x.y\n\nAfter.\n";
  assert_eq!(
    rustdoc(input),
    [
      "Intro:",
      "",
      "```text",
      "let x = [a];",
      "<b> https://x.y",
      "```",
      "",
      "After.",
    ]
  );

  // Indented lines immediately inside a paragraph are paragraph continuations, not a code block.
  let continuation = "A paragraph\n    with [high] indented.";
  assert_eq!(
    rustdoc(continuation),
    ["A paragraph", "    with \\[high] indented."]
  );
}

#[test]
fn a_fence_rustdoc_would_test_is_retagged_text() {
  for tag in [
    "rust",
    "ignore",
    "no_run",
    "should_panic",
    "compile_fail",
    "edition2021",
    "rust,ignore",
    "edition2024,no_run",
    "ignore-windows",
  ] {
    let input = format!("```{tag}\nfn main() {{}}\n```");
    assert_eq!(
      rustdoc(&input),
      ["```text", "fn main() {}", "```"],
      "tag `{tag}` should be retagged `text`"
    );
  }

  let json = "```json\n{\"a\": [1]}\n```";
  assert_eq!(rustdoc(json), ["```json", "{\"a\": [1]}", "```"]);
}

#[test]
fn a_bracket_that_opens_no_link_is_escaped() {
  assert_eq!(rustdoc("Priority [high]."), ["Priority \\[high]."]);
  assert_eq!(
    rustdoc("See [a](https://x.y) for details."),
    ["See [a](https://x.y) for details."]
  );
  assert_eq!(
    rustdoc("See [the user](User)."),
    ["See \\[the user](User)."]
  );
  assert_eq!(
    rustdoc("See [text][ref].\n\n[ref]: https://x.y"),
    ["See \\[text]\\[ref].", "", "\\[ref]: <https://x.y>"]
  );
}

#[test]
fn an_opening_angle_is_escaped_and_a_bare_url_is_wrapped() {
  assert_eq!(rustdoc("a <b> c"), ["a \\<b> c"]);
  assert_eq!(rustdoc("a </b> c"), ["a \\</b> c"]);
  assert_eq!(rustdoc("a < b and c <= d"), ["a < b and c <= d"]);
  assert_eq!(rustdoc("https://x.y/z"), ["<https://x.y/z>"]);
  assert_eq!(rustdoc("See (https://x.y/z)."), ["See (<https://x.y/z>)."]);
  assert_eq!(
    rustdoc("Already <https://x.y> here."),
    ["Already <https://x.y> here."]
  );
}

#[test]
fn code_spans_and_fences_are_left_as_written() {
  assert_eq!(
    rustdoc("Inline `[high] <b> https://x.y` and `` `Vec<T>` `` stay."),
    ["Inline `[high] <b> https://x.y` and `` `Vec<T>` `` stay."]
  );
  let fenced = "```json\n[high] <b> https://x.y\n```";
  assert_eq!(
    rustdoc(fenced),
    ["```json", "[high] <b> https://x.y", "```"]
  );
}

#[test]
fn tilde_fences_and_longer_fences_close_as_commonmark_says() {
  let tilde = "~~~rust\n```\nnot closed by backticks\n~~~\n[outside]";
  assert_eq!(
    rustdoc(tilde),
    [
      "~~~text",
      "```",
      "not closed by backticks",
      "~~~",
      "\\[outside]",
    ]
  );

  let longer = "````\n```\nstill inside [a] <b>\n````\n[after]";
  assert_eq!(
    rustdoc(longer),
    [
      "````text",
      "```",
      "still inside [a] <b>",
      "````",
      "\\[after]",
    ]
  );
}

#[test]
fn quoted_and_list_contained_fences_are_retagged_text() {
  let quoted = "> ```rust\n> this is not valid rust\n> ```\n> [after]";
  assert_eq!(
    rustdoc(quoted),
    [
      "> ```text",
      "> this is not valid rust",
      "> ```",
      "> \\[after]",
    ]
  );

  // When the blockquote prefix stops without a closing fence, CommonMark closes the fence too.
  let unclosed_quote = "> ```rust\n> not valid rust\nOutside [link].";
  assert_eq!(
    rustdoc(unclosed_quote),
    ["> ```text", "> not valid rust", "Outside \\[link]."]
  );

  // List-contained fences (on marker line and on indented continuation line).
  let bullet = "- ```rust\n  not valid rust\n  ```\n- [item]";
  assert_eq!(
    rustdoc(bullet),
    ["- ```text", "  not valid rust", "  ```", "- \\[item]"]
  );

  let ordered = "100. Intro\n\n     ```rust\n     not valid rust\n     ```\n\nAfter [x].";
  assert_eq!(
    rustdoc(ordered),
    [
      "100. Intro",
      "",
      "     ```text",
      "     not valid rust",
      "     ```",
      "",
      "After \\[x].",
    ]
  );

  // Indented code block inside a blockquote becomes a quoted text fence.
  let quoted_indented = ">     fn not_valid(\n>     let [x] = 1;";
  assert_eq!(
    rustdoc(quoted_indented),
    ["> ```text", "> fn not_valid(", "> let [x] = 1;", "> ```"]
  );

  // Blockquote nested inside a list item.
  let quote_in_list = "- > ```rust\n  > not valid rust\n  > ```\n- [after]";
  assert_eq!(
    rustdoc(quote_in_list),
    [
      "- > ```text",
      "  > not valid rust",
      "  > ```",
      "- \\[after]",
    ]
  );

  // Indented code block inside a list item (continuation and directly on the marker line).
  let list_indented = "- Intro\n\n      fn not_valid(\n      let [x] = 1;\n\n  [after]";
  assert_eq!(
    rustdoc(list_indented),
    [
      "- Intro",
      "",
      "  ```text",
      "  fn not_valid(",
      "  let [x] = 1;",
      "  ```",
      "",
      "  \\[after]",
    ]
  );

  let list_marker_indented = "-     fn not_valid(\n      let [x] = 1;";
  assert_eq!(
    rustdoc(list_marker_indented),
    ["- ```text", "  fn not_valid(", "  let [x] = 1;", "  ```"]
  );
}

#[test]
fn deeply_nested_and_unmatched_brackets_rewrite_iteratively_in_linear_time() {
  const N: usize = 10_000;
  let mut nested = String::with_capacity(N * 7 + 1);
  for _ in 0..N {
    nested.push('[');
  }
  nested.push('a');
  for _ in 0..N {
    nested.push_str("](x.y)");
  }

  let out = std::thread::Builder::new()
    .name(String::from("docs-nested-labels"))
    .stack_size(256 * 1024)
    .spawn(move || rustdoc(&nested))
    .expect("spawn 256 KiB thread")
    .join()
    .expect("rewrote 10,000 nested brackets iteratively without stack overflow");

  assert_eq!(out.len(), 1);
  let line = &out[0];
  let mut expected_prefix = String::with_capacity((N - 1) * 2 + 8);
  for _ in 0..(N - 1) {
    expected_prefix.push_str("\\[");
  }
  expected_prefix.push_str("[a](x.y)");
  assert!(line.starts_with(&expected_prefix));

  // Unmatched openers, backticks, angle brackets, and unclosed link destinations stay linear.
  let unmatched_brackets = "[".repeat(N);
  assert_eq!(rustdoc(&unmatched_brackets)[0], "\\[".repeat(N));

  let unmatched_angles = "<a".repeat(N);
  assert_eq!(rustdoc(&unmatched_angles)[0], "\\<a".repeat(N));

  let unmatched_dest = format!("{}a{}", "[".repeat(1_000), "](".repeat(1_000));
  let dest_out = rustdoc(&unmatched_dest);
  assert_eq!(dest_out.len(), 1);
  assert!(dest_out[0].starts_with("\\["));

  let repeated_bad_dest = format!("{})", "[a](x ".repeat(5_000));
  let bad_dest_out = rustdoc(&repeated_bad_dest);
  assert_eq!(bad_dest_out.len(), 1);
  assert!(bad_dest_out[0].starts_with("\\[a](x "));

  let trailing_parens_url = format!("https://example.com/{}", ")".repeat(10_000));
  let url_out = rustdoc(&trailing_parens_url);
  assert_eq!(url_out.len(), 1);
  assert!(url_out[0].starts_with("<https://example.com/>"));
}

#[test]
fn heading_followed_by_indented_code_and_entity_decoded_fence_tags_are_retagged() {
  // Indented code immediately after a heading is a code block, not a paragraph continuation.
  assert_eq!(
    rustdoc("# Heading\n    fn not_valid() {"),
    ["# Heading", "```text", "fn not_valid() {", "```"]
  );
  // Thematic breaks and setext headings also end paragraphs.
  assert_eq!(
    rustdoc("---\n    let x = ;"),
    ["---", "```text", "let x = ;", "```"]
  );
  // Entity-encoded and backslash-escaped fence tags decode to `rust` under CommonMark/rustdoc.
  for tag in [
    "r&#117;st",
    "&#x72;ust",
    "rust\\,no_run",
    "\\{.rust\\}",
    "{.rust}",
  ] {
    let input = format!("```{tag}\nfn not_valid() {{\n```");
    assert_eq!(
      rustdoc(&input),
      ["```text", "fn not_valid() {", "```"],
      "encoded tag `{tag}` must be retagged `text`"
    );
  }
}

#[test]
fn nested_brackets_inside_external_link_labels_escape_both_sides() {
  assert_eq!(
    rustdoc("[see [high risk]](https://example.org)"),
    ["[see \\[high risk\\]](https://example.org)"]
  );
  assert_eq!(
    rustdoc("[see [a] and [b]](https://example.org)"),
    ["[see \\[a\\] and \\[b\\]](https://example.org)"]
  );
  // Already-escaped brackets stay single-escaped.
  assert_eq!(
    rustdoc("[see \\[ok\\]](https://example.org)"),
    ["[see \\[ok\\]](https://example.org)"]
  );
}

#[test]
fn nested_lists_with_blank_lines_do_not_amplify_whitespace() {
  const N: usize = 500;
  let mut input = String::new();
  for _ in 0..N {
    input.push_str("- ");
  }
  input.push_str("    fn first(\n");
  for _ in 0..N {
    input.push('\n');
  }
  for _ in 0..(2 * N + 4) {
    input.push(' ');
  }
  input.push_str("fn second(");

  let out = rustdoc(&input);
  let total_bytes: usize = out.iter().map(|line| line.len() + 1).sum();
  assert!(
    total_bytes <= input.len() * 4,
    "expected linear output size, got {total_bytes} bytes for {} byte input",
    input.len()
  );
  assert!(out[0].ends_with("```text"), "{}", out[0]);
  assert!(out.last().is_some_and(|line| line.ends_with("```")));
}

#[test]
fn inline_code_span_neutralizes_newlines_and_backticks() {
  assert_eq!(inline_code_span("10"), "`10`");
  assert_eq!(inline_code_span("`a`"), "`` `a` ``");
  let multiline = "\"\"\"\n```rust\ncompile_error!(\"boom\");\n```\n\"\"\"";
  let encoded = inline_code_span(multiline);
  assert!(!encoded.contains('\n'), "{encoded}");
  assert!(!encoded.contains('\r'), "{encoded}");
  assert!(
    encoded.starts_with("````") && encoded.ends_with("````"),
    "{encoded}"
  );
}

#[test]
fn an_item_says_where_it_is_defined() {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "\"A root type.\"\ntype Described { a: Int }\ntype Bare { a: Int }\n",
    )])
    .with_dependencies(["geo"]);
  let geo: Package<&str> =
    Package::new("geo", Layout::Flat, Tier::Std).with_files([SourceFile::new(
      "schema.graphqlx",
      "\"A point.\"\ntype Point { x: Int }\ntype Line { y: Int }\n",
    )]);
  let generator =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let schema = Schema::new(&generator, &root, core::slice::from_ref(&geo));
  let output = schema.generate(&schema.analyze(&Limits::new(), &Options::new()));
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));

  let file = syn::parse_file(file).expect("the file parses");
  let structs: Vec<&syn::ItemStruct> = file
    .items
    .iter()
    .filter_map(|item| match item {
      syn::Item::Mod(module) => module.content.as_ref(),
      _ => None,
    })
    .flat_map(|(_, items)| items)
    .filter_map(|item| match item {
      syn::Item::Struct(item) => Some(item),
      _ => None,
    })
    .collect();
  let docs = |name: &str| -> Vec<String> {
    let item = structs
      .iter()
      .find(|item| item.ident == name)
      .unwrap_or_else(|| panic!("no struct `{name}`"));
    item
      .attrs
      .iter()
      .filter_map(|attr| match &attr.meta {
        syn::Meta::NameValue(pair) if pair.path.is_ident("doc") => match &pair.value {
          syn::Expr::Lit(syn::ExprLit {
            lit: syn::Lit::Str(text),
            ..
          }) => Some(text.value().trim().to_owned()),
          _ => None,
        },
        _ => None,
      })
      .collect()
  };
  assert_eq!(
    docs("Described"),
    ["A root type.", "", "Defined at `schema.graphqlx:2:6`."]
  );
  assert_eq!(docs("Bare"), ["Defined at `schema.graphqlx:3:6`."]);
  assert_eq!(
    docs("Point"),
    [
      "A point.",
      "",
      "Defined at `schema.graphqlx:2:6` in package `geo`."
    ]
  );
  assert_eq!(
    docs("Line"),
    ["Defined at `schema.graphqlx:3:6` in package `geo`."]
  );
}
