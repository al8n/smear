use super::rustdoc;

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
