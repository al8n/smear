#![cfg(all(
  any(feature = "std", feature = "alloc"),
  feature = "graphqlx",
  feature = "parser"
))]

//! Recovery in GraphQLx's parser layers: what stands beside a broken item is kept, where it stands.
//!
//! The syntactic layer is fail-fast and answers no document for a broken text. The lossless layer
//! recovers, and these tests hold it to where the recovery puts what it keeps: an item of a module
//! stays an item of that module, a definition after a module stays outside it, and one broken item
//! costs that item alone.
//!
//! Every text the lossless tests read is also held to round-trip. Nothing here asserts what a
//! layer lends its sink, which `layers_handover_graphqlx.rs` holds, but the codes of a string its
//! line ends, which tell the lexer's error from the parser's: where a test counts what a mistake
//! costs, it counts the error diagnostics of the tree.

use smear::parser::graphqlx::Syntactic;

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[path = "support/braces.rs"]
mod braces;

/// A type whose field has no type, and a scalar after it.
const MISSING_FIELD_TYPE: &str = "type T { f: } scalar S";

#[test]
fn the_syntactic_layer_answers_no_document_for_a_broken_text() {
  assert!(
    Syntactic::new()
      .type_system_document(MISSING_FIELD_TYPE, &mut ())
      .is_err(),
    "the syntactic layer stops at the first syntax error"
  );
}

#[cfg(all(feature = "rowan_0_17", feature = "std"))]
mod lossless {
  use core::ops::Range;

  use smear::{
    diagnostic::Diagnose,
    lexer::limits::LosslessLimits,
    parser::graphqlx::{
      Lossless, Recovery, Syntactic,
      ast::{TypeSystemDocument, TypeSystemItem},
      error::GraphqlxError,
      kinds::SyntaxKind as K,
      lossless::{
        GraphqlxLosslessErrorValue, Parse, SyntaxNode, parse_document, parse_document_with_limits,
        parse_executable_document, parse_type_system_document,
        parse_type_system_document_with_limits,
      },
    },
  };
  use tokora::emitter::Severity;

  use super::MISSING_FIELD_TYPE;

  /// What the lossless layer answered for one text.
  struct Read<'a> {
    tree: SyntaxNode,
    document: TypeSystemDocument<&'a str>,
    recovery: Recovery,
    errors: bool,
    /// How many error diagnostics the tree holds.
    reports: usize,
  }

  /// `text` through the lossless layer at its default limits.
  fn read(text: &str) -> Read<'_> {
    read_with(&Lossless::new(), text)
  }

  /// `text` through `layer`, held to round-trip.
  fn read_with<'a>(layer: &Lossless, text: &'a str) -> Read<'a> {
    let parsed = layer
      .type_system_document(text, &mut ())
      .expect("short enough for a tree");
    let tree: SyntaxNode = parsed.tree().syntax();
    assert_eq!(tree.text().to_string(), text, "the tree spells its text");
    Read {
      tree,
      document: parsed.document().clone(),
      recovery: parsed.recovery(),
      errors: parsed.tree().has_errors(),
      reports: parsed
        .tree()
        .diagnostics()
        .iter()
        .filter(|diagnostic| diagnostic.severity() == Severity::Error)
        .count(),
    }
  }

  /// The document's own node.
  fn top(tree: &SyntaxNode) -> SyntaxNode {
    tree
      .children()
      .find(|node: &SyntaxNode| node.kind() == K::TypeSystemDocument)
      .expect("the document's node")
  }

  /// The first module, anywhere in `tree`, whose text opens with `opens`.
  fn module(tree: &SyntaxNode, opens: &str) -> SyntaxNode {
    tree
      .descendants()
      .find(|node: &SyntaxNode| {
        node.kind() == K::ModDefinition && node.text().to_string().starts_with(opens)
      })
      .unwrap_or_else(|| panic!("no module opens with `{opens}`"))
  }

  /// The scalars that are direct children of `node`, each as it is written.
  fn scalars(node: &SyntaxNode) -> Vec<String> {
    node
      .children()
      .filter(|child: &SyntaxNode| child.kind() == K::ScalarTypeDefinition)
      .map(|child: SyntaxNode| child.text().to_string().trim().to_string())
      .collect()
  }

  /// The kinds of the nodes that are direct children of `node`.
  fn kinds(node: &SyntaxNode) -> Vec<K> {
    node
      .children()
      .map(|child: SyntaxNode| child.kind())
      .collect()
  }

  /// Whether a `}` is a direct child of `node`.
  ///
  /// Of a module, that is the module's own closer in every text this file asks it of, and it is
  /// not in general: being a direct child is no proof that a brace is the module's own, and
  /// `support/braces.rs` says why and tells the braces by count. An item that fails leaves the
  /// tokens it took to the module, its `{` among them, but no production of an item fails after
  /// taking a `}` of its own unless a refusal stops a `use` tree after its group, and none of these
  /// texts has one.
  fn holds_a_closing_brace(node: &SyntaxNode) -> bool {
    node
      .children_with_tokens()
      .any(|element| element.kind() == K::RBrace)
  }

  /// The items of the module `item` is.
  fn items<'d, 'a>(item: &'d TypeSystemItem<&'a str>) -> &'d [TypeSystemItem<&'a str>] {
    match item {
      TypeSystemItem::Mod(module) => module.items(),
      _ => panic!("the item is no module"),
    }
  }

  // ── The review's regression, and the other routes to it ────────────────────────────────────

  #[test]
  fn a_broken_item_leaves_the_modules_other_items_in_the_module() {
    let answer = read("mod m { scalar X type T { f } }");
    assert!(answer.errors);

    let document = top(&answer.tree);
    assert_eq!(kinds(&document), [K::ModDefinition]);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar X"]);
    assert!(scalars(&document).is_empty(), "X is declared at the top");

    let definitions = answer.document.definitions();
    assert_eq!(definitions.len(), 1);
    let inside = items(&definitions[0]);
    assert_eq!(inside.len(), 1);
    assert!(matches!(inside[0], TypeSystemItem::Definition(_)));
    assert_eq!(answer.recovery.projected(), 2);
    assert!(!answer.recovery.is_complete());
  }

  #[test]
  fn junk_with_braces_does_not_close_the_module() {
    for text in [
      "mod m { query Q { f } scalar X }",
      "mod m { tpye T { f: Int } scalar X }",
    ] {
      let answer = read(text);
      assert!(answer.errors, "{text}");
      assert_eq!(kinds(&top(&answer.tree)), [K::ModDefinition], "{text}");
      assert_eq!(
        scalars(&module(&answer.tree, "mod m")),
        ["scalar X"],
        "{text}"
      );
      assert_eq!(answer.recovery, Recovery::new(2, 1), "{text}");
    }
  }

  #[test]
  fn a_refusal_inside_a_module_keeps_the_module_around_what_it_completed() {
    for (what, limits, text) in [
      (
        "the nesting ceiling",
        LosslessLimits::with_max_nesting_depth(4),
        "mod m { scalar A type T { f: [[[[[[Int]]]]]] } scalar Z }",
      ),
      (
        "the token budget",
        LosslessLimits::default().with_max_tokens(16),
        "mod m { scalar A scalar B scalar C scalar D scalar Z }",
      ),
    ] {
      let answer = read_with(&Lossless::with_limits(limits), text);
      assert!(answer.errors, "{what}");

      let inside = scalars(&module(&answer.tree, "mod m"));
      assert_eq!(
        inside.first().map(String::as_str),
        Some("scalar A"),
        "{what}: the item completed before the refusal is in the module"
      );
      let everywhere = answer
        .tree
        .descendants()
        .filter(|node: &SyntaxNode| node.kind() == K::ScalarTypeDefinition)
        .count();
      assert_eq!(
        inside.len(),
        everywhere,
        "{what}: an item stands outside the module"
      );
      assert!(
        !inside.iter().any(|scalar: &String| scalar == "scalar Z"),
        "{what}: the document went on past the refusal"
      );
      // The module never closes, and nothing but what the refusal left unread follows it.
      let held =
        super::braces::faithful(&answer.tree).unwrap_or_else(|why| panic!("{what}: {why}"));
      assert_eq!(held.read, 1, "{what}");
    }
  }

  /// A refusal that ends the document while the lexer reads on. Both cases above stop the lexer,
  /// after which nothing could be read whatever a body did, so neither tells a body that returns
  /// a refusal from one that catches it. Here the parse's own nesting ceiling refuses, under
  /// three bodies whose junk keeps the lexer's tally low.
  ///
  /// The ceiling and the counts, from `depth::descend` and the limits:
  ///
  /// - `with_max_nesting_depth(3)` gives the parse `parse_ceiling()`, 3, which is below
  ///   `HARD_MAX`, and every body takes one frame through `descend` before it reads its `{`.
  ///   Nothing else in this text descends, so the bodies of `a`, `b` and `c` are the three
  ///   frames, and `d`'s, the fourth, is refused before its `{` is read.
  /// - The lexer's tally is blind to which closer answers which opener, and each `)` undoes the
  ///   `{` in front of it: the tally reads 1 after each body's `{` and 0 after each `)`, never
  ///   more than 1, so the lexer's own ceiling of 3 never trips.
  /// - Each `)` is junk between two items, one report each, and `descend` reports the refusal:
  ///   four. The refusal ends the document, so no body on the way out reports anything, and
  ///   nothing after it is read: `D`, inside the refused body, and `C`, `B` and `Z` after it.
  ///
  /// A body that caught the refusal as an ordinary failure would skip to its next item and read
  /// on: it would parse `C`, `B` and `Z`.
  #[test]
  fn a_refusal_with_the_lexer_still_reading_ends_the_document_inside_the_modules() {
    let limits = LosslessLimits::with_max_nesting_depth(3);
    assert_eq!(limits.parse_ceiling(), 3);
    let text = "mod a { ) mod b { ) mod c { ) mod d { scalar D } } scalar C } scalar B } scalar Z";
    let answer = read_with(&Lossless::with_limits(limits), text);
    assert!(answer.errors);
    // Each module keeps its node inside the one it was written in, and only `d`'s body, the one
    // past the ceiling, was not entered.
    for (name, depth) in [("mod a", 1), ("mod b", 2), ("mod c", 3), ("mod d", 4)] {
      let m = module(&answer.tree, name);
      assert_eq!(
        m.ancestors()
          .filter(|node: &SyntaxNode| node.kind() == K::ModDefinition)
          .count(),
        depth,
        "{name}: not inside the modules around it"
      );
      assert_eq!(
        m.children_with_tokens()
          .any(|element| element.kind() == K::LBrace),
        name != "mod d",
        "{name}: a body entered past the ceiling, or not entered under it"
      );
    }
    assert!(
      !answer
        .tree
        .descendants()
        .any(|node: SyntaxNode| node.kind() == K::ScalarTypeDefinition),
      "an item after the refusal was read"
    );
    assert_eq!(
      answer.reports, 4,
      "one report for each `)` and one for the refusal"
    );
    // Three modules that never close, one inside the other, and the refused one inside them, with
    // nothing but what the refusal left unread after them.
    let held = super::braces::faithful(&answer.tree).unwrap_or_else(|why| panic!("{why}"));
    assert_eq!(held.read, 4);
  }

  // ── The reverse direction ──────────────────────────────────────────────────────────────────

  #[test]
  fn a_closer_after_a_description_still_closes_the_module() {
    let answer = read("mod m { \"doc\" } scalar Y");
    assert!(answer.errors);
    let m = module(&answer.tree, "mod m");
    assert!(scalars(&m).is_empty());
    assert!(holds_a_closing_brace(&m), "the module lost its `}}`");
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Y"]);
    assert_eq!(answer.document.definitions().len(), 2);
    assert!(items(&answer.document.definitions()[0]).is_empty());
  }

  #[test]
  fn a_closer_after_extend_still_closes_the_module() {
    let answer = read("mod m { extend } scalar Y");
    assert!(answer.errors);
    let m = module(&answer.tree, "mod m");
    assert!(scalars(&m).is_empty());
    assert!(holds_a_closing_brace(&m), "the module lost its `}}`");
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Y"]);
    assert_eq!(answer.document.definitions().len(), 2);
    assert!(items(&answer.document.definitions()[0]).is_empty());
  }

  /// `text` through the two roots a module is an entry of, the mixed root and the type-system
  /// root, as each root's name, its tree and where its parse reported an error, each tree held to
  /// round-trip. Through the doors rather than the layer, which reads the type-system root alone.
  fn at_both_roots(text: &str) -> [(&'static str, SyntaxNode, Vec<Range<usize>>); 2] {
    [
      ("mixed", parse_document(text)),
      ("type-system", parse_type_system_document(text)),
    ]
    .map(|(root, parse): (&'static str, Parse)| {
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(
        tree.text().to_string(),
        text,
        "{root}: the tree spells its text"
      );
      let errors: Vec<Range<usize>> = parse
        .diagnostics()
        .iter()
        .filter(|diagnostic| diagnostic.severity() == Severity::Error)
        .map(|diagnostic| diagnostic.span())
        .collect();
      (root, tree, errors)
    })
  }

  /// With no brace open no block stands around the item, so a closer after its description or
  /// its `extend` closes nothing the item stands in: the dispatcher takes it, with its one report.
  /// A dispatcher that left it would have the root's loop report the same token a second time.
  #[test]
  fn a_closer_after_a_description_or_extend_at_a_root_is_one_report() {
    for opener in ["\"d\"", "extend"] {
      for closer in ["}", ")", "]", ">"] {
        let text = format!("{opener} {closer}");
        let reported: Range<usize> = text.len() - closer.len()..text.len();
        for (root, _, errors) in at_both_roots(&text) {
          assert_eq!(
            errors,
            core::slice::from_ref(&reported),
            "{text} at the {root} root"
          );
        }
      }
    }
  }

  /// Inside a module a brace is open, so a `}` after a description or an `extend` is left to the
  /// body: one report, and the `}` is the module's own. A dispatcher that took it would cost no
  /// second report, since a body whose brace an item consumed is over, but the module would hold
  /// no `}` of its own.
  #[test]
  fn a_modules_brace_after_a_description_or_extend_is_one_report_and_its_closer() {
    for text in ["mod m { \"d\" }", "mod m { extend }"] {
      let reported: Range<usize> = text.len() - 1..text.len();
      for (root, tree, errors) in at_both_roots(text) {
        assert_eq!(
          errors,
          core::slice::from_ref(&reported),
          "{text} at the {root} root"
        );
        assert!(
          holds_a_closing_brace(&module(&tree, "mod m")),
          "{text} at the {root} root: the module lost its `}}`"
        );
      }
    }
  }

  /// A `)`, `]` or `>` closes no block an item stands in, even inside a module: after a
  /// description or an `extend` the dispatcher takes it with one report, and the item after it
  /// stays in the module. A dispatcher that left it would have the body report it again as junk.
  #[test]
  fn a_bracket_after_a_description_or_extend_in_a_module_is_one_report() {
    for opener in ["\"d\"", "extend"] {
      for closer in [")", "]", ">"] {
        let text = format!("mod m {{ {opener} {closer} scalar X }}");
        let at: usize = text.find(closer).expect("the text holds its closer");
        let reported: Range<usize> = at..at + closer.len();
        for (root, tree, errors) in at_both_roots(&text) {
          assert_eq!(
            errors,
            core::slice::from_ref(&reported),
            "{text} at the {root} root"
          );
          let m = module(&tree, "mod m");
          assert_eq!(scalars(&m), ["scalar X"], "{text} at the {root} root");
          assert!(holds_a_closing_brace(&m), "{text} at the {root} root");
        }
      }
    }
  }

  // ── Depth and counting ─────────────────────────────────────────────────────────────────────

  #[test]
  fn a_broken_item_in_a_nested_module_costs_only_that_item() {
    let answer = read(
      "mod a { scalar A1 mod b { scalar B1 mod c { scalar C1 type T { f } scalar C2 } scalar B2 } \
       scalar A2 }",
    );
    assert!(answer.errors);
    assert_eq!(
      scalars(&module(&answer.tree, "mod a")),
      ["scalar A1", "scalar A2"]
    );
    assert_eq!(
      scalars(&module(&answer.tree, "mod b")),
      ["scalar B1", "scalar B2"]
    );
    assert_eq!(
      scalars(&module(&answer.tree, "mod c")),
      ["scalar C1", "scalar C2"]
    );
    assert!(scalars(&top(&answer.tree)).is_empty());
    // Three modules and six scalars.
    assert_eq!(answer.recovery.projected(), 9);
    assert!(!answer.recovery.is_complete());
  }

  #[test]
  fn a_keyword_named_field_in_wreckage_restarts_nothing() {
    let answer = read("mod m { type T { f type: Int } scalar W }");
    assert!(answer.errors);
    assert_eq!(kinds(&top(&answer.tree)), [K::ModDefinition]);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar W"]);
    assert!(
      !answer
        .tree
        .descendants()
        .any(|node: SyntaxNode| node.kind() == K::ObjectTypeDefinition),
      "the `type` inside the wreckage started a definition"
    );
  }

  #[test]
  fn a_module_with_a_broken_header_is_one_skipped_element() {
    let answer = read("mod { scalar S } scalar Z");
    assert!(answer.errors);
    // The tree keeps the scalar where it was written. The document has no place for it: a
    // module with no name is no item, and what is inside it is not counted.
    assert_eq!(scalars(&module(&answer.tree, "mod {")), ["scalar S"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
    assert_eq!(answer.document.definitions().len(), 1);
    assert_eq!(answer.recovery, Recovery::new(1, 1));
  }

  #[test]
  fn recovery_counts_every_item_at_every_depth() {
    let text = "use ^::dep::Id mod m { scalar X mod n { scalar Y } } scalar Z";
    let lossless = read(text);
    assert!(!lossless.errors);
    let syntactic = Syntactic::new()
      .type_system_document(text, &mut ())
      .expect("the syntactic layer reads the document");
    // The `use` item, two modules and three scalars.
    assert_eq!(lossless.recovery, Recovery::new(6, 0));
    assert_eq!(lossless.recovery, syntactic.recovery());
  }

  #[test]
  fn skipped_counts_inside_modules() {
    for (what, text, recovery) in [
      (
        "an item that does not project",
        "mod m { scalar X extend type T }",
        Recovery::new(2, 1),
      ),
      (
        "a recovery hole",
        "mod m { scalar X ! }",
        Recovery::new(2, 1),
      ),
      (
        "a nested module whose header does not project",
        "mod m { scalar X mod { scalar S } }",
        Recovery::new(2, 1),
      ),
      (
        "a token that is no item",
        "mod m { \"doc\" }",
        Recovery::new(1, 1),
      ),
      ("a gap tile", "mod m { \"oops", Recovery::new(1, 1)),
    ] {
      let answer = read(text);
      assert!(answer.errors, "{what}");
      assert_eq!(answer.document.definitions().len(), 1, "{what}");
      assert_eq!(answer.recovery, recovery, "{what}");
    }

    // The string that never ends runs to the end of the text, so no token is lexed from it: its
    // bytes are a gap tile, and the tile is the module's, behind the space the body's peek read.
    let answer = read("mod m { \"oops");
    assert!(
      module(&answer.tree, "mod m")
        .children_with_tokens()
        .any(|element| element.kind() == K::Gap),
      "the gap tile is not the module's"
    );
  }

  // ── A missing component, and the definition after it ───────────────────────────────────────

  #[test]
  fn a_missing_field_type_keeps_the_definition_after_it() {
    for text in [
      MISSING_FIELD_TYPE,
      // An argument's type, an argument's value, a default, a list's element type and a generic
      // list's first argument.
      "type T { f(a: ): Int } scalar S",
      "type T @d(a: ) { f: Int } scalar S",
      "input I { a: Int = } scalar S",
      "type T { f: [] } scalar S",
      "type T { f: Box<> } scalar S",
    ] {
      let answer = read(text);
      assert!(answer.errors, "{text}");
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
      assert_eq!(answer.document.definitions().len(), 1, "{text}");
      assert_eq!(answer.recovery, Recovery::new(1, 1), "{text}");
    }
  }

  // ── Brackets that are not closed, and braces that do not balance ───────────────────────────

  #[test]
  fn an_unclosed_parenthesis_inside_a_module_does_not_move_its_end() {
    let answer = read("mod m { type T { f(a: Int: Int } scalar Y } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar Y"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
  }

  #[test]
  fn an_unclosed_angle_between_items_does_not_move_the_modules_end() {
    let answer = read("mod m { < scalar X } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar X"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
  }

  #[test]
  fn an_unclosed_bracket_between_items_does_not_move_the_modules_end() {
    let answer = read("mod m { [ scalar X } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar X"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
  }

  #[test]
  fn an_unclosed_angle_in_a_type_keeps_the_next_item_in_the_module_and_the_next_definition_out() {
    let answer = read("mod m { type T { f: Box<Int } scalar Y } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar Y"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
    // The list's `>` has no image, so `T` is kept too: the module, `T`, `Y` and `Z`.
    assert_eq!(answer.recovery, Recovery::new(4, 0));
  }

  #[test]
  fn an_unclosed_bracket_in_a_type_keeps_the_next_item_in_the_module_and_the_next_definition_out() {
    let answer = read("mod m { type T { f: [Int } scalar Y } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar Y"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
    assert_eq!(answer.recovery, Recovery::new(4, 0));
  }

  #[test]
  fn an_unclosed_list_keeps_the_definition_after_it() {
    for text in [
      "type T { f: Box<Int } scalar S",
      "type T { f: [Int } scalar S",
      "type T { f: Int @d(a: 1 } scalar S",
      "type T { f: Int @d(a: [1 } scalar S",
    ] {
      let answer = read(text);
      assert!(answer.errors, "{text}");
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
      // A closer has no image, so `T` is kept beside `S`.
      assert_eq!(answer.recovery, Recovery::new(2, 0), "{text}");
    }
  }

  /// A variables definition that meets a `}` reports its `)` as missing and leaves the brace.
  /// No block of the grammar stands around an operation, so the brace here is one a failed
  /// definition left open: the root takes it as a stray, and reads the operation after it whole.
  /// It refuses the removal of that arm in `variables_definition`, without which the list takes
  /// the brace and every token after it as its own junk, to the end of the text, and loses `R`.
  ///
  /// Through the document door, the one root that holds a type and an operation.
  #[test]
  fn an_unclosed_variables_definition_leaves_the_operation_after_the_brace() {
    let text = "type T { f query Q($a: Int } query R { g }";
    let parse: Parse = parse_document(text);
    let tree: SyntaxNode = parse.syntax();
    assert_eq!(tree.text().to_string(), text, "the tree spells its text");
    assert!(parse.has_errors());
    let operations: Vec<String> = tree
      .children()
      .find(|node: &SyntaxNode| node.kind() == K::Document)
      .expect("the document's node")
      .children()
      .filter(|node: &SyntaxNode| node.kind() == K::OperationDefinition)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(operations, ["query R { g }"]);
  }

  /// A field's arguments definition that meets the `}` of the type around it reports its `)` as
  /// missing and leaves the brace. The field then fails for want of its `:`, and the type with it,
  /// and the root takes the brace as a stray and reads the next definition whole. It refuses the
  /// removal of that arm in `arguments_definition`, without which the list takes the brace as junk
  /// and reads `type` as an argument's name, which fails at `R`.
  #[test]
  fn an_unclosed_arguments_definition_leaves_the_definition_after_the_brace() {
    let text = "type T { f(a: Int } type R { g: Int }";
    let answer = read(text);
    assert!(answer.errors, "{text}");
    let types: Vec<String> = top(&answer.tree)
      .children()
      .filter(|node: &SyntaxNode| node.kind() == K::ObjectTypeDefinition)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(types, ["type R { g: Int }"], "{text}");
  }

  // ── A string its line ends ─────────────────────────────────────────────────────────────────

  /// A type whose first field's deprecation reason has no closing quote on its line, and two
  /// fields after it, the second deprecated with a reason of its own.
  const UNCLOSED_REASON: &str = "type Query {\n  a: String @deprecated(reason: \"oops)\n  \
                                 b: Int\n  c: String @deprecated(reason: \"fine\")\n}\n";

  /// The codes of the errors the lossless layer lends a sink for `text`, in the order it lends
  /// them.
  fn codes(text: &str) -> Vec<String> {
    let mut lent: Vec<GraphqlxLosslessErrorValue<&str>> = Vec::new();
    let _ = Lossless::new()
      .type_system_document(text, &mut lent)
      .expect("short enough for a tree");
    lent
      .iter()
      .map(|error| error.code().as_str().to_string())
      .collect()
  }

  /// The tokens of `kind` anywhere in `tree`, each as it is written.
  fn tokens(tree: &SyntaxNode, kind: K) -> Vec<String> {
    tree
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
      .filter(|token| token.kind() == kind)
      .map(|token| token.text().to_string())
      .collect()
  }

  /// GraphQL's twin, through this dialect's layer: an inline string ends at its line, so the second
  /// line's literal is `"oops)` alone, the one gap and the first error, the lexer's. The lines
  /// after it are tokens again, so `"fine"` is a string with both its quotes and no token but a
  /// line break runs over a line's end.
  ///
  /// The `(` the broken line leaves open still costs what an unclosed argument list costs, which
  /// the lexer cannot mend: the list reads `b` as the reason's value and `Int` as the name of an
  /// argument whose `:` is missing at `c`, so `b` and `c` are not fields of `Query`. Those are the
  /// parser's errors, after the lexer's.
  #[test]
  fn a_string_its_line_ends_leaves_the_lines_after_it_to_the_grammar() {
    let answer = read(UNCLOSED_REASON);
    assert!(answer.errors);
    assert_eq!(gaps(&answer.tree), [(String::from("\"oops)"), 45..51)]);
    assert_eq!(tokens(&answer.tree, K::InlineString), ["\"fine\""]);
    for token in answer
      .tree
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
    {
      assert!(
        token.kind() == K::Newline || !token.text().contains('\n'),
        "{token:?} runs over a line's end"
      );
    }

    let codes = codes(UNCLOSED_REASON);
    assert_eq!(
      codes.first().map(String::as_str),
      Some("smear::syntax::unterminated-string"),
      "{codes:?}"
    );
    assert!(
      codes.len() > 1
        && codes[1..]
          .iter()
          .all(|code| code != "smear::syntax::unterminated-string"),
      "the parser's errors follow the lexer's one: {codes:?}"
    );
  }

  /// The same broken line in a type that closes after it. The argument list meets the type's
  /// `}`, reports it as the value that is missing and as its own `)`, and leaves it, so the type
  /// closes on it and the definition after it is read whole. The literal used to run to the end of
  /// the text, the brace and the next definition with it.
  #[test]
  fn a_string_its_line_ends_keeps_the_definition_after_it() {
    let text = "type Query {\n  a: String @deprecated(reason: \"oops)\n}\n\
                type Mutation {\n  b: Int\n}\n";
    let answer = read(text);
    assert!(answer.errors);
    assert_eq!(gaps(&answer.tree), [(String::from("\"oops)"), 45..51)]);
    let types: Vec<String> = top(&answer.tree)
      .children()
      .filter(|node: &SyntaxNode| node.kind() == K::ObjectTypeDefinition)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(
      types,
      [
        "type Query {\n  a: String @deprecated(reason: \"oops)\n}",
        "type Mutation {\n  b: Int\n}"
      ]
    );
    assert_eq!(
      written(&answer.tree, K::FieldDefinition),
      ["a: String @deprecated(reason: \"oops)", "b: Int"]
    );
    assert_eq!(
      codes(text),
      [
        "smear::syntax::unterminated-string",
        "smear::syntax::unexpected-token",
        "smear::syntax::unexpected-token"
      ]
    );
  }

  #[test]
  fn a_stray_closing_parenthesis_in_a_broken_item_does_not_end_the_module_early() {
    let answer = read("mod m { type T { ) f } scalar W } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar W"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
  }

  /// The text that once ended a body by its rule 1, which no text reaches now. The two `(` are
  /// junk of the argument list, and the skip that takes them stops before the first `}`, which
  /// closes a brace the skip did not open: the list leaves it to the fields, the field fails on
  /// it, and the body's own skip takes it as a brace the failed item left open. The second `}` is
  /// the module's. A skip blind to which closer answers which opener took both, and the module's
  /// node held no `}` of its own.
  #[test]
  fn a_skip_in_an_item_leaves_the_braces_it_did_not_open() {
    let answer = read("mod m { type T { f(a: Int ( ( } } ) scalar W");
    assert!(answer.errors);
    let m = module(&answer.tree, "mod m");
    assert_eq!(m.text().to_string(), "mod m { type T { f(a: Int ( ( } }");
    assert!(holds_a_closing_brace(&m), "the module lost its `}}`");
    assert!(scalars(&m).is_empty());
    assert_eq!(scalars(&top(&answer.tree)), ["scalar W"]);
  }

  #[test]
  fn unbalanced_braces_are_read_as_written() {
    // A `}` missing: the module's own closes `T`, and what follows is read inside the module.
    let text = "mod m { type T { f: Int scalar Y } scalar Z";
    let answer = read(text);
    assert!(answer.errors);
    let m = module(&answer.tree, "mod m");
    assert_eq!(usize::from(m.text_range().end()), text.len());
    assert_eq!(scalars(&m), ["scalar Z"]);
    assert_eq!(kinds(&top(&answer.tree)), [K::ModDefinition]);
    // The module never closes, at the end of the text.
    let held = super::braces::faithful(&answer.tree).unwrap_or_else(|why| panic!("{why}"));
    assert_eq!(held.read, 1);

    // A `}` too many: the module ends at the first, and the second is a stray at the top.
    let answer = read("mod m { scalar X } } scalar Z");
    assert!(answer.errors);
    assert_eq!(scalars(&module(&answer.tree, "mod m")), ["scalar X"]);
    assert_eq!(scalars(&top(&answer.tree)), ["scalar Z"]);
    assert_eq!(answer.recovery, Recovery::new(3, 1));
    let held = super::braces::faithful(&answer.tree).unwrap_or_else(|why| panic!("{why}"));
    assert_eq!(held.read, 1);
  }

  #[test]
  fn a_scan_that_finds_nothing_gives_the_brace_count_back() {
    // Each skip crosses braces and finds no item to restart at, so it rewinds. A count that
    // outlived a rewind would read a brace fewer and take the last `}` for the module's own.
    let text = "mod m { type T { f { a } }";
    let answer = read(text);
    assert!(answer.errors);
    let m = module(&answer.tree, "mod m");
    assert!(!holds_a_closing_brace(&m));
    assert_eq!(usize::from(m.text_range().end()), text.len());
  }

  #[test]
  fn a_module_of_nothing_but_brackets_and_junk_ends() {
    let mut bodies: Vec<String> = [") ] > ( [ <", "( [ < ) ] >", "< ( [ > ) ]", "{", "{ { {"]
      .iter()
      .map(|body: &&str| (*body).to_string())
      .collect();
    bodies.push("! ".repeat(10_000));
    for body in &bodies {
      let text = format!("mod m {{ {body}");
      // `read` holds the round trip; the parse returning at all is the rest of the claim.
      assert!(read(&text).errors, "{}", &text[..text.len().min(32)]);
    }
  }

  // ── A skip closes no brace it did not open ─────────────────────────────────────────────────

  /// The external review's witness. Every delimiter balances in number.
  const WITNESS: &str = "mod m { scalar A @d((( } mod n { ))) scalar B }";

  /// The text each of `items` spans in `text`.
  fn spelled<'t>(text: &'t str, items: &[TypeSystemItem<&str>]) -> Vec<&'t str> {
    items
      .iter()
      .map(|item: &TypeSystemItem<&str>| &text[item.span().start()..item.span().end()])
      .collect()
  }

  /// The two `(` after the arguments' own are junk of that list. The skip that takes them stops
  /// before the `}`, which closes the brace of `m`, one the skip did not open: the list leaves
  /// it, `A` ends, and `m` closes on it. `n` is a module of its own and `B` its item, in the tree
  /// and in what the recovering projection answers, where `A`, broken, is not kept. A skip blind
  /// to which closer answers which opener took `( ( } mod n { ) )` and came back into `m` at the
  /// count it had left, so `B` was read in `m`, `n`'s `}` closed `m`, and `n` was no module.
  #[test]
  fn the_witness_keeps_each_item_in_the_module_its_braces_give_it() {
    let answer = read(WITNESS);
    assert!(answer.errors);
    assert_eq!(
      kinds(&top(&answer.tree)),
      [K::ModDefinition, K::ModDefinition]
    );
    let m = module(&answer.tree, "mod m");
    assert_eq!(m.text().to_string(), "mod m { scalar A @d((( }");
    assert_eq!(scalars(&m), ["scalar A @d((("]);
    let n = module(&answer.tree, "mod n");
    assert_eq!(n.text().to_string(), "mod n { ))) scalar B }");
    assert_eq!(scalars(&n), ["scalar B"]);

    let definitions = answer.document.definitions();
    assert_eq!(
      spelled(WITNESS, definitions),
      ["mod m { scalar A @d((( }", "mod n { ))) scalar B }"]
    );
    assert!(items(&definitions[0]).is_empty(), "`A` is kept");
    assert_eq!(spelled(WITNESS, items(&definitions[1])), ["scalar B"]);
  }

  /// The witness's kin: the same crossing behind other openers and in other lists. In each, `m`
  /// closes on the `}` its braces give it and `B` is an item of `n`.
  ///
  /// The first five refuse a skip blind to which closer answers which opener, and in none of them
  /// was `n` a module. With angles, with brackets behind a parenthesis, and in a definition's
  /// generic list, that skip came back into `m` and read `B` there. In a type's generic list it
  /// took the fields' `}` and `m`'s, came back into `m` behind `n`'s `{`, and closed `m` on `n`'s
  /// `}`. In a field's argument list it took both as well and came back into nothing, so `m` had
  /// no `}` of its own and `B` was read at the root. The last one no skip ever reached: each `[`
  /// there is the head of a list type, and each list leaves the `}` of the block around it by its
  /// own test. It refuses a list that took that `}` as junk.
  #[test]
  fn a_skip_crosses_no_brace_whatever_it_has_open() {
    for (what, text, own) in [
      (
        "angles in an argument list",
        "mod m { scalar A @d(< < < } mod n { >>>) scalar B }",
        "mod m { scalar A @d(< < < }",
      ),
      (
        "brackets behind a parenthesis",
        "mod m { scalar A @d(([[ } mod n { ]]) ) scalar B }",
        "mod m { scalar A @d(([[ }",
      ),
      (
        "a definition's generic list",
        "mod m { type T< < < } mod n { >>> scalar B }",
        "mod m { type T< < < }",
      ),
      (
        "a type's generic list",
        "mod m { type T { f: Box< < < } } mod n { >>> scalar B }",
        "mod m { type T { f: Box< < < } }",
      ),
      (
        "a field's argument list",
        "mod m { type T { f((( } } mod n { ))) scalar B }",
        "mod m { type T { f((( } }",
      ),
      (
        "list types, which no skip reaches",
        "mod m { type T { f: [[[Int } } mod n { ]]] scalar B }",
        "mod m { type T { f: [[[Int } }",
      ),
    ] {
      let answer = read(text);
      assert!(answer.errors, "{what}");
      assert_eq!(
        kinds(&top(&answer.tree)),
        [K::ModDefinition, K::ModDefinition],
        "{what}"
      );
      let m = module(&answer.tree, "mod m");
      assert_eq!(m.text().to_string(), own, "{what}");
      assert!(holds_a_closing_brace(&m), "{what}");
      let n = module(&answer.tree, "mod n");
      assert_eq!(scalars(&n), ["scalar B"], "{what}");
      assert!(holds_a_closing_brace(&n), "{what}");
    }
  }

  /// The crossing out of a nested module into the one around it: `n` is written in `p`, after
  /// `m`, and that is where it stays. A skip blind to which closer answers which opener came back
  /// into `m`, read `B` there, and `n` was never a module.
  #[test]
  fn a_skip_crosses_no_brace_out_of_a_nested_module() {
    let answer = read("mod p { mod m { scalar A @d((( } mod n { ))) scalar B } }");
    assert!(answer.errors);
    assert_eq!(kinds(&top(&answer.tree)), [K::ModDefinition]);
    let p = module(&answer.tree, "mod p");
    assert_eq!(kinds(&p), [K::ModDefinition, K::ModDefinition]);
    let m = module(&answer.tree, "mod m");
    assert_eq!(m.text().to_string(), "mod m { scalar A @d((( }");
    let n = module(&answer.tree, "mod n");
    assert_eq!(n.text().to_string(), "mod n { ))) scalar B }");
    assert_eq!(scalars(&n), ["scalar B"]);
    assert!(holds_a_closing_brace(&p));
  }

  /// Two walks the review's examples named, which report a missing member and leave what stands
  /// there. Neither ever took the `}`: before the rule of the braces and since, `m` closes on its
  /// first `}`, and `X` is read at the root, after the junk there. A walk that took the `}` as
  /// junk and read on would come back into `m` behind the `{` the junk opens and read `X` there.
  #[test]
  fn a_walk_that_misses_a_member_leaves_the_brace() {
    for (text, own) in [
      (
        "mod m { union U = A | } | { | B scalar X }",
        "mod m { union U = A | }",
      ),
      (
        "mod m { type T implements } { f scalar X }",
        "mod m { type T implements }",
      ),
    ] {
      let answer = read(text);
      assert!(answer.errors, "{text}");
      let m = module(&answer.tree, "mod m");
      assert_eq!(m.text().to_string(), own, "{text}");
      assert_eq!(scalars(&top(&answer.tree)), ["scalar X"], "{text}");
    }
  }

  /// The document's own node, whichever root built it.
  fn document_of(tree: &SyntaxNode) -> SyntaxNode {
    tree
      .children()
      .find(|node: &SyntaxNode| matches!(node.kind(), K::Document | K::TypeSystemDocument))
      .expect("the document's node")
  }

  /// The witnesses of the review's third and fourth rounds, and the third's kin. The list has taken
  /// its own `(` and the second `(` is junk; the skip that takes it opens a brace, and closers
  /// inside that brace close the parentheses the skip opened. One depth over every pair, the skip's
  /// count, comes back to zero exactly before the list's own `)`, so the skip stops there, the list
  /// closes on it, `A` keeps its directive and `B` is read whole.
  ///
  /// Two versions of the scan lost `B` here, each by taking the list's own `)` to bring a count of
  /// its own to zero, after which the list read `scalar` as an argument's name and failed at `B`.
  /// The scan of round two (005e784c) counted the other pairs only outside its braces and never
  /// saw the closer inside one: the first four rows refuse it, the closer a `)`, a `]` or a `>`,
  /// and in the fourth a brace inside a brace. The scan of round three (fc85192c) counted them
  /// inside its braces too but let the count saturate there, so the `( (` after the brace raised
  /// it past one depth: the last row refuses it.
  #[test]
  fn a_skip_keeps_the_lists_own_closer() {
    for (text, a) in [
      ("scalar A @d(( { ) } ) scalar B", "scalar A @d(( { ) } )"),
      ("scalar A @d(( { ] } ) scalar B", "scalar A @d(( { ] } )"),
      ("scalar A @d(( { > } ) scalar B", "scalar A @d(( { > } )"),
      (
        "scalar A @d(( { { ) } } ) scalar B",
        "scalar A @d(( { { ) } } )",
      ),
      (
        "scalar A @d(( { ) ) ( ( } ) ) scalar B",
        "scalar A @d(( { ) ) ( ( } ) )",
      ),
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          scalars(&document_of(&tree)),
          [a, "scalar B"],
          "{text} at the {root} root"
        );
      }
    }
  }

  /// The two witnesses of [`a_skip_keeps_the_lists_own_closer`] that each lost `B`, inside a
  /// module: `B` is an item of `m`, and `m` is faithful to the braces as written. A scan that lost
  /// `B` lost it here too, the body's skip taking it after the list's failure.
  #[test]
  fn a_skip_keeps_the_lists_own_closer_in_a_module() {
    for (text, a) in [
      (
        "mod m { scalar A @d(( { ) } ) scalar B }",
        "scalar A @d(( { ) } )",
      ),
      (
        "mod m { scalar A @d(( { ) ) ( ( } ) ) scalar B }",
        "scalar A @d(( { ) ) ( ( } ) )",
      ),
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          scalars(&module(&tree, "mod m")),
          [a, "scalar B"],
          "{text} at the {root} root"
        );
        let held = super::braces::faithful(&tree)
          .unwrap_or_else(|why| panic!("{text} at the {root} root: {why}"));
        assert_eq!(
          (held.read, held.broken),
          (1, 1),
          "{text} at the {root} root"
        );
      }
    }
  }

  /// One depth over every pair can come back to zero inside a brace the skip opened, a `)` closing
  /// the `{`, and the skip then stops at the next restart point there, the brace left open behind
  /// it, as the scan before the rule of the braces did and as this one does on purpose. At a root
  /// that keeps what the brace holds: the skip stops at `scalar B`, the root reads `B`, takes the
  /// stray `}` and reads `C`. A scan that never stopped inside a brace it opened (fc85192c) took
  /// `scalar B }` into its hole, and lost `B`.
  ///
  /// The same stop in an argument list is the old answer, kept on purpose and pinned here: the skip
  /// stops at `x` inside its brace, the list reads `x` as an argument's name and fails on the `}`
  /// after it, `A` is lost with it, and the root reads `B` after skipping to it.
  #[test]
  fn a_skip_stops_inside_a_brace_it_opened_as_it_always_did() {
    for (text, kept) in [
      ("( { ) ) scalar B } scalar C", &["scalar B", "scalar C"][..]),
      ("scalar A @d(( { ) ) x } ) scalar B", &["scalar B"][..]),
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          scalars(&document_of(&tree)),
          kept,
          "{text} at the {root} root"
        );
      }
    }
  }

  /// At a root a `}` is any production's, so a skip there stops before one as well, and the
  /// dispatcher takes it on its next turn: `n` after it is read as the module it is written as.
  /// A skip blind to which closer answers which opener took `( ( } mod n { ) )`, and `B` was read
  /// at the root.
  #[test]
  fn a_skip_at_a_root_leaves_the_brace_and_the_module_after_it() {
    let text = "( ( } mod n { ) ) scalar B }";
    for (root, tree, _) in at_both_roots(text) {
      let n = module(&tree, "mod n");
      assert_eq!(
        n.text().to_string(),
        "mod n { ) ) scalar B }",
        "{text} at the {root} root"
      );
      assert_eq!(scalars(&n), ["scalar B"], "{text} at the {root} root");
    }
  }

  // ── A skip that finds no stop keeps what it kept before ────────────────────────────────────

  /// The `kind` nodes anywhere in `tree`, each as it is written.
  fn written(tree: &SyntaxNode, kind: K) -> Vec<String> {
    tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == kind)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect()
  }

  /// The first `(` is junk at the root. The skip from it crosses `type T { f: Int }`, takes the
  /// second `(` and then a `}` it did not open, and finds no restart point after that: no match,
  /// so the fallback takes the `(` and the root reads `T` whole, as before the rule of the braces.
  /// The skip from the second `(` takes the `}` and stops at `scalar`, a hole holding a `}` it did
  /// not open, so only the `(` in front of the `}` is kept; the root takes the `}` and reads `S`.
  ///
  /// Three versions of the scan lost `T` here, each stopping before that `}` on the skip from the
  /// first `(` and taking `( type T { f: Int } (` into one hole: the scan of round two
  /// (005e784c), the scan of round three (fc85192c), and the old scan with one stop more
  /// (3da6e901).
  #[test]
  fn a_skip_that_finds_no_stop_keeps_what_it_kept_before() {
    let text = "( type T { f: Int } ( } scalar S";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::ObjectTypeDefinition),
        ["type T { f: Int }"],
        "{text} at the {root} root"
      );
      assert_eq!(
        scalars(&document_of(&tree)),
        ["scalar S"],
        "{text} at the {root} root"
      );
    }
  }

  /// The same skip in an argument list. The second `(` is junk of the list, and the skip from it
  /// crosses `b: { c: 2 }`, takes the `}` of the block around the list, one it did not open, and
  /// finds no restart point after that. No match, so the fallback takes the `(`, as it did before
  /// the rule of the braces; the list then reads `b: { c: 2 }` as its argument, meets the `}`,
  /// reports its `)` missing and leaves the brace, and the block closes on it.
  ///
  /// The three versions of the scan that lost `T` above stopped before that `}` and took
  /// `( b: { c: 2 }` into one hole, and the list read no `b`.
  #[test]
  fn a_skip_in_a_list_that_finds_no_stop_keeps_what_it_kept_before() {
    let text = "type T { f: Int @d(a: 1 ( b: { c: 2 } }";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::Argument),
        ["a: 1", "b: { c: 2 }"],
        "{text} at the {root} root"
      );
      assert_eq!(
        written(&tree, K::ObjectTypeDefinition),
        [text],
        "{text} at the {root} root"
      );
    }

    let text = "mod m { scalar A @d(a: 1 ( b: { c: 2 } }";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::Argument),
        ["a: 1", "b: { c: 2 }"],
        "{text} at the {root} root"
      );
      let m = module(&tree, "mod m");
      assert_eq!(m.text().to_string(), text, "{text} at the {root} root");
      assert!(holds_a_closing_brace(&m), "{text} at the {root} root");
      let held = super::braces::faithful(&tree)
        .unwrap_or_else(|why| panic!("{text} at the {root} root: {why}"));
      assert_eq!(
        (held.read, held.broken),
        (1, 1),
        "{text} at the {root} root"
      );
    }
  }

  // ── The braces hold whatever stops a skip ──────────────────────────────────────────────────

  /// Texts whose skips take a `}` they did not open, read under the limits that can stop them.
  ///
  /// The first four are the review's: the round-two witness, the list that finds no stop and the
  /// root's witness each inside a module, and a module inside a module. The fifth is the round-two
  /// witness with a deeper run behind the `}`, so that a nesting ceiling can stop its skip after
  /// the brace as well.
  const UNDER_LIMITS: [&str; 5] = [
    WITNESS,
    "mod m { scalar A @d(a: 1 ( b: { c: 2 } }",
    "mod m { ( type T { f: Int } ( } scalar S }",
    "mod a { mod b { scalar A @d(( } } scalar B }",
    "mod m { scalar A @d((( } mod n { ((( ))) )) scalar B }",
  ];

  /// `text` through both GraphQLx roots under `limits`, named `limit` in every message: each tree
  /// spells its text, and every module in it is faithful to the braces as written.
  fn faithful_under(text: &str, limits: LosslessLimits, limit: &str) {
    for (root, parse) in [
      ("mixed", parse_document_with_limits(text, limits)),
      (
        "type-system",
        parse_type_system_document_with_limits(text, limits),
      ),
    ] {
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(
        tree.text().to_string(),
        text,
        "{text} at the {root} root under {limit}: the tree spells its text"
      );
      super::braces::faithful(&tree)
        .unwrap_or_else(|why| panic!("{text} at the {root} root under {limit}: {why}"));
    }
  }

  /// How many lexemes `text` is, each byte of trivia one of them: the tokens of its tree.
  fn lexemes(text: &str) -> usize {
    parse_document(text)
      .syntax()
      .descendants_with_tokens()
      .filter(|element| element.as_token().is_some())
      .count()
  }

  /// The most brackets of every kind open at once in `text`, counted as the lexer's tally counts
  /// them: blind to which closer answers which opener, and never below zero.
  fn deepest(text: &str) -> usize {
    let mut open = 0usize;
    let mut most = 0usize;
    for c in text.chars() {
      match c {
        '(' | '[' | '{' | '<' => {
          open += 1;
          most = most.max(open);
        }
        ')' | ']' | '}' | '>' => open = open.saturating_sub(1),
        _ => {}
      }
    }
    most
  }

  /// The rule of the braces at every token budget, from none to one past the text's lexemes.
  ///
  /// `with_max_tokens(n)` lets the lexer produce `n` lexemes, every byte of trivia among them, and
  /// refuses the next. In [`WITNESS`] the argument list takes its own `(` as lexeme 13 and peeks the
  /// junk `(` at 14; the skip from there takes 15 and 16, then `m`'s `}` as 17, and lexes on to the
  /// `)` that stops it, lexeme 27. So budgets 17 to 26 stop that skip after it has taken the `}`.
  /// 1e4023b8 kept what the skip had taken, `m`'s `}` among it, so `m` held no `}` of its own; from
  /// budget 19 on, where `mod` follows that `}` inside `m`, the walk of `support/braces.rs` fails on
  /// it. Here the skip is taken back and `m` closes on its own `}`, which
  /// [`a_limit_after_a_brace_the_skip_did_not_open_leaves_it_to_its_module`] pins at 17. The fifth
  /// text reaches the same edge at budgets 17 to 35 and the fourth at 22 and 23. The second's `}` is
  /// its last lexeme, so no budget stops its skip after it, and the third's junk is a module body's,
  /// which the body's own skip takes.
  #[test]
  fn the_braces_hold_under_every_token_budget() {
    for text in UNDER_LIMITS {
      for max in 0..=lexemes(text) + 1 {
        faithful_under(
          text,
          LosslessLimits::default().with_max_tokens(max),
          &format!("max_tokens({max})"),
        );
      }
    }
  }

  /// The same at every nesting ceiling, from none to one past the most brackets the text opens.
  ///
  /// The lexer's bracket tally refuses a bracket that would put more than the ceiling open, and a
  /// skip that takes brackets can meet it. In the fifth text the tally reads 4 at the second junk
  /// `(` and at `n`'s `{`, and 5, 6 and 7 at the three `(` behind it, all inside the skip from the
  /// first junk `(`, so ceilings 4, 5 and 6 stop that skip after it has taken `m`'s `}`. In the
  /// first four nothing a skip takes behind such a `}` opens more brackets than were open in front
  /// of it, so no ceiling stops a skip there. The parse's own ceiling is the same number, and the
  /// only frames in front of the skip are the module's body and the argument list.
  #[test]
  fn the_braces_hold_under_every_nesting_ceiling() {
    for text in UNDER_LIMITS {
      for max in 0..=deepest(text) + 1 {
        faithful_under(
          text,
          LosslessLimits::with_max_nesting_depth(max),
          &format!("max_nesting_depth({max})"),
        );
      }
    }
  }

  /// The same at every produce-event budget up to four times the text's lexemes, room for what a
  /// parse that takes a skip back lexes twice.
  ///
  /// This budget is the one no rollback refunds. A skip it stops after the `}` is taken back like
  /// the others, and the second scan, which would have to lex again what the budget no longer pays
  /// for, is refused before it takes anything, so the parse ends in front of the junk with every
  /// module around it unclosed. In [`WITNESS`] nothing is lexed twice before the skip, so budgets
  /// 17 to 26 stop it after the `}`, as they do with `max_tokens`.
  #[test]
  fn the_braces_hold_under_every_produce_event_budget() {
    for text in UNDER_LIMITS {
      for max in 0..=4 * lexemes(text) {
        faithful_under(
          text,
          LosslessLimits::default().with_max_produce_events(max),
          &format!("max_produce_events({max})"),
        );
      }
    }
  }

  /// The fifth external review's witness, `(((}))scalar B`, where GraphQLx reads it through this
  /// helper with a module's brace in it.
  ///
  /// A module's body hands its own junk to the body's skip, not to this helper, and
  /// `mod m { (((}))scalar B }` puts the module's own `}` where the witness's stands. So the witness
  /// stands behind an argument list: the list takes the first `(` as its own, the three after it
  /// are the witness's junk, and `m`'s `}` is the brace the skip did not open.
  const REPLAYED: &str = "mod m { scalar A @d((((}))scalar B }";

  /// [`REPLAYED`] at every produce-event budget from none to one past the least at which it reads
  /// `B`, held to the braces as written at both roots.
  ///
  /// Every space is a lexeme, and nothing is lexed twice before the skip. The list takes its own
  /// `(` as lexeme 13 and peeks the junk `(` at 14. The skip from there lexes 15 to 19, `m`'s `}` at
  /// 17, and stops at `scalar`, lexeme 20, so the parse has spent 20 events. The hole holds the
  /// `}`, so the attempt is declined, and the second scan lexes 14 to 17 again as events 21 to 24.
  /// Budgets 20 to 23 stop that second scan after a skip that found its restart point: it keeps
  /// nothing, `(`, `((` or `(((`, and `m` is left open. Budgets 17 to 19 stop the skip itself after
  /// the `}`, and the second scan is refused before it takes anything. From 24 on `m` closes on its
  /// own `}`. The root then reads `)`, `)`, `scalar`, the space and `B` as events 25 to 29, so `B`
  /// is read from 29 on, and the sweep runs to 30.
  #[test]
  fn the_braces_hold_while_a_skip_is_scanned_again_under_every_produce_event_budget() {
    for max in 0..=30 {
      faithful_under(
        REPLAYED,
        LosslessLimits::default().with_max_produce_events(max),
        &format!("max_produce_events({max})"),
      );
    }
  }

  /// The last token of `node` that is neither trivia nor text the parse never read: its text, its
  /// range, and whether it is a child of `node` itself.
  fn last_read(node: &SyntaxNode) -> (String, Range<usize>, bool) {
    let token = node
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
      .filter(|token| {
        !matches!(
          token.kind(),
          K::Space | K::Tab | K::Newline | K::Comma | K::Comment | K::Bom | K::Gap
        )
      })
      .last()
      .expect("the node holds a token the parse read");
    let range = token.text_range();
    (
      token.text().to_string(),
      usize::from(range.start())..usize::from(range.end()),
      token.parent().as_ref() == Some(node),
    )
  }

  /// The gap tiles anywhere in `node`, text the parse never read, each as it is written and where.
  fn gaps(node: &SyntaxNode) -> Vec<(String, Range<usize>)> {
    node
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
      .filter(|token| token.kind() == K::Gap)
      .map(|token| {
        let range = token.text_range();
        (
          token.text().to_string(),
          usize::from(range.start())..usize::from(range.end()),
        )
      })
      .collect()
  }

  /// [`WITNESS`] at `with_max_tokens(17)`, the first budget at which 1e4023b8 broke the rule of the
  /// braces. The limit stops the skip from the junk `(` as it reads lexeme 18, the space after the
  /// `}` it has taken. 1e4023b8 kept that prefix, so `m`'s `}` stood inside `A` and `m` held none
  /// of its own. Here the skip is taken back and scanned again, the hole of the two parentheses is
  /// kept in `A` in front of the `}`, the list leaves the `}`, and `m` closes on it. The parse then
  /// reads the space again, meets the limit there, and reports it once.
  ///
  /// What the parse never read, ` mod n { ))) scalar B }`, is one gap tile, and tokora tiles it at
  /// the token it trails, before the close after that token is read: it stands in `m`, after `m`'s
  /// own `}`. So `m`'s node runs to the end of the text, and its last token that is neither trivia
  /// nor text the parse never read is its own `}`.
  #[test]
  fn a_limit_after_a_brace_the_skip_did_not_open_leaves_it_to_its_module() {
    let limits = LosslessLimits::default().with_max_tokens(17);
    let brace = WITNESS.find('}').expect("the witness holds a `}`");
    let refused: Range<usize> = brace + 1..brace + 2;
    for (root, parse) in [
      ("mixed", parse_document_with_limits(WITNESS, limits)),
      (
        "type-system",
        parse_type_system_document_with_limits(WITNESS, limits),
      ),
    ] {
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(tree.text().to_string(), WITNESS, "at the {root} root");
      let m = module(&tree, "mod m");
      assert_eq!(m.text().to_string(), WITNESS, "at the {root} root");
      assert_eq!(
        last_read(&m),
        (String::from("}"), brace..brace + 1, true),
        "at the {root} root: `m`'s last token read is not its own `}}`"
      );
      assert_eq!(
        gaps(&m),
        [(
          String::from(" mod n { ))) scalar B }"),
          brace + 1..WITNESS.len()
        )],
        "at the {root} root: what the parse never read"
      );
      assert!(
        holds_a_closing_brace(&m),
        "at the {root} root: `m` holds no `}}` of its own"
      );
      assert_eq!(scalars(&m), ["scalar A @d((("], "at the {root} root");
      let a = m
        .children()
        .find(|node: &SyntaxNode| node.kind() == K::ScalarTypeDefinition)
        .expect("`A` is an item of `m`");
      assert_eq!(
        written(&a, K::Error),
        ["(("],
        "at the {root} root: the hole of the two parentheses"
      );
      let reports = parse
        .diagnostics()
        .iter()
        .filter(|diagnostic| {
          diagnostic.severity() == Severity::Error && diagnostic.span() == refused
        })
        .count();
      assert_eq!(reports, 1, "at the {root} root: the limit's report");
    }
  }

  /// A byte the lexer refuses right after a module's `}`, in the middle of a document. Its gap tile
  /// is text the parse never read, and tokora tiles it at the token it trails, before the close
  /// after that token is read: it stands in `m`, after `m`'s own `}`. The definition after it is
  /// read at the root, and `m` is faithful to the braces as written.
  #[test]
  fn a_gap_right_after_a_modules_brace_stands_in_the_module() {
    let text = "mod m { scalar A }? scalar B";
    let brace = text.find('}').expect("the text holds a `}`");
    for (root, tree, _) in at_both_roots(text) {
      let m = module(&tree, "mod m");
      assert_eq!(
        m.text().to_string(),
        "mod m { scalar A }?",
        "at the {root} root"
      );
      assert_eq!(
        last_read(&m),
        (String::from("}"), brace..brace + 1, true),
        "at the {root} root: `m`'s last token read is not its own `}}`"
      );
      assert_eq!(
        gaps(&m),
        [(String::from("?"), brace + 1..brace + 2)],
        "at the {root} root: the byte the lexer refused"
      );
      assert_eq!(scalars(&m), ["scalar A"], "at the {root} root");
      assert_eq!(
        scalars(&document_of(&tree)),
        ["scalar B"],
        "at the {root} root"
      );
      let held = super::braces::faithful(&tree)
        .unwrap_or_else(|why| panic!("{text} at the {root} root: {why}"));
      assert_eq!(held.read, 1, "at the {root} root");
    }
  }

  // ── An expression outside a block ──────────────────────────────────────────────────────────

  /// A `(` where the run reads an operand is one value, to its own `)`: the map entry keeps its
  /// `=>`, and the field after the map stays a field.
  #[test]
  fn a_parenthesis_a_run_reads_as_an_operand_leaves_the_arrow_to_its_entry() {
    let answer = read("input I { a: T = map!{ 1 + (2) => 3 } b: Int }");
    assert_eq!(answer.reports, 1, "one report, at the `+`");
    let entry = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::MapEntry)
      .expect("the map's entry");
    assert!(
      entry
        .children_with_tokens()
        .any(|element| element.kind() == K::FatArrow),
      "the entry keeps its `=>`"
    );
    let members: Vec<String> = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(members.len(), 2, "{members:?}");
    assert_eq!(members[1], "b: Int", "`b` stays a field of `I`");
  }

  /// A schema map's key that begins with `(` is read to its own `)`, so the entry keeps its `=>`
  /// and its value, and the field after the map stays a field.
  #[test]
  fn a_key_that_begins_with_a_parenthesis_leaves_the_arrow_to_its_entry() {
    let answer = read("input I { a: T = map!{ (2) => 3 } b: Int }");
    assert_eq!(answer.reports, 1, "one report, at the `(`");
    let entry = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::MapEntry)
      .expect("the map's entry");
    assert!(
      entry
        .children_with_tokens()
        .any(|element| element.kind() == K::FatArrow),
      "the entry keeps its `=>`"
    );
    assert_eq!(
      kinds(&entry).last(),
      Some(&K::IntValue),
      "the entry keeps its value"
    );
    let members = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .count();
    assert_eq!(members, 2, "`b` stays a field of `I`");
  }

  /// A skip inside a block stops at the block's `}`, with its `(` still open, so nothing after the
  /// `}` is lexed in the block's mode and then again outside it: under a produce-event budget of
  /// one event for each lexeme, and one more, the text reads to its end. The `(` is read by its
  /// own production, which leaves the block's `}` and reports its `)` missing in front of it.
  #[test]
  fn a_skip_inside_a_block_reads_nothing_past_the_blocks_brace() {
    let text = "input I { a: T = [const { 1 (2 } -2] }";
    let limits = LosslessLimits::default().with_max_produce_events(lexemes(text) + 1);
    let answer = read_with(&Lossless::with_limits(limits), text);
    assert_eq!(
      answer.reports, 2,
      "two reports, at the `(` and the `)` missing at the `}}`"
    );
    let list = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      .expect("the list");
    assert_eq!(kinds(&list), [K::ConstBlock, K::IntValue]);
    let last = list.children().last().expect("the list's second element");
    assert_eq!(
      last.text().to_string(),
      "-2",
      "lexed once, outside the block"
    );
  }

  /// A missing operand inside a block leaves the delimiter its production reads next: a map entry
  /// its `=>`, and the member loop its `,`. So the entries after it are read, and the definition
  /// goes on.
  #[test]
  fn a_missing_operand_in_a_block_leaves_the_delimiter_its_production_owns() {
    for text in [
      "input I { a: T = const { map!{ => 1, 2 => 3 } } b: Int }",
      "input I { a: T = const { map!{ 1 => , 2 => 3 } } b: Int }",
    ] {
      let answer = read(text);
      assert_eq!(
        answer.reports, 1,
        "{text}: one report, at the missing operand"
      );
      let entries = answer
        .tree
        .descendants()
        .filter(|node: &SyntaxNode| node.kind() == K::MapEntry)
        .count();
      assert_eq!(entries, 2, "{text}");
      let members = answer
        .tree
        .descendants()
        .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
        .count();
      assert_eq!(members, 2, "{text}: `b` stays a field of `I`");
    }
  }

  /// A skip inside a block stops in front of a `=>`, which only a map entry reads: junk after an
  /// entry's key leaves the entry its arrow, and the entries after it are read.
  #[test]
  fn a_skip_inside_a_block_leaves_a_map_entry_its_arrow() {
    let text = "input I { a: T = const { map!{ 1 @ => 3, 4 => 5 } } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "one report, at the `@`");
    let entries = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::MapEntry)
      .count();
    assert_eq!(entries, 2);
    let members = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .count();
    assert_eq!(members, 2, "`b` stays a field of `I`");
  }

  /// An operator that dangles in front of a map entry's `=>` is reported once, at the `=>`, where
  /// its operand is missing: the entry keeps its arrow, and the entries after it are read.
  #[test]
  fn an_operator_dangling_in_front_of_a_map_entrys_arrow_is_reported_at_the_arrow() {
    let text = "input I { a: T = const { map!{ 1 + => 3, 4 => 5 } } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "one report, at the `=>`");
    let arrow = text.find("=>").expect("the arrow");
    let errors = lent(&Lossless::new(), text);
    assert_eq!(
      errors.first().map(|(_, span)| span.clone()),
      Some(arrow..arrow + 2),
      "{errors:?}"
    );
    let entries = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::MapEntry)
      .count();
    assert_eq!(entries, 2);
    let members = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .count();
    assert_eq!(members, 2, "`b` stays a field of `I`");
  }

  // ── Recovery inside an expression ─────────────────────────────────────────────────────────

  /// The kinds of `node`'s children, its nodes' and its tokens', trivia left out.
  fn significant(node: &SyntaxNode) -> Vec<K> {
    node
      .children_with_tokens()
      .map(|element| element.kind())
      .filter(|kind| {
        !matches!(
          kind,
          K::Space | K::Tab | K::Newline | K::Comma | K::Comment | K::Bom
        )
      })
      .collect()
  }

  /// The first node of `kind` in `tree`, in document order.
  fn first_of(tree: &SyntaxNode, kind: K) -> SyntaxNode {
    tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == kind)
      .unwrap_or_else(|| panic!("no {kind:?} in the tree"))
  }

  /// A missing operand where a term stands, in front of an operator, after an operator or after a
  /// prefix one, is reported once and builds nothing: the operator after the hole is the
  /// expression's own, and so is junk in front of it, which stops at the operator.
  #[test]
  fn a_missing_operand_is_one_report_and_the_operators_stay_the_expressions() {
    for (inside, shape) in [
      ("* 2", vec![K::Asterisk, K::IntValue]),
      (
        "1 + * 2",
        vec![K::IntValue, K::Plus, K::Asterisk, K::IntValue],
      ),
      ("- * 2", vec![K::Minus, K::Asterisk, K::IntValue]),
      (
        "1 + @ * 2",
        vec![K::IntValue, K::Plus, K::Error, K::Asterisk, K::IntValue],
      ),
      ("1 +", vec![K::IntValue, K::Plus]),
      ("-", vec![K::Minus]),
    ] {
      let text = format!("input I {{ a: T = const {{ {inside} }} b: Int }}");
      let answer = read(&text);
      assert_eq!(answer.reports, 1, "{text}: one report");
      let block = first_of(&answer.tree, K::ConstBlock);
      assert_eq!(
        significant(&block),
        [K::Name, K::LBrace, K::Expression, K::RBrace],
        "{text}: the block closes on its own brace"
      );
      assert_eq!(
        significant(&first_of(&block, K::Expression)),
        shape,
        "{text}"
      );
      let members = answer
        .tree
        .descendants()
        .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
        .count();
      assert_eq!(members, 2, "{text}: `b` stays a field of `I`");
    }
  }

  /// An operator that dangles in front of the delimiter its production reads next leaves that
  /// delimiter where it stands: a list its `,`, a parenthesis its `)`, and a map entry its `=>`.
  /// One report, at the delimiter.
  #[test]
  fn a_dangling_operator_leaves_the_delimiter_its_production_reads() {
    for (inside, owner, shape) in [
      (
        "[1 +, 2]",
        K::ListValue,
        vec![
          K::LBracket,
          K::Expression,
          K::Separator,
          K::Expression,
          K::RBracket,
        ],
      ),
      (
        "(1 +)",
        K::ParenValue,
        vec![K::LParen, K::Expression, K::RParen],
      ),
      (
        "map!{ 1 + => 2 }",
        K::MapEntry,
        vec![K::Expression, K::FatArrow, K::Expression],
      ),
    ] {
      let text = format!("input I {{ a: T = const {{ {inside} }} b: Int }}");
      let answer = read(&text);
      assert_eq!(answer.reports, 1, "{text}: one report");
      let node = first_of(&answer.tree, owner);
      assert_eq!(significant(&node), shape, "{text}");
      assert_eq!(
        significant(&first_of(&node, K::Expression)),
        [K::IntValue, K::Plus],
        "{text}: the operand the operator dangles behind"
      );
    }
  }

  /// A parenthesis left open by the block's `}` holds its whole expression, reports its `)`
  /// missing there, and leaves the `}` to the block.
  #[test]
  fn an_unclosed_parenthesis_of_operators_leaves_the_block_its_brace() {
    let text = "input I { a: T = const { (1 + 2 } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1);
    let block = first_of(&answer.tree, K::ConstBlock);
    assert_eq!(
      significant(&block),
      [K::Name, K::LBrace, K::Expression, K::RBrace]
    );
    let paren = first_of(&block, K::ParenValue);
    assert_eq!(significant(&paren), [K::LParen, K::Expression]);
    assert_eq!(
      significant(&first_of(&paren, K::Expression)),
      [K::IntValue, K::Plus, K::IntValue]
    );
  }

  /// The block's mode across the `>` and the `<` that stand around it, each text pinned as it
  /// falls, the three read before any is asserted, so that a moved one reports them all. Every
  /// report below is made by a recovery rule the block's expression does not change: the
  /// definitions', the type arguments', the typed forms', and the block's end test, list and skip.
  ///
  /// - **A `<` left open on a definition's header, outside any block.** A definition's parameter
  ///   list reads every name as a parameter and reports and takes any other token, so it runs on
  ///   through the next definition's head, `input I { a: u32 = const { 8 >`, read out of the
  ///   block's mode: the `>>` is two closers, and the first closes the list. The block is never
  ///   entered, so its `>>` is never read as one shift: eight reports, no block and no shift.
  /// - **An object's `}` inside a block clears the count of open `<` its field left,** so the `>>`
  ///   after it is one shift. Two reports, both at that `}`: the type arguments' missing `>`, which
  ///   a `}` closing a block around them ends, and the typed form's missing body after them.
  /// - **A `>>` that a `<` is open across is two closers,** and the next block starts its count at
  ///   zero, so its `>>` is one shift. Three reports in the first block, not one: the `8`, which
  ///   begins no type argument; the second `>`, at which the typed form finds no body, and which
  ///   the form then takes behind it, since nothing around it reads a `>`; and the `1`, a member of
  ///   the list with no `,` before it. One report would need the `8` to be a type argument and the
  ///   lone `>` to be no mistake, and the grammar has neither.
  #[test]
  fn a_shift_is_read_by_the_count_of_open_angles_the_block_holds() {
    /// The code every report below carries.
    const UNEXPECTED: &str = "smear::syntax::unexpected-token";

    let mut seen: Vec<String> = Vec::new();
    let mut held = true;

    let text = "scalar S<T\ninput I { a: u32 = const { 8 >> 1 } }";
    let answer = read(text);
    let blocks = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::ConstBlock)
      .count();
    let shifts = answer
      .tree
      .descendants_with_tokens()
      .filter(|element| element.kind() == K::Shr)
      .count();
    // The scalar's parameters, left open, end in front of the input object, an item's head, with
    // their `>` reported missing at its `{`; the input object is then read whole, its block and
    // its shift with it.
    held &= (answer.reports, blocks, shifts) == (1, 1, 1);
    seen.push(format!(
      "{text:?}: {} reports, {blocks} blocks, {shifts} shifts",
      answer.reports
    ));

    // The object's `}` is at 37.
    let text = "input I { a: T = const { { a: Box<u8 } >> 1 } }";
    let answer = read(text);
    let errors = lent(&Lossless::new(), text);
    let expression = significant(&first_of(
      &first_of(&answer.tree, K::ConstBlock),
      K::Expression,
    ));
    held &= answer.reports == 2
      && errors
        == [
          (UNEXPECTED.to_string(), 37..38),
          (UNEXPECTED.to_string(), 37..38),
        ]
      && expression == [K::ObjectValue, K::Shr, K::IntValue];
    seen.push(format!(
      "{text:?}: {} reports {errors:?}, the block's expression {expression:?}",
      answer.reports
    ));

    // The `8` is at 34, the second `>` at 37 and the `1` at 39.
    let text = "input I { a: T = const { [Box<u8, 8 >> 1] } b: U = const { 1 >> 1 } }";
    let answer = read(text);
    let errors = lent(&Lossless::new(), text);
    let blocks: Vec<SyntaxNode> = answer
      .tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::ConstBlock)
      .collect();
    let first_shifts = blocks.first().map(|block| {
      block
        .descendants_with_tokens()
        .filter(|element| element.kind() == K::Shr)
        .count()
    });
    let second = blocks
      .get(1)
      .map(|block| significant(&first_of(block, K::Expression)));
    held &= answer.reports == 3
      && errors
        == [
          (UNEXPECTED.to_string(), 34..35),
          (UNEXPECTED.to_string(), 37..38),
          (UNEXPECTED.to_string(), 39..40),
        ]
      && blocks.len() == 2
      && first_shifts == Some(0)
      && second.as_deref() == Some(&[K::IntValue, K::Shr, K::IntValue][..]);
    seen.push(format!(
      "{text:?}: {} reports {errors:?}, {} blocks, {first_shifts:?} shifts in the first, the \
       second's expression {second:?}",
      answer.reports,
      blocks.len()
    ));

    assert!(held, "{}", seen.join("\n"));
  }

  /// A block left open after an operator runs to the brace that balances it, as an unclosed object
  /// does: the rest of the type's body is read inside the block, and the type's own brace is the
  /// block's, so the type is left open at the end of input.
  #[test]
  fn a_block_left_open_after_an_operator_runs_to_the_brace_that_balances_it() {
    let text = "input I { a: u32 = const { 1 +\n  b: u32\n}\n";
    let answer = read(text);
    let block = first_of(&answer.tree, K::ConstBlock);
    let last = text.rfind('}').expect("the type's brace");
    let range = block.text_range();
    assert_eq!(
      usize::from(range.end()),
      last + 1,
      "{text}: the block takes the brace that balances it"
    );
    assert_eq!(answer.reports, 3, "{text}: as it falls");
  }

  /// A block of operators in a list, cut short after an operator: one report, and after the block
  /// the comma is trivia, out of the mode, and `2` is the list's second element.
  #[test]
  fn the_mode_is_off_after_a_block_that_ends_on_a_dangling_operator() {
    let text = "input I { a: [Int] = [const { 1 + }, 2] }";
    let answer = read(text);
    assert_eq!(answer.reports, 1);
    let list = first_of(&answer.tree, K::ListValue);
    assert_eq!(
      list
        .children_with_tokens()
        .map(|element| element.kind())
        .collect::<Vec<K>>(),
      [
        K::LBracket,
        K::ConstBlock,
        K::Comma,
        K::Space,
        K::IntValue,
        K::RBracket
      ],
      "{text}"
    );
  }

  // ── Recovery inside a block, by what each production owns ─────────────────────────────────

  /// The aggregate a member stands in, the kind of the member's node, and how it is written: the
  /// member a hole stands in front of, which recovery at the hole must leave to its aggregate.
  type Later = Option<(K, K, &'static str)>;

  /// The 34 holes inside a block, each written `@`, with the member after the hole where one
  /// stands. Each stands in `input I { a : T = … }`, see [`at_hole`].
  const HOLES: &[(&str, Later)] = &[
    ("const { 1 @ }", None),
    ("const { @ 1 }", None),
    ("const { ( 1 @ ) }", None),
    ("const { ( @ 1 ) }", None),
    (
      "const { [ 1 @ , 2 ] }",
      Some((K::ListValue, K::Expression, "2")),
    ),
    ("const { [ 1 , @ 2 ] }", None),
    (
      "const { set!{ 1 @ , 2 } }",
      Some((K::SetValue, K::Expression, "2")),
    ),
    ("const { set @ {1} }", None),
    (
      "const { map!{ 1 @ => 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ @ 1 => 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ 1 => 2 @ , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ 1 => @ 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { { a : 1 @ , c : 2 } }",
      Some((K::ObjectValue, K::ObjectField, "c : 2")),
    ),
    (
      "const { { a @ : 1 , c : 2 } }",
      Some((K::ObjectValue, K::ObjectField, "c : 2")),
    ),
    (
      "const { { a : @ 1 , c : 2 } }",
      Some((K::ObjectValue, K::ObjectField, "c : 2")),
    ),
    ("const { { @ a : 1 } }", None),
    ("const { Url ( 1 @ ) }", None),
    (
      "const { P { x : 1 @ , y : 2 } }",
      Some((K::TypedObjectValue, K::ObjectField, "y : 2")),
    ),
    ("const { Box < i32 @ > ( 1 ) }", None),
    ("const { Box < @ i32 > ( 1 ) }", None),
    ("const { Box < [ i32 @ ] > ( 1 ) }", None),
    ("const { Box < i32 > @ ( 1 ) }", None),
    ("const { const { 1 @ } }", None),
    ("const { a @ :: c }", None),
    ("const { a :: @ c }", None),
    (
      "const { map!{ 1 => [ 2 @ ] , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ 1 => ( 2 @ ) , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ 1 => { a : 2 @ } , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ ( 1 @ ) => 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ [ 1 @ ] => 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { map!{ Box < i32 @ > ( 1 ) => 2 , 3 => 4 } }",
      Some((K::MapValue, K::MapEntry, "3 => 4")),
    ),
    (
      "const { [ ( 1 @ ) , 2 ] }",
      Some((K::ListValue, K::Expression, "2")),
    ),
    (
      "const { [ { a : 1 @ } , 2 ] }",
      Some((K::ListValue, K::Expression, "2")),
    ),
    ("const { ( [ 1 @ ] ) }", None),
  ];

  /// The eighteen tokens a hole is filled with, a `{ }` one of them, so the junk holds a `}` only
  /// behind its `{`.
  const JUNK: &[&str] = &[
    "1", "x", ",", "=>", "(", ")", "[", "]", "{ }", "{", ":", "+", "<", ">", "::", "!", "$", "~",
  ];

  /// `hole` filled with `junk`, an empty one taking the hole and its space away, as the default of
  /// a field `zz` follows, and a scalar after the input.
  ///
  /// A `,` stands between the block and `zz`: a comma is a separator only to a lexer in a block's
  /// mode, so a lexer still in the mode after the block's `}` shows as a separator outside it.
  fn at_hole(hole: &str, junk: &str) -> String {
    let value = if junk.is_empty() {
      hole.replacen("@ ", "", 1)
    } else {
      hole.replacen('@', junk, 1)
    };
    format!("input I {{ a : T = {value} , zz : Int }}\nscalar S")
  }

  /// Whether `junk` at `hole` closes a bracket the hole stands inside, which it did not open.
  fn closes_what_it_did_not_open(hole: &str, junk: &str) -> bool {
    let opener = match junk {
      ")" => "(",
      "]" => "[",
      ">" => "<",
      _ => return false,
    };
    let before = &hole[..hole.find('@').expect("a hole")];
    let mut open: Vec<&str> = Vec::new();
    for token in before.split(' ') {
      match token {
        "(" | "[" | "<" | "{" | "set!{" | "map!{" => open.push(token),
        ")" | "]" | ">" | "}" => {
          open.pop();
        }
        _ => {}
      }
    }
    open.contains(&opener)
  }

  /// The byte of the `}` that balances the `{` at `open`, counting braces alone, if one does.
  fn balancing_brace(text: &str, open: usize) -> Option<usize> {
    let mut depth = 0usize;
    for (at, byte) in text.bytes().enumerate().skip(open) {
      match byte {
        b'{' => depth += 1,
        b'}' => {
          depth -= 1;
          if depth == 0 {
            return Some(at);
          }
        }
        _ => {}
      }
    }
    None
  }

  /// The falsifier for recovery inside a block, reduced to runs of none or one token: the 34 holes,
  /// each filled from its alphabet of eighteen.
  ///
  /// 1. For every text, each block's node ends at the `}` its own braces give it, counting braces
  ///    alone from its `{`, and the lexer is out of the block's mode after it: no separator stands
  ///    outside a block.
  /// 2. Where the junk's braces balance, which is every token of the alphabet but the lone `{`,
  ///    `zz` is a field and `S` a scalar.
  /// 3. At the eighteen holes in front of a later member, for junk that leaves no `[` or `{` open,
  ///    closes nothing it did not open and holds no `<`, the later member is a node of its
  ///    aggregate. An unclosed `(` is in the family.
  #[test]
  fn recovery_inside_a_block_keeps_the_boundary_and_the_later_member() {
    let mut texts = 0usize;
    let mut later = 0usize;
    for (hole, member) in HOLES {
      for junk in core::iter::once("").chain(JUNK.iter().copied()) {
        let text = at_hole(hole, junk);
        let answer = read(&text);
        texts += 1;
        // 1. The block's braces, and the mode after them.
        for block in answer
          .tree
          .descendants()
          .filter(|node: &SyntaxNode| node.kind() == K::ConstBlock)
        {
          let own = block
            .descendants_with_tokens()
            .filter_map(|element| element.into_token())
            .find(|token| token.kind() == K::LBrace)
            .unwrap_or_else(|| panic!("{text}: a block with no `{{`"));
          let closer = balancing_brace(&text, usize::from(own.text_range().start()))
            .unwrap_or_else(|| panic!("{text}: no brace balances the block's"));
          assert_eq!(
            usize::from(block.text_range().end()),
            closer + 1,
            "{text}: the block at {:?} ends at a `}}` its braces do not give it",
            block.text_range()
          );
        }
        for token in answer
          .tree
          .descendants_with_tokens()
          .filter_map(|element| element.into_token())
          .filter(|token| token.kind() == K::Separator)
        {
          assert!(
            token
              .parent_ancestors()
              .any(|node: SyntaxNode| node.kind() == K::ConstBlock),
            "{text}: a separator at {:?} outside every block",
            token.text_range()
          );
        }
        // 2. What follows the block, where the junk's braces balance.
        if junk != "{" {
          assert!(
            answer.tree.descendants().any(|node: SyntaxNode| {
              node.kind() == K::InputValueDefinition
                && node.text().to_string().trim().starts_with("zz")
            }),
            "{text}: `zz` is no field"
          );
          assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
        }
        // 3. The later member, for the family that can keep it.
        if let Some((aggregate, kind, written)) = member
          && !matches!(junk, "[" | "{" | "<")
          && !closes_what_it_did_not_open(hole, junk)
        {
          later += 1;
          assert!(
            answer.tree.descendants().any(|node: SyntaxNode| {
              node.kind() == *aggregate
                && node.children().any(|child: SyntaxNode| {
                  child.kind() == *kind && child.text().to_string().trim() == *written
                })
            }),
            "{text}: `{written}` is no member of its {aggregate:?}"
          );
        }
      }
    }
    assert_eq!(texts, 34 * 19);
    assert!(later >= 18 * 12, "only {later} texts held the later member");
  }

  /// The defect rows the falsifier does not reach: junk of two tokens in a map's key, a
  /// parenthesis inside a list that a map entry's value holds, a list in a map's key that never
  /// closes, a group in the junk after a set's member, type arguments that meet an entry's `=>`, a
  /// list type that meets the arguments' `>`, and a collection with no `{`. Each keeps the
  /// definition and the field after it, and what the row names.
  #[test]
  fn each_defect_inside_a_block_keeps_the_definition_and_what_its_row_names() {
    /// The entries of the first map in `tree`, each as it is written.
    fn entries(tree: &SyntaxNode) -> Vec<String> {
      tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == K::MapValue)
        .expect("a map")
        .children()
        .filter(|node: &SyntaxNode| node.kind() == K::MapEntry)
        .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
        .collect()
    }
    /// How many fields the input holds.
    fn fields(tree: &SyntaxNode) -> usize {
      tree
        .descendants()
        .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
        .count()
    }
    for (row, text, names) in [
      // `2` is junk after the key, `3` is read on to the `=>`, and the entry keeps both halves.
      (
        "A2",
        "input I { a: T = const { map!{ 1 2 3 => 4 } } b: Int }",
        &["1 2 3 => 4"][..],
      ),
      // The parenthesis leaves the list its `]` and the map its `,`.
      (
        "A4",
        "input I { a: T = const { map!{ 1 => [(2], 3 => 4 } } b: Int }",
        &["1 => [(2]", "3 => 4"][..],
      ),
      // The list leaves the entry its `=>`.
      (
        "A5",
        "input I { a: T = const { map!{ [1 => 2, 3 => 4 } } b: Int }",
        &["[1 => 2", "3 => 4"][..],
      ),
    ] {
      let answer = read(text);
      assert_eq!(
        fields(&answer.tree),
        2,
        "{row} {text}: `b` stays a field of `I`"
      );
      assert_eq!(entries(&answer.tree), names, "{row} {text}");
    }

    // The type arguments, and a type missing in them, leave the entry its `=>`. After a lone `<` a
    // comma is trivia and no separator, until a `>` or a brace, so what follows the entry's value
    // up to the next `=>` is the entry's and no entry of its own: the lexer's rule, and no row's.
    let answer = read("input I { a: T = const { map!{ Box< => 1, 2 => 3 } } b: Int }");
    assert_eq!(fields(&answer.tree), 2, "A9: `b` stays a field of `I`");
    assert_eq!(
      entries(&answer.tree).first().map(String::as_str),
      Some("Box< => 1, 2"),
      "A9: {:?}",
      entries(&answer.tree)
    );
    let answer = read("input I { a: T = const { map!{ x < 1 => 2, 3 => 4 } } b: Int }");
    assert_eq!(fields(&answer.tree), 2, "A10: `b` stays a field of `I`");
    assert!(
      entries(&answer.tree)
        .first()
        .is_some_and(|entry| entry.starts_with("x < 1 => 2")),
      "A10: {:?}",
      entries(&answer.tree)
    );

    // The list type leaves the arguments their `>`, and the typed value its `(1)`.
    let answer = read("input I { a: T = const { Box<[i32 >(1) } b: Int }");
    assert_eq!(fields(&answer.tree), 2, "A11: `b` stays a field of `I`");
    let typed = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::TypedValue)
      .expect("A11: the typed value keeps its body");
    assert_eq!(typed.text().to_string(), "Box<[i32 >(1)", "A11");

    // After a member and the junk behind it, a `{` is read as an object, so its `}` is its own and
    // the set keeps the member after it.
    let answer = read("input I { a: T = const { set!{ 1 ! {} , 2 } } b: Int }");
    assert_eq!(fields(&answer.tree), 2, "A8: `b` stays a field of `I`");
    let members: Vec<String> = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::SetValue)
      .expect("A8: the set")
      .children()
      .filter(|node: &SyntaxNode| node.kind() == K::Expression)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(
      members.last().map(String::as_str),
      Some("2"),
      "A8: {members:?}"
    );

    // `set!` with no `{` is a form with no body, and the block goes on.
    let answer = read("input I { a: T = const { set! 1 } b: Int }");
    assert_eq!(fields(&answer.tree), 2, "A14: `b` stays a field of `I`");
    let set = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::SetValue)
      .expect("A14: the set");
    assert_eq!(set.text().to_string().trim(), "set!", "A14");
  }

  /// Outside a block, a run after a value at a member position leaves the next member's name, which
  /// a `:` follows, and a map entry an expression stands in ends where its `=>` is missing rather
  /// than unwinding the definition, a key's group that never closes stopping in front of the
  /// entry's `=>`. What main keeps is kept.
  #[test]
  fn a_run_outside_a_block_keeps_the_next_member_and_entry() {
    /// The direct children of kind `kind` of the first node of kind `parent`, each as written.
    fn members(tree: &SyntaxNode, parent: K, kind: K) -> Vec<String> {
      tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == parent)
        .unwrap_or_else(|| panic!("no {parent:?}"))
        .children()
        .filter(|node: &SyntaxNode| node.kind() == kind)
        .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
        .collect()
    }
    // After a member's default, in an object, and in a directive's arguments.
    let answer = read("input I { a: T = 1 + b: Int }");
    assert_eq!(answer.reports, 1, "A25: one report, at the `+`");
    assert_eq!(
      members(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition
      ),
      ["a: T = 1 +", "b: Int"]
    );
    let answer = read("input I { a: T = { a: 1 + b: 2 } zz: Int }");
    assert_eq!(answer.reports, 1, "A25: one report, at the `+`");
    assert_eq!(
      members(&answer.tree, K::ObjectValue, K::ObjectField),
      ["a: 1", "b: 2"]
    );
    let answer = read("input I { a: T @d(x: 1 + y: 2) zz: Int }");
    assert_eq!(answer.reports, 1, "A25: one report, at the `+`");
    assert_eq!(
      members(&answer.tree, K::Arguments, K::Argument),
      ["x: 1", "y: 2"]
    );

    // The map keeps the entry after the junk, and `b` stays a field.
    for (row, text) in [
      ("A26", "input I { a: T = map!{ 1 => 2 () 3 => 4 } b: Int }"),
      ("A27", "input I { a: T = map!{ (1 => 2 3 => 4 } b: Int }"),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{row} {text}: one report, at the `(`");
      let entries = members(&answer.tree, K::MapValue, K::MapEntry);
      assert_eq!(
        entries.last().map(String::as_str),
        Some("3 => 4"),
        "{row} {text}: {entries:?}"
      );
      assert_eq!(
        members(
          &answer.tree,
          K::InputFieldsDefinition,
          K::InputValueDefinition
        )
        .len(),
        2,
        "{row} {text}: `b` stays a field of `I`"
      );
    }
  }

  /// A run in place of a member's value, an operator's token where the value would be, leaves the
  /// next member's name to the member loop, as a run after the value does: after a member's `=`,
  /// in an object and in a directive's arguments. The member after it is kept, as main keeps it.
  #[test]
  fn a_run_in_place_of_a_members_value_leaves_the_next_member() {
    for (text, parent, kind, written) in [
      (
        "input I { a: T = + b: Int }",
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        "b: Int",
      ),
      (
        "input I { a: T = { a: + b: 2 } zz: Int }",
        K::ObjectValue,
        K::ObjectField,
        "b: 2",
      ),
      (
        "input I { a: T @d(x: + y: 2) zz: Int }",
        K::Arguments,
        K::Argument,
        "y: 2",
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}: one report, at the `+`");
      let members: Vec<String> = answer
        .tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == parent)
        .unwrap_or_else(|| panic!("{text}: no {parent:?}"))
        .children()
        .filter(|node: &SyntaxNode| node.kind() == kind)
        .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
        .collect();
      assert_eq!(
        members.last().map(String::as_str),
        Some(written),
        "{text}: {members:?}"
      );
    }
  }

  /// The direct children of kind `kind` of the first node of kind `parent` in `tree`, each as it
  /// is written.
  fn members_of(tree: &SyntaxNode, parent: K, kind: K) -> Vec<String> {
    tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == parent)
      .unwrap_or_else(|| panic!("no {parent:?}"))
      .children()
      .filter(|node: &SyntaxNode| node.kind() == kind)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect()
  }

  /// A `(` a run reads as an operand is closed by its `)` through a brace it opened after it, and
  /// the read goes on to that brace's own `}`: in `( { x: 1 ) }` the group ends with the brace. So
  /// the definition's `}` stays the definition's and the member after the run is a member of `I`,
  /// as main keeps it, whose skip counts every pair in one depth.
  #[test]
  fn a_group_closed_inside_its_brace_ends_with_the_brace() {
    let text = "input I { a: T = 1 + ( { x: 1 ) } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "one report, at the `+`");
    assert_eq!(
      members_of(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition
      ),
      ["a: T = 1 + ( { x: 1 ) }", "b: Int"]
    );
    let fields = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::InputFieldsDefinition)
      .expect("the input's fields");
    assert_eq!(
      fields.text().to_string(),
      &text["input I ".len()..],
      "`I` ends at its own `}}`"
    );
  }

  /// Whether the first node of kind `kind` in `tree` runs to the end of `text` and ends on a `}`:
  /// the definition whose members it holds closes at its own brace.
  fn closes_at_the_end(tree: &SyntaxNode, kind: K, text: &str) -> bool {
    closes_in_front_of(tree, kind, text, "")
  }

  /// Whether the first node of kind `kind` in `tree` ends on a `}` with nothing behind it in
  /// `text` but `after`: the definition whose members it holds closes at its own brace, in front
  /// of what `after` writes.
  fn closes_in_front_of(tree: &SyntaxNode, kind: K, text: &str, after: &str) -> bool {
    tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == kind)
      .is_some_and(|node: SyntaxNode| {
        let written = node.text().to_string();
        written.ends_with('}')
          && text
            .strip_suffix(after)
            .is_some_and(|text: &str| text.ends_with(written.as_str()))
      })
  }

  /// The direct child nodes of `node`, each as its kind and as it is written.
  fn child_nodes(node: &SyntaxNode) -> Vec<(K, String)> {
    node
      .children()
      .map(|child: SyntaxNode| (child.kind(), child.text().to_string().trim().to_string()))
      .collect()
  }

  /// The error diagnostics of `text` read as a type-system document, each as its span.
  fn error_spans(text: &str) -> Vec<Range<usize>> {
    parse_type_system_document(text)
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span())
      .collect()
  }

  /// The errors the lossless layer lends a sink for `text` under `layer`, in the order it lends
  /// them, each as its code and its primary span.
  fn lent(layer: &Lossless, text: &str) -> Vec<(String, Range<usize>)> {
    let mut errors: Vec<GraphqlxLosslessErrorValue<&str>> = Vec::new();
    let _ = layer
      .type_system_document(text, &mut errors)
      .expect("short enough for a tree");
    errors
      .iter()
      .map(|error| {
        let span = error.primary().span();
        (
          error.code().as_str().to_string(),
          span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
        )
      })
      .collect()
  }

  /// A member position of a run, `OPERAND` standing where its operand does: the node of the list
  /// the run stands in, the kind of that list's members and how the member written after the run
  /// reads, and the node of the definition's members and what the text writes after it, in front
  /// of which the definition closes at its own brace.
  type AtAMember = (&'static str, K, K, &'static str, K, &'static str);

  /// The five member positions of a run: after a member's default and in its place, after a
  /// default between a field's parentheses, after an object field's value, and after a directive
  /// argument's. The lists of the third and the fifth close with `)`.
  const AT_A_MEMBER: [AtAMember; 5] = [
    (
      "input I { a: T = 1 + OPERAND b: Int }",
      K::InputFieldsDefinition,
      K::InputValueDefinition,
      "b: Int",
      K::InputFieldsDefinition,
      "",
    ),
    (
      "input I { a: T = + OPERAND b: Int }",
      K::InputFieldsDefinition,
      K::InputValueDefinition,
      "b: Int",
      K::InputFieldsDefinition,
      "",
    ),
    (
      "type T { f(a: T = 1 + OPERAND b: Int): Int g: Int }",
      K::ArgumentsDefinition,
      K::InputValueDefinition,
      "b: Int",
      K::FieldsDefinition,
      "",
    ),
    (
      "input I { a: T = { a: 1 + OPERAND b: 2 } zz: Int }",
      K::ObjectValue,
      K::ObjectField,
      "b: 2",
      K::InputFieldsDefinition,
      "",
    ),
    (
      "input I { a: T @d(x: 1 + OPERAND y: 2) zz: Int }",
      K::Arguments,
      K::Argument,
      "y: 2",
      K::InputFieldsDefinition,
      "",
    ),
  ];

  /// Three member positions whose list closes with `)`: after a default between a field's
  /// parentheses, after a directive argument's value inside a definition, and after one on a
  /// definition's header, where the definition after it is kept as well.
  const IN_PARENTHESES: [AtAMember; 3] = [
    (
      "type T { f(a: T = 1 + OPERAND zz: Int): Int g: Int }",
      K::ArgumentsDefinition,
      K::InputValueDefinition,
      "zz: Int",
      K::FieldsDefinition,
      "",
    ),
    (
      "input I { a: T @d(x: 1 + OPERAND y: 2) zz: Int }",
      K::Arguments,
      K::Argument,
      "y: 2",
      K::InputFieldsDefinition,
      "",
    ),
    (
      "type T @d(x: 1 + OPERAND y: 2) { f: Int } scalar S",
      K::Arguments,
      K::Argument,
      "y: 2",
      K::FieldsDefinition,
      " scalar S",
    ),
  ];

  /// `operand` at each of `positions`: the run's report is the only one, the list the run stands
  /// in holds two members, the second of them the one written after the run, and the definition
  /// closes at its own brace.
  fn leaves_the_next_member_at(operand: &str, positions: &[AtAMember]) {
    for &(template, list, kind, next, closes, after) in positions {
      let text = template.replace("OPERAND", operand);
      let answer = read(&text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      let kept = members_of(&answer.tree, list, kind);
      assert_eq!(kept.len(), 2, "{text}: {kept:?}");
      assert_eq!(
        kept.last().map(String::as_str),
        Some(next),
        "{text}: {kept:?}"
      );
      assert!(
        closes_in_front_of(&answer.tree, closes, &text, after),
        "{text}: the definition closes at its own brace"
      );
    }
  }

  /// `operand` at each of [`AT_A_MEMBER`]'s positions, as [`leaves_the_next_member_at`] reads it.
  fn leaves_the_next_member(operand: &str) {
    leaves_the_next_member_at(operand, &AT_A_MEMBER);
  }

  /// An operand a run reads at a member position leaves the member after the run to the member
  /// loop, whatever the operand is, and the definition closes at its own brace: a path or a
  /// variable whose name is missing or is the next member's; a failure inside a bracket; a list or
  /// type arguments left open; an operator's `>` inside a list; a `)` that closes its `(` through a
  /// brace; nested runs; and a block. At all five member positions: a list or type arguments left
  /// open inside an argument list stop at the next argument's name, as they do everywhere else.
  ///
  /// A `(` left open, alone or as a typed value's, stops at the next member's name only where the
  /// list closes with `}`. Where it closes with `)` the `(` reads on to the list's own `)`, as
  /// main's skip reads a `(`: `a_parenthesis_left_open_reads_on_to_the_lists_own_closer`.
  #[test]
  fn a_run_leaves_the_next_member() {
    for operand in [
      "~",
      "~::",
      "^::",
      "..::..::",
      "c::",
      "$",
      "{ x: ~ }",
      "{ x 1 }",
      "[~ c]",
      "Url(~)",
      "P{ x: ~ }",
      "Box<~>(1)",
      "map!{ ~ => 1 }",
      "set!",
      "Box<",
      "[c",
      "[1 + 2 >> 3",
      "( { x: 1 ) }",
      "{ x: 1 + { q: ~ } bad: ~ }",
      "Box<[i32>(1)",
      "c < d",
      "const { 2 }",
    ] {
      leaves_the_next_member(operand);
    }
    let in_braces = [AT_A_MEMBER[0], AT_A_MEMBER[1], AT_A_MEMBER[3]];
    for operand in ["(c", "Url(c"] {
      leaves_the_next_member_at(operand, &in_braces);
    }
  }

  /// No operator's token closes a bracket a run opened: a `>`, alone or half of a `>>`, closes only
  /// type arguments that are the innermost thing open. So a list, a parenthesis or type arguments
  /// left open still stop at the next member's name, a parenthesis in a list that closes with `)`
  /// too, since a `>` that closes nothing is a closer astray.
  #[test]
  fn no_operators_token_closes_a_bracket_of_a_run() {
    for operand in ["[1 + 2 >> 3", "(1 >> 2", "[c > d", "Box<[i32 >> 2"] {
      leaves_the_next_member(operand);
    }
  }

  /// A brace a run's operand opens is read to the `}` that balances it, whatever stands between: a
  /// closer of another kind is that brace's junk, and what was opened inside the brace closes with
  /// it. So the member after the run stays a member, and a list's element after it stays an
  /// element. See also `a_group_closed_inside_its_brace_ends_with_the_brace`.
  #[test]
  fn a_run_reads_a_brace_to_its_own_closer() {
    for operand in ["{ x: 1 ) y: 2 }", "P { x: [1 }", "set!{ ( }"] {
      leaves_the_next_member(operand);
    }
    let text = "input I { a: T = [1 + { x: (1 } 5] zz: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    let list = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      .expect("the list");
    assert_eq!(
      child_nodes(&list),
      [
        (K::IntValue, String::from("1")),
        (K::Error, String::from("+")),
        (K::Error, String::from("{ x: (1 }")),
        (K::IntValue, String::from("5")),
      ],
      "{text}: `5` is an element"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );
  }

  /// A value that follows an operand the run read whole ends the run, as one that follows a scalar
  /// does, so in a list or a set it is the next element. A map's case is in
  /// `the_runs_keep_what_follows_them`.
  #[test]
  fn a_run_ends_at_a_value_behind_a_closed_operand() {
    let text = "input I { a: T = [1 + { x: ~ } c 5] b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    let list = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      .expect("the list");
    assert_eq!(
      child_nodes(&list),
      [
        (K::IntValue, String::from("1")),
        (K::Error, String::from("+")),
        (K::Error, String::from("{ x: ~ }")),
        (K::EnumValue, String::from("c")),
        (K::IntValue, String::from("5")),
      ],
      "{text}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );

    let text = "input I { a: T = set!{ 1 + [~] c } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    let set = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::SetValue)
      .expect("the set");
    assert_eq!(
      child_nodes(&set),
      [
        (K::IntValue, String::from("1")),
        (K::Error, String::from("+")),
        (K::Error, String::from("[~]")),
        (K::EnumValue, String::from("c")),
      ],
      "{text}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );
  }

  /// A map entry's key that a run stands in leaves the entry its `=>` at every depth its group has
  /// open outside a brace, so the entry keeps its value and the entries after it are read.
  #[test]
  fn a_key_leaves_its_arrow_at_every_depth() {
    for (text, first) in [
      (
        "input I { a: T = map!{ 1 ((2 => 3 4 => 5 } b: Int }",
        "1 ((2 => 3",
      ),
      (
        "input I { a: T = map!{ ([2 => 3 4 => 5 } b: Int }",
        "([2 => 3",
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      assert_eq!(
        members_of(&answer.tree, K::MapValue, K::MapEntry),
        [first, "4 => 5"],
        "{text}"
      );
      assert!(
        closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
        "{text}"
      );
    }
  }

  /// A closer the run did not open ends it, inside a list or a parenthesis of its own too, and is
  /// its owner's: an argument list and a typed value close on their own `)`. Where the list's `]`
  /// meets a `(` the run left open, the list closes there, and its owner reads what follows it.
  #[test]
  fn a_run_stops_at_a_closer_it_did_not_open() {
    for (text, owner, written) in [
      (
        "input I { a: T @d(x: 1 + [c) zz: Int }",
        K::Arguments,
        "(x: 1 + [c)",
      ),
      (
        "input I { a: T = Url(1 + [c) zz: Int }",
        K::TypedValue,
        "Url(1 + [c)",
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      let node = answer
        .tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == owner)
        .unwrap_or_else(|| panic!("{text}: no {owner:?}"));
      assert_eq!(
        node.text().to_string(),
        written,
        "{text}: it ends at its own `)`"
      );
      let fields = members_of(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition,
      );
      assert_eq!(fields.len(), 2, "{text}: {fields:?}");
      assert_eq!(
        fields.last().map(String::as_str),
        Some("zz: Int"),
        "{text}: {fields:?}"
      );
    }

    let text = "input I { a: T = [1 + (2 3] 4] zz: Int }";
    let answer = read(text);
    let fields = members_of(
      &answer.tree,
      K::InputFieldsDefinition,
      K::InputValueDefinition,
    );
    assert_eq!(
      fields.last().map(String::as_str),
      Some("zz: Int"),
      "{text}: {fields:?}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );
  }

  /// A scalar and a complete path among a run's operands are the values they are, so they keep
  /// their trees: a number is a number wherever it stands, the one a `-` begins among them, and a
  /// rooted or a qualified path is an `EnumValue` between the operators' `Error`s.
  #[test]
  fn a_scalar_and_a_complete_path_stay_the_values_they_are() {
    for (text, parent, expected) in [
      (
        "input I { a: T = [1 << 2, 3] }",
        K::ListValue,
        &[K::IntValue, K::Error, K::IntValue, K::IntValue][..],
      ),
      (
        "input I { a: T = [1, <<2>>, 3] }",
        K::ListValue,
        &[K::IntValue, K::Error, K::IntValue, K::Error, K::IntValue][..],
      ),
      (
        "input I { a: u32 = 256 >> 4 }",
        K::InputValueDefinition,
        &[
          K::DefinitionTypePath,
          K::DefaultValue,
          K::Error,
          K::IntValue,
        ][..],
      ),
      (
        "input I { a: u32 = HOUR-1 }",
        K::InputValueDefinition,
        &[K::DefinitionTypePath, K::DefaultValue, K::IntValue][..],
      ),
      (
        "input I { a: T = 2 * ~::HOUR + c::d b: Int }",
        K::InputValueDefinition,
        &[
          K::DefinitionTypePath,
          K::DefaultValue,
          K::Error,
          K::EnumValue,
          K::Error,
          K::EnumValue,
        ][..],
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      let node = answer
        .tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == parent)
        .unwrap_or_else(|| panic!("{text}: no {parent:?}"));
      assert_eq!(kinds(&node), expected, "{text}");
    }
  }

  /// Every operand in brackets, and a variable, is one `Error` that holds no node, reported by no
  /// one since the run reported once: a typed value, a typed object, a list, a set, a map, an
  /// object, a typed value with type arguments and a variable, each in front of the next member.
  #[test]
  fn an_operand_in_brackets_is_one_error() {
    for (expression, operand) in [
      ("2 * Seconds(30)", "Seconds(30)"),
      ("1 + P { x: 1 }", "P { x: 1 }"),
      ("1 + [1 2]", "[1 2]"),
      ("1 + set!{ 1 }", "set!{ 1 }"),
      ("1 + map!{ 1 => 2 }", "map!{ 1 => 2 }"),
      ("1 + { x: 1 }", "{ x: 1 }"),
      ("1 + Box<i32>(1)", "Box<i32>(1)"),
      ("1 + $v", "$v"),
    ] {
      let text = format!("input I {{ a: T = {expression} b: Int }}");
      let answer = read(&text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      let member = answer
        .tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
        .expect("the first member");
      let last = member.children().last().expect("the member's last node");
      assert_eq!(last.kind(), K::Error, "{text}");
      assert_eq!(last.text().to_string().trim(), operand, "{text}");
      assert_eq!(
        last.children().count(),
        0,
        "{text}: the `Error` holds no node"
      );
      assert!(
        closes_at_the_end(&answer.tree, K::InputFieldsDefinition, &text),
        "{text}"
      );
      assert_eq!(
        members_of(
          &answer.tree,
          K::InputFieldsDefinition,
          K::InputValueDefinition
        )
        .last()
        .map(String::as_str),
        Some("b: Int"),
        "{text}"
      );
    }
  }

  /// A `const { … }` block among a run's operands is read as a block, in the block's mode: it is a
  /// `ConstBlock`. So a number refused right in front of its `}` leaves that `}` to the block, as it
  /// would not outside the mode, where the refusal takes the brace, and the member after the run is
  /// kept.
  #[test]
  fn a_block_among_a_runs_operands_is_read_as_a_block() {
    let text = "input I { a: T = 1 + const { 2 } b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    let member = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .expect("the first member");
    assert_eq!(
      kinds(&member),
      [
        K::DefinitionTypePath,
        K::DefaultValue,
        K::Error,
        K::ConstBlock
      ],
      "{text}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );

    let text = "input I { a: T = 1 + const { 2.} b: Int }";
    let answer = read(text);
    assert!(
      answer
        .tree
        .descendants()
        .any(|node: SyntaxNode| node.kind() == K::ConstBlock),
      "{text}: the block"
    );
    let fields = members_of(
      &answer.tree,
      K::InputFieldsDefinition,
      K::InputValueDefinition,
    );
    assert_eq!(fields.len(), 2, "{text}: {fields:?}");
    assert_eq!(
      fields.last().map(String::as_str),
      Some("b: Int"),
      "{text}: {fields:?}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}"
    );
  }

  /// A run takes each token once and gives none back. It asks about no name inside a brace, so a
  /// run whose operand nests braces sixteen deep reads to its end under a produce-event budget of
  /// one event for each lexeme and one more, as `run_texts`'s two-deep text does. Where it asks
  /// about the names behind a `(` left open, a name and what follows it are read once more, so
  /// three such names read to the end under three events for each lexeme.
  #[test]
  fn a_run_reads_no_token_twice() {
    let mut nested = String::from("{ q: ~ }");
    for _ in 0..15 {
      nested = format!("{{ x: 1 + {nested} bad: ~ }}");
    }
    for text in [
      String::from("input I { a: T = 1 + { x: 1 + { q: ~ } bad: ~ } b: Int }"),
      format!("input I {{ a: T = 1 + {nested} b: Int }}"),
    ] {
      let limits = LosslessLimits::default().with_max_produce_events(lexemes(&text) + 1);
      let answer = read_with(&Lossless::with_limits(limits), &text);
      assert_eq!(answer.reports, 1, "{text}: the run's report alone");
      assert!(
        closes_at_the_end(&answer.tree, K::InputFieldsDefinition, &text),
        "{text}: read to its end"
      );
    }

    let text = "input I { a: T = 1 + (c d b: Int }";
    let limits = LosslessLimits::default().with_max_produce_events(3 * lexemes(text));
    let answer = read_with(&Lossless::with_limits(limits), text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    assert_eq!(
      members_of(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition
      ),
      ["a: T = 1 + (c d", "b: Int"],
      "{text}"
    );
  }

  /// What a run spends on its brackets is linear in what it takes: a closer asks a count of its
  /// kind and never searches what is open. So a hundred thousand pairs inside one brace, each of
  /// which opens an entry, a `(` or the `<` behind a name, and closes nothing, read in linear time,
  /// where a search of the open entries for each closer would take five thousand million steps.
  #[test]
  fn a_run_matches_its_brackets_in_linear_time() {
    const PAIRS: usize = 100_000;
    for pair in ["( ] ", "a < ] "] {
      let text = format!(
        "input I {{ a: T = 1 + {{ {} }} b: Int }}",
        pair.repeat(PAIRS)
      );
      let answer = read(&text);
      assert_eq!(answer.reports, 1, "{pair:?}: the run's report alone");
      let fields = members_of(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition,
      );
      assert_eq!(fields.len(), 2, "{pair:?}");
      assert_eq!(
        fields.last().map(String::as_str),
        Some("b: Int"),
        "{pair:?}"
      );
    }
  }

  /// The texts that hold a run, as each was written: a leading operator, a `~` operand, a name with
  /// a gap of 1 024 spaces before its `:`, a `~::` path, a brace, a list left open, a map entry,
  /// and a brace nested in a brace.
  fn run_texts() -> Vec<String> {
    let gap = " ".repeat(1024);
    vec![
      String::from("input I { a: T = + b: Int }"),
      String::from("input I { a: T = 1 + ~ b: Int }"),
      format!("input I {{ a: T = 1 + b{gap}: Int }}"),
      String::from("input I { a: T = 1 + ~:: b: Int }"),
      String::from("input I { a: T = 1 + { x: ~ } b: Int }"),
      String::from("input I { a: T = 1 + [1 + 2 >> 3 b: Int }"),
      String::from("input I { a: T = map!{ 1 => + { x: ~ } next => 4 } }"),
      String::from("input I { a: T = 1 + { x: 1 + { q: ~ } bad: ~ } b: Int }"),
    ]
  }

  /// The runs of `run_texts` outside a block keep what main keeps: one report, at the run's
  /// first token, and the member or the entry the text writes after the run. In `1 + ~` the `~` is
  /// one `Error`; in `1 + [1 + 2 >> 3` the run is two, its operator's and its list's, and the
  /// definition closes at its own brace.
  #[test]
  fn the_runs_keep_what_follows_them() {
    let gap = " ".repeat(1024);
    let texts = run_texts();
    let expected: [(K, K, [String; 2]); 8] = [
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [String::from("a: T = +"), String::from("b: Int")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [String::from("a: T = 1 + ~"), String::from("b: Int")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [String::from("a: T = 1 +"), format!("b{gap}: Int")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [String::from("a: T = 1 + ~::"), String::from("b: Int")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [String::from("a: T = 1 + { x: ~ }"), String::from("b: Int")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [
          String::from("a: T = 1 + [1 + 2 >> 3"),
          String::from("b: Int"),
        ],
      ),
      (
        K::MapValue,
        K::MapEntry,
        [String::from("1 => + { x: ~ }"), String::from("next => 4")],
      ),
      (
        K::InputFieldsDefinition,
        K::InputValueDefinition,
        [
          String::from("a: T = 1 + { x: 1 + { q: ~ } bad: ~ }"),
          String::from("b: Int"),
        ],
      ),
    ];
    for (text, (parent, kind, members)) in texts.iter().zip(expected) {
      let at = text.find('+').expect("the run's first token");
      let report = at..at + 1;
      assert_eq!(error_spans(text), [report], "{text}: one report");
      let answer = read(text);
      assert_eq!(members_of(&answer.tree, parent, kind), members, "{text}");
      assert!(
        closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
        "{text}: the definition closes at its own brace"
      );
    }

    let text = "input I { a: T = 1 + ~ b: Int }";
    let member = read(text)
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .expect("the first member");
    assert_eq!(
      child_nodes(&member)
        .into_iter()
        .filter(|(kind, _)| *kind == K::Error)
        .map(|(_, written)| written)
        .collect::<Vec<String>>(),
      ["+", "~"],
      "{text}: the `~` is one `Error`"
    );

    let text = "input I { a: T = 1 + [1 + 2 >> 3 b: Int }";
    let member = read(text)
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .expect("the first member");
    assert_eq!(
      child_nodes(&member)
        .into_iter()
        .filter(|(kind, _)| *kind == K::Error)
        .map(|(_, written)| written)
        .collect::<Vec<String>>(),
      ["+", "[1 + 2 >> 3"],
      "{text}"
    );
  }

  /// What reaches no run reads as it did. An executable document's type arguments and a variable's
  /// default at the end of input first err where the input ends; a `set!` with no `{` inside a
  /// block, under a nesting ceiling the two braces around it fill, is refused at the `{` it is
  /// missing and not at the depth; and a module the executable root refuses holds an enum value and
  /// an object, no typed form.
  #[test]
  fn the_inputs_that_hold_no_run_read_as_before() {
    for (text, first) in [
      // The `<` unclosed, as the syntactic layer reports it.
      (
        "query Q($v: Box<",
        "query Q($v: Box<".len() - 1.."query Q($v: Box<".len(),
      ),
      (
        "query Q($v: T = ~",
        "query Q($v: T = ~".len().."query Q($v: T = ~".len(),
      ),
    ] {
      let errors: Vec<Range<usize>> = parse_executable_document(text)
        .diagnostics()
        .iter()
        .filter(|diagnostic| diagnostic.severity() == Severity::Error)
        .map(|diagnostic| diagnostic.span())
        .collect();
      assert_eq!(errors.first(), Some(&first), "{text}: {errors:?}");
    }

    let text = "input I { a: T = const { set! } b: Int }";
    let errors = lent(
      &Lossless::with_limits(LosslessLimits::with_max_nesting_depth(2)),
      text,
    );
    assert_eq!(
      errors.first(),
      Some(&(String::from("smear::syntax::unexpected-token"), 30..31)),
      "{text}: {errors:?}"
    );
    assert!(
      !errors
        .iter()
        .any(|(code, _)| code == "smear::syntax::nesting-limit"),
      "{text}: {errors:?}"
    );

    let text = "mod M { input I { a: T = [P { x: 1 }] } }";
    let tree: SyntaxNode = parse_executable_document(text).syntax();
    let list = tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      .expect("the list");
    assert_eq!(kinds(&list), [K::EnumValue, K::ObjectValue], "{text}");
  }

  /// Each text of `run_texts`, cut at every token boundary behind the run's first token: the
  /// first error lent is the run's report at that token, and each after it is an owner's, an
  /// unclosed delimiter or the end of input where the owner needed more. What the run leaves open
  /// is no report of its own.
  #[test]
  fn a_run_cut_anywhere_is_its_own_first_error() {
    for text in run_texts() {
      let at = text.find('+').expect("the run's first token");
      let boundaries: Vec<usize> = parse_document(&text)
        .syntax()
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
        .map(|token| usize::from(token.text_range().end()))
        .filter(|end| *end > at)
        .collect();
      for cut in boundaries {
        let prefix = &text[..cut];
        let errors = lent(&Lossless::new(), prefix);
        assert_eq!(
          errors.first(),
          Some(&(String::from("smear::syntax::unexpected-token"), at..at + 1)),
          "{prefix}: {errors:?}"
        );
        assert!(
          errors.iter().skip(1).all(|(code, _)| matches!(
            code.as_str(),
            "smear::syntax::unclosed-delimiter" | "smear::syntax::unexpected-end-of-input"
          )),
          "{prefix}: {errors:?}"
        );
      }
    }
  }

  /// The rows where a run keeps less than main, one for each cause, as they stand, so that a change
  /// to the reader is seen. A brace left open reads to the brace that balances it, the
  /// definition's (A). A closer of another kind inside a `[` ends the run in front of it, and its
  /// owner reads it as main does (B). A `]` inside a brace closes no `(`, so after the brace the `(`
  /// takes the argument list's `)` (C). A `)` closes its `(` through a brace, the brace ends the
  /// group, and the `)` after it closes the argument list (D).
  #[test]
  fn the_rows_below_main_keep_what_their_cause_leaves() {
    let text = "input I { a: T = 1 + { x: 1 zz: Int } scalar S";
    let document = top(&read(text).tree);
    assert!(
      !kinds(&document).contains(&K::InputObjectTypeDefinition),
      "{text}: A, the definition is lost"
    );
    assert!(scalars(&document).is_empty(), "{text}: A, and the next one");

    for (text, arguments) in [
      (
        "input I { a: T @d(x: 1 + [1 ) 2] y: 2) zz: Int } scalar S",
        &["x: 1"][..],
      ),
      (
        "input I { a: T @d(x: 1 + ( { ) ) ( ( } ) y: 2) zz: Int } scalar S",
        &["x: 1"][..],
      ),
      (
        "input I { a: T @d(x: 1 + ( { ] }) zz: Int } scalar S",
        &["x: 1", "zz: Int"][..],
      ),
    ] {
      let answer = read(text);
      assert_eq!(
        members_of(&answer.tree, K::Arguments, K::Argument),
        arguments,
        "{text}"
      );
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
    }
    for text in [
      "input I { a: T @d(x: 1 + [1 ) 2] y: 2) zz: Int } scalar S",
      "input I { a: T @d(x: 1 + ( { ) ) ( ( } ) y: 2) zz: Int } scalar S",
      "input I { a: T = [1 + [1 ) 2] 5] zz: Int } scalar S",
    ] {
      let fields = members_of(
        &read(text).tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition,
      );
      assert_eq!(
        fields.last().map(String::as_str),
        Some("zz: Int"),
        "{text}: B and D keep the member after the owner"
      );
    }
    let text = "input I { a: T @d(x: 1 + ( { ] }) zz: Int } scalar S";
    assert_eq!(
      members_of(
        &read(text).tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition
      )
      .len(),
      1,
      "{text}: C, `zz` is the list's"
    );

    let text = "input I { a: T = [1 + [1 ) 2] 5] zz: Int } scalar S";
    let answer = read(text);
    let list = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      .expect("the list");
    assert_eq!(
      child_nodes(&list),
      [
        (K::IntValue, String::from("1")),
        (K::Error, String::from("+")),
        (K::Error, String::from("[1")),
        (K::Error, String::from(")")),
        (K::IntValue, String::from("2")),
      ],
      "{text}: B, the list closes on its `]`"
    );
    assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
  }

  /// A group the text closes, in a member list that closes with `)`, is read whole: a name inside
  /// it is the group's, and its own `)` closes it, so the list closes at its own `)` and what
  /// follows the list is its owner's. In `type T @d(x: 1 + (a: 2)) { f: Int }` the directive keeps
  /// its one argument, with the run's two `Error`s behind it, and the field after the header is a
  /// field of `T`. And six such groups, one in a typed value, one inside another and two with a
  /// list around or inside, each in front of the next member of three lists that close with `)`:
  /// the member is the list's second, and the definition closes at its own brace. A typed value's
  /// group between a field's parentheses keeps the argument definition after it and the field after
  /// the field.
  #[test]
  fn a_group_that_closes_is_read_whole_where_the_list_closes_with_a_parenthesis() {
    let text = "type T @d(x: 1 + (a: 2)) { f: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 1, "{text}: the run's report alone");
    let at = text.find('+').expect("the run's first token");
    let report = at..at + 1;
    assert_eq!(
      error_spans(text),
      [report],
      "{text}: at the run's first token"
    );
    let arguments = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::Arguments)
      .expect("the directive's arguments");
    assert_eq!(
      child_nodes(&arguments),
      [
        (K::Argument, String::from("x: 1")),
        (K::Error, String::from("+")),
        (K::Error, String::from("(a: 2)")),
      ],
      "{text}"
    );
    assert_eq!(
      members_of(&answer.tree, K::FieldsDefinition, K::FieldDefinition),
      ["f: Int"],
      "{text}"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::FieldsDefinition, text),
      "{text}: `T` ends at its own `}}`"
    );

    for operand in [
      "(a: 2)",
      "(1 a: 2)",
      "Url(a: 2)",
      "(a: (b: 2))",
      "[(a: 2)]",
      "([a: 2])",
    ] {
      leaves_the_next_member_at(operand, &IN_PARENTHESES);
    }

    let text = "type T { f(a: T = 1 + P(k: 2) zz: Int): Int g: Int }";
    leaves_the_next_member_at("P(k: 2)", &IN_PARENTHESES[..1]);
    assert_eq!(
      members_of(&read(text).tree, K::FieldsDefinition, K::FieldDefinition)
        .last()
        .map(String::as_str),
      Some("g: Int"),
      "{text}: `g` is a field of `T`"
    );
  }

  /// Where the list of members closes with `)`, a `(` the run's junk never closes, with no closer
  /// astray in it, reads on to the list's own `)`, as main's skip reads a `(`. Inside a
  /// definition's braces main's skip finds no end there and falls back a token at a time, so main
  /// keeps the next argument and the field behind the list. The run keeps neither: `y` is inside
  /// the group, and `zz` is read as an argument of the list, which then meets the definition's `}`.
  #[test]
  fn a_parenthesis_left_open_reads_on_to_the_lists_own_closer() {
    let text = "input I { a: T @d(x: 1 + ( [ [ y: 2) zz: Int }";
    let answer = read(text);
    assert_eq!(
      answer.reports, 2,
      "{text}: the run's report, and the list's `)` missing at the `}}`"
    );
    assert_eq!(
      members_of(&answer.tree, K::Arguments, K::Argument),
      ["x: 1", "zz: Int"],
      "{text}"
    );
    assert_eq!(
      members_of(
        &answer.tree,
        K::InputFieldsDefinition,
        K::InputValueDefinition
      )
      .len(),
      1,
      "{text}: `zz` is no field of `I`"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}: `I` ends at its own `}}`"
    );
  }

  /// Where the list of members closes with `}`, the next member's name still ends a `(` of the run,
  /// closed or not: a `)` the run leaves behind is a stray to such a list and costs it no member,
  /// and the stop is what keeps the member behind a `(` left open. So a group the text closes is
  /// cut at the name inside it: what follows is a field `a` with no type and a stray `)`, three
  /// reports where main makes one, and `b` and `I` are kept.
  #[test]
  fn a_name_inside_a_parenthesis_still_ends_it_where_the_list_closes_with_a_brace() {
    let text = "input I { a: T = 1 + (a: 2) b: Int }";
    let answer = read(text);
    assert_eq!(answer.reports, 3, "{text}");
    let fields = answer
      .tree
      .descendants()
      .find(|node: &SyntaxNode| node.kind() == K::InputFieldsDefinition)
      .expect("the input's fields");
    assert_eq!(
      child_nodes(&fields),
      [
        (K::InputValueDefinition, String::from("a: T = 1 + (")),
        (K::InputValueDefinition, String::from("a: 2")),
        (K::Error, String::from(")")),
        (K::InputValueDefinition, String::from("b: Int")),
      ],
      "{text}"
    );
    let typeless = fields.children().nth(1).expect("the field `a: 2`");
    assert!(
      !kinds(&typeless).contains(&K::DefinitionTypePath),
      "{text}: the field `a` has no type"
    );
    assert!(
      closes_at_the_end(&answer.tree, K::InputFieldsDefinition, text),
      "{text}: `I` ends at its own `}}`"
    );
  }

  /// A type's arguments that meet the end of input in an executable document ask for no first type
  /// there, as a schema's do and as the syntactic layer's: the first error is the `<` unclosed. A
  /// variable's type, a type condition, a directive's name, an operation's parameter and its
  /// `where` clause.
  #[test]
  fn an_executable_documents_type_arguments_at_the_end_are_the_angle_unclosed() {
    for text in [
      "query Q($v: Box<",
      "query Q { ... on Box<",
      "query Q @d<",
      "query Q<T = Box<",
      "query Q<T> where T: Box<",
    ] {
      let errors: Vec<Range<usize>> = parse_executable_document(text)
        .diagnostics()
        .iter()
        .filter(|diagnostic| diagnostic.severity() == Severity::Error)
        .map(|diagnostic| diagnostic.span())
        .collect();
      assert_eq!(
        errors.first(),
        Some(&(text.len() - 1..text.len())),
        "{text}: {errors:?}"
      );
    }
  }

  /// A module the executable root refuses is still read, in the grammar that root's constant
  /// positions read, as main read it: no typed form, no block and no run of an expression reaches
  /// the recovery tree, at a member's default or in a directive's arguments, in a definition, a
  /// field's arguments, an extension or a module inside the module; a list keeps an enum value
  /// and an object apart; and a type's arguments at the end of input report their `<` unclosed.
  #[test]
  fn a_module_the_executable_root_refuses_reads_as_the_executable_document_does() {
    for text in [
      "mod M { input I { a: T = [P { x: 1 }] } }",
      "mod M { input I { a: T = Url(1) } }",
      "mod M { input I { a: T = const { 1 } } }",
      "mod M { type T { f(a: X = [P { x: 1 }]): Int } }",
      "mod M { scalar S @d(x: Box<i32>(1)) }",
      "mod M { extend scalar S @d(x: P { x: 1 }) }",
      "mod M { mod N { input I { a: T = [P { x: 1 }] } } }",
    ] {
      let tree: SyntaxNode = parse_executable_document(text).syntax();
      assert_eq!(
        tree.text().to_string(),
        text,
        "{text}: the tree spells its text"
      );
      let schema_only: Vec<String> = tree
        .descendants()
        .filter(|node: &SyntaxNode| {
          matches!(
            node.kind(),
            K::TypedObjectValue | K::TypedValue | K::ConstBlock | K::Expression
          )
        })
        .map(|node: SyntaxNode| format!("{:?} {}", node.kind(), node.text()))
        .collect();
      assert!(schema_only.is_empty(), "{text}: {schema_only:?}");
      if let Some(list) = tree
        .descendants()
        .find(|node: &SyntaxNode| node.kind() == K::ListValue)
      {
        let items: Vec<K> = list
          .children()
          .map(|node: SyntaxNode| node.kind())
          .collect();
        assert_eq!(items, [K::EnumValue, K::ObjectValue], "{text}");
      }
    }

    // No run reads on after a default: the member ends at its value, as main's does.
    let text = "mod M { input I { a: T = 1 + 2 b: Int } }";
    let tree: SyntaxNode = parse_executable_document(text).syntax();
    let fields: Vec<String> = tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::InputValueDefinition)
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect();
    assert_eq!(fields, ["a: T = 1", "b: Int"], "{text}");

    // The module is refused first, and then the `<` unclosed.
    let text = "mod M { type T { f: Box<";
    let errors: Vec<Range<usize>> = parse_executable_document(text)
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span())
      .collect();
    assert_eq!(errors.first(), Some(&(0..3)), "{text}: {errors:?}");
    assert_eq!(
      errors.get(1),
      Some(&(text.len() - 1..text.len())),
      "{text}: {errors:?}"
    );
  }

  // ── A list on a definition's header that has lost its `)`: smear issue #295 ─────────────────

  /// The definitions and extensions that are direct children of the document, each as it is
  /// written.
  fn definitions(tree: &SyntaxNode) -> Vec<String> {
    top(tree)
      .children()
      .filter(|node: &SyntaxNode| {
        matches!(
          node.kind(),
          K::ScalarTypeDefinition
            | K::ObjectTypeDefinition
            | K::InterfaceTypeDefinition
            | K::UnionTypeDefinition
            | K::EnumTypeDefinition
            | K::InputObjectTypeDefinition
            | K::SchemaDefinition
            | K::DirectiveDefinition
            | K::ScalarTypeExtension
            | K::ObjectTypeExtension
        )
      })
      .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
      .collect()
  }

  /// A list on a header that has lost its `)` ends in front of its owner's body, where the `}`
  /// that balances the body's `{` is written and the end of input or the start of a definition
  /// stands behind it: one report, at the `{`, the definition built with its member, and the next
  /// definition read. On each owner that reads a body, and behind another argument, a list or an
  /// object.
  #[test]
  fn a_headers_list_that_lost_its_closer_leaves_the_owners_body() {
    for (text, arguments, kept) in [
      (
        "type T @d(x: 1 { f: Int } scalar S",
        &["x: 1"][..],
        &["type T @d(x: 1 { f: Int }", "scalar S"][..],
      ),
      (
        "interface N @d(x: 1 { f: Int } scalar S",
        &["x: 1"][..],
        &["interface N @d(x: 1 { f: Int }", "scalar S"][..],
      ),
      (
        "input I @d(x: 1 { zz: Int } scalar S",
        &["x: 1"][..],
        &["input I @d(x: 1 { zz: Int }", "scalar S"][..],
      ),
      (
        "enum E @d(x: 1 { A B } scalar S",
        &["x: 1"][..],
        &["enum E @d(x: 1 { A B }", "scalar S"][..],
      ),
      (
        "schema @d(x: 1 { query: Q } scalar S",
        &["x: 1"][..],
        &["schema @d(x: 1 { query: Q }", "scalar S"][..],
      ),
      (
        "extend type T @d(x: 1 { f: Int } scalar S",
        &["x: 1"][..],
        &["extend type T @d(x: 1 { f: Int }", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 y: 2 { f: Int } scalar S",
        &["x: 1", "y: 2"][..],
        &["type T @d(x: 1 y: 2 { f: Int }", "scalar S"][..],
      ),
      (
        "type T @d(x: [1 2] { f: Int } scalar S",
        &["x: [1 2]"][..],
        &["type T @d(x: [1 2] { f: Int }", "scalar S"][..],
      ),
      (
        "type T @d(x: { a: 1 } { f: Int } scalar S",
        &["x: { a: 1 }"][..],
        &["type T @d(x: { a: 1 } { f: Int }", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 { f: Int }",
        &["x: 1"][..],
        &["type T @d(x: 1 { f: Int }"][..],
      ),
    ] {
      let at = text.rfind('{').expect("the body's brace");
      let brace = at..at + 1;
      assert_eq!(
        error_spans(text),
        [brace],
        "{text}: one report, at the body's brace"
      );
      let answer = read(text);
      assert_eq!(
        members_of(&answer.tree, K::Arguments, K::Argument),
        arguments,
        "{text}"
      );
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }
  }

  /// Where the owner reads no body a `{` on its header is never its own, and the list reads it as
  /// it always did, as junk: the members inside the group are the list's, and the reports are the
  /// ones the list always made. A scalar, a union, a directive definition, a scalar's extension,
  /// and a scalar in a module, which closes at its own `}`.
  #[test]
  fn an_owner_that_reads_no_body_reads_a_brace_on_its_header_as_before() {
    for (text, list, member, members, reports) in [
      (
        "scalar A @d(x: 1 { a: 1 }",
        K::Arguments,
        K::Argument,
        &["x: 1", "a: 1"][..],
        3,
      ),
      (
        "union U @d(x: 1 { a: 1 }",
        K::Arguments,
        K::Argument,
        &["x: 1", "a: 1"][..],
        3,
      ),
      (
        "extend scalar A @d(x: 1 { a: 1 }",
        K::Arguments,
        K::Argument,
        &["x: 1", "a: 1"][..],
        3,
      ),
      (
        "mod m { scalar A @d(x: 1 { a: 1 } }",
        K::Arguments,
        K::Argument,
        &["x: 1", "a: 1"][..],
        3,
      ),
      (
        "directive @d(a: Int { b: Int }",
        K::ArgumentsDefinition,
        K::InputValueDefinition,
        &["a: Int", "b: Int"][..],
        5,
      ),
    ] {
      let answer = read(text);
      assert_eq!(members_of(&answer.tree, list, member), members, "{text}");
      assert_eq!(answer.reports, reports, "{text}");
    }
    assert!(holds_a_closing_brace(&module(
      &read("mod m { scalar A @d(x: 1 { a: 1 } }").tree,
      "mod m"
    )));
  }

  /// A list on a header that has lost its `)` ends in front of the start of a definition: a keyword
  /// a root restarts at, with a token behind it that is neither a `:` nor a second such keyword.
  /// One report, the `:` the member there would miss, or the unexpected token at a string; the
  /// definition is kept and the next one read. A description's string in front of the keyword is
  /// that definition's, and `extend` with the keyword of what it extends is one start, so what
  /// follows is the extension the text writes. The token behind the keyword is read across any
  /// trivia, blanks and comments alike.
  #[test]
  fn a_headers_list_that_lost_its_closer_leaves_the_next_definition() {
    for (text, kept) in [
      (
        "type T @d(x: 1 scalar S",
        &["type T @d(x: 1", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 scalar  S",
        &["type T @d(x: 1", "scalar  S"][..],
      ),
      (
        "type T @d(x: 1 scalar # c\nS",
        &["type T @d(x: 1", "scalar # c\nS"][..],
      ),
      (
        "scalar A @d(x: 1 scalar S",
        &["scalar A @d(x: 1", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 { f: Int } type U { g: Int }",
        &["type T @d(x: 1 { f: Int }", "type U { g: Int }"][..],
      ),
      (
        "type T @d(x: 1 \"doc\" scalar S",
        &["type T @d(x: 1", "\"doc\" scalar S"][..],
      ),
      (
        "type T @d(x: 1 extend type U { g: Int } scalar S",
        &["type T @d(x: 1", "extend type U { g: Int }", "scalar S"][..],
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}");
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }
  }

  /// A directive definition's arguments end at a described member's name where a definition starts
  /// there, asked behind the description as an undescribed member's name is: the description stays
  /// the member's, the definition is kept, and both layers' first error is the `:` the described
  /// member misses, at the definition's name.
  #[test]
  fn a_directive_definitions_arguments_end_at_a_described_members_name() {
    for text in [
      "directive @d(a: Int \"doc\" scalar S",
      "directive @d(a: Int \"doc\"scalar S",
    ] {
      let answer = read(text);
      let tail = text.find("scalar").expect("the scalar");
      assert_eq!(
        definitions(&answer.tree),
        [text[..tail].trim_end(), &text[tail..]],
        "{text}"
      );
      let at = text.rfind('S').expect("the scalar's name");
      assert_eq!(
        error_starts(&parse_at("type-system", text)).first(),
        Some(&at),
        "{text}"
      );
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(at..at + 1),
        "{text}"
      );
    }
  }

  /// A directive definition's two lists end in front of `repeatable` and `on`, by the test the
  /// start of a definition makes of the token behind: the directive definition keeps what it
  /// writes, and the next definition is read.
  #[test]
  fn a_directive_definitions_list_that_lost_its_closer_leaves_its_tail() {
    for (text, kept, reports) in [
      (
        "directive @d(a: Int on FIELD scalar S",
        &["directive @d(a: Int on FIELD", "scalar S"][..],
        1,
      ),
      (
        "directive @d(a: Int = 1 repeatable on FIELD scalar S",
        &["directive @d(a: Int = 1 repeatable on FIELD", "scalar S"][..],
        1,
      ),
      (
        "directive @d(a: Int) @x(y: 1 on FIELD scalar S",
        &["directive @d(a: Int) @x(y: 1 on FIELD", "scalar S"][..],
        1,
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, reports, "{text}");
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }
  }

  /// A list on a header that has lost its `)` also ends in front of a union's members, in front of
  /// the owner's next directive and in front of `where` where the owner reads one, each on its
  /// evidence: the list keeps its own argument and the owner reads the rest. Where the list's `)`
  /// stands behind the `@` or the `=`, or a `:` behind the name after the `@`, the head is the
  /// list's junk, as it always was.
  #[test]
  fn a_headers_list_that_lost_its_closer_leaves_the_members_the_next_directive_and_where() {
    for (text, kept) in [
      (
        "union U @d(x: 1 = A | B scalar S",
        &["union U @d(x: 1 = A | B", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 @e { f: Int } scalar S",
        &["type T @d(x: 1 @e { f: Int }", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 @e(y: 2) @g scalar S",
        &["type T @d(x: 1 @e(y: 2) @g", "scalar S"][..],
      ),
      (
        "type T @d(x: 1 where K: L { f: Int } scalar S",
        &["type T @d(x: 1 where K: L { f: Int }", "scalar S"][..],
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}");
      assert_eq!(
        members_of(&answer.tree, K::Arguments, K::Argument),
        ["x: 1"],
        "{text}"
      );
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }

    for (text, kept, reports) in [
      // `e` is then an argument's name, and the type is lost at its missing `:`.
      (
        "type T @d(x: 1 @e) { f: Int } scalar S",
        &["scalar S"][..],
        2,
      ),
      (
        "union U @d(x: 1 = 2) = A | B",
        &["union U @d(x: 1 = 2) = A | B"][..],
        2,
      ),
      (
        "type T @d(x: 1 @ e: 1) { f: Int }",
        &["type T @d(x: 1 @ e: 1) { f: Int }"][..],
        1,
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, reports, "{text}");
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }
  }

  /// A member, or a directive's name, spelled like a keyword a root restarts at with a token
  /// behind it that may begin that definition is no evidence, wherever the chain reaches it: the
  /// keyword may be a definition's. The list skips its junk as it always did, the owner is lost at
  /// the `:` its next argument misses, and the root reads the definition whole, where the evidence
  /// would have made its keyword a member or a directive, and its name and what follows the
  /// owner's.
  #[test]
  fn a_member_spelled_like_a_definitions_keyword_is_no_evidence() {
    for text in [
      "union U @d(x: 1 = A | enum query { VALUE }",
      "type T @d(x: 1 @a @enum query { VALUE }",
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          written(&tree, K::EnumTypeDefinition),
          ["enum query { VALUE }"],
          "{text} at the {root} root"
        );
      }
    }

    // `directive` stands in the middle of the chain, and `on FIELD` behind its last directive.
    let text = "directive @a(@e @\ndirective @b on FIELD";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::DirectiveDefinition),
        ["directive @b on FIELD"],
        "{text} at the {root} root"
      );
    }
  }

  /// What a look-ahead crosses on its way to its evidence is asked a token at a time, at every
  /// depth, so a definition that begins inside it is no evidence: a keyword inside a directive's
  /// arguments, inside a path's type arguments, on a directive and on a union's member, and inside
  /// the body at the head; and a `)` inside a directive's arguments with a `[` still open in front
  /// of it. The list skips its junk as it always did, and the root reads the definition, where the
  /// evidence would have made it a value, a type argument or a member. In the first two the owner
  /// is itself a scalar, so `S` stands beside it.
  #[test]
  fn a_definition_inside_what_a_look_ahead_crosses_is_no_evidence() {
    for text in [
      "scalar A @d(@e(x:[\nscalar S\n])",
      "scalar A @d(@e<[\nscalar S\n]>",
    ] {
      for (root, tree, _) in at_both_roots(text) {
        let scalars = written(&tree, K::ScalarTypeDefinition);
        assert!(
          scalars.iter().any(|scalar| scalar == "scalar S"),
          "{text} at the {root} root: {scalars:?}"
        );
      }
    }

    for text in [
      "union U @d(x: 1 = A<[\nscalar S\n]>",
      "type T @d(x: 1 { f: Int @deprecated scalar S }",
      "type T @d(x: 1 @e(y: [1) scalar S ])",
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          written(&tree, K::ScalarTypeDefinition),
          ["scalar S"],
          "{text} at the {root} root"
        );
      }
    }

    let text = "enum E @d(x: 1 { A B scalar S } type T { f: Int }";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::ScalarTypeDefinition),
        ["scalar S"],
        "{text} at the {root} root"
      );
      assert_eq!(
        written(&tree, K::ObjectTypeDefinition),
        ["type T { f: Int }"],
        "{text} at the {root} root"
      );
    }
  }

  /// A mixed root reads as an operation a `{` its scan leaves at the root, so a look-ahead finds
  /// nothing where main would read one: at a `{` inside a directive's arguments, at the end of
  /// input behind a body reached through a directive, and behind a body that leaves a bracket open
  /// at its `}`, which hides from main's scan, blind to which closer answers which opener, the
  /// definition behind it. The root reads the operation main reads, and the definition after it.
  #[test]
  fn an_operation_main_reads_behind_a_header_is_no_evidence() {
    for (text, operation) in [
      ("type T @d(@e(x: [\n{ me }\n])", "{ me }"),
      ("type T @d(x: 1 @e @g\n{ me }", "{ me }"),
      ("type T @d(x: 1 @e @g { f(b: 1 } scalar S", "{ f(b: 1 }"),
    ] {
      assert_eq!(
        written(&parse_document(text).syntax(), K::OperationDefinition),
        [operation],
        "{text}"
      );
    }

    let text = "type T @d(x: 1 @e @g { f(b: 1 } scalar S";
    for (root, tree, _) in at_both_roots(text) {
      assert_eq!(
        written(&tree, K::ScalarTypeDefinition),
        ["scalar S"],
        "{text} at the {root} root"
      );
    }
  }

  /// A look-ahead crosses brackets only as deep as the parse has left, and only where each closes
  /// the one open last: the reading that would take its evidence descends a frame for each, where
  /// main scans them flat, and a refusal there ends the document. Inside a directive's arguments,
  /// `}` answers no `[` under the default ceiling, and under a raised one 300 `[` nest past what a
  /// crossing holds; inside a body, `)` answers no `[`. The type-system root lends no refusal, and
  /// both roots read the definition behind as main does, which a refusal would have ended the
  /// document in front of.
  #[test]
  fn a_look_ahead_crosses_no_deeper_than_the_parse_reads() {
    let unpaired = format!("type T @d(x: 1 @e(y: {}1) scalar S", "[ } ".repeat(30));
    let deep = format!(
      "type T @d(x: 1 @e(y: {}1{}) scalar S",
      "[".repeat(300),
      "]".repeat(300)
    );
    let body = format!(
      "type T @d(x: 1 {{ f: Int @x(a: {}1) }} scalar S",
      "[ ) ".repeat(30)
    );
    for (text, limits) in [
      (unpaired, LosslessLimits::default()),
      (deep, LosslessLimits::with_max_nesting_depth(1000)),
      (body, LosslessLimits::default()),
    ] {
      let errors = lent(&Lossless::with_limits(limits), &text);
      assert!(
        !errors
          .iter()
          .any(|(code, _)| code == "smear::syntax::nesting-limit"),
        "{text}: {errors:?}"
      );
      for (root, parse) in [
        ("mixed", parse_document_with_limits(&text, limits)),
        (
          "type-system",
          parse_type_system_document_with_limits(&text, limits),
        ),
      ] {
        assert_eq!(
          written(&parse.syntax(), K::ScalarTypeDefinition),
          ["scalar S"],
          "{text} at the {root} root"
        );
      }
    }
  }

  /// A look-ahead takes at most 256 tokens, trivia among them, from the head it is made at, so what
  /// it lexes and gives back stays a constant there. The case stands five thousand blanks inside
  /// the body it would cross: a look-ahead that crossed them all spent the scan allowance with what
  /// it gave back, so that the list's next skip took one token and `T` was lost. Here it stops at
  /// the cap, finds nothing, and leaves the allowance open, the list skips its junk as main does,
  /// and `T` keeps its field.
  #[test]
  fn a_look_ahead_takes_no_more_than_its_cap() {
    let text = ["type T @d({(x y)", &" ".repeat(5000), "}) { f: Int }"].concat();
    assert_eq!(
      written(&read(&text).tree, K::FieldDefinition),
      ["f: Int"],
      "{text}"
    );
  }

  /// The cap counts from the head: with 246 blanks in front of `f` the look-ahead takes 256
  /// tokens, to the blank in front of `S`, finds `scalar S` behind the body, and the list ends in
  /// front of the body; with 247 it would take a 257th, finds nothing, and the list reads its junk
  /// as main reads it, `f: Int` among its arguments. `S` is a definition either way.
  #[test]
  fn a_look_ahead_finds_its_evidence_up_to_its_cap_and_none_past_it() {
    for (blanks, kept) in [(246, true), (247, false)] {
      let text = ["type T @d(x: 1 {", &" ".repeat(blanks), "f: Int } scalar S"].concat();
      let answer = read(&text);
      let fields = written(&answer.tree, K::FieldDefinition);
      assert_eq!(
        fields.len(),
        usize::from(kept),
        "{blanks} blanks: {fields:?}"
      );
      let arguments = written(&answer.tree, K::Argument);
      assert_eq!(
        arguments.iter().any(|argument| argument == "f: Int"),
        !kept,
        "{blanks} blanks: {arguments:?}"
      );
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{blanks} blanks");
    }
  }

  /// What a look-ahead lexes is no part of the scan allowance. A run of lexer errors inside the
  /// body it crosses is lexed whole and is no token, so the cap does not count it, and a
  /// look-ahead that lexed five thousand of them and was charged for them spent the allowance: the
  /// list's next scan took one token, and `T` was lost. The look-ahead's lexing is counted apart,
  /// so the scan behind it runs as main's, and `T` keeps its field.
  #[test]
  fn a_look_ahead_leaves_the_scan_allowance_to_the_scans() {
    let text = ["type T @d({(x y)", &"?".repeat(5000), "}) { f: Int }"].concat();
    assert_eq!(
      written(&read(&text).tree, K::FieldDefinition),
      ["f: Int"],
      "{text}"
    );
  }

  /// The reading that would take a look-ahead's evidence requests a parser frame at a group's own
  /// opener, and at `set!` or `map!` in front of the `{` it asks for next, and the look-ahead asks
  /// for both. Under a nesting ceiling of one, `@e`'s arguments would take the one frame `@d`'s
  /// leave free, and `set!` would request a second, which ends the document. The list reads as main
  /// reads it, no root is refused, and `S` is a definition at both.
  #[test]
  fn a_look_ahead_asks_for_every_frame_the_reading_would_request() {
    let text = "scalar A @d(] @e(x:set!) scalar S";
    let limits = LosslessLimits::with_max_nesting_depth(1);
    let errors = lent(&Lossless::with_limits(limits), text);
    assert!(
      !errors
        .iter()
        .any(|(code, _)| code == "smear::syntax::nesting-limit"),
      "{text}: {errors:?}"
    );
    for (root, parse) in [
      ("mixed", parse_document_with_limits(text, limits)),
      (
        "type-system",
        parse_type_system_document_with_limits(text, limits),
      ),
    ] {
      let scalars = written(&parse.syntax(), K::ScalarTypeDefinition);
      assert!(
        scalars.iter().any(|scalar| scalar == "scalar S"),
        "{text} at the {root} root: {scalars:?}"
      );
    }
  }

  /// A stop the look-ahead behind an item's keyword meets inside the type arguments is no answer,
  /// and the predicate is the reading it probed, so the parse meets the stop for real and both
  /// layers report it first. Under a nesting ceiling of one the inner `<` is past the ceiling: the
  /// syntactic layer reports `resource-limit` there, and the lossless layer's first error stands at
  /// the same span, not at the outer `<`.
  #[test]
  fn a_stop_inside_the_arguments_a_clause_probes_is_reported_first_by_both_layers() {
    use smear::{
      lexer::{graphqlx::syntactic::SyntacticState, limits::SyntacticLimits},
      parser::graphqlx::{
        GraphQLx,
        ast::Document,
        error::GraphqlxErrors,
        syntactic::{GraphqlxLexer, document},
      },
    };
    use tokora::{Parse as _, Parser};

    for text in [
      "type A = T where T: B fragment<X<Y>>: Z",
      "type A = T where T: B fragment<X<Y>>: Z\nscalar S",
    ] {
      let parsed: Result<Document<&str>, GraphqlxErrors<&str>> = Parser::with_parser::<
        '_,
        GraphqlxLexer<'_, str>,
        Document<&str>,
        GraphqlxErrors<&str>,
        _,
        GraphQLx,
      >(document)
      .parse_str_with_state(
        text,
        SyntacticState::new(SyntacticLimits::with_max_nesting_depth(1)),
      );
      let errors = parsed.expect_err("the inner `<` is past the ceiling");
      let first = errors.iter().next().expect("one error");
      assert_eq!(
        first.code().as_str(),
        "smear::syntax::resource-limit",
        "{text}"
      );
      let theirs = first.primary().span().map(|span| span.start()..span.end());

      let parse = parse_document_with_limits(text, LosslessLimits::with_max_nesting_depth(1));
      let ours = parse
        .diagnostics()
        .iter()
        .find(|diagnostic| diagnostic.severity() == Severity::Error)
        .map(|diagnostic| diagnostic.span());
      assert_eq!(ours, theirs, "{text}: the first error stands at the stop");
    }
  }

  /// A brace inside a header's list stays the list's junk, as it always was, where no evidence of a
  /// body stands behind its `}` or no `}` balances it: the list reads the members around and inside
  /// it, and the definition keeps its own body.
  #[test]
  fn a_brace_inside_a_headers_list_stays_the_lists() {
    for (text, arguments, field, reports) in [
      (
        "type T @d({ a: 1 }) { f: Int } scalar S",
        &["a: 1"][..],
        "f: Int",
        2,
      ),
      (
        "type T @d(x: 1 { a: 1 } y: 2) { f: Int } scalar S",
        &["x: 1", "a: 1", "y: 2"][..],
        "f: Int",
        2,
      ),
      (
        "type T @d(x: 1 { }) { f: Int } scalar S",
        &["x: 1"][..],
        "f: Int",
        2,
      ),
      (
        "type T @d(x: 1 { } } ) { f: Int } scalar S",
        &["x: 1"][..],
        "f: Int",
        3,
      ),
      (
        "type T @d(x: 1 { f: Int ) { g: Int } scalar S",
        &["x: 1", "f: Int"][..],
        "g: Int",
        1,
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, reports, "{text}");
      assert_eq!(
        members_of(&answer.tree, K::Arguments, K::Argument),
        arguments,
        "{text}"
      );
      assert_eq!(
        members_of(&answer.tree, K::FieldsDefinition, K::FieldDefinition),
        [field],
        "{text}"
      );
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
    }
  }

  /// No valid document makes a stop: a member named like a definition's keyword or like a word its
  /// owner reads has its `:` behind it, and a described member is a member.
  #[test]
  fn a_valid_header_reads_as_before() {
    for text in [
      "type T @d(type: 1 input: 2) { f: Int }",
      "directive @d(on: Int repeatable: Int where: Int) on FIELD",
      "directive @d(\"doc\" type: Int) on FIELD",
      "scalar X @extern(lang: \"rust\", type: \"x\")",
    ] {
      let answer = read(text);
      assert!(!answer.errors, "{text}");
      assert_eq!(definitions(&answer.tree), [text], "{text}");
    }
  }

  /// The least produce-event budget under which the parse of `text` is not refused.
  fn least_budget(text: &str) -> usize {
    (0..=4 * lexemes(text))
      .find(|&max| {
        let limits = LosslessLimits::default().with_max_produce_events(max);
        lent(&Lossless::with_limits(limits), text)
          .iter()
          .all(|(code, _)| code.as_str() != "smear::syntax::token-budget")
      })
      .unwrap_or_else(|| panic!("{text} reads under no budget"))
  }

  /// The peek window lexes nothing twice where it meets no end of input across a run of lexer
  /// errors: a header's argument named like a definition's keyword reads under the least
  /// produce-event budget the same text reads under with a name that spells nothing, and so does a
  /// described member of a directive definition, whose name is asked behind its description as an
  /// undescribed member's is, the token behind it read through the window, which retains it with
  /// the lexer errors in front of it. The last text's errors have a `:` behind them. Where a window
  /// meets the end of input across such a run, the parse lexes the run a second time, a known
  /// exception that al8n/tokora#380 tracks.
  #[test]
  fn the_window_lexes_nothing_twice() {
    let text = "scalar X @extern(lang: \"rust\", type: \"x\")";
    let limits = LosslessLimits::default().with_max_produce_events(lexemes(text) + 1);
    assert!(
      !read_with(&Lossless::with_limits(limits), text).errors,
      "{text}"
    );

    for (text, plain, more) in [
      (
        "scalar X @extern(lang: \"rust\", type: \"x\")",
        "scalar X @extern(lang: \"rust\", tipe: \"x\")",
        0,
      ),
      (
        "directive @d(\"doc\" type: Int) on FIELD",
        "directive @d(\"doc\" tipe: Int) on FIELD",
        0,
      ),
      (
        "directive @d(\"doc\" type : Int) on FIELD",
        "directive @d(\"doc\" tipe : Int) on FIELD",
        0,
      ),
      (
        "directive @d(\"doc\" type??: Int) on FIELD scalar S",
        "directive @d(\"doc\" tipe??: Int) on FIELD scalar S",
        0,
      ),
    ] {
      assert_eq!(least_budget(text), least_budget(plain) + more, "{text}");
    }
  }

  /// A list in a member reads as it did: inside a definition's braces a keyword is a member's name,
  /// which loses the definition at its missing `:`, and a `{` is the list's junk.
  #[test]
  fn a_list_in_a_member_reads_as_before() {
    for (text, reports) in [
      ("type T { f: Int @d(x: 1 scalar S", 1),
      ("type T { f(a: Int scalar S", 1),
      ("type T { f: Int @d(x: 1 { g: Int } scalar S", 3),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, reports, "{text}");
      assert!(definitions(&answer.tree).is_empty(), "{text}");
    }
  }

  /// Where a test says nothing the list reads its head as it always did: a keyword at the end of
  /// input, a `{` that nothing balances, and a body with junk behind it.
  #[test]
  fn a_headers_list_reads_as_before_where_no_test_holds() {
    for (text, kept, reports) in [
      ("type T @d(x: 1 scalar", &[][..], 1),
      ("type T @d(x: 1 {", &["type T @d(x: 1 {"][..], 2),
      (
        "type T @d(x: 1 { f: Int",
        &["type T @d(x: 1 { f: Int"][..],
        2,
      ),
      (
        "type T @d(x: 1 { f: Int } junk scalar S",
        &["scalar S"][..],
        3,
      ),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, reports, "{text}");
      assert_eq!(definitions(&answer.tree), kept, "{text}");
    }
  }

  /// A keyword behind a keyword: once the list cannot go on, the first heads an item by its
  /// declaration's own rule, so `type scalar` is an object named `scalar`. The list ends in front
  /// of it, with the `:` its name misses reported at `scalar`, where the syntactic layer reports
  /// it; the object is read bodiless, and the `S` behind it is the root's junk.
  #[test]
  fn a_keyword_behind_a_keyword_heads_an_item_by_its_own_rule() {
    let text = "scalar A @d(x: 1 type scalar S";
    let answer = read(text);
    assert_eq!(answer.reports, 2, "{text}");
    assert_eq!(
      definitions(&answer.tree),
      ["scalar A @d(x: 1", "type scalar"],
      "{text}"
    );
    let at = text.find("scalar S").expect("the second keyword");
    assert_eq!(
      error_starts(&parse_at("type-system", text)).first(),
      Some(&at),
      "{text}"
    );
    assert_eq!(
      syntactic_first(text).map(|(_, span)| span),
      Some(at..at + "scalar".len()),
      "{text}"
    );
  }

  /// In a module a header's list stands one brace deep and still ends in front of its owner's
  /// body: the definition keeps its field, the item behind it is the module's, and the module
  /// closes at its own `}`, which may stand behind the body as its evidence.
  #[test]
  fn a_headers_list_in_a_module_leaves_the_body_to_its_owner() {
    for (text, items) in [
      (
        "mod m { type T @d(x: 1 { f: Int } scalar S }",
        &["scalar S"][..],
      ),
      ("mod m { type T @d(x: 1 { f: Int } }", &[][..]),
    ] {
      let answer = read(text);
      assert_eq!(answer.reports, 1, "{text}");
      assert_eq!(
        members_of(&answer.tree, K::FieldsDefinition, K::FieldDefinition),
        ["f: Int"],
        "{text}"
      );
      let m = module(&answer.tree, "mod m");
      assert_eq!(scalars(&m), items, "{text}");
      assert!(
        holds_a_closing_brace(&m),
        "{text}: `m` closes at its own brace"
      );
    }
  }

  /// A run on a header keeps the definition. A `(` the run leaves open takes the list's `)` and the
  /// argument in front of it, and the list then ends in front of the body; where the run's junk
  /// takes the list's `)`, the definition keeps all it writes.
  #[test]
  fn a_run_on_a_header_keeps_the_definition() {
    for (operand, behind) in [
      ("(c", " y: 2"),
      ("([2", " y: 2"),
      ("Url(c", " y: 2"),
      ("( { ] }", ""),
      ("( { > }", ""),
      ("(1 >> 2", ""),
    ] {
      let text = format!("type T @d(x: 1 + {operand}{behind}) {{ f: Int }} scalar S");
      let answer = read(&text);
      assert_eq!(
        members_of(&answer.tree, K::Arguments, K::Argument),
        ["x: 1"],
        "{text}"
      );
      assert_eq!(
        members_of(&answer.tree, K::FieldsDefinition, K::FieldDefinition),
        ["f: Int"],
        "{text}"
      );
      assert_eq!(scalars(&top(&answer.tree)), ["scalar S"], "{text}");
    }
  }

  /// A directive definition reads no location at the start of a definition: at the head of its
  /// locations and behind a `|` such a keyword is reported as a location missing, at the keyword
  /// and before anything behind it is read, and left to the root where a look-ahead behind that
  /// report finds a definition starting there, across any trivia: the root reads the definition
  /// behind. The first error is where it was, and a valid directive definition makes no report.
  #[test]
  fn a_directive_definition_reads_no_location_at_the_start_of_a_definition() {
    // Each with the token its first error stands at: the `:` its member misses behind the list,
    // and the `on` or the location missing at the keyword.
    for (text, kept, first) in [
      (
        "directive @d(a: Int scalar S",
        &["directive @d(a: Int", "scalar S"][..],
        "S",
      ),
      (
        "directive @d scalar S",
        &["directive @d", "scalar S"][..],
        "scalar",
      ),
      (
        "directive @d on scalar S",
        &["directive @d on", "scalar S"][..],
        "scalar",
      ),
      (
        "directive @d on scalar  S",
        &["directive @d on", "scalar  S"][..],
        "scalar",
      ),
      (
        "directive @d(a: Int repeatable on scalar  S",
        &["directive @d(a: Int repeatable on", "scalar  S"][..],
        "on",
      ),
      (
        "directive @d on FIELD | type U { g: Int }",
        &["directive @d on FIELD |", "type U { g: Int }"][..],
        "type",
      ),
    ] {
      let answer = read(text);
      assert_eq!(definitions(&answer.tree), kept, "{text}");
      let at = text.rfind(first).expect("the first error's token");
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(
          String::from("smear::syntax::unexpected-token"),
          at..at + first.len()
        )),
        "{text}"
      );
    }

    // The keyword's report is made before the look-ahead lexes the character behind it, at the
    // head of the locations and behind a `|` alike.
    for text in [
      "directive @d on scalar?S",
      "directive @d on FIELD | scalar?S",
    ] {
      let at = text.find("scalar").expect("the keyword");
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(
          String::from("smear::syntax::unexpected-token"),
          at..at + "scalar".len()
        )),
        "{text}"
      );
    }

    let text = "directive @d on FIELD | OBJECT scalar S";
    let answer = read(text);
    assert_eq!(answer.reports, 0, "{text}");
    assert_eq!(
      definitions(&answer.tree),
      ["directive @d on FIELD | OBJECT", "scalar S"],
      "{text}"
    );
  }

  /// A location spelled like a keyword is a location misspelled wherever what stands behind it does
  /// not make the two a definition's head, as main reads it: the name is reported, and it stays in
  /// the locations with every location behind it. A `|` behind it lost the locations behind the
  /// `|`, since no definition reads one behind its keyword. Nor does `scalar` read a description's
  /// string, a module's `}` or the definition's own `where`, `schema` a name, `extend` a name that
  /// is no keyword of what it extends, or `directive` a `|`. A name behind `scalar` and `type`
  /// does make a head: the cells above.
  #[test]
  fn a_location_spelled_like_a_keyword_is_one_where_no_definition_heads_there() {
    for (text, location, locations) in [
      ("directive @d on scalar | FIELD", "scalar", "scalar | FIELD"),
      (
        "directive @d on FIELD | scalar | OBJECT",
        "scalar",
        "FIELD | scalar | OBJECT",
      ),
      (
        "directive @d on scalar \"doc\" type U { g: Int }",
        "scalar",
        "scalar",
      ),
      ("directive @d on schema FIELD", "schema", "schema"),
      ("directive @d on extend FIELD", "extend", "extend"),
      (
        "directive @d on directive | FIELD",
        "directive",
        "directive | FIELD",
      ),
      ("mod m { directive @d on scalar }", "scalar", "scalar"),
      (
        "directive @d<A>(x: A) on scalar where A: Node",
        "scalar",
        "scalar",
      ),
    ] {
      assert_eq!(
        written(&read(text).tree, K::DirectiveLocations),
        [locations],
        "{text}"
      );
      let at = text.rfind(location).expect("the location");
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(
          String::from("smear::syntax::unexpected-token"),
          at..at + location.len()
        )),
        "{text}"
      );
    }

    let text = "directive @d on scalar \"doc\" type U { g: Int }";
    let kept = definitions(&read(text).tree);
    assert!(
      kept
        .iter()
        .any(|definition| definition == "\"doc\" type U { g: Int }"),
      "{text}: {kept:?}"
    );
    let text = "mod m { directive @d on scalar }";
    assert_eq!(
      written(&read(text).tree, K::ModDefinition),
      [text],
      "{text}"
    );
    let text = "directive @d<A>(x: A) on scalar where A: Node";
    assert_eq!(
      written(&read(text).tree, K::WhereClause),
      ["where A: Node"],
      "{text}"
    );
  }

  // ── The location rule: a keyword-spelled location decided by heads and headers ────────────

  /// `text` at the root `root` names, `"mixed"` or `"type-system"`, through the doors.
  fn parse_at(root: &str, text: &str) -> Parse {
    let parse = if root == "mixed" {
      parse_document(text)
    } else {
      parse_type_system_document(text)
    };
    assert_eq!(
      parse.syntax().text().to_string(),
      text,
      "{root}: the tree spells its text"
    );
    parse
  }

  /// The counted nodes directly under the document's node, at either root, each as its kind and
  /// as it is written: every node there but an `Error`.
  fn counted(tree: &SyntaxNode) -> Vec<(K, String)> {
    tree
      .children()
      .find(|node: &SyntaxNode| matches!(node.kind(), K::Document | K::TypeSystemDocument))
      .expect("the document's node")
      .children()
      .filter(|node: &SyntaxNode| node.kind() != K::Error)
      .map(|node: SyntaxNode| (node.kind(), node.text().to_string().trim().to_string()))
      .collect()
  }

  /// Where the error diagnostics of `parse` start, in the order it holds them.
  fn error_starts(parse: &Parse) -> Vec<usize> {
    parse
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span().start)
      .collect()
  }

  /// One acceptance row of the location rule: a text, the roots it is read at, the counted nodes
  /// it builds there, its `DirectiveLocations`, and the token its first error stands at, as the
  /// token and how many of its spellings stand in front of it.
  type LocationRow = (
    &'static str,
    &'static [&'static str],
    &'static [(K, &'static str)],
    &'static [&'static str],
    Option<(&'static str, usize)>,
  );

  /// Each row read at each of its roots: the counted nodes, the locations, and the first error,
  /// which the layer lends as the unexpected token at the keyword-spelled location.
  fn holds_location_rows(rows: &[LocationRow]) {
    for &(text, roots, nodes, locations, first) in rows {
      for &root in roots {
        let parse = parse_at(root, text);
        let tree: SyntaxNode = parse.syntax();
        let expected: Vec<(K, String)> = nodes
          .iter()
          .map(|&(kind, written)| (kind, written.to_string()))
          .collect();
        assert_eq!(counted(&tree), expected, "{root}: {text}");
        assert_eq!(
          written(&tree, K::DirectiveLocations),
          locations,
          "{root}: {text}"
        );
        let at = first.map(|(token, nth)| {
          let at = text
            .match_indices(token)
            .nth(nth)
            .expect("the first error's token")
            .0;
          at..at + token.len()
        });
        assert_eq!(
          error_starts(&parse).first().copied(),
          at.clone().map(|at| at.start),
          "{root}: {text}"
        );
        if root == "type-system" {
          assert_eq!(
            lent(&Lossless::new(), text).first(),
            at.map(|at| (String::from("smear::syntax::unexpected-token"), at))
              .as_ref(),
            "{text}"
          );
        }
      }
    }
  }

  const BOTH: &[&str] = &["mixed", "type-system"];
  const MIXED: &[&str] = &["mixed"];
  const SCHEMA: &[&str] = &["type-system"];

  /// al8n/smear#302, GraphQLx's twin: where the definition a keyword-spelled location begins reads
  /// its head and its header clean, and main's reading of the token behind the name builds nothing
  /// there, the locations end in front of it and the root reads the definition; everywhere else the
  /// name is a location, as main reads it.
  #[test]
  fn the_location_rule_decides_the_issues_cells() {
    holds_location_rows(&[
      (
        "directive @d on scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on scalar | FIELD",
        BOTH,
        &[(K::DirectiveDefinition, "directive @d on scalar | FIELD")],
        &["scalar | FIELD"],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on FIELD | scalar | OBJECT",
        BOTH,
        &[(
          K::DirectiveDefinition,
          "directive @d on FIELD | scalar | OBJECT",
        )],
        &["FIELD | scalar | OBJECT"],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on scalar type",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ScalarTypeDefinition, "scalar type"),
        ],
        &[],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on fragment on scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on fragment"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["fragment"],
        Some(("fragment", 0)),
      ),
      // A fragment's head at a mixed root; at a type-system root its keyword is junk.
      (
        "directive @d on FIELD | fragment<T> F on Node { f }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD |"),
          (K::FragmentDefinition, "fragment<T> F on Node { f }"),
        ],
        &["FIELD |"],
        Some(("fragment", 0)),
      ),
      (
        "directive @d on FIELD | fragment<T> F on Node { f }",
        SCHEMA,
        &[(K::DirectiveDefinition, "directive @d on FIELD | fragment")],
        &["FIELD | fragment"],
        Some(("fragment", 0)),
      ),
      // Main's own clause has no path head at the `{`.
      (
        "directive @d on FIELD | type where { f: Int }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD |"),
          (K::ObjectTypeDefinition, "type where { f: Int }"),
        ],
        &["FIELD |"],
        Some(("type", 0)),
      ),
      // A block string behind `use` is a part of the head reported, and the description is the
      // scalar's.
      (
        "directive @d on use \"\"\"Docs\"\"\" scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on use"),
          (K::ScalarTypeDefinition, "\"\"\"Docs\"\"\" scalar S"),
        ],
        &["use"],
        Some(("use", 0)),
      ),
      (
        "directive @d on schema { viewer }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on schema"),
          (K::OperationDefinition, "{ viewer }"),
        ],
        &["schema"],
        Some(("schema", 0)),
      ),
      (
        "directive @d on schema { viewer }",
        SCHEMA,
        &[(K::DirectiveDefinition, "directive @d on schema")],
        &["schema"],
        Some(("schema", 0)),
      ),
      (
        "directive @d on extend scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on extend"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["extend"],
        Some(("extend", 0)),
      ),
      (
        "directive @d scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on FIELD | type U { g: Int }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD |"),
          (K::ObjectTypeDefinition, "type U { g: Int }"),
        ],
        &["FIELD |"],
        Some(("type", 0)),
      ),
      (
        "directive @d on FIELD | OBJECT scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD | OBJECT"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["FIELD | OBJECT"],
        None,
      ),
      (
        "directive @d on scalar type Foo { }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on scalar"),
          (K::ObjectTypeDefinition, "type Foo { }"),
        ],
        &["scalar"],
        Some(("scalar", 0)),
      ),
    ]);
  }

  /// The further cases in GraphQLx: the root class, the two clauses, the ties the rule cannot
  /// improve, the parts it does not read, and its own refusals.
  #[test]
  fn the_location_rule_decides_the_further_cases() {
    holds_location_rows(&[
      (
        "directive @d on query Q { f }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::OperationDefinition, "query Q { f }"),
        ],
        &[],
        Some(("query", 0)),
      ),
      (
        "directive @d on query Q { f }",
        SCHEMA,
        &[(K::DirectiveDefinition, "directive @d on query")],
        &["query"],
        Some(("query", 0)),
      ),
      (
        "directive @d on query { f }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::OperationDefinition, "query { f }"),
        ],
        &[],
        Some(("query", 0)),
      ),
      (
        "directive @d on mutation { f }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::OperationDefinition, "mutation { f }"),
        ],
        &[],
        Some(("mutation", 0)),
      ),
      (
        "directive @d on schema { query: Q }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on schema"),
          (K::OperationDefinition, "{ query: Q }"),
        ],
        &["schema"],
        Some(("schema", 0)),
      ),
      (
        "directive @d on schema { query: Q }",
        SCHEMA,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::SchemaDefinition, "schema { query: Q }"),
        ],
        &[],
        Some(("schema", 0)),
      ),
      (
        "directive @d on schema @dir { query: Q }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::SchemaDefinition, "schema @dir { query: Q }"),
        ],
        &[],
        Some(("schema", 0)),
      ),
      // An import's string is a description to main, a tie the rule cannot improve.
      (
        "directive @d on use \"pkg\" scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on use"),
          (K::ScalarTypeDefinition, "\"pkg\" scalar S"),
        ],
        &["use"],
        Some(("use", 0)),
      ),
      (
        "directive @d on extend schema @dir",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::SchemaExtension, "extend schema @dir"),
        ],
        &[],
        Some(("extend", 0)),
      ),
      (
        "directive @d on extend type T { f: Int }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ObjectTypeExtension, "extend type T { f: Int }"),
        ],
        &[],
        Some(("extend", 0)),
      ),
      (
        "directive @d on directive @scalar on FIELD",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on directive"),
          (K::ScalarTypeDefinition, "scalar on"),
        ],
        &["directive"],
        Some(("directive", 1)),
      ),
      (
        "directive @d on type T { f }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::OperationDefinition, "{ f }"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on type T { f }",
        SCHEMA,
        &[(K::DirectiveDefinition, "directive @d on type")],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on schema @x { viewer }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on schema"),
          (K::OperationDefinition, "{ viewer }"),
        ],
        &["schema"],
        Some(("schema", 0)),
      ),
    ]);
  }

  /// The header rows in GraphQLx: the brace a header's arguments may hold, the vetoes a header and
  /// a body's first member make, a `where` clause on a header, the reading order at a definition
  /// named `where`, and a `use` item's alias.
  #[test]
  fn the_location_rule_reads_the_competing_header() {
    holds_location_rows(&[
      (
        "directive @d on type T @auth(rules: { allow: owner }) { f: Int }",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (
            K::ObjectTypeDefinition,
            "type T @auth(rules: { allow: owner }) { f: Int }",
          ),
        ],
        &[],
        Some(("type", 0)),
      ),
      (
        "directive @d on scalar W @e(y: 2 scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on scalar"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["scalar"],
        Some(("scalar", 0)),
      ),
      (
        "directive @d on union U = A | scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on union"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["union"],
        Some(("union", 0)),
      ),
      (
        "directive @d on directive @e on scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on directive"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["directive"],
        Some(("directive", 1)),
      ),
      (
        "directive @d on type T { \"doc\" } scalar S",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::OperationDefinition, "{ \"doc\" }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on type T { \"doc\" } scalar S",
        SCHEMA,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on input V { h(a: Int): Int } scalar S",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on input"),
          (K::OperationDefinition, "{ h(a: Int): Int }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["input"],
        Some(("input", 0)),
      ),
      (
        "directive @d on input V { h(a: Int): Int } scalar S",
        SCHEMA,
        &[
          (K::DirectiveDefinition, "directive @d on input"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["input"],
        Some(("input", 0)),
      ),
      (
        "directive @d on type T { 1 f: Int } scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ObjectTypeDefinition, "type T { 1 f: Int }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("type", 0)),
      ),
      (
        "directive @d on enum Kind { scalar object } scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::EnumTypeDefinition, "enum Kind { scalar object }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("enum", 0)),
      ),
      // A `where` makes the body required.
      (
        "directive @d on type T where K: L scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      // Behind a definition named `where`, `implements` is the header's own word.
      (
        "directive @d on scalar where implements I scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ScalarTypeDefinition, "scalar where implements I"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("scalar", 0)),
      ),
      // The alias is a header name.
      (
        "directive @d on use a::b as scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on use"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["use"],
        Some(("use", 0)),
      ),
      // The owner's words are asked at every name at the top of a directive's arguments, a value
      // behind its `:` among them, which is stricter than the production and reads as main: an
      // accepted case.
      (
        "directive @d on FIELD | directive @e @tag(mode: on) on FIELD",
        BOTH,
        &[(K::DirectiveDefinition, "directive @d on FIELD | directive")],
        &["FIELD | directive"],
        Some(("directive", 1)),
      ),
      // The clause's window declines another predicate at `junk`, so the production stops there,
      // where the body must stand, and the header is not clean.
      (
        "directive @d on type T where A: B junk { f: Int }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::OperationDefinition, "{ f: Int }"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on type T where A: B junk { f: Int }",
        SCHEMA,
        &[(K::DirectiveDefinition, "directive @d on type")],
        &["type"],
        Some(("type", 0)),
      ),
      // Behind a first `..::` a path reads only more of them before its name, so a `~::` or a `^::`
      // there is no path, and main keeps the operation and the scalar; the valid `..::..::P` reads
      // as the rule decides it.
      (
        "directive @d on type T where A: B ..::~::P: Q { f: Int } scalar S",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::OperationDefinition, "{ f: Int }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on type T where A: B ..::^::P: Q { f: Int } scalar S",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on type"),
          (K::OperationDefinition, "{ f: Int }"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["type"],
        Some(("type", 0)),
      ),
      (
        "directive @d on type T where A: B ..::..::P: Q { f: Int } scalar S",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (
            K::ObjectTypeDefinition,
            "type T where A: B ..::..::P: Q { f: Int }",
          ),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &[],
        Some(("type", 0)),
      ),
      // A module's header is its body's `{` and the first item's must step.
      (
        "directive @d on mod M scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on mod"),
          (K::ScalarTypeDefinition, "scalar S"),
        ],
        &["mod"],
        Some(("mod", 0)),
      ),
      (
        "directive @d on mod M { viewer }",
        MIXED,
        &[
          (K::DirectiveDefinition, "directive @d on mod"),
          (K::OperationDefinition, "{ viewer }"),
        ],
        &["mod"],
        Some(("mod", 0)),
      ),
      // GraphQLx's `where` trade: main's own clause raises at `scalar`, so main keeps `scalar S`
      // alone, and the stop keeps the directive definition, `scalar where` and `type scalar`.
      (
        "directive @d on scalar where type scalar S",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ScalarTypeDefinition, "scalar where"),
          (K::ObjectTypeDefinition, "type scalar"),
        ],
        &[],
        Some(("scalar", 0)),
      ),
    ]);
  }

  /// The losses the rule keeps, and its refusals that read as main: those of GraphQL, and an
  /// extension of a rooted name, which the rule gives up.
  #[test]
  fn the_location_rule_keeps_its_losses() {
    let text = "directive @d on type U { g: Int\nscalar S";
    let parse = parse_at("type-system", text);
    let tree: SyntaxNode = parse.syntax();
    assert!(written(&tree, K::DirectiveLocations).is_empty(), "{text}");
    let nodes = counted(&tree);
    assert_eq!(
      nodes.first(),
      Some(&(K::DirectiveDefinition, String::from("directive @d on"))),
      "{text}"
    );
    assert!(
      !nodes.contains(&(K::ScalarTypeDefinition, String::from("scalar S"))),
      "{text}: {nodes:?}"
    );

    let text = "directive @d on schema @x { query: Q viewer }";
    let parse = parse_at("mixed", text);
    let tree: SyntaxNode = parse.syntax();
    assert!(written(&tree, K::DirectiveLocations).is_empty(), "{text}");
    let nodes = counted(&tree);
    assert_eq!(
      nodes.first(),
      Some(&(K::DirectiveDefinition, String::from("directive @d on"))),
      "{text}"
    );
    assert!(
      nodes
        .iter()
        .all(|(kind, _)| *kind != K::OperationDefinition),
      "{text}: {nodes:?}"
    );

    let text = format!(
      "directive @d on type T @e(y: {}1) scalar S",
      "[ } ".repeat(30)
    );
    for root in BOTH {
      let parse = parse_at(root, &text);
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(
        written(&tree, K::DirectiveLocations),
        ["type"],
        "{root}: {text}"
      );
      let nodes = counted(&tree);
      assert_eq!(
        nodes.first(),
        Some(&(K::DirectiveDefinition, String::from("directive @d on type"))),
        "{root}: {text}"
      );
      assert_eq!(
        nodes.last(),
        Some(&(K::ScalarTypeDefinition, String::from("scalar S"))),
        "{root}: {text}"
      );
    }

    let text = "directive @d on extend type ~::T @dir";
    for root in BOTH {
      let parse = parse_at(root, text);
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(
        written(&tree, K::DirectiveLocations),
        ["extend"],
        "{root}: {text}"
      );
      let at = text.find("extend").expect("the location");
      assert_eq!(error_starts(&parse).first(), Some(&at), "{root}: {text}");
    }
  }

  /// A location left missing behind a `|` in front of an item with a head of its own, a constant or
  /// an alias, leaves the item to the root: the location rule reads a constant's head, its name,
  /// its `:` and its type's first step, and an alias's header, its `=` and its type's first step,
  /// so the item is built at both roots and in a module's body, and the first error is the
  /// location's, at the keyword, in both layers.
  #[test]
  fn a_missing_location_leaves_a_constant_or_an_alias_to_the_root() {
    holds_location_rows(&[
      (
        "directive @d on FIELD |\nconst X: T = 1",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD |"),
          (K::ConstDefinition, "const X: T = 1"),
        ],
        &["FIELD |"],
        Some(("const", 0)),
      ),
      (
        "directive @d on FIELD |\ntype A = B",
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on FIELD |"),
          (K::TypeAliasDefinition, "type A = B"),
        ],
        &["FIELD |"],
        Some(("type", 0)),
      ),
    ]);
    for (text, keyword) in [
      ("directive @d on FIELD |\nconst X: T = 1", "const"),
      ("directive @d on FIELD |\ntype A = B", "type"),
    ] {
      let at = text.find(keyword).expect("the keyword");
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(at..at + keyword.len()),
        "{text}"
      );
    }
    for (text, kind, item) in [
      (
        "mod m { directive @d on FIELD | const X: T = 1 }",
        K::ConstDefinition,
        "const X: T = 1",
      ),
      (
        "mod m { directive @d on FIELD | type A = B }",
        K::TypeAliasDefinition,
        "type A = B",
      ),
    ] {
      for root in BOTH {
        let tree: SyntaxNode = parse_at(root, text).syntax();
        assert_eq!(
          first_of(&tree, kind).text().to_string().trim(),
          item,
          "{root}: {text}"
        );
        assert_eq!(
          written(&tree, K::DirectiveLocations),
          ["FIELD |"],
          "{root}: {text}"
        );
      }
    }
  }

  /// One row of the conformance table: the root, the text `h` a reader reads, the tail that
  /// completes it to a whole definition, whether the readers read it clean, whether the decision is
  /// asserted, which a `use` item's inline string is not, since main's reading of a string
  /// succeeds, and whether the production's own reports are asserted, which a row that varies a
  /// part the reader does not read, or a name `may_start` refuses, does not.
  type ConformanceRow = (&'static str, &'static str, &'static str, bool, bool, bool);

  /// Each row's two assertions. The decision: behind `directive @d on FIELD | `, `h` ends the
  /// locations exactly where the row reads clean. The production: `h` completed and standing alone
  /// at the same root makes no report inside `h` exactly where the row reads clean.
  fn holds_conformance(rows: &[ConformanceRow]) {
    for &(root, h, tail, clean, decision, production) in rows {
      if decision {
        let text = format!("directive @d on FIELD | {h}");
        let tree: SyntaxNode = parse_at(root, &text).syntax();
        assert_eq!(
          written(&tree, K::DirectiveLocations)
            .first()
            .map(String::as_str)
            == Some("FIELD |"),
          clean,
          "{root}: the decision at {h:?}"
        );
      }
      if production {
        let whole = format!("{h}{tail}");
        let inside = error_starts(&parse_at(root, &whole))
          .into_iter()
          .filter(|start| *start < h.len())
          .count();
        assert_eq!(inside == 0, clean, "{root}: the production at {whole:?}");
      }
    }
  }

  /// The conformance table: for each row of the head and header tables, its clean form and one
  /// variant for each step it names, each read by the rule and by the production it stands for.
  #[test]
  fn the_location_rules_readers_conform_to_their_productions() {
    holds_conformance(&[
      // The type kinds' heads and a module's: the name.
      ("mixed", "scalar S", "", true, true, true),
      ("type-system", "scalar S", "", true, true, true),
      ("type-system", "scalar 1", "", false, true, true),
      ("type-system", "type T", "", true, true, true),
      ("type-system", "type 1", "", false, true, true),
      ("type-system", "interface I", "", true, true, true),
      ("type-system", "union U", "", true, true, true),
      ("type-system", "enum E", "", true, true, true),
      ("type-system", "input I", "", true, true, true),
      ("type-system", "input 1", "", false, true, true),
      ("type-system", "mod m { scalar", " S }", true, true, true),
      ("type-system", "mod m { }", "", true, true, true),
      ("type-system", "mod 1", " { scalar S }", false, true, true),
      // A module's header: its body's `{` and the first item's must step.
      ("type-system", "mod m scalar", " S", false, true, true),
      ("type-system", "mod m { viewer", " }", false, true, true),
      // A constant's head: its name, its `:` and its type's first step.
      ("type-system", "const X: T", " = 1", true, true, true),
      ("mixed", "const X: T", " = 1", true, true, true),
      ("type-system", "const X: [T]", " = 1", true, true, true),
      ("type-system", "const X T", " = 1", false, true, true),
      ("type-system", "const X: 1", " = 1", false, true, true),
      ("type-system", "const 1", ": T = 1", false, true, true),
      // An alias's header: its `=` and its type's first step, behind its generics.
      ("type-system", "type A = B", "", true, true, true),
      ("mixed", "type A = B", "", true, true, true),
      ("type-system", "type A<T> = [T]", "", true, true, true),
      ("type-system", "type A = 1", "", false, true, true),
      // A directive definition's head.
      ("type-system", "directive @e on FIELD", "", true, true, true),
      ("type-system", "directive e on FIELD", "", false, true, true),
      (
        "type-system",
        "directive @ 1 on FIELD",
        "",
        false,
        true,
        true,
      ),
      // A schema's head: its directives' paths, its block's `{` and first mapping.
      ("type-system", "schema { query: Q", " }", true, true, true),
      ("mixed", "schema @x { query: Q", " }", true, true, true),
      (
        "type-system",
        "schema @a::x { query: Q",
        " }",
        true,
        true,
        true,
      ),
      (
        "type-system",
        "schema { query: ~::Q",
        " }",
        true,
        true,
        true,
      ),
      (
        "type-system",
        "schema @ 1 { query: Q",
        " }",
        false,
        true,
        true,
      ),
      (
        "type-system",
        "schema @~ x { query: Q",
        " }",
        false,
        true,
        true,
      ),
      ("type-system", "schema { query Q", " }", false, true, true),
      ("type-system", "schema { query: 1", " }", false, true, true),
      ("type-system", "schema @x 1", "", false, true, true),
      ("type-system", "schema { viewer: Q", " }", false, true, true),
      ("type-system", "schema { }", "", false, true, true),
      ("type-system", "schema {", "", false, true, true),
      ("type-system", "schema { 1: Q", " }", false, true, true),
      (
        "type-system",
        "schema @x(a: 1) { query: Q",
        " }",
        false,
        true,
        false,
      ),
      (
        "type-system",
        "schema @x<T> { query: Q",
        " }",
        false,
        true,
        false,
      ),
      // An operation's head, at a mixed root.
      ("mixed", "query Q {", " f }", true, true, true),
      ("mixed", "query {", " f }", true, true, true),
      ("mixed", "mutation M {", " f }", true, true, true),
      ("mixed", "subscription S {", " f }", true, true, true),
      ("mixed", "query Q<T> {", " f }", true, true, true),
      ("mixed", "query Q<> {", " f }", false, true, true),
      ("mixed", "query Q 1", "", false, true, true),
      ("mixed", "query Q<T = Int> {", " f }", false, true, false),
      ("mixed", "query Q($v: Int) {", " f }", false, true, false),
      ("mixed", "query Q @x {", " f }", false, true, false),
      ("mixed", "query Q where T: U {", " f }", false, true, false),
      // A fragment's head, at a mixed root.
      ("mixed", "fragment F on T {", " f }", true, true, true),
      ("mixed", "fragment<T> F on T {", " f }", true, true, true),
      ("mixed", "fragment F<T> on T {", " f }", true, true, true),
      ("mixed", "fragment F on a::T {", " f }", true, true, true),
      ("mixed", "fragment 1 on T {", " f }", false, true, true),
      ("mixed", "fragment<> F on T {", " f }", false, true, true),
      ("mixed", "fragment F T {", " f }", false, true, true),
      ("mixed", "fragment F on 1 {", " f }", false, true, true),
      ("mixed", "fragment F on ~T {", " f }", false, true, true),
      ("mixed", "fragment F on T 1", "", false, true, true),
      ("mixed", "fragment F on T<U> {", " f }", false, true, false),
      ("mixed", "fragment F on T @x {", " f }", false, true, false),
      // An extension's head: the kind, one plain name and the first part of its tail.
      (
        "type-system",
        "extend type T implements I",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "extend type T @x", "", true, true, true),
      (
        "type-system",
        "extend type T where K: L",
        " { f: Int }",
        true,
        true,
        true,
      ),
      (
        "type-system",
        "extend type T {",
        " f: Int }",
        true,
        true,
        true,
      ),
      ("type-system", "extend interface I @x", "", true, true, true),
      ("type-system", "extend input I @x", "", true, true, true),
      ("type-system", "extend union U = A", "", true, true, true),
      (
        "type-system",
        "extend union U implements I",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "extend enum E {", " A }", true, true, true),
      ("type-system", "extend schema @x", "", true, true, true),
      (
        "type-system",
        "extend schema { query: Q",
        " }",
        true,
        true,
        true,
      ),
      ("type-system", "extend type 1 @x", "", false, true, true),
      ("type-system", "extend type T @ 1", "", false, true, true),
      ("type-system", "extend type T 1", "", false, true, true),
      (
        "type-system",
        "extend type T implements 1",
        "",
        false,
        true,
        true,
      ),
      ("type-system", "extend union U = 1", "", false, true, true),
      ("type-system", "extend schema 1", "", false, true, true),
      (
        "type-system",
        "extend type T where K<V>: L",
        " { f: Int }",
        false,
        true,
        false,
      ),
      ("type-system", "extend type a::T @x", "", false, true, false),
      // A `use` item's head: its tree's first part.
      ("type-system", "use a", "", true, true, true),
      ("type-system", "use ~::a", "", true, true, true),
      ("type-system", "use ^::a", "", true, true, true),
      ("type-system", "use ..::a", "", true, true, true),
      ("type-system", "use ~::*", "", true, true, true),
      ("type-system", "use ~::{", " b }", true, true, true),
      ("type-system", "use \"pkg\"", "", true, false, true),
      ("type-system", "use ~ a", "", false, true, true),
      ("type-system", "use 1", "", false, true, true),
      ("type-system", "use \"\"\"pkg\"\"\"", "", false, true, true),
      ("type-system", "use ~:: 1", "", false, true, true),
      // The headers, each behind a plain name.
      (
        "type-system",
        "scalar S<T> implements I @x where T: U",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "scalar S<>", "", false, true, true),
      ("type-system", "scalar S<T", "", false, true, true),
      (
        "type-system",
        "scalar S implements 1",
        "",
        false,
        true,
        true,
      ),
      ("type-system", "scalar S @ 1", "", false, true, true),
      ("type-system", "scalar S @x(a: 1", "", false, true, true),
      (
        "type-system",
        "scalar S @x(a: { b: 1 })",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "scalar S where 1", "", false, true, true),
      ("type-system", "scalar S where T U", "", false, true, true),
      ("type-system", "scalar S where T: 1", "", false, true, true),
      (
        "type-system",
        "type T<U> implements I @x where U: V {",
        " f: Int }",
        true,
        true,
        true,
      ),
      ("type-system", "type T where U: V 1", "", false, true, true),
      // Behind a first `..::` a further predicate's path reads only more of them.
      (
        "type-system",
        "type T where A: B ..::~::P: Q {",
        " f: Int }",
        false,
        true,
        true,
      ),
      (
        "type-system",
        "type T where A: B ..::..::P: Q {",
        " f: Int }",
        true,
        true,
        true,
      ),
      // The clause's window declines at a name or a sigil, where the production stops and the body
      // must stand.
      (
        "type-system",
        "type T where U: V junk {",
        " f: Int }",
        false,
        true,
        true,
      ),
      (
        "type-system",
        "type T where U: V ~ {",
        " f: Int }",
        false,
        true,
        true,
      ),
      ("type-system", "type T { f 1", " }", false, true, true),
      ("type-system", "type T { \"doc\" 1", " }", false, true, true),
      (
        "type-system",
        "interface I @x {",
        " f: Int }",
        true,
        true,
        true,
      ),
      ("type-system", "input I @x {", " a: Int }", true, true, true),
      ("type-system", "input I { a 1", " }", false, true, true),
      ("type-system", "enum E<T> @x {", " A }", true, true, true),
      (
        "type-system",
        "union U = A | B where A: C",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "union U = 1", "", false, true, true),
      ("type-system", "union U where A: B", "", false, true, true),
      (
        "type-system",
        "directive @e<T>(a: T) @x repeatable on FIELD where T: U",
        "",
        true,
        true,
        true,
      ),
      ("type-system", "directive @e FIELD", "", false, true, true),
      ("type-system", "directive @e on 1", "", false, true, true),
      (
        "type-system",
        "directive @e on FIELD | foo",
        "",
        false,
        true,
        true,
      ),
      ("type-system", "use a::b::c", "", true, true, true),
      ("type-system", "use a::*", "", true, true, true),
      ("type-system", "use a::{", " b }", true, true, true),
      ("type-system", "use a as b", "", true, true, true),
      ("type-system", "use a:: 1", "", false, true, true),
      ("type-system", "use a as 1", "", false, true, true),
      ("type-system", "use a::* as b", "", false, true, true),
      // The owner's words, asked at every name at the top of the group, a value, a default and a
      // path segment among them: stricter than the production, which reads these with no report, so
      // they read as main and assert the decision alone.
      (
        "type-system",
        "directive @e @tag(mode: on) on FIELD",
        "",
        false,
        true,
        false,
      ),
      (
        "type-system",
        "directive @e(a: Mode = on) on FIELD",
        "",
        false,
        true,
        false,
      ),
      (
        "type-system",
        "directive @e @tag(mode: Mode::on) on FIELD",
        "",
        false,
        true,
        false,
      ),
      // A name `may_start` refuses, and a `const` block, read as main; the production reads them
      // with no report.
      ("type-system", "use a::scalar S", "", false, true, false),
      (
        "type-system",
        "scalar S @x(a: const { 1 })",
        "",
        false,
        true,
        false,
      ),
    ]);
  }

  /// The report at a head no valid list holds is made before the look-ahead behind it, so no
  /// produce-event budget can stop the parse in front of it: under every budget the parse either
  /// stops before it reaches the `{`, with the budget's refusal its one error, or lends the
  /// unexpected token at the `{` first.
  #[test]
  fn a_headers_report_comes_before_its_look_ahead_under_every_budget() {
    let text = "type T @d(x: 1 { f: Int } scalar S";
    let at = text.find('{').expect("the body's brace");
    let brace = (String::from("smear::syntax::unexpected-token"), at..at + 1);
    let mut reached = 0usize;
    for max in 0..=4 * lexemes(text) {
      let limits = LosslessLimits::default().with_max_produce_events(max);
      let errors = lent(&Lossless::with_limits(limits), text);
      if errors.len() == 1 && errors[0].0 == "smear::syntax::token-budget" {
        continue;
      }
      reached += 1;
      assert_eq!(
        errors.first(),
        Some(&brace),
        "max_produce_events({max}): {errors:?}"
      );
    }
    assert!(reached > 0, "no budget let the parse reach the brace");
  }

  /// A stop's report is built from the token the window found, so no budget spent behind that
  /// window can leave the stop without it: under every produce-event budget the parse either stops
  /// before the report, with the budget's refusal its one error, or lends the `:` missing at `S`
  /// first. A window the refusal cuts short is no answer, and the member's own read meets the
  /// refusal. In the last two texts the description is the member's, and the stop is made at its
  /// name, behind it, as at an undescribed member's.
  #[test]
  fn a_stops_report_comes_from_the_window_that_found_it() {
    for text in [
      "type T @d(x: 1 scalar S",
      "directive @d(\"d\"scalar S",
      "directive @d(\"d\" scalar S",
    ] {
      let at = text.rfind('S').expect("the name behind the keyword");
      let colon = (String::from("smear::syntax::unexpected-token"), at..at + 1);
      let mut reached = 0usize;
      for max in 0..=4 * lexemes(text) {
        let limits = LosslessLimits::default().with_max_produce_events(max);
        let errors = lent(&Lossless::with_limits(limits), text);
        if errors.len() == 1 && errors[0].0 == "smear::syntax::token-budget" {
          continue;
        }
        reached += 1;
        assert_eq!(
          errors.first(),
          Some(&colon),
          "{text} under max_produce_events({max}): {errors:?}"
        );
      }
      assert!(
        reached > 0,
        "{text}: no budget let the parse reach the report"
      );
    }
  }

  /// A lexer's error in front of a stop's report keeps its place: the window lexes no further than
  /// the member there reads to its `:`, so the unknown character is the first error, in both
  /// layers, as it always was.
  #[test]
  fn a_lexers_error_behind_a_keyword_on_a_header_keeps_its_place() {
    let text = "type T @d(x: 1 scalar ? S";
    let at = text.find('?').expect("the unknown character");
    let unknown = (String::from("smear::syntax::unknown-character"), at..at + 1);
    assert_eq!(
      lent(&Lossless::new(), text).first(),
      Some(&unknown),
      "{text}"
    );

    let mut syntactic: Vec<GraphqlxError<&str>> = Vec::new();
    let _ = Syntactic::new().type_system_document(text, &mut syntactic);
    let first = syntactic
      .first()
      .expect("the syntactic layer refuses the text");
    let span = first.primary().span();
    assert_eq!(
      (
        String::from(first.code().as_str()),
        span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
      ),
      unknown,
      "{text}"
    );
  }

  // ── Items: constants, aliases and defaults ─────────────────────────────────────────────────

  /// The syntactic layer's first error for `text` at the type-system root, as its code and its
  /// primary span.
  fn syntactic_first(text: &str) -> Option<(String, Range<usize>)> {
    let mut errors: Vec<GraphqlxError<&str>> = Vec::new();
    let _ = Syntactic::new().type_system_document(text, &mut errors);
    errors.first().map(|error| {
      let span = error.primary().span();
      (
        error.code().as_str().to_string(),
        span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
      )
    })
  }

  /// The syntactic layer's first error for `text` at the mixed root, fail-fast as the layer's
  /// door is: its code, its primary span, and its message and help.
  fn syntactic_first_mixed(text: &str) -> Option<(String, Range<usize>, String)> {
    use smear::parser::graphqlx::{
      GraphQLx,
      ast::Document,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, document},
    };
    use tokora::{Parse as _, Parser};

    let parsed: Result<Document<&str>, GraphqlxErrors<&str>> = Parser::with_parser::<
      '_,
      GraphqlxLexer<'_, str>,
      Document<&str>,
      GraphqlxErrors<&str>,
      _,
      GraphQLx,
    >(document)
    .parse_str(text);
    let errors = parsed.err()?;
    let error = errors.iter().next()?;
    let span = error.primary().span();
    Some((
      error.code().as_str().to_string(),
      span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
      format!("{error} {}", error.help().unwrap_or_default()),
    ))
  }

  /// The syntactic layer's first error for `text` at the executable root, as
  /// [`syntactic_first_mixed`] reads the mixed one: its code and its primary span.
  fn syntactic_first_executable(text: &str) -> Option<(String, Range<usize>)> {
    use smear::parser::graphqlx::{
      GraphQLx,
      ast::ExecutableDocument,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, executable_document},
    };
    use tokora::{Parse as _, Parser};

    let parsed: Result<ExecutableDocument<&str>, GraphqlxErrors<&str>> = Parser::with_parser::<
      '_,
      GraphqlxLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlxErrors<&str>,
      _,
      GraphQLx,
    >(executable_document)
    .parse_str(text);
    let errors = parsed.err()?;
    let error = errors.iter().next()?;
    let span = error.primary().span();
    Some((
      error.code().as_str().to_string(),
      span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
    ))
  }

  /// The span of the first error diagnostic of `parse`, in the order it holds them: all a root
  /// that lends no typed error can say of its first error.
  fn first_error_span(parse: &Parse) -> Option<Range<usize>> {
    parse
      .diagnostics()
      .iter()
      .find(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span())
  }

  /// Whether `tree` holds a node of `kind` anywhere.
  fn holds(tree: &SyntaxNode, kind: K) -> bool {
    tree
      .descendants()
      .any(|node: SyntaxNode| node.kind() == kind)
  }

  /// A `{` behind a path in a mixed document: the path is the union's default and the `{` the
  /// query's, so both layers' first error is the query's own, at the `1` its field's alias stands
  /// in front of, and no word of it is read as a block.
  #[test]
  fn n2_leaves_a_mixed_documents_query_its_own_error() {
    let text = "union U = A | B = A { x: 1 }";
    let [(_, tree, errors), _] = at_both_roots(text);
    assert_eq!(errors.first(), Some(&(25..26)), "{text}: {errors:?}");
    let union = first_of(&tree, K::UnionTypeDefinition);
    assert!(
      holds(&union, K::DefaultValue),
      "{text}: the union's default"
    );
    let (code, span, said) = syntactic_first_mixed(text).expect("the syntactic layer refuses");
    assert_eq!(
      (code.as_str(), span),
      ("smear::syntax::unexpected-token", 25..26),
      "{text}"
    );
    assert!(
      !said.contains("item's end"),
      "{text}: the query's error offers N2's block: {said}"
    );
  }

  /// A constant behind a definition that failed is kept, at both roots and in a module's body:
  /// `const` is a keyword a root restarts at.
  #[test]
  fn a_constant_behind_a_broken_definition_is_kept() {
    for text in [
      "type T { f: }\nconst X: i32 = 1",
      "mod m { type T { f: }\nconst X: i32 = 1 }",
    ] {
      for (root, tree, _) in at_both_roots(text) {
        assert_eq!(
          first_of(&tree, K::ConstDefinition)
            .text()
            .to_string()
            .trim(),
          "const X: i32 = 1",
          "{root} {text}"
        );
      }
    }
  }

  /// A constant's missing part is one report, the same token as the syntactic layer's first
  /// error, and the constant is built but for the part: the name, the `:`, or the type's
  /// place reported and the constant going on from the part its head begins.
  #[test]
  fn a_constants_missing_part_is_one_report_and_the_rest_is_built() {
    for (text, at, parts) in [
      (
        "const X = 1",
        8..9,
        &[K::DefinitionName, K::DefaultValue][..],
      ),
      (
        "const : T = 1",
        6..7,
        &[K::DefinitionTypePath, K::DefaultValue][..],
      ),
      (
        "const X T = 1",
        8..9,
        &[K::DefinitionName, K::DefinitionTypePath, K::DefaultValue][..],
      ),
    ] {
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors
          .iter()
          .map(|(_, span)| span.clone())
          .collect::<Vec<_>>(),
        std::slice::from_ref(&at),
        "{text}: one report, {errors:?}"
      );
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(at),
        "{text}"
      );
      assert_eq!(
        errors.first().map(|(code, _)| code.clone()),
        syntactic_first(text).map(|(code, _)| code),
        "{text}"
      );
      let tree = read(text).tree;
      let constant = first_of(&tree, K::ConstDefinition);
      assert_eq!(kinds(&constant), parts, "{text}");
    }

    // A missing `=` in front of a definition: one report, at its keyword, and the definition kept.
    let text = "const X: T\ntype U { f: Int }";
    assert_eq!(error_spans(text), std::slice::from_ref(&(11..15)), "{text}");
    assert_eq!(syntactic_first(text).map(|(_, span)| span), Some(11..15));
    assert_eq!(scalars_and_objects(&read(text).tree), ["U"], "{text}");
  }

  /// A `::` where a type begins roots nothing, and both layers refuse it alike: the syntactic
  /// layer's `ty` as `leading-path-separator` at the `::`, and the lossless layer the same, at
  /// every type position an item opens, an alias's, a constant's and a union member's, first or
  /// behind a `|`, at a list's element inside each, and at a typed form's and a field's. Each
  /// recovers as it did, so the scalar after it is kept at both roots. A typed form's first type
  /// argument is the one type head the syntactic layer reads by a repetition that finds no type
  /// at a `::`, and there both refuse the token.
  #[test]
  fn a_leading_separator_at_a_type_head_is_one_code_in_both_layers() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    const UNEXPECTED: &str = "smear::syntax::unexpected-token";
    for (text, code, at) in [
      ("type A = ::B\nscalar S", LEADING, 9..11),
      ("const C: ::B = 1\nscalar S", LEADING, 9..11),
      ("union U = ::A\nscalar S", LEADING, 10..12),
      ("union U = A | ::B\nscalar S", LEADING, 14..16),
      ("type A = [::B]\nscalar S", LEADING, 10..12),
      ("const C: [::B] = 1\nscalar S", LEADING, 10..12),
      ("union U = [::A]\nscalar S", LEADING, 11..13),
      (
        "input I { a: T = Box<[::A]>(1) }\nscalar S",
        LEADING,
        22..24,
      ),
      ("type T { f: ::A }\nscalar S", LEADING, 12..14),
      (
        "input I { a: T = Box<::A>(1) }\nscalar S",
        UNEXPECTED,
        21..23,
      ),
    ] {
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from(code), at.clone())),
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(code), at)),
        "{text}"
      );
      for (root, tree, _) in at_both_roots(text) {
        assert!(
          holds(&tree, K::ScalarTypeDefinition),
          "{root} {text}: the scalar after it"
        );
      }
    }
  }

  /// A list or a typed value's parentheses left open behind their one element, and an object's or a
  /// map's braces left open behind a whole member, end in front of an item's head in a schema
  /// position: the closer, or the member's `:` or `=>`, is reported missing where the syntactic
  /// layer reports it, and the items after it are kept, at both roots and in a module's body.
  #[test]
  fn an_open_list_or_form_leaves_the_items_after_it() {
    for (text, first, kept) in [
      (
        "union U = [A\nscalar S\nscalar T",
        13..19,
        &["scalar S", "scalar T"][..],
      ),
      ("type A = [B\nscalar S", 12..18, &["scalar S"][..]),
      ("const C: [T\nscalar S", 12..18, &["scalar S"][..]),
      (
        "union U = A | [B\n\"doc\" scalar S",
        17..22,
        &["\"doc\" scalar S"][..],
      ),
      (
        "const C: T = Box<u8>(1\nscalar S",
        23..29,
        &["scalar S"][..],
      ),
      ("const C: T = {a: 1\nscalar S", 26..27, &["scalar S"][..]),
      (
        "const C: T = map!{1 => 2\nscalar S",
        32..33,
        &["scalar S"][..],
      ),
    ] {
      let errors = lent(&Lossless::new(), text);
      let syntactic = syntactic_first(text).expect("the syntactic layer refuses");
      assert_eq!(syntactic.1, first, "{text}");
      assert_eq!(errors.first(), Some(&syntactic), "{text}: {errors:?}");
      for (root, tree, _) in at_both_roots(text) {
        let scalars: Vec<String> = counted(&tree)
          .into_iter()
          .filter(|(kind, _)| *kind == K::ScalarTypeDefinition)
          .map(|(_, written)| written)
          .collect();
        assert_eq!(scalars, kept, "{root} {text}");
      }
      let nested = format!("mod m {{ {text} }}");
      for (root, tree, _) in at_both_roots(&nested) {
        let module = first_of(&tree, K::ModDefinition);
        let scalars: Vec<String> = module
          .descendants()
          .filter(|node: &SyntaxNode| node.kind() == K::ScalarTypeDefinition)
          .map(|node: SyntaxNode| node.text().to_string().trim().to_string())
          .collect();
        assert_eq!(scalars, kept, "{root} {nested}");
      }
    }
  }

  /// The kinds and the trimmed texts of the items `tree`'s document holds, and the kinds of each
  /// item's own nodes.
  fn items_of(tree: &SyntaxNode) -> Vec<(K, String, Vec<K>)> {
    tree
      .children()
      .find(|node: &SyntaxNode| matches!(node.kind(), K::Document | K::TypeSystemDocument))
      .expect("the document's node")
      .children()
      .filter(|node: &SyntaxNode| node.kind() != K::Error)
      .map(|node: SyntaxNode| {
        (
          node.kind(),
          node.text().to_string().trim().to_string(),
          kinds(&node),
        )
      })
      .collect()
  }

  /// Where an item starts is one rule at every recovery that asks it: a description or a keyword
  /// the root reads, and only where the production the recovery stands in cannot go on with the
  /// head's first tokens and an item's head stands there whole. Five witnesses, in both layers,
  /// with the items that survive, their names and their own nodes. A qualified map key goes on as a
  /// path, so no item starts at its `type`, and both layers read the key whole and agree on the
  /// document.
  #[test]
  fn where_an_item_starts_is_one_rule_at_every_recovery() {
    // A map's key `type::K` goes on as a path: no item starts, in either layer.
    let text = "const C: T = map!{type::K => 1}";
    let mut ours: Vec<GraphqlxLosslessErrorValue<&str>> = Vec::new();
    let lossless = Lossless::new()
      .type_system_document(text, &mut ours)
      .expect("short enough for a tree");
    let mut theirs: Vec<GraphqlxError<&str>> = Vec::new();
    let Ok(syntactic) = Syntactic::new().type_system_document(text, &mut theirs) else {
      panic!("{text}: the syntactic layer refuses: {theirs:?}");
    };
    assert!(ours.is_empty() && lossless.is_valid(), "{text}: {ours:?}");
    assert!(
      lossless.document() == syntactic.document(),
      "{text}: the projection is not the syntactic layer's document"
    );
    for (root, tree, errors) in at_both_roots(text) {
      assert!(errors.is_empty(), "{root} {text}: {errors:?}");
      let entry = first_of(&tree, K::MapEntry);
      assert_eq!(
        first_of(&entry, K::EnumValue).text().to_string().trim(),
        "type::K",
        "{root} {text}"
      );
    }

    // A union's member list left open at a mixed root ends in front of a query, an item that root
    // reads: one report, at `query`, and the operation kept. A type-system root reads no query.
    let text = "union U = [A query Q { f }";
    let tree = parse_document(text).syntax();
    assert_eq!(
      items_of(&tree),
      [
        (
          K::UnionTypeDefinition,
          String::from("union U = [A"),
          vec![K::DefinitionName, K::UnionMemberTypes]
        ),
        (
          K::OperationDefinition,
          String::from("query Q { f }"),
          vec![K::DefinitionName, K::SelectionSet]
        ),
      ],
      "{text}"
    );
    assert_eq!(
      error_starts(&parse_document(text)).first(),
      Some(&13),
      "{text}"
    );
    assert_eq!(
      syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
      Some((String::from("smear::syntax::unexpected-token"), 13..18)),
      "{text}"
    );
    let tree = parse_type_system_document(text).syntax();
    assert!(!holds(&tree, K::OperationDefinition), "{text}");

    // A location missing in front of a union whose member is a list type ends the locations: the
    // location rule reads the union's members as types.
    let text = "directive @d on union U = [A]";
    holds_location_rows(&[(
      text,
      BOTH,
      &[
        (K::DirectiveDefinition, "directive @d on"),
        (K::UnionTypeDefinition, "union U = [A]"),
      ],
      &[],
      Some(("union", 0)),
    )]);
    assert_eq!(
      syntactic_first(text).map(|(_, span)| span),
      Some(16..21),
      "{text}"
    );

    // A description behind an alias's type argument ends the argument list, its `>` reported
    // missing at the description, and the described constant is kept whole.
    let text = "type A = Box<T \"doc\" const N: Int = 1";
    for (root, tree, errors) in at_both_roots(text) {
      assert_eq!(errors, std::slice::from_ref(&(15..20)), "{root} {text}");
      assert_eq!(
        items_of(&tree),
        [
          (
            K::TypeAliasDefinition,
            String::from("type A = Box<T"),
            vec![K::DefinitionName, K::DefinitionTypePath]
          ),
          (
            K::ConstDefinition,
            String::from("\"doc\" const N: Int = 1"),
            vec![K::DefinitionName, K::DefinitionTypePath, K::DefaultValue]
          ),
        ],
        "{root} {text}"
      );
    }
    assert_eq!(
      lent(&Lossless::new(), text).first().cloned(),
      syntactic_first(text),
      "{text}"
    );

    // A constant whose `:` is missing in front of a rooted type keeps the type and its value: the
    // transition into the type's part asks the type-head predicate, which names the root's sigils
    // and the `::` a path cannot start with. That `::` is the `:`'s one report, and is passed over
    // into an `Error` node with no second.
    for (text, at, children) in [
      (
        "const X ^::T = 1",
        8..9,
        &[K::DefinitionName, K::DefinitionTypePath, K::DefaultValue][..],
      ),
      (
        "const X ::T = 1",
        8..10,
        &[
          K::DefinitionName,
          K::Error,
          K::DefinitionTypePath,
          K::DefaultValue,
        ][..],
      ),
    ] {
      for (root, tree, errors) in at_both_roots(text) {
        assert_eq!(errors, std::slice::from_ref(&at), "{root} {text}");
        let items = items_of(&tree);
        assert_eq!(items.len(), 1, "{root} {text}: {items:?}");
        assert_eq!(items[0].0, K::ConstDefinition, "{root} {text}");
        assert_eq!(items[0].2, children, "{root} {text}");
        let constant = first_of(&tree, K::ConstDefinition);
        assert_eq!(
          first_of(&constant, K::DefinitionName)
            .text()
            .to_string()
            .trim(),
          "X",
          "{root} {text}"
        );
      }
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(at),
        "{text}"
      );
    }
  }

  /// Valid input first: where a production the item-start predicate guards can go on with a name an
  /// item's keyword spells, it does, so each valid continuation the syntactic grammar has there
  /// parses in both layers with no diagnostic and one document: a typed object's `{`, a typed
  /// value's `(`, a typed form's `<`, a path's `::`, a list, and a collection's `!`, as a map's
  /// key, a list's or a set's member, a type argument and a typed value's value.
  #[test]
  fn every_valid_continuation_an_item_keyword_heads_parses_in_both_layers() {
    for text in [
      "const C: T = map!{schema { f: 1 } => 0}",
      "const C: T = map!{schema(1) => 0}",
      "const C: T = map!{schema<A>(1) => 0}",
      "const C: T = map!{type::K => 0}",
      "const C: T = map!{set!{1} => 0}",
      "const C: T = map!{[type] => 0}",
      "const C: T = [schema { f: 1 }, type::K, scalar(1), enum<A>(1), set!{1}, [type]]",
      "const C: T = set!{schema { f: 1 }, type::K, scalar(1)}",
      "const C: T = {type: 1, schema: 2}",
      "const C: T = Box<u8>(type)",
      "type A = Box<type::T>",
      "type A = Box<type<B>>",
      "type A = Box<[type]>",
      "type A = Box<type!>",
      "type A = [type]",
      "type A<type = B> = C",
    ] {
      let mut ours: Vec<GraphqlxLosslessErrorValue<&str>> = Vec::new();
      let lossless = Lossless::new()
        .type_system_document(text, &mut ours)
        .expect("short enough for a tree");
      let mut theirs: Vec<GraphqlxError<&str>> = Vec::new();
      let Ok(syntactic) = Syntactic::new().type_system_document(text, &mut theirs) else {
        panic!("{text}: the syntactic layer refuses: {theirs:?}");
      };
      assert!(ours.is_empty() && lossless.is_valid(), "{text}: {ours:?}");
      assert!(
        lossless.document() == syntactic.document(),
        "{text}: the projection is not the syntactic layer's document"
      );
      for (root, _, errors) in at_both_roots(text) {
        assert!(errors.is_empty(), "{root} {text}: {errors:?}");
      }
    }
  }

  /// The witnesses of where an item starts, in both layers, with the items that survive, their
  /// names and their own nodes: an item's name follows its declaration's own identifier rule once
  /// the production cannot go on, so `const type` is a constant; a mixed root's shorthand operation
  /// starts at a `{` the production cannot take; the first type argument asks as the others do; a
  /// union's members behind a header list that lost its `)` are read as types; and a constant
  /// behind a described member's description is read at the member's name, the description staying
  /// the member's.
  #[test]
  fn where_an_item_starts_reads_names_braces_first_arguments_and_trivia() {
    // A witness: its text, whether it is read at the mixed root alone, its first error, and the
    // items that survive, by kind and text.
    type Witness = (
      &'static str,
      bool,
      Range<usize>,
      &'static [(K, &'static str)],
    );
    let cases: [Witness; 4] = [
      (
        "type A = [T const type: Int = 1",
        false,
        12..17,
        &[
          (K::TypeAliasDefinition, "type A = [T"),
          (K::ConstDefinition, "const type: Int = 1"),
        ],
      ),
      (
        "type A = [T { field }",
        true,
        12..13,
        &[
          (K::TypeAliasDefinition, "type A = [T"),
          (K::OperationDefinition, "{ field }"),
        ],
      ),
      (
        "type A = Box<type B = T",
        false,
        20..21,
        &[
          (K::TypeAliasDefinition, "type A = Box<"),
          (K::TypeAliasDefinition, "type B = T"),
        ],
      ),
      (
        "directive @d(\"doc\" const C: T = 1",
        false,
        25..26,
        &[
          (K::DirectiveDefinition, "directive @d(\"doc\""),
          (K::ConstDefinition, "const C: T = 1"),
        ],
      ),
    ];
    for (text, mixed, at, kept) in cases {
      let roots: &[&str] = if mixed { MIXED } else { BOTH };
      for &root in roots {
        let parse = parse_at(root, text);
        let tree: SyntaxNode = parse.syntax();
        let expected: Vec<(K, String)> = kept
          .iter()
          .map(|&(kind, written)| (kind, written.to_string()))
          .collect();
        assert_eq!(counted(&tree), expected, "{root}: {text}");
        assert_eq!(
          error_starts(&parse).first(),
          Some(&at.start),
          "{root}: {text}"
        );
      }
      let syntactic = if mixed {
        syntactic_first_mixed(text).map(|(_, span, _)| span)
      } else {
        syntactic_first(text).map(|(_, span)| span)
      };
      assert_eq!(syntactic, Some(at), "{text}");
    }
    // The constant's name is `type`.
    let tree = parse_type_system_document("type A = [T const type: Int = 1").syntax();
    let constant = first_of(&tree, K::ConstDefinition);
    assert_eq!(
      first_of(&constant, K::DefinitionName)
        .text()
        .to_string()
        .trim(),
      "type"
    );
    assert_eq!(
      kinds(&constant),
      [K::DefinitionName, K::DefinitionTypePath, K::DefaultValue]
    );

    // A union's header list that lost its `)` in front of its members ends there: the members are
    // read as types, a list and a `!` among them, and a default behind them is the union's.
    for (text, members) in [
      ("union U @d(x: 1 = [T]", "= [T]"),
      ("union U @d(x: 1 = A!", "= A!"),
      ("union U @d(x: 1 = A = A", "= A"),
    ] {
      for (root, tree, errors) in at_both_roots(text) {
        assert_eq!(errors.first(), Some(&(16..17)), "{root} {text}");
        assert_eq!(
          first_of(&tree, K::UnionMemberTypes)
            .text()
            .to_string()
            .trim(),
          members,
          "{root} {text}"
        );
      }
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(16..17),
        "{text}"
      );
    }
  }

  /// A `::` at a value's head is `leading-path-separator` in both layers, at every value position,
  /// an item's end, a member's default, a directive's argument and a block's operand among them,
  /// and the lossless layer reports it once and reads the value behind it.
  #[test]
  fn a_leading_separator_at_a_values_head_is_one_code_in_both_layers() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    for (text, at) in [
      ("const C: T = ::X", 13..15),
      ("scalar S = ::X", 11..13),
      ("input I { a: T = ::X }", 17..19),
      ("type T @d(x: ::X) { f: Int }", 13..15),
      ("const C: T = const { ::X }", 21..23),
      ("const C: T = [1, ::X]", 17..19),
      // A set's member and a map's key are values too, in a block and out of one.
      ("const C: T = set!{ ::X }", 19..21),
      ("const C: T = map!{ ::X => 0 }", 19..21),
      ("const C: T = const { set!{ ::X } }", 27..29),
      ("const C: T = const { map!{ ::X => 0 } }", 27..29),
      ("const C: T = ::Tag { alias: field }", 13..15),
    ] {
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from(LEADING), at.clone())),
        "{text}: {errors:?}"
      );
      assert_eq!(
        errors.iter().filter(|(_, span)| *span == at).count(),
        1,
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(LEADING), at)),
        "{text}"
      );
    }
  }

  /// A `::` at an item's end is refused once, `leading-path-separator`, and the value behind it is
  /// read as an item's end reads one, so at a mixed root the `{` behind its path is the shorthand
  /// query's, as it is with no `::` in front of the path.
  #[test]
  fn a_leading_separator_at_an_items_end_leaves_the_query_behind_it() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    for (text, value) in [
      ("const C: T = ::Tag { alias: field }", "const C: T = ::Tag"),
      ("const C: T = Tag { alias: field }", "const C: T = Tag"),
    ] {
      let parse = parse_at("mixed", text);
      let tree: SyntaxNode = parse.syntax();
      assert_eq!(
        counted(&tree),
        [
          (K::ConstDefinition, String::from(value)),
          (K::OperationDefinition, String::from("{ alias: field }")),
        ],
        "{text}"
      );
      if text.contains("::") {
        assert_eq!(error_starts(&parse), [13], "{text}");
        assert_eq!(
          syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
          Some((String::from(LEADING), 13..15)),
          "{text}"
        );
      } else {
        assert!(error_starts(&parse).is_empty(), "{text}");
        assert!(syntactic_first_mixed(text).is_none(), "{text}");
      }
    }
  }

  /// A run of blanks of any length between a described member's description and a constant behind
  /// it is crossed by the member's own read, and the member's name is then asked whether an item
  /// starts there, as an undescribed member's is: the constant is kept whole, at both roots, its
  /// description the member's, and both layers' first error is at the constant's name, where the
  /// member's `:` is missing. Nothing is read ahead of the description.
  #[test]
  fn a_described_item_behind_any_run_of_blanks_is_read() {
    for blanks in [1, 255, 256, 257, 300, 1_000] {
      let gap = " ".repeat(blanks);
      let text = format!("directive @d(\"doc\"{gap}const C: T = 1");
      let at = text.find(" C:").expect("the constant's name") + 1;
      for (root, tree, errors) in at_both_roots(&text) {
        assert_eq!(
          counted(&tree),
          [
            (K::DirectiveDefinition, String::from("directive @d(\"doc\"")),
            (K::ConstDefinition, String::from("const C: T = 1")),
          ],
          "{root}, {blanks} blanks"
        );
        assert_eq!(
          errors.first(),
          Some(&(at..at + 1)),
          "{root}, {blanks} blanks"
        );
      }
      assert_eq!(
        syntactic_first(&text).map(|(_, span)| span),
        Some(at..at + 1),
        "{blanks} blanks"
      );
    }
  }

  /// Every GraphQLx angle list that holds nothing, `<>`, is refused at its `>` as an unexpected
  /// token in both layers: type arguments in every position a type or a path with arguments stands,
  /// nested ones among them, and the three parameter lists. The lossless layer's own code is read
  /// at the type-system root, and the executable lists' at the mixed root by their spans, as
  /// `angle_name_list` reports both.
  #[test]
  fn an_empty_angle_list_is_one_code_in_both_layers() {
    const UNEXPECTED: &str = "smear::syntax::unexpected-token";
    for (text, at) in [
      ("type A = Box<>", 13..14),
      ("const C: Box<> = 1", 13..14),
      ("type A = Box<Vec<>>", 17..18),
      ("type T { f: ns::Box<> }", 20..21),
      ("union U = A<>", 12..13),
      ("scalar S @d<>", 12..13),
      ("type T implements I<> { f: Int }", 20..21),
      ("input I { a: T = Box<>(1) }", 21..22),
      ("type T<> { f: Int }", 7..8),
      ("extend type T<> @d", 14..15),
    ] {
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(String::from(UNEXPECTED), at.clone())),
        "{text}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(UNEXPECTED), at)),
        "{text}"
      );
    }
    for (text, at) in [
      ("query Q<> { f }", 8..9),
      ("fragment F on T<> { f }", 16..17),
    ] {
      assert_eq!(
        error_starts(&parse_at("mixed", text)).first(),
        Some(&at.start),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(UNEXPECTED), at)),
        "{text}"
      );
    }
  }

  /// Every GraphQLx collection the grammar requires to hold something is refused at its closer as
  /// an unexpected token in both layers when it holds nothing, where the syntactic layer's
  /// repetition reported its failed minimum as `invalid-syntax` over the delimiters: a definition's
  /// body and an extension's, an arguments definition, a use group, a selection set and a variables
  /// definition. The lossless layer's own code is read at the type-system root; the mixed root
  /// lends none, so the texts only it reads are held by the span of its first error and the
  /// syntactic layer's code.
  #[test]
  fn an_empty_required_collection_is_one_code_in_both_layers() {
    const UNEXPECTED: &str = "smear::syntax::unexpected-token";
    // What both roots read: the type-system root gives the lossless layer's code, the mixed root
    // its span.
    for (text, at) in [
      ("type T {}", 8..9),
      ("interface A {}", 13..14),
      ("interface A {} = 1", 13..14),
      ("enum E {}", 8..9),
      ("enum E {} = V", 8..9),
      ("input I {}", 9..10),
      ("schema {}", 8..9),
      ("extend type T {}", 15..16),
      ("extend interface A {}", 20..21),
      ("extend enum E {}", 15..16),
      ("extend input I {}", 16..17),
      ("extend schema {}", 15..16),
      ("type T { f(): Int }", 11..12),
      ("directive @d() on FIELD", 13..14),
      ("use a::{}", 8..9),
      ("use \"m\"::{ }", 11..12),
    ] {
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(String::from(UNEXPECTED), at.clone())),
        "{text}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(UNEXPECTED), at.clone())),
        "{text}"
      );
      assert_eq!(
        first_error_span(&parse_at("mixed", text)),
        Some(at.clone()),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(UNEXPECTED), at)),
        "{text}"
      );
    }
    // What only the mixed root reads: a selection set wherever one stands, at an item's end among
    // them, and a variables definition.
    for (text, at) in [
      ("const C: T = RED {}", 18..19),
      ("const C: T = RED { f {} }", 22..23),
      ("{}", 1..2),
      ("{ f {} }", 5..6),
      ("query {}", 7..8),
      ("query Q {}", 9..10),
      ("fragment F on T {}", 17..18),
      ("query { ... on T {} }", 18..19),
      ("query { ... {} }", 13..14),
      ("query { ... @d {} }", 16..17),
      ("query Q() { f }", 8..9),
    ] {
      assert_eq!(
        first_error_span(&parse_at("mixed", text)),
        Some(at.clone()),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(UNEXPECTED), at)),
        "{text}"
      );
    }
  }

  /// A text with no definition is refused as an unexpected end of input in both layers, at every
  /// root, where the syntactic layer's repetition reported its failed minimum as `invalid-syntax`.
  /// Where the text is empty both layers say it at the same offset; where it is trivia alone the
  /// lossless layer says it past the trivia and the syntactic layer, which reads none, where its
  /// last token ended.
  #[test]
  fn an_empty_document_is_one_code_in_both_layers() {
    const END: &str = "smear::syntax::unexpected-end-of-input";
    assert_eq!(
      lent(&Lossless::new(), "").first(),
      Some(&(String::from(END), 0..0))
    );
    assert_eq!(syntactic_first(""), Some((String::from(END), 0..0)));
    assert_eq!(
      syntactic_first_mixed("").map(|(code, span, _)| (code, span)),
      Some((String::from(END), 0..0))
    );
    assert_eq!(
      syntactic_first_executable(""),
      Some((String::from(END), 0..0))
    );
    assert_eq!(first_error_span(&parse_at("mixed", "")), Some(0..0));
    assert_eq!(first_error_span(&parse_executable_document("")), Some(0..0));

    for text in ["# c\n", "  \n"] {
      let end = text.len();
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(String::from(END), end..end)),
        "{text:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(END), 0..0)),
        "{text:?}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(END), 0..0)),
        "{text:?}"
      );
      assert_eq!(
        syntactic_first_executable(text),
        Some((String::from(END), 0..0)),
        "{text:?}"
      );
    }
  }

  /// Inside a definition's body no item starts: its loop reads members, a name spelled like a
  /// keyword among them, so a value in a member's default that ended in front of `type g` would
  /// leave the head to a member that reports it a second time. Each value reads on instead, and no
  /// two errors share a span, at both roots; both layers' first error is the field's `:` missing at
  /// `g`.
  #[test]
  fn a_value_inside_a_body_leaves_no_head_to_an_item() {
    for text in [
      "type T { f: T = { type g: T }",
      "type T { f: T = { type g: T } }",
      "type T { f: T = { 1 type g: T }",
      "type T { f: T = A { type g: T }",
    ] {
      let at = text.find(" g:").expect("the name behind `type`") + 1;
      for (root, _, mut errors) in at_both_roots(text) {
        errors.sort_by_key(|span| (span.start, span.end));
        assert!(
          errors.windows(2).all(|pair| pair[0] != pair[1]),
          "{root} {text}: {errors:?}"
        );
      }
      let first = syntactic_first(text).map(|(_, span)| span);
      assert_eq!(
        first,
        lent(&Lossless::new(), text)
          .first()
          .map(|(_, span)| span.clone()),
        "{text}"
      );
      if !text.contains("{ 1") {
        assert_eq!(first, Some(at..at + 1), "{text}");
      }
    }
  }

  /// A shorthand query's head is its whole selection set: a `{` that nothing balances ahead is no
  /// query's, so a value left open in front of it reads it as it always did, and no `{` carries
  /// both the value's report and the query's. Where the `}` balances it, the query is kept, as
  /// `where_an_item_starts_reads_names_braces_first_arguments_and_trivia` pins.
  #[test]
  fn a_shorthand_query_left_open_is_no_item() {
    for text in [
      "const X: T = { {\nscalar Z",
      "const X: T = { { A\nscalar Z",
      "const X: T = { 1 {\nscalar Z",
      "enum E { A } = { ) {\nscalar Z",
      "const X: T = A < {\nscalar Z",
      "const X: T = type < {\nscalar Z",
    ] {
      let parse = parse_at("mixed", text);
      let tree: SyntaxNode = parse.syntax();
      assert!(!holds(&tree, K::OperationDefinition), "{text}");
      // The first error is the first one the parse lends, which an unclosed `<` it reports at the
      // end of input, in front of it, does not move.
      let starts = error_starts(&parse);
      assert_eq!(
        starts.first().copied(),
        syntactic_first_mixed(text).map(|(_, span, _)| span.start),
        "{text}"
      );
      let mut sorted = starts.clone();
      sorted.sort_unstable();
      assert!(
        sorted.windows(2).all(|pair| pair[0] != pair[1]),
        "{text}: {starts:?}"
      );
    }
  }

  /// Type arguments left open at an item's end, in front of a shorthand query whose `}` balances
  /// it, end there with their `>` reported missing at the `{`, and the typed object is built with
  /// no body: the query is the mixed root's, and the `{` carries one report.
  #[test]
  fn type_arguments_left_open_leave_a_shorthand_query_behind_them() {
    let text = "const X: T = A < { f }";
    let parse = parse_at("mixed", text);
    let tree: SyntaxNode = parse.syntax();
    assert_eq!(
      counted(&tree),
      [
        (K::ConstDefinition, String::from("const X: T = A <")),
        (K::OperationDefinition, String::from("{ f }")),
      ],
      "{text}"
    );
    assert_eq!(error_starts(&parse), [17], "{text}");
    assert_eq!(
      syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
      Some((String::from("smear::syntax::unexpected-token"), 17..18)),
      "{text}"
    );
  }

  /// Valid input in both layers: a `where` clause ends in front of an item behind it whose head
  /// takes type arguments, a fragment's `fragment<U> F`, decided as the syntactic layer decides it
  /// by the token behind the arguments, a `:` a predicate's; and `fragment<U>: C` stays a
  /// predicate. A scalar's clause ends its definition as an alias's does; an object's asks for its
  /// fields behind it, so no item follows that one.
  #[test]
  fn a_where_clause_ends_in_front_of_a_fragment_that_takes_arguments() {
    for (text, kinds) in [
      (
        "type A<T> = T where T: B\nfragment<U> F on X { f }",
        [K::TypeAliasDefinition, K::FragmentDefinition],
      ),
      (
        "scalar S where T: B\nfragment<U> F on X { f }",
        [K::ScalarTypeDefinition, K::FragmentDefinition],
      ),
      (
        "type A<T> = T where T: B fragment<U>: C\nscalar S",
        [K::TypeAliasDefinition, K::ScalarTypeDefinition],
      ),
    ] {
      let parse = parse_at("mixed", text);
      let tree: SyntaxNode = parse.syntax();
      assert!(error_starts(&parse).is_empty(), "{text}");
      let read: Vec<K> = counted(&tree).into_iter().map(|(kind, _)| kind).collect();
      assert_eq!(read, kinds, "{text}");
      assert!(syntactic_first_mixed(text).is_none(), "{text}");
    }
    // The predicate reading, at both roots: two predicates in the clause.
    let text = "type A<T> = T where T: B fragment<U>: C\nscalar S";
    for (root, tree, errors) in at_both_roots(text) {
      assert!(errors.is_empty(), "{root} {text}");
      let clause = first_of(&tree, K::WhereClause);
      assert_eq!(
        clause
          .children()
          .filter(|node: &SyntaxNode| node.kind() == K::WherePredicate)
          .count(),
        2,
        "{root} {text}"
      );
    }
    assert_eq!(syntactic_first(text), None, "{text}");
  }

  /// Where the probe that reads a shorthand query's `}` is cut by its bound, the `{` is left to the
  /// document, not discarded, so the query a production left in front of it is kept on both sides
  /// of the cut: three fields, and three hundred, more than the look-ahead's reach. One error, at
  /// the `{`, in both layers.
  #[test]
  fn a_shorthand_query_past_the_probes_reach_is_kept() {
    for fields in [3usize, 300] {
      let names: Vec<String> = (0..fields).map(|index| format!("f{index}")).collect();
      let text = format!("type A =\n{{ {} }}", names.join(" "));
      let at = text.find('{').expect("the query's brace");
      let parse = parse_at("mixed", &text);
      let tree: SyntaxNode = parse.syntax();
      let read: Vec<K> = counted(&tree).into_iter().map(|(kind, _)| kind).collect();
      assert_eq!(
        read,
        [K::TypeAliasDefinition, K::OperationDefinition],
        "{fields} fields"
      );
      assert_eq!(error_starts(&parse), [at], "{fields} fields");
      assert_eq!(
        syntactic_first_mixed(&text).map(|(_, span, _)| span),
        Some(at..at + 1),
        "{fields} fields"
      );
    }
  }

  /// A leading `::` at every path position, a `where` predicate's type and its bounds, an
  /// interface, a directive's name, an extension's target, a `use` tree, a root operation's type, a
  /// type condition and a fragment spread, is `leading-path-separator` in both layers, reported
  /// once, and the path behind it read.
  #[test]
  fn a_leading_separator_at_every_path_position_is_one_code_in_both_layers() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    for text in [
      "type Id<T> = T where T: ::Bound",
      "type Id<T> = T where T: A & ::Bound",
      "type Id<T> = T where ::T: Bound",
      "type T implements ::I { f: Int }",
      "type T implements A & ::I { f: Int }",
      "scalar S @::d",
      "extend scalar ::S @d",
      "use ::a",
      "schema { query: ::Q }",
    ] {
      let at = text.find("::").expect("the separator");
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from(LEADING), at..at + 2)),
        "{text}: {errors:?}"
      );
      assert_eq!(
        errors
          .iter()
          .filter(|(_, span)| *span == (at..at + 2))
          .count(),
        1,
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(LEADING), at..at + 2)),
        "{text}"
      );
    }
    for text in [
      "{ ... on ::T { f } }",
      "fragment F on ::T { f }",
      "{ ...::F }",
    ] {
      let at = text.find("::").expect("the separator");
      assert_eq!(
        error_starts(&parse_at("mixed", text)).first(),
        Some(&at),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(LEADING), at..at + 2)),
        "{text}"
      );
    }
  }

  /// A `where` predicate whose type takes arguments is read committed wherever no item can start at
  /// its name, so an error inside the arguments is the clause's, in both layers and through both
  /// doors: `G<[::Q]>: C` is `leading-path-separator` at its `::`, not a clause that ends at `G`.
  /// Behind an operation's or a fragment's keyword the token behind the arguments decides, read as
  /// tokens alike in both layers, and a `:` there reads the predicate committed too.
  #[test]
  fn an_error_inside_a_predicates_arguments_is_the_clauses_in_both_layers() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    for text in [
      "type A = T where T: B G<[::Q]>: C",
      "type A = T where T: B fragment<[::Q]>: C",
      "scalar S where T: B G<[::Q]>: C",
    ] {
      let at = text.find("::").expect("the separator");
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from(LEADING), at..at + 2)),
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(LEADING), at..at + 2)),
        "{text}"
      );
      assert_eq!(
        error_starts(&parse_at("mixed", text)).first(),
        Some(&at),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(LEADING), at..at + 2)),
        "{text}"
      );
    }
  }

  /// A `::` behind a value that completes and is no path, a `true`, a `false`, a `null` or a
  /// string, starts a value, and both layers refuse it at the `::` as `leading-path-separator`. The
  /// lossless layer's look-ahead behind a keyword read as a value took that `::` for the
  /// continuation of a path, read on to the `=`, and began an item at the keyword, so the first
  /// error it lent was an unexpected token at the `=`.
  #[test]
  fn a_separator_behind_a_literal_is_one_code_in_both_layers() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    for text in [
      "const X:T=[type true::=]",
      "const X:T=[type false::=]",
      "const X:T=[type null::=]",
      "const X:T=[use\"\"::=]",
    ] {
      let at = text.find("::").expect("the separator");
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from(LEADING), at..at + 2)),
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(LEADING), at..at + 2)),
        "{text}"
      );
    }
  }

  /// The control of [`a_separator_behind_a_literal_is_one_code_in_both_layers`]: a `::` behind a
  /// path's name goes on with the path, so a keyword read as a value in front of one is no item,
  /// and neither layer reports anything.
  #[test]
  fn a_separator_behind_a_path_goes_on_with_it() {
    for text in ["const X:T=[type a::b]", "const X:T=[type a::b::c]"] {
      let errors = lent(&Lossless::new(), text);
      assert!(errors.is_empty(), "{text}: {errors:?}");
      assert_eq!(syntactic_first(text), None, "{text}");
    }
  }

  /// The syntactic layer's first error for `text` at the mixed root under a nesting ceiling of
  /// `ceiling`, as its code and its primary span, read on a thread of its own: the layer is the
  /// heavier of the two per level, and a text at the lossless layer's wall is past what a test
  /// thread's stack holds in a debug build.
  fn syntactic_first_mixed_under(text: &str, ceiling: usize) -> Option<(String, Range<usize>)> {
    use smear::{
      lexer::{graphqlx::syntactic::SyntacticState, limits::SyntacticLimits},
      parser::graphqlx::{
        GraphQLx,
        ast::Document,
        error::GraphqlxErrors,
        syntactic::{GraphqlxLexer, document},
      },
    };
    use tokora::{Parse as _, Parser};

    std::thread::scope(|scope| {
      std::thread::Builder::new()
        .stack_size(64 * 1024 * 1024)
        .spawn_scoped(scope, || {
          let parsed: Result<Document<&str>, GraphqlxErrors<&str>> = Parser::with_parser::<
            '_,
            GraphqlxLexer<'_, str>,
            Document<&str>,
            GraphqlxErrors<&str>,
            _,
            GraphQLx,
          >(document)
          .parse_str_with_state(
            text,
            SyntacticState::new(SyntacticLimits::with_max_nesting_depth(ceiling)),
          );
          let errors = parsed.err()?;
          let error = errors.iter().next()?;
          let span = error.primary().span();
          Some((
            error.code().as_str().to_string(),
            span.map_or(0, |span| span.start())..span.map_or(0, |span| span.end()),
          ))
        })
        .expect("the thread starts")
        .join()
        .expect("the parse returns")
    })
  }

  /// The lossless layer's first error diagnostic for `text` at the mixed root under a requested
  /// nesting ceiling of `ceiling`: its span, which is zero-width where the parse refuses a depth.
  fn lossless_first_mixed_under(text: &str, ceiling: usize) -> Option<Range<usize>> {
    let parse = parse_document_with_limits(text, LosslessLimits::with_max_nesting_depth(ceiling));
    assert_eq!(
      parse.syntax().text().to_string(),
      text,
      "the tree spells its text"
    );
    parse
      .diagnostics()
      .iter()
      .find(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span())
  }

  /// An inline fragment with no selection set, in the innermost of the most selection sets the
  /// parse's wall allows, is refused where its `{` belongs, as the syntactic layer refuses it,
  /// `unexpected-token` at the `}`. The lossless layer took the frame the body would have held
  /// before it asked for the `{`, and at the wall refused that frame as the nesting limit, which
  /// ends the document. The cells are a requested ceiling of 112 against a wall of 96, and the
  /// depths either side of it.
  #[test]
  fn a_fragment_with_no_selection_set_at_the_wall_is_refused_at_the_brace_in_both_layers() {
    use smear::lexer::limits::HARD_MAX_GRAPHQLX;

    const UNEXPECTED: &str = "smear::syntax::unexpected-token";
    /// `open` selection sets open, an inline fragment with no body in the innermost, and a
    /// definition behind them.
    fn witness(open: usize, tail: &str) -> String {
      format!(
        "{{{}{tail}{} scalar Later",
        " f {".repeat(open - 1),
        "}".repeat(open)
      )
    }
    for open in [1, 2, HARD_MAX_GRAPHQLX - 1, HARD_MAX_GRAPHQLX] {
      // The two heads of an inline fragment that read a selection set behind them: a type
      // condition and a directive.
      for tail in [" ... on X", " ... @d"] {
        let text = witness(open, tail);
        let at = text.find('}').expect("the first closer");
        assert_eq!(
          syntactic_first_mixed_under(&text, 112),
          Some((String::from(UNEXPECTED), at..at + 1)),
          "{open} open, {tail}: the syntactic layer"
        );
        assert_eq!(
          lossless_first_mixed_under(&text, 112),
          Some(at..at + 1),
          "{open} open, {tail}: the lossless layer's first error stands at the `}}`, and no depth is refused"
        );
      }
    }
  }

  /// The converse of
  /// [`a_fragment_with_no_selection_set_at_the_wall_is_refused_at_the_brace_in_both_layers`]: a
  /// `{` that is there, the one past the wall, is still refused as a depth in both layers. The
  /// syntactic layer is given the wall as its ceiling and the lossless layer the 112 it clamps to
  /// it. The syntactic layer trips its lexer's tally, a `resource-limit`, where the lossless layer
  /// refuses a parser frame, the `nesting-limit` of a zero-width span where no token stands.
  #[test]
  fn a_brace_past_the_wall_is_still_refused_in_both_layers() {
    use smear::lexer::limits::HARD_MAX_GRAPHQLX;

    const RESOURCE: &str = "smear::syntax::resource-limit";
    let wall = HARD_MAX_GRAPHQLX;
    let text = format!("{}{}", "{ f ".repeat(wall + 1), "}".repeat(wall + 1));
    assert_eq!(
      syntactic_first_mixed_under(&text, wall).map(|(code, _)| code),
      Some(String::from(RESOURCE)),
      "the syntactic layer"
    );
    // Four bytes a level, so the refusal entering level `wall + 1` stands at `wall * 4`, where no
    // token is, and no `}` was the report.
    assert_eq!(
      lossless_first_mixed_under(&text, 112),
      Some(wall * 4..wall * 4),
      "the lossless layer"
    );
  }

  /// The GraphQLx twin of GraphQL's `a_brace_past_the_ceiling_is_still_refused_in_both_layers`:
  /// an opener one level past `MAX_NESTING_DEPTH` fails its lex before a parser frame is taken and
  /// is refused as `smear::syntax::resource-limit` at the offending opener's span in both layers,
  /// across `{`, `[`, `(` and `<`.
  #[test]
  fn a_brace_past_the_ceiling_is_still_refused_in_both_layers() {
    use smear::{
      lexer::limits::{MAX_NESTING_DEPTH, SyntacticLimits},
      parser::graphqlx::{Syntactic, error::GraphqlxError},
    };

    const RESOURCE: &str = "smear::syntax::resource-limit";
    let depth = MAX_NESTING_DEPTH + 1;

    // Executable-shaped braces at the mixed root, matching GraphQL's witness.
    let mixed_text = format!("{}{}", "{ f ".repeat(depth), "}".repeat(depth));
    let mixed_at = MAX_NESTING_DEPTH * 4;
    assert_eq!(&mixed_text[mixed_at..mixed_at + 1], "{");
    assert_eq!(
      syntactic_first_mixed_under(&mixed_text, MAX_NESTING_DEPTH),
      Some((String::from(RESOURCE), mixed_at..mixed_at + 1)),
      "mixed syntactic"
    );
    assert_eq!(
      lossless_first_mixed_under(&mixed_text, MAX_NESTING_DEPTH),
      Some(mixed_at..mixed_at + 1),
      "mixed lossless"
    );

    // All four GraphQLx nesting openers through `Layer::type_system_document`.
    let mod_text = format!("{}{}", "mod m { ".repeat(depth), "}".repeat(depth));
    let mod_at = MAX_NESTING_DEPTH * 8 + 6;
    assert_eq!(&mod_text[mod_at..mod_at + 1], "{");

    let list_prefix = "type T { f: ";
    let list_text = format!(
      "{list_prefix}{}Int{} }}",
      "[".repeat(MAX_NESTING_DEPTH),
      "]".repeat(MAX_NESTING_DEPTH),
    );
    let list_at = list_prefix.len() + (MAX_NESTING_DEPTH - 1);
    assert_eq!(&list_text[list_at..list_at + 1], "[");

    let paren_prefix = "input I { a: T = ";
    let paren_text = format!(
      "{paren_prefix}{}1{} }}",
      "U(".repeat(MAX_NESTING_DEPTH),
      ")".repeat(MAX_NESTING_DEPTH),
    );
    let paren_at = paren_prefix.len() + (MAX_NESTING_DEPTH - 1) * 2 + 1;
    assert_eq!(&paren_text[paren_at..paren_at + 1], "(");

    let angle_prefix = "type T { f: ";
    let angle_text = format!(
      "{angle_prefix}{}Int{} }}",
      "A<".repeat(MAX_NESTING_DEPTH),
      ">".repeat(MAX_NESTING_DEPTH),
    );
    let angle_at = angle_prefix.len() + (MAX_NESTING_DEPTH - 1) * 2 + 1;
    assert_eq!(&angle_text[angle_at..angle_at + 1], "<");

    for (label, text, at) in [
      ("`{`", mod_text.as_str(), mod_at),
      ("`[`", list_text.as_str(), list_at),
      ("`(`", paren_text.as_str(), paren_at),
      ("`<`", angle_text.as_str(), angle_at),
    ] {
      let ours = lent(
        &Lossless::with_limits(LosslessLimits::with_max_nesting_depth(MAX_NESTING_DEPTH)),
        text,
      );
      let mut syntactic: Vec<GraphqlxError<&str>> = Vec::new();
      let _ = Syntactic::with_limits(SyntacticLimits::with_max_nesting_depth(MAX_NESTING_DEPTH))
        .type_system_document(text, &mut syntactic);
      let theirs: Vec<(String, Range<usize>)> = syntactic
        .iter()
        .map(|error| {
          let span = error.primary().span();
          (
            error.code().as_str().to_string(),
            span.map_or(0, |s| s.start())..span.map_or(0, |s| s.end()),
          )
        })
        .collect();
      assert_eq!(
        theirs.first(),
        Some(&(String::from(RESOURCE), at..at + 1)),
        "{label} syntactic: {theirs:?}"
      );
      assert_eq!(
        ours.first(),
        Some(&(String::from(RESOURCE), at..at + 1)),
        "{label} lossless: {ours:?}"
      );
    }
  }

  /// Every GraphQLx token-limit trip (`LosslessLimits::max_tokens`) carries the offending token's
  /// span in both the lent `Diagnose` error and `Parse::diagnostics()`, including a ceiling of
  /// zero at offset 0 (whose span is the first token, not `0..0`).
  #[test]
  fn a_token_limit_trip_is_reported_at_the_offending_token() {
    const RESOURCE: &str = "smear::syntax::resource-limit";

    for (text, ceiling, want) in [
      ("type T { f: Int }", 0, 0..4),
      ("type T { f: Int }", 4, 7..8),
      ("type T { f: Int }", 6, 9..10),
      ("mod m { }", 3, 5..6),
      ("type T{}", 4, 7..8),
      ("type ? {}", 2, 5..6),
    ] {
      let limits = LosslessLimits::default().with_max_tokens(ceiling);
      let shown = lent(&Lossless::with_limits(limits), text);
      assert_eq!(
        shown.first(),
        Some(&(String::from(RESOURCE), want.clone())),
        "type_system_document {text:?} under max_tokens({ceiling}): {shown:?}"
      );

      let parse = parse_document_with_limits(text, limits);
      assert_eq!(parse.syntax().text().to_string(), text);
      let first = parse
        .diagnostics()
        .iter()
        .find(|d| d.severity() == Severity::Error)
        .map(|d| d.span());
      assert_eq!(
        first,
        Some(want),
        "parse_document_with_limits {text:?} under max_tokens({ceiling})"
      );
    }
  }

  /// A token a run's production is written with and cannot take where it stands is the run's first
  /// error in both layers, at that token. The lossless layer's look-ahead behind a keyword read it
  /// as the continuation of the type arguments the run reads, took the token, read on to the one
  /// that ends the head, and began an item there, so its first error stood at the token behind: a
  /// `!`, a `::` or a root behind a parameter's name is refused, where a type's are taken, and an
  /// operator behind a value is refused at itself, where a path's `::` is not.
  #[test]
  fn a_token_a_run_refuses_is_the_first_error_in_both_layers() {
    const UNEXPECTED: &str = "smear::syntax::unexpected-token";
    for (text, token) in [
      // A definition's type parameters: names, each with a default behind its `=`.
      ("type A<type B! { f:T }", "!"),
      ("type A<type B:: { f:T }", "::"),
      ("type A<type B~ { f:T }", "~"),
      ("type A<type B^ { f:T }", "^"),
      ("type A<type B.. { f:T }", ".."),
      ("type A<T type B! { f:T }", "!"),
      ("interface A<type B! { f:T }", "!"),
      ("type A<scalar B! = 1", "!"),
      // A value list's values, and a set's members: no operator, and no `!` but a collection's.
      ("const X:T = [type B + :]", "+"),
      ("const X:T = [type B - :]", "-"),
      ("const X:T = [type B * :]", "*"),
      ("const X:T = [type B / :]", "/"),
      ("const X:T = [type B % :]", "%"),
      ("const X:T = [type B & :]", "&"),
      ("const X:T = [type B | :]", "|"),
      ("const X:T = [type B ! :]", "!"),
      ("const X:T = set!{type B + :}", "+"),
    ] {
      let at = text.find(token).expect("the token");
      let span = at..at + token.len();
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&(String::from(UNEXPECTED), span.clone())),
        "{text}"
      );
      assert_eq!(
        syntactic_first(text),
        Some((String::from(UNEXPECTED), span.clone())),
        "{text}"
      );
      assert_eq!(
        first_error_span(&parse_at("mixed", text)),
        Some(span.clone()),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some((String::from(UNEXPECTED), span)),
        "{text}"
      );
    }
  }

  /// The control of [`a_token_a_run_refuses_is_the_first_error_in_both_layers`]: where the token
  /// behind a keyword and its name is no part of the run, the run ends in front of the item that
  /// starts there, and the token it cannot go on at is its first error. A parameter list takes the
  /// `= T` behind a name as the parameter's default, so one that reaches the end of the input
  /// unclosed reports its `<`, where an unclosed delimiter is reported, in both layers.
  #[test]
  fn a_run_that_cannot_go_on_still_ends_in_front_of_an_item() {
    for (text, token) in [
      ("type A<type B { f:T }", "{"),
      ("type A<type B = T", "<"),
      ("type A<T type B = T", "<"),
      ("const X:T = [type B : T]", ":"),
      ("const X:T = [type B = 1]", "="),
      ("const X:T = set!{type B : T}", ":"),
    ] {
      let at = text.rfind(token).expect("the token");
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first().map(|(_, span)| span.clone()),
        Some(at..at + token.len()),
        "{text}: {errors:?}"
      );
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(at..at + token.len()),
        "{text}"
      );
    }
  }

  /// A `use` item whose tree begins with `::` is refused at the `::`, `leading-path-separator`,
  /// through both documents' doors in both layers, and the lossless tree keeps the `::` and the
  /// path behind it inside the item.
  #[test]
  fn a_use_items_leading_separator_is_one_code_through_both_doors() {
    const LEADING: &str = "smear::syntax::leading-path-separator";
    let text = "use ::Q";
    let at = text.find("::").expect("the separator");
    for (root, tree, errors) in at_both_roots(text) {
      assert_eq!(errors.len(), 1, "{root}: {errors:?}");
      assert_eq!(errors.first(), Some(&(at..at + 2)), "{root}");
      assert_eq!(
        counted(&tree),
        [(K::UseDefinition, String::from(text))],
        "{root}"
      );
    }
    assert_eq!(
      lent(&Lossless::new(), text).first(),
      Some(&(String::from(LEADING), at..at + 2))
    );
    assert_eq!(
      syntactic_first(text),
      Some((String::from(LEADING), at..at + 2))
    );
    assert_eq!(
      syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
      Some((String::from(LEADING), at..at + 2))
    );
  }

  /// The probe at a run's later head reads what its own decision asks of where the probe at an
  /// earlier head stopped short of it, so no deciding token is skipped. Behind `directive X`, the
  /// probe at `type` reads the `=` behind `B`, and both roots keep the alias `B`, the arguments'
  /// `>` reported missing at the `=`, as the syntactic layer reports it.
  #[test]
  fn a_runs_later_head_reads_the_token_that_decides_it() {
    let text = "type A = Box<directive X type B = T";
    let at = text.rfind('=').expect("the alias's `=`");
    for (root, tree, errors) in at_both_roots(text) {
      assert_eq!(errors.first(), Some(&(at..at + 1)), "{root}");
      assert_eq!(
        counted(&tree),
        [
          (
            K::TypeAliasDefinition,
            String::from("type A = Box<directive X")
          ),
          (K::TypeAliasDefinition, String::from("type B = T")),
        ],
        "{root}"
      );
    }
    let first = syntactic_first(text);
    assert_eq!(
      first.as_ref().map(|(_, span)| span.clone()),
      Some(at..at + 1)
    );
    assert_eq!(lent(&Lossless::new(), text).first(), first.as_ref());
  }

  /// A `where` clause reads the token behind its last predicate alone, and the one behind that only
  /// where the first may head a predicate, so a lexical error behind a token that ends the clause
  /// is met where the parse reads it: in both layers and through both doors, the first error is the
  /// stray `)`.
  #[test]
  fn a_where_clause_reads_no_token_behind_its_end() {
    for text in ["type A = Int where T: U ) 0x)", "scalar S where T: U ) 0x)"] {
      let at = text.find(')').expect("the stray closer");
      let unexpected = (String::from("smear::syntax::unexpected-token"), at..at + 1);
      assert_eq!(
        lent(&Lossless::new(), text).first(),
        Some(&unexpected),
        "{text}"
      );
      assert_eq!(syntactic_first(text), Some(unexpected.clone()), "{text}");
      assert_eq!(
        error_starts(&parse_at("mixed", text)).first(),
        Some(&at),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
        Some(unexpected),
        "{text}"
      );
    }
  }

  /// A probe reports nothing. The read that asks whether `scalar` starts an item reads the `""`
  /// behind it, which settles that, and the string is a head a later probe of the same loop asks
  /// at, so the read goes on behind it and meets the unknown character: a lexical error ahead,
  /// which it reports nothing of and decides nothing on. So both layers' first error is the `)` the
  /// typed value misses at `scalar`, at both roots, and the lossless layer reports the `?` where
  /// its parse reads it, behind that.
  #[test]
  fn a_probe_reports_no_lexical_error_it_meets() {
    let text = "const X: T = V(1 scalar\"\"?x)";
    let at = text.find("scalar").expect("the keyword");
    let unexpected = (
      String::from("smear::syntax::unexpected-token"),
      at..at + "scalar".len(),
    );
    let errors = lent(&Lossless::new(), text);
    assert_eq!(errors.first(), Some(&unexpected), "{text}");
    let unknown = text.find('?').expect("the unknown character");
    assert!(
      errors
        .iter()
        .skip(1)
        .any(|(code, span)| code == "smear::syntax::unknown-character"
          && *span == (unknown..unknown + 1)),
      "{text}: {errors:?}"
    );
    assert_eq!(syntactic_first(text), Some(unexpected.clone()), "{text}");
    assert_eq!(
      error_starts(&parse_at("mixed", text)).first(),
      Some(&at),
      "{text}"
    );
    assert_eq!(
      syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
      Some(unexpected),
      "{text}"
    );
  }

  /// A lexical error inside the arguments of a predicate whose type is named like a fragment's
  /// keyword is no end of them. At a type-system root no fragment starts behind the clause, and the
  /// predicate is read directly; at a mixed root the read ahead of the arguments meets the error
  /// and decides nothing on it, and the predicate is read. So both layers report the unknown
  /// character first, at both roots.
  #[test]
  fn a_lexical_error_in_a_predicates_arguments_is_the_predicates() {
    let text = "type A = T where T: B fragment<X?>: C";
    let at = text.find('?').expect("the unknown character");
    let unknown = (String::from("smear::syntax::unknown-character"), at..at + 1);
    assert_eq!(
      lent(&Lossless::new(), text).first(),
      Some(&unknown),
      "{text}"
    );
    assert_eq!(syntactic_first(text), Some(unknown.clone()), "{text}");
    assert_eq!(
      error_starts(&parse_at("mixed", text)).first(),
      Some(&at),
      "{text}"
    );
    assert_eq!(
      syntactic_first_mixed(text).map(|(code, span, _)| (code, span)),
      Some(unknown),
      "{text}"
    );
  }

  /// Where no executable definition starts behind a definition, at a type-system root, a name
  /// spelled like a fragment's keyword with a `<` behind it heads a predicate, read directly in
  /// both layers, and the `:` it misses at `F` is both layers' first error. At a mixed root the
  /// fragment starts behind the clause, and the text is valid in both layers.
  #[test]
  fn a_fragments_keyword_heads_a_predicate_where_no_fragment_starts() {
    let text = "type A = T where T: B fragment<X> F on Y { f }";
    let at = text.find(" F ").expect("the fragment's name") + 1;
    let unexpected = (String::from("smear::syntax::unexpected-token"), at..at + 1);
    assert_eq!(
      lent(&Lossless::new(), text).first(),
      Some(&unexpected),
      "{text}"
    );
    assert_eq!(syntactic_first(text), Some(unexpected), "{text}");
    assert_eq!(
      error_starts(&parse_at("mixed", text)),
      Vec::<usize>::new(),
      "{text}"
    );
    assert_eq!(syntactic_first_mixed(text), None, "{text}");
  }

  /// A run of heads longer than the look-ahead's cap reads as written in both layers, at both
  /// roots: 260 values spelled `type`, four blanks apart, are one list with no error.
  /// `the_probes_lex_each_token_at_most_twice` holds what the lossless layer lexes for it.
  #[test]
  fn a_run_longer_than_the_cap_reads_as_written_in_both_layers() {
    let values: Vec<&str> = (0..260).map(|_| "type").collect();
    let text = format!("const C: T = [{}]", values.join("    "));
    for (root, _, errors) in at_both_roots(&text) {
      assert!(errors.is_empty(), "{root}: {errors:?}");
    }
    assert_eq!(syntactic_first(&text), None);
    assert!(syntactic_first_mixed(&text).is_none());
  }

  /// al8n/smear#326's residue, by design: a run left open reads an item's head as its own
  /// continuation wherever every token of the head can be one, as the syntactic layer reads it, so
  /// the item behind is dropped in both layers alike. `scalar S` is two type arguments here, and
  /// both layers' first error is the one the syntactic layer makes.
  #[test]
  fn a_run_reads_an_items_head_it_can_continue_with() {
    for text in ["type A = Box<T scalar S", "const C: T = [1 scalar S"] {
      for (root, tree, _) in at_both_roots(text) {
        assert!(!holds(&tree, K::ScalarTypeDefinition), "{root} {text}");
      }
      assert_eq!(
        lent(&Lossless::new(), text).first().cloned(),
        syntactic_first(text),
        "{text}"
      );
    }
  }

  /// The names of the objects `tree` holds.
  fn scalars_and_objects(tree: &SyntaxNode) -> Vec<String> {
    tree
      .descendants()
      .filter(|node: &SyntaxNode| node.kind() == K::ObjectTypeDefinition)
      .filter_map(|node: SyntaxNode| {
        node
          .children()
          .find(|child: &SyntaxNode| child.kind() == K::DefinitionName)
      })
      .map(|name: SyntaxNode| name.text().to_string().trim().to_string())
      .collect()
  }

  /// A `{` in a constant's name's place fails the constant as an entry, at both roots: one report,
  /// at the `{`, and the resync takes the braces up to the next definition, so no query is built
  /// of them. Behind a failed member the resync stops at the block's `const` and the same holds,
  /// one report more. Where no definition follows, the fallback takes one token and the root
  /// reports the rest, as for any failed entry; no count is pinned for that.
  #[test]
  fn a_brace_in_a_constants_names_place_fails_the_entry() {
    for (text, at) in [
      ("const { a }\nscalar S", std::slice::from_ref(&(6..7))),
      (
        "input I { a b: T = const { x } }\nscalar S",
        &[12..13, 25..26][..],
      ),
    ] {
      for (root, tree, errors) in at_both_roots(text) {
        assert_eq!(errors, at, "{root} {text}");
        assert!(!holds(&tree, K::OperationDefinition), "{root} {text}");
        assert!(
          holds(&tree, K::ScalarTypeDefinition),
          "{root} {text}: `S` kept"
        );
      }
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        at.first().cloned(),
        "{text}"
      );
      assert_eq!(
        syntactic_first_mixed(text).map(|(_, span, _)| span),
        at.first().cloned(),
        "{text}"
      );
    }
  }

  /// What goes on behind an item's value is refused once, at the operator, and the definition after
  /// it is kept; a block among the run's operands is read as a block.
  #[test]
  fn a_run_at_an_items_end_is_one_report_at_its_operator() {
    let text = "const X: i32 = 1 + type T { f: Int }";
    for (root, tree, errors) in at_both_roots(text) {
      assert_eq!(errors, std::slice::from_ref(&(17..18)), "{root} {text}");
      assert_eq!(scalars_and_objects(&tree), ["T"], "{root} {text}");
    }
    assert_eq!(syntactic_first(text).map(|(_, span)| span), Some(17..18));

    let text = "const X: i32 = 1 + const { 2 }";
    for (root, tree, errors) in at_both_roots(text) {
      assert_eq!(errors, std::slice::from_ref(&(17..18)), "{root} {text}");
      assert!(holds(&tree, K::ConstBlock), "{root} {text}: the block");
    }
    assert_eq!(syntactic_first(text).map(|(_, span)| span), Some(17..18));
  }

  /// Whether a run at an item's end meets the next item's name is read across any trivia behind the
  /// name, so a comment between the keyword and the name keeps the item as a blank does: one
  /// report, at the operator, in both layers, and the scalar kept at both roots.
  #[test]
  fn a_run_meets_the_next_item_across_any_trivia() {
    for text in [
      "const C: T = 1 +\nscalar S",
      "const C: T = 1 +\nscalar # comment\nS",
      "const C: T = 1 +\nscalar   \n\n  S",
    ] {
      for (root, tree, errors) in at_both_roots(text) {
        assert_eq!(errors, std::slice::from_ref(&(15..16)), "{root} {text}");
        let scalars: Vec<String> = counted(&tree)
          .into_iter()
          .filter(|(kind, _)| *kind == K::ScalarTypeDefinition)
          .map(|(_, written)| written)
          .collect();
        assert_eq!(scalars.len(), 1, "{root} {text}: {scalars:?}");
        assert!(scalars[0].starts_with("scalar"), "{root} {text}");
        assert!(scalars[0].ends_with('S'), "{root} {text}");
      }
      assert_eq!(
        syntactic_first(text).map(|(_, span)| span),
        Some(15..16),
        "{text}"
      );
    }
  }

  /// A block at an item's end that ends on a dangling operator turns the block's mode off at its
  /// `}`: the comma after it is trivia again, the enum behind it holds its two values, and the one
  /// report is at the `}`.
  #[test]
  fn the_mode_is_off_after_a_block_at_an_items_end() {
    let text = "const X: i32 = const { 1 + }\nenum E { A, B }";
    let parsed = read(text);
    assert_eq!(parsed.reports, 1, "{text}");
    assert_eq!(error_spans(text), std::slice::from_ref(&(27..28)), "{text}");
    let values = first_of(&parsed.tree, K::EnumValuesDefinition);
    assert_eq!(
      values
        .children()
        .filter(|node: &SyntaxNode| node.kind() == K::EnumValueDefinition)
        .count(),
      2,
      "{text}"
    );
    assert!(
      values
        .descendants_with_tokens()
        .any(|element| element.kind() == K::Comma),
      "{text}: the comma is a trivia leaf"
    );
  }

  /// An executable document holds no constant: both layers refuse at `const`, as at any other
  /// type-system keyword.
  #[test]
  fn a_constant_in_an_executable_document_is_refused_at_its_keyword() {
    use smear::parser::graphqlx::{
      GraphQLx,
      ast::ExecutableDocument,
      error::GraphqlxErrors,
      syntactic::{GraphqlxLexer, executable_document},
    };
    use tokora::{Parse as _, Parser};

    let text = "const X: i32 = 1";
    let errors: Vec<Range<usize>> = parse_executable_document(text)
      .diagnostics()
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(|diagnostic| diagnostic.span())
      .collect();
    assert_eq!(errors.first(), Some(&(0..5)), "{errors:?}");
    let refused: GraphqlxErrors<&str> = Parser::with_parser::<
      '_,
      GraphqlxLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlxErrors<&str>,
      _,
      GraphQLx,
    >(executable_document)
    .parse_str(text)
    .expect_err("an executable document holds no constant");
    let first = refused.iter().next().expect("one error");
    let span = first.primary().span().expect("a span");
    assert_eq!(span.start()..span.end(), 0..5);
  }

  /// A header list that lost its `)` in front of a constant: the list's last name is `const`, an
  /// argument's, and both layers' first error is the `:` it misses, at `X`. The lossless layer's
  /// stop leaves the constant, which the root then reads.
  #[test]
  fn a_header_list_that_lost_its_closer_leaves_a_constant_behind_it() {
    let text = "type T @d(x: 1 const X: i32 = 1";
    let errors = lent(&Lossless::new(), text);
    assert_eq!(
      errors.first().map(|(_, span)| span.clone()),
      Some(21..22),
      "{errors:?}"
    );
    assert_eq!(errors.first().cloned(), syntactic_first(text), "{text}");
    assert!(holds(&read(text).tree, K::ConstDefinition), "{text}");
  }

  /// A location spelled `const` ends the locations where a constant's name, its `:` and its type's
  /// first step follow it, the location rule's head for a constant: the root reads the constant,
  /// and the first error is the location's, at `const`, as the syntactic layer's is. A word of the
  /// same length that names nothing is a location still, and the constant behind it is lost.
  #[test]
  fn a_location_spelled_const_ends_the_locations_in_front_of_a_constant() {
    let text = "directive @d on const X: i32 = 1";
    let control = "directive @d on konst X: i32 = 1";
    holds_location_rows(&[
      (
        text,
        BOTH,
        &[
          (K::DirectiveDefinition, "directive @d on"),
          (K::ConstDefinition, "const X: i32 = 1"),
        ],
        &[],
        Some(("const", 0)),
      ),
      (
        control,
        BOTH,
        &[(K::DirectiveDefinition, "directive @d on konst")],
        &["konst"],
        Some(("konst", 0)),
      ),
    ]);
    for (root, tree, _) in at_both_roots(control) {
      assert!(!holds(&tree, K::ConstDefinition), "{root} {control}");
    }
    assert_eq!(
      syntactic_first(text).map(|(_, span)| span),
      Some(16..21),
      "{text}"
    );
    assert_eq!(
      syntactic_first(control).map(|(_, span)| span),
      Some(16..21),
      "{control}"
    );
  }

  /// A constant's type cut short is the type's own report and nothing of the constant's: at the end
  /// of input the end, then the `[` left open; at a module's `}` the one report the list makes
  /// there.
  #[test]
  fn a_constants_truncated_type_is_the_types_report_alone() {
    let text = "const X: [";
    let errors = lent(&Lossless::new(), text);
    assert_eq!(
      errors
        .iter()
        .map(|(_, span)| span.clone())
        .collect::<Vec<_>>(),
      [10..10, 9..10],
      "{text}: {errors:?}"
    );
    assert_eq!(errors.first().cloned(), syntactic_first(text), "{text}");

    let text = "mod m { const X: [T }";
    assert_eq!(error_spans(text), std::slice::from_ref(&(20..21)), "{text}");
    assert_eq!(syntactic_first(text).map(|(_, span)| span), Some(20..21));
  }

  /// A constant's type parameters cut short at the end of input are two reports at the one `<`: the
  /// refusal of the parameters, then the `<` left open. The constant adds nothing behind them. It
  /// is a truncation of a refused part.
  #[test]
  fn a_constants_truncated_type_parameters_are_two_reports_at_the_angle() {
    let text = "const MAX<T";
    assert_eq!(
      lent(&Lossless::new(), text),
      [
        (String::from("smear::syntax::unexpected-token"), 9..10),
        (String::from("smear::syntax::unclosed-delimiter"), 9..10),
      ],
      "{text}"
    );
    assert_eq!(
      syntactic_first(text),
      Some((String::from("smear::syntax::unexpected-token"), 9..10)),
      "{text}"
    );
  }

  // ── A stray closer, and empty type arguments ───────────────────────────────────────────────

  /// A closer no production around an operand reads, standing where the operand should, closes
  /// nothing: it is the operand's junk, one report, and the run behind it stops in front of the
  /// next operator, so the expression keeps what follows it.
  #[test]
  fn a_stray_closer_where_an_operand_stands_keeps_the_rest_of_the_expression() {
    let text = "input I { a: T = const { 1 + ) * 2 } }";
    let errors = lent(&Lossless::new(), text);
    assert_eq!(
      errors,
      [(String::from("smear::syntax::unexpected-token"), 29..30)],
      "{text}"
    );
    assert_eq!(syntactic_first(text), errors.first().cloned(), "{text}");
    let parsed = read(text);
    let expression = first_of(&first_of(&parsed.tree, K::ConstBlock), K::Expression);
    assert_eq!(
      significant(&expression),
      [K::IntValue, K::Plus, K::Error, K::Asterisk, K::IntValue],
      "{text}: `* 2` stays in the expression"
    );
  }

  /// The same class at the two other places a block's productions met a closer that nothing around
  /// them reads: a type's place inside a typed form's arguments, and a typed form's body. Each is
  /// one report, at the closer, in both layers.
  #[test]
  fn a_stray_closer_in_a_typed_forms_type_or_body_is_one_report() {
    for (text, at) in [
      ("input I { a: T = const { Box<[)]>(1) } }", 30..31),
      ("input I { a: T = const { Box<u8> ) } }", 33..34),
    ] {
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors,
        [(String::from("smear::syntax::unexpected-token"), at)],
        "{text}"
      );
      assert_eq!(syntactic_first(text), errors.first().cloned(), "{text}");
    }
  }

  /// Type arguments that hold no type are refused at their `>`, against a type, in both layers, at
  /// whatever depth a typed form's arguments nest them, in a block and out of one.
  #[test]
  fn empty_type_arguments_nested_in_a_typed_form_are_one_error_in_both_layers() {
    for (text, at) in [
      ("input I { a: T = const { Outer<Inner<>>(1) } }", 37..38),
      ("input I { a: T = const { A<B<C<>>>(1) } }", 31..32),
      ("input I { a: T = Outer<Inner<>>(1) }", 29..30),
    ] {
      let errors = lent(&Lossless::new(), text);
      assert_eq!(
        errors.first(),
        Some(&(String::from("smear::syntax::unexpected-token"), at)),
        "{text}: {errors:?}"
      );
      assert_eq!(syntactic_first(text), errors.first().cloned(), "{text}");
    }
  }

  // ── Through the analyzer ───────────────────────────────────────────────────────────────────

  #[cfg(feature = "analysis")]
  mod analysis {
    use smear::{
      analysis::graphqlx::{
        DefId, Layout, Limits, Model, ModuleId, Options, Package, SourceFile, Tier, analyze_with,
      },
      parser::graphqlx::Lossless,
    };

    /// The names of the definitions `module` holds, in id order.
    fn names(model: &Model, module: ModuleId) -> Vec<&str> {
      model
        .module(module)
        .defs()
        .into_iter()
        .map(|id: DefId| model.def(id).name())
        .collect()
    }

    #[test]
    fn a_broken_module_never_declares_its_items_at_the_files_root() {
      for (text, name, in_the_module) in [
        ("mod m { scalar X type T { f } }", "X", true),
        // A name the root must not gain whatever a module may do with it.
        ("mod m { scalar Int type T { f } }", "Int", false),
      ] {
        let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
          .with_files([SourceFile::new("schema.graphqlx", text)]);
        let (analysis, _trees) = analyze_with(
          &Lossless::new(),
          &root,
          &[],
          &Limits::new(),
          &Options::new(),
        );
        let model: &Model = analysis.model();
        let app_root: ModuleId = model.package(model.root_package()).root_module();
        assert!(
          !names(model, app_root).contains(&name),
          "{text}: the file's root declares `{name}`"
        );
        if in_the_module {
          let m: ModuleId = model.module_by_path("^::app::m").expect("the `mod m`");
          assert_eq!(names(model, m), [name], "{text}");
        }
      }
    }

    /// The external review's witness through the analyzer: `B` is declared in `n`, where its
    /// braces put it, and nothing named `B` in `m`. A skip blind to which closer answers which
    /// opener declared `m::B`, and no module `n`.
    #[test]
    fn the_witness_declares_each_item_in_the_module_its_braces_give_it() {
      let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
        .with_files([SourceFile::new("schema.graphqlx", super::WITNESS)]);
      let (analysis, _trees) = analyze_with(
        &Lossless::new(),
        &root,
        &[],
        &Limits::new(),
        &Options::new(),
      );
      let model: &Model = analysis.model();
      let m: ModuleId = model.module_by_path("^::app::m").expect("the `mod m`");
      let n: ModuleId = model.module_by_path("^::app::n").expect("the `mod n`");
      assert!(!names(model, m).contains(&"B"), "`m` declares `B`");
      assert_eq!(names(model, n), ["B"]);
    }
  }
}
