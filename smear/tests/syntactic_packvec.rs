#![cfg(all(
  feature = "packvec_0_2",
  any(feature = "std", feature = "alloc"),
  any(feature = "graphql", feature = "graphqlx")
))]

//! Both dialects' syntactic lexers and parsers take packvec's byte vector and UTF-8 handle as
//! sources, each at two budgets.
//!
//! The default and the zero budget of `Vec<u8>` are byte sources, those of `Utf8Vec` are text
//! sources, and each is a `Source` of its own rather than a view the test took first. A
//! document must lex and parse through every one of them to what the same text gives as `&str`,
//! and a byte source must refuse the strings and comments that are not well-formed UTF-8 exactly
//! as `&[u8]` does, which is the rule `DelegateStringError::UTF8` selects (smear#246, smear#251).
//! A text source cannot hold such bytes, so only the byte forms are held to the refusal.
//!
//! What each cell compares is a projection both sides can produce: the kind and the span of every
//! item a lexer yields, and the span and the entry count of a parsed document. The token payloads
//! and the error values are compared by `tests/oracle.rs`, which drives the same sources over the
//! whole fixture corpus.

/// The kind and the span of every item a syntactic lexer yields, `None` for an item that is an
/// error.
macro_rules! lex_all {
  ($tokens:expr) => {{
    let mut items = Vec::new();
    for item in $tokens {
      let kind = match item.data {
        Lexed::Token(token) => Some(format!("{:?}", token.kind())),
        Lexed::Error(_) => None,
      };
      items.push((kind, item.span.start(), item.span.end()));
    }
    items
  }};
}

/// The errors of the first item of a syntactic lexer, which must be a refusal.
macro_rules! refusal {
  ($tokens:expr) => {
    match $tokens.next().map(|item| item.data) {
      Some(Lexed::Error(errors)) => errors,
      other => panic!("expected a refusal, got {other:?}"),
    }
  };
}

#[cfg(feature = "graphql")]
mod graphql {
  use smear::lexer::{Tokens, graphql::syntactic::SyntacticLexer, tokora::lexer::Lexed};

  /// A document with every entry kind, and non-ASCII where a source type's text rule matters: a
  /// comment, a block-string description and inline strings.
  const DOC: &str = r#"# café — a comment
"""A block description, with a multi-byte dash — and 中文."""
type Query { user(id: ID!, tag: String = "naïve"): User @deprecated(reason: "é") }
query Q($v: Int = 3, $f: Float = 1.5e3) { user(id: "1") { ...F, id } }
fragment F on User { name }
extend type Query { other(list: [Int] = [1, 2, 3]): Int }
"#;

  /// An inline string, a block string and a comment that are not well-formed UTF-8.
  const ILL_FORMED: [&[u8]; 3] = [b"\"a\xffb\"", b"\"\"\"a\xffb\"\"\"", b"#a\xffb\nx"];

  #[test]
  fn the_four_texts_lex_like_str() {
    let want = lex_all!(Tokens::<SyntacticLexer<'_>>::new(DOC));
    assert!(
      want.iter().all(|(kind, _, _)| kind.is_some()),
      "the document must lex without an error item: {want:?}"
    );
    assert!(want.len() > 50, "only {} items", want.len());

    macro_rules! lexes_like_str {
      ($source:ty, $label:literal) => {{
        let owned = <$source as crate::Make>::make(DOC);
        assert_eq!(
          lex_all!(Tokens::<SyntacticLexer<'_, $source>>::new(&owned)),
          want,
          $label
        );
      }};
    }

    lexes_like_str!(crate::PackBytes, "default-budget Vec<u8>");
    lexes_like_str!(crate::PackHeapBytes, "zero-budget Vec<u8>");
    lexes_like_str!(crate::PackText, "default-budget Utf8Vec");
    lexes_like_str!(crate::PackHeapText, "zero-budget Utf8Vec");
  }

  #[test]
  fn the_two_byte_texts_refuse_what_a_byte_slice_refuses() {
    for doc in ILL_FORMED {
      let want = refusal!(Tokens::<SyntacticLexer<'_, [u8]>>::new(doc));

      let owned = crate::PackBytes::copy_from_slice(doc);
      assert_eq!(
        refusal!(Tokens::<SyntacticLexer<'_, crate::PackBytes>>::new(&owned)),
        want,
        "shared Bytes: {}",
        doc.escape_ascii()
      );

      let owned = crate::PackHeapBytes::copy_from_slice(doc);
      assert_eq!(
        refusal!(Tokens::<SyntacticLexer<'_, crate::PackHeapBytes>>::new(
          &owned
        )),
        want,
        "compact Bytes: {}",
        doc.escape_ascii()
      );
    }
  }

  #[cfg(feature = "parser")]
  mod parse {
    use smear::parser::graphql::{syntactic as graphql_syntactic, syntactic::document};

    use super::DOC;

    /// The span and the entry count of the document the syntactic parser reads from `DOC` as the
    /// source type `$source`.
    macro_rules! outline {
      ($source:ty) => {{
        let owned = <$source as crate::Make>::make(DOC);
        let parsed =
          graphql_syntactic::parse::<$source, _>(document, &owned).expect("the document parses");
        (
          parsed.span().start(),
          parsed.span().end(),
          parsed.definitions().len(),
        )
      }};
    }

    #[test]
    fn the_four_texts_parse_like_str() {
      let parsed = graphql_syntactic::parse(document, DOC).expect("the document parses");
      let want = (
        parsed.span().start(),
        parsed.span().end(),
        parsed.definitions().len(),
      );
      assert_eq!(want.2, 4, "a type, a query, a fragment and an extension");

      assert_eq!(outline!(crate::PackBytes), want, "default-budget Vec<u8>");
      assert_eq!(outline!(crate::PackHeapBytes), want, "zero-budget Vec<u8>");
      assert_eq!(outline!(crate::PackText), want, "default-budget Utf8Vec");
      assert_eq!(outline!(crate::PackHeapText), want, "zero-budget Utf8Vec");
    }
  }
}

#[cfg(feature = "graphqlx")]
mod graphqlx {
  use smear::lexer::{Tokens, graphqlx::syntactic::SyntacticLexer, tokora::lexer::Lexed};

  /// A document with every entry kind, and non-ASCII where a source type's text rule matters: a
  /// comment and a block-string description.
  const DOC: &str = r#"# café — a comment
use "./types"::{User}
"""A documented type — and 中文.""" type User<T> where T: Node { id: ID }
query GetUser { user { id } }
extend type User<String> { displayName: String }
"#;

  /// An inline string, a block string and a comment that are not well-formed UTF-8.
  const ILL_FORMED: [&[u8]; 3] = [b"\"a\xffb\"", b"\"\"\"a\xffb\"\"\"", b"#a\xffb\nx"];

  #[test]
  fn the_four_texts_lex_like_str() {
    let want = lex_all!(Tokens::<SyntacticLexer<'_>>::new(DOC));
    assert!(
      want.iter().all(|(kind, _, _)| kind.is_some()),
      "the document must lex without an error item: {want:?}"
    );
    assert!(want.len() > 30, "only {} items", want.len());

    macro_rules! lexes_like_str {
      ($source:ty, $label:literal) => {{
        let owned = <$source as crate::Make>::make(DOC);
        assert_eq!(
          lex_all!(Tokens::<SyntacticLexer<'_, $source>>::new(&owned)),
          want,
          $label
        );
      }};
    }

    lexes_like_str!(crate::PackBytes, "default-budget Vec<u8>");
    lexes_like_str!(crate::PackHeapBytes, "zero-budget Vec<u8>");
    lexes_like_str!(crate::PackText, "default-budget Utf8Vec");
    lexes_like_str!(crate::PackHeapText, "zero-budget Utf8Vec");
  }

  #[test]
  fn the_two_byte_texts_refuse_what_a_byte_slice_refuses() {
    for doc in ILL_FORMED {
      let want = refusal!(Tokens::<SyntacticLexer<'_, [u8]>>::new(doc));

      let owned = crate::PackBytes::copy_from_slice(doc);
      assert_eq!(
        refusal!(Tokens::<SyntacticLexer<'_, crate::PackBytes>>::new(&owned)),
        want,
        "shared Bytes: {}",
        doc.escape_ascii()
      );

      let owned = crate::PackHeapBytes::copy_from_slice(doc);
      assert_eq!(
        refusal!(Tokens::<SyntacticLexer<'_, crate::PackHeapBytes>>::new(
          &owned
        )),
        want,
        "compact Bytes: {}",
        doc.escape_ascii()
      );
    }
  }

  #[cfg(feature = "parser")]
  mod parse {
    use smear::parser::graphqlx::syntactic::{self, document};

    use super::DOC;

    /// The span and the entry count of the document the syntactic parser reads from `DOC` as the
    /// source type `$source`.
    macro_rules! outline {
      ($source:ty) => {{
        let owned = <$source as crate::Make>::make(DOC);
        let parsed = syntactic::parse::<$source, _>(document, &owned).expect("the document parses");
        (
          parsed.span().start(),
          parsed.span().end(),
          parsed.definitions().len(),
        )
      }};
    }

    #[test]
    fn the_four_texts_parse_like_str() {
      let parsed = syntactic::parse(document, DOC).expect("the document parses");
      let want = (
        parsed.span().start(),
        parsed.span().end(),
        parsed.definitions().len(),
      );
      assert_eq!(want.2, 4, "a `use` item, a type, a query and an extension");

      assert_eq!(outline!(crate::PackBytes), want, "default-budget Vec<u8>");
      assert_eq!(outline!(crate::PackHeapBytes), want, "zero-budget Vec<u8>");
      assert_eq!(outline!(crate::PackText), want, "default-budget Utf8Vec");
      assert_eq!(outline!(crate::PackHeapText), want, "zero-budget Utf8Vec");
    }
  }
}

// The four packvec sources every cell below takes: the byte vector and the UTF-8 handle, each at
// the default budget, which keeps short texts inline, and at a zero budget, which keeps nothing
// inline and so reads everything from shared storage.
#[allow(
  dead_code,
  reason = "each test target names the aliases its own cells use"
)]
type PackBytes = packvec_0_2::Vec<u8>;
#[allow(
  dead_code,
  reason = "each test target names the aliases its own cells use"
)]
type PackHeapBytes = packvec_0_2::Vec<u8, packvec_0_2::typenum::U0>;
#[allow(
  dead_code,
  reason = "each test target names the aliases its own cells use"
)]
type PackText = packvec_0_2::Utf8Bytes;
#[allow(
  dead_code,
  reason = "each test target names the aliases its own cells use"
)]
type PackHeapText = packvec_0_2::Utf8Vec<packvec_0_2::typenum::U0>;

/// A source built from text, which the four of them take by a constructor of their own: the
/// handle's budget decides which `From` impls it has.
trait Make {
  fn make(text: &str) -> Self;
}

impl Make for PackBytes {
  fn make(text: &str) -> Self {
    Self::copy_from_slice(text.as_bytes())
  }
}

impl Make for PackHeapBytes {
  fn make(text: &str) -> Self {
    Self::copy_from_slice(text.as_bytes())
  }
}

impl Make for PackText {
  fn make(text: &str) -> Self {
    Self::copy_from_str(text)
  }
}

impl Make for PackHeapText {
  fn make(text: &str) -> Self {
    Self::copy_from_str(text)
  }
}
