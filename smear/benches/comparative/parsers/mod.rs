//! The parsers and the texts of the comparison, shared by the four targets beside this directory:
//! `executables` and `type_system` (criterion), `comparative_count` (instructions and time) and
//! `comparative_memory` (peak bytes, allocations, and the check of each result).
//!
//! # What is timed
//!
//! Source text in, the parser's own finished result out, and that result dropped. Each parser is
//! called through the entry its users call, over a `&str`, and one function pointer reaches every
//! one of them.
//!
//! # What each parser does, and leaves out
//!
//! Nobody is faster by doing less in silence, so this is what each result holds.
//!
//! | parser | result | positions | comments | string and block-string values | numbers | limits by default | checks beyond the grammar | left for later |
//! |---|---|---|---|---|---|---|---|---|
//! | `smear-parser` | typed AST borrowing the source | byte spans | skipped | validated, kept as written: not unescaped, not dedented | kept as written | 24 levels of nesting | none | unescaping, dedenting, number conversion |
//! | `smear-parser-in-arena` | the same AST, in memory that the caller has: `parsers/arena.rs` | as above | as above | as above | as above | as above | as above | as above |
//! | `cynic-parser` | arena AST with its own string storage | byte spans | skipped | quoted strings unescaped; block strings kept as written | converted | none | none | block-string dedenting, on access |
//! | `bluejay-parser` | AST borrowing the source | byte spans | skipped | unescaped and dedented | integers kept as written, floats converted | 2000 levels | none for documents; a schema document also gets the built-in scalars, directives, introspection types and `Query`'s meta fields | integer conversion; the schema model (`SchemaDefinition`) is a second step, not run |
//! | `graphql-parser` | AST, names borrowing the source (`&str`) | line and column, on definitions and fields rather than every node | skipped | unescaped and dedented into `String` | converted | 50 levels | none | none |
//! | `graphql-tools` | a fork of `graphql-parser`, with the same shape | as `graphql-parser` | skipped | as `graphql-parser` | converted | 50 levels | none | none |
//! | `async-graphql-parser` | owned AST | line and column on every node | skipped | unescaped and dedented | converted | 64 levels of selection sets | unique operation and fragment names; an anonymous operation must be alone | none |
//! | `juniper` | AST borrowing names; executable documents only | index, line and column | skipped | unescaped and dedented | converted | 64 levels, 15,000 tokens, 15,000 fields: **raised here**, or the larger texts are refused | fragment spreads expanded to bound depth and field count; needs a schema to type literals (here one with the built-in scalars and nothing a text names) | none |
//! | `apollo-compiler` | owned AST (`ast::Document`), after its own copy of the source and a lossless tree | byte spans | dropped from the AST | unescaped and dedented | kept as written | 500 levels | none at this stage (no validation) | number conversion |
//! | `apollo-parser` | **lossless tree, not an AST** | every token | kept | kept as written | kept as written | 500 levels | none | all values |
//! | `smear-lossless` | lossless tree (in the lossless pair only) | every token | kept | kept as written | kept as written | nesting limit | none | all values; the AST projection |
//!
//! A parser that refuses a text is left out of that text's row, and the reason is printed.
//!
//! `apollo-compiler`, `bluejay-parser`, `graphql-tools` and `juniper` are compared on 64-bit
//! targets only, where this package depends on them.

// Four targets compile this tree and each uses a part of it.
#![allow(dead_code)]

pub mod arena;
pub mod ast;
#[cfg(feature = "rowan_0_17")]
pub mod lossless;

/// A source text.
pub struct Text {
  /// The name it has in every table.
  pub name: &'static str,
  /// The text itself.
  pub source: &'static str,
}

/// What a result holds, to see that it is the whole document.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Counts {
  /// Top-level definitions and extensions.
  pub definitions: usize,
  /// Field selections in an executable document; object, interface and input-object fields in a
  /// type-system document. `None` where the result does not give them out.
  pub fields: Option<usize>,
}

/// One parser over one kind of document.
pub struct Subject {
  /// The crate's name, as the tables show it.
  pub name: &'static str,
  /// The timed region: parse, then drop the result. `false` is a refusal.
  pub parse: fn(&str) -> bool,
  /// Parse and count what the result holds, or say why the text was refused.
  pub check: fn(&str) -> Result<Counts, String>,
}

/// The texts of one kind and the parsers that read them. smear is the first subject.
pub struct Class {
  /// The name it has in every table.
  pub name: &'static str,
  /// The texts.
  pub texts: &'static [Text],
  /// The parsers.
  pub subjects: &'static [Subject],
}

macro_rules! text {
  ($name:literal, $path:literal) => {
    Text {
      name: $name,
      source: include_str!($path),
    }
  };
}

/// The executable documents.
pub const EXECUTABLES: &[Text] = &[
  text!(
    "bench_01_tiny_simple",
    "../../../tests/fixtures/executables/bench_01_tiny_simple.graphql"
  ),
  text!(
    "bench_02_small_simple",
    "../../../tests/fixtures/executables/bench_02_small_simple.graphql"
  ),
  text!(
    "bench_03_small_variables",
    "../../../tests/fixtures/executables/bench_03_small_variables.graphql"
  ),
  text!(
    "bench_04_medium_nested",
    "../../../tests/fixtures/executables/bench_04_medium_nested.graphql"
  ),
  text!(
    "bench_05_medium_fragments",
    "../../../tests/fixtures/executables/bench_05_medium_fragments.graphql"
  ),
  text!(
    "bench_06_large_complex",
    "../../../tests/fixtures/executables/bench_06_large_complex.graphql"
  ),
  text!(
    "bench_07_large_deep_nesting",
    "../../../tests/fixtures/executables/bench_07_large_deep_nesting.graphql"
  ),
  text!(
    "bench_08_many_fields",
    "../../../tests/fixtures/executables/bench_08_many_fields.graphql"
  ),
  text!(
    "bench_09_many_aliases",
    "../../../tests/fixtures/executables/bench_09_many_aliases.graphql"
  ),
  text!(
    "bench_10_huge_comprehensive",
    "../../../tests/fixtures/executables/bench_10_huge_comprehensive.graphql"
  ),
  text!(
    "bench_11_introspection",
    "../../../tests/fixtures/executables/introspection_query.graphql"
  ),
  text!("bench_12_long_strings", "../texts/long_strings.graphql"),
];

/// The type-system documents.
pub const TYPE_SYSTEMS: &[Text] = &[
  text!(
    "type_system_01_minimal",
    "../../../tests/fixtures/schemas/minimal_type.graphql"
  ),
  text!(
    "type_system_02_descriptions",
    "../../../tests/fixtures/schemas/directive_descriptions_canonical.graphql"
  ),
  text!(
    "type_system_03_descriptions_and_extensions",
    "../../../tests/fixtures/schemas/kitchen-sink_canonical.graphql"
  ),
  text!(
    "type_system_04_medium_lending_schema",
    "../../../tests/fixtures/schemas/schema-lending.graphql"
  ),
  text!(
    "type_system_05_large_apollo_studio_schema",
    "../../../tests/fixtures/schemas/apollo-studio.graphql"
  ),
  text!(
    "type_system_06_supergraph",
    "../apollo/corpus/0032_supergraph.graphql"
  ),
  text!(
    "type_system_07_gitlab_schema",
    "../../../tests/fixtures/schemas/gitlab_schema.graphql"
  ),
];

/// What this build compares: the AST parsers, or with `rowan_0_17` the lossless pair.
///
/// The two are separate builds, so that the lossless tower's features are not in the build the AST
/// parsers are read from.
#[cfg(not(feature = "rowan_0_17"))]
pub const CLASSES: &[Class] = &[
  Class {
    name: "executable",
    texts: EXECUTABLES,
    subjects: ast::EXECUTABLE,
  },
  Class {
    name: "type_system",
    texts: TYPE_SYSTEMS,
    subjects: ast::TYPE_SYSTEM,
  },
];

/// What this build compares: the AST parsers, or with `rowan_0_17` the lossless pair.
#[cfg(feature = "rowan_0_17")]
pub const CLASSES: &[Class] = &[
  Class {
    name: "lossless_executable",
    texts: EXECUTABLES,
    subjects: lossless::EXECUTABLE,
  },
  Class {
    name: "lossless_type_system",
    texts: TYPE_SYSTEMS,
    subjects: lossless::TYPE_SYSTEM,
  },
];

/// The name one parser over one text goes by: `<parser>@<text>`.
pub fn row_name(subject: &Subject, text: &Text) -> String {
  format!("{}@{}", subject.name, text.name)
}

/// Every parser over every text, in the order the tables keep.
pub fn rows() -> impl Iterator<Item = (&'static Class, &'static Subject, &'static Text)> {
  CLASSES.iter().flat_map(|class| {
    class.texts.iter().flat_map(move |text| {
      class
        .subjects
        .iter()
        .map(move |subject| (class, subject, text))
    })
  })
}
