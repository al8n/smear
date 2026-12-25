//! A public enum's attribute set is part of its contract: `#[non_exhaustive]` forces every
//! downstream exhaustive match to grow a wildcard arm, and a derive lost from the list can drop a
//! trait bound a consumer already relied on. Neither shows up in a normal review pass over the
//! variant list, because neither one touches a variant.
//!
//! **So is a variant's payload type, and this census watches that too — because the first version
//! of it did not, and the very next change to the enum it was written for walked past it.**
//! `feat/parser-materialised-i32` reshaped `ErrorData::IntOverflow(S)` into
//! `IntOverflow(IntOverflow<S>)`: an exhaustive match arm that binds the payload and uses it as
//! `S` stops compiling, as does the derived `unwrap_int_overflow`, in every configuration
//! including the one with `materialized-numbers` off. That is the same class of defect the
//! attribute axis was written against — an unreviewed shape change to a public enum — one axis
//! over, and this gate reported green on it. A gate written against the last defect reads the
//! surface that defect used; the repair is to name the axes rather than the cases, so [`AXES`]
//! is a list and adding a third is adding a row.
//!
//! `feat/parser-materialised-values` added `#[non_exhaustive]` to
//! [`ErrorData`](smear_parser::graphql::error::ErrorData) without saying so. The doc paragraph
//! introduced beside it argued the attribute belonged there, and a later round read that
//! justification as evidence the attribute predated the branch — it did not: `ErrorData` was
//! exhaustive at `c3e35b8`, the base this branch was cut from, and Codex found the gap after the
//! justification had already made it read as settled. Both the attribute and the paragraph came
//! straight back off, and this test is the gate that mistake argues for: **on every axis below,
//! every public enum in the files this branch touches must read as it did at the merge base, or
//! the difference must be recorded with the value it was reviewed at.**
//!
//! **`ErrorData` carries the attribute again, and the difference between the two rounds is this
//! table.** Removing it was the right action on an unreviewed change and it settled nothing; the
//! question was then argued on its own — `7b9b293`'s rule, the measured downstream cost, and what
//! `#[non_exhaustive]` takes from a consumer — and the attribute won. So there is an entry in
//! [`RECORDED_DIFFERENCES`] below carrying the exact four attribute lines the review approved, and
//! that entry is the *only* difference between an attribute that was decided and one that was not.
//! The gate did not go quiet because the argument was persuasive; it went quiet because the value
//! was written down — and both directions out of that value were planted to prove it is a value
//! and not a silence. Taking the attribute back off fails with *its attribute set is back to the
//! merge base's, but a recorded difference still claims it changed*; adding a second attribute
//! beside it fails with *a SECOND change has landed under the first one's justification*.
//!
//! **The merge base moved and these values did not.** #157 merged into `feat/proto`, so the branch
//! now sits on `6e0baf0`; `git diff --name-only c3e35b8 6e0baf0 -- smear-parser` is **empty**, so
//! every string in the two baseline tables is what the current merge base says too. Re-read them
//! from the new base only if that diff ever stops being empty — a table whose provenance commit is
//! no longer reachable from the base is a table nobody can re-derive.
//!
//! # Scope: the files this branch's diff touches
//!
//! Not the whole crate. The defect this test guards was a diff-review blind spot on a branch's
//! own changes, and that is what [`FILES`] enumerates — `git diff --name-only c3e35b8 bd5d52b`
//! filtered to the files that can declare an `enum`. A public enum elsewhere in `smear-parser` can
//! still gain `#[non_exhaustive]` unnoticed; widening this list to the whole crate is future work
//! for whoever decides the cost of auditing every other enum's history is worth it, not a silent
//! limitation of this one.
//!
//! **A stacked branch adds to this list rather than inheriting it, and it takes back what it
//! removes.** `feat/parser-materialised-i32` added `src/graphql/ast/materialized32.rs`, because a
//! file that declares two public enums and is absent from [`FILES`] is a scan that reports green
//! over a surface it never read — the same absence-shaped defect one level out.
//! `refactor/materialised-generic` deletes that file, so the entry goes and four [`Recorded`] rows
//! go with it. Both directions fail loudly rather than quietly: the count assertions move whether
//! or not the file is listed, and a `Recorded` row naming an enum this scan can no longer find is
//! reported as a stale entry by [`audit`].
//!
//! # Why a line scan and not `syn`
//!
//! `ci/source_census` reads source as text with `syn` because it has to see inside expressions —
//! a `match` arm buried in a closure, a type nested three levels deep. This census only has to
//! read the attribute lines stacked directly above a `pub enum` line and the variant lines
//! inside it, and every one of those in these six files is a single `cargo fmt`-kept line.
//! [`find_public_enums`] and [`read_variants`] assert that rather than assuming it — a wrapped
//! attribute, a wrapped enum header, a multi-line variant and a struct variant each panic with
//! the line that caused it and the words "the census needs widening", so a line that stops being
//! readable fails loudly here instead of being silently misread. That is what keeps this test
//! free of a `syn` dev-dependency `smear-parser` has no other reason to carry.
//!
//! # Two axes, four tables, and what each failure means
//!
//! [`MERGE_BASE_ATTRS`] is what `git show c3e35b8:<path>` said for every enum that already
//! existed there, read once and copied here, values verbatim and file keys re-pointed at the
//! current path; [`MERGE_BASE_VARIANTS`] is the same reading of the variant signatures.
//! [`RECORDED_DIFFERENCES`] and
//! [`RECORDED_VARIANT_DIFFERENCES`] are every enum whose current value on that axis does not
//! match — because it is new since the merge base, or because it changed and the change was
//! reviewed on its own merits. An enum in neither table for an axis, or one whose current value
//! differs from the baseline without a matching recorded entry, fails the test with both values
//! printed. That is the shape `#[non_exhaustive]` on `ErrorData` took the first time: no recorded
//! entry, because the round that added it believed it was already there. It has one now.
//!
//! **The exception lists are per axis and not per enum**, which is the one structural decision in
//! here worth arguing. A single entry per enum would let a justification written for one contract
//! change wave through the other: `ast/value.rs::ConstInputValue` was recorded for its *attributes*
//! long before a payload of it changed, and that change failed here until it had an entry of its
//! own — under a shared entry it would not have. An enum that is genuinely new needs a line in both.
//!
//! A table entry matching nothing this scan still finds fails too, the same way
//! `ci/source_census`'s own exemption table does: a stale entry hides the next real one exactly
//! as an unrecorded change does.
//!
//! # What each of the two axes was planted against
//!
//! A gate is worth what its plant proved, so both were run against this file and against the
//! version of it that shipped before the payload axis existed.
//!
//! | plant | old gate | this gate |
//! |---|---|---|
//! | `ErrorData::InvalidEnumValue(S)` → `InvalidEnumValue(UnexpectedKeyword<S>)` | green | fails |
//! | `#[non_exhaustive]` on `ast/value.rs::ConstInputValue` | green | fails |
//!
//! The first is the payload axis, planted on a variant that has nothing to do with the change
//! this branch makes — `IntOverflow` would have proved only that the census can read the one line
//! already in a table. The second is the `expected` field on [`Recorded`], and it went green on
//! the old gate for a *different* reason worth naming: `ConstInputValue` already had a recorded
//! attribute difference, and a reason-only entry approved the enum rather than the change, so a
//! second, unrelated attribute change inherited the first one's justification. Nothing about the
//! payload axis caused that hole; generalising the table is what exposed it.
//!
//! # What the payload axis cannot see, and the blind spot that closed
//!
//! It compares the payload as **written**, not as resolved, so a change made inside a
//! module-local `pub type` changes no line it reads.
//!
//! That used to bite exactly here. `materialized::InputValue::Int` and
//! `materialized32::InputValue::Int` both read `Int(IntValue)` and were different types, because
//! each module declared its own `IntValue` alias — one at `i64`, one at `i32`. Two enums whose
//! recorded variant lists were byte-identical and whose meanings were not is the worst case a text
//! census can be handed, and the entry for the second one said so.
//!
//! **`refactor/materialised-generic` closed it by deleting the second enum.** There is one
//! materialised tree now and the width is a parameter on it, so the line this census reads is
//! `Int(IntValue<I>)` — the payload names the parameter that decides it, and two widths are two
//! instantiations of one recorded list rather than two lists that happen to match. The census
//! still cannot resolve `IntValue<I>` to `super::IntValue<I, SimpleSpan>`, and that limit is real;
//! what is gone is the case where resolving it was the only way to tell two enums apart.
//! `every_value_tree_declares_the_same_variants` and the round trips in
//! `syntactic::value::materialized::tests` hold the resolved axis.
//!
//! # Under Miri
//!
//! This target excludes itself with `not(miri)`, at the crate level because its one test is the
//! census and a target whose every test is skipped should say so where `ci/miri_scope.py` prints
//! it. A census asserts on source text embedded with `include_str!` and never runs the parser, so
//! an interpreter has none of this crate's code to check in it. A measurement found it — 36.4 s
//! alone under `cargo miri test -p smear-parser --test enum_attribute_parity`, Stacked Borrows,
//! aarch64-apple-darwin, 2026-09-25, and past five minutes under Tree Borrows — and the kind
//! decided it.

#![cfg(not(miri))]

use std::collections::BTreeSet;

/// One file this branch's diff touches, embedded at compile time so the census needs no
/// filesystem access beyond what the compiler already resolved.
struct SourceFile {
  /// Path relative to this crate's `Cargo.toml` — the root `git diff --stat` reports from.
  path: &'static str,
  text: &'static str,
}

const FILES: &[SourceFile] = &[
  SourceFile {
    path: "src/graphql/error/mod.rs",
    text: include_str!("../src/graphql/error/mod.rs"),
  },
  SourceFile {
    path: "src/graphql/ast/value.rs",
    text: include_str!("../src/graphql/ast/value.rs"),
  },
  SourceFile {
    path: "src/graphql/ast/materialized/mod.rs",
    text: include_str!("../src/graphql/ast/materialized/mod.rs"),
  },
  SourceFile {
    path: "src/graphql/syntactic/value/mod.rs",
    text: include_str!("../src/graphql/syntactic/value/mod.rs"),
  },
  SourceFile {
    path: "src/graphql/syntactic/value/numbers.rs",
    text: include_str!("../src/graphql/syntactic/value/numbers.rs"),
  },
];

/// A `pub enum`, found by the scan, with the attribute lines stacked directly above it and the
/// variant signatures inside it. Doc comments are excluded from both — this census is about the
/// enum's contract, not its prose.
#[derive(Debug)]
struct FoundEnum {
  file: &'static str,
  name: String,
  attrs: Vec<String>,
  /// Each variant as written, trailing comma stripped: `"EndOfInput"`,
  /// `"IntOverflow(IntOverflow<S>)"`. Name and payload together, because the pair is what a
  /// downstream pattern binds.
  variants: Vec<String>,
}

/// Reads the variant signatures out of the enum body that starts at `header` (the `pub enum …`
/// line, index into `lines`).
///
/// # Indentation, not brace counting, and the difference is load-bearing
///
/// A depth counter over raw lines is wrong here and silently so: `Expectation`'s doc comments
/// contain a literal `` `{` `` and `` `}` ``, and [`Unclosed`]'s say `missing `}``. A counter that
/// reads them loses `Expectation::LBrace` and `Unclosed::Object` from the census — two variants
/// that would then be free to change payload unwatched. This walks to the `}` at the enum
/// header's own indentation instead, which no comment can forge, and asserts every other
/// assumption it makes rather than trusting `cargo fmt` to have held.
///
/// [`Unclosed`]: smear_parser::graphql::error::Unclosed
fn read_variants(file: &SourceFile, lines: &[&str], header: usize) -> Vec<String> {
  let header_line = lines[header];
  let indent = header_line.len() - header_line.trim_start().len();
  assert!(
    header_line.trim_end().ends_with('{'),
    "{}:{}: an enum header this scan cannot read whole: {header_line:?} — the generics or the \
     where-clause wrap, and the census needs widening before it can trust what it read",
    file.path,
    header + 1,
  );

  let mut variants = Vec::new();
  for (offset, line) in lines.iter().enumerate().skip(header + 1) {
    let trimmed = line.trim();
    if trimmed == "}" && line.len() - line.trim_start().len() == indent {
      return variants;
    }
    if trimmed.is_empty() || trimmed.starts_with("//") || trimmed.starts_with("#[") {
      continue;
    }

    let line_no = offset + 1;
    assert_eq!(
      line.len() - line.trim_start().len(),
      indent + 2,
      "{}:{line_no}: a line inside an enum body at an indentation this scan does not expect: \
       {trimmed:?}",
      file.path,
    );
    assert!(
      trimmed.ends_with(','),
      "{}:{line_no}: a variant this scan cannot read whole: {trimmed:?} — it spans more than \
       one line, and the census needs widening before it can trust what it read",
      file.path,
    );
    assert!(
      !trimmed.contains('{'),
      "{}:{line_no}: a struct variant, which this scan cannot read: {trimmed:?} — its fields \
       are the payload and they are on other lines, so the census needs widening",
      file.path,
    );
    assert_eq!(
      trimmed.matches('(').count(),
      trimmed.matches(')').count(),
      "{}:{line_no}: a variant whose parentheses do not balance on one line: {trimmed:?}",
      file.path,
    );
    variants.push(trimmed.trim_end_matches(',').to_string());
  }

  panic!(
    "{}:{}: no `}}` at the enum header's own indentation — this scan cannot tell where the body \
     ends",
    file.path,
    header + 1,
  );
}

/// Walks `file.text` line by line and returns every `pub enum` this scan can read, each paired
/// with the attribute lines immediately above it and the variant signatures inside it.
/// `pub(crate)` and private enums are skipped — they cannot break a downstream match, which is
/// the property this gate exists to protect.
fn find_public_enums(file: &SourceFile) -> Vec<FoundEnum> {
  let lines: Vec<&str> = file.text.lines().collect();
  let mut found = Vec::new();

  for (i, line) in lines.iter().enumerate() {
    let Some(rest) = line.trim_start().strip_prefix("pub enum ") else {
      continue;
    };
    let name: String = rest
      .chars()
      .take_while(|c| c.is_alphanumeric() || *c == '_')
      .collect();
    assert!(
      !name.is_empty(),
      "{}:{}: `pub enum` with no name this scan can read: {line:?}",
      file.path,
      i + 1
    );

    // Walk upward collecting attribute lines, stopping at the first line that is not one — a
    // doc comment, a blank line, or code from the previous item.
    let mut attrs = Vec::new();
    let mut j = i;
    while j > 0 {
      j -= 1;
      let above = lines[j].trim();
      if above.starts_with("#[") {
        assert!(
          above.ends_with(']'),
          "{}:{}: an attribute line this scan cannot read whole: {above:?} — it spans more \
           than one line, and the census needs widening before it can trust what it read",
          file.path,
          j + 1
        );
        attrs.push(above.to_string());
      } else {
        break;
      }
    }
    attrs.reverse();
    let variants = read_variants(file, &lines, i);
    found.push(FoundEnum {
      file: file.path,
      name,
      attrs,
      variants,
    });
  }

  found
}

/// The attribute set each currently-existing public enum had at `c3e35b8`, this branch's merge
/// base into `feat/proto` — read once from `git show c3e35b8:<path>` and copied here, values
/// verbatim and file keys re-pointed at the current path.
///
/// `(file, enum name, attribute lines in source order)`.
#[rustfmt::skip]
const MERGE_BASE_ATTRS: &[(&str, &str, &[&str])] = &[
  ("src/graphql/error/mod.rs", "VariableValueHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "ObjectFieldValueHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "SchemaExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "UnionTypeExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "InputObjectTypeExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "ObjectTypeExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "InterfaceTypeExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "EnumTypeExtensionHint", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "Expectation", &[
    "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]",
    "#[non_exhaustive]",
  ]),
  ("src/graphql/error/mod.rs", "Unclosed", &[
    "#[derive(Debug, Copy, Clone, IsVariant)]",
  ]),
  ("src/graphql/error/mod.rs", "ErrorData", &[
    "#[derive(Debug, Clone, From, IsVariant, Unwrap, TryUnwrap)]",
    "#[unwrap(ref, ref_mut)]",
    "#[try_unwrap(ref, ref_mut)]",
  ]),
  ("src/graphql/ast/value.rs", "InputValue", &[
    "#[derive(Debug, Clone, PartialEq, Eq, From, IsVariant, Unwrap, TryUnwrap)]",
    "#[unwrap(ref, ref_mut)]",
    "#[try_unwrap(ref, ref_mut)]",
  ]),
  ("src/graphql/ast/value.rs", "ConstInputValue", &[
    "#[derive(Debug, Clone, PartialEq, Eq, IsVariant, Unwrap, TryUnwrap)]",
    "#[unwrap(ref, ref_mut)]",
    "#[try_unwrap(ref, ref_mut)]",
  ]),
];

/// The variant signatures each currently-existing public enum had at `c3e35b8` — name and payload
/// together, in source order, derived from `git show c3e35b8:<path>` by the same rules
/// [`read_variants`] applies to the current text, so a mismatch is a real difference and not two
/// readers disagreeing.
///
/// `(file, enum name, variant signatures in source order)`.
#[rustfmt::skip]
const MERGE_BASE_VARIANTS: &[(&str, &str, &[&str])] = &[
  ("src/graphql/error/mod.rs", "VariableValueHint", &[
    "Name",
    "Dollar",
  ]),
  ("src/graphql/error/mod.rs", "ObjectFieldValueHint", &[
    "Colon",
    "Value",
    "Name",
  ]),
  ("src/graphql/error/mod.rs", "SchemaExtensionHint", &[
    "Directives",
    "RootOperationTypesDefinition",
    "Extend",
    "Schema",
    "DirectivesOrRootOperationTypesDefinition",
  ]),
  ("src/graphql/error/mod.rs", "UnionTypeExtensionHint", &[
    "Directives",
    "UnionMemberTypes",
    "Name",
    "Extend",
    "Union",
    "DirectivesOrUnionMemberTypes",
  ]),
  ("src/graphql/error/mod.rs", "InputObjectTypeExtensionHint", &[
    "Directives",
    "InputFieldsDefinition",
    "Name",
    "Extend",
    "Input",
    "DirectivesOrInputFieldsDefinition",
  ]),
  ("src/graphql/error/mod.rs", "ObjectTypeExtensionHint", &[
    "Implements",
    "Directives",
    "FieldsDefinition",
    "Name",
    "Extend",
    "Type",
    "ImplementsOrDirectivesOrFieldsDefinition",
  ]),
  ("src/graphql/error/mod.rs", "InterfaceTypeExtensionHint", &[
    "Implements",
    "Directives",
    "FieldsDefinition",
    "Name",
    "Extend",
    "Interface",
    "ImplementsOrDirectivesOrFieldsDefinition",
  ]),
  ("src/graphql/error/mod.rs", "EnumTypeExtensionHint", &[
    "Directives",
    "EnumValuesDefinition",
    "Name",
    "Extend",
    "Enum",
    "DirectivesOrEnumValuesDefinition",
  ]),
  ("src/graphql/error/mod.rs", "Expectation", &[
    "InlineString",
    "BlockString",
    "Dollar",
    "LParen",
    "RParen",
    "Spread",
    "Colon",
    "Equal",
    "At",
    "LBracket",
    "RBracket",
    "LBrace",
    "RBrace",
    "Pipe",
    "Bang",
    "Ampersand",
    "ConstInputValue",
    "InputValue",
    "Type",
    "Selection",
    "VariableDefinition",
    "OperationType",
    "ExecutableDefinition",
    "OperationTypeOrFragment",
    "FragmentName",
    "Name",
    "OperationName",
    "DirectiveLocation",
    "FragmentSpreadOrInlineFragment",
    "IntValue",
    "BooleanValue",
    "FloatValue",
    "NullValue",
    "EnumValue",
    "StringValue",
    "Keyword(&'static str)",
  ]),
  ("src/graphql/error/mod.rs", "Unclosed", &[
    "Parentheses",
    "List",
    "Object",
  ]),
  ("src/graphql/error/mod.rs", "ErrorData", &[
    "Lexer(LexerErrors<Char, StateError>)",
    "IntOverflow(S)",
    "FloatOverflow(S)",
    "InvalidEnumValue(S)",
    "InvalidBooleanValue(S)",
    "InvalidNullValue(S)",
    "InvalidFragmentName(S)",
    "Unclosed(Unclosed)",
    "UnexpectedToken(UnexpectedToken<T, Exp>)",
    "UnexpectedKeyword(UnexpectedKeyword<S>)",
    "UnexpectedEndOfVariableValue(UnexpectedEnd<VariableValueHint>)",
    "UnexpectedEndOfObjectFieldValue(UnexpectedEnd<ObjectFieldValueHint>)",
    "UnknownDirectiveLocation(S)",
    "UnknownOperationType(S)",
    "UnexpectedEndOfObjectExtension(UnexpectedEnd<ObjectTypeExtensionHint>)",
    "UnexpectedEndOfInterfaceExtension(UnexpectedEnd<InterfaceTypeExtensionHint>)",
    "UnexpectedEndOfEnumExtension(UnexpectedEnd<EnumTypeExtensionHint>)",
    "UnexpectedEndOfInputObjectExtension(UnexpectedEnd<InputObjectTypeExtensionHint>)",
    "UnexpectedEndOfUnionExtension(UnexpectedEnd<UnionTypeExtensionHint>)",
    "UnexpectedEndOfSchemaExtension(UnexpectedEnd<SchemaExtensionHint>)",
    "EndOfInput",
    "Other(std::borrow::Cow<'static, str>)",
  ]),
  ("src/graphql/ast/value.rs", "InputValue", &[
    "Variable(VariableValue<S>)",
    "Boolean(BooleanValue<S>)",
    "String(StringValue<S>)",
    "Float(FloatValue<S>)",
    "Int(IntValue<S>)",
    "Enum(EnumValue<S>)",
    "Null(NullValue<S>)",
    "List(List<S>)",
    "Object(Object<S>)",
  ]),
  ("src/graphql/ast/value.rs", "ConstInputValue", &[
    "Boolean(BooleanValue<S>)",
    "String(StringValue<S>)",
    "Float(FloatValue<S>)",
    "Int(IntValue<S>)",
    "Enum(EnumValue<S>)",
    "Null(NullValue<S>)",
    "List(ConstList<S>)",
    "Object(ConstObject<S>)",
  ]),
];

/// One reviewed difference from the merge base, on one axis, for one enum.
///
/// # `expected` is the whole point, and the first draft of this table did not have it
///
/// A recorded difference used to be a *reason* and nothing else, so the entry said "this enum is
/// allowed to differ" rather than "this enum differs in exactly this way". That is an exemption
/// with no upper bound: `ast/value.rs::ConstInputValue` is recorded for gaining `From` in its
/// derive list, and under a reason-only entry it could also gain `#[non_exhaustive]` and stay
/// green — the second change riding in on the first one's justification, which is the shape this
/// whole census exists to refuse. That is the second row of the plant table in the module header,
/// and it was green before this field existed.
///
/// So an entry carries the value the review approved. Anything else — a further change, or the
/// enum reverting to its merge-base value — fails and prints all three readings.
struct Recorded {
  file: &'static str,
  name: &'static str,
  /// What the reviewed change made this axis, exactly as the scan reads it.
  expected: &'static [&'static str],
  reason: &'static str,
}

/// Every enum whose current attribute set does not equal `MERGE_BASE_ATTRS` — new since the
/// merge base, or changed since it — each with the reviewed value and the reason. This is the
/// table `#[non_exhaustive]` on `ErrorData` should have gone in and did not: an unreviewed
/// attribute change is exactly an entry missing from both this table and `MERGE_BASE_ATTRS`. The
/// first entry below is that attribute, on the second attempt, in the table.
const RECORDED_DIFFERENCES: &[Recorded] = &[
  Recorded {
    file: "src/graphql/error/mod.rs",
    name: "ErrorData",
    expected: &[
      "#[derive(Debug, Clone, From, IsVariant, Unwrap, TryUnwrap)]",
      "#[unwrap(ref, ref_mut)]",
      "#[try_unwrap(ref, ref_mut)]",
      "#[non_exhaustive]",
    ],
    reason: "ONE attribute added: `#[non_exhaustive]`. SOURCE-BREAKING, ARGUED AND ACCEPTED — the \
       section of that name on `ErrorData` is the argument, and this is the entry the round that \
       added it the first time did not write. What decided it is `7b9b293`'s own rule: the \
       attribute belongs on vocabulary SMEAR OWNS and not on vocabulary the GRAPHQL \
       SPECIFICATION ENUMERATES, and `ErrorData` transcribes no production — its `Other` variant \
       exists because the list is open, its two overflow variants arrived with a feature, and its \
       six extension-hint variants (since removed, with eight others no parse produced) were one \
       grammatical situation cut six ways. The four enums \
       `7b9b293` freed are the other side of the same rule and stay exhaustive, as do `Unclosed` \
       and `IntWidth` in this very file. MEASURED COST: `cargo check --workspace --all-features \
       --all-targets --keep-going` with the attribute applied reports exactly one `E0004` in the \
       whole workspace, `smear-smoke`'s out-of-crate probe, which is replaced rather than deleted \
       by `error_data_variant_tag`. The three derive lines above are the merge base's, unedited, \
       and repeating them is the point — this entry approves one attribute, not the enum.",
  },
  Recorded {
    file: "src/graphql/ast/value.rs",
    name: "InputValue",
    expected: &[
      "#[derive(From, IsVariant, Unwrap, TryUnwrap)]",
      "#[unwrap(ref, ref_mut)]",
      "#[try_unwrap(ref, ref_mut)]",
    ],
    reason: "`Debug`, `Clone`, `PartialEq` and `Eq` left the derive list and are there all the same: \
       the enum names the allocator of its containers, a derive would ask that for each of the four, \
       and `node_traits!` below the enum asks it for `Clone` alone, and only to clone.",
  },
  Recorded {
    file: "src/graphql/ast/value.rs",
    name: "ConstInputValue",
    expected: &[
      "#[derive(From, IsVariant, Unwrap, TryUnwrap)]",
      "#[unwrap(ref, ref_mut)]",
      "#[try_unwrap(ref, ref_mut)]",
    ],
    reason: "gained `From` in its derive list (merge base had none). Additive: `InputValue` beside it \
       has derived `From` since it was written, this is the one change the materialisation axis \
       makes to this file, and the doc comment directly above the derive says why — a shared \
       value-tree production converts the leaf it just read, so one body builds both trees. The \
       four traits of the standard library left it, as `InputValue`'s did.",
  },
  Recorded {
    file: "src/graphql/ast/materialized/mod.rs",
    name: "InputValue",
    expected: &[
      "#[derive(From, IsVariant, Unwrap, TryUnwrap)]",
      "#[unwrap(ref, ref_mut)]",
      "#[try_unwrap(ref, ref_mut)]",
    ],
    reason: "new enum: the materialised-number value tree's twin of `ast::InputValue`, gated behind \
       `materialized-numbers`. No merge-base entry exists because the file did not. \
       `node_traits!` writes what the slice tree has but for `Eq`, because a materialised `Float` \
       leaf is an `f64`.",
  },
  Recorded {
    file: "src/graphql/ast/materialized/mod.rs",
    name: "ConstInputValue",
    expected: &[
      "#[derive(From, IsVariant, Unwrap, TryUnwrap)]",
      "#[unwrap(ref, ref_mut)]",
      "#[try_unwrap(ref, ref_mut)]",
    ],
    reason: "new enum, same reason as `materialized::InputValue` above.",
  },
  Recorded {
    file: "src/graphql/error/mod.rs",
    name: "IntWidth",
    expected: &[
      "#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, derive_more::Display)]",
    ],
    reason: "new enum: which signed width a materialised `Int` leaf was read at, carried by \
       `ErrorData::IntOverflow` now that `materialized-numbers` ships two readings of `Int`. \
       EXHAUSTIVE deliberately — the enum's own doc argues it, and the argument is that a \
       consumer reads this precisely to branch on the two, so `#[non_exhaustive]` would force a \
       wildcard over a closed two-element set. Attribute sets are contracts and this one is a \
       choice, which is the entry this table exists for.",
  },
];

/// Every enum whose current variant signatures do not equal [`MERGE_BASE_VARIANTS`] — new since
/// the merge base, or reshaped since it — each with the reviewed variant list and the reason.
///
/// **A separate list from [`RECORDED_DIFFERENCES`], deliberately.** One entry per enum covering
/// both axes would mean an exemption written for one contract change silently covers the other:
/// `ast/value.rs::ConstInputValue` is recorded above for gaining `From` in its derive list, and
/// under a shared entry a payload change to any of its eight variants would ride in on that
/// justification. An enum that is new needs a line in both tables; an enum whose attributes
/// changed needs a line here only if its payloads changed too.
const RECORDED_VARIANT_DIFFERENCES: &[Recorded] = &[
  Recorded {
    file: "src/graphql/error/mod.rs",
    name: "ErrorData",
    expected: &[
      "Lexer(LexerErrors<Char, StateError>)",
      "Lexical(SyntaxErrorKind)",
      "IntOverflow(IntOverflow<S>)",
      "FloatOverflow(S)",
      "Unclosed(Unclosed)",
      "UnexpectedToken(UnexpectedToken<T, Exp>)",
      "UnexpectedEndOfObjectFieldValue(UnexpectedEnd<ObjectFieldValueHint>)",
      "EndOfInput",
      "TerminalEndOfInput",
      "NestingLimitExceeded",
      "TokenBudgetExhausted",
      "OutOfMemory",
      "Other(std::borrow::Cow<'static, str>)",
    ],
    reason: "SEVEN changes, and they were reviewed separately. (1) `IntOverflow(S)` became \
       `IntOverflow(IntOverflow<S>)`. SOURCE-BREAKING, ACCEPTED AND DECLARED — see the section of \
       that name on `ErrorData` for what breaks, what it buys and why the alternatives are worse. \
       The variant predates the merge base, so this reshapes an old name rather than adding a new \
       one: an existing match arm that binds the payload and uses it as `S` stops compiling, as \
       does a call to the derived `unwrap_int_overflow`, in EVERY configuration including the one \
       with `materialized-numbers` off. (2) `NestingLimitExceeded` is NEW, added by smear issue \
       #169's repair. Not source-breaking — the enum is `#[non_exhaustive]`, so every downstream \
       exhaustive match already carries a wildcard — and it is a UNIT variant, so nothing binds. \
       It replaces `Other(\"nesting limit exceeded\")` because the PARSER now reads the \
       discriminator back (the dialect's `is_terminal` arm, read at five document-root catch \
       sites), and a string comparison there is one rewording away from a permanent `false` with \
       nothing failing. (3) `TokenBudgetExhausted` is NEW, added by smear \
       issue #193. Not source-breaking either, and a unit variant for the same reason: it \
       carries no payload a match arm could bind. It exists because tokora refuses a durable \
       `TokenBudget` **silently** — the refusal has no diagnostic channel — so this variant is \
       the whole of what a refused document reports, and its `is_terminal` arm is what keeps \
       the drain above a root off a tail the input has already refused to lex. (4) \
       `TerminalEndOfInput` is NEW, added by smear issue #177. Not source-breaking either, and a \
       unit variant for the same reason. It exists because tokora marks the end-of-input error it \
       raises at a committed leaf when that end of input stands in for a terminal scanner stop \
       (`UnexpectedEnd::is_terminal`), and both `From<UnexpectedEot>` conversions used to read \
       only the offset — landing a real stop on `EndOfInput`, whose `is_terminal` arm answers \
       `false`, which is a document root resynchronising past a parse the scanner had already \
       given up on. A VARIANT AND NOT A `bool` FIELD ON `EndOfInput`, on two counts. A field is \
       the SOURCE-BREAKING option — `#[non_exhaustive]` covers additions, not a variant that \
       changes shape, so `EndOfInput(bool)` is an `E0532` at every downstream \
       `ErrorData::EndOfInput` pattern in every configuration. And a field is the one the gates \
       read least well: `error_data_variant_census`'s `tag` matches `$variant { .. }`, which fits \
       a tuple variant and cannot see inside it, and the `is_terminal` arm would become \
       `EndOfInput(t) => *t`, which compiles once and forces no decision again — THIS TABLE'S \
       payload axis would be the only reader that noticed. (5) FOURTEEN variants are REMOVED — \
       `InvalidEnumValue`, `InvalidBooleanValue`, `InvalidNullValue`, `InvalidFragmentName`, \
       `UnexpectedKeyword`, `UnexpectedEndOfVariableValue`, `UnknownDirectiveLocation`, \
       `UnknownOperationType` and the six `UnexpectedEndOf…Extension` variants. SOURCE-BREAKING \
       for a match arm or a constructor call naming one, and accepted before 0.1: `git grep` over \
       every crate, bench and example found no producer of any of them outside `error.rs` and its \
       own tests, and each variant left answers a diagnostic code meant to outlive a rewording — \
       a code for an error no parse can raise is a promise about nothing. The seven hint enums \
       only those variants named went with them, recorded in `RECORDED_REMOVALS`. (6) \
       `Lexical(SyntaxErrorKind)` is NEW. Not source-breaking — the enum is `#[non_exhaustive]` — \
       and its payload is a fieldless `Copy` kind: the syntactic `From<LexerErrors>` keeps a \
       non-empty batch's first span and first `SyntaxErrorKind` here instead of one shared \
       `Other(\"lexer error\")` note, so an unterminated string, a bad escape and a leading zero \
       each reach a caller under their own `smear::syntax` code. (7) `OutOfMemory` is NEW, a unit \
       variant and not source-breaking either: a parse takes its memory from the caller's \
       allocator, and one that is refused memory says so. The other seven lines above are \
       the merge base's, unedited, and repeating them is the point — this entry approves seven \
       named changes, not the enum.",
  },
  Recorded {
    file: "src/graphql/error/mod.rs",
    name: "Expectation",
    expected: &[
      "InlineString",
      "BlockString",
      "Dollar",
      "LParen",
      "RParen",
      "Spread",
      "Colon",
      "Equal",
      "At",
      "LBracket",
      "RBracket",
      "LBrace",
      "RBrace",
      "Pipe",
      "Bang",
      "Ampersand",
      "ConstInputValue",
      "InputValue",
      "Type",
      "Selection",
      "VariableDefinition",
      "OperationType",
      "ExecutableDefinition",
      "OperationTypeOrFragment",
      "FragmentName",
      "Name",
      "OperationName",
      "DirectiveLocation",
      "FragmentSpreadOrInlineFragment",
      "IntValue",
      "BooleanValue",
      "FloatValue",
      "NullValue",
      "EnumValue",
      "StringValue",
      "Keyword(&'static str)",
      "Production(&'static str)",
      "Unspecified",
    ],
    reason: "TWO variants ADDED at the end, and neither is source-breaking: the enum is \
       `#[non_exhaustive]`, so every downstream exhaustive match already carries a wildcard. \
       `Production(&'static str)` takes the production descriptions `Keyword` used to carry — \
       \"a type definition\", \"a definition or an extension\" — so that a diagnostic renders a \
       real keyword in backticks and a production as a noun phrase; `Keyword` keeps the real \
       keywords. `Unspecified` replaces the `Name` fallback an absent or multi-kind tokora \
       expectation used to land on, which named one member of a set as though it were the set; \
       it renders as nothing, so a message drops its \"expected …\" clause. The other 36 lines \
       are the merge base's, unedited.",
  },
  Recorded {
    file: "src/graphql/error/mod.rs",
    name: "IntWidth",
    expected: &["I32", "I64"],
    reason: "new enum: the two readings of `Int` the `materialized-numbers` feature ships. No \
       merge-base entry exists because the enum did not.",
  },
  Recorded {
    file: "src/graphql/ast/value.rs",
    name: "InputValue",
    expected: &[
      "Variable(VariableValue<S>)",
      "Boolean(BooleanValue<S>)",
      "String(StringValue<S>)",
      "Float(FloatValue<S>)",
      "Int(IntValue<S>)",
      "Enum(EnumValue<S>)",
      "Null(NullValue<S>)",
      "List(List<S, A>)",
      "Object(Object<S, A>)",
    ],
    reason: "the two containers name the allocator that they have their memory from. It is the heap of \
       the program by default, so a type that is spelled `InputValue<S>` is the one it was.",
  },
  Recorded {
    file: "src/graphql/ast/value.rs",
    name: "ConstInputValue",
    expected: &[
      "Boolean(BooleanValue<S>)",
      "String(StringValue<S>)",
      "Float(FloatValue<S>)",
      "Int(IntValue<S>)",
      "Enum(EnumValue<S>)",
      "Null(NullValue<S>)",
      "List(ConstList<S, A>)",
      "Object(ConstObject<S, A>)",
    ],
    reason: "the two containers name the allocator that they have their memory from, as `InputValue`'s \
       above do.",
  },
  Recorded {
    file: "src/graphql/ast/materialized/mod.rs",
    name: "InputValue",
    expected: &[
      "Variable(AstVariableValue<S>)",
      "Boolean(AstBooleanValue<S>)",
      "String(AstStringValue<S>)",
      "Float(FloatValue)",
      "Int(IntValue<I>)",
      "Enum(AstEnumValue<S>)",
      "Null(AstNullValue<S>)",
      "List(List<S, I, A>)",
      "Object(Object<S, I, A>)",
    ],
    reason: "new enum: the materialised-number value tree's twin of `ast::InputValue`, variant for \
       variant with the slice tree and differing in the two numeric leaves. No merge-base entry \
       exists because the file did not. THE PAYLOAD PARAMETER IS PART OF THIS LIST: `Int`, `List` \
       and `Object` name `I`, and `Float` does not, which is the census reading off the \
       declaration that the width reaches the integer leaf and the containers over it and nothing \
       else. `A` is where a container has its memory from, so the two containers alone name it. Draft §3.5.2 makes `Float` IEEE 754 double precision at every reading of `Int`, so an \
       `I` appearing on that line would be a defect this row fails on.",
  },
  Recorded {
    file: "src/graphql/ast/materialized/mod.rs",
    name: "ConstInputValue",
    expected: &[
      "Boolean(AstBooleanValue<S>)",
      "String(AstStringValue<S>)",
      "Float(FloatValue)",
      "Int(IntValue<I>)",
      "Enum(AstEnumValue<S>)",
      "Null(AstNullValue<S>)",
      "List(ConstList<S, I, A>)",
      "Object(ConstObject<S, I, A>)",
    ],
    reason: "new enum, same reason as `materialized::InputValue` above, payload parameter included.",
  },
];

/// Why each enum in [`RECORDED_REMOVALS`] went: they are one removal, so they share one reason.
const REMOVED_WITH_ITS_VARIANT: &str = "the hint payload of an `ErrorData` variant no parse \
   produced, removed with that variant before 0.1. `git grep` over every crate, bench and example \
   found no producer of the variant outside `error.rs` and its own tests, and every variant left \
   answers a diagnostic code meant to outlive a rewording; a hint for an error that cannot happen \
   had nothing left to describe.";

/// Every merge-base enum that no longer exists, each with why it went.
///
/// **The merge-base tables keep their values verbatim**, with only the file keys re-pointed at the
/// current path, because they are the merge base by definition: a row edited out of them would be
/// a baseline that no longer says what `c3e35b8` said. So a removal is recorded here instead, and
/// [`audit`] consults this list before it reports a vanished baseline row. Both directions of a
/// stale entry fail: a removal whose enum the scan still finds did not happen, and a removal naming
/// no merge-base row on an axis records nothing on that axis.
///
/// `(file, enum name, reason)`.
const RECORDED_REMOVALS: &[(&str, &str, &str)] = &[
  (
    "src/graphql/error/mod.rs",
    "VariableValueHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "SchemaExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "UnionTypeExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "InputObjectTypeExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "ObjectTypeExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "InterfaceTypeExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
  (
    "src/graphql/error/mod.rs",
    "EnumTypeExtensionHint",
    REMOVED_WITH_ITS_VARIANT,
  ),
];

/// One contract axis this census reads off a `pub enum`, with the two tables that account for it.
struct Axis {
  /// What a failure message calls this axis.
  name: &'static str,
  /// What the scan found on this axis, for one enum.
  actual: fn(&FoundEnum) -> &[String],
  baseline: &'static [(&'static str, &'static str, &'static [&'static str])],
  recorded: &'static [Recorded],
}

const AXES: &[Axis] = &[
  Axis {
    name: "attribute set",
    actual: |enum_| &enum_.attrs,
    baseline: MERGE_BASE_ATTRS,
    recorded: RECORDED_DIFFERENCES,
  },
  Axis {
    name: "variant signature list",
    actual: |enum_| &enum_.variants,
    baseline: MERGE_BASE_VARIANTS,
    recorded: RECORDED_VARIANT_DIFFERENCES,
  },
];

fn lines_match(expected: &[&str], actual: &[String]) -> bool {
  expected.len() == actual.len() && expected.iter().zip(actual).all(|(e, a)| *e == a.as_str())
}

/// Audits one axis over every enum the scan found, appending a line to `failures` for each enum
/// this axis cannot account for and for each table entry that no longer matches anything.
///
/// An enum passes on an axis when it reads exactly as the merge base did, or exactly as the
/// [`Recorded`] entry approving its difference says. Reading as neither fails, and so does
/// reading as the merge base while still carrying a recorded difference — a stale exemption
/// hides the next real change as effectively as an unrecorded one.
fn audit(axis: &Axis, found: &[FoundEnum], failures: &mut Vec<String>) {
  let mut seen_baseline: BTreeSet<(&str, &str)> = BTreeSet::new();
  let mut seen_recorded: BTreeSet<(&str, &str)> = BTreeSet::new();

  for enum_ in found {
    let actual = (axis.actual)(enum_);
    let baseline = axis
      .baseline
      .iter()
      .find(|entry| entry.0 == enum_.file && entry.1 == enum_.name);
    let recorded = axis
      .recorded
      .iter()
      .find(|entry| entry.file == enum_.file && entry.name == enum_.name);

    if let Some(entry) = baseline {
      seen_baseline.insert((entry.0, entry.1));
    }
    if let Some(entry) = recorded {
      seen_recorded.insert((entry.file, entry.name));
    }

    let matches_baseline = baseline.is_some_and(|entry| lines_match(entry.2, actual));
    let matches_recorded = recorded.is_some_and(|entry| lines_match(entry.expected, actual));

    if matches_recorded {
      continue;
    }
    if matches_baseline {
      if recorded.is_some() {
        failures.push(format!(
          "{}::{} — its {} is back to the merge base's, but a recorded difference still claims \
           it changed. Delete the entry, the difference it named is gone",
          enum_.file, enum_.name, axis.name,
        ));
      }
      continue;
    }

    match (baseline, recorded) {
      (Some(b), Some(r)) => failures.push(format!(
        "{}::{} — its {} matches neither the merge base nor the difference recorded for it. A \
         SECOND change has landed under the first one's justification, which is the thing the \
         `expected` column exists to refuse\n    merge base: {:?}\n    recorded:   {:?}\n    \
         now:        {:?}\n    what was approved: {}",
        enum_.file, enum_.name, axis.name, b.2, r.expected, actual, r.reason,
      )),
      (Some(b), None) => failures.push(format!(
        "{}::{} — its {} changed since the merge base and no difference is recorded for that \
         axis\n    merge base: {:?}\n    now:        {:?}",
        enum_.file, enum_.name, axis.name, b.2, actual,
      )),
      (None, Some(r)) => failures.push(format!(
        "{}::{} — recorded as differing on its {}, but it does not read as the entry says\n    \
         recorded: {:?}\n    now:      {:?}\n    what was approved: {}",
        enum_.file, enum_.name, axis.name, r.expected, actual, r.reason,
      )),
      (None, None) => failures.push(format!(
        "{}::{} — no merge-base entry for its {} and not recorded as new\n    now: {:?}",
        enum_.file, enum_.name, axis.name, actual,
      )),
    }
  }

  let removed =
    |file: &str, name: &str| RECORDED_REMOVALS.iter().any(|r| r.0 == file && r.1 == name);

  failures.extend(
    axis
      .baseline
      .iter()
      .filter(|entry| !seen_baseline.contains(&(entry.0, entry.1)))
      .filter(|entry| !removed(entry.0, entry.1))
      .map(|entry| {
        format!(
          "{}::{} — a merge-base {} entry matching no public enum this scan still finds \
           (renamed, removed, or the scan stopped finding them)",
          entry.0, entry.1, axis.name,
        )
      }),
  );

  for (file, name, reason) in RECORDED_REMOVALS {
    if seen_baseline.contains(&(*file, *name)) {
      failures.push(format!(
        "{file}::{name} — recorded as removed, and the scan still finds it. Delete the entry, \
         the removal it records did not happen\n    what was recorded: {reason}",
      ));
    }
    if !axis
      .baseline
      .iter()
      .any(|entry| entry.0 == *file && entry.1 == *name)
    {
      failures.push(format!(
        "{file}::{name} — recorded as removed, and no merge-base {} entry names it, so the \
         record accounts for nothing on that axis",
        axis.name,
      ));
    }
  }

  failures.extend(
    axis
      .recorded
      .iter()
      .filter(|entry| !seen_recorded.contains(&(entry.file, entry.name)))
      .map(|entry| {
        format!(
          "{}::{} — a recorded {} difference whose enum this scan no longer finds. Delete the \
           line, the difference it named is gone",
          entry.file, entry.name, axis.name,
        )
      }),
  );
}

/// The gate: on **both** axes, every public enum found in [`FILES`] is either unchanged since the
/// merge base or its difference is named. Plant a new `#[non_exhaustive]` (or any other attribute
/// change) on a tracked enum with no matching entry, and this test names it and fails; plant a
/// payload change on any variant of one, and it does the same.
#[test]
fn public_enum_attributes_and_payloads_match_the_merge_base_or_are_named() {
  let mut found = Vec::new();
  for file in FILES {
    found.extend(find_public_enums(file));
  }

  // Non-vacuity, and it takes two counts because the two axes fail vacuously in different ways.
  // A scan that stops finding enums has nothing left to check; a scan that finds them and reads
  // no variants out of them is accounted for on the attribute axis and silent on the payload one.
  //
  // 9 enums = 5 in error.rs + 2 in ast/value.rs + 2 in ast/materialized.rs. 93 variants =
  // 59 + 17 + 17 across the same three files. Update either count only after checking why it
  // moved.
  //
  // It has moved twice, and these are the readings. `refactor/materialised-generic` deleted
  // ast/materialized32.rs, whose two enums were ast/materialized.rs's with `IntValue` resolving
  // to a different width: 18 -> 16 and 156 -> 139 is that file leaving, and nothing else.
  // `fix/nesting-refusal-amplification` then added `ErrorData::NestingLimitExceeded`: 139 -> 140
  // is that one variant, the enum count unmoved, and the recorded row below carries why.
  // `fix/durable-token-budget` then added `ErrorData::TokenBudgetExhausted`: 140 -> 141, the same
  // shape one resource along, and the same recorded row carries it (smear issue #193).
  // `fix/terminal-end-of-input` then added `ErrorData::TerminalEndOfInput`: 141 -> 142, one unit
  // variant again, and the same recorded row carries it (smear issue #177).
  // `feat/syntax-diagnostics` then removed fourteen `ErrorData` variants no parse produced and the
  // seven hint enums only they named: 16 -> 9 enums, and 142 -> 89 variants is 39 hint variants
  // and 14 `ErrorData` ones leaving. `RECORDED_REMOVALS` carries the seven. It then added
  // `ErrorData::Lexical`: 89 -> 90, and the recorded row carries it. And it added
  // `Expectation::Production` and `Expectation::Unspecified`: 90 -> 92, with a recorded row of
  // their own. `ErrorData::OutOfMemory` came with trees in the caller's allocator: 92 -> 93, one
  // unit variant, and the recorded row carries it.
  assert_eq!(
    found.len(),
    9,
    "the scan found {} public enum(s) across {} files, expected 9 — a file gained or lost one, \
     or the line-matching in `find_public_enums` stopped seeing the surface",
    found.len(),
    FILES.len(),
  );
  let variants_read: usize = found.iter().map(|enum_| enum_.variants.len()).sum();
  assert_eq!(
    variants_read, 93,
    "the scan read {variants_read} variant(s) out of 9 enums, expected 93 — an enum gained or \
     lost one, or `read_variants` stopped seeing them",
  );

  let mut failures = Vec::new();
  for axis in AXES {
    audit(axis, &found, &mut failures);
  }

  assert!(
    failures.is_empty(),
    "{} public enum contract(s) not accounted for:\n{}",
    failures.len(),
    failures.join("\n"),
  );
}
