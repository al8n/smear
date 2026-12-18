//! End-to-end GraphQLx production tests.
//!
//! The parser API is deliberately source-generic.  Each successful case below
//! is exercised through the concrete lexer over `str`, `[u8]`, and `Bytes`
//! (when enabled), so the AST aliases and parser entry points cannot
//! accidentally become tied to one source representation.

use smear_lexer::graphqlx::{
  LitFloat, LitInt,
  syntactic::{SyntacticState, SyntacticTokenKind},
};
use tokora::{
  FatalContext, Parse, ParseAttempt, Parser, SimpleSpan, span::AsSpan, utils::Equivalent,
};

use super::{
  GraphQLx, ast,
  error::{ErrorData, Expectation, GraphqlxErrors, Unclosed},
  syntactic::{self, GraphqlxInput, GraphqlxLexer},
};

/// The fatal context a `str`-sourced parse runs under.
type StrCtx<'inp> =
  FatalContext<'inp, GraphqlxLexer<'inp, str>, GraphqlxErrors<&'inp str>, GraphQLx>;
/// The fatal context a `[u8]`-sourced parse runs under.
type SliceCtx<'inp> =
  FatalContext<'inp, GraphqlxLexer<'inp, [u8]>, GraphqlxErrors<&'inp [u8]>, GraphQLx>;
/// The fatal context for an owned, refcount-sliced [`bytes_1::Bytes`] source.
#[cfg(feature = "bytes_1")]
type BytesCtx<'inp> = FatalContext<
  'inp,
  GraphqlxLexer<'inp, ::bytes_1::Bytes>,
  GraphqlxErrors<::bytes_1::Bytes>,
  GraphQLx,
>;

/// Drives `f` over a `str` source under `Fatal<GraphqlxErrors<&str>>`.
fn drive_str<'inp, O>(
  f: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, str, StrCtx<'inp>>,
  ) -> Result<O, GraphqlxErrors<&'inp str>>,
  input: &'inp str,
) -> Result<O, GraphqlxErrors<&'inp str>> {
  Parser::with_parser::<'inp, GraphqlxLexer<'inp, str>, O, GraphqlxErrors<&'inp str>, _, GraphQLx>(
    f,
  )
  .parse_str(input)
}

/// Drives `f` over a `str` source under `Fatal<GraphqlxErrors<&str>>`, its lexer started in
/// `state`.
fn drive_str_with_state<'inp, O>(
  f: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, str, StrCtx<'inp>>,
  ) -> Result<O, GraphqlxErrors<&'inp str>>,
  input: &'inp str,
  state: SyntacticState,
) -> Result<O, GraphqlxErrors<&'inp str>> {
  Parser::with_parser::<'inp, GraphqlxLexer<'inp, str>, O, GraphqlxErrors<&'inp str>, _, GraphQLx>(
    f,
  )
  .parse_str_with_state(input, state)
}

/// Drives `f` over a `[u8]` source under `Fatal<GraphqlxErrors<&[u8]>>`.
fn drive_slice<'inp, O>(
  f: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, [u8], SliceCtx<'inp>>,
  ) -> Result<O, GraphqlxErrors<&'inp [u8]>>,
  input: &'inp [u8],
) -> Result<O, GraphqlxErrors<&'inp [u8]>> {
  Parser::with_parser::<
    'inp,
    GraphqlxLexer<'inp, [u8]>,
    O,
    GraphqlxErrors<&'inp [u8]>,
    _,
    GraphQLx,
  >(f)
  .parse_slice(input)
}

#[cfg(feature = "bytes_1")]
fn drive_bytes_as_slice<'inp, O>(
  f: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, [u8], SliceCtx<'inp>>,
  ) -> Result<O, GraphqlxErrors<&'inp [u8]>>,
  input: &'inp ::bytes_1::Bytes,
) -> Result<O, GraphqlxErrors<&'inp [u8]>> {
  Parser::with_parser::<
    'inp,
    GraphqlxLexer<'inp, [u8]>,
    O,
    GraphqlxErrors<&'inp [u8]>,
    _,
    GraphQLx,
  >(f)
  .parse_bytes(input)
}

/// Drives `f` over an owned [`bytes_1::Bytes`] source rather than Tokora's
/// byte-slice convenience adapter.
#[cfg(feature = "bytes_1")]
fn drive_owned_bytes<'inp, O>(
  f: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, ::bytes_1::Bytes, BytesCtx<'inp>>,
  ) -> Result<O, GraphqlxErrors<::bytes_1::Bytes>>,
  input: &'inp ::bytes_1::Bytes,
) -> Result<O, GraphqlxErrors<::bytes_1::Bytes>> {
  Parser::with_parser::<
    'inp,
    GraphqlxLexer<'inp, ::bytes_1::Bytes>,
    O,
    GraphqlxErrors<::bytes_1::Bytes>,
    _,
    GraphQLx,
  >(f)
  .parse(input)
}

/// Runs `parser` over `src` as `str`, `[u8]`, and (behind the feature) `Bytes`.
macro_rules! accept_all {
  ($parser:expr, $src:expr, $check:path) => {{
    $check(drive_str($parser, $src).expect(concat!("str accept: ", $src)));
    $check(drive_slice($parser, $src.as_bytes()).expect(concat!("slice accept: ", $src)));
    #[cfg(feature = "bytes_1")]
    {
      let owned = ::bytes_1::Bytes::from_static($src.as_bytes());
      $check(drive_bytes_as_slice($parser, &owned).expect(concat!("bytes accept: ", $src)));
    }
  }};
}

/// Asserts `parser` rejects `src` over both borrowed source forms.
macro_rules! reject_all {
  ($parser:expr, $src:expr) => {{
    assert!(
      drive_str(|inp| $parser(inp).map(|_| ()), $src).is_err(),
      "str should reject: {:?}",
      $src
    );
    assert!(
      drive_slice(|inp| $parser(inp).map(|_| ()), $src.as_bytes()).is_err(),
      "slice should reject: {:?}",
      $src
    );
  }};
}

fn assert_unexpected<'inp>(
  parser: impl for<'c> FnMut(
    &mut GraphqlxInput<'inp, 'c, str, StrCtx<'inp>>,
  ) -> Result<(), GraphqlxErrors<&'inp str>>,
  input: &'inp str,
  expected: Expectation,
  found: Option<SyntacticTokenKind>,
) -> SimpleSpan {
  let error = drive_str(parser, input)
    .expect_err("input should report a typed parser error")
    .into_iter()
    .next()
    .expect("parser error collection should contain one error");
  let span = error.span();
  let data = error.into_data();
  assert!(
    matches!(
      &data,
      ErrorData::UnexpectedToken(unexpected)
        if unexpected.expected() == &expected && unexpected.found().copied() == found
    ),
    "{input:?}: expected {expected:?} with {found:?} found, the parser reported {data:?}"
  );
  span
}

#[test]
fn names_and_paths_are_source_generic() {
  fn check_name<S: AsRef<[u8]>>(name: ast::Name<S>) {
    assert!("true".equivalent(name.source()));
    assert_eq!(name.as_span(), &SimpleSpan::new(0, 4));
  }
  accept_all!(ast::Name::graphqlx, "true", check_name);

  fn check_path<S: AsRef<[u8]>>(path: ast::Path<S>) {
    assert_eq!(
      path.root(),
      &ast::PathRoot::Dependency(SimpleSpan::new(0, 3))
    );
    assert_eq!(path.segments().len(), 2);
    assert!("Core".equivalent(path.segments()[0].source()));
    assert!("Item".equivalent(path.segments()[1].source()));
    assert_eq!(path.span(), &SimpleSpan::new(0, 13));
  }
  accept_all!(syntactic::path, "^::Core::Item", check_path);
}

#[test]
fn every_path_root_is_read_and_a_leading_separator_is_refused() {
  use core::num::NonZeroUsize;
  use std::string::ToString;
  use tokora::diagnostic::Diagnose;

  let twice = NonZeroUsize::new(2).expect("two is not zero");
  for (src, root, end) in [
    ("Core::Item", ast::PathRoot::Relative, 10),
    (
      "~::Core::Item",
      ast::PathRoot::Package(SimpleSpan::new(0, 3)),
      13,
    ),
    (
      "^ :: Core",
      ast::PathRoot::Dependency(SimpleSpan::new(0, 4)),
      9,
    ),
    (
      "..:: .. ::Core",
      ast::PathRoot::Parent(ast::ParentRoot::new(SimpleSpan::new(0, 10), twice)),
      14,
    ),
  ] {
    let path = drive_str(syntactic::path, src).expect(src);
    assert_eq!(path.root(), &root, "{src:?}");
    assert_eq!(
      path.span(),
      &SimpleSpan::new(0, end),
      "{src:?}: a path's span starts at its root"
    );
  }

  // `::` only joins: where a path begins it roots nothing, and the refusal says how a dependency
  // path is written.
  let error = drive_str(syntactic::path, "::Core::Item")
    .expect_err("a leading `::` must be refused")
    .into_iter()
    .next()
    .expect("one error");
  assert!(
    matches!(error.data(), ErrorData::LeadingPathSeparator),
    "{:?}",
    error.data()
  );
  assert_eq!(error.span(), SimpleSpan::new(0, 2));
  assert_eq!(error.to_string(), "a path cannot start with `::`");
  assert_eq!(error.help(), Some("a dependency path starts with `^::`"));

  // A root's sigil without its `::` is refused at the token in its place.
  for src in ["~Core", "^Core", "..Core", ".. .. ::Core"] {
    assert!(drive_str(syntactic::path, src).is_err(), "{src:?}");
  }
}

/// A root's sigil that meets the end of input outside a `const { … }` block is refused by the
/// committed `::` atom, as the end of input with no `::` named: in an executable document's
/// variable default, and in a path on its own after each sigil. Only a block names the `::`, where
/// its refusal stands at the source's end.
#[test]
fn a_roots_sigil_at_the_end_outside_a_block_is_refused_by_the_separator_atom() {
  assert_unexpected(
    |inp| ast::ExecutableDocument::graphqlx(inp).map(|_| ()),
    "query Q($v: T = ~",
    Expectation::Unspecified,
    None,
  );
  for src in ["~", "^", ".."] {
    assert_unexpected(
      |inp| syntactic::path(inp).map(|_| ()),
      src,
      Expectation::Unspecified,
      None,
    );
  }
}

#[test]
fn path_try_api_declines_without_consuming_a_non_path_head() {
  let (declined, leftover) = drive_str(
    |inp| {
      let attempt = ast::Path::try_graphqlx(inp)?;
      let leftover = inp.next()?.map(|token| token.data().kind());
      Ok::<_, GraphqlxErrors<&str>>((attempt == ParseAttempt::Decline, leftover))
    },
    "$value",
  )
  .expect("try path should decline instead of reporting a failure");

  assert!(declined);
  assert_eq!(leftover, Some(SyntacticTokenKind::Dollar));
}

#[test]
fn extended_values_cover_set_map_object_and_variables() {
  fn check_set<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let set = match value {
      ast::InputValue::Set(set) => set,
      _ => panic!("expected set"),
    };
    assert_eq!(set.values().len(), 3);
    assert!(matches!(set.values()[0], ast::InputValue::Int(_)));
    assert!(matches!(set.values()[1], ast::InputValue::Boolean(_)));
    assert!(matches!(set.values()[2], ast::InputValue::Enum(_)));
    assert_eq!(set.span(), &SimpleSpan::new(0, 29));
  }
  accept_all!(
    ast::InputValue::graphqlx,
    "set!{ 1 true ^::Some::Value }",
    check_set
  );

  fn check_map<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let map = match value {
      ast::InputValue::Map(map) => map,
      _ => panic!("expected map"),
    };
    assert_eq!(map.entries().len(), 2);
    assert!(matches!(map.entries()[0].key(), ast::InputValue::Enum(_)));
    assert!(matches!(map.entries()[0].value(), ast::InputValue::Int(_)));
    assert!(matches!(map.entries()[1].value(), ast::InputValue::Set(_)));
  }
  accept_all!(
    syntactic::value::value,
    "map!{ one => 1 two => set!{ false } }",
    check_map
  );

  fn check_object<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let object = match value {
      ast::InputValue::Object(object) => object,
      _ => panic!("expected object"),
    };
    assert_eq!(object.fields().len(), 1);
    assert!("field".equivalent(object.fields()[0].name().source()));
    assert!(matches!(
      object.fields()[0].value(),
      ast::InputValue::List(_)
    ));
  }
  accept_all!(
    ast::InputValue::graphqlx,
    "{ field: [1 null] }",
    check_object
  );

  fn check_variable<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let variable = match value {
      ast::InputValue::Variable(variable) => variable,
      _ => panic!("expected variable"),
    };
    assert!("value".equivalent(variable.name().source()));
  }
  accept_all!(ast::InputValue::graphqlx, "$value", check_variable);
  reject_all!(ast::ConstInputValue::graphqlx, "$value");
}

#[test]
fn graphqlx_radix_literals_and_enum_paths_preserve_their_heads() {
  fn hex_int<S: AsRef<[u8]>>(value: ast::IntValue<S>) {
    assert!(matches!(
      value.source(),
      LitInt::Hex(source) if "0x2A".equivalent(source)
    ));
  }
  accept_all!(ast::IntValue::graphqlx, "0x2A", hex_int);

  fn binary_int<S: AsRef<[u8]>>(value: ast::IntValue<S>) {
    assert!(matches!(
      value.source(),
      LitInt::Binary(source) if "0b1010".equivalent(source)
    ));
  }
  accept_all!(ast::IntValue::graphqlx, "0b1010", binary_int);

  fn octal_int<S: AsRef<[u8]>>(value: ast::IntValue<S>) {
    assert!(matches!(
      value.source(),
      LitInt::Octal(source) if "0o52".equivalent(source)
    ));
  }
  accept_all!(ast::IntValue::graphqlx, "0o52", octal_int);

  fn hex_float<S: AsRef<[u8]>>(value: ast::FloatValue<S>) {
    assert!(matches!(
      value.source(),
      LitFloat::Hex(source) if "0x1.8p3".equivalent(source)
    ));
  }
  accept_all!(ast::FloatValue::graphqlx, "0x1.8p3", hex_float);

  fn check_enum<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let value = match value {
      ast::InputValue::Enum(value) => value,
      _ => panic!("expected an enum path"),
    };
    assert!(!value.segments().is_empty());
  }
  accept_all!(ast::InputValue::graphqlx, "set", check_enum);
  accept_all!(ast::InputValue::graphqlx, "map", check_enum);
  accept_all!(ast::InputValue::graphqlx, "set::Member", check_enum);
}

#[test]
fn a_char_literal_is_a_value_in_every_value_grammar() {
  fn check_char<S: AsRef<[u8]>>(value: ast::CharValue<S>) {
    assert_eq!(value.value().value(), '\'');
    assert_eq!(value.span(), &SimpleSpan::new(0, 4));
  }
  accept_all!(ast::CharValue::graphqlx, "'\\''", check_char);

  // A list's member test goes on at a `char`, so the two are two elements.
  fn check_list<S: AsRef<[u8]>>(value: ast::InputValue<S>) {
    let list = match value {
      ast::InputValue::List(list) => list,
      _ => panic!("expected a list"),
    };
    assert_eq!(list.values().len(), 2);
    assert!(matches!(
      &list.values()[1],
      ast::InputValue::Char(value) if value.value().value() == '\n'
    ));
  }
  accept_all!(ast::InputValue::graphqlx, "['a' '\\n']", check_list);

  fn check_const<S: AsRef<[u8]>>(value: ast::ConstInputValue<S>) {
    let set = match value {
      ast::ConstInputValue::Set(set) => set,
      _ => panic!("expected a set"),
    };
    assert!(matches!(
      &set.values()[0],
      ast::ConstInputValue::Char(value) if value.value().value() == '"'
    ));
  }
  accept_all!(ast::ConstInputValue::graphqlx, "set!{ '\"' }", check_const);

  assert_unexpected(
    |inp| ast::CharValue::graphqlx(inp).map(|_| ()),
    "\"a\"",
    Expectation::Production("a character"),
    Some(SyntacticTokenKind::InlineString),
  );
}

#[test]
fn a_schema_position_reads_what_a_constant_one_reads() {
  for src in [
    "[1, 'c', {a: ^::b::C}]",
    "set!{ X }",
    "map!{ 1 => true }",
    "null",
  ] {
    assert_eq!(
      drive_str(ast::ConstInputValue::graphqlx_schema, src).expect(src),
      drive_str(ast::ConstInputValue::graphqlx, src).expect(src),
      "{src}"
    );
  }
  assert!(drive_str(ast::ConstInputValue::graphqlx_schema, "$x").is_err());

  assert_eq!(
    drive_str(ast::DefaultInputValue::graphqlx_schema, "= [1]").expect("a default"),
    drive_str(ast::DefaultInputValue::graphqlx, "= [1]").expect("a default"),
  );
  let (declined, leftover) = drive_str(
    |inp| {
      let attempt = ast::DefaultInputValue::try_graphqlx_schema(inp)?;
      let leftover = inp.next()?.map(|token| token.data().kind());
      Ok::<_, GraphqlxErrors<&str>>((attempt == ParseAttempt::Decline, leftover))
    },
    "@d",
  )
  .expect("an absent default declines");
  assert!(declined);
  assert_eq!(leftover, Some(SyntacticTokenKind::At));

  assert_eq!(
    drive_str(ast::ConstArgument::graphqlx_schema, "x: 'c'").expect("an argument"),
    drive_str(ast::ConstArgument::graphqlx, "x: 'c'").expect("an argument"),
  );
  assert_eq!(
    drive_str(ast::ConstArguments::graphqlx_schema, "(x: 1, y: [2])").expect("arguments"),
    drive_str(ast::ConstArguments::graphqlx, "(x: 1, y: [2])").expect("arguments"),
  );
  assert_eq!(
    drive_str(ast::ConstDirective::graphqlx_schema, "@a(x: 1)").expect("a directive"),
    drive_str(ast::ConstDirective::graphqlx, "@a(x: 1)").expect("a directive"),
  );
  assert_eq!(
    drive_str(ast::ConstDirectives::graphqlx_schema, "@a(x: 1) @b").expect("directives"),
    drive_str(ast::ConstDirectives::graphqlx, "@a(x: 1) @b").expect("directives"),
  );
}

#[test]
fn a_schema_position_reads_the_typed_forms_and_a_constant_one_does_not() {
  let object = drive_str(ast::ConstInputValue::graphqlx_schema, "P { x: 1 }").expect("an object");
  let ast::ConstInputValue::TypedObject(object) = &object else {
    panic!("a path before `{{` is a typed object: {object:?}")
  };
  assert_eq!(object.fields().len(), 1);
  assert!(object.ty().type_generics().is_none());
  assert_eq!(*object.span(), SimpleSpan::new(0, 10));
  assert_eq!(*object.ty().span(), SimpleSpan::new(0, 1));

  let generic = drive_str(ast::ConstInputValue::graphqlx_schema, "Box<i32> {}").expect("an object");
  let ast::ConstInputValue::TypedObject(generic) = &generic else {
    panic!("type arguments and then `{{` are a typed object: {generic:?}")
  };
  assert!(generic.fields().is_empty());
  assert_eq!(*generic.ty().span(), SimpleSpan::new(0, 8));
  assert_eq!(*generic.span(), SimpleSpan::new(0, 11));

  let value = drive_str(ast::ConstInputValue::graphqlx_schema, "Url(\"x\")").expect("a value");
  let ast::ConstInputValue::Typed(value) = &value else {
    panic!("a path before `(` is a typed value: {value:?}")
  };
  assert!(matches!(value.value(), ast::ConstInputValue::String(_)));
  assert_eq!(*value.span(), SimpleSpan::new(0, 8));

  // The corner: a name and then an object are one typed object in a schema position's list, and
  // two elements in an executable document's.
  let schema = drive_str(ast::ConstInputValue::graphqlx_schema, "[RED {a: 1}]").expect("a list");
  let ast::ConstInputValue::List(schema) = &schema else {
    panic!("a list: {schema:?}")
  };
  assert_eq!(schema.values().len(), 1);
  assert!(matches!(
    schema.values()[0],
    ast::ConstInputValue::TypedObject(_)
  ));
  let constant = drive_str(ast::ConstInputValue::graphqlx, "[RED {a: 1}]").expect("a list");
  let ast::ConstInputValue::List(constant) = &constant else {
    panic!("a list: {constant:?}")
  };
  assert_eq!(constant.values().len(), 2);
  assert!(matches!(
    constant.values()[0],
    ast::ConstInputValue::Enum(_)
  ));

  // `set` with no `!` is a path, so it names a typed object's type here.
  assert!(matches!(
    drive_str(ast::ConstInputValue::graphqlx_schema, "set { a: 1 }").expect("an object"),
    ast::ConstInputValue::TypedObject(_)
  ));
  // Type arguments that open neither bracket are refused.
  assert!(drive_str(ast::ConstInputValue::graphqlx_schema, "Box<i32> 1").is_err());
}

/// A field's default stands between its type and its directives and spans from its `=`; a field
/// that writes neither has neither. A typed form is a field's default as it is an input value's,
/// and what goes on with an expression after the default is refused at its operator, against the
/// block.
#[test]
fn a_field_writes_a_default_between_its_type_and_its_directives() {
  let field = drive_str(ast::FieldDefinition::graphqlx, "f: Int = 1 @deprecated").expect("a field");
  let default = field.default_value().expect("a default");
  assert_eq!(*default.span(), SimpleSpan::new(7, 10));
  assert!(matches!(default.value(), ast::ConstInputValue::Int(_)));
  assert_eq!(
    field
      .directives()
      .expect("its directives")
      .directives()
      .len(),
    1
  );
  assert_eq!(*field.span(), SimpleSpan::new(0, 22));

  let bare = drive_str(ast::FieldDefinition::graphqlx, "f: Int").expect("a field");
  assert!(bare.default_value().is_none());
  assert!(bare.directives().is_none());

  let directed = drive_str(ast::FieldDefinition::graphqlx, "f: Int @d").expect("a field");
  assert!(directed.default_value().is_none());
  assert!(directed.directives().is_some());

  let typed =
    drive_str(ast::FieldDefinition::graphqlx, "f: Shape = Circle { r: 1 }").expect("a field");
  assert!(matches!(
    typed.default_value().map(|default| default.value()),
    Some(ast::ConstInputValue::TypedObject(_))
  ));

  let span = assert_unexpected(
    |inp| ast::FieldDefinition::graphqlx(inp).map(|_| ()),
    "f: Int = 1 + 2",
    Expectation::ConstBlock,
    Some(SyntacticTokenKind::Plus),
  );
  assert_eq!(span, SimpleSpan::new(11, 12));
}

/// The scalar of a type-system document's one item.
fn sdl_scalar<'a>(
  document: &ast::TypeSystemDocument<&'a str>,
) -> ast::ScalarTypeDefinition<&'a str> {
  let ast::TypeSystemItem::Definition(described) = &document.definitions()[0] else {
    panic!("the first item is a definition");
  };
  let ast::TypeSystemDefinition::Type(ast::TypeDefinition::Scalar(scalar)) = described.node()
  else {
    panic!("the first item is a scalar");
  };
  scalar.clone()
}

/// A scalar, an enum, an interface and a union write a default at their end, spanning from its
/// `=`; a union's is its second `=`, behind its members.
#[test]
fn four_definitions_write_a_default_at_their_end() {
  let document =
    drive_str(ast::TypeSystemDocument::graphqlx, "scalar S = 0").expect("a scalar's default");
  let scalar = sdl_scalar(&document);
  let default = scalar.default_value().expect("a default");
  assert_eq!(*default.span(), SimpleSpan::new(9, 12));
  assert_eq!(*scalar.span(), SimpleSpan::new(0, 12));

  let document = drive_str(
    ast::TypeSystemDocument::graphqlx,
    "scalar D<T> @x where T: I = 0",
  )
  .expect("a default after a where clause");
  let scalar = sdl_scalar(&document);
  assert!(scalar.where_clause().is_some());
  assert_eq!(
    *scalar.default_value().expect("a default").span(),
    SimpleSpan::new(26, 29)
  );

  let definition = |text: &'static str| {
    let document = drive_str(ast::TypeSystemDocument::graphqlx, text).expect(text);
    let ast::TypeSystemItem::Definition(described) = &document.definitions()[0] else {
      panic!("{text}: the first item is a definition");
    };
    let ast::TypeSystemDefinition::Type(definition) = described.node() else {
      panic!("{text}: the first item is a type definition");
    };
    definition.clone()
  };
  let ast::TypeDefinition::Enum(enumeration) = definition("enum E { A } = A") else {
    panic!("an enum");
  };
  let default = enumeration.default_value().expect("an enum's default");
  assert_eq!(*default.span(), SimpleSpan::new(13, 16));
  assert!(matches!(default.value(), ast::ConstInputValue::Enum(_)));
  let ast::TypeDefinition::Interface(interface) = definition("interface I { a: Int } = Impl")
  else {
    panic!("an interface");
  };
  assert_eq!(
    *interface.default_value().expect("a default").span(),
    SimpleSpan::new(23, 29)
  );
  let ast::TypeDefinition::Union(union) = definition("union U = A | B = A") else {
    panic!("a union");
  };
  assert_eq!(
    union
      .member_types()
      .expect("its members")
      .target()
      .members()
      .len(),
    2
  );
  assert_eq!(
    *union.default_value().expect("a default").span(),
    SimpleSpan::new(16, 19)
  );
  let ast::TypeDefinition::Union(bare) = definition("union U @d") else {
    panic!("a union");
  };
  assert!(bare.default_value().is_none());

  // What goes on with an expression after a default is refused at its operator, against the block.
  let span = assert_unexpected(
    |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
    "scalar S = 1 + 2",
    Expectation::ConstBlock,
    Some(SyntacticTokenKind::Plus),
  );
  assert_eq!(span, SimpleSpan::new(13, 14));
}

/// A union's members are types: a path, a list, and either written with `!`, in a definition and in
/// an extension.
#[test]
fn a_unions_members_are_types() {
  let document = drive_str(ast::TypeSystemDocument::graphqlx, "union U = A | [B] | C!")
    .expect("a union of types");
  let ast::TypeSystemItem::Definition(described) = &document.definitions()[0] else {
    panic!("the first item is a definition");
  };
  let ast::TypeSystemDefinition::Type(ast::TypeDefinition::Union(union)) = described.node() else {
    panic!("the first item is a union");
  };
  let members = union
    .member_types()
    .expect("its members")
    .target()
    .members();
  assert_eq!(members.len(), 3);
  assert!(matches!(&members[0], ast::Type::Path(path) if !path.required()));
  assert!(matches!(&members[1], ast::Type::List(_)));
  assert!(matches!(&members[2], ast::Type::Path(path) if path.required()));
  assert_eq!(*members[1].span(), SimpleSpan::new(14, 17));
  drive_str(ast::TypeSystemDocument::graphqlx, "extend union U = [A]").expect("an extension");
}

/// An object's and an input object's default is derived from their fields, so an `=` after their
/// body is refused there, against the next item.
#[test]
fn an_object_and_an_input_object_refuse_a_default() {
  for (text, at) in [
    ("type T { a: Int } = x", (18, 19)),
    ("input I { a: Int } = {}", (19, 20)),
    ("type A @d = B", (10, 11)),
  ] {
    let span = assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      text,
      Expectation::DerivedDefault,
      Some(SyntacticTokenKind::Equal),
    );
    assert_eq!(span, SimpleSpan::new(at.0, at.1), "{text}");
  }
}

/// A constant is an item: its name, its type and its value, spanning from its keyword, or its
/// description, to its value's end, and its value from its `=`.
#[test]
fn a_constant_is_an_item() {
  let document = drive_str(
    ast::TypeSystemDocument::graphqlx,
    "const KB: u32 = 1024\n\"d\" const HOME: Link = Url(\"x\")",
  )
  .expect("two constants");
  let ast::TypeSystemItem::Const(constant) = &document.definitions()[0] else {
    panic!("the first item is a constant");
  };
  assert_eq!(*constant.name().as_span(), SimpleSpan::new(6, 8));
  assert!(constant.description().is_none());
  assert_eq!(*constant.span(), SimpleSpan::new(0, 20));
  assert_eq!(*constant.value().span(), SimpleSpan::new(14, 20));
  let ast::TypeSystemItem::Const(described) = &document.definitions()[1] else {
    panic!("the second item is a constant");
  };
  assert!(described.description().is_some());
  assert_eq!(*described.span(), SimpleSpan::new(21, 52));
  assert!(matches!(
    described.value().value(),
    ast::ConstInputValue::Typed(_)
  ));

  // At the mixed root and in a module's body too.
  let document = drive_str(
    ast::Document::graphqlx,
    "mod m { const X: i32 = 1 }\nconst Y: i32 = 2",
  )
  .expect("a constant in a module, and one at the root");
  assert_eq!(document.definitions().len(), 2);
  assert!(matches!(
    document.definitions()[1],
    ast::DocumentItem::Const(_)
  ));

  // A `{` behind a path at a constant's value. At a mixed root the path is the value and the `{`
  // the query's; at a type-system root and in a module's body the `{` is refused, as it is behind
  // type arguments at every root. A typed value and a block read as anywhere.
  let document = drive_str(ast::Document::graphqlx, "const D: Color = RED\n{ a: b }")
    .expect("a constant and a query");
  assert_eq!(document.definitions().len(), 2);
  let span = assert_unexpected(
    |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
    "const X: Shape = Circle { r: 1 }",
    Expectation::BlockAtItemEnd,
    Some(SyntacticTokenKind::LBrace),
  );
  assert_eq!(span, SimpleSpan::new(24, 25));
  let span = assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod m { const X: Shape = Circle { r: 1 } }",
    Expectation::BlockAtItemEnd,
    Some(SyntacticTokenKind::LBrace),
  );
  assert_eq!(span, SimpleSpan::new(32, 33));
  let span = assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "const X: Shape = Box<i32> { v: 1 }",
    Expectation::BlockAtItemEnd,
    Some(SyntacticTokenKind::LBrace),
  );
  assert_eq!(span, SimpleSpan::new(26, 27));
  for text in [
    "const X: T = U(1)",
    "const X: T = const { Circle { r: 1 } }",
  ] {
    drive_str(ast::TypeSystemDocument::graphqlx, text).expect(text);
    drive_str(ast::Document::graphqlx, text).expect(text);
  }

  // A type parameter, a missing `=` and an expression after the value are each refused.
  let span = assert_unexpected(
    |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
    "const MAX<T>: T = 1",
    Expectation::ConstantColon,
    Some(SyntacticTokenKind::LAngle),
  );
  assert_eq!(span, SimpleSpan::new(9, 10));
  assert_unexpected(
    |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
    "const X: i32",
    Expectation::Equal,
    None,
  );
  let span = assert_unexpected(
    |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
    "const X: i32 = 1 + 2",
    Expectation::ConstBlock,
    Some(SyntacticTokenKind::Plus),
  );
  assert_eq!(span, SimpleSpan::new(17, 18));
}

/// A `type` definition is an alias where an `=` follows its name and its parameters, and an object
/// everywhere else; an alias names a type, with a `where` clause where one is written.
#[test]
fn a_type_definition_is_an_alias_behind_an_equal() {
  let document = drive_str(
    ast::TypeSystemDocument::graphqlx,
    "type Ids = [id!]\ntype Dict<K, V> = HashMap<K, V> where K: MapKey\ntype T implements I { a: Int }",
  )
  .expect("two aliases and an object");
  let definition = |at: usize| {
    let ast::TypeSystemItem::Definition(described) = &document.definitions()[at] else {
      panic!("item {at} is a definition");
    };
    let ast::TypeSystemDefinition::Type(definition) = described.node() else {
      panic!("item {at} is a type definition");
    };
    definition.clone()
  };
  let ast::TypeDefinition::Alias(ids) = definition(0) else {
    panic!("an alias");
  };
  assert!(matches!(ids.ty(), ast::Type::List(_)));
  assert_eq!(*ids.span(), SimpleSpan::new(0, 16));
  let ast::TypeDefinition::Alias(dict) = definition(1) else {
    panic!("an alias");
  };
  assert!(dict.where_clause().is_some());
  assert!(matches!(definition(2), ast::TypeDefinition::Object(_)));

  // At the mixed root a `{` after the alias's type is a query.
  let document =
    drive_str(ast::Document::graphqlx, "type A = B\n{ f }").expect("an alias and a query");
  assert_eq!(document.definitions().len(), 2);
}

/// The rule at an item's end, row by row: a bare path and then `{` ends the default where a query may
/// begin after the item and is refused where none may; type arguments and then `{` are refused
/// wherever the item stands; a typed value and a block read as anywhere, and a typed object inside a
/// block or an aggregate is a member's.
#[test]
fn a_typed_object_stands_at_no_items_end() {
  // A mixed document's root: the path is the default, and the `{` the query's.
  let document = drive_str(ast::Document::graphqlx, "scalar S = A\n{ x }").expect("two entries");
  assert_eq!(document.definitions().len(), 2);
  let document =
    drive_str(ast::Document::graphqlx, "enum Color { RED } = RED\n{ x }").expect("two entries");
  assert_eq!(document.definitions().len(), 2);

  // A type-system document's root, a module's body, and a described definition at either.
  for (text, at) in [
    ("scalar S = A { x: 1 }", (13, 14)),
    ("\"d\" scalar S = A { x: 1 }", (17, 18)),
    ("union U = A | B = A { x: 1 }", (20, 21)),
    ("interface I { a: Int } = Impl { a: 1 }", (30, 31)),
  ] {
    let span = assert_unexpected(
      |inp| ast::TypeSystemDocument::graphqlx(inp).map(|_| ()),
      text,
      Expectation::BlockAtItemEnd,
      Some(SyntacticTokenKind::LBrace),
    );
    assert_eq!(span, SimpleSpan::new(at.0, at.1), "{text}");
  }
  let span = assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod m { scalar S = A { x: 1 } }",
    Expectation::BlockAtItemEnd,
    Some(SyntacticTokenKind::LBrace),
  );
  assert_eq!(span, SimpleSpan::new(21, 22));

  // Type arguments and then `{`: refused at every root.
  let span = assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "scalar S = Box<i32> { v: 1 }",
    Expectation::BlockAtItemEnd,
    Some(SyntacticTokenKind::LBrace),
  );
  assert_eq!(span, SimpleSpan::new(20, 21));

  // A typed value, a block, and a typed object inside a block or an aggregate read as anywhere.
  for text in [
    "scalar S = Url(\"x\")",
    "scalar S = Box<i32>(1)",
    "scalar S = const { Circle { r: 1 } }",
    "scalar S = [Circle { r: 1 }]",
    "scalar S = { a: Circle { r: 1 } }",
  ] {
    drive_str(ast::TypeSystemDocument::graphqlx, text).expect(text);
    drive_str(ast::Document::graphqlx, text).expect(text);
  }
  let document =
    drive_str(ast::TypeSystemDocument::graphqlx, "scalar S = Url(\"x\")").expect("a typed value");
  assert!(matches!(
    sdl_scalar(&document)
      .default_value()
      .map(|default| default.value()),
    Some(ast::ConstInputValue::Typed(_))
  ));

  // The value production at an item's end, on its own: its `{` is left for what reads next.
  let value = drive_str(syntactic::value::schema_item_value, "A").expect("a path");
  assert!(matches!(value, ast::ConstInputValue::Enum(_)));
  assert!(drive_str(syntactic::value::schema_item_value, "Box<i32> { v: 1 }").is_err());
}

/// A rewind across a block restores the lexer to its state before the block, so what is read after
/// the rewind is lexed outside the block's mode: the prefixed string the block held is a name and a
/// string again.
#[test]
fn a_rewind_across_a_block_restores_the_lexer_outside_the_block() {
  let (read, before, after) = drive_str(
    |inp| {
      let before = inp.state();
      let mut read = None;
      let declined = inp.attempt(|inp| {
        read = ast::ConstInputValue::graphqlx_schema(inp).ok();
        None::<()>
      });
      assert!(declined.is_none());
      let after = inp.state();
      for kind in [
        SyntacticTokenKind::Identifier,
        SyntacticTokenKind::LBrace,
        SyntacticTokenKind::Identifier,
        SyntacticTokenKind::InlineString,
        SyntacticTokenKind::RBrace,
      ] {
        assert_eq!(inp.next()?.map(|token| token.data().kind()), Some(kind));
      }
      assert!(inp.next()?.is_none());
      Ok::<_, GraphqlxErrors<&str>>((read, before, after))
    },
    "const { b\"x\" }",
  )
  .expect("the rewound source lexes outside a block");
  let Some(ast::ConstInputValue::Block(block)) = &read else {
    panic!("the attempt read the whole block: {read:?}")
  };
  assert!(matches!(block.value(), ast::ConstInputValue::Bytes(_)));
  assert_eq!(after, before);
  assert!(!after.in_const_block());
}

/// The same rewind across a block that holds a typed form, whose type arguments close with `>>`
/// and hold a comma, and whose fields a separator divides: lexed again outside the block's mode,
/// the separator is trivia.
#[test]
fn a_rewind_across_a_typed_form_in_a_block_restores_the_lexer_outside_the_block() {
  use smear_lexer::graphqlx::syntactic::SyntacticTokenKind as T;

  let (read, before, after) = drive_str(
    |inp| {
      let before = inp.state();
      let mut read = None;
      let declined = inp.attempt(|inp| {
        read = ast::ConstInputValue::graphqlx_schema(inp).ok();
        None::<()>
      });
      assert!(declined.is_none());
      let after = inp.state();
      for kind in [
        T::Identifier,
        T::LBrace,
        T::Identifier,
        T::LAngle,
        T::Identifier,
        T::Identifier,
        T::LAngle,
        T::Identifier,
        T::RAngle,
        T::RAngle,
        T::LBrace,
        T::Identifier,
        T::Colon,
        T::Int,
        T::Identifier,
        T::Colon,
        T::Int,
        T::RBrace,
        T::RBrace,
      ] {
        assert_eq!(inp.next()?.map(|token| token.data().kind()), Some(kind));
      }
      assert!(inp.next()?.is_none());
      Ok::<_, GraphqlxErrors<&str>>((read, before, after))
    },
    "const { Pair<A, Box<u8>> { x: 1, y: 2 } }",
  )
  .expect("the rewound source lexes outside a block");
  let Some(ast::ConstInputValue::Block(block)) = &read else {
    panic!("the attempt read the whole block: {read:?}")
  };
  assert!(matches!(
    block.value(),
    ast::ConstInputValue::TypedObject(_)
  ));
  assert_eq!(after, before);
  assert!(!after.in_const_block());
}

/// The one value the block `text` holds, read as a schema position reads it.
fn in_block(text: &str) -> ast::ConstInputValue<&str> {
  match drive_str(ast::ConstInputValue::graphqlx_schema, text).expect(text) {
    ast::ConstInputValue::Block(block) => block.into_value(),
    other => panic!("{text}: no block: {other:?}"),
  }
}

/// The expression the block `text` holds.
fn expression_in(text: &str) -> ast::Expression<&str> {
  match in_block(text) {
    ast::ConstInputValue::Expression(expression) => expression,
    other => panic!("{text}: no expression: {other:?}"),
  }
}

/// Each term's binary operator, in written order.
fn binaries(expression: &ast::Expression<&str>) -> std::vec::Vec<Option<ast::BinaryOperatorKind>> {
  expression
    .operators()
    .iter()
    .map(|operators| operators.binary().map(|binary| binary.kind()))
    .collect()
}

/// Each term's prefix operators, in written order.
fn prefixes(
  expression: &ast::Expression<&str>,
) -> std::vec::Vec<std::vec::Vec<ast::PrefixOperatorKind>> {
  expression
    .operators()
    .iter()
    .map(|operators| {
      operators
        .prefixes()
        .iter()
        .map(|prefix| prefix.kind())
        .collect()
    })
    .collect()
}

/// Each binary operator's token is read as its kind, between two operands, and the first term has
/// none.
#[test]
fn each_binary_operator_is_read_as_its_kind() {
  use ast::BinaryOperatorKind as B;
  use std::format;

  for (operator, kind) in [
    ("*", B::Mul),
    ("/", B::Div),
    ("%", B::Rem),
    ("+", B::Add),
    ("-", B::Sub),
    ("<<", B::Shl),
    (">>", B::Shr),
    ("&", B::BitAnd),
    ("^", B::BitXor),
    ("|", B::BitOr),
  ] {
    let text = format!("const {{ 6 {operator} 7 }}");
    let expression = expression_in(&text);
    assert_eq!(binaries(&expression), [None, Some(kind)], "{text}");
    assert_eq!(expression.operands().len(), 2, "{text}");
    assert!(
      prefixes(&expression)
        .iter()
        .all(|prefixes| prefixes.is_empty()),
      "{text}"
    );
  }
}

/// `-` and `!` at a term's head are the prefix operators `Neg` and `Not`, before the one operand.
#[test]
fn each_prefix_operator_is_read_as_its_kind() {
  use ast::PrefixOperatorKind as P;
  use std::{format, vec};

  for (operator, kind) in [("-", P::Neg), ("!", P::Not)] {
    let text = format!("const {{ {operator}A }}");
    let expression = expression_in(&text);
    assert_eq!(expression.operands().len(), 1, "{text}");
    assert_eq!(binaries(&expression), [None], "{text}");
    assert_eq!(prefixes(&expression), [vec![kind]], "{text}");
  }
}

/// A chain is its operands and the operators before each, in written order: no precedence is
/// applied, and a run of prefix operators is one term's.
#[test]
fn a_chain_and_a_run_are_read_in_written_order() {
  use ast::{BinaryOperatorKind as B, PrefixOperatorKind as P};
  use std::vec;

  let chain = expression_in("const { 1 + 2 * 3 - 4 }");
  assert_eq!(chain.operands().len(), 4);
  assert_eq!(
    binaries(&chain),
    [None, Some(B::Add), Some(B::Mul), Some(B::Sub)]
  );

  let run = expression_in("const { - - 1 }");
  assert_eq!(run.operands().len(), 1);
  assert_eq!(prefixes(&run), [vec![P::Neg, P::Neg]]);

  let both = expression_in("const { 1 - -2 }");
  assert_eq!(binaries(&both), [None, Some(B::Sub)]);
  assert_eq!(prefixes(&both), [vec![], vec![P::Neg]]);
}

/// `HOUR-1`, `HOUR -1` and `HOUR - 1` are one subtraction, the same operands and kinds, and their
/// spans differ by the whitespace alone: no number carries a sign in a block.
#[test]
fn a_subtraction_is_one_whatever_its_spacing() {
  use ast::BinaryOperatorKind as B;

  for (text, minus, one) in [
    ("const { HOUR-1 }", 12, 13),
    ("const { HOUR -1 }", 13, 14),
    ("const { HOUR - 1 }", 13, 15),
  ] {
    let expression = expression_in(text);
    assert_eq!(binaries(&expression), [None, Some(B::Sub)], "{text}");
    let [hour, number] = expression.operands() else {
      panic!("{text}: two operands");
    };
    assert!(matches!(hour, ast::ConstInputValue::Enum(_)), "{text}");
    assert!(matches!(number, ast::ConstInputValue::Int(_)), "{text}");
    assert_eq!(hour.as_span(), &SimpleSpan::new(8, 12), "{text}");
    assert_eq!(number.as_span(), &SimpleSpan::new(one, one + 1), "{text}");
    let binary = expression.operators()[1].binary().expect("the `-`");
    assert_eq!(binary.span(), &SimpleSpan::new(minus, minus + 1), "{text}");
    assert_eq!(expression.span(), &SimpleSpan::new(8, one + 1), "{text}");
  }
}

/// After an operand a `^` is the operator, and at an operand's head it begins a path, the
/// dependency root's.
#[test]
fn a_caret_is_the_operator_after_an_operand_and_a_root_at_one() {
  let expression = expression_in("const { a ^ ^::b::C }");
  assert_eq!(
    binaries(&expression),
    [None, Some(ast::BinaryOperatorKind::BitXor)]
  );
  let ast::ConstInputValue::Enum(rooted) = &expression.operands()[1] else {
    panic!("the right operand is a path: {expression:?}");
  };
  assert!(matches!(
    rooted.source().root(),
    ast::PathRoot::Dependency(_)
  ));
}

/// A parenthesis is the one grouping in the tree: `(1 + 2) * 3` is two operands, the first a
/// parenthesis that holds an expression of its own.
#[test]
fn a_parenthesis_holds_an_expression_of_its_own() {
  let expression = expression_in("const { (1 + 2) * 3 }");
  assert_eq!(expression.operands().len(), 2);
  let ast::ConstInputValue::Paren(paren) = &expression.operands()[0] else {
    panic!("the first operand is a parenthesis: {expression:?}");
  };
  let ast::ConstInputValue::Expression(inner) = paren.value() else {
    panic!("the parenthesis holds an expression: {paren:?}");
  };
  assert_eq!(inner.operands().len(), 2);
}

/// An operand with no operator is the value itself, with nothing around it.
#[test]
fn a_lone_operand_is_the_value_itself() {
  assert!(matches!(
    in_block("const { 1 }"),
    ast::ConstInputValue::Int(_)
  ));
  let ast::ConstInputValue::Paren(paren) = in_block("const { (1) }") else {
    panic!("a parenthesis");
  };
  assert!(matches!(paren.value(), ast::ConstInputValue::Int(_)));
}

/// An expression's span runs from its first item, an operator or an operand, to its last operand,
/// and each operator's span is its token's.
#[test]
fn an_expressions_span_runs_from_its_first_item_to_its_last_operand() {
  let expression = expression_in("const { -1 + 2 }");
  assert_eq!(expression.span(), &SimpleSpan::new(8, 14));
  let first = &expression.operators()[0];
  assert_eq!(first.prefixes()[0].span(), &SimpleSpan::new(8, 9));
  let second = &expression.operators()[1];
  assert_eq!(
    second.binary().map(|binary| *binary.span()),
    Some(SimpleSpan::new(11, 12))
  );
  assert_eq!(expression.operands()[1].as_span(), &SimpleSpan::new(13, 14));
}

/// `const {-1}` is an expression of one operand whose prefix is `Neg`: the `1` is an unsigned
/// literal, and no sign is folded into it.
#[test]
fn a_minus_before_a_number_is_a_prefix_operator() {
  use std::vec;

  let expression = expression_in("const {-1}");
  assert_eq!(prefixes(&expression), [vec![ast::PrefixOperatorKind::Neg]]);
  let [number] = expression.operands() else {
    panic!("one operand: {expression:?}");
  };
  assert!(matches!(number, ast::ConstInputValue::Int(_)));
  assert_eq!(number.as_span(), &SimpleSpan::new(8, 9));
  assert_eq!(expression.span(), &SimpleSpan::new(7, 9));
}

/// The same rewind across a block that holds operators: the attempt reads the whole block, an
/// expression of four operands, and once it declines, what the block held is lexed outside the
/// block's mode: `<<` is still a shift, `>>` is two closers of type arguments, and `-4` is one
/// signed number.
#[test]
fn a_rewind_across_an_expression_in_a_block_restores_the_lexer_outside_the_block() {
  use smear_lexer::graphqlx::syntactic::SyntacticTokenKind as T;

  let (read, before, after) = drive_str(
    |inp| {
      let before = inp.state();
      let mut read = None;
      let declined = inp.attempt(|inp| {
        read = ast::ConstInputValue::graphqlx_schema(inp).ok();
        None::<()>
      });
      assert!(declined.is_none());
      let after = inp.state();
      for kind in [
        T::Identifier,
        T::LBrace,
        T::Int,
        T::Shl,
        T::Int,
        T::RAngle,
        T::RAngle,
        T::Int,
        T::Int,
        T::RBrace,
      ] {
        assert_eq!(inp.next()?.map(|token| token.data().kind()), Some(kind));
      }
      assert!(inp.next()?.is_none());
      Ok::<_, GraphqlxErrors<&str>>((read, before, after))
    },
    "const { 1 << 2 >> 3 -4 }",
  )
  .expect("the rewound source lexes outside a block");
  let Some(ast::ConstInputValue::Block(block)) = &read else {
    panic!("the attempt read the whole block: {read:?}")
  };
  let ast::ConstInputValue::Expression(expression) = block.value() else {
    panic!("the block holds an expression: {block:?}")
  };
  assert_eq!(expression.operands().len(), 4);
  assert_eq!(after, before);
  assert!(!after.in_const_block());
}

/// The block's mode is off after a block that holds an operator, as after any other.
#[test]
fn the_mode_is_off_after_a_block_of_operators() {
  let after = drive_str(
    |inp| {
      ast::ConstInputValue::graphqlx_schema(inp)?;
      Ok::<_, GraphqlxErrors<&str>>(inp.state())
    },
    "const { 1 + 2 }",
  )
  .expect("a block of operators");
  assert!(!after.in_const_block());
}

/// A scanner's stop inside a block leaves the lexer in the block. The production writes no state
/// over the stop, so the stop stays one: it is still latched where the production stopped, and a
/// read there is refused.
#[test]
fn a_scanner_stop_inside_a_block_leaves_the_lexer_in_the_block() {
  use smear_lexer::limits::SyntacticLimits;

  // The block's `{` opens the first bracket and each `(` one more, so a ceiling of three refuses
  // the third `(`, inside the block.
  let (stopped, in_block, refused) = drive_str_with_state(
    |inp| {
      let read = ast::ConstInputValue::graphqlx_schema(inp);
      assert!(read.is_err(), "the third `(` is past the ceiling: {read:?}");
      Ok::<_, GraphqlxErrors<&str>>((
        inp.at_scanner_stop(),
        inp.state().in_const_block(),
        inp.next_or_stop().is_err(),
      ))
    },
    "const { ((((1)))) }",
    SyntacticState::new(SyntacticLimits::with_max_nesting_depth(3)),
  )
  .expect("the cell reads on past the error it caught");
  assert!(stopped, "the stop is latched where the production stopped");
  assert!(in_block, "the production wrote no state over the stop");
  assert!(refused, "a read at the latched stop is refused");
}

/// A stop that a read past the staged head meets inside a block stays one, under a fatal emitter
/// and under one that records and goes on. Each text puts an opener right behind a typed form's
/// `<`, which a two-token read looks at, at a ceiling the `<` passes and that opener does not: the
/// block's `{` is the first bracket and the `<` the second.
///
/// After the production returns its error, the witness says a stop is latched, the lexer is still
/// in the block, and once the `<` that was staged is consumed, the next read is refused. A block
/// whose cleanup asked where a stop stands rather than whether one is latched left the block there
/// and dropped the stop.
#[test]
fn a_stop_a_read_past_the_head_meets_inside_a_block_stays_one_under_either_emitter() {
  use smear_lexer::limits::SyntacticLimits;
  use tokora::{ParserContext, cache::DefaultCache, emitter::Verbose};

  type Lx<'inp> = GraphqlxLexer<'inp, str>;
  /// A context whose emitter records each error and goes on.
  type Vx<'inp> = ParserContext<
    'inp,
    Lx<'inp>,
    Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>,
    DefaultCache<'inp, Lx<'inp>>,
    GraphQLx,
  >;

  /// `f` over `src` under the recording emitter, its lexer started in `state`.
  fn recording<'inp, O>(
    f: impl for<'c> FnMut(
      &mut GraphqlxInput<'inp, 'c, str, Vx<'inp>>,
    ) -> Result<O, GraphqlxErrors<&'inp str>>,
    src: &'inp str,
    state: SyntacticState,
  ) -> Result<O, GraphqlxErrors<&'inp str>> {
    Parser::with_parser_and_context::<'inp, Lx<'inp>, O, Vx<'inp>, _, GraphQLx>(
      f,
      ParserContext::of(Verbose::default()),
    )
    .parse_str_with_state(src, state)
  }

  let ceiling = || SyntacticState::new(SyntacticLimits::with_max_nesting_depth(2));
  for text in [
    "const { Box<[T]>(1) }",
    "const { P<[T]> {} }",
    "const { Box<( }",
    "const { Box<{ }",
  ] {
    let fatal = drive_str_with_state(
      |inp| {
        let since = inp.scanner_trip_snapshot();
        let read = ast::ConstInputValue::graphqlx_schema(inp);
        assert!(read.is_err(), "{text}: the opener is past the ceiling");
        let stopped = inp.scanner_stopped_during_attempt(since);
        let in_block = inp.state().in_const_block();
        let staged = inp.next_or_stop().is_ok();
        let refused = inp.next_or_stop().is_err();
        Ok::<_, GraphqlxErrors<&str>>((stopped, in_block, staged, refused))
      },
      text,
      ceiling(),
    )
    .expect("the cell reads on past the error it caught");
    let accepting = recording(
      |inp| {
        let since = inp.scanner_trip_snapshot();
        let read = ast::ConstInputValue::graphqlx_schema(inp);
        assert!(read.is_err(), "{text}: the opener is past the ceiling");
        let stopped = inp.scanner_stopped_during_attempt(since);
        let in_block = inp.state().in_const_block();
        let staged = inp.next_or_stop().is_ok();
        let refused = inp.next_or_stop().is_err();
        Ok::<_, GraphqlxErrors<&str>>((stopped, in_block, staged, refused))
      },
      text,
      ceiling(),
    )
    .expect("the cell reads on past the error it caught");
    for (emitter, (stopped, in_block, staged, refused)) in
      [("fatal", fatal), ("recording", accepting)]
    {
      assert!(
        stopped,
        "{text} under the {emitter} emitter: the stop is latched"
      );
      assert!(
        in_block,
        "{text} under the {emitter} emitter: the production wrote no state over the stop"
      );
      assert!(
        staged,
        "{text} under the {emitter} emitter: the staged `<` is read"
      );
      assert!(
        refused,
        "{text} under the {emitter} emitter: the read after it is refused"
      );
    }
  }
}

#[test]
fn public_value_composition_parsers_and_direct_apis_are_source_generic() {
  fn check_set<S: AsRef<[u8]>>(value: ast::Set<S>) {
    assert_eq!(value.values().len(), 1);
  }
  accept_all!(syntactic::value::set_value, "set!{ 1 }", check_set);

  fn check_map<S: AsRef<[u8]>>(value: ast::Map<S>) {
    assert_eq!(value.entries().len(), 1);
  }
  accept_all!(syntactic::value::map_value, "map!{ key => 1 }", check_map);

  fn check_entry<S: AsRef<[u8]>>(value: ast::MapEntry<S>) {
    assert!(matches!(value.key(), ast::InputValue::Enum(_)));
    assert!(matches!(value.value(), ast::InputValue::Int(_)));
  }
  accept_all!(syntactic::value::map_entry, "key => 1", check_entry);

  fn check_enum<S: AsRef<[u8]>>(value: ast::EnumValue<S>) {
    assert_eq!(value.segments().len(), 2);
  }
  accept_all!(syntactic::value::enum_value, "Thing::Member", check_enum);

  let int: ast::IntValue<&str> =
    drive_str(ast::IntValue::graphqlx, "0x2A").expect("int API witness");
  assert!(matches!(int.source(), LitInt::Hex(_)));
  let _: ast::Type<&str> = drive_str(ast::Type::graphqlx, "Item").expect("type API witness");
  let _: ast::UseDefinition<&str> =
    drive_str(ast::UseDefinition::graphqlx, "use ~::module::*").expect("use API witness");
}

#[cfg(feature = "bytes_1")]
#[test]
fn owned_bytes_source_keeps_refcount_sliced_ast_payloads() {
  let backing = ::bytes_1::Bytes::from_static(b"prefix 0x2A suffix");
  let source = backing.slice(7..11);
  let int: ast::IntValue<::bytes_1::Bytes> =
    drive_owned_bytes(ast::IntValue::graphqlx, &source).expect("owned Bytes int API witness");

  match int.source() {
    LitInt::Hex(payload) => {
      assert_eq!(payload, &source);
      assert_eq!(payload.as_ptr(), source.as_ptr());
    }
    _ => panic!("expected a hexadecimal Bytes payload"),
  }
}

#[test]
fn direct_value_and_collection_errors_report_local_expectations() {
  assert_unexpected(
    |inp| ast::IntValue::graphqlx(inp).map(|_| ()),
    "true",
    Expectation::IntValue,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::IntValue::graphqlx(inp).map(|_| ()),
    "",
    Expectation::IntValue,
    None,
  );
  assert_unexpected(
    |inp| ast::FloatValue::graphqlx(inp).map(|_| ()),
    "1",
    Expectation::FloatValue,
    Some(SyntacticTokenKind::Int),
  );
  assert_unexpected(
    |inp| ast::StringValue::graphqlx(inp).map(|_| ()),
    "1",
    Expectation::StringValue,
    Some(SyntacticTokenKind::Int),
  );
  assert_unexpected(
    |inp| ast::BooleanValue::graphqlx(inp).map(|_| ()),
    "null",
    Expectation::BooleanValue,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::NullValue::graphqlx(inp).map(|_| ()),
    "true",
    Expectation::NullValue,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::EnumValue::graphqlx(inp).map(|_| ()),
    "true",
    Expectation::EnumValue,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_eq!(
    assert_unexpected(
      |inp| ast::VariableValue::graphqlx(inp).map(|_| ()),
      "$",
      Expectation::VariableValue,
      None,
    ),
    SimpleSpan::new(1, 1)
  );

  assert_unexpected(
    |inp| ast::InputValue::graphqlx(inp).map(|_| ()),
    "{ key value }",
    Expectation::Colon,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::InputValue::graphqlx(inp).map(|_| ()),
    "{ key: }",
    Expectation::InputValue,
    Some(SyntacticTokenKind::RBrace),
  );
  assert_unexpected(
    |inp| ast::InputValue::graphqlx(inp).map(|_| ()),
    "map!{ key value }",
    Expectation::FatArrow,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::InputValue::graphqlx(inp).map(|_| ()),
    "map!{ key => }",
    Expectation::InputValue,
    Some(SyntacticTokenKind::RBrace),
  );
  assert_unexpected(
    |inp| ast::InputValue::graphqlx(inp).map(|_| ()),
    "set!{ => }",
    Expectation::InputValue,
    Some(SyntacticTokenKind::FatArrow),
  );

  assert_unexpected(
    |inp| ast::Set::graphqlx(inp).map(|_| ()),
    "set value",
    Expectation::Bang,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::Set::graphqlx(inp).map(|_| ()),
    "set",
    Expectation::Bang,
    None,
  );
  assert_unexpected(
    |inp| ast::Set::graphqlx(inp).map(|_| ()),
    "set! value",
    Expectation::LBrace,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::Set::graphqlx(inp).map(|_| ()),
    "set!",
    Expectation::LBrace,
    None,
  );
  assert_unexpected(
    |inp| ast::ConstSet::graphqlx(inp).map(|_| ()),
    "set value",
    Expectation::Bang,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::ConstSet::graphqlx(inp).map(|_| ()),
    "set",
    Expectation::Bang,
    None,
  );
  assert_unexpected(
    |inp| ast::ConstSet::graphqlx(inp).map(|_| ()),
    "set! value",
    Expectation::LBrace,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::ConstSet::graphqlx(inp).map(|_| ()),
    "set!",
    Expectation::LBrace,
    None,
  );
  assert_unexpected(
    |inp| ast::Map::graphqlx(inp).map(|_| ()),
    "map value",
    Expectation::Bang,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::Map::graphqlx(inp).map(|_| ()),
    "map",
    Expectation::Bang,
    None,
  );
  assert_unexpected(
    |inp| ast::Map::graphqlx(inp).map(|_| ()),
    "map! value",
    Expectation::LBrace,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::Map::graphqlx(inp).map(|_| ()),
    "map!",
    Expectation::LBrace,
    None,
  );
  assert_unexpected(
    |inp| ast::ConstMap::graphqlx(inp).map(|_| ()),
    "map value",
    Expectation::Bang,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::ConstMap::graphqlx(inp).map(|_| ()),
    "map",
    Expectation::Bang,
    None,
  );
  assert_unexpected(
    |inp| ast::ConstMap::graphqlx(inp).map(|_| ()),
    "map! value",
    Expectation::LBrace,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::ConstMap::graphqlx(inp).map(|_| ()),
    "map!",
    Expectation::LBrace,
    None,
  );
}

#[test]
fn graphqlx_types_cover_paths_and_generics() {
  fn check_path_type<S: AsRef<[u8]>>(ty: ast::Type<S>) {
    let path = match ty {
      ast::Type::Path(path) => path,
      _ => panic!("expected path type"),
    };
    assert!(path.required());
    assert!(matches!(path.path().root(), ast::PathRoot::Dependency(_)));
    assert_eq!(path.path().segments().len(), 2);
    let generics = path.type_generics().expect("generic arguments");
    assert_eq!(generics.params().len(), 2);
    assert!(matches!(generics.params()[0], ast::Type::Path(_)));
    assert!(matches!(generics.params()[1], ast::Type::List(_)));
  }
  accept_all!(
    ast::Type::graphqlx,
    "^::Core::Result<String [Value!]>!",
    check_path_type
  );

  fn check_nested<S: AsRef<[u8]>>(ty: ast::Type<S>) {
    let outer = match ty {
      ast::Type::Path(path) => path,
      _ => panic!("expected an outer path type"),
    };
    assert_eq!(
      outer
        .type_generics()
        .expect("generic arguments")
        .params()
        .len(),
      2
    );
  }
  accept_all!(
    ast::Type::graphqlx,
    "Outer<Inner<[Item]> Map<Key, Set<Value>>>",
    check_nested
  );

  reject_all!(ast::Type::graphqlx, "Foo<>");
  reject_all!(ast::Type::graphqlx, "Foo<");
  // A `<` only ever follows a path, as its arguments: no type starts with one.
  reject_all!(ast::Type::graphqlx, "<Item>");
  reject_all!(ast::Type::graphqlx, "<Key => Value>");
}

#[test]
fn use_trees_cover_roots_paths_sources_globs_groups_and_aliases() {
  fn check_group<S: AsRef<[u8]>>(definition: ast::UseDefinition<S>) {
    let tree = definition.tree();
    let ast::UsePrefix::Path(prefix) = tree.prefix() else {
      panic!("expected a path prefix");
    };
    assert!(matches!(prefix.root(), ast::PathRoot::Dependency(_)));
    assert_eq!(prefix.segments().len(), 1);
    let ast::UseTreeKind::Group(trees) = tree.kind() else {
      panic!("expected a group");
    };
    assert_eq!(trees.len(), 3);
    let ast::UsePrefix::Path(first) = trees[0].prefix() else {
      panic!("a group member's prefix is a path");
    };
    assert!(first.root().is_relative());
    assert!("Thing".equivalent(first.segments()[0].source()));
    let ast::UseTreeKind::Simple(Some(alias)) = trees[0].kind() else {
      panic!("expected an alias");
    };
    assert!("Local".equivalent(alias.source()));
    assert!(trees[1].kind().is_glob());
    // A member named `as` is read as a name where a tree starts.
    let ast::UsePrefix::Path(named_as) = trees[2].prefix() else {
      panic!("a group member's prefix is a path");
    };
    assert!("as".equivalent(named_as.segments()[0].source()));
    assert!(matches!(trees[2].kind(), ast::UseTreeKind::Simple(None)));
  }
  accept_all!(
    ast::UseDefinition::graphqlx,
    "use ^::module::{Thing as Local, nested::* as}",
    check_group
  );

  fn check_source<S: AsRef<[u8]>>(definition: ast::UseDefinition<S>) {
    let ast::UsePrefix::Source(prefix) = definition.tree().prefix() else {
      panic!("expected a string source");
    };
    assert!(
      b"\"./media\""
        .as_slice()
        .equivalent(prefix.source().source())
    );
    assert_eq!(prefix.segments().len(), 2);
    let ast::UseTreeKind::Simple(Some(alias)) = definition.tree().kind() else {
      panic!("expected an alias");
    };
    assert!("Img".equivalent(alias.source()));
  }
  accept_all!(
    ast::UseDefinition::graphqlx,
    "use \"./media\"::vision::Image as Img",
    check_source
  );

  fn check_root_glob<S: AsRef<[u8]>>(definition: ast::UseDefinition<S>) {
    assert!(matches!(
      definition.tree().prefix(),
      ast::UsePrefix::Root(ast::PathRoot::Package(_))
    ));
    assert!(definition.tree().kind().is_glob());
    assert_eq!(definition.span(), &SimpleSpan::new(0, 8));
  }
  accept_all!(ast::UseDefinition::graphqlx, "use ~::*", check_root_glob);

  fn check_parent_group<S: AsRef<[u8]>>(tree: ast::UseTree<S>) {
    let ast::UsePrefix::Root(ast::PathRoot::Parent(root)) = tree.prefix() else {
      panic!("expected a parent root");
    };
    assert_eq!(root.count().get(), 2);
    let ast::UseTreeKind::Group(trees) = tree.kind() else {
      panic!("expected a group");
    };
    assert_eq!(trees.len(), 1);
  }
  accept_all!(
    syntactic::use_tree::use_tree,
    "..::..::{A}",
    check_parent_group
  );
}

#[test]
fn inline_modules_hold_type_system_items_and_their_own_description() {
  fn check_module<S: AsRef<[u8]>>(document: ast::TypeSystemDocument<S>) {
    let [ast::TypeSystemItem::Mod(module)] = document.definitions() else {
      panic!("expected one module");
    };
    // The description is the module's own, and the span starts at it.
    assert!(module.description().is_some());
    assert_eq!(module.span(), &SimpleSpan::new(0, 76));
    assert!("media".equivalent(module.name().source()));
    let items = module.items();
    assert_eq!(items.len(), 4);
    assert!(items[0].is_use());
    let ast::TypeSystemItem::Mod(nested) = &items[1] else {
      panic!("expected a nested module");
    };
    // An empty module is a namespace.
    assert!(nested.items().is_empty());
    assert!(nested.description().is_none());
    assert_eq!(nested.span(), &SimpleSpan::new(27, 39));
    assert!(items[2].is_definition());
    assert!(items[3].is_extension());
  }
  accept_all!(
    ast::TypeSystemDocument::graphqlx,
    "\"doc\" mod media { use a::b mod empty {} type T { f: Int } extend type T @d }",
    check_module
  );

  // A mixed document holds a module beside a type and a shorthand query.
  fn check_mixed<S: AsRef<[u8]>>(document: ast::Document<S>) {
    let definitions = document.definitions();
    assert_eq!(definitions.len(), 3);
    let ast::DocumentItem::Mod(module) = &definitions[0] else {
      panic!("expected a module first");
    };
    assert_eq!(module.span(), &SimpleSpan::new(0, 33));
    assert!(definitions[1].is_definition());
    assert!(definitions[2].is_definition());
  }
  accept_all!(
    ast::Document::graphqlx,
    "mod geo { type Point { x: Int } }\ntype Query { origin: geo::Point }\n{ origin { x } }",
    check_mixed
  );

  fn check_standalone<S: AsRef<[u8]>>(module: ast::ModDefinition<S>) {
    assert!("x".equivalent(module.name().source()));
    assert!(module.items().is_empty());
  }
  accept_all!(ast::ModDefinition::graphqlx, "mod x {}", check_standalone);
}

#[test]
fn a_module_is_refused_where_no_module_stands_and_without_its_parts() {
  // The executable root does not recognise `mod`: it is an unexpected head there.
  assert_unexpected(
    |inp| ast::ExecutableDocument::graphqlx(inp).map(|_| ()),
    "mod m {}",
    Expectation::Production("a use item or an executable definition"),
    Some(SyntacticTokenKind::Identifier),
  );
  // A module's body holds type-system items only.
  for src in ["mod m { query Q { f } }", "mod m { fragment F on T { f } }"] {
    assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::Production("a use item, a module, a type-system definition or an extension"),
      Some(SyntacticTokenKind::Identifier),
    );
  }
  assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod {}",
    Expectation::Name,
    Some(SyntacticTokenKind::LBrace),
  );
  // The `{` is confirmed before the body is entered, so its absence is the brace delimiter's own
  // report, at the token standing where the `{` belongs.
  let at = assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod m type T { f: Int }",
    Expectation::LBrace,
    Some(SyntacticTokenKind::Identifier),
  );
  assert_eq!(at, SimpleSpan::new(6, 10));
  assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod m",
    Expectation::LBrace,
    None,
  );
  let unclosed = drive_str(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "mod m { type T { f: Int }",
  )
  .expect_err("an unclosed body should fail")
  .into_iter()
  .next()
  .expect("an unclosed body should emit an error");
  assert!(matches!(
    unclosed.into_data(),
    ErrorData::Unclosed(Unclosed::Object)
  ));
  // A description before `mod` is the module's own at the mixed root too.
  fn check_described<S: AsRef<[u8]>>(document: ast::Document<S>) {
    let [ast::DocumentItem::Mod(module)] = document.definitions() else {
      panic!("expected one module");
    };
    assert!(module.description().is_some());
    assert_eq!(module.span(), &SimpleSpan::new(0, 14));
  }
  accept_all!(ast::Document::graphqlx, "\"doc\" mod m {}", check_described);
}

#[test]
fn a_schema_definition_is_refused_where_its_brace_belongs() {
  // The `{` is confirmed before the root operations are entered, so a missing one is refused as an
  // expected `{`, at the token standing in its place…
  for (src, at) in [
    ("schema query: Query", SimpleSpan::new(7, 12)),
    ("schema @d query: Query", SimpleSpan::new(10, 15)),
  ] {
    let span = assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::LBrace,
      Some(SyntacticTokenKind::Identifier),
    );
    assert_eq!(span, at, "{src:?}");
  }
  // …or where the source ends.
  for src in ["schema", "schema @d"] {
    assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::LBrace,
      None,
    );
  }
}

#[test]
fn scalars_enums_unions_and_input_objects_implement_interfaces() {
  // `implements` follows the name and generics and precedes the directives, on all four kinds.
  fn check_scalar<S: AsRef<[u8]>>(scalar: ast::ScalarTypeDefinition<S>) {
    let implements = scalar.implements().expect("the scalar's clause");
    assert_eq!(implements.interfaces().len(), 2);
    assert_eq!(implements.span(), &SimpleSpan::new(9, 29));
    assert!(scalar.directives().is_some());
    assert_eq!(scalar.span(), &SimpleSpan::new(0, 32));
  }
  accept_all!(
    ast::ScalarTypeDefinition::graphqlx,
    "scalar S implements I & ns::J @d",
    check_scalar
  );

  fn check_enum<S: AsRef<[u8]>>(definition: ast::EnumTypeDefinition<S>) {
    assert!(definition.implements().is_some());
    assert!(definition.directives().is_none());
    assert!(definition.enum_values_definition().is_some());
  }
  accept_all!(
    ast::EnumTypeDefinition::graphqlx,
    "enum E<T> implements I { A }",
    check_enum
  );

  fn check_union<S: AsRef<[u8]>>(definition: ast::UnionTypeDefinition<S>) {
    assert!(definition.implements().is_some());
    assert!(definition.member_types().is_some());
  }
  accept_all!(
    ast::UnionTypeDefinition::graphqlx,
    "union U implements I = A | B",
    check_union
  );

  fn check_input<S: AsRef<[u8]>>(definition: ast::InputObjectTypeDefinition<S>) {
    assert!(definition.implements().is_some());
    let fields = definition.fields_definition().expect("the input's fields");
    assert!(fields.where_clause().is_some());
  }
  accept_all!(
    ast::InputObjectTypeDefinition::graphqlx,
    "input In<T> implements I where T: B { a: Int }",
    check_input
  );

  // An extension adds at least one thing, and an `implements` clause counts.
  fn check_bare_scalar_extension<S: AsRef<[u8]>>(extension: ast::ScalarTypeExtension<S>) {
    assert!(extension.data().is_implements());
    assert!(extension.directives().is_none());
    assert_eq!(extension.span(), &SimpleSpan::new(0, 28));
  }
  accept_all!(
    ast::ScalarTypeExtension::graphqlx,
    "extend scalar S implements I",
    check_bare_scalar_extension
  );

  fn check_scalar_extension<S: AsRef<[u8]>>(extension: ast::ScalarTypeExtension<S>) {
    assert!(extension.data().is_directives());
    assert!(extension.implements().is_some());
    assert_eq!(extension.span(), &SimpleSpan::new(0, 31));
  }
  accept_all!(
    ast::ScalarTypeExtension::graphqlx,
    "extend scalar S implements I @d",
    check_scalar_extension
  );

  fn check_union_extension<S: AsRef<[u8]>>(extension: ast::UnionTypeExtension<S>) {
    assert!(extension.data().is_implements());
    assert!(extension.member_types().is_none());
    assert_eq!(extension.span(), &SimpleSpan::new(0, 27));
  }
  accept_all!(
    ast::UnionTypeExtension::graphqlx,
    "extend union U implements I",
    check_union_extension
  );

  fn check_enum_extension<S: AsRef<[u8]>>(extension: ast::EnumTypeExtension<S>) {
    assert!(extension.data().is_values());
    assert!(extension.implements().is_some());
    assert!(extension.directives().is_some());
  }
  accept_all!(
    ast::EnumTypeExtension::graphqlx,
    "extend enum E implements I @d { A }",
    check_enum_extension
  );

  fn check_input_extension<S: AsRef<[u8]>>(extension: ast::InputObjectTypeExtension<S>) {
    assert!(extension.data().is_fields());
    assert!(extension.implements().is_some());
    assert!(extension.directives().is_none());
  }
  accept_all!(
    ast::InputObjectTypeExtension::graphqlx,
    "extend input In implements I { a: Int }",
    check_input_extension
  );

  // After the directives, `implements` is no longer the definition's: the scalar ends there and
  // the clause is an entry head of nothing.
  assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "scalar S @d implements I",
    Expectation::Production("a use item, a module, a definition or an extension"),
    Some(SyntacticTokenKind::Identifier),
  );
}

#[test]
fn a_scalar_ends_on_its_where_clause_and_the_next_entry_is_its_own() {
  // The clause has no terminator and forces nothing after the scalar, so a `use` item rooted at a
  // dependency must start a new entry rather than continue the clause.
  fn check_regression<S: AsRef<[u8]>>(document: ast::TypeSystemDocument<S>) {
    let definitions = document.definitions();
    assert_eq!(definitions.len(), 2);
    let ast::TypeSystemItem::Definition(described) = &definitions[0] else {
      panic!("expected the scalar first");
    };
    let ast::TypeSystemDefinition::Type(ast::TypeDefinition::Scalar(scalar)) = described.node()
    else {
      panic!("expected a scalar type definition");
    };
    let clause = scalar.where_clause().expect("the scalar's clause");
    assert_eq!(clause.predicates().len(), 1);
    assert_eq!(scalar.span(), &SimpleSpan::new(0, 25));
    assert!(definitions[1].is_use());
  }
  accept_all!(
    ast::TypeSystemDocument::graphqlx,
    "scalar S<A> where A: Node\nuse ^::dep::X",
    check_regression
  );

  // The control: a second predicate whose bounded parameter is named `use` continues the clause,
  // because a name followed by `:` opens a predicate whatever it spells.
  fn check_control<S: AsRef<[u8]>>(scalar: ast::ScalarTypeDefinition<S>) {
    let clause = scalar.where_clause().expect("the scalar's clause");
    assert_eq!(clause.predicates().len(), 2);
    assert!(scalar.implements().is_none());
  }
  accept_all!(
    ast::ScalarTypeDefinition::graphqlx,
    "scalar S<A, use> where A: Node use: Node",
    check_control
  );

  // All three clauses together, in their one order.
  fn check_all<S: AsRef<[u8]>>(scalar: ast::ScalarTypeDefinition<S>) {
    assert!(scalar.implements().is_some());
    assert!(scalar.directives().is_some());
    assert!(scalar.where_clause().is_some());
  }
  accept_all!(
    ast::ScalarTypeDefinition::graphqlx,
    "scalar Id<T> implements Node @d where T: Key",
    check_all
  );

  // A scalar extension takes no `where`: it ends at its directives, and the clause is an entry
  // head of nothing.
  assert_unexpected(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "extend scalar S @d where T: I",
    Expectation::Production("a use item, a module, a definition or an extension"),
    Some(SyntacticTokenKind::Identifier),
  );
}

#[test]
fn a_path_missing_its_head_or_a_segment_is_refused_by_what_it_takes() {
  // Every position that takes a path refuses a missing first name as a missing path, at the token
  // standing in its place, whether the path has a root or not: an interface after `implements` or
  // `&`, each type a `where` predicate names, a type condition, a root operation type, an
  // extension's name, and a rooted spread, type or enum value.
  for (src, found) in [
    ("scalar S implements 5", Some(SyntacticTokenKind::Int)),
    (
      "union U implements I & = A",
      Some(SyntacticTokenKind::Equal),
    ),
    (
      "enum E implements ^:: { A }",
      Some(SyntacticTokenKind::LBrace),
    ),
    ("scalar S implements", None),
    ("scalar S where 5", Some(SyntacticTokenKind::Int)),
    ("scalar S<A> where A: 5", Some(SyntacticTokenKind::Int)),
    ("scalar S<A> where A: B & 5", Some(SyntacticTokenKind::Int)),
    ("fragment F on 5 { f }", Some(SyntacticTokenKind::Int)),
    ("{ ... on 5 { f } }", Some(SyntacticTokenKind::Int)),
    ("schema { query: 5 }", Some(SyntacticTokenKind::Int)),
    ("extend type 5 @d", Some(SyntacticTokenKind::Int)),
    ("{ ...^:: }", Some(SyntacticTokenKind::RBrace)),
    ("type T { f: ^::5 }", Some(SyntacticTokenKind::Int)),
    ("{ f(a: ^::5) }", Some(SyntacticTokenKind::Int)),
  ] {
    assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::Path,
      found,
    );
  }

  // A union member is a type, so a missing one is refused as a missing type.
  for src in ["union U = 5", "union U = A | 5"] {
    assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::Type,
      Some(SyntacticTokenKind::Int),
    );
  }

  // And a `::` with no name after it is refused as a missing name, in every kind of path.
  for (src, found) in [
    ("union U = A::", None),
    (
      "type T implements a::5 { f: Int }",
      Some(SyntacticTokenKind::Int),
    ),
    ("type T { f: a::5 }", Some(SyntacticTokenKind::Int)),
    ("{ f(a: A::5) }", Some(SyntacticTokenKind::Int)),
    ("type T @a::5 { f: Int }", Some(SyntacticTokenKind::Int)),
    ("{ ...a::5 }", Some(SyntacticTokenKind::Int)),
    ("scalar S<A> where A: b::5", Some(SyntacticTokenKind::Int)),
    ("scalar S implements ^::a::5", Some(SyntacticTokenKind::Int)),
  ] {
    assert_unexpected(
      |inp| ast::Document::graphqlx(inp).map(|_| ()),
      src,
      Expectation::Name,
      found,
    );
  }
}

#[test]
fn failures_keep_typed_expectations_and_unclosed_kinds() {
  let error = drive_str(|inp| ast::Type::graphqlx(inp).map(|_| ()), "42")
    .expect_err("an integer cannot begin a GraphQLx type")
    .into_iter()
    .next()
    .expect("invalid type should emit an error");
  assert!(matches!(
    error.into_data(),
    ErrorData::UnexpectedToken(unexpected)
      if unexpected.expected() == &Expectation::Type
        && unexpected.found() == Some(&SyntacticTokenKind::Int)
  ));

  let list_error = drive_str(|inp| ast::InputValue::graphqlx(inp).map(|_| ()), "[1")
    .expect_err("unterminated list should fail")
    .into_iter()
    .next()
    .expect("unterminated list should emit an error");
  assert!(matches!(
    list_error.into_data(),
    ErrorData::Unclosed(Unclosed::List)
  ));

  let angle_error = drive_str(|inp| ast::Type::graphqlx(inp).map(|_| ()), "Box<Item")
    .expect_err("an unterminated type-argument list should fail")
    .into_iter()
    .next()
    .expect("an unterminated type-argument list should emit an error");
  assert!(matches!(
    angle_error.into_data(),
    ErrorData::Unclosed(Unclosed::Angle)
  ));

  reject_all!(ast::UseDefinition::graphqlx, "use");
  reject_all!(ast::UseDefinition::graphqlx, "use a::{}");
  reject_all!(ast::UseDefinition::graphqlx, "use a::{*}");
  reject_all!(ast::UseDefinition::graphqlx, "use a as");
  reject_all!(ast::UseDefinition::graphqlx, "use a::");
  reject_all!(ast::UseDefinition::graphqlx, "use ::a");
  reject_all!(ast::UseDefinition::graphqlx, "use ~::");
  reject_all!(ast::UseDefinition::graphqlx, "use \"\"\"module\"\"\"");
  reject_all!(ast::UseDefinition::graphqlx, "use a::{\"m\"}");

  // Each refusal names what the grammar takes at its position.
  assert_unexpected(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "use 5",
    Expectation::UseTree,
    Some(SyntacticTokenKind::Int),
  );
  assert_unexpected(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "use a::5",
    Expectation::NameGlobOrGroup,
    Some(SyntacticTokenKind::Int),
  );
  assert_unexpected(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "use a::{~::b}",
    Expectation::Name,
    Some(SyntacticTokenKind::Tilde),
  );
  assert_unexpected(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "use a as 5",
    Expectation::Name,
    Some(SyntacticTokenKind::Int),
  );
  assert_unexpected(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "import a",
    Expectation::Use,
    Some(SyntacticTokenKind::Identifier),
  );

  let group_brace_error = drive_str(
    |inp| ast::UseDefinition::graphqlx(inp).map(|_| ()),
    "use a::{Thing",
  )
  .expect_err("an unterminated group should fail")
  .into_iter()
  .next()
  .expect("an unterminated group should emit an error");
  assert!(matches!(
    group_brace_error.into_data(),
    ErrorData::Unclosed(Unclosed::Object)
  ));
}

/// A radix prefix with no digit before a delimiter is refused as the lexer refuses it: an
/// incomplete number, at the prefix's span. The lexer's batch for it used to be empty, which the
/// conversion can only report as its untyped note at `0..0`.
#[test]
fn a_bare_radix_prefix_in_an_argument_is_an_incomplete_number() {
  use smear_lexer::SyntaxErrorKind;
  use tokora::diagnostic::Diagnose as _;

  let error = drive_str(
    |inp| ast::Document::graphqlx(inp).map(|_| ()),
    "{ a(x: 0x) }",
  )
  .expect_err("a radix prefix with no digit is not a value")
  .into_iter()
  .next()
  .expect("the refused parse reports an error");
  assert_eq!(error.code().as_str(), "smear::syntax::incomplete-number");
  assert_eq!(error.kind(), SyntaxErrorKind::IncompleteNumber);
  assert_eq!(error.span(), SimpleSpan::new(7, 9));
  assert!(
    matches!(
      error.data(),
      ErrorData::Lexical(SyntaxErrorKind::IncompleteNumber)
    ),
    "{:?}",
    error.data()
  );
}

#[test]
fn complete_document_accepts_every_graphqlx_fixture_over_all_borrowed_sources() {
  const FIXTURES: &[&str] = &[
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0001_use_group.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0002_use_glob.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0003_use_with_alias.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0004_generics_simple.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0005_generics_multiple_params.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0006_where_clause_simple.graphqlx"),
    include_str!(
      "../../tests/fixtures/parser/graphqlx/ok/0007_where_clause_multiple_bounds.graphqlx"
    ),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0008_map_value_simple.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0009_map_value_nested.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0010_generics_with_default.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0011_interface_with_generics.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0012_path_type.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0013_complex_use.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0014_generics_nested.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0015_extend_with_generics.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0016_operation_with_generics.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0017_union_with_path_types.graphqlx"),
    include_str!(
      "../../tests/fixtures/parser/graphqlx/ok/0018_union_with_path_types_and_generics.graphqlx"
    ),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0019_input_with_map_default.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0020_where_multiple_predicates.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0021_fat_arrow_in_map.graphqlx"),
    include_str!("../../tests/fixtures/parser/graphqlx/ok/0022_complex_fragments.graphqlx"),
  ];

  fn check_document<S: AsRef<[u8]>>(document: ast::Document<S>) {
    assert!(!document.definitions().is_empty());
  }

  for source in FIXTURES {
    check_document(
      drive_str(ast::Document::graphqlx, source).expect("str accepts complete GraphQLx fixture"),
    );
    check_document(
      drive_slice(ast::Document::graphqlx, source.as_bytes())
        .expect("slice accepts complete GraphQLx fixture"),
    );
    #[cfg(feature = "bytes_1")]
    {
      let owned = ::bytes_1::Bytes::from_static(source.as_bytes());
      check_document(
        drive_bytes_as_slice(ast::Document::graphqlx, &owned)
          .expect("Bytes slice accepts complete GraphQLx fixture"),
      );
    }
  }
}

#[test]
fn complete_document_preserves_mixed_entries_and_definition_descriptions() {
  let document = drive_str(
    ast::Document::graphqlx,
    "use \"./types\"::{User}\n\"a documented type\" type User<T> where T: Node { id: ID }\nquery GetUser { user { id } }\nextend type User<String> { displayName: String }",
  )
  .expect("mixed GraphQLx document");

  assert_eq!(document.definitions().len(), 4);
  assert!(document.definitions()[0].is_use());
  assert!(document.definitions()[3].is_extension());

  let ast::DocumentItem::Definition(type_definition) = &document.definitions()[1] else {
    panic!("expected a described type-system definition");
  };
  assert!(type_definition.description().is_some());
  assert!(matches!(
    type_definition.node(),
    ast::Definition::TypeSystem(ast::TypeSystemDefinition::Type(_))
  ));

  let ast::DocumentItem::Definition(executable_definition) = &document.definitions()[2] else {
    panic!("expected an executable definition");
  };
  assert!(executable_definition.description().is_none());
  assert!(matches!(
    executable_definition.node(),
    ast::Definition::Executable(ast::ExecutableDefinition::Operation(_))
  ));
}

#[cfg(feature = "bytes_1")]
#[test]
fn complete_document_direct_api_preserves_owned_bytes() {
  let source = ::bytes_1::Bytes::from_static(
    b"use \"./types\"::{User}\ntype User { id: ID }\nquery Users { users { id } }",
  );
  let document: ast::Document<::bytes_1::Bytes> =
    drive_owned_bytes(ast::Document::graphqlx, &source).expect("owned Bytes document");
  assert_eq!(document.definitions().len(), 3);
}

#[test]
fn complete_document_rejects_descriptions_before_use_items_and_extensions() {
  assert_unexpected(
    |inp| ast::DocumentItem::graphqlx(inp).map(|_| ()),
    "\"description\" use \"./types\"::{User}",
    Expectation::Production("a definition or a module after a description"),
    Some(SyntacticTokenKind::Identifier),
  );
  assert_unexpected(
    |inp| ast::DocumentItem::graphqlx(inp).map(|_| ()),
    "\"description\" extend type User { id: ID }",
    Expectation::Production("a definition or a module after a description"),
    Some(SyntacticTokenKind::Identifier),
  );
}

/// The bound on what the probes on valid input lex again, counted by the offset of each token: over
/// long trivia at every site a probe reads past the cache from, no token is lexed more than twice,
/// a member whose `:` or `=>` stands behind its name or its string lexes nothing again, and every
/// other probe lexes again no more than the trivia it reads past the cache and the tokens that are
/// no trivia it asks of: at most four in a run, where the probes at the run's heads share one
/// frontier, so a head behind another's read reads nothing again; the one an item's end or a `use`
/// path asks of; and behind a `where` clause's predicate the head's token behind it, and behind an
/// item's keyword with a `<` behind it the arguments and the token behind them, in one look-ahead.
/// A run of heads longer than the look-ahead's cap is read whole by the probe at its first head,
/// since no cap cuts an item's head's read short of the decisions it is made for, and every probe
/// behind reads the frontier. See `nothing_a_block_holds_is_lexed_twice_in_either_layer` for where
/// the bound is stated, and al8n/tokora#401 for what would let it go.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn the_probes_lex_each_token_at_most_twice() {
  use super::lossless::{parse_document, recover::relex};

  const GAP: usize = 40;
  let gap = " ".repeat(GAP);
  // A run of 260 values named like an item's keyword, four blanks apart, longer than the
  // look-ahead's cap: the probe at the first reads every blank and value behind it and the `]`,
  // once, and no probe reads any of them again.
  const VALUES: usize = 260;
  let values: std::vec::Vec<&str> = (0..VALUES).map(|_| "type").collect();
  let long_run = format!("const C: T = [{}]", values.join("    "));
  let cases: [(&str, String, usize); 16] = [
    // A run: a list's member named like an item's keyword, the next member behind the gap.
    ("run", format!("const C: T = [type{gap}scalar]"), GAP + 4),
    // A run of type arguments.
    (
      "type arguments",
      format!("type A = Box<type{gap}::T>"),
      GAP + 4,
    ),
    // Members, whose `:` or `=>` stands behind the gap.
    ("object field", format!("const C: T = {{type{gap}: 1}}"), 0),
    (
      "map key",
      format!("const C: T = map!{{type::K{gap}=> 1}}"),
      0,
    ),
    ("argument", format!("scalar S @d(type{gap}: 1)"), 0),
    (
      "argument definition",
      format!("directive @d(type{gap}: Int) on FIELD"),
      0,
    ),
    (
      "described argument definition",
      format!("directive @d(\"doc\" type{gap}: Int) on FIELD"),
      0,
    ),
    // The item end's `=` probe, the gap between two items.
    ("item end", format!("enum E {{ A }}{gap}scalar S"), GAP + 1),
    // The `where` clause's window, the gap behind a predicate's name.
    (
      "where",
      format!("type A<T, U> = T where T: B U{gap}: C"),
      GAP + 1,
    ),
    // A `use` path's window, the gap behind its `::`.
    ("use", format!("use a::{gap}b"), GAP + 1),
    // A `where` clause's second predicate, whose type takes arguments: the look-ahead reads its
    // name and the `<` behind it, and the predicate is read committed, so the gap behind the
    // arguments is lexed once.
    (
      "where arguments",
      format!("type A<T> = T where T: B T<U>{gap}: C"),
      4,
    ),
    // Two adjacent members of a run named like an item's keyword, the gap behind the second. The
    // probe at the first reads across the gap, and the probe at the second reads what the first
    // read, through the run's frontier.
    (
      "adjacent run",
      format!("const C: T = [type type{gap}X]"),
      GAP + 4,
    ),
    // A run of strings, each a description an item may stand behind: one probe reads the three
    // behind the first across their gaps, and every probe behind it reads the frontier.
    (
      "strings",
      format!("const C: T = [\"a\"{gap}\"b\"{gap}\"c\"{gap}\"d\"]"),
      3 * GAP + 4,
    ),
    // A map's key that is a string, whose `=>` stands behind the gap: read by the speculation
    // that keeps what it read.
    (
      "string key",
      format!("const C: T = map!{{\"k\"{gap}=> 1}}"),
      0,
    ),
    // A fragment with type parameters behind a `where` clause, the gap between its keyword and its
    // `<`. One look-ahead reads the keyword, the arguments and the name behind them, and the
    // fragment reads them once more.
    (
      "where fragment",
      format!("type A<T> = T where T: B fragment{gap}<U> F on Q {{ f }}"),
      GAP + 5,
    ),
    ("long run", long_run, (VALUES - 1) * 5 + 1),
  ];
  for (site, text, bound) in cases {
    let _ = relex::take();
    let tree = parse_document(&text);
    let read = relex::take();
    assert!(
      tree.diagnostics().is_empty(),
      "{site}: a valid text: {:?}",
      tree.diagnostics()
    );
    let mut again = 0usize;
    for token in tree
      .syntax()
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
    {
      let range = token.text_range();
      let (start, end) = (usize::from(range.start()), usize::from(range.end()));
      let times = read
        .iter()
        .filter(|(_, from, to)| *from <= start && end <= *to)
        .count();
      assert!(
        times <= 1,
        "{site}: the token at {start}..{end} is lexed {} times: {read:?}",
        times + 1
      );
      again += times;
    }
    assert!(
      again <= bound,
      "{site}: {again} tokens lexed again, past the bound {bound}: {read:?}"
    );
  }
}

/// A map's key whose entry, nested inside the key, has no `=>` costs the parse work linear in the
/// depth. Each level is `map!{ type(…) => 1 }` around an innermost `map!{ 1 2 }`, whose entry has
/// no `=>`: a speculation that read a key's whole value would give it back at the key around the
/// error and read it again behind every key around that, twice the work per level. Read from depth
/// 1 to 16, the least produce-event budget under which the parse reads as it reads with none grows
/// by no more at any level than twice its first step, and stays under four events a lexeme.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn a_nested_keys_missing_arrow_costs_work_linear_in_the_depth() {
  use smear_lexer::limits::LosslessLimits;

  use super::lossless::parse_document_with_limits;

  // Two brackets a level, past the default nesting ceiling at depth 12.
  const NESTING: usize = 64;
  let mut least: Vec<usize> = Vec::new();
  for depth in 1..=16usize {
    let mut value = String::from("map!{ 1 2 }");
    for _ in 0..depth {
      value = format!("map!{{ type({value}) => 1 }}");
    }
    let text = format!("const C: T = {value}");
    let limits = LosslessLimits::with_max_nesting_depth(NESTING);
    let unbounded = parse_document_with_limits(&text, limits);
    assert!(
      !unbounded.diagnostics().is_empty(),
      "depth {depth}: the missing `=>` is reported"
    );
    let lexemes = unbounded
      .syntax()
      .descendants_with_tokens()
      .filter(|element| element.as_token().is_some())
      .count();
    let reads = |max: usize| {
      parse_document_with_limits(&text, limits.with_max_produce_events(max)).diagnostics()
        == unbounded.diagnostics()
    };
    let (mut refused, mut read) = (0usize, 4 * lexemes + 64);
    assert!(
      reads(read),
      "depth {depth}: reads under four events a lexeme"
    );
    while read - refused > 1 {
      let mid = refused + (read - refused) / 2;
      if reads(mid) {
        read = mid;
      } else {
        refused = mid;
      }
    }
    least.push(read);
  }
  let first = least[1].saturating_sub(least[0]);
  assert!(first > 0, "a level costs work: {least:?}");
  for (level, pair) in least.windows(2).enumerate() {
    assert!(
      pair[1] > pair[0] && pair[1] - pair[0] <= 2 * first,
      "depth {}: a level costs {} events against {first} at the first: {least:?}",
      level + 2,
      pair[1].saturating_sub(pair[0])
    );
  }
}

/// A bound on malformed input: a shorthand query behind `depth` lists left open in front of its `{`
/// is asked once in all, at every depth. The innermost list asks whether the `}` that balances it
/// is there; each list enclosing it reuses that decision, made at the same offset, instead of
/// reading the query ahead again. The query's last name is read once, not once per open list; past
/// the cap, no probe reads more than the cap allows.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn nested_open_lists_ask_a_shorthand_query_once_in_total() {
  use super::{
    kinds::SyntaxKind as K,
    lossless::{
      parse_document,
      recover::{LOOK_AHEAD_CAP, relex},
    },
  };

  for depth in 1..=8usize {
    let text = format!("type A = {}T {{ a b c d longName }}", "[".repeat(depth));
    let _ = relex::take();
    let _ = parse_document(&text);
    let read = relex::take();
    let at = text.find("longName").expect("the query's last name");
    let times = read
      .iter()
      .filter(|(site, from, to)| {
        *site == "shorthand" && *from <= at && at + "longName".len() <= *to
      })
      .count();
    assert_eq!(times, 1, "{depth} open lists: {read:?}");
  }

  let names: std::vec::Vec<String> = (0..300).map(|index| format!("f{index}")).collect();
  for depth in [1usize, 4, 8] {
    let text = format!("type A = {}T {{ {} }}", "[".repeat(depth), names.join(" "));
    let _ = relex::take();
    let tree = parse_document(&text);
    let read = relex::take();
    let significant: std::vec::Vec<(usize, usize)> = tree
      .syntax()
      .descendants_with_tokens()
      .filter_map(|element| element.into_token())
      .filter(|token| {
        !matches!(
          token.kind(),
          K::Space | K::Tab | K::Newline | K::Comma | K::Comment | K::Bom
        )
      })
      .map(|token| {
        let range = token.text_range();
        (usize::from(range.start()), usize::from(range.end()))
      })
      .collect();
    let mut total = 0usize;
    for (_, from, to) in read.iter().filter(|(site, ..)| *site == "shorthand") {
      let tokens = significant
        .iter()
        .filter(|(start, end)| *from <= *start && *end <= *to)
        .count();
      assert!(
        tokens <= LOOK_AHEAD_CAP + 1,
        "{depth} open lists: a probe read {tokens} tokens"
      );
      total += tokens;
    }
    assert!(
      total <= depth * (LOOK_AHEAD_CAP + 1),
      "{depth} open lists read {total} tokens again"
    );
  }
}

/// A bound on valid input: a loop's frontier is searched from where its last head stood, so a list
/// of `n` names an item's head may stand at costs lookups linear in `n`, not `n log n`. Each
/// doubling of the list at most doubles the comparisons the lookups make, and no list costs more
/// than a fixed number a head.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn a_frontier_is_searched_from_the_last_head_so_a_list_costs_linear_lookups() {
  use super::lossless::{parse_document, recover::compares};

  let mut costs: std::vec::Vec<(usize, usize)> = std::vec::Vec::new();
  for names in [256usize, 512, 1024, 2048] {
    let values: std::vec::Vec<&str> = (0..names).map(|_| "type").collect();
    let text = format!("const C: T = [{}]", values.join(" "));
    let _ = compares::take();
    let tree = parse_document(&text);
    let compared = compares::take();
    assert!(
      tree.diagnostics().is_empty(),
      "{names} names: a valid text: {:?}",
      tree.diagnostics()
    );
    assert!(
      compared <= 10 * names,
      "{names} names: {compared} comparisons, more than ten a head"
    );
    costs.push((names, compared));
  }
  for pair in costs.windows(2) {
    assert!(
      pair[1].1 <= 2 * pair[0].1 + 32,
      "doubling {} names to {} more than doubled the comparisons: {costs:?}",
      pair[0].0,
      pair[1].0
    );
  }
}

/// A constant that misses its `:` in front of an item decides once where the item starts, and
/// leaves it to the document. `const C` and `scalar scalar` three times: the head of the first
/// scalar is read by the one probe, which reads the six tokens behind it past the peek window once,
/// and no other probe reads any of them, so each token is lexed once by a probe and once by the
/// parse.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn a_constant_missing_its_colon_in_front_of_an_item_probes_the_items_once() {
  use super::lossless::{parse_document, recover::relex};

  let text = format!("const C {}", "scalar scalar ".repeat(3));
  let _ = relex::take();
  let tree = parse_document(&text);
  let read = relex::take();
  assert!(
    !tree.diagnostics().is_empty(),
    "the missing `:` is reported"
  );
  let last = text.rfind("scalar").expect("the last name");
  let times = read
    .iter()
    .filter(|(_, from, to)| *from <= last && last + "scalar".len() <= *to)
    .count();
  assert!(times <= 1, "the last token is read {times} times: {read:?}");
}

/// A constant that misses its `:` decides where an item starts from the head's own tokens, and
/// chains no look-ahead behind them: its frontier is discarded after the one decision, so a run of
/// such constants must not rescan the suffix once each. `const const` forty times and a long
/// comment behind them: each token behind, the comment among them, is lexed by at most one probe
/// and by the parse.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn consecutive_constants_missing_their_colons_lex_the_suffix_at_most_twice() {
  use super::lossless::{parse_document, recover::relex};

  let comment = format!("# {}", "x".repeat(200));
  let text = format!("{}{comment}", "const const ".repeat(40));
  let _ = relex::take();
  let tree = parse_document(&text);
  let read = relex::take();
  assert!(
    !tree.diagnostics().is_empty(),
    "the missing `:` is reported"
  );
  for (what, at, len) in [
    (
      "the last `const`",
      text.rfind("const").expect("the last keyword"),
      "const".len(),
    ),
    (
      "the comment",
      text.rfind('#').expect("the comment"),
      comment.len(),
    ),
  ] {
    let times = read
      .iter()
      .filter(|(_, from, to)| *from <= at && at + len <= *to)
      .count();
    assert!(
      times <= 2,
      "{what} is lexed {times} times: {} reads",
      read.len()
    );
  }
}

/// Nested list types left unclosed unwind at the one head of the item behind them, and each asks
/// whether it ends there. The decision is read once and shared, so the comment behind the `scalar
/// scalar` run is read no more times behind eight lists than behind one.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn nested_unclosed_list_types_decide_where_the_item_starts_once() {
  use super::lossless::{parse_document, recover::relex};

  let comment = format!("# {}", "x".repeat(200));
  let mut reads: std::vec::Vec<(usize, usize)> = std::vec::Vec::new();
  for depth in [1usize, 2, 4, 8] {
    let text = format!(
      "type A = {}T {}{comment}",
      "[".repeat(depth),
      "scalar scalar ".repeat(3)
    );
    let _ = relex::take();
    let tree = parse_document(&text);
    let read = relex::take();
    assert!(
      !tree.diagnostics().is_empty(),
      "{depth} open lists: the missing `]` is reported"
    );
    let at = text.rfind('#').expect("the comment");
    let times = read
      .iter()
      .filter(|(_, from, to)| *from <= at && at + comment.len() <= *to)
      .count();
    reads.push((depth, times));
  }
  let first = reads[0].1;
  for (depth, times) in &reads {
    assert!(
      *times <= first,
      "{depth} open lists read the comment {times} times, one list {first}: {reads:?}"
    );
  }
}

/// Each valid entry of the GraphQLx corpus, `smear/tests/corpusx`, as `(name, text)`, in name
/// order.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
fn valid_corpus() -> Vec<(String, String)> {
  use std::{fs, path::PathBuf};

  let dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../smear/tests/corpusx");
  let mut entries: Vec<(String, String)> = fs::read_dir(&dir)
    .unwrap_or_else(|error| panic!("the corpus at {} is unreadable: {error}", dir.display()))
    .map(|entry| entry.expect("a corpus directory entry").path())
    .filter_map(|path| {
      let name = path.file_name()?.to_string_lossy().into_owned();
      (name.starts_with("valid_") && name.ends_with(".graphqlx")).then_some((name, path))
    })
    .map(|(name, path)| {
      let text = fs::read_to_string(&path).unwrap_or_else(|error| panic!("{name}: {error}"));
      (name, text)
    })
    .collect();
  entries.sort();
  entries
}

/// What each layer spends past the lexemes `text` holds, read through the mixed root: the
/// lossless layer's least produce-event budget under which the text parses clean, less every
/// lexeme its tree holds and less what its look-aheads at an item's end lexed, and the syntactic
/// layer's token budget when the document's production returns, less the tree's lexemes that are
/// no trivia. Whether the text writes a block is the third, and whether it writes a `use` item or
/// a `where` clause the fourth.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
fn spent_past_the_lexemes(name: &str, text: &str) -> (usize, usize, bool, bool) {
  use smear_lexer::limits::LosslessLimits;

  use super::{
    kinds::SyntaxKind as K,
    lossless::{parse_document, parse_document_with_limits},
  };

  // What the look-aheads at an item's end lex, read apart over one parse: each is held by its debug
  // assertion to the trivia in front of the head and the head, which the parse then reads again.
  let _ = super::lossless::value::item_end::take();
  let tree = parse_document(text);
  let item_end = super::lossless::value::item_end::take();
  assert!(tree.diagnostics().is_empty(), "{name}: a valid entry");
  let lexemes = tree
    .syntax()
    .descendants_with_tokens()
    .filter(|element| element.as_token().is_some())
    .count();
  let significant = tree
    .syntax()
    .descendants_with_tokens()
    .filter(|element| {
      element.as_token().is_some_and(|token| {
        !matches!(
          token.kind(),
          K::Space | K::Tab | K::Newline | K::Comma | K::Comment | K::Bom
        )
      })
    })
    .count();
  let blocked = tree
    .syntax()
    .descendants()
    .any(|node| node.kind() == K::ConstBlock);
  let looks_ahead = tree
    .syntax()
    .descendants()
    .any(|node| matches!(node.kind(), K::UseDefinition | K::WhereClause));

  // A budget a parse reads clean under, a larger one reads it under too: halve between a refused
  // budget and a clean one.
  let clean = |max: usize| {
    parse_document_with_limits(text, LosslessLimits::default().with_max_produce_events(max))
      .diagnostics()
      .is_empty()
  };
  let (mut refused, mut read) = (0usize, 4 * lexemes + 64);
  assert!(!clean(refused), "{name}: a budget of nothing refuses");
  assert!(clean(read), "{name}: reads under four events a lexeme");
  while read - refused > 1 {
    let mid = refused + (read - refused) / 2;
    if clean(mid) {
      read = mid;
    } else {
      refused = mid;
    }
  }

  let spent = drive_str(
    |inp| {
      syntactic::document(inp)?;
      Ok::<_, GraphqlxErrors<&str>>(inp.token_budget().spent())
    },
    text,
  )
  .unwrap_or_else(|errors| panic!("{name}: a valid entry: {errors:?}"));

  (
    read - lexemes - item_end,
    spent - significant,
    blocked,
    looks_ahead,
  )
}

/// The plant behind the look-ahead at an item's end: widened to read one token more than the
/// trivia in front of the head and the head, it crosses what the read behind it does not, and its
/// debug assertion refuses it. Here the head is the name `x`, behind which the widened look-ahead
/// finds the `=` it decides on, so the read behind it must cross what it crossed.
#[cfg(all(feature = "rowan_0_17", feature = "std", debug_assertions))]
#[test]
#[should_panic(expected = "the look-ahead at an item's end read more")]
fn a_widened_item_end_look_ahead_is_refused() {
  use super::lossless::{parse_type_system_document, value::item_end};

  /// Narrows the look-ahead again however the parse ends, so that no other test on this thread
  /// meets the plant.
  struct Narrow;
  impl Drop for Narrow {
    fn drop(&mut self) {
      item_end::widen(false);
    }
  }

  let _narrow = Narrow;
  item_end::widen(true);
  let _ = parse_type_system_document("enum E { A } x = A");
}

/// Nothing a block holds is lexed twice, in either layer: over every valid entry of the corpus, what
/// each layer spends past the lexemes the text holds is one constant over the entries that write no
/// block, and every entry that writes one spends the same. So do two texts whose blocks cross the
/// mode at once: a `-` touching a number, one token outside the block's mode and two in it, and a
/// block of operators in a list, followed by a comma that is trivia outside it.
///
/// # What the lossless count leaves out, and why it still pins a block
///
/// The lossless layer decides at an item's end, behind a definition's last part and behind an
/// item's value, by a look-ahead it gives back, whether a default or an expression follows: it
/// lexes the trivia in front of the head and the head, and the parse lexes them again. Its count
/// leaves out what those look-aheads lexed, and nothing else: each is held by its debug assertion
/// to the trivia and the head the read behind it crosses, so what is left out is never a block's
/// text, and every other look-ahead still counts against the constant, so one that lexed a block
/// twice still fails it. `a_widened_item_end_look_ahead_is_refused` proves the assertion fires.
///
/// # The entries the count leaves out
///
/// An entry that writes a `use` item or a `where` clause is no reading at all. The lossless layer
/// lexes some of their tokens twice, through the look-ahead those two forms are read with, which has
/// nothing to do with a block: the entries with neither spend one constant past their lexemes, and
/// those with either spend two to five more, by how often they look ahead. So the count runs over
/// the entries with neither, which is every entry that writes a block.
///
/// # The bound on what a probe lexes again
///
/// What this count leaves out is bounded, and the bound is its own test,
/// `the_probes_lex_each_token_at_most_twice`, which counts by the offset of each token what the
/// probes read past the cache and gave back. On valid input a member whose `:` or `=>` stands
/// behind its name, a header list's argument, an object's field or a map's key, a string among
/// them, is read once by a speculation that keeps what it read, and lexes nothing again. Every
/// other probe reads past the cache at most once: a run's, which reads the tokens that are no
/// trivia it may ask of, at most four, and the trivia among them, in one look-ahead that stops at
/// the token that settles it, and the probes at the run's later heads read what it read through
/// the run's frontier; the item end's `=` probe, which reads the trivia between an item's end and
/// the next significant token, and that token; a `use` path's window, which reads the trivia
/// behind a `::` and the token behind it; and the `where` clause's look-ahead, which reads the
/// trivia behind a predicate's head and the token behind it, and behind an operation's or a
/// fragment's keyword with a `<` behind it the arguments and the token behind them. So no token
/// is lexed more than twice, and the work stays linear in the text. On malformed input alone, a
/// shorthand query's `{` behind lists left open is read ahead once in all, at most the look-ahead's
/// cap: `nested_open_lists_ask_a_shorthand_query_once_in_total`.
/// al8n/tokora#401, a CST finish-at-mark or deferred-trivia API, is what would let the run and the
/// item end lex nothing again.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn nothing_a_block_holds_is_lexed_twice_in_either_layer() {
  use std::collections::BTreeMap;

  // The valid entries that hold a block beside a look-ahead the count cannot read apart, a `where`
  // clause, each with its block's text: the entry is left out of the count, and its block is
  // measured as a pin in its place. Each entry must still hold both, and the text must be its own.
  const LOOKS_AHEAD_BESIDE_A_BLOCK: &[(&str, &str)] = &[(
    "valid_x_definition_defaults.graphqlx",
    "interface J { a: i32 } = const { Impl { a: 1 } }",
  )];

  let mut lossless: BTreeMap<usize, Vec<String>> = BTreeMap::new();
  let mut syntactic: BTreeMap<usize, Vec<String>> = BTreeMap::new();
  let mut blocks = Vec::new();
  let mut exempted = Vec::new();
  for (name, text) in valid_corpus() {
    let (past_lossless, past_syntactic, blocked, looks_ahead) =
      spent_past_the_lexemes(&name, &text);
    let exemption = LOOKS_AHEAD_BESIDE_A_BLOCK
      .iter()
      .find(|(entry, _)| *entry == name);
    if let Some((_, block)) = exemption {
      assert!(
        looks_ahead && blocked,
        "{name}: it no longer holds both a look-ahead and a block, so remove the exemption"
      );
      assert!(
        text.contains(block),
        "{name}: the pinned block `{block}` is no longer the entry's text"
      );
      exempted.push(name);
      continue;
    }
    if looks_ahead {
      assert!(
        !blocked,
        "{name}: an entry with a block is left out of the count"
      );
      continue;
    }
    if blocked {
      blocks.push((name, past_lossless, past_syntactic));
    } else {
      lossless
        .entry(past_lossless)
        .or_default()
        .push(name.clone());
      syntactic.entry(past_syntactic).or_default().push(name);
    }
  }
  assert_eq!(
    exempted.len(),
    LOOKS_AHEAD_BESIDE_A_BLOCK.len(),
    "an exempted entry is no longer in the corpus, so remove the exemption: {exempted:?}"
  );
  for pin in [
    "input I { a: Int = const {-1} }",
    "input I { a: [Int] = [const { 1 + 2 }, 3] }",
    // At an item's end: the `-1` behind the `{` lexes one way in a block and another outside.
    "const X: i32 = const {-1}",
  ]
  .into_iter()
  .chain(LOOKS_AHEAD_BESIDE_A_BLOCK.iter().map(|(_, block)| *block))
  {
    let (past_lossless, past_syntactic, blocked, _) = spent_past_the_lexemes(pin, pin);
    assert!(blocked, "{pin}");
    blocks.push((pin.to_string(), past_lossless, past_syntactic));
  }

  // The control: the entries that write no block, each layer one constant over them.
  assert_eq!(
    lossless.len(),
    1,
    "the lossless layer spends past the lexemes of a text with no block: {lossless:#?}"
  );
  assert_eq!(
    syntactic.len(),
    1,
    "the syntactic layer spends past the lexemes of a text with no block: {syntactic:#?}"
  );
  let lossless_constant = *lossless.keys().next().expect("a text with no block");
  let syntactic_constant = *syntactic.keys().next().expect("a text with no block");
  assert!(blocks.len() >= 8, "too few texts write a block: {blocks:?}");
  for (name, past_lossless, past_syntactic) in &blocks {
    assert_eq!(
      *past_lossless, lossless_constant,
      "{name}: the lossless layer lexes a block's text more than once"
    );
    assert_eq!(
      *past_syntactic, syntactic_constant,
      "{name}: the syntactic layer lexes a block's text more than once"
    );
  }
}

/// Under an accepting (`Verbose`) emitter, normalized empty-collection and empty-document errors
/// flow through `inp.emit_error`: recovery continues past empty bodies, earlier lexer errors stay
/// first in emission order, and unclosed openers / bare closers keep their primary diagnostic
/// without fabricating a closer token.
#[test]
fn empty_collections_and_documents_honor_verbose_emitter_recovery() {
  use std::vec::Vec;

  use smear_lexer::SyntaxErrorKind;
  use tokora::{
    ParserContext,
    cache::DefaultCache,
    emitter::{DiagnosticKind, Verbose},
  };

  type Lx<'inp> = GraphqlxLexer<'inp, str>;
  type Vx<'inp> = ParserContext<
    'inp,
    Lx<'inp>,
    Verbose<GraphqlxErrors<&'inp str>, SimpleSpan, GraphQLx>,
    DefaultCache<'inp, Lx<'inp>>,
    GraphQLx,
  >;

  fn drive_verbose<'inp, O>(
    mut f: impl for<'c> FnMut(
      &mut GraphqlxInput<'inp, 'c, str, Vx<'inp>>,
    ) -> Result<O, GraphqlxErrors<&'inp str>>,
    src: &'inp str,
  ) -> (O, Vec<(SimpleSpan, SyntaxErrorKind)>) {
    Parser::with_parser_and_context::<'inp, Lx<'inp>, _, Vx<'inp>, _, GraphQLx>(
      |inp: &mut GraphqlxInput<'inp, '_, str, Vx<'inp>>| {
        let out = f(inp)?;
        let mut recorded = Vec::new();
        for diag in inp.emitter_ref().diagnostics() {
          if let DiagnosticKind::Error(errs) = diag.kind() {
            for err in errs.iter() {
              recorded.push((err.span(), err.kind()));
            }
          }
        }
        Ok((out, recorded))
      },
      ParserContext::of(Verbose::default()),
    )
    .parse_str(src)
    .expect("Verbose emitter recovers without returning Err")
  }

  // Empty `{}` inside a multi-definition document records `UnexpectedToken` at `}` and continues
  // to parse the following definition.
  let (doc, diags) = drive_verbose(
    syntactic::type_system_document,
    "type A {} type B { f: Int }",
  );
  assert_eq!(doc.definitions().len(), 2);
  assert_eq!(
    diags,
    [(SimpleSpan::new(8, 9), SyntaxErrorKind::UnexpectedToken)]
  );

  // Empty `()` variables definition recovers and continues to the following operation.
  let (doc, diags) = drive_verbose(
    syntactic::executable_document,
    "query Q() { f } query R { g }",
  );
  assert_eq!(doc.definitions().len(), 2);
  assert_eq!(
    diags,
    [(SimpleSpan::new(8, 9), SyntaxErrorKind::UnexpectedToken)]
  );

  // Empty `use` group, selection set, enum, input object, and schema bodies recover and continue.
  let (doc, diags) = drive_verbose(
    syntactic::type_system_document,
    "use a::{} type B { f: Int }",
  );
  assert_eq!(doc.definitions().len(), 2);
  assert_eq!(
    diags,
    [(SimpleSpan::new(8, 9), SyntaxErrorKind::UnexpectedToken)]
  );

  let (doc, diags) = drive_verbose(syntactic::executable_document, "query A {} query B { g }");
  assert_eq!(doc.definitions().len(), 2);
  assert_eq!(
    diags,
    [(SimpleSpan::new(9, 10), SyntaxErrorKind::UnexpectedToken)]
  );

  // `{?}` and `(?)` preserve the lexer error at `1..2` ahead of the empty-collection diagnostic
  // at `2..3`.
  let (_, diags) = drive_verbose(syntactic::definition::fields_definition, "{?}");
  assert_eq!(
    diags,
    [
      (SimpleSpan::new(1, 2), SyntaxErrorKind::UnknownCharacter),
      (SimpleSpan::new(2, 3), SyntaxErrorKind::UnexpectedToken),
    ]
  );

  let (_, diags) = drive_verbose(syntactic::definition::arguments_definition, "(?)");
  assert_eq!(
    diags,
    [
      (SimpleSpan::new(1, 2), SyntaxErrorKind::UnknownCharacter),
      (SimpleSpan::new(2, 3), SyntaxErrorKind::UnexpectedToken),
    ]
  );

  // `?` at all three document roots preserves the lexer error ahead of the empty-document
  // diagnostic.
  let (doc, diags) = drive_verbose(syntactic::document, "?");
  assert!(doc.definitions().is_empty());
  assert_eq!(
    diags,
    [
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnknownCharacter),
      (SimpleSpan::new(0, 0), SyntaxErrorKind::UnexpectedEndOfInput),
    ]
  );

  let (doc, diags) = drive_verbose(syntactic::type_system_document, "?");
  assert!(doc.definitions().is_empty());
  assert_eq!(
    diags,
    [
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnknownCharacter),
      (SimpleSpan::new(0, 0), SyntaxErrorKind::UnexpectedEndOfInput),
    ]
  );

  let (doc, diags) = drive_verbose(syntactic::executable_document, "?");
  assert!(doc.definitions().is_empty());
  assert_eq!(
    diags,
    [
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnknownCharacter),
      (SimpleSpan::new(0, 0), SyntaxErrorKind::UnexpectedEndOfInput),
    ]
  );

  // Unclosed openers and bare closers keep tokora's primary diagnostic without fabricating a
  // closer error.
  for (source, expected) in [
    (
      "{",
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnclosedDelimiter),
    ),
    (
      "   {",
      (SimpleSpan::new(3, 4), SyntaxErrorKind::UnclosedDelimiter),
    ),
    (
      "}",
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnexpectedToken),
    ),
    (
      "   }",
      (SimpleSpan::new(3, 4), SyntaxErrorKind::UnexpectedToken),
    ),
  ] {
    let (_, diags) = drive_verbose(syntactic::definition::fields_definition, source);
    assert_eq!(
      diags,
      [expected],
      "{source:?}: Verbose must keep only its primary diagnostic"
    );
  }

  for (source, expected) in [
    (
      "(",
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnclosedDelimiter),
    ),
    (
      ")",
      (SimpleSpan::new(0, 1), SyntaxErrorKind::UnexpectedToken),
    ),
  ] {
    let (_, diags) = drive_verbose(syntactic::definition::arguments_definition, source);
    assert_eq!(
      diags,
      [expected],
      "{source:?}: Verbose must keep only its primary diagnostic"
    );
  }
}
