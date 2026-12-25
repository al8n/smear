//! What the arena does at its ceilings, and what an ordinary build pays for the question.
//!
//! # Under Miri
//!
//! `the_possible_table_is_a_price_at_its_ceiling_and_a_refusal_one_past_it` carries
//! `#[cfg_attr(miri, ignore)]` for its kind: it is a cost gate — a table's capacity at its word
//! ceiling, and which of two million-type schemas fits under the real one — and that arithmetic is
//! not a question of undefined behaviour, in a crate that forbids `unsafe`. A measurement found it:
//! alone under `cargo miri test -p smear-schema --features build --lib -- --exact`, Stacked
//! Borrows, `-Zmiri-strict-provenance -Zmiri-disable-isolation -Zmiri-symbolic-alignment-check`,
//! aarch64-apple-darwin, 2026-09-25, it took 171.2 s, and anything over a minute is read for its
//! kind. `an_objects_bitset_is_itself_and_costs_no_row` took 101.8 s and was read the same way, and
//! it runs: its layout assertions ride on 200 objects' answers being unchanged, and the answers are
//! behaviour. It builds its SDL in a local `String` and [`parse`] borrows it for that string's own
//! lifetime, so the test frees everything it allocates before Miri's leak check at exit. The other
//! twelve took 35.9 s together.

use crate::{
  kernel::interner::MAX_ARENA_SYMBOLS,
  schema::{DefaultValue, FieldRow},
};
use smear_parser::graphql::ast::{
  ConstArgument, ConstArguments, ConstDirective, ConstDirectives, ConstList, Described, EnumValue,
  FloatValue, IntValue, Nested,
};

use super::*;

/// `type Query { ok: Int }` and friends, through the same door `Schema::build` uses.
fn parse<'a>(sdl: &'a str) -> TypeSystemDocument<&'a str> {
  Parser::with_parser::<
    GraphqlLexer<'a, str>,
    TypeSystemDocument<&'a str>,
    GraphqlErrors<&'a str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(sdl)
  .expect("the fixture SDL parses")
}

/// A build whose arena refused answers a typed refusal, not a wrong name and not a panic.
///
/// The document is ordinary and the ceiling is not: a real one takes 92 KB of overlapping suffixes
/// through the public `Name::new`, and what this pins is the answer rather than the route to it.
#[test]
fn a_refused_arena_is_a_typed_refusal() {
  let mut builder = SchemaBuilder::new();
  builder.document(&parse("type Query { ok: Int }"));
  // Zero bytes of room, which is the arena four gigabytes in.
  let refused = builder
    .interner
    .intern_within(b"Whatever", 0, MAX_ARENA_SYMBOLS);
  assert_eq!(builder.interner.bytes(refused), b"");

  let errors = builder
    .finish()
    .expect_err("an arena that refused a spelling is not a schema");
  assert_eq!(
    errors.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes],
    "the refusal is the only thing the build has to say: {errors}"
  );
}

/// A refusal ends the document rather than joining the diagnostics computed against it.
///
/// The document below is refused on its own merits before the arena stops growing, and the answer
/// is still the one error: a refused arena hands every later spelling the same placeholder, so
/// nothing a rule computes over it is about anything the caller wrote. Padding an arena to
/// `u32::MAX` under a one-type document produced fifteen duplicate-definition diagnostics from the
/// built-in injection alone.
#[test]
fn a_refused_arena_ends_the_document_rather_than_joining_its_diagnostics() {
  let mut builder = SchemaBuilder::new();
  builder.document(&parse("type Query { ok: Int }\ntype Query { ok: Int }"));
  assert!(
    !builder.errors.is_empty(),
    "the fixture is refused on its own merits, which is the point of it"
  );

  builder
    .interner
    .intern_within(b"Whatever", 0, MAX_ARENA_SYMBOLS);
  let errors = builder
    .finish()
    .expect_err("an arena that refused a spelling is not a schema");
  assert_eq!(
    errors.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes],
    "{errors}"
  );
}

/// The literal arena is the second one, and the guard is on the type, so it is covered too.
#[test]
fn the_literal_arena_refuses_on_the_same_guard() {
  let mut builder = SchemaBuilder::new();
  builder.document(&parse(
    "type Query { ok: Int }\nscalar Custom\ndirective @x(a: Custom = 42) on SCALAR",
  ));
  let refused = builder.literals.intern_within(b"43", 0, MAX_ARENA_SYMBOLS);
  assert_eq!(builder.literals.bytes(refused), b"");

  let errors = builder
    .finish()
    .expect_err("a literal arena that refused a spelling is not a schema either");
  assert_eq!(
    errors.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes],
    "{errors}"
  );
}

/// The control: an ordinary schema reaches neither ceiling and reads back exactly what it interned.
///
/// The guard is two comparisons on a path that already allocates a `Box<[u8]>` and inserts it into
/// a `BTreeMap`, so what this cell says is that the answer did not move; the cost is measured out
/// of suite and recorded in the pull request.
#[test]
fn an_ordinary_schema_reaches_neither_ceiling() {
  const SDL: &str = "type Query { hero(episode: Episode = NEWHOPE): Character }
     interface Character { name: String! friends: [Character] }
     type Human implements Character { name: String! friends: [Character] height: Float }
     enum Episode { NEWHOPE EMPIRE JEDI }
     input Filter { since: Int = 1977 name: String }";

  let mut builder = SchemaBuilder::new();
  builder.document(&parse(SDL));
  builder.document(&parse("scalar Custom"));

  for (at, range) in builder.interner.spans().iter().enumerate() {
    let sym = Sym::new(at as u32);
    assert!(
      range.start() <= range.end(),
      "span {at} is inverted: {range:?}"
    );
    assert_eq!(
      builder.interner.lookup(builder.interner.bytes(sym)),
      Some(sym),
      "symbol {at} does not read back as itself"
    );
  }
  assert!(builder.interner.refused().is_none());
  assert!(builder.literals.refused().is_none());

  let schema = builder.finish().expect("an ordinary schema builds");
  assert!(schema.type_by_name(b"Human").is_some());
  assert!(schema.type_by_name(b"Episode").is_some());
}

/// A numeric literal retains **nothing**, and an enum member's spelling still costs its own bytes.
///
/// # What this cell is for
///
/// Two review rounds rested on the claim that a *distinct* spelling costs its own bytes in some
/// source: the three leaf constructors are `pub(crate)`, so a caller's only route to one of these
/// arms is a parse or a clone. The premise is true — `IntValue::new` is `pub(crate)`,
/// `FromComponents` is implemented in `smear-parser` only for `Name`, there is no `DerefMut` — and
/// the conclusion still does not follow, because a parse is not injective into the bytes it reads.
/// `IntValue::graphql` is a public associated parser, so `B` parses of the `B` suffixes of one
/// buffer yield `B` distinct spellings borrowing the same `B` bytes, and the arena was `B(B+1)/2`
/// over a `B`-byte buffer, exactly.
///
/// The two numeric arms no longer retain a spelling at all: `fits_i32` and `is_finite` are all one
/// is ever read for and both are decided where the literal is read, so the row is a flat zero.
/// The enum arm cannot be reduced the same way — its spelling is resolved later, against members
/// that may not be symbols yet — so it still interns, and this cell holds both facts at once.
/// [`RawShape`] carries the grid and the reasoning;
/// [`MAX_ARENA_BYTES`](semantics::interner::MAX_ARENA_BYTES) is what bounds the row that is still
/// quadratic.
#[test]
fn a_numeric_literal_retains_nothing_and_an_enum_member_retains_its_spelling() {
  /// `scalar Foo @x(a: [<every suffix of `buffer`, parsed as `Arm`>])`, assembled rather than
  /// parsed.
  fn document<'a>(
    buffer: &'a str,
    take: usize,
    leaf: impl Fn(&'a str) -> ConstInputValue<&'a str>,
  ) -> TypeSystemDocument<&'a str> {
    let span = SimpleSpan::const_new(0, 0);
    let leaves = (0..take).map(|at| leaf(&buffer[at..])).collect::<Vec<_>>();
    let directive = ConstDirective::new(
      span,
      Name::new(span, "x"),
      Some(ConstArguments::new(
        span,
        vec![ConstArgument::new(
          span,
          Name::new(span, "a"),
          ConstInputValue::List(ConstList::new(span, Nested::new(leaves))),
        )],
      )),
    );
    TypeSystemDocument::new(
      span,
      vec![TypeSystemDefinitionOrExtension::Definition(Described::new(
        span,
        None,
        TypeSystemDefinition::Type(TypeDefinition::Scalar(ScalarTypeDefinition::new(
          span,
          Name::new(span, "Foo"),
          Some(ConstDirectives::new(span, vec![directive])),
        ))),
      ))],
    )
  }

  fn arena(document: &TypeSystemDocument<&str>) -> (usize, usize) {
    let mut builder = SchemaBuilder::new();
    builder.document(document);
    assert!(
      builder.literals.refused().is_none(),
      "none of this is anywhere near the ceiling that bounds it"
    );
    (
      builder.literals.spans().len(),
      builder.literals.strings().len(),
    )
  }

  for width in [10usize, 30, 100, 300] {
    // Nonzero digits only: a leading zero is not an `IntValue`, so every suffix has to start with
    // one for the parse to succeed.
    let digits: String = "123456789".chars().cycle().take(width).collect();
    let (ints, int_bytes) = arena(&document(&digits, width, |spelling| {
      ConstInputValue::Int(
        Parser::with_parser::<GraphqlLexer<'_, str>, IntValue<&str>, GraphqlErrors<&str>, _, GraphQL>(
          IntValue::graphql,
        )
        .parse_str(spelling)
        .expect("a run of nonzero digits is an IntValue"),
      )
    }));
    assert_eq!(
      (ints, int_bytes),
      (0, 0),
      "{width} `Int` leaves interned {ints} spellings and {int_bytes} bytes; a range verdict \
       retains neither"
    );

    // The last two suffixes of `9…9.5` are `.5` and `5`, neither of which is a `FloatValue`.
    let mut floats: String = "9".repeat(width - 2);
    floats.push_str(".5");
    let (seen, float_bytes) = arena(&document(&floats, width - 2, |spelling| {
      ConstInputValue::Float(
        Parser::with_parser::<
          GraphqlLexer<'_, str>,
          FloatValue<&str>,
          GraphqlErrors<&str>,
          _,
          GraphQL,
        >(FloatValue::graphql)
        .parse_str(spelling)
        .expect("every other suffix of `9…9.5` is a FloatValue"),
      )
    }));
    assert_eq!(
      (seen, float_bytes),
      (0, 0),
      "{width} `Float` leaves interned {seen} spellings and {float_bytes} bytes"
    );

    // The arm that still retains, and it is still exactly `B(B+1)/2`.
    let members: String = "abcdefghij".chars().cycle().take(width).collect();
    let (enums, enum_bytes) = arena(&document(&members, width, |spelling| {
      ConstInputValue::Enum(
        Parser::with_parser::<
          GraphqlLexer<'_, str>,
          EnumValue<&str>,
          GraphqlErrors<&str>,
          _,
          GraphQL,
        >(EnumValue::graphql)
        .parse_str(spelling)
        .expect("every suffix of a run of letters is an EnumValue"),
      )
    }));
    assert_eq!(
      enums, width,
      "every suffix is a distinct spelling, so none of them deduplicates"
    );
    assert_eq!(
      enum_bytes,
      width * (width + 1) / 2,
      "{width} bytes of source retained {enum_bytes} bytes of literal arena for the one arm whose \
       verdict is not decidable where the literal is read"
    );
  }
}

/// Formatting a builder does not spend a native frame per level of a literal it retains.
///
/// # The door
///
/// [`SchemaBuilder`] derives [`Debug`] and is public; `types` reaches a [`RawValue`] through
/// [`RawType`], [`RawField`], [`RawDirectiveUse`] and [`RawArgument`]; and
/// [`SchemaBuilder::document`] returns `&mut Self`, so a caller holding the builder between it and
/// [`SchemaBuilder::finish`] can format one. A derived [`RawShape`] `Debug` walked the literal
/// recursively from there — measured at `0fa6ec1` on `aarch64-apple-darwin`, unoptimised, as
/// **1 016 to 1 037 bytes of stack per level**, aborting with `fatal runtime error: stack overflow`
/// at 130 levels on a 128 KiB thread and at 1 012 on a 1 MiB one. [`MAX_CONST_VALUE_DEPTH`] admits
/// 1 024.
///
/// # Why the assertion is on the output and not on the stack
///
/// A stack overflow aborts the process, so a cell that provoked one would take the whole harness
/// with it rather than fail. The rendered length is the exact proxy: the derived walk emitted one
/// `RawValue { span: .., shape: List([` per level, so its output grew with the depth by
/// construction — 1 584 bytes at 8 levels against 69 656 at 1 024. A formatter whose output does
/// not move with the depth did not descend.
#[test]
fn a_deep_literal_formats_without_a_frame_per_level() {
  /// `scalar Foo @x(a: [[[…]]])`, `depth` containers deep, assembled with a loop.
  fn document(depth: usize) -> TypeSystemDocument<&'static str> {
    let span = SimpleSpan::const_new(0, 0);
    let mut value = ConstInputValue::List(ConstList::new(span, Nested::new(std::vec![])));
    for _ in 1..depth {
      value = ConstInputValue::List(ConstList::new(span, Nested::new(std::vec![value])));
    }
    let directive = ConstDirective::new(
      span,
      Name::new(span, "x"),
      Some(ConstArguments::new(
        span,
        std::vec![ConstArgument::new(span, Name::new(span, "a"), value)],
      )),
    );
    TypeSystemDocument::new(
      span,
      std::vec![TypeSystemDefinitionOrExtension::Definition(Described::new(
        span,
        None,
        TypeSystemDefinition::Type(TypeDefinition::Scalar(ScalarTypeDefinition::new(
          span,
          Name::new(span, "Foo"),
          Some(ConstDirectives::new(span, std::vec![directive])),
        ))),
      ))],
    )
  }

  fn rendered(depth: usize) -> String {
    let mut builder = SchemaBuilder::new();
    builder.document(&document(depth));
    std::format!("{builder:?}")
  }

  let shallow = rendered(1);
  let at_the_ceiling = rendered(MAX_CONST_VALUE_DEPTH);
  assert_eq!(
    shallow.len(),
    at_the_ceiling.len(),
    "a literal a thousand levels deeper rendered {} bytes more, so the formatter descended it",
    at_the_ceiling.len().abs_diff(shallow.len())
  );
  assert!(
    shallow.contains("List(0 entries)") && at_the_ceiling.contains("List(1 entries)"),
    "the shape is still named and still says how wide its top level is: {at_the_ceiling}"
  );

  // The control: an ordinary literal still renders every shape it holds, and the two arenas
  // render their size rather than the caller's bytes.
  let mut builder = SchemaBuilder::new();
  builder.document(&parse(
    "scalar Foo\ndirective @x(a: Int = 1, b: [Int] = [1, 2], c: In = { p: 1.5 }) on \
     SCALAR\ninput In { p: Float }\ntype Query { ok: Int }",
  ));
  let ordinary = std::format!("{builder:?}");
  for expected in [
    "Int { fits_i32: true, is_finite: true }",
    "List(2 entries)",
    "Object(1 fields)",
    "literals: Interner { symbols: ",
    ", bytes: ",
    ", refused: false }",
  ] {
    assert!(
      ordinary.contains(expected),
      "{expected} is missing: {ordinary}"
    );
  }
  assert!(
    !ordinary.contains("strings: ["),
    "an arena renders its size, not one decimal integer per interned byte: {ordinary}"
  );
}

/// An object type's possible-object bitset is `{itself}` and costs no row of its own.
///
/// # The door
///
/// `possible` was one `ceil(objects / 64)`-word row per **composite**, and an object is a
/// composite, so `N` object types cost `N × ceil(N / 64)` words — `Θ(N²)` from `Θ(N)` of ordinary
/// parsed SDL, with no assembled AST anywhere. Measured on `aarch64-apple-darwin` over SDL
/// `Schema::build` accepts, at 500/1 000/2 000/4 000 object types each implementing one interface:
/// 32 512, 129 024, 514 048 and 2 020 032 bytes, ratios per doubling 3.97 / 3.98 / 3.93, which puts
/// 100 000 object types at about 1.25 GB — reached through an infallible `resize`.
///
/// An object's row is a singleton, so the rows overlap inside one shared identity block per bit
/// position and the same four sizes are 7 744, 16 000, 32 512 and 64 504 bytes: 2.07 / 2.03 / 1.98
/// per doubling, a constant 0.41x of the SDL that produced them. What this cell pins is that the
/// sharing did not change an answer — the window really is `{itself}`, at an ordinal past the first
/// word, and beside a union and an interface that still have rows of their own.
#[test]
fn an_objects_bitset_is_itself_and_costs_no_row() {
  // Past 64 objects, so ordinals span more than one word and the window into a block is not
  // trivially at offset zero.
  const OBJECTS: usize = 200;
  let mut sdl =
    String::from("type Query { ok: Int }\ninterface Node { id: Int }\nunion Pair = T0 | T199\n");
  for at in 0..OBJECTS {
    sdl.push_str(&std::format!("type T{at} implements Node {{ id: Int }}\n"));
  }
  let schema = Schema::build(&parse(&sdl)).expect("an ordinary schema");

  let id = |name: &[u8]| schema.type_by_name(name).expect("defined").0;
  let names = |ids: Vec<TypeId>| {
    let mut out: Vec<&str> = ids
      .into_iter()
      .map(|id| schema.name(schema.type_def(id).name()))
      .collect();
    out.sort_unstable();
    out
  };

  for at in 0..OBJECTS {
    let object = id(std::format!("T{at}").as_bytes());
    assert_eq!(
      names(schema.possible_object_ids(object).collect()),
      std::vec![std::format!("T{at}")],
      "an object's possible set is itself and nothing else"
    );
    assert!(schema.is_possible_object(object, object));
    assert!(schema.possible_objects_intersect(object, id(b"Node")));
  }
  assert!(!schema.possible_objects_intersect(id(b"T0"), id(b"T1")));
  assert_eq!(
    names(schema.possible_object_ids(id(b"Pair")).collect()),
    std::vec!["T0", "T199"],
    "a union still has a row of its own"
  );
  assert_eq!(
    schema.possible_object_ids(id(b"Node")).count(),
    OBJECTS,
    "so does an interface"
  );
  assert!(schema.possible_objects(id(b"Query")).is_some());

  // `Query` and the 200 `T`s are objects; `Node` and `Pair` are the only rows.
  let words = schema.possible_words() as usize;
  assert_eq!(
    schema.possible.len(),
    64 * (2 * words - 1) + 2 * words,
    "one shared block per bit position, and one row per abstract type"
  );
  assert!(
    schema.possible.len() < (OBJECTS + 3) * words,
    "which is smaller than a row per composite, or the sharing bought nothing"
  );
}

/// Exactly at the table's word ceiling it is built; one word past it the build refuses.
///
/// Both halves, because a ceiling that only ever refuses is indistinguishable from a prohibition.
/// [`MAX_POSSIBLE_WORDS`] is four billion words — 34 GB — so this drives [`possible_table`], which
/// is the whole mechanism with the ceiling as a parameter, exactly as the arena cells drive
/// [`Interner::intern_within`].
#[cfg_attr(
  miri,
  ignore = "A COST GATE, AND NOT A MIRI SUBJECT. What is asserted below is that a possible-type \
            table exactly at its word ceiling is built with exactly that capacity and one word \
            past it is refused, and which of two million-type schemas fits the real ceiling, which \
            is arithmetic an interpreter re-derives out of the same MIR rather than a question of \
            undefined behaviour. Its fixture builds a table for a million object types. Found by \
            the five-minute detector's measurement: 171.2 s under `cargo miri test` on \
            aarch64-apple-darwin (Stacked Borrows, 2026-09-25). The file's header carries the \
            measurement. Declared in `ci/miri_scope.py`'s ignore table, which is what stops this \
            from being a coverage cut nobody chose."
)]
#[test]
fn the_possible_table_is_a_price_at_its_ceiling_and_a_refusal_one_past_it() {
  assert_eq!(
    MAX_POSSIBLE_WORDS,
    u32::MAX,
    "`TypeDef::possible_start` is a `u32` word offset"
  );

  // 100 objects is two words, so 64 blocks of 3 words; 4 abstract types are 4 rows of 2.
  let words = 100usize.div_ceil(64) as u32;
  let exact = 64 * (2 * words as usize - 1) + 4 * words as usize;
  let table = possible_table(100, 4, words, exact as u32).expect("a table exactly at the ceiling");
  assert_eq!(table.len(), 64 * (2 * words as usize - 1));
  assert_eq!(
    table.capacity(),
    exact,
    "reserved once for the whole table, rows included"
  );
  assert!(
    possible_table(100, 4, words, exact as u32 - 1).is_none(),
    "one word past the ceiling is a refusal"
  );

  // The dimension that is still quadratic is the one the ceiling is for: abstract types times
  // objects. Objects alone cost under two words each and cannot reach it.
  assert!(
    possible_table(
      1 << 20,
      1 << 20,
      (1u32 << 20).div_ceil(64),
      MAX_POSSIBLE_WORDS
    )
    .is_none(),
    "a million interfaces beside a million objects is 17 billion words"
  );
  assert!(
    possible_table(1 << 20, 0, (1u32 << 20).div_ceil(64), MAX_POSSIBLE_WORDS).is_some(),
    "a million objects with no abstract type is two megawords"
  );
}

/// A refused table is one diagnostic, and it is the one the build can honestly make.
#[test]
fn a_refused_possible_table_is_a_typed_refusal() {
  let kinds = SchemaErrorKind::ALL
    .iter()
    .filter(|kind| kind.code().as_str() == "smear::schema::possible-type-table-too-large")
    .count();
  assert_eq!(kinds, 1, "the refusal has a code of its own");
  assert_eq!(
    SchemaErrorKind::PossibleTypeTableTooLarge.severity(),
    crate::schema::diagnostic::Severity::Error
  );
}

// ---------------------------------------------------------------------------------------------
// the text arena
// ---------------------------------------------------------------------------------------------

/// The built-ins' share of the text arena is reserved exactly, which is what makes it one
/// allocation on every build — and the share itself is a constant, recorded here.
///
/// 5 152 bytes: graphql-js's descriptions of the eight introspection types, the five scalars and
/// the five specified directives, at every element that has one, plus the seven defaults they print
/// — `false` six times and `"No longer supported"` once. A walk over the parsed built-ins derives
/// it; injecting them writes it; the two have to be the same number, and the reservation has to be
/// that number and no more, or a warm build pays a growth or a shrink it does not need.
#[test]
fn the_built_in_text_reservation_is_exact() {
  let reserved = BuiltIns::parse().text_bytes;
  assert_eq!(
    reserved, 5_152,
    "the built-in SDL's text changed size; if that is intended, record the new number here and in \
     the allocation gate's ceiling note"
  );

  let mut builder = SchemaBuilder::new();
  builder.document(&parse("type Query { ok: Int }"));
  assert_eq!(builder.texts.text.len(), 0, "the document carries no text");
  builder.inject_built_ins();
  assert_eq!(
    builder.texts.text.len(),
    reserved,
    "injection wrote what the walk counted"
  );
  assert_eq!(
    builder.texts.text.capacity(),
    reserved,
    "and the arena was reserved for exactly that"
  );

  // The seven built-in defaults, six `false` and the one string, are seven nodes and nineteen
  // bytes of value, each reserved exactly as well.
  let built_ins = BuiltIns::parse();
  assert_eq!(
    (built_ins.default_nodes, built_ins.default_strings),
    (7, "No longer supported".len())
  );
  assert_eq!(
    (
      builder.defaults.nodes.len(),
      builder.defaults.nodes.capacity()
    ),
    (7, 7)
  );
  assert_eq!(
    (
      builder.defaults.strings.len(),
      builder.defaults.strings.capacity()
    ),
    (19, 19)
  );
}

/// Exactly at the text ceiling a string is admitted; one byte past it the arena refuses, and goes
/// on refusing.
#[test]
fn the_text_ceiling_is_a_price_at_it_and_a_refusal_one_past_it() {
  let mut arena = TextArena::default();
  assert_eq!(arena.admit_within(5, 8), Some(Text::new(0, 5)));
  arena.text.push_str("alpha");
  assert_eq!(
    arena.admit_within(3, 8),
    Some(Text::new(5, 3)),
    "a string ending exactly at the ceiling is admitted"
  );
  arena.text.push_str("bet");
  assert!(!arena.refused);

  assert_eq!(arena.admit_within(1, 8), None);
  assert!(
    arena.refused,
    "one byte past the ceiling is a refusal, and the arena says so"
  );
  assert_eq!(
    arena.admit_within(0, 8),
    None,
    "a refused arena admits nothing after"
  );
  assert_eq!(arena.text, "alphabet", "a refusal writes nothing");
}

/// A string written in one walk, because the arena already has room for its spelling, is the
/// string the sized path writes — and a refusal part-way through leaves the arena as it was.
#[test]
fn one_walk_writes_what_two_walks_write() {
  for spelling in [
    "\"plain\"",
    "\"a \u{5c}\"quoted\u{5c}\" word, a tab \u{5c}t and \u{5c}u{e9}\"",
    "\"\"\"\n    block\n      indented\n    \u{5c}\"\"\" kept\n  \"\"\"",
    "\"\"",
  ] {
    let mut sized = TextArena::default();
    let mut roomy = TextArena::default();
    roomy.text.reserve(spelling.len());
    let from_sized = sized.string(spelling.as_bytes()).expect("a value");
    let from_roomy = roomy.string(spelling.as_bytes()).expect("a value");
    assert_eq!(sized.text, roomy.text, "{spelling}");
    assert_eq!(from_sized, from_roomy, "{spelling}");
  }

  let mut roomy = TextArena::default();
  roomy.text.push_str("kept");
  roomy.text.reserve(64);
  assert!(roomy.string(b"\"ok \x5cq\"").is_err());
  assert_eq!(
    roomy.text, "kept",
    "a refusal part-way through writes nothing"
  );
}

/// The shipped ceiling stops one byte short of what an offset names, so the sentinel is never a
/// handle the arena issues.
#[test]
fn the_text_ceiling_keeps_the_sentinel_unissued() {
  assert_eq!(MAX_TEXT_BYTES, u32::MAX - 1);
  assert!(Text::new(MAX_TEXT_BYTES, 0).is_some());
  assert!(Text::NONE.is_none());
}

/// A build whose text arena refused answers the arena's typed refusal and nothing else, as the
/// other two arenas do.
#[test]
fn a_refused_text_arena_is_a_typed_refusal() {
  let mut builder = SchemaBuilder::new();
  builder.document(&parse("\"described\" type Query { ok: Int }"));
  assert_eq!(
    builder.texts.admit_within(1, 0),
    None,
    "no room at all, which is the arena four gigabytes in"
  );
  let errors = builder
    .finish()
    .expect_err("an arena that refused a string is not a schema");
  assert_eq!(
    errors.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes],
    "{errors}"
  );
}

/// The reason every bare `@deprecated` takes is written into the arena once, and only by a build
/// that has one: the first usage adds the reason's bytes, every later one adds nothing, and a build
/// with none adds nothing at all.
#[test]
fn a_bare_reason_is_written_once_and_only_when_a_usage_asks_for_it() {
  const DEFINITION: &str =
    "directive @deprecated(reason: String = \"Custom\") on FIELD_DEFINITION | ENUM_VALUE\n";
  let arena = |sdl: &str| {
    Schema::build(&parse(&std::format!("{DEFINITION}{sdl}")))
      .expect("a schema")
      .text
      .len()
  };
  let none = arena("type Query { a: Int b: Int } enum E { X }");
  let one = arena("type Query { a: Int @deprecated b: Int } enum E { X }");
  let three =
    arena("type Query { a: Int @deprecated b: Int @deprecated } enum E { X @deprecated }");
  assert_eq!(
    one,
    none + "Custom".len(),
    "the first bare usage writes the reason"
  );
  assert_eq!(three, one, "every later one shares it");
}

/// Every declaration-order table is a permutation of each group it covers, over a schema with
/// every kind of group in it — the meta-fields, an argument-less directive and an interface closure
/// wider than one included.
#[test]
fn every_order_table_is_a_permutation_of_its_groups() {
  const SDL: &str = "type Query { node(id: ID!, depth: Int = 1): Node, b: Int, a: Int }
     interface Node { id: ID! }
     interface Named { name: String }
     type Thing implements Named & Node { name: String id: ID! }
     enum Size { S M L }
     input Filter { z: Int y: Size = M x: [Int] = [1, 2] }
     directive @z(b: Int, a: Int) on FIELD
     directive @y on FIELD";

  fn permutation(order: &[u32]) -> bool {
    let mut sorted: Vec<u32> = order.to_vec();
    sorted.sort_unstable();
    sorted
      .iter()
      .enumerate()
      .all(|(at, &position)| position as usize == at)
  }

  let schema = Schema::build(&parse(SDL)).expect("an ordinary schema");
  assert_eq!(
    schema.text.len(),
    BuiltIns::parse().text_bytes + "1".len() + "M".len() + "[1, 2]".len(),
    "the arena holds the built-ins' text and this document's three defaults, and nothing else"
  );

  for index in 0..schema.types().len() {
    let id = TypeId::new(index as u32);
    for order in [
      schema.field_order_of(id),
      schema.input_field_order_of(id),
      schema.enum_value_order_of(id),
      schema.interface_order_of(id),
    ] {
      assert!(permutation(order), "{order:?}");
    }
    for field in schema.fields_of(id) {
      assert!(permutation(schema.input_order(field.args())));
    }
  }
  assert!(permutation(schema.directive_order()));
  for directive in schema.directives() {
    assert!(permutation(schema.input_order(directive.args())));
  }

  // And the tables are as long as the tables they sit beside.
  assert_eq!(schema.type_meta.len(), schema.types.len());
  assert_eq!(schema.field_meta.len(), schema.fields.len());
  assert_eq!(schema.field_order.len(), schema.fields.len());
  assert_eq!(schema.input_meta.len(), schema.inputs.len());
  assert_eq!(schema.input_order.len(), schema.inputs.len());
  assert_eq!(schema.enum_value_meta.len(), schema.enum_values.len());
  assert_eq!(schema.enum_value_order.len(), schema.enum_values.len());
  assert_eq!(schema.interface_order.len(), schema.interfaces.len());
  assert_eq!(schema.directive_meta.len(), schema.directives.len());
  assert_eq!(schema.directive_order.len(), schema.directives.len());
}

/// Every declared default is kept as the literal it wrote, found by its row's position in the
/// sym-sorted group whatever order the document declared the group in: a field's arguments, an
/// input object's fields and a directive's arguments.
#[test]
fn every_declared_default_is_kept_beside_its_row() {
  const SDL: &str =
    "type Query { f(z: Int = 3, a: String = \"x\u{5c}ty\", m: Size, n: [Int] = [1, 2]): Int }
     enum Size { S M L }
     input Range { lo: Int, hi: Int }
     input Filter { z: Size = M, y: Int, x: Range = {lo: 1} }
     directive @tag(b: Boolean = true, a: Int) on FIELD";
  let schema = Schema::build(&parse(SDL)).expect("an ordinary schema");

  /// Each row of a group by name, beside the kind and text of the literal its position finds,
  /// which is there exactly when the row's `DefaultKind` says a default is.
  fn by_name<'s>(
    schema: &'s Schema,
    rows: &[InputValueDef],
    at: impl Fn(usize) -> Option<DefaultValue<'s>>,
  ) -> Vec<(&'s str, Option<(ConstKind, &'s str)>)> {
    let mut read: Vec<_> = rows
      .iter()
      .enumerate()
      .map(|(position, row)| {
        let name = schema.name(row.name());
        let literal = at(position).map(|default| (default.root().kind(), default.root().text()));
        assert_eq!(
          literal.is_some(),
          row.default_kind().is_present(),
          "{name}: a literal exactly where the row declares a default"
        );
        (name, literal)
      })
      .collect();
    read.sort_unstable_by_key(|(name, _)| *name);
    read
  }

  let (query, _) = schema.type_by_name(b"Query").expect("Query");
  let args = schema
    .field(query, schema.sym(b"f").expect("f is interned"))
    .expect("f")
    .args();
  assert_eq!(
    by_name(&schema, schema.inputs(args), |at| schema
      .input_default(args, at)),
    [
      ("a", Some((ConstKind::String, "x\ty"))),
      ("m", None),
      ("n", Some((ConstKind::List, "[1, 2]"))),
      ("z", Some((ConstKind::Int, "3"))),
    ]
  );

  let (filter, _) = schema.type_by_name(b"Filter").expect("Filter");
  assert_eq!(
    by_name(&schema, schema.input_fields_of(filter), |at| {
      schema.input_field_default(filter, at)
    }),
    [
      ("x", Some((ConstKind::Object, "{lo: 1}"))),
      ("y", None),
      ("z", Some((ConstKind::Enum, "M"))),
    ]
  );

  let tag = schema.directive_by_name(b"tag").expect("@tag").args();
  assert_eq!(
    by_name(&schema, schema.inputs(tag), |at| schema
      .input_default(tag, at)),
    [("a", None), ("b", Some((ConstKind::Boolean, "true")))]
  );

  // The built-ins keep theirs too: `@deprecated`'s reason and every `includeDeprecated`.
  let deprecated = schema
    .directive_by_name(b"deprecated")
    .expect("@deprecated")
    .args();
  assert_eq!(
    by_name(&schema, schema.inputs(deprecated), |at| {
      schema.input_default(deprecated, at)
    }),
    [("reason", Some((ConstKind::String, "No longer supported")))]
  );
  let (ty, _) = schema.type_by_name(b"__Type").expect("__Type");
  let fields = schema
    .field(ty, schema.sym(b"fields").expect("fields is interned"))
    .expect("__Type.fields")
    .args();
  assert_eq!(
    by_name(&schema, schema.inputs(fields), |at| schema
      .input_default(fields, at)),
    [("includeDeprecated", Some((ConstKind::Boolean, "false")))]
  );

  // Nothing past a group, and nothing on a type that is not an input object.
  assert!(
    schema
      .input_default(args, schema.inputs(args).len())
      .is_none()
  );
  assert!(schema.input_field_default(query, 0).is_none());

  // The side table holds the declared defaults and nothing else, each one once: a root per row
  // that declares a default, and each default one contiguous run, its root first, so the runs
  // tile the table with the values under each root between it and the next.
  fn run(nodes: &[Node], index: usize) -> usize {
    let children = nodes[index].children;
    1 + (children.start()..children.end())
      .map(|child| run(nodes, child as usize))
      .sum::<usize>()
  }
  assert_eq!(schema.default_of.len(), schema.inputs.len());
  let mut roots: Vec<u32> = schema
    .default_of
    .iter()
    .copied()
    .filter(|&root| root != NO_DEFAULT)
    .collect();
  assert_eq!(
    roots.len(),
    schema
      .inputs
      .iter()
      .filter(|input| input.default_kind().is_present())
      .count()
  );
  roots.sort_unstable();
  let mut at = 0;
  for &root in &roots {
    assert_eq!(
      root as usize, at,
      "a run starts where the last one ended: {roots:?}"
    );
    at += run(&schema.default_nodes, root as usize);
  }
  assert_eq!(
    at,
    schema.default_nodes.len(),
    "and the runs are every node"
  );
}

/// A bare `@deprecated` takes its definition's default decoded, which the default's literal holds.
#[test]
fn a_bare_reason_is_its_definitions_default_decoded() {
  let schema = Schema::build(&parse(
    "directive @deprecated(reason: String = \"one\u{5c}ttwo \u{5c}u00e9\") on FIELD_DEFINITION
     type Query { a: Int @deprecated }",
  ))
  .expect("a schema");
  let (query, _) = schema.type_by_name(b"Query").expect("Query");
  let reason = schema
    .fields_in_order(query)
    .find(|(field, _)| schema.name(field.name()) == "a")
    .map(|(_, meta)| meta.deprecation().reason())
    .expect("a");
  assert_eq!(schema.text(reason), Some("one\ttwo \u{e9}"));
}

/// `input I { f: T = "abc" }`: one default, whose canonical text is five bytes and whose value,
/// kept in the default tables' strings, is three.
const ABC: &str = "input I { f: T = \"abc\" }";

/// A document whose one description fills four bytes of the arena.
const HELD: &str = "\"held\" scalar S";

/// The arena's length and capacity: what a default that is never walked leaves as it found them.
fn footprint(builder: &SchemaBuilder) -> (usize, usize) {
  (builder.texts.text.len(), builder.texts.text.capacity())
}

/// The default tables' lengths: their nodes, and their strings' bytes.
fn kept(builder: &SchemaBuilder) -> (usize, usize) {
  (builder.defaults.nodes.len(), builder.defaults.strings.len())
}

/// Read through [`SchemaBuilder::document`], a default whose canonical text would carry the arena
/// past its ceiling is refused at that piece, and what it wrote is truncated: the arena's length is
/// as it was, and the tables keep nothing. At a ceiling of four, `ABC`'s five bytes of canonical
/// text do not fit; its value goes to the tables, and is none of the arena's count.
#[test]
fn a_default_past_the_ceiling_is_refused_and_truncated() {
  let document = parse(ABC);
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 4;
  builder.document(&document);
  assert!(
    builder.texts.refused,
    "the build is refused, as for a full arena"
  );
  assert_eq!(
    builder.texts.text.len(),
    0,
    "what the default wrote is gone"
  );
  assert_eq!(kept(&builder), (0, 0), "and the tables keep nothing");

  // The control: at its canonical text's exact size the same default is kept, and the arena holds
  // that text alone.
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 5;
  builder.document(&document);
  assert!(!builder.texts.refused);
  assert_eq!(builder.texts.text, "\"abc\"");
  assert_eq!(builder.defaults.strings, "abc");
  assert_eq!(kept(&builder), (1, 3));
}

/// A default whose canonical text would carry an arena that already holds text past the ceiling
/// is refused at that piece, and the arena is truncated to what it held: `HELD`'s four bytes under
/// a ceiling of eight leave room for four, and `ABC`'s canonical text is five.
#[test]
fn a_default_past_a_filled_arenas_room_is_refused_and_truncated() {
  let held = parse(HELD);
  let document = parse(ABC);
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 8;
  builder.document(&held);
  assert_eq!(builder.texts.text, "held");
  builder.document(&document);
  assert!(
    builder.texts.refused,
    "the build is refused, as for a full arena"
  );
  assert_eq!(builder.texts.text, "held", "what the default wrote is gone");
  assert_eq!(kept(&builder), (0, 0), "and the tables keep nothing");

  // The control: with room for five more, the same default is kept after what the arena held.
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 9;
  builder.document(&held);
  builder.document(&document);
  assert!(!builder.texts.refused);
  assert_eq!(builder.texts.text, "held\"abc\"");
  assert_eq!(kept(&builder), (1, 3));
}

/// The default tables' node limit is asked before a value reserves its slot and its children's.
/// `[1, 2]` is three nodes, its root and two items: past a limit of two it is refused and
/// truncated, and at three it is kept.
#[test]
fn the_node_limit_is_a_price_at_it_and_a_refusal_one_past_it() {
  let document = parse("input I { f: [T] = [1, 2] }");
  let mut builder = SchemaBuilder::new();
  builder.defaults.node_limit = 2;
  builder.document(&document);
  assert!(builder.texts.refused);
  assert_eq!(builder.texts.text.len(), 0);
  assert_eq!(kept(&builder), (0, 0));

  let mut builder = SchemaBuilder::new();
  builder.defaults.node_limit = 3;
  builder.document(&document);
  assert!(!builder.texts.refused);
  assert_eq!(builder.texts.text, "[1, 2]");
  assert_eq!(kept(&builder), (3, 0));
}

/// The string limit is asked before each decoded piece: `ABC`'s value is three bytes, refused
/// past a limit of two, after its root and its opening quote were written, and kept at three.
#[test]
fn the_string_limit_is_a_price_at_it_and_a_refusal_one_past_it() {
  let document = parse(ABC);
  let mut builder = SchemaBuilder::new();
  builder.defaults.string_limit = 2;
  builder.document(&document);
  assert!(builder.texts.refused);
  assert_eq!(builder.texts.text.len(), 0);
  assert_eq!(kept(&builder), (0, 0));

  let mut builder = SchemaBuilder::new();
  builder.defaults.string_limit = 3;
  builder.document(&document);
  assert!(!builder.texts.refused);
  assert_eq!(builder.defaults.strings, "abc");
  assert_eq!(kept(&builder), (1, 3));
}

/// The default tables' two limits are the widths their offsets are written in and what one
/// allocation can hold, whichever is lower: on a 64-bit target the width.
#[test]
fn the_default_limits_are_the_widths_and_the_allocations_they_name() {
  let one_allocation = isize::MAX as usize;
  assert_eq!(
    MAX_DEFAULT_NODES,
    (u32::MAX as usize).min(one_allocation / core::mem::size_of::<Node>())
  );
  assert_eq!(
    MAX_DEFAULT_STRING_BYTES,
    (u32::MAX as usize).min(one_allocation)
  );
  if cfg!(target_pointer_width = "64") {
    assert_eq!(
      (MAX_DEFAULT_NODES, MAX_DEFAULT_STRING_BYTES),
      (u32::MAX as usize, u32::MAX as usize)
    );
  }
}

/// An arena that has already refused has refused the build, which reports that refusal alone, so a
/// default read after it is never walked: the arena's length and capacity are as they were, and
/// the tables are untouched.
#[test]
fn an_arena_that_has_refused_prints_no_default() {
  let mut builder = SchemaBuilder::new();
  assert_eq!(
    builder.texts.admit_within(1, 0),
    None,
    "no room at all, which is the arena four gigabytes in"
  );
  let before = footprint(&builder);
  builder.document(&parse(ABC));
  assert_eq!(
    footprint(&builder),
    before,
    "the arena was neither written nor grown"
  );
  assert_eq!(kept(&builder), (0, 0), "the default was never walked");
}

/// A built-ins' share past the arena's limit is not reserved and refuses nothing: each built-in the
/// build injects is then admitted on its own.
///
/// `usize::MAX` stands for the built-ins' share added to an arena already near what one allocation
/// holds on a 32-bit target, where the unconditional reservation this replaces panicked on a
/// capacity overflow before any built-in was read.
#[test]
fn a_built_in_reservation_that_cannot_be_made_refuses_nothing() {
  let built_ins = BuiltIns {
    text_bytes: usize::MAX,
    ..BuiltIns::parse()
  };
  let mut builder = SchemaBuilder::new();
  builder.document(&parse("type Query { ok: Int }"));
  builder.inject(&built_ins);
  assert!(
    !builder.texts.refused,
    "a reservation not made is not the arena's refusal"
  );
  assert_eq!(
    builder.texts.text.len(),
    BuiltIns::parse().text_bytes,
    "every built-in admitted its own text"
  );
}

/// A built-ins' share past the ceiling is not reserved: the reservation is asked of the ceiling
/// before it is made, and each built-in is then admitted, or refused, on its own.
#[test]
fn a_built_in_share_past_the_ceiling_is_not_reserved() {
  let built_ins = BuiltIns::parse();
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 100;
  builder.document(&parse("type Query { ok: Int }"));
  builder.inject(&built_ins);
  assert!(
    builder.texts.refused,
    "the built-ins' text does not fit under a hundred bytes"
  );
  assert!(
    builder.texts.text.capacity() < built_ins.text_bytes,
    "the share was reserved anyway: {} bytes of capacity",
    builder.texts.text.capacity()
  );
}

/// The default of `ABC`'s one field, read from the parsed document.
fn the_default<'d, 's>(document: &'d TypeSystemDocument<&'s str>) -> &'d ConstInputValue<&'s str> {
  let [TypeSystemDefinitionOrExtension::Definition(described)] = document.definitions() else {
    panic!("one definition")
  };
  let TypeSystemDefinition::Type(TypeDefinition::InputObject(input)) = described.node() else {
    panic!("an input object")
  };
  let [field] = input
    .fields_definition()
    .expect("a field list")
    .input_value_definitions()
  else {
    panic!("one field")
  };
  field.default_value().expect("a default").value()
}

/// Refuses the build through its name arena, as a name past that arena's ceiling does.
fn refuse_names(builder: &mut SchemaBuilder) {
  builder
    .interner
    .intern_within(b"\x01", 0, MAX_ARENA_SYMBOLS);
}

/// Refuses the build through its enum-spelling arena, as a spelling past that arena's ceiling does.
fn refuse_spellings(builder: &mut SchemaBuilder) {
  builder
    .literals
    .intern_within(b"\x01", 0, MAX_ARENA_SYMBOLS);
}

/// A build another arena has refused prints no default: the names' refusal and the enum
/// spellings' are the build's as the text arena's is, and a default asks for all three before it
/// is measured.
#[test]
fn a_build_another_arena_refused_prints_no_default() {
  let document = parse(ABC);
  let value = the_default(&document);
  for refuse in [refuse_names as fn(&mut SchemaBuilder), refuse_spellings] {
    let mut builder = SchemaBuilder::new();
    let subject = builder.interner.intern(b"f");
    refuse(&mut builder);
    assert!(builder.refused());
    assert_eq!(
      builder.print_default(value, subject),
      (Text::NONE, NO_DEFAULT)
    );
    assert_eq!(
      footprint(&builder),
      (0, 0),
      "the arena was neither written nor grown"
    );
    assert_eq!(kept(&builder), (0, 0), "the default was never walked");
  }

  // The control: the same default, in a build nothing has refused, is kept.
  let mut builder = SchemaBuilder::new();
  let subject = builder.interner.intern(b"f");
  let (text, root) = builder.print_default(value, subject);
  assert!(text.is_some() && root != NO_DEFAULT);
  assert_eq!(kept(&builder), (1, 3));
}

/// A build another arena has refused keeps no text: a description read after the refusal costs
/// the text arena nothing.
#[test]
fn a_build_another_arena_refused_keeps_no_text() {
  let document = parse("\"described\" scalar S");
  let [TypeSystemDefinitionOrExtension::Definition(described)] = document.definitions() else {
    panic!("one definition")
  };
  for refuse in [refuse_names as fn(&mut SchemaBuilder), refuse_spellings] {
    let mut builder = SchemaBuilder::new();
    refuse(&mut builder);
    assert_eq!(
      builder.describe(described.description(), Head::Schema),
      Text::NONE
    );
    assert_eq!(
      footprint(&builder),
      (0, 0),
      "the arena was neither written nor grown"
    );
  }

  // The control: a build nothing has refused keeps it.
  let mut builder = SchemaBuilder::new();
  assert!(
    builder
      .describe(described.description(), Head::Schema)
      .is_some()
  );
}

/// A build the text arena has refused interns no more names: the field written before the
/// description that refused is in the name arena, and the field after it is not.
#[test]
fn a_build_the_text_arena_refused_interns_no_more_names() {
  let mut builder = SchemaBuilder::new();
  builder.texts.ceiling = 2;
  builder.document(&parse("type T { \"long\" a: Int b: Int }"));
  assert!(builder.texts.refused);
  assert!(
    builder.interner.lookup(b"a").is_some(),
    "the name before the refusal was interned"
  );
  assert!(
    builder.interner.lookup(b"b").is_none(),
    "the name after it was not"
  );
}

/// A refused build reads no more definitions: a document read after the refusal adds no type, no
/// name, no text and no default.
#[test]
fn a_refused_build_reads_no_more_definitions() {
  let mut builder = SchemaBuilder::new();
  refuse_names(&mut builder);
  let symbols = builder.interner.len();
  builder.document(&parse("\"described\" type Query { ok(a: Int = 1): Int }"));
  assert!(builder.types.is_empty(), "no definition was read");
  assert_eq!(builder.interner.len(), symbols, "no name was interned");
  assert_eq!(footprint(&builder), (0, 0), "no text was kept");
  assert_eq!(kept(&builder), (0, 0), "no default was kept");
}

/// The reason every bare `@deprecated` shares is not copied into a build another arena has
/// refused. The control is the same build with nothing refused, which copies it.
#[test]
fn a_refused_build_copies_no_bare_reason() {
  let copied = |refuse: bool| {
    let mut builder = SchemaBuilder::new();
    builder.document(&parse("type Query { ok: Int @deprecated }"));
    builder.inject_built_ins();
    if refuse {
      refuse_names(&mut builder);
    }
    let before = builder.texts.text.len();
    builder.resolve_bare_deprecations();
    builder.texts.text.len() - before
  };
  assert_eq!(copied(false), "No longer supported".len());
  assert_eq!(copied(true), 0, "a refused build copies nothing");
}

/// A builder holding a wide declared default formats the default tables' shape, and not their
/// contents.
///
/// `SchemaBuilder`'s `Debug` reaches the default tables, and a `Debug` derived on them would print
/// every node and every string, so a default four thousand items wide would render every item. The
/// shape — the node count and the strings' length — renders in a few bytes whatever the width.
#[test]
fn a_wide_default_formats_as_its_shape() {
  fn rendered(width: usize) -> String {
    let items = std::vec!["7"; width].join(", ");
    let sdl = std::format!("type Query {{ ok: Int }}\ninput I {{ f: [Int] = [{items}] }}");
    let mut builder = SchemaBuilder::new();
    builder.document(&parse(&sdl));
    std::format!("{builder:?}")
  }

  let narrow = rendered(1);
  let wide = rendered(4_096);
  assert!(
    wide.len() < narrow.len() + 64,
    "a default four thousand items wide rendered {} bytes more than one an item wide, so the \
     builder printed the literal's contents",
    wide.len().abs_diff(narrow.len())
  );
  assert!(
    wide.contains("DefaultTables { nodes: 4097, strings: 0 }"),
    "the tables still say how large they are: {wide}"
  );
}

/// `Schema::input_field_required_or_defaulted_of` and `Schema::input_field_rank` match declaration
/// order even when symbol order differs, stay empty for schemas without input objects or without
/// required/defaulted fields, and return empty/`None` for non-input types and out-of-range slots.
#[test]
fn input_attention_and_ranks_match_declaration_order() {
  // Schema without input objects allocates neither input-object side table.
  let no_inputs = Schema::build(&parse("type Query { ok: Int }")).expect("no-input schema");
  let (q0, _) = no_inputs.type_by_name(b"Query").expect("Query");
  assert!(
    no_inputs
      .input_field_required_or_defaulted_of(q0)
      .is_empty()
  );
  assert!(no_inputs.input_field_rank(q0, 0).is_none());
  assert!(no_inputs.input_tables.is_none());

  // Schema whose input object has only nullable fields without defaults allocates ranks only.
  let opt_only = Schema::build(&parse(
    "type Seed { c: Int b: Int a: Int }
     type Query { ok: Int }
     input Opt { a: Int b: String c: Boolean }",
  ))
  .expect("opt-only schema");
  let (opt_id, _) = opt_only.type_by_name(b"Opt").expect("Opt");
  let (q1, _) = opt_only.type_by_name(b"Query").expect("Query");
  assert!(
    opt_only
      .input_field_required_or_defaulted_of(opt_id)
      .is_empty()
  );
  let opt_tables = opt_only.input_tables.as_deref().expect("opt has ranks");
  assert!(opt_tables.attention_of.is_empty());
  assert!(opt_tables.attention.is_empty());
  assert!(opt_only.input_field_rank(q1, 0).is_none());
  assert!(opt_only.input_field_rank(opt_id, 3).is_none());
  for (decl_rank, &at_u32) in opt_only.input_field_order_of(opt_id).iter().enumerate() {
    assert_eq!(
      opt_only.input_field_rank(opt_id, at_u32 as usize),
      Some(decl_rank as u32)
    );
  }

  // `Seed` interns the field names in reverse of `Mixed`'s declaration order so `at != rank`.
  let mixed_schema = Schema::build(&parse(
    "type Seed { c_req_def: Int b_def: Int y_opt: Int a_req: Int m_def_null: Int z_opt: Int }
     type Query { ok: Int }
     input Mixed {
       z_opt: Int
       m_def_null: Int = null
       a_req: Int!
       y_opt: String
       b_def: String = \"hi\"
       c_req_def: Int! = 7
     }",
  ))
  .expect("mixed schema");
  let (mixed_id, _) = mixed_schema.type_by_name(b"Mixed").expect("Mixed");
  let (q2, _) = mixed_schema.type_by_name(b"Query").expect("Query");
  assert!(
    mixed_schema
      .input_field_required_or_defaulted_of(q2)
      .is_empty()
  );
  assert!(mixed_schema.input_field_rank(q2, 0).is_none());

  let fields = mixed_schema.input_fields_of(mixed_id);
  let attn_names: Vec<&str> = mixed_schema
    .input_field_required_or_defaulted_of(mixed_id)
    .iter()
    .map(|&at| mixed_schema.name(fields[at as usize].name()))
    .collect();
  assert_eq!(attn_names, ["m_def_null", "a_req", "b_def", "c_req_def"]);

  let order = mixed_schema.input_field_order_of(mixed_id);
  assert_eq!(order.len(), 6);
  for (decl_rank, &at_u32) in order.iter().enumerate() {
    assert_eq!(
      mixed_schema.input_field_rank(mixed_id, at_u32 as usize),
      Some(decl_rank as u32)
    );
  }
  assert!(
    mixed_schema
      .input_field_rank(mixed_id, fields.len())
      .is_none()
  );
}

// ---------------------------------------------------------------------------------------------
// aggregate table row limits
// ---------------------------------------------------------------------------------------------

/// `row_index` and `row_range` accept offsets up to `u32::MAX` and refuse one row past it with
/// `SchemaErrorKind::TooManyNames` without wrapping or panicking.
#[test]
fn row_index_and_row_range_accept_at_u32_max_and_refuse_one_past() {
  assert_eq!(MAX_TABLE_ROWS, u32::MAX);

  assert_eq!(row_index(0, MAX_TABLE_ROWS), Ok(0));
  assert_eq!(
    row_index(u64::from(u32::MAX), MAX_TABLE_ROWS),
    Ok(u32::MAX),
    "u32::MAX is the largest representable row count"
  );

  let past = row_index(u64::from(u32::MAX) + 1, MAX_TABLE_ROWS)
    .expect_err("u32::MAX + 1 must refuse instead of wrapping to 0")
    .into_schema_errors();
  assert_eq!(past.kinds(), std::vec![SchemaErrorKind::TooManyNames]);
  assert_eq!(past.len(), 1);
  assert!(past.is_exhaustive());
  assert_eq!(past.errors()[0].subject(), "schema");

  let max_u64 = row_index(u64::MAX, MAX_TABLE_ROWS).expect_err("u64::MAX must refuse");
  assert_eq!(max_u64, TableLimitExceeded);

  assert_eq!(row_index(10, 10), Ok(10));
  assert_eq!(
    row_index(11, 10).expect_err("one past a reduced limit must refuse"),
    TableLimitExceeded
  );

  let max_usize = u32::MAX as usize;
  assert_eq!(
    row_range(max_usize, 0, MAX_TABLE_ROWS),
    Ok(Range32::new(u32::MAX, u32::MAX))
  );
  assert_eq!(
    row_range(max_usize - 2, 2, MAX_TABLE_ROWS),
    Ok(Range32::new(u32::MAX - 2, u32::MAX))
  );
  assert_eq!(
    row_range(max_usize, 1, MAX_TABLE_ROWS).expect_err("exclusive end u32::MAX + 1 must refuse"),
    TableLimitExceeded
  );
  assert_eq!(
    row_range(max_usize - 2, 3, MAX_TABLE_ROWS).expect_err("group crossing u32::MAX must refuse"),
    TableLimitExceeded
  );
  assert_eq!(
    row_range(usize::MAX, usize::MAX, MAX_TABLE_ROWS)
      .expect_err("saturated addition must refuse rather than overflow"),
    TableLimitExceeded
  );
  assert_eq!(row_range(3, 4, 7), Ok(Range32::new(3, 7)));
  assert_eq!(
    row_range(3, 5, 7).expect_err("group crossing a reduced limit must refuse"),
    TableLimitExceeded
  );
}

/// The implementor prefix sum routes every running total through `row_index`, accepting totals up
/// to `u32::MAX` and refusing `u32::MAX + 1` — including the 65,536 × 65,536 pair count that
/// wrapped to zero in `u32`.
#[test]
fn implementor_prefix_sum_accepts_at_u32_max_and_refuses_overflow() {
  let mut at_max = [0, 1u32 << 31, (1u32 << 31) - 1];
  assert!(
    implementor_prefix_sum(&mut at_max, MAX_TABLE_ROWS).is_ok(),
    "exact u32::MAX total fits"
  );
  assert_eq!(at_max, [0, 1 << 31, u32::MAX]);

  let mut wraps_to_zero = [0, 1u32 << 31, 1u32 << 31];
  let err = implementor_prefix_sum(&mut wraps_to_zero, MAX_TABLE_ROWS)
    .expect_err("2^32 total must refuse rather than wrapping to 0");
  assert_eq!(err, TableLimitExceeded);

  // 65,536 interfaces each implemented by 65,536 objects = 2^32 pairs (smear#304).
  let mut exact_grid = std::vec![65_536u32; 65_537];
  exact_grid[0] = 0;
  exact_grid[65_536] = 65_535;
  assert!(
    implementor_prefix_sum(&mut exact_grid, MAX_TABLE_ROWS).is_ok(),
    "65,535 * 65,536 + 65,535 = u32::MAX fits"
  );
  assert_eq!(exact_grid[65_536], u32::MAX);

  let mut overflow_grid = std::vec![65_536u32; 65_537];
  overflow_grid[0] = 0;
  let err = implementor_prefix_sum(&mut overflow_grid, MAX_TABLE_ROWS)
    .expect_err("65,536 * 65,536 = 2^32 pairs must refuse");
  assert_eq!(err, TableLimitExceeded);

  // Reduced limit boundary.
  let mut small = [0, 2, 3];
  assert!(implementor_prefix_sum(&mut small, 5).is_ok());
  assert_eq!(small, [0, 2, 5]);
  let mut small_past = [0, 2, 3];
  assert_eq!(
    implementor_prefix_sum(&mut small_past, 4)
      .expect_err("one past a reduced implementor limit must refuse"),
    TableLimitExceeded
  );
}

/// Every flat aggregate table in `flatten` — fields, interfaces, union members, enum values,
/// implementor pairs, and all four `inputs` append sites (field arguments, the synthetic `__type`
/// argument, input-object fields, and directive arguments) — accepts at its exact end and refuses
/// one row past it with `SchemaErrorKind::TooManyNames`.
#[test]
fn each_aggregate_table_accepts_at_its_limit_and_refuses_one_row_past() {
  const SDL: &str = "
    type Query {
      lookup(first: Int, second: Int): Search
    }
    input Filter {
      min: Int
      max: Int
    }
    interface Node { id: ID! }
    interface Named { name: String! }
    type Human implements Node & Named { id: ID! name: String! }
    type Droid implements Node { id: ID! }
    union Search = Human | Droid
    enum Episode { NEWHOPE EMPIRE JEDI }
    directive @tag(label: String, level: Int) on FIELD_DEFINITION
  ";
  let doc = parse(SDL);

  let build = |limits: TableLimits| {
    let mut builder = SchemaBuilder::new();
    builder.document(&doc);
    builder.finish_within(limits)
  };

  let schema = build(TableLimits::DEFAULT).expect("baseline schema builds");

  let total_fields = u32::try_from(schema.fields.len()).expect("small fixture");
  let total_inputs = u32::try_from(schema.inputs.len()).expect("small fixture");
  let total_interfaces = u32::try_from(schema.interfaces.len()).expect("small fixture");
  let total_members = u32::try_from(schema.members.len()).expect("small fixture");
  let total_enum_values = u32::try_from(schema.enum_values.len()).expect("small fixture");
  // Human implements Node & Named (2) + Droid implements Node (1); built-ins implement none.
  assert_eq!(total_interfaces, 3);
  // Search = Human | Droid (2); built-ins declare no unions.
  assert_eq!(total_members, 2);
  // Directive arguments sit at the tail of `inputs`, so `total_inputs - 1` hits that site.
  assert!(
    schema
      .directives()
      .iter()
      .any(|directive| directive.args().end() == total_inputs),
    "expected a directive's arguments to end at total_inputs"
  );

  // Pin each of the six aggregate tables at exact acceptance and one-row-past refusal.
  let table_cases: [(&str, TableLimits, TableLimits); 6] = [
    (
      "fields",
      TableLimits {
        fields: total_fields,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        fields: total_fields - 1,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "inputs (directive arguments at tail)",
      TableLimits {
        inputs: total_inputs,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        inputs: total_inputs - 1,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "interfaces",
      TableLimits {
        interfaces: total_interfaces,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        interfaces: total_interfaces - 1,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "members",
      TableLimits {
        members: total_members,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        members: total_members - 1,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "enum_values",
      TableLimits {
        enum_values: total_enum_values,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        enum_values: total_enum_values - 1,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "implementors",
      TableLimits {
        implementors: total_interfaces,
        ..TableLimits::DEFAULT
      },
      TableLimits {
        implementors: total_interfaces - 1,
        ..TableLimits::DEFAULT
      },
    ),
  ];

  for (name, exact, one_short) in table_cases {
    assert!(
      build(exact).is_ok(),
      "{name}: schema must build at its exact row count"
    );
    let err = build(one_short).expect_err("schema one row past the limit must refuse");
    assert_eq!(
      err.kinds(),
      std::vec![SchemaErrorKind::TooManyNames],
      "{name}: expected TooManyNames, got {err}"
    );
  }

  // Pin the other three `inputs` append sites individually by verifying their exact Range32
  // layout in document order:
  //   1. `Query.lookup` field arguments: `[0, 2)`
  //   2. `Query.__type` synthetic `name: String!` argument: `[2, 3)`
  //   3. `Filter` input-object fields: `[3, 5)`
  let (query_id, _) = schema.type_by_name(b"Query").expect("Query exists");
  let lookup_sym = schema.sym(b"lookup").expect("lookup interned");
  let type_sym = schema
    .sym(builtin::TYPE_FIELD.as_bytes())
    .expect("__type interned");
  let lookup_args = schema
    .field(query_id, lookup_sym)
    .expect("Query.lookup exists")
    .args();
  let synthetic_type_args = schema
    .field(query_id, type_sym)
    .expect("Query.__type exists")
    .args();
  let (_, filter_def) = schema.type_by_name(b"Filter").expect("Filter exists");
  let filter_fields = filter_def.fields();

  assert_eq!(lookup_args, Range32::new(0, 2));
  assert_eq!(synthetic_type_args, Range32::new(2, 3));
  assert_eq!(filter_fields, Range32::new(3, 5));

  for (label, limit) in [("synthetic __type argument", 2), ("input-object fields", 4)] {
    let err = build(TableLimits {
      inputs: limit,
      ..TableLimits::DEFAULT
    })
    .expect_err("schema must refuse at this inputs append site");
    assert_eq!(
      err.kinds(),
      std::vec![SchemaErrorKind::TooManyNames],
      "{label}: expected TooManyNames, got {err}"
    );
  }

  // Pin `flatten`'s field-arguments append site on a schema with zero input-object fields so
  // `check_table_limits` lets the build reach `flatten`.
  let field_args_doc = parse("type Query { lookup(first: Int, second: Int): Int }");
  let mut field_args_builder = SchemaBuilder::new();
  field_args_builder.document(&field_args_doc);
  let field_args_err = field_args_builder
    .finish_within(TableLimits {
      inputs: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("field arguments past inputs limit must refuse in flatten");
  assert_eq!(
    field_args_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );
}

/// Pre-validation capacity checks refuse oversized merged fields, input-object fields, enum
/// values, and union members before `validate()` runs, so validation never wraps a merged
/// declaration position or allocates giant validation tables for an over-limit schema.
#[test]
fn pre_validation_table_limits_refuse_before_validate_runs() {
  // Invalid schema with a circular non-null input object: under DEFAULT it reports
  // `CircularNonNullInputField`, while under `inputs: 1` `check_table_limits` refuses before
  // `validate()` runs.
  let cyclic_input = parse("type Query { ok: Int }\ninput Loop { a: Loop! b: Int }");
  let mut baseline = SchemaBuilder::new();
  baseline.document(&cyclic_input);
  let baseline_err = baseline
    .finish()
    .expect_err("cyclic input fails validation");
  assert!(baseline_err.contains_kind(SchemaErrorKind::CircularNonNullInputField));

  let mut capped_input = SchemaBuilder::new();
  capped_input.document(&cyclic_input);
  let capped_input_err = capped_input
    .finish_within(TableLimits {
      inputs: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("over-limit input fields must refuse before validate");
  assert_eq!(
    capped_input_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // Duplicate field on an object: refused by `check_table_limits` before `validate()` runs.
  let dup_field = parse("type Query { a: Int a: Int }");
  let mut capped_fields = SchemaBuilder::new();
  capped_fields.document(&dup_field);
  let capped_fields_err = capped_fields
    .finish_within(TableLimits {
      fields: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("over-limit fields must refuse before validate");
  assert_eq!(
    capped_fields_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // Duplicate enum value: refused by `check_table_limits` before `validate()` runs.
  let dup_enum = parse("type Query { ok: Int }\nenum E { A A }");
  let mut capped_enum = SchemaBuilder::new();
  capped_enum.document(&dup_enum);
  let capped_enum_err = capped_enum
    .finish_within(TableLimits {
      enum_values: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("over-limit enum values must refuse before validate");
  assert_eq!(
    capped_enum_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // Extension merging refuses before growing a type's raw declaration list past its limit.
  let ext_doc = parse("type Query { a: Int }\nextend type Query { b: Int c: Int }");
  let mut capped_ext = SchemaBuilder::new();
  capped_ext.document(&ext_doc);
  let capped_ext_err = capped_ext
    .finish_within(TableLimits {
      fields: 2,
      ..TableLimits::DEFAULT
    })
    .expect_err("merging an extension past the fields limit must refuse");
  assert_eq!(
    capped_ext_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // Direct `extend_within` boundary: accepts at exact cap and refuses one past without modifying
  // the destination vector.
  let mut dst = std::vec![1u32];
  assert!(extend_within(&mut dst, std::vec![2, 3], 3).is_ok());
  assert_eq!(dst, std::vec![1, 2, 3]);
  let err =
    extend_within(&mut dst, std::vec![4], 3).expect_err("extending one past the limit must refuse");
  assert_eq!(err, TableLimitExceeded);
  assert_eq!(dst, std::vec![1, 2, 3]);
}

/// The interface and implementor preflight in `check_table_limits` deduplicates resolved targets,
/// ignores unresolved and self-implementing interface targets, tracks object implementors
/// separately from interface-to-interface edges, and refuses over-limit schemas before `validate`.
#[test]
fn interface_and_implementor_preflight_handles_duplicates_unresolved_and_limits() {
  // Duplicate and unresolved `implements` entries trip the raw fast-path threshold (`3 > 1`),
  // but the distinct resolved count is `1 <= 1`, so `validate()` still runs and reports them.
  let dup_and_missing = parse(
    "interface Node { id: ID! }
     type Query implements Node & Node & Missing { id: ID! }",
  );
  let mut builder = SchemaBuilder::new();
  builder.document(&dup_and_missing);
  let err = builder
    .finish_within(TableLimits {
      interfaces: 1,
      implementors: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("duplicate and missing interfaces fail validation");
  assert!(err.contains_kind(SchemaErrorKind::DuplicateImplementsInterface));
  assert!(err.contains_kind(SchemaErrorKind::UndefinedImplementsInterface));
  assert!(!err.contains_kind(SchemaErrorKind::TooManyNames));

  // A self-implementing interface is stripped by `compute_closures`, so preflight skips it too
  // and lets `validate()` report `SelfImplementingInterface`.
  let self_impl = parse("interface Loop implements Loop { id: ID! }\ntype Query { ok: Int }");
  let mut builder = SchemaBuilder::new();
  builder.document(&self_impl);
  let err = builder
    .finish_within(TableLimits {
      interfaces: 0,
      ..TableLimits::DEFAULT
    })
    .expect_err("self-implementing interface fails validation");
  assert!(err.contains_kind(SchemaErrorKind::SelfImplementingInterface));
  assert!(!err.contains_kind(SchemaErrorKind::TooManyNames));

  // Separate `interfaces` (3: B->A, Human->A, Human->B) and `implementors` (2: Human->A, Human->B)
  // counts on a valid schema.
  let valid = parse(
    "interface A { a: Int }
     interface B implements A { a: Int }
     type Human implements A & B { a: Int }
     type Query { ok: Int }",
  );
  let build_valid = |interfaces: u32, implementors: u32| {
    let mut b = SchemaBuilder::new();
    b.document(&valid);
    b.finish_within(TableLimits {
      interfaces,
      implementors,
      ..TableLimits::DEFAULT
    })
  };
  assert!(build_valid(3, 2).is_ok());
  assert_eq!(
    build_valid(2, 2)
      .expect_err("interfaces past limit must refuse")
      .kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );
  assert_eq!(
    build_valid(3, 1)
      .expect_err("implementors past limit must refuse")
      .kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // Over-limit interfaces or implementors refuse before `validate()` runs (suppressing
  // `DuplicateFieldName`).
  let invalid = parse(
    "interface A { a: Int }
     interface B implements A { a: Int }
     type Bad implements A & B { a: Int a: Int }
     type Query { ok: Int }",
  );
  let mut base = SchemaBuilder::new();
  base.document(&invalid);
  assert!(
    base
      .finish()
      .expect_err("duplicate field fails validation")
      .contains_kind(SchemaErrorKind::DuplicateFieldName)
  );

  for (interfaces, implementors) in [(2, 2), (3, 1)] {
    let mut b = SchemaBuilder::new();
    b.document(&invalid);
    let err = b
      .finish_within(TableLimits {
        interfaces,
        implementors,
        ..TableLimits::DEFAULT
      })
      .expect_err("over-limit implements must refuse before validate");
    assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);
  }
}

/// Bounded field and directive arguments plus synthetic rows (`__typename`, `__schema`, `__type`,
/// and `__type(name:)`) are counted beside declared rows in `check_table_limits` before
/// `validate()` runs, while individually refused argument lists (`Args::Refused`) keep their
/// `TooManyFieldArguments` / `TooManyDirectiveArguments` diagnostics.
#[test]
fn argument_totals_preflight_refuses_before_validate_and_preserves_refused_list_errors() {
  // Count built-in inputs from a minimal schema (`minimal_inputs - 1` declared built-in inputs,
  // split into directive arguments vs field arguments, plus 1 synthetic `__type(name:)` arg).
  let minimal_doc = parse("type Query { ok: Int }");
  let minimal_schema = Schema::build(&minimal_doc).expect("minimal schema builds");
  let minimal_inputs = u32::try_from(minimal_schema.inputs.len()).expect("small fixture");
  let built_in_declared_inputs = minimal_inputs - 1;
  let built_in_directive_args: u32 = minimal_schema
    .directives()
    .iter()
    .map(|directive| directive.args().len())
    .sum();
  let built_in_field_args = built_in_declared_inputs - built_in_directive_args;

  // 1. Bounded field arguments alone exceeding a reduced `inputs` ceiling refuse before
  // `validate()` runs (suppressing `DuplicateFieldName`).
  let field_args_invalid = parse("type Query { a(x: Int, y: Int): Int a: Int }");
  let mut base = SchemaBuilder::new();
  base.document(&field_args_invalid);
  assert!(
    base
      .finish()
      .expect_err("duplicate field fails validation")
      .contains_kind(SchemaErrorKind::DuplicateFieldName)
  );
  let mut capped = SchemaBuilder::new();
  capped.document(&field_args_invalid);
  let err = capped
    .finish_within(TableLimits {
      inputs: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("bounded field arguments past inputs limit must refuse before validate");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 2. Mixed input-object field (1) + field arguments (1 + built-ins) + synthetic `__type(name:)`
  // (1) fit the ceiling, and directive arguments (`@tag(y: Int)` + built-in directives) cross it
  // inside `check_final_row_totals` before `validate()` runs (suppressing `DuplicateFieldName`).
  let mixed_invalid = parse(
    "type Query { a(x: Int): Int a: Int }
     input In { p: Int }
     directive @tag(y: Int) on OBJECT",
  );
  let mut mixed = SchemaBuilder::new();
  mixed.document(&mixed_invalid);
  let err = mixed
    .finish_within(TableLimits {
      inputs: 1 + 1 + built_in_field_args + 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("mixed input fields, field args, and directive args past limit must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 3. An individually over-limit field argument list (`MAX_FIELD_ARGUMENTS + 1`) is `Args::Refused`
  // and contributes 0 in preflight, so `validate()` still reports `TooManyFieldArguments` when all
  // bounded and synthetic inputs fit.
  let wide_args = (0..=MAX_FIELD_ARGUMENTS)
    .map(|i| std::format!("a{i}: Int"))
    .collect::<Vec<_>>()
    .join(", ");
  let refused_list_sdl = std::format!("type Query {{ wide({wide_args}): Int }}");
  let refused_doc = parse(&refused_list_sdl);

  let mut refused_builder = SchemaBuilder::new();
  refused_builder.document(&refused_doc);
  let err = refused_builder
    .finish_within(TableLimits {
      inputs: minimal_inputs,
      ..TableLimits::DEFAULT
    })
    .expect_err("over-wide field argument list must still report TooManyFieldArguments");
  assert!(err.contains_kind(SchemaErrorKind::TooManyFieldArguments));
  assert!(!err.contains_kind(SchemaErrorKind::TooManyNames));

  // 4. Synthetic `__type(name: String!)` pushes a schema whose bounded inputs fill `limits.inputs`
  // over the limit inside `check_table_limits` before `validate()` runs, while one higher accepts.
  let synth_input_doc = parse("type Query { q: Int } input X { f: Int! }");
  let mut synth_exact = SchemaBuilder::new();
  synth_exact.document(&synth_input_doc);
  assert!(
    synth_exact
      .finish_within(TableLimits {
        inputs: minimal_inputs + 1,
        ..TableLimits::DEFAULT
      })
      .is_ok(),
    "exact input total including required field and synthetic __type(name:) must build"
  );

  let mut synth_over = SchemaBuilder::new();
  synth_over.document(&synth_input_doc);
  let synth_err = synth_over
    .finish_within(TableLimits {
      inputs: minimal_inputs,
      ..TableLimits::DEFAULT
    })
    .expect_err("synthetic __type argument pushing past limit must refuse");
  assert_eq!(synth_err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  let synth_input_invalid = parse("type Query { q: Int q: Int } input X { f: Int! }");
  let mut synth_pre_validate = SchemaBuilder::new();
  synth_pre_validate.document(&synth_input_invalid);
  let synth_pre_err = synth_pre_validate
    .finish_within(TableLimits {
      inputs: minimal_inputs,
      ..TableLimits::DEFAULT
    })
    .expect_err("synthetic __type overflow must refuse before validate runs");
  assert_eq!(
    synth_pre_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  // 5. Synthetic meta-fields (`__typename`, `__schema`, `__type`) pushing past `fields` refuse
  // inside `check_table_limits` before `validate()` runs, while exact `minimal_fields` accepts.
  let minimal_fields = u32::try_from(minimal_schema.fields.len()).expect("small fixture");
  let mut exact_fields_builder = SchemaBuilder::new();
  exact_fields_builder.document(&minimal_doc);
  assert!(
    exact_fields_builder
      .finish_within(TableLimits {
        fields: minimal_fields,
        ..TableLimits::DEFAULT
      })
      .is_ok(),
    "exact field total including synthetic meta-fields must build"
  );

  let mut synth_fields_builder = SchemaBuilder::new();
  synth_fields_builder.document(&minimal_doc);
  let synth_fields_err = synth_fields_builder
    .finish_within(TableLimits {
      fields: minimal_fields - 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("synthetic meta-fields pushing past limit must refuse");
  assert_eq!(
    synth_fields_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );

  let synth_fields_invalid = parse("type Query { ok: Int ok: Int }");
  let mut synth_fields_pre_validate = SchemaBuilder::new();
  synth_fields_pre_validate.document(&synth_fields_invalid);
  let synth_fields_pre_err = synth_fields_pre_validate
    .finish_within(TableLimits {
      fields: minimal_fields,
      ..TableLimits::DEFAULT
    })
    .expect_err("synthetic meta-field overflow must refuse before validate runs");
  assert_eq!(
    synth_fields_pre_err.kinds(),
    std::vec![SchemaErrorKind::TooManyNames]
  );
}

/// Individual declaration and extension lists are guarded before `.collect()` via
/// `admit_raw_list`, accepting at the target's exact single-allocation/u32 ceiling and recording a
/// terminal `TooManyNames` refusal one row past it without allocating the destination vector.
#[test]
fn admit_raw_list_accepts_at_ceiling_and_records_terminal_refusal_one_past() {
  fn assert_boundary<T>(limit: u32) {
    let cap = limit.min(max_table_rows(core::mem::size_of::<T>())) as usize;
    let mut builder = SchemaBuilder::new();
    assert!(
      builder.admit_raw_list::<T>(cap, limit),
      "exact cap must be admitted"
    );
    assert!(!builder.table_refused);
    assert!(
      !builder.admit_raw_list::<T>(cap + 1, limit),
      "one past cap must be refused"
    );
    assert!(builder.table_refused);
    assert!(
      !builder.admit_raw_list::<T>(0, limit),
      "refusal must stay terminal for subsequent lists"
    );

    // Terminal refusal: subsequent documents read no definitions, and `finish()` returns
    // `TooManyNames`.
    builder.document(&parse("type Query { ok: Int }"));
    assert!(builder.types.is_empty());
    let err = builder
      .finish()
      .expect_err("table_refused builder must refuse in finish");
    assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);
  }

  assert_boundary::<Located>(MAX_TABLE_ROWS);
  assert_boundary::<RawField>(TableLimits::DEFAULT.fields);
  assert_boundary::<RawInput>(TableLimits::DEFAULT.inputs);
  assert_boundary::<RawEnumValue>(TableLimits::DEFAULT.enum_values);

  // If an arena already refused first, `admit_raw_list` returns `false` without overwriting the
  // arena refusal with `TooManyNames`.
  let located_cap = max_table_rows(core::mem::size_of::<Located>()) as usize;
  let mut arena_first = SchemaBuilder::new();
  refuse_names(&mut arena_first);
  assert!(!arena_first.admit_raw_list::<Located>(located_cap + 1, MAX_TABLE_ROWS));
  assert!(!arena_first.table_refused);
  let err = arena_first
    .finish()
    .expect_err("earlier arena refusal must stay TooManyInternedBytes");
  assert_eq!(
    err.kinds(),
    std::vec![SchemaErrorKind::TooManyInternedBytes]
  );
}

/// Raw-list refusal propagates immediately out of the enclosing definition or extension — including
/// nested field arguments — skipping remaining directives, fields, type/extension registration,
/// and later definitions while returning only `TooManyNames`.
#[test]
fn raw_list_refusal_stops_ingest_immediately_for_enclosing_definition_and_extension() {
  // 1. Over-limit `implements` on an object stops before reading its directives, fields, or
  // subsequent types.
  let mut obj_builder = SchemaBuilder::new();
  obj_builder.raw_list_limit = Some(1);
  obj_builder.document(&parse(
    "type Query implements A & B @skippedDir(x: 1) { skippedField: Int }
     type LaterType { laterField: Int }",
  ));
  assert!(obj_builder.table_refused);
  assert!(obj_builder.types.is_empty());
  assert!(obj_builder.errors.is_empty());
  assert!(obj_builder.interner.lookup(b"skippedDir").is_none());
  assert!(obj_builder.interner.lookup(b"skippedField").is_none());
  assert!(obj_builder.interner.lookup(b"LaterType").is_none());
  let err = obj_builder
    .finish()
    .expect_err("over-limit implements must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 2. Over-limit nested field arguments stop before reading that field's directives, later fields,
  // or subsequent types.
  let mut arg_builder = SchemaBuilder::new();
  arg_builder.raw_list_limit = Some(2);
  arg_builder.document(&parse(
    "type Query {
       first(a: Int, b: Int, c: Int): Int @afterFirst
       second: Int
     }
     type LaterType { laterField: Int }",
  ));
  assert!(arg_builder.table_refused);
  assert!(arg_builder.types.is_empty());
  assert!(arg_builder.errors.is_empty());
  assert!(arg_builder.interner.lookup(b"afterFirst").is_none());
  assert!(arg_builder.interner.lookup(b"second").is_none());
  assert!(arg_builder.interner.lookup(b"LaterType").is_none());
  let err = arg_builder
    .finish()
    .expect_err("over-limit nested field arguments must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 3. Over-limit `members` on a union stops before reading its directives or recording the union.
  let mut union_builder = SchemaBuilder::new();
  union_builder.raw_list_limit = Some(1);
  union_builder.document(&parse(
    "union U @skippedUnionDir = A | B
     type LaterType { laterField: Int }",
  ));
  assert!(union_builder.table_refused);
  assert!(union_builder.types.is_empty());
  assert!(union_builder.interner.lookup(b"skippedUnionDir").is_none());
  assert!(union_builder.interner.lookup(b"LaterType").is_none());
  let err = union_builder
    .finish()
    .expect_err("over-limit union members must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 4. Over-limit extension `implements` stops before reading its directives, fields, or pushing
  // the extension.
  let mut ext_builder = SchemaBuilder::new();
  ext_builder.raw_list_limit = Some(1);
  ext_builder.document(&parse(
    "type Query { ok: Int }
     extend type Query implements A & B @skippedExtDir { skippedExtField: Int }
     type LaterType { laterField: Int }",
  ));
  assert!(ext_builder.table_refused);
  assert_eq!(ext_builder.types.len(), 1);
  assert!(ext_builder.extensions.is_empty());
  assert!(ext_builder.interner.lookup(b"skippedExtDir").is_none());
  assert!(ext_builder.interner.lookup(b"skippedExtField").is_none());
  assert!(ext_builder.interner.lookup(b"LaterType").is_none());
  let err = ext_builder
    .finish()
    .expect_err("over-limit extension implements must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);

  // 5. Over-limit directive arguments stop before reading the directive's own directives or
  // recording the directive.
  let mut dir_builder = SchemaBuilder::new();
  dir_builder.raw_list_limit = Some(1);
  dir_builder.document(&parse(
    "directive @d(a: Int, b: Int) @skippedMeta on OBJECT
     type LaterType { laterField: Int }",
  ));
  assert!(dir_builder.table_refused);
  assert!(dir_builder.directives.is_empty());
  assert!(dir_builder.interner.lookup(b"skippedMeta").is_none());
  assert!(dir_builder.interner.lookup(b"LaterType").is_none());
  let err = dir_builder
    .finish()
    .expect_err("over-limit directive arguments must refuse");
  assert_eq!(err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);
}

/// The #333 witness at a reduced budget: omitted required input-object field diagnostics stop at
/// the budget, mark `SchemaErrors` non-exhaustive, and preserve declaration order.
#[test]
fn omitted_input_fields_stop_at_reduced_budget_and_mark_truncated() {
  use core::fmt::Write as _;

  assert_eq!(
    crate::schema::MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS,
    16_384
  );
  assert_eq!(
    OmittedInputFields::default().ceiling(),
    MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS
  );
  let clamped = OmittedInputFields {
    limit: core::num::NonZeroUsize::new(usize::MAX),
    ..OmittedInputFields::default()
  };
  assert_eq!(clamped.ceiling(), MAX_MISSING_REQUIRED_INPUT_OBJECT_FIELDS);

  let mut sdl = String::from("input Big {\n");
  for i in 0..16 {
    let _ = writeln!(sdl, "  f{i}: Int!");
  }
  sdl.push_str("}\ntype Query { f(xs: [Big!]! = [");
  for i in 0..16 {
    if i > 0 {
      sdl.push_str(", ");
    }
    sdl.push_str("{}");
  }
  sdl.push_str("]): Int }\n");

  let doc = parse(&sdl);
  let mut builder = SchemaBuilder::new();
  builder.omitted_input_fields.limit = core::num::NonZeroUsize::new(10);
  builder.document(&doc);

  let errors = builder
    .finish()
    .expect_err("omitted required input fields must refuse");
  assert!(!errors.is_exhaustive());
  assert_eq!(errors.len(), 10);
  assert!(
    errors
      .to_string()
      .contains("a ceiling stopped the list; more remain")
  );
  for (i, error) in errors.iter().enumerate() {
    assert_eq!(
      error.kind(),
      SchemaErrorKind::MissingRequiredInputObjectField
    );
    assert_eq!(error.owner(), Some("Big"));
    assert_eq!(error.subject(), std::format!("f{i}"));
  }
}

/// Reaching the omitted-field ceiling exactly stays exhaustive — even when followed by complete
/// object literals — and exceeding it by one marks the error list truncated.
#[test]
fn omitted_input_fields_at_exact_budget_stay_exhaustive() {
  let at_budget = parse(
    "input In { a: Int!, b: Int!, c: Int! }
     type Query { f(xs: [In!]! = [{}, {}, { a: 1, b: 2, c: 3 }]): Int }",
  );
  let mut builder = SchemaBuilder::new();
  builder.omitted_input_fields.limit = core::num::NonZeroUsize::new(6);
  builder.document(&at_budget);
  let exact = builder.finish().expect_err("six omissions must refuse");
  assert!(exact.is_exhaustive());
  assert_eq!(exact.len(), 6);

  let over_budget = parse(
    "input In { a: Int!, b: Int!, c: Int! }
     type Query { f(xs: [In!]! = [{}, {}, {}]): Int }",
  );
  let mut builder = SchemaBuilder::new();
  builder.omitted_input_fields.limit = core::num::NonZeroUsize::new(6);
  builder.document(&over_budget);
  let truncated = builder.finish().expect_err("nine omissions must refuse");
  assert!(!truncated.is_exhaustive());
  assert_eq!(truncated.len(), 6);
}

/// A small schema under the shipped ceiling keeps every omitted-field diagnostic as before and
/// stays exhaustive.
#[test]
fn small_schema_keeps_all_omitted_input_field_diagnostics() {
  let doc = parse(
    "input Pair { a: Int!, b: Int!, opt: Int }
     type Query { f(xs: [Pair!]! = [{}, { a: 1 }, {}]): Int }",
  );
  let errors = Schema::build(&doc).expect_err("omitted fields must refuse");
  assert!(errors.is_exhaustive());
  let subjects: Vec<&str> = errors
    .iter()
    .map(|error| {
      assert_eq!(
        error.kind(),
        SchemaErrorKind::MissingRequiredInputObjectField
      );
      assert_eq!(error.owner(), Some("Pair"));
      error.subject()
    })
    .collect();
  assert_eq!(subjects, std::vec!["a", "b", "b", "a", "b"]);
}

/// Explicit `null` values for required fields stay uncharged, written-field checks keep running
/// after omitted-field truncation, and interface budgets remain independent.
#[test]
fn explicit_null_and_other_diagnostics_survive_omitted_field_truncation() {
  let doc = parse(
    "input In { a: Int!, b: Int!, c: Int! }
     interface I { req: Int }
     type Impl implements I { other: Int }
     type Query { f(xs: [In!]! = [{}, { a: null, ghost: 1 }, {}]): Int }",
  );
  let mut builder = SchemaBuilder::new();
  builder.omitted_input_fields.limit = core::num::NonZeroUsize::new(2);
  builder.document(&doc);

  let errors = builder
    .finish()
    .expect_err("omissions, explicit null, undefined field, and missing interface field");
  assert!(!errors.is_exhaustive());

  let summary: Vec<(SchemaErrorKind, Option<&str>, &str)> = errors
    .iter()
    .map(|e| (e.kind(), e.owner(), e.subject()))
    .collect();
  assert_eq!(
    summary,
    std::vec![
      (
        SchemaErrorKind::MissingRequiredInputObjectField,
        Some("In"),
        "a",
      ),
      (
        SchemaErrorKind::MissingRequiredInputObjectField,
        Some("In"),
        "b",
      ),
      (
        SchemaErrorKind::MissingRequiredInputObjectField,
        Some("In"),
        "a",
      ),
      (
        SchemaErrorKind::UndefinedInputObjectField,
        Some("In"),
        "ghost",
      ),
      (SchemaErrorKind::MissingInterfaceField, Some("Impl"), "req"),
    ]
  );
}

/// The omitted-field budget is build-wide across field argument defaults, input-field defaults,
/// directive argument defaults, and applied directive arguments.
#[test]
fn omitted_input_field_budget_spans_all_constant_value_callers() {
  let doc = parse(
    "input In { a: Int!, b: Int! }
     directive @d(x: In = {}) on FIELD_DEFINITION
     input Holder { y: In = {} }
     type Query { f(z: In = {}): Int @d(x: {}) }",
  );
  let mut builder = SchemaBuilder::new();
  builder.omitted_input_fields.limit = core::num::NonZeroUsize::new(6);
  builder.document(&doc);

  let errors = builder
    .finish()
    .expect_err("eight omissions across four callers must truncate at six");
  assert!(!errors.is_exhaustive());
  assert_eq!(errors.len(), 6);
  assert!(
    errors
      .iter()
      .all(|e| e.kind() == SchemaErrorKind::MissingRequiredInputObjectField)
  );
}

/// Duplicate required input-field declarations are deduplicated by name in
/// `collect_required_input_fields`, keeping the first required position so 65,536 duplicate
/// `x: Int!` declarations against 65,536 `{ x: 1 }` literals run in linear work while still
/// reporting every duplicate declaration.
#[test]
fn duplicate_required_input_fields_deduplicate_without_quadratic_close_scan() {
  // Narrow path (<= NARROW_LIST): duplicate required declarations collapse to the first required
  // position while `DuplicateInputFieldName` still fires for each duplicate.
  let narrow = parse(
    "input Narrow { opt: Int, x: Int!, y: Int!, x: Int!, x: Int! }
     type Query { f(v: [Narrow!]! = [{ x: 1, y: 2 }, {}]): Int }",
  );
  let mut narrow_builder = SchemaBuilder::new();
  narrow_builder.document(&narrow);
  narrow_builder.inject_built_ins();
  narrow_builder.resolve_type_refs();
  narrow_builder.collect_required_input_fields();
  let narrow_idx = narrow_builder
    .types
    .iter()
    .position(|ty| narrow_builder.text(ty.name.sym) == "Narrow")
    .expect("Narrow input type");
  assert_eq!(
    narrow_builder.types[narrow_idx].required_input_fields,
    std::vec![1, 2]
  );

  let narrow_errors = Schema::build(&narrow).expect_err("duplicates and omissions must refuse");
  assert!(narrow_errors.is_exhaustive());
  let duplicate_count = narrow_errors
    .iter()
    .filter(|e| e.kind() == SchemaErrorKind::DuplicateInputFieldName && e.subject() == "x")
    .count();
  assert_eq!(duplicate_count, 2);
  let missing_subjects: Vec<&str> = narrow_errors
    .iter()
    .filter(|e| e.kind() == SchemaErrorKind::MissingRequiredInputObjectField)
    .map(SchemaError::subject)
    .collect();
  assert_eq!(missing_subjects, std::vec!["x", "y"]);

  // Wide path (> NARROW_LIST): 65,536 duplicate `x: Int!` declarations against 65,536 `{ x: 1 }`
  // literals (fewer under Miri, still past `NARROW_LIST` to exercise the wide stamp table).
  let count: usize = if cfg!(miri) { NARROW_LIST + 8 } else { 65_536 };
  let mut sdl = String::with_capacity(count * 16 + 128);
  sdl.push_str("input Dup {\n");
  for _ in 0..count {
    sdl.push_str("  x: Int!\n");
  }
  sdl.push_str("}\ntype Query { f(xs: [Dup!]! = [");
  for i in 0..count {
    if i > 0 {
      sdl.push_str(", ");
    }
    sdl.push_str("{ x: 1 }");
  }
  sdl.push_str("]): Int }\n");

  let doc = parse(&sdl);
  let mut builder = SchemaBuilder::new();
  builder.document(&doc);
  let errors = builder
    .finish()
    .expect_err("duplicate required input field declarations must refuse");
  assert!(errors.is_exhaustive());
  assert_eq!(errors.len(), count - 1);
  assert!(
    errors
      .iter()
      .all(|e| e.kind() == SchemaErrorKind::DuplicateInputFieldName && e.subject() == "x")
  );
}

/// `InputObjectTables` (`field_ranks`, `attention`, and their per-type `Range32` offsets) enforce
/// the builder's aggregate row limits at exact acceptance and one-row-past `TooManyNames` refusal,
/// including pre-validation refusal and `extend input` merging.
#[test]
fn input_object_tables_accept_at_limit_and_refuse_one_row_past() {
  const SDL: &str = "
    type Query { ok(a: FilterA, b: FilterB): Int }
    input FilterA { opt1: Int, req1: Int! }
    input FilterB { opt2: String, def1: Int = 1, req2: ID! }
  ";
  let doc = parse(SDL);

  let build = |limits: TableLimits| {
    let mut builder = SchemaBuilder::new();
    builder.document(&doc);
    builder.finish_within(limits)
  };

  // Total input-object fields: 2 (FilterA) + 3 (FilterB) = 5.
  // Total attention entries (non-null or defaulted): 1 (req1) + 2 (def1, req2) = 3.
  let schema = build(TableLimits {
    input_field_ranks: 5,
    input_attention: 3,
    ..TableLimits::DEFAULT
  })
  .expect("schema at exact input_field_ranks and input_attention limits must build");
  let tables = schema
    .input_tables
    .as_ref()
    .expect("schema with input objects builds InputObjectTables");
  assert_eq!(tables.field_ranks.len(), 5);
  assert_eq!(tables.attention.len(), 3);
  let (a_id, _) = schema.type_by_name(b"FilterA").expect("FilterA");
  let (b_id, _) = schema.type_by_name(b"FilterB").expect("FilterB");
  assert_eq!(tables.rank_of[a_id.get() as usize], Range32::new(0, 2));
  assert_eq!(tables.rank_of[b_id.get() as usize], Range32::new(2, 5));
  assert_eq!(tables.attention_of[a_id.get() as usize], Range32::new(0, 1));
  assert_eq!(tables.attention_of[b_id.get() as usize], Range32::new(1, 3));

  for (label, limits) in [
    (
      "input_field_ranks one short",
      TableLimits {
        input_field_ranks: 4,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "input_attention one short",
      TableLimits {
        input_attention: 2,
        ..TableLimits::DEFAULT
      },
    ),
  ] {
    let err = build(limits).expect_err("one row past limit must refuse");
    assert_eq!(
      err.kinds(),
      std::vec![SchemaErrorKind::TooManyNames],
      "{label}: expected TooManyNames, got {err}"
    );
  }

  // Optional fields without defaults do not count toward `input_attention`: a schema with 3
  // optional input fields builds with `input_attention: 0` while refusing at `input_field_ranks: 2`.
  let optional_only = parse("type Query { ok: Int }\ninput Opts { a: Int, b: String, c: ID }");
  let mut opt_ok = SchemaBuilder::new();
  opt_ok.document(&optional_only);
  let opt_schema = opt_ok
    .finish_within(TableLimits {
      input_field_ranks: 3,
      input_attention: 0,
      ..TableLimits::DEFAULT
    })
    .expect("optional-only input object has zero attention entries");
  assert!(
    opt_schema
      .input_tables
      .as_ref()
      .expect("ranks table built")
      .attention
      .is_empty()
  );

  // Pre-validation refusal: over-limit `input_field_ranks` or `input_attention` refuses before
  // `validate()` runs (suppressing `CircularNonNullInputField`), whereas exact limits let
  // `validate()` report the cycle.
  let cyclic = parse("type Query { ok: Int }\ninput Loop { a: Loop!, b: Int = 1, c: Int }");
  let mut at_limit = SchemaBuilder::new();
  at_limit.document(&cyclic);
  let cycle_err = at_limit
    .finish_within(TableLimits {
      input_field_ranks: 3,
      input_attention: 2,
      ..TableLimits::DEFAULT
    })
    .expect_err("cyclic input fails validation");
  assert!(cycle_err.contains_kind(SchemaErrorKind::CircularNonNullInputField));
  assert!(!cycle_err.contains_kind(SchemaErrorKind::TooManyNames));

  for (label, limits) in [
    (
      "pre-validate input_field_ranks",
      TableLimits {
        input_field_ranks: 2,
        ..TableLimits::DEFAULT
      },
    ),
    (
      "pre-validate input_attention",
      TableLimits {
        input_attention: 1,
        ..TableLimits::DEFAULT
      },
    ),
  ] {
    let mut builder = SchemaBuilder::new();
    builder.document(&cyclic);
    let err = builder
      .finish_within(limits)
      .expect_err("over-limit input tables must refuse before validate");
    assert_eq!(
      err.kinds(),
      std::vec![SchemaErrorKind::TooManyNames],
      "{label}: expected TooManyNames, got {err}"
    );
  }

  // `extend input` refuses before merging past `input_field_ranks`.
  let ext_input = parse("type Query { ok: Int }\ninput In { a: Int }\nextend input In { b: Int }");
  let mut ext_ok = SchemaBuilder::new();
  ext_ok.document(&ext_input);
  assert!(
    ext_ok
      .finish_within(TableLimits {
        input_field_ranks: 2,
        ..TableLimits::DEFAULT
      })
      .is_ok()
  );
  let mut ext_over = SchemaBuilder::new();
  ext_over.document(&ext_input);
  let ext_err = ext_over
    .finish_within(TableLimits {
      input_field_ranks: 1,
      ..TableLimits::DEFAULT
    })
    .expect_err("extend input past input_field_ranks must refuse");
  assert_eq!(ext_err.kinds(), std::vec![SchemaErrorKind::TooManyNames]);
}

/// Objects that give the interface's fields other places in their groups, and one type of each kind
/// that has no fields to give a row.
const ROWS_SDL: &str = "
  type Query { zed: Int node: Node pet: Pet mood: Mood at(filter: Filter): Date }
  interface Node { id: ID! name: String }
  type Cat implements Node { lives: Int name: String id: ID! }
  type Dog implements Node { id: ID! good: Boolean aim: Int name: String }
  union Pet = Cat | Dog
  input Filter { name: String id: ID }
  enum Mood { CALM }
  scalar Date";

/// Every field of every type has one row, the rows run from zero with no gap, and each names the
/// definition that `fields_of` holds. An input object's fields are rows of another table, so it has
/// none of these.
#[test]
fn every_field_has_one_row() {
  let schema = Schema::build(&parse(ROWS_SDL)).expect("an ordinary schema");

  let mut rows = std::vec::Vec::new();
  for index in 0..schema.types().len() {
    let id = TypeId::new(index as u32);
    let group = schema.fields_of(id);
    let paired = schema.field_rows(id);
    assert_eq!(paired.len(), group.len());
    for ((row, field), expected) in paired.zip(group) {
      assert!(core::ptr::eq(field, expected));
      let found = schema.field_at(row).expect("the row is a field's");
      assert!(core::ptr::eq(found, expected));
      rows.push(row.get());
    }
  }
  rows.sort_unstable();
  let all: std::vec::Vec<u32> = (0..schema.field_count()).collect();
  assert_eq!(rows, all, "each row is one field's");

  for name in ["Filter", "Mood", "Date"] {
    let (id, _) = schema.type_by_name(name.as_bytes()).expect("declared");
    assert!(schema.fields_of(id).is_empty());
    assert_eq!(schema.field_rows(id).len(), 0, "`{name}` has no fields");
  }
}

/// `field_row` finds, for each type and each name of the schema, what a scan of the type's own rows
/// finds, and nothing where [`Schema::field`] finds nothing.
#[test]
fn a_row_is_found_by_type_and_name() {
  let schema = Schema::build(&parse(ROWS_SDL)).expect("an ordinary schema");

  let mut found = 0;
  for index in 0..schema.types().len() {
    let id = TypeId::new(index as u32);
    for name in (0..schema.symbol_count()).map(Sym::new) {
      let scanned = schema
        .field_rows(id)
        .find(|(_, field)| field.name() == name)
        .map(|(row, _)| row);
      let looked_up = schema.field_row(id, name);
      assert_eq!(looked_up.map(|(row, _)| row), scanned);
      match (looked_up, schema.field(id, name)) {
        (Some((_, field)), Some(expected)) => {
          assert!(core::ptr::eq(field, expected));
          found += 1;
        }
        (None, None) => (),
        (row, field) => panic!("the two lookups disagree: {row:?} and {field:?}"),
      }
    }
  }
  assert_eq!(found, schema.field_count(), "each row was found once");

  for past in [schema.field_count(), u32::MAX] {
    assert!(schema.field_at(FieldRow::new(past)).is_none());
  }
}
