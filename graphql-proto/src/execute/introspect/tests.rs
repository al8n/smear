//! What reading `__type(name:)`'s literal costs: the allocations, and the passes charged for them.
//!
//! `smear/tests/proto_introspection.rs` holds the answers a literal gets, escapes applied and a
//! block string dedented, from outside. What it cannot see is what an answer costs, because both
//! instruments are this crate's own: the counting allocator, which only a `std` build of these
//! tests installs, and the visit ledger's `spent`, which only a test build has.

use smear_compiler::schema::Schema;
use smear_parser::{
  graphql::{
    GraphQL,
    ast::TypeSystemDocument,
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, type_system_document},
  },
  lexer::tokora::{Parse as _, Parser},
};

use super::{Read, literal_type};
use crate::{
  collect::{Visits, byte_units},
  response::allocations,
};

/// A type name longer than thirty-two bytes, so that a `String` grown a byte at a time would
/// reallocate on the way to holding it.
const NAME: &str = "IntrospectionNameLongerThanThirtyTwo";

/// The schema the cases look [`NAME`] up in.
const SDL: &str = "type Query { a: Int } type IntrospectionNameLongerThanThirtyTwo { a: Int }";

/// [`SDL`], built.
fn schema() -> Schema {
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(SDL)
  .expect("the SDL parses");
  Schema::build(&document).expect("the SDL is a schema")
}

/// [`NAME`] as an inline string, delimiters included, that the walk hands out whole.
fn plain() -> String {
  format!("\"{NAME}\"")
}

/// [`NAME`] as an inline string whose every character is a fixed-width escape, so that the walk
/// hands its value out a character, and a piece, at a time.
fn escaped() -> String {
  let mut spelling = String::from("\"");
  for ch in NAME.chars() {
    // `\u{5c}` is the backslash, so this writes the escape the walk reads.
    spelling.push_str(&format!("\u{5c}u{:04X}", u32::from(ch)));
  }
  spelling.push('"');
  spelling
}

/// A name its escapes split is assembled in one allocation, reserved at the length the first walk
/// added up; a name the walk hands out whole is looked up in place, with none.
///
/// [`NAME`] is past thirty-two bytes and its escaped spelling hands it out a byte at a time, so a
/// `String` that grew as the pieces arrived would reallocate on the way and read as more than one.
#[test]
fn an_escaped_name_is_assembled_in_one_allocation() {
  let schema = schema();
  let declared = schema.type_by_name(NAME.as_bytes()).map(|(id, _)| id);
  assert!(declared.is_some(), "the fixture declares `{NAME}`");

  // A spelling, and the allocations reading it may make.
  for (spelling, allowed) in [(plain(), 0), (escaped(), 1)] {
    let mut visits = Visits::new(u32::MAX);
    let before = allocations();
    let read = literal_type(&schema, spelling.as_bytes(), &mut visits);
    let allocated = allocations() - before;
    let Read::Named(found) = read else {
      panic!("`{spelling}` is a name, and the ledger has room to read it")
    };
    assert_eq!(found, declared, "`{spelling}` names the type");
    assert_eq!(
      allocated, allowed,
      "reading `{spelling}` allocated {allocated} times"
    );
  }
}

/// A name is charged one pass over its spelling per walk: one for a name the walk hands out whole,
/// whose lookup rides on that walk, and three for a name it assembles — the walk, the copy, and
/// the lookup of the copy.
#[test]
fn a_name_is_charged_a_pass_per_walk() {
  let schema = schema();

  // A spelling, and the passes over it that reading it is charged.
  for (spelling, passes) in [(plain(), 1), (escaped(), 3)] {
    let mut visits = Visits::new(u32::MAX);
    let read = literal_type(&schema, spelling.as_bytes(), &mut visits);
    assert!(
      matches!(read, Read::Named(Some(_))),
      "`{spelling}` names the type"
    );
    assert_eq!(
      visits.spent(),
      byte_units(spelling.len()) * passes,
      "`{spelling}`"
    );
  }
}

/// An interface's `possibleTypes` charges each bitset word when entered rather than upfront, so a
/// slot refusal on an early implementor does not spend visits on unread trailing words and starve a
/// sibling field.
#[test]
fn possible_types_refusal_does_not_spend_visits_on_unread_words() {
  use core::{fmt::Write as _, num::NonZeroU32};

  use smear_parser::graphql::{ast::ExecutableDocument, syntactic::executable_document};

  use crate::{
    Executor, Kind, Leaf, Limits, Node, Resource, Segment, Values,
    json::{Json, write_response_with},
  };

  struct EmptySpace;

  impl Values for EmptySpace {
    type Value = ();

    fn is_null(&self, _: &()) -> bool {
      false
    }

    fn as_bool(&self, _: &()) -> Option<bool> {
      None
    }

    fn as_str<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }

    fn list_len(&self, _: &()) -> Option<usize> {
      None
    }

    fn list_item(&mut self, _: &(), _: usize) {}

    fn type_name<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }

    fn coerce_leaf(&mut self, (): (), _: Leaf<'_>) -> Option<()> {
      Some(())
    }

    fn variable(&mut self, _: &str) -> Option<()> {
      None
    }
  }

  let mut sdl = String::from(
    "interface I { x: Int @deprecated }\n\
     type A implements I { x: Int @deprecated }\n\
     type Query { i: I }\n",
  );
  for i in 0..260 {
    let _ = writeln!(sdl, "type F{i} {{ x: Int }}");
  }
  let schema_doc = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str(&sdl)
  .expect("fixture SDL parses");
  let schema = Schema::build(&schema_doc).expect("fixture SDL builds");

  let query = r#"{ t: __type(name: "I") { t: possibleTypes { name } fields { name } } }"#;
  let document = Parser::with_parser::<
    GraphqlLexer<'_, str>,
    ExecutableDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(executable_document)
  .parse_str(query)
  .expect("fixture query parses");

  let limits = Limits::new()
    .with_max_response_slots(NonZeroU32::new(4).unwrap())
    .with_max_selection_visits(NonZeroU32::new(24).unwrap());

  let mut space = EmptySpace;
  let mut executor = Executor::with_limits(&schema, &document, limits);
  executor
    .start(&mut space, None, ())
    .expect("introspection query starts");
  assert!(executor.poll_resolve(&mut space).is_none());

  let response = executor.poll_response().expect("response is ready");
  let errors: Vec<_> = response.errors().collect();
  assert_eq!(errors.len(), 1, "expected only the ResponseSlots error");
  assert_eq!(errors[0].kind(), Kind::ExecutorBudget);
  assert_eq!(errors[0].resource(), Some(Resource::ResponseSlots));

  let fields_is_empty_list = match response.data() {
    Node::Object(mut root) => match root.next() {
      Some((_, Node::Object(mut ty))) => ty.any(|(k, v)| {
        if k != Segment::Field("fields") {
          return false;
        }
        match v {
          Node::List(mut items) => items.next().is_none(),
          _ => false,
        }
      }),
      _ => false,
    },
    _ => false,
  };
  assert!(
    fields_is_empty_list,
    "sibling `fields` should resolve to []"
  );

  let mut rendered = String::new();
  write_response_with(&mut rendered, &response, query, |(), json: &mut Json<_>| {
    json.null()
  })
  .expect("response renders to JSON");
  assert!(
    rendered.ends_with(r#","data":{"t":{"t":null,"fields":[]}}}"#),
    "unexpected rendered JSON: {rendered}"
  );
}

/// Repeated `possibleTypes` aliases stop scanning bitset words and allocating slots once
/// `given_back` crosses `max_response_slots`.
#[test]
fn possible_types_aliases_stop_scanning_after_rollback_exhaustion() {
  use core::{fmt::Write as _, num::NonZeroU32};

  use smear_parser::graphql::{ast::ExecutableDocument, syntactic::executable_document};

  use crate::{Executor, Kind, Leaf, Limits, Resource, Values};

  const MAX_SLOTS: u32 = 100;
  const ALIASES: usize = 10;
  const IMPLEMENTORS: usize = 90;
  const PADDING_WORDS: usize = 10;

  struct EmptySpace;

  impl Values for EmptySpace {
    type Value = ();

    fn is_null(&self, _: &()) -> bool {
      false
    }
    fn as_bool(&self, _: &()) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }
    fn list_len(&self, _: &()) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &(), _: usize) {}
    fn type_name<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, (): (), _: Leaf<'_>) -> Option<()> {
      Some(())
    }
    fn variable(&mut self, _: &str) -> Option<()> {
      None
    }
  }

  let run = |padding_words: usize| -> (u64, u32, usize) {
    let mut sdl = String::from("interface I { x: Int }\ntype Query { i: I }\n");
    for i in 0..(padding_words * 64) {
      let _ = writeln!(sdl, "type F{i} {{ x: Int }}");
    }
    for i in 0..IMPLEMENTORS {
      let _ = writeln!(sdl, "type T{i} implements I {{ x: Int }}");
    }
    let schema_doc = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(&sdl)
    .expect("fixture SDL parses");
    let schema = Schema::build(&schema_doc).expect("fixture SDL builds");

    let mut query = String::from(r#"{ __type(name: "I") {"#);
    for i in 0..ALIASES {
      let _ = write!(query, " p{i}: possibleTypes {{ name }}");
    }
    query.push_str(" } }");
    let document = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(executable_document)
    .parse_str(&query)
    .expect("fixture query parses");

    let limits = Limits::new()
      .with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap())
      .with_max_selection_visits(NonZeroU32::new(10_000).unwrap());

    let mut space = EmptySpace;
    let mut executor = Executor::with_limits(&schema, &document, limits);
    executor
      .start(&mut space, None, ())
      .expect("introspection query starts");
    assert!(executor.poll_resolve(&mut space).is_none());

    let given_back = executor.split_ref().1.given_back;
    let visits = executor.split_ref().1.visits.spent();
    let response = executor.poll_response().expect("response is ready");
    let slot_errors = response
      .errors()
      .filter(|err| {
        err.kind() == Kind::ExecutorBudget && err.resource() == Some(Resource::ResponseSlots)
      })
      .count();
    assert_eq!(response.error_count(), ALIASES);
    (given_back, visits, slot_errors)
  };

  let (base_given_back, base_visits, base_errors) = run(0);
  let (padded_given_back, padded_visits, padded_errors) = run(PADDING_WORDS);

  // Root (1) + `__type` (1) + 10 aliases (10) = 12 slots, leaving 88 free.
  // `p0` builds and rolls back 88 (`given_back = 88 <= 100`), `p1` builds and rolls back 88
  // (`given_back = 176 > 100`), and `p2..p9` are refused on entry before scanning bitset words.
  assert_eq!(base_given_back, 176);
  assert_eq!(padded_given_back, 176);
  assert_eq!(base_errors, ALIASES);
  assert_eq!(padded_errors, ALIASES);
  assert_eq!(
    padded_visits - base_visits,
    u32::try_from(2 * PADDING_WORDS).unwrap(),
    "only the first two aliases should scan the leading zero bitset words"
  );
}

/// Generic introspection lists (`fields`, `enumValues`, etc.) also refuse on entry before
/// scanning members once `given_back` exceeds `max_response_slots`.
#[test]
fn generic_introspection_list_aliases_stop_scanning_after_rollback_exhaustion() {
  use core::{fmt::Write as _, num::NonZeroU32};

  use smear_parser::graphql::{ast::ExecutableDocument, syntactic::executable_document};

  use crate::{Executor, Kind, Leaf, Limits, Resource, Values};

  const MAX_SLOTS: u32 = 100;
  const ALIASES: usize = 10;
  const LIVE_FIELDS: usize = 90;
  const DEPRECATED_PREFIX: usize = 20;

  struct EmptySpace;

  impl Values for EmptySpace {
    type Value = ();

    fn is_null(&self, _: &()) -> bool {
      false
    }
    fn as_bool(&self, _: &()) -> Option<bool> {
      None
    }
    fn as_str<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }
    fn list_len(&self, _: &()) -> Option<usize> {
      None
    }
    fn list_item(&mut self, _: &(), _: usize) {}
    fn type_name<'a>(&'a self, _: &'a ()) -> Option<&'a str> {
      None
    }
    fn coerce_leaf(&mut self, (): (), _: Leaf<'_>) -> Option<()> {
      Some(())
    }
    fn variable(&mut self, _: &str) -> Option<()> {
      None
    }
  }

  let run = |deprecated_prefix: usize| -> (u64, u32, usize) {
    let mut sdl = String::from("type Query { b: Big }\ntype Big {\n");
    for i in 0..deprecated_prefix {
      let _ = writeln!(sdl, "  d{i}: Int @deprecated");
    }
    for i in 0..LIVE_FIELDS {
      let _ = writeln!(sdl, "  f{i}: Int");
    }
    sdl.push_str("}\n");
    let schema_doc = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      TypeSystemDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(type_system_document)
    .parse_str(&sdl)
    .expect("fixture SDL parses");
    let schema = Schema::build(&schema_doc).expect("fixture SDL builds");

    let mut query = String::from(r#"{ __type(name: "Big") {"#);
    for i in 0..ALIASES {
      let _ = write!(query, " a{i}: fields {{ name }}");
    }
    query.push_str(" } }");
    let document = Parser::with_parser::<
      GraphqlLexer<'_, str>,
      ExecutableDocument<&str>,
      GraphqlErrors<&str>,
      _,
      GraphQL,
    >(executable_document)
    .parse_str(&query)
    .expect("fixture query parses");

    let limits = Limits::new()
      .with_max_response_slots(NonZeroU32::new(MAX_SLOTS).unwrap())
      .with_max_selection_visits(NonZeroU32::new(10_000).unwrap());

    let mut space = EmptySpace;
    let mut executor = Executor::with_limits(&schema, &document, limits);
    executor
      .start(&mut space, None, ())
      .expect("introspection query starts");
    assert!(executor.poll_resolve(&mut space).is_none());

    let given_back = executor.split_ref().1.given_back;
    let visits = executor.split_ref().1.visits.spent();
    let response = executor.poll_response().expect("response is ready");
    let slot_errors = response
      .errors()
      .filter(|err| {
        err.kind() == Kind::ExecutorBudget && err.resource() == Some(Resource::ResponseSlots)
      })
      .count();
    assert_eq!(response.error_count(), ALIASES);
    (given_back, visits, slot_errors)
  };

  let (base_given_back, base_visits, base_errors) = run(0);
  let (dep_given_back, dep_visits, dep_errors) = run(DEPRECATED_PREFIX);

  assert_eq!(base_given_back, 176);
  assert_eq!(dep_given_back, 176);
  assert_eq!(base_errors, ALIASES);
  assert_eq!(dep_errors, ALIASES);
  assert_eq!(
    dep_visits - base_visits,
    u32::try_from(2 * DEPRECATED_PREFIX).unwrap(),
    "only the first two aliases should scan the leading deprecated fields"
  );
}
