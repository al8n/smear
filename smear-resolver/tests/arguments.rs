//! Structs of arguments in the shape that a build gives them: private fields, what is required in
//! `new`, and a default for everything else. The structs here are what the generator writes for the
//! schema in the comment, without its methods.

use smear_resolver::{
  Arguments, Failure, Fields, Input, Kind, Local, Member, Shape, Shared, Type, Utf8Bytes, Written,
  arguments, enumeration, input,
};

/// Stands for the type of that name that the generator's structs hold.
#[derive(Clone, Debug, Default, PartialEq)]
pub enum Presence<T> {
  #[default]
  Absent,
  Null,
  Value(T),
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Order {
  Newest,
  Oldest,
}

enumeration!(Order = "Order" { Newest = "NEWEST", Oldest = "OLDEST" });

#[derive(Clone, Debug, PartialEq)]
pub struct Range {
  from: Option<i32>,
  to: i32,
}

input!(Range = "Range" { from: "from", to: "to" });

/// A scalar of the schema's own.
#[derive(Clone, Debug, PartialEq)]
pub struct Cursor(u32);

impl<K: Kind> Input<K> for Cursor {
  fn describe() -> Type {
    Type::Named("Cursor")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    let place = match written {
      Written::Text(text) => text.strip_prefix('c').and_then(|place| place.parse().ok()),
      _ => None,
    };
    place.map(Self).ok_or_else(|| written.mismatch("a cursor"))
  }
}

/// ```graphql
/// input Range { from: Int  to: Int! = 100 }
///
/// orders(
///   first: Int! = 10
///   after: Cursor
///   by: Order! = NEWEST
///   tags: [String!]!
///   within: Range! = { from: 1 }
///   near: Range @heap
///   note: String @rust(presence: true)
///   type: String @rust(name: "kind")
///   limit: Int @rust(default: "Some(50)")
/// ): Int!
/// ```
///
/// Whoever reads a request gives an input object its own defaults, so a [`Range`] is read with its
/// `to`.
#[derive(Clone, Debug, PartialEq)]
pub struct UserOrdersArgs {
  first: i32,
  after: Option<Cursor>,
  by: Order,
  tags: Vec<Utf8Bytes>,
  within: Range,
  near: Option<Box<Range>>,
  note: Presence<Utf8Bytes>,
  kind: Option<Utf8Bytes>,
  limit: Option<i32>,
}

impl UserOrdersArgs {
  pub fn new(tags: Vec<Utf8Bytes>) -> Self {
    Self {
      first: 10,
      after: None,
      by: Order::Newest,
      tags,
      within: Range {
        from: Some(1),
        to: 100,
      },
      near: None,
      note: Presence::Absent,
      kind: None,
      limit: Some(50),
    }
  }
}

/// The impl that a build writes beside it.
impl<K: Kind> Arguments<K> for UserOrdersArgs {
  fn describe() -> Vec<Member<K>> {
    vec![
      Member::of::<i32>("first"),
      Member::of::<Option<Cursor>>("after"),
      Member::of::<Order>("by"),
      Member::of::<Vec<Utf8Bytes>>("tags"),
      Member::of::<Range>("within"),
      Member::of::<Option<Box<Range>>>("near"),
      Member::of::<Option<Utf8Bytes>>("note"),
      Member::of::<Option<Utf8Bytes>>("type"),
      Member::of::<Option<i32>>("limit"),
    ]
  }

  fn read(written: &Fields<K>) -> Result<Self, Failure> {
    written.only(&[
      "first", "after", "by", "tags", "within", "near", "note", "type", "limit",
    ])?;
    let start = Self::new(written.get("tags")?);
    Ok(Self {
      first: written.find("first")?.unwrap_or(start.first),
      after: written.find("after")?.unwrap_or(start.after),
      by: written.find("by")?.unwrap_or(start.by),
      tags: start.tags,
      within: written.find("within")?.unwrap_or(start.within),
      near: written.find("near")?.unwrap_or(start.near),
      note: match written.find("note")? {
        None => start.note,
        Some(None) => Presence::Null,
        Some(Some(note)) => Presence::Value(note),
      },
      kind: written.find("type")?.unwrap_or(start.kind),
      limit: written.find("limit")?.unwrap_or(start.limit),
    })
  }
}

fn wrote<K: Kind>(fields: impl IntoIterator<Item = (&'static str, Written<K>)>) -> Fields<K> {
  fields
    .into_iter()
    .map(|(name, written)| (name.into(), written))
    .collect()
}

fn text<K: Kind>(text: &'static str) -> Written<K> {
  Written::Text(text.into())
}

fn tags<K: Kind>() -> (&'static str, Written<K>) {
  ("tags", Written::List([text("new")].into_iter().collect()))
}

fn read<K: Kind>(
  fields: impl IntoIterator<Item = (&'static str, Written<K>)>,
) -> Result<UserOrdersArgs, Failure> {
  Arguments::read(&wrote(fields))
}

fn what_is_left_out_is_as_new_says<K: Kind>() {
  assert_eq!(
    read::<K>([tags()]).unwrap(),
    UserOrdersArgs::new(vec!["new".into()])
  );
}

fn what_is_written_stands<K: Kind>() {
  let range = || Written::Object(wrote([("to", Written::Int(7))]));
  let args = read::<K>([
    tags(),
    ("first", Written::Int(3)),
    ("after", text("c12")),
    ("by", Written::Enum("OLDEST".into())),
    ("within", range()),
    ("near", range()),
    ("note", text("fragile")),
    ("type", text("gift")),
    ("limit", Written::Int(5)),
  ]);
  let args = args.unwrap();
  assert_eq!(
    (args.first, args.after, args.by),
    (3, Some(Cursor(12)), Order::Oldest)
  );
  assert_eq!(
    (args.within, args.near.map(|near| near.to)),
    (Range { from: None, to: 7 }, Some(7))
  );
  assert_eq!(
    (args.note, args.kind.as_deref()),
    (Presence::Value("fragile".into()), Some("gift"))
  );
  assert_eq!(args.limit, Some(5));
}

fn a_null_is_not_what_is_left_out<K: Kind>() {
  let args = read::<K>([tags(), ("note", Written::Null), ("limit", Written::Null)]).unwrap();
  assert_eq!((args.note, args.limit), (Presence::Null, None));
}

fn what_is_wrong_is_said_with_its_way<K: Kind>() {
  let wrong = |fields: Vec<_>| read::<K>(fields).unwrap_err().message().to_owned();
  assert_eq!(wrong(vec![]), "`tags`: expected a list, found null");
  // Read as left out, it would be the default of `first`.
  assert_eq!(
    wrong(vec![tags(), ("frist", Written::Int(3))]),
    "unknown name `frist`"
  );
  assert_eq!(
    wrong(vec![tags(), ("after", text("12"))]),
    "`after`: expected a cursor, found a String"
  );
  assert_eq!(
    wrong(vec![tags(), ("by", Written::Enum("RANDOM".into()))]),
    "`by`: expected a value of `Order`, found RANDOM"
  );
  let range = Written::Object(wrote([("to", Written::Int(3_000_000_000))]));
  assert_eq!(
    wrong(vec![tags(), ("within", range)]),
    "`within`: `to`: expected an Int, found 3000000000"
  );
}

/// An input object of which one key is written, and the enum that a build makes of it.
///
/// ```graphql
/// input Pick @oneOf { byId: Int  byName: String }
/// ```
#[derive(Clone, Debug, PartialEq)]
pub enum Pick {
  ById(i32),
  ByName(Utf8Bytes),
}

impl<K: Kind> Input<K> for Pick {
  fn describe() -> Type {
    Type::Named("Pick")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    let Written::Object(fields) = written else {
      return Err(written.mismatch("an object"));
    };
    let mut keys = fields.iter().map(|(name, _)| name);
    match (keys.next(), keys.next()) {
      (Some("byId"), None) => fields.get("byId").map(Self::ById),
      (Some("byName"), None) => fields.get("byName").map(Self::ByName),
      _ => Err(Failure::new("expected `byId` or `byName`, and one of them")),
    }
  }

  fn shape() -> Shape<K> {
    Shape::object::<Self>([
      Member::of::<Option<i32>>("byId"),
      Member::of::<Option<Utf8Bytes>>("byName"),
    ])
  }
}

fn a_key_says_which_it_is<K: Kind>() {
  let read = |fields: Vec<_>| match <Pick as Input<K>>::read(&Written::Object(wrote(fields))) {
    Ok(pick) => format!("{pick:?}"),
    Err(failure) => failure.message().to_owned(),
  };
  let (id, name) = (|| ("byId", Written::Int(4)), || ("byName", text("tea")));
  assert_eq!(read(vec![id()]), "ById(4)");
  assert_eq!(read(vec![name()]), r#"ByName("tea")"#);
  assert_eq!(
    read(vec![("byId", Written::Null)]),
    "`byId`: expected an Int, found null"
  );
  let one = "expected `byId` or `byName`, and one of them";
  assert_eq!(read(vec![id(), name()]), one);
  assert_eq!(read(vec![id(), ("byColour", Written::Null)]), one);
  assert_eq!(read(vec![]), one);
}

/// A scalar with free keys, which is walked.
#[derive(Clone, Debug, PartialEq)]
pub enum Json {
  Null,
  Bool(bool),
  Number(f64),
  Text(Utf8Bytes),
  List(Vec<Self>),
  Object(Vec<(String, Self)>),
}

impl<K: Kind> Input<K> for Json {
  fn describe() -> Type {
    Type::Named("JSON")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    Ok(match written {
      Written::Null => Self::Null,
      Written::Bool(value) => Self::Bool(*value),
      Written::Int(value) => Self::Number(*value as f64),
      Written::Float(value) => Self::Number(*value),
      Written::Text(text) | Written::Enum(text) => Self::Text(text.clone()),
      Written::List(items) => {
        let items = items.iter().enumerate();
        let items = items.map(|(at, item)| Self::read(item).map_err(|failure| failure.at(at)));
        Self::List(items.collect::<Result<_, _>>()?)
      }
      Written::Object(fields) => {
        let fields = fields.iter().map(|(name, written)| {
          let read = Self::read(written).map_err(|failure| failure.at(name))?;
          Ok((name.to_owned(), read))
        });
        Self::Object(fields.collect::<Result<_, Failure>>()?)
      }
      written => return Err(written.mismatch("JSON")),
    })
  }
}

fn a_scalar_with_free_keys_is_walked<K: Kind + smear_resolver::Holds<u8>>() {
  let read = |last| {
    let list = Written::List([Written::Int(1), last].into_iter().collect());
    Json::read(&Written::<K>::Object(wrote([
      ("b", list),
      ("a", Written::Null),
    ])))
  };
  let list = Json::List(vec![Json::Number(1.0), Json::Bool(true)]);
  let wanted = Json::Object(vec![("b".to_owned(), list), ("a".to_owned(), Json::Null)]);
  assert_eq!(read(Written::Bool(true)).unwrap(), wanted);
  let wrong = read(Written::own(7_u8)).unwrap_err();
  assert_eq!(
    wrong.message(),
    "`b`: `1`: expected JSON, found something else"
  );
}

/// The same by hand, where a default is the schema's and the transport's to give.
#[derive(Debug, PartialEq)]
struct Search {
  words: String,
  first: i32,
  in_order: Option<bool>,
}

arguments!(Search {
  words: "words",
  first: "first",
  in_order: "inOrder"
});

fn a_struct_by_hand<K: Kind>() {
  let read = |fields: Vec<_>| <Search as Arguments<K>>::read(&wrote(fields));
  let found = read(vec![
    ("words", text("tea")),
    ("first", Written::Int(2)),
    ("inOrder", Written::Bool(true)),
  ]);
  let wanted = Search {
    words: "tea".into(),
    first: 2,
    in_order: Some(true),
  };
  assert_eq!(found.unwrap(), wanted);
  assert_eq!(
    read(vec![("words", text("tea")), ("first", Written::Int(2))])
      .unwrap()
      .in_order,
    None
  );
}

macro_rules! in_both_kinds {
  ($($row:ident),+ $(,)?) => {
    mod shared {
      $(#[test] fn $row() { super::$row::<super::Shared>(); })+
    }
    mod local {
      $(#[test] fn $row() { super::$row::<super::Local>(); })+
    }
  };
}

in_both_kinds! {
  what_is_left_out_is_as_new_says,
  what_is_written_stands,
  a_null_is_not_what_is_left_out,
  what_is_wrong_is_said_with_its_way,
  a_struct_by_hand,
  a_key_says_which_it_is,
  a_scalar_with_free_keys_is_walked,
}
