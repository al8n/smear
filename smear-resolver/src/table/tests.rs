use core::{cell::RefCell, fmt};
use std::{
  collections::BTreeMap,
  rc::Rc,
  sync::{Arc, Mutex},
  thread,
};

use super::{
  Answers, Asked, Call, Done, ObjectAnswers, Root, Table, blocking,
  check::{Of, Served, ServedField, ServedInput, ServedType, Way},
  lend, lend_option, level, now, read, root, try_lend, try_read,
};
use crate::{
  Cx, Each, Failure, Fields, Held, Holds, Input, Kind, Level, Local, Object, Output, Resolver,
  Shared, Type, Utf8Bytes, Value, Written, arguments, enumeration, input, object, pin,
  resolver::Everything,
  testing::{block_on, step_back},
};

// ---- the types of a schema

pub struct Money {
  cents: i32,
}

pub struct Product {
  id: Utf8Bytes,
  price: Money,
  stars: Option<i32>,
}

pub struct Review {
  stars: i32,
}

object! { Money = "Money", Product = "Product", Review = "Review" }

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Order {
  Newest,
  Oldest,
}

enumeration!(Order = "Order" { Newest = "NEWEST", Oldest = "OLDEST" });

pub struct Range {
  from: Option<i32>,
  to: i32,
  within: Option<Box<Range>>,
}

input!(Range = "Range" { from: "from", to: "to", within: "within" });

pub struct ReviewsArgs {
  first: i32,
  by: Order,
  range: Option<Range>,
}

arguments!(ReviewsArgs {
  first: "first",
  by: "by",
  range: "range"
});

pub struct First {
  first: i32,
}

arguments!(First { first: "first" });

/// What the build of any kind of program says of what is read off a struct.
fn read_off<R: Resolver, K: Holds<Product> + Holds<Money>>() -> [ObjectAnswers<R, K>; 2] {
  [
    object(
      "Product",
      [
        ("id", read(|product: &Product| product.id.clone())),
        ("price", lend(|product: &Product| &product.price)),
        ("stars", lend(|product: &Product| &product.stars)),
      ],
    ),
    object("Money", [("cents", read(|money: &Money| money.cents))]),
  ]
}

fn reviews(products: Level<'_, Product>, args: &ReviewsArgs, stars: i32) -> Each<Vec<Review>> {
  products.try_map(|product| match &*product.id {
    "none" => Err(Failure::new("nobody knows this product").with_code("NOT_FOUND")),
    _ => Ok((0..args.first).map(|_| Review { stars }).collect()),
  })
}

// ---- futures that move between threads, and a method that may block

mod shared {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &ReviewsArgs,
      cx: Cx<'_, Self>,
    ) -> impl Future<Output = Result<Each<Vec<Review>>, Self::Error>> + Send;

    fn stock(
      &self,
      products: Level<'_, Product>,
      cx: Cx<'_, Self>,
    ) -> Result<Each<i32>, Self::Error>;

    fn picture(
      &self,
      product: &Product,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> Result<Utf8Bytes, Self::Error>;
  }

  pub trait QueryResolver: Resolver {
    fn product(
      &self,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> impl Future<Output = Result<Option<Product>, Self::Error>> + Send;
  }

  /// The lines that a build writes.
  pub fn answers<R>() -> impl Iterator<Item = ObjectAnswers<R>>
  where
    R: QueryResolver + ProductResolver + Send + Sync,
    R::Context: Send + Sync,
  {
    let query = object(
      "Query",
      [(
        "product",
        root(|shop: &R, args: &First, cx| pin(QueryResolver::product(shop, args, cx.wanting()))),
      )],
    );
    let product = object(
      "Product",
      [
        (
          "reviews",
          level(|shop: &R, products, args: &ReviewsArgs, cx| {
            pin(ProductResolver::reviews(shop, products, args, cx.wanting()))
          }),
        ),
        (
          "stock",
          blocking(|shop: &R, products, _: &(), cx| {
            ProductResolver::stock(shop, products, cx.wanting())
          }),
        ),
        (
          "picture",
          now(|shop: &R, product: &Product, args: &First, cx| {
            ProductResolver::picture(shop, product, args, cx.wanting())
          }),
        ),
      ],
    );
    let review = object("Review", [("stars", read(|review: &Review| review.stars))]);
    read_off().into_iter().chain([query, product, review])
  }
}

#[derive(Default)]
struct Shop {
  reported: Mutex<Vec<String>>,
}

impl Resolver for Shop {
  type Context = i32;
  type Error = Failure;

  fn report(&self, _: &i32, field: &str, error: &(dyn core::error::Error + 'static)) {
    self
      .reported
      .lock()
      .unwrap()
      .push(format!("{field}: {error}"));
  }
}

impl shared::QueryResolver for Shop {
  async fn product(&self, args: &First, _: Cx<'_, Self>) -> Result<Option<Product>, Failure> {
    step_back(1).await;
    Ok((args.first > 0).then(|| product("tea")))
  }
}

impl shared::ProductResolver for Shop {
  async fn reviews(
    &self,
    products: Level<'_, Product>,
    args: &ReviewsArgs,
    cx: Cx<'_, Self>,
  ) -> Result<Each<Vec<Review>>, Failure> {
    step_back(1).await;
    let more = args
      .range
      .as_ref()
      .map_or(0, |range| range.to - range.from.unwrap_or(0));
    let nested = args
      .range
      .as_ref()
      .and_then(|range| range.within.as_ref())
      .map_or(0, |range| range.to);
    let stars = match args.by {
      Order::Newest => *cx.context(),
      Order::Oldest => 1,
    };
    Ok(reviews(products, args, stars + more + nested))
  }

  fn stock(&self, products: Level<'_, Product>, _: Cx<'_, Self>) -> Result<Each<i32>, Failure> {
    match products.iter().any(|product| &*product.id == "torn") {
      true => Err(Failure::internal("the disk is gone")),
      false => Ok(products.map(|product| product.price.cents)),
    }
  }

  fn picture(
    &self,
    product: &Product,
    args: &First,
    _: Cx<'_, Self>,
  ) -> Result<Utf8Bytes, Failure> {
    Ok(format!("/{}/{}", product.id, args.first).into())
  }
}

// ---- futures that stay, and none at all

mod local {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &ReviewsArgs,
      cx: Cx<'_, Self>,
    ) -> impl Future<Output = Result<Each<Vec<Review>>, Self::Error>>;
  }

  pub fn answers<R: ProductResolver>() -> impl Iterator<Item = ObjectAnswers<R, Local>> {
    let reviews = level(|shop: &R, products, args: &ReviewsArgs, cx| {
      pin(ProductResolver::reviews(shop, products, args, cx.wanting()))
    });
    read_off()
      .into_iter()
      .chain([object("Product", [("reviews", reviews)])])
  }
}

/// For one core of a server: what it was asked stands in a `RefCell`, and who asks in an `Rc`.
#[derive(Default)]
struct Core {
  asked: RefCell<Vec<Rc<str>>>,
}

impl Resolver for Core {
  type Context = Rc<str>;
  type Error = Failure;
}

impl local::ProductResolver for Core {
  async fn reviews(
    &self,
    products: Level<'_, Product>,
    args: &ReviewsArgs,
    cx: Cx<'_, Self>,
  ) -> Result<Each<Vec<Review>>, Failure> {
    let visitor = Rc::clone(cx.context());
    step_back(1).await;
    self.asked.borrow_mut().push(visitor);
    Ok(reviews(products, args, 4))
  }
}

mod plain {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &ReviewsArgs,
      cx: Cx<'_, Self>,
    ) -> Result<Each<Vec<Review>>, Self::Error>;
  }

  pub fn answers<R: ProductResolver>() -> impl Iterator<Item = ObjectAnswers<R, Local>> {
    let reviews = blocking(|shop: &R, products, args: &ReviewsArgs, cx| {
      ProductResolver::reviews(shop, products, args, cx.wanting())
    });
    read_off()
      .into_iter()
      .chain([object("Product", [("reviews", reviews)])])
  }
}

struct Till {
  stars: RefCell<i32>,
}

impl Resolver for Till {
  type Context = ();
  type Error = Failure;
}

impl plain::ProductResolver for Till {
  fn reviews(
    &self,
    products: Level<'_, Product>,
    args: &ReviewsArgs,
    _: Cx<'_, Self>,
  ) -> Result<Each<Vec<Review>>, Failure> {
    Ok(reviews(products, args, self.stars.replace(9)))
  }
}

// ---- a table by hand, over rows that share a buffer by `Rc` and may not decode

struct Row {
  id: Rc<str>,
  price: Result<Money, &'static str>,
}

object!(Row = "Product");

#[derive(Debug)]
struct Torn(&'static str);

impl fmt::Display for Torn {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl core::error::Error for Torn {}

impl From<Torn> for Failure {
  fn from(torn: Torn) -> Self {
    Self::internal(torn)
  }
}

impl Core {
  async fn of_rows(&self, rows: Level<'_, Row>, args: &First) -> Result<Each<i32>, Failure> {
    Ok(rows.map(|row| self.of_row(row, args.first)).join().await)
  }

  async fn of_row(&self, row: &Row, first: i32) -> Result<i32, Failure> {
    step_back(1).await;
    self.asked.borrow_mut().push(Rc::clone(&row.id));
    match &*row.id {
      "b" => Err(Failure::new("sold out").with_code("GONE")),
      _ => Ok(first),
    }
  }

  /// A field typed by an interface, from the table alone.
  async fn best(&self) -> Result<Object<Local>, Failure> {
    Ok(Object::new(row("best")))
  }
}

fn row(id: &str) -> Row {
  Row {
    id: id.into(),
    price: match id {
      "torn" => Err("the price does not decode"),
      _ => Ok(Money { cents: 250 }),
    },
  }
}

fn by_hand() -> Answers<Core, Local> {
  [
    object(
      "Query",
      [("best", root(|core: &Core, _: &(), _| pin(core.best())))],
    ),
    object(
      "Product",
      [
        ("id", read(|row: &Row| Utf8Bytes::copy_from_str(&row.id))),
        (
          "price",
          try_lend(|row: &Row| row.price.as_ref().map_err(|torn| Torn(torn))),
        ),
        (
          "cents",
          try_read(|row: &Row| {
            row
              .price
              .as_ref()
              .map(|price| price.cents)
              .map_err(|torn| Torn(torn))
          }),
        ),
        (
          "first",
          level(|core: &Core, rows, args: &First, _| pin(core.of_rows(rows, args))),
        ),
      ],
    ),
  ]
  .into_iter()
  .collect()
}

// ---- what a schema holds, in the words of a schema

/// `a: Int!, b: [Order!]`.
fn takes(text: &str) -> Vec<ServedInput> {
  let one = |one: &str| {
    let (name, ty) = one.split_once(": ").unwrap();
    ServedInput {
      name: name.trim().to_owned(),
      ty: ty_of(ty.trim()),
    }
  };
  text
    .split(',')
    .filter(|one| !one.trim().is_empty())
    .map(one)
    .collect()
}

fn ty_of(text: &str) -> ServedType {
  if let Some(text) = text.strip_suffix('!') {
    return ServedType::NonNull(Box::new(ty_of(text)));
  }
  match text
    .strip_prefix('[')
    .and_then(|text| text.strip_suffix(']'))
  {
    Some(item) => ServedType::List(Box::new(ty_of(item))),
    None => ServedType::Named(text.to_owned()),
  }
}

/// A line for each type: `type Product { id: ID!; reviews(first: Int!): [Review!]! }`, `root Query
/// { … }`, `input Range { to: Int! }`, `enum Order { NEWEST OLDEST }`, `union Found = Product
/// Review`, `scalar Cursor`.
fn served(text: &str) -> Served {
  let mut number = 0;
  let mut types = Vec::new();
  for line in text.lines().map(str::trim).filter(|line| !line.is_empty()) {
    let (word, rest) = line.split_once(' ').unwrap();
    let (name, body) = rest.split_once([' ', '=']).unwrap_or((rest, ""));
    let body = body
      .trim()
      .trim_start_matches(['{', '='])
      .trim_end_matches('}')
      .trim();
    let of = match word {
      "type" | "root" => Of::Object {
        is_root: word == "root",
        fields: body
          .split(';')
          .map(|field| {
            let (head, ty) = field.trim().rsplit_once(": ").unwrap();
            let (name, args) = head.split_once('(').unwrap_or((head, ")"));
            number += 1;
            ServedField {
              number: number - 1,
              name: name.to_owned(),
              ty: ty_of(ty),
              takes: takes(args.trim_end_matches(')')),
            }
          })
          .collect(),
      },
      "input" => Of::Input(takes(body)),
      "enum" => Of::Enum(body.split(' ').map(str::to_owned).collect()),
      "union" => Of::Abstract(body.split(' ').map(str::to_owned).collect()),
      _ => Of::Scalar,
    };
    types.push((name.to_owned(), of));
  }
  for name in ["Int", "Float", "String", "Boolean", "ID"] {
    types.push((name.to_owned(), Of::Scalar));
  }
  Served { types }
}

const SHOP: &str = "
  root Query { product(first: Int!): Product; __schema: __Schema!; __typename: String! }
  type Product { id: ID!; price: Money!; stars: Int; reviews(first: Int!, by: Order!, range: \
    Range): [Review!]!; stock: Int!; picture(first: Int!): String!; __typename: String! }
  type Money { cents: Int!; __typename: String! }
  type Review { stars: Int!; __typename: String! }
  type __Schema { types: [__Type!]!; __typename: String! }
  input Range { from: Int, to: Int!, within: Range }
  enum Order { NEWEST OLDEST }
";

fn number(served: &Served, of: &str, field: &str) -> u32 {
  let fields = served.types.iter().find_map(|(name, ty)| match ty {
    Of::Object { fields, .. } if name == of => Some(fields),
    _ => None,
  });
  fields
    .unwrap()
    .iter()
    .find(|one| one.name == field)
    .unwrap()
    .number
}

// ---- asking a table, as a transport does

fn call<R: Resolver, K: Holds<R> + Holds<R::Context>>(
  resolver: &Held<R, K>,
  context: R::Context,
  parents: Vec<Object<K>>,
  written: Fields<K>,
) -> Call<R, K> {
  Call {
    resolver: resolver.clone(),
    context: Held::new(context),
    parents,
    written,
    want: Arc::new(Everything),
    parts: Arc::new(Everything),
  }
}

fn of<K: Kind>(value: impl Output<K>) -> Object<K> {
  match value.into_value() {
    Value::Object(object) => object,
    other => panic!("no object: {other:?}"),
  }
}

fn product(id: &'static str) -> Product {
  Product {
    id: id.into(),
    price: Money { cents: 250 },
    stars: (id == "tea").then_some(5),
  }
}

fn wrote<K: Kind>(fields: impl IntoIterator<Item = (&'static str, Written<K>)>) -> Fields<K> {
  fields
    .into_iter()
    .map(|(name, written)| (name.into(), written))
    .collect()
}

/// What each parent is told, as text.
fn told<K: Kind>(done: Done<K>) -> Vec<String> {
  let one = |answer: Result<Value<K>, Failure>| match answer {
    Ok(Value::List(list)) => {
      let stars = |review| match review {
        Value::Object(review) => Object::get::<Review>(&review).map_or(-1, |review| review.stars),
        _ => -1,
      };
      format!("{:?}", list.iter().map(stars).collect::<Vec<_>>())
    }
    Ok(value) => format!("{value:?}"),
    Err(failure) => format!("{} {:?}", failure.message(), failure.code()),
  };
  done.into_iter().map(one).collect()
}

fn a_range<K: Kind>(to: i64, within: Written<K>) -> Written<K> {
  Written::Object(wrote([("to", Written::Int(to)), ("within", within)]))
}

#[test]
fn a_shared_table_is_answered_on_any_thread() {
  let schema = served(SHOP);
  let table = shared::answers::<Shop>()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  let shop = Held::<_, Shared>::new(Shop::default());
  let written = wrote([
    ("first", Written::Int(2)),
    ("by", Written::Enum("NEWEST".into())),
    ("range", a_range(3, a_range(4, Written::Null))),
  ]);
  let parents = || vec![of(product("tea")), of(product("none")), of(product("cup"))];
  let at = number(&schema, "Product", "reviews");
  assert_eq!(table.asked(at), Some(Asked::Later));
  let later = table.call(at, call(&shop, 5, parents(), written)).unwrap();
  let there = thread::spawn(move || told(block_on(later))).join().unwrap();
  let unknown = "nobody knows this product Some(\"NOT_FOUND\")";
  assert_eq!(there, ["[12, 12]", unknown, "[12, 12]"]);

  // One that blocks is ready when it was polled once, on whichever thread.
  let at = number(&schema, "Product", "stock");
  assert_eq!(table.asked(at), Some(Asked::Blocks));
  let blocks = table
    .call(at, call(&shop, 5, parents(), wrote([])))
    .unwrap();
  assert_eq!(
    thread::spawn(move || told(block_on(blocks)))
      .join()
      .unwrap(),
    ["Int(250)", "Int(250)", "Int(250)"]
  );
  assert!(shop.get().reported.lock().unwrap().is_empty());

  // The whole call fails, and the shop is told once.
  let blocks = table
    .call(
      at,
      call(
        &shop,
        5,
        vec![of(product("tea")), of(product("torn"))],
        wrote([]),
      ),
    )
    .unwrap();
  assert_eq!(
    told(block_on(blocks)),
    ["internal error None", "internal error None"]
  );
  assert_eq!(
    *shop.get().reported.lock().unwrap(),
    ["Product.stock: the disk is gone"]
  );

  let at = number(&schema, "Query", "product");
  let root = |first| {
    let written = wrote([("first", Written::Int(first))]);
    told(block_on(
      table
        .call(at, call(&shop, 5, vec![of_root()], written))
        .unwrap(),
    ))
  };
  assert_eq!(
    (root(1), root(0)),
    (
      vec!["Object(Object(\"Product\"))".to_owned()],
      vec!["Null".to_owned()]
    )
  );
}

fn of_root<K: Holds<Root>>() -> Object<K> {
  Object::named(Held::new(Root), "Query")
}

#[test]
fn a_local_table_is_answered_on_its_own_thread() {
  let schema = served(
    &SHOP
      .replace("stock: Int!; picture(first: Int!): String!; ", "")
      .replace("product(first: Int!): Product; ", ""),
  );
  let written = || {
    wrote([
      ("first", Written::Int(1)),
      ("by", Written::Enum("OLDEST".into())),
    ])
  };
  let at = number(&schema, "Product", "reviews");

  let table = local::answers::<Core>().collect::<Answers<_, _>>();
  let table = table.check(&schema).unwrap_err();
  assert_eq!(
    table.iter().collect::<Vec<_>>(),
    ["nothing answers `Review`"]
  );
  let schema = served(&schema_without_review());
  let table = local::answers::<Core>()
    .collect::<Answers<_, _>>()
    .check(&schema)
    .unwrap();
  let core = Held::<_, Local>::new(Core::default());
  let later = table
    .call(
      at,
      call(&core, "ann".into(), vec![of(product("tea"))], written()),
    )
    .unwrap();
  assert_eq!(told(block_on(later)), ["[4]"]);
  assert_eq!(*core.get().asked.borrow(), ["ann".into()]);

  let table = plain::answers::<Till>()
    .collect::<Answers<_, _>>()
    .check(&schema)
    .unwrap();
  let till = Held::<_, Local>::new(Till {
    stars: RefCell::new(3),
  });
  assert_eq!(table.asked(at), Some(Asked::Blocks));
  let blocks = table
    .call(at, call(&till, (), vec![of(product("tea"))], written()))
    .unwrap();
  assert_eq!(told(block_on(blocks)), ["[3]"]);
}

fn schema_without_review() -> String {
  let text = SHOP
    .replace("stock: Int!; picture(first: Int!): String!; ", "")
    .replace("product(first: Int!): Product; ", "");
  text.replace("  type Review { stars: Int!; __typename: String! }\n", "")
}

fn at_once<R: Resolver, K: Kind>(
  table: &Table<R, K>,
  number: u32,
  resolver: &R,
  context: &R::Context,
  parent: &Object<K>,
  written: Fields<K>,
) -> Result<Value<K>, Failure> {
  assert_eq!(table.asked(number), Some(Asked::AtOnce));
  table.read(number, resolver, parent, &written, Cx::of(context))
}

#[test]
fn a_field_is_read_lent_or_answered_at_once() {
  let schema = served(SHOP);
  let table = shared::answers::<Shop>()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  let shop = Shop::default();
  let tea = of::<Shared>(product("tea"));
  let ask = |field: &str, written| {
    at_once(
      &table,
      number(&schema, "Product", field),
      &shop,
      &1,
      &tea,
      written,
    )
  };
  assert_eq!(
    format!("{:?}", ask("id", wrote([])).unwrap()),
    "Text(\"tea\")"
  );
  assert_eq!(format!("{:?}", ask("stars", wrote([])).unwrap()), "Int(5)");
  assert_eq!(
    format!(
      "{:?}",
      ask("picture", wrote([("first", Written::Int(64))])).unwrap()
    ),
    "Text(\"/tea/64\")"
  );
  let Ok(Value::Object(price)) = ask("price", wrote([])) else {
    panic!("a price");
  };
  assert_eq!(price.get::<Money>().map(|price| price.cents), Some(250));
  // What a client writes amiss is said to it, by the argument's name.
  let failure = ask("picture", wrote([("first", Written::Text("x".into()))])).unwrap_err();
  assert_eq!(
    failure.message(),
    "`first`: expected an Int, found a String"
  );
  let failure = ask("picture", wrote([])).unwrap_err();
  assert_eq!(failure.message(), "`first`: expected an Int, found null");
  // A row that the table was not written for is an error, and never a wrong value.
  let foreign = Object::<Shared>::named(Held::new(Review { stars: 1 }), "Product");
  let failure = at_once(
    &table,
    number(&schema, "Product", "id"),
    &shop,
    &1,
    &foreign,
    wrote([]),
  )
  .unwrap_err();
  assert_eq!(failure.message(), "internal error");
  assert_eq!(shop.reported.lock().unwrap().len(), 1);
}

/// A field that takes nothing is given nothing, whoever calls.
#[test]
fn a_field_without_arguments_takes_no_name() {
  let schema = served("type Product { id: ID!; tried: Int!; cents: Int!; stars: Int; lent: Int! }");
  let answers = object(
    "Product",
    [
      ("id", read(|product: &Product| product.id.clone())),
      (
        "tried",
        try_read(|product: &Product| Ok::<_, Failure>(product.price.cents)),
      ),
      ("cents", lend(|product: &Product| &product.price.cents)),
      (
        "stars",
        lend_option(|product: &Product| product.stars.as_ref()),
      ),
      (
        "lent",
        try_lend(|product: &Product| Ok::<_, Failure>(&product.price.cents)),
      ),
    ],
  );
  let table = [answers]
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&schema)
    .unwrap();
  let shop = Shop::default();
  let tea = of::<Shared>(product("tea"));
  let written = wrote([("frist", Written::Int(1))]);
  for field in ["id", "tried", "cents", "stars", "lent"] {
    let at = number(&schema, "Product", field);
    assert!(at_once(&table, at, &shop, &1, &tea, wrote([])).is_ok());
    let failure = at_once(&table, at, &shop, &1, &tea, written.clone()).unwrap_err();
    assert_eq!(failure.message(), "unknown name `frist`");
  }
}

/// Some fields are of a root's type, as `relay: Query!`. Whatever stands there has no value for the
/// fields of a root.
#[test]
fn a_root_is_asked_for_below_another_field() {
  struct Again;
  object!(Again = "Query");
  static HOUSE: Money = Money { cents: 7 };
  struct Counted(Mutex<i32>);
  impl Resolver for Counted {
    type Context = ();
    type Error = Failure;
  }

  let asked = |shop: &Counted| {
    let mut count = shop.0.lock().unwrap();
    *count += 1;
    *count
  };
  let query = object(
    "Query",
    [
      ("relay", read(|_: &Root| Again)),
      ("house", lend(|_: &Root| &HOUSE)),
      ("gift", lend_option(|_: &Root| Some(&HOUSE))),
      ("tried", try_lend(|_: &Root| Ok::<_, Failure>(&HOUSE))),
      (
        "count",
        root(move |shop: &Counted, _: &(), _| {
          let count = asked(shop);
          pin(async move { Ok::<_, Failure>(count) })
        }),
      ),
      (
        "each",
        blocking(move |shop: &Counted, roots, _: &(), _| {
          Ok::<_, Failure>(Level::map(roots, |_| asked(shop)))
        }),
      ),
    ],
  );
  let schema = served(
    "root Query { relay: Query!; house: Money!; gift: Money; tried: Money!; count: Int!; each: \
      Int! }",
  );
  let table = [query].into_iter().collect::<Answers<_>>().check(&schema);
  let table = table.unwrap();
  let shop = Held::<_, Shared>::new(Counted(Mutex::new(0)));
  let relay = number(&schema, "Query", "relay");
  let relay = |parent: &Object| at_once(&table, relay, shop.get(), &(), parent, wrote([]));
  let Ok(Value::Object(again)) = relay(&of_root()) else {
    panic!("a root");
  };
  assert_eq!(
    (again.name(), again.get::<Again>().is_some()),
    ("Query", true)
  );
  assert!(relay(&again).is_ok());
  // What a root lends is in no row, and there wherever it is asked for.
  for field in ["house", "gift", "tried"] {
    let at = number(&schema, "Query", field);
    for parent in [&of_root(), &again] {
      let lent = at_once(&table, at, shop.get(), &(), parent, wrote([]));
      let Ok(Value::Object(money)) = lent else {
        panic!("{field}: {lent:?}");
      };
      assert_eq!(money.get::<Money>().map(|money| money.cents), Some(7));
    }
  }

  let ask = |field: &str| {
    let at = number(&schema, "Query", field);
    let parents = vec![again.clone(), of_root(), again.clone()];
    told(block_on(
      table.call(at, call(&shop, (), parents, wrote([]))).unwrap(),
    ))
  };
  // One call, whose answer is that of each. A resolver that is given the level says for itself.
  assert_eq!(ask("count"), ["Int(1)", "Int(1)", "Int(1)"]);
  assert_eq!(ask("each"), ["Int(2)", "Int(3)", "Int(4)"]);
}

/// An [`Each`] is made by a level alone, and a resolver can still make a level of its own.
#[test]
fn the_answers_of_another_level_are_refused() {
  let other = |of: usize| {
    let answers = object(
      "Product",
      [(
        "stock",
        blocking(move |_: &Shop, _: Level<'_, Product>, _: &(), _| {
          let others: Vec<&i32> = [1, 2, 3].iter().take(of).collect();
          Ok::<_, Failure>(Level::of(&others).map(|&stock| stock))
        }),
      )],
    );
    let schema = served("type Product { stock: Int! }");
    let table = [answers]
      .into_iter()
      .collect::<Answers<_>>()
      .check(&schema)
      .unwrap();
    let shop = Held::<_, Shared>::new(Shop::default());
    let parents = vec![of_product("tea"), of_product("cup")];
    let told = told(block_on(
      table.call(0, call(&shop, 5, parents, wrote([]))).unwrap(),
    ));
    let reported = shop.get().reported.lock().unwrap().clone();
    (told, reported)
  };
  let refused = (
    vec!["internal error None".to_owned(); 2],
    vec!["Product.stock: an `Each` of another level was answered".to_owned()],
  );
  // One of one is no answer for two, since only a root has one for all, and another level of the
  // same length is refused as well.
  assert_eq!(
    (other(1), other(2), other(3)),
    (refused.clone(), refused.clone(), refused)
  );
}

#[test]
fn a_sorted_copy_of_the_level_is_refused() {
  let answers = object(
    "Product",
    [
      (
        "sorted",
        blocking(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
          let mut sorted: Vec<&Product> = products.iter().collect();
          sorted.sort_by(|a, b| a.id.cmp(&b.id));
          Ok::<_, Failure>(Level::of(&sorted).map(|product| product.id.clone()))
        }),
      ),
      (
        "sortedJoined",
        level(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
          pin(async move {
            let mut sorted: Vec<&Product> = products.iter().collect();
            sorted.sort_by(|a, b| a.id.cmp(&b.id));
            Ok::<_, Failure>(
              Level::of(&sorted)
                .map(|product| {
                  let id = product.id.clone();
                  async move {
                    step_back(1).await;
                    Ok::<_, Failure>(id)
                  }
                })
                .join()
                .await,
            )
          })
        }),
      ),
      (
        "joined",
        level(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
          pin(async move {
            Ok::<_, Failure>(
              products
                .map(|product| {
                  let id = product.id.clone();
                  async move {
                    step_back(1).await;
                    Ok::<_, Failure>(id)
                  }
                })
                .join()
                .await,
            )
          })
        }),
      ),
    ],
  );
  let schema = served("type Product { sorted: String!; sortedJoined: String!; joined: String! }");
  let table = [answers]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  let parents = || vec![of_product("tea"), of_product("cup"), of_product("mug")];
  for field in ["sorted", "sortedJoined"] {
    let shop = Held::<_, Shared>::new(Shop::default());
    let at = number(&schema, "Product", field);
    let done = told(block_on(
      table
        .call(at, call(&shop, 5, parents(), wrote([])))
        .unwrap(),
    ));
    assert_eq!(done, ["internal error None"; 3]);
    assert_eq!(
      *shop.get().reported.lock().unwrap(),
      [format!(
        "Product.{field}: an `Each` of another level was answered"
      )]
    );
  }
  let shop = Held::<_, Shared>::new(Shop::default());
  let at = number(&schema, "Product", "joined");
  let done = told(block_on(
    table
      .call(at, call(&shop, 5, parents(), wrote([])))
      .unwrap(),
  ));
  assert_eq!(done, ["Text(\"tea\")", "Text(\"cup\")", "Text(\"mug\")"]);
  assert!(shop.get().reported.lock().unwrap().is_empty());
}

#[test]
fn a_foreign_level_of_zero_sized_parents_is_refused() {
  struct Tag;
  object!(Tag = "Tag");
  assert_eq!(core::mem::size_of::<Tag>(), 0);
  let answers = object(
    "Tag",
    [
      (
        "foreign",
        blocking(|_: &Shop, _: Level<'_, Tag>, _: &(), _| {
          let other = [&Tag, &Tag];
          Ok::<_, Failure>(Level::of(&other).map(|_| 1_i32))
        }),
      ),
      (
        "own",
        blocking(|_: &Shop, tags: Level<'_, Tag>, _: &(), _| Ok::<_, Failure>(tags.map(|_| 1_i32))),
      ),
    ],
  );
  let schema = served("type Tag { foreign: Int!; own: Int! }");
  let table = [answers]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  let shop = Held::<_, Shared>::new(Shop::default());
  let parents = || vec![of(Tag), of(Tag)];
  let foreign = told(block_on(
    table
      .call(
        number(&schema, "Tag", "foreign"),
        call(&shop, 5, parents(), wrote([])),
      )
      .unwrap(),
  ));
  assert_eq!(foreign, ["internal error None"; 2]);
  assert_eq!(
    *shop.get().reported.lock().unwrap(),
    ["Tag.foreign: an `Each` of another level was answered"]
  );
  let own = told(block_on(
    table
      .call(
        number(&schema, "Tag", "own"),
        call(&shop, 5, parents(), wrote([])),
      )
      .unwrap(),
  ));
  assert_eq!(own, ["Int(1)", "Int(1)"]);
}

#[test]
fn a_foreign_level_on_a_root_field_is_refused() {
  let answers = object(
    "Query",
    [
      (
        "foreignOne",
        blocking(|_: &Shop, _: Level<'_, Root>, _: &(), _| {
          Ok::<_, Failure>(Level::of(&[&Root]).map(|_| 1_i32))
        }),
      ),
      (
        "own",
        blocking(|_: &Shop, roots: Level<'_, Root>, _: &(), _| {
          Ok::<_, Failure>(roots.map(|_| 2_i32))
        }),
      ),
      (
        "single",
        root(|_: &Shop, _: &(), _| pin(async { Ok::<_, Failure>(3_i32) })),
      ),
    ],
  );
  let schema = served("root Query { foreignOne: Int!; own: Int!; single: Int! }");
  let table = [answers]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  for count in [1, 2] {
    let shop = Held::<_, Shared>::new(Shop::default());
    let parents = || vec![of_root(); count];
    let refused = told(block_on(
      table
        .call(
          number(&schema, "Query", "foreignOne"),
          call(&shop, 5, parents(), wrote([])),
        )
        .unwrap(),
    ));
    assert_eq!(refused, vec!["internal error None".to_owned(); count]);
    assert_eq!(
      *shop.get().reported.lock().unwrap(),
      ["Query.foreignOne: an `Each` of another level was answered"]
    );
    let own = told(block_on(
      table
        .call(
          number(&schema, "Query", "own"),
          call(&shop, 5, parents(), wrote([])),
        )
        .unwrap(),
    ));
    assert_eq!(own, vec!["Int(2)".to_owned(); count]);
    let single = told(block_on(
      table
        .call(
          number(&schema, "Query", "single"),
          call(&shop, 5, parents(), wrote([])),
        )
        .unwrap(),
    ));
    assert_eq!(single, vec!["Int(3)".to_owned(); count]);
  }
}

fn of_product(id: &'static str) -> Object {
  of(product(id))
}

/// No call has a level of none: a resolver may divide by its length, and a root's is not asked.
#[test]
fn a_level_of_none_asks_nobody() {
  let asked = Arc::new(Mutex::new(0_usize));
  let count = Arc::clone(&asked);
  let query = object(
    "Query",
    [(
      "write",
      root(move |_: &Shop, _: &(), _| {
        *count.lock().unwrap() += 1;
        pin(async { Ok::<_, Failure>(1) })
      }),
    )],
  );
  let product = object(
    "Product",
    [
      (
        "stock",
        blocking(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
          assert!(!products.is_empty(), "a resolver was given a level of none");
          Ok::<_, Failure>(products.map(|_| 1))
        }),
      ),
      (
        "reviews",
        level(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
          assert!(!products.is_empty(), "a resolver was given a level of none");
          pin(async move { Ok::<_, Failure>(products.map(|_| 1)) })
        }),
      ),
    ],
  );
  let schema = served(
    "root Query { write: Int! }
     type Product { stock: Int!; reviews: Int! }",
  );
  let table = [query, product]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&schema)
    .unwrap();
  let shop = Held::<_, Shared>::new(Shop::default());
  for (of, field) in [
    ("Query", "write"),
    ("Product", "stock"),
    ("Product", "reviews"),
  ] {
    let at = number(&schema, of, field);
    let done = block_on(
      table
        .call(at, call(&shop, 5, Vec::new(), wrote([])))
        .unwrap(),
    );
    assert!(done.is_empty());
  }
  assert_eq!(*asked.lock().unwrap(), 0);
}

/// A getter may lend an `Option` of a reference, where the row holds an `Option`, and where it
/// holds none.
#[test]
fn a_part_that_is_not_there_is_null() {
  struct Shelf {
    prices: Vec<Money>,
  }
  object!(Shelf = "Shelf");
  let answers = || {
    let shelf = object(
      "Shelf",
      [(
        "cheapest",
        lend_option(|shelf: &Shelf| shelf.prices.first()),
      )],
    );
    [shelf].into_iter().collect::<Answers<Shop>>()
  };
  let wrong = answers()
    .check(&served("type Shelf { cheapest: Money! }"))
    .unwrap_err();
  assert_eq!(
    wrong.to_string(),
    "`Shelf.cheapest` is `Money!`, and its answer gives `Money`"
  );
  let table = answers()
    .check(&served("type Shelf { cheapest: Money }"))
    .unwrap();
  let ask = |shelf: &Object| at_once(&table, 0, &Shop::default(), &1, shelf, wrote([]));
  let shelf = |prices: &[i32]| Shelf {
    prices: prices.iter().map(|&cents| Money { cents }).collect(),
  };
  let Ok(Value::Object(price)) = ask(&of(shelf(&[3, 4]))) else {
    panic!("a price");
  };
  assert_eq!(price.get::<Money>().map(|price| price.cents), Some(3));
  assert_eq!(format!("{:?}", ask(&of(shelf(&[]))).unwrap()), "Null");
  // A foreign row is an error, and no `null`.
  let foreign = ask(&Object::named(Held::new(Review { stars: 1 }), "Shelf")).unwrap_err();
  assert_eq!(foreign.message(), "internal error");
}

#[test]
fn a_table_by_hand_reads_rows() {
  let schema = served(
    "root Query { best: Node! }
     union Node = Product
     type Product { id: String!; price: Money!; cents: Int!; first(first: Int!): Int! }
     type Money { cents: Int! }",
  );
  let wrong = by_hand().check(&schema).unwrap_err();
  assert_eq!(wrong.to_string(), "nothing answers `Money`");
  let schema = served(
    "root Query { best: Node! }
     union Node = Product
     type Product { id: String!; price: Money!; cents: Int!; first(first: Int!): Int! }",
  );
  let table = by_hand().check(&schema).unwrap();
  let core = Held::<_, Local>::new(Core::default());
  let rows = vec![of(row("a")), of(row("b"))];
  let at = number(&schema, "Product", "first");
  let done = table
    .call(
      at,
      call(
        &core,
        "ann".into(),
        rows,
        wrote([("first", Written::Int(2))]),
      ),
    )
    .unwrap();
  assert_eq!(told(block_on(done)), ["Int(2)", "sold out Some(\"GONE\")"]);
  let best = table
    .call(
      number(&schema, "Query", "best"),
      call(&core, "ann".into(), vec![of_root()], wrote([])),
    )
    .unwrap();
  assert_eq!(told(block_on(best)), ["Object(Object(\"Product\"))"]);
  for field in ["price", "cents"] {
    let at = number(&schema, "Product", field);
    let torn = at_once(
      &table,
      at,
      core.get(),
      &"ann".into(),
      &of(row("torn")),
      wrote([]),
    )
    .unwrap_err();
    assert_eq!(torn.message(), "internal error");
    assert_eq!(
      torn.cause().map(ToString::to_string).as_deref(),
      Some("the price does not decode")
    );
    assert!(
      at_once(
        &table,
        at,
        core.get(),
        &"ann".into(),
        &of(row("a")),
        wrote([])
      )
      .is_ok()
    );
  }
}

#[test]
fn each_mismatch_is_said_at_once() {
  let schema = served(
    "root Query { product(first: String!): Product; sold: Int! }
     type Product { id: ID!; price: Money!; stars: Int!; weight: Int; reviews(first: Int!, by: \
       Order!, range: Range, after: String): [Review!]; stock: [Int!]!; picture: String! }
     type Money { cents: Float! }
     type Review { star: Int! }
     type Shelf { count: Int! }
     type Till { open: Boolean! }
     input Range { to: Int, upTo: Int, within: Range }
     enum Order { NEWEST RANDOM }",
  );
  let more = object(
    "Product",
    [("stars", read(|product: &Product| product.price.cents))],
  );
  let stray = object(
    "Produce",
    [("id", read(|product: &Product| product.id.clone()))],
  );
  let sold = object("Query", [("sold", read(|_: &Product| 1))]);
  let shelf = object("Shelf", [("count", read(|_: &Root| 1))]);
  let wrong = shared::answers::<Shop>()
    .chain([more, stray, sold, shelf])
    .collect::<Answers<_>>()
    .check(&schema);
  let wrong = wrong.unwrap_err();
  assert_eq!(
    wrong.iter().collect::<Vec<_>>(),
    [
      "`Product.stars` is answered twice",
      "the argument `first` of `Query.product` is `String!`, and it is read as `Int!`",
      "`Query.sold` is read off a parent, and `Query` is a root, which has none",
      "nothing answers `Product.weight`",
      "`Order` has the value `RANDOM`, which `smear_resolver::table::tests::Order` does not read",
      "`Order` has no value `OLDEST`, which `smear_resolver::table::tests::Order` reads",
      "the field `to` of `Range` is `Int`, and it is read as `Int!`",
      "`Range` takes `upTo`, which nothing reads",
      "`Range` has no field `from`",
      "`Product.reviews` takes `after`, which nothing reads",
      "`Product.stock` is `[Int!]!`, and its answer gives `Int!`",
      "`Product.picture` has no argument `first`",
      "nothing answers `Review.star`",
      "the schema has no `Review.stars`",
      "`Shelf.count` is answered as a field of a root, and `Shelf` is none",
      "nothing answers `Till`",
      "the schema has no object type `Produce`",
    ]
  );
}

/// A scalar of the schema's own.
struct Cursor;

impl<K: Kind> Input<K> for Cursor {
  fn describe() -> Type {
    Type::Named("Cursor")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    match written {
      Written::Text(text) if text.starts_with('c') => Ok(Self),
      written => Err(written.mismatch("a cursor")),
    }
  }
}

struct Page {
  after: Option<Vec<Cursor>>,
  owner: Utf8Bytes,
}

arguments!(Page {
  after: "after",
  owner: "owner"
});

#[test]
fn a_scalar_of_the_schema_is_read_before_anything_runs() {
  let schema = served(
    "type Product { from(after: Cursor!): ID!; id(after: [Cursor!], owner: UserName!): ID!; code: \
      Code }
     scalar Cursor
     scalar UserName
     scalar Code",
  );
  let id = now(|_: &Shop, product: &Product, page: &Page, _| {
    let pages = page.after.as_ref().map_or(0, Vec::len);
    Ok::<_, Failure>(Utf8Bytes::from(format!(
      "{}/{pages}/{}",
      product.id, page.owner
    )))
  });
  struct Loose {
    after: Utf8Bytes,
  }
  arguments!(Loose { after: "after" });
  let from = now(|_: &Shop, _: &Product, args: &Loose, _| Ok::<_, Failure>(args.after.clone()));
  let code = read(|product: &Product| product.stars);
  let table = [object(
    "Product",
    [("from", from), ("id", id), ("code", code)],
  )]
  .into_iter()
  .collect::<Answers<_>>();
  let table = table.check(&schema).unwrap();
  let refused = |name, written| {
    table
      .accepts(name, &written)
      .err()
      .map(|failure| failure.message().to_owned())
  };
  assert_eq!(refused("Cursor", Written::Text("c1".into())), None);
  // `from` would read this one, and `id` would not.
  assert_eq!(
    refused("Cursor", Written::Text("1".into())).as_deref(),
    Some("expected a cursor, found a String")
  );
  assert_eq!(
    refused("Cursor", Written::Int(1)).as_deref(),
    Some("expected a String, found 1")
  );
  // One that is held as a type of Rust's is read as that.
  assert_eq!(
    refused("UserName", Written::Int(1)).as_deref(),
    Some("expected a String, found 1")
  );
  // Nobody reads this one.
  assert_eq!(refused("Code", Written::Int(1)), None);
}

/// A row is of one type, so half of these fields would fail for each.
#[test]
fn an_object_is_read_off_one_type() {
  struct Cached(i32);
  let answers = [
    object("Review", [("stars", read(|review: &Review| review.stars))]),
    object(
      "Review",
      [
        ("age", read(|cached: &Cached| cached.0)),
        ("days", read(|cached: &Cached| cached.0)),
      ],
    ),
  ];
  let answers = answers.into_iter().collect::<Answers<Shop>>();
  let wrong = answers.check(&served(
    "type Review { stars: Int!; age: Int!; days: Int! }",
  ));
  assert_eq!(
    wrong.unwrap_err().iter().collect::<Vec<_>>(),
    [
      "`Review.age` is read off `smear_resolver::table::tests::an_object_is_read_off_one_type::\
        Cached`, \
       and `Review.stars` off `smear_resolver::table::tests::Review`",
      "`Review.days` is read off `smear_resolver::table::tests::an_object_is_read_off_one_type::\
        Cached`, \
       and `Review.stars` off `smear_resolver::table::tests::Review`",
    ]
  );
}

/// Two schema object types may share a Rust type behind an interface or a union, and not where a
/// field's type is an object.
#[test]
fn two_objects_of_one_row_stand_behind_an_abstract_type() {
  struct SharedRow {
    id: Utf8Bytes,
    label: Utf8Bytes,
  }
  fn shared_row(id: &'static str, label: &'static str) -> SharedRow {
    SharedRow {
      id: id.into(),
      label: label.into(),
    }
  }
  let objects = || {
    [
      object(
        "Product",
        [
          ("id", read(|row: &SharedRow| row.id.clone())),
          ("name", read(|row: &SharedRow| row.label.clone())),
        ],
      ),
      object(
        "Review",
        [
          ("id", read(|row: &SharedRow| row.id.clone())),
          ("text", read(|row: &SharedRow| row.label.clone())),
        ],
      ),
    ]
  };
  let item = root(|_: &Shop, _: &(), _| {
    pin(async {
      Ok::<_, Failure>(Object::<Shared>::named(
        Held::new(shared_row("p1", "tea")),
        "Product",
      ))
    })
  });
  let abstract_schema = served(
    "root Query { item: Found! }
     union Found = Product Review
     type Product { id: ID!; name: String! }
     type Review { id: ID!; text: String! }",
  );
  let ok = [object("Query", [("item", item)])]
    .into_iter()
    .chain(objects())
    .collect::<Answers<Shop>>()
    .check(&abstract_schema);
  assert!(ok.is_ok());

  let product_field = root(|_: &Shop, _: &(), _| {
    pin(async {
      Ok::<_, Failure>(Object::<Shared>::named(
        Held::new(shared_row("p1", "tea")),
        "Product",
      ))
    })
  });
  let review_field = root(|_: &Shop, _: &(), _| {
    pin(async {
      Ok::<_, Failure>(Object::<Shared>::named(
        Held::new(shared_row("r1", "good")),
        "Review",
      ))
    })
  });
  let concrete_schema = served(
    "root Query { product: Product!; review: Review! }
     type Product { id: ID!; name: String! }
     type Review { id: ID!; text: String! }",
  );
  let wrong = [object(
    "Query",
    [("product", product_field), ("review", review_field)],
  )]
  .into_iter()
  .chain(objects())
  .collect::<Answers<Shop>>()
  .check(&concrete_schema)
  .unwrap_err();
  assert_eq!(
    wrong.iter().collect::<Vec<_>>(),
    [
      "`Query.product` is `Product!`, and its answer gives `<any object>!`",
      "`Query.review` is `Review!`, and its answer gives `<any object>!`",
    ]
  );
}

/// Names that agree, of things that do not.
#[test]
fn what_is_read_is_of_the_kind_that_the_schema_has() {
  struct Loose;
  impl<K: Kind> Input<K> for Loose {
    fn describe() -> Type {
      Type::Named("Range")
    }

    fn read(_: &Written<K>) -> Result<Self, Failure> {
      Ok(Self)
    }
  }
  struct Sorted {
    by: i32,
  }
  input!(Sorted = "Order" { by: "by" });
  struct Asked {
    range: Loose,
    order: Sorted,
  }
  arguments!(Asked {
    range: "range",
    order: "order"
  });
  let count = now(|_: &Shop, _: &Root, args: &Asked, _| {
    let Loose = args.range;
    Ok::<_, Failure>(args.order.by)
  });
  let answers = [object("Query", [("count", count)])];
  let wrong = answers.into_iter().collect::<Answers<_>>().check(&served(
    "root Query { count(range: Range!, order: Order!): Int! }
     input Range { to: Int! }
     enum Order { NEWEST OLDEST }",
  ));
  let of = "smear_resolver::table::tests::what_is_read_is_of_the_kind_that_the_schema_has";
  assert_eq!(
    wrong.unwrap_err().to_string(),
    format!(
      "`Range` is an input object, and `{of}::Loose` does not say which of its fields it reads\n\
       `Order` is an enum, and `{of}::Sorted` reads an input object"
    )
  );

  // A scalar of the schema's own can be written as an object too, and what reads it is asked.
  struct Point {
    x: i32,
  }
  input!(Point = "Point" { x: "x" });
  struct At {
    at: Point,
  }
  arguments!(At { at: "at" });
  let count = now(|_: &Shop, _: &Root, args: &At, _| Ok::<_, Failure>(args.at.x));
  let answers = [object("Query", [("count", count)])];
  let table = answers.into_iter().collect::<Answers<_>>().check(&served(
    "root Query { count(at: Point!): Int! }
     scalar Point",
  ));
  let refused = table
    .unwrap()
    .accepts("Point", &Written::Int(1))
    .unwrap_err();
  assert_eq!(refused.message(), "expected an object, found 1");
}

/// Two types can print alike, and each is compared.
#[test]
fn two_types_of_one_name_are_two() {
  let whole = {
    struct Range {
      from: Option<i32>,
      to: i32,
    }
    input!(Range = "Range" { from: "from", to: "to" });
    struct Asked {
      range: Range,
    }
    arguments!(Asked { range: "range" });
    now(|_: &Shop, _: &Root, args: &Asked, _| {
      Ok::<_, Failure>(args.range.from.unwrap_or(args.range.to))
    })
  };
  let half = {
    struct Range {
      to: i32,
    }
    input!(Range = "Range" { to: "to" });
    struct Asked {
      range: Range,
    }
    arguments!(Asked { range: "range" });
    now(|_: &Shop, _: &Root, args: &Asked, _| Ok::<_, Failure>(args.range.to))
  };
  let answers = [object("Query", [("a", whole), ("b", half)])];
  let wrong = answers.into_iter().collect::<Answers<_>>().check(&served(
    "root Query { a(range: Range!): Int!; b(range: Range!): Int! }
     input Range { from: Int, to: Int! }",
  ));
  assert_eq!(
    wrong.unwrap_err().to_string(),
    "`Range` takes `from`, which nothing reads"
  );
}

#[test]
fn a_name_read_twice_is_refused_for_arguments_and_input_fields() {
  // Via hand-written `Arguments::describe` with two incompatible types on the same name.
  struct DoubledArgs;
  impl<K: Kind> crate::Arguments<K> for DoubledArgs {
    fn describe() -> Vec<crate::Member<K>> {
      vec![
        crate::Member::of::<i32>("n"),
        crate::Member::of::<bool>("n"),
      ]
    }

    fn read(_: &Fields<K>) -> Result<Self, Failure> {
      Ok(Self)
    }
  }
  let via_args = now(|_: &Shop, _: &Root, _: &DoubledArgs, _| Ok::<_, Failure>(0_i32));
  let wrong = [object("Query", [("count", via_args)])]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&served("root Query { count(n: Int!): Int! }"))
    .unwrap_err();
  assert_eq!(
    wrong.to_string(),
    "`Query.count` reads the argument `n` twice"
  );

  // Via hand-written `Shape::object` with two incompatible field types on the same name.
  struct DoubledInput;
  impl<K: Kind> Input<K> for DoubledInput {
    fn describe() -> Type {
      Type::Named("Filter")
    }

    fn read(_: &Written<K>) -> Result<Self, Failure> {
      Ok(Self)
    }

    fn shape() -> crate::Shape<K> {
      crate::Shape::object::<Self>([
        crate::Member::of::<i32>("n"),
        crate::Member::of::<bool>("n"),
      ])
    }
  }
  struct WithFilter {
    filter: DoubledInput,
  }
  arguments!(WithFilter { filter: "filter" });
  let via_input = now(|_: &Shop, _: &Root, args: &WithFilter, _| {
    let DoubledInput = args.filter;
    Ok::<_, Failure>(0_i32)
  });
  let wrong = [object("Query", [("count", via_input)])]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&served(
      "root Query { count(filter: Filter!): Int! }
       input Filter { n: Int! }",
    ))
    .unwrap_err();
  assert_eq!(wrong.to_string(), "`Filter` reads the field `n` twice");

  // Via hand-written `Arguments::describe` (same type repeated, plus repeated unknown name).
  struct HandArgs;
  impl<K: Kind> crate::Arguments<K> for HandArgs {
    fn describe() -> Vec<crate::Member<K>> {
      vec![
        crate::Member::of::<i32>("n"),
        crate::Member::of::<i32>("n"),
        crate::Member::of::<i32>("ghost"),
        crate::Member::of::<i32>("ghost"),
        crate::Member::of::<i32>("ghost"),
      ]
    }

    fn read(_: &Fields<K>) -> Result<Self, Failure> {
      Ok(Self)
    }
  }
  let via_hand_args = now(|_: &Shop, _: &Root, _: &HandArgs, _| Ok::<_, Failure>(1_i32));
  let wrong = [object("Query", [("count", via_hand_args)])]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&served("root Query { count(n: Int!): Int! }"))
    .unwrap_err();
  assert_eq!(
    wrong.iter().collect::<Vec<_>>(),
    [
      "`Query.count` reads the argument `n` twice",
      "`Query.count` reads the argument `ghost` twice",
      "`Query.count` has no argument `ghost`",
    ]
  );

  // Via hand-written `Shape::object`.
  struct HandInput;
  impl<K: Kind> Input<K> for HandInput {
    fn describe() -> Type {
      Type::Named("Filter")
    }

    fn read(_: &Written<K>) -> Result<Self, Failure> {
      Ok(Self)
    }

    fn shape() -> crate::Shape<K> {
      crate::Shape::object::<Self>([crate::Member::of::<i32>("n"), crate::Member::of::<i32>("n")])
    }
  }
  struct WithHandInput {
    filter: HandInput,
  }
  arguments!(WithHandInput { filter: "filter" });
  let via_hand_input = now(|_: &Shop, _: &Root, args: &WithHandInput, _| {
    let HandInput = args.filter;
    Ok::<_, Failure>(1_i32)
  });
  let wrong = [object("Query", [("count", via_hand_input)])]
    .into_iter()
    .collect::<Answers<_>>()
    .check(&served(
      "root Query { count(filter: Filter!): Int! }
       input Filter { n: Int! }",
    ))
    .unwrap_err();
  assert_eq!(wrong.to_string(), "`Filter` reads the field `n` twice");
}

#[test]
fn what_is_answered_is_of_the_kind_that_the_schema_has() {
  struct FakeOrder;
  object!(FakeOrder = "Order");
  struct FakeCursor;
  object!(FakeCursor = "Cursor");
  struct FakeFound;
  object!(FakeFound = "Found");
  #[derive(Clone, Copy)]
  enum FakeProduct {
    A,
  }
  enumeration!(FakeProduct = "Product" { A = "A" });
  enum FakeUnion {
    Item(Product),
  }
  crate::union!(FakeUnion = "Product" { Item(Product) = "Product" });
  struct FakeString;
  object!(FakeString = "String");
  struct FakeInt;
  object!(FakeInt = "Int");
  struct FakeSub;
  object!(FakeSub = "Sub");

  let schema = served(
    "root Query { order: Order!; orders: [Order!]!; cursor: Cursor!; wideCursor: Cursor!; \
       wideFloat: Float!; product: Product!; unionForObject: Product!; foundObj: Found!; \
       foundEnum: Found!; subUnion: Node! }
     enum Order { NEWEST OLDEST }
     scalar Cursor
     type Product { id: ID! }
     type Review { stars: Int! }
     union Sub = Product
     union Found = Product
     union Node = Product Review",
  );
  let answers = [
    object(
      "Query",
      [
        ("order", read(|_: &Root| FakeOrder)),
        ("orders", read(|_: &Root| vec![FakeOrder])),
        ("cursor", read(|_: &Root| FakeCursor)),
        ("wideCursor", read(|_: &Root| FakeString)),
        ("wideFloat", read(|_: &Root| FakeInt)),
        ("product", read(|_: &Root| FakeProduct::A)),
        (
          "unionForObject",
          read(|_: &Root| FakeUnion::Item(product("tea"))),
        ),
        ("foundObj", read(|_: &Root| FakeFound)),
        ("foundEnum", read(|_: &Root| FakeProduct::A)),
        ("subUnion", read(|_: &Root| FakeSub)),
      ],
    ),
    object(
      "Product",
      [("id", read(|product: &Product| product.id.clone()))],
    ),
    object("Review", [("stars", read(|review: &Review| review.stars))]),
  ];
  let wrong = answers
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&schema)
    .unwrap_err();
  assert_eq!(
    wrong.iter().collect::<Vec<_>>(),
    [
      "`Query.order` answers `Order`, which is an enum, and its answer gives an object",
      "`Query.orders` answers `Order`, which is an enum, and its answer gives an object",
      "`Query.cursor` answers `Cursor`, which is a scalar, and its answer gives an object",
      "`Query.wideCursor` answers `String` for `Cursor`, which expects a scalar, and its answer \
        gives an object",
      "`Query.wideFloat` answers `Int` for `Float`, which expects a scalar, and its answer gives \
        an object",
      "`Query.product` answers `Product`, which is an object, and its answer gives an enum",
      "`Query.unionForObject` answers `Product`, which is an object, and its answer gives a union \
        or interface",
      "`Query.foundObj` answers `Found`, which is a union or interface, and its answer gives an \
        object",
      "`Query.foundEnum` answers `Product` for `Found`, which expects an object, and its answer \
        gives an enum",
      "`Query.subUnion` answers `Sub` for `Node`, which expects a union or interface, and its \
        answer gives an object",
    ]
  );

  // Valid kinds (including `union!` for union, `object!` member for union, `Object` for union,
  // `enumeration!` for enum, and hand-written `Output` without a declared kind) stay accepted.
  // Enum values and union members of an answer are not compared.
  #[derive(Clone, Copy)]
  enum WideOrder {
    Random,
  }
  enumeration!(WideOrder = "Order" { Random = "RANDOM" });
  struct HandScalar;
  impl<K: Kind> Output<K> for HandScalar {
    fn describe() -> Type {
      Type::Named("Cursor")
    }

    fn view(_: crate::Lent<'_, Self, K>) -> Value<K> {
      Value::Text("c1".into())
    }

    fn into_value(self) -> Value<K> {
      Value::Text("c1".into())
    }
  }
  enum GoodFound {
    Product(Product),
    Extra(Money),
  }
  crate::union!(GoodFound = "Found" { Product(Product) = "Product", Extra(Money) = "Money" });
  let _ = GoodFound::Extra(Money { cents: 0 });
  let ok_schema = served(
    "root Query { order: Order!; cursor: Cursor!; foundUnion: Found!; foundMember: Found!; \
       foundAny: Found! }
     enum Order { NEWEST OLDEST }
     scalar Cursor
     type Product { id: ID! }
     union Found = Product",
  );
  let ok_answers = [
    object(
      "Query",
      [
        ("order", read(|_: &Root| WideOrder::Random)),
        ("cursor", read(|_: &Root| HandScalar)),
        (
          "foundUnion",
          read(|_: &Root| GoodFound::Product(product("tea"))),
        ),
        ("foundMember", read(|_: &Root| product("tea"))),
        ("foundAny", read(|_: &Root| Object::new(product("tea")))),
      ],
    ),
    object(
      "Product",
      [("id", read(|product: &Product| product.id.clone()))],
    ),
  ];
  assert!(
    ok_answers
      .into_iter()
      .collect::<Answers<Shop>>()
      .check(&ok_schema)
      .is_ok()
  );
}

#[test]
fn explicit_declarations_for_built_in_names_override_scalar_widening() {
  struct IntRow {
    value: Utf8Bytes,
  }
  object!(IntRow = "Int");

  // Explicit `union ID = Int` + `type Int { value: String! }` without scalar `ID` or `Int`.
  let union_id_schema = Served {
    types: vec![
      (
        "Query".to_owned(),
        Of::Object {
          is_root: true,
          fields: vec![ServedField {
            number: 0,
            name: "item".to_owned(),
            ty: ty_of("ID!"),
            takes: Vec::new(),
          }],
        },
      ),
      ("ID".to_owned(), Of::Abstract(vec!["Int".to_owned()])),
      (
        "Int".to_owned(),
        Of::Object {
          is_root: false,
          fields: vec![ServedField {
            number: 1,
            name: "value".to_owned(),
            ty: ty_of("String!"),
            takes: Vec::new(),
          }],
        },
      ),
      ("String".to_owned(), Of::Scalar),
    ],
  };
  let int_row_object = || object("Int", [("value", read(|row: &IntRow| row.value.clone()))]);
  // Member object `object!(IntRow = "Int")` is accepted for `union ID = Int`.
  assert!(
    [
      object(
        "Query",
        [("item", read(|_: &Root| IntRow { value: "x".into() }))],
      ),
      int_row_object(),
    ]
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&union_id_schema)
    .is_ok()
  );
  // Scalar `i32` (`Int` scalar) is rejected for `union ID = Int`.
  let wrong_scalar = [
    object("Query", [("item", read(|_: &Root| 1_i32))]),
    int_row_object(),
  ]
  .into_iter()
  .collect::<Answers<Shop>>()
  .check(&union_id_schema)
  .unwrap_err();
  assert_eq!(
    wrong_scalar.to_string(),
    "`Query.item` answers `Int` for `ID`, which expects an object, and its answer gives a scalar"
  );
  // Scalar `Utf8Bytes` (`String`) is not a member of `union ID = Int`.
  let wrong_string = [
    object("Query", [("item", read(|_: &Root| Utf8Bytes::from("id")))]),
    int_row_object(),
  ]
  .into_iter()
  .collect::<Answers<Shop>>()
  .check(&union_id_schema)
  .unwrap_err();
  assert_eq!(
    wrong_string.to_string(),
    "`Query.item` is `ID!`, and its answer gives `String!`"
  );

  // Explicit `enum ID { A }` rejects `i32`/`String` answers and `String` argument readers, while
  // accepting `enumeration!(IdEnum = "ID" { A = "A" })`.
  #[derive(Clone, Copy)]
  enum IdEnum {
    A,
  }
  enumeration!(IdEnum = "ID" { A = "A" });
  struct StringArg {
    id: Utf8Bytes,
  }
  arguments!(StringArg { id: "id" });
  let enum_id_schema = Served {
    types: vec![
      (
        "Query".to_owned(),
        Of::Object {
          is_root: true,
          fields: vec![
            ServedField {
              number: 0,
              name: "item".to_owned(),
              ty: ty_of("ID!"),
              takes: Vec::new(),
            },
            ServedField {
              number: 1,
              name: "byId".to_owned(),
              ty: ty_of("ID!"),
              takes: vec![ServedInput {
                name: "id".to_owned(),
                ty: ty_of("ID!"),
              }],
            },
          ],
        },
      ),
      ("ID".to_owned(), Of::Enum(vec!["A".to_owned()])),
    ],
  };
  let wrong_enum = [object(
    "Query",
    [
      ("item", read(|_: &Root| 1_i32)),
      (
        "byId",
        now(|_: &Shop, _: &Root, args: &StringArg, _| Ok::<_, Failure>(args.id.clone())),
      ),
    ],
  )]
  .into_iter()
  .collect::<Answers<Shop>>()
  .check(&enum_id_schema)
  .unwrap_err();
  assert_eq!(
    wrong_enum.iter().collect::<Vec<_>>(),
    [
      "`Query.item` is `ID!`, and its answer gives `Int!`",
      "`Query.byId` is `ID!`, and its answer gives `String!`",
      "the argument `id` of `Query.byId` is `ID!`, and it is read as `String!`",
    ]
  );
  struct EnumArg {
    id: IdEnum,
  }
  arguments!(EnumArg { id: "id" });
  assert!(
    [object(
      "Query",
      [
        ("item", read(|_: &Root| IdEnum::A)),
        (
          "byId",
          now(|_: &Shop, _: &Root, args: &EnumArg, _| Ok::<_, Failure>(args.id)),
        ),
      ],
    )]
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&enum_id_schema)
    .is_ok()
  );

  // Explicit `enum Int { A }` rejects `i32` on the same-name branch too.
  let enum_int_schema = Served {
    types: vec![
      (
        "Query".to_owned(),
        Of::Object {
          is_root: true,
          fields: vec![ServedField {
            number: 0,
            name: "num".to_owned(),
            ty: ty_of("Int!"),
            takes: Vec::new(),
          }],
        },
      ),
      ("Int".to_owned(), Of::Enum(vec!["A".to_owned()])),
    ],
  };
  let wrong_same_name = [object("Query", [("num", read(|_: &Root| 1_i32))])]
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&enum_int_schema)
    .unwrap_err();
  assert_eq!(
    wrong_same_name.to_string(),
    "`Query.num` answers `Int`, which is an enum, and its answer gives a scalar"
  );

  // Ordinary implicit and explicit scalar `ID!` and `Float!` widenings remain intact.
  let implicit_scalars = Served {
    types: vec![(
      "Query".to_owned(),
      Of::Object {
        is_root: true,
        fields: vec![
          ServedField {
            number: 0,
            name: "idStr".to_owned(),
            ty: ty_of("ID!"),
            takes: Vec::new(),
          },
          ServedField {
            number: 1,
            name: "idInt".to_owned(),
            ty: ty_of("ID!"),
            takes: Vec::new(),
          },
          ServedField {
            number: 2,
            name: "floatInt".to_owned(),
            ty: ty_of("Float!"),
            takes: Vec::new(),
          },
        ],
      },
    )],
  };
  assert!(
    [object(
      "Query",
      [
        ("idStr", read(|_: &Root| Utf8Bytes::from("id"))),
        ("idInt", read(|_: &Root| 7_i32)),
        ("floatInt", read(|_: &Root| 7_i32)),
      ],
    )]
    .into_iter()
    .collect::<Answers<Shop>>()
    .check(&implicit_scalars)
    .is_ok()
  );
}

/// Which Rust types may answer, and may read, a type of the schema.
#[test]
fn what_fits_what() {
  struct Found;
  object!(Found = "Found");
  struct Node;
  object!(Node = "Node");
  fn out<T: Output<Shared>>() -> Type {
    T::describe()
  }
  fn into<T: Input<Shared>>() -> Type {
    T::describe()
  }
  let schema = served(
    "type Product { id: ID! }
     type Review { id: ID! }
     union Found = Product
     union Node = Product Review
     enum Order { NEWEST OLDEST }
     input Range { to: Int! }
     scalar Cursor
     scalar Code",
  );
  let fits = |ours: &Type, text: &str, way| schema.fits(ours, &ty_of(text), way);
  let answers: [(&str, &[Type], &[Type]); 14] = [
    (
      "Int!",
      &[out::<i32>()],
      &[out::<Option<i32>>(), out::<f64>(), out::<String>()],
    ),
    (
      "Int",
      &[out::<i32>(), out::<Option<i32>>()],
      &[out::<bool>()],
    ),
    ("Float!", &[out::<f64>(), out::<i32>()], &[out::<String>()]),
    (
      "String!",
      &[out::<String>(), out::<Utf8Bytes>()],
      &[out::<i32>()],
    ),
    (
      "ID!",
      &[out::<String>(), out::<i32>()],
      &[out::<f64>(), out::<Order>()],
    ),
    (
      "Cursor",
      &[into::<Cursor>(), out::<String>(), out::<Option<i32>>()],
      &[out::<Order>(), out::<Product>()],
    ),
    ("Code", &[out::<String>()], &[into::<Cursor>()]),
    (
      "Order!",
      &[out::<Order>()],
      &[out::<String>(), out::<Option<Order>>()],
    ),
    (
      "Product!",
      &[out::<Product>(), out::<Box<Product>>()],
      &[out::<Object>(), out::<Review>()],
    ),
    (
      "Found",
      &[out::<Found>(), out::<Object>(), out::<Product>()],
      &[out::<Review>(), out::<String>(), out::<Node>()],
    ),
    // One abstract type for another, where it can be nothing that the other cannot.
    (
      "Node",
      &[out::<Node>(), out::<Found>(), out::<Review>()],
      &[out::<Money>()],
    ),
    (
      "[Review!]!",
      &[out::<Vec<Review>>()],
      &[
        out::<Vec<Option<Review>>>(),
        out::<Option<Vec<Review>>>(),
        out::<Review>(),
      ],
    ),
    (
      "[Review]",
      &[out::<Vec<Review>>(), out::<Option<Vec<Option<Review>>>>()],
      &[out::<Vec<Product>>()],
    ),
    (
      "[[Int!]!]!",
      &[out::<Vec<Vec<i32>>>()],
      &[out::<Vec<i32>>()],
    ),
  ];
  for (text, good, bad) in answers {
    assert!(
      good.iter().all(|ours| fits(ours, text, Way::Out)),
      "an answer for {text}: {good:?}"
    );
    assert!(
      !bad.iter().any(|ours| fits(ours, text, Way::Out)),
      "no answer for {text}: {bad:?}"
    );
  }
  let readers: [(&str, &[Type], &[Type]); 9] = [
    (
      "Int!",
      &[into::<i32>(), into::<Option<i32>>(), into::<f64>()],
      &[into::<String>()],
    ),
    (
      "Int",
      &[into::<Option<i32>>(), into::<Option<f64>>()],
      &[into::<i32>()],
    ),
    ("Float!", &[into::<f64>()], &[into::<i32>()]),
    ("ID!", &[into::<String>()], &[into::<i32>()]),
    (
      "Cursor",
      &[into::<Option<Cursor>>(), into::<Option<String>>()],
      &[into::<Cursor>(), into::<Option<Order>>()],
    ),
    ("Order!", &[into::<Order>()], &[into::<String>()]),
    (
      "Range",
      &[into::<Option<Range>>(), into::<Option<Box<Range>>>()],
      &[into::<Range>()],
    ),
    (
      "[Int!]!",
      &[into::<Vec<i32>>(), into::<Vec<Option<i32>>>()],
      &[into::<i32>()],
    ),
    (
      "[Int]!",
      &[into::<Vec<Option<i32>>>()],
      &[into::<Vec<i32>>()],
    ),
  ];
  for (text, good, bad) in readers {
    assert!(
      good.iter().all(|ours| fits(ours, text, Way::In)),
      "a reader of {text}: {good:?}"
    );
    assert!(
      !bad.iter().any(|ours| fits(ours, text, Way::In)),
      "no reader of {text}: {bad:?}"
    );
  }
}

#[test]
fn a_table_crosses_threads_in_either_kind() {
  const fn crosses<T: Send + Sync>() {}
  crosses::<Table<Core, Local>>();
  crosses::<Table<Shop, Shared>>();
}

// ---- a second caller, which knows no GraphQL: it walks a table by paths

/// `price { cents } reviews(first: 2, by: NEWEST) { stars }`, as names with what is below them.
#[derive(Clone, Default)]
struct Asks(BTreeMap<&'static str, (Wrote, Asks)>);

type Wrote = Vec<(&'static str, Written<Local>)>;

fn walk<R: Resolver>(
  schema: &Served,
  table: &Table<R, Local>,
  resolver: &Held<R, Local>,
  context: &R::Context,
  parents: Vec<Object<Local>>,
  asks: &Asks,
) -> Vec<String> {
  let mut lines = vec![String::new(); parents.len()];
  for (field, (written, below)) in &asks.0 {
    let Some(name) = parents.first().map(Object::name) else {
      continue;
    };
    let at = number(schema, name, field);
    let done: Done<Local> = match table.asked(at).unwrap() {
      Asked::AtOnce => {
        let fields = wrote(written.clone());
        let one = |parent| table.read(at, resolver.get(), parent, &fields, Cx::of(context));
        parents.iter().map(one).collect()
      }
      _ => block_on(
        table
          .call(
            at,
            call(
              resolver,
              context.clone(),
              parents.clone(),
              wrote(written.clone()),
            ),
          )
          .unwrap(),
      ),
    };
    for (line, answer) in lines.iter_mut().zip(done) {
      let text = match answer {
        Ok(Value::Object(object)) => {
          walk(schema, table, resolver, context, vec![object], below).concat()
        }
        Ok(Value::List(list)) => {
          let objects = list.iter().filter_map(|item| match item {
            Value::Object(object) => Some(object),
            _ => None,
          });
          walk(schema, table, resolver, context, objects.collect(), below).join("; ")
        }
        Ok(value) => format!("{value:?}"),
        Err(failure) => failure.message().to_owned(),
      };
      line.push_str(&format!("{field} = ({text}) "));
    }
  }
  lines
}

#[test]
fn a_second_caller_walks_the_same_table() {
  let schema = served(&schema_without_review());
  let table = local::answers::<Core>()
    .collect::<Answers<_, _>>()
    .check(&schema)
    .unwrap();
  let core = Held::<_, Local>::new(Core::default());
  let cents = Asks([("cents", (Vec::new(), Asks::default()))].into());
  let asks = Asks(
    [
      ("id", (Vec::new(), Asks::default())),
      ("price", (Vec::new(), cents)),
    ]
    .into(),
  );
  let parents = vec![of(product("tea")), of(product("cup"))];
  assert_eq!(
    walk(&schema, &table, &core, &"ann".into(), parents, &asks),
    [
      "id = (Text(\"tea\")) price = (cents = (Int(250)) ) ",
      "id = (Text(\"cup\")) price = (cents = (Int(250)) ) ",
    ]
  );
}
