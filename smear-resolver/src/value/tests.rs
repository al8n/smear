use crate::{
  Held, Holds, Kind, Lent, Local, Object, Output, Shared, Type, Utf8Bytes, Value, object,
  testing::in_both_kinds, union,
};

struct Money {
  cents: i32,
}

struct Product {
  name: Utf8Bytes,
  price: Money,
  stars: Option<i32>,
}

struct Review;

/// `union Found = Product | Review | Int`, whose last member has a wrapper that somebody named.
enum Found {
  Product(Product),
  Review(Review),
  Int(i32),
}

/// An interface that one type implements.
enum Priced {
  Product(Product),
}

object! { Money = "Money", Product = "Product", Review = "Review" }
union! {
  Found = "Found" { Product(Product) = "Product", Review(Review) = "Review", Int(i32) = "FoundInt" }
}
union! { Priced = "Priced" { Product(Product) = "Product" } }

fn product(name: &'static str, stars: Option<i32>) -> Product {
  Product {
    name: name.into(),
    price: Money { cents: 250 },
    stars,
  }
}

/// The value of one that is owned, and of one that somebody else owns. They print alike.
fn printed<K: Holds<T>, T: Output<K> + Clone>(value: T) -> String {
  let owned = format!("{:?}", value.clone().into_value());
  let seen = format!("{:?}", T::view(Held::new(value).lend()));
  assert_eq!(owned, seen);
  owned
}

fn as_object<K: Kind>(value: Value<K>) -> Object<K> {
  match value {
    Value::Object(object) => object,
    value => panic!("no object: {value:?}"),
  }
}

in_both_kinds! {
  a_leaf_is_read,
  what_is_not_there_is_null,
  a_list_is_taken_by_index,
  an_object_is_its_row_and_its_name,
  an_object_is_a_part,
  an_enum_is_the_object_in_it,
  a_box_is_what_stands_in_it,
}

fn a_leaf_is_read<K>()
where
  K: Holds<bool> + Holds<i32> + Holds<f64> + Holds<Utf8Bytes> + Holds<String>,
{
  assert_eq!(printed::<K, _>(true), "Bool(true)");
  assert_eq!(printed::<K, _>(i32::MIN), "Int(-2147483648)");
  assert_eq!(printed::<K, _>(1.5), "Float(1.5)");
  assert_eq!(printed::<K, _>(Utf8Bytes::from("tea")), "Text(\"tea\")");
  assert_eq!(printed::<K, _>("tea".to_owned()), "Text(\"tea\")");
}

fn what_is_not_there_is_null<K: Holds<Option<i32>> + Holds<Option<Option<i32>>>>() {
  assert_eq!(printed::<K, _>(Some(1)), "Int(1)");
  assert_eq!(printed::<K, _>(None::<i32>), "Null");
  assert_eq!(printed::<K, _>(Some(None::<i32>)), "Null");
}

fn a_list_is_taken_by_index<K: Holds<Vec<Option<i32>>> + Holds<Vec<Vec<Option<i32>>>>>() {
  assert_eq!(printed::<K, _>(Vec::<Option<i32>>::new()), "List([])");
  let Value::List(rows) = Output::<K>::into_value(vec![vec![Some(1), None], Vec::new()]) else {
    panic!("a list");
  };
  let Some(Value::List(row)) = rows.item(0) else {
    panic!("a list");
  };
  assert_eq!(
    (rows.len(), rows.is_empty(), rows.item(2).is_none()),
    (2, false, true)
  );
  // It outlives the list that it was taken from.
  let copy = row.clone();
  drop((rows, row));
  assert_eq!(
    format!("{copy:?} {:?}", copy.item(2)),
    "[Int(1), Null] None"
  );
  let leaves: Vec<_> = copy
    .iter()
    .map(|value| matches!(value, Value::Null))
    .collect();
  assert_eq!(leaves, [false, true]);
}

fn an_object_is_its_row_and_its_name<K: Holds<Product> + Holds<Money> + Holds<Review>>() {
  let tea = as_object::<K>(product("tea", None).into_value());
  assert_eq!(
    (tea.name(), format!("{tea:?}")),
    ("Product", "Object(\"Product\")".to_owned())
  );
  assert_eq!(tea.get::<Product>().map(|tea| &*tea.name), Some("tea"));
  assert!(tea.get::<Money>().is_none());
  // One Rust type may stand for two types of a schema.
  let money = Held::<_, K>::new(Money { cents: 5 });
  let (price, tax) = (
    Object::named(money.clone(), "Price"),
    Object::named(money, "Tax"),
  );
  assert_eq!((price.name(), tax.clone().name()), ("Price", "Tax"));
  assert_eq!(tax.get::<Money>().map(|tax| tax.cents), Some(5));
  // A resolver may answer an object of whichever type it is.
  let any = as_object::<K>(Object::<K>::new(Review).into_value());
  assert_eq!(
    (any.name(), <Object<K> as Output<K>>::describe()),
    ("Review", Type::Object)
  );
}

fn an_object_is_a_part<K: Holds<Vec<Product>> + Holds<Money>>() {
  let price = {
    let list = Held::<_, K>::new(vec![product("tea", Some(5)), product("cup", None)]);
    let cup = list.lend().try_part(|list| list.get(1)).unwrap();
    assert_eq!(
      format!("{:?}", Output::<K>::view(cup.part(|cup| &cup.stars))),
      "Null"
    );
    as_object(Output::<K>::view(cup.part(|cup| &cup.price)))
  };
  assert_eq!(price.get::<Money>().map(|price| price.cents), Some(250));
}

fn an_enum_is_the_object_in_it<K>()
where
  K: Holds<Vec<Found>> + Holds<Priced> + Holds<Product> + Holds<Review> + Holds<i32>,
{
  let found = || {
    vec![
      Found::Int(3),
      Found::Product(product("tea", None)),
      Found::Review(Review),
    ]
  };
  let owned: Vec<_> = found()
    .into_iter()
    .map(|one| as_object::<K>(one.into_value()))
    .collect();
  let Value::List(seen) = Output::<K>::into_value(found()) else {
    panic!("a list");
  };
  let seen: Vec<_> = seen.iter().map(as_object).collect();
  for objects in [owned, seen] {
    let names: Vec<_> = objects.iter().map(Object::name).collect();
    assert_eq!(names, ["FoundInt", "Product", "Review"]);
    assert_eq!(objects[0].get::<i32>(), Some(&3));
    assert!(objects[1].get::<Product>().is_some() && objects[2].get::<Review>().is_some());
  }
  let priced = Held::<_, K>::new(Priced::Product(product("cup", None)));
  assert_eq!(as_object(Priced::view(priced.lend())).name(), "Product");
}

fn a_box_is_what_stands_in_it<K: Holds<Box<i32>> + Holds<Box<Money>> + Holds<Money>>() {
  assert_eq!(printed::<K, _>(Box::new(4)), "Int(4)");
  let boxed = Held::<_, K>::new(Box::new(Money { cents: 8 }));
  let money = as_object(Output::<K>::view(boxed.lend()));
  drop(boxed);
  assert_eq!(money.get::<Money>().map(|money| money.cents), Some(8));
}

#[test]
fn each_says_what_it_is_in_a_schema() {
  fn said<T: Output<Shared> + Output<Local>>() -> String {
    let ty = <T as Output<Shared>>::describe();
    assert_eq!(ty, <T as Output<Local>>::describe());
    ty.to_string()
  }
  assert_eq!(
    [said::<bool>(), said::<i32>(), said::<f64>()],
    ["Boolean!", "Int!", "Float!"]
  );
  assert_eq!(
    [said::<Utf8Bytes>(), said::<String>()],
    ["String!", "String!"]
  );
  assert_eq!(
    [said::<Vec<Product>>(), said::<Vec<Option<Found>>>()],
    ["[Product!]!", "[Found]!"]
  );
  assert_eq!(
    [said::<Option<Vec<Money>>>(), said::<Option<Box<Review>>>()],
    ["[Money!]", "Review"]
  );
  assert_eq!(
    [said::<Option<Option<Priced>>>(), said::<Vec<Vec<bool>>>()],
    ["Priced", "[[Boolean!]!]!"]
  );
  let lists = Type::List(Box::new(<Object as Output>::describe()));
  assert_eq!(lists.to_string(), "[<any object>!]!");
}

/// A leaf by hand, over a type that is no `Send`.
#[derive(Clone)]
struct Country(std::rc::Rc<str>);

impl<K: Kind> Output<K> for Country {
  fn describe() -> Type {
    Type::Named("Country")
  }

  fn view(country: Lent<'_, Self, K>) -> Value<K> {
    country.get().clone().into_value()
  }

  fn into_value(self) -> Value<K> {
    Value::Text(Utf8Bytes::copy_from_str(&self.0))
  }
}

#[test]
fn a_leaf_by_hand() {
  assert_eq!(printed::<Local, _>(Country("NZ".into())), "Text(\"NZ\")");
  let shared: Value = Country("NZ".into()).into_value();
  assert_eq!(format!("{shared:?}"), "Text(\"NZ\")");
}

/// A row that lives for ever. An impl here for every `&'static T` would clash with this one, as it
/// would with those of programs, so there is none.
impl<K: Holds<Money> + Holds<&'static Money>> Output<K> for &'static Money {
  fn describe() -> Type {
    Type::Named("Money")
  }

  fn view(money: Lent<'_, Self, K>) -> Value<K> {
    Value::Object(Object::named(money.part(|money| *money).keep(), "Money"))
  }

  fn into_value(self) -> Value<K> {
    Self::view(Held::new(self).lend())
  }
}

#[test]
fn a_row_that_lives_for_ever() {
  static PRICES: [Money; 2] = [Money { cents: 1 }, Money { cents: 2 }];
  let prices: Vec<&'static Money> = PRICES.iter().collect();
  let Value::List(prices) = Output::<Shared>::into_value(prices) else {
    panic!("a list");
  };
  let cents = prices.iter().map(|price| {
    let price = as_object(price);
    price.get::<Money>().map(|price| price.cents)
  });
  assert_eq!(cents.collect::<Vec<_>>(), [Some(1), Some(2)]);
}

/// Everything that a shared program keeps crosses threads.
const _: () = {
  const fn crosses<T: Send + Sync>() {}
  crosses::<Value>();
  crosses::<Held<dyn core::any::Any + Send + Sync>>();
};
