//! What the serde switch writes on generated items, written by hand, and what serde does with it.
//! `vitrina`'s `Nullness` is a copy, and `String` stands for packvec's text.
// The items are a tree's shapes, not all of whose parts this test reads.
#![allow(dead_code)]
#![allow(clippy::type_complexity)]

pub mod vitrina {
  pub trait Nullness<S> {
    type NonNull: Nullness<S, NonNull = Self::NonNull>;
  }
  impl<S, T: Nullness<S>> Nullness<S> for Option<T> {
    type NonNull = T::NonNull;
  }
}

pub mod schema {
  pub enum Scope {}
  impl crate::vitrina::Nullness<self::Scope> for i32 {
    type NonNull = Self;
  }
  impl crate::vitrina::Nullness<self::Scope> for String {
    type NonNull = Self;
  }

  pub mod app {
    use core::marker::PhantomData;
    use std::collections::{BTreeMap, HashMap};

    // C1: a default through a path that climbs, to a private function of the same module.
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Opts {
      #[serde(rename = "userID")]
      pub user_id: String,
      #[serde(default = "super::app::Opts::default_limit")]
      pub limit: i32,
      pub after: Option<String>,
      // The public name is taken by a field's getter: the generator's own name, and a private one.
      #[serde(default = "super::app::Opts::__default_first")]
      pub first: Option<i32>,
    }
    impl Opts {
      pub const fn default_limit() -> i32 {
        10
      }
      const fn __default_first() -> Option<i32> {
        Some(5)
      }
    }

    // C2: written bounds on a generic item, a key's own among them. `Shelf` names `Page` alone and
    // reads no projection itself. `Tree` holds itself through a list: no bound names a field's type.
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "T: ::serde::Serialize, T::NonNull: ::serde::Serialize",
      deserialize = "T: ::serde::Deserialize<'de>, T::NonNull: ::serde::Deserialize<'de>"
    ))]
    pub struct Page<T: crate::vitrina::Nullness<super::Scope>> {
      pub first: T::NonNull,
      pub maybe: T,
      pub items: Vec<T>,
      #[serde(skip)]
      pub __phantom: PhantomData<fn() -> (T, T::NonNull)>,
    }
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "U: ::serde::Serialize, U::NonNull: ::serde::Serialize",
      deserialize = "U: ::serde::Deserialize<'de>, U::NonNull: ::serde::Deserialize<'de>"
    ))]
    pub struct Shelf<U: crate::vitrina::Nullness<super::Scope>> {
      pub page: super::app::Page<U>,
      #[serde(skip)]
      pub __phantom: PhantomData<fn() -> (U, U::NonNull)>,
    }
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "T: ::serde::Serialize, T::NonNull: ::serde::Serialize",
      deserialize = "T: ::serde::Deserialize<'de>, T::NonNull: ::serde::Deserialize<'de>"
    ))]
    pub struct Tree<T: crate::vitrina::Nullness<super::Scope>> {
      pub v: T::NonNull,
      pub children: Vec<super::app::Tree<T>>,
      #[serde(skip)]
      pub __phantom: PhantomData<fn() -> (T, T::NonNull)>,
    }
    // The item itself bounds no key: a Rust collection states its own bound where it is used.
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "K: ::serde::Serialize, K::NonNull: ::serde::Serialize, V: ::serde::Serialize",
      deserialize = "K: ::serde::Deserialize<'de> + ::core::cmp::Eq + ::core::hash::Hash, K::NonNull: ::serde::Deserialize<'de> + ::core::cmp::Eq + ::core::hash::Hash, V: ::serde::Deserialize<'de>"
    ))]
    pub struct Index<K: crate::vitrina::Nullness<super::Scope>, V> {
      pub m: HashMap<K::NonNull, V>,
      #[serde(skip)]
      pub __phantom: PhantomData<fn() -> (K, V, K::NonNull)>,
    }

    // A scalar with no `@map` that is routed to a std map keys on `K` as it stands, while `k` reads the
    // projection: so a key's bound is on both.
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "K: ::serde::Serialize, K::NonNull: ::serde::Serialize",
      deserialize = "K: ::serde::Deserialize<'de> + ::core::cmp::Ord, K::NonNull: ::serde::Deserialize<'de> + ::core::cmp::Ord"
    ))]
    pub struct Keyed<K: crate::vitrina::Nullness<super::Scope>> {
      pub m: BTreeMap<K, Option<i32>>,
      pub k: K::NonNull,
      #[serde(skip)]
      pub __phantom: PhantomData<fn() -> (K, K::NonNull)>,
    }

    // C3: a field written `T` whose schema default no Rust expression can give: a missing one is an
    // error, though its type is an `Option` here.
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(
      serialize = "T: ::serde::Serialize",
      deserialize = "T: ::serde::Deserialize<'de>"
    ))]
    pub struct Range<T> {
      #[serde(deserialize_with = "::serde::Deserialize::deserialize")]
      pub max: T,
      pub min: T,
    }

    // C4: a union by `__typename`, one member under a name Rust would not take.
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(tag = "__typename")]
    pub enum SearchResult {
      Opts(super::app::Opts),
      #[serde(rename = "user_row")]
      UserRow(super::app::UserRow),
    }
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    pub struct UserRow {
      pub n: i32,
    }

    // C5: a `@oneOf`: exactly one key.
    #[derive(Debug, Clone, PartialEq, ::serde::Serialize, ::serde::Deserialize)]
    pub enum Pick {
      #[serde(rename = "id")]
      Id(String),
      #[serde(rename = "byName")]
      ByName(String),
    }
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, ::serde::Serialize, ::serde::Deserialize)]
    pub enum Color {
      #[serde(rename = "RED")]
      Red,
    }
  }
}

use core::marker::PhantomData;
use schema::app::*;
use serde_json::{from_str, to_string};

#[test]
fn serde_does_with_these_shapes_what_the_switch_relies_on() {
  let opts: Opts = from_str(r#"{"userID":"a","extra":1}"#).unwrap();
  assert_eq!(
    opts,
    Opts {
      user_id: "a".into(),
      limit: 10,
      after: None,
      first: Some(5)
    }
  );
  assert_eq!(
    to_string(&opts).unwrap(),
    r#"{"userID":"a","limit":10,"after":null,"first":5}"#
  );
  let null: Opts = from_str(r#"{"userID":"a","first":null}"#).unwrap();
  assert_eq!(null.first, None, "a written null beats the default");

  let page = Page::<Option<i32>> {
    first: 1,
    maybe: None,
    items: vec![Some(2)],
    __phantom: PhantomData,
  };
  let text = r#"{"first":1,"maybe":null,"items":[2]}"#;
  assert_eq!(to_string(&page).unwrap(), text);
  assert_eq!(from_str::<Page<Option<i32>>>(text).unwrap(), page);
  let shelf = Shelf {
    page,
    __phantom: PhantomData,
  };
  assert_eq!(
    from_str::<Shelf<Option<i32>>>(&to_string(&shelf).unwrap()).unwrap(),
    shelf
  );
  let tree: Tree<Option<i32>> = from_str(r#"{"v":1,"children":[{"v":2,"children":[]}]}"#).unwrap();
  assert_eq!(tree.children[0].v, 2);
  let index: Index<Option<String>, Option<i32>> = from_str(r#"{"m":{"a":null}}"#).unwrap();
  assert_eq!(index.m["a"], None);

  let keyed: Keyed<Option<String>> = from_str(r#"{"m":{"a":1},"k":"b"}"#).unwrap();
  assert_eq!((keyed.m.len(), keyed.k.as_str()), (1, "b"));

  // C3: `max` must be there, and `min` may be absent.
  assert_eq!(
    from_str::<Range<Option<i32>>>(r#"{"max":null}"#).unwrap(),
    Range {
      max: None,
      min: None
    }
  );
  let error = from_str::<Range<Option<i32>>>(r#"{"min":1}"#)
    .unwrap_err()
    .to_string();
  assert!(error.contains("missing field `max`"), "{error}");

  let hit = SearchResult::UserRow(UserRow { n: 1 });
  assert_eq!(
    to_string(&hit).unwrap(),
    r#"{"__typename":"user_row","n":1}"#
  );
  assert_eq!(
    from_str::<SearchResult>(r#"{"n":1,"__typename":"user_row"}"#).unwrap(),
    hit
  );

  assert_eq!(to_string(&Pick::Id("7".into())).unwrap(), r#"{"id":"7"}"#);
  assert!(from_str::<Pick>(r#"{"id":"7","byName":null}"#).is_err());
  assert!(from_str::<Pick>(r#"{"byName":null}"#).is_err());
  assert_eq!(to_string(&Color::Red).unwrap(), r#""RED""#);
}
