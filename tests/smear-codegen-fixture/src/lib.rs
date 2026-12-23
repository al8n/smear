//! Fixture crate that includes and compiles generated trees from `smear-codegen`.

use core::cell::Cell;

std::thread_local! {
  static EVAL_COUNTER: Cell<i32> = const { Cell::new(0) };
}

/// Resets the thread-local evaluation-order test counter to zero.
pub fn reset_counter() {
  EVAL_COUNTER.with(|counter| counter.set(0));
}

/// Increments and returns the thread-local evaluation-order test counter (starting from 1).
pub fn next_counter() -> i32 {
  EVAL_COUNTER.with(|counter| {
    let next = counter.get() + 1;
    counter.set(next);
    next
  })
}

/// A column of the row `Row`, of the type `Ty`: what the plugin of the `plugged` tree adds one of for
/// each field.
pub struct Column<Row, Ty> {
  name: &'static str,
  of: core::marker::PhantomData<fn() -> (Row, Ty)>,
}

impl<Row, Ty> Column<Row, Ty> {
  /// The column `name`.
  pub const fn new(name: &'static str) -> Self {
    Self {
      name,
      of: core::marker::PhantomData,
    }
  }

  /// The column's name.
  pub const fn name(&self) -> &'static str {
    self.name
  }
}

/// A wrapper that holds its argument inline, which the `routes` tree's `Wrapper` is routed to.
#[derive(Debug, Clone)]
pub struct Inline<T>(pub T);

/// The types of the fixture's own that the `facts` tree says something of.
pub mod facts_types {
  use core::{borrow::Borrow, marker::PhantomData};
  use std::collections::BTreeMap;

  /// A `Copy` type with a `const` constructor.
  #[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
  pub struct Cents(pub i32);

  /// The constructor of [`Cents`].
  ///
  /// # Panics
  ///
  /// If `text` is not digits.
  pub const fn cents(text: &str) -> Cents {
    let digits = text.as_bytes();
    assert!(!digits.is_empty(), "cents are digits");
    let (mut at, mut value) = (0, 0);
    while at < digits.len() {
      assert!(digits[at].is_ascii_digit(), "cents are digits");
      value = value * 10 + (digits[at] - b'0') as i32;
      at += 1;
    }
    Cents(value)
  }

  /// A type that views as its `str`.
  #[derive(Debug, Clone)]
  pub struct Url(String);

  impl Url {
    /// The text.
    pub fn as_str(&self) -> &str {
      &self.0
    }
  }

  /// The constructor of [`Url`].
  pub fn url(text: &str) -> Url {
    Url(text.to_owned())
  }

  /// A generic wrapper, whose text is its first field.
  #[derive(Debug, Clone)]
  pub struct Tagged<T>(pub String, pub PhantomData<T>);

  /// The constructor of [`Tagged`].
  pub fn tagged<T>(text: &str) -> Tagged<T> {
    Tagged(text.to_owned(), PhantomData)
  }

  /// A map of the fixture's own.
  #[derive(Debug, Clone)]
  pub struct Table<K, V>(pub BTreeMap<K, V>);

  impl<K: Ord, V> Default for Table<K, V> {
    fn default() -> Self {
      Self(BTreeMap::new())
    }
  }

  impl<K: Ord, V> vitrina::Mapping for Table<K, V> {
    type Key = K;
    type Value = V;

    fn len(&self) -> usize {
      self.0.len()
    }

    fn insert(&mut self, key: K, value: V) -> Option<V> {
      self.0.insert(key, value)
    }

    fn retain<P: FnMut(&K, &mut V) -> bool>(&mut self, pred: P) {
      self.0.retain(pred);
    }

    fn clear(&mut self) {
      self.0.clear();
    }
  }

  impl<K, V, Q> vitrina::MapLookup<Q> for Table<K, V>
  where
    K: Ord + Borrow<Q>,
    Q: ?Sized + Ord,
  {
    fn get(&self, key: &Q) -> Option<&V> {
      self.0.get(key)
    }

    fn get_mut(&mut self, key: &Q) -> Option<&mut V> {
      self.0.get_mut(key)
    }

    fn contains_key(&self, key: &Q) -> bool {
      self.0.contains_key(key)
    }

    fn remove(&mut self, key: &Q) -> Option<V> {
      self.0.remove(key)
    }
  }
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod app {
  include!(concat!(env!("OUT_DIR"), "/app.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod legacy {
  include!(concat!(env!("OUT_DIR"), "/legacy.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod wire {
  include!(concat!(env!("OUT_DIR"), "/wire.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod registered {
  include!(concat!(env!("OUT_DIR"), "/registered.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod registered_graphql {
  include!(concat!(env!("OUT_DIR"), "/registered_graphql.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod names {
  include!(concat!(env!("OUT_DIR"), "/names.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod generic {
  include!(concat!(env!("OUT_DIR"), "/generic.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod routes {
  include!(concat!(env!("OUT_DIR"), "/routes.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod patch {
  include!(concat!(env!("OUT_DIR"), "/patch.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod borrowed {
  include!(concat!(env!("OUT_DIR"), "/borrowed.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod rows {
  include!(concat!(env!("OUT_DIR"), "/rows.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod api {
  include!(concat!(env!("OUT_DIR"), "/api.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod plugged {
  include!(concat!(env!("OUT_DIR"), "/plugged.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod interfaces {
  include!(concat!(env!("OUT_DIR"), "/interfaces.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod unions {
  include!(concat!(env!("OUT_DIR"), "/unions.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod facts {
  include!(concat!(env!("OUT_DIR"), "/facts.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod switches {
  include!(concat!(env!("OUT_DIR"), "/switches.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod constants {
  include!(concat!(env!("OUT_DIR"), "/constants.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod type_defaults {
  include!(concat!(env!("OUT_DIR"), "/type_defaults.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod generic_interfaces {
  include!(concat!(env!("OUT_DIR"), "/generic_interfaces.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod aliases {
  include!(concat!(env!("OUT_DIR"), "/aliases.rs"));
}

#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
pub mod arguments {
  include!(concat!(env!("OUT_DIR"), "/arguments.rs"));
}
