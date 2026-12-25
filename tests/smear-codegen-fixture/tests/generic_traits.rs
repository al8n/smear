//! The Rust that a schema's bounds and its interfaces with type parameters are generated as, written
//! out by hand over `vitrina::Nullness`, with the accessors left out. It pins what the generator rests
//! on: that such traits, impls and derives compile, and that no two of them overlap. The schema:
//!
//! ```graphqlx
//! interface Node { id: ID! }
//! interface Holder<T> { item: T!  maybe: T  items: [T!]! }
//! interface Shelf<T> implements Holder<T> where T: Node { item: T!  maybe: T  items: [T!]! }
//! type User implements Node { id: ID! }
//! type Row<T> implements Holder<T> & Shelf<T> where T: Node { item: T!  maybe: T  items: [T!]! }
//! type Users implements Holder<User> { item: User!  maybe: User  items: [User!]! }
//! type Sorted<T> where T: Same<T> { v: T! }
//! interface Same<T> { same(other: ID): Boolean! }
//! type Own<P> implements Holder<P!> { item: P!  maybe: P!  items: [P!]! }
//! interface Count<T> { n: Int }
//! interface Named implements Count<Int> { n: Int }
//! type Twice implements Named & Count<Int> & Count<Int!> { n: Int }
//! type Many<A> implements Count<A> & Count<[A!]> { n: Int }
//! interface Edge<T> { node: T! }
//! type UserEdge implements Edge<User> { node: User! }
//! type Bounded<T> where T: Node { v: T! }
//! interface Shape2<S> where S: Shape2<S> { id: ID }
//! ```
//!
//! `Edge`, `Bounded` and `Shape2` read their parameter only as `T!`, so it is the non-null type and has
//! no bound of `Nullness`.
//!
//! What must not compile stands here as text. Without the qualified call in `NamedValue`,
//! `Count::n(__value)` is E0283: `Twice` implements the trait twice, and `n` does not name `T`. And
//! `impl<A: Nullness<Scope>> Count<A> for M<A>` beside `impl<A: Nullness<Scope>> Count<A::NonNull> for
//! M<A>` is E0119.
#![allow(
  dead_code,
  clippy::pedantic,
  clippy::nursery,
  clippy::style,
  clippy::complexity
)]

pub mod schema {
  pub enum Scope {}
  pub trait Typename {
    fn typename(&self) -> &'static str;
  }
  // The identity impls. The one of an item with a `where` clause carries it.
  impl ::vitrina::Nullness<self::Scope> for self::app::User {
    type NonNull = Self;
  }
  impl<T: ::vitrina::Nullness<self::Scope>> ::vitrina::Nullness<self::Scope> for self::app::Row<T>
  where
    T::NonNull: self::app::Node,
  {
    type NonNull = Self;
  }

  pub mod app {
    pub trait Node: super::Typename {
      fn id(&self) -> &str;
    }
    // A parameter of a trait, bounded; a getter for `T!` lends the projection.
    pub trait Holder<T: ::vitrina::Nullness<super::Scope>>: super::Typename {
      fn item(&self) -> &T::NonNull;
      fn maybe(&self) -> &T;
      fn items(&self) -> &[T::NonNull];
    }
    // A supertrait under the parameter, and a bound on its projection.
    pub trait Shelf<T: ::vitrina::Nullness<super::Scope>>:
      super::Typename + super::app::Holder<T>
    where
      T::NonNull: super::app::Node,
    {
    }
    pub trait Same<T: ::vitrina::Nullness<super::Scope>>: super::Typename {
      fn same(&self) -> bool;
    }

    // A trait whose bound names itself, as `interface Shape<S> where S: Shape<S>` has it.
    pub trait Shape<S: ::vitrina::Nullness<super::Scope>>: super::Typename
    where
      S::NonNull: super::app::Shape<S>,
    {
      fn id(&self) -> &str;
    }

    #[derive(Debug, Clone)]
    pub struct User {
      pub(in crate::schema) id: String,
    }
    impl super::Typename for super::app::User {
      fn typename(&self) -> &'static str {
        "User"
      }
    }
    impl super::app::Node for super::app::User {
      fn id(&self) -> &str {
        &self.id
      }
    }
    // The schema's `implements Same<User>`: the argument is nullable, so it is an `Option`.
    impl super::app::Same<Option<super::app::User>> for super::app::User {
      fn same(&self) -> bool {
        true
      }
    }

    // The built-in derives on a struct whose `where` clause names the projection.
    #[derive(Debug, Clone)]
    pub struct Row<T: ::vitrina::Nullness<super::Scope>>
    where
      T::NonNull: super::app::Node,
    {
      pub(in crate::schema) item: T::NonNull,
      pub(in crate::schema) maybe: T,
      pub(in crate::schema) items: Vec<T::NonNull>,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)>,
    }
    impl<T: ::vitrina::Nullness<super::Scope>> super::Typename for super::app::Row<T>
    where
      T::NonNull: super::app::Node,
    {
      fn typename(&self) -> &'static str {
        "Row"
      }
    }
    impl<T: ::vitrina::Nullness<super::Scope>> super::app::Holder<T> for super::app::Row<T>
    where
      T::NonNull: super::app::Node,
    {
      fn item(&self) -> &T::NonNull {
        &self.item
      }
      fn maybe(&self) -> &T {
        &self.maybe
      }
      fn items(&self) -> &[T::NonNull] {
        &self.items
      }
    }
    impl<T: ::vitrina::Nullness<super::Scope>> super::app::Shelf<T> for super::app::Row<T> where
      T::NonNull: super::app::Node
    {
    }

    // The impl for one argument writes the getter's type with the argument in the parameter's
    // place, a projection as the qualified path.
    #[derive(Debug, Clone)]
    pub struct Users {
      pub(in crate::schema) item: super::app::User,
      pub(in crate::schema) maybe: Option<super::app::User>,
      pub(in crate::schema) items: Vec<super::app::User>,
    }
    impl super::Typename for super::app::Users {
      fn typename(&self) -> &'static str {
        "Users"
      }
    }
    impl super::app::Holder<Option<super::app::User>> for super::app::Users {
      fn item(&self) -> &<Option<super::app::User> as ::vitrina::Nullness<super::Scope>>::NonNull {
        &self.item
      }
      fn maybe(&self) -> &Option<super::app::User> {
        &self.maybe
      }
      fn items(
        &self,
      ) -> &[<Option<super::app::User> as ::vitrina::Nullness<super::Scope>>::NonNull] {
        &self.items
      }
    }

    // An entry whose argument is a projection. The trait's own types are then the projection of
    // a projection, `<P::NonNull as Nullness<Scope>>::NonNull`, which is `P::NonNull` by the bound on
    // the associated type. The impl writes `P::NonNull`.
    #[derive(Debug, Clone)]
    pub struct Own<P: ::vitrina::Nullness<super::Scope>> {
      pub(in crate::schema) item: P::NonNull,
      pub(in crate::schema) maybe: P::NonNull,
      pub(in crate::schema) items: Vec<P::NonNull>,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (P, P::NonNull)>,
    }
    impl<P: ::vitrina::Nullness<super::Scope>> super::Typename for super::app::Own<P> {
      fn typename(&self) -> &'static str {
        "Own"
      }
    }
    impl<P: ::vitrina::Nullness<super::Scope>> super::app::Holder<P::NonNull> for super::app::Own<P> {
      fn item(&self) -> &P::NonNull {
        &self.item
      }
      fn maybe(&self) -> &P::NonNull {
        &self.maybe
      }
      fn items(&self) -> &[P::NonNull] {
        &self.items
      }
    }

    // An object that implements one interface twice, held by the value enum of another. The arm
    // names the type and the trait, since `n` does not name `T`.
    pub trait Count<T>: super::Typename {
      fn n(&self) -> Option<i32>;
    }
    pub trait Named: super::Typename + super::app::Count<Option<i32>> {}
    #[derive(Debug, Clone)]
    pub struct Twice {
      pub(in crate::schema) n: Option<i32>,
    }
    impl super::Typename for super::app::Twice {
      fn typename(&self) -> &'static str {
        "Twice"
      }
    }
    impl super::app::Count<Option<i32>> for super::app::Twice {
      fn n(&self) -> Option<i32> {
        self.n
      }
    }
    impl super::app::Count<i32> for super::app::Twice {
      fn n(&self) -> Option<i32> {
        self.n
      }
    }
    impl super::app::Named for super::app::Twice {}
    #[derive(Debug, Clone)]
    pub enum NamedValue {
      Twice(super::app::Twice),
    }
    impl super::Typename for super::app::NamedValue {
      fn typename(&self) -> &'static str {
        match self {
          super::app::NamedValue::Twice(__value) => super::Typename::typename(__value),
        }
      }
    }
    impl super::app::Count<Option<i32>> for super::app::NamedValue {
      fn n(&self) -> Option<i32> {
        match self {
          super::app::NamedValue::Twice(__value) => {
            <super::app::Twice as super::app::Count<Option<i32>>>::n(__value)
          }
        }
      }
    }
    impl super::app::Named for super::app::NamedValue {}

    // Two entries that are never one trait, since no type is a list of itself, though the second
    // names a projection.
    #[derive(Debug, Clone)]
    pub struct Many<A: ::vitrina::Nullness<super::Scope>> {
      pub(in crate::schema) n: Option<i32>,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (A, A::NonNull)>,
    }
    impl<A: ::vitrina::Nullness<super::Scope>> super::Typename for super::app::Many<A> {
      fn typename(&self) -> &'static str {
        "Many"
      }
    }
    impl<A: ::vitrina::Nullness<super::Scope>> super::app::Count<A> for super::app::Many<A> {
      fn n(&self) -> Option<i32> {
        self.n
      }
    }
    impl<A: ::vitrina::Nullness<super::Scope>> super::app::Count<Option<Vec<A::NonNull>>>
      for super::app::Many<A>
    {
      fn n(&self) -> Option<i32> {
        self.n
      }
    }

    // The plain form: a parameter read only as `T!`, in a trait, under a bound, and under a
    // bound that names its own trait.
    pub trait Edge<T>: super::Typename {
      fn node(&self) -> &T;
    }
    #[derive(Debug, Clone)]
    pub struct UserEdge {
      pub(in crate::schema) node: super::app::User,
    }
    impl super::Typename for super::app::UserEdge {
      fn typename(&self) -> &'static str {
        "UserEdge"
      }
    }
    impl super::app::Edge<super::app::User> for super::app::UserEdge {
      fn node(&self) -> &super::app::User {
        &self.node
      }
    }
    #[derive(Debug, Clone)]
    pub struct Bounded<T>
    where
      T: super::app::Node,
    {
      pub(in crate::schema) v: T,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (T,)>,
    }
    pub trait Shape2<S>: super::Typename
    where
      S: super::app::Shape2<S>,
    {
      fn id(&self) -> Option<&str>;
    }

    // A bound whose right side names the parameter.
    #[derive(Debug, Clone)]
    pub struct Sorted<T: ::vitrina::Nullness<super::Scope>>
    where
      T::NonNull: super::app::Same<T>,
    {
      pub(in crate::schema) v: T::NonNull,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)>,
    }
    // Another generic item that names it carries the bound too, as the schema makes it.
    #[derive(Debug, Clone)]
    pub struct Outer<U: ::vitrina::Nullness<super::Scope>>
    where
      U::NonNull: super::app::Same<U>,
    {
      pub(in crate::schema) inner: super::app::Sorted<U>,
      pub(in crate::schema) __phantom: ::core::marker::PhantomData<fn() -> (U, U::NonNull)>,
    }
  }

  pub mod make {
    use core::marker::PhantomData;
    pub fn own(id: &str) -> super::app::Own<Option<super::app::User>> {
      super::app::Own {
        item: user(id),
        maybe: user("y"),
        items: Vec::new(),
        __phantom: PhantomData,
      }
    }
    pub fn named() -> super::app::NamedValue {
      super::app::NamedValue::Twice(super::app::Twice { n: Some(2) })
    }
    pub fn many() -> super::app::Many<Option<super::app::User>> {
      super::app::Many {
        n: Some(3),
        __phantom: PhantomData,
      }
    }
    pub fn edge(id: &str) -> super::app::UserEdge {
      super::app::UserEdge { node: user(id) }
    }
    pub fn bounded(id: &str) -> super::app::Bounded<super::app::User> {
      super::app::Bounded {
        v: user(id),
        __phantom: PhantomData,
      }
    }
    pub fn user(id: &str) -> super::app::User {
      super::app::User { id: id.into() }
    }
    pub fn row(id: &str) -> super::app::Row<Option<super::app::User>> {
      super::app::Row {
        item: user(id),
        maybe: None,
        items: vec![user("x")],
        __phantom: PhantomData,
      }
    }
    pub fn users(id: &str) -> super::app::Users {
      super::app::Users {
        item: user(id),
        maybe: None,
        items: Vec::new(),
      }
    }
    pub fn outer(id: &str) -> super::app::Outer<Option<super::app::User>> {
      super::app::Outer {
        inner: super::app::Sorted {
          v: user(id),
          __phantom: PhantomData,
        },
        __phantom: PhantomData,
      }
    }
  }
}

use schema::{
  Typename,
  app::{Count, Edge, Holder, Node, Same, Shelf, User},
};

fn first(shelf: &dyn Shelf<Option<User>>) -> &str {
  // The bound on the trait's own projection is known through `dyn`.
  shelf.item().id()
}

fn node(edge: &dyn Edge<User>) -> &User {
  edge.node()
}

#[test]
fn generic_traits_compile_and_answer() {
  let row = schema::make::row("a");
  assert_eq!(first(&row), "a");
  assert_eq!(
    (row.items().len(), row.maybe().is_none(), row.typename()),
    (1, true, "Row")
  );
  let users = schema::make::users("b");
  assert_eq!(Holder::item(&users).id(), "b");
  let outer = schema::make::outer("c").clone();
  assert!(format!("{outer:?}").contains("Sorted"));
  assert!(Same::<Option<User>>::same(&schema::make::user("d")));
  let own = schema::make::own("e");
  assert_eq!(
    (Holder::<User>::item(&own).id(), own.items().len()),
    ("e", 0)
  );
  let named = schema::make::named();
  assert_eq!(
    (Count::<Option<i32>>::n(&named), named.typename()),
    (Some(2), "Twice")
  );
  let many = schema::make::many();
  assert_eq!(
    <_ as Count<Option<Vec<User>>>>::n(&many),
    <_ as Count<Option<User>>>::n(&many)
  );
  let bounded = schema::make::bounded("f").clone();
  assert!(format!("{bounded:?}").contains("Bounded"));
  assert_eq!(node(&schema::make::edge("g")).id(), "g");
}
