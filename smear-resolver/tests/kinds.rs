//! One shop in the three forms that a build can write its traits in: with futures that move between
//! threads, with futures that stay on one, and with none.

use std::{
  cell::RefCell,
  future::ready,
  ops::Deref,
  pin::pin as pinned,
  rc::Rc,
  sync::{
    Arc,
    atomic::{AtomicI32, Ordering},
  },
  task::{Context, Poll, Waker},
  thread,
};

use smear_resolver::{
  Boxed, Cx, Each, Failure, Holds, Kind, Level, Local, Object, Output, Resolver, Shared, Value,
  object, pin,
};

// The types of the schema, which know no kind.

pub struct Product {
  id: i32,
}

pub struct Review {
  stars: i32,
}

object! { Product = "Product", Review = "Review" }

pub struct First {
  first: i32,
}

impl Product {
  /// As many reviews as were asked for, and none of a product that nobody knows.
  fn reviews(&self, first: i32, stars: i32) -> Result<Vec<Review>, Problem> {
    match self.id {
      0 => Err(Problem::Unknown),
      _ => Ok((0..first).map(|_| Review { stars }).collect()),
    }
  }
}

pub enum Problem {
  Unknown,
}

impl From<Problem> for Failure {
  fn from(problem: Problem) -> Self {
    match problem {
      Problem::Unknown => Self::new("nobody knows this product").with_code("NOT_FOUND"),
    }
  }
}

// What a driver does with a level.

type Answers<K> = Vec<Result<Value<K>, Failure>>;

/// Owns the parents of a level, and lends them to a resolver.
///
/// It says nothing of threads: whether its future can leave this one is what `R`, `P` and the box
/// of the resolver's future say.
async fn level<R, P, T, K, F>(
  shop: impl Deref<Target = R>,
  context: R::Context,
  parents: Vec<Object<K>>,
  resolver: F,
) -> Answers<K>
where
  R: Resolver,
  P: 'static,
  T: Output<K>,
  K: Holds<Each<T>>,
  F: for<'l> Fn(
    &'l R,
    Level<'l, P>,
    &'l First,
    Cx<'l, R>,
  ) -> Boxed<'l, Result<Each<T>, R::Error>, K>,
{
  let args = First { first: 2 };
  let lent: Vec<&P> = parents.iter().filter_map(Object::get).collect();
  match resolver(&shop, Level::of(&lent), &args, Cx::of(&context)).await {
    Ok(each) => each.into_values().collect(),
    Err(problem) => vec![Err(problem.into()); parents.len()],
  }
}

fn products<K: Holds<Product>>(ids: &[i32]) -> Vec<Object<K>> {
  ids.iter().map(|&id| Object::new(Product { id })).collect()
}

/// The stars of each product's reviews, or what a client reads.
fn told<K: Kind>(answers: Answers<K>) -> Vec<Result<Vec<i32>, String>> {
  let stars = |review| match review {
    Value::Object(review) => Object::get::<Review>(&review).map_or(-1, |review| review.stars),
    _ => -1,
  };
  let one = |answer| match answer {
    Ok(Value::List(reviews)) => Ok(reviews.iter().map(stars).collect()),
    Ok(other) => panic!("no list: {other:?}"),
    Err(failure) => Err(Failure::message(&failure).to_owned()),
  };
  answers.into_iter().map(one).collect()
}

fn block_on<T>(future: impl Future<Output = T>) -> T {
  let mut future = pinned!(future);
  let mut cx = Context::from_waker(Waker::noop());
  loop {
    if let Poll::Ready(value) = future.as_mut().poll(&mut cx) {
      return value;
    }
    thread::yield_now();
  }
}

// Futures that move between threads.

mod shared {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> impl Future<Output = Result<Each<Vec<Review>>, Self::Error>> + Send;
  }

  /// It counts what it was asked, on whichever thread.
  pub struct Shop(pub AtomicI32);

  impl Resolver for Shop {
    type Context = Arc<str>;
    type Error = Problem;
  }

  impl Shop {
    /// Stands for one query with the keys of a whole level, which it is given as they come.
    async fn query(&self, ids: impl Iterator<Item = i32>) -> i32 {
      ready(()).await;
      assert_eq!(ids.collect::<Vec<_>>(), [7, 0, 9]);
      self.0.fetch_add(1, Ordering::Relaxed)
    }
  }

  impl ProductResolver for Shop {
    async fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> Result<Each<Vec<Review>>, Problem> {
      let asked = self.query(products.iter().map(|product| product.id)).await;
      assert_eq!(&**cx.context(), "Ada");
      Ok(products.try_map(|product| product.reviews(args.first, asked)))
    }
  }
}

#[test]
fn a_level_is_answered_on_another_thread() {
  use shared::{ProductResolver as _, Shop};

  let shop = Arc::new(Shop(AtomicI32::new(4)));
  let future: Boxed<'static, _, Shared> = pin(level(
    Arc::clone(&shop),
    "Ada".into(),
    products::<Shared>(&[7, 0, 9]),
    |shop: &Shop, products, args, cx| pin(shop.reviews(products, args, cx)),
  ));
  let answers = thread::spawn(move || told(block_on(future)))
    .join()
    .unwrap();
  let unknown = Err("nobody knows this product".to_owned());
  assert_eq!(answers, [Ok(vec![4, 4]), unknown, Ok(vec![4, 4])]);
  assert_eq!(shop.0.load(Ordering::Relaxed), 5);
}

// Futures that stay.

mod local {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> impl Future<Output = Result<Each<Vec<Review>>, Self::Error>>;
  }

  /// It remembers who asked, with no lock.
  #[derive(Default)]
  pub struct Core(pub RefCell<Vec<Rc<str>>>);

  impl Resolver for Core {
    type Context = Rc<str>;
    type Error = Problem;
  }

  impl ProductResolver for Core {
    async fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> Result<Each<Vec<Review>>, Problem> {
      let visitor = Rc::clone(cx.context());
      ready(()).await;
      self.0.borrow_mut().push(visitor);
      Ok(products.try_map(|product| product.reviews(args.first, 5)))
    }
  }
}

#[test]
fn a_level_is_answered_on_its_own_thread() {
  use local::{Core, ProductResolver as _};

  let core = Rc::new(Core::default());
  let future: Boxed<'_, _, Local> = pin(level(
    Rc::clone(&core),
    "Ada".into(),
    products::<Local>(&[7]),
    |core: &Core, products, args, cx| pin(core.reviews(products, args, cx)),
  ));
  assert_eq!(told(block_on(future)), [Ok(vec![5, 5])]);
  assert_eq!(*core.0.borrow(), ["Ada".into()]);
}

// No futures.

mod blocking {
  use super::*;

  pub trait ProductResolver: Resolver {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      cx: Cx<'_, Self>,
    ) -> Result<Each<Vec<Review>>, Self::Error>;
  }

  pub struct Till(pub RefCell<i32>);

  impl Resolver for Till {
    type Context = ();
    type Error = Problem;
  }

  impl ProductResolver for Till {
    fn reviews(
      &self,
      products: Level<'_, Product>,
      args: &First,
      _: Cx<'_, Self>,
    ) -> Result<Each<Vec<Review>>, Problem> {
      let stars = self.0.replace_with(|stars| *stars - 1);
      if products.iter().any(|product| product.id < 0) {
        return Err(Problem::Unknown);
      }
      Ok(products.try_map(|product| product.reviews(args.first, stars)))
    }
  }
}

#[test]
fn a_level_is_answered_by_a_plain_call() {
  use blocking::{ProductResolver as _, Till};

  let till = Till(RefCell::new(3));
  let ask = |ids: &[&Product]| {
    let each = till.reviews(Level::of(ids), &First { first: 1 }, Cx::of(&()))?;
    Ok::<_, Problem>(told::<Local>(each.into_values().collect()))
  };
  let (one, two) = (Product { id: 1 }, Product { id: 2 });
  assert!(matches!(ask(&[&one, &two]), Ok(told) if told == [Ok(vec![3]), Ok(vec![3])]));
  // The whole call may fail.
  assert!(matches!(
    ask(&[&one, &Product { id: -1 }]),
    Err(Problem::Unknown)
  ));
}
