use core::{
  convert::Infallible,
  sync::atomic::{AtomicUsize, Ordering},
};

use super::{Each, Level};
use crate::{
  Failure, Holds, Local, Output, Shared, Value,
  testing::{block_on, in_both_kinds, step_back},
};

fn told<T: Copy>(each: &Each<T>) -> Vec<Result<T, &str>> {
  let answers = each.iter();
  answers
    .map(|answer| answer.copied().map_err(Failure::message))
    .collect()
}

#[test]
fn each_parent_has_its_answer_in_order() {
  let level = Level::of(&[&3, &1, &3]);
  let mut asked = 0;
  let each = level.map(|number| {
    asked += 1;
    (asked, number * 10)
  });
  assert_eq!(told(&each), [Ok((1, 30)), Ok((2, 10)), Ok((3, 30))]);
  assert_eq!((level.len(), each.len(), each.is_empty()), (3, 3, false));
  let (parents, answers) = (level.iter(), each.iter());
  assert_eq!((parents.len(), answers.len()), (3, 3));
  assert_eq!(
    (parents.sum::<i32>(), format!("{level:?}")),
    (7, "[3, 1, 3]".to_owned())
  );
}

#[test]
fn one_parent_fails_alone() {
  let each = Level::of(&[&2, &0, &5]).try_map(|&number| match number {
    0 => Err(Failure::new("sold out")),
    _ => Ok(10 / number),
  });
  assert_eq!(told(&each), [Ok(5), Err("sold out"), Ok(2)]);
  let never = Level::of(&[&1, &2]).try_map(|&number| Ok::<_, Infallible>(number));
  assert_eq!(told(&never), [Ok(1), Ok(2)]);
}

#[test]
fn a_level_of_none_has_no_answers() {
  let level: Level<'_, i32> = Level::of(&[]);
  let each = level.map(|number| *number);
  assert!(level.is_empty() && each.is_empty());
  let joined = level.map(async |number| Ok::<_, Failure>(*number)).join();
  assert!(block_on(joined).is_empty());
}

/// Answers when `all` calls of it run at once, and never before.
async fn meet(here: &AtomicUsize, all: usize, number: usize) -> Result<usize, Failure> {
  here.fetch_add(1, Ordering::Relaxed);
  while here.load(Ordering::Relaxed) < all {
    step_back(1).await;
  }
  // The first are the last to end.
  step_back(all.saturating_sub(number).min(9)).await;
  match number % 7 {
    3 => Err(Failure::new("sold out")),
    _ => Ok(number),
  }
}

#[test]
fn a_level_is_awaited_side_by_side() {
  // `join_all` has a way of its own for more than thirty.
  for all in [1, 8, 64] {
    let numbers: Vec<usize> = (0..all).collect();
    let parents: Vec<&usize> = numbers.iter().collect();
    let here = AtomicUsize::new(0);
    let level = Level::of(&parents);
    let each = block_on(level.map(|&number| meet(&here, all, number)).join());
    let expected = numbers.iter().map(|&number| match number % 7 {
      3 => Err("sold out"),
      _ => Ok(number),
    });
    assert_eq!(told(&each), expected.collect::<Vec<_>>());
  }
}

in_both_kinds!(the_values_of_a_level_are_parts_of_one_list);

fn the_values_of_a_level_are_parts_of_one_list<K>()
where
  K: Holds<Each<Vec<i32>>> + Holds<Vec<i32>>,
{
  let each = Level::of(&[&1, &0, &2]).try_map(|&number| match number {
    0 => Err(Failure::new("sold out")),
    _ => Ok(vec![number; 2]),
  });
  let mut values = each.into_values::<K>();
  assert_eq!(values.len(), 3);
  let (first, second, third) = (values.next(), values.next(), values.next());
  assert!(values.next().is_none());
  drop(values);
  let Some(Ok(Value::List(first))) = first else {
    panic!("a list");
  };
  assert_eq!(
    format!("{first:?} {:?}", first.item(2)),
    "[Int(1), Int(1)] None"
  );
  let failure = second.and_then(Result::err);
  assert_eq!(failure.as_ref().map(Failure::message), Some("sold out"));
  assert_eq!(format!("{third:?}"), "Some(Ok(List([Int(2), Int(2)])))");
}

/// The form of a method that a build writes for a shared program.
trait ProductResolver {
  fn stocks(&self, products: Level<'_, i32>) -> impl Future<Output = Each<i32>> + Send;
}

struct Shop;

impl Shop {
  async fn stock(&self, number: &i32) -> Result<i32, Failure> {
    step_back(1).await;
    Ok(*number)
  }
}

impl ProductResolver for Shop {
  async fn stocks(&self, products: Level<'_, i32>) -> Each<i32> {
    products.map(|number| self.stock(number)).join().await
  }
}

#[test]
fn what_is_joined_goes_where_its_futures_go() {
  let each = block_on(Shop.stocks(Level::of(&[&4, &5])));
  assert_eq!(told(&each), [Ok(4), Ok(5)]);
}

/// A leaf is the same value under both kinds, whoever owns it.
#[test]
fn a_leaf_needs_no_owner() {
  let shared: Value<Shared> = 5.into_value();
  let local: Value<Local> = 5.into_value();
  assert_eq!(format!("{shared:?} {local:?}"), "Int(5) Int(5)");
}
