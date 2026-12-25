//! What a value costs, in allocations: one for all that a resolver made, and none for a part of it.

use std::{
  alloc::{GlobalAlloc, Layout, System},
  cell::Cell,
};

use smear_resolver::{
  Each, Failure, Held, Holds, Level, Local, Output, Shared, Utf8Bytes, Value, object,
};

thread_local! {
  static ALLOCATIONS: Cell<usize> = const { Cell::new(0) };
}

struct Counting;

#[global_allocator]
static ALLOCATOR: Counting = Counting;

// SAFETY: it is the system's allocator, and a count that allocates nothing.
unsafe impl GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    let _ = ALLOCATIONS.try_with(|count| count.set(count.get() + 1));
    // SAFETY: as the caller says.
    unsafe { System.alloc(layout) }
  }

  unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
    // SAFETY: as the caller says.
    unsafe { System.dealloc(pointer, layout) }
  }
}

/// What `run` answers, and how often it allocated on this thread.
fn counted<T>(run: impl FnOnce() -> T) -> (T, usize) {
  let before = ALLOCATIONS.get();
  let answer = run();
  (answer, ALLOCATIONS.get() - before)
}

struct Money {
  cents: i32,
}

struct Product {
  name: Utf8Bytes,
  price: Money,
  stars: Option<i32>,
}

object! { Product = "Product", Money = "Money" }

fn products(count: usize) -> Vec<Product> {
  let product = |_| Product {
    name: "tea".into(),
    price: Money { cents: 250 },
    stars: Some(5),
  };
  (0..count).map(product).collect()
}

/// Reads four fields of `product`, as a table does, and answers its price.
fn read<K: Holds<Money>>(product: &Product, part: &Held<Money, K>) -> i32 {
  let price = Output::<K>::view(part.lend());
  let name = Output::<K>::into_value(product.name.clone());
  let (Value::Object(price), Value::<K>::Text(name)) = (price, name) else {
    panic!("an object and a text");
  };
  let cents = price.get::<Money>().map(|money| money.cents);
  assert_eq!((&*name, product.stars), ("tea", Some(5)));
  cents.unwrap()
}

fn a_list_has_one_owner_and_a_part_costs_nothing<K>()
where
  K: Holds<Vec<Product>> + Holds<Product> + Holds<Money>,
{
  let made = products(1_000);
  let (value, allocations) = counted(|| Output::<K>::into_value(made));
  assert_eq!(allocations, 1);
  let Value::List(list) = value else {
    panic!("a list");
  };
  let (cents, allocations) = counted(|| {
    let cents = list.iter().map(|product| {
      let Value::Object(product) = product else {
        panic!("a product");
      };
      product.clone().get::<Product>().unwrap().price.cents
    });
    cents.sum::<i32>()
  });
  assert_eq!((cents, allocations), (250_000, 0));
}

fn a_part_of_a_part_costs_nothing<K: Holds<Product> + Holds<Money>>() {
  let product = Held::<_, K>::new(products(1).remove(0));
  let (cents, allocations) = counted(|| {
    let price = product.lend().part(|product| &product.price).keep();
    read(product.get(), &price)
  });
  assert_eq!((cents, allocations), (250, 0));
}

fn a_level_costs_the_same_for_any_number_of_parents<K: Holds<Each<i32>>>() {
  let cost = |parents: usize| {
    let numbers: Vec<i32> = (0..).take(parents).collect();
    let level: Vec<&i32> = numbers.iter().collect();
    let (each, map) = counted(|| {
      Level::of(&level).try_map(|&number| match number {
        3 => Err(Failure::new("sold out")),
        _ => Ok(number),
      })
    });
    let (values, owner) = counted(|| each.into_values::<K>());
    let (sum, each_value) = counted(|| {
      let numbers = values.map(|value| match value {
        Ok(Value::Int(number)) => number,
        _ => 0,
      });
      numbers.sum::<i64>()
    });
    assert_eq!(sum, (0..).take(parents).sum::<i64>() - 3);
    (map, owner, each_value)
  };
  // The list of answers and one failure, an owner for the list, and nothing for a value.
  assert_eq!((cost(16), cost(1_024)), ((2, 1, 0), (2, 1, 0)));
}

#[test]
fn a_shared_program() {
  a_list_has_one_owner_and_a_part_costs_nothing::<Shared>();
  a_part_of_a_part_costs_nothing::<Shared>();
  a_level_costs_the_same_for_any_number_of_parents::<Shared>();
}

#[test]
fn a_local_program() {
  a_list_has_one_owner_and_a_part_costs_nothing::<Local>();
  a_part_of_a_part_costs_nothing::<Local>();
  a_level_costs_the_same_for_any_number_of_parents::<Local>();
}
