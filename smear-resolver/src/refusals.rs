//! What rustc refuses, asked from outside the crate.
//!
//! Each `compile_fail` stands before a twin that compiles and differs only in what the row is
//! about. A `compile_fail` passes for any error, a typo included, so the twin says that it is this
//! one. A code is checked by a nightly rustdoc alone. Six errors here have none.

/// A shared program holds nothing that cannot cross threads.
///
/// ```compile_fail,E0277
/// use std::rc::Rc;
///
/// use smear_resolver::{Held, Shared};
///
/// let name: Held<Rc<str>, Shared> = Held::new("tea".into());
/// ```
///
/// ```
/// use std::rc::Rc;
///
/// use smear_resolver::{Held, Local};
///
/// let name: Held<Rc<str>, Local> = Held::new("tea".into());
/// ```
mod an_rc_in_a_shared_program {}

/// Nor does an object of its schema have one in it.
///
/// ```compile_fail,E0277
/// use smear_resolver::{Output, Shared, Value, object};
///
/// struct Row {
///   name: std::rc::Rc<str>,
/// }
///
/// object!(Row = "Product");
///
/// let row = Row { name: "tea".into() };
/// let value: Value<Shared> = row.into_value();
/// ```
///
/// ```
/// use smear_resolver::{Local, Output, Value, object};
///
/// struct Row {
///   name: std::rc::Rc<str>,
/// }
///
/// object!(Row = "Product");
///
/// let row = Row { name: "tea".into() };
/// let value: Value<Local> = row.into_value();
/// ```
mod an_rc_in_an_object {}

/// Nor does a future of it hold one over an `.await`. This error has no code.
///
/// ```compile_fail
/// use std::{future::ready, rc::Rc};
///
/// use smear_resolver::{Boxed, Shared, pin};
///
/// let future: Boxed<'_, (), Shared> = pin(async {
///   let kept = Rc::new(1);
///   ready(()).await;
///   drop(kept);
/// });
/// ```
///
/// ```
/// use std::{future::ready, rc::Rc};
///
/// use smear_resolver::{Boxed, Local, pin};
///
/// let future: Boxed<'_, (), Local> = pin(async {
///   let kept = Rc::new(1);
///   ready(()).await;
///   drop(kept);
/// });
/// ```
mod an_rc_over_an_await {}

/// A shop of a shared program has no `RefCell`, since the futures of its resolvers borrow it. This
/// error has no code.
///
/// ```compile_fail
/// use std::cell::RefCell;
///
/// use smear_resolver::{Each, Level};
///
/// trait ProductResolver {
///   fn stock(&self, products: Level<'_, u8>) -> impl Future<Output = Each<i32>> + Send;
/// }
///
/// struct Shop(RefCell<i32>);
///
/// impl ProductResolver for Shop {
///   async fn stock(&self, products: Level<'_, u8>) -> Each<i32> {
///     let stock = self.0.replace(1);
///     products.map(|_| stock)
///   }
/// }
/// ```
///
/// ```
/// use std::sync::Mutex;
///
/// use smear_resolver::{Each, Level};
///
/// trait ProductResolver {
///   fn stock(&self, products: Level<'_, u8>) -> impl Future<Output = Each<i32>> + Send;
/// }
///
/// struct Shop(Mutex<i32>);
///
/// impl ProductResolver for Shop {
///   async fn stock(&self, products: Level<'_, u8>) -> Each<i32> {
///     let stock = *self.0.lock().unwrap();
///     products.map(|_| stock)
///   }
/// }
/// ```
mod a_refcell_in_a_shared_shop {}

/// What a local program holds stays on its thread.
///
/// ```compile_fail,E0277
/// use smear_resolver::{Held, Local};
///
/// let one: Held<i32, Local> = Held::new(1);
/// std::thread::spawn(move || drop(one)).join().unwrap();
/// ```
///
/// ```
/// use smear_resolver::{Held, Shared};
///
/// let one: Held<i32, Shared> = Held::new(1);
/// std::thread::spawn(move || drop(one)).join().unwrap();
/// ```
mod a_local_value_on_another_thread {}

/// And so do its futures.
///
/// ```compile_fail,E0277
/// use smear_resolver::{Boxed, Local, pin};
///
/// let future: Boxed<'_, i32, Local> = pin(async { 1 });
/// std::thread::spawn(move || drop(future)).join().unwrap();
/// ```
///
/// ```
/// use smear_resolver::{Boxed, Shared, pin};
///
/// let future: Boxed<'_, i32, Shared> = pin(async { 1 });
/// std::thread::spawn(move || drop(future)).join().unwrap();
/// ```
mod a_local_future_on_another_thread {}

/// A part of a shared program that can be read by one thread alone is not sent, wherever it stands.
/// A `Cell` that lives for ever is a part of anything.
///
/// ```compile_fail,E0277
/// use std::cell::Cell;
///
/// use smear_resolver::Held;
///
/// let nothing: Held<()> = Held::new(());
/// let cell = nothing.part(|()| &*Box::leak(Box::new(Cell::new(1))));
/// std::thread::spawn(move || cell.get().get()).join().unwrap();
/// ```
///
/// ```
/// use std::sync::atomic::{AtomicI32, Ordering};
///
/// use smear_resolver::Held;
///
/// let nothing: Held<()> = Held::new(());
/// let atom = nothing.part(|()| &*Box::leak(Box::new(AtomicI32::new(1))));
/// std::thread::spawn(move || atom.get().load(Ordering::Relaxed)).join().unwrap();
/// ```
mod a_cell_on_another_thread {}

/// A getter answers a part of what it is given, and nothing that it captured. This error has no
/// code. `Held::part` asks for it, and so do the three below, each in a signature of its own.
///
/// ```compile_fail
/// use smear_resolver::Held;
///
/// fn first(pair: Held<(i32, i32)>, short: &i32) -> Held<i32> {
///   pair.part(|_| short)
/// }
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// fn first(pair: Held<(i32, i32)>, _: &i32) -> Held<i32> {
///   pair.part(|pair| &pair.0)
/// }
/// ```
mod a_captured_reference {}

/// `Held::try_part`.
///
/// ```compile_fail
/// use smear_resolver::Held;
///
/// fn first(pair: Held<(i32, i32)>, short: &i32) -> Option<Held<i32>> {
///   pair.try_part(|_| Some(short))
/// }
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// fn first(pair: Held<(i32, i32)>, _: &i32) -> Option<Held<i32>> {
///   pair.try_part(|pair| Some(&pair.0))
/// }
/// ```
mod a_captured_reference_in_try_part {}

/// `Lent::part`.
///
/// ```compile_fail
/// use smear_resolver::Held;
///
/// fn first(pair: &Held<(i32, i32)>, short: &i32) -> Held<i32> {
///   pair.lend().part(|_| short).keep()
/// }
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// fn first(pair: &Held<(i32, i32)>, _: &i32) -> Held<i32> {
///   pair.lend().part(|pair| &pair.0).keep()
/// }
/// ```
mod a_captured_reference_in_what_is_lent {}

/// `Lent::try_part`.
///
/// ```compile_fail
/// use smear_resolver::{Held, Lent};
///
/// fn first(pair: &Held<(i32, i32)>, short: &i32) -> Option<Held<i32>> {
///   pair.lend().try_part(|_| Some(short)).map(Lent::keep)
/// }
/// ```
///
/// ```
/// use smear_resolver::{Held, Lent};
///
/// fn first(pair: &Held<(i32, i32)>, _: &i32) -> Option<Held<i32>> {
///   pair.lend().try_part(|pair| Some(&pair.0)).map(Lent::keep)
/// }
/// ```
mod a_captured_reference_in_try_part_of_what_is_lent {}

/// Nor a part of another value, whose owner would not be kept.
///
/// ```compile_fail,E0515
/// use smear_resolver::Held;
///
/// fn either(one: Held<i32>, other: Held<i32>) -> Held<i32> {
///   one.part(move |_| other.get())
/// }
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// fn either(_: Held<i32>, other: Held<i32>) -> Held<i32> {
///   other.part(move |other| other)
/// }
/// ```
mod a_captured_owner {}

/// The entries of a map are asked of it for every lifetime too, and not for the one that it happens
/// to be lent for.
///
/// ```compile_fail,E0277
/// use smear_resolver::Held;
///
/// struct Stock(Vec<(u8, u8)>);
///
/// impl IntoIterator for &'static Stock {
///   type Item = (&'static u8, &'static u8);
///   type IntoIter = std::vec::IntoIter<Self::Item>;
///
///   fn into_iter(self) -> Self::IntoIter {
///     let entries = self.0.iter().map(|(key, value)| (key, value));
///     entries.collect::<Vec<_>>().into_iter()
///   }
/// }
///
/// let stock: Held<Stock> = Held::new(Stock(vec![(1, 2)]));
/// let stock: &'static Held<Stock> = Box::leak(Box::new(stock));
/// assert_eq!(stock.lend().entries::<u8, u8>().count(), 1);
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// struct Stock(Vec<(u8, u8)>);
///
/// impl<'s> IntoIterator for &'s Stock {
///   type Item = (&'s u8, &'s u8);
///   type IntoIter = std::vec::IntoIter<Self::Item>;
///
///   fn into_iter(self) -> Self::IntoIter {
///     let entries = self.0.iter().map(|(key, value)| (key, value));
///     entries.collect::<Vec<_>>().into_iter()
///   }
/// }
///
/// let stock: Held<Stock> = Held::new(Stock(vec![(1, 2)]));
/// let stock: &'static Held<Stock> = Box::leak(Box::new(stock));
/// assert_eq!(stock.lend().entries::<u8, u8>().count(), 1);
/// ```
mod the_entries_of_one_lifetime {}

/// What is held lives as long as it is held, so it borrows nothing.
///
/// ```compile_fail,E0597
/// use smear_resolver::Held;
///
/// let held: Held<&str> = {
///   let name = String::from("tea");
///   Held::new(&*name)
/// };
/// ```
///
/// ```
/// use smear_resolver::Held;
///
/// let held: Held<String> = {
///   let name = String::from("tea");
///   Held::new(name)
/// };
/// ```
mod a_borrowed_value {}

/// There are two kinds of program.
///
/// ```compile_fail,E0277
/// use smear_resolver::Kind;
///
/// #[derive(Clone, Copy, Debug)]
/// struct Third;
///
/// impl Kind for Third {}
/// ```
///
/// ```
/// use smear_resolver::{Kind, Local, Shared};
///
/// fn kind<K: Kind>(_: K) {}
///
/// kind(Shared);
/// kind(Local);
/// ```
mod a_third_kind {}

/// Nobody else says what a kind can hold.
///
/// ```compile_fail,E0119
/// use smear_resolver::{Holds, Shared};
///
/// struct Row(std::rc::Rc<str>);
///
/// impl Holds<Row> for Shared {}
/// ```
///
/// That is the overlap with this crate's own impl, which rustc sees where `Row` may be `Send` one
/// day. Where it cannot be, `hold` still has an argument whose type nobody else can name.
///
/// ```compile_fail,E0050
/// use smear_resolver::{Held, Holds, Kind, Shared};
///
/// trait Stock {}
/// struct Row(&'static dyn Stock);
///
/// impl Holds<Row> for Shared {
///   fn hold(_: Row) -> Held<Row> {
///     loop {}
///   }
///
///   fn erase(_: &Row) -> &<Shared as Kind>::Any {
///     &()
///   }
/// }
/// ```
///
/// ```
/// use smear_resolver::{Holds, Local, Shared};
///
/// struct Row(std::rc::Rc<str>);
///
/// fn holds<K: Holds<T>, T: 'static>() {}
///
/// holds::<Local, Row>();
/// holds::<Shared, String>();
/// ```
mod a_kind_that_holds_more {}

/// Only a level makes the answers of a level, so there is one for each parent.
///
/// ```compile_fail,E0423
/// use smear_resolver::{Each, Failure};
///
/// let each: Each<i32> = Each(vec![Ok(1), Err(Failure::new("sold out"))]);
/// ```
///
/// ```
/// use smear_resolver::{Each, Failure, Level};
///
/// let each: Each<i32> = Level::of(&[&1, &0]).try_map(|&number| match number {
///   0 => Err(Failure::new("sold out")),
///   _ => Ok(number),
/// });
/// ```
mod answers_by_hand {}

/// The lifetimes of what a call lends are written in an `async fn`.
///
/// ```compile_fail,E0726
/// use smear_resolver::{Each, Level};
///
/// async fn stock(products: Level<u8>) -> Each<i32> {
///   products.map(|_| 1)
/// }
/// ```
///
/// ```
/// use smear_resolver::{Each, Level};
///
/// async fn stock(products: Level<'_, u8>) -> Each<i32> {
///   products.map(|_| 1)
/// }
/// ```
mod the_short_form_in_an_async_fn {}

/// An argument is read into a type that says how.
///
/// ```compile_fail,E0277
/// use smear_resolver::arguments;
///
/// struct Colour;
/// struct Paint {
///   colour: Colour,
/// }
///
/// arguments!(Paint { colour: "colour" });
/// ```
///
/// ```
/// use smear_resolver::{arguments, enumeration};
///
/// enum Colour {
///   Red,
///   Green,
/// }
/// enumeration!(Colour = "Colour" { Red = "RED", Green = "GREEN" });
///
/// struct Paint {
///   colour: Colour,
/// }
///
/// arguments!(Paint { colour: "colour" });
/// ```
mod an_argument_that_nothing_reads {}

/// The arguments of a field say what they hold.
///
/// ```compile_fail,E0277
/// use smear_resolver::{Answer, Failure, Resolver, now, object};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
/// struct Size {
///   size: i32,
/// }
///
/// let picture: Answer<Shop, Product> =
///   now(|_: &Shop, _: &Product, args: &Size, _| Ok::<_, Failure>(args.size));
/// ```
///
/// ```
/// use smear_resolver::{Answer, Failure, Resolver, arguments, now, object};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
/// struct Size {
///   size: i32,
/// }
/// arguments!(Size { size: "size" });
///
/// let picture: Answer<Shop, Product> =
///   now(|_: &Shop, _: &Product, args: &Size, _| Ok::<_, Failure>(args.size));
/// ```
mod arguments_that_say_nothing {}

/// Two fields of `arguments!` do not read one name.
///
/// ```compile_fail,E0080
/// use smear_resolver::arguments;
///
/// struct Pair {
///   first: i32,
///   second: i32,
/// }
///
/// arguments!(Pair { first: "first", second: "first" });
/// ```
///
/// ```
/// use smear_resolver::arguments;
///
/// struct Pair {
///   first: i32,
///   second: i32,
/// }
///
/// arguments!(Pair { first: "first", second: "second" });
/// ```
mod an_argument_read_twice {}

/// Nor do two fields of `input!`.
///
/// ```compile_fail,E0080
/// use smear_resolver::input;
///
/// struct Filter {
///   min: i32,
///   max: i32,
/// }
///
/// input!(Filter = "Filter" { min: "min", max: "min" });
/// ```
///
/// ```
/// use smear_resolver::input;
///
/// struct Filter {
///   min: i32,
///   max: i32,
/// }
///
/// input!(Filter = "Filter" { min: "min", max: "max" });
/// ```
mod an_input_field_read_twice {}

/// A shared table has no shop that stays on its thread, whether its answers wait or block.
///
/// ```compile_fail,E0277
/// use std::cell::RefCell;
///
/// use smear_resolver::{Answer, Failure, Level, Resolver, Shared, blocking};
///
/// struct Till(RefCell<i32>);
/// impl Resolver for Till {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
///
/// let stock: Answer<Till, Product, Shared> =
///   blocking(|till: &Till, products: Level<'_, Product>, _: &(), _| {
///     Ok::<_, Failure>(products.map(|_| 1))
///   });
/// ```
///
/// ```
/// use std::cell::RefCell;
///
/// use smear_resolver::{Answer, Failure, Level, Local, Resolver, blocking};
///
/// struct Till(RefCell<i32>);
/// impl Resolver for Till {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
///
/// let stock: Answer<Till, Product, Local> =
///   blocking(|till: &Till, products: Level<'_, Product>, _: &(), _| {
///     Ok::<_, Failure>(products.map(|_| 1))
///   });
/// ```
mod a_local_shop_in_a_shared_table {}

/// Nor a row that cannot cross threads among its answers.
///
/// ```compile_fail,E0277
/// use std::rc::Rc;
///
/// use smear_resolver::{Answer, Failure, Level, Resolver, Shared, blocking, object};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
/// struct Review(Rc<str>);
/// object!(Review = "Review");
///
/// let best: Answer<Shop, Product, Shared> =
///   blocking(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
///     Ok::<_, Failure>(products.map(|_| Review("good".into())))
///   });
/// ```
///
/// ```
/// use std::rc::Rc;
///
/// use smear_resolver::{Answer, Failure, Level, Local, Resolver, blocking, object};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
/// struct Review(Rc<str>);
/// object!(Review = "Review");
///
/// let best: Answer<Shop, Product, Local> =
///   blocking(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
///     Ok::<_, Failure>(products.map(|_| Review("good".into())))
///   });
/// ```
mod a_local_row_from_a_shared_table {}

/// Nor does a shared table read a row that no shared program can hold.
///
/// ```compile_fail,E0277
/// use std::rc::Rc;
///
/// use smear_resolver::{Failure, ObjectAnswers, Resolver, Shared, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Row(Rc<str>);
///
/// let product: ObjectAnswers<Shop, Shared> =
///   object("Product", [("empty", read(|row: &Row| row.0.is_empty()))]);
/// ```
///
/// ```
/// use std::rc::Rc;
///
/// use smear_resolver::{Failure, Local, ObjectAnswers, Resolver, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Row(Rc<str>);
///
/// let product: ObjectAnswers<Shop, Local> =
///   object("Product", [("empty", read(|row: &Row| row.0.is_empty()))]);
/// ```
mod a_row_that_a_shared_table_cannot_hold {}

/// The answers of one object read one Rust type.
///
/// ```compile_fail,E0308
/// use smear_resolver::{Failure, ObjectAnswers, Resolver, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product(i32);
/// struct Review(i32);
///
/// let product: ObjectAnswers<Shop> = object(
///   "Product",
///   [
///     ("id", read(|product: &Product| product.0)),
///     ("stars", read(|review: &Review| review.0)),
///   ],
/// );
/// ```
///
/// ```
/// use smear_resolver::{Failure, ObjectAnswers, Resolver, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product(i32);
///
/// let product: ObjectAnswers<Shop> = object(
///   "Product",
///   [
///     ("id", read(|product: &Product| product.0)),
///     ("stars", read(|product: &Product| product.0)),
///   ],
/// );
/// ```
mod two_parents_of_one_object {}

/// A level is answered for each of its parents.
///
/// ```compile_fail,E0308
/// use smear_resolver::{Answer, Failure, Level, Resolver, level, pin};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
///
/// let stock: Answer<Shop, Product> = level(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
///   pin(async move { Ok::<_, Failure>(1) })
/// });
/// ```
///
/// ```
/// use smear_resolver::{Answer, Failure, Level, Resolver, level, pin};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product;
///
/// let stock: Answer<Shop, Product> = level(|_: &Shop, products: Level<'_, Product>, _: &(), _| {
///   pin(async move { Ok::<_, Failure>(products.map(|_| 1)) })
/// });
/// ```
mod one_answer_for_a_level {}
