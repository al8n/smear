//! Who answers each field of a schema: a table that is put together of values.

use core::{
  any::{Any, TypeId, type_name},
  fmt,
  future::{Ready, ready},
  iter,
  marker::PhantomData,
  num::NonZeroUsize,
  pin::Pin,
  ptr::NonNull,
  task::{Context, Poll},
};
use std::{collections::BTreeMap, format, string::String, sync::Arc, vec, vec::Vec};

use crate::{
  Arguments, Boxed, Boxes, Cx, Each, Failure, Fields, Held, Holds, Kind, Level, Local, Member,
  Object, Output, OutputKind, Resolver, Shared, Type, Value, Written,
  input::Reads,
  kind::sealed::{TOKEN, Token},
  pin,
  resolver::{Parts, Want, Wanted},
};

pub(crate) mod check;
#[cfg(test)]
mod tests;

/// The parent of a root field, which has no value.
#[derive(Clone, Copy, Debug)]
pub struct Root;

/// The Rust type of the parents that an answer is given.
#[derive(Clone, Copy)]
pub(crate) struct Parent {
  id: TypeId,
  pub(crate) name: &'static str,
}

impl Parent {
  fn of<P: 'static>() -> Self {
    Self {
      id: TypeId::of::<P>(),
      name: type_name::<P>(),
    }
  }

  /// Whether the answer is that of a root field.
  pub(crate) fn is_root(self) -> bool {
    self.is(Self::of::<Root>())
  }

  /// Whether the two are one type.
  pub(crate) fn is(self, other: Self) -> bool {
    self.id == other.id
  }
}

/// A root as a `P`, where `P` is [`Root`]: it has no value, so it is in no row.
fn no_value<'r, P: 'static>() -> Option<&'r P> {
  (&Root as &dyn Any).downcast_ref()
}

/// How one field of an object is answered, whose parents are `P`. Nothing runs until somebody asks
/// for the field.
///
/// The functions of this crate make one, and [`object`] takes it under the name of its field:
///
/// ```
/// use smear_resolver::{Answer, Failure, Resolver, Utf8Bytes, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product {
///   id: Utf8Bytes,
/// }
///
/// let id: Answer<Shop, Product> = read(|product: &Product| product.id.clone());
/// let product = object("Product", [("id", id)]);
/// assert_eq!(format!("{product:?}"), r#"Product(["id"])"#);
/// ```
pub struct Answer<R: Resolver, P, K: Kind = Shared> {
  way: Way<R, K>,
  gives: Type,
  gives_kind: Option<OutputKind>,
  takes: Vec<Member<K>>,
  parent: PhantomData<fn(P)>,
}

/// What a field gives that is answered at once.
type Now<K> = Result<Value<K>, Failure>;

/// Answers one parent at once.
type AtOnce<R, K> =
  dyn for<'c> Fn(&'c R, &'c Object<K>, &'c Fields<K>, Cx<'c, R>) -> Now<K> + Send + Sync;

pub(crate) enum Way<R: Resolver, K: Kind> {
  AtOnce(Arc<AtOnce<R, K>>),
  Later(Arc<dyn Levels<R, K>>),
  Blocks(Arc<dyn Levels<R, K>>),
}

/// The answers of a call, one for each parent.
pub(crate) type Done<K> = Vec<Result<Value<K>, Failure>>;

// ---- at once

fn at_once<R: Resolver, P: 'static, T: Output<K>, K: Kind>(
  takes: Vec<Member<K>>,
  answer: impl for<'c> Fn(&'c R, &'c Object<K>, &'c Fields<K>, Cx<'c, R>) -> Now<K>
  + Send
  + Sync
  + 'static,
) -> Answer<R, P, K> {
  Answer {
    way: Way::AtOnce(Arc::new(answer)),
    gives: T::describe(),
    gives_kind: T::__kind(),
    takes,
    parent: PhantomData,
  }
}

/// The parent, which is a `P` wherever the table was given the rows that it was written for.
///
/// Any object stands for a root, which has no value. A field can be of a root's type, as `relay:
/// Query!` is, and answers a row of its own.
fn parent<P: 'static, K: Kind>(object: &Object<K>) -> Result<&P, Failure> {
  object
    .get()
    .or_else(no_value)
    .ok_or_else(|| foreign::<P, K>(object))
}

fn foreign<P: 'static, K: Kind>(object: &Object<K>) -> Failure {
  let (name, wanted) = (object.name(), type_name::<P>());
  Failure::internal(format!(
    "this `{name}` is not the `{wanted}` that its fields are read off"
  ))
}

/// Makes the field's value of its parent: `read(|product: &Product| product.id.clone())`.
pub fn read<R: Resolver, P: 'static, T: Output<K>, K: Kind>(
  read: impl Fn(&P) -> T + Send + Sync + 'static,
) -> Answer<R, P, K> {
  at_once::<R, P, T, K>(Vec::new(), move |_, object, written, _| {
    written.only(&[])?;
    Ok(read(parent(object)?).into_value())
  })
}

/// The same for a row that may not decode.
pub fn try_read<R: Resolver, P: 'static, T: Output<K>, E: Into<Failure>, K: Kind>(
  read: impl Fn(&P) -> Result<T, E> + Send + Sync + 'static,
) -> Answer<R, P, K> {
  at_once::<R, P, T, K>(Vec::new(), move |_, object, written, _| {
    written.only(&[])?;
    read(parent(object)?).map(T::into_value).map_err(Into::into)
  })
}

/// Lends a part of the parent, which is shared and not copied: `lend(|product: &Product|
/// &product.price)`.
pub fn lend<R: Resolver, P: 'static, T: Output<K>, K: Kind>(
  part: impl for<'x> Fn(&'x P) -> &'x T + Send + Sync + 'static,
) -> Answer<R, P, K> {
  at_once::<R, P, T, K>(Vec::new(), move |_, object, written, _| {
    written.only(&[])?;
    let lent = object.lend().try_part(|any| {
      K::plain(any)
        .downcast_ref::<P>()
        .or_else(no_value)
        .map(&part)
    });
    lent.map(T::view).ok_or_else(|| foreign::<P, K>(object))
  })
}

/// Lends a part that may not be there, in whose place the field is `null`:
/// `lend_option(|product: &Product| product.prices.first())`.
pub fn lend_option<R: Resolver, P: 'static, T: Output<K>, K: Kind>(
  part: impl for<'x> Fn(&'x P) -> Option<&'x T> + Send + Sync + 'static,
) -> Answer<R, P, K> {
  at_once::<R, P, Option<T>, K>(Vec::new(), move |_, object, written, _| {
    written.only(&[])?;
    let lent = object
      .lend()
      .try_part(|any| part(K::plain(any).downcast_ref().or_else(no_value)?));
    match lent {
      Some(lent) => Ok(T::view(lent)),
      None => parent::<P, K>(object).map(|_| Value::Null),
    }
  })
}

/// [`lend`] for a row that may not decode.
pub fn try_lend<R: Resolver, P: 'static, T: Output<K>, E: Into<Failure>, K: Kind>(
  part: impl for<'x> Fn(&'x P) -> Result<&'x T, E> + Send + Sync + 'static,
) -> Answer<R, P, K> {
  at_once::<R, P, T, K>(Vec::new(), move |_, object, written, _| {
    written.only(&[])?;
    let mut failure = None;
    let lent = object.lend().try_part(|any| {
      let part = part(K::plain(any).downcast_ref::<P>().or_else(no_value)?);
      part.map_err(|error| failure = Some(error.into())).ok()
    });
    lent
      .map(T::view)
      .ok_or_else(|| failure.unwrap_or_else(|| foreign::<P, K>(object)))
  })
}

/// Answers one parent at once, by a plain function that is given the arguments too.
pub fn now<R, P, A, T, E, K>(
  answer: impl for<'c> Fn(&'c R, &'c P, &'c A, Cx<'c, R>) -> Result<T, E> + Send + Sync + 'static,
) -> Answer<R, P, K>
where
  R: Resolver,
  P: 'static,
  A: Arguments<K>,
  T: Output<K>,
  E: Into<Failure>,
  K: Kind,
{
  at_once::<R, P, T, K>(A::describe(), move |resolver, object, written, cx| {
    let (parent, args) = (parent(object)?, A::read(written)?);
    answer(resolver, parent, &args, cx)
      .map(T::into_value)
      .map_err(Into::into)
  })
}

// ---- later, for a whole level

/// What answers a level: one of the three below, each around a closure.
pub trait Asks<R: Resolver, P, A, T, E, K: Kind> {
  #[doc(hidden)]
  fn ask<'l>(
    &'l self,
    resolver: &'l R,
    parents: Level<'l, P>,
    args: &'l A,
    cx: Cx<'l, R>,
    _: Token,
  ) -> Boxed<'l, Result<Each<T>, E>, K>;
}

/// A closure that answers a level by a future.
pub struct Later<F>(F);

impl<R, P, A, T, E, K, F> Asks<R, P, A, T, E, K> for Later<F>
where
  R: Resolver,
  K: Kind,
  F: for<'l> Fn(&'l R, Level<'l, P>, &'l A, Cx<'l, R>) -> Boxed<'l, Result<Each<T>, E>, K>,
{
  fn ask<'l>(
    &'l self,
    resolver: &'l R,
    parents: Level<'l, P>,
    args: &'l A,
    cx: Cx<'l, R>,
    _: Token,
  ) -> Boxed<'l, Result<Each<T>, E>, K> {
    (self.0)(resolver, parents, args, cx)
  }
}

/// A closure that answers a level by itself, and may block.
pub struct Plain<F, E>(F, PhantomData<fn() -> E>);

impl<R, P, A, T, E, K, F> Asks<R, P, A, T, Failure, K> for Plain<F, E>
where
  R: Resolver,
  E: Into<Failure>,
  K: for<'l> Boxes<'l, Ready<Result<Each<T>, Failure>>>,
  F: for<'l> Fn(&'l R, Level<'l, P>, &'l A, Cx<'l, R>) -> Result<Each<T>, E>,
{
  fn ask<'l>(
    &'l self,
    resolver: &'l R,
    parents: Level<'l, P>,
    args: &'l A,
    cx: Cx<'l, R>,
    _: Token,
  ) -> Boxed<'l, Result<Each<T>, Failure>, K> {
    pin(ready(
      (self.0)(resolver, parents, args, cx).map_err(Into::into),
    ))
  }
}

/// A closure that answers a root field, which has one parent and no value of it.
pub struct Alone<F>(F);

impl<R, A, T, E, K, F> Asks<R, Root, A, T, E, K> for Alone<F>
where
  R: Resolver,
  K: for<'l> Boxes<'l, One<'l, T, E, K>>,
  F: for<'l> Fn(&'l R, &'l A, Cx<'l, R>) -> Boxed<'l, Result<T, E>, K>,
{
  fn ask<'l>(
    &'l self,
    resolver: &'l R,
    _: Level<'l, Root>,
    args: &'l A,
    cx: Cx<'l, R>,
    _: Token,
  ) -> Boxed<'l, Result<Each<T>, E>, K> {
    pin(One((self.0)(resolver, args, cx)))
  }
}

/// The answer of a root field, as an [`Each`] of one: it is that of all its parents.
pub struct One<'l, T, E, K: Kind>(Boxed<'l, Result<T, E>, K>);

impl<T, E, K: Kind> Future for One<'_, T, E, K> {
  type Output = Result<Each<T>, E>;

  fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
    let answer = core::task::ready!(Pin::new(&mut self.0).poll(cx));
    Poll::Ready(answer.map(Each::one))
  }
}

/// A closure that answers a level, with the types that its table does not show.
pub struct LevelOf<P, A, T, E, W> {
  asks: W,
  types: Types<P, A, T, E>,
}

/// The parents, the arguments, the answer and the error of a level.
type Types<P, A, T, E> = PhantomData<fn(P, A) -> (T, E)>;

/// A kind of program that can run the calls of `L`. There is nothing to implement: a [`Shared`]
/// program runs those whose resolver, arguments, parents and answers can cross threads, and a
/// [`Local`] one runs all.
pub trait Runs<L, R: Resolver>: Kind {
  #[doc(hidden)]
  fn run(
    level: Arc<L>,
    field: Name,
    call: Call<R, Self>,
    _: Token,
  ) -> Boxed<'static, Done<Self>, Self>;
}

/// Everything that one call owns.
pub struct Call<R: Resolver, K: Kind> {
  pub(crate) resolver: Held<R, K>,
  pub(crate) context: Held<R::Context, K>,
  /// The parents of the level. A call with no parents asks nobody, for a root field too: a root's
  /// field is called with exactly one parent, which has no value.
  pub(crate) parents: Vec<Object<K>>,
  pub(crate) written: Fields<K>,
  pub(crate) want: Arc<dyn Wanted + Send + Sync>,
  pub(crate) parts: Arc<dyn Parts + Send + Sync>,
}

/// `Product.reviews`.
#[derive(Clone, Copy, Debug)]
pub struct Name {
  of: &'static str,
  field: &'static str,
}

impl<R: Resolver, K: Kind> Call<R, K> {
  fn cx(&self) -> Cx<'_, R> {
    Cx::new(self.context.get(), &*self.parts, Want::new(&*self.want))
  }

  fn lent<P: 'static>(&self) -> Result<Vec<&P>, Failure> {
    // Collected into a `Result`, the length would not be known, and the list would grow by
    // doubling.
    let mut lent = Vec::with_capacity(self.parents.len());
    for object in &self.parents {
      lent.push(parent(object)?);
    }
    Ok(lent)
  }

  /// One answer for each parent, and a report of what went wrong inside.
  fn done<P: 'static, T: Output<K>>(
    self,
    field: Name,
    of: Option<NonZeroUsize>,
    answer: Result<Each<T>, Failure>,
  ) -> Done<K>
  where
    K: Holds<Each<T>>,
  {
    let parents = self.parents.len();
    let done: Done<K> = match answer {
      Ok(each) if of.is_some_and(|of| each.is_from(of)) && each.len() == parents => {
        each.into_values().collect()
      }
      // A root field has one answer, whoever asks for it.
      Ok(each) if each.is_one() && Parent::of::<P>().is_root() && each.len() == 1 => {
        let answers = each.into_values();
        answers
          .flat_map(|answer| iter::repeat_n(answer, parents))
          .collect()
      }
      Ok(_) => vec![Err(Failure::internal("an `Each` of another level was answered")); parents],
      Err(failure) => vec![Err(failure); parents],
    };
    let mut failures = done.iter().filter_map(|answer| answer.as_ref().err());
    if let Some(cause) = failures.find_map(Failure::cause) {
      report(self.resolver.get(), self.context.get(), field, cause);
    }
    done
  }
}

pub(crate) fn report<R: Resolver>(
  resolver: &R,
  context: &R::Context,
  Name { of, field }: Name,
  cause: &(dyn core::error::Error + 'static),
) {
  resolver.report(context, &format!("{of}.{field}"), cause);
}

pub(crate) trait Levels<R: Resolver, K: Kind>: Send + Sync {
  fn call(self: Arc<Self>, field: Name, call: Call<R, K>) -> Boxed<'static, Done<K>, K>;
}

impl<L: Send + Sync, R: Resolver, K: Runs<L, R>> Levels<R, K> for L {
  fn call(self: Arc<Self>, field: Name, call: Call<R, K>) -> Boxed<'static, Done<K>, K> {
    K::run(self, field, call, TOKEN)
  }
}

/// Owns a level, and lends it. It says nothing of threads.
async fn one_level<R, P, A, T, E, W, K>(
  level: Arc<LevelOf<P, A, T, E, W>>,
  field: Name,
  call: Call<R, K>,
) -> Done<K>
where
  R: Resolver,
  P: 'static,
  A: Arguments<K>,
  T: Output<K>,
  E: Into<Failure>,
  W: Asks<R, P, A, T, E, K>,
  K: Holds<Each<T>>,
{
  if call.parents.is_empty() {
    return Vec::new();
  }
  let read = A::read(&call.written).and_then(|args| Ok((args, call.lent::<P>()?)));
  let (of, answer) = match read {
    Ok((args, parents)) => {
      // `parents` is non-empty (`call.parents.is_empty()` returned above) and holds non-zero-sized
      // `&P` references, so its base address stays unique while `answer` is polled.
      let of = NonNull::from(parents.as_slice()).addr();
      let answer = level.asks.ask(
        call.resolver.get(),
        Level::of(&parents),
        &args,
        call.cx(),
        TOKEN,
      );
      (Some(of), answer.await.map_err(Into::into))
    }
    Err(failure) => (None, Err(failure)),
  };
  call.done::<P, T>(field, of, answer)
}

impl<R, P, A, T, E, W> Runs<LevelOf<P, A, T, E, W>, R> for Shared
where
  R: Resolver<Context: Send + Sync> + Send + Sync,
  P: Send + Sync + 'static,
  A: Arguments<Shared> + Send + Sync,
  T: Output<Shared> + Send + Sync,
  E: Into<Failure> + 'static,
  W: Asks<R, P, A, T, E, Shared> + Send + Sync + 'static,
{
  fn run(
    level: Arc<LevelOf<P, A, T, E, W>>,
    field: Name,
    call: Call<R, Self>,
    _: Token,
  ) -> Boxed<'static, Done<Self>, Self> {
    pin(one_level(level, field, call))
  }
}

impl<R, P, A, T, E, W> Runs<LevelOf<P, A, T, E, W>, R> for Local
where
  R: Resolver,
  P: 'static,
  A: Arguments<Local>,
  T: Output<Local>,
  E: Into<Failure> + 'static,
  W: Asks<R, P, A, T, E, Local> + 'static,
{
  fn run(
    level: Arc<LevelOf<P, A, T, E, W>>,
    field: Name,
    call: Call<R, Self>,
    _: Token,
  ) -> Boxed<'static, Done<Self>, Self> {
    pin(one_level(level, field, call))
  }
}

fn later<R, P, A, T, E, W, K>(
  asks: W,
  way: impl FnOnce(Arc<dyn Levels<R, K>>) -> Way<R, K>,
) -> Answer<R, P, K>
where
  R: Resolver,
  A: Arguments<K>,
  T: Output<K>,
  K: Runs<LevelOf<P, A, T, E, W>, R>,
  LevelOf<P, A, T, E, W>: Send + Sync + 'static,
{
  let level = LevelOf {
    asks,
    types: PhantomData,
  };
  Answer {
    way: way(Arc::new(level)),
    gives: T::describe(),
    gives_kind: T::__kind(),
    takes: A::describe(),
    parent: PhantomData,
  }
}

/// Answers a whole level by a future.
pub fn level<R, P, A, T, E, K, F>(answer: F) -> Answer<R, P, K>
where
  R: Resolver,
  A: Arguments<K>,
  T: Output<K>,
  K: Runs<LevelOf<P, A, T, E, Later<F>>, R>,
  F: for<'l> Fn(&'l R, Level<'l, P>, &'l A, Cx<'l, R>) -> Boxed<'l, Result<Each<T>, E>, K>
    + Send
    + Sync
    + 'static,
  LevelOf<P, A, T, E, Later<F>>: 'static,
{
  later(Later(answer), Way::Later)
}

/// Answers a whole level by a plain function, which may block.
pub fn blocking<R, P, A, T, E, K, F>(answer: F) -> Answer<R, P, K>
where
  R: Resolver,
  A: Arguments<K>,
  T: Output<K>,
  K: Runs<LevelOf<P, A, T, Failure, Plain<F, E>>, R>,
  F:
    for<'l> Fn(&'l R, Level<'l, P>, &'l A, Cx<'l, R>) -> Result<Each<T>, E> + Send + Sync + 'static,
  LevelOf<P, A, T, Failure, Plain<F, E>>: 'static,
{
  later(Plain(answer, PhantomData), Way::Blocks)
}

/// Answers a root field by a future. A root's field is called with exactly one parent, which has no
/// value; a call with no parents asks nobody.
pub fn root<R, A, T, E, K, F>(answer: F) -> Answer<R, Root, K>
where
  R: Resolver,
  A: Arguments<K>,
  T: Output<K>,
  K: Runs<LevelOf<Root, A, T, E, Alone<F>>, R>,
  F: for<'l> Fn(&'l R, &'l A, Cx<'l, R>) -> Boxed<'l, Result<T, E>, K> + Send + Sync + 'static,
  LevelOf<Root, A, T, E, Alone<F>>: 'static,
{
  later(Alone(answer), Way::Later)
}

// ---- objects, and the table of them

/// The answers of one object type.
pub struct ObjectAnswers<R: Resolver, K: Kind = Shared> {
  name: &'static str,
  parent: Parent,
  fields: Vec<(&'static str, Field<R, K>)>,
}

/// An [`Answer`] whose parents' type is put away.
pub(crate) struct Field<R: Resolver, K: Kind> {
  way: Way<R, K>,
  pub(crate) gives: Type,
  pub(crate) gives_kind: Option<OutputKind>,
  pub(crate) takes: Vec<Member<K>>,
}

/// The answers of the object type `name`, each by the name of its field.
pub fn object<R: Resolver, P: 'static, K: Holds<P>>(
  name: &'static str,
  fields: impl IntoIterator<Item = (&'static str, Answer<R, P, K>)>,
) -> ObjectAnswers<R, K> {
  let fields = fields.into_iter().map(|(name, answer)| {
    let Answer {
      way,
      gives,
      gives_kind,
      takes,
      ..
    } = answer;
    (
      name,
      Field {
        way,
        gives,
        gives_kind,
        takes,
      },
    )
  });
  ObjectAnswers {
    name,
    parent: Parent::of::<P>(),
    fields: fields.collect(),
  }
}

/// Who answers each field of a schema, collected from objects.
///
/// A type may come in several objects, so that answers written by hand stand beside others:
///
/// ```
/// use smear_resolver::{Answers, Failure, Resolver, object, read};
///
/// struct Shop;
/// impl Resolver for Shop {
///   type Context = ();
///   type Error = Failure;
/// }
///
/// struct Product {
///   stars: i32,
/// }
///
/// let shop: Answers<Shop> = [
///   object("Product", [("stars", read(|product: &Product| product.stars))]),
///   object(
///     "Product",
///     [("rated", read(|product: &Product| product.stars > 0))],
///   ),
/// ]
/// .into_iter()
/// .collect();
/// assert_eq!(
///   format!("{shop:?}"),
///   r#"[Product(["stars"]), Product(["rated"])]"#
/// );
/// ```
pub struct Answers<R: Resolver, K: Kind = Shared>(Vec<ObjectAnswers<R, K>>);

impl<R: Resolver, K: Kind> FromIterator<ObjectAnswers<R, K>> for Answers<R, K> {
  fn from_iter<I: IntoIterator<Item = ObjectAnswers<R, K>>>(objects: I) -> Self {
    Self(objects.into_iter().collect())
  }
}

impl<R: Resolver, P, K: Kind> fmt::Debug for Answer<R, P, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Answer")
      .field("gives", &self.gives)
      .finish_non_exhaustive()
  }
}

impl<R: Resolver, K: Kind> fmt::Debug for ObjectAnswers<R, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let fields = self.fields.iter().map(|(name, _)| name);
    f.debug_tuple(self.name)
      .field(&fields.collect::<Vec<_>>())
      .finish()
  }
}

impl<R: Resolver, K: Kind> fmt::Debug for Answers<R, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(&self.0).finish()
  }
}

/// A table that agrees with a schema, by the numbers that the schema's fields have there.
pub(crate) struct Table<R: Resolver, K: Kind> {
  fields: Vec<Option<(Name, Field<R, K>)>>,
  /// Everything that reads a scalar of the schema's own, by its name there.
  scalars: BTreeMap<String, Vec<Reads<K>>>,
}

impl<R: Resolver, K: Kind> fmt::Debug for Table<R, K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list()
      .entries(self.fields.iter().flatten().map(|(name, _)| name))
      .finish()
  }
}

/// What a field has to be asked with.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Asked {
  /// [`Table::read`], one parent at a time.
  AtOnce,
  /// [`Table::call`], and its future is awaited.
  Later,
  /// The same, and its future blocks the thread that polls it, and is ready then.
  Blocks,
}

impl<R: Resolver, K: Kind> Table<R, K> {
  fn field(&self, number: u32) -> Option<&(Name, Field<R, K>)> {
    self.fields.get(usize::try_from(number).ok()?)?.as_ref()
  }

  /// Reads what a client wrote for the scalar `name` of the schema's own, for its failure alone, as
  /// everything reads it that is given one. A transport asks before it runs anything, so that a
  /// value that is none refuses the request, and not a field of it.
  pub(crate) fn accepts(&self, name: &str, written: &Written<K>) -> Result<(), Failure> {
    let mut readers = self.scalars.get(name).into_iter().flatten();
    readers.try_for_each(|reads| reads(written))
  }

  /// How the field of this number is asked, or `None` where nothing answers it.
  pub(crate) fn asked(&self, number: u32) -> Option<Asked> {
    self.field(number).map(|(_, field)| match field.way {
      Way::AtOnce(_) => Asked::AtOnce,
      Way::Later(_) => Asked::Later,
      Way::Blocks(_) => Asked::Blocks,
    })
  }

  /// Answers one parent at once.
  pub(crate) fn read(
    &self,
    number: u32,
    resolver: &R,
    parent: &Object<K>,
    written: &Fields<K>,
    cx: Cx<'_, R>,
  ) -> Result<Value<K>, Failure> {
    let Some((
      name,
      Field {
        way: Way::AtOnce(answer),
        ..
      },
    )) = self.field(number)
    else {
      return Err(Failure::internal(format!(
        "nothing answers the field {number} at once"
      )));
    };
    let answer = answer(resolver, parent, written, cx);
    if let Some(cause) = answer.as_ref().err().and_then(Failure::cause) {
      report(resolver, cx.context(), *name, cause);
    }
    answer
  }

  /// Asks for a whole level.
  pub(crate) fn call(&self, number: u32, call: Call<R, K>) -> Option<Boxed<'static, Done<K>, K>> {
    match self.field(number)? {
      (
        name,
        Field {
          way: Way::Later(level) | Way::Blocks(level),
          ..
        },
      ) => Some(Arc::clone(level).call(*name, call)),
      _ => None,
    }
  }
}
