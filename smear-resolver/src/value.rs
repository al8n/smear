//! What a field answers: each value is a view of what a resolver made, and copies nothing of it but
//! a `String`.

use core::fmt;
use std::{boxed::Box, string::String, vec::Vec};

use crate::{Held, Holds, Kind, Lent, Shared, Utf8Bytes};

#[cfg(test)]
mod tests;

/// The value of a field.
///
/// No transport is named here: whoever sends a value says how it is written.
#[derive(Clone, Debug)]
#[non_exhaustive]
pub enum Value<K: Kind = Shared> {
  /// There is none.
  Null,
  /// A `Boolean`.
  Bool(bool),
  /// An `Int`, and any whole number of a scalar that has more of them.
  Int(i64),
  /// A `Float`.
  Float(f64),
  /// A `String`, an `ID`, and any other text.
  Text(Utf8Bytes),
  /// A value of an enum, by its name in the schema.
  Enum(&'static str),
  /// A value of an object type.
  Object(Object<K>),
  /// A list.
  List(List<K>),
}

/// A value of an object type, of any Rust type.
///
/// It is a part of what a resolver made, whose type is put away. Its name says which type of the
/// schema it stands for: two types of the schema may share a Rust type behind an interface or a
/// union. Where a field's type is an object, each has a Rust type of its own, and a struct around
/// the row is enough.
pub struct Object<K: Kind = Shared> {
  value: Held<K::Any, K>,
  name: &'static str,
}

impl<K: Kind> Object<K> {
  /// The object that `row` is. A resolver answers this for an interface or a union that has no enum
  /// of its own.
  pub fn new<T: ObjectType + 'static>(row: T) -> Self
  where
    K: Holds<T>,
  {
    Self::named(Held::new(row), T::NAME)
  }

  /// The object of the type `name` that `row` stands for.
  pub fn named<T: 'static>(row: Held<T, K>, name: &'static str) -> Self
  where
    K: Holds<T>,
  {
    Self {
      value: row.part(<K as Holds<T>>::erase),
      name,
    }
  }

  /// The name of its type in the schema.
  pub const fn name(&self) -> &str {
    self.name
  }

  /// What it is, when it is a `T`.
  pub fn get<T: 'static>(&self) -> Option<&T> {
    K::plain(self.value.get()).downcast_ref()
  }

  /// Its row, for a part of it.
  pub(crate) fn lend(&self) -> Lent<'_, K::Any, K> {
    self.value.lend()
  }
}

impl<K: Kind> Clone for Object<K> {
  fn clone(&self) -> Self {
    Self {
      value: self.value.clone(),
      name: self.name,
    }
  }
}

impl<K: Kind> fmt::Debug for Object<K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("Object").field(&self.name).finish()
  }
}

/// A list, whose items are taken by index.
pub struct List<K: Kind = Shared> {
  list: Held<K::Any, K>,
  len: usize,
  item: Item<K>,
}

/// Takes one item out of a list whose type is put away.
type Item<K> = fn(Lent<'_, <K as Kind>::Any, K>, usize) -> Option<Value<K>>;

impl<K: Kind> List<K> {
  /// The list that `items` are.
  fn of<T: Output<K>>(items: Held<Vec<T>, K>) -> Self
  where
    K: Holds<Vec<T>>,
  {
    Self {
      len: items.get().len(),
      list: items.part(<K as Holds<Vec<T>>>::erase),
      item: |list, index| {
        let item = list.try_part(|list| K::plain(list).downcast_ref::<Vec<T>>()?.get(index))?;
        Some(T::view(item))
      },
    }
  }

  /// How many items it has.
  pub const fn len(&self) -> usize {
    self.len
  }

  /// Whether it has none.
  pub const fn is_empty(&self) -> bool {
    self.len == 0
  }

  /// The item at `index`.
  pub fn item(&self, index: usize) -> Option<Value<K>> {
    (self.item)(self.list.lend(), index)
  }

  /// Its items, in order.
  pub fn iter(&self) -> impl Iterator<Item = Value<K>> + use<'_, K> {
    (0..self.len).filter_map(|index| self.item(index))
  }
}

impl<K: Kind> Clone for List<K> {
  fn clone(&self) -> Self {
    Self {
      list: self.list.clone(),
      ..*self
    }
  }
}

impl<K: Kind> fmt::Debug for List<K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

/// What a Rust type stands for in a schema.
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Type {
  /// The type of this name, and never null.
  Named(&'static str),
  /// An object of whichever type it says itself, and never null.
  Object,
  /// A list of these, and never null.
  List(Box<Type>),
  /// One of these, or null.
  Nullable(Box<Type>),
}

/// Prints it as a schema writes it: `[Review!]!`.
impl fmt::Display for Type {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let (ty, end) = match self {
      Self::Nullable(ty) => (&**ty, ""),
      ty => (ty, "!"),
    };
    match ty {
      Self::Named(name) => write!(f, "{name}{end}"),
      Self::Object => write!(f, "<any object>{end}"),
      Self::List(item) => write!(f, "[{item}]{end}"),
      Self::Nullable(_) => ty.fmt(f),
    }
  }
}

/// The schema kind of an [`Output`] type, when declared by the Rust type.
#[doc(hidden)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum OutputKind {
  /// A GraphQL scalar.
  Scalar,
  /// A GraphQL object type.
  Object,
  /// A GraphQL enum.
  Enum,
  /// A GraphQL union or interface.
  Abstract,
}

/// A Rust type that stands for one object type. [`object!`](crate::object!) implements it.
pub trait ObjectType {
  /// The name of that type in the schema.
  const NAME: &'static str;
}

/// A Rust type that a field can answer, in a program of the kind `K`.
///
/// It is there for the built-in scalars, and for [`Option`], [`Vec`] and [`Box`] of what has it. A
/// build writes it for the types of a schema. By hand, [`object!`](crate::object!) and
/// [`union!`](crate::union!) write it, and a leaf of one's own is a few lines:
///
/// ```
/// use smear_resolver::{Kind, Lent, Output, Type, Value};
///
/// #[derive(Clone, Copy)]
/// enum Currency {
///   Eur,
///   Nzd,
/// }
///
/// impl<K: Kind> Output<K> for Currency {
///   fn describe() -> Type {
///     Type::Named("Currency")
///   }
///
///   fn view(currency: Lent<'_, Self, K>) -> Value<K> {
///     currency.get().into_value()
///   }
///
///   fn into_value(self) -> Value<K> {
///     Value::Enum(match self {
///       Self::Eur => "EUR",
///       Self::Nzd => "NZD",
///     })
///   }
/// }
/// ```
///
/// Text is best a [`Utf8Bytes`], which is shared. A `String` in a row is copied each time that it is
/// read.
///
/// No reference is an answer, since what a call lends ends with the call. A program whose rows live
/// for ever may say otherwise for a type of its own: `impl Output for &'static Country`.
#[diagnostic::on_unimplemented(
  message = "`{Self}` is not what a field can answer",
  note = "`object!` and `union!` say what a type of your own stands for"
)]
pub trait Output<K: Kind = Shared>: Sized + 'static {
  /// Its type in the schema, which the start of a program compares with the field's own (and its
  /// kind where both sides say it; enum values and union members of an answer are not compared).
  fn describe() -> Type;

  /// Its kind in the schema, when declared by the type or its macro. Hand-written implementations
  /// leave this unspecified and are compared by name alone.
  #[doc(hidden)]
  fn __kind() -> Option<OutputKind> {
    None
  }

  /// The value of one that somebody else owns. A leaf reads it, and what is no leaf keeps a part.
  fn view(part: Lent<'_, Self, K>) -> Value<K>;

  /// The value of one that a resolver made. What is no leaf gets an owner here, once: an object is
  /// `Object::named(Held::new(self), name)`. For anything else
  /// `Self::view(Held::new(self).lend())` will do, which counts once more.
  fn into_value(self) -> Value<K>;
}

/// The built-in scalars: a type, its name in a schema, and the value of one that is owned.
macro_rules! scalars {
  ($($type:ty = $name:literal, |$value:ident| $made:expr, |$part:ident| $seen:expr;)+) => {$(
    impl<K: Kind> Output<K> for $type {
      fn describe() -> Type {
        Type::Named($name)
      }

      fn __kind() -> Option<OutputKind> {
        Some(OutputKind::Scalar)
      }

      fn view($part: Lent<'_, Self, K>) -> Value<K> {
        $seen
      }

      fn into_value(self) -> Value<K> {
        let $value = self;
        $made
      }
    }
  )+};
}

scalars! {
  bool = "Boolean", |value| Value::Bool(value), |part| Value::Bool(*part.get());
  i32 = "Int", |value| Value::Int(value.into()), |part| Value::Int((*part.get()).into());
  f64 = "Float", |value| Value::Float(value), |part| Value::Float(*part.get());
  Utf8Bytes = "String", |value| Value::Text(value), |part| Value::Text(part.get().clone());
  String = "String",
    |value| Value::Text(value.into()), |part| Value::Text(Utf8Bytes::copy_from_str(part.get()));
}

impl<K: Kind> Output<K> for Object<K> {
  fn describe() -> Type {
    Type::Object
  }

  fn view(object: Lent<'_, Self, K>) -> Value<K> {
    Value::Object(object.get().clone())
  }

  fn into_value(self) -> Value<K> {
    Value::Object(self)
  }
}

impl<T: Output<K>, K: Kind> Output<K> for Option<T> {
  fn describe() -> Type {
    Type::Nullable(Box::new(T::describe()))
  }

  fn __kind() -> Option<OutputKind> {
    T::__kind()
  }

  fn view(option: Lent<'_, Self, K>) -> Value<K> {
    option.try_part(Option::as_ref).map_or(Value::Null, T::view)
  }

  fn into_value(self) -> Value<K> {
    self.map_or(Value::Null, T::into_value)
  }
}

impl<T: Output<K>, K: Kind> Output<K> for Box<T> {
  fn describe() -> Type {
    T::describe()
  }

  fn __kind() -> Option<OutputKind> {
    T::__kind()
  }

  fn view(boxed: Lent<'_, Self, K>) -> Value<K> {
    T::view(boxed.part(|boxed| &**boxed))
  }

  fn into_value(self) -> Value<K> {
    T::into_value(*self)
  }
}

impl<T: Output<K>, K: Holds<Vec<T>>> Output<K> for Vec<T> {
  fn describe() -> Type {
    Type::List(Box::new(T::describe()))
  }

  fn __kind() -> Option<OutputKind> {
    T::__kind()
  }

  fn view(items: Lent<'_, Self, K>) -> Value<K> {
    Value::List(List::of(items.keep()))
  }

  fn into_value(self) -> Value<K> {
    Value::List(List::of(Held::new(self)))
  }
}

/// Says which object type of the schema a Rust type stands for: `object!(Product = "Product")`.
///
/// It is that in every kind of program that can hold it. Several stand in one: `object! { Product =
/// "Product", Money = "Money" }`.
#[macro_export]
macro_rules! object {
  ($($type:ty = $name:literal),+ $(,)?) => {$(
    impl $crate::ObjectType for $type {
      const NAME: &'static str = $name;
    }

    impl<K: $crate::Holds<$type>> $crate::Output<K> for $type {
      fn describe() -> $crate::Type {
        $crate::Type::Named($name)
      }

      fn __kind() -> ::core::option::Option<$crate::OutputKind> {
        ::core::option::Option::Some($crate::OutputKind::Object)
      }

      fn view(row: $crate::Lent<'_, Self, K>) -> $crate::Value<K> {
        $crate::Value::Object($crate::Object::named(row.keep(), $name))
      }

      fn into_value(self) -> $crate::Value<K> {
        $crate::Value::Object($crate::Object::new(self))
      }
    }
  )+};
}

/// Says which union or interface of the schema an enum stands for, and which object each of its
/// variants holds:
///
/// ```
/// use smear_resolver::{object, union};
///
/// struct Product;
/// struct Customer;
///
/// enum Found {
///   Product(Product),
///   Customer(Customer),
/// }
///
/// object! { Product = "Product", Customer = "Customer" }
/// union! { Found = "Found" { Product(Product) = "Product", Customer(Customer) = "Customer" } }
/// ```
///
/// Its value is the object in it.
#[macro_export]
macro_rules! union {
  ($type:ty = $name:literal { $($variant:ident($member:ty) = $of:literal),+ $(,)? }) => {
    impl<K> $crate::Output<K> for $type
    where
      K: $crate::Kind $(+ $crate::Holds<$member>)+,
    {
      fn describe() -> $crate::Type {
        $crate::Type::Named($name)
      }

      fn __kind() -> ::core::option::Option<$crate::OutputKind> {
        ::core::option::Option::Some($crate::OutputKind::Abstract)
      }

      fn view(one: $crate::Lent<'_, Self, K>) -> $crate::Value<K> {
        match one.get() {
          $(Self::$variant(_) => {
            let member = one.try_part(|one| match one {
              Self::$variant(member) => ::core::option::Option::Some(member),
              #[allow(unreachable_patterns)]
              _ => ::core::option::Option::None,
            });
            member.map_or($crate::Value::Null, |member| {
              $crate::Value::Object($crate::Object::named(member.keep(), $of))
            })
          })+
        }
      }

      fn into_value(self) -> $crate::Value<K> {
        $crate::Value::Object(match self {
          $(Self::$variant(member) => {
            $crate::Object::named($crate::Held::new(member), $of)
          })+
        })
      }
    }
  };
}
