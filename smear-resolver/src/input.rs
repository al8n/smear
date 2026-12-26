//! What a client wrote, and what a resolver is given of it.

use core::{
  any::{TypeId, type_name},
  fmt,
};
use std::{boxed::Box, format, string::String, sync::Arc, vec::Vec};

use crate::{Failure, Held, Holds, Kind, Shared, Type, Utf8Bytes};

#[cfg(test)]
mod tests;

/// A value that a client wrote, once its transport has read it and coerced it by the schema: an
/// `ID` is text, though it was written as a number; one value where a list is wanted is a list; and
/// what has a default in the schema, and nobody wrote, is there.
///
/// Reading one goes down it by calls, and so does dropping one: whoever makes it bounds its depth.
#[derive(Clone, Debug)]
#[non_exhaustive]
pub enum Written<K: Kind = Shared> {
  /// `null`.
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
  Enum(Utf8Bytes),
  /// A list.
  List(Items<K>),
  /// An input object.
  Object(Fields<K>),
  /// What a transport made itself, as the handle of a file.
  Own(Own<K>),
}

impl<K: Kind> Written<K> {
  /// What a transport made itself.
  pub fn own<T: 'static>(value: T) -> Self
  where
    K: Holds<T>,
  {
    Self::Own(Own(Held::new(value).part(<K as Holds<T>>::erase)))
  }

  /// The failure of a reader that wants something else: `written.mismatch("a date")` says "expected
  /// a date, found a String". A client reads it.
  pub fn mismatch(&self, wanted: &str) -> Failure {
    Failure::new(match self {
      Self::Null => format!("expected {wanted}, found null"),
      Self::Bool(value) => format!("expected {wanted}, found {value}"),
      Self::Int(value) => format!("expected {wanted}, found {value}"),
      // So that `1.0`, which is no `Int`, does not read as one.
      Self::Float(value) => format!("expected {wanted}, found {value:?}"),
      Self::Enum(name) => format!("expected {wanted}, found {name}"),
      Self::Text(_) => format!("expected {wanted}, found a String"),
      Self::List(_) => format!("expected {wanted}, found a list"),
      Self::Object(_) => format!("expected {wanted}, found an object"),
      Self::Own(_) => format!("expected {wanted}, found something else"),
    })
  }
}

/// What a transport made itself, whose type is put away.
pub struct Own<K: Kind = Shared>(Held<K::Any, K>);

impl<K: Kind> Own<K> {
  /// What it is, when it is a `T`.
  pub fn get<T: 'static>(&self) -> Option<&T> {
    K::plain(self.0.get()).downcast_ref()
  }
}

impl<K: Kind> Clone for Own<K> {
  fn clone(&self) -> Self {
    Self(self.0.clone())
  }
}

impl<K: Kind> fmt::Debug for Own<K> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Own").finish_non_exhaustive()
  }
}

/// The items of a list that a client wrote. A clone is a count.
#[derive(Clone, Debug)]
pub struct Items<K: Kind = Shared>(Arc<[Written<K>]>);

impl<K: Kind> Items<K> {
  /// The items, in order.
  pub fn iter(&self) -> impl ExactSizeIterator<Item = &Written<K>> {
    self.0.iter()
  }
}

impl<K: Kind> FromIterator<Written<K>> for Items<K> {
  fn from_iter<I: IntoIterator<Item = Written<K>>>(items: I) -> Self {
    Self(items.into_iter().collect())
  }
}

/// What a client wrote for the arguments of a field, or for the fields of an input object, each by
/// its name in the schema. A clone is a count.
///
/// A reader takes what it knows by [`find`](Self::find) and [`get`](Self::get), behind
/// [`only`](Self::only). One of a scalar with free keys, such as `JSON`, walks it.
#[derive(Clone, Debug)]
pub struct Fields<K: Kind = Shared>(Arc<[(Utf8Bytes, Written<K>)]>);

impl<K: Kind> Fields<K> {
  /// Each name, with what was written for it, in the order that it was written in.
  pub fn iter(&self) -> impl ExactSizeIterator<Item = (&str, &Written<K>)> {
    self.0.iter().map(|(name, written)| (&**name, written))
  }

  /// Refuses a name that is none of `names`, and one that is written twice.
  ///
  /// A reader asks this first. A name that it does not know would read as left out otherwise, and
  /// so as its default. Behind the validation of a document it finds nothing.
  pub fn only(&self, names: &[&str]) -> Result<(), Failure> {
    self.iter().enumerate().try_for_each(|(at, (name, _))| {
      if !names.contains(&name) {
        return Err(Failure::new(format!("unknown name `{name}`")));
      }
      match self.iter().take(at).any(|(other, _)| other == name) {
        true => Err(Failure::new(format!("`{name}` is written twice"))),
        false => Ok(()),
      }
    })
  }

  /// Reads what was written for `name`. `None` where nothing was, which is not `null`.
  pub fn find<T: Input<K>>(&self, name: &str) -> Result<Option<T>, Failure> {
    let mut fields = self.0.iter();
    let written = fields.find(|(field, _)| **field == *name);
    let read = written.map(|(_, written)| T::read(written)).transpose();
    read.map_err(|failure| failure.at(name))
  }

  /// Reads what was written for `name`, and reads `null` where nothing was.
  pub fn get<T: Input<K>>(&self, name: &str) -> Result<T, Failure> {
    match self.find(name)? {
      Some(value) => Ok(value),
      None => T::read(&Written::Null).map_err(|failure| failure.at(name)),
    }
  }
}

impl<K: Kind> FromIterator<(Utf8Bytes, Written<K>)> for Fields<K> {
  fn from_iter<I: IntoIterator<Item = (Utf8Bytes, Written<K>)>>(fields: I) -> Self {
    Self(fields.into_iter().collect())
  }
}

/// A Rust type that an argument, or a field of an input object, is read into.
///
/// A reader names one type of the schema, by [`describe`](Self::describe). So no `Input` stands for
/// whatever was written, which a gateway that hands arguments on would want.
///
/// A scalar of the schema's own says its name and reads what was written for it:
///
/// ```
/// use smear_resolver::{Failure, Input, Kind, Shared, Type, Written};
///
/// #[derive(Debug, PartialEq)]
/// struct Day(u16);
///
/// impl<K: Kind> Input<K> for Day {
///   fn describe() -> Type {
///     Type::Named("Day")
///   }
///
///   fn read(written: &Written<K>) -> Result<Self, Failure> {
///     let day = match written {
///       Written::Int(day) => u16::try_from(*day).ok(),
///       _ => None,
///     };
///     day.map(Self).ok_or_else(|| written.mismatch("a day"))
///   }
/// }
///
/// let day: Written<Shared> = Written::Int(7);
/// assert_eq!(Day::read(&day).unwrap(), Day(7));
///
/// let text: Written<Shared> = Written::Text("monday".into());
/// let refused = Day::read(&text).unwrap_err();
/// assert_eq!(refused.message(), "expected a day, found a String");
/// ```
#[diagnostic::on_unimplemented(
  message = "`{Self}` is not what an argument can be read into",
  note = "`input!` and `enumeration!` say what a type of your own stands for"
)]
pub trait Input<K: Kind = Shared>: Sized + 'static {
  /// Its type in the schema.
  fn describe() -> Type;

  /// Reads what a client wrote.
  fn read(written: &Written<K>) -> Result<Self, Failure>;

  /// What is in it, for the check at the start of a program: the values of an enum, or the fields
  /// of an input object. This body is a scalar's, which has nothing in it. A type that reads an
  /// enum or an input object by this body is a mismatch, since nobody could say what it leaves
  /// unread.
  fn shape() -> Shape<K> {
    Shape::leaf::<Self>()
  }
}

/// The arguments of a field, as one struct.
///
/// [`arguments!`](crate::arguments) writes it for a struct of your own:
///
/// ```
/// use smear_resolver::{Arguments, Fields, Shared, Utf8Bytes, Written, arguments};
///
/// struct Search {
///   words: Utf8Bytes,
///   first: Option<i32>,
/// }
///
/// arguments!(Search { words: "words", first: "first" });
///
/// let written: Fields<Shared> = [("words".into(), Written::Text("tea".into()))]
///   .into_iter()
///   .collect();
/// let search: Search = Arguments::read(&written).unwrap();
/// assert_eq!((&*search.words, search.first), ("tea", None));
/// ```
#[diagnostic::on_unimplemented(
  message = "`{Self}` does not say which arguments it holds",
  note = "`arguments!` says it for a struct of your own, and a field without arguments has `()`"
)]
pub trait Arguments<K: Kind = Shared>: Sized + 'static {
  /// Each argument that it reads.
  fn describe() -> Vec<Member<K>>;

  /// Reads what a client wrote, and refuses a name that it does not know: [`Fields::only`].
  fn read(written: &Fields<K>) -> Result<Self, Failure>;
}

impl<K: Kind> Arguments<K> for () {
  fn describe() -> Vec<Member<K>> {
    Vec::new()
  }

  fn read(written: &Fields<K>) -> Result<Self, Failure> {
    written.only(&[])
  }
}

/// What a type that is read is made of, for the check at the start of a program.
pub struct Shape<K: Kind = Shared> {
  /// The Rust type, and its name for a message. Two types can have one name.
  pub(crate) of: TypeId,
  pub(crate) name: &'static str,
  pub(crate) reads: Reads<K>,
  pub(crate) made: Made<K>,
}

/// Reads a value for its failure alone.
pub(crate) type Reads<K> = fn(&Written<K>) -> Result<(), Failure>;

pub(crate) enum Made<K: Kind> {
  Leaf,
  Enum(Vec<&'static str>),
  Object(Vec<Member<K>>),
}

impl<K: Kind> Shape<K> {
  fn new<T: Input<K>>(made: Made<K>) -> Self {
    Self {
      of: TypeId::of::<T>(),
      name: type_name::<T>(),
      reads: |written| T::read(written).map(drop),
      made,
    }
  }

  /// A leaf.
  pub fn leaf<T: Input<K>>() -> Self {
    Self::new::<T>(Made::Leaf)
  }

  /// An enum, whose values have these names in the schema.
  pub fn values<T: Input<K>>(names: impl IntoIterator<Item = &'static str>) -> Self {
    Self::new::<T>(Made::Enum(names.into_iter().collect()))
  }

  /// An input object of these fields.
  ///
  /// A hand-written object reader over a scalar of the schema's own is not checked for duplicate
  /// field names at start-up.
  pub fn object<T: Input<K>>(fields: impl IntoIterator<Item = Member<K>>) -> Self {
    Self::new::<T>(Made::Object(fields.into_iter().collect()))
  }
}

/// One argument, or one field of an input object.
pub struct Member<K: Kind = Shared> {
  pub(crate) name: &'static str,
  pub(crate) ty: Type,
  /// Not the shape itself, since an input object may hold itself.
  pub(crate) shape: fn() -> Shape<K>,
}

impl<K: Kind> Member<K> {
  /// The member `name`, which is read into a `T`.
  pub fn of<T: Input<K>>(name: &'static str) -> Self {
    Self {
      name,
      ty: T::describe(),
      shape: T::shape,
    }
  }

  /// The same, for the type that `field` answers.
  #[doc(hidden)]
  pub fn like<S, T: Input<K>>(name: &'static str, _: fn(&S) -> &T) -> Self {
    Self::of::<T>(name)
  }
}

macro_rules! leaves {
  ($($type:ty = $name:literal, $wanted:literal, $written:pat => $made:expr;)+) => {$(
    impl<K: Kind> Input<K> for $type {
      fn describe() -> Type {
        Type::Named($name)
      }

      fn read(written: &Written<K>) -> Result<Self, Failure> {
        let made = match written {
          $written => $made,
          _ => None,
        };
        made.ok_or_else(|| written.mismatch($wanted))
      }
    }
  )+};
}

leaves! {
  bool = "Boolean", "a Boolean", Written::Bool(value) => Some(*value);
  i32 = "Int", "an Int", Written::Int(value) => i32::try_from(*value).ok();
  Utf8Bytes = "String", "a String", Written::Text(value) => Some(value.clone());
  String = "String", "a String", Written::Text(value) => Some(String::from(&**value));
}

impl<K: Kind> Input<K> for f64 {
  fn describe() -> Type {
    Type::Named("Float")
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    match written {
      Written::Float(value) => Ok(*value),
      Written::Int(value) => Ok(*value as f64),
      written => Err(written.mismatch("a Float")),
    }
  }
}

impl<T: Input<K>, K: Kind> Input<K> for Option<T> {
  fn describe() -> Type {
    Type::Nullable(Box::new(T::describe()))
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    match written {
      Written::Null => Ok(None),
      written => T::read(written).map(Some),
    }
  }

  fn shape() -> Shape<K> {
    T::shape()
  }
}

impl<T: Input<K>, K: Kind> Input<K> for Vec<T> {
  fn describe() -> Type {
    Type::List(Box::new(T::describe()))
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    match written {
      Written::List(items) => {
        let items = items.iter().enumerate();
        items
          .map(|(at, item)| T::read(item).map_err(|failure| failure.at(at)))
          .collect()
      }
      written => Err(written.mismatch("a list")),
    }
  }

  fn shape() -> Shape<K> {
    T::shape()
  }
}

impl<T: Input<K>, K: Kind> Input<K> for Box<T> {
  fn describe() -> Type {
    T::describe()
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    T::read(written).map(Box::new)
  }

  fn shape() -> Shape<K> {
    T::shape()
  }
}

/// Whether every name in `names` is distinct.
#[doc(hidden)]
pub const fn __has_unique_names(mut names: &[&str]) -> bool {
  while let [first, rest @ ..] = names {
    let mut others = rest;
    while let [other, tail @ ..] = others {
      let (mut left, mut right) = (first.as_bytes(), other.as_bytes());
      if left.len() == right.len() {
        while let ([a, a_rest @ ..], [b, b_rest @ ..]) = (left, right) {
          if *a != *b {
            break;
          }
          left = a_rest;
          right = b_rest;
        }
        if left.is_empty() {
          return false;
        }
      }
      others = tail;
    }
    names = rest;
  }
  true
}

/// Says which argument each field of a struct holds. Two fields may not read the same name.
///
/// It states no default. One that the schema has is there when this reads. What nobody wrote is
/// `null` to it: `None`, or an error where the field's type reads no `null`.
#[macro_export]
macro_rules! arguments {
  ($type:ty { $($field:ident: $name:literal),+ $(,)? }) => {
    const _: () = ::core::assert!(
      $crate::__has_unique_names(&[$($name),+]),
      "`arguments!` reads a name twice",
    );

    impl<K: $crate::Kind> $crate::Arguments<K> for $type {
      fn describe() -> ::std::vec::Vec<$crate::Member<K>> {
        ::std::vec![$($crate::Member::like($name, |args: &Self| &args.$field)),+]
      }

      fn read(written: &$crate::Fields<K>) -> ::core::result::Result<Self, $crate::Failure> {
        written.only(&[$($name),+])?;
        ::core::result::Result::Ok(Self { $($field: written.get($name)?),+ })
      }
    }
  };
}

/// Says which input object of the schema a struct stands for, and which field each of its own is.
/// Two fields may not read the same name.
///
/// It states no default, as [`arguments!`](crate::arguments) does not.
#[macro_export]
macro_rules! input {
  ($type:ty = $of:literal { $($field:ident: $name:literal),+ $(,)? }) => {
    const _: () = ::core::assert!(
      $crate::__has_unique_names(&[$($name),+]),
      "`input!` reads a name twice",
    );

    impl<K: $crate::Kind> $crate::Input<K> for $type {
      fn describe() -> $crate::Type {
        $crate::Type::Named($of)
      }

      fn read(written: &$crate::Written<K>) -> ::core::result::Result<Self, $crate::Failure> {
        match written {
          $crate::Written::Object(written) => {
            written.only(&[$($name),+])?;
            ::core::result::Result::Ok(Self { $($field: written.get($name)?),+ })
          }
          written => ::core::result::Result::Err(written.mismatch("an object")),
        }
      }

      fn shape() -> $crate::Shape<K> {
        $crate::Shape::object::<Self>([
          $($crate::Member::like($name, |input: &Self| &input.$field)),+
        ])
      }
    }
  };
}

/// Says which enum of the schema a Rust enum stands for, and which value each of its variants is.
#[macro_export]
macro_rules! enumeration {
  ($type:ty = $of:literal { $($variant:ident = $name:literal),+ $(,)? }) => {
    impl<K: $crate::Kind> $crate::Input<K> for $type {
      fn describe() -> $crate::Type {
        $crate::Type::Named($of)
      }

      fn read(written: &$crate::Written<K>) -> ::core::result::Result<Self, $crate::Failure> {
        let read = match written {
          $crate::Written::Enum(name) => match &**name {
            $($name => ::core::option::Option::Some(Self::$variant),)+
            _ => ::core::option::Option::None,
          },
          _ => ::core::option::Option::None,
        };
        let wanted = ::core::concat!("a value of `", $of, "`");
        read.ok_or_else(|| written.mismatch(wanted))
      }

      fn shape() -> $crate::Shape<K> {
        $crate::Shape::values::<Self>([$($name),+])
      }
    }

    impl<K: $crate::Kind> $crate::Output<K> for $type {
      fn describe() -> $crate::Type {
        $crate::Type::Named($of)
      }

      fn __kind() -> ::core::option::Option<$crate::OutputKind> {
        ::core::option::Option::Some($crate::OutputKind::Enum)
      }

      fn view(value: $crate::Lent<'_, Self, K>) -> $crate::Value<K> {
        match value.get() {
          $(Self::$variant => $crate::Value::Enum($name)),+
        }
      }

      fn into_value(self) -> $crate::Value<K> {
        match self {
          $(Self::$variant => $crate::Value::Enum($name)),+
        }
      }
    }
  };
}
