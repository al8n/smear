//! [`Literal`] over the parser's AST literals ([`InputValue`], [`ConstInputValue`]) and the
//! schema's stored default values ([`DefaultNode`]).

use std::{borrow::Cow, string::String};

use smear_compiler::schema::{ConstKind, DefaultNode};
use smear_lexer::{decode_string_value_to_string, string_value_len};
use smear_parser::graphql::ast::{ConstInputValue, InputValue};

use super::{Literal, LiteralKind};

/// Measures the cooked byte length of a GraphQL `StringValue` spelling without allocating.
fn graphql_string_len(spelling: &[u8]) -> Option<usize> {
  if let [b'"', inner @ .., b'"'] = spelling
    && !spelling.starts_with(b"\"\"\"")
    && !inner.contains(&b'\\')
  {
    return core::str::from_utf8(inner).ok().map(str::len);
  }
  string_value_len(spelling).ok()
}

/// Decodes a GraphQL `StringValue` spelling (delimiters included) into its cooked text.
///
/// Inline strings without escapes borrow directly from `spelling`; strings with escapes and block
/// strings decode through [`decode_string_value_to_string`].
fn decode_graphql_string(spelling: &[u8]) -> Option<Cow<'_, str>> {
  if let [b'"', inner @ .., b'"'] = spelling
    && !spelling.starts_with(b"\"\"\"")
    && !inner.contains(&b'\\')
  {
    return core::str::from_utf8(inner).ok().map(Cow::Borrowed);
  }
  let mut cooked = String::new();
  decode_string_value_to_string(spelling, &mut cooked).ok()?;
  Some(Cow::Owned(cooked))
}

impl<T: Literal> Literal for &T {
  type Child<'a>
    = T::Child<'a>
  where
    Self: 'a;

  #[inline]
  fn kind(&self) -> LiteralKind {
    (**self).kind()
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    (**self).as_bool()
  }

  #[inline]
  fn as_int(&self) -> Option<&str> {
    (**self).as_int()
  }

  #[inline]
  fn as_float(&self) -> Option<&str> {
    (**self).as_float()
  }

  #[inline]
  fn as_str(&self) -> Option<Cow<'_, str>> {
    (**self).as_str()
  }

  #[inline]
  fn str_len(&self) -> Option<usize> {
    (**self).str_len()
  }

  #[inline]
  fn raw_source_len(&self) -> Option<usize> {
    (**self).raw_source_len()
  }

  #[inline]
  fn as_enum(&self) -> Option<&str> {
    (**self).as_enum()
  }

  #[inline]
  fn as_variable(&self) -> Option<&str> {
    (**self).as_variable()
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self::Child<'_>> + '_> {
    (**self).elements()
  }

  #[inline]
  fn fields(&self) -> Option<impl Iterator<Item = (&str, Self::Child<'_>)> + '_> {
    (**self).fields()
  }

  #[inline]
  fn fields_raw(&self) -> Option<impl Iterator<Item = (&[u8], Self::Child<'_>)> + '_> {
    (**self).fields_raw()
  }
}

impl<S: AsRef<[u8]>> Literal for InputValue<S> {
  type Child<'a>
    = &'a Self
  where
    Self: 'a;

  #[inline]
  fn kind(&self) -> LiteralKind {
    match self {
      Self::Null(_) => LiteralKind::Null,
      Self::Int(_) => LiteralKind::Int,
      Self::Float(_) => LiteralKind::Float,
      Self::String(_) => LiteralKind::String,
      Self::Boolean(_) => LiteralKind::Boolean,
      Self::Enum(_) => LiteralKind::Enum,
      Self::List(_) => LiteralKind::List,
      Self::Object(_) => LiteralKind::Object,
      Self::Variable(_) => LiteralKind::Variable,
    }
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    match self {
      Self::Boolean(b) => Some(b.value()),
      _ => None,
    }
  }

  #[inline]
  fn as_int(&self) -> Option<&str> {
    match self {
      Self::Int(i) => core::str::from_utf8(i.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_float(&self) -> Option<&str> {
    match self {
      Self::Float(f) => core::str::from_utf8(f.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_str(&self) -> Option<Cow<'_, str>> {
    match self {
      Self::String(s) => decode_graphql_string(s.source().as_ref()),
      _ => None,
    }
  }

  #[inline]
  fn str_len(&self) -> Option<usize> {
    match self {
      Self::String(s) => graphql_string_len(s.source().as_ref()),
      _ => None,
    }
  }

  #[inline]
  fn raw_source_len(&self) -> Option<usize> {
    match self {
      Self::Int(v) => Some(v.source().as_ref().len()),
      Self::Float(v) => Some(v.source().as_ref().len()),
      Self::String(v) => Some(v.source().as_ref().len()),
      Self::Enum(v) => Some(v.source().as_ref().len()),
      Self::Variable(v) => Some(v.name().source().as_ref().len()),
      _ => None,
    }
  }

  #[inline]
  fn as_enum(&self) -> Option<&str> {
    match self {
      Self::Enum(e) => core::str::from_utf8(e.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_variable(&self) -> Option<&str> {
    match self {
      Self::Variable(v) => crate::variable_key(v.name().source().as_ref()),
      _ => None,
    }
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self::Child<'_>> + '_> {
    match self {
      Self::List(list) => Some(list.values().iter()),
      _ => None,
    }
  }

  #[inline]
  fn fields(&self) -> Option<impl Iterator<Item = (&str, Self::Child<'_>)> + '_> {
    match self {
      Self::Object(obj) => Some(obj.fields().iter().map(|field| {
        // Non-UTF-8 bytes can only come from a hand-built invalid AST; mapping to `""` ensures
        // schema field lookup refuses the field rather than silently skipping it.
        let name = core::str::from_utf8(field.name().source().as_ref()).unwrap_or("");
        (name, field.value())
      })),
      _ => None,
    }
  }

  #[inline]
  fn fields_raw(&self) -> Option<impl Iterator<Item = (&[u8], Self::Child<'_>)> + '_> {
    match self {
      Self::Object(obj) => Some(
        obj
          .fields()
          .iter()
          .map(|field| (field.name().source().as_ref(), field.value())),
      ),
      _ => None,
    }
  }
}

impl<S: AsRef<[u8]>> Literal for ConstInputValue<S> {
  type Child<'a>
    = &'a Self
  where
    Self: 'a;

  #[inline]
  fn kind(&self) -> LiteralKind {
    match self {
      Self::Null(_) => LiteralKind::Null,
      Self::Int(_) => LiteralKind::Int,
      Self::Float(_) => LiteralKind::Float,
      Self::String(_) => LiteralKind::String,
      Self::Boolean(_) => LiteralKind::Boolean,
      Self::Enum(_) => LiteralKind::Enum,
      Self::List(_) => LiteralKind::List,
      Self::Object(_) => LiteralKind::Object,
    }
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    match self {
      Self::Boolean(b) => Some(b.value()),
      _ => None,
    }
  }

  #[inline]
  fn as_int(&self) -> Option<&str> {
    match self {
      Self::Int(i) => core::str::from_utf8(i.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_float(&self) -> Option<&str> {
    match self {
      Self::Float(f) => core::str::from_utf8(f.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_str(&self) -> Option<Cow<'_, str>> {
    match self {
      Self::String(s) => decode_graphql_string(s.source().as_ref()),
      _ => None,
    }
  }

  #[inline]
  fn str_len(&self) -> Option<usize> {
    match self {
      Self::String(s) => graphql_string_len(s.source().as_ref()),
      _ => None,
    }
  }

  #[inline]
  fn raw_source_len(&self) -> Option<usize> {
    match self {
      Self::Int(v) => Some(v.source().as_ref().len()),
      Self::Float(v) => Some(v.source().as_ref().len()),
      Self::String(v) => Some(v.source().as_ref().len()),
      Self::Enum(v) => Some(v.source().as_ref().len()),
      _ => None,
    }
  }

  #[inline]
  fn as_enum(&self) -> Option<&str> {
    match self {
      Self::Enum(e) => core::str::from_utf8(e.source().as_ref()).ok(),
      _ => None,
    }
  }

  #[inline]
  fn as_variable(&self) -> Option<&str> {
    None
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self::Child<'_>> + '_> {
    match self {
      Self::List(list) => Some(list.values().iter()),
      _ => None,
    }
  }

  #[inline]
  fn fields(&self) -> Option<impl Iterator<Item = (&str, Self::Child<'_>)> + '_> {
    match self {
      Self::Object(obj) => Some(obj.fields().iter().map(|field| {
        let name = core::str::from_utf8(field.name().source().as_ref()).unwrap_or("");
        (name, field.value())
      })),
      _ => None,
    }
  }

  #[inline]
  fn fields_raw(&self) -> Option<impl Iterator<Item = (&[u8], Self::Child<'_>)> + '_> {
    match self {
      Self::Object(obj) => Some(
        obj
          .fields()
          .iter()
          .map(|field| (field.name().source().as_ref(), field.value())),
      ),
      _ => None,
    }
  }
}

impl Literal for DefaultNode<'_> {
  type Child<'a>
    = Self
  where
    Self: 'a;

  #[inline]
  fn kind(&self) -> LiteralKind {
    match self.kind() {
      ConstKind::Null => LiteralKind::Null,
      ConstKind::Int => LiteralKind::Int,
      ConstKind::Float => LiteralKind::Float,
      ConstKind::String => LiteralKind::String,
      ConstKind::Boolean => LiteralKind::Boolean,
      ConstKind::Enum => LiteralKind::Enum,
      ConstKind::List => LiteralKind::List,
      ConstKind::Object => LiteralKind::Object,
    }
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    if self.kind() != ConstKind::Boolean {
      return None;
    }
    match self.text() {
      "true" => Some(true),
      "false" => Some(false),
      _ => None,
    }
  }

  #[inline]
  fn as_int(&self) -> Option<&str> {
    (self.kind() == ConstKind::Int).then(|| self.text())
  }

  #[inline]
  fn as_float(&self) -> Option<&str> {
    (self.kind() == ConstKind::Float).then(|| self.text())
  }

  #[inline]
  fn as_str(&self) -> Option<Cow<'_, str>> {
    // `DefaultNode::text` already holds the decoded string value (smear-compiler schema repr).
    (self.kind() == ConstKind::String).then(|| Cow::Borrowed(self.text()))
  }

  #[inline]
  fn str_len(&self) -> Option<usize> {
    (self.kind() == ConstKind::String).then(|| self.text().len())
  }

  #[inline]
  fn as_enum(&self) -> Option<&str> {
    (self.kind() == ConstKind::Enum).then(|| self.text())
  }

  #[inline]
  fn as_variable(&self) -> Option<&str> {
    None
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self::Child<'_>> + '_> {
    (self.kind() == ConstKind::List).then(|| self.children())
  }

  #[inline]
  fn fields(&self) -> Option<impl Iterator<Item = (&str, Self::Child<'_>)> + '_> {
    (self.kind() == ConstKind::Object).then(|| {
      self
        .children()
        .map(|child| (child.name().unwrap_or(""), child))
    })
  }
}
