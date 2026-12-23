//! [`Input`] over [`crate::json::Value`], the RFC 8259 reader's borrowing view.

use super::{Input, InputKind};
use crate::json::Value;

impl Input for Value<'_> {
  #[inline]
  fn kind(&self) -> InputKind {
    match self {
      Self::Null => InputKind::Null,
      Self::Bool(_) => InputKind::Bool,
      Self::Number(_) => InputKind::Number,
      Self::String(_) => InputKind::String,
      Self::Array(_) => InputKind::List,
      Self::Object(_) => InputKind::Object,
    }
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    match *self {
      Self::Bool(b) => Some(b),
      _ => None,
    }
  }

  #[inline]
  fn as_number(&self) -> Option<&str> {
    match self {
      Self::Number(number) => Some(number.as_str()),
      _ => None,
    }
  }

  #[inline]
  fn as_str(&self) -> Option<&str> {
    match self {
      Self::String(s) => Some(s),
      _ => None,
    }
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self> + '_> {
    match self {
      Self::Array(elements) => Some(elements.clone()),
      _ => None,
    }
  }

  #[inline]
  fn members(&self) -> Option<impl Iterator<Item = (&str, Self)> + '_> {
    #[inline(always)]
    fn reborrow<'a, 't: 'a>((k, v): (&'t str, Value<'t>)) -> (&'a str, Value<'t>) {
      (k, v)
    }
    match self {
      Self::Object(members) => Some(members.clone().map(reborrow)),
      _ => None,
    }
  }
}
