//! Decoded GraphQL requests, variable input views, and multipart upload tables.

use core::fmt;
use std::{boxed::Box, sync::Arc, vec::Vec};

use bytes_1::Bytes;
use graphql_proto::{
  coerce::{Input, InputKind},
  json::{Tape, Value},
};

use crate::{
  RequestHead, UploadId,
  http::upload::mapped::{Mapped, MappedInput},
};

/// Maps opaque upload placeholder indices produced during multipart variable coercion to their
/// [`UploadId`]s.
///
/// Cloning is `O(1)`: an empty table holds no heap allocation, and a populated table shares its
/// immutable backing slice via [`Arc`].
#[derive(Clone, PartialEq, Eq)]
pub struct UploadTable {
  entries: Option<Arc<[UploadId]>>,
}

impl UploadTable {
  /// Returns an empty upload table, allocating nothing.
  #[inline]
  pub(crate) const fn empty() -> Self {
    Self { entries: None }
  }

  /// Builds an upload table from `entries` in opaque-index order.
  pub(crate) fn from_uploads(entries: Vec<UploadId>) -> Self {
    if entries.is_empty() {
      Self::empty()
    } else {
      Self {
        entries: Some(Arc::from(entries)),
      }
    }
  }

  /// Returns the [`UploadId`] mapped to `opaque`, or `None` if out of range.
  #[inline]
  pub fn get(&self, opaque: u32) -> Option<UploadId> {
    let index = usize::try_from(opaque).ok()?;
    self.entries.as_deref()?.get(index).copied()
  }

  /// Returns how many upload entries this table maps.
  #[inline]
  pub fn len(&self) -> usize {
    self.entries.as_deref().map_or(0, <[UploadId]>::len)
  }

  /// Returns `true` when this table contains no upload mappings.
  #[inline]
  pub fn is_empty(&self) -> bool {
    self.entries.is_none()
  }

  #[inline]
  fn as_slice(&self) -> &[UploadId] {
    self.entries.as_deref().unwrap_or(&[])
  }
}

impl fmt::Debug for UploadTable {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("UploadTable")
      .field("entries", &self.as_slice())
      .finish()
  }
}

/// A request's `variables`: the JSON text they came in, and where they stand in it.
///
/// A `GET` sends them as a text of their own. A `POST`'s body and a WebSocket's message are one
/// text for the whole request, and a [`Tape`] lends only its root, so the way from there is kept
/// too.
///
/// It has no `Debug`, because a variable may carry a password or a token.
pub(crate) struct VariablesAt {
  tape: Option<Tape>,
  path: &'static [&'static str],
  /// Where uploads stand in them, if any does.
  mapped: Option<Mapped>,
}

impl VariablesAt {
  /// The variables of a request that came with no JSON at all.
  pub(crate) const fn none() -> Self {
    Self {
      tape: None,
      path: &[],
      mapped: None,
    }
  }

  /// The value that the member names of `path` lead to from `tape`'s root, or the root itself where
  /// `path` is empty.
  pub(crate) const fn new(tape: Tape, path: &'static [&'static str]) -> Self {
    Self {
      tape: Some(tape),
      path,
      mapped: None,
    }
  }

  /// The same variables, with uploads where `mapped` has them. It was resolved against these.
  pub(crate) fn mapped(self, mapped: Mapped) -> Self {
    Self {
      mapped: Some(mapped),
      ..self
    }
  }

  /// The variables where they stand. A member that is missing or `null`, on the way or at its end,
  /// is a request without variables.
  fn view(&self) -> Variables<'_> {
    let mut found = self.tape.as_ref().map(Tape::root);
    for name in self.path {
      found = match found {
        Some(Value::Object(mut members)) => members
          .find(|(member, _)| member == name)
          .map(|(_, value)| value),
        _ => None,
      };
    }
    match (found, &self.mapped) {
      (None | Some(Value::Null), _) => Variables::Absent,
      (Some(value), None) => Variables::Json(value),
      (Some(value), Some(mapped)) => Variables::Mapped(mapped.view(value)),
    }
  }
}

/// A decoded GraphQL request ready to be parsed, validated, and opened under a bound principal.
pub(crate) struct Decoded {
  pub(crate) query: Bytes,
  pub(crate) operation_name: Option<Box<str>>,
  pub(crate) variables: VariablesAt,
  pub(crate) head: Arc<RequestHead>,
  pub(crate) uploads: UploadTable,
}

impl Decoded {
  /// Returns an [`Input`] view over this request's variables (`Variables::Absent` when omitted or
  /// `null`).
  #[inline]
  pub(crate) fn variables(&self) -> Variables<'_> {
    self.variables.view()
  }
}

/// Prints the query's length and whether variables were supplied, and the text of neither: a literal
/// or a variable may carry a password or a token.
impl fmt::Debug for Decoded {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Decoded")
      .field("query_len", &self.query.len())
      .field("operation_name", &self.operation_name)
      .field(
        "has_variables",
        &!matches!(self.variables(), Variables::Absent),
      )
      .field("head", &self.head)
      .field("uploads", &self.uploads)
      .finish_non_exhaustive()
  }
}

/// Request variables passed to `graphql_proto::coerce::coerce_variable_values`.
///
/// [`Variables::Absent`] reads as an empty JSON object (`{}`).
#[derive(Debug, Clone)]
pub(crate) enum Variables<'a> {
  /// No variables object was supplied; reads as `{}`.
  Absent,
  /// A decoded JSON value borrowing its owning [`Tape`].
  Json(Value<'a>),
  /// The same, with uploads in it.
  Mapped(MappedInput<'a>),
}

/// The children of a container, by whichever view it has.
enum Children<J, M> {
  Json(J),
  Mapped(M),
}

impl<J: Iterator, M: Iterator<Item = J::Item>> Iterator for Children<J, M> {
  type Item = J::Item;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    match self {
      Self::Json(children) => children.next(),
      Self::Mapped(children) => children.next(),
    }
  }
}

impl Input for Variables<'_> {
  #[inline]
  fn kind(&self) -> InputKind {
    match self {
      Self::Absent => InputKind::Object,
      Self::Json(value) => value.kind(),
      Self::Mapped(value) => value.kind(),
    }
  }

  #[inline]
  fn as_bool(&self) -> Option<bool> {
    match self {
      Self::Absent => None,
      Self::Json(value) => value.as_bool(),
      Self::Mapped(value) => value.as_bool(),
    }
  }

  #[inline]
  fn as_number(&self) -> Option<&str> {
    match self {
      Self::Absent => None,
      Self::Json(value) => value.as_number(),
      Self::Mapped(value) => value.as_number(),
    }
  }

  #[inline]
  fn as_str(&self) -> Option<&str> {
    match self {
      Self::Absent => None,
      Self::Json(value) => value.as_str(),
      Self::Mapped(value) => value.as_str(),
    }
  }

  #[inline]
  fn elements(&self) -> Option<impl Iterator<Item = Self> + '_> {
    match self {
      Self::Absent => None,
      Self::Json(Value::Array(elements)) => Some(Children::Json(elements.clone().map(Self::Json))),
      Self::Json(_) => None,
      Self::Mapped(value) => Some(Children::Mapped(value.elements()?.map(Self::Mapped))),
    }
  }

  #[inline]
  fn members(&self) -> Option<impl Iterator<Item = (&str, Self)> + '_> {
    #[inline(always)]
    fn wrap<'a, 't: 'a>((k, v): (&'t str, Value<'t>)) -> (&'a str, Variables<'t>) {
      (k, Variables::Json(v))
    }
    match self {
      Self::Absent => Some(Children::Json(None.into_iter().flatten().map(wrap))),
      Self::Json(Value::Object(members)) => Some(Children::Json(
        Some(members.clone()).into_iter().flatten().map(wrap),
      )),
      Self::Json(_) => None,
      Self::Mapped(value) => Some(Children::Mapped(
        value
          .members()?
          .map(|(name, value)| (name, Self::Mapped(value))),
      )),
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
