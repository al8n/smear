//! What the nodes of both dialects are kept in: a list, and a value behind a pointer.
//!
//! A production spells neither itself, so where the memory of a tree comes from is said here alone.

use std::{boxed::Box, vec::Vec};

use smear_lexer::tk::{Context, Input};

use crate::value::{Nest, Nestable};

/// An empty list. It takes no memory before its first element.
#[inline(always)]
pub(crate) fn list<'inp, C: Context<'inp>, T>(_: &Input<'inp, C>) -> Vec<T> {
  Vec::new()
}

/// A list that begins with `first` and most often ends there, as the segments of a path do.
#[cfg(feature = "graphqlx")]
#[inline(always)]
pub(crate) fn list_of<'inp, C: Context<'inp>, T>(_: &Input<'inp, C>, first: T) -> Vec<T> {
  std::vec![first]
}

/// `value` behind a pointer.
#[cfg(feature = "graphqlx")]
#[inline(always)]
pub(crate) fn boxed<'inp, C: Context<'inp>, T>(_: &Input<'inp, C>, value: T) -> Box<T> {
  Box::new(value)
}

/// `value` behind a pointer that releases what is nested in it in a loop.
#[inline(always)]
pub(crate) fn nest<'inp, C: Context<'inp>, T: Nestable>(
  _: &Input<'inp, C>,
  value: T,
) -> Nest<Box<T>> {
  Nest::new(value)
}
