//! What the nodes of both dialects are kept in: a list, and a value behind a pointer.
//!
//! All of it lies in the memory that the context names, and a refusal of that is the parse's
//! [stop](smear_lexer::tk::Halt::Memory). A production spells neither itself, so this is said here
//! alone.

use std::{boxed::Box, vec::Vec};

use smear_lexer::tk::{Context, Input, PResult};

use crate::value::{Nest, Nestable};

/// An empty list. It takes no memory before its first element.
#[inline(always)]
pub(crate) fn list<'inp, C: Context<'inp>, T>(inp: &Input<'inp, C>) -> Vec<T, C::Alloc> {
  Vec::new_in(inp.alloc())
}

/// Makes room for one element more, so that to push it asks for no memory.
///
/// It stands before the element is read, and not where that is pushed: a node is large, and one that
/// is handed to a function that may fail is copied once more.
#[inline(always)]
pub(crate) fn make_room<'inp, C: Context<'inp>, T>(
  inp: &mut Input<'inp, C>,
  list: &mut Vec<T, C::Alloc>,
) -> PResult<'inp, (), C> {
  if list.len() == list.capacity() && list.try_reserve(1).is_err() {
    return Err(inp.out_of_memory());
  }
  Ok(())
}

/// A list that begins with `first` and most often ends there, as the segments of a path do.
#[cfg(feature = "graphqlx")]
#[inline(always)]
pub(crate) fn list_of<'inp, C: Context<'inp>, T>(
  inp: &mut Input<'inp, C>,
  first: T,
) -> PResult<'inp, Vec<T, C::Alloc>, C> {
  let mut list = list(inp);
  if list.try_reserve_exact(1).is_err() {
    return Err(inp.out_of_memory());
  }
  list.push(first);
  Ok(list)
}

/// `value` behind a pointer that releases what is nested in it in a loop.
#[inline(always)]
pub(crate) fn nest<'inp, C: Context<'inp>, T: Nestable>(
  inp: &mut Input<'inp, C>,
  value: T,
) -> PResult<'inp, Nest<Box<T, C::Alloc>>, C> {
  inp.boxed(value).map(Nest::from_pointer)
}
