//! For which type parameters the `!` of an argument tells two types apart in GraphQL.
//!
//! `type Page<T> { items: [T!]! }` reads its parameter as `T!` alone, so `Page<User>` and
//! `Page<User!>` have the same fields and are one type. With `type Box<T> { v: T }` they are two.
//!
//! It is a fact of the schema: every position of a definition counts, whatever a lowering leaves
//! out and whichever types a root reaches, so that hiding a field renames no type. The positions
//! are the types of a definition's fields, of their arguments and of its input fields, its
//! `implements` entries and its union members.
//!
//! Two least fixed points over the parameters, the second over the first:
//!
//! 1. a parameter is *read* when it stands in a position, as `T` or `T!`, itself or under lists;
//!    when `T!` is an argument of any type; or when a bare `T` is the argument for one that is
//!    read;
//! 2. a parameter *shows* when it stands so without its `!`; when a bare `T` is the argument for
//!    one that shows; or when it is not read, since nothing then says that the two types are one.
//!
//! The parameters of a scalar have no position, and what they do is known: a set's element and a
//! map's key are never null, and nor is what a `NonZero` holds, so none of these shows; any other
//! shows. One that is itself a member of a union is never given a `!`, and does not show.
//!
//! Each type is read once, so the whole is linear in the definitions' positions and the types they
//! hold, with a logarithm for each lookup.

use std::{collections::BTreeSet, vec, vec::Vec};

use crate::graphqlx::{
  id::{DefId, MemberId, TyId, TypeExprId, dense},
  model::{Collection, Def, DefKind, Model, NamedTy, TyKind, TypeParamRef},
  positions::run,
};

/// For each type parameter of each definition, whether its argument's `!` tells two types apart.
pub(super) struct Shows {
  /// The place in `shown` of each definition's first type parameter, by definition.
  first: Vec<u32>,
  /// The answers, a definition's parameters in order.
  shown: Vec<bool>,
}

impl Shows {
  /// Those of `model`, one of an analysis that is ok.
  pub(super) fn of(model: &Model) -> Self {
    let mut build = Build::new(model);
    for def in model.defs() {
      build.definition(model.def(def));
    }
    build.finish()
  }

  /// Whether the `!` of the argument for `def`'s type parameter `index` tells two types apart.
  pub(super) fn shows(&self, def: DefId, index: u32) -> bool {
    self
      .first
      .get(def.get() as usize)
      .and_then(|first: &u32| self.shown.get(first.checked_add(index)? as usize))
      .copied()
      .unwrap_or(true)
  }
}

/// A bare type parameter that is the argument for another.
#[derive(Clone, Copy)]
struct Handed {
  /// The parameter it is the argument for.
  to: u32,
  /// The parameter that is handed.
  from: u32,
}

/// The parameters of a model, each told by its place among all of them.
struct Build<'a> {
  /// The model.
  model: &'a Model,
  /// The place of each definition's first type parameter, by definition.
  first: Vec<u32>,
  /// Which are read whatever another reads.
  read: Vec<bool>,
  /// Which stand somewhere without a `!`.
  bare: Vec<bool>,
  /// What is known of a parameter without looking at a position.
  fixed: Vec<Option<bool>>,
  /// Each that is handed on bare.
  handed: Vec<Handed>,
  /// The open types looked into.
  met: BTreeSet<TyId>,
  /// The types still to look into.
  pending: Vec<TyId>,
}

impl<'a> Build<'a> {
  /// The parameters of `model`, of which nothing is known.
  fn new(model: &'a Model) -> Self {
    let mut first: Vec<u32> = Vec::with_capacity(model.defs().len() as usize);
    let mut count: usize = 0;
    for def in model.defs() {
      first.push(dense(count));
      count = count.saturating_add(model.def(def).type_params().len());
    }
    Self {
      model,
      first,
      read: vec![false; count],
      bare: vec![false; count],
      fixed: vec![None; count],
      handed: Vec::new(),
      met: BTreeSet::new(),
      pending: Vec::new(),
    }
  }

  /// The place of the type parameter `index` of `def`.
  fn place(&self, def: DefId, index: u32) -> usize {
    self
      .first
      .get(def.get() as usize)
      .map_or(usize::MAX, |first: &u32| {
        (*first as usize).saturating_add(index as usize)
      })
  }

  /// Reads the positions of `def`.
  fn definition(&mut self, def: Def<'a>) {
    let model: &'a Model = self.model;
    for &entry in def.implements() {
      self.position(entry);
    }
    match def.kind() {
      DefKind::Object | DefKind::Interface => {
        for field in def.fields() {
          self.member(field);
          for argument in model.member(field).arguments() {
            self.member(argument);
          }
        }
      }
      DefKind::InputObject => {
        for field in def.input_fields() {
          self.member(field);
        }
      }
      DefKind::Union => {
        for &member in def.union_members() {
          match model.ty(model.type_expr(member).ty()).kind() {
            TyKind::Param(TypeParamRef { def, index }) => self.fix(def, index, false),
            TyKind::Named(_) | TyKind::List(_) | TyKind::Unresolved => self.position(member),
          }
        }
      }
      DefKind::Scalar => {
        let non_zero = def.id() == model.builtins().non_zero();
        for index in 0..dense(def.type_params().len()) {
          let shows = match def.collection() {
            Some(Collection::Set) => false,
            Some(Collection::Map) => index != 0,
            None => !non_zero,
          };
          self.fix(def.id(), index, shows);
        }
      }
      DefKind::Enum | DefKind::Directive | DefKind::Constant | DefKind::Alias => {}
    }
  }

  /// Says that the type parameter `index` of `def` is read, and whether it shows.
  fn fix(&mut self, def: DefId, index: u32, shows: bool) {
    let at = self.place(def, index);
    if let (Some(fixed), Some(read)) = (self.fixed.get_mut(at), self.read.get_mut(at)) {
      *fixed = Some(shows);
      *read = true;
    }
  }

  /// Reads the type of `member`.
  fn member(&mut self, member: MemberId) {
    if let Some(ty) = self.model.member(member).ty() {
      self.position(ty);
    }
  }

  /// Reads the type that the occurrence `at` stands for: each open type in it once, however many
  /// positions hold it.
  fn position(&mut self, at: TypeExprId) {
    let model: &'a Model = self.model;
    self.pending.push(model.type_expr(at).ty());
    while let Some(id) = self.pending.pop() {
      let ty = model.ty(id);
      if ty.is_closed() {
        continue;
      }
      match ty.kind() {
        TyKind::Param(TypeParamRef { def, index }) => {
          let place = self.place(def, index);
          if let (Some(read), Some(bare)) = (self.read.get_mut(place), self.bare.get_mut(place)) {
            *read = true;
            *bare |= !ty.non_null();
          }
        }
        TyKind::List(element) => {
          if self.met.insert(id) {
            self.pending.push(element);
          }
        }
        TyKind::Named(NamedTy { def, args }) => {
          if self.met.insert(id) {
            self.arguments(def, args);
          }
        }
        TyKind::Unresolved => {}
      }
    }
  }

  /// Reads `args`, the arguments of a type of `def`: each that is a type parameter here, and the
  /// others when their turn comes.
  fn arguments(&mut self, def: DefId, args: &[TyId]) {
    let model: &'a Model = self.model;
    for (index, &argument) in (0..).zip(args) {
      let ty = model.ty(argument);
      let TyKind::Param(param) = ty.kind() else {
        self.pending.push(argument);
        continue;
      };
      let from = self.place(param.def(), param.index());
      if !ty.non_null() {
        let to = dense(self.place(def, index));
        self.handed.push(Handed {
          to,
          from: dense(from),
        });
      } else if let Some(read) = self.read.get_mut(from) {
        *read = true;
      }
    }
  }

  /// The two fixed points.
  fn finish(self) -> Shows {
    let Self {
      first,
      mut read,
      bare,
      fixed,
      mut handed,
      ..
    } = self;
    handed.sort_unstable_by_key(|one: &Handed| one.to);
    spread(&handed, &fixed, &mut read);
    let mut shown: Vec<bool> = Vec::with_capacity(fixed.len());
    for ((fixed, bare), read) in fixed.iter().zip(&bare).zip(&read) {
      shown.push(fixed.unwrap_or(*bare || !*read));
    }
    spread(&handed, &fixed, &mut shown);
    Shows { first, shown }
  }
}

/// Marks each parameter that is handed on to a marked one, but for those that `fixed` knows.
/// `handed` is sorted by the parameter handed to.
fn spread(handed: &[Handed], fixed: &[Option<bool>], marks: &mut [bool]) {
  let mut pending: Vec<u32> = (0..)
    .zip(marks.iter())
    .filter(|&(_, marked): &(u32, &bool)| *marked)
    .map(|(at, _): (u32, &bool)| at)
    .collect();
  while let Some(to) = pending.pop() {
    for one in run(handed, to, |one: &Handed| one.to) {
      let from = one.from as usize;
      if fixed.get(from).is_none_or(Option::is_some) {
        continue;
      }
      if let Some(mark) = marks.get_mut(from)
        && !core::mem::replace(mark, true)
      {
        pending.push(one.from);
      }
    }
  }
}

#[cfg(test)]
mod tests;
