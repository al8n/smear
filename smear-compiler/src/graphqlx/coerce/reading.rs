//! What a tree is read under.
//!
//! A value may write a type before it, its head, and a head may name the type parameters in scope
//! where it is written: those of the definition the tree stands in, its owner. So one tree reads
//! differently at each instantiation of its owner, and whatever is kept of a reading is kept by the
//! tree and by that instantiation together.
//!
//! The two are one value here, made in one place: [`Coercion::reading`] makes a [`Reading`] of a
//! tree, a type and the instantiation of the tree's owner, and no other file takes one apart. An
//! instantiation of another definition gives a tree nothing: a default is read under its own
//! definition's instantiation, whatever literal leaves it out.
//!
//! So may a path that stands alone for a type's own default, `= T`, name a type parameter, where a
//! union's value or an interface's is expected: it is then the argument that the instantiation gives
//! the parameter, and it is read under the same environment.
//!
//! A tree in which no head and no such path names a type parameter has no environment, and what is
//! kept of a node under which none stands is kept without one: a string is read once, whatever the
//! instantiation.

use std::vec::Vec;

use crate::graphqlx::{
  id::{DefId, TyId, TypeExprId},
  model::Shape,
  raw::{RawHead, RawKind, RawNode, RawTree, RawTypedObject},
  types::Stop,
};

use super::{Coercion, generic_defaults::LeftOpen};

/// The instantiation of its owner that a tree's heads are read under, in its nullable form: none
/// for a tree in which no head, and no path that may name a type, names a type parameter. The owner's own type, its parameters for its
/// arguments, reads each head as it is written.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct TreeEnv(Option<TyId>);

/// A tree with what its heads are read under: one value, so that neither stands beside another's.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct TreeRead {
  /// The tree.
  tree: u32,
  /// What its heads are read under.
  env: TreeEnv,
}

/// A tree and what it is read as: what its count is kept by.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Reading {
  /// The tree, and what its heads are read under.
  read: TreeRead,
  /// The type it is read against.
  ty: Option<TyId>,
}

impl Reading {
  /// The tree.
  pub(super) const fn tree(self) -> u32 {
    self.read.tree
  }

  /// The type it is read against.
  pub(super) const fn ty(self) -> Option<TyId> {
    self.ty
  }

  /// The tree, and what its heads are read under.
  pub(super) const fn read(self) -> TreeRead {
    self.read
  }
}

impl Coercion<'_, '_, '_> {
  /// The tree `tree` read against `ty`, where its owner is instantiated as `of`: the one maker of a
  /// reading.
  pub(super) fn reading(&mut self, tree: u32, ty: Option<TyId>, of: Option<TyId>) -> Reading {
    Reading {
      read: TreeRead {
        tree,
        env: self.tree_env(tree, of),
      },
      ty,
    }
  }

  /// The tree `tree` read against `ty` where it is written: each head as it is.
  pub(super) fn written_reading(&mut self, tree: u32, ty: Option<TyId>) -> Reading {
    // The owner's own type is a type of the model from then on: it is made for a tree that needs
    // it alone.
    let of = if self.names_parameter_in(tree) {
      self
        .tree_owner(tree)
        .map(|owner: DefId| self.own_type(owner))
    } else {
      None
    };
    self.reading(tree, ty, of)
  }

  /// `recorded`, a reading that names type parameters of `def`, under `of`, a named type of `def`:
  /// the type, when it is written open, rebuilt, charged and kept; and what its heads are read
  /// under, `of` itself for `def`'s own type, and otherwise rebuilt too. `None` where a rebuild
  /// finds no parameter of `def`.
  pub(super) fn read_under(
    &mut self,
    recorded: Reading,
    of: TyId,
    def: DefId,
  ) -> Result<Option<Reading>, Stop> {
    let ty = match recorded.ty {
      Some(ty) if !self.builder.ty_closed(ty) => match self.rebuilt(ty, of, def)? {
        Some(under) => Some(under),
        None => return Ok(None),
      },
      ty => ty,
    };
    let env = match recorded.read.env.0 {
      Some(env) if !self.builder.ty_closed(env) => {
        if env == self.own_type(def) {
          Some(self.nullable(of, def))
        } else {
          match self.rebuilt(env, of, def)? {
            Some(under) => Some(under),
            None => return Ok(None),
          }
        }
      }
      env => env,
    };
    Ok(Some(Reading {
      read: TreeRead {
        tree: recorded.read.tree,
        env: TreeEnv(env),
      },
      ty,
    }))
  }

  /// Whether `reading` is another at each instantiation of the definition it is written in: its
  /// type names a type parameter, or what its heads are read under does.
  pub(super) fn is_open(&self, reading: Reading) -> bool {
    [reading.ty, reading.read.env.0]
      .into_iter()
      .flatten()
      .any(|ty: TyId| !self.builder.ty_closed(ty))
  }

  /// Whether `reading`, of a default left out, is not the one the default was judged by where it is
  /// written: its type was `rebuilt`, or its heads are read under an instantiation.
  pub(super) const fn is_judged(reading: Reading, rebuilt: bool) -> bool {
    rebuilt || reading.read.env.0.is_some()
  }

  /// The type of the head `head` where `read` reads it: its occurrence's, with the environment's
  /// arguments for the owner's parameters, unless the environment is the owner's own type. `None`
  /// for one with no type. The one reader of an environment.
  pub(super) fn head_ty(&mut self, head: u32, read: TreeRead) -> Result<Option<TyId>, Stop> {
    let Some(ty) = self.written_head(head) else {
      return Ok(None);
    };
    if self.builder.ty_closed(ty) {
      return Ok(Some(ty));
    }
    // A directive's default where its type arguments are not complete is read under none: the head is
    // as it is written.
    let (Some(env), Some(owner)) = (read.env.0, self.tree_owner(read.tree)) else {
      return Ok(Some(ty));
    };
    if env == self.own_type(owner) {
      return Ok(Some(ty));
    }
    Ok(Some(self.rebuilt(ty, env, owner)?.unwrap_or(ty)))
  }

  /// The type of the head `head` as it is written: its occurrence's. `None` for one with no type.
  pub(super) fn written_head(&self, head: u32) -> Option<TyId> {
    let occurrence: TypeExprId = self
      .raw
      .heads
      .get(head as usize)
      .map(|head: &RawHead| head.occurrence)?;
    self.builder.occurrence(occurrence)?.ty
  }

  /// Whether what `read`'s heads are read under leaves a type parameter as it is: it names one
  /// itself, or there is none, as where a directive's type arguments are not complete.
  pub(super) fn is_env_open(&self, read: TreeRead) -> bool {
    read
      .env
      .0
      .is_none_or(|env: TyId| !self.builder.ty_closed(env))
  }

  /// Whether a head at `node`, or under it, is not known where `read` reads it: it names a type
  /// parameter, and what it is read under does not say what that is.
  pub(super) fn is_open_under(&self, node: u32, read: TreeRead) -> bool {
    self.is_env_open(read) && self.open_head_under(node)
  }

  /// Whether a head at `node`, or under it, or a path that may name a type, is not known where
  /// `read` reads it.
  pub(super) fn is_unknown_under(&self, node: u32, read: TreeRead) -> bool {
    self.is_env_open(read) && self.names_parameter_under(node)
  }

  /// The type that `node` names where a type is wanted, when it is the bare name of a type
  /// parameter of its tree's owner: the argument that what `read`'s tree is read under gives the
  /// parameter, nullable, or the parameter itself where it is read as it is written. `None` for any
  /// other node.
  pub(super) fn path_argument(&mut self, node: u32, read: TreeRead) -> Option<TyId> {
    self.raw.open_paths.binary_search(&node).ok()?;
    let RawKind::Path(row) = self.kind(node) else {
      return None;
    };
    let index = self.raw.paths.get(row as usize)?.param?;
    let argument = *self.builder.ty_args(read.env.0?).get(index as usize)?;
    Some(self.builder.intern_nullness(argument, false))
  }

  /// Whether a head at `node`, or under it, names a type parameter still where `read` reads it. An
  /// environment that names one says all the same what others are: under `Pair<A, string>` a head
  /// that is `Pair`'s second type parameter is known.
  pub(super) fn is_left_open(&mut self, node: u32, read: TreeRead) -> bool {
    if !self.is_open_under(node, read) {
      return false;
    }
    self.leave_open(read);
    self
      .generic_defaults
      .left_open
      .get(&read)
      .is_none_or(|open: &LeftOpen| self.one_under(&open.heads, node))
  }

  /// Whether a head at `node`, or under it, or a path that may name a type, names a type parameter
  /// still where `read` reads it, as [`is_left_open`](Self::is_left_open) says of a head.
  pub(super) fn is_left_unknown(&mut self, node: u32, read: TreeRead) -> bool {
    if !self.is_unknown_under(node, read) {
      return false;
    }
    self.leave_open(read);
    self
      .generic_defaults
      .left_open
      .get(&read)
      .is_none_or(|open: &LeftOpen| {
        self.one_under(&open.heads, node) || self.one_under(&open.paths, node)
      })
  }

  /// Keeps what names a type parameter still where `read` reads its tree, gone through once: nothing
  /// where its environment says none of them, and each does.
  fn leave_open(&mut self, read: TreeRead) {
    let (Some(env), Some(owner)) = (read.env.0, self.tree_owner(read.tree)) else {
      return;
    };
    if env == self.own_type(owner) || self.generic_defaults.left_open.contains_key(&read) {
      return;
    }
    let mut open = LeftOpen::default();
    for node in self.open_heads_of(read.tree) {
      self.types.tick();
      // One that a limit kept from being built is told to whoever reads it.
      if let Some(head) = self.head_of(node)
        && let Ok(Some(ty)) = self.head_ty(head, read)
        && !self.builder.ty_closed(ty)
      {
        open.heads.push(node);
      }
    }
    for node in self.nodes_in(&self.raw.open_paths, read.tree) {
      self.types.tick();
      if self
        .path_argument(node, read)
        .is_some_and(|ty: TyId| !self.builder.ty_closed(ty))
      {
        open.paths.push(node);
      }
    }
    self.generic_defaults.left_open.insert(read, open);
  }

  /// The head of `node`, for a typed form.
  pub(super) fn head_of(&self, node: u32) -> Option<u32> {
    match self.kind(node) {
      RawKind::Typed(head) => Some(head),
      RawKind::TypedObject(row) => self
        .raw
        .typed_objects
        .get(row as usize)
        .map(|typed: &RawTypedObject| typed.head),
      _ => None,
    }
  }

  /// What `read`'s heads are read under, for what is kept of `node` alone: none when no head under
  /// it, and no path that may name a type, names a type parameter.
  pub(super) fn env_at(&self, node: u32, read: TreeRead) -> TreeEnv {
    if read.env.0.is_some() && self.names_parameter_under(node) {
      read.env
    } else {
      TreeEnv(None)
    }
  }

  /// `read` with what [`env_at`](Self::env_at) keeps for `node`: what is kept of the node, and is
  /// read again by whoever fills it, is kept by this.
  pub(super) fn read_at(&self, node: u32, read: TreeRead) -> TreeRead {
    TreeRead {
      env: self.env_at(node, read),
      ..read
    }
  }

  /// The tree that `read` reads.
  pub(super) fn raw_tree(&self, read: TreeRead) -> Option<RawTree> {
    self.raw.trees.get(read.tree as usize).copied()
  }

  /// Whether `a` and `b` are one type but for the outer `!`.
  pub(super) fn same_type(&self, a: TyId, b: TyId) -> bool {
    if a == b {
      return true;
    }
    match (self.builder.ty_shape(a), self.builder.ty_shape(b)) {
      (Some(Shape::Named(one)), Some(Shape::Named(other))) => {
        one == other && self.builder.ty_args(a) == self.builder.ty_args(b)
      }
      (Some(Shape::List(one)), Some(Shape::List(other))) => one == other,
      _ => false,
    }
  }

  /// `def`'s type with its own type parameters for its arguments, nullable: made once, and no
  /// occurrence's.
  pub(super) fn own_type(&mut self, def: DefId) -> TyId {
    if let Some(&own) = self.own_types.get(&def) {
      return own;
    }
    let count = self.builder.type_param_count(def);
    let mut args: Vec<TyId> = Vec::with_capacity(count as usize);
    for index in 0..count {
      args.push(self.builder.intern_param(def, index, false));
    }
    let own = self.builder.intern_named(def, &args, false);
    self.own_types.insert(def, own);
    own
  }

  /// What the heads of the tree `tree` are read under where its owner is instantiated as `of`:
  /// `of`'s nullable form, when one of them, or a path that may name a type, names a type parameter
  /// and `of` is a type of the owner.
  fn tree_env(&mut self, tree: u32, of: Option<TyId>) -> TreeEnv {
    let (Some(of), Some(owner)) = (of, self.tree_owner(tree)) else {
      return TreeEnv(None);
    };
    if !self.names_parameter_in(tree) || !self.is_named(of, owner) {
      return TreeEnv(None);
    }
    TreeEnv(Some(self.nullable(of, owner)))
  }

  /// The definition whose type parameters are in scope where the tree `tree` is written.
  fn tree_owner(&self, tree: u32) -> Option<DefId> {
    self.raw.trees.get(tree as usize)?.owner
  }

  /// Whether a head of the tree `tree` names a type parameter.
  pub(super) fn open_head_in(&self, tree: u32) -> bool {
    !self.raw.open_heads.is_empty()
      && self
        .raw
        .trees
        .get(tree as usize)
        .is_some_and(|tree: &RawTree| self.open_head_under(tree.root))
  }

  /// Whether a head of the tree `tree`, or a path of it that may name a type, names a type
  /// parameter: the tree reads differently at each instantiation of its owner.
  pub(super) fn names_parameter_in(&self, tree: u32) -> bool {
    !(self.raw.open_heads.is_empty() && self.raw.open_paths.is_empty())
      && self
        .raw
        .trees
        .get(tree as usize)
        .is_some_and(|tree: &RawTree| self.names_parameter_under(tree.root))
  }

  /// Whether a head at `node`, or under it, or a path that may name a type, names a type parameter.
  fn names_parameter_under(&self, node: u32) -> bool {
    self.open_head_under(node) || self.one_under(&self.raw.open_paths, node)
  }

  /// The nodes of the tree `tree` whose heads name a type parameter, in order.
  pub(super) fn open_heads_of(&self, tree: u32) -> Vec<u32> {
    self.nodes_in(&self.raw.open_heads, tree)
  }

  /// Those of `nodes`, ascending, that are nodes of the tree `tree`, in order.
  fn nodes_in(&self, nodes: &[u32], tree: u32) -> Vec<u32> {
    let Some(root) = self
      .raw
      .trees
      .get(tree as usize)
      .map(|tree: &RawTree| tree.root)
    else {
      return Vec::new();
    };
    let after = self
      .raw
      .nodes
      .get(root as usize)
      .map_or(root, |raw: &RawNode| raw.after);
    let first = nodes.partition_point(|&held: &u32| held < root);
    nodes
      .get(first..)
      .unwrap_or_default()
      .iter()
      .copied()
      .take_while(|&held: &u32| held < after)
      .collect()
  }

  /// Whether a head at `node`, or under it, names a type parameter.
  fn open_head_under(&self, node: u32) -> bool {
    self.one_under(&self.raw.open_heads, node)
  }

  /// Whether one of `nodes`, ascending, is `node` or lies under it.
  fn one_under(&self, nodes: &[u32], node: u32) -> bool {
    let after = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(node, |raw: &RawNode| raw.after);
    let first = nodes.partition_point(|&held: &u32| held < node);
    nodes.get(first).is_some_and(|&held: &u32| held < after)
  }
}
