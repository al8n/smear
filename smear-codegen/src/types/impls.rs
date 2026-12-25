//! The types that each take one impl of a trait: equal ones once, and one whose generic path takes an
//! impl for any arguments with it, since two would overlap.

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::{Span, TokenStream};
use smear_compiler::graphqlx::DefId;
use syn::{GenericArgument, Ident, Item, Path, PathArguments, Type, parse_quote};

use crate::{
  driver::Tables,
  facts::{self, TypeKey, canonical, canonical_path},
  types::{
    generics::{camel_params, declare},
    render::Render,
  },
};

/// One pending impl.
#[derive(Clone)]
enum Pending {
  /// A generated item's.
  Generated(DefId),
  /// A generic path's, for any arguments: the path as first reached, and the largest count of type
  /// arguments reached.
  Generic { path: Path, args: usize },
  /// One type's.
  Concrete(Type),
}

/// The types that take an impl, in first-reached order.
#[derive(Clone)]
pub(crate) struct Impls {
  /// The generated items reached.
  generated: BTreeSet<DefId>,
  /// Each generic path reached, by its key, with its place in `pending`.
  paths: BTreeMap<TypeKey, usize>,
  /// The concrete types reached.
  concrete: BTreeSet<TypeKey>,
  pending: Vec<Pending>,
}

impl Impls {
  /// No type.
  pub(crate) const fn new() -> Self {
    Self {
      generated: BTreeSet::new(),
      paths: BTreeMap::new(),
      concrete: BTreeSet::new(),
      pending: Vec::new(),
    }
  }

  /// Records the item this tree writes for `def`, for any arguments.
  pub(crate) fn record_generated(&mut self, def: DefId) {
    if self.generated.insert(def) {
      self.pending.push(Pending::Generated(def));
    }
  }

  /// Records `path` reached with `args` type arguments, one or more.
  pub(crate) fn record_path(&mut self, path: Path, args: usize) {
    let key = canonical_path(&path, 0);
    if let Some(&at) = self.paths.get(&key) {
      if let Some(Pending::Generic { args: most, .. }) = self.pending.get_mut(at) {
        *most = args.max(*most);
      }
      return;
    }
    self.paths.insert(key, self.pending.len());
    self.pending.push(Pending::Generic { path, args });
  }

  /// Records the concrete type `ty`.
  pub(crate) fn record_concrete(&mut self, ty: &Type) {
    if self.concrete.insert(canonical(ty)) {
      self.pending.push(Pending::Concrete(ty.clone()));
    }
  }

  /// Joins each concrete type to its path's impl, where the path has one: two would overlap.
  fn join_concrete(self) -> Vec<Pending> {
    let mut pending = Vec::with_capacity(self.pending.len());
    let mut most: BTreeMap<TypeKey, usize> = BTreeMap::new();
    for entry in self.pending {
      #[cfg(test)]
      crate::steps::tick();
      if let Pending::Concrete(ty) = &entry
        && let Some((path, args)) = applied_path(ty)
      {
        let key = canonical_path(&path, 0);
        if self.paths.contains_key(&key) {
          let count = most.entry(key).or_default();
          *count = args.max(*count);
          continue;
        }
      }
      pending.push(entry);
    }
    for entry in &mut pending {
      if let Pending::Generic { path, args } = entry
        && let Some(&count) = most.get(&canonical_path(path, 0))
      {
        *args = count.max(*args);
      }
    }
    pending
  }

  /// `impl trait_ for … { body }` for each type, in first-reached order, as `render`'s module spells
  /// it. A generated item's has the bounds of the item. One with a name missing, which was reported,
  /// has none.
  pub(crate) fn emit(
    self,
    render: &Render<'_>,
    tables: &Tables,
    trait_: &Path,
    body: &TokenStream,
  ) -> Vec<Item> {
    let one = |entry: Pending| -> Option<Item> {
      Some(match entry {
        Pending::Generated(id) => {
          let path = render.tree.path_to(render.model, render.from, id)?;
          let def = render.model.def(id);
          let generics = declare(tables, render, def, false)?;
          let (open, applied, clause) = generics.split_for_impl();
          let camel = camel_params(render.names, def);
          parse_quote!(#camel impl #open #trait_ for #path #applied #clause { #body })
        }
        Pending::Generic { path, args } => {
          let params: Vec<Ident> = (0..args)
            .map(|i| Ident::new(&format!("A{i}"), Span::call_site()))
            .collect();
          parse_quote!(impl<#(#params),*> #trait_ for #path<#(#params),*> { #body })
        }
        Pending::Concrete(ty) => parse_quote!(impl #trait_ for #ty { #body }),
      })
    };
    self.join_concrete().into_iter().filter_map(one).collect()
  }
}

/// The path of `ty` without its arguments, and their count, when `ty` is a path whose arguments,
/// one or more, are all types.
pub(crate) fn applied_path(ty: &Type) -> Option<(Path, usize)> {
  let Type::Path(ty) = facts::unwrap_parens(ty) else {
    return None;
  };
  if ty.qself.is_some() {
    return None;
  }
  let mut path = ty.path.clone();
  let last = path.segments.last_mut()?;
  let PathArguments::AngleBracketed(arguments) = core::mem::take(&mut last.arguments) else {
    return None;
  };
  let types = arguments
    .args
    .iter()
    .all(|argument| matches!(argument, GenericArgument::Type(_)));
  (types && !arguments.args.is_empty() && path.segments.iter().all(|seg| seg.arguments.is_none()))
    .then(|| (path, arguments.args.len()))
}
