//! Identity `vitrina::Nullness<Scope>` impls emitted in the tree's root module after `Scope`
//! (design §5.4, §10.1; CG3, CG5).

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, MemberId, Model};
use syn::{GenericArgument, Ident, Item, Path, PathArguments, Type, ext::IdentExt, parse_quote};

use crate::{
  CodegenOptions, Place, RustType,
  facts::{self, TypeKey, canonical, canonical_path},
  names::{Names, is_camel_case},
  outline::Outline,
  rust_type::{Leaf, Lower},
  tree::Tree,
  types::{generics::Generics, render::Render, size::Sizes},
  walk::{Disposition, Kind},
};

/// One pending identity impl, collected in first-reached order.
enum Pending {
  /// A generated item's.
  Generated(DefId),
  /// A generic path's, for any arguments: the path as first reached, and the largest count of type
  /// arguments reached.
  Generic { path: Path, args: usize },
  /// One type's.
  Concrete(Type),
}

/// The root-module identity `vitrina::Nullness<Scope>` impls built from Stage 7's mapped types.
pub(crate) struct Identity {
  items: Vec<Item>,
}

impl Identity {
  /// An empty table, before Stage 7 runs.
  pub(crate) const fn empty() -> Self {
    Self { items: Vec::new() }
  }

  /// Builds the identity impls in the order Stage 7 first reaches each key (design §5.4, §10.1).
  #[allow(
    clippy::too_many_arguments,
    reason = "Stage 7.5 reads the immutable tables assembled before hooks run"
  )]
  pub(crate) fn build(
    model: &Model,
    outline: &Outline,
    sizes: &Sizes,
    names: &Names,
    tree: &Tree,
    generics: &Generics,
    param_defaults: &BTreeMap<(DefId, u32), RustType>,
    field_types: &BTreeMap<MemberId, RustType>,
    options: &CodegenOptions,
  ) -> Self {
    let mut collector = Collector {
      render: Render {
        model,
        tree,
        names,
        options,
        from: None,
        qualified: None,
      },
      outline,
      generics,
      generated: BTreeSet::new(),
      paths: BTreeMap::new(),
      concrete: BTreeSet::new(),
      pending: Vec::new(),
    };

    for def_id in model.defs() {
      let def = model.def(def_id);
      match outline.disposition(def_id) {
        Disposition::Emit(Kind::Object | Kind::InputObject { .. }) => {}
        // Its getters name the types of its fields.
        Disposition::Emit(Kind::Interface) if def.type_params().next().is_none() => {}
        _ => continue,
      }
      let emit_flags = crate::types::generics::emitted_default_flags(model, def, sizes);
      // CG4 guarantees emitted parameter defaults only reference strictly earlier parameters, so
      // one forward pass resolves every chained default target in O(n).
      let mut resolved_defaults: Vec<Option<&RustType>> = vec![None; emit_flags.len()];

      for (idx, (param, &emitted)) in def.type_params().zip(emit_flags.iter()).enumerate() {
        #[cfg(test)]
        crate::steps::tick();
        if !emitted {
          continue;
        }
        if let Some(rt) = param_defaults.get(&(def_id, param.index())) {
          let inner = match rt.lower().as_ref() {
            Lower::Option(inner) | Lower::Presence(inner) => inner.as_ref(),
            other => other,
          };
          let terminal = match inner {
            Lower::Leaf(Leaf::Param { def, index, .. }) if *def == def_id => {
              let target = *index as usize;
              if target < idx {
                resolved_defaults[target]
              } else {
                None
              }
            }
            _ => Some(rt),
          };
          resolved_defaults[idx] = terminal;
          if generics.is_bounded(def_id, param.index())
            && let Some(target_rt) = terminal
          {
            collector.record_reached(target_rt.lower());
          }
          collector.walk_lower(rt.lower());
        }
      }

      for &member_id in outline.members(def_id) {
        #[cfg(test)]
        crate::steps::tick();
        if let Some(rt) = field_types.get(&member_id) {
          collector.walk_lower(rt.lower());
        }
      }
    }

    collector.join_concrete();

    let vitrina = options.vitrina();
    // Qualify with `self::` so a generic item parameter named `Scope` (or a scope marker configured
    // as `A0`) can never shadow the root module's scope marker inside an identity `impl`.
    let scope = crate::tree::scope_path(model, None, options.scope());
    let mut items = Vec::new();
    for entry in collector.pending {
      match entry {
        Pending::Generated(def_id) => {
          if let Some(item) = emit_generated(model, names, tree, generics, def_id, &vitrina, &scope)
          {
            items.push(item);
          }
        }
        Pending::Generic { path, args } => {
          items.push(emit_generic_path(&path, args, &vitrina, &scope));
        }
        Pending::Concrete(ty) => items.push(parse_quote! {
          impl #vitrina::Nullness<#scope> for #ty {
            type NonNull = Self;
          }
        }),
      }
    }

    Self { items }
  }

  /// The emitted `impl` items, in first-reached order.
  pub(crate) fn items(&self) -> &[Item] {
    &self.items
  }
}

struct Collector<'a> {
  /// The speller at the tree's root, where the impls stand.
  render: Render<'a>,
  outline: &'a Outline,
  generics: &'a Generics,
  /// The generated items reached.
  generated: BTreeSet<DefId>,
  /// Each generic path reached, by its key, with its place in `pending`.
  paths: BTreeMap<TypeKey, usize>,
  /// The concrete types reached.
  concrete: BTreeSet<TypeKey>,
  pending: Vec<Pending>,
}

impl Collector<'_> {
  /// Walks a type's recipe looking for occurrences of generic definitions whose bounded parameters
  /// receive type arguments.
  fn walk_lower(&mut self, lower: &Lower) {
    #[cfg(test)]
    crate::steps::tick();
    match lower {
      Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) | Lower::Vec(inner) => {
        self.walk_lower(inner);
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Map { key, value, .. } => {
          self.walk_lower(key);
          self.walk_lower(value);
        }
        Leaf::Set { member, .. } => {
          self.walk_lower(member);
        }
        Leaf::Generated { def, args } => {
          for (idx, arg_lower) in args.iter().enumerate() {
            if self.generics.is_bounded(*def, idx as u32) {
              self.record_reached(arg_lower);
            }
            self.walk_lower(arg_lower);
          }
        }
        Leaf::Interface { args, .. } | Leaf::ExternGeneric { args, .. } => {
          for arg in args {
            self.walk_lower(arg);
          }
        }
        _ => {}
      },
    }
  }

  /// Records the concrete type inside `ty`'s outer `Option`s, which a hook's own type may hold:
  /// `Option` itself takes no identity impl.
  fn record_opaque(&mut self, mut ty: &Type) {
    while let Some(inner) = facts::unwrap_option_type(ty) {
      ty = inner;
    }
    if !facts::is_option_type(ty) {
      self.record_concrete(ty);
    }
  }

  /// Records a type reaching a bounded parameter (unwrapping outer `Option` and skipping `P`/`P!`).
  fn record_reached(&mut self, lower: &Lower) {
    // Unwrap outer `Option<T>`: vitrina's blanket `Option<T>` impl delegates to `T`.
    let inner = match lower {
      Lower::Option(inner) | Lower::Presence(inner) => inner.as_ref(),
      other => other,
    };

    match inner {
      // `P` and `P!` reach no key: `P` is bounded instead.
      Lower::Leaf(Leaf::Param { .. }) => {}
      // Its type parameters have no name in this tree, and it bounds none.
      Lower::Leaf(Leaf::Generated { def, args })
        if !args.is_empty() && self.outline.place(*def) == Place::OtherCrate =>
      {
        if let Some((path, args)) = self.render.applied(inner) {
          self.record_path(path, args.len());
        }
      }
      Lower::Leaf(Leaf::Generated { def, .. }) => {
        if self.generated.insert(*def) {
          self.pending.push(Pending::Generated(*def));
        }
      }
      Lower::Vec(..)
      | Lower::Leaf(Leaf::Map { .. } | Leaf::Set { .. } | Leaf::ExternGeneric { .. }) => {
        if let Some((path, args)) = self.render.applied(inner) {
          self.record_path(path, args.len());
        }
      }
      _ => {
        if let Some(ty) = self.render.ty(inner) {
          self.record_opaque(&ty);
        }
      }
    }
  }

  /// Records `path` reached with `args` type arguments.
  fn record_path(&mut self, path: Path, args: usize) {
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

  /// Records the concrete type `ty`. One whose path is a standard container's reaches the path: no
  /// container bounds its parameters.
  fn record_concrete(&mut self, ty: &Type) {
    if let Some((path, args)) = applied_path(ty)
      && facts::is_std_container(&path)
    {
      self.record_path(path, args);
      return;
    }
    if self.concrete.insert(canonical(ty)) {
      self.pending.push(Pending::Concrete(ty.clone()));
    }
  }

  /// Joins each concrete type to its path's impl, where the path has one: two would overlap.
  fn join_concrete(&mut self) {
    let mut pending = Vec::with_capacity(self.pending.len());
    let mut most: BTreeMap<TypeKey, usize> = BTreeMap::new();
    for entry in core::mem::take(&mut self.pending) {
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
    self.pending = pending;
  }
}

/// The path of `ty` without its arguments, and their count, when `ty` is a path whose arguments,
/// one or more, are all types.
fn applied_path(ty: &Type) -> Option<(Path, usize)> {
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

/// Emits `impl<A0, …> #vitrina::Nullness<#scope> for #path<A0, …> { type NonNull = Self; }`.
fn emit_generic_path(path: &Path, arity: usize, vitrina: &Path, scope: &Path) -> Item {
  let params: Vec<Ident> = (0..arity)
    .map(|i| Ident::new(&format!("A{i}"), Span::call_site()))
    .collect();
  parse_quote! {
    impl<#(#params),*> #vitrina::Nullness<#scope> for #path<#(#params),*> {
      type NonNull = Self;
    }
  }
}

/// Emits the identity impl for a generated item `def_id` from the root module (`self::…`).
fn emit_generated(
  model: &Model,
  names: &Names,
  tree: &Tree,
  generics: &Generics,
  def_id: DefId,
  vitrina: &Path,
  scope: &Path,
) -> Option<Item> {
  let path = tree.path_to(model, None, def_id)?;
  let def = model.def(def_id);
  let mut param_idents: Vec<Ident> = Vec::new();
  let mut param_decls: Vec<proc_macro2::TokenStream> = Vec::new();
  let mut needs_camel_allow = false;

  for param in def.type_params() {
    let ident = names.type_param(def_id, param.index())?.clone();
    if !is_camel_case(&ident.unraw().to_string()) {
      needs_camel_allow = true;
    }
    if generics.is_bounded(def_id, param.index()) {
      param_decls.push(quote::quote!(#ident: #vitrina::Nullness<#scope>));
    } else {
      param_decls.push(quote::quote!(#ident));
    }
    param_idents.push(ident);
  }

  if param_idents.is_empty() {
    Some(parse_quote! {
      impl #vitrina::Nullness<#scope> for #path {
        type NonNull = Self;
      }
    })
  } else if needs_camel_allow {
    Some(parse_quote! {
      #[allow(non_camel_case_types)]
      impl<#(#param_decls),*> #vitrina::Nullness<#scope> for #path<#(#param_idents),*> {
        type NonNull = Self;
      }
    })
  } else {
    Some(parse_quote! {
      impl<#(#param_decls),*> #vitrina::Nullness<#scope> for #path<#(#param_idents),*> {
        type NonNull = Self;
      }
    })
  }
}

#[cfg(test)]
mod tests;
