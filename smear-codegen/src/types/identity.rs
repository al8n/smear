//! Identity `vitrina::Nullness<Scope>` impls emitted in the tree's root module after `Scope`
//! (design §5.4, §10.1; CG3, CG5).

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, MemberId, Model};
use syn::{Ident, Item, Path, Type, ext::IdentExt, parse_quote};

use crate::{
  CodegenOptions, RustType,
  facts::{self, TypeKey, canonical, canonical_path, outer_canonical_path},
  names::{Names, is_camel_case},
  rust_type::{Leaf, Lower, MapKind, SetKind},
  tree::{Heap, Tree},
  types::{Reprs, generics::Generics},
  walk::{Disposition, Kind},
};

/// Deduplication key for identity impls in first-reached order.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum ImplKey {
  Generated(DefId),
  Generic(TypeKey),
  Concrete(TypeKey),
}

/// One pending identity impl collected in first-reached order.
enum PendingImpl {
  Generated(DefId),
  StdGeneric {
    key: TypeKey,
    heap: Heap,
    arity: usize,
  },
  ExternGeneric {
    key: TypeKey,
    path: Path,
    arity: usize,
  },
  Concrete {
    outer_generic: Option<TypeKey>,
    ty: Type,
  },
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
    dispositions: &[Disposition],
    names: &Names,
    tree: &Tree,
    reprs: &Reprs,
    generics: &Generics,
    param_defaults: &BTreeMap<(DefId, u32), RustType>,
    field_types: &BTreeMap<MemberId, RustType>,
    options: &CodegenOptions,
  ) -> Self {
    let mut collector = Collector {
      tree,
      reprs,
      generics,
      seen: BTreeSet::new(),
      pending: Vec::new(),
    };

    for def_id in model.defs() {
      let Some(Disposition::Emit(kind @ (Kind::Object | Kind::InputObject))) =
        dispositions.get(def_id.get() as usize).copied()
      else {
        continue;
      };
      let def = model.def(def_id);

      for param in def.type_params() {
        if let Some(rt) = param_defaults.get(&(def_id, param.index())) {
          if generics.is_bounded(def_id, param.index()) {
            collector.record_reached_rust_type(rt);
          }
          collector.walk_rust_type(rt.lower(), rt.ty());
        }
      }

      let members = if kind == Kind::InputObject {
        def.input_fields()
      } else {
        def.fields()
      };
      for member_id in members {
        if let Some(rt) = field_types.get(&member_id) {
          collector.walk_rust_type(rt.lower(), rt.ty());
        }
      }
    }

    let generic_keys: BTreeSet<TypeKey> = collector
      .pending
      .iter()
      .filter_map(|entry| match entry {
        PendingImpl::StdGeneric { key, .. } | PendingImpl::ExternGeneric { key, .. } => {
          Some(key.clone())
        }
        _ => None,
      })
      .collect();

    let vitrina = options.vitrina();
    // Qualify with `self::` so a generic item parameter named `Scope` (or a scope marker configured
    // as `A0`) can never shadow the root module's scope marker inside an identity `impl`.
    let scope = crate::tree::scope_path(model, None, options.scope());
    let mut items = Vec::new();
    for entry in collector.pending {
      match entry {
        PendingImpl::Generated(def_id) => {
          if let Some(item) = emit_generated(model, names, tree, generics, def_id, &vitrina, &scope)
          {
            items.push(item);
          }
        }
        PendingImpl::StdGeneric { heap, arity, .. } => {
          if let Some(path) = tree.heap(heap) {
            items.push(emit_generic_path(&path, arity, &vitrina, &scope));
          }
        }
        PendingImpl::ExternGeneric { path, arity, .. } => {
          items.push(emit_generic_path(&path, arity, &vitrina, &scope));
        }
        PendingImpl::Concrete { outer_generic, ty } => {
          // CG3: a concrete type whose outer path + arity is a generic key belongs to that key.
          if outer_generic
            .as_ref()
            .is_some_and(|key| generic_keys.contains(key))
          {
            continue;
          }
          items.push(parse_quote! {
            impl #vitrina::Nullness<#scope> for #ty {
              type NonNull = Self;
            }
          });
        }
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
  tree: &'a Tree,
  reprs: &'a Reprs,
  generics: &'a Generics,
  seen: BTreeSet<ImplKey>,
  pending: Vec<PendingImpl>,
}

impl Collector<'_> {
  /// Walks a mapped `RustType` looking for occurrences of generic definitions whose bounded
  /// parameters receive type arguments.
  fn walk_rust_type(&mut self, lower: Option<&Lower>, _ty: &Type) {
    let Some(lower) = lower else {
      return;
    };
    self.walk_lower(lower);
  }

  fn walk_lower(&mut self, lower: &Lower) {
    match lower {
      Lower::Option(_, inner) | Lower::Box(inner) | Lower::Vec(_, inner) => {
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
        Leaf::Generated { def, args, arg_tys } => {
          for (idx, (arg_lower, arg_ty)) in args.iter().zip(arg_tys.iter()).enumerate() {
            if self.generics.is_bounded(*def, idx as u32) {
              self.record_reached(Some(arg_lower), arg_ty);
            }
            self.walk_lower(arg_lower);
          }
        }
        Leaf::ExternGeneric { args, .. } => {
          for arg in args {
            self.walk_lower(arg);
          }
        }
        _ => {}
      },
    }
  }

  /// Records a mapped `RustType` (base or opaque override) reaching a bounded parameter.
  fn record_reached_rust_type(&mut self, rt: &RustType) {
    if let Some(lower) = rt.lower() {
      self.record_reached(Some(lower), rt.ty());
      return;
    }
    let target = match rt.shape() {
      crate::Shape::Option { inner } => inner,
      _ => rt.ty(),
    };
    self.record_opaque(target);
  }

  /// Unwraps any outer `Option<…>` on an opaque override type and records its inner concrete key
  /// without emitting an identity impl for `Option` itself.
  fn record_opaque(&mut self, mut ty: &Type) {
    while let Some(inner) = facts::unwrap_option_type(ty) {
      ty = inner;
    }
    if !facts::is_option_type(ty) {
      self.record_concrete(ty);
    }
  }

  /// Records a type reaching a bounded parameter (unwrapping outer `Option` and skipping `P`/`P!`).
  fn record_reached(&mut self, lower: Option<&Lower>, ty: &Type) {
    let Some(lower) = lower else {
      self.record_opaque(ty);
      return;
    };

    // Unwrap outer `Option<T>`: vitrina's blanket `Option<T>` impl delegates to `T`.
    let (inner_lower, inner_ty) = match lower {
      Lower::Option(inner_ty, inner) => (inner.as_ref(), inner_ty.as_ref()),
      other => (other, ty),
    };

    match inner_lower {
      // CG5: `P` and `P!` reach no key (Rule 2 bounds `P` instead).
      Lower::Leaf(Leaf::Param { .. }) => {}
      Lower::Vec(_, _) => {
        self.record_std_generic(Heap::Vec, 1);
      }
      Lower::Leaf(Leaf::Map { kind, .. }) => {
        let heap = match kind {
          MapKind::BTree => Heap::BTreeMap,
          MapKind::Hash => Heap::HashMap,
        };
        self.record_std_generic(heap, 2);
      }
      Lower::Leaf(Leaf::Set { kind, .. }) => {
        let heap = match kind {
          SetKind::BTree => Heap::BTreeSet,
          SetKind::Hash => Heap::HashSet,
        };
        self.record_std_generic(heap, 1);
      }
      Lower::Leaf(Leaf::Generated { def, .. }) => {
        if self.seen.insert(ImplKey::Generated(*def)) {
          self.pending.push(PendingImpl::Generated(*def));
        }
      }
      Lower::Leaf(Leaf::ExternGeneric {
        def, key, arg_tys, ..
      }) => {
        if let Some((heap, arity)) = std_generic_for_key(key) {
          self.record_std_generic(heap, arity);
        } else if let Some(path) = self.reprs.generic_path(*def)
          && self.seen.insert(ImplKey::Generic(key.clone()))
        {
          self.pending.push(PendingImpl::ExternGeneric {
            key: key.clone(),
            path: path.clone(),
            arity: arg_tys.len(),
          });
        }
      }
      _ => {
        if !facts::is_option_type(inner_ty) {
          self.record_concrete(inner_ty);
        }
      }
    }
  }

  fn record_std_generic(&mut self, heap: Heap, arity: usize) {
    let key = std_generic_key(heap, arity);
    if self.seen.insert(ImplKey::Generic(key.clone())) {
      self
        .pending
        .push(PendingImpl::StdGeneric { key, heap, arity });
    }
  }

  fn record_concrete(&mut self, ty: &Type) {
    let outer = outer_canonical_path(ty);
    // CG3: a concrete type whose outer path + arity is a std generic (e.g. `Vec<u8>`) belongs to
    // that generic key (`::std::vec::Vec<A0>`).
    if let Some(ref outer_key) = outer
      && let Some((heap, arity)) = std_generic_for_key(outer_key)
    {
      self.record_std_generic(heap, arity);
      return;
    }
    let key = canonical(ty);
    if self.seen.insert(ImplKey::Concrete(key.clone())) {
      let spelled = base_spelling(&key, self.tree, ty);
      self.pending.push(PendingImpl::Concrete {
        outer_generic: outer,
        ty: spelled,
      });
    }
  }
}

/// Canonical `TypeKey` for one of the five base generic types (`Vec`, `BTreeMap`, `HashMap`,
/// `BTreeSet`, `HashSet`).
fn std_generic_key(heap: Heap, arity: usize) -> TypeKey {
  let path: Path = match heap {
    Heap::Vec => parse_quote!(::std::vec::Vec),
    Heap::BTreeMap => parse_quote!(::std::collections::BTreeMap),
    Heap::HashMap => parse_quote!(::std::collections::HashMap),
    Heap::BTreeSet => parse_quote!(::std::collections::BTreeSet),
    Heap::HashSet => parse_quote!(::std::collections::HashSet),
    _ => unreachable!("only the five collection/list types have std generic keys"),
  };
  canonical_path(&path, arity)
}

/// Matches a canonical generic path key against the five base generic types.
fn std_generic_for_key(key: &TypeKey) -> Option<(Heap, usize)> {
  for (heap, arity) in [
    (Heap::Vec, 1),
    (Heap::BTreeMap, 2),
    (Heap::HashMap, 2),
    (Heap::BTreeSet, 1),
    (Heap::HashSet, 1),
  ] {
    if *key == std_generic_key(heap, arity) {
      return Some((heap, arity));
    }
  }
  None
}

/// Returns the base's canonical spelling of a concrete key (design §5.4: `::core::primitive::u64`,
/// `::std::string::String`, `::packvec::Utf8Bytes`, …), falling back to `fallback`.
fn base_spelling(key: &TypeKey, tree: &Tree, fallback: &Type) -> Type {
  match key.as_str() {
    "core :: primitive :: bool" => parse_quote!(::core::primitive::bool),
    "core :: primitive :: char" => parse_quote!(::core::primitive::char),
    "core :: primitive :: f32" => parse_quote!(::core::primitive::f32),
    "core :: primitive :: f64" => parse_quote!(::core::primitive::f64),
    "core :: primitive :: i8" => parse_quote!(::core::primitive::i8),
    "core :: primitive :: i16" => parse_quote!(::core::primitive::i16),
    "core :: primitive :: i32" => parse_quote!(::core::primitive::i32),
    "core :: primitive :: i64" => parse_quote!(::core::primitive::i64),
    "core :: primitive :: i128" => parse_quote!(::core::primitive::i128),
    "core :: primitive :: isize" => parse_quote!(::core::primitive::isize),
    "core :: primitive :: u8" => parse_quote!(::core::primitive::u8),
    "core :: primitive :: u16" => parse_quote!(::core::primitive::u16),
    "core :: primitive :: u32" => parse_quote!(::core::primitive::u32),
    "core :: primitive :: u64" => parse_quote!(::core::primitive::u64),
    "core :: primitive :: u128" => parse_quote!(::core::primitive::u128),
    "core :: primitive :: usize" => parse_quote!(::core::primitive::usize),
    "core :: num :: NonZero < core :: primitive :: i8 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::i8>)
    }
    "core :: num :: NonZero < core :: primitive :: i16 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::i16>)
    }
    "core :: num :: NonZero < core :: primitive :: i32 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::i32>)
    }
    "core :: num :: NonZero < core :: primitive :: i64 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::i64>)
    }
    "core :: num :: NonZero < core :: primitive :: i128 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::i128>)
    }
    "core :: num :: NonZero < core :: primitive :: u8 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::u8>)
    }
    "core :: num :: NonZero < core :: primitive :: u16 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::u16>)
    }
    "core :: num :: NonZero < core :: primitive :: u32 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::u32>)
    }
    "core :: num :: NonZero < core :: primitive :: u64 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::u64>)
    }
    "core :: num :: NonZero < core :: primitive :: u128 >" => {
      parse_quote!(::core::num::NonZero<::core::primitive::u128>)
    }
    "alloc :: string :: String" => {
      if let Some(path) = tree.heap(Heap::String) {
        parse_quote!(#path)
      } else {
        parse_quote!(::std::string::String)
      }
    }
    "packvec :: Utf8Bytes" => parse_quote!(::packvec::Utf8Bytes),
    "packvec :: Bytes" => parse_quote!(::packvec::Bytes),
    _ => fallback.clone(),
  }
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
