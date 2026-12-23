//! The one speller of a type the base builds: a recipe says what a type is, and [`Render`] writes
//! it as one module of the output names it.

use std::rc::Rc;

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, Model, ModuleId};
use syn::{
  AngleBracketedGenericArguments, GenericArgument, Ident, Path, PathArguments, Type, TypePath,
  parse_quote,
};

use crate::{
  CodegenOptions,
  names::Names,
  rust_type::{FloatWidth, Leaf, Lower, MapKind, SetKind},
  tree::{Heap, Tree},
  types::route::{Route, Target},
};

/// Writes a recipe's Rust type as one module spells it. It is the only speller of a type the base
/// builds.
#[derive(Clone, Copy)]
pub(crate) struct Render<'a> {
  pub(crate) model: &'a Model,
  pub(crate) tree: &'a Tree,
  pub(crate) names: &'a Names,
  /// They say through which path the output reaches vitrina's `Presence`.
  pub(crate) options: &'a CodegenOptions,
  /// The module the type is written in; `None` for the tree's root.
  pub(crate) from: Option<ModuleId>,
  /// In a type parameter's default, the trait `T::NonNull` is qualified with there, since rustc
  /// refuses the short form (E0220).
  pub(crate) qualified: Option<&'a Path>,
}

impl Render<'_> {
  /// `recipe`'s type; `None` when a name or a path is missing, which the mapping reported.
  pub(crate) fn ty(&self, recipe: &Lower) -> Option<Type> {
    #[cfg(test)]
    crate::steps::tick();
    if let Some((path, args)) = self.applied(recipe) {
      let args = args
        .into_iter()
        .map(|arg| self.ty(arg))
        .collect::<Option<Vec<Type>>>()?;
      return Some(Type::Path(TypePath {
        attrs: Vec::new(),
        qself: None,
        path: apply(path, args),
      }));
    }
    let Lower::Leaf(leaf) = recipe else {
      return None;
    };
    Some(match leaf {
      Leaf::Bool => parse_quote!(::core::primitive::bool),
      Leaf::Char => parse_quote!(::core::primitive::char),
      Leaf::Float(FloatWidth::F32) => parse_quote!(::core::primitive::f32),
      Leaf::Float(FloatWidth::F64) => parse_quote!(::core::primitive::f64),
      Leaf::Int { signed, width } => {
        let int = int(*signed, *width);
        parse_quote!(::core::primitive::#int)
      }
      Leaf::NonZero { signed, width } => {
        let int = int(*signed, *width);
        parse_quote!(::core::num::NonZero<::core::primitive::#int>)
      }
      Leaf::String | Leaf::Id => parse_quote!(::packvec::Utf8Bytes),
      Leaf::Bytes => parse_quote!(::packvec::Bytes),
      Leaf::Param {
        def,
        index,
        non_null,
      } => {
        let ident = self.names.type_param(*def, *index)?;
        match (non_null, self.qualified) {
          (false, _) => parse_quote!(#ident),
          (true, None) => parse_quote!(#ident::NonNull),
          (true, Some(nullness)) => parse_quote!(<#ident as #nullness>::NonNull),
        }
      }
      Leaf::Routed(route) => match route.target() {
        Target::Type(ty) => ty.clone(),
        Target::Beside { .. } => Type::Path(TypePath {
          attrs: Vec::new(),
          qself: None,
          path: self.routed(route)?,
        }),
        Target::Path(_) => return None,
      },
      // A path and its arguments, one of whose names is missing.
      Leaf::Map { .. }
      | Leaf::Set { .. }
      | Leaf::Generated { .. }
      | Leaf::Interface { .. }
      | Leaf::ExternGeneric { .. } => {
        return None;
      }
    })
  }

  /// The path `recipe` applies to arguments, and the arguments; `None` for a recipe that is no
  /// path of the base's or a generic route's, and when the path is missing.
  pub(crate) fn applied<'l>(&self, recipe: &'l Lower) -> Option<(Path, Vec<&'l Lower>)> {
    let heap = |heap: Heap| self.tree.heap(heap);
    Some(match recipe {
      Lower::Option(inner) => (parse_quote!(::core::option::Option), vec![inner.as_ref()]),
      Lower::Presence(inner) => {
        let vitrina = self.options.vitrina();
        (parse_quote!(#vitrina::Presence), vec![inner.as_ref()])
      }
      Lower::Box(inner) => (heap(Heap::Box)?, vec![inner.as_ref()]),
      Lower::Vec(element) => (heap(Heap::Vec)?, vec![element.as_ref()]),
      Lower::Leaf(Leaf::Map { kind, key, value }) => (
        heap(match kind {
          MapKind::BTree => Heap::BTreeMap,
          MapKind::Hash => Heap::HashMap,
        })?,
        vec![key.as_ref(), value.as_ref()],
      ),
      Lower::Leaf(Leaf::Set { kind, member }) => (
        heap(match kind {
          SetKind::BTree => Heap::BTreeSet,
          SetKind::Hash => Heap::HashSet,
        })?,
        vec![member.as_ref()],
      ),
      Lower::Leaf(Leaf::Generated { def, args }) => (
        self.tree.path_to(self.model, self.from, *def)?,
        args.iter().map(Rc::as_ref).collect(),
      ),
      // The enum is not generic: it is of one instantiation.
      Lower::Leaf(Leaf::Interface { def, instance, .. }) => {
        (self.value(*def, (*instance)?)?, Vec::new())
      }
      Lower::Leaf(Leaf::ExternGeneric { route, args, .. }) => {
        (self.routed(route)?, args.iter().map(Rc::as_ref).collect())
      }
      Lower::Leaf(_) => return None,
    })
  }

  /// The path to the trait of the interface `def`, with `args` for its type parameters; `None` when a
  /// name or a path is missing.
  pub(crate) fn trait_(&self, def: DefId, args: &[Rc<Lower>]) -> Option<Path> {
    let path = self.tree.path_to(self.model, self.from, def)?;
    self.with_args(path, args)
  }

  /// `path`, a trait's, with `args` for its type parameters.
  pub(crate) fn with_args(&self, path: Path, args: &[Rc<Lower>]) -> Option<Path> {
    let args = args
      .iter()
      .map(|arg| self.ty(arg))
      .collect::<Option<Vec<Type>>>()?;
    Some(apply(path, args))
  }

  /// The path to the value enum of the instance `at` of the interface `def`, or `None` when it has none.
  pub(crate) fn value(&self, def: DefId, at: u32) -> Option<Path> {
    let elsewhere = self.tree.value_elsewhere(def).cloned();
    elsewhere.or_else(|| self.beside(def, self.names.value(def, at)?))
  }

  /// The path to the interface `def`'s extension trait, or `None` when it has none.
  pub(crate) fn ext(&self, def: DefId) -> Option<Path> {
    self.beside(def, self.names.ext(def)?)
  }

  /// The path to `name` in `def`'s module.
  fn beside(&self, def: DefId, name: &Ident) -> Option<Path> {
    let module = self.model.def(def).module();
    self
      .tree
      .path_in(self.model, self.from, module, name.clone())
  }

  /// The path `route` names, with no arguments; `None` for a whole type.
  pub(crate) fn routed(&self, route: &Route) -> Option<Path> {
    match route.target() {
      Target::Type(_) => None,
      Target::Path(path) => Some(path.clone()),
      Target::Beside { def, name, .. } => self.beside(*def, name),
    }
  }
}

/// The name of the integer primitive of `width` bits.
fn int(signed: bool, width: u32) -> Ident {
  let sign = if signed { "i" } else { "u" };
  Ident::new(&format!("{sign}{width}"), Span::call_site())
}

/// `path` with `args`, when there are any, on its last segment.
fn apply(mut path: Path, args: Vec<Type>) -> Path {
  if !args.is_empty()
    && let Some(last) = path.segments.last_mut()
  {
    last.arguments = PathArguments::AngleBracketed(AngleBracketedGenericArguments {
      colon2_token: None,
      lt_token: Default::default(),
      args: args.into_iter().map(GenericArgument::Type).collect(),
      gt_token: Default::default(),
    });
  }
  path
}

#[cfg(test)]
mod tests;
