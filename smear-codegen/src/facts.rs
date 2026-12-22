//! What the base knows about one Rust type, at whichever position it stands (design §3.4).
//!
//! Keys are compared in design §3.4's canonical form (CG3): leading `::` ignored, primitives under
//! `core::primitive::…`, and each standard name the base writes unified across its prelude, `std`,
//! `alloc` and `core` paths.

use std::collections::BTreeMap;

use proc_macro2::Span;
use quote::ToTokens;
use smear_compiler::graphqlx::{Collection, Cx, DefId, Diagnostic, Tier};
use syn::{
  Attribute, ExprPath, GenericArgument, Ident, Path, PathArguments, PathSegment, ReturnType, Type,
  TypePath, ext::IdentExt, parse::Parser, parse_quote,
};
use tokora::diagnostic::Location;
use vitrina_codegen::PinnedView;

use crate::{
  CodegenOptions, DiagnosticKind, Plan,
  base::RustAttrs,
  externs::{unsteady_expr, unsteady_type},
  held::Spelling,
  options::reparse,
  outline::{Outline, package_of},
  rust_type::{MapKind, SetKind},
  tree::{Heap, Tree, package_source},
  types::{
    Reader, Routes, compact,
    route::{spell_expr_path, spell_type},
  },
};

use self::ledger::{Arguments, Fact, Ledger, Origin, Stated, conflict, enter, held_conflict};

mod ledger;

/// What the base knows about one Rust type, recorded for the type and never for a scalar
/// (design §3.4): its view, whether it is `Copy` and implements `Default`, its literal
/// constructor, its collection shape, and the extra attributes of a field of it.
///
/// A fact follows its Rust type to every position, a route's included, whatever the position's
/// schema type is. [`GenCx::type_info`](crate::GenCx::type_info) answers the facts recorded for a
/// type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypeInfo {
  view: Option<PinnedView>,
  view_const: bool,
  /// Whether the type derefs to what its recorded view borrows.
  view_derefs: bool,
  copy: bool,
  default: bool,
  literal: Option<ExprPath>,
  literal_const: bool,
  collection: Option<Collection>,
  field_attrs: Vec<Attribute>,
  /// The first name the base knows, in what is recorded of the type, that the tree's tier has no
  /// path for.
  missing: Option<Heap>,
}

impl Default for TypeInfo {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl TypeInfo {
  /// A type that views as `&T`, and is neither `Copy` nor `Default`.
  pub const fn new() -> Self {
    Self {
      view: None,
      view_const: false,
      view_derefs: false,
      copy: false,
      default: false,
      literal: None,
      literal_const: false,
      collection: None,
      field_attrs: Vec::new(),
      missing: None,
    }
  }

  /// The same facts, of a type that is `Copy` or not.
  #[must_use]
  pub const fn with_copy(mut self, copy: bool) -> Self {
    self.copy = copy;
    self
  }

  /// The same facts, of a type that implements `Default` or not.
  #[must_use]
  pub const fn with_default(mut self, default: bool) -> Self {
    self.default = default;
    self
  }

  /// The same facts, of a type that views as `view` says, whose function is a `const fn` when
  /// `is_const` is.
  #[must_use]
  pub fn with_view(mut self, view: PinnedView, is_const: bool) -> Self {
    self.view = Some(view);
    self.view_const = is_const;
    self
  }

  /// The type's recorded view, the view type with the function that makes it from the type, or
  /// `None` when it views as `&T`.
  #[inline]
  pub const fn view(&self) -> Option<&PinnedView> {
    self.view.as_ref()
  }

  /// Whether the recorded view's function is a `const fn`.
  #[inline]
  pub(crate) const fn is_view_const(&self) -> bool {
    self.view_const
  }

  /// Whether the type derefs to what its recorded view borrows, as a `String` does to the `str` of
  /// its `&str`: a view through a reference to it is then its `Deref`'s.
  #[inline]
  pub(crate) const fn view_derefs(&self) -> bool {
    self.view_derefs
  }

  /// Whether the type is recorded `Copy`.
  #[inline]
  pub const fn is_copy(&self) -> bool {
    self.copy
  }

  /// Whether the type is recorded to implement `Default`.
  #[inline]
  pub const fn is_default(&self) -> bool {
    self.default
  }

  /// The type's literal constructor: a path to `fn(&str) -> T`, which lowers a custom scalar's
  /// literal kept as written (design §8.2).
  #[inline]
  pub const fn literal(&self) -> Option<&ExprPath> {
    self.literal.as_ref()
  }

  /// Whether the literal constructor is a `const fn`.
  #[inline]
  pub const fn is_literal_const(&self) -> bool {
    self.literal_const
  }

  /// The collection the type is, when it implements vitrina's `Mapping` or `Set`, which makes a
  /// non-null field of it `map`- or `set`-shaped (design §7.2).
  #[inline]
  pub const fn collection(&self) -> Option<Collection> {
    self.collection
  }

  /// The extra attributes of a field of the type.
  #[inline]
  pub const fn field_attrs(&self) -> &[Attribute] {
    self.field_attrs.as_slice()
  }

  /// The first name that what is recorded of the type holds and the tree's tier has no path for: a
  /// position of the type is unsupported.
  #[inline]
  pub(crate) const fn missing(&self) -> Option<Heap> {
    self.missing
  }

  /// A `Copy` type with the given `Default` fact and no pinned view.
  fn copy_type(default: bool) -> Self {
    Self::new().with_copy(true).with_default(default)
  }
}

/// Design §3.4's canonical form of a Rust type or generic type path, printed by `quote`.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct TypeKey(String);

impl TypeKey {
  /// The normalized spelling of the key.
  #[inline]
  pub(crate) fn as_str(&self) -> &str {
    &self.0
  }
}

/// Returns the canonical key of `ty` (design §3.4, CG3).
pub(crate) fn canonical(ty: &Type) -> TypeKey {
  let normalized = normalize_type(ty);
  TypeKey(normalized.into_token_stream().to_string())
}

/// Returns the canonical key of a generic path with `args` type arguments (design §3.4, CG3, CG11).
pub(crate) fn canonical_path(path: &Path, args: usize) -> TypeKey {
  let stem = normalize_bare_path(path);
  let printed = stem.into_token_stream().to_string();
  TypeKey(format!("{printed}#{args}"))
}

/// Returns the canonical generic-path key of `ty` when `ty` is a `Type::Path` with no `qself` and
/// at least one angle-bracketed type argument on its last segment.
pub(crate) fn outer_canonical_path(ty: &Type) -> Option<TypeKey> {
  let inner = unwrap_parens(ty);
  let Type::Path(tp) = inner else {
    return None;
  };
  if tp.qself.is_some() {
    return None;
  }
  let last = tp.path.segments.last()?;
  let PathArguments::AngleBracketed(bracketed) = &last.arguments else {
    return None;
  };
  let count = bracketed
    .args
    .iter()
    .filter(|arg| matches!(arg, GenericArgument::Type(_)))
    .count();
  if count == 0 {
    return None;
  }
  Some(canonical_path(&tp.path, count))
}

/// Whether `ty`'s outermost path canonicalizes to `core::option::Option` (CG7).
pub(crate) fn is_option_type(ty: &Type) -> bool {
  let inner = unwrap_parens(ty);
  let Type::Path(tp) = inner else {
    return false;
  };
  tp.qself.is_none() && is_option_path(&tp.path)
}

/// Whether `path` canonicalizes to `core::option::Option` (CG7).
pub(crate) fn is_option_path(path: &Path) -> bool {
  let names = unraw_segments(path);
  let refs: Vec<&str> = names.iter().map(String::as_str).collect();
  canonical_stem(&refs) == Some(&["core", "option", "Option"][..])
}

/// If `ty` is an outer `Option<Inner>` (in any canonical spelling), returns `Some(&Inner)`.
pub(crate) fn unwrap_option_type(ty: &Type) -> Option<&Type> {
  let Type::Path(tp) = unwrap_parens(ty) else {
    return None;
  };
  if tp.qself.is_some() || !is_option_path(&tp.path) {
    return None;
  }
  let last = tp.path.segments.last()?;
  let PathArguments::AngleBracketed(bracketed) = &last.arguments else {
    return None;
  };
  bracketed.args.iter().find_map(|arg| match arg {
    GenericArgument::Type(inner) => Some(inner),
    _ => None,
  })
}

/// Returns the standard map kind (`BTree` or `Hash`) when `key` is the canonical generic key of
/// `BTreeMap<K, V>` or `HashMap<K, V>`.
pub(crate) fn std_map_kind(key: &TypeKey) -> Option<MapKind> {
  match key.as_str() {
    "alloc :: collections :: BTreeMap#2" => Some(MapKind::BTree),
    "std :: collections :: HashMap#2" => Some(MapKind::Hash),
    _ => None,
  }
}

/// Returns the standard set kind (`BTree` or `Hash`) when `key` is the canonical generic key of
/// `BTreeSet<T>` or `HashSet<T>`.
pub(crate) fn std_set_kind(key: &TypeKey) -> Option<SetKind> {
  match key.as_str() {
    "alloc :: collections :: BTreeSet#1" => Some(SetKind::BTree),
    "std :: collections :: HashSet#1" => Some(SetKind::Hash),
    _ => None,
  }
}

/// Whether `key` is the canonical generic key of one of the four standard map/set collections.
pub(crate) fn is_std_map_or_set_key(key: &TypeKey) -> bool {
  std_map_kind(key).is_some() || std_set_kind(key).is_some()
}

/// Whether `key` is a canonical generic path key whose stem is one of the four standard map/set
/// collections at any type-argument arity (including custom-hasher `HashMap<K, V, S>` /
/// `HashSet<T, S>`).
pub(crate) fn is_std_map_or_set_stem(key: &TypeKey) -> bool {
  key.as_str().split_once('#').is_some_and(|(stem, _)| {
    matches!(
      stem,
      "alloc :: collections :: BTreeMap"
        | "alloc :: collections :: BTreeSet"
        | "std :: collections :: HashMap"
        | "std :: collections :: HashSet"
    )
  })
}

/// Whether `path`'s type is `Vec` or one of the four standard map/set collections, whose identity
/// impl may be generic whatever its arguments: none bounds its parameters.
pub(crate) fn is_std_container(path: &Path) -> bool {
  let key = canonical_path(path, 0);
  key.as_str() == "alloc :: vec :: Vec#0" || is_std_map_or_set_stem(&key)
}

/// Whether `key` is a known heap-indirected or collection generic (`Vec`, `Box`, standard map/set,
/// or a collection recorded in `facts`) whose arguments are not held inline by value.
pub(crate) fn is_heap_or_collection_key(key: &TypeKey, facts: &Facts) -> bool {
  matches!(
    key.as_str(),
    "alloc :: vec :: Vec#1" | "alloc :: boxed :: Box#1"
  ) || is_std_map_or_set_key(key)
    || facts.get(key).and_then(TypeInfo::collection).is_some()
}

/// Whether `path` names `packvec::Utf8Bytes` or `packvec::Bytes` with no generic arguments.
fn path_is_packvec(path: &Path) -> bool {
  if path.segments.len() != 2 {
    return false;
  }
  let first = &path.segments[0];
  let second = &path.segments[1];
  first.arguments.is_none()
    && second.arguments.is_none()
    && first.ident.unraw() == "packvec"
    && matches!(
      second.ident.unraw().to_string().as_str(),
      "Utf8Bytes" | "Bytes"
    )
}

/// Iteratively checks whether `ty` mentions `packvec::Utf8Bytes` or `packvec::Bytes` anywhere
/// inside it.
pub(crate) fn type_mentions_packvec(ty: &Type) -> bool {
  let mut stack = vec![ty];
  while let Some(cur) = stack.pop() {
    match unwrap_parens(cur) {
      Type::Reference(r) => stack.push(&r.elem),
      Type::Slice(s) => stack.push(&s.elem),
      Type::Array(a) => stack.push(&a.elem),
      Type::Ptr(p) => stack.push(&p.elem),
      Type::Tuple(t) => stack.extend(t.elems.iter()),
      Type::Path(tp) => {
        if tp.qself.is_none() && path_is_packvec(&tp.path) {
          return true;
        }
        if let Some(qself) = &tp.qself {
          stack.push(&qself.ty);
        }
        for seg in &tp.path.segments {
          push_segment_types(&seg.arguments, &mut stack);
        }
      }
      _ => {}
    }
  }
  false
}

/// If `ty` is a standard map or set (`BTreeMap`, `HashMap`, `BTreeSet`, `HashSet`) with angle-
/// bracketed type arguments, returns its key/member type argument.
pub(crate) fn std_collection_key_type(ty: &Type) -> Option<&Type> {
  let Type::Path(tp) = unwrap_parens(ty) else {
    return None;
  };
  if tp.qself.is_some() {
    return None;
  }
  let no_intermediate_args = tp
    .path
    .segments
    .iter()
    .take(tp.path.segments.len().saturating_sub(1))
    .all(|seg| seg.arguments.is_none());
  if !no_intermediate_args {
    return None;
  }
  let names = unraw_segments(&tp.path);
  let refs: Vec<&str> = names.iter().map(String::as_str).collect();
  let min_args = match canonical_stem(&refs)? {
    ["alloc", "collections", "BTreeMap"] | ["std", "collections", "HashMap"] => 2,
    ["alloc", "collections", "BTreeSet"] | ["std", "collections", "HashSet"] => 1,
    _ => return None,
  };
  let last = tp.path.segments.last()?;
  let PathArguments::AngleBracketed(bracketed) = &last.arguments else {
    return None;
  };
  let mut first_ty = None;
  let mut count = 0usize;
  for arg in &bracketed.args {
    if let GenericArgument::Type(arg_ty) = arg {
      if first_ty.is_none() {
        first_ty = Some(arg_ty);
      }
      count += 1;
    }
  }
  if count >= min_args { first_ty } else { None }
}

/// Iteratively checks whether `ty` contains any standard map or set keyed by a packvec byte/UTF-8
/// type (for whole-position `@repr` and opaque `RustType` routes).
pub(crate) fn type_has_packvec_key(ty: &Type) -> bool {
  let mut stack = vec![ty];
  while let Some(cur) = stack.pop() {
    let cur = unwrap_parens(cur);
    if std_collection_key_type(cur).is_some_and(type_mentions_packvec) {
      return true;
    }
    match cur {
      Type::Reference(r) => stack.push(&r.elem),
      Type::Slice(s) => stack.push(&s.elem),
      Type::Array(a) => stack.push(&a.elem),
      Type::Ptr(p) => stack.push(&p.elem),
      Type::Tuple(t) => stack.extend(t.elems.iter()),
      Type::Path(tp) => {
        if let Some(qself) = &tp.qself {
          stack.push(&qself.ty);
        }
        for seg in &tp.path.segments {
          push_segment_types(&seg.arguments, &mut stack);
        }
      }
      _ => {}
    }
  }
  false
}

/// Pushes every nested `syn::Type` inside `arguments` onto `stack`.
fn push_segment_types<'a>(arguments: &'a PathArguments, stack: &mut Vec<&'a Type>) {
  match arguments {
    PathArguments::None => {}
    PathArguments::AngleBracketed(bracketed) => {
      for arg in &bracketed.args {
        match arg {
          GenericArgument::Type(t) => stack.push(t),
          GenericArgument::AssocType(assoc) => stack.push(&assoc.ty),
          _ => {}
        }
      }
    }
    PathArguments::Parenthesized(paren) => {
      for input in &paren.inputs {
        stack.push(&input.ty);
      }
      if let ReturnType::Type(_, ret) = &paren.output {
        stack.push(ret);
      }
    }
  }
}

/// Unwraps `Type::Group` and `Type::Paren` around `ty`.
pub(crate) fn unwrap_parens(mut ty: &Type) -> &Type {
  loop {
    match ty {
      Type::Group(group) => ty = &group.elem,
      Type::Paren(paren) => ty = &paren.elem,
      other => return other,
    }
  }
}

/// Normalizes `ty` recursively into §3.4's canonical form, visiting each AST node once.
fn normalize_type(ty: &Type) -> Type {
  #[cfg(test)]
  crate::steps::tick();

  match unwrap_parens(ty) {
    Type::Path(tp) => {
      let qself = tp.qself.as_ref().map(|qself| {
        let mut q = qself.clone();
        q.ty = Box::new(normalize_type(&q.ty));
        q
      });
      let path = if qself.is_none() {
        normalize_path(&tp.path)
      } else {
        normalize_path_raw(&tp.path)
      };
      Type::Path(TypePath {
        attrs: Vec::new(),
        qself,
        path,
      })
    }
    Type::Reference(r) => {
      let mut out = r.clone();
      out.attrs.clear();
      out.elem = Box::new(normalize_type(&r.elem));
      Type::Reference(out)
    }
    Type::Slice(s) => {
      let mut out = s.clone();
      out.attrs.clear();
      out.elem = Box::new(normalize_type(&s.elem));
      Type::Slice(out)
    }
    Type::Array(a) => {
      let mut out = a.clone();
      out.attrs.clear();
      out.elem = Box::new(normalize_type(&a.elem));
      Type::Array(out)
    }
    Type::Tuple(t) => {
      let mut out = t.clone();
      out.attrs.clear();
      for elem in &mut out.elems {
        *elem = normalize_type(elem);
      }
      Type::Tuple(out)
    }
    Type::Ptr(p) => {
      let mut out = p.clone();
      out.attrs.clear();
      out.elem = Box::new(normalize_type(&p.elem));
      Type::Ptr(out)
    }
    Type::FnPtr(f) => {
      let mut out = f.clone();
      out.attrs.clear();
      for input in &mut out.inputs {
        input.ty = normalize_type(&input.ty);
      }
      if let ReturnType::Type(_, ret) = &mut out.output {
        **ret = normalize_type(ret);
      }
      Type::FnPtr(out)
    }
    other => other.clone(),
  }
}

/// Normalizes a path whose leading `::` is stripped and whose known prelude/std/alloc/core stems
/// are canonicalized, keeping and recursively normalizing all generic arguments once.
fn normalize_path(path: &Path) -> Path {
  let names = unraw_segments(path);
  let refs: Vec<&str> = names.iter().map(String::as_str).collect();
  let no_intermediate_args = path
    .segments
    .iter()
    .take(path.segments.len().saturating_sub(1))
    .all(|seg| seg.arguments.is_none());

  if no_intermediate_args && let Some(stem) = canonical_stem(&refs) {
    let last_args = path
      .segments
      .last()
      .map(|seg| normalize_arguments(&seg.arguments))
      .unwrap_or(PathArguments::None);
    return build_path(stem, last_args);
  }
  let last_is_none = path
    .segments
    .last()
    .is_none_or(|seg| seg.arguments.is_none());
  if no_intermediate_args
    && last_is_none
    && let Some(prim) = canonical_primitive(&refs)
  {
    return build_path(&["core", "primitive", prim], PathArguments::None);
  }
  normalize_path_raw(path)
}

/// A type the base knows, in any of its spellings, by the path that names it from anywhere.
pub(crate) enum Known {
  /// `core`'s, which every tier has, by its absolute path with no arguments.
  Core(Path),
  /// A heap type, whose path the tree's tier decides.
  Heap(Heap),
}

/// The type the base knows that `path` names, whatever its last segment's arguments; `None` for any
/// other path, and for one with arguments on an earlier segment.
pub(crate) fn known(path: &Path) -> Option<Known> {
  let last = path.segments.len().checked_sub(1)?;
  if !path
    .segments
    .iter()
    .take(last)
    .all(|seg| seg.arguments.is_none())
  {
    return None;
  }
  let names = unraw_segments(path);
  let refs: Vec<&str> = names.iter().map(String::as_str).collect();
  let core = |segments: &[&str]| {
    let mut path = build_path(segments, PathArguments::None);
    path.leading_colon = Some(Default::default());
    Known::Core(path)
  };
  if let Some(stem) = canonical_stem(&refs) {
    return Some(match stem {
      ["alloc", "vec", "Vec"] => Known::Heap(Heap::Vec),
      ["alloc", "string", "String"] => Known::Heap(Heap::String),
      ["alloc", "boxed", "Box"] => Known::Heap(Heap::Box),
      ["alloc", "collections", "BTreeMap"] => Known::Heap(Heap::BTreeMap),
      ["alloc", "collections", "BTreeSet"] => Known::Heap(Heap::BTreeSet),
      ["std", "collections", "HashMap"] => Known::Heap(Heap::HashMap),
      ["std", "collections", "HashSet"] => Known::Heap(Heap::HashSet),
      _ => core(stem),
    });
  }
  if !path.segments[last].arguments.is_none() {
    return None;
  }
  canonical_primitive(&refs).map(|prim| core(&["core", "primitive", prim]))
}

/// Normalizes `path` as a bare path stem (stripping leading `::` and all generic arguments).
fn normalize_bare_path(path: &Path) -> Path {
  let names = unraw_segments(path);
  let refs: Vec<&str> = names.iter().map(String::as_str).collect();
  if let Some(stem) = canonical_stem(&refs) {
    return build_path(stem, PathArguments::None);
  }
  if let Some(prim) = canonical_primitive(&refs) {
    return build_path(&["core", "primitive", prim], PathArguments::None);
  }
  Path {
    leading_colon: None,
    segments: path
      .segments
      .iter()
      .map(|seg| PathSegment {
        ident: seg.ident.clone(),
        arguments: PathArguments::None,
      })
      .collect(),
  }
}

/// Strips leading `::` and normalizes generic arguments on each segment without renaming the path.
fn normalize_path_raw(path: &Path) -> Path {
  Path {
    leading_colon: None,
    segments: path
      .segments
      .iter()
      .map(|seg| PathSegment {
        ident: seg.ident.clone(),
        arguments: normalize_arguments(&seg.arguments),
      })
      .collect(),
  }
}

/// Normalizes the generic arguments of one path segment.
fn normalize_arguments(arguments: &PathArguments) -> PathArguments {
  match arguments {
    PathArguments::None => PathArguments::None,
    PathArguments::AngleBracketed(bracketed) => {
      let mut out = bracketed.clone();
      out.colon2_token = None;
      for arg in &mut out.args {
        match arg {
          GenericArgument::Type(ty) => *ty = normalize_type(ty),
          GenericArgument::AssocType(assoc) => assoc.ty = normalize_type(&assoc.ty),
          _ => {}
        }
      }
      PathArguments::AngleBracketed(out)
    }
    PathArguments::Parenthesized(paren) => {
      let mut out = paren.clone();
      for input in &mut out.inputs {
        input.ty = normalize_type(&input.ty);
      }
      if let ReturnType::Type(_, ret) = &mut out.output {
        **ret = normalize_type(ret);
      }
      PathArguments::Parenthesized(out)
    }
  }
}

/// Unraw segment spellings of `path`.
fn unraw_segments(path: &Path) -> Vec<String> {
  path
    .segments
    .iter()
    .map(|seg| seg.ident.unraw().to_string())
    .collect()
}

/// Builds a relative `Path` from `segments`, attaching `last_args` to the last segment.
fn build_path(segments: &[&str], last_args: PathArguments) -> Path {
  let count = segments.len();
  Path {
    leading_colon: None,
    segments: segments
      .iter()
      .enumerate()
      .map(|(index, &name)| PathSegment {
        ident: Ident::new(name, Span::call_site()),
        arguments: if index + 1 == count {
          last_args.clone()
        } else {
          PathArguments::None
        },
      })
      .collect(),
  }
}

/// Canonicalizes a Rust primitive written bare, under `core::primitive`, or under `std::primitive`.
fn canonical_primitive<'a>(segments: &[&'a str]) -> Option<&'a str> {
  let name = match segments {
    [prim] => *prim,
    ["core" | "std", "primitive", prim] => *prim,
    _ => return None,
  };
  if is_primitive(name) { Some(name) } else { None }
}

/// Whether `name` is a Rust primitive type name.
fn is_primitive(name: &str) -> bool {
  matches!(
    name,
    "bool"
      | "char"
      | "str"
      | "i8"
      | "i16"
      | "i32"
      | "i64"
      | "i128"
      | "isize"
      | "u8"
      | "u16"
      | "u32"
      | "u64"
      | "u128"
      | "usize"
      | "f32"
      | "f64"
  )
}

/// Canonicalizes each standard library path design §3.4 joins across prelude, `std`, `alloc` and
/// `core`.
fn canonical_stem(segments: &[&str]) -> Option<&'static [&'static str]> {
  Some(match segments {
    ["Vec"] | ["std" | "alloc", "vec", "Vec"] => &["alloc", "vec", "Vec"],
    ["String"] | ["std" | "alloc", "string", "String"] => &["alloc", "string", "String"],
    ["Box"] | ["std" | "alloc", "boxed", "Box"] => &["alloc", "boxed", "Box"],
    ["Option"] | ["core" | "std", "option", "Option"] => &["core", "option", "Option"],
    ["HashMap"]
    | ["std", "collections", "HashMap"]
    | ["std", "collections", "hash_map", "HashMap"] => &["std", "collections", "HashMap"],
    ["HashSet"]
    | ["std", "collections", "HashSet"]
    | ["std", "collections", "hash_set", "HashSet"] => &["std", "collections", "HashSet"],
    ["BTreeMap"]
    | ["std" | "alloc", "collections", "BTreeMap"]
    | ["std" | "alloc", "collections", "btree_map", "BTreeMap"] => {
      &["alloc", "collections", "BTreeMap"]
    }
    ["BTreeSet"]
    | ["std" | "alloc", "collections", "BTreeSet"]
    | ["std" | "alloc", "collections", "btree_set", "BTreeSet"] => {
      &["alloc", "collections", "BTreeSet"]
    }
    ["NonZero"] | ["core" | "std", "num", "NonZero"] => &["core", "num", "NonZero"],
    _ => return None,
  })
}

/// The table of facts recorded about Rust types, keyed by canonical [`TypeKey`].
pub(crate) struct Facts {
  entries: BTreeMap<TypeKey, TypeInfo>,
}

impl Facts {
  /// Stage 2: design §5.2's built-in table and its std alternatives (`String`, `Vec<u8>`), with
  /// paths spelled for `tier`.
  #[inline(never)]
  pub(crate) fn builtin(tier: Tier) -> Self {
    let mut entries = BTreeMap::new();
    insert_primitives(&mut entries);
    insert_non_zero(&mut entries);
    insert_packvec_utf8(&mut entries);
    insert_packvec_bytes(&mut entries);
    insert_builtin_collections(&mut entries);
    if let Some(string_path) = crate::tree::heap_path(tier, Heap::String) {
      insert_std_string(&mut entries, string_path);
    }
    if let Some(vec_path) = crate::tree::heap_path(tier, Heap::Vec) {
      insert_std_vec_u8(&mut entries, vec_path);
    }
    Self { entries }
  }

  /// Every fact recorded about a Rust type: the base's table of built-ins, then what a run's plan
  /// says of a type it holds, then each scalar's `@rust`, then the Rust API's. The only place a
  /// record is written.
  ///
  /// A record is of one Rust type, or of one generic path with its count of arguments, and the two
  /// never conflict. Two statements of one of them are compared as their sources are:
  ///
  /// - **The plan with the plan, and with the base:** as whole records, by `==`. A plan's
  ///   [`TypeInfo`] says everything of its type, so one that says nothing differs from one that says
  ///   `Copy`.
  /// - **Every other pair**, the schema with the schema, the base, the plan or the Rust API, and the
  ///   Rust API with itself, the base or the plan: fact by fact. A fact that only one states joins
  ///   the record, two that agree are one, and two that differ are `smear::codegen::fact-conflict`.
  ///   Types are compared by [`canonical`] and functions by [`canonical_expr_path`]. Of the plan's
  ///   record, what states a fact is its view or its `Copy`, and `Default` when it has it.
  ///
  /// A conflict stands at the schema's argument when one of the two is the schema's, at the later
  /// of two; at the definition the plan holds, between the plan and the plan or the base; and
  /// otherwise at the root package's source.
  #[inline(never)]
  pub(crate) fn build(
    cx: &mut Cx<'_>,
    tree: &Tree,
    outline: &Outline,
    routes: &Routes,
    plan: Option<&Plan<'_>>,
    attrs: &RustAttrs,
    options: &CodegenOptions,
  ) -> Self {
    let mut facts = Self::builtin(tree.tier());
    let mut ledger = Ledger::new();
    for (key, info) in &facts.entries {
      enter(&mut ledger, key, info, Origin::Base);
    }
    facts.add_held(cx, routes, plan, &mut ledger);
    facts.add_scalars(cx, tree, outline, routes, attrs, &mut ledger);
    facts.add_api(cx, tree, options, &mut ledger);
    facts
  }

  /// Records what `plan` says of each type it holds a definition as.
  fn add_held(
    &mut self,
    cx: &mut Cx<'_>,
    routes: &Routes,
    plan: Option<&Plan<'_>>,
    ledger: &mut Ledger<'_>,
  ) {
    let model = cx.model();
    // The first definition that is held as each type the plan says something of.
    let mut told: BTreeMap<TypeKey, (DefId, &TypeInfo)> = BTreeMap::new();
    for (&id, held) in plan.into_iter().flat_map(Plan::held) {
      let (Some(info), Some(route), Spelling::Type(spelled)) =
        (held.info(), routes.held(id), held.spelling())
      else {
        continue;
      };
      let Some(key) = route.fact_key() else {
        continue;
      };
      let def = model.def(id);
      let text = compact(&spelled.to_token_stream().to_string());
      if let Some(&(earlier, known)) = told.get(key) {
        if known != info {
          cx.report(held_conflict(def, Some(model.def(earlier)), &text));
        }
      } else if route.info(self).is_some_and(|known| known != info) {
        cx.report(held_conflict(def, None, &text));
      } else {
        told.insert(key.clone(), (id, info));
      }
    }
    for (key, (_, info)) in told {
      // One the base records already is equal to the base's.
      if let std::collections::btree_map::Entry::Vacant(entry) = self.entries.entry(key) {
        enter(ledger, entry.key(), info, Origin::Plan);
        entry.insert(info.clone());
      }
    }
  }

  /// Records what each scalar's `@rust` says of the Rust type of its own `@extern`.
  fn add_scalars<'m>(
    &mut self,
    cx: &mut Cx<'m>,
    tree: &Tree,
    outline: &Outline,
    routes: &Routes,
    attrs: &RustAttrs,
    ledger: &mut Ledger<'m>,
  ) {
    let model = cx.model();
    // A scalar's own `@extern`: neither the schema's `@repr(for:)` nor the type the plan holds is
    // one that `@rust` speaks of.
    let own = routes.seen_by(Reader::Shipped);
    for (id, said) in attrs.scalars() {
      let Some(route) = own.valid(id) else {
        continue;
      };
      let Some(key) = route.fact_key() else {
        continue;
      };
      let def = model.def(id);
      let ty = def
        .externs()
        .find(|found| found.lang() == "rust")
        .map_or_else(String::new, |found| found.r#type().to_owned());
      let package = package_of(model, def);
      let stated = outline
        .stated(package)
        .map(|path| (path, model.package(package).name()));
      let origin = Origin::Schema(def.name());

      if let (Some((view, view_at)), Some((via, via_at))) = (&said.view, &said.via) {
        if def.type_params().next().is_some() {
          cx.report(refused(
            DiagnosticKind::Unsupported,
            *view_at,
            String::from(
              "a view of a generic scalar is not read by this release, so a field of it is lent by \
               reference",
            ),
          ));
        } else {
          if let Some((path, package)) = stated {
            for report in [
              unsteady_type(def, package, path, view, *view_at),
              unsteady_expr(def, package, path, via, *via_at),
            ]
            .into_iter()
            .flatten()
            {
              cx.report(report);
            }
          }
          let view = spell_type(view.clone(), &[], tree);
          let via = spell_expr_path(via.clone(), &[], tree);
          self.lack(key, view.missing.or(via.missing));
          let at = Arguments {
            main: *view_at,
            function: *via_at,
            constness: said.via_const.unwrap_or(*via_at),
          };
          let fact = Fact::View(
            PinnedView::new(view.what, via.what),
            said.via_const.is_some(),
          );
          let stated = Stated::schema(fact, origin, at);
          self.state(cx, ledger, key, &ty, stated, *view_at);
        }
      }

      if let Some(at) = said.copy {
        let stated = Stated::schema(Fact::Copy, origin, Arguments::one(at));
        self.state(cx, ledger, key, &ty, stated, at);
      }

      if let Some((literal, at)) = &said.literal {
        if let Some((path, package)) = stated
          && let Some(report) = unsteady_expr(def, package, path, literal, *at)
        {
          cx.report(report);
        }
        let scope: Vec<String> = def
          .type_params()
          .map(|param| param.name().to_owned())
          .collect();
        let literal = spell_expr_path(literal.clone(), &scope, tree);
        if literal.open {
          cx.report(refused(
            DiagnosticKind::InvalidRustType,
            *at,
            format!(
              "write the path without `{}`, which rustc infers",
              scope.join("`, `")
            ),
          ));
        } else {
          self.lack(key, literal.missing);
          let arguments = Arguments {
            main: *at,
            function: *at,
            constness: said.literal_const.unwrap_or(*at),
          };
          let fact = Fact::Literal(literal.what, said.literal_const.is_some());
          let stated = Stated::schema(fact, origin, arguments);
          self.state(cx, ledger, key, &ty, stated, *at);
        }
      }

      if let Some(at) = said.collection
        && let Some(collection) = def.collection()
      {
        let stated = Stated::schema(Fact::Collection(collection), origin, Arguments::one(at));
        self.state(cx, ledger, key, &ty, stated, at);
      }
    }
  }

  /// Records what the options' [`TypeFacts`](crate::TypeFacts) say.
  fn add_api(
    &mut self,
    cx: &mut Cx<'_>,
    tree: &Tree,
    options: &CodegenOptions,
    ledger: &mut Ledger<'_>,
  ) {
    let model = cx.model();
    let at = package_source(model, model.root_package());
    for said in options.type_facts() {
      let key = match said.args {
        None => canonical(&reparse::<Type>(&said.ty)),
        Some(args) => canonical_path(&reparse::<Path>(&said.ty), args),
      };
      let mut facts = Vec::new();
      if let Some((view, via, is_const)) = &said.view {
        let view = spell_type(reparse(view), &[], tree);
        let via = spell_expr_path(reparse(via), &[], tree);
        self.lack(&key, view.missing.or(via.missing));
        facts.push(Fact::View(PinnedView::new(view.what, via.what), *is_const));
      }
      if said.copy {
        facts.push(Fact::Copy);
      }
      if let Some((literal, is_const)) = &said.literal {
        let literal = spell_expr_path(reparse(literal), &[], tree);
        self.lack(&key, literal.missing);
        facts.push(Fact::Literal(literal.what, *is_const));
      }
      if let Some(collection) = said.collection {
        facts.push(Fact::Collection(collection));
      }
      if said.default {
        facts.push(Fact::Default(true));
      }
      for fact in facts {
        let stated = Stated {
          fact,
          origin: Origin::Api,
          at: None,
        };
        self.state(cx, ledger, &key, &said.ty, stated, at);
      }
      for text in &said.field_attrs {
        // The setter parsed it.
        let parsed = Attribute::parse_outer.parse_str(text).unwrap_or_default();
        let info = self.entries.entry(key.clone()).or_default();
        for attr in parsed {
          if !info.field_attrs.contains(&attr) {
            info.field_attrs.push(attr);
          }
        }
      }
    }
  }

  /// Records that what is recorded of `key` names `missing`, which the tree's tier has no path for.
  fn lack(&mut self, key: &TypeKey, missing: Option<Heap>) {
    if missing.is_some() {
      let info = self.entries.entry(key.clone()).or_default();
      info.missing = info.missing.or(missing);
    }
  }

  /// Adds `new`, a fact of the type `key`, which is written `ty`: recorded when nothing states it,
  /// passed over when it is stated alike, and a `fact-conflict` when it is stated otherwise, at
  /// `package` when neither is the schema's.
  fn state<'m>(
    &mut self,
    cx: &mut Cx<'_>,
    ledger: &mut Ledger<'m>,
    key: &TypeKey,
    ty: &str,
    new: Stated<'m>,
    package: Location,
  ) {
    let slot = (key.clone(), new.fact.slot());
    match ledger.get(&slot) {
      Some(old) if old.fact.same(&new.fact) => {}
      Some(old) => cx.report(conflict(ty, old, &new, package)),
      None => {
        new
          .fact
          .record(self.entries.entry(key.clone()).or_default());
        ledger.insert(slot, new);
      }
    }
  }

  /// Looks up a fact directly by canonical [`TypeKey`].
  pub(crate) fn get(&self, key: &TypeKey) -> Option<&TypeInfo> {
    self.entries.get(key)
  }

  /// Looks up what is recorded about `ty`: first by its exact canonical key, then by its outer
  /// generic path and type-argument count (design §3.4, CG11).
  pub(crate) fn get_type(&self, ty: &Type) -> Option<&TypeInfo> {
    if let Some(info) = self.entries.get(&canonical(ty)) {
      return Some(info);
    }
    outer_canonical_path(ty).and_then(|key| self.entries.get(&key))
  }
}

/// A report of `kind` at `at`.
fn refused(kind: DiagnosticKind, at: Location, message: String) -> Diagnostic {
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message)
    .build()
}

/// The form two spellings of one function are equal in: no leading `::`, the type it is of in
/// [`canonical`] form, and `<T>::f` and `T::f` as one path.
pub(crate) fn canonical_expr_path(path: &ExprPath) -> String {
  let mut segments: Vec<PathSegment> = match &path.qself {
    None => Vec::new(),
    Some(qself) => match unwrap_parens(&qself.ty) {
      Type::Path(TypePath {
        qself: None, path, ..
      }) if qself.as_token.is_none() => path.segments.iter().cloned().collect(),
      // A trait's function, or one of a type that is no path, is as it is written.
      ty => {
        return format!("<{}> {}", canonical(ty).as_str(), path.to_token_stream());
      }
    },
  };
  segments.extend(path.path.segments.iter().cloned());
  let Some(last) = segments.pop() else {
    return String::new();
  };
  if segments.is_empty() {
    return last.into_token_stream().to_string();
  }
  let of = Type::Path(TypePath {
    attrs: Vec::new(),
    qself: None,
    path: Path {
      leading_colon: None,
      segments: segments.into_iter().collect(),
    },
  });
  format!(
    "{} :: {}",
    canonical(&of).as_str(),
    last.into_token_stream()
  )
}

#[inline(never)]
fn insert_primitives(entries: &mut BTreeMap<TypeKey, TypeInfo>) {
  for prim in [
    "bool", "char", "f32", "f64", "i8", "i16", "i32", "i64", "i128", "u8", "u16", "u32", "u64",
    "u128",
  ] {
    let ident = Ident::new(prim, Span::call_site());
    let ty: Type = parse_quote!(::core::primitive::#ident);
    entries.insert(canonical(&ty), TypeInfo::copy_type(true));
  }
}

#[inline(never)]
fn insert_non_zero(entries: &mut BTreeMap<TypeKey, TypeInfo>) {
  let non_zero_path: Path = parse_quote!(::core::num::NonZero);
  entries.insert(
    canonical_path(&non_zero_path, 1),
    TypeInfo::copy_type(false),
  );
  for width in [
    "i8", "i16", "i32", "i64", "i128", "u8", "u16", "u32", "u64", "u128",
  ] {
    let ident = Ident::new(width, Span::call_site());
    let ty: Type = parse_quote!(::core::num::NonZero<::core::primitive::#ident>);
    entries.insert(canonical(&ty), TypeInfo::copy_type(false));
  }
}

#[inline(never)]
fn insert_packvec_utf8(entries: &mut BTreeMap<TypeKey, TypeInfo>) {
  let utf8_ty: Type = parse_quote!(::packvec::Utf8Bytes);
  entries.insert(
    canonical(&utf8_ty),
    TypeInfo {
      view: Some(PinnedView::new(
        parse_quote!(&::core::primitive::str),
        parse_quote!(<::packvec::Utf8Bytes>::as_str),
      )),
      view_const: false,
      view_derefs: true,
      copy: false,
      default: true,
      literal: None,
      literal_const: false,
      collection: None,
      field_attrs: Vec::new(),
      missing: None,
    },
  );
}

#[inline(never)]
fn insert_packvec_bytes(entries: &mut BTreeMap<TypeKey, TypeInfo>) {
  let bytes_ty: Type = parse_quote!(::packvec::Bytes);
  entries.insert(
    canonical(&bytes_ty),
    TypeInfo {
      view: Some(PinnedView::new(
        parse_quote!(&[::core::primitive::u8]),
        parse_quote!(<::packvec::Bytes>::as_slice),
      )),
      view_const: false,
      view_derefs: true,
      copy: false,
      default: true,
      literal: None,
      literal_const: false,
      collection: None,
      field_attrs: Vec::new(),
      missing: None,
    },
  );
}

#[inline(never)]
fn insert_collection_entry(
  entries: &mut BTreeMap<TypeKey, TypeInfo>,
  path: Path,
  args: usize,
  collection: Collection,
) {
  entries.insert(
    canonical_path(&path, args),
    TypeInfo {
      view: None,
      view_const: false,
      view_derefs: false,
      copy: false,
      default: true,
      literal: None,
      literal_const: false,
      collection: Some(collection),
      field_attrs: Vec::new(),
      missing: None,
    },
  );
}

#[inline(never)]
fn insert_builtin_collections(entries: &mut BTreeMap<TypeKey, TypeInfo>) {
  insert_collection_entry(
    entries,
    parse_quote!(::std::collections::BTreeMap),
    2,
    Collection::Map,
  );
  insert_collection_entry(
    entries,
    parse_quote!(::std::collections::HashMap),
    2,
    Collection::Map,
  );
  insert_collection_entry(
    entries,
    parse_quote!(::std::collections::BTreeSet),
    1,
    Collection::Set,
  );
  insert_collection_entry(
    entries,
    parse_quote!(::std::collections::HashSet),
    1,
    Collection::Set,
  );
}

#[inline(never)]
fn insert_std_string(entries: &mut BTreeMap<TypeKey, TypeInfo>, string_path: Path) {
  let string_ty: Type = parse_quote!(#string_path);
  entries.insert(
    canonical(&string_ty),
    TypeInfo {
      view: Some(PinnedView::new(
        parse_quote!(&::core::primitive::str),
        parse_quote!(#string_path::as_str),
      )),
      view_const: true,
      view_derefs: true,
      copy: false,
      default: true,
      literal: Some(parse_quote!(#string_path::from)),
      literal_const: false,
      collection: None,
      field_attrs: Vec::new(),
      missing: None,
    },
  );
}

#[inline(never)]
fn insert_std_vec_u8(entries: &mut BTreeMap<TypeKey, TypeInfo>, vec_path: Path) {
  let vec_u8_ty: Type = parse_quote!(#vec_path<::core::primitive::u8>);
  entries.insert(
    canonical(&vec_u8_ty),
    TypeInfo {
      view: Some(PinnedView::new(
        parse_quote!(&[::core::primitive::u8]),
        parse_quote!(#vec_path::as_slice),
      )),
      view_const: true,
      view_derefs: true,
      copy: false,
      default: true,
      literal: None,
      literal_const: false,
      collection: None,
      field_attrs: Vec::new(),
      missing: None,
    },
  );
}

#[cfg(test)]
mod tests;
