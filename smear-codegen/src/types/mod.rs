//! Mapping a schema position to its Rust type (design §5.1, §5.2, §5.6).

use std::{collections::BTreeMap, rc::Rc};

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  ApplicationId, Cx, Def, DefId, DefKind, Diagnostic, Member, Model, NamedTy, Namespace, Origin,
  Primitive, Resolution, TyId, TyKind, TypeExprId, TypeExprKind, ValueKind,
};
use syn::{
  AngleBracketedGenericArguments, GenericArgument, Ident, Path, PathArguments, Type, parse_quote,
};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind, GenCx, Generator, Position, RustType, base,
  facts::{
    Facts, TypeKey, canonical, canonical_path, is_heap_or_collection_key, std_map_kind,
    std_set_kind,
  },
  rust_type::{FloatWidth, Leaf, Lower, MapKind, SetKind},
  tree::Heap,
  walk::{Disposition, LeftOut},
};

pub(crate) mod generics;
pub(crate) mod identity;
pub(crate) mod recursion;
pub(crate) mod rust_string;
pub(crate) mod views;
pub(crate) mod wrap;

use rust_string::{RustString, parse_type_string};

/// Result of parsing a schema `@repr(for:)` or scalar `@extern(lang: "rust")` string.
#[derive(Clone, Debug)]
enum ParsedRoute {
  /// Parsed and validated.
  Ok(Box<RustString>),
  /// Failed validation (`smear::codegen::invalid-rust-type` already reported).
  Invalid,
}

/// Pre-parsed schema `@repr(for:)` and scalar `@extern(lang: "rust")` routes, plus the four
/// built-in collection `DefId`s found once by canonical name.
pub(crate) struct Reprs {
  schema: BTreeMap<DefId, ParsedRoute>,
  externs: BTreeMap<DefId, ParsedRoute>,
  btree_map: Option<DefId>,
  btree_set: Option<DefId>,
  hash_map: Option<DefId>,
  hash_set: Option<DefId>,
}

impl Reprs {
  /// Reads and validates every schema `@repr(for:, lang: "rust", type:)` and every user scalar's
  /// `@extern(lang: "rust", type:)` once before Stage 7.
  pub(crate) fn read(cx: &mut Cx<'_>) -> Self {
    let model = cx.model();
    let repr_dir = model.builtins().repr();

    let mut schema = BTreeMap::new();
    for &app_id in model.schema().applications() {
      let app = model.application(app_id);
      if app.directive() != Resolution::Resolved(repr_dir) {
        continue;
      }
      let (mut lang, mut ty_str, mut target) = (None, None, None);
      for arg in app.arguments() {
        let name = model.member(arg.argument()).name();
        let value = model.value(arg.value());
        match (name, value.kind()) {
          ("lang", ValueKind::String(text)) => lang = Some(text),
          ("type", ValueKind::String(text)) => {
            let at = arg.name_location().unwrap_or_else(|| value.location());
            ty_str = Some((text, at));
          }
          ("for", ValueKind::Type(def)) => target = Some(def),
          _ => {}
        }
      }
      if lang != Some("rust") {
        continue;
      }
      if let (Some(def_id), Some((text, at))) = (target, ty_str) {
        let generic = model.def(def_id).type_params().next().is_some();
        let entry = match parse_type_string(text, at, generic) {
          Ok(parsed) => ParsedRoute::Ok(Box::new(parsed)),
          Err(diagnostic) => {
            cx.report(*diagnostic);
            ParsedRoute::Invalid
          }
        };
        schema.insert(def_id, entry);
      }
    }

    let mut externs = BTreeMap::new();
    for id in model.defs() {
      let def = model.def(id);
      if def.kind() != DefKind::Scalar || def.origin() != Origin::User || def.is_metadata() {
        continue;
      }
      let Some(ext) = def.externs().find(|found| found.lang() == "rust") else {
        continue;
      };
      let at = ext
        .application()
        .and_then(|app_id| type_arg_location(model, app_id))
        .unwrap_or_else(|| def.location());
      let generic = def.type_params().next().is_some();
      let entry = match parse_type_string(ext.r#type(), at, generic) {
        Ok(parsed) => ParsedRoute::Ok(Box::new(parsed)),
        Err(diagnostic) => {
          cx.report(*diagnostic);
          ParsedRoute::Invalid
        }
      };
      externs.insert(id, entry);
    }

    Self {
      schema,
      externs,
      btree_map: model.lookup(Namespace::Type, "^::alloc::BTreeMap"),
      btree_set: model.lookup(Namespace::Type, "^::alloc::BTreeSet"),
      hash_map: model.lookup(Namespace::Type, "^::std::HashMap"),
      hash_set: model.lookup(Namespace::Type, "^::std::HashSet"),
    }
  }

  /// Schema-level `@repr(for: def, lang: "rust")`, if any.
  fn schema(&self, def: DefId) -> Option<&ParsedRoute> {
    self.schema.get(&def)
  }

  /// Scalar-level `@extern(lang: "rust")` on `def`, if any.
  fn extern_of(&self, def: DefId) -> Option<&ParsedRoute> {
    self.externs.get(&def)
  }

  /// Whether `def` has any schema `@repr(for:)` or scalar `@extern(lang: "rust")` route (valid or
  /// invalid), meaning references to `def` do not resolve to `def`'s generated item.
  pub(crate) fn is_routed(&self, def: DefId) -> bool {
    self.schema(def).is_some() || self.extern_of(def).is_some()
  }

  /// Whether `def` is mapped to a generic Rust path by `@repr(for:)` or `@extern`.
  pub(crate) fn is_generic_routed(&self, def: DefId) -> bool {
    self.generic_path(def).is_some()
  }

  /// The bare Rust path for a generic `@repr(for:)` or `@extern(lang: "rust")` route on `def`.
  pub(crate) fn generic_path(&self, def: DefId) -> Option<&Path> {
    match self.schema(def).or_else(|| self.extern_of(def)) {
      Some(ParsedRoute::Ok(route)) => match route.as_ref() {
        RustString::Path(path) => Some(path),
        RustString::Type(_) => None,
      },
      _ => None,
    }
  }

  /// Whether `def` is one of the four built-in collections (`BTreeMap`, `BTreeSet`, `HashMap`,
  /// `HashSet`).
  pub(crate) fn is_builtin_collection(&self, def: DefId) -> bool {
    let target = Some(def);
    target == self.btree_map
      || target == self.btree_set
      || target == self.hash_map
      || target == self.hash_set
  }

  /// The effective standard map storage (`BTree` or `Hash`) backing `def`, taking any schema
  /// `@repr(for:)` or scalar `@extern(lang: "rust")` route into account.
  pub(crate) fn effective_map_kind(&self, model: &Model, def: DefId) -> Option<MapKind> {
    if let Some(route) = self.schema(def).or_else(|| self.extern_of(def)) {
      return match route {
        ParsedRoute::Ok(parsed) => match parsed.as_ref() {
          RustString::Path(path) => {
            let arity = model.def(def).type_params().count();
            std_map_kind(&canonical_path(path, arity))
          }
          RustString::Type(_) => None,
        },
        ParsedRoute::Invalid => None,
      };
    }
    if Some(def) == self.btree_map {
      Some(MapKind::BTree)
    } else if Some(def) == self.hash_map {
      Some(MapKind::Hash)
    } else {
      None
    }
  }

  /// The effective standard set storage (`BTree` or `Hash`) backing `def`, taking any schema
  /// `@repr(for:)` or scalar `@extern(lang: "rust")` route into account.
  pub(crate) fn effective_set_kind(&self, model: &Model, def: DefId) -> Option<SetKind> {
    if let Some(route) = self.schema(def).or_else(|| self.extern_of(def)) {
      return match route {
        ParsedRoute::Ok(parsed) => match parsed.as_ref() {
          RustString::Path(path) => {
            let arity = model.def(def).type_params().count();
            std_set_kind(&canonical_path(path, arity))
          }
          RustString::Type(_) => None,
        },
        ParsedRoute::Invalid => None,
      };
    }
    if Some(def) == self.btree_set {
      Some(SetKind::BTree)
    } else if Some(def) == self.hash_set {
      Some(SetKind::Hash)
    } else {
      None
    }
  }

  /// Whether `def` is effectively backed by a `BTreeMap` or `BTreeSet`: either a generic route
  /// (`@repr(for:)` or scalar `@extern`) whose canonical path and arity is `BTreeMap#2` or
  /// `BTreeSet#1`, or (when unrouted) the built-in `^::alloc::BTreeMap` or `^::alloc::BTreeSet`.
  pub(crate) fn is_btree(&self, model: &Model, def: DefId) -> bool {
    self.effective_map_kind(model, def) == Some(MapKind::BTree)
      || self.effective_set_kind(model, def) == Some(SetKind::BTree)
  }

  /// Whether a generic route on `def` conservatively holds its type arguments by value in the
  /// recursion graph (design §5.3): true only for a scalar `@extern(lang: "rust")` generic (not
  /// overridden by schema `@repr(for:)`) that is neither a schema collection (`@map`/`@set`) nor a
  /// known heap-indirected or collection Rust type (`Vec`, `Box`, standard map/set, or recorded
  /// `Facts` collection).
  pub(crate) fn extern_holds_args_by_value(
    &self,
    model: &Model,
    facts: &Facts,
    def: DefId,
  ) -> bool {
    if self.schema(def).is_some() {
      return false;
    }
    let Some(ParsedRoute::Ok(route)) = self.extern_of(def) else {
      return false;
    };
    let RustString::Path(path) = route.as_ref() else {
      return false;
    };
    let target_def = model.def(def);
    if target_def.collection().is_some() {
      return false;
    }
    let arity = target_def.type_params().count();
    let key = canonical_path(path, arity);
    !is_heap_or_collection_key(&key, facts)
  }
}

/// Finds the argument location of the `type` argument on an `@extern` or `@repr` application.
fn type_arg_location(model: &Model, app_id: ApplicationId) -> Option<Location> {
  let app = model.application(app_id);
  for arg in app.arguments() {
    if model.member(arg.argument()).name() == "type" {
      let val = model.value(arg.value());
      return Some(arg.name_location().unwrap_or_else(|| val.location()));
    }
  }
  Some(app.location())
}

/// Finds a position's own `@repr(lang: "rust", type: …)` on `member`, returning `(text, at)`.
pub(crate) fn position_repr<'a>(
  model: &'a Model,
  member: Member<'a>,
) -> Option<(&'a str, Location)> {
  let repr_dir = model.builtins().repr();
  for &app_id in member.applications() {
    let app = model.application(app_id);
    if app.directive() != Resolution::Resolved(repr_dir) {
      continue;
    }
    let (mut lang, mut ty_str) = (None, None);
    for arg in app.arguments() {
      let name = model.member(arg.argument()).name();
      let value = model.value(arg.value());
      match (name, value.kind()) {
        ("lang", ValueKind::String(text)) => lang = Some(text),
        ("type", ValueKind::String(text)) => {
          let at = arg.name_location().unwrap_or_else(|| value.location());
          ty_str = Some((text, at));
        }
        _ => {}
      }
    }
    if lang == Some("rust") {
      return ty_str;
    }
  }
  None
}

/// The base's `Generator::rust_type` implementation (design §5.1, §5.2, §5.6).
pub(crate) fn default_rust_type<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  at: Position<'_>,
) -> Option<RustType> {
  let model = cx.model();
  match at {
    Position::Member(member) => {
      let expr_id = member.ty()?;
      let expr = model.type_expr(expr_id);
      let owner = model.def(member.owner());
      let force_non_null = base::is_one_of(model, cx.sources(), owner);
      let ty_id = expr.ty();

      if matches!(expr.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(ty_id).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }

      let heap = wrap::has_heap(model, member);

      // Precedence step 1: the position's own `@repr(lang: "rust", type: …)`.
      if let Some((text, arg_at)) = position_repr(model, member) {
        let parsed = match parse_type_string(text, arg_at, false) {
          Ok(RustString::Type(ty)) => ty,
          Ok(RustString::Path(_)) => unreachable!("non-generic parse returns Type"),
          Err(diagnostic) => {
            cx.report(*diagnostic);
            return None;
          }
        };
        let key = canonical(&parsed);
        if !check_routed_std_alternative(cx, &key, arg_at) {
          return None;
        }
        let routed_ty = parsed.clone();
        let (mut inner_ty, mut inner_lower) = (
          parsed,
          Lower::Leaf(Leaf::Routed {
            key,
            ty: Box::new(routed_ty),
          }),
        );
        if heap {
          let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
            report_unsupported(
              cx,
              expr.location(),
              "this tree's tier has no `Box` path for `@heap`",
            );
            return None;
          };
          (inner_ty, inner_lower) = wrap::wrap_box(&box_path, inner_ty, inner_lower);
        }
        let non_null = force_non_null || model.ty(ty_id).non_null();
        let (final_ty, final_lower) = if non_null {
          (inner_ty, inner_lower)
        } else {
          wrap::wrap_option(inner_ty, inner_lower)
        };
        return Some(complete_rust_type(cx, final_ty, final_lower));
      }

      let (ty, lower) = map_ty(cx, ty_id, expr_id, force_non_null, heap)?;
      Some(complete_rust_type(cx, ty, lower))
    }
    Position::TypeParamDefault { param, .. } => {
      let expr_id = param.default()?;
      let expr = model.type_expr(expr_id);
      if matches!(expr.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(expr.ty()).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      let (ty, lower) = map_ty(cx, expr.ty(), expr_id, false, false)?;
      Some(complete_rust_type(cx, ty, lower))
    }
    Position::UnionMember { member, .. } => {
      let expr_id = member.id();
      if matches!(member.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(member.ty()).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      let (ty, lower) = map_ty(cx, member.ty(), expr_id, true, false)?;
      Some(complete_rust_type(cx, ty, lower))
    }
    Position::Aliased(def) => {
      report_unsupported(
        cx,
        def.location(),
        "a type alias is not generated by this release",
      );
      None
    }
    Position::Constant(def) => {
      report_unsupported(
        cx,
        def.location(),
        "a constant is not generated by this release",
      );
      None
    }
  }
}

/// Maps `ty_id` (whose written occurrence is `expr_id`) to a `syn::Type` and its [`Lower`].
fn map_ty(
  cx: &mut GenCx<'_, '_>,
  ty_id: TyId,
  expr_id: TypeExprId,
  force_non_null: bool,
  heap: bool,
) -> Option<(Type, Lower)> {
  let model = cx.model();
  let at = model.type_expr(expr_id).location();
  map_ty_at(cx, ty_id, at, Some(expr_id), force_non_null, heap)
}

/// Maps `ty_id` at diagnostic location `at` (optionally with its written `expr_id` for precise
/// unresolved locations). Wraps outside-in: `Option`, `@heap`'s `Box`, then `Vec`.
fn map_ty_at(
  cx: &mut GenCx<'_, '_>,
  ty_id: TyId,
  at: Location,
  expr_id: Option<TypeExprId>,
  force_non_null: bool,
  heap: bool,
) -> Option<(Type, Lower)> {
  let model = cx.model();
  let ty = model.ty(ty_id);
  let non_null = force_non_null || ty.non_null();

  let (mut inner_ty, mut inner_lower) = match ty.kind() {
    TyKind::Unresolved => {
      let spot = expr_id.map_or(at, |id| unresolved_location(model, id));
      report_unresolved(cx, spot);
      return None;
    }
    TyKind::Param(param) => {
      // Design §5.4: a type parameter keeps its own nullness: `T` is bare (never `Option<T>`),
      // and `T!` is the unqualified projection `T::NonNull`.
      let param_ident = cx
        .tables()
        .names()
        .type_param(param.def(), param.index())
        .cloned()?;
      let mut param_ty: Type = if non_null {
        parse_quote!(#param_ident::NonNull)
      } else {
        parse_quote!(#param_ident)
      };
      let mut param_lower = Lower::Leaf(Leaf::Param {
        def: param.def(),
        index: param.index(),
        non_null,
      });
      if heap {
        let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
          report_unsupported(cx, at, "this tree's tier has no `Box` path for `@heap`");
          return None;
        };
        (param_ty, param_lower) = wrap::wrap_box(&box_path, param_ty, param_lower);
      }
      return Some((param_ty, param_lower));
    }
    TyKind::List(elem_id) => {
      let Some(vec_path) = cx.tables().tree().heap(Heap::Vec) else {
        report_unsupported(cx, at, "this tree's tier has no `Vec` path for a list type");
        return None;
      };
      let elem_expr = expr_id.and_then(|id| match model.type_expr(id).kind() {
        TypeExprKind::List(inner) => Some(inner),
        _ => None,
      });
      let elem_at = elem_expr.map_or(at, |id| model.type_expr(id).location());
      let (elem_ty, elem_lower) = map_ty_at(cx, elem_id, elem_at, elem_expr, false, false)?;
      wrap::wrap_vec(&vec_path, elem_ty, elem_lower)
    }
    TyKind::Named(named) => {
      let (leaf_ty, leaf) = map_named(cx, named, at, expr_id)?;
      (leaf_ty, Lower::Leaf(leaf))
    }
    _ => {
      report_unsupported(
        cx,
        at,
        "a type of this kind is not generated by this release",
      );
      return None;
    }
  };

  if heap {
    let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
      report_unsupported(cx, at, "this tree's tier has no `Box` path for `@heap`");
      return None;
    };
    (inner_ty, inner_lower) = wrap::wrap_box(&box_path, inner_ty, inner_lower);
  }

  if non_null {
    Some((inner_ty, inner_lower))
  } else {
    Some(wrap::wrap_option(inner_ty, inner_lower))
  }
}

/// Maps a named type (`NamedTy`) by design §5.1's four-step precedence:
/// 1. schema `@repr(for:)`;
/// 2. scalar `@extern(lang: "rust")`;
/// 3. design §5.2's built-in table;
/// 4. the generated item.
fn map_named(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<(Type, Leaf)> {
  let model = cx.model();
  let def_id = named.def();
  let def = model.def(def_id);
  let reprs = cx.tables().reprs();

  // Step 1: schema `@repr(for:)`.
  if let Some(route) = reprs.schema(def_id).cloned() {
    return apply_route(cx, route, def_id, named, at, expr_id);
  }

  // Step 2: scalar `@extern(lang: "rust")`.
  if let Some(route) = reprs.extern_of(def_id).cloned() {
    return apply_route(cx, route, def_id, named, at, expr_id);
  }

  // Step 3: design §5.2 built-in table.
  if let Some(primitive) = def.intrinsic() {
    return map_primitive(cx, primitive, at);
  }
  let builtins = model.builtins();
  if def_id == builtins.string() {
    return Some((parse_quote!(::packvec::Utf8Bytes), Leaf::String));
  }
  if def_id == builtins.id() {
    return Some((parse_quote!(::packvec::Utf8Bytes), Leaf::Id));
  }
  if def_id == builtins.bytes() {
    return Some((parse_quote!(::packvec::Bytes), Leaf::Bytes));
  }
  if def_id == builtins.non_zero() {
    return map_non_zero(cx, named, at, expr_id);
  }
  if Some(def_id) == reprs.btree_map {
    return map_builtin_map(cx, Heap::BTreeMap, MapKind::BTree, named, at, expr_id);
  }
  if Some(def_id) == reprs.hash_map {
    return map_builtin_map(cx, Heap::HashMap, MapKind::Hash, named, at, expr_id);
  }
  if Some(def_id) == reprs.btree_set {
    return map_builtin_set(cx, Heap::BTreeSet, SetKind::BTree, named, at, expr_id);
  }
  if Some(def_id) == reprs.hash_set {
    return map_builtin_set(cx, Heap::HashSet, SetKind::Hash, named, at, expr_id);
  }
  if def_id == builtins.type_ref() || def_id == builtins.map_key() || def.is_metadata() {
    report_unsupported(
      cx,
      at,
      "this built-in type has no Rust representation at a field position",
    );
    return None;
  }

  // Step 4: generated item, or refusal.
  match def.kind() {
    DefKind::Scalar => {
      report_unmapped_scalar(cx, def.name(), at);
      None
    }
    DefKind::Interface => {
      let message = if def.is_marker() {
        "a marker is not generated by this release"
      } else {
        "an interface is not generated by this release"
      };
      report_unsupported(cx, at, message);
      None
    }
    DefKind::Union => {
      report_unsupported(cx, at, "a union is not generated by this release");
      None
    }
    DefKind::Object | DefKind::InputObject | DefKind::Enum => {
      if def.kind() == DefKind::Enum && def.type_params().next().is_some() {
        report_unsupported(cx, at, "a generic enum is not generated by this release");
        return None;
      }
      let Some(path) = cx.path_to(def_id) else {
        report_no_item(cx, def, at);
        return None;
      };
      if named.args().is_empty() {
        Some((
          parse_quote!(#path),
          Leaf::Generated {
            def: def_id,
            args: Vec::new(),
            arg_tys: Vec::new(),
          },
        ))
      } else {
        let mapped = map_type_args(cx, named, at, expr_id)?;
        let (arg_tys, raw_args): (Vec<Type>, Vec<Lower>) = mapped.into_iter().unzip();
        let args = raw_args.into_iter().map(Rc::new).collect();
        let ty = apply_path_args(path, &arg_tys);
        Some((
          ty,
          Leaf::Generated {
            def: def_id,
            args,
            arg_tys,
          },
        ))
      }
    }
    _ => {
      report_unsupported(
        cx,
        at,
        "a definition of this kind is not generated by this release",
      );
      None
    }
  }
}

/// Applies a schema `@repr(for:)` or scalar `@extern(lang: "rust")` route.
fn apply_route(
  cx: &mut GenCx<'_, '_>,
  route: ParsedRoute,
  def_id: DefId,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<(Type, Leaf)> {
  match route {
    ParsedRoute::Invalid => None,
    ParsedRoute::Ok(route) => match *route {
      RustString::Type(ty) => {
        let key = canonical(&ty);
        if !check_routed_std_alternative(cx, &key, at) {
          return None;
        }
        let routed_ty = ty.clone();
        Some((
          ty,
          Leaf::Routed {
            key,
            ty: Box::new(routed_ty),
          },
        ))
      }
      RustString::Path(path) => {
        let mapped = map_type_args(cx, named, at, expr_id)?;
        let (arg_tys, raw_args): (Vec<Type>, Vec<Lower>) = mapped.into_iter().unzip();
        let args: Vec<Rc<Lower>> = raw_args.into_iter().map(Rc::new).collect();
        let ty = apply_path_args(path.clone(), &arg_tys);
        if !args.iter().any(|arg| arg.mentions_param()) {
          let concrete_key = canonical(&ty);
          if !check_routed_std_alternative(cx, &concrete_key, at) {
            return None;
          }
        }
        let key = canonical_path(&path, arg_tys.len());
        let collection = cx.model().def(def_id).collection();
        let holds_args =
          cx.tables()
            .reprs()
            .extern_holds_args_by_value(cx.model(), cx.tables().facts(), def_id);
        Some((
          ty,
          Leaf::ExternGeneric {
            def: def_id,
            key,
            collection,
            holds_args,
            args,
            arg_tys,
          },
        ))
      }
    },
  }
}

/// Maps all type arguments of `named`, keeping each argument's nullness as `NamedTy::args()`
/// holds it (collection keys and members are already non-null there).
fn map_type_args(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Vec<(Type, Lower)>> {
  let model = cx.model();
  let written: &[TypeExprId] = expr_id
    .and_then(|id| match model.type_expr(id).kind() {
      TypeExprKind::Named(expr) => Some(expr.args()),
      _ => None,
    })
    .unwrap_or(&[]);

  let mut out = Vec::with_capacity(named.args().len());
  for (index, &arg_ty_id) in named.args().iter().enumerate() {
    let arg_expr = written.get(index).copied();
    let arg_at = arg_expr.map_or(at, |id| model.type_expr(id).location());
    let pair = map_ty_at(cx, arg_ty_id, arg_at, arg_expr, false, false)?;
    out.push(pair);
  }
  Some(out)
}

/// Appends `<arg_tys...>` to the final segment of `path` and returns it as a `syn::Type`.
fn apply_path_args(mut path: Path, arg_tys: &[Type]) -> Type {
  if !arg_tys.is_empty()
    && let Some(last) = path.segments.last_mut()
  {
    last.arguments = PathArguments::AngleBracketed(AngleBracketedGenericArguments {
      colon2_token: None,
      lt_token: Default::default(),
      args: arg_tys.iter().cloned().map(GenericArgument::Type).collect(),
      gt_token: Default::default(),
    });
  }
  parse_quote!(#path)
}

/// Maps a `core` intrinsic [`Primitive`] under design §5.2.
fn map_primitive(
  cx: &mut GenCx<'_, '_>,
  primitive: Primitive,
  at: Location,
) -> Option<(Type, Leaf)> {
  match primitive {
    Primitive::Bool => Some((parse_quote!(::core::primitive::bool), Leaf::Bool)),
    Primitive::Char => Some((parse_quote!(::core::primitive::char), Leaf::Char)),
    Primitive::F32 => Some((
      parse_quote!(::core::primitive::f32),
      Leaf::Float(FloatWidth::F32),
    )),
    Primitive::F64 => Some((
      parse_quote!(::core::primitive::f64),
      Leaf::Float(FloatWidth::F64),
    )),
    Primitive::Int(int) => {
      if matches!(int.width(), 8 | 16 | 32 | 64 | 128) {
        let name = format!("{}{}", if int.is_signed() { "i" } else { "u" }, int.width());
        let ident = Ident::new(&name, Span::call_site());
        Some((
          parse_quote!(::core::primitive::#ident),
          Leaf::Int {
            signed: int.is_signed(),
            width: int.width(),
          },
        ))
      } else {
        let name = format!("{}{}", if int.is_signed() { "i" } else { "u" }, int.width());
        report_unmapped_width(cx, &name, at);
        None
      }
    }
    _ => {
      report_unsupported(
        cx,
        at,
        "a primitive of this kind is not generated by this release",
      );
      None
    }
  }
}

/// Maps `NonZero<T>` under design §5.2.
fn map_non_zero(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<(Type, Leaf)> {
  let model = cx.model();
  let Some(&arg_id) = named.args().first() else {
    report_unsupported(cx, at, "`NonZero` has no type argument");
    return None;
  };
  let arg = model.ty(arg_id);
  match arg.kind() {
    TyKind::Unresolved => {
      let spot = expr_id.map_or(at, |id| unresolved_location(model, id));
      report_unresolved(cx, spot);
      None
    }
    TyKind::Named(inner) => match model.def(inner.def()).intrinsic() {
      Some(Primitive::Int(int)) if matches!(int.width(), 8 | 16 | 32 | 64 | 128) => {
        let name = format!("{}{}", if int.is_signed() { "i" } else { "u" }, int.width());
        let ident = Ident::new(&name, Span::call_site());
        Some((
          parse_quote!(::core::num::NonZero<::core::primitive::#ident>),
          Leaf::NonZero {
            signed: int.is_signed(),
            width: int.width(),
          },
        ))
      }
      Some(Primitive::Int(int)) => {
        let name = format!(
          "NonZero<{}{}>",
          if int.is_signed() { "i" } else { "u" },
          int.width()
        );
        report_unmapped_width(cx, &name, at);
        None
      }
      _ => {
        report_unsupported(
          cx,
          at,
          "`NonZero` of this type is not generated by this release",
        );
        None
      }
    },
    _ => {
      report_unsupported(
        cx,
        at,
        "`NonZero` of this type is not generated by this release",
      );
      None
    }
  }
}

/// Maps `BTreeMap<K, V>` or `HashMap<K, V>`.
fn map_builtin_map(
  cx: &mut GenCx<'_, '_>,
  heap: Heap,
  kind: MapKind,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<(Type, Leaf)> {
  let Some(path) = cx.tables().tree().heap(heap) else {
    let message = match kind {
      MapKind::BTree => "this tree's tier has no `BTreeMap` path",
      MapKind::Hash => "this tree's tier has no `HashMap` path",
    };
    report_unsupported(cx, at, message);
    return None;
  };
  let mut args = map_type_args(cx, named, at, expr_id)?.into_iter();
  let (Some((key_ty, key)), Some((value_ty, value)), None) =
    (args.next(), args.next(), args.next())
  else {
    report_unsupported(cx, at, "a map type must carry two type arguments");
    return None;
  };
  let ty = parse_quote!(#path<#key_ty, #value_ty>);
  Some((
    ty,
    Leaf::Map {
      kind,
      key: Rc::new(key),
      value: Rc::new(value),
      key_ty: Box::new(key_ty),
      value_ty: Box::new(value_ty),
    },
  ))
}

/// Maps `BTreeSet<T>` or `HashSet<T>`.
fn map_builtin_set(
  cx: &mut GenCx<'_, '_>,
  heap: Heap,
  kind: SetKind,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<(Type, Leaf)> {
  let Some(path) = cx.tables().tree().heap(heap) else {
    let message = match kind {
      SetKind::BTree => "this tree's tier has no `BTreeSet` path",
      SetKind::Hash => "this tree's tier has no `HashSet` path",
    };
    report_unsupported(cx, at, message);
    return None;
  };
  let mut args = map_type_args(cx, named, at, expr_id)?.into_iter();
  let (Some((member_ty, member)), None) = (args.next(), args.next()) else {
    report_unsupported(cx, at, "a set type must carry one type argument");
    return None;
  };
  let ty = parse_quote!(#path<#member_ty>);
  Some((
    ty,
    Leaf::Set {
      kind,
      member: Rc::new(member),
      member_ty: Box::new(member_ty),
    },
  ))
}

/// Builds a complete `RustType` with its shape, four views, `Copy`/`Default` flags, recursion
/// edges and lowering recipe.
fn complete_rust_type(cx: &GenCx<'_, '_>, ty: Type, lower: Lower) -> RustType {
  let model = cx.model();
  let tables = cx.tables();
  let (shape, role_views, copy, default) = views::classify(
    model,
    tables.facts(),
    tables.tree(),
    cx.options(),
    &ty,
    &lower,
  );
  let holds = wrap::holds_of(model, tables.generics(), &lower);
  RustType::from_base(ty, shape, role_views, copy, default, holds, lower)
}

/// Finds the innermost unresolved written `TypeExpr` inside `expr_id`.
fn unresolved_location(model: &Model, expr_id: TypeExprId) -> Location {
  let mut current = expr_id;
  loop {
    let expr = model.type_expr(current);
    match expr.kind() {
      TypeExprKind::Unresolved => return expr.location(),
      TypeExprKind::List(inner) => {
        if matches!(
          model.ty(model.type_expr(inner).ty()).kind(),
          TyKind::Unresolved
        ) {
          current = inner;
          continue;
        }
        return expr.location();
      }
      TypeExprKind::Named(named) => {
        if let Some(&arg) = named.args().iter().find(|&&id| {
          matches!(
            model.ty(model.type_expr(id).ty()).kind(),
            TyKind::Unresolved
          )
        }) {
          current = arg;
          continue;
        }
        return expr.location();
      }
      _ => return expr.location(),
    }
  }
}

/// Reports `smear::codegen::unresolved` at `at`, deduplicated across stages and the walk.
fn report_unresolved(cx: &mut GenCx<'_, '_>, at: Location) {
  cx.report_unresolved(at, "this type did not resolve");
}

/// Rejects a routed `String` or concrete `Vec<u8>` whose built-in view or literal constructor
/// requires a heap path unavailable in the tree's tier (PG7).
fn check_routed_std_alternative(cx: &mut GenCx<'_, '_>, key: &TypeKey, at: Location) -> bool {
  let required = match key.as_str() {
    "alloc :: string :: String" => Some((Heap::String, "this tree's tier has no `String` path")),
    "alloc :: vec :: Vec < core :: primitive :: u8 >" => {
      Some((Heap::Vec, "this tree's tier has no `Vec` path"))
    }
    _ => None,
  };
  if let Some((heap, message)) = required
    && cx.tables().tree().heap(heap).is_none()
  {
    report_unsupported(cx, at, message);
    return false;
  }
  true
}

/// Reports `smear::codegen::unsupported` at `at`.
fn report_unsupported(cx: &mut GenCx<'_, '_>, at: Location, message: &'static str) {
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  );
}

/// Reports `smear::codegen::unsupported` at `at`, which names `def`, a definition with no item to
/// name. An emitted definition has none only when its name was refused, which was reported.
fn report_no_item(cx: &mut GenCx<'_, '_>, def: Def<'_>, at: Location) {
  let why = match cx.tables().disposition(def.id()) {
    Disposition::Emit(_) => return,
    Disposition::Skip => {
      "it is one of smear's or GraphQL's own definitions, which this release gives no Rust type"
    }
    Disposition::LeftOut(LeftOut::TypeRef) => {
      "it is left out of the output, since it can hold a `TypeRef` value"
    }
    _ => "this release does not generate it",
  };
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!("`{}` has no Rust type here: {why}", def.name()))
      .help("map this position with `@repr(lang: \"rust\", type: \"…\")`")
      .build(),
  );
}

/// Reports `smear::codegen::unmapped-type` for a custom scalar with no Rust mapping.
fn report_unmapped_scalar(cx: &mut GenCx<'_, '_>, name: &str, at: Location) {
  let kind = DiagnosticKind::UnmappedType;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!("custom scalar `{name}` has no Rust type"))
      .help(format!(
        "bind `{name}` with `@extern(lang: \"rust\", type: \"…\")` on the scalar, override it \
         with `@repr(for: {name}, lang: \"rust\", type: \"…\")` on the schema or `@repr(lang: \
         \"rust\", type: \"…\")` on this position, or register a mapping through the Rust API"
      ))
      .build(),
  );
}

/// Reports `smear::codegen::unmapped-type` for an integer width outside Rust's native widths.
fn report_unmapped_width(cx: &mut GenCx<'_, '_>, name: &str, at: Location) {
  let kind = DiagnosticKind::UnmappedType;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "integer type `{name}` has no built-in Rust type until `numo` is released"
      ))
      .help(format!(
        "override `{name}` with `@repr(for: {name}, lang: \"rust\", type: \"…\")` on the schema, \
         `@repr(lang: \"rust\", type: \"…\")` on this position, or register a mapping through the \
         Rust API"
      ))
      .build(),
  );
}

#[cfg(test)]
mod tests;
