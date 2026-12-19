//! Lowering schema values and defaults to Rust expressions (design §8.2, §8.3; plan §1 rows 15,
//! 20, 21; PG4, PG6, PG8).

use std::collections::BTreeMap;

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Collection, DefId, Diagnostic, LiteralKind, MemberId, Model, ObjectEntry, TyId, TyKind, ValueId,
  ValueKind,
};
use syn::{
  Expr, Ident, LitByteStr, Type,
  ext::IdentExt,
  parse_quote,
  visit_mut::{self, VisitMut},
};
use tokora::diagnostic::Location;
use vitrina_codegen::Family;

use crate::{
  DiagnosticKind, GenCx, RustType, Shape, base,
  facts::{TypeKey, canonical},
  kinds::{ctor, is_deprecated},
  names::{Names, methods},
  rust_type::{FloatWidth, Leaf, Lower, MapKind, SetKind},
  tree::Heap,
};

pub(crate) mod number;

/// A lowered Rust expression and whether it may stand inside a `const fn` (design §8.2).
#[derive(Clone, Debug)]
pub(crate) struct Lowered {
  pub(crate) expr: Expr,
  #[cfg_attr(
    not(test),
    expect(dead_code, reason = "tests and later parts inspect lowered constness")
  )]
  pub(crate) constant: bool,
}

/// Lowers `value_id` at `at` (design §8.2, PG6).
///
/// Reports `smear::codegen::unlowered-value`, `smear::codegen::unresolved`, or
/// `smear::codegen::unsupported` and returns `None` when the value has no Rust expression.
pub(crate) fn lower(cx: &mut GenCx<'_, '_>, value_id: ValueId, at: &RustType) -> Option<Lowered> {
  match at.lower() {
    Some(recipe) => lower_recipe(cx, value_id, recipe),
    None => {
      // PG6: an override type built with `RustType::new` or replaced via `set_ty` lowers as a
      // route's type, with `null` and `Some` following its `Shape`.
      let recipe = opaque_recipe(at);
      lower_recipe(cx, value_id, &recipe)
    }
  }
}

/// Synthesizes the lowering recipe for an opaque `RustType` (`lower == None`, plan §1 row 15).
pub(crate) fn opaque_recipe(at: &RustType) -> Lower {
  match at.shape() {
    Shape::Option { inner } => Lower::Option(
      inner.clone(),
      Box::new(Lower::Leaf(Leaf::Routed(canonical(inner)))),
    ),
    _ => Lower::Leaf(Leaf::Routed(canonical(at.ty()))),
  }
}

/// Whether `kind` is `null`, either coerced (`ValueKind::Null`) or kept as written inside a
/// generic definition (`ValueKind::Literal(LiteralKind::Null)`, T4 population 2).
pub(crate) fn is_null_value(kind: ValueKind<'_>) -> bool {
  matches!(kind, ValueKind::Null)
    || matches!(kind, ValueKind::Literal(lit) if lit.kind() == LiteralKind::Null)
}

/// Substitutes instantiated generic arguments `(args, arg_tys)` of `owner` into a field's `Lower`
/// recipe (design §8.2, CG2).
pub(crate) fn substitute_lower(
  names: &Names,
  recipe: &Lower,
  owner: DefId,
  args: &[Lower],
  arg_tys: &[Type],
) -> Lower {
  if args.is_empty() {
    return recipe.clone();
  }
  let mut bindings: Vec<(String, Type, Type)> = Vec::with_capacity(args.len());
  for (idx, (arg_lower, arg_ty)) in args.iter().zip(arg_tys.iter()).enumerate() {
    if let Some(ident) = names.type_param(owner, idx as u32) {
      let non_null_ty = match arg_lower {
        Lower::Option(inner_ty, _) => inner_ty.clone(),
        _ => arg_ty.clone(),
      };
      bindings.push((ident.unraw().to_string(), arg_ty.clone(), non_null_ty));
    }
  }
  substitute_lower_inner(recipe, owner, args, &bindings)
}

fn substitute_lower_inner(
  recipe: &Lower,
  owner: DefId,
  args: &[Lower],
  bindings: &[(String, Type, Type)],
) -> Lower {
  match recipe {
    Lower::Option(ty, inner) => Lower::Option(
      substitute_type(ty, bindings),
      Box::new(substitute_lower_inner(inner, owner, args, bindings)),
    ),
    Lower::Box(inner) => Lower::Box(Box::new(substitute_lower_inner(
      inner, owner, args, bindings,
    ))),
    Lower::Vec(ty, elem) => Lower::Vec(
      substitute_type(ty, bindings),
      Box::new(substitute_lower_inner(elem, owner, args, bindings)),
    ),
    Lower::Leaf(leaf) => match leaf {
      Leaf::Param {
        def,
        index,
        non_null,
      } if *def == owner => {
        let Some(arg) = args.get(*index as usize) else {
          return recipe.clone();
        };
        if *non_null {
          match arg {
            Lower::Option(_, inner) => (**inner).clone(),
            other => other.clone(),
          }
        } else {
          arg.clone()
        }
      }
      Leaf::Map {
        kind,
        key,
        value,
        key_ty,
        value_ty,
      } => Lower::Leaf(Leaf::Map {
        kind: *kind,
        key: Box::new(substitute_lower_inner(key, owner, args, bindings)),
        value: Box::new(substitute_lower_inner(value, owner, args, bindings)),
        key_ty: substitute_type(key_ty, bindings),
        value_ty: substitute_type(value_ty, bindings),
      }),
      Leaf::Set {
        kind,
        member,
        member_ty,
      } => Lower::Leaf(Leaf::Set {
        kind: *kind,
        member: Box::new(substitute_lower_inner(member, owner, args, bindings)),
        member_ty: substitute_type(member_ty, bindings),
      }),
      Leaf::Generated {
        def,
        args: nested_args,
        arg_tys: nested_tys,
      } => Lower::Leaf(Leaf::Generated {
        def: *def,
        args: nested_args
          .iter()
          .map(|a| substitute_lower_inner(a, owner, args, bindings))
          .collect(),
        arg_tys: nested_tys
          .iter()
          .map(|t| substitute_type(t, bindings))
          .collect(),
      }),
      Leaf::ExternGeneric {
        def,
        key,
        collection,
        args: nested_args,
        arg_tys: nested_tys,
      } => Lower::Leaf(Leaf::ExternGeneric {
        def: *def,
        key: key.clone(),
        collection: *collection,
        args: nested_args
          .iter()
          .map(|a| substitute_lower_inner(a, owner, args, bindings))
          .collect(),
        arg_tys: nested_tys
          .iter()
          .map(|t| substitute_type(t, bindings))
          .collect(),
      }),
      _ => recipe.clone(),
    },
  }
}

struct TypeSubst<'a> {
  bindings: &'a [(String, Type, Type)],
}

impl VisitMut for TypeSubst<'_> {
  fn visit_type_mut(&mut self, ty: &mut Type) {
    if let Type::Path(tp) = ty
      && tp.qself.is_none()
      && tp.path.leading_colon.is_none()
    {
      let segs: Vec<_> = tp.path.segments.iter().collect();
      if segs.len() == 1 && segs[0].arguments.is_none() {
        let name = segs[0].ident.unraw().to_string();
        if let Some((_, arg_ty, _)) = self.bindings.iter().find(|(n, _, _)| *n == name) {
          *ty = arg_ty.clone();
          return;
        }
      } else if segs.len() == 2
        && segs[0].arguments.is_none()
        && segs[1].ident == "NonNull"
        && segs[1].arguments.is_none()
      {
        let name = segs[0].ident.unraw().to_string();
        if let Some((_, _, non_null_ty)) = self.bindings.iter().find(|(n, _, _)| *n == name) {
          *ty = non_null_ty.clone();
          return;
        }
      }
    }
    visit_mut::visit_type_mut(self, ty);
  }
}

fn substitute_type(ty: &Type, bindings: &[(String, Type, Type)]) -> Type {
  let mut out = ty.clone();
  TypeSubst { bindings }.visit_type_mut(&mut out);
  out
}

/// Lowers `value_id` against `recipe`.
fn lower_recipe(cx: &mut GenCx<'_, '_>, value_id: ValueId, recipe: &Lower) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  if matches!(value.kind(), ValueKind::Unresolved) {
    cx.report_unresolved(at, "this value did not resolve");
    return None;
  }

  match recipe {
    Lower::Option(_, inner) => {
      if is_null_value(value.kind()) {
        return Some(Lowered {
          expr: parse_quote!(::core::option::Option::None),
          constant: true,
        });
      }
      let lowered = lower_recipe(cx, value_id, inner)?;
      let expr = lowered.expr;
      Some(Lowered {
        expr: parse_quote!(::core::option::Option::Some(#expr)),
        constant: lowered.constant,
      })
    }
    Lower::Box(inner) => {
      let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
        report_unsupported(cx, at, "this tree's tier has no `Box` path");
        return None;
      };
      let lowered = lower_recipe(cx, value_id, inner)?;
      let expr = lowered.expr;
      Some(Lowered {
        expr: parse_quote!(#box_path::new(#expr)),
        constant: false,
      })
    }
    Lower::Vec(_, elem_lower) => lower_list(cx, value_id, elem_lower),
    Lower::Leaf(leaf) => lower_leaf(cx, value_id, leaf),
  }
}

/// Lowers a list value against `elem_lower`.
fn lower_list(cx: &mut GenCx<'_, '_>, value_id: ValueId, elem_lower: &Lower) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::List(items) = value.kind() else {
    return report_unlowered_value(cx, value_id);
  };
  if items.is_empty() {
    let Some(vec_path) = cx.tables().tree().heap(Heap::Vec) else {
      report_unsupported(cx, at, "this tree's tier has no `Vec` path");
      return None;
    };
    return Some(Lowered {
      expr: parse_quote!(#vec_path::new()),
      constant: true,
    });
  }
  let Some(vec_macro) = cx.tables().tree().heap(Heap::VecMacro) else {
    report_unsupported(cx, at, "this tree's tier has no `vec!` path");
    return None;
  };
  let mut exprs = Vec::with_capacity(items.len());
  for &item_id in items {
    exprs.push(lower_recipe(cx, item_id, elem_lower)?.expr);
  }
  Some(Lowered {
    expr: parse_quote!(#vec_macro![#(#exprs),*]),
    constant: false,
  })
}

/// Lowers `value_id` at a leaf recipe.
fn lower_leaf(cx: &mut GenCx<'_, '_>, value_id: ValueId, leaf: &Leaf) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // T4 population 3: a `Literal` kept at an unresolved type is `unresolved`, not `unlowered-value`.
  if matches!(value.kind(), ValueKind::Literal(_))
    && matches!(model.ty(value.ty()).kind(), TyKind::Unresolved)
  {
    cx.report_unresolved(at, "this value did not resolve");
    return None;
  }

  match leaf {
    Leaf::Bool => match value.kind() {
      ValueKind::Bool(flag) => Some(Lowered {
        expr: parse_quote!(#flag),
        constant: true,
      }),
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Char => match value.kind() {
      ValueKind::Char(ch) => Some(Lowered {
        expr: parse_quote!(#ch),
        constant: true,
      }),
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Int { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_int(int, *signed, *width) {
        Some(expr) => Some(Lowered {
          expr,
          constant: true,
        }),
        None => report_primitive_range(cx, at),
      },
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Float(width) => match value.kind() {
      ValueKind::Float(float) => match number::lower_float(float.to_f64(), *width) {
        Some(expr) => Some(Lowered {
          expr,
          constant: true,
        }),
        None => report_primitive_range(cx, at),
      },
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::NonZero { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_non_zero(int, *signed, *width) {
        Some(expr) => Some(Lowered {
          expr,
          constant: true,
        }),
        None => report_primitive_range(cx, at),
      },
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::String => match value.kind() {
      ValueKind::String(text) => Some(Lowered {
        expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#text)),
        constant: true,
      }),
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Id => match value.kind() {
      ValueKind::String(text) => Some(Lowered {
        expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#text)),
        constant: true,
      }),
      ValueKind::Int(int) => {
        let digits = int
          .to_i128()
          .map_or_else(|| int.text().to_owned(), |n| n.to_string());
        Some(Lowered {
          expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#digits)),
          constant: true,
        })
      }
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Bytes => match value.kind() {
      ValueKind::Bytes(bytes) => {
        let lit = LitByteStr::new(bytes, Span::call_site());
        Some(Lowered {
          expr: parse_quote!(<::packvec::Bytes>::from_static(#lit)),
          constant: true,
        })
      }
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Map {
      kind,
      key,
      value: val_lower,
      ..
    } => lower_map(cx, value_id, Some(*kind), key, val_lower),
    Leaf::Set { kind, member, .. } => lower_set(cx, value_id, Some(*kind), member),
    Leaf::ExternGeneric {
      collection, args, ..
    } => match (collection, args.as_slice()) {
      (Some(Collection::Map), [key, val_lower]) => lower_map(cx, value_id, None, key, val_lower),
      (Some(Collection::Set), [member]) => lower_set(cx, value_id, None, member),
      _ => report_unlowered_value(cx, value_id),
    },
    Leaf::Generated { def, args, arg_tys } => lower_generated(cx, value_id, *def, args, arg_tys),
    Leaf::Param { .. } => report_unlowered_value(cx, value_id),
    Leaf::Routed(key) => lower_routed(cx, value_id, key),
  }
}

/// Lowers a map literal (`BTreeMap`, `HashMap`, or extern `@map`).
fn lower_map(
  cx: &mut GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<MapKind>,
  key_lower: &Lower,
  val_lower: &Lower,
) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Map(entries) = value.kind() else {
    return report_unlowered_value(cx, value_id);
  };
  if entries.is_empty() {
    if kind == Some(MapKind::BTree) {
      let Some(path) = cx.tables().tree().heap(Heap::BTreeMap) else {
        report_unsupported(cx, at, "this tree's tier has no `BTreeMap` path");
        return None;
      };
      return Some(Lowered {
        expr: parse_quote!(#path::new()),
        constant: true,
      });
    }
    return Some(Lowered {
      expr: parse_quote!(::core::default::Default::default()),
      constant: false,
    });
  }

  let mut pairs: Vec<Expr> = Vec::with_capacity(entries.len());
  for &(k_id, v_id) in entries {
    let k = lower_recipe(cx, k_id, key_lower)?.expr;
    let v = lower_recipe(cx, v_id, val_lower)?.expr;
    pairs.push(parse_quote!((#k, #v)));
  }
  Some(Lowered {
    expr: parse_quote!(::core::iter::FromIterator::from_iter([#(#pairs),*])),
    constant: false,
  })
}

/// Lowers a set literal (`BTreeSet`, `HashSet`, or extern `@set`).
fn lower_set(
  cx: &mut GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<SetKind>,
  member_lower: &Lower,
) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Set(items) = value.kind() else {
    return report_unlowered_value(cx, value_id);
  };
  if items.is_empty() {
    if kind == Some(SetKind::BTree) {
      let Some(path) = cx.tables().tree().heap(Heap::BTreeSet) else {
        report_unsupported(cx, at, "this tree's tier has no `BTreeSet` path");
        return None;
      };
      return Some(Lowered {
        expr: parse_quote!(#path::new()),
        constant: true,
      });
    }
    return Some(Lowered {
      expr: parse_quote!(::core::default::Default::default()),
      constant: false,
    });
  }

  let mut exprs = Vec::with_capacity(items.len());
  for &item_id in items {
    exprs.push(lower_recipe(cx, item_id, member_lower)?.expr);
  }
  Some(Lowered {
    expr: parse_quote!(::core::iter::FromIterator::from_iter([#(#exprs),*])),
    constant: false,
  })
}

/// Lowers a value of a generated item: unit enum, `@oneOf` value enum, or input object struct.
fn lower_generated(
  cx: &mut GenCx<'_, '_>,
  value_id: ValueId,
  def_id: DefId,
  args: &[Lower],
  arg_tys: &[Type],
) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  match value.kind() {
    ValueKind::Enum(enum_ref) => {
      let enum_path = cx.path_to(enum_ref.def())?;
      let variant = cx.tables().variant_name(enum_ref.value()).cloned()?;
      let mut expr: Expr = parse_quote!(#enum_path::#variant);
      if is_deprecated(model, model.member(enum_ref.value())) {
        expr = wrap_allow_deprecated(expr);
      }
      Some(Lowered {
        expr,
        constant: true,
      })
    }
    ValueKind::Object(entries) => {
      let def = model.def(def_id);
      if base::is_one_of(model, cx.sources(), def) {
        lower_one_of(cx, def_id, args, arg_tys, entries, value_id)
      } else {
        lower_input_object(cx, def_id, args, arg_tys, entries, value_id)
      }
    }
    _ => report_unlowered_value(cx, value_id),
  }
}

/// Lowers a `@oneOf` input object value to its single variant constructor.
fn lower_one_of(
  cx: &mut GenCx<'_, '_>,
  def_id: DefId,
  args: &[Lower],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  value_id: ValueId,
) -> Option<Lowered> {
  let [entry] = entries else {
    return report_unlowered_value(cx, value_id);
  };
  let enum_path = cx.path_to(def_id)?;
  let variant = cx.tables().variant_name(entry.field()).cloned()?;
  let field_rt = cx.field_type(entry.field()).cloned()?;
  let recipe = match field_rt.lower() {
    Some(base_recipe) => substitute_lower(cx.tables().names(), base_recipe, def_id, args, arg_tys),
    None => opaque_recipe(&field_rt),
  };
  let payload = lower_recipe(cx, entry.value(), &recipe)?;
  let payload_expr = payload.expr;
  let mut expr: Expr = if arg_tys.is_empty() {
    parse_quote!(#enum_path::#variant(#payload_expr))
  } else {
    parse_quote!(#enum_path::<#(#arg_tys),*>::#variant(#payload_expr))
  };
  if is_deprecated(cx.model(), cx.model().member(entry.field())) {
    expr = wrap_allow_deprecated(expr);
  }
  Some(Lowered {
    expr,
    constant: payload.constant,
  })
}

/// Lowers a regular input object value to `Path::new(...)` followed by `.with_<field>(...)` /
/// `.maybe_with_<field>(None)` calls (design §8.2; plan §1 row 21, Review Focus 3, PG4, CG2).
///
/// Never descends into a filled entry whose field `new` already initialises at the schema's own
/// default.
fn lower_input_object(
  cx: &mut GenCx<'_, '_>,
  def_id: DefId,
  args: &[Lower],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  value_id: ValueId,
) -> Option<Lowered> {
  let model = cx.model();
  let def = model.def(def_id);
  let struct_path = cx.path_to(def_id)?;

  let mut by_field: BTreeMap<MemberId, ObjectEntry> = BTreeMap::new();
  for &entry in entries {
    by_field.insert(entry.field(), entry);
  }

  let mut is_const = cx.tables().ctors().is_const(def_id);
  let mut new_args: Vec<Expr> = Vec::new();
  for field_id in def.input_fields() {
    if !ctor::is_new_param(model, cx.tables().rust_attrs(), field_id) {
      continue;
    }
    let Some(entry) = by_field.get(&field_id) else {
      // CG2: a parameter written bare `T` with no entry takes `::core::option::Option::None`.
      if ctor::is_bare_param(model, field_id) {
        new_args.push(parse_quote!(::core::option::Option::None));
        continue;
      }
      return report_unlowered_value(cx, value_id);
    };
    let field_rt = cx.field_type(field_id).cloned()?;
    let recipe = match field_rt.lower() {
      Some(base_recipe) => {
        substitute_lower(cx.tables().names(), base_recipe, def_id, args, arg_tys)
      }
      None => opaque_recipe(&field_rt),
    };
    let arg = lower_recipe(cx, entry.value(), &recipe)?;
    is_const &= arg.constant;
    new_args.push(arg.expr);
  }

  let mut expr: Expr = if arg_tys.is_empty() {
    parse_quote!(#struct_path::new(#(#new_args),*))
  } else {
    parse_quote!(#struct_path::<#(#arg_tys),*>::new(#(#new_args),*))
  };

  for &entry in entries {
    let field_id = entry.field();
    if ctor::is_new_param(model, cx.tables().rust_attrs(), field_id) {
      continue;
    }
    let written = entry.name().is_some();
    let has_rust_default = cx.tables().rust_attrs().default(field_id).is_some();
    // Plan §1 row 21 / Review Focus 3: a filled entry whose field `new` already starts at the
    // schema's own default is never descended into.
    if !written && !has_rust_default {
      continue;
    }

    let field_rt = cx.field_type(field_id).cloned()?;
    let field_ident = cx.tables().member_name(field_id).cloned()?;
    let plan = cx.tables().claims().plan(field_id).cloned()?;
    let stem = methods::field_stem(&field_ident);
    let val = model.value(entry.value());
    let val_at = val.location();

    let (call, call_const) = if is_null_value(val.kind()) {
      if !plan.has(Family::MaybeWith) {
        report_dropped_builder(cx, val_at, &format!("maybe_with_{stem}"));
        return None;
      }
      let name = methods::field_method_name(&stem, Family::MaybeWith, None)?;
      let method = Ident::new(&name, Span::call_site());
      (
        parse_quote!(#expr.#method(::core::option::Option::None)),
        plan.is_const(Family::MaybeWith),
      )
    } else {
      if !plan.has(Family::With) {
        report_dropped_builder(cx, val_at, &format!("with_{stem}"));
        return None;
      }
      let base_recipe = match field_rt.lower() {
        Some(r) => substitute_lower(cx.tables().names(), r, def_id, args, arg_tys),
        None => opaque_recipe(&field_rt),
      };
      let lowered_val = match base_recipe {
        Lower::Option(_, inner) => lower_recipe(cx, entry.value(), &inner)?,
        other => lower_recipe(cx, entry.value(), &other)?,
      };
      let name = methods::field_method_name(&stem, Family::With, None)?;
      let method = Ident::new(&name, Span::call_site());
      let arg_expr = lowered_val.expr;
      (
        parse_quote!(#expr.#method(#arg_expr)),
        plan.is_const(Family::With) && lowered_val.constant,
      )
    };

    is_const &= call_const;
    expr = if is_deprecated(model, model.member(field_id)) {
      wrap_allow_deprecated(call)
    } else {
      call
    };
  }

  Some(Lowered {
    expr,
    constant: is_const,
  })
}

/// Lowers a value at a routed type (`@repr` at position, `@repr(for:)`, non-generic `@extern`, or
/// an opaque `RustType` override).
fn lower_routed(cx: &mut GenCx<'_, '_>, value_id: ValueId, key: &TypeKey) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // PG8: primitive leaves run their range / finiteness check even when reached via a route.
  if let Some(prim) = routed_primitive(key) {
    return match (prim, value.kind()) {
      (RoutedPrim::Bool, ValueKind::Bool(flag)) => Some(Lowered {
        expr: parse_quote!(#flag),
        constant: true,
      }),
      (RoutedPrim::Char, ValueKind::Char(ch)) => Some(Lowered {
        expr: parse_quote!(#ch),
        constant: true,
      }),
      (RoutedPrim::Int { signed, width }, ValueKind::Int(int)) => {
        match number::lower_int(int, signed, width) {
          Some(expr) => Some(Lowered {
            expr,
            constant: true,
          }),
          None => report_primitive_range(cx, at),
        }
      }
      (RoutedPrim::Float(width), ValueKind::Float(float)) => {
        match number::lower_float(float.to_f64(), width) {
          Some(expr) => Some(Lowered {
            expr,
            constant: true,
          }),
          None => report_primitive_range(cx, at),
        }
      }
      _ => report_unlowered_value(cx, value_id),
    };
  }

  // Recorded literal constructor (design §8.2: e.g. `String::from` for `@repr(for: string, …)`).
  if let Some(info) = cx.tables().facts().get(key)
    && let Some(ctor_path) = info.literal()
    && let Some(text) = routed_literal_text(model, value.kind())
  {
    let expr = if info.is_literal_const() {
      parse_quote!(const { #ctor_path(#text) })
    } else {
      parse_quote!(#ctor_path(#text))
    };
    return Some(Lowered {
      expr,
      constant: info.is_literal_const(),
    });
  }

  report_unlowered_value(cx, value_id)
}

/// Canonical fixed-width primitive identified from a routed [`TypeKey`].
#[derive(Clone, Copy)]
pub(crate) enum RoutedPrim {
  Bool,
  Char,
  Int { signed: bool, width: u32 },
  Float(FloatWidth),
}

/// Matches a canonical [`TypeKey`] against Rust's fixed-width primitives (PG8).
pub(crate) fn routed_primitive(key: &TypeKey) -> Option<RoutedPrim> {
  Some(match key.as_str() {
    "core :: primitive :: bool" => RoutedPrim::Bool,
    "core :: primitive :: char" => RoutedPrim::Char,
    "core :: primitive :: i8" => RoutedPrim::Int {
      signed: true,
      width: 8,
    },
    "core :: primitive :: i16" => RoutedPrim::Int {
      signed: true,
      width: 16,
    },
    "core :: primitive :: i32" => RoutedPrim::Int {
      signed: true,
      width: 32,
    },
    "core :: primitive :: i64" => RoutedPrim::Int {
      signed: true,
      width: 64,
    },
    "core :: primitive :: i128" => RoutedPrim::Int {
      signed: true,
      width: 128,
    },
    "core :: primitive :: u8" => RoutedPrim::Int {
      signed: false,
      width: 8,
    },
    "core :: primitive :: u16" => RoutedPrim::Int {
      signed: false,
      width: 16,
    },
    "core :: primitive :: u32" => RoutedPrim::Int {
      signed: false,
      width: 32,
    },
    "core :: primitive :: u64" => RoutedPrim::Int {
      signed: false,
      width: 64,
    },
    "core :: primitive :: u128" => RoutedPrim::Int {
      signed: false,
      width: 128,
    },
    "core :: primitive :: f32" => RoutedPrim::Float(FloatWidth::F32),
    "core :: primitive :: f64" => RoutedPrim::Float(FloatWidth::F64),
    _ => return None,
  })
}

/// Extracts the single text passed to a routed type's literal constructor (design §8.2, T11).
///
/// Custom scalar `ValueKind::Literal` values wait for Part 2 (`smear-lexer` string decoding).
pub(crate) fn routed_literal_text(model: &Model, kind: ValueKind<'_>) -> Option<String> {
  match kind {
    ValueKind::String(text) => Some(text.to_owned()),
    ValueKind::Bool(flag) => Some(if flag { "true" } else { "false" }.to_owned()),
    ValueKind::Char(ch) => Some(ch.to_string()),
    ValueKind::Int(int) => Some(int.text().to_owned()),
    ValueKind::Float(float) => Some(float.text().to_owned()),
    ValueKind::Enum(enum_ref) => Some(model.member(enum_ref.value()).name().to_owned()),
    _ => None,
  }
}

/// Wraps an expression touching a deprecated member so rustc does not warn on the generated
/// default (design §8.2, T9).
fn wrap_allow_deprecated(expr: Expr) -> Expr {
  parse_quote!({
    #[allow(deprecated)]
    let value = #expr;
    value
  })
}

/// Reports `smear::codegen::unlowered-value` for a primitive out-of-range or non-finite value.
fn report_primitive_range(cx: &mut GenCx<'_, '_>, at: Location) -> Option<Lowered> {
  let kind = DiagnosticKind::UnloweredValue;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message("this value does not fit the target Rust primitive")
      .help("adjust the default value, change the Rust type, or supply `@rust(default: \"…\")`")
      .build(),
  );
  None
}

/// Reports `smear::codegen::unlowered-value` when an input object literal needs a builder that
/// Stage 10 dropped due to a method-name collision.
fn report_dropped_builder(cx: &mut GenCx<'_, '_>, at: Location, method: &str) {
  let kind = DiagnosticKind::UnloweredValue;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "cannot lower this input object value because builder `{method}` was dropped by a method \
         name collision"
      ))
      .help(
        "rename the colliding field with `@rust(name: \"…\")`, or supply the field's default with \
         `@rust(default: \"…\")`",
      )
      .build(),
  );
}

/// Whether `root_ty` names any type parameter anywhere inside it (T4 population 2).
fn ty_mentions_param(model: &Model, root_ty: TyId) -> bool {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::Param(_) => return true,
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => stack.extend(named.args().iter().copied()),
      _ => {}
    }
  }
  false
}

/// Reports `smear::codegen::unlowered-value` with help matched to the value's population.
fn report_unlowered_value(cx: &mut GenCx<'_, '_>, value_id: ValueId) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let kind = DiagnosticKind::UnloweredValue;
  let (message, help) = match value.kind() {
    ValueKind::Literal(_) if ty_mentions_param(model, value.ty()) => (
      "this default inside a generic definition has no single Rust expression for every type \
       argument",
      "supply the field's default with `@rust(default: \"…\")` using an expression valid for \
       every type argument",
    ),
    ValueKind::Literal(_) => (
      "this literal has no Rust expression in this release",
      "record a literal constructor with `@rust(literal: \"…\")` beside the scalar's `@extern` \
       (Part 2), or supply the field's default with `@rust(default: \"…\")`",
    ),
    _ => (
      "this value has no Rust expression at its Rust type",
      "supply the field's default with `@rust(default: \"…\")`",
    ),
  };
  cx.report(
    Diagnostic::builder(kind.code(), value.location())
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  );
  None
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

#[cfg(test)]
mod tests;
