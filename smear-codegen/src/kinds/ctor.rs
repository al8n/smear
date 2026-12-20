//! `new` constructors (design §7.3) and the greatest fixed point for `new`'s `const`ness
//! (plan §1 row 21).

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Collection, Def, DefId, MemberId, Model, ObjectEntry, SourceMap, TyKind, ValueId, ValueKind,
};
use syn::{Ident, Type, parse_quote};
use vitrina_codegen::{CtorModel, Family};

use crate::{
  RustType, Shape, base,
  base::RustAttrs,
  facts::{self, Facts},
  kinds::families::Claims,
  names::Names,
  rust_type::{Leaf, Lower, MapKind, SetKind},
  values::{is_null_value, opaque_recipe, routed_literal_text, routed_primitive, substitute_lower},
  walk::{Disposition, Kind},
};

/// Documentation line stating the field-order hazard on every generated `new` (design §7.3).
pub(crate) const ORDER_HAZARD_DOC: &str = "Parameters follow the schema's field order; reordering \
  fields of the same Rust type changes the argument order without a compile error.";

/// Whether `member_id` is written as a bare nullable type parameter `T` (design §7.3, CG2):
/// always a parameter of `new`, never given `Option::None` or a lowered default.
pub(crate) fn is_bare_param(model: &Model, member_id: MemberId) -> bool {
  let member = model.member(member_id);
  if crate::types::position_repr(model, member).is_some() {
    return false;
  }
  let Some(expr_id) = member.ty() else {
    return false;
  };
  let ty = model.ty(model.type_expr(expr_id).ty());
  matches!(ty.kind(), TyKind::Param(_)) && !ty.non_null()
}

/// Whether `member_id` is a parameter of its owner struct's `new(...)` constructor (design §7.3):
/// a bare type parameter `T`, or a non-null field with no default of its own (`@rust(default:)` or
/// `Member::default()`).
pub(crate) fn is_new_param(model: &Model, rust_attrs: &RustAttrs, member_id: MemberId) -> bool {
  if is_bare_param(model, member_id) {
    return true;
  }
  let member = model.member(member_id);
  if rust_attrs.default(member_id).is_some() || member.default().is_some() {
    return false;
  }
  let Some(expr_id) = member.ty() else {
    return false;
  };
  model.ty(model.type_expr(expr_id).ty()).non_null()
}

/// Shared read-only tables consulted while analysing default-value `const`ness.
struct ConstEnv<'a> {
  model: &'a Model,
  sources: &'a SourceMap,
  names: &'a Names,
  rust_attrs: &'a RustAttrs,
  facts: &'a Facts,
  field_types: &'a BTreeMap<MemberId, RustType>,
  claims: &'a Claims,
}

/// Precomputed `new` constness and first non-const default field for every emitted struct,
/// computed as a greatest fixed point without recursion (plan §1 row 21).
pub(crate) struct Ctors {
  const_structs: BTreeSet<DefId>,
  first_non_const: BTreeMap<DefId, MemberId>,
}

impl Ctors {
  /// Empty table before analysis runs.
  pub(crate) fn empty() -> Self {
    Self {
      const_structs: BTreeSet::new(),
      first_non_const: BTreeMap::new(),
    }
  }

  /// Computes `new`'s `const`ness across all emitted non-`@oneOf` structs via a greatest fixed
  /// point over "its initialiser calls that `new`", never descending into filled entries `new`
  /// already initialises (plan §1 row 21; Review Focus 3).
  #[allow(
    clippy::too_many_arguments,
    reason = "Stage 10.5 reads the immutable tables assembled before hooks run"
  )]
  pub(crate) fn build(
    model: &Model,
    sources: &SourceMap,
    dispositions: &[Disposition],
    names: &Names,
    rust_attrs: &RustAttrs,
    facts: &Facts,
    field_types: &BTreeMap<MemberId, RustType>,
    claims: &Claims,
  ) -> Self {
    let env = ConstEnv {
      model,
      sources,
      names,
      rust_attrs,
      facts,
      field_types,
      claims,
    };

    // Start at top: every emitted non-`@oneOf` struct is optimistically `const`.
    let mut is_const = BTreeSet::new();
    let mut struct_fields: Vec<(DefId, Vec<MemberId>)> = Vec::new();

    for def_id in model.defs() {
      let def = model.def(def_id);
      let members: Vec<MemberId> = match dispositions.get(def_id.get() as usize).copied() {
        Some(Disposition::Emit(Kind::Object)) => def.fields().into_iter().collect(),
        Some(Disposition::Emit(Kind::InputObject)) if !base::is_one_of(model, sources, def) => {
          def.input_fields().into_iter().collect()
        }
        _ => continue,
      };
      is_const.insert(def_id);
      struct_fields.push((def_id, members));
    }

    struct FieldConst {
      member: MemberId,
      intrinsically_const: bool,
      called_news: Vec<DefId>,
    }

    let mut summaries: BTreeMap<DefId, Vec<FieldConst>> = BTreeMap::new();
    let mut callers: BTreeMap<DefId, Vec<DefId>> = BTreeMap::new();
    let mut queue: Vec<DefId> = Vec::new();

    for &(def_id, ref members) in &struct_fields {
      let mut list = Vec::new();
      for &member_id in members {
        if is_bare_param(model, member_id) {
          continue;
        }
        if rust_attrs.default(member_id).is_some() {
          list.push(FieldConst {
            member: member_id,
            intrinsically_const: false,
            called_news: Vec::new(),
          });
          if is_const.remove(&def_id) {
            queue.push(def_id);
          }
          continue;
        }
        let Some(value_id) = model.member(member_id).default() else {
          continue;
        };
        let Some(rt) = field_types.get(&member_id) else {
          continue;
        };
        let mut called_news = Vec::new();
        let ok = analyze_value_const(&env, value_id, rt, &mut called_news);
        for &callee in &called_news {
          callers.entry(callee).or_default().push(def_id);
        }
        if !ok && is_const.remove(&def_id) {
          queue.push(def_id);
        }
        list.push(FieldConst {
          member: member_id,
          intrinsically_const: ok,
          called_news,
        });
      }
      summaries.insert(def_id, list);
    }

    // Propagate non-constness backwards along `caller -> callee::new` edges in O(V + E).
    while let Some(non_const) = queue.pop() {
      if let Some(dependents) = callers.get(&non_const) {
        for &caller in dependents {
          if is_const.remove(&caller) {
            queue.push(caller);
          }
        }
      }
    }

    // Record the first field in member order whose default made each non-const struct non-const.
    let mut first_non_const = BTreeMap::new();
    for (def_id, fields) in summaries {
      if is_const.contains(&def_id) {
        continue;
      }
      if let Some(first) = fields.into_iter().find(|fc| {
        !fc.intrinsically_const
          || fc
            .called_news
            .iter()
            .any(|callee| !is_const.contains(callee))
      }) {
        first_non_const.insert(def_id, first.member);
      }
    }

    Self {
      const_structs: is_const,
      first_non_const,
    }
  }

  /// Whether `def`'s `new` constructor is `const`.
  pub(crate) fn is_const(&self, def: DefId) -> bool {
    self.const_structs.contains(&def)
  }

  /// The first field whose default made `def`'s `new` non-`const`, if any.
  pub(crate) fn first_non_const(&self, def: DefId) -> Option<MemberId> {
    self.first_non_const.get(&def).copied()
  }
}

/// Builds the `CtorModel` named `new` for `def` (design §7.3).
///
/// Returns `(ctor, item_too_many_args)`: when the struct has `Init::Value` fields and `> 7`
/// parameters, vitrina emits a `__vitrina_ctor_0` helper carrying its own
/// `#[allow(clippy::too_many_arguments)]` alongside the ctor's attrs, which would trip
/// `clippy::duplicated_attributes`; in that case the caller attaches the allow to the struct item
/// instead (which vitrina forwards to the `impl` block without duplicating on the helper).
pub(crate) fn build_new(
  model: &Model,
  rust_attrs: &RustAttrs,
  ctors: &Ctors,
  def: Def<'_>,
  ident: &Ident,
  members: &[MemberId],
  has_init_value: bool,
) -> (CtorModel, bool) {
  let param_count = members
    .iter()
    .filter(|&&id| is_new_param(model, rust_attrs, id))
    .count();
  let is_const = ctors.is_const(def.id());

  let mut ctor = CtorModel::new(Ident::new("new", Span::call_site()));
  if is_const {
    ctor.common_mut().set_constness(true);
  }
  let mut item_too_many_args = false;
  if param_count > 7 {
    if has_init_value {
      item_too_many_args = true;
    } else {
      ctor
        .common_mut()
        .push_attr(parse_quote!(#[allow(clippy::too_many_arguments)]));
    }
  }
  if param_count == 0 {
    ctor
      .common_mut()
      .push_attr(parse_quote!(#[allow(clippy::new_without_default)]));
  }

  let mut doc = format!("Creates a new `{ident}`.\n\n{ORDER_HAZARD_DOC}");
  for &member_id in members {
    if is_bare_param(model, member_id)
      && let Some(default_id) = model.member(member_id).default()
    {
      let span = crate::docs::inline_code_span(&schema_default_text(model, default_id));
      doc.push_str(&format!(
        "\n\n`{}`: the schema's default is {span}.",
        model.member(member_id).name()
      ));
    }
  }
  if !is_const && let Some(non_const) = ctors.first_non_const(def.id()) {
    doc.push_str(&format!(
      "\n\nNot `const` because `{}`'s default is not `const`.",
      model.member(non_const).name()
    ));
  }
  ctor.common_mut().set_doc(doc);
  (ctor, item_too_many_args)
}

/// Renders the schema text of a bare-parameter default for `new`'s documentation (design §7.3,
/// CG2).
fn schema_default_text(model: &Model, value_id: ValueId) -> String {
  match model.value(value_id).kind() {
    ValueKind::Literal(lit) => lit.text().to_owned(),
    ValueKind::Null => String::from("null"),
    ValueKind::Bool(flag) => if flag { "true" } else { "false" }.to_owned(),
    ValueKind::Int(int) => int.text().to_owned(),
    ValueKind::Float(float) => float.text().to_owned(),
    ValueKind::String(text) => format!("{text:?}"),
    ValueKind::Char(ch) => format!("{ch:?}"),
    ValueKind::Enum(enum_ref) => model.member(enum_ref.value()).name().to_owned(),
    _ => String::from("…"),
  }
}

/// Analyzes whether lowering `value_id` at `rt` is intrinsically `const` (assuming any called
/// `other::new` is `const`), recording every `other::new` it directly calls without descending
/// into filled entries `new` already starts at the schema default.
///
/// Uses an explicit work stack so arbitrarily deep overridden `@rust(default:)` chains stay in
/// constant call-stack depth.
fn analyze_value_const(
  env: &ConstEnv<'_>,
  value_id: ValueId,
  rt: &RustType,
  called_news: &mut Vec<DefId>,
) -> bool {
  let root = match rt.lower() {
    Some(recipe) => recipe.clone(),
    None => opaque_recipe(rt),
  };
  let mut work: Vec<(ValueId, Lower)> = vec![(value_id, root)];

  while let Some((val_id, recipe)) = work.pop() {
    let value = env.model.value(val_id);
    match recipe {
      Lower::Option(_, inner) => {
        if !is_null_value(value.kind()) {
          work.push((val_id, *inner));
        }
      }
      Lower::Box(_) => return false,
      Lower::Vec(_, _) => {
        if !matches!(value.kind(), ValueKind::List(items) if items.is_empty()) {
          return false;
        }
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Bool
        | Leaf::Char
        | Leaf::Int { .. }
        | Leaf::Float(_)
        | Leaf::NonZero { .. }
        | Leaf::String
        | Leaf::Id
        | Leaf::Bytes => {}
        Leaf::Map { kind, .. } => {
          if kind != MapKind::BTree
            || !matches!(value.kind(), ValueKind::Map(entries) if entries.is_empty())
          {
            return false;
          }
        }
        Leaf::Set { kind, .. } => {
          if kind != SetKind::BTree
            || !matches!(value.kind(), ValueKind::Set(items) if items.is_empty())
          {
            return false;
          }
        }
        Leaf::Param { .. } => return false,
        Leaf::ExternGeneric {
          key, collection, ..
        } => match collection {
          Some(Collection::Map)
            if facts::std_map_kind(&key) == Some(MapKind::BTree)
              && matches!(value.kind(), ValueKind::Map(entries) if entries.is_empty()) => {}
          Some(Collection::Set)
            if facts::std_set_kind(&key) == Some(SetKind::BTree)
              && matches!(value.kind(), ValueKind::Set(items) if items.is_empty()) => {}
          _ => return false,
        },
        Leaf::Routed { key, .. } => {
          if routed_primitive(&key).is_some() {
            continue;
          }
          if let Some(info) = env.facts.get(&key)
            && info.literal().is_some()
            && routed_literal_text(env.model, value.kind()).is_some()
          {
            if !info.is_literal_const() {
              return false;
            }
          } else {
            return false;
          }
        }
        Leaf::Generated { def, args, arg_tys } => match value.kind() {
          ValueKind::Enum(_) => {}
          ValueKind::Object(entries) => {
            let target = env.model.def(def);
            if base::is_one_of(env.model, env.sources, target) {
              let [entry] = entries else {
                return false;
              };
              let Some(field_rt) = env.field_types.get(&entry.field()) else {
                return false;
              };
              let sub = match field_rt.lower() {
                Some(base_recipe) => substitute_lower(env.names, base_recipe, def, &args, &arg_tys),
                None => opaque_recipe(field_rt),
              };
              work.push((entry.value(), sub));
            } else if !enqueue_object_const(
              env,
              def,
              &args,
              &arg_tys,
              entries,
              called_news,
              &mut work,
            ) {
              return false;
            }
          }
          _ => return false,
        },
      },
    }
  }

  true
}

fn enqueue_object_const(
  env: &ConstEnv<'_>,
  def_id: DefId,
  args: &[Lower],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  called_news: &mut Vec<DefId>,
  work: &mut Vec<(ValueId, Lower)>,
) -> bool {
  called_news.push(def_id);
  let mut by_field: BTreeMap<MemberId, ObjectEntry> = BTreeMap::new();
  for &entry in entries {
    by_field.insert(entry.field(), entry);
  }

  for field_id in env.model.def(def_id).input_fields() {
    if !is_new_param(env.model, env.rust_attrs, field_id) {
      continue;
    }
    let Some(field_rt) = env.field_types.get(&field_id) else {
      return false;
    };
    let recipe = match field_rt.lower() {
      Some(base_recipe) => substitute_lower(env.names, base_recipe, def_id, args, arg_tys),
      None => opaque_recipe(field_rt),
    };
    let Some(entry) = by_field.get(&field_id) else {
      // Omitted bare parameters lower through the instantiated recipe: only an unboxed `Option`
      // (`Option::None`) is `const`; any outer `Box` (`@heap`) allocates and is non-`const`.
      if is_bare_param(env.model, field_id) && matches!(recipe, Lower::Option(_, _)) {
        continue;
      }
      return false;
    };
    work.push((entry.value(), recipe));
  }

  for &entry in entries {
    let field_id = entry.field();
    if is_new_param(env.model, env.rust_attrs, field_id) {
      continue;
    }
    let written = entry.name().is_some();
    let has_rust_default = env.rust_attrs.default(field_id).is_some();
    if !written && !has_rust_default {
      continue;
    }
    let Some(plan) = env.claims.plan(field_id) else {
      return false;
    };
    let Some(field_rt) = env.field_types.get(&field_id) else {
      return false;
    };
    if is_null_value(env.model.value(entry.value()).kind()) {
      if !plan.is_const(Family::MaybeWith) {
        return false;
      }
    } else {
      if !plan.is_const(Family::With) {
        return false;
      }
      let recipe = match field_rt.lower() {
        Some(base_recipe) => substitute_lower(env.names, base_recipe, def_id, args, arg_tys),
        None => opaque_recipe(field_rt),
      };
      let unwrapped = match recipe {
        Lower::Option(_, inner) => *inner,
        other => other,
      };
      work.push((entry.value(), unwrapped));
    }
  }

  true
}

/// Whether a field has a nullable (`Option`) shape (and is not a bare type parameter).
pub(crate) fn is_option_field(rt: &RustType) -> bool {
  matches!(rt.shape(), Shape::Option { .. })
}

#[cfg(test)]
mod tests;
