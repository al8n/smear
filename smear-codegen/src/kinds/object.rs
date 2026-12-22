//! Objects and non-`@oneOf` input objects (design §7.1, §7.2, §7.10).

use smear_compiler::graphqlx::{Def, Diagnostic, IdRange, Member, MemberId, ValueId};
use syn::{ext::IdentExt, parse_quote};
use vitrina_codegen::{
  ClearSpec, CommonOptions, CtorRole, DefaultSource, Families, Family, FieldDefault, FieldIdent,
  FieldModel, FieldShape, GetterSpec, Init, IntoSpec, ItemModel, MapShape, MaybeSetSpec,
  MaybeWithSpec, MutSpec, OptionShape, RefMutSpec, RefSpec, SetIfSpec, SetShape, SetterSpec,
  StructModel, StructShape, TakeSpec, ToggleSpec, UpdateSpec, VecShape, ViewImpl, WithIfSpec,
  WithSpec, WithoutSpec,
};

use crate::{
  DiagnosticKind, GenCx, Generator, Item, Items, Role, Shape,
  docs::rustdoc,
  kinds::{
    camel_allow_attr, check_implements, ctor, deprecated_attr, has_packvec_key,
    mutable_key_allow_attr, needs_snake_allow, snake_allow_attr,
  },
  values,
};

/// The base's `Generator::object` implementation (design §7.1).
pub(crate) fn default_object<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  build_struct(cx, g, def, def.fields())
}

/// The base's `Generator::input_object` implementation for non-`@oneOf` input objects (design
/// §7.1).
pub(crate) fn default_input_object<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  build_struct(cx, g, def, def.input_fields())
}

/// Assembles a `StructModel` for `def` whose fields are `members`.
fn build_struct<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
  members: IdRange<MemberId>,
) -> Items {
  check_implements(cx, def, false);
  crate::types::generics::check_bounds(cx, def);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };

  let mut model = StructModel::new(ident.clone(), StructShape::Named)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives().structs())
    .with_view_impl(ViewImpl::ByRef);

  let generics = crate::types::generics::build_generics(cx, def);
  if !generics.params.is_empty() {
    model.set_generics(generics);
  }

  if let Some(desc) = def.description() {
    model.set_docs(rustdoc(desc.text()));
  }
  if cx.tables().names().camel_allow(def.id()) {
    model.push_item_attr(camel_allow_attr());
  }

  let mut member_ids = Vec::new();
  let mut need_snake_allow = false;
  let mut need_mutable_key_allow = false;
  for member_id in members {
    let member = cx.model().member(member_id);
    if let Some(field) = g.field(cx, def, member) {
      if let FieldIdent::Named(name) = field.ident()
        && needs_snake_allow(&name.unraw().to_string())
      {
        need_snake_allow = true;
      }
      if cx
        .tables()
        .claims()
        .plan(member_id)
        .and_then(|p| p.singular())
        .is_some_and(|s| needs_snake_allow(&s.unraw().to_string()))
      {
        need_snake_allow = true;
      }
      if cx.field_type(member_id).is_some_and(has_packvec_key) {
        need_mutable_key_allow = true;
      }
      model.push_field(field);
      member_ids.push(member_id);
    }
  }
  if need_snake_allow {
    model.push_item_attr(snake_allow_attr());
  }
  if need_mutable_key_allow {
    model.push_item_attr(mutable_key_allow_attr());
  }

  if let Some(phantom) = crate::types::generics::build_phantom_field(cx, def) {
    model.push_field(phantom);
  }

  let has_init_value = model.fields().iter().any(|field| {
    field
      .ctor_roles()
      .iter()
      .any(|role| matches!(role.init(), Some(Init::Value(_))))
  });
  let (ctor_model, item_too_many_args) = ctor::build_new(
    cx.model(),
    cx.tables().rust_attrs(),
    cx.tables().ctors(),
    def,
    &ident,
    &member_ids,
    has_init_value,
  );
  if item_too_many_args {
    model.push_item_attr(parse_quote!(#[allow(clippy::too_many_arguments)]));
  }
  model.push_ctor(ctor_model);

  Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
}

#[inline(never)]
fn build_field_shape(shape: &Shape, singular: Option<&syn::Ident>) -> FieldShape {
  match shape {
    Shape::Plain | Shape::Bool => FieldShape::Plain,
    Shape::Option { inner } => FieldShape::Option(OptionShape::new().with_inner(inner.clone())),
    Shape::Vec { element } => {
      let mut vs = VecShape::new().with_element(element.clone());
      if let Some(singular) = singular {
        vs.set_singular(singular.clone());
      }
      FieldShape::Vec(vs)
    }
    Shape::Map { key, value } => {
      let mut ms = MapShape::new();
      if let Some(key) = key {
        ms.set_key(key.clone());
      }
      if let Some(value) = value {
        ms.set_value(value.clone());
      }
      if let Some(singular) = singular {
        ms.set_singular(singular.clone());
      }
      FieldShape::Map(ms)
    }
    Shape::Set { member } => {
      let mut ss = SetShape::new();
      if let Some(member) = member {
        ss.set_member(member.clone());
      }
      if let Some(singular) = singular {
        ss.set_singular(singular.clone());
      }
      FieldShape::Members(ss)
    }
  }
}

#[inline(never)]
fn build_families(rt: &crate::RustType, plan: &crate::kinds::families::FieldPlan) -> Families {
  let mut families = Families::new();
  for &skipped in plan.skipped() {
    families.push_skip(skipped);
  }

  let role_common = |is_const: bool| CommonOptions::new().with_constness(is_const);
  let mutator_common = |is_const: bool| {
    let mut common = CommonOptions::new();
    if is_const {
      common.set_constness(true);
    }
    common
  };

  for &(family, is_const) in plan.enabled() {
    match family {
      Family::Get => {
        families.push_getter(
          GetterSpec::new()
            .with_view(rt.view(Role::Get).spec().clone())
            .with_common(role_common(is_const)),
        );
      }
      Family::Mut => {
        families.push_mut(
          MutSpec::new()
            .with_view(rt.view(Role::Mut).spec().clone())
            .with_common(role_common(is_const)),
        );
      }
      Family::Ref => {
        families.push_ref(
          RefSpec::new()
            .with_view(rt.view(Role::Ref).spec().clone())
            .with_common(role_common(is_const)),
        );
      }
      Family::RefMut => {
        families.push_ref_mut(
          RefMutSpec::new()
            .with_view(rt.view(Role::RefMut).spec().clone())
            .with_common(role_common(is_const)),
        );
      }
      Family::Into => {
        families.push_into(IntoSpec::new());
      }
      Family::Set => {
        families.push_setter(SetterSpec::new().with_common(mutator_common(is_const)));
      }
      Family::With => {
        families.push_with(WithSpec::new().with_common(mutator_common(is_const)));
      }
      Family::Clear => {
        families.push_clear(ClearSpec::new().with_common(mutator_common(is_const)));
      }
      Family::Update => {
        families.push_update(UpdateSpec::new());
      }
      Family::MaybeSet => {
        families.push_maybe_set(MaybeSetSpec::new().with_common(mutator_common(is_const)));
      }
      Family::MaybeWith => {
        families.push_maybe_with(MaybeWithSpec::new().with_common(mutator_common(is_const)));
      }
      Family::Without => {
        families.push_without(WithoutSpec::new().with_common(mutator_common(is_const)));
      }
      Family::Take => {
        families.push_take(TakeSpec::new());
      }
      Family::Toggle => {
        families.push_toggle(ToggleSpec::new().with_common(mutator_common(is_const)));
      }
      Family::SetIf => {
        families.push_set_if(SetIfSpec::new().with_common(mutator_common(is_const)));
      }
      Family::WithIf => {
        families.push_with_if(WithIfSpec::new().with_common(mutator_common(is_const)));
      }
      Family::Vec(key) => {
        families.vec_mut().row_mut(key).set_enabled(true);
      }
      Family::Map(row) => {
        families.map_mut().row_mut(row).set_enabled(true);
      }
      Family::Members(row) => {
        families.members_mut().row_mut(row).set_enabled(true);
      }
      _ => {}
    }
  }
  families
}

/// The base's `Generator::field` implementation (design §7.1, §7.2, §7.10; plan §1 row 18).
#[inline(never)]
pub(crate) fn default_field<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  owner: Def<'_>,
  field: Member<'_>,
) -> Option<FieldModel> {
  let ident = cx.tables().member_name(field.id()).cloned()?;
  let rt = cx.field_type(field.id()).cloned()?;
  let plan = cx.tables().claims().plan(field.id()).cloned()?;

  let shape = build_field_shape(rt.shape(), plan.singular());
  let families = build_families(&rt, &plan);

  let mut model = FieldModel::new(FieldIdent::Named(ident), rt.ty().clone())
    .with_shape(shape)
    .with_families(families);

  if let Some(desc) = field.description() {
    model.set_docs(rustdoc(desc.text()));
  }
  if let Some(attr) = deprecated_attr(cx.model(), field) {
    model.push_attr(attr);
  }

  // Design §7.3, §8.1: a bare type parameter `T` is always a parameter of `new`, never given a
  // lowered default or `Option::None`. Otherwise: `@rust(default:)` > `Member::default()` >
  // nullable `None`.
  if !ctor::is_bare_param(cx.model(), field.id()) {
    if let Some(expr) = cx.tables().rust_attrs().default(field.id()) {
      model.set_default(FieldDefault::new(DefaultSource::Value(expr.clone())));
    } else if let Some(value_id) = field.default() {
      if let Some(lowered) = values::lower(cx, owner.id(), value_id, &rt) {
        // Whether `new` is `const` is `kinds::ctor`'s answer, from a second copy of the lowering's
        // rules: the two are to be merged. Until then, an answer more hopeful than the lowering is
        // refused, since the output would not compile.
        if !lowered.constant && cx.tables().ctors().is_const(owner.id()) {
          report_const_mismatch(cx, value_id);
        }
        model.set_default(FieldDefault::new(DefaultSource::Value(lowered.expr)));
      } else {
        let at = cx.model().value(value_id).location();
        cx.lose(at, "the Rust expression of this default");
      }
    } else if ctor::is_option_field(&rt) {
      model.push_ctor_role(
        CtorRole::new().with_init(Init::Value(parse_quote!(::core::option::Option::None))),
      );
    }
  }

  Some(model)
}

/// Reports `smear::codegen::model-error` at the default `value`, whose Rust expression is not
/// `const` though its owner's `new` was planned `const`.
fn report_const_mismatch(cx: &mut GenCx<'_, '_>, value: ValueId) {
  let kind = DiagnosticKind::ModelError;
  let at = cx.model().value(value).location();
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message("this default's Rust expression is not `const`, and `new` was planned `const`")
      .help("this is a defect of smear-codegen, whose two readings of the default disagree")
      .build(),
  );
}

#[cfg(test)]
mod tests;
