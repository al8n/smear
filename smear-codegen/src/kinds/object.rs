//! Objects and non-`@oneOf` input objects (design §7.1, §7.2, §7.10).

use smear_compiler::graphqlx::{Def, IdRange, Member, MemberId};
use syn::parse_quote;
use vitrina_codegen::{
  ClearSpec, CommonOptions, CtorRole, DefaultSource, Families, Family, FieldDefault, FieldIdent,
  FieldModel, FieldShape, GetterSpec, Init, IntoSpec, ItemModel, MapShape, MaybeSetSpec,
  MaybeWithSpec, MutSpec, OptionShape, RefMutSpec, RefSpec, SetIfSpec, SetShape, SetterSpec,
  StructModel, StructShape, TakeSpec, ToggleSpec, UpdateSpec, VecShape, ViewImpl, WithIfSpec,
  WithSpec, WithoutSpec,
};

use crate::{
  GenCx, Generator, Item, Items, Role, Shape,
  docs::rustdoc,
  kinds::{camel_allow_attr, check_implements, ctor, deprecated_attr},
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
  for member_id in members {
    let member = cx.model().member(member_id);
    if let Some(field) = g.field(cx, def, member) {
      model.push_field(field);
      member_ids.push(member_id);
    }
  }

  if let Some(phantom) = crate::types::generics::build_phantom_field(cx, def) {
    model.push_field(phantom);
  }

  model.push_ctor(ctor::build_new(
    cx.model(),
    cx.tables().rust_attrs(),
    cx.tables().ctors(),
    def,
    &ident,
    &member_ids,
  ));

  Items::new().with(Item::model(def.location(), ItemModel::Struct(model)))
}

/// The base's `Generator::field` implementation (design §7.1, §7.2, §7.10; plan §1 row 18).
pub(crate) fn default_field<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  _owner: Def<'_>,
  field: Member<'_>,
) -> Option<FieldModel> {
  let ident = cx.tables().member_name(field.id()).cloned()?;
  let rt = cx.field_type(field.id()).cloned()?;
  let plan = cx.tables().claims().plan(field.id()).cloned()?;

  let shape = match rt.shape() {
    Shape::Plain | Shape::Bool => FieldShape::Plain,
    Shape::Option { inner } => FieldShape::Option(OptionShape::new().with_inner(inner.clone())),
    Shape::Vec { element } => {
      let mut vs = VecShape::new().with_element(element.clone());
      if let Some(singular) = plan.singular() {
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
      if let Some(singular) = plan.singular() {
        ms.set_singular(singular.clone());
      }
      FieldShape::Map(ms)
    }
    Shape::Set { member } => {
      let mut ss = SetShape::new();
      if let Some(member) = member {
        ss.set_member(member.clone());
      }
      if let Some(singular) = plan.singular() {
        ss.set_singular(singular.clone());
      }
      FieldShape::Members(ss)
    }
  };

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
      if let Some(lowered) = values::lower(cx, value_id, &rt) {
        model.set_default(FieldDefault::new(DefaultSource::Value(lowered.expr)));
      }
    } else if ctor::is_option_field(&rt) {
      model.push_ctor_role(
        CtorRole::new().with_init(Init::Value(parse_quote!(::core::option::Option::None))),
      );
    }
  }

  Some(model)
}

#[cfg(test)]
mod tests;
