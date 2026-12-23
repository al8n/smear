//! Objects and non-`@oneOf` input objects (design §7.1, §7.2, §7.10).

use proc_macro2::Span;
use smear_compiler::graphqlx::{Def, Member, MemberId};
use syn::{Ident, Path, Type, Visibility, ext::IdentExt, parse_quote};
use vitrina_codegen::{
  ClearSpec, CommonOptions, Conversion, CtorRole, DefaultConstSpec, DefaultFnSpec, DefaultMode,
  DefaultModel, DefaultSource, Families, Family, FieldDefault, FieldIdent, FieldModel, FieldShape,
  FnConversion, GetterSpec, Init, IntoSpec, ItemModel, MapShape, MaybeSetSpec, MaybeWithSpec,
  MutSpec, OptionShape, RefMutSpec, RefSpec, SetIfSpec, SetShape, SetterSpec, StructModel,
  StructShape, TakeSpec, ToggleSpec, UpdateSpec, VecShape, ViewImpl, WithIfSpec, WithSpec,
  WithoutSpec,
};

use crate::{
  GenCx, Generator, Item, Items, Role, Shape,
  docs::{of_definition, rustdoc},
  kinds::{
    camel_allow_attr, check_implements,
    ctor::{self, Start},
    deprecated_attr,
    families::FieldPlan,
    has_packvec_key,
    interface::{Kept, implementations, marks_elsewhere},
    interior_mutable_allow_attr, mutable_key_allow_attr, needs_snake_allow, presence_serde_attr,
    serde, snake_allow_attr,
  },
  names::methods,
  options::DeriveKind,
  outline::Whose,
  types::views::record,
  values,
};

/// The base's `Generator::object` implementation (design §7.1).
pub(crate) fn default_object<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  build_struct(cx, g, def)
}

/// The base's `Generator::input_object` implementation for non-`@oneOf` input objects (design
/// §7.1).
pub(crate) fn default_input_object<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Items {
  build_struct(cx, g, def)
}

/// Assembles a `StructModel` for `def` of the members its item has.
fn build_struct<G: Generator + ?Sized>(cx: &mut GenCx<'_, '_>, g: &G, def: Def<'_>) -> Items {
  check_implements(cx, def, false);
  crate::types::generics::check_bounds(cx, def);
  let Some(ident) = cx.rust_name(def.id()).cloned() else {
    return Items::new();
  };

  let docs = of_definition(cx, def, None);
  let camel_allow = cx.tables().names().camel_allow(def.id());
  let mut model = named_struct(cx, ident, docs, camel_allow);
  let generics = crate::types::generics::build_generics(cx, def);
  if !generics.params.is_empty() {
    model.set_generics(generics);
  }

  let members = cx.tables().outline().members(def.id());
  let whose = Whose::Def(def.id());
  let (model, kept) = with_members(cx, whose, model, members, |cx, member| {
    g.field(cx, def, member)
  });

  let mut items = Items::new().with(Item::model(def.location(), ItemModel::Struct(model)));
  let implemented = implementations(cx, def, &kept).into_iter();
  for item in implemented.chain(marks_elsewhere(cx, def)) {
    items.push(item);
  }
  items
}

/// The struct `ident` with no field yet, as each struct of the base begins.
pub(crate) fn named_struct(
  cx: &GenCx<'_, '_>,
  ident: Ident,
  docs: Vec<String>,
  camel_allow: bool,
) -> StructModel {
  let mut model = StructModel::new(ident, StructShape::Named)
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives_of(DeriveKind::Struct))
    .with_view_impl(ViewImpl::ByRef);
  model.set_docs(docs);
  if camel_allow {
    model.push_item_attr(camel_allow_attr());
  }
  model
}

/// `model`, `whose` struct, with the field that `field` answers for each of `members`, and what follows from
/// them: the attributes, `Default` and `new`. Beside it the fields that were kept.
pub(crate) fn with_members(
  cx: &mut GenCx<'_, '_>,
  whose: Whose,
  mut model: StructModel,
  members: &[MemberId],
  mut field: impl FnMut(&mut GenCx<'_, '_>, Member<'_>) -> Option<FieldModel>,
) -> (StructModel, Kept) {
  let mut member_ids = Vec::new();
  let mut kept = Kept::new();
  let mut need_snake_allow = false;
  let mut need_mutable_key_allow = false;
  for &member_id in members {
    let member = cx.model().member(member_id);
    if let Some(field) = field(cx, member) {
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
      if let FieldIdent::Named(name) = field.ident() {
        kept.insert(member_id, (name.clone(), field.ty().clone()));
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
  // The struct of a field's arguments has no type parameter, and serde beside it was refused.
  if let Whose::Def(def) = whose {
    let def = cx.model().def(def);
    for attr in serde::item_attrs(cx, def) {
      model.push_item_attr(attr);
    }
    if let Some(mut phantom) = crate::types::generics::build_phantom_field(cx, def) {
      if serde::switched(cx.options()).is_some() {
        phantom.push_attr(serde::skip());
      }
      model.push_field(phantom);
    }
    serde::fields(cx, def, &mut model, &member_ids);
  }

  let has_init_value = model.fields().iter().any(|field| {
    field
      .ctor_roles()
      .iter()
      .any(|role| matches!(role.init(), Some(Init::Value(_))))
  });
  let own_default = has_own_default(cx, whose);
  let ctors = cx.tables().ctors();
  // A field whose default was refused, which was reported, is a parameter of `new` too.
  let delegated = own_default
    && !member_ids.iter().any(|&member| {
      ctors.start(member) == Some(Start::Param) || matches!(ctors.default(member), Some(Err(_)))
    });
  if own_default {
    let mode = if delegated {
      DefaultMode::Delegate(Ident::new("new", Span::call_site()))
    } else {
      DefaultMode::Fields
    };
    model.set_default(DefaultModel::new().with_mode(mode));
  }
  let ident = model.ident().clone();
  let (ctor_model, item_too_many_args) = ctor::build_new(
    cx.model(),
    cx.tables(),
    &ident,
    &member_ids,
    has_init_value,
    delegated,
  );
  if item_too_many_args {
    model.push_item_attr(parse_quote!(#[allow(clippy::too_many_arguments)]));
  }
  model.push_ctor(ctor_model);
  (model, kept)
}

/// Whether `whose` struct gets an `impl Default` of the schema's. A derive of `Default` is one already,
/// and two are E0119.
fn has_own_default(cx: &GenCx<'_, '_>, whose: Whose) -> bool {
  cx.tables().defaultable().has_struct(whose)
    && !derives_default(&cx.options().derives_of(DeriveKind::Struct))
}

/// Whether `derives` hold `Default`, by the last segment of a path.
pub(crate) fn derives_default(derives: &[Path]) -> bool {
  derives.iter().any(|path| {
    path
      .segments
      .last()
      .is_some_and(|segment| segment.ident == "Default")
  })
}

#[inline(never)]
fn build_field_shape(shape: &Shape, singular: Option<&syn::Ident>) -> FieldShape {
  match shape {
    Shape::Plain | Shape::Bool | Shape::Presence { .. } => FieldShape::Plain,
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

/// What the setters of a `Presence` field are built from. vitrina has no shape for one: to it the
/// field is plain, and its `set_x` and `maybe_set_x` are two entries of the one family `set`, as its
/// `with_x` and `maybe_with_x` are of `with`.
struct PresenceSetters<'a> {
  /// The type of the value.
  inner: &'a Type,
  /// The path to vitrina's runtime.
  vitrina: Path,
  /// The field's stem.
  stem: String,
}

impl PresenceSetters<'_> {
  /// What makes the field of the value `set_x` and `with_x` take.
  fn value(&self) -> Conversion {
    let vitrina = &self.vitrina;
    let func = FnConversion::new(parse_quote!(#vitrina::Presence::Value));
    Conversion::from(func.with_ty(self.inner.clone()))
  }

  /// `common`, for the entry of `clear`, `without` or `take`, with its doc: each leaves the field
  /// absent, which is not to write its null.
  fn absent(&self, family: Family, mut common: CommonOptions) -> CommonOptions {
    let stem = &self.stem;
    common.set_doc(match family {
      Family::Without => {
        format!("Leaves `{stem}` out: absent, not null, and returns `self`.")
      }
      Family::Take => format!("Takes `{stem}` out and leaves it absent."),
      _ => format!("Leaves `{stem}` out: absent, not null."),
    });
    common
  }

  /// The options of `maybe_set_x` or `maybe_with_x`, which takes the field's own type.
  fn whole(&self, family: Family, is_const: bool) -> CommonOptions {
    let stem = &self.stem;
    let mut common = CommonOptions::new();
    if let Some(name) = methods::field_method_name(stem, family, None) {
      common.set_name(Ident::new(&name, Span::call_site()));
    }
    if is_const {
      common.set_constness(true);
    }
    common.set_doc(if family == Family::MaybeWith {
      format!("Sets `{stem}` to `value`: absent, null or a value, and returns `self`.")
    } else {
      format!("Sets `{stem}` to `value`: absent, null or a value.")
    });
    common
  }
}

#[inline(never)]
fn build_families(
  rt: &crate::RustType,
  plan: &crate::kinds::families::FieldPlan,
  presence: Option<&PresenceSetters<'_>>,
) -> Families {
  let mut families = Families::new();
  for &skipped in plan.skipped() {
    // vitrina refuses a skip of a family that has an entry, and the other method of the pair is
    // one. A plain field gets none of the four by itself, so leaving the entry out drops it.
    let paired = matches!(
      skipped,
      Family::Set | Family::With | Family::MaybeSet | Family::MaybeWith
    );
    if !(paired && presence.is_some()) {
      families.push_skip(skipped);
    }
  }

  let role_common = |is_const: bool| CommonOptions::new().with_constness(is_const);
  let mutator_common = |is_const: bool| {
    let mut common = CommonOptions::new();
    if is_const {
      common.set_constness(true);
    }
    common
  };

  // The options of an entry that clears the field, which a `Presence` documents in its own words.
  let clearing = |family: Family, common: CommonOptions| match presence {
    Some(presence) => presence.absent(family, common),
    None => common,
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
        let mut setter = SetterSpec::new().with_common(mutator_common(is_const));
        if let Some(presence) = presence {
          setter.set_conversion(presence.value());
        }
        families.push_setter(setter);
      }
      Family::With => {
        let mut with = WithSpec::new().with_common(mutator_common(is_const));
        if let Some(presence) = presence {
          with.set_conversion(presence.value());
        }
        families.push_with(with);
      }
      Family::Clear => {
        let common = clearing(family, mutator_common(is_const));
        families.push_clear(ClearSpec::new().with_common(common));
      }
      Family::Update => {
        families.push_update(UpdateSpec::new());
      }
      Family::MaybeSet => match presence {
        Some(presence) => {
          let common = presence.whole(family, is_const);
          families.push_setter(SetterSpec::new().with_common(common));
        }
        None => {
          families.push_maybe_set(MaybeSetSpec::new().with_common(mutator_common(is_const)));
        }
      },
      Family::MaybeWith => match presence {
        Some(presence) => {
          let common = presence.whole(family, is_const);
          families.push_with(WithSpec::new().with_common(common));
        }
        None => {
          families.push_maybe_with(MaybeWithSpec::new().with_common(mutator_common(is_const)));
        }
      },
      Family::Without => {
        let common = clearing(family, mutator_common(is_const));
        families.push_without(WithoutSpec::new().with_common(common));
      }
      Family::Take => {
        let common = clearing(family, CommonOptions::new());
        families.push_take(TakeSpec::new().with_common(common));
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

/// The base's `Generator::field` implementation (design §7.1, §7.2, §7.10; plan §1 row 18). An argument
/// is a field of the struct of its field's arguments, and not of its owner's.
#[inline(never)]
pub(crate) fn default_field<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  _owner: Def<'_>,
  field: Member<'_>,
) -> Option<FieldModel> {
  let whose = Whose::of(field);
  let ident = cx.tables().member_name(field.id()).cloned()?;
  let ident_stem = methods::field_stem(&ident);
  let rt = cx.tables().field_type(field.id())?;
  let plan = cx.tables().claims().plan(field.id())?;

  let shape = build_field_shape(rt.shape(), plan.singular());
  let presence = match rt.shape() {
    Shape::Presence { inner } => Some(PresenceSetters {
      inner,
      vitrina: cx.options().vitrina(),
      stem: methods::field_stem(&ident),
    }),
    _ => None,
  };
  let families = build_families(rt, plan, presence.as_ref());

  let mut model = FieldModel::new(FieldIdent::Named(ident), rt.ty().clone())
    .with_shape(shape)
    .with_families(families);

  if let Some(desc) = field.description() {
    model.set_docs(rustdoc(desc.text()));
  }
  if let Some(attr) = deprecated_attr(cx.model(), field) {
    model.push_attr(attr);
  }
  // What `TypeFacts` states for every field of the type.
  if let Some(info) = record(&cx.render(), cx.tables().facts(), rt.lower()) {
    for attr in info.field_attrs() {
      model.push_attr(attr.clone());
    }
  }
  if let Some(presence) = &presence
    && cx.tables().derives_serde()
  {
    model.push_attr(presence_serde_attr(&presence.vitrina));
  }

  let ctors = cx.tables().ctors();
  match ctors.start(field.id()) {
    None => {}
    // It stays a parameter: what its type is worth is `Default`'s to say, and not `new`'s.
    Some(Start::Param) => {
      if has_own_default(cx, whose)
        && let Some(ty) = field.ty()
      {
        let ty = cx.model().type_expr(ty).ty();
        match values::type_default(cx, ty, rt, field.location()) {
          Ok(lowered) => {
            let source = DefaultSource::Value(lowered.expr().clone());
            model.set_default(FieldDefault::new(source));
            model.push_ctor_role(CtorRole::new().with_arg(true));
          }
          Err(refused) => cx.refuse(&refused, field.location()),
        }
      }
    }
    Some(Start::Empty) => {
      model.push_ctor_role(
        CtorRole::new().with_init(Init::Value(parse_quote!(::core::option::Option::None))),
      );
    }
    Some(Start::Absent) => {
      let vitrina = cx.options().vitrina();
      model.push_ctor_role(
        CtorRole::new().with_init(Init::Value(parse_quote!(#vitrina::Presence::Absent))),
      );
    }
    Some(Start::Rust) => {
      if let Some(expr) = cx.tables().rust_attrs().default(field.id()) {
        let default = FieldDefault::new(DefaultSource::Value(expr.clone()));
        let default = with_helpers(default, plan, false, rt.ty());
        model.set_default(for_serde(cx, whose, default, plan, &ident_stem, false));
      }
    }
    Some(Start::Schema(value)) => match ctors.default(field.id()) {
      Some(Ok(lowered)) => {
        let default = FieldDefault::new(DefaultSource::Value(lowered.expr().clone()));
        let constant = ctors.starts_const(field.id());
        let default = with_helpers(default, plan, constant, rt.ty());
        model.set_default(for_serde(cx, whose, default, plan, &ident_stem, constant));
      }
      Some(Err(refused)) => cx.refuse(refused, cx.model().value(value).location()),
      None => cx.lose(
        cx.model().value(value).location(),
        "the Rust expression of this default",
      ),
    },
  }

  Some(model)
}

/// `default`, with the function serde's derive calls for a missing field of `whose` struct, when that
/// holds what a client writes and the field has no public one: `__default_<field>`, private.
fn for_serde(
  cx: &GenCx<'_, '_>,
  whose: Whose,
  mut default: FieldDefault,
  plan: &FieldPlan,
  stem: &str,
  constant: bool,
) -> FieldDefault {
  let called = serde::switched(cx.options()).is_some_and(|serde| serde.deserialize())
    && whose.is_input(cx.model());
  if called && !plan.default_fn() {
    let name = Ident::new(&format!("__default_{stem}"), Span::call_site());
    let common = CommonOptions::new()
      .with_name(name)
      .with_vis(Visibility::Inherited)
      .with_constness(constant);
    default = default.with_func(DefaultFnSpec::new().with_common(common));
  }
  default
}

/// `default`, with the public function and constant that `plan` claimed names for: a `const fn`
/// and a constant only when the expression is `const`, as `constant` says. vitrina's `new` then
/// calls one of them, so the value has one source.
fn with_helpers(
  mut default: FieldDefault,
  plan: &FieldPlan,
  constant: bool,
  ty: &Type,
) -> FieldDefault {
  let public = || CommonOptions::new().with_vis(parse_quote!(pub));
  if plan.default_fn() {
    let common = public().with_constness(constant);
    default = default.with_func(DefaultFnSpec::new().with_common(common));
  }
  if constant && plan.default_const() {
    let mut common = public();
    if let Some(attr) = interior_mutable_allow_attr(ty) {
      common.push_attr(attr);
    }
    default = default.with_constant(DefaultConstSpec::new().with_common(common));
  }
  default
}

#[cfg(test)]
mod tests;
