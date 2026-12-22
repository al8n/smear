use std::collections::BTreeSet;

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace, schema};
use syn::{Ident, ImplItem, Item, Type, parse_quote};
use tokora::diagnostic::{Diagnose, Severity};
use vitrina_codegen::{
  ClearSpec, CommonOptions, DefaultConstSpec, DefaultFnSpec, DefaultSource, Families, Family,
  FieldDefault, FieldIdent, FieldModel, FieldShape, GetterSpec, IntoSpec, MapRow, MapShape,
  MaybeSetSpec, MaybeWithSpec, MutSpec, OptionShape, RefMutSpec, RefSpec, SetIfSpec, SetRow,
  SetShape, SetterSpec, StructModel, StructShape, TakeSpec, ToggleSpec, UpdateSpec, VecKey,
  VecShape, WithIfSpec, WithSpec, WithoutSpec,
};

use super::{default_const_name, default_fn_name, field_method_name, field_stem, names};
use crate::{
  CodegenOptions, DiagnosticKind, Shape,
  test_support::{analyze, analyze_with_base, begin},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn field_id(model: &Model, owner: &str, name: &str) -> MemberId {
  let def = model.def(def_id(model, owner));
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

/// Emits a one-field struct through vitrina-codegen with every family for `shape` on, returning
/// the inherent method names parsed from the output.
fn vitrina_method_names(
  field_ident: Ident,
  field_ty: Type,
  shape: &Shape,
  singular: Option<&Ident>,
) -> BTreeSet<String> {
  let mut families = Families::new();
  families
    .push_getter(GetterSpec::new())
    .push_mut(MutSpec::new())
    .push_ref(RefSpec::new())
    .push_ref_mut(RefMutSpec::new())
    .push_into(IntoSpec::new())
    .push_setter(SetterSpec::new())
    .push_with(WithSpec::new())
    .push_clear(ClearSpec::new())
    .push_update(UpdateSpec::new())
    .push_without(WithoutSpec::new())
    .push_take(TakeSpec::new());

  let vitrina_shape = match shape {
    Shape::Plain => FieldShape::Plain,
    Shape::Bool => {
      families
        .push_toggle(ToggleSpec::new())
        .push_set_if(SetIfSpec::new())
        .push_with_if(WithIfSpec::new());
      FieldShape::Plain
    }
    Shape::Option { inner } => {
      families
        .push_maybe_set(MaybeSetSpec::new())
        .push_maybe_with(MaybeWithSpec::new());
      FieldShape::Option(OptionShape::new().with_inner(inner.clone()))
    }
    Shape::Presence { .. } => {
      // To vitrina the field is plain, and each of the two is one more entry of a setter's family.
      let stem = field_stem(&field_ident);
      let named = |family| {
        let name = field_method_name(&stem, family, None).expect("a name");
        CommonOptions::new().with_name(Ident::new(&name, Span::call_site()))
      };
      families
        .push_setter(SetterSpec::new().with_common(named(Family::MaybeSet)))
        .push_with(WithSpec::new().with_common(named(Family::MaybeWith)));
      FieldShape::Plain
    }
    Shape::Vec { element } => {
      for key in VecKey::ALL {
        if key.needs_singular() && singular.is_none() {
          continue;
        }
        families.vec_mut().row_mut(key).set_enabled(true);
      }
      let mut vs = VecShape::new().with_element(element.clone());
      if let Some(item) = singular {
        vs.set_singular(item.clone());
      }
      FieldShape::Vec(vs)
    }
    Shape::Map { key, value } => {
      for &row in MapRow::ALL {
        if row.needs_singular() && singular.is_none() {
          continue;
        }
        families.map_mut().row_mut(row).set_enabled(true);
      }
      let mut ms = MapShape::new();
      if let Some(key) = key {
        ms.set_key(key.clone());
      }
      if let Some(value) = value {
        ms.set_value(value.clone());
      }
      if let Some(item) = singular {
        ms.set_singular(item.clone());
      }
      FieldShape::Map(ms)
    }
    Shape::Set { member } => {
      for &row in SetRow::ALL {
        if row.needs_singular() && singular.is_none() {
          continue;
        }
        families.members_mut().row_mut(row).set_enabled(true);
      }
      let mut ss = SetShape::new();
      if let Some(member) = member {
        ss.set_member(member.clone());
      }
      if let Some(item) = singular {
        ss.set_singular(item.clone());
      }
      FieldShape::Members(ss)
    }
  };

  let field = FieldModel::new(FieldIdent::Named(field_ident), field_ty)
    .with_shape(vitrina_shape)
    .with_families(families);
  let model = StructModel::new(Ident::new("Sample", Span::call_site()), StructShape::Named)
    .with_vis(parse_quote!(pub))
    .with_field(field);
  let tokens = model.emit_item().expect("vitrina emits sample struct");
  let file: syn::File = syn::parse2(tokens).expect("emitted tokens parse");

  let mut emitted = BTreeSet::new();
  for item in &file.items {
    if let Item::Impl(imp) = item
      && imp.trait_.is_none()
    {
      for member in &imp.items {
        if let ImplItem::Fn(func) = member {
          emitted.insert(func.sig.ident.to_string());
        }
      }
    }
  }
  emitted
}

#[test]
fn the_base_names_every_method_as_vitrina_does() {
  let tag = Ident::new("tag", Span::call_site());
  let score = Ident::new("score", Span::call_site());
  let cases: Vec<(&str, Ident, Type, Shape, Option<&Ident>)> = vec![
    (
      "plain",
      Ident::new("count", Span::call_site()),
      parse_quote!(::core::primitive::i32),
      Shape::Plain,
      None,
    ),
    (
      "bool",
      Ident::new("active", Span::call_site()),
      parse_quote!(::core::primitive::bool),
      Shape::Bool,
      None,
    ),
    (
      "option",
      Ident::new("title", Span::call_site()),
      parse_quote!(::core::option::Option<::core::primitive::i32>),
      Shape::Option {
        inner: parse_quote!(::core::primitive::i32),
      },
      None,
    ),
    (
      "presence",
      Ident::new("bio", Span::call_site()),
      parse_quote!(::vitrina::Presence<::core::primitive::i32>),
      Shape::Presence {
        inner: parse_quote!(::core::primitive::i32),
      },
      None,
    ),
    (
      "vec without singular",
      Ident::new("items", Span::call_site()),
      parse_quote!(::std::vec::Vec<::core::primitive::i32>),
      Shape::Vec {
        element: parse_quote!(::core::primitive::i32),
      },
      None,
    ),
    (
      "vec with singular",
      Ident::new("tags", Span::call_site()),
      parse_quote!(::std::vec::Vec<::core::primitive::i32>),
      Shape::Vec {
        element: parse_quote!(::core::primitive::i32),
      },
      Some(&tag),
    ),
    (
      "map without singular",
      Ident::new("scores", Span::call_site()),
      parse_quote!(::std::collections::HashMap<::std::string::String, ::core::primitive::i32>),
      Shape::Map {
        key: Some(parse_quote!(::std::string::String)),
        value: Some(parse_quote!(::core::primitive::i32)),
      },
      None,
    ),
    (
      "map with singular",
      Ident::new("scores", Span::call_site()),
      parse_quote!(::std::collections::HashMap<::std::string::String, ::core::primitive::i32>),
      Shape::Map {
        key: Some(parse_quote!(::std::string::String)),
        value: Some(parse_quote!(::core::primitive::i32)),
      },
      Some(&score),
    ),
    (
      "set without singular",
      Ident::new("tags", Span::call_site()),
      parse_quote!(::std::collections::BTreeSet<::std::string::String>),
      Shape::Set {
        member: Some(parse_quote!(::std::string::String)),
      },
      None,
    ),
    (
      "set with singular",
      Ident::new("tags", Span::call_site()),
      parse_quote!(::std::collections::BTreeSet<::std::string::String>),
      Shape::Set {
        member: Some(parse_quote!(::std::string::String)),
      },
      Some(&tag),
    ),
  ];

  for (label, ident, ty, shape, singular) in cases {
    let stem = field_stem(&ident);
    let mirror: BTreeSet<String> = names(&stem, &shape, singular)
      .into_iter()
      .map(|(_, name)| name)
      .collect();
    let vitrina = vitrina_method_names(ident, ty, &shape, singular);
    assert_eq!(mirror, vitrina, "mismatch for {label}");
  }
}

#[test]
fn a_keyword_stem_takes_an_underscore() {
  let raw_type = Ident::new_raw("type", Span::call_site());
  let stem = field_stem(&raw_type);
  assert_eq!(stem, "type");
  assert_eq!(
    field_method_name(&stem, Family::Get, None).as_deref(),
    Some("type_")
  );
  assert_eq!(
    field_method_name(&stem, Family::Set, None).as_deref(),
    Some("set_type")
  );
  assert_eq!(
    field_method_name(&stem, Family::Mut, None).as_deref(),
    Some("type_mut")
  );

  // Confirm against vitrina's actual emission for `r#type`.
  let mirror: BTreeSet<String> = names(&stem, &Shape::Plain, None)
    .into_iter()
    .map(|(_, name)| name)
    .collect();
  let vitrina = vitrina_method_names(
    raw_type,
    parse_quote!(::core::primitive::i32),
    &Shape::Plain,
    None,
  );
  assert_eq!(mirror, vitrina);

  // Rust 2024 `gen` keyword takes a trailing underscore as well.
  let raw_gen = Ident::new_raw("gen", Span::call_site());
  let gen_stem = field_stem(&raw_gen);
  assert_eq!(
    field_method_name(&gen_stem, Family::Get, None).as_deref(),
    Some("gen_")
  );
  assert_eq!(
    field_method_name(&gen_stem, Family::Set, None).as_deref(),
    Some("set_gen")
  );
}

#[test]
fn claims_go_item_then_getters_then_the_rest() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Doc {\n\
       new: Int!\n\
       name: String!\n\
       set_name: String!\n\
       items: [Int!]!\n\
       items_len: Int!\n\
     }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  let model = analysis.model();
  let claims = tables.claims();

  let new_field = field_id(model, "^::app::Doc", "new");
  let name_field = field_id(model, "^::app::Doc", "name");
  let set_name_field = field_id(model, "^::app::Doc", "set_name");
  let items_field = field_id(model, "^::app::Doc", "items");
  let items_len_field = field_id(model, "^::app::Doc", "items_len");

  // Phase 1: `new` constructor beats field `new`'s getter.
  let new_plan = claims.plan(new_field).expect("plan for `new`");
  assert!(!new_plan.has(Family::Get));
  assert!(new_plan.is_skipped(Family::Get));
  assert!(new_plan.has(Family::Set));

  // Phase 2: `set_name`'s getter beats `name`'s setter.
  let name_plan = claims.plan(name_field).expect("plan for `name`");
  assert!(name_plan.has(Family::Get));
  assert!(!name_plan.has(Family::Set));
  assert!(name_plan.is_skipped(Family::Set));
  assert!(
    claims
      .plan(set_name_field)
      .expect("set_name")
      .has(Family::Get)
  );

  // Phase 2: `items_len`'s getter beats `items`' `len` row.
  let items_plan = claims.plan(items_field).expect("plan for `items`");
  assert!(items_plan.has(Family::Get));
  assert!(!items_plan.has(Family::Vec(VecKey::Len)));
  assert!(items_plan.is_skipped(Family::Vec(VecKey::Len)));
  assert!(
    claims
      .plan(items_len_field)
      .expect("items_len")
      .has(Family::Get)
  );

  // Every drop is a `method-dropped` warning at its field, naming who kept the name.
  let dropped: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::MethodDropped.code())
    .collect();
  assert_eq!(dropped.len(), 3, "{reported:#?}");
  assert!(dropped.iter().all(|d| d.severity() == Severity::Warning));

  let name_drop = dropped
    .iter()
    .find(|d| d.primary() == model.member(name_field).location())
    .expect("warning at `name`");
  assert!(name_drop.to_string().contains("set_name"), "{name_drop}");
  let items_drop = dropped
    .iter()
    .find(|d| d.primary() == model.member(items_field).location())
    .expect("warning at `items`");
  assert!(items_drop.to_string().contains("items_len"), "{items_drop}");
  let new_drop = dropped
    .iter()
    .find(|d| d.primary() == model.member(new_field).location())
    .expect("warning at `new`");
  assert!(new_drop.to_string().contains("new"), "{new_drop}");
}

#[test]
fn the_escape_recovers_a_dropped_method() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type Doc {\n\
         new: Int! @rust(name: \"is_new\")\n\
         name: String!\n\
         set_name: String! @rust(name: \"assigned_name\")\n\
         items: [Int!]!\n\
         items_len: Int! @rust(name: \"explicit_len\")\n\
       }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let claims = tables.claims();
  assert!(
    claims
      .plan(field_id(model, "^::app::Doc", "new"))
      .unwrap()
      .has(Family::Get)
  );
  assert!(
    claims
      .plan(field_id(model, "^::app::Doc", "name"))
      .unwrap()
      .has(Family::Set)
  );
  assert!(
    claims
      .plan(field_id(model, "^::app::Doc", "items"))
      .unwrap()
      .has(Family::Vec(VecKey::Len))
  );
}

#[test]
fn the_default_names_are_vitrinas() {
  let stem = "first_Name2";
  let default = FieldDefault::new(DefaultSource::Default)
    .with_func(DefaultFnSpec::new())
    .with_constant(DefaultConstSpec::new());
  let mut field = FieldModel::new(
    FieldIdent::Named(Ident::new(stem, Span::call_site())),
    parse_quote!(u8),
  );
  field.set_default(default);
  let mut model = StructModel::new(Ident::new("S", Span::call_site()), StructShape::Named);
  model.push_field(field);
  let sources = model.default_sources(0).expect("a function and a constant");
  let compact = |tokens: Option<&proc_macro2::TokenStream>| {
    tokens.map(|tokens| tokens.to_string().replace(' ', ""))
  };
  assert_eq!(
    compact(sources.function()),
    Some(format!("Self::{}", default_fn_name(stem)))
  );
  assert_eq!(
    compact(sources.constant()),
    Some(format!("Self::{}", default_const_name(stem)))
  );
}
