//! Interfaces: the trait, its extension trait and its value enum, and the impls of an object.

use std::{collections::BTreeMap, rc::Rc};

use proc_macro2::TokenStream;
use quote::quote;
use smear_compiler::graphqlx::{
  Def, DefId, DefKind, Diagnostic, MemberId, Origin, TypeExprId, TypeParam,
};
use syn::{Attribute, Expr, Ident, Path, Type, ext::IdentExt, parse_quote};
use vitrina_codegen::{EnumModel, ItemModel, VariantModel, ViewImpl};

use crate::{
  DiagnosticKind, GenCx, Item, Items,
  docs::{attribute, of_definition, rustdoc},
  interfaces::{
    Entry, Instance,
    getters::{Getter, answer, read},
    listed,
    marked::{self, Pair, Which},
    meet::{Meet, meet},
  },
  kinds::{
    camel_allow_attr, check_implements, default_impl, deprecated_attr, has_packvec_key,
    is_deprecated, mutable_key_allow_attr, needs_snake_allow, object::derives_default, serde,
    snake_allow_attr, value_enum::add_families,
  },
  names::{TYPENAME, is_camel_case},
  options::DeriveKind,
  rust_type::Lower,
  tree,
  types::{
    Reader,
    generics::{camel_params, check_bounds, declare, has_trait_bound},
    impls::Impls,
  },
  values::substitute_lower,
  walk::{Disposition, Kind},
};

/// The fields of a struct as its hooks left them, by the member each is: its name and its type.
pub(crate) type Kept = BTreeMap<MemberId, (Ident, Type)>;

/// The trait `Typename`, which stands once in the tree's root.
pub(crate) fn typename_trait(cx: &GenCx<'_, '_>) -> Item {
  let model = cx.model();
  let name = Ident::new(TYPENAME, proc_macro2::Span::call_site());
  let docs =
    ["The name of an object type, asked of a value of it or of any trait object."].map(attribute);
  let method = ["The name of this value's object type in the schema."].map(attribute);
  Item::syn(
    tree::package_source(model, model.root_package()),
    parse_quote! {
      #(#docs)*
      pub trait #name {
        #(#method)*
        fn typename(&self) -> &'static ::core::primitive::str;
      }
    },
  )
}

/// The base's interface: its trait; the extension trait, when the options ask for one; and the value
/// enum of each of its instances that has one, with the impls that make it an implementor.
pub(crate) fn default_interface(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
  check_implements(cx, def, false);
  check_bounds(cx, def);
  let (model, tables, id) = (cx.model(), cx.tables(), def.id());
  if let Some(listers) = tables.interfaces().listers(id) {
    return marker(cx, def, listers);
  }
  let (Some(ident), Some(typename), Some(path), Some(generics)) = (
    cx.rust_name(id).cloned(),
    cx.typename_path(),
    cx.path_to(id),
    declare(tables, &cx.render(), def, true),
  ) else {
    return Items::new();
  };
  let clause = &generics.where_clause;

  let entries = tables.interfaces().entries(id);
  let render = cx.render();
  let supers = entries
    .iter()
    .filter_map(|entry| tables.trait_at(&render, entry.interface, entry.at));
  let supers: Vec<Path> = [typename].into_iter().chain(supers).collect();
  let mut methods: Vec<TokenStream> = Vec::new();
  let mut attrs: Vec<Attribute> = lines(of_definition(cx, def, None));
  if tables.names().camel_allow(id) {
    attrs.push(camel_allow_attr());
  }
  let getters = tables.getters(id);
  if getters
    .iter()
    .any(|getter| needs_snake_allow(&getter.method.to_string()))
  {
    attrs.push(snake_allow_attr());
  }
  // clippy reads the signatures that a trait declares, and not those of an impl of it.
  if getters
    .iter()
    .any(|getter| cx.field_type(getter.field).is_some_and(has_packvec_key))
  {
    attrs.push(mutable_key_allow_attr());
  }
  for getter in getters.iter() {
    let Ok(answer) = answer(tables, &cx.render(), getter.field, &[]) else {
      continue;
    };
    let member = model.member(getter.field);
    let docs = member.description().map(|text| rustdoc(text.text()));
    let docs = lines(docs.unwrap_or_default());
    let deprecated = deprecated_attr(model, member);
    let (method, ty) = (&getter.method, &answer.ty);
    methods.push(quote!(#(#docs)* #deprecated fn #method(&self) -> #ty;));
  }
  let at = def.location();
  let mut items = Items::new().with(Item::syn(
    at,
    parse_quote! {
      #(#attrs)*
      pub trait #ident #generics: #(#supers)+* #clause { #(#methods)* }
    },
  ));

  if let Some(ext) = tables.names().ext(id) {
    let docs = lines(vec![format!(
      "What every object that implements `{}` has and no trait object can carry.",
      def.name()
    )]);
    let camel = camel(ext).or_else(|| camel_params(tables.names(), def));
    let (_, applied, _) = generics.split_for_impl();
    let value: Option<TokenStream> = tables.interfaces().ext_has_value(id).then(|| {
      let of = attribute("The enum that holds any object that implements the interface.");
      let into = attribute("This object, as a value of that enum.");
      quote! {
        #of
        type Value;
        #into
        fn into_value(self) -> Self::Value where Self: ::core::marker::Sized;
      }
    });
    let name = attribute("The name of the object type in the schema.");
    items.push(Item::syn(
      at,
      parse_quote! {
        #(#docs)*
        #camel
        pub trait #ext #generics: #path #applied #clause {
          #name
          const TYPENAME: &'static ::core::primitive::str;
          #value
        }
      },
    ));
  }
  if serde::switched(cx.options()).is_some() {
    serde::check_implementors(cx, def);
  }
  let derived = derives_default(&cx.options().derives_of(DeriveKind::ValueEnum));
  for (at, instance) in tables.interfaces().enums(id) {
    let Some(value) = value_enum(cx, def, at, instance) else {
      cx.lose(def.location(), "a part of this interface's value enum");
      return items;
    };
    for item in value {
      items.push(item);
    }
    if !derived
      && let Some(path) = cx.render().value(id, at)
      && let Some(item) = default_impl(cx, def, at, &path)
    {
      items.push(item);
    }
  }
  for item in marks_elsewhere(cx, def) {
    items.push(item);
  }
  items
}

/// The trait of the marker `def`, and one empty impl for each Rust type whose definition is of
/// `listers`, those that list it: the item a definition has, an interface's being its value enum, and
/// the type a route holds one as.
fn marker(cx: &mut GenCx<'_, '_>, def: Def<'_>, listers: &[(DefId, TypeExprId)]) -> Items {
  let (model, tables, id, at) = (cx.model(), cx.tables(), def.id(), def.location());
  let (Some(ident), Some(trait_), Some(generics)) = (
    cx.rust_name(id).cloned(),
    cx.path_to(id),
    declare(tables, &cx.render(), def, true),
  ) else {
    return Items::new();
  };
  let mut attrs: Vec<Attribute> = lines(of_definition(cx, def, None));
  if tables.names().camel_allow(id) {
    attrs.push(camel_allow_attr());
  } else {
    attrs.extend(camel_params(tables.names(), def));
  }
  let supers: Vec<Path> = tables
    .interfaces()
    .entries(id)
    .iter()
    .filter_map(|entry| tables.trait_at(&cx.render(), entry.interface, entry.at))
    .collect();
  let colon = (!supers.is_empty()).then(|| quote!(:));
  let clause = &generics.where_clause;
  let mut items = Items::new().with(Item::syn(
    at,
    parse_quote! {
      #(#attrs)*
      pub trait #ident #generics #colon #(#supers)+* #clause {}
    },
  ));

  let render = cx.render();
  let routes = tables.routes().seen_by(Reader::Run);
  let takes_args = def.type_params().next().is_some();
  let mut pairs = Vec::new();
  let mut impls = Impls::new();
  for &(lister, entry) in listers {
    let of = model.def(lister);
    if of.origin() != Origin::User {
      cx.unsupported(
        model.type_expr(entry).location(),
        "a marker on a built-in type is not generated by this release",
      );
      continue;
    }
    match tables.disposition(lister) {
      Disposition::Emit(Kind::Object | Kind::InputObject { .. } | Kind::Enum | Kind::Union) => {
        impls.record_generated(lister);
      }
      Disposition::Emit(Kind::Interface) | Disposition::Extern(Kind::Interface) => {
        for value in cx.value_paths(lister) {
          impls.record_concrete(&parse_quote!(#value));
        }
      }
      // Its type parameters have no name in this tree.
      Disposition::Extern(Kind::Object | Kind::InputObject { .. } | Kind::Enum | Kind::Union) => {
        let generics = tables.generics();
        let bound = |param: TypeParam<'_>| generics.is_read_both_ways(lister, param.index());
        if of.type_params().any(bound) || has_trait_bound(model, of) {
          let message = "a marker on a generic item of another tree, one of whose parameters has a \
                         bound there, is not generated by this release";
          cx.unsupported(model.type_expr(entry).location(), message);
          continue;
        }
        if let Some(path) = cx.path_to(lister) {
          match of.type_params().count() {
            0 => impls.record_concrete(&parse_quote!(#path)),
            args => impls.record_path(path, args),
          }
        }
      }
      _ => {}
    }
    routes.record(of, &render, &mut impls);
    if takes_args {
      for which in [Which::Items, Which::InPlace] {
        pairs.extend(marked::pairs(tables, &render, lister, entry, which));
      }
    }
  }
  if takes_args {
    for item in marked::emit(cx, id, pairs) {
      items.push(Item::syn(at, item));
    }
    return items;
  }
  let body = TokenStream::new();
  for item in impls.emit(&render, tables, &trait_, &body) {
    items.push(Item::syn(at, item));
  }
  items
}

/// The impls that the item of `def`, which this run writes, has of the markers it lists that another tree
/// or another crate holds, whose own hook does not run here. An interface's items are its value enums.
pub(crate) fn marks_elsewhere(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
  let (tables, id) = (cx.tables(), def.id());
  let mut with_args: BTreeMap<DefId, Vec<Pair>> = BTreeMap::new();
  let mut items = Items::new();
  for entry in listed(cx.model(), def) {
    if !tables.interfaces().is_marker_elsewhere(entry.interface) {
      continue;
    }
    let marker = cx.model().def(entry.interface);
    if marker.type_params().next().is_some() {
      let pairs = marked::pairs(tables, &cx.render(), id, entry.at, Which::Items);
      with_args.entry(marker.id()).or_default().extend(pairs);
      continue;
    }
    let mut impls = Impls::new();
    if def.kind() != DefKind::Interface {
      impls.record_generated(id);
    } else {
      for value in cx.value_paths(id) {
        impls.record_concrete(&parse_quote!(#value));
      }
    }
    if let Some(trait_) = cx.path_to(entry.interface) {
      for item in impls.emit(&cx.render(), tables, &trait_, &TokenStream::new()) {
        items.push(Item::syn(def.location(), item));
      }
    }
  }
  for (marker, pairs) in with_args {
    for item in marked::emit(cx, marker, pairs) {
      items.push(Item::syn(def.location(), item));
    }
  }
  items
}

/// The value enum of `instance`, the one at `at` of the interface `def`, and its impls of `Typename`, of
/// the interface's trait, and of each one it lists. `None` when a name is missing, which was reported.
fn value_enum(cx: &GenCx<'_, '_>, def: Def<'_>, at: u32, instance: &Instance) -> Option<Items> {
  let (tables, id, origin) = (cx.tables(), def.id(), def.location());
  let ident = tables.names().value(id, at)?;
  let path = cx.render().value(id, at)?;
  let objects = instance.implementors.iter().map(|&(object, _)| object);
  let objects: Vec<DefId> = objects.collect();
  let variants: Vec<&Ident> = tables
    .names()
    .value_variants(id, at)
    .iter()
    .map(Option::as_ref)
    .collect::<Option<_>>()?;

  let note = format!(
    "A value of any object type that implements `{}`.",
    instance.written
  );
  let mut model = EnumModel::new(ident.clone())
    .with_vis(parse_quote!(pub))
    .with_crate_path(cx.options().vitrina())
    .with_derives(cx.options().derives_of(DeriveKind::ValueEnum))
    .with_view_impl(ViewImpl::ByRef)
    .with_item_attr(parse_quote!(#[allow(clippy::large_enum_variant)]))
    .with_docs(of_definition(cx, def, Some(&note)));
  if let Some(camel) = camel(ident) {
    model.push_item_attr(camel);
  }
  let tagged = serde::switched(cx.options()).is_some();
  if tagged {
    // The enum has no type parameter, whatever the interface has.
    if let Some(attr) = serde::crate_attr(cx) {
      model.push_item_attr(attr);
    }
    model.push_item_attr(serde::tag());
  }
  let plans = tables.claims().value_variants(id, at);
  for ((&object, &variant), plan) in objects.iter().zip(&variants).zip(plans) {
    let payload = cx.path_to(object)?;
    let mut variant = VariantModel::new(variant.clone()).with_payload(parse_quote!(#payload));
    if tagged && let Some(attr) = serde::rename(cx.model().def(object).name(), variant.ident()) {
      variant.push_attr(attr);
    }
    add_families(&mut variant, Some(plan));
    model.push_variant(variant);
  }
  let mut items = Items::new().with(Item::model(origin, ItemModel::Enum(model)));

  // One arm for each variant, each a call by path of what the variant holds.
  let arms_of = |methods: &[TokenStream]| -> Expr {
    if variants.is_empty() {
      // `self` is a reference, which is no empty type.
      return parse_quote!(match *self {});
    }
    parse_quote!(match self { #(#path::#variants(__value) => #methods(__value),)* })
  };
  let arms = |method: TokenStream| arms_of(&vec![method; variants.len()]);
  let payloads: Vec<Path> = objects
    .iter()
    .map(|&object| cx.path_to(object))
    .collect::<Option<_>>()?;
  let typename = cx.typename_path()?;
  let body = arms(quote!(#typename::typename));
  items.push(Item::syn(
    origin,
    parse_quote! {
      impl #typename for #path {
        fn typename(&self) -> &'static ::core::primitive::str { #body }
      }
    },
  ));
  // Each trait with what it is passed here.
  let own = tables.instance_args(id, at)?;
  let mut traits: Vec<(DefId, Vec<Rc<Lower>>)> = vec![(id, own.to_vec())];
  for entry in tables.interfaces().listed(id) {
    let args = tables.trait_args(entry.at).iter();
    let args: Vec<_> = args.map(|arg| substitute_lower(arg, id, own)).collect();
    // Two that the interface lists can be one trait at these arguments, and one impl serves both.
    let again = traits.iter().any(|(of, earlier)| {
      #[cfg(test)]
      crate::steps::tick();
      *of == entry.interface && meet(&cx.render(), def, earlier, &args) == Some(Meet::Same)
    });
    if !again {
      traits.push((entry.interface, args));
    }
  }
  for (interface, args) in &traits {
    let (interface, args) = (*interface, args.as_slice());
    let trait_ = cx.render().trait_(interface, args)?;
    let mut allow = None;
    let mut methods: Vec<TokenStream> = Vec::new();
    for Getter { field, method } in tables.getters(interface).iter() {
      let answer = answer(tables, &cx.render(), *field, args).ok()?;
      if is_deprecated(cx.model(), cx.model().member(*field)) {
        allow = Some(allow_deprecated());
      }
      let body = if args.is_empty() {
        arms(quote!(#trait_::#method))
      } else {
        // An object may implement the interface more than once, and the method's type need not say
        // which is meant.
        let methods: Vec<TokenStream> = payloads
          .iter()
          .map(|of| quote!(<#of as #trait_>::#method))
          .collect();
        arms_of(&methods)
      };
      let ty = &answer.ty;
      methods.push(quote!(fn #method(&self) -> #ty { #body }));
    }
    items.push(Item::syn(
      origin,
      parse_quote!(#allow impl #trait_ for #path { #(#methods)* }),
    ));
  }
  Some(items)
}

/// The impls of the object `def`, whose struct holds the fields `kept`: `Typename`, and for each
/// interface with fields it lists the trait's and the extension trait's. They stand in the struct's
/// module, and read its private fields.
pub(crate) fn implementations(cx: &mut GenCx<'_, '_>, def: Def<'_>, kept: &Kept) -> Items {
  implemented(cx, def, kept).unwrap_or_else(|| {
    cx.lose(def.location(), "a part of this object's impls");
    Items::new()
  })
}

/// [`implementations`]; `None` when a name is missing, which was reported.
fn implemented(cx: &mut GenCx<'_, '_>, def: Def<'_>, kept: &Kept) -> Option<Items> {
  let (tables, id, at) = (cx.tables(), def.id(), def.location());
  let mut items = Items::new();
  let listed: Vec<Entry> = tables.interfaces().listed(id).collect();
  if listed.is_empty() {
    return Some(items);
  }
  let path = cx.path_to(id)?;
  let generics = declare(tables, &cx.render(), def, false)?;
  let (open, params, clause) = generics.split_for_impl();
  let applied = quote!(#path #params);
  let camel = camel_params(tables.names(), def);
  let (typename, name) = (cx.typename_path()?, def.name());
  items.push(Item::syn(
    at,
    parse_quote! {
      #camel
      impl #open #typename for #applied #clause {
        fn typename(&self) -> &'static ::core::primitive::str { #name }
      }
    },
  ));

  for Entry {
    interface,
    at: entry,
  } in listed
  {
    let args = tables.trait_args(entry);
    let trait_ = tables.trait_at(&cx.render(), interface, entry)?;
    let mut allow = None;
    let mut methods: Vec<TokenStream> = Vec::new();
    for Getter { field, method } in tables.getters(interface).iter() {
      let name = cx.model().member(*field).name();
      let Some(member) = tables.interfaces().storage(id, name) else {
        continue;
      };
      let Some(ident) = kept_field(cx, interface, member, kept) else {
        continue;
      };
      // `settle` asked the same of every getter the trait kept.
      let read = answer(tables, &cx.render(), *field, args)
        .and_then(|answer| read(tables, &cx.render(), answer, *field, member, args))
        .ok()?;
      let model = cx.model();
      if [*field, member]
        .iter()
        .any(|&member| is_deprecated(model, model.member(member)))
      {
        allow = Some(allow_deprecated());
      }
      let (ty, body) = (read.ty(), read.body(ident));
      methods.push(quote!(fn #method(&self) -> #ty { #body }));
    }
    items.push(Item::syn(
      at,
      parse_quote!(#allow #camel impl #open #trait_ for #applied #clause { #(#methods)* }),
    ));

    let Some(ext) = cx.ext_path(interface) else {
      continue;
    };
    let ext = cx.render().with_args(ext, args)?;
    let interfaces = tables.interfaces();
    let value: Option<TokenStream> = if interfaces.ext_has_value(interface) {
      let model = cx.model();
      let instance = interfaces.instance_of(model, model.type_expr(entry).ty())?;
      let value = cx.render().value(interface, instance)?;
      let index = interfaces.implementor(interface, instance, id)?;
      let variants = tables.names().value_variants(interface, instance);
      let variant = variants.get(index)?.as_ref()?;
      Some(quote! {
        type Value = #value;
        fn into_value(self) -> #value { #value::#variant(self) }
      })
    } else {
      None
    };
    items.push(Item::syn(
      at,
      parse_quote! {
        #camel
        impl #open #ext for #applied #clause {
          const TYPENAME: &'static ::core::primitive::str = #name;
          #value
        }
      },
    ));
  }
  Some(items)
}

/// The name of the struct's field for `member`, which the trait of `interface` reads; or `None` after
/// a report, when a hook dropped the field or gave it a type of its own.
fn kept_field<'k>(
  cx: &mut GenCx<'_, '_>,
  interface: DefId,
  member: MemberId,
  kept: &'k Kept,
) -> Option<&'k Ident> {
  // One with no Rust type has no field, which was reported where the type stands.
  let recorded = cx.field_type(member)?;
  let trait_ = cx.model().def(interface).name();
  let (message, help) = match kept.get(&member) {
    Some((ident, ty)) if recorded.ty() == ty => {
      return Some(ident);
    }
    Some(_) => (
      format!("a hook changed this field's type after the trait `{trait_}` was settled"),
      "change it in `Generator::rust_type`, which the trait reads",
    ),
    None => (
      format!("a hook dropped this field, which the trait `{trait_}` reads"),
      "leave the field out in the run's plan, of the interface too",
    ),
  };
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), cx.model().member(member).location())
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  );
  None
}

/// Each of `docs` as a doc attribute.
fn lines(docs: Vec<String>) -> Vec<Attribute> {
  docs.iter().map(|line| attribute(line)).collect()
}

/// `#[allow(non_camel_case_types)]`, for a name that asks for it.
fn camel(ident: &Ident) -> Option<Attribute> {
  (!is_camel_case(&ident.unraw().to_string())).then(camel_allow_attr)
}

/// `#[allow(deprecated)]`, for an impl that reads a deprecated field or calls a deprecated getter.
fn allow_deprecated() -> Attribute {
  parse_quote!(#[allow(deprecated)])
}

#[cfg(test)]
mod tests;
