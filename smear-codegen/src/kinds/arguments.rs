//! The struct of a field's arguments, which is built as an input object of those fields is.

use std::collections::BTreeSet;

use proc_macro2::TokenStream;
use quote::ToTokens;
use smear_compiler::graphqlx::{Def, Member, MemberId, Model, TyId, TyKind};
use syn::ext::IdentExt;
use vitrina_codegen::ItemModel;

use crate::{
  GenCx, Generator, Item, Items,
  base::RustAttrs,
  docs::of_arguments,
  fragment::LIMIT,
  kinds::{
    object::{named_struct, with_members},
    serde,
  },
  names::is_camel_case,
  outline::Whose,
  types::{generics::named_params, position_repr},
};

/// The base's struct for the arguments of `field`, which `owner` declares.
pub(crate) fn default_arguments<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  owner: Def<'_>,
  field: Member<'_>,
) -> Items {
  let Some(ident) = cx.tables().names().arguments(field.id()).cloned() else {
    return Items::new();
  };
  let camel_allow = !is_camel_case(&ident.unraw().to_string());
  let docs = of_arguments(cx, field);
  let model = named_struct(cx, ident, docs, camel_allow);
  let arguments = cx.tables().outline().arguments_of(field.id());
  let whose = Whose::Arguments(field.id());
  let (model, _) = with_members(cx, whose, model, arguments, |cx, argument| {
    g.argument(cx, owner, argument)
  });
  Items::new().with(Item::model(field.location(), ItemModel::Struct(model)))
}

/// Reports what this release does not write for the arguments of `field`, which `owner` declares, and
/// answers those of them that have no type for it. Asked once their types are known to be of a size that
/// is written.
pub(crate) fn refused(
  cx: &mut GenCx<'_, '_>,
  owner: Def<'_>,
  field: Member<'_>,
) -> BTreeSet<MemberId> {
  let (model, rust_attrs) = (cx.model(), cx.tables().rust_attrs());
  if serde::switched(cx.options()).is_some() {
    cx.unsupported(
      field.location(),
      "the struct of a field's arguments does not derive serde's traits in this release",
    );
  }
  let mut refused = BTreeSet::new();
  for &argument in cx.tables().outline().arguments_of(field.id()) {
    if !params_named(model, rust_attrs, owner, &[argument]).is_empty() {
      cx.unsupported(
        model.member(argument).location(),
        "this argument names a type parameter, which the struct of a field's arguments does not take \
         in this release",
      );
      refused.insert(argument);
    }
  }
  refused
}

/// The type parameters of `owner`, by index, that `arguments`, each of one of its fields, name: in the
/// type, at any depth, or in the Rust type that `@repr(lang: "rust")` gives in its place, and in the
/// expression of `@rust(default:)`.
pub(crate) fn params_named(
  model: &Model,
  rust_attrs: &RustAttrs,
  owner: Def<'_>,
  arguments: &[MemberId],
) -> BTreeSet<u32> {
  let mut named = BTreeSet::new();
  if owner.type_params().next().is_none() {
    return named;
  }
  // A type is shared, and may stand at more places than there are steps to take.
  let mut read: BTreeSet<TyId> = BTreeSet::new();
  let mut stack: Vec<TyId> = Vec::new();
  for &argument in arguments {
    if let Some(default) = rust_attrs.default(argument) {
      named.extend(named_params(owner, default.to_token_stream()));
    }
    let argument = model.member(argument);
    if let Some((text, _)) = position_repr(model, argument) {
      // A string past the limit is no type, and one that does not parse names nothing.
      if text.len() <= LIMIT
        && let Ok(tokens) = text.parse::<TokenStream>()
      {
        named.extend(named_params(owner, tokens));
      }
      continue;
    }
    stack.extend(argument.ty().map(|ty| model.type_expr(ty).ty()));
    while let Some(ty) = stack.pop() {
      #[cfg(test)]
      crate::steps::tick();
      if !read.insert(ty) {
        continue;
      }
      match model.ty(ty).kind() {
        TyKind::Param(param) => {
          named.insert(param.index());
        }
        TyKind::List(element) => stack.push(element),
        TyKind::Named(of) => stack.extend(of.args()),
        _ => {}
      }
    }
  }
  named
}

#[cfg(test)]
mod tests;
