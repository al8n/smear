//! Type aliases: a Rust alias of the same name, for Rust code to use. A position writes out what one
//! stands for, so no generated item names it.

use std::{collections::BTreeSet, rc::Rc};

use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefKind, Diagnostic, Origin, TyKind};
use syn::{Attribute, Ident, Path, Type, parse_quote};

use crate::{
  DiagnosticKind, GenCx, Generator, Item, Items, Position, RustType,
  docs::{attribute, of_definition},
  kinds::camel_allow_attr,
  rust_type::{Leaf, Lower},
  types::{
    Reader,
    generics::{emitted_default_flags, named_params},
    render::Render,
  },
  walk::Disposition,
};

/// What the alias `def` stands for, or why Rust has no alias for it. `None` after a report.
///
/// A definition that has no Rust type is looked for first: at a position it is an error, and one alias
/// stops nothing.
pub(crate) fn read<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  g: &G,
  def: Def<'_>,
) -> Option<Result<RustType, String>> {
  if let Some(reason) = untyped(cx, def) {
    return Some(Err(reason));
  }
  let ty = cx.in_hook(|cx| g.rust_type(cx, Position::Aliased(def)))?;
  let named = params_of(def, &ty);
  let unused = def
    .type_params()
    .find(|param| !named.contains(&param.index()));
  Some(match unused {
    Some(param) => Err(format!(
      "its Rust type does not name its type parameter `{}`, which Rust refuses",
      param.name()
    )),
    None => Ok(ty),
  })
}

/// Why something that `def` names has no Rust type, when that is the kind of thing it is.
fn untyped(cx: &GenCx<'_, '_>, def: Def<'_>) -> Option<String> {
  let (model, tables) = (cx.model(), cx.tables());
  let builtins = model.builtins();
  let routes = tables.routes().seen_by(Reader::Run);
  let mut stack = vec![model.type_expr(def.aliased()?).ty()];
  while let Some(ty) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let named = match model.ty(ty).kind() {
      TyKind::List(element) => {
        stack.push(element);
        continue;
      }
      TyKind::Named(named) => named,
      _ => continue,
    };
    let id = named.def();
    if routes.is_routed(id) {
      if routes.is_generic_routed(id) {
        stack.extend(named.args().iter().copied());
      }
      continue;
    }
    stack.extend(named.args().iter().copied());
    let of = model.def(id);
    let why = if of.is_marker() {
      "a marker, which is no type"
    } else if of.kind() == DefKind::Interface
      && let interfaces = tables.interfaces()
      && interfaces
        .value_enum(id, interfaces.instance_of(model, ty))
        .is_err()
    {
      "an interface with no value enum, which is an interface's Rust type"
    } else if matches!(tables.disposition(id), Disposition::LeftOut(_))
      || of.origin() == Origin::Compat
      || [builtins.type_ref(), builtins.map_key()].contains(&id)
      || (of.origin() == Origin::BuiltIn && of.is_metadata())
    {
      "a definition with no Rust type"
    } else {
      continue;
    };
    return Some(format!("it names `{}`, {why}", of.name()));
  }
  None
}

/// The type parameters of `def`, by index, that `ty` names.
fn params_of(def: Def<'_>, ty: &RustType) -> BTreeSet<u32> {
  // A hook's own type is its tokens.
  if ty.is_opaque() {
    return named_params(def, ty.ty().to_token_stream()).collect();
  }
  let mut named = BTreeSet::new();
  let mut stack: Vec<&Lower> = vec![ty.lower()];
  while let Some(lower) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match lower {
      Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) | Lower::Vec(inner) => {
        stack.push(inner);
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Param { index, .. } => {
          named.insert(*index);
        }
        Leaf::Map { key, value, .. } => stack.extend([key.as_ref(), value.as_ref()]),
        Leaf::Set { member, .. } => stack.push(member),
        // An interface's value enum takes no argument.
        Leaf::Generated { args, .. } | Leaf::ExternGeneric { args, .. } => {
          stack.extend(args.iter().map(Rc::as_ref));
        }
        _ => {}
      },
    }
  }
  named
}

/// The base's type alias, or, after a warning, nothing.
///
/// Its parameters have no bound, which Rust would not enforce, so the non-null form of one is written by
/// the qualified path: `T::NonNull` does not resolve without the bound (E0220).
pub(crate) fn default_alias(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
  let (tables, id, at) = (cx.tables(), def.id(), def.location());
  let ty = match tables.alias(id) {
    Some(Ok(ty)) => ty,
    Some(Err(reason)) => {
      let kind = DiagnosticKind::LeftOut;
      cx.report(
        Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(format!("this alias is left out: {reason}"))
          .help(
            "no generated item names an alias, so each position that uses it is written as before",
          )
          .build(),
      );
      return Items::new();
    }
    None => return Items::new(),
  };
  let Some(ident) = cx.rust_name(id).cloned() else {
    return Items::new();
  };
  let (vitrina, scope) = (cx.options().vitrina(), cx.scope_path());
  let nullness: Path = parse_quote!(#vitrina::Nullness<#scope>);
  let render = Render {
    qualified: Some(&nullness),
    ..cx.render()
  };
  // A hook's own type stays as the hook wrote it.
  let spelled = |ty: &RustType| -> Option<Type> {
    if ty.is_opaque() {
      Some(ty.ty().clone())
    } else {
      render.ty(ty.lower())
    }
  };
  let Some(ty) = spelled(ty) else {
    return Items::new();
  };
  let emitted = emitted_default_flags(cx.model(), def, tables.sizes());
  let params: Option<Vec<syn::TypeParam>> = def
    .type_params()
    .zip(emitted)
    .map(|(param, emitted)| {
      let name: &Ident = tables.names().type_param(id, param.index())?;
      if !emitted {
        return Some(parse_quote!(#name));
      }
      let default = spelled(tables.param_default(id, param.index())?)?;
      Some(parse_quote!(#name = #default))
    })
    .collect();
  let Some(params) = params else {
    return Items::new();
  };
  let open = (!params.is_empty()).then(|| quote::quote!(<#(#params),*>));
  let docs = of_definition(cx, def, None);
  let docs = docs.iter().map(|line| attribute(line));
  let camel: Option<Attribute> = tables.names().camel_allow(id).then(camel_allow_attr);
  Items::new().with(Item::syn(
    at,
    parse_quote!(#(#docs)* #camel pub type #ident #open = #ty;),
  ))
}

#[cfg(test)]
mod tests;
