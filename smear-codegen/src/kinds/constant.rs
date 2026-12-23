//! Constants: a function, and a `const` item where the value is one.

use quote::quote;
use smear_compiler::graphqlx::{Def, Diagnostic};
use syn::{Attribute, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  GenCx, Item, Items,
  docs::{attribute, of_definition},
  kinds::{has_packvec_key, interior_mutable_allow_attr, mutable_key_allow_attr},
  safe_ident::SafeIdent,
  values::Refused,
};

/// The base's constant: `pub const NAME: T`, when its expression is `const`, and the function `name`
/// that answers it, which stands either way.
pub(crate) fn default_constant(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
  let (tables, at) = (cx.tables(), def.location());
  let (Some(names), Some(ty)) = (
    tables.names().constant(def.id()),
    tables.constant_type(def.id()),
  ) else {
    return Items::new();
  };
  let lowered = match tables.constant(def.id()) {
    Some(Ok(lowered)) => lowered,
    Some(Err(refused)) => {
      cx.refuse(&for_constant(def, refused), at);
      return Items::new();
    }
    None => {
      cx.lose(at, "the Rust expression of this constant");
      return Items::new();
    }
  };

  let function = names.function.ident();
  let packvec_key = has_packvec_key(ty);
  let (ty, value) = (ty.ty(), lowered.expr());
  let docs = |note: Option<&str>| -> Vec<Attribute> {
    let docs = of_definition(cx, def, note);
    docs.iter().map(|line| attribute(line)).collect()
  };
  let note = format!(
    "The value of `{}`, as a function, which stays when the value stops being `const`.",
    def.name()
  );
  let (own, mut called) = (docs(None), docs(Some(&note)));
  // clippy reads what a function answers.
  if packvec_key {
    called.push(mutable_key_allow_attr());
  }
  let constant = tables.ctors().is_const_value(lowered);
  let item = names.item.as_ref().filter(|_| constant);
  let Some(item) = item.map(SafeIdent::ident) else {
    let constant = constant.then(|| quote!(const));
    return Items::new().with(Item::syn(
      at,
      parse_quote!(#(#called)* pub #constant fn #function() -> #ty { #value }),
    ));
  };
  let Some(path) = tables
    .tree()
    .path_in(cx.model(), cx.module(), def.module(), item.clone())
  else {
    return Items::new();
  };
  let allow = interior_mutable_allow_attr(ty);
  Items::new()
    .with(Item::syn(
      at,
      parse_quote!(#(#own)* #allow pub const #item: #ty = #value;),
    ))
    .with(Item::syn(
      at,
      parse_quote!(#(#called)* pub const fn #function() -> #ty { #path }),
    ))
}

/// `refused`, which a default says of a field, as the constant `def` says it: at the constant, whose
/// value takes no directive.
fn for_constant(def: Def<'_>, refused: &Refused) -> Refused {
  let Refused::Report(report) = refused else {
    return refused.clone();
  };
  Refused::report(
    Diagnostic::builder(report.code(), def.location())
      .severity(report.severity())
      .message(format!(
        "the constant `{}` is not written: {report}",
        def.name()
      ))
      .label(report.primary(), "this value")
      .help(
        "record how a literal builds a scalar with `@rust(literal: \"…\")` beside its `@extern`, or \
         write the constant, or nothing, in the `constant` hook",
      )
      .build(),
  )
}

#[cfg(test)]
mod tests;
