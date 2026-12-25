//! What serde's derives are told: the schema's names, an input's defaults, a generic item's bounds
//! and a union's tag.

use std::{collections::BTreeSet, fmt::Display};

use smear_compiler::graphqlx::{
  Def, DefKind, Diagnostic, MemberId, TyKind, TypeExpr, union_member_key,
};
use syn::{Attribute, ExprPath, Ident, ext::IdentExt, parse_quote};
use tokora::diagnostic::Location;
use vitrina_codegen::{FieldIdent, StructModel};

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, SerdeOptions,
  kinds::ctor::Start,
  names::spelled,
  outline::Whose,
  rust_type::{Leaf, Lower},
  values::holds_literal_at_param,
  walk::{Disposition, Kind},
};

/// The switch's options, when the output derives a trait of serde's.
pub(crate) fn switched(options: &CodegenOptions) -> Option<&SerdeOptions> {
  options
    .serde()
    .filter(|serde| serde.serialize() || serde.deserialize())
}

/// serde's path, when it is not `::serde`: all that an item with no type parameter of its own is told.
pub(crate) fn crate_attr(cx: &GenCx<'_, '_>) -> Option<Attribute> {
  let path = tight(&switched(cx.options())?.path());
  (path != "::serde").then(|| parse_quote!(#[serde(crate = #path)]))
}

/// The attributes of `whose` item: [`crate_attr`], and, on a generic item, its bounds.
pub(crate) fn item_attrs(cx: &GenCx<'_, '_>, whose: Whose) -> Vec<Attribute> {
  let bounds = match whose {
    Whose::Def(def) => {
      let def = cx.model().def(def);
      switched(cx.options()).and_then(|serde| bounds(cx, def, serde, &tight(&serde.path())))
    }
    // The type that declares the field may have type parameters, and this struct has none.
    Whose::Arguments(_) => None,
  };
  crate_attr(cx).into_iter().chain(bounds).collect()
}

/// The bounds of the impls of the generic item of `def`, written for each parameter; `None` for an
/// item with none. A written bound replaces all that serde would infer, which would ask a field's
/// whole type and so, of a type that holds itself through a list, ask itself.
fn bounds(cx: &GenCx<'_, '_>, def: Def<'_>, serde: &SerdeOptions, path: &str) -> Option<Attribute> {
  let generics = cx.tables().generics();
  let (mut serialize, mut deserialize) = (Vec::new(), Vec::new());
  for param in def.type_params() {
    #[cfg(test)]
    crate::steps::tick();
    let name = cx.tables().names().type_param(def.id(), param.index())?;
    let mut keys = String::new();
    if generics.is_hash_keyed(def.id(), param.index()) {
      keys.push_str(" + ::core::cmp::Eq + ::core::hash::Hash");
    }
    if generics.is_ord_keyed(def.id(), param.index()) {
      keys.push_str(" + ::core::cmp::Ord");
    }
    let mut of = vec![name.to_string()];
    if generics.is_bounded(def.id(), param.index()) {
      of.push(format!("{name}::NonNull"));
    }
    for of in of {
      serialize.push(format!("{of}: {path}::Serialize"));
      deserialize.push(format!("{of}: {path}::Deserialize<'de>{keys}"));
    }
  }
  if serialize.is_empty() {
    return None;
  }
  let (serialize, deserialize) = (serialize.join(", "), deserialize.join(", "));
  Some(match (serde.serialize(), serde.deserialize()) {
    (true, true) => {
      parse_quote!(#[serde(bound(serialize = #serialize, deserialize = #deserialize))])
    }
    (true, false) => parse_quote!(#[serde(bound(serialize = #serialize))]),
    _ => parse_quote!(#[serde(bound(deserialize = #deserialize))]),
  })
}

/// The attribute that renames a field or a variant Rust calls `rust` to the schema's `schema`,
/// when serde would write another name.
pub(crate) fn rename(schema: &str, rust: &Ident) -> Option<Attribute> {
  (rust.unraw() != schema).then(|| parse_quote!(#[serde(rename = #schema)]))
}

/// How serde tells the members of a union apart.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Form {
  /// By the `__typename` in the map of the object it holds, as a result has it.
  Tagged,
  /// By the one key of a map, whose value is the member's, as the OneOf input object that the union
  /// stands for has it.
  Keyed,
}

/// The help of a union that serde's derives cannot write.
const UNION_HELP: &str = "write the union's enum, and how serde tags it, in the `union` hook";

/// The form of the union `def` under the switch, by its members alone, or `None` with the switch off and
/// after a report.
pub(crate) fn union_form(cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Option<Form> {
  switched(cx.options())?;
  let model = cx.model();
  let (mut inputs, mut lone, mut nested) = (false, true, false);
  for &member in def.union_members() {
    #[cfg(test)]
    crate::steps::tick();
    let written = model.type_expr(member);
    // By its type: a member may be written through an alias.
    match model.ty(written.ty()).kind() {
      TyKind::Named(named) => match model.def(named.def()).kind() {
        DefKind::Scalar | DefKind::Enum => {}
        DefKind::InputObject => {
          inputs = true;
          lone = false;
        }
        DefKind::Union => {
          nested = true;
          refuse(
            cx,
            written.location(),
            format!(
              "`{}` is a union in the union `{}`: GraphQL's form is flat, and names the member \
               that a value is of and no union between",
              spelled(model, member),
              def.name()
            ),
            "write the members of that union in this one, or write the enum in the `union` hook",
          );
        }
        _ => lone = false,
      },
      TyKind::List(_) => {}
      _ => lone = false,
    }
  }
  if nested {
    return None;
  }
  if lone {
    refuse(
      cx,
      def.location(),
      format!(
        "a union with no object and no input object has one form in an input and another in a \
         result, and nothing in `{}` says which this is",
        def.name()
      ),
      UNION_HELP,
    );
    return None;
  }
  if !inputs {
    check_members(cx, def);
    return Some(Form::Tagged);
  }
  let mut keys = BTreeSet::new();
  for &member in def.union_members() {
    let written = model.type_expr(member);
    match union_member_key(model, member) {
      Some(key) => distinct(
        cx,
        &mut keys,
        key,
        written.location(),
        &format!("two members of the union `{}`", def.name()),
        UNION_HELP,
      ),
      None => refuse(
        cx,
        written.location(),
        format!(
          "`{}` has no key of its own beside an input object",
          spelled(model, member)
        ),
        UNION_HELP,
      ),
    }
  }
  Some(Form::Keyed)
}

/// The attribute that tags a union, or an interface's value enum, by the name of the object it
/// holds.
pub(crate) fn tag() -> Attribute {
  parse_quote!(#[serde(tag = "__typename")])
}

/// The attribute that leaves a generic struct's marker field out.
pub(crate) fn skip() -> Attribute {
  parse_quote!(#[serde(skip)])
}

/// The schema name of the object that `member` of a union holds, when a tag of `__typename` can
/// name it: an object with no type parameter, held as its own struct.
pub(crate) fn tagged_object<'a>(cx: &GenCx<'_, 'a>, member: TypeExpr<'a>) -> Option<&'a str> {
  let TyKind::Named(named) = cx.model().ty(member.ty()).kind() else {
    return None;
  };
  let id = named.def();
  let def = cx.model().def(id);
  let object = matches!(
    cx.tables().disposition(id),
    Disposition::Emit(Kind::Object) | Disposition::Extern(Kind::Object)
  );
  if !object || def.type_params().next().is_some() {
    return None;
  }
  let mut lower: &Lower = cx.union_type(member.id())?.lower();
  while let Lower::Box(inner) = lower {
    lower = inner;
  }
  // A route holds another Rust type, which is not known to make a map for the tag to stand in.
  matches!(
    lower,
    Lower::Leaf(Leaf::Generated { .. } | Leaf::ExternGeneric { .. })
  )
  .then(|| def.name())
}

/// Reports each member of the union `def` that a tag of `__typename` cannot tell from another, or
/// cannot be written beside: serde writes the tag into the map that the variant's payload makes.
fn check_members(cx: &mut GenCx<'_, '_>, def: Def<'_>) {
  let model = cx.model();
  let mut tags = BTreeSet::new();
  for &member in def.union_members() {
    #[cfg(test)]
    crate::steps::tick();
    let written = model.type_expr(member);
    match tagged_object(cx, written) {
      Some(name) => distinct(
        cx,
        &mut tags,
        name,
        written.location(),
        &format!("two members of the union `{}`", def.name()),
        UNION_HELP,
      ),
      None => refuse(
        cx,
        written.location(),
        String::from(
          "a union tagged by `__typename` holds object types with no type parameter alone",
        ),
        UNION_HELP,
      ),
    }
  }
}

/// Reports each object after the first of its schema name among those that one value enum of the
/// interface `def` holds, at that object, or at the interface where the object is another tree's.
pub(crate) fn check_implementors(cx: &mut GenCx<'_, '_>, def: Def<'_>) {
  let (model, tables) = (cx.model(), cx.tables());
  let mut tags = BTreeSet::new();
  let enums = tables.interfaces().enums(def.id());
  let held = enums.flat_map(|(at, instance)| {
    let objects = instance.implementors.iter();
    objects.map(move |&(object, _)| (at, object))
  });
  let mut current = 0;
  for (at, object) in held {
    #[cfg(test)]
    crate::steps::tick();
    if at != current {
      tags.clear();
      current = at;
    }
    let held = model.def(object);
    let at = match tables.disposition(object) {
      Disposition::Emit(_) => held.location(),
      _ => def.location(),
    };
    distinct(
      cx,
      &mut tags,
      held.name(),
      at,
      &format!("two implementors of the interface `{}`", def.name()),
      "write the interface's value enum in the `interface` hook, or write none with \
       `InterfaceOptions::with_value_enum(false)`",
    );
  }
}

/// The one rule of a tag, for both enums that have one: each variant's is its object's schema name,
/// and serde reads two of one tag as the first of them. Adds `name` to `tags`, and reports at `at`
/// that `two` are tagged by it when it is there already.
fn distinct<N: Ord + Clone + Display>(
  cx: &mut GenCx<'_, '_>,
  tags: &mut BTreeSet<N>,
  name: N,
  at: Location,
  two: &str,
  help: &'static str,
) {
  if !tags.insert(name.clone()) {
    refuse(cx, at, format!("{two} are tagged `{name}`"), help);
  }
}

/// Reports `message` at `at`: a shape that serde's derives cannot tag.
fn refuse(cx: &mut GenCx<'_, '_>, at: Location, message: String, help: &'static str) {
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  );
}

/// Adds to `model`, `whose` struct, whose first fields are those of `members`, in order, each field's name
/// in the schema and, to one that holds what a client writes, what a missing one reads as.
///
/// An object's field gets no default: an absent field of a result means null or not selected.
pub(crate) fn fields(
  cx: &mut GenCx<'_, '_>,
  whose: Whose,
  model: &mut StructModel,
  members: &[MemberId],
) {
  let Some(serde) = switched(cx.options()).cloned() else {
    return;
  };
  let input = serde.deserialize() && whose.is_input(cx.model());
  for (index, &id) in members.iter().enumerate() {
    #[cfg(test)]
    crate::steps::tick();
    let member = cx.model().member(id);
    let mut attrs = Vec::new();
    if let Some(FieldIdent::Named(name)) = model.fields().get(index).map(|field| field.ident()) {
      attrs.extend(rename(member.name(), name));
    }
    if input {
      attrs.extend(missing(cx, whose, model, index, id, &serde));
    }
    if let Some(field) = model.fields_mut().get_mut(index) {
      for attr in attrs {
        field.push_attr(attr);
      }
    }
  }
}

/// What the input field or the argument `id`, at `index` of `model`, reads when it is missing: the default of the
/// schema or of `@rust`, by the function the struct has for it; an error, for a field whose default
/// no Rust expression can give; and `None` for what serde says by itself.
fn missing(
  cx: &mut GenCx<'_, '_>,
  whose: Whose,
  model: &StructModel,
  index: usize,
  id: MemberId,
  serde: &SerdeOptions,
) -> Option<Attribute> {
  let member = cx.model().member(id);
  let schema_default = member.default();
  // serde makes a missing field an error only with a `deserialize_with` and no `default`.
  let required = || -> Attribute {
    let with = format!("{}::Deserialize::deserialize", tight(&serde.path()));
    parse_quote!(#[serde(deserialize_with = #with)])
  };
  let ctors = cx.tables().ctors();
  match ctors.start(id)? {
    Start::Param if cx.tables().members().is_bare_param(id) => schema_default.map(|_| required()),
    Start::Rust
      if schema_default.is_some_and(|value| holds_literal_at_param(cx.model(), value)) =>
    {
      Some(required())
    }
    start @ (Start::Rust | Start::Schema(_)) => {
      // A default that was refused writes no file, and was reported.
      if matches!(start, Start::Schema(_)) && !matches!(ctors.default(id), Some(Ok(_))) {
        return None;
      }
      let function = host(cx, whose)
        .and_then(|host| model.default_sources_for(index, &host))
        .and_then(|sources| sources.function().map(tight));
      let Some(function) = function else {
        let kind = DiagnosticKind::ModelError;
        cx.report(
          Diagnostic::builder(kind.code(), member.location())
            .severity(kind.severity())
            .message(format!(
              "the field `{}` of `{}` has a default and no function that gives it, so serde \
               would read a missing value as no value",
              member.name(),
              whose.shown(cx.model())
            ))
            .help("leave the field's default to the base: a hook may not take its function away")
            .build(),
        );
        return None;
      };
      Some(parse_quote!(#[serde(default = #function)]))
    }
    _ => None,
  }
}

/// The path of `whose` item, with its parameters, as the derives beside it name it: serde's
/// own `Self` is its visitor.
fn host(cx: &GenCx<'_, '_>, whose: Whose) -> Option<ExprPath> {
  let def = match whose {
    Whose::Def(def) => cx.model().def(def),
    Whose::Arguments(field) => return syn::parse_str(&tight(&cx.arguments_path(field)?)).ok(),
  };
  let mut text = tight(&cx.path_to(def.id())?);
  let params: Vec<String> = def
    .type_params()
    .filter_map(|param| {
      let name = cx.tables().names().type_param(def.id(), param.index())?;
      Some(name.to_string())
    })
    .collect();
  if !params.is_empty() {
    text.push_str("::<");
    text.push_str(&params.join(","));
    text.push('>');
  }
  syn::parse_str(&text).ok()
}

/// `tokens`' text with no space, which a path or a list of paths has no need of.
fn tight(tokens: &impl quote::ToTokens) -> String {
  tokens.to_token_stream().to_string().replace(' ', "")
}

#[cfg(test)]
mod tests;
