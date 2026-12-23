//! The getters of the tree's traits: what each answers, and how a struct's field gives the answer.

use std::{borrow::Cow, collections::BTreeMap};

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, Diagnostic, MemberId, ModuleId};
use syn::{Expr, ExprPath, Ident, Type, parse_quote};
use tokora::diagnostic::Location;
use vitrina_codegen::{Family, ViewSpec};

use crate::{
  DiagnosticKind, GenCx, Role, Shape,
  driver::Tables,
  facts::canonical,
  kinds::families::report_method_dropped,
  names::methods,
  rust_type::{Leaf, Lower},
  types::{render::Render, views},
  walk::Disposition,
};

/// Why a getter has no answer, or a field does not give it.
pub(crate) type Reason = Cow<'static, str>;

/// A getter that a trait declares.
#[derive(Clone, Debug)]
pub(crate) struct Getter {
  /// The interface's field.
  pub(crate) field: MemberId,
  /// The method's name: the field's, with `_` behind a Rust keyword.
  pub(crate) method: Ident,
}

/// The getters that one trait declares.
#[derive(Clone, Debug)]
pub(crate) struct Getters {
  /// In the order of the interface's fields.
  all: Vec<Getter>,
  /// The field each one reads, by the method's name.
  by_method: BTreeMap<String, MemberId>,
}

impl Getters {
  /// None.
  pub(crate) const fn new() -> Self {
    Self {
      all: Vec::new(),
      by_method: BTreeMap::new(),
    }
  }

  /// Them, in the order of the interface's fields.
  pub(crate) fn iter(&self) -> core::slice::Iter<'_, Getter> {
    self.all.iter()
  }

  /// The interface's field that the getter `method` reads.
  pub(crate) fn read_by(&self, method: &str) -> Option<MemberId> {
    #[cfg(test)]
    crate::steps::tick();
    self.by_method.get(method).copied()
  }
}

impl From<Vec<Getter>> for Getters {
  fn from(all: Vec<Getter>) -> Self {
    let by_method = all
      .iter()
      .map(|getter| (getter.method.to_string(), getter.field))
      .collect();
    Self { all, by_method }
  }
}

/// What an interface has of its own, beside those it lists.
struct Declared {
  /// The fields that none of those has, whichever of them have getters.
  fields: Vec<MemberId>,
  getters: Vec<Getter>,
}

/// What a getter lends, from a `&T` of the storage.
#[derive(Clone, Debug)]
pub(crate) enum Lend {
  /// `&dyn Trait`, for a field typed by that interface.
  Dyn(DefId),
  /// `&T`.
  Ref,
  /// `T`, which is `Copy`.
  Copy,
  /// A pinned view: the function that makes it.
  Pinned(ExprPath),
}

/// What a getter answers, as one module spells it: the interface field's own view.
#[derive(Clone, Debug)]
pub(crate) struct Answer {
  /// Whether it is an `Option` of what it lends.
  nullable: bool,
  lend: Lend,
  /// The method's return type.
  pub(crate) ty: Type,
}

/// How a struct's field gives a getter's answer.
#[derive(Clone, Debug)]
pub(crate) struct Read {
  answer: Answer,
  /// Whether the field is an `Option`.
  optional: bool,
  /// Whether it is a `Box`, inside the `Option`.
  boxed: bool,
}

/// What the getter of the interface's `field` answers in the module `render` writes for; or why it
/// answers nothing.
pub(crate) fn answer(
  tables: &Tables,
  render: &Render<'_>,
  field: MemberId,
) -> Result<Answer, Reason> {
  let untyped = || Reason::Borrowed("its Rust type is missing");
  let recorded = tables.field_type(field).ok_or_else(untyped)?;
  let recipe = recorded.lower().as_ref();
  let (inner, nullable) = match recipe {
    Lower::Option(inner) => (inner.as_ref(), true),
    _ => (recipe, false),
  };
  if let Lower::Leaf(Leaf::Interface { def, .. }) = inner {
    let path = render
      .tree
      .path_to(render.model, render.from, *def)
      .ok_or_else(untyped)?;
    let ty = if nullable {
      parse_quote!(::core::option::Option<&dyn #path>)
    } else {
      parse_quote!(&dyn #path)
    };
    return Ok(Answer {
      nullable,
      lend: Lend::Dyn(*def),
      ty,
    });
  }

  // The recorded view is spelled for the interface's module. The base spells its own again for this
  // one; a hook's stays as the hook wrote it, which only that module reads.
  let own = render
    .model
    .def(render.model.member(field).owner())
    .module();
  let classified = |render: &Render<'_>| {
    let ty = render.ty(recipe)?;
    let (shape, [get, ..], ..) =
      views::classify(render, tables.facts(), render.options, &ty, recipe)?;
    Some((ty, shape, get))
  };
  let at_own = Render {
    from: Some(own),
    ..*render
  };
  let by_base = !recorded.is_opaque()
    && classified(&at_own).is_some_and(|(.., get)| get == *recorded.view(Role::Get));
  let (whole, shape, get) = if by_base {
    classified(render).ok_or_else(untyped)?
  } else if render.from == Some(own) {
    (
      recorded.ty().clone(),
      recorded.shape().clone(),
      recorded.view(Role::Get).clone(),
    )
  } else {
    let module = render.model.module(own);
    let name = match module.path().last() {
      Some(&segment) => render.model.name(segment),
      None => render.model.package(module.package()).name(),
    };
    return Err(Reason::Owned(format!(
      "its view was set by a hook, for the module `{name}`"
    )));
  };

  let option = |ty: &Type| -> Type { parse_quote!(::core::option::Option<#ty>) };
  let (nullable, lend, ty) = match (&shape, get.spec()) {
    (_, ViewSpec::ByRef) => (false, Lend::Ref, parse_quote!(&#whole)),
    (Shape::Option { inner }, ViewSpec::ByCopy) => (true, Lend::Copy, option(inner)),
    (Shape::Option { inner }, ViewSpec::AsRef) => (true, Lend::Ref, option(&parse_quote!(&#inner))),
    (Shape::Option { .. }, ViewSpec::Pinned(view)) if view.inside_option() => {
      (true, Lend::Pinned(view.func().clone()), option(view.ty()))
    }
    (_, ViewSpec::ByCopy) => (false, Lend::Copy, whole),
    (_, ViewSpec::Pinned(view)) => (false, Lend::Pinned(view.func().clone()), view.ty().clone()),
    _ => {
      return Err(Reason::Borrowed(
        "its view is read through vitrina's traits",
      ));
    }
  };
  Ok(Answer { nullable, lend, ty })
}

/// How the implementor's field `storage` gives `answer`, which `field`'s getter answers; or why it
/// cannot. `render` writes for the implementor's module.
pub(crate) fn read(
  tables: &Tables,
  render: &Render<'_>,
  answer: Answer,
  field: MemberId,
  storage: MemberId,
) -> Result<Read, Reason> {
  #[cfg(test)]
  crate::steps::tick();
  let untyped = || Reason::Borrowed("its Rust type is missing");
  let recipe = |member| {
    tables
      .field_type(member)
      .map(|ty| ty.lower().as_ref())
      .ok_or_else(untyped)
  };
  let (stored, optional) = match recipe(storage)? {
    Lower::Option(inner) => (inner.as_ref(), true),
    other => (other, false),
  };
  let (stored, boxed) = match stored {
    Lower::Box(inner) => (inner.as_ref(), true),
    other => (other, false),
  };
  if optional && !answer.nullable {
    return Err(Reason::Borrowed(
      "it is nullable, and the getter's answer is not",
    ));
  }
  let gives = if let Lend::Dyn(interface) = answer.lend {
    let lends = matches!(
      stored,
      Lower::Leaf(Leaf::Generated { def, .. } | Leaf::Interface { def, .. })
        if tables.interfaces().is(*def, interface)
    );
    lends.then_some(()).ok_or("its type lends no trait object")
  } else {
    let asked = match recipe(field)? {
      Lower::Option(inner) if answer.nullable => inner.as_ref(),
      other => other,
    };
    let same = match (render.ty(asked), render.ty(stored)) {
      (Some(asked), Some(stored)) => canonical(&asked) == canonical(&stored),
      _ => false,
    };
    same.then_some(()).ok_or("it is another Rust type")
  };
  gives?;
  Ok(Read {
    answer,
    optional,
    boxed,
  })
}

impl Read {
  /// The method's return type.
  pub(crate) const fn ty(&self) -> &Type {
    &self.answer.ty
  }

  /// The method's body: `ident` is the name of the struct's field.
  ///
  /// A trait object is written with no cast: the method's return type coerces to it.
  pub(crate) fn body(&self, ident: &Ident) -> Expr {
    let Self { boxed, .. } = *self;
    if !self.optional {
      let lent: Expr = match (&self.answer.lend, boxed) {
        (Lend::Copy, false) => parse_quote!(self.#ident),
        (Lend::Copy, true) => parse_quote!(*self.#ident),
        (Lend::Pinned(func), false) => parse_quote!(#func(&self.#ident)),
        (Lend::Pinned(func), true) => parse_quote!(#func(&*self.#ident)),
        (Lend::Ref | Lend::Dyn(_), false) => parse_quote!(&self.#ident),
        (Lend::Ref | Lend::Dyn(_), true) => parse_quote!(&*self.#ident),
      };
      return if self.answer.nullable {
        parse_quote!(::core::option::Option::Some(#lent))
      } else {
        lent
      };
    }
    // `__value` is no schema's name, so no constant or unit struct of the module captures it.
    let lent: Expr = match (&self.answer.lend, boxed) {
      (Lend::Copy, false) => return parse_quote!(self.#ident),
      (Lend::Ref, false) => return parse_quote!(::core::option::Option::as_ref(&self.#ident)),
      (Lend::Ref, true) => return parse_quote!(::core::option::Option::as_deref(&self.#ident)),
      (Lend::Copy, true) => parse_quote!(**__value),
      (Lend::Pinned(func), false) => parse_quote!(#func(__value)),
      (Lend::Pinned(func), true) => parse_quote!(#func(&**__value)),
      (Lend::Dyn(_), false) => parse_quote!(__value),
      (Lend::Dyn(_), true) => parse_quote!(&**__value),
    };
    parse_quote! {
      match &self.#ident {
        ::core::option::Option::Some(__value) => ::core::option::Option::Some(#lent),
        ::core::option::Option::None => ::core::option::Option::None,
      }
    }
  }
}

/// Decides each trait's getters, in id order, reporting each one left out.
pub(crate) fn settle(cx: &mut GenCx<'_, '_>) -> BTreeMap<DefId, Getters> {
  let tables = cx.tables();
  let interfaces = tables.interfaces();
  // An interface lists every one that its own list, so it lists more than each of them.
  let mut order: Vec<DefId> = interfaces.ids().collect();
  order.sort_by_key(|&id| (interfaces.entries(id).len(), id));
  let mut declared = BTreeMap::new();
  for id in order {
    let own = declare(cx, id, &declared);
    declared.insert(id, own);
  }
  // The value enum of an interface answers for each one that it lists, in its own module.
  let mut enums: BTreeMap<DefId, BTreeMap<ModuleId, DefId>> = BTreeMap::new();
  for id in interfaces.ids().filter(|&id| interfaces.has_value(id)) {
    for entry in interfaces.listed(id) {
      #[cfg(test)]
      crate::steps::tick();
      let by_module = enums.entry(entry.interface).or_default();
      by_module.entry(cx.model().def(id).module()).or_insert(id);
    }
  }
  declared
    .into_iter()
    .map(|(id, Declared { mut getters, .. })| {
      let enums = enums.remove(&id).unwrap_or_default();
      getters.retain(|getter| answered(cx, id, getter, &enums));
      (id, Getters::from(getters))
    })
    .collect()
}

/// What `id` has beside the interfaces it lists, which `declared` holds: every getter, whichever an
/// implementor answers.
fn declare(cx: &mut GenCx<'_, '_>, id: DefId, declared: &BTreeMap<DefId, Declared>) -> Declared {
  let (model, tables) = (cx.model(), cx.tables());
  let mut taken = BTreeMap::from([(String::from("typename"), String::from("`Typename`"))]);
  let mut inherited: BTreeMap<&str, (DefId, MemberId)> = BTreeMap::new();
  for entry in tables.interfaces().listed(id) {
    let Some(listed) = declared.get(&entry.interface) else {
      continue;
    };
    // What that one inherits is of an interface that this one lists too.
    for &field in &listed.fields {
      #[cfg(test)]
      crate::steps::tick();
      let name = model.member(field).name();
      inherited.entry(name).or_insert((entry.interface, field));
    }
    for getter in &listed.getters {
      let of = format!("`{}`", model.def(entry.interface).name());
      taken.entry(getter.method.to_string()).or_insert(of);
    }
  }

  let mut own = Declared {
    fields: Vec::new(),
    getters: Vec::new(),
  };
  for &field in tables.outline().members(id) {
    #[cfg(test)]
    crate::steps::tick();
    let member = model.member(field);
    if let Some(&(of, theirs)) = inherited.get(member.name()) {
      if !same_type(cx, field, theirs) {
        let reason = format!(
          "it is read through `{}`, whose getter answers its own type",
          model.def(of).name()
        );
        report_left_out(cx, id, field, &reason, None);
      }
      continue;
    }
    own.fields.push(field);
    let Some(name) = tables.member_name(field) else {
      continue;
    };
    let stem = methods::field_stem(name);
    let Some(method) = methods::field_method_name(&stem, Family::Get, None) else {
      continue;
    };
    if let Some(winner) = taken.get(&method) {
      let winner = format!("the trait {winner}");
      report_method_dropped(cx, member.location(), &method, &winner);
      continue;
    }
    // Two fields may give one name: `type` and `type_` do.
    let of = format!(
      "`{}`, for its field `{}`",
      model.def(id).name(),
      member.name()
    );
    taken.insert(method.clone(), of);
    own.getters.push(Getter {
      field,
      method: Ident::new(&method, Span::call_site()),
    });
  }
  own
}

/// Whether the interfaces' fields `one` and `other` have one Rust type; so it is, too, when either
/// has none, which was reported.
fn same_type(cx: &GenCx<'_, '_>, one: MemberId, other: MemberId) -> bool {
  let tables = cx.tables();
  let (Some(one), Some(other)) = (tables.field_type(one), tables.field_type(other)) else {
    return true;
  };
  if one.lower() == other.lower() {
    return true;
  }
  let render = cx.render();
  match (render.ty(one.lower()), render.ty(other.lower())) {
    (Some(one), Some(other)) => canonical(&one) == canonical(&other),
    _ => false,
  }
}

/// Whether every object that implements `id` and that this tree writes answers `getter`, and so does a
/// value enum in each module of `enums`, that of the interface there; the first that does not is
/// reported.
fn answered(
  cx: &mut GenCx<'_, '_>,
  id: DefId,
  getter: &Getter,
  enums: &BTreeMap<ModuleId, DefId>,
) -> bool {
  let (model, tables) = (cx.model(), cx.tables());
  let own = cx.render();
  let render = |of: DefId| Render {
    from: Some(model.def(of).module()),
    ..own
  };
  let field = getter.field;
  if tables.field_type(field).is_none() {
    return true;
  }
  if let Err(reason) = answer(tables, &render(id), field) {
    report_left_out(cx, id, field, &reason, None);
    return false;
  }
  for &of in enums.values() {
    if let Err(reason) = answer(tables, &render(of), field) {
      let of = model.def(of).name();
      let reason = format!("the value enum of `{of}` does not answer it: {reason}");
      report_left_out(cx, id, field, &reason, None);
      return false;
    }
  }
  let interfaces = tables.interfaces();
  for &(object, entry) in interfaces.implementors(id) {
    if !matches!(tables.disposition(object), Disposition::Emit(_)) {
      continue;
    }
    let Some(storage) = interfaces.storage(object, model.member(field).name()) else {
      let kind = DiagnosticKind::ModelError;
      cx.report(
        Diagnostic::builder(kind.code(), model.type_expr(entry).location())
          .severity(kind.severity())
          .message(format!(
            "`{}` has no field `{}`, which the trait `{}` reads",
            model.def(object).name(),
            model.member(field).name(),
            model.def(id).name()
          ))
          .help("leave the field out of the interface too, or keep it in the object")
          .build(),
      );
      continue;
    };
    if tables.field_type(storage).is_none() {
      continue;
    }
    let render = render(object);
    let read = answer(tables, &render, field)
      .and_then(|answer| read(tables, &render, answer, field, storage));
    if let Err(reason) = read {
      let object = model.def(object).name();
      let reason = format!("`{object}` does not answer it: {reason}");
      let at = model.member(storage).location();
      report_left_out(cx, id, field, &reason, Some(at));
      return false;
    }
  }
  true
}

/// Reports `smear::codegen::getter-left-out` at `field` of the interface `id`, for `reason`, labelled
/// at `storage`, the object's field that does not give the answer.
fn report_left_out(
  cx: &mut GenCx<'_, '_>,
  id: DefId,
  field: MemberId,
  reason: &str,
  storage: Option<Location>,
) {
  let model = cx.model();
  let (trait_, member) = (model.def(id).name(), model.member(field));
  let kind = DiagnosticKind::GetterLeftOut;
  let mut report = Diagnostic::builder(kind.code(), member.location())
    .severity(kind.severity())
    .message(format!(
      "the trait `{trait_}` has no getter for `{trait_}.{}`: {reason}",
      member.name()
    ))
    .help("read the field through the object, or give it one Rust type wherever it stands");
  if let Some(at) = storage {
    report = report.label(at, "the object's field");
  }
  cx.report(report.build());
}
