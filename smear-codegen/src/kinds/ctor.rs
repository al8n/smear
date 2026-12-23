//! The constructor `new` of each emitted struct: how it starts each field, whether it is `const`, and
//! its model.
//!
//! A default's expression is [`values::lower`](crate::values::lower)'s to say. What is decided here
//! is read off the starts and those expressions, and nothing here reads a value at a type.

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  DefId, DefKind, Diagnostic, MemberId, Model, TyKind, ValueId, ValueKind,
};
use syn::{Ident, parse_quote};
use vitrina_codegen::CtorModel;

use crate::{
  DiagnosticKind, GenCx, Shape,
  driver::Tables,
  graph,
  names::Names,
  outline::Whose,
  rust_type::{Leaf, Lower},
  types::position_repr,
  values::{Call, Lowered, Refused, fixed_default, is_fixed, writes_default},
  walk::{Disposition, Kind},
};

/// Documentation line stating the field-order hazard on every generated `new` (design §7.3).
pub(crate) const ORDER_HAZARD_DOC: &str = "Parameters follow the field order of the schema; \
  reordering fields of the same Rust type changes the argument order without a compile error.";

/// Whether `member_id` is written as a bare nullable type parameter `T`, for the stages before
/// [`Members`](crate::kinds::members::Members) is built. That set leaves out a `Presence` field,
/// and every other it holds is always a parameter of `new`, never given `Option::None` or a lowered
/// default.
pub(crate) fn is_bare_param(model: &Model, member_id: MemberId) -> bool {
  let member = model.member(member_id);
  if crate::types::position_repr(model, member).is_some() {
    return false;
  }
  let Some(expr_id) = member.ty() else {
    return false;
  };
  let ty = model.ty(model.type_expr(expr_id).ty());
  matches!(ty.kind(), TyKind::Param(_)) && !ty.non_null()
}

/// How `new` starts one field of a struct.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Start {
  /// The caller gives it: a parameter of `new`.
  Param,
  /// `Option::None`.
  Empty,
  /// `Presence::Absent`.
  Absent,
  /// The expression of `@rust(default:)`, whose `const` the base cannot read.
  Rust,
  /// The schema's default, which [`Ctors::default`] holds lowered.
  Schema(ValueId),
}

/// What the constructors of the emitted structs are: how each `new` starts each field, each default
/// lowered once, and which `new` is `const`.
pub(crate) struct Ctors {
  starts: BTreeMap<MemberId, Start>,
  /// `new`'s parameters, in id order, for each emitted struct.
  params: BTreeMap<Whose, Vec<MemberId>>,
  /// Each schema default a field starts at, lowered, or why it has no expression.
  defaults: BTreeMap<MemberId, Result<Lowered, Refused>>,
  /// The structs whose `new` is `const`, with every field the schema gives them.
  const_structs: BTreeSet<Whose>,
}

impl Ctors {
  /// An empty table, before the constructors are read.
  pub(crate) const fn empty() -> Self {
    Self {
      starts: BTreeMap::new(),
      params: BTreeMap::new(),
      defaults: BTreeMap::new(),
      const_structs: BTreeSet::new(),
    }
  }

  /// How `new` starts each field of each emitted struct. Read before any default is lowered: a
  /// literal asks which parameters another struct's `new` has.
  pub(crate) fn starts(model: &Model, tables: &Tables) -> Self {
    let mut ctors = Self::empty();
    for (whose, members) in tables.outline().structs() {
      let mut params = Vec::new();
      for &member in members {
        #[cfg(test)]
        crate::steps::tick();
        // A field with no type was lost by the stage that maps it.
        let Some(rust_type) = tables.field_type(member) else {
          continue;
        };
        let start = if tables.members().is_bare_param(member) {
          Start::Param
        } else if tables.rust_attrs().default(member).is_some() {
          Start::Rust
        } else if let Some(value) = model.member(member).default() {
          Start::Schema(value)
        } else {
          match rust_type.shape() {
            Shape::Option { .. } => Start::Empty,
            Shape::Presence { .. } => Start::Absent,
            _ => Start::Param,
          }
        };
        if start == Start::Param {
          params.push(member);
        }
        ctors.starts.insert(member, start);
      }
      ctors.params.insert(whose, params);
    }
    ctors
  }

  /// Each schema default a field starts at, in id order.
  pub(crate) fn schema_defaults(&self) -> impl Iterator<Item = (MemberId, ValueId)> + '_ {
    self
      .starts
      .iter()
      .filter_map(|(&member, &start)| match start {
        Start::Schema(value) => Some((member, value)),
        _ => None,
      })
  }

  /// Keeps `defaults`, each lowered, refuses one that calls a `new` which calls its own struct's,
  /// and decides which `new` is `const`.
  pub(crate) fn settle(
    &mut self,
    model: &Model,
    names: &Names,
    mut defaults: BTreeMap<MemberId, Result<Lowered, Refused>>,
  ) {
    let whose = |member: MemberId| Whose::of(model.member(member));

    // Each struct's `new` calls those its defaults call. A default the lowering refused calls none. The
    // `new` of a field's arguments is called by none, so it closes no cycle and stands outside.
    let def_count = model.defs().len() as usize;
    let mut called: Vec<Vec<DefId>> = vec![Vec::new(); def_count];
    for (&member, default) in &defaults {
      let Ok(lowered) = default else {
        continue;
      };
      for call in lowered.calls() {
        #[cfg(test)]
        crate::steps::tick();
        if let Whose::Def(caller) = whose(member) {
          called[caller.get() as usize].push(call.callee);
        }
      }
    }
    let structs = self.params.keys().filter_map(|&whose| match whose {
      Whose::Def(def) => Some(def),
      Whose::Arguments(_) => None,
    });
    let structs: Vec<DefId> = structs.collect();
    let components = graph::components(def_count, &structs, &called);

    // A struct is in its own component, so a default that calls its own struct's `new` is refused
    // here too.
    let component = |def: DefId| components[def.get() as usize];
    for (&member, default) in &mut defaults {
      let Ok(lowered) = &*default else {
        continue;
      };
      let Whose::Def(caller) = whose(member) else {
        continue;
      };
      let own = component(caller);
      let cyclic = lowered
        .calls()
        .iter()
        .copied()
        .find(|call| component(call.callee) == own);
      if let Some(call) = cyclic {
        *default = Err(cyclic_default(model, names, call));
      }
    }

    // `new` is `const` until a field's start is not, or calls one that is not.
    let mut is_const: BTreeSet<Whose> = self.params.keys().copied().collect();
    let mut callers: BTreeMap<DefId, Vec<Whose>> = BTreeMap::new();
    let mut queue: Vec<Whose> = Vec::new();
    for (&member, &start) in &self.starts {
      let own_const = match start {
        Start::Param | Start::Empty | Start::Absent => true,
        Start::Rust => false,
        Start::Schema(_) => match defaults.get(&member) {
          Some(Ok(lowered)) => {
            for call in lowered.calls() {
              callers.entry(call.callee).or_default().push(whose(member));
            }
            lowered.own_const()
          }
          Some(Err(_)) | None => false,
        },
      };
      if !own_const && is_const.remove(&whose(member)) {
        queue.push(whose(member));
      }
    }
    while let Some(non_const) = queue.pop() {
      let Whose::Def(callee) = non_const else {
        continue;
      };
      for &caller in callers.get(&callee).into_iter().flatten() {
        if is_const.remove(&caller) {
          queue.push(caller);
        }
      }
    }

    self.defaults = defaults;
    self.const_structs = is_const;
  }

  /// How `new` starts `member`, or `None` when `member` is no typed field of an emitted struct.
  pub(crate) fn start(&self, member: MemberId) -> Option<Start> {
    self.starts.get(&member).copied()
  }

  /// The schema default `member` starts at, lowered, or why it has no expression.
  pub(crate) fn default(&self, member: MemberId) -> Option<&Result<Lowered, Refused>> {
    self.defaults.get(&member)
  }

  /// The parameters of the `new` of `whose` struct, in id order.
  pub(crate) fn params(&self, whose: Whose) -> &[MemberId] {
    self.params.get(&whose).map_or(&[], Vec::as_slice)
  }

  /// Whether the `new` of `whose` struct is `const`, with every field the schema gives it.
  pub(crate) fn is_const(&self, whose: Whose) -> bool {
    self.const_structs.contains(&whose)
  }

  /// Whether `value`'s expression is `const`: its own tokens, and each `new` it calls.
  pub(crate) fn is_const_value(&self, value: &Lowered) -> bool {
    let calls = value.calls().iter();
    value.own_const()
      && calls
        .copied()
        .all(|call| self.is_const(Whose::Def(call.callee)))
  }

  /// Whether `new` starts `member` at a `const` expression.
  pub(crate) fn starts_const(&self, member: MemberId) -> bool {
    match self.start(member) {
      Some(Start::Param | Start::Empty | Start::Absent) => true,
      Some(Start::Schema(_)) => {
        matches!(self.default(member), Some(Ok(lowered)) if self.is_const_value(lowered))
      }
      Some(Start::Rust) | None => false,
    }
  }
}

/// Which generated items implement `Default`, each by the default that the schema gives its type.
pub(crate) struct Defaultable {
  defs: BTreeSet<DefId>,
  /// The fields the struct of whose arguments does.
  arguments: BTreeSet<MemberId>,
  /// The value enums that do, each by its interface and the instance it is of.
  values: BTreeSet<(DefId, u32)>,
}

/// What a parameter of `new` asks, for its struct to have a `Default`.
enum Asks {
  /// Nothing: its type's default has a place in Rust.
  Nothing,
  /// That this definition's struct has one.
  Struct(DefId),
  /// What Rust cannot give, or the schema does not.
  Never,
}

impl Defaultable {
  /// None, before the constructors are read.
  pub(crate) const fn empty() -> Self {
    Self {
      defs: BTreeSet::new(),
      arguments: BTreeSet::new(),
      values: BTreeSet::new(),
    }
  }

  /// With [`CodegenOptions::default_impls`](crate::CodegenOptions::default_impls) off, none.
  /// Otherwise a least fixed point over what this run writes: an enum, an interface's value enum and a union
  /// whose definition writes a default, and a struct each of whose fields starts without the
  /// caller, or has a type with a default that Rust can write. A generic struct is here when `new`
  /// takes no parameter, since a type that names a type parameter has no default.
  ///
  /// smear says whether a type has one.
  pub(crate) fn read(cx: &GenCx<'_, '_>) -> Self {
    let mut out = Self::empty();
    if !cx.options().default_impls() {
      return out;
    }
    let (model, tables) = (cx.model(), cx.tables());
    for id in model.defs() {
      let def = model.def(id);
      match tables.disposition(id) {
        Disposition::Emit(Kind::Enum) if def.default().is_some() => {
          out.defs.insert(id);
        }
        // A generic union's is the default of whatever its argument is, which no one `impl` says.
        Disposition::Emit(Kind::Union)
          if def.default().is_some() && def.type_params().next().is_none() =>
        {
          out.defs.insert(id);
        }
        Disposition::Emit(Kind::Interface) => {
          for (at, _) in tables.interfaces().enums(id) {
            if writes_default(cx, def, at) {
              out.values.insert((id, at));
            }
          }
        }
        _ => {}
      }
    }
    // How many structs each struct waits for, and who waits for each. None waits for a field's arguments.
    let mut waits: BTreeMap<Whose, usize> = BTreeMap::new();
    let mut waiting: BTreeMap<DefId, Vec<Whose>> = BTreeMap::new();
    let mut ready: Vec<Whose> = Vec::new();
    for (whose, _) in tables.outline().structs() {
      let params = tables.ctors().params(whose);
      let generic = matches!(whose, Whose::Def(id) if model.def(id).type_params().next().is_some());
      if generic && !params.is_empty() {
        continue;
      }
      let mut structs = BTreeSet::new();
      let given = params.iter().all(|&member| {
        #[cfg(test)]
        crate::steps::tick();
        match asks(cx, member) {
          Asks::Nothing => true,
          Asks::Struct(of) => {
            structs.insert(of);
            true
          }
          Asks::Never => false,
        }
      });
      if !given {
        continue;
      }
      if structs.is_empty() {
        ready.push(whose);
      } else {
        waits.insert(whose, structs.len());
        for of in structs {
          waiting.entry(of).or_default().push(whose);
        }
      }
    }
    while let Some(whose) = ready.pop() {
      let id = match whose {
        Whose::Def(id) => id,
        Whose::Arguments(field) => {
          out.arguments.insert(field);
          continue;
        }
      };
      out.defs.insert(id);
      for &waiter in waiting.get(&id).into_iter().flatten() {
        #[cfg(test)]
        crate::steps::tick();
        if let Some(left) = waits.get_mut(&waiter) {
          *left -= 1;
          if *left == 0 {
            ready.push(waiter);
          }
        }
      }
    }
    out
  }

  /// Whether the item of `def` implements `Default`.
  pub(crate) fn has(&self, def: DefId) -> bool {
    self.defs.contains(&def)
  }

  /// Whether `whose` struct does.
  pub(crate) fn has_struct(&self, whose: Whose) -> bool {
    match whose {
      Whose::Def(def) => self.has(def),
      Whose::Arguments(field) => self.arguments.contains(&field),
    }
  }

  /// The same of `def`'s item at `at`: of the value enum of that instance of an interface, and at 0 of any
  /// other definition's item.
  pub(crate) fn has_at(&self, def: DefId, at: u32) -> bool {
    self.values.contains(&(def, at)) || (at == 0 && self.has(def))
  }
}

/// What the parameter `member` of a `new` asks for its struct's `Default`. A position that holds
/// another Rust type than the definition's own has no default: nobody wrote one for it.
fn asks(cx: &GenCx<'_, '_>, member: MemberId) -> Asks {
  let (model, tables) = (cx.model(), cx.tables());
  let member = model.member(member);
  let (Some(expr), Some(rust_type)) = (member.ty(), tables.field_type(member.id())) else {
    return Asks::Never;
  };
  let ty = model.type_expr(expr).ty();
  if !model.ty(ty).has_default() {
    return Asks::Never;
  }
  if is_fixed(model, ty) {
    return match fixed_default(cx, ty, rust_type) {
      Some(_) => Asks::Nothing,
      None => Asks::Never,
    };
  }
  let TyKind::Named(named) = model.ty(ty).kind() else {
    return Asks::Never;
  };
  let of = named.def();
  let mut held = rust_type.lower().as_ref();
  while let Lower::Box(inner) = held {
    held = inner;
  }
  match (held, model.def(of).kind()) {
    (Lower::Leaf(Leaf::Generated { def, .. }), DefKind::Object | DefKind::InputObject)
      if *def == of =>
    {
      Asks::Struct(of)
    }
    // The default of a union that is elsewhere builds a value of that tree's item.
    (Lower::Leaf(Leaf::Generated { def, .. }), DefKind::Union) if cx.place(*def).is_elsewhere() => {
      Asks::Never
    }
    (Lower::Leaf(Leaf::Generated { def, .. }), DefKind::Enum | DefKind::Union) if *def == of => {
      Asks::Nothing
    }
    (Lower::Leaf(Leaf::Interface { def, instance, .. }), DefKind::Interface) if *def == of => {
      match instance {
        Some(at) if writes_default(cx, model.def(of), *at) => Asks::Nothing,
        _ => Asks::Never,
      }
    }
    (Lower::Leaf(Leaf::Routed(_) | Leaf::ExternGeneric { .. }), DefKind::Scalar)
      if !rust_type.is_opaque()
        && position_repr(model, member).is_none()
        && !tables.routes().is_sent_elsewhere(of) =>
    {
      Asks::Nothing
    }
    _ => Asks::Never,
  }
}

/// `smear::codegen::unlowered-value` at the literal of `call`, a call of a `new` from inside its own
/// constructor cycle.
fn cyclic_default(model: &Model, names: &Names, call: Call) -> Refused {
  let name = names.def(call.callee).map_or_else(
    || model.def(call.callee).name().to_owned(),
    ToString::to_string,
  );
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), call.at)
      .severity(kind.severity())
      .message(format!(
        "this default would recursively call `{name}::new` from inside its own constructor"
      ))
      .help(
        "break the constructor cycle by supplying `@rust(default: \"…\")` on a field in the cycle, \
         or change the default so it does not invoke the cycle",
      )
      .build(),
  )
}

/// Builds the `CtorModel` named `new` of the struct `ident`, judged over `members`, the fields the
/// item has: a hook may have dropped some of those the schema gives it.
///
/// `delegated` says that the item's `impl Default` calls it.
///
/// Returns `(ctor, item_too_many_args)`: when the struct has `Init::Value` fields and `> 7`
/// parameters, vitrina emits a `__vitrina_ctor_0` helper carrying its own
/// `#[allow(clippy::too_many_arguments)]` alongside the ctor's attrs, which would trip
/// `clippy::duplicated_attributes`; in that case the caller attaches the allow to the struct item
/// instead (which vitrina forwards to the `impl` block without duplicating on the helper).
pub(crate) fn build_new(
  model: &Model,
  tables: &Tables,
  ident: &Ident,
  members: &[MemberId],
  has_init_value: bool,
  delegated: bool,
) -> (CtorModel, bool) {
  let ctors = tables.ctors();
  let param_count = members
    .iter()
    .filter(|&&id| ctors.start(id) == Some(Start::Param))
    .count();
  let non_const = members.iter().copied().find(|&id| !ctors.starts_const(id));

  let mut ctor = CtorModel::new(Ident::new("new", Span::call_site()));
  if non_const.is_none() {
    ctor.common_mut().set_constness(true);
  }
  let mut item_too_many_args = false;
  if param_count > 7 {
    if has_init_value {
      item_too_many_args = true;
    } else {
      ctor
        .common_mut()
        .push_attr(parse_quote!(#[allow(clippy::too_many_arguments)]));
    }
  }
  // An `impl Default` that calls `new` answers the lint.
  if param_count == 0 && !delegated {
    ctor
      .common_mut()
      .push_attr(parse_quote!(#[allow(clippy::new_without_default)]));
  }

  let mut doc = format!("Creates a new `{ident}`.\n\n{ORDER_HAZARD_DOC}");
  for &member_id in members {
    if tables.members().is_bare_param(member_id)
      && let Some(default_id) = model.member(member_id).default()
    {
      let span = crate::docs::inline_code_span(&schema_default_text(model, default_id));
      doc.push_str(&format!(
        "\n\n`{}`: its default in the schema is {span}.",
        model.member(member_id).name()
      ));
    }
  }
  if let Some(non_const) = non_const {
    doc.push_str(&format!(
      "\n\nNot `const`, because the default of `{}` is not `const`.",
      model.member(non_const).name()
    ));
  }
  ctor.common_mut().set_doc(doc);
  (ctor, item_too_many_args)
}

/// Renders the schema text of a bare-parameter default for `new`'s documentation (design §7.3,
/// CG2).
fn schema_default_text(model: &Model, value_id: ValueId) -> String {
  match model.value(value_id).kind() {
    ValueKind::Literal(lit) => lit.text().to_owned(),
    ValueKind::Null => String::from("null"),
    ValueKind::Bool(flag) => if flag { "true" } else { "false" }.to_owned(),
    ValueKind::Int(int) => int.text().to_owned(),
    ValueKind::Float(float) => float.text().to_owned(),
    ValueKind::String(text) => format!("{text:?}"),
    ValueKind::Char(ch) => format!("{ch:?}"),
    ValueKind::Enum(enum_ref) => model.member(enum_ref.value()).name().to_owned(),
    _ => String::from("…"),
  }
}

#[cfg(test)]
mod tests;
