//! The constructor `new` of each emitted struct: how it starts each field, whether it is `const`, and
//! its model.
//!
//! A default's expression is [`values::lower`](crate::values::lower)'s to say. What is decided here
//! is read off the starts and those expressions, and nothing here reads a value at a type.

use std::collections::{BTreeMap, BTreeSet};

use proc_macro2::Span;
use smear_compiler::graphqlx::{DefId, Diagnostic, MemberId, Model, TyKind, ValueId, ValueKind};
use syn::{Ident, parse_quote};
use vitrina_codegen::CtorModel;

use crate::{
  DiagnosticKind, Shape,
  driver::Tables,
  names::Names,
  values::{Call, Lowered, Refused},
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
  params: BTreeMap<DefId, Vec<MemberId>>,
  /// Each schema default a field starts at, lowered, or why it has no expression.
  defaults: BTreeMap<MemberId, Result<Lowered, Refused>>,
  /// The structs whose `new` is `const`, with every field the schema gives them.
  const_structs: BTreeSet<DefId>,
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
    for id in model.defs() {
      let Disposition::Emit(kind @ (Kind::Object | Kind::InputObject { one_of: false })) =
        tables.disposition(id)
      else {
        continue;
      };
      let mut params = Vec::new();
      for member in kind.members(model.def(id)) {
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
      ctors.params.insert(id, params);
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
    let owner = |member: MemberId| model.member(member).owner();

    // Each struct's `new` calls those its defaults call. A default the lowering refused calls none.
    let def_count = model.defs().len() as usize;
    let mut called: Vec<Vec<DefId>> = vec![Vec::new(); def_count];
    for (&member, default) in &defaults {
      let Ok(lowered) = default else {
        continue;
      };
      for call in lowered.calls() {
        #[cfg(test)]
        crate::steps::tick();
        called[owner(member).get() as usize].push(call.callee);
      }
    }
    let structs: Vec<DefId> = self.params.keys().copied().collect();
    let components = compute_sccs(def_count, &structs, &called);

    // A struct is in its own component, so a default that calls its own struct's `new` is refused
    // here too.
    let component = |def: DefId| components[def.get() as usize];
    for (&member, default) in &mut defaults {
      let Ok(lowered) = &*default else {
        continue;
      };
      let own = component(owner(member));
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
    let mut is_const: BTreeSet<DefId> = structs.into_iter().collect();
    let mut callers: BTreeMap<DefId, Vec<DefId>> = BTreeMap::new();
    let mut queue: Vec<DefId> = Vec::new();
    for (&member, &start) in &self.starts {
      let own_const = match start {
        Start::Param | Start::Empty | Start::Absent => true,
        Start::Rust => false,
        Start::Schema(_) => match defaults.get(&member) {
          Some(Ok(lowered)) => {
            for call in lowered.calls() {
              callers.entry(call.callee).or_default().push(owner(member));
            }
            lowered.own_const()
          }
          Some(Err(_)) | None => false,
        },
      };
      if !own_const && is_const.remove(&owner(member)) {
        queue.push(owner(member));
      }
    }
    while let Some(non_const) = queue.pop() {
      for &caller in callers.get(&non_const).into_iter().flatten() {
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

  /// `new`'s parameters, in id order.
  pub(crate) fn params(&self, def: DefId) -> &[MemberId] {
    self.params.get(&def).map_or(&[], Vec::as_slice)
  }

  /// Whether `def`'s `new` is `const`, with every field the schema gives it.
  pub(crate) fn is_const(&self, def: DefId) -> bool {
    self.const_structs.contains(&def)
  }

  /// Whether `value`'s expression is `const`: its own tokens, and each `new` it calls.
  pub(crate) fn is_const_value(&self, value: &Lowered) -> bool {
    value.own_const() && value.calls().iter().all(|call| self.is_const(call.callee))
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
  if param_count == 0 {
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

/// Computes Tarjan strongly connected components iteratively in O(V + E) and constant call-stack
/// depth over the eager constructor call graph.
fn compute_sccs(def_count: usize, nodes: &[DefId], adj: &[Vec<DefId>]) -> Vec<u32> {
  const UNVISITED: u32 = u32::MAX;
  let mut index_of = vec![UNVISITED; def_count];
  let mut lowlink = vec![0u32; def_count];
  let mut on_stack = vec![false; def_count];
  let mut tarjan_stack: Vec<usize> = Vec::new();
  let mut scc_id = vec![UNVISITED; def_count];
  let mut next_index = 0u32;
  let mut next_scc = 0u32;
  let mut dfs: Vec<(usize, usize)> = Vec::new();

  for &start_def in nodes {
    let start = start_def.get() as usize;
    if index_of[start] != UNVISITED {
      continue;
    }
    index_of[start] = next_index;
    lowlink[start] = next_index;
    next_index += 1;
    tarjan_stack.push(start);
    on_stack[start] = true;
    dfs.push((start, 0));

    while let Some((v, edge_idx)) = dfs.last().copied() {
      let edges = &adj[v];
      if edge_idx < edges.len() {
        dfs.last_mut().expect("non-empty DFS stack").1 = edge_idx + 1;
        let w = edges[edge_idx].get() as usize;
        if w >= def_count {
          continue;
        }
        if index_of[w] == UNVISITED {
          index_of[w] = next_index;
          lowlink[w] = next_index;
          next_index += 1;
          tarjan_stack.push(w);
          on_stack[w] = true;
          dfs.push((w, 0));
        } else if on_stack[w] {
          lowlink[v] = lowlink[v].min(index_of[w]);
        }
      } else {
        if lowlink[v] == index_of[v] {
          let id = next_scc;
          next_scc += 1;
          while let Some(member) = tarjan_stack.pop() {
            on_stack[member] = false;
            scc_id[member] = id;
            if member == v {
              break;
            }
          }
        }
        dfs.pop();
        if let Some(&(parent, _)) = dfs.last() {
          lowlink[parent] = lowlink[parent].min(lowlink[v]);
        }
      }
    }
  }

  scc_id
}

#[cfg(test)]
mod tests;
