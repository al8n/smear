//! The ceiling on what one type writes out.
//!
//! An occurrence writes every type argument at every place it stands, a filled default's included,
//! so a short schema can ask for a type of any size: under `type F<T, A = T, B = T> { v: T }`,
//! `F<F<F<Int>>>` writes `Int` 27 times. The model shares each type, and the output cannot, so no
//! cache helps. The size is bounded instead, and asked before anything walks or writes a type.

use core::cell::RefCell;
use std::collections::BTreeMap;

use smear_compiler::graphqlx::{Cx, Diagnostic, Model, TyId, TyKind};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind,
  fragment::LIMIT,
  outline::{Outline, package_of},
  types::{generics::generic_traits, position_repr},
  walk::{Disposition, Kind},
};

/// The most Rust types one position or one literal may write out: each named type, list and type
/// parameter, at every place it stands, a filled default's included. `Option` and `Box` are not
/// counted.
pub(crate) const MAX_TYPES: u32 = 1 << 10;

/// Why a type is not written.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Excess {
  /// It writes out more than [`MAX_TYPES`] types.
  Types,
  /// It nests deeper than [`LIMIT`], the depth the build's stack is sized for.
  Depth,
}

/// What `root` passes: `None` when it writes out at most [`MAX_TYPES`] types, nested no deeper than
/// [`LIMIT`]. A shared type is read once, and at most `MAX_TYPES` of them are.
pub(crate) fn excess(model: &Model, root: TyId) -> Option<Excess> {
  // How many types each type read writes out, and how deep it nests.
  let mut read: BTreeMap<TyId, (u32, usize)> = BTreeMap::new();
  // The arguments and elements read, each type's once. The written type holds each at least once
  // beside its root, so a count that reaches the ceiling is past it.
  let mut inner = 0;
  // Each type still to read, and whether what it holds was read.
  let mut stack = vec![(root, false)];
  while let Some((id, expanded)) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    if read.contains_key(&id) {
      continue;
    }
    let element;
    let held: &[TyId] = match model.ty(id).kind() {
      TyKind::List(of) => {
        element = [of];
        &element
      }
      TyKind::Named(named) => named.args(),
      _ => &[],
    };
    if !expanded {
      inner += held.len();
      if inner >= MAX_TYPES as usize {
        return Some(Excess::Types);
      }
      stack.push((id, true));
      stack.extend(held.iter().map(|&held| (held, false)));
      continue;
    }
    let (mut types, mut depth) = (1u32, 0);
    for held in held {
      let (more, deeper) = read.get(held).copied().unwrap_or_default();
      types = types.saturating_add(more);
      depth = depth.max(deeper);
    }
    if types > MAX_TYPES {
      return Some(Excess::Types);
    }
    if depth >= LIMIT {
      return Some(Excess::Depth);
    }
    read.insert(id, (types, depth + 1));
  }
  None
}

/// What each type passes that was asked about, each read once. It outlives [`positions_fit`], for a
/// walk of a position that no run writes, whose type nothing judged: a type past the ceiling can
/// take more steps to walk than there are.
#[derive(Default)]
pub(crate) struct Sizes {
  asked: RefCell<BTreeMap<TyId, Option<Excess>>>,
}

impl Sizes {
  /// What `ty` passes, as [`excess`] says.
  pub(crate) fn excess(&self, model: &Model, ty: TyId) -> Option<Excess> {
    if let Some(&answer) = self.asked.borrow().get(&ty) {
      return answer;
    }
    let answer = excess(model, ty);
    self.asked.borrow_mut().insert(ty, answer);
    answer
  }

  /// Whether `ty` is of a size that is written, and so is walked in a bounded number of steps.
  pub(crate) fn fits(&self, model: &Model, ty: TyId) -> bool {
    self.excess(model, ty).is_none()
  }
}

/// Reports each position of an emitted object, input object, union, constant or alias whose type is not written, and
/// answers whether there is none: each member with no `@repr(lang: "rust")` of its own, a
/// union's members, a constant's type, what an alias stands for, each type parameter's default, and what a bound or an entry
/// passes to an interface, an enum's and a scalar's included. So is each argument of a field that the run
/// writes a struct of arguments for. Each answer stays in `sizes`.
///
/// So is each position of a stated package's definitions, a member that the plan leaves out
/// included: what others read of them is read from their schema alone.
pub(crate) fn positions_fit(cx: &mut Cx<'_>, outline: &Outline, sizes: &Sizes) -> bool {
  let model = cx.model();
  let mut fit = true;
  for id in model.defs() {
    let def = model.def(id);
    let shared = outline.stated(package_of(model, def)).is_some();
    let (disposition, members) = if shared {
      (outline.in_program(id), outline.schema_members(id))
    } else {
      (outline.disposition(id), outline.members(id))
    };
    let read = match disposition {
      Disposition::Emit(kind) | Disposition::Extern(kind) => {
        if kind == Kind::Other {
          continue;
        }
        kind != Kind::Enum
      }
      // What an entry or a bound of a scalar passes is written on the impl for its Rust type.
      Disposition::NoItem => false,
      _ => continue,
    };
    let defaults = def.type_params().filter_map(|param| param.default());
    let arguments = outline.arguments(id).iter();
    let arguments = arguments.flat_map(|&field| outline.arguments_of(field));
    let members = members
      .iter()
      .chain(arguments)
      .map(|&member| model.member(member))
      .filter(|&member| position_repr(model, member).is_none())
      .filter_map(|member| member.ty())
      .chain(def.union_members().iter().copied())
      .chain(def.constant().map(|constant| constant.ty()))
      .chain(def.aliased());
    let traits = generic_traits(model, def).map(|(at, _)| at);
    let positions = defaults.chain(members).filter(|_| read);
    for position in positions.chain(traits) {
      let position = model.type_expr(position);
      if let Some(excess) = sizes.excess(model, position.ty()) {
        cx.report(refusal(excess, position.location()));
        fit = false;
      }
    }
  }
  fit
}

/// The report of a type that passes `excess`, at `at`.
pub(crate) fn refusal(excess: Excess, at: Location) -> Diagnostic {
  let message = match excess {
    Excess::Types => format!(
      "this type writes out more than {MAX_TYPES} Rust types: each type argument is written at \
       every place it stands, a filled default's included"
    ),
    Excess::Depth => format!(
      "this type nests more than {LIMIT} levels deep, a filled default's included, past what the \
       build's stack is sized for"
    ),
  };
  let kind = DiagnosticKind::Unsupported;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message)
    .help(
      "name the type with an alias in Rust, and map this position to it with `@repr(lang: \
       \"rust\", type: \"crate::Alias\")`",
    )
    .build()
}

#[cfg(test)]
mod tests;
