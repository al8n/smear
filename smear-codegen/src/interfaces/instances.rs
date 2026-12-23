//! The instantiations of the interfaces with type parameters: which this run names, and when two types of
//! the schema are one.

use std::collections::BTreeSet;

use smear_compiler::graphqlx::{
  Def, DefId, DefKind, Model, NamePart, TyId, TyKind, TypeExprId, TypeExprKind, instance_name,
  list_name,
};
use tokora::diagnostic::Location;

use crate::{
  interfaces::{Interfaces, listed},
  names::spelled,
  outline::Outline,
  types::{
    Seen,
    generics::{Generics, emitted_default_flags, generic_traits},
    position_repr,
    size::Sizes,
    written_args,
  },
  walk::{Disposition, Kind},
};

/// A type of the schema in its normal form: each `!` that Rust does not show is left out, and each
/// definition is by its id. Two types of one form are one Rust type, and one instance. The name of an
/// instance's enum is read off it too.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct Shown {
  /// The definition; `None` for a list.
  head: Option<DefId>,
  /// Its arguments, or the list's element.
  held: Vec<Self>,
  /// A `!` that Rust shows.
  non_null: bool,
}

impl Shown {
  /// `ty`, whose own `!` is shown when `shows` says so; `None` when it names a type parameter.
  fn read(model: &Model, generics: &Generics, ty: TyId, shows: bool) -> Option<Self> {
    #[cfg(test)]
    crate::steps::tick();
    let ty = model.ty(ty);
    let (head, held) = match ty.kind() {
      TyKind::List(element) => (None, vec![Self::read(model, generics, element, true)?]),
      TyKind::Named(named) => {
        let def = named.def();
        // A key of a map and a member of a set are never null, however they are written.
        let keyed = model.def(def).collection().is_some();
        let args = (0..).zip(named.args()).map(|(index, &arg)| {
          let hidden = generics.is_plain(def, index) || (keyed && index == 0);
          Self::read(model, generics, arg, !hidden)
        });
        (Some(def), args.collect::<Option<_>>()?)
      }
      _ => return None,
    };
    Some(Self {
      head,
      held,
      non_null: shows && ty.non_null(),
    })
  }

  /// The instance that `ty`, an interface's type, is of.
  pub(crate) fn instance(model: &Model, generics: &Generics, ty: TyId) -> Option<Self> {
    Self::read(model, generics, ty, false)
  }

  /// Its arguments, or a list's element, each with its name and whether its `!` is told, where
  /// `definition` answers a definition's name.
  pub(crate) fn args(&self, definition: &dyn Fn(DefId) -> String) -> Vec<(String, bool)> {
    let args = self.held.iter();
    args
      .map(|arg| (arg.name(definition), arg.non_null))
      .collect()
  }

  /// Its name, but for its own `!`, which what holds it tells.
  fn name(&self, definition: &dyn Fn(DefId) -> String) -> String {
    let args = self.args(definition);
    let mut args = args
      .iter()
      .map(|(arg, non_null)| NamePart::new(arg).with_non_null(*non_null));
    match self.head {
      Some(head) => instance_name(&definition(head), args),
      // A list holds its element alone.
      None => args.next().map(list_name).unwrap_or_default(),
    }
  }
}

/// A type that names an interface, where this run maps it.
pub(crate) struct Named {
  pub(crate) interface: DefId,
  /// `None` for an interface with no parameter.
  pub(crate) ty: Option<TyId>,
  pub(crate) args: Vec<TyId>,
  /// The type as the schema writes it, without its own `!`.
  pub(crate) written: String,
  pub(crate) shown: Shown,
  pub(crate) at: Location,
}

impl Named {
  /// The one instance of `interface`, which has no parameter.
  pub(crate) fn plain(interface: Def<'_>) -> Self {
    Self {
      interface: interface.id(),
      ty: None,
      args: Vec::new(),
      written: String::from(interface.name()),
      shown: Shown {
        head: Some(interface.id()),
        held: Vec::new(),
        non_null: false,
      },
      at: interface.location(),
    }
  }
}

/// Finds the types that name an interface with parameters among those that a run maps.
struct Finder<'f> {
  model: &'f Model,
  interfaces: &'f Interfaces,
  generics: &'f Generics,
  routes: Seen<'f>,
  /// The types read, each once.
  read: BTreeSet<TyId>,
  out: Vec<Named>,
}

impl Finder<'_> {
  /// Reads the type written at `at` and all that it holds, or, for a trait's, what it passes alone.
  fn position(&mut self, at: TypeExprId, whole: bool) {
    let model = self.model;
    let ty = model.type_expr(at).ty();
    let mut stack = vec![(ty, Some(at))];
    if !whole {
      stack.clear();
      self.args(ty, Some(at), &mut stack);
    }
    while let Some((ty, written)) = stack.pop() {
      #[cfg(test)]
      crate::steps::tick();
      if !self.read.insert(ty) {
        continue;
      }
      match model.ty(ty).kind() {
        TyKind::List(element) => {
          let inner = written.and_then(|at| match model.type_expr(at).kind() {
            TypeExprKind::List(inner) => Some(inner),
            _ => None,
          });
          stack.push((element, inner));
        }
        TyKind::Named(named) => {
          if !self.routes.is_routed(named.def()) {
            self.name(ty, written, at);
          } else if !self.routes.is_generic_routed(named.def()) {
            continue;
          }
          self.args(ty, written, &mut stack);
        }
        _ => {}
      }
    }
  }

  /// Puts what `ty` passes on `stack`, the first on top, each with where it is written.
  fn args(
    &self,
    ty: TyId,
    written: Option<TypeExprId>,
    stack: &mut Vec<(TyId, Option<TypeExprId>)>,
  ) {
    if let TyKind::Named(named) = self.model.ty(ty).kind() {
      let written = written_args(self.model, written);
      let args = named.args().iter().enumerate();
      let args = args.map(|(index, &arg)| (arg, written.get(index).copied()));
      stack.extend(args.rev());
    }
  }

  /// Keeps `ty` when it is a closed instantiation of an interface that the run writes, where `written` is
  /// its own occurrence and `around` the one it is read from.
  fn name(&mut self, ty: TyId, written: Option<TypeExprId>, around: TypeExprId) {
    let model = self.model;
    let TyKind::Named(named) = model.ty(ty).kind() else {
      return;
    };
    if named.args().is_empty() || !self.interfaces.has_trait(named.def()) {
      return;
    }
    let Some(shown) = Shown::instance(model, self.generics, ty) else {
      return;
    };
    let own = written.filter(|&at| matches!(model.type_expr(at).kind(), TypeExprKind::Named(_)));
    let mut text = own.map_or_else(|| spelled_type(model, ty), |at| spelled(model, at));
    if text.ends_with('!') {
      text.pop();
    }
    self.out.push(Named {
      interface: named.def(),
      ty: Some(ty),
      args: named.args().to_vec(),
      written: text,
      shown,
      at: model.type_expr(written.unwrap_or(around)).location(),
    });
  }
}

/// `ty` as the schema could write it.
fn spelled_type(model: &Model, ty: TyId) -> String {
  let ty = model.ty(ty);
  let mut out = match ty.kind() {
    TyKind::List(element) => format!("[{}]", spelled_type(model, element)),
    TyKind::Named(named) => {
      let args: Vec<String> = named
        .args()
        .iter()
        .map(|&arg| spelled_type(model, arg))
        .collect();
      let name = model.def(named.def()).name();
      if args.is_empty() {
        String::from(name)
      } else {
        format!("{name}<{}>", args.join(", "))
      }
    }
    _ => String::new(),
  };
  if ty.non_null() {
    out.push('!');
  }
  out
}

/// Each type that names an interface with parameters among those that this run maps, at any depth, in the
/// model's order: what its items hold and pass on, and what its objects implement. An interface's own field
/// of an interface lends a trait object, which needs no enum.
pub(crate) fn named(
  model: &Model,
  outline: &Outline,
  interfaces: &Interfaces,
  generics: &Generics,
  routes: Seen<'_>,
  sizes: &Sizes,
) -> Vec<Named> {
  let mut finder = Finder {
    model,
    interfaces,
    generics,
    routes,
    read: BTreeSet::new(),
    out: Vec::new(),
  };
  for id in model.defs() {
    let def = model.def(id);
    for (at, of) in generic_traits(model, def) {
      if interfaces.passes(outline, routes, id, of) {
        finder.position(at, false);
      }
    }
    let Disposition::Emit(
      Kind::Object
      | Kind::InputObject { .. }
      | Kind::Union
      | Kind::Constant
      | Kind::Alias
      | Kind::Interface,
    ) = outline.disposition(id)
    else {
      continue;
    };
    let defaults = def
      .type_params()
      .zip(emitted_default_flags(model, def, sizes))
      .filter_map(|(param, emitted)| param.default().filter(|_| emitted));
    for at in defaults {
      finder.position(at, true);
    }
    for &member in outline.members(id) {
      let member = model.member(member);
      if position_repr(model, member).is_none()
        && let Some(at) = member.ty()
      {
        let lent = def.kind() == DefKind::Interface
          && matches!(
            model.ty(model.type_expr(at).ty()).kind(),
            TyKind::Named(named)
              if interfaces.is_lent(named.def()) && !routes.is_routed(named.def())
          );
        finder.position(at, !lent);
      }
    }
    let others = def.union_members().iter().copied();
    let others = others.chain(def.constant().map(|constant| constant.ty()));
    for at in others.chain(def.aliased()) {
      finder.position(at, true);
    }
    if def.kind() == DefKind::Object {
      for entry in listed(model, def) {
        // Its trait stands whatever a position of the interface holds.
        finder.name(model.type_expr(entry.at).ty(), Some(entry.at), entry.at);
      }
    }
  }
  finder.out
}
