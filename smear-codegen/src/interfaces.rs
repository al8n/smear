//! What the tree's interfaces are: who implements each, and whether it has a value enum.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{Def, DefId, DefKind, MemberId, Model, TyKind, TypeExprId};

use crate::{
  options::InterfaceOptions,
  outline::Outline,
  types::Seen,
  walk::{Disposition, Kind},
};

/// An `implements` entry that names an interface or a marker the tree writes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Entry {
  pub(crate) interface: DefId,
  pub(crate) at: TypeExprId,
}

/// Why an interface has no value enum.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NoValue {
  /// It has a type parameter: the enum would need a variant for each instantiation.
  Parameters,
  /// `InterfaceOptions::with_value_enum(false)`.
  Off,
  /// This generic object implements it: the enum would need a variant for each instantiation.
  Generic(DefId),
  /// This object implements it and is held as another Rust type, of which the generator knows no
  /// getter.
  Held(DefId),
  /// This object implements it, and this tree does not write the object.
  NotHere(DefId),
}

/// An interface with fields, as the tree writes it.
struct Interface {
  implementors: Vec<(DefId, TypeExprId)>,
  value: Result<(), NoValue>,
}

/// The interfaces, and the markers with no type parameter, that the tree writes, and what lists them.
pub(crate) struct Interfaces {
  interfaces: BTreeMap<DefId, Interface>,
  /// What each object and interface that the tree writes lists.
  entries: BTreeMap<DefId, Vec<Entry>>,
  /// The same as pairs, the one that lists first.
  pairs: BTreeSet<(DefId, DefId)>,
  /// The members of each object that lists an interface with fields, by their schema names.
  storages: BTreeMap<DefId, BTreeMap<String, MemberId>>,
  /// The markers, each with every definition that lists it, and its entry, in id order.
  markers: BTreeMap<DefId, Vec<(DefId, TypeExprId)>>,
}

impl Interfaces {
  /// Reads the entries as they are written: the analysis refuses an object that lists an interface
  /// and not what that one lists, so each list is whole. `routes` are the run's.
  pub(crate) fn build(
    model: &Model,
    outline: &Outline,
    routes: Seen<'_>,
    options: &InterfaceOptions,
  ) -> Self {
    let written = |id: DefId| {
      outline.disposition(id) == Disposition::Emit(Kind::Interface)
        && (!model.def(id).is_marker() || model.def(id).type_params().next().is_none())
    };
    let mut interfaces: BTreeMap<DefId, Interface> = model
      .defs()
      .into_iter()
      .filter(|&id| written(id) && !model.def(id).is_marker())
      .map(|id| {
        let value = if model.def(id).type_params().next().is_some() {
          Err(NoValue::Parameters)
        } else if options.value_enum() {
          Ok(())
        } else {
          Err(NoValue::Off)
        };
        (
          id,
          Interface {
            implementors: Vec::new(),
            value,
          },
        )
      })
      .collect();
    let mut markers: BTreeMap<DefId, Vec<(DefId, TypeExprId)>> = model
      .defs()
      .into_iter()
      .filter(|&id| written(id) && model.def(id).is_marker())
      .map(|id| (id, Vec::new()))
      .collect();
    if !markers.is_empty() {
      for id in model.defs() {
        for entry in listed(model, model.def(id)) {
          #[cfg(test)]
          crate::steps::tick();
          if let Some(listers) = markers.get_mut(&entry.interface) {
            listers.push((id, entry.at));
          }
        }
      }
    }
    let mut entries = BTreeMap::new();
    let mut pairs = BTreeSet::new();
    let mut storages = BTreeMap::new();
    for id in model.defs() {
      let object = match outline.in_program(id) {
        Disposition::Emit(Kind::Object) | Disposition::Extern(Kind::Object) => true,
        Disposition::Emit(Kind::Interface) => false,
        _ => continue,
      };
      let def = model.def(id);
      let listed: Vec<Entry> = listed(model, def)
        .filter(|entry| written(entry.interface))
        .collect();
      let here = matches!(outline.disposition(id), Disposition::Emit(_));
      if object {
        let none = if def.type_params().next().is_some() {
          Err(NoValue::Generic(id))
        } else if routes.is_routed(id) {
          Err(NoValue::Held(id))
        } else if !here {
          Err(NoValue::NotHere(id))
        } else {
          Ok(())
        };
        for entry in &listed {
          #[cfg(test)]
          crate::steps::tick();
          if let Some(interface) = interfaces.get_mut(&entry.interface) {
            interface.implementors.push((id, entry.at));
            interface.value = interface.value.and(none);
          }
        }
      }
      if here {
        pairs.extend(listed.iter().map(|entry| (id, entry.interface)));
        if object
          && listed
            .iter()
            .any(|entry| interfaces.contains_key(&entry.interface))
        {
          let members = outline.members(id).iter();
          let by_name = members.map(|&member| {
            #[cfg(test)]
            crate::steps::tick();
            (String::from(model.member(member).name()), member)
          });
          storages.insert(id, by_name.collect());
        }
        entries.insert(id, listed);
      }
    }
    Self {
      interfaces,
      entries,
      pairs,
      storages,
      markers,
    }
  }

  /// Takes out the entries `again`, each of which is one Rust trait with an earlier one of its
  /// definition: one impl serves both, and one supertrait.
  pub(crate) fn join(&mut self, again: &BTreeSet<TypeExprId>) {
    if again.is_empty() {
      return;
    }
    for entries in self.entries.values_mut() {
      entries.retain(|entry| !again.contains(&entry.at));
    }
    for interface in self.interfaces.values_mut() {
      interface.implementors.retain(|(_, at)| !again.contains(at));
    }
  }

  /// Whether the tree has an interface with fields, and so the trait `Typename`.
  pub(crate) fn any(&self) -> bool {
    !self.interfaces.is_empty()
  }

  /// The interfaces with fields, in id order.
  pub(crate) fn ids(&self) -> impl Iterator<Item = DefId> {
    self.interfaces.keys().copied()
  }

  /// Whether `def` is an interface with fields that the tree writes a trait for.
  pub(crate) fn has_trait(&self, def: DefId) -> bool {
    self.interfaces.contains_key(&def)
  }

  /// Whether the tree writes a trait for `def`: an interface with fields or a marker.
  pub(crate) fn is_written(&self, def: DefId) -> bool {
    self.has_trait(def) || self.markers.contains_key(&def)
  }

  /// Every definition that lists the marker `def`, with its entry, in id order, whatever the tree
  /// makes of it; `None` when `def` is no marker that the tree writes.
  pub(crate) fn listers(&self, def: DefId) -> Option<&[(DefId, TypeExprId)]> {
    self.markers.get(&def).map(Vec::as_slice)
  }

  /// What `def`, an object or an interface, lists: interfaces with fields and markers, in the order
  /// written.
  pub(crate) fn entries(&self, def: DefId) -> &[Entry] {
    self.entries.get(&def).map_or(&[], Vec::as_slice)
  }

  /// Each object and interface that the tree writes, in id order.
  pub(crate) fn listing(&self) -> impl Iterator<Item = DefId> {
    self.entries.keys().copied()
  }

  /// The field of `object`, one the tree writes, that has the schema name `name`: what the getter of
  /// an interface's field of that name reads.
  pub(crate) fn storage(&self, object: DefId, name: &str) -> Option<MemberId> {
    #[cfg(test)]
    crate::steps::tick();
    self.storages.get(&object)?.get(name).copied()
  }

  /// The interfaces with fields among the [`entries`](Self::entries) of `def`.
  pub(crate) fn listed(&self, def: DefId) -> impl Iterator<Item = Entry> {
    self
      .entries(def)
      .iter()
      .copied()
      .filter(|entry| self.has_trait(entry.interface))
  }

  /// Whether `def` is `interface` or lists it.
  pub(crate) fn is(&self, def: DefId, interface: DefId) -> bool {
    def == interface || self.pairs.contains(&(def, interface))
  }

  /// Each object that lists `interface`, with its entry, in id order: one that this tree does not
  /// write, too. An object has a pair for each instantiation it lists of one with type parameters.
  pub(crate) fn implementors(&self, interface: DefId) -> &[(DefId, TypeExprId)] {
    self
      .interfaces
      .get(&interface)
      .map_or(&[], |interface| interface.implementors.as_slice())
  }

  /// Where `object` stands among the [`implementors`](Self::implementors) of `interface`, one with a
  /// value enum, which it lists once.
  pub(crate) fn implementor(&self, interface: DefId, object: DefId) -> Option<usize> {
    #[cfg(test)]
    crate::steps::tick();
    let implementors = self.implementors(interface);
    implementors
      .binary_search_by_key(&object, |&(id, _)| id)
      .ok()
  }

  /// Whether `interface` has a value enum.
  pub(crate) fn value_enum(&self, interface: DefId) -> Result<(), NoValue> {
    self
      .interfaces
      .get(&interface)
      .map_or(Err(NoValue::Off), |interface| interface.value)
  }

  /// Whether the tree writes a value enum for `def`.
  pub(crate) fn has_value(&self, def: DefId) -> bool {
    self.value_enum(def).is_ok()
  }
}

/// Each interface that `def` lists by a name, whatever the tree makes of it.
fn listed<'a>(model: &'a Model, def: Def<'a>) -> impl Iterator<Item = Entry> + 'a {
  def.implements().iter().filter_map(move |&at| {
    let TyKind::Named(named) = model.ty(model.type_expr(at).ty()).kind() else {
      return None;
    };
    let interface = named.def();
    (model.def(interface).kind() == DefKind::Interface).then_some(Entry { interface, at })
  })
}

pub(crate) mod getters;
pub(crate) mod meet;
pub(crate) mod places;

#[cfg(test)]
mod tests;
