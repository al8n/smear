//! What the tree's interfaces are: who implements each, and whether it has a value enum.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{Def, DefId, DefKind, MemberId, Model, TyId, TyKind, TypeExprId};
use tokora::diagnostic::Location;

use crate::{
  WrittenDef,
  interfaces::instances::{Named, Shown},
  options::InterfaceOptions,
  outline::{Outline, Place},
  types::{Seen, generics::Generics},
  walk::{Disposition, Kind},
};

/// An `implements` entry that names an interface or a marker whose trait the tree can name.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Entry {
  pub(crate) interface: DefId,
  pub(crate) at: TypeExprId,
}

/// Why an interface has no value enum.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NoValue {
  /// The position names a type parameter of its own: each closed instantiation has an enum, and an open
  /// one has none.
  Parameters,
  /// `InterfaceOptions::with_value_enum(false)`.
  Off,
  /// This generic object implements it: the enum would need a variant for each instantiation.
  Generic(DefId),
  /// This object implements it and is held as another Rust type, of which the generator knows no
  /// getter.
  Held(DefId),
  /// This object implements it, and this tree does not write the object: the plan skips it, or its item
  /// is elsewhere.
  NotHere(DefId),
  /// The run that wrote the interface gives it none, for a reason that its record holds.
  There,
}

/// An interface with fields, as the tree writes it.
struct Interface {
  implementors: Vec<(DefId, TypeExprId)>,
  /// Why none of its instances has a value enum.
  whole: Result<(), NoValue>,
  instances: Vec<Instance>,
  /// Whether each instance that an object of this run lists has a value enum.
  ext: bool,
}

/// An interface as one value enum holds it: at one list of arguments, when it has parameters.
pub(crate) struct Instance {
  /// The arguments of a type of the schema that is this instance, the first in the model's order; empty
  /// for an interface with no parameter.
  pub(crate) args: Vec<TyId>,
  /// That type, as the schema writes it without its own `!`.
  pub(crate) written: String,
  /// Its name between the interface's and the suffix, and where a report of it stands.
  pub(crate) shown: Shown,
  pub(crate) at: Location,
  /// Each object that lists it, with its first entry that does, in id order: one that this tree does not
  /// write, too.
  pub(crate) implementors: Vec<(DefId, TypeExprId)>,
  /// Whether it has an enum, and why not.
  pub(crate) value: Result<(), NoValue>,
}

/// The interfaces and the markers that the tree writes, and what lists them.
pub(crate) struct Interfaces {
  interfaces: BTreeMap<DefId, Interface>,
  /// Which instance each type is that names an interface with parameters.
  by_type: BTreeMap<TyId, u32>,
  /// The objects that cost what they list its value enum, and why.
  speak: BTreeMap<DefId, NoValue>,
  /// What each object and interface that the tree writes lists.
  entries: BTreeMap<DefId, Vec<Entry>>,
  /// Each object and interface with each that it lists, where one tree writes both: there is an impl, or
  /// a supertrait, to lean on.
  pairs: BTreeSet<(DefId, DefId)>,
  /// The members of each object that lists an interface with fields, by their schema names.
  storages: BTreeMap<DefId, BTreeMap<String, MemberId>>,
  /// The markers, each with every definition that lists it, and its entry, in id order.
  markers: BTreeMap<DefId, Vec<(DefId, TypeExprId)>>,
  /// The same for the markers that another tree, or another crate, holds.
  markers_elsewhere: BTreeMap<DefId, Vec<(DefId, TypeExprId)>>,
  /// The interfaces with fields that another run of this build wrote, each with whether it has a value
  /// enum there. Everything that implements one is found with it.
  found: BTreeMap<DefId, Result<(), NoValue>>,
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
    // Where the trait of an interface is; `None` for one that this release does not name.
    let trait_at = |id: DefId| {
      let (Disposition::Emit(Kind::Interface) | Disposition::Extern(Kind::Interface)) =
        outline.disposition(id)
      else {
        return None;
      };
      let place = outline.place(id);
      let named = model.def(id).is_marker() || matches!(place, Place::Here | Place::OtherTree);
      named.then_some(place)
    };
    let written = |id: DefId| trait_at(id) == Some(Place::Here);
    let mut interfaces: BTreeMap<DefId, Interface> = model
      .defs()
      .into_iter()
      .filter(|&id| written(id) && !model.def(id).is_marker())
      .map(|id| {
        let whole = if options.value_enum() {
          Ok(())
        } else {
          Err(NoValue::Off)
        };
        let interface = Interface {
          implementors: Vec::new(),
          whole,
          instances: Vec::new(),
          ext: false,
        };
        (id, interface)
      })
      .collect();
    let mut markers: BTreeMap<DefId, Vec<(DefId, TypeExprId)>> = model
      .defs()
      .into_iter()
      .filter(|&id| written(id) && model.def(id).is_marker())
      .map(|id| (id, Vec::new()))
      .collect();
    let mut markers_elsewhere: BTreeMap<DefId, Vec<(DefId, TypeExprId)>> = model
      .defs()
      .into_iter()
      .filter(|&id| model.def(id).is_marker() && trait_at(id).is_some_and(Place::is_elsewhere))
      .map(|id| (id, Vec::new()))
      .collect();
    if !(markers.is_empty() && markers_elsewhere.is_empty()) {
      for id in model.defs() {
        for entry in listed(model, model.def(id)) {
          #[cfg(test)]
          crate::steps::tick();
          let listers = markers
            .get_mut(&entry.interface)
            .or_else(|| markers_elsewhere.get_mut(&entry.interface));
          if let Some(listers) = listers {
            listers.push((id, entry.at));
          }
        }
      }
    }
    let found = model
      .defs()
      .into_iter()
      .filter(|&id| !model.def(id).is_marker() && trait_at(id) == Some(Place::OtherTree))
      .map(|id| {
        let value = outline.found(id).and_then(WrittenDef::value_path);
        (id, value.map(|_| ()).ok_or(NoValue::There))
      })
      .collect();
    let mut entries = BTreeMap::new();
    let mut pairs = BTreeSet::new();
    let mut storages = BTreeMap::new();
    let mut speak = BTreeMap::new();
    for id in model.defs() {
      let object = match outline.in_program(id) {
        Disposition::Emit(Kind::Object) | Disposition::Extern(Kind::Object) => true,
        Disposition::Emit(Kind::Interface) | Disposition::Extern(Kind::Interface) => false,
        _ => continue,
      };
      let def = model.def(id);
      let listed: Vec<Entry> = listed(model, def)
        .filter(|entry| trait_at(entry.interface).is_some())
        .collect();
      let place = outline.place(id);
      let here = place == Place::Here;
      if object {
        let generic = def.type_params().next().is_some();
        let none = if generic {
          Some(NoValue::Generic(id))
        } else if routes.is_routed(id) {
          Some(NoValue::Held(id))
        } else {
          (!here).then_some(NoValue::NotHere(id))
        };
        if let Some(none) = none {
          speak.insert(id, none);
        }
        for entry in &listed {
          #[cfg(test)]
          crate::steps::tick();
          if let Some(interface) = interfaces.get_mut(&entry.interface) {
            interface.implementors.push((id, entry.at));
            // It holds any instance, for some arguments, so it speaks for each.
            let of = model.def(entry.interface);
            if generic && of.type_params().next().is_some() {
              interface.whole = interface.whole.and(Err(NoValue::Generic(id)));
            }
          }
        }
      }
      if matches!(place, Place::Here | Place::OtherTree) {
        // The outline asked that a found interface and what lists it are of one run.
        let both = listed
          .iter()
          .filter(|entry| trait_at(entry.interface) == Some(place));
        pairs.extend(both.map(|entry| (id, entry.interface)));
      }
      if here {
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
      by_type: BTreeMap::new(),
      speak,
      entries,
      pairs,
      storages,
      markers,
      markers_elsewhere,
      found,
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

  /// Whether `def` is an interface with fields whose trait object a getter here can lend: the tree
  /// writes its trait, or finds it.
  pub(crate) fn is_lent(&self, def: DefId) -> bool {
    self.has_trait(def) || self.found.contains_key(&def)
  }

  /// Whether the tree writes a trait for `def`: an interface with fields or a marker.
  pub(crate) fn is_written(&self, def: DefId) -> bool {
    self.has_trait(def) || self.markers.contains_key(&def)
  }

  /// Whether the tree can name the trait of `def` where it stands, here or elsewhere: one that a bound
  /// and an entry may name.
  pub(crate) fn is_named(&self, def: DefId) -> bool {
    self.is_written(def) || self.is_marker_elsewhere(def) || self.found.contains_key(&def)
  }

  /// Whether this run maps what a bound or an entry of `of` passes to `interface`, whose trait it names:
  /// for an item that it writes, and for a marker's impl for another tree's item or for the Rust type that
  /// holds a definition.
  pub(crate) fn passes(
    &self,
    outline: &Outline,
    routes: Seen<'_>,
    of: DefId,
    interface: DefId,
  ) -> bool {
    let marker = !self.is_lent(interface);
    self.is_named(interface)
      && match outline.place(of) {
        Place::Here => true,
        Place::OtherTree => marker,
        Place::OtherCrate | Place::Nowhere => marker && routes.is_routed(of),
      }
  }

  /// Whether `def` is a marker that another tree, or another crate, holds, and that this one names.
  pub(crate) fn is_marker_elsewhere(&self, def: DefId) -> bool {
    self.markers_elsewhere.contains_key(&def)
  }

  /// Each marker that the tree writes, with what [`listers`](Self::listers) answers of it.
  pub(crate) fn markers(&self) -> impl Iterator<Item = (DefId, &[(DefId, TypeExprId)])> {
    let markers = self.markers.iter();
    markers.map(|(&id, listers)| (id, listers.as_slice()))
  }

  /// The same for each marker that another tree, or another crate, holds.
  pub(crate) fn markers_elsewhere(&self) -> impl Iterator<Item = (DefId, &[(DefId, TypeExprId)])> {
    let markers = self.markers_elsewhere.iter();
    markers.map(|(&id, listers)| (id, listers.as_slice()))
  }

  /// Every definition that lists the marker `def`, with its entry, in id order, whatever the tree
  /// makes of it; `None` when `def` is no marker that the tree writes.
  pub(crate) fn listers(&self, def: DefId) -> Option<&[(DefId, TypeExprId)]> {
    self.markers.get(&def).map(Vec::as_slice)
  }

  /// What `def`, an object or an interface that the tree writes, lists: interfaces with fields and
  /// markers, wherever their traits are, in the order written.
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

  /// Whether `def` is `interface`, or lists it and one tree writes both.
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

  /// The instances of `interface`, one that the tree writes: one when it has no parameter, and otherwise
  /// each closed one that this run names.
  pub(crate) fn instances(&self, interface: DefId) -> &[Instance] {
    self
      .interfaces
      .get(&interface)
      .map_or(&[], |interface| interface.instances.as_slice())
  }

  /// The instances of `interface` that have a value enum here, by their places.
  pub(crate) fn enums(&self, interface: DefId) -> impl Iterator<Item = (u32, &Instance)> {
    let instances = (0..).zip(self.instances(interface));
    instances.filter(|(_, instance)| instance.value.is_ok())
  }

  /// Which instance of its interface the type `ty` is, its own `!` aside: `None` when it names a
  /// parameter.
  pub(crate) fn instance_of(&self, model: &Model, ty: TyId) -> Option<u32> {
    let TyKind::Named(named) = model.ty(ty).kind() else {
      return None;
    };
    if named.args().is_empty() {
      return Some(0);
    }
    self.by_type.get(&ty).copied()
  }

  /// Where `object` stands among those that list the instance `at` of `interface`.
  pub(crate) fn implementor(&self, interface: DefId, at: u32, object: DefId) -> Option<usize> {
    #[cfg(test)]
    crate::steps::tick();
    let implementors = &self.instances(interface).get(at as usize)?.implementors;
    implementors
      .binary_search_by_key(&object, |&(id, _)| id)
      .ok()
  }

  /// Whether the instance `at` of `interface` has a value enum, here or in the tree it is found in.
  pub(crate) fn value_enum(&self, interface: DefId, at: Option<u32>) -> Result<(), NoValue> {
    if let Some(&found) = self.found.get(&interface) {
      return found;
    }
    let Some(written) = self.interfaces.get(&interface) else {
      return Err(NoValue::Off);
    };
    written.whole?;
    let instance = at.and_then(|at| written.instances.get(at as usize));
    instance.map_or(Err(NoValue::Parameters), |instance| instance.value)
  }

  /// Whether the extension trait of `interface` answers a value enum: every implementor gives the
  /// associated type, so each instance that an object of this run lists has one.
  pub(crate) fn ext_has_value(&self, interface: DefId) -> bool {
    let written = self.interfaces.get(&interface);
    written.is_some_and(|written| written.ext)
  }

  /// Takes in the instances that `named` lists, in the model's order: every closed type that this run
  /// maps and that names an interface with parameters. `generics` says the normal form of an entry.
  pub(crate) fn instantiate(&mut self, model: &Model, generics: &Generics, named: Vec<Named>) {
    let mut places: BTreeMap<Shown, (DefId, u32)> = BTreeMap::new();
    let plain = self.interfaces.keys().map(|&id| model.def(id));
    let plain = plain.filter(|def| def.type_params().next().is_none());
    let plain: Vec<Named> = plain.map(Named::plain).collect();
    for one in plain.into_iter().chain(named) {
      #[cfg(test)]
      crate::steps::tick();
      let Some(interface) = self.interfaces.get_mut(&one.interface) else {
        continue;
      };
      let instances = &mut interface.instances;
      let &mut (_, place) = places.entry(one.shown.clone()).or_insert_with(|| {
        instances.push(Instance {
          args: one.args,
          written: one.written,
          shown: one.shown,
          at: one.at,
          implementors: Vec::new(),
          value: Ok(()),
        });
        (one.interface, instances.len() as u32 - 1)
      });
      self.by_type.extend(one.ty.map(|ty| (ty, place)));
    }
    for interface in self.interfaces.values_mut() {
      for &(object, entry) in &interface.implementors {
        let shown = Shown::instance(model, generics, model.type_expr(entry).ty());
        let place = shown.and_then(|shown| places.get(&shown));
        let instance = place.and_then(|&(_, at)| interface.instances.get_mut(at as usize));
        if let Some(instance) = instance
          && instance.implementors.last().map(|&(id, _)| id) != Some(object)
        {
          instance.implementors.push((object, entry));
        }
      }
      for instance in &mut interface.instances {
        let mut objects = instance.implementors.iter();
        let none = objects.find_map(|(object, _)| self.speak.get(object));
        instance.value = interface.whole.and(none.map_or(Ok(()), |&none| Err(none)));
      }
      interface.ext = interface.whole.is_ok()
        && interface.instances.iter().all(|instance| {
          let mut objects = instance.implementors.iter();
          instance.value.is_ok() || !objects.any(|(object, _)| self.entries.contains_key(object))
        });
    }
  }
}

/// Each interface that `def` lists by a name, whatever the tree makes of it.
pub(crate) fn listed<'a>(model: &'a Model, def: Def<'a>) -> impl Iterator<Item = Entry> + 'a {
  def.implements().iter().filter_map(move |&at| {
    let TyKind::Named(named) = model.ty(model.type_expr(at).ty()).kind() else {
      return None;
    };
    let interface = named.def();
    (model.def(interface).kind() == DefKind::Interface).then_some(Entry { interface, at })
  })
}

pub(crate) mod apart;
pub(crate) mod getters;
pub(crate) mod instances;
pub(crate) mod marked;
pub(crate) mod meet;
pub(crate) mod places;

#[cfg(test)]
mod tests;
