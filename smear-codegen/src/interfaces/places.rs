//! Where in the schema the parts of an interface's items stand, and of the impls of its trait.

use std::collections::BTreeMap;

use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, Model};
use syn::{Item, Path, PathArguments, ext::IdentExt};
use tokora::diagnostic::Location;

use crate::{
  driver::{Tables, self_name},
  outline::Whose,
  print::{Emitted, parts::Part},
  spans::SpanKind,
};

/// What a part's place is found by, each read once for the whole tree.
pub(crate) struct ThroughInterfaces {
  /// The interface each trait's path names, as the module of the definition beside it spells it: a
  /// definition's own, and those it lists.
  traits: BTreeMap<(DefId, String), DefId>,
  /// The entry each variant of a value enum is for, by the interface, the instance and the variant's name.
  variants: BTreeMap<(DefId, u32, String), Location>,
}

/// `path`, a trait's, as a key: what it passes for the trait's type parameters is no part of it.
fn spelled(path: &Path) -> String {
  let mut path = path.clone();
  if let Some(last) = path.segments.last_mut() {
    last.arguments = PathArguments::None;
  }
  path.to_token_stream().to_string()
}

impl ThroughInterfaces {
  /// Reads `tables`, which are whole.
  pub(crate) fn new(model: &Model, tables: &Tables) -> Self {
    let interfaces = tables.interfaces();
    let (mut traits, mut variants) = (BTreeMap::new(), BTreeMap::new());
    for def in interfaces.listing() {
      let from = Some(model.def(def).module());
      let own = interfaces.has_trait(def).then_some(def);
      let listed = interfaces.listed(def).map(|entry| entry.interface);
      for interface in own.into_iter().chain(listed) {
        #[cfg(test)]
        crate::steps::tick();
        if let Some(path) = tables.tree().path_to(model, from, interface) {
          traits.insert((def, spelled(&path)), interface);
        }
      }
    }
    for interface in interfaces.ids() {
      for (of, instance) in interfaces.enums(interface) {
        let names = tables.names().value_variants(interface, of);
        for (&(_, entry), name) in instance.implementors.iter().zip(names) {
          #[cfg(test)]
          crate::steps::tick();
          if let Some(name) = name {
            let at = model.type_expr(entry).location();
            variants.insert((interface, of, name.unraw().to_string()), at);
          }
        }
      }
    }
    Self { traits, variants }
  }

  /// Where `part` came from when `emitted` is written for an interface: a method of its trait, at the
  /// interface's field; one of an impl of the trait, at the object's field it reads, or, for the value
  /// enum, at the interface's; and a variant or a method of the value enum, at the entry of the object
  /// it is for.
  pub(crate) fn place(
    &self,
    model: &Model,
    tables: &Tables,
    emitted: &Emitted,
    part: &Part,
  ) -> Option<Location> {
    let def = emitted.def?;
    let interfaces = tables.interfaces();
    // The interface's field whose getter the method is, or the object's that answers it.
    let read = |interface: DefId, object: Option<DefId>| {
      let field = tables.getters(interface).read_by(&part.name)?;
      let read = match object {
        Some(object) => interfaces.storage(object, model.member(field).name())?,
        None => field,
      };
      Some(model.member(read).location())
    };
    let own = |name| tables.names().instance(def, name);
    match (&emitted.item, part.kind) {
      (Item::Trait(item), SpanKind::Method) if tables.rust_name(def) == Some(&item.ident) => {
        read(def, None)
      }
      (Item::Impl(item), SpanKind::Method) if let Some((trait_, _)) = &item.trait_ => {
        let &interface = self.traits.get(&(def, spelled(trait_)))?;
        read(interface, (!interfaces.has_trait(def)).then_some(def))
      }
      (Item::Enum(item), SpanKind::Variant) => {
        let key = (def, own(&item.ident)?, part.name.clone());
        self.variants.get(&key).copied()
      }
      (Item::Impl(item), SpanKind::Method) => {
        let at = own(self_name(item)?)?;
        tables.claims().method_at(Whose::Def(def), at, &part.name)
      }
      _ => None,
    }
  }
}
