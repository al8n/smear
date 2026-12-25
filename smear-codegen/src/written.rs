//! What a finished run wrote, which the next run of a build reads.

use std::{
  collections::{BTreeMap, BTreeSet},
  sync::Arc,
};

use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, DefKind, MemberId, Model, TyId, TyKind};
use syn::{Ident, ItemTrait, Path, TraitItem, ext::IdentExt};
use vitrina_codegen::ItemModel;

use crate::{
  Item, ItemBody, Place, Plan, Plugin, VariantOf,
  driver::Tables,
  held::Spelling,
  interfaces::apart::Markings,
  options::reparse,
  outline::package_of,
  plugin::Layouts,
  types::{compact, position_repr, why_no_value},
};

/// What a finished run wrote, by the ids of the analysis it read.
///
/// It is read off the items that the layout owner's hooks returned, and not off the plan. The plan of
/// a later run of the same build takes it in: [`Plan::find_in`].
#[derive(Clone, Debug)]
pub struct Written<'a> {
  model: &'a Model,
  record: Arc<Record>,
}

impl<'a> Written<'a> {
  /// `record`, of a run over the analysis that holds `model`.
  pub(crate) fn new(model: &'a Model, record: Record) -> Self {
    Self {
      model,
      record: Arc::new(record),
    }
  }

  /// What the run made of `def`; `None` when it has no item.
  pub fn def(&self, def: DefId) -> Option<&WrittenDef> {
    self.record.def(def)
  }

  /// Each definition that has an item, by id, one that the run found elsewhere included.
  pub fn defs(&self) -> impl Iterator<Item = &WrittenDef> {
    self.record.defs.values()
  }

  /// Whether the run read the analysis that holds `model`. Two models that are alive have two
  /// addresses, and the record keeps its own alive.
  pub(crate) fn is_of(&self, model: &Model) -> bool {
    core::ptr::eq(self.model, model)
  }

  /// What the next run reads.
  pub(crate) const fn record(&self) -> &Arc<Record> {
    &self.record
  }
}

/// One definition's item, as a run left it.
#[derive(Clone, Debug)]
pub struct WrittenDef {
  id: DefId,
  place: Place,
  /// The item's path, printed.
  path: String,
  /// By id.
  members: Vec<WrittenMember>,
  /// The form of each type parameter, in order.
  params: Vec<Form>,
  /// The last segment of each derive the item carries, without `r#`; `None` for an item whose text
  /// no run of this build has.
  derives: Option<BTreeSet<String>>,
  /// The plugins, by name, whose additions the item has.
  plugins: Arc<[String]>,
  /// The run that wrote it, as an address that no other live record has.
  run: Arc<()>,
  /// The path of an interface's value enum, printed.
  value: Option<String>,
  /// Why an interface has none.
  no_value: Option<String>,
  variants: Vec<WrittenVariant>,
}

/// In what form a generic item takes a parameter, and what it does with it.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Form {
  /// It is the argument's non-null type.
  pub(crate) plain: bool,
  /// It carries the bound of the tree that wrote it.
  pub(crate) bounded: bool,
  /// The item holds it inline.
  pub(crate) held: bool,
  /// The field that asks for a nullable argument.
  pub(crate) asks_null: Option<MemberId>,
}

impl WrittenDef {
  /// The definition.
  pub const fn id(&self) -> DefId {
    self.id
  }

  /// Where the item is, as that run saw it.
  pub const fn place(&self) -> Place {
    self.place
  }

  /// The item's path: from the crate's root when the run was told where its tree is, and otherwise
  /// from the tree's, `app::Post`. An interface's is its trait's.
  pub fn path(&self) -> Path {
    reparse(&self.path)
  }

  /// An interface's value enum, when the run wrote one, as [`path`](Self::path) spells the trait's.
  pub fn value_path(&self) -> Option<Path> {
    self.value.as_deref().map(reparse)
  }

  /// Every member the schema gives it, by id; empty for an item in another crate, since what that
  /// crate made of them is not known here, and for a union, whose members are types. An interface's
  /// field is held when the trait has its getter, or a trait that it extends does, and its name is the
  /// method's.
  pub fn members(&self) -> &[WrittenMember] {
    &self.members
  }

  /// The variants of a union's enum, or of an interface's value enum, in order; empty for any other, and
  /// for an item in another crate.
  pub fn variants(&self) -> &[WrittenVariant] {
    &self.variants
  }

  /// Why an interface has no value enum.
  pub(crate) fn no_value(&self) -> Option<&str> {
    self.no_value.as_deref()
  }

  /// Whether one run wrote this item and `other`.
  pub(crate) fn is_of_the_run_of(&self, other: &Self) -> bool {
    Arc::ptr_eq(&self.run, &other.run)
  }

  /// The path, printed.
  pub(crate) fn spelled(&self) -> &str {
    &self.path
  }

  /// The form of each type parameter, in order.
  pub(crate) fn params(&self) -> &[Form] {
    &self.params
  }

  /// Whether the item derives the trait of the name `name`; `None` when that is not known here.
  pub(crate) fn derives(&self, name: &str) -> Option<bool> {
    self.derives.as_ref().map(|derives| derives.contains(name))
  }

  /// Whether the item has what the plugin `name` adds.
  pub(crate) fn has_plugin(&self, name: &str) -> bool {
    self.plugins.iter().any(|plugin| plugin == name)
  }
}

/// One variant of a union's enum or of an interface's value enum, as a run left it.
#[derive(Clone, Debug)]
pub struct WrittenVariant {
  name: String,
  of: Option<VariantOf>,
}

impl WrittenVariant {
  /// Its name.
  pub fn name(&self) -> Ident {
    reparse(&self.name)
  }

  /// What it holds a value of; `None` for a variant that a hook added or renamed.
  pub const fn of(&self) -> Option<VariantOf> {
    self.of
  }
}

/// One member of a definition, as a run left it.
#[derive(Clone, Debug)]
pub struct WrittenMember {
  id: MemberId,
  name: Option<String>,
  state: MemberState,
}

impl WrittenMember {
  /// The member.
  pub const fn id(&self) -> MemberId {
    self.id
  }

  /// The name of its field or variant; `None` when the item does not have it.
  pub fn name(&self) -> Option<Ident> {
    self.name.as_deref().map(reparse)
  }

  /// What became of it.
  pub const fn state(&self) -> MemberState {
    self.state
  }
}

/// What a run made of a member.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum MemberState {
  /// The item holds it, by the type its layout owner gave it.
  Held,
  /// The item holds it, and its type names a definition that the run held as another type.
  HeldAs,
  /// The item does not have it. A field that a hook renamed is one that the owner added.
  LeftOut,
}

/// What a run keeps for the next: text and ids, so a plugin may borrow it.
#[derive(Debug)]
pub(crate) struct Record {
  /// Whether the run was told where its tree is.
  pub(crate) placed: bool,
  defs: BTreeMap<DefId, WrittenDef>,
  /// The type the run held each definition as, spelled from the crate's root.
  held: BTreeMap<DefId, String>,
  /// The impls of markers for types that no run writes: this run's, and those before it in its build.
  markings: Markings,
}

impl Record {
  /// The record of a run by `plan`, with `plugins`, read off `layouts`, its owner's final models of
  /// `filed`.
  pub(crate) fn read(
    model: &Model,
    tables: &Tables,
    plan: Option<&Plan<'_>>,
    plugins: &[&dyn Plugin],
    layouts: &Layouts<'_>,
    filed: &[Vec<Item>],
  ) -> Self {
    let root = plan.and_then(Plan::root);
    // A path from the tree's root, `self::app::Post`, as others spell it.
    let from_root = |path: &Path| {
      let below = path.segments.iter().skip(1);
      let below = below.map(|segment| segment.ident.to_string());
      let all: Vec<String> = root.map(compact).into_iter().chain(below).collect();
      all.join("::")
    };
    let ours: Arc<[String]> = plugins
      .iter()
      .map(|plugin| String::from(plugin.name()))
      .collect();
    let run = Arc::new(());
    let outline = tables.outline();
    let getters = getters(model, tables, filed);

    let mut defs = BTreeMap::new();
    for (id, items) in model.defs().into_iter().zip(filed) {
      #[cfg(test)]
      crate::steps::tick();
      let (def, place) = (model.def(id), outline.place(id));
      if let Some(found) = outline.found(id) {
        let mut found = found.clone();
        found.place = place;
        defs.insert(id, found);
        continue;
      }
      let Some(path) = tables.tree().path_to(model, None, id) else {
        continue;
      };
      let mut written = WrittenDef {
        id,
        place,
        path: String::new(),
        members: Vec::new(),
        params: forms(def, place, tables),
        derives: None,
        plugins: Arc::clone(&ours),
        run: Arc::clone(&run),
        value: None,
        no_value: None,
        variants: Vec::new(),
      };
      if place == Place::Here {
        written.path = from_root(&path);
        let members = outline.schema_members(id).iter();
        if def.kind() == DefKind::Interface {
          if trait_of(tables, id, items).is_none() {
            continue;
          }
          let methods = getters.get(&id);
          written.members = members
            .map(|&member| {
              let name = methods.and_then(|by| by.get(model.member(member).name()));
              written_member(model, tables, plan, name.cloned(), member)
            })
            .collect();
          let plain = def.type_params().next().is_none();
          let value = layouts.value(id).filter(|_| plain);
          written.derives = value.map(derives);
          let name = tables.names().value(id, 0).filter(|_| value.is_some());
          let path = name.and_then(|name| {
            let tree = tables.tree();
            tree.path_in(model, None, def.module(), name.clone())
          });
          written.value = path.map(|path| from_root(&path));
          written.no_value = value.is_none().then(|| {
            let reason = tables.interfaces().value_enum(id, Some(0)).err();
            reason.map_or_else(
              || String::from("a hook left it out"),
              |reason| why_no_value(model, tables, id, reason),
            )
          });
        } else if let Some(item) = layouts.model(id) {
          let names = layouts.names(id);
          written.members = members
            .map(|&member| {
              let name = names.get(&member).map(|name| name.to_string());
              written_member(model, tables, plan, name, member)
            })
            .collect();
          written.derives = Some(derives(item));
        } else {
          continue;
        }
        if def.kind() == DefKind::Union || written.value.is_some() {
          let variants = layouts.variants(id);
          written.variants = variants
            .map(|(name, of)| WrittenVariant {
              name: name.to_string(),
              of,
            })
            .collect();
        }
      } else {
        written.path = compact(&path.to_token_stream().to_string());
        written.plugins = outline.stated_plugins(package_of(model, def)).into();
      }
      defs.insert(id, written);
    }

    let held = plan
      .into_iter()
      .flat_map(Plan::held)
      .filter_map(|(&id, ty)| {
        let text = match ty.spelling() {
          Spelling::Type(ty) => ty.to_token_stream().to_string(),
          Spelling::Beside(name) => {
            let module = model.def(id).module();
            let tree = tables.tree();
            from_root(&tree.path_in(model, None, module, name.clone())?)
          }
        };
        Some((id, text))
      })
      .collect();
    Self {
      placed: root.is_some(),
      defs,
      held,
      markings: tables.marks().all().clone(),
    }
  }

  /// The impls of markers that this run, and those before it in its build, wrote for types that no run
  /// writes.
  pub(crate) const fn markings(&self) -> &Markings {
    &self.markings
  }

  /// What the run made of `def`; `None` when it has no item.
  pub(crate) fn def(&self, def: DefId) -> Option<&WrittenDef> {
    self.defs.get(&def)
  }

  /// The type the run held `def` as, when its plan said one.
  pub(crate) fn held(&self, def: DefId) -> Option<&str> {
    self.held.get(&def).map(String::as_str)
  }
}

/// The last segment of `path`, a derive's, without `r#`.
pub(crate) fn derive_name(path: &Path) -> Option<String> {
  let last = path.segments.last()?;
  Some(last.ident.unraw().to_string())
}

/// The derives that `item` carries, each by its last segment.
fn derives(item: &ItemModel) -> BTreeSet<String> {
  let derives = match item {
    ItemModel::Struct(item) => item.derives(),
    ItemModel::Enum(item) => item.derives(),
  };
  derives.iter().filter_map(derive_name).collect()
}

/// What became of `member`, where `name` is the name the item has for it.
fn written_member(
  model: &Model,
  tables: &Tables,
  plan: Option<&Plan<'_>>,
  name: Option<String>,
  member: MemberId,
) -> WrittenMember {
  #[cfg(test)]
  crate::steps::tick();
  let held_as = || {
    // A hook's own type names no definition.
    let ours = tables.field_type(member).is_some_and(|ty| !ty.is_opaque());
    let held = |id: &DefId| plan.is_some_and(|plan| plan.held().contains_key(id));
    ours && named_by(model, member).iter().any(held)
  };
  let state = match name {
    None => MemberState::LeftOut,
    Some(_) if held_as() => MemberState::HeldAs,
    Some(_) => MemberState::Held,
  };
  WrittenMember {
    id: member,
    name,
    state,
  }
}

/// The trait of the interface or the marker `def` among `items`, those of its hooks.
fn trait_of<'i>(tables: &Tables, def: DefId, items: &'i [Item]) -> Option<&'i ItemTrait> {
  let name = tables.rust_name(def)?;
  items.iter().find_map(|item| match item.body() {
    ItemBody::Syn(syn::Item::Trait(item)) if item.ident == *name => Some(item),
    _ => None,
  })
}

/// The getter that reads each field of each interface with fields that the run wrote, by the field's name:
/// one that the interface's trait has among `filed`, or a trait that it extends.
fn getters(
  model: &Model,
  tables: &Tables,
  filed: &[Vec<Item>],
) -> BTreeMap<DefId, BTreeMap<String, String>> {
  let interfaces = tables.interfaces();
  let mut own: BTreeMap<DefId, BTreeMap<String, String>> = BTreeMap::new();
  for id in interfaces.ids() {
    let items = filed.get(id.get() as usize).map_or(&[][..], Vec::as_slice);
    let Some(trait_) = trait_of(tables, id, items) else {
      continue;
    };
    let has: BTreeSet<&Ident> = trait_
      .items
      .iter()
      .filter_map(|item| match item {
        TraitItem::Fn(item) => Some(&item.sig.ident),
        _ => None,
      })
      .collect();
    let kept = tables.getters(id).iter();
    let kept = kept.filter(|getter| has.contains(&getter.method));
    let by_field = kept.map(|getter| {
      #[cfg(test)]
      crate::steps::tick();
      let field = String::from(model.member(getter.field).name());
      (field, getter.method.to_string())
    });
    own.insert(id, by_field.collect());
  }
  let whole = own.keys().map(|&id| {
    let mut all = BTreeMap::new();
    let listed = interfaces.listed(id).map(|entry| entry.interface);
    for of in listed.chain([id]) {
      for (field, method) in own.get(&of).into_iter().flatten() {
        #[cfg(test)]
        crate::steps::tick();
        all.insert(field.clone(), method.clone());
      }
    }
    (id, all)
  });
  whole.collect()
}

/// The form in which `def`'s item, at `place`, takes each of its type parameters. What bounds one is
/// decided for the items that a run writes, and one that is read both ways has the bound wherever its
/// item is.
fn forms(def: Def<'_>, place: Place, tables: &Tables) -> Vec<Form> {
  let (generics, id) = (tables.generics(), def.id());
  def
    .type_params()
    .map(|param| {
      let index = param.index();
      Form {
        plain: generics.is_plain(id, index),
        bounded: generics.is_bounded(id, index)
          || (place.is_elsewhere() && generics.is_read_both_ways(id, index)),
        held: generics.held_by_value(id, index),
        asks_null: generics.asks_null(id, index),
      }
    })
    .collect()
}

/// The definitions that the type of `member` names, at any depth; none for one with an `@repr` of its
/// own.
pub(crate) fn named_by(model: &Model, member: MemberId) -> BTreeSet<DefId> {
  let member = model.member(member);
  match member.ty() {
    Some(ty) if position_repr(model, member).is_none() => named_in(model, model.type_expr(ty).ty()),
    _ => BTreeSet::new(),
  }
}

/// The definitions that `ty` names, at any depth. A type that is written twice is read once.
pub(crate) fn named_in(model: &Model, ty: TyId) -> BTreeSet<DefId> {
  let (mut out, mut read) = (BTreeSet::new(), BTreeSet::new());
  let mut stack = vec![ty];
  while let Some(ty) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    if !read.insert(ty) {
      continue;
    }
    match model.ty(ty).kind() {
      TyKind::List(element) => stack.push(element),
      TyKind::Named(named) => {
        out.insert(named.def());
        stack.extend(named.args().iter().copied());
      }
      _ => {}
    }
  }
  out
}

#[cfg(test)]
mod tests;
