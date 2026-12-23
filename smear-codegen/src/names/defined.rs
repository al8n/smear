//! The names that the items of the file define, and the ones two generators give.
//!
//! Stage 4 names every definition, one whose item the layout owner dropped too. This reads the items
//! as they are printed, once every hook has run, and only when a plugin may have added one: two of
//! the layout owner's own are rustc's to report.

use std::collections::{BTreeMap, btree_map::Entry};

use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, Model, ModuleId};
use syn::{Attribute, Fields, Ident, ImplItem, Item, Type, ext::IdentExt};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind, Plan,
  driver::Tables,
  facts,
  held::Spelling,
  names::TYPENAME,
  outline::Whose,
  plugin::By,
  print::Emitted,
  tree::{self, Index},
};

/// The namespace of a module that a name stands in.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Space {
  /// A type, a trait or a module.
  Type,
  /// A constant, a static, a function, or the constructor of a struct with no named field.
  Value,
  /// A macro.
  Macro,
}

/// The names `item` defines in the module it stands in; `Err` says what keeps them from being read.
/// An item under a `cfg` of its own defines none, since two may share a name under exclusive ones.
pub(crate) fn defined(item: &Item) -> Result<Vec<(Space, &Ident)>, &'static str> {
  if under_cfg(attributes(item)) {
    return Ok(Vec::new());
  }
  written(item)
}

/// The same, whether or not `item` is under a `cfg`.
fn written(item: &Item) -> Result<Vec<(Space, &Ident)>, &'static str> {
  Ok(match item {
    Item::Enum(item) => vec![(Space::Type, &item.ident)],
    Item::Union(item) => vec![(Space::Type, &item.ident)],
    Item::Trait(item) => vec![(Space::Type, &item.ident)],
    Item::TraitAlias(item) => vec![(Space::Type, &item.ident)],
    Item::Type(item) => vec![(Space::Type, &item.ident)],
    Item::Mod(item) => vec![(Space::Type, &item.ident)],
    Item::Struct(item) => match item.fields {
      Fields::Named(_) => vec![(Space::Type, &item.ident)],
      _ => vec![(Space::Type, &item.ident), (Space::Value, &item.ident)],
    },
    Item::Const(item) if item.ident == "_" => Vec::new(),
    Item::Const(item) => vec![(Space::Value, &item.ident)],
    Item::Static(item) => vec![(Space::Value, &item.ident)],
    Item::Fn(item) => vec![(Space::Value, &item.sig.ident)],
    Item::Macro(item) if item.mac.path.is_ident("macro_rules") => match &item.ident {
      Some(ident) => vec![(Space::Macro, ident)],
      None => return Err("a macro invocation"),
    },
    Item::Impl(_) => Vec::new(),
    Item::Use(_) => return Err("a `use`"),
    Item::ExternCrate(_) => return Err("an `extern crate`"),
    Item::ForeignMod(_) => return Err("an `extern` block"),
    Item::Macro(_) => return Err("a macro invocation"),
    _ => return Err("syntax syn does not model"),
  })
}

/// The attributes of `item`; none for one syn does not model.
fn attributes(item: &Item) -> &[Attribute] {
  match item {
    Item::Const(item) => &item.attrs,
    Item::Enum(item) => &item.attrs,
    Item::ExternCrate(item) => &item.attrs,
    Item::Fn(item) => &item.attrs,
    Item::ForeignMod(item) => &item.attrs,
    Item::Impl(item) => &item.attrs,
    Item::Macro(item) => &item.attrs,
    Item::Mod(item) => &item.attrs,
    Item::Static(item) => &item.attrs,
    Item::Struct(item) => &item.attrs,
    Item::Trait(item) => &item.attrs,
    Item::TraitAlias(item) => &item.attrs,
    Item::Type(item) => &item.attrs,
    Item::Union(item) => &item.attrs,
    Item::Use(item) => &item.attrs,
    _ => &[],
  }
}

/// Whether `attributes` hold a `cfg`.
fn under_cfg(attributes: &[Attribute]) -> bool {
  attributes
    .iter()
    .any(|attribute| attribute.path().is_ident("cfg"))
}

/// What has a name already.
#[derive(Clone, Copy)]
enum Holder<'e> {
  /// A module of the tree.
  Module(ModuleId),
  /// An item of the base's in the tree's root, by what a report calls it.
  Root(&'static str),
  /// An item a hook returned.
  Item(&'e Emitted),
}

impl Holder<'_> {
  /// What a report calls it, and where it stands when it has a place in the schema.
  fn described(self, model: &Model) -> (String, Option<Location>) {
    match self {
      Self::Module(id) => {
        let module = model.module(id);
        let at = module
          .location()
          .unwrap_or_else(|| tree::package_source(model, module.package()));
        (format!("the module `{}`", module_name(model, id)), Some(at))
      }
      Self::Root(what) => (String::from(what), None),
      Self::Item(emitted) => {
        let whose = match &emitted.by {
          By::Owner => String::from("the generator's item"),
          By::Plugin { name, .. } => format!("the plugin `{name}`'s item"),
        };
        (
          format!("{whose}{}", for_def(model, emitted)),
          Some(emitted.at),
        )
      }
    }
  }
}

/// `module`'s name in the schema: its package's for a package's root module.
fn module_name(model: &Model, module: ModuleId) -> &str {
  let module = model.module(module);
  match module.path().last() {
    Some(&segment) => model.name(segment),
    None => model.package(module.package()).name(),
  }
}

/// `` for `Post` ``, for an item that a hook returned for a definition.
fn for_def(model: &Model, emitted: &Emitted) -> String {
  emitted
    .def
    .map(|def| format!(" for `{}`", model.def(def).name()))
    .unwrap_or_default()
}

/// The names held so far, by what they stand in: a module, or a definition's item.
struct Claims<'e, 't> {
  tables: &'t Tables,
  index: Index,
  names: BTreeMap<(Option<ModuleId>, Space, String), Holder<'e>>,
  /// A value enum's are by its interface and the instance.
  associated: BTreeMap<((Whose, u32), String), Holder<'e>>,
}

/// Reports each name that two generators give in one scope, when one of the two is a plugin, and
/// each item of a plugin whose names cannot be read. `modules` hold the items of each module, by its
/// id, and `root` those of the tree's root, beside the scope marker `scope`.
pub(crate) fn check(
  cx: &mut Cx<'_>,
  tables: &Tables,
  scope: &Ident,
  modules: &[Vec<Emitted>],
  root: &[Emitted],
) {
  let model = cx.model();
  let mut claims = Claims {
    tables,
    index: tables.tree().index(model, tables.names()),
    names: BTreeMap::new(),
    associated: BTreeMap::new(),
  };
  for (module, written) in model
    .modules()
    .into_iter()
    .zip(tree::written(model, modules))
  {
    if written && let Some(name) = tables.tree().module_name(module) {
      let key = (model.module(module).parent(), Space::Type, unraw(name));
      claims.names.insert(key, Holder::Module(module));
    }
  }
  let marker = (unraw(scope), Holder::Root("the tree's scope marker"));
  let typename = (
    String::from(TYPENAME),
    Holder::Root("the tree's trait `Typename`"),
  );
  let typename = tables.interfaces().any().then_some(typename);
  for (name, holder) in [marker].into_iter().chain(typename) {
    claims.names.insert((None, Space::Type, name), holder);
  }

  let items = |owner: bool| {
    let modules = model
      .modules()
      .into_iter()
      .zip(modules)
      .flat_map(|(module, items)| items.iter().map(move |item| (Some(module), item)));
    modules
      .chain(root.iter().map(|item| (None, item)))
      .filter(move |(_, item)| (item.by == By::Owner) == owner)
  };
  for (from, item) in items(true).chain(items(false)) {
    #[cfg(test)]
    crate::steps::tick();
    claims.claim(cx, from, item);
    claims.claim_associated(cx, from, item);
  }
}

impl<'e> Claims<'e, '_> {
  /// Claims what `emitted` defines in the module `from`, `None` for the root.
  fn claim(&mut self, cx: &mut Cx<'_>, from: Option<ModuleId>, emitted: &'e Emitted) {
    let model = cx.model();
    let found = match defined(&emitted.item) {
      Ok(found) => found,
      Err(what) => return refuse_unread(cx, emitted, what),
    };
    let mut met = None;
    for (space, name) in found {
      match self.names.entry((from, space, unraw(name))) {
        Entry::Vacant(slot) => {
          slot.insert(Holder::Item(emitted));
        }
        Entry::Occupied(slot) => met = met.or(Some((name, *slot.get()))),
      }
    }
    if let Some((name, other)) = met
      && let By::Plugin { name: plugin, .. } = &emitted.by
    {
      let (other, at) = other.described(model);
      let place = from.map_or_else(
        || String::from("the tree's root"),
        |module| format!("the module `{}`", module_name(model, module)),
      );
      let message = format!(
        "the plugin `{plugin}` adds `{name}`{}, and {other} has that name in {place} already",
        for_def(model, emitted)
      );
      report_collision(cx, emitted.at, message, &other, at);
    }
  }

  /// Claims the names `emitted` gives to the item of a definition: an enum's variants, and the
  /// functions and constants of an inherent `impl`.
  fn claim_associated(&mut self, cx: &mut Cx<'_>, from: Option<ModuleId>, emitted: &'e Emitted) {
    let model = cx.model();
    match &emitted.item {
      Item::Enum(item) if emitted.by == By::Owner => {
        // `Grade::A` is the variant, whatever else has the name.
        if let Some(def) = emitted.def
          && let Some(at) = self
            .tables
            .names()
            .instance(def, &item.ident)
            .or_else(|| (self.tables.rust_name(def) == Some(&item.ident)).then_some(0))
        {
          for variant in &item.variants {
            let key = ((Whose::Def(def), at), unraw(&variant.ident));
            self.associated.insert(key, Holder::Item(emitted));
          }
        }
      }
      Item::Impl(item) if item.trait_.is_none() && !under_cfg(&item.attrs) => {
        let Type::Path(ty) = facts::unwrap_parens(&item.self_ty) else {
          return;
        };
        if ty.qself.is_some() {
          return;
        }
        let Some(whose) = self.index.whose_at(model, from, &ty.path) else {
          return;
        };
        for item in &item.items {
          let (attributes, name) = match item {
            ImplItem::Fn(item) => (&item.attrs, &item.sig.ident),
            ImplItem::Const(item) => (&item.attrs, &item.ident),
            ImplItem::Type(_) => continue,
            ImplItem::Macro(_) => {
              refuse_unread(cx, emitted, "a macro invocation");
              continue;
            }
            _ => {
              refuse_unread(cx, emitted, "syntax syn does not model");
              continue;
            }
          };
          if !under_cfg(attributes) {
            self.claim_method(cx, whose, name, emitted);
          }
        }
      }
      _ => {}
    }
  }

  /// Claims `name` for `emitted`, an inherent `impl` of `def`'s item.
  fn claim_method(
    &mut self,
    cx: &mut Cx<'_>,
    (whose, at): (Whose, u32),
    name: &Ident,
    emitted: &'e Emitted,
  ) {
    let model = cx.model();
    let other = match self.associated.entry(((whose, at), unraw(name))) {
      Entry::Vacant(slot) => {
        slot.insert(Holder::Item(emitted));
        return;
      }
      Entry::Occupied(slot) => *slot.get(),
    };
    let By::Plugin { name: plugin, .. } = &emitted.by else {
      return;
    };
    // `impl Page<A>` and `impl Page<B>` may share a name, and one plugin knows what it wrote.
    if matches!(other, Holder::Item(other) if other.by == emitted.by) {
      return;
    }
    let (other, other_at) = other.described(model);
    let names = self.tables.names();
    let item = match whose {
      // A trait has no inherent `impl`, so an interface stands for its value enum here.
      Whose::Def(def) => names.value(def, at),
      Whose::Arguments(field) => names.arguments(field),
    };
    let message = format!(
      "the plugin `{plugin}` adds `{name}` to `{}`, which has a function, a constant or a variant \
       of that name already, from {other}",
      item.map_or_else(|| whose.shown(model), unraw)
    );
    report_collision(cx, emitted.at, message, &other, other_at);
  }
}

/// `smear::codegen::name-collision` at `at`, labelled where `other` stands, when that is another
/// place.
fn report_collision(
  cx: &mut Cx<'_>,
  at: Location,
  message: String,
  other: &str,
  other_at: Option<Location>,
) {
  let kind = DiagnosticKind::NameCollision;
  let mut report = Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message)
    .help(
      "change how the plugin names what it adds, or give the schema's item another Rust name with \
       `@rust(name: \"…\")`",
    );
  if let Some(other_at) = other_at.filter(|&other_at| other_at != at) {
    report = report.label(other_at, format!("{other} is here"));
  }
  cx.report(report.build());
}

/// `smear::codegen::model-error` at a plugin's item that holds `what`, whose names cannot be read.
/// The layout owner's claims nothing, and is rustc's to judge.
fn refuse_unread(cx: &mut Cx<'_>, emitted: &Emitted, what: &str) {
  let By::Plugin { name, .. } = &emitted.by else {
    return;
  };
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), emitted.at)
      .severity(kind.severity())
      .message(format!(
        "the plugin `{name}` returned {what}, so the names it adds cannot be read"
      ))
      .help("write the items out, or put it inside a `mod`")
      .build(),
  );
}

/// Reports each definition that `plan` holds as a type beside it when no item of its module has that
/// name: `modules` hold the items of each, by its id. An item under a `cfg` may be the one, and so
/// may one whose names cannot be read.
pub(crate) fn check_held(
  cx: &mut Cx<'_>,
  tables: &Tables,
  plan: &Plan<'_>,
  modules: &[Vec<Emitted>],
) {
  let model = cx.model();
  for (&id, held) in plan.held() {
    let def = model.def(id);
    let Spelling::Beside(name) = held.spelling() else {
      continue;
    };
    if !tables.outline().has_module(model, def) {
      continue;
    }
    let wanted = unraw(name);
    let found = modules[def.module().get() as usize].iter().any(|emitted| {
      let Ok(names) = written(&emitted.item) else {
        return true;
      };
      names
        .iter()
        .any(|&(space, name)| space == Space::Type && unraw(name) == wanted)
    });
    if found {
      continue;
    }
    let schema = def.name();
    let kind = DiagnosticKind::ModelError;
    cx.report(
      Diagnostic::builder(kind.code(), def.location())
        .severity(kind.severity())
        .message(format!(
          "the plan holds `{schema}` as `{name}`, and nothing beside `{schema}` has that name"
        ))
        .help("add the item for this definition in `Generator::extra_items` or in a plugin")
        .build(),
    );
  }
}

/// `ident`'s name, `r#` taken off.
fn unraw(ident: &Ident) -> String {
  ident.unraw().to_string()
}

#[cfg(test)]
mod tests;
