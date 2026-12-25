//! What a run decided before its first name was given: which definitions get an item, and which
//! members each item has. Every stage reads it, and none changes it.

use std::{
  collections::{BTreeMap, BTreeSet, btree_map},
  sync::Arc,
};

use quote::ToTokens;
use smear_compiler::graphqlx::{
  Cx, Def, DefId, DefKind, Diagnostic, Member, MemberId, MemberKind, Model, PackageId, PackageKind,
};
use syn::Path;

use crate::{
  ArgumentOptions, CodegenOptions, DiagnosticKind, ExternPackage, MemberState, Plan, Plugin,
  Written, WrittenDef, WrittenMember,
  agree::{self, Finder, refusal},
  held::Spelling,
  interfaces::{Entry, listed},
  tree,
  types::compact,
  walk::{Disposition, Kind, LeftOut},
  written::Record,
};

/// Where the item of a definition is.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Place {
  /// This run writes it.
  Here,
  /// Its package is stated: its item is held elsewhere, in another crate as a rule.
  OtherCrate,
  /// Another run of this build wrote it.
  OtherTree,
  /// It has none: the plan skips it, or its kind has none, as a scalar.
  Nowhere,
}

impl Place {
  /// Whether this run names an item that it does not write.
  pub(crate) const fn is_elsewhere(self) -> bool {
    matches!(self, Self::OtherCrate | Self::OtherTree)
  }
}

/// Whose item a struct is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Whose {
  /// A definition's own item.
  Def(DefId),
  /// The struct of this field's arguments.
  Arguments(MemberId),
}

impl Whose {
  /// Whose item `member` is a part of. [`Member::owner`] of a field's argument is the type that declares
  /// the field, and its item is the struct of that field's arguments.
  pub(crate) fn of(member: Member<'_>) -> Self {
    member
      .parent()
      .map_or_else(|| Self::Def(member.owner()), Self::Arguments)
  }

  /// What a message calls it: `User`, and `User.orders` for the arguments of that field.
  pub(crate) fn shown(self, model: &Model) -> String {
    match self {
      Self::Def(def) => String::from(model.def(def).name()),
      Self::Arguments(field) => {
        let field = model.member(field);
        format!("{}.{}", model.def(field.owner()).name(), field.name())
      }
    }
  }

  /// Whether it holds what a client writes, so that an absent value reads its default.
  pub(crate) fn is_input(self, model: &Model) -> bool {
    match self {
      Self::Def(def) => model.def(def).kind() == DefKind::InputObject,
      Self::Arguments(_) => true,
    }
  }
}

/// Where the items of a package are, and which plugins' additions they have, by the plugins' names.
struct Statement {
  path: Path,
  plugins: Vec<String>,
}

impl Statement {
  /// What `one` says.
  fn new(one: &ExternPackage) -> Self {
    Self {
      path: one.path(),
      plugins: one.plugins().map(String::from).collect(),
    }
  }
}

/// What a run decided, complete before the first name is given.
pub(crate) struct Outline {
  /// Each definition's disposition in this run, by id.
  run: Vec<Disposition>,
  /// The same with no plan.
  program: Vec<Disposition>,
  /// Every member the schema gives each definition with an item, by the definition's id.
  schema: Vec<Vec<MemberId>>,
  /// The members of each item the plan leaves one out of.
  kept: BTreeMap<DefId, Vec<MemberId>>,
  /// What the record of another run says of each item that this one finds there.
  found: BTreeMap<DefId, Arc<Record>>,
  /// What is said of each stated package, the root included.
  stated: BTreeMap<PackageId, Statement>,
  root: PackageId,
  /// How the structs of fields' arguments are named; `None` when the run writes none.
  argument_options: Option<ArgumentOptions>,
  /// The fields of each definition that the run writes such a struct for.
  arguments: BTreeMap<DefId, Vec<MemberId>>,
  /// The arguments of each of those fields.
  arguments_of: BTreeMap<MemberId, Vec<MemberId>>,
}

impl Outline {
  /// Settles what `options`, `plugins` and `plan` say over `program`, each definition's disposition
  /// with none of them, and reports what they may not say. The plan was made from the model `cx`
  /// reads.
  pub(crate) fn settle(
    cx: &mut Cx<'_>,
    mut program: Vec<Disposition>,
    plan: Option<&Plan<'_>>,
    options: &CodegenOptions,
    plugins: &[&dyn Plugin],
  ) -> Self {
    let model = cx.model();
    let root = model.root_package();
    let stated = read_statements(cx, options, plugins);
    for id in model.defs() {
      let package = package_of(model, model.def(id));
      let slot = &mut program[id.get() as usize];
      if let Disposition::Emit(kind) = *slot
        && package != root
        && stated.contains_key(&package)
      {
        *slot = Disposition::Extern(kind);
      }
    }
    let schema: Vec<Vec<MemberId>> = model
      .defs()
      .into_iter()
      .zip(&program)
      .map(|(id, disposition)| match disposition {
        Disposition::Emit(kind) | Disposition::Extern(kind) => kind
          .members(model.def(id))
          .into_iter()
          .inspect(|_| {
            #[cfg(test)]
            crate::steps::tick();
          })
          .collect(),
        _ => Vec::new(),
      })
      .collect();

    let mut run = program.clone();
    let mut kept = BTreeMap::new();
    if let Some(plan) = plan {
      for &def in plan.skipped() {
        let slot = &mut run[def.get() as usize];
        if matches!(
          slot,
          Disposition::Emit(_) | Disposition::Extern(_) | Disposition::NoItem
        ) {
          *slot = Disposition::LeftOut(LeftOut::Planned);
        }
      }
      let mut owners = BTreeSet::new();
      for &id in plan.left_out() {
        let member = model.member(id);
        if !matches!(run[member.owner().get() as usize], Disposition::Emit(_)) {
          continue;
        }
        if member.kind() == MemberKind::Field {
          owners.insert(member.owner());
        } else {
          cx.report(not_left_out(model, member));
        }
      }
      for owner in owners {
        let members = schema[owner.get() as usize]
          .iter()
          .copied()
          .filter(|member| !plan.left_out().contains(member))
          .collect();
        kept.insert(owner, members);
      }
    }

    let mut found = BTreeMap::new();
    for (&def, written) in plan.into_iter().flat_map(Plan::found) {
      let kind = match program[def.get() as usize] {
        Disposition::Emit(kind) | Disposition::Extern(kind) => Some(kind),
        _ => None,
      };
      match find(model, model.def(def), kind, written) {
        Err(report) => cx.report(*report),
        Ok((kind, item)) => {
          run[def.get() as usize] = Disposition::Extern(kind);
          // Of an item in another crate no run knows more than its schema.
          if item.place() != Place::OtherCrate {
            let members = item.members().iter();
            let has = members.filter(|member| member.state() != MemberState::LeftOut);
            kept.insert(def, has.map(WrittenMember::id).collect());
          }
          found.insert(def, Arc::clone(written.record()));
        }
      }
    }

    let argument_options = argument_options(options, plugins);
    let (mut arguments, mut arguments_of) = (BTreeMap::new(), BTreeMap::new());
    if argument_options.is_some() {
      for id in model.defs() {
        let Disposition::Emit(Kind::Object | Kind::Interface) = run[id.get() as usize] else {
          continue;
        };
        // A field that the plan leaves out is answered by a resolver, which takes its arguments.
        let mut fields = Vec::new();
        for &field in &schema[id.get() as usize] {
          #[cfg(test)]
          crate::steps::tick();
          let of: Vec<MemberId> = model.member(field).arguments().into_iter().collect();
          if !of.is_empty() {
            fields.push(field);
            arguments_of.insert(field, of);
          }
        }
        if !fields.is_empty() {
          arguments.insert(id, fields);
        }
      }
    }

    let outline = Self {
      run,
      program,
      schema,
      kept,
      found,
      stated,
      root,
      argument_options,
      arguments,
      arguments_of,
    };
    for (&id, held) in plan.into_iter().flat_map(Plan::held) {
      let def = model.def(id);
      if def.kind() == DefKind::Alias {
        cx.report(refusal(
          def.location(),
          format!(
            "this run's plan holds the alias `{}` as a type, and no position names an alias",
            def.name()
          ),
          "hold what it stands for",
        ));
        continue;
      }
      if matches!(held.spelling(), Spelling::Beside(_)) && !outline.has_module(model, def) {
        cx.report(no_module(def));
      }
    }
    if let Some(plan) = plan {
      outline.check_getters(cx, plan);
    }
    if let Some(plan) = plan.filter(|_| !outline.found.is_empty()) {
      let finder = Finder {
        options,
        outline: &outline,
        plan,
        mapped: agree::mapped(model),
        listers: agree::listers(model),
      };
      for (&def, record) in &outline.found {
        finder.check(cx, record, model.def(def));
      }
    }
    outline
  }

  /// Reports each field of an object that `plan` leaves out and that the trait of an interface which this
  /// run writes reads, once, at the first of those the object lists.
  fn check_getters(&self, cx: &mut Cx<'_>, plan: &Plan<'_>) {
    let model = cx.model();
    let mut lost: BTreeMap<DefId, BTreeMap<&str, MemberId>> = BTreeMap::new();
    for &id in plan.left_out() {
      let member = model.member(id);
      if self.disposition(member.owner()) == Disposition::Emit(Kind::Object) {
        let names = lost.entry(member.owner()).or_default();
        names.insert(member.name(), id);
      }
    }
    for (object, mut names) in lost {
      let object = model.def(object);
      for Entry { interface, .. } in listed(model, object) {
        if self.place(interface) != Place::Here {
          continue;
        }
        for &field in self.members(interface) {
          #[cfg(test)]
          crate::steps::tick();
          let field = model.member(field);
          let Some(member) = names.remove(field.name()) else {
            continue;
          };
          let trait_ = model.def(interface).name();
          let kind = DiagnosticKind::ModelError;
          cx.report(
            Diagnostic::builder(kind.code(), model.member(member).location())
              .severity(kind.severity())
              .message(format!(
                "this run's plan leaves `{}.{field}` out, and the trait `{trait_}` reads it",
                object.name(),
                field = field.name()
              ))
              .label(field.location(), "what the trait reads")
              .help(format!("leave `{trait_}.{}` out too", field.name()))
              .build(),
          );
        }
      }
    }
  }

  /// The record of the run that wrote `def`'s item, when this run finds it there.
  pub(crate) fn record_of(&self, def: DefId) -> Option<&Arc<Record>> {
    self.found.get(&def)
  }

  /// What the run that wrote `def`'s item says of it, when this run finds it there.
  pub(crate) fn found(&self, def: DefId) -> Option<&WrittenDef> {
    self.found.get(&def)?.def(def)
  }

  /// Each item that this run finds in another's tree, by id.
  pub(crate) fn all_found(&self) -> impl Iterator<Item = &WrittenDef> {
    let found = self.found.iter();
    found.filter_map(|(&def, record)| record.def(def))
  }

  /// The plugins, by name, whose additions the items of `package`, a stated one, have.
  pub(crate) fn stated_plugins(&self, package: PackageId) -> &[String] {
    self
      .stated
      .get(&package)
      .map_or(&[], |statement| &statement.plugins)
  }

  /// Whether this tree has a module for the module `def` stands in: smear's own packages have none,
  /// and neither has one whose items are elsewhere.
  pub(crate) fn has_module(&self, model: &Model, def: Def<'_>) -> bool {
    let package = package_of(model, def);
    model.package(package).kind() != PackageKind::BuiltIn && !self.is_elsewhere(package)
  }

  /// Where the items of `package` are, when it is stated: others name them.
  pub(crate) fn stated(&self, package: PackageId) -> Option<&Path> {
    self.stated.get(&package).map(|statement| &statement.path)
  }

  /// Whether the items of `package`, a stated one, have what the plugin `plugin` adds.
  pub(crate) fn carries(&self, package: PackageId, plugin: &str) -> bool {
    let plugins = self.stated_plugins(package);
    plugins.iter().any(|name| name == plugin)
  }

  /// Whether the items of `package` are elsewhere, so that this run writes none.
  pub(crate) fn is_elsewhere(&self, package: PackageId) -> bool {
    package != self.root && self.stated.contains_key(&package)
  }

  /// `def`'s disposition in this run.
  pub(crate) fn disposition(&self, def: DefId) -> Disposition {
    // The dispositions are built for every definition of the model the walk reads.
    self.run[def.get() as usize]
  }

  /// The same with no plan, and by the options alone: for what the whole program decides, and no one
  /// run.
  pub(crate) fn in_program(&self, def: DefId) -> Disposition {
    self.program[def.get() as usize]
  }

  /// The members `def`'s item has, in id order: those the plan does not leave out.
  pub(crate) fn members(&self, def: DefId) -> &[MemberId] {
    match self.kept.get(&def) {
      Some(kept) => kept,
      None => self.schema_members(def),
    }
  }

  /// The members `def`'s item has, wherever it is; none for a definition with no item.
  pub(crate) fn item_members(&self, def: DefId) -> &[MemberId] {
    match self.place(def) {
      Place::Nowhere => &[],
      Place::Here | Place::OtherCrate | Place::OtherTree => self.members(def),
    }
  }

  /// Every member the schema gives `def`, in id order; none for a definition that has no item in
  /// any run.
  pub(crate) fn schema_members(&self, def: DefId) -> &[MemberId] {
    &self.schema[def.get() as usize]
  }

  /// How the structs of fields' arguments are named; `None` when this run writes none.
  pub(crate) const fn argument_options(&self) -> Option<&ArgumentOptions> {
    self.argument_options.as_ref()
  }

  /// The fields of `def` that this run writes a struct of arguments for, in id order, one that the plan
  /// leaves out too. None when the run writes no such struct, and none for an item that is not here.
  pub(crate) fn arguments(&self, def: DefId) -> &[MemberId] {
    self.arguments.get(&def).map_or(&[], Vec::as_slice)
  }

  /// The arguments of `field`, one of those, in order.
  pub(crate) fn arguments_of(&self, field: MemberId) -> &[MemberId] {
    self.arguments_of.get(&field).map_or(&[], Vec::as_slice)
  }

  /// Each struct this run writes, with its members: an object's or an input object's own, and behind each
  /// definition those of its fields' arguments.
  pub(crate) fn structs(&self) -> impl Iterator<Item = (Whose, &[MemberId])> {
    (0..).zip(&self.run).flat_map(move |(index, disposition)| {
      let id = DefId::new(index);
      let own = matches!(
        disposition,
        Disposition::Emit(Kind::Object | Kind::InputObject { one_of: false })
      )
      .then(|| (Whose::Def(id), self.members(id)));
      let arguments = self.arguments(id).iter();
      let arguments =
        arguments.map(move |&field| (Whose::Arguments(field), self.arguments_of(field)));
      own.into_iter().chain(arguments)
    })
  }

  /// Where `def`'s item is.
  pub(crate) fn place(&self, def: DefId) -> Place {
    if let Some(found) = self.found(def) {
      return match found.place() {
        Place::OtherCrate => Place::OtherCrate,
        _ => Place::OtherTree,
      };
    }
    match self.disposition(def) {
      Disposition::Emit(_) => Place::Here,
      Disposition::Extern(_) => Place::OtherCrate,
      _ => Place::Nowhere,
    }
  }
}

/// The item of `def`, whose kind is `kind` when it has one in any run, as `written` says; or why this
/// run cannot find it there.
fn find<'w>(
  model: &Model,
  def: Def<'_>,
  kind: Option<Kind>,
  written: &'w Written<'_>,
) -> Result<(Kind, &'w WrittenDef), Box<Diagnostic>> {
  let (name, at) = (def.name(), def.location());
  let refused = |at, message: String, help: &str| Err(Box::new(refusal(at, message, help)));
  if !written.is_of(model) {
    return refused(
      tree::package_source(model, model.root_package()),
      format!(
        "this run's plan finds `{name}` in a run over another analysis, whose ids mean nothing here"
      ),
      "analyze once, and give every run that analysis",
    );
  }
  if kind == Some(Kind::Interface) && !def.is_marker() && def.type_params().next().is_some() {
    return refused(
      at,
      format!(
        "`{name}` is a generic interface, and none is found in another run's tree: a generic interface \
         is written by each tree that needs it"
      ),
      "let this run write its own, or skip it",
    );
  }
  let item = written.def(def.id());
  // The path of one that the run found elsewhere, or that another crate holds, is whole.
  let here = item.is_none_or(|item| item.place() == Place::Here);
  if here && !written.record().placed {
    return refused(
      at,
      format!(
        "the run that wrote `{name}` was not told where its tree is, so this one cannot name it"
      ),
      "say where that tree is with `Plan::at`",
    );
  }
  match (kind, item) {
    (Some(kind), Some(item)) => Ok((kind, item)),
    _ => refused(
      at,
      format!("that run wrote no item for `{name}`"),
      "find it in the run that wrote it, or let this run write it",
    ),
  }
}

/// How a run under `options` with `plugins` names the structs of fields' arguments: as the options say, or,
/// where they say nothing, as [`ArgumentOptions::new`] does when a plugin needs them. `None` when it writes
/// none.
pub(crate) fn argument_options(
  options: &CodegenOptions,
  plugins: &[&dyn Plugin],
) -> Option<ArgumentOptions> {
  let needed = || {
    let needs = plugins.iter().any(|plugin| plugin.needs_arguments());
    needs.then(ArgumentOptions::new)
  };
  options.arguments().cloned().or_else(needed)
}

/// The package `def` is of.
pub(crate) fn package_of(model: &Model, def: Def<'_>) -> PackageId {
  model.module(def.module()).package()
}

/// What the options and then the plugins say of each package, reporting what they may not say.
///
/// The options' path wins over a plugin's: only the consumer knows what its manifest calls the
/// crate. The plugins' names are joined: only who ships the items knows what they carry.
fn read_statements(
  cx: &mut Cx<'_>,
  options: &CodegenOptions,
  plugins: &[&dyn Plugin],
) -> BTreeMap<PackageId, Statement> {
  let model = cx.model();
  let supplied = |name: &str| {
    model.packages().into_iter().find(|&package| {
      let package = model.package(package);
      package.name() == name && package.kind() != PackageKind::BuiltIn
    })
  };
  let shown = |path: &Path| compact(&path.to_token_stream().to_string());
  let mut refuse = |package: PackageId, message: String, help: &'static str| {
    let kind = DiagnosticKind::ModelError;
    cx.report(
      Diagnostic::builder(kind.code(), tree::package_source(model, package))
        .severity(kind.severity())
        .message(message)
        .help(help)
        .build(),
    );
  };

  let mut stated: BTreeMap<PackageId, Statement> = BTreeMap::new();
  for one in options.extern_packages() {
    let name = one.package();
    let Some(package) = supplied(name) else {
      refuse(
        model.root_package(),
        format!(
          "the options say where the items of the package `{name}` are, and this program has no such \
           package"
        ),
        "state a package by the name it is supplied under: one of smear's own has no item",
      );
      continue;
    };
    let one = Statement::new(one);
    match stated.entry(package) {
      btree_map::Entry::Vacant(slot) => {
        slot.insert(one);
      }
      btree_map::Entry::Occupied(slot) if slot.get().path != one.path => refuse(
        package,
        format!(
          "the options say that the items of the package `{name}` are at `{}`, and at `{}`",
          shown(&slot.get().path),
          shown(&one.path)
        ),
        "state each package once",
      ),
      btree_map::Entry::Occupied(mut slot) => slot.get_mut().plugins.extend(one.plugins),
    }
  }

  // The plugin whose path each package took that the options do not state.
  let mut said_by: BTreeMap<PackageId, &str> = BTreeMap::new();
  for plugin in plugins {
    for one in plugin.extern_packages() {
      // A program that has no such package does not use it.
      let Some(package) = supplied(one.package()) else {
        continue;
      };
      let name = one.package();
      let one = Statement::new(one);
      match stated.entry(package) {
        btree_map::Entry::Vacant(slot) => {
          slot.insert(one);
          said_by.insert(package, plugin.name());
        }
        btree_map::Entry::Occupied(mut slot) => {
          if let Some(first) = said_by.get(&package)
            && slot.get().path != one.path
          {
            refuse(
              package,
              format!(
                "the plugins `{first}` and `{}` say that the items of `{name}` are at `{}` and at `{}`",
                plugin.name(),
                shown(&slot.get().path),
                shown(&one.path)
              ),
              "say which with `CodegenOptions::with_extern_packages`",
            );
          }
          slot.get_mut().plugins.extend(one.plugins);
        }
      }
    }
  }
  stated
}

/// The report of a plan that was made from another analysis than the one that holds `model`.
pub(crate) fn foreign_plan(model: &Model) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(
    kind.code(),
    tree::package_source(model, model.root_package()),
  )
  .severity(kind.severity())
  .message("this run's plan was made from another analysis, whose ids mean nothing here")
  .help("analyze once, and give every run that analysis")
  .build()
}

/// The report of a plan that holds `def` beside its item, in a module this tree does not have.
fn no_module(def: Def<'_>) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  let name = def.name();
  Diagnostic::builder(kind.code(), def.location())
    .severity(kind.severity())
    .message(format!(
      "this run's plan holds `{name}` as a type beside it, and this tree has no module for `{name}`"
    ))
    .help("hold it as a type with a path of its own, with `HeldType::new`")
    .build()
}

/// The report of a plan that leaves `member` out, which a request or a value may name.
fn not_left_out(model: &Model, member: Member<'_>) -> Diagnostic {
  let owner = model.def(member.owner()).name();
  let place = member.parent().map_or_else(
    || owner.to_owned(),
    |field| format!("{owner}.{}", model.member(field).name()),
  );
  let lost = if member.kind() == MemberKind::EnumValue {
    "that value of the schema would have no Rust value"
  } else {
    "what a request writes there would have no place"
  };
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(kind.code(), member.location())
    .severity(kind.severity())
    .message(format!(
      "`{}` is left out of `{place}`, and {lost}",
      member.name()
    ))
    .help("only a field of an object or an interface can be left out")
    .build()
}

#[cfg(test)]
mod tests;
