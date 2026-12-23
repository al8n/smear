//! What a run says of an interface or a marker and of what lists it, where the two are not in one tree:
//! an object that has no impl here, and the impls of a marker for the Rust types that no run writes.

use std::{
  collections::{BTreeMap, BTreeSet},
  sync::Arc,
};

use proc_macro2::TokenStream;
use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, Diagnostic, Model, Origin, TypeExprId};
use syn::{
  Item, Path, Type, TypePath,
  visit_mut::{self, VisitMut},
};
use tokora::diagnostic::Location;

use crate::{
  CodegenOptions, DiagnosticKind,
  driver::Tables,
  facts::{TypeKey, canonical, canonical_path, unwrap_parens},
  interfaces::{
    Interfaces,
    marked::{self, Pair, Which},
    meet::{Meet, Side},
  },
  options::reparse,
  outline::{Outline, Place, package_of},
  types::{
    InPlace, Reader, Routes, compact,
    impls::{Impls, applied_path},
    render::Render,
  },
  written::Record,
};

/// The Rust types that some run of a build wrote one marker's impl for, and that no run writes.
#[derive(Clone, Debug, Default)]
struct Marked {
  types: BTreeSet<TypeKey>,
  /// The outer path of each of them that has arguments.
  applied: BTreeSet<TypeKey>,
  /// The paths whose impl is for any arguments.
  paths: BTreeSet<TypeKey>,
}

impl Marked {
  /// Keeps `ty`, spelled as every tree reads it.
  fn keep(&mut self, ty: &InPlace) {
    match ty {
      InPlace::Whole(ty) => {
        self.applied.extend(outer(ty));
        self.types.insert(canonical(ty));
      }
      InPlace::Path(path, _) => {
        self.paths.insert(canonical_path(path, 0));
      }
    }
  }

  /// Whether one of them is `ty`, or stands for it.
  fn covers(&self, ty: &InPlace) -> bool {
    #[cfg(test)]
    crate::steps::tick();
    match ty {
      InPlace::Whole(ty) => {
        self.types.contains(&canonical(ty))
          || outer(ty).is_some_and(|key| self.paths.contains(&key))
      }
      InPlace::Path(path, _) => self.paths.contains(&canonical_path(path, 0)),
    }
  }

  /// Whether one of them is a type under the path `ty`, whose own impl Rust would then refuse.
  fn is_under(&self, ty: &InPlace) -> bool {
    match ty {
      InPlace::Whole(_) => false,
      InPlace::Path(path, _) => self.applied.contains(&canonical_path(path, 0)),
    }
  }
}

/// The key of `ty`'s path, when it has arguments.
fn outer(ty: &Type) -> Option<TypeKey> {
  applied_path(ty).map(|(path, _)| canonical_path(&path, 0))
}

/// The impls of the markers that a build's runs wrote for such types, each marker by its trait's path as
/// every tree names it.
#[derive(Clone, Debug, Default)]
pub(crate) struct Markings {
  by_marker: BTreeMap<String, Marked>,
  /// The same for each marker with type parameters: the type and what it passes.
  with_args: BTreeMap<String, BTreeSet<Applied>>,
}

/// An impl of a marker with type parameters for such a type, as text.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Applied {
  /// The names of the impl's own type parameters.
  params: Vec<String>,
  /// The type, then the arguments.
  types: Vec<String>,
}

impl Applied {
  /// The type and the arguments, parsed back.
  fn read(&self) -> Vec<Type> {
    self.types.iter().map(|ty| reparse(ty)).collect()
  }
}

/// What a run adds for the markers with type parameters.
pub(crate) struct Added {
  impls: Vec<(DefId, Vec<Pair>)>,
  written: Vec<(String, Applied)>,
}

impl Markings {
  /// Those of `other` too.
  fn join(&mut self, other: &Self) {
    for (marker, theirs) in &other.by_marker {
      #[cfg(test)]
      crate::steps::tick();
      let ours = self.by_marker.entry(marker.clone()).or_default();
      ours.types.extend(theirs.types.iter().cloned());
      ours.applied.extend(theirs.applied.iter().cloned());
      ours.paths.extend(theirs.paths.iter().cloned());
    }
    for (marker, theirs) in &other.with_args {
      let ours = self.with_args.entry(marker.clone()).or_default();
      ours.extend(theirs.iter().cloned());
    }
  }
}

/// What this run writes for the markers that it does not.
#[derive(Default)]
pub(crate) struct Marks {
  /// For each such marker, the Rust types that it has here and no earlier run wrote an impl for.
  impls: Vec<(DefId, Impls)>,
  /// The same for the markers with type parameters.
  with_args: Vec<(DefId, Vec<Pair>)>,
  /// Every impl for such a type that this run or one before it wrote.
  all: Markings,
}

impl Marks {
  /// Takes in the impls of the markers with type parameters.
  pub(crate) fn add(&mut self, added: Added) {
    self.with_args = added.impls;
    for (marker, one) in added.written {
      self.all.with_args.entry(marker).or_default().insert(one);
    }
  }

  /// The items of the tree's root that `render` writes for.
  pub(crate) fn items(&self, render: &Render<'_>, tables: &Tables) -> Vec<Item> {
    let mut items = Vec::new();
    for (marker, impls) in &self.impls {
      if let Some(trait_) = render.trait_(*marker, &[]) {
        items.extend(
          impls
            .clone()
            .emit(render, tables, &trait_, &TokenStream::new()),
        );
      }
    }
    for (marker, pairs) in &self.with_args {
      let pairs = pairs.iter();
      items.extend(pairs.filter_map(|pair| pair.item(tables, render, *marker)));
    }
    items
  }

  /// Every impl for such a type that this run or one before it wrote, for the next one.
  pub(crate) const fn all(&self) -> &Markings {
    &self.all
  }
}

/// What the two halves of the pass read.
pub(crate) struct Apart<'r> {
  /// Writes for the tree's root.
  pub(crate) render: Render<'r>,
  pub(crate) outline: &'r Outline,
  pub(crate) interfaces: &'r Interfaces,
  pub(crate) routes: &'r Routes,
  /// Where the tree is, when others name it.
  pub(crate) root: Option<&'r str>,
}

impl<'r> Apart<'r> {
  /// The same, off the run's tables.
  pub(crate) fn of(
    tables: &'r Tables,
    options: &'r CodegenOptions,
    model: &'r Model,
    root: Option<&'r str>,
  ) -> Self {
    Self {
      render: Render {
        model,
        tree: tables.tree(),
        names: tables.names(),
        options,
        from: None,
        qualified: None,
      },
      outline: tables.outline(),
      interfaces: tables.interfaces(),
      routes: tables.routes(),
      root,
    }
  }

  /// Whether the marker `def` has type parameters.
  fn takes_args(&self, def: DefId) -> bool {
    self.render.model.def(def).type_params().next().is_some()
  }

  /// Each object whose item another run of this build wrote, at each entry that names an interface which
  /// this run writes: an impl here cannot read its fields.
  pub(crate) fn left_out(&self) -> Vec<Diagnostic> {
    let model = self.render.model;
    let mut entries: Vec<(DefId, TypeExprId, DefId)> = Vec::new();
    for interface in self.interfaces.ids() {
      for &(object, at) in self.interfaces.implementors(interface) {
        #[cfg(test)]
        crate::steps::tick();
        if self.outline.place(object) == Place::OtherTree {
          entries.push((object, at, interface));
        }
      }
    }
    entries.sort_unstable();
    entries
      .into_iter()
      .filter_map(|(object, at, interface)| {
        let path = self.shown(object)?;
        let (object, interface) = (model.def(object).name(), model.def(interface));
        let trait_ = interface.name();
        let find = if interface.type_params().next().is_none() {
          format!("find `{trait_}` there too, ")
        } else {
          String::new()
        };
        let kind = DiagnosticKind::LeftOut;
        Some(
          Diagnostic::builder(kind.code(), model.type_expr(at).location())
            .severity(kind.severity())
            .message(format!(
              "`{object}` does not implement `{trait_}` in this tree: its item is at `{path}`, and an \
               impl here cannot read its fields"
            ))
            .help(format!(
              "{find}skip `{trait_}` in this run's plan, let this run write its own `{object}`, or \
               write `impl {trait_} for {path}` in your own crate: both are yours"
            ))
            .build(),
        )
      })
      .collect()
  }

  /// The path of `def`'s item, as a message shows it.
  fn shown(&self, def: DefId) -> Option<String> {
    let Render { model, tree, .. } = self.render;
    let path = tree.path_to(model, None, def)?;
    Some(compact(&path.to_token_stream().to_string()))
  }

  /// `path`, one from this tree's root, as every tree names it: `None` when this tree is not named.
  fn from_outside(&self, mut path: Path) -> Option<Path> {
    let mut outside = FromOutside::new(self.root);
    outside.visit_path_mut(&mut path);
    (!outside.lost).then_some(path)
  }

  /// [`from_outside`](Self::from_outside), of a type that stands in place of a definition's item.
  fn type_from_outside(&self, ty: &InPlace, beside: bool) -> Option<InPlace> {
    Some(match ty {
      InPlace::Whole(Type::Path(ty)) if beside => InPlace::Whole(Type::Path(TypePath {
        path: self.from_outside(ty.path.clone())?,
        ..ty.clone()
      })),
      InPlace::Path(path, args) if beside => InPlace::Path(self.from_outside(path.clone())?, *args),
      _ => ty.clone(),
    })
  }

  /// What this run writes for the markers it does not hold, where `earlier` is what the run before it
  /// left; and what it refuses. A Rust type that no run writes has one impl of a marker in the whole
  /// build, which the first run that needs it writes.
  pub(crate) fn marks(&self, earlier: Option<&Record>) -> (Marks, Vec<Diagnostic>) {
    let model = self.render.model;
    let routes = self.routes.seen_by(Reader::Run);
    let mut out = Marks::default();
    let mut reports = Vec::new();
    // A record is read once, however many markers are found in it.
    let found = self.interfaces.markers_elsewhere();
    let found = found.filter_map(|(marker, _)| self.outline.record_of(marker));
    let mut read = BTreeSet::new();
    for record in earlier.into_iter().chain(found.map(Arc::as_ref)) {
      if read.insert(core::ptr::from_ref(record)) {
        out.all.join(record.markings());
      }
    }

    for (marker, listers) in self.interfaces.markers() {
      if self.takes_args(marker) {
        continue;
      }
      let path = self.render.tree.path_to(model, None, marker);
      let Some(name) = path.and_then(|path| self.from_outside(path)) else {
        continue;
      };
      let marked = out.all.by_marker.entry(spelled(&name)).or_default();
      for &(lister, _) in listers {
        #[cfg(test)]
        crate::steps::tick();
        let of = model.def(lister);
        if let Some((ty, beside)) = routes.in_place(of, &self.render)
          && let Some(ty) = self.type_from_outside(&ty, beside)
        {
          marked.keep(&ty);
        }
      }
    }

    for (marker, listers) in self.interfaces.markers_elsewhere() {
      let Some(trait_) = self.render.tree.path_to(model, None, marker) else {
        continue;
      };
      if self.takes_args(marker) {
        continue;
      }
      let name = model.def(marker).name();
      let marked = out.all.by_marker.entry(spelled(&trait_)).or_default();
      let (mut impls, mut kept) = (Impls::new(), Vec::new());
      for &(lister, entry) in listers {
        #[cfg(test)]
        crate::steps::tick();
        let of = model.def(lister);
        let (ty, beside) = match self.taken(marker, &trait_, lister, entry) {
          Ok(Some(taken)) => taken,
          Ok(None) => continue,
          Err(report) => {
            reports.push(*report);
            continue;
          }
        };
        // One that no other tree can name is this tree's own, and none wrote its impl.
        let outside = self.type_from_outside(&ty, beside);
        if outside.as_ref().is_some_and(|ty| marked.covers(ty)) {
          continue;
        }
        if outside.as_ref().is_some_and(|ty| marked.is_under(ty)) {
          reports.push(unsupported(
            of.location(),
            format!(
              "an earlier run of this build implements `{name}` for one type under `{}`, and Rust takes \
               no impl for every one beside it",
              routes.shown(lister)
            ),
            Some("hold it as that path in the earlier run too, or map it to another type"),
          ));
          continue;
        }
        ty.record(&mut impls);
        kept.extend(outside);
      }
      for ty in &kept {
        marked.keep(ty);
      }
      out.impls.push((marker, impls));
    }
    (out, reports)
  }

  /// The Rust type that holds `lister` in this run, which its entry `entry` asks an impl of `marker` for,
  /// a marker at `trait_` that this run does not write, with whether it is an item beside the definition.
  /// `None` when it has none, or when the crate that ships it wrote the impl; or why Rust refuses it.
  fn taken(
    &self,
    marker: DefId,
    trait_: &Path,
    lister: DefId,
    entry: TypeExprId,
  ) -> Result<Option<(InPlace, bool)>, Box<Diagnostic>> {
    let model = self.render.model;
    let (of, at) = (model.def(lister), model.type_expr(entry).location());
    if self.outline.place(marker) == Place::OtherCrate
      && self.outline.is_elsewhere(package_of(model, of))
      && !self.routes.is_sent_elsewhere(lister)
    {
      return Ok(None);
    }
    if of.origin() != Origin::User {
      let message = String::from("a marker on a built-in type is not generated by this release");
      return Err(Box::new(unsupported(at, message, None)));
    }
    let routes = self.routes.seen_by(Reader::Run);
    let taken = routes.in_place(of, &self.render);
    if trait_.leading_colon.is_some()
      && let Some((ty, beside)) = &taken
      && !(*beside || is_of_this_crate(ty))
    {
      let message = format!(
        "`{}` is `{}` in Rust, and only the crate that holds `{}` could implement it for that type",
        of.name(),
        routes.shown(lister),
        model.def(marker).name()
      );
      let help = "map it to a type of your own crate, a newtype of that one";
      return Err(Box::new(unsupported(at, message, Some(help))));
    }
    Ok(taken)
  }

  /// [`marks`](Self::marks) for the markers with type parameters, whose arguments have their Rust types by
  /// now: `tables` are the run's, and hold what the runs before it wrote.
  pub(crate) fn marks_with_args(&self, tables: &Tables) -> (Added, Vec<Diagnostic>) {
    let (model, render) = (self.render.model, &self.render);
    let (mut impls, mut written, mut reports) = (Vec::new(), Vec::new(), Vec::new());
    let in_place = |lister, entry| marked::pairs(tables, render, lister, entry, Which::InPlace);
    for (marker, listers) in self.interfaces.markers() {
      let path = render.tree.path_to(model, None, marker);
      let name = path.and_then(|path| self.from_outside(path));
      if let Some(name) = name.filter(|_| self.takes_args(marker)) {
        for &(lister, entry) in listers {
          let pairs = in_place(lister, entry).into_iter();
          let pairs = pairs.filter_map(|pair| self.applied(&pair));
          written.extend(pairs.map(|one| (spelled(&name), one)));
        }
      }
    }
    for (marker, listers) in self.interfaces.markers_elsewhere() {
      let trait_ = render.tree.path_to(model, None, marker);
      let Some(trait_) = trait_.filter(|_| self.takes_args(marker)) else {
        continue;
      };
      let mut pairs = Vec::new();
      for &(lister, entry) in listers {
        match self.taken(marker, &trait_, lister, entry) {
          Ok(Some(_)) => pairs.extend(in_place(lister, entry)),
          Ok(None) => {}
          Err(report) => reports.push(*report),
        }
      }
      let (pairs, refused) = marked::apart(render, pairs);
      reports.extend(refused);
      let name = spelled(&trait_);
      let mut earlier: BTreeMap<String, Vec<Side>> = BTreeMap::new();
      for one in tables
        .marks()
        .all
        .with_args
        .get(&name)
        .into_iter()
        .flatten()
      {
        let types = one.read();
        if let Some(ty) = types.first() {
          let group = earlier.entry(marked::group(ty)).or_default();
          group.push(Side::read(&one.params, &types));
        }
      }
      let mut kept = Vec::new();
      for pair in pairs {
        // One that no other tree can name is this tree's own.
        let Some(one) = self.applied(&pair) else {
          kept.push(pair);
          continue;
        };
        let types = one.read();
        let side = Side::read(&one.params, &types);
        let group = types.first().map(marked::group);
        let group = group.and_then(|group| earlier.get(&group));
        let met = group.into_iter().flatten().map(|theirs| {
          #[cfg(test)]
          crate::steps::tick();
          theirs.meets(&side, false)
        });
        let met: Vec<Meet> = met.collect();
        if met.contains(&Meet::Same) {
          continue;
        }
        if met.contains(&Meet::Possible) {
          reports.push(unsupported(
            model.type_expr(pair.at).location(),
            format!(
              "an earlier run of this build implements `{}` for what `{}` is for some arguments, and \
               Rust implements a trait once for a type",
              model.def(marker).name(),
              marked::headed(model.def(pair.of))
            ),
            Some("hold it as that type in the earlier run too, or map it to another"),
          ));
          continue;
        }
        written.push((name.clone(), one));
        kept.push(pair);
      }
      impls.push((marker, kept));
    }
    (Added { impls, written }, reports)
  }

  /// `pair`, one spelled from this tree's root, as every tree spells it: `None` when it names an item of
  /// this tree and the tree is not named.
  fn applied(&self, pair: &Pair) -> Option<Applied> {
    let mut outside = FromOutside::new(self.root);
    let mut types = pair.types(&self.render)?;
    for ty in &mut types {
      outside.visit_type_mut(ty);
    }
    let types = types.iter().map(|ty| ty.to_token_stream().to_string());
    (!outside.lost).then(|| Applied {
      params: pair.params(&self.render),
      types: types.collect(),
    })
  }
}

/// Writes each path that starts at this tree's root module from the crate's.
struct FromOutside<'r> {
  root: Option<&'r str>,
  /// Whether one was met, and the root is not known.
  lost: bool,
}

impl<'r> FromOutside<'r> {
  /// For the tree at `root`.
  const fn new(root: Option<&'r str>) -> Self {
    Self { root, lost: false }
  }
}

impl VisitMut for FromOutside<'_> {
  fn visit_path_mut(&mut self, path: &mut Path) {
    visit_mut::visit_path_mut(self, path);
    let first = path.segments.first();
    if first.is_none_or(|first| first.ident != "self") {
      return;
    }
    let Some(root) = self.root else {
      self.lost = true;
      return;
    };
    let below = core::mem::take(&mut path.segments);
    *path = reparse(root);
    path.segments.extend(below.into_iter().skip(1));
  }
}

/// `path`, printed as a key.
fn spelled(path: &Path) -> String {
  compact(&path.to_token_stream().to_string())
}

/// Whether the outer path of `ty` starts at the crate that includes the tree, which Rust asks of a type
/// that it takes an impl of another crate's trait for.
fn is_of_this_crate(ty: &InPlace) -> bool {
  let path = match ty {
    InPlace::Whole(ty) => match unwrap_parens(ty) {
      Type::Path(ty) if ty.qself.is_none() => &ty.path,
      _ => return false,
    },
    InPlace::Path(path, _) => path,
  };
  let first = path.segments.first();
  path.leading_colon.is_none() && first.is_some_and(|first| first.ident == "crate")
}

/// A `smear::codegen::unsupported` at `at`.
fn unsupported(at: Location, message: String, help: Option<&'static str>) -> Diagnostic {
  let kind = DiagnosticKind::Unsupported;
  let report = Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message);
  match help {
    Some(help) => report.help(help).build(),
    None => report.build(),
  }
}

/// Why `interface`, one with fields whose items another crate holds at `path`, is not named here.
pub(crate) fn held_by_a_crate(model: &Model, interface: DefId, path: Option<Path>) -> String {
  let path = path.map(|path| spelled(&path)).unwrap_or_default();
  format!(
    "`{}` is held by another crate, at `{path}`, whose value enum holds that crate's own types alone",
    model.def(interface).name()
  )
}
