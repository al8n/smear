//! What a run says of an interface or a marker and of what lists it, where the two are not in one tree:
//! an object that has no impl here, and the impls of a marker for the Rust types that no run writes.

use std::{
  collections::{BTreeMap, BTreeSet},
  sync::Arc,
};

use proc_macro2::TokenStream;
use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, Diagnostic, Model, Origin, TypeExprId};
use syn::{Item, Path, Type, TypePath};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind,
  driver::Tables,
  facts::{TypeKey, canonical, canonical_path, unwrap_parens},
  interfaces::Interfaces,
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
  }
}

/// What this run writes for the markers that it does not.
#[derive(Default)]
pub(crate) struct Marks {
  /// For each such marker, the Rust types that it has here and no earlier run wrote an impl for.
  impls: Vec<(DefId, Impls)>,
  /// Every impl for such a type that this run or one before it wrote.
  all: Markings,
}

impl Marks {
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

impl Apart<'_> {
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
  fn from_outside(&self, path: Path) -> Option<Path> {
    if path
      .segments
      .first()
      .is_none_or(|first| first.ident != "self")
    {
      return Some(path);
    }
    let mut out: Path = reparse(self.root?);
    out.segments.extend(path.segments.into_iter().skip(1));
    Some(out)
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
      let (name, of_crate) = (model.def(marker).name(), trait_.leading_colon.is_some());
      let stated = self.outline.place(marker) == Place::OtherCrate;
      let marked = out.all.by_marker.entry(spelled(&trait_)).or_default();
      let (mut impls, mut kept) = (Impls::new(), Vec::new());
      for &(lister, entry) in listers {
        #[cfg(test)]
        crate::steps::tick();
        let of = model.def(lister);
        // The crate that ships it, or a run of that crate, wrote its impl.
        if stated
          && self.outline.is_elsewhere(package_of(model, of))
          && !self.routes.is_sent_elsewhere(lister)
        {
          continue;
        }
        let at = model.type_expr(entry).location();
        if of.origin() != Origin::User {
          reports.push(unsupported(
            at,
            String::from("a marker on a built-in type is not generated by this release"),
            None,
          ));
          continue;
        }
        let Some((ty, beside)) = routes.in_place(of, &self.render) else {
          continue;
        };
        let shown = || routes.shown(lister);
        if of_crate && !(beside || is_of_this_crate(&ty)) {
          reports.push(unsupported(
            at,
            format!(
              "`{}` is `{}` in Rust, and only the crate that holds `{name}` could implement it for that \
               type",
              of.name(),
              shown()
            ),
            Some("map it to a type of your own crate, a newtype of that one"),
          ));
          continue;
        }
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
              shown()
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
