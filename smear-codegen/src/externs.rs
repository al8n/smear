//! Packages whose items one crate holds for every other.

use std::collections::BTreeSet;

use quote::ToTokens;
use smear_compiler::graphqlx::{Cx, Def, Diagnostic, PackageId, TyKind};
use syn::{
  ExprPath, Path, Type,
  ext::IdentExt,
  visit::{self, Visit},
};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind, facts,
  options::{printed, reparse},
  outline::{Outline, package_of},
  types::{
    Reader, Routes, compact, position_repr,
    route::{Route, Target},
  },
  walk::{Disposition, Kind},
};

/// A package whose Rust items one crate holds for every other.
///
/// Stated of a supplied package, a run names its items at their path and writes none of them.
/// Stated of the root package, the run writes them in the form that every other crate reads. A
/// crate ships one package for each build, its root.
///
/// # The form of an item
///
/// This generator writes the items so. Whoever writes them by hand does too:
///
/// 1. The item of `^::ops::text::Like` is at `<the path>::text::Like`, by the name this generator
///    gives it, `@rust(name:)` read.
/// 2. It takes the definition's type parameters, in order.
/// 3. A parameter that the definition reads only as `T!` is the non-null type itself: `struct
///    Equal<T> { eq: T, any: Option<Vec<T>> }`. A parameter it reads as it stands takes `Option<X>`
///    for the schema's `X`. Neither has a bound on the struct: a bound goes on an impl. A parameter
///    that is read both ways keeps the tree's own form, and takes no argument from elsewhere in
///    this release.
///    A bound reads its parameter as `T!`. So a definition that others name, and that bounds a
///    parameter, reads it as `T!` everywhere, or states no bound on it: `Slot<T> where T: Mark { value:
///    T }` reads it both ways, and takes no argument from elsewhere.
/// 4. An enum is `Copy`, with a unit variant for each value, by the name this generator gives it.
///    One that a consumer may key a B-tree map or set on derives `PartialOrd` and `Ord`: the
///    consumer's tree cannot add them. With this generator, key a B-tree on it in the package, or
///    add the two to [`Derives::unit_enums`](crate::Derives::unit_enums).
/// 5. A union is an enum with one newtype variant for each member, in order, by the name this generator
///    gives it. A marker is an empty trait of its name. An interface with fields is no part of this: its
///    value enum holds that crate's own types alone.
/// 6. It has what the structs that hold it derive: `Debug` and `Clone` at least.
/// 7. It holds a parameter inline only where the definition does: not where the schema has it in a
///    list, a set or a map, or under `@heap`.
/// 8. A scalar of the package is written in the consumer's file as its `@extern` says. So its Rust
///    type is spelled from outside, `::jiff::Timestamp`, and the consumer's crate can name it.
///    `crate::…` is refused: there it would be the consumer's crate. So is a path that starts with
///    `self` or `super`, or that is one name the base does not know.
///
/// # What the generator cannot check
///
/// - The text supplied for a stated package must be the text its items were written from. The
///   generator cannot compare the two. Ship both from one version of one crate, or pin the crate
///   that ships the text to the one that holds the items.
/// - Who states a package need not hold its items. A bridge crate may state it for a third crate.
///   The path is the one by which the crate that includes the tree names the items.
/// - A field added to a definition, which reads as it stands a parameter that was read only as
///   `T!`, is a breaking change.
/// - Where the root's own schema maps a definition with `@repr(for:)`, the item holds the mapped type,
///   and a consumer, which reads the package's text alone, cannot see it. Ship no such directive.
/// - A crate that names its own items by its own name needs `extern crate self as ops;`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternPackage {
  package: String,
  /// A path, printed.
  path: String,
  plugins: Vec<String>,
}

impl ExternPackage {
  /// The package named `package`, whose root module's items are at `path`.
  ///
  /// # Panics
  ///
  /// If `path` starts with neither `::` nor `crate`, since the tree names it from every module; if a
  /// segment has arguments; or as
  /// [`CodegenOptions::with_vitrina`](crate::CodegenOptions::with_vitrina) says.
  pub fn new(package: impl Into<String>, path: Path) -> Self {
    Self {
      package: package.into(),
      path: rooted(&path, "the path of a package's items"),
      plugins: Vec::new(),
    }
  }

  /// The package's name.
  #[inline]
  pub fn package(&self) -> &str {
    &self.package
  }

  /// Where the items of its root module are.
  pub fn path(&self) -> Path {
    reparse(&self.path)
  }

  /// The same package, whose items have already what the plugins named `plugins` add, whichever
  /// crate holds those impls. [`PluginCx::carries`](crate::PluginCx::carries) answers it.
  #[must_use]
  pub fn with_plugins(mut self, plugins: impl IntoIterator<Item = impl Into<String>>) -> Self {
    self.plugins = plugins.into_iter().map(Into::into).collect();
    self
  }

  /// The plugins, by name, whose additions the package's items have already.
  pub fn plugins(&self) -> impl Iterator<Item = &str> {
    self.plugins.iter().map(String::as_str)
  }
}

/// `path` printed, once it is checked to name one place from every module. `what` names it in the
/// message.
///
/// # Panics
///
/// As [`ExternPackage::new`] says.
pub(crate) fn rooted(path: &Path, what: &str) -> String {
  let text = printed(path, what);
  let first = path.segments.first().map(|first| first.ident.to_string());
  let from_the_root = match first.as_deref() {
    Some("crate") => path.leading_colon.is_none(),
    Some("self" | "super") | None => false,
    Some(_) => path.leading_colon.is_some(),
  };
  assert!(
    from_the_root,
    "{what} `{text}` starts with neither `::` nor `crate`: the tree names it from every module, so \
     write it from the root"
  );
  assert!(
    path
      .segments
      .iter()
      .all(|segment| segment.arguments.is_none()),
    "{what} `{text}` has arguments: it is the path of a module"
  );
  text
}

/// Reports each pair of packages of which an item of the first, which other trees name, names an
/// item of the second that this run writes, in a member, in an `implements` entry or in a bound: a tree
/// that names the first would have a second of its own.
pub(crate) fn check_items(cx: &mut Cx<'_>, outline: &Outline, routes: &Routes) {
  let model = cx.model();
  let mut told: BTreeSet<(PackageId, PackageId)> = BTreeSet::new();
  for id in model.defs() {
    let def = model.def(id);
    let package = package_of(model, def);
    let Some(path) = outline.stated(package) else {
      continue;
    };
    // An item elsewhere was written from its schema, and by none of this run's routes.
    let (members, reader) = match outline.disposition(id) {
      Disposition::Extern(Kind::Object | Kind::InputObject { .. } | Kind::Union) => {
        (outline.schema_members(id), Reader::Shipped)
      }
      Disposition::Emit(Kind::Object | Kind::InputObject { .. } | Kind::Union) => {
        (outline.members(id), Reader::Run)
      }
      // What their members name is no part of an item.
      Disposition::Extern(Kind::Enum | Kind::Interface) => (&[][..], Reader::Shipped),
      Disposition::Emit(Kind::Enum | Kind::Interface) => (&[][..], Reader::Run),
      _ => continue,
    };
    let seen = routes.seen_by(reader);
    let members = members
      .iter()
      .map(|&member| model.member(member))
      .filter(|&member| position_repr(model, member).is_none())
      .filter_map(|member| member.ty())
      .chain(def.union_members().iter().copied());
    let defaults = def.type_params().filter_map(|param| param.default());
    let bounds = def.bounds();
    let traits = bounds.into_iter().map(|bound| bound.interface());
    let traits = traits.chain(def.implements().iter().copied());
    let types = members.chain(defaults).map(|position| (position, false));
    for (position, is_trait) in types.chain(traits.map(|position| (position, true))) {
      let position = model.type_expr(position);
      let mut stack = vec![(position.ty(), is_trait)];
      while let Some((ty, is_trait)) = stack.pop() {
        #[cfg(test)]
        crate::steps::tick();
        let named = match model.ty(ty).kind() {
          TyKind::List(element) => {
            stack.push((element, false));
            continue;
          }
          TyKind::Named(named) => named,
          _ => continue,
        };
        let args = named.args().iter().map(|&arg| (arg, false));
        // A route gives an interface a Rust type, and its trait none.
        if !is_trait && seen.is_routed(named.def()) {
          if seen.is_generic_routed(named.def()) {
            stack.extend(args);
          }
          continue;
        }
        stack.extend(args);
        let target = model.def(named.def());
        let theirs = package_of(model, target);
        if !matches!(outline.disposition(target.id()), Disposition::Emit(_))
          || theirs == package
          || !told.insert((package, theirs))
        {
          continue;
        }
        let kind = DiagnosticKind::ModelError;
        cx.report(
          Diagnostic::builder(kind.code(), position.location())
            .severity(kind.severity())
            .message(format!(
              "`{}`, whose items other crates name at `{}`, names `{item}`, whose item this run \
               writes: a tree that names both would have two {what} `{item}`",
              def.name(),
              compact(&path.to_token_stream().to_string()),
              what = if is_trait { "traits" } else { "types" },
              item = target.name()
            ))
            .help(format!(
              "ship `{}` from a crate of its own, and state it too",
              model.package(theirs).name()
            ))
            .build(),
        );
      }
    }
  }
}

/// The report of `route`, the `@extern` type written at `at` of the scalar `def` of the package
/// `package`, whose items are at `path`: `None` when every module that may name the scalar reads the
/// type alike.
pub(crate) fn unsteady_scalar(
  def: Def<'_>,
  package: &str,
  path: &Path,
  route: &Route,
  at: Location,
) -> Option<Diagnostic> {
  let mut find = Unsteady::of(path);
  find.visit_route(route);
  find.report(def, package, at)
}

/// [`unsteady_scalar`], of a type that `@rust` names.
pub(crate) fn unsteady_type(
  def: Def<'_>,
  package: &str,
  path: &Path,
  ty: &Type,
  at: Location,
) -> Option<Diagnostic> {
  let mut find = Unsteady::of(path);
  find.visit_type(ty);
  find.report(def, package, at)
}

/// [`unsteady_scalar`], of an expression's path that `@rust` names. It is judged by its prefix, as
/// [`spell_expr_path`](crate::types::route::spell_expr_path) reads it: in `String::from` the type
/// is `String`, and `parse` alone is one name.
pub(crate) fn unsteady_expr(
  def: Def<'_>,
  package: &str,
  path: &Path,
  expr: &ExprPath,
  at: Location,
) -> Option<Diagnostic> {
  let mut find = Unsteady::of(path);
  if expr.qself.is_none() && expr.path.segments.len() > 1 {
    let mut prefix = expr.path.clone();
    prefix.segments = expr
      .path
      .segments
      .iter()
      .take(expr.path.segments.len() - 1)
      .cloned()
      .collect();
    if find.reads_apart(&prefix) {
      find.keep(&expr.path);
    }
    // The arguments of each segment are types of their own.
    for segment in &expr.path.segments {
      find.visit_path_arguments(&segment.arguments);
    }
  } else {
    find.visit_expr_path(expr);
  }
  find.report(def, package, at)
}

/// The report of `route`, the type that a run's plan holds `def` as: `None` when every module of the
/// tree reads the type alike.
pub(crate) fn unsteady_held(def: Def<'_>, route: &Route) -> Option<Diagnostic> {
  let mut find = Unsteady {
    outside: false,
    found: None,
  };
  find.visit_route(route);
  let written = find.found?.join("::");
  let kind = DiagnosticKind::InvalidRustType;
  Some(
    Diagnostic::builder(kind.code(), def.location())
      .severity(kind.severity())
      .message(format!(
        "this run's plan holds `{}` as a type that names `{written}`, which two modules may read apart",
        def.name()
      ))
      .help("write the path from the crate, `crate::…`, or from a crate's name, `::…`")
      .build(),
  )
}

/// Finds the first path of a type that two modules may read apart.
struct Unsteady {
  /// Whether the modules are of two crates.
  outside: bool,
  /// The path's segments, without its arguments.
  found: Option<Vec<String>>,
}

impl Unsteady {
  /// Reads the type of `route`.
  fn visit_route(&mut self, route: &Route) {
    match route.target() {
      Target::Type(ty) => self.visit_type(ty),
      Target::Path(path) => self.visit_path(path),
      Target::Beside { .. } => {}
    }
  }

  /// The search of a string of a package whose items are at `path`.
  fn of(path: &Path) -> Self {
    Self {
      outside: path.leading_colon.is_some(),
      found: None,
    }
  }

  /// Keeps `path`, unless one was found before.
  fn keep(&mut self, path: &Path) {
    if self.found.is_none() {
      let segments = path.segments.iter();
      self.found = Some(
        segments
          .map(|segment| segment.ident.unraw().to_string())
          .collect(),
      );
    }
  }

  /// The report of the path that was found in a string at `at` of the scalar `def` of the package
  /// `package`.
  fn report(self, def: Def<'_>, package: &str, at: Location) -> Option<Diagnostic> {
    let segments = self.found?;
    let written = segments.join("::");
    let message = if segments.first().is_some_and(|first| first == "crate") {
      format!(
        "`{written}` is written in the package `{package}`, which other crates name, and there \
         `crate` is another crate"
      )
    } else {
      format!(
        "`{written}` is written in the package `{package}`, whose items another tree names, and \
         there it is read from another module"
      )
    };
    let kind = DiagnosticKind::InvalidRustType;
    Some(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .help(format!(
          "write the path as `::<crate>::…`, with `extern crate self as <crate>;` in the crate that \
           holds it, or map it here with `@repr(for: {}, lang: \"rust\", type: \"…\")`",
          def.name()
        ))
        .build(),
    )
  }
}

impl<'ast> Visit<'ast> for Unsteady {
  fn visit_path(&mut self, path: &'ast Path) {
    if self.reads_apart(path) {
      self.keep(path);
    }
    visit::visit_path(self, path);
  }
}

impl Unsteady {
  /// Whether `path` starts with `self` or `super`; is one name the base does not know; or starts
  /// with `crate` where the modules are of two crates. Any other path with no leading `::` starts at
  /// a crate, or at an item in scope: the base cannot tell which.
  fn reads_apart(&self, path: &Path) -> bool {
    if path.leading_colon.is_some() {
      return false;
    }
    let Some(first) = path.segments.first() else {
      return false;
    };
    if first.ident == "self" || first.ident == "super" {
      return true;
    }
    if first.ident == "crate" {
      return self.outside;
    }
    path.segments.len() == 1 && facts::known(path).is_none()
  }
}

#[cfg(test)]
mod tests;
