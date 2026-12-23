//! Mapping a schema position to its Rust type (design §5.1, §5.2, §5.6).

use std::{collections::BTreeMap, rc::Rc};

use quote::ToTokens;
use smear_compiler::graphqlx::{
  ApplicationId, Cx, Def, DefId, DefKind, Diagnostic, Member, MemberKind, Model, ModuleId, NamedTy,
  Namespace, Origin, Primitive, Resolution, TyId, TyKind, TypeExprId, TypeExprKind, ValueKind,
};
use syn::{Path, Type, ext::IdentExt, parse_quote};
use tokora::diagnostic::Location;
use vitrina_codegen::ViewSpec;

use crate::{
  DiagnosticKind, GenCx, Generator, Place, Plan, Position, RoleView, RustType, Shape, TypeInfo,
  WrittenDef,
  driver::Tables,
  externs::{unsteady_held, unsteady_scalar},
  facts::Facts,
  held::Spelling,
  interfaces::{NoValue, apart::held_by_a_crate},
  names::spelled,
  outline::{Outline, package_of},
  rust_type::{FloatWidth, Leaf, Lower, MapKind, SetKind},
  tree::{Heap, Tree},
  walk::{Disposition, LeftOut},
};

pub(crate) mod generics;
pub(crate) mod identity;
pub(crate) mod impls;
pub(crate) mod layer;
pub(crate) mod recursion;
pub(crate) mod render;
pub(crate) mod route;
pub(crate) mod size;
pub(crate) mod views;
pub(crate) mod wrap;

use impls::Impls;
use render::Render;
use route::{Route, Target};

/// Result of reading a schema `@repr(for:)` or scalar `@extern(lang: "rust")` string, or a type the
/// plan holds a definition as.
#[derive(Clone, Debug)]
enum ParsedRoute {
  /// Read and validated.
  Ok(Rc<Route>),
  /// Failed validation (`smear::codegen::invalid-rust-type` already reported).
  Invalid,
}

/// What a position that names a definition holds in place of its item: the types the plan holds
/// definitions as, the schema's `@repr(for:)` and the scalars' `@extern(lang: "rust")`, each read
/// once; plus the four built-in collection `DefId`s found once by canonical name.
///
/// A [`Reader`] asks it, since not everyone may see each of the three.
pub(crate) struct Routes {
  held: BTreeMap<DefId, ParsedRoute>,
  schema: BTreeMap<DefId, ParsedRoute>,
  externs: BTreeMap<DefId, ParsedRoute>,
  btree_map: Option<DefId>,
  btree_set: Option<DefId>,
  hash_map: Option<DefId>,
  hash_set: Option<DefId>,
}

/// Who asks what a position that names a definition holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Reader {
  /// The run, which reads all of it.
  Run,
  /// The whole program, for what no one run decides: all but the plan's.
  Program,
  /// A stated package, for what every tree that names its items must read alike: each scalar's own
  /// `@extern` alone.
  Shipped,
}

/// [`Routes`] as one [`Reader`] sees them.
#[derive(Clone, Copy)]
pub(crate) struct Seen<'r> {
  routes: &'r Routes,
  by: Reader,
}

/// A schema's `@repr(for:)` as it is written: its string, and where that stands.
type Written<'m> = BTreeMap<DefId, (&'m str, Location)>;

impl Routes {
  /// Reads and validates every schema `@repr(for:, lang: "rust", type:)`, every user scalar's
  /// `@extern(lang: "rust", type:)` and every type `plan` holds a definition as, once, spelled for
  /// `tree`'s tier, before Stage 7.
  pub(crate) fn read(
    cx: &mut Cx<'_>,
    tree: &Tree,
    outline: &Outline,
    plan: Option<&Plan<'_>>,
  ) -> Self {
    let model = cx.model();
    let repr_dir = model.builtins().repr();

    let mut schema = BTreeMap::new();
    let mut written = Written::new();
    // Where each routed definition is named, and whether through an alias.
    let mut routed_at: BTreeMap<DefId, (Location, bool)> = BTreeMap::new();
    for &app_id in model.schema().applications() {
      let app = model.application(app_id);
      if app.directive() != Resolution::Resolved(repr_dir) {
        continue;
      }
      let (mut lang, mut ty_str, mut target) = (None, None, None);
      let mut target_at = app.location();
      for arg in app.arguments() {
        let name = model.member(arg.argument()).name();
        let value = model.value(arg.value());
        match (name, value.kind()) {
          ("lang", ValueKind::String(text)) => lang = Some(text),
          ("type", ValueKind::String(text)) => {
            let at = arg.name_location().unwrap_or_else(|| value.location());
            ty_str = Some((text, at));
          }
          ("for", ValueKind::Type(def)) => {
            target = Some(def);
            target_at = value.location();
          }
          _ => {}
        }
      }
      if lang != Some("rust") {
        continue;
      }
      let (Some(named), Some((text, at))) = (target, ty_str) else {
        continue;
      };
      let def_id = match routed_by(model, named) {
        Ok(def_id) => def_id,
        Err(None) => {
          cx.report(unresolved_alias(model.def(named), target_at));
          continue;
        }
        Err(Some(what)) => {
          cx.report(unrouted_alias(model.def(named), what, target_at));
          continue;
        }
      };
      let route = read_route(cx, model.def(def_id), text, at, tree);
      // smear refuses two of one definition as it is written, and does not follow an alias.
      if let Some(&(earlier, through_alias)) = routed_at.get(&def_id)
        && (through_alias || named != def_id)
      {
        let one = match (schema.get(&def_id), &route) {
          (Some(ParsedRoute::Ok(theirs)), ParsedRoute::Ok(ours)) => theirs.same_type(ours),
          // Reported.
          _ => true,
        };
        if !one {
          cx.report(routed_twice(model.def(def_id), target_at, earlier));
        }
        continue;
      }
      routed_at.insert(def_id, (target_at, named != def_id));
      schema.insert(def_id, route);
      written.insert(def_id, (text, at));
    }

    let held = read_held(cx, tree, outline, plan, (&schema, &written));

    let mut externs = BTreeMap::new();
    for id in model.defs() {
      let def = model.def(id);
      if def.kind() != DefKind::Scalar || def.origin() != Origin::User || def.is_metadata() {
        continue;
      }
      let Some(ext) = def.externs().find(|found| found.lang() == "rust") else {
        continue;
      };
      let at = ext
        .application()
        .and_then(|app_id| type_arg_location(model, app_id))
        .unwrap_or_else(|| def.location());
      let route = read_route(cx, def, ext.r#type(), at, tree);
      let package = package_of(model, def);
      if let ParsedRoute::Ok(route) = &route
        && let Some(path) = outline.stated(package)
        && !(schema.contains_key(&id) || held.contains_key(&id))
        && let Some(report) = unsteady_scalar(def, model.package(package).name(), path, route, at)
      {
        cx.report(report);
      }
      externs.insert(id, route);
    }

    Self {
      held,
      schema,
      externs,
      btree_map: model.lookup(Namespace::Type, "^::alloc::BTreeMap"),
      btree_set: model.lookup(Namespace::Type, "^::alloc::BTreeSet"),
      hash_map: model.lookup(Namespace::Type, "^::std::HashMap"),
      hash_set: model.lookup(Namespace::Type, "^::std::HashSet"),
    }
  }

  /// Whether the plan or the schema's `@repr(for:)` gives a position that names `def` another type than
  /// the definition's own.
  pub(crate) fn is_sent_elsewhere(&self, def: DefId) -> bool {
    self.held.contains_key(&def) || self.schema.contains_key(&def)
  }

  /// The route of the type the plan holds `def` as, when it was read.
  pub(crate) fn held(&self, def: DefId) -> Option<&Route> {
    match self.held.get(&def)? {
      ParsedRoute::Ok(route) => Some(route),
      ParsedRoute::Invalid => None,
    }
  }

  /// The routes as `by` sees them.
  pub(crate) const fn seen_by(&self, by: Reader) -> Seen<'_> {
    Seen { routes: self, by }
  }
}

impl<'r> Seen<'r> {
  /// The route that maps `def`, if any: the plan's, else the schema's `@repr(for:)`, else its
  /// scalar's `@extern`, each when the reader sees it.
  fn route(self, def: DefId) -> Option<&'r ParsedRoute> {
    let Routes {
      held,
      schema,
      externs,
      ..
    } = self.routes;
    let ours = match self.by {
      Reader::Run => held.get(&def).or_else(|| schema.get(&def)),
      Reader::Program => schema.get(&def),
      Reader::Shipped => None,
    };
    ours.or_else(|| externs.get(&def))
  }

  /// The route that maps `def`, when its string was read.
  pub(crate) fn valid(self, def: DefId) -> Option<&'r Route> {
    match self.route(def)? {
      ParsedRoute::Ok(route) => Some(route),
      ParsedRoute::Invalid => None,
    }
  }

  /// The Rust type that holds `def` in place of its item, as a message shows it.
  pub(crate) fn shown(self, def: DefId) -> String {
    let text = match self.valid(def).map(Route::target) {
      Some(Target::Type(ty)) => ty.to_token_stream().to_string(),
      Some(Target::Path(path)) => path.to_token_stream().to_string(),
      Some(Target::Beside { name, .. }) => name.to_string(),
      None => return String::from("another type"),
    };
    compact(&text)
  }

  /// Whether `def` has any route (valid or invalid), meaning references to `def` do not resolve to
  /// `def`'s generated item.
  pub(crate) fn is_routed(self, def: DefId) -> bool {
    self.route(def).is_some()
  }

  /// Records in `impls` the Rust type that holds `def` in place of its item, as `render`'s module
  /// spells it: nothing when no route maps it, or when its string or the tree's tier has none, which a
  /// position that uses it reports.
  pub(crate) fn record(self, def: Def<'_>, render: &Render<'_>, impls: &mut Impls) {
    if let Some((ty, _)) = self.in_place(def, render) {
      ty.record(impls);
    }
  }

  /// That type, and whether it is an item of `def`'s own module in this tree.
  pub(crate) fn in_place(self, def: Def<'_>, render: &Render<'_>) -> Option<(InPlace, bool)> {
    let route = self
      .valid(def.id())
      .filter(|route| route.missing().is_none())?;
    let ty = if let Target::Type(ty) = route.target() {
      InPlace::Whole(ty.clone())
    } else {
      let path = render.routed(route)?;
      if route.takes_args() {
        InPlace::Path(path, def.type_params().count())
      } else {
        InPlace::Whole(parse_quote!(#path))
      }
    };
    Some((ty, matches!(route.target(), Target::Beside { .. })))
  }

  /// Whether `def` is mapped to a generic Rust path.
  pub(crate) fn is_generic_routed(self, def: DefId) -> bool {
    self.valid(def).is_some_and(Route::takes_args)
  }

  /// Whether `def` is one of the four built-in collections (`BTreeMap`, `BTreeSet`, `HashMap`,
  /// `HashSet`).
  pub(crate) fn is_builtin_collection(self, def: DefId) -> bool {
    let target = Some(def);
    target == self.routes.btree_map
      || target == self.routes.btree_set
      || target == self.routes.hash_map
      || target == self.routes.hash_set
  }

  /// The effective standard map storage (`BTree` or `Hash`) backing `def`: its route's, or the
  /// built-in collection's own when none maps it.
  fn effective_map_kind(self, def: DefId) -> Option<MapKind> {
    if self.is_routed(def) {
      self.valid(def).and_then(Route::map_kind)
    } else if Some(def) == self.routes.btree_map {
      Some(MapKind::BTree)
    } else if Some(def) == self.routes.hash_map {
      Some(MapKind::Hash)
    } else {
      None
    }
  }

  /// The effective standard set storage (`BTree` or `Hash`) backing `def`, as
  /// [`effective_map_kind`](Self::effective_map_kind) answers a map's.
  fn effective_set_kind(self, def: DefId) -> Option<SetKind> {
    if self.is_routed(def) {
      self.valid(def).and_then(Route::set_kind)
    } else if Some(def) == self.routes.btree_set {
      Some(SetKind::BTree)
    } else if Some(def) == self.routes.hash_set {
      Some(SetKind::Hash)
    } else {
      None
    }
  }

  /// Whether `def` is effectively backed by a `BTreeMap` or `BTreeSet`: a route's, or the built-in
  /// `^::alloc::BTreeMap` or `^::alloc::BTreeSet` when none maps it.
  pub(crate) fn is_btree(self, def: DefId) -> bool {
    self.effective_map_kind(def) == Some(MapKind::BTree)
      || self.effective_set_kind(def) == Some(SetKind::BTree)
  }

  /// Whether `def` is effectively backed by a `HashMap` or `HashSet`, as
  /// [`is_btree`](Self::is_btree) answers a `BTreeMap`'s.
  pub(crate) fn is_hash(self, def: DefId) -> bool {
    self.effective_map_kind(def) == Some(MapKind::Hash)
      || self.effective_set_kind(def) == Some(SetKind::Hash)
  }

  /// Whether a generic route on `def` holds its type arguments by value in the recursion graph:
  /// what the path holds, whichever directive wrote it, and never a schema collection's.
  pub(crate) fn holds_args_by_value(self, model: &Model, facts: &Facts, def: DefId) -> bool {
    model.def(def).collection().is_none()
      && self.valid(def).is_some_and(|route| route.holds_args(facts))
  }
}

/// The Rust type that holds a definition in place of its item.
#[derive(Clone, Debug)]
pub(crate) enum InPlace {
  Whole(Type),
  /// A path that takes the definition's type arguments, this many.
  Path(Path, usize),
}

impl InPlace {
  /// Records it in `impls`.
  pub(crate) fn record(self, impls: &mut Impls) {
    match self {
      Self::Whole(ty) => impls.record_concrete(&ty),
      Self::Path(path, args) => impls.record_path(path, args),
    }
  }
}

/// The definition that a schema's `@repr(for:)` of `def` routes: itself, or, for an alias, the one it
/// stands for. An error for an alias of anything else, with what it is, none when it did not resolve.
pub(crate) fn routed_by(model: &Model, def: DefId) -> Result<DefId, Option<&'static str>> {
  let Some(aliased) = model.def(def).aliased() else {
    return Ok(def);
  };
  // The occurrence's type is its whole expansion, through any alias of an alias.
  match model.ty(model.type_expr(aliased).ty()).kind() {
    TyKind::Named(named) if named.args().is_empty() => Ok(named.def()),
    TyKind::Named(_) => Err(Some("an instantiation")),
    TyKind::List(_) => Err(Some("a list")),
    TyKind::Param(_) => Err(Some("its type parameter")),
    _ => Err(None),
  }
}

/// The report of a `@repr(for:)` at `at` of the alias `def`, which stands for `what`.
fn unrouted_alias(def: Def<'_>, what: &str, at: Location) -> Diagnostic {
  let kind = DiagnosticKind::Unsupported;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(format!(
      "`for` names `{}`, which stands for {what}, and a route is of one definition",
      def.name()
    ))
    .label(def.location(), "the alias")
    .help("route the type it holds, or give the position its own `@repr`")
    .build()
}

/// The report of a `@repr(for:)` at `at` of the alias `def`, which did not resolve.
fn unresolved_alias(def: Def<'_>, at: Location) -> Diagnostic {
  let kind = DiagnosticKind::Unresolved;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(format!("what `{}` stands for did not resolve", def.name()))
    .help("correct the alias, and analyze again")
    .build()
}

/// The report of a second `@repr(for:)` of `def`, at `at`, whose first, at `earlier`, names another type.
fn routed_twice(def: Def<'_>, at: Location, earlier: Location) -> Diagnostic {
  let kind = DiagnosticKind::Unsupported;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(format!(
      "two `@repr(for:)` map `{}` to two Rust types, one of them through an alias",
      def.name()
    ))
    .label(earlier, "the other")
    .help("remove one of them")
    .build()
}

/// Reads the route `text`, written at `at`, that maps `def`, reporting what refuses it.
fn read_route(cx: &mut Cx<'_>, def: Def<'_>, text: &str, at: Location, tree: &Tree) -> ParsedRoute {
  let arity = Some(def.type_params().count()).filter(|&count| count > 0);
  match Route::read(text, at, arity, &[], tree) {
    Ok(route) => ParsedRoute::Ok(Rc::new(route)),
    Err(diagnostic) => {
      cx.report(*diagnostic);
      ParsedRoute::Invalid
    }
  }
}

/// Reads what `plan` holds each definition as, reporting what refuses it: a type the tree cannot
/// spell, or another than the one the schema's `@repr(for:)` maps the definition to, whose routes and
/// strings are given.
fn read_held(
  cx: &mut Cx<'_>,
  tree: &Tree,
  outline: &Outline,
  plan: Option<&Plan<'_>>,
  (schema, written): (&BTreeMap<DefId, ParsedRoute>, &Written<'_>),
) -> BTreeMap<DefId, ParsedRoute> {
  let model = cx.model();
  let mut held = BTreeMap::new();
  for (&id, ty) in plan.into_iter().flat_map(Plan::held) {
    let def = model.def(id);
    let (parsed, text) = match ty.spelling() {
      Spelling::Beside(name) => {
        // The outline reported it.
        if !outline.has_module(model, def) {
          continue;
        }
        let generic = def.type_params().next().is_some();
        let route = Route::beside(id, name.clone(), generic, ty.info().cloned());
        (ParsedRoute::Ok(Rc::new(route)), name.to_string())
      }
      Spelling::Type(spelled) => {
        let text = spelled.to_token_stream().to_string();
        let mut parsed = read_route(cx, def, &text, def.location(), tree);
        let report = match &parsed {
          ParsedRoute::Ok(route) => unsteady_held(def, route),
          ParsedRoute::Invalid => None,
        };
        if let Some(report) = report {
          cx.report(report);
          parsed = ParsedRoute::Invalid;
        }
        (parsed, compact(&text))
      }
    };
    if let ParsedRoute::Ok(route) = &parsed
      && let Some(ParsedRoute::Ok(theirs)) = schema.get(&id)
      && let Some(&(theirs_text, at)) = written.get(&id)
      && !theirs.same_type(route)
    {
      let name = def.name();
      let kind = DiagnosticKind::ModelError;
      cx.report(
        Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(format!(
            "the schema maps `{name}` to `{theirs_text}`, and this run's plan holds it as `{text}`"
          ))
          .help(format!(
            "remove the directive, or take `{name}` out of what the plan holds"
          ))
          .build(),
      );
    }
    held.insert(id, parsed);
  }
  held
}

/// The printed Rust `text`, with no space around a `::`, as a message shows it.
pub(crate) fn compact(text: &str) -> String {
  text.replace(" ::", "::").replace(":: ", "::")
}

/// Finds the argument location of the `type` argument on an `@extern` or `@repr` application.
fn type_arg_location(model: &Model, app_id: ApplicationId) -> Option<Location> {
  let app = model.application(app_id);
  for arg in app.arguments() {
    if model.member(arg.argument()).name() == "type" {
      let val = model.value(arg.value());
      return Some(arg.name_location().unwrap_or_else(|| val.location()));
    }
  }
  Some(app.location())
}

/// Finds a position's own `@repr(lang: "rust", type: …)` on `member`, returning `(text, at)`.
pub(crate) fn position_repr<'a>(
  model: &'a Model,
  member: Member<'a>,
) -> Option<(&'a str, Location)> {
  let repr_dir = model.builtins().repr();
  for &app_id in member.applications() {
    #[cfg(test)]
    crate::steps::tick();
    let app = model.application(app_id);
    if app.directive() != Resolution::Resolved(repr_dir) {
      continue;
    }
    let (mut lang, mut ty_str) = (None, None);
    for arg in app.arguments() {
      let name = model.member(arg.argument()).name();
      let value = model.value(arg.value());
      match (name, value.kind()) {
        ("lang", ValueKind::String(text)) => lang = Some(text),
        ("type", ValueKind::String(text)) => {
          let at = arg.name_location().unwrap_or_else(|| value.location());
          ty_str = Some((text, at));
        }
        _ => {}
      }
    }
    if lang == Some("rust") {
      return ty_str;
    }
  }
  None
}

/// The base's `Generator::rust_type` implementation (design §5.1, §5.2, §5.6).
pub(crate) fn default_rust_type<G: Generator + ?Sized>(
  cx: &mut GenCx<'_, '_>,
  _g: &G,
  at: Position<'_>,
) -> Option<RustType> {
  let model = cx.model();
  match at {
    Position::Member(member) => {
      let expr_id = member.ty()?;
      let expr = model.type_expr(expr_id);
      let owner = model.def(member.owner());
      // A `Presence` holds the null itself, so what it wraps is the type without its null.
      let presence = cx.tables().rust_attrs().presence(member.id());
      let force_non_null = presence || cx.tables().is_one_of(owner.id());
      let ty_id = expr.ty();

      if matches!(expr.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(ty_id).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }

      // An interface stores no field: its getter lends a trait object, and no `Box`. An argument of one is
      // stored, in the struct of the field's arguments.
      let of_interface = owner.kind() == DefKind::Interface && member.kind() == MemberKind::Field;
      let heap = !of_interface && wrap::has_heap(model, member);

      // Precedence step 1: the position's own `@repr(lang: "rust", type: …)`.
      if let Some((text, arg_at)) = position_repr(model, member) {
        let names = cx.tables().names();
        let scope: Vec<String> = owner
          .type_params()
          .filter_map(|param| names.type_param(owner.id(), param.index()))
          .map(|ident| ident.unraw().to_string())
          .collect();
        let route = match Route::read(text, arg_at, None, &scope, cx.tables().tree()) {
          Ok(route) => Rc::new(route),
          Err(diagnostic) => {
            cx.report(*diagnostic);
            return None;
          }
        };
        if !check_tier(cx, &route, arg_at) {
          return None;
        }
        let mut lower = Lower::Leaf(Leaf::Routed(route));
        if heap {
          lower = map_heap(cx, lower, expr.location())?;
        }
        if presence {
          lower = wrap::wrap_presence(lower);
        } else if !(force_non_null || model.ty(ty_id).non_null()) {
          lower = wrap::wrap_option(lower);
        }
        return complete_rust_type(cx, lower);
      }

      if of_interface && lends_trait_object(cx, ty_id) {
        return lent_interface(cx, ty_id, expr_id);
      }
      let mut lower = map_ty(cx, ty_id, expr_id, force_non_null, heap)?;
      if presence {
        lower = wrap::wrap_presence(lower);
      }
      complete_rust_type(cx, lower)
    }
    Position::TypeParamDefault { def, param } => {
      let expr_id = param.default()?;
      let expr = model.type_expr(expr_id);
      if matches!(expr.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(expr.ty()).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      let plain = cx.tables().generics().is_plain(def.id(), param.index());
      let lower = map_ty(cx, expr.ty(), expr_id, plain, false)?;
      complete_rust_type(cx, lower)
    }
    Position::UnionMember { member, .. } => {
      let expr_id = member.id();
      if matches!(member.kind(), TypeExprKind::Unresolved)
        || matches!(model.ty(member.ty()).kind(), TyKind::Unresolved)
      {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      let lower = map_ty(cx, member.ty(), expr_id, true, false)?;
      complete_rust_type(cx, lower)
    }
    Position::Aliased(def) => {
      let expr_id = def.aliased()?;
      let ty = model.ty(model.type_expr(expr_id).ty());
      if matches!(ty.kind(), TyKind::Unresolved) {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      // Each use has its own `Option`, or none. A bare parameter stands for its argument as it is.
      let bare = matches!(ty.kind(), TyKind::Param(_));
      let lower = map_ty(cx, ty.id(), expr_id, !bare, false)?;
      complete_rust_type(cx, lower)
    }
    Position::Constant(def) => {
      let constant = def.constant()?;
      let expr_id = constant.ty();
      let ty_id = model.type_expr(expr_id).ty();
      if matches!(model.ty(ty_id).kind(), TyKind::Unresolved) {
        report_unresolved(cx, unresolved_location(model, expr_id));
        return None;
      }
      // A value that is no `null` needs no `Option` around it.
      let held = !matches!(model.value(constant.value()).kind(), ValueKind::Null);
      let lower = map_ty(cx, ty_id, expr_id, held, false)?;
      complete_rust_type(cx, lower)
    }
  }
}

/// Whether the getter of an interface's own field of the type `ty_id` lends a trait object: the type is
/// an interface that the tree writes or finds a trait for, its `!` aside.
fn lends_trait_object(cx: &GenCx<'_, '_>, ty_id: TyId) -> bool {
  let TyKind::Named(named) = cx.model().ty(ty_id).kind() else {
    return false;
  };
  let def = named.def();
  let tables = cx.tables();
  tables.interfaces().is_lent(def) && !tables.routes().seen_by(Reader::Run).is_routed(def)
}

/// The type of such a field, written at `expr_id`: what the getter lends, which needs no value enum.
/// `None` after a report.
fn lent_interface(cx: &mut GenCx<'_, '_>, ty_id: TyId, expr_id: TypeExprId) -> Option<RustType> {
  let ty = cx.model().ty(ty_id);
  let TyKind::Named(named) = ty.kind() else {
    return None;
  };
  let def = named.def();
  let args = trait_args(cx, expr_id)?;
  let path = cx.render().trait_(def, &args)?;
  let lent: Type = parse_quote!(dyn #path);
  let leaf = Lower::Leaf(Leaf::Interface {
    def,
    args,
    instance: None,
  });
  let (ty, shape, lower) = if ty.non_null() {
    (lent, Shape::Plain, leaf)
  } else {
    let option = parse_quote!(::core::option::Option<#lent>);
    (
      option,
      Shape::Option { inner: lent },
      wrap::wrap_option(leaf),
    )
  };
  let by_ref = || RoleView::new(ViewSpec::ByRef, true);
  let views = [by_ref(), by_ref(), by_ref(), by_ref()];
  Some(RustType::from_base(
    ty,
    shape,
    views,
    false,
    false,
    Vec::new(),
    lower,
  ))
}

/// Maps `ty_id` (whose written occurrence is `expr_id`) to its recipe.
fn map_ty(
  cx: &mut GenCx<'_, '_>,
  ty_id: TyId,
  expr_id: TypeExprId,
  force_non_null: bool,
  heap: bool,
) -> Option<Lower> {
  let model = cx.model();
  let at = model.type_expr(expr_id).location();
  map_ty_at(cx, ty_id, at, Some(expr_id), force_non_null, heap)
}

/// Maps `ty_id` at diagnostic location `at` (optionally with its written `expr_id` for precise
/// unresolved locations). Wraps outside-in: `Option`, `@heap`'s `Box`, then `Vec`.
fn map_ty_at(
  cx: &mut GenCx<'_, '_>,
  ty_id: TyId,
  at: Location,
  expr_id: Option<TypeExprId>,
  force_non_null: bool,
  heap: bool,
) -> Option<Lower> {
  #[cfg(test)]
  crate::steps::tick();
  let model = cx.model();
  let ty = model.ty(ty_id);
  let non_null = force_non_null || ty.non_null();

  let mut lower = match ty.kind() {
    TyKind::Unresolved => {
      let spot = expr_id.map_or(at, |id| unresolved_location(model, id));
      report_unresolved(cx, spot);
      return None;
    }
    TyKind::Param(param) => {
      // A type parameter keeps its own nullness: `T` is bare, never `Option<T>`, and `T!` is the
      // projection `T::NonNull`, but for a parameter that is the non-null type already. One with no
      // name was refused, and reported.
      cx.tables().names().type_param(param.def(), param.index())?;
      let lower = Lower::Leaf(Leaf::Param {
        def: param.def(),
        index: param.index(),
        non_null: non_null && !cx.tables().generics().is_plain(param.def(), param.index()),
      });
      return if heap {
        map_heap(cx, lower, at)
      } else {
        Some(lower)
      };
    }
    TyKind::List(elem_id) => {
      if cx.tables().tree().heap(Heap::Vec).is_none() {
        report_unsupported(cx, at, "this tree's tier has no `Vec` path for a list type");
        return None;
      }
      let elem_expr = expr_id.and_then(|id| match model.type_expr(id).kind() {
        TypeExprKind::List(inner) => Some(inner),
        _ => None,
      });
      let elem_at = elem_expr.map_or(at, |id| model.type_expr(id).location());
      wrap::wrap_vec(map_ty_at(cx, elem_id, elem_at, elem_expr, false, false)?)
    }
    TyKind::Named(named) => Lower::Leaf(map_named(cx, ty_id, named, at, expr_id)?),
    _ => {
      report_unsupported(
        cx,
        at,
        "a type of this kind is not generated by this release",
      );
      return None;
    }
  };

  if heap {
    lower = map_heap(cx, lower, at)?;
  }
  if !non_null {
    lower = wrap::wrap_option(lower);
  }
  Some(lower)
}

/// `lower` in the `Box` of `@heap`, or `None` after a report at `at` when the tree's tier has none.
fn map_heap(cx: &mut GenCx<'_, '_>, lower: Lower, at: Location) -> Option<Lower> {
  if cx.tables().tree().heap(Heap::Box).is_none() {
    report_unsupported(cx, at, "this tree's tier has no `Box` path for `@heap`");
    return None;
  }
  Some(wrap::wrap_box(lower))
}

/// Maps the named type `named_ty`, `named`, by design §5.1's four-step precedence:
/// 1. schema `@repr(for:)`, or the type the run's plan holds the definition as;
/// 2. scalar `@extern(lang: "rust")`;
/// 3. design §5.2's built-in table;
/// 4. the generated item.
fn map_named(
  cx: &mut GenCx<'_, '_>,
  named_ty: TyId,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Leaf> {
  let model = cx.model();
  let def_id = named.def();
  let def = model.def(def_id);
  let routes = cx.tables().routes();

  // Steps 1 and 2: the plan's or the schema's `@repr(for:)`, then the scalar's
  // `@extern(lang: "rust")`.
  if let Some(route) = routes.seen_by(Reader::Run).route(def_id) {
    return apply_route(cx, route, def_id, named, at, expr_id);
  }

  // Step 3: design §5.2 built-in table.
  if let Some(primitive) = def.intrinsic() {
    return map_primitive(cx, primitive, at);
  }
  let builtins = model.builtins();
  if def_id == builtins.string() {
    return Some(Leaf::String);
  }
  if def_id == builtins.id() {
    return Some(Leaf::Id);
  }
  if def_id == builtins.bytes() {
    return Some(Leaf::Bytes);
  }
  if def_id == builtins.non_zero() {
    return map_non_zero(cx, named, at, expr_id);
  }
  if Some(def_id) == routes.btree_map {
    return map_builtin_map(cx, Heap::BTreeMap, MapKind::BTree, named, at, expr_id);
  }
  if Some(def_id) == routes.hash_map {
    return map_builtin_map(cx, Heap::HashMap, MapKind::Hash, named, at, expr_id);
  }
  if Some(def_id) == routes.btree_set {
    return map_builtin_set(cx, Heap::BTreeSet, SetKind::BTree, named, at, expr_id);
  }
  if Some(def_id) == routes.hash_set {
    return map_builtin_set(cx, Heap::HashSet, SetKind::Hash, named, at, expr_id);
  }
  if def_id == builtins.type_ref() || def_id == builtins.map_key() || def.is_metadata() {
    report_unsupported(
      cx,
      at,
      "this built-in type has no Rust representation at a field position",
    );
    return None;
  }

  // Step 4: generated item, or refusal.
  match def.kind() {
    DefKind::Scalar => {
      report_unmapped_scalar(cx, def.name(), at);
      None
    }
    DefKind::Interface if def.is_marker() => {
      report_unsupported(
        cx,
        at,
        "a marker has no Rust type: it is a trait with no method",
      );
      None
    }
    DefKind::Interface => match cx.place(def_id) {
      Place::Here | Place::OtherTree => {
        let interfaces = cx.tables().interfaces();
        let instance = interfaces.instance_of(model, named_ty);
        if let Err(reason) = interfaces.value_enum(def_id, instance) {
          report_no_value_enum(cx, def, reason, at, expr_id);
          return None;
        }
        Some(Leaf::Interface {
          def: def_id,
          args: map_type_args(cx, named, at, expr_id)?,
          instance,
        })
      }
      Place::OtherCrate => {
        let kind = DiagnosticKind::Unsupported;
        let path = cx.path_to(def_id);
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message(held_by_a_crate(model, def_id, path))
            .help(HELP_NO_ITEM)
            .build(),
        );
        None
      }
      Place::Nowhere => {
        report_no_item(cx, def, at);
        None
      }
    },
    DefKind::Object | DefKind::InputObject | DefKind::Enum | DefKind::Union => {
      if cx.path_to(def_id).is_none() {
        report_no_item(cx, def, at);
        return None;
      }
      check_nullable_args(cx, named, at, expr_id)?;
      Some(Leaf::Generated {
        def: def_id,
        args: map_type_args(cx, named, at, expr_id)?,
      })
    }
    _ => {
      report_unsupported(
        cx,
        at,
        "a definition of this kind is not generated by this release",
      );
      None
    }
  }
}

/// Applies a route.
fn apply_route(
  cx: &mut GenCx<'_, '_>,
  route: &ParsedRoute,
  def_id: DefId,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Leaf> {
  let ParsedRoute::Ok(route) = route else {
    return None;
  };
  if !check_tier(cx, route, at) {
    return None;
  }
  if !route.takes_args() {
    return Some(Leaf::Routed(Rc::clone(route)));
  }
  Some(Leaf::ExternGeneric {
    def: def_id,
    route: Rc::clone(route),
    collection: cx.model().def(def_id).collection(),
    args: map_type_args(cx, named, at, expr_id)?,
  })
}

/// Checks that each argument of `named`, an occurrence of a generated item, is nullable where the
/// item needs one: a `Presence` stands around the parameter, and a non-null argument would make the
/// field required. `None` after a report at the first that is not.
fn check_nullable_args(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<()> {
  let model = cx.model();
  let asked = cx.tables().generics();
  let refused = named
    .args()
    .iter()
    .enumerate()
    .filter(|&(_, &arg)| model.ty(arg).non_null())
    .find_map(|(index, _)| Some((index, asked.asks_null(named.def(), index as u32)?)));
  let Some((index, field)) = refused else {
    return Some(());
  };
  let field = model.member(field);
  let name = field.name();
  let owner = model.def(field.owner()).name();
  let at = written_args(model, expr_id)
    .get(index)
    .map_or(at, |&id| model.type_expr(id).location());
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "`{owner}` tells an absent `{name}` from a null one, and this argument is non-null, so \
         here `{name}` is required and cannot be absent"
      ))
      .label(field.location(), "the field")
      .help("pass a nullable argument, or write `@rust(presence: false)` on the field")
      .build(),
  );
  None
}

/// The type arguments written at the occurrence `expr_id`: a filled default is not one.
pub(crate) fn written_args(model: &Model, expr_id: Option<TypeExprId>) -> &[TypeExprId] {
  expr_id
    .and_then(|id| match model.type_expr(id).kind() {
      TypeExprKind::Named(expr) => Some(expr.args()),
      _ => None,
    })
    .unwrap_or(&[])
}

/// Maps all type arguments of `named`, keeping each argument's nullness as `NamedTy::args()`
/// holds it (collection keys and members are already non-null there), but for an argument whose
/// parameter stands for its non-null form. `None` after a report at an argument that only the tree
/// that holds the item could pass on.
fn map_type_args(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Vec<Rc<Lower>>> {
  let model = cx.model();
  let written = written_args(model, expr_id);
  let mut out = Vec::with_capacity(named.args().len());
  for (index, &arg_ty_id) in named.args().iter().enumerate() {
    let arg_expr = written.get(index).copied();
    let arg_at = arg_expr.map_or(at, |id| model.type_expr(id).location());
    let (def, index) = (named.def(), index as u32);
    let generics = cx.tables().generics();
    if cx.place(def).is_elsewhere() && generics.is_read_both_ways(def, index) {
      report_read_both_ways(cx, model.def(def), index, arg_at);
      return None;
    }
    let plain = generics.is_plain(def, index);
    let arg = map_ty_at(cx, arg_ty_id, arg_at, arg_expr, plain, false)?;
    out.push(Rc::new(arg));
  }
  Some(out)
}

/// What the occurrence of an interface written at `expr_id` passes for its type parameters: none for one
/// with no parameter. `None` after a report.
pub(crate) fn trait_args(cx: &mut GenCx<'_, '_>, expr_id: TypeExprId) -> Option<Vec<Rc<Lower>>> {
  let model = cx.model();
  let expr = model.type_expr(expr_id);
  let TyKind::Named(named) = model.ty(expr.ty()).kind() else {
    return None;
  };
  map_type_args(cx, named, expr.location(), Some(expr_id))
}

/// `args`, what `of` is given for its type parameters, as [`map_type_args`] maps an occurrence's. `None`
/// after a report at `at`.
pub(crate) fn args_of(
  cx: &mut GenCx<'_, '_>,
  of: DefId,
  args: &[TyId],
  at: Location,
) -> Option<Vec<Rc<Lower>>> {
  let args = (0..).zip(args).map(|(index, &arg)| {
    let plain = cx.tables().generics().is_plain(of, index);
    map_ty_at(cx, arg, at, None, plain, false).map(Rc::new)
  });
  args.collect()
}

/// Maps a `core` intrinsic [`Primitive`] under design §5.2.
fn map_primitive(cx: &mut GenCx<'_, '_>, primitive: Primitive, at: Location) -> Option<Leaf> {
  match primitive {
    Primitive::Bool => Some(Leaf::Bool),
    Primitive::Char => Some(Leaf::Char),
    Primitive::F32 => Some(Leaf::Float(FloatWidth::F32)),
    Primitive::F64 => Some(Leaf::Float(FloatWidth::F64)),
    Primitive::Int(int) => {
      if matches!(int.width(), 8 | 16 | 32 | 64 | 128) {
        Some(Leaf::Int {
          signed: int.is_signed(),
          width: int.width(),
        })
      } else {
        let name = format!("{}{}", if int.is_signed() { "i" } else { "u" }, int.width());
        report_unmapped_width(cx, &name, at);
        None
      }
    }
    _ => {
      report_unsupported(
        cx,
        at,
        "a primitive of this kind is not generated by this release",
      );
      None
    }
  }
}

/// Maps `NonZero<T>` under design §5.2.
fn map_non_zero(
  cx: &mut GenCx<'_, '_>,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Leaf> {
  let model = cx.model();
  let Some(&arg_id) = named.args().first() else {
    report_unsupported(cx, at, "`NonZero` has no type argument");
    return None;
  };
  let arg = model.ty(arg_id);
  match arg.kind() {
    TyKind::Unresolved => {
      let spot = expr_id.map_or(at, |id| unresolved_location(model, id));
      report_unresolved(cx, spot);
      None
    }
    TyKind::Named(inner) => match model.def(inner.def()).intrinsic() {
      Some(Primitive::Int(int)) if matches!(int.width(), 8 | 16 | 32 | 64 | 128) => {
        Some(Leaf::NonZero {
          signed: int.is_signed(),
          width: int.width(),
        })
      }
      Some(Primitive::Int(int)) => {
        let name = format!(
          "NonZero<{}{}>",
          if int.is_signed() { "i" } else { "u" },
          int.width()
        );
        report_unmapped_width(cx, &name, at);
        None
      }
      _ => {
        report_unsupported(
          cx,
          at,
          "`NonZero` of this type is not generated by this release",
        );
        None
      }
    },
    _ => {
      report_unsupported(
        cx,
        at,
        "`NonZero` of this type is not generated by this release",
      );
      None
    }
  }
}

/// Maps `BTreeMap<K, V>` or `HashMap<K, V>`.
fn map_builtin_map(
  cx: &mut GenCx<'_, '_>,
  heap: Heap,
  kind: MapKind,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Leaf> {
  if cx.tables().tree().heap(heap).is_none() {
    let message = match kind {
      MapKind::BTree => "this tree's tier has no `BTreeMap` path",
      MapKind::Hash => "this tree's tier has no `HashMap` path",
    };
    report_unsupported(cx, at, message);
    return None;
  }
  let mut args = map_type_args(cx, named, at, expr_id)?.into_iter();
  let (Some(key), Some(value), None) = (args.next(), args.next(), args.next()) else {
    report_unsupported(cx, at, "a map type must carry two type arguments");
    return None;
  };
  Some(Leaf::Map { kind, key, value })
}

/// Maps `BTreeSet<T>` or `HashSet<T>`.
fn map_builtin_set(
  cx: &mut GenCx<'_, '_>,
  heap: Heap,
  kind: SetKind,
  named: NamedTy<'_>,
  at: Location,
  expr_id: Option<TypeExprId>,
) -> Option<Leaf> {
  if cx.tables().tree().heap(heap).is_none() {
    let message = match kind {
      SetKind::BTree => "this tree's tier has no `BTreeSet` path",
      SetKind::Hash => "this tree's tier has no `HashSet` path",
    };
    report_unsupported(cx, at, message);
    return None;
  }
  let mut args = map_type_args(cx, named, at, expr_id)?.into_iter();
  let (Some(member), None) = (args.next(), args.next()) else {
    report_unsupported(cx, at, "a set type must carry one type argument");
    return None;
  };
  Some(Leaf::Set { kind, member })
}

/// Builds a complete `RustType` with its type as the module being emitted spells it, its shape, four
/// views, `Copy`/`Default` flags, recursion edges and recipe.
fn complete_rust_type(cx: &GenCx<'_, '_>, lower: Lower) -> Option<RustType> {
  complete_in(cx, &cx.render(), lower)
}

/// The type of the item of `def`, which has no type parameter, as the module `from` spells it.
pub(crate) fn item_type(cx: &GenCx<'_, '_>, def: DefId, from: ModuleId) -> Option<RustType> {
  let render = Render {
    from: Some(from),
    ..cx.render()
  };
  let args = Vec::new();
  let mut ty = complete_in(cx, &render, Lower::Leaf(Leaf::Generated { def, args }))?;
  ty.set_default(cx.tables().defaultable().has(def));
  Some(ty)
}

/// [`complete_rust_type`], as the module `render` writes for spells it.
fn complete_in(cx: &GenCx<'_, '_>, render: &Render<'_>, lower: Lower) -> Option<RustType> {
  let model = cx.model();
  let tables = cx.tables();
  let ty = render.ty(&lower)?;
  let (shape, role_views, copy, default) =
    views::classify(render, tables.facts(), cx.options(), &ty, &lower)?;
  let holds = wrap::holds_of(model, tables.generics(), tables.facts(), &lower);
  Some(RustType::from_base(
    ty, shape, role_views, copy, default, holds, lower,
  ))
}

/// Finds the innermost unresolved written `TypeExpr` inside `expr_id`.
fn unresolved_location(model: &Model, expr_id: TypeExprId) -> Location {
  let mut current = expr_id;
  loop {
    let expr = model.type_expr(current);
    match expr.kind() {
      TypeExprKind::Unresolved => return expr.location(),
      TypeExprKind::List(inner) => {
        if matches!(
          model.ty(model.type_expr(inner).ty()).kind(),
          TyKind::Unresolved
        ) {
          current = inner;
          continue;
        }
        return expr.location();
      }
      TypeExprKind::Named(named) => {
        if let Some(&arg) = named.args().iter().find(|&&id| {
          matches!(
            model.ty(model.type_expr(id).ty()).kind(),
            TyKind::Unresolved
          )
        }) {
          current = arg;
          continue;
        }
        return expr.location();
      }
      _ => return expr.location(),
    }
  }
}

/// Reports `smear::codegen::unresolved` at `at`, deduplicated across stages and the walk.
fn report_unresolved(cx: &mut GenCx<'_, '_>, at: Location) {
  cx.report_unresolved(at, "this type did not resolve");
}

/// Whether the tree's tier has a path for every name of `route`, and of what is recorded of its
/// type, that the base knows. A position that uses a route it has not is
/// `smear::codegen::unsupported` at `at`; a route no position uses is never asked.
///
/// What is recorded is what the route answers. A record of one whole instance of a generic scalar,
/// `crate::Bag<u8>`, is not asked here: rustc reports a name it holds in the file.
fn check_tier(cx: &mut GenCx<'_, '_>, route: &Route, at: Location) -> bool {
  let facts = cx.tables().facts();
  let recorded = || route.info(facts).and_then(TypeInfo::missing);
  let Some(heap) = route.missing().or_else(recorded) else {
    return true;
  };
  let name = heap.name();
  let tier = cx.tables().tree().tier();
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "this position's Rust type, or what is recorded of it, names `{name}`, which this tree's \
         tier, `{tier:?}`, has no path for"
      ))
      .help("name a type the tier has, or raise the tree's tier with `CodegenOptions::with_tier`")
      .build(),
  );
  false
}

/// Reports `smear::codegen::unsupported` at `at`.
fn report_unsupported(cx: &mut GenCx<'_, '_>, at: Location, message: &'static str) {
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  );
}

/// The help of a report of a position whose definition the plan may hold as another type.
const HELP_NO_ITEM: &str = "hold it as another type in the plan, or map this position with \
                            `@repr(lang: \"rust\", type: \"…\")`";

/// Reports `smear::codegen::unsupported` at `at`, which names `def`, a definition with no item to
/// name. An emitted definition has none only when its name was refused, which was reported.
fn report_no_item(cx: &mut GenCx<'_, '_>, def: Def<'_>, at: Location) {
  let disposition = cx.tables().disposition(def.id());
  let why = match disposition {
    Disposition::Emit(_) | Disposition::Extern(_) => return,
    Disposition::Skip => {
      "it is one of smear's or GraphQL's own definitions, which this release gives no Rust type"
    }
    Disposition::LeftOut(LeftOut::TypeRef) => {
      "it is left out of the output, since it can hold a `TypeRef` value"
    }
    Disposition::LeftOut(LeftOut::Planned) => "this run's plan gives it no item",
    _ => "this release does not generate it",
  };
  let help = if disposition == Disposition::LeftOut(LeftOut::Planned) {
    HELP_NO_ITEM
  } else {
    "map this position with `@repr(lang: \"rust\", type: \"…\")`"
  };
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!("`{}` has no Rust type here: {why}", def.name()))
      .help(help)
      .build(),
  );
}

/// Reports `smear::codegen::unsupported` at `at`, an argument for the parameter `index` of `def`,
/// whose item is elsewhere and reads it both as it stands and as `T!`.
fn report_read_both_ways(cx: &mut GenCx<'_, '_>, def: Def<'_>, index: u32, at: Location) {
  let path = cx
    .path_to(def.id())
    .map(|path| compact(&path.to_token_stream().to_string()))
    .unwrap_or_default();
  let param = def.type_params().nth(index as usize);
  let param = param.map_or("", |param| param.name());
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "`{}`, at `{path}`, reads `{param}` both as it stands and as `{param}!`: only the tree that \
         holds it can say what `{param}!` is for this argument",
        def.name()
      ))
      .help(format!(
        "read `{param}` one way there, or map this position with `@repr(lang: \"rust\", type: \
         \"…\")`"
      ))
      .build(),
  );
}

/// Reports `smear::codegen::value-enum-required` at `at`, which names the interface `def`, for the
/// `reason` it has none, where the type is written at `written`.
fn report_no_value_enum(
  cx: &mut GenCx<'_, '_>,
  def: Def<'_>,
  reason: NoValue,
  at: Location,
  written: Option<TypeExprId>,
) {
  let kind = DiagnosticKind::ValueEnumRequired;
  let (message, help) = if reason == NoValue::Parameters {
    let written = written.map(|at| spelled(cx.model(), at));
    (
      format!(
        "`{}` has a value enum for each type the schema writes, and none for a parameter",
        written.as_deref().unwrap_or(def.name())
      ),
      "give the interface no parameter, or map this position with `@repr(lang: \"rust\", type: \
       \"…\")`",
    )
  } else {
    let why = why_no_value(cx.model(), cx.tables(), def.id(), reason);
    (
      format!(
        "this position holds a `{}`, which has no value enum: {why}",
        def.name()
      ),
      "turn the value enum on with `InterfaceOptions::with_value_enum`, or map this position with \
       `@repr(lang: \"rust\", type: \"…\")`",
    )
  };
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  );
}

/// The `reason` that `interface` has no value enum, as a report says it.
pub(crate) fn why_no_value(
  model: &Model,
  tables: &Tables,
  interface: DefId,
  reason: NoValue,
) -> String {
  let name = |id: DefId| model.def(id).name();
  match reason {
    NoValue::Parameters => String::from("each of its instantiations has one of its own"),
    NoValue::Off => String::from("`InterfaceOptions::with_value_enum` turns it off"),
    NoValue::Generic(object) => {
      format!("the generic object `{}` implements it", name(object))
    }
    NoValue::Held(object) => format!(
      "`{}` implements it, and is held as `{}`",
      name(object),
      tables.routes().seen_by(Reader::Run).shown(object)
    ),
    NoValue::NotHere(object) => match tables.tree().path_to(model, None, object) {
      Some(path) => format!(
        "`{}` implements it, and its item is at `{}`",
        name(object),
        compact(&path.to_token_stream().to_string())
      ),
      None => format!(
        "`{}` implements it, and this run gives it no item",
        name(object)
      ),
    },
    NoValue::There => {
      let found = tables.outline().found(interface);
      let why = found.and_then(WrittenDef::no_value).unwrap_or_default();
      format!("the run that wrote it gives it none, since {why}")
    }
  }
}

/// Reports `smear::codegen::unmapped-type` for a custom scalar with no Rust mapping.
fn report_unmapped_scalar(cx: &mut GenCx<'_, '_>, name: &str, at: Location) {
  let kind = DiagnosticKind::UnmappedType;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!("custom scalar `{name}` has no Rust type"))
      .help(format!(
        "bind `{name}` with `@extern(lang: \"rust\", type: \"…\")` on the scalar, override it \
         with `@repr(for: {name}, lang: \"rust\", type: \"…\")` on the schema or `@repr(lang: \
         \"rust\", type: \"…\")` on this position, or register a mapping through the Rust API"
      ))
      .build(),
  );
}

/// Reports `smear::codegen::unmapped-type` for an integer width outside Rust's native widths.
fn report_unmapped_width(cx: &mut GenCx<'_, '_>, name: &str, at: Location) {
  let kind = DiagnosticKind::UnmappedType;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "integer type `{name}` has no built-in Rust type until `numo` is released"
      ))
      .help(format!(
        "override `{name}` with `@repr(for: {name}, lang: \"rust\", type: \"…\")` on the schema, \
         `@repr(lang: \"rust\", type: \"…\")` on this position, or register a mapping through the \
         Rust API"
      ))
      .build(),
  );
}

#[cfg(test)]
mod tests;
