//! `GenCx`, the context every hook is handed, and the base's default hooks.

use core::cell::{Cell, RefCell};
use std::collections::BTreeSet;

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Cx, Def, DefId, Diagnostic, Member, MemberId, Model, ModuleId, SourceMap, TyId, TyKind, TypeExpr,
  TypeExprId,
};
use syn::{Ident, Path, Type};
use tokora::diagnostic::{Diagnose, Location, Severity};
use vitrina_codegen::{FieldModel, VariantModel};

use crate::{
  CodegenOptions, DiagnosticKind, Generator, Items, Layer, Place, Position, RustType, TypeInfo,
  driver::Tables,
  names::TYPENAME,
  tree,
  types::{layer, render::Render},
  values::Refused,
};

/// Set of already-reported unresolved `(source_id, span)` keys shared across stages and hooks.
pub(crate) type UnresolvedSet = BTreeSet<(u32, Option<(usize, usize)>)>;

/// A refusal that was reported: its place and its text.
#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct Told {
  source: u32,
  span: Option<(usize, usize)>,
  text: String,
}

/// What a run keeps beside smear's list, shared by the driver and every hook's context.
#[derive(Default)]
pub(crate) struct Reports {
  /// The warnings the walk reported so far, every hook's.
  pub(crate) warnings: Cell<usize>,
  /// Unresolved locations already reported, so that a single unresolved node is never reported
  /// twice.
  pub(crate) unresolved: RefCell<UnresolvedSet>,
  /// What was refused already, by its place and its text: one value may be asked for more than once.
  refused: RefCell<BTreeSet<Told>>,
  /// Duplicate-field refusals already reported, keyed without formatted text by
  /// `(second source, second span, field)` so shared constant references deduplicate before any
  /// diagnostic string is allocated.
  duplicate_fields: RefCell<BTreeSet<(u32, Option<(usize, usize)>, MemberId)>>,
  /// The first thing an emitted definition needs that is missing: where, and what.
  lost: Cell<Option<(Location, &'static str)>>,
  /// Whether a hook of the layout owner is running.
  in_hook: Cell<bool>,
  /// Whether one reported an error.
  hook_failed: Cell<bool>,
  /// Whether a stage or a hook reported one.
  failed: Cell<bool>,
}

impl Reports {
  /// Records that `what`, which an emitted definition needs at `at`, is missing. The first is kept.
  pub(crate) fn lose(&self, at: Location, what: &'static str) {
    if self.lost.get().is_none() {
      self.lost.set(Some((at, what)));
    }
  }

  /// The first thing recorded as missing: where, and what.
  pub(crate) fn lost(&self) -> Option<(Location, &'static str)> {
    self.lost.get()
  }

  /// Reports `diagnostic` into the walk's list through `cx`, and counts what the list may drop.
  pub(crate) fn report(&self, cx: &mut Cx<'_>, diagnostic: Diagnostic) {
    if diagnostic.severity() == Severity::Warning {
      self.warnings.set(self.warnings.get().saturating_add(1));
    } else if diagnostic.severity() == Severity::Error {
      self.failed.set(true);
      if self.in_hook.get() {
        self.hook_failed.set(true);
      }
    }
    cx.report(diagnostic);
  }

  /// Whether an error was reported, so that no file is written.
  pub(crate) fn failed(&self) -> bool {
    self.failed.get()
  }

  /// Whether each definition this run writes has all it needs, and no hook of the layout owner
  /// reported an error. An error of a stage that loses nothing is not one.
  pub(crate) fn sound(&self) -> bool {
    !self.hook_failed.get() && self.lost.get().is_none()
  }
}

/// The context a hook is handed: smear's walk context, the tables the base built before the first
/// definition was emitted, the generator's options, and the module being emitted.
///
/// It wraps smear's [`Cx`] and buffers nothing: a report goes through [`Cx::report`] at once, so
/// the analysis's diagnostic ceiling bounds the walk's list however much a hook reports. It counts
/// each warning, kept or dropped, which [`Output::warning_count`](crate::Output::warning_count)
/// answers.
pub struct GenCx<'w, 'a> {
  cx: &'w mut Cx<'a>,
  tables: &'w Tables,
  options: &'w CodegenOptions,
  module: Option<ModuleId>,
  /// What the run keeps beside smear's list.
  reports: &'w Reports,
}

impl<'w, 'a> GenCx<'w, 'a> {
  /// The context of a hook that emits into `module`, `None` for the tree's root module, and
  /// that keeps in `reports` what the run keeps beside smear's list.
  pub(crate) fn new(
    cx: &'w mut Cx<'a>,
    tables: &'w Tables,
    options: &'w CodegenOptions,
    module: Option<ModuleId>,
    reports: &'w Reports,
  ) -> Self {
    Self {
      cx,
      tables,
      options,
      module,
      reports,
    }
  }

  /// What `hook`, one of the layout owner's, answers: an error it reports is a hook's. A hook that
  /// calls another through the generator is still the one that runs.
  pub(crate) fn in_hook<R>(&mut self, hook: impl FnOnce(&mut Self) -> R) -> R {
    let outer = self.reports.in_hook.replace(true);
    let answer = hook(self);
    self.reports.in_hook.set(outer);
    answer
  }

  /// Crate-private access to the tables built by `Driver::begin`.
  #[inline]
  pub(crate) const fn tables(&self) -> &'w Tables {
    self.tables
  }

  /// The speller of a type as the module being emitted names it.
  pub(crate) fn render(&self) -> Render<'w> {
    Render {
      model: self.cx.model(),
      tree: self.tables.tree(),
      names: self.tables.names(),
      options: self.options,
      from: self.module,
      qualified: None,
    }
  }

  /// Records that `what`, which the item being emitted needs at `at`, is missing: when nothing
  /// reports an error, the run reports this, and writes no file.
  pub(crate) fn lose(&self, at: Location, what: &'static str) {
    self.reports.lose(at, what);
  }

  /// Reports `smear::codegen::unresolved` at `at` unless already reported there.
  pub(crate) fn report_unresolved(&mut self, at: Location, message: &'static str) {
    let key = (
      at.source(),
      at.span().map(|span| (span.start(), span.end())),
    );
    if !self.reports.unresolved.borrow_mut().insert(key) {
      return;
    }
    let kind = DiagnosticKind::Unresolved;
    self.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .help(
          "the analysis refused it under a code this run waives, and smear-codegen writes no Rust \
           for what did not resolve: correct the schema and analyze again",
        )
        .build(),
    );
  }

  /// Reports why the default at `at` has no Rust expression, for the hook that asks for it, and
  /// records that the item being emitted lacks it.
  pub(crate) fn refuse(&mut self, refused: &Refused, at: Location) {
    match refused {
      Refused::Unresolved(value) => self.report_unresolved(*value, "this value did not resolve"),
      Refused::DuplicateField {
        def,
        field,
        first,
        second,
      } => {
        let key = (
          second.source(),
          second.span().map(|span| (span.start(), span.end())),
          *field,
        );
        if self.reports.duplicate_fields.borrow_mut().insert(key) {
          let diagnostic = crate::values::duplicate_field_diagnostic(
            self.cx.model(),
            *def,
            *field,
            *first,
            *second,
          );
          self.report(diagnostic);
        }
      }
      Refused::Report(diagnostic) => {
        let at = diagnostic.primary();
        let span = at.span().map(|span| (span.start(), span.end()));
        let key = Told {
          source: at.source(),
          span,
          text: diagnostic.to_string(),
        };
        if self.reports.refused.borrow_mut().insert(key) {
          self.report((**diagnostic).clone());
        }
      }
      Refused::Missing => {}
    }
    self.lose(at, "the Rust expression of this default");
  }

  /// The model the walk reads, borrowed for as long as the analysis is, so that a hook may hold a
  /// view of it while it reports.
  #[inline]
  pub fn model(&self) -> &'a Model {
    self.cx.model()
  }

  /// The analysis's sources, which a diagnostic's locations number.
  #[inline]
  pub fn sources(&self) -> &'a SourceMap {
    self.cx.sources()
  }

  /// Reports `diagnostic`, built with [`Diagnostic::builder`], into the walk's list: smear's
  /// [`Cx::report`]. An error anywhere means no file is written.
  #[inline]
  pub fn report(&mut self, diagnostic: Diagnostic) {
    self.reports.report(self.cx, diagnostic);
  }

  /// The base's options, as the generator holds them.
  #[inline]
  pub fn options(&self) -> &CodegenOptions {
    self.options
  }

  /// The module being emitted: the definition's module in a hook called for a definition, and
  /// `None` at the tree's root module, where [`program`](Generator::program)'s items go.
  #[inline]
  pub fn module(&self) -> Option<ModuleId> {
    self.module
  }

  /// The path from the module being emitted to `def`'s item, which climbs to the tree's root and
  /// goes down: `self::app::User` from the root module, `super::app::User` from
  /// `app`, even within `app`, and `super::super::geo::Point` from `app::models`. The item of a
  /// stated package is at its absolute path, `::geo::Point`.
  ///
  /// `None` when the definition has no Rust item: a scalar, a directive, or a definition the base
  /// skips, leaves out or refuses.
  pub fn path_to(&self, def: DefId) -> Option<Path> {
    self.tables.tree().path_to(self.model(), self.module, def)
  }

  /// The path from the module being emitted to the value enum of `interface`, `super::app::NodeValue`,
  /// which a field typed by the interface holds. `None` when it has none, and for an interface with
  /// type parameters, which has one for each instantiation: [`value_path_at`](Self::value_path_at) answers
  /// those. The path to the interface's trait is [`path_to`](Self::path_to)'s.
  pub fn value_path(&self, interface: DefId) -> Option<Path> {
    let mut params = self.model().def(interface).type_params();
    params
      .next()
      .is_none()
      .then(|| self.render().value(interface, 0))?
  }

  /// The path of the value enum that a position of the interface type `ty` holds, its `!` aside:
  /// `super::app::EdgeUserValue` for `Edge<User>`. `None` when it has none, and for any other type.
  pub fn value_path_at(&self, ty: TyId) -> Option<Path> {
    let model = self.model();
    let TyKind::Named(named) = model.ty(ty).kind() else {
      return None;
    };
    let at = self.tables.interfaces().instance_of(model, ty)?;
    self.render().value(named.def(), at)
  }

  /// The path of each value enum of `interface` that this run writes, or of the one that it finds.
  pub(crate) fn value_paths(&self, interface: DefId) -> Vec<Path> {
    let render = self.render();
    if render.tree.value_elsewhere(interface).is_some() {
      return render.value(interface, 0).into_iter().collect();
    }
    let enums = self.tables.interfaces().enums(interface);
    enums
      .filter_map(|(at, _)| render.value(interface, at))
      .collect()
  }

  /// The path to the extension trait of `interface`, `super::app::NodeExt`, or `None` when it has
  /// none.
  pub fn ext_path(&self, interface: DefId) -> Option<Path> {
    self.render().ext(interface)
  }

  /// The path to the trait that answers an object's name, `super::Typename`, or `None` when the tree
  /// has no interface with fields.
  pub fn typename_path(&self) -> Option<Path> {
    let name = || Ident::new(TYPENAME, Span::call_site());
    let any = self.tables.interfaces().any();
    any.then(|| tree::scope_path(self.model(), self.module, name()))
  }

  /// The path from the module being emitted to the struct of the arguments of `field`,
  /// `super::app::UserOrdersArgs`; `None` when this run writes none for it.
  pub fn arguments_path(&self, field: MemberId) -> Option<Path> {
    let name = self.tables.names().arguments(field)?.clone();
    let model = self.model();
    let owner = model.def(model.member(field).owner());
    let tree = self.tables.tree();
    tree.path_in(model, self.module, owner.module(), name)
  }

  /// The members that `def`'s item has: those the run's plan does not leave out, in order. For an
  /// item elsewhere, those of its package's schema; none where it has no item.
  pub fn members(&self, def: DefId) -> &[MemberId] {
    self.tables.outline().item_members(def)
  }

  /// Where `def`'s item is.
  pub fn place(&self, def: DefId) -> Place {
    self.tables.outline().place(def)
  }

  /// The path from the module being emitted to the tree's scope marker, climbing as
  /// [`path_to`](Self::path_to) does: `self::Scope` from the root module, and `super::Scope` from a
  /// package's.
  pub fn scope_path(&self) -> Path {
    tree::scope_path(self.model(), self.module, self.options.scope())
  }

  /// The Rust name recorded for `def`'s item, or `None` when none is.
  #[inline]
  pub fn rust_name(&self, def: DefId) -> Option<&Ident> {
    self.tables.rust_name(def)
  }

  /// The Rust name recorded for `member`, a field, an input field, an argument or an enum value, or
  /// `None` when none is.
  #[inline]
  pub fn member_name(&self, member: MemberId) -> Option<&Ident> {
    self
      .tables
      .member_name(member)
      .or_else(|| self.tables.variant_name(member))
  }

  /// The Rust type recorded for `member`'s position, or `None` when none is.
  #[inline]
  pub fn field_type(&self, member: MemberId) -> Option<&RustType> {
    self.tables.field_type(member)
  }

  /// How the schema reads `member`'s type, layer by layer: `None` when it has none, did not
  /// resolve, or writes out more types than a position may. See [`Layer`](crate::Layer).
  #[inline]
  pub fn layers(&self, member: MemberId) -> Option<Layer> {
    layer::of(self.model(), self.tables, member)
  }

  /// The Rust name recorded for the variant that `member` of a union is, or `None` when none is.
  #[inline]
  pub fn union_variant(&self, member: TypeExprId) -> Option<&Ident> {
    self.tables.names().union_variant(member)
  }

  /// The Rust type recorded for `member` of a union, or `None` when none is.
  #[inline]
  pub fn union_type(&self, member: TypeExprId) -> Option<&RustType> {
    self.tables.union_type(member)
  }

  /// What the base knows about the Rust type `ty`, or `None` when it records nothing for it
  ///.
  #[inline]
  pub fn type_info(&self, ty: &Type) -> Option<&TypeInfo> {
    self.tables.type_info(ty)
  }

  /// The indices of `def`'s type parameters that carry `vitrina::Nullness<Scope>`, in parameter
  /// order. Empty when `def` is not generic or bounds no parameter.
  ///
  /// A hook that writes a type of its own for a member writes the schema's `T!` as `T::NonNull` when
  /// `T` is listed here, and as `T` when it is not.
  #[inline]
  pub fn bounded(&self, def: DefId) -> &[u32] {
    self.tables.generics().bounded(def)
  }

  /// The base's object type.
  pub fn default_object<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    crate::kinds::object::default_object(self, g, def)
  }

  /// The base's input object, a `@oneOf` one's included.
  pub fn default_input_object<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    if self.tables.is_one_of(def.id()) {
      return crate::kinds::one_of::default_one_of(self, g, def);
    }
    crate::kinds::object::default_input_object(self, g, def)
  }

  /// The base's enum.
  pub fn default_enum<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    crate::kinds::enumeration::default_enum(self, g, def)
  }

  /// The base's interface: its trait, its extension trait and its value enum. A marker is
  /// its trait, and an impl for each Rust type whose definition lists it. One with type parameters is
  /// `smear::codegen::unsupported` in this release.
  pub fn default_interface<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    let _ = g;
    crate::kinds::interface::default_interface(self, def)
  }

  /// The base's union: an enum with a newtype variant for each member.
  pub fn default_union<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    crate::kinds::union::default_union(self, g, def)
  }

  /// The base's type alias: a Rust alias of the same name, or nothing, after a warning, for one that
  /// Rust cannot write.
  pub fn default_alias<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    let _ = g;
    crate::kinds::alias::default_alias(self, def)
  }

  /// The base's constant: its function, and its `const` item where its value is `const`.
  pub fn default_constant<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    let _ = g;
    crate::kinds::constant::default_constant(self, def)
  }

  /// The base's answer to a kind of definition this release does not know:
  /// `smear::codegen::unsupported`, and nothing.
  pub fn default_other<G: Generator + ?Sized>(&mut self, g: &G, def: Def<'_>) -> Items {
    let _ = g;
    self.unsupported(
      def.location(),
      "a definition of this kind is not generated by this release",
    );
    Items::new()
  }

  /// The base's field of `owner`, an object or an input object.
  pub fn default_field<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Option<FieldModel> {
    crate::kinds::object::default_field(self, g, owner, field)
  }

  /// The base's struct for the arguments of `field`, which `owner` declares.
  pub fn default_arguments<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Items {
    crate::kinds::arguments::default_arguments(self, g, owner, field)
  }

  /// The base's field for `argument`, of a field that `owner` declares, in the struct of its arguments.
  pub fn default_argument<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    argument: Member<'_>,
  ) -> Option<FieldModel> {
    crate::kinds::object::default_field(self, g, owner, argument)
  }

  /// The base's variant for a value of the enum `owner`.
  pub fn default_enum_value<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    crate::kinds::enumeration::default_enum_value(self, g, owner, value)
  }

  /// The base's variant for a field of the `@oneOf` input object `owner`.
  pub fn default_one_of_field<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Option<VariantModel> {
    crate::kinds::one_of::default_one_of_field(self, g, owner, field)
  }

  /// The base's variant for a member of the union `owner`: named as the member is written, and holding
  /// its type, which is never null.
  pub fn default_union_member<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    let _ = (g, owner);
    crate::kinds::union::default_union_member(self, member)
  }

  /// The base's Rust type at `at`.
  pub fn default_rust_type<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    at: Position<'_>,
  ) -> Option<RustType> {
    crate::types::default_rust_type(self, g, at)
  }

  /// The base's singular for `field`'s element, entry or member: `@rust(item:)`, never inferred.
  pub fn default_singular<G: Generator + ?Sized>(
    &mut self,
    g: &G,
    field: Member<'_>,
  ) -> Option<Ident> {
    let _ = g;
    self.tables.rust_attrs().item(field.id()).cloned()
  }

  /// Reports `smear::codegen::unsupported` at `at`.
  pub(crate) fn unsupported(&mut self, at: Location, message: &'static str) {
    let kind = DiagnosticKind::Unsupported;
    self.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .build(),
    );
  }
}
