//! The model: what the packages declare, resolved, and read through views.
//!
//! The model is stored as `schema::repr` stores a schema: dense tables of `Copy` rows,
//! each child list a run of a sibling pool, one name arena and one text arena, and no allocation
//! per node (`table`). It is written once, through the crate's builder (`build`), and read through
//! views: each a `Copy` pair of the model and an id, answering borrows of the model.

mod application;
mod build;
mod def;
mod member;
mod module;
mod name;
mod order;
mod satisfy;
mod schema;
mod table;
mod ty;
mod value;

use std::{string::String, vec::Vec};

use crate::kernel::interner::ByteRange;
use derive_more::IsVariant;

pub use application::{Application, ApplicationArgument, Resolution};
pub use build::ModelBuilder;
pub(crate) use build::{
  Applied, Bytes, Occurrence, Segments, Shape, Stored, Text, Written, WrittenParam,
};
pub(crate) use def::Rank;
pub use def::{
  Collection, Constant, Contribution, Contributions, Def, DefKind, DirectiveLocation, Extern,
  Externs, IntPrimitive, Origin, Primitive, TypeBound, TypeParam, TypeParams,
};
pub use member::{Member, MemberKind};
pub use module::{Module, ModuleKind};
pub use name::{CanonicalName, Description, Namespace};
pub(crate) use satisfy::{Keys, Steps};
pub use schema::{Builtins, Root, RootOperation, Schema};
pub(crate) use table::Run;
pub use ty::{
  AliasTypeExpr, NamedTy, NamedTypeExpr, Path, PathRoot, Ty, TyKind, TypeExpr, TypeExprKind,
  TypeParamRef,
};
pub use value::{
  BinaryExpr, BinaryOp, ConstantUse, EnumValueRef, Expr, FloatValue, IntValue, Literal,
  LiteralKind, ObjectEntry, UnaryExpr, UnaryOp, Value, ValueKind, VariantValue,
};

use super::{
  id::{
    ApplicationId, DefId, IdRange, ModuleId, PackageId, SourceId, Sym, TyId, TypeExprId, ValueId,
    dense,
  },
  package::{IntegerProvider, Layout, Tier},
  set::ROOT,
  types::unions::UnionFacts,
};
use table::{
  AliasRow, ApplicationRow, BuiltinsRow, ContributionRow, DefRow, ExternRow, FloatRow, IntRow,
  LiteralRow, MemberRow, ModuleRow, PackageRow, SchemaRow, TyRow, TypeExprRow, TypeParamRow,
  ValueRow,
};

/// What the analyzed packages declare, resolved: the descriptor every consumer reads.
///
/// The model owns every spelling it answers with, so a consumer that reads only the model never
/// holds the sources. It has no type parameter and no lifetime: it is the same type whatever text
/// type the packages were supplied in. It is read through `Copy` views, most of them, as
/// [`PackageInfo`] is, a pair of the model and an id.
///
/// The model holds every definition collection admits. What a refusal touches may be absent,
/// unresolved, or kept with the structure it was written with though refused, so a shape in the
/// model is no proof that it was accepted: the diagnostics say what was refused, as far as their
/// ceiling keeps them, and [`Analysis::is_ok`](crate::graphqlx::Analysis::is_ok) whether anything
/// was.
///
/// Two models are equal when every table holds equal rows in the same order and both arenas hold
/// the same spellings: when every id names the same thing in both. That is finer than every
/// accessor answering alike: a model built by another route, with the same content interned in
/// another order, is not equal. It is `PartialEq` and not `Eq` because a float value is compared
/// as an `f64` is. A float the model holds is read from a number literal, a float or an integer
/// where a float is expected, and none reads as a NaN, so a model is equal to itself.
#[derive(Debug, Clone, PartialEq)]
pub struct Model {
  packages: Vec<PackageRow>,
  /// Every package's resolved dependencies, one run per package.
  dependencies: Vec<PackageId>,
  /// The integer providers the packages selected.
  integers: Vec<IntegerProvider>,

  modules: Vec<ModuleRow>,
  /// Every module's child modules, one run per module.
  module_children: Vec<ModuleId>,

  defs: Vec<DefRow>,
  /// Every definition's contributions, then the schema's.
  contributions: Vec<ContributionRow>,
  /// The names each extension's own type parameter list writes, each with where it is written,
  /// one run per extension that writes a list, in the order of the contributions.
  written_params: Vec<(Sym, tokora::diagnostic::Location)>,
  type_params: Vec<TypeParamRow>,
  bounds: Vec<TypeBound>,
  implements: Vec<TypeExprId>,
  union_members: Vec<TypeExprId>,
  /// Every definition's applications, then the schema's.
  listed_applications: Vec<ApplicationId>,
  locations: Vec<DirectiveLocation>,
  externs: Vec<ExternRow>,
  /// Every generic definition's closed instantiations, one run per definition.
  instantiations: Vec<TyId>,
  /// Every second name, sorted by module, then the namespace of the definition it names, then
  /// name.
  aliases: Vec<AliasRow>,
  /// Each definition compile-time metadata reaches that a type outside it reaches too, with where
  /// that reach entered from outside metadata, by definition: where the tier rule labels its
  /// reports within it.
  runtime_entries: Vec<(DefId, tokora::diagnostic::Location)>,

  members: Vec<MemberRow>,
  member_applications: Vec<ApplicationId>,

  type_exprs: Vec<TypeExprRow>,
  type_expr_args: Vec<TypeExprId>,
  tys: Vec<TyRow>,
  ty_args: Vec<TyId>,

  values: Vec<ValueRow>,
  value_items: Vec<ValueId>,
  map_entries: Vec<(ValueId, ValueId)>,
  object_entries: Vec<ObjectEntry>,
  /// Every value of an interface or of a union, indexed by the `payload` of its row.
  variants: Vec<VariantValue>,
  ints: Vec<IntRow>,
  floats: Vec<FloatRow>,
  literals: Vec<LiteralRow>,
  /// Expressions attached to values that were written as more than a literal.
  exprs: Vec<Expr>,
  /// Every integer's magnitude, little-endian, and every byte string's bytes: the byte pool.
  magnitudes: Vec<u8>,

  applications: Vec<ApplicationRow>,
  application_type_args: Vec<TypeExprId>,
  arguments: Vec<ApplicationArgument>,

  schema: SchemaRow,
  builtins: BuiltinsRow,
  /// Every materialised primitive, in definition order.
  primitives: Vec<(Primitive, DefId)>,

  /// Every interned name, concatenated: the name arena.
  names: String,
  /// Each name's range in the name arena, indexed by [`Sym`].
  spans: Vec<ByteRange>,
  /// Every module path and every written path's segments.
  paths: Vec<Sym>,
  /// Every other spelling the model keeps: package names, descriptions, strings, literals and
  /// extern texts. The text arena.
  text: String,
  /// Whether the model holds any type alias definition or alias occurrence.
  has_aliases: bool,
  /// What each union is, found once every occurrence had its type: nothing, for a model finished
  /// before that and for one built by hand.
  unions: UnionFacts,
}

/// Which kind of package a package is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum PackageKind {
  /// `core`, `alloc` or `std`: smear's own, embedded in smear and supplied by no caller.
  BuiltIn,
  /// The package the analysis was asked about.
  Root,
  /// A package supplied beside the root.
  Dependency,
}

impl Model {
  /// A model with no package and nothing in it: where the builder starts.
  fn empty() -> Self {
    Self {
      packages: Vec::new(),
      dependencies: Vec::new(),
      integers: Vec::new(),
      modules: Vec::new(),
      module_children: Vec::new(),
      defs: Vec::new(),
      contributions: Vec::new(),
      written_params: Vec::new(),
      type_params: Vec::new(),
      bounds: Vec::new(),
      implements: Vec::new(),
      union_members: Vec::new(),
      listed_applications: Vec::new(),
      locations: Vec::new(),
      externs: Vec::new(),
      instantiations: Vec::new(),
      aliases: Vec::new(),
      runtime_entries: Vec::new(),
      members: Vec::new(),
      member_applications: Vec::new(),
      type_exprs: Vec::new(),
      type_expr_args: Vec::new(),
      tys: Vec::new(),
      ty_args: Vec::new(),
      values: Vec::new(),
      value_items: Vec::new(),
      map_entries: Vec::new(),
      object_entries: Vec::new(),
      variants: Vec::new(),
      ints: Vec::new(),
      floats: Vec::new(),
      literals: Vec::new(),
      exprs: Vec::new(),
      magnitudes: Vec::new(),
      applications: Vec::new(),
      application_type_args: Vec::new(),
      arguments: Vec::new(),
      schema: SchemaRow::default(),
      builtins: BuiltinsRow::default(),
      primitives: Vec::new(),
      names: String::new(),
      spans: Vec::new(),
      paths: Vec::new(),
      text: String::new(),
      has_aliases: false,
      unions: UnionFacts::default(),
    }
  }

  /// Every package id: `core`, `alloc` and `std`, then the root, then the supplied dependencies by
  /// name.
  #[inline]
  pub fn packages(&self) -> IdRange<PackageId> {
    IdRange::new(0, dense(self.packages.len()))
  }

  /// The package `id` names.
  ///
  /// # Panics
  ///
  /// If `id` is not one of [`packages`](Self::packages): an id belongs to the analysis that
  /// issued it.
  #[inline]
  pub fn package(&self, id: PackageId) -> PackageInfo<'_> {
    assert!(
      (id.get() as usize) < self.packages.len(),
      "package id {} is past the {} packages of this model",
      id.get(),
      self.packages.len()
    );
    PackageInfo { model: self, id }
  }

  /// The root package: the one the analysis was asked about, numbered after the built-ins.
  #[inline]
  pub fn root_package(&self) -> PackageId {
    PackageId::new(dense(ROOT))
  }

  /// Whether the model holds any type alias definition or alias occurrence.
  #[inline]
  pub(crate) const fn has_aliases(&self) -> bool {
    self.has_aliases
  }

  /// What each union of the model is, once the type services found it, after instantiation.
  #[inline]
  pub(crate) const fn unions(&self) -> &UnionFacts {
    &self.unions
  }

  /// How many members, type occurrences, values, applications and types it holds: the tables its
  /// public views answer no whole range of.
  #[cfg(feature = "test-support")]
  pub(crate) fn counts(&self) -> Counts {
    Counts {
      members: dense(self.members.len()),
      type_exprs: dense(self.type_exprs.len()),
      values: dense(self.values.len()),
      applications: dense(self.applications.len()),
      types: dense(self.tys.len()),
      ty_args: dense(self.ty_args.len()),
    }
  }

  /// How many bytes its text arena holds: every spelling it keeps but names and paths.
  #[cfg(feature = "test-support")]
  pub(crate) fn text_len(&self) -> usize {
    self.text.len()
  }

  /// How many integer records the model's integer table holds.
  #[cfg(feature = "test-support")]
  pub(crate) fn int_count(&self) -> usize {
    self.ints.len()
  }

  /// How many bytes the model's integer magnitude pool holds.
  #[cfg(feature = "test-support")]
  pub(crate) fn magnitudes_len(&self) -> usize {
    self.magnitudes.len()
  }
}

/// How many members, type occurrences, values, applications and types a model holds: the lengths of
/// the five tables whose ids the public model answers no whole range of.
///
/// Public only in the test-support door, which `smear`'s integration tests read it through.
#[cfg(feature = "test-support")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Counts {
  /// How many members.
  pub members: u32,
  /// How many type occurrences.
  pub type_exprs: u32,
  /// How many values.
  pub values: u32,
  /// How many directive applications.
  pub applications: u32,
  /// How many types.
  pub types: u32,
  /// How many type arguments its types hold, together: the length of their pool.
  pub ty_args: u32,
}

/// One package of the model.
///
/// `Copy`: it holds the model and an id, and everything it answers is borrowed from the model.
#[derive(Clone, Copy)]
pub struct PackageInfo<'a> {
  model: &'a Model,
  id: PackageId,
}

impl<'a> PackageInfo<'a> {
  /// Its id.
  #[inline]
  pub const fn id(&self) -> PackageId {
    self.id
  }

  /// Its name. A supplied name that is not UTF-8 has each such sequence replaced by U+FFFD, and is
  /// refused.
  #[inline]
  pub fn name(&self) -> &'a str {
    let model: &'a Model = self.model;
    self.row().name.text(&model.text)
  }

  /// Which kind of package it is.
  #[inline]
  pub fn kind(&self) -> PackageKind {
    self.row().kind
  }

  /// Its tier: what its definitions may use.
  #[inline]
  pub fn tier(&self) -> Tier {
    self.row().tier
  }

  /// How its files become modules.
  #[inline]
  pub fn layout(&self) -> Layout {
    self.row().layout
  }

  /// Its sources: its package source, then its files by path.
  #[inline]
  pub fn sources(&self) -> IdRange<SourceId> {
    self.row().sources
  }

  /// The packages it declares and that were found, in id order. A built-in package declares none;
  /// every package reaches `core`, `alloc` and `std` without declaring them.
  #[inline]
  pub fn dependencies(&self) -> &'a [PackageId] {
    let model: &'a Model = self.model;
    self.row().dependencies.of(&model.dependencies)
  }

  /// The integer provider it selected, if any: where the host type of each integer width it writes
  /// beyond `core`'s comes from.
  #[inline]
  pub fn integers(&self) -> Option<&'a IntegerProvider> {
    let model: &'a Model = self.model;
    let index = self.row().integers?;
    model.integers.get(index as usize)
  }

  /// Its root module: `~::` inside it, and `^::name` from a package that reaches it.
  #[inline]
  pub fn root_module(&self) -> ModuleId {
    self.row().root_module
  }

  /// The model's record of this package.
  fn row(&self) -> &'a PackageRow {
    let model: &'a Model = self.model;
    &model.packages[self.id.get() as usize]
  }
}

impl core::fmt::Debug for PackageInfo<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("PackageInfo")
      .field("id", &self.id)
      .field("name", &self.name())
      .field("kind", &self.kind())
      .field("tier", &self.tier())
      .field("layout", &self.layout())
      .field("sources", &self.sources())
      .field("dependencies", &self.dependencies())
      .finish()
  }
}

// What the whole design rests on, checked by the compiler rather than argued: the model and every
// view over it may cross threads. A `Cell`, an `Rc` or a raw pointer in any table would fail this.
const _: () = {
  const fn assert_send_sync<T: Send + Sync>() {}
  let _ = assert_send_sync::<Model>;
  let _ = assert_send_sync::<PackageInfo<'static>>;
  let _ = assert_send_sync::<Module<'static>>;
  let _ = assert_send_sync::<Def<'static>>;
  let _ = assert_send_sync::<Constant<'static>>;
  let _ = assert_send_sync::<Contribution<'static>>;
  let _ = assert_send_sync::<Contributions<'static>>;
  let _ = assert_send_sync::<TypeParam<'static>>;
  let _ = assert_send_sync::<TypeParams<'static>>;
  let _ = assert_send_sync::<Extern<'static>>;
  let _ = assert_send_sync::<Externs<'static>>;
  let _ = assert_send_sync::<Member<'static>>;
  let _ = assert_send_sync::<Description<'static>>;
  let _ = assert_send_sync::<TypeExpr<'static>>;
  let _ = assert_send_sync::<TypeExprKind<'static>>;
  let _ = assert_send_sync::<NamedTypeExpr<'static>>;
  let _ = assert_send_sync::<AliasTypeExpr<'static>>;
  let _ = assert_send_sync::<Ty<'static>>;
  let _ = assert_send_sync::<TyKind<'static>>;
  let _ = assert_send_sync::<NamedTy<'static>>;
  let _ = assert_send_sync::<Path<'static>>;
  let _ = assert_send_sync::<Value<'static>>;
  let _ = assert_send_sync::<ValueKind<'static>>;
  let _ = assert_send_sync::<Expr>;
  let _ = assert_send_sync::<ConstantUse>;
  let _ = assert_send_sync::<UnaryExpr>;
  let _ = assert_send_sync::<BinaryExpr>;
  let _ = assert_send_sync::<UnaryOp>;
  let _ = assert_send_sync::<BinaryOp>;
  let _ = assert_send_sync::<IntValue<'static>>;
  let _ = assert_send_sync::<FloatValue<'static>>;
  let _ = assert_send_sync::<Literal<'static>>;
  let _ = assert_send_sync::<Application<'static>>;
  let _ = assert_send_sync::<Schema<'static>>;
  let _ = assert_send_sync::<Builtins<'static>>;
  let _ = assert_send_sync::<CanonicalName<'static>>;
  let _ = assert_send_sync::<ModelBuilder>;
};
