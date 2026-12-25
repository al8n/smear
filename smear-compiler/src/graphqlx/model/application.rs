//! Directive applications: each `@directive(…)` as written, and the arguments it has.

use derive_more::{IsVariant, TryUnwrap, Unwrap};
use tokora::diagnostic::Location;

use crate::graphqlx::id::{ApplicationId, DefId, MemberId, TyId, TypeExprId, ValueId};

use super::{
  Model,
  table::{ApplicationRow, KIND_NAMED},
  ty::Path,
};

/// What a written name resolved to, or that it did not resolve.
///
/// It is never `Unresolved` in an analysis that [`is_ok`](crate::graphqlx::Analysis::is_ok): it
/// appears only within the extent of an error a phase reported.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Resolution<T> {
  /// It resolved to this.
  Resolved(T),
  /// It did not resolve, and a diagnostic says why.
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Unresolved,
}

/// One argument of a directive application: one the author wrote, or one the author left out
/// whose definition has a default, which a copy of the default fills.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ApplicationArgument {
  pub(super) argument: MemberId,
  pub(super) name: Option<Location>,
  pub(super) value: ValueId,
}

impl ApplicationArgument {
  /// The argument of the directive definition it sets.
  #[inline]
  pub const fn argument(&self) -> MemberId {
    self.argument
  }

  /// Where its name is written, or `None` when its definition's default filled it.
  #[inline]
  pub const fn name_location(&self) -> Option<Location> {
    self.name
  }

  /// Its value.
  #[inline]
  pub const fn value(&self) -> ValueId {
    self.value
  }

  /// Whether the author wrote it, rather than its definition's default filling it.
  #[inline]
  pub const fn written(&self) -> bool {
    self.name.is_some()
  }
}

impl Model {
  /// The application `id` names.
  ///
  /// # Panics
  ///
  /// If `id` is not one of this model's applications: an id belongs to the analysis that issued
  /// it.
  #[inline]
  pub fn application(&self, id: ApplicationId) -> Application<'_> {
    assert!(
      (id.get() as usize) < self.applications.len(),
      "application id {} is past the {} applications of this model",
      id.get(),
      self.applications.len()
    );
    Application { model: self, id }
  }
}

/// One directive application of the model: one `@directive(…)` as written.
///
/// An application whose directive did not resolve stays, with its locations and its path, and
/// with no type argument and no argument.
///
/// `Copy`: it holds the model and an id, and everything it answers is borrowed from the model.
///
/// `@repr` has no accessor of its own: a backend reads its `lang`, `type` and `for` off its
/// applications, as below.
///
/// # Examples
///
/// ```
/// use smear_compiler::graphqlx::{
///   Layout, Limits, Options, Package, Resolution, SourceFile, Tier, ValueKind, analyze,
/// };
///
/// let text = "schema @repr(for: bytes, lang: \"rust\", type: \"bytes::Bytes\") { query: Query } \
///             type Query { x: Int }";
/// let root = Package::new("app", Layout::Flat, Tier::Std)
///   .with_files([SourceFile::new("schema.graphqlx", text)]);
/// let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
/// assert!(analysis.is_ok());
///
/// let model = analysis.model();
/// let repr = model.builtins().repr();
/// let mut read = 0;
/// for &id in model.schema().applications() {
///   let application = model.application(id);
///   if application.directive() != Resolution::Resolved(repr) {
///     continue;
///   }
///   let (mut lang, mut host, mut target) = (None, None, None);
///   for argument in application.arguments() {
///     let name = model.member(argument.argument()).name();
///     match (name, model.value(argument.value()).kind()) {
///       ("lang", ValueKind::String(text)) => lang = Some(text),
///       ("type", ValueKind::String(text)) => host = Some(text),
///       ("for", ValueKind::Type(def)) => target = Some(def),
///       _ => {}
///     }
///   }
///   assert_eq!(lang, Some("rust"));
///   assert_eq!(host, Some("bytes::Bytes"));
///   assert_eq!(target, Some(model.builtins().bytes()));
///   read += 1;
/// }
/// assert_eq!(read, 1);
/// ```
#[derive(Clone, Copy)]
pub struct Application<'a> {
  model: &'a Model,
  id: ApplicationId,
}

impl<'a> Application<'a> {
  /// Its id.
  #[inline]
  pub const fn id(&self) -> ApplicationId {
    self.id
  }

  /// The directive definition it applies.
  #[inline]
  pub fn directive(&self) -> Resolution<DefId> {
    self.row().directive
  }

  /// Its type arguments as written, in order: what a generic directive's parameters take.
  #[inline]
  pub fn type_args(&self) -> &'a [TypeExprId] {
    let model: &'a Model = self.model;
    self.row().type_args.of(&model.application_type_args)
  }

  /// Its type: its directive's instantiation, a named type of the directive whose arguments are
  /// every type argument, those the application writes and then each one the directive's defaults
  /// fill. `None` for an application of a directive that takes no type parameter, of one that did
  /// not resolve, and for one whose count of type arguments was refused or whose type arguments
  /// could not be completed.
  ///
  /// No position has this type: it is what a backend that makes one copy of a generic directive for
  /// each instantiation keys on.
  #[inline]
  pub fn ty(&self) -> Option<TyId> {
    let ty = self.row().ty;
    match self.model.tys.get(ty.get() as usize) {
      Some(row) if row.shape == KIND_NAMED => Some(ty),
      _ => None,
    }
  }

  /// Its complete type arguments, in its directive's order: the arguments of [`ty`](Self::ty), the
  /// written ones first, then those the directive's defaults fill, substituted. Empty when it has
  /// no type.
  ///
  /// Applications of one directive that complete alike answer one type: a walk that reads every
  /// application's arguments keys on [`ty`](Self::ty).
  #[inline]
  pub fn ty_args(&self) -> &'a [TyId] {
    let model: &'a Model = self.model;
    match model.tys.get(self.row().ty.get() as usize) {
      Some(row) if row.shape == KIND_NAMED => row.args.of(&model.ty_args),
      _ => &[],
    }
  }

  /// Where the whole application is written, from its `@` to its last token.
  #[inline]
  pub fn location(&self) -> Location {
    self.row().location
  }

  /// Where its directive's name or path is written.
  #[inline]
  pub fn path_location(&self) -> Location {
    self.row().path.location
  }

  /// Its directive's name or path, as written.
  #[inline]
  pub fn path(&self) -> Path<'a> {
    Path::of(self.model, self.row().path)
  }

  /// Its arguments, in its definition's order: each one the author wrote, an argument written twice
  /// here twice, and each one the author left out whose definition has a default, a copy of the
  /// default filling it. One neither written nor defaulted is absent, and so is a defaulted one
  /// that [`Limits::max_value_steps`](crate::graphqlx::Limits::max_value_steps) or
  /// [`Limits::max_values`](crate::graphqlx::Limits::max_values) could not pay for, or whose
  /// default's copy would hold a copy of itself.
  ///
  /// The argument of a directive that [states a field's default](crate::graphqlx::Def::states_default),
  /// on an output field, quotes its value: it is a [`Literal`](crate::graphqlx::ValueKind::Literal), the
  /// text as written, whatever the argument's type is, and the value itself is the field's
  /// [`default`](crate::graphqlx::Member::default).
  ///
  /// An application of a generic directive with its complete type arguments has each value, a
  /// copy included, coerced against its argument's type under them, and reads "required" there.
  #[inline]
  pub fn arguments(&self) -> &'a [ApplicationArgument] {
    let model: &'a Model = self.model;
    self.row().arguments.of(&model.arguments)
  }

  /// The model's record of this application.
  fn row(&self) -> &'a ApplicationRow {
    let model: &'a Model = self.model;
    &model.applications[self.id.get() as usize]
  }
}

impl core::fmt::Debug for Application<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Application")
      .field("id", &self.id)
      .field("directive", &self.directive())
      .field("location", &self.location())
      .field("arguments", &self.arguments())
      .finish()
  }
}
