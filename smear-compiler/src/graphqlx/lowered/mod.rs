//! What a GraphQLx schema is in GraphQL: which types it has there, and the names that a lowerer,
//! and a generator of code, give what has none of its own.

use std::{collections::BTreeMap, string::String, vec, vec::Vec};

use smear_lexer::limits::MAX_NESTING_DEPTH;
use tokora::diagnostic::Location;

use super::{
  analysis::Analysis,
  builtin::{ALIASES, BuiltinAlias, BuiltinName, Target},
  diagnostic::Diagnostics,
  id::{DefId, MemberId, PoolRange, TyId, TypeExprId},
  model::{
    Def, Member, Model, NamedTy, Origin, Path, TyKind, TypeExpr, TypeExprKind, TypeParamRef,
  },
};

use closed::RowId;
use names::{Around, Called, Named, Of, Position};
use text::{Mark, Text};
use walk::{FlatMember, MapEntry};

pub use closed::{ClosedArg, ClosedType};

#[cfg(feature = "graphql")]
mod build;
mod closed;
mod names;
mod refuse;
mod reports;
mod shows;
mod text;
mod values;
mod walk;

/// How many rows a [`Lowering`] makes at most, unless it is told.
const MAX_ROWS: u32 = 1 << 20;

/// How many octets of text a [`Lowering`] writes at most, unless it is told: as many as the
/// sources of an analysis may have.
const MAX_TEXT_BYTES: u32 = 1 << 26;

/// Writes a GraphQLx schema as GraphQL: which types, under which names.
///
/// A type is part of the schema when a root reaches it: one of the root operation types, or a type
/// that [`with_type`](Self::with_type) adds. It is reached through the types of fields, of their
/// arguments and of input fields, through `implements` entries and the members of unions, and
/// through what a list, a set, a map and a `NonZero` hold; and an object that has no type parameter
/// is reached through an interface it declares, where a field or another type holds that interface,
/// or [`with_type`](Self::with_type) adds it. A definition that takes type arguments is a type for
/// each set of them that is reached.
///
/// # Names
///
/// A definition with no type argument has its own name, whatever its module is. An instantiation's
/// is put together, as [`instance_name`] does, with GraphQL's names for its scalars:
///
/// | The type | Its name |
/// |---|---|
/// | `Page<User>` | `PageUser` |
/// | `Box<User!>`, where the `!` tells two types apart | `BoxUserNonNull` |
/// | `Page<i32>`, `Page<u64>` | `PageInt`, `PageU64` |
/// | the member `i32` of the union `Found`, in a result | `FoundInt`, an object around it |
/// | the union `Id`, where an input holds it | `IdInput`, unless only an input can hold it |
/// | an entry of `HashMap<string, i32>` | `StringIntEntry`, and in an input `StringIntEntryInput` |
/// | `u64`, `bytes`, which GraphQL has not | `U64`, `Bytes` |
///
/// Two types of one name are refused, as is a made-up name of more than 255 octets.
///
/// # Budgets
///
/// A small schema can have very many types, since a generic definition is copied for each of its
/// instantiations. [`with_max_rows`](Self::with_max_rows) bounds what is made of it. A row is spent
/// for each closed type put together, and for each of its arguments; for each type reached; and for
/// each field, argument, input field, `implements` entry and member of a union that is looked at,
/// in each type that has it, an interface among a union's members counting once for each object,
/// and what lies in a union in a union once for each of the two. Past it the answer is a
/// [`ResourceLimit`](super::DiagnosticKind::ResourceLimit). Instantiations copy the descriptions
/// of their definitions, so the text can be far larger than its source:
/// [`with_max_text_bytes`](Self::with_max_text_bytes) bounds it, with the same answer.
/// [`with_max_nesting_depth`](Self::with_max_nesting_depth) bounds how deeply brackets may nest
/// when a default literal is parsed again, with the same answer.
///
/// # What is refused
///
/// What GraphQL has no words for is an
/// [`UnsupportedInGraphql`](super::DiagnosticKind::UnsupportedInGraphql): a type of more than 15
/// lists and `!`s; an argument or input field left out that is non-null and has no default; a field
/// left out of a type though an interface that the type declares shows it; and a `TypeRef`. So is
/// the default of an argument or an input field where GraphQL would not give a resolver the very
/// value that GraphQLx does: one that sets a field left out, one of a custom scalar that GraphQL
/// cannot spell, and, where the member's type names a type parameter, one that holds a name that is
/// no enum's value, or a value of a union or a map. Two members of a union that an input holds may
/// not have one name there, which [`union_member_key`] gives. The default of an output field or of
/// a definition is no error: GraphQL has none, and nothing is written.
///
/// # What is not written
///
/// Directive definitions (executable ones included), directive applications other than
/// `@deprecated`, `@specifiedBy` and `@oneOf`, and the schema's own directive applications are not
/// written to the lowered text. `@repr` and `@extern` for `"graphql"` are not read yet.
#[derive(Clone)]
pub struct Lowering<F = fn(Member<'_>) -> bool> {
  /// Which members are no part of the schema.
  leaves_out: F,
  /// The types to start from beside the schema's roots.
  types: Vec<TyId>,
  /// The most rows it makes.
  max_rows: u32,
  /// The most octets of text it writes.
  max_text_bytes: u32,
  /// The most simultaneously open brackets admitted when re-parsing a default literal.
  max_nesting_depth: usize,
}

/// Leaves out no member.
fn nothing(_: Member<'_>) -> bool {
  false
}

impl Lowering {
  /// Leaves nothing out, and starts from the schema's roots alone.
  #[inline]
  pub fn new() -> Self {
    Self {
      leaves_out: nothing,
      types: Vec::new(),
      max_rows: MAX_ROWS,
      max_text_bytes: MAX_TEXT_BYTES,
      max_nesting_depth: MAX_NESTING_DEPTH,
    }
  }
}

impl Default for Lowering {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl<F> core::fmt::Debug for Lowering<F> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Lowering")
      .field("types", &self.types)
      .field("max_rows", &self.max_rows)
      .field("max_text_bytes", &self.max_text_bytes)
      .field("max_nesting_depth", &self.max_nesting_depth)
      .finish_non_exhaustive()
  }
}

impl<F: Fn(Member<'_>) -> bool> Lowering<F> {
  /// Leaves out each field, argument and input field that `leaves_out` answers `true` for: it is
  /// not written, and is no road to a type. It replaces the function given before. It is not asked
  /// about an enum's values.
  #[inline]
  #[must_use]
  pub fn without<G: Fn(Member<'_>) -> bool>(self, leaves_out: G) -> Lowering<G> {
    Lowering {
      leaves_out,
      types: self.types,
      max_rows: self.max_rows,
      max_text_bytes: self.max_text_bytes,
      max_nesting_depth: self.max_nesting_depth,
    }
  }

  /// Adds `ty` as a root: a closed type that the program writes, as one of
  /// [`Model::instantiations`] is, which no root reaches. An input object stands on the input side,
  /// as does what only an input can hold, such as a union or a list of one, and any other type on
  /// the output side. So a type that both can hold, an enum or a union of scalars, is added to the
  /// results alone: the input form of such a union is there only where an argument reaches it. An
  /// interface comes with the objects that declare it and have no type parameter.
  ///
  /// [`lower`](Self::lower) panics when `ty` is not of the analysis, as [`Model::ty`] does, and
  /// when it names a type parameter.
  #[inline]
  #[must_use]
  pub fn with_type(mut self, ty: TyId) -> Self {
    self.types.push(ty);
    self
  }

  /// The most rows a lowering makes: see "Budgets". 2^20 by default.
  #[inline]
  #[must_use]
  pub fn with_max_rows(mut self, max: u32) -> Self {
    self.max_rows = max;
    self
  }

  /// The most octets of text a lowering writes: 2^26 by default.
  #[inline]
  #[must_use]
  pub fn with_max_text_bytes(mut self, max: u32) -> Self {
    self.max_text_bytes = max;
    self
  }

  /// The most simultaneously open brackets admitted when re-parsing a default literal (a custom
  /// scalar's, or one whose written type names a type parameter): the parser's own default (24)
  /// unless set, on the same scale as `SyntacticLimits::with_max_nesting_depth`. Raise this to
  /// match when the analysis itself was parsed under a wider nesting ceiling.
  #[inline]
  #[must_use]
  pub fn with_max_nesting_depth(mut self, max: usize) -> Self {
    self.max_nesting_depth = max;
    self
  }

  /// What `analysis` is in GraphQL; else what GraphQL cannot say of it, or which limit was passed.
  /// `Err` with an empty list when the analysis is not ok: it has said why itself.
  ///
  /// The analysis judges each instantiation that the program writes, and those that these lead to
  /// through definitions that do not grow. Any other that is reached is refused, as an
  /// [`UnboundedInstantiation`](super::DiagnosticKind::UnboundedInstantiation). A root that the
  /// schema presumes by its name and that has type parameters, `type Query<T>`, is a
  /// [`GenericArity`](super::DiagnosticKind::GenericArity): nothing writes its type arguments.
  ///
  /// # Panics
  ///
  /// When a type that [`with_type`](Self::with_type) added is not one of the analysis, or names a
  /// type parameter.
  pub fn lower<'a>(&self, analysis: &'a Analysis) -> Result<Lowered<'a>, Diagnostics> {
    let mut lowered = self.build_named(analysis)?;
    let Text { sdl, marks } = text::write(
      &lowered,
      self.max_text_bytes,
      self.max_nesting_depth,
      analysis.ceiling(),
    )?;
    lowered.sdl = sdl;
    lowered.marks = marks;
    Ok(lowered)
  }

  /// Lowers `analysis` and returns what the text writer's searches cost.
  #[cfg(test)]
  fn lower_counted<'a>(
    &self,
    analysis: &'a Analysis,
  ) -> Result<(Lowered<'a>, text::Work), Diagnostics> {
    let mut lowered = self.build_named(analysis)?;
    let (Text { sdl, marks }, work) = text::write_counted(
      &lowered,
      self.max_text_bytes,
      self.max_nesting_depth,
      analysis.ceiling(),
    )?;
    lowered.sdl = sdl;
    lowered.marks = marks;
    Ok((lowered, work))
  }

  /// Walks, checks and names `analysis` before its text is written.
  fn build_named<'a>(&self, analysis: &'a Analysis) -> Result<Lowered<'a>, Diagnostics> {
    if !analysis.is_ok() {
      return Err(Diagnostics::from_iter([]));
    }
    let model = analysis.model();
    let further = self.further(model);
    let (reached, mut reports) = walk::walk(analysis, &self.leaves_out, &further, self.max_rows)?;
    refuse::check(model, &reached, &mut reports);
    reports.finish()?;
    Ok(Lowered {
      model,
      named: names::name(model, reached, analysis.ceiling())?,
      warnings: Diagnostics::from_iter([]),
      sdl: String::new(),
      marks: Vec::new(),
      #[cfg(feature = "graphql")]
      ceiling: analysis.ceiling(),
    })
  }

  /// The added types, each with where the program writes it first: where its definition is, for one
  /// that only a value writes.
  fn further(&self, model: &Model) -> Vec<walk::Further> {
    if self.types.is_empty() {
      return Vec::new();
    }
    let mut written: BTreeMap<TyId, Option<Location>> = BTreeMap::new();
    for &ty in &self.types {
      assert!(
        model.ty(ty).is_closed(),
        "a type to start from names no type parameter"
      );
      written.insert(ty, None);
    }
    for occurrence in model.type_exprs() {
      let occurrence = model.type_expr(occurrence);
      if let Some(at) = written.get_mut(&occurrence.ty()) {
        at.get_or_insert(occurrence.location());
      }
    }
    self
      .types
      .iter()
      .map(|&ty: &TyId| walk::Further {
        ty,
        at: written
          .get(&ty)
          .copied()
          .flatten()
          .unwrap_or_else(|| defined(model, ty)),
      })
      .collect()
  }
}

/// Where the definition of `ty` is, or of what it is a list of.
fn defined(model: &Model, mut ty: TyId) -> Location {
  loop {
    match model.ty(ty).kind() {
      TyKind::List(element) => ty = element,
      TyKind::Named(NamedTy { def, .. }) => return model.def(def).location(),
      TyKind::Param(_) | TyKind::Unresolved => return Location::entire(0),
    }
  }
}

/// A schema in GraphQL: its types, by name, and what each is in GraphQLx.
///
/// # Examples
///
/// ```
/// use smear_compiler::graphqlx::{
///   Layout, Limits, Lowering, Options, Package, SourceFile, Stands, Tier, analyze,
/// };
///
/// let root = Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
///   "schema.graphqlx",
///   "type Page<T> { items: [T!]! } type User { id: ID! } type Query { users: Page<User> n: u64 }",
/// )]);
/// let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
/// let lowered = Lowering::new().lower(&analysis).expect("GraphQL can say all of it");
///
/// let names: Vec<&str> = lowered.types().map(|ty| ty.name()).collect();
/// assert_eq!(names, ["PageUser", "User", "Query", "U64"]);
///
/// let page = lowered.named("PageUser").expect("a field holds it");
/// let Stands::Type(ty) = page.stands_for() else { panic!("a definition with its arguments") };
/// assert_eq!(ty.to_string(), "Page<User>");
/// assert!(page.member("items").is_some());
/// ```
pub struct Lowered<'a> {
  /// The model it was made of.
  model: &'a Model,
  /// The types that its roots reach.
  named: Named<'a>,
  /// What is no error.
  warnings: Diagnostics,
  /// The schema in GraphQL's own language.
  sdl: String,
  /// The places of the words of `sdl`, by their offsets.
  marks: Vec<Mark>,
  /// How many reports a list keeps, as the analysis does.
  #[cfg(feature = "graphql")]
  ceiling: usize,
}

impl Lowered<'_> {
  /// Every type, in the order of the text: those of each definition in the model's order, its
  /// instantiations by their names, and a union's wrappers and its input form behind it; then the
  /// entries of maps, and then the scalars that GraphQL has none of, both by their names. GraphQL's
  /// own scalars are none of them.
  #[inline]
  pub fn types(&self) -> impl ExactSizeIterator<Item = LoweredType<'_>> + '_ {
    (0..self.named.types.len()).map(|at: usize| LoweredType { lowered: self, at })
  }

  /// The type that GraphQL calls `name`; `None` for its own scalars.
  pub fn named(&self, name: &str) -> Option<LoweredType<'_>> {
    let types = &self.named.types;
    let place = self
      .named
      .by_name
      .binary_search_by(|&at: &usize| (*types[at].name).cmp(name))
      .ok()?;
    let at = *self.named.by_name.get(place)?;
    Some(LoweredType { lowered: self, at })
  }

  /// What GraphQL calls `ty` where a result, or an input, holds it: `Int` for `i32`, and the name
  /// of its entry for a map, which is a list of them. A `NonZero` is called as what it holds is.
  /// `None` for a list and a set, which have no name, and for a type that no root reaches there.
  pub fn name_of(&self, ty: ClosedType<'_>, side: Side) -> Option<&str> {
    let mut ty = ty.row_in(&self.named.closed.rows)?;
    if self.named.closed.rows.def(ty) == Some(self.model.builtins().non_zero()) {
      ty = self.named.closed.rows.args(ty).first()?.ty;
    }
    Some(match *self.named.called.get(&Position { ty, side })? {
      Called::Type(at) => &*self.named.types.get(at)?.name,
      Called::Specified(name) => name,
    })
  }

  /// `ty`, a type the program writes, as this lowering has it: `None` when it was not met, neither
  /// by itself nor as an argument, and when it names a type parameter.
  ///
  /// # Panics
  ///
  /// When `ty` is not of the analysis, as [`Model::ty`] does.
  pub fn closed(&self, ty: TyId) -> Option<ClosedType<'_>> {
    let row = self.named.closed.find(self.model, ty)?;
    Some(self.closed_type(row))
  }

  /// The schema in GraphQL's own language, in the form that `printSchema` of graphql-js gives
  /// one.
  ///
  /// An `Ok` from [`Lowering::lower`] does not guarantee that GraphQL accepts the resulting text:
  /// for example, a type whose fields were all left out has no fields block, and GraphQL's own
  /// rules on interface covariance and schema capacity are checked when `Lowered::schema` (behind
  /// the `graphql` feature) builds a schema from it.
  #[inline]
  pub fn sdl(&self) -> &str {
    &self.sdl
  }

  /// Where in GraphQLx the text at `offset` of [`sdl`](Self::sdl) comes from: what the last word
  /// that begins at or before it comes from, a type's or member's name, a type or a default. `None`
  /// before the first of them.
  pub fn location(&self, offset: usize) -> Option<Location> {
    let after = self
      .marks
      .partition_point(|mark: &Mark| mark.offset <= offset);
    Some(self.marks.get(after.checked_sub(1)?)?.at)
  }

  /// What is no error.
  #[inline]
  pub const fn warnings(&self) -> &Diagnostics {
    &self.warnings
  }

  /// The place among the types of the one that stands for `member` in a union of a result.
  fn member_place(&self, member: &FlatMember) -> Option<usize> {
    let around = Around {
      union: member.union,
      member: member.at,
    };
    match self.named.wrappers.get(&around) {
      Some(&at) => Some(at),
      None => match self.named.called.get(&Position {
        ty: member.ty,
        side: Side::Output,
      })? {
        Called::Type(at) => Some(*at),
        Called::Specified(_) => None,
      },
    }
  }

  /// What the field that stands for `member` is called in the input form of a union.
  fn member_field(&self, member: &FlatMember) -> Option<&str> {
    let around = Around {
      union: member.union,
      member: member.at,
    };
    self.named.keys.get(&around).map(String::as_str)
  }

  /// Whether the union `row` has one form, that of an input: no result holds it.
  fn is_input_union(&self, row: RowId) -> bool {
    !self.named.called.contains_key(&Position {
      ty: row,
      side: Side::Output,
    })
  }

  /// The type of `row`.
  fn closed_type(&self, row: RowId) -> ClosedType<'_> {
    ClosedType::new(self.model, &self.named.closed.rows, row)
  }
}

impl core::fmt::Debug for Lowered<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Lowered")
      .field("types", &self.named.types.len())
      .field("warnings", &self.warnings)
      .finish_non_exhaustive()
  }
}

/// One type of the lowered schema.
///
/// `Copy`: it borrows the [`Lowered`].
#[derive(Clone, Copy)]
pub struct LoweredType<'l> {
  /// The schema.
  lowered: &'l Lowered<'l>,
  /// Its place among the types.
  at: usize,
}

impl<'l> LoweredType<'l> {
  /// What GraphQL calls it.
  #[inline]
  pub fn name(&self) -> &'l str {
    &self.row().name
  }

  /// Where it comes from: the definition's name for a definition with no argument, the member for a
  /// wrapper, and else the occurrence that reached it first.
  #[inline]
  pub fn location(&self) -> Location {
    self.row().at
  }

  /// What it is in GraphQLx.
  pub fn stands_for(&self) -> Stands<'l> {
    let lowered = self.lowered;
    match self.row().of {
      Of::Type(row) => Stands::Type(lowered.closed_type(row)),
      Of::Input(row) => Stands::Input(lowered.closed_type(row)),
      Of::Wrapper {
        union,
        member,
        value,
      } => Stands::Wrapper(Wrapper {
        union: lowered.closed_type(union),
        member,
        value: lowered.closed_type(value),
      }),
      Of::Entry(MapEntry { key, value, side }) => Stands::Entry(Entry {
        key: lowered.closed_type(key),
        value: ClosedArg::new(lowered.closed_type(value.ty), value.non_null),
        side,
      }),
      Of::Scalar(def) => Stands::Scalar(def),
    }
  }

  /// The field, input field or enum value of this name: `items` of `PageUser` is `Page`'s own.
  /// `None` for a member that was left out, and for a type that the lowering made up.
  pub fn member(&self, name: &str) -> Option<MemberId> {
    let Of::Type(row) = self.row().of else {
      return None;
    };
    let model = self.lowered.model;
    let def = model.def(self.lowered.named.closed.rows.def(row)?);
    def
      .fields()
      .into_iter()
      .chain(def.input_fields())
      .chain(def.enum_values())
      .find(|member: &MemberId| model.member(*member).name() == name)
      .filter(|member: &MemberId| self.lowered.named.left_out.get(member) != Some(&true))
  }

  /// The members of a union as a result has them, in order: its objects, among them each one of the
  /// schema that declares an interface which is a member, and the wrapper of each other member.
  /// Empty for every other type, the input form of a union among them.
  pub fn union_members(&self) -> impl Iterator<Item = LoweredType<'l>> + use<'l> {
    let lowered = self.lowered;
    let members: &'l [FlatMember] = match self.row().of {
      Of::Type(union) if !lowered.is_input_union(union) => lowered
        .named
        .members
        .get(&union)
        .map_or(&[], |members: &Vec<FlatMember>| members.as_slice()),
      _ => &[],
    };
    members.iter().filter_map(move |member: &FlatMember| {
      let at = lowered.member_place(member)?;
      Some(LoweredType { lowered, at })
    })
  }

  /// The fields of a union's input form, in order: which member each stands for. Empty for every
  /// other type.
  pub fn choices(&self) -> impl Iterator<Item = Choice<'l>> + use<'l> {
    let lowered = self.lowered;
    let members: &'l [FlatMember] = match self.row().of {
      Of::Input(union) => Some(union),
      Of::Type(union) if lowered.is_input_union(union) => Some(union),
      _ => None,
    }
    .and_then(|union: RowId| lowered.named.members.get(&union))
    .map_or(&[], |members: &Vec<FlatMember>| members.as_slice());
    members.iter().filter_map(move |member: &'l FlatMember| {
      Some(Choice {
        lowered,
        member,
        key: lowered.member_field(member)?,
      })
    })
  }

  /// The record of it.
  fn row(&self) -> &'l names::Type<'l> {
    &self.lowered.named.types[self.at]
  }
}

impl core::fmt::Debug for LoweredType<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("LoweredType")
      .field("name", &self.name())
      .field("stands_for", &self.stands_for())
      .finish()
  }
}

/// What a type of the lowered schema is in GraphQLx.
#[derive(Clone, Copy, Debug)]
#[non_exhaustive]
pub enum Stands<'l> {
  /// A definition, with its arguments. A union's output form is one, and so is the only form of a
  /// union that no result can hold.
  Type(ClosedType<'l>),
  /// The input form of a union that a result could hold too: `IdInput` for `Id`.
  Input(ClosedType<'l>),
  /// The object around a member of a union that is no object: `FoundInt`.
  Wrapper(Wrapper<'l>),
  /// An entry of a map.
  Entry(Entry<'l>),
  /// A scalar that GraphQL has none of: `U64` for `u64`, `Bytes` for `bytes`.
  Scalar(DefId),
}

/// The object that holds, in a result, a member of a union that is no object:
/// [`Stands::Wrapper`]'s payload.
#[derive(Clone, Copy, Debug)]
pub struct Wrapper<'l> {
  /// The union.
  union: ClosedType<'l>,
  /// The member.
  member: TypeExprId,
  /// The member's type.
  value: ClosedType<'l>,
}

impl<'l> Wrapper<'l> {
  /// The union that writes the member, which may be a member of the one that is used.
  #[inline]
  pub const fn union(&self) -> ClosedType<'l> {
    self.union
  }

  /// The member, one of the union's [`union_members`](Def::union_members).
  #[inline]
  pub const fn member(&self) -> TypeExprId {
    self.member
  }

  /// What the wrapper holds.
  #[inline]
  pub const fn value(&self) -> ClosedType<'l> {
    self.value
  }
}

/// A field of the `@oneOf` input object that a union is in an input.
#[derive(Clone, Copy)]
pub struct Choice<'l> {
  /// The schema.
  lowered: &'l Lowered<'l>,
  /// The member.
  member: &'l FlatMember,
  /// What the field is called.
  key: &'l str,
}

impl<'l> Choice<'l> {
  /// The field: `byName`.
  #[inline]
  pub const fn key(&self) -> &'l str {
    self.key
  }

  /// The member's type.
  pub fn ty(&self) -> ClosedType<'l> {
    self.lowered.closed_type(self.member.ty)
  }

  /// The places to go through among [`Def::union_members`], of the union and then of each union
  /// that is a member: `[1, 0]` is the first member of the union that is the second.
  pub fn way(&self) -> &'l [u32] {
    let PoolRange { start, end } = self.member.way;
    &self.lowered.named.ways[start as usize..end as usize]
  }
}

impl core::fmt::Debug for Choice<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Choice")
      .field("key", &self.key)
      .field("ty", &self.ty())
      .field("way", &self.way())
      .finish()
  }
}

/// An entry of a map, one for every map of its key and its value: [`Stands::Entry`]'s payload.
#[derive(Clone, Copy, Debug)]
pub struct Entry<'l> {
  /// The key.
  key: ClosedType<'l>,
  /// The value.
  value: ClosedArg<'l>,
  /// The side.
  side: Side,
}

impl<'l> Entry<'l> {
  /// The key, which is never null.
  #[inline]
  pub const fn key(&self) -> ClosedType<'l> {
    self.key
  }

  /// The value.
  #[inline]
  pub const fn value(&self) -> ClosedArg<'l> {
    self.value
  }

  /// Whether it is an entry of a result or of an input.
  #[inline]
  pub const fn side(&self) -> Side {
    self.side
  }
}

/// Which way a value goes.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Side {
  /// Out of the server: what a field answers.
  Output,
  /// Into it: an argument, and what an input object holds.
  Input,
}

/// The name of the field that stands for `member`, one of a union's
/// [`union_members`](crate::graphqlx::Def::union_members), in the `@oneOf` input object that an
/// input union is in GraphQL: `{ byName: { … } }` is a value of `ByName`. `None` for a member that
/// names a type parameter, whose name is each instantiation's own, one that did not resolve, and one
/// whose name would be no GraphQL Name, `_1` among them.
///
/// It is the member's name in lowerCamelCase, as the schema writes the member: the last segment of
/// its path, an alias of a `use` or a type alias as it is, whatever a generator calls the type. Then
/// come the names of its type arguments, in order, and `List` after a list's element.
///
/// The five scalars that GraphQL names are read by their type, as [`written_scalar`] does: `i32`
/// and `Int` are one key, and an alias or an `as` name is its own.
///
/// A name is read as words. One ends at a `_`, before an upper case letter that follows a lower case
/// one, and before the last of a run of upper case letters that a lower case one follows; a digit
/// ends none, and is of the case before it. The first word is in lower case, and each other one is
/// in lower case but for its first letter:
///
/// | The member | Its key |
/// |---|---|
/// | `Int` | `int` |
/// | `i32` | `int` |
/// | `u64` | `u64` |
/// | `ID` | `id` |
/// | `ByName` | `byName` |
/// | `by_name` | `byName` |
/// | `URLFilter` | `urlFilter` |
/// | `UserID` | `userId` |
/// | `[Int!]` | `intList` |
/// | `[[Point]]` | `pointListList` |
/// | `Page<User>` | `pageUser` |
pub fn union_member_key(model: &Model, member: TypeExprId) -> Option<String> {
  member_key(model, member, |_: TypeParamRef| None, usize::MAX).ok()
}

/// Why a union's member has no key.
#[derive(Debug, Clone, Copy)]
enum NoKey {
  /// It would be no GraphQL Name, or names what has no name.
  NoName,
  /// It would be too long.
  TooLong,
}

/// [`union_member_key`] of `member`, with what `argument` answers in place of each type parameter,
/// when it has `most` octets at most. A name in it that is longer is not read.
fn member_key<'n>(
  model: &'n Model,
  member: TypeExprId,
  argument: impl Fn(TypeParamRef) -> Option<&'n str>,
  most: usize,
) -> Result<String, NoKey> {
  let mut key = String::new();
  // `None` stands after a list's element.
  let mut pending: Vec<Option<TypeExprId>> = vec![Some(member)];
  while let Some(next) = pending.pop() {
    let name = match next {
      None => "List",
      Some(part) => {
        let part = model.type_expr(part);
        match part.kind() {
          TypeExprKind::List(element) => {
            pending.extend([None, Some(element)]);
            continue;
          }
          TypeExprKind::Named(_) | TypeExprKind::Alias(_) => {
            let name = part
              .path()
              .and_then(|path: Path<'n>| path.segments().last().copied())
              .ok_or(NoKey::NoName)?;
            pending.extend(part.written_args().iter().rev().copied().map(Some));
            written_scalar(model, part).unwrap_or_else(|| model.name(name))
          }
          TypeExprKind::Param(param) => argument(param).ok_or(NoKey::NoName)?,
          TypeExprKind::Unresolved => return Err(NoKey::NoName),
        }
      }
    };
    if name.len() > most {
      return Err(NoKey::TooLong);
    }
    push_words(&mut key, name);
    if key.len() > most {
      return Err(NoKey::TooLong);
    }
  }
  if key.starts_with(|first: char| first.is_ascii_alphabetic()) {
    Ok(key)
  } else {
    Err(NoKey::NoName)
  }
}

/// GraphQL's own name of `def`, when it is one of the five scalars that GraphQL names: `Int` for
/// `i32`, however the schema writes it. `None` for every other definition, a module's own
/// `scalar Int` among them.
pub fn graphql_scalar(def: Def<'_>) -> Option<&'static str> {
  ALIASES.iter().find_map(|alias: &BuiltinAlias| {
    let is = match alias.target {
      Target::Primitive(primitive) => def.intrinsic() == Some(primitive),
      // A built-in that the root package replaces is still the built-in.
      Target::Named(BuiltinName { name, .. }) => {
        def.origin() == Origin::BuiltIn && def.name() == name
      }
    };
    is.then_some(alias.name)
  })
}

/// [`graphql_scalar`] of the definition that `part` names, when `part` writes it by one of its own
/// two names. `None` where a type alias or a name that an import gave stands instead: the user
/// chose that name.
pub fn written_scalar(model: &Model, part: TypeExpr<'_>) -> Option<&'static str> {
  let TypeExprKind::Named(named) = part.kind() else {
    return None;
  };
  let def = model.def(named.def());
  let scalar = graphql_scalar(def)?;
  let written = model.name(part.path()?.segments().last().copied()?);
  (written == scalar || written == def.name()).then_some(scalar)
}

/// A type argument, or a list's element, as a part of a name that [`instance_name`] and
/// [`list_name`] put together.
#[derive(Clone, Copy, Debug)]
pub struct NamePart<'a> {
  name: &'a str,
  non_null: bool,
}

impl<'a> NamePart<'a> {
  /// A part called `name`, nullable.
  pub const fn new(name: &'a str) -> Self {
    Self {
      name,
      non_null: false,
    }
  }

  /// Whether its `!` is told in the name.
  pub const fn with_non_null(self, non_null: bool) -> Self {
    Self { non_null, ..self }
  }

  /// How many octets it adds to a name.
  const fn len(self) -> usize {
    let told = if self.non_null { "NonNull".len() } else { 0 };
    self.name.len().saturating_add(told)
  }

  /// Appends the part to `out`.
  fn push_to(self, out: &mut String) {
    out.push_str(self.name);
    if self.non_null {
      out.push_str("NonNull");
    }
  }
}

/// The name of an instantiation: the definition's, then each argument's in order, each with
/// `NonNull` behind it where its `!` is told. `PageUser` for `Page<User>`.
///
/// It makes one level: a part that is an instantiation or a list itself has its name already.
///
/// # Examples
///
/// ```
/// use smear_compiler::graphqlx::{NamePart, instance_name, list_name};
///
/// let users = list_name(NamePart::new("User").with_non_null(true));
/// assert_eq!(users, "UserNonNullList");
/// assert_eq!(instance_name("Page", [NamePart::new(&users)]), "PageUserNonNullList");
/// ```
pub fn instance_name<'a, I>(definition: &str, args: I) -> String
where
  I: IntoIterator<Item = NamePart<'a>>,
{
  let mut name = String::from(definition);
  for arg in args {
    arg.push_to(&mut name);
  }
  name
}

/// The name of a list of `element`: `UserList`, `UserNonNullList`.
pub fn list_name(element: NamePart<'_>) -> String {
  let mut name = String::new();
  element.push_to(&mut name);
  name.push_str("List");
  name
}

/// Appends the words of `name` to `key`, as [`union_member_key`] reads and writes them.
fn push_words(key: &mut String, name: &str) {
  let mut letters = name.chars().peekable();
  let (mut starts, mut upper) = (true, false);
  while let Some(letter) = letters.next() {
    if letter == '_' {
      (starts, upper) = (true, false);
      continue;
    }
    if letter.is_ascii_uppercase() {
      starts |= !upper || letters.peek().is_some_and(char::is_ascii_lowercase);
      upper = true;
    } else if letter.is_ascii_lowercase() {
      upper = false;
    }
    if starts && !key.is_empty() {
      key.push(letter.to_ascii_uppercase());
    } else {
      key.push(letter.to_ascii_lowercase());
    }
    starts = false;
  }
}

#[cfg(test)]
mod tests;
