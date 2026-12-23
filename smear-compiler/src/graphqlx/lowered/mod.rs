//! What a GraphQLx schema is in GraphQL: which types it has there, and the names that a lowerer,
//! and a generator of code, give what has none of its own.

use std::{collections::BTreeMap, string::String, vec, vec::Vec};

use tokora::diagnostic::Location;

use super::{
  analysis::Analysis,
  builtin::{ALIASES, BuiltinAlias, BuiltinName, Target},
  diagnostic::Diagnostics,
  id::{TyId, TypeExprId},
  model::{Def, Member, Model, NamedTy, Origin, TyKind, TypeExpr, TypeExprKind},
};

pub use closed::{ClosedArg, ClosedType};

mod closed;
mod shows;
mod walk;

/// How many rows a [`Lowering`] makes at most, unless it is told.
const MAX_ROWS: u32 = 1 << 20;

/// Writes a GraphQLx schema as GraphQL: which types, under which names.
///
/// A type is part of the schema when a root reaches it: one of the root operation types, or a type
/// that [`with_type`](Self::with_type) adds. It is reached through the types of fields, of their
/// arguments and of input fields, through `implements` entries and the members of unions, and
/// through what a list, a set, a map and a `NonZero` hold; and an object that has no type parameter
/// is reached through an interface it declares, where a field, an argument or another type holds
/// that interface. A definition that takes type arguments is a type for each set of them that is
/// reached.
///
/// # Budgets
///
/// A small schema can have very many types, since a generic definition is copied for each of its
/// instantiations. [`with_max_rows`](Self::with_max_rows) bounds what is made of it. A row is spent
/// for each closed type put together, and for each of its arguments; for each type reached; and for
/// each field, argument, input field, `implements` entry and member of a union that is looked at,
/// in each type that has it. Past it the answer is a
/// [`ResourceLimit`](super::DiagnosticKind::ResourceLimit).
#[derive(Clone)]
pub struct Lowering<F = fn(Member<'_>) -> bool> {
  /// Which members are no part of the schema.
  leaves_out: F,
  /// The types to start from beside the schema's roots.
  types: Vec<TyId>,
  /// The most rows it makes.
  max_rows: u32,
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
    }
  }

  /// Adds `ty` as a root: a closed type that the program writes, as one of
  /// [`Model::instantiations`] is, which no root reaches. An input object stands on the input side,
  /// as does a union that only an input can hold, and any other type on the output side.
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

  /// What `analysis` is in GraphQL; else what GraphQL cannot say of it, or which limit was passed.
  /// `Err` with an empty list when the analysis is not ok: it has said why itself.
  ///
  /// The analysis judges each instantiation that the program writes, and those that these lead to
  /// through definitions that do not grow. Any other that is reached is refused, as an
  /// [`UnboundedInstantiation`](super::DiagnosticKind::UnboundedInstantiation).
  ///
  /// # Panics
  ///
  /// When a type that [`with_type`](Self::with_type) added is not one of the analysis, or names a
  /// type parameter.
  pub fn lower<'a>(&self, analysis: &'a Analysis) -> Result<Lowered<'a>, Diagnostics> {
    if !analysis.is_ok() {
      return Err(Diagnostics::from_iter([]));
    }
    let model = analysis.model();
    let further = self.further(model);
    let reached = walk::walk(analysis, &self.leaves_out, &further, self.max_rows)?;
    Ok(Lowered {
      model,
      reached,
      warnings: Diagnostics::from_iter([]),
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
pub struct Lowered<'a> {
  /// The model it was made of.
  model: &'a Model,
  /// What its roots reach.
  reached: walk::Reached,
  /// What is no error.
  warnings: Diagnostics,
}

impl Lowered<'_> {
  /// What is no error.
  #[inline]
  pub const fn warnings(&self) -> &Diagnostics {
    &self.warnings
  }
}

impl core::fmt::Debug for Lowered<'_> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_struct("Lowered")
      .field("reached", &self.reached.nodes.len())
      .field("warnings", &self.warnings)
      .finish_non_exhaustive()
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
  let mut key = String::new();
  // `None` stands after a list's element.
  let mut pending: Vec<Option<TypeExprId>> = vec![Some(member)];
  while let Some(next) = pending.pop() {
    let Some(part) = next else {
      push_words(&mut key, "List");
      continue;
    };
    let part = model.type_expr(part);
    match part.kind() {
      TypeExprKind::List(element) => pending.extend([None, Some(element)]),
      TypeExprKind::Named(_) | TypeExprKind::Alias(_) => {
        let name = part.path()?.segments().last().copied()?;
        let scalar = written_scalar(model, part);
        push_words(&mut key, scalar.unwrap_or_else(|| model.name(name)));
        pending.extend(part.written_args().iter().rev().copied().map(Some));
      }
      TypeExprKind::Param(_) | TypeExprKind::Unresolved => return None,
    }
  }
  key
    .starts_with(|first: char| first.is_ascii_alphabetic())
    .then_some(key)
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
pub fn instance_name<'a>(definition: &str, args: impl IntoIterator<Item = NamePart<'a>>) -> String {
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
