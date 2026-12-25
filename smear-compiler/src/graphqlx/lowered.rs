//! The names that a lowerer to GraphQL, and a generator of code, give what has none of its own.

use std::{string::String, vec, vec::Vec};

use super::{
  builtin::{ALIASES, BuiltinAlias, BuiltinName, Target},
  id::TypeExprId,
  model::{Def, Model, Origin, TypeExpr, TypeExprKind},
};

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
