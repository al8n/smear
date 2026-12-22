//! A route: the Rust type a schema names in a string, `@repr`'s at a position or on the schema, and
//! `@extern`'s on a scalar; or the one a run's plan holds a definition as. Its tokens and what they
//! mean are read once, together, where the string is written, and everything that asks about the type
//! asks the [`Route`].
//!
//! Every string crosses [`crate::fragment::parse`], under its limit and its check for a bare
//! keyword of Rust 2024.
//!
//! # What a name means
//!
//! A string is written where rustc resolves names by the scope around them: a type parameter of the
//! position's owner, or an item of the output's module, may be called `u8` or `String`. So each
//! path of the string is read by one rule:
//!
//! 1. A path with no leading `::` whose first segment names a type parameter of the position's
//!    owner is that parameter. The route is then open, and stays as written.
//! 2. A path the base knows, a primitive or a standard type in any of its spellings, is written
//!    absolutely, as the tree's tier spells it, so that no item of the output captures it.
//! 3. Any other path stays as written, for rustc to judge.

use smear_compiler::graphqlx::{DefId, Diagnostic};
use syn::{
  ExprPath, Ident, Path, PathSegment, Type, TypePath,
  ext::IdentExt,
  visit_mut::{self, VisitMut},
};
use tokora::diagnostic::Location;

use crate::{
  DiagnosticKind, TypeInfo,
  facts::{self, Facts, Known, TypeKey},
  fragment::{self, Refused},
  rust_type::{FloatWidth, MapKind, SetKind},
  tree::{Heap, Tree},
};

/// What a schema's Rust type string names, read once, where it is written.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Route {
  target: Target,
  /// It names a type parameter of its position's owner: the type is the parameter's, and has no
  /// concrete key.
  open: bool,
  /// The first name the base knows that the tree's tier has no path for.
  missing: Option<Heap>,
  /// A whole type's canonical key; `None` for a bare path and for an open type.
  key: Option<TypeKey>,
  /// The outer path's canonical key, with its count of type arguments; `None` when the type is no
  /// path, has no type argument, or is a type parameter's.
  path_key: Option<TypeKey>,
  /// What the plan knows of a type beside its definition, which no key names at every position.
  own: Option<TypeInfo>,
}

/// The Rust type of a [`Route`], as the output writes it.
#[derive(Clone, Debug, PartialEq, Eq)]
#[allow(
  clippy::large_enum_variant,
  reason = "a route is built once for each string and shared behind an `Rc`"
)]
pub(crate) enum Target {
  /// A whole type: a position's, or a definition's with no type parameter.
  Type(Type),
  /// A bare path, for a definition with type parameters.
  Path(Path),
  /// An item of the definition's own module, which each module spells by a path of its own.
  Beside {
    def: DefId,
    name: Ident,
    /// Whether the definition has type parameters, whose arguments the item takes.
    generic: bool,
  },
}

impl Route {
  /// Reads `text`, reporting what refuses it at `at`: `invalid-rust-type`, for a string that does
  /// not parse or whose outer path is `Option`.
  ///
  /// `arity` is the count of the routed definition's type parameters, `None` for a whole type.
  /// `scope` holds the Rust names of the type parameters of the position's owner, without `r#`. It
  /// is empty for a string that stands at no position.
  pub(crate) fn read(
    text: &str,
    at: Location,
    arity: Option<usize>,
    scope: &[String],
    tree: &Tree,
  ) -> Result<Self, Box<Diagnostic>> {
    let mut speller = Speller::new(scope, tree);
    let Some(arity) = arity else {
      let mut ty = fragment::parse::<Type>(text)
        .map_err(|refused| invalid(at, refused_message(refused, text, "a Rust type")))?;
      let parameter = outer_path(&ty).is_some_and(|path| speller.in_scope(path));
      if !parameter && facts::is_option_type(&ty) {
        return Err(invalid(
          at,
          format!(
            "a Rust type string may not have `Option` as its outer path (`{}`): nullness belongs \
             to the schema",
            excerpt(text)
          ),
        ));
      }
      speller.visit_type_mut(&mut ty);
      let Speller { open, missing, .. } = speller;
      return Ok(Self {
        open,
        missing,
        key: (!open).then(|| facts::canonical(&ty)),
        path_key: if parameter {
          None
        } else {
          facts::outer_canonical_path(&ty)
        },
        target: Target::Type(ty),
        own: None,
      });
    };

    let mut path = fragment::parse::<Path>(text)
      .map_err(|refused| invalid(at, refused_message(refused, text, "a bare Rust path")))?;
    if !path.segments.iter().all(|seg| seg.arguments.is_none()) {
      return Err(invalid(
        at,
        format!(
          "a generic definition's Rust type must be a bare path without type arguments: `{}`",
          excerpt(text)
        ),
      ));
    }
    let parameter = speller.in_scope(&path);
    if !parameter && facts::is_option_path(&path) {
      return Err(invalid(
        at,
        format!(
          "a Rust type string may not name `Option` as its outer path (`{}`): nullness belongs to \
           the schema",
          excerpt(text)
        ),
      ));
    }
    speller.open |= parameter;
    speller.spell(&mut path);
    let Speller { open, missing, .. } = speller;
    Ok(Self {
      open,
      missing,
      key: None,
      path_key: (!open).then(|| facts::canonical_path(&path, arity)),
      target: Target::Path(path),
      own: None,
    })
  }

  /// The item `name` in the module of `def`, with what is known of it.
  pub(crate) fn beside(def: DefId, name: Ident, generic: bool, own: Option<TypeInfo>) -> Self {
    Self {
      target: Target::Beside { def, name, generic },
      open: false,
      missing: None,
      key: None,
      path_key: None,
      own,
    }
  }

  /// A hook's own type, as the hook wrote it.
  pub(crate) fn opaque(ty: &Type) -> Self {
    Self {
      target: Target::Type(ty.clone()),
      open: false,
      missing: None,
      key: Some(facts::canonical(ty)),
      path_key: facts::outer_canonical_path(ty),
      own: None,
    }
  }

  /// The type, or the bare path a definition's type arguments are written after.
  #[inline]
  pub(crate) const fn target(&self) -> &Target {
    &self.target
  }

  /// Whether a generic definition's type arguments are written after the route.
  pub(crate) const fn takes_args(&self) -> bool {
    matches!(
      self.target,
      Target::Path(_) | Target::Beside { generic: true, .. }
    )
  }

  /// The key that what is known of the type is recorded under.
  pub(crate) fn fact_key(&self) -> Option<&TypeKey> {
    self.key.as_ref().or(self.path_key.as_ref())
  }

  /// Whether both name one type, at every position.
  pub(crate) fn same_type(&self, other: &Self) -> bool {
    match self.fact_key() {
      Some(key) => other.fact_key() == Some(key),
      None => self.target == other.target,
    }
  }

  /// The bare path, when the route is a generic definition's.
  pub(crate) const fn path(&self) -> Option<&Path> {
    match &self.target {
      Target::Path(path) => Some(path),
      Target::Type(_) | Target::Beside { .. } => None,
    }
  }

  /// The outer path's canonical key, with its count of type arguments.
  #[inline]
  pub(crate) const fn path_key(&self) -> Option<&TypeKey> {
    self.path_key.as_ref()
  }

  /// Whether the type names a type parameter of its position's owner.
  #[inline]
  pub(crate) const fn is_open(&self) -> bool {
    self.open
  }

  /// The first name the base knows that the tree's tier has no path for: a position that uses the
  /// route is unsupported.
  #[inline]
  pub(crate) const fn missing(&self) -> Option<Heap> {
    self.missing
  }

  /// What is known of the type: what the plan says of one beside its definition, and otherwise what is
  /// recorded, by its whole key, and otherwise by its outer path's.
  pub(crate) fn info<'f>(&'f self, facts: &'f Facts) -> Option<&'f TypeInfo> {
    let by = |key: &Option<TypeKey>| key.as_ref().and_then(|key| facts.get(key));
    self
      .own
      .as_ref()
      .or_else(|| by(&self.key))
      .or_else(|| by(&self.path_key))
  }

  /// What is known of `ty`, the type a position writes with its arguments after this route: what
  /// the plan says of one beside its definition, then what is recorded of `ty` whole, then what
  /// [`info`](Self::info) answers, so that one Rust type has one record at every position.
  pub(crate) fn info_of<'f>(&'f self, ty: &Type, facts: &'f Facts) -> Option<&'f TypeInfo> {
    self
      .own
      .as_ref()
      .or_else(|| facts.get_type(ty))
      .or_else(|| self.info(facts))
  }

  /// The fixed-width primitive the type is, if it is one.
  pub(crate) fn primitive(&self) -> Option<RoutedPrim> {
    self.key.as_ref().and_then(routed_primitive)
  }

  /// The standard map a generic definition is routed to, if it is one.
  pub(crate) fn map_kind(&self) -> Option<MapKind> {
    self.path()?;
    self.path_key.as_ref().and_then(facts::std_map_kind)
  }

  /// The standard set a generic definition is routed to, if it is one.
  pub(crate) fn set_kind(&self) -> Option<SetKind> {
    self.path()?;
    self.path_key.as_ref().and_then(facts::std_set_kind)
  }

  /// Whether a bare path holds its arguments inline, as far as the base knows: false for `Vec`,
  /// `Box`, the four std collections and a recorded collection, true for any other.
  pub(crate) fn holds_args(&self, facts: &Facts) -> bool {
    self.takes_args()
      && self
        .path_key
        .as_ref()
        .is_none_or(|key| !facts::is_heap_or_collection_key(key, facts))
  }
}

/// A Rust fragment with each path the base knows written absolutely.
pub(crate) struct Spelled<T> {
  /// The fragment.
  pub(crate) what: T,
  /// It names one of the scope it was read in.
  pub(crate) open: bool,
  /// The first name the base knows that the tree's tier has no path for.
  pub(crate) missing: Option<Heap>,
}

/// `ty`, a type a string names beside a route's, read by the module's rule.
pub(crate) fn spell_type(mut ty: Type, scope: &[String], tree: &Tree) -> Spelled<Type> {
  let mut speller = Speller::new(scope, tree);
  speller.visit_type_mut(&mut ty);
  speller.spelled(ty)
}

/// `path`, an expression's path a string names, read by the module's rule. It is judged by its
/// prefix: in `String::as_str` the type is `String`, and `as_str` a name of it. A path of one
/// segment, and one whose prefix the base does not know, stays as written.
pub(crate) fn spell_expr_path(
  mut path: ExprPath,
  scope: &[String],
  tree: &Tree,
) -> Spelled<ExprPath> {
  let mut speller = Speller::new(scope, tree);
  speller.visit_expr_path_mut(&mut path);
  if path.qself.is_none() && path.path.segments.len() > 1 {
    let mut segments: Vec<PathSegment> = path.path.segments.iter().cloned().collect();
    if let Some(last) = segments.pop() {
      let mut prefix = Path {
        leading_colon: path.path.leading_colon,
        segments: segments.into_iter().collect(),
      };
      speller.spell(&mut prefix);
      prefix.segments.push(last);
      path.path = prefix;
    }
  }
  speller.spelled(path)
}

/// The path of `ty`, when it is one with no qualified self.
fn outer_path(ty: &Type) -> Option<&Path> {
  match facts::unwrap_parens(ty) {
    Type::Path(TypePath {
      qself: None, path, ..
    }) => Some(path),
    _ => None,
  }
}

/// The walk that reads each path of a string by the module's rule, a path's arguments before it.
struct Speller<'s> {
  /// The Rust names of the type parameters of the position's owner, without `r#`.
  scope: &'s [String],
  tree: &'s Tree,
  /// Whether a path names one of `scope`.
  open: bool,
  /// The first name the base knows that the tree's tier has no path for.
  missing: Option<Heap>,
}

impl<'s> Speller<'s> {
  /// The walk of one string, in `scope`, spelled for `tree`.
  fn new(scope: &'s [String], tree: &'s Tree) -> Self {
    Self {
      scope,
      tree,
      open: false,
      missing: None,
    }
  }

  /// `what`, with what the walk of it found.
  fn spelled<T>(self, what: T) -> Spelled<T> {
    Spelled {
      what,
      open: self.open,
      missing: self.missing,
    }
  }

  /// Whether `path` names a type parameter of the position's owner.
  fn in_scope(&self, path: &Path) -> bool {
    path.leading_colon.is_none()
      && path.segments.first().is_some_and(|first| {
        let name = first.ident.unraw();
        self.scope.iter().any(|param| name == param)
      })
  }

  /// Writes `path` absolutely when the base knows it, its last segment's arguments kept.
  fn spell(&mut self, path: &mut Path) {
    if self.in_scope(path) {
      return;
    }
    let absolute = match facts::known(path) {
      Some(Known::Core(absolute)) => absolute,
      Some(Known::Heap(heap)) => match self.tree.heap(heap) {
        Some(absolute) => absolute,
        None => {
          self.missing = self.missing.or(Some(heap));
          return;
        }
      },
      None => return,
    };
    let written = core::mem::replace(path, absolute);
    if let (Some(last), Some(written)) = (
      path.segments.last_mut(),
      written.segments.into_iter().next_back(),
    ) {
      last.arguments = written.arguments;
    }
  }
}

impl VisitMut for Speller<'_> {
  fn visit_path_mut(&mut self, path: &mut Path) {
    self.open |= self.in_scope(path);
    visit_mut::visit_path_mut(self, path);
  }

  fn visit_type_path_mut(&mut self, ty: &mut TypePath) {
    visit_mut::visit_type_path_mut(self, ty);
    if ty.qself.is_none() {
      self.spell(&mut ty.path);
    }
  }
}

/// A fixed-width primitive a route names.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RoutedPrim {
  /// `bool`.
  Bool,
  /// `char`.
  Char,
  /// `iN` or `uN`.
  Int { signed: bool, width: u32 },
  /// `f32` or `f64`.
  Float(FloatWidth),
}

/// The fixed-width primitive `key` is, if it is one.
fn routed_primitive(key: &TypeKey) -> Option<RoutedPrim> {
  let name = key.as_str().strip_prefix("core :: primitive :: ")?;
  let int = |signed: bool, width: &str| {
    match width {
      "8" => Some(8),
      "16" => Some(16),
      "32" => Some(32),
      "64" => Some(64),
      "128" => Some(128),
      _ => None,
    }
    .map(|width| RoutedPrim::Int { signed, width })
  };
  match name {
    "bool" => Some(RoutedPrim::Bool),
    "char" => Some(RoutedPrim::Char),
    "f32" => Some(RoutedPrim::Float(FloatWidth::F32)),
    "f64" => Some(RoutedPrim::Float(FloatWidth::F64)),
    _ => match name.split_at_checked(1)? {
      ("i", width) => int(true, width),
      ("u", width) => int(false, width),
      _ => None,
    },
  }
}

/// Builds a boxed `invalid-rust-type` diagnostic at `at`.
fn invalid(at: Location, message: String) -> Box<Diagnostic> {
  let kind = DiagnosticKind::InvalidRustType;
  Box::new(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  )
}

/// Formats a [`Refused`] error from [`fragment::parse`].
fn refused_message(refused: Refused, text: &str, what: &str) -> String {
  match refused {
    Refused::TooLong(length) => format!(
      "Rust type string holds {length} bytes, past the {} a Rust fragment may hold: write a type \
       alias in Rust and name that path instead",
      fragment::LIMIT
    ),
    Refused::Syntax(error) => {
      format!(
        "Rust type string is not {what}: `{}` ({error})",
        excerpt(text)
      )
    }
    Refused::Keyword(bare) => format!(
      "Rust type string is not {what} in Rust 2024, the output's edition: `{}` names `{}`, a \
       keyword there: {}",
      excerpt(text),
      bare.word(),
      bare.advice()
    ),
  }
}

/// First 64 chars of `text` so messages stay bounded.
fn excerpt(text: &str) -> String {
  let mut chars = text.chars();
  let head: String = chars.by_ref().take(64).collect();
  if chars.next().is_some() {
    format!("{head}…")
  } else {
    head
  }
}

#[cfg(test)]
mod tests;
