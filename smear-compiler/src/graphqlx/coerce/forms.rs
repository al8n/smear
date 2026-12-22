//! What a path names as a type where an interface's value is expected, whether a type implements an
//! interface, and what is said of a head that names no type.
//!
//! `= Impl` writes the type it names, as a head does: `Nest`, with a default for its one type
//! parameter, writes `Nest<string>`, and nobody else may. A head is a row of the table of
//! occurrences, which every check goes through, and a path is none. So each type a path makes is
//! listed with its place, as the path is first read as a type, and the checks at each instantiation
//! go through the list after the occurrences.
//!
//! A path kept as it was written, under a type that names a type parameter, is not read as a type
//! until an instantiation says that it is one: it may name an enum's value or a constant there. But
//! a definition that grows is read only where its instantiation is written, and that must be known
//! before anything asks. So the types those paths could name are listed when the walk ends, in
//! silence, as candidates: they count as written, and are judged as what an instantiation derives
//! is, blamed on nobody.

use std::{borrow::Cow, format, string::String, vec::Vec};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  diagnostic::Excerpt,
  id::{DefId, SourceId, Sym, TyId, dense},
  instantiate::{Door, instantiate_bare},
  model::{DefKind, ModelBuilder, Shape, Steps},
  positions::PathType,
  raw::{HeadName, RawHead, RawKind, RawNode, RawPath, RawTree, RawValues},
  resolve::{ParamName, Position, Request, Resolved, Root, Segment, Wanted},
  types::Stop,
};

use super::Coercion;

/// What a path names, as a type.
#[derive(Clone, Copy)]
pub(super) enum PathNames {
  /// This type, its type parameters filled by their defaults.
  Type(TyId),
  /// Something else than an object type, or an alias of a type.
  Other,
  /// Nothing, or a type that cannot be built: what stops it was said at the path.
  Refused,
}

/// The segments of a path a value writes, with what the resolver needs beside it.
struct Spelled<'a> {
  /// The path's segments.
  segments: Vec<Segment<'a>>,
  /// The generic parameter in scope that its first segment names, when it names one.
  param: Option<ParamName<'a>>,
}

/// `path`, one of `tree`'s, as the resolver reads it.
fn spelled<'a>(
  builder: &'a ModelBuilder,
  raw: &'a RawValues<'_>,
  path: RawPath,
  tree: RawTree,
) -> Spelled<'a> {
  let all: &'a [(Sym, SimpleSpan)] = raw.path_segments(path);
  Spelled {
    segments: all
      .iter()
      .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect(),
    param: path
      .param
      .zip(all.first())
      .map(
        |(index, &(first, _)): (u32, &(Sym, SimpleSpan))| ParamName {
          spelling: builder.spelling(first),
          index,
        },
      ),
  }
}

impl<'p> Coercion<'_, 'p, '_> {
  // ---- What a path names ------------------------------------------------------------------------

  /// What the path at `row` of `tree` names where an interface's value is expected: made once for a
  /// path and kept by its row. What stops it is reported at the path, by whoever reads it first.
  pub(super) fn path_type(&mut self, row: u32, tree: RawTree) -> PathNames {
    if let Some(&kept) = self.path_names.get(&row) {
      return kept;
    }
    let names = self.read_path_type(row, tree);
    self.path_names.insert(row, names);
    names
  }

  /// What [`path_type`](Self::path_type) answers, the first time it is asked.
  fn read_path_type(&mut self, row: u32, tree: RawTree) -> PathNames {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return PathNames::Refused;
    };
    // Lowering reported a root it does not know.
    if path.written.is_none() {
      return PathNames::Refused;
    }
    let def = match self.named(row, path, tree) {
      Resolved::Def(def) => def,
      Resolved::Unresolved => return PathNames::Refused,
      Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => return PathNames::Other,
    };
    if !matches!(
      self.builder.def_kind(def),
      Some(DefKind::Object | DefKind::Alias)
    ) {
      return PathNames::Other;
    }
    let at = self.path_at(path, tree);
    let Some(ty) = self.bare_type(def, at, Door::Reporting) else {
      return PathNames::Refused;
    };
    if let Some(Shape::Named(def)) = self.builder.ty_shape(ty)
      && self.builder.def_kind(def) == Some(DefKind::Object)
      && self.builder.type_param_count(def) > 0
    {
      let nullable = self.nullable(ty, def);
      self.builder.push_instantiation(def, ty);
      self.path_types.push(PathType {
        at,
        def,
        ty: nullable,
      });
      debug_assert!(
        !self.written_whole || self.written.contains(&nullable),
        "what a path writes was listed when the walk ended"
      );
    }
    PathNames::Type(ty)
  }

  /// Where the whole of `path`, one of `tree`'s, is written.
  fn path_at(&self, path: RawPath, tree: RawTree) -> Location {
    let segments = self.raw.path_segments(path);
    match (segments.first(), segments.last()) {
      (Some(&(_, first)), Some(&(_, last))) => {
        Location::new(tree.source, SimpleSpan::new(first.start(), last.end()))
      }
      _ => Location::entire(tree.source),
    }
  }

  /// `def`, a type alias or a named type, named at `at` with no type argument: its type, as `door`
  /// says.
  pub(super) fn bare_type(&mut self, def: DefId, at: Location, door: Door) -> Option<TyId> {
    if self.bare_aliases.is_none() {
      self.bare_aliases = self.types.bare_aliases.take();
    }
    instantiate_bare(
      self.bare_aliases.as_mut()?,
      self.sources,
      self.types,
      self.builder,
      self.reporter,
      def,
      at,
      door,
    )
  }

  /// Whether `member`, an object type, implements `interface`, both nullable: kept by the two, what
  /// stopped it included, and its steps charged as the meter says.
  pub(super) fn implements(&mut self, member: TyId, interface: TyId) -> Result<bool, Stop> {
    if let Some(&known) = self.implementing.get(&(member, interface)) {
      return known;
    }
    let left = self.values.left();
    let mut steps = if self.metered {
      Steps::counted(left)
    } else {
      Steps::uncounted()
    };
    let answer = self
      .builder
      .judge(&self.keys, member, interface, &mut steps)
      .ok_or(Stop::Steps);
    if self.metered {
      self.values.take(left.saturating_sub(steps.left()));
    }
    self.implementing.insert((member, interface), answer);
    answer
  }

  // ---- What paths kept as written could name ----------------------------------------------------

  /// Ends the list of the types occurrences and paths write, once the walk has ended: the types the
  /// paths read so far made, and those that the paths kept as they were written could name where an
  /// interface's value is expected. Nothing asks [`Coercion::written`] of a definition that grows
  /// before this, and nothing is added to it after.
  pub(super) fn end_written(&mut self) {
    for index in 0..self.path_types.len() {
      if let Some(&PathType { ty, .. }) = self.path_types.get(index) {
        self.written.insert(ty);
      }
    }
    for node in core::mem::take(&mut self.kept_written) {
      let after = self
        .raw
        .nodes
        .get(node as usize)
        .map_or(node, |raw: &RawNode| raw.after);
      let Some(tree) = self.tree_of(node) else {
        continue;
      };
      for node in node..after {
        self.types.tick();
        if let RawKind::Path(row) = self.kind(node) {
          self.candidate(row, tree);
        }
      }
    }
    self.written_whole = true;
  }

  /// Lists the type that the path at `row` of `tree` names, when it names a generic object type
  /// with a default for each type parameter, or an alias of one: in silence, since the path may
  /// name an enum's value or a constant, and nothing is kept by it.
  fn candidate(&mut self, row: u32, tree: RawTree) {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    if path.written.is_none() {
      return;
    }
    let Resolved::Def(def) = self.type_in_silence(path, tree) else {
      return;
    };
    let named = match self.builder.def_kind(def) {
      Some(DefKind::Object) => self.builder.type_param_count(def) > 0,
      Some(DefKind::Alias) => true,
      _ => false,
    };
    if !named {
      return;
    }
    let at = self.path_at(path, tree);
    let Some(ty) = self.bare_type(def, at, Door::Silent) else {
      return;
    };
    if let Some(Shape::Named(def)) = self.builder.ty_shape(ty)
      && self.builder.def_kind(def) == Some(DefKind::Object)
      && self.builder.type_param_count(def) > 0
      && self.builder.ty_closed(ty)
    {
      let ty = self.nullable(ty, def);
      if self.written.insert(ty) {
        self.candidates.push(PathType { at, def, ty });
      }
    }
  }

  /// What `path`, one of `tree`'s, names as a type, in silence.
  fn type_in_silence(&self, path: RawPath, tree: RawTree) -> Resolved {
    let Spelled { segments, param } = spelled(&*self.builder, &self.raw, path, tree);
    let request = Request {
      module: tree.module,
      source: SourceId::new(tree.source),
      wanted: Wanted::Type,
      position: Position::Type,
      params: param.as_slice(),
    };
    self
      .scopes
      .resolve_segments_silent(&*self.builder, &request, path.root, &segments)
  }

  /// The tree the node `node` is of: each tree's nodes follow those of the tree before it.
  fn tree_of(&self, node: u32) -> Option<RawTree> {
    let after = self
      .raw
      .trees
      .partition_point(|tree: &RawTree| tree.root <= node);
    self.raw.trees.get(after.checked_sub(1)?).copied()
  }

  // ---- A head that names no type ----------------------------------------------------------------

  /// Reports, once, that the head `head` of `tree` names nothing, by the resolver, where a value of
  /// `expected` stands.
  pub(super) fn report_nameless(&mut self, head: u32, tree: RawTree, expected: Option<TyId>) {
    let Some(RawHead {
      names: HeadName::Nothing,
      path: Some(row),
      said: false,
      ..
    }) = self.raw.heads.get(head as usize).copied()
    else {
      return;
    };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    if let Some(head) = self.raw.heads.get_mut(head as usize) {
      head.said = true;
    }
    let help = self.head_help(head, tree, expected);
    let Spelled { segments, param } = spelled(&*self.builder, &self.raw, path, tree);
    let request = Request {
      module: tree.module,
      source: SourceId::new(tree.source),
      wanted: Wanted::Type,
      position: Position::Type,
      params: param.as_slice(),
    };
    self.scopes.report_unresolved(
      &*self.builder,
      &mut *self.reporter,
      &request,
      path.root,
      &segments,
      &help,
    );
  }

  /// Reports each head that names nothing and that nothing has said so of: under a type that names
  /// a type parameter, in a literal a custom scalar keeps whole, or where no type is expected. It
  /// goes through the nodes of every tree, and only when lowering read such a head.
  pub(super) fn sweep_nameless(&mut self) {
    if self.raw.nameless == 0 {
      return;
    }
    for index in 0..self.raw.trees.len() {
      let Some(tree) = self.raw.trees.get(index).copied() else {
        break;
      };
      let after = self
        .raw
        .nodes
        .get(tree.root as usize)
        .map_or(tree.root, |root: &RawNode| root.after);
      for node in tree.root..after {
        self.types.tick();
        if let Some(head) = self.head_of(node) {
          self.report_nameless(head, tree, None);
        }
      }
    }
  }

  /// What the head `head` of `tree` names, as it is written.
  pub(super) fn head_text(&self, head: u32, tree: RawTree) -> &'p [u8] {
    let span = self
      .raw
      .heads
      .get(head as usize)
      .and_then(|head: &RawHead| self.raw.paths.get(head.path? as usize))
      .and_then(|path: &RawPath| match self.path_at(*path, tree).span() {
        Some(span) if span.end() > span.start() => Some(span),
        _ => None,
      });
    match span {
      Some(span) => self.raw.text(tree.source, span),
      None => b"",
    }
  }

  /// The help of a report of the head `head` of `tree`, whose name is no type, where a value of
  /// `expected` stands: a name followed by `{` is one typed object, and how two elements are
  /// written; and what the name is, when it is a value of the enum expected, a constant or a
  /// module.
  pub(super) fn head_help(
    &self,
    head: u32,
    tree: RawTree,
    expected: Option<TyId>,
  ) -> Cow<'static, str> {
    let name = Excerpt(self.head_text(head, tree));
    let Some(RawHead { names, path, .. }) = self.raw.heads.get(head as usize).copied() else {
      return Cow::Borrowed("write a type before the value");
    };
    let what = match names {
      HeadName::Constant => format!("`{name}` is a constant, and no type; "),
      HeadName::Module => format!("`{name}` is a module, and no type; "),
      HeadName::Type | HeadName::Nothing => path
        .and_then(|row: u32| self.enum_of_value(row, expected?))
        .map_or_else(String::new, |of: DefId| {
          format!(
            "`{name}` is a value of the enum `{}`; ",
            Excerpt(self.builder.def_name(of))
          )
        }),
    };
    Cow::Owned(format!(
      "{what}a name followed by `{{` or `(` is one value, with its type before it; to write two \
       elements of a list, write `const {{ [{name}, {{ … }}] }}`"
    ))
  }

  /// The enum that `expected` is, when the path at `row` is the bare name of one of its values.
  fn enum_of_value(&self, row: u32, expected: TyId) -> Option<DefId> {
    let path = self.raw.paths.get(row as usize).copied()?;
    let &[(name, _)] = self.raw.path_segments(path) else {
      return None;
    };
    let Some(Shape::Named(of)) = self.builder.ty_shape(expected) else {
      return None;
    };
    (matches!(path.root, Root::Relative)
      && self.builder.def_kind(of) == Some(DefKind::Enum)
      && self.members.contains_key(&(of, name)))
    .then_some(of)
  }

  /// How many of the nodes from `from` up to `to` are typed values, which have no row of their own
  /// under an operator.
  pub(super) fn typed_within(&self, from: u32, to: u32) -> u32 {
    if self.raw.heads.is_empty() {
      return 0;
    }
    dense(
      (from..to)
        .filter(|&node: &u32| matches!(self.kind(node), RawKind::Typed(_)))
        .count(),
    )
  }
}
