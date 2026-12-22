//! What a path names as a type where an interface's value or a union's is expected, whether a type
//! implements an interface, and what is said of a head that names no type.
//!
//! `= Impl` writes the type it names, as a head does: `Nest`, with a default for its one type
//! parameter, writes `Nest<string>`, and nobody else may. A head is a row of the table of
//! occurrences, which every check goes through, and a path is none. So what a path makes is listed
//! when the path stands for a value of an interface or of a union, and the checks at each instantiation go
//! through the list after the occurrences. A definition's own name makes its one type, each
//! argument a default's fill; the name of an alias is an occurrence of that alias with nothing
//! written, and makes each closed instantiation such an occurrence makes. A path that does not
//! stand lists nothing: what is wrong with it was said there.
//!
//! A path kept as it was written, under a type that names a type parameter, is not read as a type
//! until an instantiation says that it is one: it may name an enum's value or a constant there. But
//! a definition that grows is read only where its instantiation is written, and that must be known
//! before anything asks. So the types those paths could make are found when the walk ends, in
//! silence, and count as written there. They are candidates for that alone: nobody judges one, and
//! nothing is said of a path that nobody reads as a type.
//!
//! Where a union is expected a path may name a member, of any kind, or a value of a member enum. So
//! it is asked in silence what type it names, and only one that names a member is then read aloud.
//!
//! Under a bare type parameter, `type G<V> { c: V = RED }`, a name is right or wrong by the type
//! argument: `RED` is a value at `G<Color>` and no type at `G<Shape>`, an interface. So there one
//! that names no type that stands for the interface is refused as a value that does not fit is, at
//! the instantiation, and nothing is said at the name. Under `I<V>` an interface is expected
//! whatever `V` is, and a name that is no type is said where it is written.
//!
//! Which check reads a path first turns on nothing the author wrote, so nothing may show it: the
//! `derived` module settles the list before anything is blamed, and nothing is listed after.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  diagnostic::Excerpt,
  id::{DefId, MemberId, SourceId, Sym, TyId, dense},
  instantiate::{Door, instantiate_bare},
  model::{DefKind, Model, ModelBuilder, NamedTy, Shape, Steps, TyKind},
  positions::{AliasUse, Derived, PathName, PathType, PathUse},
  raw::{
    HeadName, RawField, RawHead, RawKind, RawNode, RawPath, RawTree, RawTypedObject, RawValues,
  },
  resolve::{ParamName, Position, Request, Resolved, Root, Segment, Wanted},
  types::Stop,
};

use super::{Base, Coercion, MapTypes};

/// What a path names, as a type.
#[derive(Clone, Copy)]
pub(super) enum PathNames {
  /// A type.
  Type(NamedType),
  /// Something else than what was wanted.
  Other,
  /// Nothing, or a type that cannot be built: what stops it was said at the path.
  Refused,
  /// A type that a limit kept from being built, which nobody said: asked in silence.
  Stopped(Stop),
}

/// What a path is asked for.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Wanting {
  /// An object type, or an alias, which may be of one: what stands for an interface.
  Object,
  /// A type of any kind: a union's member.
  Member,
}

/// A type a path names: [`PathNames::Type`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct NamedType {
  /// The definition the path names, a named type's or an alias's.
  def: DefId,
  /// The type, its type parameters filled by their defaults.
  pub(super) ty: TyId,
}

/// An instantiation of a generic definition that a path makes.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct MadeType {
  /// Its definition.
  def: DefId,
  /// It, closed.
  ty: TyId,
  /// How many of its type arguments are written.
  written: u32,
}

/// What coercion keeps of the paths read as types where an interface's value or a union's is
/// expected.
#[derive(Default)]
pub(super) struct Paths {
  /// What each path names, by its row.
  names: BTreeMap<u32, PathNames>,
  /// The type each path asked about in silence names, or the limit that kept it from being built,
  /// by its row: apart from `names`, since nothing was said of a path here.
  silent: BTreeMap<u32, Result<Option<NamedType>, Stop>>,
  /// The rows of those kept as they were written where a bare type parameter is expected.
  bare: BTreeSet<u32>,
  /// The rows of those that stand, and were listed.
  listed: BTreeSet<u32>,
  /// What `types` holds, each once.
  made: BTreeSet<MadeType>,
  /// What the paths that stand make, in the order they were first read.
  pub(super) types: Vec<PathType>,
  /// The paths that stand and make something, in that order.
  pub(super) uses: Vec<PathUse>,
  /// The walk of what the aliases they name make: each type is met once, whichever makes it.
  walk: Option<Derived<()>>,
  /// The nodes kept as they were written because a type parameter was not known there, and those a
  /// limit kept from being made, in trees that lean on types' defaults, until the walk ends.
  pub(super) kept: Vec<KeptNode>,
  /// Whether every check that may read a path was made: from then on a path is asked in silence,
  /// and nothing is listed, since nobody would judge it.
  pub(super) settled: bool,
}

impl Paths {
  /// Whether the path at `row` was kept as it was written where a bare type parameter is expected.
  pub(super) fn is_bare(&self, row: u32) -> bool {
    self.bare.contains(&row)
  }
}

/// A node not read as a value where it is written.
#[derive(Clone, Copy)]
pub(super) struct KeptNode {
  /// The node.
  pub(super) node: u32,
  /// The type it is written against.
  pub(super) ty: Option<TyId>,
}

/// What the path that names `named` makes, in `model`, but for what `walk` met before.
fn made_by(model: &Model, walk: &mut Derived<()>, named: NamedType) -> Vec<MadeType> {
  let mut made: Vec<MadeType> = Vec::new();
  let of = AliasUse {
    alias: named.def,
    ty: named.ty,
    written: 0,
  };
  // The walk asks about each type once, and nothing fails.
  walk.expansion(model, of, |ty: TyId| {
    if let TyKind::Named(NamedTy { def, args }) = model.ty(ty).kind()
      && model.ty(ty).is_closed()
    {
      made.push(MadeType {
        def,
        ty,
        written: dense(args.len()),
      });
    }
    None
  });
  made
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

  /// What the path at `row` of `tree` names where `wanting` is wanted: made once for a path and
  /// kept by its row. What stops it is reported at the path, by whoever reads it first, but once
  /// the list of what paths make is settled: the last pass asks in silence.
  pub(super) fn path_type(&mut self, row: u32, tree: RawTree, wanting: Wanting) -> PathNames {
    if let Some(&kept) = self.paths.names.get(&row)
      && !(matches!(kept, PathNames::Other) && wanting == Wanting::Member)
    {
      return kept;
    }
    let names = self.read_path_type(row, tree, wanting);
    self.paths.names.insert(row, names);
    names
  }

  /// What [`path_type`](Self::path_type) answers, the first time it is asked.
  fn read_path_type(&mut self, row: u32, tree: RawTree, wanting: Wanting) -> PathNames {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return PathNames::Refused;
    };
    // Lowering reported a root it does not know.
    if path.written.is_none() {
      return PathNames::Refused;
    }
    let settled = self.paths.settled;
    let resolved = if settled {
      self.type_in_silence(path, tree)
    } else {
      self.named(row, path, tree)
    };
    let def = match resolved {
      Resolved::Def(def) => def,
      Resolved::Unresolved => return PathNames::Refused,
      Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => return PathNames::Other,
    };
    let wanted = match wanting {
      Wanting::Object => matches!(
        self.builder.def_kind(def),
        Some(DefKind::Object | DefKind::Alias)
      ),
      Wanting::Member => self.is_type(def),
    };
    if !wanted {
      return PathNames::Other;
    }
    let at = self.path_at(path, tree);
    let door = if settled {
      Door::Silent
    } else {
      Door::Reporting
    };
    match self.bare_type(def, at, door) {
      Ok(Some(ty)) => PathNames::Type(NamedType { def, ty }),
      Err(stop) if settled => PathNames::Stopped(stop),
      // Said at the path.
      Ok(None) | Err(_) => PathNames::Refused,
    }
  }

  /// The type the path at `row` of `tree` names, asked in silence, and kept by the row apart from
  /// what [`path_type`](Self::path_type) keeps: `None` when it names none, or one that cannot be
  /// built, and nothing is said of either.
  pub(super) fn silent_type(&mut self, row: u32, tree: RawTree) -> Result<Option<NamedType>, Stop> {
    self.types.tick();
    if let Some(&kept) = self.paths.silent.get(&row) {
      return kept;
    }
    let named = self.read_silent_type(row, tree);
    self.paths.silent.insert(row, named);
    named
  }

  /// What [`silent_type`](Self::silent_type) answers, the first time it is asked.
  fn read_silent_type(&mut self, row: u32, tree: RawTree) -> Result<Option<NamedType>, Stop> {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Ok(None);
    };
    if path.written.is_none() {
      return Ok(None);
    }
    let Resolved::Def(def) = self.type_in_silence(path, tree) else {
      return Ok(None);
    };
    if !self.is_type(def) {
      return Ok(None);
    }
    let ty = if self.builder.def_kind(def) != Some(DefKind::Alias)
      && self.builder.type_param_count(def) == 0
    {
      // Its one type, which nothing has to fill.
      Some(self.builder.intern_named(def, &[], false))
    } else {
      let at = self.path_at(path, tree);
      self.bare_type(def, at, Door::Silent)?
    };
    Ok(ty.map(|ty: TyId| NamedType { def, ty }))
  }

  /// Whether `def` is a type, or an alias of one.
  fn is_type(&self, def: DefId) -> bool {
    match self.builder.def_kind(def) {
      Some(
        DefKind::Scalar
        | DefKind::Object
        | DefKind::Interface
        | DefKind::Union
        | DefKind::Enum
        | DefKind::InputObject
        | DefKind::Alias,
      ) => true,
      Some(DefKind::Directive | DefKind::Constant) | None => false,
    }
  }

  /// Lists what the path at `row` of `tree` makes, which names `named` and stands for a value of an
  /// interface or of a union: once for a path, and nothing once the list is settled. An alias may
  /// be of a list, which makes what it holds.
  pub(super) fn list_path(&mut self, row: u32, tree: RawTree, named: NamedType) {
    if self.paths.settled || !self.paths.listed.insert(row) {
      return;
    }
    let NamedType { def: names, ty } = named;
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    let alias = self.builder.def_kind(names) == Some(DefKind::Alias);
    let generic = match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => (self.builder.type_param_count(def) > 0).then_some(def),
      _ => None,
    };
    let listed = match self.builder.ty_shape(ty) {
      Some(Shape::List(_)) => alias,
      _ => generic.is_some(),
    };
    if !listed {
      return;
    }
    let at = self.path_at(path, tree);
    if let Some(def) = generic {
      self.builder.push_instantiation(def, ty);
    }
    self.paths.uses.push(PathUse {
      at,
      ty,
      names: if alias {
        PathName::Alias(names)
      } else {
        PathName::Named(names)
      },
    });
    let made = if alias {
      let walk = self
        .paths
        .walk
        .get_or_insert_with(|| self.expansions.walk());
      made_by(self.builder.so_far(), walk, named)
    } else {
      vec![MadeType {
        def: names,
        ty,
        written: 0,
      }]
    };
    for made in made {
      let MadeType { def, ty, written } = made;
      let nullable = self.nullable(ty, def);
      debug_assert!(
        !self.written_whole || self.written.contains(&nullable),
        "what a path makes was found when the walk ended"
      );
      if self.paths.made.insert(made) {
        self.paths.types.push(PathType {
          at,
          def,
          ty,
          written,
        });
      }
    }
  }

  /// Where the whole of `path`, one of `tree`'s, is written.
  pub(super) fn path_at(&self, path: RawPath, tree: RawTree) -> Location {
    let segments = self.raw.path_segments(path);
    match (segments.first(), segments.last()) {
      (Some(&(_, first)), Some(&(_, last))) => {
        Location::new(tree.source, SimpleSpan::new(first.start(), last.end()))
      }
      _ => Location::entire(tree.source),
    }
  }

  /// `def`, a type alias or a named type, named at `at` with no type argument: its type, as `door`
  /// says, or the limit that kept it from being built.
  pub(super) fn bare_type(
    &mut self,
    def: DefId,
    at: Location,
    door: Door,
  ) -> Result<Option<TyId>, Stop> {
    self.go_on_instantiating();
    let Some(bare) = self.bare_aliases.as_mut() else {
      return Ok(None);
    };
    instantiate_bare(
      bare,
      self.sources,
      self.types,
      self.builder,
      self.reporter,
      def,
      at,
      door,
    )
  }

  /// Takes what instantiation built types with from the type services, once, to go on with it.
  pub(super) fn go_on_instantiating(&mut self) {
    if self.bare_aliases.is_none() {
      self.bare_aliases = self.types.bare_aliases.take();
    }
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

  /// Ends the list of the types occurrences and paths write, once the walk has ended: what the
  /// paths that stand so far make, and what those kept as they were written could make where an
  /// interface's value is expected. Nothing asks [`Coercion::written`] of a definition that grows
  /// before this, and nothing is added to it after.
  pub(super) fn end_written(&mut self) {
    for index in 0..self.paths.types.len() {
      if let Some(&PathType { def, ty, .. }) = self.paths.types.get(index) {
        let nullable = self.nullable(ty, def);
        self.written.insert(nullable);
      }
    }
    // A walk of its own: what a candidate meets first is still a path's to list.
    let mut walk: Option<Derived<()>> = None;
    for kept in core::mem::take(&mut self.paths.kept) {
      self.mark_bare(kept);
      let KeptNode { node, .. } = kept;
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
          self.candidate(row, tree, &mut walk);
        }
      }
    }
    self.written_whole = true;
  }

  /// Marks each path at `kept`, or under it, that stands where a bare type parameter is expected,
  /// read against the types that are written. What a list is around it says nothing: a lone value
  /// stands for one. Under a type that names no parameter nothing is marked, and under a parameter
  /// everything is.
  fn mark_bare(&mut self, kept: KeptNode) {
    let KeptNode { node, ty: Some(ty) } = kept else {
      return;
    };
    let mut stack: Vec<(u32, TyId)> = vec![(node, ty)];
    while let Some((node, ty)) = stack.pop() {
      self.types.tick();
      let ty = self.innermost(ty);
      let param = matches!(self.builder.ty_shape(ty), Some(Shape::Param(_)));
      match self.kind(node) {
        RawKind::Path(row) if param => {
          self.paths.bare.insert(row);
        }
        // The value inside is of the type written, which says it when it names no parameter.
        RawKind::Typed(head) => {
          if let Some(head) = self.open_type_of(head) {
            stack.push((node.saturating_add(1), head));
          }
        }
        RawKind::TypedObject(typed) => {
          let typed = self.raw.typed_objects.get(typed as usize).copied();
          if let Some(RawTypedObject { head, fields, .. }) = typed
            && let Some(head) = self.open_type_of(head)
          {
            self.push_fields(node, head, fields, &mut stack);
          }
        }
        RawKind::Object(fields) => self.push_fields(node, ty, fields, &mut stack),
        RawKind::List | RawKind::Set | RawKind::Map => {
          let types = match self.builder.ty_shape(ty) {
            Some(Shape::Named(def)) if !matches!(self.kind(node), RawKind::List) => {
              match self.base(def, ty, false) {
                Ok(Some(Base::Set(element))) => MapTypes {
                  key: element,
                  value: element,
                },
                Ok(Some(Base::Map(types))) => types,
                _ => continue,
              }
            }
            _ => MapTypes { key: ty, value: ty },
          };
          for (index, child) in self.children(node).into_iter().enumerate() {
            let ty = if index.is_multiple_of(2) {
              types.key
            } else {
              types.value
            };
            stack.push((child, ty));
          }
        }
        _ => {}
      }
    }
  }

  /// Pushes on `stack` the values of the fields that the object `node` writes, whose rows start at
  /// `fields`, each with the type it is expected of under `ty`: a bare type parameter's own when
  /// `ty` is one, and otherwise its field's, a parameter of `ty`'s definition being the argument.
  fn push_fields(&self, node: u32, ty: TyId, fields: u32, stack: &mut Vec<(u32, TyId)>) {
    let named = match self.builder.ty_shape(ty) {
      Some(Shape::Param(_)) => None,
      Some(Shape::Named(def)) => Some(def),
      _ => return,
    };
    for (row, child) in (fields..).zip(self.children(node)) {
      let Some(def) = named else {
        stack.push((child, ty));
        continue;
      };
      let field = self
        .raw
        .fields
        .get(row as usize)
        .and_then(|field: &RawField| field.name)
        .and_then(|name: Sym| self.members.get(&(def, name)))
        .and_then(|&member: &MemberId| self.member_type(member))
        .map(|ty: TyId| self.innermost(ty));
      let Some(field) = field else {
        continue;
      };
      let expected = match self.builder.ty_shape(field) {
        Some(Shape::Param(param)) if param.def() == def => self
          .builder
          .ty_args(ty)
          .get(param.index() as usize)
          .copied(),
        _ => Some(field),
      };
      stack.extend(expected.map(|expected: TyId| (child, expected)));
    }
  }

  /// The type of the head `head`, as it is written, when it names a type parameter.
  fn open_type_of(&self, head: u32) -> Option<TyId> {
    let occurrence = self.raw.heads.get(head as usize)?.occurrence;
    let ty = self.builder.occurrence(occurrence)?.ty?;
    (!self.builder.ty_closed(ty)).then_some(ty)
  }

  /// The type under every level of list of `ty`.
  fn innermost(&self, ty: TyId) -> TyId {
    let mut ty = ty;
    while let Some(Shape::List(element)) = self.builder.ty_shape(ty) {
      ty = element;
    }
    ty
  }

  /// The nodes that `node` holds itself, in order.
  fn children(&self, node: u32) -> Vec<u32> {
    let after = |node: u32| {
      self
        .raw
        .nodes
        .get(node as usize)
        .map_or(node, |raw: &RawNode| raw.after)
    };
    let end = after(node);
    let mut held: Vec<u32> = Vec::new();
    let mut child = node.saturating_add(1);
    while child < end {
      held.push(child);
      child = after(child).max(child.saturating_add(1));
    }
    held
  }

  /// Counts as written what the path at `row` of `tree` could make, when it names a generic type
  /// with a default for each type parameter, or an alias with a default for each of its own: a type
  /// of any kind, since a union's member may be one. It is asked in silence, since the path may name an enum's value or a constant,
  /// and nothing is kept by it.
  fn candidate(&mut self, row: u32, tree: RawTree, walk: &mut Option<Derived<()>>) {
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    if path.written.is_none() {
      return;
    }
    let Resolved::Def(names) = self.type_in_silence(path, tree) else {
      return;
    };
    let alias = self.builder.def_kind(names) == Some(DefKind::Alias);
    if !alias && (!self.is_type(names) || self.builder.type_param_count(names) == 0) {
      return;
    }
    let at = self.path_at(path, tree);
    let Ok(Some(ty)) = self.bare_type(names, at, Door::Silent) else {
      return;
    };
    if !alias {
      let nullable = self.nullable(ty, names);
      self.written.insert(nullable);
      return;
    }
    let walk = walk.get_or_insert_with(|| self.expansions.walk());
    let named = NamedType { def: names, ty };
    for MadeType { def, ty, .. } in made_by(self.builder.so_far(), walk, named) {
      let nullable = self.nullable(ty, def);
      self.written.insert(nullable);
    }
  }

  /// What `path`, one of `tree`'s, names as a type, in silence.
  pub(super) fn type_in_silence(&self, path: RawPath, tree: RawTree) -> Resolved {
    self.resolved_in_silence(tree, path, spelled(&*self.builder, &self.raw, path, tree))
  }

  /// What the segments but the last of `path`, one of `tree`'s, name as a type, in silence: nothing
  /// for a path of one.
  pub(super) fn prefix_in_silence(&self, path: RawPath, tree: RawTree) -> Resolved {
    let mut spelled = spelled(&*self.builder, &self.raw, path, tree);
    spelled.segments.pop();
    if spelled.segments.is_empty() {
      return Resolved::Unresolved;
    }
    self.resolved_in_silence(tree, path, spelled)
  }

  /// What `spelled`, segments of `path`, one of `tree`'s, name as a type, in silence.
  fn resolved_in_silence(&self, tree: RawTree, path: RawPath, spelled: Spelled<'_>) -> Resolved {
    let Spelled { segments, param } = spelled;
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
  pub(super) fn tree_of(&self, node: u32) -> Option<RawTree> {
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
