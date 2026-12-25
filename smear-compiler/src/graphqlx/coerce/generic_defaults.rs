//! A default under a type parameter: what its own definition says of it, before anything
//! instantiates the definition.
//!
//! In `input Range<T = i32> { max: T = 10 }` the type of `max` names `T`, so whether `10` fits is
//! each instantiation's to say. The definition says it too, once, under its own default type
//! arguments: a default no one could take is its author's mistake, and not that of whoever writes
//! `Range<string>` first. So each such type parameter must have a default type, or the default is
//! `parameter-typed-default`.
//!
//! A default is exempt when no literal of it stands at a type parameter, `xs: [[T]] = [null]`:
//! [`Standing`] tells that from its written type and its syntax alone, and, where a union is
//! expected, from its members as they are written: a value that says its member, by the type written
//! before it or by the member's own name, stands at none, and any other does when a member names a
//! type parameter, since which member it is of then turns on it. One made of empty lists,
//! sets and maps is exempt too, and is coerced where it is written, being the same value under
//! every instantiation. Every other is kept as written. An exempt default is still judged at each
//! instantiation.
//!
//! What a definition judges is one reading of the default: the default under the definition's
//! default type arguments, counted as under any instantiation's. So whoever else reads the default
//! alike reads the same count. That reading is the definition's to report, and nobody else does: an
//! instantiation, a literal or an application that reads the default so passes over what does not
//! fit. Whose a reading is turns on the reading alone, and on no order.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, MemberId, TyId, dense},
  instantiate::{BareAliases, instantiate_defaults},
  model::{DefKind, Origin, Shape, WrittenParam},
  raw::{RawKind, RawNode, RawTree, RawTypedObject},
  resolve::Resolved,
  types::{Spent, Stop},
};

use super::{
  Base, Coercion, Count, FrameKey, MapTypes, ObjEnv, Site,
  classify::Stand,
  forms::NamedType,
  reading::{Reading, TreeRead},
};

/// Where a default stands, whose type, or a head of which, names a type parameter.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Standing {
  /// It is made of empty lists, sets and maps alone, outside a block.
  Empties,
  /// No literal of it stands at a type parameter.
  Exempt,
  /// A literal of it does, or something that is not read into.
  AtParameter,
}

/// Where one node of a default stands.
#[derive(Clone, Copy)]
enum Cell {
  /// Clear of every type parameter itself. What an object literal in it, or a form with a type
  /// before it, holds stands at one only where it is the bare name of one, and is read for that.
  Clear,
  /// At a type parameter, or not read into.
  AtParameter,
  /// It is the bare name of a type parameter where a union's value or an interface's is expected:
  /// which type it is turns on the parameter.
  Names,
  /// What it holds says: a list, a set or a map, whose children at even places are read against the
  /// first type and those at odd places against the second.
  Under(MapTypes),
  /// Not a list, against a list of this element: the node itself stands against the element.
  Lone(TyId),
}

/// What a default's own definition judges of it.
#[derive(Clone, Copy)]
enum UnderDefaults {
  /// Nothing: it is not listed, or it is exempt, or a default type did not resolve, or what is
  /// still open was refused elsewhere.
  Nothing,
  /// A type parameter with no default type is left in it.
  Open,
  /// It is judged as this.
  Judged(Reading),
  /// A limit kept its type or a head of it from being built.
  Stopped(Stop),
}

/// What is known of a listed default.
#[derive(Clone, Copy)]
struct Known {
  /// Where it stands.
  standing: Standing,
  /// What its definition judges of it.
  under: UnderDefaults,
}

/// A default written in a generic definition whose type, or a head of which, names a type
/// parameter.
#[derive(Clone, Copy)]
struct GenericDefault {
  /// It, as it is read where it is written.
  written: Reading,
  /// The definition.
  owner: DefId,
  /// What is known of it, once it was asked.
  known: Option<Known>,
}

/// What a reading of a default still names of the type parameters of its definition.
struct StillNamed {
  /// Whether it names one, by its type, by a head or by a path that stands for a type's own default.
  any: bool,
  /// Those among them that have no default type, by index.
  missing: BTreeSet<u32>,
}

/// The nodes of a tree that name a type parameter still where the tree is read, each list in order.
#[derive(Default)]
pub(super) struct LeftOpen {
  /// Those whose heads do.
  pub(super) heads: Vec<u32>,
  /// Those that are the bare name of one.
  pub(super) paths: Vec<u32>,
}

/// The defaults under a type parameter, and what coercion keeps of them.
#[derive(Default)]
pub(super) struct GenericDefaults {
  /// Each of them, in the walk's order.
  list: Vec<GenericDefault>,
  /// Where each lies in `list`, by its tree.
  rows: BTreeMap<u32, u32>,
  /// Each owner under its own default type arguments, or the limit that stopped it.
  owners: BTreeMap<DefId, Result<Option<TyId>, Stop>>,
  /// The type parameters with no default type that keep a default open, by its tree and their
  /// indices.
  missing: BTreeMap<u32, BTreeSet<u32>>,
  /// What names a type parameter still, for each reading asked about whose environment says some of
  /// the type parameters and not all.
  pub(super) left_open: BTreeMap<TreeRead, LeftOpen>,
}

impl Coercion<'_, '_, '_> {
  // ---- The list ---------------------------------------------------------------------------------

  /// Lists each default a supplied package writes under a type parameter, going through the
  /// definitions as the walk does. Not one that is judged at no instantiation or refused already: a
  /// refused contribution's, one lowering refused, and one no instantiation takes.
  ///
  /// It is made before the constants are evaluated, whose literals ask whose a default is.
  pub(super) fn list_generic_defaults(&mut self) {
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      if self.builder.type_param_count(def) == 0 {
        continue;
      }
      self.owner = Some(def);
      for member in self.builder.def_members(def) {
        // A member's arguments are its contribution's, refused with it.
        if self.refused_member(member) {
          continue;
        }
        self.list_member_default(def, member);
        for argument in self.builder.member_arguments(member) {
          self.list_member_default(def, argument);
        }
      }
      if let Some(&tree) = self.raw.def_defaults.get(&def)
        && self.builder.def_origin(def) != Some(Origin::BuiltIn)
      {
        let written = self.definition_reading(def, tree);
        self.list_generic_default(def, written);
      }
    }
    self.owner = None;
  }

  /// Lists `member`'s default, one of `def`'s, when it stands under a type parameter.
  fn list_member_default(&mut self, def: DefId, member: MemberId) {
    let Some(&tree) = self.raw.defaults.get(&member) else {
      return;
    };
    let ty = self.member_type(member);
    let written = self.written_reading(tree, ty);
    self.list_generic_default(def, written);
  }

  /// Lists `written`, a default of `def`, when it stands under a type parameter.
  fn list_generic_default(&mut self, def: DefId, written: Reading) {
    let tree = written.tree();
    let supplied = self
      .raw_tree(written.read())
      .is_some_and(|tree: RawTree| tree.source >= self.supplied);
    if !supplied
      || !self.is_open(written)
      || self.refused_tree(tree)
      || self.refused_everywhere(tree, written.ty())
    {
      return;
    }
    let row = dense(self.generic_defaults.list.len());
    self.generic_defaults.list.push(GenericDefault {
      written,
      owner: def,
      known: None,
    });
    self.generic_defaults.rows.insert(tree, row);
  }

  // ---- What its definition says of a default ----------------------------------------------------

  /// Whether `reading` is the one its own definition judges the default as: what does not fit is
  /// then the definition's to report, whoever reads it.
  pub(super) fn judged_by_definition(&mut self, reading: Reading) -> bool {
    self.known_default(reading.tree()).is_some_and(
      |known: Known| matches!(known.under, UnderDefaults::Judged(own) if own == reading),
    )
  }

  /// Whether the default `tree` is made of empty lists, sets and maps alone, under a type
  /// parameter: a value where it is written.
  pub(super) fn is_of_empties(&mut self, tree: u32) -> bool {
    self
      .known_default(tree)
      .is_some_and(|known: Known| known.standing == Standing::Empties)
  }

  /// What is known of the default `tree`: found the first time it is asked, and kept. `None` for
  /// one that is not listed, and at once in a program that lists none.
  ///
  /// The walk may ask before it reaches the definition. It makes types, which its source pays for,
  /// and judges nothing.
  fn known_default(&mut self, tree: u32) -> Option<Known> {
    if self.generic_defaults.list.is_empty() {
      return None;
    }
    let row = *self.generic_defaults.rows.get(&tree)? as usize;
    let GenericDefault {
      written,
      owner,
      known,
    } = *self.generic_defaults.list.get(row)?;
    if known.is_some() {
      return known;
    }
    let metered = core::mem::replace(&mut self.metered, true);
    let known = match self.standing(written) {
      Ok(standing @ Standing::AtParameter) => Known {
        standing,
        under: self.under_defaults(written, owner),
      },
      Ok(standing @ (Standing::Empties | Standing::Exempt)) => Known {
        standing,
        under: UnderDefaults::Nothing,
      },
      // Where it stands could not be told: the definition reports the limit, and the default is
      // kept as it is written.
      Err(stop) => Known {
        standing: Standing::AtParameter,
        under: UnderDefaults::Stopped(stop),
      },
    };
    self.metered = metered;
    if let Some(row) = self.generic_defaults.list.get_mut(row) {
      row.known = Some(known);
    }
    Some(known)
  }

  /// What `owner` judges of its default `written`, which stands at a type parameter: the default
  /// under the owner's default type arguments, unless something of it is still open there.
  fn under_defaults(&mut self, written: Reading, owner: DefId) -> UnderDefaults {
    let of = match self.default_instantiation(owner) {
      Ok(Some(of)) => of,
      Ok(None) => return UnderDefaults::Nothing,
      Err(stop) => return UnderDefaults::Stopped(stop),
    };
    // Under its own type parameters it is what is written.
    let read = if of == self.own_type(owner) {
      Ok(Some(written))
    } else {
      self.read_under(written, of, owner)
    };
    match read {
      Ok(Some(reading)) if !self.is_open(reading) => UnderDefaults::Judged(reading),
      Ok(Some(reading)) => match self.still_named(reading, owner) {
        // What its heads and its paths are read under names a type parameter that it does not.
        Ok(StillNamed { any: false, .. }) => UnderDefaults::Judged(reading),
        // A parameter that has a default type is left open only where one after it has none, which
        // is refused where the parameters are written.
        Ok(StillNamed { missing, .. }) if missing.is_empty() => UnderDefaults::Nothing,
        Ok(StillNamed { missing, .. }) => {
          self
            .generic_defaults
            .missing
            .insert(written.tree(), missing);
          UnderDefaults::Open
        }
        Err(stop) => UnderDefaults::Stopped(stop),
      },
      Ok(None) => UnderDefaults::Nothing,
      Err(stop) => UnderDefaults::Stopped(stop),
    }
  }

  /// `def` under its own default type arguments, nullable: its type parameters that have no default
  /// type stand for themselves. Made once for a definition, whatever defaults it writes, and no
  /// occurrence's: nothing lists it, and its bounds are not judged. `None` when a default type did
  /// not resolve, which was reported.
  fn default_instantiation(&mut self, def: DefId) -> Result<Option<TyId>, Stop> {
    if let Some(&kept) = self.generic_defaults.owners.get(&def) {
      return kept;
    }
    let count = self.builder.type_param_count(def);
    self.go_on_instantiating();
    let least = self
      .bare_aliases
      .as_ref()
      .map_or(count, |bare: &BareAliases| bare.least(def));
    let made = match self.bare_aliases.as_mut() {
      Some(bare) if least < count => instantiate_defaults(
        bare,
        self.sources,
        self.types,
        self.builder,
        self.reporter,
        def,
      ),
      // No type parameter has a default type, and nothing is filled.
      _ => Ok(Some(self.own_type(def))),
    };
    self.generic_defaults.owners.insert(def, made);
    made
  }

  /// What `reading` still names of the type parameters of `owner`, in its type, in a head or by a
  /// path that stands for a type's own default. Each type looked at is a step.
  fn still_named(&mut self, reading: Reading, owner: DefId) -> Result<StillNamed, Stop> {
    let mut stack: Vec<TyId> = Vec::new();
    stack.extend(reading.ty());
    for node in self.open_heads_of(reading.tree()) {
      if let Some(head) = self.head_of(node)
        && let Some(ty) = self.head_ty(head, reading.read())?
      {
        stack.push(ty);
      }
    }
    let mut paths: Vec<u32> = Vec::new();
    self.stand(reading, Some(&mut paths))?;
    for node in paths {
      stack.extend(self.path_argument(node, reading.read()));
    }
    let mut seen: BTreeSet<TyId> = BTreeSet::new();
    let mut any = false;
    let mut missing: BTreeSet<u32> = BTreeSet::new();
    while let Some(ty) = stack.pop() {
      if self.builder.ty_closed(ty) || !seen.insert(ty) {
        continue;
      }
      any = true;
      if !self.charge(1) {
        return Err(Stop::Steps);
      }
      match self.builder.ty_shape(ty) {
        Some(Shape::Param(param)) if param.def() == owner => {
          let index = param.index();
          if self
            .builder
            .type_param(owner, index)
            .is_some_and(|param: WrittenParam| param.default.is_none())
          {
            missing.insert(index);
          }
        }
        Some(Shape::List(element)) => stack.push(element),
        Some(Shape::Named(_)) => stack.extend_from_slice(self.builder.ty_args(ty)),
        Some(Shape::Param(_) | Shape::Unresolved) | None => {}
      }
    }
    Ok(StillNamed { any, missing })
  }

  // ---- Where a default stands -------------------------------------------------------------------

  /// Where the default `written` stands, read as it is written.
  ///
  /// It reports nothing, so it may be asked before the walk reaches the default. A limit that keeps
  /// it from telling is told to whoever asks.
  fn standing(&mut self, written: Reading) -> Result<Standing, Stop> {
    // A form whose head names a type parameter is not read into, wherever it stands. In a tree that
    // holds none, a head's type is its occurrence's.
    if self.open_head_in(written.tree()) {
      return Ok(Standing::AtParameter);
    }
    self.stand(written, None)
  }

  /// Where the default `read` stands, no head of it naming a type parameter: it ends at the first
  /// node that stands at one, unless the paths that are the name of one where a type may stand are
  /// asked for, `names`, which then hold each.
  ///
  /// It reads each node against a type that may still be open, which `classify` keeps as written,
  /// and it alone does.
  fn stand(&mut self, read: Reading, mut names: Option<&mut Vec<u32>>) -> Result<Standing, Stop> {
    let (Some(tree), Some(ty)) = (self.raw_tree(read.read()), read.ty()) else {
      return Ok(Standing::Exempt);
    };
    // Under a closed type a path alone can name a type parameter.
    let paths = tree.leans && self.names_parameter_in(read.tree());
    let mut at_parameter = false;
    let mut empties = true;
    let mut stack: Vec<(u32, TyId)> = vec![(tree.root, ty)];
    while let Some((node, ty)) = stack.pop() {
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        continue;
      };
      empties = empties && !self.raw.in_block(node);
      let cell = if !paths && self.builder.ty_closed(ty) {
        Cell::Clear
      } else {
        self.cell(node, ty, read.read(), tree)?
      };
      match cell {
        Cell::AtParameter | Cell::Names => {
          let Some(names) = names.as_deref_mut() else {
            return Ok(Standing::AtParameter);
          };
          at_parameter = true;
          if let Cell::Names = cell {
            names.push(node);
          }
        }
        Cell::Clear => empties = false,
        Cell::Lone(element) => stack.push((node, element)),
        Cell::Under(types) => {
          let mut child = node.saturating_add(1);
          empties &= matches!(raw.kind, RawKind::List) || child >= raw.after;
          let mut odd = false;
          while child < raw.after {
            stack.push((child, if odd { types.value } else { types.key }));
            odd = !odd;
            let next = self
              .raw
              .nodes
              .get(child as usize)
              .map_or(raw.after, |held: &RawNode| held.after);
            if next <= child {
              break;
            }
            child = next;
          }
        }
      }
      // A lone value is read against the element once more, and what it holds then.
      if paths && !matches!(cell, Cell::Lone(_)) {
        self.stand_under(node, ty, read.read(), &mut stack)?;
      }
    }
    Ok(if at_parameter {
      Standing::AtParameter
    } else if empties {
      Standing::Empties
    } else {
      Standing::Exempt
    })
  }

  /// Pushes on `stack` what `node`, against `ty`, holds that is read against a type of its own:
  /// each field an object literal sets, against the field's, and the value a type is written
  /// before, against that type. A bare literal's member of a union is not known, and it is passed.
  fn stand_under(
    &mut self,
    node: u32,
    ty: TyId,
    read: TreeRead,
    stack: &mut Vec<(u32, TyId)>,
  ) -> Result<(), Stop> {
    let (first, ty) = match self.kind(node) {
      RawKind::Object(first) => (first, Some(ty)),
      RawKind::Typed(head) => {
        if let Some(ty) = self.head_ty(head, read)? {
          stack.push((node.saturating_add(1), ty));
        }
        return Ok(());
      }
      RawKind::TypedObject(row) => {
        let Some(&RawTypedObject { head, fields, .. }) = self.raw.typed_objects.get(row as usize)
        else {
          return Ok(());
        };
        (fields, self.head_ty(head, read)?)
      }
      _ => return Ok(()),
    };
    let Some(ty) = ty else {
      return Ok(());
    };
    let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
      return Ok(());
    };
    if !matches!(
      self.builder.def_kind(def),
      Some(DefKind::Object | DefKind::InputObject)
    ) {
      return Ok(());
    }
    // The bytes of the default pay for it, as where it is written.
    let fields = self.fields_unpaid(node, def, first).ok_or(Stop::Steps)?;
    for at in fields.start..fields.start.saturating_add(fields.len) {
      self.types.tick();
      let Some(set) = self.set_fields.get(at as usize).copied() else {
        break;
      };
      if let Some(ty) = self.under(set.field, Some(ObjEnv { ty, def }))?.ty {
        stack.push((set.node, ty));
      }
    }
    Ok(())
  }

  /// Where `node`, one of `tree`'s, as `read` reads it, stands against `ty`, no head at it naming a
  /// type parameter. A closed type is read into for a path alone, through lists, sets and maps
  /// here, and through objects and typed forms by [`stand_under`](Self::stand_under).
  fn cell(&mut self, node: u32, ty: TyId, read: TreeRead, tree: RawTree) -> Result<Cell, Stop> {
    let kind = self.kind(node);
    // Lowering refused it, and it fits whatever the type.
    if matches!(kind, RawKind::Refused) {
      return Ok(Cell::Clear);
    }
    if let Some(Shape::Named(def)) = self.builder.ty_shape(ty) {
      match self.builder.def_kind(def) {
        Some(DefKind::Union) => return self.union_cell(node, ty, read, tree),
        Some(DefKind::Interface) if self.path_argument(node, read).is_some() => {
          return Ok(Cell::Names);
        }
        _ => {}
      }
    }
    Ok(self.plain_cell(node, ty, tree))
  }

  /// Where `node`, one of `tree`'s, as `read` reads it, stands against `ty`, a union: `null` stands
  /// at no type parameter, and neither does what says its member, a type written before it or the
  /// name of a member as the union writes them, a type parameter that is one among them. Anything
  /// else does when a member names one. Under a closed union the name of a type parameter does too.
  fn union_cell(
    &mut self,
    node: u32,
    ty: TyId,
    read: TreeRead,
    tree: RawTree,
  ) -> Result<Cell, Stop> {
    let kind = self.kind(node);
    if matches!(kind, RawKind::Null) {
      return Ok(Cell::Clear);
    }
    let closed = self.builder.ty_closed(ty);
    let argument = self.path_argument(node, read);
    if closed {
      return Ok(if argument.is_some() {
        Cell::Names
      } else {
        Cell::Clear
      });
    }
    if self.closed_head(node).is_some() {
      return Ok(Cell::Clear);
    }
    let named = match (argument, kind) {
      (Some(argument), _) => Some(argument),
      (None, RawKind::Path(row)) if tree.leans => self
        .silent_type(row, tree)?
        .map(|named: NamedType| named.ty),
      _ => None,
    };
    if let Some(named) = named
      && !matches!(self.stands_in(named, ty)?, Stand::Nowhere)
    {
      return Ok(Cell::Clear);
    }
    if argument.is_some() {
      return Ok(Cell::Names);
    }
    let union = self.builder.intern_nullness(ty, false);
    let flat = self.flat(union)?;
    Ok(if self.types.flat_open(flat) {
      Cell::AtParameter
    } else {
      Cell::Clear
    })
  }

  /// Where `node`, one of `tree`'s, stands against `ty`, no union's type and no interface's whose
  /// value is the name of a type parameter, no head at it naming one: a closed type is clear of
  /// every one, but for what a list, a set or a map of it holds.
  fn plain_cell(&self, node: u32, ty: TyId, tree: RawTree) -> Cell {
    let kind = self.kind(node);
    let both = |element: TyId| {
      Cell::Under(MapTypes {
        key: element,
        value: element,
      })
    };
    let null = matches!(kind, RawKind::Null);
    let def = match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => def,
      Some(Shape::List(element)) => {
        return if matches!(kind, RawKind::List) {
          both(element)
        } else if null
          || matches!(
            self.closed_head(node),
            Some(head) if matches!(self.builder.ty_shape(head), Some(Shape::List(_)))
          )
        {
          Cell::Clear
        } else {
          Cell::Lone(element)
        };
      }
      Some(Shape::Param(_)) => return Cell::AtParameter,
      Some(Shape::Unresolved) | None => return Cell::Clear,
    };
    // `null` at a non-null type stands at no parameter, and each instantiation refuses it.
    if null {
      return Cell::Clear;
    }
    let base = self.plain_base(def, ty, tree.leans);
    match base {
      Some(Base::Set(element)) if matches!(kind, RawKind::Set) => return both(element),
      Some(Base::Map(types)) if matches!(kind, RawKind::Map) => return Cell::Under(types),
      _ => {}
    }
    if self.builder.ty_closed(ty) {
      return Cell::Clear;
    }
    let head = self.closed_head(node);
    let clear = match base {
      // It is written with a type of its own, which each instantiation compares.
      Some(Base::Set(_) | Base::Map(_)) => head.is_some(),
      // A custom scalar keeps whatever is written.
      Some(Base::Kept) => true,
      _ => {
        let interface = self.builder.def_kind(def) == Some(DefKind::Interface);
        match head.and_then(|head: TyId| self.builder.ty_shape(head)) {
          Some(Shape::Named(named)) => {
            named == def || (interface && self.builder.def_kind(named) == Some(DefKind::Object))
          }
          // It writes nothing, and is that type's own default.
          _ => interface && tree.leans && self.names_object(kind, tree),
        }
      }
    };
    if clear {
      Cell::Clear
    } else {
      Cell::AtParameter
    }
  }

  /// The type written before `node`, a typed form whose head is a type that names no type
  /// parameter.
  fn closed_head(&self, node: u32) -> Option<TyId> {
    let head = match self.kind(node) {
      RawKind::Typed(head) => head,
      RawKind::TypedObject(row) => {
        let &RawTypedObject { head, .. } = self.raw.typed_objects.get(row as usize)?;
        head
      }
      _ => return None,
    };
    self
      .written_head(head)
      .filter(|&ty: &TyId| self.builder.ty_closed(ty))
      .filter(|&ty: &TyId| !matches!(self.builder.ty_shape(ty), Some(Shape::Unresolved) | None))
  }

  /// Whether `kind`, a node of `tree`, is a path that names an object type, or an alias of one:
  /// asked in silence, and by the definition alone.
  fn names_object(&self, kind: RawKind, tree: RawTree) -> bool {
    let RawKind::Path(row) = kind else {
      return false;
    };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return false;
    };
    // Lowering reported a root it does not know.
    if path.written.is_none() {
      return false;
    }
    let Resolved::Def(def) = self.type_in_silence(path, tree) else {
      return false;
    };
    let named = if self.builder.def_kind(def) == Some(DefKind::Alias) {
      // Its aliased type's own, whatever aliases that goes through.
      self
        .builder
        .def_aliased(def)
        .and_then(|aliased| self.builder.occurrence(aliased))
        .and_then(|occurrence| occurrence.ty)
        .and_then(|ty: TyId| match self.builder.ty_shape(ty) {
          Some(Shape::Named(def)) => Some(def),
          _ => None,
        })
    } else {
      Some(def)
    };
    named.is_some_and(|def: DefId| self.builder.def_kind(def) == Some(DefKind::Object))
  }

  // ---- The judging ------------------------------------------------------------------------------

  /// Judges each listed default as its definition does, once the walk has ended and before any
  /// instantiation is judged: nothing is kept in the model.
  pub(super) fn judge_generic_defaults(&mut self) {
    for row in 0..self.generic_defaults.list.len() {
      let Some(GenericDefault { written, owner, .. }) =
        self.generic_defaults.list.get(row).copied()
      else {
        break;
      };
      let Some(Known { under, .. }) = self.known_default(written.tree()) else {
        continue;
      };
      let at = self.root_location(written.tree());
      match under {
        UnderDefaults::Nothing => {}
        UnderDefaults::Open => self.report_parameter_typed(at, owner, written.tree()),
        UnderDefaults::Judged(reading) => self.judge_as_definition(at, reading),
        UnderDefaults::Stopped(stop) => self.report_unjudged(at, stop),
      }
    }
  }

  /// Judges `reading`, a default as its own definition reads it, and reports at `at`, the default,
  /// what does not fit, or the limit that stopped its count.
  fn judge_as_definition(&mut self, at: Location, reading: Reading) {
    match self.count(FrameKey::Default(reading), true) {
      Count::Rows(_) | Count::Poisoned | Count::Counting => {
        if self.unfit.contains(&reading) {
          self.report_under_defaults(at, reading);
          // What an instantiation derives reads the counts beneath this one, and each mistake is
          // said once.
          self.claim_beneath(reading);
        }
      }
      Count::Past => self.report_unjudged(at, Stop::Steps),
      Count::PastExpr => {
        let max = self.expr_steps.max();
        let message = Message {
          text: format!(
            "this default could not be checked under the default type arguments within \
             `Limits::max_expression_steps`, {max}, the steps evaluating constant expressions may \
             take"
          ),
          help: Cow::Borrowed("raise the limit with `Limits::with_max_expression_steps`"),
        };
        self.report_limit(at, Spent::ExpressionSteps, message);
      }
      Count::Unbuilt(limit) => self.report_unjudged(at, Stop::Built(limit)),
    }
  }

  /// Reports at `at`, a default, that `stop` kept it from being judged under its definition's
  /// default type arguments.
  fn report_unjudged(&mut self, at: Location, stop: Stop) {
    let message = match stop {
      Stop::Steps => Message {
        text: format!(
          "this default could not be checked under the default type arguments within \
           `Limits::max_value_steps`, {}, the steps the analysis may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      Stop::Built(_) => self.stopped(stop, "this default takes"),
    };
    self.limit(at, stop, message);
  }

  /// Reports at `at`, the default `tree` of `owner`, that it depends on type parameters that have
  /// no default type, each labelled.
  fn report_parameter_typed(&mut self, at: Location, owner: DefId, tree: u32) {
    let kind = DiagnosticKind::ParameterTypedDefault;
    let of = Excerpt(self.builder.def_name(owner));
    let params: Vec<WrittenParam> = self
      .generic_defaults
      .missing
      .get(&tree)
      .into_iter()
      .flatten()
      .filter_map(|&index: &u32| self.builder.type_param(owner, index))
      .collect();
    let message = match params.as_slice() {
      [param] => format!(
        "this default depends on the type parameter `{}` of `{of}`, which has no default type",
        Excerpt(self.builder.spelling(param.name))
      ),
      _ => format!("this default depends on type parameters of `{of}` that have no default type"),
    };
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title())
      .help(
        "give each of them a default type, as `<T = i32>` does, or remove the default: it is \
         checked under them where it is written",
      );
    for param in &params {
      if !param.at.is_entire() {
        report = report.label(param.at, "this type parameter has no default type");
      }
    }
    self.reporter.report(report.build());
  }

  /// Reports at `at`, a default, that it does not fit as its own definition reads it, `reading`:
  /// with the site's code, or as `missing-default` when that is why.
  fn report_under_defaults(&mut self, at: Location, reading: Reading) {
    if self.report_own_missing(at, "under the default type arguments, this value", reading) {
      return;
    }
    let Some(RawTree { root, source, .. }) = self.raw_tree(reading.read()) else {
      return;
    };
    let Some(node) = self.raw.nodes.get(root as usize).copied() else {
      return;
    };
    let message: String = format!(
      "under the default type arguments, `{}` does not fit `{}`, the type it takes",
      Excerpt(self.raw.text(source, node.span)),
      self.expected_name(reading.ty())
    );
    let (code, label) = Site::Default.refusal();
    let mut report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(label);
    if let Some(help) = self.suffixed_mismatch_help(reading) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }
}
