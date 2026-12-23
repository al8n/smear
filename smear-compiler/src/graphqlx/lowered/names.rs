//! What each type that the roots reach is called in GraphQL, and in which order they stand.
//!
//! A name is put together from the names of a type's parts, so the names of all rows are made in
//! one loop upwards. A name that a lowering makes is bounded, since that of `Pair<T, T>` in itself
//! doubles at each step: its length is summed before it is written, and a row whose name would be
//! longer has none, nor has any made of it. That is an error where such a row is a type of the
//! schema, and nothing where it is an argument alone that no name shows.
//!
//! The types stand in the order of their definitions, the instantiations of one by their names, so
//! that neither the order of a program's files nor that in which the roots reach them says
//! anything. A union is followed by the wrappers of its members and by its input form. The entries
//! of maps come after all definitions, and the scalars that GraphQL has none of come last.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet, btree_map::Entry as Slot},
  format,
  string::{String, ToString},
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostics, Excerpt},
  id::{DefId, MemberId, TypeExprId},
  model::{Def, DefKind, Model, Primitive, TypeParamRef},
};

use super::{
  NamePart, NoKey, Side,
  closed::{Arg, Closed, ClosedType, Closer, Head, Passed, RowId, Rows},
  graphql_scalar, instance_name, list_name, member_key,
  reports::Reports,
  walk::{Declared, FlatMember, Held, MapEntry, Node, Reached, RootType, Use},
};

/// How many octets a name that a lowering makes has at most: what the name of a file may have,
/// which tools that write one for each type give it.
const LONGEST: usize = 255;

/// The scalars that GraphQL specifies. A schema has them whether or not it uses them, so no other
/// type of it has one of these names.
const SPECIFIED: [&str; 5] = ["Int", "Float", "String", "Boolean", "ID"];

/// What one type of the schema is.
#[derive(Clone, Copy)]
pub(super) enum Of {
  /// A definition with its arguments.
  Type(RowId),
  /// The input form of a union.
  Input(RowId),
  /// The object around a member of a union.
  Wrapper {
    /// The union that writes the member.
    union: RowId,
    /// The member.
    member: TypeExprId,
    /// The member's type.
    value: RowId,
  },
  /// An entry of a map.
  Entry(MapEntry),
  /// A scalar that GraphQL has none of.
  Scalar(DefId),
}

/// One type of the schema.
pub(super) struct Type<'a> {
  /// What GraphQL calls it.
  pub(super) name: Cow<'a, str>,
  /// Where it comes from.
  pub(super) at: Location,
  /// What it is.
  pub(super) of: Of,
}

/// What GraphQL calls a type at the positions of one side.
#[derive(Clone, Copy)]
pub(super) enum Called {
  /// As the type of this place in the list is called.
  Type(usize),
  /// By the name of one of GraphQL's own scalars.
  Specified(&'static str),
}

/// A closed type on one side.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Position {
  /// The type.
  pub(super) ty: RowId,
  /// The side.
  pub(super) side: Side,
}

/// A member of a union as one closed union has it, by which its wrapper and its field are known.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Around {
  /// The union that writes the member.
  pub(super) union: RowId,
  /// The member.
  pub(super) member: TypeExprId,
}

/// The types of a schema, named and in order.
pub(super) struct Named<'a> {
  /// The closed types.
  pub(super) closed: Closed,
  /// Every type.
  pub(super) types: Vec<Type<'a>>,
  /// The places of the types, by their names.
  pub(super) by_name: Vec<usize>,
  /// What each reached type is called where it stands.
  pub(super) called: BTreeMap<Position, Called>,
  /// The place of each wrapper.
  pub(super) wrappers: BTreeMap<Around, usize>,
  /// The members of each reached union, each type once and none an interface.
  pub(super) members: BTreeMap<RowId, Vec<FlatMember>>,
  /// The ways to those members, as [`FlatMember::way`] says.
  pub(super) ways: Vec<u32>,
  /// What the field of each member is called in the input form of a union that has it.
  pub(super) keys: BTreeMap<Around, String>,
  /// Whether each field, argument and input field of these types is left out.
  pub(super) left_out: BTreeMap<MemberId, bool>,
  /// The type of each field, argument and input field of these types.
  pub(super) uses: BTreeMap<Held, Use>,
  /// The interfaces that each of these types declares.
  pub(super) implements: BTreeMap<RowId, Vec<Declared>>,
  /// The roots, by operation: query, mutation and subscription.
  pub(super) roots: [Option<RootType>; 3],
  /// What each row is called as a part of a name; `None` for a name that is too long.
  pub(super) parts: Vec<Option<Cow<'a, str>>>,
}

/// Where a closed type was reached first on each side.
#[derive(Clone, Copy, Default)]
struct Reach {
  /// The node on the output side.
  output: Option<usize>,
  /// The node on the input side.
  input: Option<usize>,
}

impl Reach {
  /// The node that was entered first.
  fn first(self) -> Option<usize> {
    match (self.output, self.input) {
      (Some(output), Some(input)) => Some(output.min(input)),
      (output, input) => output.or(input),
    }
  }
}

/// What gives the types their names.
struct Namer<'a> {
  /// The model.
  model: &'a Model,
  /// The closed types.
  closer: Closer<'a>,
  /// What each row is called as a part of a name; `None` for a name that is too long.
  parts: Vec<Option<Cow<'a, str>>>,
  /// The nodes, in the order they were entered.
  nodes: Vec<Node>,
  /// The types named so far.
  types: Vec<Type<'a>>,
  /// What each reached type is called.
  called: BTreeMap<Position, Called>,
  /// The place of each wrapper.
  wrappers: BTreeMap<Around, usize>,
  /// What the field of each member is called.
  keys: BTreeMap<Around, String>,
  /// The reports.
  reports: Reports,
}

/// Names what `reached` holds of `model`, keeping `ceiling` reports. `Err` with what was refused.
pub(super) fn name<'a>(
  model: &'a Model,
  reached: Reached<'a>,
  ceiling: usize,
) -> Result<Named<'a>, Diagnostics> {
  let Reached {
    closer,
    nodes,
    asked,
    implementing,
    flat,
    ways,
    wrapped,
    entries,
    uses,
    implements,
    roots,
    required: _,
  } = reached;
  let mut namer = Namer {
    model,
    parts: parts(model, closer.rows()),
    closer,
    nodes,
    types: Vec::new(),
    called: BTreeMap::new(),
    wrappers: BTreeMap::new(),
    keys: BTreeMap::new(),
    reports: Reports::new(ceiling),
  };
  let members = match namer.members(flat, &implementing) {
    Ok(members) => members,
    Err(over) => {
      namer.reports.passed(over, namer.closer.max());
      BTreeMap::new()
    }
  };
  namer.definitions(&wrapped, &members);
  namer.entries(&entries);
  namer.scalars();
  let by_name = namer.claim();
  let Namer {
    closer,
    parts,
    types,
    called,
    wrappers,
    keys,
    reports,
    ..
  } = namer;
  reports.finish()?;
  Ok(Named {
    closed: closer.finish(),
    types,
    by_name,
    called,
    wrappers,
    members,
    ways,
    keys,
    left_out: asked,
    uses,
    implements,
    roots,
    parts,
  })
}

/// The name of GraphQL's own scalar that `def` is in GraphQL, whichever its name in GraphQLx is:
/// `Int` for `u16`. `None` for one that GraphQL has none of, and for what is no scalar of the
/// language.
fn specified(def: Def<'_>) -> Option<&'static str> {
  if let Some(name) = graphql_scalar(def) {
    return Some(name);
  }
  match def.intrinsic()? {
    Primitive::Bool => Some("Boolean"),
    Primitive::Char => Some("String"),
    Primitive::F32 | Primitive::F64 => Some("Float"),
    // `Int` holds what `i32` does.
    Primitive::Int(int) => {
      let widest = if int.is_signed() { 32 } else { 31 };
      (int.width() <= widest).then_some("Int")
    }
  }
}

/// Whether `def` is a scalar of the language that GraphQL has none of: a wide integer, or `bytes`.
fn is_made_up(model: &Model, def: Def<'_>) -> bool {
  specified(def).is_none() && (def.intrinsic().is_some() || def.id() == model.builtins().bytes())
}

/// `name` with a capital letter first.
fn capital(name: &str) -> String {
  let mut letters = name.chars();
  let mut out = String::with_capacity(name.len());
  out.extend(letters.next().map(|first: char| first.to_ascii_uppercase()));
  out.push_str(letters.as_str());
  out
}

/// The names of `texts` one behind another, unless that is longer than a made name may be.
fn joined(texts: &[&str]) -> Option<String> {
  let len: usize = texts.iter().map(|text: &&str| text.len()).sum();
  (len <= LONGEST).then(|| texts.concat())
}

/// What each of `rows` is called as a part of a name.
fn parts<'a>(model: &'a Model, rows: &Rows) -> Vec<Option<Cow<'a, str>>> {
  let mut names: Vec<Option<Cow<'a, str>>> = Vec::new();
  for row in rows.all() {
    let name = part(model, rows, &names, row);
    names.push(name);
  }
  names
}

/// What `row` is called as a part of a name, `names` being what the rows below it are.
fn part<'a>(
  model: &'a Model,
  rows: &Rows,
  names: &[Option<Cow<'a, str>>],
  row: RowId,
) -> Option<Cow<'a, str>> {
  let args = rows.args(row);
  let definition = match rows.head(row) {
    Head::List => "",
    Head::Def(def) => {
      let of = model.def(def);
      if args.is_empty() {
        return Some(match graphql_scalar(of) {
          Some(scalar) => Cow::Borrowed(scalar),
          None if of.intrinsic().is_some() || def == model.builtins().bytes() => {
            Cow::Owned(capital(of.name()))
          }
          None => Cow::Borrowed(of.name()),
        });
      }
      of.name()
    }
  };
  let mut left = LONGEST.checked_sub(definition.len())?;
  let mut parts: Vec<NamePart<'_>> = Vec::new();
  for arg in args {
    let part = NamePart::new(names.get(arg.ty.index())?.as_deref()?).with_non_null(arg.non_null);
    left = left.checked_sub(part.len())?;
    parts.push(part);
  }
  let name = match (rows.head(row), parts.first()) {
    (Head::List, Some(&element)) => {
      left.checked_sub("List".len())?;
      list_name(element)
    }
    _ => instance_name(definition, parts),
  };
  Some(Cow::Owned(name))
}

impl<'a> Namer<'a> {
  /// What `row` is called as a part of a name.
  fn part(&self, row: RowId) -> Option<&Cow<'a, str>> {
    self.parts.get(row.index())?.as_ref()
  }

  /// The members of each union of `flat`: an interface among them stands for the objects that
  /// `implementing` holds under it, by their definitions and then their names, and a type that
  /// comes twice is kept at its first place. `Err` with where the budget was passed.
  fn members(
    &mut self,
    flat: BTreeMap<RowId, Vec<FlatMember>>,
    implementing: &BTreeMap<RowId, BTreeSet<RowId>>,
  ) -> Result<BTreeMap<RowId, Vec<FlatMember>>, Location> {
    let model: &'a Model = self.model;
    // The objects of each interface that a union has for a member, in order.
    let mut sorted: BTreeMap<RowId, Vec<RowId>> = BTreeMap::new();
    let mut found: BTreeMap<RowId, Vec<FlatMember>> = BTreeMap::new();
    for (union, members) in flat {
      let mut met: BTreeSet<RowId> = BTreeSet::new();
      let mut kept: Vec<FlatMember> = Vec::new();
      for member in members {
        let kind = self
          .closer
          .rows()
          .def(member.ty)
          .map(|def: DefId| model.def(def).kind());
        if kind != Some(DefKind::Interface) {
          if met.insert(member.ty) {
            kept.push(member);
          }
          continue;
        }
        if let Slot::Vacant(slot) = sorted.entry(member.ty) {
          let mut objects: Vec<RowId> = implementing
            .get(&member.ty)
            .into_iter()
            .flatten()
            .copied()
            .collect();
          let (rows, parts) = (self.closer.rows(), &self.parts);
          objects.sort_by_key(|object: &RowId| {
            (
              rows.def(*object),
              parts.get(object.index()).and_then(Option::as_deref),
            )
          });
          slot.insert(objects);
        }
        for &ty in sorted.get(&member.ty).into_iter().flatten() {
          if let Err(Passed) = self.closer.charge(1) {
            return Err(model.type_expr(member.at).location());
          }
          if met.insert(ty) {
            kept.push(FlatMember { ty, ..member });
          }
        }
      }
      found.insert(union, kept);
    }
    Ok(found)
  }

  /// Adds the types that are definitions, with what a union has beside it: `wrapped` holds the
  /// members that need a wrapper, and `members` those of each union.
  fn definitions(
    &mut self,
    wrapped: &BTreeMap<RowId, BTreeMap<TypeExprId, RowId>>,
    members: &BTreeMap<RowId, Vec<FlatMember>>,
  ) {
    let model: &'a Model = self.model;
    let mut found: BTreeMap<DefId, BTreeMap<RowId, Reach>> = BTreeMap::new();
    for (at, node) in self.nodes.iter().enumerate() {
      let Some(def) = self.closer.rows().def(node.ty) else {
        continue;
      };
      let of = model.def(def);
      if of.collection().is_some()
        || def == model.builtins().non_zero()
        || specified(of).is_some()
        || is_made_up(model, of)
      {
        continue;
      }
      let reach = found.entry(def).or_default().entry(node.ty).or_default();
      match node.side {
        Side::Output => reach.output = Some(at),
        Side::Input => reach.input = Some(at),
      }
    }
    // A union that is only a member of another is no type of the schema, and its wrappers are.
    for &union in wrapped.keys() {
      if let Some(def) = self.closer.rows().def(union) {
        found.entry(def).or_default().entry(union).or_default();
      }
    }
    for (def, rows) in found {
      let mut rows: Vec<(RowId, Reach)> = rows.into_iter().collect();
      rows.sort_by(|a: &(RowId, Reach), b: &(RowId, Reach)| {
        self.part(a.0).cmp(&self.part(b.0)).then(a.0.cmp(&b.0))
      });
      let union = model.def(def).kind() == DefKind::Union;
      for (row, reach) in rows {
        if union {
          self.union(def, row, reach, wrapped.get(&row));
          if reach.input.is_some() {
            self.fields(
              row,
              members.get(&row).map(Vec::as_slice).unwrap_or_default(),
            );
          }
        } else if let Some(at) = reach.first() {
          let at = self.location(row, at);
          if let Some(name) = self.part(row).cloned() {
            let place = self.push(name, at, Of::Type(row));
            self.call(row, reach, place);
          } else {
            self.too_long(at, Of::Type(row));
          }
        }
      }
    }
  }

  /// Adds the union `row`, of `def`: its output form, the wrappers of its own members, and its
  /// input form, each when it was reached.
  fn union(
    &mut self,
    def: DefId,
    row: RowId,
    reach: Reach,
    wrapped: Option<&BTreeMap<TypeExprId, RowId>>,
  ) {
    let model: &'a Model = self.model;
    let Some(name) = self.part(row).cloned() else {
      let at = match (reach.first(), wrapped.and_then(BTreeMap::first_key_value)) {
        (Some(at), _) => self.location(row, at),
        (None, Some((&member, _))) => model.type_expr(member).location(),
        (None, None) => return,
      };
      self.too_long(at, Of::Type(row));
      return;
    };
    if let Some(at) = reach.output {
      let at = self.location(row, at);
      let place = self.push(name.clone(), at, Of::Type(row));
      self.called.insert(
        Position {
          ty: row,
          side: Side::Output,
        },
        Called::Type(place),
      );
    }
    if let Some(wrapped) = wrapped {
      for &member in model.def(def).union_members() {
        if let Some(&value) = wrapped.get(&member) {
          self.wrapper(&name, row, member, value);
        }
      }
    }
    if let Some(at) = reach.input {
      let at = self.location(row, at);
      let (name, of) = if self.closer.side_of(row) == Side::Input {
        (Some(name), Of::Type(row))
      } else {
        (joined(&[&name, "Input"]).map(Cow::Owned), Of::Input(row))
      };
      let Some(name) = name else {
        self.too_long(at, of);
        return;
      };
      let place = self.push(name, at, of);
      self.called.insert(
        Position {
          ty: row,
          side: Side::Input,
        },
        Called::Type(place),
      );
    }
  }

  /// The key of `member`, a member that the union `union` writes.
  fn key(&self, union: RowId, member: TypeExprId) -> Result<String, NoKey> {
    let (rows, parts) = (self.closer.rows(), &self.parts);
    member_key(
      self.model,
      member,
      // A type parameter is called as its argument is.
      |param: TypeParamRef| {
        let arg = rows.args(union).get(param.index() as usize)?;
        parts.get(arg.ty.index())?.as_deref()
      },
      LONGEST,
    )
  }

  /// Names the fields of the input form of `union`, one for each of `members`: no two of them may
  /// have one name.
  fn fields(&mut self, union: RowId, members: &[FlatMember]) {
    let model: &'a Model = self.model;
    let mut met: BTreeMap<String, FlatMember> = BTreeMap::new();
    for &member in members {
      let at = model.type_expr(member.at).location();
      let key = match self.key(member.union, member.at) {
        Ok(key) => key,
        Err(why) => {
          self.no_field(union, member, at, why);
          continue;
        }
      };
      let first = match met.entry(key.clone()) {
        Slot::Vacant(slot) => {
          slot.insert(member);
          let around = Around {
            union: member.union,
            member: member.at,
          };
          self.keys.insert(around, key);
          continue;
        }
        Slot::Occupied(slot) => *slot.get(),
      };
      let Some(report) = self.reports.start(DiagnosticKind::LoweredNameCollision, at) else {
        continue;
      };
      let message = format!(
        "the members `{}` and `{}` of `{}` are both the field `{}` where an input holds it",
        Excerpt(self.path(first.ty).as_bytes()),
        Excerpt(self.path(member.ty).as_bytes()),
        Excerpt(self.path(union).as_bytes()),
        Excerpt(key.as_bytes())
      );
      self.reports.keep(
        report
          .message(message)
          .label(
            model.type_expr(first.at).location(),
            "the other member is here",
          )
          .help("write one of them by a type alias, whose name its field then has"),
      );
    }
  }

  /// Reports that the field of `member`, which stands at `at`, has no name in the input form of
  /// `union`.
  fn no_field(&mut self, union: RowId, member: FlatMember, at: Location, why: NoKey) {
    let Some(report) = self.reports.start(DiagnosticKind::InvalidGraphqlName, at) else {
      return;
    };
    let field = format!(
      "the field of the member `{}` of `{}`",
      Excerpt(self.text(member.ty).as_bytes()),
      Excerpt(self.path(union).as_bytes())
    );
    let message = match why {
      NoKey::NoName => {
        format!("{field} has no name: that of the member gives none that GraphQL can have")
      }
      NoKey::TooLong => {
        format!("the name that is made for {field} is longer than {LONGEST} octets")
      }
    };
    self.reports.keep(
      report
        .message(message)
        .help("write the member by a type alias, whose name it then has, as in `type First = _1`"),
    );
  }

  /// Adds the wrapper of `member`, a member of the union `union`, which is called `name`, around
  /// `value`.
  fn wrapper(&mut self, name: &str, union: RowId, member: TypeExprId, value: RowId) {
    let at = self.model.type_expr(member).location();
    let of = Of::Wrapper {
      union,
      member,
      value,
    };
    match self.key(union, member) {
      Ok(key) => match joined(&[name, &capital(&key)]) {
        Some(name) => {
          let place = self.push(Cow::Owned(name), at, of);
          self.wrappers.insert(Around { union, member }, place);
        }
        None => self.too_long(at, of),
      },
      Err(NoKey::TooLong) => self.too_long(at, of),
      Err(NoKey::NoName) => {
        let Some(report) = self.reports.start(DiagnosticKind::InvalidGraphqlName, at) else {
          return;
        };
        let what = self.what(of);
        self.reports.keep(
          report
            .message(format!(
              "{what} has no name: that of the member is none that GraphQL can add to a name"
            ))
            .help(
              "write the member by a type alias, whose name it then has, as in \
               `type First = _1`",
            ),
        );
      }
    }
  }

  /// Adds the entries of maps, by their names.
  fn entries(&mut self, entries: &BTreeMap<MapEntry, Location>) {
    let mut named: Vec<(String, MapEntry, Location)> = Vec::new();
    for (&entry, &at) in entries {
      match self.entry_name(entry) {
        Some(name) => named.push((name, entry, at)),
        None => self.too_long(at, Of::Entry(entry)),
      }
    }
    named.sort_by(
      |a: &(String, MapEntry, Location), b: &(String, MapEntry, Location)| {
        a.0.cmp(&b.0).then(a.1.cmp(&b.1))
      },
    );
    let mut places: BTreeMap<MapEntry, usize> = BTreeMap::new();
    for (name, entry, at) in named {
      let place = self.push(Cow::Owned(name), at, Of::Entry(entry));
      places.insert(entry, place);
    }
    for node in &self.nodes {
      if let Some(entry) = MapEntry::of(self.model, self.closer.rows(), node.ty, node.side)
        && let Some(&place) = places.get(&entry)
      {
        self.called.insert(
          Position {
            ty: node.ty,
            side: node.side,
          },
          Called::Type(place),
        );
      }
    }
  }

  /// The name of `entry`: its key's, its value's, and what it is.
  fn entry_name(&self, entry: MapEntry) -> Option<String> {
    let MapEntry { key, value, side } = entry;
    joined(&[
      self.part(key)?,
      self.part(value.ty)?,
      if value.non_null { "NonNull" } else { "" },
      match side {
        Side::Output => "Entry",
        Side::Input => "EntryInput",
      },
    ])
  }

  /// Adds the scalars that GraphQL has none of, by their names, and says what the others are
  /// called.
  fn scalars(&mut self) {
    let model: &'a Model = self.model;
    let mut made: BTreeMap<Cow<'a, str>, (DefId, Location)> = BTreeMap::new();
    let mut at_them: Vec<(Position, Cow<'a, str>)> = Vec::new();
    for node in &self.nodes {
      let Some(def) = self.closer.rows().def(node.ty) else {
        continue;
      };
      let of = model.def(def);
      let position = Position {
        ty: node.ty,
        side: node.side,
      };
      if let Some(scalar) = specified(of) {
        self.called.insert(position, Called::Specified(scalar));
      } else if is_made_up(model, of)
        && let Some(name) = self.part(node.ty)
      {
        made.entry(name.clone()).or_insert((def, node.lead.at));
        at_them.push((position, name.clone()));
      }
    }
    let mut places: BTreeMap<Cow<'a, str>, usize> = BTreeMap::new();
    for (name, (def, at)) in made {
      let place = self.push(name.clone(), at, Of::Scalar(def));
      places.insert(name, place);
    }
    for (position, name) in at_them {
      if let Some(&place) = places.get(&name) {
        self.called.insert(position, Called::Type(place));
      }
    }
  }

  /// Gives each name to the first type that has it, and reports each other. Answers the places of
  /// the types by their names.
  fn claim(&mut self) -> Vec<usize> {
    let types = core::mem::take(&mut self.types);
    // `None` for GraphQL's own scalars.
    let mut claimed: BTreeMap<&str, Option<usize>> =
      SPECIFIED.iter().map(|name: &&str| (*name, None)).collect();
    for (at, ty) in types.iter().enumerate() {
      let earlier = match claimed.entry(&ty.name) {
        Slot::Vacant(slot) => {
          slot.insert(Some(at));
          continue;
        }
        Slot::Occupied(slot) => slot.get().and_then(|earlier: usize| types.get(earlier)),
      };
      let Some(mut report) = self
        .reports
        .start(DiagnosticKind::LoweredNameCollision, ty.at)
      else {
        continue;
      };
      let later = self.what(ty.of);
      let name = Excerpt(ty.name.as_bytes());
      report = match earlier {
        Some(earlier) => report
          .message(format!(
            "{later} and {} are both `{name}` in GraphQL",
            self.what(earlier.of)
          ))
          .label(earlier.at, "the other is here"),
        None => report.message(format!(
          "{later} and GraphQL's own `{name}` are both `{name}` in GraphQL"
        )),
      };
      self
        .reports
        .keep(report.help("rename one of the two: a GraphQL schema has one type of a name"));
    }
    let by_name = claimed.into_values().flatten().collect();
    self.types = types;
    by_name
  }

  /// Adds a type, and answers its place.
  fn push(&mut self, name: Cow<'a, str>, at: Location, of: Of) -> usize {
    let place = self.types.len();
    self.types.push(Type { name, at, of });
    place
  }

  /// Says that `ty` is the type at `place` on each side that `reach` has.
  fn call(&mut self, ty: RowId, reach: Reach, place: usize) {
    for (side, node) in [(Side::Output, reach.output), (Side::Input, reach.input)] {
      if node.is_some() {
        self
          .called
          .insert(Position { ty, side }, Called::Type(place));
      }
    }
  }

  /// Where the type `row`, which the node at `node` is of, comes from: its definition when it has
  /// no arguments, and else the occurrence that reached it first.
  fn location(&self, row: RowId, node: usize) -> Location {
    match self.closer.rows().def(row) {
      Some(def) if self.closer.rows().args(row).is_empty() => self.model.def(def).location(),
      _ => self.nodes[node].lead.at,
    }
  }

  /// Reports that the name of `of`, a type of the schema at `at`, would be too long.
  fn too_long(&mut self, at: Location, of: Of) {
    let Some(report) = self.reports.start(DiagnosticKind::InvalidGraphqlName, at) else {
      return;
    };
    let what = self.what(of);
    self.reports.keep(
      report
        .message(format!(
          "the name that is made for {what} is longer than {LONGEST} octets"
        ))
        .help("hold what it is made of in a definition of its own, which has a name of its own"),
    );
  }

  /// What `of` is, for a message.
  fn what(&self, of: Of) -> String {
    match of {
      Of::Type(row) => format!("`{}`", Excerpt(self.path(row).as_bytes())),
      Of::Input(row) => format!("the input form of `{}`", Excerpt(self.path(row).as_bytes())),
      Of::Wrapper { union, value, .. } => format!(
        "the object around the member `{}` of `{}`",
        Excerpt(self.text(value).as_bytes()),
        Excerpt(self.path(union).as_bytes())
      ),
      Of::Entry(MapEntry { key, value, .. }) => format!(
        "an entry of a map from `{}` to `{}{}`",
        Excerpt(self.text(key).as_bytes()),
        Excerpt(self.text(value.ty).as_bytes()),
        if value.non_null { "!" } else { "" }
      ),
      Of::Scalar(def) => format!("`{}`", Excerpt(self.model.def(def).name().as_bytes())),
    }
  }

  /// `row` as GraphQLx writes it.
  fn text(&self, row: RowId) -> String {
    ClosedType::new(self.model, self.closer.rows(), row).to_string()
  }

  /// `row` as GraphQLx writes it, behind the way to its definition: `geo::Point`, and for a
  /// definition of another package than the root its canonical name.
  fn path(&self, row: RowId) -> String {
    let text = self.text(row);
    let Some(def) = self.closer.rows().def(row) else {
      return text;
    };
    let canonical = self.model.canonical_name(def).to_string();
    let root = format!(
      "^::{}::",
      self.model.package(self.model.root_package()).name()
    );
    let path = canonical.strip_prefix(&root).unwrap_or(&canonical);
    let way = path
      .strip_suffix(self.model.def(def).name())
      .unwrap_or_default();
    format!("{way}{text}")
  }
}

impl MapEntry {
  /// The entry of `ty` on `side`, when it is a map.
  pub(super) fn of(model: &Model, rows: &Rows, ty: RowId, side: Side) -> Option<Self> {
    let def = rows.def(ty)?;
    if !model.def(def).collection()?.is_map() {
      return None;
    }
    let &[Arg { ty: key, .. }, value] = rows.args(ty) else {
      return None;
    };
    Some(Self { key, value, side })
  }
}
