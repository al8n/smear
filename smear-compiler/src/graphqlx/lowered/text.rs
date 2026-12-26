//! The lowered schema as the text of a GraphQL schema, in the form that `printSchema` of
//! graphql-js gives one, and where in GraphQLx each word of it comes from.
//!
//! It asks what the walk and the naming found, and reads no type under arguments itself. Every
//! piece is counted before it is added, so the text never passes its bound, and no more of the
//! model is read for it than what it writes, but for members that are left out and the fields that
//! a default does not write. The defaults are written in `values`, by the same writer.

use std::{
  collections::BTreeMap,
  format,
  string::{String, ToString},
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::{
  graphqlx::{
    code::DiagnosticKind,
    diagnostic::Diagnostics,
    id::{ApplicationId, DefId, IdRange, MemberId},
    model::{
      Application, ApplicationArgument, Collection, Def, DefKind, Description, IntPrimitive,
      Member, Model, Primitive, Resolution, ValueKind,
    },
  },
  kernel::escape::escape,
};

use super::{
  Lowered, Side,
  closed::{Arg, Head, RowId},
  names::{Called, Of, Position},
  reports::Reports,
  values::Defaults,
  walk::{FlatMember, Held, RootType},
};

/// The reason that GraphQL gives an element that is deprecated and says none.
const NO_REASON: &str = "No longer supported";

/// The longest description, in characters, that a block string holds on one line.
const ONE_LINE: usize = 70;

/// The bits of the widest unsigned integer whose every value a double holds exactly, which the
/// wire then has as a number.
const UNSIGNED_NUMBER: u32 = 53;

/// The same of a signed one.
const SIGNED_NUMBER: u32 = 54;

/// The names that GraphQL gives the roots of an operation each when nothing says otherwise.
const ROOTS: [(&str, &str); 3] = [
  ("query", "Query"),
  ("mutation", "Mutation"),
  ("subscription", "Subscription"),
];

/// A place in the text, and where in GraphQLx what begins there comes from.
#[derive(Clone, Copy)]
pub(super) struct Mark {
  /// The octet of the text.
  pub(super) offset: usize,
  /// The source.
  pub(super) at: Location,
}

/// The text of a schema.
pub(super) struct Text {
  /// The text.
  pub(super) sdl: String,
  /// The places of its words, by their offsets.
  pub(super) marks: Vec<Mark>,
}

/// The limit was passed: no more is written.
pub(super) struct Full;

/// Whether a piece was written.
pub(super) type Written = Result<(), Full>;

/// How many lookups the writer made of directive applications and of a literal's fields and enum
/// values.
#[cfg(test)]
#[derive(Debug, Default, Clone, Copy)]
pub(super) struct Work {
  /// Directive applications inspected while searching for `@oneOf`, `@specifiedBy` or
  /// `@deprecated`.
  pub(super) applications: u64,
  /// Name comparisons made while indexing and searching input object fields and enum values.
  pub(super) member_comparisons: u64,
  /// Custom-scalar literals parsed while lowering defaults.
  pub(super) literal_parses: u64,
}

/// What the first application of a directive says for one string argument.
#[derive(Clone, Copy)]
enum Applied<'a> {
  /// The directive is not applied.
  NotApplied,
  /// The directive is applied without the argument.
  Omitted,
  /// The argument's value is a string.
  String(&'a str),
  /// The argument's value is not a string (for example, `null`), at the application's location.
  Other(Location),
}

/// What `@deprecated` says of a member.
#[derive(Clone, Copy)]
enum Deprecation<'a> {
  /// Not deprecated.
  None,
  /// Deprecated without a `reason` argument.
  Default,
  /// Deprecated with a string `reason`.
  Reason(&'a str),
  /// Deprecated with a non-string `reason`, already reported.
  Refused,
}

/// The text being written.
pub(super) struct Writer<'l, 'a> {
  /// The schema.
  pub(super) lowered: &'l Lowered<'a>,
  /// The text so far.
  pub(super) text: String,
  /// The places of its words.
  pub(super) marks: Vec<Mark>,
  /// Where the type being written comes from.
  pub(super) at: Location,
  /// The defaults met so far.
  pub(super) defaults: Defaults<'a>,
  /// What is refused.
  pub(super) reports: Reports,
  /// The most octets it has.
  pub(super) max: usize,
  /// The most simultaneously open brackets admitted when re-parsing a default literal.
  pub(super) max_nesting_depth: usize,
  /// What `@deprecated` says of each member that was asked, read once however many types have it.
  deprecations: BTreeMap<MemberId, Deprecation<'a>>,
  /// Whether each input object definition that was asked applies `@oneOf`, read once however many
  /// instantiations it has.
  one_of: BTreeMap<DefId, bool>,
  /// The `url` of `@specifiedBy` on each scalar definition that was asked, read once however many
  /// instantiations it has.
  specified_by: BTreeMap<DefId, Option<&'a str>>,
  /// Lookups counted by tests.
  #[cfg(test)]
  work: Work,
}

/// Writes `lowered`, in `max` octets at most, keeping `ceiling` reports; `Err` with them, when a
/// default was refused or the limit was passed.
pub(super) fn write(
  lowered: &Lowered<'_>,
  max: u32,
  max_nesting_depth: usize,
  ceiling: usize,
) -> Result<Text, Diagnostics> {
  let mut writer = Writer::new(lowered, max, max_nesting_depth, ceiling);
  if writer.schema().is_err() {
    writer.reports.full(writer.at, max);
  }
  writer.reports.finish()?;
  Ok(Text {
    sdl: writer.text,
    marks: writer.marks,
  })
}

/// Writes `lowered`, returning the text and what the writer's searches cost.
#[cfg(test)]
pub(super) fn write_counted(
  lowered: &Lowered<'_>,
  max: u32,
  max_nesting_depth: usize,
  ceiling: usize,
) -> Result<(Text, Work), Diagnostics> {
  let mut writer = Writer::new(lowered, max, max_nesting_depth, ceiling);
  if writer.schema().is_err() {
    writer.reports.full(writer.at, max);
  }
  let work = Work {
    applications: writer.work.applications,
    member_comparisons: writer.defaults.comparisons,
    literal_parses: writer.defaults.literal_parses,
  };
  writer.reports.finish()?;
  Ok((
    Text {
      sdl: writer.text,
      marks: writer.marks,
    },
    work,
  ))
}

/// Whether `text` reads back as itself when it is written as a block string, which loses a common
/// indentation and blank lines at its ends, and has no escape for a control character.
fn is_block(text: &str) -> bool {
  let holds = |line: &str| !line.chars().all(|ch: char| ch == ' ' || ch == '\t');
  !text
    .chars()
    .any(|ch: char| ch.is_control() && ch != '\n' && ch != '\t')
    && text.split('\n').next().is_some_and(holds)
    && text.split('\n').next_back().is_some_and(holds)
    && text
      .split('\n')
      .any(|line: &str| holds(line) && !line.starts_with([' ', '\t']))
}

/// Whether the wire has the integers of `int` as strings: those that a double does not hold are.
pub(super) fn is_text_integer(int: IntPrimitive) -> bool {
  let number = if int.is_signed() {
    SIGNED_NUMBER
  } else {
    UNSIGNED_NUMBER
  };
  int.width() > number
}

/// What a scalar that GraphQL has none of says of itself, and of its form on the wire.
fn scalar_description(model: &Model, def: DefId) -> String {
  if let Some(Primitive::Int(int)) = model.def(def).intrinsic() {
    let kind = if int.is_signed() {
      "A signed"
    } else {
      "An unsigned"
    };
    let form = if is_text_integer(int) {
      ", written as a string"
    } else {
      ""
    };
    return format!("{kind} integer of {} bits{form}.", int.width());
  }
  "A sequence of bytes, written in Base64 (RFC 4648).".to_string()
}

impl<'l, 'a> Writer<'l, 'a> {
  /// A writer for `lowered`, bounded by `max` octets, `max_nesting_depth` brackets in re-parsed
  /// default literals, and `ceiling` reports.
  pub(super) fn new(
    lowered: &'l Lowered<'a>,
    max: u32,
    max_nesting_depth: usize,
    ceiling: usize,
  ) -> Self {
    Self {
      lowered,
      text: String::new(),
      marks: Vec::new(),
      at: lowered
        .named
        .roots
        .iter()
        .flatten()
        .next()
        .map_or_else(|| Location::entire(0), |root: &RootType| root.at),
      defaults: Defaults::default(),
      reports: Reports::new(ceiling),
      max: max as usize,
      max_nesting_depth,
      deprecations: BTreeMap::new(),
      one_of: BTreeMap::new(),
      specified_by: BTreeMap::new(),
      #[cfg(test)]
      work: Work::default(),
    }
  }

  /// The first application of `directive` among `applications`.
  fn application(
    &mut self,
    applications: &[ApplicationId],
    directive: DefId,
  ) -> Option<Application<'a>> {
    let model = self.lowered.model;
    for &id in applications {
      #[cfg(test)]
      {
        self.work.applications = self.work.applications.saturating_add(1);
      }
      let one = model.application(id);
      if one.directive() == Resolution::Resolved(directive) {
        return Some(one);
      }
    }
    None
  }

  /// What the first application of `directive` among `applications` says for `argument`.
  fn applied(
    &mut self,
    applications: &[ApplicationId],
    directive: DefId,
    argument: &str,
  ) -> Applied<'a> {
    let model = self.lowered.model;
    let Some(one) = self.application(applications, directive) else {
      return Applied::NotApplied;
    };
    let Some(given) = one
      .arguments()
      .iter()
      .find(|given: &&ApplicationArgument| model.member(given.argument()).name() == argument)
    else {
      return Applied::Omitted;
    };
    match model.value(given.value()).kind() {
      ValueKind::String(text) => Applied::String(text),
      _ => Applied::Other(one.location()),
    }
  }

  /// Whether `of`, the input object `def`, applies `@oneOf`, remembered for all its
  /// instantiations.
  fn is_one_of(&mut self, def: DefId, of: Def<'a>) -> bool {
    if let Some(&is) = self.one_of.get(&def) {
      return is;
    }
    let model = self.lowered.model;
    let is = self
      .application(of.applications(), model.builtins().one_of())
      .is_some();
    self.one_of.insert(def, is);
    is
  }

  /// The `url` of `@specifiedBy` on `of`, the scalar `def`, remembered for all its
  /// instantiations.
  fn specified_by_url(&mut self, def: DefId, of: Def<'a>) -> Option<&'a str> {
    if let Some(&url) = self.specified_by.get(&def) {
      return url;
    }
    let model = self.lowered.model;
    let url = match self.applied(of.applications(), model.builtins().specified_by(), "url") {
      Applied::String(url) => Some(url),
      Applied::NotApplied | Applied::Omitted | Applied::Other(_) => None,
    };
    self.specified_by.insert(def, url);
    url
  }

  /// Adds the whole schema.
  fn schema(&mut self) -> Written {
    let lowered = self.lowered;
    self.schema_block()?;
    for ty in &lowered.named.types {
      self.at = ty.at;
      self.definition(&ty.name, ty.at, ty.of)?;
    }
    Ok(())
  }

  /// Whether `len` more octets are within the bound.
  pub(super) fn room(&self, len: usize) -> Written {
    if len > self.max - self.text.len() {
      Err(Full)
    } else {
      Ok(())
    }
  }

  /// Adds `piece`.
  pub(super) fn push(&mut self, piece: &str) -> Written {
    self.room(piece.len())?;
    self.text.push_str(piece);
    Ok(())
  }

  /// Says that what is written next comes from `at`.
  pub(super) fn mark(&mut self, at: Location) {
    self.marks.push(Mark {
      offset: self.text.len(),
      at,
    });
  }

  /// Adds `piece`, a word that comes from `at`.
  fn word(&mut self, piece: &str, at: Location) -> Written {
    self.mark(at);
    self.push(piece)
  }

  /// Adds a description, on lines of its own at `indent`.
  fn description(&mut self, text: &str, indent: &str) -> Written {
    self.push(indent)?;
    if !is_block(text) {
      self.quoted(text)?;
      return self.push("\n");
    }
    self.push("\"\"\"")?;
    let one_line =
      !text.contains('\n') && text.chars().count() <= ONE_LINE && !text.ends_with(['"', '\\']);
    if one_line {
      self.block_line(text)?;
    } else {
      self.push("\n")?;
      for line in text.split('\n') {
        if !line.is_empty() {
          self.push(indent)?;
          self.block_line(line)?;
        }
        self.push("\n")?;
      }
      self.push(indent)?;
    }
    self.push("\"\"\"\n")
  }

  /// Adds a line of a block string, in which `"""` alone is escaped.
  fn block_line(&mut self, line: &str) -> Written {
    for (at, piece) in line.split("\"\"\"").enumerate() {
      if at != 0 {
        self.push("\\\"\"\"")?;
      }
      self.push(piece)?;
    }
    Ok(())
  }

  /// Adds a string with quotes.
  pub(super) fn quoted(&mut self, text: &str) -> Written {
    self.push("\"")?;
    escape(text, |piece: &str| self.push(piece))?;
    self.push("\"")
  }

  /// Reports an internal refusal at `at` so an incomplete lowering fails closed rather than
  /// writing unreadable GraphQL text.
  fn unsupported(&mut self, at: Location, message: &'static str) {
    if let Some(report) = self.reports.start(DiagnosticKind::UnsupportedInGraphql, at) {
      self.reports.keep(report.message(message));
    }
  }

  /// Whether the `schema` block would say nothing: the schema has no description, each root has
  /// the name that GraphQL presumes it by, and no other type has such a name, which GraphQL would
  /// take for that root.
  fn says_nothing(&self) -> bool {
    let named = &self.lowered.named;
    self.lowered.model.schema().description().is_none()
      && ROOTS.iter().zip(&named.roots).all(
        |(&(_, name), root): (&(&str, &str), &Option<RootType>)| match root {
          Some(root) => self.called_name(root.ty, Side::Output) == Some(name),
          None => self.lowered.named(name).is_none(),
        },
      )
  }

  /// Adds the `schema` block, unless it would say nothing.
  ///
  /// GraphQL's grammar forbids an empty `schema { }` block, so when a lowering has no root
  /// operation at all, omitting the block is sound only when `says_nothing` holds; otherwise a
  /// reached type named `Query`, `Mutation` or `Subscription` would be silently presumed a root,
  /// or the schema's description would be dropped, so each conflicting item is refused instead.
  fn schema_block(&mut self) -> Written {
    if self.says_nothing() {
      return Ok(());
    }
    let lowered = self.lowered;
    let roots = lowered.named.roots;
    if roots.iter().all(Option::is_none) {
      for &(_, name) in &ROOTS {
        if let Some(ty) = lowered.named(name)
          && let Some(report) = self
            .reports
            .start(DiagnosticKind::UnsupportedInGraphql, ty.location())
        {
          self.reports.keep(
            report
              .message(format!(
                "`{name}` would be presumed a root operation type in GraphQL, which has no empty \
                 `schema` block"
              ))
              .help(
                "add a root operation type, or rename the type so GraphQL does not presume it is \
                 a root",
              ),
          );
        }
      }
      if let Some(description) = lowered.model.schema().description()
        && let Some(report) = self
          .reports
          .start(DiagnosticKind::UnsupportedInGraphql, description.location())
      {
        self.reports.keep(
          report
            .message(
              "a schema description requires a `schema` block, which GraphQL cannot write without \
               a root operation type",
            )
            .help("add a root operation type, or remove the schema description"),
        );
      }
      return Ok(());
    }
    if let Some(description) = lowered.model.schema().description() {
      self.description(description.text(), "")?;
    }
    self.push("schema {\n")?;
    for ((keyword, _), root) in ROOTS.into_iter().zip(roots) {
      if let Some(root) = root {
        self.push("  ")?;
        self.push(keyword)?;
        self.push(": ")?;
        let name = self.called(root.ty, Side::Output, root.at);
        self.word(name, root.at)?;
        self.push("\n")?;
      }
    }
    self.push("}\n")
  }

  /// What the type `ty` is called on `side`, if it has a GraphQL name.
  fn called_name(&self, ty: RowId, side: Side) -> Option<&'l str> {
    let named = &self.lowered.named;
    match named.called.get(&Position { ty, side }) {
      Some(&Called::Type(at)) => Some(&named.types[at].name),
      Some(&Called::Specified(name)) => Some(name),
      None => None,
    }
  }

  /// What the type `ty` is called on `side`, failing closed at `at` if it has no GraphQL name.
  fn called(&mut self, ty: RowId, side: Side, at: Location) -> &'l str {
    if let Some(name) = self.called_name(ty, side) {
      return name;
    }
    self.unsupported(at, "the GraphQL name of this type could not be determined");
    ""
  }

  /// `ty` as GraphQL writes it on `side`, with a `!` of its own when `non_null`.
  fn spell(&mut self, mut ty: RowId, mut non_null: bool, side: Side, at: Location) -> String {
    let model = self.lowered.model;
    let rows = &self.lowered.named.closed.rows;
    let mut spelled = String::new();
    // The `!` of each list that is open, the outermost first.
    let mut lists: Vec<bool> = Vec::new();
    loop {
      // What the list around the next type holds, and its `!`.
      let held = match rows.head(ty) {
        Head::List => rows
          .args(ty)
          .first()
          .map(|arg: &Arg| (arg.ty, arg.non_null)),
        Head::Def(def) => {
          if def == model.builtins().non_zero() {
            match rows.args(ty).first() {
              Some(arg) => {
                ty = arg.ty;
                continue;
              }
              None => None,
            }
          } else {
            match model.def(def).collection() {
              // A set's element is never null, whether or not its `!` tells two types apart.
              Some(Collection::Set) => rows.args(ty).first().map(|arg: &Arg| (arg.ty, true)),
              Some(Collection::Map) => {
                spelled.push('[');
                lists.push(non_null);
                non_null = true;
                None
              }
              None => None,
            }
          }
        }
      };
      let Some((element, element_non_null)) = held else {
        break;
      };
      spelled.push('[');
      lists.push(non_null);
      (ty, non_null) = (element, element_non_null);
    }
    spelled.push_str(self.called(ty, side, at));
    if non_null {
      spelled.push('!');
    }
    for non_null in lists.into_iter().rev() {
      spelled.push(']');
      if non_null {
        spelled.push('!');
      }
    }
    spelled
  }

  /// What the lowering says of a type that it made up, in one place.
  fn made_description(&mut self, of: Of, at: Location) -> Option<String> {
    let lowered = self.lowered;
    match of {
      Of::Wrapper { union, value, .. } => {
        let union = lowered.named.parts.get(union.index())?.as_deref()?;
        let value = self.spell(value, false, Side::Output, at);
        Some(format!("The member `{value}` of `{union}`."))
      }
      Of::Entry(_) => Some("An entry of a map.".to_string()),
      Of::Scalar(def) => Some(scalar_description(lowered.model, def)),
      Of::Type(_) | Of::Input(_) => None,
    }
  }

  /// Begins a definition: an empty line after what is written, its description, and `keyword` with
  /// the name.
  fn begin(
    &mut self,
    description: Option<&str>,
    keyword: &str,
    name: &str,
    at: Location,
  ) -> Written {
    if !self.text.is_empty() {
      self.push("\n")?;
    }
    if let Some(description) = description {
      self.description(description, "")?;
    }
    self.push(keyword)?;
    self.push(" ")?;
    self.word(name, at)
  }

  /// Adds the type `of`, which is called `name` and comes from `at`.
  fn definition(&mut self, name: &str, at: Location, of: Of) -> Written {
    let made = self.made_description(of, at);
    let made = made.as_deref();
    match of {
      Of::Type(row) => self.declared(name, at, row),
      Of::Input(row) => self.input_union(name, at, row),
      Of::Wrapper { value, .. } => {
        self.begin(made, "type", name, at)?;
        self.push(" {\n  ")?;
        self.word("value", at)?;
        self.push(": ")?;
        let value = self.spell(value, true, Side::Output, at);
        self.word(&value, at)?;
        self.push("\n}\n")
      }
      Of::Entry(entry) => {
        let keyword = match entry.side {
          Side::Output => "type",
          Side::Input => "input",
        };
        self.begin(made, keyword, name, at)?;
        self.push(" {\n  ")?;
        self.word("key", at)?;
        self.push(": ")?;
        let key = self.spell(entry.key, true, entry.side, at);
        self.word(&key, at)?;
        self.push("\n  ")?;
        self.word("value", at)?;
        self.push(": ")?;
        let value = self.spell(entry.value.ty, entry.value.non_null, entry.side, at);
        self.word(&value, at)?;
        self.push("\n}\n")
      }
      Of::Scalar(_) => {
        self.begin(made, "scalar", name, at)?;
        self.push("\n")
      }
    }
  }

  /// Adds the type of `row`, a definition with its arguments.
  fn declared(&mut self, name: &str, at: Location, row: RowId) -> Written {
    let model = self.lowered.model;
    let Some(def) = self.lowered.named.closed.rows.def(row) else {
      return Ok(());
    };
    let of: Def<'a> = model.def(def);
    let description = of
      .description()
      .map(|described: Description<'a>| described.text());
    match of.kind() {
      DefKind::Object | DefKind::Interface => {
        let keyword = if of.kind() == DefKind::Object {
          "type"
        } else {
          "interface"
        };
        self.begin(description, keyword, name, at)?;
        self.implements(row)?;
        self.members(row, of.fields(), Some(Side::Output))
      }
      DefKind::InputObject => {
        self.begin(description, "input", name, at)?;
        // Without it GraphQL would take a value with two of the fields, or with none.
        if self.is_one_of(def, of) {
          self.push(" @oneOf")?;
        }
        self.members(row, of.input_fields(), Some(Side::Input))
      }
      DefKind::Enum => {
        self.begin(description, "enum", name, at)?;
        self.members(row, of.enum_values(), None)
      }
      DefKind::Union if self.lowered.is_input_union(row) => self.input_union(name, at, row),
      DefKind::Union => {
        self.begin(description, "union", name, at)?;
        self.union_members(row)
      }
      DefKind::Scalar => {
        self.begin(description, "scalar", name, at)?;
        if let Some(url) = self.specified_by_url(def, of) {
          self.push(" @specifiedBy(url: ")?;
          self.quoted(url)?;
          self.push(")")?;
        }
        self.push("\n")
      }
      DefKind::Directive | DefKind::Constant | DefKind::Alias => Ok(()),
    }
  }

  /// Adds what `implements` says of the type of `row`.
  fn implements(&mut self, row: RowId) -> Written {
    let model = self.lowered.model;
    let Some(declared) = self.lowered.named.implements.get(&row) else {
      return Ok(());
    };
    for (place, declared) in declared.iter().enumerate() {
      self.push(if place == 0 { " implements " } else { " & " })?;
      let at = model.type_expr(declared.at).location();
      let name = self.called(declared.interface, Side::Output, at);
      self.word(name, at)?;
    }
    Ok(())
  }

  /// Adds the members of the union `row`.
  fn union_members(&mut self, row: RowId) -> Written {
    let lowered = self.lowered;
    let model = lowered.model;
    let members: &[FlatMember] = lowered
      .named
      .members
      .get(&row)
      .map_or(&[], |members: &Vec<FlatMember>| members.as_slice());
    let mut first = true;
    for member in members {
      let Some(place) = lowered.member_place(member) else {
        continue;
      };
      self.push(if first { " = " } else { " | " })?;
      first = false;
      let at = model.type_expr(member.at).location();
      self.word(&lowered.named.types[place].name, at)?;
    }
    self.push("\n")
  }

  /// Adds the input form of the union `row`, which is called `name` and comes from `at`: an input
  /// object of one field for each member, of which a value has one.
  fn input_union(&mut self, name: &str, at: Location, row: RowId) -> Written {
    let lowered = self.lowered;
    let model = lowered.model;
    let description = lowered
      .named
      .closed
      .rows
      .def(row)
      .and_then(|def: DefId| model.def(def).description())
      .map(|described: Description<'a>| described.text());
    self.begin(description, "input", name, at)?;
    self.push(" @oneOf {\n")?;
    let members: &[FlatMember] = lowered
      .named
      .members
      .get(&row)
      .map_or(&[], |members: &Vec<FlatMember>| members.as_slice());
    for member in members {
      let Some(key) = lowered.member_field(member) else {
        continue;
      };
      let at = model.type_expr(member.at).location();
      self.push("  ")?;
      self.word(key, at)?;
      self.push(": ")?;
      let spelled = self.spell(member.ty, false, Side::Input, at);
      self.word(&spelled, at)?;
      self.push("\n")?;
    }
    self.push("}\n")
  }

  /// Adds the members of the type of `row` that are kept, between braces when there is one: each
  /// with its type on `side`, or with none for an enum's values.
  fn members(&mut self, row: RowId, members: IdRange<MemberId>, side: Option<Side>) -> Written {
    let model = self.lowered.model;
    let mut first = true;
    for id in members {
      if self.is_left_out(id) {
        continue;
      }
      let member: Member<'a> = model.member(id);
      if first {
        self.push(" {\n")?;
      }
      if let Some(description) = member.description() {
        if !first {
          self.push("\n")?;
        }
        self.description(description.text(), "  ")?;
      }
      first = false;
      self.push("  ")?;
      self.word(member.name(), member.location())?;
      if let Some(side) = side {
        if side == Side::Output {
          self.arguments(row, member)?;
        }
        self.typed(row, id, side)?;
      }
      self.deprecation(id)?;
      self.push("\n")?;
    }
    if !first {
      self.push("}")?;
    }
    self.push("\n")
  }

  /// Whether the field, argument or input field `member` was left out.
  pub(super) fn is_left_out(&self, member: MemberId) -> bool {
    self.lowered.named.left_out.get(&member) == Some(&true)
  }

  /// Adds the arguments of `field`, of the type of `row`: on one line, unless one of them is
  /// described.
  fn arguments(&mut self, row: RowId, field: Member<'a>) -> Written {
    let model = self.lowered.model;
    let arguments: Vec<MemberId> = field
      .arguments()
      .into_iter()
      .filter(|&id: &MemberId| !self.is_left_out(id))
      .collect();
    if arguments.is_empty() {
      return Ok(());
    }
    let spread = arguments
      .iter()
      .any(|&id: &MemberId| model.member(id).description().is_some());
    self.push("(")?;
    for (place, id) in arguments.into_iter().enumerate() {
      let argument = model.member(id);
      if spread {
        self.push("\n")?;
        if let Some(description) = argument.description() {
          if place != 0 {
            self.push("\n")?;
          }
          self.description(description.text(), "    ")?;
        }
        self.push("    ")?;
      } else if place != 0 {
        self.push(", ")?;
      }
      self.word(argument.name(), argument.location())?;
      self.typed(row, id, Side::Input)?;
      self.deprecation(id)?;
    }
    if spread {
      self.push("\n  ")?;
    }
    self.push(")")
  }

  /// Adds `: ` and the type that `member` has in the type of `row`, and the default of an argument
  /// or an input field. GraphQL has none of a result's field.
  fn typed(&mut self, row: RowId, member: MemberId, side: Side) -> Written {
    let model = self.lowered.model;
    let used = self.lowered.named.uses.get(&Held { ty: row, member });
    let (Some(&used), Some(written)) = (used, model.member(member).ty()) else {
      self.unsupported(
        model.member(member).location(),
        "the lowered type of this member could not be determined",
      );
      return Ok(());
    };
    self.push(": ")?;
    let at = model.type_expr(written).location();
    let spelled = self.spell(used.ty, used.non_null, side, at);
    self.word(&spelled, at)?;
    match side {
      Side::Input => self.default(member, row, used),
      Side::Output => Ok(()),
    }
  }

  /// Adds `@deprecated`, when `member` is.
  fn deprecation(&mut self, member: MemberId) -> Written {
    let model = self.lowered.model;
    let deprecation = if let Some(&found) = self.deprecations.get(&member) {
      found
    } else {
      let found = match self.applied(
        model.member(member).applications(),
        model.builtins().deprecated(),
        "reason",
      ) {
        Applied::NotApplied => Deprecation::None,
        Applied::Omitted => Deprecation::Default,
        Applied::String(reason) => Deprecation::Reason(reason),
        Applied::Other(at) => {
          if let Some(report) = self.reports.start(DiagnosticKind::UnsupportedInGraphql, at) {
            self.reports.keep(
              report
                .message("`@deprecated` gives a non-string `reason`, which GraphQL cannot express")
                .help("omit `reason` to use GraphQL's default, or give a string"),
            );
          }
          Deprecation::Refused
        }
      };
      self.deprecations.insert(member, found);
      found
    };
    match deprecation {
      Deprecation::None | Deprecation::Refused => Ok(()),
      Deprecation::Default => self.push(" @deprecated"),
      Deprecation::Reason(reason) => {
        self.push(" @deprecated")?;
        if reason != NO_REASON {
          self.push("(reason: ")?;
          self.quoted(reason)?;
          self.push(")")?;
        }
        Ok(())
      }
    }
  }
}
