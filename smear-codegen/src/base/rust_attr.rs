//! What `@rust` says (design §9): every application a supplied package writes is judged, wherever
//! it stands, and the arguments that Part 1 reads are kept parsed.
//!
//! An application stands on a definition, on a member, a field's argument and a directive
//! definition's argument among them, or on the schema. Each is judged here whether or not smear's
//! own rules judged it: a rule says nothing within a contribution a phase refused something in, so
//! an `@rust` where its definition lists no location, a second `@rust` at one place, and an argument
//! given twice are each refused here too, as `smear::codegen::rust-misuse`.
//!
//! What [`misuse`] judges is judged in every run, one that writes no struct for a field's arguments
//! too. What only such a struct shows, `item` on an argument that is no list and two arguments of
//! one Rust name, is judged where the struct is written.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{
  Application, ApplicationArgument, ApplicationId, Cx, Def, DefId, DefKind, Diagnostic,
  DirectiveLocation, MemberId, MemberKind, Model, PackageKind, Resolution, SourceMap, TyKind,
  ValueKind,
};
use syn::{Expr, ExprPath, Ident, Type};
use tokora::diagnostic::Location;

use super::Lookups;
use crate::{
  DiagnosticKind,
  fragment::{self, Fragment, Refused},
};

/// Where an `@rust` stands: a definition, or a member of one.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Place {
  /// A definition.
  Def(DefId),
  /// A field, an argument, an input field or an enum value.
  Member(MemberId),
}

/// What `@rust` says, by place: the names, the singulars, the defaults and the presences that Part 1
/// reads, and Part 2's arguments, judged and kept parsed.
///
/// It has no `Default` impl, so that `default(member)` hides nothing.
pub(crate) struct RustAttrs {
  names: BTreeMap<Place, Ident>,
  items: BTreeMap<MemberId, (Ident, Location)>,
  defaults: BTreeMap<MemberId, (Expr, Location)>,
  /// What each scalar's `@rust` says of its Rust type.
  scalars: BTreeMap<DefId, ScalarFacts>,
  /// What `@rust(presence:)` says at each place that writes it, and that it applies at.
  written_presence: BTreeMap<Place, bool>,
  /// The input fields and the arguments that tell absent from null.
  presence: BTreeSet<MemberId>,
  /// Each place an `@rust` was read at: a second one there is refused.
  read: BTreeSet<Place>,
}

/// The arguments of one scalar's `@rust` that say something of its Rust type, parsed, each with
/// where it stands. A flag is kept when it is `true`: `false` says what leaving it out says.
#[derive(Default)]
pub(crate) struct ScalarFacts {
  /// `view:`, the type the Rust type views as.
  pub(crate) view: Option<(Type, Location)>,
  /// `via:`, the function that makes the view.
  pub(crate) via: Option<(ExprPath, Location)>,
  /// `viaConst: true`.
  pub(crate) via_const: Option<Location>,
  /// `copy: true`.
  pub(crate) copy: Option<Location>,
  /// `literal:`, the function that makes the Rust type from a literal's text.
  pub(crate) literal: Option<(ExprPath, Location)>,
  /// `literalConst: true`.
  pub(crate) literal_const: Option<Location>,
  /// `collection: true`.
  pub(crate) collection: Option<Location>,
}

impl RustAttrs {
  /// The Rust name `@rust(name:)` gives `place`.
  pub(crate) fn name(&self, place: Place) -> Option<&Ident> {
    self.names.get(&place)
  }

  /// The singular `@rust(item:)` gives the field, the argument or the input field `member`.
  pub(crate) fn item(&self, member: MemberId) -> Option<&Ident> {
    self.items.get(&member).map(|(ident, _)| ident)
  }

  /// Where `@rust(item:)` was written on `member`, for stage 10's shape check.
  pub(crate) fn item_location(&self, member: MemberId) -> Option<Location> {
    self.items.get(&member).map(|(_, at)| *at)
  }

  /// The expression `@rust(default:)` gives the field, the argument or the input field `member`.
  pub(crate) fn default(&self, member: MemberId) -> Option<&Expr> {
    self.defaults.get(&member).map(|(expr, _)| expr)
  }

  /// What each scalar's `@rust` says of its Rust type, in id order.
  pub(crate) fn scalars(&self) -> impl Iterator<Item = (DefId, &ScalarFacts)> {
    self.scalars.iter().map(|(&def, facts)| (def, facts))
  }

  /// Whether the input field or the argument `member` tells absent from null, by its own
  /// `@rust(presence:)` or, for an input field, its input object's.
  pub(crate) fn presence(&self, member: MemberId) -> bool {
    self.presence.contains(&member)
  }

  /// Stage 1: judges every `@rust` a supplied package writes, wherever it stands, reporting what
  /// is refused, and reports each application of `@default` that the analysis read no default from.
  ///
  /// It reads each definition's applications, then each of its members', a directive definition's
  /// arguments among them, with each field's arguments after the field's, and last the schema's:
  /// every place smear's walk reaches an application at. Which fields of an input object tell absent
  /// from null is decided once its own applications and its fields' are read.
  #[allow(
    clippy::disallowed_methods,
    reason = "it judges what is written, on a member that a run leaves out too"
  )]
  pub(crate) fn read(cx: &mut Cx<'_>, lookups: Lookups) -> Self {
    let mut attrs = Self {
      names: BTreeMap::new(),
      items: BTreeMap::new(),
      defaults: BTreeMap::new(),
      scalars: BTreeMap::new(),
      written_presence: BTreeMap::new(),
      presence: BTreeSet::new(),
      read: BTreeSet::new(),
    };
    if lookups.rust.is_none() && lookups.default.is_none() {
      return attrs;
    }
    let (model, sources) = (cx.model(), cx.sources());
    for id in model.defs() {
      let def = model.def(id);
      let one_of = is_one_of(model, sources, def);
      let subject = Subject::of_def(def, one_of);
      for &application in def.applications() {
        attrs.read_application(
          cx,
          lookups,
          (model, sources),
          Some(Place::Def(id)),
          &subject,
          application,
        );
      }
      let members = def
        .fields()
        .into_iter()
        .chain(def.input_fields())
        .chain(def.enum_values())
        .chain(def.arguments());
      for id in members {
        attrs.read_member(cx, lookups, (model, sources), id, one_of);
        for argument in model.member(id).arguments() {
          attrs.read_member(cx, lookups, (model, sources), argument, false);
          attrs.settle_one(model, argument, false);
        }
      }
      if def.kind() == DefKind::InputObject && !one_of {
        attrs.settle_presence(model, id);
      }
    }
    for &application in model.schema().applications() {
      attrs.read_application(
        cx,
        lookups,
        (model, sources),
        None,
        &Subject::Schema,
        application,
      );
    }
    attrs
  }

  /// Decides which fields of the input object `id` tell absent from null: each that asks for it, or
  /// that says nothing in an object that asks, and that has a use for it. A field whose type did
  /// not resolve has none.
  #[allow(
    clippy::disallowed_methods,
    reason = "a field's `Presence` is the schema's, whatever a run leaves out"
  )]
  fn settle_presence(&mut self, model: &Model, id: DefId) {
    let object = self.written_presence.get(&Place::Def(id)) == Some(&true);
    for member in model.def(id).input_fields() {
      self.settle_one(model, member, object);
    }
  }

  /// Decides whether `member`, an input field or an argument, tells absent from null, where one that says
  /// nothing asks for it as `unsaid` says.
  fn settle_one(&mut self, model: &Model, member: MemberId, unsaid: bool) {
    let own = self.written_presence.get(&Place::Member(member)).copied();
    let has_default = model.member(member).default().is_some() || self.default(member).is_some();
    if own.unwrap_or(unsaid)
      && let Some(non_null) = written_non_null(model, member)
      && settled(non_null, has_default).is_none()
    {
      self.presence.insert(member);
    }
  }

  /// Judges the applications on the member `id`, whose owner is a `@oneOf` input object when
  /// `one_of_owner` says so.
  fn read_member(
    &mut self,
    cx: &mut Cx<'_>,
    lookups: Lookups,
    (model, sources): (&Model, &SourceMap),
    id: MemberId,
    one_of_owner: bool,
  ) {
    let member = model.member(id);
    let subject = Subject::Member {
      kind: member.kind(),
      of_directive: member.kind() == MemberKind::Argument && member.parent().is_none(),
      one_of_owner,
      bare_param: crate::kinds::ctor::is_bare_param(model, id),
      non_null: written_non_null(model, id),
      has_default: member.default().is_some(),
    };
    for &application in member.applications() {
      self.read_application(
        cx,
        lookups,
        (model, sources),
        Some(Place::Member(id)),
        &subject,
        application,
      );
    }
  }

  /// Judges the application `id` at `place`, `None` for the schema, which stands on `subject`.
  fn read_application(
    &mut self,
    cx: &mut Cx<'_>,
    lookups: Lookups,
    (model, sources): (&Model, &SourceMap),
    place: Option<Place>,
    subject: &Subject,
    id: ApplicationId,
  ) {
    let application = model.application(id);
    let Resolution::Resolved(directive) = application.directive() else {
      return;
    };
    let is_rust = Some(directive) == lookups.rust;
    let is_default = Some(directive) == lookups.default;
    if !(is_rust || is_default) || !supplied(model, sources, &application) {
      return;
    }
    if is_default {
      // One on an output field is the field's default, which the analysis has read.
      let field = matches!(
        subject,
        Subject::Member {
          kind: MemberKind::Field,
          ..
        }
      );
      if !(field && model.def(directive).states_default()) {
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), application.location())
            .severity(kind.severity())
            .message("this `@default` states no default")
            .help(
              "it states the default of an object's or an interface's field, when the build names \
               the directive to the analysis: `build::Schema` does, unless \
               `CodegenOptions::with_default_directive_read(false)` turns it off, and another \
               build calls `Package::with_default_directive`",
            )
            .build(),
        );
      }
      return;
    }

    // Where `@rust`'s definition lists no location for the place, the application says nothing
    // that applies, whatever it gives. An argument of a directive definition stands at the location of a
    // field's, and nothing is written for it.
    let listed = subject
      .location()
      .filter(|(location, _)| model.def(directive).locations().contains(location))
      .filter(|_| !subject.is_of_directive());
    let (Some(_), Some(place)) = (listed, place) else {
      let what = subject.location().map_or("this place", |(_, what)| what);
      refuse_application(
        cx,
        &application,
        format!(
          "`@rust` does not apply to {what}: it applies to a type, a field, a field's argument, \
           an input field or an enum value"
        ),
      );
      return;
    };
    if !self.read.insert(place) {
      refuse_application(
        cx,
        &application,
        String::from("`@rust` is not repeatable: one `@rust` stands at each place"),
      );
      return;
    }

    let given = given(model, &application);
    for (index, one) in given.iter().enumerate() {
      if given[..index]
        .iter()
        .any(|earlier| earlier.name == one.name)
      {
        let kind = DiagnosticKind::RustMisuse;
        cx.report(
          Diagnostic::builder(kind.code(), one.at)
            .severity(kind.severity())
            .message(format!(
              "`@rust({}:)` is given twice: an application gives each argument once",
              one.name
            ))
            .build(),
        );
        continue;
      }
      if let Some(reason) = misuse(subject, one, &given) {
        refuse(cx, DiagnosticKind::RustMisuse, one, reason);
        continue;
      }
      // The argument's own type takes one kind of value, which smear coerced the value to: a value
      // of another kind means a type the base did not write, and is refused, never kept.
      if let Some(takes) = takes(one.name)
        && !one.value.is(takes)
      {
        let kind = DiagnosticKind::RustMisuse;
        cx.report(
          Diagnostic::builder(kind.code(), one.at)
            .severity(kind.severity())
            .message(format!(
              "`@rust({}:)` takes {}, and its value here is {}",
              one.name,
              takes.what(),
              one.value.what()
            ))
            .help(
              "the argument's type is not the one the base wrote: its definition names another \
               type in its place, which `smear::codegen::model-error` reports",
            )
            .build(),
        );
        continue;
      }
      if let Err((at, message)) = self.keep(place, one) {
        let kind = DiagnosticKind::InvalidRustType;
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message(message)
            .build(),
        );
      }
    }
  }

  /// Parses `one`, which applies at `place` and holds the kind of value its argument takes, and
  /// keeps what it says; or where a refusal stands, and why.
  fn keep(&mut self, place: Place, one: &Given<'_>) -> Result<(), (Location, String)> {
    let member = match place {
      Place::Member(member) => Some(member),
      Place::Def(_) => None,
    };
    match (one.name, &one.value) {
      ("name", Value::Text(text)) => {
        self
          .names
          .insert(place, parse::<Ident>(one, text, "a Rust identifier")?);
      }
      ("item", Value::Text(text)) => {
        let item = parse::<Ident>(one, text, "a Rust identifier")?;
        if let Some(member) = member {
          self.items.insert(member, (item, one.at));
        }
      }
      ("default", Value::Text(text)) => {
        let expr = parse::<Expr>(one, text, "an expression")?;
        if let Some(member) = member {
          self.defaults.insert(member, (expr, one.at));
        }
      }
      ("view", Value::Text(text)) => {
        let view = parse::<Type>(one, text, "a type")?;
        self.scalar(place).view = Some((view, one.at));
      }
      ("via", Value::Text(text)) => {
        let via = parse::<ExprPath>(one, text, "a path")?;
        self.scalar(place).via = Some((via, one.at));
      }
      ("literal", Value::Text(text)) => {
        let literal = parse::<ExprPath>(one, text, "a path")?;
        self.scalar(place).literal = Some((literal, one.at));
      }
      ("viaConst", Value::Flag(flag)) => self.scalar(place).via_const = flag.then_some(one.at),
      ("copy", Value::Flag(flag)) => self.scalar(place).copy = flag.then_some(one.at),
      ("literalConst", Value::Flag(flag)) => {
        self.scalar(place).literal_const = flag.then_some(one.at);
      }
      ("collection", Value::Flag(flag)) => self.scalar(place).collection = flag.then_some(one.at),
      ("presence", Value::Flag(flag)) => {
        self.written_presence.insert(place, *flag);
      }
      _ => {}
    }
    Ok(())
  }

  /// The facts of the scalar at `place`.
  fn scalar(&mut self, place: Place) -> &mut ScalarFacts {
    // Only a scalar's argument reaches a fact, and a scalar is a definition.
    let Place::Def(def) = place else {
      unreachable!("a scalar's fact is kept for a definition")
    };
    self.scalars.entry(def).or_default()
  }
}

/// What an application stands on.
enum Subject {
  /// A scalar: whether it has an `@extern(lang: "rust")` of its own, and whether it is a `@map` or
  /// `@set` scalar.
  Scalar { rust_extern: bool, collection: bool },
  /// An object, an interface, a union, an enum or an input object: its kind, and whether it is a
  /// `@oneOf` input object.
  Type { kind: DefKind, one_of: bool },
  /// A member: its kind, whether it is an argument of a directive definition, whether its owner is a `@oneOf` input object, whether its type is a bare
  /// nullable type parameter `T`, whether it is non-null, `None` when its type did not resolve, and
  /// whether the schema gives it a default.
  Member {
    kind: MemberKind,
    of_directive: bool,
    one_of_owner: bool,
    bare_param: bool,
    non_null: Option<bool>,
    has_default: bool,
  },
  /// The schema.
  Schema,
  /// A kind of definition that `@rust` is not written on: a directive definition, or a kind this
  /// release does not know.
  Other(DefKind),
}

impl Subject {
  /// `def`, a `@oneOf` input object when `one_of` says so.
  fn of_def(def: Def<'_>, one_of: bool) -> Self {
    match def.kind() {
      DefKind::Scalar => Self::Scalar {
        rust_extern: def.externs().any(|found| found.lang() == "rust"),
        collection: def.collection().is_some(),
      },
      kind @ (DefKind::Object
      | DefKind::Interface
      | DefKind::Union
      | DefKind::Enum
      | DefKind::InputObject) => Self::Type { kind, one_of },
      kind => Self::Other(kind),
    }
  }

  /// Whether it is an argument of a directive definition.
  fn is_of_directive(&self) -> bool {
    matches!(
      self,
      Self::Member {
        of_directive: true,
        ..
      }
    )
  }

  /// The directive location an application on it stands at, with what it is, for a message; `None`
  /// for a kind of definition this release does not know.
  fn location(&self) -> Option<(DirectiveLocation, &'static str)> {
    let kind = match self {
      Self::Scalar { .. } => return Some((DirectiveLocation::Scalar, "a scalar")),
      Self::Schema => return Some((DirectiveLocation::Schema, "the schema")),
      Self::Member { kind, .. } => {
        return match kind {
          MemberKind::Field => Some((DirectiveLocation::FieldDefinition, "a field")),
          MemberKind::Argument => Some((DirectiveLocation::ArgumentDefinition, "an argument")),
          MemberKind::InputField => {
            Some((DirectiveLocation::InputFieldDefinition, "an input field"))
          }
          MemberKind::EnumValue => Some((DirectiveLocation::EnumValue, "an enum value")),
          _ => None,
        };
      }
      Self::Type { kind, .. } | Self::Other(kind) => kind,
    };
    match kind {
      DefKind::Object => Some((DirectiveLocation::Object, "an object type")),
      DefKind::Interface => Some((DirectiveLocation::Interface, "an interface")),
      DefKind::Union => Some((DirectiveLocation::Union, "a union")),
      DefKind::Enum => Some((DirectiveLocation::Enum, "an enum")),
      DefKind::InputObject => Some((DirectiveLocation::InputObject, "an input object")),
      DefKind::Directive => Some((
        DirectiveLocation::DirectiveDefinition,
        "a directive definition",
      )),
      _ => None,
    }
  }
}

/// An argument's value, as `@rust` reads it.
enum Value<'a> {
  Text(&'a str),
  Flag(bool),
  /// Any other kind, which no argument of the base's takes, named for a message.
  Other(&'static str),
}

impl Value<'_> {
  /// Whether it is of the kind `takes` says.
  fn is(&self, takes: Takes) -> bool {
    matches!(
      (self, takes),
      (Self::Text(_), Takes::Text) | (Self::Flag(_), Takes::Flag)
    )
  }

  /// What it is, for a message.
  fn what(&self) -> &'static str {
    match self {
      Self::Text(_) => "a string",
      Self::Flag(_) => "a boolean",
      Self::Other(what) => what,
    }
  }
}

/// The kind of value an argument of `@rust` takes.
#[derive(Clone, Copy)]
enum Takes {
  /// A string: `name`, `item`, `view`, `via`, `literal` and `default`.
  Text,
  /// A boolean: `viaConst`, `copy`, `literalConst`, `collection` and `presence`.
  Flag,
}

impl Takes {
  /// What it is, for a message.
  fn what(self) -> &'static str {
    match self {
      Self::Text => "a string",
      Self::Flag => "a boolean",
    }
  }
}

/// The kind of value the argument `name` of `@rust` takes, as the base writes its type; `None` for
/// a name the base does not write.
fn takes(name: &str) -> Option<Takes> {
  match name {
    "name" | "item" | "view" | "via" | "literal" | "default" => Some(Takes::Text),
    "viaConst" | "copy" | "literalConst" | "collection" | "presence" => Some(Takes::Flag),
    _ => None,
  }
}

/// One argument the author wrote, that says something: not `null`, and not a value smear refused.
struct Given<'a> {
  name: &'a str,
  /// Where its name is written.
  at: Location,
  /// Where its value is written.
  value_at: Location,
  value: Value<'a>,
}

/// The arguments `application` writes.
fn given<'a>(model: &'a Model, application: &Application<'a>) -> Vec<Given<'a>> {
  application
    .arguments()
    .iter()
    .filter_map(|argument: &ApplicationArgument| {
      let at = argument.name_location()?;
      let written = model.value(argument.value());
      let value = match written.kind() {
        ValueKind::String(text) => Value::Text(text),
        ValueKind::Bool(flag) => Value::Flag(flag),
        ValueKind::Null | ValueKind::Unresolved => return None,
        ValueKind::Literal(_) => Value::Other("a value kept as written"),
        ValueKind::Int(_) => Value::Other("an integer"),
        ValueKind::Float(_) => Value::Other("a float"),
        ValueKind::Enum(_) => Value::Other("an enum value"),
        ValueKind::List(_) => Value::Other("a list"),
        ValueKind::Object(_) => Value::Other("an input object"),
        _ => Value::Other("a value of another kind"),
      };
      Some(Given {
        name: model.member(argument.argument()).name(),
        at,
        value_at: written.location(),
        value,
      })
    })
    .collect()
}

/// Whether `member` is written non-null, or `None` when its type did not resolve.
fn written_non_null(model: &Model, member: MemberId) -> Option<bool> {
  let ty = model.ty(model.type_expr(model.member(member).ty()?).ty());
  (!matches!(ty.kind(), TyKind::Unresolved)).then(|| ty.non_null())
}

/// Why an input field or an argument has no use for a `Presence`, or `None` when it has: the one rule of a field's
/// `presence` and of its input object's. `has_default` counts `@rust(default:)` too.
const fn settled(non_null: bool, has_default: bool) -> Option<&'static str> {
  if non_null {
    return Some(
      "a non-null value is always written, so it has no absent and no null to tell apart",
    );
  }
  if has_default {
    return Some(
      "an absent value takes its default and a written null is `None`, so `Option` tells the two \
       apart already",
    );
  }
  None
}

/// Why `one` does not apply on `subject`, or `None` when it does (design §9's table).
fn misuse(subject: &Subject, one: &Given<'_>, all: &[Given<'_>]) -> Option<&'static str> {
  let has = |name: &str| all.iter().any(|other| other.name == name);
  let rust_scalar = matches!(
    subject,
    Subject::Scalar {
      rust_extern: true,
      ..
    }
  );
  let fine = match one.name {
    "name" => match subject {
      Subject::Type { .. } => true,
      Subject::Member { kind, .. } => matches!(
        kind,
        MemberKind::Field | MemberKind::Argument | MemberKind::InputField | MemberKind::EnumValue
      ),
      Subject::Scalar { .. } | Subject::Schema | Subject::Other(_) => false,
    },
    "item" => matches!(
      subject,
      Subject::Member {
        kind: MemberKind::Field | MemberKind::Argument | MemberKind::InputField,
        ..
      }
    ),
    "default" => match subject {
      Subject::Member {
        kind: MemberKind::Field | MemberKind::Argument | MemberKind::InputField,
        one_of_owner,
        bare_param,
        ..
      } => {
        if *one_of_owner {
          return Some(
            "a `@oneOf` input object has no `new`, so a field of it has no default to write",
          );
        }
        if *bare_param {
          return Some(
            "a field written as a bare type parameter `T` is always a parameter of `new`, and no \
             Rust expression has type `T` for every `T`",
          );
        }
        true
      }
      _ => false,
    },
    "view" => {
      if rust_scalar && !has("via") {
        return Some("`view` goes with `via`: the function that makes the view");
      }
      rust_scalar
    }
    "via" => {
      if rust_scalar && !has("view") {
        return Some("`via` goes with `view`: the type of the view it makes");
      }
      rust_scalar
    }
    "viaConst" => {
      if rust_scalar && !(has("view") && has("via")) {
        return Some("`viaConst` goes with `view` and `via`");
      }
      rust_scalar
    }
    "copy" => {
      if rust_scalar && (has("view") || has("via")) {
        return Some("`copy` views by value, so it excludes `view` and `via`");
      }
      rust_scalar
    }
    "literal" => rust_scalar,
    "literalConst" => {
      if rust_scalar && !has("literal") {
        return Some("`literalConst` goes with `literal`");
      }
      rust_scalar
    }
    "collection" => {
      if matches!(
        subject,
        Subject::Scalar {
          rust_extern: true,
          collection: false
        }
      ) {
        return Some("`collection` needs a scalar that applies `@map` or `@set`");
      }
      rust_scalar
    }
    "presence" => match subject {
      Subject::Member {
        kind: MemberKind::InputField,
        one_of_owner: true,
        ..
      }
      | Subject::Type { one_of: true, .. } => {
        return Some(
          "a `@oneOf` input object has the one field that is written, and it has a value",
        );
      }
      Subject::Member {
        kind: MemberKind::InputField | MemberKind::Argument,
        non_null,
        has_default,
        ..
      } => {
        if let (Value::Flag(true), Some(non_null)) = (&one.value, *non_null)
          && let Some(reason) = settled(non_null, *has_default || has("default"))
        {
          return Some(reason);
        }
        true
      }
      Subject::Type {
        kind: DefKind::InputObject,
        ..
      } => true,
      _ => false,
    },
    // An argument a later base adds: smear judges the directive's own arguments.
    _ => true,
  };
  if fine {
    None
  } else {
    Some(match one.name {
      "name" => "`name` is the Rust name of an item, a field or a variant, and a scalar has none",
      "presence" => {
        "a result says what was not selected by its partial type, so only an input field or an \
         argument can be absent"
      }
      "item" | "default" => "`item` and `default` apply to a field, an argument or an input field",
      _ if matches!(subject, Subject::Scalar { .. }) => {
        "this argument records a fact of the Rust type of a scalar that has an \
         `@extern(lang: \"rust\")` of its own"
      }
      _ => "this argument applies to a scalar that has an `@extern(lang: \"rust\")` of its own",
    })
  }
}

/// Reports `smear::codegen::rust-misuse` at `application`'s path, with `message`: the whole
/// application says nothing that applies.
fn refuse_application(cx: &mut Cx<'_>, application: &Application<'_>, message: String) {
  let kind = DiagnosticKind::RustMisuse;
  cx.report(
    Diagnostic::builder(kind.code(), application.path_location())
      .severity(kind.severity())
      .message(message)
      .build(),
  );
}

/// Reports `kind` at `one`'s argument.
fn refuse(
  cx: &mut Cx<'_>,
  kind: DiagnosticKind,
  one: &Given<'_>,
  message: impl Into<std::borrow::Cow<'static, str>>,
) {
  let name = one.name;
  let message = message.into();
  let text = match kind {
    DiagnosticKind::RustMisuse => format!("`@rust({name}:)` does not apply here: {message}"),
    _ => message.into_owned(),
  };
  cx.report(
    Diagnostic::builder(kind.code(), one.at)
      .severity(kind.severity())
      .message(text)
      .build(),
  );
}

/// `text`, the string `one` gives, parsed as a `T`, which `what` names, through the one door a
/// Rust fragment is parsed through; or where a refusal stands, and why. A fragment past the limit
/// is refused at its string, and any other at the argument's name.
fn parse<T: Fragment>(one: &Given<'_>, text: &str, what: &str) -> Result<T, (Location, String)> {
  let name = one.name;
  fragment::parse::<T>(text).map_err(|refused| match refused {
    Refused::TooLong(length) => (
      one.value_at,
      format!(
        "`@rust({name}:)` holds {length} bytes, past the {} a Rust fragment may hold: each level \
         of nesting costs stack to parse and print, so write a longer one in Rust, behind a path \
         this string names",
        fragment::LIMIT
      ),
    ),
    Refused::Syntax(error) => (
      one.at,
      format!(
        "`@rust({name}:)` is not {what}: `{}` ({error})",
        excerpt(text)
      ),
    ),
    Refused::Keyword(bare) => (
      one.at,
      format!(
        "`@rust({name}:)` is not {what} in Rust 2024, the output's edition: `{}` names `{}`, a \
         keyword there: {}",
        excerpt(text),
        bare.word(),
        bare.advice()
      ),
    ),
  })
}

/// The first 64 characters of `text`, so that a message about a long value is bounded.
fn excerpt(text: &str) -> String {
  let mut chars = text.chars();
  let head: String = chars.by_ref().take(64).collect();
  if chars.next().is_some() {
    format!("{head}…")
  } else {
    head
  }
}

/// Whether a supplied package wrote `application`: a built-in package's own applications are none
/// of `@rust`'s to judge.
fn supplied(model: &Model, sources: &SourceMap, application: &Application<'_>) -> bool {
  sources
    .written_by(application.path_location())
    .is_some_and(|package| model.package(package).kind() != PackageKind::BuiltIn)
}

/// Whether `def` is an input object that its own package marks `@oneOf`.
pub(crate) fn is_one_of(model: &Model, sources: &SourceMap, def: Def<'_>) -> bool {
  if def.kind() != DefKind::InputObject {
    return false;
  }
  let one_of = model.builtins().one_of();
  let writer = model.module(def.module()).package();
  def.applications().iter().any(|&id| {
    #[cfg(test)]
    crate::steps::tick();
    let application = model.application(id);
    matches!(application.directive(), Resolution::Resolved(found) if found == one_of)
      && sources.written_by(application.path_location()) == Some(writer)
  })
}

#[cfg(test)]
mod tests;
