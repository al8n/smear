//! A union's members are nullable, are all input types or all output types, and none is the union
//! itself.
//!
//! In GraphQL a union's members are object types. In GraphQLx a member is a type of any kind: a
//! scalar, an enum, an input object, an interface, a list, an instantiation, a type parameter, an
//! alias, or another union, whose own members are then the outer union's. Three things are refused:
//!
//! - `union-member-non-null`: a member that is non-null. A value of a union is a value of one
//!   member, and whether there is one is written where the union is used. A member written with `!`
//!   is refused, and so is one that names an alias whose expansion is non-null, each at the member;
//!   and each instantiation that gives a non-null type to a type parameter that is a member, or
//!   that is passed on to one, at the argument, or at the occurrence for an argument a default
//!   fills. A collection's own definition that gives such a parameter its key or element, which
//!   every instantiation makes non-null, is refused once, where it gives it.
//! - `union-cycle`: a union that is one of its own flattened members. What the cycles are and which
//!   member closes each is `UnionFacts`' to answer; it is reported once for a group of unions, at
//!   the member that closes it.
//! - `mixed-union`: a union with a member that no input position takes beside one that no output
//!   position takes. What each member refuses, among what names no type parameter, is `UnionFacts`'
//!   to answer; it is reported once for a union, at the first member of the second side.
//!
//! Two members of one type are the implementation check's to refuse.
//!
//! A union is judged when a supplied package wrote it, and an occurrence or an application where it
//! is written. The rule reads the public model, `Model::unions`, and, through `positions::Derived`,
//! the two crate-private accessors that module names.

use core::cmp::Ordering;
use std::{collections::BTreeMap, format, string::String, vec::Vec};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  AliasTypeExpr, ApplicationId, Collection, Contribution, Cx, Def, DefId, DefKind, Diagnostic,
  DiagnosticBuilder, DiagnosticKind, Model, NamedTy, NamedTypeExpr, TyId, TyKind, TypeExpr,
  TypeExprId, TypeExprKind, Visitor,
  diagnostic::Excerpt,
  id::dense,
  positions::{
    Class, Derived, DerivedFill, Fill, Fits, Misfit, Mistake, Place, Positions, Taking,
    UnionMember, parameter, taking,
  },
  types::unions::{Closing, Sides},
};

use super::{Silence, supplied};

/// What the rule tells the author of a non-null member.
const NON_NULL_HELP: &str = "a union's member is never null: write `!` where the union is used \
                             instead";

/// What it tells the author of a collection that gives its key or element to a member.
const FORCED_HELP: &str = "a set's element and a map's key are non-null however they are written, \
                           and a union's member is nullable: give the member another type parameter";

/// What it tells the author of a union that contains itself.
const CYCLE_HELP: &str = "a union is no member of itself, directly or through other unions: hold \
                          it in a list, a collection or an object instead";

/// What it tells the author of a union of input and output types.
const MIXED_HELP: &str = "make every member an output type or every member an input type, and \
                          split the others into a union of their own";

/// Reports each member of a union that is non-null, each instantiation that makes one so, each
/// group of unions that contain one another, and each union of input and output types.
///
/// It reads a union's contributions in the `enter_def` hook, each occurrence in the `type_expr`
/// hook and each application in the `application` hook. It says nothing within a contribution whose
/// `has_errors()` is set: a phase already refused something in it, and a second diagnostic within
/// it would repeat the phase's.
///
/// It costs one look at each member of each union the walk enters, and one answer of what the
/// member refuses. When some union has a type parameter, it costs the table of where each type
/// parameter stands as well, found once for the walk, and one verdict for each distinct type an
/// occurrence or an application has or derives; with none, no instantiation makes a member
/// non-null, and it looks at no occurrence. Its messages quote names as excerpts, so each is
/// bounded whatever the names' lengths, and print no type.
#[derive(Default)]
pub(super) struct UnionMembers {
  /// Whether it says nothing at an occurrence.
  silence: Silence,
  /// Whether some union has a type parameter, which an instantiation can make non-null.
  generic: bool,
  /// Where each type parameter stands: found when `generic`.
  positions: Positions,
  /// Where, under a member of both sides, each lies.
  fits: Fits,
  /// Each type's own verdict, judged once: the slot of the first of its arguments that is non-null
  /// and stands as a union's member.
  verdicts: BTreeMap<TyId, Option<u32>>,
  /// What each type's fills derive, judged once for each count of written arguments.
  derived: Derived<u32>,
}

/// What an occurrence or an application is refused for.
#[derive(Clone, Copy)]
enum Found {
  /// Its type's own failure, at this slot.
  Own(u32),
  /// A failure among what its fill derives.
  Derived(Fill<u32>),
}

/// A type of one side alone, and where it is written.
#[derive(Clone, Copy)]
struct Sided {
  /// What it refuses.
  sides: Sides,
  /// Where it is written.
  at: Location,
}

/// The two types a member of both sides writes, in the order it writes them.
struct Halves {
  /// The earlier.
  earlier: Sided,
  /// The later.
  later: Sided,
}

impl Visitor for UnionMembers {
  fn begin(&mut self, cx: &mut Cx<'_>) {
    let model = cx.model();
    self.silence = Silence::of(cx);
    self.generic = model.unions().any_generic();
    self.positions = if self.generic {
      Positions::of(model, cx.sources())
    } else {
      Positions::default()
    };
    self.fits = Fits::of_members();
    self.verdicts = BTreeMap::new();
    self.derived = Derived::default();
  }

  fn enter_def(&mut self, cx: &mut Cx<'_>, def: DefId) {
    let model = cx.model();
    let definition = model.def(def);
    if definition.kind() != DefKind::Union || !supplied(cx, def) {
      return;
    }
    for report in non_null_members(model, definition) {
      cx.report(report);
    }
    if let Some(report) = cycle(model, definition) {
      cx.report(report);
    }
    if let Some(report) = self.mixed(model, definition) {
      cx.report(report);
    }
  }

  fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
    if !self.generic || self.silence.silenced(cx) {
      return;
    }
    let model = cx.model();
    let occurrence = model.type_expr(ty);
    if let Some(report) = self.forced(model, cx.def(), occurrence.location()) {
      cx.report(report);
    }
    let complete = occurrence.ty();
    match occurrence.kind() {
      TypeExprKind::Named(NamedTypeExpr { args: written, .. }) => {
        let Some(found) = self.judge(model, complete, dense(written.len())) else {
          return;
        };
        if let Some(report) =
          self.report(model, found, complete, Some(written), occurrence.location())
        {
          cx.report(report);
        }
      }
      TypeExprKind::Alias(AliasTypeExpr {
        def: alias,
        args: written,
      }) => {
        let Self {
          positions,
          verdicts,
          derived,
          ..
        } = self;
        let Some((expanded, slot)) =
          derived.alias_verdict(model, alias, complete, written, |next: TyId| {
            verdict(model, positions, verdicts, next)
          })
        else {
          return;
        };
        if let Some(report) = self.report(
          model,
          Found::Own(slot),
          expanded,
          None,
          occurrence.location(),
        ) {
          cx.report(report);
        }
      }
      TypeExprKind::List(_) | TypeExprKind::Param(_) | TypeExprKind::Unresolved => {}
    }
  }

  fn application(&mut self, cx: &mut Cx<'_>, application: ApplicationId) {
    if !self.generic
      || cx
        .contribution()
        .is_some_and(|part: Contribution<'_>| part.has_errors())
    {
      return;
    }
    let model = cx.model();
    let applied = model.application(application);
    if let Some(report) = self.forced(model, cx.def(), applied.path_location()) {
      cx.report(report);
    }
    let Some(complete) = applied.ty() else {
      return;
    };
    let written = applied.type_args();
    let Some(found) = self.judge(model, complete, dense(written.len())) else {
      return;
    };
    if let Some(report) = self.report(
      model,
      found,
      complete,
      Some(written),
      applied.path_location(),
    ) {
      cx.report(report);
    }
  }
}

/// A report of each member of `union`, of `model`, whose type is non-null, in a contribution no
/// phase refused something in.
fn non_null_members(model: &Model, union: Def<'_>) -> Vec<Diagnostic> {
  let mut reports: Vec<Diagnostic> = Vec::new();
  for part in union.contributions() {
    if part.has_errors() {
      continue;
    }
    for &member in part.union_members() {
      let occurrence = model.type_expr(member);
      if !model.ty(occurrence.ty()).non_null() {
        continue;
      }
      let message = format!(
        "the union `{}` has a non-null member",
        Excerpt(union.name().as_bytes())
      );
      reports.push(
        opened(
          DiagnosticKind::UnionMemberNonNull,
          occurrence.location(),
          message,
        )
        .help(NON_NULL_HELP)
        .build(),
      );
    }
  }
  reports
}

/// The report of the cycle that a member of `union`, of `model`, closes, when one does, in a
/// contribution no phase refused something in.
fn cycle(model: &Model, union: Def<'_>) -> Option<Diagnostic> {
  let facts = model.unions();
  let Closing { member, leaves } = facts.closes(union.id())?;
  let least = facts.cycle(union.id())?;
  let writes = |part: &Contribution<'_>| part.union_members().contains(&member);
  if union.contributions().find(writes)?.has_errors() {
    return None;
  }
  let name = Excerpt(union.name().as_bytes());
  let message = if least == union.id() {
    format!("the union `{name}` contains itself")
  } else {
    format!(
      "the union `{}` contains itself, through `{name}`",
      Excerpt(model.def(least).name().as_bytes())
    )
  };
  let mut report = opened(
    DiagnosticKind::UnionCycle,
    model.type_expr(member).location(),
    message,
  );
  if let Some(first) = leaves {
    report = report.label(
      model.type_expr(first).location(),
      "the cycle leaves it by this member",
    );
  }
  Some(report.help(CYCLE_HELP).build())
}

/// The report that `union` mixes input and output types, at `at`, labelled at `other`, a type of
/// the other side.
fn mixes(union: Def<'_>, at: Location, other: Option<Sided>) -> Diagnostic {
  let message = format!(
    "the union `{}` mixes input and output types",
    Excerpt(union.name().as_bytes())
  );
  let mut report = opened(DiagnosticKind::MixedUnion, at, message);
  if let Some(Sided { sides, at }) = other {
    report = report.label(
      at,
      if sides.no_input {
        "this is an output type, and no input type"
      } else {
        "this is an input type, and no output type"
      },
    );
  }
  report.help(MIXED_HELP).build()
}

/// A report of `kind` at `at`, saying `message`.
fn opened(kind: DiagnosticKind, at: Location, message: String) -> DiagnosticBuilder {
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(message)
    .primary_label(kind.title())
}

impl UnionMembers {
  /// The report of the first member of `union`, of `model`, that with those before it mixes types
  /// no input position takes and types no output position takes, in the contributions no phase
  /// refused something in: labelled at the first member of the other side, or, for one that is of
  /// both sides with none before it, within it, where it writes the two.
  fn mixed(&mut self, model: &Model, union: Def<'_>) -> Option<Diagnostic> {
    let facts = model.unions();
    // The first member that is of a side, which is one side alone.
    let mut first: Option<Sided> = None;
    let mut from: u32 = 0;
    for part in union.contributions() {
      let members = part.union_members();
      let start = from;
      // A member's place counts those of every contribution before it, one with an error too.
      from = from.saturating_add(dense(members.len()));
      if part.has_errors() {
        continue;
      }
      for (offset, &member) in members.iter().enumerate() {
        let sides = facts.member_sides(union.id(), start.saturating_add(dense(offset)));
        if sides == Sides::default() {
          continue;
        }
        let occurrence = model.type_expr(member);
        let at = occurrence.location();
        match first {
          Some(before) if before.sides == sides => {}
          Some(before) => return Some(mixes(union, at, Some(before))),
          None if sides.no_input && sides.no_output => {
            return Some(match self.halves(model, occurrence) {
              Some(Halves { earlier, later }) => mixes(union, later.at, Some(earlier)),
              None => mixes(union, at, None),
            });
          }
          None => first = Some(Sided { sides, at }),
        }
      }
    }
    None
  }

  /// Where `member`, a member of `model` that is of both sides, writes the type no input position
  /// takes and the one no output position takes; `None` when it writes the two at one place, a
  /// union's name.
  fn halves(&mut self, model: &Model, member: TypeExpr<'_>) -> Option<Halves> {
    let mut of = |class: Class, sides: Sides| -> Option<Sided> {
      let written = self
        .fits
        .misfit(model, member.ty(), class, Some(member.id()))
        .and_then(|misfit: Misfit| misfit.at)?;
      Some(Sided {
        sides,
        at: model.type_expr(written).location(),
      })
    };
    let output = of(
      Class::Input,
      Sides {
        no_input: true,
        no_output: false,
      },
    )?;
    let input = of(
      Class::Output,
      Sides {
        no_input: false,
        no_output: true,
      },
    )?;
    // Both lie in one written member, so in one source.
    let start = |half: Sided| half.at.span().map(|span: SimpleSpan| span.start());
    match start(output).cmp(&start(input)) {
      Ordering::Less => Some(Halves {
        earlier: output,
        later: input,
      }),
      Ordering::Greater => Some(Halves {
        earlier: input,
        later: output,
      }),
      Ordering::Equal => None,
    }
  }

  /// What an occurrence or an application whose type is `ty`, of `model`, and that writes
  /// `written` type arguments is refused for: its type's own failure, else one among what its
  /// fill derives.
  fn judge(&mut self, model: &Model, ty: TyId, written: u32) -> Option<Found> {
    let TyKind::Named(NamedTy { args, .. }) = model.ty(ty).kind() else {
      return None;
    };
    if args.is_empty() {
      return None;
    }
    let Self {
      positions,
      verdicts,
      derived,
      ..
    } = self;
    if let Some(slot) = verdict(model, positions, verdicts, ty) {
      return Some(Found::Own(slot));
    }
    derived
      .verdict(model, ty, written, |next: TyId| {
        verdict(model, positions, verdicts, next)
      })
      .map(Found::Derived)
  }

  /// The diagnostic of `found`, for an occurrence or an application whose type is `ty`, of `model`,
  /// that writes the type arguments `written`, `None` for what an occurrence of an alias makes,
  /// `whole` being where it is written: the occurrence, or an application's path.
  fn report(
    &self,
    model: &Model,
    found: Found,
    ty: TyId,
    written: Option<&[TypeExprId]>,
    whole: Location,
  ) -> Option<Diagnostic> {
    let (slot, derived) = match found {
      Found::Own(slot) => (slot, None),
      Found::Derived(Fill {
        slot: filled,
        ty: derived,
        verdict: slot,
      }) => (
        slot,
        Some(DerivedFill {
          slot: filled,
          ty: derived,
        }),
      ),
    };
    let Taking {
      def: taker,
      slot,
      lead,
      at,
      filled,
      ..
    } = taking(model, ty, written, whole, slot, derived)?;
    let UnionMember { union, .. } = self.positions.union_origin(taker, slot)?;
    let name = Excerpt(parameter(model, taker, slot).as_bytes());
    let message = format!(
      "{lead} a non-null type for its type parameter `{name}`, which is a member of the union `{}`",
      Excerpt(model.def(union).name().as_bytes())
    );
    let mut report = opened(DiagnosticKind::UnionMemberNonNull, at, message);
    if let Some(witness) = self.positions.witness(taker, slot, Place::UnionMember) {
      report = report.label(witness, format!("`{name}` stands here"));
    }
    if let Some(default) = filled {
      report = report.label(default, "filled from this default");
    }
    Some(report.help(NON_NULL_HELP).build())
  }

  /// The diagnostic of the mistake of `def`, of `model`, the definition the walk is in, when it is
  /// a collection that gives its key or element, nullable, to a union's member at `at`: `None`
  /// anywhere else, so that it is reported once, where the definition gives it. One lookup.
  fn forced(&self, model: &Model, def: Option<DefId>, at: Location) -> Option<Diagnostic> {
    let def = def?;
    let collection = model.def(def).collection()?;
    let Mistake {
      at: witness,
      union_member,
      ..
    } = self.positions.forced(def, Place::UnionMember)?;
    if witness != at {
      return None;
    }
    let UnionMember { union, occurrence } = union_member?;
    let (kind, part) = match collection {
      Collection::Set => ("set", "element"),
      Collection::Map => ("map", "key"),
    };
    let message = format!(
      "`{}`, the {part} of the {kind} `{}`, is non-null in every instantiation, and here it is a \
       member of the union `{}`",
      Excerpt(parameter(model, def, 0).as_bytes()),
      Excerpt(model.def(def).name().as_bytes()),
      Excerpt(model.def(union).name().as_bytes())
    );
    Some(
      opened(DiagnosticKind::UnionMemberNonNull, at, message)
        .label(
          model.type_expr(occurrence).location(),
          "the member it stands as",
        )
        .help(FORCED_HELP)
        .build(),
    )
  }
}

/// The slot of the first argument of `ty`, of `model`, in order, that is non-null and that stands
/// as a union's member by `positions`; `verdicts` keeps each type's answer.
fn verdict(
  model: &Model,
  positions: &Positions,
  verdicts: &mut BTreeMap<TyId, Option<u32>>,
  ty: TyId,
) -> Option<u32> {
  if let Some(kept) = verdicts.get(&ty) {
    return *kept;
  }
  let mut found: Option<u32> = None;
  if let TyKind::Named(NamedTy { def, args }) = model.ty(ty).kind() {
    found = args
      .iter()
      .zip(0..)
      .find(|&(argument, slot): &(&TyId, u32)| {
        model.ty(*argument).non_null() && positions.witness(def, slot, Place::UnionMember).is_some()
      })
      .map(|(_, slot): (&TyId, u32)| slot);
  }
  verdicts.insert(ty, found);
  found
}
