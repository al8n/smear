//! A union's members are nullable, acyclic, and all of one side (input or output).
//!
//! GraphQLx generalizes unions to hold types of any kind — scalars, enums, input objects, objects,
//! interfaces, lists, instantiations, type parameters, aliases, and other unions — subject to
//! three checks where a union is defined (plus non-null substitution at generic instantiations):
//!
//! - `smear::graphqlx::union-member-non-null`: no member may be non-null (written with `!`,
//!   expanded from a non-null type alias, or substituted with a non-null type argument); a chosen
//!   member is never null, and nullability is written where the union is used.
//! - `smear::graphqlx::union-cycle`: no union may contain itself as a member, directly or through
//!   other unions. Reported once per cyclic group, at the member that closes the cycle. A union
//!   inside a list, collection, or object member is no cycle.
//! - `smear::graphqlx::mixed-union`: after flattening non-cyclic nested unions, among closed
//!   members (naming no type parameter), no union may mix members that no input position takes
//!   beside members that no output position takes. Reported at the first member of the second
//!   side, labelled at one of the first.

use std::{
  collections::{BTreeMap, BTreeSet, btree_map::Entry},
  format, vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::{
  graphqlx::{
    AliasTypeExpr, ApplicationId, Collection, Contribution, Cx, DefId, DefKind, Diagnostic,
    DiagnosticKind, Model, NamedTy, NamedTypeExpr, TyId, TyKind, TypeExprId, TypeExprKind, Visitor,
    diagnostic::Excerpt,
    id::dense,
    positions::{
      Class, Derived, DerivedFill, Fill, Fits, Mistake, Place, Positions, Taking, parameter,
      taking, union_member_targets, union_relay_slots,
    },
  },
  kernel::scc,
};

use super::{Silence, supplied};

/// Help for a non-null union member.
const NON_NULL_HELP: &str = "a chosen union member is never null; write `!` where the union is \
                             used instead";

/// Help when a collection's key or element is passed to a union member position.
const FORCED_HELP: &str = "a set's element and a map's key are non-null however they are written, \
                           and a union member must be nullable: do not pass the key or element to \
                           a union member";

/// Help for a union membership cycle.
const CYCLE_HELP: &str = "a union cannot contain itself directly or through other unions; wrap it \
                          in a list, collection, or object type instead";

/// Help for a union mixing input-only and output-only members.
const MIXED_HELP: &str = "every member of a union must be an output type or every member must be \
                          an input type; split input and output members into separate unions";

/// Reports `union-member-non-null`, `union-cycle`, and `mixed-union` across union definitions and
/// generic instantiations.
#[derive(Default)]
pub(super) struct UnionMembers {
  /// Whether it says nothing at an occurrence.
  silence: Silence,
  /// Where each type parameter stands (for `Place::UnionMember`).
  positions: Positions,
  /// Whether closed types fit `Class::Input` / `Class::Output`.
  fits: Fits,
  /// Each type's own `Place::UnionMember` non-null verdict, judged once.
  verdicts: BTreeMap<TyId, Option<u32>>,
  /// What each type's fills derive, judged once for each count of written arguments.
  derived: Derived<u32>,
  /// Unions belonging to a cyclic membership SCC (not flattened).
  cyclic: BTreeSet<DefId>,
  /// Closing member of each cyclic SCC, keyed by the union owning that member.
  cycle_closes: BTreeMap<DefId, CycleClose>,
}

/// The member that closes a cyclic union SCC back to its least union.
#[derive(Clone, Copy)]
struct CycleClose {
  /// The closing member occurrence (owned by the map key union).
  closing: TypeExprId,
  /// The least union in the SCC.
  root: DefId,
  /// The first outgoing member from `root` on the cycle (`None` for a self-cycle).
  first_edge: Option<TypeExprId>,
}

/// Which side a closed union member belongs to exclusively.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Side {
  /// Fits `Class::Input`, fails `Class::Output` (e.g. an input object).
  InputOnly,
  /// Fits `Class::Output`, fails `Class::Input` (e.g. an object or interface).
  OutputOnly,
}

/// What an occurrence or application is refused for (`Place::UnionMember`).
#[derive(Clone, Copy)]
enum Found {
  Own(u32),
  Derived(Fill<u32>),
}

impl Visitor for UnionMembers {
  fn begin(&mut self, cx: &mut Cx<'_>) {
    let model = cx.model();
    self.silence = Silence::of(cx);
    self.positions = Positions::of(model, cx.sources());
    self.fits = Fits::default();
    self.verdicts = BTreeMap::new();
    self.derived = Derived::default();
    self.cyclic.clear();
    self.cycle_closes.clear();
    self.find_cycles(model);
  }

  fn enter_def(&mut self, cx: &mut Cx<'_>, def: DefId) {
    let model = cx.model();
    let definition = model.def(def);
    if definition.kind() != DefKind::Union || !supplied(cx, def) {
      return;
    }
    let union_name = Excerpt(definition.name().as_bytes());

    // 1. Direct non-null union members (including non-null type aliases).
    for part in definition.contributions() {
      if part.has_errors() {
        continue;
      }
      for &member in part.union_members() {
        let occurrence = model.type_expr(member);
        if model.ty(occurrence.ty()).non_null() {
          let kind = DiagnosticKind::UnionMemberNonNull;
          cx.report(
            Diagnostic::builder(kind.code(), occurrence.location())
              .severity(kind.severity())
              .message(format!("the union `{union_name}` has a non-null member"))
              .primary_label(kind.title())
              .help(NON_NULL_HELP)
              .build(),
          );
        }
      }
    }

    // 2. Union membership cycle, once per cyclic SCC at its closing member.
    if let Some(&close) = self.cycle_closes.get(&def) {
      let closing_clean = definition
        .contributions()
        .find(|part: &Contribution<'_>| part.union_members().contains(&close.closing))
        .is_some_and(|part: Contribution<'_>| !part.has_errors());
      if closing_clean {
        let kind = DiagnosticKind::UnionCycle;
        let at = model.type_expr(close.closing).location();
        let message = if close.root == def {
          format!("the union `{union_name}` contains itself as a member")
        } else {
          format!(
            "the union `{}` contains itself as a member through `{union_name}`",
            Excerpt(model.def(close.root).name().as_bytes())
          )
        };
        let mut report = Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(message)
          .primary_label(kind.title());
        if let Some(first) = close.first_edge {
          report = report.label(model.type_expr(first).location(), "cycle starts here");
        }
        cx.report(report.help(CYCLE_HELP).build());
      }
    }

    // 3. Mixed input/output closed members after flattening non-cyclic unions.
    let mut first: Option<(Side, Location)> = None;
    'contributions: for part in definition.contributions() {
      if part.has_errors() {
        continue;
      }
      for &member in part.union_members() {
        let occurrence = model.type_expr(member);
        let ty = occurrence.ty();
        if let TyKind::Named(NamedTy { def: target, .. }) = model.ty(ty).kind()
          && self.cyclic.contains(&target)
        {
          continue;
        }
        let (not_input, not_output) = if model.ty(ty).is_closed() {
          (
            !self.fits.fits(model, ty, Class::Input),
            !self.fits.fits(model, ty, Class::Output),
          )
        } else {
          self.open_member_closed_sides(model, ty)
        };
        match (not_input, not_output) {
          (false, false) => {}
          (true, false) => match first {
            None => first = Some((Side::OutputOnly, occurrence.location())),
            Some((Side::OutputOnly, _)) => {}
            Some((Side::InputOnly, first_loc)) => {
              let kind = DiagnosticKind::MixedUnion;
              cx.report(
                Diagnostic::builder(kind.code(), occurrence.location())
                  .severity(kind.severity())
                  .message(format!(
                    "the union `{union_name}` mixes input and output types"
                  ))
                  .primary_label(kind.title())
                  .label(
                    first_loc,
                    "this member is an input type, not an output type",
                  )
                  .help(MIXED_HELP)
                  .build(),
              );
              break 'contributions;
            }
          },
          (false, true) => match first {
            None => first = Some((Side::InputOnly, occurrence.location())),
            Some((Side::InputOnly, _)) => {}
            Some((Side::OutputOnly, first_loc)) => {
              let kind = DiagnosticKind::MixedUnion;
              cx.report(
                Diagnostic::builder(kind.code(), occurrence.location())
                  .severity(kind.severity())
                  .message(format!(
                    "the union `{union_name}` mixes input and output types"
                  ))
                  .primary_label(kind.title())
                  .label(
                    first_loc,
                    "this member is an output type, not an input type",
                  )
                  .help(MIXED_HELP)
                  .build(),
              );
              break 'contributions;
            }
          },
          (true, true) => {
            let kind = DiagnosticKind::MixedUnion;
            if let Some((side, first_loc)) = first {
              let first_label = match side {
                Side::InputOnly => "this member is an input type, not an output type",
                Side::OutputOnly => "this member is an output type, not an input type",
              };
              cx.report(
                Diagnostic::builder(kind.code(), occurrence.location())
                  .severity(kind.severity())
                  .message(format!(
                    "the union `{union_name}` mixes input and output types"
                  ))
                  .primary_label(kind.title())
                  .label(first_loc, first_label)
                  .help(MIXED_HELP)
                  .build(),
              );
            } else {
              let in_loc = self
                .fits
                .misfit(model, ty, Class::Input, Some(member))
                .and_then(|m| m.at)
                .map(|te| model.type_expr(te).location());
              let out_loc = self
                .fits
                .misfit(model, ty, Class::Output, Some(member))
                .and_then(|m| m.at)
                .map(|te| model.type_expr(te).location());
              let mut report = match (in_loc, out_loc) {
                (Some(a), Some(b)) if a != b => {
                  let (earlier, earlier_label, later) =
                    if a.span().map(|s| s.start()) <= b.span().map(|s| s.start()) {
                      (a, "this member is an output type, not an input type", b)
                    } else {
                      (b, "this member is an input type, not an output type", a)
                    };
                  Diagnostic::builder(kind.code(), later)
                    .severity(kind.severity())
                    .message(format!(
                      "the union `{union_name}` mixes input and output types"
                    ))
                    .primary_label(kind.title())
                    .label(earlier, earlier_label)
                }
                _ => Diagnostic::builder(kind.code(), occurrence.location())
                  .severity(kind.severity())
                  .message(format!(
                    "the union `{union_name}` mixes input and output types"
                  ))
                  .primary_label(kind.title()),
              };
              report = report.help(MIXED_HELP);
              cx.report(report.build());
            }
            break 'contributions;
          }
        }
      }
    }
  }

  fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
    if self.silence.silenced(cx) {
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
    if cx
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

impl UnionMembers {
  /// Returns `(has_output_only, has_input_only)` across all closed flattened members reachable
  /// from an open member `root`, descending through open non-cyclic unions while skipping
  /// parameter-dependent non-union leaves (such as `T` or `Box<T>`) per §4.7.
  fn open_member_closed_sides(&mut self, model: &Model, root: TyId) -> (bool, bool) {
    let Self { cyclic, fits, .. } = self;
    let mut has_output_only = false;
    let mut has_input_only = false;
    let mut seen_closed: BTreeSet<TyId> = BTreeSet::new();
    let mut seen_open_unions: BTreeSet<TyId> = BTreeSet::new();

    enum Work {
      Closed(TyId),
      OpenUnion { def: DefId, args: Vec<Option<TyId>> },
    }

    let mut stack: Vec<Work> = Vec::new();
    let enqueue = |ty: TyId,
                   env_def: Option<DefId>,
                   env_args: &[Option<TyId>],
                   stack: &mut Vec<Work>,
                   seen_closed: &mut BTreeSet<TyId>,
                   seen_open_unions: &mut BTreeSet<TyId>| {
      let resolved = match model.ty(ty).kind() {
        TyKind::Param(param) if Some(param.def()) == env_def => {
          match env_args.get(param.index() as usize).copied().flatten() {
            Some(bound) => bound,
            None => return,
          }
        }
        _ => ty,
      };
      let info = model.ty(resolved);
      if info.is_closed() {
        if let TyKind::Named(NamedTy { def: target, .. }) = info.kind()
          && cyclic.contains(&target)
        {
          return;
        }
        if seen_closed.insert(resolved) {
          stack.push(Work::Closed(resolved));
        }
        return;
      }
      if let TyKind::Named(NamedTy { def: u_def, args }) = info.kind()
        && model.def(u_def).kind() == DefKind::Union
        && !cyclic.contains(&u_def)
        && seen_open_unions.insert(resolved)
      {
        let mapped: Vec<Option<TyId>> = args
          .iter()
          .map(|&arg| match model.ty(arg).kind() {
            TyKind::Param(param) if Some(param.def()) == env_def => {
              env_args.get(param.index() as usize).copied().flatten()
            }
            _ if model.ty(arg).is_closed() => Some(arg),
            TyKind::Named(NamedTy { def: arg_def, .. })
              if model.def(arg_def).kind() == DefKind::Union && !cyclic.contains(&arg_def) =>
            {
              Some(arg)
            }
            _ => None,
          })
          .collect();
        stack.push(Work::OpenUnion {
          def: u_def,
          args: mapped,
        });
      }
    };

    enqueue(
      root,
      None,
      &[],
      &mut stack,
      &mut seen_closed,
      &mut seen_open_unions,
    );

    while let Some(item) = stack.pop() {
      match item {
        Work::Closed(ty) => {
          has_output_only |= !fits.fits(model, ty, Class::Input);
          has_input_only |= !fits.fits(model, ty, Class::Output);
          if has_output_only && has_input_only {
            break;
          }
        }
        Work::OpenUnion { def: u_def, args } => {
          for part in model.def(u_def).contributions() {
            if part.has_errors() {
              continue;
            }
            for &m in part.union_members() {
              let m_ty = model.type_expr(m).ty();
              enqueue(
                m_ty,
                Some(u_def),
                &args,
                &mut stack,
                &mut seen_closed,
                &mut seen_open_unions,
              );
            }
          }
        }
      }
    }

    (has_output_only, has_input_only)
  }

  /// Finds every cyclic union membership SCC and the member that closes its shortest cycle back
  /// to the SCC's least union.
  fn find_cycles(&mut self, model: &Model) {
    let unions: Vec<DefId> = model
      .defs()
      .into_iter()
      .filter(|def: &DefId| model.def(*def).kind() == DefKind::Union)
      .collect();
    if unions.is_empty() {
      return;
    }
    let relay_slots = union_relay_slots(model, &unions);
    let least = scc::components(unions.len(), |index: usize, reaches: &mut Vec<u32>| {
      let def = unions[index];
      for &member in model.def(def).union_members() {
        union_member_targets(
          model,
          model.type_expr(member).ty(),
          &unions,
          &relay_slots,
          reaches,
        );
      }
    });
    let mut sizes: Vec<u32> = vec![0; unions.len()];
    for &root in &least {
      if let Some(count) = sizes.get_mut(root as usize) {
        *count = count.saturating_add(1);
      }
    }
    let mut targets: Vec<u32> = Vec::new();
    let mut cyclic_roots: Vec<usize> = Vec::new();
    for (index, &def) in unions.iter().enumerate() {
      let root = least[index] as usize;
      let multi = sizes.get(root).copied().unwrap_or(0) > 1;
      let self_edge = !multi
        && root == index
        && model.def(def).union_members().iter().any(|&member| {
          targets.clear();
          union_member_targets(
            model,
            model.type_expr(member).ty(),
            &unions,
            &relay_slots,
            &mut targets,
          );
          targets.contains(&dense(index))
        });
      if multi || self_edge {
        self.cyclic.insert(def);
        if root == index {
          cyclic_roots.push(root);
        }
      }
    }
    for root in cyclic_roots {
      let root_def = unions[root];
      // Direct self-cycle (including through relaying union parameters) takes precedence.
      if let Some(&self_member) = model.def(root_def).union_members().iter().find(|&&member| {
        targets.clear();
        union_member_targets(
          model,
          model.type_expr(member).ty(),
          &unions,
          &relay_slots,
          &mut targets,
        );
        targets.contains(&dense(root))
      }) {
        self.cycle_closes.insert(
          root_def,
          CycleClose {
            closing: self_member,
            root: root_def,
            first_edge: None,
          },
        );
        continue;
      }
      // BFS within the SCC from `root` to find the shortest cycle back to `root`.
      let mut parent: BTreeMap<usize, (usize, TypeExprId)> = BTreeMap::new();
      let mut queue: Vec<usize> = vec![root];
      let mut head = 0usize;
      let mut closed: Option<(usize, TypeExprId)> = None;
      while let Some(&cur) = queue.get(head) {
        head = head.saturating_add(1);
        for &member in model.def(unions[cur]).union_members() {
          targets.clear();
          union_member_targets(
            model,
            model.type_expr(member).ty(),
            &unions,
            &relay_slots,
            &mut targets,
          );
          for &target_u32 in &targets {
            let next = target_u32 as usize;
            if least[next] as usize != root {
              continue;
            }
            if next == root {
              closed = Some((cur, member));
              break;
            }
            if let Entry::Vacant(slot) = parent.entry(next) {
              slot.insert((cur, member));
              queue.push(next);
            }
          }
          if closed.is_some() {
            break;
          }
        }
        if closed.is_some() {
          break;
        }
      }
      if let Some((closing_idx, closing_member)) = closed {
        let mut cursor = closing_idx;
        let mut first_edge = None;
        while let Some(&(prev, edge)) = parent.get(&cursor) {
          if prev == root {
            first_edge = Some(edge);
            break;
          }
          cursor = prev;
        }
        self.cycle_closes.insert(
          unions[closing_idx],
          CycleClose {
            closing: closing_member,
            root: root_def,
            first_edge,
          },
        );
      }
    }
  }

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
    let (union_def, _) = self
      .positions
      .union_origin(taker, slot, Place::UnionMember)?;
    let name = Excerpt(parameter(model, taker, slot).as_bytes());
    let kind = DiagnosticKind::UnionMemberNonNull;
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "{lead} a non-null type for its type parameter `{name}`, which is a member of the union \
         `{}`",
        Excerpt(model.def(union_def).name().as_bytes())
      ))
      .primary_label(kind.title());
    if let Some(witness) = self.positions.witness(taker, slot, Place::UnionMember) {
      report = report.label(witness, format!("`{name}` stands here"));
    }
    if let Some(default) = filled {
      report = report.label(default, "filled from this default");
    }
    Some(report.help(NON_NULL_HELP).build())
  }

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
    let (union_def, member_expr) = union_member?;
    let (kind_word, part) = match collection {
      Collection::Set => ("set", "element"),
      Collection::Map => ("map", "key"),
    };
    let kind = DiagnosticKind::UnionMemberNonNull;
    Some(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(format!(
          "`{}`, the {part} of the {kind_word} `{}`, is non-null in every instantiation, and here \
           it is a member of the union `{}`",
          Excerpt(parameter(model, def, 0).as_bytes()),
          Excerpt(model.def(def).name().as_bytes()),
          Excerpt(model.def(union_def).name().as_bytes())
        ))
        .primary_label(kind.title())
        .label(
          model.type_expr(member_expr).location(),
          "the union member it stands as",
        )
        .help(FORCED_HELP)
        .build(),
    )
  }
}

/// The slot of the first argument of `ty`, in order, at a slot that stands as a union member, that
/// is non-null; `verdicts` keeps each type's answer.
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
    for (slot, argument) in args.iter().enumerate() {
      let slot = dense(slot);
      if model.ty(*argument).non_null()
        && positions.witness(def, slot, Place::UnionMember).is_some()
      {
        found = Some(slot);
        break;
      }
    }
  }
  verdicts.insert(ty, found);
  found
}
