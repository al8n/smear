//! Derived instantiations, design Z's D11: an instantiation's entries and members, and the
//! arguments it makes required, at each instantiation the closure coercion built derives, reported
//! at the written occurrence that derives it.
//!
//! Each instantiation the closure derives whose definition does not grow is judged as an
//! occurrence's type is, by the same verdicts, kept by type and paid from the phase's budget: its
//! distinct written entries and members compared under its arguments, when its definition is
//! listed; and the arguments its definition's fields add beside their interfaces' fields, typed by
//! its own bare nullable type parameter, which it makes required where its argument for that
//! parameter is non-null. Each occurrence of a root a supplied package writes, and each application
//! of one, in id order, whose own verdict holds, reports the failing instantiation of least index
//! its expansion reaches, as the closure's blame finds it: two entries, or two members, of one type
//! there, `duplicate-implements-interface` or `duplicate-union-member`, at most one of each,
//! labelled at the type or the application that derives the instantiation and at the two; an
//! argument made required, `unexpected-required-argument`, labelled there, at the argument and at
//! the interface's field; or a stop, `resource-limit`. A derived instantiation of a definition that
//! grows is not judged, nor is what only it derives. The report pass reads each occurrence and
//! application once, finding its root by its type, whose nullable form is found once for each type
//! and kept: so repeated occurrences of a wide type cost a lookup each.
//!
//! A failure is reported, as design Z's section 4.9 says, at each written occurrence whose
//! expansion holds the failing instantiation, once for each such occurrence: so a duplicate at an
//! open occurrence, `Either<T, T>` in `Outer<T>`, is reported where it is written, by the
//! occurrences' pass, and again at each closed written root that derives a failing instantiation of
//! it, `Outer<User>` and `Outer<Order>`, labelled at the type that derives it. That is by design:
//! reporting a failure more than once is acceptable, and losing one is not. A `resource-limit` is
//! the one exception: it is said once for each written occurrence and kind of limit, whichever
//! phase or path meets it there first, each phase's step budget a kind of its own and a limit on
//! types one kind across the phases. A root whose failure blamed is a stop of a kind said where it
//! is already reports its first confirmed failure instead, so that a stop said once hides nothing.

use std::{collections::BTreeMap, format, string::String, vec, vec::Vec};

use tokora::diagnostic::Location;

use super::{Comparison, Implementing, Latent, List, Made, Twin, Verdict, labelled};
use crate::graphqlx::{
  code::schema,
  diagnostic::{DefName, Diagnostic, Excerpt},
  id::{ApplicationId, DefId, TyId, TypeExprId},
  model::{Applied, Occurrence, Resolution, Shape, Written},
  set::ROOT,
  types::{
    Spent, Stop,
    closure::{Blame, Closure, DERIVES, Node, Place},
  },
};

/// What each node of the closure reaches that fails, for each of the phase's two checks.
struct Blamed {
  /// Two entries or two members of one type, or a stop.
  met: Vec<Option<Blame>>,
  /// An argument made required, or a stop.
  made: Vec<Option<Blame>>,
  /// The same of the confirmed failures alone, two entries or two members of one type, when a
  /// limit stopped a comparison.
  met_confirmed: Option<Vec<Option<Blame>>>,
  /// The same of the confirmed failures alone, an argument made required, when a limit stopped
  /// one's check.
  made_confirmed: Option<Vec<Option<Blame>>>,
}

impl Implementing<'_> {
  /// Judges each instantiation the closure derives, and reports, at each occurrence and each
  /// application of a root whose own verdict holds, the failing instantiation its expansion reaches
  /// first. The closure is the type services' no longer: nothing after this phase reads it.
  pub(super) fn derived(&mut self) {
    let closure = core::mem::take(&mut self.types.closure);
    if closure.is_empty() {
      return;
    }
    let mut meeting: Vec<u32> = Vec::new();
    let mut making: Vec<u32> = Vec::new();
    let mut met: Vec<u32> = Vec::new();
    let mut made: Vec<u32> = Vec::new();
    for at in 0..closure.len() {
      let Some(node) = closure.node(at) else {
        break;
      };
      if node.written || node.grows {
        continue;
      }
      if let Some(listed) = self.listed(node.def) {
        match self.verdict(node.ty, node.def, listed) {
          Verdict::Compared(Comparison {
            entries: None,
            members: None,
          }) => {}
          Verdict::Compared(_) => {
            meeting.push(at);
            met.push(at);
          }
          Verdict::Stopped(_) => meeting.push(at),
        }
      }
      match self.made_by(node.ty, node.def) {
        Made::Nothing => {}
        Made::Required(_) => {
          making.push(at);
          made.push(at);
        }
        Made::Stopped(_) => making.push(at),
      }
    }
    if meeting.is_empty() && making.is_empty() {
      return;
    }
    let blamed = Blamed {
      met: closure.blame(&meeting),
      made: closure.blame(&making),
      met_confirmed: (met.len() < meeting.len()).then(|| closure.blame(&met)),
      made_confirmed: (made.len() < making.len()).then(|| closure.blame(&made)),
    };
    let supplied = self.sources.package_sources(ROOT).start();
    // The root of each type an occurrence or an application has, by that type, either nullness.
    let mut roots: BTreeMap<TyId, Option<u32>> = BTreeMap::new();
    let mut alias_blamed: BTreeMap<TyId, Option<(DefId, TyId)>> = BTreeMap::new();
    let mut fill_blamed: BTreeMap<u32, Option<(DefId, TyId)>> = BTreeMap::new();
    let mut stack: Vec<crate::graphqlx::types::TyCursor> = Vec::new();
    for index in 0..self.builder.type_expr_count() {
      let id = TypeExprId::new(index);
      let Some((written, ty, at)) = self
        .builder
        .occurrence(id)
        .map(|occurrence: Occurrence<'_>| (occurrence.written, occurrence.ty, occurrence.location))
      else {
        continue;
      };
      let Some(ty) = ty else {
        continue;
      };
      if at.source() < supplied {
        continue;
      }
      match written {
        Written::Named(def) => {
          self.report_derived(&closure, &blamed, &mut roots, at, def, ty);
          if let Some(node) = self.builder.occurrence_alias_fill(id)
            && let Some((def, target)) = self.alias_fill_blamed_target(
              &closure,
              &blamed,
              &mut roots,
              &mut alias_blamed,
              &mut fill_blamed,
              &mut stack,
              node,
            )
          {
            self.report_derived(&closure, &blamed, &mut roots, at, def, target);
          }
        }
        Written::Alias(_) => {
          let mut hit = self.alias_blamed_target(
            &closure,
            &blamed,
            &mut roots,
            &mut alias_blamed,
            &mut stack,
            ty,
          );
          if hit.is_none()
            && let Some(node) = self.builder.occurrence_alias_fill(id)
          {
            hit = self.alias_fill_blamed_target(
              &closure,
              &blamed,
              &mut roots,
              &mut alias_blamed,
              &mut fill_blamed,
              &mut stack,
              node,
            );
          }
          if let Some((def, target)) = hit {
            self.report_derived(&closure, &blamed, &mut roots, at, def, target);
          }
        }
        Written::Param(_) | Written::List(_) | Written::Unresolved => {}
      }
    }
    for index in 0..self.builder.application_count() {
      let application = ApplicationId::new(index);
      let (
        Some(Applied {
          directive: Resolution::Resolved(def),
          at,
          ..
        }),
        Some(ty),
      ) = (
        self.builder.applied(application),
        self.builder.application_ty(application),
      )
      else {
        continue;
      };
      if at.source() >= supplied {
        self.report_derived(&closure, &blamed, &mut roots, at, def, ty);
        if let Some(node) = self.builder.application_alias_fill(application)
          && let Some((def, target)) = self.alias_fill_blamed_target(
            &closure,
            &blamed,
            &mut roots,
            &mut alias_blamed,
            &mut fill_blamed,
            &mut stack,
            node,
          )
        {
          self.report_derived(&closure, &blamed, &mut roots, at, def, target);
        }
      }
    }
  }

  /// What `ty`, an instantiation of `def`, makes required of the arguments `def`'s fields add
  /// beside their interfaces' fields: kept by the type, made the first time it is asked, as an
  /// occurrence's is.
  fn made_by(&mut self, ty: TyId, def: DefId) -> Made {
    let from = self
      .latent
      .partition_point(|latent: &Latent| latent.def < def);
    let to = self
      .latent
      .partition_point(|latent: &Latent| latent.def <= def);
    if from == to {
      return Made::Nothing;
    }
    if let Some(&known) = self.made.get(&ty) {
      return known;
    }
    let found = self.make(ty, from, to);
    self.made.insert(ty, found);
    found
  }

  /// Finds and memoizes the first closed generic instantiation inside `root` whose closure root
  /// has a blamed derived failure in `blamed`, traversing open outer nodes as well as closed ones.
  fn alias_blamed_target(
    &self,
    closure: &Closure,
    blamed: &Blamed,
    roots: &mut BTreeMap<TyId, Option<u32>>,
    cache: &mut BTreeMap<TyId, Option<(DefId, TyId)>>,
    stack: &mut Vec<crate::graphqlx::types::TyCursor>,
    root: TyId,
  ) -> Option<(DefId, TyId)> {
    if let Some(&cached) = cache.get(&root) {
      return cached;
    }
    let settle =
      |ty: TyId, roots: &mut BTreeMap<TyId, Option<u32>>| -> Option<Option<(DefId, TyId)>> {
        match self.builder.ty_shape(ty) {
          Some(Shape::Named(def)) => {
            if self.builder.type_param_count(def) > 0 && self.builder.ty_closed(ty) {
              let found = if let Some(&known) = roots.get(&ty) {
                known
              } else {
                let nullable = if self.builder.ty_non_null(ty) {
                  self
                    .builder
                    .find_named(def, self.builder.ty_args(ty), false)
                    .unwrap_or(ty)
                } else {
                  ty
                };
                let found = closure.find(nullable);
                roots.insert(ty, found);
                found
              };
              if let Some(root_idx) = found {
                let r = root_idx as usize;
                let has_blame = blamed.met.get(r).copied().flatten().is_some()
                  || blamed.made.get(r).copied().flatten().is_some();
                if has_blame {
                  return Some(Some((def, ty)));
                }
              }
            }
            if self.builder.ty_args(ty).is_empty() {
              Some(None)
            } else {
              None
            }
          }
          Some(Shape::List(_)) => None,
          Some(Shape::Param(_) | Shape::Unresolved) | None => Some(None),
        }
      };
    if let Some(answer) = settle(root, roots) {
      cache.insert(root, answer);
      return answer;
    }
    stack.clear();
    stack.push(crate::graphqlx::types::TyCursor { ty: root, next: 0 });
    while let Some(&crate::graphqlx::types::TyCursor { ty, next }) = stack.last() {
      let child = match self.builder.ty_shape(ty) {
        Some(Shape::Named(_)) => self.builder.ty_args(ty).get(next as usize).copied(),
        Some(Shape::List(element)) => (next == 0).then_some(element),
        _ => None,
      };
      let Some(child) = child else {
        cache.insert(ty, None);
        stack.pop();
        continue;
      };
      match cache.get(&child).copied() {
        Some(Some(hit)) => {
          cache.insert(ty, Some(hit));
          stack.pop();
        }
        Some(None) => {
          if let Some(top) = stack.last_mut() {
            top.next = next.saturating_add(1);
          }
        }
        None => match settle(child, roots) {
          Some(answer) => {
            cache.insert(child, answer);
          }
          None => stack.push(crate::graphqlx::types::TyCursor { ty: child, next: 0 }),
        },
      }
    }
    cache.get(&root).copied().flatten()
  }

  /// Memoized iterative post-order DAG walk finding the first blamed derived target under an
  /// omitted-default alias fill DAG node.
  #[allow(
    clippy::too_many_arguments,
    reason = "borrows the derived-check caches from derived() without reallocating"
  )]
  fn alias_fill_blamed_target(
    &self,
    closure: &Closure,
    blamed: &Blamed,
    roots: &mut BTreeMap<TyId, Option<u32>>,
    ty_cache: &mut BTreeMap<TyId, Option<(DefId, TyId)>>,
    fill_cache: &mut BTreeMap<u32, Option<(DefId, TyId)>>,
    stack: &mut Vec<crate::graphqlx::types::TyCursor>,
    root_node: u32,
  ) -> Option<(DefId, TyId)> {
    if let Some(&cached) = fill_cache.get(&root_node) {
      return cached;
    }
    let settle_node = |node: u32,
                       roots: &mut BTreeMap<TyId, Option<u32>>,
                       ty_cache: &mut BTreeMap<TyId, Option<(DefId, TyId)>>,
                       stack: &mut Vec<crate::graphqlx::types::TyCursor>|
     -> Option<Option<(DefId, TyId)>> {
      let Some(fill) = self.builder.alias_fill_node(node) else {
        return Some(None);
      };
      for &slot_ty in fill.own_tys {
        if let Some(hit) =
          self.alias_blamed_target(closure, blamed, roots, ty_cache, stack, slot_ty)
        {
          return Some(Some(hit));
        }
      }
      if fill.children.is_empty() {
        Some(None)
      } else {
        None
      }
    };
    if let Some(answer) = settle_node(root_node, roots, ty_cache, stack) {
      fill_cache.insert(root_node, answer);
      return answer;
    }
    let mut node_stack: Vec<(u32, usize)> = vec![(root_node, 0)];
    while let Some(&(node, next)) = node_stack.last() {
      let child = self
        .builder
        .alias_fill_node(node)
        .and_then(|fill| fill.children.get(next).copied());
      let Some(child) = child else {
        fill_cache.insert(node, None);
        node_stack.pop();
        continue;
      };
      match fill_cache.get(&child).copied() {
        Some(Some(hit)) => {
          fill_cache.insert(node, Some(hit));
          node_stack.pop();
        }
        Some(None) => {
          if let Some(top) = node_stack.last_mut() {
            top.1 = next.saturating_add(1);
          }
        }
        None => match settle_node(child, roots, ty_cache, stack) {
          Some(answer) => {
            fill_cache.insert(child, answer);
          }
          None => node_stack.push((child, 0)),
        },
      }
    }
    fill_cache.get(&root_node).copied().flatten()
  }

  /// Reports at `at`, an occurrence or an application of `ty`, an instantiation of `user`, what its
  /// expansion reaches first that fails, for each check whose own verdict at `ty` holds, when `ty`
  /// is a closed named type of `user` and a root of `closure`: found through `roots`, which keeps
  /// each type's root the first time it is asked.
  fn report_derived(
    &mut self,
    closure: &Closure,
    blamed: &Blamed,
    roots: &mut BTreeMap<TyId, Option<u32>>,
    at: Location,
    user: DefId,
    ty: TyId,
  ) {
    if self.builder.type_param_count(user) == 0
      || !self.builder.ty_closed(ty)
      || !matches!(self.builder.ty_shape(ty), Some(Shape::Named(named)) if named == user)
    {
      return;
    }
    let found = if let Some(&known) = roots.get(&ty) {
      known
    } else {
      let nullable = if self.builder.ty_non_null(ty) {
        self
          .builder
          .find_named(user, self.builder.ty_args(ty), false)
          .unwrap_or(ty)
      } else {
        ty
      };
      let found = closure.find(nullable);
      roots.insert(ty, found);
      found
    };
    let Some(root) = found else {
      return;
    };
    // Its own verdicts, made where it is written: one that fails was reported there.
    let compared = self.verdicts.get(&ty).is_none_or(|verdict: &Verdict| {
      matches!(
        verdict,
        Verdict::Compared(Comparison {
          entries: None,
          members: None
        })
      )
    });
    if compared {
      let blame = self.chosen(
        closure,
        &blamed.met,
        blamed.met_confirmed.as_deref(),
        root,
        at,
        |this: &Self, ty: TyId| match this.verdicts.get(&ty) {
          Some(&Verdict::Stopped(stop)) => Some(stop),
          _ => None,
        },
      );
      if let Some(blame) = blame {
        self.report_derived_meeting(closure, at, user, blame);
      }
    }
    let required = self
      .made
      .get(&ty)
      .is_some_and(|made: &Made| !matches!(made, Made::Nothing));
    if !required {
      let blame = self.chosen(
        closure,
        &blamed.made,
        blamed.made_confirmed.as_deref(),
        root,
        at,
        |this: &Self, ty: TyId| match this.made.get(&ty) {
          Some(&Made::Stopped(stop)) => Some(stop),
          _ => None,
        },
      );
      if let Some(blame) = blame {
        self.report_derived_made(closure, at, user, blame);
      }
    }
  }

  /// The failure `blamed` keeps for `root`, reported at `at`; or, when that is a check a limit
  /// stopped, as `stopped` reads off the failing type, whose kind of `resource-limit` was said at
  /// `at` already, the first confirmed failure `confirmed` keeps: so a stop said once at a place
  /// never hides a failure that is confirmed there.
  fn chosen(
    &self,
    closure: &Closure,
    blamed: &[Option<Blame>],
    confirmed: Option<&[Option<Blame>]>,
    root: u32,
    at: Location,
    stopped: impl Fn(&Self, TyId) -> Option<Stop>,
  ) -> Option<Blame> {
    let chosen = blamed.get(root as usize).copied().flatten();
    let Some(confirmed) = confirmed else {
      return chosen;
    };
    let said = chosen
      .and_then(|blame: Blame| closure.node(blame.node))
      .and_then(|failed: Node| stopped(self, failed.ty))
      .is_some_and(|stop: Stop| self.types.limit_said(at, stop.spent(Spent::Implementation)));
    if said {
      confirmed.get(root as usize).copied().flatten()
    } else {
      chosen
    }
  }

  /// How a report at a use of an instantiation of `def` begins: a type instantiated there, or a
  /// directive applied there.
  fn used(&self, def: DefId) -> String {
    let named = DefName::of(self.builder, def);
    let verb = if named.is_directive() {
      "applied"
    } else {
      "instantiated"
    };
    format!("`{named}` is {verb} here")
  }

  /// Where `place` is written, when it is somewhere a label can point.
  fn place_location(&self, place: Option<Place>) -> Option<Location> {
    let at = match place? {
      Place::Type(written) => self.located(written)?,
      Place::Application(application) => self.builder.applied(application)?.at,
    };
    (!at.is_entire()).then_some(at)
  }

  /// Reports at `at`, a use of an instantiation of `user`, the instantiation `blame` names, whose
  /// entries or members meet under its arguments, or whose comparison a limit stopped.
  fn report_derived_meeting(&mut self, closure: &Closure, at: Location, user: DefId, blame: Blame) {
    let Some(failed) = closure.node(blame.node) else {
      return;
    };
    match self.verdicts.get(&failed.ty).copied() {
      Some(Verdict::Compared(Comparison { entries, members })) => {
        let derives = self.place_location(blame.place);
        if let Some(twin) = entries {
          self.report_derived_twin(at, user, failed.def, derives, List::Implements, twin);
        }
        if let Some(twin) = members {
          self.report_derived_twin(at, user, failed.def, derives, List::Members, twin);
        }
      }
      Some(Verdict::Stopped(stop)) => {
        let subject = format!(
          "the entries and members of an instantiation of `{}` that `{}` derives here",
          DefName::of(self.builder, failed.def),
          DefName::of(self.builder, user)
        );
        self.report_limit(at, &subject, stop);
      }
      None => {}
    }
  }

  /// Reports at `at`, a use of an instantiation of `user` that derives an instantiation of `def`
  /// at `derives`, that `twin`, two items of `def`'s list `list`, are one type under its arguments.
  fn report_derived_twin(
    &mut self,
    at: Location,
    user: DefId,
    def: DefId,
    derives: Option<Location>,
    list: List,
    twin: Twin,
  ) {
    let (Some(first), Some(later)) = (self.located(twin.earlier), self.located(twin.later)) else {
      return;
    };
    let used = self.used(user);
    let named = Excerpt(self.builder.def_name(def));
    let (code, message, title, labels) = match list {
      List::Implements => (
        schema::DUPLICATE_IMPLEMENTS_INTERFACE,
        format!(
          "{used} with type arguments that derive an instantiation of `{named}` under which two \
           of its `implements` entries are one interface type"
        ),
        "duplicate interface",
        ("this entry", "the same interface type here"),
      ),
      List::Members => (
        schema::DUPLICATE_UNION_MEMBER,
        format!(
          "{used} with type arguments that derive an instantiation of `{named}` under which two \
           of its members are one type"
        ),
        "duplicate union member",
        ("this member", "the same type here"),
      ),
    };
    let mut report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(title)
      .help(
        "instantiate it with type arguments that derive no instantiation under which they meet",
      );
    if let Some(derives) = derives {
      report = report.label(derives, DERIVES);
    }
    let report = labelled(labelled(report, first, labels.0), later, labels.1);
    self.reporter.report(report.build());
  }

  /// Reports at `at`, a use of an instantiation of `user`, the instantiation `blame` names, which
  /// makes an argument required, or whose judging a limit stopped.
  fn report_derived_made(&mut self, closure: &Closure, at: Location, user: DefId, blame: Blame) {
    let Some(failed) = closure.node(blame.node) else {
      return;
    };
    match self.made.get(&failed.ty).copied() {
      Some(Made::Required(index)) => {
        let derives = self.place_location(blame.place);
        self.report_derived_required(at, user, index, derives);
      }
      Some(Made::Stopped(stop)) => {
        let subject = format!(
          "the arguments the fields of an instantiation of `{}` that `{}` derives here require",
          DefName::of(self.builder, failed.def),
          DefName::of(self.builder, user)
        );
        self.report_limit(at, &subject, stop);
      }
      Some(Made::Nothing) | None => {}
    }
  }

  /// Reports at `at`, a use of an instantiation of `user` that derives, at `derives`, an
  /// instantiation making the latent argument at `index` required: labelled there, at the argument
  /// and at the interface's field that does not declare it.
  fn report_derived_required(
    &mut self,
    at: Location,
    user: DefId,
    index: u32,
    derives: Option<Location>,
  ) {
    let Some(&Latent {
      def,
      argument,
      field,
      interface,
      ..
    }) = self.latent.get(index as usize)
    else {
      return;
    };
    let (Some(written), Some(declared)) = (
      self.builder.member_location(argument),
      self.builder.member_location(field),
    ) else {
      return;
    };
    let used = self.used(user);
    let owner = Excerpt(self.builder.def_name(def));
    let interface = Excerpt(self.builder.def_name(interface));
    let named = Excerpt(self.member_spelling(field));
    let name = Excerpt(self.member_spelling(argument));
    let mut report = Diagnostic::builder(schema::UNEXPECTED_REQUIRED_ARGUMENT, at)
      .message(format!(
        "{used} with type arguments that derive an instantiation of `{owner}` under which its \
         field `{named}` requires the argument `{name}`, which `{interface}`'s field `{named}` \
         does not declare"
      ))
      .primary_label("unexpected required argument")
      .help(
        "make the argument nullable, give it a default, or declare it on the interface's field",
      );
    if let Some(derives) = derives {
      report = report.label(derives, DERIVES);
    }
    report = report.label(written, "required under these type arguments");
    self
      .reporter
      .report(labelled(report, declared, "the interface's field").build());
  }
}
