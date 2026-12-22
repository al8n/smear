//! Family plans (design §7.2) and Stage 10 method-name claims (design §6.3).

use std::collections::BTreeMap;

use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, MemberId};
use syn::{Ident, ext::IdentExt};
use tokora::diagnostic::Location;
use vitrina_codegen::{Family, MapRow, SetRow, VariantFamily, VecKey};

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Role, RustType, Shape,
  cx::Reports,
  driver::Tables,
  names::methods,
  walk::{Disposition, Kind},
};

/// The planned families for a single struct field after Stage 10 claims (design §7.2, §6.3).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct FieldPlan {
  /// Enabled families with their `const` flag, in §6.3 order (`Family::WORDS`, then table order).
  enabled: Vec<(Family, bool)>,
  /// Families dropped by §6.3 claims, emitted in `Families::skips` with no spec entry.
  skipped: Vec<Family>,
  /// Singular element/entry/member identifier, when the shape admits one and a singular was given.
  singular: Option<Ident>,
}

impl FieldPlan {
  /// Whether `family` is enabled on this field.
  pub(crate) fn has(&self, family: Family) -> bool {
    self.enabled.iter().any(|&(f, _)| f == family)
  }

  /// Whether `family` is enabled and `const` on this field.
  pub(crate) fn is_const(&self, family: Family) -> bool {
    self
      .enabled
      .iter()
      .find(|&&(f, _)| f == family)
      .is_some_and(|&(_, is_const)| is_const)
  }

  /// Whether `family` was dropped by Stage 10 claims.
  #[cfg_attr(
    not(test),
    expect(dead_code, reason = "tests query dropped families directly")
  )]
  pub(crate) fn is_skipped(&self, family: Family) -> bool {
    self.skipped.contains(&family)
  }

  /// Enabled `(family, is_const)` pairs in §6.3 order.
  pub(crate) fn enabled(&self) -> &[(Family, bool)] {
    &self.enabled
  }

  /// Families dropped by Stage 10 claims, in claim order.
  pub(crate) fn skipped(&self) -> &[Family] {
    &self.skipped
  }

  /// Singular identifier for table rows (`Vec`, `Map`, `Set`), if any.
  pub(crate) fn singular(&self) -> Option<&Ident> {
    self.singular.as_ref()
  }

  /// Drops `family` from `enabled` and records it in `skipped`.
  fn drop_family(&mut self, family: Family) {
    self.enabled.retain(|&(f, _)| f != family);
    if !self.skipped.contains(&family) {
      self.skipped.push(family);
    }
  }
}

/// The planned families for a single enum variant (unit enum or `@oneOf` value enum) after Stage 10
/// claims.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct VariantPlan {
  unwrap: bool,
  try_unwrap: bool,
  skipped: Vec<VariantFamily>,
}

impl VariantPlan {
  /// Whether `unwrap_<stem>` (+ `_ref`, `_mut`) is enabled.
  pub(crate) const fn unwrap(&self) -> bool {
    self.unwrap
  }

  /// Whether `try_unwrap_<stem>` (+ `_ref`, `_mut`) is enabled.
  pub(crate) const fn try_unwrap(&self) -> bool {
    self.try_unwrap
  }

  /// Variant families dropped by Stage 10 claims.
  pub(crate) fn skipped(&self) -> &[VariantFamily] {
    &self.skipped
  }

  fn drop_family(&mut self, family: VariantFamily) {
    match family {
      VariantFamily::Unwrap => self.unwrap = false,
      VariantFamily::TryUnwrap => self.try_unwrap = false,
      _ => {}
    }
    if !self.skipped.contains(&family) {
      self.skipped.push(family);
    }
  }
}

/// Computes the initial [`FieldPlan`] for a field before Stage 10 claims (design §7.2).
pub(crate) fn plan(rust_type: &RustType, singular: Option<&Ident>) -> FieldPlan {
  let shape = rust_type.shape();
  let is_copy = rust_type.is_copy();
  let is_default = rust_type.is_default();
  let is_option = matches!(shape, Shape::Option { .. });
  let is_presence = matches!(shape, Shape::Presence { .. });
  let is_bool = matches!(shape, Shape::Bool);
  let is_vec = matches!(shape, Shape::Vec { .. });
  let is_map = matches!(shape, Shape::Map { .. });
  let is_set = matches!(shape, Shape::Set { .. });

  let mut enabled = Vec::new();
  for family in Family::WORDS {
    let on = match family {
      Family::Get
      | Family::Mut
      | Family::Ref
      | Family::RefMut
      | Family::Into
      | Family::Set
      | Family::With
      | Family::Update => true,
      Family::Clear | Family::Without | Family::Take => {
        is_option
          || is_presence
          || is_vec
          || is_map
          || is_set
          || is_bool
          || is_default
          || rust_type.mentions_param()
      }
      Family::MaybeSet | Family::MaybeWith => is_option || is_presence,
      Family::Toggle | Family::SetIf | Family::WithIf => is_bool,
      _ => false,
    };
    if on {
      enabled.push((family, family_const(rust_type, family, is_copy, is_option)));
    }
  }

  match shape {
    Shape::Vec { .. } => {
      for key in VecKey::ALL {
        if key.needs_singular() && singular.is_none() {
          continue;
        }
        enabled.push((Family::Vec(key), false));
      }
    }
    Shape::Map { .. } => {
      for &row in MapRow::ALL {
        if row.needs_singular() && singular.is_none() {
          continue;
        }
        enabled.push((Family::Map(row), false));
      }
    }
    Shape::Set { .. } => {
      for &row in SetRow::ALL {
        if row.needs_singular() && singular.is_none() {
          continue;
        }
        enabled.push((Family::Members(row), false));
      }
    }
    Shape::Plain | Shape::Bool | Shape::Option { .. } | Shape::Presence { .. } => {}
  }

  let kept_singular = if is_vec || is_map || is_set {
    singular.cloned()
  } else {
    None
  };

  FieldPlan {
    enabled,
    skipped: Vec::new(),
    singular: kept_singular,
  }
}

/// Whether `family` is `const` on a field of `rust_type` (design §7.2).
fn family_const(rust_type: &RustType, family: Family, is_copy: bool, is_option: bool) -> bool {
  match family {
    Family::Get => rust_type.view(Role::Get).is_const(),
    Family::Mut => rust_type.view(Role::Mut).is_const(),
    Family::Ref => rust_type.view(Role::Ref).is_const(),
    Family::RefMut => rust_type.view(Role::RefMut).is_const(),
    Family::Set
    | Family::With
    | Family::MaybeSet
    | Family::MaybeWith
    | Family::Toggle
    | Family::SetIf
    | Family::WithIf => is_copy,
    // Any other shape clears through `Default`, which no `const fn` calls.
    Family::Clear | Family::Without => is_option && is_copy,
    _ => false,
  }
}

/// Stage 10's finalized method plans for every emitted struct field and enum variant.
pub(crate) struct Claims {
  fields: BTreeMap<MemberId, FieldPlan>,
  variants: BTreeMap<MemberId, VariantPlan>,
  /// For each definition, the member each method name was given to.
  methods: BTreeMap<DefId, BTreeMap<String, MemberId>>,
}

/// The method names one item has given away, each with the member it was given to, `None` for a
/// method of the item itself, and what a report calls the claim.
type Claimed = BTreeMap<String, (Option<MemberId>, String)>;

impl Claims {
  /// An empty table, before Stage 10 runs.
  pub(crate) fn empty() -> Self {
    Self {
      fields: BTreeMap::new(),
      variants: BTreeMap::new(),
      methods: BTreeMap::new(),
    }
  }

  /// Stage 10: judges `@rust(item:)` applicability, plans every field and variant, and resolves
  /// intra-item method-name collisions in design §6.3's order.
  pub(crate) fn build<G: Generator + ?Sized>(
    cx: &mut Cx<'_>,
    tables: &Tables,
    options: &CodegenOptions,
    reports: &Reports,
    generator: &G,
  ) -> Self {
    let model = cx.model();
    let mut claims = Self::empty();

    for def_id in model.defs() {
      let disposition = tables.disposition(def_id);
      let def = model.def(def_id);
      match disposition {
        Disposition::Emit(Kind::Object) => {
          let members: Vec<MemberId> = def.fields().into_iter().collect();
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          claims.claim_struct(&mut gen_cx, generator, def_id, &members);
        }
        Disposition::Emit(Kind::InputObject { one_of }) => {
          let members: Vec<MemberId> = def.input_fields().into_iter().collect();
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          if one_of {
            claims.claim_one_of(&mut gen_cx, def_id, &members);
          } else {
            claims.claim_struct(&mut gen_cx, generator, def_id, &members);
          }
        }
        Disposition::Emit(Kind::Enum) => {
          let members: Vec<MemberId> = def.enum_values().into_iter().collect();
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          claims.claim_unit_enum(&mut gen_cx, def_id, &members);
        }
        _ => {}
      }
    }

    claims
  }

  /// Finalized [`FieldPlan`] for struct field `member`, or `None` when not planned.
  pub(crate) fn plan(&self, member: MemberId) -> Option<&FieldPlan> {
    self.fields.get(&member)
  }

  /// Finalized [`VariantPlan`] for enum variant `member`, or `None` when not planned.
  pub(crate) fn variant(&self, member: MemberId) -> Option<&VariantPlan> {
    self.variants.get(&member)
  }

  /// The member whose claim holds the method `name` of `def`'s item, or `None` when no member's
  /// does.
  pub(crate) fn method_member(&self, def: DefId, name: &str) -> Option<MemberId> {
    self.methods.get(&def)?.get(name).copied()
  }

  /// Records what `claimed`, `def`'s, gave to members.
  fn record(&mut self, def: DefId, claimed: Claimed) {
    let methods = claimed
      .into_iter()
      .filter_map(|(name, (member, _))| Some((name, member?)))
      .collect();
    self.methods.insert(def, methods);
  }

  /// Claims method names for a struct (`new`, then getters, then remaining families).
  fn claim_struct<G: Generator + ?Sized>(
    &mut self,
    cx: &mut GenCx<'_, '_>,
    generator: &G,
    def_id: DefId,
    members: &[MemberId],
  ) {
    let model = cx.model();
    let mut planned: Vec<(MemberId, String, Option<String>, FieldPlan)> =
      Vec::with_capacity(members.len());

    for &member_id in members {
      let member = model.member(member_id);
      let Some(rust_type) = cx.tables().field_type(member_id) else {
        continue;
      };
      let admits_item = matches!(
        rust_type.shape(),
        Shape::Vec { .. } | Shape::Map { .. } | Shape::Set { .. }
      );
      if let Some(item_at) = cx.tables().rust_attrs().item_location(member_id)
        && !admits_item
      {
        report_item_misuse(cx, item_at);
      }

      let Some(ident) = cx.tables().member_name(member_id).cloned() else {
        continue;
      };
      let singular = if admits_item {
        generator.singular(cx, member)
      } else {
        None
      };
      let field_plan = plan(rust_type, singular.as_ref());
      let stem = methods::field_stem(&ident);
      let singular_str = field_plan.singular().map(|s| s.unraw().to_string());
      planned.push((member_id, stem, singular_str, field_plan));
    }

    let mut claimed = Claimed::new();
    // Phase 1: the item's own methods (`new`).
    claimed.insert(
      String::from("new"),
      (None, String::from("the constructor `new`")),
    );

    // Phase 2: each field's getter, in member order.
    for (member_id, stem, singular_str, field_plan) in &mut planned {
      if !field_plan.has(Family::Get) {
        continue;
      }
      let Some(name) = methods::field_method_name(stem, Family::Get, singular_str.as_deref())
      else {
        continue;
      };
      let member = model.member(*member_id);
      if let Some((_, winner)) = claimed.get(&name) {
        field_plan.drop_family(Family::Get);
        report_method_dropped(cx, member.location(), &name, winner);
      } else {
        let claim = format!("the getter of field `{}`", member.name());
        claimed.insert(name, (Some(*member_id), claim));
      }
    }

    // Phase 3: remaining families, field by field in member order, in §6.3 order.
    for (member_id, stem, singular_str, field_plan) in &mut planned {
      let member = model.member(*member_id);
      let candidates: Vec<Family> = field_plan
        .enabled
        .iter()
        .map(|&(family, _)| family)
        .filter(|&family| family != Family::Get)
        .collect();
      for family in candidates {
        let Some(name) = methods::field_method_name(stem, family, singular_str.as_deref()) else {
          continue;
        };
        if let Some((_, winner)) = claimed.get(&name) {
          field_plan.drop_family(family);
          report_method_dropped(cx, member.location(), &name, winner);
        } else {
          let claim = format!("`{name}` of field `{}`", member.name());
          claimed.insert(name, (Some(*member_id), claim));
        }
      }
    }

    for (member_id, _, _, field_plan) in planned {
      self.fields.insert(member_id, field_plan);
    }
    self.record(def_id, claimed);
  }

  /// Claims method names for a unit enum (`as_str`, then each variant's `is_` predicate).
  fn claim_unit_enum(&mut self, cx: &mut GenCx<'_, '_>, def_id: DefId, members: &[MemberId]) {
    let model = cx.model();
    let mut claimed = Claimed::new();
    claimed.insert(
      String::from("as_str"),
      (None, String::from("the enum's `as_str`")),
    );

    for &member_id in members {
      let Some(ident) = cx.tables().variant_name(member_id).cloned() else {
        continue;
      };
      let stem = methods::variant_stem(&ident);
      let name = methods::variant_is_name(&stem);
      let member = model.member(member_id);
      let mut plan = VariantPlan {
        unwrap: false,
        try_unwrap: false,
        skipped: Vec::new(),
      };
      if let Some((_, winner)) = claimed.get(&name) {
        plan.drop_family(VariantFamily::Is);
        report_method_dropped(cx, member.location(), &name, winner);
      } else {
        let claim = format!("the predicate of variant `{}`", member.name());
        claimed.insert(name, (Some(member_id), claim));
      }
      self.variants.insert(member_id, plan);
    }
    self.record(def_id, claimed);
  }

  /// Claims method names for a `@oneOf` value enum (`is_` predicates, then `unwrap` and
  /// `try_unwrap` variant by variant).
  fn claim_one_of(&mut self, cx: &mut GenCx<'_, '_>, def_id: DefId, members: &[MemberId]) {
    let model = cx.model();
    let mut planned: Vec<(MemberId, String, VariantPlan)> = Vec::with_capacity(members.len());

    for &member_id in members {
      if let Some(item_at) = cx.tables().rust_attrs().item_location(member_id) {
        report_item_misuse(cx, item_at);
      }
      let Some(ident) = cx.tables().variant_name(member_id).cloned() else {
        continue;
      };
      let stem = methods::variant_stem(&ident);
      planned.push((
        member_id,
        stem,
        VariantPlan {
          unwrap: true,
          try_unwrap: true,
          skipped: Vec::new(),
        },
      ));
    }

    let mut claimed = Claimed::new();

    // Phase 2: `is_` predicates in variant order.
    for (member_id, stem, variant_plan) in &mut planned {
      let name = methods::variant_is_name(stem);
      let member = model.member(*member_id);
      if let Some((_, winner)) = claimed.get(&name) {
        variant_plan.drop_family(VariantFamily::Is);
        report_method_dropped(cx, member.location(), &name, winner);
      } else {
        let claim = format!("the predicate of variant `{}`", member.name());
        claimed.insert(name, (Some(*member_id), claim));
      }
    }

    // Phase 3: `unwrap` and `try_unwrap` variant by variant.
    for (member_id, stem, variant_plan) in &mut planned {
      let member = model.member(*member_id);
      for (family, triple) in [
        (VariantFamily::Unwrap, methods::variant_unwrap_names(stem)),
        (
          VariantFamily::TryUnwrap,
          methods::variant_try_unwrap_names(stem),
        ),
      ] {
        if let Some((conflict_name, winner)) = triple
          .iter()
          .find_map(|name| claimed.get(name).map(|(_, winner)| (name, winner.clone())))
        {
          variant_plan.drop_family(family);
          report_method_dropped(cx, member.location(), conflict_name, &winner);
        } else {
          for name in triple {
            let claim = format!("`{name}` of variant `{}`", member.name());
            claimed.insert(name, (Some(*member_id), claim));
          }
        }
      }
    }

    for (member_id, _, variant_plan) in planned {
      self.variants.insert(member_id, variant_plan);
    }
    self.record(def_id, claimed);
  }
}

/// Reports `smear::codegen::method-dropped` (warning) at `at`.
fn report_method_dropped(cx: &mut GenCx<'_, '_>, at: Location, name: &str, winner: &str) {
  let kind = DiagnosticKind::MethodDropped;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "method `{name}` was dropped because {winner} already claimed that name"
      ))
      .help("rename the field or variant with `@rust(name: \"…\")` to keep this method")
      .build(),
  );
}

/// Reports `smear::codegen::rust-misuse` for `@rust(item:)` on a field whose shape is not `Vec`,
/// `Map` or `Set`.
fn report_item_misuse(cx: &mut GenCx<'_, '_>, at: Location) {
  let kind = DiagnosticKind::RustMisuse;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message("`@rust(item:)` applies only to a non-null list, map or set field (design §9)")
      .help("remove `item`, or make the field a non-null list, map or set")
      .build(),
  );
}

#[cfg(test)]
mod tests;
