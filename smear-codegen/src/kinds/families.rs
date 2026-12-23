//! Family plans (design §7.2) and Stage 10 method-name claims (design §6.3).

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{Cx, Def, DefId, Diagnostic, Member, MemberId, TypeExprId};
use syn::{Ident, ext::IdentExt};
use tokora::diagnostic::Location;
use vitrina_codegen::{Family, MapRow, SetRow, VariantFamily, VecKey};

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Role, RustType, Shape,
  cx::Reports,
  driver::Tables,
  kinds::ctor::Start,
  names::methods,
  outline::Whose,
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
  /// Whether the field's default has its function, `default_<field>`.
  default_fn: bool,
  /// Whether the field's default, when it is `const`, has its constant, `DEFAULT_<FIELD>`.
  default_const: bool,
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

  /// Whether the field's default has its function.
  pub(crate) const fn default_fn(&self) -> bool {
    self.default_fn
  }

  /// Whether the field's default, when it is `const`, has its constant.
  pub(crate) const fn default_const(&self) -> bool {
    self.default_const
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
    default_fn: false,
    default_const: false,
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
  /// For each definition and each field's arguments, where in the schema what each method name was given
  /// to stands. An interface's are its value enum's.
  methods: BTreeMap<(Whose, u32), BTreeMap<String, Location>>,
  /// The variants of each interface's value enum, in the implementors' order.
  values: BTreeMap<(DefId, u32), Vec<VariantPlan>>,
  /// The variant of each member of a union, but for one whose name an earlier one has.
  unions: BTreeMap<TypeExprId, VariantPlan>,
}

/// The method names one item has given away, each with where what it was given to stands, `None` for
/// a method of the item itself, and what a report calls the claim.
type Claimed = BTreeMap<String, (Option<Location>, String)>;

impl Claims {
  /// An empty table, before Stage 10 runs.
  pub(crate) fn empty() -> Self {
    Self {
      fields: BTreeMap::new(),
      variants: BTreeMap::new(),
      methods: BTreeMap::new(),
      values: BTreeMap::new(),
      unions: BTreeMap::new(),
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
      let members = tables.outline().members(def_id);
      match disposition {
        Disposition::Emit(Kind::Object) => {
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          claims.claim_struct(&mut gen_cx, generator, Whose::Def(def_id), members);
        }
        Disposition::Emit(Kind::InputObject { one_of }) => {
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          if one_of {
            claims.claim_one_of(&mut gen_cx, def_id, members);
          } else {
            claims.claim_struct(&mut gen_cx, generator, Whose::Def(def_id), members);
          }
        }
        Disposition::Emit(Kind::Enum) => {
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          claims.claim_unit_enum(&mut gen_cx, def_id, members);
        }
        Disposition::Emit(Kind::Interface) => {
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          for (at, instance) in tables.interfaces().enums(def_id) {
            claims.claim_value(&mut gen_cx, (def_id, at), &instance.implementors);
          }
        }
        Disposition::Emit(Kind::Union) => {
          let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
          claims.claim_union(&mut gen_cx, def);
        }
        _ => {}
      }
      for &field in tables.outline().arguments(def_id) {
        let mut gen_cx = GenCx::new(cx, tables, options, Some(def.module()), reports);
        let arguments = tables.outline().arguments_of(field);
        claims.claim_struct(&mut gen_cx, generator, Whose::Arguments(field), arguments);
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

  /// Where what the method `name` of `whose` item was given to stands, or `None` when it is the item's
  /// own. A value enum's is by the instance it is of, and `at` is 0 for every other item.
  pub(crate) fn method_at(&self, whose: Whose, at: u32, name: &str) -> Option<Location> {
    self.methods.get(&(whose, at))?.get(name).copied()
  }

  /// The variants of the value enum of the instance `at` of the interface `def`, in the implementors'
  /// order.
  pub(crate) fn value_variants(&self, def: DefId, at: u32) -> &[VariantPlan] {
    self.values.get(&(def, at)).map_or(&[], Vec::as_slice)
  }

  /// The variant of `member`, a union's; `None` when its name is an earlier one's too, so that only a
  /// hook's own name for it can stand.
  pub(crate) fn union_variant(&self, member: TypeExprId) -> Option<&VariantPlan> {
    self.unions.get(&member)
  }

  /// Records what `claimed`, that of `whose` item at `at`, gave to parts of the schema.
  fn record(&mut self, whose: Whose, at: u32, claimed: Claimed) {
    let methods = claimed
      .into_iter()
      .filter_map(|(name, (at, _))| Some((name, at?)))
      .collect();
    self.methods.insert((whose, at), methods);
  }

  /// Claims method names for `whose` struct (`new`, then getters, then remaining families).
  fn claim_struct<G: Generator + ?Sized>(
    &mut self,
    cx: &mut GenCx<'_, '_>,
    generator: &G,
    whose: Whose,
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
        cx.in_hook(|cx| generator.singular(cx, member))
      } else {
        None
      };
      let field_plan = plan(rust_type, singular.as_ref());
      let stem = methods::field_stem(&ident);
      let singular_str = field_plan.singular().map(|s| s.unraw().to_string());
      planned.push((member_id, stem, singular_str, field_plan));
    }

    let mut claimed = Claimed::new();
    // Phase 1: the item's own methods: `new`, and the functions serde's derive calls for a missing
    // field that has a default, of a struct that holds what a client writes.
    claimed.insert(
      String::from("new"),
      (None, String::from("the constructor `new`")),
    );
    if whose.is_input(model)
      && crate::kinds::serde::switched(cx.options()).is_some_and(|serde| serde.deserialize())
    {
      for (member_id, stem, ..) in &planned {
        let member = model.member(*member_id);
        if member.default().is_some() || cx.tables().rust_attrs().default(*member_id).is_some() {
          let claim = format!("serde's default of {} `{}`", noun(member), member.name());
          claimed.insert(
            format!("__default_{stem}"),
            (Some(member.location()), claim),
          );
        }
      }
    }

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
        let claim = format!("the getter of {} `{}`", noun(member), member.name());
        claimed.insert(name, (Some(member.location()), claim));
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
          let claim = format!("`{name}` of {} `{}`", noun(member), member.name());
          claimed.insert(name, (Some(member.location()), claim));
        }
      }
      claim_default(cx, &mut claimed, *member_id, stem, field_plan);
    }

    for (member_id, _, _, field_plan) in planned {
      self.fields.insert(member_id, field_plan);
    }
    self.record(whose, 0, claimed);
  }

  /// Claims method names for a unit enum (`as_str`, then each variant's `is_` predicate).
  fn claim_unit_enum(&mut self, cx: &mut GenCx<'_, '_>, def_id: DefId, members: &[MemberId]) {
    let model = cx.model();
    let mut claimed = Claimed::new();
    claimed.insert(
      String::from("as_str"),
      (None, String::from("the enum's `as_str`")),
    );
    if cx.options().display() {
      claimed.insert(
        String::from("try_from_str"),
        (None, String::from("the enum's `try_from_str`")),
      );
    }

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
        claimed.insert(name, (Some(member.location()), claim));
      }
      self.variants.insert(member_id, plan);
    }
    self.record(Whose::Def(def_id), 0, claimed);
  }

  /// Claims method names for a `@oneOf` value enum.
  fn claim_one_of(&mut self, cx: &mut GenCx<'_, '_>, def_id: DefId, members: &[MemberId]) {
    let model = cx.model();
    let mut variants = Vec::with_capacity(members.len());
    for &member_id in members {
      if let Some(item_at) = cx.tables().rust_attrs().item_location(member_id) {
        report_item_misuse(cx, item_at);
      }
      let Some(ident) = cx.tables().variant_name(member_id).cloned() else {
        continue;
      };
      let member = model.member(member_id);
      variants.push((member_id, (member.location(), member.name(), ident)));
    }
    let (ids, variants): (Vec<MemberId>, Vec<_>) = variants.into_iter().unzip();
    let plans = self.claim_variants(cx, (def_id, 0), &variants);
    self.variants.extend(ids.into_iter().zip(plans));
  }

  /// Claims method names for the value enum `of`, an interface's at one of its instances, whose variants
  /// stand at the entries of `implementors`.
  fn claim_value(
    &mut self,
    cx: &mut GenCx<'_, '_>,
    of: (DefId, u32),
    implementors: &[(DefId, TypeExprId)],
  ) {
    let (model, tables) = (cx.model(), cx.tables());
    let variants: Option<Vec<_>> = implementors
      .iter()
      .zip(tables.names().value_variants(of.0, of.1))
      .map(|(&(object, entry), ident)| {
        let at = model.type_expr(entry).location();
        Some((at, model.def(object).name(), ident.clone()?))
      })
      .collect();
    // One with no name was reported.
    if let Some(variants) = variants {
      let plans = self.claim_variants(cx, of, &variants);
      self.values.insert(of, plans);
    }
  }

  /// Claims method names for the enum of the union `def`. A variant whose name an earlier one has
  /// claims nothing: the finished enum is judged for that, once a hook may have renamed one.
  fn claim_union(&mut self, cx: &mut GenCx<'_, '_>, def: Def<'_>) {
    let (model, tables) = (cx.model(), cx.tables());
    let mut taken = BTreeSet::new();
    let named: Vec<(TypeExprId, String, &Ident)> = def
      .union_members()
      .iter()
      .filter_map(|&member| {
        let ident = tables.names().union_variant(member)?;
        let name = ident.unraw().to_string();
        taken.insert(name.clone()).then_some((member, name, ident))
      })
      .collect();
    let variants: Vec<(Location, &str, Ident)> = named
      .iter()
      .map(|&(member, ref name, ident)| {
        let at = model.type_expr(member).location();
        (at, name.as_str(), ident.clone())
      })
      .collect();
    let plans = self.claim_variants(cx, (def.id(), 0), &variants);
    let members = named.iter().map(|&(member, ..)| member);
    self.unions.extend(members.zip(plans));
  }

  /// Claims the method names of the value enum of the definition `of.0`, at its instance `of.1`: the `is_` predicates of `variants`, then
  /// `unwrap` and `try_unwrap` variant by variant. Each variant is where it stands in the schema, its
  /// name there, and its Rust name.
  fn claim_variants(
    &mut self,
    cx: &mut GenCx<'_, '_>,
    of: (DefId, u32),
    variants: &[(Location, &str, Ident)],
  ) -> Vec<VariantPlan> {
    let mut plans = vec![
      VariantPlan {
        unwrap: true,
        try_unwrap: true,
        skipped: Vec::new(),
      };
      variants.len()
    ];
    let mut claimed = Claimed::new();

    // `is_` predicates in variant order.
    for ((at, variant, ident), plan) in variants.iter().zip(&mut plans) {
      let name = methods::variant_is_name(&methods::variant_stem(ident));
      if let Some((_, winner)) = claimed.get(&name) {
        plan.drop_family(VariantFamily::Is);
        report_method_dropped(cx, *at, &name, winner);
      } else {
        let claim = format!("the predicate of variant `{variant}`");
        claimed.insert(name, (Some(*at), claim));
      }
    }

    // `unwrap` and `try_unwrap` variant by variant.
    for ((at, variant, ident), plan) in variants.iter().zip(&mut plans) {
      let stem = methods::variant_stem(ident);
      for (family, triple) in [
        (VariantFamily::Unwrap, methods::variant_unwrap_names(&stem)),
        (
          VariantFamily::TryUnwrap,
          methods::variant_try_unwrap_names(&stem),
        ),
      ] {
        if let Some((conflict_name, winner)) = triple
          .iter()
          .find_map(|name| claimed.get(name).map(|(_, winner)| (name, winner.clone())))
        {
          plan.drop_family(family);
          report_method_dropped(cx, *at, conflict_name, &winner);
        } else {
          for name in triple {
            let claim = format!("`{name}` of variant `{variant}`");
            claimed.insert(name, (Some(*at), claim));
          }
        }
      }
    }
    self.record(Whose::Def(of.0), of.1, claimed);
    plans
  }
}

/// Claims the names of the function and the constant of `member`'s default, after its families,
/// when the options ask for them and `new` starts the field at a default: the schema's, or
/// `@rust(default:)`'s, which is never `const` and has no constant. A constant and a method of one
/// name are a duplicate definition, so both are claimed among the methods.
///
/// Whether the schema's default is `const` is known once it is lowered, which reads these claims: its
/// constant's name is claimed for each.
fn claim_default(
  cx: &mut GenCx<'_, '_>,
  claimed: &mut Claimed,
  member: MemberId,
  stem: &str,
  plan: &mut FieldPlan,
) {
  if !cx.options().schema_defaults() {
    return;
  }
  let schema = match cx.tables().ctors().start(member) {
    Some(Start::Schema(_)) => true,
    Some(Start::Rust) => false,
    _ => return,
  };
  let member = cx.model().member(member);
  let mut claim = |name: String, what: &str| {
    if let Some((_, winner)) = claimed.get(&name) {
      report_method_dropped(cx, member.location(), &name, winner);
      return false;
    }
    let claim = format!("the default {what} of {} `{}`", noun(member), member.name());
    claimed.insert(name, (Some(member.location()), claim));
    true
  };
  plan.default_fn = claim(methods::default_fn_name(stem), "function");
  if schema {
    plan.default_const = claim(methods::default_const_name(stem), "constant");
  }
}

/// What a message calls `member`, a field, an input field or a field's argument.
fn noun(member: Member<'_>) -> &'static str {
  if member.parent().is_some() {
    "argument"
  } else {
    "field"
  }
}

/// Reports `smear::codegen::method-dropped` (warning) at `at`.
pub(crate) fn report_method_dropped(
  cx: &mut GenCx<'_, '_>,
  at: Location,
  name: &str,
  winner: &str,
) {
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
      .message(
        "`@rust(item:)` applies only where the type is a non-null list, map or set (design §9)",
      )
      .help("remove `item`, or make the type a non-null list, map or set")
      .build(),
  );
}

#[cfg(test)]
mod tests;
