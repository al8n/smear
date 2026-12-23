//! Rust names of packages, modules, definitions, fields and variants (design §6.1, §6.2).
//!
//! Stage 4 computes every Rust identifier once, checks every namespace for collisions, and records
//! which definitions need `#[allow(non_camel_case_types)]`. A name that was refused is `None`.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{
  Cx, DefId, Diagnostic, MemberId, Model, ModuleId, NamePart, PackageId, PackageKind, TypeExprId,
  TypeExprKind, graphql_scalar, instance_name, written_scalar,
};
use syn::{Ident, ext::IdentExt};

use crate::{
  CodegenOptions, DiagnosticKind, VariantOf, WrittenDef,
  base::{Place, RustAttrs},
  interfaces::{Interfaces, marked::numbered},
  outline::{Outline, Whose},
  safe_ident::SafeIdent,
  tree,
  walk::{Disposition, Kind},
};

pub(crate) mod collide;
pub(crate) mod defined;
pub(crate) mod methods;

use collide::{HELP_ALIAS, HELP_ESCAPE, HELP_MODULE, HELP_PARAM, Scope};

/// The trait in the tree's root that answers an object's name, whichever interface is asked. No schema
/// takes the name: the root holds modules, in snake_case, and the scope marker.
pub(crate) const TYPENAME: &str = "Typename";

/// The Rust name of the built-in scalar that GraphQL calls `name`: Rust writes `ID` as `Id`.
pub(crate) fn scalar_name(name: &'static str) -> &'static str {
  if name == "ID" { "Id" } else { name }
}

/// `name` in snake_case, spelled as a Rust 2024 identifier, or `None` when it becomes none.
#[cfg_attr(
  not(test),
  expect(
    dead_code,
    reason = "tests and later parts use the standalone conversions"
  )
)]
pub(crate) fn snake(name: &str) -> Option<Ident> {
  SafeIdent::snake_case(name).map(SafeIdent::into_ident)
}

/// `name` in UpperCamelCase, spelled as a Rust 2024 identifier, or `None` when it becomes none.
#[cfg_attr(
  not(test),
  expect(
    dead_code,
    reason = "tests and later parts use the standalone conversions"
  )
)]
pub(crate) fn upper_camel(name: &str) -> Option<Ident> {
  SafeIdent::upper_camel_case(name).map(SafeIdent::into_ident)
}

/// `name` as written, spelled as a Rust 2024 identifier, or `None` when it becomes none.
#[cfg_attr(
  not(test),
  expect(
    dead_code,
    reason = "tests and later parts use the standalone conversions"
  )
)]
pub(crate) fn as_written(name: &str) -> Option<Ident> {
  SafeIdent::as_written(name).map(SafeIdent::into_ident)
}

/// Whether `name` (already stripped of any `r#` prefix) satisfies rustc's `non_camel_case_types`
/// rule (`is_camel_case` in `rustc_lint/src/nonstandard_style.rs`): after stripping leading and
/// trailing underscores, it does not start with a lowercase letter, contains no `__`, and has no
/// `_` adjacent to a cased character.
pub(crate) fn is_camel_case(name: &str) -> bool {
  let trimmed = name.trim_matches('_');
  let mut chars = trimmed.chars();
  let Some(mut prev) = chars.next() else {
    return true;
  };
  if prev.is_lowercase() || trimmed.contains("__") {
    return false;
  }
  let cased = |ch: char| ch.is_lowercase() || ch.is_uppercase();
  for next in chars {
    if (prev == '_' && cased(next)) || (cased(prev) && next == '_') {
      return false;
    }
    prev = next;
  }
  true
}

/// Every Rust identifier Stage 4 assigns to the model. Any refused name is absent (`None`).
pub(crate) struct Names {
  packages: Vec<Option<SafeIdent>>,
  modules: Vec<Option<SafeIdent>>,
  defs: BTreeMap<DefId, SafeIdent>,
  members: BTreeMap<MemberId, SafeIdent>,
  variants: BTreeMap<MemberId, SafeIdent>,
  /// The variant that each member of a union is.
  union_variants: BTreeMap<TypeExprId, SafeIdent>,
  type_params: BTreeMap<(DefId, u32), SafeIdent>,
  camel_allows: BTreeSet<DefId>,
  /// Each constant's two names.
  constants: BTreeMap<DefId, ConstantNames>,
  /// Each interface's extension trait.
  exts: BTreeMap<DefId, Ident>,
  /// The value enum of each instance of each interface.
  values: BTreeMap<(DefId, u32), Ident>,
  /// Which instance of its interface each is of, by its name.
  instances: BTreeMap<(DefId, String), u32>,
  /// The variants of each value enum, in the implementors' order.
  value_variants: BTreeMap<(DefId, u32), Vec<Option<Ident>>>,
  /// Each enum's parse error, when enums are read from strings.
  parse_errors: BTreeMap<DefId, Ident>,
  /// The struct of the arguments of each field that this run writes one for.
  arguments: BTreeMap<MemberId, Ident>,
  /// Which field each is of, by the type that declares it and the struct's name.
  argument_fields: BTreeMap<(DefId, String), MemberId>,
}

/// The names of what a constant is written as.
pub(crate) struct ConstantNames {
  /// The `const` item's, in SCREAMING_SNAKE_CASE; `None` where that is the function's too.
  pub(crate) item: Option<SafeIdent>,
  /// The function's, in snake_case.
  pub(crate) function: SafeIdent,
}

/// The scopes that [`Names::build`] claimed names in: the root's, and each module's.
pub(crate) struct Scopes {
  root: Scope,
  modules: BTreeMap<ModuleId, Scope>,
}

/// Help text for a collision of the name of an enum's parse error.
const HELP_PARSE_ERROR: &str = "set a distinct Rust name for the enum with `@rust(name: \"…\")`";

/// Help text for a collision of the name of the struct of a field's arguments.
const HELP_ARGUMENTS: &str = "set a distinct Rust name for the field with `@rust(name: \"…\")`, or \
                              change the suffix with `ArgumentOptions::with_suffix`";

/// Help text for a collision of a name made from an interface's.
const HELP_DERIVED: &str = "set a distinct Rust name for the interface with `@rust(name: \"…\")`, \
                            or change the suffix with `CodegenOptions::with_interfaces`";

impl Names {
  /// Stage 4: names every supplied package, supplied module, emitted definition and its members,
  /// checking each Rust namespace for collisions in id order; and the scopes it claimed them in, for
  /// [`derive`](Self::derive).
  pub(crate) fn build(
    cx: &mut Cx<'_>,
    outline: &Outline,
    rust_attrs: &RustAttrs,
    options: &CodegenOptions,
  ) -> (Self, Scopes) {
    let model = cx.model();

    let mut root_scope = Scope::new();
    root_scope.reserve_scope_marker(&options.scope());
    let mut module_scopes: BTreeMap<ModuleId, Scope> = BTreeMap::new();

    let mut packages: Vec<Option<SafeIdent>> = vec![None; model.packages().len() as usize];
    let mut modules: Vec<Option<SafeIdent>> = Vec::with_capacity(model.modules().len() as usize);

    for id in model.modules() {
      let module = model.module(id);
      let pkg_id = module.package();
      let package = model.package(pkg_id);
      if package.kind() == PackageKind::BuiltIn {
        modules.push(None);
        continue;
      }
      let elsewhere = outline.is_elsewhere(pkg_id);
      // The root module of a package whose items are elsewhere is its stated path.
      if elsewhere && module.parent().is_none() {
        modules.push(None);
        continue;
      }
      let (raw, what) = match module.path().last() {
        Some(&segment) => (model.name(segment), "module"),
        None => (package.name(), "package"),
      };
      let at = module
        .location()
        .unwrap_or_else(|| tree::package_source(model, pkg_id));
      let Some(safe) = SafeIdent::snake_case(raw) else {
        collide::no_identifier(cx, raw, what, at, HELP_MODULE);
        modules.push(None);
        continue;
      };
      // Its names are of another tree, whose own run reports what collides there.
      if elsewhere {
        modules.push(Some(safe));
        continue;
      }
      let scope = match module.parent() {
        Some(parent) => module_scopes.entry(parent).or_default(),
        None => &mut root_scope,
      };
      let claimed = scope.claim(
        cx,
        &safe,
        format!("the module `{}`", safe.original()),
        at,
        HELP_MODULE,
      );
      if claimed {
        if module.parent().is_none() {
          packages[pkg_id.get() as usize] = Some(safe.clone());
        }
        modules.push(Some(safe));
      } else {
        modules.push(None);
      }
    }

    let mut defs = BTreeMap::new();
    let mut members = BTreeMap::new();
    let mut variants = BTreeMap::new();
    let mut type_params = BTreeMap::new();
    let mut camel_allows = BTreeSet::new();

    for id in model.defs() {
      let (kind, elsewhere) = match outline.disposition(id) {
        Disposition::Emit(kind) => (Some(kind), false),
        Disposition::Extern(kind) => (Some(kind), true),
        _ => (None, true),
      };
      // An impl for its Rust type is all that names a parameter of one that this run writes no item for.
      if elsewhere {
        for param in model.def(id).type_params() {
          let name = SafeIdent::from_override(param.name(), numbered(param.index()));
          type_params.insert((id, param.index()), name);
        }
      }
      let Some(kind) = kind else {
        continue;
      };
      // A constant's names are values: see `name_constants`.
      if matches!(kind, Kind::Constant | Kind::Other) {
        continue;
      }
      let def = model.def(id);
      let help = if kind == Kind::Alias {
        HELP_ALIAS
      } else {
        HELP_ESCAPE
      };
      let def_name = match rust_attrs.name(Place::Def(id)) {
        Some(override_ident) => Some(SafeIdent::from_override(def.name(), override_ident.clone())),
        None => SafeIdent::as_written(def.name()),
      };
      if elsewhere {
        match def_name {
          None => collide::no_identifier(cx, def.name(), "definition", def.location(), help),
          Some(safe) => {
            defs.insert(id, safe);
          }
        }
        // A default names an enum's value. Nothing here names a field.
        if kind == Kind::Enum {
          for &value in outline.schema_members(id) {
            if let Some(safe) = variant_name(cx, model, rust_attrs, value, "enum value") {
              variants.insert(value, safe);
            }
          }
          // One that another run wrote has the names that it gave them.
          for member in outline.found(id).map_or(&[][..], WrittenDef::members) {
            if let Some(name) = member.name() {
              let safe = SafeIdent::from_override(model.member(member.id()).name(), name);
              variants.insert(member.id(), safe);
            } else {
              variants.remove(&member.id());
            }
          }
        }
        continue;
      }
      match def_name {
        None => collide::no_identifier(cx, def.name(), "definition", def.location(), help),
        Some(safe) => {
          let scope = module_scopes.entry(def.module()).or_default();
          if scope.claim(
            cx,
            &safe,
            format!("the definition `{}`", safe.original()),
            def.location(),
            help,
          ) {
            if !is_camel_case(&safe.ident().unraw().to_string()) {
              camel_allows.insert(id);
            }
            defs.insert(id, safe);
          }
        }
      }

      match kind {
        Kind::Enum => {
          name_variants(
            cx,
            model,
            rust_attrs,
            outline.members(id),
            "enum value",
            &mut variants,
          );
        }
        Kind::InputObject { one_of: true } => {
          name_variants(
            cx,
            model,
            rust_attrs,
            outline.members(id),
            "`@oneOf` field",
            &mut variants,
          );
        }
        Kind::InputObject { one_of: false } => {
          name_fields(
            cx,
            model,
            rust_attrs,
            outline.members(id),
            "input field",
            def.type_params().next().is_some(),
            &mut members,
          );
        }
        Kind::Object => {
          name_fields(
            cx,
            model,
            rust_attrs,
            outline.members(id),
            "field",
            def.type_params().next().is_some(),
            &mut members,
          );
        }
        Kind::Interface => {
          name_fields(
            cx,
            model,
            rust_attrs,
            outline.members(id),
            "field",
            false,
            &mut members,
          );
        }
        // Its members' names are made of the definitions', which have theirs after this loop.
        Kind::Union | Kind::Constant | Kind::Alias | Kind::Other => {}
      }
      for &field in outline.arguments(id) {
        let arguments = outline.arguments_of(field);
        name_fields(
          cx,
          model,
          rust_attrs,
          arguments,
          "argument",
          false,
          &mut members,
        );
      }

      // Name type parameters as written, checking collisions against the item, fields (for
      // structs), and earlier type parameters, and adding `non_camel_case_types` allow when needed
      // (design §6.1, §6.2, §10.2, PG9).
      if def.type_params().next().is_some() {
        let mut param_scope = Scope::new();
        if let Some(item_name) = defs.get(&id) {
          param_scope.reserve_schema(
            item_name,
            format!("the definition `{}`", item_name.original()),
            def.location(),
          );
        }
        if matches!(kind, Kind::Object | Kind::InputObject { one_of: false }) {
          for &field_id in outline.members(id) {
            if let Some(field_name) = members.get(&field_id) {
              param_scope.reserve_schema(
                field_name,
                format!("the field `{}`", field_name.original()),
                model.member(field_id).location(),
              );
            }
          }
        }
        for param in def.type_params() {
          let Some(safe) = SafeIdent::as_written(param.name()) else {
            collide::no_identifier(
              cx,
              param.name(),
              "type parameter",
              param.location(),
              HELP_PARAM,
            );
            continue;
          };
          if param_scope.claim(
            cx,
            &safe,
            format!("the type parameter `{}`", safe.original()),
            param.location(),
            HELP_PARAM,
          ) {
            if !is_camel_case(&safe.ident().unraw().to_string()) {
              camel_allows.insert(id);
            }
            type_params.insert((id, param.index()), safe);
          }
        }
      }
    }

    let union_variants = name_union_members(cx, outline, &defs);
    let constants = name_constants(cx, outline, &members);
    let names = Self {
      packages,
      modules,
      defs,
      members,
      variants,
      union_variants,
      type_params,
      camel_allows,
      constants,
      exts: BTreeMap::new(),
      values: BTreeMap::new(),
      instances: BTreeMap::new(),
      value_variants: BTreeMap::new(),
      parse_errors: BTreeMap::new(),
      arguments: BTreeMap::new(),
      argument_fields: BTreeMap::new(),
    };
    let scopes = Scopes {
      root: root_scope,
      modules: module_scopes,
    };
    (names, scopes)
  }

  /// Names what is made of a definition's name: what each interface has beside its trait, each enum's
  /// parse error, and last the struct of each field's arguments. Every definition has its own name by
  /// then, and keeps it. A name is claimed only when its item is written.
  pub(crate) fn derive(
    &mut self,
    cx: &mut Cx<'_>,
    mut scopes: Scopes,
    outline: &Outline,
    interfaces: &Interfaces,
    rust_attrs: &RustAttrs,
    options: &CodegenOptions,
  ) {
    let model = cx.model();
    let suffixes = options.interfaces();
    if interfaces.any()
      && let Some(typename) = SafeIdent::as_written(TYPENAME)
    {
      scopes.root.claim(
        cx,
        &typename,
        format!("the trait `{TYPENAME}`"),
        tree::package_source(model, model.root_package()),
        HELP_MODULE,
      );
    }
    for id in interfaces.ids() {
      let Some(name) = self.def(id).map(|name| name.unraw().to_string()) else {
        continue;
      };
      let def = model.def(id);
      let scope = scopes.modules.entry(def.module()).or_default();
      let mut claim = |cx: &mut Cx<'_>, base: &str, suffix: &str, what: String| {
        let safe = SafeIdent::as_written(&format!("{base}{suffix}"))?;
        scope
          .claim(cx, &safe, what, def.location(), HELP_DERIVED)
          .then(|| safe.into_ident())
      };
      let ext = suffixes.ext_trait().then(|| {
        let what = format!("the extension trait of `{}`", def.name());
        claim(cx, &name, suffixes.ext_suffix(), what)
      });
      if let Some(ext) = ext.flatten() {
        self.exts.insert(id, ext);
      }
      let part = |id: DefId| {
        if let Some(scalar) = graphql_scalar(model.def(id)) {
          return String::from(scalar_name(scalar));
        }
        let own = self
          .defs
          .get(&id)
          .map(|own| own.ident().unraw().to_string());
        let name = own.unwrap_or_else(|| String::from(model.def(id).name()));
        camel(&name).map_or(name, |name| name.ident().unraw().to_string())
      };
      for (at, instance) in interfaces.enums(id) {
        #[cfg(test)]
        crate::steps::tick();
        let args = instance.shown.args(&part);
        let args = args
          .iter()
          .map(|(arg, non_null)| NamePart::new(arg).with_non_null(*non_null));
        let base = instance_name(&name, args);
        let what = format!("the value enum of `{}`", instance.written);
        if let Some(value) = claim(cx, &base, suffixes.value_suffix(), what) {
          let name = value.unraw().to_string();
          self.instances.insert((id, name), at);
          self.values.insert((id, at), value);
        }
        let mut variants = Scope::new();
        let named = instance
          .implementors
          .iter()
          .map(|&(object, entry)| {
            let name = self.defs.get(&object)?.ident().unraw().to_string();
            let safe = camel(&name)?;
            let what = format!("the variant `{name}`");
            let at = model.type_expr(entry).location();
            variants
              .claim(cx, &safe, what, at, HELP_ESCAPE)
              .then(|| safe.into_ident())
          })
          .collect();
        self.value_variants.insert((id, at), named);
      }
    }
    for id in model.defs() {
      if !options.display() || outline.disposition(id) != Disposition::Emit(Kind::Enum) {
        continue;
      }
      let Some(name) = self.def(id).map(|name| name.unraw().to_string()) else {
        continue;
      };
      let Some(safe) = SafeIdent::as_written(&format!("Parse{name}Error")) else {
        continue;
      };
      let def = model.def(id);
      let scope = scopes.modules.entry(def.module()).or_default();
      let what = format!("the parse error of `{}`", def.name());
      if scope.claim(cx, &safe, what, def.location(), HELP_PARSE_ERROR) {
        self.parse_errors.insert(id, safe.into_ident());
      }
    }
    if let Some(options) = outline.argument_options() {
      self.name_arguments(cx, scopes, outline, rust_attrs, options.suffix());
    }
  }

  /// Names the struct of the arguments of each field that has one: the type's Rust name, the field's in
  /// UpperCamelCase, and `suffix`. The field's name is the schema's or `@rust(name:)`'s, and never the one
  /// of the item's field: one that the plan leaves out has none there.
  fn name_arguments(
    &mut self,
    cx: &mut Cx<'_>,
    mut scopes: Scopes,
    outline: &Outline,
    rust_attrs: &RustAttrs,
    suffix: &str,
  ) {
    let model = cx.model();
    for id in model.defs() {
      let fields = outline.arguments(id);
      if fields.is_empty() {
        continue;
      }
      let Some(name) = self.def(id).map(|name| name.unraw().to_string()) else {
        continue;
      };
      let def = model.def(id);
      let scope = scopes.modules.entry(def.module()).or_default();
      for &field in fields {
        #[cfg(test)]
        crate::steps::tick();
        let member = model.member(field);
        let own = rust_attrs.name(Place::Member(field)).map_or_else(
          || String::from(member.name()),
          |name| name.unraw().to_string(),
        );
        let own = camel(&own).map_or(own, |name| name.ident().unraw().to_string());
        let Some(safe) = SafeIdent::as_written(&format!("{name}{own}{suffix}")) else {
          continue;
        };
        let whose = Whose::Arguments(field).shown(model);
        let what = format!("the arguments of `{whose}`");
        if scope.claim(cx, &safe, what, member.location(), HELP_ARGUMENTS) {
          let ident = safe.into_ident();
          self
            .argument_fields
            .insert((id, ident.unraw().to_string()), field);
          self.arguments.insert(field, ident);
        }
      }
    }
  }

  /// The name of the struct of `field`'s arguments, or `None` when it has none or it was refused.
  pub(crate) fn arguments(&self, field: MemberId) -> Option<&Ident> {
    self.arguments.get(&field)
  }

  /// Each such struct's name, with the field.
  pub(crate) fn all_arguments(&self) -> impl Iterator<Item = (MemberId, &Ident)> {
    self.arguments.iter().map(|(&field, name)| (field, name))
  }

  /// The field of `def` whose arguments' struct has the name `name`.
  pub(crate) fn arguments_named(&self, def: DefId, name: &Ident) -> Option<MemberId> {
    let key = (def, name.unraw().to_string());
    self.argument_fields.get(&key).copied()
  }

  /// The name of the parse error of the enum `def`, or `None` when it has none.
  pub(crate) fn parse_error(&self, def: DefId) -> Option<&Ident> {
    self.parse_errors.get(&def)
  }

  /// The Rust name of the interface `def`'s extension trait, or `None` when it has none.
  pub(crate) fn ext(&self, def: DefId) -> Option<&Ident> {
    self.exts.get(&def)
  }

  /// The Rust name of the value enum of the instance `at` of the interface `def`, or `None` when it has
  /// none.
  pub(crate) fn value(&self, def: DefId, at: u32) -> Option<&Ident> {
    self.values.get(&(def, at))
  }

  /// Each value enum's name, with its interface and the instance.
  pub(crate) fn values(&self) -> impl Iterator<Item = ((DefId, u32), &Ident)> {
    self.values.iter().map(|(&of, name)| (of, name))
  }

  /// The instance of the interface `def` whose value enum has the name `name`.
  pub(crate) fn instance(&self, def: DefId, name: &Ident) -> Option<u32> {
    let key = (def, name.unraw().to_string());
    self.instances.get(&key).copied()
  }

  /// The variants of the value enum of the instance `at` of the interface `def`, in the implementors'
  /// order, each `None` after a report.
  pub(crate) fn value_variants(&self, def: DefId, at: u32) -> &[Option<Ident>] {
    self
      .value_variants
      .get(&(def, at))
      .map_or(&[], Vec::as_slice)
  }

  /// The Rust name of `def`'s item, or `None` when none was recorded or it was refused.
  #[inline]
  pub(crate) fn def(&self, id: DefId) -> Option<&Ident> {
    self.defs.get(&id).map(SafeIdent::ident)
  }

  /// The Rust name of field, non-`@oneOf` input field or argument `member`, or `None` after a report.
  #[inline]
  pub(crate) fn member(&self, id: MemberId) -> Option<&Ident> {
    self.members.get(&id).map(SafeIdent::ident)
  }

  /// The Rust name of enum value or `@oneOf` field `member` as a variant, or `None` after a report.
  #[inline]
  pub(crate) fn variant(&self, id: MemberId) -> Option<&Ident> {
    self.variants.get(&id).map(SafeIdent::ident)
  }

  /// The Rust name of the variant that `member` of a union is, before a hook's, or `None` after a
  /// report. Two members of one union may have one name.
  #[inline]
  pub(crate) fn union_variant(&self, member: TypeExprId) -> Option<&Ident> {
    self.union_variants.get(&member).map(SafeIdent::ident)
  }

  /// The names of the constant `def`'s item and function, or `None` after a report.
  pub(crate) fn constant(&self, def: DefId) -> Option<&ConstantNames> {
    self.constants.get(&def)
  }

  /// The Rust name of `def`'s type parameter at `index`, or `None` after a report.
  #[inline]
  pub(crate) fn type_param(&self, def: DefId, index: u32) -> Option<&Ident> {
    self.type_params.get(&(def, index)).map(SafeIdent::ident)
  }

  /// The Rust name of `module`, or `None` after a report or for a built-in module.
  #[inline]
  pub(crate) fn module(&self, id: ModuleId) -> Option<&Ident> {
    self
      .modules
      .get(id.get() as usize)?
      .as_ref()
      .map(SafeIdent::ident)
  }

  /// The Rust name of `package`'s root module, or `None` after a report or for a built-in package.
  #[cfg_attr(
    not(test),
    expect(
      dead_code,
      reason = "tests and later stages query package names directly"
    )
  )]
  #[inline]
  pub(crate) fn package(&self, id: PackageId) -> Option<&Ident> {
    self
      .packages
      .get(id.get() as usize)?
      .as_ref()
      .map(SafeIdent::ident)
  }

  /// Whether `def`'s item needs `#[allow(non_camel_case_types)]`.
  #[inline]
  pub(crate) fn camel_allow(&self, id: DefId) -> bool {
    self.camel_allows.contains(&id)
  }
}

/// Help text for two constants of one name.
const HELP_CONSTANT: &str = "rename one of them in the schema: a constant takes no directive";

/// Names the item and the function of each constant this run writes. Both are values, which Rust keeps
/// apart from types and modules, so each module has a scope of its own for them.
///
/// A constant's item is a pattern wherever its name stands bare, and `new` has a parameter for a
/// field: a field of `fields`, an argument that a struct holds among them, with an item's name in its
/// struct's module is reported.
fn name_constants(
  cx: &mut Cx<'_>,
  outline: &Outline,
  fields: &BTreeMap<MemberId, SafeIdent>,
) -> BTreeMap<DefId, ConstantNames> {
  let model = cx.model();
  let mut out = BTreeMap::new();
  let mut scopes: BTreeMap<ModuleId, Scope> = BTreeMap::new();
  let mut items: BTreeMap<(ModuleId, String), DefId> = BTreeMap::new();
  for id in model.defs() {
    if outline.disposition(id) != Disposition::Emit(Kind::Constant) {
      continue;
    }
    let (def, at) = (model.def(id), model.def(id).location());
    let (Some(item), Some(function)) = (
      SafeIdent::shouty_snake_case(def.name()),
      SafeIdent::snake_case(def.name()),
    ) else {
      collide::no_identifier(cx, def.name(), "constant", at, HELP_CONSTANT);
      continue;
    };
    // Of a name with no letter, `_1`, the two are one, and the function alone has it.
    let item = Some(item).filter(|item| item.ident().unraw() != function.ident().unraw());
    let scope = scopes.entry(def.module()).or_default();
    let what = || format!("the constant `{}`", def.name());
    let claimed = item
      .iter()
      .chain([&function])
      .all(|name| scope.claim(cx, name, what(), at, HELP_CONSTANT));
    if claimed {
      if let Some(item) = &item {
        items.insert((def.module(), item.ident().unraw().to_string()), id);
      }
      out.insert(id, ConstantNames { item, function });
    }
  }
  if items.is_empty() {
    return out;
  }
  for (whose, members) in outline.structs() {
    let part = match whose {
      Whose::Def(_) => "field",
      Whose::Arguments(_) => "argument",
    };
    for &field in members {
      #[cfg(test)]
      crate::steps::tick();
      let Some(name) = fields.get(&field) else {
        continue;
      };
      let module = model.def(model.member(field).owner()).module();
      let key = (module, name.ident().unraw().to_string());
      let Some(&constant) = items.get(&key) else {
        continue;
      };
      let (member, constant) = (model.member(field), model.def(constant));
      let kind = DiagnosticKind::NameCollision;
      cx.report(
        Diagnostic::builder(kind.code(), member.location())
          .severity(kind.severity())
          .message(format!(
            "the {part} `{}` of `{}` is `{}` in Rust, and as a parameter of `new` that name would be \
             the constant `{}`",
            member.name(),
            whose.shown(model),
            name.ident(),
            constant.name()
          ))
          .label(constant.location(), "the constant")
          .help(format!("give the {part} another Rust name"))
          .build(),
      );
    }
  }
  out
}

/// `name`, already stripped of any `r#`, as a variant: as it is when that is UpperCamelCase, and
/// else converted.
fn camel(name: &str) -> Option<SafeIdent> {
  if is_camel_case(name) {
    SafeIdent::as_written(name)
  } else {
    SafeIdent::upper_camel_case(name)
  }
}

/// Names each member of the unions this run writes, as the schema writes it, where `defs` are the
/// definitions' names. It reports no collision: a hook may rename a variant.
fn name_union_members(
  cx: &mut Cx<'_>,
  outline: &Outline,
  defs: &BTreeMap<DefId, SafeIdent>,
) -> BTreeMap<TypeExprId, SafeIdent> {
  let model = cx.model();
  let mut out = BTreeMap::new();
  for id in model.defs() {
    let (Disposition::Emit(Kind::Union) | Disposition::Extern(Kind::Union)) =
      outline.disposition(id)
    else {
      continue;
    };
    // One that another run wrote has the names that it gave them.
    if outline.place(id) == crate::Place::OtherTree {
      for variant in outline.found(id).map_or(&[][..], WrittenDef::variants) {
        if let Some(VariantOf::Member(member)) = variant.of() {
          let name = variant.name();
          let written = name.unraw().to_string();
          out.insert(member, SafeIdent::from_override(&written, name));
        }
      }
      continue;
    }
    for &member in model.def(id).union_members() {
      // One that does not resolve has none, which the mapping reports.
      let Ok(name) = member_name(model, defs, member) else {
        continue;
      };
      if let Some(safe) = SafeIdent::as_written(&name) {
        out.insert(member, safe);
      } else {
        let at = model.type_expr(member).location();
        collide::no_identifier(cx, &name, "member", at, HELP_ESCAPE);
      }
    }
  }
  out
}

/// The name of the variant that `member` is: the last segment of its path, then its written
/// arguments' names, each a variant's own, `List` after a list's element, and each definition's Rust
/// name in `defs` where the schema's own name is written. One of GraphQL's five scalars is `Int`,
/// `Float`, `Boolean`, `String` or `Id`, by either of its names. A type alias has its own name,
/// whatever it stands for. Else the part that has no name: one that does not resolve.
fn member_name(
  model: &Model,
  defs: &BTreeMap<DefId, SafeIdent>,
  member: TypeExprId,
) -> Result<String, TypeExprId> {
  let mut name = String::new();
  // `None` stands after a list's element.
  let mut stack = vec![Some(member)];
  while let Some(next) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let Some(id) = next else {
      name.push_str("List");
      continue;
    };
    let part = model.type_expr(id);
    if let TypeExprKind::List(element) = part.kind() {
      stack.extend([None, Some(element)]);
      continue;
    }
    let last = part.path().and_then(|path| path.segments().last().copied());
    let written = model.name(last.ok_or(id)?);
    let own = match part.kind() {
      TypeExprKind::Named(named) if model.def(named.def()).name() == written => {
        defs.get(&named.def())
      }
      TypeExprKind::Named(_) | TypeExprKind::Alias(_) | TypeExprKind::Param(_) => None,
      _ => return Err(id),
    };
    let own = own.map(|own| own.ident().unraw().to_string());
    // One of GraphQL's own scalars is named by its type, as its key is.
    let scalar = written_scalar(model, part).map(scalar_name);
    let part_name = camel(scalar.or(own.as_deref()).unwrap_or(written)).ok_or(id)?;
    name.push_str(&part_name.ident().unraw().to_string());
    stack.extend(part.written_args().iter().rev().copied().map(Some));
  }
  Ok(name)
}

/// `ty` as the schema writes it, but for a path before a name.
pub(crate) fn spelled(model: &Model, ty: TypeExprId) -> String {
  let written = model.type_expr(ty);
  let mut out = match written.kind() {
    TypeExprKind::List(element) => format!("[{}]", spelled(model, element)),
    _ => {
      let path = written.path();
      let last = path.and_then(|path| path.segments().last().copied());
      last
        .map(|name| String::from(model.name(name)))
        .unwrap_or_default()
    }
  };
  let args: Vec<String> = written
    .written_args()
    .iter()
    .map(|&arg| spelled(model, arg))
    .collect();
  if !args.is_empty() {
    out.push_str(&format!("<{}>", args.join(", ")));
  }
  if written.non_null() {
    out.push('!');
  }
  out
}

/// Names every field in `ids` in snake_case (or its `@rust(name:)` escape), checking collisions in
/// member order. Generic structs reserve the unraw `__phantom` marker field name.
fn name_fields(
  cx: &mut Cx<'_>,
  model: &Model,
  rust_attrs: &RustAttrs,
  ids: &[MemberId],
  what: &str,
  reserve_phantom: bool,
  out: &mut BTreeMap<MemberId, SafeIdent>,
) {
  let mut scope = Scope::new();
  if reserve_phantom {
    scope.reserve_phantom_marker();
  }
  for &id in ids {
    let member = model.member(id);
    let safe = match rust_attrs.name(Place::Member(id)) {
      Some(override_ident) => Some(SafeIdent::from_override(
        member.name(),
        override_ident.clone(),
      )),
      None => SafeIdent::snake_case(member.name()),
    };
    let Some(safe) = safe else {
      collide::no_identifier(cx, member.name(), what, member.location(), HELP_ESCAPE);
      continue;
    };
    if scope.claim(
      cx,
      &safe,
      format!("the {what} `{}`", safe.original()),
      member.location(),
      HELP_ESCAPE,
    ) {
      out.insert(id, safe);
    }
  }
}

/// The name of the variant `id` in UpperCamelCase (or its `@rust(name:)` escape); `None` after a
/// report.
fn variant_name(
  cx: &mut Cx<'_>,
  model: &Model,
  rust_attrs: &RustAttrs,
  id: MemberId,
  what: &str,
) -> Option<SafeIdent> {
  let member = model.member(id);
  let safe = match rust_attrs.name(Place::Member(id)) {
    Some(override_ident) => Some(SafeIdent::from_override(
      member.name(),
      override_ident.clone(),
    )),
    None => SafeIdent::upper_camel_case(member.name()),
  };
  if safe.is_none() {
    collide::no_identifier(cx, member.name(), what, member.location(), HELP_ESCAPE);
  }
  safe
}

/// Names every variant in `ids` in UpperCamelCase (or its `@rust(name:)` escape), checking
/// collisions in member order.
fn name_variants(
  cx: &mut Cx<'_>,
  model: &Model,
  rust_attrs: &RustAttrs,
  ids: &[MemberId],
  what: &str,
  out: &mut BTreeMap<MemberId, SafeIdent>,
) {
  let mut scope = Scope::new();
  for &id in ids {
    let member = model.member(id);
    let Some(safe) = variant_name(cx, model, rust_attrs, id, what) else {
      continue;
    };
    if scope.claim(
      cx,
      &safe,
      format!("the {what} `{}`", safe.original()),
      member.location(),
      HELP_ESCAPE,
    ) {
      out.insert(id, safe);
    }
  }
}

#[cfg(test)]
mod tests;
