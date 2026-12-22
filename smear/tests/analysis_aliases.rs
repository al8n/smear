//! GraphQLx type aliases (Z §4.6, §7.3): definitions, transparent expansion, parameterized aliases
//! with defaults and `where` bounds, every valid and invalid type position, cycles
//! (`smear::graphqlx::alias-cycle`), extension refusal (`smear::graphqlx::alias-misuse`), tiers,
//! compile-time metadata, budgets, iterative deep chains, both parser layers, and determinism.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Cx, DefId, DefKind, Diagnostic, DiagnosticKind, Diagnostics, IntegerProvider, Layout,
    Limits, MemberId, Model, Namespace, Options, Package, Packages, Site, SourceFile, Tier, TyKind,
    TypeExprId, TypeExprKind, UnboundedInstantiation, ValueKind, Visitor, analyze, visit,
  },
  diagnostic::Diagnose,
};

const ALIAS_CYCLE: &str = DiagnosticKind::AliasCycle.code().as_str();
const ALIAS_MISUSE: &str = DiagnosticKind::AliasMisuse.code().as_str();
const GENERIC_ARITY: &str = "smear::graphqlx::generic-arity";
const GENERIC_DEFAULT: &str = "smear::graphqlx::generic-default";
const INVALID_BOUND: &str = "smear::graphqlx::invalid-bound";
const UNSATISFIED_BOUND: &str = "smear::graphqlx::unsatisfied-bound";
const MARKER_MISUSE: &str = "smear::graphqlx::marker-misuse";
const TYPEREF_MISUSE: &str = "smear::graphqlx::typeref-misuse";
const NONZERO_ARGUMENT: &str = "smear::graphqlx::nonzero-argument";
const RESOURCE_LIMIT: &str = "smear::graphqlx::resource-limit";
const TIER_CODE: &str = "smear::graphqlx::tier";
const UNBOUNDED: &str = "smear::graphqlx::unbounded-instantiation";
const ONE_OF: &str = "smear::schema::one-of-field-not-nullable";
const FIELD_TYPE: &str = "smear::schema::field-type-not-output-type";
const DEPRECATED_INPUT_FIELD: &str = "smear::schema::deprecated-required-input-field";
const INVALID_DEFAULT: &str = "smear::schema::invalid-default-value";
const DUPLICATE_INTERFACE: &str = "smear::schema::duplicate-implements-interface";
const DUPLICATE_MEMBER: &str = "smear::schema::duplicate-union-member";
const UNEXPECTED_ARGUMENT: &str = "smear::schema::unexpected-required-argument";

fn analyze_one(text: &str) -> Analysis {
  analyze_tier(Tier::Std, text)
}

fn analyze_tier(tier: Tier, text: &str) -> Analysis {
  let root: Package<&str> =
    Package::new("app", Layout::Flat, tier).with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

fn analyze_limits(text: &str, limits: &Limits) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], limits, &Options::new())
}

fn codes(analysis: &Analysis) -> Vec<&'static str> {
  analysis
    .diagnostics()
    .iter()
    .map(|diagnostic: &Diagnostic| diagnostic.code().as_str())
    .collect()
}

/// Each diagnostic's code and what it points at in `text`, the one file of the program, in the
/// list's order.
fn reported<'t>(diagnostics: &Diagnostics, text: &'t str) -> Vec<(&'static str, &'t str)> {
  diagnostics
    .iter()
    .map(|diagnostic: &Diagnostic| {
      let at = diagnostic
        .primary()
        .span()
        .expect("a diagnostic points into the file");
      (diagnostic.code().as_str(), &text[at.start()..at.end()])
    })
    .collect()
}

fn field_type(model: &Model, owner_canon: &str, field_name: &str) -> TypeExprId {
  let def = model
    .lookup(Namespace::Type, owner_canon)
    .unwrap_or_else(|| panic!("missing `{owner_canon}`"));
  let member = model
    .def(def)
    .fields()
    .into_iter()
    .find(|id: &MemberId| model.member(*id).name() == field_name)
    .unwrap_or_else(|| panic!("missing `{owner_canon}.{field_name}`"));
  model.member(member).ty().expect("field has type")
}

/// Basic and chained aliases: `DefKind::Alias`, `Def::aliased()`, `TypeExprKind::Alias`,
/// transparent expansion in `TypeExpr::ty()`, `Alias!` over already non-null alias staying
/// non-null silently, and `Model::instantiations` listing closed generic expansions under the
/// expanded definition.
#[test]
fn basic_chained_non_null_and_instantiations() {
  let text = "\
    type ReqId = id!\n\
    type ReqIds = [ReqId]\n\
    type AlsoReqId = ReqId!\n\
    type OptInt = i32\n\
    type Page<T> { items: [T!]! }\n\
    type User { id: ReqId }\n\
    type UserPage = Page<User>\n\
    type PageOf<T> = Page<T>\n\
    type Small = u7\n\
    type MyNZ = NonZero<u32>\n\
    type Query {\n\
      a: ReqId\n\
      b: ReqId!\n\
      c: AlsoReqId\n\
      d: ReqIds\n\
      e: OptInt\n\
      f: OptInt!\n\
      p1: UserPage\n\
      p2: PageOf<User>\n\
      small: Small\n\
      nz: MyNZ\n\
    }\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_integers(IntegerProvider::numo())
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();

  let req_id_def = model
    .lookup(Namespace::Type, "^::app::ReqId")
    .expect("ReqId");
  let req_ids_def = model
    .lookup(Namespace::Type, "^::app::ReqIds")
    .expect("ReqIds");
  let user_def = model.lookup(Namespace::Type, "^::app::User").expect("User");
  let page_def = model.lookup(Namespace::Type, "^::app::Page").expect("Page");
  let page_of_def = model
    .lookup(Namespace::Type, "^::app::PageOf")
    .expect("PageOf");

  assert_eq!(model.def(req_id_def).kind(), DefKind::Alias);
  assert!(model.def(req_id_def).aliased().is_some());
  assert_eq!(model.def(user_def).kind(), DefKind::Object);
  assert!(model.def(user_def).aliased().is_none());

  // `a: ReqId` and `b: ReqId!` and `c: AlsoReqId` all expand to the exact same `id!` `TyId`.
  let a_expr = field_type(model, "^::app::Query", "a");
  let b_expr = field_type(model, "^::app::Query", "b");
  let c_expr = field_type(model, "^::app::Query", "c");
  let TypeExprKind::Alias(a_alias) = model.type_expr(a_expr).kind() else {
    panic!("expected TypeExprKind::Alias for `a`");
  };
  assert_eq!(a_alias.def(), req_id_def);
  assert!(a_alias.args().is_empty());
  assert!(!model.type_expr(a_expr).non_null());
  assert!(model.type_expr(b_expr).non_null());
  assert_eq!(model.type_expr(a_expr).ty(), model.type_expr(b_expr).ty());
  assert_eq!(model.type_expr(a_expr).ty(), model.type_expr(c_expr).ty());
  let a_ty = model.ty(model.type_expr(a_expr).ty());
  assert!(a_ty.non_null());
  let TyKind::Named(named) = a_ty.kind() else {
    panic!("expected TyKind::Named");
  };
  assert_eq!(named.def(), model.builtins().id());

  // `d: ReqIds` expands to `[id!]`, never naming an alias inside `TyKind`.
  let d_expr = field_type(model, "^::app::Query", "d");
  assert!(matches!(
    model.type_expr(d_expr).kind(),
    TypeExprKind::Alias(alias) if alias.def() == req_ids_def
  ));
  let d_ty = model.ty(model.type_expr(d_expr).ty());
  assert!(!d_ty.non_null());
  let TyKind::List(elem) = d_ty.kind() else {
    panic!("expected TyKind::List");
  };
  assert_eq!(elem, model.type_expr(a_expr).ty());

  // `OptInt` vs `OptInt!`.
  let e_expr = field_type(model, "^::app::Query", "e");
  let f_expr = field_type(model, "^::app::Query", "f");
  assert!(!model.ty(model.type_expr(e_expr).ty()).non_null());
  assert!(model.ty(model.type_expr(f_expr).ty()).non_null());

  // `p1: UserPage` and `p2: PageOf<User>` share one expanded `TyId` for `Page<User>`.
  let p1_expr = field_type(model, "^::app::Query", "p1");
  let p2_expr = field_type(model, "^::app::Query", "p2");
  let TypeExprKind::Alias(p2_alias) = model.type_expr(p2_expr).kind() else {
    panic!("expected Alias");
  };
  assert_eq!(p2_alias.def(), page_of_def);
  assert_eq!(p2_alias.args().len(), 1);
  assert_eq!(model.type_expr(p2_expr).written_args().len(), 1);
  assert_eq!(model.type_expr(p1_expr).ty(), model.type_expr(p2_expr).ty());

  // `Model::instantiations` records `Page<User>` under `Page` and `NonZero<u32>` under `NonZero`,
  // never under the aliases.
  assert!(
    model
      .instantiations(page_def)
      .contains(&model.type_expr(p1_expr).ty())
  );
  assert!(model.instantiations(page_of_def).is_empty());
  let nz_expr = field_type(model, "^::app::Query", "nz");
  assert!(
    model
      .instantiations(model.builtins().non_zero())
      .contains(&model.type_expr(nz_expr).ty())
  );

  // `u7` referenced only inside a type alias was materialized by the widths pre-pass.
  assert!(model.lookup(Namespace::Type, "^::core::u7").is_some());
}

/// Visitor walk reaches `Site::AliasedType` for every alias's aliased type.
#[test]
fn visitor_reaches_aliased_type_site() {
  let text = "\
    type Wrap<T = i32> = [T!]\n\
    type Query { xs: Wrap }\n";
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_integers(IntegerProvider::numo())
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());

  #[derive(Default)]
  struct Sites {
    aliased: Vec<(DefId, TypeExprId)>,
  }
  impl Visitor for Sites {
    fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
      if cx.site() == Some(Site::AliasedType)
        && let Some(def) = cx.def()
      {
        self.aliased.push((def, ty));
      }
    }
  }

  let mut sites = Sites::default();
  let reported = visit(&analysis, Packages::Root, &mut sites);
  assert!(reported.is_empty());
  let model = analysis.model();
  let wrap = model.lookup(Namespace::Type, "^::app::Wrap").expect("Wrap");
  let aliased_root = model.def(wrap).aliased().expect("aliased");
  // `[T!]` and its nested element `T!` both carry `Site::AliasedType`.
  assert_eq!(sites.aliased.len(), 2);
  assert_eq!(sites.aliased[0], (wrap, aliased_root));
  assert_eq!(sites.aliased[1].0, wrap);
}

/// Parameterized aliases: defaults, arity, and `where` bounds (both passed through to the aliased
/// type and checked at occurrences with written or defaulted arguments).
#[test]
fn parameterized_aliases_defaults_arity_and_bounds() {
  // Valid: trailing default, default referencing earlier param, `where` clause forwarding bound.
  let ok = analyze_one(
    "\
    type Dict<K, V = string> = HashMap<K, V> where K: MapKey\n\
    type Same<A, B = A> = HashMap<A, B> where A: MapKey\n\
    type Query {\n\
      d1: Dict<string>\n\
      d2: Dict<i32, bool>\n\
      s: Same<i32>\n\
    }\n",
  );
  assert!(ok.is_ok(), "{:#?}", ok.diagnostics());

  // Missing `where K: MapKey` on alias fails on the aliased type `HashMap<K, V>`.
  let missing_where = analyze_one(
    "\
    type BadDict<K, V> = HashMap<K, V>\n\
    type Query { d: BadDict<string, i32> }\n",
  );
  assert_eq!(codes(&missing_where), [UNSATISFIED_BOUND]);

  // Unsatisfied bound on alias occurrence (written argument `User` does not satisfy `MapKey`).
  let bad_written = analyze_one(
    "\
    type User { id: ID }\n\
    type Dict<K, V = i32> = HashMap<K, V> where K: MapKey\n\
    type Query { d: Dict<User> }\n",
  );
  assert_eq!(codes(&bad_written), [UNSATISFIED_BOUND]);

  // Unsatisfied bound on alias occurrence via omitted defaulted argument.
  let bad_default = analyze_one(
    "\
    type User { id: ID }\n\
    type Dict<K = User, V = i32> = HashMap<K, V> where K: MapKey\n\
    type Query { d: Dict }\n",
  );
  assert_eq!(codes(&bad_default), [UNSATISFIED_BOUND]);

  // Non-trailing default and cyclic default.
  let non_trailing = analyze_one(
    "\
    type Bad<A = i32, B> = [B]\n\
    type Query { x: Bad<i32, i32> }\n",
  );
  assert_eq!(codes(&non_trailing), [GENERIC_DEFAULT]);

  let cyclic_default = analyze_one(
    "\
    type Bad<A = B, B = A> = [A]\n\
    type Query { x: Bad<i32, i32> }\n",
  );
  assert_eq!(codes(&cyclic_default), [GENERIC_DEFAULT]);

  // Wrong arity (too few and too many).
  let too_few = analyze_one(
    "\
    type Pair<A, B> = HashMap<A, B> where A: MapKey\n\
    type Query { x: Pair<string> }\n",
  );
  assert_eq!(codes(&too_few), [GENERIC_ARITY]);

  let too_many = analyze_one(
    "\
    type Single<A> = [A]\n\
    type Query { x: Single<i32, string> }\n",
  );
  assert_eq!(codes(&too_many), [GENERIC_ARITY]);
}

/// Aliases in `implements` and `where` bounds: interface and marker aliases accepted (including
/// transitive implementation and field checking), non-interface / list aliases refused.
#[test]
fn aliases_in_implements_and_bounds() {
  let ok = analyze_one(
    "\
    interface Base { id: ID! }\n\
    interface Node implements Base { id: ID! }\n\
    interface Tag @marker\n\
    type BaseAlias = Base\n\
    type NodeAlias = Node\n\
    type TagAlias = Tag\n\
    type User implements BaseAlias & NodeAlias & TagAlias { id: ID! }\n\
    scalar Code implements TagAlias\n\
    type Box<T> where T: NodeAlias & TagAlias { item: T }\n\
    type Query { b: Box<User> c: Code }\n",
  );
  assert!(ok.is_ok(), "{:#?}", ok.diagnostics());

  // Missing interface field caught through interface alias.
  let missing_field = analyze_one(
    "\
    interface Node { id: ID! }\n\
    type NodeAlias = Node\n\
    type User implements NodeAlias { name: String }\n\
    type Query { u: User }\n",
  );
  assert_eq!(
    codes(&missing_field),
    ["smear::schema::missing-interface-field"]
  );

  // Self-implementing interface caught through interface alias.
  let self_impl = analyze_one(
    "\
    interface A implements BAlias { id: ID! }\n\
    interface B implements AAlias { id: ID! }\n\
    type AAlias = A\n\
    type BAlias = B\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(
    codes(&self_impl),
    [
      "smear::schema::self-implementing-interface",
      "smear::schema::self-implementing-interface",
    ]
  );

  // Non-interface alias in `implements` -> `implements-non-interface`.
  let bad_impl_obj = analyze_one(
    "\
    type Thing { id: ID }\n\
    type ThingAlias = Thing\n\
    type ListAlias = [Thing]\n\
    type User implements ThingAlias & ListAlias { id: ID }\n\
    type Query { u: User }\n",
  );
  assert_eq!(
    codes(&bad_impl_obj),
    [
      "smear::schema::implements-non-interface",
      "smear::schema::implements-non-interface",
    ]
  );

  // Non-interface alias in `where` bound -> `invalid-bound`.
  let bad_bound = analyze_one(
    "\
    type Thing { id: ID }\n\
    type ThingAlias = Thing\n\
    type ListAlias = [Thing]\n\
    type Box<T> where T: ThingAlias { item: T }\n\
    type Box2<T> where T: ListAlias { item: T }\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(codes(&bad_bound), [INVALID_BOUND, INVALID_BOUND]);

  // Marker alias misuse: defining `type MyKey = MapKey` is valid, but wrapping it in a list or
  // using it as a field type is `marker-misuse`; scalar implementing non-marker alias is
  // `marker-misuse`.
  let marker_bad = analyze_one(
    "\
    interface Mark @marker\n\
    interface Plain { id: ID }\n\
    type MarkAlias = Mark\n\
    type PlainAlias = Plain\n\
    type BadList = [Mark]\n\
    scalar S implements PlainAlias\n\
    type Query { m: MarkAlias s: S }\n",
  );
  assert_eq!(
    codes(&marker_bad),
    [MARKER_MISUSE, MARKER_MISUSE, MARKER_MISUSE]
  );
}

/// Aliases in unions, root operation types, qualified enum prefixes, `TypeRef`, and `NonZero`.
#[test]
fn aliases_in_unions_roots_enums_typeref_and_nonzero() {
  // Valid union, root operations, qualified enum prefix (direct, chained, non-null), TypeRef,
  // and NonZero.
  let ok = analyze_one(
    "\
    type User { id: ID }\n\
    type UserAlias = User\n\
    union Entity = UserAlias\n\
    enum Color { RED GREEN }\n\
    type Shade = Color\n\
    type Tint = Shade\n\
    type ReqShade = Color!\n\
    type SmallInt = u16\n\
    type Ref = TypeRef\n\
    type Refs = [TypeRef!]\n\
    directive @meta(t: Ref, ts: Refs, c: Shade = Shade::RED) on OBJECT\n\
    type Root @meta(t: UserAlias, ts: [UserAlias]) {\n\
      e: Entity\n\
      c1(a: Color = Tint::GREEN): Int\n\
      c2(a: ReqShade = ReqShade::RED): Int\n\
      nz: NonZero<SmallInt>\n\
    }\n\
    type RootAlias = Root\n\
    schema { query: RootAlias }\n",
  );
  assert!(ok.is_ok(), "{:#?}", ok.diagnostics());
  let model = ok.model();

  // `TypeRef` value names the alias's own `DefId` (`UserAlias`), not the expanded `User`.
  let user_alias = model
    .lookup(Namespace::Type, "^::app::UserAlias")
    .expect("UserAlias");
  let root = model.lookup(Namespace::Type, "^::app::Root").expect("Root");
  let app = model.application(model.def(root).applications()[0]);
  let t_arg = app
    .arguments()
    .iter()
    .find(|arg| model.member(arg.argument()).name() == "t")
    .expect("t arg");
  assert_eq!(
    model.value(t_arg.value()).kind(),
    ValueKind::Type(user_alias)
  );

  // Non-object alias as union member -> `union-member-not-object`.
  let bad_union = analyze_one(
    "\
    scalar S\n\
    type SAlias = S\n\
    type UList = [Query]\n\
    union U = SAlias | UList\n\
    type Query { u: U }\n",
  );
  assert_eq!(
    codes(&bad_union),
    [
      "smear::schema::union-member-not-object",
      "smear::schema::union-member-not-object",
    ]
  );

  // Non-object alias as root operation -> `root-operation-type-not-object`.
  let bad_root = analyze_one(
    "\
    scalar S\n\
    type SAlias = S\n\
    type ListRoot = [S]\n\
    schema { query: SAlias mutation: ListRoot }\n",
  );
  assert_eq!(
    codes(&bad_root),
    [
      "smear::schema::root-operation-type-not-object",
      "smear::schema::root-operation-type-not-object",
    ]
  );

  // Duplicate root via alias (including non-null alias) -> `shared-root-operation-type`.
  let dup_root = analyze_one(
    "\
    type Q { ok: Int }\n\
    type QAlias = Q!\n\
    schema { query: Q mutation: QAlias }\n",
  );
  assert_eq!(
    codes(&dup_root),
    ["smear::schema::shared-root-operation-type"]
  );

  // Wrong / non-enum / list alias as qualified enum prefix -> refused.
  let bad_enum_prefix = analyze_one(
    "\
    enum A { X }\n\
    enum B { X }\n\
    type BAlias = B\n\
    type ListA = [A]\n\
    type IntAlias = Int\n\
    type Query {\n\
      f1(a: A = BAlias::X): Int\n\
      f2(a: A = ListA::X): Int\n\
      f3(a: A = IntAlias::X): Int\n\
    }\n",
  );
  assert_eq!(
    codes(&bad_enum_prefix),
    [
      "smear::schema::invalid-default-value",
      "smear::schema::invalid-default-value",
      "smear::schema::invalid-default-value",
    ]
  );

  // `NonZero<BadAlias>` and `NonZero<NonNullIntAlias>` -> `nonzero-argument`.
  let bad_nz = analyze_one(
    "\
    type StrAlias = string\n\
    type ReqU32 = u32!\n\
    type Query {\n\
      a: NonZero<StrAlias>\n\
      b: NonZero<ReqU32>\n\
    }\n",
  );
  assert_eq!(codes(&bad_nz), [NONZERO_ARGUMENT, NONZERO_ARGUMENT]);

  // `TypeRef` alias misused in field / field argument / input object reached from field argument.
  let bad_typeref = analyze_one(
    "\
    type Ref = TypeRef\n\
    type Refs = [TypeRef!]\n\
    input Bind { r: Refs }\n\
    type BindAlias = Bind\n\
    type Query {\n\
      a: Ref\n\
      b(x: Refs): Int\n\
      c(x: BindAlias): Int\n\
    }\n",
  );
  assert_eq!(
    codes(&bad_typeref),
    [TYPEREF_MISUSE, TYPEREF_MISUSE, TYPEREF_MISUSE]
  );
}

/// Member type kinds, OneOf, `@deprecated`, circular input fields, self-referential directives,
/// and generic alias instantiations are all judged through alias expansion.
#[test]
fn rules_judge_expanded_types_and_generic_alias_instantiations() {
  // Output vs input mismatch via direct, list, collection, and generic aliases.
  let kinds = analyze_one(
    "\
    input In { x: Int }\n\
    type Obj { x: Int }\n\
    type Box<T> { v: T }\n\
    type InAlias = In\n\
    type InList = [In]\n\
    type BadMap = HashMap<string, Obj>\n\
    type Wrap<T> = Box<T>\n\
    type Query {\n\
      f1: InAlias\n\
      f2: InList\n\
      f3(m: BadMap): Int\n\
      f4: Wrap<In>\n\
    }\n",
  );
  assert_eq!(
    codes(&kinds),
    [
      "smear::schema::field-type-not-output-type",
      "smear::schema::field-type-not-output-type",
      "smear::schema::argument-type-not-input-type",
      "smear::schema::field-type-not-output-type",
    ]
  );

  // Non-null alias makes `@oneOf` field non-null and `@deprecated` arg/input field required.
  let req_nulls = analyze_one(
    "\
    type ReqInt = Int!\n\
    input Choice @oneOf { a: ReqInt }\n\
    input ChoiceG<T> @oneOf { a: T }\n\
    type ChoiceAlias<T> = ChoiceG<T>\n\
    input Dep { a: ReqInt @deprecated }\n\
    type Query {\n\
      f(a: ReqInt @deprecated, c: ChoiceAlias<Int!>): Int\n\
    }\n",
  );
  assert_eq!(
    codes(&req_nulls),
    [
      "smear::schema::one-of-field-not-nullable",
      "smear::schema::deprecated-required-input-field",
      "smear::schema::deprecated-required-argument",
      "smear::schema::one-of-field-not-nullable",
    ]
  );

  // Circular non-null input field through a non-null alias.
  let circular = analyze_one(
    "\
    type ReqB = B!\n\
    type ReqA = A!\n\
    input A { b: ReqB }\n\
    input B { a: ReqA }\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(
    codes(&circular),
    ["smear::schema::circular-non-null-input-field"]
  );

  // Self-referential directive through an alias (and opaque scalar alias stays accepted).
  let self_dir = analyze_one(
    "\
    type InAlias = In\n\
    input In @d { x: Int }\n\
    directive @d(a: InAlias) on INPUT_OBJECT\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(
    codes(&self_dir),
    ["smear::schema::self-referential-directive"]
  );

  let opaque_dir = analyze_one(
    "\
    scalar Opaque<T>\n\
    type OpaqueIn = Opaque<In>\n\
    input In @d { x: Int }\n\
    directive @d(a: OpaqueIn) on INPUT_OBJECT\n\
    type Query { ok: Int }\n",
  );
  assert!(opaque_dir.is_ok(), "{:#?}", opaque_dir.diagnostics());

  // Coercion of values (required non-null alias field, input object literal, set/map alias).
  let bad_coerce = analyze_one(
    "\
    type ReqInt = Int!\n\
    type StrMap<V> = HashMap<string, V>\n\
    input In { a: ReqInt }\n\
    type Query {\n\
      f(i: In = {}, m: StrMap<Int> = map!{ \"k\" => \"bad\" }): Int\n\
    }\n",
  );
  assert_eq!(
    codes(&bad_coerce),
    [
      "smear::schema::missing-required-input-object-field",
      "smear::schema::invalid-default-value",
    ]
  );
}

/// Alias cycles (`smear::graphqlx::alias-cycle`): direct, nested in list/generic, mutual 2-cycle
/// and 3-cycle (reported once per SCC at least `DefId`), non-cyclic alias referencing cyclic alias
/// stays silent (no cascade), and cycle through a definition body is valid.
#[test]
fn alias_cycles_and_non_cycles() {
  // Direct self-cycle.
  let direct = analyze_one("type A = A\ntype Query { a: A }\n");
  assert_eq!(codes(&direct), [ALIAS_CYCLE]);

  // Nested inside generic / list.
  let nested = analyze_one(
    "\
    type Node<T> { v: T }\n\
    type Tree = Node<Tree>\n\
    type Query { t: Tree }\n",
  );
  assert_eq!(codes(&nested), [ALIAS_CYCLE]);

  let list_cycle = analyze_one("type Loop = [Loop]\ntype Query { x: Loop }\n");
  assert_eq!(codes(&list_cycle), [ALIAS_CYCLE]);

  // Mutual 2-cycle and 3-cycle: reported once per SCC, and non-cyclic `Outer` pointing into it
  // does not add a second error.
  let mutual = analyze_one(
    "\
    type Outer = A\n\
    type A = B\n\
    type B = C\n\
    type C = A\n\
    type Query { o: Outer }\n",
  );
  assert_eq!(codes(&mutual), [ALIAS_CYCLE]);
  let diag = mutual.diagnostics().iter().next().expect("diagnostic");
  let msg = diag.to_string();
  assert!(
    msg.contains("`A`"),
    "expected report at least member `A`, got: {msg}"
  );

  // Cycle through a definition body is NOT an alias cycle.
  let through_body = analyze_one(
    "\
    type Next = Node\n\
    type Node { next: Next }\n\
    type Query { root: Node }\n",
  );
  assert!(through_body.is_ok(), "{:#?}", through_body.diagnostics());
}

/// `smear::graphqlx::alias-misuse`: extending a type alias under any extension keyword is refused
/// at the target with help naming the expanded definition (direct, chained, generic), never
/// colliding with `orphan-extension`, and silent beside a phase error.
#[test]
fn alias_misuse_on_extensions() {
  let direct = analyze_one(
    "\
    type User { id: ID }\n\
    type UserAlias = User\n\
    extend type UserAlias { extra: Int }\n\
    type Query { u: User }\n",
  );
  assert_eq!(codes(&direct), [ALIAS_MISUSE]);
  let diag = direct.diagnostics().iter().next().expect("diagnostic");
  assert!(
    diag.help().is_some_and(|h| h.contains("`User`")),
    "help must name expanded definition `User`: {:?}",
    diag.help()
  );

  // Through alias chain and generic alias (`Comparable<User>` -> `Comparable`), and other keywords.
  let chained = analyze_one(
    "\
    interface Comparable<T> { cmp: T }\n\
    type Cmp<T> = Comparable<T>\n\
    type CmpInt = Cmp<Int>\n\
    extend interface CmpInt { more: Int }\n\
    scalar S\n\
    type SA = S\n\
    extend scalar SA @specifiedBy(url: \"https://example.com\")\n\
    type Ids = [ID!]\n\
    extend type Ids { nope: Int }\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(codes(&chained), [ALIAS_MISUSE, ALIAS_MISUSE, ALIAS_MISUSE]);
  let helps: Vec<&str> = chained
    .diagnostics()
    .iter()
    .filter_map(|d| d.help())
    .collect();
  assert!(
    helps[0].contains("`Comparable`"),
    "expected `Comparable` in help: {:?}",
    helps[0]
  );
  assert!(
    helps[1].contains("`S`"),
    "expected `S` in help: {:?}",
    helps[1]
  );

  // Cross-package extension of a dependency's alias reports `alias-misuse` alone, never
  // `orphan-extension`.
  let dep = Package::new("dep", Layout::Flat, Tier::Std).with_files([SourceFile::new(
    "dep.graphqlx",
    "type Point { x: Float }\ntype Pt = Point\n",
  )]);
  let root = Package::new("app", Layout::Flat, Tier::Std)
    .with_dependencies(["dep"])
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "extend type ^::dep::Pt { y: Float }\ntype Query { p: ^::dep::Pt }\n",
    )]);
  let cross = analyze(&root, &[dep], &Limits::new(), &Options::new());
  assert_eq!(codes(&cross), [ALIAS_MISUSE]);
  let diag = cross.diagnostics().iter().next().expect("diagnostic");
  assert!(
    diag.help().is_some_and(|h| h.contains("`Point`")),
    "help must name `Point`: {:?}",
    diag.help()
  );

  // Silence beside a phase error: an extension whose contribution already has an error (e.g.
  // an unresolved target or phase-marked contribution) emits no duplicate `alias-misuse`.
  let beside_phase = analyze_one(
    "\
    type User { id: ID }\n\
    type UserAlias = User\n\
    extend type UserAlias { bad: Missing }\n\
    type Query { u: User }\n",
  );
  // Extension body is not lowered on an alias, so `Missing` is not lowered -> single `alias-misuse`.
  assert_eq!(codes(&beside_phase), [ALIAS_MISUSE]);
}

/// Tiers and compile-time metadata for type aliases.
#[test]
fn alias_tiers_and_metadata() {
  // Tier of an alias equals its expansion's tier.
  let tiers = analyze_one(
    "\
    type CoreAlias = i32\n\
    type AllocAlias = [i32]\n\
    type StdAlias = HashMap<string, i32>\n\
    type Query { a: CoreAlias b: AllocAlias c: StdAlias }\n",
  );
  assert!(tiers.is_ok(), "{:#?}", tiers.diagnostics());
  let model = tiers.model();
  for (name, expected) in [
    ("^::app::CoreAlias", Tier::Core),
    ("^::app::AllocAlias", Tier::Alloc),
    ("^::app::StdAlias", Tier::Std),
  ] {
    let def = model.lookup(Namespace::Type, name).expect(name);
    assert_eq!(model.def(def).tier(), expected, "{name}");
    assert!(!model.def(def).is_metadata(), "{name}");
  }

  // `core` package using a dependency's `alloc` alias (directly and via omitted default).
  let dep = Package::new("dep", Layout::Flat, Tier::Alloc).with_files([SourceFile::new(
    "dep.graphqlx",
    "type Text = string\ntype Opt<T = string> = T\n",
  )]);
  let root = Package::new("app", Layout::Flat, Tier::Core)
    .with_dependencies(["dep"])
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Query { a: ^::dep::Text b: ^::dep::Opt c: ^::dep::Opt<i32> }\n",
    )]);
  let cross_tier = analyze(&root, &[dep], &Limits::new(), &Options::new());
  assert_eq!(codes(&cross_tier), [TIER_CODE, TIER_CODE]);

  // Metadata-only alias in a `core` package: `is_metadata() == true`, accepted by default,
  // rejected under `Options::judged_metadata`.
  let meta_text = "\
    type Tags = [string!]\n\
    directive @doc(tags: Tags) on OBJECT\n\
    type Query @doc(tags: [\"a\"]) { ok: Int }\n";
  let meta_root = Package::new("app", Layout::Flat, Tier::Core)
    .with_files([SourceFile::new("schema.graphqlx", meta_text)]);
  let meta_ok = analyze(&meta_root, &[], &Limits::new(), &Options::new());
  assert!(meta_ok.is_ok(), "{:#?}", meta_ok.diagnostics());
  let tags_def = meta_ok
    .model()
    .lookup(Namespace::Type, "^::app::Tags")
    .expect("Tags");
  assert!(meta_ok.model().def(tags_def).is_metadata());
  assert_eq!(meta_ok.model().def(tags_def).tier(), Tier::Alloc);

  let meta_judged = analyze(
    &meta_root,
    &[],
    &Limits::new(),
    &Options::new().with_judged_metadata(true),
  );
  assert!(!meta_judged.is_ok());
  assert!(codes(&meta_judged).contains(&TIER_CODE));

  // Metadata alias also reached from runtime becomes non-metadata and reports `tier`.
  let both = analyze_tier(
    Tier::Core,
    "\
    type Tags = [string!]\n\
    directive @doc(tags: Tags) on OBJECT\n\
    type Query @doc(tags: [\"a\"]) { tags: Tags }\n",
  );
  assert!(!both.is_ok());
  let tags_both = both
    .model()
    .lookup(Namespace::Type, "^::app::Tags")
    .expect("Tags");
  assert!(!both.model().def(tags_both).is_metadata());
  assert!(codes(&both).contains(&TIER_CODE));
}

/// Budgets (`max_substitutions`, `max_generic_depth`, `max_instantiations`), deep iterative alias
/// chains on a small thread stack, DAG alias explosion bounded, and `UnboundedInstantiation`.
#[test]
fn budgets_deep_chains_dag_and_growth() {
  // `max_generic_depth` stops deep list expansion through aliases.
  let deep_lists = analyze_limits(
    "\
    type L1<T> = [T]\n\
    type L2<T> = L1<L1<T>>\n\
    type L3<T> = L2<L2<T>>\n\
    type Query { x: L3<i32> }\n",
    &Limits::new().with_max_generic_depth(2),
  );
  assert!(codes(&deep_lists).contains(&RESOURCE_LIMIT));

  // `max_substitutions` stops alias expansion with a tight substitution budget.
  let tight_subs = analyze_limits(
    "\
    type A<T> = [T]\n\
    type B<T> = A<T>\n\
    type Query { x: B<i32> }\n",
    &Limits::new().with_max_substitutions(0),
  );
  assert!(codes(&tight_subs).contains(&RESOURCE_LIMIT));

  // `max_instantiations` stops closed generic instantiations created through aliases.
  let tight_inst = analyze_limits(
    "\
    type Box<T> { v: T }\n\
    type B1 = Box<i32>\n\
    type B2 = Box<string>\n\
    type Query { a: B1 b: B2 }\n",
    &Limits::new().with_max_instantiations(1),
  );
  assert!(codes(&tight_inst).contains(&RESOURCE_LIMIT));

  // Deep non-cyclic chain of 600 aliases in reverse definition order on a 2 MiB thread stack:
  // proves expansion is strictly iterative (no stack overflow).
  let mut chain = String::from("type Query { x: A0 }\n");
  for i in 0..600usize {
    chain.push_str(&format!("type A{i} = A{}\n", i + 1));
  }
  chain.push_str("type A600 = i32\n");
  #[cfg(feature = "std")]
  let deep_ok = {
    let handle = std::thread::Builder::new()
      .stack_size(2 * 1024 * 1024)
      .spawn(move || analyze_one(&chain))
      .expect("spawn thread");
    handle.join().expect("thread finished without overflow")
  };
  #[cfg(not(feature = "std"))]
  let deep_ok = analyze_one(&chain);
  assert!(deep_ok.is_ok(), "{:#?}", deep_ok.diagnostics());

  // Exponential-shape DAG of generic aliases stays bounded by `max_generic_depth` and terminates
  // promptly with `resource-limit`.
  let mut dag = String::from("type Pair<A, B> { a: A b: B }\ntype D0<T> = Pair<T, T>\n");
  for i in 1..=20usize {
    dag.push_str(&format!(
      "type D{i}<T> = D{prev}<D{prev}<T>>\n",
      prev = i - 1
    ));
  }
  dag.push_str("type Query { x: D20<i32> }\n");
  let dag_res = analyze_one(&dag);
  assert!(codes(&dag_res).contains(&RESOURCE_LIMIT));

  // `UnboundedInstantiation` detects growth through a type alias.
  let growth = analyze_one(
    "\
    type NestAlias<X> = Nest<X>\n\
    type Nest<T> { value: T deeper: NestAlias<[T]> }\n\
    type Query { nest: Nest<i32> }\n",
  );
  assert!(growth.is_ok(), "{:#?}", growth.diagnostics());
  let nest = growth
    .model()
    .lookup(Namespace::Type, "^::app::Nest")
    .expect("Nest");
  assert!(growth.model().def(nest).grows());
  let reported = visit(
    &growth,
    Packages::Supplied,
    &mut UnboundedInstantiation::new(),
  );
  assert_eq!(reported.len(), 1);
  assert_eq!(
    reported.iter().next().expect("diag").code().as_str(),
    UNBOUNDED
  );
}

/// File and dependency permutation determinism with type aliases.
#[test]
fn permutation_determinism_with_aliases() {
  let dep_a = Package::new("alpha", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("a.graphqlx", "type Label = string!\n")]);
  let dep_b = Package::new("beta", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("b.graphqlx", "type Count = i32!\n")]);
  let f1 = SourceFile::new(
    "one.graphqlx",
    "type Pair<T> = [T]\ntype A = B\ntype B = A\n",
  );
  let f2 = SourceFile::new(
    "two.graphqlx",
    "type Labels = Pair<^::alpha::Label>\n\
     type Query { labels: Labels count: ^::beta::Count bad: A }\n",
  );
  let root1 = Package::new("app", Layout::Flat, Tier::Std)
    .with_dependencies(["alpha", "beta"])
    .with_files([f1.clone(), f2.clone()]);
  let root2 = Package::new("app", Layout::Flat, Tier::Std)
    .with_dependencies(["beta", "alpha"])
    .with_files([f2, f1]);

  let a1 = analyze(
    &root1,
    &[dep_a.clone(), dep_b.clone()],
    &Limits::new(),
    &Options::new(),
  );
  let a2 = analyze(&root2, &[dep_b, dep_a], &Limits::new(), &Options::new());
  assert_eq!(a1, a2);
  assert_eq!(codes(&a1), [ALIAS_CYCLE]);
}

/// Both parser layers (`Syntactic` and `Lossless`) agree identically on valid and invalid alias
/// programs.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree_on_aliases() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type Id = id!\ntype Ids = [Id]\ntype Query { ids: Ids }\n",
    "type Dict<K, V = i32> = HashMap<K, V> where K: MapKey\ntype Query { d: Dict<string> }\n",
    "type A = B\ntype B = A\ntype Query { a: A }\n",
    "type User { id: ID }\ntype U = User\nextend type U { extra: Int }\ntype Query { u: U }\n",
    "type Thing { id: ID }\ntype TA = Thing\ntype Box<T> where T: TA { x: T }\ntype Query { ok: Int }\n",
  ] {
    let syntactic = analyze_one(text);
    let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
      .with_files([SourceFile::new("schema.graphqlx", text)]);
    let (lossless, _trees) = analyze_with(
      &Lossless::new(),
      &root,
      &[],
      &Limits::new(),
      &Options::new(),
    );
    assert_eq!(lossless, syntactic, "{text:?}");
  }
}

/// Regression tests for shared exponential alias DAGs (`written_types` and
/// `self_referential_directive`), open alias expansions hiding closed invalid defaults, repeated
/// wide alias diagnostic amplification, non-null interface aliases, defaulted bound-cache hits,
/// fully defaulted generic enum alias prefixes, erased metadata arguments, and wide generic alias
/// rule checks.
#[test]
fn shared_dag_scaling_and_directive_cycle_with_aliases() {
  use std::fmt::Write as _;

  // 35-level doubling DAG (2^35 - 1 paths, 36 distinct nodes): exercises both `written_types`
  // (via omitted default on `Box`) and `self_referential_directive` (via `input Pair`).
  let mut src = String::from(
    "input Pair<X, Y> { x: X y: Y }\n\
     input Box<T = Int> { t: T }\n\
     type A0 = Int\n",
  );
  for i in 1..=35 {
    let _ = writeln!(src, "type A{i} = Pair<A{}, A{}>", i - 1, i - 1);
  }
  src.push_str(
    "input Payload { x: A35 b: Box }\n\
     type Query { ok(p: Payload): Int }\n",
  );
  let analysis = analyze_one(&src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
}

#[test]
fn open_alias_expansion_validates_closed_inner_defaults_and_bounds_amplification() {
  use std::fmt::Write as _;

  // Open outer alias expansion holding a closed inner instantiation with an invalid default must
  // match writing the expanded type directly.
  let direct = analyze_one(
    "\
    input Bad<T> { x: T = 1 }\n\
    input Pair<X, Y> { x: X y: Y }\n\
    input Unused<T> { p: Pair<T, Bad<string>> }\n\
    type Query { ok: Int }\n",
  );
  let aliased = analyze_one(
    "\
    input Bad<T> { x: T = 1 }\n\
    input Pair<X, Y> { x: X y: Y }\n\
    type A<X, Y> = Pair<X, Bad<Y>>\n\
    input Unused<T> { p: A<T, string> }\n\
    type Query { ok: Int }\n",
  );
  assert_eq!(codes(&aliased), codes(&direct));
  assert_eq!(codes(&aliased), ["smear::schema::invalid-default-value"]);

  // Wide failing alias used M times reports at most one error per occurrence (not N*M).
  let mut wide = String::from("input Bad<T> { x: T = 1 }\n");
  let n = 12;
  let m = 10;
  for i in 0..n {
    let _ = writeln!(wide, "enum E{i} {{ V }}");
  }
  let _ = write!(wide, "input Wide<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    let _ = write!(wide, "T{i}");
  }
  wide.push_str("> { ");
  for i in 0..n {
    let _ = write!(wide, "f{i}: T{i} ");
  }
  wide.push_str("}\ntype BadWide = Wide<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    let _ = write!(wide, "Bad<E{i}>");
  }
  wide.push_str(">\ninput Uses { ");
  for j in 0..m {
    let _ = write!(wide, "u{j}: BadWide ");
  }
  wide.push_str("}\ntype Query { ok: Int }\n");
  let capped = analyze_limits(&wide, &Limits::new().with_max_diagnostics(0));
  // One report at each Bad<Ei> written on `BadWide`'s RHS (n) plus at most 1 per `Uses` field (m).
  assert!(
    capped.diagnostics().error_count() <= n + m,
    "expected <= {} errors, got {}",
    n + m,
    capped.diagnostics().error_count()
  );
}

#[test]
fn non_null_interface_aliases_rejected_consistently() {
  // `where T: NI` where `type NI = I!` -> `invalid-bound`.
  let bad_bound = analyze_one(
    "\
    interface I { id: ID }\n\
    type NI = I!\n\
    type Box<T> where T: NI { x: T }\n\
    type Obj implements I { id: ID }\n\
    type Query { b: Box<Obj> }\n",
  );
  assert_eq!(codes(&bad_bound), [INVALID_BOUND]);

  // `type Obj implements NI` where `type NI = I!` -> `implements-non-interface`, and neither
  // `satisfies` nor `satisfies_ty` treats `Obj` as implementing `I`.
  let bad_impl = analyze_one(
    "\
    interface I { id: ID }\n\
    type NI = I!\n\
    type Obj implements NI { id: ID }\n\
    type Box<T> where T: I { x: T }\n\
    type Query { b: Box<Obj> }\n",
  );
  let bad_codes = codes(&bad_impl);
  assert!(
    bad_codes.contains(&"smear::schema::implements-non-interface"),
    "expected implements-non-interface, got: {bad_codes:?}"
  );
  let model = bad_impl.model();
  let iface = model.lookup(Namespace::Type, "^::app::I").expect("I");
  let obj_ty = model
    .type_expr(field_type(model, "^::app::Query", "b"))
    .ty();
  let TyKind::Named(named) = model.ty(obj_ty).kind() else {
    panic!("expected named Box<Obj>");
  };
  let obj_arg = named.args()[0];
  assert!(!model.satisfies(obj_arg, iface));

  // `scalar S implements NM` where `type NM = M!` -> `marker-misuse`.
  let bad_marker = analyze_one(
    "\
    interface M @marker\n\
    type NM = M!\n\
    scalar S implements NM\n\
    type Query { s: S }\n",
  );
  assert_eq!(codes(&bad_marker), [MARKER_MISUSE]);
}

#[test]
fn defaulted_generic_enum_alias_prefix_and_erased_metadata_args() {
  // Fully defaulted generic alias works as a qualified enum value prefix.
  let ok_enum = analyze_one(
    "\
    enum Color { RED BLUE }\n\
    type ColorName<T = Color> = T\n\
    type ReqColorName<A = Color, B = A> = B!\n\
    input Filter {\n\
      c1: Color = ColorName::RED\n\
      c2: Color = ReqColorName::BLUE\n\
    }\n\
    type Query { ok(f: Filter): Int }\n",
  );
  assert!(ok_enum.is_ok(), "{:#?}", ok_enum.diagnostics());

  // Generic alias with a required parameter reports `generic-arity` when used as enum prefix.
  let missing_arg = analyze_one(
    "\
    enum Color { RED }\n\
    type Need<T> = T\n\
    input Filter { c: Color = Need::RED }\n\
    type Query { ok(f: Filter): Int }\n",
  );
  assert_eq!(codes(&missing_arg), [GENERIC_ARITY]);

  // Defaulted generic enum alias whose bound fails reports `unsatisfied-bound`.
  let bad_bound = analyze_one(
    "\
    interface Node { id: ID }\n\
    enum Color { RED }\n\
    type Bounded<T = Color> = T where T: Node\n\
    input Filter { c: Color = Bounded::RED }\n\
    type Query { ok(f: Filter): Int }\n",
  );
  assert_eq!(codes(&bad_bound), [UNSATISFIED_BOUND]);

  // Erased type arguments receive identical metadata exemptions whether spelled directly or
  // through an alias, and runtime uses revoke both identically.
  let direct_meta = analyze_tier(
    Tier::Core,
    "\
    type Erase<T> = i32\n\
    input Meta { text: string }\n\
    directive @d(v: Erase<Meta>) on OBJECT\n\
    type Query @d(v: 1) { ok: i32 }\n",
  );
  let alias_meta = analyze_tier(
    Tier::Core,
    "\
    type Erase<T> = i32\n\
    input Meta { text: string }\n\
    type M = Meta\n\
    directive @d(v: Erase<M>) on OBJECT\n\
    type Query @d(v: 1) { ok: i32 }\n",
  );
  assert!(direct_meta.is_ok(), "{:#?}", direct_meta.diagnostics());
  assert!(alias_meta.is_ok(), "{:#?}", alias_meta.diagnostics());

  let direct_revoked = analyze_tier(
    Tier::Core,
    "\
    type Erase<T> = i32\n\
    input Meta { text: string }\n\
    directive @d(v: Meta) on OBJECT\n\
    type Query @d(v: { text: \"a\" }) { ok: Erase<Meta> }\n",
  );
  let alias_revoked = analyze_tier(
    Tier::Core,
    "\
    type Erase<T> = i32\n\
    input Meta { text: string }\n\
    type M = Meta\n\
    directive @d(v: Meta) on OBJECT\n\
    type Query @d(v: { text: \"a\" }) { ok: Erase<M> }\n",
  );
  assert_eq!(codes(&direct_revoked), [TIER_CODE]);
  assert_eq!(codes(&alias_revoked), [TIER_CODE]);
}

/// Regression tests for R2/R3 findings and the 2026-12-18 §4.6 delta: discarded substituted
/// types are not phantom instantiations and do not enter `Model::instantiations`, while written
/// arguments, alias bounds, and defaults on the alias definition stay checked; zero-parameter and
/// defaulted enum prefixes share the fill table and `max_substitutions` budget; non-null object
/// aliases are refused at union member sites; and wide shared failing/clean subgraphs scale
/// linearly.
#[test]
fn discarded_args_budget_sharing_scaling_and_non_null_union() {
  use std::fmt::Write as _;

  // A discarded written argument that is invalid where it is written still reports there.
  let discarded_written_invalid = analyze_one(
    "\
    input Choice<X> @oneOf { v: X }\n\
    type Drop<T, U> = T\n\
    input I { v: Drop<i32, Choice<i32!>> }\n\
    type Query { ok(i: I): Int }\n",
  );
  assert_eq!(
    codes(&discarded_written_invalid),
    ["smear::schema::one-of-field-not-nullable"]
  );

  // A refused default written on an alias definition still reports once where written.
  let refused_default_once = analyze_one(
    "\
    input Choice<X> @oneOf { v: X }\n\
    type A<T = Choice<i32!>> = i32\n\
    input I { v: A }\n\
    type Query { ok(i: I): Int }\n",
  );
  assert_eq!(
    codes(&refused_default_once),
    ["smear::schema::one-of-field-not-nullable"]
  );

  // A discarded, well-formed substituted type (from an omitted default or nested alias) is not a
  // type of the program and adds nothing to `Model::instantiations`.
  let discarded_well_formed = analyze_one(
    "\
    type Box<T> { v: T }\n\
    type Drop<X, Y = Box<X>> = i32\n\
    type Wrap<T> = Drop<T, Box<T>>\n\
    type Query { a: Drop<i32> b: Wrap<i32> }\n",
  );
  assert!(
    discarded_well_formed.is_ok(),
    "{:#?}",
    discarded_well_formed.diagnostics()
  );
  let box_def = discarded_well_formed
    .model()
    .lookup(Namespace::Type, "^::app::Box")
    .expect("Box");
  assert!(
    discarded_well_formed
      .model()
      .instantiations(box_def)
      .is_empty(),
    "discarded substituted Box<i32> must not enter Model::instantiations"
  );

  // An unrelated alias with a discarded default cannot suppress an existing invalid default on a
  // written type (`Wrap<bool>` -> `Bad<bool>`).
  let no_suppression = analyze_one(
    "\
    input Bad<T> { n: T = 1 }\n\
    input Wrap<A, B = Bad<A>> { a: A }\n\
    type Flag<T, U = Wrap<T>> = bool\n\
    type Query { f(x: Wrap<bool>): bool other: Flag<bool> }\n",
  );
  assert_eq!(
    codes(&no_suppression),
    ["smear::schema::invalid-default-value"]
  );

  // Qualified enum prefix reuses the instantiation fill table and bound-checking cache without
  // charging `max_substitutions` or `max_bound_steps` a second time.
  let shared_budget = analyze_limits(
    "\
    interface Mark @marker\n\
    enum E implements Mark { V }\n\
    type A<T = E> = T where T: Mark\n\
    input I { x: A = A::V }\n\
    type Query { ok(i: I): Int }\n",
    &Limits::new()
      .with_max_substitutions(3)
      .with_max_bound_steps(4),
  );
  assert!(
    shared_budget.is_ok(),
    "expected cached enum prefix to stay within tight budgets: {:#?}",
    shared_budget.diagnostics()
  );

  // Zero-parameter enum alias prefix charges `max_substitutions` identically to a type occurrence,
  // and reuses a cached expansion without charging again.
  let zero_param_blocked = analyze_limits(
    "\
    enum E { V }\n\
    type A = E\n\
    type Query { f(x: E = A::V): i32 }\n",
    &Limits::new().with_max_substitutions(0),
  );
  assert_eq!(codes(&zero_param_blocked), [RESOURCE_LIMIT]);

  let zero_param_reused = analyze_limits(
    "\
    enum E { V }\n\
    type A = E\n\
    type Query { f(x: A = A::V, y: E = A::V): i32 }\n",
    &Limits::new().with_max_substitutions(1),
  );
  assert!(
    zero_param_reused.is_ok(),
    "expected 0-param enum prefix to reuse 1-step fill cache: {:#?}",
    zero_param_reused.diagnostics()
  );

  // An unused parameter whose omitted default is refused does not suppress reporting a real
  // failure introduced by the live parameter in the alias's expansion.
  let unused_refused_default = analyze_one(
    "\
    input Choice<T> @oneOf { a: T }\n\
    type Keep<T, U = Choice<i32!>> = Choice<T>\n\
    type Query { ok(x: Keep<i32!>): i32 }\n",
  );
  assert_eq!(
    codes(&unused_refused_default),
    [
      "smear::schema::one-of-field-not-nullable",
      "smear::schema::one-of-field-not-nullable",
    ]
  );

  // Non-null object alias in a union member is rejected consistently with direct `O!` (Z5).
  let non_null_union = analyze_one(
    "\
    type O { id: i32 }\n\
    type NN = O!\n\
    union U = O | NN\n\
    type Query { u: U }\n",
  );
  assert_eq!(
    codes(&non_null_union),
    ["smear::schema::union-member-not-object"]
  );

  // Linear scaling witnesses (R2 & R3):
  // 1) M input objects sharing wide alias `SharedWide = Wide<S0..SN>` (directive SCC vertices);
  // 2) M fields with distinct erased args `Erased<i32, S_i>` expanding to `Big<i32, ..., i32>`;
  // 3) M fields `Wrap<Choice<i32!>, S_i>` sharing failing subgraph `Fan<Choice<i32!>>` under
  //    distinct outer `Pair<Fan<X>, Y>` (suppression-aware subtree memoization);
  // 4) M fields typed `Wide!` beside an alias.
  let mut wide = String::from("input Choice<T> @oneOf { x: T }\nscalar Pair<A, B>\n");
  let n = 40;
  let m = 40;
  for i in 0..n {
    let _ = writeln!(wide, "scalar S{i}");
  }
  let _ = write!(wide, "input Wide<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    let _ = write!(wide, "P{i} = i32");
  }
  wide.push_str("> { ");
  for i in 0..n {
    let _ = write!(wide, "f{i}: P{i} ");
  }
  wide.push_str("}\ntype SharedWide = Wide<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    let _ = write!(wide, "S{i}");
  }
  wide.push_str(">\n");
  for j in 0..m {
    let _ = writeln!(wide, "input Holder{j} {{ w: SharedWide nn: Wide! }}");
  }
  let _ = write!(wide, "scalar Big<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    let _ = write!(wide, "P{i}");
  }
  wide.push_str(">\ntype WideBig<T> = Big<");
  for i in 0..n {
    if i > 0 {
      wide.push_str(", ");
    }
    wide.push('T');
  }
  wide.push_str(
    ">\ntype Erased<T, U> = WideBig<T>\ntype WrapFail<X, Y> = Pair<WideBig<X>, Y>\ntype Query {\n",
  );
  for j in 0..m {
    let _ = writeln!(wide, "  e{j}: Erased<i32, S{}>", j % n);
  }
  wide.push_str("}\n");
  let wide_res = analyze_one(&wide);
  assert!(wide_res.is_ok(), "{:#?}", wide_res.diagnostics());

  // Suppression-aware subtree memoization witness: M fields `WrapFail<Choice<i32!>, S_i>` report
  // exactly M `one-of-field-not-nullable` diagnostics (each at the written `Choice<i32!>` arg),
  // never re-walking `WideBig<Choice<i32!>>` per field.
  let mut supp = wide;
  supp.push_str("extend type Query {\n");
  for j in 0..m {
    let _ = writeln!(supp, "  w{j}: WrapFail<Choice<i32!>, S{}>", j % n);
  }
  supp.push_str("}\n");
  let supp_res = analyze_one(&supp);
  assert_eq!(supp_res.diagnostics().error_count(), m);
  assert!(
    codes(&supp_res)
      .into_iter()
      .all(|code| code == "smear::schema::one-of-field-not-nullable")
  );
}

/// Regression tests for Codex R4 findings:
/// 1) distinct failing argument sets sharing a wide clean subtree (`A<Out<Bad<Int>>, Out<Bad<Si>>>`)
///    stay linear in time and cache size;
/// 2) chained omitted defaults (`T0 = Box<Bad>, T1 = T0, ..., Tn = Tprev`) across M fields report
///    once at `T0` in linear time;
/// 3) alias expansion preserves independent implementation diagnostics (both required-argument and
///    duplicate `implements` entry);
/// 4) deep list alias chains share list suffix memoization across `TypeRefMisuse`,
///    `MemberTypeKind`, and `UnboundedInstantiation`.
#[test]
fn round_4_scaling_independent_implement_and_list_suffixes() {
  use std::fmt::Write as _;

  // 1) Distinct failing argument sets sharing `Wide<X> = Bag<X, S1..Sn>`.
  let n = 40;
  let m = 40;
  let mut r4_f1 = String::from(
    "input Bad<T> { v: T }\n\
     type Out<T> { v: T }\n\
     type Pair<X, Y> { x: X y: Y }\n",
  );
  for i in 1..=n {
    let _ = writeln!(r4_f1, "scalar S{i}");
  }
  let _ = write!(r4_f1, "type Bag<P0");
  for i in 1..=n {
    let _ = write!(r4_f1, ", P{i}");
  }
  r4_f1.push_str("> { v: P0 }\ntype Wide<X> = Bag<X");
  for i in 1..=n {
    let _ = write!(r4_f1, ", S{i}");
  }
  r4_f1.push_str(">\ntype A<X, Y> = Pair<Wide<X>, Y>\ntype Query {\n");
  for i in 1..=m {
    let _ = writeln!(
      r4_f1,
      "  f{i}: A<Out<Bad<i32>>, Out<Bad<S{}>>>",
      ((i - 1) % n) + 1
    );
  }
  r4_f1.push_str("}\n");
  let f1_res = analyze_one(&r4_f1);
  assert_eq!(f1_res.diagnostics().error_count(), 2 * m);
  assert!(
    codes(&f1_res)
      .into_iter()
      .all(|code| code == "smear::schema::field-type-not-output-type")
  );

  // 2) Chained omitted defaults `T0 = Box<Bad>, T1 = T0, ..., Tn = Tprev` across M fields.
  let mut r4_f2 = String::from("input Bad { x: i32 }\ntype Box<T> { x: T }\ntype A<T0 = Box<Bad>");
  for i in 1..=n {
    let _ = write!(r4_f2, ", T{i} = T{}", i - 1);
  }
  let _ = writeln!(r4_f2, "> = T{n}");
  r4_f2.push_str("type Query {\n");
  for i in 0..m {
    let _ = writeln!(r4_f2, "  a{i}: A");
  }
  r4_f2.push_str("}\n");
  let f2_res = analyze_one(&r4_f2);
  assert_eq!(
    codes(&f2_res),
    ["smear::schema::field-type-not-output-type"]
  );

  // 3) Independent implementation diagnostics through an alias match direct instantiation.
  let direct_impl = analyze_one(
    "\
    interface I<T> { f: i32 }\n\
    type C<T> implements I<T> & I<i32!> { f(arg: T): i32 }\n\
    type Query { c: C<i32!> }\n",
  );
  let alias_impl = analyze_one(
    "\
    interface I<T> { f: i32 }\n\
    type C<T> implements I<T> & I<i32!> { f(arg: T): i32 }\n\
    type Via<T> = C<T>\n\
    type Query { c: Via<i32!> }\n",
  );
  let mut direct_codes = codes(&direct_impl);
  let mut alias_codes = codes(&alias_impl);
  direct_codes.sort_unstable();
  alias_codes.sort_unstable();
  assert_eq!(alias_codes.len(), 2, "{:#?}", alias_impl.diagnostics());
  assert_eq!(alias_codes, direct_codes);

  // 4) Deep list alias chains across `TypeRefMisuse`, `MemberTypeKind`, and `UnboundedInstantiation`.
  let depth = 120usize;
  let mut deep_list = String::from(
    "input BadIn { x: i32 }\n\
     type Nest<T> { v: T next: G120<T> }\n\
     type L0 = i32\n\
     type B0 = BadIn\n\
     type R0 = TypeRef\n\
     type G0<T> = Nest<[T]>\n",
  );
  for i in 1..=depth {
    let _ = writeln!(deep_list, "type L{i} = [L{}]", i - 1);
    let _ = writeln!(deep_list, "type B{i} = [B{}]", i - 1);
    let _ = writeln!(deep_list, "type R{i} = [R{}]", i - 1);
    let _ = writeln!(deep_list, "type G{i}<T> = [G{}<T>]", i - 1);
  }
  let _ = writeln!(
    deep_list,
    "directive @ok(r: R{depth}) on OBJECT\n\
     type Query @ok(r: Query) {{ x: L{depth} bad_out: B{depth} bad: R{depth} g: G{depth}<i32> }}"
  );
  let list_limits = Limits::new().with_max_generic_depth(256);
  let list_res = analyze_limits(&deep_list, &list_limits);
  let mut list_codes = codes(&list_res);
  list_codes.sort_unstable();
  assert_eq!(
    list_codes,
    [TYPEREF_MISUSE, "smear::schema::field-type-not-output-type"],
    "{:#?}",
    list_res.diagnostics()
  );
  let growth_diags = visit(
    &list_res,
    Packages::Supplied,
    &mut UnboundedInstantiation::new(),
  );
  assert!(
    growth_diags
      .iter()
      .any(|diag: &Diagnostic| diag.code().as_str() == UNBOUNDED),
    "expected unbounded-instantiation through deep list alias: {growth_diags:#?}"
  );
}

/// `Choice` refuses a non-null argument, and the default of `Ref`'s `B` derives a `Choice` of its
/// `A`.
const CHOICE: &str = "input Choice<X> @oneOf { v: X }\nscalar Ref<A, B = Choice<A>>\n";

/// A rule judges an occurrence of an alias for the types it makes, and for no other: each mistake
/// is reported by whoever writes the type, and no use of an alias silences it.
#[test]
fn an_alias_occurrence_is_judged_for_the_types_it_makes() {
  let rows: &[(&str, &[&str])] = &[
    // The definition writes the whole type: no use of the alias repeats its mistake, or hides it.
    (
      "type R = Ref<i32!>\ntype Query { ok: i32 }\n",
      &["Ref<i32!>"],
    ),
    ("type R = Ref<i32!>\ntype Query { f: R }\n", &["Ref<i32!>"]),
    ("type R = Ref<i32!>\ntype Query { f: R! }\n", &["Ref<i32!>"]),
    (
      "type R = Ref<i32!>\ntype Query { f: R g: [R!] }\n",
      &["Ref<i32!>"],
    ),
    // An argument writes it.
    (
      "type Id<T> = T\ntype Query { f: Id<Ref<i32!>> }\n",
      &["Ref<i32!>"],
    ),
    (
      "type Id<T> = T\ntype Query { f: Id<Id<Ref<i32!>>>! }\n",
      &["Ref<i32!>"],
    ),
    (
      "type Id<T> = T\ntype Query { f(x: Id<Choice<i32!>>!): i32 }\n",
      &["i32!"],
    ),
    (
      "type List<T> = [T!]!\ntype Query { f(x: List<Choice<i32!>>): i32 }\n",
      &["i32!"],
    ),
    // A default the expansion discards leaves the type it derives to the use that makes it, and
    // the use reports it: two aliases whose defaults derive each other's types report both.
    (
      "type Keep<P, U = Ref<i32!>> = Choice<P>\ntype Query { ok: i32 }\n",
      &["Ref<i32!>"],
    ),
    (
      "type Keep<P, U = Ref<i32!>> = Choice<P>\ntype Query { ok(x: Keep<i32!>): i32 }\n",
      &["Keep<i32!>"],
    ),
    (
      "type A1<P, U = Ref<i32!>> = Choice<P>\n\
       type A2<P, U = Ref<bool!>> = Choice<P>\n\
       type Query { a(x: A1<bool!>): i32 b(x: A2<i32!>): i32 }\n",
      &["A1<bool!>", "A2<i32!>"],
    ),
    (
      "scalar Wrap<W>\n\
       scalar Far<A, B = Wrap<Choice<A>>>\n\
       type B1<P, U = Far<bool!>> = Choice<P>\n\
       type B2<P, U = Far<i32!>> = Choice<P>\n\
       type Query { a: Wrap<B1<i32!>> b: Wrap<B2<bool!>> }\n",
      &["B1<i32!>", "B2<bool!>"],
    ),
    // The use makes the type, whatever other occurrence has it, itself among them.
    (
      "scalar Wrap<W>\ntype Mk<T> = Choice<T>\ntype Query { f: Wrap<Mk<i32!>> }\n",
      &["Mk<i32!>"],
    ),
    (
      "type Mk<T> = Choice<T>\n\
       type Query { a(x: Choice<i32!>): i32 b(x: Mk<i32!>): i32 }\n",
      &["i32!", "Mk<i32!>"],
    ),
    // Refused as the definition writes it: reported there, and at no use.
    (
      "type Req<T> = Choice<T!>\n\
       type Req2<T> = Req<T>\n\
       type Query { a(x: Req<i32>): i32 b(x: Req2<bool>!): i32 }\n",
      &["T!"],
    ),
    // A bare parameter leads to what it is given, however many defaults lie on the way.
    (
      "type Mk<T> = Choice<T>\n\
       type A<T = Mk<i32!>> = T\n\
       type Query { a(x: A): i32 b(x: A!): i32 }\n",
      &["Mk<i32!>"],
    ),
    (
      "type Mk<T> = Choice<T>\n\
       type Id<T> = T\n\
       type A<T = Mk<i32!>> = Id<T>\n\
       type Query { a(x: A): i32 b(x: A!): i32 }\n",
      &["Mk<i32!>"],
    ),
    (
      "type Mk<T> = Choice<T>\n\
       type B<T0 = Mk<i32!>, T1 = T0, T2 = T1> = T2\n\
       type Query { a(x: B): i32 b(x: B<i32>): i32 }\n",
      &["Mk<i32!>"],
    ),
    (
      "type C<T0, T1 = Choice<T0>> = T1\n\
       type Query { a(x: C<i32!>): i32 b(x: C<i32, Choice<i32!>>): i32 }\n",
      &["C<i32!>", "i32!"],
    ),
    // A refused default the expansion keeps inside what the use makes is reported there too.
    (
      "input Pair<A, B> { a: A b: B }\n\
       type Kept<T, U = Choice<T!>> = Pair<T, U>\n\
       type Query { a(x: Kept<i32>): i32 b(x: Kept<i32>): i32 }\n",
      &["T!", "Kept<i32>", "Kept<i32>"],
    ),
  ];
  for &(program, at) in rows {
    let text = format!("{CHOICE}{program}");
    let expected: Vec<(&str, &str)> = at.iter().map(|&at: &&str| (ONE_OF, at)).collect();
    assert_eq!(
      reported(analyze_one(&text).diagnostics(), &text),
      expected,
      "{program}"
    );
  }
}

/// The other rules on what an instantiation gives a type parameter keep a definition's mistake too,
/// whether or not the alias it stands under is used, and report it once.
#[test]
fn each_rule_keeps_a_definitions_mistake_when_an_alias_is_used() {
  for (code, definitions, mistake) in [
    (
      FIELD_TYPE,
      "type Page<T> { items: T }\ninput In { x: i32 }\nscalar Ref<A, B = Page<A>>\n",
      "Ref<In>",
    ),
    (
      DEPRECATED_INPUT_FIELD,
      "input I<T> { a: T @deprecated }\nscalar Ref<A, B = I<A>>\n",
      "Ref<i32!>",
    ),
    (
      TYPEREF_MISUSE,
      "input Binding { type: TypeRef! }\n\
       type P<T> { f(a: T): i32 }\n\
       scalar Ref<A, B = P<A>>\n",
      "Ref<Binding>",
    ),
  ] {
    for query in ["ok: i32", "f: R", "f: R!", "f: R g: [R!]"] {
      let text = format!("{definitions}type R = {mistake}\ntype Query {{ {query} }}\n");
      assert_eq!(
        reported(analyze_one(&text).diagnostics(), &text),
        [(code, mistake)],
        "{text}"
      );
    }
    for wrapped in [format!("Id<{mistake}>"), format!("Id<Id<{mistake}>>!")] {
      let text = format!("{definitions}type Id<T> = T\ntype Query {{ f: {wrapped} }}\n");
      assert_eq!(
        reported(analyze_one(&text).diagnostics(), &text),
        [(code, mistake)],
        "{text}"
      );
    }
  }
}

/// Defaults that name one another lead back to where they started, and the analysis ends.
#[test]
fn a_cycle_of_defaults_an_aliased_parameter_leads_to_ends() {
  let analysis = analyze_one(
    "\
    type Loop<A = B, B = A> = A\n\
    type Query { a: Loop b: Loop<i32> }\n",
  );
  let codes = codes(&analysis);
  assert!(codes.contains(&GENERIC_DEFAULT), "{codes:?}");
}

/// `Bad`'s default fits a number type alone: `Bad<bool>` is refused.
const BAD: &str = "input Bad<T> { n: T = 1 }\n";

/// Coercion checks what a generic definition holds at each instantiation an occurrence of an alias
/// makes, as at one that is written, and reports each mistake once: where the type is written, or
/// at each occurrence that makes it.
#[test]
fn a_generic_definitions_values_are_checked_where_an_alias_makes_the_type() {
  let rows: &[(&str, &[&str])] = &[
    // An argument, or the definition, writes the type.
    (
      "type Id<T> = T\ntype Query { f(x: Id<Bad<bool>>): i32 }\n",
      &["Bad<bool>"],
    ),
    (
      "type Id<T> = T\ntype Query { f(x: Id<Id<Bad<bool>>>!): i32 }\n",
      &["Bad<bool>"],
    ),
    (
      "type List<T> = [T!]!\ntype Query { f(x: List<Bad<bool>>): i32 }\n",
      &["Bad<bool>"],
    ),
    (
      "type R = Bad<bool>\ntype Query { f(x: R): i32 g(x: R!): i32 }\n",
      &["Bad<bool>"],
    ),
    // However many of its own arguments the occurrence that writes it leaves to a default.
    (
      "input Cell<T> { c: T }\n\
       input Part<A, B = i32> { n: A = 1 }\n\
       type Out<X> = Cell<X>\n\
       type Query { f(x: Out<Part<bool>>): i32 }\n",
      &["Part<bool>"],
    ),
    (
      "input Pair<A, B> { a: A b: B }\n\
       input Part<A, B = i32> { n: A = 1 }\n\
       type With<T> = Pair<T, Part<bool>>\n\
       type Query { f(x: With<i32>): i32 g(x: With<i32>): i32 }\n",
      &["Part<bool>"],
    ),
    // Another occurrence of an alias makes it, or makes what derives it, and reports it alone.
    (
      "input Cell<T> { c: T }\n\
       input Wrap<T> { w: T }\n\
       type Out<X> = Cell<X>\n\
       type Mk<T> = Wrap<Bad<T>>\n\
       type Query { f(x: Out<Mk<bool>>): i32 }\n",
      &["Mk<bool>"],
    ),
    (
      "input Cell<T> { c: T }\n\
       input Wrap<T> { w: T }\n\
       input Hold<T> { b: Bad<T> }\n\
       type Out<X> = Cell<X>\n\
       type Mk<T> = Wrap<Hold<T>>\n\
       type Query { f(x: Out<Mk<bool>>): i32 }\n",
      &["Mk<bool>"],
    ),
    // The occurrence makes it, or makes what derives it.
    (
      "input Pair<A, B> { a: A b: B }\n\
       type Two<A, B> = Pair<A, Bad<B>>\n\
       type Query { f(x: Two<i32, bool>): i32 g(x: Two<i32, bool>): i32 }\n",
      &["Two<i32, bool>", "Two<i32, bool>"],
    ),
    (
      "input Hold<T> { b: Bad<T> }\n\
       type H<T> = Hold<T>\n\
       type Query { f(x: H<bool>): i32 }\n",
      &["H<bool>"],
    ),
    // `Gap<T, bool>` leaves `C` to its default, and nothing judges what fills it where the
    // occurrence is open: `Mid<T>` answers for it, whether or not another field has that type.
    (
      "input Cell<T> { c: T }\n\
       input Gap<A, B, C = Bad<B>> { a: A b: B c: C }\n\
       type Mid<T> = Cell<Gap<T, bool>>\n\
       input Unused<T> { p: Mid<T> }\n\
       type Query { ok: i32 }\n",
      &["Mid<T>"],
    ),
    (
      "input Cell<T> { c: T }\n\
       input Gap<A, B, C = Bad<B>> { a: A b: B c: C }\n\
       type Mid<T> = Cell<Gap<T, bool>>\n\
       input Unused<T> { p: Mid<T> q: Gap<T, bool> }\n\
       type Query { ok: i32 }\n",
      &["Mid<T>"],
    ),
    // The same a level deeper, where the other field writes every argument of its own type.
    (
      "input Cell<T> { c: T }\n\
       input Pair<A, B> { a: A b: B }\n\
       input Gap<A, B, C = Bad<B>> { a: A b: B c: C }\n\
       type Mid<T> = Pair<T, Cell<Gap<T, bool>>>\n\
       input Unused<T> { p: Mid<T> q: Cell<Gap<T, bool>> }\n\
       type Query { ok: i32 }\n",
      &["Mid<T>"],
    ),
    // And where the definition that fills it grows, which nothing judges where it is derived.
    (
      "input Cell<T> { c: T }\n\
       input Nest<T> { v: Bad<T> d: Nest<[T]> }\n\
       input Gap<A, B, C = Nest<B>> { a: A b: B c: C }\n\
       type Mid<T> = Cell<Gap<T, bool>>\n\
       type Query { f(x: Mid<i32>): i32 }\n",
      &["Mid<i32>"],
    ),
    (
      "input Cell<T> { c: T }\n\
       input Nest<T> { v: Bad<T> d: Nest<[T]> }\n\
       input Gap<A, B, C = Nest<B>> { a: A b: B c: C }\n\
       type Mid<T> = Cell<Gap<T, bool>>\n\
       type Query { f(x: Mid<i32>): i32 g(y: Gap<i32, bool>): i32 }\n",
      &["Mid<i32>"],
    ),
    (
      "input Cell<T> { c: T }\n\
       input Nest<T> { v: Bad<T> d: Nest<[T]> }\n\
       input Gap<A, B, C = Nest<B>> { a: A b: B c: C }\n\
       type Mid<T> = Cell<Gap<T, bool>>\n\
       type G = Gap<i32, bool>\n\
       type Query { f(x: Mid<i32>): i32 g(y: G): i32 }\n",
      &["Mid<i32>"],
    ),
    (
      "input Cell<T> { c: T }\n\
       input Pair<A, B> { a: A b: B }\n\
       input Nest<T> { v: Bad<T> d: Nest<[T]> }\n\
       input Gap<A, B, C = Nest<B>> { a: A b: B c: C }\n\
       type Mid<T> = Pair<T, Cell<Gap<T, bool>>>\n\
       type Query { f(x: Mid<i32>): i32 g(y: Cell<Gap<i32, bool>>): i32 }\n",
      &["Mid<i32>"],
    ),
  ];
  for &(program, at) in rows {
    let text = format!("{BAD}{program}");
    let expected: Vec<(&str, &str)> = at.iter().map(|&at: &&str| (INVALID_DEFAULT, at)).collect();
    assert_eq!(
      reported(analyze_one(&text).diagnostics(), &text),
      expected,
      "{program}"
    );
  }
}

/// `D<i32>` implements one interface type twice, and `E<i32!>` makes an argument its interface does
/// not declare required: `L<i32>` and `R<i32!>` derive the two.
const IMPLEMENTS: &str = "interface I<T> { f: i32 }\n\
                          interface J { g: i32 }\n\
                          type D<T> implements I<T> & I<i32> { f: i32 }\n\
                          type E<T> implements J { g(arg: T): i32 }\n\
                          type L<T> { d: D<T> }\n\
                          type R<T> { e: E<T> }\n\
                          type Pair<A, B> { a: A b: B }\n";

/// The implementation check says of an alias occurrence what it says of the type written out, each
/// mistake once, each of its checks answered on its own: what one finds hides nothing from another.
#[test]
fn implementations_are_checked_where_an_alias_makes_the_type() {
  let both: &[&str] = &[DUPLICATE_INTERFACE, UNEXPECTED_ARGUMENT];
  let member: &[&str] = &[DUPLICATE_MEMBER];
  for (types, alias, used, written, at, refused) in [
    // Each check's failure is derived from an instantiation of its own.
    (
      "",
      "type Both<X, Y> = Pair<L<X>, R<Y>>",
      "Both<i32, i32!>",
      "Pair<L<i32>, R<i32!>>",
      "Both<i32, i32!>",
      both,
    ),
    // `Own<i32>` fails the first check itself, and derives a failure of it that is not reported.
    (
      "type Own<T> implements I<T> & I<i32> { f: i32 d: D<T> }\n",
      "type Both<X, Y> = Pair<Own<X>, R<Y>>",
      "Both<i32, i32!>",
      "Pair<Own<i32>, R<i32!>>",
      "Both<i32, i32!>",
      both,
    ),
    // An argument that fails is reported where it is written, by each check, and not again.
    (
      "type C<T> implements I<T> & I<i32!> { f(arg: T): i32 }\n",
      "type Id<T> = T",
      "Id<C<i32!>>",
      "C<i32!>",
      "C<i32!>",
      both,
    ),
    (
      "type User { id: ID }\nunion Either<A, B> = A | B\n",
      "type Swap<A, B> = Pair<B, A>",
      "Swap<Either<User, User>, User>",
      "Pair<User, Either<User, User>>",
      "Either<User, User>",
      member,
    ),
    (
      "type User { id: ID }\nunion Either<A, B = A> = A | B\n",
      "type Swap<A, B> = Pair<B, A>",
      "Swap<Either<User>, User>",
      "Pair<User, Either<User>>",
      "Either<User>",
      member,
    ),
  ] {
    let text = format!("{IMPLEMENTS}{types}{alias}\ntype Query {{ p: {used} }}\n");
    let expected: Vec<(&str, &str)> = refused.iter().map(|&code: &&str| (code, at)).collect();
    assert_eq!(
      reported(analyze_one(&text).diagnostics(), &text),
      expected,
      "{alias}"
    );
    let direct = format!("{IMPLEMENTS}{types}type Query {{ p: {written} }}\n");
    let mut direct = codes(&analyze_one(&direct));
    direct.sort_unstable();
    assert_eq!(direct, refused, "{alias}");
  }
}

/// An alias occurrence is read as its expansion where a definition's growth is told: an argument
/// the expansion discards grows nothing, so the instantiations of its definition are still judged
/// where they are derived, and one it keeps grows as it does written out.
#[test]
fn a_definition_grows_by_what_an_expansion_keeps_of_an_argument() {
  let program = |alias: &str, field: &str| -> String {
    format!(
      "{BAD}{alias}\n\
       input Nest<T> {{ v: Bad<T> w: {field} }}\n\
       input Outer<U> {{ n: Nest<U> }}\n\
       type Query {{ f(x: Outer<bool>): i32 }}\n"
    )
  };
  let grows = |analysis: &Analysis| -> bool {
    let nest = analysis
      .model()
      .lookup(Namespace::Type, "^::app::Nest")
      .expect("Nest");
    analysis.model().def(nest).grows()
  };
  // The control writes in the field what the expansion is.
  for field in ["Erase<Nest<[T]>>", "i32"] {
    let text = program("type Erase<X> = i32", field);
    let analysis = analyze_one(&text);
    assert_eq!(
      reported(analysis.diagnostics(), &text),
      [(INVALID_DEFAULT, "Outer<bool>")],
      "{field}"
    );
    assert!(!grows(&analysis), "{field}");
    let unbounded = visit(
      &analysis,
      Packages::Supplied,
      &mut UnboundedInstantiation::new(),
    );
    assert!(unbounded.is_empty(), "{unbounded:#?}");
  }

  let text = program("type Id<X> = X", "Id<Nest<[T]>>");
  let analysis = analyze_one(&text);
  assert!(grows(&analysis));
  let unbounded = visit(
    &analysis,
    Packages::Supplied,
    &mut UnboundedInstantiation::new(),
  );
  assert_eq!(reported(&unbounded, &text), [(UNBOUNDED, "Nest<[T]>")]);
}

/// An executable directive's own type parameter receives a value at run time where an argument's
/// type holds it, an alias's being its expansion: then alone can it be any definition only
/// compile-time metadata would reach, and such a definition is judged.
#[test]
fn a_directives_parameter_an_expansion_discards_receives_no_value() {
  for (alias, arguments, judged) in [
    ("type Ignore<T> = i32", "v: Ignore<T>", None),
    ("type Same<T> = T", "v: Same<T>", Some("[i32]")),
    ("type Ignore<T> = i32", "v: Ignore<T>, w: T", Some("[i32]")),
  ] {
    let text = format!(
      "{alias}\n\
       directive @run<T>({arguments}) on FIELD\n\
       input Note {{ items: [i32] }}\n\
       directive @meta(n: Note) on OBJECT\n\
       type Query {{ ok: i32 }}\n"
    );
    let analysis = analyze_tier(Tier::Core, &text);
    let expected: Vec<(&str, &str)> = judged.into_iter().map(|at: &str| (TIER_CODE, at)).collect();
    assert_eq!(
      reported(analysis.diagnostics(), &text),
      expected,
      "{arguments}"
    );
  }
}
