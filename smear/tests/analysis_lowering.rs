//! What a GraphQLx schema is in GraphQL: which types its roots reach, what each is called and in
//! which order they stand, what is refused, and that neither files, dependencies nor fields in
//! another order change an answer.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, ClosedArg, ClosedType, DefId, Diagnostic, DiagnosticKind, Diagnostics, Layout,
    Limits, Lowered, LoweredType, Lowering, Member, MemberId, Model, Namespace, Options, Package,
    Side, SourceFile, Stands, Tier, TyId, TyKind, analyze,
  },
  diagnostic::Diagnose,
};

const UNBOUNDED: &str = DiagnosticKind::UnboundedInstantiation.code().as_str();
const COLLISION: &str = DiagnosticKind::LoweredNameCollision.code().as_str();
const INVALID_NAME: &str = DiagnosticKind::InvalidGraphqlName.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();
const GENERIC_ARITY: &str = DiagnosticKind::GenericArity.code().as_str();

const USER: &str = "type User { id: ID! }";
const PAGE: &str = "type Page<T> { items: [T!]! }";
const NODE: &str = "interface Node { id: ID! }";
const POINTS: &str = "mod geo { type Point { x: Int } } type Point { y: Int }";
/// A definition that grows through a directive alone, which no road of a lowering is.
const GROWS: &str = "directive @tag<T> on OBJECT type Box<T> @tag<Box<[T]>> { v: T }";

/// An analysis of the root package of `files`, by path, and of `dependencies`, each a name and the
/// text of its one file, whatever it refuses.
fn analyze_all(files: &[(&str, &str)], dependencies: &[(&str, &str)]) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files(
      files
        .iter()
        .map(|&(path, text): &(&str, &str)| SourceFile::new(path, text)),
    )
    .with_dependencies(
      dependencies
        .iter()
        .map(|&(name, _): &(&str, &str)| String::from(name)),
    );
  let dependencies: Vec<Package<&str>> = dependencies
    .iter()
    .map(|&(name, text): &(&str, &str)| {
      Package::new(name, Layout::Flat, Tier::Std)
        .with_files([SourceFile::new("schema.graphqlx", text)])
    })
    .collect();
  analyze(&root, &dependencies, &Limits::new(), &Options::new())
}

/// An analysis of `text`, the root package's one file, which is ok.
fn analyzed(text: &str) -> Analysis {
  let analysis = analyze_all(&[("schema.graphqlx", text)], &[]);
  assert!(analysis.is_ok(), "{text}: {:?}", analysis.diagnostics());
  analysis
}

/// The types of `lowered`, by name and in order.
fn names(lowered: &Lowered<'_>) -> Vec<String> {
  lowered
    .types()
    .map(|ty: LoweredType<'_>| String::from(ty.name()))
    .collect()
}

/// `analysis` in GraphQL, without the members of `left_out`: `Query.s` for a field, and
/// `Query.f(s)` for an argument.
fn lower<'a>(analysis: &'a Analysis, left_out: &[&str]) -> Result<Lowered<'a>, Diagnostics> {
  let model = analysis.model();
  Lowering::new()
    .without(|member: Member<'_>| {
      let owner = model.def(member.owner()).name();
      let path = match member.parent() {
        Some(field) => format!("{owner}.{}({})", model.member(field).name(), member.name()),
        None => format!("{owner}.{}", member.name()),
      };
      left_out.contains(&path.as_str())
    })
    .lower(analysis)
}

/// Asserts that `text` without `left_out` has the types `expected`, separated by spaces, in order,
/// and that each is found by its name.
fn has_without(text: &str, left_out: &[&str], expected: &str) {
  let analysis = analyzed(text);
  let lowered = lower(&analysis, left_out).unwrap_or_else(|refused: Diagnostics| {
    panic!("{text}: {refused:?}");
  });
  assert_eq!(names(&lowered).join(" "), expected, "{text}");
  assert!(lowered.warnings().is_empty());
  for ty in lowered.types() {
    let found = lowered.named(ty.name()).expect("a type has its name");
    assert_eq!(found.location(), ty.location(), "{text}: {}", ty.name());
  }
}

/// Asserts that `text` has the types `expected`, separated by spaces, in order.
fn has(text: &str, expected: &str) {
  has_without(text, &[], expected);
}

/// A report: its code, the text it stands at, and the texts its labels stand at.
#[derive(Debug, PartialEq)]
struct Said<'t> {
  code: &'static str,
  at: &'t str,
  labels: Vec<&'t str>,
}

/// What `at` covers of `text`, the one file.
fn covered(text: &str, at: smear::diagnostic::Location) -> &str {
  let span = at.span().expect("a report stands at a span");
  &text[span.start()..span.end()]
}

/// What the lowering of `text` without `left_out` refuses.
fn refused<'t>(text: &'t str, left_out: &[&str]) -> Vec<Said<'t>> {
  let analysis = analyzed(text);
  let refused = lower(&analysis, left_out).expect_err(text);
  assert!(refused.has_errors(), "{text}");
  said(text, &refused)
}

/// `reports` over `text`.
fn said<'t>(text: &'t str, reports: &Diagnostics) -> Vec<Said<'t>> {
  reports
    .iter()
    .map(|report: &Diagnostic| Said {
      code: report.code().as_str(),
      at: covered(text, report.primary()),
      labels: (0..report.labels())
        .filter_map(|index: usize| report.label(index))
        .map(|label: smear::diagnostic::Label<'_>| covered(text, label.location()))
        .collect(),
    })
    .collect()
}

/// One report with no label.
fn one<'t>(code: &'static str, at: &'t str) -> Vec<Said<'t>> {
  vec![Said {
    code,
    at,
    labels: Vec::new(),
  }]
}

/// The definition `name` of the root package.
fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("`{name}` is not declared"))
}

/// The type of the field `field` of the definition `name` of the root package.
fn field_ty(model: &Model, name: &str, field: &str) -> TyId {
  let of = model.def(def(model, name));
  let member = of
    .fields()
    .into_iter()
    .find(|id: &MemberId| model.member(*id).name() == field)
    .unwrap_or_else(|| panic!("`{name}` has no field `{field}`"));
  let written = model.member(member).ty().expect("a field has a type");
  model.type_expr(written).ty()
}

/// The members of the union `name` of `lowered`, by name.
fn members(lowered: &Lowered<'_>, name: &str) -> Vec<String> {
  lowered
    .named(name)
    .unwrap_or_else(|| panic!("no type is called `{name}`"))
    .union_members()
    .map(|member: LoweredType<'_>| String::from(member.name()))
    .collect()
}

#[test]
fn what_a_root_reaches_is_the_schema() {
  has(
    "type Query { a: A } type A { b: [B!] } type B { q: Query } type C { x: Int }",
    "Query A B",
  );
  has(
    "type Query { f(i: I): E } input I { j: J } input J { n: Int } enum E { X }",
    "Query I J E",
  );
  has(
    "type Query { a: A } type A { x: Int } type M { b: B } type B { x: Int }\n\
     schema { query: Query mutation: M }",
    "Query A M B",
  );
  has(
    "type Root<T> { v: T } schema { query: Root<Int> }",
    "RootInt",
  );
  // An application is no road.
  has(
    "input Meta { x: Int } directive @d(m: Meta) on OBJECT type Query @d(m: { x: 1 }) { x: Int }",
    "Query",
  );
}

/// The `!` of an argument makes two types of one definition only where a position reads the
/// parameter without its own.
#[test]
fn an_argument_s_null_is_told_where_it_matters() {
  has(
    &format!("{PAGE} {USER} type Query {{ a: Page<User> b: Page<User!> }}"),
    "PageUser User Query",
  );
  // Whichever is reached first, they stand by their names.
  for query in ["a: Box<User> b: Box<User!>", "b: Box<User!> a: Box<User>"] {
    has(
      &format!("type Box<T> {{ v: T }} {USER} type Query {{ {query} }}"),
      "BoxUser BoxUserNonNull User Query",
    );
  }
  has(
    &format!(
      "type Outer<T> {{ p: Page<T> }} {PAGE} {USER} type Query {{ a: Outer<User> b: Outer<User!> }}"
    ),
    "OuterUser PageUser User Query",
  );
  // An argument alone is no road, so there is no `User`.
  has(
    &format!(
      "type Loop<T> {{ next: Loop<T> n: Int }} {USER} type Query {{ a: Loop<User> b: Loop<User!> }}"
    ),
    "LoopUser LoopUserNonNull Query",
  );
  // A member that is left out goes on telling them apart.
  has_without(
    &format!(
      "type Page<T> {{ items: [T!]! raw: T }} {USER} type Query {{ a: Page<User> b: Page<User!> }}"
    ),
    &["Page.raw"],
    "PageUser PageUserNonNull User Query",
  );
}

#[test]
fn what_is_left_out_is_no_road() {
  has_without(
    "type Query { a: Int s: Secret } type Secret { x: Int }",
    &["Query.s"],
    "Query",
  );
  has_without(
    "type Query { a: Int f(s: SecretIn): Int } input SecretIn { x: Int }",
    &["Query.f(s)"],
    "Query",
  );
  // Nor are the arguments of a field that is.
  has_without(
    "type Query { a: Int f(s: SecretIn): Int } input SecretIn { x: Int }",
    &["Query.f"],
    "Query",
  );
}

/// An interface that a position names brings the objects that declare it and have no type
/// parameter. One that is only declared brings none.
#[test]
fn an_interface_brings_its_objects_where_a_value_is_one() {
  let a = "type A implements Node { id: ID! }";
  let b = "type B implements Node { id: ID! }";
  // `Box<Secret>` is written, and no road reaches it.
  has(
    &format!(
      "{NODE} {a} type Box<T> implements Node {{ id: ID! v: T }} type Secret {{ x: Int }}\n\
       type Keep {{ b: Box<Secret> }} type Query {{ n: Node }}"
    ),
    "Node A Query",
  );
  has(
    &format!("{NODE} {a} {b} type Query {{ a: A }}"),
    "Node A Query",
  );
  has(
    &format!("{NODE} {a} {b} type Query {{ a: A n: Node }}"),
    "Node A B Query",
  );
  // `Node` is entered by the entry of `A`, and named by `C` when that was followed.
  has(
    &format!("{NODE} {a} {b} type C {{ n: Node }} type Query {{ a: A c: C }}"),
    "Node A B C Query",
  );
  // `Edge<User>` and `Edge<User!>` are one interface, and `Edge<Int>` is another.
  has(
    &format!(
      "interface Edge<T> {{ node: T! }} {USER} type E1 implements Edge<User> {{ node: User! }}\n\
       type E2 implements Edge<Int> {{ node: Int! }} type Query {{ e: Edge<User!> }}"
    ),
    "EdgeUser User E1 Query",
  );
  has(
    "interface Mark @marker type A implements Mark { x: Int } type Query { a: A }",
    "A Query",
  );
}

#[test]
fn a_cycle_of_generic_definitions_ends() {
  has(
    "type A<T> { b: B<T> } type B<T> { c: C<T> } type C<T> { a: A<T> v: T } type Query { a: A<Int> }",
    "AInt BInt CInt Query",
  );
  has(
    "type P<X, Y> { s: P<Y, X> x: X y: Y } type Query { p: P<Int, String> }",
    "PIntString PStringInt Query",
  );
}

#[test]
fn a_scalar_is_graphql_s_or_made_up() {
  has(
    &format!("scalar Ref<T> {USER} type Query {{ r: Ref<User> }}"),
    "RefUser Query",
  );
  has(
    "type Query { a: u64 b: u32 c: bytes d: char e: u16 f: NonZero<i64> g: f32 }",
    "Query Bytes I64 U32 U64",
  );
}

/// A map is a list of its entries, one type for every map of one key and one value; and an entry
/// that an input holds is another. A set is a list.
#[test]
fn a_map_is_known_by_its_entry() {
  has(
    "type Query { m: HashMap<string, u16!> n: BTreeMap<string, u16!> s: HashSet<string> }",
    "Query StringU16NonNullEntry",
  );
  has(
    "type Query { f(m: HashMap<string, i32>): HashMap<string, i32> }",
    "Query StringIntEntry StringIntEntryInput",
  );
}

#[test]
fn an_added_type_is_a_root() {
  let text = format!(
    "{USER} type Box<T> {{ v: T }} type Extra = Box<User> {NODE}\n\
     type A implements Node {{ id: ID! }} input In {{ x: Int }} union Find = In | Int\n\
     union Id = Int | string type Hold {{ n: Node i: Id f(x: Find): Int }} type Query {{ x: Int }}"
  );
  has(&text, "Query");
  let analysis = analyzed(&text);
  let model = analysis.model();
  let with = |ty: TyId| -> String {
    let lowered = Lowering::new().with_type(ty).lower(&analysis);
    names(&lowered.expect("nothing is refused")).join(" ")
  };
  let extra = model.def(def(model, "Extra")).aliased().expect("an alias");
  assert_eq!(with(model.type_expr(extra).ty()), "User BoxUser Query");
  // An interface comes with its objects, and what both sides can hold is a result.
  assert_eq!(with(field_ty(model, "Hold", "n")), "Node A Query");
  assert_eq!(
    with(field_ty(model, "Hold", "i")),
    "Id IdInt IdString Query"
  );
  // What only an input can hold is one.
  let hold = model.def(def(model, "Hold"));
  let find = hold
    .fields()
    .into_iter()
    .flat_map(|field: MemberId| model.member(field).arguments())
    .find_map(|argument: MemberId| model.member(argument).ty())
    .expect("`f` has an argument");
  assert_eq!(with(model.type_expr(find).ty()), "In Find Query");
}

#[test]
#[should_panic(expected = "names no type parameter")]
fn an_open_type_is_no_root() {
  let analysis = analyzed("type Box<T> { v: T } type Query { x: Int }");
  let open = field_ty(analysis.model(), "Box", "v");
  let _ = Lowering::new().with_type(open).lower(&analysis);
}

#[test]
fn a_dependency_gives_what_is_used_of_it() {
  let analysis = analyze_all(
    &[("schema.graphqlx", "type Query { u: ^::lib::User }")],
    &[("lib", "type User { id: ID! } type Other { x: Int }")],
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let lowered = Lowering::new()
    .lower(&analysis)
    .expect("nothing is refused");
  // The root package is numbered before what it depends on.
  assert_eq!(names(&lowered), ["Query", "User"]);
}

/// A result's union holds objects: a member that is none has one around it, named after the union
/// that writes it.
#[test]
fn a_union_of_a_result() {
  let product = "type Product { id: ID! }";
  let text =
    format!("{product} union Found = Product | i32 | [Product!] type Query {{ f: Found }}");
  has(&text, "Product Found FoundInt FoundProductList Query");
  let analysis = analyzed(&text);
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  assert_eq!(
    members(&lowered, "Found"),
    ["Product", "FoundInt", "FoundProductList"]
  );
  has(
    "type P { x: Int } union Inner = i32 | string union Outer = Inner | P type Query { o: Outer }",
    "P InnerInt InnerString Outer Query",
  );
  has(
    "type P { x: Int } union Either<A, B> = A | B type Query { e: Either<P, i32> }",
    "P EitherPInt EitherPIntInt Query",
  );
  has(
    &format!(
      "{product} {PAGE} union Either<A, B> = Page<A> | B type Query {{ e: Either<Product, u8> }}"
    ),
    "Product PageProduct EitherProductU8 EitherProductU8U8 Query",
  );
  has(
    "union Json = [Json] | i32 type Query { j: Json }",
    "Json JsonJsonList JsonInt Query",
  );
  // A list of objects is a result's alone, though no member is an object.
  has(
    "type P { x: Int } union U = [P] | i32 type Query { u: U }",
    "P U UPList UInt Query",
  );
}

/// The input form of a union has its own name, unless no result can hold the union.
#[test]
fn a_union_of_an_input() {
  let id = "union Id = i32 | string";
  has(
    &format!("{id} type Query {{ f(id: Id): Id }}"),
    "Id IdInt IdString IdInput Query",
  );
  has(
    &format!("{id} type Query {{ f(id: Id): Int }}"),
    "IdInput Query",
  );
  has(
    "input ByName { n: String } union Find = Int | ByName type Query { f(x: Find): Int }",
    "ByName Find Query",
  );
}

/// An interface among a union's members stands for each object of the schema that declares it:
/// those it brings, and the instantiations of a generic one that another road reaches.
#[test]
fn an_interface_in_a_union_is_its_objects() {
  let a = "type A implements Node { id: ID! }";
  let b = "type B implements Node { id: ID! }";
  let boxed = "type Box<T> implements Node { id: ID! v: T }";
  let user = "type User implements Node { id: ID! }";
  for (text, types, union) in [
    (
      format!("{NODE} {a} {b} union U = B | Node type Query {{ u: U }}"),
      "Node A B U Query",
      &["B", "A"][..],
    ),
    (
      format!("{NODE} {user} {boxed} union U = Node type Query {{ u: U b: Box<User> }}"),
      "Node User BoxUser U Query",
      &["User", "BoxUser"],
    ),
    // No object without a type parameter declares it.
    (
      format!("{NODE} {USER} {boxed} union U = Node type Query {{ u: U b: Box<User> }}"),
      "Node User BoxUser U Query",
      &["BoxUser"],
    ),
    // They stand by their names, whichever is reached first.
    (
      format!("{NODE} {boxed} union U = Node type Query {{ s: Box<string> i: Box<Int> u: U }}"),
      "Node BoxInt BoxString U Query",
      &["BoxInt", "BoxString"],
    ),
  ] {
    has(&text, types);
    let analysis = analyzed(&text);
    let lowered = lower(&analysis, &[]).expect("nothing is refused");
    assert_eq!(members(&lowered, "U"), union, "{text}");
  }
}

/// Two members that differ by a `!` that GraphQL does not tell apart are one in a result. An input
/// could not say which of them it is.
#[test]
fn two_members_that_are_one_type() {
  let text = format!(
    "{PAGE} {USER} union U = [Page<User>] | [Page<User!>] | Page<User> | Page<User!>\n\
     type Query {{ u: U }}"
  );
  has(&text, "PageUser User U UPageUserList Query");
  let analysis = analyzed(&text);
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  assert_eq!(members(&lowered, "U"), ["UPageUserList", "PageUser"]);

  let text = "input Page<T> { items: [T!]! } input In { x: Int }\n\
              union U = [Page<In>] | [Page<In!>] type Query { f(u: U): Int }";
  assert_eq!(
    refused(text, &[]),
    [Said {
      code: COLLISION,
      at: "[Page<In!>]",
      labels: vec!["[Page<In>]"],
    }]
  );
}

/// What each type stands for, its members, and what GraphQL calls a type that the program writes.
#[test]
fn a_type_leads_back_to_its_definition() {
  let text = format!(
    "{PAGE} {USER} enum E {{ X Y }} union Id = i32 | Key type Key = u64\n\
     type Query {{ a: Page<User!> n: i32 t: [Int] z: NonZero<u32> e: E c: char s: HashSet<Int>\n\
       m: HashMap<string, u16!> f(id: Id, k: HashMap<string, u16!>): Id }}\n\
     type Unused {{ x: Page<Int> }}"
  );
  let analysis = analyzed(&text);
  let model = analysis.model();
  let lowered = lower(&analysis, &["Query.t"]).expect("nothing is refused");
  assert_eq!(
    names(&lowered).join(" "),
    "PageUser User E Id IdInt IdKey IdInput Query StringU16NonNullEntry StringU16NonNullEntryInput \
     U32 U64"
  );
  let shown = |name: &str| -> String {
    match lowered.named(name).expect(name).stands_for() {
      Stands::Type(ty) => format!("type {ty}"),
      Stands::Input(ty) => format!("input {ty}"),
      Stands::Wrapper(wrapper) => format!("{} of {}", wrapper.value(), wrapper.union()),
      Stands::Entry(entry) => format!(
        "{:?} {} {} {}",
        entry.side(),
        entry.key(),
        entry.value().ty(),
        entry.value().non_null()
      ),
      Stands::Scalar(def) => format!("scalar {}", model.def(def).name()),
      _ => String::from("unknown"),
    }
  };
  assert_eq!(shown("PageUser"), "type Page<User>");
  assert_eq!(shown("Id"), "type Id");
  assert_eq!(shown("IdInput"), "input Id");
  assert_eq!(shown("IdKey"), "u64 of Id");
  assert_eq!(shown("StringU16NonNullEntry"), "Output string u16 true");
  assert_eq!(shown("StringU16NonNullEntryInput"), "Input string u16 true");
  assert_eq!(shown("U64"), "scalar u64");

  let member = |ty: &str, name: &str| -> Option<MemberId> { lowered.named(ty)?.member(name) };
  let items = member("PageUser", "items").expect("`Page` has it");
  assert_eq!(model.member(items).owner(), def(model, "Page"));
  assert!(member("E", "Y").is_some());
  assert!(member("Query", "a").is_some());
  for (ty, name) in [
    ("Query", "t"),
    ("Query", "none"),
    ("IdInt", "value"),
    ("StringU16NonNullEntry", "key"),
    ("IdInput", "int"),
  ] {
    assert!(member(ty, name).is_none(), "{ty}.{name}");
  }

  let called = |field: &str, side: Side| -> Option<&str> {
    let ty = lowered.closed(field_ty(model, "Query", field))?;
    lowered.name_of(ty, side)
  };
  assert_eq!(called("a", Side::Output), Some("PageUser"));
  assert_eq!(called("a", Side::Input), None);
  assert_eq!(called("n", Side::Output), Some("Int"));
  assert_eq!(called("c", Side::Output), Some("String"));
  assert_eq!(called("z", Side::Output), Some("U32"));
  assert_eq!(called("s", Side::Output), None);
  assert_eq!(called("f", Side::Output), Some("Id"));
  assert_eq!(called("f", Side::Input), Some("IdInput"));
  assert_eq!(called("m", Side::Output), Some("StringU16NonNullEntry"));
  assert_eq!(called("m", Side::Input), Some("StringU16NonNullEntryInput"));
  // Not met: `Unused` is no part of the schema, and `t` was left out.
  assert!(lowered.closed(field_ty(model, "Unused", "x")).is_none());
  assert!(lowered.closed(field_ty(model, "Query", "t")).is_none());
}

/// A type that the walk made of others is found by the number that the program gives it.
#[test]
fn a_written_type_is_found_though_another_road_made_it() {
  let text = format!(
    "{PAGE} type Outer<T> {{ p: Page<[T]> }} type Query {{ o: Outer<Int> }}\n\
     type Unused {{ x: Page<[Int]!>! }}"
  );
  let analysis = analyzed(&text);
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  let ty = lowered
    .closed(field_ty(analysis.model(), "Unused", "x"))
    .expect("`Outer<Int>` holds it");
  assert_eq!(ty.to_string(), "Page<[i32]>");
  assert_eq!(lowered.name_of(ty, Side::Output), Some("PageIntList"));
  // Of another lowering, it is no type of this one.
  let other = lower(&analysis, &[]).expect("nothing is refused");
  assert_eq!(other.name_of(ty, Side::Output), None);
}

/// Of a definition that grows, only what the program writes is lowered: the analysis judges no
/// other.
#[test]
fn an_unwritten_instantiation_of_what_grows_is_refused() {
  let nest = "type Nest<T> { v: T deeper: Nest<[T]> } type Query { n: Nest<Int> }";
  assert_eq!(refused(nest, &[]), one(UNBOUNDED, "Nest<[T]>"));
  has_without(nest, &["Nest.deeper"], "NestInt Query");

  let outer = "type Outer<T> { b: Box<T> }";
  let text = format!("{GROWS} {outer} type Query {{ o: Outer<Int> }}");
  let analysis = analyzed(&text);
  assert!(analysis.model().def(def(analysis.model(), "Box")).grows());
  assert_eq!(refused(&text, &[]), one(UNBOUNDED, "Box<T>"));
  // Written anywhere, it is judged, whatever the order.
  for query in ["o: Outer<Int> c: Box<Int>", "c: Box<Int> o: Outer<Int>"] {
    has(
      &format!("{GROWS} {outer} type Query {{ {query} }}"),
      "BoxInt OuterInt Query",
    );
  }
  // What is written is compared as GraphQL sees it.
  let plain = GROWS.replace("v: T", "v: T!");
  has(
    &format!("{plain} {outer} type Query {{ o: Outer<Int!> c: Box<Int> }}"),
    "BoxInt OuterInt Query",
  );
  // An alias that is an instantiation writes it where it is used. What one only holds is written
  // nowhere.
  has(
    &format!("{GROWS} type Shelf<T> = Box<T> type Query {{ s: Shelf<Int> }}"),
    "BoxInt Query",
  );
  let shelf = "type Shelf<T> = [Box<T>]";
  let text = format!("{GROWS} {shelf} type Query {{ s: Shelf<Int> }}");
  assert_eq!(refused(&text, &[]), one(UNBOUNDED, "Shelf<Int>"));
  has(
    &format!("{GROWS} {shelf} type BoxAlias = Box<Int> type Query {{ s: Shelf<Int> }}"),
    "BoxInt Query",
  );
}

/// A union that is only a member of another gives the schema its wrappers, so it is judged too.
#[test]
fn a_union_within_a_union_is_judged() {
  let text = "union A<T> = B<T> | Int union B<U> = Hold<U> | String type Hold<V> { a: A<[V]> }\n\
              type Query { a: A<Int> }";
  assert_eq!(refused(text, &[]), one(UNBOUNDED, "B<T>"));
}

/// A growth that no root reaches concerns nobody.
#[test]
fn an_unreached_growth_is_no_error() {
  let lib = format!(
    "{GROWS} type Outer<T> {{ b: Box<T> }} type Keep {{ o: Outer<Int> }} type Used {{ x: Int }}"
  );
  let analysis = analyze_all(
    &[("schema.graphqlx", "type Query { u: ^::lib::Used }")],
    &[("lib", &lib)],
  );
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
  let lowered = Lowering::new()
    .lower(&analysis)
    .expect("nothing is refused");
  assert_eq!(names(&lowered), ["Query", "Used"]);
}

#[test]
fn a_presumed_root_with_a_type_parameter_is_refused() {
  assert_eq!(
    refused("type Query<T> { v: T }", &[]),
    one(GENERIC_ARITY, "Query")
  );
  has(
    "type Query<T> { v: T } schema { query: Query<Int> }",
    "QueryInt",
  );
}

/// One name for two types is an error at the later, and only when both are reached.
#[test]
fn one_name_for_two_types_is_refused() {
  let text = format!("{POINTS} type Query {{ a: Point b: ~::geo::Point }}");
  let analysis = analyzed(&text);
  let reports = lower(&analysis, &[]).expect_err("two types are `Point`");
  assert_eq!(
    said(&text, &reports),
    [Said {
      code: COLLISION,
      at: "Point",
      labels: vec!["Point"],
    }]
  );
  let report = reports.iter().next().expect("one report");
  assert_eq!(
    report.to_string(),
    "`geo::Point` and `Point` are both `Point` in GraphQL"
  );
  let first = |at: usize| text.match_indices("Point").nth(at).expect("written").0;
  let start = |at: smear::diagnostic::Location| at.span().expect("a span").start();
  assert_eq!(start(report.primary()), first(0));
  assert_eq!(
    report
      .label(0)
      .map(|label: smear::diagnostic::Label<'_>| start(label.location())),
    Some(first(1))
  );
  has(
    &format!("{POINTS} type Query {{ a: Point }}"),
    "Point Query",
  );

  for (text, at, label) in [
    (
      "type PageInt { x: Int } type Page<T> { v: T } type Query { a: PageInt b: Page<Int> }",
      "Page<Int>",
      "PageInt",
    ),
    (
      "scalar Bytes type Query { a: Bytes b: bytes }",
      "bytes",
      "Bytes",
    ),
    (
      "type FoundInt { x: Int } union Found = FoundInt | i32 type Query { f: Found }",
      "i32",
      "FoundInt",
    ),
  ] {
    assert_eq!(
      refused(text, &[]),
      [Said {
        code: COLLISION,
        at,
        labels: vec![label],
      }],
      "{text}"
    );
  }
  // GraphQL's own scalars are there whether or not a field has one.
  assert_eq!(
    refused("mod geo { scalar Int } type Query { a: ~::geo::Int }", &[]),
    one(COLLISION, "Int")
  );
}

/// A name that is made is bounded: that of a pair in itself doubles at each step.
#[test]
fn a_name_that_is_too_long_is_refused() {
  let mut text = String::from("type P<X, Y> { x: X y: Y }\n");
  for at in 0..9 {
    text.push_str(&format!("type A{at}<T> {{ n: A{}<P<T, T>> }}\n", at + 1));
  }
  text.push_str("type A9<T> { v: T }\ntype Query { a: A0<Int> }\n");
  let found = refused(&text, &[]);
  // The argument of `A6` is a pair six deep, whose own name has 255 octets, the most there are.
  // `A9` has a field of its argument, a pair nine deep, which holds one eight deep in turn.
  let at: Vec<&str> = found.iter().map(|said: &Said<'_>| said.at).collect();
  assert_eq!(
    at,
    [
      "X",
      "A6<P<T, T>>",
      "A7<P<T, T>>",
      "A8<P<T, T>>",
      "A9<P<T, T>>",
      "T"
    ]
  );
  assert!(
    found
      .iter()
      .all(|said: &Said<'_>| said.code == INVALID_NAME)
  );
}

/// A member whose name gives none cannot have an object around it.
#[test]
fn a_member_with_no_key_is_refused() {
  let text = "enum _1 { X } union U = _1 | i32 type Query { u: U }";
  assert_eq!(refused(text, &[]), one(INVALID_NAME, "_1"));
}

#[test]
fn an_analysis_that_is_not_ok_is_not_lowered() {
  let analysis = analyze_all(&[("schema.graphqlx", "type Query { a: Nowhere }")], &[]);
  assert!(!analysis.is_ok());
  let refused = Lowering::new().lower(&analysis).expect_err("it is not ok");
  assert!(refused.is_empty());
  assert!(!refused.has_errors());
}

/// Below what a lowering needs it says so once, and never answers a part of the schema.
#[test]
fn the_budget_answers_all_or_says_so() {
  for text in [
    "type A<T> { b: B<T> } type B<T> { c: C<T> } type C<T> { a: A<T> v: T } type Query { a: A<Int> }",
    "interface N { id: ID } type A implements N { id: ID } type G<T> implements N { id: ID v: T }\n\
     union U = N | Int type Query { u: U g: G<Int> }",
  ] {
    let analysis = analyzed(text);
    let all = names(&lower(&analysis, &[]).expect("nothing is refused"));
    let mut max = 0;
    loop {
      match Lowering::new().with_max_rows(max).lower(&analysis) {
        Ok(lowered) => {
          assert_eq!(names(&lowered), all, "within {max}: {text}");
          break;
        }
        Err(refused) => {
          assert_eq!(refused.len(), 1, "within {max}: {text}");
          assert_eq!(said(text, &refused)[0].code, RESOURCE_LIMIT);
        }
      }
      max += 1;
      assert!(max < 500, "{text}");
    }
    assert!(max > 10, "{max} rows are too few to be all: {text}");
  }
}

#[test]
fn neither_files_nor_dependencies_order_the_types() {
  let files = [
    (
      "a.graphqlx",
      "interface Node { id: ID! } type A implements Node { id: ID! }",
    ),
    (
      "b.graphqlx",
      "type Box<T> implements Node { id: ID! v: T } type Secret { x: Int }",
    ),
    (
      "c.graphqlx",
      "type Keep { b: Box<Secret> } type Query { n: Node l: ^::lib::L k: ^::kit::K b: Box<Int> }",
    ),
  ];
  let lib = ("lib", "type L { x: u64 }");
  let kit = ("kit", "type K { x: bytes }");
  let mut answers: Vec<Vec<String>> = Vec::new();
  for order in [
    [0, 1, 2],
    [0, 2, 1],
    [1, 0, 2],
    [1, 2, 0],
    [2, 0, 1],
    [2, 1, 0],
  ] {
    for dependencies in [[lib, kit], [kit, lib]] {
      let files = order.map(|at: usize| files[at]);
      let analysis = analyze_all(&files, &dependencies);
      assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
      let lowered = Lowering::new()
        .lower(&analysis)
        .expect("nothing is refused");
      answers.push(names(&lowered));
    }
  }
  assert_eq!(
    answers[0],
    ["Node", "A", "BoxInt", "Query", "K", "L", "Bytes", "U64"]
  );
  assert!(
    answers
      .iter()
      .all(|answer: &Vec<String>| *answer == answers[0])
  );
}

/// The corpora, each file with a root that holds every type it can.
#[cfg(feature = "std")]
mod corpus {
  use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
  };

  use smear::analysis::graphqlx::{Def, DefKind, Origin, TypeExprId, TypeExprKind};

  use super::*;

  /// Files that are ok, and that a lowering refuses, each with the codes of its reports.
  const REFUSED: &[(&str, &[&str])] = &[];

  /// Files of which the sweep must lower at least so many: the three that are named in it.
  const LOWERED: usize = 3;

  /// Every file of the GraphQLx corpus and of the GraphQL schema fixtures, by path.
  fn files() -> Vec<PathBuf> {
    let tests = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests");
    let mut paths: Vec<PathBuf> = Vec::new();
    for directory in [
      tests.join("corpusx"),
      tests.join("fixtures").join("schemas"),
    ] {
      for entry in std::fs::read_dir(&directory).expect("a corpus") {
        let path = entry.expect("an entry of a corpus").path();
        if path.is_file() {
          paths.push(path);
        }
      }
    }
    paths.sort();
    paths
  }

  /// An analysis of `text`, and of `roots` as a second file when there is one.
  fn analyze_with(text: &[u8], roots: Option<&str>) -> Analysis {
    let mut files = vec![SourceFile::new("schema.graphqlx", text)];
    files.extend(roots.map(|roots: &str| SourceFile::new("zz_roots.graphqlx", roots.as_bytes())));
    let root: Package<&[u8]> = Package::new("app", Layout::Flat, Tier::Std).with_files(files);
    analyze(&root, &[], &Limits::new(), &Options::new())
  }

  /// A file that gives the schema of `model`, which has none, a root that holds each of its types
  /// with no type parameter.
  fn roots(model: &Model) -> String {
    let mut fields = String::from("ok: Int\n");
    for id in model.defs() {
      let def: Def<'_> = model.def(id);
      if def.origin() != Origin::User
        || def.type_params().next().is_some()
        || def.is_marker()
        || def.name().starts_with("__")
      {
        continue;
      }
      let path = model.canonical_name(id).to_string();
      let path = path.replacen("^::app::", "~::", 1);
      let at = id.get();
      match def.kind() {
        DefKind::Object | DefKind::Interface | DefKind::Union | DefKind::Enum | DefKind::Scalar => {
          fields.push_str(&format!("f{at}: {path}\n"));
        }
        DefKind::InputObject => fields.push_str(&format!("f{at}(x: {path}): Int\n")),
        _ => {}
      }
    }
    format!("schema {{ query: ZzQuery }}\ntype ZzQuery {{\n{fields}}}\n")
  }

  /// The instantiations of `def` that the program writes, those that `lowered` has.
  fn written<'l>(analysis: &Analysis, lowered: &'l Lowered<'_>, def: DefId) -> Vec<ClosedType<'l>> {
    analysis
      .model()
      .instantiations(def)
      .iter()
      .filter_map(|&ty: &TyId| lowered.closed(ty))
      .collect()
  }

  #[test]
  fn each_ok_file_is_lowered_or_listed() {
    let mut lowered_files: Vec<String> = Vec::new();
    let mut reportsfiles: Vec<(String, Vec<&'static str>)> = Vec::new();
    for path in files() {
      println!("{}", path.display());
      let text = std::fs::read(&path).expect("a corpus file");
      let name = path
        .file_name()
        .map(|name: &std::ffi::OsStr| name.to_string_lossy().into_owned())
        .expect("a file has a name");
      let mut analysis = analyze_with(&text, None);
      if !analysis.is_ok() {
        let roots = roots(analysis.model());
        analysis = analyze_with(&text, Some(&roots));
      }
      if !analysis.is_ok() {
        continue;
      }
      let lowered = match Lowering::new().lower(&analysis) {
        Ok(lowered) => lowered,
        Err(refused) => {
          let codes: BTreeSet<&'static str> = refused
            .iter()
            .map(|report: &Diagnostic| report.code().as_str())
            .collect();
          reportsfiles.push((name, codes.into_iter().collect()));
          continue;
        }
      };
      let model = analysis.model();
      let mut names: BTreeSet<&str> = BTreeSet::new();
      for ty in lowered.types() {
        assert!(names.insert(ty.name()), "{name}: two are `{}`", ty.name());
        let of = match ty.stands_for() {
          Stands::Type(of) | Stands::Input(of) => of,
          Stands::Wrapper(wrapper) => wrapper.union(),
          _ => continue,
        };
        // Nothing is lowered that the analysis did not judge.
        if let Some(def) = of.def()
          && model.def(def).grows()
        {
          assert!(
            written(&analysis, &lowered, def).contains(&of),
            "{name}: {of} is written nowhere"
          );
        }
      }
      lowered_files.push(name);
    }
    println!("{} files are lowered", lowered_files.len());
    let listed: Vec<(String, Vec<&'static str>)> = REFUSED
      .iter()
      .map(|&(name, codes): &(&str, &[&'static str])| (String::from(name), codes.to_vec()))
      .collect();
    assert_eq!(reportsfiles, listed);
    for name in [
      "countries.graphql",
      "introspection_agreement.graphql",
      "introspection_defaults.graphql",
    ] {
      assert!(
        lowered_files.iter().any(|file: &String| file == name),
        "`{name}` is not lowered: {} files are",
        lowered_files.len()
      );
    }
    assert!(lowered_files.len() >= LOWERED, "{}", lowered_files.len());
  }

  /// The members of a union that GraphQL has are what the lowering says it holds.
  #[test]
  fn a_union_of_objects_keeps_its_members() {
    let mut unions: usize = 0;
    for path in files() {
      let text = std::fs::read(&path).expect("a corpus file");
      let analysis = analyze_with(&text, None);
      if !analysis.is_ok() {
        continue;
      }
      let model = analysis.model();
      let Ok(lowered) = Lowering::new().lower(&analysis) else {
        continue;
      };
      for ty in lowered.types() {
        let Stands::Type(of) = ty.stands_for() else {
          continue;
        };
        let Some(union) = of.def().filter(|def: &DefId| {
          let def = model.def(*def);
          def.kind() == DefKind::Union && def.type_params().next().is_none()
        }) else {
          continue;
        };
        let objects: Option<Vec<&str>> = model
          .def(union)
          .union_members()
          .iter()
          .map(
            |&member: &TypeExprId| match model.type_expr(member).kind() {
              TypeExprKind::Named(named) => {
                let def = model.def(named.def());
                (def.kind() == DefKind::Object && named.args().is_empty()).then(|| def.name())
              }
              _ => None,
            },
          )
          .collect();
        let Some(objects) = objects else {
          continue;
        };
        let found: Vec<&str> = ty
          .union_members()
          .map(|member: LoweredType<'_>| member.name())
          .collect();
        assert_eq!(found, objects, "{}: {}", path.display(), ty.name());
        unions += 1;
      }
    }
    println!("{unions} unions are compared");
  }
}

/// A closed type is a definition and its arguments, which are closed types again.
#[test]
fn a_closed_type_is_read_from_the_outside_in() {
  let text = format!(
    "type Pair<A, B> {{ a: A b: B }} {USER} type Query {{ p: Pair<[User!], HashMap<string, User>> }}"
  );
  let analysis = analyzed(&text);
  let model = analysis.model();
  let lowered = lower(&analysis, &[]).expect("nothing is refused");
  let id = field_ty(model, "Query", "p");
  assert!(matches!(model.ty(id).kind(), TyKind::Named(_)));
  let pair = lowered.closed(id).expect("`Query` holds it");
  assert_eq!(pair.def(), Some(def(model, "Pair")));
  assert_eq!(pair.to_string(), "Pair<[User!], HashMap<string, User>>");
  let parts: Vec<ClosedType<'_>> = pair.args().map(|arg: ClosedArg<'_>| arg.ty()).collect();
  assert_eq!(parts.len(), 2);
  assert_eq!(parts[0].def(), None);
  let element = parts[0].args().next().expect("a list has an element");
  assert!(element.non_null());
  assert_eq!(element.ty().def(), Some(def(model, "User")));
  assert_eq!(
    parts[1].args().nth(1).map(|user: ClosedArg<'_>| user.ty()),
    Some(element.ty())
  );
  assert!(names(&lowered).contains(&String::from("PairUserNonNullListHashMapStringUser")));
}
