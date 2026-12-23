//! Unions: members of any type; the three ways to write one wrong, a non-null member, a union that
//! contains itself, and one of input and output types; what a union flattens to, and what it holds
//! twice; where it stands; what is a subtype of it; and its values: which member one is of, what more
//! than one takes, what a constant's value, a default and a copy make of it, and its own default.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use std::fmt::Write as _;

use smear::{
  analysis::graphqlx::{
    Analysis, DefId, Diagnostic, DiagnosticKind, Layout, Limits, MemberId, Model, NamePart,
    Namespace, Options, Package, PackageId, SourceFile, SourceId, Tier, TyId, TyKind, TypeExprKind,
    ValueId, ValueKind, analyze, graphql_scalar, instance_name, list_name, test_support,
    union_member_key,
  },
  diagnostic::{Diagnose, Location},
  lexer::tokora::SimpleSpan,
};

const NO_QUERY_ROOT: &str = "smear::schema::missing-query-root-operation-type";
const DUPLICATE_UNION_MEMBER: &str = "smear::schema::duplicate-union-member";
const ARGUMENT_NOT_INPUT: &str = "smear::schema::argument-type-not-input-type";
const INPUT_FIELD_NOT_INPUT: &str = "smear::schema::input-field-type-not-input-type";
const FIELD_NOT_OUTPUT: &str = "smear::schema::field-type-not-output-type";
const INVALID_IFACE_FIELD_TYPE: &str = "smear::schema::invalid-interface-field-type";
const UNDEFINED_UNION_MEMBER: &str = "smear::schema::undefined-union-member";
const DEFAULT: &str = "smear::schema::invalid-default-value";
const DIRECTIVE_ARGUMENT: &str = "smear::schema::invalid-directive-argument-value";

const UNION_MEMBER_NON_NULL: &str = DiagnosticKind::UnionMemberNonNull.code().as_str();
const UNION_CYCLE: &str = DiagnosticKind::UnionCycle.code().as_str();
const MIXED_UNION: &str = DiagnosticKind::MixedUnion.code().as_str();
const TYPEREF_MISUSE: &str = DiagnosticKind::TypeRefMisuse.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();
const AMBIGUOUS: &str = DiagnosticKind::AmbiguousUnionValue.code().as_str();
const AMBIGUOUS_GLOB: &str = DiagnosticKind::AmbiguousGlob.code().as_str();
const COLLECTION: &str = DiagnosticKind::CollectionLiteral.code().as_str();
const COLLISION: &str = DiagnosticKind::ConstantEnumCollision.code().as_str();
const CONSTANT_CYCLE: &str = DiagnosticKind::ConstantCycle.code().as_str();
const CONSTANT_VALUE: &str = DiagnosticKind::InvalidConstantValue.code().as_str();
const INVALID_OPERAND: &str = DiagnosticKind::InvalidOperand.code().as_str();
const MISSING_DEFAULT: &str = DiagnosticKind::MissingDefault.code().as_str();
const PARAMETER_TYPED_DEFAULT: &str = DiagnosticKind::ParameterTypedDefault.code().as_str();

/// What the programs below share: an object, an input object and a map.
const TYPES: &str = "type Query { ok: Int }\ntype Obj { x: Int }\ninput In { n: Int }\n\
                     scalar M<K, V> @map\n";

/// An analysis of `text` as the one file of the root package, held to be whole, or to say a limit,
/// at each bound on the steps and the values it takes.
fn analyze_text(text: &str) -> Analysis {
  let free = analyze_free(text);
  if text.len() <= 2048 && !cfg!(miri) {
    whole_or_limited(text, &free);
  }
  free
}

/// An analysis of `text` as the one file of the root package.
fn analyze_free(text: &str) -> Analysis {
  analyze_with_opts(text, &Limits::new(), &Options::new())
}

/// A bound `text` is analyzed within: how it is set, and what an analysis spends of it.
type Bound = (fn(Limits, u32) -> Limits, fn(test_support::Spent) -> u32);

/// The bounds on what completing values takes.
const BOUNDS: [Bound; 2] = [
  (
    |limits: Limits, most: u32| limits.with_max_value_steps(most),
    |spent: test_support::Spent| spent.value_steps,
  ),
  (
    |limits: Limits, most: u32| limits.with_max_values(most),
    |spent: test_support::Spent| spent.values,
  ),
];

/// Holds `text`, whose analysis under the default limits is `free`, to give the same reports and
/// the same model at each bound below what it spent, or to say `resource-limit`: a stop is never
/// read as an answer.
fn whole_or_limited(text: &str, free: &Analysis) {
  let spent = test_support::spent(free);
  for (set, spent_of) in BOUNDS {
    let most = spent_of(spent);
    let mut bounds: Vec<u32> = (0..=most.min(96)).collect();
    bounds.extend([most / 2, most.saturating_sub(1), most]);
    for bound in bounds {
      let run = analyze_with_opts(text, &set(Limits::new(), bound), &Options::new());
      if codes(&run).contains(&RESOURCE_LIMIT) {
        continue;
      }
      assert_eq!(codes(&run), codes(free), "at {bound} of {spent:?}: {text}");
      assert_eq!(run.model(), free.model(), "at {bound} of {spent:?}: {text}");
    }
  }
}

/// An analysis of `text` within `limits`, under `options`.
fn analyze_with_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], limits, options);
  assert!(
    !analysis
      .diagnostics()
      .iter()
      .any(|d: &Diagnostic| d.code() == DiagnosticKind::UnknownItem.code()),
    "every form of the language has its meaning: {text}"
  );
  analysis
}

/// The root package's one file.
fn schema_file(analysis: &Analysis) -> SourceId {
  let sources = analysis.sources();
  analysis
    .model()
    .package(PackageId::new(3))
    .sources()
    .into_iter()
    .find(|id: &SourceId| sources.source(*id).path() == "schema.graphqlx")
    .expect("schema.graphqlx")
}

/// Each diagnostic but that a program has no query root.
fn reported(analysis: &Analysis) -> Vec<&Diagnostic> {
  analysis
    .diagnostics()
    .iter()
    .filter(|d: &&Diagnostic| d.code().as_str() != NO_QUERY_ROOT)
    .collect()
}

/// The code of each.
fn codes(analysis: &Analysis) -> Vec<&'static str> {
  reported(analysis)
    .into_iter()
    .map(|d: &Diagnostic| d.code().as_str())
    .collect()
}

/// Where `literal`, written right after the first `before`, is in `text`, the file `source`.
fn after(source: SourceId, text: &str, before: &str, literal: &str) -> Location {
  let written = format!("{before}{literal}");
  let start = text
    .find(written.as_str())
    .unwrap_or_else(|| panic!("`{written}` not found in:\n{text}"))
    + before.len();
  Location::new(source.get(), SimpleSpan::new(start, start + literal.len()))
}

/// The one diagnostic of the analysis of `text`, of the code `code`, with its file.
fn only(text: &str, code: &str) -> (Diagnostic, SourceId) {
  let analysis = analyze_text(text);
  assert_eq!(
    codes(&analysis),
    [code],
    "{text}\n{:#?}",
    analysis.diagnostics()
  );
  let report = reported(&analysis)[0].clone();
  (report, schema_file(&analysis))
}

/// Whether nothing is reported of `text`.
fn clean(text: &str) {
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{text}\n{:#?}", analysis.diagnostics());
}

/// Where each label of `report` points, in order.
fn labels(report: &Diagnostic) -> Vec<Location> {
  (0..report.labels())
    .filter_map(|at: usize| report.label(at))
    .map(|label| label.location())
    .collect()
}

/// A member is a type of any kind: a scalar, an enum, a list, a collection, an alias, another
/// union; and a union holds itself through a list and a collection.
#[test]
fn a_member_is_a_type_of_any_kind() {
  let src = r#"
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>
    enum Color { RED GREEN }
    type AliasStr = string
    union Inner = i32 | Color
    union Outer = Inner | AliasStr

    type Query {
      j: Json
      o: Outer
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

/// A member written with `!`, one that names an alias of a non-null type, and each instantiation
/// that makes one non-null, written or passed on by another definition, are refused.
#[test]
fn a_non_null_member_is_refused_however_it_is_made() {
  let src = r#"
    type Req = i32!
    union Direct = i32! | string
    union ViaAlias = Req | string
    union Either<A, B> = A | B
    type Wrap<T> { x: Either<T, string> }

    type Query {
      d: Direct
      a: ViaAlias
      g: Either<i32!, string>
      w: Wrap<i32!>
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
      UNION_MEMBER_NON_NULL,
    ]
  );

  // Nothing is said beside a member that names nothing.
  let beside = "union U = Missing!\ntype Query { u: U }\n";
  let analysis = analyze_text(beside);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

/// A union that contains itself, directly or through one or two others, is refused once.
#[test]
fn a_cycle_of_unions_is_refused_once() {
  let src = r#"
    union SelfCyc = SelfCyc | i32
    union M1 = M2 | string
    union M2 = M1
    union C1 = C2
    union C2 = C3
    union C3 = C1 | bool
    type Query { s: SelfCyc  m: M1  c: C1 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [UNION_CYCLE, UNION_CYCLE, UNION_CYCLE]);

  // A member that names nothing is no cycle.
  let no_cyc = "union U = Missing | i32\ntype Query { u: U }\n";
  let analysis = analyze_text(no_cyc);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

/// A union of an object or an interface and an input object is refused, whether it writes the two
/// or is flattened from unions that do; and it stands in no position.
#[test]
fn a_union_of_input_and_output_types_is_refused() {
  let src = r#"
    type User { id: id! }
    interface Node { id: id! }
    input InA { x: i32 }
    union OutU = User
    union InU = InA

    union MixObj = User | InA
    union MixIface = Node | InA
    union MixNested = OutU | InU

    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [MIXED_UNION, MIXED_UNION, MIXED_UNION]);
  for diag in reported(&analysis) {
    assert!(diag.labels() >= 1, "expected secondary label: {diag}");
  }

  // Using a mixed union in output or input positions is refused there too.
  let used = r#"
    type User { id: id! }
    input InA { x: i32 }
    union MixObj = User | InA
    type Query { a: MixObj  f(b: MixObj): i32 }
  "#;
  let analysis = analyze_text(used);
  assert_eq!(
    codes(&analysis),
    [MIXED_UNION, FIELD_NOT_OUTPUT, ARGUMENT_NOT_INPUT]
  );

  // Nothing is said beside a member that names nothing.
  let beside = "type User { id: id! }\nunion U = User | Missing\ntype Query { u: U }\n";
  let analysis = analyze_text(beside);
  assert_eq!(codes(&analysis), [UNDEFINED_UNION_MEMBER]);
}

/// One type twice among the flattened members is refused at the definition, and at the
/// instantiation that makes it so; an object given to a union in an argument is refused at the
/// object.
#[test]
fn flattened_members_are_distinct_at_the_definition_and_at_each_use() {
  let src = r#"
    type User { id: id! }
    type Post { title: string! }
    union Inner = User | Post
    union Outer = Inner | User
    union Either<A, B> = A | B

    type Api {
      either_arg(x: Either<User, Int>): Int
    }

    type Query {
      dup_flat: Outer
      either_ok: Either<User, Int>
      either_dup: Either<User, User>
    }
  "#;
  let analysis = analyze_text(src);
  let diags = reported(&analysis);
  assert_eq!(
    codes(&analysis),
    [
      DUPLICATE_UNION_MEMBER,
      ARGUMENT_NOT_INPUT,
      DUPLICATE_UNION_MEMBER,
    ],
    "got: {diags:#?}"
  );
  let schema = schema_file(&analysis);
  assert_eq!(
    diags[1].primary(),
    after(schema, src, "either_arg(x: Either<", "User"),
  );
}

/// A union stands where each of its members does: one of types that are both everywhere, one with
/// an input object among its members in no field, and one with an object in no input position.
/// `TypeRef` is no member, and no argument reaches one through a member.
#[test]
fn a_union_stands_where_each_member_does() {
  let src = r#"
    type User { id: id! }
    input InA { x: i32 }
    input Binding { t: TypeRef! }
    union OutU = User | string
    union InU = InA | string
    union Pure = i32 | string
    union HasRef = Binding | i32
    union DirectRef = TypeRef | i32

    directive @tag(v: Pure) on FIELD_DEFINITION
    const C: Pure = 42

    input Filter {
      ok_in: InU
      ok_pure: Pure
      bad_out: OutU
    }

    type Query {
      ok_out: OutU @tag(v: "hi")
      ok_pure: Pure
      bad_in: InU
      ok_arg(a: InU, b: Pure): Int
      bad_arg(a: OutU): Int
      bad_ref_arg(a: HasRef): Int
    }
  "#;
  let analysis = analyze_text(src);
  let mut got = codes(&analysis);
  got.sort_unstable();
  let mut expected = [
    TYPEREF_MISUSE,
    TYPEREF_MISUSE,
    INPUT_FIELD_NOT_INPUT,
    FIELD_NOT_OUTPUT,
    ARGUMENT_NOT_INPUT,
  ];
  expected.sort_unstable();
  assert_eq!(got, expected);
  let schema = schema_file(&analysis);
  assert!(
    reported(&analysis)
      .iter()
      .any(|d: &&Diagnostic| d.code().as_str() == FIELD_NOT_OUTPUT
        && d.primary() == after(schema, src, "bad_in: ", "InU")),
    "got: {got:?}"
  );
}

/// A type is a subtype of a union when it is one of a member: of an interface it implements, and,
/// for a list, of a list.
#[test]
fn a_type_is_a_subtype_of_a_union_through_a_member() {
  let src = r#"
    interface I { id: id! }
    interface SubI implements I { id: id!  tag: string! }
    type Impl implements I { id: id! }
    type SubImpl implements SubI & I { id: id!  tag: string! }
    type X { n: i32 }
    union U = I | X
    union ListU = [I] | X

    interface Contract {
      single: U
      single_req: U!
      list: [U]
      list_req: [U!]!
      from_sub_iface: U
      list_member: ListU
    }

    type Good implements Contract {
      single: Impl
      single_req: Impl!
      list: [Impl]
      list_req: [Impl!]!
      from_sub_iface: SubI
      list_member: [SubImpl]
    }

    type Query { g: Good }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

/// A union is a subtype of another when each of its members is, through nested unions and type
/// arguments; and a type parameter is through its bounds.
#[test]
fn a_union_is_a_subtype_of_one_that_admits_each_of_its_members() {
  let src = r#"
    interface I { id: id! }
    type Impl implements I { id: id! }
    type A { a: i32 }
    type B { b: string }
    type C { c: bool }
    enum Color { RED GREEN }

    union Inner = I | A
    union Sup = Inner | B | C
    union Sub = Impl | B
    union ScalarU = i32 | Color | string
    union Either<L, R> = L | R
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>

    interface Base {
      u_opt: Sup
      u_req: Sup!
      u_list: [Sup]
      s_int: ScalarU
      s_enum: ScalarU
      e_cov: Either<I, A>
      e_swap: Either<string, i32>
      j_list: Json
      j_nested: Json
      j_map: Json
    }

    type Derived implements Base {
      u_opt: Sub
      u_req: Sub!
      u_list: [Sub!]
      s_int: i32!
      s_enum: Color
      e_cov: Either<Impl, A>
      e_swap: Either<i32, string>
      j_list: [string]
      j_nested: [[string]]
      j_map: HashMap<string, [string]>
    }

    # Type parameter bounded by interface member `I` satisfies `U = I | A`
    interface HasU { item: Inner }
    type GenericBox<T> implements HasU where T: I { item: T }

    type Query { d: Derived  b: GenericBox<Impl> }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());
}

/// A nullable union is no subtype of a non-null one, nor one with a member the other does not
/// admit, nor a union of an interface; and a union that contains itself is flattened on neither
/// side.
#[test]
fn what_no_member_admits_is_no_subtype_of_a_union() {
  let src = r#"
    interface Node { id: id! }
    type User implements Node { id: id! }
    type Post implements Node { id: id! }
    type Other { x: i32 }

    union Subject = User | Post
    union Small = User | Post
    union Extra = User | Other
    union Json = string | f64 | bool | [Json] | HashMap<string, Json>

    interface Contract {
      req_u: Small!
      sub_u: Small
      iface: Node
      json: Json
    }

    type Bad implements Contract {
      # Nullable union cannot implement non-null union
      req_u: Small
      # Extra holds Other, which is not a subtype of Small
      sub_u: Extra
      # A union is no subtype of an interface, though each of its members implements it
      iface: Subject
      # `[i32]` is not a subtype of `Json`
      json: [i32]
    }

    type Query { b: Bad }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
      INVALID_IFACE_FIELD_TYPE,
    ]
  );

  // A union that contains itself admits nothing on the other side, and the question ends.
  let cyc = r#"
    type A { x: i32 }
    union Cyc = Cyc | A
    union Target = A
    interface H { f: Target }
    type T implements H { f: Cyc }
    type Query { t: T }
  "#;
  let analysis = analyze_text(cyc);
  let got = codes(&analysis);
  assert!(got.contains(&UNION_CYCLE), "got: {got:?}");
  assert!(got.contains(&INVALID_IFACE_FIELD_TYPE), "got: {got:?}");
}

/// What flattening a union and seeking a subtype among its members cost is bounded, and past the
/// bound nothing but the limit is reported.
#[test]
fn flattening_and_subtyping_are_paid_from_the_implementation_budget() {
  let mut src = String::from("type Leaf { x: i32 }\n");
  src.push_str("union U0 = Leaf\n");
  for i in 1..=30 {
    src.push_str(&format!("union U{i} = U{}\n", i - 1));
  }
  src.push_str("interface H { f: U30 }\ntype T implements H { f: Leaf }\ntype Query { t: T }\n");

  let limits = Limits::new().with_max_implementation_steps(10);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(
    !got.is_empty() && got.iter().all(|&c| c == RESOURCE_LIMIT),
    "got: {got:?}"
  );
}

/// A union contains itself through a type parameter that stands as another's member, and through
/// none that a list holds; and a union met twice is flattened once.
#[test]
fn a_cycle_is_relayed_by_a_type_parameter_that_is_a_member() {
  // Through another union's type parameter.
  let relayed_self = r#"
    union Relay<T> = T
    union Loop = Relay<Loop> = 1
    type Query { l: Loop }
  "#;
  let analysis = analyze_text(relayed_self);
  assert_eq!(codes(&analysis), [UNION_CYCLE]);

  // Through a type parameter and another union.
  let relayed_mutual = r#"
    union Relay<T> = T
    union A = Relay<B>
    union B = A
    type Query { a: A }
  "#;
  let analysis = analyze_text(relayed_mutual);
  assert_eq!(codes(&analysis), [UNION_CYCLE]);

  // A union that holds its parameter in a list relays no membership.
  let boxed_ok = r#"
    union Boxed<T> = [T]
    union Json = Boxed<Json> | i32
    type Query { j: Json = [] }
  "#;
  let analysis = analyze_text(boxed_ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  // Two members that are one union are one duplicate, and what they share is flattened once,
  // however many levels double it.
  let mut dag = String::from("union U0 = i32\n");
  for i in 1..=20 {
    dag.push_str(&format!("union U{i} = U{} | U{}\n", i - 1, i - 1));
  }
  dag.push_str("type Query { u: U20 = 1 }\n");
  let analysis = analyze_text(&dag);
  let got = codes(&analysis);
  assert_eq!(got, [DUPLICATE_UNION_MEMBER; 20]);
}

/// A closed member of a generic union takes its side at each union that has the generic one for a
/// member, whatever the arguments.
#[test]
fn a_generic_unions_closed_members_take_their_side() {
  let src = r#"
    type Out { x: i32 }
    input In { x: i32 }
    union Inner<T> = Out | T
    union Bad<T> = Inner<T> | In
    union Good<T> = Inner<T> | i32
    type Query { ok: i32 }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [MIXED_UNION]);
}

/// A member that names a type parameter, under a list or given to a union, takes no side.
#[test]
fn an_open_member_that_is_no_union_takes_no_side() {
  for ok_src in [
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Choice<T> = Box<T> | In
      type Query { ok: i32 }
    "#,
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Choice<T> = [Box<T>] | In
      type Query { ok: i32 }
    "#,
    r#"
      type Box<T> { v: T }
      input In { n: i32 }
      union Inner<X> = X | i32
      union Choice<T> = Inner<Box<T>> | In
      type Query { ok: i32 }
    "#,
  ] {
    let analysis = analyze_text(ok_src);
    assert!(analysis.is_ok(), "{ok_src}: {:?}", analysis.diagnostics());
  }

  // A closed type among the flattened members does, and so does one given to a parameter that is a
  // member.
  for bad_src in [
    r#"
      type Out { x: i32 }
      input In { n: i32 }
      union Inner<T> = Out | T
      union Bad<T> = Inner<T> | In
      type Query { ok: i32 }
    "#,
    r#"
      type Out { x: i32 }
      input In { n: i32 }
      union Relay<A, B> = A | B
      union Bad<T> = Relay<Out, T> | In
      type Query { ok: i32 }
    "#,
  ] {
    let analysis = analyze_text(bad_src);
    assert_eq!(codes(&analysis), [MIXED_UNION], "{bad_src}");
  }
}

/// A union of input types is a type of an argument and of an input field, and so it is what an
/// instantiation gives a type parameter that is one.
#[test]
fn a_union_of_input_types_stands_in_an_input_position() {
  let src = "input F { a: Int }\nunion In = F | i32\nunion S = i32 | string\n\
             input H { s: S }\ninput B<T> { x: T }\n\
             type Query { f(x: In, y: S, z: B<S>): Int }\n";
  clean(src);
}

/// What a member is, is asked apart from where a union stands: a union of input types is an input
/// type to the union that has it for a member.
#[test]
fn a_nested_all_input_union_mixes_nothing() {
  clean(
    "input F { a: Int }\nunion In = F | i32\nunion More = In | string\ntype Query { ok: Int }\n",
  );
}

/// What the definition repeats is the definition's mistake alone, and an instantiation answers for
/// what its arguments repeat.
#[test]
fn a_member_repeated_in_the_definition_is_reported_there_alone() {
  let src = "type User { id: Int }\nunion Inner = User\nunion O<T> = Inner | User | T\n\
             type Query { a: O<i32>  b: O<User> }\n";
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [DUPLICATE_UNION_MEMBER, DUPLICATE_UNION_MEMBER]
  );
  let schema = schema_file(&analysis);
  let written = after(schema, src, "= Inner | ", "User");
  let used = after(schema, src, "b: ", "O<User>");
  let found = reported(&analysis);
  assert_eq!([found[0].primary(), found[1].primary()], [written, used]);
  assert_eq!(
    labels(found[1]),
    [
      after(schema, src, "O<T> = ", "Inner"),
      after(schema, src, "Inner | User | ", "T"),
    ]
  );
}

/// A union given as an argument is flattened where it is given.
#[test]
fn a_union_given_as_an_argument_is_flattened_at_the_use() {
  let src = "type User { id: Int }\ntype Post { id: Int }\nunion Both = User | Post\n\
             union E<A, B> = A | B\ntype Query { a: E<Both, i32>  b: E<Both, Post> }\n";
  let (report, schema) = only(src, DUPLICATE_UNION_MEMBER);
  assert_eq!(report.primary(), after(schema, src, "b: ", "E<Both, Post>"));
}

/// A member that names a type parameter takes no side, whatever closed type it holds: what it is
/// turns on what the parameter is given.
#[test]
fn a_member_that_names_a_parameter_takes_no_side() {
  clean(&format!(
    "{TYPES}union U<T> = M<T, Obj> | In\nunion Outer<T> = U<T> | i32\n"
  ));
}

/// A closed type relayed through two unions is a flattened member all the same, and takes its side.
#[test]
fn a_member_relayed_twice_takes_its_side() {
  let src =
    format!("{TYPES}union W<A, B> = A | B\nunion V<X> = X\nunion Bad<T> = V<W<T, Obj>> | In\n");
  let (report, schema) = only(&src, MIXED_UNION);
  assert_eq!(report.primary(), after(schema, &src, "Obj>> | ", "In"));
  assert_eq!(
    labels(&report),
    [after(schema, &src, "Bad<T> = ", "V<W<T, Obj>>")]
  );
}

/// A union whose one member is a map says what the map written in its place says: what a union
/// holds in a map is no member of it.
#[test]
fn a_union_that_only_wraps_changes_no_verdict() {
  clean(&format!(
    "{TYPES}union Wrap<A, B> = M<A, B>\nunion Bad<T> = Wrap<T, Obj> | In\n"
  ));
  clean(&format!("{TYPES}union Bad<T> = M<T, Obj> | In\n"));
}

/// One member that is of both sides alone is reported within it, at the later of the two.
#[test]
fn a_member_of_both_sides_is_reported_where_it_writes_them() {
  let src = format!("{TYPES}union U = M<In, Obj>\n");
  let (report, schema) = only(&src, MIXED_UNION);
  assert_eq!(report.primary(), after(schema, &src, "M<In, ", "Obj"));
  assert_eq!(labels(&report), [after(schema, &src, "U = M<", "In")]);
}

/// A list repeated is named as it is written.
#[test]
fn a_list_repeated_is_named() {
  let src = "type A { x: Int }\nunion U = [A] | [A]\ntype Query { ok: Int }\n";
  let (report, _) = only(src, DUPLICATE_UNION_MEMBER);
  assert!(report.to_string().contains("`[A]`"), "{report}");
}

/// A union that contains itself is refused at its own definition, and is a member like another
/// elsewhere.
#[test]
fn a_union_on_a_cycle_is_a_member_like_another() {
  let src = "union C = C | i32\nunion D = C | i32\ntype Query { ok: Int }\n";
  let (report, schema) = only(src, UNION_CYCLE);
  assert_eq!(report.primary(), after(schema, src, "union C = ", "C"));
}

/// A type whose parts share one another is read once for each part, and not once for each way to
/// it: forty maps, each of the one before twice.
#[test]
fn a_shared_type_is_read_once() {
  let mut src = String::from("scalar M<K, V> @map\ntype A0 = i32\n");
  for level in 1..=40 {
    let below = level - 1;
    src.push_str(&format!("type A{level} = M<A{below}, A{below}>\n"));
  }
  src.push_str("union U = A40 | bool\ntype Query { ok: Int }\n");
  clean(&src);
}

/// The two parser layers analyze a member of each form alike.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_agree() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "union U = [A] | B\ntype A { a: Int }\ntype B { b: Int }\n",
    "union U = A! | [B!]\ntype A { a: Int }\ntype B { b: Int }\n",
    "union Relay<T> = T\nunion U = Relay<U> | [Relay<U>]\n",
    "extend union Missing = [A]\n",
  ] {
    let syntactic = analyze_text(text);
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

// ---------------------------------------------------------------------------------------------
// The values of a union
// ---------------------------------------------------------------------------------------------

/// The definition `name` of the root package.
fn definition(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("`{name}` is not declared"))
}

/// The default of the field, or the input field, `field` of `owner`.
fn default_of(model: &Model, owner: &str, field: &str) -> ValueId {
  let owner = model.def(definition(model, owner));
  owner
    .fields()
    .into_iter()
    .chain(owner.input_fields())
    .find(|&member: &MemberId| model.member(member).name() == field)
    .and_then(|member: MemberId| model.member(member).default())
    .unwrap_or_else(|| panic!("`{field}` has no default"))
}

/// The value of the constant `name`.
fn constant_of(model: &Model, name: &str) -> ValueId {
  model
    .def(definition(model, name))
    .constant()
    .unwrap_or_else(|| panic!("`{name}` is no constant"))
    .value()
}

/// `ty` as a program writes it, without its outer `!`.
fn spelled(model: &Model, ty: TyId) -> String {
  match model.ty(ty).kind() {
    TyKind::Named(named) => {
      let name = model.def(named.def()).name();
      if named.args().is_empty() {
        return name.to_string();
      }
      let args: Vec<String> = named
        .args()
        .iter()
        .map(|&arg: &TyId| spelled(model, arg))
        .collect();
      format!("{name}<{}>", args.join(", "))
    }
    TyKind::List(element) => format!("[{}]", spelled(model, element)),
    other => panic!("a kind of type this spells no name for: {other:?}"),
  }
}

/// `value`, a value of a union as `Member@index(…)`, of an interface as `Impl(…)`, and a type's own
/// default as the type alone.
fn shown(model: &Model, value: ValueId) -> String {
  let all = |values: &[ValueId]| -> String {
    let values: Vec<String> = values
      .iter()
      .map(|&value: &ValueId| shown(model, value))
      .collect();
    values.join(", ")
  };
  match model.value(value).kind() {
    ValueKind::Null => String::from("null"),
    ValueKind::Bool(flag) => flag.to_string(),
    ValueKind::Char(ch) => format!("'{ch}'"),
    ValueKind::Int(int) => int
      .to_i128()
      .map_or_else(|| int.text().to_string(), |int: i128| int.to_string()),
    ValueKind::Float(float) => format!("{:?}", float.to_f64()),
    ValueKind::String(text) => format!("{text:?}"),
    ValueKind::Bytes(bytes) => format!("b{bytes:?}"),
    ValueKind::Enum(of) => format!(
      "{}::{}",
      model.def(of.def()).name(),
      model.member(of.value()).name()
    ),
    ValueKind::List(items) => format!("[{}]", all(items)),
    ValueKind::Set(items) => format!("set!{{{}}}", all(items)),
    ValueKind::Map(items) => {
      let items: Vec<String> = items
        .iter()
        .map(|&(key, item): &(ValueId, ValueId)| {
          format!("{} => {}", shown(model, key), shown(model, item))
        })
        .collect();
      format!("map!{{{}}}", items.join(", "))
    }
    ValueKind::Object(entries) => {
      let entries: Vec<String> = entries
        .iter()
        .map(|entry| {
          format!(
            "{}: {}",
            model.member(entry.field()).name(),
            shown(model, entry.value())
          )
        })
        .collect();
      format!("{{{}}}", entries.join(", "))
    }
    ValueKind::Variant(of) => {
      let mut text = spelled(model, of.member());
      if let Some(index) = of.index() {
        let _ = write!(text, "@{index}");
      }
      if let Some(held) = of.value() {
        let _ = write!(text, "({})", shown(model, held));
      }
      text
    }
    ValueKind::Literal(literal) => format!("`{}`", literal.text()),
    ValueKind::Unresolved => String::from("?"),
    other => panic!("a kind of value this does not show: {other:?}"),
  }
}

/// The rows a value of a union is, each the one held by the row before it, down to its member's.
fn rows(model: &Model, value: ValueId) -> Vec<ValueId> {
  let mut rows = vec![value];
  let mut at = value;
  while let ValueKind::Variant(of) = model.value(at).kind()
    && let Some(held) = of.value()
  {
    rows.push(held);
    at = held;
  }
  rows
}

/// Holds the default of each field of `Query`, or of the input object `I`, of `text`, of which
/// nothing is reported, to be `expected`.
fn defaults(text: &str, expected: &[(&str, &str)]) {
  let analysis = analyze_text(text);
  assert!(analysis.is_ok(), "{text}\n{:#?}", analysis.diagnostics());
  let model = analysis.model();
  for &(field, value) in expected {
    let (owner, field) = field.split_once('.').unwrap_or(("Query", field));
    assert_eq!(
      shown(model, default_of(model, owner, field)),
      value,
      "{owner}.{field} of {text}"
    );
  }
}

/// The help of the report `index` of `analysis`.
fn help(analysis: &Analysis, index: usize) -> String {
  reported(analysis)[index]
    .help()
    .unwrap_or_default()
    .to_string()
}

/// Holds the work an analysis of `make(n)` takes to a multiple of `n`.
fn linear(make: impl Fn(usize) -> String) {
  let n = 256;
  let small = test_support::work(&analyze_free(&make(n)));
  let large = test_support::work(&analyze_free(&make(2 * n)));
  assert!(small > 0, "nothing was counted");
  assert!(
    large * 10 <= small * 22,
    "{small} turns at {n}, and {large} at twice that"
  );
}

/// `count` items `item` gives, joined by `separator`.
fn items(count: usize, separator: &str, item: impl Fn(usize) -> String) -> String {
  (0..count)
    .map(item)
    .collect::<Vec<String>>()
    .join(separator)
}

/// What says its member says it: a typed form by its head, at every level, and a member's name by
/// its own default; `null` stands for the union itself.
#[test]
fn a_type_written_before_a_value_says_its_member() {
  let src = r#"
    interface Shape { area: i32! }
    type Circle implements Shape { area: i32! = 1  r: i32! = 2 }
    type Square { s: i32! = 3 }
    union Inner = i32 | string
    union Outer = Inner | bool
    union IdOrStr = id | string
    union ShapeOrSq = Shape | Square

    type Query {
      n: Outer = null
      self_null: Outer = Outer(null)
      self_val: Outer = Outer(true)
      sub_union: Outer = Inner(42)
      deep_leaf: Outer = i32(7)
      id_upper: IdOrStr = ID("abc")
      id_lower: IdOrStr = id("xyz")
      iface_obj: ShapeOrSq = Circle { r: 5 }
      iface_call: ShapeOrSq = Circle({ r: 6 })
      iface_bare: ShapeOrSq = Circle
      sq_bare: ShapeOrSq = Square
    }
  "#;
  defaults(
    src,
    &[
      ("n", "null"),
      ("self_null", "null"),
      ("self_val", "bool@1(true)"),
      ("sub_union", "Inner@0(i32@0(42))"),
      ("deep_leaf", "Inner@0(i32@0(7))"),
      ("id_upper", "id@0(\"abc\")"),
      ("id_lower", "id@0(\"xyz\")"),
      ("iface_obj", "Shape@0(Circle({r: 5}))"),
      ("iface_call", "Shape@0(Circle({r: 6}))"),
      ("iface_bare", "Shape@0(Circle)"),
      ("sq_bare", "Square@1"),
    ],
  );
  let analysis = analyze_free(src);
  let model = analysis.model();
  let bare = default_of(model, "Query", "sq_bare");
  assert!(model.value(bare).path().is_some());
}

/// What a typed form or a name may not say: `null` where the member or the union written is never
/// null, a type that is no member, and one that two members take.
#[test]
fn a_type_that_says_no_member_is_refused() {
  let src = r#"
    interface I1 { a: i32! }
    interface I2 { b: i32! }
    type Both implements I1 & I2 { a: i32! = 1  b: i32! = 2 }
    type RED { x: i32! = 1 }
    enum Color { RED GREEN }
    input InA { x: i32 = 1 }
    input InB { y: i32 = 2 }
    union U = i32 | string
    type ReqU = U!
    union AmbIface = I1 | I2
    union TieMemberEnum = RED | Color
    union InU = InA | InB

    type Query {
      non_null_null: U! = null
      member_null: U = i32(null)
      non_null_ascr: U = ReqU(null)
      not_a_member: U = bool(true)
      amb_iface: AmbIface = Both { a: 1 b: 2 }
      amb_name: AmbIface = Both
      tie_in_field: TieMemberEnum = RED
      non_lean_path(a: InU = InA): Int
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      DEFAULT, DEFAULT, DEFAULT, DEFAULT, AMBIGUOUS, AMBIGUOUS, AMBIGUOUS, DEFAULT
    ],
    "{:#?}",
    analysis.diagnostics()
  );
  let not_a_member = help(&analysis, 3);
  assert!(not_a_member.contains("`i32`, `string`"), "{not_a_member}");
  let both = help(&analysis, 6);
  assert!(both.contains("Color::RED"), "{both}");
  assert!(both.contains("RED { … }"), "{both}");
  let path = help(&analysis, 7);
  assert!(path.contains("InA { … }"), "{path}");
}

/// The first step, row by row: what a literal's own type, or a constant's, chooses.
#[test]
fn a_value_is_of_the_member_it_fits_exactly() {
  let src = r#"
    enum Color { RED GREEN }
    enum Traffic { RED YELLOW }
    type Paint = Color
    input InA { x: i32 = 1 }
    type ObjA { a: i32! = 1 }

    union Ints = u8 | u16
    union IntNz = u8 | NonZero<u8>
    union Floats = f32 | f64
    union Scalars = char | bool | string | bytes | id | i32
    union Enums = Color | Traffic | i32
    union Lists = [u8] | [u16]
    union Sets = HashSet<u8> | HashSet<string>
    union Maps = HashMap<string, u8> | HashMap<string, bool>
    union SingleObj = ObjA | i32
    union SingleIn = InA | i32

    const C_U8: u8 = 7
    const C_INTS: Ints = 9u16

    input I { s_in: SingleIn = { x: 3 } }
    type Query {
      s_int: Ints = 1u8
      s_int_nz: IntNz = 1u8
      s_flt: Floats = 1.5f32
      s_char: Scalars = 'a'
      s_bytes: Scalars = const { b"ab" }
      s_id: Scalars = const { i"7" }
      s_bool: Scalars = true
      s_str: Scalars = "hi"
      s_const: Ints = C_U8
      s_same_union_const: Ints = C_INTS
      s_enum_bare: Enums = GREEN
      s_enum_qual: Enums = Color::RED
      s_enum_alias: Enums = Paint::RED
      s_list: Lists = [1u8, 2u8]
      s_set: Sets = set!{ 1u8 }
      s_map: Maps = map!{ "k" => 1u8 }
      s_obj: SingleObj = { a: 2 }
      s_blk: Ints = const { 1u8 }
      s_paren: Ints = const { (1u8) }
      s_obj_blk: SingleObj = const { ({ a: 4 }) }
    }
  "#;
  defaults(
    src,
    &[
      ("I.s_in", "InA@0({x: 3})"),
      ("s_int", "u8@0(1)"),
      ("s_int_nz", "u8@0(1)"),
      ("s_flt", "f32@0(1.5)"),
      ("s_char", "char@0('a')"),
      ("s_bytes", "bytes@3(b[97, 98])"),
      ("s_id", "id@4(\"7\")"),
      ("s_bool", "bool@1(true)"),
      ("s_str", "string@2(\"hi\")"),
      ("s_const", "u8@0(7)"),
      ("s_same_union_const", "u16@1(9)"),
      ("s_enum_bare", "Color@0(Color::GREEN)"),
      ("s_enum_qual", "Color@0(Color::RED)"),
      ("s_enum_alias", "Color@0(Color::RED)"),
      ("s_list", "[u8]@0([1, 2])"),
      ("s_set", "HashSet<u8>@0(set!{1})"),
      ("s_map", "HashMap<string, u8>@0(map!{\"k\" => 1})"),
      ("s_obj", "ObjA@0({a: 2})"),
      ("s_blk", "u8@0(1)"),
      ("s_paren", "u8@0(1)"),
      ("s_obj_blk", "ObjA@0({a: 4})"),
    ],
  );
}

/// More than one member at a step is a tie, whatever a number's range or an object's fields would
/// say, and no lone value stands for a list.
#[test]
fn more_than_one_member_is_a_tie() {
  let src = r#"
    enum E1 { SHARED }
    enum E2 { SHARED }
    input InA { only_a: i32 = 1 }
    input InB { only_b: i32 = 2 }
    union Ints = u8 | u16
    union Floats = f32 | f64
    union Enums = E1 | E2
    union Objs = InA | InB
    union Lists = [i32] | [string]
    union ListOrStr = [i32] | string

    type Query {
      tie_int: Ints = 300
      tie_expr: Ints = const { 200 + 100 }
      tie_flt: Floats = 1.5
      tie_enum: Enums = SHARED
      tie_obj(a: Objs = { only_a: 1 }): Int
      tie_list: Lists = []
      no_lone: ListOrStr = 42
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [
      AMBIGUOUS, AMBIGUOUS, AMBIGUOUS, AMBIGUOUS, AMBIGUOUS, AMBIGUOUS, DEFAULT
    ],
    "{:#?}",
    analysis.diagnostics()
  );
  for (index, wanted) in [
    (0, "300u8"),
    (2, "1.5f32"),
    (3, "E1::SHARED"),
    (4, "InA { … }"),
    (5, "type Items = [i32]"),
    (6, "`[i32]`, `string`"),
  ] {
    let help = help(&analysis, index);
    assert!(help.contains(wanted), "{index}: {help}");
  }
  let schema = schema_file(&analysis);
  assert_eq!(
    reported(&analysis)[0].primary(),
    after(schema, src, "tie_int: Ints = ", "300")
  );
}

/// An operator's application is chosen by its operands: a suffix says the member, a constant only
/// its category, and what a shift shifts by nothing.
#[test]
fn an_expression_is_chosen_by_its_operands() {
  let src = r#"
    const K: u8 = 1
    union Ints = u8 | u16
    union IntOrStr = i32 | string
    union BoolOrInt = bool | u8
    union ShU = u8 | u32
    union ShTie = i32 | u32
    union ListInts = [u8] | [u16]

    type Query {
      ok_unsuff: IntOrStr = const { 1 + 2 }
      ok_bool: BoolOrInt = const { !true }
      ok_int_not: BoolOrInt = const { !0 }
      ok_suff: Ints = const { 1u8 + 2 }
      ok_shl: ShU = const { 1u8 << 3u32 }
      tie_shl: ShTie = const { 1 << 3u32 }
      tie_const_op: Ints = const { K + 2 }
      disagree: Ints = const { 1u8 + 2u16 }
      ok_list_expr: ListInts = const { [1u8 + 2] }
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(
    codes(&analysis),
    [AMBIGUOUS, AMBIGUOUS, INVALID_OPERAND],
    "{:#?}",
    analysis.diagnostics()
  );
  let schema = schema_file(&analysis);
  let report = reported(&analysis)[2];
  assert_eq!(report.primary(), after(schema, src, "1u8 + ", "2u16"));
  assert_eq!(
    labels(report),
    [after(schema, src, "disagree: Ints = const { ", "1u8")]
  );
  let model = analysis.model();
  for (field, value) in [
    ("ok_unsuff", "i32@0(3)"),
    ("ok_bool", "bool@0(false)"),
    ("ok_int_not", "u8@1(255)"),
    ("ok_suff", "u8@0(3)"),
    ("ok_shl", "u8@0(8)"),
    ("ok_list_expr", "[u8]@0([3])"),
  ] {
    assert_eq!(
      shown(model, default_of(model, "Query", field)),
      value,
      "{field}"
    );
  }
}

/// The second step, row by row, under every option that a value's own type would read otherwise.
#[test]
fn a_value_is_of_the_member_it_fits_by_coercion() {
  let src = r#"
    scalar Url
    scalar Json
    const HOME: Url = "https://example.com"
    const META: Json = { a: 1 }
    const BIG: u128 = 9007199254740993

    type A { meta: Json }
    type B { n: i32 }

    union FltOrStr = f64 | string
    union IdOrStr = id | string
    union IdOrBool = id | bool
    union BytesOrBool = bytes | bool
    union CharOrId = char | id
    union UrlOrInt = Url | i32
    union JsonOrInt = Json | i32
    union NumBig = f32 | u64
    union ListCoerce = [f64] | [string]
    union Objects = A | B

    type Query {
      c_int_flt: FltOrStr = 42
      c_int_id: IdOrStr = 42
      c_str_id: IdOrBool = "abc"
      c_str_bytes: BytesOrBool = "abc"
      c_char_id: CharOrId = "a"
      c_url_out: UrlOrInt = "https://example.com"
      c_url_const_blk: UrlOrInt = const { HOME }
      c_url_typed_const_blk: UrlOrInt = const { Url(HOME) }
      c_json_out: JsonOrInt = { x: 1 }
      c_list: ListCoerce = [1, 2]
      c_big: NumBig = BIG
      c_meta: Objects = const { A { meta: META } }
    }
  "#;
  for flag in [false, true] {
    let options = Options::new()
      .with_char_from_string(flag)
      .with_rounded_float_constants(flag);
    let analysis = analyze_with_opts(src, &Limits::new(), &options);
    assert!(analysis.is_ok(), "{flag}: {:#?}", analysis.diagnostics());
    let model = analysis.model();
    for (field, value) in [
      ("c_int_flt", "f64@0(42.0)"),
      ("c_int_id", "id@0(42)"),
      ("c_str_id", "id@0(\"abc\")"),
      ("c_str_bytes", "bytes@0(b[97, 98, 99])"),
      ("c_char_id", "id@1(\"a\")"),
      ("c_url_out", "Url@0(`\"https://example.com\"`)"),
      ("c_url_const_blk", "Url@0(`\"https://example.com\"`)"),
      ("c_url_typed_const_blk", "Url@0(`\"https://example.com\"`)"),
      ("c_json_out", "Json@0(`{ x: 1 }`)"),
      ("c_list", "[f64]@0([1.0, 2.0])"),
      ("c_big", "u64@1(9007199254740993)"),
      ("c_meta", "A@0({meta: `{ a: 1 }`})"),
    ] {
      assert_eq!(
        shown(model, default_of(model, "Query", field)),
        value,
        "{field}, {flag}"
      );
    }
  }

  // A custom scalar takes no literal in a block, so none is its value there; the type written
  // before it says it is one, and is refused as anywhere.
  let blocks = r#"
    scalar Url
    union UrlOrInt = Url | i32
    union IdOrBytes = id | bytes
    type Query {
      literal: UrlOrInt = const { "https://example.com" }
      typed: UrlOrInt = const { Url("https://example.com") }
      tie: IdOrBytes = "abc"
      tie_block: IdOrBytes = const { "abc" }
    }
  "#;
  let analysis = analyze_text(blocks);
  assert_eq!(
    codes(&analysis),
    [DEFAULT, INVALID_OPERAND, AMBIGUOUS, AMBIGUOUS],
    "{:#?}",
    analysis.diagnostics()
  );
  assert!(help(&analysis, 2).contains("ID(\"…\")"));
  assert!(help(&analysis, 3).contains("i\"…\""));
}

/// A constant whose name a member enum's value has is refused at the name, in each position.
#[test]
fn a_constant_that_shares_its_name_with_a_member_enums_value_is_refused() {
  let src = r#"
    const RED: i32 = 1
    enum Color { RED GREEN }
    union U = Color | i32
    directive @d(x: U) on FIELD_DEFINITION

    type Query {
      f: U = RED
      g(a: U = RED): Int @d(x: RED)
    }
  "#;
  assert_eq!(codes(&analyze_text(src)), [COLLISION; 3]);
  let constant = r#"
    const RED: i32 = 1
    enum Color { RED GREEN }
    union U = Color | i32
    const BAD: U = RED
    type Query { ok: i32 }
  "#;
  assert_eq!(codes(&analyze_text(constant)), [COLLISION]);
}

/// Flattening a union for a value is paid from the steps that complete values.
#[test]
fn a_wide_union_is_paid_for() {
  let src = format!(
    "union Wide = {}\n{}\ntype Query {{ w: Wide = 1 }}\n",
    items(40, " | ", |i: usize| format!("M{i}")),
    items(40, "\n", |i: usize| format!(
      "type M{i} {{ v: i32! = {i} }}"
    )),
  );
  let limits = Limits::new().with_max_value_steps(10);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  assert_eq!(codes(&analysis), [RESOURCE_LIMIT]);
}

/// A constant's value and a directive's argument, written and left out.
#[test]
fn a_union_takes_a_constants_value_and_an_argument() {
  let src = r#"
    input InA { x: i32 = 1 }
    input InB { y: string = "b" }
    union Val = i32 | string | InA | InB
    directive @meta(v: Val = InA { x: 2 }) on FIELD_DEFINITION

    const C_OBJ: Val = const { InA { x: 10 } }
    const C_BAD: Val = true

    type Query {
      ok_default: i32 @meta
      ok_const: i32 @meta(v: C_OBJ)
      ok_lit: i32 @meta(v: "hi")
      bad_arg: i32 @meta(v: false)
    }
  "#;
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [CONSTANT_VALUE, DIRECTIVE_ARGUMENT]);
  let model = analysis.model();
  assert_eq!(shown(model, constant_of(model, "C_OBJ")), "InA@2({x: 10})");
}

/// A chain of operators of any length under a union is scanned with no recursion.
#[cfg(feature = "std")]
#[test]
fn a_long_expression_under_a_union_does_not_recurse() {
  use smear::analysis::graphqlx::IntegerArithmetic;

  const OPERATORS: usize = 1 << 17;
  let src = format!(
    "union NumOrStr = i64 | string\ntype Query {{\n  v: NumOrStr = const {{ 1{} }}\n}}\n",
    "+1".repeat(OPERATORS)
  );
  for mode in [
    IntegerArithmetic::FinalValue,
    IntegerArithmetic::EveryStep,
    IntegerArithmetic::Rust,
  ] {
    let text = src.clone();
    std::thread::Builder::new()
      .stack_size(2 * 1024 * 1024)
      .spawn(move || {
        let limits = Limits::new()
          .with_max_expression_steps(4_000_000)
          .with_max_value_steps(4_000_000);
        let options = Options::new().with_integer_arithmetic(mode);
        let analysis = analyze_with_opts(&text, &limits, &options);
        assert!(analysis.is_ok(), "{mode:?}: {:#?}", analysis.diagnostics());
        let model = analysis.model();
        let rows = rows(model, default_of(model, "Query", "v"));
        assert_eq!(rows.len(), 2);
        assert!(model.value(rows[1]).expr().is_some());
      })
      .expect("a thread of 2 MiB")
      .join()
      .expect("the stack holds");
  }
}

/// The two parser layers make the same values, and say the same of them.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[test]
fn both_layers_make_the_same_values() {
  use smear::{analysis::graphqlx::analyze_with, parser::graphqlx::Lossless};

  for text in [
    "type A { x: i32! }\ntype B { y: string! }\nunion U = A | B\n\
     type Query { u: U! = const { A { x: 1 } }  v: U = B }\n",
    "union Inner = i32 | string\nunion Outer = Inner | bool\ntype Query { o: Outer! = Inner(42) }\n",
    "union Ints = u8 | u16\ntype Query { a: Ints = 300  b: Ints = const { 1u8 + 2u16 } }\n",
    "union Bad = i32! | Bad\ntype Query { b: Bad = 1 }\n",
    "union Either<A, B> = A | B\n\
     type Query { ok: Either<i32, string>! = 1  bad: Either<id, string>! = 1 }\n",
  ] {
    let syntactic = analyze_text(text);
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

/// `depth` constants, each a list of the one before it, the last `C{depth}`.
fn nested_constants(depth: usize) -> String {
  let mut text = String::from("type T0 = i32\nconst C0: T0 = 1\n");
  for i in 1..=depth {
    let _ = writeln!(
      text,
      "type T{i} = [T{before}]\nconst C{i}: T{i} = [C{before}]",
      before = i - 1
    );
  }
  text
}

/// A constant nested thirty-six deep is read once at each level of a union that holds itself, on a
/// small stack, and a budget that cannot pay says so.
#[cfg(feature = "std")]
#[test]
fn a_deep_constant_is_read_once_at_each_level() {
  let src = format!(
    "union Json = i32 | [Json]\n{}const COPY: Json = C36\ntype Query {{ j: Json = COPY }}\n",
    nested_constants(36)
  );
  let text = src.clone();
  std::thread::Builder::new()
    .stack_size(2 * 1024 * 1024)
    .spawn(move || {
      let analysis = analyze_free(&text);
      assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
    })
    .expect("a thread of 2 MiB")
    .join()
    .expect("the stack holds");

  let limits = Limits::new().with_max_value_steps(20);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  assert!(codes(&analysis).contains(&RESOURCE_LIMIT));
}

/// An operand no operator takes gives an expression no member.
#[test]
fn an_operand_no_operator_takes_fits_no_member() {
  for src in [
    "type Ns = [i32]\nunion U = Ns | bool\n\
     directive @d(x: U = const { !Ns([1]) }) on OBJECT\ntype Query @d { ok: i32 }\n",
    "union U = string | bool\n\
     directive @d(x: U = const { !string(\"a\") }) on OBJECT\ntype Query @d { ok: i32 }\n",
  ] {
    assert_eq!(codes(&analyze_text(src)), [DEFAULT], "{src}");
  }
}

/// A constant that a value of a union leads back to, through a field its member leaves out, is on a
/// cycle.
#[test]
fn a_constant_led_back_to_through_a_member_is_on_a_cycle() {
  for src in [
    "input Node { next: Roots = ROOTS }\nunion Roots = [Node]\nconst ROOTS: Roots = [{}]\n\
     type Query { ok: i32 }\n",
    "input Node { next: Roots = ROOTS }\nunion Roots = [Node] | [string]\n\
     const ROOTS: Roots = [{}]\ntype Query { ok: i32 }\n",
    "input Node { next: Outer = R }\nunion Inner = Node | i32\nunion Outer = Inner | bool\n\
     const R: Outer = const { Inner {} }\ntype Query { ok: i32 }\n",
  ] {
    assert_eq!(codes(&analyze_text(src)), [CONSTANT_CYCLE], "{src}");
  }
}

/// A value two hundred unions deep is a row at each, each paid for.
#[test]
fn a_value_under_a_chain_of_unions_is_paid_for() {
  let mut src = String::from("union U0 = i32\n");
  for i in 1..=200 {
    let _ = writeln!(src, "union U{i} = U{}", i - 1);
  }
  src.push_str("type Query { u: U200 = 1 }\n");
  let tight = Limits::new().with_max_value_steps(50);
  let analysis = analyze_with_opts(&src, &tight, &Options::new());
  assert_eq!(codes(&analysis), [RESOURCE_LIMIT]);

  let analysis = analyze_free(&src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  assert_eq!(rows(model, default_of(model, "Query", "u")).len(), 202);
}

/// The one field of a OneOf input object is refused a `null`, a union's written with its type
/// before it and a constant's among them.
#[test]
fn a_one_of_is_refused_a_null_of_a_union() {
  let types = "union U = i32 | string\nconst N: U = null\ninput Pick @oneOf { v: U }\n\
               union Outer = Pick | bool\n";
  for value in ["U(null)", "N"] {
    for site in [
      format!("type Query {{ f(o: Outer = const {{ Pick {{ v: {value} }} }}): i32 }}\n"),
      format!(
        "directive @d(x: Outer = const {{ Pick {{ v: {value} }} }}) on OBJECT\n\
         type Query @d {{ ok: i32 }}\n"
      ),
    ] {
      let src = format!("{types}{site}");
      assert_eq!(codes(&analyze_text(&src)), [DEFAULT], "{src}");
    }
  }
}

/// A budget that ends while members are tried is a limit, and never a value of no member.
#[test]
fn a_bare_enum_value_is_bounded_by_the_steps() {
  let src = format!(
    "{}\nunion AllEnums = {}\ntype Query {{ xs: [AllEnums] = [{}] }}\n",
    items(30, "\n", |i: usize| format!("enum E{i} {{ V{i} }}")),
    items(30, " | ", |i: usize| format!("E{i}")),
    items(30, ", ", |i: usize| format!("V{i}")),
  );
  let limits = Limits::new().with_max_value_steps(40);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(
    !got.is_empty() && got.iter().all(|&code: &&str| code == RESOURCE_LIMIT),
    "{got:?}"
  );
}

/// A typed object may name the union expected, or a union among its members: the literal's member
/// is chosen there.
#[test]
fn a_typed_object_may_name_a_union() {
  let src = r#"
    input A { x: i32! }
    union Inner = A | string
    union Outer = Inner | bool
    const C_SUB: Outer = const { Inner { x: 2 } }
    const C_SELF: Outer = const { Outer { x: 3 } }
    directive @d(v: Outer = const { Inner { x: 4 } }) on OBJECT
    input I { self_u: Outer = const { Outer { x: 5 } } }
    type Query @d { ok: i32 }
  "#;
  defaults(src, &[("I.self_u", "Inner@0(A@0({x: 5}))")]);
  let analysis = analyze_free(src);
  let model = analysis.model();
  for (constant, value) in [
    ("C_SUB", "Inner@0(A@0({x: 2}))"),
    ("C_SELF", "Inner@0(A@0({x: 3}))"),
  ] {
    assert_eq!(shown(model, constant_of(model, constant)), value);
  }

  let missing = r#"
    scalar S
    type NoDef { s: S! }
    union Inner = NoDef | string
    union Outer = Inner | bool
    type Query { o: Outer = Inner {} }
  "#;
  assert_eq!(codes(&analyze_text(missing)), [MISSING_DEFAULT]);

  let tie = r#"
    input A { x: i32 }
    input B { y: i32 }
    union Inner = A | B
    union Outer = Inner | bool
    type Query { f(o: Outer = const { Inner { x: 1 } }): i32 }
  "#;
  assert_eq!(codes(&analyze_text(tie)), [AMBIGUOUS]);
}

/// A custom scalar keeps a literal whose head names a union it is a member of, and so does a copy.
#[test]
fn a_custom_scalar_is_a_member_of_a_union_written_before_it() {
  let src = r#"
    scalar Meta
    union Inner = Meta | u8
    union Outer = Inner | bool
    const C_SUB: [Outer] = [Inner { x: 1 }]
    const C_SELF: [Outer] = [Outer { x: 2 }]
    type Query {
      a: [Outer] = C_SUB
      b: [Outer] = C_SELF
    }
  "#;
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  for field in ["a", "b"] {
    let ValueKind::List(items) = model.value(default_of(model, "Query", field)).kind() else {
      panic!("`{field}` is no list");
    };
    let rows = rows(model, items[0]);
    assert_eq!(rows.len(), 3, "{field}");
    assert!(
      matches!(model.value(rows[2]).kind(), ValueKind::Literal(_)),
      "{field}"
    );
  }
}

// ---- What a constant under a value is ------------------------------------------------------------

/// A constant named under a value that a union takes is needed, whichever member the value turns
/// out to be: one that keeps the text reads none, and is a cycle all the same.
#[test]
fn a_constant_named_under_a_union_is_a_need() {
  for value in ["[K]", "{ a: K }", "Json([K])"] {
    let src = format!(
      "scalar Json\nunion U = Json | [u8]\nconst K: U = {value}\ntype Query {{ ok: Int }}\n"
    );
    let (report, schema) = only(&src, CONSTANT_CYCLE);
    assert_eq!(report.primary(), after(schema, &src, "const ", "K"));
  }
}

/// A `null` constant is no value of a member, and its rows are the union's own.
#[test]
fn a_null_of_a_members_type() {
  let src = "const K: u8 = null\nunion U = u8 | bool\ninput O @oneOf { x: U }\n\
             directive @d(o: O = { x: K }) on OBJECT\ntype Query @d { ok: Int }\n";
  let _ = only(src, DEFAULT);
}

/// A constant that is a part of another's value is of the member that is its own type.
#[test]
fn a_nested_constant_names_its_member() {
  defaults(
    "union U = u8 | u16\nconst K: u8 = 1\nconst XS: [u8] = [K]\n\
     input I { a: [U] = XS }\ntype Query { ok: Int }\n",
    &[("I.a", "[u8@0(1)]")],
  );
}

/// A constant's value of another union is read as what it holds, exactly by that value's own type;
/// of a union among the members it is a value as it is.
#[test]
fn a_constant_of_another_union_is_what_it_holds() {
  let types = "union A = u8 | string\nunion C = u8 | u16\nconst K: A = 1u8\n";
  for (union, value, expected) in [
    ("u8 | u16", "K", "u8@0(1)"),
    ("[C] | [f64]", "[K]", "[C]@0([u8@0(1)])"),
    ("[u8] | [u16]", "[K]", "[u8]@0([1])"),
    ("A | bool", "K", "A@0(u8@0(1))"),
  ] {
    defaults(
      &format!(
        "{types}union V = {union}\ninput I {{ c: V = {value} }}\ntype Query {{ ok: Int }}\n"
      ),
      &[("I.c", expected)],
    );
  }
  // Where no union is expected it is what it holds too, and a list of unions holds it whole.
  defaults(
    &format!(
      "{types}input I {{ a: u8 = K  b: [A] = K  c: u16 = const {{ K + 1 }} }}\ntype Query {{ ok: Int }}\n"
    ),
    &[("I.a", "1"), ("I.b", "[u8@0(1)]"), ("I.c", "2")],
  );
}

/// A constant is read at each member once, however many there are.
#[test]
fn a_constant_reads_each_member_once() {
  let make = |n: usize| {
    format!(
      "{}\nunion U = {} | u8\nconst K: i64 = 1\ninput I {{ x: U = K }}\ntype Query {{ ok: Int }}\n",
      items(n, "\n", |i: usize| format!("scalar S{i}")),
      items(n, " | ", |i: usize| format!("S{i}")),
    )
  };
  defaults(&make(8), &[("I.x", "u8@8(1)")]);
  linear(make);
}

/// Inside a union a constant stands for no list, as a written value does not.
#[test]
fn a_constant_stands_for_no_list() {
  for (union, value) in [
    ("[u8] | string", "K"),
    ("[u8] | string", "1"),
    ("[[u8]] | string", "[K]"),
    ("[[u8]] | string", "[1]"),
  ] {
    let src = format!(
      "union U = {union}\nconst K: u8 = 1\ninput I {{ a: U = {value} }}\ntype Query {{ ok: Int }}\n"
    );
    let _ = only(&src, DEFAULT);
  }
}

/// A part of a constant refused where it is written leaves its member unknown, and nothing more is
/// said at a use.
#[test]
fn a_refused_part_is_said_once() {
  let src = "union V = [u8] | [string]\nconst XS: [i64] = [oops]\ninput I { a: V = XS }\n\
             type Query { ok: Int }\n";
  let (report, schema) = only(src, CONSTANT_VALUE);
  assert_eq!(report.primary(), after(schema, src, "= [", "oops"));
}

/// A constant that ties under the type arguments of an instantiation is refused there.
#[test]
fn a_constants_tie_is_heard_at_an_instantiation() {
  let src = "union Of<T> = T | u16\nconst K: i64 = 1\ninput G<T = bool> { a: Of<T> = K }\n\
             type Query { f(g: G<u8>, h: G<bool>): Int }\n";
  let (report, schema) = only(src, DEFAULT);
  assert_eq!(report.primary(), after(schema, src, "g: ", "G<u8>"));
  let help = report.help().unwrap_or_default().to_string();
  assert!(help.contains("`u8`, `u16`"), "{help}");
}

/// Two elements of a set, or two keys of a map, are one when their members are one and what they
/// hold is one, whoever gives them.
#[test]
fn a_set_tells_its_members_apart() {
  let types = "union N implements MapKey = u8 | u16\nconst K: N = 1u8\ntype Query { ok: Int }\n";
  for (one, other, twice) in [
    ("1u8", "1u16", false),
    ("K", "1u16", false),
    ("1u8", "1u8", true),
    ("K", "K", true),
    ("K", "1u8", true),
  ] {
    for (ty, value) in [
      ("HashSet<N>", format!("set!{{{one}, {other}}}")),
      (
        "HashMap<N, i32>",
        format!("map!{{{one} => 1, {other} => 2}}"),
      ),
    ] {
      for src in [
        format!("{types}input I {{ s: {ty} = {value} }}\n"),
        format!("{types}const C: {ty} = {value}\n"),
      ] {
        let expected: &[&str] = if twice { &[COLLECTION] } else { &[] };
        assert_eq!(codes(&analyze_text(&src)), expected, "{src}");
      }
    }
  }
}

/// The rows down to a member are paid for: sixty-five over each element, and none past the limit.
#[test]
fn a_way_is_paid_for() {
  let src = format!(
    "{}\nunion U0 = u8 | string\n{}\ninput I {{ xs: [U64] = [{}] }}\ntype Query {{ ok: Int }}\n",
    items(64, "\n", |i: usize| format!("scalar S{}", i + 1)),
    items(64, "\n", |i: usize| {
      format!("union U{} = U{i} | S{}", i + 1, i + 1)
    }),
    items(64, ", ", |_: usize| String::from("1")),
  );
  let analysis = analyze_free(&src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let count = |model: &Model| -> Vec<usize> {
    let ValueKind::List(items) = model.value(default_of(model, "I", "xs")).kind() else {
      panic!("a list");
    };
    items
      .iter()
      .map(|&item: &ValueId| rows(model, item).len())
      .collect()
  };
  assert_eq!(count(model), [66; 64]);

  let limits = Limits::new().with_max_values(1024);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let got = codes(&analysis);
  assert!(
    !got.is_empty() && got.iter().all(|&code: &&str| code == RESOURCE_LIMIT),
    "{got:?}"
  );
  assert!(count(analysis.model()).into_iter().sum::<usize>() <= 1024);
}

/// A use of a constant writes the list and the way made for it, and its own value, which alone has
/// the constant's name.
#[test]
fn a_use_at_a_union_writes_its_way() {
  let src = "union U = u8 | string\nunion W = U | bool\nconst K: u8 = 1\n\
             directive @d(x: [W]) on OBJECT\ntype Query @d(x: K) { ok: Int }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let applied = model.def(definition(model, "Query")).applications()[0];
  let list = model.application(applied).arguments()[0].value();
  assert_eq!(shown(model, list), "[U@0(u8@0(1))]");
  let ValueKind::List(items) = model.value(list).kind() else {
    panic!("a list");
  };
  let mut written = vec![list];
  written.extend(rows(model, items[0]));
  assert_eq!(written.len(), 4);
  let named: Vec<bool> = written
    .iter()
    .map(|&row: &ValueId| {
      assert!(model.value(row).written());
      model.value(row).expr().is_some()
    })
    .collect();
  assert_eq!(named, [false, false, false, true]);
}

// ---- What a trial says and does ------------------------------------------------------------------

/// An enum's value is asked in silence whether it is a type: one that shares a generic type's name,
/// or that is no type at all, is its enum's.
#[test]
fn an_enums_value_is_asked_in_silence() {
  defaults(
    "enum Color { RED Box }\ntype Box<T> { x: T }\nunion U = Color | i32\n\
     interface Shape { x: i32 }\nunion V = [Shape] | [Color]\n\
     type Query { a: U = RED  b: U = Box  c: V = [RED] }\n",
    &[
      ("a", "Color@0(Color::RED)"),
      ("b", "Color@0(Color::Box)"),
      ("c", "[Color]@1([Color::RED])"),
    ],
  );
}

/// What a member that is only tried would make is made by nobody, and judged by nobody.
#[test]
fn a_trial_lists_nothing() {
  let src = "interface Shape { x: i32 }\ntype Box<A = i32> { v: A = 1 }\n\
             type Circle<T = string> implements Shape { x: i32  b: Box<T> }\n\
             enum Color { Circle }\nunion V = [Shape] | [Color]\n\
             type Query { c: V = [Circle] }\n";
  let (report, schema) = only(src, AMBIGUOUS);
  assert_eq!(report.primary(), after(schema, src, "c: V = ", "[Circle]"));
}

/// The type written before a value is told of one row: the first that no outer form gives one.
#[test]
fn a_head_goes_to_one_row() {
  let src = "input A { x: Int }\nunion Inner = A | string\nunion Outer = Inner | bool\n\
             input I {\n  a: Inner = Inner { x: 1 }\n  b: Outer = Inner { x: 1 }\n  \
             c: Outer = Outer(Inner { x: 1 })\n}\ntype Query { ok: Int }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  for (field, expected) in [
    ("a", &[true, false][..]),
    ("b", &[true, false, false][..]),
    ("c", &[true, true, false][..]),
  ] {
    let typed: Vec<bool> = rows(model, default_of(model, "I", field))
      .into_iter()
      .map(|row: ValueId| model.value(row).typed().is_some())
      .collect();
    assert_eq!(typed, expected, "{field}");
  }
}

/// No member is chosen while a constant under the value has none, wherever it is declared.
#[test]
fn a_choice_waits_for_a_constant() {
  let parts = [
    "union U = [u8] | [bool]",
    "const K: u8 = 1",
    "const XS: U = const { [K + K] }",
    "type Query { ok: Int }",
  ];
  let mut reversed = parts;
  reversed.reverse();
  for parts in [parts, reversed] {
    let src = parts.join("\n");
    let analysis = analyze_text(&src);
    assert!(analysis.is_ok(), "{src}\n{:#?}", analysis.diagnostics());
    let model = analysis.model();
    assert_eq!(shown(model, constant_of(model, "XS")), "[u8]@0([2])");
  }
}

/// An element that ties inside its own union fits the list that holds it: the tie is reported at
/// the element.
#[test]
fn a_tie_inside_is_said_inside() {
  let src = "union Nums = u8 | u16\nunion V = [Nums] | [string]\n\
             input I { a: V = [1] }\ntype Query { ok: Int }\n";
  let (report, schema) = only(src, AMBIGUOUS);
  assert_eq!(report.primary(), after(schema, src, "a: V = [", "1"));
}

/// A name two enums have ties inside, before a custom scalar would keep it.
#[test]
fn a_name_that_ties_inside() {
  let src = "enum A { RED }\nenum B { RED }\nunion Colors = A | B\nscalar Json\n\
             union V = [Colors] | [Json]\ninput I { a: V = [RED] }\ntype Query { ok: Int }\n";
  let (report, schema) = only(src, AMBIGUOUS);
  assert_eq!(report.primary(), after(schema, src, "a: V = [", "RED"));
}

/// A part of a constant that ties in its own union does not rule the member out, and the tie is
/// reported at the use; one that fits nothing does, though an earlier one ties.
#[test]
fn a_tie_inside_a_constant_fits() {
  let types = "union Nums = u8 | u16\nconst K: i64 = 1\nconst XS: [i64] = [1]\n\
               const YS: [i64] = [1, 300000]\ntype Query { ok: Int }\n";
  for value in ["XS", "[K]"] {
    let src = format!("{types}union V = [Nums] | [f64]\ninput I {{ a: V = {value} }}\n");
    let (report, schema) = only(&src, AMBIGUOUS);
    assert_eq!(report.primary(), after(schema, &src, "a: V = ", value));
  }
  let src = format!("{types}union V = [Nums] | [string]\ninput I {{ a: V = XS }}\n");
  let (report, schema) = only(&src, AMBIGUOUS);
  assert_eq!(report.primary(), after(schema, &src, "a: V = ", "XS"));
  defaults(
    &format!("{types}union V = [Nums] | [f64]\ninput I {{ a: V = YS }}\n"),
    &[("I.a", "[f64]@1([1.0, 300000.0])")],
  );
}

/// A union in a place it may not stand in is refused there, and its value says nothing more.
#[test]
fn an_output_union_is_the_rules_to_refuse() {
  for value in ["1", "true"] {
    let src = format!(
      "type Obj {{ x: Int }}\nunion Out = Obj | i32\ninput I {{ o: Out = {value} }}\n\
       type Query {{ ok: Int }}\n"
    );
    let _ = only(&src, INPUT_FIELD_NOT_INPUT);
  }
}

/// A constant's name that is also a member enum's value chooses nothing, whichever member stands
/// first; an element that rules that member out rules the name out with it.
#[test]
fn a_name_that_collides_chooses_nothing() {
  for union in ["[Color] | [i32]", "[i32] | [Color]"] {
    let make = |value: &str| {
      format!(
        "const RED: i32 = 1\nenum Color {{ RED }}\nunion V = {union}\n\
         input I {{ a: V = {value} }}\ntype Query {{ ok: Int }}\n"
      )
    };
    let src = make("[RED]");
    let (report, schema) = only(&src, COLLISION);
    assert_eq!(report.primary(), after(schema, &src, "a: V = [", "RED"));
    for value in ["[RED, 1]", "[1, RED]"] {
      let analysis = analyze_text(&make(value));
      assert!(analysis.is_ok(), "{value}: {:#?}", analysis.diagnostics());
      let model = analysis.model();
      let shown = shown(model, default_of(model, "I", "a"));
      assert!(shown.ends_with("([1, 1])"), "{shown}");
    }
  }
}

/// A name two globs give a constant for is reported once, and no member is chosen.
#[test]
fn an_ambiguous_name_under_a_union_is_said() {
  let src = "mod a { const X: u8 = 1 }\nmod b { const X: u8 = 2 }\nuse a::*\nuse b::*\n\
             union U = [u8] | [bool]\ninput I { v: U = [X] }\ntype Query { ok: Int }\n";
  assert_eq!(codes(&analyze_text(src)), [AMBIGUOUS_GLOB]);
}

/// A constant with no value is known by its type, and a use of it says nothing more.
#[test]
fn a_constant_on_a_cycle_names_its_member() {
  let src = "const K: u8 = K\nunion U = [u8] | [bool]\ninput I { a: U = [K] }\n\
             type Query { ok: Int }\n";
  let _ = only(src, CONSTANT_CYCLE);
}

/// Operands of two types under an element fit no member, and are reported where they differ.
#[test]
fn two_suffixes_in_an_element() {
  let src = "union U = [u8] | [u16]\ninput I { a: U = const { [1u8 + 2u16] } }\n\
             type Query { ok: Int }\n";
  let (report, schema) = only(src, INVALID_OPERAND);
  assert_eq!(report.primary(), after(schema, src, "1u8 + ", "2u16"));
}

/// A union on a cycle, or one that holds it, takes no value: the cycle is all that is said.
#[test]
fn a_union_that_is_not_whole_takes_nothing() {
  let _ = only(
    "union C = C | i32\nunion D = C | string\ninput I { a: D = 5 }\ntype Query { ok: Int }\n",
    UNION_CYCLE,
  );
}

/// A member's name stands for nothing where no type's default is read, and the help says where it
/// does.
#[test]
fn a_members_path_where_nothing_leans() {
  let src = "input A { x: Int }\nunion U = A | i32\ntype Query { f(a: U = A): Int }\n";
  let (report, _) = only(src, DEFAULT);
  let help = report.help().unwrap_or_default().to_string();
  assert!(
    help.contains("only in the default of an output field"),
    "{help}"
  );
}

/// An empty list is a value of every list, and a name for one of them says which.
#[test]
fn an_empty_list_of_two_lists() {
  let src = "union U = [u8] | [bool]\ninput I { a: U = [] }\ntype Query { ok: Int }\n";
  let (report, _) = only(src, AMBIGUOUS);
  let help = report.help().unwrap_or_default().to_string();
  assert!(help.contains("type Items = [u8]"), "{help}");
}

/// A flattening the steps of values stopped is the value's to report, and the implementation check
/// makes it again from its own.
#[test]
fn a_flattening_a_budget_stopped_is_asked_again() {
  let src = format!(
    "{}\nunion A = {}\nunion E<X> = A | X\ninput I {{ b: E<S0> = 1 }}\ntype Query {{ ok: Int }}\n",
    items(10, "\n", |i: usize| format!("scalar S{i}")),
    items(10, " | ", |i: usize| format!("S{i}")),
  );
  let limits = Limits::new().with_max_value_steps(3);
  let analysis = analyze_with_opts(&src, &limits, &Options::new());
  let schema = schema_file(&analysis);
  let mut found: Vec<(&str, Location)> = reported(&analysis)
    .into_iter()
    .map(|d: &Diagnostic| (d.code().as_str(), d.primary()))
    .collect();
  found.sort_by_key(|&(code, _): &(&str, Location)| code);
  let mut expected = [
    (RESOURCE_LIMIT, after(schema, &src, "b: E<S0> = ", "1")),
    (DUPLICATE_UNION_MEMBER, after(schema, &src, "b: ", "E<S0>")),
  ];
  expected.sort_by_key(|&(code, _): &(&str, Location)| code);
  assert_eq!(found, expected);
}

/// What a default needs waits for the member its value is of, which only an instantiation says.
#[test]
fn a_need_waits_for_a_choice() {
  let make = |argument: &str| {
    format!(
      "union Maybe<T> = T | string\ntype Pair<T = i32> {{ u: Maybe<T>! = 1  t: T }}\n\
       type G<V = i32> {{ p: Pair<V>! = {{}} }}\ntype Query {{ g: G<{argument}> }}\n"
    )
  };
  let src = make("bool");
  let (report, schema) = only(&src, DEFAULT);
  assert_eq!(report.primary(), after(schema, &src, "g: ", "G<bool>"));
  clean(&make("u8"));
}

// ---- What it costs -------------------------------------------------------------------------------

/// Every choice a default waits for is asked for at once.
#[test]
fn a_need_waits_once() {
  linear(|n: usize| {
    format!(
      "union Maybe<T> = T | string\ntype Pair<T = i32> {{ u: [Maybe<T>]! = [{}]  t: T }}\n\
       type G<V = i32> {{ p: Pair<V>! = {{}} }}\ntype Query {{ g: G<u8> }}\n",
      items(n, ", ", |_: usize| String::from("1"))
    )
  });
}

/// The first child that does not fit rules a member out: the rest are not read against it.
#[test]
fn a_trial_ends_at_the_first_miss() {
  linear(|n: usize| {
    format!(
      "{}\nunion U = {}\ninput I {{ a: U = [true, {}] }}\ntype Query {{ ok: Int }}\n",
      items(n, "\n", |i: usize| format!("enum E{i} {{ V{i} }}")),
      items(n, " | ", |i: usize| format!("[E{i}]")),
      items(n, ", ", |_: usize| String::from("1")),
    )
  });
}

/// A copy of a default reads the member chosen for it.
#[test]
fn a_copy_reads_the_choice() {
  linear(|n: usize| {
    format!(
      "{}\nunion U = {} | u8\ninput W {{ u: U = 1u8 }}\ninput I {{ {} }}\ntype Query {{ ok: Int }}\n",
      items(n, "\n", |i: usize| format!("scalar S{i}")),
      items(n, " | ", |i: usize| format!("S{i}")),
      items(n, "  ", |i: usize| format!("w{i}: W = {{}}")),
    )
  });
}

/// One level more of a value against a union that holds itself is as much work as the one before:
/// nothing under it is gone through again, written or through constants.
#[test]
fn a_deep_value_against_a_deep_union() {
  let written = |depth: usize| {
    test_support::work(&analyze_free(&format!(
      "union J = u8 | [J]\ninput I {{ a: J = {}1{} }}\ntype Query {{ ok: Int }}\n",
      "[".repeat(depth),
      "]".repeat(depth)
    )))
  };
  let constants = |depth: usize| {
    test_support::work(&analyze_free(&format!(
      "union J = i32 | [J]\n{}input I {{ a: J = C{depth} }}\ntype Query {{ ok: Int }}\n",
      nested_constants(depth)
    )))
  };
  let grows = |work: &dyn Fn(usize) -> u64, last: usize| {
    let step = |depth: usize| work(depth + 1) - work(depth);
    let (first, last) = (step(4), step(last));
    assert!(
      last <= first + first / 4,
      "a level is {first} turns, and then {last}"
    );
  };
  grows(&written, 20);
  grows(&constants, 35);
}

/// A use goes through no member to find its own: a constant, a head, a name and an object type that
/// stands for an interface.
#[test]
fn a_use_looks_through_no_member() {
  for value in ["K", "u8(1)"] {
    linear(|n: usize| {
      format!(
        "{}\nunion U = {} | u8\nconst K: u8 = 1\ninput I {{ xs: [U] = [{}] }}\ntype Query {{ ok: Int }}\n",
        items(n, "\n", |i: usize| format!("enum E{i} {{ A }}")),
        items(n, " | ", |i: usize| format!("E{i}")),
        items(n, " ", |_: usize| String::from(value)),
      )
    });
  }
  linear(|n: usize| {
    format!(
      "interface I {{ x: i32 }}\n{}\n{}\nunion U = {} | I\ntype Query {{ {} }}\n",
      items(n, "\n", |i: usize| format!("scalar S{i}")),
      items(n, "\n", |i: usize| {
        format!("type T{i} implements I {{ x: i32 }}")
      }),
      items(n, " | ", |i: usize| format!("S{i}")),
      items(n, "  ", |i: usize| format!("f{i}: U = T{i} {{ x: 1 }}")),
    )
  });
}

/// No choice, and no report, turns on the order a program's definitions stand in.
#[test]
fn an_order_turns_no_choice() {
  for src in [
    "scalar Json\nunion U = Json | [u8]\nconst K: U = [K]\ntype Query { ok: Int }",
    "type A { u: U! }\nunion U = A | B = A\ntype B { x: i32! }\ntype Query { u: U! }",
    "union Either<A, B> = A | B = A\ntype Query { a: Either<i32, string>  b: Either<id, string> }",
    "union A = u8 | string\nunion C = u8 | u16\nunion V = [C] | [f64]\nconst K: A = 1u8\n\
     input I { c: V = [K] }\ntype Query { ok: Int }",
    "union Nums = u8 | u16\nunion V = [Nums] | [f64]\nconst K: i64 = 1\nconst XS: [i64] = [K]\n\
     input I { a: V = XS }\ntype Query { ok: Int }",
    "const RED: i32 = 1\nenum Color { RED }\nunion V = [Color] | [i32]\ninput I { a: V = [RED] }\n\
     type Query { ok: Int }",
    "union Maybe<T> = T | string\ntype Pair<T = i32> { u: Maybe<T>! = 1  t: T }\n\
     type G<V = i32> { p: Pair<V>! = {} }\ntype Query { g: G<bool> }",
    "input Node { next: Roots = ROOTS }\nunion Roots = [Node]\nconst ROOTS: Roots = [{}]\n\
     type Query { ok: Int }",
    "interface Shape { x: i32 }\ntype Circle implements Shape { x: i32 }\nenum Color { Circle }\n\
     union V = [Shape] | [Color]\ntype Query { c: V = [Circle] }",
  ] {
    let mut lines: Vec<&str> = src.lines().collect();
    let sorted = |text: &str| -> Vec<&'static str> {
      let mut codes = codes(&analyze_text(text));
      codes.sort_unstable();
      codes
    };
    let forward = sorted(src);
    lines.reverse();
    assert_eq!(sorted(&lines.join("\n")), forward, "{src}");
  }
}

/// One default read against two types in one question awaits the member of a list and that of an
/// element of it, and making the first makes the second.
#[test]
fn a_question_awaits_a_node_and_a_node_it_holds() {
  let src = "union V = i32 | string\nunion U = [V] | bool\ntype G<T = U> { xs: T! = [1] }\n\
             type H { a: G<U>!  b: G<[V]>! }\ntype Query { h: H! = {} }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let h = model
    .def(definition(model, "Query"))
    .fields()
    .into_iter()
    .next()
    .and_then(|field: MemberId| model.member(field).ty())
    .expect("the type of `h`");
  assert!(model.ty(model.type_expr(h).ty()).has_default());
}

// ---------------------------------------------------------------------------------------------
// A union's own default
// ---------------------------------------------------------------------------------------------

/// The default that `name` writes of its own.
fn own_default(model: &Model, name: &str) -> ValueId {
  model
    .def(definition(model, name))
    .default()
    .unwrap_or_else(|| panic!("`{name}` writes no default"))
}

/// Whether the type of the field `field` of `Query` has a default.
fn has_default(model: &Model, field: &str) -> bool {
  let owner = model.def(definition(model, "Query"));
  let ty = owner
    .fields()
    .into_iter()
    .find(|&member: &MemberId| model.member(member).name() == field)
    .and_then(|member: MemberId| model.member(member).ty())
    .unwrap_or_else(|| panic!("`Query` has no field `{field}`"));
  model.ty(model.type_expr(ty).ty()).has_default()
}

/// Holds the types of the fields of `Query` in `analysis` to have a default, or none, as `expected`.
fn have_defaults(analysis: &Analysis, expected: &[(&str, bool)]) {
  for &(field, has) in expected {
    assert_eq!(has_default(analysis.model(), field), has, "{field}");
  }
}

/// A union has a default when it declares one and all that needs has one: what leads back to the
/// union has none, by a member's name or in a block.
#[test]
fn a_default_that_needs_its_own_union_is_none() {
  for (default, literal) in [("A", "A"), ("const { A {} }", "const { A {} }")] {
    let src = format!(
      "type A {{ next: U! }}\ntype B {{ x: i32! }}\nunion U = A | B = {default}\n\
       type Query {{ u: U!  a: A!  b: B!  n: U }}\n"
    );
    let (report, schema) = only(&src, MISSING_DEFAULT);
    assert_eq!(report.primary(), after(schema, &src, "= A | B = ", literal));
    let help = report.help().unwrap_or_default().to_string();
    assert!(help.contains("needs itself"), "{help}");
    have_defaults(
      &analyze_free(&src),
      &[("u", false), ("a", false), ("b", true), ("n", true)],
    );
  }

  let sound = "type A { x: i32! }\ntype B { id: id! }\nunion U = A | B = A\nunion N = A | i32\n\
               type Query { u: U!  a: A!  b: B!  none: N! }\n";
  let analysis = analyze_text(sound);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  assert_eq!(
    shown(analysis.model(), own_default(analysis.model(), "U")),
    "A@0"
  );
  have_defaults(
    &analysis,
    &[("u", true), ("a", true), ("b", false), ("none", false)],
  );
}

/// A block, like a member's name, needs what the literal in it leaves out, whether or not anything
/// uses the union.
#[test]
fn a_block_needs_what_it_holds() {
  let src = "scalar S\ntype A { next: S! }\ntype B { x: i32! }\nunion U = A | B = const { A {} }\n\
             type Query { ok: i32 }\n";
  let (report, schema) = only(src, MISSING_DEFAULT);
  assert_eq!(
    report.primary(),
    after(schema, src, "= A | B = ", "const { A {} }")
  );
}

/// A union among the members gives its own default by its name.
#[test]
fn a_members_path_may_be_a_union() {
  let src = "union Inner = i32 | string = 1\nunion Outer = Inner | bool = Inner\n\
             union Bare = Inner | bool\ntype Query { o: Outer!  b: Bare! }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  assert_eq!(shown(model, own_default(model, "Inner")), "i32@0(1)");
  assert_eq!(shown(model, own_default(model, "Outer")), "Inner@0");
  have_defaults(&analysis, &[("o", true), ("b", false)]);

  // One in a list, which the member's name fills there.
  let src = "type A { x: i32! }\nunion Inner = A\nunion Outer = [Inner] = [A]\n\
             type Query { o: Outer! }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  assert_eq!(
    shown(analysis.model(), own_default(analysis.model(), "Outer")),
    "[Inner]@0([A@0])"
  );
  have_defaults(&analysis, &[("o", true)]);

  let missing = "scalar S\ntype NoDef { s: S! }\nunion Inner = NoDef\nunion Outer = [Inner] = [NoDef]\n\
                 type Query { o: Outer }\n";
  let _ = only(missing, MISSING_DEFAULT);

  let constant = "input A { x: i32! }\nunion Inner = A\nunion Outer = [Inner]\nconst C: Outer = [A]\n\
                  type Query { ok: i32 }\n";
  let _ = only(constant, CONSTANT_VALUE);
}

/// A tie, or a value of no member, is the default the union writes all the same: it is said once,
/// and nothing that leans on the union is refused again.
#[test]
fn a_default_that_ties_is_a_default() {
  for (default, code) in [("300", AMBIGUOUS), ("true", DEFAULT)] {
    let src = format!(
      "union U = u8 | u16 = {default}\ntype H {{ u: U! }}\ntype Query {{ h: H! = {{}}  u: U! }}\n"
    );
    let (report, schema) = only(&src, code);
    assert_eq!(
      report.primary(),
      after(schema, &src, "u8 | u16 = ", default)
    );
    have_defaults(&analyze_free(&src), &[("h", true), ("u", true)]);
  }
}

/// The name of a member that is a value of a member enum too: at the end of an item the help writes
/// the member in a block, where its braces begin nothing, and at a field as it is.
#[test]
fn a_tie_at_an_items_end_is_written_in_a_block() {
  let types = "type RED { x: i32! = 1 }\nenum Color { RED GREEN }\ntype Query { ok: i32 }\n";
  let src = format!("{types}union U = RED | Color = RED\n");
  let (report, _) = only(&src, AMBIGUOUS);
  let help = report.help().unwrap_or_default().to_string();
  assert!(help.contains("`const { RED { … } }`"), "{help}");
  assert!(help.contains("Color::RED"), "{help}");

  let src = format!("{types}union U = RED | Color\ntype T {{ u: U = RED }}\n");
  let (report, _) = only(&src, AMBIGUOUS);
  let help = report.help().unwrap_or_default().to_string();
  assert!(help.contains("`RED { … }`"), "{help}");
}

/// Its tree leans on types' defaults, so an input object's literal may leave a required field out
/// there, and in an argument it may not; a OneOf input object keeps its own rule in both.
#[test]
fn a_unions_default_leaves_fields_to_their_types() {
  let types =
    "input InA { x: i32! }\ninput InB { y: string! }\ninput Pick @oneOf { a: i32  b: string }\n";
  let src = format!(
    "{types}union In = InA | InB = const {{ InA {{}} }}\ntype Query {{ f(a: In!): Int }}\n"
  );
  let analysis = analyze_text(&src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  assert_eq!(
    shown(analysis.model(), own_default(analysis.model(), "In")),
    "InA@0({})"
  );
  let _ = only(
    &format!("{types}union In = InA | InB\ntype Query {{ f(a: In = InA {{}}): Int }}\n"),
    "smear::schema::missing-required-input-object-field",
  );
  let _ = only(
    &format!(
      "{types}union U = Pick | InA = const {{ Pick {{}} }}\ntype Query {{ f(u: U): Int }}\n"
    ),
    DEFAULT,
  );
  clean(&format!(
    "{types}union U = Pick | InA = const {{ Pick {{ a: 1 }} }}\ntype Query {{ f(u: U!): Int }}\n"
  ));
}

/// The one field of a OneOf input object that a union's default writes is no `null`: neither one of
/// a typed form nor a constant's.
#[test]
fn a_unions_default_gives_a_oneof_no_null() {
  let types = "union U = i32 | string\ninput Pick @oneOf { v: U }\nconst N: U = null\n\
               type Query { f(o: Outer): i32 }\n";
  for (value, sound) in [("1", true), ("U(null)", false), ("N", false)] {
    let src = format!("{types}union Outer = Pick | bool = const {{ Pick {{ v: {value} }} }}\n");
    if sound {
      clean(&src);
    } else {
      let _ = only(&src, DEFAULT);
    }
  }
}

/// A typed form in a union's default may name a union among the members: the value is of it, what
/// the form leaves out is needed, and two of its members that take the form tie.
#[test]
fn a_typed_form_in_a_unions_default_names_a_union() {
  let src = "input A { x: i32! }\nunion Inner = A | string\n\
             union Outer = Inner | bool = const { Inner { x: 1 } }\n\
             type Query { f(o: Outer!): i32  o: Int }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let ValueKind::Variant(outer) = model.value(own_default(model, "Outer")).kind() else {
    panic!("no value of a union");
  };
  assert_eq!(outer.index(), Some(0));
  let ValueKind::Variant(inner) = model.value(outer.value().expect("what it holds")).kind() else {
    panic!("no value of the inner union");
  };
  assert_eq!(inner.index(), Some(0));

  let missing = "scalar S\ntype NoDef { s: S! }\nunion Inner = NoDef | string\n\
                 union Outer = Inner | bool = const { Inner {} }\ntype Query { o: Outer }\n";
  let _ = only(missing, MISSING_DEFAULT);
  let tie = "input A { x: i32 }\ninput B { y: i32 }\nunion Inner = A | B\n\
             union Outer = Inner | bool = const { Inner { x: 1 } }\n\
             type Query { f(o: Outer): i32 }\n";
  let _ = only(tie, AMBIGUOUS);
}

// ---- Under type parameters -----------------------------------------------------------------------

/// A default that says its member stands at no type parameter, and is judged at each instantiation;
/// one that does not, where a member names a parameter, depends on it.
#[test]
fn a_default_that_says_its_member_is_exempt() {
  let nothing = "type Nothing { ok: bool! = true }\n";
  let src = format!(
    "{nothing}union Maybe<T> = T | Nothing = const {{ Nothing {{}} }}\ntype Query {{ m: Maybe<id>! }}\n"
  );
  let analysis = analyze_text(&src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  have_defaults(&analysis, &[("m", true)]);
  for refused in [
    format!("{nothing}union Maybe<T> = T | Nothing = 5\n"),
    format!("{nothing}union Maybe<T> = [T] | Nothing = [1]\n"),
    String::from("union Either<A, B> = A | B = const { A { x: 1 } }\n"),
  ] {
    let _ = only(
      &format!("{refused}type Query {{ ok: i32 }}\n"),
      PARAMETER_TYPED_DEFAULT,
    );
  }
  // With default types it is judged under them, and at every other instantiation.
  let src = format!(
    "{nothing}union Maybe<T = i32> = T | Nothing = 5\n\
     type Query {{ ok: Maybe<i32>  bad: Maybe<string> }}\n"
  );
  let (report, schema) = only(&src, DEFAULT);
  assert_eq!(
    report.primary(),
    after(schema, &src, "bad: ", "Maybe<string>")
  );
}

/// The name of a type parameter that is a member is its argument's own default, at each
/// instantiation.
#[test]
fn a_unions_default_at_each_instantiation() {
  let src = "union Either<A, B> = A | B = A\n\
             type Query { a: Either<i32, string>  b: Either<id, string> }\n";
  let (report, schema) = only(src, MISSING_DEFAULT);
  assert_eq!(
    report.primary(),
    after(schema, src, "b: ", "Either<id, string>")
  );
  assert!(labels(&report).contains(&after(schema, src, "A | B = ", "A")));

  let src = "union Either<A, B> = A | B = A\n\
             type Query { a: Either<i32, string>!  b: Either<id, string>! }\n";
  let analysis = analyze_text(src);
  assert_eq!(codes(&analysis), [MISSING_DEFAULT]);
  have_defaults(&analysis, &[("a", true), ("b", false)]);
}

/// An exempt default is judged where the union is instantiated, by its own default types too.
#[test]
fn a_default_under_the_unions_own_defaults() {
  let src = "type Nothing { ok: bool! = true }\nunion Maybe<T = id> = T | Nothing = T\n\
             type Query { m: Maybe<id>  n: Maybe<i32> }\n";
  let (report, schema) = only(src, MISSING_DEFAULT);
  assert_eq!(report.primary(), after(schema, src, "m: ", "Maybe<id>"));
}

/// Where an enum's value is expected a name is no type, whatever type parameter it is spelled as.
#[test]
fn a_value_may_share_a_parameters_name() {
  let src = "enum Grade { A B C }\ntype Report<A> { grade: Grade = A  body: A }\n\
             type Query { r: Report<string> }\n";
  let analysis = analyze_text(src);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  assert_eq!(
    shown(model, default_of(model, "Report", "grade")),
    "Grade::A"
  );
}

/// Where a closed union's value or an interface's is expected, a type parameter's name says a type
/// that turns on the parameter, which needs a default type.
#[test]
fn a_parameter_says_which_member() {
  for shape in [
    "union Shape = Circle | Square\ntype Circle { r: i32! = 1 }\ntype Square { s: i32! = 1 }\n",
    "interface Shape { r: i32! }\ntype Circle implements Shape { r: i32! = 1 }\n",
  ] {
    for (field, value) in [("Shape", "T"), ("[Shape]", "[T]")] {
      let src = format!("{shape}type G<T> {{ s: {field} = {value} }}\ntype Query {{ ok: i32 }}\n");
      let (report, schema) = only(&src, PARAMETER_TYPED_DEFAULT);
      assert_eq!(labels(&report), [after(schema, &src, "type G<", "T")]);
      clean(&format!(
        "{shape}type G<T = Circle> {{ s: {field} = {value} }}\ntype Query {{ g: G<Circle> }}\n"
      ));
    }
  }
}

/// A type parameter's name in a field of an object literal, bare, with its type before it or in a
/// list, says a type as it does at the top of a default. Where the field takes an enum's value it
/// is that value.
#[test]
fn a_parameter_in_a_field_of_a_literal_says_a_type() {
  let types = "interface I { n: i32 }\ntype Impl implements I { n: i32 = 0 }\n\
               union V = Impl | bool\nenum Grade { T }\n\
               type Holder { i: I  v: V  g: Grade }\ntype Outer { h: Holder }\n";
  for (field, value) in [
    ("Holder", "{ i: T }"),
    ("Holder", "{ v: T }"),
    ("Holder", "Holder { i: T }"),
    ("Holder", "Holder({ i: T })"),
    ("Outer", "{ h: { i: T } }"),
    ("[Holder]", "[{}, { i: T }]"),
    ("[Holder]", "{ i: T }"),
  ] {
    let program = |param: &str| {
      format!("{types}type G<{param}> {{ h: {field} = {value} }}\ntype Query {{ ok: i32 }}\n")
    };
    let src = program("T");
    let (report, schema) = only(&src, PARAMETER_TYPED_DEFAULT);
    assert_eq!(labels(&report), [after(schema, &src, "type G<", "T")]);
    clean(&program("T = Impl"));
    // The definition says it with no instantiation at all.
    let src = program("T = string");
    let (report, schema) = only(&src, DEFAULT);
    assert_eq!(
      report.primary(),
      after(schema, &src, &format!("h: {field} = "), value)
    );
  }
  clean(&format!(
    "{types}type G<T> {{ h: Holder = {{ g: T }}  t: T }}\ntype Query {{ g: G<i32> }}\n"
  ));
}

/// Under an instantiation that gives the parameter a member enum with a value of the parameter's
/// name, the name is both.
#[test]
fn a_name_that_is_both_ties_at_the_instantiation() {
  let src = "enum Color { A }\nunion Either<A, B> = A | B = A\n\
             type Query { e: Either<Color, i32>  f: Either<i32, bool> }\n";
  let (report, schema) = only(src, DEFAULT);
  assert_eq!(
    report.primary(),
    after(schema, src, "e: ", "Either<Color, i32>")
  );
  let help = report.help().unwrap_or_default().to_string();
  assert!(help.contains("Color::A"), "{help}");
}

/// A literal reports its own copy that does not fit, and a path that makes the literal's type
/// elsewhere does not report it again.
#[test]
fn a_literal_says_it_and_the_path_does_not() {
  let src = "input Pair<A> { a: A }\ninput Nest<T = string> { p: Pair<T> = Pair<i32> { a: 1 } }\n\
             union U<T = string> = Nest<T> | i32 = Nest\ninput Holder<T> { n: Nest<T> }\n\
             type Query { f(u: U, h: Holder<string> = { n: {} }): Int }\n";
  let (report, schema) = only(src, DEFAULT);
  assert_eq!(report.primary(), after(schema, src, "{ n: ", "{}"));
}

/// A chain of operators of any length is a union's own default like another.
#[cfg(feature = "std")]
#[test]
fn a_long_expression_is_a_unions_default() {
  let src = format!(
    "union NumOrStr = i64 | string = const {{ 1{} }}\ntype Query {{ v: NumOrStr! }}\n",
    "+1".repeat(1 << 17)
  );
  std::thread::Builder::new()
    .stack_size(2 * 1024 * 1024)
    .spawn(move || {
      let limits = Limits::new()
        .with_max_expression_steps(4_000_000)
        .with_max_value_steps(4_000_000);
      let analysis = analyze_with_opts(&src, &limits, &Options::new());
      assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
      have_defaults(&analysis, &[("v", true)]);
    })
    .expect("a thread of 2 MiB")
    .join()
    .expect("the stack holds");
}

/// A default that waits for as many choices as it has elements is read a fixed number of times.
#[test]
fn a_unions_default_is_read_in_line_with_its_length() {
  linear(|n: usize| {
    format!(
      "union One = u8 | string\nunion Many = [One] = [{}]\ntype Query {{ m: Many! }}\n",
      items(n, ", ", |_: usize| String::from("1"))
    )
  });
}

/// Each member's name in the OneOf input object that an input union is in GraphQL, by what the
/// schema writes.
#[test]
fn a_member_names_a_field_of_a_one_of() {
  let text = "use ~::geo::Point as Place\nuse ^::core::i32 as Count\ntype Whole = Int\n\
              input ByName { name: String }\ninput by_city { a: Int }\ninput URLFilter { a: Int }\n\
              input UserID { a: Int }\ninput V2Row { a: Int }\ninput _1 { a: Int }\n\
              input Page<T> { of: T }\nmod geo { input Point { x: Int } }\n\
              type Key = i32\nmod own { scalar Float }\n\
              union Graphql = Int | Float | Boolean | String | ID\n\
              union Rust = i32 | f64 | bool | string | id\n\
              union Path = ^::core::i32\nunion Aliased = Key\nunion Imported = Count\n\
              union Others = ~::own::Float | [f64] | Page<bool> | Page<Page<i32>> | u8 | f32 | bytes\n\
              union U = Int | u64 | ID | ByName | by_city | URLFilter | UserID | V2Row | _1\n\
                | [Int!] | [[Place]] | Page<ByName> | Page<[Int]> | Place | [Whole]\n\
              union G<T> = ByName | Page<T>\n";
  let analysis = analyze_free(text);
  let model = analysis.model();
  let keys = |name: &str| -> Vec<Option<String>> {
    let def = model.lookup(Namespace::Type, name).expect("the union");
    model
      .def(def)
      .union_members()
      .iter()
      .map(|&member| union_member_key(model, member))
      .collect()
  };
  let expected = [
    Some("int"),
    Some("u64"),
    Some("id"),
    Some("byName"),
    Some("byCity"),
    Some("urlFilter"),
    Some("userId"),
    Some("v2Row"),
    None,
    Some("intList"),
    Some("placeListList"),
    Some("pageByName"),
    Some("pageIntList"),
    Some("place"),
    Some("wholeList"),
  ];
  assert_eq!(
    keys("^::app::U"),
    expected.map(|key: Option<&str>| key.map(String::from))
  );
  assert_eq!(keys("^::app::G"), [Some(String::from("byName")), None]);

  // One scalar by either of its names, and a name that the user chose for it.
  let rows: [(&str, &[&str]); 6] = [
    ("Graphql", &["int", "float", "boolean", "string", "id"]),
    ("Rust", &["int", "float", "boolean", "string", "id"]),
    ("Path", &["int"]),
    ("Aliased", &["key"]),
    ("Imported", &["count"]),
    (
      "Others",
      &[
        "float",
        "floatList",
        "pageBoolean",
        "pagePageInt",
        "u8",
        "f32",
        "bytes",
      ],
    ),
  ];
  for (name, expected) in rows {
    let found = keys(&format!("^::app::{name}"));
    let expected: Vec<Option<String>> = expected
      .iter()
      .map(|&key: &&str| Some(String::from(key)))
      .collect();
    assert_eq!(found, expected, "{name}");
  }
  only(
    "union U = i32 | Int\ntype Query { ok: Int }\n",
    DUPLICATE_UNION_MEMBER,
  );
}

/// GraphQL names five scalars, whichever name the schema writes, and no other definition.
#[test]
fn graphql_names_five_scalars() {
  // What `graphql_scalar` answers for each member of the union `name`.
  let named = |text: &str, name: &str| -> Vec<Option<&'static str>> {
    let analysis = analyze_free(text);
    let model = analysis.model();
    model
      .def(definition(model, name))
      .union_members()
      .iter()
      .map(|&member| match model.type_expr(member).kind() {
        TypeExprKind::Named(of) => graphql_scalar(model.def(of.def())),
        other => panic!("{other:?}"),
      })
      .collect()
  };
  let text = "type Obj { a: Int }\n\
              union U = i32 | f64 | bool | string | id | u8 | f32 | bytes | Obj\n";
  let five = ["Int", "Float", "Boolean", "String", "ID"].map(Some);
  assert_eq!(named(text, "U"), [&five[..], &[None; 4]].concat());

  // The root's own scalar of such a name is the built-in; a submodule's is its own.
  let text = "scalar Int\nmod sub { scalar Int }\nunion U = Int\nunion S = ~::sub::Int\n";
  assert_eq!(named(text, "U"), [Some("Int")]);
  assert_eq!(named(text, "S"), [None]);
}

/// The name of an instantiation and of a list, one level at a time.
#[test]
fn a_name_is_put_together_of_its_parts() {
  let part = NamePart::new;
  let (string, user) = (part("String"), part("User"));
  let users = list_name(user.with_non_null(true));
  for (name, expected) in [
    (instance_name("Page", []), "Page"),
    (instance_name("Page", [user]), "PageUser"),
    (instance_name("Map", [string, user]), "MapStringUser"),
    (
      instance_name(
        "Map",
        [string.with_non_null(true), user.with_non_null(true)],
      ),
      "MapStringNonNullUserNonNull",
    ),
    (list_name(user), "UserList"),
    (users.clone(), "UserNonNullList"),
    (list_name(part(&users)), "UserNonNullListList"),
  ] {
    assert_eq!(name, expected);
  }
}
