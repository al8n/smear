//! Unions: members of any type; the three ways to write one wrong, a non-null member, a union that
//! contains itself, and one of input and output types; what a union flattens to, and what it holds
//! twice; where it stands; and what is a subtype of it.
#![cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))]

use smear::{
  analysis::graphqlx::{
    Analysis, Diagnostic, DiagnosticKind, Layout, Limits, Options, Package, PackageId, SourceFile,
    SourceId, Tier, analyze,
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

const UNION_MEMBER_NON_NULL: &str = DiagnosticKind::UnionMemberNonNull.code().as_str();
const UNION_CYCLE: &str = DiagnosticKind::UnionCycle.code().as_str();
const MIXED_UNION: &str = DiagnosticKind::MixedUnion.code().as_str();
const TYPEREF_MISUSE: &str = DiagnosticKind::TypeRefMisuse.code().as_str();
const RESOURCE_LIMIT: &str = DiagnosticKind::ResourceLimit.code().as_str();

/// What the programs below share: an object, an input object and a map.
const TYPES: &str = "type Query { ok: Int }\ntype Obj { x: Int }\ninput In { n: Int }\n\
                     scalar M<K, V> @map\n";

/// An analysis of `text` as the one file of the root package.
fn analyze_text(text: &str) -> Analysis {
  analyze_with_opts(text, &Limits::new(), &Options::new())
}

/// An analysis of `text` within `limits`, under `options`.
fn analyze_with_opts(text: &str, limits: &Limits, options: &Options) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], limits, options)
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

/// A union of output types is a field's type, and so is one of types that are both; one with an
/// input object among its members is not. `TypeRef` is no member.
#[test]
fn a_union_stands_in_a_field_when_each_member_does() {
  let src = r#"
    type User { id: id! }
    input InA { x: i32 }
    input Binding { t: TypeRef! }
    union OutU = User | string
    union InU = InA | string
    union Pure = i32 | string
    union HasRef = Binding | i32
    union DirectRef = TypeRef | i32

    type Query {
      ok_out: OutU
      ok_pure: Pure
      bad_in: InU
    }
  "#;
  let analysis = analyze_text(src);
  let got = codes(&analysis);
  assert_eq!(
    got.iter().filter(|&&c| c == FIELD_NOT_OUTPUT).count(),
    1,
    "got: {got:?}"
  );
  let schema = schema_file(&analysis);
  assert!(
    reported(&analysis)
      .iter()
      .any(|d: &&Diagnostic| d.code().as_str() == FIELD_NOT_OUTPUT
        && d.primary() == after(schema, src, "bad_in: ", "InU")),
    "got: {got:?}"
  );
  assert!(got.contains(&TYPEREF_MISUSE), "got: {got:?}");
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
    union Loop = Relay<Loop>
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
    type Query { j: Json }
  "#;
  let analysis = analyze_text(boxed_ok);
  assert!(analysis.is_ok(), "{:?}", analysis.diagnostics());

  // Two members that are one union are one duplicate, and what they share is flattened once,
  // however many levels double it.
  let mut dag = String::from("union U0 = i32\n");
  for i in 1..=20 {
    dag.push_str(&format!("union U{i} = U{} | U{}\n", i - 1, i - 1));
  }
  dag.push_str("type Query { u: U20 }\n");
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

/// No value is a union's yet, so a union of input types is no type of an argument or of an input
/// field, nor what an instantiation gives a type parameter that is one.
#[test]
fn a_union_of_input_types_stands_in_no_input_position_yet() {
  let src = "input F { a: Int }\nunion In = F | i32\nunion S = i32 | string\n\
             input H { s: S }\ninput B<T> { x: T }\n\
             type Query { f(x: In, y: S, z: B<S>): Int }\n";
  let analysis = analyze_text(src);
  let schema = schema_file(&analysis);
  let mut found: Vec<(&str, Location)> = reported(&analysis)
    .into_iter()
    .map(|d: &Diagnostic| (d.code().as_str(), d.primary()))
    .collect();
  found.sort_by_key(|(_, at)| at.span().map(|span: SimpleSpan| span.start()));
  assert_eq!(
    found,
    [
      (INPUT_FIELD_NOT_INPUT, after(schema, src, "s: ", "S")),
      (ARGUMENT_NOT_INPUT, after(schema, src, "x: ", "In")),
      (ARGUMENT_NOT_INPUT, after(schema, src, "y: ", "S")),
      (INPUT_FIELD_NOT_INPUT, after(schema, src, "z: B<", "S")),
    ]
  );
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
