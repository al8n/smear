use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace, schema};
use syn::{Type, parse_quote};

use crate::{
  CodegenOptions, GenCx, Generator, Position, Role, RustType, Shape,
  test_support::{analyze, begin, begin_for},
};
use vitrina_codegen::ViewSpec;

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn field_id(model: &Model, owner: &str, name: &str) -> MemberId {
  let def: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let view = model.def(def);
  view
    .fields()
    .into_iter()
    .chain(view.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

fn ty_str(ty: &Type) -> String {
  ty.to_token_stream().to_string()
}

#[test]
fn a_non_null_object_cycle_boxes_its_back_edge() {
  let analysis = analyze(&[("schema.graphqlx", "type A { b: B! }\ntype B { a: A! }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let ab = field_id(model, "^::app::A", "b");
  let ba = field_id(model, "^::app::B", "a");

  assert!(!tables.boxes().boxed(ab));
  assert!(tables.boxes().boxed(ba));
  assert_eq!(
    ty_str(tables.field_type(ab).unwrap().ty()),
    ty_str(&parse_quote!(super::app::B))
  );
  assert_eq!(
    ty_str(tables.field_type(ba).unwrap().ty()),
    ty_str(&parse_quote!(::std::boxed::Box<super::app::A>))
  );
  assert_eq!(
    tables.field_type(ba).unwrap().view(Role::Get).spec(),
    &ViewSpec::Trait
  );
  assert!(tables.field_type(ba).unwrap().view(Role::Get).is_const());
}

#[test]
fn a_nullable_self_reference_is_boxed_inside_its_option() {
  let analysis = analyze(&[("schema.graphqlx", "type Node { next: Node }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let next = field_id(model, "^::app::Node", "next");

  assert!(tables.boxes().boxed(next));
  let rt = tables.field_type(next).unwrap();
  assert_eq!(
    ty_str(rt.ty()),
    ty_str(&parse_quote!(
      ::core::option::Option<::std::boxed::Box<super::app::Node>>
    ))
  );
  assert_eq!(rt.view(Role::Get).spec(), &ViewSpec::Trait);
  assert!(rt.view(Role::Get).is_const());
  assert_eq!(rt.view(Role::Mut).spec(), &ViewSpec::Trait);
  assert!(rt.view(Role::Mut).is_const());
  assert_eq!(rt.view(Role::Ref).spec(), &ViewSpec::AsRef);
}

#[test]
fn a_list_breaks_a_cycle() {
  let analysis = analyze(&[("schema.graphqlx", "type Tree { children: [Tree!]! }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let children = field_id(model, "^::app::Tree", "children");
  assert!(!tables.boxes().boxed(children));
  assert_eq!(
    ty_str(tables.field_type(children).unwrap().ty()),
    ty_str(&parse_quote!(::std::vec::Vec<super::app::Tree>))
  );
}

#[test]
fn the_drafts_one_of_boxes_its_back_edge() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Filter @oneOf { not: Filter  eq: String }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let not = field_id(model, "^::app::Filter", "not");
  let eq = field_id(model, "^::app::Filter", "eq");

  assert!(tables.boxes().boxed(not));
  assert!(!tables.boxes().boxed(eq));
  assert_eq!(
    ty_str(tables.field_type(not).unwrap().ty()),
    ty_str(&parse_quote!(::std::boxed::Box<super::app::Filter>))
  );
  assert_eq!(
    ty_str(tables.field_type(eq).unwrap().ty()),
    ty_str(&parse_quote!(::packvec::Utf8Bytes))
  );
}

#[test]
fn a_one_of_pair_boxes_one_variant() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input A @oneOf { b: B  x: Int }\ninput B @oneOf { a: A  y: Int }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let ab = field_id(model, "^::app::A", "b");
  let ba = field_id(model, "^::app::B", "a");

  assert!(!tables.boxes().boxed(ab));
  assert!(tables.boxes().boxed(ba));
  assert_eq!(
    ty_str(tables.field_type(ba).unwrap().ty()),
    ty_str(&parse_quote!(::std::boxed::Box<super::app::A>))
  );
}

#[test]
fn an_extern_generic_holds_its_arguments_by_value() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Wrapper<T> @extern(lang: \"rust\", type: \"crate::Wrapper\")\n\
     type R { w: Wrapper<R!>! }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let w = field_id(model, "^::app::R", "w");

  assert!(tables.boxes().boxed(w));
  assert_eq!(
    ty_str(tables.field_type(w).unwrap().ty()),
    ty_str(&parse_quote!(
      ::std::boxed::Box<crate::Wrapper<super::app::R>>
    ))
  );
}

struct OverrideNew {
  options: CodegenOptions,
}

impl Generator for OverrideNew {
  type Options = CodegenOptions;
  fn options(&self) -> &CodegenOptions {
    &self.options
  }
  fn rust_type(&self, _cx: &mut GenCx<'_, '_>, _at: Position<'_>) -> Option<RustType> {
    Some(RustType::new(parse_quote!(crate::Handle), Shape::Plain))
  }
}

struct OverrideSetTy {
  options: CodegenOptions,
}

impl Generator for OverrideSetTy {
  type Options = CodegenOptions;
  fn options(&self) -> &CodegenOptions {
    &self.options
  }
  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let mut rt = cx.default_rust_type(self, at)?;
    rt.set_ty(parse_quote!(crate::Handle));
    Some(rt)
  }
}

#[test]
fn a_route_or_an_overrides_type_has_no_edge() {
  // `@repr` on the cycle breaks the edge.
  let repr_analysis = analyze(&[(
    "schema.graphqlx",
    "type Node { next: Node @repr(lang: \"rust\", type: \"crate::Handle\") }\n",
  )]);
  let (tables, reported) = begin(&repr_analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  assert!(
    !tables
      .boxes()
      .boxed(field_id(repr_analysis.model(), "^::app::Node", "next"))
  );

  // `RustType::new` and `RustType::set_ty` are opaque to the recursion graph (PG6).
  let cycle = analyze(&[("schema.graphqlx", "type Node { next: Node }\n")]);
  let next = field_id(cycle.model(), "^::app::Node", "next");

  let (tables_new, reported_new) = begin_for(
    &OverrideNew {
      options: waive_query_root(),
    },
    &cycle,
  );
  assert!(reported_new.is_empty(), "{reported_new:#?}");
  assert!(!tables_new.boxes().boxed(next));

  let (tables_set, reported_set) = begin_for(
    &OverrideSetTy {
      options: waive_query_root(),
    },
    &cycle,
  );
  assert!(reported_set.is_empty(), "{reported_set:#?}");
  assert!(!tables_set.boxes().boxed(next));
}

#[test]
fn the_walk_is_iterative() {
  const N: usize = 2_000;
  let mut text = String::new();
  for i in 0..N {
    let next = (i + 1) % N;
    text.push_str(&format!("type T{i} {{ next: T{next}! }}\n"));
  }
  let analysis = analyze(&[("schema.graphqlx", &text)]);
  let options = waive_query_root();

  let boxed_count = std::thread::Builder::new()
    .name(String::from("recursion-walk"))
    .stack_size(256 * 1024)
    .spawn(move || {
      let (tables, reported) = begin(&analysis, &options);
      assert!(reported.is_empty(), "{reported:#?}");
      let model = analysis.model();
      let mut count = 0usize;
      for i in 0..N {
        let f = field_id(model, &format!("^::app::T{i}"), "next");
        if tables.boxes().boxed(f) {
          assert_eq!(
            i,
            N - 1,
            "only the back edge T{}_next should be boxed",
            N - 1
          );
          count += 1;
        }
      }
      count
    })
    .expect("spawn thread")
    .join()
    .expect("thread did not overflow stack");

  assert_eq!(boxed_count, 1);
}

#[test]
fn generic_schema_repr_and_heap_extern_do_not_add_unnecessary_boxes() {
  // Routing a generated `Wrapper<T>` via schema `@repr(for:)` to `Vec` breaks the cycle.
  let schema_repr = analyze(&[(
    "schema.graphqlx",
    "extend schema @repr(for: Wrapper, lang: \"rust\", type: \"::std::vec::Vec\")\n\
     type Wrapper<T> { item: T! }\n\
     type Node { children: Wrapper<Node!>! }\n",
  )]);
  let (tables, reported) = begin(&schema_repr, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  assert!(
    !tables
      .boxes()
      .boxed(field_id(schema_repr.model(), "^::app::Node", "children")),
    "Vec-routed Wrapper<Node!>! must not be wrapped in Box"
  );

  // Routed to a path that may hold its argument inline, the cycle needs a box.
  let inline = analyze(&[(
    "schema.graphqlx",
    "extend schema @repr(for: Wrapper, lang: \"rust\", type: \"crate::Inline\")\n\
     type Wrapper<T> { v: T! }\n\
     type Node { w: Wrapper<Node!>! }\n",
  )]);
  let (tables_inline, reported_inline) = begin(&inline, &waive_query_root());
  assert!(reported_inline.is_empty(), "{reported_inline:#?}");
  assert!(
    tables_inline
      .boxes()
      .boxed(field_id(inline.model(), "^::app::Node", "w")),
    "Wrapper<Node!>! routed to `crate::Inline` must be wrapped in Box"
  );

  // An `@extern` generic targeting `std::vec::Vec` likewise breaks the cycle without boxing.
  let extern_vec = analyze(&[(
    "schema.graphqlx",
    "scalar MyVec<T> @extern(lang: \"rust\", type: \"std::vec::Vec\")\n\
     type Node { children: MyVec<Node!>! }\n",
  )]);
  let (tables_ext, reported_ext) = begin(&extern_vec, &waive_query_root());
  assert!(reported_ext.is_empty(), "{reported_ext:#?}");
  assert!(
    !tables_ext
      .boxes()
      .boxed(field_id(extern_vec.model(), "^::app::Node", "children")),
    "@extern std::vec::Vec must not be wrapped in Box"
  );
}

/// Types, and of their fields the ones that are boxed and the ones that are not, each a type's name
/// and a field's.
struct Row(
  &'static str,
  &'static [(&'static str, &'static str)],
  &'static [(&'static str, &'static str)],
);

#[test]
fn each_field_that_can_hold_its_owner_through_an_interface_is_boxed() {
  let rows = &[
    Row(
      "type A implements N { id: ID!  f: N  g: N }",
      &[("A", "f"), ("A", "g")],
      &[],
    ),
    Row(
      "type A implements N { id: ID!  b: B! }\ntype B { n: N! }",
      &[("B", "n")],
      &[("A", "b")],
    ),
    Row(
      "type A implements N { id: ID!  b: B }\ntype B { a: A!  n: N }",
      &[("B", "a"), ("B", "n")],
      &[("A", "b")],
    ),
    Row(
      "type A implements N { id: ID!  w: Wrap<N!> }\ntype Wrap<T> { v: T! }",
      &[("A", "w")],
      &[("Wrap", "v")],
    ),
    Row(
      "type A implements N { id: ID!  f: [N!]! }\ntype C { n: N! }",
      &[],
      &[("A", "f"), ("C", "n")],
    ),
    Row(
      "union U = A | B\ntype A { u: U }\ntype B { n: Int }",
      &[("A", "u")],
      &[("B", "n")],
    ),
    Row(
      "union U = A\ntype A { b: B! }\ntype B { u: U!  v: U! }",
      &[("B", "u"), ("B", "v")],
      &[("A", "b")],
    ),
    Row("union E<X> = X\ntype A { e: E<A> }", &[("A", "e")], &[]),
    Row("union U = A\ntype A { us: [U!]! }", &[], &[("A", "us")]),
    // The control of the unions that are refused: the parameter is in a box.
    Row(
      "type Opt<T> { v: T @heap }\nunion U = Opt<U>",
      &[],
      &[("Opt", "v")],
    ),
    Row(
      "union U = A\ntype A implements N { id: ID!  n: N  u: U }",
      &[("A", "n"), ("A", "u")],
      &[],
    ),
  ];
  let instances = &[
    Row(
      "type A implements S<Int> { v: Int  s: S<Int> }",
      &[("A", "s")],
      &[],
    ),
    Row(
      "type A implements S<Int> { v: Int  s: S<Int!> }\ntype B implements S<Int!> { v: Int!  a: A }",
      &[("A", "s")],
      &[("B", "a")],
    ),
    // One node for an interface: `SI32NonNullValue` holds no `A`.
    Row(
      "type A implements S<Int> { v: Int  s: S<Int!> }\ntype B implements S<Int!> { v: Int! }",
      &[("A", "s")],
      &[],
    ),
    Row(
      "type A implements S<Int> { v: Int  all: [S<Int>!]! }",
      &[],
      &[("A", "all")],
    ),
  ];
  for Row(types, boxed, unboxed) in rows.iter().chain(instances) {
    let text = format!("interface N {{ id: ID! }}\ninterface S<T> {{ v: T }}\n{types}\n");
    let analysis = analyze(&[("schema.graphqlx", &text)]);
    let (tables, reported) = begin(&analysis, &waive_query_root());
    assert!(reported.is_empty(), "{types}: {reported:#?}");
    for (fields, expected) in [(boxed, true), (unboxed, false)] {
      for (owner, name) in *fields {
        let field = field_id(analysis.model(), &format!("^::app::{owner}"), name);
        assert_eq!(
          tables.boxes().boxed(field),
          expected,
          "{types}: {owner}.{name}"
        );
      }
    }
  }
}
