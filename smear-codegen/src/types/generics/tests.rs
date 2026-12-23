use core::cell::RefCell;

use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, Model, Namespace, schema};
use syn::{FnArg, GenericParam, ImplItem, ImplItemFn, Item, ItemEnum, ItemStruct, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  Base, CodegenOptions, DiagnosticKind, GenCx, Generator, Items, Plan, Role, RoleView, Shape,
  kinds::enumeration::ORDERED_DOC,
  test_support::{
    analyze, analyze_all, analyze_with_base, begin, generate, generate_with, run_with, stating,
  },
};
use vitrina_codegen::ViewSpec;

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn generate_parsed(text: &str) -> syn::File {
  let analysis = analyze(&[("schema.graphqlx", text)]);
  let output = generate(&analysis, &waive_query_root());
  let file = output
    .file()
    .unwrap_or_else(|| panic!("expected file, got {:#?}", output.diagnostics()));
  syn::parse_file(file).expect("generated Rust parses")
}

fn app_items(file: &syn::File) -> &[Item] {
  file
    .items
    .iter()
    .find_map(|item| match item {
      Item::Mod(m) if m.ident == "app" => m.content.as_ref().map(|(_, items)| items.as_slice()),
      _ => None,
    })
    .expect("`pub mod app`")
}

fn find_struct<'a>(items: &'a [Item], name: &str) -> &'a ItemStruct {
  items
    .iter()
    .find_map(|item| match item {
      Item::Struct(s) if s.ident == name => Some(s),
      _ => None,
    })
    .unwrap_or_else(|| panic!("struct `{name}` not found"))
}

fn find_enum<'a>(items: &'a [Item], name: &str) -> &'a ItemEnum {
  items
    .iter()
    .find_map(|item| match item {
      Item::Enum(e) if e.ident == name => Some(e),
      _ => None,
    })
    .unwrap_or_else(|| panic!("enum `{name}` not found"))
}

fn struct_fields(s: &ItemStruct) -> Vec<(String, String)> {
  let syn::Fields::Named(named) = &s.fields else {
    panic!("expected named fields on `{}`", s.ident);
  };
  named
    .named
    .iter()
    .map(|f| {
      (
        f.ident.as_ref().unwrap().to_string(),
        f.ty.to_token_stream().to_string().replace(' ', ""),
      )
    })
    .collect()
}

fn inherent_fns<'a>(items: &'a [Item], name: &str) -> Vec<&'a ImplItemFn> {
  items
    .iter()
    .filter_map(|item| match item {
      Item::Impl(imp)
        if imp.trait_.is_none() && imp.self_ty.to_token_stream().to_string().starts_with(name) =>
      {
        Some(imp.items.iter().filter_map(|m| match m {
          ImplItem::Fn(f) => Some(f),
          _ => None,
        }))
      }
      _ => None,
    })
    .flatten()
    .collect()
}

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no `{canonical}`"))
}

fn compact_ty(ty: &syn::Type) -> String {
  ty.to_token_stream().to_string().replace(' ', "")
}

#[test]
fn a_field_written_t_is_t_and_t_bang_is_the_projection() {
  let file = generate_parsed("type Page<T> { first: T!  maybe: T  items: [T]! }\n");
  let page = find_struct(app_items(&file), "Page");
  let [GenericParam::Type(tp)] = page.generics.params.iter().collect::<Vec<_>>().as_slice() else {
    panic!("expected one type param: {:#?}", page.generics);
  };
  assert_eq!(tp.ident, "T");
  assert_eq!(
    tp.bounds.to_token_stream().to_string().replace(' ', ""),
    "::vitrina::Nullness<super::Scope>"
  );
  assert_eq!(
    struct_fields(page),
    [
      (String::from("first"), String::from("T::NonNull")),
      (String::from("maybe"), String::from("T")),
      (String::from("items"), String::from("::std::vec::Vec<T>")),
      (
        String::from("__phantom"),
        String::from("::core::marker::PhantomData<fn()->(T,T::NonNull)>")
      ),
    ]
  );
}

#[test]
fn the_projection_is_never_qualified() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Page<T> { first: T!  maybe: T  items: [T!]! }\n\
     type Wrap<T> { value: T }\n\
     type Outer<U> { p: Page<U>  w: Wrap<U!> }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  let text = output.file().expect("generated file");
  assert!(
    !text.contains("as ::vitrina::Nullness"),
    "projection must never be qualified:\n{text}"
  );
}

#[test]
fn bounds_propagate_through_occurrences() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Page<T> { first: T!  maybe: T }\n\
     type Wrap<T> { value: T }\n\
     type OuterA<U> { p: Page<U> }\n\
     type OuterB<U> { w: Wrap<U!>  u: U }\n\
     type Unbounded<U> { w: Wrap<U> }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::Page")),
    &[0]
  );
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::Wrap")),
    &[] as &[u32]
  );
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::OuterA")),
    &[0]
  );
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::OuterB")),
    &[0]
  );
  assert_eq!(
    tables
      .generics()
      .bounded(def_id(model, "^::app::Unbounded")),
    &[] as &[u32]
  );
}

#[test]
fn a_list_of_a_parameter_bounds_nothing() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Page<T> { first: T!  maybe: T }\n\
     type Listed<P> { p: Page<[P]!>  xs: [P]! }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::Listed")),
    &[] as &[u32]
  );
}

#[test]
fn a_collections_key_parameter_is_read_non_null() {
  for (more, bounded, key) in [("", false, "K"), ("  k: K", true, "K::NonNull")] {
    let file = generate_parsed(&format!(
      "type Index<K, V> where K: MapKey {{ m: HashMap<K, V>!{more} }}\n"
    ));
    let index = find_struct(app_items(&file), "Index");
    let bounds: Vec<bool> = index
      .generics
      .params
      .iter()
      .map(|param| match param {
        GenericParam::Type(param) => !param.bounds.is_empty(),
        _ => panic!("expected a type parameter"),
      })
      .collect();
    assert_eq!(bounds, [bounded, false], "{more}");
    let fields = struct_fields(index);
    assert_eq!(
      fields[0],
      (
        String::from("m"),
        format!("::std::collections::HashMap<{key},V>")
      )
    );
    let held = if bounded { "K,V,K::NonNull" } else { "K,V" };
    assert_eq!(
      fields.last().expect("the marker"),
      &(
        String::from("__phantom"),
        format!("::core::marker::PhantomData<fn()->({held})>")
      )
    );
  }
}

#[test]
fn an_argument_keeps_its_nullness() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type User { id: ID }\n\
     type Page<T> { first: T!  maybe: T }\n\
     type Query { a: Page<User>!  b: Page<User!>! }\n",
  )]);
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let query = model.def(def_id(model, "^::app::Query"));
  let field = |name: &str| {
    let id = query
      .fields()
      .into_iter()
      .find(|&m| model.member(m).name() == name)
      .unwrap();
    compact_ty(tables.field_type(id).unwrap().ty())
  };
  assert_eq!(
    field("a"),
    compact_ty(&parse_quote!(
      super::app::Page<::core::option::Option<super::app::User>>
    ))
  );
  assert_eq!(
    field("b"),
    compact_ty(&parse_quote!(super::app::Page<super::app::User>))
  );
}

#[test]
fn defaults_are_emitted_as_a_suffix() {
  let file = generate_parsed(
    "type P<T = [U], U = Int> { x: T }\n\
     type Q<A = Int, B = [C], C = Int> { a: A  b: B }\n\
     type S<A = C, B = S<Int, Int>, C = B> { a: A  b: B  c: C }\n",
  );
  let items = app_items(&file);

  let defaults_of = |name: &str| -> Vec<(String, Option<String>)> {
    find_struct(items, name)
      .generics
      .params
      .iter()
      .map(|p| match p {
        GenericParam::Type(tp) => (
          tp.ident.to_string(),
          tp.default.as_ref().map(|(_, ty)| compact_ty(ty)),
        ),
        _ => panic!("expected type param"),
      })
      .collect()
  };

  assert_eq!(
    defaults_of("P"),
    [
      (String::from("T"), None),
      (
        String::from("U"),
        Some(String::from(
          "::core::option::Option<::core::primitive::i32>"
        ))
      ),
    ]
  );
  assert_eq!(
    defaults_of("Q"),
    [
      (String::from("A"), None),
      (String::from("B"), None),
      (
        String::from("C"),
        Some(String::from(
          "::core::option::Option<::core::primitive::i32>"
        ))
      ),
    ]
  );
  let s_defs = defaults_of("S");
  assert_eq!(s_defs[0], (String::from("A"), None));
  assert!(
    s_defs[1]
      .1
      .as_deref()
      .is_some_and(|d| d.contains("super::app::S<"))
  );
  assert_eq!(s_defs[2], (String::from("C"), Some(String::from("B"))));
}

#[test]
fn a_parameter_no_field_holds_is_used_by_the_marker() {
  let file = generate_parsed(
    "input Empty<T> { n: Int }\n\
     type Q<A> { f(a: A): Int }\n",
  );
  let items = app_items(&file);
  assert_eq!(
    struct_fields(find_struct(items, "Empty")),
    [
      (
        String::from("n"),
        String::from("::core::option::Option<::core::primitive::i32>")
      ),
      (
        String::from("__phantom"),
        String::from("::core::marker::PhantomData<fn()->(T,)>")
      ),
    ]
  );
  assert_eq!(
    struct_fields(find_struct(items, "Q")),
    [
      (
        String::from("f"),
        String::from("::core::option::Option<::core::primitive::i32>")
      ),
      (
        String::from("__phantom"),
        String::from("::core::marker::PhantomData<fn()->(A,)>")
      ),
    ]
  );
}

#[test]
fn a_generic_one_of_holds_what_is_never_null() {
  let nullness = "::vitrina::Nullness<super::Scope>";
  for (fields, bound, held) in [
    ("x: T", "", "(T)"),
    ("x: T  xs: [T]", nullness, "(T::NonNull)"),
  ] {
    let file = generate_parsed(&format!("input Choice<T> @oneOf {{ {fields} }}\n"));
    let choice = find_enum(app_items(&file), "Choice");
    let [GenericParam::Type(tp)] = choice.generics.params.iter().collect::<Vec<_>>()[..] else {
      panic!("expected one type param");
    };
    assert_eq!(tp.ident, "T");
    assert_eq!(
      tp.bounds.to_token_stream().to_string().replace(' ', ""),
      bound
    );
    assert_eq!(choice.variants[0].ident, "X");
    assert_eq!(
      choice.variants[0]
        .fields
        .to_token_stream()
        .to_string()
        .replace(' ', ""),
      held
    );
  }
}

#[test]
fn a_generic_value_enum_that_cannot_use_a_parameter_is_unsupported() {
  let analysis = analyze(&[("schema.graphqlx", "input C<T, U> @oneOf { x: T }\n")]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "{:#?}",
    output.diagnostics()
  );

  // Also refuse when a bounded parameter's projection is named by no variant payload. One that is
  // the non-null type itself has none to name.
  let wrap = "input WrapChoice<U> @oneOf { page: Page<U> }\n";
  let analysis = analyze(&[(
    "schema.graphqlx",
    &format!("input Page<T> {{ first: T!  maybe: T }}\n{wrap}"),
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "{:#?}",
    output.diagnostics()
  );
  let file = generate_parsed(&format!("input Page<T> {{ first: T! }}\n{wrap}"));
  let choice = find_enum(app_items(&file), "WrapChoice");
  assert!(
    !choice
      .generics
      .to_token_stream()
      .to_string()
      .contains("Nullness")
  );
  assert_eq!(
    choice.variants[0]
      .fields
      .to_token_stream()
      .to_string()
      .replace(' ', ""),
    "(super::app::Page<U>)"
  );
}

#[test]
fn held_by_value_is_a_least_fixed_point() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Tree<T> { v: T!  children: [Tree<T!>!]! }\n\
     type Pair<T> { a: T }\n\
     type R { p: Pair<R!>! }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  let tree = model.def(def_id(model, "^::app::Tree"));
  let children = tree
    .fields()
    .into_iter()
    .find(|&id| model.member(id).name() == "children")
    .unwrap();
  assert!(
    !tables.boxes().boxed(children),
    "Tree.children must not be boxed"
  );

  let r = model.def(def_id(model, "^::app::R"));
  let p = r
    .fields()
    .into_iter()
    .find(|&id| model.member(id).name() == "p")
    .unwrap();
  assert!(tables.boxes().boxed(p), "R.p must be boxed through Pair::a");
  assert_eq!(
    compact_ty(tables.field_type(p).unwrap().ty()),
    compact_ty(&parse_quote!(
      ::std::boxed::Box<super::app::Pair<super::app::R>>
    ))
  );
}

#[test]
fn views_of_a_parameter_are_by_ref_and_plain() {
  let analysis = analyze(&[("schema.graphqlx", "type Page<T> { first: T!  maybe: T }\n")]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let page = model.def(def_id(model, "^::app::Page"));
  for field_id in page.fields() {
    let rt = tables.field_type(field_id).unwrap();
    assert_eq!(rt.shape(), &Shape::Plain);
    for role in [Role::Get, Role::Mut, Role::Ref, Role::RefMut] {
      assert_eq!(rt.view(role), &RoleView::new(ViewSpec::ByRef, true));
    }
  }

  let file = generate_parsed("type Page<T> { first: T!  maybe: T }\n");
  let fns = inherent_fns(app_items(&file), "Page");
  let find = |name: &str| {
    fns
      .iter()
      .find(|f| f.sig.ident == name)
      .unwrap_or_else(|| panic!("missing `{name}`"))
  };
  let maybe = find("maybe");
  assert!(maybe.sig.constness.is_some());
  assert_eq!(
    maybe
      .sig
      .output
      .to_token_stream()
      .to_string()
      .replace(' ', ""),
    "->&T"
  );
  for name in ["clear_maybe", "without_maybe", "take_maybe"] {
    let f = find(name);
    let wc = f
      .sig
      .generics
      .where_clause
      .as_ref()
      .map(|w| w.to_token_stream().to_string())
      .unwrap_or_default();
    assert!(wc.contains("Default"), "`{name}` must bound Default: {wc}");
  }
}

#[test]
fn a_bare_t_field_is_always_a_parameter_of_new() {
  let file = generate_parsed("input Boxed<T> { value: T  opt: Int }\n");
  let fns = inherent_fns(app_items(&file), "Boxed");
  let new = fns.iter().find(|f| f.sig.ident == "new").expect("new");
  let params: Vec<_> = new
    .sig
    .inputs
    .iter()
    .filter_map(|arg| match arg {
      FnArg::Typed(pat) => Some(pat.pat.to_token_stream().to_string()),
      FnArg::Receiver(_) => None,
    })
    .collect();
  assert_eq!(params, ["value"]);
}

#[test]
fn a_parameter_named_like_a_field_or_its_item_collides() {
  let analysis_field = analyze(&[("schema.graphqlx", "type Page<value> { value: value }\n")]);
  let (_, reported) = begin(&analysis_field, &waive_query_root());
  assert!(
    reported
      .iter()
      .any(|d| d.code() == DiagnosticKind::NameCollision.code()),
    "{reported:#?}"
  );

  let analysis_item = analyze(&[("schema.graphqlx", "type Page<Page> { value: Page }\n")]);
  let (_, reported) = begin(&analysis_item, &waive_query_root());
  assert!(
    reported
      .iter()
      .any(|d| d.code() == DiagnosticKind::NameCollision.code()),
    "{reported:#?}"
  );
}

#[test]
fn a_lowercase_parameter_takes_the_camel_allow() {
  let file = generate_parsed("type Page<t> { a: t }\n");
  let page = find_struct(app_items(&file), "Page");
  assert!(
    page.attrs.iter().any(|a| a
      .to_token_stream()
      .to_string()
      .contains("non_camel_case_types")),
    "{:#?}",
    page.attrs
  );
}

#[test]
fn a_btree_key_through_a_parameter_orders_the_enum() {
  let file = generate_parsed(
    "enum Color { RED  BLUE }\n\
     type Ranked<K> where K: MapKey { m: BTreeMap<K, Int>! }\n\
     type Query { r: Ranked<Color>! }\n",
  );
  let color = find_enum(app_items(&file), "Color");
  let text = color.to_token_stream().to_string();
  assert!(text.contains("PartialOrd"), "{text}");
  assert!(text.contains("Ord"), "{text}");
  assert!(text.contains(ORDERED_DOC), "{text}");
}

#[test]
fn a_bound_of_a_marker_with_parameters_is_unsupported_and_map_key_is_dropped() {
  // `where K: MapKey` is dropped cleanly.
  let file = generate_parsed("type MapBox<K, V> where K: MapKey { m: HashMap<K, V>! }\n");
  let map_box = find_struct(app_items(&file), "MapBox");
  assert!(map_box.generics.where_clause.is_none());

  // A marker with type parameters has no trait yet.
  let analysis = analyze(&[(
    "schema.graphqlx",
    "interface Tag<X> @marker\n\
     type Held<T> where T: Tag<Int> { item: T }\n",
  )]);
  let output = generate(&analysis, &waive_query_root());
  assert!(output.file().is_none());
  assert!(
    output
      .diagnostics()
      .iter()
      .any(|d| d.code() == DiagnosticKind::Unsupported.code()),
    "{:#?}",
    output.diagnostics()
  );
}

struct InspectBounded {
  options: CodegenOptions,
  seen: RefCell<Vec<(String, Vec<u32>)>>,
}

impl Generator for InspectBounded {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.options
  }

  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    self
      .seen
      .borrow_mut()
      .push((def.name().to_owned(), cx.bounded(def.id()).to_vec()));
    Items::new()
  }
}

#[test]
fn gencx_answers_the_bounded_parameters() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Page<T> { first: T!  maybe: T }\n\
     type Wrap<T> { value: T }\n",
  )]);
  let inspector = InspectBounded {
    options: waive_query_root(),
    seen: RefCell::new(Vec::new()),
  };
  let output = generate_with(&inspector, &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  assert_eq!(
    *inspector.seen.borrow(),
    [
      (String::from("Page"), vec![0]),
      (String::from("Wrap"), vec![]),
    ]
  );
}

#[test]
fn schema_generic_route_does_not_leak_replaced_bounds_or_btree_keys() {
  // `Wrapped<A>` bounds `A` in its schema definition, but `@repr(for: Wrapped, type: "::std::vec::Vec")`
  // replaces `Wrapped<P>` with `Vec<P>`, so `Pick<P> @oneOf` must NOT inherit `Wrapped`'s bound.
  let file = generate_parsed(
    "input Wrapped<A> { x: A! }\n\
     extend schema @repr(for: Wrapped, lang: \"rust\", type: \"::std::vec::Vec\")\n\
     input Pick<P> @oneOf { w: Wrapped<P> }\n\
     type Query { ok: Int }\n",
  );
  let pick = find_enum(app_items(&file), "Pick");
  let [GenericParam::Type(tp)] = pick.generics.params.iter().collect::<Vec<_>>().as_slice() else {
    panic!("expected one type param");
  };
  assert!(
    tp.bounds.is_empty(),
    "Pick<P> must not inherit Wrapped's bound: {:?}",
    tp.bounds
  );

  // Sibling: a B-tree-keyed generic replaced with `Vec` must not mark enums passed to it as `Ord`.
  let btree_file = generate_parsed(
    "enum Color { RED }\n\
     type BTreeWrapped<K> where K: MapKey { m: BTreeSet<K>! }\n\
     extend schema @repr(for: BTreeWrapped, lang: \"rust\", type: \"::std::vec::Vec\")\n\
     type Holder<P> where P: MapKey { w: BTreeWrapped<P>! }\n\
     type Query { a: BTreeWrapped<Color>!  b: Holder<Color>! }\n",
  );
  let color = find_enum(app_items(&btree_file), "Color");
  let color_text = color.to_token_stream().to_string();
  assert!(
    !color_text.contains("Ord"),
    "routed-away BTreeWrapped must not order Color: {color_text}"
  );
}

#[test]
fn reverse_order_generic_chain_converges_in_linear_time() {
  const N: usize = 500;
  let mut schema = String::new();
  for i in 0..N - 1 {
    schema.push_str(&format!("type A{i}<T> {{ x: A{}<T> }}\n", i + 1));
  }
  schema.push_str(&format!("type A{}<T> {{ x: T!  y: T }}\n", N - 1));

  let analysis = analyze(&[("schema.graphqlx", &schema)]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let first = def_id(model, "^::app::A0");
  let last = def_id(model, &format!("^::app::A{}", N - 1));
  assert_eq!(tables.generics().bounded(first), &[0]);
  assert_eq!(tables.generics().bounded(last), &[0]);
  assert!(tables.generics().held_by_value(first, 0));
  assert!(tables.generics().held_by_value(last, 0));
}

#[test]
fn projected_generic_defaults_qualify_nullness_and_keep_field_shorthand() {
  let file = generate_parsed(
    "type Duo<T, U = T!, V = [T!]!> {\n\
       a: T!\n\
       b: U\n\
       c: V\n\
       d: T\n\
     }\n",
  );
  let duo = find_struct(app_items(&file), "Duo");
  let params: Vec<_> = duo
    .generics
    .params
    .iter()
    .map(|p| match p {
      GenericParam::Type(tp) => (
        tp.ident.to_string(),
        tp.bounds.to_token_stream().to_string().replace(' ', ""),
        tp.default
          .as_ref()
          .map(|(_, ty)| ty.to_token_stream().to_string().replace(' ', "")),
      ),
      _ => panic!("expected type param"),
    })
    .collect();
  assert_eq!(
    params,
    [
      (
        String::from("T"),
        String::from("::vitrina::Nullness<super::Scope>"),
        None,
      ),
      (
        String::from("U"),
        String::new(),
        Some(String::from(
          "<Tas::vitrina::Nullness<super::Scope>>::NonNull"
        )),
      ),
      (
        String::from("V"),
        String::new(),
        Some(String::from(
          "::std::vec::Vec<<Tas::vitrina::Nullness<super::Scope>>::NonNull>"
        )),
      ),
    ]
  );

  // Fields and `__phantom` keep unqualified `T::NonNull` shorthand for derives.
  assert_eq!(
    struct_fields(duo),
    [
      (String::from("a"), String::from("T::NonNull")),
      (String::from("b"), String::from("U")),
      (String::from("c"), String::from("V")),
      (String::from("d"), String::from("T")),
      (
        String::from("__phantom"),
        String::from("::core::marker::PhantomData<fn()->(T,U,V,T::NonNull)>"),
      ),
    ]
  );
}

#[test]
fn a_presence_written_as_a_bare_parameter_needs_a_nullable_argument() {
  const D: &str = "input D<T> { x: T @rust(presence: true) }";
  let generated = |schema: &str| {
    let options = waive_query_root();
    let text = format!("use ^::codegen::rust\n{schema}\n");
    let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &options);
    (generate(&analysis, &options), text)
  };

  for schema in [
    format!("{D}  input H {{ d: D<Int> }}"),
    format!("{D}  input H {{ d: D<[Int!]> }}"),
    format!("{D}  input W<P> {{ d: D<P> }}  input H {{ w: W<Int> }}"),
    // A route's definition is not the generated item, which alone holds a `Presence`.
    format!(
      "{D}  type Query {{ ok: Int }}  \
       extend schema @repr(for: D, lang: \"rust\", type: \"crate::D\")  \
       input H {{ d: D<Int!> }}"
    ),
  ] {
    let (output, _) = generated(&schema);
    assert!(
      output.file().is_some(),
      "{schema}: {:#?}",
      output.diagnostics()
    );
  }

  // Each schema, what is written up to the place the report stands at, and the field it names.
  let default = "input D<T, U = T> { x: U @rust(presence: true) }";
  let object = "input D<T> @rust(presence: true) { eq: T  all: [T!]  n: T! }";
  for (schema, before, field) in [
    (format!("{D}  input H {{ d: D<Int!> }}"), "H { d: D<", "x"),
    (
      format!("{D}  input W<P> {{ d: D<P> }}  input H {{ w: W<Int!> }}"),
      "w: W<",
      "x",
    ),
    (
      format!("{D}  input W<P> {{ d: D<P!> }}  input H {{ w: W<Int> }}"),
      "d: D<",
      "x",
    ),
    (
      format!("{D}  input W<P = D<Int!>> {{ p: P }}"),
      "W<P = D<",
      "x",
    ),
    // The argument that is refused is a filled default, so the whole occurrence is named.
    (
      format!("{default}  input H {{ d: D<Int!> }}"),
      "H { d: ",
      "x",
    ),
    (
      format!("{default}  input W<P> {{ d: D<P> }}  input H {{ w: W<Int!> }}"),
      "w: W<",
      "x",
    ),
    (
      format!("{object}  input H {{ d: D<Int!> }}"),
      "H { d: D<",
      "eq",
    ),
  ] {
    let (output, text) = generated(&schema);
    assert!(output.file().is_none(), "{schema}");
    let reported: Vec<_> = output.diagnostics().iter().collect();
    assert_eq!(reported.len(), 1, "{schema}: {reported:#?}");
    let report = reported[0];
    assert_eq!(
      report.code(),
      DiagnosticKind::Unsupported.code(),
      "{schema}"
    );
    let at = text.find(before).expect("in the schema") + before.len();
    let start = |location: tokora::diagnostic::Location| location.span().map(|span| span.start());
    assert_eq!(start(report.primary()), Some(at), "{schema}: {report:#?}");
    assert_eq!(report.labels(), 1, "{schema}");
    let label = report.label(0).expect("one label");
    let named = start(label.location()).expect("a place in the schema");
    assert!(
      text[named..].starts_with(&format!("{field}: ")),
      "{schema}: {report:#?}"
    );
    assert!(
      report
        .to_string()
        .starts_with(&format!("`D` tells an absent `{field}` from a null one")),
      "{schema}: {report:#?}"
    );
  }
}

/// How a definition reads a parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Form {
  /// Only as `T!`.
  Plain,
  /// Only as it stands, or not at all.
  AsItStands,
  /// Both ways.
  Both,
}

/// A definition, and how it reads each of some parameters: a definition's name, the parameter's
/// index and its form.
struct Row(&'static str, &'static [(&'static str, u32, Form)]);

#[test]
fn what_a_definition_reads() {
  use Form::{AsItStands, Both, Plain};

  let rows = &[
    Row("input X<T> { a: T! }", &[("X", 0, Plain)]),
    Row("input X<T> { a: [T!] }", &[("X", 0, Plain)]),
    Row("input X<T> @oneOf { a: T  b: Int }", &[("X", 0, Plain)]),
    Row("input X<T> { a: Equal<T> }", &[("X", 0, Plain)]),
    Row("input X<T> { a: Slot<T!> }", &[("X", 0, Plain)]),
    Row(
      "input X<T> where T: MapKey { m: HashMap<T, Int>! }",
      &[("X", 0, Plain)],
    ),
    Row(
      "input X<T> @rust(presence: true) { eq: T  all: [T!] }",
      &[("X", 0, Plain)],
    ),
    Row("input X<T> { a: T }", &[("X", 0, AsItStands)]),
    Row("input X<T> { a: [T]! }", &[("X", 0, AsItStands)]),
    Row("input X<T> { a: Slot<T> }", &[("X", 0, AsItStands)]),
    Row("input X<T> { a: Equal<[T]> }", &[("X", 0, AsItStands)]),
    Row(
      "input X<T> { m: HashMap<String, T>! }",
      &[("X", 0, AsItStands)],
    ),
    Row("input X<T> { n: Int }", &[("X", 0, AsItStands)]),
    Row("input X<T> { a: T!  b: T }", &[("X", 0, Both)]),
    Row("input X<T> { a: Equal<T>  b: T }", &[("X", 0, Both)]),
    Row("input X<T> { a: Unread<T>  b: T! }", &[("X", 0, Both)]),
    Row("input X<T> { a: Pair<T> }", &[("X", 0, Both)]),
    Row("input X<T> { a: Pair<T!> }", &[("X", 0, Both)]),
    Row(
      "input X<T> { a: T!  n: Int @repr(lang: \"rust\", type: \"::std::vec::Vec<T::NonNull>\") }",
      &[("X", 0, Both)],
    ),
    Row(
      "input X<T> { a: T!  n: Int @repr(lang: \"rust\", type: \"::std::vec::Vec<T>\") }",
      &[("X", 0, Both)],
    ),
    Row(
      "input X<T> { a: [T!]! @rust(default: \"::std::vec::Vec::<T::NonNull>::new()\") }",
      &[("X", 0, Both)],
    ),
    Row(
      "input X<T> { n: Int @repr(lang: \"rust\", type: \"::std::vec::Vec<T>\") }",
      &[("X", 0, AsItStands)],
    ),
    Row(
      "input X<T> { b: Y<T>  v: T! }\ninput Y<T> { a: X<T> }",
      &[("X", 0, Plain), ("Y", 0, Plain)],
    ),
    Row(
      "input X<A, B = A> { a: A!  b: B! }",
      &[("X", 0, Plain), ("X", 1, Plain)],
    ),
    Row(
      "input X<A, B = A> { a: A!  b: B }",
      &[("X", 0, Both), ("X", 1, AsItStands)],
    ),
    Row("type A { n: Int }\nunion X<T> = T | A", &[("X", 0, Plain)]),
    Row(
      "type Held<T> { v: T }\nunion X<T> = T | Held<T>",
      &[("X", 0, Both)],
    ),
    Row(
      "type Two<T> { a: T!  b: T }\nunion X<T> = Two<T>",
      &[("X", 0, Both)],
    ),
    Row(
      "type Held<T> { v: T }\nunion X<T> = Held<T>",
      &[("X", 0, AsItStands)],
    ),
  ];
  for Row(definition, expected) in rows {
    let analysis = analyze_all(&[(
      "app",
      &format!(
        "use ^::codegen::rust\n\
         input Equal<T> {{ eq: T!  any: [T!] }}\n\
         input Slot<T> {{ value: T }}\n\
         input Pair<T> {{ a: T!  b: T }}\n\
         input Unread<T> {{ n: Int }}\n\
         {definition}\n"
      ),
    )]);
    let (tables, reported) = begin(&analysis, &stating(&[("app", "::app_items")]));
    assert!(reported.is_empty(), "{definition}: {reported:#?}");
    let generics = tables.generics();
    for &(name, index, form) in expected.iter() {
      let def = def_id(analysis.model(), &format!("^::app::{name}"));
      let found = match (
        generics.is_plain(def, index),
        generics.is_read_both_ways(def, index),
      ) {
        (true, false) => Plain,
        (false, false) => AsItStands,
        (false, true) => Both,
        (true, true) => panic!("{definition}: `{name}` has two answers"),
      };
      assert_eq!(found, form, "{definition}: {name}, {index}");
    }
  }
}

/// The bounds and the default of the one type parameter of `item`, as they are printed.
fn only_param(item: &ItemStruct) -> (String, String) {
  let [GenericParam::Type(param)] = item.generics.params.iter().collect::<Vec<_>>()[..] else {
    panic!("not one type parameter: {:#?}", item.generics);
  };
  (
    param.bounds.to_token_stream().to_string().replace(' ', ""),
    param
      .default
      .as_ref()
      .map(|(_, ty)| compact_ty(ty))
      .unwrap_or_default(),
  )
}

#[test]
fn every_tree_writes_plain_parameters() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "input Equal<T> { eq: T!  any: [T!] }\n\
     input Pair<T> { a: T!  b: T }\n\
     input Holds<P> { p: Pair<P!> }\n\
     input Range<T = Int> { max: T! }\n\
     input Use { e: Equal<String>! }\n",
  )]);
  let at = || {
    let mut plan = Plan::new(&analysis);
    plan.at(parse_quote!(crate::rows));
    plan
  };
  let stated = stating(&[("app", "::app_items")]);
  let nullness = "::vitrina::Nullness<super::Scope>";
  let field = |name: &str, ty: &str| (String::from(name), String::from(ty));
  for (options, plan) in [
    (stated, Plan::new(&analysis)),
    (waive_query_root(), at()),
    (waive_query_root(), Plan::new(&analysis)),
  ] {
    let output = run_with(&Base::new(options), plan, &[], &analysis);
    let text = output
      .file()
      .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
    let file = syn::parse_file(text).expect("the file parses");
    let items = app_items(&file);

    let equal = find_struct(items, "Equal");
    let range = find_struct(items, "Range");
    let uses = struct_fields(find_struct(items, "Use"));
    assert_eq!(only_param(equal), (String::new(), String::new()));
    assert_eq!(
      struct_fields(equal),
      [
        field("eq", "T"),
        field("any", "::core::option::Option<::std::vec::Vec<T>>"),
        field("__phantom", "::core::marker::PhantomData<fn()->(T,)>"),
      ]
    );
    assert_eq!(only_param(range).1, "::core::primitive::i32");
    assert_eq!(uses[0].1, "super::app::Equal<::packvec::Utf8Bytes>");
    assert!(!text.contains("for ::packvec::Utf8Bytes"), "{text}");

    let pair = find_struct(items, "Pair");
    assert_eq!(only_param(pair).0, nullness);
    assert_eq!(struct_fields(pair)[0].1, "T::NonNull");
    let holds = find_struct(items, "Holds");
    assert_eq!(only_param(holds).0, nullness);
    assert_eq!(
      struct_fields(holds)[0].1,
      "::core::option::Option<super::app::Pair<P::NonNull>>"
    );
  }
}

/// The items `ops` holds for the tests of its consumers.
const OPS: &str = "input Equal<T> { eq: T!  any: [T!] }\n\
                   input Slot<T> { value: T }\n\
                   input Pair<T> { a: T!  b: T }\n\
                   input Page<T> { items: [T!]!  first: Slot<T!> }\n";

#[test]
fn an_argument_takes_the_form_the_item_reads() {
  let analysis = analyze_all(&[
    (
      "app",
      "input Filter {\n\
         a: ^::ops::Equal<String>!\n\
         b: ^::ops::Equal<String!>!\n\
         c: ^::ops::Slot<String>!\n\
         d: ^::ops::Slot<String!>!\n\
         e: ^::ops::Equal<[Int]>!\n\
       }\n\
       input Wrap<P> { eq: ^::ops::Equal<P>!  p: P }\n\
       input Keep<P> { slot: ^::ops::Slot<P>! }\n",
    ),
    ("ops", OPS),
  ]);
  let options = stating(&[("ops", "::ops_items")]);
  let model = analysis.model();
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  for (owner, name, expected) in [
    ("Filter", "a", "::ops_items::Equal<::packvec::Utf8Bytes>"),
    ("Filter", "b", "::ops_items::Equal<::packvec::Utf8Bytes>"),
    (
      "Filter",
      "c",
      "::ops_items::Slot<::core::option::Option<::packvec::Utf8Bytes>>",
    ),
    ("Filter", "d", "::ops_items::Slot<::packvec::Utf8Bytes>"),
    (
      "Filter",
      "e",
      "::ops_items::Equal<::std::vec::Vec<::core::option::Option<::core::primitive::i32>>>",
    ),
    ("Wrap", "eq", "::ops_items::Equal<P::NonNull>"),
    ("Keep", "slot", "::ops_items::Slot<P>"),
  ] {
    let owner = model.def(def_id(model, &format!("^::app::{owner}")));
    let field = owner
      .input_fields()
      .into_iter()
      .find(|&id| model.member(id).name() == name)
      .expect("a field");
    let ty = tables.field_type(field).expect("a type");
    assert_eq!(compact_ty(ty.ty()), expected, "{name}");
  }
  assert_eq!(
    tables.generics().bounded(def_id(model, "^::app::Wrap")),
    &[0]
  );
  assert!(
    tables
      .generics()
      .bounded(def_id(model, "^::app::Keep"))
      .is_empty()
  );

  let app = "input Filter { p: ^::ops::Pair<String> }\n";
  let output = generate(&analyze_all(&[("app", app), ("ops", OPS)]), &options);
  assert!(output.file().is_none());
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
  assert_eq!(
    report.primary().span().map(|span| span.start()),
    app.find("String")
  );
  assert!(
    report
      .to_string()
      .contains("`Pair`, at `::ops_items::Pair`, reads `T` both"),
    "{report}"
  );
}

#[test]
fn a_generic_extern_item_has_its_identity_impl() {
  let analysis = analyze_all(&[
    (
      "app",
      "input Page<T> { first: T!  maybe: T }\ninput Use { p: Page<^::ops::Equal<String>> }\n",
    ),
    ("ops", OPS),
  ]);
  let output = generate(&analysis, &stating(&[("ops", "::ops_items")]));
  let text = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let expected = "impl<A0> ::vitrina::Nullness<self::Scope> for ::ops_items::Equal<A0>";
  assert!(text.contains(expected), "{text}");
}

#[test]
fn both_runs_give_one_type() {
  let types = [
    "@Equal<Int>",
    "@Equal<Int!>",
    "@Equal<[Int]>",
    "@Slot<Int>",
    "@Slot<Int!>",
    "@Slot<@Equal<Int>>",
    "@Equal<@Slot<Int>>",
    "@Page<String>",
    "@Page<@Equal<[Int!]>!>",
    "@Equal<@Page<@Slot<[String]>>>",
  ];
  let filter = |prefix: &str| {
    let fields: Vec<String> = types
      .iter()
      .enumerate()
      .map(|(index, ty)| format!("f{index}: {}", ty.replace('@', prefix)))
      .collect();
    format!("input Filter {{ {} }}\n", fields.join("  "))
  };
  let held = |analysis: &smear_compiler::graphqlx::Analysis, owner: &str, path: &str| {
    let (tables, reported) = begin(analysis, &stating(&[("ops", "::ops_items")]));
    assert!(reported.is_empty(), "{reported:#?}");
    let model = analysis.model();
    let owner = model.def(def_id(model, owner));
    owner
      .input_fields()
      .into_iter()
      .map(|id| compact_ty(tables.field_type(id).expect("a type").ty()).replace(path, "OPS::"))
      .collect::<Vec<String>>()
  };
  let consumer = filter("^::ops::");
  let consumer = analyze_all(&[("app", &consumer), ("ops", OPS)]);
  let root = format!("{OPS}{}", filter(""));
  let root = analyze_all(&[("ops", &root)]);
  assert_eq!(
    held(&consumer, "^::app::Filter", "::ops_items::"),
    held(&root, "^::ops::Filter", "super::ops::")
  );
}

#[test]
fn an_argument_of_a_plain_parameter_is_its_non_null_type() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type User { id: ID }\n\
     type Conn<T> { items: [T!]! }\n\
     type Query { a: Conn<User>!  b: Conn<User!>! }\n",
  )]);
  let output = generate(&analysis, &CodegenOptions::new());
  let text = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let file = syn::parse_file(text).expect("the file parses");
  let conn = "super::app::Conn<super::app::User>";
  assert_eq!(
    struct_fields(find_struct(app_items(&file), "Query")),
    [
      (String::from("a"), String::from(conn)),
      (String::from("b"), String::from(conn)),
    ]
  );
  assert!(!text.contains("Nullness<self::Scope>"), "{text}");
}

#[test]
fn a_plain_parameters_default_is_non_null() {
  let file = generate_parsed(
    "type Duo<T, U = T!, V = [T!]!> { a: T!  b: U  c: V }\n\
     type Range<T = Int> { max: T! }\n",
  );
  let signature = |name: &str| {
    let item = find_struct(app_items(&file), name);
    item.generics.to_token_stream().to_string().replace(' ', "")
  };
  assert_eq!(signature("Duo"), "<T,U=T,V=::std::vec::Vec<T>>");
  assert_eq!(signature("Range"), "<T=::core::primitive::i32>");
}

#[test]
fn where_a_tree_stands_does_not_change_it() {
  let analysis = analyze(&[(
    "generics.graphqlx",
    include_str!("../../../tests/golden/generics.graphqlx"),
  )]);
  let written = |options: CodegenOptions, at: bool| {
    let mut plan = Plan::new(&analysis);
    if at {
      plan.at(parse_quote!(crate::a));
    }
    let output = run_with(&Base::new(options), plan, &[], &analysis);
    output
      .file()
      .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()))
      .to_owned()
  };
  let alone = written(waive_query_root(), false);
  assert_eq!(written(waive_query_root(), true), alone);
  assert_eq!(written(stating(&[("app", "::x::app")]), false), alone);
}

/// The generics of the item `name`, a struct, an enum or a trait: its parameters, and its predicates.
fn declared(items: &[Item], name: &str) -> (String, Vec<String>) {
  let generics = items
    .iter()
    .find_map(|item| match item {
      Item::Struct(item) if item.ident == name => Some(&item.generics),
      Item::Enum(item) if item.ident == name => Some(&item.generics),
      Item::Trait(item) if item.ident == name => Some(&item.generics),
      _ => None,
    })
    .unwrap_or_else(|| panic!("no `{name}`"));
  let compact = |tokens: &dyn ToTokens| tokens.to_token_stream().to_string().replace(' ', "");
  let predicates = generics
    .where_clause
    .iter()
    .flat_map(|clause| &clause.predicates)
    .map(|predicate| compact(predicate))
    .collect();
  (compact(generics), predicates)
}

#[test]
fn a_bound_stands_on_the_non_null_form() {
  let nullness = "<T:::vitrina::Nullness<super::Scope>>";
  let rows: &[(&str, &str, &str, &[&str])] = &[
    (
      "type W<T> where T: Node { v: T! }",
      "W",
      "<T>",
      &["T:super::app::Node"],
    ),
    (
      "type W<T> where T: Node { n: Int }",
      "W",
      "<T>",
      &["T:super::app::Node"],
    ),
    (
      "type W<T> where T: Node { v: T }",
      "W",
      nullness,
      &["T::NonNull:super::app::Node"],
    ),
    (
      "type W<T> where T: Same<T> { v: T! }",
      "W",
      nullness,
      &["T::NonNull:super::app::Same<T>"],
    ),
    (
      "type W<T> where T: Same<T!> { v: T! }",
      "W",
      "<T>",
      &["T:super::app::Same<T>"],
    ),
    (
      "type W<T> where T: Edge<T> { v: T! }",
      "W",
      "<T>",
      &["T:super::app::Edge<T>"],
    ),
    (
      "type W<T> where T: Edge<T> { v: T }",
      "W",
      nullness,
      &["T::NonNull:super::app::Edge<T::NonNull>"],
    ),
    ("type W<K> where K: MapKey { k: K }", "W", "<K>", &[]),
    (
      "type W<T> where T: Node & Mark { v: T! }",
      "W",
      "<T>",
      &["T:super::app::Node", "T:super::app::Mark"],
    ),
    (
      "union E<A> = A where A: Node",
      "E",
      "<A>",
      &["A:super::app::Node"],
    ),
    (
      "input C<T> @oneOf where T: Mark { x: T }",
      "C",
      "<T>",
      &["T:super::app::Mark"],
    ),
    (
      "interface Shape<S> where S: Shape<S> { id: ID }",
      "Shape",
      "<S>",
      &["S:super::app::Shape<S>"],
    ),
  ];
  for &(definition, name, params, predicates) in rows {
    let file = generate_parsed(&format!(
      "interface Node {{ id: ID! }}\ninterface Mark @marker\n\
       interface Same<T> {{ same: Boolean! }}\ninterface Edge<T> {{ node: T! }}\n{definition}\n"
    ));
    let (found, clause) = declared(app_items(&file), name);
    assert_eq!(found, params, "{definition}");
    assert_eq!(clause, predicates, "{definition}");
  }
}

#[test]
fn a_bound_and_an_entry_read_their_parameters() {
  use Form::{AsItStands, Both, Plain};

  let rows = &[
    Row("type W<T> where T: I { n: Int }", &[("W", 0, Plain)]),
    Row("type W<T> where T: I { v: T }", &[("W", 0, Both)]),
    Row(
      "type W<T> implements H<T> { n: Int }",
      &[("W", 0, AsItStands)],
    ),
    Row("type W<T> implements H<T!> { n: Int }", &[("W", 0, Plain)]),
    Row("type W<T> implements S<T> { v: T! }", &[("W", 0, Plain)]),
    Row(
      "type W<T> implements B<T> { v: T!  w: T }",
      &[("W", 0, Both)],
    ),
    Row(
      "interface C<T> implements S<T> { v: T! }",
      &[("C", 0, Plain)],
    ),
    Row(
      "interface C<T> implements H<T> { n: Int  v: T! }",
      &[("C", 0, Both)],
    ),
    Row(
      "type W<T, U> where U: H<T> { u: U! }",
      &[("W", 0, AsItStands), ("W", 1, Plain)],
    ),
    Row(
      "type W<T> where T: MapKey { v: T }",
      &[("W", 0, AsItStands)],
    ),
  ];
  for Row(definition, expected) in rows {
    let analysis = analyze(&[(
      "schema.graphqlx",
      &format!(
        "interface I {{ a: Int }}\ninterface H<T> {{ n: Int }}\ninterface S<T> {{ v: T! }}\n\
         interface B<T> {{ v: T!  w: T }}\n{definition}\n"
      ),
    )]);
    let (tables, reported) = begin(&analysis, &waive_query_root());
    assert!(reported.is_empty(), "{definition}: {reported:#?}");
    let generics = tables.generics();
    for &(name, index, form) in expected.iter() {
      let def = def_id(analysis.model(), &format!("^::app::{name}"));
      let found = match (
        generics.is_plain(def, index),
        generics.is_read_both_ways(def, index),
      ) {
        (true, _) => Plain,
        (false, true) => Both,
        (false, false) => AsItStands,
      };
      assert_eq!(found, form, "{definition}: {name}, {index}");
      assert_eq!(
        generics.is_bounded(def, index),
        form == Both,
        "{definition}"
      );
    }
  }

  // A scalar has no item, so its parameters stand as they are written.
  let file = generate_parsed(
    "interface I { a: Int }\ntype User implements I { a: Int }\n\
     scalar X<T> @extern(lang: \"rust\", type: \"crate::X\") where T: I\ntype Q { x: X<User> }\n",
  );
  assert_eq!(
    struct_fields(find_struct(app_items(&file), "Q"))[0].1,
    "::core::option::Option<crate::X<::core::option::Option<super::app::User>>>"
  );
}

#[test]
fn a_bound_that_is_not_written_reads_nothing() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "interface Node { id: ID! }\ntype W<T> where T: Node { v: T }\n",
  )]);
  let mut plan = Plan::new(&analysis);
  plan.skip(def_id(analysis.model(), "^::app::Node"));
  let output = run_with(&Base::new(waive_query_root()), plan, &[], &analysis);
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  let file = syn::parse_file(output.file().expect("a file")).expect("the file parses");
  assert_eq!(
    declared(app_items(&file), "W"),
    (String::from("<T>"), Vec::new())
  );

  // An interface of another crate, whose trait this tree does not write.
  let app = "type W<T> where T: ^::lib::Named { v: T }\n";
  let analysis = analyze_all(&[("app", app), ("lib", "interface Named { a: Int }\n")]);
  let output = generate(&analysis, &stating(&[("lib", "::lib_items")]));
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), DiagnosticKind::Unsupported.code());
}
