use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use packvec::Utf8Bytes;
use smear_codegen_fixture::generic::{
  self,
  generic::{
    Choice, ChoiceInput, Color, Comparison, ConstSetHolder, CycleBrokenA, CycleBrokenB,
    DefaultOnlyColor, Doc, DuoBoth, DuoDefault, Filter, HeapHolder, Index, OrderHolder, Outer,
    Page, ParamShadow, PickRouted, ProjectedDefault, Q, Query, Range, RankedDefault, RoutedKey,
    RoutedKeyHolder, ScopeWrap, Shelf, Tree, User, Wrap,
  },
};
use vitrina::Presence;

fn field_types(q: &Query) -> (&User, &Option<User>, &User, &User) {
  (q.a().first(), q.a().maybe(), q.b().first(), q.b().maybe())
}

fn needs<X: core::fmt::Debug + Clone>() {}

#[test]
fn the_field_types_are_e16s() {
  let a: Page<Option<User>> = Page::new(User::new(1), None, vec![Some(User::new(2))]);
  let b: Page<User> = Page::new(User::new(3), User::new(4), vec![User::new(5)]);

  let first_a: &User = a.first();
  let maybe_a: &Option<User> = a.maybe();
  let first_b: &User = b.first();
  let maybe_b: &User = b.maybe();
  assert_eq!(first_a.id(), 1);
  assert!(maybe_a.is_none());
  assert_eq!(first_b.id(), 3);
  assert_eq!(maybe_b.id(), 4);

  let q = Query::new(
    a,
    b,
    Outer::new(
      Wrap::new(User::new(10)),
      Page::new(User::new(11), None, vec![]),
      Page::new(vec![], Some(vec![None]), vec![]),
      vec![],
    ),
    Outer::new(
      Wrap::new(User::new(20)),
      Page::new(User::new(21), User::new(22), vec![]),
      Page::new(vec![], None, vec![]),
      vec![],
    ),
    Tree::new(String::from("root"), vec![]),
    true,
    Index::new(HashMap::new(), BTreeSet::new()),
    Page::new(
      Page::new(User::new(30), None, vec![]),
      Page::new(User::new(31), None, vec![]),
      vec![],
    ),
    Page::new(HashMap::new(), None, vec![]),
    Shelf::new(Page::new(User::new(40), None, vec![])),
    Doc::new(HashMap::new(), BTreeSet::new(), HashMap::new()),
    BTreeMap::from([(RoutedKey::Alpha, Some(1))]),
    Page::new(ScopeWrap::new(Some(7)), None, vec![]),
  );
  let (fa, ma, fb, mb) = field_types(&q);
  assert_eq!(fa.id(), 1);
  assert!(ma.is_none());
  assert_eq!(fb.id(), 3);
  assert_eq!(mb.id(), 4);
  assert!(RoutedKey::Alpha < RoutedKey::Beta);
  assert_eq!(q.routed_ordered().get(&RoutedKey::Alpha), Some(&Some(1)));
  assert_eq!(q.scope_wrap().first().value(), &Some(7));
}

#[test]
fn the_rows_of_a_generic_index_answer() {
  let mut idx: Index<String, Option<i32>> = Index::new(HashMap::new(), BTreeSet::new());
  assert_eq!(idx.m_insert(String::from("alice"), Some(42)), None);
  assert_eq!(idx.m_get("alice"), Some(&Some(42)));
  assert_eq!(idx.m_insert(String::from("alice"), None), Some(Some(42)));
  assert_eq!(idx.m_get("alice"), Some(&None));
  assert!(idx.m_contains_key("alice"));
  assert_eq!(idx.m_len(), 1);
  assert!(!idx.m_is_empty());

  assert!(idx.s_insert(String::from("tag")));
  assert!(!idx.s_insert(String::from("tag")));
  assert!(idx.s_contains("tag"));
  assert_eq!(idx.s_len(), 1);
  assert!(idx.s_remove("tag"));
  assert!(idx.s_is_empty());
}

#[test]
fn every_item_is_debug_and_clone() {
  needs::<Query>();
  needs::<User>();
  needs::<Color>();
  needs::<Page<Option<User>>>();
  needs::<Page<User>>();
  needs::<Wrap<User>>();
  needs::<Outer<Option<User>>>();
  needs::<Shelf<Option<User>>>();
  needs::<Tree<String>>();
  needs::<Choice<i32>>();
  needs::<ChoiceInput>();
  needs::<Index<String, Option<i32>>>();
  needs::<Range>();
  needs::<Q>();
  needs::<Doc>();

  assert_eq!(Color::Red.as_str(), "RED");
  assert_eq!(Color::Green.as_str(), "GREEN");
  let choice: Choice<i32> = Choice::X(7);
  assert!(choice.is_x());
  assert_eq!(choice.unwrap_x(), 7);
}

#[test]
fn cg2s_default_reaches_rust() {
  let q = Q::new();
  let range = q.r().expect("Q::new initializes r with Range default");
  assert_eq!(range.max(), &Some(10));
}

#[test]
fn a_map_is_looked_up_by_str() {
  let mut doc = Doc::new(HashMap::new(), BTreeSet::new(), HashMap::new());
  assert_eq!(doc.insert_score(String::from("alice"), Some(100)), None);
  assert_eq!(doc.get_score("alice"), Some(&Some(100)));
  assert!(doc.contains_score("alice"));
  *doc.get_score_mut("alice").expect("alice present") = Some(101);
  assert_eq!(doc.get_score("alice"), Some(&Some(101)));
  assert_eq!(doc.remove_score("alice"), Some(Some(101)));
  assert!(!doc.contains_score("alice"));

  let mut doc = doc
    .with_score(String::from("bob"), Some(7))
    .with_tag(String::from("x"));
  assert_eq!(doc.get_score("bob"), Some(&Some(7)));
  assert_eq!(doc.scores_len(), 1);
  assert!(doc.contains_tag("x"));
  assert_eq!(doc.tags_len(), 1);

  assert_eq!(
    doc.insert_id_score(Utf8Bytes::from_static("k1"), Some(5)),
    None
  );
  assert_eq!(doc.get_id_score("k1"), Some(&Some(5)));
  assert!(doc.contains_id_score("k1"));
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct MyType(u32);

impl vitrina::Nullness<generic::Scope> for MyType {
  type NonNull = Self;
}

#[test]
fn a_type_the_schema_never_passes_takes_one_line() {
  let page: Page<Option<MyType>> = Page::new(MyType(9), None, vec![Some(MyType(1))]);
  assert_eq!(page.first(), &MyType(9));
  assert_eq!(page.maybe(), &None);
  assert_eq!(page.items(), &[Some(MyType(1))]);
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct UnboundedType(u8);

#[test]
fn omitted_heap_generic_routed_one_of_chained_defaults_const_btree_and_hoist_order() {
  // An omitted `@heap` bare type parameter boxes `Option::None`.
  let heap_holder = HeapHolder::new();
  assert!(heap_holder.h().expect("HeapHolder::h").x().is_none());

  // A schema-routed `RoutedWrap` -> `Vec` does not bound `PickRouted<P>` on `Nullness`.
  let pick: PickRouted<UnboundedType> = PickRouted::W(vec![UnboundedType(7)]);
  assert_eq!(pick.unwrap_w(), vec![UnboundedType(7)]);

  // Hoisting preserves strict left-to-right Rust evaluation order for `new` args and receivers.
  smear_codegen_fixture::reset_counter();
  let order_holder = OrderHolder::new();
  let pair = order_holder.pair().expect("OrderHolder::pair");
  assert_eq!(pair.first().seq(), Some(1));
  assert_eq!(pair.second().seq(), Some(2));
  let outer = order_holder.outer().expect("OrderHolder::outer");
  assert_eq!(outer.a().expect("OrderOuter::a").seq(), Some(3));
  assert_eq!(outer.b().expect("OrderOuter::b").seq(), Some(4));

  // A parameter that is the non-null type itself takes a type with no impl of `Nullness`.
  let tree: Tree<UnboundedType> = Tree::new(UnboundedType(1), vec![]);
  assert_eq!(tree.v(), &UnboundedType(1));

  // Chained emitted defaults carry both `Nullness` and `Ord` for the defaulted enum.
  let duo: DuoDefault = DuoDefault::new(DefaultOnlyColor::Cyan);
  assert_eq!(duo.value(), &DefaultOnlyColor::Cyan);
  let both: DuoBoth = DuoBoth::new(DefaultOnlyColor::Cyan, None);
  assert_eq!(both.value(), &DefaultOnlyColor::Cyan);
  assert!(both.maybe().is_none());
  let mut ranked: RankedDefault = RankedDefault::new(BTreeSet::new());
  assert!(ranked.keys_insert(DefaultOnlyColor::Cyan));
  assert!(DefaultOnlyColor::Cyan < DefaultOnlyColor::Magenta);

  // A routed B-tree empty literal lowers to a `const` `::new()` call.
  const CONST_SET_HOLDER: ConstSetHolder = ConstSetHolder::new();
  assert!(CONST_SET_HOLDER.s().is_empty());

  // Routed packvec keys and whole-position std collections carry `clippy::mutable_key_type` allow.
  let keys = RoutedKeyHolder::new(HashSet::new(), HashSet::new());
  assert!(keys.s().is_empty());
  assert!(keys.w().is_empty());

  // Defaults that name the non-null form of another parameter.
  let proj: ProjectedDefault<i32> = ProjectedDefault::new(7, 8, vec![9]);
  assert_eq!(proj.a(), &7);
  assert_eq!(proj.b(), &8);
  assert_eq!(proj.c().as_slice(), &[9]);

  // Primitive-shadowing type parameters do not select concrete `Vec<u8>` byte-slice getters.
  let shadow: ParamShadow<String> = ParamShadow::new(vec![String::from("ok")]);
  let shadow_vec: &Vec<String> = shadow.data();
  assert_eq!(shadow_vec.as_slice(), &[String::from("ok")]);

  // A constructor cycle broken with `@rust(default:)` constructs and terminates cleanly.
  let broken_a = CycleBrokenA::new();
  assert!(broken_a.b().is_none());
  let broken_b = CycleBrokenB::new();
  assert!(broken_b.a().expect("CycleBrokenB::a").b().is_none());
}

#[test]
fn a_presence_of_a_parameter_holds_its_non_null_form() {
  let count = Comparison::<i32>::new().with_eq(7);
  assert_eq!(count.eq(), Presence::Value(&7));
  assert_eq!(count.any(), Presence::Absent);
  let count = count.with_any(vec![1, 2]).maybe_with_eq(Presence::Null);
  assert_eq!(count.eq(), Presence::Null);
  assert_eq!(count.any(), Presence::Value(&[1, 2][..]));

  let filter = Filter::new().with_count(count);
  let count = filter.count().expect("the filter's `count`");
  assert!(count.eq().is_null());
}
