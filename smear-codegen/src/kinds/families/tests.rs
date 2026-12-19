use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace, schema};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{Family, VecKey};

use crate::{
  CodegenOptions, DiagnosticKind, Shape,
  names::methods,
  test_support::{analyze, analyze_with_base, begin},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn def_id(model: &Model, canonical: &str) -> DefId {
  model
    .lookup(Namespace::Type, canonical)
    .unwrap_or_else(|| panic!("no type `{canonical}`"))
}

fn field_id(model: &Model, owner: &str, name: &str) -> MemberId {
  let def = model.def(def_id(model, owner));
  def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
}

#[test]
fn a_plain_field_that_is_not_default_has_no_clear_without_or_take() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Inner { x: Int }\n\
     type Query {\n\
       nz: NonZeroU32!\n\
       inner: Inner!\n\
       count: Int!\n\
       name: String!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let claims = tables.claims();

  for name in ["nz", "inner"] {
    let plan = claims.plan(field_id(model, "^::app::Query", name)).unwrap();
    assert!(plan.has(Family::Get), "{name}");
    assert!(plan.has(Family::Set), "{name}");
    assert!(plan.has(Family::With), "{name}");
    assert!(plan.has(Family::Update), "{name}");
    assert!(!plan.has(Family::Clear), "{name}");
    assert!(!plan.has(Family::Without), "{name}");
    assert!(!plan.has(Family::Take), "{name}");
  }

  for name in ["count", "name"] {
    let plan = claims.plan(field_id(model, "^::app::Query", name)).unwrap();
    assert!(plan.has(Family::Clear), "{name}");
    assert!(plan.has(Family::Without), "{name}");
    assert!(plan.has(Family::Take), "{name}");
  }
}

#[test]
fn a_bool_field_toggles_and_an_optional_bool_does_not() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Flags { active: Boolean!  maybe: Boolean }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let claims = tables.claims();

  let active = claims
    .plan(field_id(model, "^::app::Flags", "active"))
    .unwrap();
  assert!(active.has(Family::Toggle));
  assert!(active.has(Family::SetIf));
  assert!(active.has(Family::WithIf));
  assert!(!active.has(Family::MaybeSet));
  assert!(!active.has(Family::MaybeWith));

  let maybe = claims
    .plan(field_id(model, "^::app::Flags", "maybe"))
    .unwrap();
  assert!(!maybe.has(Family::Toggle));
  assert!(!maybe.has(Family::SetIf));
  assert!(!maybe.has(Family::WithIf));
  assert!(maybe.has(Family::MaybeSet));
  assert!(maybe.has(Family::MaybeWith));
}

#[test]
fn a_vec_field_has_every_row_and_the_seven_reads() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type Post {\n\
         tags: [String!]! @rust(item: \"tag\")\n\
         labels: [String!]!\n\
       }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let claims = tables.claims();

  let tags_id = field_id(model, "^::app::Post", "tags");
  let tags = claims.plan(tags_id).unwrap();
  assert!(tags.has(Family::With));
  assert!(tags.has(Family::Clear));
  assert!(tags.has(Family::Without));
  assert!(tags.has(Family::Take));
  for key in VecKey::ALL {
    assert!(tags.has(Family::Vec(key)), "tags missing {key:?}");
  }
  let singular = tags.singular().map(|s| s.to_string());
  assert_eq!(singular.as_deref(), Some("tag"));
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::Push), Some("tag")).as_deref(),
    Some("push_tag")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::With), Some("tag")).as_deref(),
    Some("with_tag")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::With, Some("tag")).as_deref(),
    Some("with_tags")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::Len), Some("tag")).as_deref(),
    Some("tags_len")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::At), Some("tag")).as_deref(),
    Some("tag_at")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::Contains), Some("tag")).as_deref(),
    Some("contains_tag")
  );
  assert_eq!(
    methods::field_method_name("tags", Family::Vec(VecKey::Iter), Some("tag")).as_deref(),
    Some("tags_iter")
  );

  // Without `@rust(item:)`, `VecKey::With` is absent while the `with` family itself stays on (PG9).
  let labels = claims
    .plan(field_id(model, "^::app::Post", "labels"))
    .unwrap();
  assert!(labels.has(Family::With));
  assert!(!labels.has(Family::Vec(VecKey::With)));
  for key in VecKey::ALL {
    if key != VecKey::With {
      assert!(labels.has(Family::Vec(key)), "labels missing {key:?}");
    }
  }
}

#[test]
fn const_goes_where_vitrina_allows_it() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Sample {\n\
       n: Int!\n\
       flag: Boolean!\n\
       optN: Int\n\
       optStr: String\n\
       xs: [Int!]!\n\
     }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let claims = tables.claims();

  let n = claims.plan(field_id(model, "^::app::Sample", "n")).unwrap();
  for family in [
    Family::Get,
    Family::Mut,
    Family::Ref,
    Family::RefMut,
    Family::Set,
    Family::With,
  ] {
    assert!(n.is_const(family), "Int! {family:?} should be const");
  }
  for family in [
    Family::Clear,
    Family::Without,
    Family::Update,
    Family::Take,
    Family::Into,
  ] {
    assert!(!n.is_const(family), "Int! {family:?} must not be const");
  }

  let flag = claims
    .plan(field_id(model, "^::app::Sample", "flag"))
    .unwrap();
  for family in [Family::Toggle, Family::SetIf, Family::WithIf] {
    assert!(flag.is_const(family), "Boolean! {family:?} should be const");
  }

  let opt_n = claims
    .plan(field_id(model, "^::app::Sample", "optN"))
    .unwrap();
  for family in [
    Family::Get,
    Family::Mut,
    Family::Ref,
    Family::RefMut,
    Family::Set,
    Family::With,
    Family::Clear,
    Family::Without,
    Family::MaybeSet,
    Family::MaybeWith,
  ] {
    assert!(opt_n.is_const(family), "Int {family:?} should be const");
  }
  for family in [Family::Update, Family::Take, Family::Into] {
    assert!(!opt_n.is_const(family), "Int {family:?} must not be const");
  }

  let opt_str = claims
    .plan(field_id(model, "^::app::Sample", "optStr"))
    .unwrap();
  assert!(!opt_str.is_const(Family::Get));
  assert!(opt_str.is_const(Family::Mut));
  assert!(opt_str.is_const(Family::Ref));
  assert!(opt_str.is_const(Family::RefMut));
  for family in [
    Family::Set,
    Family::With,
    Family::Clear,
    Family::Without,
    Family::MaybeSet,
    Family::MaybeWith,
  ] {
    assert!(
      !opt_str.is_const(family),
      "String {family:?} must not be const"
    );
  }

  let xs = claims
    .plan(field_id(model, "^::app::Sample", "xs"))
    .unwrap();
  assert!(xs.is_const(Family::Get));
  assert!(xs.is_const(Family::Mut));
  assert!(!xs.is_const(Family::Set));
  assert!(!xs.is_const(Family::Vec(VecKey::Push)));
}

#[test]
fn a_map_field_is_plain_until_vitrina_0_1_1() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Scores { scores: HashMap<string, Int>!  tags: BTreeSet<string>! }\n",
  )]);
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let scores_id = field_id(model, "^::app::Scores", "scores");
  let tags_id = field_id(model, "^::app::Scores", "tags");

  assert!(matches!(
    tables.field_type(scores_id).unwrap().shape(),
    Shape::Map { .. }
  ));
  assert!(matches!(
    tables.field_type(tags_id).unwrap().shape(),
    Shape::Set { .. }
  ));

  let scores_plan = tables.claims().plan(scores_id).unwrap();
  assert!(scores_plan.plain_collection());
  assert!(scores_plan.has(Family::Get));
  assert!(scores_plan.has(Family::Clear));
  assert!(scores_plan.has(Family::Take));
  assert!(
    scores_plan
      .enabled()
      .iter()
      .all(|&(family, _)| Family::WORDS.contains(&family))
  );
}

#[test]
fn item_applies_to_a_non_null_list_map_or_set() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       type Sample {\n\
         badPrim: Int! @rust(item: \"n\")\n\
         badOptList: [Int] @rust(item: \"n\")\n\
         okList: [Int]! @rust(item: \"n\")\n\
         okMap: HashMap<string, Int>! @rust(item: \"score\")\n\
         okSet: BTreeSet<string>! @rust(item: \"tag\")\n\
       }\n",
    )],
    &options,
  );
  let (_, reported) = begin(&analysis, &options);
  let misuse: Vec<_> = reported
    .iter()
    .filter(|d| d.code() == DiagnosticKind::RustMisuse.code())
    .collect();
  assert_eq!(misuse.len(), 2, "{reported:#?}");
}
