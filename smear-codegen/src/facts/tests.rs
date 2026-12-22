use smear_compiler::graphqlx::{Collection, Namespace, Tier, schema};
use syn::{Path, Type, parse_quote};
use tokora::diagnostic::{Diagnose, Location};

use super::{
  Facts, canonical, canonical_expr_path, canonical_path, is_option_path, is_option_type,
};
use crate::{
  Base, CodegenOptions, DiagnosticKind, HeldType, Output, Plan, TypeFacts, TypeInfo,
  test_support::{analyze_all, analyze_with_base, begin, generate, run_with, stating},
};

#[test]
fn canonical_keys_join_what_section_3_4_lists() {
  let eq_types = |a: Type, b: Type| {
    assert_eq!(canonical(&a), canonical(&b), "{a:?} vs {b:?}");
  };

  // Leading `::` ignored.
  eq_types(
    parse_quote!(::jiff::Timestamp),
    parse_quote!(jiff::Timestamp),
  );

  // Primitives.
  for spelling in [
    parse_quote!(u64),
    parse_quote!(core::primitive::u64),
    parse_quote!(std::primitive::u64),
    parse_quote!(::core::primitive::u64),
    parse_quote!(::std::primitive::u64),
  ] {
    eq_types(parse_quote!(u64), spelling);
  }

  // Vec, String, Box, Option, NonZero, collections.
  eq_types(
    parse_quote!(Vec<u8>),
    parse_quote!(::std::vec::Vec<::core::primitive::u8>),
  );
  eq_types(
    parse_quote!(Vec<u8>),
    parse_quote!(alloc::vec::Vec<std::primitive::u8>),
  );
  eq_types(parse_quote!(String), parse_quote!(::std::string::String));
  eq_types(parse_quote!(String), parse_quote!(alloc::string::String));
  eq_types(parse_quote!(Box<u8>), parse_quote!(::std::boxed::Box<u8>));
  eq_types(parse_quote!(Box<u8>), parse_quote!(alloc::boxed::Box<u8>));
  eq_types(
    parse_quote!(Option<u8>),
    parse_quote!(::core::option::Option<u8>),
  );
  eq_types(
    parse_quote!(Option<u8>),
    parse_quote!(::std::option::Option<u8>),
  );
  eq_types(
    parse_quote!(HashMap<String, i32>),
    parse_quote!(::std::collections::hash_map::HashMap<::alloc::string::String, ::core::primitive::i32>),
  );
  eq_types(
    parse_quote!(HashSet<String>),
    parse_quote!(::std::collections::hash_set::HashSet<::std::string::String>),
  );
  eq_types(
    parse_quote!(BTreeMap<String, i32>),
    parse_quote!(::alloc::collections::btree_map::BTreeMap<String, i32>),
  );
  eq_types(
    parse_quote!(BTreeMap<String, i32>),
    parse_quote!(::std::collections::BTreeMap<String, i32>),
  );
  eq_types(
    parse_quote!(BTreeSet<String>),
    parse_quote!(::alloc::collections::btree_set::BTreeSet<String>),
  );
  eq_types(
    parse_quote!(NonZero<u32>),
    parse_quote!(::std::num::NonZero<::core::primitive::u32>),
  );
  eq_types(
    parse_quote!(NonZero<u32>),
    parse_quote!(::core::num::NonZero<u32>),
  );

  // Generic path keys.
  let hm1: Path = parse_quote!(HashMap);
  let hm2: Path = parse_quote!(::std::collections::hash_map::HashMap);
  assert_eq!(canonical_path(&hm1, 2), canonical_path(&hm2, 2));

  // Not joined: distinct spellings of an alias or re-export.
  assert_ne!(
    canonical(&parse_quote!(packvec::Utf8Vec)),
    canonical(&parse_quote!(packvec::Utf8Bytes))
  );

  // Option detection (CG7).
  assert!(is_option_type(&parse_quote!(Option<u64>)));
  assert!(is_option_type(&parse_quote!(core::option::Option<u64>)));
  assert!(is_option_type(&parse_quote!(::std::option::Option<u64>)));
  assert!(is_option_path(&parse_quote!(::core::option::Option)));
  assert!(!is_option_type(&parse_quote!(Vec<Option<u64>>)));
  assert!(!is_option_type(&parse_quote!(my_crate::Option<u64>)));
}

#[test]
fn the_builtin_table_is_section_5_2s() {
  let facts = Facts::builtin(Tier::Std);

  for ty in [
    parse_quote!(::core::primitive::bool),
    parse_quote!(::core::primitive::char),
    parse_quote!(::core::primitive::f32),
    parse_quote!(::core::primitive::f64),
    parse_quote!(::core::primitive::i8),
    parse_quote!(::core::primitive::i16),
    parse_quote!(::core::primitive::i32),
    parse_quote!(::core::primitive::i64),
    parse_quote!(::core::primitive::i128),
    parse_quote!(::core::primitive::u8),
    parse_quote!(::core::primitive::u16),
    parse_quote!(::core::primitive::u32),
    parse_quote!(::core::primitive::u64),
    parse_quote!(::core::primitive::u128),
  ] {
    let info = facts.get_type(&ty).expect("primitive fact");
    assert!(info.view().is_none());
    assert!(info.is_copy());
    assert!(info.is_default());
  }

  let nz = facts
    .get_type(&parse_quote!(::core::num::NonZero<::core::primitive::u32>))
    .expect("NonZero fact");
  assert!(nz.view().is_none());
  assert!(nz.is_copy());
  assert!(!nz.is_default());

  let utf8 = facts
    .get_type(&parse_quote!(::packvec::Utf8Bytes))
    .expect("Utf8Bytes fact");
  let utf8_view = utf8.view().expect("Utf8Bytes view");
  assert_eq!(utf8_view.ty(), &parse_quote!(&::core::primitive::str));
  assert_eq!(
    utf8_view.func(),
    &parse_quote!(<::packvec::Utf8Bytes>::as_str)
  );
  assert!(!utf8.is_view_const());
  assert!(!utf8.is_copy());
  assert!(utf8.is_default());

  let bytes = facts
    .get_type(&parse_quote!(::packvec::Bytes))
    .expect("Bytes fact");
  let bytes_view = bytes.view().expect("Bytes view");
  assert_eq!(bytes_view.ty(), &parse_quote!(&[::core::primitive::u8]));
  assert_eq!(
    bytes_view.func(),
    &parse_quote!(<::packvec::Bytes>::as_slice)
  );
  assert!(!bytes.is_view_const());
  assert!(!bytes.is_copy());
  assert!(bytes.is_default());

  let hm = facts
    .get_type(
      &parse_quote!(::std::collections::HashMap<::packvec::Utf8Bytes, ::core::primitive::i32>),
    )
    .expect("HashMap fact");
  assert_eq!(hm.collection(), Some(Collection::Map));
  assert!(!hm.is_copy());
  assert!(hm.is_default());

  let bs = facts
    .get_type(&parse_quote!(
      ::std::collections::BTreeSet<::packvec::Utf8Bytes>
    ))
    .expect("BTreeSet fact");
  assert_eq!(bs.collection(), Some(Collection::Set));
  assert!(!bs.is_copy());
  assert!(bs.is_default());
}

#[test]
fn the_std_alternatives_carry_their_facts() {
  let facts = Facts::builtin(Tier::Std);

  let string = facts.get_type(&parse_quote!(String)).expect("String fact");
  let string_view = string.view().expect("String view");
  assert_eq!(string_view.ty(), &parse_quote!(&::core::primitive::str));
  assert_eq!(
    string_view.func(),
    &parse_quote!(::std::string::String::as_str)
  );
  assert!(string.is_view_const());
  assert!(!string.is_copy());
  assert!(string.is_default());
  assert_eq!(
    string.literal(),
    Some(&parse_quote!(::std::string::String::from))
  );
  assert!(!string.is_literal_const());

  let vec_u8 = facts
    .get_type(&parse_quote!(Vec<u8>))
    .expect("Vec<u8> fact");
  let vec_view = vec_u8.view().expect("Vec<u8> view");
  assert_eq!(vec_view.ty(), &parse_quote!(&[::core::primitive::u8]));
  assert_eq!(vec_view.func(), &parse_quote!(::std::vec::Vec::as_slice));
  assert!(vec_u8.is_view_const());
  assert!(!vec_u8.is_copy());
  assert!(vec_u8.is_default());

  // Alloc tier spells `::alloc::` paths for the std alternatives.
  let alloc_facts = Facts::builtin(Tier::Alloc);
  let alloc_str = alloc_facts
    .get_type(&parse_quote!(String))
    .expect("alloc String fact");
  assert_eq!(
    alloc_str.view().expect("view").func(),
    &parse_quote!(::alloc::string::String::as_str)
  );
  assert_eq!(
    alloc_str.literal(),
    Some(&parse_quote!(::alloc::string::String::from))
  );

  // Core tier must not record std/alloc `String` or `Vec<u8>` paths.
  let core_facts = Facts::builtin(Tier::Core);
  assert!(core_facts.get_type(&parse_quote!(String)).is_none());
  assert!(
    core_facts
      .get_type(&parse_quote!(::alloc::string::String))
      .is_none()
  );
  assert!(core_facts.get_type(&parse_quote!(Vec<u8>)).is_none());
  assert!(
    core_facts
      .get_type(&parse_quote!(::alloc::vec::Vec<u8>))
      .is_none()
  );
}

#[test]
fn nested_custom_generic_normalization_is_linear() {
  const DEPTH: usize = 30;
  let mut src = String::new();
  for _ in 0..DEPTH {
    src.push_str("W<");
  }
  src.push_str("u8");
  for _ in 0..DEPTH {
    src.push('>');
  }
  assert!(src.len() <= crate::fragment::LIMIT);
  let ty: syn::Type = syn::parse_str(&src).expect("nested custom generic type");

  let (key, visits) = crate::steps::counted(|| canonical(&ty));

  assert_eq!(visits, DEPTH + 1, "each nested node must be visited once");
  assert!(key.as_str().contains("core :: primitive :: u8"), "{key:?}");
  assert!(key.as_str().starts_with("W < W <"), "{key:?}");
}

/// The options that waive the query root a library has not.
fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

/// The schema `body` with the base's directives.
fn with_rust(body: &str) -> String {
  format!("use ^::codegen::rust\n{body}")
}

/// The scalar `name` of `url::Url`, with `@rust(said)`.
fn url(name: &str, said: &str) -> String {
  format!("scalar {name} @extern(lang: \"rust\", type: \"url::Url\") @rust({said})\n")
}

/// One `fact-conflict`: where it stands, where its labels do, and its help.
#[derive(Debug)]
struct Reported {
  at: usize,
  labels: Vec<usize>,
  help: String,
}

/// The `fact-conflict`s of `output`.
fn conflicts(output: &Output) -> Vec<Reported> {
  let start = |at: Location| at.span().expect("a span").start();
  output
    .diagnostics()
    .iter()
    .filter(|report| report.code() == DiagnosticKind::FactConflict.code())
    .map(|report| Reported {
      at: start(report.primary()),
      labels: (0..report.labels())
        .filter_map(|index| report.label(index))
        .map(|label| start(label.location()))
        .collect(),
      help: report.help().expect("a help").to_owned(),
    })
    .collect()
}

/// What `text` generates under `options`.
fn generated(text: &str, options: &CodegenOptions) -> Output {
  generate(
    &analyze_with_base(&[("schema.graphqlx", text)], options),
    options,
  )
}

#[test]
fn two_scalars_that_disagree_conflict() {
  let view = "view: \"&str\", via: \"url::Url::as_str\"";
  let path = "view: \"&str\", via: \"url::Url::path\"";
  let constant = "view: \"&str\", via: \"url::Url::as_str\", viaConst: true";
  let rooted = "view: \"&str\", via: \"::url::Url::as_str\"";
  let pair =
    |first: &str, second: &str| with_rust(&format!("{}{}", url("A", first), url("B", second)));
  let one = |ty: &str, said: &str| {
    with_rust(&format!(
      "scalar A @extern(lang: \"rust\", type: \"{ty}\") @rust({said})\n"
    ))
  };

  for (text, conflict) in [
    (pair(view, rooted), false),
    (pair(view, path), true),
    (pair(view, constant), true),
    (pair("copy: true", view), true),
    (pair("literal: \"crate::a\"", "literal: \"crate::b\""), true),
    (
      one(
        "packvec::Utf8Bytes",
        "view: \"&str\", via: \"packvec::Utf8Bytes::as_str\"",
      ),
      false,
    ),
    (one("Vec<u8>", "literal: \"crate::hex\""), false),
  ] {
    let found = conflicts(&generated(&text, &waive_query_root()));
    assert_eq!(found.len(), usize::from(conflict), "{text}\n{found:#?}");
  }

  // The later of two arguments, labelled at the earlier.
  let text = pair(view, path);
  let found = conflicts(&generated(&text, &waive_query_root()));
  let [report] = found.as_slice() else {
    panic!("not one: {found:#?}");
  };
  assert_eq!(report.at, text.rfind("via:").expect("the second"));
  assert_eq!(report.labels, [text.find("via:").expect("the first")]);
  assert!(report.help.contains("a newtype"), "{}", report.help);

  // Against the base's record, the argument is to be left out.
  for text in [
    one("String", "literal: \"crate::email\""),
    one("String", "view: \"&str\", via: \"String::as_str\""),
  ] {
    let found = conflicts(&generated(&text, &waive_query_root()));
    let [report] = found.as_slice() else {
      panic!("not one: {text}\n{found:#?}");
    };
    assert!(
      report.help.contains("leave the argument out"),
      "{}",
      report.help
    );
    assert!(!report.help.contains("newtype"), "{}", report.help);
  }

  // The Rust API against the schema stands at the schema's argument.
  let options = waive_query_root()
    .with_type_facts([TypeFacts::of("url::Url").with_view("&str", "url::Url::path")]);
  let text = with_rust(&url("A", view));
  let found = conflicts(&generated(&text, &options));
  let [report] = found.as_slice() else {
    panic!("not one: {found:#?}");
  };
  assert_eq!(report.at, text.find("via:").expect("the argument"));
}

#[test]
fn a_scalars_facts_are_its_own_externs() {
  let text = with_rust(&format!(
    "{}schema @repr(for: Url, lang: \"rust\", type: \"String\") {{ query: Query }}\n\
     type Query {{ u: Url! }}\n",
    url("Url", "view: \"&str\", via: \"url::Url::as_str\""),
  ));
  let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &waive_query_root());
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");

  let facts = tables.facts();
  let function = |ty: Type| {
    let view = facts
      .get_type(&ty)
      .and_then(TypeInfo::view)
      .expect("a view");
    canonical_expr_path(view.func())
  };
  assert_eq!(
    function(parse_quote!(url::Url)),
    canonical_expr_path(&parse_quote!(url::Url::as_str))
  );
  assert_eq!(
    function(parse_quote!(String)),
    canonical_expr_path(&parse_quote!(String::as_str))
  );
}

#[test]
fn a_fact_past_the_tier_is_refused_where_it_is_used() {
  let options = waive_query_root().with_tier(Some(Tier::Core));
  let scalar = "scalar S @extern(lang: \"rust\", type: \"crate::S\") \
                @rust(view: \"&str\", via: \"String::as_str\")\n";

  let unused = generated(&with_rust(scalar), &options);
  assert!(unused.file().is_some(), "{:#?}", unused.diagnostics());

  let text = with_rust(&format!("{scalar}type Q {{ a: S! }}\n"));
  let used = generated(&text, &options);
  let refused: Vec<usize> = used
    .diagnostics()
    .iter()
    .filter(|report| report.code() == DiagnosticKind::Unsupported.code())
    .map(|report| report.primary().span().expect("a span").start())
    .collect();
  assert_eq!(refused, [text.find("S! }").expect("the position")]);
}

#[test]
fn a_plans_facts_meet_the_schemas() {
  let run = |said: &str| {
    let text = with_rust(&format!(
      "{}type Author {{ id: Int }}\ntype Post {{ a: Author!  u: Url! }}\n",
      url("Url", said)
    ));
    let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &waive_query_root());
    let author = analysis
      .model()
      .lookup(Namespace::Type, "^::app::Author")
      .expect("`Author`");
    let mut plan = Plan::new(&analysis);
    plan.hold_as(
      author,
      HeldType::new(parse_quote!(url::Url)).with_info(TypeInfo::new().with_copy(true)),
    );
    let output = run_with(&Base::new(waive_query_root()), plan, &[], &analysis);
    (conflicts(&output), output.file().is_some(), text)
  };

  // Two facts of one thing that differ.
  let (found, _, text) = run("view: \"&str\", via: \"url::Url::as_str\"");
  let [report] = found.as_slice() else {
    panic!("not one: {found:#?}");
  };
  assert_eq!(report.at, text.find("view:").expect("the argument"));

  // Two that agree are one record.
  let (found, written, _) = run("copy: true");
  assert!(found.is_empty() && written, "{found:#?}");

  // A fact that the plan does not state joins it.
  let (found, written, _) = run("literal: \"crate::url\"");
  assert!(found.is_empty() && written, "{found:#?}");
}

#[test]
fn a_stated_packages_strings_are_spelled_from_outside() {
  let options = stating(&[("ops", "::ops_items")]);
  for (said, refused) in [
    ("view: \"&str\", via: \"crate::as_str\"", Some("via:")),
    ("literal: \"parse\"", Some("literal:")),
    ("view: \"&str\", via: \"::ops_items::as_str\"", None),
  ] {
    let ops = format!(
      "use ^::codegen::rust\n\
       scalar S @extern(lang: \"rust\", type: \"::ops_items::S\") @rust({said})\n"
    );
    let analysis = analyze_all(&[("app", "type Q { n: Int }\n"), ("ops", &ops)]);
    let output = generate(&analysis, &options);
    let found: Vec<usize> = output
      .diagnostics()
      .iter()
      .filter(|report| report.code() == DiagnosticKind::InvalidRustType.code())
      .map(|report| report.primary().span().expect("a span").start())
      .collect();
    let expected: Vec<usize> = refused
      .map(|argument| ops.find(argument).expect("the argument"))
      .into_iter()
      .collect();
    assert_eq!(found, expected, "{said}: {:#?}", output.diagnostics());
    assert_eq!(output.file().is_some(), refused.is_none(), "{said}");
  }
}
