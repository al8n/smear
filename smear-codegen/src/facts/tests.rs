use smear_compiler::graphqlx::{Collection, Tier};
use syn::{Path, Type, parse_quote};

use super::{Facts, NORMALIZE_VISITS, canonical, canonical_path, is_option_path, is_option_type};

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

  NORMALIZE_VISITS.with(|count| count.set(0));
  let key = canonical(&ty);
  let visits = NORMALIZE_VISITS.with(core::cell::Cell::get);

  assert_eq!(visits, DEPTH + 1, "each nested node must be visited once");
  assert!(key.as_str().contains("core :: primitive :: u8"), "{key:?}");
  assert!(key.as_str().starts_with("W < W <"), "{key:?}");
}
