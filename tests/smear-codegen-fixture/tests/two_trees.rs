use core::any::TypeId;

use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  app::{Scope as AppScope, app::Node},
  legacy::{Scope as LegacyScope, legacy::Article},
};

#[test]
fn two_trees_live_side_by_side() {
  assert_ne!(TypeId::of::<AppScope>(), TypeId::of::<LegacyScope>());

  let node = Node::new(10);
  assert_eq!(node.value(), 10);

  let article = Article::new(
    Utf8Bytes::from_static("a1"),
    Utf8Bytes::from_static("Two Trees"),
    vec![],
  )
  .with_tag(Utf8Bytes::from_static("fixture"));
  assert_eq!(article.id(), "a1");
  assert_eq!(article.title(), "Two Trees");
  assert_eq!(article.tags_len(), 1);
}
