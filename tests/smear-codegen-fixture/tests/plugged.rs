use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  Column,
  plugged::plugged::{Author, Post, PostColumns},
};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

#[test]
fn a_plugin_names_the_final_types() {
  let score: Column<Post, i64> = PostColumns::SCORE;
  let parent: Column<Post, Option<Author>> = PostColumns::PARENT;
  assert_eq!((score.name(), parent.name()), ("score", "parent"));
}

#[test]
fn a_plugin_moves_the_private_fields_out() {
  let post = Post::new(text("p"), 7, vec![text("a")], 3);
  let (id, score, tags, parent, extra) = post.into_row();
  assert_eq!((id, score, tags), (text("p"), 7, vec![text("a")]));
  assert!(parent.is_none());
  assert_eq!(extra, 3);
}
