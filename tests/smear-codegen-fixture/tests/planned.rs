use packvec::Utf8Bytes;
use smear_codegen_fixture::planned::planned::{Author, AuthorRef, Links, Post, PostFilter, Range};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

#[test]
fn a_held_type_is_read_by_copy() {
  let post = Post::new(text("p"), AuthorRef(7));
  let author: AuthorRef = post.author();
  assert_eq!(author, AuthorRef(7));
  assert_eq!(post.author(), author);
}

#[test]
fn an_item_has_the_members_the_plan_keeps() {
  // Each is all that its `new` takes.
  let _: Links = Links::new();
  assert_eq!(Author::new(text("a")).id(), "a");
}

#[test]
fn a_named_tree_takes_the_non_null_type() {
  let range: Range<Utf8Bytes> = Range::new(text("z"));
  let filter = PostFilter::new().with_ids(range);
  assert_eq!(filter.ids().map(|range| range.max().as_str()), Some("z"));
  let number: Range = Range::new(3);
  assert_eq!(number.max(), &3);
}
