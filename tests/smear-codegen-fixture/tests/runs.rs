use packvec::Utf8Bytes;
use smear_codegen_fixture::{
  api::{self, app::Paint},
  rows::app::{Author, AuthorRef, Color, Links, Post, PostFilter, Range, Upto},
};

fn text(text: &'static str) -> Utf8Bytes {
  Utf8Bytes::from_static(text)
}

fn post() -> Post {
  Post::new(
    text("p"),
    AuthorRef(7),
    Color::Green,
    Range::new(1, 5_000_000_000),
  )
}

#[test]
fn a_held_type_is_read_by_copy() {
  let post = post();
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
  let upto: Upto<Utf8Bytes> = Upto::new(text("z"));
  let filter = PostFilter::new().with_ids(upto);
  assert_eq!(filter.ids().map(|upto| upto.max().as_str()), Some("z"));
  let number: Upto = Upto::new(3);
  assert_eq!(number.max(), &3);
}

#[test]
fn a_post_of_one_tree_becomes_one_of_the_other() {
  let author = api::app::Author::new(text("a"), Vec::new());
  let post = api::app::Post::from((post(), (author, None)));
  assert_eq!((post.id(), post.author().id()), ("p", "a"));
  // One type in both trees, and as its own owner made it.
  assert_eq!(post.color(), Color::Green);
  let range: &Range = post.range();
  assert_eq!(range.max(), 5_000_000_000_i64);
}

#[test]
fn an_item_holds_what_the_other_tree_wrote() {
  let paint = Paint::new().with_least(Upto::new(3));
  assert_eq!(paint.c(), Some(Color::Green));
  assert_eq!(paint.least().map(|upto| *upto.max()), Some(3));
}
