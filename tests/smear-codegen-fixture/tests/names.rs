use packvec::{Bytes, Utf8Bytes};
use smear_codegen_fixture::names::{
  names::{
    Box as SchemaBox, None as SchemaNone, Option as SchemaOption, Result as SchemaResult,
    Scope as SchemaScope, Some as SchemaSome, TrickyEnum, TrickyFields, Vec as SchemaVec,
    bool as SchemaBool, i32 as SchemaI32, str::Entry,
  },
  packvec::Blob,
  vitrina::Marker,
};

#[test]
fn names_that_are_rusts_own_compile_and_answer() {
  let opt = SchemaOption::new(7);
  assert_eq!(opt.value(), 7);

  let v = SchemaVec::new(vec![1, 2]);
  assert_eq!(v.items(), &[1, 2]);

  let b = SchemaBox::new().with_boxed(std::boxed::Box::new(SchemaBox::new()));
  assert!(b.boxed().is_some());

  let r = SchemaResult::new(true);
  assert!(r.ok());

  let s = SchemaSome::new().with_inner(opt);
  assert_eq!(s.inner().map(SchemaOption::value), Some(7));

  let n = SchemaNone::new().with_empty(3);
  assert_eq!(n.empty(), Some(3));

  let sc = SchemaScope::new(Utf8Bytes::from_static("inner"));
  assert_eq!(sc.name(), "inner");

  let num = SchemaI32::new(42);
  assert_eq!(num.raw(), 42);

  let fl = SchemaBool::new(false);
  assert!(!fl.flag());

  let tricky = TrickyFields::new(
    Utf8Bytes::from_static("kind"),
    1,
    2,
    3,
    4,
    Entry::new(Utf8Bytes::from_static("ok")),
    Marker::new(Utf8Bytes::from_static("m1")),
    Blob::new(Bytes::from_static(b"\x01\x02")),
  );
  assert_eq!(tricky.type_(), "kind");
  assert_eq!(tricky.self_(), 1);
  assert_eq!(tricky.crate_(), 2);
  assert_eq!(tricky.super_(), 3);
  assert_eq!(*tricky.new_ref(), 4);
  assert_eq!(tricky.entry().label(), "ok");
  assert_eq!(tricky.dep_vitrina().id(), "m1");
  assert_eq!(tricky.dep_packvec().data(), b"\x01\x02");

  assert_eq!(TrickyEnum::Self_.as_str(), "Self");
  assert!(TrickyEnum::Self_.is_self());
  assert!(TrickyEnum::Ok.is_ok());
}
