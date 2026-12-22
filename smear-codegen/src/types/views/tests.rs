use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace, schema};
use syn::{Type, parse_quote};
use tokora::diagnostic::Diagnose;
use vitrina_codegen::{PinnedView, ViewSpec};

use crate::{
  CodegenOptions, Derives, DiagnosticKind, Role, RoleView, RustType, Shape,
  test_support::{analyze, analyze_with_base, begin, generate},
};

fn waive_query_root() -> CodegenOptions {
  CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
}

fn field_rt<'t>(
  tables: &'t crate::driver::Tables,
  model: &Model,
  owner: &str,
  name: &str,
) -> &'t RustType {
  let def: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let view = model.def(def);
  let member: MemberId = view
    .fields()
    .into_iter()
    .chain(view.input_fields())
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"));
  tables
    .field_type(member)
    .unwrap_or_else(|| panic!("no RustType for `{owner}.{name}`"))
}

fn ty_str(ty: &Type) -> String {
  ty.to_token_stream().to_string()
}

#[test]
fn views_follow_section_5_5_row_by_row() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Custom @extern(lang: \"rust\", type: \"crate::Custom\")\n\
     enum Color { RED }\n\
     type Inner { x: Int }\n\
     input Choice @oneOf { a: Int  b: String }\n\
     input Holder { valEnum: Choice! }\n\
     type Query {\n\
       prim: Int!\n\
       unitEnum: Color!\n\
       obj: Inner!\n\
       strField: String!\n\
       bytesField: bytes!\n\
       stdStr: String! @repr(lang: \"rust\", type: \"String\")\n\
       custom: Custom!\n\
       mapField: HashMap<string, Int>!\n\
       boxed: Inner! @heap\n\
       list: [Int!]!\n\
       optPrim: Int\n\
       optObj: Inner\n\
       optStr: String\n\
       optStdStr: String @repr(lang: \"rust\", type: \"String\")\n\
       optList: [Int!]\n\
       optBoxed: Inner @heap\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let rt = |name| field_rt(&tables, model, "^::app::Query", name);

  let by_copy = RoleView::new(ViewSpec::ByCopy, true);
  let by_ref = RoleView::new(ViewSpec::ByRef, true);
  let as_ref = RoleView::new(ViewSpec::AsRef, true);
  let trait_const = RoleView::new(ViewSpec::Trait, true);

  // Copy built-in & unit enum with Copy.
  for name in ["prim", "unitEnum"] {
    assert_eq!(rt(name).view(Role::Get), &by_copy, "{name}");
    assert_eq!(rt(name).view(Role::Mut), &by_ref, "{name}");
    assert_eq!(rt(name).view(Role::Ref), &by_ref, "{name}");
    assert_eq!(rt(name).view(Role::RefMut), &by_ref, "{name}");
  }

  // Generated struct, value enum, custom opaque type, map.
  for name in ["obj", "custom", "mapField"] {
    assert_eq!(rt(name).view(Role::Get), &by_ref, "{name}");
    assert_eq!(rt(name).view(Role::Mut), &by_ref, "{name}");
  }
  let val_enum = field_rt(&tables, model, "^::app::Holder", "valEnum");
  assert_eq!(val_enum.view(Role::Get), &by_ref, "valEnum");
  assert_eq!(val_enum.view(Role::Mut), &by_ref, "valEnum");

  // Packvec string & bytes: pinned, non-const get, const ByRef mut.
  assert_eq!(
    rt("strField").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&::core::primitive::str),
        parse_quote!(<::packvec::Utf8Bytes>::as_str),
      )),
      false,
    )
  );
  assert_eq!(rt("strField").view(Role::Mut), &by_ref);
  assert_eq!(
    rt("bytesField").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&[::core::primitive::u8]),
        parse_quote!(<::packvec::Bytes>::as_slice),
      )),
      false,
    )
  );

  // Recorded std String: pinned, const get, const ByRef mut.
  assert_eq!(
    rt("stdStr").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&::core::primitive::str),
        parse_quote!(::std::string::String::as_str),
      )),
      true,
    )
  );

  // Box<T>: Trait (BoxViewer / BoxMutViewer), const.
  assert_eq!(rt("boxed").view(Role::Get), &trait_const);
  assert_eq!(rt("boxed").view(Role::Mut), &trait_const);
  assert_eq!(rt("boxed").view(Role::Ref), &by_ref);

  // Vec<T>: Pinned Vec::as_slice / Vec::as_mut_slice, const.
  assert_eq!(
    rt("list").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&[::core::primitive::i32]),
        parse_quote!(::std::vec::Vec::as_slice),
      )),
      true,
    )
  );
  assert_eq!(
    rt("list").view(Role::Mut),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&mut [::core::primitive::i32]),
        parse_quote!(::std::vec::Vec::as_mut_slice),
      )),
      true,
    )
  );

  // Option<Copy>: ByCopy get, AsRef mut/ref/ref_mut.
  assert_eq!(rt("optPrim").view(Role::Get), &by_copy);
  assert_eq!(rt("optPrim").view(Role::Mut), &as_ref);
  assert_eq!(rt("optPrim").view(Role::Ref), &as_ref);
  assert_eq!(rt("optPrim").view(Role::RefMut), &as_ref);

  // Option<ByRef>: AsRef everywhere.
  assert_eq!(rt("optObj").view(Role::Get), &as_ref);
  assert_eq!(rt("optObj").view(Role::Mut), &as_ref);

  // Option<Pinned>: inside_option pinned get, AsRef mut.
  assert_eq!(
    rt("optStr").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(
        PinnedView::new(
          parse_quote!(&::core::primitive::str),
          parse_quote!(<::packvec::Utf8Bytes>::as_str),
        )
        .with_inside_option(true),
      ),
      false,
    )
  );
  assert_eq!(rt("optStr").view(Role::Mut), &as_ref);

  assert_eq!(
    rt("optStdStr").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(
        PinnedView::new(
          parse_quote!(&::core::primitive::str),
          parse_quote!(::std::string::String::as_str),
        )
        .with_inside_option(true),
      ),
      true,
    )
  );

  assert_eq!(
    rt("optList").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(
        PinnedView::new(
          parse_quote!(&[::core::primitive::i32]),
          parse_quote!(::std::vec::Vec::as_slice),
        )
        .with_inside_option(true),
      ),
      true,
    )
  );
  assert_eq!(rt("optList").view(Role::Mut), &as_ref);

  // Option<Box<T>>: Trait (OptionBoxViewer / OptionBoxMutViewer) get & mut, AsRef ref & ref_mut.
  assert_eq!(rt("optBoxed").view(Role::Get), &trait_const);
  assert_eq!(rt("optBoxed").view(Role::Mut), &trait_const);
  assert_eq!(rt("optBoxed").view(Role::Ref), &as_ref);
  assert_eq!(rt("optBoxed").view(Role::RefMut), &as_ref);
}

#[test]
fn a_unit_enum_without_copy_views_by_ref() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "enum Color { RED }\ntype Box { color: Color!  maybe: Color }\n",
  )]);
  let options = waive_query_root()
    .with_derives(Derives::new().with_unit_enums([parse_quote!(Debug), parse_quote!(Clone)]));
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let color = field_rt(&tables, model, "^::app::Box", "color");
  let maybe = field_rt(&tables, model, "^::app::Box", "maybe");

  assert!(!color.is_copy());
  assert_eq!(color.view(Role::Get), &RoleView::new(ViewSpec::ByRef, true));
  assert!(!maybe.is_copy());
  assert_eq!(maybe.view(Role::Get), &RoleView::new(ViewSpec::AsRef, true));
}

#[test]
fn shapes_follow_the_outermost_wrapper() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Item { id: ID }\n\
     type Query {\n\
       plain: Item!\n\
       flag: Boolean!\n\
       optFlag: Boolean\n\
       vecField: [Item]!\n\
       mapField: HashMap<string, Int>!\n\
       setField: BTreeSet<string>!\n\
       optMap: HashMap<string, Int>\n\
       routedPlain: [Int]! @repr(lang: \"rust\", type: \"crate::MyList\")\n\
       routedOpt: [Int] @repr(lang: \"rust\", type: \"crate::MyList\")\n\
       routedMap: String! @repr(lang: \"rust\", type: \"std::collections::HashMap<String, i32>\")\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let shape = |name| field_rt(&tables, model, "^::app::Query", name).shape();

  assert_eq!(shape("plain"), &Shape::Plain);
  assert_eq!(shape("flag"), &Shape::Bool);
  assert!(
    matches!(shape("optFlag"), Shape::Option { inner } if ty_str(inner) == ty_str(&parse_quote!(::core::primitive::bool)))
  );
  assert!(
    matches!(shape("vecField"), Shape::Vec { element } if ty_str(element) == ty_str(&parse_quote!(::core::option::Option<super::app::Item>)))
  );
  assert!(matches!(
    shape("mapField"),
    Shape::Map { key: Some(k), value: Some(v) }
      if ty_str(k) == ty_str(&parse_quote!(::packvec::Utf8Bytes))
      && ty_str(v) == ty_str(&parse_quote!(::core::option::Option<::core::primitive::i32>))
  ));
  assert!(matches!(
    shape("setField"),
    Shape::Set { member: Some(m) } if ty_str(m) == ty_str(&parse_quote!(::packvec::Utf8Bytes))
  ));
  assert!(matches!(shape("optMap"), Shape::Option { .. }));
  assert_eq!(shape("routedPlain"), &Shape::Plain);
  assert!(matches!(shape("routedOpt"), Shape::Option { .. }));
  // CG11: a routed position whose Rust type is a recorded collection states no key/value types.
  assert_eq!(
    shape("routedMap"),
    &Shape::Map {
      key: None,
      value: None
    }
  );
}

#[test]
fn copy_and_default_follow_section_5_2() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "enum Color { RED }\n\
     type Inner { id: ID }\n\
     type Query {\n\
       prim: Int!\n\
       nz: NonZeroU32!\n\
       optNz: NonZeroU32\n\
       strField: String!\n\
       obj: Inner!\n\
       optObj: Inner\n\
       unitEnum: Color!\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let rt = |name| field_rt(&tables, model, "^::app::Query", name);

  assert!(rt("prim").is_copy() && rt("prim").is_default());
  assert!(rt("nz").is_copy() && !rt("nz").is_default());
  assert!(rt("optNz").is_copy() && rt("optNz").is_default());
  assert!(!rt("strField").is_copy() && rt("strField").is_default());
  assert!(!rt("obj").is_copy() && !rt("obj").is_default());
  assert!(!rt("optObj").is_copy() && rt("optObj").is_default());
  assert!(rt("unitEnum").is_copy() && !rt("unitEnum").is_default());
}

#[test]
fn primitive_shadowing_type_param_does_not_select_concrete_vec_u8_view() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "scalar Bag<T> @extern(lang: \"rust\", type: \"::std::vec::Vec\")\n\
     type Concrete { data: Bag<u8!>! }\n\
     type Holder<u8> { data: Bag<u8>! }\n\
     type Projected<u8> { data: Bag<u8!>! }\n\
     type Query { ok: Int }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  // Concrete `Bag<u8!>` matches the built-in `Vec<u8>` byte-slice view.
  assert_eq!(
    field_rt(&tables, model, "^::app::Concrete", "data").view(Role::Get),
    &RoleView::new(
      ViewSpec::Pinned(PinnedView::new(
        parse_quote!(&[::core::primitive::u8]),
        parse_quote!(::std::vec::Vec::as_slice),
      )),
      true,
    )
  );

  // Generic parameters named `u8` shadow the primitive and must view by reference, not `&[u8]`.
  let by_ref = RoleView::new(ViewSpec::ByRef, true);
  assert_eq!(
    field_rt(&tables, model, "^::app::Holder", "data").view(Role::Get),
    &by_ref
  );
  assert_eq!(
    field_rt(&tables, model, "^::app::Projected", "data").view(Role::Get),
    &by_ref
  );
}

#[test]
fn a_presence_is_viewed_as_an_option_is() {
  let options = waive_query_root();
  let analysis = analyze_with_base(
    &[(
      "schema.graphqlx",
      "use ^::codegen::rust\n\
       enum Color { RED }\n\
       input Other { x: Int }\n\
       input I @rust(presence: true) {\n\
         a: Int\n\
         color: Color\n\
         text: String\n\
         data: bytes\n\
         std: String @repr(lang: \"rust\", type: \"String\")\n\
         list: [Int]\n\
         boxed: Int @heap\n\
         own: String @repr(lang: \"rust\", type: \"crate::Text\")\n\
         other: Other\n\
         back: I\n\
       }\n\
       input D<T> { x: T @rust(presence: true) }\n",
    )],
    &options,
  );
  let (tables, reported) = begin(&analysis, &options);
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();
  let pinned = |ty: Type, func: syn::ExprPath, constness: bool| {
    RoleView::new(ViewSpec::Pinned(PinnedView::new(ty, func)), constness)
  };

  // Each field, the type inside its `Presence`, whether that is `Copy`, and the view it derefs to.
  let rows: [(&str, &str, Type, bool, Option<Type>); 11] = [
    ("I", "a", parse_quote!(::core::primitive::i32), true, None),
    ("I", "color", parse_quote!(super::app::Color), true, None),
    (
      "I",
      "text",
      parse_quote!(::packvec::Utf8Bytes),
      false,
      Some(parse_quote!(&::core::primitive::str)),
    ),
    (
      "I",
      "data",
      parse_quote!(::packvec::Bytes),
      false,
      Some(parse_quote!(&[::core::primitive::u8])),
    ),
    (
      "I",
      "std",
      parse_quote!(::std::string::String),
      false,
      Some(parse_quote!(&::core::primitive::str)),
    ),
    (
      "I",
      "list",
      parse_quote!(::std::vec::Vec<::core::option::Option<::core::primitive::i32>>),
      false,
      Some(parse_quote!(
        &[::core::option::Option<::core::primitive::i32>]
      )),
    ),
    (
      "I",
      "boxed",
      parse_quote!(::std::boxed::Box<::core::primitive::i32>),
      false,
      Some(parse_quote!(&::core::primitive::i32)),
    ),
    ("I", "own", parse_quote!(crate::Text), false, None),
    ("I", "other", parse_quote!(super::app::Other), false, None),
    (
      "I",
      "back",
      parse_quote!(::std::boxed::Box<super::app::I>),
      false,
      Some(parse_quote!(&super::app::I)),
    ),
    ("D", "x", parse_quote!(T::NonNull), false, None),
  ];
  for (owner, name, inner, copy, derefs) in rows {
    let ty = field_rt(&tables, model, &format!("^::app::{owner}"), name);
    assert_eq!(
      ty.shape(),
      &Shape::Presence {
        inner: inner.clone()
      },
      "{name}"
    );
    assert_eq!(ty.is_copy(), copy, "{name}");
    assert!(ty.is_default(), "{name}");

    let by_ref = pinned(
      parse_quote!(::vitrina::Presence<&#inner>),
      parse_quote!(::vitrina::Presence::as_ref),
      true,
    );
    let by_mut = pinned(
      parse_quote!(::vitrina::Presence<&mut #inner>),
      parse_quote!(::vitrina::Presence::as_mut),
      true,
    );
    let get = match derefs {
      _ if copy => RoleView::new(ViewSpec::ByCopy, true),
      Some(view) => pinned(
        parse_quote!(::vitrina::Presence<#view>),
        parse_quote!(::vitrina::Presence::as_deref),
        false,
      ),
      None => by_ref.clone(),
    };
    assert_eq!(ty.view(Role::Get), &get, "{name}");
    assert_eq!(ty.view(Role::Mut), &by_mut, "{name}");
    assert_eq!(ty.view(Role::Ref), &by_ref, "{name}");
    assert_eq!(ty.view(Role::RefMut), &by_mut, "{name}");
  }
}

/// The tables of `body`, a schema that writes `@rust`, which must report nothing.
fn tables_of(body: &str) -> (smear_compiler::graphqlx::Analysis, crate::driver::Tables) {
  let text = format!("use ^::codegen::rust\n{body}");
  let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &waive_query_root());
  let (tables, reported) = begin(&analysis, &waive_query_root());
  assert!(reported.is_empty(), "{reported:#?}");
  (analysis, tables)
}

/// The function and the view type that `rt`'s getter is pinned to, printed; `None` for a view that
/// is not pinned.
fn pinned(rt: &RustType) -> Option<(String, String)> {
  match rt.view(Role::Get).spec() {
    ViewSpec::Pinned(view) => Some((view.func().to_token_stream().to_string(), ty_str(view.ty()))),
    _ => None,
  }
}

/// What [`pinned`] answers for the function `function` and the view type `view`.
fn through(function: &str, view: Type) -> Option<(String, String)> {
  let function: syn::ExprPath = syn::parse_str(function).expect("a path");
  Some((function.to_token_stream().to_string(), ty_str(&view)))
}

/// The diagnostics of `body` of the kind `kind`, by where each starts in the text, and the text.
fn placed(body: &str, kind: DiagnosticKind) -> (String, Vec<usize>) {
  let text = format!("use ^::codegen::rust\n{body}");
  let analysis = analyze_with_base(&[("schema.graphqlx", &text)], &waive_query_root());
  let output = generate(&analysis, &waive_query_root());
  let found = output
    .diagnostics()
    .iter()
    .filter(|report| report.code() == kind.code())
    .map(|report| report.primary().span().expect("a span").start())
    .collect();
  (text, found)
}

/// A scalar of `url::Url` that views as its `str`.
const URL: &str = "scalar Url @extern(lang: \"rust\", type: \"url::Url\") \
                   @rust(view: \"&str\", via: \"url::Url::as_str\")\n";

#[test]
fn a_recorded_view_follows_the_rust_type() {
  let (analysis, tables) = tables_of(&format!(
    "{URL}type Query {{\n\
       a: Url!\n\
       b: Url\n\
       c: String! @repr(lang: \"rust\", type: \"::url::Url\")\n\
       d: [Url!]!\n\
       e: Url! @heap\n\
     }}\n"
  ));
  let model = analysis.model();
  let rt = |name| field_rt(&tables, model, "^::app::Query", name);
  let as_str = || through("url::Url::as_str", parse_quote!(&::core::primitive::str));

  assert_eq!(pinned(rt("a")), as_str());
  assert_eq!(pinned(rt("b")), as_str());
  assert_eq!(pinned(rt("c")), as_str());
  assert_eq!(
    pinned(rt("d")).map(|(_, view)| view),
    Some(ty_str(&parse_quote!(&[url::Url])))
  );
  // A `Box` views as `&T`.
  assert!(matches!(rt("e").view(Role::Get).spec(), ViewSpec::Trait));
}

#[test]
fn one_type_views_in_one_way() {
  let scalars = "scalar ByteBag @extern(lang: \"rust\", type: \"crate::Bag<u8>\") \
                 @rust(view: \"&[u8]\", via: \"crate::bytes\")\n\
                 scalar Bag<T> @extern(lang: \"rust\", type: \"crate::Bag\") \
                 @rust(literal: \"crate::bag\")\n";
  let (analysis, tables) = tables_of(&format!(
    "{scalars}type Query {{ a: ByteBag!  b: Bag<u8!>!  p: P<Int> }}\ntype P<T> {{ c: Bag<T>! }}\n"
  ));
  let model = analysis.model();
  let rt = |owner, name| field_rt(&tables, model, owner, name);
  let bytes = || through("crate::bytes", parse_quote!(&[::core::primitive::u8]));

  assert_eq!(pinned(rt("^::app::Query", "a")), bytes());
  assert_eq!(pinned(rt("^::app::Query", "b")), bytes());
  assert!(matches!(
    rt("^::app::P", "c").view(Role::Get).spec(),
    ViewSpec::ByRef
  ));

  // The whole type's record is the narrower, and it has no constructor.
  let body = format!("{scalars}input I {{ b: Bag<u8!>! = 1 }}\n");
  let (_, found) = placed(&body, DiagnosticKind::UnloweredValue);
  assert_eq!(found.len(), 1);
}

#[test]
fn a_generic_scalar_has_no_view() {
  let body = "scalar Bag<T> @extern(lang: \"rust\", type: \"crate::Bag\") \
              @rust(view: \"&[T]\", via: \"crate::Bag::as_slice\")\n";
  let (text, found) = placed(body, DiagnosticKind::Unsupported);
  assert_eq!(found, [text.find("view:").expect("the argument")]);
}

#[test]
fn a_recorded_view_does_not_reach_inside_a_presence() {
  let (analysis, tables) = tables_of(&format!(
    "{URL}input I {{ a: Url @rust(presence: true)  b: String @rust(presence: true) }}\n"
  ));
  let model = analysis.model();
  let view = |name| pinned(field_rt(&tables, model, "^::app::I", name)).map(|(_, view)| view);

  assert_eq!(
    view("a"),
    Some(ty_str(&parse_quote!(::vitrina::Presence<&url::Url>)))
  );
  assert_eq!(
    view("b"),
    Some(ty_str(&parse_quote!(
      ::vitrina::Presence<&::core::primitive::str>
    )))
  );
}

#[test]
fn no_item_captures_a_name_of_a_fact() {
  let text = "use ^::codegen::rust\n\
              type String { a: Int }\n\
              type u8 { a: Int }\n\
              scalar S @extern(lang: \"rust\", type: \"crate::S\") \
              @rust(view: \"&[u8]\", via: \"String::as_bytes\", literal: \"String::from\")\n\
              input I { s: S! = \"x\" }\n";
  let analysis = analyze_with_base(&[("schema.graphqlx", text)], &waive_query_root());
  let output = generate(&analysis, &waive_query_root());
  let file = output
    .file()
    .unwrap_or_else(|| panic!("no file: {:#?}", output.diagnostics()));
  let compact: std::string::String = file.split_whitespace().collect();
  for absolute in [
    "&[::core::primitive::u8]",
    "::std::string::String::as_bytes(",
    "::std::string::String::from(\"x\")",
  ] {
    assert!(compact.contains(absolute), "{absolute}:\n{file}");
  }
}
