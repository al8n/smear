use quote::ToTokens;
use smear_compiler::graphqlx::{DefId, MemberId, Model, Namespace};
use syn::{Type, parse_quote};

use crate::{
  CodegenOptions,
  test_support::{analyze, begin},
};

fn field_ty(tables: &crate::driver::Tables, model: &Model, owner: &str, name: &str) -> Type {
  let def: DefId = model
    .lookup(Namespace::Type, owner)
    .unwrap_or_else(|| panic!("no type `{owner}`"));
  let member: MemberId = model
    .def(def)
    .fields()
    .into_iter()
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{owner}.{name}`"));
  tables
    .field_type(member)
    .unwrap_or_else(|| panic!("no RustType for `{owner}.{name}`"))
    .ty()
    .clone()
}

fn ty_str(ty: &Type) -> String {
  ty.to_token_stream().to_string()
}

#[test]
fn option_vec_and_heap_wrap_outside_in() {
  let analysis = analyze(&[(
    "schema.graphqlx",
    "type Item { id: ID }\n\
     type Query {\n\
       optListReqElem: [Int!]\n\
       reqListOptElem: [Int]!\n\
       heapOpt: Item @heap\n\
       heapReq: Item! @heap\n\
       heapList: [Item!]! @heap\n\
     }\n",
  )]);
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let (tables, reported) = begin(&analysis, &CodegenOptions::new());
  assert!(reported.is_empty(), "{reported:#?}");
  let model = analysis.model();

  assert_eq!(
    ty_str(&field_ty(&tables, model, "^::app::Query", "optListReqElem")),
    ty_str(&parse_quote!(
      ::core::option::Option<::std::vec::Vec<::core::primitive::i32>>
    ))
  );
  assert_eq!(
    ty_str(&field_ty(&tables, model, "^::app::Query", "reqListOptElem")),
    ty_str(&parse_quote!(
      ::std::vec::Vec<::core::option::Option<::core::primitive::i32>>
    ))
  );
  assert_eq!(
    ty_str(&field_ty(&tables, model, "^::app::Query", "heapOpt")),
    ty_str(&parse_quote!(
      ::core::option::Option<::std::boxed::Box<super::app::Item>>
    ))
  );
  assert_eq!(
    ty_str(&field_ty(&tables, model, "^::app::Query", "heapReq")),
    ty_str(&parse_quote!(::std::boxed::Box<super::app::Item>))
  );
  assert_eq!(
    ty_str(&field_ty(&tables, model, "^::app::Query", "heapList")),
    ty_str(&parse_quote!(
      ::std::boxed::Box<::std::vec::Vec<super::app::Item>>
    ))
  );
}
