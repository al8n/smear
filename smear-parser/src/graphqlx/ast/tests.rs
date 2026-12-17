use std::vec::Vec;

use tokora::{
  span::{AsSpan, IntoSpan},
  utils::IntoComponents,
};

use super::{
  Argument, BooleanValue, DefinitionName, DefinitionTypeGenerics, DefinitionTypeParam,
  ExecutableDefinitionName, ExecutableDefinitionTypeGenerics, ExtensionName, ExtensionTypeGenerics,
  ExtensionTypeParam, Field, InputValue, Name, OperationType, Path, PathRoot, Selection, TypePath,
  UseDefinition, UsePrefix, UseTree, UseTreeComponents, UseTreeKind, WhereClause, WherePredicate,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct CustomSpan(u8);

/// A span of the test's own, taking the obligation in the one line a consumer would
/// write. A `Span` sits in a leaf position on every value carrier, so it answers the
/// same question the source representation does (`al8n/smear#176`).
impl crate::value::Leaf for CustomSpan {}

fn name(span: u8, source: &'static str) -> Name<&'static str, CustomSpan> {
  Name::new(CustomSpan(span), source)
}

fn path(span: u8, source: &'static str) -> Path<&'static str, CustomSpan> {
  Path::new(
    CustomSpan(span),
    PathRoot::Relative,
    Vec::from([name(span, source)]),
  )
}

#[test]
fn generic_definition_and_where_aliases_preserve_custom_spans() {
  let parameter: DefinitionTypeParam<&str, CustomSpan> =
    DefinitionTypeParam::new(CustomSpan(1), name(1, "T"), None);
  let generics: DefinitionTypeGenerics<&str, CustomSpan> =
    DefinitionTypeGenerics::new(CustomSpan(2), Vec::from([parameter]));
  let definition: DefinitionName<&str, CustomSpan> =
    DefinitionName::new(CustomSpan(3), name(3, "Result"), Some(generics));
  assert_eq!(definition.as_span(), &CustomSpan(3));
  assert_eq!(definition.name().source(), &"Result");
  assert_eq!(
    definition.generics().unwrap().params()[0].name().source(),
    &"T"
  );

  let extension_parameter: ExtensionTypeParam<&str, CustomSpan> =
    ExtensionTypeParam::new(CustomSpan(4), name(4, "String"));
  let extension_generics: ExtensionTypeGenerics<&str, CustomSpan> =
    ExtensionTypeGenerics::new(CustomSpan(5), Vec::from([extension_parameter]));
  let extension: ExtensionName<&str, CustomSpan> =
    ExtensionName::new(CustomSpan(6), path(6, "Box"), Some(extension_generics));
  assert_eq!(extension.path().segments()[0].source(), &"Box");
  assert_eq!(
    extension.generics().unwrap().params()[0].name().source(),
    &"String"
  );

  let bounded: TypePath<&str, CustomSpan> = TypePath::new(CustomSpan(7), path(7, "T"), None);
  let bound: TypePath<&str, CustomSpan> = TypePath::new(CustomSpan(8), path(8, "Node"), None);
  let predicate: WherePredicate<&str, CustomSpan> =
    WherePredicate::new(CustomSpan(9), bounded, Vec::from([bound]));
  let clause: WhereClause<&str, CustomSpan> =
    WhereClause::new(CustomSpan(10), Vec::from([predicate]));
  assert_eq!(clause.as_span(), &CustomSpan(10));
  assert_eq!(
    clause.predicates()[0].bounded_type().path().segments()[0].source(),
    &"T"
  );
}

#[test]
fn executable_selection_and_use_nodes_keep_their_span_type() {
  let value: InputValue<&str, CustomSpan> =
    InputValue::Boolean(BooleanValue::new(CustomSpan(1), true));
  let argument = Argument::new(CustomSpan(2), name(2, "enabled"), value);
  assert_eq!(argument.as_span(), &CustomSpan(2));
  assert_eq!(argument.value().as_span(), &CustomSpan(1));

  let field = Field::new(CustomSpan(3), None, name(3, "viewer"), None, None, None);
  let selection: Selection<&str, CustomSpan> = Selection::Field(field);
  assert_eq!(selection.into_span(), CustomSpan(3));

  let executable_generics: ExecutableDefinitionTypeGenerics<&str, CustomSpan> =
    ExecutableDefinitionTypeGenerics::new(CustomSpan(4), Vec::from([name(4, "T")]));
  let executable_name: ExecutableDefinitionName<&str, CustomSpan> = ExecutableDefinitionName::new(
    CustomSpan(5),
    name(5, "UserFields"),
    Some(executable_generics),
  );
  assert_eq!(
    executable_name.generics().unwrap().params()[0].source(),
    &"T"
  );

  let tree = UseTree::new(
    CustomSpan(6),
    UsePrefix::Path(path(6, "User")),
    UseTreeKind::Simple(Some(name(6, "Account"))),
  );
  let item = UseDefinition::new(CustomSpan(8), tree.clone());
  assert_eq!(item.as_span(), &CustomSpan(8));
  assert_eq!(item.tree().as_span(), &CustomSpan(6));
  assert_eq!(
    tree.into_components(),
    UseTreeComponents {
      span: CustomSpan(6),
      prefix: UsePrefix::Path(path(6, "User")),
      kind: UseTreeKind::Simple(Some(name(6, "Account"))),
    }
  );

  let operation = OperationType::Query(CustomSpan(7));
  assert_eq!(operation.as_str(), "query");
  assert_eq!(operation.into_span(), CustomSpan(7));
}

/// Each GraphQLx value enum is 96 bytes: its two largest payloads, a string literal and an enum
/// value's path, are 88 bytes each, and a tag stands beside them. A payload that outgrew them would
/// make every value larger, in a document that never writes one, and an executable document holds a
/// constant value too, in a variable's default.
#[cfg(target_pointer_width = "64")]
#[test]
fn each_value_enum_is_the_size_of_its_largest_payload_and_a_tag() {
  use super::ConstInputValue;

  assert_eq!(
    core::mem::size_of::<InputValue<&str>>(),
    96,
    "the input value"
  );
  assert_eq!(
    core::mem::size_of::<ConstInputValue<&str>>(),
    96,
    "the constant input value"
  );
}

/// The item carriers part 3 moves, each pinned at the size its fields make, so that a default added
/// to one shows as the eight bytes of its `Option<Box<…>>` and nothing more.
///
/// The fields, at `&str` on a 64-bit target: a span is 16 bytes; a `Name` 40 (its status, span and
/// slice); a string literal 88, and its `Option` the same through the literal's niche; a
/// `DefinitionName` 96 (a span, a name and an optional parameter list); a `Type` 136, its path's;
/// and every clause that is a span and a list, an `implements` clause, a directive list, an
/// argument list, a `where` clause, an enum's values, 40, and its `Option` the same. A constrained
/// body is 96: a span, an optional `where` clause and its own 40.
#[cfg(target_pointer_width = "64")]
#[test]
fn each_item_carrier_is_the_size_its_fields_make() {
  use super::{
    DocumentItem, EnumTypeDefinition, FieldDefinition, InterfaceTypeDefinition,
    ScalarTypeDefinition, TypeDefinition, TypeSystemItem, UnionTypeDefinition,
  };

  assert_eq!(
    [
      ("field", core::mem::size_of::<FieldDefinition<&str>>()),
      ("scalar", core::mem::size_of::<ScalarTypeDefinition<&str>>()),
      ("enum", core::mem::size_of::<EnumTypeDefinition<&str>>()),
      ("union", core::mem::size_of::<UnionTypeDefinition<&str>>()),
      (
        "interface",
        core::mem::size_of::<InterfaceTypeDefinition<&str>>()
      ),
      (
        "type definition",
        core::mem::size_of::<TypeDefinition<&str>>()
      ),
      (
        "type-system item",
        core::mem::size_of::<TypeSystemItem<&str>>()
      ),
      ("document item", core::mem::size_of::<DocumentItem<&str>>()),
    ],
    [
      // A span and an optional description around a span, a name, an optional argument list, a
      // type, an optional boxed default and an optional directive list:
      // 16 + 88 + 16 + 40 + 40 + 136 + 8 + 40.
      ("field", 384),
      // A span, a definition name, an optional `implements` clause, directive list and `where`
      // clause, and an optional boxed default: 16 + 96 + 3 × 40 + 8.
      ("scalar", 240),
      // The same, with an optional value list in place of the `where` clause.
      ("enum", 240),
      // A span, a definition name, an optional `implements` clause and directive list, an optional
      // constrained member list, and an optional boxed default: 16 + 96 + 2 × 40 + 96 + 8.
      ("union", 296),
      // The same, with an optional constrained field list in place of the members.
      ("interface", 296),
      // A tag beside the largest of its six payloads, an interface or a union, at 296: no payload
      // offers a niche the five others fit around.
      ("type definition", 304),
      // A described definition, which is the largest payload: a span, an optional description and
      // a type-system definition of 304, its type definition's, whose tag is the niche a 296-byte
      // directive definition fits behind. A niche of the described definition is one the other
      // three payloads fit beside.
      ("type-system item", 408),
      // A described definition again, whose definition may now be executable: a fragment's 448
      // bytes are the largest payload, and its niche is the one the others fit behind.
      ("document item", 552),
    ],
  );
}
