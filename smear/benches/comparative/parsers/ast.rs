//! The parsers that build an AST, and `apollo-parser`'s tree beside them.

use std::hint::black_box;

use super::{Counts, Subject};

/// Parses, drops the result, and says whether it was accepted: the timed region of every subject.
macro_rules! timed {
  ($name:ident, $parse:expr, $accepted:expr) => {
    pub fn $name(source: &str) -> bool {
      let parsed = $parse(source);
      let accepted = $accepted(&parsed);
      drop(black_box(parsed));
      accepted
    }
  };
}

mod smear_ast {
  use core::alloc::Allocator;

  use smear::{
    lexer::limits::SyntacticLimits,
    parser::graphql::{
      ast::{
        ExecutableDefinition, ExecutableDocument, OperationDefinition, Selection, SelectionSet,
        TypeDefinition, TypeExtension, TypeSystemDefinition, TypeSystemDefinitionOrExtension,
        TypeSystemDocument, TypeSystemExtension,
      },
      error::GraphqlErrors,
      syntactic,
    },
  };

  use super::{super::arena::Arena, Counts, black_box};

  fn executable_document(source: &str) -> Result<ExecutableDocument<&str>, GraphqlErrors<&str>> {
    syntactic::parse(ExecutableDocument::<&str>::graphql, source)
  }

  fn type_system_document(source: &str) -> Result<TypeSystemDocument<&str>, GraphqlErrors<&str>> {
    syntactic::parse(TypeSystemDocument::<&str>::graphql, source)
  }

  timed!(executable, executable_document, Result::is_ok);
  timed!(type_system, type_system_document, Result::is_ok);

  /// The same with the tree in an arena, which has all of it back when the tree is dropped.
  pub fn executable_in_arena(source: &str) -> bool {
    Arena::lend(|arena| {
      let limits = SyntacticLimits::new();
      let parsed = syntactic::parse_in(ExecutableDocument::graphql, source, limits, arena);
      let accepted = parsed.is_ok();
      drop(black_box(parsed));
      accepted
    })
  }

  /// The same with the tree in an arena, which has all of it back when the tree is dropped.
  pub fn type_system_in_arena(source: &str) -> bool {
    Arena::lend(|arena| {
      let limits = SyntacticLimits::new();
      let parsed = syntactic::parse_in(TypeSystemDocument::graphql, source, limits, arena);
      let accepted = parsed.is_ok();
      drop(black_box(parsed));
      accepted
    })
  }

  fn selected<S, A: Allocator>(set: &SelectionSet<S, A>) -> usize {
    set
      .selections()
      .iter()
      .map(|selection| match selection {
        Selection::Field(field) => 1 + field.selection_set().map_or(0, selected),
        Selection::InlineFragment(fragment) => selected(fragment.selection_set()),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  pub fn check_executable(source: &str) -> Result<Counts, String> {
    let document = executable_document(source).map_err(|errors| format!("{errors:?}"))?;
    Ok(executable_counts(&document))
  }

  pub fn check_executable_in_arena(source: &str) -> Result<Counts, String> {
    Arena::lend(|arena| {
      let limits = SyntacticLimits::new();
      syntactic::parse_in(ExecutableDocument::graphql, source, limits, arena)
        .map(|document| executable_counts(&document))
        .map_err(|failure| format!("{failure:?}"))
    })
  }

  fn executable_counts<A: Allocator>(document: &ExecutableDocument<&str, A>) -> Counts {
    let fields = document
      .definitions()
      .iter()
      .map(|definition| match definition.node() {
        ExecutableDefinition::Operation(OperationDefinition::Named(operation)) => {
          selected(operation.selection_set())
        }
        ExecutableDefinition::Operation(OperationDefinition::Shorthand(set)) => selected(set),
        ExecutableDefinition::Fragment(fragment) => selected(fragment.selection_set()),
      })
      .sum();
    Counts {
      definitions: document.definitions().len(),
      fields: Some(fields),
    }
  }

  pub fn check_type_system(source: &str) -> Result<Counts, String> {
    let document = type_system_document(source).map_err(|errors| format!("{errors:?}"))?;
    Ok(type_system_counts(&document))
  }

  pub fn check_type_system_in_arena(source: &str) -> Result<Counts, String> {
    Arena::lend(|arena| {
      let limits = SyntacticLimits::new();
      syntactic::parse_in(TypeSystemDocument::graphql, source, limits, arena)
        .map(|document| type_system_counts(&document))
        .map_err(|failure| format!("{failure:?}"))
    })
  }

  fn type_system_counts<A: Allocator>(document: &TypeSystemDocument<&str, A>) -> Counts {
    let mut fields = 0;
    for definition in document.definitions() {
      fields += match definition {
        TypeSystemDefinitionOrExtension::Definition(definition) => match definition.node() {
          TypeSystemDefinition::Type(TypeDefinition::Object(object)) => object
            .fields_definition()
            .map_or(0, |fields| fields.field_definitions().len()),
          TypeSystemDefinition::Type(TypeDefinition::Interface(interface)) => interface
            .fields_definition()
            .map_or(0, |fields| fields.field_definitions().len()),
          TypeSystemDefinition::Type(TypeDefinition::InputObject(input)) => input
            .fields_definition()
            .map_or(0, |fields| fields.input_value_definitions().len()),
          _ => 0,
        },
        TypeSystemDefinitionOrExtension::Extension(extension) => match extension {
          TypeSystemExtension::Type(TypeExtension::Object(object)) => object
            .fields_definition()
            .map_or(0, |fields| fields.field_definitions().len()),
          TypeSystemExtension::Type(TypeExtension::Interface(interface)) => interface
            .fields_definition()
            .map_or(0, |fields| fields.field_definitions().len()),
          TypeSystemExtension::Type(TypeExtension::InputObject(input)) => input
            .fields_definition()
            .map_or(0, |fields| fields.input_value_definitions().len()),
          _ => 0,
        },
      };
    }
    Counts {
      definitions: document.definitions().len(),
      fields: Some(fields),
    }
  }
}

mod cynic {
  use cynic_parser::{
    executable::{ExecutableDefinition, Iter, Selection},
    type_system::{Definition, TypeDefinition},
  };

  use super::{Counts, black_box};

  timed!(
    executable,
    cynic_parser::parse_executable_document,
    Result::is_ok
  );
  timed!(
    type_system,
    cynic_parser::parse_type_system_document,
    Result::is_ok
  );

  fn selected<'a>(set: Iter<'a, Selection<'a>>) -> usize {
    set
      .map(|selection| match selection {
        Selection::Field(field) => 1 + selected(field.selection_set()),
        Selection::InlineFragment(fragment) => selected(fragment.selection_set()),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  pub fn check_executable(source: &str) -> Result<Counts, String> {
    let document =
      cynic_parser::parse_executable_document(source).map_err(|error| error.to_string())?;
    let mut counts = (0, 0);
    for definition in document.definitions() {
      counts.0 += 1;
      counts.1 += match definition {
        ExecutableDefinition::Operation(operation) => selected(operation.selection_set()),
        ExecutableDefinition::Fragment(fragment) => selected(fragment.selection_set()),
      };
    }
    Ok(Counts {
      definitions: counts.0,
      fields: Some(counts.1),
    })
  }

  pub fn check_type_system(source: &str) -> Result<Counts, String> {
    let document =
      cynic_parser::parse_type_system_document(source).map_err(|error| error.to_string())?;
    let mut counts = (0, 0);
    for definition in document.definitions() {
      counts.0 += 1;
      counts.1 += match definition {
        Definition::Type(ty) | Definition::TypeExtension(ty) => match ty {
          TypeDefinition::Object(object) => object.fields().count(),
          TypeDefinition::Interface(interface) => interface.fields().count(),
          TypeDefinition::InputObject(input) => input.fields().count(),
          _ => 0,
        },
        _ => 0,
      };
    }
    Ok(Counts {
      definitions: counts.0,
      fields: Some(counts.1),
    })
  }
}

/// `graphql-parser` and its fork in `graphql-tools` have one shape under two paths.
macro_rules! combine_family {
  () => {
    use root::{query, schema};

    use super::{Counts, black_box};

    fn query_document(source: &str) -> Result<query::Document<'_, &str>, query::ParseError> {
      query::parse_query::<&str>(source)
    }

    fn schema_document(source: &str) -> Result<schema::Document<'_, &str>, schema::ParseError> {
      schema::parse_schema::<&str>(source)
    }

    timed!(executable, query_document, Result::is_ok);
    timed!(type_system, schema_document, Result::is_ok);

    fn selected<'a>(set: &query::SelectionSet<'a, &'a str>) -> usize {
      set
        .items
        .iter()
        .map(|selection| match selection {
          query::Selection::Field(field) => 1 + selected(&field.selection_set),
          query::Selection::InlineFragment(fragment) => selected(&fragment.selection_set),
          query::Selection::FragmentSpread(_) => 0,
        })
        .sum()
    }

    pub fn check_executable(source: &str) -> Result<Counts, String> {
      let document = query_document(source).map_err(|error| error.to_string())?;
      let fields = document
        .definitions
        .iter()
        .map(|definition| match definition {
          query::Definition::Operation(operation) => match operation {
            query::OperationDefinition::SelectionSet(set) => selected(set),
            query::OperationDefinition::Query(query) => selected(&query.selection_set),
            query::OperationDefinition::Mutation(mutation) => selected(&mutation.selection_set),
            query::OperationDefinition::Subscription(subscription) => {
              selected(&subscription.selection_set)
            }
          },
          query::Definition::Fragment(fragment) => selected(&fragment.selection_set),
        })
        .sum();
      Ok(Counts {
        definitions: document.definitions.len(),
        fields: Some(fields),
      })
    }

    pub fn check_type_system(source: &str) -> Result<Counts, String> {
      let document = schema_document(source).map_err(|error| error.to_string())?;
      let fields = document
        .definitions
        .iter()
        .map(|definition| match definition {
          schema::Definition::TypeDefinition(ty) => match ty {
            schema::TypeDefinition::Object(object) => object.fields.len(),
            schema::TypeDefinition::Interface(interface) => interface.fields.len(),
            schema::TypeDefinition::InputObject(input) => input.fields.len(),
            _ => 0,
          },
          schema::Definition::TypeExtension(extension) => match extension {
            schema::TypeExtension::Object(object) => object.fields.len(),
            schema::TypeExtension::Interface(interface) => interface.fields.len(),
            schema::TypeExtension::InputObject(input) => input.fields.len(),
            _ => 0,
          },
          _ => 0,
        })
        .sum();
      Ok(Counts {
        definitions: document.definitions.len(),
        fields: Some(fields),
      })
    }
  };
}

mod combine {
  use graphql_parser as root;

  combine_family!();
}

#[cfg(target_pointer_width = "64")]
mod tools {
  use graphql_tools::parser as root;

  combine_family!();
}

mod async_graphql {
  use async_graphql_parser::types::{Selection, SelectionSet, TypeKind, TypeSystemDefinition};

  use super::{Counts, black_box};

  timed!(
    executable,
    async_graphql_parser::parse_query::<&str>,
    Result::is_ok
  );
  timed!(
    type_system,
    async_graphql_parser::parse_schema::<&str>,
    Result::is_ok
  );

  fn selected(set: &SelectionSet) -> usize {
    set
      .items
      .iter()
      .map(|selection| match &selection.node {
        Selection::Field(field) => 1 + selected(&field.node.selection_set.node),
        Selection::InlineFragment(fragment) => selected(&fragment.node.selection_set.node),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  pub fn check_executable(source: &str) -> Result<Counts, String> {
    let document = async_graphql_parser::parse_query(source).map_err(|error| error.to_string())?;
    let mut definitions = document.fragments.len();
    let mut fields: usize = document
      .fragments
      .values()
      .map(|fragment| selected(&fragment.node.selection_set.node))
      .sum();
    for (_, operation) in document.operations.iter() {
      definitions += 1;
      fields += selected(&operation.node.selection_set.node);
    }
    Ok(Counts {
      definitions,
      fields: Some(fields),
    })
  }

  pub fn check_type_system(source: &str) -> Result<Counts, String> {
    let document = async_graphql_parser::parse_schema(source).map_err(|error| error.to_string())?;
    let fields = document
      .definitions
      .iter()
      .map(|definition| match definition {
        TypeSystemDefinition::Type(ty) => match &ty.node.kind {
          TypeKind::Object(object) => object.fields.len(),
          TypeKind::Interface(interface) => interface.fields.len(),
          TypeKind::InputObject(input) => input.fields.len(),
          _ => 0,
        },
        _ => 0,
      })
      .sum();
    Ok(Counts {
      definitions: document.definitions.len(),
      fields: Some(fields),
    })
  }
}

#[cfg(target_pointer_width = "64")]
mod apollo_compiler_ast {
  use apollo_compiler::ast::{Definition, Document, Selection};

  use super::{Counts, black_box};

  fn document(source: &str) -> Result<Document, String> {
    Document::parse(source, "text.graphql").map_err(|error| error.errors.to_string())
  }

  fn parse(source: &str) -> Result<Document, apollo_compiler::validation::WithErrors<Document>> {
    Document::parse(source, "text.graphql")
  }

  timed!(executable, parse, Result::is_ok);
  timed!(type_system, parse, Result::is_ok);

  fn selected(set: &[Selection]) -> usize {
    set
      .iter()
      .map(|selection| match selection {
        Selection::Field(field) => 1 + selected(&field.selection_set),
        Selection::InlineFragment(fragment) => selected(&fragment.selection_set),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  /// One walk serves both kinds: the AST is one `Document`.
  pub fn check(source: &str) -> Result<Counts, String> {
    let document = document(source)?;
    let fields = document
      .definitions
      .iter()
      .map(|definition| match definition {
        Definition::OperationDefinition(operation) => selected(&operation.selection_set),
        Definition::FragmentDefinition(fragment) => selected(&fragment.selection_set),
        Definition::ObjectTypeDefinition(object) => object.fields.len(),
        Definition::InterfaceTypeDefinition(interface) => interface.fields.len(),
        Definition::InputObjectTypeDefinition(input) => input.fields.len(),
        Definition::ObjectTypeExtension(object) => object.fields.len(),
        Definition::InterfaceTypeExtension(interface) => interface.fields.len(),
        Definition::InputObjectTypeExtension(input) => input.fields.len(),
        _ => 0,
      })
      .sum();
    Ok(Counts {
      definitions: document.definitions.len(),
      fields: Some(fields),
    })
  }
}

#[cfg(target_pointer_width = "64")]
mod bluejay {
  use bluejay_core::{
    AsIter as _,
    definition::{
      FieldDefinition as _, InputObjectTypeDefinition as _, InterfaceTypeDefinition as _,
      ObjectTypeDefinition as _, SchemaDefinition as _, TypeDefinitionReference,
    },
  };
  use bluejay_parser::ast::{
    Parse as _,
    definition::{DefaultContext, DefinitionDocument, SchemaDefinition},
    executable::{ExecutableDocument, Selection, SelectionSet},
  };

  use super::{Counts, black_box};

  timed!(
    executable,
    ExecutableDocument::parse,
    |parsed: &bluejay_parser::ast::ParseDetails<_>| parsed.result.is_ok()
  );
  timed!(
    type_system,
    DefinitionDocument::<DefaultContext>::parse,
    |parsed: &bluejay_parser::ast::ParseDetails<_>| parsed.result.is_ok()
  );

  fn selected(set: &SelectionSet<'_>) -> usize {
    set
      .iter()
      .map(|selection| match selection {
        Selection::Field(field) => 1 + field.selection_set().map_or(0, selected),
        Selection::InlineFragment(fragment) => selected(fragment.selection_set()),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  pub fn check_executable(source: &str) -> Result<Counts, String> {
    let document = ExecutableDocument::parse(source)
      .result
      .map_err(|errors| format!("{:?}", errors.first()))?;
    let operations = document.operation_definitions();
    let fragments = document.fragment_definitions();
    let in_operations: usize = operations
      .iter()
      .map(|operation| selected(operation.selection_set()))
      .sum();
    let in_fragments: usize = fragments
      .iter()
      .map(|fragment| selected(fragment.selection_set()))
      .sum();
    Ok(Counts {
      definitions: operations.len() + fragments.len(),
      fields: Some(in_operations + in_fragments),
    })
  }

  /// `DefinitionDocument` gives out no list of its types, so the fields are read from the schema
  /// model built of it, where that model accepts the document. Built-ins are not counted.
  pub fn check_type_system(source: &str) -> Result<Counts, String> {
    let document = DefinitionDocument::<DefaultContext>::parse(source)
      .result
      .map_err(|errors| format!("{:?}", errors.first()))?;
    let fields = SchemaDefinition::<DefaultContext>::try_from(&document)
      .ok()
      .map(|schema| {
        schema
          .type_definitions()
          .map(|ty| match ty {
            TypeDefinitionReference::Object(object) if !object.is_builtin() => object
              .fields_definition()
              .iter()
              .filter(|field| !field.is_builtin())
              .count(),
            TypeDefinitionReference::Interface(interface) => interface
              .fields_definition()
              .iter()
              .filter(|field| !field.is_builtin())
              .count(),
            TypeDefinitionReference::InputObject(input) => {
              input.input_field_definitions().iter().count()
            }
            _ => 0,
          })
          .sum()
      });
    Ok(Counts {
      definitions: document.definition_count(),
      fields,
    })
  }
}

#[cfg(target_pointer_width = "64")]
mod juniper_ast {
  use juniper::{
    DefaultScalarValue, Definition, EmptyMutation, EmptySubscription, RootNode, Selection,
  };

  use super::{Counts, black_box};

  /// The parser types a literal by a scalar of the schema, so the schema has to hold them: an
  /// integer or a float is refused where `Int` or `Float` is not registered.
  struct Query;

  #[juniper::graphql_object]
  impl Query {
    fn int() -> i32 {
      0
    }

    fn float() -> f64 {
      0.0
    }
  }

  type Root = RootNode<Query, EmptyMutation<()>, EmptySubscription<()>>;

  thread_local! {
    /// The schema the parser types literals against, with its document limits raised.
    static ROOT: Root = Root::new(
      Query,
      EmptyMutation::new(),
      EmptySubscription::new(),
    )
    .limit_depth(usize::MAX)
    .limit_tokens(usize::MAX)
    .limit_fields(usize::MAX);
  }

  pub fn executable(source: &str) -> bool {
    ROOT.with(|root| {
      let parsed =
        juniper::parser::parse_document_source::<DefaultScalarValue>(source, &root.schema);
      let accepted = parsed.is_ok();
      drop(black_box(parsed));
      accepted
    })
  }

  fn selected(set: &[Selection<'_, DefaultScalarValue>]) -> usize {
    set
      .iter()
      .map(|selection| match selection {
        Selection::Field(field) => 1 + field.item.selection_set.as_deref().map_or(0, selected),
        Selection::InlineFragment(fragment) => selected(&fragment.item.selection_set),
        Selection::FragmentSpread(_) => 0,
      })
      .sum()
  }

  pub fn check_executable(source: &str) -> Result<Counts, String> {
    ROOT.with(|root| {
      let document =
        juniper::parser::parse_document_source::<DefaultScalarValue>(source, &root.schema)
          .map_err(|error| format!("{error:?}"))?;
      let fields = document
        .iter()
        .map(|definition| match definition {
          Definition::Operation(operation) => selected(&operation.item.selection_set),
          Definition::Fragment(fragment) => selected(&fragment.item.selection_set),
        })
        .sum();
      Ok(Counts {
        definitions: document.len(),
        fields: Some(fields),
      })
    })
  }
}

mod apollo_tree {
  use apollo_parser::{SyntaxKind, cst::CstNode as _};

  use super::{Counts, black_box};

  fn tree(source: &str) -> apollo_parser::SyntaxTree {
    apollo_parser::Parser::new(source).parse()
  }

  timed!(parse, tree, |tree: &apollo_parser::SyntaxTree| tree
    .errors()
    .next()
    .is_none());

  /// One walk serves both kinds: the tree is one `Document`.
  pub fn check(source: &str) -> Result<Counts, String> {
    let tree = tree(source);
    if let Some(error) = tree.errors().next() {
      return Err(error.to_string());
    }
    let document = tree.document();
    let fields = document
      .syntax()
      .descendants()
      .filter(|node| match node.kind() {
        SyntaxKind::FIELD | SyntaxKind::FIELD_DEFINITION => true,
        SyntaxKind::INPUT_VALUE_DEFINITION => node
          .parent()
          .is_some_and(|parent| parent.kind() == SyntaxKind::INPUT_FIELDS_DEFINITION),
        _ => false,
      })
      .count();
    Ok(Counts {
      definitions: document.syntax().children().count(),
      fields: Some(fields),
    })
  }
}

/// `apollo-parser`'s tree, which the AST lists and the lossless pair both read.
pub const APOLLO_PARSER: Subject = Subject {
  name: "apollo-parser",
  parse: apollo_tree::parse,
  check: apollo_tree::check,
};

/// smear first: every table reads the others against it.
pub const EXECUTABLE: &[Subject] = &[
  Subject {
    name: "smear-parser",
    parse: smear_ast::executable,
    check: smear_ast::check_executable,
  },
  Subject {
    name: "smear-parser-in-arena",
    parse: smear_ast::executable_in_arena,
    check: smear_ast::check_executable_in_arena,
  },
  Subject {
    name: "cynic-parser",
    parse: cynic::executable,
    check: cynic::check_executable,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "bluejay-parser",
    parse: bluejay::executable,
    check: bluejay::check_executable,
  },
  Subject {
    name: "graphql-parser",
    parse: combine::executable,
    check: combine::check_executable,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "graphql-tools",
    parse: tools::executable,
    check: tools::check_executable,
  },
  Subject {
    name: "async-graphql-parser",
    parse: async_graphql::executable,
    check: async_graphql::check_executable,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "juniper",
    parse: juniper_ast::executable,
    check: juniper_ast::check_executable,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "apollo-compiler",
    parse: apollo_compiler_ast::executable,
    check: apollo_compiler_ast::check,
  },
  APOLLO_PARSER,
];

/// smear first. `juniper` has no parser of its own for a type-system document.
pub const TYPE_SYSTEM: &[Subject] = &[
  Subject {
    name: "smear-parser",
    parse: smear_ast::type_system,
    check: smear_ast::check_type_system,
  },
  Subject {
    name: "smear-parser-in-arena",
    parse: smear_ast::type_system_in_arena,
    check: smear_ast::check_type_system_in_arena,
  },
  Subject {
    name: "cynic-parser",
    parse: cynic::type_system,
    check: cynic::check_type_system,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "bluejay-parser",
    parse: bluejay::type_system,
    check: bluejay::check_type_system,
  },
  Subject {
    name: "graphql-parser",
    parse: combine::type_system,
    check: combine::check_type_system,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "graphql-tools",
    parse: tools::type_system,
    check: tools::check_type_system,
  },
  Subject {
    name: "async-graphql-parser",
    parse: async_graphql::type_system,
    check: async_graphql::check_type_system,
  },
  #[cfg(target_pointer_width = "64")]
  Subject {
    name: "apollo-compiler",
    parse: apollo_compiler_ast::type_system,
    check: apollo_compiler_ast::check,
  },
  APOLLO_PARSER,
];
