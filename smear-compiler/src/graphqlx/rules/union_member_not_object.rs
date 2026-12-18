//! A union's members are object types, where they name a definition.
//!
//! GraphQL refuses a union member that is no object type: a union of interfaces, of scalars, of
//! enums, of input objects or of unions has no concrete member set. So each such member is
//! reported where it is written, under the code the same rule has in GraphQL: the schema builder's
//! `union-member-not-object`, with its label and its help. An object is a member, with or without
//! arguments; a member that names an alias such as `NonZeroU32` names the scalar it spells. A
//! member that is a type parameter of a generic union is not judged, and no rule judges the type an
//! instantiation gives it: `Either<User, Int>` of `union Either<A, B> = A | B` is accepted. A
//! member that names nothing was refused by name resolution, and is passed by.
//!
//! A union is judged when a supplied package wrote it, a GraphQL built-in the root package
//! replaces among them, and each member whoever wrote it.
//!
//! The rule reads the public model and nothing else.

use std::{format, string::String};

use crate::graphqlx::{
  Cx, DefId, DefKind, Diagnostic, NamedTy, NamedTypeExpr, TyKind, TypeExprKind, Visitor,
  code::schema, diagnostic::Excerpt,
};

use super::supplied;

/// Reports each member of a union a supplied package wrote that names a definition which is no
/// object type.
///
/// It reads a union's contributions and each one's members in the `enter_def` hook. It says
/// nothing about a member whose contribution has its `has_errors()` set: a phase already refused
/// something in it, and a second diagnostic within it would repeat the phase's.
///
/// It costs one answer of who wrote each union the walk enters, and one look at each of its
/// members, and keeps nothing between two walks. Its messages quote names as excerpts, so each is
/// bounded whatever the names' lengths.
#[derive(Default)]
pub(super) struct UnionMemberNotObject;

impl Visitor for UnionMemberNotObject {
  fn enter_def(&mut self, cx: &mut Cx<'_>, def: DefId) {
    let model = cx.model();
    let definition = model.def(def);
    if definition.kind() != DefKind::Union
      || definition.union_members().is_empty()
      || !supplied(cx, def)
    {
      return;
    }
    let union = Excerpt(definition.name().as_bytes());
    for part in definition.contributions() {
      if part.has_errors() {
        continue;
      }
      for member in part.union_members() {
        let occurrence = model.type_expr(*member);
        let what: String = match occurrence.kind() {
          TypeExprKind::Named(NamedTypeExpr { def: named, .. }) => {
            let named = model.def(named);
            let kind = match named.kind() {
              DefKind::Object => continue,
              DefKind::Interface => "an interface",
              DefKind::Scalar => "a scalar",
              DefKind::Union => "a union",
              DefKind::Enum => "an enum",
              DefKind::InputObject => "an input object",
              DefKind::Directive => "a directive",
              DefKind::Constant => "a constant",
              DefKind::Alias => "a type alias",
            };
            format!(
              "`{}`, which is {kind} and no object type",
              Excerpt(named.name().as_bytes())
            )
          }
          TypeExprKind::Alias(_) => {
            let expanded = model.ty(occurrence.ty());
            match expanded.kind() {
              TyKind::Named(NamedTy { def: named, .. }) => {
                let named = model.def(named);
                match named.kind() {
                  DefKind::Object if !expanded.non_null() => continue,
                  DefKind::Object => format!(
                    "`{}!`, which is a non-null type and not allowed as a union member",
                    Excerpt(named.name().as_bytes())
                  ),
                  other => {
                    let kind = match other {
                      DefKind::Object => "an object",
                      DefKind::Interface => "an interface",
                      DefKind::Scalar => "a scalar",
                      DefKind::Union => "a union",
                      DefKind::Enum => "an enum",
                      DefKind::InputObject => "an input object",
                      DefKind::Directive => "a directive",
                      DefKind::Constant => "a constant",
                      DefKind::Alias => "a type alias",
                    };
                    format!(
                      "`{}`, which is {kind} and no object type",
                      Excerpt(named.name().as_bytes())
                    )
                  }
                }
              }
              TyKind::List(_) => String::from("a list type, which is no object type"),
              TyKind::Param(_) if expanded.non_null() => {
                String::from("a non-null type, which is not allowed as a union member")
              }
              TyKind::Param(_) | TyKind::Unresolved => continue,
            }
          }
          TypeExprKind::List(_) | TypeExprKind::Param(_) | TypeExprKind::Unresolved => continue,
        };
        cx.report(
          Diagnostic::builder(schema::UNION_MEMBER_NOT_OBJECT, occurrence.location())
            .message(format!("the union `{union}` holds {what}"))
            .primary_label("union member is not an object type")
            .help(
              "a union's members must be object types: a union of interfaces or of unions has no \
               concrete member set.",
            )
            .build(),
        );
      }
    }
  }
}
