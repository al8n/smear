//! Outside-in wrappers (`Option`, `Vec`, `@heap`'s `Box`) and recursion-edge extraction
//! (design §5.3).

use std::sync::Arc;

use smear_compiler::graphqlx::{DefId, DefKind, Member, Model, Resolution};
use syn::{Path, Type, parse_quote};

use crate::{
  rust_type::{Leaf, Lower},
  types::generics::Generics,
};

/// Whether `member` carries `@heap`.
pub(crate) fn has_heap(model: &Model, member: Member<'_>) -> bool {
  let heap = model.builtins().heap();
  member
    .applications()
    .iter()
    .any(|&id| model.application(id).directive() == Resolution::Resolved(heap))
}

/// Wraps `(inner_ty, inner)` in `::core::option::Option<…>`.
pub(crate) fn wrap_option(inner_ty: Type, inner: Lower) -> (Type, Lower) {
  let ty = parse_quote!(::core::option::Option<#inner_ty>);
  (ty, Lower::Option(Box::new(inner_ty), Arc::new(inner)))
}

/// Wraps `(inner_ty, inner)` in `#box_path<…>`.
pub(crate) fn wrap_box(box_path: &Path, inner_ty: Type, inner: Lower) -> (Type, Lower) {
  wrap_box_arc(box_path, inner_ty, Arc::new(inner))
}

/// Wraps `(inner_ty, inner)` in `#box_path<…>`, sharing an existing `Arc<Lower>`.
pub(crate) fn wrap_box_arc(box_path: &Path, inner_ty: Type, inner: Arc<Lower>) -> (Type, Lower) {
  let ty = parse_quote!(#box_path<#inner_ty>);
  (ty, Lower::Box(inner))
}

/// Wraps `(elem_ty, elem)` in `#vec_path<…>`.
pub(crate) fn wrap_vec(vec_path: &Path, elem_ty: Type, elem: Lower) -> (Type, Lower) {
  let ty = parse_quote!(#vec_path<#elem_ty>);
  (ty, Lower::Vec(Box::new(elem_ty), Arc::new(elem)))
}

/// Collects every recursion-graph node (`Object` or `InputObject`, `@oneOf` included) held by
/// value inside `lower`: through `Option`, through a generic definition's arguments held by value
/// (design §5.3), and through an extern generic scalar that is no collection, and never through
/// `Box`, `Vec`, a collection, or a routed type.
pub(crate) fn holds_of(model: &Model, generics: &Generics, lower: &Lower) -> Vec<DefId> {
  let mut out = Vec::new();
  let mut stack = vec![lower];
  while let Some(current) = stack.pop() {
    match current {
      Lower::Option(_, inner) => stack.push(inner.as_ref()),
      Lower::Box(_) | Lower::Vec(_, _) => {}
      Lower::Leaf(Leaf::Generated { def, args, .. }) => {
        if matches!(
          model.def(*def).kind(),
          DefKind::Object | DefKind::InputObject
        ) && !out.contains(def)
        {
          out.push(*def);
        }
        for (idx, arg) in args.iter().enumerate().rev() {
          if generics.held_by_value(*def, idx as u32) {
            stack.push(arg.as_ref());
          }
        }
      }
      Lower::Leaf(Leaf::ExternGeneric {
        holds_args: true,
        args,
        ..
      }) => {
        for arg in args.iter().rev() {
          stack.push(arg.as_ref());
        }
      }
      Lower::Leaf(_) => {}
    }
  }
  out
}

#[cfg(test)]
mod tests;
