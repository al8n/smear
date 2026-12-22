//! Outside-in wrappers (`Option`, `Presence`, `Vec`, `@heap`'s `Box`) and recursion-edge extraction
//! (design §5.3).

use std::rc::Rc;

use smear_compiler::graphqlx::{DefId, DefKind, Member, Model, Resolution};

use crate::{
  facts::Facts,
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

/// `inner` in an `Option`.
pub(crate) fn wrap_option(inner: Lower) -> Lower {
  Lower::Option(Rc::new(inner))
}

/// `inner` in a `Presence`.
pub(crate) fn wrap_presence(inner: Lower) -> Lower {
  Lower::Presence(Rc::new(inner))
}

/// `inner` in a `Box`.
pub(crate) fn wrap_box(inner: Lower) -> Lower {
  Lower::Box(Rc::new(inner))
}

/// `element` in a `Vec`.
pub(crate) fn wrap_vec(element: Lower) -> Lower {
  Lower::Vec(Rc::new(element))
}

/// Collects every recursion-graph node (`Object` or `InputObject`, `@oneOf` included, a union, or an
/// interface for its value enum) held by value inside `lower`: through `Option` and `Presence`, through
/// a generic definition's arguments held by value (design §5.3), and through the arguments a generic
/// route holds inline, and never through
/// `Box`, `Vec`, a collection, or a whole routed type.
pub(crate) fn holds_of(
  model: &Model,
  generics: &Generics,
  facts: &Facts,
  lower: &Lower,
) -> Vec<DefId> {
  let mut out = Vec::new();
  let mut stack = vec![lower];
  while let Some(current) = stack.pop() {
    match current {
      Lower::Option(inner) | Lower::Presence(inner) => stack.push(inner.as_ref()),
      Lower::Box(_) | Lower::Vec(_) => {}
      Lower::Leaf(Leaf::Generated { def, args, .. }) => {
        if matches!(
          model.def(*def).kind(),
          DefKind::Object | DefKind::InputObject | DefKind::Union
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
      // Its value enum, which holds each implementor by value.
      Lower::Leaf(Leaf::Interface { def, .. }) => {
        if !out.contains(def) {
          out.push(*def);
        }
      }
      Lower::Leaf(Leaf::ExternGeneric {
        route,
        collection: None,
        args,
        ..
      }) if route.holds_args(facts) => {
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
