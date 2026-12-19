//! Field shapes (design §7.2), views (design §5.5), and `Copy` / `Default` classification
//! (design §5.2).

use smear_compiler::graphqlx::{Collection, DefKind, Model};
use syn::{Type, parse_quote};
use vitrina_codegen::{PinnedView, ViewSpec};

use crate::{
  CodegenOptions, RoleView, Shape,
  facts::Facts,
  rust_type::{Leaf, Lower},
  tree::{Heap, Tree},
};

/// Whether `options.derives().unit_enums()` includes `Copy` (matched by last path segment).
pub(crate) fn unit_enums_derive_copy(options: &CodegenOptions) -> bool {
  options
    .derives()
    .unit_enums()
    .iter()
    .any(|path| path.segments.last().is_some_and(|seg| seg.ident == "Copy"))
}

/// Computes `(Shape, [Get, Mut, Ref, RefMut], copy, default)` for a base-built `(ty, lower)`.
pub(crate) fn classify(
  model: &Model,
  facts: &Facts,
  tree: &Tree,
  options: &CodegenOptions,
  ty: &Type,
  lower: &Lower,
) -> (Shape, [RoleView; 4], bool, bool) {
  let by_ref = || RoleView::new(ViewSpec::ByRef, true);
  let by_copy = || RoleView::new(ViewSpec::ByCopy, true);
  let as_ref = || RoleView::new(ViewSpec::AsRef, true);

  match lower {
    Lower::Option(inner_ty, inner) => {
      let (_, inner_views, inner_copy, _) = classify(model, facts, tree, options, inner_ty, inner);
      let (get_view, mut_view) = if matches!(inner.as_ref(), Lower::Box(_)) {
        (
          RoleView::new(ViewSpec::Trait, true),
          RoleView::new(ViewSpec::Trait, true),
        )
      } else {
        match inner_views[0].spec() {
          ViewSpec::ByCopy => (by_copy(), as_ref()),
          ViewSpec::Pinned(pinned) => (
            RoleView::new(
              ViewSpec::Pinned(pinned.clone().with_inside_option(true)),
              inner_views[0].is_const(),
            ),
            as_ref(),
          ),
          _ => (as_ref(), as_ref()),
        }
      };
      (
        Shape::Option {
          inner: (**inner_ty).clone(),
        },
        [get_view, mut_view, as_ref(), as_ref()],
        inner_copy,
        true,
      )
    }

    Lower::Box(_) => (
      Shape::Plain,
      [
        RoleView::new(ViewSpec::Trait, true),
        RoleView::new(ViewSpec::Trait, true),
        by_ref(),
        by_ref(),
      ],
      false,
      false,
    ),

    Lower::Vec(elem_ty, _) => {
      let elem_ty: &Type = elem_ty;
      let vec_path = tree
        .heap(Heap::Vec)
        .unwrap_or_else(|| parse_quote!(::std::vec::Vec));
      let get_view = RoleView::new(
        ViewSpec::Pinned(PinnedView::new(
          parse_quote!(&[#elem_ty]),
          parse_quote!(#vec_path::as_slice),
        )),
        true,
      );
      let mut_view = RoleView::new(
        ViewSpec::Pinned(PinnedView::new(
          parse_quote!(&mut [#elem_ty]),
          parse_quote!(#vec_path::as_mut_slice),
        )),
        true,
      );
      (
        Shape::Vec {
          element: elem_ty.clone(),
        },
        [get_view, mut_view, by_ref(), by_ref()],
        false,
        true,
      )
    }

    Lower::Leaf(leaf) => match leaf {
      Leaf::Bool => (
        Shape::Bool,
        [by_copy(), by_ref(), by_ref(), by_ref()],
        true,
        true,
      ),
      Leaf::Char | Leaf::Float(_) | Leaf::Int { .. } => (
        Shape::Plain,
        [by_copy(), by_ref(), by_ref(), by_ref()],
        true,
        true,
      ),
      Leaf::NonZero { .. } => (
        Shape::Plain,
        [by_copy(), by_ref(), by_ref(), by_ref()],
        true,
        false,
      ),
      Leaf::String | Leaf::Id => (
        Shape::Plain,
        [
          RoleView::new(
            ViewSpec::Pinned(PinnedView::new(
              parse_quote!(&::core::primitive::str),
              parse_quote!(<::packvec::Utf8Bytes>::as_str),
            )),
            false,
          ),
          by_ref(),
          by_ref(),
          by_ref(),
        ],
        false,
        true,
      ),
      Leaf::Bytes => (
        Shape::Plain,
        [
          RoleView::new(
            ViewSpec::Pinned(PinnedView::new(
              parse_quote!(&[::core::primitive::u8]),
              parse_quote!(<::packvec::Bytes>::as_slice),
            )),
            false,
          ),
          by_ref(),
          by_ref(),
          by_ref(),
        ],
        false,
        true,
      ),
      Leaf::Map {
        key_ty, value_ty, ..
      } => (
        Shape::Map {
          key: Some((**key_ty).clone()),
          value: Some((**value_ty).clone()),
        },
        [by_ref(), by_ref(), by_ref(), by_ref()],
        false,
        true,
      ),
      Leaf::Set { member_ty, .. } => (
        Shape::Set {
          member: Some((**member_ty).clone()),
        },
        [by_ref(), by_ref(), by_ref(), by_ref()],
        false,
        true,
      ),
      Leaf::Generated { def, .. } => {
        let is_copy = model.def(*def).kind() == DefKind::Enum && unit_enums_derive_copy(options);
        let get_view = if is_copy { by_copy() } else { by_ref() };
        (
          Shape::Plain,
          [get_view, by_ref(), by_ref(), by_ref()],
          is_copy,
          false,
        )
      }
      Leaf::Param { .. } => (
        Shape::Plain,
        [by_ref(), by_ref(), by_ref(), by_ref()],
        false,
        false,
      ),
      Leaf::ExternGeneric { key, arg_tys, .. } => {
        let info = facts.get(key).or_else(|| facts.get_type(ty));
        let shape = match info.and_then(|i| i.collection()) {
          Some(Collection::Map) => Shape::Map {
            key: arg_tys.first().cloned(),
            value: arg_tys.get(1).cloned(),
          },
          Some(Collection::Set) => Shape::Set {
            member: arg_tys.first().cloned(),
          },
          _ => Shape::Plain,
        };
        let (get_view, copy, default) = view_from_info(info);
        (
          shape,
          [get_view, by_ref(), by_ref(), by_ref()],
          copy,
          default,
        )
      }
      Leaf::Routed(key) => {
        let info = facts.get(key).or_else(|| facts.get_type(ty));
        // A routed position states no collection type arguments (CG11).
        let shape = match info.and_then(|i| i.collection()) {
          Some(Collection::Map) => Shape::Map {
            key: None,
            value: None,
          },
          Some(Collection::Set) => Shape::Set { member: None },
          _ => Shape::Plain,
        };
        let (get_view, copy, default) = view_from_info(info);
        (
          shape,
          [get_view, by_ref(), by_ref(), by_ref()],
          copy,
          default,
        )
      }
    },
  }
}

/// Extracts `(get RoleView, copy, default)` from a recorded [`TypeInfo`], falling back to `&T`,
/// non-`Copy`, non-`Default`.
fn view_from_info(info: Option<&crate::TypeInfo>) -> (RoleView, bool, bool) {
  let Some(info) = info else {
    return (RoleView::new(ViewSpec::ByRef, true), false, false);
  };
  let get_view = if let Some(pinned) = info.view() {
    RoleView::new(ViewSpec::Pinned(pinned.clone()), info.is_view_const())
  } else if info.is_copy() {
    RoleView::new(ViewSpec::ByCopy, true)
  } else {
    RoleView::new(ViewSpec::ByRef, true)
  };
  (get_view, info.is_copy(), info.is_default())
}

#[cfg(test)]
mod tests;
