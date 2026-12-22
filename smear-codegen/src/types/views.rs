//! Field shapes, views, and `Copy` / `Default` classification.

use smear_compiler::graphqlx::{Collection, DefKind};
use syn::{ExprPath, Path, Type, parse_quote};
use vitrina_codegen::{PinnedView, ViewSpec};

use crate::{
  CodegenOptions, RoleView, Shape, TypeInfo,
  facts::Facts,
  options::DeriveKind,
  rust_type::{Leaf, Lower},
  tree::{Heap, Tree},
  types::render::Render,
};

/// Whether `options.derives().unit_enums()` includes `Copy` (matched by last path segment).
pub(crate) fn unit_enums_derive_copy(options: &CodegenOptions) -> bool {
  options
    .derives_of(DeriveKind::UnitEnum)
    .iter()
    .any(|path| path.segments.last().is_some_and(|seg| seg.ident == "Copy"))
}

/// Computes `(Shape, [Get, Mut, Ref, RefMut], copy, default)` for the base-built `lower`, whose type
/// `render` spells `ty`; `None` when `render` cannot spell a type the shape states.
#[inline(never)]
pub(crate) fn classify(
  render: &Render<'_>,
  facts: &Facts,
  options: &CodegenOptions,
  ty: &Type,
  lower: &Lower,
) -> Option<(Shape, [RoleView; 4], bool, bool)> {
  if let Lower::Option(inner) = lower {
    let inner_ty = render.ty(inner)?;
    let (_, inner_get, _, inner_copy, _) =
      classify_non_option(render, facts, options, &inner_ty, inner)?;
    let (get_view, mut_view) = option_views(inner, inner_get);
    let as_ref = RoleView::new(ViewSpec::AsRef, true);
    return Some((
      Shape::Option { inner: inner_ty },
      [get_view, mut_view, as_ref.clone(), as_ref],
      inner_copy,
      true,
    ));
  }

  if let Lower::Presence(inner) = lower {
    let inner_ty = render.ty(inner)?;
    let (_, inner_get, _, inner_copy, _) =
      classify_non_option(render, facts, options, &inner_ty, inner)?;
    let derefs = deref_view(render, facts, &inner_ty, inner);
    let views = presence_views(&options.vitrina(), &inner_ty, &inner_get, derefs);
    return Some((Shape::Presence { inner: inner_ty }, views, inner_copy, true));
  }

  let (shape, get_view, mut_view, copy, default) =
    classify_non_option(render, facts, options, ty, lower)?;
  let by_ref = RoleView::new(ViewSpec::ByRef, true);
  Some((
    shape,
    [get_view, mut_view, by_ref.clone(), by_ref],
    copy,
    default,
  ))
}

#[inline(never)]
fn option_views(inner: &Lower, inner_get: RoleView) -> (RoleView, RoleView) {
  let as_ref = || RoleView::new(ViewSpec::AsRef, true);
  if matches!(inner, Lower::Box(_)) {
    return (
      RoleView::new(ViewSpec::Trait, true),
      RoleView::new(ViewSpec::Trait, true),
    );
  }
  match inner_get.spec() {
    ViewSpec::ByCopy => (RoleView::new(ViewSpec::ByCopy, true), as_ref()),
    ViewSpec::Pinned(pinned) => (
      RoleView::new(
        ViewSpec::Pinned(pinned.clone().with_inside_option(true)),
        inner_get.is_const(),
      ),
      as_ref(),
    ),
    _ => (as_ref(), as_ref()),
  }
}

/// The four views of a `Presence<inner>`, whose value alone views as `inner_get`, and through its
/// `Deref` as `derefs` when it has one the base knows of.
#[inline(never)]
fn presence_views(
  vitrina: &Path,
  inner: &Type,
  inner_get: &RoleView,
  derefs: Option<Type>,
) -> [RoleView; 4] {
  let through = |ty: Type, func: ExprPath, constness: bool| {
    RoleView::new(ViewSpec::Pinned(PinnedView::new(ty, func)), constness)
  };
  let by_ref = through(
    parse_quote!(#vitrina::Presence<&#inner>),
    parse_quote!(#vitrina::Presence::as_ref),
    true,
  );
  let by_mut = through(
    parse_quote!(#vitrina::Presence<&mut #inner>),
    parse_quote!(#vitrina::Presence::as_mut),
    true,
  );
  let get = match (inner_get.spec(), derefs) {
    (ViewSpec::ByCopy, _) => RoleView::new(ViewSpec::ByCopy, true),
    (_, Some(view)) => through(
      parse_quote!(#vitrina::Presence<#view>),
      parse_quote!(#vitrina::Presence::as_deref),
      false,
    ),
    (_, None) => by_ref.clone(),
  };
  [get, by_mut.clone(), by_ref, by_mut]
}

/// The type of the view that a value of `lower`, whose type is `ty`, gives through its `Deref`, when
/// the base knows that it has one: a borrow of what it derefs to.
#[inline(never)]
fn deref_view(render: &Render<'_>, facts: &Facts, ty: &Type, lower: &Lower) -> Option<Type> {
  match lower {
    Lower::Box(inner) => {
      let inner = render.ty(inner)?;
      Some(parse_quote!(&#inner))
    }
    Lower::Vec(element) => {
      let element = render.ty(element)?;
      Some(parse_quote!(&[#element]))
    }
    Lower::Leaf(Leaf::String | Leaf::Id) => Some(parse_quote!(&::core::primitive::str)),
    Lower::Leaf(Leaf::Bytes) => Some(parse_quote!(&[::core::primitive::u8])),
    Lower::Leaf(leaf) => leaf_info(facts, ty, leaf)
      .filter(|info| info.view_derefs())
      .and_then(TypeInfo::view)
      .map(|view| view.ty().clone()),
    Lower::Option(_) | Lower::Presence(_) => None,
  }
}

/// What is recorded about the type of `lower`, its `Option`, `Presence` and `Box` aside: `None`
/// for a list, a map or a set written as such, for a type parameter and a generated item, and when
/// nothing is recorded of the type.
pub(crate) fn record<'f>(
  render: &Render<'_>,
  facts: &'f Facts,
  lower: &'f Lower,
) -> Option<&'f TypeInfo> {
  let mut lower = lower;
  while let Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) = lower {
    lower = inner;
  }
  let Lower::Leaf(leaf) = lower else {
    return None;
  };
  match leaf {
    Leaf::Map { .. }
    | Leaf::Set { .. }
    | Leaf::Param { .. }
    | Leaf::Generated { .. }
    | Leaf::Interface { .. } => None,
    Leaf::Routed(route) => route.info(facts),
    Leaf::ExternGeneric { .. } => leaf_info(facts, &render.ty(lower)?, leaf),
    _ => facts.get_type(&render.ty(lower)?),
  }
}

/// What is known of the type `ty` of `leaf`, when a route chose it.
fn leaf_info<'f>(facts: &'f Facts, ty: &Type, leaf: &'f Leaf) -> Option<&'f TypeInfo> {
  match leaf {
    // An open generic carrying a type parameter (e.g. `Holder<u8>` passing param `u8` to `Vec`)
    // must never match a concrete fact entry such as `Vec<primitive::u8>`.
    Leaf::ExternGeneric { route, args, .. } if args.iter().any(|arg| arg.mentions_param()) => {
      route.info(facts)
    }
    Leaf::ExternGeneric { route, .. } => route.info_of(ty, facts),
    Leaf::Routed(route) => route.info(facts),
    _ => None,
  }
}

#[inline(never)]
fn vec_views(tree: &Tree, elem_ty: &Type) -> (RoleView, RoleView) {
  let Some(vec_path) = tree.heap(Heap::Vec) else {
    let by_ref = RoleView::new(ViewSpec::ByRef, true);
    return (by_ref.clone(), by_ref);
  };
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
  (get_view, mut_view)
}

#[inline(never)]
fn packvec_utf8_view() -> RoleView {
  RoleView::new(
    ViewSpec::Pinned(PinnedView::new(
      parse_quote!(&::core::primitive::str),
      parse_quote!(<::packvec::Utf8Bytes>::as_str),
    )),
    false,
  )
}

#[inline(never)]
fn packvec_bytes_view() -> RoleView {
  RoleView::new(
    ViewSpec::Pinned(PinnedView::new(
      parse_quote!(&[::core::primitive::u8]),
      parse_quote!(<::packvec::Bytes>::as_slice),
    )),
    false,
  )
}

/// Classifies any non-`Option` `lower`, whose type is `ty`, into `(Shape, get_view, mut_view, copy,
/// default)`.
/// Kept out of `classify` without allocating `[RoleView; 4]` per match arm so debug stack frames
/// stay small.
#[inline(never)]
fn classify_non_option(
  render: &Render<'_>,
  facts: &Facts,
  options: &CodegenOptions,
  ty: &Type,
  lower: &Lower,
) -> Option<(Shape, RoleView, RoleView, bool, bool)> {
  let by_ref = || RoleView::new(ViewSpec::ByRef, true);
  let by_copy = || RoleView::new(ViewSpec::ByCopy, true);

  Some(match lower {
    Lower::Option(inner) => (
      Shape::Option {
        inner: render.ty(inner)?,
      },
      RoleView::new(ViewSpec::AsRef, true),
      RoleView::new(ViewSpec::AsRef, true),
      false,
      true,
    ),

    Lower::Presence(inner) => (
      Shape::Presence {
        inner: render.ty(inner)?,
      },
      by_ref(),
      by_ref(),
      false,
      true,
    ),

    Lower::Box(_) => (
      Shape::Plain,
      RoleView::new(ViewSpec::Trait, true),
      RoleView::new(ViewSpec::Trait, true),
      false,
      false,
    ),

    Lower::Vec(element) => {
      let element = render.ty(element)?;
      let (get_view, mut_view) = vec_views(render.tree, &element);
      (Shape::Vec { element }, get_view, mut_view, false, true)
    }

    Lower::Leaf(leaf) => match leaf {
      Leaf::Bool => (Shape::Bool, by_copy(), by_ref(), true, true),
      Leaf::Char | Leaf::Float(_) | Leaf::Int { .. } => {
        (Shape::Plain, by_copy(), by_ref(), true, true)
      }
      Leaf::NonZero { .. } => (Shape::Plain, by_copy(), by_ref(), true, false),
      Leaf::String | Leaf::Id => (Shape::Plain, packvec_utf8_view(), by_ref(), false, true),
      Leaf::Bytes => (Shape::Plain, packvec_bytes_view(), by_ref(), false, true),
      Leaf::Map { key, value, .. } => (
        Shape::Map {
          key: Some(render.ty(key)?),
          value: Some(render.ty(value)?),
        },
        by_ref(),
        by_ref(),
        false,
        true,
      ),
      Leaf::Set { member, .. } => (
        Shape::Set {
          member: Some(render.ty(member)?),
        },
        by_ref(),
        by_ref(),
        false,
        true,
      ),
      Leaf::Generated { def, .. } => {
        // An enum that another run wrote is what that run made it.
        let found = render.tree.is_copy(*def);
        let is_copy = render.model.def(*def).kind() == DefKind::Enum
          && found.unwrap_or_else(|| unit_enums_derive_copy(options));
        let get_view = if is_copy { by_copy() } else { by_ref() };
        (Shape::Plain, get_view, by_ref(), is_copy, false)
      }
      Leaf::Param { .. } | Leaf::Interface { .. } => {
        (Shape::Plain, by_ref(), by_ref(), false, false)
      }
      Leaf::ExternGeneric { args, .. } => {
        let info = leaf_info(facts, ty, leaf);
        let arg = |index: usize| args.get(index).and_then(|arg| render.ty(arg));
        let shape = match info.and_then(|i| i.collection()) {
          Some(Collection::Map) => Shape::Map {
            key: arg(0),
            value: arg(1),
          },
          Some(Collection::Set) => Shape::Set { member: arg(0) },
          _ => Shape::Plain,
        };
        let (get_view, copy, default) = view_from_info(info);
        (shape, get_view, by_ref(), copy, default)
      }
      Leaf::Routed(_) => {
        let info = leaf_info(facts, ty, leaf);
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
        (shape, get_view, by_ref(), copy, default)
      }
    },
  })
}

/// Extracts `(get RoleView, copy, default)` from a recorded [`TypeInfo`], falling back to `&T`,
/// non-`Copy`, non-`Default`.
fn view_from_info(info: Option<&TypeInfo>) -> (RoleView, bool, bool) {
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
