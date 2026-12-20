//! The Rust type at one position, with what the generator needs to emit it (design §3.4): its
//! shape for vitrina, its four view roles, and what the base knows of it.

use std::sync::Arc;

use smear_compiler::graphqlx::{Collection, DefId};
use syn::Type;
use vitrina_codegen::ViewSpec;

use crate::facts::TypeKey;

/// The Rust type at one position: the type, wrappers included; its shape for vitrina; how each of
/// the four view roles reads it; whether it is `Copy` and implements `Default`; and, for a type
/// the base built, the definitions it holds and how a value lowers at it.
///
/// A type that [`new`](Self::new) builds, or that [`set_ty`](Self::set_ty) replaced, is opaque:
/// the recursion graph sees no definition in it, as it sees none in an `@repr`'s (design §3.1,
/// §5.3), and a value lowers at it as at a type a route chose.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RustType {
  ty: Type,
  shape: Shape,
  /// By role, in `Role::index`'s order.
  views: [RoleView; 4],
  copy: bool,
  default: bool,
  /// The definitions the type holds by value: the recursion graph's edges out of the position.
  /// Empty for an opaque type.
  holds: Vec<DefId>,
  /// How a value lowers at the type. `None` for an opaque type, which lowers as a route's does.
  lower: Option<Arc<Lower>>,
}

impl RustType {
  /// The type `ty` of the shape `shape`: every view role reads it by reference, `const`; it is not
  /// `Copy`, and the base knows of no `Default` for it.
  ///
  /// It is opaque. The recursion graph sees no definition in it, so a hook that builds a type which
  /// holds a definition owns what that does to cycles. A value lowers at it as at a type a route
  /// chose: through the literal constructor recorded for the Rust type, and otherwise as
  /// `smear::codegen::unlowered-value`, with `null` and `Some` following its shape.
  pub fn new(ty: Type, shape: Shape) -> Self {
    let by_ref = || RoleView::new(ViewSpec::ByRef, true);
    Self {
      ty,
      shape,
      views: [by_ref(), by_ref(), by_ref(), by_ref()],
      copy: false,
      default: false,
      holds: Vec::new(),
      lower: None,
    }
  }

  /// Builds a `RustType` produced by the base, retaining its recursion edges and lowering recipe.
  pub(crate) fn from_base(
    ty: Type,
    shape: Shape,
    views: [RoleView; 4],
    copy: bool,
    default: bool,
    holds: Vec<DefId>,
    lower: Lower,
  ) -> Self {
    Self {
      ty,
      shape,
      views,
      copy,
      default,
      holds,
      lower: Some(Arc::new(lower)),
    }
  }

  /// The type, its wrappers included.
  #[inline]
  pub const fn ty(&self) -> &Type {
    &self.ty
  }

  /// The definitions the type holds by value: the recursion graph's edges out of the position.
  #[inline]
  pub(crate) fn holds(&self) -> &[DefId] {
    &self.holds
  }

  /// How a value lowers at this type, or `None` for an opaque override type (PG6).
  #[inline]
  pub(crate) fn lower(&self) -> Option<&Lower> {
    self.lower.as_deref()
  }

  /// Shared handle to this type's lowering recipe, or `None` for an opaque override type (PG6).
  #[inline]
  pub(crate) fn lower_arc(&self) -> Option<Arc<Lower>> {
    self.lower.clone()
  }

  /// Whether this type mentions a type parameter of its enclosing generic definition (design §7.2).
  pub(crate) fn mentions_param(&self) -> bool {
    self.lower.as_deref().is_some_and(Lower::mentions_param)
  }

  /// Replaces the type with `ty`, which makes it opaque as [`new`](Self::new) says: the recursion
  /// graph sees no definition in it, and a value lowers at it as at a type a route chose, through
  /// the literal constructor recorded for the Rust type or as `smear::codegen::unlowered-value`,
  /// with `null` and `Some` following its shape. Its shape, views, `Copy` and `Default` stay as
  /// they were.
  pub fn set_ty(&mut self, ty: Type) -> &mut Self {
    self.ty = ty;
    self.holds.clear();
    self.lower = None;
    self
  }

  /// The type's shape for vitrina.
  #[inline]
  pub const fn shape(&self) -> &Shape {
    &self.shape
  }

  /// Replaces the type's shape with `shape`.
  #[inline]
  pub fn set_shape(&mut self, shape: Shape) -> &mut Self {
    self.shape = shape;
    self
  }

  /// How the view role `role` reads the type.
  #[inline]
  pub const fn view(&self, role: Role) -> &RoleView {
    &self.views[role.index()]
  }

  /// Makes the view role `role` read the type as `view` says.
  #[inline]
  pub fn set_view(&mut self, role: Role, view: RoleView) -> &mut Self {
    self.views[role.index()] = view;
    self
  }

  /// Whether the type is `Copy`: it has no drop glue, so a setter on it may be `const`.
  #[inline]
  pub const fn is_copy(&self) -> bool {
    self.copy
  }

  /// Records whether the type is `Copy`.
  #[inline]
  pub const fn set_copy(&mut self, copy: bool) -> &mut Self {
    self.copy = copy;
    self
  }

  /// Whether the type implements `Default`, as `clear`, `without` and `take` need.
  #[inline]
  pub const fn is_default(&self) -> bool {
    self.default
  }

  /// Records whether the type implements `Default`.
  #[inline]
  pub const fn set_default(&mut self, default: bool) -> &mut Self {
    self.default = default;
    self
  }
}

/// What vitrina needs to know of a field's type: the outermost wrapper decides it (design §7.2).
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
#[allow(
  clippy::large_enum_variant,
  reason = "a shape is built once for each position at schema compile time, and a downstream \
            matches its types unboxed"
)]
pub enum Shape {
  /// No shape word: vitrina reads the type as it is.
  Plain,
  /// `Boolean!`: plain, with the bool families.
  Bool,
  /// `option`: an `Option`, with the type inside it stated.
  Option {
    /// The type inside the `Option`.
    inner: Type,
  },
  /// `vec`: a list, with its element's type stated.
  Vec {
    /// The element's type.
    element: Type,
  },
  /// `map`: a map, with its key's and value's types stated, or left to vitrina for a type a route
  /// chose, which states none.
  Map {
    /// The key's type.
    key: Option<Type>,
    /// The value's type.
    value: Option<Type>,
  },
  /// `set`: a set, with its member's type stated, or left to vitrina for a type a route chose,
  /// which states none.
  Set {
    /// The member's type.
    member: Option<Type>,
  },
}

/// One of the four view roles of a field (design §5.5).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Role {
  /// `x()`, the view.
  Get,
  /// `x_mut()`, the mutable view.
  Mut,
  /// `x_ref()`, the storage.
  Ref,
  /// `x_ref_mut()`, the storage, mutably.
  RefMut,
}

impl Role {
  /// The role's place among a type's four views.
  const fn index(self) -> usize {
    match self {
      Self::Get => 0,
      Self::Mut => 1,
      Self::Ref => 2,
      Self::RefMut => 3,
    }
  }
}

/// How one view role reads a field: vitrina's `ViewSpec`, and whether the method is `const`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RoleView {
  spec: ViewSpec,
  constness: bool,
}

impl RoleView {
  /// The role read as `spec` says, `const` when `constness` is.
  #[inline]
  pub const fn new(spec: ViewSpec, constness: bool) -> Self {
    Self { spec, constness }
  }

  /// How the role reads the field.
  #[inline]
  pub const fn spec(&self) -> &ViewSpec {
    &self.spec
  }

  /// Whether the role's method is `const`.
  #[inline]
  pub const fn is_const(&self) -> bool {
    self.constness
  }
}

/// The width of a Rust floating-point primitive.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FloatWidth {
  /// `::core::primitive::f32`.
  F32,
  /// `::core::primitive::f64`.
  F64,
}

/// Which built-in map collection a field holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum MapKind {
  /// `BTreeMap`.
  BTree,
  /// `HashMap`.
  Hash,
}

/// Which built-in set collection a field holds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SetKind {
  /// `BTreeSet`.
  BTree,
  /// `HashSet`.
  Hash,
}

/// The leaf answer of design §5.1 and §5.2 before wrappers (`Option`, `Vec`, `Box`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Leaf {
  /// `bool`.
  Bool,
  /// `char`.
  Char,
  /// `f32` or `f64`.
  Float(FloatWidth),
  /// Native integer `iN` or `uN` (`N` in `{8, 16, 32, 64, 128}`).
  Int { signed: bool, width: u32 },
  /// `::core::num::NonZero<iN | uN>` of a native width.
  NonZero { signed: bool, width: u32 },
  /// `string` (`::packvec::Utf8Bytes`).
  String,
  /// `id` (`::packvec::Utf8Bytes`).
  Id,
  /// `bytes` (`::packvec::Bytes`).
  Bytes,
  /// Built-in map (`BTreeMap` or `HashMap`), with its mapped key and value types.
  Map {
    kind: MapKind,
    key: Arc<Lower>,
    value: Arc<Lower>,
    key_ty: Box<Type>,
    value_ty: Box<Type>,
  },
  /// Built-in set (`BTreeSet` or `HashSet`), with its mapped member type.
  Set {
    kind: SetKind,
    member: Arc<Lower>,
    member_ty: Box<Type>,
  },
  /// A generated item (struct or enum), with its mapped type arguments when generic.
  Generated {
    def: DefId,
    args: Vec<Arc<Lower>>,
    arg_tys: Vec<Type>,
  },
  /// A type parameter of the enclosing generic definition (`T` or `T::NonNull`).
  Param {
    def: DefId,
    index: u32,
    non_null: bool,
  },
  /// An extern or schema-routed generic type with its canonical path key, collection flag,
  /// whether it holds its arguments by value in the recursion graph (true only for non-collection,
  /// non-heap scalar `@extern` generics), and mapped arguments.
  ExternGeneric {
    def: DefId,
    key: TypeKey,
    collection: Option<Collection>,
    holds_args: bool,
    args: Vec<Arc<Lower>>,
    arg_tys: Vec<Type>,
  },
  /// A type chosen by a route (`@repr` at position, `@repr(for:)`, or non-generic `@extern`),
  /// keeping both its canonical key and its exact user-supplied Rust type.
  Routed { key: TypeKey, ty: Box<Type> },
}

/// How a value lowers at a type the base built, which the lowering of defaults reads (design
/// §8.2), and which B4's views and recursion graph inspect.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Lower {
  /// `::core::option::Option<T>`, holding the inner type and its lowering.
  Option(Box<Type>, Arc<Lower>),
  /// `::std::boxed::Box<T>` or `::alloc::boxed::Box<T>`, holding its inner lowering.
  Box(Arc<Lower>),
  /// `::std::vec::Vec<T>` or `::alloc::vec::Vec<T>`, holding the element type and its lowering.
  Vec(Box<Type>, Arc<Lower>),
  /// A leaf type from design §5.1 or §5.2.
  Leaf(Leaf),
}

impl Lower {
  /// Whether any leaf inside this lowering recipe is a type parameter (design §7.2).
  pub(crate) fn mentions_param(&self) -> bool {
    let mut stack = vec![self];
    while let Some(current) = stack.pop() {
      match current {
        Self::Option(_, inner) | Self::Box(inner) | Self::Vec(_, inner) => {
          stack.push(inner.as_ref());
        }
        Self::Leaf(leaf) => match leaf {
          Leaf::Param { .. } => return true,
          Leaf::Map { key, value, .. } => {
            stack.push(key.as_ref());
            stack.push(value.as_ref());
          }
          Leaf::Set { member, .. } => stack.push(member.as_ref()),
          Leaf::Generated { args, .. } | Leaf::ExternGeneric { args, .. } => {
            stack.extend(args.iter().map(Arc::as_ref));
          }
          _ => {}
        },
      }
    }
    false
  }
}
