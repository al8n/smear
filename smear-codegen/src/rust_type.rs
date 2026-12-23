//! The Rust type at one position, with what the generator needs to emit it: its shape for vitrina,
//! its four view roles, and the recipe that says what it is, a hook's own type's included.

use std::rc::Rc;

use smear_compiler::graphqlx::{Collection, DefId};
use syn::Type;
use vitrina_codegen::ViewSpec;

use crate::types::route::Route;

/// The Rust type at one position: the type, wrappers included; its shape for vitrina; how each of
/// the four view roles reads it; whether it is `Copy` and implements `Default`; how a value lowers
/// at it; and, for a type the base built, the definitions it holds.
///
/// A type that [`new`](Self::new) builds, or that [`set_ty`](Self::set_ty) replaced, is opaque:
/// the recursion graph sees no definition in it, as it sees none in an `@repr`'s, and a value lowers
/// at it as at a type a route chose.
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
  /// What the type is, and so how a value lowers at it. A type a hook wrote lowers as at a route to
  /// it.
  lower: Rc<Lower>,
  /// Whether a hook wrote the type: its text is then the hook's own, and no recipe spells it.
  opaque: bool,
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
    let lower = hooks_recipe(&ty, &shape);
    Self {
      ty,
      shape,
      views: [by_ref(), by_ref(), by_ref(), by_ref()],
      copy: false,
      default: false,
      holds: Vec::new(),
      lower,
      opaque: true,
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
      lower: Rc::new(lower),
      opaque: false,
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

  /// What the type is, and so how a value lowers at it.
  #[inline]
  pub(crate) const fn lower(&self) -> &Rc<Lower> {
    &self.lower
  }

  /// Whether a hook wrote the type, whose text is then [`ty`](Self::ty)'s and no recipe's.
  #[inline]
  pub(crate) const fn is_opaque(&self) -> bool {
    self.opaque
  }

  /// Whether this type mentions a type parameter of its enclosing generic definition.
  pub(crate) fn mentions_param(&self) -> bool {
    self.lower.mentions_param()
  }

  /// Replaces the type with `ty`, which makes it opaque as [`new`](Self::new) says: the recursion
  /// graph sees no definition in it, and a value lowers at it as at a type a route chose, through
  /// the literal constructor recorded for the Rust type or as `smear::codegen::unlowered-value`,
  /// with `null` and `Some` following its shape. Its shape, views, `Copy` and `Default` stay as
  /// they were.
  pub fn set_ty(&mut self, ty: Type) -> &mut Self {
    self.ty = ty;
    self.holds.clear();
    self.lower = hooks_recipe(&self.ty, &self.shape);
    self.opaque = true;
    self
  }

  /// The type's shape for vitrina.
  #[inline]
  pub const fn shape(&self) -> &Shape {
    &self.shape
  }

  /// Replaces the type's shape with `shape`. A value then lowers at an opaque type as the new shape
  /// says, and at a type the base built as before.
  pub fn set_shape(&mut self, shape: Shape) -> &mut Self {
    self.shape = shape;
    if self.opaque {
      self.lower = hooks_recipe(&self.ty, &self.shape);
    }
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

/// The recipe of the type `ty` a hook wrote, of the shape `shape`: a route to the type, or to the
/// one inside its `Option` or its `Presence`.
fn hooks_recipe(ty: &Type, shape: &Shape) -> Rc<Lower> {
  let routed = |ty: &Type| Lower::Leaf(Leaf::Routed(Rc::new(Route::opaque(ty))));
  Rc::new(match shape {
    Shape::Option { inner } => Lower::Option(Rc::new(routed(inner))),
    Shape::Presence { inner } => Lower::Presence(Rc::new(routed(inner))),
    _ => routed(ty),
  })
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
  /// `vitrina::Presence`: an input field that tells absent from null, with the type inside stated.
  Presence {
    /// The type without its null.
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
  /// Built-in map (`BTreeMap` or `HashMap`), with its key and value.
  Map {
    kind: MapKind,
    key: Rc<Lower>,
    value: Rc<Lower>,
  },
  /// Built-in set (`BTreeSet` or `HashSet`), with its member.
  Set { kind: SetKind, member: Rc<Lower> },
  /// A generated item (struct or enum), with its type arguments when generic.
  Generated { def: DefId, args: Vec<Rc<Lower>> },
  /// An interface, with its type arguments when it is generic, and which of its instances' value enums
  /// the position holds: none for an interface's own field, whose getter lends a trait object.
  Interface {
    def: DefId,
    args: Vec<Rc<Lower>>,
    instance: Option<u32>,
  },
  /// A type parameter of the enclosing generic definition (`T` or `T::NonNull`).
  Param {
    def: DefId,
    index: u32,
    non_null: bool,
  },
  /// A generic definition a route maps, with its route, the collection the schema says it is, and
  /// its mapped arguments.
  ExternGeneric {
    def: DefId,
    route: Rc<Route>,
    collection: Option<Collection>,
    args: Vec<Rc<Lower>>,
  },
  /// A whole type a route chose.
  Routed(Rc<Route>),
}

/// What a type is, and so how a value lowers at it. It holds no tokens but a route's, and a hook's
/// own type is one: how a module of the output spells a type the base built is
/// [`Render`](crate::types::render::Render)'s to say.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Lower {
  /// `Option<T>`.
  Option(Rc<Lower>),
  /// `vitrina::Presence<T>`, which stands outside everything else.
  Presence(Rc<Lower>),
  /// `Box<T>`.
  Box(Rc<Lower>),
  /// `Vec<T>`.
  Vec(Rc<Lower>),
  /// A type with no wrapper.
  Leaf(Leaf),
}

impl Lower {
  /// Whether any leaf inside this lowering recipe is a type parameter (design §7.2).
  pub(crate) fn mentions_param(&self) -> bool {
    let mut stack = vec![self];
    while let Some(current) = stack.pop() {
      match current {
        Self::Option(inner) | Self::Presence(inner) | Self::Box(inner) | Self::Vec(inner) => {
          stack.push(inner.as_ref());
        }
        Self::Leaf(leaf) => match leaf {
          Leaf::Param { .. } => return true,
          // Its string names the parameter.
          Leaf::Routed(route) if route.is_open() => return true,
          Leaf::Map { key, value, .. } => {
            stack.push(key.as_ref());
            stack.push(value.as_ref());
          }
          Leaf::Set { member, .. } => stack.push(member.as_ref()),
          Leaf::Generated { args, .. }
          | Leaf::Interface { args, .. }
          | Leaf::ExternGeneric { args, .. } => {
            stack.extend(args.iter().map(Rc::as_ref));
          }
          _ => {}
        },
      }
    }
    false
  }
}
