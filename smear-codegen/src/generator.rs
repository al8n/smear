//! The `Generator` trait (design §3.1), the positions a Rust type is asked for at, and `Base`, the
//! base's own generator.

use smear_compiler::graphqlx::{Def, Member, Model, TypeExpr, TypeParam};
use syn::Ident;
use vitrina_codegen::{FieldModel, VariantModel};

use crate::{CodegenOptions, GenCx, Items, RustType};

/// The hooks through which the base builds each definition's items, and through which a
/// downstream adds to them, changes them or drops them (design §3).
///
/// Each default method is the base's rule, and returns an editable model: a vitrina
/// [`ItemModel`](vitrina_codegen::ItemModel), a [`FieldModel`], a [`VariantModel`] or a
/// [`RustType`], never tokens. An override calls the default, edits what it returns, and returns
/// that; the base prints everything at the end. A default calls the other hooks through the
/// generator, so an overridden [`field`](Self::field) is seen by the default
/// [`object`](Self::object).
///
/// A hook that cannot build what it was asked for reports through [`GenCx::report`] and returns
/// nothing, and an error anywhere writes no file. A hook never panics on a model a waiver let
/// through.
///
/// A hook's items are the build script's own code: smear-codegen parses their tokens back and
/// prints them as they are, and how deep they nest is the hook's to bound, as with any code a build
/// script runs. smear-codegen bounds the schema's data it parses itself, `@rust`'s strings. A hook
/// that turns a schema's strings into Rust, an `@extern` type or a description among them, parses
/// them with [`fragment::parse`](crate::fragment::parse), under that limit. An item that holds a
/// group with no delimiter, which a macro's `$e:expr` leaves and no source spells, is refused as
/// `smear::codegen::model-error`: build its tokens without one.
///
/// [`PerDefinition`](crate::PerDefinition), which makes one generator of two, forwards every hook: a
/// new one is forwarded there too.
///
/// The trait has no generic method, so `&dyn Generator<Options = O>` works.
pub trait Generator {
  /// The downstream's options. The base's defaults read their part through `AsRef`.
  type Options: AsRef<CodegenOptions>;

  /// The generator's options: a [`CodegenOptions`], or a downstream's own type that holds one.
  fn options(&self) -> &Self::Options;

  // One hook for each kind of definition the base emits (design §4).

  /// An object type's items.
  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_object(self, def)
  }

  /// An input object's items, a `@oneOf` one's included.
  fn input_object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_input_object(self, def)
  }

  /// An enum's items.
  fn enumeration(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_enum(self, def)
  }

  /// An interface's items, a marker's included.
  fn interface(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_interface(self, def)
  }

  /// A union's items.
  fn union(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_union(self, def)
  }

  /// A type alias's items: a Rust alias of the same name. No generated item names it, since each
  /// position writes out what it stands for.
  fn alias(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_alias(self, def)
  }

  /// A constant's items: a function that answers its value, and a `const` item where the value's
  /// expression is `const`.
  ///
  /// A constant that has no Rust expression is an error only of the hook that asks for it: one that
  /// returns items of its own, or none, asks for none.
  fn constant(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_constant(self, def)
  }

  /// A kind this release does not know (`DefKind` is `#[non_exhaustive]`): the default reports
  /// `smear::codegen::unsupported` and returns nothing. Never a panic.
  fn other(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    cx.default_other(self, def)
  }

  // The parts of a definition. `None` drops the part.

  /// A field of an object, or an input field of an input object that is no `@oneOf` one: `None`
  /// drops it.
  ///
  /// Rename a field with `@rust(name: …)`. A field whose model a hook renames is no longer its
  /// member's: the record of the run and every plugin read it as a field the owner added.
  ///
  /// The lowering reads `new`'s parameters from the tables, so a hook that drops a field owns the
  /// defaults elsewhere that construct this type.
  ///
  /// A default that no hook asks for is never reported: one with no Rust expression is an error only
  /// of the hook that calls [`GenCx::default_field`] for its field.
  ///
  /// The base judges whether `new` is `const` from the starts it gives the fields. A hook that
  /// writes a field's initialiser itself, or adds a field with one, owns `new`'s `const`, and that
  /// of every `new` whose default builds this struct, which the base judged from the schema. The
  /// item [`object`](Self::object) or [`input_object`](Self::input_object) returns carries it, and
  /// [`CtorModel::common_mut`](vitrina_codegen::CtorModel::common_mut) changes it.
  ///
  /// A field whose shape is [`Shape::Presence`](crate::Shape::Presence) gets serde's attribute when
  /// [`CodegenOptions::derives`] hold serde's `Serialize` or `Deserialize` for structs, and by
  /// nothing else. A hook that adds serde's derives to one item writes
  /// `#[serde(default, skip_serializing_if = "::vitrina::Presence::is_absent")]` on that item's
  /// `Presence` fields itself.
  fn field(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Option<FieldModel> {
    cx.default_field(self, owner, field)
  }

  /// The items for the arguments of `field`, which `owner` declares: one struct. It is called for each
  /// field with arguments when the run writes these structs ([`CodegenOptions::with_arguments`]), one that
  /// its plan leaves out too, behind the hook of the kind of `owner`.
  fn arguments(&self, cx: &mut GenCx<'_, '_>, owner: Def<'_>, field: Member<'_>) -> Items {
    cx.default_arguments(self, owner, field)
  }

  /// An argument, as a field of that struct: `None` drops it. It is apart from [`field`](Self::field), so
  /// that what marks each field of an object as a column does not mark an argument.
  ///
  /// `owner` is the type that declares the field, and [`Member::parent`] of `argument` is the field.
  fn argument(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    argument: Member<'_>,
  ) -> Option<FieldModel> {
    cx.default_argument(self, owner, argument)
  }

  /// A value of an enum, as a unit variant: `None` drops it.
  ///
  /// A default is written with the name the base gives the variant, so one that names a value this
  /// hook renames or drops does not compile: rename it with `@rust(name:)`.
  fn enum_value(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    value: Member<'_>,
  ) -> Option<VariantModel> {
    cx.default_enum_value(self, owner, value)
  }

  /// A field of a `@oneOf` input object, as a newtype variant of its value enum: `None` drops it.
  fn one_of_field(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    field: Member<'_>,
  ) -> Option<VariantModel> {
    cx.default_one_of_field(self, owner, field)
  }

  /// A member of a union, as a variant of its enum: `None` drops it.
  ///
  /// A default is written with the name the base gives the variant, so one that is of a member this
  /// hook renames or drops does not compile.
  fn union_member(
    &self,
    cx: &mut GenCx<'_, '_>,
    owner: Def<'_>,
    member: TypeExpr<'_>,
  ) -> Option<VariantModel> {
    cx.default_union_member(self, owner, member)
  }

  /// The Rust type at a position: design §5.1's precedence, then §5.3's wrappers, without the
  /// recursion box, which the base adds to a marked field.
  ///
  /// `None` after a report: a position of an emitted definition with no type and no error reported
  /// is `smear::codegen::model-error`, whether or not [`field`](Self::field) drops the field.
  ///
  /// A position's type may write out at most 1024 Rust types, each type argument counted at every
  /// place it stands and a filled default's included, nested at most 256 levels deep. That is asked
  /// of every position before the first call of this hook, so a hook cannot lift it: map the
  /// position with `@repr(lang: "rust", type: "…")`, which is not judged.
  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    cx.default_rust_type(self, at)
  }

  /// The singular of a list's element, a map's entry or a set's member, for vitrina's table
  /// names. Never inferred: the default reads `@rust(item: …)` and otherwise answers `None`.
  fn singular(&self, cx: &mut GenCx<'_, '_>, field: Member<'_>) -> Option<Ident> {
    cx.default_singular(self, field)
  }

  /// A downstream's own items for a definition: `Ref`, `Partial`, `Filter`, …
  ///
  /// It is called for every definition the base does not skip or leave out (design §4), one that the
  /// run's [`Plan`](crate::Plan) skips, a scalar
  /// and a directive definition included, after the hook of the definition's kind; its items join
  /// that hook's in the definition's module. The default returns nothing.
  fn extra_items(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let _ = (cx, def);
    Items::new()
  }

  /// Items that need the whole program. They go in the tree's root module.
  ///
  /// The default returns nothing.
  fn program(&self, cx: &mut GenCx<'_, '_>, model: &Model) -> Items {
    let _ = (cx, model);
    Items::new()
  }
}

/// Where a Rust type is asked for.
#[non_exhaustive]
pub enum Position<'a> {
  /// A field, an input field, or an argument, which the base asks for when it writes a struct for the
  /// arguments of the field ([`CodegenOptions::with_arguments`]).
  /// The only position where `@repr` and `@heap` may be written.
  Member(Member<'a>),
  /// A union's member.
  UnionMember {
    /// The union.
    union: Def<'a>,
    /// The member, as the union writes it.
    member: TypeExpr<'a>,
  },
  /// A type parameter's default (design §5.4).
  TypeParamDefault {
    /// The generic definition.
    def: Def<'a>,
    /// The parameter whose default is asked for.
    param: TypeParam<'a>,
  },
  /// What a type alias stands for, without its outer nullness: each use has its own.
  Aliased(Def<'a>),
  /// A constant's type: the one it is written with, without the outer `Option` unless its value is
  /// `null`.
  Constant(Def<'a>),
}

/// The base's own generator: every hook is the base's default.
#[derive(Clone, Debug)]
pub struct Base {
  options: CodegenOptions,
}

impl Base {
  /// The base generator, under `options`.
  #[inline]
  pub const fn new(options: CodegenOptions) -> Self {
    Self { options }
  }
}

impl Generator for Base {
  type Options = CodegenOptions;

  #[inline]
  fn options(&self) -> &CodegenOptions {
    &self.options
  }
}
