//! What a run's plan holds a definition as.

use syn::{Ident, Type};

use crate::{TypeInfo, options::printed};

/// The Rust type that a position holds where it names a definition, in place of its item.
///
/// A position's own `@repr(lang: "rust")` wins over it. A schema's `@repr(for:)` of the same
/// definition that names another type is `smear::codegen::model-error`.
#[derive(Clone, Debug)]
pub struct HeldType {
  spelling: Spelling,
  info: Option<TypeInfo>,
}

/// How a held type is spelled.
#[derive(Clone, Debug)]
#[allow(
  clippy::large_enum_variant,
  reason = "a plan holds one for each definition it names"
)]
pub(crate) enum Spelling {
  /// Alike from every module of the tree.
  Type(Type),
  /// By its name in the definition's own module.
  Beside(Ident),
}

impl HeldType {
  /// `ty`, spelled so that every module of the tree reads it alike: a path that starts with `self` or
  /// `super`, or that is one name the base does not know, is `smear::codegen::invalid-rust-type`.
  /// For a definition with type
  /// parameters it is a bare path, which takes the arguments. The limit of a Rust fragment, 256
  /// bytes, holds for its printed text, which is longer than its source.
  pub fn new(ty: Type) -> Self {
    Self {
      spelling: Spelling::Type(ty),
      info: None,
    }
  }

  /// The item `name` in the definition's own module, which someone adds to this tree. For a
  /// definition with type parameters it takes the arguments.
  ///
  /// # Panics
  ///
  /// If `name` does not parse back from its text, as
  /// [`CodegenOptions::with_scope`](crate::CodegenOptions::with_scope) says.
  pub fn beside(name: Ident) -> Self {
    printed(&name, "the name of a type beside a definition");
    Self {
      spelling: Spelling::Beside(name),
      info: None,
    }
  }

  /// What is known of the type. With none, what the base records of it stands, and a type the base
  /// does not know is lent by reference, and is neither `Copy` nor `Default`.
  ///
  /// The facts of a type given with [`new`](Self::new) follow that type to every position of the
  /// tree, so two that differ for one type, or that differ from the base's own, are
  /// `smear::codegen::fact-conflict`.
  #[must_use]
  pub fn with_info(mut self, info: TypeInfo) -> Self {
    self.info = Some(info);
    self
  }

  /// How the type is spelled.
  pub(crate) const fn spelling(&self) -> &Spelling {
    &self.spelling
  }

  /// What is known of the type, when the plan says.
  pub(crate) const fn info(&self) -> Option<&TypeInfo> {
    self.info.as_ref()
  }
}
