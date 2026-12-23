//! The codes smear-codegen reports with: the `smear::codegen` family.

use tokora::diagnostic::{Code, Severity};

/// Every kind of diagnostic smear-codegen reports: the `smear::codegen` family (design §15).
///
/// A diagnostic's [`code`](Self::code) is what a consumer keys off, and it never changes when a
/// message is reworded. Each kind is an error but three, which are warnings: [`MethodDropped`],
/// [`LeftOut`] and [`GetterLeftOut`].
///
/// The enum is `#[non_exhaustive]`, so a code added later breaks no `match`.
///
/// [`MethodDropped`]: Self::MethodDropped
/// [`LeftOut`]: Self::LeftOut
/// [`GetterLeftOut`]: Self::GetterLeftOut
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub enum DiagnosticKind {
  /// An error remains that `CodegenOptions` does not waive, a waiver of a code outside
  /// smear-codegen's waivable class included, or the list is truncated (design §2.2).
  AnalysisNotOk,
  /// A shape that only a refused analysis holds, left by a waived code (design §2.2); a `Literal`
  /// at a type that takes none (design §8.2).
  Unresolved,
  /// A kind of definition, or a construct, that this release does not generate (design §3.1): what
  /// a later part emits (design §16), a shape a waiver lets through (design §2.2), a type that
  /// writes out more Rust types than one position may, a generic value enum design §5.4 refuses,
  /// and a key or member design §7.4 refuses.
  Unsupported,
  /// A position with no Rust type (design §5.1).
  UnmappedType,
  /// An `@extern`, `@repr` or `@rust` string that does not parse, or a type string whose outer
  /// path is `Option` (design §5.1, §9; CG7).
  InvalidRustType,
  /// An `@rust` argument where it does not apply, `default` on a field written bare `T` included,
  /// given twice, or given a value of another kind than its type takes; an `@rust` where its
  /// definition lists no location, or a second one at one place (design §9; CG2).
  RustMisuse,
  /// Two different records of one fact for one Rust type: two views, two literal constructors
  /// (design §3.4). Its help names a newtype for each scalar (T11).
  FactConflict,
  /// Two names that become one, a name that becomes none, or a derived name that meets another
  /// (design §6.2).
  NameCollision,
  /// A generated method that lost its name (design §6.3). A warning.
  MethodDropped,
  /// A definition left out: one that can hold a `TypeRef` (design §4), or a type alias that Rust cannot
  /// write. A warning.
  LeftOut,
  /// A value with no Rust expression (design §8.2), with the help its population gives.
  UnloweredValue,
  /// `value_enum: false` for an interface that a field names (design §7.6).
  ValueEnumRequired,
  /// An interface getter the dyn trait cannot carry (design §7.6). A warning.
  GetterLeftOut,
  /// vitrina refused a model, or the tokens of an item a hook returned do not parse back as Rust
  /// items (design §3.3); or an argument of the base's own `@rust` or `@default` names another
  /// definition in place of the type the base wrote; or a name, a type or a default that an emitted
  /// definition needs is missing, and nothing reported why.
  ModelError,
}

impl DiagnosticKind {
  /// Every kind, in declaration order.
  pub const ALL: &'static [Self] = &[
    Self::AnalysisNotOk,
    Self::Unresolved,
    Self::Unsupported,
    Self::UnmappedType,
    Self::InvalidRustType,
    Self::RustMisuse,
    Self::FactConflict,
    Self::NameCollision,
    Self::MethodDropped,
    Self::LeftOut,
    Self::UnloweredValue,
    Self::ValueEnumRequired,
    Self::GetterLeftOut,
    Self::ModelError,
  ];

  /// The code the kind is reported with, `smear::codegen::<rule>`.
  #[inline]
  pub const fn code(&self) -> Code {
    match self {
      Self::AnalysisNotOk => Code::new("smear::codegen::analysis-not-ok"),
      Self::Unresolved => Code::new("smear::codegen::unresolved"),
      Self::Unsupported => Code::new("smear::codegen::unsupported"),
      Self::UnmappedType => Code::new("smear::codegen::unmapped-type"),
      Self::InvalidRustType => Code::new("smear::codegen::invalid-rust-type"),
      Self::RustMisuse => Code::new("smear::codegen::rust-misuse"),
      Self::FactConflict => Code::new("smear::codegen::fact-conflict"),
      Self::NameCollision => Code::new("smear::codegen::name-collision"),
      Self::MethodDropped => Code::new("smear::codegen::method-dropped"),
      Self::LeftOut => Code::new("smear::codegen::left-out"),
      Self::UnloweredValue => Code::new("smear::codegen::unlowered-value"),
      Self::ValueEnumRequired => Code::new("smear::codegen::value-enum-required"),
      Self::GetterLeftOut => Code::new("smear::codegen::getter-left-out"),
      Self::ModelError => Code::new("smear::codegen::model-error"),
    }
  }

  /// The severity the kind is reported at: a warning for [`MethodDropped`](Self::MethodDropped),
  /// [`LeftOut`](Self::LeftOut) and [`GetterLeftOut`](Self::GetterLeftOut), an error for the rest.
  #[inline]
  pub const fn severity(&self) -> Severity {
    match self {
      Self::MethodDropped | Self::LeftOut | Self::GetterLeftOut => Severity::Warning,
      Self::AnalysisNotOk
      | Self::Unresolved
      | Self::Unsupported
      | Self::UnmappedType
      | Self::InvalidRustType
      | Self::RustMisuse
      | Self::FactConflict
      | Self::NameCollision
      | Self::UnloweredValue
      | Self::ValueEnumRequired
      | Self::ModelError => Severity::Error,
    }
  }
}

#[cfg(test)]
mod tests;
