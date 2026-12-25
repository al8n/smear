//! The switches that relax, tighten or choose what an analysis accepts.

use derive_more::IsVariant;

/// How an integer expression of a `const { … }` block is computed.
///
/// Whichever variant is chosen, a program means one thing: where two of the three accept an
/// expression, they give it the same value. [`EveryStep`](Self::EveryStep) accepts only what both
/// others accept. [`FinalValue`](Self::FinalValue) and [`Rust`](Self::Rust) each accept programs
/// the other refuses, so neither is a relaxation of the other.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, IsVariant)]
#[non_exhaustive]
pub enum IntegerArithmetic {
  /// On mathematical integers. Three things must be values of the position's type: the whole
  /// value, a left shift's own result, and `!`'s operand at an unsigned type. Nothing else is
  /// checked between operators.
  #[default]
  FinalValue,
  /// Every operand and every operator's result must be a value of the type.
  EveryStep,
  /// As [`EveryStep`](Self::EveryStep), but `<<` discards the bits it shifts out, as Rust's does,
  /// and refuses only its amount.
  Rust,
}

/// The switches an analysis runs with: each relaxes, tightens or chooses one strictness of the
/// language, and each takes its default under [`Options::new`], which is the language as this
/// crate's documentation describes it.
///
/// A switch changes which programs are accepted, and never what a program accepted both ways
/// means. One that relaxes accepts more: a program that analyzes as ok with it off analyzes to the
/// same model with it on. One that tightens refuses more: a program that analyzes as ok with it on
/// analyzes to the same model with it off. One that chooses selects among semantics that agree
/// wherever more than one accepts.
///
/// A switch is the analysis's, not a package's: one setting holds for every package analyzed
/// together, so a dependency that needs one makes each program that uses it turn it on. A program
/// says so where it is built, in its manifest or its tool's configuration, and the analysis
/// records what it ran under, [`Analysis::options`](crate::graphqlx::Analysis::options).
///
/// | Switch | Kind | Default | Alternative |
/// |---|---|---|---|
/// | [`extern_collections_as_written`](Self::extern_collections_as_written) | relaxes | Off: a collection takes its own literal or `null`, an extern one as any other; any other literal is `smear::graphqlx::collection-literal` | On: an extern collection keeps a literal that is neither `set!{…}`, `map!{…}` nor `null` as written |
/// | [`judged_metadata`](Self::judged_metadata) | tightens | Off: the tier rule judges no compile-time metadata: the types a directive definition writes, every application's type arguments, written or left to a default, and the definitions `Def::is_metadata` marks | On: the tier rule judges them as it judges any other use, `@heap` on a directive's argument included, and never a value |
/// | [`char_from_string`](Self::char_from_string) | relaxes | Off: a `char` takes a `char` literal alone; a string is refused | On: a string of one character fits where `char` itself is expected |
/// | [`integer_operands_in_floats`](Self::integer_operands_in_floats) | relaxes | Off: an integer literal or integer constant is refused as an operand where a float is computed | On: an unsuffixed integer literal or an exact integer constant may be an operand where a float is computed |
/// | [`rounded_float_constants`](Self::rounded_float_constants) | relaxes | Off: a float constant fits another float type only when represented exactly | On: a float constant rounds to nearest (ties to even), refused only out of range; integer constants stay exact |
/// | [`integer_arithmetic`](Self::integer_arithmetic) | chooses | [`IntegerArithmetic::FinalValue`]: mathematical integers with final-value, left-shift and unsigned-`!` checks | [`IntegerArithmetic::EveryStep`] checks every step; [`IntegerArithmetic::Rust`] checks every step and discards bits shifted out by `<<` |
///
/// [`Limits`](crate::graphqlx::Limits) is the other half of an analysis's configuration: it bounds
/// what the analysis spends and the shapes it admits, where these switches relax, tighten or
/// choose what the language accepts.
///
/// # Building one
///
/// [`Options::new`] and [`Options::default`] give the default settings, and each `with_*` setter
/// replaces one option. The fields are private, so a switch added later, with its getter and its
/// setter, breaks no caller. A `const` works too:
///
/// ```
/// use smear_compiler::graphqlx::{IntegerArithmetic, Options};
///
/// const MINE: Options = Options::new()
///   .with_extern_collections_as_written(true)
///   .with_judged_metadata(true)
///   .with_char_from_string(true)
///   .with_integer_operands_in_floats(true)
///   .with_rounded_float_constants(true)
///   .with_integer_arithmetic(IntegerArithmetic::Rust);
///
/// assert!(
///   MINE.extern_collections_as_written()
///     && MINE.judged_metadata()
///     && MINE.char_from_string()
///     && MINE.integer_operands_in_floats()
///     && MINE.rounded_float_constants()
///     && MINE.integer_arithmetic() == IntegerArithmetic::Rust
/// );
/// assert_eq!(Options::new(), Options::default());
/// assert!(!Options::new().extern_collections_as_written());
/// assert!(!Options::new().judged_metadata());
/// assert!(!Options::new().char_from_string());
/// assert!(!Options::new().integer_operands_in_floats());
/// assert!(!Options::new().rounded_float_constants());
/// assert_eq!(Options::new().integer_arithmetic(), IntegerArithmetic::FinalValue);
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Options {
  extern_collections_as_written: bool,
  judged_metadata: bool,
  char_from_string: bool,
  integer_operands_in_floats: bool,
  rounded_float_constants: bool,
  integer_arithmetic: IntegerArithmetic,
}

impl Default for Options {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl Options {
  /// Every switch off: the language as this crate's documentation describes it.
  ///
  /// [`Options::default`] returns the same value; this one can start a `const` item.
  #[inline]
  pub const fn new() -> Self {
    Self {
      extern_collections_as_written: false,
      judged_metadata: false,
      char_from_string: false,
      integer_operands_in_floats: false,
      rounded_float_constants: false,
      integer_arithmetic: IntegerArithmetic::FinalValue,
    }
  }

  /// Whether an extern collection keeps a literal other than its own as written, as an extern
  /// scalar keeps its value. An extern collection is a scalar its own package makes a set or a map
  /// with `core`'s `@set` or `@map`, and to which its own package applies `core`'s `@extern`, in
  /// its definition or in an extension of its own.
  ///
  /// Off, every collection takes its own literal and `null` alone, an extern one as any other:
  /// `set!{…}` for a set and `map!{…}` for a map, each element, key and value coerced, and any
  /// other literal is `smear::graphqlx::collection-literal`. On, an extern collection still takes
  /// its own literal so, and `null` as before. Any other literal but the other collection's,
  /// `[1, 2]` or `"a,b"` for an `IndexSet<i32>`, is kept as written, a
  /// [`ValueKind::Literal`](crate::graphqlx::ValueKind::Literal) for its host type to read, and
  /// nothing inside it is coerced or compared. A `map!{…}` for a set, and a `set!{…}` for a map,
  /// stay `collection-literal`. A collection to which its own package applies no `@extern` is
  /// strict whatever the switch: the built-in library's `HashSet` and `BTreeMap` among them, even
  /// where the schema gives one a host type with `@repr(for: …)`.
  #[inline]
  pub const fn extern_collections_as_written(&self) -> bool {
    self.extern_collections_as_written
  }

  /// The same options with [`extern_collections_as_written`](Self::extern_collections_as_written)
  /// set to `allow`.
  #[inline]
  #[must_use]
  pub const fn with_extern_collections_as_written(mut self, allow: bool) -> Self {
    self.extern_collections_as_written = allow;
    self
  }

  /// Whether the tier rule judges compile-time metadata too, as it judges every other use.
  /// Compile-time metadata is every type a directive definition writes, its arguments' types and
  /// its type parameters' defaults and bounds; every type argument of an application of any
  /// directive, the written ones and those its directive's defaults fill; and every definition
  /// [`Def::is_metadata`](crate::graphqlx::Def::is_metadata) marks.
  ///
  /// Off, none of it counts toward a `smear::graphqlx::tier` report: a package declared at `core`
  /// may declare a directive whose argument is a `string`, apply another package's directive with
  /// a `string` type argument, written or left to its default, and declare an input object of
  /// `string` fields that `Def::is_metadata` marks. On, the tier rule judges each of them as it
  /// judges any other use, each where it is written: a list; another package's definition that
  /// needs more; `core`'s `@heap`, on a directive's argument too; an extern's `tier`; and an
  /// application of another package's generic directive whose left-out type arguments' defaults
  /// need more, at its path, labelled at the default.
  ///
  /// It judges types and never a value: an application of another package's directive is accepted
  /// whatever types that directive's arguments take, the strings it writes among them.
  ///
  /// It changes what the rule reports and nothing the model answers but the `has_errors()` of what
  /// those reports mark: [`Def::is_metadata`](crate::graphqlx::Def::is_metadata) and
  /// [`Def::tier`](crate::graphqlx::Def::tier) answer the program's own facts whatever it says.
  /// Under it, in an analysis that is ok, every definition's tier is at most its package's,
  /// GraphQL's meta-types aside and metadata included: what a backend that emits every definition
  /// at its package's tier needs.
  #[inline]
  pub const fn judged_metadata(&self) -> bool {
    self.judged_metadata
  }

  /// The same options with [`judged_metadata`](Self::judged_metadata) set to `judge`.
  #[inline]
  #[must_use]
  pub const fn with_judged_metadata(mut self, judge: bool) -> Self {
    self.judged_metadata = judge;
    self
  }

  /// Whether a string of one character is a `char`, where `char` itself is expected.
  ///
  /// Off, `char` takes a `char` literal alone (`'a'`), and every string is refused. On, a string
  /// literal whose cooked text holds exactly one Unicode scalar value fits where `char` itself is
  /// expected, giving [`ValueKind::Char`](crate::graphqlx::ValueKind::Char); an empty string or a
  /// string of two or more characters stays refused. It adds `char` to no union's members: there a
  /// `char` is written `'a'`. A `char` literal fits `string` nowhere, whatever this switch says.
  #[inline]
  pub const fn char_from_string(&self) -> bool {
    self.char_from_string
  }

  /// The same options with [`char_from_string`](Self::char_from_string) set to `allow`.
  #[inline]
  #[must_use]
  pub const fn with_char_from_string(mut self, allow: bool) -> Self {
    self.char_from_string = allow;
    self
  }

  /// Whether a float constant is rounded where another float type is expected, as a literal of its
  /// value is: to nearest, a tie to even, and refused only out of the type's range.
  ///
  /// Off, a float constant fits another float type only when that type represents its value
  /// exactly: an `f64` constant at `f32` is refused unless some `f32` equals it. On, the float
  /// constant is rounded to `f32` and refused only when out of `f32`'s finite range. An integer
  /// constant where a float is expected stays exact, with this switch on or off.
  #[inline]
  pub const fn rounded_float_constants(&self) -> bool {
    self.rounded_float_constants
  }

  /// The same options with [`rounded_float_constants`](Self::rounded_float_constants) set to
  /// `allow`.
  #[inline]
  #[must_use]
  pub const fn with_rounded_float_constants(mut self, allow: bool) -> Self {
    self.rounded_float_constants = allow;
    self
  }

  /// Whether an integer literal or exact integer constant may be an operand where a float is
  /// computed.
  ///
  /// Off, integers and floats are not mixed as operands of float operators: `2 * PI` is refused
  /// as `smear::graphqlx::invalid-operand`, while whole values keep GraphQL's coercion (`x: f64 =
  /// 2` and `x: f64 = TWO` still stand). On, unsuffixed integer literals and exact integer
  /// constants are accepted as operands of float operators.
  #[inline]
  pub const fn integer_operands_in_floats(&self) -> bool {
    self.integer_operands_in_floats
  }

  /// The same options with [`integer_operands_in_floats`](Self::integer_operands_in_floats) set
  /// to `allow`.
  #[inline]
  #[must_use]
  pub const fn with_integer_operands_in_floats(mut self, allow: bool) -> Self {
    self.integer_operands_in_floats = allow;
    self
  }

  /// How an integer expression is computed: [`IntegerArithmetic::FinalValue`] by default.
  ///
  /// Whichever value is chosen, a program means one thing: where two of the three accept it, they
  /// give it one value. [`IntegerArithmetic::EveryStep`] accepts only what both others accept.
  /// [`IntegerArithmetic::FinalValue`] and [`IntegerArithmetic::Rust`] each accept programs the
  /// other refuses, so neither is a relaxation of the other.
  #[inline]
  pub const fn integer_arithmetic(&self) -> IntegerArithmetic {
    self.integer_arithmetic
  }

  /// The same options with [`integer_arithmetic`](Self::integer_arithmetic) set to `arithmetic`.
  #[inline]
  #[must_use]
  pub const fn with_integer_arithmetic(mut self, arithmetic: IntegerArithmetic) -> Self {
    self.integer_arithmetic = arithmetic;
    self
  }
}
