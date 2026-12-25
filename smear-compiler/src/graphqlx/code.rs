//! The codes the analysis reports with: the `smear::graphqlx` family.

use tokora::diagnostic::{Code, Severity};

/// Every kind of diagnostic of the GraphQLx analysis's own family, `smear::graphqlx`: the analysis
/// reports each of them but four: [`UnboundedInstantiation`](Self::UnboundedInstantiation), which
/// the rule a backend composes reports, and a [`Lowering`](crate::graphqlx::Lowering) too; and
/// [`LoweredNameCollision`](Self::LoweredNameCollision),
/// [`InvalidGraphqlName`](Self::InvalidGraphqlName) and
/// [`UnsupportedInGraphql`](Self::UnsupportedInGraphql), which a lowering alone does.
///
/// A diagnostic's [`code`](Self::code) is what a consumer keys off: a rule is waived by filtering
/// its code out, and the code never changes when the message is reworded. A file that does not
/// parse is reported with the parser's own `smear::syntax` code, which is not listed here.
///
/// The list grows as the analysis does, one variant and one code at a time; the enum is
/// `#[non_exhaustive]` so that a code added later breaks no `match`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub enum DiagnosticKind {
  // -- The package set, each reported at the whole of the offending package's package source ----
  /// Two files of one package have one path.
  DuplicateFilePath,
  /// A file's path is absolute, uses `\`, is not UTF-8, or has an empty, `.` or `..` segment.
  InvalidFilePath,
  /// A supplied package's name is not a GraphQLx Name.
  InvalidPackageName,
  /// A supplied package is named `core`, `alloc` or `std`, which are the built-in packages'.
  ReservedPackageName,
  /// Two supplied packages have one name. Reported at the one the order numbers second.
  DuplicatePackageName,
  /// A package declares a dependency that is not supplied.
  MissingDependency,

  // -- The module tree ---------------------------------------------------------------------------
  /// A directory of a `Directory` package is not a GraphQLx Name, so it cannot be a module.
  /// Reported once per directory, at the whole of its package's package source; the files under
  /// it are parsed, and what they declare is not collected.
  InvalidDirectoryName,
  /// An inline `mod` declares a module its package already has: through a directory, or through
  /// an earlier `mod`. Reported at the later declaration, with a label at the first; the two are
  /// one module.
  ModuleDefinedTwice,
  /// A module declares a type with the name of one of its child modules, so that one name in its
  /// scope would be two things. Reported at the type, with a label at the child module.
  ModuleTypeCollision,

  // -- Items -------------------------------------------------------------------------------------
  /// A file holds an item, or a part of one, of a kind this analyzer does not know: a parser newer
  /// than the analyzer read the file. What the item declares, or the part names, is not in the
  /// model. The walk that collects items and lowering each report it once per file, at the first
  /// they meet; name resolution reports each path whose root is of such a kind, at the path.
  UnknownItem,

  // -- Name resolution ---------------------------------------------------------------------------
  /// A path names a package, after `^::` or as its first segment where a module is wanted, that
  /// the package it is written in cannot reach: neither one of its declared dependencies nor
  /// `core`, `alloc` or `std`. Reported at that segment.
  UnknownPackage,
  /// A path with a root, or with more than one segment, or a path a `use` item writes, names
  /// nothing, or names something of another kind than its place wants. Reported at the segment
  /// that does not resolve, or at the root that cannot be followed. A single segment with no root,
  /// in a place GraphQL has, keeps GraphQL's own code instead.
  UnresolvedPath,
  /// A name two glob `use` items of one module give to two different items, met where it is used:
  /// at the path that names it. Two globs that give one name to one item, and a name no path
  /// names, are no error.
  AmbiguousGlob,
  /// A `use` item's string source is a URL. The syntax is parsed, and nothing is fetched: a
  /// package reached through a URL is supplied by the caller and reached through `^::name`.
  UrlUnsupported,
  /// A `use` item's string source names a file of its package, where a string source names a
  /// directory, whose files are one module. The help names the file's directory.
  FilePathUse,
  /// A `use` item resolved to one thing while the module's `use` items were being resolved, and
  /// to another once all of them were: a name a glob, the prelude or a package gave it was
  /// bound otherwise by a `use` item resolved after it. Reported at the path's first segment.
  UseResolutionChanged,
  /// A `use` item binds a name its module declares in the same namespace, as a definition or, in
  /// the type namespace, as a child module. Reported at the name the `use` binds, with a label at
  /// the declaration.
  UseDeclarationCollision,
  /// Two `use` items, or two names of one, bind one name in one namespace of one module to two
  /// different items. Reported at the later in source order, with a label at the first; one item
  /// bound twice is no error.
  UseNameCollision,
  /// A supplied package declares a type with the name of a primitive of the prelude: `bool`,
  /// `char`, `f32`, `f64`, `iN`, `uN`, `string`, `bytes`, `NonZeroIN` or `NonZeroUN`. Within its
  /// module the name then names the declaration. A warning: GraphQL schemas declare such names
  /// freely. A root package's definition that replaces a GraphQL built-in shadows nothing, and is
  /// not reported.
  ShadowedPrimitive,

  // -- Lowering ----------------------------------------------------------------------------------
  /// A `where` predicate whose left side is not one of its definition's own type parameters,
  /// written with no type argument, or any `where` clause on an extension: the model holds a bound
  /// only on a definition's own parameter, under the definition. Reported at the predicate's left
  /// side, or at the extension's clause, and nothing of it is in the model. Or a bound whose right
  /// side names no interface: a definition of another kind, an alias such as `NonZeroU32`, or a
  /// type parameter. Reported at the right side, and the bound is in the model as written.
  InvalidBound,

  // -- Types -------------------------------------------------------------------------------------
  /// A use with a count of type arguments its definition does not take. A type occurrence writes
  /// more type arguments than its definition has type parameters, or fewer than it takes, every
  /// parameter from the first of a trailing run of defaulted ones being left to its default: it is
  /// reported where it is written, with a label at the definition's name. So is a directive
  /// application, at its path. A type parameter, or an alias such as `NonZeroU32`, written with
  /// type arguments is reported where it is written. An occurrence that leaves a type argument to
  /// a default that cannot fill it is reported where it is written, with a label at that default.
  /// Each such occurrence has the unresolved type.
  ///
  /// Lowering reports two lists of type parameters of the wrong length under it too. An
  /// extension's list names its target's type parameters by position, one name each, and names
  /// another number of them: reported at the list, with a label at the definition's name; the
  /// extension still contributes what it writes. Or a definition that replaces a GraphQL built-in
  /// writes one, where the built-in's identity has none: reported at the list, and nothing of the
  /// list is in the model.
  GenericArity,
  /// A default of a definition's type parameter that can never fill. A type parameter with no
  /// default follows one with a default: type arguments bind by position, so that default could
  /// never fill, and the first such parameter is reported, at its name, with a label at the
  /// default before it. Or a group of the definition's defaults need each other, a default that
  /// names its own parameter included: a use that leaves the group's lowest parameter out leaves
  /// out the whole group, so that parameter's default can never fill, and each such group is
  /// reported once, at that default, with a label, for a group of more than one, where the next of
  /// its members to name that parameter first names it. Or an occurrence written inside a default
  /// leaves out an argument whose filling leads back to a default being filled, through other
  /// definitions or through its own: the default it is written in can never fill, and the
  /// occurrence is reported where it is written.
  GenericDefault,
  /// An instantiation of a definition whose type argument does not satisfy a bound the definition
  /// writes on that type parameter. The argument, taken without its own `!`, satisfies the bound's
  /// interface type, with the instantiation's arguments in place of the definition's type
  /// parameters, when it is that interface type, or declares it, or is a type parameter bounded by
  /// it or by an interface that declares it; `core`'s `MapKey` is satisfied intrinsically too. Each
  /// occurrence that writes such an instantiation is reported where it is written, once, for the
  /// first of the definition's bounds that fails, with a label at the bound and one at the type
  /// argument, written or filled from a default. The occurrence keeps its type.
  ///
  /// A directive application is an instantiation of its directive too. Once its type arguments are
  /// complete, the ones it writes and then those its directive's defaults fill, its type is judged
  /// against its directive's bounds, once for each distinct type. Each application whose type
  /// fails is reported at its path, naming the directive with its `@`, for the first of the
  /// directive's bounds that fails, with a label at the bound and one at the type argument where
  /// the application writes it, or else at the directive's default that filled it.
  ///
  /// A bound of `MapKey` that a `NonZero` fails is passed over: that `NonZero` holds what is no
  /// integer primitive, and is [`NonZeroArgument`](Self::NonZeroArgument) where it is written.
  UnsatisfiedBound,
  /// A group of type aliases whose aliased types name one another, directly or through other
  /// aliases, at any depth. A cyclic alias has no expansion; reported once for each cyclic group,
  /// at the name of its least member.
  AliasCycle,

  // -- Values ------------------------------------------------------------------------------------
  /// A number out of the range of the type expected where it is written. An integer out of the
  /// range of an integer primitive of any width but an unsuffixed 32-bit signed one, or of the
  /// primitive a `NonZero` holds when that is not an unsuffixed `i32`; a float, or an integer
  /// where a float is expected, out of `f32`'s range, or a suffixed `f64` out of `f64`'s range;
  /// and an element of a `bytes` list out of a byte's range, 0 to 255. Unsuffixed `i32`, `Int`,
  /// `id`'s integers, `NonZero<i32>`, `f64` and `Float` keep GraphQL's own code, the one of the
  /// place the value is written in. Reported at the literal, whose value is unresolved, or for a
  /// `bytes` element at the element, the list being the one unresolved value; the help gives the
  /// type's range as a formula.
  WidthOverflow,
  /// A zero where `core`'s `NonZero` is expected, of any width, in any radix and with either sign,
  /// in a default or in a directive's argument. Reported at the literal, whose value is unresolved.
  NonZeroZero,
  /// A collection literal out of its place. A `set!{…}` is a value of a set alone, and a
  /// `map!{…}` of a map alone: one where a type that is no collection of its shape is expected,
  /// but a custom scalar that is no collection, which keeps any literal, is reported at the
  /// literal; one whose expected type takes no value, or still names a type parameter, is kept as
  /// written, and nothing is said. And a set or a map, an extern one among them, takes its own
  /// literal and `null` alone: any other literal is reported at the literal, with the collection's
  /// form in the help (and, for a suffixed number, both types), unless the switch
  /// [`extern_collections_as_written`](crate::graphqlx::Options::extern_collections_as_written)
  /// keeps an extern one's literal that is no collection literal as written. Either is
  /// unresolved, and nothing it holds is a value of its own. Or a set literal that holds
  /// one element twice, or a map literal that holds one key twice, two being one when their
  /// coerced values are, `1` and `0x1` one integer and `"4"` and `4` one `id`: reported at the
  /// later occurrence, with a label at the first, where the literal is written; the literal keeps
  /// everything it holds.
  CollectionLiteral,
  /// A constant's value does not fit the type the constant declares. Reported at the value, whose
  /// value row is unresolved.
  InvalidConstantValue,
  /// A group of constants whose values need one another, directly or through defaults filled for
  /// omitted fields of input object literals. Reported once per cyclic group, at the name of its
  /// least constant, labelled where each next member is named or filled. Every constant in the
  /// group has no value, and uses of it are unresolved without further diagnostics.
  ConstantCycle,
  /// A constant used where the expected type is an enum that declares a value of the constant's
  /// name, however the use is written: `RED`, `~::RED` or `m::RED`. Reported at the use, labelled
  /// at the constant and at the enum's value; write `Enum::VALUE` for the enum value, or rename the
  /// constant with `use … as`.
  ConstantEnumCollision,
  /// A constant expression's computed value overflows its expected type: at an operator under
  /// [`IntegerArithmetic::EveryStep`](crate::graphqlx::IntegerArithmetic::EveryStep) or
  /// [`IntegerArithmetic::Rust`](crate::graphqlx::IntegerArithmetic::Rust), at a left shift or an
  /// unsigned `!`'s operand under
  /// [`IntegerArithmetic::FinalValue`](crate::graphqlx::IntegerArithmetic::FinalValue), at a
  /// position's final check, or when a float operation produces infinity or NaN.
  ArithmeticOverflow,
  /// Division or remainder by zero in a constant expression, integer or float. Reported at the
  /// operator.
  DivisionByZero,
  /// A shift's amount in a constant expression is outside `0..width` for the type being shifted.
  /// Reported at the shift operator.
  ShiftOutOfRange,
  /// An operator where no operator may stand, an operand of another kind than the one computed
  /// (including mixing integers and floats unless
  /// [`Options::integer_operands_in_floats`](crate::graphqlx::Options::integer_operands_in_floats)
  /// is on), or a `const { … }` block or literal inside one where a custom scalar is expected.
  InvalidOperand,
  /// An object literal in an output field's default, or in a definition's own, leaves out a field
  /// that has no default: neither its own nor its type's, a default that leads back to itself being
  /// none. Or a path there names a type for its own default, `= Impl`, and the type has none.
  /// Reported once at the value, a literal's labelled at the first such field, or, for a default
  /// whose type names type parameters, at each use of an instantiation whose type arguments leave
  /// it without one. The help names what leads back, or the growing definition whose instantiation
  /// is not read. The literal keeps what it writes.
  MissingDefault,
  /// A field that states its default twice: with `= …`, and with an application of a directive that
  /// states one, as [`Package::with_default_directive`](crate::graphqlx::Package::with_default_directive)
  /// says. Reported at the application, labelled at the value after the `=`, which is the field's
  /// default.
  DuplicateDefault,
  /// A value of a union that is a value of more than one of its members: it fits more than one
  /// exactly, or, where it fits none so, more than one by coercion; or it is a name that both a
  /// member and a value of a member enum have, where the member's own default may stand. Neither a
  /// number's range nor an object's fields choose a member. Reported at the value, with how to
  /// write each in the help; what an instantiation's type arguments make one is reported at the
  /// instantiation, with the code of the site the value is written at.
  AmbiguousUnionValue,
  /// A default in a generic definition depends on a type parameter that has no default type: its
  /// type names the parameter, or the type written before a value of it does, and a literal of it
  /// stands there. What it is worth would be known at no definition, and only where someone
  /// instantiates it. Reported once at the default, labelled at each such parameter. A default no
  /// literal of which stands at a type parameter needs none, as `xs: [T] = []` and
  /// `xs: [[T]] = [null]` do not; and one whose parameters all have default types is checked under
  /// them, where it is written.
  ParameterTypedDefault,

  // -- smear's rules -----------------------------------------------------------------------------
  /// A package other than the root package writes a `schema` definition or a schema extension. A
  /// dependency is a library, and the schema is the root package's, which alone defines and
  /// extends it. Reported at the item's first keyword, `schema` or `extend`; the item gives the
  /// schema nothing.
  SchemaOutsideRoot,
  /// An extension of a definition the package that writes it may not extend. A package extends
  /// its own definitions alone, so that a definition is the same in every program that holds it:
  /// an extension of another supplied package's type or directive is refused. A definition of
  /// `core`, `alloc` or `std`, a GraphQL built-in the root package replaces among them, is
  /// extended by the root package alone, and only with directives. Reported at the extension's
  /// target path, with a label at the definition's name when the definition has a position. The
  /// root package's extension that adds more than directives to one of GraphQL's introspection
  /// types, `__Type` and the seven others, is refused the same way under GraphQL's own code,
  /// `smear::schema::introspection-type-extension`, as GraphQL refuses it.
  ///
  /// Nor may those directives say what the built-in is: in the root package's extension of a
  /// built-in it did not write, each application of `core`'s `@marker`, `@set` or `@map` is
  /// reported too, at the application's path, with the same label. A built-in the root package
  /// replaces is the root package's own, and its extension may. Nor may they bind it to a host
  /// type: each application of `core`'s `@extern` there is reported likewise, a built-in's host
  /// type being given by `@repr(for: …)` on the schema alone.
  OrphanExtension,
  /// An enum that declares a type parameter. An enum's values are names that hold no type, so an
  /// enum takes no type parameter. Reported once, at the enum's first type parameter's name; each
  /// use of the enum is still counted and typed as any generic definition's is.
  GenericEnum,
  /// A marker, an interface `core`'s `@marker` makes one, used as a marker may not be. A marker
  /// has no field: one that declares any is reported once, at the first field its own package
  /// wrote, with a label at the marker's name. A marker is named only as an `implements` entry or
  /// as a bound's interface, the outermost type there: named anywhere else, a type argument and a
  /// list's element included, it is reported where it is named. And a scalar, an enum, an input
  /// object or a union implements markers only: an entry of its `implements` that names what is no
  /// marker, a type parameter among them, is reported where it is written.
  MarkerMisuse,
  /// A scalar whose own package makes it a collection with a count of type parameters the
  /// collection does not have: `core`'s `@set` makes a scalar of one type parameter a set, and
  /// `@map` one of two a map. The first application of `@set` on a scalar that has not exactly
  /// one, or of `@map` on one that has not exactly two, is reported at its path, with a label at
  /// the scalar's name; one that applies both is reported once, at the later of the two, whatever
  /// its count. An application another package writes gives the scalar no meaning, and is not
  /// judged here.
  CollectionArity,
  /// `core`'s `TypeRef` where it may not stand. It is the type of a value that names a
  /// definition, which only a directive's arguments hold: it stands as the type of a directive
  /// definition's argument or of an input field, under lists alone, and nowhere else, a field's
  /// type or argument, a type argument of any generic definition, a collection's included, an
  /// application's type argument, a union member or a default among them. Reported where it is
  /// named.
  TypeRefMisuse,
  /// `core`'s `NonZero` of what is no integer primitive at least one bit wide, written without
  /// `!`. `NonZero` makes an integer never zero, so its type argument is the integer primitive
  /// itself: a float, `string`, an object, a list, `u0`, a type parameter and an integer written
  /// with `!` are each refused. Judged by the occurrence's type, an alias such as `NonZeroU32`
  /// being `NonZero` of the integer it spells, and reported where `NonZero` is written, with a
  /// label at its type argument.
  NonZeroArgument,
  /// A type parameter with the name of an earlier type parameter of its definition, or a name an
  /// extension's own list gives one of its target's type parameters after it gave it to an
  /// earlier one. A type argument binds by position, and the definition, or the extension, names
  /// a parameter by its name, which would name the first of the two alone. Reported at the later
  /// name, with a label at the first of that name.
  DuplicateTypeParameter,
  /// `core`'s `@extern` misused. A language binds a scalar once: an `@extern` whose `lang` an
  /// earlier one its package binds the scalar with has, told by the cooked strings, is reported at
  /// its path, with a label at the earlier. And `@extern` binds a scalar its own package defines:
  /// one the root package writes on a GraphQL built-in its own definition replaces, in that
  /// definition or its extension, is reported at its path, a built-in's host type being given by
  /// `@repr(for: …)` on the schema alone.
  ExternMisuse,
  /// `core`'s `@repr` misused. `for` names the type the schema chooses a default host type for: an
  /// `@repr` on the schema whose `for` is absent or `null` is reported at its path, and one on a
  /// field, an argument or an input field that writes `for` at `for`'s name. A position chooses
  /// its host type once in each language, and the schema once for each type and language: an
  /// `@repr` whose `lang`, or whose `for` and `lang`, an earlier one there has is reported at its
  /// path, with a label at the earlier.
  ReprMisuse,
  /// A use above the tier the package that writes it declares, the least of `core`, `alloc` and
  /// `std` its definitions may need. Below `std`: a list in a `core` package, reported where it is
  /// written; an occurrence of another package's definition that needs more, counting the
  /// defaults it leaves out and capped at that package's own tier, reported where it is written,
  /// with a label at a default that raised it; `core`'s `@heap` on a field, an argument or an input
  /// field in a `core` package, at its path; and an extern whose `tier` is above the tier of the
  /// package that declares its scalar, at that `tier`. A use of a definition of the package's own
  /// is not reported: what raises that definition is, where the package wrote it. What a directive
  /// definition writes and an application's type arguments are compile-time metadata, and so is
  /// what a definition holds that only the types of a directive no operation can apply, and
  /// application type arguments, reach, [`Def::is_metadata`](crate::graphqlx::Def::is_metadata):
  /// none of it is judged, unless the analysis runs under
  /// [`judged_metadata`](crate::graphqlx::Options::judged_metadata), which judges it as every other
  /// use is judged, `@heap` on a directive's argument included, and an application of another
  /// package's generic directive by the type arguments it leaves to its defaults, reported at its
  /// path and labelled at the default. A definition a type outside metadata names too, such as the
  /// argument type of a directive an operation can apply, is judged where it is written; and while
  /// such a directive holds one of its own type parameters in an argument's type, every such definition
  /// is judged, since an operation can fill that parameter with any of them. A report within a
  /// definition compile-time metadata reaches, which a type outside it reaches too, is labelled at
  /// where that reach entered, which for what such a parameter can receive is that argument's type.
  Tier,
  /// A type alias used where an alias may not stand: as the target of an `extend` item. Reported
  /// at the target, with a help naming the definition the alias expands to.
  AliasMisuse,
  /// A constant's declared type is not an input type: under its lists, it names an object or an
  /// interface, or a collection or a union holding one. Reported at the type occurrence that names
  /// the non-input type.
  ConstantTypeNotInputType,
  /// A union with a member that is non-null. A union's member is a type of any kind, and nullable:
  /// a value of the union is a value of one member, and whether there is one at all is written
  /// where the union is used. Reported at a member written with `!`, or that names a type alias
  /// whose expansion is non-null; and at each instantiation that gives a non-null type to a type
  /// parameter that is a member, or is passed on to one, at the argument, or at the occurrence for
  /// an argument a default fills, with a label where the parameter stands. A set's element and a
  /// map's key are non-null in every instantiation: a collection's own definition that gives one to
  /// such a parameter is reported once, where it gives it.
  UnionMemberNonNull,
  /// A union that contains itself: that is one of its own flattened members, directly, through
  /// other unions, or through a type parameter another union has for a member, as in
  /// `union Loop = Relay<Loop>` with `union Relay<T> = T`. A union that holds itself in a list or a
  /// collection, or in a member's field, is a union like another. Reported once for each cyclic
  /// group, at the member that comes back to its least union, with a label at the member the cycle
  /// leaves that union by when it is another.
  UnionCycle,
  /// A union with a member that no input position takes, an object or an interface, beside one that
  /// no output position takes, an input object, each through lists, collections and the unions it
  /// is flattened from: no position would take a value of either. Members that name a type
  /// parameter take no side in it; what an instantiation gives them is judged where the
  /// instantiation stands. Reported once for a union, at the first member of the second side, with
  /// a label at one of the first; or at a member that is of both sides alone, labelled within it
  /// where it writes the two.
  MixedUnion,

  // -- The rule a backend composes ---------------------------------------------------------------
  /// A generic definition that reaches itself with a type argument that grows, so that a backend
  /// that makes one copy per instantiation would need an endless family of them. Reported at one
  /// of three places:
  ///
  /// - a written type occurrence, in a member's type, an `implements` entry, a union member or a
  ///   directive application's type argument, whose type is an instantiation that grows, with a
  ///   label at the type argument that grows where the occurrence writes it, or at the default
  ///   that fills it;
  /// - such an occurrence whose type holds one only in what defaults filled, with a label at the
  ///   default that filled the first argument that holds one;
  /// - the path of a directive application whose type, its directive's instantiation with every
  ///   type argument ([`Application::ty`](crate::graphqlx::Application::ty)), is one that grows,
  ///   with a label at the type argument that grows where the application writes it, or at the
  ///   default that fills it; or whose type holds one only in what its directive's defaults
  ///   filled, with a label at the default that filled the first argument that holds one.
  ///
  /// Where the type itself grows, the help asks for the type parameter itself, or a type that
  /// names none, in place of the argument that grows. Where the growth is held in what a default
  /// filled, at an occurrence or at an application, the help asks for the type argument the
  /// default fills to be written, or for the default to change.
  ///
  /// [`analyze`](crate::graphqlx::analyze) never reports it: only
  /// [`UnboundedInstantiation`](crate::graphqlx::UnboundedInstantiation), the rule a backend
  /// composes into its own walk, does, and a [`Lowering`](crate::graphqlx::Lowering), at the
  /// occurrence that reaches an instantiation of a definition that grows which the program writes
  /// nowhere.
  UnboundedInstantiation,

  // -- Lowering to GraphQL -----------------------------------------------------------------------
  /// Two types of a lowered schema have one name in GraphQL: two definitions of one name in two
  /// modules, a definition named as an instantiation is, or a type named as one of GraphQL's own
  /// scalars. Reported at the later of the two, with a label at the earlier. So is a member of a
  /// union that an input holds and that is one type in GraphQL with an earlier member, or
  /// whose field has the name of an earlier one's, at the later member.
  /// [`Lowering::lower`](crate::graphqlx::Lowering::lower) alone reports it.
  LoweredNameCollision,
  /// The name that a lowering makes for a type, or for the field of a union's member in an input, is
  /// longer than 255 octets, or there is none, for that field or the object around a union's member
  /// whose own name gives none. Reported at the definition of a type with no type argument, at the
  /// member for such a field or object, and else at the occurrence that reaches the type first.
  /// [`Lowering::lower`](crate::graphqlx::Lowering::lower) alone reports it.
  InvalidGraphqlName,
  /// What GraphQL has no words for: a type of more than 15 lists and `!`s, at the occurrence; an
  /// argument or input field left out that is non-null and has no default, at the member; a field
  /// left out of a type though an interface that the type declares shows it, at the field, with a
  /// label at the interface's; a `TypeRef`, at the occurrence; and the default of an argument or an
  /// input field that would be another value in GraphQL, or that GraphQL cannot spell, at the value,
  /// or at the name of a field that it sets and that is left out.
  /// [`Lowering::lower`](crate::graphqlx::Lowering::lower) reports these, and `Lowered::schema` a
  /// text that it cannot read back.
  UnsupportedInGraphql,

  // -- Resources ---------------------------------------------------------------------------------
  /// A bound of the analysis's limits was passed, or a lowering's.
  ResourceLimit,
}

impl DiagnosticKind {
  /// Every kind, in declaration order.
  pub const ALL: &'static [Self] = &[
    Self::DuplicateFilePath,
    Self::InvalidFilePath,
    Self::InvalidPackageName,
    Self::ReservedPackageName,
    Self::DuplicatePackageName,
    Self::MissingDependency,
    Self::InvalidDirectoryName,
    Self::ModuleDefinedTwice,
    Self::ModuleTypeCollision,
    Self::UnknownItem,
    Self::UnknownPackage,
    Self::UnresolvedPath,
    Self::AmbiguousGlob,
    Self::UrlUnsupported,
    Self::FilePathUse,
    Self::UseResolutionChanged,
    Self::UseDeclarationCollision,
    Self::UseNameCollision,
    Self::ShadowedPrimitive,
    Self::InvalidBound,
    Self::GenericArity,
    Self::GenericDefault,
    Self::UnsatisfiedBound,
    Self::AliasCycle,
    Self::WidthOverflow,
    Self::NonZeroZero,
    Self::CollectionLiteral,
    Self::InvalidConstantValue,
    Self::ConstantCycle,
    Self::ConstantEnumCollision,
    Self::ArithmeticOverflow,
    Self::DivisionByZero,
    Self::ShiftOutOfRange,
    Self::InvalidOperand,
    Self::MissingDefault,
    Self::DuplicateDefault,
    Self::AmbiguousUnionValue,
    Self::ParameterTypedDefault,
    Self::SchemaOutsideRoot,
    Self::OrphanExtension,
    Self::GenericEnum,
    Self::MarkerMisuse,
    Self::CollectionArity,
    Self::TypeRefMisuse,
    Self::NonZeroArgument,
    Self::DuplicateTypeParameter,
    Self::ExternMisuse,
    Self::ReprMisuse,
    Self::Tier,
    Self::AliasMisuse,
    Self::ConstantTypeNotInputType,
    Self::UnionMemberNonNull,
    Self::UnionCycle,
    Self::MixedUnion,
    Self::UnboundedInstantiation,
    Self::LoweredNameCollision,
    Self::InvalidGraphqlName,
    Self::UnsupportedInGraphql,
    Self::ResourceLimit,
  ];

  /// The kind's code: `smear::graphqlx::<rule>`.
  #[inline]
  pub const fn code(&self) -> Code {
    match self {
      Self::DuplicateFilePath => Code::new("smear::graphqlx::duplicate-file-path"),
      Self::InvalidFilePath => Code::new("smear::graphqlx::invalid-file-path"),
      Self::InvalidPackageName => Code::new("smear::graphqlx::invalid-package-name"),
      Self::ReservedPackageName => Code::new("smear::graphqlx::reserved-package-name"),
      Self::DuplicatePackageName => Code::new("smear::graphqlx::duplicate-package-name"),
      Self::MissingDependency => Code::new("smear::graphqlx::missing-dependency"),
      Self::InvalidDirectoryName => Code::new("smear::graphqlx::invalid-directory-name"),
      Self::ModuleDefinedTwice => Code::new("smear::graphqlx::module-defined-twice"),
      Self::ModuleTypeCollision => Code::new("smear::graphqlx::module-type-collision"),
      Self::UnknownItem => Code::new("smear::graphqlx::unknown-item"),
      Self::UnknownPackage => Code::new("smear::graphqlx::unknown-package"),
      Self::UnresolvedPath => Code::new("smear::graphqlx::unresolved-path"),
      Self::AmbiguousGlob => Code::new("smear::graphqlx::ambiguous-glob"),
      Self::UrlUnsupported => Code::new("smear::graphqlx::url-unsupported"),
      Self::FilePathUse => Code::new("smear::graphqlx::file-path-use"),
      Self::UseResolutionChanged => Code::new("smear::graphqlx::use-resolution-changed"),
      Self::UseDeclarationCollision => Code::new("smear::graphqlx::use-declaration-collision"),
      Self::UseNameCollision => Code::new("smear::graphqlx::use-name-collision"),
      Self::ShadowedPrimitive => Code::new("smear::graphqlx::shadowed-primitive"),
      Self::InvalidBound => Code::new("smear::graphqlx::invalid-bound"),
      Self::GenericArity => Code::new("smear::graphqlx::generic-arity"),
      Self::GenericDefault => Code::new("smear::graphqlx::generic-default"),
      Self::UnsatisfiedBound => Code::new("smear::graphqlx::unsatisfied-bound"),
      Self::AliasCycle => Code::new("smear::graphqlx::alias-cycle"),
      Self::WidthOverflow => Code::new("smear::graphqlx::width-overflow"),
      Self::NonZeroZero => Code::new("smear::graphqlx::nonzero-zero"),
      Self::CollectionLiteral => Code::new("smear::graphqlx::collection-literal"),
      Self::InvalidConstantValue => Code::new("smear::graphqlx::invalid-constant-value"),
      Self::ConstantCycle => Code::new("smear::graphqlx::constant-cycle"),
      Self::ConstantEnumCollision => Code::new("smear::graphqlx::constant-enum-collision"),
      Self::ArithmeticOverflow => Code::new("smear::graphqlx::arithmetic-overflow"),
      Self::DivisionByZero => Code::new("smear::graphqlx::division-by-zero"),
      Self::ShiftOutOfRange => Code::new("smear::graphqlx::shift-out-of-range"),
      Self::InvalidOperand => Code::new("smear::graphqlx::invalid-operand"),
      Self::MissingDefault => Code::new("smear::graphqlx::missing-default"),
      Self::DuplicateDefault => Code::new("smear::graphqlx::duplicate-default"),
      Self::AmbiguousUnionValue => Code::new("smear::graphqlx::ambiguous-union-value"),
      Self::ParameterTypedDefault => Code::new("smear::graphqlx::parameter-typed-default"),
      Self::SchemaOutsideRoot => Code::new("smear::graphqlx::schema-outside-root"),
      Self::OrphanExtension => Code::new("smear::graphqlx::orphan-extension"),
      Self::GenericEnum => Code::new("smear::graphqlx::generic-enum"),
      Self::MarkerMisuse => Code::new("smear::graphqlx::marker-misuse"),
      Self::CollectionArity => Code::new("smear::graphqlx::collection-arity"),
      Self::TypeRefMisuse => Code::new("smear::graphqlx::typeref-misuse"),
      Self::NonZeroArgument => Code::new("smear::graphqlx::nonzero-argument"),
      Self::DuplicateTypeParameter => Code::new("smear::graphqlx::duplicate-type-parameter"),
      Self::ExternMisuse => Code::new("smear::graphqlx::extern-misuse"),
      Self::ReprMisuse => Code::new("smear::graphqlx::repr-misuse"),
      Self::Tier => Code::new("smear::graphqlx::tier"),
      Self::AliasMisuse => Code::new("smear::graphqlx::alias-misuse"),
      Self::ConstantTypeNotInputType => Code::new("smear::graphqlx::constant-type-not-input-type"),
      Self::UnionMemberNonNull => Code::new("smear::graphqlx::union-member-non-null"),
      Self::UnionCycle => Code::new("smear::graphqlx::union-cycle"),
      Self::MixedUnion => Code::new("smear::graphqlx::mixed-union"),
      Self::UnboundedInstantiation => Code::new("smear::graphqlx::unbounded-instantiation"),
      Self::LoweredNameCollision => Code::new("smear::graphqlx::lowered-name-collision"),
      Self::InvalidGraphqlName => Code::new("smear::graphqlx::invalid-graphql-name"),
      Self::UnsupportedInGraphql => Code::new("smear::graphqlx::unsupported-in-graphql"),
      Self::ResourceLimit => Code::new("smear::graphqlx::resource-limit"),
    }
  }

  /// The short phrase the analysis puts beside the kind's primary location.
  pub(crate) const fn title(&self) -> &'static str {
    match self {
      Self::DuplicateFilePath => "duplicate file path",
      Self::InvalidFilePath => "invalid file path",
      Self::InvalidPackageName => "invalid package name",
      Self::ReservedPackageName => "reserved package name",
      Self::DuplicatePackageName => "duplicate package name",
      Self::MissingDependency => "dependency not supplied",
      Self::InvalidDirectoryName => "invalid directory name",
      Self::ModuleDefinedTwice => "module defined twice",
      Self::ModuleTypeCollision => "module and type of one name",
      Self::UnknownItem => "item of an unknown kind",
      Self::UnknownPackage => "unknown package",
      Self::UnresolvedPath => "unresolved path",
      Self::AmbiguousGlob => "name two globs give",
      Self::UrlUnsupported => "URL source not supported",
      Self::FilePathUse => "string source names a file",
      Self::UseResolutionChanged => "use resolved otherwise",
      Self::UseDeclarationCollision => "use and declaration of one name",
      Self::UseNameCollision => "two uses of one name",
      Self::ShadowedPrimitive => "declaration shadows a primitive",
      Self::InvalidBound => "invalid bound",
      Self::GenericArity => "wrong number of type arguments",
      Self::GenericDefault => "type parameter default that can never fill",
      Self::UnsatisfiedBound => "unsatisfied bound",
      Self::AliasCycle => "cyclic type alias",
      Self::WidthOverflow => "out of the type's range",
      Self::NonZeroZero => "zero where `NonZero` is expected",
      Self::CollectionLiteral => "collection literal out of place",
      Self::InvalidConstantValue => "invalid constant value",
      Self::ConstantCycle => "constant cycle",
      Self::ConstantEnumCollision => "constant collides with enum value",
      Self::ArithmeticOverflow => "arithmetic overflow",
      Self::DivisionByZero => "division by zero",
      Self::ShiftOutOfRange => "shift amount out of range",
      Self::InvalidOperand => "invalid operand",
      Self::MissingDefault => "missing default",
      Self::DuplicateDefault => "second default",
      Self::AmbiguousUnionValue => "ambiguous union value",
      Self::ParameterTypedDefault => "default under a type parameter without a default type",
      Self::SchemaOutsideRoot => "schema outside the root package",
      Self::OrphanExtension => "orphan extension",
      Self::GenericEnum => "generic enum",
      Self::MarkerMisuse => "marker misused",
      Self::CollectionArity => "wrong number of a collection's type parameters",
      Self::TypeRefMisuse => "`TypeRef` where it may not stand",
      Self::NonZeroArgument => "invalid `NonZero` argument",
      Self::DuplicateTypeParameter => "duplicate type parameter",
      Self::ExternMisuse => "`@extern` misused",
      Self::ReprMisuse => "`@repr` misused",
      Self::Tier => "above the package's tier",
      Self::AliasMisuse => "type alias misused",
      Self::ConstantTypeNotInputType => "constant type is not an input type",
      Self::UnionMemberNonNull => "union member is non-null",
      Self::UnionCycle => "union contains itself",
      Self::MixedUnion => "union mixes input and output types",
      Self::UnboundedInstantiation => "unbounded instantiation",
      Self::LoweredNameCollision => "one name for two types in GraphQL",
      Self::InvalidGraphqlName => "no name for GraphQL",
      Self::UnsupportedInGraphql => "unsupported in GraphQL",
      Self::ResourceLimit => "resource limit exceeded",
    }
  }

  /// The severity the analysis reports the kind at.
  #[inline]
  pub const fn severity(&self) -> Severity {
    match self {
      Self::DuplicateFilePath
      | Self::InvalidFilePath
      | Self::InvalidPackageName
      | Self::ReservedPackageName
      | Self::DuplicatePackageName
      | Self::MissingDependency
      | Self::InvalidDirectoryName
      | Self::ModuleDefinedTwice
      | Self::ModuleTypeCollision
      | Self::UnknownItem
      | Self::UnknownPackage
      | Self::UnresolvedPath
      | Self::AmbiguousGlob
      | Self::UrlUnsupported
      | Self::FilePathUse
      | Self::UseResolutionChanged
      | Self::UseDeclarationCollision
      | Self::UseNameCollision
      | Self::InvalidBound
      | Self::GenericArity
      | Self::GenericDefault
      | Self::UnsatisfiedBound
      | Self::AliasCycle
      | Self::WidthOverflow
      | Self::NonZeroZero
      | Self::CollectionLiteral
      | Self::InvalidConstantValue
      | Self::ConstantCycle
      | Self::ConstantEnumCollision
      | Self::ArithmeticOverflow
      | Self::DivisionByZero
      | Self::ShiftOutOfRange
      | Self::InvalidOperand
      | Self::MissingDefault
      | Self::DuplicateDefault
      | Self::AmbiguousUnionValue
      | Self::ParameterTypedDefault
      | Self::SchemaOutsideRoot
      | Self::OrphanExtension
      | Self::GenericEnum
      | Self::MarkerMisuse
      | Self::CollectionArity
      | Self::TypeRefMisuse
      | Self::NonZeroArgument
      | Self::DuplicateTypeParameter
      | Self::ExternMisuse
      | Self::ReprMisuse
      | Self::Tier
      | Self::AliasMisuse
      | Self::ConstantTypeNotInputType
      | Self::UnionMemberNonNull
      | Self::UnionCycle
      | Self::MixedUnion
      | Self::UnboundedInstantiation
      | Self::LoweredNameCollision
      | Self::InvalidGraphqlName
      | Self::UnsupportedInGraphql
      | Self::ResourceLimit => Severity::Error,
      Self::ShadowedPrimitive => Severity::Warning,
    }
  }
}

/// The `smear::schema` codes the analysis shares with GraphQL's own validator.
///
/// Each is a rule of GraphQL's own, which the analysis reports under the schema builder's code
/// because the rule is the same rule in both dialects: a consumer sees one vocabulary across the
/// two. A consumer waives one by filtering its code out, by name, and each constant here is that
/// name; [`ALL`](crate::graphqlx::schema::ALL) lists them. The list grows as the analysis does.
/// [`DiagnosticKind`] lists the analyzer's own family, `smear::graphqlx`.
//
// An outer doc comment of a module resolves its links in the parent module, this one: `ALL` names
// nothing here, and `DiagnosticKind` is this module's own.
pub mod schema {
  use tokora::diagnostic::Code;

  /// Every shared code the analysis reports, in declaration order.
  pub const ALL: &[Code] = &[
    DUPLICATE_TYPE_NAME,
    DUPLICATE_DIRECTIVE_DEFINITION,
    RESERVED_TYPE_NAME,
    REDEFINED_BUILT_IN_TYPE,
    RESERVED_DIRECTIVE_NAME,
    UNDEFINED_TYPE,
    UNDEFINED_DIRECTIVE,
    UNDEFINED_EXTENSION_TARGET,
    UNDEFINED_IMPLEMENTS_INTERFACE,
    UNDEFINED_UNION_MEMBER,
    UNDEFINED_ROOT_OPERATION_TYPE,
    EXTENSION_KIND_MISMATCH,
    UNDEFINED_DIRECTIVE_ARGUMENT,
    DUPLICATE_ROOT_OPERATION_TYPE,
    DUPLICATE_SCHEMA_DEFINITION,
    INTROSPECTION_TYPE_EXTENSION,
    RESERVED_FIELD_NAME,
    RESERVED_ARGUMENT_NAME,
    RESERVED_ENUM_VALUE_NAME,
    RESERVED_INPUT_FIELD_NAME,
    RESERVED_DIRECTIVE_ARGUMENT_NAME,
    DUPLICATE_FIELD_NAME,
    DUPLICATE_ARGUMENT_NAME,
    DUPLICATE_ENUM_VALUE,
    DUPLICATE_INPUT_FIELD_NAME,
    DUPLICATE_DIRECTIVE_ARGUMENT_NAME,
    EMPTY_FIELDS_DEFINITION,
    EMPTY_UNION_MEMBERS,
    EMPTY_ENUM_VALUES,
    EMPTY_INPUT_FIELDS,
    FIELD_TYPE_NOT_OUTPUT_TYPE,
    ARGUMENT_TYPE_NOT_INPUT_TYPE,
    INPUT_FIELD_TYPE_NOT_INPUT_TYPE,
    DIRECTIVE_ARGUMENT_TYPE_NOT_INPUT_TYPE,
    IMPLEMENTS_NON_INTERFACE,
    SELF_IMPLEMENTING_INTERFACE,
    DEPRECATED_REQUIRED_ARGUMENT,
    DEPRECATED_REQUIRED_INPUT_FIELD,
    ONE_OF_FIELD_NOT_NULLABLE,
    ONE_OF_FIELD_HAS_DEFAULT,
    ONE_OF_ON_INPUT_OBJECT_EXTENSION,
    UNSUPPORTED_DIRECTIVE_LOCATION,
    DUPLICATE_DIRECTIVE_USE,
    DUPLICATE_DIRECTIVE_ARGUMENT_USE,
    SELF_REFERENTIAL_DIRECTIVE,
    SPECIFIED_BY_ON_BUILT_IN_SCALAR,
    ROOT_OPERATION_TYPE_NOT_OBJECT,
    SHARED_ROOT_OPERATION_TYPE,
    SCHEMA_EXTENSION_WITHOUT_SCHEMA,
    MISSING_QUERY_ROOT_OPERATION_TYPE,
    INVALID_DEFAULT_VALUE,
    INVALID_DIRECTIVE_ARGUMENT_VALUE,
    MISSING_REQUIRED_DIRECTIVE_ARGUMENT,
    UNDEFINED_INPUT_OBJECT_FIELD,
    MISSING_REQUIRED_INPUT_OBJECT_FIELD,
    DUPLICATE_IMPLEMENTS_INTERFACE,
    MISSING_TRANSITIVE_INTERFACE,
    MISSING_INTERFACE_FIELD,
    INVALID_INTERFACE_FIELD_TYPE,
    MISSING_INTERFACE_FIELD_ARGUMENT,
    INVALID_INTERFACE_FIELD_ARGUMENT_TYPE,
    UNEXPECTED_REQUIRED_ARGUMENT,
    INTERFACE_FIELD_NOT_DEPRECATED,
    DUPLICATE_UNION_MEMBER,
    CIRCULAR_NON_NULL_INPUT_FIELD,
    CIRCULAR_ONE_OF_INPUT_FIELD,
    INPUT_OBJECT_DEFAULT_VALUE_CYCLE,
  ];

  /// Two definitions in one module give a type one name: the schema builder's `DuplicateTypeName`.
  pub const DUPLICATE_TYPE_NAME: Code = Code::new("smear::schema::duplicate-type-name");

  /// Two definitions in one module give a directive one name: the schema builder's
  /// `DuplicateDirectiveDefinition`.
  pub const DUPLICATE_DIRECTIVE_DEFINITION: Code =
    Code::new("smear::schema::duplicate-directive-definition");

  /// A supplied package's type name begins with `__`: the schema builder's `ReservedTypeName`.
  pub const RESERVED_TYPE_NAME: Code = Code::new("smear::schema::reserved-type-name");

  /// A type of the root package's root module is named as one of GraphQL's introspection types:
  /// the schema builder's `RedefinedBuiltInType`.
  pub const REDEFINED_BUILT_IN_TYPE: Code = Code::new("smear::schema::redefined-built-in-type");

  /// A supplied package's directive name begins with `__`: the schema builder's
  /// `ReservedDirectiveName`.
  pub const RESERVED_DIRECTIVE_NAME: Code = Code::new("smear::schema::reserved-directive-name");

  /// A type position names, with one segment and no root, no type: the schema builder's
  /// `UndefinedType`.
  pub const UNDEFINED_TYPE: Code = Code::new("smear::schema::undefined-type");

  /// A directive application names, with one segment and no root, no directive: the schema
  /// builder's `UndefinedDirective`.
  pub const UNDEFINED_DIRECTIVE: Code = Code::new("smear::schema::undefined-directive");

  /// An extension's target names, with one segment and no root, nothing to extend:
  /// the schema builder's `UndefinedExtensionTarget`.
  pub const UNDEFINED_EXTENSION_TARGET: Code =
    Code::new("smear::schema::undefined-extension-target");

  /// An `implements` entry names, with one segment and no root, no interface: the schema builder's
  /// `UndefinedImplementsInterface`.
  pub const UNDEFINED_IMPLEMENTS_INTERFACE: Code =
    Code::new("smear::schema::undefined-implements-interface");

  /// A union member names, with one segment and no root, no type: the schema builder's
  /// `UndefinedUnionMember`.
  pub const UNDEFINED_UNION_MEMBER: Code = Code::new("smear::schema::undefined-union-member");

  /// A root operation names, with one segment and no root, no type: the schema builder's
  /// `UndefinedRootOperationType`.
  pub const UNDEFINED_ROOT_OPERATION_TYPE: Code =
    Code::new("smear::schema::undefined-root-operation-type");

  /// An extension's keyword is not the kind of the definition its target names: the schema
  /// builder's `ExtensionKindMismatch`.
  pub const EXTENSION_KIND_MISMATCH: Code = Code::new("smear::schema::extension-kind-mismatch");

  /// An application names an argument its directive does not declare: the schema builder's
  /// `UndefinedDirectiveArgument`.
  pub const UNDEFINED_DIRECTIVE_ARGUMENT: Code =
    Code::new("smear::schema::undefined-directive-argument");

  /// The schema is given a second root for one operation: the schema builder's
  /// `DuplicateRootOperationType`.
  pub const DUPLICATE_ROOT_OPERATION_TYPE: Code =
    Code::new("smear::schema::duplicate-root-operation-type");

  /// The root package writes a second schema definition: the schema builder's
  /// `DuplicateSchemaDefinition`.
  pub const DUPLICATE_SCHEMA_DEFINITION: Code =
    Code::new("smear::schema::duplicate-schema-definition");

  /// The root package's extension adds more than directives to an introspection type:
  /// the schema builder's `IntrospectionTypeExtension`.
  pub const INTROSPECTION_TYPE_EXTENSION: Code =
    Code::new("smear::schema::introspection-type-extension");

  /// A field's name begins with `__`: the schema builder's `ReservedFieldName`.
  pub const RESERVED_FIELD_NAME: Code = Code::new("smear::schema::reserved-field-name");

  /// A field's argument's name begins with `__`: the schema builder's `ReservedArgumentName`.
  pub const RESERVED_ARGUMENT_NAME: Code = Code::new("smear::schema::reserved-argument-name");

  /// An enum value's name begins with `__`: the schema builder's `ReservedEnumValueName`.
  pub const RESERVED_ENUM_VALUE_NAME: Code = Code::new("smear::schema::reserved-enum-value-name");

  /// An input field's name begins with `__`: the schema builder's `ReservedInputFieldName`.
  pub const RESERVED_INPUT_FIELD_NAME: Code = Code::new("smear::schema::reserved-input-field-name");

  /// A directive definition's argument's name begins with `__`: the schema builder's
  /// `ReservedDirectiveArgumentName`.
  pub const RESERVED_DIRECTIVE_ARGUMENT_NAME: Code =
    Code::new("smear::schema::reserved-directive-argument-name");

  /// An object's or an interface's field has the name of an earlier field: the schema builder's
  /// `DuplicateFieldName`.
  pub const DUPLICATE_FIELD_NAME: Code = Code::new("smear::schema::duplicate-field-name");

  /// A field's argument has the name of an earlier argument: the schema builder's
  /// `DuplicateArgumentName`.
  pub const DUPLICATE_ARGUMENT_NAME: Code = Code::new("smear::schema::duplicate-argument-name");

  /// An enum value has the name of an earlier value: the schema builder's `DuplicateEnumValue`.
  pub const DUPLICATE_ENUM_VALUE: Code = Code::new("smear::schema::duplicate-enum-value");

  /// An input object's field has the name of an earlier field: the schema builder's
  /// `DuplicateInputFieldName`.
  pub const DUPLICATE_INPUT_FIELD_NAME: Code =
    Code::new("smear::schema::duplicate-input-field-name");

  /// A directive definition's argument has the name of an earlier argument: the schema builder's
  /// `DuplicateDirectiveArgumentName`.
  pub const DUPLICATE_DIRECTIVE_ARGUMENT_NAME: Code =
    Code::new("smear::schema::duplicate-directive-argument-name");

  /// An object, or an interface that is no marker, holds no field: the schema builder's
  /// `EmptyFieldsDefinition`.
  pub const EMPTY_FIELDS_DEFINITION: Code = Code::new("smear::schema::empty-fields-definition");

  /// A union holds no member: the schema builder's `EmptyUnionMembers`.
  pub const EMPTY_UNION_MEMBERS: Code = Code::new("smear::schema::empty-union-members");

  /// An enum holds no value: the schema builder's `EmptyEnumValues`.
  pub const EMPTY_ENUM_VALUES: Code = Code::new("smear::schema::empty-enum-values");

  /// An input object holds no field: the schema builder's `EmptyInputFields`.
  pub const EMPTY_INPUT_FIELDS: Code = Code::new("smear::schema::empty-input-fields");

  /// A field's type, under its lists, is an input object: the schema builder's
  /// `FieldTypeNotOutputType`.
  pub const FIELD_TYPE_NOT_OUTPUT_TYPE: Code =
    Code::new("smear::schema::field-type-not-output-type");

  /// A field's argument's type, under its lists, is an object, an interface or a union that holds
  /// one: the schema builder's `ArgumentTypeNotInputType`.
  pub const ARGUMENT_TYPE_NOT_INPUT_TYPE: Code =
    Code::new("smear::schema::argument-type-not-input-type");

  /// An input field's type, under its lists, is an object, an interface or a union that holds one:
  /// the schema builder's `InputFieldTypeNotInputType`.
  pub const INPUT_FIELD_TYPE_NOT_INPUT_TYPE: Code =
    Code::new("smear::schema::input-field-type-not-input-type");

  /// A directive definition's argument's type, under its lists, is an object, an interface or a
  /// union that holds one: the schema builder's `DirectiveArgumentTypeNotInputType`.
  pub const DIRECTIVE_ARGUMENT_TYPE_NOT_INPUT_TYPE: Code =
    Code::new("smear::schema::directive-argument-type-not-input-type");

  /// An object's or an interface's `implements` entry names what is no interface:
  /// the schema builder's `ImplementsNonInterface`.
  pub const IMPLEMENTS_NON_INTERFACE: Code = Code::new("smear::schema::implements-non-interface");

  /// An interface lies on a cycle of `implements` entries: the schema builder's
  /// `SelfImplementingInterface`.
  pub const SELF_IMPLEMENTING_INTERFACE: Code =
    Code::new("smear::schema::self-implementing-interface");

  /// A required argument, a field's or a directive's, applies `@deprecated`: the schema builder's
  /// `DeprecatedRequiredArgument`.
  pub const DEPRECATED_REQUIRED_ARGUMENT: Code =
    Code::new("smear::schema::deprecated-required-argument");

  /// A required input field applies `@deprecated`: the schema builder's
  /// `DeprecatedRequiredInputField`.
  pub const DEPRECATED_REQUIRED_INPUT_FIELD: Code =
    Code::new("smear::schema::deprecated-required-input-field");

  /// A OneOf input object's field is written non-null: the schema builder's
  /// `OneOfFieldNotNullable`.
  pub const ONE_OF_FIELD_NOT_NULLABLE: Code = Code::new("smear::schema::one-of-field-not-nullable");

  /// A OneOf input object's field declares a default value: the schema builder's
  /// `OneOfFieldHasDefault`.
  pub const ONE_OF_FIELD_HAS_DEFAULT: Code = Code::new("smear::schema::one-of-field-has-default");

  /// An extension of an input object applies `@oneOf`: the schema builder's
  /// `OneOfOnInputObjectExtension`.
  pub const ONE_OF_ON_INPUT_OBJECT_EXTENSION: Code =
    Code::new("smear::schema::one-of-on-input-object-extension");

  /// A directive is applied at a location its definition does not list: the schema builder's
  /// `UnsupportedDirectiveLocation`.
  pub const UNSUPPORTED_DIRECTIVE_LOCATION: Code =
    Code::new("smear::schema::unsupported-directive-location");

  /// A directive that is not repeatable is applied again where it is applied: the schema builder's
  /// `DuplicateDirectiveUse`.
  pub const DUPLICATE_DIRECTIVE_USE: Code = Code::new("smear::schema::duplicate-directive-use");

  /// An application writes one of its directive's arguments again: the schema builder's
  /// `DuplicateDirectiveArgumentUse`.
  pub const DUPLICATE_DIRECTIVE_ARGUMENT_USE: Code =
    Code::new("smear::schema::duplicate-directive-argument-use");

  /// A directive lies on a cycle of the directives and types it names: the schema builder's
  /// `SelfReferentialDirective`.
  pub const SELF_REFERENTIAL_DIRECTIVE: Code =
    Code::new("smear::schema::self-referential-directive");

  /// `core`'s `@specifiedBy` is applied to a scalar of the built-in library: the schema builder's
  /// `SpecifiedByOnBuiltInScalar`.
  pub const SPECIFIED_BY_ON_BUILT_IN_SCALAR: Code =
    Code::new("smear::schema::specified-by-on-built-in-scalar");

  /// A written root operation type names a definition that is no object type: the schema builder's
  /// `RootOperationTypeNotObject`.
  pub const ROOT_OPERATION_TYPE_NOT_OBJECT: Code =
    Code::new("smear::schema::root-operation-type-not-object");

  /// Two root operations have one type: the schema builder's `SharedRootOperationType`.
  pub const SHARED_ROOT_OPERATION_TYPE: Code =
    Code::new("smear::schema::shared-root-operation-type");

  /// The root package extends the schema, and defines none to extend: the schema builder's
  /// `SchemaExtensionWithoutSchema`.
  pub const SCHEMA_EXTENSION_WITHOUT_SCHEMA: Code =
    Code::new("smear::schema::schema-extension-without-schema");

  /// The schema has no query root operation type, written or presumed: the schema builder's
  /// `MissingQueryRootOperationType`.
  pub const MISSING_QUERY_ROOT_OPERATION_TYPE: Code =
    Code::new("smear::schema::missing-query-root-operation-type");

  /// A member's default does not fit the type the member is declared with: the schema builder's
  /// `InvalidDefaultValue`.
  pub const INVALID_DEFAULT_VALUE: Code = Code::new("smear::schema::invalid-default-value");

  /// An application's argument does not fit the type its directive declares for it:
  /// the schema builder's `InvalidDirectiveArgumentValue`.
  pub const INVALID_DIRECTIVE_ARGUMENT_VALUE: Code =
    Code::new("smear::schema::invalid-directive-argument-value");

  /// An application leaves out an argument its directive requires, or passes it `null`:
  /// the schema builder's `MissingRequiredDirectiveArgument`.
  pub const MISSING_REQUIRED_DIRECTIVE_ARGUMENT: Code =
    Code::new("smear::schema::missing-required-directive-argument");

  /// An object literal names a field its input object does not declare: the schema builder's
  /// `UndefinedInputObjectField`.
  pub const UNDEFINED_INPUT_OBJECT_FIELD: Code =
    Code::new("smear::schema::undefined-input-object-field");

  /// An object literal leaves out a field its input object requires, or passes it `null`:
  /// the schema builder's `MissingRequiredInputObjectField`.
  pub const MISSING_REQUIRED_INPUT_OBJECT_FIELD: Code =
    Code::new("smear::schema::missing-required-input-object-field");

  /// A definition's `implements` entry is the type an earlier entry of its is, as written or under
  /// the type arguments of an instantiation the program writes: the schema builder's
  /// `DuplicateImplementsInterface`.
  pub const DUPLICATE_IMPLEMENTS_INTERFACE: Code =
    Code::new("smear::schema::duplicate-implements-interface");

  /// A definition implements an interface whose interfaces it does not all implement, each
  /// compared as a type under the type arguments that reach it: the schema builder's
  /// `MissingTransitiveInterface`.
  pub const MISSING_TRANSITIVE_INTERFACE: Code =
    Code::new("smear::schema::missing-transitive-interface");

  /// A definition declares no field named as a field of an interface it implements:
  /// the schema builder's `MissingInterfaceField`.
  pub const MISSING_INTERFACE_FIELD: Code = Code::new("smear::schema::missing-interface-field");

  /// A field's type is no subtype of the type an interface it implements declares for its field,
  /// under the type arguments of the definition's entry: the schema builder's
  /// `InvalidInterfaceFieldType`.
  pub const INVALID_INTERFACE_FIELD_TYPE: Code =
    Code::new("smear::schema::invalid-interface-field-type");

  /// A field does not take an argument of the interface's field it implements: the schema builder's
  /// `MissingInterfaceFieldArgument`.
  pub const MISSING_INTERFACE_FIELD_ARGUMENT: Code =
    Code::new("smear::schema::missing-interface-field-argument");

  /// A field's argument is not of exactly the type the interface's field gives it, under the type
  /// arguments of the definition's entry: the schema builder's `InvalidInterfaceFieldArgumentType`.
  pub const INVALID_INTERFACE_FIELD_ARGUMENT_TYPE: Code =
    Code::new("smear::schema::invalid-interface-field-argument-type");

  /// A field requires an argument the interface's field it implements does not declare:
  /// the schema builder's `UnexpectedRequiredArgument`.
  pub const UNEXPECTED_REQUIRED_ARGUMENT: Code =
    Code::new("smear::schema::unexpected-required-argument");

  /// A deprecated field implements an interface's field that is not: the schema builder's
  /// `InterfaceFieldNotDeprecated`.
  pub const INTERFACE_FIELD_NOT_DEPRECATED: Code =
    Code::new("smear::schema::interface-field-not-deprecated");

  /// A union's member is the type an earlier member of its is, as written or under the type
  /// arguments of an instantiation the program writes: the schema builder's `DuplicateUnionMember`.
  pub const DUPLICATE_UNION_MEMBER: Code = Code::new("smear::schema::duplicate-union-member");

  /// An input object requires a value of itself through fields that are each non-null and no
  /// list, so no finite value satisfies it: the schema builder's `CircularNonNullInputField`.
  pub const CIRCULAR_NON_NULL_INPUT_FIELD: Code =
    Code::new("smear::schema::circular-non-null-input-field");

  /// An input object requires a value of itself by way of a OneOf input object none of whose
  /// fields can be given a finite value: the schema builder's `CircularOneOfInputField`.
  pub const CIRCULAR_ONE_OF_INPUT_FIELD: Code =
    Code::new("smear::schema::circular-one-of-input-field");

  /// An input field's default needs a copy of itself, through the fields its object literals leave
  /// out: the schema builder's `InputObjectDefaultValueCycle`.
  pub const INPUT_OBJECT_DEFAULT_VALUE_CYCLE: Code =
    Code::new("smear::schema::input-object-default-value-cycle");
}

#[cfg(test)]
mod tests;
