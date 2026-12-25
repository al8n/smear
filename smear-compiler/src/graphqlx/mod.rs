//! The GraphQLx schema analyzer.
//!
//! Packages of GraphQLx source go in. A resolved model of what they declare comes out, with the
//! diagnostics that say what could not be resolved or was refused.
//!
//! # What goes in
//!
//! A [`Package`] is a name, a [`Layout`], a [`Tier`], its [`SourceFile`]s, the names of the
//! packages it depends on, and optionally an [`IntegerProvider`]. A file's text is any
//! [`SourceText`]: `&str`, `&[u8]`, or one of the texts behind the source features. [`Limits`]
//! bounds what an analysis may spend and the shapes it admits, and [`Options`] relaxes or tightens
//! what it accepts.
//!
//! The analysis is Sans-I/O: the caller walks its directories, applies its include rules, reads
//! its files and reads its manifest, and supplies every package up front.
//!
//! # What comes out
//!
//! [`analyze`] answers an [`Analysis`]: the [`Model`], its [`Diagnostics`] and its [`SourceMap`].
//! None of the three has a type parameter or a lifetime, whatever text type went in.
//!
//! [`Analysis::is_ok`] is the verdict: whether no error was reported, counted whether the
//! diagnostic ceiling kept it or not, and no syntax error was counted that a parser did not lend.
//! On every GraphQL document of smear's corpora, each given as the one file of a `Flat` package,
//! it is the verdict the schema builder gives, but for three capacity ceilings of GraphQL's
//! builder, which GraphQLx has only as bounds a consumer tightens: at 64, 64 and 15,
//! [`Limits::max_field_arguments`], [`Limits::max_directive_arguments`] and
//! [`Limits::max_type_wrappers`] refuse each document the builder refuses for a ceiling, as
//! `smear::graphqlx::resource-limit`. A differential test holds that. It counts each of
//! GraphQL's codes on both sides, and beside the three ceilings lists by document each count it
//! lets differ, every one on a document both refuse. That is what this release's rules give,
//! and no promise: GraphQLx is not bound to GraphQL's rules, and a GraphQL document whose one
//! mistake is a type the prelude declares, `string` or `i32`, is ok here and refused there. A root
//! package with no query root is not ok, as in GraphQL: a library has none, and a consumer that
//! analyzes one as the root package waives `smear::schema::missing-query-root-operation-type`, as
//! it waives any code (see "Waiving a rule" below).
//!
//! ```
//! use smear_compiler::graphqlx::{Layout, Limits, Options, Package, SourceFile, Tier, analyze};
//!
//! let root = Package::new("app", Layout::Directory, Tier::Std)
//!   .with_files([SourceFile::new("schema.graphqlx", "type Query { ok: Int }")]);
//! let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
//! assert!(analysis.is_ok());
//!
//! // The texts stay with the caller, and are paired with the analysis again to render.
//! let model = analysis.model();
//! let file = model.package(model.root_package()).sources().into_iter().nth(1);
//! let texts = analysis.sources().bind(&root, &[]);
//! assert_eq!(file.and_then(|id| texts.text(id)), Some("type Query { ok: Int }"));
//! ```
//!
//! [`Analysis::type_ref_holders`] answers the input objects and unions that can hold a `TypeRef`,
//! which `typeref-misuse` keeps out of every value a field's argument takes: what a backend that
//! has no value for a `TypeRef` leaves out.
//!
//! # The phases
//!
//! [`analyze`] runs these in order, which build the model between them, and then smear's rules,
//! which only read it; a phase reports what could not be built as written.
//!
//! | Step | What it writes or judges | Its codes |
//! |---|---|---|
//! | The package set | The packages and their sources, numbered; each supplied package's name, file paths and dependencies, and the supplied sources' size, past which no supplied file is parsed | `smear::graphqlx`: `duplicate-file-path`, `invalid-file-path`, `invalid-package-name`, `reserved-package-name`, `duplicate-package-name`, `missing-dependency`, `resource-limit` |
//! | Parsing | Every supplied file that holds a token, read by the parser layer chosen into the document the model is lowered from; a file of nothing but what the lexer skips declares nothing, and reaches no layer | `smear::syntax`: the parser's own; `smear::graphqlx`: `resource-limit`, for a file a layer answered neither a document nor an error for |
//! | Collection | Each package's module tree, from its directories and its inline `mod`s, and every item each module declares | `smear::graphqlx`: `invalid-directory-name`, `module-defined-twice`, `unknown-item`, `resource-limit` |
//! | Declaration | Every module and every definition, numbered, the built-in library's and the primitives the program writes included; a GraphQL built-in the root package's root module defines again, replaced; each module's names | `smear::schema`: `duplicate-type-name`, `duplicate-directive-definition`, `reserved-type-name`, `reserved-directive-name`, `redefined-built-in-type`; `smear::graphqlx`: `module-type-collision` |
//! | Name resolution | Every module's scope, its `use` items resolved to a fixpoint; and each path, resolved where it stands for the phases after it | `smear::schema`: `undefined-type`, `undefined-directive`, `undefined-extension-target`, `undefined-implements-interface`, `undefined-union-member`, `undefined-root-operation-type`; `smear::graphqlx`: `unknown-package`, `unresolved-path`, `ambiguous-glob`, `url-unsupported`, `file-path-use`, `use-resolution-changed`, `use-declaration-collision`, `use-name-collision`, `shadowed-primitive`, `unknown-item`, `resource-limit` |
//! | Lowering | What each definition holds beyond its identity: its contributions, its type parameters and bounds, a directive's locations, and its members; every type occurrence and application, its path resolved where it is written; every value, as written (including suffixed integer widths); and the schema's contributions and roots | `smear::schema`: `extension-kind-mismatch`, `undefined-extension-target`, `undefined-directive-argument`, `undefined-type`, `duplicate-root-operation-type`; `smear::graphqlx`: `generic-arity`, `invalid-bound`, `duplicate-default`, `unresolved-path`, `unknown-item`, `resource-limit` |
//! | Instantiation | Each definition's built-in meaning, its defaults, and type alias cycles; every occurrence's type (expanding type aliases transparently), each type interned once; each application's complete type arguments; the bounds of every instantiation the program writes; and, last, which generic definitions grow, and what each union is | `smear::graphqlx`: `alias-cycle`, `generic-arity`, `generic-default`, `invalid-bound`, `unsatisfied-bound`, `resource-limit` |
//! | Coercion | Every value, by the type expected where it stands, including output fields' defaults and definitions' own, a value written with its type before it, constants, constant expressions in `const { … }` blocks, prefixed `b"…"` and `i"…"` strings, the member of a union each value of it is of, and filling omitted arguments or fields from their defaults; and a generic definition's values, at each closed instantiation of it a supplied package writes, and at each one such an instantiation derives through the definitions that do not grow; and, once the implementation check has made the last of them, which types have a default | `smear::schema`: `invalid-default-value`, `invalid-directive-argument-value`, `missing-required-directive-argument`, `undefined-input-object-field`, `missing-required-input-object-field`, `input-object-default-value-cycle`; `smear::graphqlx`: `width-overflow`, `nonzero-zero`, `collection-literal`, `invalid-constant-value`, `constant-cycle`, `constant-enum-collision`, `arithmetic-overflow`, `division-by-zero`, `shift-out-of-range`, `invalid-operand`, `missing-default`, `ambiguous-union-value`, `parameter-typed-default`, `resource-limit` |
//! | Binding | Each scalar's host types, from the `@extern`s its own package writes on it | none |
//! | Implementation | What each definition says it is: its `implements` entries, transitively, with the fields and arguments each interface asks for, and a union's members, flattened; and each written instantiation's entries and members, and the arguments it makes required, and each derived one's, as coercion does | `smear::schema`: `duplicate-implements-interface`, `duplicate-union-member`, `missing-transitive-interface`, `missing-interface-field`, `invalid-interface-field-type`, `interface-field-not-deprecated`, `missing-interface-field-argument`, `invalid-interface-field-argument-type`, `unexpected-required-argument`; `smear::graphqlx`: `resource-limit` |
//! | Tiers | The definitions only compile-time metadata reaches, marked; and the tier every definition and every type requires | none |
//!
//! # The model
//!
//! The [`Model`] is dense tables, read through `Copy` views, most of them a pair of the model and
//! an id, that answer borrows of the model. It owns every spelling it answers with, so a consumer
//! that reads the model alone never holds the sources.
//!
//! [`Model::packages`] and [`Model::package`] answer each package, a [`PackageInfo`]: its name,
//! kind, tier, layout, sources, dependencies, integer provider and root module;
//! [`Model::root_package`] is the one the analysis was asked about. [`Model::modules`] and
//! [`Model::module`] answer each module, a [`Module`], from its package's directories and its
//! inline `mod`s: its package, path, parent, children and kind, the definitions it holds, and an
//! inline `mod`'s location, extent and description.
//!
//! [`Model::defs`] and [`Model::def`] answer every definition, a [`Def`], the built-in library's
//! and the primitives the program writes included: its kind, name, module, location, origin and
//! description; its contributions, its own and then its extensions', each a [`Contribution`] with
//! its location, its extent and what it wrote; its type parameters with their defaults, and its
//! bounds; its `implements` entries, union members, aliased type ([`Def::aliased`]), own default
//! ([`Def::default`]), constant declaration ([`Def::constant`]) and applications; a directive
//! definition's locations, whether it is repeatable, and whether its applications state a field's
//! default ([`Def::states_default`]); its members, by kind; what the language
//! makes of it, an intrinsic primitive, or a marker or a collection when its own package says so; a
//! scalar's host types, each `@extern` its own package writes on it whose values fit, an
//! [`Extern`], a built-in having none; its [`tier`](Def::tier), the least of `core`, `alloc` and
//! `std` that holds what its members, its union members and its host types need, a built-in's being
//! its package's and a directive's `core`; whether it is compile-time metadata, which only the
//! types of a directive no operation can apply and applications' type arguments reach,
//! [`is_metadata`](Def::is_metadata); and whether it grows, one of its type parameters reaching
//! itself with a type argument that wraps what it was given, [`grows`](Def::grows), read off the
//! graph [`UnboundedInstantiation`] builds, over the types that values write as well. A definition,
//! a contribution and a member each answer `has_errors()`: whether a phase or a rule reported an
//! error in it, a syntax error aside. GraphQL's introspection meta-types are definitions of
//! [`Origin::Compat`], which a code generator skips.
//!
//! [`Model::member`] answers each field, argument, input field and enum value, a [`Member`]: its
//! kind, name, owner, parent, location, extent and description, its type, its default, a field's
//! arguments, and its applications.
//!
//! [`Model::type_expr`] answers each written type occurrence, a [`TypeExpr`]: what it resolved to,
//! a [`TypeExprKind`] (including [`TypeExprKind::Alias`] for a type alias occurrence, carrying an
//! [`AliasTypeExpr`]), its path and its arguments as written, whether it is written non-null, its
//! location, and its type. [`Model::ty`] answers each type, a [`Ty`], interned once, so `==` on
//! [`TyId`] is type equality: a [`TyKind`], the complete instantiation with defaults filled and
//! substituted and every type alias (including `NonZeroU32` and user-defined aliases) expanded,
//! with its nullness, its tier, whether it is closed, and whether it has a default,
//! [`has_default`](Ty::has_default). [`Model::instantiations`] lists the closed instantiations
//! of a generic definition that the program's occurrences resolve to (including through type
//! aliases), and [`Model::satisfies`] and [`Model::satisfies_ty`] answer what a type satisfies,
//! read off what it declares, and for `core`'s `MapKey` off what it is.
//!
//! [`Model::value`] answers each value, a [`Value`], coerced to the type expected where it stands,
//! each nested value one of its own: a [`ValueKind`], with its location, its type, the path a value
//! written as a path writes, its provenance or operator tree ([`Value::expr`]: [`Expr::Constant`],
//! [`Expr::Unary`] or [`Expr::Binary`]), whether its value lies in its type's range
//! ([`Value::is_in_range`], which may be `false` only on an intermediate operand under
//! [`IntegerArithmetic::FinalValue`]), and whether the author wrote it or a default filled it.
//! Suffixed numbers match their exact type (or `NonZero` of it) without widening and keep their
//! suffix in [`IntValue::text`] and [`FloatValue::text`]; `char` takes a `char` literal
//! (`ValueKind::Char`) or, under [`Options::char_from_string`], a one-character string; inside a
//! `const { … }` block, `b"…"` and `b"""…"""` produce `bytes` (`ValueKind::Bytes`) and `i"…"` and
//! `i"""…"""` produce `id` (`ValueKind::String`), and float constant expressions follow IEEE 754
//! arithmetic for `f32` and `f64`. An input object's fields are found by name, an output field's
//! default may be a literal of an object type, which holds the fields it writes and no copy of the
//! others, an interface's there is a [`VariantValue`], a value written with its type before it,
//! `Url("…")`, answers that type, [`Value::typed`], a set's elements and a map's entries are each
//! coerced against their collection's types, a `TypeRef` value is the definition its path names,
//! and a value of a custom scalar that is no collection but `null` (outside a `const { … }` block),
//! of a type that still names a type parameter (including a `const { … }` block kept as
//! [`LiteralKind::Block`]), or of a type that can take none is kept as written, a
//! [`ValueKind::Literal`], and, under [`Options::extern_collections_as_written`], so is an extern
//! collection's literal that is not its own, but a whole `null` at a type that still names a type
//! parameter and that no instantiation takes, which is refused and [`ValueKind::Unresolved`].
//!
//! [`Model::application`] answers each directive application, an [`Application`]: its directive,
//! its type arguments and its path as written, its location, and its arguments in its directive's
//! order, each written or filled from its definition's default, an [`ApplicationArgument`]. An
//! application of a generic directive whose type arguments complete has a type, its directive's
//! instantiation, [`Application::ty`], and complete type arguments, [`Application::ty_args`]: the
//! written ones, then those its directive's defaults fill.
//!
//! [`Model::schema`] answers the schema, a [`Schema`], the root package's whether or not it writes
//! one: its roots, written or presumed, its applications, its description and its contributions.
//! [`Model::builtins`] answers the built-in definitions a consumer keys on in place of a spelling,
//! [`Builtins`]: `core`'s directives, `TypeRef`, `MapKey`, `NonZero`, `string`, `bytes`, `id`, and
//! each primitive the program writes.
//!
//! [`Model::canonical_name`] names a definition by the path that reaches it from any package that
//! may reach its own, `^::package::module::path::Name`, and `@^::package::module::path::name` for a
//! directive: spelled from names alone, no id among them, it is its identity across analyses.
//! [`Model::lookup`] finds a definition by that name in a [`Namespace`], and [`Model::name`] spells
//! a [`Sym`].
//!
//! # When the analysis is ok
//!
//! On an analysis that [`is_ok`](Analysis::is_ok), the model holds these, and a census checks over
//! smear's corpora what a walk of the model shows of them, the bounds and the rules aside:
//!
//! - no [`TypeExprKind::Unresolved`], [`ValueKind::Unresolved`] or [`Resolution::Unresolved`]
//!   appears, and no occurrence or value has the unresolved type, [`TyKind::Unresolved`];
//! - the members of a definition have distinct names in each of its lists, and so do a field's
//!   arguments;
//! - every named occurrence writes a count of type arguments its definition takes, but for an
//!   alias such as `NonZeroU32`, which writes none; its type, with an alias expanded and the
//!   defaults filled, has one argument for each type parameter of its definition; and every bound
//!   holds at every instantiation the program writes;
//! - every application's arguments are its directive's, in its order, each at most once, every
//!   required one present, each value coerced to its argument's type under the application's type
//!   arguments, or kept as written while that type still names a type parameter, unless it is made
//!   of empty lists, sets and maps alone;
//! - every definition's [`tier`](Def::tier) is at most its package's, GraphQL's meta-types and,
//!   but under [`Options::judged_metadata`], the definitions only compile-time metadata reaches,
//!   [`is_metadata`](Def::is_metadata), aside;
//! - every rule of the table under "Rules" holds, the type-system rules GraphQLx shares with
//!   GraphQL in this release among them.
//!
//! An instantiation that only a default's filling or a substitution derives, which no occurrence
//! writes, is judged for its entries and members, for the arguments it makes required and for its
//! definition's values under it, where its definition does not grow: each such instantiation a
//! written one derives, through what a copy of it needs, is judged once, and what fails is reported
//! at each occurrence of the written one, labelled at the type that derives it, unless a report
//! owns that value already: a written object literal's report of its copy of a default, or an
//! application's of its copy of one, owns each value that copy counts that does not fit. Its bounds
//! are not judged, each default's being judged where it is written, and holding at the
//! instantiation by what the implementation check holds. What stays unjudged is a derived
//! instantiation of a definition that [grows](Def::grows), and what only such an instantiation
//! derives: `Nest<[i32]>` of `type Nest<T> { v: Box<T>, deeper: Nest<[T]> }`, where the `Box<i32>`
//! that a written `Nest<i32>` derives is judged. The rules on the kinds a type parameter takes, on
//! `TypeRef`, on a OneOf's fields and on deprecated members judge what a fill derives, at the
//! occurrence that leaves the slot out, but for a default such a rule refuses as written, which it
//! reports where it is written and at no use; and a code generator that monomorphises judges what
//! it derives beyond what is judged here.
//!
//! # When it is not ok
//!
//! The model still holds every definition collection kept, a refused one included. Collection
//! keeps nothing of a file whose path the package set refused, an invalid path or one that two
//! files share, nor of a file under a directory that is not a Name or that passes
//! [`max_module_depth`](Limits::max_module_depth) or [`max_modules`](Limits::max_modules), nor of
//! a `mod` whose module passes the same two limits, nor of what comes after the first definition
//! that passes [`max_definitions`](Limits::max_definitions); and it keeps no item, nor what a part
//! of one names, of a kind it does not know. A file that was not parsed holds nothing either,
//! whether the parser refused it or the supplied sources passed
//! [`max_source_bytes`](Limits::max_source_bytes). A phase reports an error whenever any of this
//! happens, so such an analysis is not ok.
//!
//! Within what collection kept, what a refusal touches may be absent, unresolved, or kept with the
//! structure it was written with though refused, as a OneOf literal that gives two fields is. A
//! value's or an application's shape is no proof that it was accepted: [`Analysis::is_ok`] says
//! whether anything was refused, and the diagnostics say what, on a list that is not
//! [`truncated`](Diagnostics::truncated).
//!
//! Four shapes stand for what could not be built: [`TypeExprKind::Unresolved`],
//! [`ValueKind::Unresolved`], [`Resolution::Unresolved`], and the unresolved type,
//! [`TyKind::Unresolved`], which a resolved occurrence also has when it holds one that has it, or
//! when its type could not be built, and a value has when the type expected where it stands is
//! unresolved. Each lies within the extent of an error a phase reported, which says why: within
//! the contribution that holds it, but for a copy of a default, whose error is where the default is
//! written, or at the application, the literal or the instantiation's occurrence whose type
//! arguments it does not fit, and for a value of an unresolved type, whose error is where that type
//! is written; either may stand in another definition. So a consumer that waives only codes that
//! rules report meets none of them once no other error remains.
//!
//! An error that a phase or one of smear's rules reports marks the contributions, members and
//! definitions that hold where it points, whether the ceiling keeps the diagnostic or not, and
//! their `has_errors()` says so. A syntax error marks nothing: a definition the lossless parser
//! keeps despite one is the image of its repaired text, and what is found inside it is reported. A
//! consumer's walk marks nothing.
//!
//! # Codes
//!
//! A [`Diagnostic`] answers tokora's diagnostic contract, and [`Diagnostic::builder`] is public: a
//! consumer reports its own findings with its own codes, at the analysis's sources or at source
//! ids of its own, and they render exactly as smear's do. [`Diagnostics`] keeps them in one total
//! order, an analysis's and a walk's under a ceiling that keeps the least of them. A message of
//! smear's quotes a name or a path from the input only by a bounded excerpt of it.
//!
//! Every diagnostic smear reports has a code, `smear::<family>::<rule>`, and the code is its key: a
//! consumer filters and waives by code, and a message, a label or a help may be reworded in any
//! release. The analysis reports three families: its own, `smear::graphqlx`, which
//! [`DiagnosticKind`] lists in [`DiagnosticKind::ALL`]; GraphQL's own, `smear::schema`, for each
//! rule that is GraphQL's rule too, under the schema builder's code so that a consumer sees one
//! vocabulary across the two dialects, each a constant of [`schema`] and all of them in
//! [`schema::ALL`]; and the parser's, `smear::syntax`, for a file that does not parse. A code is a
//! phase's or a rule's, never both. Every code is an error but
//! `smear::graphqlx::shadowed-primitive`, a warning, and
//! [`DiagnosticKind::UnboundedInstantiation`] is the one `analyze` never reports.
//!
//! A consumer of this crate alone names `tokora`'s `Code`, `Location` and `Severity` itself, so the
//! major version of `tokora` this crate asks for is part of its contract; a consumer of `smear`
//! names them through `smear::diagnostic`.
//!
//! # Waiving a rule
//!
//! There is no waiver API: a consumer waives a rule by filtering its code out of
//! [`Analysis::diagnostics`]. Its own verdict is then that no error remains but of the codes it
//! waives, and [`Analysis::is_ok`] stays smear's.
//!
//! The list keeps the [`max_diagnostics`](Limits::max_diagnostics) least diagnostics in its order,
//! and [`Diagnostics::error_count`] counts every error, kept or dropped. So a waiver is sound only
//! on a list that is not [`truncated`](Diagnostics::truncated): once the ceiling cut it, an error
//! of a code the consumer does not waive may be among those dropped, and the consumer raises the
//! ceiling and analyzes again. The analysis keeps no count by code.
//!
//! ```
//! use smear_compiler::graphqlx::{
//!   Diagnostic, Layout, Limits, Options, Package, SourceFile, Tier, analyze, schema,
//! };
//! use tokora::diagnostic::Diagnose;
//!
//! // A library has no query root, so analyzed as the root package it is not ok.
//! let library = Package::new("geo", Layout::Flat, Tier::Std)
//!   .with_files([SourceFile::new("geo.graphqlx", "type Point { x: Float! y: Float! }")]);
//! let analysis = analyze(&library, &[], &Limits::new(), &Options::new());
//! assert!(!analysis.is_ok());
//!
//! // Waived by its code, on a list the ceiling did not cut, nothing else remains.
//! let diagnostics = analysis.diagnostics();
//! assert!(!diagnostics.truncated());
//! let rest = diagnostics
//!   .iter()
//!   .filter(|diagnostic: &&Diagnostic| {
//!     diagnostic.code() != schema::MISSING_QUERY_ROOT_OPERATION_TYPE
//!   })
//!   .count();
//! assert_eq!(rest, 0);
//! ```
//!
//! # Limits
//!
//! [`Limits`] bounds what the analysis builds and spends once it has numbered what it was given: a
//! bound passed stops that work, is reported as `smear::graphqlx::resource-limit`, and the
//! analysis goes on, but for the diagnostic ceiling and the near-miss budget, which limit what the
//! analysis says and not what it accepts, and the three bounds on a field's and a directive's
//! arguments and a written type's wrappers, which refuse a shape and stop no work. From
//! instantiation on, a written occurrence reports one for each kind of bound, whichever phase or
//! path passes it there first: each phase's step budget is a kind of its own,
//! [`max_values`](Limits::max_values) another, and a bound on the types the phases build one kind
//! across them.
//!
//! Before any bound applies, the diagnostic ceiling aside, the analysis reads what the caller
//! supplied, to number and order it. It sorts each package's files by path, and orders two files
//! that share a path, which the package set refuses, by their texts, so that no id depends on the
//! order the caller passed them in. It sorts the dependencies by name, and orders two that share a
//! name, which the package set refuses too, by everything they hold, their files' texts included.
//! It sorts each package's declared dependencies, copies every package's name and every file's
//! path, checks each name and each path, and resolves each declared dependency; only then does it
//! sum the texts' lengths against [`max_source_bytes`](Limits::max_source_bytes). That work grows
//! with everything the caller supplies, texts included, and only the caller can bound it.
//! [`SourceMap::bind`] numbers and orders the packages it is given the same way.
//!
//! Each bound is a `u32` count, and `0` admits none of what it counts, but that every package has
//! its root module and the built-in library is always declared whole, its types built whatever the
//! generic depth, instantiation and substitution bounds, its fields' and directives' arguments and
//! its types' wrappers counted by none of the three shape bounds, and its bounds, its own values
//! and its implementations costing nothing to judge, to read or complete, or to check.
//!
//! | Bound | Default | What it counts | At `0` |
//! |---|---|---|---|
//! | [`max_definitions`](Limits::max_definitions) | 2^20 | The definitions the model holds, over every package, the built-in library's included | No supplied definition beyond one that replaces a GraphQL built-in |
//! | [`max_modules`](Limits::max_modules) | 2^16 | The modules the model holds, over every package | No module but the built-in packages' and the root modules |
//! | [`max_module_depth`](Limits::max_module_depth) | 64 | How deep a module sits below its package's root module | No directory module and no `mod` |
//! | [`max_path_segments`](Limits::max_path_segments) | 64 | The segments of one path a scope resolves, an enum value's but its last | No path a scope resolves, the built-in library's included; a bare enum value is still read |
//! | [`max_use_depth`](Limits::max_use_depth) | 32 | How deeply one `use` tree nests its braces | No braced group in a `use` item |
//! | [`max_glob_iterations`](Limits::max_glob_iterations) | 2^10 | The rounds the glob fixpoint of one module's `use` items runs | No round |
//! | [`max_globs`](Limits::max_globs) | 64 | The modules the glob `use` items of one module name | No glob |
//! | [`max_field_arguments`](Limits::max_field_arguments) | 2^10 | The arguments one field declares | No field a supplied package writes declares an argument |
//! | [`max_directive_arguments`](Limits::max_directive_arguments) | 2^10 | The arguments one directive definition declares | No directive a supplied package writes declares an argument |
//! | [`max_type_wrappers`](Limits::max_type_wrappers) | 64 | The list and non-null wrappers one written type has around what it names | No type a supplied package writes is a list or non-null |
//! | [`max_generic_depth`](Limits::max_generic_depth) | 64 | How deeply one type nests once substitution has filled it | No list, and no type with an argument, that a supplied package writes |
//! | [`max_instantiations`](Limits::max_instantiations) | 2^16 | The distinct instantiations of generic definitions the analysis interns | No instantiation a supplied package needs |
//! | [`max_substitutions`](Limits::max_substitutions) | 2^20 | The steps of filling the type arguments a use leaves out, the first time each definition's set of written arguments is filled: one for each argument left out, and one for each node of a default the filling walks | No type argument a supplied package leaves out is filled |
//! | [`max_bound_steps`](Limits::max_bound_steps) | 2^20 | The steps of judging bounds: one for each bound taken under an instantiation's arguments, each node a rebuild of a bound's interface type looks at, each `implements` entry or type parameter's bound looked at, and each pair of types or argument compared | No bound is taken: each written instantiation of a definition with a bound is reported, a `HashMap` among them, and so is each application of a directive with one whose type arguments are complete |
//! | [`max_value_steps`](Limits::max_value_steps) | 2^20 | The steps of completing values beyond what is written: counting and copying a default for what an application or an object literal leaves out, making the lists a lone written value stands for, flattening a union a value is of, trying its members, one step for each and for each child of the value read against one, and making a value for each member it is of, finding an argument or field left out that is or may be required, rebuilding an argument's or field's type under type arguments, checking a generic definition's values, and the arguments its applications leave out, at each closed instantiation of it, written or derived, reading what each written instantiation derives, and converting a decimal integer of more than 38 significant digits to an integer | Nothing a supplied package leaves out is filled from a default or found missing, a bare `@deprecated`'s reason among them; no list is made for a lone value it writes; no type is rebuilt, and no generic definition checked at an instantiation, for its values; nothing a written instantiation derives is read, for coercion or for the implementation check; and no decimal integer of more than 38 significant digits is converted to an integer, though one is still read where a float is expected |
//! | [`max_values`](Limits::max_values) | 2^20 | The values read and made: each literal a value writes, the value's own included, each operand of a constant expression, each list a value stands for, each value of a union over what it holds, and each value of a copy of a default or constant. The model holds at most this many plus the built-in library's own, plus one unresolved value for each written default or argument refused past it | No value a supplied package writes is read, each one unresolved, and nothing a supplied package leaves out is filled from a default |
//! | [`max_expression_steps`](Limits::max_expression_steps) | 2^20 | The steps of evaluating constant expressions, charged by operand and result limb count before computing and before keeping each result, so both work and stored computed magnitude memory stay bounded by it | No operator evaluates |
//! | [`max_implementation_steps`](Limits::max_implementation_steps) | 2^20 | The steps of checking implementations, and of comparing entries and members under an instantiation's arguments: one for each `implements` entry, field, argument, bound or union member looked at, each node a rebuild under type arguments looks at, and each pair of types compared | Each check that would take a step stops and is reported, a definition's at the entry it was checking |
//! | [`max_source_bytes`](Limits::max_source_bytes) | 2^26, 64 MiB | The bytes of the supplied files' texts, together; not their paths | No byte of a supplied text is parsed |
//! | [`max_diagnostics`](Limits::max_diagnostics) | 16 384 | The diagnostics one analysis keeps, the least of them | None is kept, and every error is still counted |
//! | [`max_near_miss_comparisons`](Limits::max_near_miss_comparisons) | 2^20 | The names looked at, and the globbed modules read, looking for a "did you mean" suggestion | No suggestion |
//!
//! The parser's own ceilings are not among these: they belong to the parser value, as [`Limits`]
//! says.
//!
//! # Options
//!
//! [`Options`] holds the switches that relax, tighten, or choose what the language accepts, so
//! [`Options::new`] is the language as this documentation describes it. A switch changes which
//! programs are accepted, and never what a program accepted both ways means: one that relaxes
//! accepts more, to the same model; one that tightens refuses more; and
//! [`integer_arithmetic`](Options::integer_arithmetic) chooses between three overflow rules that
//! always produce the same value wherever any two of them accept an expression. The switches are
//! the analysis's, not a package's: one setting holds for every package analyzed together, and
//! [`Analysis::options`] answers what an analysis ran under.
//!
//! | Switch | Kind | What it does |
//! |---|---|---|
//! | [`char_from_string`](Options::char_from_string) | relaxes | When on, a one-character string literal coerces where `char` itself is expected |
//! | [`extern_collections_as_written`](Options::extern_collections_as_written) | relaxes | When on, an extern collection, a set or a map its own package binds with `@extern`, keeps a literal that is neither `set!{…}`, `map!{…}` nor `null` as written, as an extern scalar keeps its value |
//! | [`rounded_float_constants`](Options::rounded_float_constants) | relaxes | When on, a float constant whose value does not fit a narrower float type exactly rounds to that type instead of being refused; integer constants still require exact conversion |
//! | [`integer_operands_in_floats`](Options::integer_operands_in_floats) | relaxes | When on, an unsuffixed integer literal or integer constant may stand as an operand in a float constant expression when its value converts to the float type exactly |
//! | [`integer_arithmetic`](Options::integer_arithmetic) | chooses | Selects [`IntegerArithmetic::FinalValue`] (default: exact intermediates, final value and left shifts must fit), [`IntegerArithmetic::EveryStep`] (every step and left shift must fit), or [`IntegerArithmetic::Rust`] (every step must fit, left shift discards shifted-out bits like Rust's `checked_shl`) |
//! | [`judged_metadata`](Options::judged_metadata) | tightens | When on, the tier rule judges compile-time metadata too: the types a directive definition writes, every application's type arguments, left-out ones included, and the definitions [`is_metadata`](Def::is_metadata) marks; `@heap` on a directive's argument is judged, and no value is |
//!
//! Under the default [`IntegerArithmetic::FinalValue`], a left shift's own result must fit the
//! target type so that changing `integer_arithmetic` never changes the value of an accepted
//! expression. Two common bit-mask idioms are therefore refused at `<<` and written as shown:
//!
//! | Refused under `FinalValue` | Written |
//! |---|---|
//! | `(1 << 31) - 1` at `i32`, `(1 << 63) - 1` at `i64`, `(1 << 7) - 1` at `i8` | `!(-1 << 31)`, or the literal `0x7FFF_FFFF` |
//! | `!0 << 4` at `u32` | `!0xF` |
//!
//! # Rules
//!
//! A rule is a [`Visitor`]: it implements the hooks it needs, and [`visit`] walks the model for
//! it, reaching every entity the chosen [`Packages`] wrote in id order and handing each hook a
//! [`Cx`] that says where the walk is, an occurrence's [`Site`] included, and takes what the rule
//! reports. Rules compose at compile time: a tuple of up to twelve visitors is a visitor, and so
//! are an `Option` of one, a borrowed or boxed one, and `()`. A consumer's walk answers its own
//! [`Diagnostics`] under the analysis's ceiling, which [`Diagnostics::merge`] joins with the
//! analysis's, and holds memory bounded by that ceiling however much its visitor reports.
//!
//! [`analyze`] runs smear's own rules through the same walk over the supplied packages, once its
//! phases have written the model. Each refuses what this table says, under its codes, and says
//! nothing about a contribution in which a phase reported an error, a syntax error aside.
//!
//! | Its codes | What it refuses |
//! |---|---|
//! | `smear::schema`: `duplicate-schema-definition` | Each schema definition the root package writes after its first: a program defines its schema at most once |
//! | `smear::graphqlx`: `schema-outside-root` | A schema definition or extension a dependency writes: the schema is the root package's |
//! | `smear::graphqlx`: `orphan-extension`; `smear::schema`: `introspection-type-extension` | An extension of a definition another supplied package defines, or of a definition of `core`, `alloc` or `std` unless the root package writes it and adds directives alone, none of them `core`'s `@marker`, `@set`, `@map` or `@extern` on a built-in it did not write; one that adds more to one of GraphQL's introspection types keeps GraphQL's code |
//! | `smear::graphqlx`: `generic-enum` | An enum that declares a type parameter |
//! | `smear::graphqlx`: `marker-misuse` | A marker that declares a field, or is named anywhere but as the outermost type of an `implements` entry or of a bound; and an `implements` entry of a scalar, an enum, an input object or a union that names what is no marker |
//! | `smear::graphqlx`: `collection-arity` | A scalar its own package makes a set with other than one type parameter, or a map with other than two, or both |
//! | `smear::graphqlx`: `typeref-misuse` | `TypeRef` anywhere but as the type of a directive definition's argument or of an input field, under lists alone; a field's argument whose value can hold an input field of type `TypeRef`; and an instantiation that gives such a type to a type parameter an operation's argument reaches |
//! | `smear::graphqlx`: `nonzero-argument` | `NonZero` of what is no integer primitive at least one bit wide, written without `!` |
//! | `smear::graphqlx`: `duplicate-type-parameter` | A type parameter with the name of an earlier one of its definition, or of its extension's own list |
//! | `smear::schema`: `reserved-field-name`, `reserved-argument-name`, `reserved-enum-value-name`, `reserved-input-field-name`, `reserved-directive-argument-name` | A member whose name begins with `__` |
//! | `smear::schema`: `duplicate-field-name`, `duplicate-argument-name`, `duplicate-enum-value`, `duplicate-input-field-name`, `duplicate-directive-argument-name` | A member with the name of an earlier one of its list, a definition's own members and its extensions' being one list and each field's arguments another |
//! | `smear::schema`: `empty-fields-definition`, `empty-union-members`, `empty-enum-values`, `empty-input-fields` | An object, an interface that is no marker, a union, an enum or an input object with no member, its extensions' counted |
//! | `smear::schema`: `field-type-not-output-type`, `argument-type-not-input-type`, `input-field-type-not-input-type`, `directive-argument-type-not-input-type`; `smear::graphqlx`: `constant-type-not-input-type` | A member or constant typed by a definition of a kind its position does not take, a collection's arguments and a union's members there included; and an instantiation, or an application, that gives a type parameter such a type where the parameter stands |
//! | `smear::schema`: `implements-non-interface` | An `implements` entry of an object or an interface that names what is no interface |
//! | `smear::schema`: `self-implementing-interface` | An interface on a cycle of `implements` entries |
//! | `smear::graphqlx`: `union-member-non-null` | A non-null member of a union, and an instantiation that makes one non-null |
//! | `smear::graphqlx`: `union-cycle` | A union that contains itself, directly, through other unions or through a type parameter that is a member of one |
//! | `smear::graphqlx`: `mixed-union` | A union with a member that no input position takes and one that no output position takes, those that name a type parameter aside |
//! | `smear::schema`: `deprecated-required-argument`, `deprecated-required-input-field` | A required argument or input field that applies `@deprecated`, and an instantiation that makes such a member required |
//! | `smear::schema`: `one-of-field-not-nullable` | A field of a OneOf input object written non-null, and an instantiation that makes one non-null |
//! | `smear::schema`: `one-of-field-has-default` | A field of a OneOf input object with a default |
//! | `smear::schema`: `one-of-on-input-object-extension` | `@oneOf` in an extension of an input object |
//! | `smear::schema`: `unsupported-directive-location` | An application at a location its directive's definition does not list |
//! | `smear::schema`: `duplicate-directive-use` | A directive that is not repeatable, applied twice to one location, a definition and its extensions being one |
//! | `smear::schema`: `duplicate-directive-argument-use` | An argument an application writes twice |
//! | `smear::schema`: `self-referential-directive` | A directive that refers to itself, through the directives applied where it reaches and the types it names |
//! | `smear::schema`: `specified-by-on-built-in-scalar` | `@specifiedBy` on a scalar of the built-in library |
//! | `smear::schema`: `root-operation-type-not-object` | A root operation type that is no object type |
//! | `smear::schema`: `shared-root-operation-type` | Two roots of one type |
//! | `smear::schema`: `schema-extension-without-schema` | A schema extension the root package writes when it writes no schema definition and no query root is presumed |
//! | `smear::schema`: `missing-query-root-operation-type` | A schema with no query root, neither written nor presumed, while every file of the root package was read whole |
//! | `smear::graphqlx`: `extern-misuse` | An `@extern` whose `lang` an earlier one of its scalar has, and one the root package writes on a GraphQL built-in it replaces |
//! | `smear::graphqlx`: `repr-misuse` | An `@repr` on the schema with no `for`, one elsewhere that writes `for`, and one that chooses twice for a language at a position, or for a type and a language on the schema |
//! | `smear::graphqlx`: `tier` | Below `std`, a use above the tier its package declares: a list in a `core` package, another package's definition that needs more, `@heap` in a `core` package, an extern's `tier` above its package's. What a directive definition writes, an application's type arguments, and what a definition holds that only those of a directive no operation can apply and application type arguments reach, [`is_metadata`](Def::is_metadata), are compile-time metadata and count nowhere, but under [`Options::judged_metadata`]; a definition a type outside metadata names too is judged where it is written, and while a directive an operation can apply holds one of its own type parameters in an argument's type, every such definition is judged, since an operation can fill that parameter with any of them |
//! | `smear::schema`: `circular-non-null-input-field`, `circular-one-of-input-field` | An input object that requires a value of itself, through fields each non-null and no list, by way of a union each of whose members leads back, or by way of a OneOf none of whose fields can be given a finite value, a generic input object requiring what its type arguments must hold; never one a finite value satisfies, and in a program with type parameters it may miss one |
//! | `smear::graphqlx`: `alias-misuse` | An extension whose target is a type alias |
//!
//! # A rule a backend composes
//!
//! [`UnboundedInstantiation`] refuses a generic definition that reaches itself with a type argument
//! that grows, which a backend that makes one copy per instantiation could never finish.
//! [`analyze`] never runs it, so [`Analysis::is_ok`] means what it meant. A backend composes it
//! into its own [`visit`], and its verdict is the conjunction of the two. The analysis builds the
//! rule's graph once itself, after instantiation, over the types that values write as well, and
//! [`Def::grows`] answers which definitions it finds to grow.
//!
//! # Sources and rendering
//!
//! Every package has a package source, numbered before its files, and every file is a source. A
//! [`SourceId`] numbers them densely, and the [`SourceMap`] records each one's package, path and
//! length, and whether the analysis read it whole ([`Source::is_complete`]), never its text: the
//! texts stay with the caller, and [`SourceMap::bind`] pairs the map with them again for a
//! renderer, finding each file by its package and its path. The built-in
//! packages `core`, `alloc` and `std` have [`PackageId`]s and sources like any other, and smear
//! supplies their texts itself. A renderer is handed each source's path and, when it can be read,
//! its text through [`SourceMap::bind`]'s [`Bound`], in id order, the consumer's own sources after
//! them.
//!
//! ```
//! use smear_compiler::graphqlx::{
//!   Layout, Limits, Options, Package, SourceFile, SourceId, Tier, analyze,
//! };
//! use tokora::diagnostic::Diagnose;
//!
//! let text = "type Query { a: Missing }";
//! let root = Package::new("app", Layout::Flat, Tier::Std)
//!   .with_files([SourceFile::new("schema.graphqlx", text)]);
//! let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
//!
//! // A renderer is handed each diagnostic's source by its path and its text.
//! let texts = analysis.sources().bind(&root, &[]);
//! let mut shown = 0;
//! for diagnostic in analysis.diagnostics() {
//!   let source = SourceId::new(diagnostic.primary().source());
//!   assert_eq!(texts.path(source), Some("schema.graphqlx"));
//!   assert_eq!(texts.text(source), Some(text));
//!   shown += 1;
//! }
//! assert_eq!(shown, 1);
//! ```
//!
//! # Layers and trees
//!
//! [`analyze_with`] runs the analysis [`analyze`] runs with the parser the caller chose, a GraphQLx
//! parser layer, and answers beside it the [`Trees`] that layer kept, one for each file it read.
//! Each contribution, member and inline module answers its extent, where it is written in its file
//! ([`Contribution::extent`], [`Member::extent`], [`Module::extent`]), but for a primitive `core`
//! makes that no definition of the root package's replaces, which has no text of its own; and
//! [`Trees::node`] answers the node of a kept tree that an extent was written as.
//!
//! # Determinism
//!
//! [`analyze`] is a function of its inputs alone: it reads no file, no clock and no global state,
//! and what it answers is `Send + Sync`. Every id is a dense `u32` in a fixed order: packages
//! `core`, `alloc` and `std`, then the root, then the dependencies by name; sources by package,
//! each package's package source first, then its files by path; modules by package and path;
//! definitions by package, module path, source and position; members by their owner, its direct
//! members first and then each field's arguments; type occurrences, applications and values in the
//! order the walk of [`visit`] reaches them under [`Packages::All`]; and types as they are
//! interned, a type's arguments before it. A [`Sym`] orders nothing. Permuting the dependencies,
//! or a package's files, changes no id and no diagnostic. Ids are stable within one analysis, and
//! not across versions of smear; across analyses a definition is known by its canonical name, which
//! no id enters.
//!
//! # Lowering to GraphQL
//!
//! This crate analyzes GraphQLx into a [`Model`], and [`Lowering`] writes it as the schema that
//! standard GraphQL has of it: the types that its roots reach, a type for each instantiation of a
//! generic definition among them. [`Lowered::sdl`] is the text, in the form that `printSchema` of
//! graphql-js gives one, [`Lowered::location`] where in GraphQLx each word of it comes from, and
//! `Lowered::schema`, with the `graphql` feature, the [`Schema`](crate::schema::Schema) that
//! GraphQL's own builder makes of it, what it refuses said at the GraphQLx source.
//! [`Lowered::types`] answers the types in the order of the text, and [`LoweredType::stands_for`]
//! what each is in GraphQLx.
//!
//! ```
//! use smear_compiler::graphqlx::{
//!   Layout, Limits, Lowering, Options, Package, SourceFile, Tier, analyze,
//! };
//!
//! let text = "type Page<T> { items: [T!]! }
//!             type Product { id: ID! price: u64 }
//!             union Found = Product | i32
//!             type Query { find: [Found!] page: Page<Product> }";
//! let root = Package::new("app", Layout::Flat, Tier::Std)
//!   .with_files([SourceFile::new("schema.graphqlx", text)]);
//! let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
//! let lowered = Lowering::new().lower(&analysis).expect("GraphQL can say all of it");
//! let names: Vec<&str> = lowered.types().map(|ty| ty.name()).collect();
//! assert_eq!(names, ["PageProduct", "Product", "Found", "FoundInt", "Query", "U64"]);
//! assert!(lowered.sdl().contains("union Found = Product | FoundInt\n"));
//!
//! // Where the text comes from: `price` is written in `Product`.
//! let price = lowered.sdl().find("price").expect("it is written");
//! let at = lowered.location(price).and_then(|at| at.span()).expect("it has a place");
//! assert_eq!(&text[at.start()..at.end()], "price");
//! ```
//!
//! The table says what standard GraphQL has for each thing the language adds to it, and what the
//! model keeps for that. Defaults of arguments and input fields, input unions, and input maps are
//! lowered alongside the rest; where a default's written type names a type parameter,
//! [`Lowering::lower`] refuses spellings GraphQL cannot read, names that are not a value of the
//! target enum, and values of a union or map.
//!
//! | GraphQLx addition | In standard GraphQL | What [`Model`] keeps for it |
//! |---|---|---|
//! | A constant | Its definition is not emitted; each use is its literal | The use's copied value rows, and [`Expr::Constant`] for a backend that emits the name |
//! | A `const { … }` expression | Its evaluated value's literal | The value, and [`Value::expr`] |
//! | A suffixed number | The same number with no suffix | The value |
//! | `i"…"` | The string | The value |
//! | `char` | The type `String`; a string of one character | [`ValueKind::Char`] |
//! | A type written before a value | Nothing: the value alone | [`Value::typed`] |
//! | A type alias | Its expansion, wherever it is named | [`TypeExpr::ty`] |
//! | An output field's default, or a definition's default | Nothing: standard GraphQL has neither | [`Member::default`], [`Def::default`] |
//! | An input union | A `@oneOf` input object with one field for each flattened member; a value is `{ field: value }`, which is also the wire form | [`Def::union_members`], and each value's [`ValueKind::Variant`] |
//! | An output union of object types | A GraphQL `union` | [`Def::union_members`] |
//! | An output union with a scalar, enum, or list member | A wrapper object for each such member, e.g. `type UInt { value: Int! }` | [`Def::union_members`], and [`Stands::Wrapper`] |
//! | An interface member of a union | The object types of the schema that implement it | [`LoweredType::union_members`] |
//! | A union that an input holds | The input type is the union's name followed by `Input`, whether or not a result holds the union too; it is the name alone for a union that only an input can hold | [`Stands::Input`] |
//! | An instantiation of a generic definition | A type of its own, `PageUser` for `Page<User>`; `Page<User>` and `Page<User!>` are one when the definition reads its parameter as `T!` alone | [`ClosedType`] |
//! | A map | A list of its entries, an object or an input object: `StringIntEntry` | [`Stands::Entry`] |
//! | A set, and `NonZero` | A list, and what it holds | [`Def::collection`] |
//! | An integer wider than `i32` | A scalar of its name with a capital: `U64` | [`Stands::Scalar`] |
//!
//! ## Default lowered member names
//!
//! - A `@oneOf` field name for an input union member is its member's name in `lowerCamelCase`
//!   (`int`, `byName`), which [`union_member_key`] answers, and an output wrapper object name is the union's name followed by the
//!   member's name (`UInt`).
//! - The five scalars that GraphQL names are read by their type ([`graphql_scalar`]): a member
//!   written `i32` or `Int` is named `int`. A type alias or an `as` name is the user's, and stays.
//! - A compound member is named from its parts: an instantiation by its definition's name followed
//!   by its arguments' names (`pageUser`), a list by its element's name followed by `List`
//!   (`pointList`), and a member written through a type alias by the alias's name.
//! - A member that is a type parameter is named as its argument is: `Either<Page<User>, i32>` has
//!   the members `pageUser` and `int`.
//! - Two types of one name are [`Lowering`]'s error, GraphQL's own scalars counted, and so is a
//!   name that it makes of more than 255 octets. Explicit member-naming syntax is left to a
//!   lowerer's own design.
//! - Standard GraphQL has no built-in spelling for `bytes`: its name is `Bytes`, and `b"…"` follows
//!   whatever representation the lowerer chooses for it.
//!
//! # What is not here
//!
//! The model does not hold: `use` bindings and an index of every path and what it resolved to,
//! which a language server needs; derived types such as filters and orderings; wire ids or
//! stable numbers; GraphQLx's own introspection; a type that keeps the source texts beside the
//! analysis; a canonical coordinate for a member, since canonical names are definitions'; and the
//! closure of instantiations under substitution: [`Model::instantiations`] lists the ones the
//! program writes, the analysis judges what they derive through the definitions that do not grow
//! and keeps none of it, a code generator that monomorphises computes the rest, and
//! [`UnboundedInstantiation`], walked over every supplied package, refuses every growth that could
//! make that closure infinite. A contribution the orphan rule refuses grows nothing, so a growth
//! only it writes is not refused there; the orphan rule reports the extension.
//!
//! # Stability
//!
//! This crate makes no semver promise yet: smear has no downstream user, so a release may change
//! any path, signature or answer of it, and which programs it accepts, and the CHANGELOG says each
//! change. What a reader can lean on in the release it reads: on an analysis that is ok the model
//! holds the invariants above, which a census checks, in part, over smear's corpora; and a
//! diagnostic's code is its key, which no rewording of its message changes.

mod analysis;
mod bind;
mod builtin;
mod check;
mod code;
mod coerce;
mod collect;
mod declare;
mod diagnostic;
mod id;
mod implement;
mod instantiate;
mod limits;
mod lower;
mod lowered;
mod model;
mod options;
mod package;
mod parse;
mod positions;
mod raw;
mod reach;
mod resolve;
mod rules;
mod set;
mod source;
mod text;
mod tiers;
mod tree;
mod types;
mod visitor;
mod widths;

// The model's builder, and analyses of the models it builds, for `smear`'s integration tests.
// Hidden, and compiled only with the feature: the builder is crate-private API.
#[cfg(feature = "test-support")]
#[doc(hidden)]
pub mod test_support;

pub use analysis::{Analysis, Trees, TreesIntoIter, TreesIter, analyze, analyze_with};
pub use code::{DiagnosticKind, schema};
pub use diagnostic::{Diagnostic, DiagnosticBuilder, Diagnostics};
pub use id::{
  ApplicationId, DefId, IdIter, IdRange, MemberId, ModuleId, PackageId, SourceId, Sym, TyId,
  TypeExprId, ValueId,
};
pub use limits::Limits;
pub use lowered::{
  Choice, ClosedArg, ClosedType, Entry, Lowered, LoweredType, Lowering, NamePart, Side, Stands,
  Wrapper, graphql_scalar, instance_name, list_name, union_member_key, written_scalar,
};
pub use model::{
  AliasTypeExpr, Application, ApplicationArgument, BinaryExpr, BinaryOp, Builtins, CanonicalName,
  Collection, Constant, ConstantUse, Contribution, Contributions, Def, DefKind, Description,
  DirectiveLocation, EnumValueRef, Expr, Extern, Externs, FloatValue, IntPrimitive, IntValue,
  Literal, LiteralKind, Member, MemberKind, Model, Module, ModuleKind, NamedTy, NamedTypeExpr,
  Namespace, ObjectEntry, Origin, PackageInfo, PackageKind, Path, PathRoot, Primitive, Resolution,
  Root, RootOperation, Schema, Ty, TyKind, TypeBound, TypeExpr, TypeExprKind, TypeParam,
  TypeParamRef, TypeParams, UnaryExpr, UnaryOp, Value, ValueKind, VariantValue,
};
pub use options::{IntegerArithmetic, Options};
pub use package::{IntegerProvider, Layout, Package, SourceFile, Tier};
pub use rules::UnboundedInstantiation;
pub use source::{Bound, Source, SourceMap};
pub use text::SourceText;
pub use visitor::{Cx, Packages, Site, Visitor, visit};
