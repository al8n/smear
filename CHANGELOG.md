# Changelog

All notable changes to Smear are documented in this file.

## [Unreleased]

- `smear-parser`!: the syntactic productions of both dialects stand on tokora's new input.
  - **To run one,** `graphql::syntactic::parse(production, source)` takes a `str`, a `[u8]` or any
    other source and gives what the production gives, or its first error as `GraphqlErrors`;
    `parse_with(production, source, limits)` takes the ceiling on nested brackets too. They stand for
    `Parser::with_parser::<GraphqlLexer<'_, str>, _, GraphqlErrors<&str>, _, GraphQL>(production)`
    with its `parse_str`, `parse_slice`, `parse_bytes`, `parse` and the `_with_state` forms.
    `graphqlx::syntactic` has the same two, and its `parse_with` takes the lexer's `SyntacticState` or
    the `SyntacticLimits` that one is made of.
  - **To write one,** a production is generic in the context alone, and `GraphqlContext` lists what
    it asks of that: `fn f<'inp, C: GraphqlContext<'inp>>(inp: &mut GraphqlInput<'inp, C>) ->
    PResult<'inp, Name<C::Slice>, C>`. `GraphqlInput`, `GraphqlError`, and the atoms' `IdentOf` and
    `KeywordOf`, take the context where they took a source or a lexer beside it.
    `combinator::{ParseCtx, ErrorOf, ComposableEmitter}` are gone with it. GraphQLx has
    `GraphqlxContext`, `GraphqlxInput` and `GraphqlxError` likewise.
  - **A committed atom leaves the token that it refuses:** `combinator::{ident, enum_value,
    keyword_exact}` took it before.
  - **A failure** of a production is the grammar's error or a stop of the input, apart by type:
    `Failure::into_error` makes one of both. A budget of items and a budget of levels are
    `Limits`, handed to the input.
  - The functions of `value::materialized` have one type argument less: `value::<_, i64>`.
  - `GraphqlErrors` and `GraphqlxErrors` convert from each problem that tokora's parsers find by a
    `From` impl of its own, `Unclosed` and a stop, `Halt`, among them. `PrattStackFull` is one of
    those stops now.
  - **`is_terminal`** is a method of the errors themselves, of both dialects' `ErrorData`, `Error` and
    `Errors`. tokora's trait `MaybeTerminal`, which had it, is gone.
  - To parse GraphQLx takes less than half of the cycles that it took.
- `smear-parser`!: the lossless layers of both dialects stand on tokora's new input as well.
  - **What a text gives is as it was,** its tree, its diagnostics and their order. In GraphQL a list on
    a definition's header that has lost its `)` is not ended by a keyword any more where a text that the
    lexer refuses stands between that keyword and the token behind it, as in GraphQLx: that refusal is
    told before what is wrong behind it. And where a limit ends the parse while it passes over a bracket
    that has no place there, the bracket is in its `Error` node; it could stand bare under the root.
  - **`max_produce_events`** charges for an item when the lexer reads it. What a recovery goes back
    over is there for it, some four thousand items, and is not charged for again, so a budget reaches
    further than it did.
  - **The parts for a dialect of one's own,** under `lossless`, are generic in the context alone, and
    `LosslessContext` says what they ask of it: `trivia`, `recover`, and `coverage::{node, node_at,
    node_at_if}`, which open a node around a production. An emitter that a recovery is to run over
    counts what it hears, and `meter::Metered` makes one of any.
  - **A stop** is a failure of its own type, so `lossless::depth` with its `FromNestingLimit` and
    `FromTokenBudget` is gone, `trivia::try_eat`, `coverage::Counted` and
    `combinator::FromExpressionRefusals` with it: an error type converts from `Halt<usize>`.
    `runner::DiagnosticSource` has neither a `Payload` nor `collect_diagnostics_retaining` any more.
    `finish_root` has a type parameter for the allocator, and a dialect's `profile()` has none.
  - **No door panics on a tree that would be too deep to be released.** No text is known to make one.
    The answer would be the text without nodes, and an error over all of it.
  - `graphqlx::lossless::LeadingSeparator` is what a path that begins with `::` is refused with.
- `smear-lexer`!: the lexers of both dialects are functions of the source, a place in it and a state,
  as tokora's new `Lexer` is, and no objects any more.
  - **`Tokens`** is the iterator over what one of them gives: `Tokens::<SyntacticLexer>::new(source)`,
    or `resume(source, at, state)` from another place or in another state. An item has its span, and is
    a `Lexed::Token` or a `Lexed::Error`. That stands for `SyntacticLexer::new` and `with_state` with
    `lex`, `span`, `slice`, `state`, `bump` and `error_span`, and for the lossless lexers' alike.
  - **A limit ends the lexing.** The lexeme that goes past it is refused, `Tokens::halt` names its place,
    and nothing comes behind it. The syntactic lexers went on: they refused each token until enough
    brackets had closed, and gave tokens again then.
- `smear-lexer`!: a token over a `&str` takes 32 bytes, from 72, and a string value in a tree 48, from
  88, which its descriptions and default values are made of.
  - **A block string is its text and nothing beside it.** `LitComplexBlockStr` reads what its lines are
    when it is asked: `total_lines`, `common_indent`, `required_capacity` and the others need
    `S: AsRef<[u8]>`, each walks the literal, and none is a `const fn` any more. Its `Debug` shows the
    source alone.
- Every crate!: the minimum Rust version is 1.100, where allocators are stable, and packvec is 0.2: the
  features `packvec_0_2` and `packvec`.
- `smear-parser`!: the trees of both dialects lie in the memory of an allocator that the caller names.
  - **A node that holds a list,** or a value behind a pointer, has the allocator `A` as its last
    parameter, `Global` where it is not said. `Document<&str>` is what it was, and
    `Document<&str, &Arena>` lies in an arena, with all that is in it.
  - **`syntactic::parse_in(production, source, limits, alloc)`** gives such a tree, in both dialects.
    What the parse needs beside it comes from `alloc` too, and where that refuses, the parse stops with
    `Halt::Memory`, apart from an error of the text by its type. `parse` and `parse_with` stay over
    `Global`. As an error such a stop is `ErrorData::OutOfMemory`, `smear::syntax::out-of-memory`.
  - **`A` stands in front of the parameters whose defaults lie in it:** a type of the caller's own is
    the third argument of `graphql::ast::Document`, and the fourth of GraphQLx's. An own container is
    `List<S, Global, Own>`. In GraphQLx the aliases of paths, generics, `where` clauses and
    `implements` clauses take no container any more: `PathOf`, `TypePathOf`, `WhereClauseOf` and their
    like do.
  - A variant that is built where nothing says its type has to be given one,
    `let value: InputValue<&str> = InputValue::String(..)`.
  - A GraphQLx definition's boxed default is a parameter of the carrier as it is, box and all.
    `default_value()` gives what is in it, as before.
  - `GraphqlError` and `GraphqlxError` convert from all that their lists convert from.
- `smear-parser`!: a tree is released where it lies, and asks for no memory for it. No node is moved out
  of its container, so to parse a query and drop its tree costs about a fifth less. The stack that it
  takes is constant, as before. `Nestable`, which no other crate implements, has `unlink` in place of
  `into_children`, `Children` stands in the place of `Worklist`, and `NestPtr::nest` is `NewNestPtr`'s.
- `smear-codegen`: a code generator (`publish = false`, compiled by `smear-codegen-fixture`):
  `Generator` trait and `Base` driver, `@rust`/`@default` base directives and `build.rs` helper,
  Rust identifier/collision and rustdoc sanitization rules, named/wrapper type mapping with
  iterative recursion boxing and view/shape classification, unit enums, structs and `@oneOf` value
  enums with vitrina families (including `map` and `members` collection shapes) and method-name
  claiming, `new` constructors with lowered schema defaults, and generic definitions with
  `vitrina::Nullness<Scope>` identity impls. `@rust(presence: true)` gives a nullable input field
  vitrina's `Presence`, which tells an absent field from a null one. `generate_run` takes a `Plan`,
  which skips a definition, leaves a field out or holds a definition as another type, and
  `CodegenOptions::with_extern_packages` names the items that another crate holds. An interface is a
  trait, an extension trait and a value enum, with an impl for each object that lists it. A marker
  is an empty trait, with one for each type that lists it, and one with type parameters is a generic
  trait, with one for each type and list of arguments. A union is an enum with a newtype variant
  for each member. `Plugin`s add items beside the one generator that decides the layout.
  `build::write_runs` writes several trees of one analysis: a run gives back what it wrote, and a
  later one finds items there, a whole interface among them. Each item made for a definition ends its docs with where the schema
  defines it, and the build helper writes a span table, `<file_name>.spans.json`, beside the file:
  the lines, bytes and schema position of each item, field, variant and method, and the plugin that
  added it. `@rust`'s `view`,
  `via`, `copy`, `literal` and `collection` record facts of a scalar's Rust type, which hold at
  every position of that type, as do the `TypeFacts` of the options; two that differ are
  `smear::codegen::fact-conflict`, and a custom scalar's literal lowers through its constructor.
  `CodegenOptions` gains three switches, off unless set: `default_impls`, `schema_defaults` and
  `display`. A constant is a function, and a `const` item where its value is one. A type's own
  default is lowered where a literal leaves a field out, and under `default_impls` each struct, enum
  and value enum that has one in the schema implements `Default` with it. A union's value is
  its member's variant, and a member that is a list is named after its element, `IntList`. The five
  scalars that GraphQL names are `Int`, `Float`, `Boolean`, `String` and `Id` in a variant and in a
  value enum's name, however the schema writes them. A type
  alias is a Rust alias, which no generated item names, and one that Rust cannot write is left out with a
  warning; a route, a union's member and an `implements` entry follow one. `@default(value: …)` on a field
  is the field's default, as `= …` is, unless `CodegenOptions::with_default_directive_read(false)`.
  A type parameter that its definition reads only as `T!` is its argument's non-null type in every
  tree, `Conn<User>`, and has no bound. A bound of the schema is a bound of the item and of its impls,
  and an interface with type parameters is a generic trait, which an object implements for what each of
  its entries passes, with a value enum for each instantiation that the schema names, `EdgeUserValue`.
  A hook that writes a type of its own asks `GenCx::bounded`
  before it writes `T::NonNull`: a parameter read only as `T!` has no bound now.
- `smear-codegen`: a `Downstream` registers definitions, scalars bound to Rust types and routes from
  Rust, as GraphQLx source that `build::Schema::with_downstreams` adds to a build.
  `smear::schema::schema-extension-without-schema` can be waived.
- `smear-codegen`: `CodegenOptions::with_serde` makes every generated item serde's `Serialize` and
  `Deserialize`, under the schema's names, with a nullable value written as `null`, an input's
  defaults read for missing fields, bounds on each generic item's parameters, unions and
  interfaces of objects tagged by `__typename`, and a union with an input object written as the
  OneOf input object it stands for, `{"byName": {…}}`.
- `smear-codegen`: `CodegenOptions::with_arguments` writes a struct for the arguments of each field of an
  object and an interface, `UserOrdersArgs` for `User.orders`, built as an input object is.
  `ArgumentOptions` names it, and `[output.arguments]` in the manifest turns it on. The hooks `arguments`
  and `argument` change it, a plugin reads it by `PluginCx::arguments` and turns it on by
  `needs_arguments`, and `@rust` stands on an argument.
- `smear-codegen`: `Layer` says how the schema reads a member's type, layer by layer, whatever Rust
  type holds it: `GenCx::layers` and `PluginCx::layers`.
- `smear-codegen-cli`: `smear-codegen explain` reads cargo's JSON messages and says which lines of
  the schema an error in generated code comes from. `smear-codegen` reads a span table back:
  `SpanTable::from_parts`, `at` and `sources`, with `SpanSource`, `SpanPart`, `SpanPlace` and
  `SpanKind`.
- `smear-codegen-cli`: the `smear-codegen` command (`publish = false`). `generate` writes what the
  manifest `smear-codegen.toml` names, and `check` fails when a file is not what would be written.
  `smear-codegen` gains `build::prepare`, which generates and writes nothing, and makes
  `build::write_file` and `build::table_beside` public.
- `smear-compiler`: a directive that states a field's default, for a schema in GraphQL's syntax.
  - **`Package::with_default_directive("default")`** says that `@default(value: …)`, which the
    package's root module defines, states the default of the output field it stands on:
    `Member::default()` answers it as if the field had written `= …`, coerced by the same rules
    against the field's type. No name means anything by itself, and `Def::states_default()` tells
    which directives are read so.
  - **The argument quotes the value:** in the model it is a `ValueKind::Literal`, the text as
    written, so that `null`, a constant, a `const { … }` block and a typed value may stand there
    whatever its type is.
  - **Diagnostics:** `DiagnosticKind::DuplicateDefault` (`smear::graphqlx::duplicate-default`), for a
    field that writes both.
- `smear-compiler`: `union_member_key` names the field that stands for a union's member in the
  `@oneOf` input object the union is in GraphQL: `byName`, `intList`, `pageUser`. The five scalars
  that GraphQL names are read by their type, so `i32` and `Int` are both `int`.
- `smear-compiler`: `graphql_scalar` and `written_scalar` answer GraphQL's name of such a scalar,
  and `instance_name` and `list_name` put the name of an instantiation and of a list together.
- `smear-compiler`: a lowering writes the schema as GraphQL. `Lowered::sdl` is its text, in the
  form that `printSchema` of graphql-js gives one; `Lowered::location` leads each word of it back to
  the GraphQLx source; and, with the `graphql` feature, `Lowered::schema` builds a `Schema` of it
  and says what GraphQL refuses at the source. `Lowering::with_max_text_bytes` bounds the text, at
  2^26 octets by default. The defaults of arguments and input fields are lowered, as are the unions
  and maps that an input holds. What GraphQL cannot say is
  `smear::graphqlx::unsupported-in-graphql`: among others a `TypeRef`, a type of more than 15 lists
  and `!`s, and a default that would be another value in GraphQL.
- `smear-compiler`: `Lowering` says which GraphQL types a GraphQLx schema has, and what each is
  called: `Lowering::new().lower(&analysis)` answers a `Lowered`.
  - **What a root reaches** is in it, a type for each instantiation that is reached: `PageUser` for
    `Page<User>`. An interface that a field names brings the objects that declare it.
    `Lowering::without` leaves members out, and `Lowering::with_type` adds a root.
  - **What GraphQL has not** gets a type of its own: `FoundInt` around a member of a union that is
    no object, `IdInput` for a union that an input holds, `StringIntEntry` for the entries of a map,
    `U64` and `Bytes`.
  - **Two codes:** `lowered-name-collision`, for two types of one name, and `invalid-graphql-name`,
    for a made-up name of more than 255 octets. An instantiation of a definition that grows is
    `unbounded-instantiation` unless the program writes it, and `Lowering::with_max_rows` bounds the
    whole.
- `smear`: a feature `http` mounts the GraphQL server's machine, `graphql-http-proto`, as
  `smear::http`. It implies `proto` and `bytes_1`, and no tier. `alloc`, `std`, `serde` and
  `introspection` reach the machine too, and `assert-contracts` is its own.
- `smear-compiler`: a GraphQLx union's own default, and with it every form of the language.
  - **`union Id = u64 | string = 0u64`** is a value of the union: `Def::default()` answers it, and
    the walk reaches it at `Site::TypeDefault`. `= A`, a member's name, is that member's own default,
    a union's among them, and `missing-default` where it has none. `Ty::has_default()` reads it.
  - **In a generic union** a member's name may be a type parameter's, `union Either<A, B> = A | B = A`:
    it is the argument's own default, at each instantiation. Where a closed union's value or an
    interface's is expected, such a name depends on the parameter, as `parameter-typed-default` says.
  - No form of the language is `smear::graphqlx::unknown-item` any more: only what a parser newer
    than the analyzer makes is.
  - **`circular-non-null-input-field` sees unions.** `input A { u: U! }` with `union U = A` has no
    finite value, and is refused at the field. A union with a member that ends, a scalar or a list
    among them, breaks the cycle.
- `smear-compiler`: a GraphQLx union takes a value of one of its members, wherever its members may
  stand: an argument, an input field, a directive's argument, a constant's type and an output
  field's default.
  - **The member** is the one the type written before the value says, `u8(1)`; else the one the value
    fits exactly, a suffixed number's own type, a list element by element, a constant's declared
    type; else the one it fits by coercion. Neither a number's range nor an object's fields choose
    one, and no lone value stands for a list there. In an output field's default a member's name
    stands for its own default.
  - **In the model** it is a `ValueKind::Variant(VariantValue)`: the member, its place among
    `Def::union_members()` (`VariantValue::index`), and the value of it. A union among a union's
    members is a `Variant` in a `Variant`.
  - **Constants.** A constant's value of another union is read as what it holds, and a constant named
    under a value that a union takes is a need of it, whichever member the value is of. Two elements
    of a set, or two keys of a map, are one when their members are one and what they hold is one.
  - **Diagnostics:** `DiagnosticKind::AmbiguousUnionValue`
    (`smear::graphqlx::ambiguous-union-value`), for a value of more than one member, with how to
    write each. A value of none is refused with the site's code, the members in its help.
- `smear-compiler`: a GraphQLx default under a type parameter is checked where it is written.
  - **Each type parameter that a default depends on has a default type,** as in
    `input Range<T = i32> { max: T = 10 }`: otherwise it is
    `DiagnosticKind::ParameterTypedDefault` (`smear::graphqlx::parameter-typed-default`), at the
    default, labelled at each parameter that has none. A default no literal of which stands at a
    type parameter needs none, `xs: [T] = []` and `xs: [[T]] = [null]` among them.
  - **It is judged under those default types,** once, at the definition, and a mistake there is
    reported there alone. Every other instantiation is judged as before.
  - A default made of empty lists, sets and maps alone, outside a block, is that value, of a type
    that names the parameter, and no longer a `Literal`.
  - A `const { … }` block as the default of a generic custom scalar is refused where it is written.
- `smear-compiler`: GraphQLx typed values, a definition's own default and an interface's value.
  - **A type written before a value** (`Url("…")`, `Point { x: 1 }`) says what the value is, and
    converts nothing: it must be the type expected, an alias read as what it expands to.
    `Value::typed()` answers it, and the walk reaches it at `Site::ValueType`. A name that is no
    type before `{` or `(` says in its help how two elements of a list are written.
  - **A scalar's, an enum's and an interface's own default** (`enum Color { RED } = RED`) is coerced
    against the definition's own type, `Def::default()` answers it, and the walk reaches it at
    `Site::TypeDefault`. `Ty::has_default()` reads it. A definition that replaces a GraphQL built-in
    scalar declares none.
  - **An interface's value,** in an output field's default or an interface's own, is
    `ValueKind::Variant(VariantValue)`: `Impl` for the type's own default, `Impl { … }` or
    `Impl(…)`. `missing-default` is said of an `Impl` that has none.
- `smear-compiler`: GraphQLx output field defaults analysis.
  - **An output field's default** (`f: Point! = { x: 1 }`), on a `type`, an `interface` and their
    extensions, is coerced against the field's type: `Member::default()` answers it. In it, at any
    depth, an object literal may be of an object type, and a field it leaves out is its own default
    or its type's: the `ValueKind::Object` holds the fields written, and no copy of the others.
    Everywhere else GraphQL's rules are as they were, and no interface asks for a field's default.
  - **`Ty::has_default()`** says whether a type has a default: `null`, an empty list, set or map, a
    primitive's, `string`'s and `bytes`', and an object's or an input object's when each of its
    fields has one. A default that needs itself is none.
  - **Diagnostics:** `DiagnosticKind::MissingDefault` (`smear::graphqlx::missing-default`), for a
    literal that leaves out a field with no default.
- `smear-compiler`: GraphQLx constants and constant expressions analysis.
  - **Constants:** `DefKind::Constant`, `Def::constant()` (`Constant`), `Site::ConstantType`,
    `Site::ConstantValue`, `Expr::Constant(ConstantUse)`, and `Value::expr()`. Constants share the
    type namespace (visible through `use`, aliases, globs, and cross-package paths), are refused in
    type positions, match value positions by exact value (with `Options::rounded_float_constants`
    opting into rounding float constants while keeping integers exact), copy structural aggregates
    while sharing integer magnitude storage, and detect dependency cycles (including through omitted
    input-object defaults) and names shared with an enum's value.
  - **Constant expressions and prefixed strings:** `const { … }` blocks with precedence-resolved
    unary (`-`, `!`) and binary (`+`, `-`, `*`, `/`, `%`, `&`, `|`, `^`, `<<`, `>>`) operators
    (`Expr::Unary(UnaryExpr)`, `Expr::Binary(BinaryExpr)`, `UnaryOp`, `BinaryOp`,
    `LiteralKind::Block`, `Value::is_in_range()`), plus `b"…"` / `b"""…"""` byte strings and
    `i"…"` / `i"""…"""` id strings inside blocks. Controlled by `Options::integer_arithmetic`
    (`IntegerArithmetic::{FinalValue, EveryStep, Rust}`), `Options::integer_operands_in_floats`, and
    the limb-charged `Limits::max_expression_steps` budget (`2^20` default). Every lowering,
    graph, evaluation, emission, copy, and visitor pass is strictly iterative (zero recursion).
  - **Diagnostics:** `DiagnosticKind::ConstantTypeNotInputType`
    (`smear::graphqlx::constant-type-not-input-type`), `DiagnosticKind::InvalidConstantValue`
    (`smear::graphqlx::invalid-constant-value`), `DiagnosticKind::ConstantCycle`
    (`smear::graphqlx::constant-cycle`), `DiagnosticKind::ConstantEnumCollision`
    (`smear::graphqlx::constant-enum-collision`), `DiagnosticKind::ArithmeticOverflow`
    (`smear::graphqlx::arithmetic-overflow`), `DiagnosticKind::DivisionByZero`
    (`smear::graphqlx::division-by-zero`), `DiagnosticKind::ShiftOutOfRange`
    (`smear::graphqlx::shift-out-of-range`), and `DiagnosticKind::InvalidOperand`
    (`smear::graphqlx::invalid-operand`).
- `smear-compiler`: the type that a GraphQLx value writes before it, `Url("…")` or
  `Circle<f32> { r: 1 }`, is analyzed as every other written type is.
  - Its type arguments, their count, their defaults, their bounds and the limits are judged where it
    is written, with the codes a field's type gives. What it instantiates is judged with the definition's instantiations, and
    `Model::instantiations` lists a closed instantiation that only such a type writes.
  - The values such a value holds count toward `Limits::max_values`.
  - **Growth follows values:** `Def::grows()` answers `true` for a definition that reaches itself
    with a larger type argument through a type that a default or a directive's argument names, and
    `UnboundedInstantiation` reports a definition that grows through one alone at its name.
- `smear-compiler`!: a GraphQLx union's members are types of any kind.
  - **Members.** A scalar, an enum, an input object, an interface, a list, an instantiation, a type
    parameter, a type alias or another union, whose own members are then the outer union's:
    `union Json = string | f64 | [Json]`. A list member and one written with `!` are lowered, and are
    no `smear::graphqlx::unknown-item` any more.
  - **Three refusals,** by the `UnionMembers` rule: `DiagnosticKind::UnionMemberNonNull`
    (`smear::graphqlx::union-member-non-null`), at a member that is non-null and at an instantiation
    that makes one so; `DiagnosticKind::UnionCycle` (`smear::graphqlx::union-cycle`), once for each
    group of unions that contain one another; and `DiagnosticKind::MixedUnion`
    (`smear::graphqlx::mixed-union`), for a member no input position takes beside one no output
    position takes. **`graphqlx::schema::UNION_MEMBER_NOT_OBJECT` is gone,** with the rule that
    reported it. GraphQL's schema builder keeps its `SchemaErrorKind::UnionMemberNotObject`.
  - **Duplicates.** `smear::schema::duplicate-union-member` compares flattened members, at the
    definition and at each instantiation that makes two of them one type, and names a list.
  - **Subtyping.** A type is a subtype of a union when it is one of a flattened member, through
    interfaces, lists and type arguments; and a union is one when each of its members is.
  - **Positions.** A union with an input object among its members is no output type, and what an
    instantiation gives a union is judged where the union stands. One with an object or an interface
    among them is no input type.
- `smear-compiler`: GraphQLx type aliases analysis.
  - **Model and visitor:** `DefKind::Alias`, `Def::aliased()`, `TypeExprKind::Alias(AliasTypeExpr)`
    (`def()` and `args()`), and `Site::AliasedType`. `TypeExpr::ty()` holds the fully expanded
    type (`TyKind` never names an alias), and `Model::instantiations` records closed generic
    instantiations produced through alias expansions under the expanded definition.
  - **Expansion and positions:** type aliases expand transparently everywhere a type may stand
    (members, type arguments, union members, root operations, `implements`, `where` bounds,
    qualified enum value prefixes, `TypeRef` values, `NonZero`, collections, and generics with
    trailing defaults and `where` clauses), with `!` over an already non-null alias staying
    non-null silently. Alias expansions share `max_substitutions`, `max_generic_depth`, and
    `max_instantiations`. An alias's tier and compile-time metadata reach follow its expansion.
  - **What a use answers for:** an occurrence of an alias is judged for the types its expansion
    makes, once for each check. A type the alias's definition writes whole, or an argument of the
    occurrence, is judged where it is written, whether or not the alias is used. An argument the
    expansion discards makes no definition grow; and an executable directive's own type parameter
    that only such an argument names receives no value at run time. With or without an alias, a type
    a default derives is left to the occurrence that has it, whatever the `!` of either, so that its
    mistake is reported once.
  - **`Model::satisfies`** no longer counts an `implements` entry or a bound whose type did not
    resolve, as `Model::satisfies_ty` counts none.
  - **Diagnostics:** `DiagnosticKind::AliasCycle` (`smear::graphqlx::alias-cycle`, reported once
    per cyclic group at its least member's name) and `DiagnosticKind::AliasMisuse`
    (`smear::graphqlx::alias-misuse`, reported by the `AliasMisuse` rule when extending a type
    alias, with help naming the expanded definition).
- `smear-compiler`: GraphQLx typed number literals and `char` analysis.
  - **Suffixed number literals:** suffixed integers (`1u8`, `-128i8`, `0xFF_u8`, `1u7`, …) and
    suffixed floats (`1.5f32`, `1f64`, `0x1p3f32`, …) match their exact type (or `NonZero` of it)
    with no widening or conversion, fit custom non-collection scalars kept as written with their
    suffix, apply the lone-value rule in lists, and stay kept as written under a type parameter to
    be judged at each closed instantiation. `IntValue::text` and `FloatValue::text` return the
    literal as written, suffix included. A type mismatch reports the site's code with a help naming
    both types; out of range reports `smear::graphqlx::width-overflow` (including suffixed `i32`
    and `f64`), and zero for `NonZero` reports `smear::graphqlx::nonzero-zero`.
  - **Widths pre-pass:** reads integer and float literal suffixes so a width written only as a
    suffix materializes in `core`; a width neither `core` nor the package's `IntegerProvider`
    supplies does not materialize and is reported as `smear::schema::undefined-type` at the suffix.
  - **`char`:** `Primitive::Char` joins `core`'s intrinsic primitives ranked last (after unsigned
    widths, preserving every existing primitive `DefId`), satisfies `MapKey` intrinsically, and
    warns `smear::graphqlx::shadowed-primitive` when a schema declares `scalar char`. `ValueKind`
    gains `Char(char)` and `LiteralKind` gains `Char`. `Options::char_from_string` and
    `Options::with_char_from_string` (`const fn`, off by default) opt in to coercing a
    one-character string where `char` itself is expected; a `char` literal fits `string` nowhere.
- `smear-parser`!: GraphQLx constants and type aliases, in both layers.
  - **A constant,** `Description? const Name : Type = Value`, is an item as a module is, at a
    type-system document's root, a mixed document's and a module's body. Its value is read at an
    item's end, as a definition's default is, and what goes on with an expression after it is
    refused, against the block. A `<` behind its name is refused against
    `Expectation::ConstantColon`, and a missing `=` against `Expectation::Equal`.
  - **A type alias,** `type Name TypeParams? = Type WhereClause?`, is a `type` definition with an
    `=` behind its name and its parameters; one with none is an object, as before.
  - **The AST.** `graphqlx::ast::ConstDefinition` and `TypeAliasDefinition`, with their
    `…Components`; `TypeSystemItem::Const` and `DocumentItem::Const`, and `TypeDefinition::Alias`,
    each holding its item in a `Box`. **`TypeDefinition::span` is no longer `const`:** its alias arm
    reads through a `Box`. The productions `const_definition` and `type_alias_definition`, and
    `ConstDefinition::graphqlx` and `TypeAliasDefinition::graphqlx`.
  - **The tree.** `SyntaxKind` gains `TypeAliasDefinition`, 92, after `InputObjectTypeDefinition`,
    and `ConstDefinition`, 115, after `ModDefinition`, so every kind from `DirectiveDefinition` to
    `DirectiveLocations` moves up by one, and every kind from `ConstDefinition`'s place on by two:
    131 kinds, 86 of them nodes. A constant's name is a `DefinitionName`, whose generics the
    lossless layer reports once and reads whole. The lossless layer's wrappers gain
    `ConstDefinition` and `TypeAliasDefinition`, and `Document`, `TypeSystemDocument` and
    `ModDefinition` gain `const_definitions` and `type_alias_definitions`; the projection builds
    both, and refuses a constant's name with generics.
  - **Recovery.** `const` restarts a root and begins a module's item, but not in front of a `{`,
    where it opens a block. A constant's missing part is reported once, and the constant goes on
    from a later part where the head begins one. A directive's locations end in front of a
    location spelled `const` where a constant's name, `:` and type's first step follow it, and in
    front of `type` where an alias's `=` and type's first step follow its name, a union's members
    read as types. Every other recovery ends in front of an item by one rule: at a description, or
    a keyword the root reads, a mixed root's executable definitions among them, where what the
    recovery stands in cannot go on with the head's first tokens and the head of an item stands
    there, `type ::` going on as a path and `type Name =` starting an item. So a list type and a
    typed value's parentheses left open behind their one element, a type-argument list, a
    definition's type parameters, a value list and a set left open, an object's and a map's
    members and a run at an item's end each keep the items behind them, the closer or the member's
    `:` or `=>` reported where the syntactic layer reports it. Where the production can go on with
    a name an item's keyword spells, it does, as the syntactic layer's grammar does: a map's key
    `schema { f: 1 }`, a list's member `scalar(1)`. Where it cannot, an item's name follows its
    declaration's own rule, so `const type: Int` is a constant, and at a mixed root a `{` that the
    `}` balancing it answers begins a shorthand query. Inside a definition's body no item starts,
    since its loop reads members. A described member of a directive definition's own list is asked
    at its name, behind its description, which stays the member's. The tokens behind the head are
    read across any run of trivia, which counts against no look-ahead's reach. A part a constant
    misses goes on from any type's head behind it, a root's sigil and a leading `::` among
    them.
- `smear-compiler`: a GraphQLx constant or type alias is reported as
  `smear::graphqlx::unknown-item` by the collect walk, which declares nothing of either, until the
  analyzer gives each its meaning. A file has one such report, at the first item or form the
  analyzer gives no meaning yet that the collect walk meets, a form found as the walk reads its
  item: one inside an extension whose target is not found, or inside a schema definition that
  gives the schema nothing, is reported all the same.
- `smear-parser`: the GraphQLx lossless layer refuses a type that starts with `::` as
  `smear::syntax::leading-path-separator`, the syntactic layer's code, at every type's head but a
  type argument's own, where both refuse the token as unexpected, and reads the path behind the
  `::` as the type. Both layers refuse a value that starts with `::` the same way at every value's
  head, a list's, a set's and a block's member and a map's key among them, where the syntactic
  layer refused it in a list and at a block's operand as `smear::syntax::unexpected-token`; the
  lossless layer reads the value behind the `::`, at an item's end as an item's end reads one. At
  every path position, a `where` predicate's type and its bounds, an interface, a directive's
  name, an extension's target, a `use` tree, a root operation's type, a type condition and a
  fragment spread, the lossless layer refuses a leading `::` with that code too, once, and reads
  the path behind it.
- `smear-parser`: a GraphQLx `where` clause ends in front of an item behind it whose head takes
  type arguments, `fragment<U> F on X`, in both layers, where an executable definition may start
  behind the clause, at a mixed root outside a module's body: at an operation's or a fragment's
  keyword followed by `<`, the token behind the arguments decides, a `:` a predicate's, so
  `fragment<U>: B` is still a predicate, and so is one whose arguments hold a lexical error, which
  is reported where it stands. At a type-system root and in a module's body such a name heads a
  predicate, read directly. At any other name followed by `<` a predicate stands, as before, and
  an error inside its arguments is reported where it stands. The syntactic layer reads the token
  behind a predicate alone, and the one behind that only where the first may begin another
  predicate, so a lexical error behind the clause's end is reported where the parse reads it.
- `smear-parser`: the GraphQLx lossless layer's probes report nothing. A lexical error a probe meets
  is reported where the parse reads it, in the order of the source, and decides nothing, so a recovery
  that asks whether an item starts reads on to it rather than ending in front of it on what stands
  behind it. No token of a valid list is lexed twice.
- `smear-parser`: the GraphQLx lossless layer refuses a `set!` or a `map!` with no `{` at the `{`
  it is missing, as the syntactic layer does, under any nesting ceiling: it takes the level a
  body costs only once the `{` is there, and no longer stops the document with
  `smear::syntax::nesting-limit` at a list that fills the ceiling.
- `smear-parser`: GraphQLx refuses an angle list that holds nothing, `<>`, at its `>` as
  `smear::syntax::unexpected-token` in both layers, wherever one stands: type arguments, at every
  depth, and the parameters of a definition, an extension and an executable definition. The
  syntactic layer refused it as `smear::syntax::invalid-syntax`, over the `<>`, but in a typed
  form's arguments.
- `smear-parser`: the GraphQLx lossless layer's look-ahead for an item behind an unclosed list reads
  each run by its own production: a parameter's name takes no `!`, `::` or root, a type's `!`
  completes it once, and a value takes no operator, `$` or `!` but a collection's. A token a run
  refuses is that run's first error, in both layers, where the look-ahead read past it and the
  error stood at the token behind.
- `smear-parser`: GraphQLx refuses every other collection that must hold something, when it holds
  nothing, as the lossless layer does: `smear::syntax::unexpected-token` at the closer, in both
  layers. That is a selection set, `{}`, a fields, input fields, enum values or root operation
  types body, a use group, an arguments definition and a variables definition, `()`; an empty
  document is `smear::syntax::unexpected-end-of-input`, at the end. The syntactic layer reported
  each as `smear::syntax::invalid-syntax`, over the delimiters.
- `smear-parser`!: a GraphQLx union's members are types, in a definition and in an extension, in
  both layers: a path, a list, and either written with `!`, as in `union Json = string | f64 |
  [Json]` and `extend union U = [A]`.
  - **The AST.** `graphqlx::ast::UnionMemberTypes` holds `Type`s where it held `TypePath`s, its
    container defaulting to `DefaultVec<Type>`, and takes no `Ty` parameter, as `TypeGenerics`
    takes none. A union and a union extension generic over `Ty` hold their members as `Ty`.
  - **The tree.** A path member is a `DefinitionTypePath` node where it was a `TypePath`, holding its
    `!` as a field's type does, and a list member a `ListType`. The lossless layer's
    `UnionMemberTypes` wrapper trades `type_paths` for `definition_type_paths` and `list_types`, and
    a member missing behind a `|` is reported against a type's heads.
  - **A union over a type of its own.** `graphqlx::ast::UnionMemberTypesOf<Ty, Span, Container>` is
    the clause over any member type, which `UnionTypeDefinition` and `UnionTypeExtension` hold, so a
    GraphQLx-only consumer builds a non-empty clause for a `Ty` that is not `Type`.
    `UnionMemberTypes` is that clause over `Type`, as before.
- `smear-parser`!: a GraphQLx scalar, enum, interface or union definition may write a default at its
  end, after its last part, in both layers: `scalar Url = "x"`, `enum E { A B } = A`, `interface
  I { a: Int } = Impl`, `union U = A | B = A`. A union with no members writes none, since its first
  `=` opens the members.
  - **The rule at an item's end.** No typed object stands at the top of a definition's default,
    since its `{` is where the next item may begin. Where a query may begin after the item, at a
    mixed document's root and for a definition parsed on its own, a path followed by `{` is the
    default, and the `{` is the query's. At a type-system document's root and in a module's body
    that `{` is refused, against `Expectation::BlockAtItemEnd`, "a `const { … }` block around a
    typed object at an item's end", and so is a `{` behind type arguments wherever the item stands.
    A typed value, a block and a typed object inside a block or an aggregate read as anywhere.
  - **An object's and an input object's default.** Each is derived from its fields, so an `=`
    after an object's or an input object's body is refused, against `Expectation::DerivedDefault`.
    The lossless layer reports it once and reads the default whole.
  - **The AST.** `graphqlx::ast::ScalarTypeDefinition`, `EnumTypeDefinition` and
    `UnionTypeDefinition` bind `DefaultInputValue` to a new type parameter of their carriers,
    `DefaultValue`, before `Span`, and `InterfaceTypeDefinition` binds a carrier of GraphQLx's own,
    GraphQL's with the default after its fields. Each holds `default_value` in a `Box`, so each grows
    by eight bytes on a 64-bit target, and its `…Components` hold it too. **None of the four
    carriers is `Copy` any more, and neither are their components:** `ScalarTypeDefinition`,
    `EnumTypeDefinition`, `UnionTypeDefinition` and `InterfaceTypeDefinition`, with
    `ScalarTypeDefinitionComponents`, `EnumTypeDefinitionComponents`,
    `UnionTypeDefinitionComponents` and `InterfaceTypeDefinitionComponents`.
  - **The productions.** `schema_item_value`, `schema_item_default_value` and
    `try_schema_item_default_value` read a value at an item's end. What goes on with an expression
    after a default is refused at its token, against `Expectation::ConstBlock`.
  - **The tree.** A `DefaultValue` node is the definition's last child, and the lossless layer's
    `ScalarTypeDefinition`, `EnumTypeDefinition`, `InterfaceTypeDefinition` and
    `UnionTypeDefinition` wrappers gain `default_value`. The projection refuses a `DefaultValue`
    under an object or an input object, and a `TypedObjectValue` at the top of a definition's
    default.
  - **`Expectation::BlockAtItemEnd` and `Expectation::DerivedDefault`,** and
    `Expectation::ConstantColon`, "`:`, since a constant takes no type parameter", for a constant's
    name, which no production reads yet.
- `smear-compiler`: a GraphQLx scalar's, enum's, interface's or union's default is reported as
  `smear::graphqlx::unknown-item`, once for a file, at the default from its `=`, until the
  analyzer gives it its meaning.
- `smear-parser`!: a GraphQLx field definition may write a default between its type and its
  directives, `f: Int = 1 @deprecated`, read as an input value's default is, in both layers.
  - **The AST.** `graphqlx::ast::FieldDefinition` describes a carrier of GraphQLx's own: GraphQL's,
    with `default_value` between its type and its directives, held in a `Box`, so a field grows by
    eight bytes on a 64-bit target. `graphqlx::ast::FieldDefinitionComponents` is that carrier's,
    with the default among its fields. Neither is `Copy`.
  - **The productions.** `field_definition` reads the default and refuses what goes on with an
    expression after it, against `Expectation::ConstBlock`, as an input value does. A field that
    writes neither a default nor a directive builds no directive list.
  - **The tree.** A `FieldDefinition` node holds its `DefaultValue` between its type and its
    directives, and the lossless layer's `FieldDefinition` wrapper gains `default_value`.
- `smear-compiler`: a GraphQLx field's default is reported as `smear::graphqlx::unknown-item`, once
  for a file, at the default from its `=`, until the analyzer gives it its meaning.
- `smear-parser`!: a GraphQLx schema position reads the typed forms: a path followed by `{` is a
  typed object, `Point { x: 1 }`, and a path followed by `(` is a typed value, `Url("x")`, each
  with type arguments between when `<` follows the path, as in `Box<i32> {}`. The next significant
  token decides, whatever trivia stands before it. An executable document reads neither.
  - **The AST.** `graphqlx::ast::TypedObjectValue`, its span, its `TypePath` and its fields, and
    `TypedValue`, its span, its `TypePath` and the one value it ascribes, with their
    `…Components`; and the variants `ConstInputValue::TypedObject`, behind a `Box`, and
    `ConstInputValue::Typed`, behind a `Nest`, which holds the value in place in its node so a
    typed value costs one allocation. The enum stays 96 bytes on a 64-bit target.
  - **The ranks.** A typed form drops its type path in place, so `ConstInputValue`'s
    `Nestable::RANK` is 2, above the type tree's, and `TypeSystemItem`'s is 3.
  - **The productions.** `schema_value`, the schema family's arguments, directives and defaults,
    and the lists, sets, maps and objects a schema value holds, read the typed forms.
    `const_value` and its family are unchanged. Type arguments that open neither bracket are
    refused at the token found.
  - **The tree.** `SyntaxKind` gains the nodes `TypedObjectValue` and `TypedValue` after
    `CharValue`, which moves the raw value of every later kind by two, and the lossless layer's
    typed wrappers of the same names. Each wrapper that holds a value gains a getter for each:
    `typed_object_values` and `typed_values` on `ListValue`, `SetValue` and `MapEntry`, and
    `typed_object_value` and `typed_value` on `ObjectField`, `DefaultValue` and `Argument`. A
    typed object holds its fields directly, and no `ObjectValue`.
  - **The one reading of GraphQL that typed forms change.** In a list of a schema position, a name
    followed by an object is one typed object: `[RED {a: 1}]` is one element, where GraphQL reads
    two.
- `smear-compiler`: a GraphQLx typed object and typed value are each reported as
  `smear::graphqlx::unknown-item`, once for a file, at the form, and lowered as one refused node
  whatever they hold, until the analyzer gives them their meaning.
- `smear-parser`!: a GraphQLx schema position reads a `const { … }` block when `const` is
  followed by `{`, whatever trivia stands between; elsewhere, and before anything else, `const` is
  a name. A block holds one value, and inside it a value may be a parenthesis, `(1)`, a bytes
  value, `b"\x89PNG"`, an id value, `i"7"`, or a block, which switches nothing.
  - **The AST.** `graphqlx::ast::ConstBlock` and `ParenValue`, each its span and the one value it
    holds, in place behind a `Nest`, and `BytesValue` and `IdValue`, each its span and its
    literal, with their `…Components`; and the variants `ConstInputValue::Block`, `Paren`,
    `Bytes` and `Id`. Only a block holds the last three. The enum keeps its size.
  - **The productions.** `const_block`, `block_expression` and `block_operand`, and
    `schema_value` and the schema family read a block. `const_value` and its family are
    unchanged.
  - **What the parser writes of a lexer's state.** The block's production moves the lexer into
    the block's mode at its `{` and back at its `}`, in both layers, and nothing else writes the
    state: a comma between the braces is a separator, and a number there carries no sign. An error
    the parse goes on from leaves the mode first; a terminal stop leaves it as the stop found it.
    The syntactic layer's productions name its lexer's state, `SyntacticState`, in their bounds.
  - **The tree.** `SyntaxKind` gains the nodes `ConstBlock`, `ParenValue`, `BytesValue`, `IdValue`
    and `Expression` after `TypedValue`, which moves the raw value of every later kind by five,
    and the lossless layer's typed wrappers of the same names. Every expression is one
    `Expression` node, a lone operand's too: the trivia before it is its parent's and the trivia
    after it is its own. Each wrapper that holds a value gains `const_blocks` or `const_block`, as
    does `TypedValue`.
  - **`Expectation::OperatorOrSeparator`,** "an operator or `,`", what an operand of a block is
    refused against when something it cannot be followed by follows it.
  - **The one reading of GraphQL that a block changes.** `const` in front of a `{` opens a block
    where GraphQL reads a name and an object: `input I { xs: X = [const {a: 1}] }` was a list of
    an enum value and an object, and is refused now, inside the block, since a block holds one
    expression and `a: 1` is not one.
- `smear-compiler`: a GraphQLx `const { … }` block is reported as
  `smear::graphqlx::unknown-item`, once for a file, at the block, and lowered as one refused node
  whatever it holds, until the analyzer gives it its meaning.
- `smear-parser`: inside a GraphQLx `const { … }` block a value may be a list, a set, a map, an
  object, a typed object or a typed value. Each member is an expression, a `,` separates two and
  one trailing `,` is allowed, and a path there decides a typed form as a schema position's does.
  - **The tree.** Each member is an `Expression` node and each separator a `Separator` token, so
    the lossless layer's `ListValue`, `SetValue` and `MapEntry` gain `expressions`, `ObjectField`
    and `TypedValue` gain `expression`, and `Expression` gains a getter for each of the six forms.
  - **The atoms.** `smear_parser::combinator` gains `comma` and `try_comma`.
- `smear-lexer`!: GraphQLx's lossless doors clamp a raised nesting ceiling to the new
  `limits::HARD_MAX_GRAPHQLX`, 96, below the `HARD_MAX` of 256 GraphQL's doors keep. GraphQLx's
  typed forms and its `const { … }` blocks cost a lossless parse heavier native frames a level:
  the chain through a typed object's fields inside a block returns at 252 levels on a 2 MiB debug
  thread on x86-64 Linux and 215 on aarch64 Linux, short of the 487 that keeps 256's 1.9x margin,
  and 96 keeps that margin on both, at 2.63x and 2.24x. aarch64 macOS is not measured in CI: about
  2.01x, extrapolated. 96 is `MAX_NESTING_DEPTH` times four, the raise the doors document. The
  wall holds only where tokora and `smear-parser` are compiled at one optimisation level: a build
  that optimises tokora alone keeps the large debug frames of the layout before tokora#399, and a
  chain through a block returned about 80 to 96 levels on 2 MiB there. A request above the wall is
  refused with one positioned diagnostic at it. `graphqlx::lossless::LosslessState`'s
  `parse_ceiling` clamps to it, and `LosslessLimits::parse_ceiling` is unchanged. CI runs
  `nesting_depth` on an aarch64 Linux leg beside the x86-64 one.
- `smear-parser`!: a GraphQLx `const { … }` block reads operators, `PrefixOp* Operand (BinaryOp
  PrefixOp* Operand)*`: the prefix operators `-` and `!`, and the binary operators `*`, `/`, `%`,
  `+`, `-`, `<<`, `>>`, `&`, `^` and `|`, wherever a block holds an expression: its own, a
  parenthesis's, a typed value's and every member's. tokora's flat driver reads them in both layers,
  with no native frame for an operator, and neither layer applies precedence or folds a sign: `-1`
  is a prefix `-` and the number `1`.
  - **The AST.** `ConstInputValue` gains `Expression`, which stands under a block alone; an operand
    with no operator is the value itself. The new nodes are `Expression`, `TermOperators`,
    `BinaryOperator` and `PrefixOperator`, and the kinds `BinaryOperatorKind` and
    `PrefixOperatorKind` carry `binding_power`, Rust's order, for whoever evaluates the expression.
  - **The tree.** An expression's operators are token children of its `Expression` node, in
    written order with its operands, and the projection reads an `Expression` with an operator
    into `ConstInputValue::Expression`.
  - **Recovery.** A missing operand is reported through the prefix operators too.
- `smear-compiler`: lowering reports a GraphQLx `Expression` as an item of a kind it does not know,
  one refused node as it reports the block around it. No parse reaches it, since lowering enters no
  block.
- `smear-parser`: the GraphQLx lossless layer recovers inside a block's expression by what its
  driver reads. A token only a binary operator is, at an operand's head, is a missing operand,
  reported once and left to the expression as the operator after the hole, so `1 + * 2` is one
  report that keeps both operators; and junk where an operand stands stops in front of the
  operator after it. Each mistake is one first error, the same code at the same span as the
  syntactic layer's.
- `smear-parser`: a GraphQLx schema position offers a `const { … }` block where its value would be
  an expression, in both layers: at an operator's token or a `(` at a value's head, and after a
  value where no second value may follow at an operator's token, a `>`, a `^`, a `(` or a number
  written with its `-`, as in `HOUR-1`. Each is refused at that token against
  `Expectation::ConstBlock`, "a `const { … }` block around the expression". The
  lossless layer reports once and reads the rest of the expression on, its tokens into an `Error`
  and its values as values, in the node the refusal stands in. An executable document is as it was.
- `smear-parser`: a GraphQLx schema position, a constant position of a type-system definition or
  extension, reads its values through productions of its own: `schema_value`,
  `schema_default_value` and `try_schema_default_value`, `schema_argument`, `schema_arguments`,
  `schema_directive` and `schema_directives`, each reachable as `graphqlx_schema` on the node it
  builds, and `try_graphqlx_schema` on `DefaultInputValue`. A member's default and every directive
  of a type-system definition or extension read them, and each reads what its constant twin reads.
  An executable document's constant positions, a variable's default and its directives, read the
  constant family as they did.
- `smear-parser`!: a GraphQLx `char` literal is a value in every value grammar, executable and
  constant alike.
  - **The AST.** `graphqlx::ast::CharValue`, its span and the lexer's `LitChar`, with
    `CharValueComponents`, and the variants `InputValue::Char` and `ConstInputValue::Char`. Neither
    enum grows: each stays 96 bytes on a 64-bit target.
  - **The productions.** `graphqlx::syntactic::value::char_value` and `CharValue::graphqlx`, and
    `value` and `const_value` read a `char` where they read a scalar, a list's member among them.
  - **The tree.** `SyntaxKind` gains the node `CharValue` after `DefaultValue`, which moves the raw
    value of every later kind by one, and the lossless layer's typed wrapper `CharValue`. Each
    wrapper that holds a value gains a `char` getter: `char_values` on `ListValue`, `SetValue` and
    `MapEntry`, and `char_value` on `ObjectField`, `DefaultValue` and `Argument`. The projection
    reads the literal again through `LitChar`'s `TryFrom<&str>` door.
- `smear-compiler`: a GraphQLx `char` literal is reported as `smear::graphqlx::unknown-item`, once
  for a file, at the literal, until the analyzer gives a `char` its meaning.
- `smear-lexer`: `graphqlx::int_in_block` and `graphqlx::float_in_block`, the scanner's reading of
  a slice as one whole numeric literal inside a `const { … }` block, where it reads no sign into a
  number. The lossless projection re-reads a block's numeric leaves through them.
- `smear-lexer`: outside a `const { … }` block too, the syntactic GraphQLx lexer reads a `.` that
  begins a fraction whose first digit is not the next byte, `._5` and `.ap1`, as one number with no
  integer part, refused as one, as the lossless lexer's longest match does. It used to refuse the
  `.` alone and lex the rest apart.
- `smear-lexer`!: each GraphQLx lexer has a `const { … }` block's lexing mode, held in its state.
  - **The state.** `LosslessState` gains one word, and `SyntacticState` none on a 64-bit target
    (below). Both gain `in_const_block`, `open_angles`, `enter_const_block` and
    `leave_const_block`. A lexer never enters or leaves a block by what it reads: its parser does,
    and no parser does yet. Outside a block both lexers lex as they did.
  - **What a block lexes otherwise.** A comma is the token `Separator` while no `<` is open, `-`
    is always `Minus` and no number carries a sign, `>>` is the token `Shr` where no `<` is open,
    and a brace clears the count of open `<`. A name touching a quote is one token: `b` or `i`
    before a string is a `LitPrefixedStr`, whose `literal()` reads the string, and any other name
    before a string, or any name before a `char` literal, is refused as a reserved prefix. In
    `b"…"` a `\x` and two hexadecimal digits is one byte.
  - **Tokens.** `Shr`, `Separator` and `LitPrefixedStr`, with their kinds, `StrPrefix`,
    `smear_lexer::punctuator::Shr`, and `PunctuatorToken`'s `shr` and `comma`. `LitPrefixedStr<&str>`
    has a `TryFrom<&str>` door, which reads from a state inside a block.
  - **Refusals.** `LexerErrorData::ReservedPrefix` and `StringError::InvalidByteEscape`, with the
    kinds `ReservedPrefix`, `smear::syntax::reserved-prefix`, and `InvalidByteEscape`,
    `smear::syntax::invalid-byte-escape`.
- `smear-parser`!: GraphQLx's `SyntaxKind` gains the images `Shr`, `Separator` and
  `PrefixedString` after `Char`, which moves the raw value of every later kind by three.
- `smear-lexer`!: GraphQLx's two lexers make the tokens the dialect has outside a `const` block
  and in one.
  - **Punctuators.** `/`, `%` and `<<` are the tokens `Slash`, `Percent` and `Shl`, with their
    kinds. `<<` is one token wherever it is written, and steps no bracket tally. `>` stays one
    token, and `>>` two. `SyntacticToken`'s `PunctuatorToken` impl answers `slash`, `percent`
    and `shl`, and `smear_lexer::punctuator` gains `Slash`, `Percent` and `Shl`.
  - **Typed numbers.** A number with a suffix is one token: `1u8`, `0xFF_u32` and `1.5f32`, and
    `1f32`, a float. A suffix stands only when no letter, digit, `.` or `_` touches it, and an
    integer's width fits a `u32`. Otherwise the number is refused as a letter after it is. A
    hexadecimal float's exponent is decimal, so `0x1p1f` is refused at the `f`. `LitInt` and
    `LitFloat` gain `suffix` and `suffix_len`, which answer `IntSuffix` and `FloatSuffix`.
  - **Character literals.** `'a'` is the token `LitChar`, kind `Char`. Its body is read by an
    inline string's rules, with one more escape, `\'`, so a fault in it is refused with the error
    a string gets for it. `LitChar` answers its slice and its character, and `LitChar<&str>` has
    the `TryFrom<&str>` door its numbers have.
  - **Refusals.** `LexerErrorData` gains `EmptyChar`, `LongChar` and `UnterminatedChar`. Their
    kinds are new: `InvalidChar`, `smear::syntax::invalid-char`, and `UnterminatedChar`,
    `smear::syntax::unterminated-char`. A literal refused for its body and for itself reports
    both, its body's faults first.
  - **`const`.** `ContextualKeyword` gains `Const` and `smear_lexer::keywords` gains `Const`. The
    lexers answer it as a name, as every contextual keyword.
- `smear-parser`!: GraphQLx's `SyntaxKind` gains the images `Slash`, `Percent`, `Shl` and `Char`
  after `BlockString`, which moves the raw value of every later kind by four. A new token stands
  where no production expects one, and is refused as any unexpected token is.
- `smear-compiler`: a GraphQLx number with a suffix is reported as `smear::graphqlx::unknown-item`,
  once for a file, at the number, until the analyzer gives a suffix its meaning.
- `smear-lexer` and `smear-parser`!: each GraphQLx lexer has a state type of its own.
  `graphqlx::syntactic::SyntacticState` is the syntactic lexer's `Lexer::State`, and
  `graphqlx::lossless::LosslessState` is the lossless lexer's and its grammar's Logos `Extras`,
  where both were the limits types. Each holds its limits and nothing more, reads them back
  through `limits()`, and answers `Default` with the limits' default. `LosslessState` answers the
  eight reads of `LosslessLimits` with their signatures, and `smear-parser`'s
  `graphqlx::lossless::LexerState` is it.
  - **Building one by hand.** A caller who hands a GraphQLx lexer or parser a state, through
    `with_state`, `parse_with_state` or `parse_str_with_state`, builds it from the limits with
    `new` or `From`: `SyntacticState::new(SyntacticLimits::with_max_nesting_depth(32))`.
  - **What does not change.** `SyntacticLimits` and `LosslessLimits` are as they were, and each
    is still the state of GraphQL's lexers. Every door takes the parameter it took: the layers
    their limits, and each lossless `*_with_limits` door a `LosslessLimits`.
- `smear-lexer`: `graphqlx::syntactic::SyntacticState` is two words on a 64-bit target, the size
  the lexer's state had in 0.0.1, because its nesting ceiling shares a word with the block's
  state. On a 32-bit target it is 12 or 16 bytes, where it was 8. So it holds the ceiling in 32
  bits: a state built from one above 4,294,967,295, `SyntacticLimits::unlimited()`'s among them,
  refuses past 4,294,967,295 open brackets, and its `limits()`, which now answers the limits by
  value, reads back 4,294,967,295 as the ceiling.
- `smear-lexer`!, `smear-parser`!, `smear-compiler`! and `smear`!: smol-bytes support is removed.
  The features `smol-bytes` and `smol-bytes_0_2`, the dependency, and the four source types
  `smol_bytes::shared::Bytes`, `smol_bytes::compact::Bytes`, `smol_bytes::Utf8Bytes` and
  `smol_bytes::compact::Utf8Bytes` go in every member, with the `SMOL_BYTES_0_2` witness of each
  `__features`. A source held in one of them moves to packvec; see the next entry.
- `smear-lexer`, `smear-parser`, `smear-compiler` and `smear`: packvec 0.2 is a source, under the
  features `packvec_0_2` and its alias `packvec`, which forward to `tokora/packvec_0_2` as the
  smol-bytes features did. Its byte vector `packvec::Vec<u8, S>` is a byte source and its UTF-8
  handle `packvec::Utf8Vec<S>` a text source, each at every inline budget `S`, so the default
  `packvec::Vec<u8>` and `packvec::Utf8Bytes` are two of the many sources it reads. The syntactic
  layers, the lossless sources and the analyzer's `SourceText` read them, and both lexers
  tokenize them. The lossless lexer copies each token into the handle, so it takes the budgets that
  are `packvec::SharedSize`, which hold a token of any length: a one-word budget such as
  `Utf8BytesN<8>` is refused at compile time, in both dialects, and does not panic on a long token.
- `smear-compiler`: the owned text behind `FrozenStr` and `StrBuf`, where the target has
  pointer-width atomics, is packvec's `Utf8BytesN<64>` and `Utf8BytesMutN<64>` in place of
  smol-bytes 0.2's `Utf8Bytes` and `Utf8BytesMut`. It keeps 62 bytes inline, pinned by a
  compile-time assertion, and a clone past that still shares one buffer. The `Box<str>` arm for
  targets without the atomics is unchanged.
- Until tokora 0.14 ships, the workspace depends on `tokora` by git, on its `main` branch, which
  holds the `packvec_0_2` feature these features forward to.
- `graphql-proto` and `smear`: the draft §7.2.1 JSON writer moves from `smear` into
  `graphql-proto` as `graphql_proto::json`, and `smear::json` re-exports it whole, so every
  `smear::json` path is unchanged. `WriteJson`, `write_response` and `write_request_error_result`
  stay in `smear`, beside `json::materialized` and `materialized-numbers`, because the orphan rule
  lets the trait's implementation for `smear-parser`'s value tree live only beside the trait;
  `graphql_proto::json` has the two doors that take a closure. The value walk reaches the
  writer's structural characters through `Json::punct`, which is public and hidden.
  `graphql-proto`'s tiers turn on `itoa`, `zmij` and `smear-lexer` for the module, and `smear`'s
  `proto` no longer names `itoa` or `zmij`.
- `graphql-proto` and `smear`: `json::read` reads one RFC 8259 JSON text from a `&str` into an
  owned `Tape`, one vector of entries and one string arena, and `Tape::root` is a `Value` that
  borrows it: `Null`, `Bool`, `Number`, `String`, `Array` over `Elements` or `Object` over
  `Members`, each iterator knowing its length. A string is decoded; a `Number` is its spelling,
  so whether it is an `Int` or a `Float` is decided elsewhere. It refuses a name repeated in one
  object and a lone surrogate escape, and nesting past its `max_depth`, `DEFAULT_MAX_DEPTH` being
  64, as a `ReadError` with a `ReadErrorKind` and a byte offset. A tape has no more entries, and no
  more arena bytes, than the text has bytes, and the reader is a loop with no recursion. Its
  vectors grow to what one allocation can hold on the target and no further, and a text that needs
  more is refused as `TapeTooLarge`; an allocator refusal below that aborts, as in `std`.
- `smear-compiler`: the schema keeps each declared default as the literal it wrote, beside the
  two-bit `DefaultKind`, in two schema-wide tables: every default's values, and every string
  default's value, decoded. `Schema::input_default` and `Schema::input_field_default` return it, by
  the row's position in its group, as a `DefaultValue<'_>`: a `Copy` view that borrows the schema,
  of a tree of `DefaultNode`s, each of a `ConstKind`. A node's `text()` is an `Int`, a `Float` or an
  `Enum` as spelled, a string's value with its escapes resolved, or a list's or an object's
  canonical text, a range of the text the schema already keeps for `defaultValue`; `children()`
  iterates a list's items or an object's fields, as `DefaultChildren`, and `name()` is a field's
  name. Two defaults are equal when their roots' kinds and texts are. A default that would carry
  the text arena or the default tables past their limits refuses the build as
  `TooManyInternedBytes`; there is no limit on one default of its own.
- `smear-compiler`: the schema build's arenas, the name and enum-spelling interners among them, are
  limited by the `u32` range and, on a 32-bit target, by what one allocation can hold, and refuse
  as `TooManyInternedBytes` at that limit, where the interners panicked on a capacity overflow
  past a gigabyte. Those are the only limits: an allocator refusal below them aborts, as in
  `std`.
- `graphql-proto`!: `ArgumentSource::SchemaDefault` carries the argument's `DefaultValue<'a>`, where
  it carried nothing, so a `match` that names the variant binds it: `SchemaDefault(_)`. Like the
  other variants with data, it derives `unwrap_schema_default` and `try_unwrap_schema_default`, by
  value, by reference and by mutable reference.
- `smear-compiler`! and `smear`: `smear-schema`, `smear-semantics` and `smear-analysis` are folded
  into `smear-compiler`, and the set is five crates from this release. Under `smear` no path and no
  feature changes: `smear::diagnostic`, `smear::validator`, `smear::validator::schema` and
  `smear::analysis::graphqlx` resolve as they did, with the same features.
  - **Paths.** `smear_schema::X` is `smear_compiler::schema::X`, the doc-hidden `bucket`,
    `hash_bytes`, `FrozenStr` and `StrBuf` included, and every build compiles `schema`. The
    validator's `smear_compiler::X` is `smear_compiler::graphql::X`, and
    `smear_compiler::graphql::schema` re-exports `schema`. `smear_analysis::graphqlx::X` is
    `smear_compiler::graphqlx::X`. `smear_semantics` has no successor: the interner, duplicate
    index and cycle kernel are a private module, and the three crates' doc-hidden `__features` go
    with them.
  - **Features.** `smear-schema/build` is `smear-compiler/graphql`, which compiles the draft §3
    builder and the draft §5 validator, and `introspection` implies it. `graphqlx` compiles the
    analyzer; its source features `bytes_1`, `bstr_1` and `hipstr_0_8`, their
    aliases and `test-support` keep their names, and each source feature forwards `smear-parser`'s
    weakly. No feature implies a tier, and the parser and the lexer are in the graph only with
    `graphql` or `graphqlx`, so `graphql-proto`, which takes the crate with no feature, gets the
    runtime layer alone.
  - **`smear`.** The `analysis` feature, new in this release, implies `parser` and `graphqlx` and
    no tier, and the umbrella's source features forward to the compiler's.
- `graphql-proto`!: `Extensions` holds its entries in an `IndexMap` and finds a key by its hash,
  with `std::hash::RandomState` under `std` and foldhash at a fixed, public seed without it,
  where it scanned. Iteration is still insertion order, `remove` keeps the remaining entries in
  order, and two maps are still equal only with the same entries in the same order. A key is
  held inline up to 62 bytes where the target has pointer-width atomics. `Extensions::new` is no
  longer `const`. `Extensions::iter` returns `ExtensionsIter`, which can be named and runs from
  both ends as well as knowing its length, and `&Extensions` iterates as it, where
  `IntoIterator`'s iterator type spelled the storage.
- `graphql-proto`!: `ArgumentSource::Variable` carries a `NamedVariable`, exported at the crate
  root, where it had the fields `name` and `value`: `name()`, `value()` and `into_parts()` read
  them, and `new` with the `set_*` and `with_*` methods builds one. `StartError`'s
  `SourceFieldArgumentBudget` carries its ceiling as `SourceFieldArgumentBudget(u32)`, where it
  had the field `limit`.
- `graphql-proto`: the public enums derive their `is_*` predicates, and each one with data
  `unwrap_*` and `try_unwrap_*`, by value, by reference and by mutable reference. `Error`
  implements `core::error::Error`.
- `graphql-proto` and `smear`: a `serde` feature derives `Serialize` and `Deserialize` for
  `Limits`, and a field the input leaves out takes its default. A key that names no ceiling is
  refused, so a misspelt one cannot leave a default in place. `smear/serde` forwards it, and
  implies neither `proto` nor a tier.
- `graphql-proto` and `smear-compiler`: a tier brings dependencies. `graphql-proto` depends on
  `indexmap` with either tier and on foldhash with `alloc`, and `smear-compiler` on packvec 0.2
  with either tier where the target has pointer-width atomics. A build with no tier compiles none
  of them.
- `smear-lexer`!: `BracedUnicodeEscapeError::TooManyDigits` carries a `TooManyDigits`, exported with
  the other error types, where it had the fields `span` and `count`: `span()`, `span_ref()`,
  `span_mut()` and `count()` read it. `BracedUnicodeEscapeError::too_many_digits` and
  `UnicodeError::too_many_digits_in_braced_unicode_escape` still build the refusal.
- `smear-lexer`!: the public enums of up to sixteen variants derive their `is_*` predicates, and
  each one with data `unwrap_*` and `try_unwrap_*`, by value, by reference and by mutable
  reference. `DecimalFloat`, `StringValueError`, `BracedUnicodeEscapeError`, `Sign`,
  `LengthError`, `InvalidUnicodeScalarKind`, `LitStrDelimiterHint`, `LineTerminatorHint` and
  `WhiteSpaceHint` are new to it, and the float, decimal, hex, octal and binary errors and the two
  float hints gain the mutable reference. The enums of more than sixteen variants, the keywords
  and the token kinds, derive nothing new, and the token enums that already had the face keep it.
  A unit variant has no `unwrap_*` or `try_unwrap_*`, which could only return `()`:
  `FloatError::unwrap_missing_integer_part_ref` is gone, and `is_missing_integer_part` answers
  it; so are those of every unit variant of the token enums and of both `LexerErrorData`s, and
  the `digit` ones of `DecimalHint`, `HexHint`, `OctalHint` and `BinaryHint`, which derive
  `is_digit` alone.
- `smear-lexer`!: `string_value_pieces` takes a callback that returns `core::fmt::Result`, answering
  each piece as a `fmt::Write` answers a write. A piece it refuses stops the walk, with nothing
  after it decoded or handed out, and the walk answers `StringValueError::Sink`. A callback that
  takes every piece returns `Ok(())`. The new `string_value_pieces_from_str` runs the same walk
  over a spelling held as `&str`, handing out the same pieces without checking it for UTF-8 again.
- `smear-lexer`: `decode_string_value` writes to any `core::fmt::Write`: a `String` as before, a
  `&mut dyn fmt::Write`, or the `fmt::Formatter` a `Display` implementation is handed. A writer
  that refuses a write is answered with the new `StringValueError::Sink`, holding a prefix of the
  value and written to no further; a spelling the decoder refuses still writes nothing. It no
  longer reserves the value's length in a `String` first: the new `decode_string_value_to_string`
  appends to a `String` after reserving the value's length, for a caller that wants one
  allocation: a `String` with no room takes the value's length and no more, and one that is reused
  grows as `String::reserve` does.
- `smear`!: `json::Error::SurrogateEscape` is removed. `Json::graphql_string` cooks a literal
  through `smear-lexer`'s `string_value_pieces_from_str`, the decoder the lexer's own conversions
  run, and answers every spelling no lexer produces with `MalformedEscape`: a `\u` escape that
  names a surrogate, which was `SurrogateEscape`, and a literal without its `"` or `"""`
  delimiters, whose bytes it wrote as the value.
- `smear-parser`!: the extension-data enums hold named payloads where fifteen variants had
  fields. `ExtensionDirectives`, `ExtensionFields` and `ExtensionOperations` are shared by
  GraphQL and GraphQLx; `ExtensionValues` and `ExtensionMembers` are GraphQLx's, and GraphQL's own
  `ExtensionValues`, `ExtensionMembers` and `ExtensionInputFields` have fewer fields. Each has
  `new`, a getter for every field, and `set_*` and `with_*` methods. The enums' accessors
  (`implements()`, `directives()`, `fields_definition()` and the rest) read as before. Every
  extension-data enum derives `unwrap_*` and `try_unwrap_*`, by value, by reference and by mutable
  reference. `smear_parser::graphql::ast` exports GraphQL's `UnionTypeExtensionData`,
  `EnumTypeExtensionData` and `InputObjectTypeExtensionData`, the shared
  `ObjectTypeExtensionData`, `InterfaceTypeExtensionData` and `SchemaExtensionData`, and the six
  payloads, none of which it named before; `smear_parser::graphqlx::ast` exports its five.
- `smear-parser`!: the variants of the public refusals and of the path and `use` trees hold named
  payloads or the one value they stand for. `ProjectErrorKind::MissingChild` and `UnexpectedChild`
  carry `MissingChild` and `UnexpectedChild`, exported from `lossless::project` with a public `new`;
  `MalformedToken(K)`, `SemanticRule(&'static str)`, `TooDeep(usize)`, `InvalidRawKind(u16)` and
  `WrongRoot(u16)` carry their value, and so do `Unverified::TooDeep` and `Unverified::WrongRoot`.
  `Refused::NonUtf8Source` and `Refused::SourceTooLong` carry `NonUtf8Source` and
  `SourceTooLong`, exported at `smear_parser::lossless` with `const fn new` and `valid_up_to()`,
  `source_len()` and `max()`. `PathRoot::Parent` carries a `ParentRoot`, exported at
  `graphqlx::ast`, and `PathRoot::is_relative` is derived, no longer `const`.
  `UsePrefix::Source` carries a `SourcePrefix`, and `UseTreeKind::Simple` the alias, an
  `Option<Name>`. `ProjectErrorKind`, `Unverified`, `Refused`, `LosslessView`, `PathRoot`,
  `UsePrefix` and `UseTreeKind` derive their `is_*` predicates and `unwrap_*` and `try_unwrap_*`;
  both dialects' `ErrorData` have none for a unit variant, which could only return `()`.
- `smear-parser`!: every `IntoComponents` implementation returns a named `<Node>Components` struct
  with public fields, in the order of the tuple it replaces, where it returned a tuple:
  `ArgumentComponents { span, name, value }`, `ListTypeComponents { span, ty, required }`,
  `DefinitionTypePathComponents`, `UseTreeComponents` and the rest. A pattern needs no type
  arguments, so `let ArgumentComponents { span, name, .. } = argument.into_components();` reads a
  node. Each dialect's `ast` module exports the struct beside the node. `Parsed::into_components`
  returns `ParsedComponents { document, recovery, errors, tree }`, exported from `graphql` and
  `graphqlx` beside `Parsed`. The three directive-location enums return a `spelling`
  beside the span. `Name` and `FragmentName` still return tokora's own `Components`.
- `smear-compiler`: `TypeRef`, the `(TypeId, &TypeDef)` pair `Schema::type_by_name` answers, is
  exported at `schema`, where only the private `repr` module named it.
- `smear-compiler`!: `Context::Member` and `Context::Usage` hold named payloads, exported at
  `graphql` beside `Context`, where they had the fields `owner` and `name`, and `variable` and
  `expected`: `MemberContext` has `owner()` and `name()`, and `UsageContext` has `variable()` and
  `expected()`. They are built by the validator, and a caller reads them off the diagnostics it
  is handed.
- `smear-compiler`: the public enums derive their `is_*` predicates, and each one with data
  `unwrap_*` and `try_unwrap_*`, by value, by reference and by mutable reference. `Context`,
  `MergeConflict`, `Refusal`, `ResponseErrorKind` and `IntrospectionError` are new to it;
  `Context::None`, which could only return `()`, has no `unwrap_*`. `Rule` and `SchemaErrorKind`,
  of more than sixteen variants, and the enums under `repr` derive nothing new. The crate takes
  `derive_more` as a dependency for it, with no feature in front of it.
- `smear-compiler`!: the model's variants hold named payloads or the one value they stand for,
  where nine had fields, exported at `graphqlx` beside the enums. `TypeExprKind::Named` and
  `TyKind::Named` carry a `NamedTypeExpr` and a `NamedTy`, each with `def()` and `args()`;
  `TypeExprKind::Param` and `TyKind::Param` a `TypeParamRef`, with `def()` and `index()`;
  `ValueKind::Enum` an `EnumValueRef`, with `def()` and `value()`; `Primitive::Int` an
  `IntPrimitive`, with `is_signed()` and `width()`, built as before by `Primitive::signed` and
  `Primitive::unsigned`; and `List(element)` of both type kinds and `ValueKind::Type(def)` carry
  the id. A pattern reads `TyKind::Named(named)` and `named.def()`, where it named the fields.
  The nine variant-level `#[non_exhaustive]` are gone: a payload's private fields refuse a
  construction and an exhaustive pattern as they did. The public enums derive their `is_*`
  predicates, and each one with data `unwrap_*` and `try_unwrap_*`, by value, by reference and by
  mutable reference; a unit variant has none, which could only return `()`. `TyKind`,
  `TypeExprKind`, `ValueKind`, `Primitive`, `Resolution`, `Root` and `PathRoot` take all three,
  and `DefKind`, `Origin`, `Collection`, `MemberKind`, `PackageKind`, `ModuleKind`, `Namespace`,
  `RootOperation`, `LiteralKind`, `Layout`, `Tier`, `Packages` and `Site` the predicates alone.
  `DirectiveLocation` and `DiagnosticKind`, of more than sixteen variants, derive nothing new.
  The hidden test-support door follows: `ModelBuilder::set_object` takes `&[ObjectEntry]`, which
  `ObjectEntry::new` builds, and `counts` answers a `Counts { members, type_exprs, values,
  applications }` where it answered a four-tuple.
- `smear-compiler`: an `Int` literal stands for a `Float` only while a finite
  double holds its value, as `Float`'s input coercion requires (§3.5.2). `Schema::build` and
  `Rule::ValuesOfCorrectType` refuse one of magnitude `2^1024 - 2^970` or more, the least integer
  that rounds to infinity, such as `1` and 309 zeros, where they accepted every integer; one below
  that keeps its verdict. The request door now reads such an integer's digits, and charges them
  as it charges a `Float` literal's.
- `smear-lexer`: `normalize_decimal_float` reads a decimal float literal's spelling, its `-`
  included, as a binary float would hold it: `DecimalFloat::Zero(Sign)`,
  `DecimalFloat::Overflow(Sign)`, where `Sign` says whether the literal is written with a `-`, or
  `DecimalFloat::Spelled`, a spelling `str::parse::<f64>` and `::<f32>` read exactly, written into
  the caller's `[u8; NORMALIZED_FLOAT_LEN]`. It needs no allocator and sits behind no feature.
  Those parsers stop reading an exponent's digits once it reaches 65 536, so a literal whose long
  run of digits offsets a written exponent past 655 359 is misread when handed to them as written:
  `0.`, 99 998 zeros and `1e999999` read as 1.0. The spelling keeps the first 800 significant
  digits and a final `1` for a later digit that is not zero, so it rounds as the literal does.
- `smear-parser` and `smear-compiler`: a `Float` literal is read through
  `normalize_decimal_float`, and no longer by `str::parse` as written. Only a literal whose digits
  offset a written exponent past 655 359 reads differently, now as its value: `0.`, 99 998 zeros
  and `1e999999`, 10^900000, which read as 1.0, is past every double, so `Schema::build` and
  `Rule::ValuesOfCorrectType` refuse it and the `materialized-numbers` conversion answers
  `OutOfRange::Float`; and `1`, 99 999 zeros and `e-999999`, which read as 1.0, converts to 0.0.
- `smear-parser`: the parser layers, as values, behind one trait per dialect. `layer` holds what
  both dialects share: `Report`, the sink a layer lends each syntax error to, of which `()`,
  `Vec<E>` and `&mut K` are three and which `from_fn` makes of a closure; `Parsed`, a layer's
  answer, with the document, its `Recovery`, `error_count()`, `is_valid()` and the tree the layer
  kept; `Rejected`, the syntactic layer's failure; the layer values `Syntactic<D>` and, behind
  `rowan_0_17` and `std`, `Lossless<D>`; and `SyntaxTree`, which the lossless `Parse` implements
  through the new `Parse::covering_node`. `graphqlx::Layer`, over type-system documents, and
  `graphql::Layer`, over both document kinds, are sealed for each layer and source, and so is
  `SyntaxTree`: no other crate implements them. Each dialect names its two layers `Syntactic` and
  `Lossless` and gives them the trait's methods as inherent methods. The syntactic layer reads
  exactly the sources its lexer reads: `str`, `[u8]`, and behind their features `BStr`, `Bytes`,
  `HipStr`, `HipByt` and the packvec forms, and `&str` as the source itself is not one. It
  lends each error of a text it rejects. The lossless layer reads `str`, and answers `Refused`
  before any scan for a text past `Refused::MAX_SOURCE_LEN`. It lends every error its tree keeps
  at error severity but a token-budget member the grammar wrote, one `invalid-syntax` error for
  such a record that holds none, and its token-budget refusal, once and last; a recovery hole and
  a warning are not lent. `error_count()` is how many errors the parse found: a sink that never
  breaks is lent that many, less the error records the lossless layer refused past its limits'
  ceiling on kept diagnostics, which it counts one for each. For the lossless layer the count is
  zero exactly when the tree's `has_errors()` is false, and never less than the number of the
  tree's error diagnostics. `Recovery` now lives in `layer`, and `lossless::project::Recovery`,
  where 0.0.1 released it, re-exports it.
- `smear-lexer` and `smear-parser`!: a ceiling on the diagnostics a lossless parse keeps.
  `LosslessLimits::max_diagnostics()` is the most records a lossless parse keeps, errors,
  warnings and recovery holes together: the first it records, none dropped later to make room.
  It is 32 768 by default, `LosslessLimits::with_max_diagnostics(max)` sets it, `usize::MAX` is
  no ceiling, and `0` keeps nothing. Every lossless door and the lossless layer run under it:
  each door reads it off the limits it is handed and makes the parse's recording emitter with it.
  Past it the parse goes on, and its tree, its document and its recovery are what they would
  have been; a further error is counted and not kept, and a further warning or recovery hole is
  dropped. 0.0.1 released the doors keeping every record: a caller that wants them all passes
  `LosslessLimits::new().with_max_diagnostics(usize::MAX)` to a `_with_limits` door or to
  `Lossless::with_limits`. `lossless::runner::Parse::refused_errors()` answers how many errors a
  parse refused, and `Parse::has_errors()` counts them, whatever its list holds.
  `DiagnosticSource::refused_errors` is a required method: an implementation outside smear must
  add it, answering 0 when its emitter has no ceiling. The lossless state grows by a word more,
  which every token the parser caches carries: with the brace count's, it is two words larger
  than 0.0.1's. What the ceiling bounds is how many records a parse keeps, and with them their
  bytes: a lexer error's record keeps at most eighteen entries however long its token, which only
  a string literal's reaches, with its first sixteen faults, one that counts the rest, and the
  `Unterminated` that ends it where its line or the text does. It does not bound the tree or the
  parse's log of events, which grow with the text, and a caller that bounds a parse's whole
  memory bounds the text's length.
- `smear-lexer`: an inline string literal ends at its first line terminator, `\n`, `\r` or
  `\r\n`, before it. It is refused with the errors of what came before and
  `StringError::Unterminated`, and the terminator and the next line lex as they do anywhere
  else: trivia in the lossless layer, skipped in the syntactic one. A `\` at the end of the line
  is `StringError::IncompleteEscape`, and a `\u` escape takes no digit from the next line. The
  literal used to run on to the next `"` or to the end of the text, with an error for each line
  break, and the quotes after it paired up the other way. `StringError::UnexpectedLineTerminator`,
  its three constructors and `SyntaxErrorKind::LineTerminatorInString` stay, and no lexer reports
  them. `SyntaxErrorKind::UnterminatedString`'s help now says that an inline string ends with its
  line, and that text spanning lines needs a block string.
- `smear-lexer`: a string literal's record keeps at most sixteen errors, inline or block: the first
  sixteen in the order found, then, when `n` more were found, one `StringError::Omitted(n)` that
  counts them. A literal its line or the input ends still closes its record with
  `StringError::Unterminated`, which the count never takes, because it is why the token ends
  where it does. So a record holds at most eighteen entries however long its literal, where it
  held one for each fault. `StringError::Omitted` is a new variant: it renders as "n more errors
  in this string literal were found and not kept" and reports `SyntaxErrorKind::InvalidSyntax`.
- `smear-lexer`: a comment in a byte source keeps at most sixteen errors the same way: an
  `UnknownLexeme` for each of its first sixteen ill-formed sequences, then one error of the new
  `LexerErrorData::Omitted(n)`, in either dialect, counting the rest and spanning from the first
  of them to the last. It renders as "n more errors in this comment were found and not kept" and
  reports `SyntaxErrorKind::InvalidSyntax`.
- `smear-lexer`!: a `\u` escape without four hex digits takes as its digits up to four characters
  after the `u`, and stops before a `"`, `\`, CR or LF, as `\u{` already does, in a text source and
  a byte source alike. 0.0.1 took the four bytes after the `u` in either source, whatever they were,
  and a text source panicked when they ended inside a character, as in `"\u€€€€"`. So `"\u12"`,
  which was an invalid escape that took its closing quote and left the literal unterminated, is now
  one incomplete escape in a literal that ends at its quote. A byte source reports a digit that is
  not hex by its character's first byte, and takes an ill-formed sequence as one character.
  `InvalidUnicodeSequence::taken()` is how many characters the escape took, `is_incomplete()` counts
  those rather than bytes, and `UnicodeError::invalid_fixed_unicode_escape_sequence` takes the
  count.
- `smear-parser`!: `Recovery` counts at every module depth. 0.0.1 released it counting a
  document's top-level elements, so that `projected()` was the length of the document's
  definitions. GraphQLx's recovering type-system doors, and both layers, now count every item
  with an AST image at every depth, an inline module counting one beside the items inside it and
  a `use` item one, and `skipped` every element without one, a module whose header has no image
  counting one with nothing inside it counted. So in GraphQLx a document that holds an inline
  module counts more than its top-level items. GraphQL has no modules, and its counts keep their
  meaning.
- `smear-compiler`! and `smear`!: the validator's lossless doors are removed. A document comes
  from a parser layer, and the one validator reads it:
  `Lossless::new().executable_document(text, &mut syntax)`, then `validate_executable` or
  `validate_executable_with` on `parsed.document()`;
  `Lossless::new().type_system_document(text, &mut syntax)`, then
  `Schema::build(parsed.document())`. Syntax errors leave by the layer's sink and findings by the
  validator's; `parsed.is_valid()` and `parsed.recovery()` are the layer's, whatever the
  validator answers. Removed, each released in 0.0.1:
  - `validate_executable_lossless`, `validate_executable_lossless_with` and
    `validate_executable_lossless_verified_with`. A caller that kept a `Parse` projects it with
    `project_executable_document_recovered` and validates the document;
  - `validate_schema_lossless`. A caller reads the text with the `Lossless` layer's
    `type_system_document`, or, having kept a `Parse`, projects it with
    `project_type_system_document_recovered`, and builds the schema from the document;
  - `LosslessInvalid` and `LosslessSchemaErrors`;
  - the re-exports `Recovery` and `Verified`, which are `smear_parser::graphql::Recovery` and
    `smear_parser::graphql::lossless::Verified`;
  - `Refusal::SourceMismatch`, `Refusal::TooDeep` and `Refusal::WrongRoot`: no pair reaches the
    validator, and `Refusal::Budget` is the one refusal left;
  - `smear-compiler`'s `rowan` feature: the lossless layer is `smear-parser`'s, and `smear`'s
    `rowan_0_17` no longer forwards to `smear-compiler`.

  `Budget::validation_work` prices validation alone: a lossless parse and its projection are
  bounded by the layer's `LosslessLimits`.
- `smear-parser`: lossless recovery leaves a closing delimiter to the block it closes, in both
  dialects, and while a brace is open only the production that owns a closing brace takes it. A
  type or a value missing in front of a closer is reported and the closer left, so the block
  closes on it and the definition after the block is read whole; a list opened by `(`, `[` or,
  in GraphQLx, `<` that meets a `}` closing a brace open before it reports its own closer missing
  and stops there; and the skip over junk keeps no `}` it did not open: where what it committed
  held one, taken for the closer of a `(`, `[` or `<` it had open, it keeps what stands in front
  of the first such `}`, whether a restart point, a limit or an error stopped it, and everywhere
  else it keeps what it kept before. That skip is `lossless::recover::unexpected`'s, which 0.0.1
  released: it now also watches the braces it opens, the pair whose identity in its `delimiters`
  table is `b'{'`, and a table with no such pair skips as it did. To tell a skip that finds no
  restart point from one that finds one past such a `}`, it reads past the `}` and then reads the
  prefix again, so under a produce-event budget, which no rollback refunds and whose default is
  none, that prefix is paid for twice: where the budget runs out first, the skip keeps part of
  the prefix or nothing, and the parse ends there. The trees and the diagnostics of broken
  documents change accordingly.
- `smear-parser`: in GraphQLx, a module's body recovers its own items. An item that fails costs
  itself, and the module keeps its other items and its node; the body ends at the `}` the braces
  as written give it, which no item inside it can take; junk between two items is reported once
  and skipped as one run when an item or the body's `}` follows it; a refusal that ends the
  document inside a module still leaves every module around it its node; and a `}` after a
  description or an `extend` inside a module is left to close the module. The recovering
  type-system doors descend into the modules whose header reads, keep every item there that
  projects, and cover what they skip inside a module with that module's span; when nothing is
  skipped they answer what the fail-fast door answers.
- `smear-parser`: `lossless::recover::resync_to_closing`, a public helper beside `resync_to`,
  skips wreckage that left delimiters open: it spends its first `left` closers on the wreckage and
  stops before the next restart point outside it. One call costs at most one scan and one token;
  a caller that loops on it bounds the loop with the allowance flag it passes.
- `smear-parser`: in both dialects' lossless layers, a list on a definition's header that has lost
  its `)`, a directive's arguments or a directive definition's own list, no longer reads the
  definition's body and the next definition as its members. It ends, unclosed, in front of what the
  definition reads next: its body, where the `}` that balances the `{` is written, nothing inside it
  may begin a definition and every bracket inside it closes in order, and the end of input, a `}`
  closing a block around the list or the start of a definition stands behind it; its next directive
  and a union's members, on the same evidence but for the end of input behind a body reached through
  a directive, and on none where anything the evidence crosses may begin a definition, a `{`
  included, where a word the owner's list stops at stands at the top of a directive's arguments,
  where a bracket inside a directive's arguments or a path's type arguments closes out of order, or
  where what it crosses, a group's own opener and GraphQLx's `set!` and `map!` among it, would take
  the reading deeper than the nesting the parse has left; GraphQLx's `where`, and a directive
  definition's `repeatable` and `on`, with neither a `:` nor a definition's keyword behind the word;
  and the start of a definition, a keyword a root restarts at with neither behind it, `extend` and
  what it extends counting as one, its description's string in front of it or not. The report there
  is the one the list made first at that head: the unexpected token at a `{`, an `@`, an `=` or a
  string, or the `:` a member named like the keyword misses. What begins at a stop reads as it reads
  at a root, so a definition, or GraphQLx's where clause, that begins in the junk may take in what
  main reads as a definition: at a mixed root `type T @d(x: 1 type U { f: Int }` builds the type `U`
  where main builds the operation `{ f: Int }`. A directive definition reads no location where a
  definition starts: a location spelled like a definition's keyword is reported at once, and one
  look-ahead behind that report ends the locations in front of it only where the definition that
  keyword begins reads its head with no report by its own production's steps, and then either main's
  reading of the token behind the name builds nothing there and the definition's header, through a
  body's first member's must step, reads clean too, or the head is an operation's with no name and
  a `{` behind its keyword at a mixed root, or a whole extension of one plain name whose tail is its
  definition's, whose node holds main's. At a type-system root and in a module's body an operation's
  or a fragment's keyword is always a location. Everywhere else, as at a `|`, a description's
  string, a tie with main's reading or a part the readers do not read, and where that look-ahead
  cannot be made, the name is a location, as before, and the locations behind a `|` stay the
  directive's. To read a header, its directives' arguments are crossed with an object value's `{`
  held open until its `}`, where #295's readers refuse a `{`; GraphQLx's `const {` is still refused.
  Each look-ahead takes at most 256 tokens, trivia among them, and finds no evidence where it would
  take more, and it runs only at a head or a location just reported, once at each. What it goes over
  is left out of the recovery scan allowance and is there for the parse behind it: a look-ahead that
  finds nothing leaves the allowance where it found it, and the recovery behind it reads as main's. A
  look-ahead meter bounds the look-aheads instead, the runs of lexer errors they cross included, which
  the cap cannot count: a look-ahead is made only while what they have gone over is within the
  allowance's own `8 * committed + 4096`, and where the meter is shut the list reads its head as main
  does. A parse of `n` lexical items goes over `16n + 8192` at most, plus the recovery call and the
  look-ahead in flight, and over `8n + 4096` and that call where it makes no look-ahead. The work in
  flight is not in those figures and has no constant bound: the 256-token cap counts the tokens the
  parser is handed, so one look-ahead can cross a run of lexer errors as long as the input. Where the
  count saturates, which only a 32-bit target reaches, no recovery scan and no look-ahead is made from
  there on. A list inside a definition's braces reads as it did, and so does every valid document,
  under a produce-event budget as well. The trees and the diagnostics of broken documents change
  accordingly.
- `smear-parser`: `lossless::recover::skip_unexpected`, `unexpected` behind its report, for a
  caller that reads ahead between the two, and `lossless::trivia::expected_at`, the failure
  `expect` reports, built from a token a production has looked at.
  `unexpected` is the report and the skip, as it was.
- `smear-lexer`: `LosslessLimits::brace_depth()` answers how many `{` are open at the state's
  position. Both dialects' lossless lexers keep the count, over every source. It is no budget and
  nothing refuses on it; it lives in the rewindable state, so a rewind takes it back; and it joins
  `LosslessLimits`' equality and hash. The lossless state grows by one word, which every token the
  parser caches carries. `SyntacticLimits` is unchanged.
- `smear-lexer`!: both dialects' `LexerErrors` and `StringErrors` keep their errors in a `Vec`
  in every configuration, where they held them in a one-slot `SmallVec` while the `smallvec`
  feature was on, as it was by default. A token's `Result` no longer carries room for a whole
  error when it holds none. Measured against the `SmallVec` containers, the three parse
  workloads ran in 14 % to 15.5 % less time, the six schema and validation workloads moved by
  no more than 0.81 %, and peak allocation was unchanged. Each container derives `From`,
  `Into`, `Deref`, `DerefMut`, `AsRef` and `AsMut` over its storage, so its deref target and
  its conversions are now `Vec`'s, and `StringErrors`' `IntoIterator::IntoIter` is
  `vec::IntoIter`.
- `smear`!, `smear-lexer`! and `smear-parser`!: the `smallvec` integration is removed. Each of
  the three loses its `smallvec_1` feature, the `smallvec` alias and their place in its
  `default`, and `smear-lexer` its optional `smallvec` dependency. The feature switched only the
  lexers' error containers, which are a `Vec` in every configuration now. 0.0.1 released the
  `smallvec` feature, in each crate's `default`, and no alias is left in its place: a dependent
  that names it drops it from its feature list.
- `smear-compiler`: the GraphQLx schema analyzer, at its first release, as the `graphqlx` module
  behind the `graphqlx` feature and a tier.
  - **The entrance.** `graphqlx::analyze` takes a root `Package` and its dependencies, each a
    name, a `Layout`, a `Tier`, its `SourceFile`s and optionally an `IntegerProvider`, each file's
    text any `SourceText` (`&str`, `&[u8]` or a source feature's type), within `Limits` and under
    `Options`, and answers an `Analysis`, which has no type parameter: a `Model`, its
    `Diagnostics` and a `SourceMap`, and the limits and options it ran under. It is Sans-I/O: the
    caller supplies every package. `graphqlx::analyze_with` is the same analysis read by a parser
    layer the caller passes, such as the lossless one, which recovers, and answers beside it the
    `Trees` that layer kept, one for each file it read.
  - **The model.** Dense tables read through `Copy` views, each numbered by a dense `u32` id in a
    fixed order that permuting the dependencies or a package's files does not change: packages,
    modules, definitions and their contributions, members, type occurrences and interned types,
    values, directive applications, the schema and the built-ins, with `canonical_name`, a
    definition's name across analyses, `lookup` and `module_by_path`. `Model::instantiations`
    lists the closed instantiations the program writes, and `satisfies` and `satisfies_ty` answer
    what a type satisfies. `Application::ty` and `Application::ty_args` answer an application's
    type and complete type arguments, defaults filled; `Def::externs` a scalar's host types and
    `Extern::application` the `@extern` each is bound from; `Def::tier` and `Ty::tier` the tier
    each requires, and `Def::is_metadata` whether a definition is compile-time metadata, which
    only type-system directives' types and applications' type arguments reach, and which no
    definition is while an executable directive holds one of its own type parameters in an
    argument's type, since an operation can fill it with any of them; `Def::grows` whether one
    of a definition's type parameters reaches itself with a type argument that grows, read off the
    graph `UnboundedInstantiation` builds; and the `extent()` of a contribution, a member and an
    inline module, where it is written. `Analysis` and `Model` are `PartialEq` and `SourceMap` is
    `Eq`, `Source::is_complete` says whether a file was read whole, and `SourceMap::bind` pairs an
    analysis with the caller's texts again for a renderer.
  - **The phases.** The package set is checked; every file is parsed; each package's module tree
    and declarations are collected, duplicate and reserved names refused; every scope, `use` item
    and path is resolved, with a "did you mean" help; each definition is lowered; every
    occurrence is typed, defaults filled, its count of type arguments and the bounds of every
    instantiation the program writes judged, and the generic definitions that grow found; every
    value is coerced to the type expected where it stands, defaults copied and a cycle of them
    refused, a generic definition's values at each closed instantiation a supplied package writes,
    but a whole null no instantiation takes, written or copied, once, a default's at its
    declaration, which owns its copies, and any other where it is coerced, and an argument a
    collection's key or element makes required, left out with no default, once; each scalar is bound
    to its host types; each definition is checked against the interfaces it implements, transitively
    and under type arguments, its entries and members told apart as types; and every definition and
    type gets its tier, the definitions only compile-time metadata reaches marked first. An
    instantiation a written one derives, through a fill or a substitution, is judged for its
    definition's values, the arguments it makes required and its entries and members wherever its
    definition does not grow, each reported at the written occurrence that derives it, labelled at
    the type that derives it, unless the report of a copy that holds that value owns it already; a
    derived instantiation of a definition that grows, and what only it derives, is not. A value
    written in a contribution the orphan rule refuses, or in an application it refuses, is coerced
    where it is written and judged at no instantiation, written or derived. A contribution the
    orphan rule refuses grows nothing either, so a growth only it writes is not found, and
    `UnboundedInstantiation` does not report it; the orphan rule reports the extension. A
    `resource-limit` is said once for each written occurrence and kind of limit, whichever phase
    meets it there first: each phase's step budget is a kind of its own, `max_values` another, and
    a limit on types one kind across the phases.
  - **The rules.** 33 rules, each a visitor on the public trait, judge what the supplied packages
    wrote once the phases have written the model: smear's own rules on GraphQLx, under eleven
    `smear::graphqlx` codes, and the type-system rules GraphQLx shares with GraphQL in this
    release, under 39 of GraphQL's codes. Those on the kinds a type parameter takes, on `TypeRef`,
    on a OneOf's fields and on deprecated members judge each instantiation too. One rule ships
    for a backend to compose, and `analyze` never runs it: `UnboundedInstantiation` refuses a
    generic definition that reaches itself with a type argument that grows, as
    `smear::graphqlx::unbounded-instantiation`, following each directive application through its
    complete type arguments.
  - **The verdict.** `Analysis::is_ok` is whether no error was reported, kept by the diagnostic
    ceiling or not, and no syntax error was counted that a parser did not lend. On every GraphQL
    document of smear's corpora, each given as the one file of a `Flat` package, it is the verdict
    the schema builder gives, but for GraphQL's builder's three capacity ceilings, which GraphQLx
    has only as `Limits` a consumer tightens to them; a differential test holds that, counting each
    of GraphQL's codes on both sides, and beside the three ceilings lists by document each count
    it lets differ, every one on a document both refuse, and under those limits that the analyzer
    refuses each document the builder refuses for a ceiling. A root package with no query root is
    not ok, unless a file of the root package was not read whole, whose own diagnostic stands.
  - **Codes.** `DiagnosticKind` lists the 39 codes of the analyzer's own family, `smear::graphqlx`,
    in `DiagnosticKind::ALL`, all errors but the warning `shadowed-primitive`; `graphqlx::schema`
    holds the 68 `smear::schema` codes it shares with GraphQL's own validator as public constants,
    in `schema::ALL`; and a file that does not parse keeps the parser's `smear::syntax` code.
    `Diagnostic::builder` is public, so a consumer's findings join smear's in one ordered list,
    which counts every error; an analysis's list and a walk's keep the least under a ceiling. An
    error a phase or a rule reports, a syntax error aside, marks what holds where it points, as each
    `has_errors()` says.
  - **A consumer's rules.** `Visitor` has a hook for each entity, each with an empty default body,
    and `visit` walks an analysis's model for one over the packages `Packages` selects, handing
    each hook a `Cx` that says where the walk is, an occurrence's `Site` included. Visitors compose
    at compile time: a tuple of up to twelve, an `Option` of one, a `&mut` or a `Box` of one, and
    `()`. `SourceMap::written_by` answers the package that wrote a location, and
    `TypeExpr::written_args` the arguments written on an occurrence of any shape.
  - **Limits.** Twenty bounds, each a `u32` count with its getter and its `with_*` setter, and
    one passed is `smear::graphqlx::resource-limit`, never a panic: definitions 2^20, modules
    2^16, module depth 64, path segments 64, `use` depth 32, glob iterations 2^10, globs 64,
    field arguments 2^10, directive arguments 2^10, type wrappers 64, generic depth 64,
    instantiations 2^16, substitutions 2^20, bound steps 2^20, value steps 2^20, values 2^20,
    implementation steps 2^20, source bytes 2^26, diagnostics 16 384, and near-miss comparisons
    2^20, the last two limiting what the analysis says and not what it accepts. The arguments of a
    field and of a directive, and a written type's wrappers, refuse a shape and stop no work: at 64,
    64 and 15 they refuse each document GraphQL's builder refuses for a ceiling. `max_values` counts
    each literal a value writes, its own included, each list a value stands for, and each value of a
    copy; the model holds at most that many values plus the built-in library's own, plus one
    unresolved value for each written default or argument refused past it.
  - **Options.** `Options` holds the switches that relax or tighten what the language accepts, each
    off by default and the analysis's whole, built as `Limits` is.
    `extern_collections_as_written` lets an extern collection, a set or a map its own package
    binds with `@extern`, keep a literal that is no collection literal as written, as an extern
    scalar keeps its value. `judged_metadata` makes the tier rule judge compile-time metadata too,
    which it skips by default, an application's left-out type arguments and `@heap` on a
    directive's argument included; `Def::is_metadata` answers the same either way.
  - **Stability.** The `graphqlx` module makes no semver promise yet: a release may change any
    path, signature or answer of it, and which programs it accepts.
  - **Tests.** A `test-support` feature, which `smear/test-support` forwards, compiles a hidden
    door to the crate-private model builder for smear's own tests; it is not API, and its
    `type_arguments` is gone, `Application::ty_args` answering what it answered.
  - The module's documentation is the reference for every phase, rule, code and limit.
- `smear`!, `smear-lexer`! and `smear-parser`!: the four features that enable an optional dependency
  are versioned, as tokora's are, and the dependency is named with its version. `bytes`, `bstr`,
  `hipstr` and `rowan` become `bytes_1`, `bstr_1`, `hipstr_0_8` and `rowan_0_17`; the unversioned
  names remain as aliases that float with the current major, each enabling its versioned feature and
  nothing else, so code gated on them is unaffected. The optional dependencies are keyed by the
  versioned name too (`bytes_1`, `bstr_1`, `hipstr_0_8`, `rowan_0_17`), so a downstream crate that
  named smear's optional dependency by its old key (`smear/dep:bytes` style, or a `[patch]`) must
  respell it.
- `smear-lexer`: string literals in byte sources (`[u8]`, `Bytes`, `BStr`,
  `HipByt`) must be well-formed UTF-8. Ill-formed content is refused with
  `StringError::UnsupportedCharacter`, carrying each sequence's span, for the
  first sixteen sequences, and `StringError::Omitted` counts the rest.
  `LitStr::try_from(&[u8])` refuses likewise. `str` and `HipStr` sources are
  unchanged (#246).
- `smear-lexer`: comments in byte sources (`[u8]`, `Bytes`, `BStr`, `HipByt`)
  must be well-formed UTF-8. Both the syntactic and the lossless lexer refuse an
  ill-formed comment with one `LexerErrorData::UnknownLexeme` per ill-formed
  sequence, at that sequence's span, for the first sixteen, and one
  `LexerErrorData::Omitted` counting the rest, and consume the whole comment;
  the lossless error token covers the whole comment. `str` and `HipStr` sources
  are unchanged (#251).
- `smear-compiler`!: an extension of an introspection type adds directives and nothing else, which
  is a verdict change of a published crate. A document that extends one of the eight
  `__`-prefixed introspection types with a field, an `implements` entry or an enum value built in
  0.0.1, and is refused now as the new
  `SchemaErrorKind::IntrospectionTypeExtension`, at the type the extension names, code
  `smear::schema::introspection-type-extension`. The refused extension contributes nothing, its
  directives included. An extension that adds directives alone still builds.
- `smear-compiler`: `SchemaErrorKind::UnreadableText` is no longer reachable from
  a parsed document. The kind is kept.
- Builds on tokora, which the workspace depends on by git, on its `main` branch (tokora#384, #388,
  #389, #390, #393, #394 and #399 merged there), until tokora 0.14.0 is published. Paths through the
  `smear::lexer::tokora` re-export follow the layout tokora adopted in 0.12. Supersedes #235.
- `smear-parser`!: the token-extent span vocabulary leaves `combinator`: `extent_start`,
  `extent_end`, `extent_since`, `TokenSpanned` and `TokenSpannedExt`. tokora 0.13.2's trimmed
  spans give the same answers, and the parsers now use them: `ParseInput::spanned_trimmed` for
  `.token_spanned()`, `InputRef::cursor_trimmed` and `InputRef::span_since_trimmed` for the start
  and the span, and `InputRef::span().end()` for `extent_end`. Every span the parsers report is
  unchanged. The workspace depends on tokora by git, on its `main` branch, until 0.14.0.
- **Diagnostics follow tokora 0.13: label and help text is borrowed from the
  diagnostic.** `Diagnose::label` on every smear error type returns
  `Option<Label<'_>>`; `primary_label` and `help` are unchanged in what they
  return, and no smear diagnostic composes a label or help text yet. A caller
  that named the type `Label` writes `Label<'_>`.
- `smear-compiler`: `Rule::NoSchemaIntrospection`, an opt-in policy rule that
  refuses every `__schema` and `__type` field selection an operation reaches,
  at the field's name. It is the policy graphql-js ships as
  `NoSchemaIntrospectionCustomRule`, matched by name rather than by resolved
  type. It is outside `RuleSet::ALL`, so `validate_executable` still accepts
  introspection; opt in with `RuleSet::ALL.with(Rule::NoSchemaIntrospection)`.
  `__typename` is never refused. Code
  `smear::validation::no-schema-introspection`.
- `smear-lexer`: a backslash that no character follows in an inline string
  literal is refused as `StringError::IncompleteEscape`, at the backslash's
  byte, instead of the positionless `StringError::Other("unknown")`: the input
  ends right after it, or, in a byte source, the bytes after it are not
  well-formed UTF-8.
- `smear-compiler`!: the diagnostic contract is tokora's. `smear_compiler::schema::diagnostic`,
  and through it `smear::diagnostic`, re-exports `tokora::diagnostic`'s `Diagnose`,
  `DiagnoseExt`, `Code`, `Severity`, `Location`, `Label`, `PathSegment`, `Labels`
  and `PathSegments` instead of declaring copies of them, so `SchemaError`, the
  introspection door's `ResponseError` and `DiagnosticDisplay` implement
  `tokora::diagnostic::Diagnose` and painty's `tokora` adapter renders them.
  Paths, names and method signatures are unchanged. What changed for a caller:
  each item is now tokora's own rather than a structurally identical twin, so a
  type that implemented both `Diagnose` traits now implements one trait twice;
  `Labels` and `PathSegments` no longer implement `ExactSizeIterator` (count them
  with `count()`, not `len()`), report a `size_hint` lower bound of `0`, and stop
  for good at the first index whose accessor answers `None` before the count is
  reached; and `Severity` implements `From<tokora::emitter::Severity>`.
- `smear-compiler`: a draft §5 diagnostic's message no longer ends in its byte
  range. `DiagnosticDisplay`'s `Display` wrote the sentence followed by
  ` (start..end)`; it now writes the sentence alone, so a renderer that draws the
  position from the contract does not print it twice. The position is where it
  already was: `Diagnose::primary()` and the labels, and `Diagnostic::span()` and
  `related_span()`.
- `graphql-proto`: a request error result carries the driver's own request
  errors — the syntax errors, validation failures and variable coercion
  failures raised where no executor exists. `RequestError` is one entry, with
  its message, its §7.1.6 `locations` as spans and its own `extensions`, built
  with `RequestError::new` or from any `Diagnose` with
  `RequestError::from_diagnose`, which takes the diagnostic's rendering as the
  message and its primary and label spans as the `locations`.
  `RequestErrorResult::from_driver` and `RequestErrorResult::push` list them; a
  refused entry comes back in a `RefusedEntry`, naming its
  `RequestErrorCeiling`. Three new `Limits` ceilings bound them:
  `max_request_errors` (128), `max_request_error_message_bytes` (4096) and
  `max_request_error_locations` (64).
- `graphql-proto`: `RequestErrorResult::errors` yields a `RequestErrorEntry`,
  which is the executor's refusal or the driver's entry, rather than a
  `StartError`, and `RequestErrorResult::error` returns `Option<StartError>`,
  `None` for a result built from the driver's entries. Both break code that
  reads them.
- `graphql-proto`!: `Limits`'s fields are no longer public. Build one with
  `Limits::new()` or `Limits::default()` and the `with_*` methods, one per
  ceiling, and read a ceiling with the getter of the same name; a struct
  literal, `..Limits::default()` included, and a field read no longer compile.
  Adding a ceiling is therefore no longer a breaking change.
- `smear`: `json::write_request_error_result` and
  `json::write_request_error_result_with` take the request's `document: &str`,
  as `write_response` does, and write each driver entry's `locations`, resolved
  against it, and its `extensions`. The new parameter breaks every existing
  call.
- `smear-lexer`!: `SyntaxErrorKind`, one fieldless kind for every draft §2
  refusal the lexer or the parser reports, in both dialects, with a code in the
  new `smear::syntax` family (23 of them), a lowercase message, an optional help
  line and `Severity::Error`. It is re-exported at the crate root and through
  `smear::lexer`. Each dialect's `LexerError` implements `Display`,
  `core::error::Error` and tokora's `Diagnose`: the code is its kind's, the
  primary location is its own span, and the message names no position. A
  `State` refusal — a tripped nesting or token ceiling — reports
  `smear::syntax::resource-limit`. `LexerErrorData`, `LexerError` and every
  nested string, Unicode-escape and number error gain `kind()`. Each dialect's
  `LexerErrorData` gains `NotOneToken(&'static str)`: what a whole-slice door
  (`identifier`, `int_literal` and `float_literal`, and GraphQLx's `identifier`
  and its `LitInt` and `LitFloat` `TryFrom<&str>`) answers when the slice is not
  exactly one token of the kind it asked for, rendered "not exactly one name",
  "… integer" or "… float" and reported as `smear::syntax::unexpected-token`.
  Those doors answered `UnexpectedLexeme` over the slice, which is now only the
  scanner's refused character.
- `smear-lexer`!: token kinds render as a diagnostic names them: punctuation in
  backticks and every class as a bare noun. GraphQL's `SyntacticTokenKind` and
  `LosslessTokenKind` render `name` and `integer` where they rendered
  `identifier` and `int`, and `` `{` `` where they rendered `{`; GraphQLx's
  rendered their `Debug` names. `FloatHint::Exponent` and
  `HexFloatHint::Exponent` render the exponent hint they carry instead of the
  literal text `_0`.
- `smear-parser`!: a syntax error answers the diagnostic contract. Each
  dialect's `Error` implements `Display`, `core::error::Error` and `Diagnose`,
  and `Error::kind` and `ErrorData::kind` name its `SyntaxErrorKind`. The
  syntactic `From<LexerErrors>` keeps the first lexer error's kind as the new
  `ErrorData::Lexical(SyntaxErrorKind)`, at that error's span, where every
  lexical refusal used to become `ErrorData::Other("lexer error")`; an empty
  batch still does, and a `State` refusal is still `TerminalEndOfInput`. A match
  on `Other("lexer error")` stops matching.
- `smear-parser`!: the fourteen GraphQL `ErrorData` variants no parse produced
  are removed — `InvalidEnumValue`, `InvalidBooleanValue`, `InvalidNullValue`,
  `InvalidFragmentName`, `UnexpectedKeyword`, `UnexpectedEndOfVariableValue`,
  `UnknownDirectiveLocation`, `UnknownOperationType` and the six
  `UnexpectedEndOf…Extension` variants — with their constructors and the types
  only they used: `UnexpectedKeyword`, `VariableValueHint` and the six
  `…ExtensionHint` enums. GraphQLx's `ErrorData::UnexpectedEnd` and
  `Error::unexpected_end` are removed for the same reason.
- `smear-parser`!: `Expectation`, in both dialects, implements `Display` and
  gains `Production(&'static str)` and `Unspecified`. A production description
  such as "a type definition" is a `Production` where it was a `Keyword`, which
  now carries real keywords only. An absent or multi-kind expected set from
  tokora maps to `Unspecified` where it mapped to `Name`, and so does GraphQLx's
  genuine end of input where it named `InputValue`; a message then has no
  "expected …" clause.
- `smear-lexer`!: fifteen public error enums are now `#[non_exhaustive]`:
  `StringError`, `UnicodeError`, `FixedUnicodeEscapeError`,
  `BracedUnicodeEscapeError` and `StringValueError`; in `graphql`,
  `LexerErrorData`, `FloatError` and `DecimalError`; in `graphqlx`,
  `LexerErrorData`, `FloatError`, `HexFloatError`, `DecimalError`, `HexError`,
  `OctalError` and `BinaryError`. A `match` on one of them outside `smear-lexer`
  needs a wildcard arm. Adding a refusal variant is no longer a breaking change.
  Two closed sets stay exhaustive. One is `InvalidUnicodeScalarKind`: a value
  that is not a Unicode scalar is a surrogate or lies above `0x10_FFFF`, and the
  Unicode Standard fixes both ranges. The other is `LengthError`: converting a
  list to one error fails only when the list holds none or more than one.
- `smear-parser`!: GraphQLx's `Unclosed` is now `#[non_exhaustive]`. A `match`
  on it outside `smear-parser` needs a wildcard arm. Adding a delimiter kind is
  no longer a breaking change. GraphQL's `Unclosed` stays exhaustive: its three
  delimiter pairs are the specification's.
- `smear`!: `json::Error` is now `#[non_exhaustive]`. A `match` on it outside
  `smear` needs a wildcard arm. Adding a refusal variant is no longer a breaking
  change.
- `smear-lexer`: a GraphQLx radix prefix with no digit, `0x`, `0o` or `0b`,
  refuses as an incomplete number wherever it stands: `HexError::UnexpectedEnd`,
  `OctalError::UnexpectedEnd` or `BinaryError::UnexpectedEnd` at the prefix's
  span, as at the end of input. Before a delimiter, as in `0x)`, it produced an
  empty error batch, which the syntactic parser reported as
  `Other("lexer error")` at `0..0`.
- `smear-lexer`: a braced Unicode escape whose brace is closed but whose content
  is not hex, such as `\u{G}` or `\u{12G4}`, refuses as
  `BracedUnicodeEscapeError::InvalidSequence` over the whole escape in a text
  source too, where it refused as `Unclosed`. The search for the brace stops at
  the string's closing quote, at a line break and at the next escape, any of
  which leaves the escape `Unclosed`, so in a byte source it no longer runs past
  the string to a `}` later in the document. A `\u{` followed directly by a
  quote, a backslash or a line break no longer swallows it.
- `smear-compiler`!: the default root operation type names `Query`, `Mutation`
  and `Subscription` apply only when the document has no `schema` definition
  (draft §3.3.1). Beside a `schema` definition, an object type of a default name
  that the definition does not list is an ordinary type: `schema { query: Query }`
  beside `type Mutation` has no mutation root, as in the draft's Example 42, where
  `Mutation` used to become one. An `extend schema` is not a definition, so a
  document with one and no `schema` definition still takes the defaults.
- `smear-compiler`: an `extend schema` with no schema to extend is refused as
  `SchemaErrorKind::SchemaExtensionWithoutSchema`, at the extension (draft
  §3.3.2: "The Schema must already be defined"). Omitting the `schema`
  definition still defines a schema when there is an object type named `Query`
  (Example 41), and an extension may extend that one. The presumed default roots
  are now in place before any extension is applied, so an `extend schema` that
  provides one of them again is `DuplicateRootOperationType`, as it is against a
  written definition's root. Code `smear::schema::schema-extension-without-schema`.
- `smear-compiler`: the input-object cycle rule is the draft's
  `InputObjectHasUnbreakableCycle` (§3.10), which a `@oneOf` input object can
  hold closed: it is given exactly one field, so it breaks a cycle only through
  a field that can be given a finite value. A cycle a OneOf input object holds
  closed is refused as `SchemaErrorKind::CircularOneOfInputField`, at the field
  that closes it, as in the draft's Counter Example 86;
  `input Filter @oneOf { not: Filter, eq: String }` still builds. A cycle through
  a OneOf input object that has such a field is no longer refused as
  `CircularNonNullInputField`. Code `smear::schema::circular-one-of-input-field`.
- `smear-compiler`: a constant value offered to a `@oneOf` input object must hold
  exactly one entry, and not a `null` one (draft §3.10.1). A default value or a
  directive argument whose literal gives a OneOf input object no field, two
  fields or one `null` field, at any depth of lists and input objects, is refused
  as `InvalidDefaultValue` or `InvalidDirectiveArgumentValue`, at the literal or
  at the `null`.
- `smear-compiler`: `@specifiedBy` on a built-in scalar is refused as
  `SchemaErrorKind::SpecifiedByOnBuiltInScalar`, at the directive, whether a
  definition that spells the scalar out applies it or an `extend scalar` does
  (draft §3.13.4: it "must not appear on built-in scalar types"). graphql-js
  accepts it and discards it. `Schema::from_introspection` refuses a response
  that gives a built-in scalar a `specifiedByURL` the same way, because the door
  writes it out as the directive. Code
  `smear::schema::specified-by-on-built-in-scalar`.
- `smear-compiler`: a related position carries its own document, which
  `SchemaError::related_document` returns and the related label is rendered in.
  A duplicate across the builder's documents points at the first definition in
  the document it was read from, rather than at the same range of the
  duplicate's document, and `MissingQueryRootOperationType` is reported in the
  `schema` definition's document rather than in document 0. A related position
  inside a built-in definition is no longer reported, since no document the
  caller supplied holds it: `extend type Int { f: Int }` is refused with no label.
- `smear-lexer`!: `DIRECTIVE_DEFINITION` is a contextual keyword in both
  dialects, the twentieth `DirectiveLocation` of draft §3.13. Each dialect's
  `ContextualKeyword` gains `DirectiveDefinitionLocation`, after
  `InputFieldDefinitionLocation` (and, in GraphQLx, before `Import`), and
  `keywords::DirectiveDefinitionLocation` is its keyword token. An exhaustive
  match on either `ContextualKeyword` needs the new arm.
- `smear-parser`!: a directive definition takes directives and a directive is
  extended with `extend directive`, in both dialects (draft §3.13 and §3.13.6).
  `DirectiveDefinition` gains a `Directives` type parameter after `Arguments`:
  `DirectiveDefinition::new` takes the definition's directives after its
  arguments definition, `directives()` returns them, both dialects'
  `DirectiveDefinition` aliases bind `ConstDirectives`, and both parsers read
  `Directives[Const]?` after the arguments and before `repeatable`.
  `DirectiveExtension` is `extend directive @Name Directives[Const]`, whose
  directives are mandatory; GraphQL's alias names the directive with a `Name`
  and GraphQLx's with an `ExtensionName`, and each dialect has a
  `directive_extension` production and `DirectiveExtension::graphql` or
  `::graphqlx`. `TypeSystemExtension` is now
  `TypeSystemExtension<TypeExtension, DirectiveExtension, SchemaExtension>`
  with a `Directive` variant, and both dialects' aliases follow; an exhaustive
  match needs the new arm. `TypeSystemDirectiveLocation::DirectiveDefinition`
  is the `DIRECTIVE_DEFINITION` location. In the lossless layer each dialect's
  `SyntaxKind` gains `DirectiveExtension` (GraphQL's after `SchemaExtension`,
  GraphQLx's after `InputObjectTypeExtension`), which moves the raw value of
  every later kind by one; the typed layer adds the `DirectiveExtension`
  wrapper, `DirectiveDefinition::directives` and `directive_extensions` on both
  document roots, and both projections build the new AST.
- `smear-compiler`!: `Schema::build` reads the directives on a directive
  definition and `extend directive` (draft §3.13 and §3.13.6).
  `DirectiveLocation` gains `DirectiveDefinition`, the `DIRECTIVE_DEFINITION`
  location, which `DirectiveLocation::from_name` resolves, and
  `DirectiveLocation::ALL` becomes `[DirectiveLocation; 20]`; an exhaustive
  match needs the new arm. A directive written on a directive definition, or
  provided by an `extend directive`, is checked at `DIRECTIVE_DEFINITION` like
  any other usage, and a definition and its extensions are one location, so a
  non-repeatable directive applied by both is `DuplicateDirectiveUse`. An
  `extend directive` of a directive no document defines is
  `UndefinedExtensionTarget`. A directive that reaches itself through the
  directives on its definition or its extensions, directly or through other
  directives and types, is `SelfReferentialDirective`.
- `smear-compiler`!: the meta-schema and the specified `@deprecated` follow the
  draft (§3.13.3 and §4.2). `@deprecated(reason: String! = "No longer supported")`
  may also stand on a directive definition, and `@deprecated(reason: null)` is
  refused as `InvalidDirectiveArgumentValue` where it built as deprecated with no
  reason. `__DirectiveLocation` gains `DIRECTIVE_DEFINITION`. `__Directive` lists
  its fields in the draft's order — `name`, `description`, `isRepeatable`,
  `locations`, `args`, then the new `isDeprecated` and `deprecationReason` — and
  `__Schema.directives` takes `includeDeprecated`. Every `includeDeprecated` is
  `Boolean! = false`, so `includeDeprecated: null` no longer validates. A
  directive definition or an `extend directive` carrying `@deprecated` deprecates
  the directive: `DirectiveMeta::new` takes its `Deprecation` as a second
  argument, and `DirectiveMeta::deprecation` returns it.
  `Schema::from_introspection` reads a directive's `isDeprecated` and
  `deprecationReason` and writes them back as the `@deprecated` on its
  definition, and accepts an `includeDeprecated` typed `Boolean`, as the October
  2021 specification and graphql-js 16 type it, beside the draft's `Boolean!`;
  it refuses an explicit `null` for any `isDeprecated`, on a field, an input
  value, an enum value or a directive (draft §4 types all four `Boolean!`), as
  `MalformedResponse` where it read as unwritten, while an omitted
  `isDeprecated` still falls back to the reason as graphql-js reads it, and a
  deprecated element whose `deprecationReason` the response omits is written as
  a bare `@deprecated`, so the definition's default reason applies, where a
  `null` one is refused. A bare `@deprecated` now takes its reason from the
  effective definition's default (a replacement's own string or `null`), where
  it always read "No longer supported", so the door's omitted reasons resolve
  the same way.
- `graphql-proto`: introspection answers `__Directive.isDeprecated` and
  `deprecationReason`, and `__Schema.directives` leaves a deprecated directive
  out unless `includeDeprecated` is `true`. `includeDeprecated: null`, written or
  as a variable's value, is draft §6.4.1's `Kind::ArgumentNull` field error where
  it read as `false`, and the error is raised on every `__Type`, including the
  kinds that have no such list and the `LIST` and `NON_NULL` wrapper types.
- The introspection parity oracle compares the executor's answers with graphql-js
  17.1.0's instead of 16.11.0's, directive deprecation included, and its eight
  recorded differences are redrawn for that release.
- All five crates gain an `alloc` feature beside `std`, and the two are
  independent tiers: `std` does not imply `alloc`, and the allocating API exists
  when either is on. Every combination is a valid build: neither, the core tier;
  `alloc` alone; `std` alone, the default; and both. With neither, a crate
  compiles in every feature combination and exports only what needs no
  allocation: in `smear-lexer`, `hints`, `keywords` (with `keyword!`), `limits`
  and `punctuator`; in `smear-parser`, `combinator` (with
  `typed_keyword_atom!`); in `smear-compiler`, `schema::diagnostic` and
  `schema::builtin`, which `graphql` also re-exports through its `schema`; and
  `graphql-proto` exports nothing. `smear` exposes the same items through
  `smear::lexer`, `smear::parser`, `smear::diagnostic` and
  `smear::validator::schema`. Each
  crate's `__features` gains `ALLOC`, which `smear` asserts equal to every
  member's. The workspace no longer pins tokora's `alloc`: each crate's `alloc`
  forwards `tokora/alloc`.
- All five crates!: a build with `default-features = false` no longer includes
  the allocating API: the dialect lexers and parsers, the schema
  representation and builder, the validator, the executor and `smear::json`. A
  capability feature (`graphql`, `graphqlx`, `parser`, `validator`, `proto`,
  `introspection`, …) never switches a tier on, so such a consumer names `std`
  or `alloc` itself; with neither the build compiles and lacks those items.
- `smear`!, `smear-lexer` and `smear-parser`!: a feature
  that enables an optional dependency implies no tier. `bytes_1` and `hipstr_0_8`
  do not imply `alloc`, although each of those crates
  links `alloc` itself, and `rowan_0_17` no longer implies `std`. So a
  `default-features = false` consumer names `std` or `alloc` beside a source
  feature, and `std` beside `rowan_0_17`: the lossless tower is gated on `std`.
- `smear`! and `smear-compiler`!: the `introspection` feature no longer implies
  `std`. The draft §4 reader is `core` and `alloc` only, so it needs `std` or
  `alloc`, neither of which `introspection` implies.
- `graphql-proto` and `smear`: `StartError`, `SetExtensionsError`,
  `UnattachedExtensions`, `Full`, `TooLarge`, `RequestErrorCeiling`,
  `RefusedEntry`, `SourceEventError` and `json::Error` implement
  `core::error::Error` in every configuration, where they implemented
  `std::error::Error` only with `std`.
- `smear-parser`!: GraphQLx drops its collection type syntax and respells its
  collection literals. `<T>` and `<K => V>` no longer parse as types: a `<`
  only follows a path, as its type arguments, so a set or a map is an ordinary
  generic scalar (`HashSet<T>`, `HashMap<K, V>`). The literals are `set!{…}`
  and `map!{…}`: `set` and `map` open one only when the next significant token
  is `!`, a `{` must follow the `!`, and trivia may stand between the three.
  Anywhere else they are the enum value or path they always were, so
  `[set {a: 1}]` is now the enum value `set` followed by an object, as in
  GraphQL. The AST `Type` loses its `Set` and `Map` variants, and the
  `SetType` and `MapType` carriers go with them. The standalone `set_value`,
  `map_value` and their const twins report `Expectation::Bang` where the `!` is
  missing. In the lossless layer `SyntaxKind` loses `SetType` and `MapType`,
  which moves the raw value of every later kind by two; their typed wrappers go,
  and with them every `set_type`, `map_type`, `set_types` and `map_types`
  getter. `SetValue` and `MapValue` keep their kinds and hold the `!` as a
  token between the keyword and the `{`.
- `smear-parser`: under a recovering emitter, an inline fragment whose `{` is
  missing is refused at the token standing in its place, in both GraphQL and
  GraphQLx, with the expected-`{` error the fail-fast emitter already raised
  there. The brace delimiter reported the missing opener and then read members,
  so `{ ... on Q ... on Q … }` recursed once per fragment with one brace open
  for the nesting limit to count, and a long enough chain overflowed the native
  stack. Parses under the `Fatal` emitter the shipped entry points use are
  unchanged.
- `smear-lexer`! and `smear-parser`!: a GraphQLx path takes a root, and no path
  starts with `::`. Both GraphQLx lexers gain three punctuators, `~` (`Tilde`),
  `..` (`DotDot`) and `^` (`Caret`), after `PathSeparator` in the token and
  token-kind enums, which moves the raw value of every later
  `LosslessTokenKind` by three. `..` is taken by longest match after `...`, so
  `....` is `...` then a stray `.`, `.....` is `...` then `..`, and a lone `.`
  is the only unterminated spread left. A path is `PathRoot? Name (:: Name)*`:
  `~::` roots it at the own package, `^::` at a dependency its first segment
  names, and `..::`, once per level, at the parent module, with trivia allowed
  between a root's tokens. The leading `::` of a fully qualified path is gone:
  a `::` where a path begins is refused, and the syntactic refusal is the new
  `ErrorData::LeadingPathSeparator`, of the new
  `SyntaxErrorKind::LeadingPathSeparator` (`smear::syntax::leading-path-separator`),
  whose help says that a dependency path starts with `^::`. Every path position
  — a type, a value, a directive name, an `implements` entry or union member,
  an extension's target, a root operation type, a `where` predicate and its
  bounds, a type condition, a spread's target — opens on a name or a root's
  sigil and no longer on `::`, so `[^::a::B, ^::c::D]` and
  `IndexMap<string, ^::geo::Point>` hold two members each where a leading `::`
  joined them into one. A `where` clause continues on a name followed by `:`,
  `::` or `<`, or on a root's sigil followed by `::`. The AST `Path` trades
  `fully_qualified: bool` for `root: PathRoot`, an enum of `Relative`,
  `Package(Span)`, `Dependency(Span)` and `Parent { span, count }` re-exported
  from `graphqlx::ast`: `Path::new` takes the root before the segments,
  `root()` replaces `is_fully_qualified()`, `IntoComponents` yields
  `(Span, PathRoot<Span>, Container)`, and a path's span starts at its root. The
  reserved first segments — `true`, `false` and `null` of an enum value, `on`
  of a spread's target — are reserved in a relative path only. In the lossless
  layer a root's tokens are the leading children of its `Path` node, the typed
  `Path` gains `tilde_token`, `caret_token` and `dot_dot_tokens`, and
  `SyntaxKind` gains the images `Tilde`, `DotDot` and `Caret` after
  `PathSeparator`, which moves the raw value of every later kind by three.
  `smear_lexer::punctuator` gains `Tilde` and `Caret`, and `smear-parser`'s
  `combinator` gains `tilde`, `try_tilde`, `caret` and `try_caret`. The
  syntactic `path`, `try_path`, `Path::graphqlx` and `Path::try_graphqlx`
  require the dialect error conversion every other path production already
  required.
- `smear-lexer`! and `smear-parser`!: GraphQLx's `import … from` becomes `use`,
  a tree of paths, and `use` and `mod` are its keywords. `ContextualKeyword::Use`
  and `::Mod` take the places of `Import` and `From`, so the list stays at 45 and
  only those two discriminants change meaning, and
  `smear_lexer::keywords::{Import, From}` become `{Use, Mod}`. `mod` opens an
  inline module, in the entry below. A `use` item is
  `use UseTree`, and a tree is a path with an optional `as Name`, or a scope
  followed by a glob `*` or by a group `{ UseTree+ }`; the scope is a bare root
  (`~::`, `^::` or `..::`), a path and its `::`, or an inline string source with
  the names after it and a `::`. One token decides at every step, a tree ends at
  the first token that cannot continue it, `as` after a complete path is always
  the keyword, a group's trees start with a name, and no description may
  precede the item. A `use` item stands anywhere among a document's entries, in
  all three document kinds, before or after a definition. Every form `import`
  accepted, and its spelling now:

  | before | after |
  |---|---|
  | `import * from "m"` | `use "m"::*` |
  | `import * as ns from "m"` | `use "m" as ns` |
  | `import * as a::b from "m"` | `use "m" as b`: an alias is one name |
  | `import { A } from "m"` | `use "m"::{A}`, or `use "m"::A` |
  | `import { A, B } from "m"` | `use "m"::{A, B}` |
  | `import { A as B } from "m"` | `use "m"::{A as B}` |
  | `import { A as ns::B } from "m"` | `use "m"::{A as B}`: an alias is one name |
  | `import { * } from "m"` | `use "m"::*` |
  | `import { * as ns } from "m"` | `use "m" as ns` |
  | `import { A, * as ns } from "m"` | two items, `use "m"::{A}` and `use "m" as ns`: a bare `*` is no tree |

  In the AST, `UseDefinition { span, tree }` and `UseTree { span, prefix, kind }`
  replace `ImportDefinition`, `ImportClause`, `ImportList`, `ImportMember`,
  `NamedSpecifier` and `WildcardSpecifier`. `UsePrefix` is `Root(PathRoot)`,
  `Path(Path)` or `Source { source, segments }`, and `UseTreeKind` is
  `Simple { alias }`, `Glob` or `Group(Nested<UseTree>)`; both are
  `#[non_exhaustive]`, `UseTree::new` takes `Leaf` names and spans, and a tree
  is released by a loop, as a selection set is. The document entries
  `ImportOrTypeSystemDefinitionOrExtension`, `ImportOrExecutableDefinition` and
  `ImportOrDefinitionOrExtension` become `TypeSystemItem` (`#[non_exhaustive]`),
  `UseOrExecutableDefinition` and `DocumentItem`, each with a `Use` variant, and
  their dispatchers `type_system_item`, `use_or_executable_definition` and
  `document_item`; the productions are `syntactic::use_tree::{use_tree,
  use_definition}`. `Expectation` trades `Import`, `From`, `ImportClause` and
  `ImportMember` for `Use`, `UseTree`, `NameGlobOrGroup`, `Tilde`, `DotDot` and
  `Caret`, and `As` now names the alias's keyword. In the lossless layer
  `SyntaxKind`'s `ImportDefinition` (96) and `ImportList` (97) become
  `UseDefinition` and `UseTree` in place, and `NamedSpecifier` and
  `WildcardSpecifier` go, which moves the raw value of every later kind down by
  two: `DefinitionTypeParam` is 98 where it was 100, and `Root` is 112 where it
  was 114. The typed `UseDefinition` and `UseTree` replace the four import
  wrappers, every document root's `import_definitions` is `use_definitions`, and
  the lossless module is `use_tree`.
- `smear-parser`!: GraphQLx gains inline modules, `implements` on scalars,
  enums, unions and input objects, and `where` on a scalar definition.
  `Description? mod Name
  { ModItem* }` is an entry of a type-system document and of a mixed document,
  and an item of another module's body. A body holds `use` items, modules,
  type-system definitions and extensions, and may be empty; an operation or a
  fragment in one is a syntax error. An executable document has no `mod`
  entry: the syntactic parser refuses one, and the lossless parser reports one
  and still builds it, which its projection refuses. Every body's `{` is a
  counted delimiter, so the nesting limit bounds how deep modules nest. In the
  AST, `ModDefinition { span, description, name, items }` is new in
  `graphqlx::ast`, with a public `ModDefinition::new`, and a deep module is
  released by a loop, as a selection set is. `TypeSystemItem` and
  `DocumentItem` gain a `Mod` variant, and `ModDefinition::items` holds
  `TypeSystemItem`s, so a consumer whose wildcard arm stood for "nothing else"
  now receives modules there and adds a `Mod` arm to read them;
  `UseOrExecutableDefinition` is unchanged. `syntactic::definition::mod_definition`
  and `ModDefinition::graphqlx` parse one module, and `Expectation` gains `Mod`.
  In the lossless layer `SyntaxKind` gains `ModDefinition` (98) after
  `UseTree`, which moves the raw value of every later kind up by one:
  `DefinitionTypeParam` is 99 and `Root` is 113. A module's description,
  braces and items are its own children, the typed `ModDefinition` reads its
  description, its `mod` and name tokens and one iterator per item kind, and
  the typed `Document` and `TypeSystemDocument` gain `mod_definitions`.
  A scalar, enum, union or input object definition or extension takes an
  `implements` clause after its name and generics and before its directives,
  and an extension of one must still add something, an `implements` clause
  counting; an empty one's refusal names `implements` among what it expected.
  In the AST the eight `graphqlx::ast` aliases keep their names and stand for
  carriers of GraphQLx's own, each with an `implements` slot after the name and
  an `implements()` accessor, so each `new` takes the clause after the name;
  the carriers the GraphQL dialect binds do not change. The four
  extensions' payloads are GraphQLx's own too, under the names they had:
  `UnionTypeExtensionData`, `EnumTypeExtensionData` and
  `InputObjectTypeExtensionData` gain an `Implements(_)` variant, their
  `Directives` variant becomes `Directives { implements, directives }`, and
  their remaining variant gains `implements`. The scalar extension's payload is
  the new `ScalarTypeExtensionData`, `Implements(_)` or
  `Directives { implements, directives }`, so `ScalarTypeExtension::new` takes
  it in place of the directives and `directives()` answers an `Option`; a
  `match` on any of the four payloads needs the new arms. `ScalarTypeExtension`
  and `EnumTypeExtension` gain the `Ty` parameter the other aliases carry. In
  the lossless layer each of the eight nodes may hold an `ImplementInterfaces`
  child after its name, and their typed wrappers gain `implement_interfaces`.
  A scalar definition ends on an optional `where` clause after its directives,
  which forces nothing after it, as a directive definition's does; a scalar
  extension takes none. Its carrier gains a `where_clause` slot after the
  directives and a `where_clause()` accessor, so `ScalarTypeDefinition::new`
  takes the clause last, and the lossless node may hold a `WhereClause` child,
  read by the typed wrapper's `where_clause`.
- `smear-compiler`: `Analysis::type_ref_holders` answers the input objects a value of which can
  hold a `TypeRef`, every package's, in id order, each with the input field of that type a value
  reaches first: the graph `typeref-misuse` reads, so a backend that leaves such input objects out
  does not follow the types again with rules of its own. A call computes it; nothing is stored.

## [0.0.1] - 2026-10-30

- Coordinated the first `0.0.1` release of the six publishable crates:
  `smear-lexer`, `smear-parser`, `smear-schema`, `smear-compiler`,
  `graphql-proto`, and `smear`.
