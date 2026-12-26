# smear-codegen

The shared Rust code generator for GraphQL and GraphQLx schemas.

It turns an `Analysis`, the answer of smear's analyzer, into one Rust source file of structs and
enums with [vitrina](https://crates.io/crates/vitrina)'s accessors. The base generates what every
downstream needs, and a downstream extends it through a trait whose default methods return editable
vitrina models. The base prints the models, once, at the end.

Its diagnostics are the `smear::codegen` family of codes, reported through smear's own diagnostics.

## Status

In progress, and `publish = false` for now. It has the base: the `Generator` trait, the walk,
the Rust types, the items and the lowering of values, a `build.rs` helper, and the `codegen`
package that defines `@rust` and `@default`. Nothing here is released.

## Features

The crate declares no Cargo feature: every generation switch is a runtime option.

A graph that holds `smear` without its `validator` and `analysis` features beside this crate does
not compile: turn `smear/validator` and `smear/analysis` on. A `build.rs` user is not affected,
since a build-dependency is resolved apart.

## Interfaces

An interface is a trait whose getters lend what its fields hold, implemented by each object that lists
it. Beside `Node` stand `NodeExt` and the enum `NodeValue`, which a field typed by the interface holds.
A marker is an empty trait, with an impl for each type that lists it, and for each list of arguments
when it has type parameters. An interface with type parameters
is a generic trait, and a bound on a type parameter is a bound of the Rust item. Each closed
instantiation has a value enum of its own: a field typed by `Edge<User>` holds an `EdgeUserValue`. One
that names a type parameter has none, nor has an interface that a generic object implements.

## Arguments

`CodegenOptions::with_arguments` writes a struct for the arguments of each field that has some, for a
server's resolvers and a client alike: `User.orders(first: Int! = 10)` has `UserOrdersArgs`, behind the
items of `User`. It is built as an input object of those fields is, with the schema's defaults in `new`.
The name is the type's, the field's, by `@rust(name:)` where it has one, and `Args`, or the suffix of
`ArgumentOptions::with_suffix`.

Each object and each interface has its own for a field that both declare: an object may add arguments and
state other defaults. A field that the run's plan leaves out has one too, since a resolver answers it. A
type that the run does not write has none.

`@rust` stands on an argument as on an input field, with `name`, `item`, `default` and `presence`. The
hooks of a generator are `arguments` and `argument`, apart from `object` and `field`. A plugin reads the
structs with `PluginCx::arguments`, and `Plugin::needs_arguments` turns them on by itself.

An argument that names a type parameter of the type is `smear::codegen::unsupported` in this release.

## Generics

A type parameter that its definition reads only as `T!` is the non-null type itself: the schema's
`Conn<User>` is `Conn<User>` in Rust. One it reads as it stands takes `Option<User>`, and one it reads
both ways takes `Option<User>` too, under the bound `vitrina::Nullness<Scope>`.

## Unions

A union is an enum with a newtype variant for each member, in order: `union SearchResult = User | Repo`
is `enum SearchResult { User(User), Repo(Repo) }`. The variant of `Page<User>` is `PageUser`, and that of
`[Int!]` is `IntList`. A default of a union is the variant of the member it is of.

## Type aliases

A type alias is a Rust alias of the same name, `type Ids = Vec<Utf8Bytes>` for `type Ids = [id!]`. The
generated items write the type out. One that Rust cannot write is left out with a warning.

## Constants

A constant is a function, and a `const` item too where its value can be one: `const LIMIT: Int = 10` is
`LIMIT` and `limit()`. Clippy's `borrow_interior_mutable_const` may speak where you borrow a constant of
a packvec handle; copying it first, `let region = REGION;`, is the way.

## Defaults of a field in GraphQL's syntax

GraphQL has no `limit: Int! = 10` on a field of an object. A schema written in it says the same with the
base's directive, `limit: Int! @default(value: 10)`, which the analysis reads as it reads `= 10`: any
value that may stand there may stand in the directive. `BaseNames::with_default_directive` renames it,
and `CodegenOptions::with_default_directive_read(false)` turns it off, which makes each `@default`
an error. A build that does not go through `build::Schema` names the directive to the analysis itself,
with `Package::with_default_directive`.

## Several trees and crates

A run takes a plan, which skips definitions, leaves fields out, and holds a definition as another
Rust type. A package whose Rust items another crate holds is stated in the options, and its items are
then named at their path and not written.

One build can write several trees of one schema, `build::write_runs`, and a later run finds in an
earlier one the items that both would write alike.

An interface with fields stands in one tree with every type that implements it, since its impls read
private fields: a run finds the whole of it in another tree, or writes its own. An object that is found
alone does not implement this tree's interface, which is a warning. An interface that another crate holds
is not named in this release. A marker may stand apart from the types that list it.

Plugins run beside the one generator that decides the layout: each reads the items the file holds,
and adds items of its own.

## Registering from Rust

A library that builds on the generator brings its scalars and routes without a line in any schema:

```rust,ignore
let options = CodegenOptions::new();
let query = Downstream::new("query", &options)
  .with_scalar(Scalar::new("Money", "rust_decimal::Decimal", Tier::Alloc).with_literal("query::money"))
  .with_route("^::alloc::string", "String");
let generator = Base::new(options);
let downstreams = [&query];
let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
```

A schema then writes `use ^::query::Money`, or `^::query::Money`, and every `string` of the program
is a Rust `String`. What is registered is GraphQLx source, so a mistake in it has a file, a line and a
column. In the File form, which is GraphQL's, the definitions join the root package.

A library has no `Query` type, so it waives two codes: `missing-query-root-operation-type`, and, for
a route, which is an `extend schema`, `schema-extension-without-schema`.

## What a schema says about a Rust type

`@rust` on a scalar says what the generator should know about the Rust type its `@extern` names:

```graphqlx
scalar Url @extern(lang: "rust", type: "url::Url")
           @rust(view: "&str", via: "url::Url::as_str", literal: "crate::url")
```

- `view` and `via` are the type a field's getter answers and the function that makes it from the
  field, a `const fn` with `viaConst: true`. A generic scalar takes none.
- `copy: true` is a type that is `Copy`, and is read by value.
- `literal` is the type's constructor, a `fn(&str) -> T`, a `const fn` with `literalConst: true`. A
  default written as a literal of the scalar is a call of it. It returns the value or panics:
  without `literalConst` it panics when `new` runs. It is given one text, so `"1"` and `1` reach it
  alike: a string's own value, and anything else as it is written.
- `collection: true` is a `@map` or `@set` scalar whose Rust type implements vitrina's `Mapping` or
  `Set`.

A fact belongs to the Rust type, not to the scalar: it holds at every position that has the type,
and two scalars that say different things of one type are an error. Give each scalar a Rust type of
its own, a newtype, where they differ.

`CodegenOptions::with_type_facts` says the same from Rust, and two things no directive states: that
a type is `Default`, and an attribute for each field of it.

## Serde

`CodegenOptions::with_serde(Some(SerdeOptions::new()))` makes every item serde's `Serialize` and
`Deserialize`, in the JSON that GraphQL speaks: the schema's names, `null` for an absent value, and a
union of objects or an interface's value told by `__typename`. A union with an input object among its
members is the OneOf input object it stands for, one key and its value: `{"byName": {…}}`. A field of an input, or an argument, with a default in the schema
reads a missing value as it; a field of an object does not. A field with a default in the schema and
one of `@rust` reads as Rust's.

The including crate turns on serde's feature `derive`, packvec's `serde`, and vitrina's `serde_1`
for a `Presence` field.

What it does not do:

- `bytes` is written as packvec writes it, an array of numbers in JSON;
- an integer of 64 bits or more is a number, and a map is an object, where the lowered schema has a
  string and a list of entries;
- a 128-bit integer inside a union or an interface does not read back;
- a map keyed by an integer or a `bool`, inside a union or an interface, does not read back from
  JSON;
- a type of another crate that asks more of its argument than serde's traits, such as a map that
  hashes its key, does not compile under the bound: a hook writes the item's own;
- a union of a generic object's instantiations, of an object beside a scalar, an enum or a list, of
  scalars, enums and lists alone, or with a union among its members, is refused.

## Absent, null and a value

A nullable input field is an `Option`, which holds an absent field and a written null alike. With
`@rust(presence: true)`, on the field or on its input object, it is vitrina's `Presence`, which holds
the three apart:

```graphqlx
input UserPatch {
  bio: String @rust(presence: true)
}
```

On an input object the argument stands for each nullable field that has no default.

A tree that holds a `Presence` needs vitrina 0.1.3 at run time, and vitrina's feature `serde_1` when
its structs derive serde's traits. Each `Presence` field then carries serde's
`#[serde(default, skip_serializing_if = "::vitrina::Presence::is_absent")]`; under another
serializer's derive it carries none.

Under serde's derive alone, a nullable field with a default reads a missing key as `None`, and writes
`None` as `null`. A GraphQL executor fills the default in; the derive does not.

## Where an item came from

Each item made for a definition ends its docs with where the schema defines it, as in
``Defined at `schema.graphqlx:12:3`.`` (`CodegenOptions::with_defined_at`).

The build helper also writes `<file_name>.spans.json` beside the file
(`CodegenOptions::with_span_table`): for each item, field, variant and method, its lines, its bytes
and the schema position it came from. A `build.rs` cannot rewrite the messages rustc reports for the
crate that includes the file, so an error there names a line of the generated file, and the table
leads from it to the schema.

The table names the file it is of by length and hash, over the bytes on the disk. A generated file
that is checked in must keep its `\n` line ends: a checkout that turns them into `\r\n` makes
another file, which the table is not of. `*.rs text eol=lf` in `.gitattributes` holds them.

## Switches

Each is a runtime option of `CodegenOptions`, off unless set.

| Switch | What it adds | What it does not |
|---|---|---|
| `default_impls` | `impl Default`, by the schema's defaults: for a struct each of whose fields has one, its own or its type's, and for an enum, an interface's value enum and a union that write one; fields of such a type gain `clear_x`, `without_x` and `take_x` | no parameter fewer in `new`; no `Default` where a field's type has none in the schema or Rust cannot state it, nor where the derives hold it already; a scalar's Rust type keeps its own, which `clear_x` puts back |
| `schema_defaults` | `default_<field>()` for each default, and `DEFAULT_<FIELD>` when the value is `const`; `new` calls them | no constant for `@rust(default:)`, and nothing for a field written as a bare `T` |
| `display` | on each enum, `Display`, `FromStr`, `TryFrom<&str>` and `try_from_str` over the schema's value names, with `Parse<Enum>Error` | no trimming, no other case; nothing on a union's or a `@oneOf`'s enum |

## Including generated code

Include the generated file inside a module of its own with the allows below:

```rust,ignore
#[allow(
  dead_code,
  missing_docs,
  unused_qualifications,
  clippy::style,
  clippy::complexity,
  clippy::perf,
  clippy::pedantic,
  clippy::nursery
)]
mod schema {
  include!(concat!(env!("OUT_DIR"), "/schema.rs"));
}
```
