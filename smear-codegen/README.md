# smear-codegen

The shared Rust code generator for GraphQL and GraphQLx schemas.

It turns an `Analysis`, the answer of smear's analyzer, into one Rust source file of structs and
enums with [vitrina](https://crates.io/crates/vitrina)'s accessors. The base generates what every
downstream needs, and a downstream extends it through a trait whose default methods return editable
vitrina models. The base prints the models, once, at the end.

Its diagnostics are the `smear::codegen` family of codes, reported through smear's own diagnostics.

## Status

In progress, and `publish = false` for now. Part 1 builds the base: the `Generator` trait, the walk,
the Rust types, the items and the lowering of values, a `build.rs` helper, and the `codegen`
package that defines `@rust` and `@default`. Nothing here is released.

## Features

The crate declares no Cargo feature: every generation switch is a runtime option.

A graph that holds `smear` without its `analysis` feature beside this crate does not compile: turn
`smear/analysis` on. A `build.rs` user is not affected, since a build-dependency is resolved apart.

## Several trees and crates

A run takes a plan, which skips definitions, leaves fields out, and holds a definition as another
Rust type. A package whose Rust items another crate holds is stated in the options, and its items are
then named at their path and not written.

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
