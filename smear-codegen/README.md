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
