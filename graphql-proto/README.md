# `graphql-proto`

[![Crates.io](https://img.shields.io/crates/v/graphql-proto.svg)](https://crates.io/crates/graphql-proto)
[![Documentation](https://docs.rs/graphql-proto/badge.svg)](https://docs.rs/graphql-proto)
[![License](https://img.shields.io/badge/License-Apache%202.0/MIT-blue.svg)](https://github.com/al8n/smear)

The GraphQL protocol machine, Sans-I/O.

Draft §6 execution as a state machine: it takes events as inputs and emits actions as outputs,
owning no I/O and no clock, and nothing it emits depends on randomness: an `extensions` map
hashes its keys at `RandomState`'s random seed with `std` and at a fixed, public seed without it,
and it iterates in insertion order whatever the seed. It says which field it needs and waits to be
told the answer.

It defines no value type. The driver keeps values in its own representation and answers structural
questions about them through the `Values` trait — the same choice `smear-lexer` makes about its
source, for the same reason: an owned enum would force an allocation per leaf and would make a
wasm or FFI handle second-class.

It depends on `smear-compiler` with **default features off** and no compiler feature, so reading a
schema at execution time does not put the front end in the graph.

## Feature flags

| Feature | Description | Default |
|---------|-------------|---------|
| `alloc` | The executor, the response tree, the request errors, the `Values` trait and the `json` writer, without the standard library. `std` gives the same API; with neither, the crate is `no_std` and exports nothing. Implied by no feature | |
| `std` | Standard library support, and with it the executor; it does not turn `alloc` on. Off, the crate is `no_std` | ✓ |
| `serde` | `Serialize` and `Deserialize` for `Limits`, so a deployment can read the executor's ceilings from its own configuration; a field the input leaves out takes its default. Implies no tier | |

`serde` is the one feature beside the tiers and it implies neither, so a `default-features = false`
consumer names `std` or `alloc` itself.

## Part of the Smear Ecosystem

- `smear-lexer` — lexical analysis
- `smear-parser` — parser combinators, ASTs and the lossless CST tower
- `smear-compiler` — the built-once schema, its §3 builder, §5 validation and the GraphQLx analyzer
- `graphql-proto` — the Sans-I/O protocol machine (this crate)
- `smear` — the umbrella that re-exports all of them, each behind a feature

A consumer of the umbrella reaches this crate as `smear::proto`.

## License

Licensed under either of:

- Apache License, Version 2.0 ([LICENSE-APACHE](http://www.apache.org/licenses/LICENSE-2.0))
- MIT license ([LICENSE-MIT](http://opensource.org/licenses/MIT))

at your option.

### Contribution

Unless you explicitly state otherwise, any contribution intentionally submitted for inclusion in the work by you, as defined in the Apache-2.0 license, shall be dual licensed as above, without any additional terms or conditions.
