#![doc = include_str!("../README.md")]
#![cfg_attr(not(feature = "std"), no_std)]
#![cfg_attr(docsrs, feature(doc_cfg))]
#![cfg_attr(docsrs, allow(unused_attributes))]
#![deny(missing_docs)]

// THE ALIAS IS HERE FOR `json::materialized`, the one part of this crate's code that allocates.
// Every member carries its own alias, and an umbrella that forwards a `no_std` stack must not
// itself link `std`. The JSON writer brought the alias back while it was this crate's module,
// because its walks over attacker-shaped input run on the heap; the writer is `graphql-proto`'s
// now, and what is left here that allocates is the value walk's frame stack, a `Vec` whose reason
// is in `json::materialized`'s header.
//
// Gated on `alloc`, `proto` and `materialized-numbers` without `std`: with `std` the module's
// `std::` paths are the standard library's, and without the two features there is no module to
// need it. `#[cfg]`d rather than unconditional so that a lexer-only or parser-only build — neither
// of which has anything to allocate — still links neither `alloc` nor `std` through this file.
// Every member spells the alias the same way and for the same reason, and the `#[allow]` is the
// workspace-wide exception `unused_extern_crates = "deny"` requires: the users are feature-gated,
// so a configuration that compiles none of them would otherwise fail on the item itself.
#[cfg(all(
  not(feature = "std"),
  feature = "alloc",
  feature = "proto",
  feature = "materialized-numbers"
))]
#[allow(unused_extern_crates)]
extern crate alloc as std;

#[cfg(all(feature = "proto", feature = "materialized-numbers", feature = "std"))]
#[allow(unused_extern_crates)]
extern crate std;

// Deliberately no outer doc comment, unlike most mounts below. Rustdoc resolves the MERGED
// fragments of a module's documentation in the scope of whichever attribute came from outside, so
// an outer comment here would reinterpret every link in the module's own header as one rooted in
// `smear` — `unresolved link` errors under `RUSTDOCFLAGS="-D warnings"`, all of them for items
// that are right there in the module. The module's own header supplies the summary line the crate
// index shows.
//
// The contract is tokora's: `smear-compiler`'s `schema::diagnostic` module re-exports
// `tokora::diagnostic` item by item, so `smear::diagnostic::Diagnose` IS
// `tokora::diagnostic::Diagnose`. It comes through `smear-compiler` rather than straight from
// tokora because that is where it was first published: `schema::error` and
// `schema::introspection::error` implement it there, and the lexer's and parser's syntax errors
// implement the same trait from tokora directly. The re-export is what keeps `smear::diagnostic`
// the ungated path it has always been, and it is why `smear-compiler` is an unconditional
// dependency rather than one behind `validator`.
pub use smear_compiler::schema::diagnostic;

/// Lexers for GraphQL and GraphQL-like DSLs.
///
/// Turns source text into zero-copy tokens over `&str`, `&[u8]`, `bytes::Bytes`,
/// `hipstr::{HipStr, HipByt}` and friends.
///
/// Each dialect exposes two token streams:
///
/// - `syntactic` — skips trivia (whitespace, commas, comments). For servers and
///   query execution, where speed matters and formatting does not.
/// - `lossless` — preserves every byte of trivia. For formatters, linters, IDEs and
///   syntax highlighters, where the source must round-trip exactly.
///
/// A dialect is a module only in a build that enables its feature and `std` or `alloc`, so each
/// link below is gated to the build that has something to link to. Ungated, they are
/// `unresolved link` errors under `RUSTDOCFLAGS="-D warnings"` in every single-dialect
/// configuration — the failure the `docs` CI job's dialect-alone legs exist to catch.
///
/// This module is the crate's irreducible base and carries no feature of its own: the parser
/// cannot exist without it, and a build with both switched off would be an empty crate. The
/// cross-reference below is gated for the same reason the dialect links are — `parser` is a
/// module only in a build that enables its feature, and an ungated link to it is an
/// `unresolved link` error under `RUSTDOCFLAGS="-D warnings"` in every lexer-alone build.
///
#[cfg_attr(
  feature = "parser",
  doc = "See [`parser`] for the layer built on top of it."
)]
/// Available dialects:
///
#[cfg_attr(
  all(any(feature = "std", feature = "alloc"), feature = "graphql"),
  doc = "- [`graphql`](lexer::graphql)"
)]
#[cfg_attr(
  all(not(any(feature = "std", feature = "alloc")), feature = "graphql"),
  doc = "- `graphql`"
)]
#[cfg_attr(
  all(any(feature = "std", feature = "alloc"), feature = "graphqlx"),
  doc = "- [`graphqlx`](lexer::graphqlx)"
)]
#[cfg_attr(
  all(not(any(feature = "std", feature = "alloc")), feature = "graphqlx"),
  doc = "- `graphqlx`"
)]
///
/// The layer is the `smear-lexer` crate; this is the name it has always had inside `smear` and
/// the path every consumer already writes.
#[doc(inline)]
pub use smear_lexer as lexer;

/// Declares a keyword token type for a dialect.
///
/// Re-exported so `smear::keyword!` keeps naming the macro it named before the lexer became its
/// own crate. `#[macro_export]` puts a macro at its defining crate's root, so the split would
/// otherwise have moved this one out from under every caller.
pub use smear_lexer::keyword;

/// Parsers for GraphQL and GraphQL-like DSLs.
///
/// Atomic parser combinators that build AST nodes from the token streams produced by [`lexer`],
/// composed with the `tokora` combinator library, plus the lossless CST tower behind the
/// `rowan_0_17` feature and `std`.
///
/// Available dialects, each link gated on its feature for the reason recorded on [`lexer`]:
///
#[cfg_attr(
  all(any(feature = "std", feature = "alloc"), feature = "graphql"),
  doc = "- [`graphql`](parser::graphql)"
)]
#[cfg_attr(
  all(not(any(feature = "std", feature = "alloc")), feature = "graphql"),
  doc = "- `graphql`"
)]
#[cfg_attr(
  all(any(feature = "std", feature = "alloc"), feature = "graphqlx"),
  doc = "- [`graphqlx`](parser::graphqlx) — adds `use` items, inline modules, generics, \
         where-clauses, set and map literals, and namespaced paths on top of GraphQL."
)]
#[cfg_attr(
  all(not(any(feature = "std", feature = "alloc")), feature = "graphqlx"),
  doc = "- `graphqlx` — adds `use` items, inline modules, generics, where-clauses, set and map \
         literals, and namespaced paths on top of GraphQL."
)]
///
/// The layer is the `smear-parser` crate; this is the name it has always had inside `smear` and
/// the path every consumer already writes.
#[cfg(feature = "parser")]
#[cfg_attr(docsrs, doc(cfg(feature = "parser")))]
#[doc(inline)]
pub use smear_parser as parser;

/// Declares a typed keyword atom.
///
/// Re-exported for the reason [`keyword!`](keyword) is: `#[macro_export]` puts a macro at its
/// defining crate's root, so `smear::typed_keyword_atom!` would otherwise have moved out from
/// under every caller when the parser became its own crate.
#[cfg(feature = "parser")]
#[cfg_attr(docsrs, doc(cfg(feature = "parser")))]
pub use smear_parser::typed_keyword_atom;

/// Declares a typed wrapper over a lossless CST node.
///
/// Re-exported for the reason [`keyword!`](keyword) is. Gated on `rowan` rather than on `parser`
/// because the module that defines it is: a `#[macro_export]` macro exists exactly when the file
/// holding it is compiled.
#[cfg(all(feature = "rowan_0_17", feature = "std"))]
#[cfg_attr(docsrs, doc(cfg(all(feature = "rowan_0_17", feature = "std"))))]
pub use smear_parser::ast_node;

// GraphQL document validation, and the built-once schema every rule reads. The layer is
// `smear-compiler`'s `graphql` module; `validator` is the name it has always had inside `smear` and
// the path every consumer already writes.
//
// No outer doc comment: the module's own header is its one doc fragment, so a link in it resolves
// in the module where it is written. That header carries what a reader of `smear::validator`
// needs: standard GraphQL only, draft §3 inside `Schema::build`, and the introspection door behind
// its feature.
#[cfg(feature = "validator")]
#[cfg_attr(docsrs, doc(cfg(feature = "validator")))]
#[doc(inline)]
pub use smear_compiler::graphql as validator;

/// Draft §6 execution, as a Sans-I/O state machine.
///
#[cfg_attr(
  any(feature = "std", feature = "alloc"),
  doc = "Runs a validated query against a built [`Schema`](validator::Schema) and produces a \
         draft §7.1 response, performing no I/O and calling no resolver: it says which field it \
         needs and waits to be told the answer."
)]
#[cfg_attr(
  not(any(feature = "std", feature = "alloc")),
  doc = "Runs a validated query against a built `Schema` and produces a draft §7.1 response, \
         performing no I/O and calling no resolver: it says which field it needs and waits to be \
         told the answer."
)]
///
/// It defines no value type.
#[cfg_attr(
  any(feature = "std", feature = "alloc"),
  doc = "The driver keeps values in its own representation and answers structural questions \
         about them through [`Values`](proto::Values) — the same choice [`lexer`] makes about its \
         source, made for the same reason: an owned enum would force an allocation per leaf and \
         would make a wasm or FFI handle second-class."
)]
#[cfg_attr(
  not(any(feature = "std", feature = "alloc")),
  doc = "The driver keeps values in its own representation and answers structural questions \
         about them through `Values` — the same choice `lexer` makes about its source, made for \
         the same reason: an owned enum would force an allocation per leaf and would make a wasm \
         or FFI handle second-class."
)]
///
/// Requires `validator`, because execution is entered with a document the draft §5 rules have
/// already accepted.
///
/// The layer is the `graphql-proto` crate; this is the name it has always had inside `smear` and
/// the path every consumer already writes.
#[cfg(feature = "proto")]
#[cfg_attr(docsrs, doc(cfg(feature = "proto")))]
#[doc(inline)]
pub use graphql_proto as proto;

// The GraphQL server's machine: one Sans-I/O state machine per connection, for GraphQL over HTTP,
// as event streams and over WebSockets.
//
// No outer doc comment, for the reason `diagnostic` gives above: the crate's own header is its one
// doc fragment, so what it links to resolves where it is written.
#[cfg(feature = "http")]
#[cfg_attr(docsrs, doc(cfg(feature = "http")))]
#[doc(inline)]
pub use graphql_http_proto as http;

/// GraphQLx schema analysis.
///
#[cfg_attr(
  any(feature = "std", feature = "alloc"),
  doc = "[`graphqlx`](analysis::graphqlx) is the analyzer: GraphQLx packages in, a resolved model \
         and its diagnostics out, checked against smear's own rules and the rules GraphQLx shares \
         with GraphQL, with a consumer's rules walking the same model."
)]
#[cfg_attr(
  not(any(feature = "std", feature = "alloc")),
  doc = "`graphqlx` is the analyzer: GraphQLx packages in, a resolved model and its diagnostics \
         out, checked against smear's own rules and the rules GraphQLx shares with GraphQL, with a \
         consumer's rules walking the same model. It needs `std` or `alloc`."
)]
///
/// GraphQLx only: standard GraphQL is validated against the draft specification by
/// `validator`, and GraphQLx has no executable-document validator and no executor.
///
/// Its API makes no semver promise yet: a release may change any of its paths, signatures or
/// answers, and the CHANGELOG says each change.
///
/// The layer is `smear-compiler`'s `graphqlx` module.
#[cfg(feature = "analysis")]
#[cfg_attr(docsrs, doc(cfg(feature = "analysis")))]
pub mod analysis {
  // A module of this crate that holds one re-export, because the path users write has a
  // `graphqlx` segment below `analysis`. It gates nothing the feature fence does not already hold;
  // it only keeps the path. No outer doc comment on the re-export: the module's own header is its
  // one doc fragment, so a link in it resolves in the module where it is written.
  #[cfg(any(feature = "std", feature = "alloc"))]
  #[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
  #[doc(inline)]
  pub use smear_compiler::graphqlx;
}

// THE ONE MODULE OF THIS CRATE'S OWN CODE (`analysis` above only holds a re-export), and most of
// it is `graphql-proto`'s.
//
// The writer was this crate's module, above both the response and the materialised value tree. It
// moved into `graphql-proto` when the server's machine needed it below this facade, which mounts
// the machine: Cargo refuses a package cycle. The module re-exports it whole, so every
// `smear::json::…` path a consumer writes stays where it was, and `smear::json::read`, the request
// reader written there, arrives through it. What stays here is the `WriteJson` trait, its two
// doors and `materialized`, its implementation for the materialised value tree: the tree is
// `smear-parser`'s, so the orphan rule lets the implementation live only beside the trait, and
// `materialized-numbers` is this crate's feature. `json`'s own header has the rest.
//
// Gated on `proto` and a tier, `std` or `alloc`, alone, which is exactly when `graphql-proto`
// compiles its module. NO NEW FEATURE: a `json` feature would be one more cell in each of
// `ci/hack.sh`'s passes and a pair `ci/feature_reachability.py` would have to be told about, to
// gate a module that is already exactly as reachable as the crate it writes.
#[cfg(all(any(feature = "std", feature = "alloc"), feature = "proto"))]
#[cfg_attr(
  docsrs,
  doc(cfg(all(any(feature = "std", feature = "alloc"), feature = "proto")))
)]
pub mod json;

#[doc(hidden)]
pub mod __private {
  pub use tokora;
}

// ── THE UMBRELLA'S FEATURES ARE THE GATE, AND THIS IS WHAT MAKES THAT TRUE ───────────────────
//
// A feature of `smear` gates what it claims ONLY where this file writes the `#[cfg]`. `parser`,
// `validator`, `proto`, `http` and `analysis` do — they gate the `pub use` statements above, and a
// second dependency naming the member directly cannot conjure the module. Every other feature here
// merely FORWARDS to a member feature, and the `#[cfg]` that decides the item then lives inside the
// member, where cargo unifies it across the whole graph.
//
// Measured on this tree, not argued. A consumer with
//
//     smear        = { default-features = false, features = ["std", "parser"] }
//     smear-parser = { path = … }            # a second dependency, at its own defaults
//
// compiled `pub use smear::parser::graphqlx;` — a path it had never enabled — and the same source
// with the second dependency removed failed with `unresolved import`. Ten of ten forwarded pairs
// behaved that way; the four that smear `#[cfg]`s itself did not. `ci/downstream.sh` is that
// experiment, kept.
//
// A FACADE CANNOT CLOSE IT. `pub mod parser { #[cfg(feature = "graphqlx")] pub use … }` would fix
// the root path and reach neither the nested gates (`parser::graphql::lossless` is `rowan`'s,
// three levels down) nor the trait impls, which are not namespaced at all — `smear/bytes_1` gates
// `impl Source for Bytes`, and no re-export can hide an impl.
//
// So the equivalence is asserted instead, and a graph that violates it does not compile. Each
// member publishes its resolved features as constants and this block requires them to agree with
// smear's own. The wrong state is unrepresentable rather than merely discouraged, and the error
// names the feature and the two ways out.
//
// WHAT IT COSTS, stated because it is a real cost: a consumer who deliberately wants
// `smear-parser/graphqlx` while holding `smear/graphqlx` off can no longer have both in one graph.
// That configuration is exactly the one the pre-split crate made impossible, so refusing it is the
// contract being kept, not a new restriction — but it is now a hard error where before the split
// it was unreachable and after the split it was silent.
//
// WHAT THIS FENCE DOES NOT COVER, stated because a claim wider than what it holds is the defect it
// was built against. It covers MEMBER features — every one `cargo metadata` reports across the five
// crates smear mounts. Several `smear` features ALSO forward to third-party ones: `bytes_1`
// forwards `tokora/bytes_1`, and `impl Source for bytes::Bytes` comes from tokora, not from
// `smear-lexer`. Measured on this tree:
// a consumer with `smear/bytes_1` off and `tokora/bytes_1` enabled directly gets that impl, and
// nothing here fires — tokora publishes no feature witnesses and this repository cannot give it
// any. That is NOT a regression from the split: `smear/bytes` forwarded `tokora/bytes_1` on
// `origin/feat/proto` too, so the same graph did the same thing before any crate moved. It is a
// pre-existing bound of the umbrella, now written down.
//
// The unversioned names — `bytes`, `bstr`, `hipstr`, `packvec`, `rowan` — are pure
// aliases of the versioned features above and publish no witness of their own: enabling a member's
// alias turns its versioned feature on, which is the pair asserted, so the alias adds no state for
// the fence to hold.
//
// Derived, not remembered: `ci/feature_reachability.py` reads every member feature out of
// `cargo metadata`, pairs each with its umbrella twin — the namesake, or an explicit entry in
// `ci/downstream_pairs.py`'s `EQ_TWIN`, and a pair with neither is a FINDING — and fails when one
// has no constant in its member or no assertion here. There is no way to leave a pair out; the
// revision that had one skipped `smear-schema/build`, which is impl-bearing, and was green over it.

const _: () = {
  assert!(
    smear_lexer::__features::ALLOC == cfg!(feature = "alloc"),
    "`smear-lexer/alloc` and `smear/alloc` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/alloc` too, or stop enabling\n     `smear-lexer/alloc`."
  );
  assert!(
    smear_lexer::__features::BSTR_1 == cfg!(feature = "bstr_1"),
    "`smear-lexer/bstr_1` and `smear/bstr_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bstr_1` too, or stop enabling\n     `smear-lexer/bstr_1`."
  );
  assert!(
    smear_lexer::__features::BYTES_1 == cfg!(feature = "bytes_1"),
    "`smear-lexer/bytes_1` and `smear/bytes_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bytes_1` too, or stop enabling\n     `smear-lexer/bytes_1`."
  );
  assert!(
    smear_lexer::__features::GRAPHQL == cfg!(feature = "graphql"),
    "`smear-lexer/graphql` and `smear/graphql` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/graphql` too, or stop enabling\n     `smear-lexer/graphql`."
  );
  assert!(
    smear_lexer::__features::GRAPHQLX == cfg!(feature = "graphqlx"),
    "`smear-lexer/graphqlx` and `smear/graphqlx` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/graphqlx` too, or stop enabling\n     `smear-lexer/graphqlx`."
  );
  assert!(
    smear_lexer::__features::HIPSTR_0_8 == cfg!(feature = "hipstr_0_8"),
    "`smear-lexer/hipstr_0_8` and `smear/hipstr_0_8` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/hipstr_0_8` too, or stop enabling\n     `smear-lexer/hipstr_0_8`."
  );
  assert!(
    smear_lexer::__features::PACKVEC_0_1 == cfg!(feature = "packvec_0_1"),
    "`smear-lexer/packvec_0_1` and `smear/packvec_0_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/packvec_0_1` too, or stop enabling\n     `smear-lexer/packvec_0_1`."
  );
  assert!(
    smear_lexer::__features::STD == cfg!(feature = "std"),
    "`smear-lexer/std` and `smear/std` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/std` too, or stop enabling\n     `smear-lexer/std`."
  );
};

#[cfg(feature = "parser")]
const _: () = {
  assert!(
    smear_parser::__features::ALLOC == cfg!(feature = "alloc"),
    "`smear-parser/alloc` and `smear/alloc` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/alloc` too, or stop enabling\n     `smear-parser/alloc`."
  );
  assert!(
    smear_parser::__features::BSTR_1 == cfg!(feature = "bstr_1"),
    "`smear-parser/bstr_1` and `smear/bstr_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bstr_1` too, or stop enabling\n     `smear-parser/bstr_1`."
  );
  assert!(
    smear_parser::__features::BYTES_1 == cfg!(feature = "bytes_1"),
    "`smear-parser/bytes_1` and `smear/bytes_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bytes_1` too, or stop enabling\n     `smear-parser/bytes_1`."
  );
  assert!(
    smear_parser::__features::GRAPHQL == cfg!(feature = "graphql"),
    "`smear-parser/graphql` and `smear/graphql` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/graphql` too, or stop enabling\n     `smear-parser/graphql`."
  );
  assert!(
    smear_parser::__features::GRAPHQLX == cfg!(feature = "graphqlx"),
    "`smear-parser/graphqlx` and `smear/graphqlx` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/graphqlx` too, or stop enabling\n     `smear-parser/graphqlx`."
  );
  assert!(
    smear_parser::__features::HIPSTR_0_8 == cfg!(feature = "hipstr_0_8"),
    "`smear-parser/hipstr_0_8` and `smear/hipstr_0_8` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/hipstr_0_8` too, or stop enabling\n     `smear-parser/hipstr_0_8`."
  );
  assert!(
    smear_parser::__features::LOSSLESS_COVERAGE == cfg!(feature = "lossless-coverage"),
    "`smear-parser/lossless-coverage` and `smear/lossless-coverage` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/lossless-coverage` too, or stop enabling\n     `smear-parser/lossless-coverage`."
  );
  assert!(
    smear_parser::__features::MATERIALIZED_NUMBERS == cfg!(feature = "materialized-numbers"),
    "`smear-parser/materialized-numbers` and `smear/materialized-numbers` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/materialized-numbers` too, or stop enabling\n     `smear-parser/materialized-numbers`."
  );
  assert!(
    smear_parser::__features::ROWAN_0_17 == cfg!(feature = "rowan_0_17"),
    "`smear-parser/rowan_0_17` and `smear/rowan_0_17` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/rowan_0_17` too, or stop enabling\n     `smear-parser/rowan_0_17`."
  );
  assert!(
    smear_parser::__features::PACKVEC_0_1 == cfg!(feature = "packvec_0_1"),
    "`smear-parser/packvec_0_1` and `smear/packvec_0_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/packvec_0_1` too, or stop enabling\n     `smear-parser/packvec_0_1`."
  );
  assert!(
    smear_parser::__features::STD == cfg!(feature = "std"),
    "`smear-parser/std` and `smear/std` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/std` too, or stop enabling\n     `smear-parser/std`."
  );
  assert!(
    smear_parser::__features::TEST_SUPPORT == cfg!(feature = "test-support"),
    "`smear-parser/test-support` and `smear/test-support` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/test-support` too, or stop enabling\n     `smear-parser/test-support`."
  );
};

// Unconditional, because the edge is: `smear::diagnostic` comes through `smear-compiler` in every
// build, so its witnesses are in every graph.
const _: () = {
  assert!(
    smear_compiler::__features::ALLOC == cfg!(feature = "alloc"),
    "`smear-compiler/alloc` and `smear/alloc` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/alloc` too, or stop enabling\n     `smear-compiler/alloc`."
  );
  assert!(
    smear_compiler::__features::BSTR_1 == cfg!(feature = "bstr_1"),
    "`smear-compiler/bstr_1` and `smear/bstr_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bstr_1` too, or stop enabling\n     `smear-compiler/bstr_1`."
  );
  assert!(
    smear_compiler::__features::BYTES_1 == cfg!(feature = "bytes_1"),
    "`smear-compiler/bytes_1` and `smear/bytes_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/bytes_1` too, or stop enabling\n     `smear-compiler/bytes_1`."
  );
  // `graphql` and `graphqlx` are the two pairs whose twins are not their namesakes. The umbrella's
  // own `graphql` and `graphqlx` are the dialects; `smear/validator` and `smear/analysis` are what
  // turn the two compilers on, so a pair asserted against the namesake would hold the wrong feature.
  //
  // `graphql` is also the impl-bearing one: it gates `impl Diagnose for SchemaError`, and an impl is
  // not namespaced — which is the argument this whole fence was built on. Its predecessor, the
  // `build` pair of the schema crate that `smear-compiler` absorbed, was EXEMPTED from this fence in
  // `0c1a841`, on a reason measured over PATHS — that a consumer with `build` on and
  // `smear/validator` off cannot name `SchemaBuilder` — which is true and is not the property: the
  // exemption applied the fence's argument to every pair except the one it was written in the same
  // commit as. Measured on that tree before the fix: a consumer with `smear/{std,parser,graphql}`
  // and `build` compiled a function demanding `smear::diagnostic::Diagnose` over `SchemaError`, with
  // every const assertion passing.
  assert!(
    smear_compiler::__features::GRAPHQL == cfg!(feature = "validator"),
    "`smear-compiler/graphql` and `smear/validator` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` items gated by it — including `impl Diagnose for\n     SchemaError`, which is not namespaced and no re-export can hide — would then appear or\n     vanish behind a consumer who never asked. Enable `smear/validator` too, or stop enabling\n     `smear-compiler/graphql`. `smear/graphql` is the dialect, which turns on no compiler."
  );
  assert!(
    smear_compiler::__features::GRAPHQLX == cfg!(feature = "analysis"),
    "`smear-compiler/graphqlx` and `smear/analysis` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/analysis` too, or stop enabling\n     `smear-compiler/graphqlx`. `smear/graphqlx` is the dialect, which turns on no compiler."
  );
  assert!(
    smear_compiler::__features::HIPSTR_0_8 == cfg!(feature = "hipstr_0_8"),
    "`smear-compiler/hipstr_0_8` and `smear/hipstr_0_8` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/hipstr_0_8` too, or stop enabling\n     `smear-compiler/hipstr_0_8`."
  );
  assert!(
    smear_compiler::__features::INTROSPECTION == cfg!(feature = "introspection"),
    "`smear-compiler/introspection` and `smear/introspection` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/introspection` too, or stop enabling\n     `smear-compiler/introspection`."
  );
  assert!(
    smear_compiler::__features::PACKVEC_0_1 == cfg!(feature = "packvec_0_1"),
    "`smear-compiler/packvec_0_1` and `smear/packvec_0_1` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/packvec_0_1` too, or stop enabling\n     `smear-compiler/packvec_0_1`."
  );
  assert!(
    smear_compiler::__features::STD == cfg!(feature = "std"),
    "`smear-compiler/std` and `smear/std` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/std` too, or stop enabling\n     `smear-compiler/std`."
  );
  assert!(
    smear_compiler::__features::TEST_SUPPORT == cfg!(feature = "test-support"),
    "`smear-compiler/test-support` and `smear/test-support` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/test-support` too, or stop enabling\n     `smear-compiler/test-support`."
  );
};

#[cfg(feature = "proto")]
const _: () = {
  assert!(
    graphql_proto::__features::ALLOC == cfg!(feature = "alloc"),
    "`graphql-proto/alloc` and `smear/alloc` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/alloc` too, or stop enabling\n     `graphql-proto/alloc`."
  );
  assert!(
    graphql_proto::__features::SERDE == cfg!(feature = "serde"),
    "`graphql-proto/serde` and `smear/serde` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::proto::Limits`'s `Serialize` and `Deserialize` — impls,\n     which no re-export can hide — would then appear or vanish behind a consumer who never\n     asked. Enable `smear/serde` too, or stop enabling `graphql-proto/serde`."
  );
  assert!(
    graphql_proto::__features::STD == cfg!(feature = "std"),
    "`graphql-proto/std` and `smear/std` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/std` too, or stop enabling\n     `graphql-proto/std`."
  );
};

#[cfg(feature = "http")]
const _: () = {
  assert!(
    graphql_http_proto::__features::ALLOC == cfg!(feature = "alloc"),
    "`graphql-http-proto/alloc` and `smear/alloc` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/alloc` too, or stop enabling\n     `graphql-http-proto/alloc`."
  );
  assert!(
    graphql_http_proto::__features::ASSERT_CONTRACTS == cfg!(feature = "assert-contracts"),
    "`graphql-http-proto/assert-contracts` and `smear/assert-contracts` disagree. Something in this dependency graph enabled\n     one without the other, and a mistake of a driver's would then panic, or be reported,\n     behind a consumer who never asked. Enable `smear/assert-contracts` too, or stop enabling\n     `graphql-http-proto/assert-contracts`."
  );
  assert!(
    graphql_http_proto::__features::INTROSPECTION == cfg!(feature = "introspection"),
    "`graphql-http-proto/introspection` and `smear/introspection` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/introspection` too, or stop enabling\n     `graphql-http-proto/introspection`."
  );
  assert!(
    graphql_http_proto::__features::SERDE == cfg!(feature = "serde"),
    "`graphql-http-proto/serde` and `smear/serde` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::http::Options`'s `Serialize` and `Deserialize` — impls,\n     which no re-export can hide — would then appear or vanish behind a consumer who never\n     asked. Enable `smear/serde` too, or stop enabling `graphql-http-proto/serde`."
  );
  assert!(
    graphql_http_proto::__features::STD == cfg!(feature = "std"),
    "`graphql-http-proto/std` and `smear/std` disagree. Something in this dependency graph enabled\n     one without the other, and `smear::…` paths gated by it would then appear or vanish\n     behind a consumer who never asked. Enable `smear/std` too, or stop enabling\n     `graphql-http-proto/std`."
  );
};
