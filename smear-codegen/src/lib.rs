//! The shared Rust code generator for GraphQL and GraphQLx schemas.
//!
//! smear-codegen turns an [`Analysis`](graphqlx::Analysis), the answer of smear's analyzer for a
//! GraphQL or a GraphQLx schema, into one Rust source file of structs and enums with vitrina's
//! accessors. The base generates the structures every downstream needs, and each downstream
//! extends them through a trait of hooks.
//!
//! A hook's default returns an editable vitrina model, which a downstream changes, adds to or
//! drops before the base prints every model it holds, once, at the end.
//!
//! # Features and the `analysis` fence
//!
//! The crate declares no Cargo feature: every generation switch is a runtime option. It turns
//! `smear-compiler/graphqlx` on directly, and does not go through `smear`'s `analysis`.
//!
//! A graph that holds `smear` without its `analysis` feature beside this crate does not compile:
//! turn `smear/analysis` on. A `build.rs` user is not affected, since a build-dependency is
//! resolved apart.
//!
//! # Re-exports
//!
//! The crates the API names are re-exported, so that a downstream names the versions the API uses:
//! [`graphqlx`] is `smear_compiler::graphqlx`, [`diagnostic`] is `tokora::diagnostic`, and
//! `vitrina_codegen`, `syn`, `quote` and `proc_macro2` are the crates of the same names.
//!
//! This crate is in progress, and is not published.

#![forbid(unsafe_code)]
#![deny(missing_docs)]

pub use code::DiagnosticKind;
pub use proc_macro2;
pub use quote;
pub use smear_compiler::graphqlx;
pub use syn;
pub use tokora::diagnostic;
pub use vitrina_codegen;

mod code;
