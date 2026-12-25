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
//! # Generating
//!
//! [`generate`] walks an analysis with a [`Generator`]: [`Base`] is the base's own, and a
//! downstream implements the trait and overrides the hooks it needs. It runs only on an analysis
//! with no error left but those of the codes [`CodegenOptions::with_waived`] waives, and it honours
//! a waiver only of a code whose refusal keeps in the model what it refuses, and that it can
//! generate past: a library analyzed as the root package waives its missing query root. An error a
//! hook or a rule reports during the walk writes no file either, and the [`Output`] then holds the
//! diagnostics alone.
//!
//! # The output
//!
//! The file needs edition 2024, and Rust 1.100 with packvec 0.2, which the default type table names,
//! or 1.95 with packvec 0.1; vitrina's floor is 1.87. It needs the vitrina 0.1.1 runtime and packvec's,
//! which the including crate depends on; a tree that holds a `Presence` needs vitrina 0.1.3. In a
//! no_std tree, depend on both with `default-features = false` and the `alloc` feature, and write
//! `extern crate alloc;` in the including crate for a tree whose tier is `Alloc`.
//!
//! The [`build`] module is the `build.rs` helper: it reads a directory of schema files, adds the
//! base's directives, runs smear's analyzer and this generator, and writes the Rust file — and
//! also lowers a [`build::Schema`] to validated standard GraphQL SDL via [`build::write_graphql`]
//! and [`build::check_graphql`]. The [`fragment`] module is the door a schema's Rust strings are
//! parsed through, under a stated limit, which smear-codegen uses for its own and a hook uses for
//! the schema strings it reads.
//!
//! # Interfaces
//!
//! An interface is a Rust trait whose getters lend what its fields hold, so `dyn Node` works, and each
//! object that implements it has an impl. Beside the trait `Node` stand `NodeExt`, with what no trait
//! object can carry, and `NodeValue`, the enum of the objects that implement it, which a field typed
//! by the interface holds. `Typename`, once in the tree's root, answers an object's name.
//! [`InterfaceOptions`] turns the two off, or names them otherwise.
//!
//! A marker is an empty trait, with an impl for each Rust type whose definition lists it: an item of the
//! tree's own, an interface's value enum, and the type a scalar or a `@repr(for:)` names. One with type
//! parameters is a generic trait, `trait Tag<X> {}`, implemented once for each Rust type and each list of
//! arguments: `impl Tag<Option<i32>> for crate::Cents {}` for `scalar Cents implements Tag<Int>`.
//!
//! A getter that some object cannot answer from its own field is left out with a warning. Its limits:
//!
//! - a marker on a built-in type is `smear::codegen::unsupported`;
//! - two entries of a marker with type parameters that can be one Rust trait for one Rust type are refused,
//!   as far as the generator can read: `scalar Bag<T> implements Tag<T>` beside a scalar of the same path
//!   at one type;
//! - a generic object that implements an interface leaves it without a value enum, and `TYPENAME` of
//!   one is its definition's name;
//! - a method that two unrelated interfaces declare is ambiguous on a trait object that extends both,
//!   and is called by path; so are `into_value` and `TYPENAME` on an object of two interfaces, when
//!   both `Ext` traits are in scope;
//! - a value enum's `is_user()` hides a getter of that name;
//! - an object's own field `typename` has an inherent getter, which hides the trait's:
//!   `<T as Typename>::typename(&t)` is the object's name.
//!
//! An interface with type parameters is a generic trait, `trait Edge<T> { fn node(&self) -> &T; }`, and
//! each object implements it for what its entry passes: `impl Edge<User> for UserEdge`. A bound of the
//! schema, `where T: Node`, is one of the item and of every impl of it, on the parameter's non-null form.
//!
//! Each closed instantiation that the schema names has a value enum of its own, which a field typed by it
//! holds: `EdgeUserValue` for `Edge<User>`. Its name is the interface's, each argument's, and the suffix. A
//! list is its element's name and `List`, and a `!` that Rust shows is `NonNull`: `SIntNonNullValue` for
//! `S<Int!>` where `S` reads `T` as it stands. The five scalars that GraphQL names are `Int`, `Float`,
//! `Boolean`, `String` and `Id`, however the schema writes them, so `S<i32>` is `S<Int>`. Every other
//! definition is by its own name.
//! [`GenCx::value_path_at`] answers the enum of a type.
//! The limits of the two:
//!
//! - a value enum is of one closed instantiation: one that names a type parameter, `S<T>` in
//!   `type Box<T>`, has none, but for an interface's own field, whose getter lends `&dyn S<T>`;
//! - an interface with parameters that a generic object implements has no value enum at all;
//! - an enum holds the objects that list its very type. smear lets a named type vary with its arguments,
//!   so where `User` implements `Node`, an object of `Slot<User>` is a value of `Slot<Node>` too: it is no
//!   variant of `SlotNodeValue`, since it implements another Rust trait. So for a `!` that Rust shows;
//! - where an interface reads its parameter only as `T!`, `G<Int>` and `G<Int!>` are one Rust trait and one
//!   enum, so a position of `G<Int!>` can hold an object that lists `G<Int>` alone;
//! - two scalars of one Rust type give two enums over one trait, and `into_value` of an object in both
//!   answers the first;
//! - two entries of an object that can become one trait for some arguments are refused, whatever the
//!   bounds say: `type P<A> implements H<A> & H<Int>`. Two Rust names of one type, an alias or a
//!   re-export, are two types to that check, and rustc then says E0119 in the output;
//! - an object that implements one interface twice, `H<Int> & H<Int!>`, is called by the trait:
//!   `<P as H<i32>>::n(&p)`;
//! - a bound reads its parameter as `T!`, so one that is otherwise read only as it stands is read both
//!   ways: `Slot<T> where T: Mark { value: T }` is `Slot<T: Nullness<Scope>> where T::NonNull: Mark`;
//! - an object held as another Rust type, with `@repr(for:)` or by the plan, does not implement what the
//!   schema's object does: the crate that includes the tree writes `impl Node for MyUser` where a bound
//!   asks for it.
//!
//! # Type aliases
//!
//! A type alias is a Rust alias of its name, for Rust code to use: `type Ids = [id!]` is
//! `type Ids = Vec<Utf8Bytes>`, without the nullness that each use has of its own. No generated item names
//! one: a field's type is written out. One that Rust cannot write, such as one whose type does not read
//! its type parameter, or one of a marker, is left out with a warning. `@repr(for:)` of an alias routes the
//! definition it stands for, and a union's member written through one is named by it.
//!
//! An alias that reads its parameter both ways, `type Both<T> = HashMap<T, T>`, asks for the parameter's
//! `vitrina::Nullness`. A tree implements that for what its items pass on, and not for what only an
//! alias is given: Rust code that uses `Both<Option<i32>>` writes that impl, as the scope marker's docs say.
//!
//! # Unions
//!
//! A union is an enum with a newtype variant for each member, in order. A variant is named as its member
//! is written, the alias of an import included, with the names of its type arguments after it:
//! `PageUser` for `Page<User>`. One of the five scalars that GraphQL names, written by either of its
//! names, is `Int`, `Float`, `Boolean`, `String` or `Id`: `union U = i32 | id` has the variants `Int`
//! and `Id`. A hook, [`Generator::union_member`], names it otherwise. Its limits:
//!
//! - a variant is never null, so `Either<A, B> = A | B` is `Either<A, B>` of the two non-null types;
//! - a union that passes on a parameter to an item that reads it both ways, `C<A> = Page<A>` where
//!   `Page` holds `T!` and `T`, and holds its non-null form in no variant, is
//!   `smear::codegen::unsupported`;
//! - so is a union that holds itself by value with no field of an object between, since no field can take
//!   the box.
//!
//! A list is named after its element, `IntList` for `[Int!]`. A value of a union is the variant of the
//! member smear says it is of: `limit: Filter = 5` is `Filter::Int(5i32)`. One of a union whose item
//! another crate or tree holds is `smear::codegen::unlowered-value`, as a struct's is.
//!
//! # Constants
//!
//! A constant is a function that answers its value, and a `const` item too where the value's Rust
//! expression is `const`: `const LIMIT: Int = 10` is `LIMIT` and `limit()`. Code that calls the function
//! stays right when the value stops being `const`, as `[]` does when it becomes `[1]`. A constant's type
//! has an outer `Option` only when its value is `null`, so such an edit changes the type. What uses a
//! constant in the schema holds a copy of its value.
//!
//! # A run by a plan
//!
//! [`generate_run`] takes a [`Run`]: a generator, and a [`Plan`] of what the run decides before it
//! starts. A plan skips a definition, leaves a field out of an object's item, and holds a definition
//! as another Rust type wherever a position names it. It checks what it is told, and nothing it does
//! not write is lost in silence: a position that names a skipped definition is
//! `smear::codegen::unsupported` until the plan holds it as a type or leaves the position out.
//!
//! ```rust,ignore
//! let mut plan = Plan::new(&analysis);
//! plan.at(parse_quote!(crate::rows));
//! plan.leave_out(posts);
//! plan.hold_as(author, HeldType::beside(format_ident!("AuthorRef")));
//! let output = generate_run(Run::new(&owner).with_plan(plan), &analysis, &texts).into_output();
//! ```
//!
//! # Several trees of one schema
//!
//! A run gives back what it wrote, [`Written`], and the plan of a later run finds an item there with
//! [`Plan::find_in`], so that two trees share one type. Both runs give such an item one shape, or the
//! later one is refused, and says where they differ. [`build::write_runs`] makes several runs of one
//! schema, and writes every file or none. Analyze once, and give every run that analysis: a clone is
//! another one.
//!
//! ```rust,ignore
//! build::write_runs(&schema, &limits, &options, |runs| {
//!   let mut plan = Plan::new(runs.analysis());
//!   plan.at(parse_quote!(crate::rows));
//!   let Some(rows) = runs.run("rows.rs", Run::new(&owner).with_plan(plan)) else { return };
//!
//!   let mut plan = Plan::new(runs.analysis());
//!   plan.find_in(color, &rows);
//!   runs.run("api.rs", Run::new(&other).with_plan(plan));
//! })?;
//! ```
//!
//! [`PerDefinition`] makes one layout owner of two, each with definitions of its own.
//!
//! # Interfaces in several trees
//!
//! An impl of an interface's trait reads private fields, and its value enum holds every object that
//! implements it. So an interface with fields stands in one tree with all that implements it: a run finds
//! the whole of it in another, or writes its own. Where it does not, what cannot be written is reported.
//! A marker reads nothing, so it and what lists it may stand apart. The docs of each method of [`Plan`]
//! say what it means for the two. The limits:
//!
//! - an object found in another tree has no impl of an interface of this one, which is a warning, and the
//!   interface has no value enum. A bound of this tree that asks for the impl is rustc's E0277;
//! - an interface with fields that another crate holds is `smear::codegen::unsupported` where it is
//!   named;
//! - an interface with type parameters is found in no other tree: each that needs it writes it;
//! - a Rust type that no run writes, a scalar's or the one a plan holds a definition as, has one impl of a
//!   marker in a build, from the first run that needs it. [`build::write_runs`] sees to that, and a
//!   caller who makes the runs by hand does.
//!
//! # Plugins
//!
//! A run has one layout owner, its [`Generator`]. Any number of [`Plugin`]s run beside it, and only
//! add: each reads the struct or the enum that the file holds for every definition, with its final
//! types, and returns items of its own. [`Plugin`]'s docs hold an example. A name that two of them
//! give is `smear::codegen::name-collision` at the definition, and each report about a plugin's item
//! names the plugin.
//!
//! # Items in another crate
//!
//! [`CodegenOptions::with_extern_packages`] states the packages whose items one crate holds for
//! every other. A run names the items of a stated dependency at their path, and writes none of them;
//! a stated root package is written in the form that others read. [`ExternPackage`] says what that
//! form is, and what the generator cannot check of it.
//!
//! # Generics and `Nullness`
//!
//! What a type parameter is in Rust follows from how the definition reads it, and from nothing else:
//!
//! | The definition | reads `T` | In Rust | `User` in the schema is |
//! |---|---|---|---|
//! | `Conn<T> { items: [T!]! }` | only as `T!` | `Conn<T> { items: Vec<T> }` | `User` |
//! | `Slot<T> { value: T }` | only as it stands | `Slot<T> { value: T }` | `Option<User>` |
//! | `Page<T> { first: T!  maybe: T }` | both ways | `Page<T: Nullness<Scope>> { first: T::NonNull, maybe: T }` | `Option<User>` |
//!
//! So `Conn<User>` and `Conn<User!>` are one Rust type. A parameter read both ways has the bound
//! `vitrina::Nullness<Scope>`, and every Rust type that reaches one has an identity impl in the root
//! module. A crate cannot implement a trait of another for a type of a third, so an item that is read
//! both ways takes no argument from another crate, or from another tree of this one.
//!
//! A new field that reads the parameter the other way changes the item's argument for everyone who
//! names it, so it is a breaking change of the package.
//!
//! Three limits are recorded:
//!
//! - **Spellings:** identity impls are deduplicated by canonical Rust type key; two spellings of
//!   one Rust type that the canonical form does not join (such as a type alias or re-export) are
//!   two keys, so write one spelling across `@extern` and `@repr`.
//! - **Constrained or `#[fundamental]` extern generics:** an extern generic scalar whose own Rust
//!   definition bounds its parameters (for example `SmallVec<A: Array>`), or one targeting a
//!   `#[fundamental]` type (`Box`, `Pin`), cannot take an unconstrained generic impl in the tree's
//!   scope; map such scalars per concrete instantiation as non-generic scalars instead.
//! - **Types passed only from Rust:** a Rust type that caller code passes to a parameter read both
//!   ways and that the schema itself never passes takes a one-line impl in the crate that
//!   includes the tree (or in the crate that defines the type):
//!   `impl vitrina::Nullness<schema::Scope> for MyType { type NonNull = Self; }`.
//!
//! # Registering from Rust
//!
//! A [`Downstream`] brings scalars and routes to every schema with no line in it:
//!
//! ```rust,ignore
//! let options = CodegenOptions::new();
//! let query = Downstream::new("query", &options)
//!   .with_scalar(Scalar::new("Money", "rust_decimal::Decimal", Tier::Alloc))
//!   .with_route("^::alloc::string", "String");
//! let generator = Base::new(options);
//! let downstreams = [&query];
//! let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
//! ```
//!
//! What is registered is GraphQLx source, which the analysis reads as it reads any file. A library,
//! with no `Query` type, waives `missing-query-root-operation-type`, and, for a route,
//! `schema-extension-without-schema`.
//!
//! # What a schema says about a Rust type
//!
//! `@rust` on a scalar with an `@extern` says how its Rust type views (`view` and `via`, or
//! `copy`), how a literal builds it (`literal`, a `fn(&str) -> T` that returns the value or panics,
//! and `literalConst` for a `const fn`; without it the constructor panics when `new` runs), and
//! whether it is a collection (`collection`). A literal's constructor is given one text, so `"1"`
//! and `1` reach it alike. [`TypeFacts`] says the same from Rust, and that a type is `Default`, and
//! an attribute for each field of it.
//!
//! A fact belongs to the Rust type and holds at every position that has it, so two that differ for
//! one type are `smear::codegen::fact-conflict`: give each scalar a Rust type of its own, a
//! newtype, where they differ.
//!
//! # Switches
//!
//! Each is a runtime option of [`CodegenOptions`], off unless set.
//!
//! | Switch | What it adds | What it does not |
//! |---|---|---|
//! | `default_impls` | `impl Default`, by the schema's defaults: for a struct each of whose fields has one, its own or its type's, and for an enum, an interface's value enum and a union that write one; fields of such a type gain `clear_x`, `without_x` and `take_x` | no parameter fewer in `new`; no `Default` where a field's type has none in the schema or Rust cannot state it, nor where the derives hold it already; a scalar's Rust type keeps its own, which `clear_x` puts back |
//! | `schema_defaults` | `default_<field>()` for each default, and `DEFAULT_<FIELD>` when the value is `const`; `new` calls them | no constant for `@rust(default:)`, and nothing for a field written as a bare `T` |
//! | `display` | on each enum, `Display`, `FromStr`, `TryFrom<&str>` and `try_from_str` over the schema's value names, with `Parse<Enum>Error` | no trimming, no other case; nothing on a union's or a `@oneOf`'s enum |
//!
//! # Absent, null and a value
//!
//! A nullable input field is an `Option`, which holds an absent field and a written null alike. With
//! `@rust(presence: true)`, on the field or on its input object, it is vitrina's `Presence`, which
//! holds the three apart in the accessors, in `new`, where the field starts absent, and in a literal
//! of the schema. On an input object the argument stands for each nullable field that has no
//! default: a field with one stays an `Option`.
//!
//! - **serde:** a tree whose structs derive serde's traits needs vitrina's feature `serde_1` for its
//!   `Presence` fields, which then carry
//!   `#[serde(default, skip_serializing_if = "::vitrina::Presence::is_absent")]`. The attribute is
//!   serde's: under another serializer's derive a `Presence` gets none.
//! - **A default is not serde's:** under serde's derive alone, a nullable field with a default reads
//!   a missing key as `None`, and writes `None` as `null`. A GraphQL executor fills the default in;
//!   the derive does not.
//!
//! # Serde
//!
//! [`CodegenOptions::with_serde`] makes every item serde's `Serialize` and `Deserialize`, in the
//! JSON that GraphQL speaks. Under serde's derive alone, with no `with_serde`, a field with a default
//! reads a missing key as `None`; the switch writes the default.
//!
//! # Features and the `analysis` / `validator` fence
//!
//! The crate declares no Cargo feature: every generation switch is a runtime option. It turns
//! `smear-compiler/graphql` and `smear-compiler/graphqlx` on directly, and does not go through
//! `smear`'s `validator` or `analysis`.
//!
//! A graph that holds `smear` without its `validator` and `analysis` features beside this crate
//! does not compile: turn `smear/validator` and `smear/analysis` on. A `build.rs` user is not
//! affected, since a build-dependency is resolved apart.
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
// Tests read the schema itself.
#![cfg_attr(test, allow(clippy::disallowed_methods))]

pub mod build;
pub mod fragment;

pub use code::DiagnosticKind;
pub use cx::GenCx;
pub use downstream::{Downstream, Scalar};
pub use driver::{Output, generate};
pub use externs::ExternPackage;
pub use facts::TypeInfo;
pub use generator::{Base, Generator, Position};
pub use held::HeldType;
pub use items::{Item, ItemBody, Items};
pub use options::{
  ArgumentOptions, BaseForm, BaseNames, CodegenOptions, Derives, InterfaceOptions, SerdeOptions,
  TypeFacts,
};
pub use outline::Place;
pub use owners::PerDefinition;
pub use plan::Plan;
pub use plugin::{DefField, DefItem, DefVariant, Plugin, PluginCx, VariantOf};
pub use proc_macro2;
pub use quote;
pub use run::{Generated, Run, generate_run};
pub use rust_type::{Role, RoleView, RustType, Shape};
pub use smear_compiler::graphqlx;
pub use spans::{SpanKind, SpanPart, SpanPlace, SpanSource, SpanTable};
pub use syn;
pub use tokora::diagnostic;
pub use types::layer::Layer;
pub use vitrina_codegen;
pub use written::{MemberState, Written, WrittenDef, WrittenMember, WrittenVariant};

mod agree;
mod base;
mod code;
mod cx;
mod docs;
mod downstream;
mod driver;
mod externs;
mod facts;
mod generator;
mod graph;
mod held;
mod interfaces;
mod items;
mod keyword;
mod kinds;
mod locate;
mod names;
mod options;
mod outline;
mod owners;
mod plan;
mod plugin;
mod print;
mod run;
mod rust_type;
mod safe_ident;
mod spans;
#[cfg(test)]
mod steps;
#[cfg(test)]
mod test_support;
mod tree;
mod types;
mod values;
mod waivers;
mod walk;
mod written;
