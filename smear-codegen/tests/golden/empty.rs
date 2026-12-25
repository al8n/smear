/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter this schema reads as `T!`, and that this tree does
/// not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }` in
/// this crate, or in the crate that defines `MyType`.
pub enum Scope {}
