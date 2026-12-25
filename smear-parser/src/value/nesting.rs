//! Releasing a nested value without a native frame per level.
//!
//! # The defect this exists to remove
//!
//! A value tree owns its children, so the `Drop` glue the compiler generates for one descends
//! **one native frame per level of nesting** and there is nothing at the bottom to stop it. Nothing
//! measured the depth on the way in, so nothing can refuse on the way out: releasing a value is not
//! a fallible operation and there is no diagnostic to return. The process aborts.
//!
//! Measured on `aarch64-apple-darwin`, unoptimised, against the generated glue: **175 bytes of
//! frame per level**, so a value 11 967 lists deep released on libtest's default 2 MiB test thread
//! and 11 968 aborted with `SIGABRT`; on an 8 MiB thread the boundary was 47 722 / 47 723. The
//! numbers are a property of the host and the build. The *shape* is not.
//!
//! # Why the parser's nesting ceiling is not the answer
//!
//! [`MAX_NESTING_DEPTH`](smear_lexer::MAX_NESTING_DEPTH) refuses a parse past 24 brackets, and a
//! parse is a recursive descent whose frames are an order of magnitude fatter than the drop glue's
//! — measured in `smear-lexer`'s own header at roughly 4 KiB per level, against the 175 bytes here.
//! So a value that **came from the parser** can never be deep enough for its release to matter: the
//! parse gives out first, by a factor of more than twenty, whatever the ceiling is set to.
//!
//! That argument does not reach this tree, and the reason is the whole of why this module exists.
//! A value is the *driver's* — a `graphql_proto::Values::Value` a resolver returned, an entry in a
//! draft §7.1.7 `extensions` map, a request-error result's payload. Every constructor these
//! carriers need is public, so building one 100 000 deep is safe code that no parser saw. It was
//! measured going the whole way: an execution result whose `extensions` map held a deep value
//! **wrote its response out whole** — 40 050 bytes, the writer's own bound holding — and the
//! process then died in the executor's release of the map.
//!
//! # Where the release lives, and why it is not on the enum
//!
//! The obvious place for a hand-written `Drop` is the value enum, which is the type every cycle in
//! these trees passes through. It was written there first and it works. **It also deletes about a
//! hundred public methods**, and that is a fact about the language rather than about the code:
//! `E0509` forbids moving a payload out of a type that implements `Drop`, so an enum that carries
//! one loses every by-value `unwrap_*` and `try_unwrap_*` `derive_more` generates for it, and its
//! `IntoSpan` can no longer reach a span by matching itself apart.
//!
//! `E0509` fires on **the type that implements `Drop`**, not on a type one of whose *fields*
//! implements it. So the release lives here, on [`Nested`] — the container the grammar's recursive
//! positions sit behind — and the six value enums declare no `Drop` at all. Their derives, their
//! owned `unwrap_list(self)`, their `IntoSpan` bodies and their destructuring are exactly what they
//! were.
//!
//! It also leaves the walk nothing to put together again. The containers of children are taken out of
//! a node where it lies, by [`Nestable::unlink`], and what is left of the node is shallow: the glue
//! that its derive wrote releases it.
//!
//! # What makes it expressible at all
//!
//! **Every recursive position the value grammar forms sits behind a container** — a list's
//! elements, a set's members, an object's fields, a map's entries. That is what gives the release a
//! type to hang a `Drop` on, and a slot that it can empty with nothing to put back. That sentence
//! has to name the grammar, and the next section is why.
//!
//! The *type* grammar does not have that property, which is why this module exports two shapes
//! rather than one. `graphql::ast::Type` nests through a single owned `Box`, and `graphqlx`'s
//! nests through one as well plus a generic-argument container; [`Nest`] covers the owned-pointer
//! positions and [`Nested`] covers the container ones, over one walk and one [`Nestable`].
//!
//! A recursion through a *single* owned value has no such door, and [`Nest`] is the answer to it:
//! `ty::Type`'s `List(Box<ListType<Self>>)` is the shape, there is no container in that cycle, and
//! a `Drop` written on the `Type` enum could not be written at all. Not merely at the price of
//! `E0509` — it is *unexpressible in safe code*, and the reason is worth stating because it is the
//! same fact from the other side. `Drop::drop` is handed `&mut self`, and unlinking that chain
//! means taking the `Box` out of the `List` arm; taking anything out of a `&mut` place requires a
//! value to leave behind, and every `Type<Name>` needs either a `Name` or another `Type` to build.
//! There is nothing to put back. An empty `Vec` is a value to leave behind; a `Box` has no
//! equivalent, which is what the sentence above means by *door*.
//!
//! So the single-child cycle gets a container-shaped thing of its own. [`Nest`] holds
//! `Option<P>`, which is a slot [`Option::take`] empties for free, and it carries the same
//! relocated [`Drop`] for exactly the same reason: the enum keeps every derive, every by-value
//! `unwrap_*`, and an `IntoSpan` that still matches itself apart.
//!
//! # What the guarantee ranges over, and where it stops
//!
//! Everything above is a statement about the recursive positions **these types form themselves**.
//! Over that set it is exact: a value that nests through a list, a set, an object or a map is
//! released in constant native stack at any depth, on all six enums, and the grammar reaches a
//! recursive position by no other route. "Constant" is this crate's own stack use: a caller's
//! payload destructor costs whatever the caller shaped it to cost, once per node and never
//! multiplied by the tree's depth — see [`Leaf`].
//!
//! It was not a statement about what a caller puts in a payload parameter, and for every payload
//! that can reach a value tree it now is. These types are generic, and the parameters that reach
//! one used to carry no bound at all, so a caller could instantiate one with a type that owns a
//! node. That builds a cycle
//! which never passes through a container: a value enum is *on* the cycle, but by an arm this loop
//! correctly releases as a leaf, so [`Nested`] is not in it and cannot see it. Releasing one
//! descends the derived glue of the caller's own type, one native frame per level, exactly as it
//! did before this module existed. Measured on `aarch64-apple-darwin`, unoptimised, on chains
//! threaded through a `Name`'s source: through an object field's name, 1 000 released and 20 000
//! aborted; through the `Variable` arm, which spends fewer frames per level, 20 000 released and
//! 100 000 aborted. It was tracked as `al8n/smear#176`, and it was **not** a regression —
//! the same chain aborted identically before this branch, and the enum-side `Drop` this module
//! rejected would not have helped, because the recursion is in the caller's own glue rather than in
//! anything either design owns.
//!
//! **[`Leaf`] is what closes it for `S`, and it is an obligation rather than a fence.** A source
//! representation now has to say that dropping it reaches no node of any of these trees, and it
//! says so by an impl
//! the caller writes; the bound sits on the four doors an outside `S` reaches a tree position
//! through, all of them on `Name`. The guarantee's sentence therefore has an
//! end: the release covers every recursive position the grammar produces **and** every leaf,
//! because a leaf is a type that has asserted it is one.
//!
//! **What it does not do is check the assertion, and that residual is the caller's in both of its
//! forms.** One is a false `impl Leaf for Mine {}`. The other is smuggling a value tree into a
//! backing this crate does support — `bytes::Bytes::from_owner` retains an arbitrary owner and
//! drops it through a vtable, and `packvec`'s `from_owner` does the same through its shared storage — which is the same act
//! by a different keystroke: the holder stating something about their own drop glue that is not
//! true. The impls here assert that a backing's *ordinary* values own no tree, which is what those
//! types are for; they do not assert that a holder cannot force one in. Neither form is
//! preventable by a bound, and withdrawing the impls would tax every consumer doing the ordinary
//! thing without stopping either. See [`Leaf`]'s own header, and
//! `smear/tests/leaf_obligation.rs` for the abort measured in a child process.
//!
//! **The payload's own destructor is outside the guarantee too, and by design.** [`Leaf`] promises
//! that dropping the payload reaches no node of these trees; it does not promise that dropping it
//! is shallow. A downstream `Deep(Option<Box<Deep>>)` is an honest `Leaf` whose own glue spends a
//! frame per link. What this crate guarantees is that **its** release adds O(1) native frames per
//! node — each leaf destructor and each lower-ranked release called once, sequentially, returning
//! before the next — so a payload of depth *k* at every name in a tree of depth *d* costs O(*k*)
//! once per node and never O(*d* × *k*): the tree's depth is on the heap, and only one payload's
//! worth of stack is live at a time. Bounding *k* is the holder's, the same line the crate draws
//! for an owner-erasing constructor.
//!
//! `Span` and `I` were the same hole at a different parameter and are closed the same way; the
//! derivation below names each door.
//!
//! **Sealing does not address this and never could.** [`Nestable`] being sealed decides *who may
//! implement the trait*. That is why `T` in `Nested<T>` can only be one of this crate's own
//! elements, and over that parameter it is complete. It decides nothing about *what a payload may
//! be*, and a payload is where a caller's type gets in. [`Leaf`] reaches the payload precisely
//! because it is *not* sealed: the obligation is about the implementor's own destructor, so the
//! implementor is the only one who can take it.
//!
//! ## Which parameters, derived from the tree rather than named from one witness
//!
//! **Owned by value and reachable through a public constructor.** These were the ways in, and each
//! is now listed with the doors that carry the bound:
//!
//! * `S`, the source representation, on all six value enums. `Name<S>` owns its `S`, so `S`
//!   reaches a live tree through an object field's *name* slot on every one of the six, and
//!   through the `Variable` arm on the three that have one. **Closed by [`Leaf`]**, at the four
//!   doors that carry an outside `S` into a `Name`: `Name::new`, the
//!   `From<Ident<S, Span, Lang>>` impl, the [`FromComponents`](tokora::types::recovery::FromComponents)
//!   impl and the [`ErrorNode`](tokora::error::ErrorNode) one. Four, and the list is closed
//!   because the field is private and there is no `DerefMut`, no `_mut` accessor and no other
//!   `From`. The `String`, `Float`, `Int`, `Enum` and `Null` leaves own an `S` too, and are not
//!   doors for a second reason that still holds: their constructors are `pub(crate)` and they
//!   expose no `From`, no `FromComponents` and no `ErrorNode` either.
//! * `Span`, on the GraphQLx pair — the only pair that leaves it a parameter rather than pinning it
//!   to `SimpleSpan`. Every carrier in that dialect holds a `Span` by value and every one of their
//!   constructors is public, so this is the widest of the three. **Closed by [`Leaf`]**, at the
//!   eight shared carrier constructors that seat a span in a value tree —
//!   `VariableValue::new`, `ObjectField::new`, `Object::new`, `List::new`, `Set::new`,
//!   `MapEntry::new`, `Map::new`, `DefaultInputValue::new` — plus the same four doors on `Name`,
//!   whose `Ident` holds the span. Widest by surface and cheapest by cost: every production in
//!   this crate instantiates `Span` as `SimpleSpan` even in the dialect that leaves it a
//!   parameter, so the whole axis was carried by one impl and raised no new where-clause.
//! * `Name` and `Span` on `ObjectField`, and `Span` on `MapEntry`: the same parameters seen from
//!   the carrier instead of from the enum. `ObjectField`'s `Name` is exactly the slot its own
//!   [`Nestable::unlink`] releases as a leaf.
//!
//! **Nameable, bounded, and not reachable today anyway:**
//!
//! * `I`, the integer width on the materialised pair. `IntValue` owns it by value, but
//!   `IntValue::new` is `pub(crate)` and no public item returns one, so a caller can write
//!   `InputValue<S, MyInt>` and has no way to build the `Int` arm that would hold a `MyInt`. That
//!   is a fact about one constructor's visibility rather than about the type, and it stops holding
//!   the day the constructor is published. **Bounded anyway**, at `IntValue::new` and at every
//!   other scalar leaf's `pub(crate)` constructor, so that publishing one is a change to its
//!   visibility and nothing else. The bound closes no reachable hole today; what it buys is that
//!   the day there is one, the analysis does not have to be done again under time pressure.
//!
//! All three payload parameters are therefore leaves by obligation, and the sentence the release's
//! guarantee ends on is complete: every recursive position the grammar produces, and every leaf,
//! because a leaf is a type that has said it is one.
//!
//! ## The other four trees, and why the set is derived rather than listed
//!
//! **There are five trees, and the value one is not special.** The set is exactly the types
//! implementing [`Nestable`] — that is what "released iteratively" means here — and it is five
//! families: the six **value** enums, both dialects' **type** references, both dialects'
//! **selections**, GraphQLx's **use trees**, and GraphQLx's **module items**. Every one of them
//! releases its payload positions as leaves, so every one needs the same promise about them.
//!
//! This was learned the expensive way. Three consecutive rounds each closed one door — the value
//! `S`, then the value `Span` and `I`, then the type `Span` — and each time an adversarial review
//! came back with another instance of the same shape, because each repair was aimed at the last
//! finding rather than at the property. The table below is the property.
//!
//! * **Type tree, `Span`** — `NamedType`, `ListType`, `TypeGenerics`, `DefinitionTypePath`, each
//!   owning one by value: four constructors, all bounded.
//! * **Type tree, `Name`** — and this is the one parameter no alias pins. `graphql::ast::Type`,
//!   `RcType` and `ArcType` take the name payload as *their own* type parameter, so a caller
//!   supplies it directly and `NamedType`'s `Name` arm is a leaf to the walk. Bounded at
//!   `NamedType::new`.
//! * **Selection tree, `Span`** — `Alias`, `TypeCondition`, `FragmentSpread`, `InlineFragment`,
//!   `SelectionSet`, `Field`, each owning one by value: six constructors, all bounded. An inline
//!   fragment owns a nested set and a field an optional one, so selections nest exactly as values
//!   do.
//! * **Use tree, `S` and `Span`** — `UseTree::new`, the one door that seats either: a group holds
//!   trees, and every name, path and string source a tree holds is dropped in place. Bounded.
//! * **Module item tree, `S` and `Span`** — `ModDefinition::new`, the door that seats a module's
//!   own name, description and span and puts its items where the walk reaches them. Bounded, and
//!   every item in a module shares the module's `S` and `Span`, so the bound reaches each of them.
//!   **This tree has a residual the other four do not**, and it is stated rather than closed: the
//!   definitions and extensions an item holds are carriers, shared with GraphQL or GraphQLx's own,
//!   whose constructors take no bound, so a caller who builds a `Nested` of items directly, without
//!   a module, can seat a `Span` of its own in them, and the `Ty` parameter is bounded nowhere —
//!   the default is the type tree's own node, which no bound can tell from a payload. A caller who
//!   instantiates either with a type that owns a module builds a recursion this release does not
//!   see, which is `al8n/smear#176`'s shape at a door this tree does not own.
//!
//! Each list is closed on the same evidence as `Name`'s four: private fields, and only `AsSpan`,
//! `IntoSpan` and `IntoComponents` — which read out and never put back. No `From`, no
//! `FromComponents`, no `ErrorNode`, no `Default`. The one `DerefMut` in either module is
//! `Alias`'s, and it hands out the `Name` the carrier already holds rather than admitting a new
//! payload, so it seats nothing a bounded constructor did not.
//!
//! **The rule, and the argument it replaced.** *Every generic parameter that a [`Nestable`] type
//! owns and drops in place — rather than gives to the walk — takes the bound at every public
//! door, with no exemption from a type alias.*
//!
//! The earlier version of this paragraph excused `Directives`, `Arguments`, `Alias`,
//! `TypeCondition` and `FragmentName` on the grounds that "every dialect alias pins them to this
//! crate's own types". **That argument is wrong in kind and an adversarial review used it.** An
//! alias pins what the *dialect* constructs; it says nothing about what a caller can construct
//! through the public generic constructor the alias is written over. `ObjectField::new` is public
//! and generic in `Name`, and the walk drops that name in place, so `Name` was a door however
//! thoroughly `graphql::ast::ObjectField<S>` pinned it. It is bounded now.
//!
//! **What makes a parameter a door is a mechanism, not an alias.** [`Nested::new`] is public and
//! [`Nestable`] is sealed, so the set of things this crate's release can be handed is exactly the
//! sealed impl list. For each of those, a parameter it owns and drops in place is reachable:
//!
//! * `ObjectField<Name, Value, Span>` — `Value` is what the walk goes on with; **`Name` and `Span` are
//!   dropped in place and both take the bound**.
//! * `MapEntry<Key, Value, Span>` — `Key` and `Value` are both [`Nestable`] and both gone into,
//!   so neither is a payload; `Span` is dropped in place and takes the bound.
//! * the six value enums, both `Type` families, both `Selection`s and `UseTree` — their
//!   parameters are `S`, `Span` and `I`, bounded at the doors that seat them.
//! * `TypeSystemItem` — `S` and `Span` are bounded where a module seats them, and its residual is
//!   the bullet above.
//! * `Absent<N>` is uninhabited.
//!
//! A carrier that is **not** `Nestable` — `Alias`, `TypeCondition`, `FragmentSpread`,
//! `InlineFragment`, `SelectionSet`, `Field`, `List`, `Set`, `Object`, `Map`, `VariableValue`,
//! `DefaultInputValue` — cannot be handed to a [`Nested`] or a [`Nest`] at all, so the only way one
//! is dropped by this release is inside an enum arm. What fixes the type there is *the enum's own
//! definition*, which is a type-level fence rather than a re-export: `Selection`'s `Field` arm
//! names `Field<S, Span>`, and no instantiation of `Selection` can put anything else in it.
//!
//! (Those generic carriers also happen not to be publicly nameable — `mod value` and
//! `mod selection` are private and export only the traits. That is a second line and deliberately
//! not the argument, because it is a re-export decision and re-export decisions are exactly what
//! the paragraph above got wrong.)
//!
//! `Type`, `Key`, `Value`, `Selection` and `T` in [`Nested`] are the nodes themselves, reached by
//! sealing. `Container` is the axis [`Nested`]'s own header closes, on shape rather than on a
//! bound.
//!
//! GraphQLx is where `Span` was reachable every time, for one reason repeated: it is the only
//! dialect that leaves `Span` a parameter rather than pinning it to `SimpleSpan`.
//!
//! **Structurally unable to hold a node, so not on the list at all:**
//!
//! * `Lang`, the dialect marker on every shared carrier: `?Sized` and held only as `PhantomData`,
//!   and pinned to `GraphQL` or `GraphQLx` by the aliases besides — two independent reasons.
//! * `S` in `BooleanValue`, alone among the leaves, which is `PhantomData<S>` with no `S` field.
//!   That one arm cannot own a node even at a caller-chosen `S`; the other six are why the enum
//!   still can.
//! * The element parameters of `List`, `Set`, `Object` and `Map`. Each is `PhantomData`, and what
//!   those carriers actually own is their `Container`.
//! * `T` in `Nested<T>`, and the `Nestable`-bounded halves of `ObjectField` and `MapEntry`. These
//!   are the parameters sealing does reach, and over them it is airtight.
//!
//! The `Container` parameter is unbounded and owned and is still not a way in, for a reason that is
//! about shape rather than about a bound — see [`Nested`]'s own header below.
//!
//! # What this did to the ceiling, which is not what it looks like
//!
//! `Drop` is one of three generated impls that descend one frame per level; the derived `Debug`
//! and the derived `Clone` still do. **So this module did not lower a ceiling. It removed the only
//! member of the three that fires without a call being made.** For anyone who formats or clones a
//! value, the binding ceiling was already the smaller of those two, before any of this: measured on
//! the same host and the same 2 MiB thread, `Debug` aborts at **2 270** levels and `Clone` at
//! **1 711**, against the recursive release's **11 968**. Release is not a call anyone makes — it
//! happens to whoever holds the value, on scope exit, on unwind, in an executor's teardown of its
//! own map, and it can be neither caught nor refused. That is why it went first, and it is the
//! whole of what "unavoidable" bought.
//!
//! The relocation's own charge, stated rather than left out: putting a container in the cycle adds
//! a frame to the two recursions that remain. Re-measured after it, `Debug` aborts at **2 231** and
//! `Clone` at **1 626** — those chosen-call ceilings came down about 2% and 5%. A consumer who
//! neither formats nor clones had 11 968 and now has none; a consumer who does either is a few
//! percent worse off on a ceiling it already had. The repair for those two also lands here rather
//! than on the enums — [`Nested`]'s own `Debug` and `Clone` can walk a subtree iteratively without
//! any derive noticing — so this is where they get cheaper to fix, not harder.
//!
//! ## The same charge on [`Nest`], measured in both profiles rather than one
//!
//! The pointer wrapper adds a forwarding frame to the same chosen calls, and on
//! `graphql::ast::Type` it was measured instead of inferred: one child process per depth on an
//! 8 MiB thread, `aarch64-apple-darwin`, bisected to the last level at which the child still
//! returned, three runs a cell and every cell stable to the level.
//!
//! | | base, debug | here, debug | base, release | here, release |
//! |---|---|---|---|---|
//! | `Type::clone` | 16 932 | 15 906 (**-6%**) | 131 253 | 131 253 (**0**) |
//! | `Type == Type` | 34 994 | 29 162 (**-17%**) | > 67 108 864 | > 67 108 864 (**0**) |
//! | `Type` `{:?}` | 12 495 | 12 495 (**0**) | 15 438 | 15 438 (**0**) |
//!
//! **In release there is no charge at all, on any of the three.** The forwarding impls are inlined
//! away, and `==` is not bounded by a stack in either build: 67 108 864 levels returned on both
//! sides, which 8 MiB cannot hold at a *tenth* of a byte per level, so that recursion is not on
//! the stack at all once the optimiser has it. The percentages above are a debug-build charge and
//! nothing else, and they are what a `cargo test` run sees.
//!
//! What narrowed all three is `#[inline(always)]` rather than `#[inline]` on [`Nest`]'s forwarding
//! `clone`, `fmt`, `eq`, `hash`, `as_ref` and `deref`: rustc's MIR inliner honours it at
//! opt-level 0, where a plain `#[inline]` is a hint to a pass that is not running. Without it the
//! debug column reads 14 581 / 27 627 / 12 204. The `clone` row then took a second frame off by
//! writing [`Option::clone`] out as the match it is — 14 997 to 15 906 — for the reason that impl
//! records.
//!
//! **[`Nest::get`] is deliberately not `#[inline(always)]`, and that is a measurement rather than
//! an oversight.** It is the one of the seven with a branch and an `unreachable!` in its body, so
//! inlining it does not remove a frame — it grows every frame that is itself paid once per level.
//! With `inline(always)` on `get` as well, `==` fell to 24 996 and `{:?}` to 11 927: worse than
//! this table, and worse than doing nothing at all.
//!
//! ### Why only `clone` got the second repair
//!
//! The question was put to all six forwarding impls and the answer is that **`clone` is the only
//! one whose `Option` access costs anything.** `Option::clone` builds its `Some` *around* the
//! inner clone, so its frame is live for the whole recursion beneath it — one per level. `fmt`,
//! `eq`, `hash`, `as_ref` and `deref` reach the pointee through [`Nest::get`], which hands back a
//! reference and returns; its frame and `Option::as_ref`'s are both popped *before* the recursive
//! call is made, so neither is on the stack per level. That the `{:?}` row already sits exactly on
//! its base is the same fact read off the table.
//!
//! It was tested rather than argued. Rewriting `eq`, `fmt` and `hash` to match `self.inner`
//! directly — no `get`, no `Option` method — made both measurable rows **worse**: `==` fell to
//! 26 245 and `{:?}` to 12 204. The extra match arms grow the frame the derived impl pays once per
//! level, and they buy back a frame that was never per-level to begin with. It is the `get`
//! result above, from the other direction: what costs on this stack is the size of the frame that
//! recurses, not the number of calls made and returned from before it does.
//!
//! # What the walk costs
//!
//! **It asks for no memory**, whatever the shape of the tree. So a tree in a caller's arena is
//! released without a word to the heap, and a release cannot fail for lack of memory.
//!
//! **No node moves**, but for one behind a pointer. An element is visited where the tree allocated
//! it, and what is taken out of it is its container of children: the words of a `Vec`, whatever that
//! holds. A container of leaves costs one look at each element beside the derived glue.
//!
//! What the walk has to come back to, a container that has an unvisited element left, it leaves **in
//! the tree itself**: the node whose children it goes on with has an empty slot now, and that keeps
//! it. The walk holds two containers, the one in hand and the one above it, and each of those above
//! lies in a slot of the one below it. So the tree is a tree at each step, and where the destructor of
//! a payload panics, what is left of it is released as every tree is.
//!
//! In a tree of values a slot may be of another kind than what it is to keep: a list's is one for
//! nodes, and an object's one for fields. Then the node is made anew, with the slot that it takes: see
//! [`Nestable::remade`].
//!
//! A chain of single children, through pointers or through containers of one element, keeps nothing
//! anywhere: a container is given back as soon as the last of its elements was visited.

use core::{
  alloc::Allocator,
  convert::Infallible,
  fmt,
  marker::PhantomData,
  mem::ManuallyDrop,
  ops::{Deref, DerefMut},
  slice,
};

use std::{alloc::Global, boxed::Box, rc::Rc, sync::Arc, vec::Vec};

use smear_lexer::tk::{
  Context,
  alloc::NewIn,
  combinator::repetition::{Allocated, Capacity, DelimiterHandler, SeparatorHandler},
  input::{Sp, Tok},
};
use tokora::span::Spanned;

mod sealed {
  /// Closes [`Nestable`](super::Nestable) to this crate.
  ///
  /// The trait is `pub` because it is a bound on [`Nested`](super::Nested)'s *definition* and so
  /// reaches the public signature of every value carrier. It is sealed because an outside
  /// implementation would be handed the release's invariant to keep — see
  /// [`Nestable::unlink`](super::Nestable::unlink) — and an `unlink` that
  /// handed nothing over for a container is the defect back again with a longer path to it.
  ///
  /// **What sealing buys is that one thing.** It fixes the set of elements a
  /// [`Nested`](super::Nested) can hold, so the loop's invariant is kept by code in this crate and
  /// nowhere else. It does not fix what those elements' *payload parameters* may be, and a caller
  /// who instantiates one with a type owning a node builds a recursion the loop never sees — the
  /// module header derives which parameters those are.
  pub trait Sealed {}
}

pub(crate) use sealed::Sealed;

/// A type whose release cannot reach a node of any tree this crate releases iteratively.
///
/// # The contract
///
/// Implementing this asserts one thing, and it is a statement about [`Drop`] rather than about
/// shape: **dropping a value of this type runs no destructor that reaches a node of any tree this
/// crate releases iteratively.** The type is a leaf of the tree, not a branch. Nothing else is
/// promised and nothing else is required — a `Leaf` may own heap memory, may have a destructor of
/// its own, may be arbitrarily large. What it may not own, at any depth, is one of this crate's
/// nodes.
///
/// **"Any tree" is five of them and the list is derived rather than remembered.** The trees with
/// an iterative release are exactly the types implementing [`Nestable`]: the six **value** enums,
/// both dialects' **type** references, both dialects' **selections**, GraphQLx's **use trees** and
/// GraphQLx's **module items**. Each releases its payload positions as leaves, so each needs the
/// same promise about them, and a payload that reaches a `Type` node or a `Selection` node breaks
/// the release exactly as one reaching an `InputValue` does.
///
/// **A `Leaf` reaches no node of this crate's trees; it says nothing about the payload's own
/// stack use, which is the holder's.** Nothing here bounds the depth of the implementor's *own*
/// destructor. A downstream `Deep(Option<Box<Deep>>)` holds no node of any of these trees, so it
/// is an honest `Leaf` — and dropping one still spends a frame per link, because that is the
/// shape the holder gave it. What this crate guarantees is that its release adds O(1) frames per
/// node on top of whatever the payload costs, and that the two never compound: a `Deep` of length
/// *k* at every name in a tree of depth *d* is O(*k*) once per node, not O(*d* × *k*). Bounding
/// *k* is the holder's, exactly as an owner-erasing constructor is.
///
/// **A node of a lower-ranked tree is not a leaf, and does not need to be.** An `InputValue` in a
/// selection's argument list is not a `Leaf` and never will be; it is dropped where it is found
/// because its own release is iterative, which is a different permission with a different proof —
/// [`Nestable::unlink`] states it and [`Nestable::RANK`] makes it checkable. This trait's
/// sentence stays exact because it is about payloads a caller supplies, not about the crate's own
/// nodes.
///
/// The sentence used to name only the value tree, which made a type owning nothing but `Type` or
/// `Selection` nodes a *conforming* `Leaf` that still aborted the process. That was an
/// adversarial review's finding and it is why the obligation is written over the property now
/// instead of over the tree the issue happened to be reported against.
///
/// The bound is on the source representation `S` at the four doors listed below, and it is what
/// completes [`Nested`]'s guarantee. That guarantee used to range over *the recursive positions
/// the grammar forms*, and stopped there: `S` carried no bound at all, so a caller could
/// instantiate it with a type owning an `InputValue` and build
/// a cycle that runs through an arm [`Nestable::unlink`] correctly releases as a leaf.
/// [`Nested`] is not on that cycle and cannot see it, so releasing one descended the caller's own
/// derived glue at one native frame per level and aborted the process. Measured unoptimised on
/// `aarch64-apple-darwin`, on a chain threaded through the `Variable` arm: 20 000 released,
/// 100 000 aborted. `al8n/smear#176`.
///
/// A leaf is now a type that has **said** it is one, so the sentence has an end: the release
/// covers every recursive position the grammar produces *and* every leaf, because the only types
/// that may sit in a leaf position are the ones that took this obligation.
///
/// # Why a marker a caller may implement, and not a sealed trait
///
/// Because `S` being open is the point of it. The shipped instantiations are borrowed slices, but
/// a driver assembling a value tree by hand wants an owned representation — `bytes::Bytes`, an
/// interned handle, a reference-counted buffer — and the issue's second direction, a *sealed*
/// source trait, would foreclose every one of them to close a hole none of them opens. Sealing
/// decides who may implement a trait; here the answer has to be *anyone*, because the obligation
/// is about the implementor's own destructor and only the implementor can know it.
///
/// So this is an obligation taken in the open rather than a fence. `impl Leaf for Mine {}` is one
/// line and it is a claim its author is answerable for — see the residual below, which is what
/// happens when the claim is false.
///
/// This is the opposite choice from [`Nestable`], deliberately. That trait is sealed because an
/// outside implementation would be handed *this crate's* loop invariant to keep, and an
/// `unlink` that handed nothing over for a container is the defect back with a longer path
/// to it. Sealing reaches the implementors of `Nestable`; it never reached their payload
/// parameters, which is the gap this trait closes and the module header derives.
///
/// # Why not `Copy`, which would have needed no impl at all
///
/// A `Copy` type cannot implement [`Drop`] (`E0184`) and every field of one is itself `Copy`, so
/// `T: Copy` really does imply that dropping a `T` runs nothing. A blanket
/// `impl<T: Copy> Leaf for T` was therefore sound, and it is not what ships, for two reasons that
/// are both about what the crate must be able to add.
///
/// **The orphan rule makes the owned representations this crate's to declare, and they are not
/// `Copy`.** `String`, `Vec<u8>`, `Box<str>`, `Rc<str>`, `Arc<str>` and `Cow<'_, str>` are foreign
/// types and `Leaf` is a foreign trait, so no downstream can write those impls; they have to be
/// here. Every one of them collides with a `Copy` blanket — coherence cannot see that `String` is
/// not `Copy`, so the overlap is rejected (`E0119`) rather than resolved. The blanket and the
/// impls a downstream actually needs are not compatible, and the impls win.
///
/// **It would also foreclose the crate's own next impl.** With the blanket in place, adding
/// `Leaf` for any non-`Copy` foreign type later is a coherence break rather than an addition — so
/// the form that costs nothing today permanently withholds exactly the impls only this crate can
/// provide.
///
/// And `Copy` is the wrong sentence besides. This trait says *the release reaches no node*;
/// `Copy` says *there is no release at all*. The second implies the first and is strictly
/// narrower, so naming it in the bound would advertise a requirement the contract does not have —
/// `bytes::Bytes` is a perfectly good leaf and will never be `Copy`.
///
/// The primitives below are the part of that blanket which does not collide, written out.
///
/// # Where the obligation is taken
///
/// On every door through which a payload reaches a value-tree position, and the doors were
/// enumerated rather than guessed. There are three such payloads — the module header derives that
/// list from the tree — and all three are closed.
///
/// **`S`, the source representation: four doors, all on `Name`**, which is the only carrier in a
/// tree position whose `S` an outside caller can supply. `Name::new`,
/// `From<Ident<S, Span, Lang>>`, [`FromComponents`](tokora::types::recovery::FromComponents) and
/// [`ErrorNode`](tokora::error::ErrorNode). The list is closed because the field is private and
/// there is no `DerefMut`, no `_mut` accessor and no other `From`.
///
/// **`Span`: the eight shared carrier constructors**, plus the same four on `Name`. Every carrier
/// a value enum's arm holds owns a `Span` by value — `VariableValue::new`, `ObjectField::new`,
/// `Object::new`, `List::new`, `Set::new`, `MapEntry::new`, `Map::new` and
/// `DefaultInputValue::new` — and every one of them is public. This is the wider surface of the
/// two, and it is the GraphQLx pair that makes it reachable: that pair is the only one leaving
/// `Span` a parameter rather than pinning it to [`SimpleSpan`](tokora::SimpleSpan).
///
/// **`I`, the materialised integer width**, at `IntValue::new` — which is `pub(crate)`, so this
/// bound closes nothing today and is not there for today. `I` is nameable, and what holds it shut
/// right now is one constructor's visibility rather than the bound; the bound is written anyway so
/// that publishing that constructor is a one-line change rather than a one-line change plus this
/// analysis again. Its sibling `FloatValue::new` and the seven other scalar leaves carry it too,
/// for the same reason and at the same price.
///
/// The bound is on the doors and **not** on the value enums, and that was measured rather than
/// assumed. On the enums it is a well-formedness requirement, so it also lands on every generic
/// that merely *names* one: 3 408 errors in this crate alone, against 27 for the doors, because
/// this crate's own productions are generic over `Src` and name the tree everywhere. Both
/// placements close the same hole; one of them is a superset of the other.
///
/// `Span` cost less than either, and the asymmetry is worth recording: bounding all twelve of its
/// doors produced **zero** errors in this crate beyond the ones `S` had already raised, because
/// every production instantiates `Span` as `SimpleSpan` even in the dialect that leaves it a
/// parameter. One impl carried the whole axis.
///
/// # What the obligation composes over
///
/// A carrier that sits in a leaf position has to answer the same question its payload does, so the
/// impls for this crate's own carriers are **conditional rather than blanket**: a
/// `Name<S, Span, Lang>` is a leaf exactly when `S` and `Span` are, a `Path` exactly when its span
/// and its segment container are, a `Vec<T>` exactly when `T` is. That is what lets `S` and `Span`
/// be closed at their own doors and still reach the places they are wrapped — GraphQLx's `Int`
/// leaf holds a `LitInt<S>` and its `Enum` leaf a whole `Path`, neither of which is the parameter
/// a caller wrote.
///
/// It is also why none of those impls reopens the defect. `Vec<T>` and `Box<T>` are leaves only
/// under `T: Leaf`, and an `InputValue` is not a `Leaf`, so the issue's
/// `Option<Box<InputValue<Source>>>` gains nothing from them.
///
/// # What this crate's own impls assert, and what they do not
///
/// The impls below cover the source backings this crate supports first-class — borrowed slices,
/// the owned text and byte buffers, and every backing that has a feature here. A consumer using
/// one of them writes nothing: the crate does not ask them to wrap a `Bytes` in a newtype to be
/// allowed to parse into an AST.
///
/// **What those impls assert is that the backing's ordinary values own no node of any tree.** A `Bytes`
/// is a refcount into a buffer, a `HipByt` is a buffer or a borrow of one, a `String` is bytes —
/// that is what these types are for and what every value built from bytes is.
///
/// It is not a claim that such a type is *incapable* of holding a tree, and two of the backings
/// hand their holder a door that can: `bytes::Bytes::from_owner` moves an arbitrary caller value
/// into the `Bytes` and drops it through a vtable, and `packvec`'s `Vec::from_owner` and `Utf8Vec::from_owner` do the
/// same through shared storage. Each impl below names its own door.
///
/// A caller who puts a value tree inside such an owner and then seats the result has broken the
/// obligation with their own hands — the same residual as writing a false impl, reached by a
/// different keystroke, and recorded as the same thing below. Withdrawing the impl would not stop
/// them; it would only tax every consumer who does the ordinary thing.
///
/// A **conditional** impl asserts nothing at all and needs no such reading.
/// `impl<T: Leaf> Leaf for Vec<T>` forwards the question, which is why the containers, the
/// pointers and both span representations are written that way.
///
/// # The residual, which is what an obligation is
///
/// A bound cannot check a claim, only record who made it. **The residual is a caller who makes a
/// false one**, and there are exactly two keystrokes for it: writing `impl Leaf for Mine {}` over
/// a type that does own a node of one of those trees, or smuggling one into a supported backing through an
/// owner-erasing constructor like `bytes::Bytes::from_owner`. Both are the same act — the holder
/// asserting something about their own drop glue that is not true — and both get the abort back,
/// unchanged and at the same depth.
///
/// Neither is something a bound can prevent, because in both the caller has more information than
/// the type does and has chosen to state it wrongly. What the trait buys is that the statement
/// now exists and has an author.
///
/// **The abort itself is measured rather than argued.** `smear/tests/leaf_obligation.rs` builds
/// the witness with the lying impl in a child process and reads the child's exit status, because
/// `SIGABRT` is not a panic and no `#[should_panic]` sees it.
///
/// What changed is not that the abort became impossible. It is that reaching it now takes a line
/// of the caller's own code asserting the thing that is false, in place of a type parameter that
/// said nothing.
#[cfg_attr(
  feature = "graphql",
  doc = r##"
# The fence, and the two controls that make it readable

The issue's witness, in the shape the slice tree takes it. `Source` owns an
`InputValue` parameterised by itself, which is the cycle
[`Nested`] is not on; without an impl of this trait the chain can no longer be built, and the
refusal lands at the constructor rather than at the abort.

```compile_fail,E0277
use smear_parser::graphql::ast::{InputValue, Name, VariableValue};
use tokora::SimpleSpan;

#[derive(Debug, Clone, PartialEq)]
struct Source(Option<Box<InputValue<Source>>>);

let mut cur = Source(None);
for _ in 0..3 {
  // error[E0277]: the trait bound `Source: Leaf` is not satisfied
  let name: Name<Source> = Name::new(SimpleSpan::new(0, 1), cur);
  cur = Source(Some(Box::new(InputValue::Variable(VariableValue::new(
    SimpleSpan::new(0, 1),
    name,
  )))));
}
drop(cur);
```

**A doctest is an external crate, which is exactly the adversary here.** The block above is
compiled as a downstream of this one, so it sees the public surface a consumer sees and nothing
else — a fence written inside the crate would be arguing with itself.

The first control: the same names, the same three calls, over the `S` every shipped entry point
uses. It must compile, and it is what keeps the fence honest — a bare `compile_fail` is satisfied
by *any* error, so a renamed constructor or a moved path would leave the block above green while
never reaching the bound it claims to pin. `E0277` says so too, but rustdoc checks an error code
only on nightly and this repository has one nightly `cargo test --doc`.

```
use smear_parser::graphql::ast::{InputValue, Name, VariableValue};
use tokora::SimpleSpan;

let name: Name<&str> = Name::new(SimpleSpan::new(0, 1), "userId");
let value: InputValue<&str> =
  InputValue::Variable(VariableValue::new(SimpleSpan::new(0, 1), name));
drop(value);
```

The second control is the one that separates an obligation from a fence, and it is the reason
this trait is not sealed. A caller with a source representation of their own takes the obligation
in one line and the same code compiles — a sealed trait would refuse this block, and refusing it
is what the issue's second direction cost.

```
use smear_parser::graphql::ast::{InputValue, Leaf, Name, VariableValue};
use tokora::SimpleSpan;

/// An interned handle: owns no node, so its release reaches no tree.
struct Interned(u32);
impl Leaf for Interned {}

let name: Name<Interned> = Name::new(SimpleSpan::new(0, 1), Interned(7));
let value: InputValue<Interned> =
  InputValue::Variable(VariableValue::new(SimpleSpan::new(0, 1), name));
drop(value);
```
"##
)]
#[cfg_attr(
  feature = "graphql",
  doc = r##"
## The other three doors, each with its own fence

A fence over one constructor pins one constructor. `Name` has four doors and the bound is on all
four, so the three that the witness does not use get a block each — otherwise removing a bound
from any of them is a change every gate stays green through, which is how a repair becomes a
repair of its exemplar.

`From<Ident<S, Span, Lang>>`, which tokora's own public `Ident::new` feeds:

```compile_fail,E0277
use smear_parser::graphql::{GraphQL, ast::Name};
use tokora::{SimpleSpan, types::Ident};

struct Owned(Vec<u8>);

let ident = Ident::<Owned, SimpleSpan, GraphQL>::new(SimpleSpan::new(0, 1), Owned(Vec::new()));
// error[E0277]: the trait bound `Owned: Leaf` is not satisfied
let _: Name<Owned> = ident.into();
```

`FromComponents`, whose input type has **public fields**, so it needs no constructor of tokora's
at all:

```compile_fail,E0277
use smear_parser::graphql::ast::Name;
use tokora::{
  SimpleSpan,
  types::{Status, recovery::{Components, FromComponents}},
};

struct Owned(Vec<u8>);

let parts = Components {
  span: SimpleSpan::new(0, 1),
  payload: Owned(Vec::new()),
  status: Status::Valid,
};
// error[E0277]: the trait bound `Owned: Leaf` is not satisfied
let _ = <Name<Owned> as FromComponents>::from_components(parts);
```

`ErrorNode`, which needs no payload from the caller because it mints one — and is therefore the
door easiest to miss:

```compile_fail,E0277
use smear_parser::graphql::ast::Name;
use tokora::{SimpleSpan, error::ErrorNode};

struct Owned(Vec<u8>);

impl ErrorNode<SimpleSpan> for Owned {
  fn error(_: SimpleSpan) -> Self {
    Owned(Vec::new())
  }
  fn missing(_: SimpleSpan) -> Self {
    Owned(Vec::new())
  }
}

// error[E0277]: the trait bound `Owned: Leaf` is not satisfied
let _ = <Name<Owned> as ErrorNode<SimpleSpan>>::error(SimpleSpan::new(0, 1));
```

One control for all three, over the `S` that satisfies the bound. Every name the three blocks
above resolve is resolved here in code that must compile, so a rename reddens this on every
toolchain rather than quietly greening them on stable.

```
use smear_parser::graphql::{GraphQL, ast::Name};
use tokora::{
  SimpleSpan,
  error::ErrorNode,
  types::{Ident, Status, recovery::{Components, FromComponents}},
};

let ident = Ident::<&str, SimpleSpan, GraphQL>::new(SimpleSpan::new(0, 1), "userId");
let _: Name<&str> = ident.into();

let _ = Name::<&str>::from_components(Components {
  span: SimpleSpan::new(0, 1),
  payload: "userId",
  status: Status::Valid,
});

let _ = Name::<&str>::error(SimpleSpan::new(0, 1));
```
"##
)]
#[cfg_attr(
  feature = "graphqlx",
  doc = r##"
## The same defect through `Span`, which needs no `S` at all

GraphQLx is the only pair that leaves `Span` a parameter, so it is the only one where this witness
can be written — and it is the *wider* surface, because every carrier a value arm holds owns a
span and every one of their constructors is public. The fence is on `List::new`, which is a `Span`
door and nothing else, so it fails independently of the four on `Name`.

```compile_fail,E0277
use smear_parser::graphqlx::ast::{InputValue, List, Nested};

// A span that owns a value tree. `S` here is a perfectly ordinary `&str`.
struct Stamp(Option<Box<InputValue<&'static str, Stamp>>>);

// error[E0277]: the trait bound `Stamp: Leaf` is not satisfied
let _: List<&'static str, Stamp> = List::new(Stamp(None), Nested::empty());
```

Its control, over the span the dialect defaults to and the same constructor:

```
use smear_parser::graphqlx::ast::{List, Nested};
use tokora::SimpleSpan;

let _: List<&'static str> = List::new(SimpleSpan::new(0, 2), Nested::empty());
```

### The other two spans tokora admits, which a downstream cannot implement for itself

`SimpleSpan` is generic — `SimpleSpan<Offset = usize>` — and `core::ops::Range<usize>` is the other
representation tokora implements `Span` for. Both are foreign types, so if these impls were not
here a consumer using either would be orphan-locked out of the dialect entirely. Round 1 shipped a
monomorphic `impl Leaf for SimpleSpan` and did exactly that; these two blocks are the regression.

```
use smear_parser::graphqlx::ast::{List, Nested};
use tokora::SimpleSpan;

// A narrower offset than the default, which tokora's `Span` impl admits.
let _: List<&'static str, SimpleSpan<u32>> = List::new(SimpleSpan::new(0u32, 2u32), Nested::empty());
```

```
use smear_parser::graphqlx::ast::{List, Nested};

// tokora's other span representation, a plain range.
let _: List<&'static str, core::ops::Range<usize>> = List::new(0..2, Nested::empty());
```
"##
)]
#[cfg_attr(
  feature = "graphqlx",
  doc = r##"
### The same defect one tree over, which is the *type* tree

`Nest` covers the recursion the type carriers form, and their `Span` is a door of its own: a
`Type` arm holds a `ListType` or a `DefinitionTypePath`, and both own a span by value. GraphQLx is
again the only dialect leaving `Span` a parameter, so this is where it is writable — and the four
constructors in the type carriers carry the bound for exactly the reason the eight value ones do.

```compile_fail,E0277
use smear_parser::graphqlx::ast::{Type, TypeGenerics};

// A span that owns a *type* node this time. `S` is an ordinary `&str`.
struct Stamp(Option<Box<Type<&'static str, Stamp>>>);

// error[E0277]: the trait bound `Stamp: Leaf` is not satisfied
let _: TypeGenerics<&'static str, Stamp> = TypeGenerics::new(Stamp(None), Vec::new());
```

Its control, over the span the dialect defaults to and the same constructor:

```
use smear_parser::graphqlx::ast::TypeGenerics;
use tokora::SimpleSpan;

let _: TypeGenerics<&'static str> = TypeGenerics::new(SimpleSpan::new(0, 2), Vec::new());
```
"##
)]
#[cfg_attr(
  feature = "graphql",
  doc = r##"
### The type tree's `Name`, which is a payload the enum does not pin

`graphql::ast::Type<Name>` — and its `RcType`/`ArcType` twins — take the name payload as their own
parameter rather than pinning it to `Name<S>`, so this is the one tree where a caller supplies the
name type directly. `NamedType` owns it by value and the `Name` arm is a leaf to the walk, so it
takes the bound at `NamedType::new`.

```compile_fail,E0277
use smear_parser::graphql::ast::{NamedType, Type};
use tokora::SimpleSpan;

// A name payload that owns a *type* node. No `S` and no `Span` involved.
struct Payload(Option<Box<Type<Payload>>>);

// error[E0277]: the trait bound `Payload: Leaf` is not satisfied
let _: NamedType<Payload> = NamedType::new(SimpleSpan::new(0, 1), Payload(None), false);
```

Its control, over an ordinary name, through the same constructor:

```
use smear_parser::graphql::ast::NamedType;
use tokora::SimpleSpan;

let _: NamedType<&str> = NamedType::new(SimpleSpan::new(0, 1), "Int", false);
```
"##
)]
#[cfg_attr(
  feature = "graphqlx",
  doc = r##"
### The selection tree's `Span`, which is the third tree and the same door

Selections release iteratively too — an inline fragment owns a nested set and a field owns an
optional one — and GraphQLx leaves their `Span` a parameter exactly as it does the value and type
trees'. All six selection carriers own a span by value, so all six constructors take the bound.

```compile_fail,E0277
use smear_parser::graphqlx::ast::{Nested, SelectionSet};

// A span that owns a *selection* node. `S` is an ordinary `&str`.
struct Stamp(Option<Box<SelectionSet<&'static str, Stamp>>>);

// error[E0277]: the trait bound `Stamp: Leaf` is not satisfied
let _: SelectionSet<&'static str, Stamp> = SelectionSet::new(Stamp(None), Nested::empty());
```

Its control, over the span the dialect defaults to and the same constructor:

```
use smear_parser::graphqlx::ast::{Nested, SelectionSet};
use tokora::SimpleSpan;

let _: SelectionSet<&'static str> = SelectionSet::new(SimpleSpan::new(0, 2), Nested::empty());
```
"##
)]
#[cfg_attr(
  feature = "materialized-numbers",
  doc = r##"
# The issue's witness, verbatim

`al8n/smear#176` reported the defect against the materialised tree, and this is its reproduction
unchanged but for the depth, which a doctest has no reason to pay. At `100_000` it aborted the
process; here it does not compile.

```compile_fail,E0277
use smear_parser::graphql::ast::materialized::InputValue;
use smear_parser::graphql::ast::{Name, VariableValue};
use tokora::SimpleSpan;

#[derive(Debug, Clone, PartialEq)]
pub struct Source(Option<Box<InputValue<Source, i64>>>);

let mut cur = Source(None);
for _ in 0..3 {
  // error[E0277]: the trait bound `Source: Leaf` is not satisfied
  let name: Name<Source> = Name::new(SimpleSpan::new(0, 1), cur);
  let v: InputValue<Source, i64> =
    InputValue::Variable(VariableValue::new(SimpleSpan::new(0, 1), name));
  cur = Source(Some(Box::new(v)));
}
drop(cur);
```

Its control, over the same two paths:

```
use smear_parser::graphql::ast::materialized::InputValue;
use smear_parser::graphql::ast::{Name, VariableValue};
use tokora::SimpleSpan;

let name: Name<&str> = Name::new(SimpleSpan::new(0, 1), "userId");
let v: InputValue<&str, i64> =
  InputValue::Variable(VariableValue::new(SimpleSpan::new(0, 1), name));
drop(v);
```
"##
)]
pub trait Leaf {}

/// A shared reference owns nothing, so dropping one runs no destructor whatever `T` is — the one
/// impl here that is unconditionally true rather than true of a particular type. It is also the
/// one that carries the default: `Source::Slice<'a>` is `&'a str` for a `str` backing and
/// `&'a [u8]` for a `[u8]` one, so every parse over the two shipped backings — and over `bstr`,
/// whose slice is `&'a BStr` — satisfies the bound through this impl and no other.
impl<T: ?Sized> Leaf for &T {}

/// The two `?Sized` backings tokora implements `Source` for, which are the ones this crate's
/// `Name<S: ?Sized>` and `BooleanValue<S: ?Sized>` admit in an unsized `S` position.
impl Leaf for str {}
impl Leaf for [u8] {}

macro_rules! leaf_for_owned {
  ($($ty:ty),* $(,)?) => {
    $(impl Leaf for $ty {})*
  };
}

/// The one owned buffer with nothing inside it to ask about. Foreign, so the orphan rule makes
/// this impl this crate's to write or nobody's — a downstream cannot declare `String` a leaf
/// however obvious it is.
impl Leaf for std::string::String {}

// THE CONTAINERS AND POINTERS ARE CONDITIONAL, AND THAT IS THE WHOLE OF THEIR CORRECTNESS. A
// `Vec<T>`'s destructor runs `T`'s, so it is a leaf exactly when `T` is one and **not** because it
// is a `Vec`. Writing `impl Leaf for Vec<u8>` instead would be true of that one element and would
// leave the trait unable to say the general thing, which is what `Path`'s segment container and
// every nested representation need.
//
// This is also why none of them lets the defect back in: `Box<InputValue<S>>` is not a `Leaf`,
// because `InputValue` is not, so the issue's `Option<Box<InputValue<Source>>>` gains nothing from
// the two impls below.
//
// An allocator is taken to be a leaf as well, and nothing asks it to say so: one that keeps a node of
// these trees is a recursion of its holder's, on the terms of an owner-erasing constructor.
impl<T: Leaf, A: Allocator> Leaf for Vec<T, A> {}
impl<T: Leaf> Leaf for Option<T> {}
impl<T: ?Sized + Leaf, A: Allocator> Leaf for Box<T, A> {}
impl<T: ?Sized + Leaf> Leaf for Rc<T> {}
impl<T: ?Sized + Leaf> Leaf for Arc<T> {}

/// A borrowed-or-owned buffer is a leaf in both of its states, which is the whole of the proof.
impl Leaf for std::borrow::Cow<'_, str> {}
impl Leaf for std::borrow::Cow<'_, [u8]> {}

// THE CRATE'S OWN CARRIERS THAT SIT IN A LEAF POSITION. A name and a path are not value nodes —
// `Nestable::unlink` releases both where it finds them — so they have to answer the same
// question their payloads do, and they answer it compositionally: each is a leaf exactly when
// everything it owns is.

/// A name owns its spelling and its span and nothing else, so it is a leaf exactly when both are.
/// `Lang` is `PhantomData` and cannot hold anything, which is why it takes no bound.
impl<S: Leaf, Span: Leaf, Lang: ?Sized> Leaf for crate::name::Name<S, Span, Lang> {}

/// A path owns its span, its segment container and a flag. `Name` is `PhantomData` here — what
/// actually holds the names is `Container`, which is where the bound goes.
///
/// Gated because `crate::path` is: a `::`-separated path is GraphQLx grammar, and the module is
/// compiled out of a `graphql`-only build.
#[cfg(feature = "graphqlx")]
#[cfg_attr(docsrs, doc(cfg(feature = "graphqlx")))]
impl<Name, Span: Leaf, Container: Leaf> Leaf for crate::path::Path<Name, Span, Container> {}

/// The lexer's string literals keep the representation they were read in; each is an enum over the
/// slice and owns nothing else.
impl<S: Leaf> Leaf for smear_lexer::LitStr<S> {}
impl<S: Leaf> Leaf for smear_lexer::LitInlineStr<S> {}
impl<S: Leaf> Leaf for smear_lexer::LitBlockStr<S> {}

/// GraphQLx keeps a number's lexical form — decimal, hex, binary, octal — so its `Int` and `Float`
/// leaves carry one of these rather than the slice itself.
#[cfg(feature = "graphqlx")]
#[cfg_attr(docsrs, doc(cfg(feature = "graphqlx")))]
impl<S: Leaf> Leaf for smear_lexer::graphqlx::LitInt<S> {}

#[cfg(feature = "graphqlx")]
#[cfg_attr(docsrs, doc(cfg(feature = "graphqlx")))]
impl<S: Leaf> Leaf for smear_lexer::graphqlx::LitFloat<S> {}

// THE SPANS, AND THEY ARE CONDITIONAL FOR THE SAME REASON EVERY OTHER CARRIER IS. `SimpleSpan`
// looks like two integers and is `SimpleSpan<Offset = usize>`; tokora's `Span` trait bounds that
// offset at `Ord + Clone + Hash` and nothing more, so `SimpleSpan<MyOffset>` over an offset that
// owns a value tree is a type a caller can write. A blanket `impl<O> Leaf for SimpleSpan<O>` would
// be this crate asserting something about `O` it cannot know — the same mistake as the
// unconditional `Bytes` impl below, which is why neither exists.
//
// `Range<usize>` is the other span tokora implements `Span` for. Both are foreign, so a downstream
// using either is orphan-locked unless the impls are here.

/// A span owns its two offsets and nothing else, so it is a leaf exactly when the offset is.
impl<O: Leaf> Leaf for tokora::SimpleSpan<O> {}

/// tokora's other span representation. Compositional for the same reason.
impl<T: Leaf> Leaf for core::ops::Range<T> {}

// ── THE SOURCE BACKINGS THIS CRATE SUPPORTS FIRST-CLASS ─────────────────────────────────────────
//
// Each of these is the type a backing's `Source::Slice` yields — the thing that actually lands in
// an `S` position — and each is supported directly rather than through a wrapper a consumer has to
// write. `bstr` is absent because its slice is `&'a BStr`, which the reference impl above covers.
//
// **What these impls assert is that the backing's ORDINARY values own no node of any tree**: a buffer, a
// refcount over a buffer, an inline copy. That is true of every value any of these types produces
// from bytes.
//
// It is not a claim that the type is *incapable* of holding one, and the difference is worth
// naming rather than leaving implicit, because two of these backings hand their holder a door:
//
//   * `bytes::Bytes::from_owner<T>(owner: T) where T: AsRef<[u8]> + Send + 'static`
//     (bytes-1.12.1 `src/bytes.rs:254`) moves an arbitrary caller value into the `Bytes` and drops
//     it through a vtable slot — `drop: owned_drop::<T>` at `src/bytes.rs:1110` — and `slice`,
//     `split_off`, `split_to` and `clone` all inherit that vtable.
//   * `packvec::Vec::from_owner<O>(owner: O) where O: AsRef<[T]> + Send + 'static` (and
//     `try_from_owner`, and `packvec::Utf8Vec::from_owner` over `AsRef<str>`) moves an arbitrary
//     caller value into shared storage and drops it with that storage, on a budget of three
//     machine words or more and a target with pointer-width atomics. Every clone and slice shares
//     it.
//
// A caller who puts a value tree inside such an owner and then seats the result has broken the
// obligation with their own hands, and the type system cannot tell that value from a fresh one.
// **That is the same residual as a lying impl and it is recorded as one** — see [`Leaf`]'s own
// header. It is not a reason to withdraw support for the backing or to make every consumer wrap
// it: the ordinary use of these types is a buffer, and the ordinary use is what an impl is for.
//
// `hipstr` has no such door at all, which is worth stating because it makes the distinction
// concrete rather than theoretical.

/// `Bytes` is its own slice type — a refcount into a shared buffer — so a `Bytes`-backed parse
/// carries `Bytes` in every `S` position.
///
/// Its owner-erasing constructor is [`Bytes::from_owner`](bytes_1::Bytes::from_owner); a value built
/// through one carries whatever destructor its owner has, and that door is the holder's.
#[cfg(feature = "bytes_1")]
#[cfg_attr(docsrs, doc(cfg(feature = "bytes_1")))]
impl Leaf for bytes_1::Bytes {}

/// The borrow-or-own pair, in all three of their states: inline, borrowed, and reference-counted
/// are all buffers.
///
/// **The one backing here with no owner-erasing door.** hipstr-0.8.0's constructors are `new`
/// (`src/bytes.rs:76`), `inline`/`try_inline` (`:101`, `:125`, copying), `borrowed` (`:188`,
/// taking a `&'borrow [u8]`, which has no destructor), `from_static` (`:1460`) and the `From`
/// impls over `Vec<u8>`, `String`, `Box<[u8]>` and `Cow` — every one an owner-free buffer, with no
/// `from_owner`, no `Box<dyn …>` and no vtable slot in the crate. Its refcount backend is generic
/// over an unsealed `Kind`, which could have carried drop glue, but `hipstr::HipStr<'borrow>` and
/// `hipstr::HipByt<'borrow>` are aliases pinned to hipstr's own `Arc` backend (`src/lib.rs:116`
/// and `:113`) and those aliases are what tokora implements `Source` and `Slice` for.
#[cfg(feature = "hipstr_0_8")]
#[cfg_attr(docsrs, doc(cfg(feature = "hipstr_0_8")))]
impl Leaf for hipstr_0_8::HipStr<'_> {}

#[cfg(feature = "hipstr_0_8")]
#[cfg_attr(docsrs, doc(cfg(feature = "hipstr_0_8")))]
impl Leaf for hipstr_0_8::HipByt<'_> {}

/// Two owned slice types, each generic over its inline budget: `packvec`'s byte vector and its
/// UTF-8 twin, and `Source` is implemented for both.
///
/// Both can adopt a caller's owner through `from_owner` and `try_from_owner`, and move it into
/// shared storage that drops it through its own glue; that door is the holder's, as it is for
/// `bytes` itself.
#[cfg(feature = "packvec_0_2")]
#[cfg_attr(docsrs, doc(cfg(feature = "packvec_0_2")))]
impl<S: packvec_0_2::InlineSize> Leaf for packvec_0_2::Vec<u8, S> {}

#[cfg(feature = "packvec_0_2")]
#[cfg_attr(docsrs, doc(cfg(feature = "packvec_0_2")))]
impl<S: packvec_0_2::InlineSize> Leaf for packvec_0_2::Utf8Vec<S> {}

// The scalars, which are the part of a `Copy` blanket that collides with nothing. A source
// representation is often an interned handle rather than text, and a handle is an integer; these
// are foreign types, so the impls have to be here for that shape to be spellable at all.
leaf_for_owned!(
  (),
  bool,
  char,
  u8,
  u16,
  u32,
  u64,
  u128,
  usize,
  i8,
  i16,
  i32,
  i64,
  i128,
  isize,
  f32,
  f64,
);

/// An element a [`Nested`] container knows how to take apart.
///
/// Implemented on the value enums, and on the field and entry carriers a container holds instead of
/// values. It is sealed: only this crate can implement it, so no outside impl can break the
/// release's invariant. Sealing reaches the *implementors*; it does not reach the payload
/// parameters those implementors are generic over, which is a separate question — see [`Nested`]'s
/// own documentation.
pub trait Nestable: Sized + Sealed {
  /// Which tree this node belongs to, ordered so that an edge between trees can only point
  /// downwards.
  ///
  /// **The trees form a DAG and this is its topological rank.** A leaf is rank 0 by definition —
  /// it has no `Nestable` impl at all, which is what "leaf" means. The **value**, **type** and
  /// GraphQLx **use** trees are rank 1: none of them can hold a node of another, and none can hold
  /// a selection. GraphQLx's **constant value** tree is the one value tree that is not: a typed
  /// form, `Point { x: 1 }` or `Url("x")`, holds the type path it names, so that tree is rank 2.
  /// The **selection** tree is rank 2, because a selection holds arguments and directives whose
  /// payloads are values, and in GraphQLx a type condition whose payload is a type. GraphQLx's
  /// **module item** tree is rank 3: an item holds definitions whose payloads are constant values
  /// and types, and `use` items whose payloads are use trees, and no selection.
  ///
  /// A carrier that merely wraps a node — an object field, a map entry, the uninhabited
  /// [`Absent`] — takes the rank of the node it wraps rather than one of its own.
  ///
  /// # What it is for
  ///
  /// [`unlink`](Self::unlink)'s invariant lets an implementation leave a
  /// *lower-ranked* node in place instead of giving it away. That is only sound while the
  /// ranking is acyclic, and the acyclicity is a fact about the payload bounds rather than about
  /// this constant: a value or type payload is a [`Leaf`], and a `Leaf` holds no node of any
  /// tree, so the reverse edge — a value or a type owning a selection — cannot be written.
  ///
  /// Every impl that drops a lower tree in place sits beside a `const _: () = assert!(…)`
  /// comparing the two ranks, so an edge added in the wrong direction stops compiling rather than
  /// quietly costing a frame per level. One concrete instantiation per assertion is enough: the
  /// rank of a node does not depend on its payload parameters.
  ///
  /// The constant is on a **sealed** trait, so it constrains this crate's impls only and adds no
  /// obligation any downstream can see or has to meet.
  const RANK: u8;

  /// Has a payload of this tree a destructor, or the allocator that the tree lies in?
  ///
  /// A release may run a caller's code then, and that may panic. The walk holds its containers so that
  /// they are released all the same, and has to keep them in memory for it. Where there is no such
  /// destructor nothing can panic, and it holds them bare.
  const DROPS_PAYLOADS: bool;

  /// Where the containers of the tree have their memory from.
  type Alloc: Allocator;

  /// The children of one node, out of the slot where they were.
  ///
  /// Where all slots of a tree hold its nodes themselves this is a `Vec` of them. A value may have
  /// fields or entries in a slot instead: see [`NestNode`].
  type Children: Children;

  /// Takes the children of this element out of it, if it has any, and gives them.
  ///
  /// A node of any of these trees holds its children in **one** container, or it holds one child
  /// behind a pointer: then it becomes that child, and gives what that one holds. A map entry has two
  /// nodes: it gives what the value has, and what the key has when it is asked again.
  ///
  /// The element stays where it is, and whoever holds it releases it afterwards. A container of
  /// children is taken by the words that it is, so no node in it moves.
  ///
  /// # The invariant the bound rests on
  ///
  /// **What is left in the element is released with it, so all of that must cost this crate's
  /// release O(1) native frames.** Two kinds of thing do:
  ///
  /// * a **leaf** — it has no [`Nestable`] impl, so it has no children to give and it releases nothing
  ///   further *of this crate's*;
  /// * a node of a **lower-ranked tree** — it has an iterative release *of its own*. Dropping one
  ///   here runs its container's [`Drop`], which walks that tree in a loop of its own. Its recursive
  ///   positions sit behind its own containers, not behind this call, so its depth costs this stack
  ///   nothing.
  ///
  /// What is *not* allowed is leaving a container of **this** tree in place instead of giving it:
  /// that would add a frame per level, which is the recursion back again wearing a loop.
  ///
  /// ## What "O(1) frames" is a statement about, and what it is not
  ///
  /// It is a statement about **this crate's release**: each leaf destructor and each lower-ranked
  /// node's release is called once, sequentially, and returns before the next one is called. The
  /// walk's own stack use does not grow with the tree.
  ///
  /// It is **not** a promise about the payload's own destructor, and [`Leaf`] does not make one
  /// either — a `Leaf` says it reaches no node of this crate's trees, and says nothing about how
  /// its own `Drop` is shaped. A downstream `Deep(Option<Box<Deep>>)` holds no node of any of
  /// these trees, so it is an honest `Leaf`, and its generated destructor still spends one frame
  /// per link. Dropping one in a leaf arm spends those frames.
  ///
  /// **What matters is that the two do not compound.** A `Deep` of length *k* seated at every
  /// `Name` in a tree of depth *d* costs O(*k*) frames once per node, released and returned from
  /// before the next node is reached — never O(*d* × *k*). The tree's depth is written down in the
  /// tree; only the payload's own depth is ever on the stack, and only one payload's worth at a time.
  ///
  /// A caller who wants that *k* bounded bounds it in their own type. It is the same line the
  /// crate draws for an owner-erasing constructor: a holder's own drop glue is the holder's.
  ///
  /// # The trees are a DAG, and that is what makes the second kind sound
  ///
  /// ```text
  /// Selection ──→ Value ──→ Leaf
  ///     └───────→ Type  ──→ Leaf
  ///             UseTree ──→ Leaf
  /// ConstValue ──→ Type
  /// ModItem ──→ ConstValue, Type, UseTree
  /// ```
  ///
  /// A selection holds arguments and directives whose payloads are values, and in GraphQLx a type
  /// condition whose payload is a type; it drops all of them in place. A value that admits a
  /// variable and a type are siblings — neither holds a node of the other — a use tree holds
  /// names, paths and strings and no node of another tree, and a leaf holds nothing at all.
  /// GraphQLx's constant value is the one value that holds a type: a typed form drops the type
  /// path it names in place. A module item drops its definitions' constant values and types and
  /// its `use` items' trees in place, and is a sibling of a selection: neither holds the other.
  ///
  /// **The reverse edges cannot be written, and that is a fact about the payload bounds rather
  /// than a convention.** A value's or a type's payload parameters are bounded [`Leaf`], and a
  /// `Leaf` holds no node of any of these trees, so a value or a type owning a selection is not a
  /// type that can be constructed. The ranking is therefore acyclic by construction and an
  /// in-place drop can never lead back here.
  ///
  /// [`RANK`](Self::RANK) makes the ordering checkable: every impl that drops a lower tree in
  /// place sits beside a `const _: () = assert!(…)` comparing the two ranks, so an edge added in
  /// the wrong direction stops compiling.
  ///
  /// "Leaf" means **holds no node of this crate's own** — of *any* of the five trees. A node of a
  /// lower-ranked tree is not a leaf and does not have to be; it is admitted by the second bullet
  /// above, on the strength of its own iterative release. An arm an implementation treats as a leaf
  /// still releases whatever its payload parameters were instantiated with, and a caller who put a
  /// value tree in one of those has a recursion here that no implementation can give away. For the
  /// value tree's payload parameters that is now a type error rather than an abort: [`Leaf`] is
  /// the bound `S`, `Span` and `I` carry at the constructors that seat them, and it says exactly
  /// what this paragraph needs — dropping the payload reaches no node. The *type* carriers'
  /// own `Span` takes it at their four constructors for the same reason; see [`Nested`] for the
  /// scope that follows and [`Nest`] for that tree's half of it.
  ///
  /// The implementations match exhaustively and without a wildcard arm, so a variant added to one
  /// of these enums is a compile error here rather than a silent return to recursing.
  fn unlink(&mut self) -> Option<Self::Children>;

  /// Puts `children` into the slot that [`unlink`](Self::unlink) has emptied. They come back if this
  /// element has no slot for children of their kind.
  #[must_use]
  fn relink(&mut self, children: Self::Children) -> Option<Self::Children>;

  /// Takes out again what [`relink`](Self::relink) has put into this element, if it was given
  /// anything.
  #[inline]
  fn relinked(&mut self) -> Option<Self::Children> {
    self.unlink()
  }

  /// The element with a slot for children of this kind, and with `children` in it.
  ///
  /// It is asked where `relink` gave them back, and that is in a tree of values alone: every other
  /// tree has slots of one kind.
  #[inline]
  #[must_use]
  fn remade(self, _children: Self::Children) -> Self {
    self
  }
}

/// A container of the children of one node, as the walk has it in hand.
///
/// It is released from the last element on, so its length says how far that has come.
pub trait Children: Sized + Sealed {
  /// Releases elements from the last one on, up to one that has children, and gives those. That one
  /// stays, as the last.
  fn below(&mut self) -> Option<Self>;

  /// Is the last element all that is left, and has it given all that it had?
  fn is_spent(&self) -> bool;

  /// Has the last element keep `above` in the slot where its children were.
  fn keep(&mut self, above: Self);

  /// Takes what the last element keeps.
  fn kept(&mut self) -> Option<Self>;

  /// Releases the last element, if it has given all that it had.
  fn pass(&mut self);
}

impl<T, A: Allocator> Sealed for Vec<T, A> {}

/// The children of a node whose tree has slots of one kind.
impl<N, A> Children for Vec<N, A>
where
  N: Nestable<Children = Vec<N, A>, Alloc = A>,
  A: Allocator,
{
  #[inline]
  fn below(&mut self) -> Option<Self> {
    below(self)
  }

  #[inline]
  fn is_spent(&self) -> bool {
    self.len() == 1
  }

  #[inline]
  fn keep(&mut self, above: Self) {
    if let Some(last) = self.last_mut() {
      // Its children came out of a slot of this kind, so nothing comes back.
      drop(last.relink(above));
    }
  }

  #[inline]
  fn kept(&mut self) -> Option<Self> {
    kept(self)
  }

  #[inline]
  fn pass(&mut self) {
    pass(self);
  }
}

/// A value whose children may stand in a carrier each, and the two carriers there are.
///
/// A list's and a set's container holds values themselves. An **object**'s holds fields and a
/// **map**'s holds entries, and those are the only two positions in either dialect where the children
/// of one node are stored as something other than nodes. Naming both here is what lets the release
/// take each of these containers as it stands. Else an object would have to project its fields into a
/// `Vec` of values: a copy of every one.
///
/// A dialect without one of them names [`Absent`] for it.
pub trait NestNode: Nestable {
  /// The carrier an object's container holds: a span, a name, and one node.
  type Field: Nestable<Children = Self::Children, Alloc = Self::Alloc>;

  /// The carrier a map's container holds: a span and two nodes.
  type Entry: Nestable<Children = Self::Children, Alloc = Self::Alloc>;
}

/// A carrier a node does not have.
///
/// Uninhabited, so a container of these is an empty one. GraphQL has no map literal, and its values
/// name this for the entries of one.
pub struct Absent<N> {
  never: Infallible,
  node: PhantomData<N>,
}

impl<N> Sealed for Absent<N> {}

impl<N: NestNode> Nestable for Absent<N> {
  /// The placeholder stands where a carrier of `N`'s own tree would, so it carries `N`'s rank. It is
  /// uninhabited, so nothing ever reads it.
  const RANK: u8 = N::RANK;

  const DROPS_PAYLOADS: bool = N::DROPS_PAYLOADS;

  type Alloc = N::Alloc;
  type Children = N::Children;

  #[inline]
  fn unlink(&mut self) -> Option<N::Children> {
    match self.never {}
  }

  #[inline]
  fn relink(&mut self, _: N::Children) -> Option<N::Children> {
    match self.never {}
  }
}

/// The children of a value, by what the container of them holds.
pub enum Container<N: NestNode> {
  /// The elements of a list, a set or an expression.
  Nodes(Vec<N, N::Alloc>),
  /// The fields of an object.
  Fields(Vec<N::Field, N::Alloc>),
  /// The entries of a map.
  Entries(Vec<N::Entry, N::Alloc>),
}

impl<N: NestNode> Sealed for Container<N> {}

impl<N> Children for Container<N>
where
  N: NestNode<Children = Container<N>>,
{
  #[inline]
  fn below(&mut self) -> Option<Self> {
    match self {
      Self::Nodes(nodes) => below(nodes),
      Self::Fields(fields) => below(fields),
      Self::Entries(entries) => below(entries),
    }
  }

  #[inline]
  fn is_spent(&self) -> bool {
    match self {
      Self::Nodes(nodes) => nodes.len() == 1,
      Self::Fields(fields) => fields.len() == 1,
      // An entry has two halves, and the other one may have children too.
      Self::Entries(_) => false,
    }
  }

  #[inline]
  fn keep(&mut self, above: Self) {
    match self {
      Self::Nodes(nodes) => keep(nodes, above),
      Self::Fields(fields) => keep(fields, above),
      Self::Entries(entries) => keep(entries, above),
    }
  }

  #[inline]
  fn kept(&mut self) -> Option<Self> {
    match self {
      Self::Nodes(nodes) => kept(nodes),
      Self::Fields(fields) => kept(fields),
      Self::Entries(entries) => kept(entries),
    }
  }

  #[inline]
  fn pass(&mut self) {
    match self {
      Self::Nodes(nodes) => pass(nodes),
      Self::Fields(fields) => pass(fields),
      Self::Entries(_) => {}
    }
  }
}

/// See [`Children::below`].
#[inline]
fn below<T: Nestable>(elements: &mut Vec<T, T::Alloc>) -> Option<T::Children> {
  while let Some(last) = elements.last_mut() {
    if let Some(children) = last.unlink() {
      return Some(children);
    }
    pass(elements);
  }
  None
}

/// See [`Children::keep`].
#[inline]
fn keep<T: Nestable>(elements: &mut Vec<T, T::Alloc>, above: T::Children) {
  let Some(above) = elements.last_mut().and_then(|last| last.relink(above)) else {
    return;
  };
  // The element is made anew, with a slot that takes them, and goes back to where it was. That asks
  // for no memory, and the comparison lets the compiler see it.
  if let Some(last) = elements.pop() {
    let last = last.remade(above);
    if elements.len() < elements.capacity() {
      elements.push(last);
    }
  }
}

/// See [`Children::kept`].
#[inline]
fn kept<T: Nestable>(elements: &mut [T]) -> Option<T::Children> {
  elements.last_mut().and_then(T::relinked)
}

/// Releases the last element.
#[inline]
fn pass<T, A: Allocator>(elements: &mut Vec<T, A>) {
  elements.truncate(elements.len().saturating_sub(1));
}

/// Releases all that nests in the elements of a container, and the elements. The children of one
/// element are released before the next one is looked at.
#[inline(never)]
fn release<T: Nestable>(elements: &mut Vec<T, T::Alloc>) {
  while let Some(last) = elements.last_mut() {
    release_below(last);
    pass(elements);
  }
}

/// Releases all that nests below an element, which is shallow then.
#[inline]
fn release_below<T: Nestable>(element: &mut T) {
  while let Some(children) = element.unlink() {
    if T::DROPS_PAYLOADS {
      walk::<T::Children, Owned<T::Children>>(children);
    } else {
      walk::<T::Children, ManuallyDrop<T::Children>>(children);
    }
  }
}

/// Releases a container and all below it.
///
/// It goes down into the children of a node at once, and comes back to the container of that node for
/// what is left in it. `above` is the one that it comes back to, and that one's last element, the node
/// it went down through, keeps the one above in turn: in the slot where its children were. So the way
/// back lies in the tree, which is a tree at each step, upside down as far as the walk has come.
///
/// Each container is wrapped as soon as it is there, and before anything else is released: see
/// [`Held`].
#[inline(never)]
fn walk<C: Children, H: Held<C>>(children: C) {
  let (mut at, mut above) = (H::hold(children), None::<H>);
  loop {
    (at, above) = if let Some(below) = at.below() {
      let below = H::hold(below);
      if at.is_spent() {
        // There is nothing in it to come back for.
        drop(at.give());
        (below, above)
      } else {
        if let Some(above) = above {
          at.keep(above.give());
        }
        (below, Some(at))
      }
    } else {
      drop(at.give());
      let Some(mut back) = above else { return };
      let above = back.kept().map(H::hold);
      back.pass();
      (back, above)
    };
  }
}

/// How the walk holds a container that it has in hand.
///
/// The words of a container are moved at each step. Where the destructor of a payload may panic they
/// have to stand in memory, for the release that follows then, and a word that was just written there
/// is slow to move with its neighbours. That is [`Owned`]. Where no payload has a destructor nothing
/// panics, and [`ManuallyDrop`] leaves the words in registers. The walk gives back every container that
/// it holds, by [`give`](Self::give).
trait Held<C>: DerefMut<Target = C> + Sized {
  fn hold(container: C) -> Self;
  fn give(self) -> C;
}

impl<C> Held<C> for ManuallyDrop<C> {
  #[inline]
  fn hold(container: C) -> Self {
    Self::new(container)
  }

  #[inline]
  fn give(self) -> C {
    Self::into_inner(self)
  }
}

/// A container that is released with what holds it.
struct Owned<C>(C);

impl<C> Deref for Owned<C> {
  type Target = C;

  #[inline]
  fn deref(&self) -> &C {
    &self.0
  }
}

impl<C> DerefMut for Owned<C> {
  #[inline]
  fn deref_mut(&mut self) -> &mut C {
    &mut self.0
  }
}

impl<C> Held<C> for Owned<C> {
  #[inline]
  fn hold(container: C) -> Self {
    Self(container)
  }

  #[inline]
  fn give(self) -> C {
    self.0
  }
}

/// A container whose release is a loop rather than a descent.
///
/// **Every trait it implements answers as `Vec`'s does.** It derefs to a slice, collects from an
/// iterator, compares, hashes, clones and prints the same, and tokora's repetitions fill it as they
/// fill a `Vec`. The one thing it adds is the [`Drop`] that keeps a value nested through this crate's
/// own carriers from taking the process with it, however deep it is.
///
/// It is not `Vec`'s whole *surface*, and that is the weaker claim to make. There is no
/// `DerefMut`, no `AsMut`, no `Extend`, no `PartialOrd`, no cross-type `PartialEq`, and no
/// inherent growth or mutation API beyond [`push`](Self::push). Reaching for one of those is a
/// compile error at the call site, which is the failure mode worth having: an absent impl cannot
/// be mistaken for a `Vec` that behaves differently. [`into_vec`](Self::into_vec) hands the real
/// `Vec` back for the rest.
///
/// # Why the tree's container parameter defaults to this and not to [`Vec`]
///
/// Because the parameter is where the release has to be installed. `List`, `Object`, `Set` and
/// `Map` are generic over their container and cannot carry the release themselves: a `Drop` impl
/// may not add bounds their definitions do not have, and iterating a `Container` needs bounds.
/// Putting those bounds on the carriers instead would make every alias in both dialects carry them,
/// and would still cost `into_values` to `E0509`.
///
/// A consumer who names a container explicitly — `List<S, Vec<InputValue<S>>>` — gets a `Vec` and
/// gets the old behaviour for *that one level*; the values inside it still hold this type, so the
/// release is still bounded below the first level. The default is what the value enums use, and the
/// value enums are what nests.
///
/// That is why the container parameter, unbounded though it is, is not a way to rebuild the defect:
/// a nesting arm names its alias **with the default**, so a consumer's container appears at the
/// level they wrote it and can never be re-embedded under one. The parameters that *are* a way in
/// are the payload ones, below — the container axis is the one this paragraph closes, and it closes
/// only that one.
///
/// # What the release covers, and what it does not
///
/// It covers every recursive position the value types form themselves — a list's elements, a set's
/// members, an object's fields, a map's entries — at any depth, on every value enum in both
/// dialects. That is the shape a parse or a resolver produces, and over it the bound is exact.
///
/// **It covers every leaf too, and that half is newer than the rest of this paragraph.** A leaf is
/// a position holding no node of this crate's own — a name's spelling, a scalar's text — and what
/// sits there is the caller's `S`. `S` used to carry no bound, so instantiating it with a type
/// that owns a value built a cycle running through an arm [`Nestable::unlink`] correctly
/// releases as a leaf: this container is not on that cycle and cannot see it, so releasing one
/// descended the caller's own derived glue at one native frame per level. Measured unoptimised on
/// `aarch64-apple-darwin`, on a chain threaded through an object field's name: 1 000 released,
/// 20 000 aborted. `al8n/smear#176`. [`Leaf`] is the repair, and it is what lets the sentence
/// finish: **every recursive position the grammar produces, and every leaf, because a leaf is a
/// type that has said it is one.**
///
/// What a leaf promises is that it holds no node — not that its own destructor is shallow. An
/// honest `Leaf` may be a deep linked list of the caller's own, and dropping one costs what its
/// holder shaped it to cost. This container's guarantee is about **its** stack use: O(1) native
/// frames per node, so a payload of depth *k* is paid once per node and never multiplied by the
/// tree's depth. See [`Leaf`] and [`Nestable::unlink`].
///
/// It covers a node reached through GraphQLx's **`Span`** as well, and that axis was the wider of
/// the two: that pair is the only one leaving `Span` a parameter, every carrier in the dialect
/// holds one by value, and every one of their constructors is public. The same bound sits on all
/// eight of them. The materialised `I` carries it too, at a constructor that is still
/// `pub(crate)` — a hole held shut by visibility today and by a bound the day that changes.
///
/// **Sealing [`Nestable`] addresses neither.** Sealing decides who may implement the trait, which
/// is why `T` here is always one of this crate's own elements and why the loop's invariant is kept
/// in this crate and nowhere else. It decides nothing about what a payload may be — and [`Leaf`]
/// reaches the payload by being the opposite kind of trait, one anybody may implement, because the
/// obligation is about the implementor's own destructor. `value/nesting.rs`'s module header
/// derives the rest: which parameters are a way in and where each takes its bound, which is
/// bounded but has no public constructor to reach it through anyway, and which cannot hold a node
/// at all.
pub struct Nested<T: Nestable<Alloc = A>, A: Allocator = Global> {
  /// `Some` for the whole observable life of the value: what empties it is [`into_vec`](Self::into_vec)
  /// and the release, and neither lets anybody look at it afterwards.
  ///
  /// It costs nothing: a `Vec` has a niche.
  elements: Option<Vec<T, A>>,
}

impl<T: Nestable<Alloc = Global>> Nested<T> {
  /// An empty container, allocating nothing.
  #[inline]
  #[must_use]
  pub const fn empty() -> Self {
    Self::new(Vec::new())
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> Nested<T, A> {
  /// Wraps a `Vec` of elements.
  #[inline]
  pub const fn new(elements: Vec<T, A>) -> Self {
    Self {
      elements: Some(elements),
    }
  }

  /// An empty container that takes its memory from `alloc` when it is given elements.
  #[inline]
  #[must_use]
  pub fn empty_in(alloc: A) -> Self {
    Self::new(Vec::new_in(alloc))
  }

  /// The elements as a slice.
  #[inline]
  pub fn as_slice(&self) -> &[T] {
    self.elements.as_deref().unwrap_or_default()
  }

  /// Adds one element to the end.
  #[inline]
  pub fn push(&mut self, value: T) {
    match &mut self.elements {
      Some(elements) => elements.push(value),
      None => unreachable!("a live `Nested` always holds its elements"),
    }
  }

  /// Consumes this container and returns the elements.
  ///
  /// Takes rather than moves the field out: this type implements [`Drop`], which is `E0509`'s
  /// trigger, and taking is what an `Option` supports for free.
  #[inline]
  #[must_use]
  pub fn into_vec(mut self) -> Vec<T, A> {
    match self.elements.take() {
      Some(elements) => elements,
      None => unreachable!("a live `Nested` always holds its elements"),
    }
  }

  /// Takes the elements out for a release, if there are any: nobody looks at this container again but
  /// the release.
  #[inline]
  pub(crate) fn take_some(&mut self) -> Option<Vec<T, A>> {
    if self.as_slice().is_empty() {
      return None;
    }
    self.elements.take()
  }

  /// Puts elements into a slot that has none, for a release.
  #[inline]
  pub(crate) fn refill(&mut self, elements: Vec<T, A>) {
    // It may still hold a container, which has no element and can have a block all the same.
    drop(self.elements.replace(elements));
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> Drop for Nested<T, A> {
  #[inline]
  fn drop(&mut self) {
    // The slot in every node that the walk releases is empty, and comes here with the node's glue.
    if let Some(elements) = &mut self.elements
      && !elements.is_empty()
    {
      release(elements);
    }
  }
}

impl<T: Nestable<Alloc = Global>> Default for Nested<T> {
  #[inline]
  fn default() -> Self {
    Self::empty()
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> Deref for Nested<T, A> {
  type Target = [T];

  #[inline]
  fn deref(&self) -> &Self::Target {
    self.as_slice()
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> AsRef<[T]> for Nested<T, A> {
  #[inline]
  fn as_ref(&self) -> &[T] {
    self.as_slice()
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> From<Vec<T, A>> for Nested<T, A> {
  #[inline]
  fn from(values: Vec<T, A>) -> Self {
    Self::new(values)
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> From<Nested<T, A>> for Vec<T, A> {
  #[inline]
  fn from(nested: Nested<T, A>) -> Self {
    nested.into_vec()
  }
}

impl<T: Nestable<Alloc = Global>> FromIterator<T> for Nested<T> {
  #[inline]
  fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
    Self::new(iter.into_iter().collect())
  }
}

impl<T: Nestable<Alloc = A>, A: Allocator> IntoIterator for Nested<T, A> {
  type Item = T;
  // By its trait: with an allocator, `vec::IntoIter` has no stable name in Rust 1.100.
  type IntoIter = <Vec<T, A> as IntoIterator>::IntoIter;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.into_vec().into_iter()
  }
}

impl<'a, T: Nestable<Alloc = A>, A: Allocator> IntoIterator for &'a Nested<T, A> {
  type Item = &'a T;
  type IntoIter = slice::Iter<'a, T>;

  #[inline]
  fn into_iter(self) -> Self::IntoIter {
    self.as_slice().iter()
  }
}

impl<T: Nestable<Alloc = A> + fmt::Debug, A: Allocator> fmt::Debug for Nested<T, A> {
  /// The elements, as a `Vec` prints them — this wrapper is not part of what a value *is*.
  #[inline]
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Debug::fmt(self.as_slice(), f)
  }
}

impl<T: Nestable<Alloc = A> + Clone, A: Allocator + Clone> Clone for Nested<T, A> {
  #[inline]
  fn clone(&self) -> Self {
    match &self.elements {
      Some(elements) => Self::new(elements.clone()),
      None => Self { elements: None },
    }
  }
}

impl<T: Nestable<Alloc = A> + PartialEq, A: Allocator> PartialEq for Nested<T, A> {
  #[inline]
  fn eq(&self, other: &Self) -> bool {
    self.as_slice() == other.as_slice()
  }
}

impl<T: Nestable<Alloc = A> + Eq, A: Allocator> Eq for Nested<T, A> {}

impl<T: Nestable<Alloc = A> + core::hash::Hash, A: Allocator> core::hash::Hash for Nested<T, A> {
  #[inline]
  fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
    self.as_slice().hash(state);
  }
}

/// So that a repetition of tokora's collects straight into this container, with the memory that the
/// parse's context names.
impl<T: Nestable<Alloc = A>, A: Allocator> tokora::container::Container<T> for Nested<T, A> {
  /// Hands `item` back when its allocator has no memory for it.
  #[inline]
  fn push(&mut self, item: T) -> Result<(), T> {
    match &mut self.elements {
      Some(elements) => tokora::container::Container::push(elements, item),
      None => unreachable!("a live `Nested` always holds its elements"),
    }
  }

  #[inline]
  fn first(&self) -> Option<&T> {
    self.as_slice().first()
  }

  #[inline]
  fn last(&self) -> Option<&T> {
    self.as_slice().last()
  }

  #[inline]
  fn len(&self) -> usize {
    self.as_slice().len()
  }

  /// `usize::MAX`, which is what the trait asks of a container with no fixed maximum and what
  /// tokora's own `Vec` impl answers.
  ///
  /// Not `Vec::capacity`. That is what is currently *allocated*, and this container grows past it
  /// on the next push — so reporting it as a maximum says a fresh [`Nested::empty`] is full, and
  /// says something different again after every reallocation.
  #[inline]
  fn max_capacity(&self) -> usize {
    usize::MAX
  }
}

/// A push that is refused is the end of the memory, and stops the parse.
impl<T: Nestable<Alloc = A>, A: Allocator> Capacity for Nested<T, A> {
  type Room = Allocated;
}

impl<T: Nestable<Alloc = A>, A: Allocator> NewIn<A> for Nested<T, A> {
  #[inline]
  fn new_in(alloc: A) -> Self {
    Self::empty_in(alloc)
  }
}

/// As a `Vec`, it does not look at the separators between its elements.
impl<'inp, C: Context<'inp>, T: Nestable<Alloc = A>, A: Allocator> SeparatorHandler<'inp, C>
  for Nested<T, A>
{
  const OBSERVES_SEPARATORS: bool = false;

  #[inline(always)]
  fn on_separator(&mut self, _: Spanned<Tok<'inp, C>, Sp<'inp, C>>) {}
}

/// Nor at the marks around them.
impl<'inp, C: Context<'inp>, T: Nestable<Alloc = A>, A: Allocator> DelimiterHandler<'inp, C>
  for Nested<T, A>
{
  const OBSERVES_DELIMITERS: bool = false;

  #[inline(always)]
  fn on_open_delimiter(&mut self, _: Spanned<Tok<'inp, C>, Sp<'inp, C>>) {}

  #[inline(always)]
  fn on_close_delimiter(&mut self, _: Spanned<Tok<'inp, C>, Sp<'inp, C>>) {}
}

/// The owned pointer a [`Nest`] holds, and the two operations the release needs from it.
///
/// Sealed through the same private trait this module seals [`Nestable`] with. Implemented for
/// [`Box`], in the memory of any allocator, and for [`Rc`] and [`Arc`]: these are the three the
/// types of `graphql::ast::ty` hold; `graphqlx`'s type enum uses the [`Box`] impl for its pointer arm.
///
/// [`into_pointee`](Self::into_pointee) is `Option` rather than `T` because two of the three are
/// *shared*: an [`Rc`] or [`Arc`] with another owner left has nothing to unlink, and answering
/// `None` is how the release says so. That is not a weakening — a shared pointer's own [`Drop`]
/// does not descend either, so the level below it is not this release's to reach until the last
/// owner goes, and the last owner runs this loop.
pub trait NestPtr: Sized + Sealed {
  /// What the pointer owns.
  type Pointee: Nestable;

  /// The pointee, borrowed.
  fn pointee(&self) -> &Self::Pointee;

  /// Consumes the pointer and returns the pointee, or `None` when another owner remains.
  fn into_pointee(self) -> Option<Self::Pointee>;
}

/// A pointer that is made from its pointee alone: its memory comes from the heap of the program.
///
/// A [`Box`] in another allocator's memory is made where that is at hand, and stands in a [`Nest`] by
/// [`Nest::from_pointer`].
pub trait NewNestPtr: NestPtr {
  /// Puts a value behind the pointer.
  fn nest(value: Self::Pointee) -> Self;
}

impl<T: Nestable, A: Allocator> Sealed for Box<T, A> {}

impl<T: Nestable> NewNestPtr for Box<T> {
  #[inline]
  fn nest(value: T) -> Self {
    Self::new(value)
  }
}

impl<T: Nestable, A: Allocator> NestPtr for Box<T, A> {
  type Pointee = T;

  #[inline]
  fn pointee(&self) -> &T {
    self
  }

  /// Always `Some`: a `Box` is the sole owner by construction.
  #[inline]
  fn into_pointee(self) -> Option<T> {
    Some(*self)
  }
}

/// A pointer whose pointee can always be taken back, because nothing else can own it.
///
/// [`Box`] and nothing else. [`Rc`] and [`Arc`] are excluded by what they are: their
/// [`NestPtr::into_pointee`] answers `None` when another owner remains, and no bound can rule that
/// out. What this buys is a *total* [`Nest::into_sole`] — the graphqlx type enum's `IntoSpan`
/// reaches a span by consuming the arm's pointee, and this is what lets it do so without an
/// `Option` it would have to answer for.
pub trait SoleNestPtr: NestPtr {
  /// Consumes the pointer and returns the pointee.
  fn into_sole_pointee(self) -> Self::Pointee;
}

impl<T: Nestable, A: Allocator> SoleNestPtr for Box<T, A> {
  #[inline]
  fn into_sole_pointee(self) -> T {
    *self
  }
}

impl<T: Nestable> Sealed for Rc<T> {}

impl<T: Nestable> NewNestPtr for Rc<T> {
  #[inline]
  fn nest(value: T) -> Self {
    Self::new(value)
  }
}

impl<T: Nestable> NestPtr for Rc<T> {
  type Pointee = T;

  #[inline]
  fn pointee(&self) -> &T {
    self
  }

  #[inline]
  fn into_pointee(self) -> Option<T> {
    Self::into_inner(self)
  }
}

impl<T: Nestable> Sealed for Arc<T> {}

impl<T: Nestable> NewNestPtr for Arc<T> {
  #[inline]
  fn nest(value: T) -> Self {
    Self::new(value)
  }
}

impl<T: Nestable> NestPtr for Arc<T> {
  type Pointee = T;

  #[inline]
  fn pointee(&self) -> &T {
    self
  }

  #[inline]
  fn into_pointee(self) -> Option<T> {
    Self::into_inner(self)
  }
}

/// An owned pointer whose release is a loop rather than a descent.
///
/// [`Nested`]'s counterpart for the positions that own **one** child instead of a container of
/// them: `Type`'s list element in both dialects.
/// It answers as the pointer it wraps does — it derefs to the pointee, and clones, compares,
/// hashes and prints exactly as `Box<T>`, `Rc<T>` or `Arc<T>` would, refcount semantics included —
/// and what it adds is the [`Drop`] that keeps a type nested through this crate's own carriers from
/// taking the process with it.
///
/// It is not the pointer's whole surface: there is no `DerefMut`, no `AsMut`, and no way to reach
/// the pointer itself. [`into_inner`](Self::into_inner) hands the pointee back, which is what the
/// release itself uses.
///
/// There is deliberately no `From<P::Pointee>` either, and that one is the language's rather than a
/// choice: `P::Pointee` is an associated type a caller could resolve to `Nest<P>` itself, so the
/// impl overlaps `core`'s reflexive `From<T> for T` and `E0119` refuses it. [`new`](Self::new) is
/// the constructor, [`from_pointer`](Self::from_pointer) the one for a pointer that is there already,
/// and each enum's own `From<ListType<Self>>` is the one a consumer reaches for.
///
/// # Why the enum's arm holds this instead of the pointer
///
/// Because the arm is where the release has to be installed, and it cannot be installed on the
/// enum. `E0509` is the usual reason given, and it is real — a `Drop` on the enum costs every
/// by-value `unwrap_*` and `try_unwrap_*` `derive_more` generates and an `IntoSpan` that reaches a
/// span by matching itself apart. But for *this* shape there is a harder reason underneath it, and
/// the module header states it: the enum-side `Drop` is not merely expensive, it is unwritable.
/// Unlinking a chain from `&mut self` means taking the pointer out of the arm, taking out of a
/// `&mut` place needs a value to leave behind, and no `Type` can be built without a name or another
/// `Type`. `Option<P>` is the slot that makes the take free, and it is exactly one word of nothing:
/// `Option<Box<T>>`, `Option<Rc<T>>` and `Option<Arc<T>>` are all niche-optimised to the pointer's
/// own size.
///
/// # What the release costs
///
/// No memory, at any depth and in any shape. A `Nest` owns one pointee, so a chain runs through a
/// register; a pointee that branches, as a GraphQLx path does through its generic arguments, goes on
/// as [`Nested`]'s release does.
///
/// # What the release covers, and what it does not
///
/// Every recursive position the *type* carriers form themselves, at any depth, in both dialects —
/// and every payload one of them can hold, on the same terms as [`Nested`]'s.
///
/// A name in a type position inherits `Name`'s four doors, which are bounded whatever tree the
/// name ends up in. The type carriers' **own** `Span` has four doors of its own —
/// `NamedType::new`, `ListType::new`, `TypeGenerics::new` and `DefinitionTypePath::new`, each
/// owning its span by value — and every one of them takes `Span: Leaf`. Those four are the whole
/// list: the fields are private, and the carriers expose only
/// [`AsSpan`](tokora::span::AsSpan), [`IntoSpan`](tokora::span::IntoSpan) and
/// [`IntoComponents`](tokora::utils::IntoComponents), which read out and never put back — no
/// `From`, no `FromComponents`, no `ErrorNode`, no `Default`, no `DerefMut`.
///
/// So `al8n/smear#176` closes over both trees. It was reported against the value one and the type
/// one is the same defect one tree over; the repair is the same bound at the constructors that
/// seat the payload, and GraphQLx is again the only dialect where it was reachable, because it is
/// the only one that leaves `Span` a parameter rather than pinning it to
/// [`SimpleSpan`](tokora::SimpleSpan).
pub struct Nest<P: NestPtr> {
  /// `Some` for the whole observable life of the value.
  ///
  /// [`into_inner`](Self::into_inner) and [`drop`](Self::drop) are the only writers, both take
  /// `self` or `&mut self` at the end of it, and neither hands out a borrow afterwards.
  inner: Option<P>,
}

impl<P: NewNestPtr> Nest<P> {
  /// Puts a value behind a fresh pointer.
  #[inline]
  pub fn new(value: P::Pointee) -> Self {
    Self::from_pointer(P::nest(value))
  }
}

impl<P: NestPtr> Nest<P> {
  /// Holds a value that is behind its pointer already.
  #[inline]
  pub const fn from_pointer(pointer: P) -> Self {
    Self {
      inner: Some(pointer),
    }
  }

  /// The pointee, borrowed.
  ///
  /// `#[inline]` and **not** `#[inline(always)]`, unlike the forwarding impls below, because this
  /// is the one body among them with a branch in it. At opt-level 0 inlining it does not remove a
  /// frame from the recursions that pass through it — it grows theirs, and theirs is paid once per
  /// level. The module header has the measurement that decided it.
  #[inline]
  pub fn get(&self) -> &P::Pointee {
    match self.inner.as_ref() {
      Some(ptr) => ptr.pointee(),
      // Unreachable: the field is written exactly twice, by `into_inner` and by `drop`, and both
      // consume the value they emptied.
      None => unreachable!("a live `Nest` always holds its pointer"),
    }
  }

  /// Consumes this pointer and returns the pointee, or `None` when another owner remains.
  ///
  /// Takes rather than moves the field out: this type implements [`Drop`], which is `E0509`'s
  /// trigger, and taking is what an `Option` supports for free. What is left behind is the empty
  /// slot the release then finds nothing in.
  #[inline]
  #[must_use]
  pub fn into_inner(mut self) -> Option<P::Pointee> {
    self.take()
  }

  /// Takes the pointee out and leaves the slot empty, for a release: nobody may look at this pointer
  /// again. `None` when another owner remains.
  #[inline]
  pub(crate) fn take(&mut self) -> Option<P::Pointee> {
    self.inner.take().and_then(NestPtr::into_pointee)
  }
}

impl<P: SoleNestPtr> Nest<P> {
  /// Consumes this pointer and returns the pointee.
  ///
  /// The infallible [`into_inner`](Self::into_inner), available where the pointer's own type says
  /// there can be no second owner.
  #[inline]
  #[must_use]
  pub fn into_sole(mut self) -> P::Pointee {
    match self.inner.take() {
      Some(ptr) => ptr.into_sole_pointee(),
      // Unreachable for the reason `get` states: the slot is emptied only by a method that
      // consumes the value it emptied.
      None => unreachable!("a live `Nest` always holds its pointer"),
    }
  }
}

impl<P: NestPtr> Drop for Nest<P> {
  fn drop(&mut self) {
    // Nothing to unlink when the slot was already taken by `into_inner`, and nothing when the
    // pointer is shared and another owner remains.
    let Some(mut pointee) = self.take() else {
      return;
    };
    // Every `Nest` that the walk releases is one whose slot it has emptied, so the re-entry into this
    // `drop` finds `None` and returns. That is the one frame this walk ever spends on the tree these
    // types form.
    release_below(&mut pointee);
  }
}

/// `#[inline(always)]` on this and on the five forwarding impls below it, and that is a stack
/// measurement rather than a speed one.
///
/// `Clone`, `Debug` and `PartialEq` on a type enum stay recursive by design — they are calls
/// somebody makes, unlike the release — so what this wrapper must not do is take levels off the
/// depth at which they abort. At opt-level 0 a plain `#[inline]` is a hint to a pass that is not
/// running, so each forward was a native frame per level; `inline(always)` is honoured by rustc's
/// MIR inliner there. It gave `Type`'s `{:?}` ceiling back in full and about a fifth of the other
/// two. In release it changes nothing, because nothing was left to inline. The module header has
/// the four columns.
impl<P: NestPtr> Deref for Nest<P> {
  type Target = P::Pointee;

  #[inline(always)]
  fn deref(&self) -> &Self::Target {
    self.get()
  }
}

impl<P: NestPtr> AsRef<P::Pointee> for Nest<P> {
  #[inline(always)]
  fn as_ref(&self) -> &P::Pointee {
    self.get()
  }
}

impl<P: NestPtr + Clone> Clone for Nest<P> {
  /// The pointer's own clone: deep for a [`Box`], a refcount bump for an [`Rc`] or an [`Arc`],
  /// which is what the arm did before this type stood in it.
  ///
  /// Written out rather than delegated to [`Option::clone`], which is the same three lines, for a
  /// reason that is entirely about the stack. `Option::clone` builds its `Some` **around** the
  /// inner clone, so at opt-level 0 its frame is live for the whole of the recursion below it —
  /// one more native frame per level of a chain, on the impl whose ceiling is the lowest of the
  /// three. Measured on `aarch64-apple-darwin`, one child process per depth on an 8 MiB thread:
  /// `graphql::ast::Type::clone` aborted at **14 997** levels through `Option::clone` and at
  /// **15 906** written out, against a `9f584d6` base of 16 932 — the residual charge for standing
  /// this type in the arm falls from 11.4% to 6.1%. In release the two are the same code.
  ///
  /// The `allow` below buys those 5.3 percentage points of ceiling, so it is a measurement rather
  /// than a style preference. The lint's own suggestion is measurably the worst of the three:
  /// `self.inner.as_ref().map(P::clone)` aborts at **14 186**, because `Option::map`'s frame is
  /// live across the recursion exactly as `Option::clone`'s is and the call it takes is another
  /// one on top.
  #[allow(
    clippy::manual_map,
    reason = "Option::map's frame is live across the recursion at opt-level 0 and costs one more \
              than Option::clone's: measured, Type::clone aborts at 15 906 levels written out, \
              14 997 through Option::clone and 14 186 through the suggested map"
  )]
  #[inline(always)]
  fn clone(&self) -> Self {
    Self {
      inner: match self.inner.as_ref() {
        Some(ptr) => Some(ptr.clone()),
        None => None,
      },
    }
  }
}

impl<P: NestPtr> fmt::Debug for Nest<P>
where
  P::Pointee: fmt::Debug,
{
  /// The pointee, as the pointer prints it — this wrapper is not part of what a type *is*.
  #[inline(always)]
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Debug::fmt(self.get(), f)
  }
}

impl<P: NestPtr> PartialEq for Nest<P>
where
  P::Pointee: PartialEq,
{
  #[inline(always)]
  fn eq(&self, other: &Self) -> bool {
    self.get() == other.get()
  }
}

impl<P: NestPtr> Eq for Nest<P> where P::Pointee: Eq {}

impl<P: NestPtr> core::hash::Hash for Nest<P>
where
  P::Pointee: core::hash::Hash,
{
  #[inline(always)]
  fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
    self.get().hash(state);
  }
}
