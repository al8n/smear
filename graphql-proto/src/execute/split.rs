//! The executor's privacy boundary: one holder, one state, and the one split that pairs them.
//!
//! [`Executor`]'s two fields live here and nowhere else, so no code in `execute/`, `collect/` or
//! `request/` can build an `Executor` without [`Executor::from_holder`], replace its holder, or
//! pair one executor's holder with another's state. [`ExecState`] carries a private zero-sized
//! field and derives neither `Default` nor `Clone`, so no code outside this file can build a
//! fresh state to swap into a live executor either.

use std::vec::Vec;

use smear_compiler::schema::{RootOperation, Sym, TypeId, builtin};
use smear_parser::graphql::ast::{Field, SelectionSet};
use tokora::SimpleSpan;

use crate::{
  Argument, Extensions, Limits, Values,
  collect::{Fragments, Interner, Scratch, Visits},
  error::Row,
  hold::{Borrowed, Hold, Store, TOKEN},
  response::{NONE, Slot},
};

use super::{Entry, Meta, Phase};

/// Draft §6's executor, for a query, a mutation or a subscription.
///
/// See [the crate root](crate) for the shape, why it has that shape, and a worked example.
///
/// # What every public `&mut self` method owes, on two axes
///
/// ## Axis 1 — the release
///
/// A driver's call in is the first moment the executor learns that the *previous* call's borrows
/// have ended: the [`FieldRequest`](crate::FieldRequest) it handed out is gone, so the arguments
/// it carried can be retired, and the object value the last offer parked can be settled. Neither
/// release can happen when the lend ends, because at that instant the driver still holds the
/// borrow. **So every public method taking `&mut self` must call `on_entry` before it does
/// anything else** — or discharge the same obligation another way and say which.
///
/// ## Axis 2 — the phase, which is now two axes
///
/// One *execution* is in one of three phases: **Idle** (`!started`), **Running**
/// (`started && !delivered`), **Delivered** (`started && delivered`). A method is not owed a call
/// in every one of them, and accepting a call from a phase where it cannot mean anything is not
/// harmless — it is a success return for work that will never happen. A phase a method excludes has
/// to be kept out by a flag test, or be impossible for a stated structural reason.
///
/// The **operation kind** is the second axis and it is outer: the private `Phase` slot — named
/// rather than linked, being private, the way `request/error/mod.rs` names its own module header
/// — says whether the executor is running a query, a mutation or a subscription, and for a
/// subscription which [`ResponseStream`](crate::ResponseStream) state it is in. Draft §6.2.3's
/// five entry points read it and the other nine do not, which is the column the last two rows of
/// the table below add. The two axes are not the same question — a subscription's `Idle` is
/// "between events", where a query's is "before the operation" — and collapsing them is how a
/// machine ends up delivering an event's response into a stream that has already completed.
///
/// | method | discharge | execution phases | stream states | how the rest are kept out |
/// |---|---|---|---|---|
/// | [`start`](Executor::start) | `on_entry`, and then `reset` on every path that begins an operation — which retires the arguments and drops the whole slot vector, parked object included | all three | the three **endings** | tests the stream state and **refuses** an open one, because a `reset` would delete the §6.2.3.3 obligation before the driver could read it |
/// | [`poll_resolve`](Executor::poll_resolve) | `on_entry` | Running | — | tests `started`; Delivered needs none, since delivery implies an empty ready chain and no live requests |
/// | [`handle_resolved`](Executor::handle_resolved) | `on_entry` | Running | — | the [`ReqId`](crate::ReqId)'s epoch and generation — an id from another phase is stale and ignored |
/// | [`handle_field_error`](Executor::handle_field_error) | `on_entry` | Running | — | the same id validation |
/// | [`handle_field_error_with`](Executor::handle_field_error_with) | `on_entry` | Running | — | the same id validation, and a stale id hands the map back as `Stale` rather than recording anything |
/// | [`poll_abandoned`](Executor::poll_abandoned) | `on_entry` | Running **and Delivered** | — | the abandoned count, which `reset` zeroes. Delivered is deliberate: `poll_response` does not withhold on abandoned entries, so this is how they are retired afterwards |
/// | [`set_extensions`](Executor::set_extensions) | `on_entry` | Running | — | tests both flags and **refuses**, because a map accepted outside Running is one no response will ever carry |
/// | [`take_extensions`](Executor::take_extensions) | `on_entry` | all three | — | — outside Running there is no map, and `None` is the truthful answer |
/// | [`poll_response`](Executor::poll_response) | `on_entry` | Running | Streaming | tests both flags; the stream test is a **transition** rather than a guard — taking the result is what discharges a §6.2.3.2 ending recorded while the event was running |
/// | [`handle_source_stream`](Executor::handle_source_stream) | `on_entry` | Idle | Creating | tests the stream state; Creating implies `!started`, since §6.2.3.1 begins no execution |
/// | [`handle_source_event`](Executor::handle_source_event) | `on_entry` | Idle **and Delivered** | Streaming | tests the stream state, and Running is kept out by the conjunction of both flags — that pair *is* draft §6.2.3.2's ordering |
/// | [`handle_source_complete`](Executor::handle_source_complete) | `on_entry` | all three | Streaming | tests the stream state; every execution phase is reachable when a source stream ends, including mid-event — and in Running the two flags decide whether the ending is *performed* or *recorded* |
/// | [`handle_source_error`](Executor::handle_source_error) | `on_entry` | all three | Streaming | the same |
/// | [`unsubscribe`](Executor::unsubscribe) | `on_entry` | all three | Creating **and** Streaming | tests the stream state; §6.2.3.3 may arrive at any moment, which is what cancellation is |
///
/// A row with no stream state performs no `Phase` test, and means the same thing under every
/// operation kind. That is a claim about the code and it is checked as one, in both directions.
///
/// **Two rows read the slot without gating on it, and both arrived in the same review round.**
/// `start` refuses the states it does not name, and `poll_response` performs a transition in the
/// one it does. Neither is the column drifting: both are the claim it exists to make — that the
/// method does not mean the same thing under every operation kind — and a row that read `Phase`
/// while naming no state would fail the check either way.
///
/// ## What holds the table to the code
///
/// Two tests, and neither is sufficient alone — a table can be complete and wrong, and a release
/// can be real and unlisted.
/// `execute::tests::every_public_entry_point_declares_its_discharge_and_its_phases` derives the set
/// of `&mut self` methods from `execute/mod.rs`'s own source, the crate-visible ones as well as the
/// public ones this table lists, and fails on one the test's copy of the table does not name, one
/// whose body does not *open* with the discharge it claims, one whose declared flag tests are not
/// the flag tests the body performs, an excluded phase with neither a guard nor a structural
/// reason, or a row whose stream-state column disagrees with whether the body reads `Phase` at all.
/// `execute::tests::every_public_entry_point_settles_the_previous_call` drives each of them with
/// both lends open and fails on one that does not close them.
///
/// **Both axes are here because review found a defect on each, and they were one mistake.**
/// `set_extensions` and `take_extensions` shipped without `on_entry`, so a driver could drop a
/// `FieldRequest`, call one of them, and leave a handle open with nothing in the response to show
/// for it. `set_extensions` then also accepted a map before `start` — which the next `start`
/// dropped — and after delivery, where no response could carry it. The first table was complete
/// along the release axis and blind along the phase one. The obligation had been written down for
/// years, on `on_entry` itself, in a comment that even predicted which later phases would inherit
/// it. Prose one level away from the decision is not a mechanism, and **a table is only as wide as
/// its columns**: when a ninth entry point arrives, the failure to expect is not a missing row.
///
/// Five arrived, and the prediction held exactly. Draft §6.2.3's entry points are legal or illegal
/// on a dimension the two flags cannot express — a subscription that has completed still has
/// `started` and `delivered` saying whatever the last event left them saying — so the stream-state
/// column is the third one, added with the rows rather than after them. It carries its own
/// two-way check for the reason the other two do: a column whose entries nothing compares against
/// the code is a list, and a list is what this table exists instead of.
pub struct Executor<'h, S, V, H = Borrowed<'h, S>>
where
  V: Values,
  H: Hold<'h, S>,
{
  // Declared first so the state drops before the holder that backs its kept references.
  state: ExecState<'h, S, V, H>,
  // Set by `from_holder` and never replaced.
  holder: H,
}

/// Every mutable field of an [`Executor`], held beside its holder so methods can borrow `&H` and
/// `&mut ExecState` disjointly.
///
/// Its fields are `pub(super)`, except `only_here`, which is private to this file: no code
/// outside `split.rs` can construct one, and it derives neither `Default` nor `Clone`.
pub(crate) struct ExecState<'h, S, V, H>
where
  V: Values,
  H: Hold<'h, S>,
{
  /// The document's named fragments, indexed by name so that a spread costs a probe rather than a
  /// scan of every definition.
  ///
  /// Indexed on the first fragment spread and **charged against
  /// [`max_selection_visits`](Limits::max_selection_visits) when it is**, then kept across every
  /// [`reset`](Self::reset). Indexing in the constructor instead made an executor built per
  /// execution pay `executions × definitions` before any ceiling existed, and filling a table from
  /// names the *document* chooses without charging for it is a hole a charged lookup does not
  /// close. See `collect::Fragments`.
  ///
  /// The **table** survives a reset; the **charge** does not. Every operation pays the pass, and an
  /// operation that finds the table already built pays exactly what building it would have cost, so
  /// a request's answer does not depend on what this executor was asked before it. See
  /// `collect::Fragments::build` for the retry that used to be admitted.
  pub(super) fragments: Fragments<'h, S, H::Store>,
  pub(super) limits: Limits,
  /// `__typename`'s symbol in this schema, resolved once so that `expand` recognises the
  /// meta-field with an integer comparison rather than a name lookup per collected group.
  ///
  /// `None` means the schema never interned the name, which
  /// [`Schema::build`](smear_compiler::schema::Schema::build) cannot produce — it interns all
  /// three meta-field names unconditionally. Treating it as "no meta-field here" keeps the branch
  /// total instead of resting on that.
  pub(super) typename: Option<Sym>,
  /// `__schema`'s and `__type`'s symbols, resolved once for the reason `typename` is, and `None`
  /// under the same terms.
  ///
  /// `expand` compares a group against these before it asks whether the object is the query root
  /// type, so two integer comparisons are all an ordinary field pays for them.
  pub(super) schema_field: Option<Sym>,
  pub(super) type_field: Option<Sym>,
  /// The schema's query root type, resolved once so `introspect` and `answers_at_root` test an
  /// object type with an integer comparison rather than reading the schema on every object.
  pub(super) query_root: Option<TypeId>,

  pub(super) slots: Vec<Slot<V::Value>>,
  /// The greatest [`Slot::depth`] any position in `slots` carries.
  ///
  /// A high-water mark and not a scan, for the reason [`Slot::depth`] is a field and not a walk:
  /// the only two places a position is created both know its depth as they write it, so keeping the
  /// maximum costs one comparison and reading it costs nothing. It is what
  /// [`Response::depth`](super::Response::depth) answers, and what lets a serialiser size a
  /// per-level structure — one frame per open container — before it descends.
  ///
  /// **Over the positions this executor CREATED, which is not quite the positions a reader will
  /// see.** Draft §6.4.4's discard marks a subtree and leaves it in place — that is the whole of
  /// how it is cheap — so a chain that was built and then nulled still counts here while it renders
  /// as a single `null`. Lowering it again would need the number of live positions at each depth,
  /// which is a table on the executor's hot path; what it is instead is an upper bound, bounded in
  /// turn by [`Limits::max_response_slots`] like the slab it is a fact about. `Response::depth`
  /// says the same thing to a caller.
  pub(super) max_depth: u32,
  pub(super) meta: Vec<Meta<'h, S, H::Store>>,
  pub(super) merged: Vec<<H::Store as Store<'h>>::Stored<Field<S>>>,
  pub(super) locations: Vec<SimpleSpan>,
  pub(super) interner: Interner,
  /// Definitions the draft §6.1 operation lookup has read, over the executor's whole life.
  ///
  /// Counted for the reason `collect::Fragments`'s `walked` is: the lookup charges one unit before
  /// each definition it reads, so the budget and the read count agree by construction and a
  /// version that charged *after* the read — or charged the slice length and then walked it —
  /// would agree with itself just as well. Only a count taken at the read itself can say a refused
  /// lookup read nothing.
  #[cfg(test)]
  pub(super) operation_definitions_walked: u64,
  pub(super) errors: Vec<Row>,
  /// Draft §7.1.6's per-error `extensions` maps, which a [`Row`] indexes by position.
  ///
  /// # A side table, so the error that carries no map pays for none
  ///
  /// [`Row`] holds a `u32` index here rather than a map, with `NONE` for none. Every error the
  /// executor raises, and every driver error reported without a map, is therefore four bytes and no
  /// allocation, which is the property `error.rs`'s header keeps for messages; only
  /// [`handle_field_error_with`](Executor::handle_field_error_with) pushes, and only for the error
  /// it records.
  ///
  /// # It lives and dies with the rows
  ///
  /// A map is the response's — [`Error::extensions`](crate::Error::extensions) reads it — and not
  /// the tree's, so it is released the way `extensions` is: by name, in `reset`, at the next
  /// `start` or source event, or with the executor. A row whose position draft §6.4.4 later
  /// discards is still a row, so its map is still read and is kept with it. `restore` truncates
  /// this with the rows, which a refused expansion cannot in fact reach, for the reason
  /// [`Mark`](super::Mark) gives.
  ///
  /// Each map arrived re-checked against this executor's two extension ceilings and with its
  /// allocations re-derived, so what this holds is bounded by `max_response_slots` maps of bounded
  /// size — [`Limits::max_extension_entries`] states the product.
  pub(super) error_extensions: Vec<Extensions<V::Value>>,
  /// The draft §7.1.7 *Extensions* entry for this operation, or `None` when the response has none.
  ///
  /// # `proto` owns the top level, the driver owns every value under it
  ///
  /// §7.1.7 makes one structural demand — "if set, must have a map as its value" — and then stops:
  /// "there are no additional restrictions on its contents". Those two clauses draw the seam. The
  /// top level is where the specification requires a shape, so `Extensions` owns it and the illegal
  /// shapes cannot be written; everything below is representation, so each value is one `V::Value`
  /// the driver hands over and nothing here reads.
  ///
  /// This was an opaque `V::Value` for the whole entry first, and review corrected it. That version
  /// let safe driver code reach a `Response` carrying `"extensions": null` with no error anywhere,
  /// and `proto` could not detect it: `Values` has no `is_map`, and must not grow one, because each
  /// of its methods discharges a numbered draft §6 step. `extensions.rs` carries the full argument
  /// and prices the container.
  ///
  /// # It is released like an argument, not like a slot
  ///
  /// The response *tree* releases its values by being cleared, and this one is not in the tree, so
  /// `reset` drops it by name. A value in it may be a wasm or FFI handle — `scratch_args` carries
  /// that argument at length — and one kept past the operation it belongs to holds open whatever it
  /// names.
  pub(super) extensions: Option<Extensions<V::Value>>,

  pub(super) inflight: Vec<Entry>,
  pub(super) epoch: u64,
  pub(super) free: u32,
  pub(super) live: u32,
  pub(super) abandoned: u32,
  pub(super) abandon_cursor: u32,

  pub(super) ready_head: u32,
  pub(super) ready_tail: u32,

  /// The one object whose last reader departed during the offer being returned, or [`NONE`].
  ///
  /// `poll_resolve` cannot transition that object on the spot: the `FieldRequest` it is about to
  /// return borrows the very value the transition would drop. So the slot is parked here and every
  /// entry point settles it before doing anything else — the discipline `retire_arguments` already
  /// implements, for the same reason, because the executor first learns a lend has ended when the
  /// driver calls back in.
  ///
  /// One cell is enough: an offer takes one slot out of Ready, so at most one parent can reach zero
  /// per offer.
  pub(super) deferred: u32,

  /// The next top-level field draft §6.2.2's serial rule is withholding, or [`NONE`].
  ///
  /// # It is the ready chain, cut
  ///
  /// A mutation's root expands exactly as a query's does and enqueues every top-level field;
  /// [`withhold_serial`](Self::withhold_serial) then severs the chain after its head. The withheld
  /// fields keep their `next_ready` links — they are still a list, just not one `ready_head`
  /// reaches — and [`release_serial`](Self::release_serial) splices one back each time the previous
  /// field's subtree is complete or cancelled. That is the whole of serial execution: no queue is
  /// allocated, no flag is consulted, and no ordering contract is handed to a driver, because
  /// `poll_resolve` cannot offer what is not on the chain.
  ///
  /// # The cost, because this is where the product would have been
  ///
  /// A splice is one link and the cursor only moves forward, so a mutation of `M` top-level fields
  /// spends `M` steps over the whole operation however many positions the driver's answers build.
  /// The shape being avoided is the obvious implementation: deciding *which field is next* by
  /// scanning the root's children, or *whether the previous subtree is done with* by walking it.
  /// Either is paid once per offer — and offers are the **driver's** quantity while `M` and the
  /// subtree's shape are the **document's**, which is the product [`Limits`] refuses to meet a
  /// fourth time. There is no ceiling here because there is no product: `release_serial` reads two
  /// counters and follows one link. `serial_steps` is what keeps that measured rather than claimed.
  pub(super) serial_next: u32,

  /// Links [`release_serial`](Self::release_serial) has followed, over this executor's whole life.
  ///
  /// Counted for the reason `collect::Fragments::compares` is. A serial gate that costs `M` and one
  /// that costs `M` per offer produce the same response, so no assertion on a response separates
  /// them and a clock is not a gate.
  pub(super) serial_steps: u64,

  /// Which of draft §6.2's three operations is running. See [`Phase`].
  ///
  /// The at-most-one operation-kind slot, and the *outer* of the executor's two phase axes: this
  /// says which operation, and `started`/`delivered` say where one execution of it has got to. For
  /// a query or a mutation the two collapse — there is exactly one execution — and for a
  /// subscription they do not, which is the whole of draft §6.2.3.2 inside this machine.
  pub(super) phase: Phase<'h, S, H::Store>,

  /// Whether an execution is running: one query, one mutation, or **one draft §6.2.3.2 event**.
  ///
  /// It is per *execution* and not per operation, which is what lets a subscription reuse every
  /// other field here unchanged. A subscription's `start` leaves this `false` — §6.2.3.1 begins no
  /// execution, so there is nothing for `poll_resolve` to offer and nothing for `poll_response` to
  /// deliver — and each `handle_source_event` sets it, exactly as `start` does for the other two.
  pub(super) started: bool,
  /// Whether the running execution's response has been taken.
  ///
  /// For a query or a mutation this is terminal. For a subscription it is the intake gate: it is
  /// what makes `handle_source_event` refuse while the previous event's draft §7.1.1 execution
  /// result is still undelivered, and the next accepted event clears it by resetting.
  pub(super) delivered: bool,

  /// Everything one draft §6.3 collection reuses from the last. See `collect::Scratch`.
  pub(super) scratch: Scratch<'h, S, H::Store>,
  pub(super) scratch_sets: Vec<<H::Store as Store<'h>>::Stored<SelectionSet<S>>>,
  /// What is left of [`Limits::max_selection_visits`] for this operation.
  pub(super) visits: Visits,
  /// Draft §6.4.1's surviving arguments, for the one request `poll_resolve` is offering.
  ///
  /// The only driver values the executor owns that are not part of the response at all, and so not
  /// released by the response tree — nor are `extensions` and `error_extensions`, which *are* part
  /// of the response and still outside the tree. Those three are the executor's only values that
  /// have to be dropped by name.
  ///
  /// An [`ArgumentSource::Variable`](crate::ArgumentSource::Variable) carries the very value §6.4.1
  /// checked rather than the name to look it up by — see that variant for why it must — which makes
  /// this vector the owner of a `V::Value` that may be a wasm or FFI handle, and a handle held past
  /// the position it was checked for holds open whatever it names.
  ///
  /// It has exactly one reader, and [`retire_arguments`](Self::retire_arguments) is what that
  /// buys.
  pub(super) scratch_args: Vec<Argument<'h, S, V::Value, H::Store>>,
  /// How deep into each written argument's spelling draft §6.4.1's scan has already been charged,
  /// in [`byte_units`](crate::collect::byte_units), parallel to the entries the scan has admitted.
  ///
  /// **A high-water mark per entry, because the scan reads one entry once per *declared*
  /// argument.** The entry's opening unit is taken once — that is what `paid` counts — and the
  /// runs past it are taken as a comparison reaches them and never again, so the ledger reads the
  /// deepest prefix of each written spelling that any comparison examined. Charging each
  /// comparison in full instead would put the schema's argument count into the caller's ledger a
  /// second time: sixty-four declared names sharing an eight-byte prefix with sixty-four written
  /// ones of the same length is 4,096 full comparisons at one position, and
  /// [`max_response_slots`](Limits::max_response_slots) admits `2^20` positions.
  ///
  /// Cleared with `scratch_args` at every coercion, so it is one field's population and never an
  /// operation's.
  pub(super) arg_prefix: Vec<u32>,

  /// Keeps construction inside `split.rs` so no other module can build a fresh state to swap into
  /// a live executor.
  only_here: (),
}

impl<'h, S, V, H> Executor<'h, S, V, H>
where
  S: 'h,
  V: Values,
  H: Hold<'h, S>,
{
  /// Creates an executor over a holder and a chosen set of ceilings.
  ///
  /// Nothing happens until [`start`](Executor::start), and nothing is allocated here. The one
  /// thing that could reasonably have happened here — indexing the document's named fragments —
  /// happens on the first fragment spread instead, so that its cost is charged to the operation
  /// that needs it rather than paid once per executor outside every ceiling.
  pub fn from_holder(holder: H, limits: Limits) -> Self {
    let (typename, schema_field, type_field, query_root) = {
      let schema = H::get(holder.schema(TOKEN), TOKEN);
      (
        schema.sym(builtin::TYPENAME_FIELD.as_bytes()),
        schema.sym(builtin::SCHEMA_FIELD.as_bytes()),
        schema.sym(builtin::TYPE_FIELD.as_bytes()),
        schema.root(RootOperation::Query),
      )
    };
    Self {
      state: ExecState {
        fragments: Fragments::new(),
        limits,
        typename,
        schema_field,
        type_field,
        query_root,
        slots: Vec::new(),
        max_depth: 0,
        meta: Vec::new(),
        merged: Vec::new(),
        locations: Vec::new(),
        interner: Interner::new(limits.max_interned_bytes.get()),
        #[cfg(test)]
        operation_definitions_walked: 0,
        errors: Vec::new(),
        error_extensions: Vec::new(),
        extensions: None,
        inflight: Vec::new(),
        epoch: 0,
        free: NONE,
        live: 0,
        abandoned: 0,
        abandon_cursor: 0,
        ready_head: NONE,
        ready_tail: NONE,
        deferred: NONE,
        serial_next: NONE,
        serial_steps: 0,
        phase: Phase::Idle,
        started: false,
        delivered: false,
        scratch: Scratch::default(),
        scratch_sets: Vec::new(),
        visits: Visits::new(limits.max_selection_visits.get()),
        scratch_args: Vec::new(),
        arg_prefix: Vec::new(),
        only_here: (),
      },
      holder,
    }
  }

  /// Pairs this executor's holder with a mutable borrow of its state.
  #[inline(always)]
  pub(super) fn split(&mut self) -> (&H, &mut ExecState<'h, S, V, H>) {
    (&self.holder, &mut self.state)
  }

  /// Pairs this executor's holder with a shared borrow of its state.
  #[inline(always)]
  pub(super) const fn split_ref(&self) -> (&H, &ExecState<'h, S, V, H>) {
    let () = self.state.only_here;
    (&self.holder, &self.state)
  }
}
