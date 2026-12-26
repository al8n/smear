//! Draft §4's `__schema` and `__type`, answered from the [`Schema`] with no driver involvement.
//!
//! # Why the executor answers them
//!
//! Every value under the two meta-fields is a fact about the schema the executor already holds,
//! so asking a driver for one would ask it to restate the executor's own input — and leave it free
//! to restate it wrongly, the reason `__typename` was taken out of its hands first. So `expand`
//! never offers them: it commits each one as a [`State::MetaField`] placeholder, and the walk here
//! answers every placeholder, and every meta object beneath it, before the call that collected
//! them returns. That call is [`start`](Executor::start), for the root, or the
//! [`handle_resolved`](Executor::handle_resolved) that completed an object of the query root type.
//! [`poll_resolve`](Executor::poll_resolve) and [`poll_response`](Executor::poll_response) never
//! meet a meta position, and `{ __schema { … } }` is delivered with nothing enqueued, the way a
//! `__typename`-only selection set is.
//!
//! Only the query root type answers `__schema` and `__type`, matched by type and by symbol, which
//! is draft §4.4's own placement of them: an object of that type answers them wherever it stands,
//! and no other type has the fields at all.
//!
//! # A worklist, and no nested `expand`
//!
//! A meta object's selection set is collected by the same `expand` every object uses —
//! fragments, aliases, `@skip` and `@include`, `__typename` and the budgets all come with it — and
//! `expand` must not call back into this walk, or the depth of an introspection query would be the
//! depth of the native stack. So the walk drives `expand` from a loop: `introspect` answers the
//! placeholders one object holds, a meta object among the answers is queued, and the loop takes
//! each queued object, runs draft §6.4.3's `MergeSelectionSets` over it, `expand`s it, and answers
//! the placeholders that produced. One collection scratch serves every object, as it does for the
//! rest of the executor.
//!
//! The queue is threaded through [`Slot::next_ready`](crate::response::Slot::next_ready), first in
//! first out. A meta position is never on the ready chain, so the link is free to borrow, and the
//! walk holds no buffer of its own: there is nothing for [`Limits`](super::Limits)'s census of
//! retained buffers to account for.
//!
//! # What the walk spends
//!
//! Every position it creates is a position like any other, charged against
//! [`max_response_slots`](super::Limits::max_response_slots) by `push_child`, and every meta
//! object's collection is charged against
//! [`max_response_metadata`](super::Limits::max_response_metadata) and
//! [`max_selection_visits`](super::Limits::max_selection_visits) by `expand`. Two things are this
//! walk's own and are charged here against the visit ceiling, both before the work they pay for:
//!
//! - **One unit per schema member a list reads**, whether or not `includeDeprecated` lets it
//!   through, and one per possible-object word an interface's `possibleTypes` scans. A list a
//!   filter empties creates no position, so without the charge `fields(includeDeprecated: false)`
//!   over a type whose fields are all deprecated would cost a schema's width per alias and nothing
//!   any ceiling counts — positions are the client's to multiply and the width is the deployment's,
//!   which is the product [`Limits`](super::Limits) refuses.
//! - **The bytes of `__type`'s name**, one pass per walk over them, for the reason
//!   [`Values::type_name`]'s spelling is charged: a lookup hashes the whole name, and the name is
//!   the request's.
//!
//! # Refusals unwind where they happen
//!
//! A ceiling that refuses a list's element, or the walk's own charge, restores the list to the
//! mark it took before its first element and fails it there, as `complete`'s list arm does, and
//! nothing is created under a failed position afterwards — the invariant `discard`'s amortised
//! bound rests on. A refused meta object's collection is `expand`'s own refusal, restored by
//! `expand`.
//!
//! The consequence worth stating is draft §6.4.4's, not this walk's. `__schema` is `__Schema!`,
//! `types` is `[__Type!]!` and each of its elements is non-null, so a refusal at `types` or at the
//! collection of any type in it nulls `__schema` and the object it was selected on — for a
//! `__schema` at the root, the operation's whole `data`. A refusal deeper stops at the first
//! nullable position on the way up — a type's `fields`, say, which is `[__Field!]`.
//!
//! # Order
//!
//! Every list is in the order the document declared it, which is what the schema's order tables
//! keep:
//! fields, arguments, input fields, enum values, interfaces and directives as written, and
//! `__Schema.types` in the type table's own order — the document's types, then the meta-schema,
//! then the built-in scalars the document did not spell out. Two lists have no declared order and
//! take a stated one instead: a directive's `locations` come in [`DirectiveLocation`] bit order,
//! and an interface's `possibleTypes` in object order, which is the type table's. A union's
//! members are declared, and come as declared.
//!
//! [`DirectiveLocation`]: smear_compiler::schema::DirectiveLocation

use std::string::String;

use smear_compiler::schema::{
  InputValueDef, PackedType, Range32, RootOperation, Schema, Sym, Text, TypeId, TypeKind, builtin,
  is_reserved,
};
use smear_parser::{graphql::ast::InputValue, lexer::string_value_pieces};
use tokora::SimpleSpan;

use crate::{
  ArgumentSource, Values,
  collect::{Visits, byte_units},
  error::{ArgumentRef, FieldBudget, FieldCoordinate, Raw},
  hold::{Hold, TOKEN},
  request::field_name_bytes,
  response::{Entity, FlatRun, Key, MetaKind, MetaLeaf, NONE, State, TypeMember, TypeRef},
};

use super::{Coercion, ExecState, Mark};

// `std` as well as `test`: its cases read the crate's counting allocator, which only a `std` build
// of its tests installs.
#[cfg(all(test, feature = "std"))]
mod tests;

/// `__schema`, as the bytes a field's name is matched on.
const SCHEMA_FIELD: &[u8] = builtin::SCHEMA_FIELD.as_bytes();

/// `__type`, as the bytes a field's name is matched on.
const TYPE_FIELD: &[u8] = builtin::TYPE_FIELD.as_bytes();

/// What one meta field resolves to, short of a list.
#[derive(Clone, Copy)]
enum Answer {
  Null,
  Leaf(MetaLeaf),
  Object(Entity),
}

/// One element of a meta list: an object the walk still has to collect, or a leaf.
#[derive(Clone, Copy)]
enum Element {
  Object(Entity),
  Leaf(MetaLeaf),
}

/// What reading `__type`'s `name` came to.
enum Read {
  /// The type the name names, or `None` for a name no type has — which `__type` answers `null`.
  Named(Option<TypeId>),
  /// The argument holds something that is not a string, which draft §6.4.1 step 5.j refuses.
  Invalid,
  /// [`max_selection_visits`](super::Limits::max_selection_visits) had no room for the lookup.
  Refused,
}

/// The meta objects whose selection sets are still to be collected, oldest first.
///
/// Threaded through [`Slot::next_ready`](crate::response::Slot::next_ready): see the module header.
#[derive(Clone, Copy)]
struct Pending {
  head: u32,
  tail: u32,
}

impl Pending {
  const EMPTY: Self = Self {
    head: NONE,
    tail: NONE,
  };
}

impl<'h, S, V, H> ExecState<'h, S, V, H>
where
  S: AsRef<[u8]> + 'h,
  V: Values,
  H: Hold<'h, S>,
{
  /// Whether `sym` on `object_type` is one of the two meta-fields only the query root type has.
  ///
  /// The symbols first, because they are what an ordinary field fails on: two integer comparisons,
  /// and the cached root type is tested only for a field that is spelled `__schema` or `__type`.
  #[inline]
  pub(super) fn answers_at_root(&self, object_type: TypeId, sym: Sym) -> bool {
    (Some(sym) == self.schema_field || Some(sym) == self.type_field)
      && self.query_root == Some(object_type)
  }

  /// Answers every draft §4 placeholder `expand` committed under `object`, and every meta object
  /// beneath them, before returning.
  ///
  /// `object_type` is the object's concrete type. Only the query root type can hold a placeholder
  /// that is not itself under a meta object, so any other type returns at once and an ordinary
  /// object pays one comparison.
  #[inline]
  pub(super) fn introspect<'r>(
    &mut self,
    holder: &'r H,
    ctx: &mut V,
    object: u32,
    object_type: TypeId,
  ) where
    'h: 'r,
  {
    if self.query_root != Some(object_type) || self.slots[object as usize].discarded {
      return;
    }
    self.introspect_query_root(holder, ctx, object);
  }

  fn introspect_query_root<'r>(&mut self, holder: &'r H, ctx: &mut V, object: u32)
  where
    'h: 'r,
  {
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    let mut pending = Pending::EMPTY;
    self.answer_fields(holder, ctx, object, &mut pending);
    while let Some(meta_object) = self.next_pending(&mut pending) {
      // Discarded after it was queued: a refusal under a sibling reached an ancestor, and nothing
      // may be created under a discarded position.
      if self.slots[meta_object as usize].discarded {
        continue;
      }
      let FlatRun { start, len } = self.meta[meta_object as usize].merged;
      if len == 1 {
        let field = holder.load(self.merged[start as usize], TOKEN);
        if let Some(set) = H::project_opt(field, |field| field.selection_set(), TOKEN) {
          let _ = self.expand_set(holder, schema, ctx, meta_object, set);
        } else {
          self.settle_pending(meta_object, 0);
        }
      } else {
        self.merge_selection_sets(holder, meta_object);
        let _ = self.expand(holder, schema, ctx, meta_object);
      }
      // A refused collection has already failed the object, and restored what it committed.
      if self.slots[meta_object as usize].discarded {
        continue;
      }
      self.slots[meta_object as usize].state = State::Expanded;
      self.answer_fields(holder, ctx, meta_object, &mut pending);
    }
  }

  /// Draft §6.4.3's `MergeSelectionSets` over a meta object, into `scratch_sets`, as `complete`
  /// runs it for any other object.
  ///
  /// A list element shares its field's metadata, so an element of `types` collects the
  /// sub-selections of every `types` selection merged into that response key.
  fn merge_selection_sets<'r>(&mut self, holder: &'r H, slot: u32)
  where
    'h: 'r,
  {
    let FlatRun { start, len } = self.meta[slot as usize].merged;
    self.scratch_sets.clear();
    for &field in &self.merged[start as usize..(start + len) as usize] {
      let field = holder.load(field, TOKEN);
      if let Some(set) = H::project_opt(field, |field| field.selection_set(), TOKEN) {
        self.scratch_sets.push(H::store(set, TOKEN));
      }
    }
  }

  /// Answers the placeholders among `object`'s children, in collection order.
  ///
  /// Stops when one of them takes `object` with it: a non-null meta field that fails propagates,
  /// and the siblings after it are already discarded by the time this would reach them.
  fn answer_fields<'r>(&mut self, holder: &'r H, ctx: &mut V, object: u32, pending: &mut Pending)
  where
    'h: 'r,
  {
    let mut child = self.slots[object as usize].first_child;
    while child != NONE {
      // Read first: answering a child may restore positions created under it, but never a sibling
      // `expand` created before any of them.
      let next = self.slots[child as usize].next_sibling;
      if let State::MetaField(of) = self.slots[child as usize].state {
        self.answer(holder, ctx, child, of, pending);
        if self.slots[object as usize].discarded {
          return;
        }
      }
      child = next;
    }
  }

  /// Answers one placeholder: the field of `of` that `slot`'s metadata names.
  ///
  /// Dispatched on the meta-schema's own spelling of the field, which `expand` found in the meta
  /// type's field table — so a field no arm names is one the meta-schema declares and draft §4 does
  /// not, and `null` is the answer that invents nothing.
  ///
  /// The spelling is matched as bytes: the schema stores it so, and reading it as a `str` would
  /// check its UTF-8 again for every meta field.
  fn answer<'r>(&mut self, holder: &'r H, ctx: &mut V, slot: u32, of: Entity, pending: &mut Pending)
  where
    'h: 'r,
  {
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    let field = field_name_bytes(schema, self.meta[slot as usize].field_row);
    let answer = match of {
      // `__schema` and `__type` are fields of the query root type, answered as fields of the
      // schema itself; `__Schema` has neither, so the two arms cannot meet a field of its own.
      Entity::Schema => match field {
        SCHEMA_FIELD => Answer::Object(Entity::Schema),
        TYPE_FIELD => match self.named_type(holder, ctx, slot) {
          Some(answer) => answer,
          None => return,
        },
        b"description" => match schema.description() {
          Some(_) => Answer::Leaf(MetaLeaf::SchemaDescription),
          None => Answer::Null,
        },
        b"types" => {
          return self.list(slot, pending, 0..schema.types().len() as u32, |index| {
            Some(Element::Object(Entity::Type(TypeRef::named(TypeId::new(
              index,
            )))))
          });
        }
        b"queryType" => root(schema, RootOperation::Query),
        b"mutationType" => root(schema, RootOperation::Mutation),
        b"subscriptionType" => root(schema, RootOperation::Subscription),
        b"directives" => {
          let Some(include) = self.include_deprecated(holder, ctx, slot) else {
            return;
          };
          let meta = schema.directive_meta();
          return self.list(
            slot,
            pending,
            schema.directive_order().iter().copied(),
            |at| {
              let meta = meta.get(at as usize)?;
              (include || !meta.deprecation().is_deprecated())
                .then_some(Element::Object(Entity::Directive(at)))
            },
          );
        }
        _ => Answer::Null,
      },
      Entity::Type(ty) => return self.answer_type(holder, ctx, slot, ty, field, pending),
      Entity::Field(TypeMember { owner, at }) => {
        let (Some(def), Some(meta)) = (
          schema.fields_of(owner).get(at as usize),
          schema.field_meta_of(owner).get(at as usize),
        ) else {
          return self.settle(slot, Answer::Null, pending);
        };
        match field {
          b"name" => Answer::Leaf(MetaLeaf::Name(def.name())),
          b"description" => text(meta.description()),
          b"args" => return self.arguments(holder, ctx, slot, def.args(), pending),
          b"type" => Answer::Object(Entity::Type(TypeRef::of(def.ty()))),
          b"isDeprecated" => Answer::Leaf(MetaLeaf::Bool(meta.deprecation().is_deprecated())),
          b"deprecationReason" => text(meta.deprecation().reason()),
          _ => Answer::Null,
        }
      }
      Entity::InputValue(row) => {
        let rows = Range32::new(row, row.saturating_add(1));
        let (Some(def), Some(meta)) =
          (schema.inputs(rows).first(), schema.input_meta(rows).first())
        else {
          return self.settle(slot, Answer::Null, pending);
        };
        match field {
          b"name" => Answer::Leaf(MetaLeaf::Name(def.name())),
          b"description" => text(meta.description()),
          b"type" => Answer::Object(Entity::Type(TypeRef::of(def.ty()))),
          b"defaultValue" => text(meta.default_value()),
          b"isDeprecated" => Answer::Leaf(MetaLeaf::Bool(meta.deprecation().is_deprecated())),
          b"deprecationReason" => text(meta.deprecation().reason()),
          _ => Answer::Null,
        }
      }
      Entity::EnumValue(TypeMember { owner, at }) => {
        let (Some(&value), Some(meta)) = (
          schema.enum_values_of(owner).get(at as usize),
          schema.enum_value_meta_of(owner).get(at as usize),
        ) else {
          return self.settle(slot, Answer::Null, pending);
        };
        match field {
          b"name" => Answer::Leaf(MetaLeaf::Name(value)),
          b"description" => text(meta.description()),
          b"isDeprecated" => Answer::Leaf(MetaLeaf::Bool(meta.deprecation().is_deprecated())),
          b"deprecationReason" => text(meta.deprecation().reason()),
          _ => Answer::Null,
        }
      }
      Entity::Directive(at) => {
        let (Some(def), Some(meta)) = (
          schema.directives().get(at as usize),
          schema.directive_meta().get(at as usize),
        ) else {
          return self.settle(slot, Answer::Null, pending);
        };
        match field {
          b"name" => Answer::Leaf(MetaLeaf::Name(def.name())),
          b"description" => text(meta.description()),
          b"locations" => {
            let locations = def.locations();
            return self.list(slot, pending, locations.iter(), |location| {
              Some(Element::Leaf(MetaLeaf::Location(location)))
            });
          }
          b"args" => return self.arguments(holder, ctx, slot, def.args(), pending),
          b"isRepeatable" => Answer::Leaf(MetaLeaf::Bool(def.is_repeatable())),
          b"isDeprecated" => Answer::Leaf(MetaLeaf::Bool(meta.deprecation().is_deprecated())),
          b"deprecationReason" => text(meta.deprecation().reason()),
          _ => Answer::Null,
        }
      }
    };
    self.settle(slot, answer, pending);
  }

  /// Answers one field of `__Type`, with draft §4's kind-dependent nulls.
  ///
  /// A wrapper — `LIST` or `NON_NULL` — answers `kind` and `ofType` and `null` for everything else.
  /// A named type answers `fields` and `interfaces` as an object or an interface, `possibleTypes`
  /// as an interface or a union, `enumValues` as an enum, `inputFields` and `isOneOf` as an input
  /// object and `specifiedByURL` as a scalar, and `null` for each of them otherwise; `ofType` is
  /// `null` for every named type. An object implementing nothing answers `interfaces` with `[]`.
  ///
  /// **The kind picks the answer; it does not decide whether the arguments are coerced.** `fields`,
  /// `enumValues` and `inputFields` take `includeDeprecated`, and draft §6.4.1 coerces a field's
  /// arguments before the field is resolved, whatever it will answer. So the argument is coerced
  /// first, once, on every `__Type` — a scalar, which has none of the three lists, and a wrapper
  /// reference as much as the kind that has the list — and a `null` for it is a field error on all
  /// of them. Only then does the kind choose between the list and `null`.
  fn answer_type<'r>(
    &mut self,
    holder: &'r H,
    ctx: &mut V,
    slot: u32,
    ty: TypeRef,
    field: &[u8],
    pending: &mut Pending,
  ) where
    'h: 'r,
  {
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    // Before the wrapper branch and before the kind is looked at, for the reason above. The other
    // fields declare no such argument, so `include` is not read for them.
    let include = if matches!(field, b"fields" | b"enumValues" | b"inputFields") {
      let Some(include) = self.include_deprecated(holder, ctx, slot) else {
        return;
      };
      include
    } else {
      false
    };
    let id = ty.id;
    let def = schema.type_def(id);
    let packed = PackedType::from_parts(def.name(), id, ty.wrappers);
    if packed.depth() != 0 {
      let answer = match field {
        b"kind" if packed.is_non_null() => Answer::Leaf(MetaLeaf::Kind(MetaKind::NonNull)),
        b"kind" => Answer::Leaf(MetaLeaf::Kind(MetaKind::List)),
        b"ofType" => match packed.strip_outer() {
          Some(inner) => Answer::Object(Entity::Type(TypeRef::of(inner))),
          None => Answer::Null,
        },
        _ => Answer::Null,
      };
      return self.settle(slot, answer, pending);
    }

    let kind = def.kind();
    let answer = match (field, kind) {
      (b"kind", _) => Answer::Leaf(MetaLeaf::Kind(MetaKind::Named(kind))),
      (b"name", _) => Answer::Leaf(MetaLeaf::Name(def.name())),
      (b"description", _) => text(schema.type_meta(id).description()),
      (b"specifiedByURL", TypeKind::Scalar) => text(schema.type_meta(id).specified_by()),
      (b"fields", TypeKind::Object | TypeKind::Interface) => {
        let fields = schema.fields_of(id);
        let meta = schema.field_meta_of(id);
        return self.list(
          slot,
          pending,
          schema.field_order_of(id).iter().copied(),
          |at| {
            let (def, meta) = (fields.get(at as usize)?, meta.get(at as usize)?);
            // The meta-fields are in the field tables draft §4.4 puts them in — `__typename` in
            // every composite type's, `__schema` and `__type` in the query root type's — and in no
            // server's `__Type.fields`: draft §4.4 defines them outside the type system, and the
            // builder admits no other `__`-prefixed field name.
            let shown = !is_reserved(schema.name_bytes(def.name()))
              && (include || !meta.deprecation().is_deprecated());
            shown.then_some(Element::Object(Entity::Field(TypeMember { owner: id, at })))
          },
        );
      }
      (b"interfaces", TypeKind::Object | TypeKind::Interface) => {
        return self.list(slot, pending, schema.interfaces_in_order(id), |interface| {
          Some(Element::Object(Entity::Type(TypeRef::named(interface))))
        });
      }
      (b"possibleTypes", TypeKind::Union) => {
        return self.list(
          slot,
          pending,
          schema.members_of(id).iter().copied(),
          |member| Some(Element::Object(Entity::Type(TypeRef::named(member)))),
        );
      }
      (b"possibleTypes", TypeKind::Interface) => {
        return self.possible_types_list(slot, pending, schema, id);
      }
      (b"enumValues", TypeKind::Enum) => {
        let meta = schema.enum_value_meta_of(id);
        return self.list(
          slot,
          pending,
          schema.enum_value_order_of(id).iter().copied(),
          |at| {
            let meta = meta.get(at as usize)?;
            (include || !meta.deprecation().is_deprecated()).then_some(Element::Object(
              Entity::EnumValue(TypeMember { owner: id, at }),
            ))
          },
        );
      }
      (b"inputFields", TypeKind::InputObject) => {
        // An input object's field group is a range of the input-value table, so a position in the
        // group is a row of the table once the range's start is added back.
        let start = def.fields().start();
        let meta = schema.input_field_meta_of(id);
        return self.list(
          slot,
          pending,
          schema.input_field_order_of(id).iter().copied(),
          |at| {
            let meta = meta.get(at as usize)?;
            (include || !meta.deprecation().is_deprecated())
              .then_some(Element::Object(Entity::InputValue(start + at)))
          },
        );
      }
      (b"isOneOf", TypeKind::InputObject) => Answer::Leaf(MetaLeaf::Bool(def.is_one_of())),
      _ => Answer::Null,
    };
    self.settle(slot, answer, pending);
  }

  /// `__Field.args` or `__Directive.args`: an argument group, in declaration order, filtered by
  /// `includeDeprecated`.
  fn arguments<'r>(
    &mut self,
    holder: &'r H,
    ctx: &mut V,
    slot: u32,
    args: Range32,
    pending: &mut Pending,
  ) where
    'h: 'r,
  {
    let Some(include) = self.include_deprecated(holder, ctx, slot) else {
      return;
    };
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    let start = args.start();
    let meta = schema.input_meta(args);
    self.list(
      slot,
      pending,
      schema.input_order(args).iter().copied(),
      |at| {
        let meta = meta.get(at as usize)?;
        (include || !meta.deprecation().is_deprecated())
          .then_some(Element::Object(Entity::InputValue(start + at)))
      },
    );
  }

  /// Writes one answer onto `slot`, queueing a meta object to be collected.
  ///
  /// `null` at a non-null position is draft §6.4.3 step 1's field error, as it is for a resolver's
  /// value. The meta-schema answers none — every non-null meta field has an answer in any schema
  /// that built — so this is the branch a disagreement between the meta-schema and this walk would
  /// take, rather than a `null` the schema forbids.
  fn settle(&mut self, slot: u32, answer: Answer, pending: &mut Pending) {
    match answer {
      Answer::Null if self.slots[slot as usize].ty.is_non_null() => {
        let (parent, field) = self.owner(slot);
        self.fail(slot, Raw::NullInNonNull(FieldCoordinate { parent, field }));
      }
      Answer::Null => self.slots[slot as usize].state = State::Null,
      Answer::Leaf(leaf) => self.slots[slot as usize].state = State::MetaLeaf(leaf),
      Answer::Object(entity) => {
        self.slots[slot as usize].state = State::MetaObject(entity);
        self.defer(pending, slot);
      }
    }
  }

  /// Answers a list-typed meta field with one element per member `positions` yields that
  /// `element` admits, each charged one visit before it is read.
  ///
  /// The two halves are separate so that the charge can stand between them: `positions` only steps
  /// through an order table or a range, and `element` is where a member is read — its metadata,
  /// for the `includeDeprecated` filter — and where one the filter drops answers `None`.
  ///
  /// A refusal — the visit ceiling, or [`max_response_slots`](super::Limits::max_response_slots)
  /// at an element — restores everything this list created and fails the list, as `complete`'s
  /// list arm does: the elements were about to be nulled with it, so `data` is unchanged, and their
  /// positions stop being charged against whatever comes next.
  fn list<T>(
    &mut self,
    slot: u32,
    pending: &mut Pending,
    positions: impl Iterator<Item = T>,
    mut element: impl FnMut(T) -> Option<Element>,
  ) {
    // Every list field of the meta-schema is declared one, so the item type is there; a meta-schema
    // that said otherwise would be answered with the `null` that invents nothing.
    let Some(item) = self.slots[slot as usize].ty.nullable().list_item() else {
      return self.settle(slot, Answer::Null, pending);
    };
    if self.refuse_if_rollback_exhausted(slot) {
      return;
    }
    self.slots[slot as usize].state = State::List;
    let mark = self.mark(slot);
    let queued = *pending;
    // An element index is below `max_response_slots`, which is a `u32`, because every element was
    // admitted by `push_child` under it.
    let mut index = 0u32;
    for position in positions {
      if !self.visits.take(1) {
        let (parent, field) = self.owner(slot);
        let limit = self.visits.limit();
        return self.unwind(
          slot,
          mark,
          pending,
          queued,
          Raw::IntrospectionBudget(FieldBudget {
            parent,
            field,
            limit,
          }),
        );
      }
      let Some(member) = element(position) else {
        continue;
      };
      let state = match member {
        Element::Object(entity) => State::MetaObject(entity),
        Element::Leaf(leaf) => State::MetaLeaf(leaf),
      };
      let Some(child) = self.push_child(slot, Key::Index(index), item, state) else {
        let (parent, field) = self.owner(slot);
        let limit = self.limits.max_response_slots.get();
        return self.unwind(
          slot,
          mark,
          pending,
          queued,
          Raw::ResponseBudget(FieldBudget {
            parent,
            field,
            limit,
          }),
        );
      };
      if let Element::Object(_) = member {
        self.defer(pending, child);
      }
      index += 1;
    }
  }

  /// Answers an interface's `__Type.possibleTypes` from its possible-object bitset.
  ///
  /// Each bitset word is charged one visit when entered, before reading its bits, and each set bit
  /// is charged one visit as a list member. Charging per word rather than upfront ensures an early
  /// refusal (such as `max_response_slots` on a member in an early word) does not spend visits on
  /// trailing words that are never read.
  fn possible_types_list(&mut self, slot: u32, pending: &mut Pending, schema: &Schema, id: TypeId) {
    let Some(item) = self.slots[slot as usize].ty.nullable().list_item() else {
      return self.settle(slot, Answer::Null, pending);
    };
    let Some(words) = schema.possible_objects(id) else {
      return self.settle(slot, Answer::Null, pending);
    };
    if self.refuse_if_rollback_exhausted(slot) {
      return;
    }
    let objects = schema.object_types();
    self.slots[slot as usize].state = State::List;
    let mark = self.mark(slot);
    let queued = *pending;
    let mut index = 0u32;
    for (word_idx, &word_bits) in words.iter().enumerate() {
      if !self.visits.take(1) {
        let (parent, field) = self.owner(slot);
        let limit = self.visits.limit();
        return self.unwind(
          slot,
          mark,
          pending,
          queued,
          Raw::IntrospectionBudget(FieldBudget {
            parent,
            field,
            limit,
          }),
        );
      }
      let base = word_idx * 64;
      let mut bits = word_bits;
      while bits != 0 {
        let bit = bits.trailing_zeros() as usize;
        bits &= bits - 1;
        if !self.visits.take(1) {
          let (parent, field) = self.owner(slot);
          let limit = self.visits.limit();
          return self.unwind(
            slot,
            mark,
            pending,
            queued,
            Raw::IntrospectionBudget(FieldBudget {
              parent,
              field,
              limit,
            }),
          );
        }
        let object = objects[base + bit];
        let state = State::MetaObject(Entity::Type(TypeRef::named(object)));
        let Some(child) = self.push_child(slot, Key::Index(index), item, state) else {
          let (parent, field) = self.owner(slot);
          let limit = self.limits.max_response_slots.get();
          return self.unwind(
            slot,
            mark,
            pending,
            queued,
            Raw::ResponseBudget(FieldBudget {
              parent,
              field,
              limit,
            }),
          );
        };
        self.defer(pending, child);
        index += 1;
      }
    }
  }

  /// Takes back everything a refused list created, and fails it.
  ///
  /// The queue goes back first, to what it held before the list's first element: those elements
  /// are the queue's suffix, and the restore is about to truncate them.
  fn unwind(&mut self, slot: u32, mark: Mark, pending: &mut Pending, queued: Pending, raw: Raw) {
    self.restore(slot, mark);
    *pending = queued;
    if queued.tail != NONE {
      self.slots[queued.tail as usize].next_ready = NONE;
    }
    self.fail(slot, raw);
  }

  /// Draft §4's `includeDeprecated`, read through draft §6.4.1: `None` when coercing it raised and
  /// the field is already nulled.
  ///
  /// The meta-schema declares it `Boolean! = false` (draft §4.2). An absent argument, or a variable
  /// the request did not supply, is the default, read as `false` here rather than off the literal
  /// [`ArgumentSource::SchemaDefault`] carries. An explicit `null` — written, or a variable's value
  /// — is draft §6.4.1 step 5.i.i's field error, which
  /// [`coerce_arguments`](ExecState::coerce_arguments) has raised before this reads anything, so no
  /// `null` reaches the match below. A variable is read through [`Values::as_bool`], as `@skip`'s
  /// is.
  ///
  /// Every site that declares the argument asks for it before it chooses an answer, and not only
  /// when the answer will be a list: `answer_type` asks for the three `__Type` lists on every type,
  /// so a `null` is a field error wherever it is written.
  fn include_deprecated<'r>(&mut self, holder: &'r H, ctx: &mut V, slot: u32) -> Option<bool>
  where
    'h: 'r,
  {
    let (Coercion::Coerced, location) = self.coerce_introspect_arguments(holder, ctx, slot) else {
      return None;
    };
    let read = match self
      .scratch_args
      .first()
      .map(|argument| argument.stored_source(TOKEN))
    {
      None | Some(ArgumentSource::SchemaDefault(_)) => Some(false),
      Some(ArgumentSource::Literal(literal)) => match &*holder.load(*literal, TOKEN) {
        InputValue::Boolean(literal) => Some(literal.value()),
        _ => None,
      },
      Some(ArgumentSource::Variable(v)) => ctx.as_bool(v.value_ref()),
    };
    // The values are this walk's to drop: it is their only reader, and it has read them.
    self.retire_arguments();
    if read.is_none() {
      self.refuse_argument(holder, slot, location);
    }
    read
  }

  /// Draft §4.4's `__type(name:)`: the type its argument names, read through draft §6.4.1 — or
  /// `None` when the field has been failed instead.
  ///
  /// A literal is decoded with the lexer's own `StringValue` decoder and never by a UTF-8
  /// conversion with a fallback: a spelling that does not decode is an argument that is not a
  /// string, and `__type` raises rather than looking up a name nobody wrote. A variable is read
  /// through [`Values::as_str`]. A name no type has answers `null`, with no error — draft §4.4's
  /// own answer for it.
  fn named_type<'r>(&mut self, holder: &'r H, ctx: &mut V, slot: u32) -> Option<Answer>
  where
    'h: 'r,
  {
    let (Coercion::Coerced, location) = self.coerce_introspect_arguments(holder, ctx, slot) else {
      return None;
    };
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    let read = match self
      .scratch_args
      .first()
      .map(|argument| argument.stored_source(TOKEN))
    {
      Some(ArgumentSource::Literal(literal)) => match &*holder.load(*literal, TOKEN) {
        InputValue::String(literal) => {
          literal_type(schema, literal.source().as_ref(), &mut self.visits)
        }
        _ => Read::Invalid,
      },
      Some(ArgumentSource::Variable(v)) => match ctx.as_str(v.value_ref()) {
        Some(name) if self.visits.take_bytes(name.len()) => {
          Read::Named(schema.type_by_name(name.as_bytes()).map(|(id, _)| id))
        }
        Some(_) => Read::Refused,
        None => Read::Invalid,
      },
      // `name` is `String!` with no default, so draft §6.4.1 has already raised for an absent or
      // `null` argument; anything left is a literal that is not a string.
      _ => Read::Invalid,
    };
    self.retire_arguments();
    match read {
      Read::Named(Some(id)) => Some(Answer::Object(Entity::Type(TypeRef::named(id)))),
      Read::Named(None) => Some(Answer::Null),
      Read::Invalid => {
        self.refuse_argument(holder, slot, location);
        None
      }
      Read::Refused => {
        self.refuse_read(slot);
        None
      }
    }
  }

  /// Raises draft §6.4.1 step 5.j's field error for the one argument of the meta field at `slot`,
  /// located at `location` — the matched value span captured during coercion.
  fn refuse_argument<'r>(&mut self, holder: &'r H, slot: u32, location: Option<SimpleSpan>)
  where
    'h: 'r,
  {
    let Some(argument) = self.declared_argument(holder, slot) else {
      // Unreachable against a meta-schema that declares the argument, which every schema this
      // crate builds does. Without one there was no value to refuse, so the position is answered
      // as a field with no argument would be — `null`, or step 1's error where null is not allowed
      // — rather than left a placeholder.
      if self.slots[slot as usize].ty.is_non_null() {
        let (parent, field) = self.owner(slot);
        return self.fail(slot, Raw::NullInNonNull(FieldCoordinate { parent, field }));
      }
      self.slots[slot as usize].state = State::Null;
      return;
    };
    let arg_name = argument.name();
    let raw = Raw::ArgumentCoercion(ArgumentRef {
      field: self.meta[slot as usize].field_row,
      argument: arg_name,
      ty: argument.ty(),
    });
    match location {
      Some(location) => self.fail_at(slot, raw, location),
      None => self.fail(slot, raw),
    }
  }

  /// Raises the visit ceiling's refusal at `slot`, for a read this walk was about to make.
  fn refuse_read(&mut self, slot: u32) {
    let (parent, field) = self.owner(slot);
    let limit = self.visits.limit();
    self.fail(
      slot,
      Raw::IntrospectionBudget(FieldBudget {
        parent,
        field,
        limit,
      }),
    );
  }

  /// The single argument the meta field at `slot` declares: `includeDeprecated`, or `__type`'s
  /// `name`.
  fn declared_argument<'r>(&self, holder: &'r H, slot: u32) -> Option<&'r InputValueDef>
  where
    'h: 'r,
  {
    let schema = H::get(holder.schema(TOKEN), TOKEN);
    let definition = schema.field_at(self.meta[slot as usize].field_row)?;
    schema.inputs(definition.args()).first()
  }

  /// Puts a meta object at the back of the queue.
  fn defer(&mut self, pending: &mut Pending, slot: u32) {
    self.slots[slot as usize].next_ready = NONE;
    if pending.tail == NONE {
      pending.head = slot;
    } else {
      self.slots[pending.tail as usize].next_ready = slot;
    }
    pending.tail = slot;
  }

  /// Takes the oldest meta object off the queue, unlinking it.
  fn next_pending(&mut self, pending: &mut Pending) -> Option<u32> {
    let head = pending.head;
    if head == NONE {
      return None;
    }
    pending.head = self.slots[head as usize].next_ready;
    if pending.head == NONE {
      pending.tail = NONE;
    }
    self.slots[head as usize].next_ready = NONE;
    Some(head)
  }
}

/// A `String` meta field: the text a handle names, or `null` for none.
#[inline]
fn text(text: Text) -> Answer {
  if text.is_some() {
    Answer::Leaf(MetaLeaf::Text(text))
  } else {
    Answer::Null
  }
}

/// `queryType`, `mutationType` or `subscriptionType`.
#[inline]
fn root(schema: &Schema, operation: RootOperation) -> Answer {
  match schema.root(operation) {
    Some(id) => Answer::Object(Entity::Type(TypeRef::named(id))),
    None => Answer::Null,
  }
}

/// The type a `__type(name:)` literal names, read off its spelling by the lexer's `StringValue`
/// decoder and charged one pass over the spelling per walk.
///
/// The value is looked up in place when it is one piece — any inline string without an escape and
/// any one-line block string — and assembled only when an escape or a line break splits it. That
/// assembly is the one allocation this walk makes. It is reserved once, at the length the first
/// walk added up, so the copy never grows it; it is freed before this returns; and it happens only
/// where an escape forces it, which is the rule the introspection door keeps for the text it
/// decodes.
fn literal_type(schema: &Schema, spelling: &[u8], visits: &mut Visits) -> Read {
  // The piece walk, and the probe of its first piece, which is no longer than the spelling.
  if !visits.take(byte_units(spelling.len())) {
    return Read::Refused;
  }
  let mut pieces = 0usize;
  let mut len = 0usize;
  let mut found = None;
  let walked = string_value_pieces(spelling, |piece| {
    pieces += 1;
    len += piece.len();
    if pieces == 1 {
      found = schema.type_by_name(piece.as_bytes()).map(|(id, _)| id);
    }
    Ok(())
  });
  if walked.is_err() {
    return Read::Invalid;
  }
  // No piece is the empty string, which names no type, and one piece is the whole value.
  if pieces <= 1 {
    return Read::Named(found);
  }
  // The copy, and the probe of what it assembled.
  if !visits.take(byte_units(spelling.len()).saturating_mul(2)) {
    return Read::Refused;
  }
  let mut value = String::with_capacity(len);
  let copied = string_value_pieces(spelling, |piece| {
    value.push_str(piece);
    Ok(())
  });
  match copied {
    Ok(()) => Read::Named(schema.type_by_name(value.as_bytes()).map(|(id, _)| id)),
    // Unreachable: the walk above read the same spelling and accepted it.
    Err(_) => Read::Invalid,
  }
}
