//! The session's op-id space: the slab its ops live in, the ids it mints for them, and the client
//! keys it reserves.
//!
//! # No id is minted twice
//!
//! An [`OpId`] is the index of a slot and the generation that slot was at when the id was minted.
//! - Every release spends the slot's generation, so the next op in the slot carries the next one.
//! - A slot at `u32::MAX` has no generation left, so its release retires it, and a retired slot is
//!   never handed out again. Wrapping would mint generation 0 a second time, and an answer still
//!   held for the op that first carried it would land in whichever op carries it now.
//! - A new slot takes the next index. A table that has taken every `u32` index refuses a
//!   reservation rather than wrap the index.
//!
//! So an id goes stale when its op ends, and stays stale for the table's whole life. The session
//! keeps one table for its connection's whole life, so an answer queued for an op of the HTTP
//! phase never lands in a WebSocket op that took its slot, whatever principal each ran under.
//!
//! # The rules this module keeps
//!
//! - Every method that takes an id finds its slot through `slot` or `slot_mut`, which compare the
//!   slot's generation with the id's, and then requires an op in the slot. Both checks are plain
//!   comparisons, in every build.
//! - A retired slot keeps `u32::MAX`, the generation it retired at, so its last id still matches
//!   that generation. Its state is what refuses the id.
//! - A release leaves the slot retired unless its generation has a successor. The closed state is
//!   the default, and freeing the slot is the step that needs a reason.
//! - `OpId` and `ResolveToken` have private fields and no constructor, `Default` or conversion, so
//!   nothing outside this module can make one up. `reserve` mints the one and `token` the other.
//!   `next_from` builds an `OpId` too, but only the one an open op already carries, from the slot's
//!   unchanged generation.
//! - The table has no `Clone`: a copy would mint the ids the original mints.
//!
//! # Keys
//!
//! An op may carry its client's id as a key, which is reserved before anything of the request is
//! parsed. While the op is reserved or open, a second reservation of the same key is refused, and
//! the op's release frees the key. A reserved op counts toward `max_ops` as an open one does. The
//! keys are a `BTreeMap`, so nothing the session does depends on a hasher.

use core::{fmt, mem};
use std::{boxed::Box, collections::BTreeMap, vec::Vec};

use crate::ReqId;

#[cfg(all(test, feature = "std"))]
mod tests;

/// An op's identity in its session: the index of the slot the op holds, and the generation that
/// slot was at when the op was reserved.
///
/// The session mints one when it reserves an op, and nothing else can: the fields are private, and
/// there is no constructor, no `Default` and no conversion. The id is stale from the moment its op
/// ends, for the session's whole life. Every release moves its slot to the next generation, and a
/// slot with no generation left is retired rather than wrapped, so the session never mints the same
/// id twice, and a stale id names no op at all.
///
/// The order is by index, then generation. It is there to key a map, and says nothing about which
/// op began first.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct OpId {
  index: u32,
  generation: u32,
}

impl OpId {
  /// Returns the index of the slot the op holds.
  #[inline]
  pub const fn index(&self) -> u32 {
    self.index
  }

  /// Returns the generation the op's slot was at when the op was reserved, which tells this op
  /// apart from every other op that held the same slot.
  #[inline]
  pub const fn generation(&self) -> u32 {
    self.generation
  }
}

/// Where a resolver's late answer goes: the op whose executor lent the field, and that executor's
/// id for the request.
///
/// The session mints one when it lends a field of an open op, and nothing else can. An answer
/// through a token lands nowhere once the op has ended, because the op's generation is checked
/// first, and nowhere once the executor has begun another execution, which the executor checks
/// itself through the [`ReqId`]'s epoch.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct ResolveToken {
  op: OpId,
  req: ReqId,
}

impl ResolveToken {
  /// Returns the op whose executor lent the field.
  #[inline]
  pub const fn op(&self) -> OpId {
    self.op
  }

  /// Returns the executor's id for the field request.
  #[inline]
  pub const fn req(&self) -> ReqId {
    self.req
  }
}

/// Why the session refused to reserve an op.
///
/// A reservation is taken before anything of the request is parsed, so neither refusal has read
/// any of it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum ReserveRefusal {
  /// An op of the session, reserved or open, already holds the key.
  Duplicate,
  /// The session holds as many ops, reserved and open together, as its `max_ops` allows, or it has
  /// taken every slot index there is.
  Full,
}

impl fmt::Display for ReserveRefusal {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Duplicate => "an operation of this session already holds the key",
      Self::Full => "the session holds as many operations as it allows",
    })
  }
}

impl core::error::Error for ReserveRefusal {}

/// The session's op slab: a slot for each op, the ids it mints, and the keys it reserves.
///
/// Generic over what an op holds, which is the session's to decide. An op is reserved from
/// [`reserve`](Self::reserve) until [`fill`](Self::fill) gives it its value, open from then on,
/// and ends at [`release`](Self::release). Reserved and open ops are both live.
///
/// No `Clone`: a copy would mint the ids the original mints.
pub(crate) struct Slots<T> {
  /// A slot's index never changes, and no slot is ever removed: a retired one stays, so that its
  /// index is never minted again.
  slab: Vec<Slot<T>>,
  /// The first free slot. Each free slot names the next, and the last names none.
  free: Option<u32>,
  /// Each live op's key, if it has one.
  keys: BTreeMap<Box<[u8]>, OpId>,
  /// How many slots hold a live op.
  live: u32,
  /// How many live ops [`reserve`](Self::reserve) admits.
  max_ops: u32,
}

struct Slot<T> {
  /// The generation of the op in the slot, or for a free slot, the generation its next op takes.
  generation: u32,
  state: State<T>,
}

enum State<T> {
  /// No op, and the index of the next free slot.
  Free(Option<u32>),
  /// A live op.
  Live(Live<T>),
  /// No op, and never one again: the slot's last generation is spent.
  Retired,
}

/// A live op: its key, if it has one, and its value once it is open.
struct Live<T> {
  key: Option<Box<[u8]>>,
  /// `None` while the op is reserved.
  value: Option<T>,
}

impl<T> State<T> {
  /// A reserved op: its key, copied, and no value yet.
  fn reserved(key: Option<&[u8]>) -> Self {
    Self::Live(Live {
      key: key.map(Box::from),
      value: None,
    })
  }
}

impl<T> Slots<T> {
  /// An empty table that admits `max_ops` live ops.
  pub(crate) fn new(max_ops: u32) -> Self {
    Self {
      slab: Vec::new(),
      free: None,
      keys: BTreeMap::new(),
      live: 0,
      max_ops,
    }
  }

  /// Sets how many live ops [`reserve`](Self::reserve) admits. The ops already live stay, even
  /// past a lower limit; a reservation is refused until fewer are live than it allows.
  pub(crate) fn set_max(&mut self, max_ops: u32) {
    self.max_ops = max_ops;
  }

  /// Takes a slot for a new op, before anything of its request is parsed, and returns the op's id.
  ///
  /// `key` is the client's id for the op, if it has one. A refusal takes nothing: no slot, no key
  /// and no count.
  ///
  /// # Errors
  ///
  /// [`Duplicate`](ReserveRefusal::Duplicate) when a live op holds `key`, which is checked first,
  /// and [`Full`](ReserveRefusal::Full) when `max_ops` ops are live or every slot index is taken.
  pub(crate) fn reserve(&mut self, key: Option<&[u8]>) -> Result<OpId, ReserveRefusal> {
    if key.is_some_and(|key| self.keys.contains_key(key)) {
      return Err(ReserveRefusal::Duplicate);
    }
    if self.live >= self.max_ops {
      return Err(ReserveRefusal::Full);
    }
    let id = match self.free {
      Some(index) => {
        let slot = &mut self.slab[index as usize];
        let State::Free(next) = slot.state else {
          unreachable!("the free chain holds only free slots");
        };
        self.free = next;
        slot.state = State::reserved(key);
        OpId {
          index,
          generation: slot.generation,
        }
      }
      None => {
        // A new slot at the next index. With every `u32` index taken there is none, and the
        // index is never wrapped.
        let index = u32::try_from(self.slab.len()).map_err(|_| ReserveRefusal::Full)?;
        self.slab.push(Slot {
          generation: 0,
          state: State::reserved(key),
        });
        OpId {
          index,
          generation: 0,
        }
      }
    };
    if let Some(key) = key {
      self.keys.insert(Box::from(key), id);
    }
    self.live += 1;
    Ok(id)
  }

  /// Opens the reserved op `id` names, with `value`.
  ///
  /// # Errors
  ///
  /// Hands `value` back when `id` is stale, or when its op is open already.
  pub(crate) fn fill(&mut self, id: OpId, value: T) -> Result<(), T> {
    match self.held_mut(id) {
      Some(live) if live.value.is_none() => {
        live.value = Some(value);
        Ok(())
      }
      _ => Err(value),
    }
  }

  /// Returns the value of the open op `id` names; `None` when `id` is stale or its op is reserved.
  pub(crate) fn get(&self, id: OpId) -> Option<&T> {
    self.held(id)?.value.as_ref()
  }

  /// Returns the value of the open op `id` names, mutably; `None` when `id` is stale or its op is
  /// reserved.
  pub(crate) fn get_mut(&mut self, id: OpId) -> Option<&mut T> {
    self.held_mut(id)?.value.as_mut()
  }

  /// Returns the live op that holds `key`.
  pub(crate) fn by_key(&self, key: &[u8]) -> Option<OpId> {
    self.keys.get(key).copied()
  }

  /// Ends the op `id` names, reserved or open, and frees its key.
  ///
  /// Returns `None` when `id` is stale, and otherwise the op's value: `None` for an op that was
  /// still reserved. The slot moves to its next generation and becomes free, or retires when its
  /// generation is `u32::MAX`, so `id` is stale from here on.
  pub(crate) fn release(&mut self, id: OpId) -> Option<Option<T>> {
    let free = self.free;
    let slot = self.slot_mut(id)?;
    let live = match mem::replace(&mut slot.state, State::Retired) {
      State::Live(live) => live,
      vacant => {
        slot.state = vacant;
        return None;
      }
    };
    // Retired unless the generation has a successor: wrapping it to 0 would mint again an id the
    // session has already handed out.
    let freed = match slot.generation.checked_add(1) {
      Some(next) => {
        slot.generation = next;
        slot.state = State::Free(free);
        true
      }
      None => false,
    };
    if freed {
      self.free = Some(id.index);
    }
    if let Some(key) = &live.key {
      self.keys.remove(key);
    }
    self.live -= 1;
    Some(live.value)
  }

  /// Returns how many ops are live: reserved and open together.
  pub(crate) fn live(&self) -> u32 {
    self.live
  }

  /// Returns the first open op at index `cursor` or after it, in index order, going round to
  /// index 0 past the last slot; `None` when no op is open.
  ///
  /// A reserved op has nothing to lend yet, so the walk passes over it.
  pub(crate) fn next_from(&self, cursor: u32) -> Option<OpId> {
    let start = usize::try_from(cursor).map_or(self.slab.len(), |at| at.min(self.slab.len()));
    let open = |(index, slot): (usize, &Slot<T>)| match &slot.state {
      State::Live(Live { value: Some(_), .. }) => Some(OpId {
        index: u32::try_from(index).ok()?,
        generation: slot.generation,
      }),
      State::Live(_) | State::Free(_) | State::Retired => None,
    };
    let slab = self.slab.iter().enumerate();
    slab
      .clone()
      .skip(start)
      .chain(slab.take(start))
      .find_map(open)
  }

  /// Mints the token a field request of the open op `id` names is answered through; `None` when
  /// `id` is stale or its op is reserved.
  pub(crate) fn token(&self, id: OpId, req: ReqId) -> Option<ResolveToken> {
    self.get(id).map(|_| ResolveToken { op: id, req })
  }

  /// Returns the value of the open op `t` was minted for; `None` when that op has ended.
  ///
  /// The op's generation is what this checks. Whether the request is still outstanding is the
  /// op's executor's to check, through [`ResolveToken::req`].
  pub(crate) fn route(&self, t: ResolveToken) -> Option<&T> {
    self.get(t.op)
  }

  /// The slot `id` names, if the slot is at the id's generation.
  fn slot(&self, id: OpId) -> Option<&Slot<T>> {
    let slot = self.slab.get(usize::try_from(id.index).ok()?)?;
    (slot.generation == id.generation).then_some(slot)
  }

  /// The slot `id` names, mutably, if the slot is at the id's generation.
  fn slot_mut(&mut self, id: OpId) -> Option<&mut Slot<T>> {
    let slot = self.slab.get_mut(usize::try_from(id.index).ok()?)?;
    (slot.generation == id.generation).then_some(slot)
  }

  /// The live op `id` names.
  fn held(&self, id: OpId) -> Option<&Live<T>> {
    match &self.slot(id)?.state {
      State::Live(live) => Some(live),
      State::Free(_) | State::Retired => None,
    }
  }

  /// The live op `id` names, mutably.
  fn held_mut(&mut self, id: OpId) -> Option<&mut Live<T>> {
    match &mut self.slot_mut(id)?.state {
      State::Live(live) => Some(live),
      State::Free(_) | State::Retired => None,
    }
  }
}
