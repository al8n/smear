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
//! - A new slot takes the next index, and the slab never holds more than its stated limit (below),
//!   which keeps every index inside the `u32` space. At the limit a reservation is refused rather
//!   than wrap the index.
//!
//! So an id goes stale when its op ends, and stays stale for the table's whole life. The session
//! keeps one table for its connection's whole life, so an answer queued for an op of the HTTP
//! phase never lands in a WebSocket op that took its slot, whatever principal each ran under.
//!
//! # An id names one table
//!
//! Every table mints the same indices and generations: each connection's first op is index 0 at
//! generation 0. So an id also carries the brand of the table that minted it, a value of a
//! process-wide counter of session brands that never repeats (`hold::brand`), and a table refuses
//! an id with another table's brand. That refusal is a panic rather than a stale answer: an id
//! reaches another session only through a driver that handed one connection's answer to another,
//! which is a logic error of the driver, and answering it `None` would hide it. A resolve token
//! carries its op's id, so a token is refused the same way.
//!
//! # The rules this module keeps
//!
//! - Every method that takes an id finds its slot through `slot` or `slot_mut`. They first assert
//!   that the id's brand is the table's, then compare the slot's generation with the id's, and the
//!   method then requires an op in the slot. All three are plain comparisons, in every build.
//! - A retired slot keeps `u32::MAX`, the generation it retired at, so its last id still matches
//!   that generation. Its state is what refuses the id.
//! - A release leaves the slot retired unless its generation has a successor. The closed state is
//!   the default, and freeing the slot is the step that needs a reason.
//! - `OpId` and `ResolveToken` have private fields and no constructor, `Default` or conversion, so
//!   nothing outside this module can make one up. `reserve` mints the one and `token` the other.
//!   `next_from` builds an `OpId` too, but only the one an open op already carries, from the slot's
//!   unchanged generation and the table's brand.
//! - The table has no `Clone`: a copy would mint the ids the original mints, under the same brand.
//!
//! # Keys
//!
//! An op may carry its client's id as a key, which is reserved before anything of the request is
//! parsed. A second reservation of the same key is refused until the op ends or gives its key up,
//! which leaves everything else about the op as it was. A reserved op counts toward `max_ops` as an
//! open one does. The keys are a `BTreeMap`, so nothing the session does depends on a hasher.
//!
//! A held key stands in two places, its op and the key map. Only `reserve`, `release_key` and
//! `release` move one, each in both places. Were a key left in an op that gave it up, that op's
//! release would free it again, from under the op that holds it by then.
//!
//! # Growth
//!
//! The slab states its limit, `Slots::LIMIT`: the smaller of the `u32` index space and the slots
//! one allocation holds, `isize::MAX` bytes. `reserve` refuses at the limit with `Full`, before it
//! writes anything. Below it the slab grows by doubling, as `Vec` does, but toward a capacity
//! capped by the limit, with an infallible reserve, so `Vec`'s own doubling never asks for more
//! than one allocation holds. On a 32-bit target that doubling would otherwise overflow `Vec`'s
//! capacity while the slab was still under its limit. A failed allocation goes to
//! `handle_alloc_error`, as it does for every `Vec` in the crate.

use core::{fmt, mem};
use std::{boxed::Box, collections::BTreeMap, vec::Vec};

use crate::{
  ReqId,
  hold::brand::{Brand, BrandCounter},
};

/// The process's session brands, counted from zero: a counter of their own, apart from the
/// holders'.
static BRANDS: BrandCounter = BrandCounter::new(0);

/// The capacity the slab takes for its first slot, as `Vec` gives an element of up to 1 KiB.
const FIRST_CAPACITY: usize = 4;

#[cfg(all(test, feature = "std"))]
mod tests;

/// An op's identity in its session: the index of the slot the op holds, the generation that slot
/// was at when the op was reserved, and the session's brand.
///
/// The session mints one when it reserves an op, and nothing else can: the fields are private, and
/// there is no constructor, no `Default` and no conversion. The id is stale from the moment its op
/// ends, for the session's whole life. Every release moves its slot to the next generation, and a
/// slot with no generation left is retired rather than wrapped, so the session never mints the same
/// id twice, and a stale id names no op at all.
///
/// The brand names the session. No two sessions of a process share one, so an id handed to a
/// session that did not mint it names none of that session's ops either: the session panics, in
/// every build, because only a driver that mixed up its connections can hand it one.
///
/// The order is by index, then generation, then brand. It is there to key a map, and says nothing
/// about which op began first.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct OpId {
  index: u32,
  generation: u32,
  brand: Brand,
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
/// itself through the [`ReqId`]'s epoch. The op's id carries its session's brand, so a token handed
/// to another session panics there, as the id would.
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
  /// The session holds as many ops, reserved and open together, as its `max_ops` allows, or its
  /// slab is at its limit: the smaller of the `u32` index space and the slots one allocation holds.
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
/// Every method that takes an id or a token panics when another table minted it, in every build.
///
/// No `Clone`: a copy would mint the ids the original mints, under the same brand.
pub(crate) struct Slots<T> {
  /// A slot's index never changes, and no slot is ever removed: a retired one stays, so that its
  /// index is never minted again.
  slab: Vec<Slot<T>>,
  /// The first free slot. Each free slot names the next, and the last names none.
  free: Option<u32>,
  /// Each key a live op holds, and that op's id.
  keys: BTreeMap<Box<[u8]>, OpId>,
  /// How many slots hold a live op.
  live: u32,
  /// How many live ops [`reserve`](Self::reserve) admits.
  max_ops: u32,
  /// This table's brand, which every id it mints carries.
  brand: Brand,
  /// A test's own limit on the slab, below [`LIMIT`](Self::LIMIT), so that a case can reach it.
  /// A build that is not a test has no such field, and its limit is `LIMIT`.
  #[cfg(all(test, feature = "std"))]
  limit: usize,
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

/// A live op: its key, if it holds one, and its value once it is open.
struct Live<T> {
  /// `None` for an op reserved without a key, and for one that gave its key up.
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
  /// The most slots the slab holds: the smaller of the `u32` index space and what one allocation
  /// holds.
  ///
  /// A `Vec` holds at most `isize::MAX` bytes. Past this limit a new slot's index would not fit a
  /// `u32`, or the slab would not fit one allocation, so [`reserve`](Self::reserve) refuses there.
  /// On a 64-bit target the index space is the limit for any slot under 2 GiB; on a 32-bit target
  /// one allocation is.
  const LIMIT: usize = {
    // `u32::MAX` + 1 slots, or as many as `usize` counts where that is fewer.
    let by_index = match 1_usize.checked_shl(u32::BITS) {
      Some(slots) => slots,
      None => usize::MAX,
    };
    let by_allocation = isize::MAX as usize / mem::size_of::<Slot<T>>();
    if by_index < by_allocation {
      by_index
    } else {
      by_allocation
    }
  };

  /// An empty table that admits `max_ops` live ops, under a brand no other table of the process
  /// has.
  ///
  /// # Panics
  ///
  /// When the process has already built 2⁶⁴ − 1 tables. A table's brand is never reused, so the
  /// count runs out rather than wraps, though no process builds that many.
  pub(crate) fn new(max_ops: u32) -> Self {
    Self::branded(max_ops, &BRANDS)
  }

  /// An empty table, branded from `brands`.
  fn branded(max_ops: u32, brands: &BrandCounter) -> Self {
    let Some(brand) = Brand::take(brands) else {
      panic!("session: every session brand of this process has been handed out");
    };
    Self {
      slab: Vec::new(),
      free: None,
      keys: BTreeMap::new(),
      live: 0,
      max_ops,
      brand,
      #[cfg(all(test, feature = "std"))]
      limit: Self::LIMIT,
    }
  }

  /// Sets how many live ops [`reserve`](Self::reserve) admits. The ops already live stay, even
  /// past a lower maximum; a reservation is refused until fewer are live than it allows.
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
  /// and [`Full`](ReserveRefusal::Full) when `max_ops` ops are live, or when no slot is free and
  /// the slab is at its [`LIMIT`](Self::LIMIT).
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
          brand: self.brand,
        }
      }
      None => {
        // A new slot at the next index, under the slab's limit, which is checked before anything
        // is written. Under it the index fits a `u32`; it is converted all the same, never cast.
        let len = self.slab.len();
        let limit = self.limit();
        if len >= limit {
          return Err(ReserveRefusal::Full);
        }
        let index = u32::try_from(len).map_err(|_| ReserveRefusal::Full)?;
        self.grow(limit);
        self.slab.push(Slot {
          generation: 0,
          state: State::reserved(key),
        });
        OpId {
          index,
          generation: 0,
          brand: self.brand,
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

  /// Frees the key the live op `id` names holds, and leaves the op live. Returns whether it held
  /// one.
  ///
  /// The key can be reserved again from here on, and [`by_key`](Self::by_key) no longer finds this
  /// op. The op's own [`release`](Self::release) then has no key left to free, so it takes nothing
  /// from an op that reserved the key since. `false` changes nothing: `id` is stale, or its op
  /// holds no key.
  pub(crate) fn release_key(&mut self, id: OpId) -> bool {
    let Some(key) = self.held_mut(id).and_then(|live| live.key.take()) else {
      return false;
    };
    self.keys.remove(&key);
    true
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
    let brand = self.brand;
    let open = |(index, slot): (usize, &Slot<T>)| match &slot.state {
      State::Live(Live { value: Some(_), .. }) => Some(OpId {
        index: u32::try_from(index).ok()?,
        generation: slot.generation,
        brand,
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
  /// The op's brand and generation are what this checks. Whether the request is still outstanding
  /// is the op's executor's to check, through [`ResolveToken::req`].
  pub(crate) fn route(&self, t: ResolveToken) -> Option<&T> {
    self.get(t.op)
  }

  /// The slot `id` names, if the slot is at the id's generation.
  ///
  /// # Panics
  ///
  /// When another table minted `id`.
  fn slot(&self, id: OpId) -> Option<&Slot<T>> {
    self.check_brand(id);
    let slot = self.slab.get(usize::try_from(id.index).ok()?)?;
    (slot.generation == id.generation).then_some(slot)
  }

  /// The slot `id` names, mutably, if the slot is at the id's generation.
  ///
  /// # Panics
  ///
  /// When another table minted `id`.
  fn slot_mut(&mut self, id: OpId) -> Option<&mut Slot<T>> {
    self.check_brand(id);
    let slot = self.slab.get_mut(usize::try_from(id.index).ok()?)?;
    (slot.generation == id.generation).then_some(slot)
  }

  /// Refuses, in every build, an id another table minted.
  ///
  /// Every table mints the same indices and generations, so the brand is what tells this table's
  /// ids from another's. A foreign id is not a stale one: it reaches this table only through a
  /// driver that handed one session's id or token to another, and answering it `None` would hide
  /// that, so it panics.
  fn check_brand(&self, id: OpId) {
    assert!(
      id.brand == self.brand,
      "session: an op id minted by one session was used on another"
    );
  }

  /// The most slots the slab may hold: [`LIMIT`](Self::LIMIT).
  #[cfg(not(all(test, feature = "std")))]
  fn limit(&self) -> usize {
    Self::LIMIT
  }

  /// The most slots the slab may hold: `LIMIT`, or a test's lower limit.
  #[cfg(all(test, feature = "std"))]
  fn limit(&self) -> usize {
    self.limit
  }

  /// Makes room in the slab for one more slot, which the caller has checked is under `limit`.
  ///
  /// `Vec` grows by doubling, and a doubled capacity can pass what one allocation holds while the
  /// slab is still under its limit: on a 32-bit target `push` would then panic with a capacity
  /// overflow. So the slab grows itself, by doubling as `Vec` does, toward a capacity capped by
  /// `limit`, and reserves exactly that, so that `push` never grows it. The reserve is infallible,
  /// as `Vec`'s own is: a failed allocation goes to `handle_alloc_error`.
  fn grow(&mut self, limit: usize) {
    let len = self.slab.len();
    if len < self.slab.capacity() {
      return;
    }
    let target = len.saturating_mul(2).max(FIRST_CAPACITY).min(limit);
    self.slab.reserve_exact(target - len);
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
