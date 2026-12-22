//! The op-id space's identities: what goes stale and stays stale, when a slot retires, what a
//! reservation holds, and which table an id belongs to.
//!
//! `check` holds the table's invariants against its slab after the steps that could break them:
//! the live count, the free chain and the key map.

use core::sync::atomic::Ordering::Relaxed;
use std::{
  boxed::Box,
  collections::{BTreeMap, BTreeSet},
  vec::Vec,
};

use super::{Brand, BrandCounter, OpId, ReserveRefusal, ResolveToken, Slot, Slots, State};
use crate::ReqId;

/// What an op holds here. Nothing reads one but the assertions.
type Value = u32;

/// A request id to mint tokens with. The table never reads it; the executor does.
const REQ: ReqId = ReqId {
  epoch: 0,
  index: 0,
  generation: 0,
};

/// A table whose first slots exist already, free, at the generations given, in index order, so
/// that a case reaches a slot's last generation without `u32::MAX` releases.
fn seeded(max_ops: u32, generations: &[u32]) -> Slots<Value> {
  let count = u32::try_from(generations.len()).expect("a handful of slots");
  let mut slots = Slots::new(max_ops);
  slots.slab = generations
    .iter()
    .zip(1..)
    .map(|(&generation, next)| Slot {
      generation,
      state: State::Free((next < count).then_some(next)),
    })
    .collect();
  slots.free = (count > 0).then_some(0);
  check(&slots);
  slots
}

/// Holds the table's invariants against its slab: the live count is the slots holding an op, the
/// free chain visits every free slot once and nothing else, a retired slot spent its last
/// generation, and the key map holds exactly the live ops' keys.
fn check(slots: &Slots<Value>) {
  let mut live = 0;
  let mut free = 0;
  let mut keys = BTreeMap::new();
  for (index, slot) in (0..).zip(&slots.slab) {
    match &slot.state {
      State::Free(_) => free += 1,
      State::Live(held) => {
        live += 1;
        if let Some(key) = &held.key {
          let id = OpId {
            index,
            generation: slot.generation,
            brand: slots.brand,
          };
          assert_eq!(
            keys.insert(key.clone(), id),
            None,
            "two live ops hold {key:?}"
          );
        }
      }
      State::Retired => assert_eq!(
        slot.generation,
        u32::MAX,
        "slot {index} retired before its last generation"
      ),
    }
  }
  assert_eq!(
    slots.live, live,
    "the live count is the slots holding an op"
  );
  assert_eq!(
    slots.keys, keys,
    "the key map holds exactly the live ops' keys"
  );
  let mut chained = BTreeSet::new();
  let mut at = slots.free;
  while let Some(index) = at {
    assert!(
      chained.insert(index),
      "the free chain visits slot {index} twice"
    );
    let State::Free(next) = slots.slab[index as usize].state else {
      panic!("the free chain holds slot {index}, which is not free");
    };
    at = next;
  }
  assert_eq!(chained.len(), free, "the free chain holds every free slot");
}

/// Asserts that `id` lands nowhere: it reads, writes, opens, lends and releases nothing, gives no
/// key up, and a token kept for it routes nowhere.
fn assert_stale(slots: &mut Slots<Value>, id: OpId) {
  let kept = ResolveToken { op: id, req: REQ };
  assert_eq!(slots.get(id), None, "{id:?} reads nothing");
  assert_eq!(slots.get_mut(id), None, "{id:?} writes nothing");
  assert_eq!(slots.fill(id, 0), Err(0), "{id:?} opens nothing");
  assert_eq!(slots.token(id, REQ), None, "{id:?} lends nothing");
  assert_eq!(
    slots.route(kept),
    None,
    "a token kept for {id:?} routes nowhere"
  );
  assert!(!slots.release_key(id), "{id:?} has no key to give up");
  assert_eq!(slots.release(id), None, "{id:?} releases nothing");
}

/// An op that ends leaves its id stale, and the next op in its slot is out of that id's reach.
#[test]
fn a_stale_generation_lands_nowhere() {
  let mut slots = Slots::new(4);
  let old = slots.reserve(Some(b"1")).expect("room for one");
  assert_eq!(slots.fill(old, 10), Ok(()));
  let token = slots.token(old, REQ).expect("the op is open");
  assert_eq!(
    slots.release(old),
    Some(Some(10)),
    "the release hands the value back"
  );

  let new = slots
    .reserve(Some(b"1"))
    .expect("the slot and the key are free again");
  assert_eq!(new.index(), old.index(), "the new op takes the same slot");
  assert_ne!(
    new.generation(),
    old.generation(),
    "under another generation"
  );
  assert_eq!(slots.fill(new, 20), Ok(()));

  assert_eq!(
    slots.route(token),
    None,
    "the old op's token routes nowhere"
  );
  assert_stale(&mut slots, old);
  assert_eq!(
    slots.get(new),
    Some(&20),
    "and the op in the slot now is untouched"
  );
  assert_eq!(slots.by_key(b"1"), Some(new));
  assert_eq!(slots.live(), 1);
  check(&slots);
}

/// A slot at its last generation retires at its release, and is never handed out again.
#[test]
fn a_slot_retires_before_its_generation_wraps() {
  let mut slots = seeded(4, &[u32::MAX - 1]);
  let first = slots.reserve(None).expect("slot 0 is free");
  assert_eq!((first.index(), first.generation()), (0, u32::MAX - 1));
  assert_eq!(slots.release(first), Some(None));
  let last = slots.reserve(None).expect("slot 0 has one generation left");
  assert_eq!((last.index(), last.generation()), (0, u32::MAX));
  assert_eq!(slots.release(last), Some(None));
  check(&slots);

  let next = slots.reserve(None).expect("a new slot");
  assert_eq!(
    (next.index(), next.generation()),
    (1, 0),
    "slot 0 is retired, so the next op takes index 1"
  );
  for id in [first, last] {
    assert_stale(&mut slots, id);
  }
  for generation in [0, 1, u32::MAX] {
    let made_up = OpId {
      index: 0,
      generation,
      brand: slots.brand,
    };
    assert_stale(&mut slots, made_up);
  }

  assert_eq!(slots.fill(next, 1), Ok(()));
  assert_eq!(
    slots.next_from(0),
    Some(next),
    "the walk passes over the retired slot"
  );
  assert_eq!(slots.release(next), Some(Some(1)));
  let again = slots.reserve(None).expect("slot 1 is free");
  assert_eq!(
    (again.index(), again.generation()),
    (1, 1),
    "the free chain never holds the retired slot"
  );
  check(&slots);
}

/// A key a live op holds is refused before anything else is looked at, and the refusal takes
/// nothing.
#[test]
fn a_duplicate_key_is_refused() {
  let mut slots = Slots::new(1);
  let held = slots.reserve(Some(b"a")).expect("room for one");
  assert_eq!(
    slots.reserve(Some(b"a")),
    Err(ReserveRefusal::Duplicate),
    "a duplicate is refused as one even when the table is full"
  );

  slots.set_max(4);
  assert_eq!(slots.fill(held, 1), Ok(()));
  assert_eq!(
    slots.reserve(Some(b"a")),
    Err(ReserveRefusal::Duplicate),
    "an open op holds its key as a reserved one does"
  );
  assert_eq!(slots.live(), 1, "the refusals took no count");
  assert_eq!(slots.slab.len(), 1, "and no slot");
  assert_eq!(
    slots.by_key(b"a"),
    Some(held),
    "and left the key with its op"
  );

  assert!(
    slots.reserve(Some(b"b")).is_ok(),
    "another key is no duplicate"
  );
  assert!(slots.reserve(None).is_ok());
  assert!(slots.reserve(None).is_ok(), "nor is an op with no key");
  check(&slots);
}

/// A reserved op counts toward `max_ops` as an open one does.
#[test]
fn max_ops_counts_reserved_ops() {
  let mut slots = Slots::new(32);
  let ids: Vec<OpId> = (0..32)
    .map(|_| slots.reserve(None).expect("under max_ops"))
    .collect();
  assert_eq!(slots.reserve(None), Err(ReserveRefusal::Full));
  assert_eq!(slots.reserve(Some(b"k")), Err(ReserveRefusal::Full));
  assert_eq!(slots.live(), 32, "32 ops are reserved");
  assert!(
    ids.iter().all(|&id| slots.get(id).is_none()),
    "and none is open"
  );
  assert_eq!(slots.slab.len(), 32, "the refusals took no slot");
  assert_eq!(slots.by_key(b"k"), None, "and no key");

  assert_eq!(slots.release(ids[7]), Some(None));
  let again = slots.reserve(None).expect("a release makes room for one");
  assert_eq!(again.index(), 7, "in the slot it freed");
  assert_eq!(slots.reserve(None), Err(ReserveRefusal::Full));

  slots.set_max(16);
  assert_eq!(slots.live(), 32, "a lower limit ends no op");
  assert_eq!(slots.reserve(None), Err(ReserveRefusal::Full));
  slots.set_max(33);
  assert!(slots.reserve(None).is_ok(), "a higher one makes room");
  check(&slots);
}

/// Releasing an op that never opened frees its key and its count.
#[test]
fn releasing_a_reserved_op_frees_its_key() {
  let mut slots = Slots::new(4);
  let before = slots.live();
  let id = slots.reserve(Some(b"1")).expect("room");
  assert_eq!(slots.by_key(b"1"), Some(id));
  assert_eq!(
    slots.release(id),
    Some(None),
    "a reserved op holds no value"
  );
  assert_eq!(slots.by_key(b"1"), None, "the key is free");
  assert_eq!(slots.live(), before, "and so is the count");

  let again = slots
    .reserve(Some(b"1"))
    .expect("the key can be reserved again");
  assert_ne!(again, id, "by an op with a new id");
  assert_eq!(slots.by_key(b"1"), Some(again));
  check(&slots);
}

/// A key that an op gave up belongs to the op that reserves it next, and stays there when the first
/// op ends.
#[test]
fn a_released_key_belongs_to_its_next_op() {
  let mut slots = Slots::new(4);
  let first = slots.reserve(Some(b"1")).expect("room");
  assert_eq!(slots.fill(first, 1), Ok(()));
  assert!(slots.release_key(first), "the first op held the key");
  assert_eq!(slots.by_key(b"1"), None, "nobody holds the key now");
  check(&slots);

  let second = slots
    .reserve(Some(b"1"))
    .expect("the key can be reserved again");
  assert_eq!(slots.by_key(b"1"), Some(second));
  check(&slots);

  assert_eq!(
    slots.release(first),
    Some(Some(1)),
    "the first op kept its value to its end"
  );
  assert_eq!(
    slots.by_key(b"1"),
    Some(second),
    "and its end took nothing from the second"
  );
  assert_eq!(slots.reserve(Some(b"1")), Err(ReserveRefusal::Duplicate));
  check(&slots);
}

/// An op that gave its key up runs on, and counts toward `max_ops` as before.
#[test]
fn releasing_a_key_ends_nothing() {
  let mut slots = Slots::new(1);
  let id = slots.reserve(Some(b"1")).expect("room for one");
  assert_eq!(slots.fill(id, 1), Ok(()));
  assert!(slots.release_key(id));
  assert_eq!(slots.get(id), Some(&1), "the op keeps its value");
  let token = slots.token(id, REQ).expect("and still lends its fields");
  assert_eq!(slots.route(token), Some(&1));
  assert_eq!(slots.next_from(0), Some(id), "the walk still finds it");
  assert_eq!(slots.live(), 1, "and it still counts");
  assert_eq!(
    slots.reserve(Some(b"1")),
    Err(ReserveRefusal::Full),
    "so what is refused is one op more, and not the key"
  );
  check(&slots);
}

/// An op that is still reserved can give its key up, and opens without it.
#[test]
fn a_reserved_op_can_give_its_key_up() {
  let mut slots = Slots::new(4);
  let id = slots.reserve(Some(b"1")).expect("room");
  assert!(slots.release_key(id));
  check(&slots);
  assert_eq!(slots.fill(id, 1), Ok(()));
  assert_eq!(slots.release(id), Some(Some(1)));
  check(&slots);
}

/// An op gives up the key it holds and no other: with none left, or none from the start, it takes
/// nothing from the op that holds one.
#[test]
fn there_is_one_key_to_give_up() {
  let mut slots = Slots::new(4);
  let first = slots.reserve(Some(b"1")).expect("room");
  assert!(slots.release_key(first));
  check(&slots);
  let second = slots.reserve(Some(b"1")).expect("the key is free");
  check(&slots);
  assert!(!slots.release_key(first), "the first op has none left");
  check(&slots);

  let keyless = slots.reserve(None).expect("room");
  assert!(!slots.release_key(keyless), "this one never had any");
  assert_eq!(slots.by_key(b"1"), Some(second), "the key stays put");
  check(&slots);
}

/// The keys are a `BTreeMap`, so nothing about them depends on a hasher.
#[test]
fn the_key_map_is_ordered() {
  let mut slots = Slots::<Value>::new(8);
  for key in [&b"m"[..], b"a", b"z", b"ab", b""] {
    slots.reserve(Some(key)).expect("room");
  }
  let map: &BTreeMap<Box<[u8]>, OpId> = &slots.keys;
  let order: Vec<&[u8]> = map.keys().map(|key| &**key).collect();
  assert_eq!(order, [&b""[..], b"a", b"ab", b"m", b"z"], "byte order");
}

/// The walk visits the open ops in index order and goes round, passing over reserved ones.
#[test]
fn round_robin_walks_index_order() {
  let mut slots = Slots::new(8);
  assert_eq!(
    slots.next_from(0),
    None,
    "an empty table has nothing to lend"
  );
  let a = slots.reserve(None).expect("room");
  let b = slots.reserve(None).expect("room");
  let c = slots.reserve(None).expect("room");
  let d = slots.reserve(None).expect("room");
  assert_eq!(
    slots.next_from(0),
    None,
    "nor does one whose ops are all reserved"
  );
  for (id, value) in [(a, 1), (c, 3), (d, 4)] {
    assert_eq!(slots.fill(id, value), Ok(()));
  }

  assert_eq!(slots.next_from(0), Some(a));
  assert_eq!(
    slots.next_from(1),
    Some(c),
    "b, still reserved, is passed over"
  );
  assert_eq!(slots.next_from(3), Some(d));
  assert_eq!(
    slots.next_from(4),
    Some(a),
    "past the last slot the walk goes round"
  );
  assert_eq!(slots.next_from(u32::MAX), Some(a));

  let mut cursor = 0;
  let walk: Vec<u32> = (0..6)
    .map(|_| {
      let id = slots.next_from(cursor).expect("three ops are open");
      cursor = id.index() + 1;
      id.index()
    })
    .collect();
  assert_eq!(walk, [0, 2, 3, 0, 2, 3]);

  assert_eq!(slots.release(c), Some(Some(3)));
  assert_eq!(slots.next_from(1), Some(d), "a released op leaves the walk");
  assert_eq!(slots.fill(b, 2), Ok(()));
  assert_eq!(
    slots.next_from(1),
    Some(b),
    "and an opened one joins it at its index"
  );
  check(&slots);
}

/// A token is lent only for an open op, and routes to that op's value.
#[test]
fn a_token_is_lent_only_for_an_open_op() {
  let mut slots = Slots::new(2);
  let id = slots.reserve(None).expect("room");
  assert_eq!(slots.token(id, REQ), None, "a reserved op lends no field");
  assert_eq!(slots.fill(id, 1), Ok(()));
  assert_eq!(slots.fill(id, 2), Err(2), "an op is opened once");

  let token = slots.token(id, REQ).expect("the op is open");
  assert_eq!((token.op(), token.req()), (id, REQ));
  assert_eq!(slots.route(token), Some(&1));
  *slots.get_mut(id).expect("the op is open") = 5;
  assert_eq!(slots.route(token), Some(&5));
  check(&slots);
}

/// A long run of reserves, fills, releases and keys given up mints every id once, keeps every key
/// with the op that holds it, and leaves every id it released stale.
///
/// The table's first two slots start two and one generations short of the last, so both retire
/// during the run. The steps come from a fixed xorshift sequence, and each is checked against a
/// model of the live ops.
#[test]
fn no_id_is_minted_twice() {
  /// A live op as the model has it: its id, its key while it holds one, and its value once it is
  /// open.
  type Expected = (OpId, Option<&'static [u8]>, Option<Value>);
  const MAX_OPS: u32 = 6;
  const KEYS: [&[u8]; 3] = [b"a", b"b", b"c"];
  let mut slots = seeded(MAX_OPS, &[u32::MAX - 2, u32::MAX - 1]);
  let mut minted = BTreeSet::new();
  let mut model: Vec<Expected> = Vec::new();
  let mut released = Vec::new();
  let mut x: u64 = 0x9E37_79B9_7F4A_7C15;
  for step in 0..600 {
    x ^= x << 13;
    x ^= x >> 7;
    x ^= x << 17;
    let pick = usize::try_from(x >> 40).expect("24 bits");
    match x % 4 {
      0 => {
        let key = KEYS.get(pick % (KEYS.len() + 1)).copied();
        let held = key.is_some_and(|key| model.iter().any(|&(_, k, _)| k == Some(key)));
        let full = model.len() >= MAX_OPS as usize;
        match slots.reserve(key) {
          Ok(id) => {
            assert!(
              !held && !full,
              "step {step}: {id:?} reserved past a refusal"
            );
            assert!(minted.insert(id), "step {step}: {id:?} was minted before");
            model.push((id, key, None));
          }
          Err(ReserveRefusal::Duplicate) => assert!(held, "step {step}: a free key refused"),
          Err(ReserveRefusal::Full) => assert!(!held && full, "step {step}: refused as full"),
        }
      }
      1 if !model.is_empty() => {
        let at = pick % model.len();
        let (id, _, value) = &mut model[at];
        let filled = slots.fill(*id, step);
        if value.is_none() {
          assert_eq!(filled, Ok(()), "step {step}");
          *value = Some(step);
        } else {
          assert_eq!(filled, Err(step), "step {step}");
        }
      }
      2 if !model.is_empty() => {
        let (id, _, value) = model.swap_remove(pick % model.len());
        assert_eq!(slots.release(id), Some(value), "step {step}");
        released.push(id);
      }
      3 if !model.is_empty() => {
        let at = pick % model.len();
        let (id, key, _) = &mut model[at];
        let held = key.take().is_some();
        assert_eq!(slots.release_key(*id), held, "step {step}: {id:?}");
      }
      _ => {}
    }
    check(&slots);
    assert_eq!(slots.live() as usize, model.len(), "step {step}");
    for &(id, _, value) in &model {
      assert_eq!(slots.get(id).copied(), value, "step {step}: {id:?}");
    }
    for key in KEYS {
      let holder = model.iter().find(|(_, held, _)| *held == Some(key));
      assert_eq!(
        slots.by_key(key),
        holder.map(|&(id, _, _)| id),
        "step {step}: {key:?}"
      );
    }
  }

  assert!(
    matches!(slots.slab[0].state, State::Retired) && matches!(slots.slab[1].state, State::Retired),
    "both seeded slots retired during the run"
  );
  for id in released {
    assert_stale(&mut slots, id);
  }
}

/// An op large enough that one allocation, not the `u32` index space, bounds the slab: over 2 GiB
/// on a 64-bit target, and 4 KiB on a 32-bit one.
#[cfg(target_pointer_width = "64")]
type Large = [u8; 1 << 32];
#[cfg(not(target_pointer_width = "64"))]
type Large = [u8; 4096];

/// The slab's limit is the smaller of the `u32` index space and what one allocation holds: the slab
/// at its limit fits one allocation, and every index under it fits a `u32`.
#[test]
fn the_slab_states_its_limit() {
  fn limit_and_size<T>() -> (usize, usize) {
    (Slots::<T>::LIMIT, core::mem::size_of::<Slot<T>>())
  }
  let fits = |slots: usize, size: usize| {
    slots
      .checked_mul(size)
      .is_some_and(|bytes| bytes <= isize::MAX as usize)
  };

  let (limit, size) = limit_and_size::<Value>();
  assert!(fits(limit, size), "a small op's slab fits one allocation");
  assert!(
    u32::try_from(limit - 1).is_ok(),
    "and every index under the limit fits a `u32`"
  );
  #[cfg(target_pointer_width = "64")]
  assert_eq!(
    limit,
    1 << 32,
    "on a 64-bit target, the whole `u32` index space"
  );

  let (limit, size) = limit_and_size::<Large>();
  assert!(fits(limit, size), "a large op's slab fits one allocation");
  assert!(
    !fits(limit + 1, size),
    "and one more slot would not: the allocation is the limit"
  );
  assert!(u32::try_from(limit).is_ok(), "below the `u32` index space");
}

/// At its limit the slab refuses with `Full`, before writing anything, though `max_ops` is not
/// reached; its growth stops there, short of `Vec`'s doubling; and a freed slot is still reused.
#[test]
fn the_slab_refuses_at_its_limit_and_grows_no_further() {
  let mut slots = Slots::<Value>::new(8);
  slots.limit = 3;
  let ids: Vec<OpId> = (0..3)
    .map(|_| slots.reserve(None).expect("under the limit"))
    .collect();
  assert!(slots.slab.capacity() <= 3, "the growth stops at the limit");

  assert_eq!(slots.reserve(Some(b"k")), Err(ReserveRefusal::Full));
  assert_eq!(
    (slots.slab.len(), slots.live()),
    (3, 3),
    "the refusal took no slot and no count"
  );
  assert_eq!(slots.by_key(b"k"), None, "and no key");

  assert_eq!(slots.release(ids[1]), Some(None));
  let again = slots
    .reserve(Some(b"k"))
    .expect("a freed slot is reused at the limit");
  assert_eq!(again.index(), 1);
  assert!(slots.slab.capacity() <= 3);
  check(&slots);
}

/// Two tables that hold one open op each, at the same index and generation, under two brands.
fn two_sessions() -> (Slots<Value>, OpId, Slots<Value>, OpId) {
  let mut a = Slots::new(1);
  let mut b = Slots::new(1);
  let in_a = a.reserve(None).expect("room");
  let in_b = b.reserve(None).expect("room");
  assert_eq!(
    (in_a.index(), in_a.generation()),
    (in_b.index(), in_b.generation()),
    "both tables mint index 0 at generation 0 first"
  );
  assert_ne!(in_a, in_b, "and only the brands tell the two ids apart");
  assert_eq!(a.fill(in_a, 1), Ok(()));
  assert_eq!(b.fill(in_b, 2), Ok(()));
  (a, in_a, b, in_b)
}

/// An id from one session, handed to another whose op has the same index and generation, panics
/// there instead of reading that op.
#[test]
#[should_panic = "session: an op id minted by one session was used on another"]
fn an_id_from_another_session_panics() {
  let (_a, in_a, b, _) = two_sessions();
  let _ = b.get(in_a);
}

/// The same through the mutable lookup: releasing another session's id panics instead of ending
/// this session's op.
#[test]
#[should_panic = "session: an op id minted by one session was used on another"]
fn releasing_another_sessions_id_panics() {
  let (_a, in_a, mut b, _) = two_sessions();
  let _ = b.release(in_a);
}

/// Freeing the key of another session's id panics too, instead of taking one from this session's
/// op.
#[test]
#[should_panic = "session: an op id minted by one session was used on another"]
fn releasing_another_sessions_key_panics() {
  let (_a, in_a, mut b, _) = two_sessions();
  let _ = b.release_key(in_a);
}

/// A token from one session, handed to another, panics there instead of routing its answer into
/// that session's op.
#[test]
#[should_panic = "session: an op id minted by one session was used on another"]
fn a_token_from_another_session_panics() {
  let (a, in_a, b, _) = two_sessions();
  let token = a.token(in_a, REQ).expect("the op is open");
  let _ = b.route(token);
}

/// No two tables share a brand: neither those the process builds, nor those one counter brands in
/// turn.
#[test]
fn brands_never_repeat_across_tables() {
  let tables: Vec<Slots<Value>> = (0..8).map(|_| Slots::new(1)).collect();
  let brands: BTreeSet<Brand> = tables.iter().map(|table| table.brand).collect();
  assert_eq!(brands.len(), tables.len(), "eight tables, eight brands");

  let counter = BrandCounter::new(7);
  let first = Slots::<Value>::branded(1, &counter);
  let second = Slots::<Value>::branded(1, &counter);
  assert_ne!(first.brand, second.brand);
  assert_eq!(counter.load(Relaxed), 9, "each table took one brand");
}

/// The session brand counter hands out its last value and then refuses, rather than wrap to a
/// brand an earlier table had.
#[test]
#[should_panic = "session: every session brand of this process has been handed out"]
fn the_session_brand_counter_fails_closed_instead_of_wrapping() {
  let counter = BrandCounter::new(u64::MAX - 1);
  let _last = Slots::<Value>::branded(1, &counter);
  assert_eq!(
    counter.load(Relaxed),
    u64::MAX,
    "the last value itself is never handed out"
  );
  let _ = Slots::<Value>::branded(1, &counter);
}

// Neither id has a `Default`, which would mint the first id a session hands out. With both impls
// below applicable to a type, the `_` is ambiguous and this module does not compile.
const _: fn() = || {
  trait AmbiguousIfDefault<A> {
    fn some_item() {}
  }
  impl<T: ?Sized> AmbiguousIfDefault<()> for T {}
  impl<T: Default> AmbiguousIfDefault<u8> for T {}
  let _ = <OpId as AmbiguousIfDefault<_>>::some_item;
  let _ = <ResolveToken as AmbiguousIfDefault<_>>::some_item;
};
