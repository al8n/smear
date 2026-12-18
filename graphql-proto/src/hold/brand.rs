//! Brands: identities a process hands out once and never again.
//!
//! A holder takes one, and every pointer kept through it carries it, so a load through another
//! holder is refused. A session's table takes one, and every op id and resolve token it mints
//! carries it, so an id handed to another session is refused. Holders and sessions count on
//! counters of their own, and each check compares two brands of one kind.
//!
//! A brand is a value of a process-wide 64-bit counter. Never an address, which the allocator can
//! reuse, and never a value twice: the counter refuses to wrap, and at 64 bits on every target no
//! process runs it out.
//!
//! The field is visible in `hold` alone, whose tests build brands by value. Everywhere else a brand
//! comes only from [`Brand::take`].

#![forbid(unsafe_code)]

/// An identity: a value of a brand counter, taken once.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub(crate) struct Brand(pub(super) u64);

/// A brand counter: the target's own 64-bit atomic where it has one, and elsewhere
/// `portable-atomic`'s, which builds one from the pointer-width atomics the target does have.
#[cfg(target_has_atomic = "64")]
pub(crate) type BrandCounter = core::sync::atomic::AtomicU64;
#[cfg(not(target_has_atomic = "64"))]
pub(crate) type BrandCounter = portable_atomic::AtomicU64;

impl Brand {
  /// Takes `counter`'s value and moves it on by one, without wrapping; `None`, with the counter
  /// unchanged, when it holds the last value.
  ///
  /// A wrapped counter would give a later identity an earlier one's brand, and what was kept under
  /// the earlier one would then pass the later one's check. So the last value is never handed out,
  /// and each caller fails closed on `None`, after 2⁶⁴ − 1 brands, which no process takes.
  /// `Relaxed`: the counter orders nothing else, and the compare-and-swap alone makes each value
  /// unique. The loop is written out because `load`, `compare_exchange_weak` and `new` are what the
  /// two counter types share.
  pub(crate) fn take(counter: &BrandCounter) -> Option<Self> {
    let mut value = counter.load(core::sync::atomic::Ordering::Relaxed);
    loop {
      let following = value.checked_add(1)?;
      match counter.compare_exchange_weak(
        value,
        following,
        core::sync::atomic::Ordering::Relaxed,
        core::sync::atomic::Ordering::Relaxed,
      ) {
        Ok(_) => return Some(Self(value)),
        Err(current) => value = current,
      }
    }
  }
}
