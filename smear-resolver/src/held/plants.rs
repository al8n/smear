//! The defects that the premises of [`held`](super) exclude, each behind a `cfg` of its own, and
//! the test that each has to fail.
//!
//! A plant swaps the one piece that its defect is about. `.github/workflows/resolver.yml` builds
//! each with its `cfg`, runs its test under Miri and looks for what is named here. No other build
//! sets one of these.
//!
//! | `cfg`, behind `smear_resolver_plant_` | What is swapped | Its test must fail with |
//! |---|---|---|
//! | `early_pointer` | the pointer is taken before the value has its owner | a dead frame |
//! | `loose_getter` | a getter may answer what it captured | a read of freed memory |
//! | `static_reference` | the pointer is a `&'static T` | an owner freed under a reference |
//! | `local_sent` | a `Held` of a local program is `Send` | a race for the count of its `Rc` |
//! | `local_shared` | a `Held` of a local program is `Sync` | the same |
//! | `cell_sent` | `Send` asks for no `T: Sync` | a race for what is in a `Cell` |
//! | `cell_shared` | `Sync` asks for no `T: Sync` | the same |

#[cfg(all(test, smear_resolver_plant_early_pointer))]
mod early_pointer {
  use crate::Held;

  #[test]
  fn plant() {
    let held: Held<[u64; 4]> = Held::new([7; 4]);
    assert_eq!(*held.get(), [7; 4]);
  }
}

#[cfg(smear_resolver_plant_loose_getter)]
mod loose_getter {
  use crate::{Kind, Lent};

  impl<'h, T: ?Sized + 'static, K: Kind> Lent<'h, T, K> {
    /// A part of it, as `of` says for the lifetime of this one alone.
    pub fn part<U: ?Sized + 'static>(self, of: impl FnOnce(&'h T) -> &'h U) -> Lent<'h, U, K> {
      Lent {
        part: of(self.part),
        owner: self.owner,
      }
    }
  }

  #[cfg(test)]
  #[test]
  fn plant() {
    let held: crate::Held<u32> = crate::Held::new(1);
    let kept = {
      let short = Box::new(2);
      held.lend().part(|_| &*short).keep()
    };
    assert_eq!(*kept.get(), 2);
  }
}

#[cfg(smear_resolver_plant_static_reference)]
mod static_reference {
  /// Stands where `core::ptr::NonNull` does.
  pub(crate) struct NonNull<T: ?Sized + 'static>(&'static T);

  impl<T: ?Sized> From<&T> for NonNull<T> {
    fn from(part: &T) -> Self {
      // SAFETY: there is none. This is the defect.
      Self(unsafe { &*core::ptr::from_ref(part) })
    }
  }

  impl<T: ?Sized> NonNull<T> {
    /// # Safety
    ///
    /// As that of `core::ptr::NonNull::as_ref`.
    pub(crate) unsafe fn as_ref<'a>(&self) -> &'a T {
      self.0
    }
  }

  #[cfg(test)]
  #[test]
  fn plant() {
    let held: crate::Held<u32> = crate::Held::new(1);
    // The last owner goes in this call, which was given the reference beside it.
    drop(held);
  }
}
#[cfg(smear_resolver_plant_static_reference)]
pub(super) use static_reference::NonNull;

#[cfg(smear_resolver_plant_local_sent)]
mod local_sent {
  use crate::{Held, Local};

  // SAFETY: there is none. This is the defect.
  unsafe impl<T: ?Sized + Sync> Send for Held<T, Local> {}

  #[cfg(test)]
  #[test]
  fn plant() {
    let here: Held<u32, Local> = Held::new(1);
    let there = here.clone();
    let other = std::thread::spawn(move || drop(there));
    drop(here);
    other.join().unwrap();
  }
}

#[cfg(smear_resolver_plant_local_shared)]
mod local_shared {
  use crate::{Held, Local};

  // SAFETY: there is none. This is the defect.
  unsafe impl<T: ?Sized + Sync> Sync for Held<T, Local> {}

  #[cfg(test)]
  #[test]
  fn plant() {
    let held: Held<u32, Local> = Held::new(1);
    std::thread::scope(|scope| {
      scope.spawn(|| drop(held.clone()));
      drop(held.clone());
    });
  }
}

#[cfg(smear_resolver_plant_cell_sent)]
mod cell_sent {
  use crate::{Held, Shared};

  // SAFETY: there is none. This is the defect.
  unsafe impl<T: ?Sized> Send for Held<T, Shared> {}

  #[cfg(test)]
  #[test]
  fn plant() {
    let here = super::cell();
    let there = here.clone();
    let other = std::thread::spawn(move || there.get().set(1));
    here.get().set(2);
    other.join().unwrap();
  }
}

#[cfg(smear_resolver_plant_cell_shared)]
mod cell_shared {
  use crate::{Held, Shared};

  // SAFETY: there is none. This is the defect.
  unsafe impl<T: ?Sized> Sync for Held<T, Shared> {}

  #[cfg(test)]
  #[test]
  fn plant() {
    let cell = super::cell();
    std::thread::scope(|scope| {
      scope.spawn(|| cell.get().set(1));
      cell.get().set(2);
    });
  }
}

/// A `Cell` in a shared program. One that lives for ever is a part of anything, so no bound on what
/// is held keeps it out, and `T: Sync` on the two impls has to.
#[cfg(all(
  test,
  any(smear_resolver_plant_cell_sent, smear_resolver_plant_cell_shared)
))]
fn cell() -> crate::Held<core::cell::Cell<u32>> {
  let nothing: crate::Held<()> = crate::Held::new(());
  nothing.part(|()| &*Box::leak(Box::new(core::cell::Cell::new(0))))
}
