//! Memory as a server hands it to a parse: one block that is there already, pieces of it one behind
//! the other, and all of them back at once.

use core::{
  alloc::{AllocError, Allocator, Layout},
  cell::Cell,
  ptr::NonNull,
};

/// More than the tree of the largest text takes. What no parse has touched is not there but in name.
const SIZE: usize = 1 << 28;

/// The strictest alignment that is served.
const ALIGN: usize = 16;

/// A block that gives out pieces from its beginning on.
pub struct Arena {
  block: NonNull<u8>,
  used: Cell<usize>,
}

impl Arena {
  fn new() -> Self {
    let layout = Layout::from_size_align(SIZE, ALIGN).expect("a layout");
    // SAFETY: The layout has a size.
    let block = NonNull::new(unsafe { std::alloc::alloc(layout) }).expect("memory");
    Self {
      block,
      used: Cell::new(0),
    }
  }

  /// Runs `f` with this thread's arena, which is empty before and behind it.
  pub fn lend<T>(f: impl FnOnce(&Self) -> T) -> T {
    thread_local! {
      static ARENA: Arena = Arena::new();
    }
    ARENA.with(|arena| {
      let out = f(arena);
      // `out` cannot borrow what `f` was lent, so every piece is gone.
      arena.used.set(0);
      out
    })
  }
}

// SAFETY: No two pieces overlap: each lies behind the ones before it, and only the last one is ever
// made larger where it is. The block is never given back, and a clone is the same reference.
unsafe impl Allocator for &Arena {
  #[inline]
  fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
    let start = self.used.get().next_multiple_of(layout.align());
    let end = start + layout.size();
    if end > SIZE || layout.align() > ALIGN {
      return Err(AllocError);
    }
    self.used.set(end);
    // SAFETY: `start` lies in the block.
    let piece = unsafe { self.block.add(start) };
    Ok(NonNull::slice_from_raw_parts(piece, layout.size()))
  }

  #[inline]
  unsafe fn deallocate(&self, _: NonNull<u8>, _: Layout) {}

  #[inline]
  unsafe fn grow(
    &self,
    piece: NonNull<u8>,
    old: Layout,
    new: Layout,
  ) -> Result<NonNull<[u8]>, AllocError> {
    let start = piece.addr().get() - self.block.addr().get();
    if start + old.size() == self.used.get() && old.align() == new.align() {
      if start + new.size() > SIZE {
        return Err(AllocError);
      }
      self.used.set(start + new.size());
      return Ok(NonNull::slice_from_raw_parts(piece, new.size()));
    }
    let larger = self.allocate(new)?;
    // SAFETY: Both are pieces of the block, the new one is no smaller, and they do not overlap.
    unsafe { piece.copy_to_nonoverlapping(larger.cast(), old.size()) };
    Ok(larger)
  }
}
