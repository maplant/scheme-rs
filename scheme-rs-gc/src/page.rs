//! Heap pages and their inline metadata.
//!
//! Every allocation lives in a 32 KiB-aligned page whose start holds a shared
//! header. Because of that alignment, rounding any small object pointer (or
//! large object header pointer) down to a 32 KiB boundary lands straight on its
//! page header, letting the write barrier and collector find page metadata in
//! constant time without a side table.
//!
//! # Small pages
//!
//! A small page is 32 KiB divided into 256-byte lines. The first few lines hold
//! the page header and metadata; the rest are usable bump-allocation lines:
//!
//! ```text
//! [ small page header + metadata | usable lines ... ]
//! ```
//!
//! - **Counts and marks:** Each 16-byte allocation granule has a 4-bit entry:
//!   3 bits for a saturating reference count (0..=7, sticky at 7) and 1 bit for
//!   backup-trace marking. A line whose entries are all zero is free and can be
//!   recycled into a bump hole on the next sweep (and is poisoned in debug
//!   builds to catch use-after-free).
//! - **Continuation lines:** A small object can span multiple 256-byte lines.
//!   Its reference count lives only at its starting granule, while each
//!   additional line it covers is marked as a continuation line (mark set,
//!   count zero). That keeps those lines from looking free while the object is
//!   alive, without confusing them for separate objects during a trace sweep.
//! - **Write-barrier log bits:** Each 8-byte word has one atomic bit indicating
//!   whether writes should be ignored (young objects and slots already logged
//!   this epoch) or logged (old, unlogged slots). Surviving a pause arms an
//!   object's slots for logging; processing a logged write re-arms that slot
//!   for the next epoch.
//!
//! # Large pages
//!
//! Objects too large or too strictly aligned for a small page receive a
//! dedicated, variable-sized 32 KiB-aligned page holding a single object:
//!
//! ```text
//! [ large page header | padding | object | write-barrier log bits ]
//! ```
//!
//! It stores one count/mark entry for the object and places its write-barrier
//! log bits after the payload, pointed to from the shared header so the write
//! barrier handles small and large pages identically.

use core::{alloc::Layout, cell::UnsafeCell, ptr::NonNull};
use std::sync::atomic::{
    AtomicU64,
    Ordering::{AcqRel, Acquire, Relaxed},
};

#[cfg(debug_assertions)]
use std::sync::atomic::{AtomicU8, Ordering};

use allocator_api2::alloc::{AllocError, Allocator};

use crate::heap_object::{HEADER_SIZE, header_pad};

pub const PAGE_SIZE: usize = 32 * 1024;
pub const LINE_SIZE: usize = 256;
pub const LOS_MAX_SIZE: usize = 8 * 1024;
pub const MAX_ALIGN: usize = 64;

pub const ALLOC_GRANULE: usize = 16;

pub(crate) const LINES_PER_PAGE: usize = PAGE_SIZE / LINE_SIZE;
pub(crate) const SMALL_PAGE_HEADER_LINES: usize = 7;
pub const USABLE_LINES_PER_PAGE: usize = LINES_PER_PAGE - SMALL_PAGE_HEADER_LINES;
pub(crate) const ALL_USABLE_LINES_BITMAP: u128 = !0u128 << SMALL_PAGE_HEADER_LINES;

pub(crate) const LARGE_PAGE_BUDGET_GRANULE: usize = 4096;
pub(crate) const MAX_LARGE_OBJECT_ALIGN: usize = PAGE_SIZE / 2;

const LOG_WORDS_PER_SMALL_PAGE: usize = PAGE_SIZE / (size_of::<usize>() * 64);

const RC_MASK: u8 = 0b0111;
const MARK_BIT: u8 = 0b1000;
const MAX_RC: u8 = 7;

#[cfg(debug_assertions)]
const PAGE_MAGIC: usize = 0x1234_BEEF_DEAD_1234;

const _: () = assert!(LINES_PER_PAGE == u128::BITS as usize);
const _: () = assert!(LINE_SIZE.is_multiple_of(MAX_ALIGN));
const _: () = assert!(LINE_SIZE / size_of::<usize>() == 32);
const _: () = assert!(LINE_SIZE / ALLOC_GRANULE == 16);
const _: () = assert!(PAGE_SIZE.is_power_of_two());
const _: () = assert!(SMALL_PAGE_HEADER_LINES < LINES_PER_PAGE);
const _: () = assert!(size_of::<SmallPageHeader>() <= SMALL_PAGE_HEADER_LINES * LINE_SIZE);
const _: () = assert!(size_of::<LargePageHeader>() <= MAX_LARGE_OBJECT_ALIGN);

pub(crate) fn is_large(layout: Layout) -> bool {
    layout.size() > LOS_MAX_SIZE || layout.align() > MAX_ALIGN
}

/// Removes the lowest run of set bits from `holes`, returning its lines as
/// `(start, end)` with `end` exclusive.
pub(crate) fn take_hole(holes: &mut u128) -> Option<(usize, usize)> {
    if *holes == 0 {
        return None;
    }

    let start = holes.trailing_zeros() as usize;
    let end = start + (!(*holes >> start)).trailing_zeros() as usize;
    *holes = if end == LINES_PER_PAGE {
        0
    } else {
        *holes & (!0 << end)
    };

    Some((start, end))
}

/// Where a `SmallPage` currently lives. Recorded only in debug builds to verify transitions.
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum State {
    Free,
    MutatorOwned,
    Full,
    Recycled,
}

#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum PageKind {
    Small = 1,
    Large = 2,
}

/// Shared prefix at offset 0 of every page
#[repr(C)]
pub(crate) struct PageHeader {
    #[cfg(debug_assertions)]
    pub(crate) magic: usize,
    pub(crate) log_bits: NonNull<AtomicU64>,
    pub(crate) logged_start: usize,
    pub(crate) logged_bytes: usize,
    pub(crate) arena_id: u64,
    pub(crate) kind: PageKind,
}

/// # Safety: `PageHeader` contains only plain metadata and a pointer into its own page.
unsafe impl Send for PageHeader {}
unsafe impl Sync for PageHeader {}

/// Raw pointer to the [`PageHeader`] at the start of `obj`s page
/// # Safety
///
/// `obj` is a small object pointer, a large object header pointer, or inside the
/// first `PAGE_SIZE` bytes of a live page.
#[inline]
pub(crate) unsafe fn page_header_ptr(obj: NonNull<u8>) -> NonNull<PageHeader> {
    let ptr = obj
        .as_ptr()
        .map_addr(|a| a & !(PAGE_SIZE - 1)) // page headers are on the nearest alignment if the pointer is valid
        .cast::<PageHeader>();
    let header = unsafe { NonNull::new_unchecked(ptr) };

    #[cfg(debug_assertions)]
    debug_assert_eq!(
        unsafe { (&raw const (*header.as_ptr()).magic).read() },
        PAGE_MAGIC,
        "pointer outside a GC page"
    );

    header
}

/// # Safety
///
/// `obj` is a small object pointer, a large object header pointer, or inside the
/// first `PAGE_SIZE` bytes of a live page.
#[inline]
pub(crate) unsafe fn page_header(obj: NonNull<u8>) -> &'static PageHeader {
    unsafe { page_header_ptr(obj).as_ref() }
}

/// The log bit of the word at `slot` inside `host`s page, or `None` if `slot`
/// is outside the page's logged range.
///
/// # Safety
///
/// `host` is a live object header inside a GC page, and `slot` belongs to `host`.
#[inline]
pub(crate) unsafe fn barrier_log_bit(
    host: NonNull<u8>,
    slot: NonNull<u8>,
) -> Option<(&'static AtomicU64, u64)> {
    let header = unsafe { page_header(host) };
    let offset = slot.addr().get().wrapping_sub(header.logged_start);

    (offset < header.logged_bytes).then(|| {
        let word = offset / size_of::<usize>();
        let bits = unsafe { header.log_bits.add(word / 64).as_ref() };
        (bits, 1u64 << (word % 64))
    })
}

/// Claims the log bit of the word at `slot` inside `host`'s page.
/// `Some(true)` if this call claimed it, `Some(false)` if it was already claimed.
///
/// # Safety
///
/// See `barrier_log_bit`.
#[inline]
pub(crate) unsafe fn try_barrier_log(host: NonNull<u8>, slot: NonNull<u8>) -> Option<bool> {
    let (bits, mask) = unsafe { barrier_log_bit(host, slot) }?;
    Some(bits.load(Acquire) & mask == 0 && bits.fetch_or(mask, AcqRel) & mask == 0)
}

/// # Safety
///
/// `host` is inside a live page, `slot` was logged for it, and the world is stopped.
#[inline]
pub(crate) unsafe fn clear_log_bit(host: NonNull<u8>, slot: NonNull<u8>) {
    let (bits, mask) =
        unsafe { barrier_log_bit(host, slot) }.expect("slot outside the logged range");
    let was = bits.fetch_and(!mask, Relaxed);
    debug_assert!(was & mask != 0, "Mut entry for a slot that was not logged");
}

/// Clears the log bits of every word covering `start..(start + len)`.
///
/// # Safety
///
/// `start` is the header pointer of a live object in a page, and the world is stopped.
pub(crate) unsafe fn clear_log_bits(start: NonNull<u8>, len: usize) {
    let header = unsafe { page_header(start) };
    let offset = start.addr().get().wrapping_sub(header.logged_start);
    debug_assert!(
        offset < header.logged_bytes,
        "object outside the logged range"
    );

    let mut word = offset / size_of::<usize>();
    let mut remaining = len.div_ceil(size_of::<usize>());

    while remaining > 0 {
        let bit = word % 64;
        let count = remaining.min(64 - bit);
        let clear_mask = if count == 64 {
            u64::MAX
        } else {
            ((1u64 << count) - 1) << bit
        };
        unsafe { header.log_bits.add(word / 64).as_ref() }.fetch_and(!clear_mask, Relaxed);
        word += count;
        remaining -= count;
    }
}

/// Inline metadata at the start of every 32 KiB `SmallPage`.
#[repr(C)]
pub(crate) struct SmallPageHeader {
    /// Shared prefix at offset 0, reached by masking any object pointer to
    /// `PAGE_SIZE`.
    pub(crate) header: PageHeader,
    /// True once `Sweeper::free` has freed an object in this page and queued it
    /// in `SweepState::dirty`.
    pub(crate) dirty: UnsafeCell<bool>,
    /// Index of this page in `SweepState::full`, or `None` if not in that `Vec`
    pub(crate) full_idx: UnsafeCell<Option<u32>>,
    /// Index of this page in `Arena::occupied_small`, or `None` if cached in
    /// `free`
    pub(crate) occupied_idx: UnsafeCell<Option<u32>>,
    /// Lifecycle state tracked in debug builds to assert valid transitions.
    #[cfg(debug_assertions)]
    pub(crate) state: AtomicU8,
    /// Per-line 4-bit nibbles. Low 3 bits are sticky RC (0..=7), high bit is
    /// the backup-trace mark (or continuation-line marker when RC == 0).
    /// only the collector thread touches it.
    counts: [UnsafeCell<u64>; LINES_PER_PAGE],
    /// Write-barrier log bits: 1 bit per 8-byte word (1 = young or already
    /// logged this epoch, 0 = unlogged old slot). `AtomicU64` because mutators
    /// claim bits concurrently in the write barrier.
    log_bits: [AtomicU64; LOG_WORDS_PER_SMALL_PAGE],
}

/// Pointer to a `SmallPage` allocated from an `Arena`s `Allocator`.
#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub(crate) struct SmallPagePtr(NonNull<SmallPageHeader>);

// SAFETY: page ownership moves between `Arena` lists and `Cursor::Window`;
// non-atomic fields are touched only under the owning mutex or stop-the-world.
unsafe impl Send for SmallPagePtr {}
unsafe impl Sync for SmallPagePtr {}

impl SmallPagePtr {
    pub(crate) const LAYOUT: Layout = match Layout::from_size_align(PAGE_SIZE, PAGE_SIZE) {
        Ok(layout) => layout,
        Err(_) => panic!(),
    };

    pub(crate) fn alloc_with<A: Allocator>(alloc: &A, arena_id: u64) -> Result<Self, AllocError> {
        let raw = alloc.allocate_zeroed(Self::LAYOUT)?.cast::<u8>();
        let page = raw.cast::<SmallPageHeader>();
        let log_bits = unsafe {
            NonNull::new_unchecked((&raw mut (*page.as_ptr()).log_bits).cast::<AtomicU64>())
        };

        unsafe {
            (&raw mut (*page.as_ptr()).header).write(PageHeader {
                #[cfg(debug_assertions)]
                magic: PAGE_MAGIC,
                log_bits,
                logged_start: raw.addr().get(),
                logged_bytes: PAGE_SIZE,
                arena_id,
                kind: PageKind::Small,
            });
            (&raw mut (*page.as_ptr()).full_idx).write(UnsafeCell::new(None));
            (&raw mut (*page.as_ptr()).occupied_idx).write(UnsafeCell::new(None));
            #[cfg(debug_assertions)]
            (&raw mut (*page.as_ptr()).state).write(AtomicU8::new(State::Free as u8));
        }

        Ok(Self(page))
    }

    pub(crate) unsafe fn dealloc_with<A: Allocator>(self, alloc: &A) {
        unsafe { alloc.deallocate(self.0.cast(), Self::LAYOUT) };
    }

    /// Reconstructs a `SmallPagePtr` from a `PageHeader` pointer known to have `kind == Small`.
    #[inline]
    pub(crate) unsafe fn from_header(header: NonNull<PageHeader>) -> Self {
        debug_assert_eq!(
            unsafe { (&raw const (*header.as_ptr()).kind).read() },
            PageKind::Small
        );
        Self(header.cast())
    }

    #[inline]
    pub(crate) fn as_ref(&self) -> &SmallPageHeader {
        unsafe { self.0.as_ref() }
    }

    #[inline]
    pub(crate) fn base(&self) -> NonNull<u8> {
        self.0.cast()
    }

    #[inline]
    pub(crate) fn is_dirty(&self) -> bool {
        unsafe { *self.as_ref().dirty.get() }
    }

    #[inline]
    pub(crate) fn set_dirty(&self, dirty: bool) {
        unsafe { *self.as_ref().dirty.get() = dirty };
    }

    #[inline]
    pub(crate) fn full_idx(&self) -> Option<u32> {
        unsafe { *self.as_ref().full_idx.get() }
    }

    #[inline]
    pub(crate) fn set_full_idx(&self, idx: Option<u32>) {
        unsafe { *self.as_ref().full_idx.get() = idx };
    }

    #[inline]
    pub(crate) fn occupied_idx(&self) -> Option<u32> {
        unsafe { *self.as_ref().occupied_idx.get() }
    }

    #[inline]
    pub(crate) fn set_occupied_idx(&self, idx: Option<u32>) {
        unsafe { *self.as_ref().occupied_idx.get() = idx };
    }

    #[inline]
    fn count_index(&self, obj: NonNull<u8>) -> (usize, u32) {
        let off = obj.addr().get().wrapping_sub(self.base().addr().get());
        debug_assert!(
            (SMALL_PAGE_HEADER_LINES * LINE_SIZE..PAGE_SIZE).contains(&off),
            "small object outside usable lines"
        );
        debug_assert_eq!(off % ALLOC_GRANULE, 0, "object not granule-aligned");

        (
            off / LINE_SIZE,
            (((off % LINE_SIZE) / ALLOC_GRANULE) * 4) as u32,
        )
    }

    /// Sets the barrier log bits (1 = do not log) for lines
    /// `start_line..end_line`. Uses 32-bit halves so adjacent live lines
    /// sharing an `AtomicU64` are untouched.
    pub(crate) fn set_line_log_bits(&self, start_line: usize, end_line: usize) {
        debug_assert!(start_line >= SMALL_PAGE_HEADER_LINES && end_line <= LINES_PER_PAGE);

        let log_bits = &self.as_ref().log_bits;
        let mut line = start_line;

        if line < end_line && !line.is_multiple_of(2) {
            log_bits[line / 2].fetch_or(0xFFFF_FFFF_0000_0000, Relaxed);
            line += 1;
        }
        while line + 2 <= end_line {
            log_bits[line / 2].fetch_or(u64::MAX, Relaxed);
            line += 2;
        }
        if line < end_line {
            log_bits[line / 2].fetch_or(0x0000_0000_FFFF_FFFF, Relaxed);
        }
    }

    /// Usable lines whose count word is 0.
    pub(crate) fn free_lines(&self) -> u128 {
        let counts = &self.as_ref().counts;
        (SMALL_PAGE_HEADER_LINES..LINES_PER_PAGE)
            .filter(|&line| unsafe { *counts[line].get() } == 0)
            .fold(0, |holes, line| holes | (1u128 << line))
    }

    // used for testing/debugging
    #[cfg(debug_assertions)]
    pub(crate) fn poison_lines(&self, mut holes: u128) {
        debug_assert_eq!(
            holes & !ALL_USABLE_LINES_BITMAP,
            0,
            "poisoning metadata lines"
        );
        let base = self.base();
        while let Some((start, end)) = take_hole(&mut holes) {
            unsafe {
                base.byte_add(start * LINE_SIZE)
                    .write_bytes(0xCD, (end - start) * LINE_SIZE);
            }
        }
    }

    /// Records a transition of this page from one of `from` to `to` (debug builds only).
    #[inline]
    pub(crate) fn moved(&self, _from: &[State], _to: State) {
        #[cfg(debug_assertions)]
        {
            let cell = &self.as_ref().state;
            let now = cell.load(Ordering::Relaxed);
            debug_assert!(
                _from.iter().any(|&s| s as u8 == now),
                "page {:p} moved to {_to:?} from state {now}",
                self.0
            );
            cell.store(_to as u8, Ordering::Relaxed);
        }
    }

    #[inline]
    fn continuation_lines(&self, obj: NonNull<u8>, size: usize) -> &[UnsafeCell<u64>] {
        let off = obj.addr().get().wrapping_sub(self.base().addr().get());
        debug_assert!((SMALL_PAGE_HEADER_LINES * LINE_SIZE..PAGE_SIZE).contains(&off));
        debug_assert!(size > 0);

        let first = off / LINE_SIZE;
        let last = (off + size - 1) / LINE_SIZE;

        &self.as_ref().counts[(first + 1)..=last]
    }

    /// Marks granule 0 of each further line covered by a small multi-line object.
    #[inline]
    pub(crate) unsafe fn mark_continuation_lines(&self, obj: NonNull<u8>, size: usize) {
        let mark = u64::from(MARK_BIT);

        for cell in self.continuation_lines(obj, size) {
            let word = cell.get();
            debug_assert_eq!(unsafe { *word } & mark, 0, "continuation mark already set");
            unsafe { *word |= mark };
        }
    }

    #[inline]
    pub(crate) unsafe fn clear_continuation_lines(&self, obj: NonNull<u8>, size: usize) {
        let mark = u64::from(MARK_BIT);

        for cell in self.continuation_lines(obj, size) {
            let word = cell.get();
            debug_assert_ne!(unsafe { *word } & mark, 0, "continuation mark not set");
            unsafe { *word &= !mark };
        }
    }

    /// Visits every unreachable old object `(mark=0, rc!=0)` in this page, clears
    /// `MARK_BIT` on every surviving `(mark=1, rc!=0)` object, and preserves
    /// `(mark=1, rc=0)` continuation lines untouched.
    ///
    /// # Safety
    ///
    /// The world is stopped and a backup trace has just finished marking.
    pub(crate) unsafe fn sweep_marks(&self, mut on_dead: impl FnMut(NonNull<u8>)) {
        let counts = &self.as_ref().counts;
        let base = self.base();

        for (line, cell) in counts.iter().enumerate().skip(SMALL_PAGE_HEADER_LINES) {
            let word_ptr = cell.get();
            let word = unsafe { *word_ptr };
            if word == 0 {
                continue;
            }

            let mut updated = word;
            let mut scan = word;

            while scan != 0 {
                let g = (scan.trailing_zeros() / 4) as usize;
                let shift = (g * 4) as u32;
                let nibble = ((scan >> shift) & 0xF) as u8;
                scan &= !(0xFu64 << shift);

                if nibble & RC_MASK == 0 {
                    debug_assert_ne!(nibble & MARK_BIT, 0);
                    continue;
                }
                if nibble & MARK_BIT == 0 {
                    on_dead(unsafe { base.byte_add(line * LINE_SIZE + g * ALLOC_GRANULE) });
                } else {
                    updated &= !(u64::from(MARK_BIT) << shift);
                }
            }

            if updated != word {
                unsafe { *word_ptr = updated };
            }
        }
    }
}

/// Header at offset 0 of a variable-sized `PAGE_SIZE`-aligned `LargePage`.
///
/// Layout:
/// ```text
/// [ LargePageHeader | pad to obj_align | object payload (obj_bytes) | log_bits ]
/// ```
#[repr(C)]
pub(crate) struct LargePageHeader {
    pub(crate) header: PageHeader,
    pub(crate) alloc_layout: Layout,
    pub(crate) budget_bytes: usize,
    pub(crate) large_idx: UnsafeCell<Option<u32>>,
    pub(crate) header_offset: UnsafeCell<u32>,
    pub(crate) rc_nibble: UnsafeCell<u8>,
}

/// Pointer to a `LargePage` allocated from an `Arena`'s `Allocator`.
#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub(crate) struct LargePagePtr(NonNull<LargePageHeader>);

// SAFETY: page ownership moves between `Arena` lists; non-atomic fields are
// touched only under the owning mutex or stop-the-world.
unsafe impl Send for LargePagePtr {}
unsafe impl Sync for LargePagePtr {}

impl LargePagePtr {
    pub(crate) fn budget_bytes_for(layout: Layout) -> Result<usize, AllocError> {
        let size = layout.size().max(ALLOC_GRANULE);
        size.checked_add(LARGE_PAGE_BUDGET_GRANULE - 1)
            .map(|n| n & !(LARGE_PAGE_BUDGET_GRANULE - 1))
            .ok_or(AllocError)
    }

    pub(crate) fn compute_layout(
        layout: Layout,
    ) -> Result<(Layout, usize, usize, usize), AllocError> {
        let obj_align = layout.align().max(ALLOC_GRANULE);
        if obj_align > MAX_LARGE_OBJECT_ALIGN {
            return Err(AllocError);
        }

        let base_offset = size_of::<LargePageHeader>().next_multiple_of(obj_align);
        let pad = header_pad(obj_align);
        if base_offset + pad + HEADER_SIZE > PAGE_SIZE {
            return Err(AllocError);
        }

        let obj_size = layout.size().max(ALLOC_GRANULE);
        let obj_bytes = obj_size
            .checked_add(size_of::<usize>() - 1)
            .map(|n| n & !(size_of::<usize>() - 1))
            .ok_or(AllocError)?;
        let log_words = (obj_bytes / size_of::<usize>()).div_ceil(64);
        let log_at = base_offset.checked_add(obj_bytes).ok_or(AllocError)?;
        let total = log_at
            .checked_add(
                log_words
                    .checked_mul(size_of::<AtomicU64>())
                    .ok_or(AllocError)?,
            )
            .ok_or(AllocError)?;
        let alloc_layout = Layout::from_size_align(total, PAGE_SIZE).map_err(|_| AllocError)?;

        Ok((alloc_layout, base_offset, obj_bytes, log_words))
    }

    pub(crate) fn alloc_with<A: Allocator>(
        alloc: &A,
        arena_id: u64,
        layout: Layout,
    ) -> Result<(Self, NonNull<u8>), AllocError> {
        let budget_bytes = Self::budget_bytes_for(layout)?;
        let (alloc_layout, base_offset, obj_bytes, log_words) = Self::compute_layout(layout)?;
        let raw = alloc.allocate_zeroed(alloc_layout)?.cast::<u8>();

        let base = unsafe { raw.byte_add(base_offset) };
        let log_bits = unsafe { raw.byte_add(base_offset + obj_bytes).cast::<AtomicU64>() };
        for i in 0..log_words {
            unsafe { log_bits.add(i).as_ref() }.store(u64::MAX, Relaxed);
        }

        let page = raw.cast::<LargePageHeader>();
        unsafe {
            page.write(LargePageHeader {
                header: PageHeader {
                    #[cfg(debug_assertions)]
                    magic: PAGE_MAGIC,
                    log_bits,
                    logged_start: base.addr().get(),
                    logged_bytes: obj_bytes,
                    arena_id,
                    kind: PageKind::Large,
                },
                alloc_layout,
                budget_bytes,
                large_idx: UnsafeCell::new(None),
                header_offset: UnsafeCell::new(0),
                rc_nibble: UnsafeCell::new(0),
            });
        }

        Ok((Self(page), base))
    }

    pub(crate) unsafe fn dealloc_with<A: Allocator>(self, alloc: &A) {
        let alloc_layout = self.as_ref().alloc_layout;
        unsafe { alloc.deallocate(self.0.cast(), alloc_layout) };
    }

    /// Reconstructs a `LargePagePtr` from a `PageHeader` pointer known to have `kind == Large`.
    #[inline]
    pub(crate) unsafe fn from_header(header: NonNull<PageHeader>) -> Self {
        debug_assert_eq!(
            unsafe { (&raw const (*header.as_ptr()).kind).read() },
            PageKind::Large
        );
        Self(header.cast())
    }

    #[inline]
    pub(crate) fn as_ref(&self) -> &LargePageHeader {
        unsafe { self.0.as_ref() }
    }

    #[inline]
    pub(crate) fn budget_bytes(&self) -> usize {
        self.as_ref().budget_bytes
    }

    #[inline]
    pub(crate) fn large_idx(&self) -> Option<u32> {
        unsafe { *self.as_ref().large_idx.get() }
    }

    #[inline]
    pub(crate) fn set_large_idx(&self, idx: Option<u32>) {
        unsafe { *self.as_ref().large_idx.get() = idx };
    }

    /// Checks this large page's single object mark. Returns `Some(header_ptr)`
    /// if unreachable (`mark == 0`); otherwise clears `MARK_BIT` and returns `None`.
    ///
    /// # Safety
    ///
    /// The world is stopped, this page is live, and a backup trace just finished marking.
    pub(crate) unsafe fn sweep_mark(&self) -> Option<NonNull<u8>> {
        let ptr = self.as_ref().rc_nibble.get();
        let nibble = unsafe { *ptr };
        debug_assert_ne!(nibble & RC_MASK, 0, "large object has rc == 0");

        if nibble & MARK_BIT == 0 {
            let offset = unsafe { *self.as_ref().header_offset.get() } as usize;
            Some(unsafe { self.0.cast::<u8>().byte_add(offset) })
        } else {
            unsafe { *ptr = nibble & !MARK_BIT };
            None
        }
    }
}

enum CountSlot {
    Small { word: *mut u64, shift: u32 },
    Large { page: LargePagePtr },
}

impl CountSlot {
    #[inline]
    unsafe fn for_object(obj: NonNull<u8>) -> Self {
        let header = unsafe { page_header_ptr(obj) };

        match unsafe { (&raw const (*header.as_ptr()).kind).read() } {
            PageKind::Small => {
                let page = unsafe { SmallPagePtr::from_header(header) };
                let (word_idx, shift) = page.count_index(obj);

                Self::Small {
                    word: page.as_ref().counts[word_idx].get(),
                    shift,
                }
            }
            PageKind::Large => Self::Large {
                page: unsafe { LargePagePtr::from_header(header) },
            },
        }
    }

    #[inline]
    unsafe fn get(&self) -> u8 {
        match *self {
            Self::Small { word, shift } => ((unsafe { *word } >> shift) & 0xF) as u8,
            Self::Large { page } => unsafe { *page.as_ref().rc_nibble.get() },
        }
    }

    #[inline]
    unsafe fn set(&self, nibble: u8) {
        debug_assert!(nibble <= 0xF);

        match *self {
            Self::Small { word, shift } => {
                let cleared = unsafe { *word } & !(0xFu64 << shift);
                unsafe { *word = cleared | (u64::from(nibble) << shift) };
            }
            Self::Large { page } => unsafe { *page.as_ref().rc_nibble.get() = nibble },
        }
    }
}

/// Increments the object's saturating 3-bit count. Returns `true` when it
/// transitioned from 0 to 1 (a newly surviving object).
///
/// # Safety
///
/// `obj` is the header pointer of a live object in a GC page, and the world is stopped.
#[inline]
pub(crate) unsafe fn rc_inc(obj: NonNull<u8>) -> bool {
    let slot = unsafe { CountSlot::for_object(obj) };
    let nibble = unsafe { slot.get() };
    let rc = nibble & RC_MASK;

    if let CountSlot::Large { page } = slot
        && rc == 0
    {
        let offset = obj.addr().get() - page.0.addr().get();
        debug_assert!(offset < PAGE_SIZE);
        unsafe { *page.as_ref().header_offset.get() = offset as u32 };
    }
    if rc < MAX_RC {
        unsafe { slot.set(nibble + 1) };
    }

    rc == 0
}

/// Decrements the object's saturating 3-bit count (a count of 7 is stuck).
/// Returns `true` iff it transitioned from 1 to 0.
///
/// # Safety
///
/// `obj` is a live object header with count >= 1, and the world is stopped.
#[inline]
pub(crate) unsafe fn rc_dec(obj: NonNull<u8>) -> bool {
    let slot = unsafe { CountSlot::for_object(obj) };
    let nibble = unsafe { slot.get() };
    let rc = nibble & RC_MASK;
    debug_assert!(rc > 0, "reference count underflow");

    if rc == MAX_RC {
        return false;
    }
    unsafe { slot.set(nibble - 1) };

    rc == 1
}

/// # Safety
///
/// `obj` is a live object header in a GC page, and the world is stopped.
#[inline]
pub(crate) unsafe fn rc_is_zero(obj: NonNull<u8>) -> bool {
    let slot = unsafe { CountSlot::for_object(obj) };

    unsafe { slot.get() & RC_MASK == 0 }
}

/// # Safety
///
/// `obj` is a live object header with count >= 1, and the world is stopped.
#[inline]
pub(crate) unsafe fn trace_visit(obj: NonNull<u8>) -> bool {
    let slot = unsafe { CountSlot::for_object(obj) };
    let nibble = unsafe { slot.get() };
    let rc = nibble & RC_MASK;
    debug_assert_ne!(rc, 0, "trace reached object with rc == 0");

    if nibble & MARK_BIT == 0 {
        unsafe { slot.set(MARK_BIT | 1) };
        true
    } else {
        if rc < MAX_RC {
            unsafe { slot.set(nibble + 1) };
        }
        false
    }
}

/// Zeroes the 4-bit count entry of `obj`.
///
/// # Safety
///
/// `obj` is a live object header in a GC page, and the world is stopped.
#[inline]
pub(crate) unsafe fn rc_clear(obj: NonNull<u8>) {
    let slot = unsafe { CountSlot::for_object(obj) };

    unsafe { slot.set(0) };
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn take_hole_yields_runs_in_address_order() {
        let mut holes: u128 = 0b1110_0110 << 8;
        assert_eq!(take_hole(&mut holes), Some((9, 11)));
        assert_eq!(take_hole(&mut holes), Some((13, 16)));
        assert_eq!(take_hole(&mut holes), None);
    }

    #[test]
    fn take_hole_handles_a_run_to_the_last_line() {
        let mut holes = ALL_USABLE_LINES_BITMAP;
        assert_eq!(
            take_hole(&mut holes),
            Some((SMALL_PAGE_HEADER_LINES, LINES_PER_PAGE))
        );
        assert_eq!(holes, 0);
    }

    #[test]
    fn take_hole_handles_single_lines_and_empty_bitmaps() {
        let mut holes: u128 = 1 << SMALL_PAGE_HEADER_LINES | 1 << 127;
        assert_eq!(
            take_hole(&mut holes),
            Some((SMALL_PAGE_HEADER_LINES, SMALL_PAGE_HEADER_LINES + 1))
        );
        assert_eq!(take_hole(&mut holes), Some((127, 128)));
        assert_eq!(take_hole(&mut holes), None);
        let mut empty = 0;
        assert_eq!(take_hole(&mut empty), None);
    }

    #[test]
    fn large_page_layout_supports_up_to_half_block_align() {
        let ok_8k = Layout::from_size_align(2 * LOS_MAX_SIZE, 8192).unwrap();
        let (alloc_layout, base_offset, _, _) = LargePagePtr::compute_layout(ok_8k).unwrap();
        assert_eq!(alloc_layout.align(), PAGE_SIZE);
        assert!(base_offset + header_pad(8192) + HEADER_SIZE <= PAGE_SIZE);

        let ok_16k = Layout::from_size_align(64, MAX_LARGE_OBJECT_ALIGN).unwrap();
        let (_, base_offset, _, _) = LargePagePtr::compute_layout(ok_16k).unwrap();
        assert!(base_offset + header_pad(MAX_LARGE_OBJECT_ALIGN) + HEADER_SIZE <= PAGE_SIZE);

        let too_aligned = Layout::from_size_align(16, PAGE_SIZE).unwrap();
        assert!(LargePagePtr::compute_layout(too_aligned).is_err());
    }
}
