use core::{
    alloc::Layout,
    mem::take,
    ptr::{self, NonNull},
};
use std::sync::atomic::Ordering;

use allocator_api2::alloc::{AllocError, Allocator, Global};

use crate::{
    Arena,
    arena::ObjectHeader,
    page::{ALL_USABLE_LINES_BITMAP, ALLOC_GRANULE, LINE_SIZE, SmallPagePtr, is_large, take_hole},
};

/// Bump window over the usable holes of one `SmallPage`.
struct Window {
    page: Option<SmallPagePtr>,
    /// Active hole pointer range `cursor..limit`, or both null when empty.
    cursor: *mut u8,
    limit: *mut u8,
    /// Unopened line holes snapshotted at acquisition.
    remaining_holes: u128,
}

// SAFETY: `Window` exclusively owns its `SmallPagePtr`, and `cursor`/`limit`
// point into that page (or are null).
unsafe impl Send for Window {}

impl Default for Window {
    fn default() -> Self {
        Self {
            page: None,
            cursor: ptr::null_mut(),
            limit: ptr::null_mut(),
            remaining_holes: 0,
        }
    }
}

impl Window {
    fn install(&mut self, page: SmallPagePtr, holes: u128) {
        *self = Window {
            page: Some(page),
            remaining_holes: holes,
            ..Self::default()
        };

        let opened = self.open_next_hole();
        debug_assert!(opened, "installed a page with no holes");
    }

    fn take_page(&mut self) -> Option<SmallPagePtr> {
        take(self).page
    }

    fn open_next_hole(&mut self) -> bool {
        let Some(page) = self.page else {
            return false;
        };
        let Some((start, end)) = take_hole(&mut self.remaining_holes) else {
            return false;
        };

        page.set_line_log_bits(start, end);
        let base = page.base().as_ptr();
        self.cursor = unsafe { base.byte_add(start * LINE_SIZE) };
        self.limit = unsafe { base.byte_add(end * LINE_SIZE) };

        true
    }

    #[inline(always)]
    fn bump(&mut self, layout: Layout) -> Option<NonNull<u8>> {
        debug_assert!(layout.size() > 0);

        let cur = self.cursor.addr();
        let align_mask = layout.align() - 1;
        let start = (cur + align_mask) & !align_mask;
        let end = start + layout.size();
        if end > self.limit.addr() {
            return None;
        }

        let ptr = unsafe { self.cursor.byte_add(start - cur) };
        self.cursor = unsafe { ptr.byte_add(layout.size()) };

        Some(unsafe { NonNull::new_unchecked(ptr) })
    }
}

/// Bump allocator over an `Arena`; `Send` so it can follow a mutator across
/// threads.
pub struct Cursor<'h, H: ObjectHeader, A: Allocator = Global> {
    arena: &'h Arena<H, A>,
    primary: Window,
    overflow: Window,
    bytes_allocated: usize,
    overflow_bytes: usize,
}

impl<'h, H: ObjectHeader, A: Allocator> Cursor<'h, H, A> {
    pub(crate) fn new(arena: &'h Arena<H, A>) -> Self {
        Self {
            arena,
            primary: Window::default(),
            overflow: Window::default(),
            bytes_allocated: 0,
            overflow_bytes: 0,
        }
    }

    /// Returns uninitialized memory for `layout`.
    ///
    /// # Safety
    ///
    /// The caller writes the object's header before the next collection pause.
    #[inline]
    pub unsafe fn alloc(&mut self, layout: Layout) -> Result<NonNull<u8>, AllocError> {
        if is_large(layout) {
            return self.arena.alloc_large(layout);
        }

        let layout = Layout::from_size_align(
            layout.size().max(ALLOC_GRANULE),
            layout.align().max(ALLOC_GRANULE),
        )
        .expect("rounding up a valid layout");

        let obj = match self.primary.bump(layout) {
            Some(obj) => obj,
            None => self.alloc_small_slow(layout)?,
        };
        self.bytes_allocated += layout.size();

        Ok(obj)
    }

    #[cold]
    #[inline(never)]
    fn alloc_small_slow(&mut self, layout: Layout) -> Result<NonNull<u8>, AllocError> {
        loop {
            if layout.size() > LINE_SIZE && self.primary.remaining_holes != 0 {
                return self.alloc_overflow(layout);
            }

            if !self.primary.open_next_hole() {
                let page = self.primary.take_page();
                self.retire_page(page);
                let (page, holes) = self.arena.acquire()?;
                self.primary.install(page, holes);
            }

            if let Some(obj) = self.primary.bump(layout) {
                return Ok(obj);
            }
        }
    }

    /// Places medium objects that miss the open hole on a clean page, preserving
    /// the primary page's remaining holes for small objects.
    #[cold]
    #[inline(never)]
    fn alloc_overflow(&mut self, layout: Layout) -> Result<NonNull<u8>, AllocError> {
        let obj = match self.overflow.bump(layout) {
            Some(obj) => obj,
            None => {
                let old_page = self.overflow.take_page();
                self.retire_page(old_page);
                let page = self.arena.acquire_clean()?;
                self.overflow.install(page, ALL_USABLE_LINES_BITMAP);
                self.overflow
                    .bump(layout)
                    .expect("a clean page fits any medium object")
            }
        };

        self.overflow_bytes += layout.size();

        Ok(obj)
    }

    #[cold]
    #[inline(never)]
    fn retire_page(&mut self, page: Option<SmallPagePtr>) {
        let Some(page) = page else {
            return;
        };

        self.arena.retire(page);
        self.arena
            .bytes_allocated
            .fetch_add(take(&mut self.bytes_allocated), Ordering::Relaxed);
        self.arena
            .overflow_bytes
            .fetch_add(take(&mut self.overflow_bytes), Ordering::Relaxed);
    }
}

impl<H: ObjectHeader, A: Allocator> Drop for Cursor<'_, H, A> {
    fn drop(&mut self) {
        let primary = self.primary.take_page();
        self.retire_page(primary);

        let overflow = self.overflow.take_page();
        self.retire_page(overflow);
    }
}
