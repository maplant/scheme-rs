use std::{
    alloc::Layout,
    cell::UnsafeCell,
    fmt::{self, Debug, Formatter},
    ptr::NonNull,
};

use crate::{
    AllocError, GcScope,
    lxr_collector::LxrHeader,
    page::{ALLOC_GRANULE, MAX_ALIGN, is_large},
};

#[derive(Debug)]
pub struct VTable {
    /// Whether `finalize` must run when the object dies
    pub needs_finalize: fn() -> bool,
    /// Type-erased visitor function
    pub visit_children: unsafe fn(this: *const (), visitor: &mut dyn FnMut(HeapObject)),
    /// Type-erased finalizer function
    pub finalize: unsafe fn(this: *mut ()),
}

pub type Header = LxrHeader;

pub const HEADER_SIZE: usize = size_of::<Header>();

const _: () = assert!(HEADER_SIZE.is_multiple_of(ALLOC_GRANULE));

/// Padding bytes placed before the header so the data starts aligned to `align`.
pub(crate) const fn header_pad(align: usize) -> usize {
    HEADER_SIZE.next_multiple_of(align) - HEADER_SIZE
}

#[derive(Copy, Clone, Hash, PartialEq, Eq)]
pub struct HeapObject {
    /// Object header
    pub(crate) header: NonNull<UnsafeCell<Header>>,
}

impl Debug for HeapObject {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{:p}", self.header.as_ptr())
    }
}

impl HeapObject {
    /// Allocates an object of `data_layout` behind a header in `scope`s arena,
    /// runs `init` on the uninitialized payload pointer, then publishes the
    /// object by installing `vtable` and recording it for finalization if needed.
    ///
    /// On allocation failure, returns `Err((AllocError, init))` so callers can
    /// collect and retry. If `init` panics, `vtable` remains `INVALID_VTABLE`
    /// and no finalizer is logged.
    ///
    /// # Safety
    ///
    /// `vtable` must match the data written by `init`, and `init` must leave
    /// the payload fully initialized if it returns normally.
    #[inline]
    pub unsafe fn alloc_init<F>(
        scope: &GcScope<'_>,
        data_layout: Layout,
        vtable: &'static VTable,
        init: F,
    ) -> Result<Self, (AllocError, F)>
    where
        F: FnOnce(NonNull<u8>),
    {
        let layout = Self::object_layout(data_layout);
        if u32::try_from(layout.size()).is_err() {
            return Err((AllocError, init));
        }

        let pad = header_pad(layout.align());
        let base = match unsafe { scope.alloc(layout) } {
            Ok(base) => base,
            Err(err) => return Err((err, init)),
        };
        let header_ptr = unsafe { base.byte_add(pad) };
        let data = unsafe { Self::init_header(header_ptr, layout) };
        let obj = unsafe { Self::from_raw(header_ptr) };
        if is_large(layout) {
            unsafe { scope.log().log_large(obj) };
        }

        init(data);

        unsafe { (*obj.as_ptr()).vtable = vtable };
        if (vtable.needs_finalize)() {
            unsafe { scope.log().log_finalizer(obj) };
        }

        Ok(obj)
    }

    #[inline]
    fn object_layout(data_layout: Layout) -> Layout {
        assert!(data_layout.align() <= MAX_ALIGN);

        let align = data_layout.align().max(align_of::<Header>());
        let pad = header_pad(align);
        let total = pad + HEADER_SIZE + data_layout.size().max(1);

        Layout::from_size_align(total, align)
            .expect("Layout creation failed in alloc_init")
            .pad_to_align()
    }

    #[inline]
    unsafe fn init_header(ptr: NonNull<u8>, layout: Layout) -> NonNull<u8> {
        let header_ptr = ptr.cast::<Header>();
        unsafe {
            header_ptr.write(Header::new(layout));
            header_ptr.byte_add(HEADER_SIZE).cast()
        }
    }

    /// Whether the finalizer must run when the object dies.
    ///
    /// # Safety
    ///
    /// The object is live and initialized.
    #[doc(hidden)]
    pub unsafe fn needs_finalize(&self) -> bool {
        unsafe { (self.header().vtable.needs_finalize)() }
    }

    /// # Safety
    ///
    /// data was returned by one of HeapObjects alloc functions,
    /// and the object is live.
    #[inline]
    pub unsafe fn from_data<T: ?Sized>(data: NonNull<T>) -> Self {
        let header: NonNull<Header> = unsafe { data.byte_sub(HEADER_SIZE) }.cast::<Header>();

        Self {
            header: header.cast::<UnsafeCell<Header>>(),
        }
    }

    /// # Safety
    ///
    /// ptr was allocated by one of HeapObjects alloc functions and
    /// found alive in an Arena.
    #[inline]
    pub unsafe fn from_raw(ptr: NonNull<u8>) -> Self {
        Self {
            header: ptr.cast::<UnsafeCell<Header>>(),
        }
    }

    /// Returns the raw header pointer.
    pub fn as_raw(self) -> NonNull<u8> {
        self.header.cast()
    }

    pub(crate) unsafe fn as_ptr(&self) -> *mut Header {
        self.header.as_ptr() as *mut Header
    }

    pub(crate) unsafe fn header(&self) -> &Header {
        unsafe { &*self.as_ptr() }
    }

    /// # Safety
    ///
    /// The object is live.
    pub unsafe fn data(&self) -> *const () {
        unsafe { self.header.as_ptr().byte_add(HEADER_SIZE) }.cast()
    }

    /// # Safety
    ///
    /// The object is live.
    pub unsafe fn data_mut(&self) -> *mut () {
        unsafe { self.header.as_ptr().byte_add(HEADER_SIZE) }.cast()
    }
}

unsafe impl Send for HeapObject {}
unsafe impl Sync for HeapObject {}
