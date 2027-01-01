mod lxr_stress {
    use core::alloc::Layout;
    use std::{
        mem::DropGuard,
        slice,
        sync::atomic::{AtomicBool, Ordering},
        thread,
    };

    use scheme_rs_gc::{
        Arena, DefaultCollector, GcScope, HeapObject, HeapSlot, LOS_MAX_SIZE, LxrCollector,
        SlotValue, Trace, VTable, collect_garbage_in, start_collector,
    };

    #[derive(Clone, Copy)]
    struct Link(Option<HeapObject>);

    unsafe impl SlotValue<'_> for Link {
        fn to_raw(self) -> *mut () {
            self.0
                .map_or(std::ptr::null_mut(), |obj| obj.as_raw().as_ptr().cast())
        }

        unsafe fn from_raw(raw: *mut ()) -> Self {
            Self(std::ptr::NonNull::new(raw.cast()).map(|ptr| unsafe { HeapObject::from_raw(ptr) }))
        }

        fn object_of_raw(raw: *mut ()) -> Option<HeapObject> {
            std::ptr::NonNull::new(raw.cast()).map(|ptr| unsafe { HeapObject::from_raw(ptr) })
        }
    }

    #[repr(C)]
    struct Blob {
        next: HeapSlot<Link>,
        fill: u8,
        len: usize,
    }

    const BLOB_VTABLE: &VTable = &VTable {
        needs_finalize: || false,
        visit_children: |data, visitor| unsafe {
            if let Some(next) = (*data.cast::<Blob>()).next.get().0 {
                visitor(next);
            }
        },
        finalize: |_| unreachable!("needs_finalize is false"),
    };

    fn alloc_blob(scope: &GcScope<'_>, payload_len: usize, fill: u8) -> HeapObject {
        let layout = Layout::new::<Blob>()
            .extend(Layout::array::<u8>(payload_len).unwrap())
            .unwrap()
            .0
            .pad_to_align();
        unsafe {
            HeapObject::alloc_init(scope, layout, BLOB_VTABLE, |ptr| {
                ptr.cast::<Blob>().write(Blob {
                    next: HeapSlot::new(Link(None)),
                    fill,
                    len: payload_len,
                });
                ptr.byte_add(size_of::<Blob>())
                    .write_bytes(fill, payload_len);
            })
            .ok()
            .unwrap()
        }
    }

    fn verify_blob(obj: HeapObject) {
        unsafe {
            let blob = &*obj.data().cast::<Blob>();
            let bytes = slice::from_raw_parts(
                obj.data().cast::<u8>().byte_add(size_of::<Blob>()),
                blob.len,
            );
            assert!(
                bytes.iter().all(|&b| b == blob.fill),
                "blob {obj:?} was corrupted (expected 0x{:02x})",
                blob.fill
            );
        }
    }

    struct LocalRoots(Vec<HeapObject>);

    unsafe impl Trace for LocalRoots {
        unsafe fn visit_children(&self, visitor: &mut dyn FnMut(HeapObject)) {
            for &obj in &self.0 {
                visitor(obj);
            }
        }

        unsafe fn finalize(&mut self) {}
    }

    #[test]
    fn mutators_and_lxr_collector_under_churn() {
        const THREADS: usize = 4;
        const PER_THREAD: usize = 20_000;
        const MB_32: usize = 32 << 20;

        let heap: &'static Arena<_> = Box::leak(Box::new(Arena::new(MB_32).unwrap()));
        let _gc = start_collector::<DefaultCollector>(heap).unwrap();
        let done = AtomicBool::new(false);

        thread::scope(|s| {
            let collector = s.spawn(|| {
                while !done.load(Ordering::Relaxed) {
                    collect_garbage_in(heap);
                }
            });
            // Stop the collector thread even if a worker panics, so `thread::scope`
            // propagates the panic instead of hanging on `collector.join()`.
            let stop_collector = DropGuard::new((), |()| done.store(true, Ordering::Relaxed));
            let workers: Vec<_> = (0..THREADS)
                .map(|t| {
                    s.spawn(move || {
                        let mut m = heap.mutator();
                        let sizes = [0, 32, 200, 700, 3000, LOS_MAX_SIZE + 64];
                        m.enter(|scope| {
                            let mut held = LocalRoots(Vec::new());
                            for i in 0..PER_THREAD {
                                let fill = ((t * 31 + i) % 251) as u8;
                                let size = if i % 200 == 0 { sizes[5] } else { sizes[i % 5] };
                                let obj = alloc_blob(scope, size, fill);
                                if i % 5 == 0 {
                                    if let Some(&prev) = held.0.last() {
                                        unsafe {
                                            (*prev.data().cast::<Blob>()).next.set(
                                                scope,
                                                prev,
                                                Link(Some(obj)),
                                            );
                                        }
                                    }
                                    held.0.push(obj);
                                    if held.0.len() > 64 {
                                        let idx = i.wrapping_mul(2_654_435_761) % held.0.len();
                                        let removed = held.0.swap_remove(idx);
                                        verify_blob(removed);
                                    }
                                }
                                if i % 1000 == 0 {
                                    unsafe { scope.park(&held) };
                                }
                            }
                            unsafe { scope.outside(&held, |_| collect_garbage_in(heap)) };
                            for obj in held.0 {
                                verify_blob(obj);
                            }
                        });
                    })
                })
                .collect();
            for w in workers {
                w.join().unwrap();
            }
            drop(stop_collector);
            collector.join().unwrap();
        });
        let _: fn(&'static Arena<_>) -> LxrCollector =
            <LxrCollector as scheme_rs_gc::Collector>::new;
        collect_garbage_in(heap);
    }
}
