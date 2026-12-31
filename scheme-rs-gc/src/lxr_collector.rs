use std::{alloc::Layout, sync::atomic::Ordering};

use rustc_hash::FxHashSet;

use crate::{
    ALLOC_GRANULE, Arena, Collector, HeapObject, ObjectHeader, Stopped, Sweeper, VTable,
    barrier_log::LogEntry,
    collector::INVALID_VTABLE,
    heap_object::header_pad,
    page::{
        PAGE_SIZE, SmallPagePtr, clear_log_bit, clear_log_bits, is_large, page_header_ptr,
        rc_clear, rc_dec, rc_inc, rc_is_zero, trace_visit,
    },
    safepoint::for_each_mutator,
    stop_the_world,
};

const TRIGGER_DISTANCE_BYTES: usize = 4 << 20;
const MIN_TRACE_GROWTH_BYTES: usize = 32 << 20;

pub struct LxrCollector {
    arena: &'static Arena<LxrHeader>,
    prev_roots: Vec<HeapObject>,
    last_trace_used: usize,
}

#[repr(C)]
pub struct LxrHeader {
    size: u32,
    align: u32,
    pub(crate) vtable: &'static VTable,
}

const _: () = assert!(size_of::<LxrHeader>() == 16);

unsafe impl ObjectHeader for LxrHeader {
    fn layout(&self) -> Layout {
        unsafe { Layout::from_size_align_unchecked(self.size as usize, self.align as usize) }
    }

    fn header_pad(&self) -> usize {
        header_pad(self.align as usize)
    }
}

impl LxrHeader {
    pub(crate) fn new(layout: Layout) -> Self {
        LxrHeader {
            size: u32::try_from(layout.size()).expect("object size exceeds u32::MAX"),
            align: u32::try_from(layout.align()).expect("object align exceeds u32::MAX"),
            vtable: &INVALID_VTABLE,
        }
    }
}

unsafe fn visit_children(obj: HeapObject, f: &mut dyn FnMut(HeapObject)) {
    unsafe { (obj.header().vtable.visit_children)(obj.data(), f) }
}

unsafe fn finalize_unchecked(obj: HeapObject) {
    let vtable = unsafe { obj.header().vtable };
    debug_assert!(!std::ptr::eq(vtable, &INVALID_VTABLE));

    unsafe { (vtable.finalize)(obj.data_mut()) };
}

unsafe fn finalize(obj: HeapObject) {
    if unsafe { obj.needs_finalize() } {
        unsafe { finalize_unchecked(obj) };
    }
}

#[derive(Default)]
struct PauseWork {
    curr_roots: Vec<HeapObject>,
    inc_work: Vec<HeapObject>,
    dec_queue: Vec<HeapObject>,
    finalizers: Vec<HeapObject>,
    new_large: Vec<HeapObject>,
    mutators_with_finalizers: usize,
}

impl PauseWork {
    fn inc_root(&mut self, obj: HeapObject) {
        self.inc(obj);
        self.curr_roots.push(obj);
    }

    fn inc(&mut self, obj: HeapObject) {
        let ptr = obj.as_raw();
        if !unsafe { rc_inc(ptr) } {
            return;
        }

        let header = unsafe { obj.header() };
        let layout = header.layout();
        let size_from_header = layout.size() - header.header_pad();
        unsafe { clear_log_bits(ptr, size_from_header) };
        if !is_large(layout) {
            let page = unsafe { SmallPagePtr::from_header(page_header_ptr(ptr)) };
            unsafe { page.mark_continuation_lines(ptr, size_from_header.max(ALLOC_GRANULE)) };
        }

        self.inc_work.push(obj);
    }
}

impl Collector for LxrCollector {
    type Header = LxrHeader;

    fn new(arena: &'static Arena<LxrHeader>) -> Self {
        LxrCollector {
            arena,
            prev_roots: Vec::new(),
            last_trace_used: 0,
        }
    }

    /// Fixed 4 MiB allocation distance (clamped to half the remaining headroom
    /// in `Arena::set_trigger`). Keeps pauses sub-millisecond and peak
    /// footprint well below a budget-proportional trigger.
    fn trigger_distance(_arena: &Arena<LxrHeader>) -> usize {
        TRIGGER_DISTANCE_BYTES
    }

    fn collect(&mut self) {
        let with_backup_trace =
            self.arena.used.load(Ordering::Relaxed) >= self.backup_trace_threshold();
        self.collect_pause(with_backup_trace);
    }

    fn collect_full(&mut self) {
        self.collect_pause(true);
    }

    // Leaks what is still alive until arenas can be dropped cleanly.
    fn shutdown(&mut self) {}
}

impl LxrCollector {
    fn backup_trace_threshold(&self) -> usize {
        let budget = self.arena.budget();
        let headroom = budget.saturating_sub(self.last_trace_used);
        let growth = (budget / 4)
            .max(MIN_TRACE_GROWTH_BYTES)
            .min(headroom / 2)
            .max(PAGE_SIZE);

        self.last_trace_used.saturating_add(growth)
    }

    fn collect_pause(&mut self, with_backup_trace: bool) {
        let stopped = stop_the_world();
        let mut sweeper = self.arena.sweeper();
        let mut pause = PauseWork::default();

        unsafe { self.arena.for_each_root(&mut |obj| pause.inc_root(obj)) };
        self.drain_mutators(&stopped, with_backup_trace, &mut pause);

        while let Some(obj) = pause.inc_work.pop() {
            unsafe { visit_children(obj, &mut |child| pause.inc(child)) };
        }

        // Finalize dead new objects and free dead new large objects before
        // decrementing old edges (or tracing), so an object that survives step 1
        // and dies in step 4 is finalized once. Within one mutator, reverse
        // log order finalizes dependents first; across mutators, use DFS.
        let dead_new = pause
            .finalizers
            .into_iter()
            .rev()
            .filter(|&obj| unsafe { rc_is_zero(obj.as_raw()) });
        if pause.mutators_with_finalizers <= 1 {
            for obj in dead_new {
                unsafe { finalize_unchecked(obj) };
            }
        } else {
            finalize_in_order(dead_new.collect());
        }

        for obj in pause.new_large {
            let ptr = obj.as_raw();
            if unsafe { rc_is_zero(ptr) } {
                // `sweeper.free` reads only `header.layout`, so an object that
                // panicked during init (still `INVALID_VTABLE`) is freed safely.
                unsafe { sweeper.free(ptr) };
            }
        }

        if with_backup_trace {
            self.prev_roots.clear();
            self.backup_trace(&pause.curr_roots, &mut sweeper);
        } else {
            pause.dec_queue.append(&mut self.prev_roots);
            cascade_dec(&mut pause.dec_queue, &mut sweeper);
        }

        sweeper.sweep();

        let used_after = self.arena.used.load(Ordering::Relaxed);
        self.last_trace_used = if with_backup_trace {
            used_after
        } else {
            self.last_trace_used.min(used_after)
        };
        self.prev_roots = pause.curr_roots;
    }

    fn backup_trace(&self, curr_roots: &[HeapObject], sweeper: &mut Sweeper<'_, LxrHeader>) {
        let mut work = Vec::new();
        for &obj in curr_roots {
            trace_edge(obj, &mut work);
        }
        while let Some(obj) = work.pop() {
            unsafe { visit_children(obj, &mut |child| trace_edge(child, &mut work)) };
        }

        let mut dead_small = Vec::new();
        self.arena.for_each_occupied_small(|page| {
            unsafe { page.sweep_marks(|ptr| dead_small.push(ptr)) };
        });

        let mut dead_large = Vec::new();
        self.arena.for_each_large_page(|page| {
            if let Some(ptr) = unsafe { page.sweep_mark() } {
                dead_large.push(ptr);
            }
        });

        let finalizable: Vec<HeapObject> = dead_small
            .iter()
            .chain(&dead_large)
            .map(|&ptr| unsafe { HeapObject::from_raw(ptr) })
            .filter(|obj| unsafe { obj.needs_finalize() })
            .collect();
        finalize_in_order(finalizable);

        for ptr in dead_small.into_iter().chain(dead_large) {
            unsafe {
                rc_clear(ptr);
                sweeper.free(ptr);
            }
        }
    }

    fn drain_mutators(&self, stopped: &Stopped, full: bool, pause: &mut PauseWork) {
        for_each_mutator(stopped, self.arena, |m| {
            unsafe { m.waiting.visit(&mut |obj| pause.inc_root(obj)) };

            for entry in unsafe { m.log.drain_log_entries() } {
                let LogEntry {
                    host,
                    slot_addr,
                    read_current,
                    old,
                } = entry;

                if let Some(new) = unsafe { read_current(slot_addr) } {
                    pause.inc(new);
                }
                unsafe { clear_log_bit(host.as_raw(), slot_addr) };
                if !full {
                    pause.dec_queue.extend(old);
                }
            }

            let before = pause.finalizers.len();
            pause.finalizers.extend(unsafe { m.log.drain_finalizers() });
            if pause.finalizers.len() != before {
                pause.mutators_with_finalizers += 1;
            }
            pause.new_large.extend(unsafe { m.log.drain_large() });
        });
    }
}

fn trace_edge(obj: HeapObject, work: &mut Vec<HeapObject>) {
    if unsafe { trace_visit(obj.as_raw()) } {
        work.push(obj);
    }
}

/// Finalizes unreachable objects in iterative reverse-postorder DFS so parents
/// finalize before acyclic dead children without risking stack overflow.
fn finalize_in_order(finalizable: Vec<HeapObject>) {
    if finalizable.is_empty() {
        return;
    }
    if finalizable.len() == 1 {
        unsafe { finalize_unchecked(finalizable[0]) };
        return;
    }

    let dead_set: FxHashSet<HeapObject> = finalizable.iter().copied().collect();
    let mut visited = FxHashSet::with_capacity_and_hasher(dead_set.len(), Default::default());
    let mut stack = Vec::new();
    let mut postorder = Vec::with_capacity(dead_set.len());

    for start in finalizable {
        if visited.contains(&start) {
            continue;
        }

        stack.push((start, false));
        while let Some((obj, expanded)) = stack.pop() {
            if expanded {
                postorder.push(obj);
                continue;
            }
            if !visited.insert(obj) {
                continue;
            }

            stack.push((obj, true));
            unsafe {
                visit_children(obj, &mut |child| {
                    if dead_set.contains(&child) && !visited.contains(&child) {
                        stack.push((child, false));
                    }
                });
            }
        }
    }

    for obj in postorder.into_iter().rev() {
        unsafe { finalize_unchecked(obj) };
    }
}

fn cascade_dec(dec_queue: &mut Vec<HeapObject>, sweeper: &mut Sweeper<'_, LxrHeader>) {
    while let Some(obj) = dec_queue.pop() {
        if unsafe { rc_dec(obj.as_raw()) } {
            unsafe {
                visit_children(obj, &mut |child| dec_queue.push(child));
                finalize(obj);
                sweeper.free(obj.as_raw());
            }
        }
    }
}
