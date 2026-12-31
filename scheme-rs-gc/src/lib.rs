//! Immix/LXR garbage-collected heap for scheme-rs.

pub mod legacy;

mod arena;
mod array;
mod barrier_log;
mod collector;
#[cfg(doctest)]
mod compile_fail;
mod cursor;
mod heap_object;
mod lxr_collector;
mod mutator;
mod page;
mod roots;
mod safepoint;
mod slot;
mod trace;

pub use allocator_api2::alloc::{AllocError, Allocator, Global};
pub use heap_object::{HEADER_SIZE, Header, HeapObject, VTable};
pub use lxr_collector::LxrCollector;
pub use trace::{GcOrTrace, Trace};

pub use slot::{HeapSlot, SlotValue, log_traced, needs_barrier};

#[cfg(feature = "barrier_count")]
pub use slot::barrier_count;

pub use arena::{Arena, ArenaStats, ObjectHeader, Sweeper};
pub use cursor::Cursor;
pub use mutator::{Brand, GcScope, Mutator, current_scope};
pub use page::{
    ALLOC_GRANULE, LINE_SIZE, LOS_MAX_SIZE, MAX_ALIGN, PAGE_SIZE, USABLE_LINES_PER_PAGE,
};
#[doc(hidden)]
pub use safepoint::assert_can_wait;
pub use safepoint::{Stopped, should_park, stop_the_world};

pub use roots::{Root, RootTable, RootedStatic, Roots};

pub use collector::{
    Collector, CollectorAlreadyRunning, CollectorHandle, DefaultCollector, collect_cycles_in,
    collect_garbage_in, on_collector_thread, start_collector,
};

pub use safepoint::safepoint_flag;

pub use array::HeapArray;
