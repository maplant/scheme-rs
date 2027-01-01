use scheme_rs::{
    gc::{Gc, budget, set_heap_size},
    runtime::Runtime,
};

const PAGE_SIZE: usize = 32 * 1024;

#[test]
fn set_heap_size_applies_before_first_use_and_fails_after() {
    set_heap_size(1024 * PAGE_SIZE).unwrap();
    Runtime::handle().mutator().enter(|scope| {
        let _ = Gc::new(scope, 0u64);
    });
    assert_eq!(budget(), 1024 * PAGE_SIZE);
    assert!(set_heap_size(2048 * PAGE_SIZE).is_err());
}
