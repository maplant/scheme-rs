mod common;

use common::erase;
use std::{
    mem::swap,
    panic::{AssertUnwindSafe, catch_unwind},
    ptr,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering},
        mpsc::channel,
    },
    thread::{scope, sleep, spawn, yield_now},
    time::{Duration, Instant},
};

use parking_lot::Mutex;
use scheme_rs_gc::{
    Arena, GcScope, Header, HeapArray, HeapSlot, Mutator, PAGE_SIZE, RootTable, collect_garbage_in,
    current_scope, should_park, stop_the_world,
};

// Tests run serially so stops do not interfere across tests.
static SERIAL: Mutex<()> = Mutex::new(());

fn test_arena() -> &'static Arena<Header> {
    Box::leak(Box::new(Arena::new(64 * PAGE_SIZE).unwrap()))
}

fn mutator() -> Mutator {
    test_arena().mutator()
}

fn allocate_and_write(scope: &GcScope<'_>, n: usize) {
    let old = HeapArray::from_iter(scope, [0]).unwrap();
    let new = HeapArray::from_iter(scope, [n]).unwrap();
    let slot = unsafe { HeapSlot::new(old) };
    let parent = HeapArray::from_iter(scope, [slot]).unwrap();
    parent[0].set(scope, parent.object(), new);
    assert_eq!(parent[0].get()[0], n);
}

fn wait_until(done: impl Fn() -> bool) {
    while !done() {
        yield_now();
    }
}

fn panics(op: impl FnOnce()) -> bool {
    catch_unwind(AssertUnwindSafe(op)).is_err()
}

#[test]
fn a_stop_waits_for_both_mutators_and_both_resume() {
    let _serial = SERIAL.lock();
    let heap = test_arena();
    let inside = AtomicUsize::new(0);
    let release = [AtomicBool::new(false), AtomicBool::new(false)];
    let rounds = [AtomicU64::new(0), AtomicU64::new(0)];
    let done = AtomicBool::new(false);
    let (stopped, resume) = (AtomicBool::new(false), AtomicBool::new(false));

    let (waited_for_both, waited_for_second, halted) = scope(|s| {
        for (release, rounds) in release.iter().zip(&rounds) {
            let (inside, done) = (&inside, &done);
            s.spawn(move || {
                let mut m = heap.mutator();
                m.enter(|scope| {
                    inside.fetch_add(1, Ordering::Relaxed);
                    while !release.load(Ordering::Relaxed) {
                        allocate_and_write(scope, 1);
                        sleep(Duration::from_millis(1));
                    }
                });
                while !done.load(Ordering::Relaxed) {
                    m.enter(|scope| allocate_and_write(scope, 2));
                    rounds.fetch_add(1, Ordering::Relaxed);
                    sleep(Duration::from_millis(1));
                }
            });
        }
        wait_until(|| inside.load(Ordering::Relaxed) == 2);

        s.spawn(|| {
            let _stop = stop_the_world();
            stopped.store(true, Ordering::Relaxed);
            wait_until(|| resume.load(Ordering::Relaxed));
        });
        wait_until(should_park);
        sleep(Duration::from_millis(50));
        let waited_for_both = !stopped.load(Ordering::Relaxed);
        release[0].store(true, Ordering::Relaxed);
        sleep(Duration::from_millis(50));
        let waited_for_second = !stopped.load(Ordering::Relaxed);
        release[1].store(true, Ordering::Relaxed);
        wait_until(|| stopped.load(Ordering::Relaxed));

        let count = || rounds.each_ref().map(|r| r.load(Ordering::Relaxed));
        let before = count();
        sleep(Duration::from_millis(50));
        let halted = count() == before;
        resume.store(true, Ordering::Relaxed);
        wait_until(|| {
            count()
                .iter()
                .zip(before)
                .all(|(now, before)| *now > before)
        });
        done.store(true, Ordering::Relaxed);
        (waited_for_both, waited_for_second, halted)
    });
    assert!(waited_for_both);
    assert!(waited_for_second);
    assert!(halted);
}

#[test]
fn no_scope_runs_during_any_of_several_stops() {
    let _serial = SERIAL.lock();
    let heap = test_arena();
    let inside = AtomicUsize::new(0);
    let done = AtomicBool::new(false);

    scope(|s| {
        for _ in 0..4 {
            s.spawn(|| {
                let mut m = heap.mutator();
                while !done.load(Ordering::Relaxed) {
                    m.enter(|_| {
                        inside.fetch_add(1, Ordering::Relaxed);
                        yield_now();
                        inside.fetch_sub(1, Ordering::Relaxed);
                    });
                }
            });
        }
        let stoppers: Vec<_> = (0..2)
            .map(|_| {
                s.spawn(|| {
                    (0..500).all(|_| {
                        let _stop = stop_the_world();
                        (0..20).all(|_| {
                            yield_now();
                            inside.load(Ordering::Relaxed) == 0
                        })
                    })
                })
            })
            .collect();
        let quiet: Vec<_> = stoppers.into_iter().map(|t| t.join().unwrap()).collect();
        done.store(true, Ordering::Relaxed);
        assert_eq!(quiet, [true, true]);
    });
}

#[test]
fn enter_park_and_panic_respect_stops() {
    let _serial = SERIAL.lock();

    let mut m = mutator();
    m.enter(|_| ());
    let start = Instant::now();
    let stop = stop_the_world();
    assert!(start.elapsed() < Duration::from_millis(200));
    drop(stop);

    let ops: [fn(&mut Mutator); 2] = [|m| m.enter(|_| ()), Mutator::park];
    for op in ops {
        let back = Arc::new(AtomicBool::new(false));
        let b = back.clone();
        let stop = stop_the_world();
        let t = spawn(move || {
            op(&mut mutator());
            b.store(true, Ordering::Relaxed);
        });
        sleep(Duration::from_millis(50));
        assert!(!back.load(Ordering::Relaxed));
        drop(stop);
        t.join().unwrap();
        assert!(back.load(Ordering::Relaxed));
    }

    let (unwind_tx, unwind) = channel();
    let (done_tx, done) = channel::<()>();
    let t = spawn(move || {
        let mut m = mutator();
        assert!(panics(|| m.enter(|_| panic!("panic!"))));
        unwind_tx.send(()).unwrap();
        done.recv().unwrap();
        m.enter(|_| ());
    });
    unwind.recv().unwrap();
    let start = Instant::now();
    let stop = stop_the_world();
    assert!(start.elapsed() < Duration::from_millis(200));
    drop(stop);
    done_tx.send(()).unwrap();
    t.join().unwrap();
}

#[test]
fn a_thread_is_in_at_most_one_scope() {
    let _serial = SERIAL.lock();
    let heap = test_arena();
    let (mut a, mut b) = (heap.mutator(), heap.mutator());
    a.enter(|_| {
        // Twice: a refused entry leaves the thread in its scope.
        for _ in 0..2 {
            assert!(panics(|| b.enter(|_| ())));
            assert!(panics(|| b.park()));
            assert!(panics(|| drop(stop_the_world())));
            assert!(panics(|| collect_garbage_in(heap)));
        }
    });
    assert!(panics(|| a.enter(|_| panic!("panic!"))));
    b.enter(|_| ());
    b.park();
    collect_garbage_in(heap);
    drop(stop_the_world());
}

#[test]
fn a_thread_that_holds_a_stop_cannot_wait_for_it() {
    let _serial = SERIAL.lock();
    let (refused_tx, refused) = channel();
    spawn(move || {
        let heap = test_arena();
        let mut m = heap.mutator();
        let stop = stop_the_world();
        let refused = [
            panics(|| m.enter(|_| ())),
            panics(|| m.park()),
            panics(|| drop(stop_the_world())),
            panics(|| collect_garbage_in(heap)),
        ];
        drop(stop);
        m.enter(|_| ());
        drop(stop_the_world());
        refused_tx.send(refused).unwrap();
    });
    let refused = refused
        .recv_timeout(Duration::from_secs(5))
        .expect("the thread waits for its own stop");
    assert_eq!(refused, [true; 4]);
}

#[test]
fn park_and_outside_return_wait_for_a_stop() {
    let _serial = SERIAL.lock();

    let mut m = mutator();
    let (entered_tx, entered) = channel();
    let resumed = AtomicBool::new(false);
    scope(|s| {
        s.spawn(|| {
            m.enter(|scope| {
                unsafe { scope.park(&()) };
                entered_tx.send(()).unwrap();
                while !should_park() {}
                unsafe { scope.park(&()) };
                resumed.store(true, Ordering::Relaxed);
                allocate_and_write(scope, 1);
            })
        });
        entered.recv().unwrap();
        let stop = stop_the_world();
        sleep(Duration::from_millis(50));
        let waited = !resumed.load(Ordering::Relaxed);
        drop(stop);
        assert!(waited);
    });
    assert!(resumed.load(Ordering::Relaxed));

    let mut m = mutator();
    let (outside_tx, outside) = channel();
    let (leave, left) = channel();
    let returned = AtomicBool::new(false);
    scope(|s| {
        let returned = &returned;
        s.spawn(move || {
            m.enter(|scope| {
                unsafe {
                    scope.outside(&(), |_| {
                        outside_tx.send(()).unwrap();
                        left.recv().unwrap();
                    })
                };
                returned.store(true, Ordering::Relaxed);
            })
        });
        outside.recv().unwrap();
        let stop = stop_the_world();
        leave.send(()).unwrap();
        sleep(Duration::from_millis(50));
        let waited = !returned.load(Ordering::Relaxed);
        drop(stop);
        assert!(waited);
    });
    assert!(returned.load(Ordering::Relaxed));
}

#[test]
fn outside_scope_allows_stops_other_mutators_and_current_scope() {
    let _serial = SERIAL.lock();
    let heap = test_arena();
    let roots = RootTable::new();
    let is_in_scope = || {
        unsafe { current_scope() }.is_some_and(|scope| {
            allocate_and_write(&scope, 1);
            ptr::eq(scope.arena(), heap)
        })
    };

    assert!(!is_in_scope());
    heap.mutator().enter(|scope| {
        assert!(is_in_scope());
        let array = HeapArray::from_iter(scope, [7]).unwrap();
        let root = roots.root(scope, unsafe { erase(array) });
        let sum = unsafe {
            scope.outside(&(), |m| {
                assert!(!is_in_scope());
                drop(stop_the_world());
                m.enter(|scope| {
                    allocate_and_write(scope, 1);
                    root.read(scope)[0] + 1
                })
            })
        };
        assert_eq!(sum, array[0] + 1);
        assert!(is_in_scope());
    });
    assert!(!is_in_scope());

    for other in [heap, test_arena()] {
        let mut other = other.mutator();
        heap.mutator().enter(|scope| {
            unsafe { scope.outside(&(), |_| other.enter(|scope| allocate_and_write(scope, 1))) };
            assert!(panics(|| other.enter(|_| ())));
            assert!(panics(|| drop(stop_the_world())));
            allocate_and_write(scope, 2);
        });
        other.enter(|scope| allocate_and_write(scope, 3));
    }
    drop(stop_the_world());
}

#[test]
fn outside_scope_panic_and_wrong_heap_mutator() {
    let _serial = SERIAL.lock();
    let mut m = mutator();
    m.enter(|scope| {
        assert!(panics(|| unsafe {
            scope.outside(&(), |_| panic!("expected by the test"))
        }));
        assert!(panics(|| drop(stop_the_world())));
        allocate_and_write(scope, 1);
    });
    drop(stop_the_world());
    m.enter(|scope| allocate_and_write(scope, 2));

    let other: &'static Arena<Header> = Box::leak(Box::new(Arena::new(PAGE_SIZE).unwrap()));
    let mut other = other.mutator();
    test_arena().mutator().enter(|scope| {
        assert!(panics(|| unsafe {
            scope.outside(&(), |m| swap(m, &mut other))
        }));
    });
    drop(stop_the_world());
}

#[test]
fn many_entries_with_a_lock_that_a_scope_needs_end_soon() {
    let _serial = SERIAL.lock();
    let lock = Arc::new(Mutex::new(()));
    let (locked_tx, locked) = channel();
    let (enter_tx, enter) = channel();
    let holder = {
        let lock = lock.clone();
        spawn(move || {
            let mut m = mutator();
            let _held = lock.lock();
            locked_tx.send(()).unwrap();
            enter.recv().unwrap();
            for _ in 0..12 {
                m.enter(|_| ());
            }
        })
    };
    locked.recv().unwrap();

    let (ended_tx, ended) = channel();
    let wait = mutator().enter(|_| {
        spawn(move || {
            drop(stop_the_world());
            ended_tx.send(()).unwrap();
        });
        wait_until(should_park);
        let start = Instant::now();
        enter_tx.send(()).unwrap();
        lock.try_lock_for(Duration::from_secs(5))
            .map(|_| start.elapsed())
    });
    ended.recv_timeout(Duration::from_secs(5)).unwrap();
    holder.join().unwrap();
    // 4 s if the delay doubles at each entry.
    assert!(
        wait.is_some_and(|wait| wait < Duration::from_secs(2)),
        "{wait:?}"
    );
}

#[test]
fn stops_progress_with_out_of_step_and_short_scopes() {
    let _serial = SERIAL.lock();

    let done = Arc::new(AtomicBool::new(false));
    let threads: Vec<_> = [5000]
        .into_iter()
        .chain([900; 14])
        .map(|micros| {
            let done = done.clone();
            spawn(move || {
                let mut m = mutator();
                while !done.load(Ordering::Relaxed) {
                    m.enter(|_| sleep(Duration::from_micros(micros)));
                }
            })
        })
        .collect();
    let stops = Arc::new(AtomicU64::new(0));
    let stopper = {
        let (done, stops) = (done.clone(), stops.clone());
        spawn(move || {
            while !done.load(Ordering::Relaxed) {
                sleep(Duration::from_millis(1));
                drop(stop_the_world());
                stops.fetch_add(1, Ordering::Relaxed);
            }
        })
    };
    sleep(Duration::from_millis(400));
    let stops = stops.load(Ordering::Relaxed);
    done.store(true, Ordering::Relaxed);
    threads.into_iter().for_each(|t| t.join().unwrap());
    stopper.join().unwrap();
    assert!(stops > 5, "only {stops} stops");

    let done = Arc::new(AtomicBool::new(false));
    let scopes = Arc::new(AtomicU64::new(0));
    let threads: Vec<_> = (0..8)
        .map(|_| {
            let (done, scopes) = (done.clone(), scopes.clone());
            spawn(move || {
                let mut m = mutator();
                while !done.load(Ordering::Relaxed) {
                    m.enter(|_| scopes.fetch_add(1, Ordering::Relaxed));
                }
            })
        })
        .collect();
    let results: Vec<_> = (0..10)
        .map(|_| {
            sleep(Duration::from_millis(1));
            let start = Instant::now();
            let _stop = stop_the_world();
            let wait = start.elapsed();
            let before = scopes.load(Ordering::Relaxed);
            sleep(Duration::from_millis(10));
            (wait, scopes.load(Ordering::Relaxed) - before)
        })
        .collect();
    done.store(true, Ordering::Relaxed);
    threads.into_iter().for_each(|t| t.join().unwrap());
    assert!(
        results
            .iter()
            .all(|(wait, entered)| *wait < Duration::from_millis(200) && *entered == 0),
        "(wait, scopes during the stop): {results:?}"
    );
}
