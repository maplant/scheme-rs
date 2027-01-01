//! Threading primitives

use std::{
    sync::{
        Arc, OnceLock,
        mpsc::{Receiver, sync_channel},
    },
    thread::{self, ThreadId},
    time::Duration,
};

use parking_lot::Mutex;

#[cfg(feature = "async")]
use tokio::runtime::{Builder, Handle, RuntimeFlavor};

use crate::{
    exceptions::Exception,
    gc::{GcScope, Mutator, Rooted, RootedType, RootedValue, Trace, heap},
    proc::{BridgePtr, Call, Known, Procedure, RootedProcedure, apply_outside},
    records::{Embeddable, Embedded},
    registry::define,
    value::Value,
};

#[derive(Trace, Embeddable)]
#[scheme(name = "%join-handle", sealed = true, opaque = true)]
pub struct JoinHandle {
    #[trace(skip)]
    thread: Arc<SpawnedThread>,
}

impl RootedType for JoinHandle {
    type Scoped<'gc> = Embedded<'gc, JoinHandle>;
}

/// Not the handle of the thread: that keeps the stack of a finished thread.
struct SpawnedThread {
    id: ThreadId,
    receiver: Mutex<Receiver<ThreadResult>>,
    result: OnceLock<ThreadResult>,
}

type ThreadResult = Result<Vec<RootedValue>, Exception>;

impl JoinHandle {
    fn spawn(run: impl FnOnce() -> ThreadResult + Send + 'static) -> Self {
        let (sender, receiver) = sync_channel(1);
        let thread = thread::spawn(move || sender.send(run()));
        Self {
            thread: Arc::new(SpawnedThread {
                id: thread.thread().id(),
                receiver: Mutex::new(receiver),
                result: OnceLock::new(),
            }),
        }
    }
}

impl SpawnedThread {
    /// Waits for the result. The caller must be outside of a scope.
    fn results(&self, _: &Mutator) -> ThreadResult {
        let receive = || {
            self.receiver
                .lock()
                .recv()
                .unwrap_or_else(|_| Err(Exception::error("the thread panicked")))
        };
        self.result.get_or_init(receive).clone()
    }
}

#[define(name = "spawn", lib = "(threads (1))")]
pub fn spawn<'gc>(scope: &GcScope<'gc>, thunk: Procedure<'gc>) -> JoinHandle {
    let thunk = RootedProcedure::new(scope, thunk);
    #[cfg(feature = "async")]
    let handle = Handle::try_current()
        .ok()
        .filter(|h| h.runtime_flavor() == RuntimeFlavor::MultiThread);
    JoinHandle::spawn(move || {
        let mut m = heap().mutator();
        #[cfg(not(feature = "async"))]
        let results = m.call(&thunk, &[]);
        #[cfg(feature = "async")]
        let results = match handle {
            Some(handle) => handle.block_on(m.call(&thunk, &[])),
            None => Builder::new_current_thread()
                .enable_all()
                .build()
                .unwrap()
                .block_on(m.call(&thunk, &[])),
        };
        results
    })
}

#[define(name = "join", lib = "(threads (1))")]
pub fn join(m: &mut Mutator, handle: Rooted<JoinHandle>) -> Result<Vec<RootedValue>, Exception> {
    let thread = m.enter(|scope| handle.read(scope).thread.clone());
    let curr_id = thread::current().id();
    if curr_id == thread.id {
        Err(Exception::error(format!(
            "thread {curr_id:?} attempted to join itself"
        )))
    } else {
        thread.results(m)
    }
}

#[define(name = "sleep", lib = "(threads (1))")]
pub fn sleep<'gc>(scope: &GcScope<'gc>, ms: u64) -> Result<Known<'gc, ()>, Exception> {
    let ms = Value::new(scope, ms);
    Ok(Known::Slow(apply_outside(
        scope,
        sleep_outside as BridgePtr,
        ms,
        [],
    )))
}

#[define]
fn sleep_outside(_m: &mut Mutator, #[env] ms: u64) {
    thread::sleep(Duration::from_millis(ms));
}

#[define(name = "join-handle?", lib = "(threads (1))")]
pub fn join_handle_pred(obj: Value) -> bool {
    obj.is_a::<Embedded<JoinHandle>>()
}

#[cfg(all(test, not(feature = "async")))]
mod tests {
    use super::*;
    use crate::runtime::Runtime;
    use crate::{ast::ImportPolicy, env::TopLevelEnvironment, gc::assert_rooted};

    #[test]
    fn results_of_a_thread_are_roots() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs) (threads (1))) (spawn (lambda () (list 1 2)))";
        let handle = env.eval(m, ImportPolicy::Allow, code).unwrap();
        let thread = m.enter(|scope| {
            let handle: Embedded<JoinHandle> = handle[0].read(scope).try_into().unwrap();
            handle.thread.clone()
        });
        let result = thread.results(m).unwrap().remove(0);
        m.enter(|scope| {
            let value = result.read(scope);
            drop(result);
            assert_rooted(scope, "the result of a thread", value);
        })
    }

    #[test]
    fn joining_a_thread_that_panicked_is_an_error() {
        let m = &Runtime::handle().mutator();
        let handle = JoinHandle::spawn(|| panic!("expected by the test"));
        assert!(handle.thread.results(m).is_err());
        assert!(handle.thread.results(m).is_err());
    }
}
