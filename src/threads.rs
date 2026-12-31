//! Threading primitives

use std::{
    sync::OnceLock,
    thread::{self, ThreadId},
    time::Duration,
};

use parking_lot::Mutex;

use crate::{
    exceptions::Exception,
    gc::Trace,
    proc::{Application, Args, ContBarrier, Procedure},
    records::{Embeddable, Embedded},
    registry::define,
    value::Value,
};

type ThreadResult = Result<Vec<Value>, Exception>;

#[derive(Trace, Embeddable)]
#[scheme(name = "%join-handle", sealed = true, opaque = true)]
pub struct JoinHandle {
    #[trace(skip)]
    id: ThreadId,
    /// `None` after the first join.
    #[trace(skip)]
    thread: Mutex<Option<thread::JoinHandle<ThreadResult>>>,
    result: OnceLock<ThreadResult>,
}

impl JoinHandle {
    fn new(thread: thread::JoinHandle<ThreadResult>) -> Self {
        Self {
            id: thread.thread().id(),
            thread: Mutex::new(Some(thread)),
            result: OnceLock::new(),
        }
    }

    /// Waits for the thread to end.
    fn results(&self) -> ThreadResult {
        self.result
            .get_or_init(|| {
                let thread = self.thread.lock().take().unwrap();
                thread
                    .join()
                    .unwrap_or_else(|_| Err(Exception::error("the thread panicked")))
            })
            .clone()
    }
}

#[define(name = "spawn", lib = "(threads (1))")]
pub fn spawn(thunk: Procedure) -> JoinHandle {
    JoinHandle::new(thread::spawn(move || {
        #[cfg(not(feature = "async"))]
        let results = thunk.call(&[], &mut ContBarrier::new());
        #[cfg(feature = "async")]
        let results = thunk.call_sync(&[], &mut ContBarrier::new());
        results
    }))
}

#[define(name = "join", lib = "(threads (1))")]
pub fn join(
    handle: Embedded<JoinHandle>,
    barrier: &mut ContBarrier,
) -> Result<Application, Exception> {
    let curr_id = thread::current().id();
    if curr_id == handle.id {
        Err(Exception::error(format!(
            "thread {curr_id:?} attempted to join itself"
        )))
    } else {
        Ok(barrier.call_cont(Args::pack(handle.results()?)))
    }
}

#[define(name = "sleep", lib = "(threads (1))")]
pub fn sleep(ms: u64) -> Result<(), Exception> {
    thread::sleep(Duration::from_millis(ms));
    Ok(())
}

#[define(name = "join-handle?", lib = "(threads (1))")]
pub fn join_handle_pred(obj: Value) -> bool {
    obj.is_a::<Embedded<JoinHandle>>()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn joining_a_thread_that_panicked_is_an_error() {
        let handle = JoinHandle::new(thread::spawn(|| panic!("expected by the test")));
        assert!(handle.results().is_err());
        assert!(handle.results().is_err());
    }
}
