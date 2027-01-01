use std::sync::Arc;

use futures::{
    FutureExt,
    future::{BoxFuture, Shared},
};
use scheme_rs_macros::define;

use tokio::{
    net::{TcpListener, TcpStream},
    sync::Mutex,
    time::{Duration, sleep},
};

use crate::{
    exceptions::Exception,
    gc::{GcScope, Mutator, Rooted, RootedType, RootedValue},
    ports::{BufferMode, Port, RootedPort},
    proc::{Call, Procedure, RootedProcedure},
    records::{Embeddable, Embedded, RecordTypeDescriptor, rtd},
    runtime::Runtime,
    strings::SchemeString,
};

type Future = Shared<BoxFuture<'static, Result<Arc<Vec<RootedValue>>, Exception>>>;

impl RootedType for Future {
    type Scoped<'gc> = Embedded<'gc, Future>;
}

unsafe impl Embeddable for Future {
    type Scoped<'gc> = Self;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(
            scope,
            ty: Future,
            name: "future",
            opaque: true,
            sealed: true,
        )
    }
}

async fn call_thunk(thunk: RootedProcedure) -> Result<Arc<Vec<RootedValue>>, Exception> {
    let mut m = Runtime::handle().mutator();
    let results = m.call(&thunk, &[]).await?;
    Ok(Arc::new(results))
}

#[define(name = "future", lib = "(async)")]
pub fn make_future<'gc>(scope: &GcScope<'gc>, proc: Procedure<'gc>) -> Future {
    call_thunk(RootedProcedure::new(scope, proc))
        .boxed()
        .shared()
}

#[define(name = "spawn", lib = "(async)")]
pub fn spawn<'gc>(scope: &GcScope<'gc>, task: Procedure<'gc>) -> Future {
    let task = tokio::task::spawn(call_thunk(RootedProcedure::new(scope, task)));
    async move {
        task.await
            .map_err(|err| Exception::error(format!("spawned task failed: {err}")))?
    }
    .boxed()
    .shared()
}

#[define(name = "await", lib = "(async)")]
pub async fn await_future(
    m: &mut Mutator,
    future: Rooted<Future>,
) -> Result<Vec<RootedValue>, Exception> {
    let fut = m.enter(|scope| future.read(scope).as_ref().clone());
    let results = fut.await?;
    Ok((*results).clone())
}

impl RootedType for Arc<TcpListener> {
    type Scoped<'gc> = Embedded<'gc, Arc<TcpListener>>;
}

unsafe impl Embeddable for Arc<TcpListener> {
    type Scoped<'gc> = Self;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(
            scope,
            ty: Arc<TcpListener>,
            name: "tcp-listener",
            opaque: true,
            sealed: true,
        )
    }
}

#[define(name = "bind-tcp", lib = "(async)")]
pub async fn bind_tcp(m: &mut Mutator, addr: RootedValue) -> Result<Arc<TcpListener>, Exception> {
    let addr = m.enter(|scope| {
        Ok::<_, Exception>(
            addr.read(scope)
                .try_to::<SchemeString>()?
                .as_str()
                .to_owned(),
        )
    })?;
    let listener = TcpListener::bind(&addr)
        .await
        .map_err(|e| Exception::error(format!("failed to bind to address: {e}")))?;
    Ok(Arc::new(listener))
}

unsafe impl Embeddable for Arc<Mutex<TcpStream>> {
    type Scoped<'gc> = Self;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd!(
            scope,
            ty: Arc<Mutex<TcpStream>>,
            name: "socket",
            opaque: true,
            sealed: true,
        )
    }
}

#[define(name = "accept", lib = "(async)")]
pub async fn accept(
    m: &mut Mutator,
    listener: Rooted<Arc<TcpListener>>,
) -> Result<(RootedPort, String), Exception> {
    let listener = m.enter(|scope| listener.read(scope).as_ref().clone());
    let (socket, addr) = listener
        .accept()
        .await
        .map_err(|e| Exception::error(format!("could not accept client: {e}")))?;
    let addr = addr.to_string();
    let port = m.enter(|scope| {
        RootedPort::new(
            scope,
            Port::new(scope, addr.clone(), socket, BufferMode::Block, None),
        )
    });
    Ok((port, addr))
}

#[define(name = "sleep", lib = "(async)")]
pub async fn sleep_ms(ms: u64) -> Result<(), Exception> {
    sleep(Duration::from_millis(ms)).await;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ast::ImportPolicy, env::TopLevelEnvironment, gc::assert_rooted};

    #[tokio::test]
    async fn results_of_a_future_are_roots() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        for constructor in ["future", "spawn"] {
            let code = format!("(import (rnrs) (async)) ({constructor} (lambda () (list 1 2)))");
            let future = env.eval(m, ImportPolicy::Allow, &code).await.unwrap();
            let fut = m.enter(|scope| {
                let future: Embedded<Future> = future[0].read(scope).try_to().unwrap();
                future.as_ref().clone()
            });
            let results = fut.await.unwrap();
            m.enter(|scope| assert_rooted(scope, "the result of a future", results[0].read(scope)));

            let code = format!("(await ({constructor} (lambda () (+ 1 2))))");
            let awaited = env.eval(m, ImportPolicy::Allow, &code).await.unwrap();
            m.enter(|scope| assert_eq!(i64::try_from(awaited[0].read(scope)).unwrap(), 3));
        }
    }
}
