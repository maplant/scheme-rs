use scheme_rs::{
    env::TopLevelEnvironment,
    gc::Mutator,
    proc::{Call, RootedProcedure},
    runtime::Runtime,
    value::Expect1,
};

use criterion::*;
use scheme_rs_macros::{maybe_async, maybe_await};

#[maybe_async]
fn yin_yang_fn(m: &mut Mutator) -> RootedProcedure {
    let repl = TopLevelEnvironment::new_repl();
    let run = maybe_await!(repl.eval(
        m,
        true,
        "
        (import (benches yin-yang))
        run
        "
    ))
    .unwrap()
    .expect1()
    .unwrap();
    m.enter(|scope| RootedProcedure::new(scope, run.read(scope).try_into().unwrap()))
}

#[cfg(not(feature = "async"))]
fn yin_yang_benchmark(c: &mut Criterion) {
    // Set up and compile the closure
    let m = &mut Runtime::handle().mutator();
    let proc = yin_yang_fn(m);

    c.bench_function("yin_yang", |b| b.iter(|| m.call(&proc, &[])));
}

#[cfg(feature = "async")]
fn yin_yang_benchmark(c: &mut Criterion) {
    use std::sync::Arc;
    use tokio::sync::Mutex;

    // Set up and compile the closure
    let runtime = tokio::runtime::Runtime::new().unwrap();
    let mut m = Runtime::handle().mutator();
    let proc = runtime.block_on(yin_yang_fn(&mut m));
    let m = Arc::new(Mutex::new(m));

    c.bench_function("yin_yang", |b| {
        b.to_async(&runtime).iter(|| {
            let val = proc.clone();
            let m = m.clone();
            async move { m.lock().await.call(&val, &[]).await }
        })
    });
}

criterion_group!(benches, yin_yang_benchmark);
criterion_main!(benches);
