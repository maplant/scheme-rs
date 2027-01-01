//! Scaffolding for R*RS specification tests

use scheme_rs::{exceptions::Exception, registry::define, value::Value};

#[define(name = "assert-equal?", lib = "(test)")]
fn test_assert<'gc>(arg1: Value<'gc>, arg2: Value<'gc>) -> Result<(), Exception> {
    if !arg1.equal(&arg2) {
        Err(Exception::error(format!(
            "assert-equal? failed: {arg1:?} != {arg2:?}"
        )))
    } else {
        Ok(())
    }
}

macro_rules! run_test {
    ($name:ident) => {
        #[scheme_rs_macros::maybe_async]
        #[cfg_attr(not(feature = "async"), test)]
        #[cfg_attr(feature = "async", tokio::test)]
        fn $name() {
            use scheme_rs::runtime::Runtime;
            use std::path::Path;

            let test_path = Path::new(concat!("tests/", stringify!($name), ".scm"));
            let rt = Runtime::handle();
            scheme_rs_macros::maybe_await!(rt.run_program(&mut rt.mutator(), test_path))
                .expect(&format!("Test {} failed", stringify!($name)));
        }
    };
}

pub(crate) use run_test;
