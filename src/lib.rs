#![doc = include_str!("docs.md")]

extern crate self as scheme_rs;

#[cfg(all(doctest, not(feature = "async")))]
#[doc = include_str!("../README.md")]
struct Readme;

pub(crate) mod ast;
pub mod atomic;
pub(crate) mod character;
pub(crate) mod cps;
pub(crate) mod enumerations;
pub mod env;
pub mod eval;
pub mod exceptions;
pub(crate) mod expand;
pub mod fmt;
pub mod gc;
pub mod hashtables;
pub mod keywords;
pub mod lists;
#[cfg(feature = "lsp")]
pub mod lsp;
pub mod num;
pub mod ports;
pub mod proc;
pub mod records;
pub mod registry;
pub mod runtime;
pub mod stack;
pub mod strings;
pub mod symbols;
pub mod syntax;
pub mod threads;
pub mod time;
pub mod value;
pub mod vectors;

use std::hash::Hasher;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

pub type Result<T> = std::result::Result<T, exceptions::Exception>;

/// Internal `Either` type
#[derive(Debug, Clone)]
enum Either<L, R> {
    Left(L),
    Right(R),
}

impl<L, R> Either<L, R> {
    pub fn left_or(self, default: L) -> L {
        if let Self::Left(l) = self { l } else { default }
    }
}

pub(crate) struct DynHasher<'a>(pub(crate) &'a mut dyn Hasher);

impl Hasher for DynHasher<'_> {
    fn finish(&self) -> u64 {
        self.0.finish()
    }

    fn write(&mut self, bytes: &[u8]) {
        self.0.write(bytes)
    }
}

#[cfg(feature = "tokio")]
pub mod futures;

// Require tokio (for now) if the async feature is enabled
#[cfg(all(feature = "async", not(feature = "tokio")))]
compile_error!("async features requires the tokio feature to be enabled");

#[cfg(target_pointer_width = "32")]
compile_error!("32 bit architectures are currently not supported");

// Re-exports for macros:
pub use by_address;
pub use indexmap;
