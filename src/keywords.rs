use std::collections::HashMap;

use parking_lot::Mutex;
use scheme_rs_gc::RootedStatic;

use crate::{
    gc::{GcScope, Trace, with_rooted},
    records::{Embeddable, Embedded},
    registry::define,
    strings::SchemeString,
    symbols::Symbol,
    value::Value,
};

#[derive(Debug, Clone, Trace, Embeddable)]
#[scheme(name = "keyword", sealed = true, opaque = true)]
pub struct Keyword(Symbol);

pub(crate) static INTERNED: RootedStatic<HashMap<Symbol, Value<'static>>> =
    RootedStatic::new(|| Mutex::new(HashMap::new()));

impl Keyword {
    pub fn intern<'gc>(scope: &GcScope<'gc>, name: &str) -> Value<'gc> {
        let sym = Symbol::intern(name);
        with_rooted(scope, &INTERNED, |cache| {
            *cache
                .entry(sym)
                .or_insert_with(|| Value::new(scope, Keyword(sym)))
        })
    }
}

#[define(name = "keyword?", lib = "(srfi :88)")]
pub fn keyword_pred(obj: Value) -> bool {
    obj.cast::<Embedded<Keyword>>().is_some()
}

#[define(name = "keyword->string", lib = "(srfi :88)")]
pub fn keyword_to_string<'gc>(
    scope: &GcScope<'gc>,
    kw: Embedded<'gc, Keyword>,
) -> SchemeString<'gc> {
    SchemeString::new(scope, &kw.0.to_str())
}

#[define(name = "string->keyword", lib = "(srfi :88)")]
pub fn string_to_keyword<'gc>(scope: &GcScope<'gc>, s: SchemeString<'gc>) -> Value<'gc> {
    Keyword::intern(scope, &s)
}
