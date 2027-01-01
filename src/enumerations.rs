//! Scheme enumerations and enumeration sets.

use std::fmt;

use indexmap::IndexSet;

use crate::{
    exceptions::Exception,
    fmt::Formatter,
    gc::{GcScope, Trace},
    lists::List,
    proc::{Application, Execution, FuncPtr, Procedure},
    records::{Embeddable, Embedded, Record},
    registry::define,
    symbols::Symbol,
    value::Value,
};

#[derive(Trace, Debug, Embeddable)]
#[scheme(name = "enum-universe", sealed = true, opaque = true)]
pub struct EnumerationType {
    symbols: IndexSet<Symbol>,
}

impl EnumerationType {
    pub fn new(symbols: impl IntoIterator<Item = Symbol>) -> Self {
        Self {
            symbols: symbols.into_iter().collect(),
        }
    }
}

#[derive(Trace, Embeddable)]
#[scheme(name = "enum-set", sealed = true, opaque = true, fmt = EnumerationSet::fmt)]
pub struct EnumerationSet<'gc> {
    enum_type: Embedded<'gc, EnumerationType>,
    set: IndexSet<Symbol>,
}

impl<'gc> EnumerationSet<'gc> {
    fn fmt(&self, _record: &Record<'gc>, f: &mut Formatter<'gc, '_>) -> fmt::Result {
        write!(f, "#<enum-set")?;
        for sym in &self.set {
            write!(f, " {sym}")?;
        }
        write!(f, ">")
    }
}

impl<'gc> EnumerationSet<'gc> {
    pub fn new(
        enum_type: &Embedded<'gc, EnumerationType>,
        set: impl IntoIterator<Item = Symbol>,
    ) -> Self {
        Self {
            enum_type: enum_type.clone(),
            set: set.into_iter().collect(),
        }
    }

    pub fn type_check(&self, ty: &Embedded<'gc, EnumerationType>) -> Result<(), Exception> {
        if !Embedded::ptr_eq(&self.enum_type, ty) {
            Err(Exception::error("wrong enumeration type"))
        } else {
            Ok(())
        }
    }

    /// Checks for membership in the set
    pub fn contains(&self, sym: &str) -> bool {
        self.set.contains(&Symbol::intern(sym))
    }
}

#[define(name = "make-enumeration", lib = "(rnrs enums (6))")]
pub fn make_enumeration<'gc>(
    scope: &GcScope<'gc>,
    symbols: List<'gc>,
) -> Result<Embedded<'gc, EnumerationSet<'static>>, Exception> {
    let symbols = symbols
        .into_iter()
        .map(|item| item.try_to())
        .collect::<Result<IndexSet<Symbol>, Exception>>()?;
    Ok(Embedded::new(
        scope,
        EnumerationSet {
            set: symbols.clone(),
            enum_type: Embedded::new(scope, EnumerationType { symbols }),
        },
    ))
}

#[define(name = "enum-set-universe", lib = "(rnrs enums (6))")]
pub fn enum_set_universe<'gc>(
    scope: &GcScope<'gc>,
    enum_set: Embedded<'gc, EnumerationSet<'static>>,
) -> Embedded<'gc, EnumerationSet<'static>> {
    Embedded::new(
        scope,
        EnumerationSet {
            enum_type: Embedded::new(
                scope,
                EnumerationType {
                    symbols: enum_set.enum_type.symbols.clone(),
                },
            ),
            set: enum_set.enum_type.symbols.clone(),
        },
    )
}

#[define(name = "enum-set-constructor", lib = "(rnrs enums (6))")]
pub fn enum_set_constructor<'gc>(
    enum_set: Embedded<'gc, EnumerationSet<'static>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let set = enum_set;
    let universe = Value::from(set.enum_type.clone());
    let constructor = Procedure::new(scope, [universe], FuncPtr::Bridge(enum_set_constructor_fn));
    Ok(exec.call_cont([Value::from(constructor)]))
}

#[define]
fn enum_set_constructor_fn<'gc>(
    #[env] enum_type: Embedded<'gc, EnumerationType>,
    symbols: List<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let set = symbols
        .into_iter()
        .map(|symbol| {
            let symbol = symbol.try_to::<Symbol>()?;
            if !enum_type.symbols.contains(&symbol) {
                Err(Exception::error(format!(
                    "universe does not contain {symbol}"
                )))
            } else {
                Ok(symbol)
            }
        })
        .collect::<Result<IndexSet<_>, _>>()?;
    let enum_set = Embedded::new(scope, EnumerationSet { enum_type, set });
    Ok(exec.call_cont([Value::from(enum_set)]))
}

#[define(name = "enum-set->list", lib = "(rnrs enums (6))")]
pub fn enum_set_to_list<'gc>(
    enum_set: Embedded<'gc, EnumerationSet<'static>>,
    scope: &GcScope<'gc>,
) -> List<'gc> {
    let mut set = enum_set
        .set
        .iter()
        .map(|symbol| {
            let idx = enum_set.enum_type.symbols.get_index_of(symbol).unwrap();
            (idx, *symbol)
        })
        .collect::<Vec<_>>();
    set.sort_by_key(|(idx, _)| *idx);
    let symbols = set.into_iter().map(|(_, sym)| Value::immediate_from(sym));
    List::new(scope, symbols.collect())
}

#[define(name = "enum-set-member?", lib = "(rnrs enums (6))")]
pub fn enum_set_member_pred<'gc>(
    symbol: Symbol,
    enum_set: Embedded<'gc, EnumerationSet<'static>>,
) -> bool {
    enum_set.set.contains(&symbol)
}

#[define(name = "enum-set-subset?", lib = "(rnrs enums (6))")]
pub fn enum_set_subset_pred<'gc>(
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> bool {
    enum_set1
        .enum_type
        .symbols
        .is_subset(&enum_set2.enum_type.symbols)
        && enum_set1.set.is_subset(&enum_set2.set)
}

#[define(name = "enum-set=?", lib = "(rnrs enums (6))")]
pub fn enum_set_equal<'gc>(
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> bool {
    enum_set1.enum_type.symbols == enum_set2.enum_type.symbols && enum_set1.set == enum_set2.set
}

#[define(name = "enum-set-union", lib = "(rnrs enums (6))")]
pub fn enum_set_union<'gc>(
    scope: &GcScope<'gc>,
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> Result<Embedded<'gc, EnumerationSet<'static>>, Exception> {
    if !Embedded::ptr_eq(&enum_set1.enum_type, &enum_set2.enum_type) {
        return Err(Exception::error("enum sets must be of the same enum type"));
    }
    let union = enum_set1
        .set
        .union(&enum_set2.set)
        .copied()
        .collect::<IndexSet<_>>();
    Ok(Embedded::new(
        scope,
        EnumerationSet {
            enum_type: enum_set1.enum_type.clone(),
            set: union,
        },
    ))
}

#[define(name = "enum-set-intersection", lib = "(rnrs enums (6))")]
pub fn enum_set_intersection<'gc>(
    scope: &GcScope<'gc>,
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> Result<Embedded<'gc, EnumerationSet<'static>>, Exception> {
    if !Embedded::ptr_eq(&enum_set1.enum_type, &enum_set2.enum_type) {
        return Err(Exception::error("enum sets must be of the same enum type"));
    }
    let intersection = enum_set1
        .set
        .intersection(&enum_set2.set)
        .copied()
        .collect::<IndexSet<_>>();
    Ok(Embedded::new(
        scope,
        EnumerationSet {
            enum_type: enum_set1.enum_type.clone(),
            set: intersection,
        },
    ))
}

#[define(name = "enum-set-difference", lib = "(rnrs enums (6))")]
pub fn enum_set_difference<'gc>(
    scope: &GcScope<'gc>,
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> Result<Embedded<'gc, EnumerationSet<'static>>, Exception> {
    if !Embedded::ptr_eq(&enum_set1.enum_type, &enum_set2.enum_type) {
        return Err(Exception::error("enum sets must be of the same enum type"));
    }
    let difference = enum_set1
        .set
        .difference(&enum_set2.set)
        .copied()
        .collect::<IndexSet<_>>();
    Ok(Embedded::new(
        scope,
        EnumerationSet {
            enum_type: enum_set1.enum_type.clone(),
            set: difference,
        },
    ))
}

#[define(name = "enum-set-complement", lib = "(rnrs enums (6))")]
pub fn enum_set_complement<'gc>(
    scope: &GcScope<'gc>,
    enum_set: Embedded<'gc, EnumerationSet<'static>>,
) -> Embedded<'gc, EnumerationSet<'static>> {
    let complement = enum_set
        .enum_type
        .symbols
        .difference(&enum_set.set)
        .copied()
        .collect::<IndexSet<_>>();
    Embedded::new(
        scope,
        EnumerationSet {
            enum_type: enum_set.enum_type.clone(),
            set: complement,
        },
    )
}

#[define(name = "enum-set-projection", lib = "(rnrs enums (6))")]
pub fn enum_set_projection<'gc>(
    scope: &GcScope<'gc>,
    enum_set1: Embedded<'gc, EnumerationSet<'static>>,
    enum_set2: Embedded<'gc, EnumerationSet<'static>>,
) -> Embedded<'gc, EnumerationSet<'static>> {
    let projection = enum_set1
        .set
        .iter()
        .filter(|sym| enum_set2.enum_type.symbols.contains(*sym))
        .copied()
        .collect::<IndexSet<_>>();
    Embedded::new(
        scope,
        EnumerationSet {
            enum_type: enum_set2.enum_type.clone(),
            set: projection,
        },
    )
}
