//! Exceptional situations and conditions.
//!
//! Scheme has two distinct concepts: conditions and exceptions. Exceptions are
//! values that values passed to the `raise` and `raise-continuable` procedures
//! and can be any [`Value`]. Conditions are records that contain information
//! describing an erroneous situation or _condition_.
//!
//! Conditions in Scheme are either [simple](`SimpleCondition`) or
//! [compound](`CompoundCondition`). Scheme-rs provides the ability to inspect
//! conditions without discerning whether they or simple or compound. Using the
//! [`condition`](Exception::condition) method, a specific condition and thus
//! its associated information can be extracted from the condition.
//!
//! For example, a common condition is the [`&trace`](StackTrace) condition,
//! which can be used to extract a stack trace for the exception:
//!
//! ```
//! # use scheme_rs::{exceptions::{Exception, Message, SyntaxViolation, StackTrace}, gc::GcScope, records::Embedded, syntax::Syntax};
//! // Code from scheme-rs repl to print errors:
//! fn print_exception(scope: &GcScope<'_>, exception: Exception) {
//!     let Ok(conditions) = exception.simple_conditions(scope) else {
//!         println!(
//!             "Exception occurred with a non-condition value: {:?}",
//!             exception.value(scope)
//!         );
//!         return;
//!     };
//!     println!("Uncaught exception:");
//!     for condition in conditions.into_iter() {
//!         if let Some(message) = condition.cast::<Embedded<Message>>() {
//!             println!(" - Message: {}", message.message);
//!         } else if let Some(syntax) = condition.cast::<Embedded<SyntaxViolation>>() {
//!             println!(" - Syntax error in form: {:?}", syntax.form);
//!             if let Some(subform) = syntax.subform.as_ref() {
//!                 println!("   (subform: {subform:?})");
//!             }
//!         } else if let Some(trace) = condition.cast::<Embedded<StackTrace>>() {
//!             println!(" - Stack trace:");
//!             for (i, trace) in trace.trace.iter().enumerate() {
//!                 let syntax = trace.cast::<Syntax>().unwrap();
//!                 let span = syntax.span();
//!                 let func_name = syntax.as_ident().unwrap().symbol();
//!                 println!("{:>6}: {func_name}:{span}", i + 1);
//!             }
//!         } else {
//!             println!(" - Condition: {condition:?}");
//!         }
//!     }
//! }
//! ```
#![allow(clippy::derivable_impls)]

use crate::{
    gc::{GcScope, RootedValue, Trace, with_any_scope},
    lists::{Pair, iter, slice_to_list},
    ports::{IoDecodingError, IoEncodingError, IoError, IoReadError, IoWriteError},
    proc::{Application, Args, DynStackElem, Execution, FuncPtr, Procedure, Rest},
    records::{Embeddable, Embedded},
    registry::define,
    runtime::Runtime,
    syntax::{Identifier, RootedSyntax, Span, Syntax, parse::ParseSyntaxError},
    value::{IntoValue, Value},
    vectors::Vector,
};
use by_address::ByAddress;
use parking_lot::Mutex;
use scheme_rs_macros::runtime_fn;
use std::{
    collections::HashMap, convert::Infallible, fmt, fs::read_to_string, ops::Range, sync::Arc,
};

/// A macro for easily creating new condition types.
pub use scheme_rs_macros::define_condition_type;

impl fmt::Display for Exception {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_pretty(f)
    }
}

impl fmt::Debug for Exception {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_pretty(f)
    }
}

/// Condition stored as Rust data until converted into a Scheme object.
pub trait Condition: Send + Sync + 'static {
    fn to_value<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc>;
}

impl<T> Condition for T
where
    T: Clone + Send + Sync + 'static + for<'gc> IntoValue<'gc>,
{
    fn to_value<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::new(scope, self.clone())
    }
}

struct Deferred<F>(F);

impl<F> Condition for Deferred<F>
where
    F: for<'gc> Fn(&GcScope<'gc>) -> Value<'gc> + Send + Sync + 'static,
{
    fn to_value<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        (self.0)(scope)
    }
}

fn deferred<F>(to_value: F) -> impl Condition
where
    F: for<'gc> Fn(&GcScope<'gc>) -> Value<'gc> + Send + Sync + 'static,
{
    Deferred(to_value)
}

/// A signal of some sort of erroneous condition.
///
/// Rust code can construct one without a scope; its conditions are materialized
/// when raised or when [`value`](Exception::value) is called.
#[derive(Clone, Trace)]
// Boxed to keep Result<_, Exception> pointer-sized on the reader hot path.
pub struct Exception(#[trace(skip)] Box<Conditions>);

#[derive(Clone)]
struct Conditions {
    raised: Option<RootedValue>,
    conditions: Vec<Arc<dyn Condition>>,
}

impl Exception {
    pub fn new<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Self {
        Self(Box::new(Conditions {
            raised: Some(value.root(scope)),
            conditions: Vec::new(),
        }))
    }

    fn from_conditions(conditions: Vec<Arc<dyn Condition>>) -> Self {
        Self(Box::new(Conditions {
            raised: None,
            conditions,
        }))
    }

    pub fn value<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        let raised = self.0.raised.as_ref().map(|raised| raised.read(scope));

        match (raised, self.0.conditions.as_slice()) {
            (Some(raised), []) => raised,
            (None, [condition]) => condition.to_value(scope),
            (raised, conditions) => {
                let mut all = match &raised {
                    Some(raised) => match raised.cast::<Embedded<CompoundCondition>>() {
                        Some(compound) => compound.0.clone(),
                        None => vec![*raised],
                    },
                    None => Vec::new(),
                };
                all.extend(conditions.iter().map(|condition| condition.to_value(scope)));

                Value::new(scope, CompoundCondition(all))
            }
        }
    }

    pub fn error(message: impl fmt::Display) -> Self {
        Self::from((Assertion::new(), Message::new(message)))
    }

    pub fn syntax(form: RootedSyntax, subform: Option<RootedSyntax>) -> Self {
        Self::from_conditions(vec![Arc::new(SyntaxViolation::new(form, subform))])
    }

    pub fn undefined(ident: Identifier) -> Self {
        Self::from((
            Undefined::new(),
            Message::new(format!("undefined variable {}", ident.sym)),
        ))
    }

    pub fn type_error(expected: &str, provided: &str) -> Self {
        Self::error(format!(
            "expected value of type {expected}, provided {provided}"
        ))
    }

    pub(crate) fn embedded_type_error<T: Embeddable>(provided: Arc<str>) -> Self {
        Self::from((
            Assertion::new(),
            deferred(move |scope| {
                let expected = T::rtd(scope).name;
                let message = format!("expected value of type {expected}, provided {provided}");
                Value::new(scope, Message::new(message))
            }),
        ))
    }

    pub fn invalid_operator(provided: &str) -> Self {
        Self::error(format!(
            "invalid operator: expected procedure, provided {provided}"
        ))
    }

    pub fn invalid_index(index: usize, len: usize) -> Self {
        Self::error(format!(
            "index {index} out of bounds for collection of size {len}"
        ))
    }

    pub fn invalid_range(range: Range<usize>, len: usize) -> Self {
        Self::error(format!(
            "range {range:?} out of bounds for collection of size {len}"
        ))
    }

    pub fn wrong_num_of_unicode_chars(expected: usize, provided: usize) -> Self {
        Self::error(format!(
            "expected {expected} unicode characters from transform, received {provided}"
        ))
    }

    pub fn wrong_num_of_args(expected: usize, provided: usize) -> Self {
        Self::error(format!(
            "expected {expected} arguments, provided {provided}"
        ))
    }

    pub fn wrong_num_of_var_args(expected: Range<usize>, provided: usize) -> Self {
        Self::error(format!(
            "expected {} to {} arguments, provided {provided}",
            expected.start, expected.end
        ))
    }

    pub fn no_cont() -> Self {
        Self::error("no continuation argument passed to this function")
    }

    pub fn implementation_restriction(msg: impl fmt::Display) -> Self {
        Self::from((
            Assertion::new(),
            ImplementationRestriction::new(),
            Message::new(msg),
        ))
    }

    /// For when we cannot convert a value into the requested type.
    ///
    /// Example: Integer to a Complex
    pub fn conversion_error(expected: &str, provided: &str) -> Self {
        Self::error(format!("cannot convert {provided} into {expected}"))
    }

    /// For when we cannot represent the value into the requested type.
    ///
    /// Example: an u128 number as an u8
    pub fn not_representable(value: &str, r#type: &str) -> Self {
        Self::error(format!("cannot represent '{value}' as {type}"))
    }

    pub fn io_error(message: impl fmt::Display) -> Self {
        Self::from((IoError::new(), Assertion::new(), Message::new(message)))
    }

    pub fn io_read_error(message: impl fmt::Display) -> Self {
        Self::from((IoReadError::new(), Assertion::new(), Message::new(message)))
    }

    pub fn io_write_error(message: impl fmt::Display) -> Self {
        Self::from((IoWriteError::new(), Assertion::new(), Message::new(message)))
    }

    pub fn io_decoding_error<'gc>(
        scope: &GcScope<'gc>,
        message: impl fmt::Display,
        port: Value<'gc>,
    ) -> Self {
        let port = port.root(scope);

        Self::from((
            deferred(move |scope| Value::new(scope, IoDecodingError::new(port.read(scope)))),
            Assertion::new(),
            Message::new(message),
        ))
    }

    pub fn io_encoding_error<'gc>(
        scope: &GcScope<'gc>,
        message: impl fmt::Display,
        port: Value<'gc>,
        chr: char,
    ) -> Self {
        let port = port.root(scope);

        Self::from((
            deferred(move |scope| Value::new(scope, IoEncodingError::new(port.read(scope), chr))),
            Assertion::new(),
            Message::new(message),
        ))
    }

    pub fn invalid_record_index(k: usize) -> Self {
        Self::error(format!("invalid record index: {k}"))
    }

    pub fn add_condition(mut self, condition: impl Condition) -> Self {
        self.0.conditions.push(Arc::new(condition));
        self
    }

    pub fn simple_conditions<'gc>(
        &self,
        scope: &GcScope<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        let value = self.value(scope);

        if value.cast::<Embedded<SimpleCondition>>().is_some() {
            Ok(vec![value])
        } else if let Some(compound_condition) = value.cast::<Embedded<CompoundCondition>>() {
            Ok(compound_condition.0.clone())
        } else {
            Err(Exception::error("not a simple or compound condition"))
        }
    }

    pub fn condition<'gc, T: Embeddable>(
        &self,
        scope: &GcScope<'gc>,
    ) -> Result<Option<Embedded<'gc, T>>, Exception> {
        Ok(self
            .simple_conditions(scope)?
            .into_iter()
            .find_map(|condition| condition.cast::<Embedded<T>>()))
    }

    fn source_files(&self, scope: &GcScope<'_>) -> Vec<Arc<str>> {
        let Ok(conditions) = self.simple_conditions(scope) else {
            return Vec::new();
        };

        let mut files = Vec::new();

        for condition in conditions {
            if let Some(syntax) = condition.cast::<Embedded<SyntaxViolation>>() {
                let target = syntax.subform.as_ref().unwrap_or(&syntax.form);
                if let Some(syn) = target.cast::<Syntax>() {
                    files.push(syn.span().file.clone());
                }
            } else if let Some(trace) = condition.cast::<Embedded<StackTrace>>()
                && let Some(first) = trace.trace.first()
                && let Some(syn) = first.cast::<Syntax>()
            {
                files.push(syn.span().file.clone());
            }
        }

        files
    }

    fn fmt_pretty(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if unsafe { scheme_rs_gc::current_scope() }.is_none() {
            let mut mutator = Runtime::handle().mutator();
            let files = mutator.enter(|scope| self.source_files(scope));

            for file in files {
                let _ = Runtime::handle().0.source_cache.fetch(&file);
            }

            mutator.enter(|scope| self.pretty_print(scope, f))
        } else {
            unsafe { with_any_scope(|scope| self.pretty_print(scope, f)) }
        }
    }

    fn pretty_print(&self, scope: &GcScope<'_>, f: &mut impl fmt::Write) -> fmt::Result {
        let Ok(conditions) = self.simple_conditions(scope) else {
            return writeln!(
                f,
                "Exception occurred with a non-condition value: {:?}",
                self.value(scope)
            );
        };

        writeln!(f, "Uncaught exception:")?;
        for condition in conditions.into_iter().rev() {
            if let Some(message) = condition.cast::<Embedded<Message>>() {
                writeln!(f, " - Message: {}", message.message)?;
            } else if let Some(syntax) = condition.cast::<Embedded<SyntaxViolation>>() {
                writeln!(f, " - Syntax error in form: {:?}", syntax.form)?;
                print_with_source(syntax.as_ref(), f)?;
            } else if let Some(trace) = condition.cast::<Embedded<StackTrace>>() {
                if !trace.trace.is_empty() {
                    writeln!(f, " - Trace:")?;
                    print_with_source(trace.as_ref(), f)?;
                }
            } else if condition.cast::<Embedded<Assertion>>().is_some() {
                writeln!(f, " - Assertion failed")?;
            } else {
                writeln!(f, " - Condition: {condition:?}")?;
            }
        }
        Ok(())
    }
}

impl From<std::io::Error> for Exception {
    fn from(value: std::io::Error) -> Self {
        Self::from((IoError::new(), Message::new(format!("{value:?}"))))
    }
}

macro_rules! impl_from_condition {
    ($($condition:ty),*) => {
        $(
            impl From<$condition> for Exception {
                fn from(condition: $condition) -> Self {
                    Self::from_conditions(vec![Arc::new(condition)])
                }
            }
        )*
    };
}

impl_from_condition!(SimpleCondition, Warning, Serious, Message);

impl<A: Condition, B: Condition> From<(A, B)> for Exception {
    fn from((a, b): (A, B)) -> Self {
        Self::from_conditions(vec![Arc::new(a), Arc::new(b)])
    }
}

impl<A: Condition, B: Condition, C: Condition> From<(A, B, C)> for Exception {
    fn from((a, b, c): (A, B, C)) -> Self {
        Self::from_conditions(vec![Arc::new(a), Arc::new(b), Arc::new(c)])
    }
}

impl From<Infallible> for Exception {
    fn from(infallible: Infallible) -> Self {
        match infallible {}
    }
}

impl From<ParseSyntaxError> for Exception {
    fn from(error: ParseSyntaxError) -> Self {
        Self::from((Lexical::new(), Message::new(error)))
    }
}

macro_rules! impl_into_condition_for {
    ($for:ty) => {
        impl From<$for> for Exception {
            fn from(e: $for) -> Self {
                Self::error(e.to_string())
            }
        }
    };
}

pub trait PrettyCondition {
    fn span(&self) -> Span;

    fn pretty_print(&self, _w: &mut impl fmt::Write) -> fmt::Result {
        Ok(())
    }
}

/// Pretty print a condition with source information, heavily inspired by
/// [T8Err::render](https://github.com/xnacly/tango8/blob/master/shared/src/err.rs#L11)
fn print_lines_with_offense_from_span(
    span: &Span,
    lines: Option<&[String]>,
    w: &mut impl fmt::Write,
) -> fmt::Result {
    let Some(lines) = lines else {
        return Ok(());
    };

    writeln!(w, "--> {}:{}:{}:", span.file, span.line, span.column)?;
    let start = span.line.saturating_sub(2);
    let end = (span.line + 3).min(lines.len() as u32);

    for i in start..end {
        //  <line num> | <line content>
        //  +1, because 0 addressing
        writeln!(w, "{:03} | {}", i + 1, lines[i as usize])?;
        //  +1, because span.line is somehow not 0 addressed :O
        if i + 1 == span.line {
            writeln!(w, "    | {}~ here", " ".repeat(span.column))?; //  | <spacing until column>~
        }
    }
    Ok(())
}

impl_into_condition_for!(std::num::TryFromIntError);

#[derive(Copy, Clone, Default, Trace, Embeddable)]
#[scheme(
    lib = "(rnrs conditions (6))",
    name = "&condition",
    constructor = || Ok(SimpleCondition)
)]
pub struct SimpleCondition;

impl SimpleCondition {
    pub fn new() -> Self {
        Self
    }
}

#[define(name = "condition?", lib = "(rnrs conditions (6))")]
pub fn condition_pred(obj: Value) -> bool {
    obj.cast::<Embedded<SimpleCondition>>().is_some()
        || obj.cast::<Embedded<CompoundCondition>>().is_some()
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Message,
    scheme_name: "&message",
    parent: SimpleCondition,
    fields: {
        message: String,
    },
    constructor: |message| {
        Ok(Message { parent: SimpleCondition::new(), message: message.to_string() })
    },
);

impl Message {
    pub fn new(message: impl fmt::Display) -> Self {
        Self {
            parent: SimpleCondition::new(),
            message: message.to_string(),
        }
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Warning,
    scheme_name: "&warning",
    parent: SimpleCondition,
);

impl Warning {
    pub fn new() -> Self {
        Self {
            parent: SimpleCondition::new(),
        }
    }
}

impl Default for Warning {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Serious,
    scheme_name: "&serious",
    parent: SimpleCondition,
);

impl Serious {
    pub fn new() -> Self {
        Self {
            parent: SimpleCondition::new(),
        }
    }
}

impl Default for Serious {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: StackTrace<'gc>,
    scheme_name: "&trace",
    parent: SimpleCondition,
    fields: {
        trace: Vector<'gc>,
    },
    constructor: |trace| {
        Ok(StackTrace {
            parent: SimpleCondition::new(),
            trace: trace.try_into()?,
        })
    },
);

impl<'gc> PrettyCondition for StackTrace<'gc> {
    fn span(&self) -> Span {
        let first = self.trace.first().unwrap();
        let Some(syntax) = first.cast::<Syntax>() else {
            return Span::default();
        };
        syntax.span().clone()
    }

    fn pretty_print(&self, w: &mut impl fmt::Write) -> fmt::Result {
        for (i, trace) in self.trace.iter().enumerate() {
            let Some(syntax) = trace.cast::<Syntax>() else {
                continue;
            };
            let span = syntax.span();
            let func_name = syntax.as_ident().unwrap().symbol();
            writeln!(w, "{:>6}: {func_name}:{span}", i + 1)?;
        }
        Ok(())
    }
}

impl<'gc> StackTrace<'gc> {
    pub fn new(scope: &GcScope<'gc>, trace: Vec<Value<'gc>>) -> Embedded<'gc, StackTrace<'static>> {
        Embedded::new(
            scope,
            Self {
                parent: SimpleCondition::new(),
                trace: Vector::immutable(scope, trace),
            },
        )
    }

    pub fn trace(&self) -> Vec<Syntax<'gc>> {
        self.trace
            .iter()
            .filter_map(|v| v.cast::<Syntax>())
            .collect()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Error,
    scheme_name: "&error",
    parent: Serious,
);

impl Error {
    pub fn new() -> Self {
        Self {
            parent: Serious::new(),
        }
    }
}

impl Default for Error {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: ImportError,
    scheme_name: "&import",
    parent: Error,
    fields: {
        library: String,
    },
    constructor: |lib| {
        Ok(ImportError {  parent: Error::new(), library: lib.to_string() })
    },
);

impl ImportError {
    pub fn new(library: String) -> Self {
        Self {
            parent: Error::new(),
            library,
        }
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Violation,
    scheme_name: "&violation",
    parent: Serious,
);

impl Violation {
    pub fn new() -> Self {
        Self {
            parent: Serious::new(),
        }
    }
}

impl Default for Violation {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Assertion,
    scheme_name: "&assertion",
    parent: Violation
);

impl Assertion {
    pub fn new() -> Self {
        Self {
            parent: Violation::new(),
        }
    }
}

impl Default for Assertion {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Irritants<'gc>,
    scheme_name: "&irritants",
    parent: SimpleCondition,
    fields: {
        irritants: Value<'gc>,
    },
    constructor: |irritants| {
        Ok(Irritants { parent: SimpleCondition::new(), irritants })
    },
);

impl<'gc> Irritants<'gc> {
    pub fn new(scope: &GcScope<'gc>, irritants: Value<'gc>) -> Embedded<'gc, Irritants<'static>> {
        Embedded::new(
            scope,
            Irritants {
                parent: SimpleCondition::new(),
                irritants,
            },
        )
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Who<'gc>,
    scheme_name: "&who",
    parent: SimpleCondition,
    fields: {
        who: Value<'gc>,
    },
    constructor: |who| {
        Ok(Who { parent: SimpleCondition::new(), who, })
    },
);

impl<'gc> Who<'gc> {
    pub fn new(scope: &GcScope<'gc>, who: Value<'gc>) -> Embedded<'gc, Who<'static>> {
        Embedded::new(
            scope,
            Who {
                parent: SimpleCondition::new(),
                who,
            },
        )
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: NonContinuable,
    scheme_name: "&non-continuable",
    parent: Violation,
);

impl Default for NonContinuable {
    fn default() -> Self {
        Self {
            parent: Violation::new(),
        }
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: ImplementationRestriction,
    scheme_name: "&implementation-restriction",
    parent: Violation,
);

impl ImplementationRestriction {
    pub fn new() -> Self {
        Self::default()
    }
}

impl Default for ImplementationRestriction {
    fn default() -> Self {
        Self {
            parent: Violation::new(),
        }
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Lexical,
    scheme_name: "&lexical",
    parent: Violation,
);

impl Lexical {
    pub fn new() -> Self {
        Self {
            parent: Violation::new(),
        }
    }
}

impl Default for Lexical {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: SyntaxViolation<'gc>,
    scheme_name: "&syntax",
    parent: Violation,
    fields: {
        form: Value<'gc>,
        subform: Option<Value<'gc>>,
    },
    constructor: |form, subform| {
        let subform = if subform.is_true() { Some(subform) } else { None };
        Ok(SyntaxViolation { parent: Violation::new(), form, subform })
    },
);

impl<'gc> PrettyCondition for SyntaxViolation<'gc> {
    fn span(&self) -> Span {
        self.subform
            .as_ref()
            .unwrap_or(&self.form)
            .cast::<Syntax>()
            .unwrap()
            .span()
            .clone()
    }
}

impl<'gc> SyntaxViolation<'gc> {
    #[allow(clippy::new_ret_no_self)]
    pub fn new(form: RootedSyntax, subform: Option<RootedSyntax>) -> impl Condition {
        deferred(move |scope| {
            Value::from(SyntaxViolation::new_from_values(
                scope,
                Value::from(form.read(scope)),
                subform
                    .as_ref()
                    .map(|subform| Value::from(subform.read(scope))),
            ))
        })
    }

    pub fn new_from_values(
        scope: &GcScope<'gc>,
        form: Value<'gc>,
        subform: Option<Value<'gc>>,
    ) -> Embedded<'gc, SyntaxViolation<'static>> {
        Embedded::new(
            scope,
            Self {
                parent: Violation::new(),
                form,
                subform,
            },
        )
    }
}

define_condition_type!(
    lib: "(rnrs conditions (6))",
    rust_name: Undefined,
    scheme_name: "&undefined",
    parent: Violation
);

impl Undefined {
    pub fn new() -> Self {
        Self {
            parent: Violation::new(),
        }
    }
}

impl Default for Undefined {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Clone, Trace, Embeddable)]
#[scheme(
    lib = "(rnrs conditions (6))",
    name = "compound-condition",
    sealed = true,
    opaque = true
)]
pub struct CompoundCondition<'gc>(pub(crate) Vec<Value<'gc>>);

impl<'gc> fmt::Debug for CompoundCondition<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for cond in self.0.iter() {
            write!(f, " ")?;
            cond.fmt(f)?;
        }
        Ok(())
    }
}

#[define(name = "condition", lib = "(rnrs conditions (6))")]
pub fn condition<'gc>(
    #[rest_args] conditions: Value<'gc>,
    scope: &GcScope<'gc>,
) -> Result<Value<'gc>, Exception> {
    // TODO: Check if this is a condition
    if let Some(pair) = conditions.cast::<Pair>()
        && pair.cdr().is_null()
    {
        return Ok(pair.car());
    }
    Ok(Value::new(
        scope,
        CompoundCondition(iter(&conditions).collect()),
    ))
}

#[define(name = "simple-conditions", lib = "(rnrs conditions (6))")]
pub fn simple_conditions<'gc>(
    condition: Value<'gc>,
    scope: &GcScope<'gc>,
) -> Result<Value<'gc>, Exception> {
    Ok(slice_to_list(
        scope,
        &Exception::new(scope, condition).simple_conditions(scope)?,
    ))
}

#[define(name = "with-exception-handler", lib = "(rnrs exceptions (6))")]
pub fn with_exception_handler<'gc>(
    handler: Procedure<'gc>,
    thunk: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    exec.push_dyn_stack(DynStackElem::ExceptionHandler(handler));
    thunk.call_with_cont(
        [],
        [],
        |[]: [Value<'gc>; 0], args: Rest<'gc>, exec: &mut Execution<'gc>, _: &GcScope<'gc>| {
            exec.pop_dyn_stack();
            exec.call_cont(Args::from_list(args.0))
        },
        exec,
    )
}

#[doc(hidden)]
#[define(name = "raise", lib = "(rnrs exceptions (6))")]
pub fn raise_builtin<'gc>(obj: Value<'gc>, exec: &mut Execution<'gc>) -> Application<'gc> {
    raise(obj, exec)
}

/// Raises a non-continuable exception to the current exception handler.
pub fn raise<'gc>(raised: impl IntoValue<'gc>, exec: &mut Execution<'gc>) -> Application<'gc> {
    let raised = Value::new(&exec.scope(), raised);

    /*
    #[cfg(feature = "continuation-marks")]
    let raised = if let Some(condition) = raised.cast::<Exception>() {
        let trace = exec.current_marks(crate::symbols::Symbol::intern("trace"));
        Value::from(condition.add_condition(StackTrace::new(trace)))
    } else {
        raised
    };
    */

    exec.push_cont([raised], unwind_to_exception_handler);
    exec.call_cont([])
}

#[runtime_fn]
unsafe extern "C" fn raise_rt(raised: *const (), exec: *mut Execution) {
    unsafe {
        let raised = Value::from_raw(raised);
        let exec = exec.as_mut().unwrap_unchecked();
        let app = raise(raised, exec);
        exec.apply(app);
    }
}

fn unwind_to_exception_handler<'gc>(
    env: [Value<'gc>; 1],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [raised] = env;

    loop {
        return match exec.pop_dyn_stack() {
            None => {
                // If the stack is empty, we should return the error
                Application::halt_err(raised)
            }
            Some(DynStackElem::Winder(winder)) => {
                // If this is a winder, we should call the out winder while
                // unwinding.
                exec.push_cont([raised], unwind_to_exception_handler);
                Application::new(winder.out_thunk, [])
            }
            Some(DynStackElem::ExceptionHandler(handler)) => {
                exec.push_cont([], reraise_exception);
                Application::new(handler, [raised])
            }
            _ => continue,
        };
    }
}

fn reraise_exception<'gc>(
    _env: [Value<'gc>; 0],
    _args: Rest<'gc>,
    _exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let exception = Value::new(scope, NonContinuable::default());

    Application::new(
        Procedure::new(scope, [], FuncPtr::Bridge(raise_builtin)),
        [exception],
    )
}

/// Raises an exception to the current exception handler and continues with the
/// value returned by the handler.
#[doc(hidden)]
#[define(name = "raise-continuable", lib = "(rnrs exceptions (6))")]
pub fn raise_continuable<'gc>(
    condition: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let Some(handler) = exec.current_exception_handler() else {
        return Ok(Application::halt_err(condition));
    };

    Ok(Application::new(handler, [condition]))
}

fn build_error_exception<'gc>(
    scope: &GcScope<'gc>,
    is_assertion: bool,
    who: Value<'gc>,
    message: Value<'gc>,
    irritants: Value<'gc>,
) -> Exception {
    let mut conditions = Vec::new();
    if is_assertion {
        conditions.push(Value::new(scope, Assertion::new()));
    }
    if who.is_true() {
        conditions.push(Value::from(Who::new(scope, who)));
    }
    conditions.push(Value::new(scope, Message::new(message)));
    conditions.push(Value::from(Irritants::new(scope, irritants)));

    Exception::new(scope, Value::new(scope, CompoundCondition(conditions)))
}

#[define(name = "error", lib = "(rnrs base builtins (6))")]
pub fn error<'gc>(
    who: Value<'gc>,
    message: Value<'gc>,
    #[rest_args] irritants: Value<'gc>,
    scope: &GcScope<'gc>,
) -> Result<(), Exception> {
    Err(build_error_exception(scope, false, who, message, irritants))
}

#[define(name = "assertion-violation", lib = "(rnrs base builtins (6))")]
pub fn assertion_violation<'gc>(
    who: Value<'gc>,
    message: Value<'gc>,
    #[rest_args] irritants: Value<'gc>,
    scope: &GcScope<'gc>,
) -> Result<(), Exception> {
    Err(build_error_exception(scope, true, who, message, irritants))
}

/// Source file lines for error formatting. The lock is never held during I/O or printing.
#[derive(Default)]
pub(crate) struct SourceCache(Mutex<HashMap<ByAddress<Arc<str>>, Lines>>);

type Lines = Arc<[String]>;

impl SourceCache {
    pub(crate) fn store(&self, file_name: Arc<str>, text: &str) {
        self.0.lock().insert(ByAddress(file_name), lines(text));
    }

    fn get(&self, file_name: &Arc<str>) -> Option<Lines> {
        self.0.lock().get(ByAddress::from_ref(file_name)).cloned()
    }

    fn fetch(&self, file_name: &Arc<str>) -> Option<Lines> {
        if let Some(lines) = self.get(file_name) {
            return Some(lines);
        }

        let lines = lines(&read_to_string(file_name.as_ref()).ok()?);
        let mut cache = self.0.lock();
        let lines = cache.entry(ByAddress(file_name.clone())).or_insert(lines);

        Some(lines.clone())
    }
}

fn lines(text: &str) -> Lines {
    text.lines().map(str::to_string).collect()
}

fn print_with_source(condition: &impl PrettyCondition, w: &mut impl fmt::Write) -> fmt::Result {
    let span = condition.span();
    let lines = Runtime::handle().0.source_cache.get(&span.file);

    condition.pretty_print(w)?;
    print_lines_with_offense_from_span(&span, lines.as_deref(), w)
}
