//! Rust representation of S-expressions.

use crate::{
    ast::Primitive,
    env::{Binding, Environment, Scope, add_binding, resolve},
    exceptions::{CompoundCondition, Exception, Message, SyntaxViolation, Who},
    fmt::Formatter,
    gc::{
        GcScope, Mutator, Rooted, RootedType, RootedValue, Trace, ValueSlot, heap_array,
        with_any_scope,
    },
    ports::{poll_immediate, with_text, with_text_outside},
    proc::{Call, RootedProcedure},
    records::{Embeddable, Embedded, Record, RecordTypeDescriptor},
    registry::define,
    symbols::Symbol,
    syntax::parse::{ParseSyntaxError, Parser},
    value::{Expect1, IntoValue, UnpackedValue, Value},
    vectors::VecInner,
};
use scheme_rs_gc::HeapArray;
use scheme_rs_macros::{maybe_async, maybe_await, rtd};
use std::{
    collections::BTreeSet,
    fmt,
    hash::Hash,
    sync::{Arc, LazyLock},
};

#[cfg(feature = "async")]
use futures::future::BoxFuture;

pub mod lex;
pub mod parse;

/// Source location for an s-expression.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Trace, Embeddable)]
#[scheme(name = "span", sealed = true, opaque = true)]
pub struct Span {
    pub line: u32,
    pub column: usize,
    pub offset: usize,
    pub file: Arc<str>,
}

impl Span {
    pub fn new(file: &str) -> Self {
        Self {
            file: Arc::from(file.to_string()),
            ..Default::default()
        }
    }
}

impl fmt::Display for Span {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}:{}", self.file, self.line, self.column)
    }
}

impl Default for Span {
    fn default() -> Self {
        static UNKNOWN: LazyLock<Arc<str>> = LazyLock::new(|| Arc::from("<unknown>".to_string()));
        Self {
            line: 1,
            column: 0,
            offset: 0,
            file: UNKNOWN.clone(),
        }
    }
}

/// Inner representation of a Scheme syntax object stored on the GC heap.
#[derive(Trace)]
pub enum SyntaxKind<'gc> {
    /// A wrapped value.
    Wrapped {
        value: Value<'gc>,
        span: Span,
    },
    /// A nested grouping of pairs. If the expression is a proper list, then the
    /// last element of expression will be Null. This array is guaranteed to contain
    /// at least two elements.
    List {
        list: HeapArray<'gc, Syntax<'gc>>,
        span: Span,
    },
    Vector {
        vector: HeapArray<'gc, Syntax<'gc>>,
        span: Span,
    },
    Identifier {
        ident: Identifier,
        span: Span,
    },
}

impl<'gc> SyntaxKind<'gc> {
    pub fn span(&self) -> &Span {
        match self {
            Self::Wrapped { span, .. } => span,
            Self::List { span, .. } => span,
            Self::Vector { span, .. } => span,
            Self::Identifier { span, .. } => span,
        }
    }
}

unsafe impl Embeddable for SyntaxKind<'static> {
    type Scoped<'gc> = SyntaxKind<'gc>;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd! {
            scope,
            ty: SyntaxKind<'static>,
            name: "syntax",
            sealed: true,
            opaque: true,
        }
    }

    fn fmt<'gc>(
        this: &Self::Scoped<'gc>,
        _record: &Record<'gc>,
        fmt: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        write!(fmt, "#<syntax:{} ", this.span())?;
        fmt_syntax_kind(this, fmt)?;
        write!(fmt, ">")
    }
}

fn fmt_syntax_child<'gc>(item: &Syntax<'gc>, fmt: &mut Formatter<'gc, '_>) -> fmt::Result {
    let val = Value::from(item.clone());
    fmt.fmt_with_label(&val, |fmt| fmt_syntax_kind(item.kind(), fmt))
}

fn fmt_syntax_kind<'gc>(kind: &SyntaxKind<'gc>, fmt: &mut Formatter<'gc, '_>) -> fmt::Result {
    match kind {
        SyntaxKind::List { list, .. } => {
            let proper_list = list.last().unwrap().is_null();
            let len = list.len();
            write!(fmt, "(")?;
            for (i, item) in list.iter().enumerate() {
                if i == len - 1 {
                    if proper_list {
                        break;
                    } else {
                        write!(fmt, " . ")?;
                        fmt_syntax_child(item, fmt)?;
                    }
                } else {
                    if i > 0 {
                        write!(fmt, " ")?;
                    }
                    fmt_syntax_child(item, fmt)?;
                }
            }
            write!(fmt, ")")
        }
        SyntaxKind::Wrapped { value, .. } => fmt.fmt_value(value),
        SyntaxKind::Vector { vector, .. } => {
            write!(fmt, "#(")?;
            for (i, item) in vector.iter().enumerate() {
                if i > 0 {
                    write!(fmt, " ")?;
                }
                fmt_syntax_child(item, fmt)?;
            }
            write!(fmt, ")")
        }
        SyntaxKind::Identifier { ident, .. } => write!(fmt, "{}", ident.sym),
    }
}

impl fmt::Debug for SyntaxKind<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::List { list, .. } => {
                let proper_list = list.last().unwrap().is_null();
                let len = list.len();
                write!(f, "(")?;
                for (i, item) in list.iter().enumerate() {
                    if i == len - 1 {
                        if proper_list {
                            break;
                        } else {
                            write!(f, " . {item:?}")?;
                        }
                    } else {
                        if i > 0 {
                            write!(f, " ")?;
                        }
                        write!(f, "{item:?}")?;
                    }
                }
                write!(f, ")")
            }
            Self::Wrapped { value, .. } => write!(f, "{value:?}"),
            Self::Vector { vector, .. } => {
                write!(f, "#(")?;
                for (i, item) in vector.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{item:?}")?;
                }
                write!(f, ")")
            }
            Self::Identifier { ident, .. } => write!(f, "{}", ident.sym),
        }
    }
}

/// Representation of a Scheme syntax object, or s-expression, stored on the GC heap.
#[derive(Clone, Trace)]
pub struct Syntax<'gc>(pub(crate) Embedded<'gc, SyntaxKind<'static>>);

impl<'gc> Syntax<'gc> {
    #[inline]
    pub fn kind(&self) -> &SyntaxKind<'gc> {
        self.0.as_ref()
    }

    #[inline]
    pub fn root(&self, scope: &GcScope<'gc>) -> RootedSyntax {
        RootedSyntax::new(scope, self.clone())
    }

    fn from_kind(scope: &GcScope<'gc>, kind: SyntaxKind<'gc>) -> Self {
        Self(Embedded::new(scope, kind))
    }

    pub fn new_list<I>(scope: &GcScope<'gc>, list: I, span: impl Into<Span>) -> Self
    where
        I: IntoIterator<Item = Syntax<'gc>>,
        I::IntoIter: ExactSizeIterator,
    {
        Self::from_kind(
            scope,
            SyntaxKind::List {
                list: heap_array(scope, list),
                span: span.into(),
            },
        )
    }

    pub fn new_vector<I>(scope: &GcScope<'gc>, vector: I, span: impl Into<Span>) -> Self
    where
        I: IntoIterator<Item = Syntax<'gc>>,
        I::IntoIter: ExactSizeIterator,
    {
        Self::from_kind(
            scope,
            SyntaxKind::Vector {
                vector: heap_array(scope, vector),
                span: span.into(),
            },
        )
    }

    pub fn new_wrapped(scope: &GcScope<'gc>, value: Value<'gc>, span: impl Into<Span>) -> Self {
        Self::from_kind(
            scope,
            SyntaxKind::Wrapped {
                value,
                span: span.into(),
            },
        )
    }

    pub fn new_identifier(scope: &GcScope<'gc>, name: &str, span: impl Into<Span>) -> Self {
        Self::from_ident(scope, Identifier::new(name), span)
    }

    pub fn from_ident(scope: &GcScope<'gc>, ident: Identifier, span: impl Into<Span>) -> Self {
        Self::from_kind(
            scope,
            SyntaxKind::Identifier {
                ident,
                span: span.into(),
            },
        )
    }

    pub(crate) fn adjust_scope(
        &self,
        gc: &GcScope<'gc>,
        scope: Scope,
        op: fn(&mut Identifier, Scope),
    ) -> Self {
        match self.kind() {
            SyntaxKind::List { list, span } => {
                let items: Vec<_> = list
                    .iter()
                    .map(|item| item.adjust_scope(gc, scope, op))
                    .collect();
                Self::new_list(gc, items, span.clone())
            }
            SyntaxKind::Vector { vector, span } => {
                let items: Vec<_> = vector
                    .iter()
                    .map(|item| item.adjust_scope(gc, scope, op))
                    .collect();
                Self::new_vector(gc, items, span.clone())
            }
            SyntaxKind::Identifier { ident, span } => {
                let mut ident = ident.clone();
                op(&mut ident, scope);
                Self::from_ident(gc, ident, span.clone())
            }
            SyntaxKind::Wrapped { .. } => self.clone(),
        }
    }

    pub fn add_scope(&self, gc: &GcScope<'gc>, scope: Scope) -> Self {
        self.adjust_scope(gc, scope, Identifier::add_scope)
    }

    pub fn flip_scope(&self, gc: &GcScope<'gc>, scope: Scope) -> Self {
        self.adjust_scope(gc, scope, Identifier::flip_scope)
    }

    pub fn remove_scope(&self, gc: &GcScope<'gc>, scope: Scope) -> Self {
        self.adjust_scope(gc, scope, Identifier::remove_scope)
    }

    pub fn add_scopes(&self, gc: &GcScope<'gc>, scopes: &BTreeSet<Scope>) -> Self {
        if scopes.is_empty() {
            return self.clone();
        }
        match self.kind() {
            SyntaxKind::List { list, span } => {
                let items: Vec<_> = list
                    .iter()
                    .map(|item| item.add_scopes(gc, scopes))
                    .collect();
                Self::new_list(gc, items, span.clone())
            }
            SyntaxKind::Vector { vector, span } => {
                let items: Vec<_> = vector
                    .iter()
                    .map(|item| item.add_scopes(gc, scopes))
                    .collect();
                Self::new_vector(gc, items, span.clone())
            }
            SyntaxKind::Identifier { ident, span } => {
                let mut ident = ident.clone();
                for scope in scopes {
                    ident.add_scope(*scope);
                }
                Self::from_ident(gc, ident, span.clone())
            }
            SyntaxKind::Wrapped { .. } => self.clone(),
        }
    }

    pub fn wrap(scope: &GcScope<'gc>, value: Value<'gc>, span: &Span) -> Self {
        match value.unpack() {
            UnpackedValue::Pair(pair) => {
                let (mut car, mut cdr) = pair.into();
                let mut items = vec![Self::wrap(scope, car, span)];
                let list_span = loop {
                    match cdr.unpack() {
                        UnpackedValue::Pair(pair) => {
                            (car, cdr) = pair.into();
                            items.push(Self::wrap(scope, car, span));
                        }
                        UnpackedValue::Record(rec)
                            if let Some(syn) = rec.cast::<SyntaxKind<'static>>() =>
                        {
                            match syn.as_ref() {
                                SyntaxKind::List { list, span } => {
                                    items.extend(list.iter().cloned());
                                    break span.clone();
                                }
                                _ => {
                                    items.push(Self(syn));
                                    break span.clone();
                                }
                            }
                        }
                        _ => {
                            items.push(Self::wrap(scope, cdr, span));
                            break span.clone();
                        }
                    }
                };
                Self::new_list(scope, items, list_span)
            }
            UnpackedValue::Record(rec) if let Some(syn) = rec.cast::<SyntaxKind<'static>>() => {
                Self(syn)
            }
            UnpackedValue::Record(rec) if let Some(vec) = rec.cast::<VecInner>() => {
                let items: Vec<_> = vec
                    .vec
                    .iter()
                    .map(|value| Self::wrap(scope, value.get(), span))
                    .collect();
                Self::new_vector(scope, items, span.clone())
            }
            value => Self::new_wrapped(scope, value.into_value(scope), Span::default()),
        }
    }

    pub fn unwrap(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        match self.kind() {
            SyntaxKind::Wrapped { value, .. } => *value,
            SyntaxKind::List { list, .. } => {
                let (last, rest) = list.split_last().unwrap();
                let mut cdr = last.unwrap(scope);
                for item in rest.iter().rev() {
                    let car = item.unwrap(scope);
                    cdr = Value::cons(scope, car, cdr);
                }
                cdr
            }
            SyntaxKind::Vector { vector, .. } => {
                let items = vector.iter().map(|item| item.unwrap(scope));
                Value::new(scope, items.collect::<Vec<_>>())
            }
            SyntaxKind::Identifier { .. } => Value::from(self.clone()),
        }
    }

    pub fn datum_to_syntax(
        scope: &GcScope<'gc>,
        scopes: &BTreeSet<Scope>,
        value: Value<'gc>,
        span: &Span,
    ) -> Self {
        match value.unpack() {
            UnpackedValue::Pair(pair) => {
                let (mut car, mut cdr) = pair.into();
                let mut items = vec![Self::datum_to_syntax(scope, scopes, car, span)];
                let list_span = loop {
                    match cdr.unpack() {
                        UnpackedValue::Pair(pair) => {
                            (car, cdr) = pair.into();
                            items.push(Self::datum_to_syntax(scope, scopes, car, span));
                        }
                        UnpackedValue::Record(rec)
                            if let Some(syn) = rec.cast::<SyntaxKind<'static>>() =>
                        {
                            let syn = Self(syn).add_scopes(scope, scopes);
                            match syn.kind() {
                                SyntaxKind::List { list, span } => {
                                    items.extend(list.iter().cloned());
                                    break span.clone();
                                }
                                _ => {
                                    items.push(syn);
                                    break span.clone();
                                }
                            }
                        }
                        _ => {
                            items.push(Self::datum_to_syntax(scope, scopes, cdr, span));
                            break span.clone();
                        }
                    }
                };
                Self::new_list(scope, items, list_span)
            }
            UnpackedValue::Record(rec) if let Some(vec) = rec.cast::<VecInner>() => {
                let items: Vec<_> = vec
                    .vec
                    .iter()
                    .map(|value| Self::datum_to_syntax(scope, scopes, value.get(), span))
                    .collect();
                Self::new_vector(scope, items, Span::default())
            }
            UnpackedValue::Record(rec) if let Some(syn) = rec.cast::<SyntaxKind<'static>>() => {
                Self(syn).add_scopes(scope, scopes)
            }
            UnpackedValue::Symbol(sym) => Self::from_ident(
                scope,
                Identifier {
                    sym,
                    scopes: scopes.clone(),
                },
                Span::default(),
            ),
            value => Self::new_wrapped(scope, value.into_value(scope), span.clone()),
        }
    }

    pub fn syntax_to_datum(scope: &GcScope<'gc>, value: Value<'gc>) -> Value<'gc> {
        match value.unpack() {
            UnpackedValue::Pair(pair) => {
                let (car, cdr) = pair.into();
                Value::cons(
                    scope,
                    Self::syntax_to_datum(scope, car),
                    Self::syntax_to_datum(scope, cdr),
                )
            }
            UnpackedValue::Record(rec) if let Some(vec) = rec.cast::<VecInner>() => Value::new(
                scope,
                vec.vec
                    .iter()
                    .map(ValueSlot::get)
                    .map(|value| Self::syntax_to_datum(scope, value))
                    .collect::<Vec<_>>(),
            ),
            UnpackedValue::Record(rec) if let Some(syn) = rec.cast::<SyntaxKind<'static>>() => {
                let syn = Self(syn);
                match syn.kind() {
                    SyntaxKind::Identifier { ident, .. } => Value::immediate_from(ident.sym),
                    SyntaxKind::Wrapped { value, .. } => *value,
                    _ => Self::syntax_to_datum(scope, syn.unwrap(scope)),
                }
            }
            unpacked => unpacked.into_value(scope),
        }
    }

    /// Parses all of `s`. A pause waits for the end of the scope, so use
    /// [`Self::from_text`] for a text of any size.
    pub fn from_str(
        scope: &GcScope<'gc>,
        s: &str,
        file_name: Option<&str>,
    ) -> Result<Self, ParseSyntaxError> {
        let span = Span::new(file_name.unwrap_or("<unknown>"));
        let handle = with_text(scope, s.as_bytes().to_vec(), |session| {
            poll_immediate(Parser::new(session, span).all_sexprs())
        })?;
        Ok(handle.read(scope))
    }

    /// As [`Self::from_str`], but a pause can occur during the parse.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    pub fn from_text(
        m: &mut Mutator,
        s: &str,
        file_name: Option<&str>,
    ) -> Result<RootedSyntax, ParseSyntaxError> {
        let span = Span::new(file_name.unwrap_or("<unknown>"));
        with_text_outside(m, s.as_bytes().to_vec(), |session| {
            poll_immediate(Parser::new(session, span).all_sexprs())
        })
    }

    /// Returns true if the syntax item is a list with a car that is an
    /// identifier equal to the passed argument.
    pub(crate) fn has_car(&self, car: &str) -> bool {
        matches!(
            self.as_list(),
            Some([head, ..]) if head.as_ident().is_some_and(|ident| ident == car)
        )
    }

    pub fn short_display(&self) -> String {
        let s = format!("{self:?}");
        if s.len() > 80 {
            format!("{}...", &s[..s.floor_char_boundary(77)])
        } else {
            s
        }
    }

    pub fn span(&self) -> &Span {
        self.kind().span()
    }

    pub fn as_ident(&self) -> Option<&Identifier> {
        if let SyntaxKind::Identifier { ident, .. } = self.kind() {
            Some(ident)
        } else {
            None
        }
    }

    pub fn as_list(&self) -> Option<&[Syntax<'gc>]> {
        if let SyntaxKind::List { list, .. } = self.kind() {
            Some(list)
        } else {
            None
        }
    }

    pub fn as_vector(&self) -> Option<&[Syntax<'gc>]> {
        if let SyntaxKind::Vector { vector, .. } = self.kind() {
            Some(vector)
        } else {
            None
        }
    }

    pub fn is_list(&self) -> bool {
        matches!(self.kind(), SyntaxKind::List { .. })
    }

    pub fn car(&self) -> Option<&Syntax<'gc>> {
        self.as_list().and_then(|list| list.first())
    }

    pub fn is_vector(&self) -> bool {
        matches!(self.kind(), SyntaxKind::Vector { .. })
    }

    pub fn is_identifier(&self) -> bool {
        matches!(self.kind(), SyntaxKind::Identifier { .. })
    }

    pub fn is_null(&self) -> bool {
        matches!(self.kind(), SyntaxKind::Wrapped { value, .. } if value.is_null())
    }
}

impl fmt::Debug for Syntax<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.kind().fmt(f)
    }
}

impl<'gc> From<Syntax<'gc>> for Value<'gc> {
    #[inline]
    fn from(s: Syntax<'gc>) -> Self {
        Value::from(s.0)
    }
}

impl<'gc> IntoValue<'gc> for Syntax<'gc> {
    #[inline]
    fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(self)
    }
}

impl<'gc> From<&Value<'gc>> for Option<Syntax<'gc>> {
    #[inline]
    fn from(value: &Value<'gc>) -> Self {
        Some(Syntax(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Syntax<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> TryFrom<Value<'gc>> for Syntax<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Self::try_from(&value)
    }
}

impl RootedType for Syntax<'static> {
    type Scoped<'gc> = Syntax<'gc>;
}

pub type RootedSyntax = Rooted<Syntax<'static>>;

/// Unpacked view of a [`RootedSyntax`] for inspecting syntax outside a [`GcScope`].
pub enum RootedSyntaxKind {
    Wrapped {
        value: RootedValue,
        span: Span,
    },
    List {
        list: Vec<RootedSyntax>,
        span: Span,
    },
    Vector {
        vector: Vec<RootedSyntax>,
        span: Span,
    },
    Identifier {
        ident: Identifier,
        span: Span,
    },
}

impl RootedSyntax {
    pub fn unpack(&self, m: &mut Mutator) -> RootedSyntaxKind {
        m.enter(|scope| match self.read(scope).kind() {
            SyntaxKind::Wrapped { value, span } => RootedSyntaxKind::Wrapped {
                value: value.root(scope),
                span: span.clone(),
            },
            SyntaxKind::List { list, span } => RootedSyntaxKind::List {
                list: list.iter().map(|item| item.root(scope)).collect(),
                span: span.clone(),
            },
            SyntaxKind::Vector { vector, span } => RootedSyntaxKind::Vector {
                vector: vector.iter().map(|item| item.root(scope)).collect(),
                span: span.clone(),
            },
            SyntaxKind::Identifier { ident, span } => RootedSyntaxKind::Identifier {
                ident: ident.clone(),
                span: span.clone(),
            },
        })
    }

    pub fn add_scope(&mut self, m: &mut Mutator, scope: Scope) {
        *self = m.enter(|gc| self.read(gc).add_scope(gc, scope).root(gc));
    }

    pub fn flip_scope(&mut self, m: &mut Mutator, scope: Scope) {
        *self = m.enter(|gc| self.read(gc).flip_scope(gc, scope).root(gc));
    }

    pub fn remove_scope(&mut self, m: &mut Mutator, scope: Scope) {
        *self = m.enter(|gc| self.read(gc).remove_scope(gc, scope).root(gc));
    }

    pub(crate) fn add_scope_all(m: &mut Mutator, items: &mut [RootedSyntax], scope: Scope) {
        m.enter(|gc| {
            for item in items {
                *item = item.read(gc).add_scope(gc, scope).root(gc);
            }
        });
    }

    pub fn is_null(&self, m: &mut Mutator) -> bool {
        m.enter(|scope| self.read(scope).is_null())
    }

    pub fn span(&self, m: &mut Mutator) -> Span {
        m.enter(|scope| self.read(scope).span().clone())
    }

    pub fn short_display(&self) -> String {
        unsafe { with_any_scope(|scope| self.read(scope).short_display()) }
    }

    pub fn as_ident(&self, m: &mut Mutator) -> Option<Identifier> {
        m.enter(|scope| self.read(scope).as_ident().cloned())
    }

    pub fn as_list(&self, m: &mut Mutator) -> Option<Vec<RootedSyntax>> {
        m.enter(|scope| {
            self.read(scope)
                .as_list()
                .map(|list| list.iter().map(|item| item.root(scope)).collect())
        })
    }

    pub fn car(&self, m: &mut Mutator) -> Option<RootedSyntax> {
        m.enter(|scope| self.read(scope).car().map(|item| item.root(scope)))
    }

    #[maybe_async]
    fn apply_transformer(
        &self,
        m: &mut Mutator,
        transformer: &RootedProcedure,
    ) -> Result<Expansion, Exception> {
        // Create a new scope for the expansion
        let intro_scope = Scope::new();

        // Apply the new scope to the input
        let (input, span) = m.enter(|scope| {
            let syn = self.read(scope);
            let span = syn.span().clone();
            let input = syn.add_scope(scope, intro_scope);
            (Value::from(input).root(scope), span)
        });

        // Call the transformer with the input:
        let output = maybe_await!(m.call(transformer, &[input]))?.expect1()?;
        let output = m.enter(|scope| {
            Syntax::wrap(scope, output.read(scope), &span)
                .flip_scope(scope, intro_scope)
                .root(scope)
        });

        Ok(Expansion::Expanded(output))
    }

    #[cfg(not(feature = "async"))]
    fn expand_once(&self, m: &mut Mutator, env: &Environment) -> Result<Expansion, Exception> {
        self.expand_once_inner(m, env)
    }

    #[cfg(feature = "async")]
    fn expand_once<'a>(
        &'a self,
        m: &'a mut Mutator,
        env: &'a Environment,
    ) -> BoxFuture<'a, Result<Expansion, Exception>> {
        Box::pin(self.expand_once_inner(m, env))
    }

    #[maybe_async]
    fn expand_once_inner(
        &self,
        m: &mut Mutator,
        env: &Environment,
    ) -> Result<Expansion, Exception> {
        enum Head {
            List {
                first: Identifier,
                second: Option<Identifier>,
            },
            Ident(Identifier),
            None,
        }

        let head = m.enter(|scope| match self.read(scope).kind() {
            SyntaxKind::List { list, .. } => {
                let Some(first) = list.first().and_then(Syntax::as_ident).cloned() else {
                    return Head::None;
                };
                let second = list.get(1).and_then(Syntax::as_ident).cloned();
                Head::List { first, second }
            }
            SyntaxKind::Identifier { ident, .. } => Head::Ident(ident.clone()),
            _ => Head::None,
        });

        match head {
            Head::List { first, second } => {
                if let Some(binding) = first.resolve() {
                    if let Some(transformer) = maybe_await!(env.lookup_keyword(m, binding))? {
                        return maybe_await!(self.apply_transformer(m, &transformer));
                    } else if let Some(Primitive::Set) = env.lookup_primitive(binding)
                        && let Some(ident) = second
                    {
                        // Check for set! macro
                        // Look for a variable transformer
                        if let Some(binding) = ident.resolve()
                            && let Some(transformer) = maybe_await!(env.lookup_keyword(m, binding))?
                        {
                            if !m.enter(|scope| transformer.read(scope).is_variable_transformer()) {
                                return Err(Exception::error(format!(
                                    "{} is not a variable transformer",
                                    ident.sym
                                )));
                            }
                            return maybe_await!(self.apply_transformer(m, &transformer));
                        }
                    }
                }
            }
            Head::Ident(ident) => {
                if let Some(binding) = ident.resolve()
                    && let Some(transformer) = maybe_await!(env.lookup_keyword(m, binding))?
                {
                    return maybe_await!(self.apply_transformer(m, &transformer));
                }
            }
            Head::None => (),
        }
        Ok(Expansion::Unexpanded)
    }

    /// Fully expand the outermost syntax object.
    #[maybe_async]
    pub(crate) fn expand(
        mut self,
        m: &mut Mutator,
        env: &Environment,
    ) -> Result<RootedSyntax, Exception> {
        loop {
            match maybe_await!(self.expand_once(m, env)) {
                Ok(Expansion::Unexpanded) => {
                    return Ok(self);
                }
                Ok(Expansion::Expanded(syntax)) => {
                    self = syntax;
                }
                Err(condition) => {
                    return Err(condition.add_condition(SyntaxViolation::new(self, None)));
                }
            }
        }
    }
}

pub(crate) enum Expansion {
    /// Syntax remained unchanged after expansion
    Unexpanded,
    /// Syntax was expanded, producing a new expansion context
    Expanded(RootedSyntax),
}

#[derive(Clone, Trace, PartialEq, Eq, Hash)]
pub struct Identifier {
    pub(crate) sym: Symbol,
    pub(crate) scopes: BTreeSet<Scope>,
}

impl fmt::Debug for Identifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} ({:?})", self.sym, self.scopes)
    }
}

impl Identifier {
    pub fn new(name: &str) -> Self {
        Self {
            sym: Symbol::intern(name),
            scopes: BTreeSet::new(),
        }
    }

    pub fn symbol(&self) -> Symbol {
        self.sym
    }

    pub fn from_symbol(sym: Symbol, scope: Scope) -> Self {
        Self {
            sym,
            scopes: BTreeSet::from([scope]),
        }
    }

    pub fn add_scope(&mut self, scope: Scope) {
        self.scopes.insert(scope);
    }

    pub fn remove_scope(&mut self, scope: Scope) {
        self.scopes.remove(&scope);
    }

    pub fn flip_scope(&mut self, scope: Scope) {
        if self.scopes.contains(&scope) {
            self.scopes.remove(&scope);
        } else {
            self.scopes.insert(scope);
        }
    }

    pub fn free_identifier_equal(&self, rhs: &Self) -> bool {
        match (self.resolve(), rhs.resolve()) {
            (Some(lhs), Some(rhs)) => lhs == rhs,
            (None, None) => self.sym == rhs.sym,
            _ => false,
        }
    }

    pub fn resolve(&self) -> Option<Binding> {
        resolve(self)
    }

    pub(crate) fn bind(&self) -> Binding {
        if let Some(binding) = self.resolve() {
            binding
        } else {
            self.new_bind()
        }
    }

    pub(crate) fn new_bind(&self) -> Binding {
        let new_binding = Binding::new();
        add_binding(self.clone(), new_binding);
        new_binding
    }
}

impl PartialEq<str> for Identifier {
    fn eq(&self, rhs: &str) -> bool {
        self.sym.to_str().as_ref() == rhs
    }
}

impl<'gc> From<&Value<'gc>> for Option<Identifier> {
    fn from(value: &Value<'gc>) -> Self {
        if let Some(syn) = value.cast::<Syntax>()
            && let SyntaxKind::Identifier { ident, .. } = syn.kind()
        {
            Some(ident.clone())
        } else {
            None
        }
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Identifier {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        match Option::<Identifier>::from(value) {
            Some(ident) => Ok(ident),
            None => Err(Exception::type_error("identifier", &value.type_name())),
        }
    }
}

impl<'gc> TryFrom<Value<'gc>> for Identifier {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Self::try_from(&value)
    }
}

#[define(name = "syntax->datum", lib = "(rnrs syntax-case builtins (6))")]
pub fn syntax_to_datum<'gc>(scope: &GcScope<'gc>, value: Value<'gc>) -> Value<'gc> {
    // This is quite slow and could be improved
    Syntax::syntax_to_datum(scope, value)
}

#[define(name = "datum->syntax", lib = "(rnrs syntax-case builtins (6))")]
pub fn datum_to_syntax<'gc>(
    scope: &GcScope<'gc>,
    template_id: Identifier,
    datum: Value<'gc>,
) -> Syntax<'gc> {
    Syntax::datum_to_syntax(scope, &template_id.scopes, datum, &Span::default())
}

#[define(name = "identifier?", lib = "(rnrs syntax-case builtins (6))")]
pub fn identifier_pred(obj: Value) -> bool {
    obj.cast::<Identifier>().is_some()
}

#[define(name = "bound-identifier=?", lib = "(rnrs syntax-case builtins (6))")]
pub fn bound_identifier_eq_pred(id1: Identifier, id2: Identifier) -> bool {
    id1 == id2
}

#[define(name = "free-identifier=?", lib = "(rnrs syntax-case builtins (6))")]
pub fn free_identifier_eq_pred(id1: Identifier, id2: Identifier) -> bool {
    id1.free_identifier_equal(&id2)
}

#[define(name = "generate-temporaries", lib = "(rnrs syntax-case builtins (6))")]
pub fn generate_temporaries<'gc>(
    scope: &GcScope<'gc>,
    list: Value<'gc>,
) -> Result<Value<'gc>, Exception> {
    let wrapped = Syntax::wrap(scope, list, &Span::default());
    let length = if let Some(list) = wrapped.as_list()
        && list.last().unwrap().is_null()
    {
        list.len() - 1
    } else {
        return Err(Exception::error("expected proper list"));
    };

    let mut temporaries = Value::null();
    for _ in 0..length {
        let ident = Syntax::from_ident(
            scope,
            Identifier {
                sym: Symbol::gensym(),
                scopes: BTreeSet::new(),
            },
            Span::default(),
        );
        temporaries = Value::cons(scope, Value::from(ident), temporaries);
    }

    Ok(temporaries)
}

#[define(name = "syntax-violation", lib = "(rnrs base builtins (6))")]
pub fn syntax_violation<'gc>(
    scope: &GcScope<'gc>,
    who: Value<'gc>,
    message: Value<'gc>,
    form: Value<'gc>,
    subform: Option<Value<'gc>>,
) -> Result<(), Exception> {
    let mut conditions = Vec::new();
    if who.is_true() {
        conditions.push(Value::from(Who::new(scope, who)));
    } else if let Some(syntax) = form.cast::<Syntax>() {
        let who = if let Some(ident) = syntax.as_ident() {
            Some(ident.sym)
        } else if let Some([head, ..]) = syntax.as_list()
            && let Some(ident) = head.as_ident()
        {
            Some(ident.sym)
        } else {
            None
        };
        conditions.push(Value::from(Who::new(scope, Value::new(scope, who))));
    }
    conditions.push(Value::new(scope, Message::new(message)));
    conditions.push(Value::from(SyntaxViolation::new_from_values(
        scope, form, subform,
    )));
    Err(Exception::new(
        scope,
        Value::new(scope, CompoundCondition(conditions)),
    ))
}

#[cfg(all(test, not(feature = "async")))]
mod tests {
    use super::*;
    use crate::{env::TopLevelEnvironment, runtime::Runtime};

    #[test]
    fn circular_syntax_list_and_vector_share_labels() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs))
                    (define-record-type box (fields (mutable val)))
                    (let ((b (make-box #f)))
                      (let ((s (datum->syntax #'x b)))
                        (box-val-set! b s)
                        (values (datum->syntax #'x (list s))
                                (datum->syntax #'x (vector s)))))";
        let values = env.eval(m, true, code).unwrap();
        m.enter(|scope| {
            let list_fmt = format!("{}", values[0].read(scope));
            assert_eq!(list_fmt.matches("#0=").count(), 1, "list: {list_fmt}");
            assert_eq!(list_fmt.matches("#0#").count(), 1, "list: {list_fmt}");
            let vec_fmt = format!("{}", values[1].read(scope));
            assert_eq!(vec_fmt.matches("#0=").count(), 1, "vec: {vec_fmt}");
            assert_eq!(vec_fmt.matches("#0#").count(), 1, "vec: {vec_fmt}");
        });
    }

    #[test]
    fn short_display_handles_multibyte_utf8() {
        let text = format!("{}é{}", "a".repeat(76), "b".repeat(10));
        Runtime::handle().mutator().enter(|scope| {
            let syn = Syntax::new_identifier(scope, &text, Span::default());
            let shown = syn.short_display();
            assert!(shown.ends_with("..."));
            assert!(shown.len() <= 80);
        });
    }
}
