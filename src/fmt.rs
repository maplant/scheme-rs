use std::fmt::{self, Write};

use indexmap::{IndexMap, IndexSet};

use crate::{
    gc::{GcScope, with_any_scope},
    symbols::Symbol,
    syntax::SyntaxKind,
    value::{UnpackedValue, Value, ValueType},
    vectors::VecInner,
};

#[derive(Copy, Clone, Debug)]
pub enum Mode {
    Display,
    Write,
}

pub struct Formatter<'gc, 'a> {
    scope: GcScope<'gc>,
    f: &'a mut (dyn Write + 'a),
    labels: IndexMap<Value<'gc>, bool>,
    mode: Mode,
    // TODO: depth
}

impl<'gc, 'a> Formatter<'gc, 'a> {
    pub fn new(
        scope: &GcScope<'gc>,
        root: &Value<'gc>,
        mode: Mode,
        f: &'a mut std::fmt::Formatter<'_>,
    ) -> Self {
        let mut circular_values = IndexSet::default();
        determine_circularity(scope, root, &mut IndexSet::default(), &mut circular_values);
        let labels = circular_values.into_iter().map(|k| (k, false)).collect();
        Self {
            scope: scope.clone(),
            mode,
            labels,
            f,
        }
    }

    pub fn scope(&self) -> GcScope<'gc> {
        self.scope.clone()
    }

    pub fn mode(&self) -> Mode {
        self.mode
    }

    pub fn fmt_list(&mut self, car: &Value<'gc>, cdr: &Value<'gc>) -> fmt::Result {
        match cdr.type_of() {
            ValueType::Pair | ValueType::Null => (),
            _ => {
                // This is not a proper list
                write!(self.f, "(")?;
                self.fmt_value(car)?;
                write!(self.f, " . ")?;
                self.fmt_value(cdr)?;
                write!(self.f, ")")?;
                return Ok(());
            }
        }

        write!(self.f, "(")?;
        self.fmt_value(car)?;
        let mut stack = vec![*cdr];

        while let Some(head) = stack.pop() {
            if let Some((idx, _, seen)) = self.labels.get_full_mut(&head) {
                if *seen {
                    write!(self.f, " . #{idx}#")?;
                    continue;
                } else {
                    write!(self.f, " #{idx}=")?;
                    *seen = true;
                }
            }
            match &*head.unpacked_ref() {
                UnpackedValue::Null => {
                    if !stack.is_empty() {
                        write!(self.f, " ()")?;
                    }
                }
                UnpackedValue::Pair(pair) => {
                    let (car, cdr) = pair.clone().into();
                    write!(self.f, " ")?;
                    self.fmt_value(&car)?;
                    stack.push(cdr);
                }
                _ => {
                    write!(self.f, " ")?;
                    if stack.is_empty() {
                        write!(self.f, ". ")?;
                    }
                    self.fmt_value(&head)?;
                }
            }
        }

        write!(self.f, ")")
    }

    pub fn fmt_record<'b>(&'b mut self, name: Symbol) -> FmtRecord<'gc, 'b, 'a> {
        FmtRecord {
            name: Some(name),
            f: self,
        }
    }

    pub(crate) fn fmt_with_label(
        &mut self,
        value: &Value<'gc>,
        f: impl FnOnce(&mut Self) -> fmt::Result,
    ) -> fmt::Result {
        if let Some((idx, _, seen)) = self.labels.get_full_mut(value) {
            if *seen {
                write!(self.f, "#{idx}#")?;
                return Ok(());
            } else {
                write!(self.f, "#{idx}=")?;
                *seen = true;
            }
        }
        f(self)
    }

    pub fn fmt_value(&mut self, value: &Value<'gc>) -> fmt::Result {
        self.fmt_with_label(value, |this| match this.mode {
            Mode::Display => this.display_value(value),
            Mode::Write => this.write_value(value),
        })
    }

    fn display_value(&mut self, value: &Value<'gc>) -> fmt::Result {
        match &*value.unpacked_ref() {
            UnpackedValue::Undefined => write!(self.f, "<undefined>"),
            UnpackedValue::Null => write!(self.f, "()"),
            UnpackedValue::Boolean(true) => write!(self.f, "#t"),
            UnpackedValue::Boolean(false) => write!(self.f, "#f"),
            UnpackedValue::Number(number) => write!(self.f, "{number}"),
            UnpackedValue::Character(c) => write!(self.f, "#\\{c}"),
            UnpackedValue::Symbol(symbol) => write!(self.f, "{symbol}"),
            UnpackedValue::Pair(pair) => {
                let (car, cdr) = pair.clone().into();
                self.fmt_list(&car, &cdr)
            }
            UnpackedValue::Procedure(_) => write!(self.f, "<procedure>"),
            UnpackedValue::Record(record) => record.fmt(self),
            UnpackedValue::Cell(cell) => self.fmt_value(&cell.get()),
            UnpackedValue::ReturnAddress(_) => write!(self.f, "%return-address"),
        }
    }

    fn write_value(&mut self, value: &Value<'gc>) -> fmt::Result {
        match &*value.unpacked_ref() {
            UnpackedValue::Undefined => write!(self.f, "<undefined>"),
            UnpackedValue::Null => write!(self.f, "()"),
            UnpackedValue::Boolean(true) => write!(self.f, "#t"),
            UnpackedValue::Boolean(false) => write!(self.f, "#f"),
            UnpackedValue::Number(number) => write!(self.f, "{number}"),
            UnpackedValue::Character(c) => write!(self.f, "#\\{c}"),
            UnpackedValue::Symbol(symbol) => write!(self.f, "{symbol}"),
            UnpackedValue::Pair(pair) => {
                let (car, cdr) = pair.clone().into();
                self.fmt_list(&car, &cdr)
            }
            UnpackedValue::Procedure(proc) => write!(self.f, "#<procedure {proc:?}>"),
            UnpackedValue::Record(record) => record.fmt(self),
            UnpackedValue::Cell(cell) => self.fmt_value(&cell.get()),
            UnpackedValue::ReturnAddress(_) => write!(self.f, "%return-address"),
        }
    }

    pub fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> fmt::Result {
        self.f.write_fmt(args)
    }
}

impl<'gc> Write for Formatter<'gc, '_> {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        self.f.write_str(s)
    }

    fn write_char(&mut self, c: char) -> fmt::Result {
        self.f.write_char(c)
    }

    fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> fmt::Result {
        self.f.write_fmt(args)
    }
}

pub struct FmtRecord<'gc, 'a, 'b> {
    name: Option<Symbol>,
    f: &'a mut Formatter<'gc, 'b>,
}

impl<'gc> FmtRecord<'gc, '_, '_> {
    pub fn entry(&mut self, name: Symbol, value: &Value<'gc>) -> fmt::Result {
        if let Some(record_name) = self.name.take() {
            write!(self.f, "#<{record_name}")?;
        }
        write!(self.f, " {name}: ")?;
        self.f.fmt_value(value)
    }

    pub fn finish(&mut self) -> fmt::Result {
        if let Some(record_name) = self.name.take() {
            write!(self.f, "#{record_name}")
        } else {
            write!(self.f, ">")
        }
    }
}

/// Determines which children of the given list are circular, i.e. have children
/// that refer to back to them. This is just a depth-first search.
fn determine_circularity<'gc>(
    scope: &GcScope<'gc>,
    curr: &Value<'gc>,
    visited: &mut IndexSet<Value<'gc>>,
    circular: &mut IndexSet<Value<'gc>>,
) {
    if visited.contains(curr) {
        circular.insert(*curr);
        return;
    }

    visited.insert(*curr);

    match (*curr).unpack() {
        UnpackedValue::Pair(pair) => {
            let (car, cdr) = pair.into();
            determine_circularity(scope, &car, visited, circular);
            determine_circularity(scope, &cdr, visited, circular);
        }
        UnpackedValue::Record(rec) if let Some(vec) = rec.cast::<VecInner>() => {
            for item in vec.vec.iter() {
                determine_circularity(scope, &item.get(), visited, circular);
            }
        }
        UnpackedValue::Record(rec) if let Some(syn) = rec.cast::<SyntaxKind<'static>>() => {
            match syn.as_ref() {
                SyntaxKind::Wrapped { value, .. } => {
                    determine_circularity(scope, value, visited, circular);
                }
                SyntaxKind::List { list, .. } => {
                    for item in list.iter() {
                        determine_circularity(scope, &Value::from(item.clone()), visited, circular);
                    }
                }
                SyntaxKind::Vector { vector, .. } => {
                    for item in vector.iter() {
                        determine_circularity(scope, &Value::from(item.clone()), visited, circular);
                    }
                }
                SyntaxKind::Identifier { .. } => (),
            }
        }
        UnpackedValue::Record(rec) => {
            for (_, value) in rec.iter_all_fields(scope) {
                determine_circularity(scope, &value, visited, circular);
            }
        }
        _ => (),
    }

    visited.swap_remove(curr);
}

impl<'gc> fmt::Display for Value<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        unsafe {
            with_any_scope(|scope| Formatter::new(scope, self, Mode::Display, f).fmt_value(self))
        }
    }
}

impl<'gc> fmt::Debug for Value<'gc> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        unsafe {
            with_any_scope(|scope| Formatter::new(scope, self, Mode::Write, f).fmt_value(self))
        }
    }
}
