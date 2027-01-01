use crate::{
    HashMap, HashSet,
    ast::{Expression, ParseContext},
    env::{Binding, Environment, Local, Scope, add_binding},
    exceptions::Exception,
    gc::{GcScope, Mutator, RootedValue, Trace},
    proc::{Execution, Procedure},
    records::{Embeddable, Embedded},
    registry::define,
    runtime::scope_of,
    symbols::Symbol,
    syntax::{Identifier, RootedSyntax, Span, Syntax, SyntaxKind},
    value::Value,
};
use scheme_rs_macros::{maybe_async, maybe_await, runtime_fn};

mod error {
    use crate::exceptions::{Message, SyntaxViolation};

    use super::*;

    pub(super) fn no_pattern_variables_in_template<'gc>(
        scope: &GcScope<'gc>,
        form: &Syntax<'gc>,
    ) -> Exception {
        Exception::from((
            Message::new("no pattern variables in template"),
            SyntaxViolation::new(form.root(scope), None),
        ))
    }
    pub(super) fn too_few_ellipsis<'gc>(
        scope: &GcScope<'gc>,
        sym: Symbol,
        form: &Syntax<'gc>,
    ) -> Exception {
        Exception::from((
            Message::new(format!("too few ellipsis for pattern variable {sym}")),
            SyntaxViolation::new(form.root(scope), None),
        ))
    }

    pub(super) fn too_many_ellipsis<'gc>(
        scope: &GcScope<'gc>,
        sym: Symbol,
        form: &Syntax<'gc>,
    ) -> Exception {
        Exception::from((
            Message::new(format!("too many ellipsis for pattern variable {sym}")),
            SyntaxViolation::new(form.root(scope), None),
        ))
    }

    pub(super) fn ellipsis_length_mismatch() -> Exception {
        Exception::error("pattern variables in an ellipsis differ in length")
    }

    pub(super) fn multiple_ellipsis_at_same_level<'gc>(
        scope: &GcScope<'gc>,
        form: &Syntax<'gc>,
    ) -> Exception {
        Exception::from((
            Message::new("misplaced ellipsis in pattern"),
            SyntaxViolation::new(form.root(scope), None),
        ))
    }
}

#[derive(Clone, Trace, Debug)]
pub struct SyntaxRule {
    /// A [`Pattern`].
    pub pattern: RootedValue,
    pub binds: Local,
    pub fender: Option<Expression>,
    pub output_expression: Expression,
}

impl SyntaxRule {
    #[maybe_async]
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn compile(
        m: &mut Mutator,
        ctxt: &ParseContext,
        keywords: &HashSet<&Identifier>,
        pattern: &RootedSyntax,
        fender: Option<&RootedSyntax>,
        output_expression: &RootedSyntax,
        env: &Environment,
        mutable_vars: &mut HashSet<Local>,
        ellipsis: Symbol,
    ) -> Result<Self, Exception> {
        let mut variables = HashMap::default();
        let pattern_scope = Scope::new();
        let pattern = m.enter(|scope| {
            let pattern = pattern.read(scope);
            let pattern = Pattern::compile(
                scope,
                &pattern,
                keywords,
                0,
                pattern_scope,
                &mut variables,
                ellipsis,
            )?;
            Ok::<_, Exception>(Value::new(scope, pattern).root(scope))
        })?;
        let binds = Local::gensym();
        let env = env.new_syntax_case_contour(pattern_scope, binds, variables);
        let ctxt = ctxt.with_ellipsis(ellipsis);
        let fender = if let Some(fender) = fender {
            let mut fender = fender.clone();
            fender.add_scope(m, pattern_scope);
            Some(maybe_await!(Expression::parse(
                m,
                &ctxt,
                fender,
                &env,
                mutable_vars
            ))?)
        } else {
            None
        };
        let mut output_expression = output_expression.clone();
        output_expression.add_scope(m, pattern_scope);
        let output_expression = maybe_await!(Expression::parse(
            m,
            &ctxt,
            output_expression,
            &env,
            mutable_vars
        ))?;
        Ok(Self {
            pattern,
            binds,
            fender,
            output_expression,
        })
    }
}

#[derive(Clone, Debug, Trace, Embeddable)]
#[scheme(name = "%pattern", sealed = true, opaque = true)]
pub enum Pattern<'gc> {
    Underscore,
    Ellipsis(Box<Pattern<'gc>>),
    List(Vec<Pattern<'gc>>),
    Vector(Vec<Pattern<'gc>>),
    Variable(Binding),
    Keyword(Identifier),
    Literal(Value<'gc>),
}

impl<'gc> Pattern<'gc> {
    pub fn compile<'a>(
        scope: &GcScope<'gc>,
        expr: &Syntax<'gc>,
        keywords: &HashSet<&'a Identifier>,
        curr_nesting_level: usize,
        pattern_scope: Scope,
        variables: &mut HashMap<Binding, usize>,
        ellipsis: Symbol,
    ) -> Result<Self, Exception> {
        Ok(match expr.kind() {
            // Allow for underscores as keywords
            SyntaxKind::Identifier { ident, .. } if keywords.contains(&ident) => {
                Self::Keyword(ident.clone())
            }
            SyntaxKind::Identifier { ident, .. } if ident.sym == "_" => Self::Underscore,
            SyntaxKind::Identifier { ident, .. } => {
                let mut ident = ident.clone();
                ident.add_scope(pattern_scope);
                let binding = Binding::new();
                add_binding(ident, binding);
                variables.insert(binding, curr_nesting_level);
                Self::Variable(binding)
            }
            SyntaxKind::List { list, .. } => Self::List(Self::compile_slice(
                scope,
                list,
                keywords,
                curr_nesting_level,
                pattern_scope,
                variables,
                ellipsis,
            )?),
            SyntaxKind::Vector { vector, .. } => Self::Vector(Self::compile_slice(
                scope,
                vector,
                keywords,
                curr_nesting_level,
                pattern_scope,
                variables,
                ellipsis,
            )?),
            SyntaxKind::Wrapped { value, .. } => Self::Literal(*value),
        })
    }

    fn compile_slice<'a>(
        scope: &GcScope<'gc>,
        mut expr: &[Syntax<'gc>],
        keywords: &HashSet<&'a Identifier>,
        curr_nesting_level: usize,
        pattern_scope: Scope,
        variables: &mut HashMap<Binding, usize>,
        ellipsis: Symbol,
    ) -> Result<Vec<Self>, Exception> {
        let mut output = Vec::new();
        let mut seen_ellipsis = false;
        loop {
            match expr {
                [] => break,
                [pattern, maybe_ellipsis, tail @ ..]
                    if maybe_ellipsis
                        .as_ident()
                        .is_some_and(|ident| ident.sym == ellipsis) =>
                {
                    if seen_ellipsis {
                        return Err(error::multiple_ellipsis_at_same_level(scope, pattern));
                    }
                    seen_ellipsis = true;
                    output.push(Self::Ellipsis(Box::new(Pattern::compile(
                        scope,
                        pattern,
                        keywords,
                        curr_nesting_level + 1,
                        pattern_scope,
                        variables,
                        ellipsis,
                    )?)));
                    expr = tail;
                }
                [head, tail @ ..] => {
                    output.push(Self::compile(
                        scope,
                        head,
                        keywords,
                        curr_nesting_level,
                        pattern_scope,
                        variables,
                        ellipsis,
                    )?);
                    expr = tail;
                }
            }
        }
        Ok(output)
    }

    /// All pattern variables bound by this pattern, at any ellipsis depth.
    fn variables(&self, out: &mut HashSet<Binding>) {
        match self {
            Self::Variable(binding) => {
                out.insert(*binding);
            }
            Self::Ellipsis(pattern) => pattern.variables(out),
            Self::List(patterns) | Self::Vector(patterns) => {
                patterns.iter().for_each(|pattern| pattern.variables(out))
            }
            Self::Underscore | Self::Keyword(_) | Self::Literal(_) => (),
        }
    }

    fn matches(&self, scope: &GcScope<'gc>, expr: &Syntax<'gc>, env: &mut MatchEnv<'gc>) -> bool {
        match self {
            Self::Underscore => !expr.is_null(),
            Self::Variable(binding) => {
                assert!(
                    env.binds
                        .insert(*binding, Match::Leaf(expr.clone()))
                        .is_none()
                );
                true
            }
            Self::Literal(lhs) => {
                if let SyntaxKind::Wrapped { value: rhs, .. } = expr.kind() {
                    lhs.equal(rhs)
                } else {
                    false
                }
            }
            Self::Keyword(lhs) => {
                if let SyntaxKind::Identifier { ident: rhs, .. } = expr.kind() {
                    lhs.free_identifier_equal(rhs)
                } else {
                    false
                }
            }
            Self::List(list) => match_list(scope, list, expr, env),
            Self::Vector(vec) => match_vec(scope, vec, expr, env),
            // We shouldn't ever see this outside of lists
            Self::Ellipsis(_) => unreachable!(),
        }
    }
}

fn match_ellipsis<'gc>(
    scope: &GcScope<'gc>,
    patterns: &[Pattern<'gc>],
    exprs: &[Syntax<'gc>],
    env: &mut MatchEnv<'gc>,
) -> bool {
    // The ellipsis gets to consume any extra items, thus the difference:
    let Some(extra_items) = (exprs.len() + 1).checked_sub(patterns.len()) else {
        return false;
    };

    let mut expr_iter = exprs.iter();
    for pattern in patterns.iter() {
        if let Pattern::Ellipsis(muncher) = pattern {
            let mut vars = HashSet::default();
            muncher.variables(&mut vars);
            let mut matched_vars: HashMap<Binding, Vec<_>> =
                vars.into_iter().map(|var| (var, Vec::new())).collect();

            for _ in 0..extra_items {
                let expr = expr_iter.next().unwrap();
                let mut sub = MatchEnv::default();
                if !muncher.matches(scope, expr, &mut sub) {
                    return false;
                }
                for (binding, m) in sub.binds.into_iter() {
                    matched_vars.entry(binding).or_default().push(m);
                }
            }

            for (binding, seq) in matched_vars.into_iter() {
                env.binds.insert(binding, Match::Seq(seq));
            }
        } else {
            // Otherwise, match the pattern normally
            let expr = expr_iter.next().unwrap();
            if !pattern.matches(scope, expr, env) {
                return false;
            }
        }
    }

    assert!(expr_iter.next().is_none());

    true
}

fn match_list<'gc>(
    scope: &GcScope<'gc>,
    patterns: &[Pattern<'gc>],
    expr: &Syntax<'gc>,
    env: &mut MatchEnv<'gc>,
) -> bool {
    assert!(!patterns.is_empty());

    let exprs = match expr.kind() {
        SyntaxKind::List { list, .. } => list.as_ref(),
        SyntaxKind::Wrapped { value, .. } if value.is_null() => std::slice::from_ref(expr),
        _ => return false,
    };

    if patterns.iter().any(|p| matches!(p, Pattern::Ellipsis(_))) {
        match_ellipsis(scope, patterns, exprs, env)
    } else if let Some((cdr, head)) = patterns.split_last() {
        // The pattern is a list that contains no ellipsis.
        // Match in order until the last pattern, then match that to the nth
        // cdr.
        let mut exprs = exprs.iter();
        for pattern in head.iter() {
            let Some(expr) = exprs.next() else {
                continue;
            };
            if !pattern.matches(scope, expr, env) {
                return false;
            }
        }
        // Match the cdr:
        let exprs: Vec<_> = exprs.cloned().collect();
        match exprs.as_slice() {
            [] => false,
            [x] => cdr.matches(scope, x, env),
            _ => cdr.matches(
                scope,
                &Syntax::new_list(scope, exprs, expr.span().clone()),
                env,
            ),
        }
    } else {
        false
    }
}

fn match_vec<'gc>(
    scope: &GcScope<'gc>,
    patterns: &[Pattern<'gc>],
    expr: &Syntax<'gc>,
    env: &mut MatchEnv<'gc>,
) -> bool {
    let SyntaxKind::Vector { vector: exprs, .. } = expr.kind() else {
        return false;
    };

    let contains_ellipsis = patterns.iter().any(|p| matches!(p, Pattern::Ellipsis(_)));

    if contains_ellipsis {
        match_ellipsis(scope, patterns, exprs, env)
    } else if patterns.len() != exprs.len() {
        false
    } else {
        for (pattern, expr) in patterns.iter().zip(exprs.iter()) {
            if !pattern.matches(scope, expr, env) {
                return false;
            }
        }
        true
    }
}

#[derive(Clone, Debug, Trace)]
enum Match<'gc> {
    Leaf(Syntax<'gc>),
    Seq(Vec<Match<'gc>>),
}

#[derive(Clone, Debug, Default, Trace, Embeddable)]
#[scheme(name = "%match-env", sealed = true, opaque = true)]
pub struct MatchEnv<'gc> {
    binds: HashMap<Binding, Match<'gc>>,
}

#[derive(Debug, Trace, Embeddable)]
#[scheme(name = "%expansion-combiner", sealed = true, opaque = true)]
pub struct ExpansionCombiner {
    pub(crate) uses: HashMap<Binding, usize>,
}

#[runtime_fn]
unsafe extern "C" fn matches<'gc>(
    pattern: *const (),
    value: *const (),
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    let pattern = unsafe { Value::from_raw(pattern) };
    let pattern = pattern.try_to::<Embedded<Pattern>>().unwrap();

    let value = unsafe { Value::from_raw(value) };
    let syntax = Syntax::wrap(scope, value, &Span::default());

    let mut env = MatchEnv::default();
    if pattern.matches(scope, &syntax, &mut env) {
        Value::into_raw(Value::new(scope, env))
    } else {
        Value::into_raw(Value::immediate_from(false))
    }
}

impl ExpansionCombiner {
    fn combine_envs<'gc>(&self, envs: &[MatchEnv<'gc>]) -> MatchEnv<'gc> {
        let binds = self
            .uses
            .iter()
            .filter_map(|(binding, idx)| {
                envs[*idx]
                    .binds
                    .get(binding)
                    .map(|matched| (*binding, matched.clone()))
            })
            .collect();
        MatchEnv { binds }
    }
}

#[derive(Clone, Debug, Trace, Embeddable)]
#[scheme(name = "%template", sealed = true, opaque = true)]
pub enum Template<'gc> {
    Ellipsis(Box<Template<'gc>>),
    List(Vec<Template<'gc>>),
    Vector(Vec<Template<'gc>>),
    Variable(Binding),
    Wrapped(Syntax<'gc>),
}

impl<'gc> Template<'gc> {
    pub(crate) fn compile(
        scope: &GcScope<'gc>,
        expr: &Syntax<'gc>,
        env: &Environment,
        expansions: &mut HashMap<Binding, Local>,
        ellipsis: Symbol,
    ) -> Result<Self, Exception> {
        check_ellipsis(scope, expr, env, ellipsis)?;
        Self::compile_inner(scope, expr, env, expansions, ellipsis)
    }

    fn is_wrapped(&self) -> bool {
        matches!(self, Self::Wrapped(_))
    }

    fn new_list(scope: &GcScope<'gc>, list: Vec<Self>, span: Span) -> Self {
        if list.iter().all(Template::is_wrapped) {
            let items: Vec<_> = list
                .into_iter()
                .map(|wrapped| match wrapped {
                    Template::Wrapped(wrapped) => wrapped,
                    _ => unreachable!(),
                })
                .collect();
            Self::Wrapped(Syntax::new_list(scope, items, span))
        } else {
            Self::List(list)
        }
    }

    fn new_vector(scope: &GcScope<'gc>, vec: Vec<Self>, span: Span) -> Self {
        if vec.iter().all(Template::is_wrapped) {
            let items: Vec<_> = vec
                .into_iter()
                .map(|wrapped| match wrapped {
                    Template::Wrapped(wrapped) => wrapped,
                    _ => unreachable!(),
                })
                .collect();
            Self::Wrapped(Syntax::new_vector(scope, items, span))
        } else {
            Self::Vector(vec)
        }
    }

    fn compile_inner(
        scope: &GcScope<'gc>,
        expr: &Syntax<'gc>,
        env: &Environment,
        expansions: &mut HashMap<Binding, Local>,
        ellipsis: Symbol,
    ) -> Result<Self, Exception> {
        match expr.kind() {
            SyntaxKind::List { list, span } => {
                if let [ellipsis_syn, template, _] = list.as_ref()
                    && ellipsis_syn
                        .as_ident()
                        .is_some_and(|ident| ident.sym == ellipsis)
                {
                    Self::compile_escaped(scope, template, env, expansions)
                } else {
                    Ok(Self::new_list(
                        scope,
                        Self::compile_slice(scope, list, env, expansions, ellipsis)?,
                        span.clone(),
                    ))
                }
            }
            SyntaxKind::Vector { vector, span } => Ok(Self::new_vector(
                scope,
                Self::compile_slice(scope, vector, env, expansions, ellipsis)?,
                span.clone(),
            )),
            SyntaxKind::Identifier { ident, .. } if ident.sym == ellipsis => {
                Err(Exception::syntax(expr.root(scope), None))
            }
            SyntaxKind::Identifier { ident, .. } => {
                if let Some(binding) = ident.resolve()
                    && let Some((expansion, _)) = env.lookup_pattern_variable(binding)
                {
                    expansions.insert(binding, expansion);
                    Ok(Self::Variable(binding))
                } else {
                    Ok(Self::Wrapped(expr.clone()))
                }
            }
            SyntaxKind::Wrapped { .. } => Ok(Self::Wrapped(expr.clone())),
        }
    }

    pub(crate) fn compile_escaped(
        scope: &GcScope<'gc>,
        expr: &Syntax<'gc>,
        env: &Environment,
        expansions: &mut HashMap<Binding, Local>,
    ) -> Result<Self, Exception> {
        match expr.kind() {
            SyntaxKind::List { list, span } => Ok(Self::new_list(
                scope,
                Self::compile_slice_escaped(scope, list, env, expansions)?,
                span.clone(),
            )),
            SyntaxKind::Vector { vector, span } => Ok(Self::new_vector(
                scope,
                Self::compile_slice_escaped(scope, vector, env, expansions)?,
                span.clone(),
            )),
            SyntaxKind::Identifier { ident, .. } => {
                if let Some(binding) = ident.resolve()
                    && let Some((expansion, _)) = env.lookup_pattern_variable(binding)
                {
                    expansions.insert(binding, expansion);
                    Ok(Self::Variable(binding))
                } else {
                    Ok(Self::Wrapped(expr.clone()))
                }
            }
            SyntaxKind::Wrapped { .. } => Ok(Self::Wrapped(expr.clone())),
        }
    }

    fn compile_slice(
        scope: &GcScope<'gc>,
        mut expr: &[Syntax<'gc>],
        env: &Environment,
        expansions: &mut HashMap<Binding, Local>,
        ellipsis: Symbol,
    ) -> Result<Vec<Self>, Exception> {
        let mut output = Vec::new();
        loop {
            match expr {
                [] => break,
                [template, maybe_ellipsis, tail @ ..]
                    if maybe_ellipsis
                        .as_ident()
                        .is_some_and(|ident| ident.sym == ellipsis) =>
                {
                    let mut compiled = Self::Ellipsis(Box::new(Self::compile_inner(
                        scope, template, env, expansions, ellipsis,
                    )?));
                    let mut tail = tail;
                    while tail
                        .first()
                        .and_then(Syntax::as_ident)
                        .is_some_and(|ident| ident.sym == ellipsis)
                    {
                        compiled = Self::Ellipsis(Box::new(compiled));
                        tail = &tail[1..];
                    }
                    output.push(compiled);
                    expr = tail;
                }
                [head, tail @ ..] => {
                    output.push(Self::compile_inner(scope, head, env, expansions, ellipsis)?);
                    expr = tail;
                }
            }
        }
        Ok(output)
    }

    fn compile_slice_escaped(
        scope: &GcScope<'gc>,
        exprs: &[Syntax<'gc>],
        env: &Environment,
        expansions: &mut HashMap<Binding, Local>,
    ) -> Result<Vec<Self>, Exception> {
        exprs
            .iter()
            .map(|expr| Self::compile_escaped(scope, expr, env, expansions))
            .collect()
    }

    fn variables(&self, out: &mut HashSet<Binding>) {
        match self {
            Self::Variable(binding) => {
                out.insert(*binding);
            }
            Self::Ellipsis(template) => template.variables(out),
            Self::List(items) | Self::Vector(items) => {
                items.iter().for_each(|item| item.variables(out))
            }
            Self::Wrapped(_) => (),
        }
    }

    fn expand(&self, scope: &GcScope<'gc>, env: &MatchEnv<'gc>) -> Result<Value<'gc>, Exception> {
        match self {
            Self::Variable(binding) if let Some(Match::Leaf(syntax)) = env.binds.get(binding) => {
                Ok(syntax.unwrap(scope))
            }
            Self::Wrapped(syn) if syn.is_null() => Ok(Value::null()),
            Self::Wrapped(wrapped) => Ok(Value::from(wrapped.clone())),
            Self::List(items) => Ok(vec_to_improper_list(
                scope,
                expand_children(scope, items, env)?,
            )),
            Self::Vector(items) => Ok(Value::new(scope, expand_children(scope, items, env)?)),
            Self::Variable(_) | Self::Ellipsis(_) => unreachable!(),
        }
    }

    fn expand_ellipsis(
        &self,
        scope: &GcScope<'gc>,
        env: &MatchEnv<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        if let Self::Ellipsis(subtemplate) = self {
            subtemplate.expand_ellipsis_subtemplate(scope, env)
        } else {
            Ok(vec![self.expand(scope, env)?])
        }
    }

    fn expand_ellipsis_subtemplate(
        &self,
        scope: &GcScope<'gc>,
        env: &MatchEnv<'gc>,
    ) -> Result<Vec<Value<'gc>>, Exception> {
        let mut vars = HashSet::default();
        self.variables(&mut vars);

        let controlled = vars
            .into_iter()
            .filter(|var| matches!(env.binds.get(var), Some(Match::Seq(_))))
            .collect::<HashSet<_>>();

        let mut len = None;
        for var in &controlled {
            let Some(Match::Seq(column)) = env.binds.get(var) else {
                unreachable!()
            };
            match len {
                None => len = Some(column.len()),
                Some(n) if n != column.len() => return Err(error::ellipsis_length_mismatch()),
                _ => (),
            }
        }
        let len = len.unwrap_or(0);

        let mut output = Vec::with_capacity(len);
        for i in 0..len {
            let mut sub_env = env.clone();
            for var in &controlled {
                let Some(Match::Seq(column)) = env.binds.get(var) else {
                    unreachable!()
                };
                sub_env.binds.insert(*var, column[i].clone());
            }

            output.extend(self.expand_ellipsis(scope, &sub_env)?);
        }
        Ok(output)
    }
}

fn expand_children<'gc>(
    scope: &GcScope<'gc>,
    items: &[Template<'gc>],
    env: &MatchEnv<'gc>,
) -> Result<Vec<Value<'gc>>, Exception> {
    let mut output = Vec::new();
    for item in items {
        output.extend(item.expand_ellipsis(scope, env)?);
    }
    Ok(output)
}

fn vec_to_improper_list<'gc>(scope: &GcScope<'gc>, mut expanded: Vec<Value<'gc>>) -> Value<'gc> {
    let Some(mut output) = expanded.pop() else {
        return Value::null();
    };
    for expanded in expanded.into_iter().rev() {
        output = Value::cons(scope, expanded, output);
    }
    output
}

fn check_ellipsis<'gc>(
    scope: &GcScope<'gc>,
    expr: &Syntax<'gc>,
    env: &Environment,
    ellipsis: Symbol,
) -> Result<(), Exception> {
    let binds = match expr.kind() {
        SyntaxKind::List { list, .. } => {
            if let [ellipsis_syn, template, _] = list.as_ref()
                && ellipsis_syn
                    .as_ident()
                    .is_some_and(|ident| ident.sym == ellipsis)
            {
                check_escaped_template(template, env)
            } else {
                check_subtemplate(scope, list, env, ellipsis)?
            }
        }
        SyntaxKind::Vector { vector, .. } => check_subtemplate(scope, vector, env, ellipsis)?,
        SyntaxKind::Identifier { ident, .. } => {
            if let Some(binding) = ident.resolve()
                && let Some((_, depth)) = env.lookup_pattern_variable(binding)
                && depth != 0
            {
                return Err(error::too_few_ellipsis(scope, ident.sym, expr));
            } else {
                return Ok(());
            }
        }
        _ => return Ok(()),
    };

    if let Some((sym, _)) = binds.iter().find(|(_, depth)| *depth > 0) {
        return Err(error::too_few_ellipsis(scope, *sym, expr));
    }
    let has_proper_pattern_var = binds.iter().any(|(_, depth)| *depth == 0);
    if !has_proper_pattern_var && let Some((sym, _)) = binds.iter().find(|(_, depth)| *depth < 0) {
        return Err(error::too_many_ellipsis(scope, *sym, expr));
    }

    Ok(())
}

fn check_template<'gc>(
    scope: &GcScope<'gc>,
    expr: &Syntax<'gc>,
    env: &Environment,
    ellipsis: Symbol,
) -> Result<Vec<(Symbol, isize)>, Exception> {
    match expr.kind() {
        SyntaxKind::List { list, .. } => {
            if let [ellipsis_syn, template, _] = list.as_ref()
                && ellipsis_syn
                    .as_ident()
                    .is_some_and(|ident| ident.sym == ellipsis)
            {
                Ok(check_escaped_template(template, env))
            } else {
                check_subtemplate(scope, list, env, ellipsis)
            }
        }
        SyntaxKind::Vector { vector, .. } => check_subtemplate(scope, vector, env, ellipsis),
        SyntaxKind::Identifier { ident, .. } => {
            // TODO: Probably should cache these resolves at some point...
            if let Some(binding) = ident.resolve()
                && let Some((_, depth)) = env.lookup_pattern_variable(binding)
            {
                Ok(vec![(ident.sym, depth as isize)])
            } else {
                Ok(Vec::new())
            }
        }
        _ => Ok(Vec::new()),
    }
}

fn check_subtemplate<'gc>(
    scope: &GcScope<'gc>,
    expr: &[Syntax<'gc>],
    env: &Environment,
    ellipsis: Symbol,
) -> Result<Vec<(Symbol, isize)>, Exception> {
    match expr {
        [] => Ok(Vec::new()),
        [template, tail @ ..] => {
            let mut num_ellipsis = 0;
            let mut tail = tail;
            while tail
                .first()
                .and_then(Syntax::as_ident)
                .is_some_and(|ident| ident.sym == ellipsis)
            {
                num_ellipsis += 1;
                tail = &tail[1..];
            }
            let mut patterns = check_template(scope, template, env, ellipsis)?;
            if patterns.is_empty() && num_ellipsis > 0 {
                return Err(error::no_pattern_variables_in_template(scope, template));
            }
            for pattern in &mut patterns {
                pattern.1 -= num_ellipsis;
            }
            patterns.extend(check_subtemplate(scope, tail, env, ellipsis)?);
            Ok(patterns)
        }
    }
}

fn check_escaped_template(expr: &Syntax<'_>, env: &Environment) -> Vec<(Symbol, isize)> {
    match expr.kind() {
        SyntaxKind::List { list, .. } => list
            .iter()
            .flat_map(|template| check_escaped_template(template, env))
            .collect(),
        SyntaxKind::Vector { vector, .. } => vector
            .iter()
            .flat_map(|template| check_escaped_template(template, env))
            .collect(),
        SyntaxKind::Identifier { ident, .. } => {
            if let Some(binding) = ident.resolve()
                && let Some((_, depth)) = env.lookup_pattern_variable(binding)
            {
                vec![(ident.sym, depth as isize)]
            } else {
                Vec::new()
            }
        }
        _ => Vec::new(),
    }
}

#[runtime_fn]
unsafe extern "C" fn expand_template<'gc>(
    template: *const (),
    expansion_combiner: *const (),
    expansions: *const *const (),
    num_expansions: u32,
    error: *mut Value<'gc>,
    exec: *mut Execution<'gc>,
) -> *const () {
    let scope = unsafe { &scope_of(exec) };
    let template = unsafe { Value::from_raw(template) };
    let template = template.try_to::<Embedded<Template>>().unwrap();

    let expansion_combiner = unsafe { Value::from_raw(expansion_combiner) };
    let expansion_combiner = expansion_combiner
        .try_to::<Embedded<ExpansionCombiner>>()
        .unwrap();

    let envs = (0..num_expansions)
        .map(|i| {
            let env = unsafe { Value::from_raw(expansions.add(i as usize).read()) };
            let env = env.try_to::<Embedded<MatchEnv>>().unwrap();
            env.as_ref().clone()
        })
        .collect::<Vec<_>>();

    let env = expansion_combiner.combine_envs(&envs);

    match template.expand(scope, &env) {
        Ok(expanded) => Value::into_raw(expanded),
        Err(exception) => {
            unsafe { error.write(Value::new(scope, exception)) };
            Value::into_raw(Value::undefined())
        }
    }
}

#[runtime_fn]
unsafe extern "C" fn error_no_patterns_match<'gc>(exec: *mut Execution<'gc>) -> i64 {
    let scope = unsafe { &scope_of(exec) };
    let condition = Exception::error("no patterns match");
    Value::into_raw(Value::new(scope, condition)) as i64
}

#[define(name = "make-variable-transformer", lib = "(rnrs base builtins (6))")]
pub fn make_variable_transformer<'gc>(
    scope: &GcScope<'gc>,
    proc: Procedure<'gc>,
) -> Procedure<'gc> {
    proc.to_variable_transformer(scope)
}
