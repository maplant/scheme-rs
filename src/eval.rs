//! Dynamic evaluation.

use scheme_rs_macros::{maybe_async, maybe_await};

use crate::{
    HashSet,
    ast::{Expression, ImportSet, ParseContext, discard_for},
    cps::compile::evaluate,
    env::{Environment, TopLevelEnvironment},
    exceptions::Exception,
    gc::{Mutator, Rooted, RootedType, RootedValue},
    lists::iter,
    records::Embedded,
    registry::define,
    syntax::{Span, Syntax},
    value::Value,
};

impl RootedType for Environment {
    type Scoped<'gc> = Embedded<'gc, Environment>;
}

#[maybe_async]
#[define(name = "eval", lib = "(rnrs eval (6))")]
pub fn eval(
    m: &mut Mutator,
    expression: RootedValue,
    environment: Rooted<Environment>,
) -> Result<Vec<RootedValue>, Exception> {
    let (env, expr) = m.enter(|scope| {
        let env = environment.read(scope).as_ref().clone();
        let expr = Syntax::datum_to_syntax(
            scope,
            &env.get_scope_set(),
            expression.read(scope),
            &Span::default(),
        )
        .root(scope);
        (env, expr)
    });
    let ctxt = ParseContext::new(false);
    let mut mutable_vars = HashSet::default();
    let expr = maybe_await!(Expression::parse(m, &ctxt, expr, &env, &mut mutable_vars))?;
    maybe_await!(evaluate(m, mutable_vars, &expr))
}

#[maybe_async]
#[define(name = "environment", lib = "(rnrs eval (6))")]
pub fn environment(
    m: &mut Mutator,
    #[rest_args] import_spec: RootedValue,
) -> Result<RootedValue, Exception> {
    let env = Environment::Top(TopLevelEnvironment::new_repl());
    let scope_set = env.get_scope_set();
    let import_sets = m.enter(|scope| {
        iter(&import_spec.read(scope))
            .map(|spec| {
                let syntax = Syntax::datum_to_syntax(scope, &scope_set, spec, &Span::default());
                ImportSet::parse(scope, discard_for(&syntax))
            })
            .collect::<Result<Vec<_>, _>>()
    })?;
    for import_set in import_sets {
        maybe_await!(env.import_set(m, import_set))?;
    }
    Ok(m.enter(|scope| Value::new(scope, env).root(scope)))
}
