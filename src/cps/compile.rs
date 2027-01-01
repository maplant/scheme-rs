#[cfg(feature = "continuation-marks")]
use std::collections::BTreeSet;

use super::*;
#[cfg(feature = "continuation-marks")]
use crate::syntax::{Identifier, Syntax};
use crate::{
    Either, HashMap,
    ast::*,
    cps::{
        analysis::{Escaping, FreeVariables},
        contify::Dominators,
    },
    exceptions::Exception,
    expand::{ExpansionCombiner, SyntaxRule},
    gc::{GcScope, Mutator, RootedValue},
    runtime::Runtime,
    value::Value as RuntimeValue,
};
use indexmap::IndexSet;
use scheme_rs_macros::{maybe_async, maybe_await};
use std::cell::RefCell;

pub(crate) struct Compiler<'m> {
    mutator: RefCell<&'m mut Mutator>,
    needs_cell: HashSet<Local>,
}

impl<'m> Compiler<'m> {
    pub fn new(mutator: &'m mut Mutator, needs_cell: HashSet<Local>) -> Self {
        Self {
            mutator: RefCell::new(mutator),
            needs_cell,
        }
    }

    fn constant(&self, value: impl for<'gc> FnOnce(&GcScope<'gc>) -> RuntimeValue<'gc>) -> Value {
        let mut mutator = self.mutator.borrow_mut();
        mutator.enter(|scope| Value::constant(scope, value(scope)))
    }

    pub fn compile(self, expr: &impl Compile) -> Result<Cps, Exception> {
        let k = Local::gensym();
        let result = Local::gensym();
        let cps = Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![result], true, None),
                body: Cps::new(Inst::Halt(Value::from(result))),
                val: k,
                span: None,
            }],
            Box::new(expr.compile(&self, &mut |value| {
                Cps::new(Inst::App(value, vec![Value::from(k)]))
            })),
        ));

        // Perform beta and eta reduction on the CPS:
        let reduced = cps
            .vals_to_cells(&self.needs_cell)
            .reduce(self.mutator.into_inner());

        // Check if there are any remaining free variables, signaling a phase
        // error. Also needed for our escape analysis.
        let free_vars = FreeVariables::analyze(&reduced);
        if !free_vars.free_in(reduced.dest).is_empty() {
            // TODO: More detailed error message with name of variables
            return Err(Exception::error("reference to out of phase identifiers"));
        }

        // Perform contification on the graph:
        let mut lambda_bindings = HashMap::default();
        reduced.collect_bindings(&mut lambda_bindings);
        let escaping = Escaping::find_escaping(&reduced, &lambda_bindings, &free_vars);
        let dominators = Dominators::find_dominators(&reduced, lambda_bindings);
        // Contification makes free_vars no longer valid
        Ok(reduced.contify(&escaping, &dominators))
    }
}

/// Compiles and runs `expr`.
#[maybe_async]
pub(crate) fn evaluate(
    m: &mut Mutator,
    needs_cell: HashSet<Local>,
    expr: &impl Compile,
) -> Result<Vec<RootedValue>, Exception> {
    let cps = Compiler::new(m, needs_cell).compile(expr)?;
    maybe_await!(Runtime::handle().compile_expr(m, cps))
}

pub trait Compile {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps;
}

impl Compile for Lambda {
    /// Generates the maximally-correct implementation of a lambda, i.e. a closure that
    /// tail-calls a closure.
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        compile_lambda(
            ctxt,
            self.args.iter().cloned().collect(),
            self.args.is_variadic(),
            &self.body,
            self.span.clone(),
            None,
            meta_cont,
        )
    }
}

fn compile_lambda(
    ctxt: &Compiler,
    args: Vec<Local>,
    is_variadic: bool,
    body: &Definitions,
    span: Span,
    name: Option<Symbol>,
    mut meta_cont: impl FnMut(Value) -> Cps,
) -> Cps {
    let k1 = Local::gensym();
    let k2 = Local::gensym();
    let k3 = Local::gensym();
    let mut k4 = Local::gensym();
    k4.name = name;

    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: Cps::new(Inst::Fix(
                vec![LambdaBinding {
                    args: LambdaArgs::new(args, is_variadic, Some(k3)),
                    body: body.compile(ctxt, &mut |result| {
                        Cps::new(Inst::App(result, vec![Value::from(k3)]))
                    }),
                    val: k4,
                    span: Some(span.clone()),
                }],
                Box::new(Cps::new(Inst::App(Value::from(k2), vec![Value::from(k4)]))),
            )),
            val: k1,
            span: Some(span),
        }],
        Box::new(meta_cont(Value::from(k1))),
    ))
}

impl Compile for Let {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        compile_let(ctxt, &self.bindings, &self.body, meta_cont)
    }
}

fn compile_let(
    ctxt: &Compiler,
    binds: &[(Local, Expression)],
    body: &Definitions,
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    if let Some(((curr_bind, curr_expr), tail)) = binds.split_first() {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        let k3 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::Fix(
                    vec![LambdaBinding {
                        args: LambdaArgs::new(vec![*curr_bind], false, None),
                        body: compile_let(ctxt, tail, body, &mut move |result| {
                            Cps::new(Inst::App(result, vec![Value::from(k2)]))
                        }),
                        val: k3,
                        span: None,
                    }],
                    Box::new(curr_expr.compile(ctxt, &mut move |result| {
                        Cps::new(Inst::App(result, vec![Value::from(k3)]))
                    })),
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    } else {
        body.compile(ctxt, meta_cont)
    }
}

impl Compile for LetRec {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        // Implementation of Robust and Effective Transformation of Letrec by
        // Oscar Waddell, Dipanwita Sarkar, and R. Kent Dybvig.
        //
        // The most important aspect of this is to transform a series of
        // unassigned, mutually recursive lambda bindings into a FIX operator.
        //
        // This allows us to avoid an allocation per binding, but also allows
        // to more rigorously optimize the lambda in the FIX binding.
        //
        // The paper defines one partition that we ignore for now -
        // unreferenced variables. It would be a little annoying to include
        // that analysis at this point, so we defer that to a later time.
        // Unreferenced variables are simply considered simple.
        //
        // We also ignore the simple partition, as it's not necessary for
        // generating our FIX binding.

        // Binding partitions:
        let mut lambda = Vec::new();
        let mut complex = Vec::new();

        for (local, expr) in &self.bindings {
            if let Expression::Lambda(l) = expr
                && !ctxt.needs_cell.contains(local)
            {
                lambda.push((local, l));
            } else {
                complex.push((local, expr));
            }
        }

        // Convert lambda bindings into a fix:
        let mut inner = Cps::new(Inst::Fix(
            lambda
                .into_iter()
                .map(|(local, lambda)| {
                    let k3 = Local::gensym();
                    LambdaBinding {
                        args: LambdaArgs::new(
                            lambda.args.iter().cloned().collect(),
                            lambda.args.is_variadic(),
                            Some(k3),
                        ),
                        body: lambda.body.compile(ctxt, &mut |result| {
                            Cps::new(Inst::App(result, vec![Value::from(k3)]))
                        }),
                        val: *local,
                        span: Some(lambda.span.clone()),
                    }
                })
                .collect(),
            // Compile the complex bindings
            Box::new(compile_letrec_complex_bindings(
                ctxt, &complex, &self.body, meta_cont,
            )),
        ));

        // Allocate the cells. Do it in reverse just show it shows up better in
        // debug output
        for binding in complex.iter().rev() {
            inner = Cps::with_dest(
                Inst::PrimOp(PrimOp::AllocCell, Vec::new(), Box::new(inner)),
                *binding.0,
            )
        }

        inner
    }
}

fn compile_letrec_complex_bindings(
    ctxt: &Compiler,
    binds: &[(&Local, &Expression)],
    body: &Definitions,
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    if let Some((&(curr_bind, curr_expr), tail)) = binds.split_first() {
        let expr_result = Local::gensym();
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        let k3 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::Fix(
                    vec![LambdaBinding {
                        args: LambdaArgs::new(vec![expr_result], false, None),
                        body: Cps::new(Inst::PrimOp(
                            PrimOp::SetCell,
                            vec![Value::from(*curr_bind), Value::Var(Var::Local(expr_result))],
                            Box::new(compile_letrec_complex_bindings(
                                ctxt,
                                tail,
                                body,
                                &mut move |result| {
                                    Cps::new(Inst::App(result, vec![Value::from(k2)]))
                                },
                            )),
                        )),
                        val: k3,
                        span: None,
                    }],
                    Box::new(curr_expr.compile(ctxt, &mut move |result| {
                        Cps::new(Inst::App(result, vec![Value::from(k3)]))
                    })),
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    } else {
        body.compile(ctxt, meta_cont)
    }
}

impl Compile for Expression {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        match self {
            Self::Literal(l) => l.compile(ctxt, meta_cont),
            Self::Apply(e) => e.compile(ctxt, meta_cont),
            Self::Let(e) => e.compile(ctxt, meta_cont),
            Self::LetRec(e) => e.compile(ctxt, meta_cont),
            Self::If(e) => e.compile(ctxt, meta_cont),
            Self::Lambda(e) => e.compile(ctxt, meta_cont),
            Self::Var(v) => v.compile(ctxt, meta_cont),
            Self::Begin(e) => e.compile(ctxt, meta_cont),
            Self::And(e) => e.compile(ctxt, meta_cont),
            Self::Or(e) => e.compile(ctxt, meta_cont),
            Self::Quote(q) => q.compile(ctxt, meta_cont),
            Self::SyntaxQuote(sq) => sq.compile(ctxt, meta_cont),
            Self::SyntaxCase(sc) => sc.compile(ctxt, meta_cont),
            Self::Set(set) => set.compile(ctxt, meta_cont),
            Self::Undefined => compile_undefined(ctxt, meta_cont),
            Self::Vector(vec) => vec.compile(ctxt, meta_cont),
        }
    }
}

impl Compile for Var {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        let read_var = || {
            let read_value = Local::gensym();
            Cps::with_dest(
                Inst::PrimOp(
                    PrimOp::ReadCell,
                    vec![Value::from(self.clone())],
                    Box::new(Cps::new(Inst::App(
                        Value::from(k2),
                        vec![Value::from(read_value)],
                    ))),
                ),
                read_value,
            )
        };
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: match self {
                    Var::Global(_) => read_var(),
                    Var::Local(local) if ctxt.needs_cell.contains(local) => read_var(),
                    Var::Local(_) => {
                        Cps::new(Inst::App(Value::from(k2), vec![Value::from(self.clone())]))
                    }
                },
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Compile for [Expression] {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        match self {
            [] => {
                let k1 = Local::gensym();
                let k2 = Local::gensym();
                Cps::new(Inst::Fix(
                    vec![LambdaBinding {
                        args: LambdaArgs::new(vec![k2], false, None),
                        body: Cps::new(Inst::App(Value::from(k2), Vec::new())),
                        val: k1,
                        span: None,
                    }],
                    Box::new(meta_cont(Value::from(k1))),
                ))
            }
            [last_expr] => last_expr.compile(ctxt, meta_cont),
            [head, tail @ ..] => {
                let k1 = Local::gensym();
                let k2 = Local::gensym();
                Cps::new(Inst::Fix(
                    vec![LambdaBinding {
                        args: LambdaArgs::new(vec![k1], true, None),
                        body: tail.compile(ctxt, meta_cont),
                        val: k2,
                        span: None,
                    }],
                    Box::new(head.compile(ctxt, &mut move |result| {
                        Cps::new(Inst::App(result, vec![Value::from(k2)]))
                    })),
                ))
            }
        }
    }
}

fn compile_undefined(ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: Cps::new(Inst::App(
                Value::from(k2),
                vec![ctxt.constant(|_| RuntimeValue::undefined())],
            )),
            val: k1,
            span: None,
        }],
        Box::new(meta_cont(Value::from(k1))),
    ))
}

impl Compile for RootedValue {
    fn compile(&self, _ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::App(Value::from(k2), vec![Value::Const(self.clone())])),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Compile for Body {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        self.exprs.as_slice().compile(ctxt, meta_cont)
    }
}

impl Compile for Apply {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        compile_apply(
            ctxt,
            &self.operator,
            &self.args,
            #[cfg(feature = "continuation-marks")]
            self.span.clone(),
            meta_cont,
        )
    }
}

fn compile_apply(
    ctxt: &Compiler,
    operator: &Expression,
    args: &[Expression],
    #[cfg(feature = "continuation-marks")] span: Span,
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    let k1 = Local::gensym();
    let k2 = Local::gensym();
    let k3 = Local::gensym();
    let k4 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: {
                let known = ctxt.mutator.borrow_mut().enter(|scope| {
                    let proc = operator.to_immutable_proc(scope)?;
                    if let Some(primop) = proc.to_primop()
                        && primop.info().matches_args(args.len())
                    {
                        Some((primop, Vec::new()))
                    } else if let Some(known) = proc.to_known()
                        && known.matches_args(args.len())
                    {
                        let proc = Value::constant(scope, RuntimeValue::from(proc));
                        Some((PrimOp::CallKnown, vec![proc]))
                    } else {
                        None
                    }
                });
                if let Some((primop, collected_args)) = known {
                    compile_primop(ctxt, Value::from(k2), primop, collected_args, args)
                } else {
                    #[cfg(feature = "continuation-marks")]
                    let frame = if let Expression::Var(var) = operator {
                        var.symbol()
                    } else {
                        None
                    };
                    operator.compile(ctxt, &mut move |op_result| {
                        Cps::new(Inst::Fix(
                            vec![LambdaBinding {
                                args: LambdaArgs::new(vec![k3], false, None),
                                body: compile_apply_args(
                                    ctxt,
                                    Value::from(k3),
                                    vec![Value::from(k2)],
                                    args,
                                    #[cfg(feature = "continuation-marks")]
                                    frame,
                                    #[cfg(feature = "continuation-marks")]
                                    span.clone(),
                                ),
                                val: k4,
                                span: None,
                            }],
                            Box::new(Cps::new(Inst::App(op_result, vec![Value::from(k4)]))),
                        ))
                    })
                }
            },
            val: k1,
            span: None,
        }],
        Box::new(meta_cont(Value::from(k1))),
    ))
}

fn compile_apply_args(
    ctxt: &Compiler,
    op: Value,
    mut collected_args: Vec<Value>,
    remaining_args: &[Expression],
    #[cfg(feature = "continuation-marks")] frame: Option<Symbol>,
    #[cfg(feature = "continuation-marks")] span: Span,
) -> Cps {
    let (arg, tail) = match remaining_args {
        #[cfg(feature = "continuation-marks")]
        [] => {
            let frame = frame.map_or_else(
                || Value::from(Local::gensym()),
                |sym| {
                    let span = span.clone();
                    ctxt.constant(move |scope| {
                        RuntimeValue::from(Syntax::from_ident(
                            scope,
                            Identifier {
                                sym,
                                scopes: BTreeSet::new(),
                            },
                            span,
                        ))
                    })
                },
            );
            let app = Cps::new(Inst::PrimOp(
                PrimOp::SetContinuationMark,
                vec![
                    ctxt.constant(|_| RuntimeValue::immediate_from(Symbol::intern("trace"))),
                    frame.clone(),
                ],
                Box::new(Cps::new(Inst::App(op.clone(), collected_args))),
            ));
            return if let Value::Var(Var::Local(frame)) = frame {
                Cps::with_dest(
                    Inst::PrimOp(
                        PrimOp::GetFrame,
                        vec![op, ctxt.constant(|scope| RuntimeValue::new(scope, span))],
                        Box::new(app),
                    ),
                    frame,
                )
            } else {
                app
            };
        }
        #[cfg(not(feature = "continuation-marks"))]
        [] => {
            // let _ = (frame, span);
            return Cps::new(Inst::App(op, collected_args));
        }
        [arg, tail @ ..] => (arg, tail),
    };

    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: {
                collected_args.push(Value::from(k2));
                compile_apply_args(
                    ctxt,
                    op,
                    collected_args,
                    tail,
                    #[cfg(feature = "continuation-marks")]
                    frame,
                    #[cfg(feature = "continuation-marks")]
                    span,
                )
            },
            val: k1,
            span: None,
        }],
        Box::new(arg.compile(ctxt, &mut |result| {
            Cps::new(Inst::App(result, vec![Value::from(k1)]))
        })),
    ))
}

fn compile_primop(
    ctxt: &Compiler,
    cont: Value,
    primop: PrimOp,
    mut collected_args: Vec<Value>,
    remaining_args: &[Expression],
) -> Cps {
    let (arg, tail) = match remaining_args {
        [] => {
            let val = Local::gensym();
            return Cps::with_dest(
                Inst::PrimOp(
                    primop,
                    collected_args,
                    Box::new(Cps::new(Inst::App(cont, vec![Value::from(val)]))),
                ),
                val,
            );
        }
        [arg, tail @ ..] => (arg, tail),
    };

    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: {
                collected_args.push(Value::from(k2));
                compile_primop(ctxt, cont, primop, collected_args, tail)
            },
            val: k1,
            span: None,
        }],
        Box::new(arg.compile(ctxt, &mut |result| {
            Cps::new(Inst::App(result, vec![Value::from(k1)]))
        })),
    ))
}

impl Compile for If {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k1], false, None),
                body: self.cond.compile(ctxt, &mut |cond_result| {
                    let k3 = Local::gensym();
                    let cond_arg = Local::gensym();
                    Cps::new(Inst::Fix(
                        vec![LambdaBinding {
                            args: LambdaArgs::new(vec![cond_arg], false, None),
                            body: Cps::new(Inst::If(
                                Value::from(cond_arg),
                                Box::new(self.success.compile(ctxt, &mut |success| {
                                    Cps::new(Inst::App(success, vec![Value::from(k1)]))
                                })),
                                Box::new(if let Some(ref failure) = self.failure {
                                    failure.compile(ctxt, &mut |failure| {
                                        Cps::new(Inst::App(failure, vec![Value::from(k1)]))
                                    })
                                } else {
                                    Cps::new(Inst::App(Value::from(k1), Vec::new()))
                                }),
                            )),
                            val: k3,
                            span: None,
                        }],
                        Box::new(Cps::new(Inst::App(cond_result, vec![Value::from(k3)]))),
                    ))
                }),
                val: k2,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k2))),
        ))
    }
}

impl Compile for And {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        if self.args.is_empty() {
            let k1 = Local::gensym();
            let k2 = Local::gensym();
            Cps::new(Inst::Fix(
                vec![LambdaBinding {
                    args: LambdaArgs::new(vec![k1], false, None),
                    body: Cps::new(Inst::App(
                        Value::from(k1),
                        vec![ctxt.constant(|_| RuntimeValue::immediate_from(true))],
                    )),
                    val: k2,
                    span: None,
                }],
                Box::new(meta_cont(Value::from(k2))),
            ))
        } else {
            compile_and(ctxt, &self.args, meta_cont)
        }
    }
}

fn compile_and(
    ctxt: &Compiler,
    exprs: &[Expression],
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    let (expr, tail) = match exprs {
        [] => {
            return meta_cont(ctxt.constant(|_| RuntimeValue::immediate_from(true)));
        }
        [expr] => (expr, None),
        [expr, tail @ ..] => (expr, Some(tail)),
    };

    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k1], false, None),
            body: expr.compile(ctxt, &mut |expr_result| match tail {
                None => Cps::new(Inst::App(expr_result, vec![Value::from(k1)])),
                Some(tail) => {
                    let k3 = Local::gensym();
                    let cond_arg = Local::gensym();
                    Cps::new(Inst::Fix(
                        vec![LambdaBinding {
                            args: LambdaArgs::new(vec![cond_arg], false, None),
                            body: Cps::new(Inst::If(
                                Value::from(cond_arg),
                                Box::new(compile_and(ctxt, tail, &mut |expr| {
                                    Cps::new(Inst::App(expr, vec![Value::from(k1)]))
                                })),
                                Box::new(Cps::new(Inst::App(
                                    Value::from(k1),
                                    vec![ctxt.constant(|_| RuntimeValue::immediate_from(false))],
                                ))),
                            )),
                            val: k3,
                            span: None,
                        }],
                        Box::new(Cps::new(Inst::App(expr_result, vec![Value::from(k3)]))),
                    ))
                }
            }),
            val: k2,
            span: None,
        }],
        Box::new(meta_cont(Value::from(k2))),
    ))
}

impl Compile for Or {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        if self.args.is_empty() {
            let k1 = Local::gensym();
            let k2 = Local::gensym();
            Cps::new(Inst::Fix(
                vec![LambdaBinding {
                    args: LambdaArgs::new(vec![k1], false, None),
                    body: Cps::new(Inst::App(
                        Value::from(k1),
                        vec![ctxt.constant(|_| RuntimeValue::immediate_from(false))],
                    )),
                    val: k2,
                    span: None,
                }],
                Box::new(meta_cont(Value::from(k2))),
            ))
        } else {
            compile_or(ctxt, &self.args, meta_cont)
        }
    }
}

fn compile_or(
    ctxt: &Compiler,
    exprs: &[Expression],
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    let (expr, tail) = match exprs {
        [] => {
            return meta_cont(ctxt.constant(|_| RuntimeValue::immediate_from(false)));
        }
        [expr] => (expr, None),
        [expr, tail @ ..] => (expr, Some(tail)),
    };

    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k1], false, None),
            body: expr.compile(ctxt, &mut |expr_result| match tail {
                None => Cps::new(Inst::App(expr_result, vec![Value::from(k1)])),
                Some(tail) => {
                    let k3 = Local::gensym();
                    let cond_arg = Local::gensym();
                    Cps::new(Inst::Fix(
                        vec![LambdaBinding {
                            args: LambdaArgs::new(vec![cond_arg], false, None),
                            body: Cps::new(Inst::If(
                                Value::from(cond_arg),
                                Box::new(Cps::new(Inst::App(
                                    Value::from(k1),
                                    vec![Value::from(cond_arg)],
                                ))),
                                Box::new(compile_or(ctxt, tail, &mut |expr| {
                                    Cps::new(Inst::App(expr, vec![Value::from(k1)]))
                                })),
                            )),
                            val: k3,
                            span: None,
                        }],
                        Box::new(Cps::new(Inst::App(expr_result, vec![Value::from(k3)]))),
                    ))
                }
            }),
            val: k2,
            span: None,
        }],
        Box::new(meta_cont(Value::from(k2))),
    ))
}

impl Compile for Definitions {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        match self.inner {
            Either::Left(ref let_rec) => let_rec.compile(ctxt, meta_cont),
            Either::Right(ref exprs) => exprs.compile(ctxt, meta_cont),
        }
    }
}

impl Compile for Set {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let expr_result = Local::gensym();
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        let k3 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::Fix(
                    vec![LambdaBinding {
                        args: LambdaArgs::new(vec![expr_result], false, None),
                        body: Cps::new(Inst::PrimOp(
                            PrimOp::SetCell,
                            vec![
                                Value::from(self.var.clone()),
                                Value::Var(Var::Local(expr_result)),
                            ],
                            Box::new(Cps::new(Inst::App(Value::from(k2), Vec::new()))),
                        )),
                        val: k3,
                        span: None,
                    }],
                    Box::new(self.val.compile(ctxt, &mut move |result| {
                        Cps::new(Inst::App(result, vec![Value::from(k3)]))
                    })),
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Compile for Quote {
    fn compile(&self, _ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::App(
                    Value::from(k2),
                    vec![Value::Const(self.val.clone())],
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Compile for SyntaxQuote {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        let expanded = Local::gensym();

        let mut expansions_seen = IndexSet::new();
        let mut uses = HashMap::default();

        for (binding, expansion) in self.expansions.iter() {
            let (idx, _) = expansions_seen.insert_full(expansion);
            uses.insert(*binding, idx);
        }

        let mut args = vec![
            Value::Const(self.template.clone()),
            ctxt.constant(|scope| RuntimeValue::new(scope, ExpansionCombiner { uses })),
        ];

        for expansion in expansions_seen.iter() {
            args.push(Value::from(**expansion));
        }

        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::with_dest(
                    Inst::PrimOp(
                        PrimOp::ExpandTemplate,
                        args,
                        Box::new(Cps::new(Inst::App(
                            Value::from(k2),
                            vec![Value::from(expanded)],
                        ))),
                    ),
                    expanded,
                ),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Compile for SyntaxCase {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();
        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: self.arg.compile(ctxt, &mut |expr_result| {
                    let k3 = Local::gensym();
                    let arg = Local::gensym();
                    Cps::new(Inst::Fix(
                        vec![LambdaBinding {
                            args: LambdaArgs::new(vec![arg], false, None),
                            body: compile_syntax_rules(ctxt, &self.rules, arg, &mut |expanded| {
                                Cps::new(Inst::App(expanded, vec![Value::from(k2)]))
                            }),
                            val: k3,
                            span: None,
                        }],
                        Box::new(Cps::new(Inst::App(expr_result, vec![Value::from(k3)]))),
                    ))
                }),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

fn compile_syntax_rules(
    ctxt: &Compiler,
    rules: &[SyntaxRule],
    arg: Local,
    meta_cont: &mut dyn FnMut(Value) -> Cps,
) -> Cps {
    let k1 = Local::gensym();
    let k2 = Local::gensym();
    Cps::new(Inst::Fix(
        vec![LambdaBinding {
            args: LambdaArgs::new(vec![k2], false, None),
            body: match rules {
                [] => Cps::new(Inst::PrimOp(
                    PrimOp::ErrorNoPatternsMatch,
                    Vec::new(),
                    Box::new(Cps::new(Inst::App(Value::from(k2), Vec::new()))),
                )),
                [rule, tail @ ..] => {
                    Cps::with_dest(
                        Inst::PrimOp(
                            PrimOp::Matches,
                            vec![Value::Const(rule.pattern.clone()), Value::from(arg)],
                            {
                                let match_result = if rule.fender.is_some() {
                                    Local::gensym()
                                } else {
                                    rule.binds
                                };
                                let inner = Cps::new(Inst::If(
                                    Value::from(match_result),
                                    Box::new(rule.output_expression.compile(
                                        ctxt,
                                        &mut |matches| {
                                            Cps::new(Inst::App(matches, vec![Value::from(k2)]))
                                        },
                                    )),
                                    Box::new(compile_syntax_rules(
                                        ctxt,
                                        tail,
                                        arg,
                                        &mut |next_pattern| {
                                            Cps::new(Inst::App(next_pattern, vec![Value::from(k2)]))
                                        },
                                    )),
                                ));
                                if let Some(fender) = &rule.fender {
                                    let k3 = Local::gensym();
                                    Box::new(Cps::new(Inst::Fix(
                                        vec![LambdaBinding {
                                            args: LambdaArgs::new(vec![match_result], false, None),
                                            body: inner,
                                            val: k3,
                                            span: None,
                                        }],
                                        Box::new(Cps::new(Inst::If(
                                            Value::from(rule.binds),
                                            // Check the fender
                                            Box::new(fender.compile(ctxt, &mut |fender| {
                                                Cps::new(Inst::App(fender, vec![Value::from(k3)]))
                                            })),
                                            Box::new(Cps::new(Inst::App(
                                                Value::from(k3),
                                                vec![ctxt.constant(|_| {
                                                    RuntimeValue::immediate_from(false)
                                                })],
                                            ))),
                                        ))),
                                    )))
                                } else {
                                    Box::new(inner)
                                }
                            },
                        ),
                        rule.binds,
                    )
                }
            },
            val: k1,
            span: None,
        }],
        Box::new(meta_cont(Value::from(k1))),
    ))
}

impl Compile for Vector {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();

        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::App(
                    Value::from(k2),
                    vec![ctxt.constant(|scope| {
                        RuntimeValue::new(
                            scope,
                            self.vals
                                .iter()
                                .map(|val| val.read(scope))
                                .collect::<Vec<_>>(),
                        )
                    })],
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}
impl Compile for Vec<u8> {
    fn compile(&self, ctxt: &Compiler, meta_cont: &mut dyn FnMut(Value) -> Cps) -> Cps {
        let k1 = Local::gensym();
        let k2 = Local::gensym();

        Cps::new(Inst::Fix(
            vec![LambdaBinding {
                args: LambdaArgs::new(vec![k2], false, None),
                body: Cps::new(Inst::App(
                    Value::from(k2),
                    vec![ctxt.constant(|scope| RuntimeValue::new(scope, self.clone()))],
                )),
                val: k1,
                span: None,
            }],
            Box::new(meta_cont(Value::from(k1))),
        ))
    }
}

impl Cps {
    /// Convert arguments for closures into cells if they are written to
    fn vals_to_cells(self, mutable_vars: &HashSet<Local>) -> Self {
        let Cps {
            inst,
            dest: mut local,
        } = self;
        match inst {
            Inst::PrimOp(PrimOp::AllocCell, vals, cexpr) => Cps::with_dest(
                Inst::PrimOp(
                    PrimOp::AllocCell,
                    vals,
                    Box::new(cexpr.vals_to_cells(mutable_vars)),
                ),
                local,
            ),
            Inst::PrimOp(PrimOp::ReadCell, vals, cexpr) if mutable_vars.contains(&local) => {
                let body = val_to_cell(&mut local, cexpr.vals_to_cells(mutable_vars));
                Cps::with_dest(Inst::PrimOp(PrimOp::ReadCell, vals, Box::new(body)), local)
            }
            Inst::PrimOp(op, vals, cexpr) => {
                let cexpr = Box::new(cexpr.vals_to_cells(mutable_vars));
                Cps::with_dest(Inst::PrimOp(op, vals, cexpr), local)
            }
            Inst::If(val, succ, fail) => Cps::with_dest(
                Inst::If(
                    val,
                    Box::new(succ.vals_to_cells(mutable_vars)),
                    Box::new(fail.vals_to_cells(mutable_vars)),
                ),
                local,
            ),
            Inst::Fix(bindings, cexpr) => {
                let bindings = bindings
                    .into_iter()
                    .map(|mut binding| {
                        let mut body = binding.body.vals_to_cells(mutable_vars);

                        for arg in binding.args.iter_mut() {
                            if mutable_vars.contains(arg) {
                                body = val_to_cell(arg, body);
                            }
                        }

                        LambdaBinding {
                            args: binding.args,
                            body,
                            val: binding.val,
                            span: binding.span,
                        }
                    })
                    .collect();
                Cps::with_dest(
                    Inst::Fix(bindings, Box::new(cexpr.vals_to_cells(mutable_vars))),
                    local,
                )
            }
            inst => Cps::with_dest(inst, local),
        }
    }
}

fn val_to_cell(arg: &mut Local, body: Cps) -> Cps {
    let mut val_arg = Local::gensym();
    val_arg.name = arg.name;
    let cell_arg = std::mem::replace(arg, val_arg);
    Cps::with_dest(
        Inst::PrimOp(
            PrimOp::AllocCell,
            Vec::new(),
            Box::new(Cps::new(Inst::PrimOp(
                PrimOp::SetCell,
                vec![Value::from(cell_arg), Value::from(val_arg)],
                Box::new(body),
            ))),
        ),
        cell_arg,
    )
}
