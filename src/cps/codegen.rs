//! Cranelift Codegen from CPS.

use cranelift::{
    codegen::{
        ir::{BlockArg, MemFlagsData, StackSlot, entities::Value},
        isa::CallConv,
    },
    prelude::*,
};
use cranelift_jit::JITModule;
use cranelift_module::{FuncId, Linkage, Module};
use indexmap::IndexMap;
use std::{array, mem, ptr::NonNull};

use crate::{
    cps::{
        Value as CpsValue,
        analysis::{Escaping, FreeVariables, Liveness, closed_lambdas},
    },
    proc::{
        ContBarrier, FuncPtr, ProcDebugInfo, Procedure, ProcedureInner, ReturnAddress, UserPtr,
    },
    runtime::Runtime,
    stack::StackRecord,
    value::{
        FALSE_VALUE, FIXNUM_SHIFT, FLONUM_SACRIFICED_BITS, FLONUM_ZERO, NULL_VALUE, TAG,
        TRUE_VALUE, Tag, UNDEFINED_VALUE, Value as SchemeValue,
    },
};

use super::*;

#[derive(Copy, Clone, Debug)]
enum IrValue {
    Cell(Value),
    CellRef(Value),
    Ref(Value),
    Owned(Value),
    Dead,
}

#[derive(Clone)]
struct LiveValues {
    frames: Vec<IndexMap<Local, IrValue>>,
}

impl LiveValues {
    fn new() -> Self {
        Self {
            frames: vec![IndexMap::default()],
        }
    }

    fn bind(&mut self, var: Local, value: IrValue) {
        self.frames.last_mut().unwrap().insert(var, value);
    }

    fn kill(&mut self, var: Local) {
        self.bind(var, IrValue::Dead);
    }

    fn fetch(&self, var: &Local) -> &IrValue {
        self.frames
            .iter()
            .rev()
            .find_map(|frame| frame.get(var))
            .unwrap_or_else(|| panic!("could not find {var:?}"))
    }

    fn push_frame(&mut self) {
        self.frames.push(IndexMap::default());
    }

    fn pop_frame(&mut self) {
        self.frames.pop().unwrap();
    }

    fn owned(&self) -> impl Iterator<Item = (Local, Value)> + use<> {
        self.frames
            .iter()
            .flat_map(|frame| frame.iter().map(|(&var, &value)| (var, value)))
            .collect::<IndexMap<_, _>>()
            .into_iter()
            .filter_map(|(var, value)| match value {
                IrValue::Owned(val) | IrValue::Cell(val) => Some((var, val)),
                IrValue::CellRef(_) | IrValue::Ref(_) | IrValue::Dead => None,
            })
    }
}

#[derive(derive_builder::Builder)]
pub(crate) struct RuntimeFunctions {
    apply: FuncId,
    halt: FuncId,
    make_user: FuncId,
    raise_wrong_num_args: FuncId,
    tail_callable: FuncId,
    pop_env: FuncId,
    push_env: FuncId,
    call_continuation: FuncId,
    pop_return_address: FuncId,
    patch_env_slot: FuncId,
    unroot_proc: FuncId,
    alloc_cell: FuncId,
    read_cell: FuncId,
    store: FuncId,
    error_unbound_variable: FuncId,
    clonev: FuncId,
    dropv: FuncId,
    raise_rt: FuncId,

    // Syntax primops:
    matches: FuncId,
    expand_template: FuncId,
    error_no_patterns_match: FuncId,

    // List primops:
    cons: FuncId,
    list: FuncId,
    append: FuncId,
    car: FuncId,
    cdr: FuncId,

    // Frame primops:
    #[cfg(feature = "continuation-marks")]
    get_frame: FuncId,

    // Continuation mark primops:
    #[cfg(feature = "continuation-marks")]
    set_continuation_mark: FuncId,

    // Math primops:
    add: FuncId,
    sub: FuncId,
    i64_to_number: FuncId,
    i128_to_number: FuncId,
    f64_to_number: FuncId,
    mul: FuncId,
    div: FuncId,
    equal: FuncId,
    greater: FuncId,
    greater_equal: FuncId,
    lesser: FuncId,
    lesser_equal: FuncId,
}

pub(crate) type JitContEntryFn = extern "C" fn(
    ret_addr: ReturnAddress,
    arg1: RuntimeValue,
    arg2: RuntimeValue,
    arg3: RuntimeValue,
    arg4: RuntimeValue,
    argn: RuntimeValue,
    barrier: &mut ContBarrier<'_>,
);

pub(crate) fn codegen_jit_cont_entry_fn(module: &mut JITModule) -> JitContEntryFn {
    let mut sig = module.make_signature();
    sig.params.push(AbiParam::new(types::I64)); // Return address
    sig.params
        .extend((0..NUM_ARG_SLOTS).map(|_| AbiParam::new(types::I64))); // Arg1..Arg4, Argn
    sig.params.push(AbiParam::new(types::I64)); // ContBarrier

    let entry = module.declare_anonymous_function(&sig).unwrap();

    let mut ctx = module.make_context();
    ctx.func.signature = sig;
    let mut builder_ctx = FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut ctx.func, &mut builder_ctx);

    let entry_block = builder.create_block();
    builder.append_block_params_for_function_params(entry_block);
    builder.switch_to_block(entry_block);
    builder.seal_block(entry_block);

    let args = builder.block_params(entry_block).to_vec();
    let callee_sig = builder.import_signature(cont_sig());

    let saved = builder.ins().get_pinned_reg(types::I64);
    builder.ins().set_pinned_reg(args[args.len() - 1]);
    builder
        .ins()
        .call_indirect(callee_sig, args[0], &args[1..args.len() - 1]);
    builder.ins().set_pinned_reg(saved);
    builder.ins().return_(&[]);
    builder.finalize(module.target_config());

    module.define_function(entry, &mut ctx).unwrap();
    module.clear_context(&mut ctx);
    module.finalize_definitions().unwrap();

    unsafe { mem::transmute::<*const u8, JitContEntryFn>(module.get_finalized_function(entry)) }
}

pub(crate) type JitUserEntryFn = extern "C" fn(
    user_ptr: UserPtr,
    env: Procedure,
    arg1: RuntimeValue,
    arg2: RuntimeValue,
    arg3: RuntimeValue,
    arg4: RuntimeValue,
    argn: RuntimeValue,
    barrier: &mut ContBarrier<'_>,
);

pub(crate) fn codegen_jit_user_entry_fn(module: &mut JITModule) -> JitUserEntryFn {
    let mut sig = module.make_signature();
    sig.params.push(AbiParam::new(types::I64)); // Return address
    sig.params.push(AbiParam::new(types::I64)); // Proc
    sig.params
        .extend((0..NUM_ARG_SLOTS).map(|_| AbiParam::new(types::I64))); // Arg1..Arg4, Argn
    sig.params.push(AbiParam::new(types::I64)); // ContBarrier

    let entry = module.declare_anonymous_function(&sig).unwrap();

    let mut ctx = module.make_context();
    ctx.func.signature = sig;
    let mut builder_ctx = FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut ctx.func, &mut builder_ctx);

    let entry_block = builder.create_block();
    builder.append_block_params_for_function_params(entry_block);
    builder.switch_to_block(entry_block);
    builder.seal_block(entry_block);

    let args = builder.block_params(entry_block).to_vec();
    let callee_sig = builder.import_signature(user_sig());

    let saved = builder.ins().get_pinned_reg(types::I64);
    builder.ins().set_pinned_reg(args[args.len() - 1]);
    builder
        .ins()
        .call_indirect(callee_sig, args[0], &args[1..args.len() - 1]);
    builder.ins().set_pinned_reg(saved);
    builder.ins().return_(&[]);
    builder.finalize(module.target_config());

    module.define_function(entry, &mut ctx).unwrap();
    module.clear_context(&mut ctx);
    module.finalize_definitions().unwrap();

    unsafe { mem::transmute::<*const u8, JitUserEntryFn>(module.get_finalized_function(entry)) }
}

struct Function {
    func_id: FuncId,
    closed: Option<Procedure>,
}

impl Function {
    fn is_closed(&self) -> bool {
        self.closed.is_some()
    }
}

fn bind_closed(
    local: Local,
    funcs: &HashMap<Local, Function>,
    builder: &mut FunctionBuilder<'_>,
    live: &mut LiveValues,
) -> bool {
    if let Some(Function {
        closed: Some(proc), ..
    }) = funcs.get(&local)
    {
        let raw = SchemeValue::as_raw(&SchemeValue::from(proc.clone()));
        let val = builder.ins().iconst(types::I64, raw as i64);
        live.bind(local, IrValue::Ref(val));
        true
    } else {
        false
    }
}

impl Cps {
    pub(crate) fn compile(
        self,
        runtime_funcs: &RuntimeFunctions,
        module: &mut JITModule,
    ) -> ReturnAddress {
        if std::env::var("SCHEME_RS_DEBUG").is_ok() {
            eprintln!(
                "- Compiling: -------------------------------------------------------------------"
            );
            self.pretty_print(0);
            eprintln!();
            eprintln!(
                "--------------------------------------------------------------------------------"
            );
        }

        // Collect free variables:
        let free_vars = FreeVariables::analyze(&self);

        // Collect escaping functions:
        let mut lambda_bindings = HashMap::default();
        self.collect_bindings(&mut lambda_bindings);
        let escaping = Escaping::find_escaping(&self, &lambda_bindings, &free_vars);
        let liveness = Liveness::analyze(&self, &free_vars, &escaping);

        // Collect closed functions:
        let mut funcs = closed_lambdas(&lambda_bindings, &free_vars, &escaping)
            .into_iter()
            .map(|val| {
                let binding = &lambda_bindings[&val];
                let proc = Procedure::with_debug_info(
                    [],
                    FuncPtr::User(UserPtr(NonNull::dangling())),
                    binding.span.as_ref().map(|span| {
                        ProcDebugInfo::new(
                            binding.val.name,
                            binding.args.args.clone(),
                            binding.args.is_variadic,
                            span.clone(),
                        )
                    }),
                );
                let sig = sig(&binding.args);
                let func_id = module
                    .declare_anonymous_function(&sig)
                    .expect("could not declare function");
                (
                    val,
                    Function {
                        closed: Some(proc),
                        func_id,
                    },
                )
            })
            .collect::<HashMap<_, _>>();

        let mut cells = HashSet::default();
        self.cells(&mut cells);
        let mut builder_context = FunctionBuilderContext::new();
        let mut ctx = module.make_context();
        ctx.func.signature = cont_sig();

        let val = Local::gensym();
        let name = val.get_func_name();
        let entry_func = module
            .declare_function(&name, Linkage::Export, &ctx.func.signature)
            .unwrap();
        let mut builder = FunctionBuilder::new(&mut ctx.func, &mut builder_context);

        let entry_block = builder.create_block();
        builder.append_block_params_for_function_params(entry_block);
        builder.switch_to_block(entry_block);
        builder.seal_block(entry_block);

        let mut continuations = HashSet::default();

        let mut cu = CompilationUnit::new(
            builder,
            LiveValues::new(),
            None,
            runtime_funcs,
            &escaping,
            &liveness,
            &free_vars,
            &mut funcs,
            &mut continuations,
            module,
        );

        let mut deferred_procs = Vec::new();
        let mut deferred_local_conts = Vec::new();
        cu.cps_codegen(self, &mut deferred_procs, &mut deferred_local_conts);

        while let Some(local_cont) = deferred_local_conts.pop() {
            cu.local_cont_codegen(local_cont, &mut deferred_procs, &mut deferred_local_conts);
        }

        // Seal all of the local continuations
        for block in cu.local_cont_blocks.values() {
            cu.builder.seal_block(*block);
        }

        cu.builder.finalize(module.target_config());

        module.define_function(entry_func, &mut ctx).unwrap();
        module.clear_context(&mut ctx);

        while let Some(next) = deferred_procs.pop() {
            next.codegen(
                runtime_funcs,
                &cells,
                &escaping,
                &liveness,
                &free_vars,
                &mut funcs,
                &mut continuations,
                module,
                &mut deferred_procs,
            );
        }

        module.finalize_definitions().unwrap();

        // Patch in the finalized closed functions
        let mut constants_pool = Runtime::handle().0.constants_pool.lock();
        for Function { closed, func_id } in funcs.into_values() {
            if let Some(mut proc) = closed {
                let func = NonNull::new(module.get_finalized_function(func_id) as *mut u8).unwrap();
                unsafe {
                    proc.0.ptr.as_mut().func = FuncPtr::User(UserPtr(func));
                }
                constants_pool.insert(RuntimeValue::from(proc));
            }
        }

        ReturnAddress(NonNull::new(module.get_finalized_function(entry_func) as *mut u8).unwrap())
    }
}

struct CompilationUnit<'m, 'a> {
    builder: FunctionBuilder<'m>,
    live: LiveValues,
    proc_local: Option<Local>,
    local_cont_scopes: HashMap<Local, LiveValues>,
    local_cont_blocks: HashMap<Local, Block>,
    runtime_funcs: &'a RuntimeFunctions,
    escaping: &'a Escaping,
    liveness: &'a Liveness,
    free_vars: &'a FreeVariables,
    funcs: &'a mut HashMap<Local, Function>,
    continuations: &'a mut HashSet<Local>,
    module: &'a mut JITModule,
}

impl<'m, 'a> CompilationUnit<'m, 'a> {
    #[allow(clippy::too_many_arguments)]
    fn new(
        builder: FunctionBuilder<'m>,
        live: LiveValues,
        proc_local: Option<Local>,
        runtime_funcs: &'a RuntimeFunctions,
        escaping: &'a Escaping,
        liveness: &'a Liveness,
        free_vars: &'a FreeVariables,
        funcs: &'a mut HashMap<Local, Function>,
        continuations: &'a mut HashSet<Local>,
        module: &'a mut JITModule,
    ) -> Self {
        Self {
            builder,
            live,
            proc_local,
            local_cont_scopes: HashMap::default(),
            local_cont_blocks: HashMap::default(),
            runtime_funcs,
            escaping,
            liveness,
            free_vars,
            funcs,
            continuations,
            module,
        }
    }
}

impl CompilationUnit<'_, '_> {
    fn get_barrier(&mut self) -> Value {
        self.builder.ins().get_pinned_reg(types::I64)
    }

    fn cps_codegen(
        &mut self,
        cps: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let liveness = self.liveness;
        self.drop_dead_codegen(liveness.live_in(cps.dest));
        match cps.inst {
            Inst::If(cond, success, failure) => {
                self.if_codegen(
                    &cond,
                    *success,
                    *failure,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::App(operator, args) => self.app_codegen(&operator, &args),
            Inst::PrimOp(PrimOp::SetCell, args, cexpr) => {
                self.store_codegen(
                    &args[1],
                    &args[0],
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::PrimOp(PrimOp::AllocCell, _, cexpr) => {
                self.alloc_cell_codegen(cps.dest, *cexpr, deferred_procs, deferred_local_conts);
            }
            Inst::PrimOp(PrimOp::ReadCell, args, cexpr) => {
                self.read_codegen(
                    &args[0],
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::PrimOp(PrimOp::Matches, args, cexpr) => {
                let [pattern, expr] = args.as_slice() else {
                    unreachable!()
                };
                self.matches_codegen(
                    pattern,
                    expr,
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::PrimOp(PrimOp::ExpandTemplate, args, cexpr) => {
                let [template, expansion_combiner, expansions @ ..] = args.as_slice() else {
                    unreachable!()
                };
                self.expand_template_codegen(
                    template,
                    expansion_combiner,
                    expansions,
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::PrimOp(PrimOp::ErrorNoPatternsMatch, _, _) => {
                self.error_no_patterns_match_codegen();
            }
            #[cfg(feature = "continuation-marks")]
            Inst::PrimOp(PrimOp::GetFrame, args, cexpr) => {
                let [op, span] = args.as_slice() else {
                    unreachable!()
                };
                self.get_frame_codegen(
                    op,
                    span,
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            #[cfg(feature = "continuation-marks")]
            Inst::PrimOp(PrimOp::SetContinuationMark, args, cexpr) => {
                let [tag, val] = args.as_slice() else {
                    unreachable!()
                };
                self.set_continuation_mark_codegen(tag, val);
                self.cps_codegen(*cexpr, deferred_procs, deferred_local_conts);
            }
            Inst::PrimOp(primop @ (PrimOp::Not | PrimOp::IsNull | PrimOp::IsPair), args, cexpr) => {
                let [arg] = args.as_slice() else {
                    unreachable!()
                };
                self.bool_primop_codegen(
                    primop,
                    arg,
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::PrimOp(primop, vals, cexpr) => {
                self.value_primop_codegen(
                    primop,
                    &vals,
                    cps.dest,
                    *cexpr,
                    deferred_procs,
                    deferred_local_conts,
                );
            }
            Inst::Fix(bindings, cexp) => {
                self.fix_codegen(bindings, *cexp, deferred_procs, deferred_local_conts);
            }
            Inst::Halt(value) => self.halt_codegen(&value),
        }
    }

    fn value_codegen(&mut self, value: &CpsValue) -> Value {
        match value {
            CpsValue::Var(Var::Local(var))
                if let IrValue::Ref(val) | IrValue::Owned(val) = *self.live.fetch(var) =>
            {
                val
            }
            CpsValue::Const(val) => {
                let mut constants_pool = Runtime::handle().0.constants_pool.lock();
                constants_pool.insert(val.clone());
                let raw = SchemeValue::as_raw(constants_pool.get(val));
                self.builder.ins().iconst(types::I64, raw as i64)
            }
            _ => panic!("cell must be explicitly read"),
        }
    }

    fn decode_flonum_codegen(&mut self, val: Value) -> Value {
        let bit60 = self.builder.ins().ushr_imm_u(val, 63);
        let two = self.builder.ins().iconst(types::I64, 2);
        let low = self.builder.ins().isub(two, bit60);
        let low_bits_cleared = self.builder.ins().band_imm_u(val, !0b11);
        let ored = self.builder.ins().bor(low_bits_cleared, low);
        let rotated = self.builder.ins().rotr_imm_s(ored, 3);
        let is_zero = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::Equal, val, FLONUM_ZERO as i64);
        let zero = self.builder.ins().iconst(types::I64, 0);
        let bits = self.builder.ins().select(is_zero, zero, rotated);
        self.builder
            .ins()
            .bitcast(types::F64, MemFlagsData::new(), bits)
    }

    /// branch on whether the value is on the heap before calling the runtime, bceause immediates
    /// non heap values dont need reference-count interaction(s)
    fn needs_rc_codegen(&mut self, val: Value) -> Value {
        // bit 0 set = fixnum
        let fix = self.builder.ins().band_imm_s(val, 1);
        let not_fix = self.builder.ins().icmp_imm_s(IntCC::Equal, fix, 0);
        // tag 2 = SmallValue (char/bool/symbol); note Procedure (6) and RecordTypeDescriptor (10)
        // also have bit 1 set, so the tag must be compared whole
        let tag = self.builder.ins().band_imm_s(val, TAG as i64);
        let not_small = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::NotEqual, tag, Tag::SmallValue as i64);
        // null and undefined are a null pointer with a tag, so the pointer part is zero
        let upper = self.builder.ins().band_imm_s(val, !(TAG as i64));
        let upper_nonzero = self.builder.ins().icmp_imm_s(IntCC::NotEqual, upper, 0);
        let heap = self.builder.ins().band(not_fix, not_small);
        self.builder.ins().band(heap, upper_nonzero)
    }

    fn drop_value_codegen(&mut self, val: Value) {
        let needs_rc = self.needs_rc_codegen(val);
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();

        // immediates skip, heap values use dropv
        self.builder
            .ins()
            .brif(needs_rc, slow_block, &[], merge_block, &[]);
        self.builder.switch_to_block(slow_block);
        self.builder.seal_block(slow_block);
        let dropv = self
            .module
            .declare_func_in_func(self.runtime_funcs.dropv, self.builder.func);
        self.builder.ins().call(dropv, &[val]);
        self.builder.ins().jump(merge_block, &[]);

        // both predecessors of merge are emitted above, so it can be sealed here
        self.builder.switch_to_block(merge_block);
        self.builder.seal_block(merge_block);
    }

    fn matches_codegen(
        &mut self,
        pattern: &CpsValue,
        expr: &CpsValue,
        binds: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let pattern = self.value_codegen(pattern);
        let expr = self.value_codegen(expr);
        let matches = self
            .module
            .declare_func_in_func(self.runtime_funcs.matches, self.builder.func);
        let call = self.builder.ins().call(matches, &[pattern, expr]);
        let match_result = self.builder.inst_results(call)[0];
        self.live.bind(binds, IrValue::Owned(match_result));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    #[allow(clippy::too_many_arguments)]
    fn expand_template_codegen(
        &mut self,
        template: &CpsValue,
        expansion_combiner: &CpsValue,
        expansions: &[CpsValue],
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let template = self.value_codegen(template);
        let expansion_combiner = self.value_codegen(expansion_combiner);

        // Put the expansions into an array:
        let expansions_slot = self.alloc_array(expansions.len());
        for (i, expansion) in expansions.iter().enumerate() {
            let expansion = self.value_codegen(expansion);
            self.array_store(expansions_slot, i, expansion);
        }

        let expansions_addr = self
            .builder
            .ins()
            .stack_addr(types::I64, expansions_slot, 0);
        let expansions_len = self
            .builder
            .ins()
            .iconst(types::I32, expansions.len() as i64);

        let error_slot = self.alloc_array(1);
        let error_addr = self.builder.ins().stack_addr(types::I64, error_slot, 0);

        let expand_template = self
            .module
            .declare_func_in_func(self.runtime_funcs.expand_template, self.builder.func);
        let call = self.builder.ins().call(
            expand_template,
            &[
                template,
                expansion_combiner,
                expansions_addr,
                expansions_len,
                error_addr,
            ],
        );
        let expanded = self.builder.inst_results(call)[0];

        let cond = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::Equal, expanded, UNDEFINED_VALUE as i64);
        let failure_block = self.builder.create_block();
        let success_block = self.builder.create_block();
        self.builder
            .ins()
            .brif(cond, failure_block, &[], success_block, &[]);

        self.builder.switch_to_block(failure_block);
        self.builder.seal_block(failure_block);
        let error_val = self.array_load(error_slot, 0);
        self.drop_all_codegen();
        self.raise_codegen(error_val);

        self.builder.switch_to_block(success_block);
        self.builder.seal_block(success_block);
        self.live.bind(dest, IrValue::Owned(expanded));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    fn bool_primop_codegen(
        &mut self,
        primop: PrimOp,
        arg: &CpsValue,
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let arg = self.value_codegen(arg);
        let cond = match primop {
            PrimOp::Not => self
                .builder
                .ins()
                .icmp_imm_s(IntCC::Equal, arg, FALSE_VALUE as i64),
            PrimOp::IsNull => self
                .builder
                .ins()
                .icmp_imm_s(IntCC::Equal, arg, NULL_VALUE as i64),
            PrimOp::IsPair => {
                let tag = self
                    .builder
                    .ins()
                    .band_imm_s(arg, (TAG & !(Tag::IPair as usize)) as i64);
                let is_pair_tag =
                    self.builder
                        .ins()
                        .icmp_imm_s(IntCC::Equal, tag, Tag::Pair as i64);
                let is_not_null =
                    self.builder
                        .ins()
                        .icmp_imm_s(IntCC::NotEqual, arg, NULL_VALUE as i64);
                self.builder.ins().band(is_pair_tag, is_not_null)
            }
            _ => unreachable!(),
        };
        let true_val = self.builder.ins().iconst(types::I64, TRUE_VALUE as i64);
        let false_val = self.builder.ins().iconst(types::I64, FALSE_VALUE as i64);
        let result = self.builder.ins().select(cond, true_val, false_val);
        self.live.bind(dest, IrValue::Ref(result));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    fn value_primop_codegen(
        &mut self,
        primop: PrimOp,
        vals: &[CpsValue],
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        if matches!(primop, PrimOp::CallKnown) {
            return self.known_func_call_codegen(
                vals,
                dest,
                cexpr,
                deferred_procs,
                deferred_local_conts,
            );
        }

        let arg_vals: Vec<Value> = vals.iter().map(|val| self.value_codegen(val)).collect();

        // If we have two arguments and the operator is a numeric primop, we can
        // generate faster code.
        if let [lhs, rhs] = arg_vals[..]
            && matches!(
                primop,
                PrimOp::Add
                    | PrimOp::Sub
                    | PrimOp::Mul
                    | PrimOp::Equal
                    | PrimOp::Lesser
                    | PrimOp::Greater
                    | PrimOp::LesserEqual
                    | PrimOp::GreaterEqual
            )
        {
            self.fast_binop_codegen(
                primop,
                lhs,
                rhs,
                dest,
                cexpr,
                deferred_procs,
                deferred_local_conts,
            );
        } else {
            let result = self.slow_primop_codegen(primop, &arg_vals);

            let bind = if primop.info().needs_drop {
                IrValue::Owned(result)
            } else {
                IrValue::Ref(result)
            };
            self.live.bind(dest, bind);

            self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
        }
    }

    fn known_func_call_codegen(
        &mut self,
        vals: &[CpsValue],
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let known = vals[0]
            .to_const()
            .and_then(|val| val.cast::<Procedure>())
            .and_then(|proc| proc.to_known())
            .expect("known function is not known");
        let op = self
            .builder
            .ins()
            .iconst(types::I64, known.cast_to_usize() as i64);

        let live_after = self.liveness.live_in(cexpr.dest);
        let args = vals[1..]
            .iter()
            .map(|val| self.value_codegen(val))
            .collect::<Vec<_>>();
        let mut args = self.take_args(&vals[1..], &args, live_after);

        let error_slot = self.alloc_array(1);
        let undefined = self
            .builder
            .ins()
            .iconst(types::I64, UNDEFINED_VALUE as i64);
        self.array_store(error_slot, 0, undefined);
        let error_addr = self.builder.ins().stack_addr(types::I64, error_slot, 0);
        args.push(error_addr);
        let known_sig = {
            let mut sig = self.module.make_signature();
            for _ in 0..args.len() {
                sig.params.push(AbiParam::new(types::I64));
            }
            sig.returns.push(AbiParam::new(types::I64));
            self.builder.import_signature(sig)
        };

        let call = self.builder.ins().call_indirect(known_sig, op, &args);

        let result = self.builder.inst_results(call)[0];

        // Check if the result is undefined:
        let cond = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::Equal, result, UNDEFINED_VALUE as i64);

        let failure_block = self.builder.create_block();
        let success_block = self.builder.create_block();

        self.builder
            .ins()
            .brif(cond, failure_block, &[], success_block, &[]);

        // Throw the error:
        self.builder.switch_to_block(failure_block);
        self.builder.seal_block(failure_block);

        let error_val = self.array_load(error_slot, 0);
        self.drop_all_codegen();
        self.raise_codegen(error_val);

        // Otherwise continue with the correct value
        self.builder.switch_to_block(success_block);
        self.builder.seal_block(success_block);

        self.live.bind(
            dest,
            if known.returns_value() {
                IrValue::Owned(result)
            } else {
                IrValue::Ref(result)
            },
        );

        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    fn slow_primop_codegen(&mut self, primop: PrimOp, arg_vals: &[Value]) -> Value {
        let primop_info = primop.info();

        let mut args = if primop_info.variadic {
            // Put the values into an array:
            let array = self.alloc_array(arg_vals.len());

            for (i, val) in arg_vals.iter().enumerate() {
                self.array_store(array, i, *val);
            }

            let vals_addr = self.builder.ins().stack_addr(types::I64, array, 0);
            let num_vals = self.builder.ins().iconst(types::I32, arg_vals.len() as i64);
            vec![vals_addr, num_vals]
        } else {
            arg_vals.to_vec()
        };

        // The runtime function to call, unless this is a known call:
        let runtime_func = match primop {
            PrimOp::Add => self.runtime_funcs.add,
            PrimOp::Sub => self.runtime_funcs.sub,
            PrimOp::Mul => self.runtime_funcs.mul,
            PrimOp::Div => self.runtime_funcs.div,
            PrimOp::Equal => self.runtime_funcs.equal,
            PrimOp::Greater => self.runtime_funcs.greater,
            PrimOp::GreaterEqual => self.runtime_funcs.greater_equal,
            PrimOp::Lesser => self.runtime_funcs.lesser,
            PrimOp::LesserEqual => self.runtime_funcs.lesser_equal,
            PrimOp::Cons => self.runtime_funcs.cons,
            PrimOp::List => self.runtime_funcs.list,
            PrimOp::Append => self.runtime_funcs.append,
            PrimOp::Car => self.runtime_funcs.car,
            PrimOp::Cdr => self.runtime_funcs.cdr,
            _ => unreachable!(),
        };

        // TODO: Having multiple of these is redundant.
        // Add a slot for the error if this function can error:
        let error_slot = primop_info.can_error.then(|| {
            let error_slot = self.alloc_array(1);
            let error_addr = self.builder.ins().stack_addr(types::I64, error_slot, 0);
            args.push(error_addr);
            error_slot
        });

        // Call the function:
        let runtime_func = self
            .module
            .declare_func_in_func(runtime_func, self.builder.func);
        let primop_call = self.builder.ins().call(runtime_func, args.as_slice());
        let result = self.builder.inst_results(primop_call)[0];

        // Check for error if we need to:
        if let Some(error_slot) = error_slot {
            // Check if the result is undefined:
            let cond = self
                .builder
                .ins()
                .icmp_imm_s(IntCC::Equal, result, UNDEFINED_VALUE as i64);

            let failure_block = self.builder.create_block();
            let success_block = self.builder.create_block();

            self.builder
                .ins()
                .brif(cond, failure_block, &[], success_block, &[]);

            // Throw the error:
            self.builder.switch_to_block(failure_block);
            self.builder.seal_block(failure_block);

            let error_val = self.array_load(error_slot, 0);
            self.drop_all_codegen();
            self.raise_codegen(error_val);

            // Otherwise continue with the correct value
            self.builder.switch_to_block(success_block);
            self.builder.seal_block(success_block);
        }

        result
    }

    #[allow(clippy::too_many_arguments)]
    fn fast_binop_codegen(
        &mut self,
        primop: PrimOp,
        lhs: Value,
        rhs: Value,
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        // A fixnum's lower bits are 0b01. Therefore, subtracting 1 from a value
        // will result in the two least significant bits being 0b00 iff the
        // value is a fixnum. We can then determine if both values are fixnums
        // by ORing them together and checking the two least significant bits.
        //
        // We can then re-use the minus-one values later to reduce the number of
        // instructions needed to convert the results back to fixnums.
        let lhs_m1 = self.builder.ins().iadd_imm_s(lhs, -1);
        let rhs_m1 = self.builder.ins().iadd_imm_s(rhs, -1);
        let ored = self.builder.ins().bor(lhs_m1, rhs_m1);
        let low_bits = self.builder.ins().band_imm_s(ored, 0b11);
        let both_fixnums = self.builder.ins().icmp_imm_s(IntCC::Equal, low_bits, 0b00);

        let fixnum_block = self.builder.create_block();
        let maybe_flonum_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder.append_block_param(merge_block, types::I64);

        self.builder
            .ins()
            .brif(both_fixnums, fixnum_block, &[], maybe_flonum_block, &[]);

        // Fast path: both operands are fixnums
        self.builder.switch_to_block(fixnum_block);
        self.builder.seal_block(fixnum_block);
        match primop {
            PrimOp::Equal
            | PrimOp::Lesser
            | PrimOp::Greater
            | PrimOp::LesserEqual
            | PrimOp::GreaterEqual => {
                // Since both operands have their lowest bit set, we can
                // compare them as i64s.
                let cc = match primop {
                    PrimOp::Equal => IntCC::Equal,
                    PrimOp::Lesser => IntCC::SignedLessThan,
                    PrimOp::Greater => IntCC::SignedGreaterThan,
                    PrimOp::LesserEqual => IntCC::SignedLessThanOrEqual,
                    PrimOp::GreaterEqual => IntCC::SignedGreaterThanOrEqual,
                    _ => unreachable!(),
                };
                let cmp = self.builder.ins().icmp(cc, lhs, rhs);
                let true_val = self.builder.ins().iconst(types::I64, TRUE_VALUE as i64);
                let false_val = self.builder.ins().iconst(types::I64, FALSE_VALUE as i64);
                let result = self.builder.ins().select(cmp, true_val, false_val);
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);
            }
            PrimOp::Add | PrimOp::Sub => {
                let (value, overflow) = match primop {
                    PrimOp::Add => self.builder.ins().sadd_overflow(lhs_m1, rhs),
                    PrimOp::Sub => self.builder.ins().ssub_overflow(lhs, rhs_m1),
                    _ => unreachable!(),
                };

                let overflow_block = self.builder.create_block();

                self.builder.ins().brif(
                    overflow,
                    overflow_block,
                    &[],
                    merge_block,
                    &[BlockArg::Value(value)],
                );

                self.builder.switch_to_block(overflow_block);
                self.builder.seal_block(overflow_block);
                self.builder.set_cold_block(overflow_block);

                // Overflow: re-do the calculation with the shifted values
                let lhs = self.builder.ins().sshr_imm_s(lhs, FIXNUM_SHIFT as i64);
                let rhs = self.builder.ins().sshr_imm_s(rhs, FIXNUM_SHIFT as i64);
                let value = match primop {
                    PrimOp::Add => self.builder.ins().iadd(lhs, rhs),
                    PrimOp::Sub => self.builder.ins().isub(lhs, rhs),
                    _ => unreachable!(),
                };

                let i64_to_number = self
                    .module
                    .declare_func_in_func(self.runtime_funcs.i64_to_number, self.builder.func);
                let call = self.builder.ins().call(i64_to_number, &[value]);
                let result = self.builder.inst_results(call)[0];
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);
            }
            PrimOp::Mul => {
                let rhs = self.builder.ins().sshr_imm_s(rhs, FIXNUM_SHIFT as i64);
                let (value, overflow) = self.builder.ins().smul_overflow(lhs_m1, rhs);

                let value = self.builder.ins().bor_imm_s(value, Tag::Fixnum as i64);
                let overflow_block = self.builder.create_block();
                self.builder.ins().brif(
                    overflow,
                    overflow_block,
                    &[],
                    merge_block,
                    &[BlockArg::Value(value)],
                );

                // Overflow: re-do the calculation with the shifted values
                self.builder.switch_to_block(overflow_block);
                self.builder.seal_block(overflow_block);
                self.builder.set_cold_block(overflow_block);

                let lhs = self.builder.ins().sshr_imm_s(lhs, FIXNUM_SHIFT as i64);
                let value = self.builder.ins().imul(lhs, rhs);
                let hi = self.builder.ins().smulhi(lhs, rhs);
                let i128_to_number = self
                    .module
                    .declare_func_in_func(self.runtime_funcs.i128_to_number, self.builder.func);
                let call = self.builder.ins().call(i128_to_number, &[value, hi]);
                let result = self.builder.inst_results(call)[0];
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);
            }
            _ => unreachable!(),
        }

        self.builder.switch_to_block(maybe_flonum_block);
        self.builder.seal_block(maybe_flonum_block);

        // Both values are flonums if all of their two least significant bits
        // are set. We can and them together and check.
        let anded = self.builder.ins().band(lhs, rhs);
        let low_bits = self.builder.ins().band_imm_s(anded, 0b11);
        let both_flonums = self.builder.ins().icmp_imm_s(IntCC::Equal, low_bits, 0b11);

        let flonum_block = self.builder.create_block();
        let slow_block = self.builder.create_block();

        self.builder
            .ins()
            .brif(both_flonums, flonum_block, &[], slow_block, &[]);

        self.builder.switch_to_block(flonum_block);
        self.builder.seal_block(flonum_block);

        let flo_lhs = self.decode_flonum_codegen(lhs);
        let flo_rhs = self.decode_flonum_codegen(rhs);

        match primop {
            PrimOp::Equal
            | PrimOp::Lesser
            | PrimOp::Greater
            | PrimOp::LesserEqual
            | PrimOp::GreaterEqual => {
                let cc = match primop {
                    PrimOp::Equal => FloatCC::Equal,
                    PrimOp::Lesser => FloatCC::LessThan,
                    PrimOp::Greater => FloatCC::GreaterThan,
                    PrimOp::LesserEqual => FloatCC::LessThanOrEqual,
                    PrimOp::GreaterEqual => FloatCC::GreaterThanOrEqual,
                    _ => unreachable!(),
                };
                let cmp = self.builder.ins().fcmp(cc, flo_lhs, flo_rhs);
                let true_val = self.builder.ins().iconst(types::I64, TRUE_VALUE as i64);
                let false_val = self.builder.ins().iconst(types::I64, FALSE_VALUE as i64);
                let result = self.builder.ins().select(cmp, true_val, false_val);
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);
            }
            PrimOp::Add | PrimOp::Sub | PrimOp::Mul => {
                let value = match primop {
                    PrimOp::Add => self.builder.ins().fadd(flo_lhs, flo_rhs),
                    PrimOp::Sub => self.builder.ins().fsub(flo_lhs, flo_rhs),
                    PrimOp::Mul => self.builder.ins().fmul(flo_lhs, flo_rhs),
                    _ => unreachable!(),
                };

                let bits = self
                    .builder
                    .ins()
                    .bitcast(types::I64, MemFlagsData::new(), value);

                let nonzero_block = self.builder.create_block();

                let is_zero = self.builder.ins().icmp_imm_u(IntCC::Equal, bits, 0);
                let zero = self.builder.ins().iconst(types::I64, FLONUM_ZERO as i64);
                self.builder.ins().brif(
                    is_zero,
                    merge_block,
                    &[BlockArg::Value(zero)],
                    nonzero_block,
                    &[],
                );

                self.builder.switch_to_block(nonzero_block);
                self.builder.seal_block(nonzero_block);

                let top = self.builder.ins().ushr_imm_s(bits, 60);
                let top = self.builder.ins().band_imm_s(top, 0b111);
                let top = self.builder.ins().iadd_imm_s(top, -3);
                let in_range = self
                    .builder
                    .ins()
                    .icmp_imm_s(IntCC::UnsignedLessThan, top, 2);
                let not_sacrificed = self.builder.ins().icmp_imm_s(
                    IntCC::NotEqual,
                    bits,
                    FLONUM_SACRIFICED_BITS as i64,
                );
                let fits = self.builder.ins().band(in_range, not_sacrificed);

                let encode_block = self.builder.create_block();
                let box_block = self.builder.create_block();

                self.builder
                    .ins()
                    .brif(fits, encode_block, &[], box_block, &[]);

                self.builder.switch_to_block(encode_block);
                self.builder.seal_block(encode_block);
                let rotated = self.builder.ins().rotl_imm_s(bits, 3);
                let result = self.builder.ins().bor_imm_s(rotated, 0b11);
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);

                self.builder.switch_to_block(box_block);
                self.builder.seal_block(box_block);
                self.builder.set_cold_block(box_block);
                let f64_to_number = self
                    .module
                    .declare_func_in_func(self.runtime_funcs.f64_to_number, self.builder.func);
                let call = self.builder.ins().call(f64_to_number, &[value]);
                let result = self.builder.inst_results(call)[0];
                self.builder
                    .ins()
                    .jump(merge_block, &[BlockArg::Value(result)]);
            }
            _ => unreachable!(),
        }

        self.builder.switch_to_block(slow_block);
        self.builder.seal_block(slow_block);

        let result = self.slow_primop_codegen(primop, &[lhs, rhs]);
        self.builder
            .ins()
            .jump(merge_block, &[BlockArg::Value(result)]);

        // Merge the two paths.
        self.builder.switch_to_block(merge_block);
        self.builder.seal_block(merge_block);
        let result = self.builder.block_params(merge_block)[0];

        let bind = if primop.info().needs_drop {
            IrValue::Owned(result)
        } else {
            IrValue::Ref(result)
        };
        self.live.bind(dest, bind);

        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    #[cfg(feature = "continuation-marks")]
    fn get_frame_codegen(
        &mut self,
        op: &CpsValue,
        span: &CpsValue,
        dest: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let op = self.value_codegen(op);
        let span = self.value_codegen(span);
        let get_frame_func = self
            .module
            .declare_func_in_func(self.runtime_funcs.get_frame, self.builder.func);
        let get_frame_call = self.builder.ins().call(get_frame_func, &[op, span]);
        let result = self.builder.inst_results(get_frame_call)[0];
        self.live.bind(dest, IrValue::Owned(result));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    #[cfg(feature = "continuation-marks")]
    fn set_continuation_mark_codegen(&mut self, tag: &CpsValue, val: &CpsValue) {
        let tag = self.value_codegen(tag);
        let val = self.value_codegen(val);
        let barrier = self.get_barrier();
        let set_continuation_mark = self
            .module
            .declare_func_in_func(self.runtime_funcs.set_continuation_mark, self.builder.func);
        self.builder
            .ins()
            .call(set_continuation_mark, &[tag, val, barrier]);
    }

    fn error_no_patterns_match_codegen(&mut self) {
        self.drop_all_codegen();
        let error_no_patterns_match = self.module.declare_func_in_func(
            self.runtime_funcs.error_no_patterns_match,
            self.builder.func,
        );
        let call = self.builder.ins().call(error_no_patterns_match, &[]);
        let error = self.builder.inst_results(call)[0];
        self.raise_codegen(error);
    }

    fn alloc_cell_codegen(
        &mut self,
        var: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let alloc_cell = self
            .module
            .declare_func_in_func(self.runtime_funcs.alloc_cell, self.builder.func);
        let call = self.builder.ins().call(alloc_cell, &[]);
        let cell = self.builder.inst_results(call)[0];
        self.live.bind(var, IrValue::Cell(cell));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    fn read_codegen(
        &mut self,
        from: &CpsValue,
        result: Local,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let (cell, symbol) = match from {
            CpsValue::Var(Var::Local(var))
                if let IrValue::Cell(cell) | IrValue::CellRef(cell) = *self.live.fetch(var) =>
            {
                let symbol = if let Some(sym) = var.name {
                    sym.0
                } else {
                    Symbol::intern(&format!("{}:{cell}", self.builder.func.name,)).0
                };
                (cell, symbol)
            }
            CpsValue::Var(Var::Global(global)) => {
                let mut globals_pool = Runtime::handle().0.globals_pool.lock();
                globals_pool.insert(global.clone());
                let cell = self.builder.ins().iconst(
                    types::I64,
                    SchemeValue::as_raw(&global.val.clone().into_value()) as i64,
                );
                (cell, global.name.0)
            }
            _ => unreachable!(),
        };

        let read_cell = self
            .module
            .declare_func_in_func(self.runtime_funcs.read_cell, self.builder.func);
        let call = self.builder.ins().call(read_cell, &[cell]);
        let cell_value = self.builder.inst_results(call)[0];

        // Check if the cell is undefined:
        let cond = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::Equal, cell_value, UNDEFINED_VALUE as i64);

        let undefined_block = self.builder.create_block();
        let defined_block = self.builder.create_block();

        self.builder
            .ins()
            .brif(cond, undefined_block, &[], defined_block, &[]);

        // Throw undefined variable error:
        self.builder.switch_to_block(undefined_block);
        self.builder.seal_block(undefined_block);

        self.drop_all_codegen();
        let symbol = self.builder.ins().iconst(types::I32, symbol as i64);
        let error_unbound_variable = self
            .module
            .declare_func_in_func(self.runtime_funcs.error_unbound_variable, self.builder.func);
        let call = self.builder.ins().call(error_unbound_variable, &[symbol]);
        let unbound_variable_error = self.builder.inst_results(call)[0];
        self.raise_codegen(unbound_variable_error);

        self.builder.switch_to_block(defined_block);
        self.builder.seal_block(defined_block);

        self.live.bind(result, IrValue::Owned(cell_value));
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts);
    }

    fn drop_all_codegen(&mut self) {
        for (_, val) in self.live.owned() {
            self.drop_value_codegen(val);
        }
    }

    fn drop_dead_codegen(&mut self, live: &HashSet<Local>) {
        for (var, val) in self.live.owned() {
            if !live.contains(&var) && Some(var) != self.proc_local {
                self.drop_value_codegen(val);
                self.live.kill(var);
            }
        }
    }

    fn clone_value_codegen(&mut self, val: Value) -> Value {
        let needs_rc = self.needs_rc_codegen(val);
        let slow_block = self.builder.create_block();
        let merge_block = self.builder.create_block();
        self.builder
            .ins()
            .brif(needs_rc, slow_block, &[], merge_block, &[]);
        self.builder.switch_to_block(slow_block);
        self.builder.seal_block(slow_block);
        let clonev = self
            .module
            .declare_func_in_func(self.runtime_funcs.clonev, self.builder.func);
        // cloning only bumps the refcount, the word itself is unchanged, so the
        // call result is ignored and `val` is returned on both paths
        self.builder.ins().call(clonev, &[val]);
        self.builder.ins().jump(merge_block, &[]);
        self.builder.switch_to_block(merge_block);
        self.builder.seal_block(merge_block);
        val
    }

    fn take_args(
        &mut self,
        args: &[CpsValue],
        vals: &[Value],
        live_after: &HashSet<Local>,
    ) -> Vec<Value> {
        let mut seen = HashSet::default();
        let mut moves = vec![false; args.len()];
        for (i, arg) in args.iter().enumerate().rev() {
            if let Some(local) = arg.to_local()
                && seen.insert(local)
                && !live_after.contains(&local)
                && matches!(self.live.fetch(&local), IrValue::Owned(_))
            {
                moves[i] = true;
            }
        }
        args.iter()
            .zip(vals)
            .zip(moves)
            .map(|((arg, val), moved)| {
                if moved {
                    self.live.kill(arg.to_local().unwrap());
                    *val
                } else {
                    self.clone_value_codegen(*val)
                }
            })
            .collect()
    }

    fn arg_slots_codegen(
        &mut self,
        args: &[CpsValue],
        live_after: &HashSet<Local>,
    ) -> [Value; NUM_ARG_SLOTS] {
        // Evaluate the arguments:
        let direct = args
            .iter()
            .take(NUM_ARG_SLOTS - 1)
            .map(|arg| self.value_codegen(arg))
            .collect::<Vec<_>>();

        // Store any remaining argument values in an array; they will be made
        // into a list.
        let extra_args = &args[args.len().min(NUM_ARG_SLOTS - 1)..];
        let extras_slot = if !extra_args.is_empty() {
            let extras_slot = self.alloc_array(extra_args.len());
            for (i, arg) in extra_args.iter().enumerate() {
                let val = self.value_codegen(arg);
                self.array_store(extras_slot, i, val);
            }
            Some(extras_slot)
        } else {
            None
        };

        let undefined = self
            .builder
            .ins()
            .iconst(types::I64, UNDEFINED_VALUE as i64);
        let null = self.builder.ins().iconst(types::I64, NULL_VALUE as i64);
        let mut slots = [undefined, undefined, undefined, undefined, null];
        let direct_args = &args[..direct.len()];
        let taken = self.take_args(direct_args, &direct, live_after);
        for (slot, val) in slots.iter_mut().zip(taken) {
            *slot = val;
        }

        if let Some(extras_slot) = extras_slot {
            let extras_addr = self.builder.ins().stack_addr(types::I64, extras_slot, 0);
            let extras_len = self
                .builder
                .ins()
                .iconst(types::I32, extra_args.len() as i64);
            let list = self
                .module
                .declare_func_in_func(self.runtime_funcs.list, self.builder.func);
            let call = self.builder.ins().call(list, &[extras_addr, extras_len]);
            slots[NUM_ARG_SLOTS - 1] = self.builder.inst_results(call)[0];
        }

        slots
    }

    fn app_codegen(&mut self, operator: &CpsValue, args: &[CpsValue]) {
        if let Some(local) = operator.to_local()
            && let Some(&block) = self.local_cont_blocks.get(&local)
        {
            // Operator is a local continuation
            self.jump_codegen(block, local, args);
        } else if let Some(local) = operator.to_local()
            && self.continuations.contains(&local)
        {
            // Operator is a regular continuation
            let mut args = self.arg_slots_codegen(args, &HashSet::default()).to_vec();
            self.drop_all_codegen();

            // Check if this is a JIT continuation, and if it is, tail call it.
            let ret_to_tramp_block = self.builder.create_block();
            let tail_call_block = self.builder.create_block();
            let check_tag_block = self.builder.create_block();
            let fast_block = self.builder.create_block();
            let slow_block = self.builder.create_block();

            let barrier = self.get_barrier();

            // Check call stack is non-empty and the top is a return address:
            let stack_len = self.builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );

            let is_non_empty = self.builder.ins().icmp_imm_s(IntCC::NotEqual, stack_len, 0);
            self.builder
                .ins()
                .brif(is_non_empty, check_tag_block, &[], slow_block, &[]);

            self.builder.switch_to_block(check_tag_block);
            self.builder.seal_block(check_tag_block);

            let stack_segment = self.builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::SEGMENT_OFFSET) as i32,
            );

            // Find the top of the stack:
            let stack_segment_offset = self.builder.ins().ishl_imm_s(stack_len, 3);
            let stack_segment_top = self.builder.ins().iadd(stack_segment, stack_segment_offset);
            let stack_top =
                self.builder
                    .ins()
                    .load(types::I64, MemFlagsData::new(), stack_segment_top, -8);
            let tag = self.builder.ins().band_imm_u(stack_top, TAG as i64);
            let is_ret_addr =
                self.builder
                    .ins()
                    .icmp_imm_s(IntCC::Equal, tag, Tag::ReturnAddress as i64);
            self.builder
                .ins()
                .brif(is_ret_addr, fast_block, &[], ret_to_tramp_block, &[]);

            self.builder.switch_to_block(fast_block);
            self.builder.seal_block(fast_block);

            let new_len = self.builder.ins().iadd_imm_s(stack_len, -1);
            self.builder.ins().store(
                MemFlagsData::new(),
                new_len,
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );

            let ret_addr = self.builder.ins().band_imm_u(stack_top, !(TAG as i64));
            let sig = self.builder.import_signature(cont_sig());
            self.builder
                .ins()
                .return_call_indirect(sig, ret_addr, &args);

            self.builder.switch_to_block(slow_block);
            self.builder.seal_block(slow_block);
            self.builder.set_cold_block(slow_block);

            let pop_return_address = self
                .module
                .declare_func_in_func(self.runtime_funcs.pop_return_address, self.builder.func);
            let call = self.builder.ins().call(pop_return_address, &[barrier]);
            let jit_cont = self.builder.inst_results(call)[0];

            // If jit_cont is null, we need to return to the trampoline
            self.builder
                .ins()
                .brif(jit_cont, tail_call_block, &[], ret_to_tramp_block, &[]);

            self.builder.switch_to_block(tail_call_block);
            self.builder.seal_block(tail_call_block);
            let sig = self.builder.import_signature(cont_sig());
            self.builder
                .ins()
                .return_call_indirect(sig, jit_cont, &args);

            self.builder.switch_to_block(ret_to_tramp_block);
            self.builder.seal_block(ret_to_tramp_block);

            args.push(barrier);
            let call_cont = self
                .module
                .declare_func_in_func(self.runtime_funcs.call_continuation, self.builder.func);
            self.builder.ins().call(call_cont, &args);
            self.builder.ins().return_(&[]);
        } else {
            // Operator is a function
            let barrier = self.get_barrier();
            let op = self.value_codegen(operator);

            let args = if let Some(first) = args.first()
                && let Some(local) = first.to_local()
                && self.continuations.contains(&local)
            {
                &args[1..]
            } else {
                args
            };

            let [arg1, arg2, arg3, arg4, argn] = self.arg_slots_codegen(args, &HashSet::default());

            // Direct tail call to known function
            if let Some(local) = operator.to_local()
                && let Some((is_closed, func_id)) = self
                    .funcs
                    .get(&local)
                    .map(|known| (known.is_closed(), known.func_id))
            {
                let op = if is_closed {
                    op
                } else if matches!(self.live.fetch(&local), IrValue::Owned(_)) {
                    self.live.kill(local);
                    op
                } else {
                    self.clone_value_codegen(op)
                };
                let op_owned = self.builder.ins().band_imm_s(op, !(TAG as i64));
                self.drop_all_codegen();
                let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);
                self.builder
                    .ins()
                    .return_call(func_ref, &[op_owned, arg1, arg2, arg3, arg4, argn]);
                return;
            }

            // Check if the operator can be tail called:
            let tail_callable = self
                .module
                .declare_func_in_func(self.runtime_funcs.tail_callable, self.builder.func);
            let call = self.builder.ins().call(tail_callable, &[op]);
            let func_ptr = self.builder.inst_results(call)[0];

            let tail_call_block = self.builder.create_block();
            let return_to_tramp_block = self.builder.create_block();
            self.builder
                .ins()
                .brif(func_ptr, tail_call_block, &[], return_to_tramp_block, &[]);

            self.builder.switch_to_block(return_to_tramp_block);
            self.builder.seal_block(return_to_tramp_block);
            let apply = self
                .module
                .declare_func_in_func(self.runtime_funcs.apply, self.builder.func);
            self.builder
                .ins()
                .call(apply, &[op, arg1, arg2, arg3, arg4, argn, barrier]);
            self.drop_all_codegen();
            self.builder.ins().return_(&[]);

            self.builder.switch_to_block(tail_call_block);
            self.builder.seal_block(tail_call_block);
            let op_owned = if let Some(local) = operator.to_local()
                && matches!(self.live.fetch(&local), IrValue::Owned(_))
            {
                self.live.kill(local);
                op
            } else {
                self.clone_value_codegen(op)
            };
            let op_owned = self.builder.ins().band_imm_s(op_owned, !(TAG as i64));
            self.drop_all_codegen();
            let sig = self.builder.import_signature(user_sig());
            self.builder.ins().return_call_indirect(
                sig,
                func_ptr,
                &[op_owned, arg1, arg2, arg3, arg4, argn],
            );
        }
    }

    fn jump_codegen(&mut self, to: Block, local: Local, args: &[CpsValue]) {
        let live_after = self.liveness.live_after_jump(local);

        let vals = args
            .iter()
            .map(|arg| self.value_codegen(arg))
            .collect::<Vec<_>>();

        // Transfer or clone the arguments.
        let block_args = self
            .take_args(args, &vals, live_after)
            .into_iter()
            .map(BlockArg::Value)
            .collect::<Vec<_>>();

        // Drop the values that do not survive the jump.
        self.drop_dead_codegen(live_after);
        self.builder.ins().jump(to, &block_args);
    }

    fn halt_codegen(&mut self, args: &CpsValue) {
        let val = self.value_codegen(args);
        let barrier = self.get_barrier();
        let halt = self
            .module
            .declare_func_in_func(self.runtime_funcs.halt, self.builder.func);
        self.builder.ins().call(halt, &[val, barrier]);
        self.drop_all_codegen();
        self.builder.ins().return_(&[]);
    }

    fn if_codegen(
        &mut self,
        cond: &CpsValue,
        success: Cps,
        failure: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let cond = self.value_codegen(cond);
        let cond = self
            .builder
            .ins()
            .icmp_imm_s(IntCC::NotEqual, cond, FALSE_VALUE as i64);

        // Because our compiler is not particularly sophisticated right now, we
        // can guarantee that both branches terminate. Thus, no merge basic
        // block.
        let success_block = self.builder.create_block();
        let failure_block = self.builder.create_block();

        self.builder
            .ins()
            .brif(cond, success_block, &[], failure_block, &[]);

        self.live.push_frame();
        self.builder.switch_to_block(success_block);
        self.builder.seal_block(success_block);
        self.cps_codegen(success, deferred_procs, deferred_local_conts);
        self.live.pop_frame();

        self.live.push_frame();
        self.builder.switch_to_block(failure_block);
        self.builder.seal_block(failure_block);
        self.cps_codegen(failure, deferred_procs, deferred_local_conts);
        self.live.pop_frame();
    }

    fn raise_codegen(&mut self, val: Value) {
        let barrier = self.get_barrier();
        let raise = self
            .module
            .declare_func_in_func(self.runtime_funcs.raise_rt, self.builder.func);
        self.builder.ins().call(raise, &[val, barrier]);
        self.builder.ins().return_(&[]);
    }

    fn store_codegen(
        &mut self,
        from: &CpsValue,
        to: &CpsValue,
        cexpr: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let from = self.value_codegen(from);
        let to = match to {
            CpsValue::Var(Var::Global(global)) => {
                let mut globals_pool = Runtime::handle().0.globals_pool.lock();
                globals_pool.insert(global.clone());
                self.builder.ins().iconst(
                    types::I64,
                    SchemeValue::as_raw(&global.val.clone().into_value()) as i64,
                )
            }
            CpsValue::Var(Var::Local(local)) => match self.live.fetch(local) {
                IrValue::Cell(to) | IrValue::CellRef(to) => *to,
                _ => panic!("{to:?} is not a pointer"),
            },
            _ => panic!("{to:?} is not a pointer"),
        };
        let store = self
            .module
            .declare_func_in_func(self.runtime_funcs.store, self.builder.func);
        self.builder.ins().call(store, &[from, to]);
        self.cps_codegen(cexpr, deferred_procs, deferred_local_conts)
    }

    fn alloc_array(&mut self, len: usize) -> StackSlot {
        self.builder.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            len as u32 * 8,
            0,
        ))
    }

    fn array_store(&mut self, slot: StackSlot, i: usize, val: Value) {
        self.builder
            .ins()
            .stack_store(types::I64, val, slot, i as i32 * 8);
    }

    fn array_load(&mut self, slot: StackSlot, i: usize) -> Value {
        self.builder
            .ins()
            .stack_load(types::I64, types::I64, slot, i as i32 * 8)
    }

    fn fix_codegen(
        &mut self,
        bindings: Vec<LambdaBinding>,
        cexp: Cps,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        // Collect the function, escaping continuation and local continuation
        // bundles.
        let mut proc_bundles = Vec::new();
        let mut escaping_cont_bundles = Vec::new();
        let mut local_cont_bundles = Vec::new();
        for binding in bindings.into_iter() {
            let is_func = binding.is_func();
            let bundle = ProcedureBundle::new(
                binding.val,
                binding.args,
                binding.body,
                binding.span,
                self.continuations,
                self.free_vars,
                self.funcs,
                self.module,
            );
            if bind_closed(binding.val, self.funcs, &mut self.builder, &mut self.live) {
                deferred_procs.push(bundle);
            } else if is_func {
                proc_bundles.push(bundle);
            } else if self.escaping.contains(binding.val) {
                self.continuations.insert(binding.val);
                escaping_cont_bundles.push(bundle);
            } else {
                local_cont_bundles.push(bundle);
            }
        }

        // The set of functions bound in this Fix. A binding's body may
        // reference any of these, including itself, so we cannot resolve them
        // until after all of the functions have been allocated.
        let fix_vals = proc_bundles.iter().map(|b| b.val).collect::<HashSet<_>>();

        // Allocate all of the functions. The functions are rooted and thus we
        // have exclusive mutable access to them.
        for bundle in &proc_bundles {
            self.alloc_procedure_codegen(bundle, &fix_vals);
        }

        // Patch any functions that were created by the fix primitive into the
        // environment of the functions.
        for bundle in &proc_bundles {
            self.patch_env_codegen(bundle, &fix_vals);
        }

        // Now that we no longer need mutable access, unroot the functions.
        for bundle in &proc_bundles {
            self.unroot_proc_codegen(bundle);
        }

        // Alloc escaping continuations after the procedures because the
        // former can reference the latter.
        for bundle in &escaping_cont_bundles {
            self.alloc_procedure_codegen(bundle, &HashSet::default());
        }

        for bundle in &local_cont_bundles {
            let cont_block = self.builder.create_block();
            self.local_cont_blocks.insert(bundle.val, cont_block);
            self.local_cont_scopes.insert(bundle.val, self.live.clone());
        }

        deferred_procs.extend(proc_bundles);
        deferred_procs.extend(escaping_cont_bundles);
        deferred_local_conts.extend(local_cont_bundles);

        self.cps_codegen(cexp, deferred_procs, deferred_local_conts);
    }

    fn local_cont_codegen(
        &mut self,
        bundle: ProcedureBundle,
        deferred_procs: &mut Vec<ProcedureBundle>,
        deferred_local_conts: &mut Vec<ProcedureBundle>,
    ) {
        let cont_block = self.local_cont_blocks[&bundle.val];
        self.builder.switch_to_block(cont_block);

        // Restore the live values to their state at the continuation's
        // definition:
        self.live = self.local_cont_scopes[&bundle.val].clone();
        let liveness = self.liveness;
        let live_in = liveness.live_in(bundle.body.dest);
        for (var, _) in self.live.owned() {
            if !live_in.contains(&var) && Some(var) != self.proc_local {
                self.live.kill(var);
            }
        }

        let mut param_vals = Vec::new();
        for arg in &bundle.args.args {
            let value = self.builder.append_block_param(cont_block, types::I64);
            param_vals.push((*arg, value));
        }

        for (arg, param_val) in param_vals {
            self.live.bind(arg, IrValue::Owned(param_val));
        }

        // No need to rebind env variables, they are already present
        self.cps_codegen(bundle.body, deferred_procs, deferred_local_conts);
    }

    fn alloc_procedure_codegen(&mut self, bundle: &ProcedureBundle, fix_vals: &HashSet<Local>) {
        let func_ref = self
            .module
            .declare_func_in_func(bundle.func_id, self.builder.func);
        let func_ptr = self.builder.ins().func_addr(types::I64, func_ref);

        if bundle.args.continuation.is_some() {
            // This is a closure.
            // Construct the env array. Recursive references between functions get
            // a placeholder that will be overwritten once every function in the
            // group has been allocated.
            let env = self.alloc_array(bundle.env.len());
            for (i, env_var) in bundle.env.iter().enumerate() {
                let val = if fix_vals.contains(env_var) {
                    // Undefined
                    self.builder.ins().iconst(types::I64, Tag::Record as i64)
                } else {
                    match *self.live.fetch(env_var) {
                        IrValue::Cell(val)
                        | IrValue::CellRef(val)
                        | IrValue::Ref(val)
                        | IrValue::Owned(val) => val,
                        IrValue::Dead => unreachable!("{env_var:?} is dead"),
                    }
                };
                self.array_store(env, i, val);
            }

            let env_addr = self.builder.ins().stack_addr(types::I64, env, 0);
            let env_len = self
                .builder
                .ins()
                .iconst(types::I32, bundle.env.len() as i64);

            let mut args = vec![func_ptr, env_addr, env_len];
            args.push(if let Some(ref loc) = bundle.loc {
                let debug_info = ProcDebugInfo::new(
                    bundle.val.name,
                    bundle.args.args.clone(),
                    bundle.args.is_variadic,
                    loc.clone(),
                );
                let debug_info_ptr = debug_info as *const ProcDebugInfo;
                self.builder.ins().iconst(types::I64, debug_info_ptr as i64)
            } else {
                self.builder.ins().iconst(types::I64, 0)
            });
            let make_user = self
                .module
                .declare_func_in_func(self.runtime_funcs.make_user, self.builder.func);
            let call = self.builder.ins().call(make_user, &args);
            let proc = self.builder.inst_results(call)[0];
            self.live.bind(bundle.val, IrValue::Owned(proc));
        } else {
            // This is a continuation, we allocate the procedure by pushing the
            // environment and function pointer onto the call stack.
            let func_ptr = self
                .builder
                .ins()
                .bor_imm_s(func_ptr, Tag::ReturnAddress as i64);

            let fast_block = self.builder.create_block();
            let slow_block = self.builder.create_block();
            let merge_block = self.builder.create_block();

            let barrier = self.builder.ins().get_pinned_reg(types::I64);

            // Load the length from the stack and check if it fits the number of
            // desired env variables:
            let stack_len = self.builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );
            let stack_cap = self.builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::CAP_OFFSET) as i32,
            );
            let new_stack_len = self
                .builder
                .ins()
                .iadd_imm_s(stack_len, (bundle.env.len() + 1) as i64);
            let fits_len =
                self.builder
                    .ins()
                    .icmp(IntCC::UnsignedLessThan, new_stack_len, stack_cap);

            self.builder
                .ins()
                .brif(fits_len, fast_block, &[], slow_block, &[]);

            // Fast path: copy the environment and add the length
            self.builder.switch_to_block(fast_block);
            self.builder.seal_block(fast_block);

            let stack_segment = self.builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::SEGMENT_OFFSET) as i32,
            );

            // Find the top of the stack:
            let stack_segment_offset = self.builder.ins().ishl_imm_s(stack_len, 3);
            let stack_segment_top = self.builder.ins().iadd(stack_segment, stack_segment_offset);

            // Push the environment:
            for (i, env_var) in bundle.env.iter().enumerate() {
                let val = match *self.live.fetch(env_var) {
                    IrValue::Cell(val)
                    | IrValue::CellRef(val)
                    | IrValue::Ref(val)
                    | IrValue::Owned(val) => val,
                    IrValue::Dead => unreachable!("{env_var:?} is dead"),
                };
                self.clone_value_codegen(val);
                self.builder.ins().store(
                    MemFlagsData::new(),
                    val,
                    stack_segment_top,
                    (i * 8) as i32,
                );
            }

            // Push the function pointer:
            self.builder.ins().store(
                MemFlagsData::new(),
                func_ptr,
                stack_segment_top,
                (bundle.env.len() * 8) as i32,
            );

            self.builder.ins().store(
                MemFlagsData::new(),
                new_stack_len,
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );

            self.builder.ins().jump(merge_block, &[]);

            // Slow path: repeatedly call push_env
            self.builder.switch_to_block(slow_block);
            self.builder.seal_block(slow_block);
            self.builder.set_cold_block(slow_block);

            let push_env = self
                .module
                .declare_func_in_func(self.runtime_funcs.push_env, self.builder.func);
            for env_var in bundle.env.iter() {
                let val = match *self.live.fetch(env_var) {
                    IrValue::Cell(val)
                    | IrValue::CellRef(val)
                    | IrValue::Ref(val)
                    | IrValue::Owned(val) => val,
                    IrValue::Dead => unreachable!("{env_var:?} is dead"),
                };
                self.builder.ins().call(push_env, &[barrier, val]);
            }
            self.builder.ins().call(push_env, &[barrier, func_ptr]);
            self.builder.ins().jump(merge_block, &[]);

            self.builder.switch_to_block(merge_block);
            self.builder.seal_block(merge_block);
        }
    }

    fn patch_env_codegen(&mut self, bundle: &ProcedureBundle, fix_vals: &HashSet<Local>) {
        // Continuations do not need to be patched.
        if bundle.args.continuation.is_none() {
            return;
        }

        let (IrValue::Ref(proc) | IrValue::Owned(proc)) = self.live.fetch(&bundle.val) else {
            unreachable!();
        };

        let patch_fn = self
            .module
            .declare_func_in_func(self.runtime_funcs.patch_env_slot, self.builder.func);

        for (i, env_var) in bundle.env.iter().enumerate() {
            if !fix_vals.contains(env_var) {
                continue;
            }
            let (IrValue::Ref(target) | IrValue::Owned(target)) = self.live.fetch(env_var) else {
                unreachable!();
            };
            let target = *target;
            let slot_idx = self.builder.ins().iconst(types::I32, i as i64);
            self.builder
                .ins()
                .call(patch_fn, &[*proc, slot_idx, target]);
        }
    }

    fn unroot_proc_codegen(&mut self, bundle: &ProcedureBundle) {
        if bundle.args.continuation.is_none() {
            return;
        }

        let (IrValue::Ref(proc) | IrValue::Owned(proc)) = self.live.fetch(&bundle.val) else {
            unreachable!();
        };

        let unroot_proc = self
            .module
            .declare_func_in_func(self.runtime_funcs.unroot_proc, self.builder.func);

        self.builder.ins().call(unroot_proc, &[*proc]);
    }
}

pub struct ProcedureBundle {
    func_id: FuncId,
    val: Local,
    env: Vec<Local>,
    args: LambdaArgs,
    body: Cps,
    loc: Option<Span>,
}

const NUM_ARG_SLOTS: usize = crate::proc::MAX_DIRECT_ARGS + 1;

const PROC_PARAM: usize = 0;
const USER_ARG1_PARAM: usize = PROC_PARAM + 1;

fn user_sig() -> Signature {
    let mut sig = Signature::new(CallConv::Tail);
    sig.params.push(AbiParam::new(types::I64)); // Owned procedure value
    sig.params
        .extend((0..NUM_ARG_SLOTS).map(|_| AbiParam::new(types::I64))); // Arg1..Arg4, Argn
    sig
}

const CONT_ARG1_PARAM: usize = 0;

fn cont_sig() -> Signature {
    let mut sig = Signature::new(CallConv::Tail);
    sig.params
        .extend((0..NUM_ARG_SLOTS).map(|_| AbiParam::new(types::I64))); // Arg1..Arg4, Argn
    sig
}

fn sig(args: &LambdaArgs) -> Signature {
    if args.continuation.is_some() {
        user_sig()
    } else {
        cont_sig()
    }
}

impl ProcedureBundle {
    #[allow(clippy::too_many_arguments)]
    fn new(
        val: Local,
        args: LambdaArgs,
        body: Cps,
        loc: Option<Span>,
        continuations: &HashSet<Local>,
        free_vars: &FreeVariables,
        funcs: &mut HashMap<Local, Function>,
        module: &mut JITModule,
    ) -> Self {
        let func_id = funcs
            .entry(val)
            .or_insert_with(|| Function {
                func_id: module
                    .declare_anonymous_function(&sig(&args))
                    .expect("Could not declare function"),
                closed: None,
            })
            .func_id;

        let env = free_vars
            .free_in(body.dest)
            .difference(&args.iter().cloned().collect::<HashSet<_>>())
            .cloned()
            .filter(|var| {
                !continuations.contains(var) && !funcs.get(var).is_some_and(Function::is_closed)
            })
            .collect::<Vec<_>>();

        Self {
            func_id,
            val,
            env,
            args,
            body,
            loc,
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn codegen(
        self,
        runtime_funcs: &RuntimeFunctions,
        cells: &HashSet<Local>,
        escaping: &Escaping,
        liveness: &Liveness,
        free_vars: &FreeVariables,
        funcs: &mut HashMap<Local, Function>,
        continuations: &mut HashSet<Local>,
        module: &mut JITModule,
        deferred_procs: &mut Vec<Self>,
    ) {
        let mut builder_context = FunctionBuilderContext::new();
        let mut ctx = module.make_context();
        let is_user = self.args.continuation.is_some();
        ctx.func.signature = sig(&self.args);

        let arg1_param = if is_user {
            USER_ARG1_PARAM
        } else {
            CONT_ARG1_PARAM
        };

        let mut builder = FunctionBuilder::new(&mut ctx.func, &mut builder_context);
        let mut live = LiveValues::new();

        let entry_block = builder.create_block();
        builder.append_block_params_for_function_params(entry_block);
        builder.switch_to_block(entry_block);
        builder.seal_block(entry_block);

        // Bind closed functions:
        for free_var in free_vars.free_in(self.body.dest) {
            bind_closed(*free_var, funcs, &mut builder, &mut live);
        }

        // Load environment:
        let proc_local = if is_user {
            // Load the environment from the self (proc) parameter:
            let proc_ptr = builder.block_params(entry_block)[PROC_PARAM];
            let proc = builder.ins().bor_imm_s(proc_ptr, Tag::Procedure as i64);
            let proc_local = Local::gensym();
            live.bind(
                proc_local,
                if funcs.get(&self.val).is_some_and(Function::is_closed) {
                    IrValue::Ref(proc)
                } else {
                    IrValue::Owned(proc)
                },
            );

            let env_offset = ProcedureInner::env_offset();
            for (i, env_var) in self.env.iter().enumerate() {
                let var = builder.ins().load(
                    types::I64,
                    MemFlagsData::new(),
                    proc_ptr,
                    (env_offset + i * 8) as i32,
                );
                let var = if cells.contains(env_var) {
                    // We cannot kill the cell
                    IrValue::CellRef(var)
                } else {
                    IrValue::Ref(var)
                };
                live.bind(*env_var, var);
            }

            Some(proc_local)
        } else if !self.env.is_empty() {
            // Simple optimization: check if the current stack size fits the
            // environment; if it does, we can simply subtract the length and
            // read the values.

            let fast_block = builder.create_block();
            let slow_block = builder.create_block();
            let merge_block = builder.create_block();

            for _ in 0..self.env.len() {
                builder.append_block_param(merge_block, types::I64);
            }

            let barrier = builder.ins().get_pinned_reg(types::I64);

            // Load the length from the stack and check if it fits the number of
            // desired env variables:
            let stack_len = builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );
            let fits_len = builder.ins().icmp_imm_u(
                IntCC::UnsignedGreaterThanOrEqual,
                stack_len,
                self.env.len() as i64,
            );
            builder
                .ins()
                .brif(fits_len, fast_block, &[], slow_block, &[]);

            // Fast path: copy the environment and subtract the length
            builder.switch_to_block(fast_block);
            builder.seal_block(fast_block);

            let stack_segment = builder.ins().load(
                types::I64,
                MemFlagsData::new(),
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::SEGMENT_OFFSET) as i32,
            );

            // Find the top of the stack:
            let stack_segment_offset = builder.ins().ishl_imm_s(stack_len, 3);
            let stack_segment_top = builder.ins().iadd(stack_segment, stack_segment_offset);

            // Load the environment:
            let env = (0..self.env.len())
                .map(|i| {
                    BlockArg::Value(builder.ins().load(
                        types::I64,
                        MemFlagsData::new(),
                        stack_segment_top,
                        -(((i + 1) * 8) as i32),
                    ))
                })
                .collect::<Vec<_>>();

            let new_stack_len = builder
                .ins()
                .iadd_imm_s(stack_len, -(self.env.len() as i64));
            builder.ins().store(
                MemFlagsData::new(),
                new_stack_len,
                barrier,
                (ContBarrier::CALL_STACK_OFFSET + StackRecord::LEN_OFFSET) as i32,
            );

            builder.ins().jump(merge_block, &env);

            // Slow path: load the environment by repeatedly calling pop_env
            builder.switch_to_block(slow_block);
            builder.seal_block(slow_block);
            builder.set_cold_block(slow_block);

            let pop_env = module.declare_func_in_func(runtime_funcs.pop_env, builder.func);
            let env = (0..self.env.len())
                .map(|_| {
                    let call = builder.ins().call(pop_env, &[barrier]);
                    BlockArg::Value(builder.inst_results(call)[0])
                })
                .collect::<Vec<_>>();

            builder.ins().jump(merge_block, &env);

            builder.switch_to_block(merge_block);
            builder.seal_block(merge_block);

            for (env_var, var) in self
                .env
                .iter()
                .zip(builder.block_params(merge_block).iter().rev())
            {
                let var = if cells.contains(env_var) {
                    IrValue::Cell(*var)
                } else {
                    IrValue::Owned(*var)
                };
                live.bind(*env_var, var);
            }

            None
        } else {
            None
        };

        // Function prologue: check and unpack the arguments
        let arg_slots: [Value; NUM_ARG_SLOTS] = {
            let block_params = builder.block_params(entry_block);
            array::from_fn(|i| block_params[arg1_param + i])
        };

        let num_required = self.args.num_required();
        let variadic = self.args.is_variadic;

        if num_required <= crate::proc::MAX_DIRECT_ARGS {
            // Fast path: no argument touches the argn list.
            let mut err_block: Option<Block> = None;
            let mut check = |cond: Value, builder: &mut FunctionBuilder| {
                let err = *err_block.get_or_insert_with(|| builder.create_block());
                let ok = builder.create_block();
                builder.ins().brif(cond, ok, &[], err, &[]);
                builder.switch_to_block(ok);
                builder.seal_block(ok);
            };

            for slot in arg_slots.iter().take(num_required) {
                let defined =
                    builder
                        .ins()
                        .icmp_imm_s(IntCC::NotEqual, *slot, UNDEFINED_VALUE as i64);
                check(defined, &mut builder);
            }

            if !variadic {
                let no_extra = if num_required < crate::proc::MAX_DIRECT_ARGS {
                    builder.ins().icmp_imm_s(
                        IntCC::Equal,
                        arg_slots[num_required],
                        UNDEFINED_VALUE as i64,
                    )
                } else {
                    builder.ins().icmp_imm_s(
                        IntCC::Equal,
                        arg_slots[crate::proc::MAX_DIRECT_ARGS],
                        NULL_VALUE as i64,
                    )
                };
                check(no_extra, &mut builder);
            }

            if let Some(err_block) = err_block {
                let ok_block = builder.current_block().unwrap();
                builder.switch_to_block(err_block);
                builder.seal_block(err_block);
                builder.set_cold_block(err_block);
                let dropv = module.declare_func_in_func(runtime_funcs.dropv, builder.func);
                for (_, val) in live.owned() {
                    builder.ins().call(dropv, &[val]);
                }
                let num_required_v = builder.ins().iconst(types::I32, num_required as i64);
                let raise_wrong_num_args =
                    module.declare_func_in_func(runtime_funcs.raise_wrong_num_args, builder.func);
                let barrier = builder.ins().get_pinned_reg(types::I64);
                builder.ins().call(
                    raise_wrong_num_args,
                    &[
                        arg_slots[0],
                        arg_slots[1],
                        arg_slots[2],
                        arg_slots[3],
                        arg_slots[4],
                        num_required_v,
                        barrier,
                    ],
                );
                builder.ins().return_(&[]);

                builder.switch_to_block(ok_block);
            }

            for (i, arg) in self.args.args.iter().take(num_required).enumerate() {
                live.bind(*arg, IrValue::Owned(arg_slots[i]));
            }

            if variadic {
                // Collect the rest args into a list:
                let cons = module.declare_func_in_func(runtime_funcs.cons, builder.func);
                let dropv = module.declare_func_in_func(runtime_funcs.dropv, builder.func);

                let mut rest = arg_slots[crate::proc::MAX_DIRECT_ARGS];
                for i in (num_required..crate::proc::MAX_DIRECT_ARGS).rev() {
                    let slot = arg_slots[i];
                    let is_undef =
                        builder
                            .ins()
                            .icmp_imm_s(IntCC::Equal, slot, UNDEFINED_VALUE as i64);
                    let cons_block = builder.create_block();
                    let cont_block = builder.create_block();
                    builder.append_block_param(cont_block, types::I64);
                    builder.ins().brif(
                        is_undef,
                        cont_block,
                        &[BlockArg::Value(rest)],
                        cons_block,
                        &[],
                    );

                    builder.switch_to_block(cons_block);
                    builder.seal_block(cons_block);
                    let call = builder.ins().call(cons, &[slot, rest]);
                    let consed = builder.inst_results(call)[0];
                    builder.ins().call(dropv, &[slot]);
                    builder.ins().call(dropv, &[rest]);
                    builder.ins().jump(cont_block, &[BlockArg::Value(consed)]);

                    builder.switch_to_block(cont_block);
                    builder.seal_block(cont_block);
                    rest = builder.block_params(cont_block)[0];
                }

                live.bind(self.args.args[num_required], IrValue::Owned(rest));
            }
        } else {
            // Slow path: some required arguments live in the argn list.
            // TODO: car/cdr functions that do not error.
            let car = module.declare_func_in_func(runtime_funcs.car, builder.func);
            let cdr = module.declare_func_in_func(runtime_funcs.cdr, builder.func);
            let clonev = module.declare_func_in_func(runtime_funcs.clonev, builder.func);
            let dropv = module.declare_func_in_func(runtime_funcs.dropv, builder.func);

            let scratch_slot = builder.create_sized_stack_slot(StackSlotData::new(
                StackSlotKind::ExplicitSlot,
                8,
                0,
            ));
            let scratch_addr = builder.ins().stack_addr(types::I64, scratch_slot, 0);

            let raise_block = builder.create_block();

            // Check every direct slot for undefined:
            for slot in arg_slots.iter().take(crate::proc::MAX_DIRECT_ARGS) {
                let defined =
                    builder
                        .ins()
                        .icmp_imm_s(IntCC::NotEqual, *slot, UNDEFINED_VALUE as i64);
                let ok_block = builder.create_block();
                builder.ins().brif(defined, ok_block, &[], raise_block, &[]);
                builder.switch_to_block(ok_block);
                builder.seal_block(ok_block);
            }

            // Extract the required arguments from the argn list
            let argn = arg_slots[crate::proc::MAX_DIRECT_ARGS];
            let mut extracted = Vec::new();
            let clone_call = builder.ins().call(clonev, &[argn]);
            let mut cur = builder.inst_results(clone_call)[0];
            for _ in crate::proc::MAX_DIRECT_ARGS..num_required {
                let is_null = builder
                    .ins()
                    .icmp_imm_s(IntCC::Equal, cur, NULL_VALUE as i64);
                let err_block = builder.create_block();
                let cont_block = builder.create_block();
                builder.ins().brif(is_null, err_block, &[], cont_block, &[]);

                // Too few arguments: drop the values extracted so far.
                builder.switch_to_block(err_block);
                builder.seal_block(err_block);
                builder.set_cold_block(err_block);
                for val in &extracted {
                    builder.ins().call(dropv, &[*val]);
                }
                builder.ins().jump(raise_block, &[]);

                builder.switch_to_block(cont_block);
                builder.seal_block(cont_block);
                let call = builder.ins().call(car, &[cur, scratch_addr]);
                extracted.push(builder.inst_results(call)[0]);
                let call = builder.ins().call(cdr, &[cur, scratch_addr]);
                let next = builder.inst_results(call)[0];
                builder.ins().call(dropv, &[cur]);
                cur = next;
            }

            let rest = if variadic {
                // The remainder of the list is the rest argument.
                Some(cur)
            } else {
                // The list must be exhausted if the function is not variadic
                let is_null = builder
                    .ins()
                    .icmp_imm_s(IntCC::Equal, cur, NULL_VALUE as i64);
                let err_block = builder.create_block();
                let done_block = builder.create_block();
                builder.ins().brif(is_null, done_block, &[], err_block, &[]);

                // Too many arguments: drop the rest of the list and the
                // extracted values, and raise.
                builder.switch_to_block(err_block);
                builder.seal_block(err_block);
                builder.set_cold_block(err_block);
                builder.ins().call(dropv, &[cur]);
                for val in &extracted {
                    builder.ins().call(dropv, &[*val]);
                }
                builder.ins().jump(raise_block, &[]);

                builder.switch_to_block(done_block);
                builder.seal_block(done_block);
                None
            };

            let body_block = builder.create_block();
            builder.ins().jump(body_block, &[]);

            builder.switch_to_block(raise_block);
            builder.seal_block(raise_block);
            builder.set_cold_block(raise_block);
            for (_, val) in live.owned() {
                builder.ins().call(dropv, &[val]);
            }
            let num_required_v = builder.ins().iconst(types::I32, num_required as i64);
            let raise_wrong_num_args =
                module.declare_func_in_func(runtime_funcs.raise_wrong_num_args, builder.func);
            let barrier = builder.ins().get_pinned_reg(types::I64);
            builder.ins().call(
                raise_wrong_num_args,
                &[
                    arg_slots[0],
                    arg_slots[1],
                    arg_slots[2],
                    arg_slots[3],
                    arg_slots[4],
                    num_required_v,
                    barrier,
                ],
            );
            builder.ins().return_(&[]);

            builder.switch_to_block(body_block);
            builder.seal_block(body_block);

            // Everything extracted is a clone; release the original list.
            builder.ins().call(dropv, &[argn]);

            for (i, arg) in self.args.args.iter().enumerate() {
                let var = if i < crate::proc::MAX_DIRECT_ARGS {
                    arg_slots[i]
                } else if i < num_required {
                    extracted[i - crate::proc::MAX_DIRECT_ARGS]
                } else {
                    rest.unwrap()
                };
                live.bind(*arg, IrValue::Owned(var));
            }
        }

        continuations.extend(self.args.continuation);

        let mut cu = CompilationUnit::new(
            builder,
            live,
            proc_local,
            runtime_funcs,
            escaping,
            liveness,
            free_vars,
            funcs,
            continuations,
            module,
        );

        let mut deferred_local_conts = Vec::new();
        cu.cps_codegen(self.body, deferred_procs, &mut deferred_local_conts);

        while let Some(local_cont) = deferred_local_conts.pop() {
            cu.local_cont_codegen(local_cont, deferred_procs, &mut deferred_local_conts);
        }

        // Seal all of the local continuations
        for block in cu.local_cont_blocks.values() {
            cu.builder.seal_block(*block);
        }

        cu.builder.finalize(module.target_config());

        module.define_function(self.func_id, &mut ctx).unwrap();
        module.clear_context(&mut ctx);
    }
}
