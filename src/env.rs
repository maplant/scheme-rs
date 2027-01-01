//! Scheme lexical environments.

use std::{
    collections::{BTreeSet, hash_map::Entry},
    fmt,
    hash::{Hash, Hasher},
    path::{Path, PathBuf},
    sync::{
        Arc, LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};

#[cfg(feature = "async")]
use async_lock::{Mutex as Progress, MutexGuard as ProgressGuard, RwLock};
use parking_lot::Mutex;
#[cfg(not(feature = "async"))]
use parking_lot::{Mutex as Progress, MutexGuard as ProgressGuard, RwLock};
use scheme_rs_macros::{Embeddable, maybe_async, maybe_await};

#[cfg(feature = "async")]
use futures::future::BoxFuture;

pub use crate::ast::{AllowList, ImportPolicy};
use crate::{
    HashMap, HashSet,
    ast::{Definitions, ExportSet, ImportSet, LibraryName, LibrarySpec, ParseContext, Primitive},
    cps::compile::evaluate,
    exceptions::Exception,
    gc::{GcScope, Mutator, RootedValue, Trace},
    proc::{Procedure, RootedProcedure},
    registry::{RegistryInner, primitives_lib},
    runtime::Runtime,
    symbols::Symbol,
    syntax::{Identifier, RootedSyntax, Syntax},
    value::{Cell, RootedCell, Value},
};

pub(crate) mod error {
    use crate::exceptions::Message;

    use super::*;

    pub(crate) fn name_bound_multiple_times(name: Symbol) -> Exception {
        Exception::from(Message::new(format!("`{name}` bound multiple times")))
    }
}

#[derive(Clone)]
pub(crate) enum TopLevelBinding {
    Unexpanded(TopLevelEnvironment),
    /// A global and the environment that defines it.
    Global(Global, TopLevelEnvironment),
    Keyword(RootedProcedure),
    Primitive(Primitive),
}

impl TopLevelBinding {
    fn lookup(binding: &Binding) -> Option<TopLevelBinding> {
        TOP_LEVEL_BINDINGS.lock().get(binding).cloned()
    }

    pub(crate) fn define(self, binding: Binding) {
        TOP_LEVEL_BINDINGS.lock().insert(binding, self);
    }
}

/// Do not allocate in the GC heap with the lock held: that can wait for a pause,
/// which waits for the threads that wait for the lock in a scope.
static TOP_LEVEL_BINDINGS: LazyLock<Mutex<HashMap<Binding, TopLevelBinding>>> =
    LazyLock::new(|| Mutex::new(HashMap::default()));

fn add_pending_top_level_binding(binding: Binding, origin: TopLevelEnvironment) {
    TOP_LEVEL_BINDINGS
        .lock()
        .entry(binding)
        .or_insert_with(|| TopLevelBinding::Unexpanded(origin));
}

pub(crate) struct TopLevelEnvironmentInner {
    pub(crate) kind: TopLevelKind,
    pub(crate) imports: RwLock<HashMap<Binding, TopLevelEnvironment>>,
    pub(crate) exports: HashMap<Symbol, Export>,
    /// Held while a thread expands or invokes the library. Others wait for this
    /// lock, never for a long time for the lock of `state`.
    pub(crate) progress: Progress<()>,
    pub(crate) state: Mutex<LibraryState>,
    pub(crate) scope: Scope,
}

impl TopLevelEnvironmentInner {
    pub(crate) fn new(
        kind: TopLevelKind,
        imports: HashMap<Binding, TopLevelEnvironment>,
        exports: HashMap<Symbol, Symbol>,
        scope: Scope,
        body: RootedSyntax,
    ) -> Self {
        let exports = exports
            .into_iter()
            .map(|(name, rename)| {
                let binding = Identifier::from_symbol(name, scope).bind();
                let origin = imports.get(&binding).cloned();
                (rename, Export { binding, origin })
            })
            .collect();

        Self {
            kind,
            imports: RwLock::new(imports),
            exports,
            progress: Progress::default(),
            state: Mutex::new(LibraryState::Unexpanded(body)),
            scope,
        }
    }
}

#[derive(Trace, Debug)]
pub enum TopLevelKind {
    /// A Repl is a library that does not have a name.
    Repl,
    /// A library has a name and an (optional) path.
    Libary {
        name: LibraryName,
        path: Option<PathBuf>,
    },
    /// A program has a path
    Program { path: PathBuf },
}

#[derive(Clone)]
pub(crate) struct Import {
    /// The original binding of the identifier before being renamed.
    pub(crate) binding: Binding,
    pub(crate) origin: TopLevelEnvironment,
}

#[derive(Clone)]
pub(crate) struct Export {
    pub(crate) binding: Binding,
    pub(crate) origin: Option<TopLevelEnvironment>,
}

/// A top level environment such as a library, program, or REPL.
#[derive(Trace, Clone)]
pub struct TopLevelEnvironment(#[trace(skip)] pub(crate) Arc<TopLevelEnvironmentInner>);

impl PartialEq for TopLevelEnvironment {
    fn eq(&self, rhs: &Self) -> bool {
        Arc::ptr_eq(&self.0, &rhs.0)
    }
}

impl Eq for TopLevelEnvironment {}

impl Hash for TopLevelEnvironment {
    fn hash<H>(&self, state: &mut H)
    where
        H: Hasher,
    {
        Arc::as_ptr(&self.0).hash(state)
    }
}

impl TopLevelEnvironment {
    pub fn new_repl() -> Self {
        let _ = Runtime::handle();
        let scope = Scope::new();
        let import = Symbol::intern("import");
        let import_binding = crate::registry::primitive(import);
        add_binding(Identifier::from_symbol(import, scope), import_binding);
        Self(Arc::new(TopLevelEnvironmentInner {
            kind: TopLevelKind::Repl,
            exports: HashMap::default(),
            imports: RwLock::new([(import_binding, primitives_lib())].into_iter().collect()),
            progress: Progress::default(),
            state: Mutex::new(LibraryState::Invoked),
            scope,
        }))
    }

    pub(crate) fn new_program(path: &Path) -> Self {
        let _ = Runtime::handle();
        let scope = Scope::new();
        Self(Arc::new(TopLevelEnvironmentInner {
            kind: TopLevelKind::Program {
                path: path.to_path_buf(),
            },
            exports: HashMap::default(),
            imports: RwLock::new(HashMap::default()),
            progress: Progress::default(),
            state: Mutex::new(LibraryState::Invoked),
            scope,
        }))
    }

    pub(crate) fn scope(&self) -> Scope {
        self.0.scope
    }

    #[maybe_async]
    pub fn from_spec(m: &mut Mutator, spec: LibrarySpec, path: PathBuf) -> Result<Self, Exception> {
        let registry = Runtime::handle().get_registry();
        let mut registry_inner = maybe_await!(registry.write(m));
        maybe_await!(Self::from_spec_with_scope(
            m,
            spec,
            path,
            Scope::new(),
            &mut registry_inner
        ))
    }

    #[maybe_async]
    pub(crate) fn from_spec_with_scope(
        m: &mut Mutator,
        spec: LibrarySpec,
        path: PathBuf,
        library_scope: Scope,
        registry: &mut RegistryInner,
    ) -> Result<Self, Exception> {
        // Import libraries:
        let mut bound_names = HashMap::<Symbol, Binding>::default();
        let mut imports = HashMap::<Binding, TopLevelEnvironment>::default();

        for lib_import in spec.imports.import_sets.into_iter() {
            // Record the import edge (and reject import cycles) before loading.
            registry.check_for_circular_dependencies(&spec.name.name, lib_import.library_name())?;
            for (name, import) in maybe_await!(registry.import(m, lib_import))? {
                if let Some(prev_binding) = bound_names.get(&name)
                    && prev_binding != &import.binding
                {
                    return Err(error::name_bound_multiple_times(name));
                }
                bound_names.insert(name, import.binding);
                add_pending_top_level_binding(import.binding, import.origin.clone());
                imports.insert(import.binding, import.origin);
                // Bind the new identifier in the global symbol table:
                add_binding(Identifier::from_symbol(name, library_scope), import.binding);
            }
        }

        let mut exports = HashMap::default();
        for export in spec.exports.export_sets.into_iter() {
            match export {
                ExportSet::Internal { rename, name } => {
                    let rename = if let Some(rename) = rename {
                        rename
                    } else {
                        name
                    };
                    exports.insert(name, rename);
                }
                ExportSet::External(lib_import) => {
                    for lib_import in lib_import.import_sets.into_iter() {
                        // Re-exports are dependencies too; record the edge.
                        registry.check_for_circular_dependencies(
                            &spec.name.name,
                            lib_import.library_name(),
                        )?;
                        for (name, import) in maybe_await!(registry.import(m, lib_import))? {
                            if let Some(prev_binding) = bound_names.get(&name)
                                && prev_binding != &import.binding
                            {
                                return Err(error::name_bound_multiple_times(name));
                            }
                            bound_names.insert(name, import.binding);
                            add_pending_top_level_binding(import.binding, import.origin.clone());
                            imports.insert(import.binding, import.origin);
                            // Bind the new identifier in the global symbol table:
                            add_binding(
                                Identifier::from_symbol(name, library_scope),
                                import.binding,
                            );
                            exports.insert(name, name);
                        }
                    }
                }
            }
        }

        let mut body = spec.body;
        body.add_scope(m, library_scope);

        Ok(Self(Arc::new(TopLevelEnvironmentInner::new(
            TopLevelKind::Libary {
                name: spec.name,
                path: Some(path),
            },
            imports,
            exports,
            library_scope,
            body,
        ))))
    }

    /// Evaluate the scheme expression in the provided environment and return
    /// the values. The `import_policy` controls which libraries may be imported;
    /// use `ImportPolicy::Allow` to permit all imports, or provide an allowlist
    /// of specific libraries.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    #[maybe_async]
    pub fn eval(
        &self,
        m: &mut Mutator,
        import_policy: impl Into<ImportPolicy>,
        code: &str,
    ) -> Result<Vec<RootedValue>, Exception> {
        let mut sexprs = Syntax::from_text(m, code, None)?;
        sexprs.add_scope(m, self.0.scope);
        let Some(list) = sexprs.as_list(m) else {
            return Err(Exception::syntax(sexprs, None));
        };
        let Some((end, body)) = list.split_last() else {
            return Err(Exception::syntax(sexprs, None));
        };
        if !end.is_null(m) {
            return Err(Exception::syntax(sexprs, None));
        }
        let ctxt = ParseContext::new(import_policy);
        let mut mutable_vars = HashSet::default();
        let body = maybe_await!(Definitions::parse(
            m,
            &ctxt,
            body,
            &Environment::Top(self.clone()),
            &sexprs,
            &mut mutable_vars,
        ))?;
        maybe_await!(evaluate(m, mutable_vars, &body))
    }

    /// As [`Self::eval`], for one expression that is already parsed.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    #[maybe_async]
    pub fn eval_sexpr(
        &self,
        m: &mut Mutator,
        import_policy: impl Into<ImportPolicy>,
        mut sexpr: RootedSyntax,
    ) -> Result<Vec<RootedValue>, Exception> {
        let ctxt = ParseContext::new(import_policy);
        sexpr.add_scope(m, self.0.scope);
        let mut mutable_vars = HashSet::default();
        let body = std::slice::from_ref(&sexpr);
        let body = maybe_await!(Definitions::parse(
            m,
            &ctxt,
            body,
            &Environment::Top(self.clone()),
            &sexpr,
            &mut mutable_vars,
        ))?;
        maybe_await!(evaluate(m, mutable_vars, &body))
    }

    /// Imports what `import_set` names, for example `"(rnrs)"` or
    /// `"(only (rnrs lists) fold-left)"`.
    ///
    /// # Panics
    ///
    /// If the thread is in a scope.
    #[maybe_async]
    pub fn import(&self, m: &mut Mutator, import_set: &str) -> Result<(), Exception> {
        let import_set = m.enter(|scope| self.parse_import_set(scope, import_set))?;
        maybe_await!(self.import_set(m, import_set))
    }

    #[maybe_async]
    pub(crate) fn import_set(
        &self,
        m: &mut Mutator,
        import_set: ImportSet,
    ) -> Result<(), Exception> {
        let registry = Runtime::handle().get_registry();
        let mut registry_inner = maybe_await!(registry.write(m));
        let scopes = import_set.library_ref().scopes.clone();
        let imports = maybe_await!(registry_inner.import(m, import_set))?;
        let mut this_imports = maybe_await!(self.0.imports.write());
        for (sym, import) in imports {
            match this_imports.entry(import.binding) {
                Entry::Occupied(prev_imported) if *prev_imported.key() != import.binding => {
                    return Err(error::name_bound_multiple_times(sym));
                }
                Entry::Vacant(slot) => {
                    add_pending_top_level_binding(import.binding, import.origin.clone());
                    add_binding(
                        Identifier {
                            sym,
                            scopes: scopes.clone(),
                        },
                        import.binding,
                    );
                    slot.insert(import.origin);
                }
                _ => (),
            }
        }
        Ok(())
    }

    /// The caller must be outside of a scope, because the thread that holds the lock
    /// can wait for a compilation.
    #[cfg(not(feature = "async"))]
    fn lock_progress(&self, _: &Mutator) -> ProgressGuard<'_, ()> {
        self.0.progress.lock()
    }

    #[cfg(feature = "async")]
    async fn lock_progress(&self, _: &mut Mutator) -> ProgressGuard<'_, ()> {
        self.0.progress.lock().await
    }

    #[maybe_async]
    pub(crate) fn maybe_expand(&self, m: &mut Mutator) -> Result<(), Exception> {
        let _progress = maybe_await!(self.lock_progress(m));
        maybe_await!(self.expand(m))
    }

    /// The caller holds the lock of `progress`.
    #[maybe_async]
    fn expand(&self, m: &mut Mutator) -> Result<(), Exception> {
        let body = {
            let mut state = self.0.state.lock();
            let LibraryState::Unexpanded(body) = &*state else {
                return Ok(());
            };
            let body = body.clone();
            *state = LibraryState::Expanding;
            body
        };
        let env = Environment::from(self.clone());
        let mut mutable_vars = HashSet::default();
        let expanded = maybe_await!(Definitions::parse_lib_body(
            m,
            &body,
            &env,
            &mut mutable_vars
        ))?;
        *self.0.state.lock() = LibraryState::Expanded {
            expanded,
            mutable_vars,
        };
        Ok(())
    }

    #[maybe_async]
    pub(crate) fn maybe_invoke(&self, m: &mut Mutator) -> Result<(), Exception> {
        let _progress = maybe_await!(self.lock_progress(m));
        maybe_await!(self.expand(m))?;

        let (defn_body, mutable_vars) = {
            let mut state = self.0.state.lock();
            match std::mem::replace(&mut *state, LibraryState::Invalid) {
                LibraryState::Expanded {
                    expanded,
                    mutable_vars,
                } => (expanded, mutable_vars),
                other => {
                    *state = other;
                    return Ok(());
                }
            }
        };
        let _ = maybe_await!(evaluate(m, mutable_vars, &defn_body))?;
        *self.0.state.lock() = LibraryState::Invoked;
        Ok(())
    }

    pub fn is_repl(&self) -> bool {
        matches!(self.0.kind, TopLevelKind::Repl)
    }

    pub fn def_var<'gc>(
        &self,
        scope: &GcScope<'gc>,
        binding: Binding,
        name: Symbol,
        value: Value<'gc>,
    ) -> Global {
        let mutable = self.0.exports.get(&name).map(|export| export.binding) != Some(binding);
        let global = Global::new(scope, name, Cell::new(scope, value), mutable);
        let mut bindings = TOP_LEVEL_BINDINGS.lock();
        if let Some(TopLevelBinding::Global(defined, _)) = bindings.get(&binding) {
            return defined.clone();
        }
        bindings.insert(
            binding,
            TopLevelBinding::Global(global.clone(), self.clone()),
        );
        global
    }

    #[cfg(not(feature = "async"))]
    pub fn lookup_var(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<Global>, Exception> {
        self.lookup_var_inner(m, binding)
    }

    #[cfg(feature = "async")]
    pub(crate) fn lookup_var<'a>(
        &'a self,
        m: &'a mut Mutator,
        binding: Binding,
    ) -> BoxFuture<'a, Result<Option<Global>, Exception>> {
        Box::pin(self.lookup_var_inner(m, binding))
    }

    #[maybe_async]
    pub fn lookup_var_inner(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<Global>, Exception> {
        match TopLevelBinding::lookup(&binding) {
            Some(TopLevelBinding::Unexpanded(unexpanded)) => {
                maybe_await!(unexpanded.maybe_expand(m))?;
                maybe_await!(self.lookup_var(m, binding))
            }
            Some(TopLevelBinding::Global(global, origin)) => {
                if *self != origin {
                    maybe_await!(origin.maybe_invoke(m))?;
                }
                Ok(Some(global))
            }
            _ => Ok(None),
        }
    }

    pub fn def_keyword<'gc>(
        &self,
        scope: &GcScope<'gc>,
        binding: Binding,
        transformer: Procedure<'gc>,
    ) {
        TopLevelBinding::Keyword(RootedProcedure::new(scope, transformer)).define(binding);
    }

    #[cfg(not(feature = "async"))]
    pub fn lookup_keyword(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<RootedProcedure>, Exception> {
        self.lookup_keyword_inner(m, binding)
    }

    #[cfg(feature = "async")]
    pub(crate) fn lookup_keyword<'a>(
        &'a self,
        m: &'a mut Mutator,
        binding: Binding,
    ) -> BoxFuture<'a, Result<Option<RootedProcedure>, Exception>> {
        Box::pin(self.lookup_keyword_inner(m, binding))
    }

    #[maybe_async]
    pub fn lookup_keyword_inner(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<RootedProcedure>, Exception> {
        if let Some(origin) = { maybe_await!(self.0.imports.read()).get(&binding).cloned() } {
            maybe_await!(origin.maybe_expand(m))?;
            maybe_await!(origin.lookup_keyword(m, binding))
        } else {
            match TopLevelBinding::lookup(&binding) {
                Some(TopLevelBinding::Unexpanded(unexpanded)) => {
                    maybe_await!(unexpanded.maybe_expand(m))?;
                    maybe_await!(self.lookup_keyword(m, binding))
                }
                Some(TopLevelBinding::Keyword(kw)) => Ok(Some(kw)),
                _ => Ok(None),
            }
        }
    }

    pub fn lookup_primitive(&self, binding: Binding) -> Option<Primitive> {
        if let Some(TopLevelBinding::Primitive(primitive)) = TopLevelBinding::lookup(&binding) {
            Some(primitive)
        } else {
            None
        }
    }

    fn parse_import_set(
        &self,
        scope: &GcScope<'_>,
        import_set: &str,
    ) -> Result<ImportSet, Exception> {
        let scopes = [self.scope()].into_iter().collect();
        ImportSet::from_str(scope, import_set, scopes)
    }
}

impl fmt::Debug for TopLevelEnvironment {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "%top")
    }
}

// TODO: Use these states to detect circular dependencies when we do our DFS.
// Or, alternatively, just handle circular dependencies like Guile does.
#[derive(Debug)]
pub(crate) enum LibraryState {
    Invalid,
    BridgesDefined,
    /// The body, a [`Syntax`].
    Unexpanded(RootedSyntax),
    Expanding,
    Expanded {
        expanded: Definitions,
        mutable_vars: HashSet<Local>,
    },
    Invoked,
}

#[derive(Debug, Clone)]
enum LocalBinding {
    Var(Local),
    Keyword(RootedProcedure),
    Pattern(Local, usize),
    Imported(TopLevelEnvironment),
}

#[derive(Debug)]
pub(crate) struct LexicalContour {
    up: Environment,
    bindings: Mutex<HashMap<Binding, LocalBinding>>,
    scope: Scope,
}

impl LexicalContour {
    fn def_var(&self, binding: Binding, name: Symbol) -> Local {
        let local = Local::gensym_with_name(name);
        self.bindings
            .lock()
            .insert(binding, LocalBinding::Var(local));
        local
    }

    fn def_keyword<'gc>(
        &self,
        scope: &GcScope<'gc>,
        binding: Binding,
        transformer: Procedure<'gc>,
    ) {
        let transformer = LocalBinding::Keyword(RootedProcedure::new(scope, transformer));
        self.bindings.lock().insert(binding, transformer);
    }

    #[maybe_async]
    fn lookup_keyword(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<RootedProcedure>, Exception> {
        if let Some(bound) = { self.bindings.lock().get(&binding).cloned() } {
            match bound {
                LocalBinding::Keyword(transformer) => Ok(Some(transformer)),
                LocalBinding::Imported(imported) => {
                    maybe_await!(imported.maybe_expand(m))?;
                    maybe_await!(imported.lookup_keyword(m, binding))
                }
                _ => Ok(None),
            }
        } else {
            maybe_await!(self.up.lookup_keyword(m, binding))
        }
    }

    #[maybe_async]
    fn lookup_var(&self, m: &mut Mutator, binding: Binding) -> Result<Option<Var>, Exception> {
        if let Some(bound) = { self.bindings.lock().get(&binding).cloned() } {
            match bound {
                LocalBinding::Var(local) => Ok(Some(Var::Local(local))),
                LocalBinding::Imported(imported) => {
                    // It is not possible for a local scope to import its
                    // containing top level environment, so we can always invoke
                    // here
                    maybe_await!(imported.maybe_invoke(m))?;
                    Ok(maybe_await!(imported.lookup_var(m, binding))?.map(Var::Global))
                }
                _ => Ok(None),
            }
        } else {
            maybe_await!(self.up.lookup_var(m, binding))
        }
    }

    fn lookup_primitive(&self, binding: Binding) -> Option<Primitive> {
        if let Some(bound) = self.bindings.lock().get(&binding) {
            match bound {
                LocalBinding::Imported(imported) => imported.lookup_primitive(binding),
                _ => None,
            }
        } else {
            self.up.lookup_primitive(binding)
        }
    }

    fn lookup_pattern_variable(&self, binding: Binding) -> Option<(Local, usize)> {
        if let Some(bound) = self.bindings.lock().get(&binding) {
            match bound {
                LocalBinding::Pattern(local, depth) => Some((*local, *depth)),
                _ => None,
            }
        } else {
            self.up.lookup_pattern_variable(binding)
        }
    }

    #[maybe_async]
    pub fn import_set(&self, m: &mut Mutator, import_set: ImportSet) -> Result<(), Exception> {
        let registry = Runtime::handle().get_registry();
        let mut registry_inner = maybe_await!(registry.write(m));

        // Check for circular dependencies:
        if let TopLevelKind::Libary { name, .. } = &self.fetch_top().0.kind {
            registry_inner
                .check_for_circular_dependencies(&name.name, import_set.library_name())?;
        }

        let scopes = import_set.library_ref().scopes.clone();
        let imports = maybe_await!(registry_inner.import(m, import_set))?;
        let mut bindings = self.bindings.lock();

        for (sym, import) in imports {
            let binding_type = LocalBinding::Imported(import.origin.clone());
            match bindings.entry(import.binding) {
                Entry::Occupied(prev_imported) if *prev_imported.key() != import.binding => {
                    return Err(error::name_bound_multiple_times(sym));
                }
                Entry::Vacant(slot) => {
                    add_pending_top_level_binding(import.binding, import.origin.clone());
                    add_binding(
                        Identifier {
                            sym,
                            scopes: scopes.clone(),
                        },
                        import.binding,
                    );
                    slot.insert(binding_type);
                }
                _ => (),
            }
        }
        Ok(())
    }

    pub fn fetch_top(&self) -> TopLevelEnvironment {
        self.up.fetch_top()
    }
}

/// A lexical contour
#[derive(Clone, Trace, Debug, Embeddable)]
#[scheme(sealed = true, opaque = true)]
pub(crate) enum Environment {
    Top(TopLevelEnvironment),
    LexicalContour(#[trace(skip)] Arc<LexicalContour>),
}

impl Environment {
    pub fn new_lexical_contour(&self, scope: Scope) -> Self {
        Self::LexicalContour(Arc::new(LexicalContour {
            up: self.clone(),
            bindings: Mutex::new(HashMap::default()),
            scope,
        }))
    }

    pub fn new_program_contour(top: &TopLevelEnvironment, inner_scope: Scope) -> Self {
        let top_env = Self::Top(top.clone());
        let import = Symbol::intern("import");
        let mut import_ident = Identifier::from_symbol(import, top.scope());
        import_ident.add_scope(inner_scope);
        let import_binding = crate::registry::primitive(import);
        add_binding(import_ident, import_binding);
        let inner_contour = LexicalContour {
            up: top_env,
            bindings: Mutex::new(
                [(import_binding, LocalBinding::Imported(primitives_lib()))]
                    .into_iter()
                    .collect(),
            ),
            scope: inner_scope,
        };
        Self::LexicalContour(Arc::new(inner_contour))
    }

    pub fn new_syntax_case_contour(
        &self,
        scope: Scope,
        expansion: Local,
        vars: HashMap<Binding, usize>,
    ) -> Self {
        Self::LexicalContour(Arc::new(LexicalContour {
            up: self.clone(),
            bindings: Mutex::new(
                vars.into_iter()
                    .map(|(binding, depth)| (binding, LocalBinding::Pattern(expansion, depth)))
                    .collect(),
            ),
            scope,
        }))
    }

    pub fn def_var(&self, m: &mut Mutator, binding: Binding, name: Symbol) -> Var {
        match self {
            Self::Top(top) => {
                Var::Global(m.enter(|scope| top.def_var(scope, binding, name, Value::undefined())))
            }
            Self::LexicalContour(lc) => Var::Local(lc.def_var(binding, name)),
        }
    }

    pub fn def_keyword<'gc>(
        &self,
        scope: &GcScope<'gc>,
        binding: Binding,
        transformer: Procedure<'gc>,
    ) {
        match self {
            Self::Top(top) => top.def_keyword(scope, binding, transformer),
            Self::LexicalContour(lc) => lc.def_keyword(scope, binding, transformer),
        }
    }

    #[cfg(not(feature = "async"))]
    pub fn lookup_keyword(
        &self,
        m: &mut Mutator,
        binding: Binding,
    ) -> Result<Option<RootedProcedure>, Exception> {
        match self {
            Self::Top(top) => top.lookup_keyword(m, binding),
            Self::LexicalContour(lc) => lc.lookup_keyword(m, binding),
        }
    }

    #[cfg(feature = "async")]
    pub fn lookup_keyword<'a>(
        &'a self,
        m: &'a mut Mutator,
        binding: Binding,
    ) -> BoxFuture<'a, Result<Option<RootedProcedure>, Exception>> {
        Box::pin(async move {
            match self {
                Self::Top(top) => top.lookup_keyword(m, binding).await,
                Self::LexicalContour(lc) => lc.lookup_keyword(m, binding).await,
            }
        })
    }

    #[cfg(not(feature = "async"))]
    pub fn lookup_var(&self, m: &mut Mutator, binding: Binding) -> Result<Option<Var>, Exception> {
        match self {
            Self::Top(top) => Ok(top.lookup_var(m, binding)?.map(Var::Global)),
            Self::LexicalContour(lc) => lc.lookup_var(m, binding),
        }
    }

    #[cfg(feature = "async")]
    pub fn lookup_var<'a>(
        &'a self,
        m: &'a mut Mutator,
        binding: Binding,
    ) -> BoxFuture<'a, Result<Option<Var>, Exception>> {
        Box::pin(async move {
            match self {
                Self::Top(top) => Ok(top.lookup_var(m, binding).await?.map(Var::Global)),
                Self::LexicalContour(lc) => lc.lookup_var(m, binding).await,
            }
        })
    }

    pub fn get_scope_set(&self) -> BTreeSet<Scope> {
        match self {
            Self::Top(top) => BTreeSet::from([top.scope()]),
            Self::LexicalContour(lc) => {
                let mut up_scopes = lc.up.get_scope_set();
                up_scopes.insert(lc.scope);
                up_scopes
            }
        }
    }

    pub fn lookup_primitive(&self, binding: Binding) -> Option<Primitive> {
        match self {
            Self::Top(top) => top.lookup_primitive(binding),
            Self::LexicalContour(lc) => lc.lookup_primitive(binding),
        }
    }

    pub fn lookup_pattern_variable(&self, binding: Binding) -> Option<(Local, usize)> {
        match self {
            Self::Top(_) => None,
            Self::LexicalContour(lc) => lc.lookup_pattern_variable(binding),
        }
    }

    #[maybe_async]
    pub fn import_set(&self, m: &mut Mutator, import_set: ImportSet) -> Result<(), Exception> {
        match self {
            Self::Top(top) => maybe_await!(top.import_set(m, import_set)),
            Self::LexicalContour(lc) => maybe_await!(lc.import_set(m, import_set)),
        }
    }

    pub fn fetch_top(&self) -> TopLevelEnvironment {
        match self {
            Self::Top(top) => top.clone(),
            Self::LexicalContour(lc) => lc.fetch_top(),
        }
    }

    pub fn parse_import_set(
        &self,
        scope: &GcScope<'_>,
        import_set: &str,
    ) -> Result<ImportSet, Exception> {
        let scopes = self.get_scope_set();
        ImportSet::from_str(scope, import_set, scopes)
    }
}

impl From<TopLevelEnvironment> for Environment {
    fn from(env: TopLevelEnvironment) -> Self {
        Self::Top(env)
    }
}

/// A local variable.
#[derive(Copy, Clone, Trace)]
pub struct Local {
    pub(crate) id: usize,
    pub(crate) name: Option<Symbol>,
}

impl Hash for Local {
    fn hash<H>(&self, state: &mut H)
    where
        H: Hasher,
    {
        self.id.hash(state);
    }
}

impl PartialEq for Local {
    fn eq(&self, rhs: &Self) -> bool {
        self.id == rhs.id
    }
}

impl Eq for Local {}

impl Local {
    /// Create a new temporary value.
    pub(crate) fn gensym() -> Self {
        static NEXT_SYM: AtomicUsize = AtomicUsize::new(0);
        Self {
            id: NEXT_SYM.fetch_add(1, Ordering::Relaxed),
            name: None,
        }
    }

    pub(crate) fn gensym_with_name(name: Symbol) -> Self {
        let mut sym = Self::gensym();
        sym.name = Some(name);
        sym
    }

    pub(crate) fn get_func_name(&self) -> String {
        if let Some(name) = self.name {
            format!("{name}")
        } else {
            format!("f{}", self.id)
        }
    }
}

impl fmt::Display for Local {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(name) = self.name {
            write!(f, "{name}")
        } else {
            write!(f, "%{}", self.id)
        }
    }
}

impl fmt::Debug for Local {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(name) = self.name {
            write!(f, "{name}")
        } else {
            write!(f, "%{}", self.id)
        }
    }
}

// TODO: Do we need to make this pointer eq?
/// A global variable, i.e. a variable that is present in a top level
/// environment.
#[derive(Clone, Trace)]
pub struct Global {
    pub(crate) name: Symbol,
    pub(crate) val: RootedCell,
    pub(crate) mutable: bool,
    /// Identifies the definition, because a cell has no identity without a scope.
    id: usize,
}

static NEXT_GLOBAL_ID: AtomicUsize = AtomicUsize::new(0);

impl Global {
    pub(crate) fn new<'gc>(
        scope: &GcScope<'gc>,
        name: Symbol,
        val: Cell<'gc>,
        mutable: bool,
    ) -> Self {
        Global {
            name,
            val: RootedCell::new(scope, val),
            mutable,
            id: NEXT_GLOBAL_ID.fetch_add(1, Ordering::Relaxed),
        }
    }

    pub fn is_mutable(&self) -> bool {
        self.mutable
    }

    pub fn read<'gc>(&self, scope: &GcScope<'gc>) -> Value<'gc> {
        self.val.read(scope).get()
    }

    pub fn set<'gc>(&self, scope: &GcScope<'gc>, new: Value<'gc>) -> Result<(), Exception> {
        if !self.mutable {
            return Err(Exception::error("cannot modify immutable variable"));
        }
        self.val.read(scope).set(scope, new);
        Ok(())
    }
}

impl fmt::Debug for Global {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "${}", self.name)
    }
}

impl PartialEq for Global {
    fn eq(&self, rhs: &Self) -> bool {
        self.id == rhs.id
    }
}

impl Eq for Global {}

impl Hash for Global {
    fn hash<H>(&self, state: &mut H)
    where
        H: Hasher,
    {
        self.id.hash(state);
    }
}

#[derive(Clone, Trace, Hash, PartialEq, Eq)]
pub(crate) enum Var {
    Global(Global),
    Local(Local),
}

impl Var {
    #[cfg(feature = "continuation-marks")]
    pub fn symbol(&self) -> Option<Symbol> {
        match self {
            Var::Global(global) => Some(global.name),
            Var::Local(local) => local.name,
        }
    }

    pub fn as_local(&self) -> Option<Local> {
        match self {
            Self::Global(_) => None,
            Self::Local(local) => Some(*local),
        }
    }

    pub fn is_global(&self) -> bool {
        matches!(self, Var::Global(_))
    }
}

impl fmt::Debug for Var {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Global(global) => global.fmt(f),
            Self::Local(local) => local.fmt(f),
        }
    }
}

/// A scope uniquely identifies a lexical contour and is used for binding
/// resolution.
#[derive(Copy, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, Trace)]
pub struct Scope(usize);

impl fmt::Debug for Scope {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "%{}", self.0)
    }
}

impl Scope {
    /// Generates a new unique scope.
    pub fn new() -> Self {
        static NEXT_SCOPE: AtomicUsize = AtomicUsize::new(0);

        Self(NEXT_SCOPE.fetch_add(1, Ordering::Relaxed))
    }
}

impl Default for Scope {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Copy, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, Trace)]
pub struct Binding(usize);

impl Binding {
    pub fn new() -> Self {
        static NEXT_LOC: AtomicUsize = AtomicUsize::new(0);

        Self(NEXT_LOC.fetch_add(1, Ordering::Relaxed))
    }
}

impl Default for Binding {
    fn default() -> Self {
        Self::new()
    }
}

impl fmt::Debug for Binding {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "!{}", self.0)
    }
}

type Bindings = Vec<(BTreeSet<Scope>, Binding)>;

// We can probably design this much more intelligently
pub(crate) static GLOBAL_BINDING_TABLE: LazyLock<Mutex<HashMap<Symbol, Bindings>>> =
    LazyLock::new(|| Mutex::new(HashMap::default()));

pub(crate) fn add_binding(id: Identifier, binding: Binding) {
    GLOBAL_BINDING_TABLE
        .lock()
        .entry(id.sym)
        .or_default()
        .push((id.scopes, binding));
}

pub(crate) fn resolve(id: &Identifier) -> Option<Binding> {
    let candidate_ids = find_all_matching_bindings(id);
    let max_id = candidate_ids
        .iter()
        .max_by(|a, b| a.0.len().cmp(&b.0.len()))?;
    if is_ambiguous(&max_id.0, &candidate_ids) {
        return None;
    }
    Some(max_id.1)
}

fn is_ambiguous(max_id: &BTreeSet<Scope>, candidates: &[(BTreeSet<Scope>, Binding)]) -> bool {
    for candidate in candidates {
        if !candidate.0.is_subset(max_id) {
            return true;
        }
    }
    false
}

fn find_all_matching_bindings(id: &Identifier) -> Vec<(BTreeSet<Scope>, Binding)> {
    GLOBAL_BINDING_TABLE
        .lock()
        .get(&id.sym)
        .map_or_else(Vec::new, |vec| {
            vec.iter()
                .filter(|(scopes, _)| scopes.is_subset(&id.scopes))
                .cloned()
                .collect()
        })
}

#[cfg(all(test, not(feature = "async")))]
mod tests {
    use super::*;
    use crate::{
        ast::ImportSet,
        cps::Value as CpsValue,
        gc::{assert_rooted, collect_garbage, collect_garbage_outside},
        proc::BridgePtr,
        registry::define,
        value::null_pred,
    };

    #[derive(Trace, Embeddable)]
    #[scheme(name = "env-canary", sealed = true, opaque = true)]
    struct Canary(#[trace(skip)] Arc<()>);

    fn assert_freed(scope: &GcScope<'_>, name: &str, canary: &Arc<()>) {
        for _ in 0..10 {
            collect_garbage_outside(scope, &());
        }
        assert_eq!(Arc::strong_count(canary), 1, "{name} is not freed");
    }

    #[test]
    fn import_policy_allow() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        // ImportPolicy::Allow should permit imports
        let result = env.eval(m, ImportPolicy::Allow, "(import (rnrs)) (abs -5)");
        assert!(
            result.is_ok(),
            "ImportPolicy::Allow should permit imports: {result:?}"
        );
    }

    #[test]
    fn import_policy_deny_all() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        // deny_all should deny all imports
        let result = env.eval(m, ImportPolicy::deny_all(), "(import (rnrs))");
        assert!(result.is_err(), "deny_all should deny all imports");
    }

    #[test]
    fn import_policy_allowlist_permits_listed() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        // Allow only (rnrs base) via s-expression parsing
        let allow_list = m
            .enter(|scope| AllowList::from_str(scope, "((rnrs base))"))
            .unwrap();
        let policy = ImportPolicy::allow_only(allow_list);
        let result = env.eval(m, policy, "(import (rnrs base)) (abs -5)");
        assert!(
            result.is_ok(),
            "AllowList should permit listed library: {result:?}"
        );
    }

    #[test]
    fn import_policy_allowlist_denies_unlisted() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        // Allow only (rnrs base), but try to import (rnrs io simple)
        let allow_list = m
            .enter(|scope| AllowList::from_str(scope, "((rnrs base))"))
            .unwrap();
        let policy = ImportPolicy::allow_only(allow_list);
        let result = env.eval(m, policy, "(import (rnrs io simple))");
        assert!(result.is_err(), "AllowList should deny unlisted library");
    }

    #[test]
    fn allowlist_from_str_multiple_libs() {
        let m = &mut Runtime::handle().mutator();
        let allow_list = m
            .enter(|scope| AllowList::from_str(scope, "((rnrs base) (rnrs io simple))"))
            .unwrap();
        let env = TopLevelEnvironment::new_repl();
        let policy = ImportPolicy::allow_only(allow_list);
        // Both libraries should be permitted
        let result = env.eval(m, policy, "(import (rnrs base) (rnrs io simple)) (abs -5)");
        assert!(
            result.is_ok(),
            "AllowList should permit all listed libraries: {result:?}"
        );
    }

    #[test]
    fn allowlist_from_slice() {
        let m = &mut Runtime::handle().mutator();
        let allow_list = AllowList::from_slice(&[&["rnrs", "base"]]);
        let env = TopLevelEnvironment::new_repl();
        let policy = ImportPolicy::allow_only(allow_list);
        let result = env.eval(m, policy, "(import (rnrs base)) (abs -5)");
        assert!(
            result.is_ok(),
            "AllowList::from_slice should work: {result:?}"
        );
    }

    #[test]
    fn allowlist_add_lib() {
        let m = &mut Runtime::handle().mutator();
        use crate::symbols::Symbol;

        let mut allow_list = AllowList::default();
        allow_list.add_lib(vec![Symbol::intern("rnrs"), Symbol::intern("base")]);
        let env = TopLevelEnvironment::new_repl();
        let policy = ImportPolicy::allow_only(allow_list);
        let result = env.eval(m, policy, "(import (rnrs base)) (abs -5)");
        assert!(result.is_ok(), "AllowList::add_lib should work: {result:?}");
    }

    #[test]
    fn import_policy_from_bool() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();

        // true should permit imports (backward compat)
        let result = env.eval(m, true, "(import (rnrs)) (abs -5)");
        assert!(result.is_ok(), "true should permit imports: {result:?}");

        // false should deny imports (backward compat)
        let env2 = TopLevelEnvironment::new_repl();
        let result = env2.eval(m, false, "(import (rnrs))");
        assert!(result.is_err(), "false should deny imports");
    }

    #[test]
    fn import_set_library_name() {
        Runtime::handle().mutator().enter(|scope| {
            let env = TopLevelEnvironment::new_repl();

            // Plain library reference
            let import_set: ImportSet = env.parse_import_set(scope, "(scheme write)").unwrap();
            let name: Vec<String> = import_set
                .library_name()
                .iter()
                .map(|s| s.to_str().to_string())
                .collect();
            assert_eq!(name, vec!["scheme", "write"]);

            // Wrapped in (only ...)
            let import_set: ImportSet = env
                .parse_import_set(scope, "(only (scheme base) define)")
                .unwrap();
            let name: Vec<String> = import_set
                .library_name()
                .iter()
                .map(|s| s.to_str().to_string())
                .collect();
            assert_eq!(name, vec!["scheme", "base"]);

            // Wrapped in (except ...)
            let import_set: ImportSet = env
                .parse_import_set(scope, "(except (scheme write) display)")
                .unwrap();
            let name: Vec<String> = import_set
                .library_name()
                .iter()
                .map(|s| s.to_str().to_string())
                .collect();
            assert_eq!(name, vec!["scheme", "write"]);

            // Wrapped in (prefix ...)
            let import_set: ImportSet = env
                .parse_import_set(scope, "(prefix (scheme base) s:)")
                .unwrap();
            let name: Vec<String> = import_set
                .library_name()
                .iter()
                .map(|s| s.to_str().to_string())
                .collect();
            assert_eq!(name, vec!["scheme", "base"]);

            // Wrapped in (rename ...)
            let import_set: ImportSet = env
                .parse_import_set(scope, "(rename (scheme write) (display show))")
                .unwrap();
            let name: Vec<String> = import_set
                .library_name()
                .iter()
                .map(|s| s.to_str().to_string())
                .collect();
            assert_eq!(name, vec!["scheme", "write"]);
        })
    }

    /// The result of `code` is alive after its handle is gone.
    fn assert_result_rooted(m: &mut Mutator, env: &TopLevelEnvironment, name: &str, code: &str) {
        let result = env.eval(m, ImportPolicy::Allow, code).unwrap().remove(0);
        m.enter(|scope| {
            let value = result.read(scope);
            drop(result);
            assert_rooted(scope, name, value);
        })
    }

    #[test]
    fn environment_and_runtime_values_are_roots() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();

        m.enter(|scope| {
            let name = Symbol::intern("rooted");
            let cell = env
                .def_var(scope, Binding::new(), name, Value::new(scope, 1))
                .val
                .read(scope);
            assert_rooted(scope, "the cell of a global", cell.into_value());
        });

        let keyword = Binding::new();
        m.enter(|scope| {
            let transformer = Procedure::new(scope, [], null_pred as BridgePtr);
            env.def_keyword(scope, keyword, transformer);
        });
        let handle = env.lookup_keyword(m, keyword).unwrap().unwrap();
        m.enter(|scope| {
            let transformer = handle.read(scope);
            drop(handle);
            assert_rooted(scope, "a macro transformer", transformer);
        });

        env.import(m, "(rnrs)").unwrap();
        env.import(m, "(srfi :88)").unwrap();
        assert_result_rooted(m, &env, "a constant", "'(1 2 3)");
        assert_result_rooted(m, &env, "a keyword", "(string->keyword \"rooted\")");
        let rtd = "(make-record-type-descriptor 'point #f 'point-uid #f #f '#())";
        assert_result_rooted(m, &env, "a nongenerative rtd", rtd);
        let car = Identifier::from_symbol(Symbol::intern("car"), env.scope());
        let car = env.lookup_var(m, car.resolve().unwrap()).unwrap().unwrap();
        m.enter(|scope| {
            let cell = car.val.read(scope);
            drop(car);
            assert_rooted(scope, "the cell of a Rust procedure", cell.into_value());

            let global = Global::new(
                scope,
                Symbol::intern("pooled"),
                Cell::new(scope, Value::new(scope, 1)),
                true,
            );
            Runtime::handle().0.pool_global(scope, &global);
            let cell = global.val.read(scope);
            drop(global);
            assert_rooted(scope, "the cell of a pooled global", cell.into_value());
        });

        let code = "(library (tests body-root) (export s) (import (rnrs))
                      (define s \"in a library\"))";
        Runtime::handle().def_lib(m, code).unwrap();
        env.import(m, "(tests body-root)").unwrap();

        let name = ["tests", "body-root"].map(Symbol::intern);
        let lib = Runtime::handle().0.registry.0.read().libs[&name[..]].clone();
        let LibraryState::Unexpanded(body) = &*lib.0.state.lock() else {
            panic!("the library is expanded");
        };
        m.enter(|scope| assert_rooted(scope, "the body of a library", body.read(scope)));

        m.enter(|scope| {
            let quoted = Value::new(scope, vec![Value::new(scope, 1)]);
            let _constant = CpsValue::constant(scope, quoted);
            assert_rooted(scope, "a constant of the compiler", quoted);

            let cell = Cell::new(scope, Value::new(scope, 1));
            let _global = Global::new(scope, Symbol::intern("compiled"), cell.clone(), true);
            assert_rooted(scope, "the cell of a global", cell.into_value());

            let contour =
                Environment::Top(TopLevelEnvironment::new_repl()).new_lexical_contour(Scope::new());
            let transformer = Procedure::new(scope, [], null_pred as BridgePtr);
            contour.def_keyword(scope, Binding::new(), transformer.clone());
            assert_rooted(scope, "a local macro", transformer);
        });
    }

    #[test]
    fn values_in_a_library_survive_a_collection() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(library (tests survives) (export s m) (import (rnrs))
                      (define s (string-append \"a \" \"global\"))
                      (define-syntax m (lambda (x) \"a macro\")))";
        Runtime::handle().def_lib(m, code).unwrap();
        let mut eval = |code| {
            for _ in 0..3 {
                collect_garbage();
            }
            let result = env.eval(m, ImportPolicy::Allow, code).unwrap().remove(0);
            m.enter(|scope| result.read(scope).to_string())
        };
        eval("(import (rnrs) (tests survives)) 0");
        for _ in 0..2 {
            assert_eq!(eval("(list s (m))"), "(a global a macro)");
        }
    }

    static LOCAL_MACRO: LazyLock<Arc<()>> = LazyLock::new(Arc::default);

    #[define(name = "make-canary", lib = "(tests env)")]
    fn make_canary() -> Canary {
        Canary(LOCAL_MACRO.clone())
    }

    #[test]
    fn a_local_macro_and_its_environment_are_freed_after_use() {
        let m = &mut Runtime::handle().mutator();
        let env = TopLevelEnvironment::new_repl();
        let code = "(import (rnrs) (tests env))
                    (let-syntax ((m (let ((canary (make-canary)))
                                      (lambda (x) (if canary #'1 #'2)))))
                      (let-syntax ((n (lambda (x) #'(m))))
                        (n)))";
        let result = env.eval(m, ImportPolicy::Allow, code).unwrap();
        m.enter(|scope| {
            assert_eq!(i64::try_from(result[0].read(scope)).unwrap(), 1);
            assert_freed(scope, "a local macro", &LOCAL_MACRO);
        })
    }
}
