//! Global collection of libraries associated with a [`Runtime`]

use crate::{
    ast::{ImportSet, LibraryName, LibrarySpec, Primitive, Version},
    env::{
        Binding, Export, Global, Import, LibraryState, Scope, TopLevelBinding, TopLevelEnvironment,
        TopLevelEnvironmentInner, TopLevelKind, add_binding,
    },
    exceptions::{Exception, ImportError},
    gc::{GcScope, Mutator},
    proc::{BridgePtr, FuncPtr, KnownFunc, ProcDebugInfo, Procedure, RootedProcedure},
    symbols::Symbol,
    syntax::Identifier,
    value::{Cell, Value},
};

#[cfg(not(feature = "async"))]
use std::fs;
use std::{
    io,
    path::{Path, PathBuf},
    sync::{Arc, LazyLock, OnceLock},
};

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

/// Re-export of the inventory crate for use with proc macros
pub use inventory;

#[cfg(feature = "async")]
use async_lock::{RwLock, RwLockWriteGuard};

#[cfg(feature = "async")]
use futures::future::BoxFuture;

use parking_lot::Mutex;
#[cfg(not(feature = "async"))]
use parking_lot::{RwLock, RwLockWriteGuard};

/// Define and register a Scheme procedure in Rust.
pub use scheme_rs_macros::define;

pub use scheme_rs_macros::bridge;

/// Define and register a Scheme syntax transformer in Rust.
pub use scheme_rs_macros::define_syntax;

use scheme_rs_macros::{maybe_async, maybe_await};

pub(crate) mod error {
    use crate::{ast::VersionReference, exceptions::Message, ports::IoError};

    use super::*;

    pub(super) fn version_mismatch(requirement: &VersionReference, lib: &LibraryName) -> Exception {
        Exception::from((
            Message::new(format!(
                "version requirement `{requirement}` does not match library version `{}`",
                lib.version
            )),
            ImportError::new(lib.name()),
        ))
    }

    pub(super) fn library_not_found() -> Exception {
        Exception::from((IoError::new(), Message::new("library not found")))
    }

    // TODO: Include dependency chain that lead to this error
    pub(super) fn circular_dependency() -> Exception {
        Exception::from(Message::new("circular dependency"))
    }
}

#[doc(hidden)]
pub enum Bridge {
    Known(KnownFunc),
    Sync(BridgePtr),
    #[cfg(feature = "async")]
    Async(crate::proc::AsyncBridgePtr),
}

#[doc(hidden)]
pub struct BridgeFn {
    name: &'static str,
    lib_name: &'static str,
    wrapper: Bridge,
    is_keyword: bool,
    debug_info: BridgeFnDebugInfo,
}

impl BridgeFn {
    pub const fn new(
        name: &'static str,
        lib_name: &'static str,
        wrapper: Bridge,
        is_keyword: bool,
        debug_info: BridgeFnDebugInfo,
    ) -> Self {
        Self {
            name,
            lib_name,
            wrapper,
            is_keyword,
            debug_info,
        }
    }
}

#[doc(hidden)]
#[derive(Copy, Clone)]
pub struct BridgeFnDebugInfo {
    pub(crate) file: &'static str,
    pub(crate) line: u32,
    pub(crate) column: u32,
    pub(crate) offset: usize,
    pub(crate) args: &'static [&'static str],
    pub(crate) is_variadic: bool,
    pub(crate) docs: &'static str,
}

impl BridgeFnDebugInfo {
    pub const fn new(
        file: &'static str,
        line: u32,
        column: u32,
        offset: usize,
        args: &'static [&'static str],
        is_variadic: bool,
        docs: &'static str,
    ) -> Self {
        Self {
            file,
            line,
            column,
            offset,
            args,
            is_variadic,
            docs,
        }
    }
}

inventory::collect!(BridgeFn);

#[derive(rust_embed::Embed)]
#[folder = "scheme"]
struct Stdlib;

#[derive(Default)]
pub(crate) struct RegistryInner {
    pub(crate) libs: HashMap<Vec<Symbol>, TopLevelEnvironment>,
    dep_graph: HashMap<Vec<Symbol>, HashSet<Vec<Symbol>>>,
}

static PRIMITIVES_SCOPE: LazyLock<Scope> = LazyLock::new(Scope::new);
static PRIMITIVES_LIB: OnceLock<TopLevelEnvironment> = OnceLock::new();

pub(crate) fn primitives_lib() -> TopLevelEnvironment {
    PRIMITIVES_LIB.get().unwrap().clone()
}

pub(crate) fn primitive(name: Symbol) -> Binding {
    crate::env::resolve(&Identifier::from_symbol(name, *PRIMITIVES_SCOPE)).unwrap()
}

impl RegistryInner {
    pub(crate) fn check_for_circular_dependencies(
        &mut self,
        from: &[Symbol],
        to: &[Symbol],
    ) -> Result<(), Exception> {
        if self.reaches(to, from) {
            return Err(error::circular_dependency());
        }
        self.dep_graph
            .entry(from.to_vec())
            .or_default()
            .insert(to.to_vec());
        Ok(())
    }

    fn register_bridges<'a>(
        &mut self,
        scope: &GcScope<'_>,
        bridges: impl Iterator<Item = &'a BridgeFn>,
    ) -> Result<(), Exception> {
        struct Lib<'gc> {
            version: Version,
            syms: HashMap<Symbol, (Procedure<'gc>, bool)>,
        }

        let mut new_libs = HashMap::<Vec<Symbol>, Lib>::default();

        for bridge_fn in bridges {
            let debug_info = ProcDebugInfo::from_bridge_fn(bridge_fn.name, bridge_fn.debug_info);
            let lib_name = LibraryName::from_str(scope, bridge_fn.lib_name, None)?;
            let lib = new_libs.entry(lib_name.name).or_insert_with(|| Lib {
                version: lib_name.version,
                syms: HashMap::default(),
            });

            lib.syms.insert(
                Symbol::intern(bridge_fn.name),
                (
                    Procedure::with_debug_info(
                        scope,
                        [],
                        match bridge_fn.wrapper {
                            Bridge::Sync(func) => FuncPtr::Bridge(func),
                            Bridge::Known(known) => FuncPtr::Known(known),
                            #[cfg(feature = "async")]
                            Bridge::Async(func) => FuncPtr::AsyncBridge(func),
                        },
                        Some(debug_info),
                    ),
                    bridge_fn.is_keyword,
                ),
            );
        }

        for (name, lib) in new_libs {
            let lib_scope = Scope::new();

            let exports = lib
                .syms
                .into_iter()
                .map(|(name, (proc, is_keyword))| {
                    let binding = Binding::new();
                    add_binding(Identifier::from_symbol(name, lib_scope), binding);
                    (
                        name,
                        proc,
                        is_keyword,
                        Export {
                            binding,
                            origin: None,
                        },
                    )
                })
                .collect::<Vec<_>>();

            let tle = TopLevelEnvironment(Arc::new(TopLevelEnvironmentInner {
                kind: TopLevelKind::Libary {
                    name: LibraryName {
                        version: lib.version,
                        name: name.clone(),
                    },
                    path: None,
                },
                imports: RwLock::new(HashMap::default()),
                exports: exports
                    .iter()
                    .map(|(name, _, _, export)| (*name, export.clone()))
                    .collect(),
                progress: Default::default(),
                state: Mutex::new(LibraryState::BridgesDefined),
                scope: lib_scope,
            }));

            for (name, proc, is_keyword, export) in exports {
                let binding = if is_keyword {
                    TopLevelBinding::Keyword(RootedProcedure::new(scope, proc))
                } else {
                    TopLevelBinding::Global(
                        Global::new(scope, name, Cell::new(scope, Value::from(proc)), false),
                        tle.clone(),
                    )
                };

                binding.define(export.binding);
            }

            self.libs.insert(name, tle);
        }
        Ok(())
    }

    /// Construct a Registry with all of the available bridge functions and special keywords.
    pub(crate) fn new(scope: &GcScope<'_>) -> Self {
        let mut this = Self::default();

        this.register_bridges(scope, inventory::iter::<BridgeFn>())
            .expect("statically-linked bridge has invalid lib_name");

        // Define the special keyword libraries:
        let exports = [
            ("begin", Primitive::Begin),
            ("lambda", Primitive::Lambda),
            ("let", Primitive::Let),
            ("letrec", Primitive::LetRec),
            ("let-syntax", Primitive::LetSyntax),
            ("letrec-syntax", Primitive::LetRecSyntax),
            ("if", Primitive::If),
            ("and", Primitive::And),
            ("or", Primitive::Or),
            ("quote", Primitive::Quote),
            ("syntax", Primitive::Syntax),
            ("set!", Primitive::Set),
            ("define", Primitive::Define),
            ("define-syntax", Primitive::DefineSyntax),
            ("import", Primitive::Import),
            ("%undefined", Primitive::Undefined),
            ("syntax-case", Primitive::SyntaxCase),
        ]
        .into_iter()
        .map(|(name, primitive)| {
            let name = Symbol::intern(name);
            let binding = Binding::new();
            add_binding(Identifier::from_symbol(name, *PRIMITIVES_SCOPE), binding);
            TopLevelBinding::Primitive(primitive).define(binding);
            (
                name,
                Export {
                    binding,
                    origin: None,
                },
            )
        })
        .collect();
        let name = vec![Symbol::intern("scheme-rs"), Symbol::intern("primitives")];
        let primitives_lib = TopLevelEnvironment(Arc::new(TopLevelEnvironmentInner {
            kind: TopLevelKind::Libary {
                name: LibraryName {
                    version: Version::from([6]),
                    name: name.clone(),
                },
                path: None,
            },
            imports: RwLock::new(HashMap::default()),
            exports,
            progress: Default::default(),
            state: Mutex::new(LibraryState::BridgesDefined),
            scope: *PRIMITIVES_SCOPE,
        }));

        PRIMITIVES_LIB.set(primitives_lib.clone()).unwrap();

        this.libs.insert(name, primitives_lib);

        this
    }

    /// Determines whether or not start reaches target in the dependency graph
    fn reaches(&self, start: &[Symbol], target: &[Symbol]) -> bool {
        let mut stack = vec![start.to_vec()];
        let mut visited = HashSet::default();
        while let Some(node) = stack.pop() {
            if node == target {
                return true;
            }
            if !visited.insert(node.clone()) {
                continue;
            }
            if let Some(deps) = self.dep_graph.get(&node) {
                stack.extend(deps.iter().cloned());
            }
        }
        false
    }

    /// Attempt to load a library from the directory, returning None if no such file exists.
    #[maybe_async]
    fn load_lib_from_dir(
        &mut self,
        m: &mut Mutator,
        path: &Path,
        path_suffix: &str,
        lib_scope: Scope,
    ) -> Result<Option<TopLevelEnvironment>, Exception> {
        for ext in ["sls", "ss", "scm"] {
            let path = path.join(format!("{path_suffix}.{ext}"));
            if let Ok(false) = maybe_await!(try_exists(&path)) {
                continue;
            }
            let contents = maybe_await!(read_to_string(&path))?;

            let file_name = path.file_name().unwrap().to_string_lossy();
            let spec = LibrarySpec::from_str(m, &contents, &file_name)?;
            return Ok(Some(maybe_await!(
                TopLevelEnvironment::from_spec_with_scope(m, spec, path, lib_scope, self)
            )?));
        }

        Ok(None)
    }

    // TODO: This function is quite messy, so it would be nice to do a little
    // clean up on it.
    #[maybe_async]
    fn load_lib(
        &mut self,
        m: &mut Mutator,
        name: &[Symbol],
    ) -> Result<TopLevelEnvironment, Exception> {
        let lib_scope = if let Some(lib) = self.libs.get(name) {
            if !matches!(*lib.0.state.lock(), LibraryState::BridgesDefined) {
                return Ok(lib.clone());
            }
            lib.0.scope
        } else {
            Scope::new()
        };

        // Load the library and insert it into the registry.
        const DEFAULT_LOAD_PATH: &str = "~/.scheme-rs";

        // Get the suffix:
        let path_suffix = name.iter().copied().map(Symbol::to_str).collect::<Vec<_>>();
        let path_suffix = path_suffix.join("/");

        // Check the current path first:
        let curr_path = std::env::current_dir()
            .expect("If we can't get the current working directory, we can't really do much");
        let lib = if cfg!(feature = "load-libraries-from-fs")
            && let Some(lib) =
                maybe_await!(self.load_lib_from_dir(m, &curr_path, &path_suffix, lib_scope))?
        {
            lib
        } else {
            // Try from the load path
            let path = PathBuf::from(
                std::env::var("SCHEME_RS_LOAD_PATH")
                    .unwrap_or_else(|_| DEFAULT_LOAD_PATH.to_string()),
            );

            if cfg!(feature = "load-libraries-from-fs")
                && let Some(lib) =
                    maybe_await!(self.load_lib_from_dir(m, &path, &path_suffix, lib_scope))?
            {
                lib
            } else {
                // Finally, try the embedded Stdlib
                let file_name = format!("{path_suffix}.sls");
                if let Some(lib) = Stdlib::get(&file_name) {
                    let contents = std::str::from_utf8(&lib.data).unwrap();
                    let spec = LibrarySpec::from_str(m, contents, &file_name)?;
                    maybe_await!(TopLevelEnvironment::from_spec_with_scope(
                        m,
                        spec,
                        PathBuf::from(file_name),
                        lib_scope,
                        self,
                    ))?
                } else if let Some(lib) = self.libs.get(name) {
                    *lib.0.state.lock() = LibraryState::Invoked;
                    lib.clone()
                } else {
                    return Err(error::library_not_found());
                }
            }
        };
        self.libs.insert(name.to_vec(), lib.clone());
        Ok(lib)
    }

    /// Load a set of symbols from a library with the given import set.
    #[cfg(not(feature = "async"))]
    pub(crate) fn import<'a>(
        &'a mut self,
        m: &'a mut Mutator,
        import_set: ImportSet,
    ) -> ImportIter<'a> {
        self.import_inner(m, import_set)
    }

    /// Load a set of symbols from a library with the given import set.
    #[cfg(feature = "async")]
    pub(crate) fn import<'a>(
        &'a mut self,
        m: &'a mut Mutator,
        import_set: ImportSet,
    ) -> ImportIterFuture<'a> {
        Box::pin(self.import_inner(m, import_set))
    }

    #[maybe_async]
    pub(crate) fn import_inner<'a>(
        &'a mut self,
        m: &'a mut Mutator,
        import_set: ImportSet,
    ) -> ImportIter<'a> {
        match import_set {
            ImportSet::Library(lib_import) => {
                let lib = maybe_await!(self.load_lib(m, &lib_import.name)).map_err(|err| {
                    let lib_name = lib_import
                        .name
                        .iter()
                        .map(|x| x.to_string())
                        .collect::<Vec<String>>();
                    let lib_name = format!("({})", lib_name.join(" "));
                    err.add_condition(ImportError::new(lib_name))
                })?;

                let exports = {
                    if let TopLevelKind::Libary { name, .. } = &lib.0.kind
                        && !lib_import.version_ref.matches(&name.version)
                    {
                        return Err(error::version_mismatch(&lib_import.version_ref, name));
                    }

                    lib.0
                        .exports
                        .iter()
                        .map(|(origin, exp)| (*origin, exp.clone()))
                        .collect::<Vec<_>>()
                };
                Ok(Box::new(exports.into_iter().map(move |(name, exp)| {
                    (
                        name,
                        Import {
                            binding: exp.binding,
                            origin: if let Some(redirect) = exp.origin {
                                redirect.clone()
                            } else {
                                lib.clone()
                            },
                        },
                    )
                })) as DynIter<'_>)
            }
            ImportSet::Only { set, allowed } => Ok(Box::new(
                maybe_await!(self.import(m, *set))?
                    .filter(move |(import, _)| allowed.contains(import)),
            ) as DynIter<'_>),
            ImportSet::Except { set, disallowed } => Ok(Box::new(
                maybe_await!(self.import(m, *set))?
                    .filter(move |(import, _)| !disallowed.contains(import)),
            ) as DynIter<'_>),
            ImportSet::Prefix { set, prefix } => {
                let prefix = prefix.to_str();
                Ok(Box::new(
                    maybe_await!(self.import(m, *set))?.map(move |(name, import)| {
                        (
                            Symbol::intern(&format!("{prefix}{}", name.to_str())),
                            import,
                        )
                    }),
                ) as DynIter<'_>)
            }
            ImportSet::Rename { set, mut renames } => Ok(Box::new(
                maybe_await!(self.import(m, *set))?
                    .map(move |(name, import)| (renames.remove(&name).unwrap_or(name), import)),
            ) as DynIter<'_>),
        }
    }
}

#[derive(Clone)]
pub(crate) struct Registry(pub(crate) Arc<RwLock<RegistryInner>>);

impl Registry {
    pub(crate) fn new(scope: &GcScope<'_>) -> Self {
        Self(Arc::new(RwLock::new(RegistryInner::new(scope))))
    }

    /// The lock is held while a library is loaded, which can pause, so the caller
    /// must be outside of a scope.
    #[cfg(not(feature = "async"))]
    pub(crate) fn write(&self, _: &Mutator) -> RwLockWriteGuard<'_, RegistryInner> {
        self.0.write()
    }

    #[cfg(feature = "async")]
    pub(crate) async fn write(&self, _: &mut Mutator) -> RwLockWriteGuard<'_, RegistryInner> {
        self.0.write().await
    }

    #[maybe_async]
    pub(crate) fn def_lib(&self, m: &mut Mutator, lib: &str, path: &str) -> Result<(), Exception> {
        let spec = LibrarySpec::from_str(m, lib, path)?;
        let name = spec.name.name.clone();
        let lib = maybe_await!(TopLevelEnvironment::from_spec(m, spec, PathBuf::from(path)))?;
        let mut this_mut = maybe_await!(self.write(m));
        this_mut.libs.insert(name, lib);
        Ok(())
    }
}

type DynIter<'a> = Box<dyn Iterator<Item = (Symbol, Import)> + Send + 'a>;
type ImportIter<'b> = Result<DynIter<'b>, Exception>;
#[cfg(feature = "async")]
type ImportIterFuture<'a> = BoxFuture<'a, ImportIter<'a>>;

#[cfg(not(feature = "async"))]
fn try_exists(path: &Path) -> std::io::Result<bool> {
    path.try_exists()
}

#[cfg(feature = "tokio")]
async fn try_exists(path: &Path) -> std::io::Result<bool> {
    tokio::fs::try_exists(path).await
}

#[cfg(not(feature = "async"))]
fn read_to_string(path: &Path) -> io::Result<String> {
    fs::read_to_string(path)
}

#[cfg(feature = "tokio")]
async fn read_to_string(path: &Path) -> io::Result<String> {
    tokio::fs::read_to_string(path).await
}
