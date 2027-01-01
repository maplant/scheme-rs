//! Data structures for expanding and representing Scheme code.

// TODO: All of these functions need to be improved to reduce the amount of
// cloning that occurs. I was going to add that as part of the set-of-scopes
// change, but it proved too unwieldy

use crate::{
    Either,
    cps::compile::evaluate,
    env::{Binding, Environment, Local, Scope, Var},
    exceptions::Exception,
    expand::{SyntaxRule, Template},
    gc::{GcScope, Mutator, RootedValue, Trace},
    proc::Procedure,
    symbols::Symbol,
    syntax::{Identifier, RootedSyntax, RootedSyntaxKind, Span, Syntax, SyntaxKind},
    value::{Expect1, Value},
};

use scheme_rs_macros::{maybe_async, maybe_await};
use std::{collections::BTreeSet, fmt, sync::Arc};

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

#[cfg(feature = "async")]
use futures::future::BoxFuture;

/// Collection of errors that can occur while parsing, grouped in functions to
/// ensure consistency in their error messages.
mod error {
    use crate::exceptions::{Message, SyntaxViolation};

    use super::*;

    pub(super) fn syntax_error(
        form: &RootedSyntax,
        subform: Option<&RootedSyntax>,
        error: impl fmt::Display,
    ) -> Exception {
        Exception::from((
            SyntaxViolation::new(form.clone(), subform.cloned()),
            Message::new(error),
        ))
    }

    pub(super) fn bad_form(form: &RootedSyntax, subform: Option<&RootedSyntax>) -> Exception {
        syntax_error(form, subform, format!("bad form: {}", form.short_display()))
    }

    pub(super) fn undefined_variable(
        form: &RootedSyntax,
        subform: Option<&RootedSyntax>,
    ) -> Exception {
        let detail = subform.unwrap_or(form);
        syntax_error(
            form,
            subform,
            format!("undefined variable: {}", detail.short_display()),
        )
    }

    pub(super) fn immutable_variable(form: &RootedSyntax, subform: &RootedSyntax) -> Exception {
        syntax_error(form, Some(subform), "cannot set immutable variable")
    }

    pub(super) fn name_previously_bound(form: &RootedSyntax, subform: &RootedSyntax) -> Exception {
        syntax_error(form, Some(subform), "name previously bound")
    }

    pub(super) fn expected_list(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "expected list")
    }

    pub(super) fn expected_more_arguments(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "expected more arguments")
    }

    pub(super) fn expected_identifier(
        form: &RootedSyntax,
        subform: Option<&RootedSyntax>,
    ) -> Exception {
        syntax_error(form, subform, "expected identifier")
    }

    pub(super) fn expected_body(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "expected body")
    }

    pub(super) fn expected_import_spec(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "expected import spec")
    }

    pub(super) fn expected_export_spec(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "expected export spec")
    }

    pub(super) fn expected_number(form: &RootedSyntax, subform: &RootedSyntax) -> Exception {
        syntax_error(form, Some(subform), "expected number")
    }

    pub(super) fn expected_keyword(
        form: &RootedSyntax,
        subform: &RootedSyntax,
        keyword: &str,
    ) -> Exception {
        syntax_error(form, Some(subform), format!("expected `{keyword}` keyword"))
    }

    pub(super) fn unexpected_argument(form: &RootedSyntax, subform: &RootedSyntax) -> Exception {
        syntax_error(form, Some(subform), "unexpected argument")
    }

    pub(super) fn unexpected_define(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "unexpected define")
    }

    pub(super) fn unexpected_define_syntax(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "unexpected define-syntax")
    }

    pub(super) fn unexpected_import(form: &RootedSyntax) -> Exception {
        syntax_error(form, None, "illegal import")
    }

    pub(super) fn import_not_permitted(form: &RootedSyntax, lib_name: &[Symbol]) -> Exception {
        let lib_name = lib_name
            .iter()
            .map(|s| s.to_str().to_string())
            .collect::<Vec<_>>()
            .join(" ");
        syntax_error(
            form,
            None,
            format!("import of ({lib_name}) is not permitted"),
        )
    }

    pub(super) fn unexpected_empty_list(
        form: &RootedSyntax,
        subform: Option<&RootedSyntax>,
    ) -> Exception {
        syntax_error(form, subform, "unexpected empty list")
    }
}

/// Primitives that the compiler needs to be aware of in order to create a
/// proper AST as specified by R6RS base.
#[derive(Copy, Clone, Trace, Debug, PartialEq, Eq)]
pub enum Primitive {
    Undefined,
    Begin,
    Lambda,
    Let,
    LetRec,
    LetSyntax,
    LetRecSyntax,
    If,
    And,
    Or,
    Quote,
    Syntax,
    SyntaxCase,
    Set,
    Define,
    DefineSyntax,
    Import,
}

#[derive(Debug)]
pub struct LibrarySpec {
    pub(crate) name: LibraryName,
    pub(crate) exports: ExportSpec,
    pub(crate) imports: ImportSpec,
    pub(crate) body: RootedSyntax,
}

impl LibrarySpec {
    pub(crate) fn from_str(m: &mut Mutator, lib: &str, file_name: &str) -> Result<Self, Exception> {
        let form = Syntax::from_text(m, lib, Some(file_name))?;
        m.enter(|scope| {
            let form = form.read(scope);
            match form.as_list() {
                Some([form, end]) if end.is_null() => Self::parse(scope, form),
                _ => Err(Exception::error("library is malformed")),
            }
        })
    }

    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([library_keyword, library_name, body @ .., end])
                if end.is_null() && library_keyword.is_identifier() =>
            {
                let library_decl = library_keyword.as_ident().unwrap();
                if library_decl != "library" {
                    return Err(error::expected_keyword(
                        &form.root(scope),
                        &library_keyword.root(scope),
                        "library",
                    ));
                }
                let mut exports = ExportSpec::default();
                let mut imports = ImportSpec::default();
                let mut body = body;
                while let Some(spec) = body.first() {
                    if spec.has_car("export") {
                        exports.join(ExportSpec::parse(scope, spec)?);
                    } else if spec.has_car("import") {
                        imports.join(ImportSpec::parse(scope, spec)?);
                    } else {
                        break;
                    }
                    body = &body[1..];
                }
                let body = if body.is_empty() {
                    end.clone()
                } else {
                    let span = body[0].span().clone();
                    let mut list = body.to_vec();
                    list.push(end.clone());
                    Syntax::new_list(scope, list, span)
                };

                Ok(Self {
                    name: LibraryName::parse(scope, library_name)?,
                    exports,
                    imports,
                    body: body.root(scope),
                })
            }
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }
}

#[derive(Clone, Default, PartialEq, Eq, Hash, Trace, Debug)]
pub struct LibraryName {
    pub name: Vec<Symbol>,
    pub version: Version,
}

impl LibraryName {
    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([name @ .., version_syn, end])
                if end.is_null()
                    && let Some(version) = version_syn.as_list() =>
            {
                Ok(Self {
                    name: list_to_name(scope, name, form)?,
                    version: Version::parse(scope, version, form)?,
                })
            }
            Some([name @ .., end]) if end.is_null() => Ok(Self {
                name: list_to_name(scope, name, form)?,
                version: Version::default(),
            }),
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }

    pub fn from_str(
        scope: &GcScope<'_>,
        s: &str,
        file_name: Option<&str>,
    ) -> Result<Self, Exception> {
        let form = Syntax::from_str(scope, s, file_name)?;
        match form.as_list() {
            Some([item, end]) if end.is_null() => Self::parse(scope, item),
            _ => Err(Exception::error(format!(
                "expected a single library form, got: {s}"
            ))),
        }
    }

    pub fn name(&self) -> String {
        let lib_name = self
            .name
            .iter()
            .map(|x| x.to_string())
            .collect::<Vec<String>>();
        format!("({})", lib_name.join(" "))
    }
}

fn list_to_name<'gc>(
    scope: &GcScope<'gc>,
    name: &[Syntax<'gc>],
    form: &Syntax<'gc>,
) -> Result<Vec<Symbol>, Exception> {
    name.iter()
        .map(|name| {
            if let Some(ident) = name.as_ident() {
                Ok(ident.sym)
            } else {
                Err(error::expected_identifier(
                    &form.root(scope),
                    Some(&name.root(scope)),
                ))
            }
        })
        .collect()
}

#[derive(Clone, PartialEq, PartialOrd, Eq, Ord, Hash, Default, Trace, Debug)]
pub struct Version {
    version: Vec<usize>,
}

impl Version {
    fn parse<'gc>(
        scope: &GcScope<'gc>,
        version: &[Syntax<'gc>],
        form: &Syntax<'gc>,
    ) -> Result<Self, Exception> {
        match version {
            [version @ .., end] if end.is_null() => {
                let version: Result<Vec<usize>, _> = version
                    .iter()
                    .map(|subvers| {
                        if let SyntaxKind::Wrapped { value, .. } = subvers.kind() {
                            Ok((*value).try_into()?)
                        } else {
                            Err(error::expected_number(
                                &form.root(scope),
                                &subvers.root(scope),
                            ))
                        }
                    })
                    .collect();
                Ok(Self { version: version? })
            }
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }
}

impl fmt::Display for Version {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "(")?;
        for (i, sv) in self.version.iter().enumerate() {
            if i > 0 {
                write!(f, " ")?;
            }
            write!(f, "{sv}")?;
        }
        write!(f, ")")
    }
}

impl<const N: usize> From<[usize; N]> for Version {
    fn from(value: [usize; N]) -> Self {
        Self {
            version: Vec::from(value),
        }
    }
}

#[derive(Debug)]
pub enum VersionReference {
    SubVersions(Vec<SubVersionReference>),
    And(Vec<VersionReference>),
    Or(Vec<VersionReference>),
    Not(Box<VersionReference>),
}

impl VersionReference {
    pub fn matches(&self, version: &Version) -> bool {
        match self {
            Self::SubVersions(subversions) if version.version.len() >= subversions.len() => {
                subversions
                    .iter()
                    .zip(version.version.iter())
                    .all(|(svr, ver)| svr.matches(*ver))
            }
            Self::SubVersions(_) => false,
            Self::And(vrs) => vrs.iter().all(|vr| vr.matches(version)),
            Self::Or(vrs) => vrs.iter().any(|vr| vr.matches(version)),
            Self::Not(vr) => !vr.matches(version),
        }
    }

    fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([kw, version_refs @ .., end])
                if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "and") =>
            {
                let version_refs = version_refs
                    .iter()
                    .map(|form| VersionReference::parse(scope, form))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Self::And(version_refs))
            }
            Some([kw, version_refs @ .., end])
                if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "or") =>
            {
                let version_refs = version_refs
                    .iter()
                    .map(|form| VersionReference::parse(scope, form))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Self::Or(version_refs))
            }
            Some([kw, version_ref, end])
                if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "not") =>
            {
                let version_ref = VersionReference::parse(scope, version_ref)?;
                Ok(Self::Not(Box::new(version_ref)))
            }
            Some([subversion_refs @ .., end]) if end.is_null() => {
                let subversion_refs = subversion_refs
                    .iter()
                    .map(|form| SubVersionReference::parse(scope, form))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Self::SubVersions(subversion_refs))
            }
            None => Err(error::expected_list(&form.root(scope))),
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }
}

impl fmt::Display for VersionReference {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::SubVersions(svs) => {
                write!(f, "(")?;
                for (i, sv) in svs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{sv}")?;
                }
                write!(f, ")")
            }
            Self::And(svs) => {
                write!(f, "(and ")?;
                for (i, sv) in svs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{sv}")?;
                }
                write!(f, ")")
            }
            Self::Or(svs) => {
                write!(f, "(and ")?;
                for (i, sv) in svs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{sv}")?;
                }
                write!(f, ")")
            }
            Self::Not(sv) => {
                write!(f, "(not {sv})")
            }
        }
    }
}

#[derive(Debug)]
pub enum SubVersionReference {
    SubVersion(usize),
    Gte(usize),
    Lte(usize),
    And(Vec<SubVersionReference>),
    Or(Vec<SubVersionReference>),
    Not(Box<SubVersionReference>),
}

impl SubVersionReference {
    fn matches(&self, lhs: usize) -> bool {
        match self {
            Self::SubVersion(rhs) => lhs == *rhs,
            Self::Gte(rhs) => lhs >= *rhs,
            Self::Lte(rhs) => lhs <= *rhs,
            Self::And(refs) => refs.iter().all(|r| r.matches(lhs)),
            Self::Or(refs) => refs.iter().any(|r| r.matches(lhs)),
            Self::Not(svr) => !svr.matches(lhs),
        }
    }

    fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.kind() {
            SyntaxKind::Wrapped { value, .. } => Ok(Self::SubVersion((*value).try_into()?)),
            _ => match form.as_list() {
                Some([kw, val, end])
                    if end.is_null()
                        && kw.as_ident().is_some_and(|kw| kw == ">=")
                        && let SyntaxKind::Wrapped { value, .. } = val.kind() =>
                {
                    Ok(Self::Gte((*value).try_into()?))
                }
                Some([kw, val, end])
                    if end.is_null()
                        && kw.as_ident().is_some_and(|kw| kw == "<=")
                        && let SyntaxKind::Wrapped { value, .. } = val.kind() =>
                {
                    Ok(Self::Lte((*value).try_into()?))
                }
                Some([kw, subversion_refs @ .., end])
                    if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "and") =>
                {
                    let subversion_refs = subversion_refs
                        .iter()
                        .map(|form| SubVersionReference::parse(scope, form))
                        .collect::<Result<Vec<_>, _>>()?;
                    Ok(Self::And(subversion_refs))
                }
                Some([kw, subversion_refs @ .., end])
                    if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "or") =>
                {
                    let subversion_refs = subversion_refs
                        .iter()
                        .map(|form| SubVersionReference::parse(scope, form))
                        .collect::<Result<Vec<_>, _>>()?;
                    Ok(Self::Or(subversion_refs))
                }
                Some([kw, subversion_ref, end])
                    if end.is_null() && kw.as_ident().is_some_and(|kw| kw == "not") =>
                {
                    let subversion_ref = SubVersionReference::parse(scope, subversion_ref)?;
                    Ok(Self::Not(Box::new(subversion_ref)))
                }
                None => Err(error::expected_list(&form.root(scope))),
                _ => Err(error::bad_form(&form.root(scope), None)),
            },
        }
    }
}

impl fmt::Display for SubVersionReference {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::SubVersion(sv) => write!(f, "{sv}"),
            Self::Gte(sv) => write!(f, "(>= {sv})"),
            Self::Lte(sv) => write!(f, "(<= {sv})"),
            Self::And(svs) => {
                write!(f, "(and ")?;
                for (i, sv) in svs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{sv}")?;
                }
                write!(f, ")")
            }
            Self::Or(svs) => {
                write!(f, "(and ")?;
                for (i, sv) in svs.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{sv}")?;
                }
                write!(f, ")")
            }
            Self::Not(sv) => {
                write!(f, "(not {sv})")
            }
        }
    }
}

#[derive(Debug)]
pub enum ExportSet {
    Internal {
        rename: Option<Symbol>,
        name: Symbol,
    },
    External(ImportSpec),
}

impl ExportSet {
    pub fn parse_rename<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([from, to, end])
                if end.is_null()
                    && let Some(from) = from.as_ident()
                    && let Some(to) = to.as_ident() =>
            {
                Ok(Self::Internal {
                    rename: Some(to.sym),
                    name: from.sym,
                })
            }
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }

    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Vec<Self>, Exception> {
        match form.kind() {
            SyntaxKind::Identifier { ident, .. } => Ok(vec![Self::Internal {
                rename: None,
                name: ident.sym,
            }]),
            SyntaxKind::List { list, .. } => match list.as_ref() {
                [ident, renames @ .., end]
                    if end.is_null() && ident.as_ident().is_some_and(|ident| ident == "rename") =>
                {
                    Ok(renames
                        .iter()
                        .map(|form| Self::parse_rename(scope, form))
                        .collect::<Result<Vec<_>, _>>()?)
                }
                [ident, .., end]
                    if end.is_null() && ident.as_ident().is_some_and(|ident| ident == "import") =>
                {
                    Ok(vec![Self::External(ImportSpec::parse(scope, form)?)])
                }
                _ => Err(error::bad_form(&form.root(scope), None)),
            },
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }
}

#[derive(Default, Debug)]
pub struct ExportSpec {
    pub(crate) export_sets: Vec<ExportSet>,
}

impl ExportSpec {
    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([export_decl, exports @ .., end])
                if end.is_null()
                    && export_decl
                        .as_ident()
                        .is_some_and(|export_decl| export_decl == "export") =>
            {
                Ok(ExportSpec {
                    export_sets: exports
                        .iter()
                        .map(|form| ExportSet::parse(scope, form))
                        .collect::<Result<Vec<_>, _>>()?
                        .into_iter()
                        .flatten()
                        .collect(),
                })
            }
            _ => Err(error::expected_export_spec(&form.root(scope))),
        }
    }

    pub fn join(&mut self, rhs: ExportSpec) {
        self.export_sets.extend(rhs.export_sets);
    }
}

#[derive(Default, Debug)]
pub struct ImportSpec {
    pub(crate) import_sets: Vec<ImportSet>,
}

impl ImportSpec {
    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([import_decl, imports @ .., end])
                if end.is_null()
                    && import_decl
                        .as_ident()
                        .is_some_and(|import_decl| import_decl == "import") =>
            {
                Ok(ImportSpec {
                    import_sets: imports
                        .iter()
                        .map(|import| ImportSet::parse(scope, discard_for(import)))
                        .collect::<Result<Vec<_>, _>>()?,
                })
            }
            _ => Err(error::expected_import_spec(&form.root(scope))),
        }
    }

    pub fn join(&mut self, rhs: ImportSpec) {
        self.import_sets.extend(rhs.import_sets);
    }
}

pub(crate) fn discard_for<'gc, 'a>(syn: &'a Syntax<'gc>) -> &'a Syntax<'gc> {
    match syn.as_list() {
        Some([for_kw, import_set, _import_level @ .., end])
            if end.is_null() && for_kw.as_ident().is_some_and(|for_kw| for_kw == "for") =>
        {
            // We should eventually check that the import levels are well
            // formed, even if we ignore them.
            import_set
        }
        _ => syn,
    }
}

#[derive(Debug)]
pub enum ImportSet {
    Library(LibraryReference),
    Only {
        set: Box<ImportSet>,
        allowed: HashSet<Symbol>,
    },
    Except {
        set: Box<ImportSet>,
        disallowed: HashSet<Symbol>,
    },
    Prefix {
        set: Box<ImportSet>,
        prefix: Symbol,
    },
    Rename {
        set: Box<ImportSet>,
        /// Imported identifiers to rename (from, to).
        renames: HashMap<Symbol, Symbol>,
    },
}

impl ImportSet {
    pub fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([import_type, lib_ref, end])
                if end.is_null()
                    && import_type
                        .as_ident()
                        .is_some_and(|import_type| import_type == "library") =>
            {
                Ok(Self::Library(LibraryReference::parse(scope, lib_ref)?))
            }
            Some([import_type, import_set, imports @ .., end])
                if end.is_null()
                    && import_type
                        .as_ident()
                        .is_some_and(|import_type| import_type == "only") =>
            {
                let import_set = ImportSet::parse(scope, import_set)?;
                let allowed = imports
                    .iter()
                    .map(|allowed| {
                        allowed.as_ident().map(|ident| ident.sym).ok_or_else(|| {
                            error::expected_identifier(
                                &form.root(scope),
                                Some(&allowed.root(scope)),
                            )
                        })
                    })
                    .collect::<Result<HashSet<_>, _>>()?;
                Ok(Self::Only {
                    set: Box::new(import_set),
                    allowed,
                })
            }
            Some([import_type, import_set, exceptions @ .., end])
                if end.is_null()
                    && import_type
                        .as_ident()
                        .is_some_and(|import_type| import_type == "except") =>
            {
                let import_set = ImportSet::parse(scope, import_set)?;
                let disallowed = exceptions
                    .iter()
                    .map(|disallowed| {
                        disallowed.as_ident().map(|ident| ident.sym).ok_or_else(|| {
                            error::expected_identifier(
                                &form.root(scope),
                                Some(&disallowed.root(scope)),
                            )
                        })
                    })
                    .collect::<Result<HashSet<_>, _>>()?;
                Ok(Self::Except {
                    set: Box::new(import_set),
                    disallowed,
                })
            }
            Some([import_type, import_set, prefix, end])
                if end.is_null()
                    && import_type
                        .as_ident()
                        .is_some_and(|import_type| import_type == "prefix")
                    && let Some(prefix) = prefix.as_ident() =>
            {
                let import_set = ImportSet::parse(scope, import_set)?;
                Ok(Self::Prefix {
                    set: Box::new(import_set),
                    prefix: prefix.sym,
                })
            }
            Some([import_type, import_set, renames @ .., end])
                if end.is_null()
                    && import_type
                        .as_ident()
                        .is_some_and(|import_type| import_type == "rename") =>
            {
                let import_set = ImportSet::parse(scope, import_set)?;
                let renames = renames
                    .iter()
                    .map(|rename| match rename.as_list() {
                        Some([from, to, end])
                            if end.is_null()
                                && let Some(from) = from.as_ident()
                                && let Some(to) = to.as_ident() =>
                        {
                            Ok((from.sym, to.sym))
                        }
                        _ => Err(error::bad_form(
                            &form.root(scope),
                            Some(&rename.root(scope)),
                        )),
                    })
                    .collect::<Result<HashMap<_, _>, _>>()?;
                Ok(Self::Rename {
                    set: Box::new(import_set),
                    renames,
                })
            }
            Some(_) => Ok(Self::Library(LibraryReference::parse(scope, form)?)),
            _ => Err(error::expected_list(&form.root(scope))),
        }
    }

    /// Returns the base library name for this import set, recursively unwrapping
    /// any Only/Except/Prefix/Rename wrappers.
    pub fn library_name(&self) -> &[Symbol] {
        &self.library_ref().name
    }

    pub fn library_ref(&self) -> &LibraryReference {
        match self {
            ImportSet::Library(lib_ref) => lib_ref,
            ImportSet::Only { set, .. }
            | ImportSet::Except { set, .. }
            | ImportSet::Prefix { set, .. }
            | ImportSet::Rename { set, .. } => set.library_ref(),
        }
    }

    fn library_ref_mut(&mut self) -> &mut LibraryReference {
        match self {
            ImportSet::Library(lib_ref) => lib_ref,
            ImportSet::Only { set, .. }
            | ImportSet::Except { set, .. }
            | ImportSet::Prefix { set, .. }
            | ImportSet::Rename { set, .. } => set.library_ref_mut(),
        }
    }

    pub(crate) fn from_str(
        scope: &GcScope<'_>,
        s: &str,
        scopes: BTreeSet<Scope>,
    ) -> Result<Self, Exception> {
        let form = Syntax::from_str(scope, s, None)?;
        let mut this = match form.as_list() {
            Some([item, end]) if end.is_null() => Self::parse(scope, item),
            _ => Err(Exception::error(format!(
                "expected a single import set, got: {s}"
            ))),
        }?;
        this.library_ref_mut().scopes = scopes;
        Ok(this)
    }
}

#[derive(Debug)]
pub struct LibraryReference {
    pub(crate) name: Vec<Symbol>,
    pub(crate) version_ref: VersionReference,
    pub(crate) scopes: BTreeSet<Scope>,
}

impl LibraryReference {
    fn parse<'gc>(scope: &GcScope<'gc>, form: &Syntax<'gc>) -> Result<Self, Exception> {
        match form.as_list() {
            Some([syms @ .., version_ref, end]) if end.is_null() && version_ref.is_list() => {
                let name = syms
                    .iter()
                    .map(|atom| {
                        atom.as_ident().map(|ident| ident.sym).ok_or_else(|| {
                            error::expected_identifier(&form.root(scope), Some(&atom.root(scope)))
                        })
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let scopes = syms
                    .first()
                    .ok_or_else(|| {
                        error::syntax_error(&form.root(scope), None, "library name can't be empty")
                    })?
                    .as_ident()
                    .unwrap()
                    .scopes
                    .clone();
                let version_ref = VersionReference::parse(scope, version_ref)?;
                Ok(LibraryReference {
                    name,
                    version_ref,
                    scopes,
                })
            }
            Some([syms @ .., end]) if end.is_null() => {
                let name = syms
                    .iter()
                    .map(|atom| {
                        atom.as_ident().map(|ident| ident.sym).ok_or_else(|| {
                            error::expected_identifier(&form.root(scope), Some(&atom.root(scope)))
                        })
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let scopes = syms
                    .first()
                    .ok_or_else(|| {
                        error::syntax_error(&form.root(scope), None, "library name can't be empty")
                    })?
                    .as_ident()
                    .unwrap()
                    .scopes
                    .clone();
                Ok(LibraryReference {
                    name,
                    version_ref: VersionReference::SubVersions(Vec::new()),
                    scopes,
                })
            }
            None => Err(error::expected_list(&form.root(scope))),
            _ => Err(error::bad_form(&form.root(scope), None)),
        }
    }
}

/// A set of library names that are permitted to be imported.
#[derive(Clone, Debug, Default)]
pub struct AllowList(HashSet<Vec<Symbol>>);

impl AllowList {
    /// Create an allowlist from string library names.
    ///
    /// Each entry is a slice of strings representing the library name
    /// components, e.g., `&["rnrs", "base"]` for `(rnrs base)`.
    pub fn from_slice(libs: &[&[&str]]) -> Self {
        let set = libs
            .iter()
            .map(|lib| lib.iter().map(|s| Symbol::intern(s)).collect())
            .collect();
        AllowList(set)
    }

    /// Add a library to the allowlist.
    pub fn add_lib(&mut self, lib: Vec<Symbol>) {
        self.0.insert(lib);
    }

    /// Returns `true` if the given library name is in the allowlist.
    pub fn contains(&self, lib_name: &[Symbol]) -> bool {
        self.0.contains(lib_name)
    }
}

impl AllowList {
    /// Parse an allowlist from a string of s-expressions.
    ///
    /// The string should be a list of library names, e.g.,
    /// `"((rnrs base) (rnrs io simple))"`.
    pub fn from_str(scope: &GcScope<'_>, s: &str) -> Result<Self, Exception> {
        let form = Syntax::from_str(scope, s, None)?;
        // Syntax::from_str wraps in an outer program-level list; unwrap it
        let Some([inner, end]) = form.as_list() else {
            return Err(Exception::error(format!("expected list in '{s}'")));
        };
        if !end.is_null() {
            return Err(Exception::error(format!("expected single list in '{s}'")));
        }
        let Some([libs @ .., end]) = inner.as_list() else {
            return Err(Exception::error(format!("expected list in '{s}'")));
        };
        if !end.is_null() {
            return Err(Exception::error(format!("improper list in '{s}'")));
        }
        let mut set = HashSet::default();
        for lib in libs {
            let Some([syms @ .., end]) = lib.as_list() else {
                return Err(Exception::error(format!(
                    "expected library name list in '{s}'"
                )));
            };
            if !end.is_null() {
                return Err(Exception::error(format!(
                    "improper library name list in '{s}'"
                )));
            }
            let name = syms
                .iter()
                .map(|atom| {
                    atom.as_ident().map(|ident| ident.sym).ok_or_else(|| {
                        error::expected_identifier(&inner.root(scope), Some(&atom.root(scope)))
                    })
                })
                .collect::<Result<Vec<_>, _>>()?;
            set.insert(name);
        }
        Ok(AllowList(set))
    }
}

/// Controls which libraries may be imported during evaluation.
#[derive(Clone, Debug)]
pub enum ImportPolicy {
    /// All imports are allowed.
    Allow,
    /// Only the listed libraries may be imported. An empty set means no imports
    /// are allowed.
    AllowList(AllowList),
}

impl ImportPolicy {
    /// Returns `true` if the given import set is permitted under this policy.
    pub fn is_allowed(&self, import_set: &ImportSet) -> bool {
        match self {
            ImportPolicy::Allow => true,
            ImportPolicy::AllowList(allowed) => allowed.contains(import_set.library_name()),
        }
    }

    /// Create an import policy from an allowlist.
    pub fn allow_only(allow_list: AllowList) -> Self {
        ImportPolicy::AllowList(allow_list)
    }

    /// Create an allowlist with no entries.
    pub fn deny_all() -> Self {
        ImportPolicy::AllowList(AllowList::default())
    }
}

impl From<bool> for ImportPolicy {
    fn from(allow: bool) -> Self {
        if allow {
            ImportPolicy::Allow
        } else {
            ImportPolicy::deny_all()
        }
    }
}

pub struct ParseContext {
    import_policy: ImportPolicy,
    ellipsis: Symbol,
}

impl ParseContext {
    pub fn new(import_policy: impl Into<ImportPolicy>) -> Self {
        Self {
            import_policy: import_policy.into(),
            ellipsis: Symbol::intern("..."),
        }
    }

    pub(crate) fn with_ellipsis(&self, ellipsis: Symbol) -> Self {
        Self {
            import_policy: self.import_policy.clone(),
            ellipsis,
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Definition {
    var: Var,
    expr: Expression,
}

impl Definition {
    #[maybe_async]
    pub(crate) fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        syn: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        match syn {
            [_, name, expr, end]
                if end.is_null(m)
                    && let Some(ident) = name.as_ident(m) =>
            {
                Ok(Definition {
                    var: maybe_await!(env.lookup_var(m, ident.bind()))?.unwrap(),
                    expr: maybe_await!(Expression::parse(m, ctxt, expr.clone(), env, needs_cell))?,
                })
            }
            [_, head, body @ .., end]
                if end.is_null(m)
                    && let Some(list) = head.as_list(m) =>
            {
                if body.is_empty() {
                    return Err(error::expected_body(form));
                }
                match list.as_slice() {
                    [func_name_syn, args @ ..]
                        if let RootedSyntaxKind::Identifier {
                            ident: func_name,
                            span: func_span,
                        } = func_name_syn.unpack(m) =>
                    {
                        let var = maybe_await!(env.lookup_var(m, func_name.bind()))?.unwrap();
                        let mut bound = HashSet::<Identifier>::default();
                        let mut fixed = Vec::new();
                        let func_scope = Scope::new();
                        let new_env = env.new_lexical_contour(func_scope);
                        let mut arg_names = Vec::new();

                        // Bind the arguments to a new environment:
                        for arg in &args[..args.len() - 1] {
                            match arg.as_ident(m) {
                                Some(ident) => {
                                    if bound.contains(&ident) {
                                        return Err(error::name_previously_bound(form, arg));
                                    }
                                    bound.insert(ident.clone());
                                    arg_names.push(ident.sym);
                                    let mut arg = ident;
                                    arg.add_scope(func_scope);
                                    let local = new_env
                                        .def_var(m, arg.new_bind(), arg.sym)
                                        .as_local()
                                        .unwrap();
                                    fixed.push(local);
                                }
                                None => return Err(error::expected_identifier(form, Some(arg))),
                            }
                        }

                        let args = if let Some(last) = args.last() {
                            if last.is_null(m) {
                                Formals::FixedArgs(fixed)
                            } else if let Some(ident) = last.as_ident(m) {
                                if bound.contains(&ident) {
                                    return Err(error::name_previously_bound(form, last));
                                }
                                bound.insert(ident.clone());
                                arg_names.push(ident.sym);
                                let mut remaining = ident;
                                remaining.add_scope(func_scope);
                                let remaining = new_env
                                    .def_var(m, remaining.new_bind(), remaining.sym)
                                    .as_local()
                                    .unwrap();
                                Formals::VarArgs { fixed, remaining }
                            } else {
                                return Err(error::expected_identifier(form, Some(last)));
                            }
                        } else {
                            // If there is no last argument, there are no arguments
                            Formals::FixedArgs(Vec::new())
                        };

                        // Parse the body:
                        let mut body = body.to_vec();
                        RootedSyntax::add_scope_all(m, &mut body, func_scope);
                        let body = maybe_await!(Definitions::parse(
                            m, ctxt, &body, &new_env, form, needs_cell
                        ))?;

                        Ok(Definition {
                            var,
                            expr: Expression::Lambda(Lambda {
                                args,
                                body,
                                span: func_span,
                            }),
                        })
                    }
                    _ => Err(error::bad_form(form, None)),
                }
            }
            _ => Err(error::bad_form(form, None)),
        }
    }
}

fn is_null(m: &mut Mutator, syntax: &RootedSyntax) -> bool {
    syntax.is_null(m)
}

#[maybe_async]
pub(super) fn define_syntax(
    m: &mut Mutator,
    ctxt: &ParseContext,
    binding: Binding,
    expr: RootedSyntax,
    env: &Environment,
) -> Result<(), Exception> {
    let expanded = maybe_await!(expr.expand(m, env))?;
    let mut needs_cell = HashSet::default();
    let expr = maybe_await!(Expression::parse(m, ctxt, expanded, env, &mut needs_cell))?;
    let transformer = maybe_await!(evaluate(m, needs_cell, &expr))?.expect1()?;
    m.enter(|scope| {
        env.def_keyword(scope, binding, transformer.read(scope).try_into()?);
        Ok(())
    })
}

#[derive(Debug, Clone, Trace)]
pub enum Expression {
    Undefined,
    Literal(RootedValue),
    Quote(Quote),
    SyntaxQuote(SyntaxQuote),
    SyntaxCase(SyntaxCase),
    Apply(Apply),
    Let(Let),
    LetRec(LetRec),
    If(If),
    And(And),
    Or(Or),
    Lambda(Lambda),
    Set(Set),
    Var(Var),
    Vector(Vector),
    Begin(Body),
}

impl Expression {
    #[maybe_async]
    pub(crate) fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        form: RootedSyntax,
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let expanded = maybe_await!(form.expand(m, env))?;
        maybe_await!(Self::parse_expanded(m, ctxt, expanded, env, needs_cell))
    }

    #[cfg(not(feature = "async"))]
    fn parse_expanded(
        m: &mut Mutator,
        ctxt: &ParseContext,
        form: RootedSyntax,
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        Self::parse_expanded_inner(m, ctxt, form, env, needs_cell)
    }

    #[cfg(feature = "async")]
    fn parse_expanded<'a>(
        m: &'a mut Mutator,
        ctxt: &'a ParseContext,
        form: RootedSyntax,
        env: &'a Environment,
        needs_cell: &'a mut HashSet<Local>,
    ) -> BoxFuture<'a, Result<Self, Exception>> {
        Box::pin(Self::parse_expanded_inner(m, ctxt, form, env, needs_cell))
    }

    #[maybe_async]
    fn parse_expanded_inner(
        m: &mut Mutator,
        ctxt: &ParseContext,
        form: RootedSyntax,
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        if is_null(m, &form) {
            return Err(error::unexpected_empty_list(&form, None));
        }

        match form.unpack(m) {
            // Regular identifiers:
            RootedSyntaxKind::Identifier { ident, .. } => {
                if let Some(binding) = ident.resolve() {
                    if let Some(primitive) = env.lookup_primitive(binding) {
                        match primitive {
                            Primitive::Undefined => Ok(Self::Undefined),
                            _ => Err(error::bad_form(&form, None)),
                        }
                    } else if let Some(var) = maybe_await!(env.lookup_var(m, binding))? {
                        Ok(Self::Var(var))
                    } else {
                        Err(error::undefined_variable(&form, None))
                    }
                } else {
                    Err(error::undefined_variable(&form, None))
                }
            }

            // Literals:
            RootedSyntaxKind::Wrapped { value, .. } => Ok(Self::Literal(value)),

            // Vector literals:
            RootedSyntaxKind::Vector { vector, .. } => {
                Ok(Self::Vector(m.enter(|scope| Vector::parse(scope, &vector))))
            }

            // Functional forms:
            RootedSyntaxKind::List { list: exprs, .. } => match exprs.as_slice() {
                // Special forms:
                [ident_form, tail @ .., end]
                    if is_null(m, end)
                        && let Some(ident) = ident_form.as_ident(m) =>
                {
                    let Some(binding) = ident.resolve() else {
                        return Err(error::undefined_variable(&form, Some(ident_form)));
                    };
                    if let Some(primitive) = env.lookup_primitive(binding) {
                        match primitive {
                            Primitive::Begin => {
                                maybe_await!(Body::parse(m, ctxt, tail, env, needs_cell))
                                    .map(Expression::Begin)
                            }
                            Primitive::Lambda => {
                                maybe_await!(Lambda::parse(m, ctxt, tail, env, &form, needs_cell))
                                    .map(Expression::Lambda)
                            }
                            Primitive::Let => {
                                maybe_await!(Let::parse(m, ctxt, tail, env, &form, needs_cell))
                                    .map(Expression::Let)
                            }
                            Primitive::LetRec => {
                                maybe_await!(LetRec::parse(m, ctxt, tail, env, &form, needs_cell))
                                    .map(Expression::LetRec)
                            }
                            Primitive::If => {
                                maybe_await!(If::parse(m, ctxt, tail, env, &form, needs_cell))
                                    .map(Expression::If)
                            }
                            Primitive::And => {
                                maybe_await!(And::parse(m, ctxt, tail, env, needs_cell))
                                    .map(Expression::And)
                            }
                            Primitive::Or => {
                                maybe_await!(Or::parse(m, ctxt, tail, env, needs_cell))
                                    .map(Expression::Or)
                            }
                            Primitive::Quote => m
                                .enter(|scope| Quote::parse(scope, tail, &form))
                                .map(Expression::Quote),
                            Primitive::Syntax => m
                                .enter(|scope| SyntaxQuote::parse(scope, ctxt, tail, env, &form))
                                .map(Expression::SyntaxQuote),
                            Primitive::SyntaxCase => maybe_await!(SyntaxCase::parse(
                                m, ctxt, tail, env, &form, needs_cell
                            ))
                            .map(Expression::SyntaxCase),
                            Primitive::Set => {
                                maybe_await!(Set::parse(m, ctxt, tail, env, &form, needs_cell))
                                    .map(Expression::Set)
                            }
                            Primitive::LetSyntax if !tail.is_empty() => {
                                let (form, env) = maybe_await!(parse_let_syntax(
                                    m,
                                    ctxt,
                                    false,
                                    &tail[0],
                                    &tail[1..],
                                    env,
                                    &mut Vec::new(),
                                ))?;
                                maybe_await!(Body::parse(m, ctxt, &form, &env, needs_cell))
                                    .map(Expression::Begin)
                            }
                            Primitive::LetRecSyntax if !tail.is_empty() => {
                                let (form, env) = maybe_await!(parse_let_syntax(
                                    m,
                                    ctxt,
                                    true,
                                    &tail[0],
                                    &tail[1..],
                                    env,
                                    &mut Vec::new(),
                                ))?;
                                maybe_await!(Body::parse(m, ctxt, &form, &env, needs_cell))
                                    .map(Expression::Begin)
                            }
                            Primitive::Import => Err(error::unexpected_import(&form)),
                            Primitive::Define => Err(error::unexpected_define(&form)),
                            _ => Err(error::bad_form(&form, None)),
                        }
                    } else if let Some(var) = maybe_await!(env.lookup_var(m, binding))? {
                        maybe_await!(Apply::parse(
                            m,
                            ctxt,
                            Expression::Var(var),
                            tail,
                            env,
                            &form,
                            needs_cell
                        ))
                        .map(Expression::Apply)
                    } else {
                        Err(error::undefined_variable(&form, Some(ident_form)))
                    }
                }
                [expr, args @ .., end] if is_null(m, end) => {
                    let operator =
                        maybe_await!(Expression::parse(m, ctxt, expr.clone(), env, needs_cell))?;
                    maybe_await!(Apply::parse(
                        m, ctxt, operator, args, env, &form, needs_cell,
                    ))
                    .map(Expression::Apply)
                }
                _ => Err(error::bad_form(&form, None)),
            },
        }
    }

    pub fn to_immutable_proc<'gc>(&self, scope: &GcScope<'gc>) -> Option<Procedure<'gc>> {
        if let Expression::Var(Var::Global(global)) = self
            && !global.mutable
        {
            global.read(scope).try_into().ok()
        } else {
            None
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Quote {
    pub val: RootedValue,
}

impl Quote {
    fn parse(
        scope: &GcScope<'_>,
        exprs: &[RootedSyntax],
        form: &RootedSyntax,
    ) -> Result<Self, Exception> {
        match exprs {
            [] => Err(error::expected_more_arguments(form)),
            [expr] => Ok(Quote {
                val: Value::datum_from_syntax(scope, &expr.read(scope)).root(scope),
            }),
            [_, arg, ..] => Err(error::unexpected_argument(form, arg)),
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct SyntaxQuote {
    /// A [`Template`].
    pub template: RootedValue,
    pub expansions: HashMap<Binding, Local>,
}

impl SyntaxQuote {
    fn parse(
        scope: &GcScope<'_>,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
    ) -> Result<Self, Exception> {
        match exprs {
            [] => Err(error::expected_more_arguments(form)),
            [expr] => {
                let mut expansions = HashMap::default();
                let template = Template::compile(
                    scope,
                    &expr.read(scope),
                    env,
                    &mut expansions,
                    ctxt.ellipsis,
                )?;
                Ok(SyntaxQuote {
                    template: Value::new(scope, template).root(scope),
                    expansions,
                })
            }
            [_, arg, ..] => Err(error::unexpected_argument(form, arg)),
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Apply {
    pub operator: Box<Expression>,
    pub args: Vec<Expression>,
    pub span: Span,
}

impl Apply {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        operator: Expression,
        args: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let mut parsed_args = Vec::new();
        for arg in args {
            parsed_args.push(maybe_await!(Expression::parse(
                m,
                ctxt,
                arg.clone(),
                env,
                needs_cell
            ))?);
        }
        Ok(Apply {
            operator: Box::new(operator),
            args: parsed_args,
            span: form.span(m),
        })
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Lambda {
    pub args: Formals,
    pub body: Definitions,
    pub span: Span,
}

impl Lambda {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        sexprs: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        match sexprs {
            [null, body @ ..] if is_null(m, null) => {
                maybe_await!(parse_lambda(m, ctxt, &[], body, env, form, needs_cell))
            }
            [args, body @ ..] if let Some(args) = args.as_list(m) => {
                maybe_await!(parse_lambda(m, ctxt, &args, body, env, form, needs_cell))
            }
            [ident, body @ ..] if m.enter(|scope| ident.read(scope).is_identifier()) => {
                maybe_await!(parse_lambda(
                    m,
                    ctxt,
                    std::slice::from_ref(ident),
                    body,
                    env,
                    form,
                    needs_cell,
                ))
            }
            _ => Err(error::expected_more_arguments(form)),
        }
    }
}

#[maybe_async]
fn parse_lambda(
    m: &mut Mutator,
    ctxt: &ParseContext,
    args: &[RootedSyntax],
    body: &[RootedSyntax],
    env: &Environment,
    form: &RootedSyntax,
    needs_cell: &mut HashSet<Local>,
) -> Result<Lambda, Exception> {
    let mut bound = HashSet::<Identifier>::default();
    let mut fixed = Vec::new();
    let lambda_scope = Scope::new();
    let new_contour = env.new_lexical_contour(lambda_scope);
    let mut arg_names = Vec::new();

    if !args.is_empty() {
        for arg in &args[..args.len() - 1] {
            match arg.as_ident(m) {
                Some(ident) => {
                    if bound.contains(&ident) {
                        return Err(error::name_previously_bound(form, arg));
                    }
                    arg_names.push(ident.sym);
                    bound.insert(ident.clone());
                    let mut arg = ident;
                    arg.add_scope(lambda_scope);
                    let local = new_contour
                        .def_var(m, arg.new_bind(), arg.sym)
                        .as_local()
                        .unwrap();
                    fixed.push(local);
                }
                None => return Err(error::expected_identifier(form, Some(arg))),
            }
        }
    }

    let args = if let Some(last) = args.last() {
        if is_null(m, last) {
            Formals::FixedArgs(fixed)
        } else if let Some(ident) = last.as_ident(m) {
            if bound.contains(&ident) {
                return Err(error::name_previously_bound(form, last));
            }
            arg_names.push(ident.sym);
            let mut remaining = ident;
            remaining.add_scope(lambda_scope);
            let remaining = new_contour
                .def_var(m, remaining.new_bind(), remaining.sym)
                .as_local()
                .unwrap();
            Formals::VarArgs { fixed, remaining }
        } else {
            return Err(error::expected_identifier(form, Some(last)));
        }
    } else {
        // If there is no last argument, there are no arguments
        Formals::FixedArgs(Vec::new())
    };

    let mut body = body.to_vec();
    RootedSyntax::add_scope_all(m, &mut body, lambda_scope);
    let body = maybe_await!(Definitions::parse(
        m,
        ctxt,
        &body,
        &new_contour,
        form,
        needs_cell
    ))?;

    Ok(Lambda {
        args,
        body,
        span: form.span(m),
    })
}

#[derive(Debug, Clone, Trace)]
pub struct Let {
    pub bindings: Vec<(Local, Expression)>,
    pub body: Definitions,
}

impl Let {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        syn: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        match syn {
            [empty, body @ ..] if is_null(m, empty) => {
                maybe_await!(parse_let(m, ctxt, &[], body, env, form, needs_cell))
            }
            [bindings, body @ ..] if let Some(bindings) = bindings.as_list(m) => {
                maybe_await!(parse_let(m, ctxt, &bindings, body, env, form, needs_cell))
            }
            // Named let:
            [ident, bindings, body @ ..]
                if let Some(ident) = ident.as_ident(m)
                    && let Some(bindings) = bindings.as_list(m) =>
            {
                maybe_await!(parse_named_let(
                    m, ctxt, &ident, &bindings, body, env, form, needs_cell
                ))
            }
            [ident, empty, body @ ..]
                if is_null(m, empty)
                    && let Some(ident) = ident.as_ident(m) =>
            {
                maybe_await!(parse_named_let(
                    m,
                    ctxt,
                    &ident,
                    &[],
                    body,
                    env,
                    form,
                    needs_cell
                ))
            }
            _ => Err(error::expected_more_arguments(form)),
        }
    }
}

#[maybe_async]
fn parse_let(
    m: &mut Mutator,
    ctxt: &ParseContext,
    bindings: &[RootedSyntax],
    body: &[RootedSyntax],
    env: &Environment,
    form: &RootedSyntax,
    needs_cell: &mut HashSet<Local>,
) -> Result<Let, Exception> {
    let mut previously_bound = HashSet::default();
    let mut parsed_bindings = Vec::new();

    let new_scope = Scope::new();
    let new_contour = env.new_lexical_contour(new_scope);

    match bindings {
        [] => (),
        [empty] if is_null(m, empty) => (),
        [bindings @ .., end] if is_null(m, end) => {
            for binding in bindings {
                let binding = maybe_await!(LetBinding::parse(
                    m,
                    ctxt,
                    binding,
                    env,
                    &previously_bound,
                    form,
                    needs_cell
                ))?;
                previously_bound.insert(binding.ident.clone());
                let mut var = binding.ident;
                var.add_scope(new_scope);
                let var = new_contour
                    .def_var(m, var.new_bind(), var.sym)
                    .as_local()
                    .unwrap();
                parsed_bindings.push((var, binding.expr));
            }
        }
        _ => {
            return Err(error::expected_list(form));
        }
    }

    let mut body = body.to_vec();
    RootedSyntax::add_scope_all(m, &mut body, new_scope);
    let body = maybe_await!(Definitions::parse(
        m,
        ctxt,
        &body,
        &new_contour,
        form,
        needs_cell
    ))?;

    Ok(Let {
        bindings: parsed_bindings,
        body,
    })
}

#[maybe_async]
#[allow(clippy::too_many_arguments)]
fn parse_named_let(
    m: &mut Mutator,
    ctxt: &ParseContext,
    name: &Identifier,
    bindings: &[RootedSyntax],
    body: &[RootedSyntax],
    env: &Environment,
    form: &RootedSyntax,
    needs_cell: &mut HashSet<Local>,
) -> Result<Let, Exception> {
    let mut previously_bound = HashSet::default();
    let mut formals = Vec::new();
    let mut args = Vec::new();

    let func_scope = Scope::new();
    let func_contour = env.new_lexical_contour(func_scope);

    let mut func_name = name.clone();
    func_name.add_scope(func_scope);
    let func = func_contour.def_var(m, func_name.new_bind(), func_name.sym);

    let body_scope = Scope::new();
    let body_contour = func_contour.new_lexical_contour(body_scope);

    match bindings {
        [] => (),
        [empty] if is_null(m, empty) => (),
        [bindings @ .., end] if is_null(m, end) => {
            for binding in bindings {
                let binding = maybe_await!(LetBinding::parse(
                    m,
                    ctxt,
                    binding,
                    env,
                    &previously_bound,
                    form,
                    needs_cell
                ))?;
                previously_bound.insert(binding.ident.clone());
                args.push(binding.expr);
                let mut arg = binding.ident;
                arg.add_scope(func_scope);
                arg.add_scope(body_scope);
                let var = body_contour
                    .def_var(m, arg.new_bind(), arg.sym)
                    .as_local()
                    .unwrap();
                formals.push(var);
            }
        }
        _ => {
            return Err(error::expected_list(form));
        }
    }

    let mut body = body.to_vec();
    m.enter(|scope| {
        for s in &mut body {
            *s = s
                .read(scope)
                .add_scope(scope, func_scope)
                .add_scope(scope, body_scope)
                .root(scope);
        }
    });
    let body = maybe_await!(Definitions::parse(
        m,
        ctxt,
        &body,
        &body_contour,
        form,
        needs_cell
    ))?;

    let span = form.span(m);
    let let_rec = LetRec {
        bindings: vec![(
            func.as_local().expect("let var should be a local"),
            Expression::Lambda(Lambda {
                args: Formals::FixedArgs(formals),
                body,
                span: span.clone(),
            }),
        )],
        body: Definitions::new(Either::Right(Body::new(vec![Expression::Apply(Apply {
            operator: Box::new(Expression::Var(func)),
            args,
            span,
        })]))),
    };

    Ok(Let {
        bindings: Vec::new(),
        body: Definitions::new(Either::Left(Box::new(let_rec))),
    })
}

struct LetBinding {
    ident: Identifier,
    expr: Expression,
}

impl LetBinding {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        binding: &RootedSyntax,
        env: &Environment,
        previously_bound: &HashSet<Identifier>,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<LetBinding, Exception> {
        let Some(list) = binding.as_list(m) else {
            return Err(error::expected_list(binding));
        };
        if let [subform, expr, end] = list.as_slice()
            && is_null(m, end)
            && let Some(ident) = subform.as_ident(m)
        {
            if previously_bound.contains(&ident) {
                return Err(error::name_previously_bound(form, subform));
            }

            let expr = maybe_await!(Expression::parse(m, ctxt, expr.clone(), env, needs_cell))?;

            Ok(LetBinding { ident, expr })
        } else {
            Err(error::expected_list(binding))
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Set {
    pub var: Var,
    pub val: Arc<Expression>,
}

impl Set {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        match exprs {
            [] | [_] => Err(error::expected_more_arguments(form)),
            [subform, expr] if let Some(ident) = subform.as_ident(m) => Ok(Set {
                var: {
                    if let Some(binding) = ident.resolve() {
                        match maybe_await!(env.lookup_var(m, binding))? {
                            Some(Var::Global(global)) if !global.mutable => {
                                return Err(error::immutable_variable(form, subform));
                            }
                            Some(var) => {
                                if let Some(local) = var.as_local() {
                                    needs_cell.insert(local);
                                }
                                var
                            }
                            None => {
                                return Err(error::undefined_variable(form, Some(subform)));
                            }
                        }
                    } else {
                        return Err(error::undefined_variable(form, Some(subform)));
                    }
                },
                val: Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    expr.clone(),
                    env,
                    needs_cell
                ))?),
            }),
            [arg1, _] => Err(error::expected_identifier(form, Some(arg1))),
            [_, _, arg3, ..] => Err(error::unexpected_argument(form, arg3)),
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct If {
    pub cond: Arc<Expression>,
    pub success: Arc<Expression>,
    pub failure: Option<Arc<Expression>>,
}

impl If {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        match exprs {
            [cond, success] => Ok(If {
                cond: Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    cond.clone(),
                    env,
                    needs_cell
                ))?),
                success: Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    success.clone(),
                    env,
                    needs_cell
                ))?),
                failure: None,
            }),
            [cond, success, failure] => Ok(If {
                cond: Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    cond.clone(),
                    env,
                    needs_cell
                ))?),
                success: Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    success.clone(),
                    env,
                    needs_cell
                ))?),
                failure: Some(Arc::new(maybe_await!(Expression::parse(
                    m,
                    ctxt,
                    failure.clone(),
                    env,
                    needs_cell
                ))?)),
            }),
            [] => Err(error::expected_more_arguments(form)),
            [_] => Err(error::expected_more_arguments(form)),
            [_, _, _, unexpected, ..] => Err(error::unexpected_argument(form, unexpected)),
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub enum Formals {
    FixedArgs(Vec<Local>),
    VarArgs { fixed: Vec<Local>, remaining: Local },
}

impl Formals {
    pub fn iter(&self) -> impl Iterator<Item = &'_ Local> {
        let fixed_iter = match self {
            Self::FixedArgs(fixed) => fixed.iter(),
            Self::VarArgs { fixed, .. } => fixed.iter(),
        };
        let remaining = match self {
            Self::FixedArgs(_) => None,
            Self::VarArgs { remaining, .. } => Some(remaining),
        };
        fixed_iter.chain(remaining)
    }

    pub fn is_variadic(&self) -> bool {
        matches!(self, Self::VarArgs { .. })
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Definitions {
    pub inner: Either<Box<LetRec>, Body>,
}

impl Definitions {
    pub fn new(inner: Either<Box<LetRec>, Body>) -> Self {
        Self { inner }
    }

    #[maybe_async]
    pub(crate) fn parse_lib_body(
        m: &mut Mutator,
        form: &RootedSyntax,
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let ctxt = ParseContext {
            import_policy: ImportPolicy::Allow,
            ellipsis: Symbol::intern("..."),
        };
        let Some(list) = form.as_list(m) else {
            return Err(error::bad_form(form, None));
        };
        match list.as_slice() {
            [list @ .., end] if is_null(m, end) => {
                maybe_await!(Self::parse_helper(
                    m, &ctxt, list, true, env, form, needs_cell
                ))
            }
            _ => Err(error::bad_form(form, None)),
        }
    }

    #[maybe_async]
    pub(crate) fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        body: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        maybe_await!(Self::parse_helper(
            m, ctxt, body, false, env, form, needs_cell
        ))
    }

    /// Parse the body. body is expected to be a list of valid syntax objects, and should not include
    /// _any_ nulls, including one at the end.
    #[cfg(not(feature = "async"))]
    fn parse_helper(
        m: &mut Mutator,
        ctxt: &ParseContext,
        body: &[RootedSyntax],
        permissive: bool,
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        Self::parse_helper_inner(m, ctxt, body, permissive, env, form, needs_cell)
    }

    /// Parse the body. body is expected to be a list of valid syntax objects, and should not include
    /// _any_ nulls, including one at the end.
    #[cfg(feature = "async")]
    fn parse_helper<'a>(
        m: &'a mut Mutator,
        ctxt: &'a ParseContext,
        body: &'a [RootedSyntax],
        permissive: bool,
        env: &'a Environment,
        form: &'a RootedSyntax,
        needs_cell: &'a mut HashSet<Local>,
    ) -> BoxFuture<'a, Result<Self, Exception>> {
        Box::pin(Self::parse_helper_inner(
            m, ctxt, body, permissive, env, form, needs_cell,
        ))
    }

    #[maybe_async]
    fn parse_helper_inner(
        m: &mut Mutator,
        ctxt: &ParseContext,
        body: &[RootedSyntax],
        permissive: bool,
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let mut defs = Vec::new();
        let mut exprs = Vec::new();
        let mut introduced_scopes = Vec::new();

        maybe_await!(splice_in(
            m,
            ctxt,
            permissive,
            body,
            env,
            form,
            &mut defs,
            &mut exprs,
            &mut introduced_scopes,
        ))?;

        let mut defs_parsed = Vec::new();
        let mut exprs_parsed = Vec::new();

        // Mark all of the defs as defined:
        let mut defined = HashSet::default();
        for (def_form, _) in defs.iter() {
            if let Some(list) = def_form.as_list(m)
                && let Some([_, def, ..]) = list.get(..2)
            {
                let ident = m
                    .enter(|scope| {
                        let def = def.read(scope);
                        if let Some(def_list) = def.as_list()
                            && let Some(ident) = def_list.first().and_then(Syntax::as_ident)
                        {
                            Some(ident.clone())
                        } else {
                            def.as_ident().cloned()
                        }
                    })
                    .ok_or_else(|| error::bad_form(def_form, None))?;
                let mut ident = ident;
                // Remove any scopes introduced by a let-syntax or
                // letrec-syntax form
                for scope in &introduced_scopes {
                    ident.remove_scope(*scope);
                }
                let binding = ident.bind();
                // Check for illegal re-definition:
                if !defined.insert(ident.clone()) {
                    return Err(error::syntax_error(def, None, "illegal redefinition"));
                }
                env.def_var(m, binding, ident.sym);
            }
        }

        for (def, env) in defs.into_iter() {
            let list = def.as_list(m).unwrap();
            let def = maybe_await!(Definition::parse(m, ctxt, &list, &env, &def, needs_cell,))?;
            defs_parsed.push(def);
        }

        if let Some(def) = defs_parsed.last()
            && def.var.is_global()
        {
            // If we're setting globals, we can reduce everything to a series
            // of sets
            exprs_parsed.extend(defs_parsed.drain(..).map(|def| {
                assert!(def.var.is_global());
                Expression::Set(Set {
                    var: def.var,
                    val: Arc::new(def.expr),
                })
            }));
        }

        for (expr, env) in exprs.into_iter() {
            exprs_parsed.push(maybe_await!(Expression::parse_expanded(
                m, ctxt, expr, &env, needs_cell,
            ))?);
        }

        let body = Body::new(exprs_parsed);

        if defs_parsed.is_empty() {
            Ok(Self::new(Either::Right(body)))
        } else {
            Ok(Self::new(Either::Left(Box::new(LetRec {
                bindings: defs_parsed
                    .into_iter()
                    .map(|def| {
                        let local = def
                            .var
                            .as_local()
                            .expect("definitions are either all global or all local");
                        if !matches!(def.expr, Expression::Lambda(_)) {
                            needs_cell.insert(local);
                        }
                        (local, def.expr)
                    })
                    .collect(),
                body: Definitions::new(Either::Right(body)),
            }))))
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub struct LetRec {
    pub bindings: Vec<(Local, Expression)>,
    pub body: Definitions,
}

impl LetRec {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        syn: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let (bindings, body): (Vec<RootedSyntax>, &[RootedSyntax]) = match syn {
            [empty, body @ ..] if is_null(m, empty) => (Vec::new(), body),
            [bindings_syn, body @ ..] if let Some(bindings) = bindings_syn.as_list(m) => {
                match bindings.as_slice() {
                    [] => (Vec::new(), body),
                    [empty] if is_null(m, empty) => (Vec::new(), body),
                    [bindings @ .., end] if is_null(m, end) => (bindings.to_vec(), body),
                    _ => return Err(error::expected_list(form)),
                }
            }
            _ => return Err(error::expected_more_arguments(form)),
        };

        let new_scope = Scope::new();
        let new_contour = env.new_lexical_contour(new_scope);
        let mut previously_bound = HashSet::default();
        let mut locals = Vec::new();

        for binding in &bindings {
            if let Some(list) = binding.as_list(m)
                && let [subform, _, end] = list.as_slice()
                && is_null(m, end)
                && let Some(ident) = subform.as_ident(m)
            {
                if previously_bound.contains(&ident) {
                    return Err(error::name_previously_bound(form, subform));
                }

                let mut var = ident.clone();
                var.add_scope(new_scope);
                let var = new_contour
                    .def_var(m, var.new_bind(), ident.sym)
                    .as_local()
                    .unwrap();
                locals.push(var);
                previously_bound.insert(ident);
            } else {
                return Err(error::expected_list(binding));
            }
        }

        let mut parsed_bindings = Vec::new();
        for (binding, var) in bindings.iter().zip(&locals) {
            if let Some(list) = binding.as_list(m)
                && let [_, expr, _] = list.as_slice()
            {
                let mut expr = expr.clone();
                expr.add_scope(m, new_scope);
                parsed_bindings.push((
                    *var,
                    maybe_await!(Expression::parse(m, ctxt, expr, &new_contour, needs_cell))?,
                ));
            }
        }

        // Convert complex binding expressions to cells
        for (local, expr) in &parsed_bindings {
            if !matches!(expr, Expression::Lambda(_)) {
                needs_cell.insert(*local);
            }
        }

        let mut body = body.to_vec();
        RootedSyntax::add_scope_all(m, &mut body, new_scope);
        let body = maybe_await!(Definitions::parse(
            m,
            ctxt,
            &body,
            &new_contour,
            form,
            needs_cell
        ))?;

        Ok(LetRec {
            bindings: parsed_bindings,
            body,
        })
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Body {
    pub exprs: Vec<Expression>,
}

impl Body {
    pub fn new(exprs: Vec<Expression>) -> Self {
        Self { exprs }
    }

    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        body: &[RootedSyntax],
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let mut exprs = Vec::new();
        for sexpr in body {
            let parsed = maybe_await!(Expression::parse(m, ctxt, sexpr.clone(), env, needs_cell))?;
            exprs.push(parsed);
        }
        Ok(Self { exprs })
    }
}

#[cfg(not(feature = "async"))]
#[allow(clippy::too_many_arguments)]
fn splice_in(
    m: &mut Mutator,
    ctxt: &ParseContext,
    permissive: bool,
    body: &[RootedSyntax],
    env: &Environment,
    form: &RootedSyntax,
    defs: &mut Vec<(RootedSyntax, Environment)>,
    exprs: &mut Vec<(RootedSyntax, Environment)>,
    introduced_scopes: &mut Vec<Scope>,
) -> Result<(), Exception> {
    splice_in_inner(
        m,
        ctxt,
        permissive,
        body,
        env,
        form,
        defs,
        exprs,
        introduced_scopes,
    )
}

#[cfg(feature = "async")]
#[allow(clippy::too_many_arguments)]
fn splice_in<'a>(
    m: &'a mut Mutator,
    ctxt: &'a ParseContext,
    permissive: bool,
    body: &'a [RootedSyntax],
    env: &'a Environment,
    form: &'a RootedSyntax,
    defs: &'a mut Vec<(RootedSyntax, Environment)>,
    exprs: &'a mut Vec<(RootedSyntax, Environment)>,
    introduced_scopes: &'a mut Vec<Scope>,
) -> BoxFuture<'a, Result<(), Exception>> {
    Box::pin(splice_in_inner(
        m,
        ctxt,
        permissive,
        body,
        env,
        form,
        defs,
        exprs,
        introduced_scopes,
    ))
}

#[maybe_async]
#[allow(clippy::too_many_arguments)]
fn splice_in_inner(
    m: &mut Mutator,
    ctxt: &ParseContext,
    permissive: bool,
    body: &[RootedSyntax],
    env: &Environment,
    form: &RootedSyntax,
    defs: &mut Vec<(RootedSyntax, Environment)>,
    exprs: &mut Vec<(RootedSyntax, Environment)>,
    introduced_scopes: &mut Vec<Scope>,
) -> Result<(), Exception> {
    if body.is_empty() {
        return Err(error::expected_body(form));
    }
    for unexpanded in body {
        let expanded = maybe_await!(unexpanded.clone().expand(m, env))?;
        let is_def = {
            if let Some(list) = expanded.as_list(m)
                && let [head, tail @ .., end] = list.as_slice()
                && is_null(m, end)
                && let Some(ident) = head.as_ident(m)
            {
                let primitive = ident
                    .resolve()
                    .and_then(|binding| env.lookup_primitive(binding));
                match (primitive, tail) {
                    (Some(Primitive::Begin), []) => {
                        continue;
                    }
                    (Some(Primitive::Begin), body) => {
                        maybe_await!(splice_in(
                            m,
                            ctxt,
                            permissive,
                            body,
                            env,
                            &expanded,
                            defs,
                            exprs,
                            introduced_scopes,
                        ))?;
                        continue;
                    }
                    (Some(Primitive::DefineSyntax), [name_syn, expr])
                        if let Some(name) = name_syn.as_ident(m) =>
                    {
                        maybe_await!(define_syntax(m, ctxt, name.bind(), expr.clone(), env))?;
                        continue;
                    }
                    (Some(Primitive::DefineSyntax), _) => {
                        return Err(error::unexpected_define_syntax(&expanded));
                    }
                    (Some(Primitive::LetSyntax), [bindings, form @ ..]) => {
                        let (form, env) = maybe_await!(parse_let_syntax(
                            m,
                            ctxt,
                            false,
                            bindings,
                            form,
                            env,
                            introduced_scopes
                        ))?;
                        if !form.is_empty() {
                            maybe_await!(splice_in(
                                m,
                                ctxt,
                                permissive,
                                &form,
                                &env,
                                &expanded,
                                defs,
                                exprs,
                                introduced_scopes
                            ))?;
                        }
                        continue;
                    }
                    (Some(Primitive::LetRecSyntax), [bindings, form @ ..]) => {
                        let (form, env) = maybe_await!(parse_let_syntax(
                            m,
                            ctxt,
                            true,
                            bindings,
                            form,
                            env,
                            introduced_scopes
                        ))?;
                        if !form.is_empty() {
                            maybe_await!(splice_in(
                                m,
                                ctxt,
                                permissive,
                                &form,
                                &env,
                                &expanded,
                                defs,
                                exprs,
                                introduced_scopes
                            ))?;
                        }
                        continue;
                    }
                    (Some(Primitive::Import), imports) => {
                        if !permissive && !exprs.is_empty() {
                            return Err(error::unexpected_import(&expanded));
                        }
                        // First pass: parse all import sets and validate against
                        // our import policy before executing any of them.
                        let mut parsed_imports = Vec::new();
                        for import in imports {
                            let import_set = m.enter(|scope| {
                                ImportSet::parse(scope, discard_for(&import.read(scope)))
                            })?;
                            if !ctxt.import_policy.is_allowed(&import_set) {
                                return Err(error::import_not_permitted(
                                    &expanded,
                                    import_set.library_name(),
                                ));
                            }
                            parsed_imports.push(import_set);
                        }
                        // Second pass: execute all imports (all have been validated)
                        for import_set in parsed_imports {
                            maybe_await!(env.import_set(m, import_set))?;
                        }
                        continue;
                    }
                    (Some(Primitive::Define), _) => {
                        if !permissive && !exprs.is_empty() {
                            return Err(error::unexpected_define(&expanded));
                        }
                        true
                    }
                    _ => false,
                }
            } else {
                false
            }
        };

        if is_def {
            defs.push((expanded, env.clone()));
        } else {
            exprs.push((expanded, env.clone()));
        }
    }

    Ok(())
}

#[maybe_async]
fn parse_let_syntax(
    m: &mut Mutator,
    ctxt: &ParseContext,
    recursive: bool,
    bindings: &RootedSyntax,
    exprs: &[RootedSyntax],
    env: &Environment,
    introduced_scopes: &mut Vec<Scope>,
) -> Result<(Vec<RootedSyntax>, Environment), Exception> {
    let new_scope = Scope::new();
    let new_env = env.new_lexical_contour(new_scope);
    let mut body = exprs.to_vec();

    if is_null(m, bindings) {
        return Ok((body, new_env));
    }

    let Some(list) = bindings.as_list(m) else {
        return Err(error::expected_list(bindings));
    };
    let [keyword_bindings @ .., end] = list.as_slice() else {
        return Err(error::expected_list(bindings));
    };

    if !is_null(m, end) {
        return Err(error::expected_list(bindings));
    }

    introduced_scopes.push(new_scope);

    for binding in keyword_bindings {
        if let Some(binding_list) = binding.as_list(m)
            && let [name_syn, expr, end] = binding_list.as_slice()
            && is_null(m, end)
            && let Some(ident) = name_syn.as_ident(m)
        {
            let mut name = ident;
            name.add_scope(new_scope);
            let mut expr = expr.clone();
            if recursive {
                expr.add_scope(m, new_scope);
            }
            let bind = name.new_bind();
            maybe_await!(define_syntax(m, ctxt, bind, expr, &new_env))?;
        } else {
            return Err(error::bad_form(bindings, Some(binding)));
        }
    }

    RootedSyntax::add_scope_all(m, &mut body, new_scope);
    if recursive {
        let disambig_scope = Scope::new();
        introduced_scopes.push(disambig_scope);
        RootedSyntax::add_scope_all(m, &mut body, disambig_scope);
    }

    Ok((body, new_env))
}

#[derive(Debug, Clone, Trace)]
pub struct And {
    pub args: Vec<Expression>,
}

impl And {
    pub fn new(args: Vec<Expression>) -> Self {
        Self { args }
    }
}

impl And {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let mut output = Vec::new();
        for expr in exprs {
            let expr = maybe_await!(Expression::parse(m, ctxt, expr.clone(), env, needs_cell))?;
            output.push(expr);
        }
        Ok(Self::new(output))
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Or {
    pub args: Vec<Expression>,
}

impl Or {
    pub fn new(args: Vec<Expression>) -> Self {
        Self { args }
    }

    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let mut output = Vec::new();
        for expr in exprs {
            let expr = maybe_await!(Expression::parse(m, ctxt, expr.clone(), env, needs_cell))?;
            output.push(expr);
        }
        Ok(Self::new(output))
    }
}

#[derive(Debug, Clone, Trace)]
pub struct Vector {
    pub vals: Vec<RootedValue>,
}

impl Vector {
    fn parse(scope: &GcScope<'_>, exprs: &[RootedSyntax]) -> Self {
        let mut vals = Vec::new();
        for expr in exprs {
            vals.push(Value::datum_from_syntax(scope, &expr.read(scope)).root(scope));
        }
        Self { vals }
    }
}

#[derive(Clone, Trace, Debug)]
pub struct SyntaxCase {
    pub arg: Arc<Expression>,
    pub rules: Vec<SyntaxRule>,
}

impl SyntaxCase {
    #[maybe_async]
    fn parse(
        m: &mut Mutator,
        ctxt: &ParseContext,
        exprs: &[RootedSyntax],
        env: &Environment,
        form: &RootedSyntax,
        needs_cell: &mut HashSet<Local>,
    ) -> Result<Self, Exception> {
        let (arg, keywords, mut rules, ellipsis) = match exprs {
            [arg, custom_ellipsis_syn, keywords_syn, rules @ ..]
                if let Some(custom_ellipsis) = custom_ellipsis_syn.as_ident(m)
                    && let Some(list) = keywords_syn.as_list(m) =>
            {
                let mut keywords = HashSet::default();
                for keyword in &list[..list.len() - 1] {
                    if let Some(ident) = keyword.as_ident(m) {
                        keywords.insert(ident);
                    } else {
                        return Err(error::expected_identifier(form, Some(keyword)));
                    }
                }
                (arg, keywords, rules, custom_ellipsis.sym)
            }
            [arg, custom_ellipsis_syn, empty, rules @ ..]
                if is_null(m, empty)
                    && let Some(custom_ellipsis) = custom_ellipsis_syn.as_ident(m) =>
            {
                (arg, HashSet::default(), rules, custom_ellipsis.sym)
            }
            [arg, keywords_syn, rules @ ..] if let Some(list) = keywords_syn.as_list(m) => {
                let mut keywords = HashSet::default();
                // TODO: ensure keywords_list is proper
                for keyword in &list[..list.len() - 1] {
                    if let Some(ident) = keyword.as_ident(m) {
                        keywords.insert(ident);
                    } else {
                        return Err(error::expected_identifier(form, Some(keyword)));
                    }
                }
                (arg, keywords, rules, Symbol::intern("..."))
            }
            [arg, empty, rules @ ..] if is_null(m, empty) => {
                (arg, HashSet::default(), rules, Symbol::intern("..."))
            }
            _ => return Err(error::bad_form(form, None)),
        };
        let keyword_refs: HashSet<&Identifier> = keywords.iter().collect();
        let mut syntax_rules = Vec::new();
        loop {
            match rules {
                [] => break,
                [rule_syn, tail @ ..] if let Some(list) = rule_syn.as_list(m) => {
                    match list.as_slice() {
                        [pattern, output_expression, end] if is_null(m, end) => {
                            syntax_rules.push(maybe_await!(SyntaxRule::compile(
                                m,
                                ctxt,
                                &keyword_refs,
                                pattern,
                                None,
                                output_expression,
                                env,
                                needs_cell,
                                ellipsis,
                            ))?);
                            rules = tail;
                        }
                        [pattern, fender, output_expression, end] if is_null(m, end) => {
                            syntax_rules.push(maybe_await!(SyntaxRule::compile(
                                m,
                                ctxt,
                                &keyword_refs,
                                pattern,
                                Some(fender),
                                output_expression,
                                env,
                                needs_cell,
                                ellipsis,
                            ))?);
                            rules = tail;
                        }
                        _ => return Err(error::bad_form(form, None)),
                    }
                }
                _ => return Err(error::bad_form(form, None)),
            }
        }
        Ok(SyntaxCase {
            arg: Arc::new(maybe_await!(Expression::parse(
                m,
                ctxt,
                arg.clone(),
                env,
                needs_cell
            ))?),
            rules: syntax_rules,
        })
    }
}
