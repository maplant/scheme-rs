use lsp_types::{Hover, HoverContents, MarkedString, Position, Range, Uri};
use scheme_rs_macros::{maybe_async, maybe_await};

use crate::{
    HashSet,
    ast::{Definitions, Primitive},
    env::{Environment, Var},
    gc::{GcScope, Mutator},
    proc::Procedure,
    syntax::{Identifier, Syntax, SyntaxKind},
};

use super::{
    LspConfig,
    document::{import_visible_libraries, parse_document, token_range},
    procedure::procedure_info,
};

#[maybe_async]
pub(super) fn hover_for_document(
    m: &mut Mutator,
    config: LspConfig,
    uri: &Uri,
    text: &str,
    position: Position,
) -> Option<Hover> {
    let (form, env) = parse_document(m, uri, text).ok()?;
    maybe_await!(import_visible_libraries(m, &form, &env)).ok()?;
    if config.allow_macro_expansion {
        let _ = maybe_await!(Definitions::parse_lib_body(
            m,
            &form,
            &env,
            &mut HashSet::default()
        ));
    }

    let (ident, range) = m.enter(|scope| identifier_at(&form.read(scope), text, position))?;
    let contents = maybe_await!(hover_contents_for_identifier(m, &ident, &env))?;

    Some(Hover {
        contents: HoverContents::Scalar(MarkedString::String(contents)),
        range: Some(range),
    })
}

#[maybe_async]
fn hover_contents_for_identifier(
    m: &mut Mutator,
    ident: &Identifier,
    env: &Environment,
) -> Option<String> {
    let binding = ident.resolve()?;
    if let Some(primitive) = env.lookup_primitive(binding) {
        return Some(primitive_hover(ident.symbol().to_string(), primitive));
    }
    if maybe_await!(env.lookup_keyword(m, binding))
        .ok()
        .flatten()
        .is_some()
    {
        return Some(format!("{}\n\nsyntax keyword", ident.symbol()));
    }
    if let Some(var) = maybe_await!(env.lookup_var(m, binding)).ok().flatten() {
        return Some(m.enter(|scope| var_hover(scope, var)));
    }
    None
}

fn identifier_at(
    syntax: &Syntax<'_>,
    text: &str,
    position: Position,
) -> Option<(Identifier, Range)> {
    match syntax.kind() {
        SyntaxKind::Identifier { ident, span } => {
            let range = token_range(text, span);
            range_contains_position(&range, position).then(|| (ident.clone(), range))
        }
        SyntaxKind::List { list, .. } => list
            .iter()
            .find_map(|item| identifier_at(item, text, position)),
        SyntaxKind::Vector { vector, .. } => vector
            .iter()
            .find_map(|item| identifier_at(item, text, position)),
        SyntaxKind::Wrapped { .. } => None,
    }
}

fn range_contains_position(range: &Range, position: Position) -> bool {
    (position.line, position.character) >= (range.start.line, range.start.character)
        && (position.line, position.character) < (range.end.line, range.end.character)
}

fn primitive_hover(name: String, primitive: Primitive) -> String {
    let kind = if primitive == Primitive::Undefined {
        "primitive value"
    } else {
        "primitive syntax"
    };
    format!("{name}\n\n{kind}")
}

fn var_hover(scope: &GcScope<'_>, var: Var) -> String {
    match var {
        Var::Local(local) => format!("{local}\n\nlocal variable"),
        Var::Global(global) => {
            let name = global.name.to_string();
            let mut hover = format!("{name}\n\nglobal variable");
            let value = global.read(scope);
            if let Some(procedure) = value.cast::<Procedure>() {
                hover = procedure_hover("global procedure", name, &procedure);
            } else if !value.is_undefined() {
                hover.push_str(&format!("\n\ntype: {}", value.type_name()));
            }
            if global.is_mutable() {
                hover.push_str("\n\nmutable");
            }
            hover
        }
    }
}

fn procedure_hover(kind: &str, fallback_name: String, procedure: &Procedure) -> String {
    let info = procedure_info(fallback_name, procedure);
    let mut hover = format!("{}\n\n{kind}", info.signature);
    if let Some(docs) = info.docs {
        hover.push_str("\n\n");
        hover.push_str(docs.trim());
    }
    hover
}
