use clap::Parser;
use parking_lot::Mutex;
use rustyline::{
    Completer, Config, Editor, Helper, Highlighter, Hinter, Validator,
    highlight::MatchingBracketHighlighter,
    history::DefaultHistory,
    validate::{ValidationContext, ValidationResult, Validator},
};
use scheme_rs::{
    env::TopLevelEnvironment,
    exceptions::Exception,
    gc::Mutator,
    ports::{BufferMode, IntoPort, Port, Prompt, ReadFn, RootedPort, Transcoder},
    runtime::Runtime,
    syntax::{Span, Syntax},
};
use scheme_rs_macros::{maybe_async, maybe_await};
use std::{path::Path, process, sync::Arc};

#[derive(Parser, Debug)]
struct Args {
    /// Scheme programs to run
    files: Vec<String>,
    /// Force interactive mode (REPL)
    #[arg(short, long)]
    interactive: bool,
    /// Start scheme-rs language server
    #[arg(long)]
    lsp: bool,
    /// Allow the LSP to run macro expansion while producing diagnostics
    #[arg(long)]
    dangerously_allow_macro_expansion_in_lsp: bool,
}

#[cfg(not(feature = "async"))]
use rustyline::history::FileHistory;

#[derive(Default)]
struct InputValidator;

impl Validator for InputValidator {
    fn validate(&self, ctx: &mut ValidationContext<'_>) -> rustyline::Result<ValidationResult> {
        // The read that waits for the input left its scope.
        let is_valid =
            Syntax::from_text(&mut Runtime::handle().mutator(), ctx.input(), None).is_ok();
        if is_valid {
            Ok(ValidationResult::Valid(None))
        } else {
            Ok(ValidationResult::Incomplete)
        }
    }
}

#[derive(Completer, Helper, Highlighter, Hinter, Validator)]
struct InputHelper {
    #[rustyline(Validator)]
    validator: InputValidator,
    #[rustyline(Highlighter)]
    highlighter: MatchingBracketHighlighter,
}

pub struct TextStoringPrompt {
    #[cfg(not(feature = "async"))]
    prompt: Prompt<InputHelper, FileHistory>,
    #[cfg(feature = "async")]
    prompt: Prompt,
    text: Arc<Mutex<String>>,
}

#[cfg(not(feature = "async"))]
impl IntoPort for TextStoringPrompt {
    fn read_fn() -> Option<ReadFn> {
        let prompt_read_fn = Prompt::<InputHelper, FileHistory>::read_fn().unwrap();
        Some(Box::new(move |any, buff| {
            let this = any.downcast_mut::<Self>().unwrap();
            let written = (prompt_read_fn)(&mut this.prompt, buff)?;
            this.text
                .lock()
                .push_str(str::from_utf8(&buff[..written]).unwrap());
            Ok(written)
        }))
    }
}

#[cfg(feature = "async")]
impl IntoPort for TextStoringPrompt {
    fn read_fn() -> Option<ReadFn> {
        Some(Box::new(move |any, buff| {
            Box::pin(async move {
                let prompt_read_fn = Prompt::read_fn().unwrap();
                let this = any.downcast_mut::<Self>().unwrap();
                let written = (prompt_read_fn)(&mut this.prompt, buff).await?;
                this.text
                    .lock()
                    .push_str(str::from_utf8(&buff[..written]).unwrap());
                Ok(written)
            })
        }))
    }
}

/// scheme-rs entry point
#[maybe_async]
fn entry(runtime: &Runtime) -> Result<(), Exception> {
    let args = Args::parse();

    #[cfg(feature = "lsp")]
    {
        if args.lsp {
            maybe_await!(scheme_rs::lsp::start(scheme_rs::lsp::LspConfig {
                allow_macro_expansion: args.dangerously_allow_macro_expansion_in_lsp,
            }))
            .map_err(|err| Exception::error(err.to_string()))?;
            return Ok(());
        }
    }

    #[cfg(not(feature = "lsp"))]
    {
        if args.lsp {
            return Err(Exception::error(
                "`--lsp` requires building scheme-rs with the `lsp` feature enabled",
            ));
        }
    }

    maybe_await!(run(&mut runtime.mutator(), runtime, &args))
}

#[maybe_async]
fn run(m: &mut Mutator, runtime: &Runtime, args: &Args) -> Result<(), Exception> {
    // Run any programs
    for file in &args.files {
        let path = Path::new(file);
        maybe_await!(runtime.run_program(m, path))?;
    }

    if !args.files.is_empty() && !args.interactive {
        return Ok(());
    }

    let repl = TopLevelEnvironment::new_repl();

    maybe_await!(repl.import(m, "(library (rnrs))")).expect("Failed to import standard library");

    let config = Config::builder()
        .auto_add_history(true)
        .check_cursor_position(true)
        .build();
    let mut editor = match Editor::with_history(config, DefaultHistory::new()) {
        Ok(e) => e,
        Err(err) => {
            return Err(Exception::error(format!(
                "Error creating line editor: {err}"
            )));
        }
    };

    let helper = InputHelper {
        validator: InputValidator,
        highlighter: MatchingBracketHighlighter::new(),
    };

    editor.set_helper(Some(helper));

    let text = Arc::new(Mutex::new(String::new()));

    let prompt = TextStoringPrompt {
        prompt: Prompt::new(editor),
        text: text.clone(),
    };

    let mut span = Span::new("<prompt>");
    let input_port = m.enter(|scope| {
        let port = Port::new(
            scope,
            "<prompt>",
            prompt,
            BufferMode::Block,
            Some(Transcoder::native()),
        );
        RootedPort::new(scope, port)
    });

    let mut n_results = 1;
    loop {
        let sexpr = match maybe_await!(input_port.get_sexpr(m, span)) {
            Ok(Some((sexpr, new_span))) => {
                span = new_span;
                sexpr
            }
            Ok(None) => break,
            Err(err) => {
                return Err(Exception::error(format!(
                    "Error while reading input: {err}"
                )));
            }
        };

        match maybe_await!(repl.eval_sexpr(m, true, sexpr)) {
            Ok(results) => {
                for result in results.into_iter() {
                    println!("${n_results} = {result:?}");
                    n_results += 1;
                }
            }
            Err(exception) => {
                runtime.store_source(span.file.clone(), &text.lock());
                let out = exception.to_string();
                print!("{out}");
            }
        }
    }

    Ok(())
}

#[maybe_async]
#[cfg_attr(feature = "async", tokio::main)]
fn main() {
    let runtime = Runtime::handle();

    if let Err(exception) = maybe_await!(entry(&runtime)) {
        let out = exception.to_string();
        print!("{out}");
        process::exit(1);
    };
}
