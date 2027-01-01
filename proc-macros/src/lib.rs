use std::mem;

use heck::ToKebabCase;
use proc_macro::{self, TokenStream};
use proc_macro2::{Group, Literal, Span, TokenTree};
use quote::{format_ident, quote};
use syn::{
    Attribute, Data, DataEnum, DataStruct, DeriveInput, Error, Expr, ExprClosure, Field, Fields,
    FnArg, GenericParam, Generics, Ident, ItemFn, Lifetime, Lit, LitBool, LitStr, Member, Meta,
    Pat, PatIdent, PatType, Result, ReturnType, Token, Type, TypePath, TypeReference, Visibility,
    braced, bracketed, parenthesized,
    parse::{Parse, ParseStream},
    parse_macro_input, parse_quote,
    punctuated::Punctuated,
    spanned::Spanned,
};

/// The `define` proc macro allows one to register Scheme procedures written in
/// Rust.
///
/// Rust functions registered with `define` must have the following syntax:
/// `async? fn(#[rest_args]? arg: T, ...) -> R`
///
/// # The two forms
///
/// In _scope form_ the whole body is one scope of the garbage collector. The type of
/// an argument is `Value` or any `T: TryFrom<Value>`. A parameter `&GcScope` gives
/// the scope, which is necessary to make values. The function cannot run Scheme code,
/// but it can return an `Application`, which runs after it. With a parameter
/// `&mut Execution` it can also push a continuation.
///
/// A function with a parameter `&mut Mutator` is in _mutator form_. It can run Scheme
/// code with `m.call`, or wait, and it uses `m.enter` to read and make values. The
/// type of an argument or a result is `RootedValue`, a typed root such as
/// `RootedProcedure`, or a plain Rust type. A type with a lifetime is an error. A
/// result `Vec<RootedValue>` gives each rooted value as a value. In Rust, the function
/// that the macro makes is `unsafe`, because it leaves the scope of its caller.
///
/// The parameters `&GcScope`, `&mut Execution` and `&mut Mutator` are not arguments
/// of the Scheme procedure.
///
/// ```rust,ignore
/// #[define(name = "inc", lib = "(example)")]
/// fn inc<'gc>(scope: &GcScope<'gc>, x: Value<'gc>) -> Result<Value<'gc>, Exception> {
///     Ok(Value::new(scope, i64::try_from(x)? + 1))
/// }
///
/// #[define(name = "call-twice", lib = "(example)")]
/// fn call_twice(m: &mut Mutator, f: RootedProcedure) -> Result<Vec<RootedValue>, Exception> {
///     m.call(&f, &[])?;
///     m.call(&f, &[])
/// }
/// ```
///
/// # Arguments and results
///
/// Scheme-rs will throw an exception if a value that is passed to the function does
/// not convert to the type of its argument.
///
/// A parameter of type `Option<T>` is optional and receives `None` when the
/// caller omits it. Optional arguments must come at the end of the argument
/// list.
///
/// A parameter marked `#[rest_args]` receives any remaining arguments as a
/// scheme list. Only one argument may be marked this way.
///
/// The return type `R` may be any type convertible into a `Value`, a tuple
/// of such types to return multiple values, or a `Result` of either.
///
/// Bridge functions can be async if the `async` feature flag is enabled.
///
/// The `define` proc macro takes two arguments: `name` which specifies the
/// scheme procedure name and `lib` which specifies the library to register the
/// procedure to. At time of variable resolution, if the library has no scheme
/// code associated with it, all bridge functions registered to that library
/// will be assumed to be public. More control can be given by associating
/// scheme code with the library, in that case bridge functions will need to be
/// made public by putting them in the `export` spec.
///
/// The `name` argument can be omitted from the definition and the function's
/// name will automatically be converted to kebab case and used as the name.
///
/// # Capturing the environment
///
/// Procedures that capture their environment (known as closures) can be
/// specified by attaching the `#[env]` attribute to arguments. Procedures that
/// have env arguments will not be registered and therefor must not take a `lib`
/// attribute.
///
/// # Known functions
///
/// Compiled code calls a _known_ function directly, which is faster. A function in
/// scope form is known if it has one to three arguments and gives one value or `()`,
/// or a `Result` of these. (`()` is no value, not the empty list.)
///
/// A function is not known if it is `async`, if it has a `&mut Mutator`, a
/// `&mut Execution`, or an argument that is optional, `#[rest_args]` or `#[env]`, or
/// if it returns a tuple or an `Application`.
///
/// A known function that must run Scheme code or wait in some cases only can return
/// `Result<Known<T>, Exception>`: `Known::Done` has the value, and `Known::Slow` an
/// `Application` that gives it.
///
/// ```rust,ignore
/// #[define(name = "length", lib = "(list-length (1))")]
/// pub fn length(arg: List) -> usize {
///     arg.len()
/// }
/// ```
#[proc_macro_attribute]
pub fn define(args: TokenStream, item: TokenStream) -> TokenStream {
    let mut name: Option<LitStr> = None;
    let mut lib: Option<LitStr> = None;
    let bridge_attr_parser = syn::meta::parser(|meta| {
        if meta.path.is_ident("name") {
            name = Some(meta.value()?.parse()?);
            Ok(())
        } else if meta.path.is_ident("lib") {
            lib = Some(meta.value()?.parse()?);
            Ok(())
        } else {
            Err(meta.error("unsupported define property"))
        }
    });

    parse_macro_input!(args with bridge_attr_parser);

    bridge_inner(name, lib, parse_macro_input!(item as ItemFn), false)
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

#[deprecated(since = "0.3.0", note = "use the `define` attribute instead")]
#[proc_macro_attribute]
pub fn bridge(args: TokenStream, item: TokenStream) -> TokenStream {
    define(args, item)
}

#[proc_macro_attribute]
pub fn define_syntax(args: TokenStream, item: TokenStream) -> TokenStream {
    let mut name: Option<LitStr> = None;
    let mut lib: Option<LitStr> = None;
    let bridge_attr_parser = syn::meta::parser(|meta| {
        if meta.path.is_ident("name") {
            name = Some(meta.value()?.parse()?);
            Ok(())
        } else if meta.path.is_ident("lib") {
            lib = Some(meta.value()?.parse()?);
            Ok(())
        } else {
            Err(meta.error("unsupported define_syntax property"))
        }
    });

    parse_macro_input!(args with bridge_attr_parser);

    bridge_inner(name, lib, parse_macro_input!(item as ItemFn), true)
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

fn bridge_inner(
    name: Option<LitStr>,
    lib: Option<LitStr>,
    mut bridge: ItemFn,
    is_keyword: bool,
) -> Result<proc_macro2::TokenStream> {
    let docs = doc_string(&bridge.attrs);

    let default_name = bridge.sig.ident.to_string().to_kebab_case();
    let wrapper_name = mem::replace(
        &mut bridge.sig.ident,
        Ident::new("__inner__", Span::call_site()),
    );
    const MAX_DIRECT_ARGS: usize = 4;

    let mut arg_names = Vec::new();
    let mut bindings = Vec::new();
    let mut args = Vec::new();
    let mut has_execution = false;
    let mut env_var_idx = 0usize;
    let mut is_variadic = false;
    let mut num_args = 0usize;
    let mut num_required = 0usize;
    let mut num_optional = 0usize;

    let in_mutator_form = check_form(&bridge)?;
    let is_async = bridge.sig.asyncness.is_some();
    let use_unscoped = in_mutator_form || is_async;
    let convert_arg = |expr| convert_arg(expr, use_unscoped, is_async);
    let wrap_return = |expr| {
        if is_async {
            quote!(::scheme_rs::proc::AsyncStep::Sync(#expr))
        } else {
            expr
        }
    };

    let num_inputs = bridge
        .sig
        .inputs
        .iter()
        .filter(|arg| !matches!(arg, FnArg::Typed(arg) if is_scope(&arg.ty) || is_mutator(&arg.ty)))
        .count();
    if is_keyword && num_inputs != 1 {
        return Err(Error::new(
            bridge.sig.inputs.span(),
            "define_syntax transformers must take one argument",
        ));
    }

    for arg in bridge.sig.inputs.iter_mut() {
        let FnArg::Typed(arg) = arg else {
            return Err(Error::new(arg.span(), "methods cannot be bridge functions"));
        };

        let mut is_env_var = false;
        let mut is_rest_args = false;
        let is_optional = is_option(&arg.ty);

        arg.attrs.retain(|attr| {
            if attr.path().is_ident("env") && !is_env_var && !is_rest_args {
                is_env_var = true;
                false
            } else if attr.path().is_ident("rest_args")
                && !is_env_var
                && !is_rest_args
                && !is_variadic
            {
                is_rest_args = true;
                is_variadic = true;
                false
            } else {
                true
            }
        });

        if is_env_var {
            if is_optional {
                return Err(Error::new(
                    arg.span(),
                    "env and #[rest_args] arguments cannot have type Option<T>",
                ));
            }
            let env_idx = env_var_idx;
            env_var_idx += 1;
            args.push(convert_arg(if use_unscoped {
                quote!(env[#env_idx])
            } else {
                quote!((&env[#env_idx]))
            }));
            continue;
        }

        if is_mutator(&arg.ty) {
            args.push(quote!(()));
            continue;
        }

        if is_execution(&arg.ty) {
            if has_execution {
                return Err(Error::new(
                    arg.span(),
                    "cannot have multiple Execution arguments",
                ));
            }

            has_execution = true;
            args.push(quote!(&mut *exec));
            continue;
        }

        if is_scope(&arg.ty) {
            args.push(quote!(scope));
            continue;
        }

        if is_variadic && !is_rest_args {
            return Err(Error::new(
                arg.span(),
                "regular arguments must come before the #[rest_args] argument",
            ));
        }

        if is_optional && is_rest_args {
            return Err(Error::new(
                arg.span(),
                "env and #[rest_args] arguments cannot have type Option<T>",
            ));
        }

        if num_optional > 0 && !is_optional && !is_rest_args {
            return Err(Error::new(
                arg.span(),
                "required arguments must come before optional (Option<T>) arguments",
            ));
        }

        arg_names.push(
            if let PatType { pat, .. } = arg
                && let Pat::Ident(PatIdent { ident, .. }) = pat.as_ref()
            {
                ident.to_string()
            } else {
                format!("arg{num_args}")
            },
        );

        if is_rest_args {
            let conses = (num_args..MAX_DIRECT_ARGS).rev().map(|i| {
                let slot = format_ident!("arg{}", i + 1);
                quote! {
                    if !#slot.is_undefined() {
                        rest_args = ::scheme_rs::value::Value::from(
                            ::scheme_rs::lists::Pair::immutable(scope, #slot, rest_args),
                        );
                    }
                }
            });

            bindings.push(quote! {
                #[allow(unused_mut)]
                let mut rest_args = rest;
                #(#conses)*
            });
            args.push(convert_arg(quote!(rest_args)));
            continue;
        }

        let idx = num_args;
        num_args += 1;
        let slot = format_ident!("arg{}", idx + 1);

        if is_optional {
            num_optional += 1;
            if idx >= MAX_DIRECT_ARGS {
                bindings.push(quote! {
                    let (#slot, rest): (::scheme_rs::value::Value, ::scheme_rs::value::Value) =
                        if let Some(pair) = rest.cast::<::scheme_rs::lists::Pair>() {
                            pair.into()
                        } else {
                            (::scheme_rs::value::Value::undefined(), rest)
                        };
                });
            }
            let converted = convert_arg(quote!(#slot));
            args.push(quote! {
                if #slot.is_undefined() {
                    None
                } else {
                    Some(#converted)
                }
            });
            continue;
        }

        num_required += 1;

        let err_ret = wrap_return(quote! {
            ::scheme_rs::exceptions::raise(
                ::scheme_rs::exceptions::Exception::wrong_num_of_args(
                    NUM_REQUIRED, #idx,
                ),
                exec,
            )
        });
        if idx < MAX_DIRECT_ARGS {
            bindings.push(quote! {
                if #slot.is_undefined() {
                    return #err_ret;
                }
            });
        } else {
            bindings.push(quote! {
                let (#slot, rest): (::scheme_rs::value::Value, ::scheme_rs::value::Value) =
                    if let Some(pair) = rest.cast::<::scheme_rs::lists::Pair>() {
                        pair.into()
                    } else {
                        return #err_ret;
                    };
            });
        }
        args.push(convert_arg(quote!(#slot)));
    }

    let visibility = bridge.vis.clone();

    if name.is_some() && env_var_idx > 0 {
        return Err(Error::new(
            Span::call_site(),
            "name attribute is not allowed with env arguments",
        ));
    }

    if lib.is_none() && env_var_idx == 0 {
        return Err(Error::new(Span::call_site(), "lib attribute is required"));
    }

    if lib.is_some() && env_var_idx > 0 {
        return Err(Error::new(
            Span::call_site(),
            "lib attribute is not allowed with env arguments",
        ));
    }

    if !is_variadic {
        let no_extra = if num_args >= MAX_DIRECT_ARGS {
            let err = too_many_args_error(
                num_optional > 0,
                quote!(NUM_ARGS + ::scheme_rs::lists::iter(&rest).count()),
            );
            let err_ret = wrap_return(quote!(::scheme_rs::exceptions::raise(#err, exec)));

            quote! {
                if !rest.is_null() {
                    return #err_ret;
                }
            }
        } else {
            let next = format_ident!("arg{}", num_args + 1);
            let defined = (num_args..MAX_DIRECT_ARGS).map(|i| {
                let slot = format_ident!("arg{}", i + 1);
                quote!((!#slot.is_undefined()) as usize)
            });
            let err = too_many_args_error(
                num_optional > 0,
                quote!(NUM_ARGS #( + #defined )* + ::scheme_rs::lists::iter(&rest).count()),
            );
            let err_ret = wrap_return(quote!(::scheme_rs::exceptions::raise(#err, exec)));

            quote! {
                if !#next.is_undefined() {
                    return #err_ret;
                }
            }
        };
        bindings.push(no_extra);
    }

    let reg_variadic = is_variadic || num_optional > 0;

    if bridge.sig.asyncness.is_none()
        && !is_variadic
        && num_optional == 0
        && (1..=3).contains(&num_args)
        // TODO: we will eventually allow known functions to take the execution
        && !has_execution
        // The JIT code that calls a known function has values in its frame.
        && !in_mutator_form
        && env_var_idx == 0
        && let Some(ret_type) = is_return_type_known(&bridge.sig.output)
    {
        let known_args = bridge
            .sig
            .inputs
            .iter()
            .enumerate()
            .map(|(i, arg)| {
                let FnArg::Typed(PatType { pat, ty, .. }) = arg else {
                    unreachable!("methods are rejected above");
                };
                if is_scope(ty) {
                    None
                } else if let Pat::Ident(PatIdent { ident, .. }) = pat.as_ref() {
                    Some(ident.clone())
                } else {
                    Some(format_ident!("arg{i}"))
                }
            })
            .collect();
        let registration = BridgeRegistration {
            name: name.unwrap_or_else(|| LitStr::new(&default_name, Span::call_site())),
            lib: lib.unwrap(),
            is_keyword,
            arg_names: &arg_names,
            variadic: false,
            docs: &docs,
        };

        return Ok(codegen_known_bridge(KnownBridge {
            bridge: &bridge,
            ret_type,
            visibility,
            wrapper_name,
            known_args,
            sync_bindings: &bindings,
            sync_args: &args,
            registration,
            num_args,
        }));
    }

    let call_inner = if in_mutator_form && !is_async {
        let slots: Vec<_> = bridge
            .sig
            .inputs
            .iter()
            .enumerate()
            .map(|(i, arg)| match arg {
                FnArg::Typed(arg) if is_mutator(&arg.ty) => format_ident!("mutator"),
                _ => format_ident!("inner{i}"),
            })
            .collect();

        quote! {{
            #(let #slots = #args;)*
            unsafe { scope.outside(&*exec, |mutator| __inner__(#(#slots,)*)) }
        }}
    } else {
        quote!(__inner__(#(#args,)*))
    };

    let unsafety = if in_mutator_form && !is_async {
        quote!(unsafe)
    } else {
        quote!()
    };

    let func = if is_async {
        let mut_param = if in_mutator_form {
            format_ident!("mutator")
        } else {
            format_ident!("_mutator")
        };
        let mut slot_defs = Vec::new();
        let mut call_slots = Vec::new();
        for (i, (arg, expr)) in bridge.sig.inputs.iter().zip(args.iter()).enumerate() {
            if let FnArg::Typed(arg) = arg
                && is_mutator(&arg.ty)
            {
                call_slots.push(quote!(mutator));
            } else {
                let ident = format_ident!("inner{i}");
                slot_defs.push(quote!(let #ident = #expr;));
                call_slots.push(quote!(#ident));
            }
        }

        quote! {
            #[allow(unreachable_code)]
            #visibility fn #wrapper_name<'gc>(
                proc: ::scheme_rs::proc::Procedure<'gc>,
                arg1: ::scheme_rs::value::Value<'gc>,
                arg2: ::scheme_rs::value::Value<'gc>,
                arg3: ::scheme_rs::value::Value<'gc>,
                arg4: ::scheme_rs::value::Value<'gc>,
                rest: ::scheme_rs::value::Value<'gc>,
                exec: &mut ::scheme_rs::proc::Execution<'gc>,
            ) -> ::scheme_rs::proc::AsyncStep<'gc> {
                use ::scheme_rs::proc::IntoApplication;

                #bridge

                #[allow(unused)]
                const NUM_ARGS: usize = #num_args;
                #[allow(unused)]
                const NUM_REQUIRED: usize = #num_required;
                #[allow(unused)]
                let env: &[::scheme_rs::value::Value] = proc.env();
                #[allow(unused)]
                let scope = &exec.scope();
                #(#bindings)*
                #(#slot_defs)*

                ::scheme_rs::proc::AsyncStep::Pending(Box::new(
                    move |#mut_param: &mut ::scheme_rs::gc::Mutator| {
                        Box::pin(async move {
                            ::scheme_rs::proc::async_resume(__inner__(#(#call_slots,)*).await)
                        })
                    },
                ))
            }
        }
    } else {
        quote! {
            #[allow(unreachable_code)]
            #visibility #unsafety extern "C" fn #wrapper_name<'gc>(
                proc: ::scheme_rs::proc::Procedure<'gc>,
                arg1: ::scheme_rs::value::Value<'gc>,
                arg2: ::scheme_rs::value::Value<'gc>,
                arg3: ::scheme_rs::value::Value<'gc>,
                arg4: ::scheme_rs::value::Value<'gc>,
                rest: ::scheme_rs::value::Value<'gc>,
                exec: &mut ::scheme_rs::proc::Execution<'gc>,
            ) -> ::scheme_rs::proc::Application<'gc> {
                use ::scheme_rs::proc::IntoApplication;

                #bridge

                #[allow(unused)]
                let env: &[::scheme_rs::value::Value] = proc.env();
                #[allow(unused)]
                let scope = &exec.scope();

                #[allow(unused)]
                const NUM_ARGS: usize = #num_args;
                #[allow(unused)]
                const NUM_REQUIRED: usize = #num_required;
                #(#bindings)*

                #call_inner.into_application(exec)
            }
        }
    };

    let registration = if let Some(lib) = lib {
        let reg = BridgeRegistration {
            name: name.unwrap_or_else(|| LitStr::new(&default_name, Span::call_site())),
            lib,
            is_keyword,
            arg_names: &arg_names,
            variadic: reg_variadic,
            docs: &docs,
        };
        let bridge_ty = if bridge.sig.asyncness.is_some() {
            quote!(Async)
        } else {
            quote!(Sync)
        };

        submit_bridge(
            &reg,
            quote!(::scheme_rs::registry::Bridge::#bridge_ty(#wrapper_name)),
        )
    } else {
        quote!()
    };

    Ok(quote! {
        #func
        #registration
    })
}

fn convert_arg(
    expr: proc_macro2::TokenStream,
    use_unscoped: bool,
    is_async: bool,
) -> proc_macro2::TokenStream {
    let converted = if use_unscoped {
        quote!(::scheme_rs::gc::Unscoped::from_value(scope, #expr))
    } else {
        quote!(#expr.try_into())
    };
    let err_ret = if is_async {
        quote!(::scheme_rs::proc::AsyncStep::Sync(
            ::scheme_rs::exceptions::raise(err, exec)
        ))
    } else {
        quote!(::scheme_rs::exceptions::raise(err, exec))
    };

    quote! {
        match #converted {
            Ok(ok) => ok,
            Err(err) => {
                return #err_ret;
            }
        }
    }
}

fn too_many_args_error(
    has_optional: bool,
    provided: proc_macro2::TokenStream,
) -> proc_macro2::TokenStream {
    if has_optional {
        quote! {
            ::scheme_rs::exceptions::Exception::wrong_num_of_var_args(
                NUM_REQUIRED..NUM_ARGS,
                #provided,
            )
        }
    } else {
        quote! {
            ::scheme_rs::exceptions::Exception::wrong_num_of_args(
                NUM_ARGS,
                #provided,
            )
        }
    }
}

#[derive(Clone)]
struct KnownReturnType {
    is_unit: bool,
    is_result: bool,
    /// `Known<'gc, T>`.
    can_be_slow: bool,
}

fn is_return_type_known(ret_type: &ReturnType) -> Option<KnownReturnType> {
    let ty = match ret_type {
        ReturnType::Default => {
            return Some(KnownReturnType {
                is_unit: true,
                is_result: false,
                can_be_slow: false,
            });
        }
        ReturnType::Type(_, ty) => ty.as_ref(),
    };

    // Result<T, _> is known if T is not multiple return values
    if let Type::Path(TypePath { path, .. }) = ty
        && let Some(last) = path.segments.last()
        && last.ident == "Result"
    {
        if let syn::PathArguments::AngleBracketed(args) = &last.arguments
            && args.args.len() == 2
            && let Some(syn::GenericArgument::Type(ok_ty)) = args.args.first()
            && !is_multiple_return_values(ok_ty)
            && !is_application(ok_ty)
        {
            let slow = known_type(ok_ty);
            Some(KnownReturnType {
                is_unit: is_unit(slow.unwrap_or(ok_ty)),
                is_result: true,
                can_be_slow: slow.is_some(),
            })
        } else {
            None
        }
    } else if is_multiple_return_values(ty) || is_application(ty) {
        // Non-result is known if it is not multiple return values or an
        // application
        None
    } else {
        Some(KnownReturnType {
            is_unit: is_unit(ty),
            is_result: false,
            can_be_slow: false,
        })
    }
}

/// The `T` of `Known<'gc, T>`.
fn known_type(ty: &Type) -> Option<&Type> {
    let Type::Path(TypePath { path, .. }) = ty else {
        return None;
    };
    let last = path.segments.last().filter(|last| last.ident == "Known")?;
    let syn::PathArguments::AngleBracketed(args) = &last.arguments else {
        return None;
    };
    args.args.iter().find_map(|arg| match arg {
        syn::GenericArgument::Type(ty) => Some(ty),
        _ => None,
    })
}

fn is_multiple_return_values(ty: &Type) -> bool {
    matches!(ty, Type::Tuple(t) if !t.elems.is_empty())
}

fn is_unit(ty: &Type) -> bool {
    matches!(ty, Type::Tuple(t) if t.elems.is_empty())
}

fn is_option(ty: &Type) -> bool {
    if let Type::Path(TypePath {
        qself: None, path, ..
    }) = ty
        && let Some(last) = path.segments.last()
    {
        last.ident == "Option"
    } else {
        false
    }
}

fn is_application(ty: &Type) -> bool {
    if let Type::Path(TypePath {
        qself: None, path, ..
    }) = ty
        && let Some(last) = path.segments.last()
    {
        last.ident == "Application"
    } else {
        false
    }
}

fn is_execution(ty: &Type) -> bool {
    is_mut_reference_to(ty, "Execution")
}

fn is_mutator(ty: &Type) -> bool {
    is_mut_reference_to(ty, "Mutator")
}

fn is_mut_reference_to(ty: &Type, name: &str) -> bool {
    if let Type::Reference(TypeReference {
        mutability: Some(_),
        elem,
        ..
    }) = ty
        && let Type::Path(TypePath { path, .. }) = elem.as_ref()
    {
        path.segments.last().is_some_and(|s| s.ident == name)
    } else {
        false
    }
}

/// Whether the bridge has a `&mut Mutator`. Such a bridge, and an async one, runs
/// while a pause can occur, so its types cannot belong to a scope.
fn check_form(bridge: &ItemFn) -> Result<bool> {
    let mut types: Vec<&Type> = bridge
        .sig
        .inputs
        .iter()
        .filter_map(|arg| match arg {
            FnArg::Typed(arg) => Some(arg.ty.as_ref()),
            FnArg::Receiver(_) => None,
        })
        .collect();
    let mutator = types.iter().position(|ty| is_mutator(ty));
    let form = if mutator.is_some() {
        "a bridge with a `&mut Mutator`"
    } else if bridge.sig.asyncness.is_some() {
        "an async bridge"
    } else {
        return Ok(false);
    };

    if let Some(mutator) = mutator {
        types.remove(mutator);
    }
    if let ReturnType::Type(_, ty) = &bridge.sig.output {
        types.push(ty);
    }

    for ty in types {
        if is_scope(ty) || is_execution(ty) || is_mutator(ty) || has_lifetime(quote!(#ty)) {
            return Err(Error::new_spanned(
                ty,
                format!(
                    "{form} runs outside of a scope: use a rooted value or a plain Rust type instead"
                ),
            ));
        }
    }

    Ok(mutator.is_some())
}

/// Whether the type names a lifetime other than `'static`.
fn has_lifetime(ty: proc_macro2::TokenStream) -> bool {
    let mut after_quote = false;

    ty.into_iter().any(|token| match token {
        TokenTree::Ident(ident) => mem::take(&mut after_quote) && ident != "static",
        TokenTree::Group(group) => has_lifetime(group.stream()),
        TokenTree::Punct(punct) => {
            after_quote = punct.as_char() == '\'';
            false
        }
        TokenTree::Literal(_) => false,
    })
}

fn is_scope(ty: &Type) -> bool {
    if let Type::Reference(TypeReference {
        mutability: None,
        elem,
        ..
    }) = ty
        && let Type::Path(TypePath { path, .. }) = elem.as_ref()
    {
        path.segments.last().is_some_and(|s| s.ident == "GcScope")
    } else {
        false
    }
}

struct BridgeRegistration<'a> {
    name: LitStr,
    lib: LitStr,
    is_keyword: bool,
    arg_names: &'a [String],
    variadic: bool,
    docs: &'a str,
}

fn submit_bridge(
    reg: &BridgeRegistration<'_>,
    bridge: proc_macro2::TokenStream,
) -> proc_macro2::TokenStream {
    let BridgeRegistration {
        name,
        lib,
        is_keyword,
        arg_names,
        variadic,
        docs,
    } = reg;

    quote! {
        ::scheme_rs::registry::inventory::submit! {
            ::scheme_rs::registry::BridgeFn::new(
                #name,
                #lib,
                #bridge,
                #is_keyword,
                ::scheme_rs::registry::BridgeFnDebugInfo::new(
                    ::std::file!(),
                    ::std::line!(),
                    ::std::column!(),
                    0,
                    &[ #( #arg_names, )* ],
                    #variadic,
                    #docs,
                )
            )
        }
    }
}

struct KnownBridge<'a> {
    bridge: &'a ItemFn,
    ret_type: KnownReturnType,
    visibility: Visibility,
    wrapper_name: Ident,
    /// `None` marks the `&GcScope` parameter.
    known_args: Vec<Option<Ident>>,
    sync_bindings: &'a [proc_macro2::TokenStream],
    sync_args: &'a [proc_macro2::TokenStream],
    registration: BridgeRegistration<'a>,
    num_args: usize,
}

fn codegen_known_bridge(spec: KnownBridge<'_>) -> proc_macro2::TokenStream {
    let KnownBridge {
        bridge,
        ret_type,
        visibility,
        wrapper_name,
        known_args,
        sync_bindings,
        sync_args,
        registration,
        num_args,
    } = spec;

    let converted = known_args.iter().map(|arg| match arg {
        Some(arg) => quote! {
            match #arg.try_into() {
                Ok(val) => val,
                Err(err) => {
                    *error = ::scheme_rs::value::Value::new(scope, err);
                    return ::scheme_rs::value::Value::undefined();
                }
            }
        },
        None => quote!(scope),
    });
    let args: Vec<_> = known_args.iter().flatten().collect();
    let call_inner = quote!(__inner__(#( #converted, )*));
    let call_inner = if ret_type.is_result {
        quote!(
            let res = match #call_inner {
                Ok(res) => res,
                Err(err) => {
                    *error = ::scheme_rs::value::Value::new(scope, err);
                    return ::scheme_rs::value::Value::undefined();
                }
            };
        )
    } else {
        quote!(let res = #call_inner;)
    };
    let call_inner = if ret_type.can_be_slow {
        quote!(
            #call_inner
            let res = match res {
                ::scheme_rs::proc::Known::Done(res) => res,
                ::scheme_rs::proc::Known::Slow(app) => return exec.request(app),
            };
        )
    } else {
        call_inner
    };

    let known_type = format_ident!("Known{}x{}", args.len(), !ret_type.is_unit as usize);
    let return_value = if ret_type.is_unit {
        quote!({
            let () = res;
            ::scheme_rs::value::Value::null()
        })
    } else {
        quote!(::scheme_rs::value::Value::new(scope, res))
    };

    let known_fn = quote! {
        #[allow(unreachable_code, clippy::needless_question_mark)]
        #visibility extern "C" fn #wrapper_name<'gc>(
            #( #args: ::scheme_rs::value::Value<'gc>, )*
            error: &mut ::scheme_rs::value::Value<'gc>,
            exec: &mut ::scheme_rs::proc::Execution<'gc>,
        ) -> ::scheme_rs::value::Value<'gc> {
            #bridge

            #[allow(unused)]
            let scope = &exec.scope();
            #call_inner
            #return_value
        }
    };
    let known_reg = submit_bridge(
        &registration,
        quote!(::scheme_rs::registry::Bridge::Known(::scheme_rs::proc::KnownFunc::#known_type(
            #wrapper_name
        ))),
    );

    if !ret_type.can_be_slow {
        return quote! {
            #known_fn
            #known_reg
        };
    }

    let sync_call = quote!(__inner__(#( #sync_args, )*));
    let sync_call = if ret_type.is_result {
        quote! {
            let res = match #sync_call {
                Ok(res) => res,
                Err(err) => return ::scheme_rs::exceptions::raise(err, exec),
            };
        }
    } else {
        quote!(let res = #sync_call;)
    };
    let sync_return = if ret_type.is_unit {
        quote!({
            let () = res;
            exec.call_cont([])
        })
    } else {
        quote!(exec.call_cont([::scheme_rs::value::Value::new(scope, res)]))
    };

    let sync_fallback_fn = quote! {
        #[allow(unreachable_code, clippy::needless_question_mark)]
        #visibility extern "C" fn #wrapper_name<'gc>(
            _proc: ::scheme_rs::proc::Procedure<'gc>,
            arg1: ::scheme_rs::value::Value<'gc>,
            arg2: ::scheme_rs::value::Value<'gc>,
            arg3: ::scheme_rs::value::Value<'gc>,
            arg4: ::scheme_rs::value::Value<'gc>,
            rest: ::scheme_rs::value::Value<'gc>,
            exec: &mut ::scheme_rs::proc::Execution<'gc>,
        ) -> ::scheme_rs::proc::Application<'gc> {
            #bridge

            #[allow(unused)]
            let scope = &exec.scope();
            #[allow(unused)]
            const NUM_ARGS: usize = #num_args;
            #[allow(unused)]
            const NUM_REQUIRED: usize = #num_args;
            #(#sync_bindings)*
            #sync_call
            match res {
                ::scheme_rs::proc::Known::Done(res) => #sync_return,
                ::scheme_rs::proc::Known::Slow(app) => app,
            }
        }
    };
    let sync_fallback_reg = submit_bridge(
        &registration,
        quote!(::scheme_rs::registry::Bridge::Sync(#wrapper_name)),
    );

    quote! {
        #[cfg(not(feature = "async"))]
        #known_fn

        #[cfg(feature = "async")]
        #sync_fallback_fn

        #[cfg(not(feature = "async"))]
        #known_reg

        #[cfg(feature = "async")]
        #sync_fallback_reg
    }
}

fn doc_string(attrs: &[Attribute]) -> String {
    attrs
        .iter()
        .filter_map(|attr| {
            if !attr.path().is_ident("doc") {
                return None;
            }
            let Meta::NameValue(name_value) = &attr.meta else {
                return None;
            };
            let Expr::Lit(expr_lit) = &name_value.value else {
                return None;
            };
            let Lit::Str(lit) = &expr_lit.lit else {
                return None;
            };
            Some(lit.value().trim_start().to_string())
        })
        .collect::<Vec<_>>()
        .join("\n")
}

#[proc_macro_derive(Embeddable, attributes(scheme, immutable, mutable, parent))]
pub fn derive_embeddable(input: TokenStream) -> TokenStream {
    derive_embeddable_inner(parse_macro_input!(input))
        .unwrap_or_else(Error::into_compile_error)
        .into()
}

fn derive_embeddable_inner(input: DeriveInput) -> Result<proc_macro2::TokenStream> {
    // The lifetime of the values that the type holds.
    let gc = match input.generics.params.iter().collect::<Vec<_>>()[..] {
        [] => None,
        [GenericParam::Lifetime(param)] => Some(param.lifetime.clone()),
        _ => {
            return Err(Error::new(
                input.generics.span(),
                "generics other than one lifetime are currently not supported",
            ));
        }
    };

    let ident = &input.ident;
    let (ty, scoped) = match &gc {
        Some(gc) => (quote!(#ident<'static>), quote!(#ident<#gc>)),
        None => (quote!(#ident), quote!(Self)),
    };
    let gc = gc.unwrap_or_else(|| parse_quote!('gc));

    let options = EmbeddableOptions::parse(&input.attrs)?;

    let default_name = input.ident.to_string().to_kebab_case();

    let name = options
        .name
        .unwrap_or_else(|| LitStr::new(&default_name, Span::call_site()));

    let automatic_defns = if let Some(lib) = &options.lib
        && let Some(constructor) = &options.constructor
    {
        let predicate_name = options
            .predicate_name
            .unwrap_or_else(|| LitStr::new(&format!("{}?", name.value()), Span::call_site()));

        let constructor_name = options
            .constructor_name
            .unwrap_or_else(|| LitStr::new(&format!("make-{}", name.value()), Span::call_site()));

        let constructor_args = constructor
            .inputs
            .iter()
            .map(|pat| match pat {
                Pat::Ident(PatIdent { ident, .. }) => Ok(ident),
                Pat::Type(PatType { pat, .. })
                    if let Pat::Ident(PatIdent { ident, .. }) = pat.as_ref() =>
                {
                    Ok(ident)
                }
                _ => Err(Error::new(pat.span(), "expected ident")),
            })
            .collect::<Result<Vec<_>>>()?;

        quote! {
            #[::scheme_rs::registry::define(name = #predicate_name, lib = #lib)]
            pub fn predicate_fn(val: ::scheme_rs::value::Value) -> bool {
                val.is_a::<::scheme_rs::records::Embedded<#ty>>()
            }

            #[::scheme_rs::registry::define(name = #constructor_name, lib = #lib)]
            pub fn constructor_fn<#gc>(
                #( #constructor_args: ::scheme_rs::value::Value<#gc>, )*
                scope: &::scheme_rs::gc::GcScope<#gc>,
            ) -> ::scheme_rs::Result<::scheme_rs::records::Embedded<#gc, #ty>> {
                let constructor: fn(
                    #( #constructor_args: ::scheme_rs::value::Value<#gc>, )*
                ) -> ::scheme_rs::Result<<#ty as ::scheme_rs::records::Embeddable>::Scoped<#gc>> = #constructor;
                (constructor)(#(#constructor_args,)*)
                    .map(|embedded| ::scheme_rs::records::Embedded::new(scope, embedded))
            }

            #[::scheme_rs::registry::define_syntax(name = #name, lib = #lib)]
            pub fn record<'gc>(
                input: ::scheme_rs::syntax::Syntax<'gc>,
                scope: &::scheme_rs::gc::GcScope<'gc>,
            ) -> ::scheme_rs::Result<::scheme_rs::syntax::Syntax<'gc>> {
                match input.as_list() {
                    Some([_, kw, end])
                        if end.is_null()
                            && kw.as_ident().is_some_and(|ident| ident == "rtd") =>
                    {
                        Ok(::scheme_rs::syntax::Syntax::wrap(scope, this_rtd(scope).into(), input.span()))
                    }
                    Some([_, kw, end])
                        if end.is_null()
                            && kw.as_ident().is_some_and(|ident| ident == "rcd") =>
                    {
                        Ok(::scheme_rs::syntax::Syntax::wrap(
                            scope,
                            ::scheme_rs::records::make_default_record_constructor_descriptor(scope, this_rtd(scope)).into(),
                            input.span(),
                        ))
                    }
                    _ => Err(::scheme_rs::exceptions::Exception::syntax(input.root(scope), None)),
                }
            }
        }
    } else {
        quote!()
    };

    let opaque = options.opaque.map(|opaque| quote!(opaque: #opaque,));
    let sealed = options.sealed.map(|sealed| quote!(sealed: #sealed,));
    let uid = options.uid.map(|uid| quote!(uid: #uid,));
    let constructor = options.constructor.map(|mut constructor| {
        constructor.inputs.insert(0, parse_quote!(_));
        quote!(constructor: #constructor,)
    });
    let lib = options.lib.map(|lib| quote!(lib: #lib,));

    // Obtain all of the fields
    let fields = match input.data {
        Data::Struct(strct) => strct
            .fields
            .iter()
            .filter(|field| field.ident.is_some())
            .map(|field| {
                let options = EmbeddableFieldOptions::parse(&field.attrs)?;
                Ok(EmbeddableFields {
                    ident: field.ident.clone().ok_or_else(|| {
                        Error::new(field.span(), "tuple structs are currently not supported")
                    })?,
                    ty: field.ty.clone(),
                    options,
                })
            })
            .collect::<Result<_>>()?,
        // TODO: check for attributes in enums
        _ => Vec::new(),
    };

    struct Parent {
        ident: Ident,
        ty: Type,
    }

    let mut parent = None;

    // Check for a parent and construct the fields decl
    let mut k = 0usize;
    let mut field_decls = Vec::new();
    let mut field_getters = Vec::new();
    let mut field_setters = Vec::new();
    for field in &fields {
        if field.options.parent {
            if !matches!(field.options.field_ty, FieldType::Ignore) {
                return Err(Error::new(
                    field.ident.span(),
                    "cannot be both a field and a parent",
                ));
            }
            if parent.is_some() {
                return Err(Error::new(
                    field.ident.span(),
                    "cannot have multiple parents",
                ));
            }
            parent = Some(Parent {
                ident: field.ident.clone(),
                ty: field.ty.clone(),
            });
        } else {
            let field_name = field
                .options
                .name
                .as_ref()
                .map_or_else(|| field.ident.to_string().to_kebab_case(), LitStr::value);
            match field.options.field_ty {
                FieldType::Mutable => field_decls.push(quote!(mutable(#field_name))),
                FieldType::Immutable => field_decls.push(quote!(immutable(#field_name))),
                _ => (),
            }
            let ident = &field.ident;
            let ty = &field.ty;
            if matches!(field.options.field_ty, FieldType::Mutable) {
                field_setters.push(quote!(
                    #k => <#ty as ::scheme_rs::records::SetField<#gc>>::set(&this.#ident, scope, new_value)
                ));
            }
            if !matches!(field.options.field_ty, FieldType::Ignore) {
                field_getters.push(quote!(
                    #k => Ok(<#ty as ::scheme_rs::records::GetField<#gc>>::get(&this.#ident, scope))
                ));
                k += 1;
            }
        }
    }

    let parent_ty = parent.as_ref().map(|parent| {
        let ty = &parent.ty;
        let ty = with_lifetime(quote!(#ty), "static");
        quote!(parent: #ty,)
    });
    let parent = parent.as_ref().map(|parent| {
        let Parent { ident, ty } = parent;
        let ty = with_lifetime(quote!(#ty), "static");
        let borrow = Lifetime::new(&format!("'{}_borrow", gc.ident), gc.span());
        quote! {
            fn parent<#gc, #borrow>(
                this: &#borrow Self::Scoped<#gc>
            ) -> Option<::scheme_rs::records::EmbeddedRef<#gc, #borrow>> {
                Some(::scheme_rs::records::EmbeddedRef::new::<#ty>(&this.#ident))
            }
        }
    });

    let fmt = match options.fmt {
        Some(fmt) => quote! {
            fn fmt<#gc>(
                this: &Self::Scoped<#gc>,
                record: &::scheme_rs::records::Record<#gc>,
                f: &mut ::scheme_rs::fmt::Formatter<#gc, '_>
            ) -> ::std::fmt::Result {
                (#fmt)(this, record, f)
            }
        },
        None => quote! {
            fn fmt<#gc>(
                this: &Self::Scoped<#gc>,
                record: &::scheme_rs::records::Record<#gc>,
                f: &mut ::scheme_rs::fmt::Formatter<#gc, '_>
            ) -> ::std::fmt::Result {
                let scope = f.scope();
                let mut fmt_record = f.fmt_record(record.rtd().name);

                for (name, field) in record.iter_all_fields(&scope) {
                    fmt_record.entry(name, &field)?;
                }

                fmt_record.finish()
            }
        },
    };

    let eq = options.eq.map(|eq| {
        quote! {
            fn eq<#gc>(this: &Self::Scoped<#gc>, rhs: &::scheme_rs::records::Record<#gc>) -> bool {
                (#eq)(this, rhs)
            }
        }
    });
    let eqv = options.eqv.map(|eqv| {
        quote! {
            fn eqv<#gc>(this: &Self::Scoped<#gc>, rhs: &::scheme_rs::records::Record<#gc>) -> bool {
                (#eqv)(this, rhs)
            }
        }
    });
    let equal = options.equal.map(|equal| {
        quote! {
            fn equal<#gc>(this: &Self::Scoped<#gc>, rhs: &::scheme_rs::records::Record<#gc>) -> bool {
                (#equal)(this, rhs)
            }
        }
    });

    let eq_hash = options.eq_hash.map(|eq_hash| {
        quote! {
            fn eq_hash(this: &Self::Scoped<'_>, hasher: &mut dyn ::std::hash::Hasher) {
                (#eq_hash)(this, hasher)
            }
        }
    });
    let eqv_hash = options.eqv_hash.map(|eqv_hash| {
        quote! {
            fn eqv_hash(this: &Self::Scoped<'_>, hasher: &mut dyn ::std::hash::Hasher) {
                (#eqv_hash)(this, hasher)
            }
        }
    });
    let equal_hash = options.equal_hash.map(|equal_hash| {
        quote! {
            fn equal_hash<#gc>(
                this: &Self::Scoped<#gc>,
                recursive: &mut ::scheme_rs::indexmap::IndexSet<::scheme_rs::value::Value<#gc>>,
                hasher: &mut dyn ::std::hash::Hasher
            ) {
                (#equal_hash)(this, recursive, hasher)
            }
        }
    });

    Ok(quote! {
        const _: () = {
            #[inline(always)]
            fn this_rtd<'gc>(
                scope: &::scheme_rs::gc::GcScope<'gc>,
            ) -> ::scheme_rs::records::RecordTypeDescriptor<'gc> {
                ::scheme_rs::records::rtd!(
                    scope,
                    ty: #ty,
                    name: #name,
                    #parent_ty
                    #opaque
                    #sealed
                    #uid
                    #constructor
                    #lib
                    fields: [
                        #( #field_decls, )*
                    ],
                )
            }

            #automatic_defns

            #[automatically_derived]
            unsafe impl ::scheme_rs::records::Embeddable for #ty {
                type Scoped<#gc> = #scoped;

                fn rtd<'gc>(
                    scope: &::scheme_rs::gc::GcScope<'gc>,
                ) -> ::scheme_rs::records::RecordTypeDescriptor<'gc> {
                    this_rtd(scope)
                }

                fn get_field<#gc>(
                    this: &Self::Scoped<#gc>,
                    scope: &::scheme_rs::gc::GcScope<#gc>,
                    k: usize,
                ) -> ::scheme_rs::Result<::scheme_rs::value::Value<#gc>> {
                    match k {
                        #( #field_getters, )*
                        _ => Err(::scheme_rs::exceptions::Exception::error(format!("invalid record field: {k}")))
                    }
                }

                fn set_field<#gc>(
                    this: &Self::Scoped<#gc>,
                    scope: &::scheme_rs::gc::GcScope<#gc>,
                    k: usize,
                    new_value: ::scheme_rs::value::Value<#gc>,
                ) -> ::scheme_rs::Result<()> {
                    match k {
                        #( #field_setters, )*
                        _ => return Err(::scheme_rs::exceptions::Exception::error(format!("invalid record field: {k}")))
                    }
                    Ok(())
                }

                #parent

                #fmt

                #eq
                #eqv
                #equal

                #eq_hash
                #eqv_hash
                #equal_hash
            }
        };
    })
}

/// The type with `lifetime` in place of each lifetime.
fn with_lifetime(ty: proc_macro2::TokenStream, lifetime: &str) -> proc_macro2::TokenStream {
    let mut after_quote = false;

    ty.into_iter()
        .map(|token| match token {
            TokenTree::Ident(ident) if mem::take(&mut after_quote) => {
                Ident::new(lifetime, ident.span()).into()
            }
            TokenTree::Group(group) => {
                Group::new(group.delimiter(), with_lifetime(group.stream(), lifetime)).into()
            }
            TokenTree::Punct(punct) => {
                after_quote = punct.as_char() == '\'';
                punct.into()
            }
            token => token,
        })
        .collect()
}

#[derive(Default)]
struct EmbeddableOptions {
    name: Option<LitStr>,
    predicate_name: Option<LitStr>,
    constructor_name: Option<LitStr>,
    opaque: Option<LitBool>,
    sealed: Option<LitBool>,
    uid: Option<LitStr>,
    constructor: Option<ExprClosure>,
    lib: Option<LitStr>,
    fmt: Option<Expr>,
    fmt_fields: Option<Expr>,
    eq: Option<Expr>,
    eqv: Option<Expr>,
    equal: Option<Expr>,
    eq_hash: Option<Expr>,
    eqv_hash: Option<Expr>,
    equal_hash: Option<Expr>,
}

impl EmbeddableOptions {
    fn parse(attrs: &[Attribute]) -> Result<EmbeddableOptions> {
        let mut options = EmbeddableOptions::default();
        for attr in attrs {
            if attr.path().is_ident("scheme") {
                attr.parse_nested_meta(|meta| {
                    macro_rules! attribute {
                        ( $field:ident ) => {
                            if meta.path.is_ident(stringify!($field)) {
                                if options.$field.is_some() {
                                    return Err(Error::new(
                                        meta.path.span(),
                                        concat!("duplicate definition of ", stringify!($field)),
                                    ));
                                }
                                let value = meta.value()?;
                                options.$field = Some(value.parse()?);
                                return Ok(());
                            }
                        };
                    }

                    attribute!(name);
                    attribute!(predicate_name);
                    attribute!(constructor_name);
                    attribute!(opaque);
                    attribute!(sealed);
                    attribute!(uid);
                    attribute!(constructor);
                    attribute!(lib);
                    attribute!(fmt);
                    attribute!(fmt_fields);
                    attribute!(eq);
                    attribute!(eqv);
                    attribute!(equal);
                    attribute!(eq_hash);
                    attribute!(eqv_hash);
                    attribute!(equal_hash);

                    Err(meta.error("unsupported attribute"))
                })?;
            }
        }
        Ok(options)
    }
}

#[derive(Default)]
enum FieldType {
    #[default]
    Ignore,
    Mutable,
    Immutable,
}

#[derive(Default)]
struct EmbeddableFieldOptions {
    parent: bool,
    name: Option<LitStr>,
    field_ty: FieldType,
}

impl EmbeddableFieldOptions {
    fn parse(attrs: &[Attribute]) -> Result<Self> {
        let mut options = Self::default();
        for attr in attrs {
            if attr.path().is_ident("immutable") {
                match options.field_ty {
                    FieldType::Mutable => {
                        return Err(Error::new(attr.span(), "field already declared as mutable"));
                    }
                    FieldType::Immutable => {
                        return Err(Error::new(attr.span(), "duplicate immutable attribute"));
                    }
                    _ => (),
                }
                options.field_ty = FieldType::Immutable;
            } else if attr.path().is_ident("mutable") {
                match options.field_ty {
                    FieldType::Immutable => {
                        return Err(Error::new(
                            attr.span(),
                            "field already declared as immutable",
                        ));
                    }
                    FieldType::Mutable => {
                        return Err(Error::new(attr.span(), "duplicate mutable attribute"));
                    }
                    _ => (),
                }
                options.field_ty = FieldType::Mutable;
            } else if attr.path().is_ident("parent") {
                if options.parent {
                    return Err(Error::new(attr.span(), "duplicate parent attribute"));
                }
                let _ = attr.meta.require_path_only()?;
                options.parent = true;
                continue;
            } else {
                continue;
            };

            if matches!(attr.meta, Meta::List(_)) {
                attr.parse_nested_meta(|meta| {
                    if meta.path.is_ident("name") {
                        if options.name.is_some() {
                            return Err(Error::new(
                                meta.path.span(),
                                "duplicate definition of name attribute",
                            ));
                        }
                        let value = meta.value()?;
                        options.name = Some(value.parse()?);
                        Ok(())
                    } else {
                        Err(meta.error("unsupported attribute"))
                    }
                })?;
            } else {
                let _ = attr.meta.require_path_only()?;
            }
        }
        Ok(options)
    }
}

struct EmbeddableFields {
    ident: Ident,
    ty: Type,
    options: EmbeddableFieldOptions,
}

/// Derive the `Trace` trait for a type.
///
/// `Trace` assumes that all fields of the type implement `Trace` or are a `Gc`
/// type. Occasionally you want to skip the tracing of a field, perhaps because
/// the type cannot implement `Trace`. The `#[trace(skip)]` attribute specifies
/// that the collector should ignore that field when tracing the type.
///
/// Do not skip a field that contains a `Gc` or a `Value`, not even in a lock:
/// what it refers to can leak. Keep a value that changes in a `ValueSlot`.
///
/// `Trace` will also automatically add `Trace` bounds to generic parameters.
/// To avoid this behavior, use the `#[trace(skip_bounds)]` attribute.
///
/// ```rust,ignore
/// #[derive(Trace)]
/// #[trace(skip_bounds)]
/// struct CustomType<T> {
///     #[trace(skip)]
///     inner: TypeYouDoNotOwn<T>
/// }
/// ```
#[proc_macro_derive(Trace, attributes(trace))]
pub fn derive_trace(input: TokenStream) -> TokenStream {
    let DeriveInput {
        attrs,
        ident,
        data,
        generics,
        ..
    } = parse_macro_input!(input);

    let tokens = match data {
        syn::Data::Struct(data_struct) => derive_trace_struct(&attrs, ident, data_struct, generics),
        syn::Data::Enum(data_enum) => derive_trace_enum(&attrs, ident, data_enum, generics),
        syn::Data::Union(union) => Err(Error::new(
            union.union_token.span(),
            "unions are not supported by Trace",
        )),
    };

    tokens.unwrap_or_else(Error::into_compile_error).into()
}

fn derive_trace_struct(
    attrs: &[Attribute],
    name: Ident,
    record: DataStruct,
    generics: Generics,
) -> syn::Result<proc_macro2::TokenStream> {
    let fields = match record.fields {
        Fields::Named(fields) => fields.named,
        Fields::Unnamed(fields) => fields.unnamed,
        _ => {
            return Ok(quote! {
                unsafe impl ::scheme_rs::gc::Trace for #name {
                    fn needs_finalize() -> bool {
                        ::std::mem::needs_drop::<Self>()
                    }

                    unsafe fn visit_children(&self, visitor: &mut dyn FnMut(::scheme_rs::gc::HeapObject)) {}

                    unsafe fn finalize(&mut self) {
                        unsafe {
                            ::std::ptr::drop_in_place(self as *mut Self)
                        }
                    }
                }
            });
        }
    };

    let Generics {
        mut params,
        where_clause,
        ..
    } = generics;

    let mut unbound_params = Punctuated::<GenericParam, Token![,]>::new();

    // TODO: Factor this out
    if !skip_bounds(attrs)? {
        for param in params.iter_mut() {
            match param {
                GenericParam::Type(ty) => {
                    ty.bounds.push(syn::TypeParamBound::Verbatim(
                        quote! { ::scheme_rs::gc::Trace },
                    ));
                    unbound_params.push(GenericParam::Type(syn::TypeParam::from(ty.ident.clone())));
                }
                param => unbound_params.push(param.clone()),
            }
        }
    }

    let needs_finalize = needs_finalize(fields.iter())?;
    let (field_visits, field_drops): (Vec<_>, Vec<_>) = fields
        .iter()
        .enumerate()
        .map(|(i, f)| {
            let ident = f.ident.clone().map_or_else(
                || {
                    Member::Unnamed(syn::Index {
                        index: i as u32,
                        span: Span::call_site(),
                    })
                },
                Member::Named,
            );
            let ty = &f.ty;
            let is_gc = is_gc(ty);
            let skip_field = skip_field(&f.attrs)?;
            let visit = if skip_field {
                quote! {}
            } else if is_gc {
                quote! {
                    visitor(self.#ident.as_opaque());
                }
            } else {
                quote! {
                    <#ty as ::scheme_rs::gc::Trace>::visit_children(&self. #ident, visitor);
                }
            };
            let finalize = if skip_field {
                drop_skipped(quote! { &mut self. #ident }, ty)
            } else if is_gc {
                quote! {}
            } else {
                quote! { <#ty as ::scheme_rs::gc::Trace>::finalize(&mut self. #ident); }
            };
            Ok((visit, finalize))
        })
        .collect::<syn::Result<Vec<_>>>()?
        .into_iter()
        .unzip();

    Ok(quote! {
        #[automatically_derived]
        unsafe impl<#params> ::scheme_rs::gc::Trace for #name <#unbound_params>
        #where_clause
        {
            #needs_finalize

            unsafe fn visit_children(&self, visitor: &mut dyn FnMut(::scheme_rs::gc::HeapObject)) {
                #(
                    #field_visits
                )*
            }

            unsafe fn finalize(&mut self) {
                #(
                    #field_drops
                )*
            }
        }
    })
}

fn derive_trace_enum(
    attrs: &[Attribute],
    name: Ident,
    data_enum: DataEnum,
    generics: Generics,
) -> syn::Result<proc_macro2::TokenStream> {
    let needs_finalize = needs_finalize(
        data_enum
            .variants
            .iter()
            .flat_map(|variant| &variant.fields),
    )?;
    let (visit_match_clauses, finalize_match_clauses): (Vec<_>, Vec<_>) = data_enum
        .variants
        .into_iter()
        .flat_map(|variant| {
            let fields: Vec<_> = match variant.fields {
                Fields::Named(ref named) => named
                    .named
                    .iter()
                    .map(|field| {
                        (
                            field.attrs.clone(),
                            field.ty.clone(),
                            field.ident.as_ref().unwrap().clone(),
                        )
                    })
                    .collect(),
                Fields::Unnamed(ref unnamed) => unnamed
                    .unnamed
                    .iter()
                    .enumerate()
                    .map(|(i, field)| {
                        let ident = Ident::new(&format!("t{i}"), Span::call_site());
                        (field.attrs.clone(), field.ty.clone(), ident)
                    })
                    .collect(),
                _ => return None,
            };
            Some((variant, fields))
        })
        .map(|(variant, fields)| {
            let visits = fields
                .iter()
                .map(|(attrs, ty, accessor)| {
                    let skip_field = skip_field(attrs)?;

                    let visit = if skip_field {
                        quote! {
                            let _ = #accessor;
                        }
                    } else if is_gc(ty) {
                        quote! {
                            visitor(#accessor.as_opaque());
                        }
                    } else {
                        quote! {
                            <#ty as ::scheme_rs::gc::Trace>::visit_children(#accessor, visitor);
                        }
                    };
                    Ok(visit)
                })
                .collect::<syn::Result<Vec<_>>>()?;
            let drops: Vec<_> = fields
                .iter()
                .map(|(attrs, ty, accessor)| {
                    let skip_field = skip_field(attrs).unwrap();

                    if skip_field {
                        drop_skipped(quote! { #accessor }, ty)
                    } else if is_gc(ty) {
                        quote! {}
                    } else {
                        quote! {
                            <#ty as ::scheme_rs::gc::Trace>::finalize(#accessor);
                        }
                    }
                })
                .collect();
            let field_name = fields.iter().map(|(_, _, field)| field);
            let fields_destructured = match variant.fields {
                Fields::Named(..) => quote! { { #( #field_name, )* .. } },
                _ => quote! { ( #( #field_name ),* ) },
            };
            let field_name = fields.iter().map(|(_, _, field)| field);
            let fields_destructured_mut = match variant.fields {
                Fields::Named(..) => quote! { { #( #field_name, )* .. } },
                _ => quote! { ( #( #field_name ),* ) },
            };
            let variant_name = variant.ident;
            Ok((
                quote! {
                    Self::#variant_name #fields_destructured => {
                        #(
                            #visits
                        )*
                    }
                },
                quote! {
                    Self::#variant_name #fields_destructured_mut => {
                        #(
                            #drops
                        )*
                    }
                },
            ))
        })
        .collect::<syn::Result<Vec<_>>>()?
        .into_iter()
        .unzip();

    let Generics {
        mut params,
        where_clause,
        ..
    } = generics;

    let mut unbound_params = Punctuated::<GenericParam, Token![,]>::new();

    if !skip_bounds(attrs)? {
        for param in params.iter_mut() {
            match param {
                GenericParam::Type(ty) => {
                    ty.bounds.push(syn::TypeParamBound::Verbatim(
                        quote! { ::scheme_rs::gc::Trace },
                    ));
                    unbound_params.push(GenericParam::Type(syn::TypeParam::from(ty.ident.clone())));
                }
                param => unbound_params.push(param.clone()),
            }
        }
    }

    Ok(quote! {
        #[automatically_derived]
        unsafe impl<#params> ::scheme_rs::gc::Trace for #name <#unbound_params>
        #where_clause
        {
            #needs_finalize

            unsafe fn visit_children(&self, visitor: &mut dyn FnMut(::scheme_rs::gc::HeapObject)) {
                match self {
                    #( #visit_match_clauses, )*
                    _ => (),
                }
            }

            unsafe fn finalize(&mut self) {
                match self {
                    #( #finalize_match_clauses, )*
                    _ => (),
                }
            }
        }
    })
}

fn needs_finalize<'a>(
    fields: impl Iterator<Item = &'a Field>,
) -> syn::Result<proc_macro2::TokenStream> {
    let flags = fields
        .map(|field| {
            let ty = &field.ty;
            Ok(if skip_field(&field.attrs)? {
                quote! { ::std::mem::needs_drop::<#ty>() }
            } else if is_gc(ty) {
                quote! { false }
            } else {
                quote! { <#ty as ::scheme_rs::gc::Trace>::needs_finalize() }
            })
        })
        .collect::<syn::Result<Vec<_>>>()?;

    Ok(quote! {
        fn needs_finalize() -> bool {
            false #( || #flags )*
        }
    })
}

/// Drops a field that the collector does not trace. Requires `'static`: the
/// drop happens at any time after the last use, so the field must not borrow.
fn drop_skipped(field: proc_macro2::TokenStream, ty: &Type) -> proc_macro2::TokenStream {
    quote! {{
        fn borrows_nothing<T: 'static>(field: &mut T) -> *mut T {
            field
        }
        core::ptr::drop_in_place::<#ty>(borrows_nothing(#field));
    }}
}

fn skip_field(attrs: &[Attribute]) -> syn::Result<bool> {
    let mut skip_field = false;

    for attr in attrs.iter() {
        if attr.path().is_ident("trace") {
            let nested = attr.parse_args_with(Punctuated::<Meta, Token![,]>::parse_terminated)?;
            for meta in nested.into_iter() {
                if meta.path().is_ident("skip") {
                    skip_field = true;
                } else if meta.path().is_ident("skip_bounds") {
                    return Err(Error::new(
                        meta.path().span(),
                        "skip_bounds attribute is unsupported in this position",
                    ));
                } else {
                    return Err(Error::new(meta.path().span(), "unrecognized attribute"));
                }
            }
        }
    }

    Ok(skip_field)
}

fn skip_bounds(attrs: &[Attribute]) -> syn::Result<bool> {
    let mut skip_bounds = false;

    for attr in attrs.iter() {
        if attr.path().is_ident("trace") {
            let nested = attr.parse_args_with(Punctuated::<Meta, Token![,]>::parse_terminated)?;
            for meta in nested.into_iter() {
                if meta.path().is_ident("skip_bounds") {
                    skip_bounds = true;
                } else if meta.path().is_ident("skip") {
                    return Err(Error::new(
                        meta.path().span(),
                        "skip attribute is unsupported in this position",
                    ));
                } else {
                    return Err(Error::new(meta.path().span(), "unrecognized attribute"));
                }
            }
        }
    }

    Ok(skip_bounds)
}

fn is_gc(arg: &Type) -> bool {
    if let Type::Path(path) = arg {
        return path
            .path
            .segments
            .last()
            .map(|p| p.ident.to_string())
            .as_deref()
            == Some("Gc");
    }
    false
}

fn is_primitive(path: &TypePath, ty: &'static str) -> bool {
    path.path
        .segments
        .last()
        .map(|p| p.ident.to_string())
        .as_deref()
        == Some(ty)
}

fn rust_type_to_cranelift_type(ty: &Type) -> Option<Ident> {
    match ty {
        Type::Path(path) if is_primitive(path, "bool") => Some(format_ident!("I8")),
        Type::Path(path) if is_primitive(path, "i32") => Some(format_ident!("I32")),
        Type::Path(path) if is_primitive(path, "u32") => Some(format_ident!("I32")),
        Type::Path(path) if is_primitive(path, "f64") => Some(format_ident!("F64")),
        Type::Path(_) => Some(format_ident!("I64")),
        Type::Ptr(_) => Some(format_ident!("I64")),
        Type::Tuple(_) => None,
        _ => unreachable!(),
    }
}

#[proc_macro_attribute]
pub fn runtime_fn(_args: TokenStream, item: TokenStream) -> TokenStream {
    let runtime_fn = parse_macro_input!(item as ItemFn);

    let name_ident = runtime_fn.sig.ident.clone();
    let name_lit = Literal::string(&runtime_fn.sig.ident.to_string());
    let ret = if let Some(ret_type) = match runtime_fn.sig.output {
        syn::ReturnType::Default => None,
        syn::ReturnType::Type(_, ref ty) => Some(rust_type_to_cranelift_type(ty)),
    }
    .flatten()
    {
        quote! { sig.returns.push(AbiParam::new(types::#ret_type)); }
    } else {
        quote! {}
    };
    let args: Vec<_> = runtime_fn
        .sig
        .inputs
        .iter()
        .filter_map(|arg| {
            let FnArg::Typed(pat) = arg else {
                unreachable!();
            };
            rust_type_to_cranelift_type(&pat.ty)
        })
        .collect();

    quote! {
        #[allow(unused)]
        ::scheme_rs::registry::inventory::submit!(crate::runtime::RuntimeFn::new(
            |runtime_fns, module| {
                use cranelift::prelude::*;
                use cranelift_module::{Module, Linkage};
                let mut sig = module.make_signature();
                #(
                    sig.params.push(AbiParam::new(types::#args));
                )*
                #ret
                let func = module.declare_function(#name_lit, Linkage::Import, &sig).unwrap();
                runtime_fns.#name_ident(func);
            },
            |jit_builder| {
                jit_builder.symbol(#name_lit, #name_ident as *const u8);
            }
        ));


        #runtime_fn
    }
    .into()
}

enum RtdField {
    Immutable(LitStr),
    Mutable(LitStr),
}

impl Parse for RtdField {
    fn parse(input: ParseStream) -> Result<Self> {
        if input.peek(LitStr) {
            Ok(Self::Immutable(input.parse()?))
        } else {
            let mutability: Ident = input.parse()?;
            let constructor = if mutability == "immutable" {
                RtdField::Immutable
            } else if mutability == "mutable" {
                RtdField::Mutable
            } else {
                return Err(Error::new(
                    mutability.span(),
                    format!("invalid mutability '{mutability}'"),
                ));
            };
            let content;
            parenthesized!(content in input);
            let name: LitStr = content.parse()?;
            Ok((constructor)(name))
        }
    }
}

impl RtdField {
    fn into_token_stream(self) -> proc_macro2::TokenStream {
        match self {
            Self::Immutable(name) => quote! {
                ::scheme_rs::records::Field::Immutable(::scheme_rs::symbols::Symbol::intern(#name))
            },
            Self::Mutable(name) => quote! {
                ::scheme_rs::records::Field::Mutable(::scheme_rs::symbols::Symbol::intern(#name))
            },
        }
    }
}

struct Rtd {
    scope: Expr,
    name: LitStr,
    ty: Type,
    parent: Option<Type>,
    opaque: Option<Expr>,
    sealed: Option<LitBool>,
    uid: Option<LitStr>,
    constructor: Option<ExprClosure>,
    fields: Option<Vec<RtdField>>,
    lib: Option<LitStr>,
}

impl Parse for Rtd {
    fn parse(input: ParseStream) -> Result<Self> {
        let mut name = None;
        let mut ty = None;
        let mut parent = None;
        let mut opaque = None;
        let mut sealed = None;
        let mut fields = None;
        let mut uid = None;
        let mut lib = None;
        let mut constructor: Option<ExprClosure> = None;
        let scope = input.parse()?;
        let _: Token![,] = input.parse()?;
        while !input.is_empty() {
            let keyword: Ident = input.parse()?;

            macro_rules! field {
                ( $field: ident ) => {
                    if keyword == stringify!($field) {
                        if $field.is_some() {
                            return Err(Error::new(keyword.span(), concat!("duplicate definition of ", stringify!($field))));
                        }

                        let _: Token![:] = input.parse()?;

                        $field = Some(input.parse()?);

                        if !input.is_empty() {
                            let _: Token![,] = input.parse()?;
                        }

                        continue;
                    }
                }
            }

            field!(name);
            field!(ty);
            field!(parent);
            field!(constructor);
            field!(opaque);
            field!(sealed);
            field!(uid);
            field!(lib);

            if keyword == "fields" {
                if fields.is_some() {
                    return Err(Error::new(keyword.span(), "duplicate definition of fields"));
                }
                let _: Token![:] = input.parse()?;
                let content;
                bracketed!(content in input);
                let punctuated_fields = content.parse_terminated(RtdField::parse, Token![,])?;
                fields = Some(punctuated_fields.into_iter().collect());

                if !input.is_empty() {
                    let _: Token![,] = input.parse()?;
                }

                continue;
            }

            return Err(Error::new(keyword.span(), "unknown field name"));
        }

        let Some(name) = name else {
            return Err(Error::new(input.span(), "name field is required"));
        };

        let Some(ty) = ty else {
            return Err(Error::new(input.span(), "ty field is required"));
        };

        if !sealed.as_ref().is_some_and(LitBool::value) && constructor.is_none() {
            return Err(Error::new(
                input.span(),
                "unsealed records must have a constructor defined",
            ));
        }

        Ok(Rtd {
            scope,
            name,
            ty,
            parent,
            opaque,
            sealed,
            uid,
            constructor,
            fields,
            lib,
        })
    }
}

/// Convenience macro for declaring RecordTypeDescriptors
#[proc_macro]
pub fn rtd(tokens: TokenStream) -> TokenStream {
    let Rtd {
        scope,
        name,
        ty,
        parent,
        opaque,
        sealed,
        uid,
        constructor,
        fields,
        lib,
    } = parse_macro_input!(tokens as Rtd);

    let fields = fields
        .into_iter()
        .flatten()
        .map(RtdField::into_token_stream)
        .collect::<Vec<_>>();
    let parent = match parent {
        Some(parent) => quote!(Some(<#parent as ::scheme_rs::records::Embeddable>::rtd(scope))),
        None => quote!(None),
    };
    let constructor = match constructor {
        Some(constructor) => {
            let mut inputs = constructor.inputs.iter().map(|input| match input {
                Pat::Type(PatType { pat, .. }) => pat,
                pat => pat,
            });
            let Some(scope) = inputs.next() else {
                return Error::new(constructor.span(), "the first argument must be the scope")
                    .into_compile_error()
                    .into();
            };
            let num_inputs = inputs.len();
            let output = &constructor.output;
            let body = &constructor.body;
            quote!(Some(::scheme_rs::records::RustParentConstructor::new(
                |scope, vals| {
                    ::scheme_rs::records::construct::<#ty, #num_inputs>(
                        scope,
                        vals,
                        |#scope, [ #( #inputs, )* ]| #output #body,
                    )
                },
                #num_inputs,
            )))
        }
        None => quote!(None),
    };
    let opaque = opaque.unwrap_or_else(|| parse_quote!(false));
    let sealed = sealed.unwrap_or_else(|| parse_quote!(false));
    let uid = match uid {
        Some(uid) => quote!(Some(::scheme_rs::symbols::Symbol::intern(#uid))),
        None => quote!(None),
    };

    let scoped = with_lifetime(quote!(#ty), "gc");

    let bridge = lib.map(|lib| {
        let name = format!("{}-rtd", name.value());
        quote! {
            #[::scheme_rs::registry::define(name = #name, lib = #lib)]
            pub fn rtd<'gc>(scope: &::scheme_rs::gc::GcScope<'gc>) -> ::scheme_rs::value::Value<'gc> {
                ::scheme_rs::value::Value::from(RTD.get(scope))
            }
        }
    });

    quote! {
        {
            static RTD: ::scheme_rs::records::StaticEmbedded<::scheme_rs::records::RecordTypeDescriptorInner<'static>> =
                ::scheme_rs::records::StaticEmbedded::new(|scope| {
                    // One pattern, so that neither expression sees a name of the other.
                    let (opaque, constructor) = (#opaque, #constructor);
                    unsafe {
                        ::scheme_rs::records::RecordTypeDescriptorInner::of_rust_type::<#ty>(
                            scope,
                            ::scheme_rs::symbols::Symbol::intern(#name),
                            #parent,
                            #sealed,
                            opaque,
                            #uid,
                            vec![ #( #fields, )* ],
                            constructor,
                        )
                    }
                });
            #bridge
            #[allow(non_local_definitions)]
            #[automatically_derived]
            impl<'gc> ::scheme_rs::records::ScopedEmbeddable<'gc> for #scoped {
                type Key = #ty;
            }
            ::scheme_rs::records::RecordTypeDescriptor(RTD.get(#scope))
        }
    }.into()
}

struct DctField {
    name: Ident,
    ty: Type,
}

impl Parse for DctField {
    fn parse(input: ParseStream) -> Result<Self> {
        let name: Ident = input.parse()?;
        let _: Token![:] = input.parse()?;
        let ty: Type = input.parse()?;
        Ok(Self { name, ty })
    }
}

struct DefineConditionType {
    scheme_name: LitStr,
    rust_name: Ident,
    generics: Generics,
    lib: Option<LitStr>,
    parent: Type,
    constructor: Option<ExprClosure>,
    fields: Option<Vec<DctField>>,
}

impl Parse for DefineConditionType {
    fn parse(input: ParseStream) -> Result<Self> {
        let mut scheme_name = None;
        let mut rust_name = None;
        let mut generics = Generics::default();
        let mut parent = None;
        let mut constructor = None;
        let mut fields = None;
        let mut lib = None;

        while !input.is_empty() {
            let keyword: Ident = input.parse()?;
            if keyword == "scheme_name" {
                if scheme_name.is_some() {
                    return Err(Error::new(
                        keyword.span(),
                        "duplicate definition of scheme_name",
                    ));
                }
                let _: Token![:] = input.parse()?;
                scheme_name = Some(input.parse()?);
            } else if keyword == "lib" {
                if lib.is_some() {
                    return Err(Error::new(keyword.span(), "duplicate definition of lib"));
                }
                let _: Token![:] = input.parse()?;
                lib = Some(input.parse()?);
            } else if keyword == "rust_name" {
                if rust_name.is_some() {
                    return Err(Error::new(
                        keyword.span(),
                        "duplicate definition of rust_name",
                    ));
                }
                let _: Token![:] = input.parse()?;
                rust_name = Some(input.parse()?);
                generics = input.parse()?;
            } else if keyword == "parent" {
                if parent.is_some() {
                    return Err(Error::new(keyword.span(), "duplicate definition of parent"));
                }
                let _: Token![:] = input.parse()?;
                parent = Some(input.parse()?);
            } else if keyword == "constructor" {
                if constructor.is_some() {
                    return Err(Error::new(
                        keyword.span(),
                        "duplicate definition of constructor",
                    ));
                }
                let _: Token![:] = input.parse()?;
                constructor = Some(input.parse()?);
            } else if keyword == "fields" {
                if fields.is_some() {
                    return Err(Error::new(keyword.span(), "duplicate definition of fields"));
                }
                let _: Token![:] = input.parse()?;
                let content;
                braced!(content in input);
                let punctuated_fields = content.parse_terminated(DctField::parse, Token![,])?;
                fields = Some(punctuated_fields.into_iter().collect());
            } else {
                return Err(Error::new(keyword.span(), "unknown field name"));
            }

            if !input.is_empty() {
                let _: Token![,] = input.parse()?;
            }
        }

        let Some(scheme_name) = scheme_name else {
            return Err(Error::new(input.span(), "scheme_name field is required"));
        };

        let Some(rust_name) = rust_name else {
            return Err(Error::new(input.span(), "rust_name field is required"));
        };

        let Some(parent) = parent else {
            return Err(Error::new(input.span(), "parent field is required"));
        };

        Ok(DefineConditionType {
            scheme_name,
            rust_name,
            generics,
            parent,
            constructor,
            fields,
            lib,
        })
    }
}

#[proc_macro]
pub fn define_condition_type(tokens: TokenStream) -> TokenStream {
    let DefineConditionType {
        scheme_name,
        rust_name,
        generics,
        parent,
        constructor,
        fields,
        lib,
    } = parse_macro_input!(tokens as DefineConditionType);

    let (field_names, field_tys): (Vec<_>, Vec<_>) = fields
        .into_iter()
        .flatten()
        .map(|field| (field.name, field.ty))
        .unzip();

    let lib = lib.map(|lib| quote!(lib = #lib,));

    let constructor = constructor.map_or_else(
        || {
            quote! {
                constructor = || Ok(#rust_name::default()),
            }
        },
        |constructor| {
            quote!(
                constructor = #constructor,
            )
        },
    );

    quote! {
        #[derive(Clone, ::scheme_rs::gc::Trace, ::scheme_rs::records::Embeddable)]
        #[scheme(#lib #constructor name = #scheme_name)]
        pub struct #rust_name #generics {
            #[parent]
            pub parent: #parent,
            #(
                #[immutable]
                pub #field_names: #field_tys,
            )*
        }
    }
    .into()
}

// Internal use only:

#[proc_macro_attribute]
pub fn maybe_async(_args: TokenStream, item: TokenStream) -> TokenStream {
    let func = parse_macro_input!(item as ItemFn);
    let mut async_func = func.clone();
    async_func.sig.asyncness = Some(Token![async](Span::call_site()));
    quote! {
        #[cfg(not(feature = "async"))]
        #func

        #[cfg(feature = "async")]
        #async_func
    }
    .into()
}

#[proc_macro]
pub fn maybe_await(tokens: TokenStream) -> TokenStream {
    let tokens = proc_macro2::TokenStream::from(tokens);
    quote! {
        {
            #[cfg(not(feature = "async"))]
            let result = #tokens ;

            #[cfg(feature = "async")]
            let result = #tokens .await;

            result
        }
    }
    .into()
}

#[proc_macro]
pub fn maybe_await_boxed(tokens: TokenStream) -> TokenStream {
    let tokens = proc_macro2::TokenStream::from(tokens);
    quote! {
        {
            #[cfg(not(feature = "async"))]
            let result = #tokens ;

            #[cfg(feature = "async")]
            let result = Box::pin(async move { #tokens .await }).await;

            result
        }
    }
    .into()
}
