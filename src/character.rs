use crate::gc::GcScope;
use crate::{Either, exceptions::Exception, lists, registry::define, value::Value};
use unicode_categories::UnicodeCategories;

mod unicode;
pub use unicode::*;

pub(crate) fn char_switch_case<I: Iterator<Item = char> + ExactSizeIterator>(
    ch: char,
    operation: fn(char) -> I,
) -> Either<char, Vec<char>> {
    let mut ch = operation(ch);
    let len = ch.len();
    if len == 1 {
        Either::Left(ch.next().unwrap())
    } else {
        Either::Right(ch.collect())
    }
}

#[define(name = "char->integer", lib = "(rnrs base builtins (6))")]
pub fn char_to_integer(ch: char) -> u32 {
    ch.into()
}

#[define(name = "integer->char", lib = "(rnrs base builtins (6))")]
pub fn integer_to_char<'gc>(scope: &GcScope<'gc>, int: usize) -> Value<'gc> {
    if let Ok(int) = <usize as TryInto<u32>>::try_into(int)
        && let Some(ch) = char::from_u32(int)
    {
        Value::immediate_from(ch)
    } else {
        // char->integer returns a number larger than 0x10FFFF if integer is not an unicode scalar
        // TODO: This doesn't make sense, throw an exception
        Value::new(scope, 0x10FFFF + 1)
    }
}

macro_rules! impl_char_operator {
    (
        $(($bridge_name:literal,
        $function_name:ident,
        $cmp_function:ident)),* $(,)?
    ) => {
        $(#[define(name = $bridge_name, lib = "(rnrs base builtins (6))")]
        pub fn $function_name<'gc>(req_lhs: Value<'gc>, req_rhs: Value<'gc>, #[rest_args] opt_chars: Value<'gc>) -> Result<bool, Exception> {
            let mut prev: char = req_lhs.clone().try_into()?;
            for next in [req_rhs.clone()].into_iter().chain(lists::iter(&opt_chars)) {
                let next: char = next.try_into()?;
                if !prev.$cmp_function(&next) {
                    return Ok(false);
                }
                prev = next;
            }

            Ok(true)
        })*
    }
}

impl_char_operator![
    ("char=?", char_eq, eq),
    ("char<?", char_lt, lt),
    ("char>?", char_gt, gt),
    ("char>=?", char_ge, ge),
    ("char<=?", char_le, le),
];

macro_rules! impl_char_ci_operator {
    (
        $(($bridge_name:literal,
        $function_name:ident,
        $cmp_function:ident)),* $(,)?
    ) => {
        $(#[define(name = $bridge_name, lib = "(rnrs base builtins (6))")]
        pub fn $function_name<'gc>(req_lhs: Value<'gc>, req_rhs: Value<'gc>, #[rest_args] opt_chars: Value<'gc>) -> Result<bool, Exception> {
            let foldcase = |ch: Value| -> Result<char, Exception> {
                let ch: char = ch.try_into()?;
                Ok(char_switch_case(ch, to_foldcase).left_or(ch))
            };
            let mut prev = foldcase(req_lhs.clone())?;
            for next in [req_rhs.clone()].into_iter().chain(lists::iter(&opt_chars)) {
                let next = foldcase(next)?;
                if !prev.$cmp_function(&next) {
                    return Ok(false);
                }
                prev = next;
            }

            Ok(true)
        })*
    }
}

impl_char_ci_operator![
    ("char-ci-=?", char_ci_eq, eq),
    ("char-ci-<?", char_ci_lt, lt),
    ("char-ci->?", char_ci_gt, gt),
    ("char-ci->=?", char_ci_ge, ge),
    ("char-ci-<=?", char_ci_le, le),
];

macro_rules! impl_char_predicate {
    ($(($bridge_name:literal, $function_name:ident, $predicate:ident)),* $(,)?) => {
        $(#[define(name = $bridge_name, lib = "(rnrs base builtins (6))")]
        pub fn $function_name(ch: char) -> bool {
            ch.$predicate()
        })*
    }
}

impl_char_predicate![
    ("char-alphabetic?", char_is_alphabetic, is_ascii_alphabetic),
    ("char-numeric?", char_is_numeric, is_number_decimal_digit),
    ("char-whitespace?", char_is_whitespace, is_whitespace),
    ("char-upper?", char_is_uppercase, is_uppercase),
    ("char-lower?", char_is_lowercase, is_lowercase),
];

#[define(name = "digit-value", lib = "(rnrs base builtins (6))")]
pub fn digit_value(ch: char) -> Option<u32> {
    digit_to_num(ch)
}

macro_rules! impl_char_case_converter {
    ($(($bridge_name:literal, $function_name:ident, $converter:expr_2021)),* $(,)?) => {
        $(#[define(name = $bridge_name, lib = "(rnrs base builtins (6))")]
        pub fn $function_name(ch: char) -> char {
            char_switch_case(ch, $converter).left_or(ch)
        })*
    }
}

impl_char_case_converter![
    ("char-upcase", char_upcase, char::to_uppercase),
    ("char-downcase", char_downcase, char::to_lowercase),
];

#[define(name = "char-foldcase", lib = "(rnrs base builtins (6))")]
pub fn char_foldcase(ch: char) -> char {
    char_switch_case(ch, to_foldcase).left_or(ch)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_digit_to_num() {
        (char::MIN..char::MAX)
            .filter(|c| c.is_number_decimal_digit())
            .map(digit_to_num)
            .for_each(|d| assert!(d.is_some()));
    }
}
