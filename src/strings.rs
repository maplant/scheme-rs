//! String builtins and data types.
//!
//! The R6RS standard mandates that scheme strings must be essentially vectors
//! of codepoints. This is an obvious incompatability with Rust, which mandates
//! strings to be UTF-8 encoded byte arrays.
//!
//! We reject the R6RS mandate and all features that depend on it, such as
//! custom textual ports. In scheme-rs, strings are immutable UTF-8 byte arrays
//! stored on the GC heap.

use std::{cmp::Ordering, fmt, hash::Hasher, mem::MaybeUninit, ops::Deref, ptr, str};

use indexmap::IndexSet;
use scheme_rs_gc::HeapArray;
use scheme_rs_macros::rtd;

use crate::{
    Either, Result,
    character::{char_switch_case, to_foldcase},
    exceptions::Exception,
    fmt::{Formatter, Mode},
    gc::{GcScope, Rooted, RootedType, Trace, heap_bytes, heap_bytes_with},
    lists::iter,
    records::{Embeddable, Embedded, Record, RecordTypeDescriptor},
    registry::define,
    value::{IntoValue, Value},
};

#[derive(Trace)]
pub(crate) struct StringInner<'gc>(HeapArray<'gc, u8>);

impl<'gc> StringInner<'gc> {
    #[inline]
    fn as_str(&self) -> &str {
        unsafe { str::from_utf8_unchecked(&self.0) }
    }
}

unsafe impl Embeddable for StringInner<'static> {
    type Scoped<'gc> = StringInner<'gc>;

    fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
        rtd! {
            scope,
            ty: StringInner<'static>,
            name: "string",
            sealed: true,
            opaque: true,
        }
    }

    fn fmt<'gc>(
        this: &Self::Scoped<'gc>,
        _record: &Record<'gc>,
        fmt: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        match fmt.mode() {
            Mode::Display => write!(fmt, "{}", this.as_str()),
            Mode::Write => write!(fmt, "{:?}", this.as_str()),
        }
    }

    fn equal<'gc>(this: &Self::Scoped<'gc>, rhs: &Record<'gc>) -> bool {
        let Some(rhs) = rhs.cast::<StringInner<'static>>() else {
            return false;
        };
        this.as_str() == rhs.as_str()
    }

    fn equal_hash<'gc>(
        this: &Self::Scoped<'gc>,
        _recursive: &mut IndexSet<Value<'gc>>,
        hasher: &mut dyn Hasher,
    ) {
        let s = this.as_str();
        hasher.write_usize(s.len());
        hasher.write(s.as_bytes());
    }
}

/// An immutable UTF-8 Scheme string stored on the GC heap.
#[derive(Clone, Trace)]
pub struct SchemeString<'gc>(pub(crate) Embedded<'gc, StringInner<'static>>);

impl<'gc> SchemeString<'gc> {
    /// Allocates a new Scheme string containing a copy of `s` on the GC heap.
    pub fn new(scope: &GcScope<'gc>, s: &str) -> Self {
        let inner = StringInner(heap_bytes(scope, s.as_bytes()));
        Self(Embedded::new(scope, inner))
    }

    /// Allocates a new Scheme string of `len` UTF-8 bytes initialized by `fill`.
    ///
    /// # Safety
    /// `fill` must initialize every byte in the slice with valid UTF-8.
    unsafe fn new_with(
        scope: &GcScope<'gc>,
        len: usize,
        fill: impl FnOnce(&mut [MaybeUninit<u8>]),
    ) -> Result<Self> {
        let max_len = (isize::MAX as usize).saturating_sub(2 * size_of::<usize>());
        if len > max_len {
            return Err(Exception::error("string length overflow"));
        }
        let inner = StringInner(unsafe { heap_bytes_with(scope, len, fill) });
        Ok(Self(Embedded::new(scope, inner)))
    }

    #[inline]
    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }
}

impl Deref for SchemeString<'_> {
    type Target = str;

    #[inline]
    fn deref(&self) -> &str {
        self.as_str()
    }
}

impl AsRef<str> for SchemeString<'_> {
    #[inline]
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl PartialEq for SchemeString<'_> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.as_str() == other.as_str()
    }
}

impl Eq for SchemeString<'_> {}

impl PartialOrd for SchemeString<'_> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for SchemeString<'_> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        self.as_str().cmp(other.as_str())
    }
}

impl fmt::Display for SchemeString<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

impl fmt::Debug for SchemeString<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl<'gc> From<SchemeString<'gc>> for Value<'gc> {
    #[inline]
    fn from(s: SchemeString<'gc>) -> Self {
        Value::from(s.0)
    }
}

impl<'gc> IntoValue<'gc> for SchemeString<'gc> {
    #[inline]
    fn into_value(self, _scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(self)
    }
}

impl<'gc> From<&Value<'gc>> for Option<SchemeString<'gc>> {
    #[inline]
    fn from(value: &Value<'gc>) -> Self {
        Some(SchemeString(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for SchemeString<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(value: &Value<'gc>) -> Result<Self> {
        Ok(Self(value.try_into()?))
    }
}

impl<'gc> TryFrom<Value<'gc>> for SchemeString<'gc> {
    type Error = Exception;

    #[inline]
    fn try_from(value: Value<'gc>) -> Result<Self> {
        Self::try_from(&value)
    }
}

impl RootedType for SchemeString<'static> {
    type Scoped<'gc> = SchemeString<'gc>;
}

pub type RootedString = Rooted<SchemeString<'static>>;

impl<'gc> IntoValue<'gc> for String {
    #[inline]
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(SchemeString::new(scope, &self))
    }
}

impl<'gc> IntoValue<'gc> for &str {
    #[inline]
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        Value::from(SchemeString::new(scope, self))
    }
}

impl<'gc> From<&Value<'gc>> for Option<String> {
    #[inline]
    fn from(value: &Value<'gc>) -> Self {
        Some(value.cast::<SchemeString>()?.as_str().to_owned())
    }
}

impl<'gc> TryFrom<&Value<'gc>> for String {
    type Error = Exception;

    #[inline]
    fn try_from(value: &Value<'gc>) -> Result<Self> {
        Ok(value.try_to::<SchemeString>()?.as_str().to_owned())
    }
}

impl<'gc> TryFrom<Value<'gc>> for String {
    type Error = Exception;

    #[inline]
    fn try_from(value: Value<'gc>) -> Result<Self> {
        Self::try_from(&value)
    }
}

#[define(name = "string?", lib = "(rnrs base builtins (6))")]
pub fn string_pred(arg: Value) -> bool {
    arg.cast::<SchemeString>().is_some()
}

#[define(name = "make-string", lib = "(rnrs base builtins (6))")]
pub fn make_string<'gc>(
    scope: &GcScope<'gc>,
    k: usize,
    chr: Option<char>,
) -> Result<SchemeString<'gc>> {
    let chr = chr.unwrap_or('\0');
    let mut buf = [0u8; 4];
    let bytes = chr.encode_utf8(&mut buf).as_bytes();
    let total = k
        .checked_mul(bytes.len())
        .ok_or_else(|| Exception::error("string length overflow"))?;
    unsafe {
        SchemeString::new_with(scope, total, |out| {
            let dst = out.as_mut_ptr().cast::<u8>();
            if bytes.len() == 1 {
                ptr::write_bytes(dst, bytes[0], total);
            } else {
                for i in 0..k {
                    ptr::copy_nonoverlapping(bytes.as_ptr(), dst.add(i * bytes.len()), bytes.len());
                }
            }
        })
    }
}

#[define(name = "string", lib = "(rnrs base builtins (6))")]
pub fn string<'gc>(
    scope: &GcScope<'gc>,
    chr: Value<'gc>,
    #[rest_args] chars: Value<'gc>,
) -> Result<SchemeString<'gc>> {
    let mut collected = Vec::new();
    let mut total = 0usize;
    for val in [chr].into_iter().chain(iter(&chars)) {
        let ch: char = val.try_into()?;
        total = total
            .checked_add(ch.len_utf8())
            .ok_or_else(|| Exception::error("string length overflow"))?;
        collected.push(ch);
    }
    unsafe {
        SchemeString::new_with(scope, total, |out| {
            let dst = out.as_mut_ptr().cast::<u8>();
            let mut offset = 0;
            let mut buf = [0u8; 4];
            for ch in collected {
                let bytes = ch.encode_utf8(&mut buf).as_bytes();
                ptr::copy_nonoverlapping(bytes.as_ptr(), dst.add(offset), bytes.len());
                offset += bytes.len();
            }
            debug_assert_eq!(offset, total);
        })
    }
}

#[define(name = "string-length", lib = "(rnrs base builtins (6))")]
pub fn string_length(s: SchemeString) -> usize {
    s.chars().count()
}

#[define(name = "string-ref", lib = "(rnrs base builtins (6))")]
pub fn string_ref(string: SchemeString, k: usize) -> Result<char> {
    string
        .chars()
        .nth(k)
        .ok_or_else(|| Exception::error("out of range"))
}

#[define(name = "string=?", lib = "(rnrs base builtins (6))")]
pub fn is_string_eq<'gc>(
    string_1: SchemeString<'gc>,
    string_2: Value<'gc>,
    #[rest_args] string_n: Value<'gc>,
) -> Result<bool> {
    for string_n in [string_2].into_iter().chain(iter(&string_n)) {
        let string_n: SchemeString = string_n.try_into()?;
        if string_1 != string_n {
            return Ok(false);
        }
    }
    Ok(true)
}

#[define(name = "string<?", lib = "(rnrs base builtins (6))")]
pub fn is_string_less<'gc>(
    string_1: SchemeString<'gc>,
    string_2: Value<'gc>,
    #[rest_args] string_n: Value<'gc>,
) -> Result<bool> {
    let mut prev_string = string_1;
    for string_n in [string_2].into_iter().chain(iter(&string_n)) {
        let string_n: SchemeString = string_n.try_into()?;
        if prev_string >= string_n {
            return Ok(false);
        }
        prev_string = string_n;
    }
    Ok(true)
}

#[define(name = "string>?", lib = "(rnrs base builtins (6))")]
pub fn is_string_greater<'gc>(
    string_1: SchemeString<'gc>,
    string_2: Value<'gc>,
    #[rest_args] string_n: Value<'gc>,
) -> Result<bool> {
    let mut prev_string = string_1;
    for string_n in [string_2].into_iter().chain(iter(&string_n)) {
        let string_n: SchemeString = string_n.try_into()?;
        if prev_string <= string_n {
            return Ok(false);
        }
        prev_string = string_n;
    }
    Ok(true)
}

#[define(name = "string<=?", lib = "(rnrs base builtins (6))")]
pub fn is_string_less_equal<'gc>(
    string_1: SchemeString<'gc>,
    string_2: Value<'gc>,
    #[rest_args] string_n: Value<'gc>,
) -> Result<bool> {
    let mut prev_string = string_1;
    for string_n in [string_2].into_iter().chain(iter(&string_n)) {
        let string_n: SchemeString = string_n.try_into()?;
        if prev_string > string_n {
            return Ok(false);
        }
        prev_string = string_n;
    }
    Ok(true)
}

#[define(name = "string>=?", lib = "(rnrs base builtins (6))")]
pub fn is_string_greater_equal<'gc>(
    string_1: SchemeString<'gc>,
    string_2: Value<'gc>,
    #[rest_args] string_n: Value<'gc>,
) -> Result<bool> {
    let mut prev_string = string_1;
    for string_n in [string_2].into_iter().chain(iter(&string_n)) {
        let string_n: SchemeString = string_n.try_into()?;
        if prev_string < string_n {
            return Ok(false);
        }
        prev_string = string_n;
    }
    Ok(true)
}

#[define(name = "substring", lib = "(rnrs base builtins (6))")]
pub fn substring<'gc>(
    scope: &GcScope<'gc>,
    string: SchemeString<'gc>,
    start: usize,
    end: usize,
) -> Result<SchemeString<'gc>> {
    if start > end {
        return Err(Exception::error(format!(
            "start {start} is greater than end {end}"
        )));
    }
    let s = string.as_str();
    let mut char_indices = s.char_indices().skip(start);
    let Some((byte_start, _)) = char_indices.next() else {
        return Ok(SchemeString::new(scope, ""));
    };
    if end == 0 {
        return Ok(SchemeString::new(scope, ""));
    }
    let byte_end = char_indices.nth(end - 1).map_or(s.len(), |(idx, _)| idx);
    Ok(SchemeString::new(scope, &s[byte_start..byte_end]))
}

#[define(name = "string-append", lib = "(rnrs base builtins (6))")]
pub fn list<'gc>(scope: &GcScope<'gc>, #[rest_args] args: Value<'gc>) -> Result<SchemeString<'gc>> {
    let mut parts = Vec::new();
    let mut total = 0usize;
    for arg in iter(&args) {
        let arg: SchemeString = arg.try_into()?;
        total = total
            .checked_add(arg.len())
            .ok_or_else(|| Exception::error("string length overflow"))?;
        parts.push(arg);
    }
    unsafe {
        SchemeString::new_with(scope, total, |out| {
            let dst = out.as_mut_ptr().cast::<u8>();
            let mut offset = 0;
            for part in parts {
                let bytes = part.as_bytes();
                ptr::copy_nonoverlapping(bytes.as_ptr(), dst.add(offset), bytes.len());
                offset += bytes.len();
            }
            debug_assert_eq!(offset, total);
        })
    }
}

#[define(name = "string->list", lib = "(rnrs base builtins (6))")]
pub fn string_to_list<'gc>(scope: &GcScope<'gc>, string: SchemeString<'gc>) -> Value<'gc> {
    let mut list = Value::null();
    for chr in string.chars().rev() {
        list = Value::cons(scope, chr, list);
    }
    list
}

#[define(name = "string-copy", lib = "(rnrs base builtins (6))")]
pub fn string_copy<'gc>(scope: &GcScope<'gc>, string: SchemeString<'gc>) -> SchemeString<'gc> {
    SchemeString::new(scope, &string)
}

#[define(name = "string->vector", lib = "(rnrs base builtins (6))")]
pub fn string_to_vector(
    from: SchemeString,
    start: Option<usize>,
    end: Option<usize>,
) -> Result<Vec<Value>> {
    let chars = from.chars().collect::<Vec<_>>();
    let len = chars.len();
    let start = start.unwrap_or(0);
    let end = end.unwrap_or(len);

    if end < start {
        return Err(Exception::error(format!(
            "range end {end} is less than start {start}",
        )));
    } else if end > len {
        return Err(Exception::invalid_range(start..end, len));
    }

    Ok(chars
        .into_iter()
        .skip(start)
        .take(end)
        .map(Value::immediate_from)
        .collect())
}

#[define(name = "string-set!", lib = "(rnrs mutable-strings (6))")]
pub fn string_set_bang(_string: SchemeString, _k: usize, _chr: char) -> Result<()> {
    Err(Exception::implementation_restriction(
        "string-set! is not available",
    ))
}

#[define(name = "string-foldcase", lib = "(rnrs base builtins (6))")]
pub fn string_foldcase(string: SchemeString) -> String {
    string
        .chars()
        .flat_map(|ch| match char_switch_case(ch, to_foldcase) {
            Either::Left(ch) => vec![ch],
            Either::Right(s) => s,
        })
        .collect::<String>()
}
