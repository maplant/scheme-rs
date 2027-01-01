//! Input and Output handling.
//!
//! The [`Port`] type is a dynamic value that implements at least one of
//! [`Read`] and [`Write`] and can optionally implement [`Seek`].
//!
//! Note: if async is enabled, then these traits switch to their async
//! equivalents in the runtime you're targeting.

#[cfg(feature = "async")]
use futures::FutureExt;
use memchr::{memchr, memmem};
use rustyline::Editor;
use scheme_rs_gc::current_scope;
use scheme_rs_macros::{maybe_async, maybe_await};
#[cfg(not(feature = "async"))]
use std::fs::File;
#[cfg(feature = "async")]
use std::future::Future;
#[cfg(not(feature = "async"))]
use std::iter::from_fn;
#[cfg(unix)]
use std::os::fd::RawFd;
use std::{
    any::Any,
    borrow::Cow,
    fmt,
    io::{Cursor, ErrorKind},
    mem::take,
    path::Path,
    pin::Pin,
    sync::Arc,
};

#[cfg(feature = "tokio")]
use tokio::fs::File;

use crate::{
    Either,
    enumerations::{EnumerationSet, EnumerationType},
    exceptions::define_condition_type,
    exceptions::{Assertion, Condition, Error, Exception},
    fmt::Formatter,
    gc::{GcScope, Mutator, Rooted, RootedType, RootedValue, Trace, root_values},
    proc::{
        Application, Args, Call, DynStackElem, Execution, Known, MaybeAsyncBridgePtr, Procedure,
        Rest, RootedProcedure, apply_outside, pop_dyn_stack,
    },
    records::{Embeddable, Embedded, Record, StaticEmbedded},
    registry::define,
    strings::SchemeString,
    symbols::Symbol,
    syntax::{
        RootedSyntax, Span,
        parse::{LexerError, ParseSyntaxError, Parser},
    },
    value::{IntoValue, Value},
    vectors::ByteVector,
};

pub(crate) struct Utf8Buffer {
    buff: [u8; 4],
    len: u8,
    error_mode: ErrorHandlingMode,
}

impl Utf8Buffer {
    fn new(error_mode: ErrorHandlingMode) -> Self {
        Self {
            buff: [0; 4],
            len: 0,
            error_mode,
        }
    }
}

impl Decode for Utf8Buffer {
    fn push_and_decode(&mut self, byte: u8) -> Result<Option<char>, Exception> {
        self.buff[self.len as usize] = byte;
        match str::from_utf8(&self.buff[..(self.len as usize + 1)]) {
            Ok(s) => {
                self.len = 0;
                Ok(s.chars().next())
            }
            Err(err) if err.error_len().is_none() => {
                self.len += 1;
                Ok(None)
            }
            Err(err) => {
                self.len = 0;
                match self.error_mode {
                    ErrorHandlingMode::Ignore => Ok(None),
                    ErrorHandlingMode::Replace => Ok(Some('\u{FFFD}')),
                    ErrorHandlingMode::Raise => Err(Exception::io_read_error(format!("{err}"))),
                }
            }
        }
    }
}

pub struct Utf16Buffer {
    buff: [u8; 4],
    len: u8,
    endianness: Endianness,
    error_mode: ErrorHandlingMode,
}

#[derive(Copy, Clone)]
enum Endianness {
    Le,
    Be,
}

impl Utf16Buffer {
    fn new(error_mode: ErrorHandlingMode, endianness: Endianness) -> Self {
        Self {
            buff: [0; 4],
            len: 0,
            endianness,
            error_mode,
        }
    }
}

impl Decode for Utf16Buffer {
    fn push_and_decode(&mut self, byte: u8) -> Result<Option<char>, Exception> {
        self.buff[self.len as usize] = byte;
        self.len += 1;
        if self.len == 1 || self.len == 3 {
            return Ok(None);
        }

        let chars = char::decode_utf16(self.buff.chunks(2).map(|bytes| {
            let [a, b] = bytes else { unreachable!() };
            match self.endianness {
                Endianness::Le => u16::from_le_bytes([*a, *b]),
                Endianness::Be => u16::from_be_bytes([*a, *b]),
            }
        }))
        .collect::<Vec<_>>();

        match chars.as_slice() {
            [Ok(chr), ..] => {
                self.buff[0] = self.buff[2];
                self.buff[1] = self.buff[3];
                self.len = 0;
                Ok(Some(*chr))
            }
            [Err(err), _, ..] => {
                self.buff[0] = self.buff[2];
                self.buff[1] = self.buff[3];
                self.len = 0;
                match self.error_mode {
                    ErrorHandlingMode::Ignore => Ok(None),
                    ErrorHandlingMode::Replace => Ok(Some('\u{FFFD}')),
                    ErrorHandlingMode::Raise => Err(Exception::io_read_error(format!("{err}"))),
                }
            }
            [Err(_)] => Ok(None),
            [] => unreachable!(),
        }
    }
}

trait Decode {
    fn push_and_decode(&mut self, byte: u8) -> Result<Option<char>, Exception>;
}

struct Decoder<'s, 'a, D> {
    session: &'s mut Session<'a>,
    decode: D,
    char_idx: usize,
    pos: Either<usize, Stop>,
}

impl<'s, 'a, D> Decoder<'s, 'a, D> {
    fn new(session: &'s mut Session<'a>, decode: D) -> Self {
        Self {
            session,
            decode,
            char_idx: 0,
            pos: Either::Left(0),
        }
    }
}

impl<D> Decoder<'_, '_, D>
where
    D: Decode,
{
    #[maybe_async]
    fn decode_next(&mut self) -> Option<Result<(usize, char), Stop>> {
        let mut pos = match self.pos {
            Either::Left(pos) => pos,
            Either::Right(ref err) => return Some(Err(err.clone())),
        };
        loop {
            match maybe_await!(self.session.peekn_bytes(pos))
                .transpose()?
                .and_then(|byte| Ok(self.decode.push_and_decode(byte)?))
            {
                Ok(Some(chr)) => {
                    let last_char_idx = std::mem::replace(&mut self.char_idx, pos + 1);
                    self.pos = Either::Left(pos + 1);
                    return Some(Ok((last_char_idx, chr)));
                }
                Ok(None) => {
                    pos += 1;
                    self.pos = Either::Left(pos);
                }
                Err(err) => {
                    self.pos = Either::Right(err.clone());
                    return Some(Err(err));
                }
            }
        }
    }
}

#[derive(Copy, Clone, Debug, Trace)]
pub enum BufferMode {
    None,
    Line,
    Block,
}

impl BufferMode {
    fn new_input_buffer(&self, text: bool, is_input_port: bool) -> Vec<u8> {
        if !is_input_port {
            return Vec::new();
        }
        match self {
            Self::None if text => vec![0; 4],
            Self::None => vec![0],
            Self::Line | Self::Block => vec![0; BUFFER_SIZE],
        }
    }

    fn new_output_buffer(&self, is_output_port: bool) -> Vec<u8> {
        match self {
            Self::Line | Self::Block if is_output_port => Vec::with_capacity(BUFFER_SIZE),
            _ => Vec::new(),
        }
    }

    fn to_sym(self) -> Symbol {
        match self {
            Self::None => Symbol::intern("none"),
            Self::Line => Symbol::intern("line"),
            Self::Block => Symbol::intern("block"),
        }
    }

    fn from_sym(sym: Symbol) -> Result<Self, Exception> {
        match &*sym.to_str() {
            "none" => Ok(Self::None),
            "line" => Ok(Self::Line),
            "block" => Ok(Self::Block),
            _ => Err(Exception::error("invalid buffer mode symbol")),
        }
    }
}

#[derive(Copy, Clone, Trace, Embeddable)]
#[scheme(opaque = true, sealed = true, fmt = Transcoder::fmt)]
pub struct Transcoder {
    codec: Codec,
    eol_type: EolStyle,
    error_handling_mode: ErrorHandlingMode,
}

impl Transcoder {
    pub fn native() -> Self {
        Self {
            codec: Codec::Utf8,
            eol_type: EolStyle::None,
            error_handling_mode: ErrorHandlingMode::Replace,
        }
    }

    fn fmt<'gc>(
        transcoder: &Transcoder,
        _: &Record<'gc>,
        f: &mut Formatter<'gc, '_>,
    ) -> fmt::Result {
        write!(
            f,
            "#<transcoder {:?} {:?} {:?}>",
            transcoder.codec, transcoder.eol_type, transcoder.error_handling_mode
        )
    }
}

#[define(name = "native-transcoder", lib = "(rnrs io builtins (6))")]
pub fn native_transcoder<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::new(scope, Transcoder::native())
}

#[define(name = "make-transcoder", lib = "(rnrs io builtins (6))")]
pub fn make_transcoder<'gc>(
    scope: &GcScope<'gc>,
    codec: Embedded<'gc, Codec>,
    eol_style: Option<Symbol>,
    error_handling_mode: Option<Symbol>,
) -> Result<Value<'gc>, Exception> {
    let eol_type = match eol_style {
        Some(eol_style) => EolStyle::from_sym(eol_style)?,
        None => EolStyle::None,
    };
    let error_handling_mode = match error_handling_mode {
        Some(error_handling_mode) => ErrorHandlingMode::from_sym(error_handling_mode)?,
        None => ErrorHandlingMode::Replace,
    };
    Ok(Value::new(
        scope,
        Transcoder {
            codec: *codec,
            eol_type,
            error_handling_mode,
        },
    ))
}

#[define(name = "transcoder-codec", lib = "(rnrs io builtins (6))")]
pub fn transcoder_codec<'gc>(
    scope: &GcScope<'gc>,
    transcoder: Embedded<'gc, Transcoder>,
) -> Value<'gc> {
    transcoder.codec.to_value(scope)
}

#[define(name = "transcoder-eol-style", lib = "(rnrs io builtins (6))")]
pub fn transcoder_eol_style(transcoder: Embedded<Transcoder>) -> Symbol {
    transcoder.eol_type.to_sym()
}

#[define(
    name = "transcoder-error-handling-mode",
    lib = "(rnrs io builtins (6))"
)]
pub fn transcoder_error_handling_mode(transcoder: Embedded<Transcoder>) -> Symbol {
    transcoder.error_handling_mode.to_sym()
}

#[derive(Copy, Clone, Trace, Embeddable)]
#[scheme(name = "codec", opaque = true, sealed = true)]
pub enum Codec {
    Latin1,
    Utf8,
    Utf16,
}

static LATIN_1_CODEC: StaticEmbedded<Codec> =
    StaticEmbedded::new(|scope| Embedded::new(scope, Codec::Latin1));
static UTF_8_CODEC: StaticEmbedded<Codec> =
    StaticEmbedded::new(|scope| Embedded::new(scope, Codec::Utf8));
static UTF_16_CODEC: StaticEmbedded<Codec> =
    StaticEmbedded::new(|scope| Embedded::new(scope, Codec::Utf16));

#[define(name = "latin-1-codec", lib = "(rnrs io builtins (6))")]
pub fn latin_1_codec<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::from(LATIN_1_CODEC.get(scope))
}

#[define(name = "utf-8-codec", lib = "(rnrs io builtins (6))")]
pub fn utf_8_codec<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::from(UTF_8_CODEC.get(scope))
}

#[define(name = "utf-16-codec", lib = "(rnrs io builtins (6))")]
pub fn utf_16_codec<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::from(UTF_16_CODEC.get(scope))
}

impl fmt::Debug for Codec {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Latin1 => write!(f, " latin-1"),
            Self::Utf8 => write!(f, " utf-8"),
            Self::Utf16 => write!(f, " utf-16"),
        }
    }
}

impl Codec {
    fn byte_len(&self, chr: char) -> usize {
        match self {
            Self::Latin1 => 1,
            Self::Utf8 => chr.len_utf8(),
            Self::Utf16 => chr.len_utf16(),
        }
    }

    fn ls_needle(&self, utf16_endianness: Option<Endianness>) -> &'static [u8] {
        match self {
            Self::Latin1 => &[],
            Self::Utf8 => "\u{2028}".as_bytes(),
            Self::Utf16 => match utf16_endianness {
                Some(Endianness::Le) => &[0x20, 0x28],
                Some(Endianness::Be) => &[0x28, 0x20],
                None => &[],
            },
        }
    }

    fn to_value<'gc>(self, scope: &GcScope<'gc>) -> Value<'gc> {
        match self {
            Self::Latin1 => Value::from(LATIN_1_CODEC.get(scope)),
            Self::Utf8 => Value::from(UTF_8_CODEC.get(scope)),
            Self::Utf16 => Value::from(UTF_16_CODEC.get(scope)),
        }
    }
}

#[derive(Copy, Clone, Trace)]
pub enum EolStyle {
    /// None
    None,
    /// Linefeed
    Lf,
    /// Carriage return
    Cr,
    /// Carriage return linefeed
    Crlf,
    /// Next line
    Nel,
    /// Carriage return next line
    Crnel,
    /// Line separator
    Ls,
}

impl fmt::Debug for EolStyle {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::None => write!(f, "none"),
            Self::Lf => write!(f, "lf"),
            Self::Cr => write!(f, "cr"),
            Self::Crlf => write!(f, "crlf"),
            Self::Nel => write!(f, "nel"),
            Self::Crnel => write!(f, "crnel"),
            Self::Ls => write!(f, "ls"),
        }
    }
}

impl EolStyle {
    fn to_sym(self) -> Symbol {
        match self {
            Self::None => Symbol::intern("none"),
            Self::Lf => Symbol::intern("lf"),
            Self::Cr => Symbol::intern("cr"),
            Self::Crlf => Symbol::intern("crlf"),
            Self::Nel => Symbol::intern("nel"),
            Self::Crnel => Symbol::intern("crnel"),
            Self::Ls => Symbol::intern("ls"),
        }
    }

    fn from_sym(sym: Symbol) -> Result<Self, Exception> {
        match &*sym.to_str() {
            "none" => Ok(Self::None),
            "lf" => Ok(Self::Lf),
            "cr" => Ok(Self::Cr),
            "crlf" => Ok(Self::Crlf),
            "nel" => Ok(Self::Nel),
            "Crnel" => Ok(Self::Crnel),
            "ls" => Ok(Self::Ls),
            _ => Err(Exception::error("invalid eol style symbol")),
        }
    }

    #[maybe_async]
    fn convert_eol_style_to_linefeed_inner(
        self,
        iter: &mut Pin<&mut Peekable<impl MaybeStream<Item = Result<(usize, char), Stop>>>>,
    ) -> Option<Result<(usize, char), Stop>> {
        let next_chr = maybe_await!(iter.as_mut().next())?;
        match (self, next_chr) {
            (Self::Lf, x) => Some(x),
            (Self::Cr, Ok((idx, '\r'))) => Some(Ok((idx, '\n'))),
            (Self::Crlf, Ok((idx, '\r'))) => {
                #[allow(unused_mut)]
                let mut iter = iter.as_mut();
                match maybe_await!(iter.peek()) {
                    Some(Ok((idx, '\n'))) => Some(Ok((*idx, '\n'))),
                    Some(Err(Stop::NeedsIo)) => Some(Err(Stop::NeedsIo)),
                    _ => Some(Ok((idx, '\r'))),
                }
            }
            (Self::Nel, Ok((idx, '\u{0085}'))) => Some(Ok((idx, '\n'))),
            (Self::Crnel, Ok((idx, '\r'))) => {
                #[allow(unused_mut)]
                let mut iter = iter.as_mut();
                match maybe_await!(iter.peek()) {
                    Some(Ok((idx, '\u{0085}'))) => Some(Ok((*idx, '\n'))),
                    Some(Err(Stop::NeedsIo)) => Some(Err(Stop::NeedsIo)),
                    _ => Some(Ok((idx, '\r'))),
                }
            }
            (Self::Ls, Ok((idx, '\u{2028}'))) => Some(Ok((idx, '\n'))),
            (_, err) => Some(err),
        }
    }

    #[cfg(not(feature = "async"))]
    fn convert_eol_style_to_linefeed(
        self,
        mut iter: Peekable<impl Iterator<Item = Result<(usize, char), Stop>> + Unpin>,
    ) -> impl Iterator<Item = Result<(usize, char), Stop>> {
        std::iter::from_fn(move || {
            let mut iter = Pin::new(&mut iter);
            self.convert_eol_style_to_linefeed_inner(&mut iter)
        })
    }

    #[cfg(feature = "async")]
    fn convert_eol_style_to_linefeed(
        self,
        iter: Peekable<impl MaybeStream<Item = Result<(usize, char), Stop>>>,
    ) -> impl futures::stream::Stream<Item = Result<(usize, char), Stop>> {
        async_stream::stream! {
            let mut iter = std::pin::pin!(iter);
            while let Some(val) = self.convert_eol_style_to_linefeed_inner(&mut iter).await {
                yield val;
            }
        }
    }

    fn convert_linefeeds_to_eol_style(
        self,
        iter: impl Iterator<Item = char>,
    ) -> impl Iterator<Item = char> {
        iter.flat_map(move |chr| {
            if chr == '\n' {
                match self {
                    Self::Lf => [Some('\n'), None],
                    Self::Cr => [Some('\r'), None],
                    Self::Crlf => [Some('\r'), Some('\n')],
                    Self::Nel => [Some('\u{0085}'), None],
                    Self::Crnel => [Some('\r'), Some('\u{0085}')],
                    Self::Ls => [Some('\u{2028}'), None],
                    Self::None => [Some(chr), None],
                }
            } else {
                [Some(chr), None]
            }
        })
        .flatten()
    }

    /// Finds the index past the end of line, if it exists
    fn find_next_line(&self, ls_needle: &[u8], bytes: &[u8]) -> Option<usize> {
        match self {
            Self::Lf => memchr(b'\n', bytes).map(|i| i + 1),
            Self::Cr => memchr(b'\r', bytes).map(|i| i + 1),
            Self::Crlf => memmem::find(bytes, b"\r\n").map(|i| i + 2),
            Self::Nel => memchr(b'\x85', bytes).map(|i| i + 1),
            Self::Crnel => memmem::find(bytes, b"\r\x85").map(|i| i + 2),
            Self::Ls if !ls_needle.is_empty() => {
                memmem::find(bytes, ls_needle).map(|i| i + ls_needle.len())
            }
            Self::None => memchr(b'\n', bytes).map(|i| i + 1),
            Self::Ls => None,
        }
    }
}

#[derive(Copy, Clone, Trace)]
pub enum ErrorHandlingMode {
    Ignore,
    Raise,
    Replace,
}

impl ErrorHandlingMode {
    fn to_sym(self) -> Symbol {
        match self {
            Self::Ignore => Symbol::intern("ignore"),
            Self::Raise => Symbol::intern("raise"),
            Self::Replace => Symbol::intern("replace"),
        }
    }

    fn from_sym(sym: Symbol) -> Result<Self, Exception> {
        match &*sym.to_str() {
            "ignore" => Ok(Self::Ignore),
            "raise" => Ok(Self::Raise),
            "replace" => Ok(Self::Replace),
            _ => Err(Exception::error("invalid error handling mode symbol")),
        }
    }
}

impl fmt::Debug for ErrorHandlingMode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Ignore => write!(f, "ignore"),
            Self::Raise => write!(f, "raise"),
            Self::Replace => write!(f, "replace"),
        }
    }
}

#[cfg(not(feature = "async"))]
mod __impl {
    pub(super) use parking_lot::{Mutex, MutexGuard};
    pub(super) use std::{
        io::{Read, Seek, SeekFrom, Write},
        iter::Peekable,
    };

    use super::*;

    pub(super) trait MaybeStream: Iterator + Unpin {}
    impl<T: Iterator + Unpin> MaybeStream for T {}

    /// Reads bytes into the buffer and returns their number.
    pub type ReadFn =
        Box<dyn Fn(&mut dyn Any, &mut [u8]) -> Result<usize, Exception> + Send + Sync>;
    /// Writes all the bytes.
    pub type WriteFn = Box<dyn Fn(&mut dyn Any, &[u8]) -> Result<(), Exception> + Send + Sync>;
    pub type GetPosFn = Box<dyn Fn(&mut dyn Any) -> Result<u64, Exception> + Send + Sync>;
    pub type SetPosFn = Box<dyn Fn(&mut dyn Any, u64) -> Result<(), Exception> + Send + Sync>;
    pub type CloseFn = Box<dyn Fn(&mut dyn Any) -> Result<(), Exception> + Send + Sync>;

    pub fn read_fn<T>() -> ReadFn
    where
        T: Read + Any + Send + 'static,
    {
        Box::new(|any, buff| {
            let concrete = any.downcast_mut::<T>().unwrap();
            concrete
                .read(buff)
                .map_err(|err| Exception::io_read_error(format!("{err}")))
        })
    }

    pub fn write_fn<T>() -> WriteFn
    where
        T: Write + Any + Send + 'static,
    {
        Box::new(|any, bytes| {
            let concrete = any.downcast_mut::<T>().unwrap();
            concrete
                .write_all(bytes)
                .and_then(|()| concrete.flush())
                .map_err(|err| Exception::io_write_error(format!("{err}")))?;
            Ok(())
        })
    }

    pub fn get_pos_fn<T>() -> GetPosFn
    where
        T: Seek + Any + Send + 'static,
    {
        Box::new(|any| {
            let concrete = any.downcast_mut::<T>().unwrap();
            concrete
                .stream_position()
                .map_err(|err| Exception::io_error(format!("{err}")))
        })
    }

    pub fn set_pos_fn<T>() -> SetPosFn
    where
        T: Seek + Any + Send + 'static,
    {
        Box::new(|any, pos| {
            let concrete = any.downcast_mut::<T>().unwrap();
            let _ = concrete
                .seek(SeekFrom::Start(pos))
                .map_err(|err| Exception::io_error(format!("{err}")))?;
            Ok(())
        })
    }

    impl<D> Iterator for Decoder<'_, '_, D>
    where
        D: Decode,
    {
        type Item = Result<(usize, char), Stop>;

        fn next(&mut self) -> Option<Self::Item> {
            self.decode_next()
        }
    }

    impl IntoPort for std::fs::File {
        fn read_fn() -> Option<ReadFn> {
            Some(read_fn::<Self>())
        }

        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        fn seek_fns() -> Option<(GetPosFn, SetPosFn)> {
            Some((get_pos_fn::<Self>(), set_pos_fn::<Self>()))
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    impl IntoPort for std::io::Stdin {
        fn read_fn() -> Option<ReadFn> {
            Some(read_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    impl IntoPort for std::io::Stdout {
        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    impl IntoPort for std::io::Stderr {
        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }
}

#[cfg(feature = "async")]
mod __impl {
    use futures::future::BoxFuture;
    pub(super) use futures::stream::{Peekable, Stream as MaybeStream, StreamExt};
    pub(super) use std::io::SeekFrom;
    use tokio::io::{AsyncRead, AsyncReadExt, AsyncSeek, AsyncSeekExt, AsyncWrite, AsyncWriteExt};
    #[cfg(feature = "tokio")]
    pub(super) use tokio::sync::{Mutex, MutexGuard};

    use super::*;

    pub type ReadFn = Box<
        dyn for<'a> Fn(
                &'a mut (dyn Any + Send),
                &'a mut [u8],
            ) -> BoxFuture<'a, Result<usize, Exception>>
            + Send
            + Sync,
    >;
    pub type WriteFn = Box<
        dyn for<'a> Fn(&'a mut (dyn Any + Send), &'a [u8]) -> BoxFuture<'a, Result<(), Exception>>
            + Send
            + Sync,
    >;
    pub type GetPosFn = Box<
        dyn for<'a> Fn(&'a mut (dyn Any + Send)) -> BoxFuture<'a, Result<u64, Exception>>
            + Send
            + Sync,
    >;
    pub type SetPosFn = Box<
        dyn for<'a> Fn(&'a mut (dyn Any + Send), u64) -> BoxFuture<'a, Result<(), Exception>>
            + Send
            + Sync,
    >;
    pub type CloseFn = Box<
        dyn for<'a> Fn(&'a mut (dyn Any + Send)) -> BoxFuture<'a, Result<(), Exception>>
            + Send
            + Sync,
    >;

    pub fn read_fn<T>() -> ReadFn
    where
        T: AsyncRead + Any + Send + Unpin + 'static,
    {
        Box::new(move |any, buff| {
            Box::pin(async move {
                let mut concrete = Pin::new(any.downcast_mut::<T>().unwrap());
                concrete
                    .read(buff)
                    .await
                    .map_err(|err| Exception::io_read_error(format!("{err}")))
            })
        })
    }

    pub fn write_fn<T>() -> WriteFn
    where
        T: AsyncWrite + Any + Send + Unpin + 'static,
    {
        Box::new(|any, bytes| {
            Box::pin(async move {
                let mut concrete = Pin::new(any.downcast_mut::<T>().unwrap());
                concrete
                    .write_all(bytes)
                    .await
                    .map_err(|err| Exception::io_write_error(format!("{err}")))?;
                concrete
                    .flush()
                    .await
                    .map_err(|err| Exception::io_write_error(format!("{err}")))?;
                Ok(())
            })
        })
    }

    pub fn get_pos_fn<T>() -> GetPosFn
    where
        T: AsyncSeek + Any + Send + Unpin + 'static,
    {
        Box::new(|any| {
            Box::pin(async move {
                let mut concrete = Pin::new(any.downcast_mut::<T>().unwrap());
                concrete
                    .stream_position()
                    .await
                    .map_err(|err| Exception::io_error(format!("{err}")))
            })
        })
    }

    pub fn set_pos_fn<T>() -> SetPosFn
    where
        T: AsyncSeek + Any + Send + Unpin + 'static,
    {
        Box::new(|any, pos| {
            Box::pin(async move {
                let mut concrete = Pin::new(any.downcast_mut::<T>().unwrap());
                let _ = concrete
                    .seek(SeekFrom::Start(pos))
                    .await
                    .map_err(|err| Exception::io_error(format!("{err}")))?;
                Ok(())
            })
        })
    }

    #[cfg(feature = "tokio")]
    impl IntoPort for tokio::fs::File {
        fn read_fn() -> Option<ReadFn> {
            Some(read_fn::<Self>())
        }

        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        fn seek_fns() -> Option<(GetPosFn, SetPosFn)> {
            Some((get_pos_fn::<Self>(), set_pos_fn::<Self>()))
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    #[cfg(feature = "tokio")]
    impl IntoPort for tokio::io::Stdin {
        fn read_fn() -> Option<ReadFn> {
            Some(read_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    #[cfg(feature = "tokio")]
    impl IntoPort for tokio::io::Stdout {
        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    #[cfg(feature = "tokio")]
    impl IntoPort for tokio::io::Stderr {
        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }
    }

    #[cfg(feature = "tokio")]
    impl IntoPort for tokio::net::TcpStream {
        fn read_fn() -> Option<ReadFn> {
            Some(read_fn::<Self>())
        }

        fn write_fn() -> Option<WriteFn> {
            Some(write_fn::<Self>())
        }

        #[cfg(unix)]
        fn raw_fd_fn() -> Option<RawFdFn> {
            Some(raw_fd_fn_for::<Self>())
        }

        fn poll_read_ready_fn() -> Option<PollReadyFn> {
            Some(Box::new(|any| {
                let stream = any.downcast_ref::<tokio::net::TcpStream>().unwrap();
                let mut buf = [0u8; 0];
                match stream.try_read(&mut buf) {
                    Ok(_) => true,
                    Err(e) => e.kind() != std::io::ErrorKind::WouldBlock,
                }
            }))
        }

        fn poll_write_ready_fn() -> Option<PollReadyFn> {
            Some(Box::new(|any| {
                let stream = any.downcast_ref::<tokio::net::TcpStream>().unwrap();
                match stream.try_write(&[]) {
                    Ok(_) => true,
                    Err(e) => e.kind() != std::io::ErrorKind::WouldBlock,
                }
            }))
        }
    }

    pub(super) trait StreamExtExt {
        type Item;

        async fn last(self) -> Option<Self::Item>;

        async fn nth(self, n: usize) -> Option<Self::Item>;
    }

    impl<T> StreamExtExt for T
    where
        T: StreamExt,
    {
        type Item = T::Item;

        async fn last(self) -> Option<Self::Item> {
            self.fold(None, |_, x| async move { Some(x) }).await
        }

        async fn nth(self, n: usize) -> Option<Self::Item> {
            let mut this = std::pin::pin!(self);
            for _ in 0..n {
                let _ = this.next().await?;
            }
            this.next().await
        }
    }
}

pub use __impl::*;

#[cfg(unix)]
pub type RawFdFn = Box<dyn Fn(&dyn Any) -> RawFd + Send + Sync>;

#[cfg(unix)]
pub fn raw_fd_fn_for<T>() -> RawFdFn
where
    T: std::os::fd::AsRawFd + Any + Send + 'static,
{
    Box::new(|any| any.downcast_ref::<T>().unwrap().as_raw_fd())
}

pub type PollReadyFn = Box<dyn Fn(&dyn Any) -> bool + Send + Sync>;

#[derive(Trace, Embeddable)]
#[scheme(name = "port", sealed = true, opaque = true)]
pub(crate) struct PortInner<'gc> {
    #[trace(skip)]
    shared: Arc<PortShared>,
    /// Outside of the lock of the data, which is held while a procedure of the port
    /// runs. These fields do not change.
    custom: Option<CustomPort<'gc>>,
}

impl<'gc> PortInner<'gc> {
    #[allow(clippy::too_many_arguments)]
    fn new_custom(
        scope: &GcScope<'gc>,
        id: impl fmt::Display,
        read: Option<Procedure<'gc>>,
        write: Option<Procedure<'gc>>,
        get_pos: Option<Procedure<'gc>>,
        set_pos: Option<Procedure<'gc>>,
        close: Option<Procedure<'gc>>,
        buffer_mode: BufferMode,
        transcoder: Option<Transcoder>,
    ) -> Self {
        let ops = Ops {
            read: read.is_some(),
            write: write.is_some(),
            get_pos: get_pos.is_some(),
            set_pos: set_pos.is_some(),
        };
        let info = PortInfo {
            id: id.to_string(),
            can_read: read.is_some(),
            can_write: write.is_some(),
            can_set_pos: set_pos.is_some(),
            can_get_pos: get_pos.is_some(),
            buffer_mode,
            transcoder,
        };
        let buffer = buffer_mode.new_input_buffer(transcoder.is_some(), read.is_some());
        Self {
            shared: Arc::new(PortShared::new(info, ops, None, Box::new(()))),
            custom: Some(CustomPort {
                read,
                write,
                get_pos,
                set_pos,
                close,
                input_buffer: ByteVector::mutable(scope, buffer),
            }),
        }
    }
}

/// The procedures of a custom port.
#[derive(Clone, Trace)]
struct CustomPort<'gc> {
    read: Option<Procedure<'gc>>,
    write: Option<Procedure<'gc>>,
    get_pos: Option<Procedure<'gc>>,
    set_pos: Option<Procedure<'gc>>,
    close: Option<Procedure<'gc>>,
    /// Where `read` puts its bytes.
    input_buffer: ByteVector<'gc>,
}

/// The part of a port that is not in the heap, so that a thread can use it outside of
/// a scope.
struct PortShared {
    info: PortInfo,
    ops: Ops,
    /// `None` for a custom port, whose procedures are in its [`CustomPort`].
    native: Option<Arc<NativeFns>>,
    data: Mutex<PortData>,
    /// The mutator that holds the lock of `data` outside of a scope.
    owner: parking_lot::Mutex<Option<u64>>,
}

impl PortShared {
    fn new(info: PortInfo, ops: Ops, native: Option<Arc<NativeFns>>, inner_port: PortBox) -> Self {
        let text = info.transcoder.is_some();
        let data = PortData {
            inner_port: Some(inner_port),
            input_buffer: info.buffer_mode.new_input_buffer(text, info.can_read),
            output_buffer: info.buffer_mode.new_output_buffer(info.can_write),
            input_pos: 0,
            bytes_read: 0,
            utf16_endianness: None,
            transcoded: false,
        };
        Self {
            info,
            ops,
            native,
            data: Mutex::new(data),
            owner: parking_lot::Mutex::new(None),
        }
    }

    fn native<P: IntoPort>(info: PortInfo, port: P, can_close: bool) -> Self {
        let (get_pos, set_pos) = P::seek_fns().unzip();
        let fns = NativeFns {
            read: P::read_fn().filter(|_| info.can_read),
            write: P::write_fn().filter(|_| info.can_write),
            get_pos: get_pos.filter(|_| info.can_get_pos),
            set_pos: set_pos.filter(|_| info.can_set_pos),
            close: P::close_fn().filter(|_| can_close),
            #[cfg(unix)]
            raw_fd: P::raw_fd_fn(),
            poll_read_ready: P::poll_read_ready_fn(),
            poll_write_ready: P::poll_write_ready_fn(),
        };
        let ops = Ops {
            read: fns.read.is_some(),
            write: fns.write.is_some(),
            get_pos: fns.get_pos.is_some(),
            set_pos: fns.set_pos.is_some(),
        };
        Self::new(info, ops, Some(Arc::new(fns)), port.into_port())
    }

    fn try_lock_data(&self) -> Option<MutexGuard<'_, PortData>> {
        #[cfg(not(feature = "async"))]
        return self.data.try_lock();
        #[cfg(feature = "async")]
        return self.data.try_lock().ok();
    }

    /// Waits while another mutator uses the port, so the caller must be outside of a
    /// scope.
    #[cfg(not(feature = "async"))]
    fn lock(&self, m: &Mutator) -> Result<Locked<'_>, Exception> {
        let owner_id = m.id();
        let data = match self.data.try_lock() {
            Some(data) => data,
            None if *self.owner.lock() == Some(owner_id) => {
                return Err(Exception::io_error(
                    "a procedure of a port cannot use the port",
                ));
            }
            None => self.data.lock(),
        };
        *self.owner.lock() = Some(owner_id);
        Ok(Locked {
            data,
            owner: &self.owner,
        })
    }

    /// Waits while another mutator uses the port, so the caller must be outside of a
    /// scope.
    #[cfg(feature = "async")]
    async fn lock(&self, m: &mut Mutator) -> Result<Locked<'_>, Exception> {
        let owner_id = m.id();
        let data = match self.data.try_lock() {
            Ok(data) => data,
            Err(_) if *self.owner.lock() == Some(owner_id) => {
                return Err(Exception::io_error(
                    "a procedure of a port cannot use the port",
                ));
            }
            Err(_) => self.data.lock().await,
        };
        *self.owner.lock() = Some(owner_id);
        Ok(Locked {
            data,
            owner: &self.owner,
        })
    }
}

/// The lock of the data of a port, outside of a scope.
struct Locked<'a> {
    data: MutexGuard<'a, PortData>,
    owner: &'a parking_lot::Mutex<Option<u64>>,
}

impl Locked<'_> {
    fn session<'a>(
        &'a mut self,
        port: &'a PortShared,
        m: &'a mut Mutator,
        handle: &'a RootedPort,
    ) -> Session<'a> {
        Session {
            port,
            data: &mut self.data,
            io: Io::Outside(m, handle),
        }
    }
}

impl Drop for Locked<'_> {
    fn drop(&mut self) {
        *self.owner.lock() = None;
    }
}

/// The operations that a port has, apart from `close`.
#[derive(Copy, Clone)]
struct Ops {
    read: bool,
    write: bool,
    get_pos: bool,
    set_pos: bool,
}

struct NativeFns {
    read: Option<ReadFn>,
    write: Option<WriteFn>,
    get_pos: Option<GetPosFn>,
    set_pos: Option<SetPosFn>,
    close: Option<CloseFn>,
    #[cfg(unix)]
    raw_fd: Option<RawFdFn>,
    poll_read_ready: Option<PollReadyFn>,
    poll_write_ready: Option<PollReadyFn>,
}

#[cfg(not(feature = "async"))]
type PortBox = Box<dyn Any + Send + 'static>;

#[cfg(feature = "async")]
type PortBox = Box<dyn Any + Send + Sync + 'static>;

/// Immutable data describing the binary port.
#[derive(Clone)]
struct PortInfo {
    id: String,
    can_read: bool,
    can_write: bool,
    can_get_pos: bool,
    can_set_pos: bool,
    buffer_mode: BufferMode,
    transcoder: Option<Transcoder>,
}

/// Mutable data contained in the binary port.
struct PortData {
    inner_port: Option<PortBox>,
    input_buffer: Vec<u8>,
    output_buffer: Vec<u8>,
    input_pos: usize,
    bytes_read: usize,
    utf16_endianness: Option<Endianness>,
    /// Whether `transcoded_port` moved the port into a new one.
    transcoded: bool,
}

pub const BUFFER_SIZE: usize = 8192;

/// Why an operation on a port did not end.
#[derive(Clone)]
pub(crate) enum Stop {
    /// It needs I/O and is in a scope. It can start again outside of the scope.
    NeedsIo,
    Raise(Exception),
}

impl From<Exception> for Stop {
    fn from(err: Exception) -> Self {
        Self::Raise(err)
    }
}

impl Stop {
    fn add_condition(self, condition: impl Condition) -> Self {
        match self {
            Self::NeedsIo => Self::NeedsIo,
            Self::Raise(err) => Self::Raise(err.add_condition(condition)),
        }
    }
}

impl From<Stop> for Exception {
    fn from(stop: Stop) -> Self {
        match stop {
            Stop::NeedsIo => Exception::io_error("I/O on a port cannot run in a scope"),
            Stop::Raise(err) => err,
        }
    }
}

/// The I/O that the user of a port permits.
enum Io<'a> {
    /// None, only the use of the buffer: the thread is in a scope.
    Buffer,
    /// The thread is in a scope, and the port is text in memory.
    Memory,
    /// The thread is outside of a scope, and the port is text in memory.
    MemoryOutside(&'a mut Mutator),
    /// The thread is outside of a scope.
    Outside(&'a mut Mutator, &'a RootedPort),
}

/// What does the I/O of an open port.
enum Device<'a> {
    Native(&'a NativeFns, &'a mut (dyn Any + Send)),
    Custom(&'a mut Mutator, &'a RootedPort),
}

fn device<'a>(
    port: &'a PortShared,
    inner_port: &'a mut Option<PortBox>,
    io: &'a mut Io<'_>,
) -> Result<Device<'a>, Stop> {
    let Some(inner_port) = inner_port.as_deref_mut() else {
        return Err(Exception::io_error("port is closed").into());
    };
    match (&port.native, io) {
        (_, Io::Buffer) => Err(Stop::NeedsIo),
        (Some(fns), _) => Ok(Device::Native(fns, inner_port)),
        (None, Io::Outside(m, port)) => Ok(Device::Custom(m, port)),
        (None, Io::Memory | Io::MemoryOutside(_)) => {
            unreachable!("text in memory is a native port")
        }
    }
}

/// Calls a procedure of a custom port.
#[maybe_async]
fn call(
    m: &mut Mutator,
    port: &RootedPort,
    proc: for<'a, 'gc> fn(&'a CustomPort<'gc>) -> &'a Option<Procedure<'gc>>,
    args: impl for<'gc> FnOnce(&GcScope<'gc>, &CustomPort<'gc>) -> Vec<Value<'gc>>,
) -> Result<Vec<RootedValue>, Exception> {
    let (proc, args) = m.enter(|scope| {
        let port = port.read(scope);
        let proc = proc(port.custom()).clone().unwrap();
        (
            RootedProcedure::new(scope, proc),
            root_values(scope, args(scope, port.custom())),
        )
    });
    maybe_await!(m.call(&proc, &args))
}

/// Polls an in-memory or buffered port operation synchronously.
///
/// Only valid for [`Io::Buffer`], [`Io::Memory`], and [`Io::MemoryOutside`] sessions,
/// where the underlying `Cursor<Vec<u8>>` never yields.
#[cfg(not(feature = "async"))]
#[inline(always)]
pub(crate) fn poll_immediate<T>(val: T) -> T {
    val
}

/// Polls an in-memory or buffered port operation synchronously.
///
/// Only valid for [`Io::Buffer`], [`Io::Memory`], and [`Io::MemoryOutside`] sessions,
/// where the underlying `Cursor<Vec<u8>>` never yields.
#[cfg(feature = "async")]
pub(crate) fn poll_immediate<T>(fut: impl Future<Output = T>) -> T {
    fut.now_or_never()
        .expect("in-memory or buffered port operation must not yield")
}

/// A port whose data this thread has locked.
pub(crate) struct Session<'a> {
    port: &'a PortShared,
    data: &'a mut PortData,
    io: Io<'a>,
}

/// Runs `f` on a port that reads `text` in the scope. The start of the runtime
/// depends on that: it parses text while other threads wait for it in a scope.
/// A pause waits for `f`, so use [`with_text_outside`] for a text of any size.
pub(crate) fn with_text<R>(
    _scope: &GcScope<'_>,
    text: Vec<u8>,
    f: impl FnOnce(Session<'_>) -> R,
) -> R {
    with_text_io(Io::Memory, text, f)
}

/// Runs `f` on a port that reads `text`, outside of a scope.
pub(crate) fn with_text_outside<R>(
    m: &mut Mutator,
    text: Vec<u8>,
    f: impl FnOnce(Session<'_>) -> R,
) -> R {
    with_text_io(Io::MemoryOutside(m), text, f)
}

fn with_text_io<R>(io: Io<'_>, text: Vec<u8>, f: impl FnOnce(Session<'_>) -> R) -> R {
    let info = PortInfo {
        id: String::new(),
        can_read: true,
        can_write: false,
        can_get_pos: false,
        can_set_pos: false,
        buffer_mode: BufferMode::Block,
        transcoder: Some(Transcoder::native()),
    };
    let port = PortShared::native(info, Cursor::new(text), false);
    f(Session {
        port: &port,
        data: &mut port.data.try_lock().unwrap(),
        io,
    })
}

impl<'a> Session<'a> {
    /// Runs `f` in a scope.
    pub(crate) fn enter<R>(&mut self, f: impl for<'v> FnOnce(&GcScope<'v>) -> R) -> R {
        match &mut self.io {
            Io::Buffer => unreachable!("only the user of the buffer is in this scope"),
            Io::Memory => {
                let scope = unsafe { current_scope().expect("with_text called inside a GcScope") };
                f(&scope)
            }
            Io::MemoryOutside(m) | Io::Outside(m, _) => m.enter(f),
        }
    }

    fn has(&self, op: impl FnOnce(&Ops) -> bool) -> bool {
        !self.data.transcoded && op(&self.port.ops)
    }

    /// Reads at most `count` bytes into the buffer, from `start` on.
    #[maybe_async]
    fn fill_buffer(&mut self, start: usize, count: usize) -> Result<usize, Stop> {
        let (m, port) = match device(self.port, &mut self.data.inner_port, &mut self.io)? {
            Device::Native(fns, inner_port) => {
                let read = fns.read.as_ref().unwrap();
                let buffer = &mut self.data.input_buffer[start..(start + count)];
                return Ok(maybe_await!(read(inner_port, buffer))?);
            }
            Device::Custom(m, port) => (m, port),
        };
        let results = maybe_await!(call(
            m,
            port,
            |custom| &custom.read,
            |scope, custom| {
                vec![
                    Value::from(custom.input_buffer.clone()),
                    Value::new(scope, start),
                    Value::new(scope, count),
                ]
            },
        ))
        .map_err(|err| err.add_condition(IoReadError::new()))?;
        let [read] = results.try_into().map_err(|_| {
            Exception::io_read_error("invalid number of values returned from read procedure")
        })?;
        let input_buffer = &mut self.data.input_buffer;
        m.enter(|scope| {
            let read: usize = read.read(scope).try_into().map_err(|_| {
                Exception::io_read_error("could not convert read procedure return value to usize")
            })?;
            let read = read.min(count);
            let bytes = start..(start + read);
            let port = port.read(scope);
            let source = port.custom().input_buffer.as_slice();
            let source = source.get(bytes.clone()).ok_or_else(|| {
                Exception::io_read_error("read procedure made its bytevector shorter")
            })?;
            input_buffer[bytes].copy_from_slice(source);
            Ok(read)
        })
    }

    /// Writes the output buffer and clears it.
    #[maybe_async]
    fn write_buffer(&mut self) -> Result<(), Stop> {
        match device(self.port, &mut self.data.inner_port, &mut self.io)? {
            Device::Native(fns, inner_port) => {
                let write = fns.write.as_ref().unwrap();
                maybe_await!(write(inner_port, &self.data.output_buffer))?;
            }
            Device::Custom(m, port) => {
                let bytes = self.data.output_buffer.clone();
                maybe_await!(call(
                    m,
                    port,
                    |custom| &custom.write,
                    |scope, _| {
                        let count = bytes.len();
                        vec![
                            Value::from(ByteVector::mutable(scope, bytes)),
                            Value::new(scope, 0),
                            Value::new(scope, count),
                        ]
                    },
                ))
                .map_err(|err| err.add_condition(IoWriteError::new()))?;
            }
        }
        self.data.output_buffer.clear();
        Ok(())
    }

    #[maybe_async]
    fn device_pos(&mut self) -> Result<u64, Stop> {
        let (m, port) = match device(self.port, &mut self.data.inner_port, &mut self.io)? {
            Device::Native(fns, inner_port) => {
                let get_pos = fns.get_pos.as_ref().unwrap();
                return Ok(maybe_await!(get_pos(inner_port))?);
            }
            Device::Custom(m, port) => (m, port),
        };
        let results = maybe_await!(call(m, port, |custom| &custom.get_pos, |_, _| Vec::new()))
            .map_err(|err| err.add_condition(IoError::new()))?;
        let [pos] = results.try_into().map_err(|_| {
            Exception::io_error("invalid number of values returned get-pos procedure")
        })?;
        m.enter(|scope| pos.read(scope).try_into()).map_err(|_| {
            Exception::io_read_error("could not convert get-pos procedure return value to u64")
                .into()
        })
    }

    #[maybe_async]
    fn set_device_pos(&mut self, pos: u64) -> Result<(), Stop> {
        match device(self.port, &mut self.data.inner_port, &mut self.io)? {
            Device::Native(fns, inner_port) => {
                let set_pos = fns.set_pos.as_ref().unwrap();
                maybe_await!(set_pos(inner_port, pos))?;
            }
            Device::Custom(m, port) => {
                maybe_await!(call(
                    m,
                    port,
                    |custom| &custom.set_pos,
                    |scope, _| vec![Value::new(scope, pos)],
                ))
                .map_err(|err| err.add_condition(IoError::new()))?;
            }
        }
        Ok(())
    }

    #[maybe_async]
    fn close_device(&mut self) -> Result<(), Stop> {
        match device(self.port, &mut self.data.inner_port, &mut self.io)? {
            Device::Native(fns, inner_port) => {
                if let Some(close) = &fns.close {
                    maybe_await!(close(inner_port))?;
                }
            }
            Device::Custom(m, port) => {
                if m.enter(|scope| port.read(scope).custom().close.is_some()) {
                    maybe_await!(call(m, port, |custom| &custom.close, |_, _| Vec::new()))
                        .map_err(|err| err.add_condition(IoError::new()))?;
                }
            }
        }
        Ok(())
    }

    #[maybe_async]
    fn get_u8(&mut self) -> Result<Option<u8>, Stop> {
        // TODO: Ensure this is a binary port
        let byte = maybe_await!(self.peekn_bytes(0))?;
        if byte.is_some() {
            maybe_await!(self.consume_bytes(1))?;
        }
        Ok(byte)
    }

    #[maybe_async]
    pub(crate) fn get_char(&mut self) -> Result<Option<char>, Stop> {
        let chr = maybe_await!(self.peekn_chars(0))?;
        if chr.is_some() {
            maybe_await!(self.consume_chars(1))?;
        }
        Ok(chr)
    }

    #[maybe_async]
    fn peekn_bytes(&mut self, n: usize) -> Result<Option<u8>, Stop> {
        if !self.has(|ops| ops.read) {
            return Err(Exception::io_read_error("not an input port").into());
        }
        if self.data.inner_port.is_none() {
            return Err(Exception::io_read_error("port is closed").into());
        }

        if self.has(|ops| ops.write) && !self.data.output_buffer.is_empty() {
            maybe_await!(self.write_buffer())?;
        }

        let index = n + self.data.input_pos;
        if index >= self.data.input_buffer.len() {
            panic!("attempt to lookahead further than the buffer allows");
        }

        while self.data.bytes_read <= index {
            let start = self.data.bytes_read;
            match (self.port.info.buffer_mode, self.port.info.transcoder) {
                (BufferMode::None, _) => {
                    if maybe_await!(self.fill_buffer(start, 1))? != 1 {
                        return Ok(None);
                    }
                    self.data.bytes_read += 1;
                }
                (BufferMode::Line, Some(transcoder)) => loop {
                    let bytes_read = self.data.bytes_read;
                    let count = self.data.input_buffer.len() - bytes_read;
                    let read = maybe_await!(self.fill_buffer(bytes_read, count))?;
                    if read == 0 {
                        if start == bytes_read {
                            return Ok(None);
                        }
                        break;
                    }
                    self.data.bytes_read += read;
                    // Attempt to find the line ending:
                    if transcoder
                        .eol_type
                        .find_next_line(
                            transcoder.codec.ls_needle(self.data.utf16_endianness),
                            &self.data.input_buffer[bytes_read..(bytes_read + read)],
                        )
                        .is_some()
                    {
                        break;
                    }
                    // If we can't find it, we need to extend the buffer. I don't
                    // really like this, but I'm not sure how else to go about it.
                    // Will probably just end up commenting this out.
                    let len = self.data.input_buffer.len();
                    self.data.input_buffer.resize(len + BUFFER_SIZE, 0);
                },
                (BufferMode::Line | BufferMode::Block, _) => {
                    let count = self.data.input_buffer.len() - start;
                    let read = maybe_await!(self.fill_buffer(start, count))?;
                    if read == 0 {
                        return Ok(None);
                    }
                    self.data.bytes_read += read;
                }
            }
        }

        Ok(self.data.input_buffer.get(index).copied())
    }

    #[cfg(not(feature = "async"))]
    fn transcode<'s>(
        &'s mut self,
        transcoder: Transcoder,
    ) -> impl Iterator<Item = Result<(usize, char), Stop>> + use<'s, 'a> {
        let eol_type = transcoder.eol_type;
        let decoder = match transcoder.codec {
            Codec::Latin1 => {
                let mut i = 0;
                Box::new(from_fn(move || match self.peekn_bytes(i) {
                    Ok(Some(byte)) => {
                        let res = (i, char::from(byte));
                        i += 1;
                        Some(Ok(res))
                    }
                    Ok(None) => None,
                    Err(err) => Some(Err(err)),
                })) as Box<dyn Iterator<Item = Result<(usize, char), Stop>>>
            }
            Codec::Utf16 => {
                let endianness = self.data.utf16_endianness.unwrap();
                let buffer = Utf16Buffer::new(transcoder.error_handling_mode, endianness);
                Box::new(Decoder::new(self, buffer))
            }
            Codec::Utf8 => {
                let buffer = Utf8Buffer::new(transcoder.error_handling_mode);
                Box::new(Decoder::new(self, buffer))
            }
        };
        eol_type.convert_eol_style_to_linefeed(decoder.peekable())
    }

    #[cfg(feature = "async")]
    fn transcode<'s>(
        &'s mut self,
        transcoder: Transcoder,
    ) -> impl futures::stream::Stream<Item = Result<(usize, char), Stop>> + use<'s, 'a> {
        let eol_type = transcoder.eol_type;
        let decoder = match transcoder.codec {
            Codec::Latin1 => async_stream::stream! {
                let mut i = 0;
                loop {
                    match self.peekn_bytes(i).await {
                        Ok(Some(byte)) => {
                            let res = (i, char::from(byte));
                            i += 1;
                            yield Ok(res)
                        }
                        Ok(None) => break,
                        Err(err) => yield Err(err),
                    }
                }
            }
            .boxed(),
            Codec::Utf16 => async_stream::stream! {
                let mut decoder = Decoder::new(
                    self,
                    Utf16Buffer::new(
                        transcoder.error_handling_mode,
                        self.data.utf16_endianness.unwrap(),
                    ),
                );
                while let Some(decoded) = decoder.decode_next().await {
                    yield decoded;
                }
            }
            .boxed(),
            Codec::Utf8 => async_stream::stream! {
                let mut decoder = Decoder::new(
                    self,
                    Utf8Buffer::new(transcoder.error_handling_mode),
                );
                while let Some(decoded) = decoder.decode_next().await {
                    yield decoded;
                }
            }
            .boxed(),
        };
        eol_type.convert_eol_style_to_linefeed(decoder.peekable())
    }

    #[maybe_async]
    pub(crate) fn peekn_chars(&mut self, n: usize) -> Result<Option<char>, Stop> {
        let Some(transcoder) = self.port.info.transcoder else {
            return Err(Exception::io_read_error("not a text port").into());
        };

        // If this is a utf16 port and we have not assigned endiannes, check for
        // the BOM
        if matches!(transcoder.codec, Codec::Utf16) && self.data.utf16_endianness.is_none() {
            let b1 = maybe_await!(self.peekn_bytes(0))?;
            let b2 = maybe_await!(self.peekn_bytes(1))?;
            self.data.utf16_endianness = match (b1, b2) {
                (Some(b'\xFF'), Some(b'\xFE')) => {
                    maybe_await!(self.consume_bytes(2))?;
                    Some(Endianness::Le)
                }
                (Some(b'\xFE'), Some(b'\xFF')) => {
                    maybe_await!(self.consume_bytes(2))?;
                    Some(Endianness::Be)
                }
                _ => Some(Endianness::Le),
            };
        }

        Ok(maybe_await!(self.transcode(transcoder).nth(n))
            .transpose()?
            .map(|(_, chr)| chr))
    }

    #[maybe_async]
    fn consume_bytes(&mut self, n: usize) -> Result<(), Stop> {
        if self.data.bytes_read < self.data.input_pos + n {
            let _ = maybe_await!(self.peekn_bytes(self.data.input_pos + n - self.data.bytes_read))?;
        }

        self.data.input_pos += n;

        if self.data.input_pos >= self.data.input_buffer.len() {
            self.data.input_pos -= self.data.input_buffer.len();
            self.data.bytes_read = 0;
        }

        Ok(())
    }

    #[maybe_async]
    pub(crate) fn consume_chars(&mut self, n: usize) -> Result<(), Stop> {
        let Some(transcoder) = self.port.info.transcoder else {
            return Err(Exception::io_read_error("not a text port").into());
        };

        let Some((bytes_to_skip, last_char)) =
            maybe_await!(self.transcode(transcoder).take(n).last()).transpose()?
        else {
            return Ok(());
        };

        maybe_await!(self.consume_bytes(bytes_to_skip + transcoder.codec.byte_len(last_char)))?;

        if self.data.input_buffer.len() - self.data.input_pos < 4 {
            self.data.input_buffer.copy_within(self.data.input_pos.., 0);
            self.data.bytes_read -= self.data.input_pos;
            self.data.input_pos = 0;
        }

        Ok(())
    }

    #[maybe_async]
    fn put_bytes(&mut self, mut bytes: &[u8]) -> Result<(), Stop> {
        self.check_output()?;

        // If we can, seek back
        if self.has(|ops| ops.get_pos && ops.set_pos) && self.data.bytes_read > 0 {
            let curr_pos = maybe_await!(self.device_pos())
                .map_err(|stop| stop.add_condition(IoWriteError::new()))?;
            let seek_to = curr_pos - (self.data.bytes_read as u64 - self.data.input_pos as u64);
            maybe_await!(self.set_device_pos(seek_to))
                .map_err(|stop| stop.add_condition(IoWriteError::new()))?;
            self.data.bytes_read = 0;
            self.data.input_pos = 0;
        }

        // Before the buffer changes, so that the operation can start again.
        if matches!(self.io, Io::Buffer) && !self.fits(bytes) {
            return Err(Stop::NeedsIo);
        }

        match (self.port.info.buffer_mode, self.port.info.transcoder) {
            (BufferMode::None, _) => {
                for byte in bytes {
                    self.data.output_buffer.push(*byte);
                    maybe_await!(self.write_buffer())?;
                }
            }
            (BufferMode::Line, Some(transcoder)) => {
                while let Some(next_line) = self.next_line(transcoder, bytes) {
                    self.data
                        .output_buffer
                        .extend_from_slice(&bytes[..next_line]);
                    bytes = &bytes[next_line..];
                    maybe_await!(self.write_buffer())?;
                }
                self.data.output_buffer.extend_from_slice(bytes);
            }
            (BufferMode::Line | BufferMode::Block, _) => {
                while bytes.len() + self.data.output_buffer.len() >= BUFFER_SIZE {
                    let num_bytes_to_buffer = BUFFER_SIZE - self.data.output_buffer.len();
                    self.data
                        .output_buffer
                        .extend_from_slice(&bytes[..num_bytes_to_buffer]);
                    bytes = &bytes[num_bytes_to_buffer..];
                    maybe_await!(self.write_buffer())?;
                }
                self.data.output_buffer.extend_from_slice(bytes);
            }
        }

        Ok(())
    }

    /// Whether `put_bytes` puts these bytes in the buffer and writes nothing.
    fn fits(&self, bytes: &[u8]) -> bool {
        match (self.port.info.buffer_mode, self.port.info.transcoder) {
            (BufferMode::None, _) => bytes.is_empty(),
            (BufferMode::Line, Some(transcoder)) => self.next_line(transcoder, bytes).is_none(),
            (BufferMode::Line | BufferMode::Block, _) => {
                bytes.len() + self.data.output_buffer.len() < BUFFER_SIZE
            }
        }
    }

    fn next_line(&self, transcoder: Transcoder, bytes: &[u8]) -> Option<usize> {
        let ls_needle = transcoder.codec.ls_needle(self.data.utf16_endianness);
        transcoder.eol_type.find_next_line(ls_needle, bytes)
    }

    fn check_output(&self) -> Result<(), Stop> {
        if !self.has(|ops| ops.write) {
            return Err(Exception::io_write_error("not an output port").into());
        }
        if self.data.inner_port.is_none() {
            return Err(Exception::io_write_error("port is closed").into());
        }
        Ok(())
    }

    #[maybe_async]
    fn put_char(&mut self, chr: char) -> Result<(), Stop> {
        maybe_await!(self.put_str(chr.encode_utf8(&mut [0; 4])))
    }

    #[maybe_async]
    fn put_str(&mut self, s: &str) -> Result<(), Stop> {
        let Some(transcoder) = self.port.info.transcoder else {
            return Err(Exception::io_write_error("not a text port").into());
        };

        let s = if matches!(transcoder.eol_type, EolStyle::Lf) {
            Cow::Borrowed(s)
        } else {
            Cow::Owned(
                transcoder
                    .eol_type
                    .convert_linefeeds_to_eol_style(s.chars())
                    .collect::<String>(),
            )
        };
        match transcoder.codec {
            Codec::Latin1 | Codec::Utf8 => {
                // Probably should do a check here to ensure the string is ascii
                // if our codec is latin1
                maybe_await!(self.put_bytes(s.as_bytes()))?;
            }
            Codec::Utf16 => {
                let endianness = self.data.utf16_endianness.unwrap_or(Endianness::Le);
                let bytes = s
                    .encode_utf16()
                    .flat_map(|codepoint| match endianness {
                        Endianness::Le => codepoint.to_le_bytes(),
                        Endianness::Be => codepoint.to_be_bytes(),
                    })
                    .collect::<Vec<_>>();
                maybe_await!(self.put_bytes(&bytes))?;
            }
        }
        Ok(())
    }

    #[maybe_async]
    fn flush(&mut self) -> Result<(), Stop> {
        self.check_output()?;
        maybe_await!(self.write_buffer())
    }

    #[maybe_async]
    fn get_pos(&mut self) -> Result<u64, Stop> {
        if !self.has(|ops| ops.get_pos) {
            return Err(Exception::io_error("port does not support port-position").into());
        }
        maybe_await!(self.device_pos())
    }

    #[maybe_async]
    fn set_pos(&mut self, pos: u64) -> Result<(), Stop> {
        if !self.has(|ops| ops.set_pos) {
            return Err(Exception::io_error("port does not support set-port-position!").into());
        }

        // Reset the buffers
        if self.has(|ops| ops.write) {
            maybe_await!(self.write_buffer())?;
        } else if self.data.inner_port.is_none() {
            return Err(Exception::io_error("port is closed").into());
        }
        self.data.bytes_read = 0;
        self.data.input_pos = 0;

        maybe_await!(self.set_device_pos(pos))
    }

    /// Closes the port, also if there is an error.
    #[maybe_async]
    fn close(&mut self) -> Result<(), Stop> {
        if self.data.inner_port.is_none() {
            return Ok(());
        }
        let mut result = Ok(());
        if self.has(|ops| ops.write) {
            result = maybe_await!(self.write_buffer());
        }
        if result.is_ok() {
            result = maybe_await!(self.close_device());
        }
        self.data.inner_port = None;
        result
    }
}

#[cfg(not(feature = "async"))]
#[doc(hidden)]
pub trait IntoPortReqs: Send + Sized + 'static {}

#[cfg(feature = "async")]
#[doc(hidden)]
pub trait IntoPortReqs: Send + Sync + Sized + 'static {}

#[cfg(not(feature = "async"))]
impl<T> IntoPortReqs for T where T: Send + Sized + 'static {}

#[cfg(feature = "async")]
impl<T> IntoPortReqs for T where T: Send + Sync + Sized + 'static {}

/// A type that can be converted into a Port.
///
/// These functions run outside of a scope, so they can block.
pub trait IntoPort: IntoPortReqs {
    fn into_port(self) -> PortBox {
        Box::new(self)
    }

    fn read_fn() -> Option<ReadFn> {
        None
    }

    fn write_fn() -> Option<WriteFn> {
        None
    }

    fn seek_fns() -> Option<(GetPosFn, SetPosFn)> {
        None
    }

    fn close_fn() -> Option<CloseFn> {
        None
    }

    #[cfg(unix)]
    fn raw_fd_fn() -> Option<RawFdFn> {
        None
    }

    fn poll_read_ready_fn() -> Option<PollReadyFn> {
        None
    }

    fn poll_write_ready_fn() -> Option<PollReadyFn> {
        None
    }
}

impl IntoPort for Cursor<Vec<u8>> {
    fn read_fn() -> Option<ReadFn> {
        Some(read_fn::<Self>())
    }

    fn write_fn() -> Option<WriteFn> {
        Some(write_fn::<Self>())
    }

    fn seek_fns() -> Option<(GetPosFn, SetPosFn)> {
        Some((get_pos_fn::<Self>(), set_pos_fn::<Self>()))
    }
}

/// A value that can handle input/output from the outside world.
///
/// Ports can be created from either a Rust source (i.e. a
/// [`Reader`](std::io::Read), [`Writer`](std::io::Write), or both) or from
/// Scheme directly.
///
/// For more information, see [the module documentation](scheme_rs::ports).
#[derive(Trace, Clone)]
pub struct Port<'gc>(pub(crate) Embedded<'gc, PortInner<'static>>);

impl<'gc> Port<'gc> {
    /// Create a new Port from a Rust source.
    pub fn new<D, P>(
        scope: &GcScope<'gc>,
        id: D,
        port: P,
        buffer_mode: BufferMode,
        transcoder: Option<Transcoder>,
    ) -> Self
    where
        D: fmt::Display,
        P: IntoPort,
    {
        Port::new_with_flags(
            scope,
            id,
            port,
            true,
            true,
            true,
            true,
            true,
            buffer_mode,
            transcoder,
        )
    }

    /// Create a new Port from a Rust source and selectively disable/enable
    /// various scheme functionality.
    #[allow(clippy::too_many_arguments)]
    pub fn new_with_flags<D, P>(
        scope: &GcScope<'gc>,
        id: D,
        port: P,
        has_read: bool,
        has_write: bool,
        has_get_pos: bool,
        has_set_pos: bool,
        has_close: bool,
        buffer_mode: BufferMode,
        transcoder: Option<Transcoder>,
    ) -> Self
    where
        D: fmt::Display,
        P: IntoPort,
    {
        let info = PortInfo {
            id: id.to_string(),
            can_read: has_read,
            can_write: has_write,
            can_get_pos: has_get_pos,
            can_set_pos: has_set_pos,
            buffer_mode,
            transcoder,
        };
        let inner = PortInner {
            shared: Arc::new(PortShared::native(info, port, has_close)),
            custom: None,
        };
        Self(Embedded::new(scope, inner))
    }

    #[allow(clippy::too_many_arguments)]
    fn new_custom(
        scope: &GcScope<'gc>,
        id: impl fmt::Display,
        read: Option<Procedure<'gc>>,
        write: Option<Procedure<'gc>>,
        get_pos: Option<Procedure<'gc>>,
        set_pos: Option<Procedure<'gc>>,
        close: Option<Procedure<'gc>>,
        buffer_mode: BufferMode,
        transcoder: Option<Transcoder>,
    ) -> Self {
        Self(Embedded::new(
            scope,
            PortInner::new_custom(
                scope,
                id,
                read,
                write,
                get_pos,
                set_pos,
                close,
                buffer_mode,
                transcoder,
            ),
        ))
    }

    /// Return the Id of the port.
    pub fn id(&self) -> &str {
        self.0.shared.info.id.as_str()
    }

    /// Returns the transcoder of the port.
    pub fn transcoder(&self) -> Option<Transcoder> {
        self.0.shared.info.transcoder
    }

    /// Returns the buffer mode of the port.
    pub fn buffer_mode(&self) -> BufferMode {
        self.0.shared.info.buffer_mode
    }

    /// Returns whether or not this port supports the `port-position` procedure.
    pub fn has_port_position(&self) -> bool {
        self.0.shared.info.can_get_pos
    }

    /// Returns whether or not this port supports the `set-port-position!`
    /// procedure.
    pub fn has_set_port_position(&self) -> bool {
        self.0.shared.info.can_set_pos
    }

    /// Returns whether or not this port is a textual port.
    pub fn is_textual_port(&self) -> bool {
        self.0.shared.info.transcoder.is_some()
    }

    /// Returns whether or not this port supports receiving input.
    pub fn is_input_port(&self) -> bool {
        self.0.shared.info.can_read
    }

    /// Returns whether or not this port supports sending output.
    pub fn is_output_port(&self) -> bool {
        self.0.shared.info.can_write
    }

    /// Panics if the port is native.
    fn custom(&self) -> &CustomPort<'gc> {
        self.0.custom.as_ref().unwrap()
    }
}

fn finish_buffered<R>(result: Result<R, Stop>) -> Result<Option<R>, Exception> {
    match result {
        Ok(result) => Ok(Some(result)),
        Err(Stop::NeedsIo) => Ok(None),
        Err(Stop::Raise(err)) => Err(err),
    }
}

/// Runs `$body` with a buffered [`Session`] if the port lock is uncontended.
/// Returns `Ok(None)` if the operation needs I/O or the port is locked.
macro_rules! buffered {
    ($port:expr, |$session:ident| $body:expr) => {{
        let port = &$port.0.shared;
        match port.try_lock_data() {
            Some(mut data) => {
                let $session = &mut Session {
                    port,
                    data: &mut data,
                    io: Io::Buffer,
                };
                finish_buffered(poll_immediate($body))
            }
            None => Ok(None),
        }
    }};
}

impl RootedType for Port<'static> {
    type Scoped<'gc> = Port<'gc>;
}

/// A port for Rust code that is outside of a scope, where a port can wait and call
/// its procedures. A procedure of a port cannot use that port: that is an error.
pub type RootedPort = Rooted<Port<'static>>;

impl Rooted<Port<'static>> {
    fn shared(&self, m: &mut Mutator) -> Arc<PortShared> {
        m.enter(|scope| self.read(scope).0.shared.clone())
    }

    #[cfg(unix)]
    #[maybe_async]
    pub fn raw_fd(&self, m: &mut Mutator) -> Result<Option<RawFd>, Exception> {
        maybe_await!(self.query(m, |fns, port| fns.raw_fd.as_ref().map(|f| f(port))))
    }

    #[maybe_async]
    pub fn poll_read_ready(&self, m: &mut Mutator) -> Result<bool, Exception> {
        let ready =
            maybe_await!(self.query(m, |fns, port| fns.poll_read_ready.as_ref().map(|f| f(port))))?;
        Ok(ready.unwrap_or(false))
    }

    #[maybe_async]
    pub fn poll_write_ready(&self, m: &mut Mutator) -> Result<bool, Exception> {
        let ready = maybe_await!(self.query(m, |fns, port| {
            fns.poll_write_ready.as_ref().map(|f| f(port))
        }))?;
        Ok(ready.unwrap_or(false))
    }

    /// `None` for a port that is closed or not native.
    #[maybe_async]
    fn query<R>(
        &self,
        m: &mut Mutator,
        f: impl FnOnce(&NativeFns, &dyn Any) -> Option<R>,
    ) -> Result<Option<R>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let session = locked.session(&shared, m, self);
        let Some(fns) = session.port.native.as_deref() else {
            return Ok(None);
        };
        Ok(session.data.inner_port.as_deref().and_then(|p| f(fns, p)))
    }

    /// Read a single byte from the port. Returns an exception if the port is
    /// not a binary port.
    #[maybe_async]
    pub fn get_u8(&self, m: &mut Mutator) -> Result<Option<u8>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.get_u8())?)
    }

    /// Lookahead one byte into the port. Does not advance the port's position.
    /// Returns an exception if the port is not a binary port.
    #[maybe_async]
    pub fn lookahead_u8(&self, m: &mut Mutator) -> Result<Option<u8>, Exception> {
        // TODO: Ensure this is a binary port
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.peekn_bytes(0))?)
    }

    /// Read a single [`char`] from the port. Returns an exception if the port
    /// is not a textual port.
    #[maybe_async]
    pub fn get_char(&self, m: &mut Mutator) -> Result<Option<char>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.get_char())?)
    }

    /// Lookahead one [`char`] into the port. Does not advance the port's
    /// position. Returns an exception if the port is not a textual port.
    #[maybe_async]
    pub fn lookahead_char(&self, m: &mut Mutator) -> Result<Option<char>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.peekn_chars(0))?)
    }

    /// Read a line from the port, not including the newline character.
    #[maybe_async]
    pub fn get_line(&self, m: &mut Mutator) -> Result<Option<String>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        let mut out = String::new();
        loop {
            match maybe_await!(session.get_char())? {
                Some('\n') => return Ok(Some(out)),
                Some(chr) => out.push(chr),
                None if out.is_empty() => return Ok(None),
                None => return Ok(Some(out)),
            }
        }
    }

    /// Read a string of `n` characters long.
    #[maybe_async]
    pub fn get_string_n(&self, m: &mut Mutator, n: usize) -> Result<Option<String>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        let mut out = String::with_capacity(n);
        for _ in 0..n {
            let Some(chr) = maybe_await!(session.get_char())? else {
                break;
            };
            out.push(chr);
        }
        Ok(Some(out))
    }

    /// Read the contents of the port until eof.
    #[maybe_async]
    pub fn get_string_all(&self, m: &mut Mutator) -> Result<Option<String>, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        let mut out = String::new();
        while let Some(chr) = maybe_await!(session.get_char())? {
            out.push(chr);
        }
        Ok(Some(out))
    }

    /// Read a single datum from the port and advance the position to right after
    /// the datum.
    #[maybe_async]
    pub fn get_sexpr(
        &self,
        m: &mut Mutator,
        span: Span,
    ) -> Result<Option<(RootedSyntax, Span)>, ParseSyntaxError> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m)).map_err(LexerError::from)?;
        let session = locked.session(&shared, m, self);
        let mut parser = Parser::new(session, span);
        let sexpr_or_eof = maybe_await!(parser.get_sexpr_or_eof())?;
        let ending_span = parser.curr_span();
        Ok(sexpr_or_eof.map(|sexpr| (sexpr, ending_span)))
    }

    /// Read all datums from the port until EOF.
    #[maybe_async]
    pub fn all_sexprs(
        &self,
        m: &mut Mutator,
        span: Span,
    ) -> Result<RootedSyntax, ParseSyntaxError> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m)).map_err(LexerError::from)?;
        let session = locked.session(&shared, m, self);
        maybe_await!(Parser::new(session, span).all_sexprs())
    }

    /// Write a single byte to the port.
    #[maybe_async]
    pub fn put_u8(&self, m: &mut Mutator, byte: u8) -> Result<(), Exception> {
        maybe_await!(self.put_bytes(m, &[byte]))
    }

    /// Write a byte slice to the port.
    #[maybe_async]
    pub fn put_bytes(&self, m: &mut Mutator, bytes: &[u8]) -> Result<(), Exception> {
        // TODO: ensure this is not a textual port
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.put_bytes(bytes))?)
    }

    /// Write a single character to the port.
    #[maybe_async]
    pub fn put_char(&self, m: &mut Mutator, chr: char) -> Result<(), Exception> {
        maybe_await!(self.put_str(m, chr.encode_utf8(&mut [0; 4])))
    }

    /// Write a char slice to the port.
    #[maybe_async]
    pub fn put_chars(&self, m: &mut Mutator, chars: &[char]) -> Result<(), Exception> {
        maybe_await!(self.put_str(m, &String::from_iter(chars)))
    }

    /// Write the contents of a str `s` to the port.
    #[maybe_async]
    pub fn put_str(&self, m: &mut Mutator, s: &str) -> Result<(), Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.put_str(s))?)
    }

    /// Flush the contents of the port to the writer sink.
    #[maybe_async]
    pub fn flush(&self, m: &mut Mutator) -> Result<(), Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.flush())?)
    }

    /// Return the position of the port, erroring if the operation is not
    /// supported.
    #[maybe_async]
    pub fn get_pos(&self, m: &mut Mutator) -> Result<u64, Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.get_pos())?)
    }

    /// Sets the position of the port, erroring if the operation is not
    /// supported.
    #[maybe_async]
    pub fn set_pos(&self, m: &mut Mutator, pos: u64) -> Result<(), Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.set_pos(pos))?)
    }

    /// Write what is in the buffer and close the port. Does nothing if the port is
    /// closed.
    #[maybe_async]
    pub fn close(&self, m: &mut Mutator) -> Result<(), Exception> {
        let shared = self.shared(m);
        let mut locked = maybe_await!(shared.lock(m))?;
        let mut session = locked.session(&shared, m, self);
        Ok(maybe_await!(session.close())?)
    }
}

/// The result of a read, for Scheme.
struct OrEof<T>(Option<T>);

impl<'gc, T: IntoValue<'gc>> IntoValue<'gc> for OrEof<T> {
    fn into_value(self, scope: &GcScope<'gc>) -> Value<'gc> {
        match self.0 {
            Some(value) => value.into_value(scope),
            None => Value::from(EOF_OBJECT.get(scope)),
        }
    }
}

impl<'gc> fmt::Debug for Port<'gc> {
    fn fmt(&self, _f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Ok(())
    }
}

impl<'gc> PartialEq for Port<'gc> {
    fn eq(&self, rhs: &Self) -> bool {
        Embedded::ptr_eq(&self.0, &rhs.0)
    }
}

impl<'gc> From<Port<'gc>> for Value<'gc> {
    fn from(value: Port<'gc>) -> Self {
        Value::from(value.0)
    }
}

impl<'gc> TryFrom<Value<'gc>> for Port<'gc> {
    type Error = Exception;

    fn try_from(value: Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self((&value).try_into()?))
    }
}

impl<'gc> From<&Value<'gc>> for Option<Port<'gc>> {
    fn from(value: &Value<'gc>) -> Self {
        Some(Port(value.cast()?))
    }
}

impl<'gc> TryFrom<&Value<'gc>> for Port<'gc> {
    type Error = Exception;

    fn try_from(value: &Value<'gc>) -> Result<Self, Self::Error> {
        Ok(Self(value.try_into()?))
    }
}

#[cfg(not(feature = "async"))]
mod prompt {
    use super::*;

    pub struct Prompt<H, I>
    where
        H: rustyline::Helper + Send + 'static,
        I: rustyline::history::History + Send + Sync + 'static,
    {
        leftover: Vec<u8>,
        editor: Editor<H, I>,
        closed: bool,
    }

    impl<H, I> Prompt<H, I>
    where
        H: rustyline::Helper + Send + 'static,
        I: rustyline::history::History + Send + Sync + 'static,
    {
        pub fn new(editor: Editor<H, I>) -> Self {
            Self {
                leftover: Vec::new(),
                editor,
                closed: false,
            }
        }
    }

    impl<H, I> IntoPort for Prompt<H, I>
    where
        H: rustyline::Helper + Send + 'static,
        I: rustyline::history::History + Send + Sync + 'static,
    {
        fn read_fn() -> Option<ReadFn> {
            Some(Box::new(|any, buff| {
                use std::cmp::Ordering;

                let concrete = any.downcast_mut::<Self>().unwrap();

                if concrete.closed {
                    return Ok(0);
                }

                let mut line = if concrete.leftover.is_empty() {
                    if let Ok(line) = concrete.editor.readline("> ") {
                        let mut line = line.into_bytes();
                        line.push(b'\n');
                        line
                    } else {
                        concrete.closed = true;
                        return Ok(0);
                    }
                } else {
                    std::mem::take(&mut concrete.leftover)
                };

                match line.len().cmp(&buff.len()) {
                    Ordering::Less => {
                        buff[..line.len()].copy_from_slice(line.as_slice());
                    }
                    Ordering::Greater => {
                        concrete.leftover = line.split_off(buff.len());
                        buff.copy_from_slice(line.as_slice());
                    }
                    Ordering::Equal => {
                        buff.copy_from_slice(line.as_slice());
                    }
                }

                Ok(line.len())
            }))
        }
    }
}

#[cfg(feature = "tokio")]
mod prompt {
    use super::*;
    use std::sync::Arc;
    use tokio::{
        sync::mpsc::{Receiver, Sender},
        task::JoinHandle,
    };

    trait Readline: Send + 'static {
        fn readline(&mut self, prompt: &str) -> rustyline::Result<String>;
    }

    impl<H, I> Readline for Editor<H, I>
    where
        H: rustyline::Helper + Send + 'static,
        I: rustyline::history::History + Send + 'static,
    {
        fn readline(&mut self, prompt: &str) -> rustyline::Result<String> {
            self.readline(prompt)
        }
    }

    pub struct Prompt {
        leftover: Vec<u8>,
        closed: bool,
        editor: Arc<std::sync::Mutex<dyn Readline>>,
    }

    impl Prompt {
        #[allow(private_bounds)]
        pub fn new(editor: impl Readline) -> Self {
            let editor = Arc::new(std::sync::Mutex::new(editor));
            Self {
                leftover: Vec::new(),
                closed: false,
                editor,
            }
        }
    }

    impl IntoPort for Prompt {
        fn read_fn() -> Option<ReadFn> {
            Some(Box::new(|any, buff| {
                Box::pin(async move {
                    use std::cmp::Ordering;

                    let mut concrete = Pin::new(any.downcast_mut::<Self>().unwrap());

                    // TODO: Figure out how to de-duplicate this code
                    if concrete.closed {
                        return Ok(0);
                    }
                    let mut line = if concrete.leftover.is_empty() {
                        if let Ok(line) = {
                            let (tx, rx) = tokio::sync::oneshot::channel();
                            PROMPT_TASK
                                .tx
                                .send(InputRequest {
                                    prompt: "> ".to_string(),
                                    editor: concrete.editor.clone(),
                                    tx,
                                })
                                .await
                                .unwrap();

                            rx.await.unwrap()
                        } {
                            let mut line = line.into_bytes();
                            line.push(b'\n');
                            line
                        } else {
                            concrete.closed = true;
                            return Ok(0);
                        }
                    } else {
                        std::mem::take(&mut concrete.leftover)
                    };

                    match line.len().cmp(&buff.len()) {
                        Ordering::Less => {
                            buff[..line.len()].copy_from_slice(line.as_slice());
                        }
                        Ordering::Greater => {
                            concrete.leftover = line.split_off(buff.len());
                            buff.copy_from_slice(line.as_slice());
                        }
                        Ordering::Equal => {
                            buff.copy_from_slice(line.as_slice());
                        }
                    }
                    Ok(line.len())
                })
            }))
        }
    }

    pub struct InputRequest {
        prompt: String,
        editor: Arc<std::sync::Mutex<dyn Readline>>,
        tx: tokio::sync::oneshot::Sender<rustyline::Result<String>>,
    }

    struct PromptTask {
        tx: Sender<InputRequest>,
        _task: JoinHandle<()>,
    }

    static PROMPT_TASK: std::sync::LazyLock<PromptTask> = std::sync::LazyLock::new(|| {
        let (tx, rx) = tokio::sync::mpsc::channel(1);
        let _task = tokio::spawn(async move { prompt(rx).await });
        PromptTask { tx, _task }
    });

    async fn prompt(mut rx: Receiver<InputRequest>) {
        while let Some(InputRequest { prompt, editor, tx }) = rx.recv().await {
            let input =
                tokio::task::spawn_blocking(move || editor.lock().unwrap().readline(&prompt))
                    .await
                    .unwrap();
            if tx.send(input).is_err() {
                panic!("Failed to send prompt");
            }
        }
    }
}

pub use prompt::*;

// Conditions:

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoError,
    scheme_name: "&i/o",
    parent: Error
);

impl IoError {
    pub fn new() -> Self {
        Self {
            parent: Error::new(),
        }
    }
}

impl Default for IoError {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoReadError,
    scheme_name: "&i/o-read",
    parent: IoError,
);

impl IoReadError {
    pub fn new() -> Self {
        Self {
            parent: IoError::new(),
        }
    }
}

impl Default for IoReadError {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoWriteError,
    scheme_name: "&i/o-write",
    parent: IoError,
);

impl IoWriteError {
    pub fn new() -> Self {
        Self {
            parent: IoError::new(),
        }
    }
}

impl Default for IoWriteError {
    fn default() -> Self {
        Self::new()
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoInvalidPositionError,
    scheme_name: "&i/o-invalid-position",
    parent: IoError,
    fields: {
        position: usize,
    },
    constructor: |position| {
        Ok(IoInvalidPositionError {
            parent: IoError::new(),
            position: position.try_into()?,
        })
    },
);

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoFilenameError,
    scheme_name: "&i/o-filename",
    parent: IoError,
    fields: {
        filename: String,
    },
    constructor: |filename| {
        Ok(IoFilenameError {
            parent: IoError::new(),
            filename: filename.to_string(),
        })
    },
);

impl IoFilenameError {
    pub fn new(filename: String) -> Self {
        Self {
            parent: IoError::new(),
            filename: filename.to_string(),
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoFileProtectionError,
    scheme_name: "&i/o-file-protection",
    parent: IoFilenameError,
    constructor: |filename| {
        Ok(IoFileProtectionError {
            parent: IoFilenameError::new(filename.to_string())
        })
    },
);

impl IoFileProtectionError {
    pub fn new(filename: impl fmt::Display) -> Self {
        Self {
            parent: IoFilenameError::new(filename.to_string()),
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoFileIsReadOnlyError,
    scheme_name: "&i/o-file-is-read-only",
    parent: IoFileProtectionError,
    constructor: |filename| {
        Ok(IoFileIsReadOnlyError {
            parent: IoFileProtectionError::new(filename.to_string())
        })
    },
);

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoFileAlreadyExistsError,
    scheme_name: "&i/o-file-already-exists",
    parent: IoFilenameError,
    constructor: |filename| {
        Ok(IoFileAlreadyExistsError {
            parent: IoFilenameError::new(filename.to_string())
        })
    },
);

impl IoFileAlreadyExistsError {
    pub fn new(filename: impl fmt::Display) -> Self {
        Self {
            parent: IoFilenameError::new(filename.to_string()),
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoFileDoesNotExistError,
    scheme_name: "&i/o-file-does-not-exist",
    parent: IoFilenameError,
    constructor: |filename| {
        Ok(IoFileDoesNotExistError {
            parent: IoFilenameError::new(filename.to_string())
        })
    },
);

impl IoFileDoesNotExistError {
    pub fn new(filename: impl fmt::Display) -> Self {
        Self {
            parent: IoFilenameError::new(filename.to_string()),
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoPortError<'gc>,
    scheme_name: "&i/o-port",
    parent: IoError,
    fields: {
        port: Value<'gc>,
    },
    constructor: |port| {
        Ok(IoPortError {
            parent: IoError::new(),
            port,
        })
    },
);

impl<'gc> IoPortError<'gc> {
    pub fn new(port: Value<'gc>) -> Self {
        Self {
            parent: IoError::new(),
            port,
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoDecodingError<'gc>,
    scheme_name: "&i/o-decoding",
    parent: IoPortError<'gc>,
    constructor: |port| {
        Ok(IoDecodingError {
            parent: IoPortError::new(port),
        })
    },
);

impl<'gc> IoDecodingError<'gc> {
    pub fn new(port: Value<'gc>) -> Self {
        Self {
            parent: IoPortError::new(port),
        }
    }
}

define_condition_type!(
    lib: "(rnrs io conditions (6))",
    rust_name: IoEncodingError<'gc>,
    scheme_name: "&i/o-encoding",
    parent: IoPortError<'gc>,
    fields: {
        chr: char,
    },
    constructor: |port, chr| {
        Ok(IoEncodingError {
            parent: IoPortError::new(port),
            chr: chr.try_into()?,
        })
    },
);

impl<'gc> IoEncodingError<'gc> {
    pub fn new(port: Value<'gc>, chr: char) -> Self {
        Self {
            parent: IoPortError::new(port),
            chr,
        }
    }
}

#[derive(Copy, Clone, Trace, Embeddable)]
#[scheme(name = "!eof", sealed = true, opaque = true)]
pub struct EofObject;

static EOF_OBJECT: StaticEmbedded<EofObject> =
    StaticEmbedded::new(|scope| Embedded::new(scope, EofObject));

static FILE_OPTIONS: StaticEmbedded<EnumerationType> = StaticEmbedded::new(|scope| {
    Embedded::new(
        scope,
        EnumerationType::new([
            Symbol::intern("append"),
            Symbol::intern("no-create"),
            Symbol::intern("no-fail"),
            Symbol::intern("no-truncate"),
        ]),
    )
});

fn default_file_options<'gc>(scope: &GcScope<'gc>) -> Embedded<'gc, EnumerationSet<'static>> {
    Embedded::new(scope, EnumerationSet::new(&FILE_OPTIONS.get(scope), []))
}

#[derive(Copy, Clone, Debug)]
enum PortKind {
    Read,
    Write,
    ReadWrite,
}

impl PortKind {
    fn read(self) -> bool {
        matches!(self, Self::Read | Self::ReadWrite)
    }

    fn write(self) -> bool {
        matches!(self, Self::Write | Self::ReadWrite)
    }
}

#[maybe_async]
fn open_file_port(
    m: &mut Mutator,
    filename: RootedValue,
    file_options: Option<RootedValue>,
    buffer_mode: Option<Symbol>,
    transcoder: Option<RootedValue>,
    kind: PortKind,
) -> Result<RootedPort, Exception> {
    let mut open_options = File::options();
    let (filename, buffer_mode, transcoder) = m.enter(|scope| {
        // We don't actually use file options for anything in the input case.
        let file_options = match file_options {
            Some(file_options) => {
                let file_options: Embedded<EnumerationSet> = file_options.read(scope).try_into()?;
                file_options.type_check(&FILE_OPTIONS.get(scope))?;
                file_options
            }
            None => default_file_options(scope),
        };
        open_options
            .read(kind.read())
            .write(kind.write())
            .create(kind.write() && !file_options.contains("no-create"))
            .append(file_options.contains("append"))
            .truncate(kind.write() && !file_options.contains("no-truncate"));

        let buffer_mode = match buffer_mode {
            Some(buffer_mode) => BufferMode::from_sym(buffer_mode)?,
            None => BufferMode::Block,
        };

        let transcoder = match transcoder.map(|transcoder| transcoder.read(scope)) {
            Some(transcoder) if transcoder.is_true() => {
                Some(*transcoder.try_to::<Embedded<Transcoder>>()?)
            }
            _ => None,
        };

        Ok::<_, Exception>((filename.read(scope).to_string(), buffer_mode, transcoder))
    })?;

    let file = maybe_await!(open_options.open(&filename))
        .map_err(|err| map_io_error_to_condition(&filename, err))?;

    Ok(m.enter(|scope| {
        let port = Port::new_with_flags(
            scope,
            filename,
            file,
            kind.read(),
            kind.write(),
            transcoder.is_none(),
            transcoder.is_none(),
            true,
            buffer_mode,
            transcoder,
        );
        RootedPort::new(scope, port)
    }))
}

fn map_io_error_to_condition(filename: &str, err: std::io::Error) -> Exception {
    match err.kind() {
        ErrorKind::NotFound => {
            Exception::from((Assertion::new(), IoFileDoesNotExistError::new(filename)))
        }
        ErrorKind::AlreadyExists => {
            Exception::from((Assertion::new(), IoFileAlreadyExistsError::new(filename)))
        }
        ErrorKind::PermissionDenied => {
            Exception::from((Assertion::new(), IoFileProtectionError::new(filename)))
        }
        // TODO: All the rest
        _ => Exception::io_error(format!("{err}")),
    }
}

#[define(name = "default-file-options", lib = "(rnrs io builtins (6))")]
pub fn default_file_options_scm<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::from(default_file_options(scope))
}

#[define(name = "eof-object", lib = "(rnrs io builtins (6))")]
pub fn eof_object<'gc>(scope: &GcScope<'gc>) -> Value<'gc> {
    Value::from(EOF_OBJECT.get(scope))
}

#[define(name = "eof-object?", lib = "(rnrs io builtins (6))")]
pub fn eof_object_pred(val: Value) -> bool {
    val.is_a::<Embedded<EofObject>>()
}

#[define(name = "port?", lib = "(rnrs io builtins (6))")]
pub fn port_pred(obj: Value) -> bool {
    obj.is_a::<Embedded<PortInner>>()
}

#[define(name = "port-transcoder", lib = "(rnrs io builtins (6))")]
pub fn port_transcoder<'gc>(scope: &GcScope<'gc>, port: Port<'gc>) -> Value<'gc> {
    if let Some(transcoder) = port.transcoder() {
        Value::new(scope, transcoder)
    } else {
        Value::immediate_from(false)
    }
}

#[define(name = "textual-port?", lib = "(rnrs io builtins (6))")]
pub fn textual_port_pred(port: Port) -> bool {
    port.is_textual_port()
}

#[define(name = "binary-port?", lib = "(rnrs io builtins (6))")]
pub fn binary_port_pred(port: Port) -> bool {
    !port.is_textual_port()
}

#[maybe_async]
#[define(name = "transcoded-port", lib = "(rnrs io builtins (6))")]
pub fn transcoded_port(
    m: &mut Mutator,
    port: RootedPort,
    transcoder: RootedValue,
) -> Result<RootedPort, Exception> {
    let transcoder = m.enter(|scope| {
        let transcoder = *transcoder.read(scope).try_to::<Embedded<Transcoder>>()?;
        if port.read(scope).is_textual_port() {
            return Err(Exception::error("not a binary port"));
        }
        Ok(transcoder)
    })?;
    let shared = port.shared(m);
    let data = {
        let mut locked = maybe_await!(shared.lock(m))?;
        let data = &mut *locked.data;
        let new_data = PortData {
            inner_port: data.inner_port.take(),
            input_buffer: take(&mut data.input_buffer),
            output_buffer: take(&mut data.output_buffer),
            utf16_endianness: data.utf16_endianness.take(),
            ..*data
        };
        data.transcoded = true;
        new_data
    };
    let shared = PortShared {
        info: PortInfo {
            transcoder: Some(transcoder),
            ..shared.info.clone()
        },
        ops: shared.ops,
        native: shared.native.clone(),
        data: Mutex::new(data),
        owner: parking_lot::Mutex::new(None),
    };

    Ok(m.enter(|scope| {
        let inner = PortInner {
            shared: Arc::new(shared),
            custom: port.read(scope).0.custom.clone(),
        };
        RootedPort::new(scope, Port(Embedded::new(scope, inner)))
    }))
}

#[define(name = "port-has-port-position?", lib = "(rnrs io builtins (6))")]
pub fn port_has_port_position_pred(port: Port) -> bool {
    port.has_port_position()
}

#[maybe_async]
#[define(name = "port-position", lib = "(rnrs io builtins (6))")]
pub fn port_position(m: &mut Mutator, port: RootedPort) -> Result<u64, Exception> {
    maybe_await!(port.get_pos(m))
}

#[define(name = "port-has-set-port-position!?", lib = "(rnrs io builtins (6))")]
pub fn port_has_set_port_position_bang_pred(port: Port) -> bool {
    port.has_set_port_position()
}

#[define(name = "set-port-position!", lib = "(rnrs io builtins (6))")]
pub fn set_port_position_bang<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
    pos: u64,
) -> Result<Known<'gc, ()>, Exception> {
    let pos = Value::new(scope, pos);
    Ok(Known::Slow(apply_outside(
        scope,
        set_pos_outside as MaybeAsyncBridgePtr,
        port,
        [pos],
    )))
}

#[maybe_async]
#[define]
fn set_pos_outside(m: &mut Mutator, #[env] port: RootedPort, pos: u64) -> Result<(), Exception> {
    maybe_await!(port.set_pos(m, pos))
}

#[maybe_async]
#[define(name = "close-port", lib = "(rnrs io builtins (6))")]
pub fn close_port(m: &mut Mutator, port: RootedPort) -> Result<(), Exception> {
    maybe_await!(port.close(m))
}

// TODO: call-with-port

#[define(name = "input-port?", lib = "(rnrs io builtins (6))")]
pub fn input_port_pred(obj: Value) -> bool {
    obj.cast::<Port>().is_some_and(|port| port.is_input_port())
}

#[define(name = "port-eof?", lib = "(rnrs io builtins (6))")]
pub fn port_eof_pred<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
) -> Result<Known<'gc, bool>, Exception> {
    Ok(match buffered!(port, |session| session.peekn_bytes(0))? {
        Some(byte) => Known::Done(byte.is_none()),
        None => Known::Slow(apply_outside(
            scope,
            port_eof_pred_outside as MaybeAsyncBridgePtr,
            port,
            [],
        )),
    })
}

#[maybe_async]
#[define]
fn port_eof_pred_outside(m: &mut Mutator, #[env] port: RootedPort) -> Result<bool, Exception> {
    Ok(maybe_await!(port.lookahead_u8(m))?.is_none())
}

#[maybe_async]
#[define(name = "open-file-input-port", lib = "(rnrs io builtins (6))")]
pub fn open_file_input_port(
    m: &mut Mutator,
    filename: RootedValue,
    file_options: Option<RootedValue>,
    buffer_mode: Option<Symbol>,
    transcoder: Option<RootedValue>,
) -> Result<RootedPort, Exception> {
    maybe_await!(open_file_port(
        m,
        filename,
        file_options,
        buffer_mode,
        transcoder,
        PortKind::Read
    ))
}

#[define(name = "make-custom-binary-input-port", lib = "(rnrs io builtins (6))")]
pub fn make_custom_binary_input_port<'gc>(
    scope: &GcScope<'gc>,
    id: Value<'gc>,
    read: Procedure<'gc>,
    get_position: Value<'gc>,
    set_position: Value<'gc>,
    close: Value<'gc>,
) -> Result<Port<'gc>, Exception> {
    let get_pos = if get_position.is_true() {
        let get_pos: Procedure = get_position.try_into()?;
        Some(get_pos)
    } else {
        None
    };

    let set_pos = if set_position.is_true() {
        let set_pos: Procedure = set_position.try_into()?;
        Some(set_pos)
    } else {
        None
    };

    let close = if close.is_true() {
        let close: Procedure = close.try_into()?;
        Some(close)
    } else {
        None
    };

    Ok(Port::new_custom(
        scope,
        id.to_string(),
        Some(read),
        None,
        get_pos,
        set_pos,
        close,
        BufferMode::Block,
        None,
    ))
}

#[define(name = "standard-input-port", lib = "(rnrs io builtins (6))")]
pub fn standard_input_port<'gc>(scope: &GcScope<'gc>) -> Port<'gc> {
    Port::new(
        scope,
        "<stdin>",
        #[cfg(not(feature = "async"))]
        std::io::stdin(),
        #[cfg(feature = "tokio")]
        tokio::io::stdin(),
        BufferMode::None,
        None,
    )
}

#[define(name = "current-input-port", lib = "(rnrs base builtins (6))")]
pub fn current_input_port<'gc>(exec: &mut Execution<'gc>) -> Port<'gc> {
    exec.current_input_port()
}

#[define(name = "current-output-port", lib = "(rnrs base builtins (6))")]
pub fn current_output_port<'gc>(exec: &mut Execution<'gc>) -> Port<'gc> {
    exec.current_output_port()
}

#[define(name = "current-error-port", lib = "(rnrs base builtins (6))")]
pub fn current_error_port<'gc>(scope: &GcScope<'gc>) -> Port<'gc> {
    Port::new(
        scope,
        "<stderr>",
        #[cfg(not(feature = "async"))]
        std::io::stderr(),
        #[cfg(feature = "tokio")]
        tokio::io::stderr(),
        BufferMode::None,
        Some(Transcoder::native()),
    )
}

// 8.2.8. Binary input

#[define(name = "get-u8", lib = "(rnrs io builtins (6))")]
pub fn get_u8<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
) -> Result<Known<'gc, Value<'gc>>, Exception> {
    Ok(match buffered!(port, |session| session.get_u8())? {
        Some(byte) => Known::Done(OrEof(byte).into_value(scope)),
        None => Known::Slow(apply_outside(
            scope,
            get_u8_outside as MaybeAsyncBridgePtr,
            port,
            [],
        )),
    })
}

#[maybe_async]
#[define]
fn get_u8_outside(m: &mut Mutator, #[env] port: RootedPort) -> Result<OrEof<u8>, Exception> {
    Ok(OrEof(maybe_await!(port.get_u8(m))?))
}

#[define(name = "lookahead-u8", lib = "(rnrs io builtins (6))")]
pub fn lookahead_u8<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
) -> Result<Known<'gc, Value<'gc>>, Exception> {
    Ok(match buffered!(port, |session| session.peekn_bytes(0))? {
        Some(byte) => Known::Done(OrEof(byte).into_value(scope)),
        None => Known::Slow(apply_outside(
            scope,
            lookahead_u8_outside as MaybeAsyncBridgePtr,
            port,
            [],
        )),
    })
}

#[maybe_async]
#[define]
fn lookahead_u8_outside(m: &mut Mutator, #[env] port: RootedPort) -> Result<OrEof<u8>, Exception> {
    Ok(OrEof(maybe_await!(port.lookahead_u8(m))?))
}

// 8.2.9. Textual input

#[define(name = "get-char", lib = "(rnrs io builtins (6))")]
pub fn get_char<'gc>(
    scope: &GcScope<'gc>,
    textual_input_port: Port<'gc>,
) -> Result<Known<'gc, Value<'gc>>, Exception> {
    Ok(
        match buffered!(textual_input_port, |session| session.get_char())? {
            Some(chr) => Known::Done(OrEof(chr).into_value(scope)),
            None => Known::Slow(apply_outside(
                scope,
                get_char_outside as MaybeAsyncBridgePtr,
                textual_input_port,
                [],
            )),
        },
    )
}

#[maybe_async]
#[define]
fn get_char_outside(m: &mut Mutator, #[env] port: RootedPort) -> Result<OrEof<char>, Exception> {
    Ok(OrEof(maybe_await!(port.get_char(m))?))
}

#[define(name = "lookahead-char", lib = "(rnrs io builtins (6))")]
pub fn lookahead_char<'gc>(
    scope: &GcScope<'gc>,
    textual_input_port: Port<'gc>,
) -> Result<Known<'gc, Value<'gc>>, Exception> {
    Ok(
        match buffered!(textual_input_port, |session| session.peekn_chars(0))? {
            Some(chr) => Known::Done(OrEof(chr).into_value(scope)),
            None => Known::Slow(apply_outside(
                scope,
                lookahead_char_outside as MaybeAsyncBridgePtr,
                textual_input_port,
                [],
            )),
        },
    )
}

#[maybe_async]
#[define]
fn lookahead_char_outside(
    m: &mut Mutator,
    #[env] port: RootedPort,
) -> Result<OrEof<char>, Exception> {
    Ok(OrEof(maybe_await!(port.lookahead_char(m))?))
}

#[maybe_async]
#[define(name = "get-string-n", lib = "(rnrs io builtins (6))")]
pub fn get_string_n(
    m: &mut Mutator,
    textual_input_port: RootedPort,
    n: usize,
) -> Result<OrEof<String>, Exception> {
    Ok(OrEof(maybe_await!(textual_input_port.get_string_n(m, n))?))
}

#[maybe_async]
#[define(name = "get-line", lib = "(rnrs io builtins (6))")]
pub fn get_line(
    m: &mut Mutator,
    textual_input_port: RootedPort,
) -> Result<OrEof<String>, Exception> {
    Ok(OrEof(maybe_await!(textual_input_port.get_line(m))?))
}

#[maybe_async]
#[define(name = "get-string-all", lib = "(rnrs io builtins (6))")]
pub fn get_string_all(
    m: &mut Mutator,
    textual_input_port: RootedPort,
) -> Result<OrEof<String>, Exception> {
    Ok(OrEof(maybe_await!(textual_input_port.get_string_all(m))?))
}

#[maybe_async]
#[define(name = "get-datum", lib = "(rnrs io builtins (6))")]
pub fn get_datum(
    m: &mut Mutator,
    textual_input_port: RootedPort,
) -> Result<OrEof<RootedValue>, Exception> {
    let sexpr = maybe_await!(textual_input_port.get_sexpr(m, Span::default()))?;
    Ok(OrEof(sexpr.map(|(syntax, _)| {
        m.enter(|scope| Value::datum_from_syntax(scope, &syntax.read(scope)).root(scope))
    })))
}

// 8.2.10. Output ports

#[define(name = "standard-output-port", lib = "(rnrs io builtins (6))")]
pub fn standard_output_port<'gc>(scope: &GcScope<'gc>) -> Port<'gc> {
    Port::new(
        scope,
        "<stdout>",
        #[cfg(not(feature = "async"))]
        std::io::stdout(),
        #[cfg(feature = "tokio")]
        tokio::io::stdout(),
        BufferMode::None,
        None,
    )
}

// 8.2.10. Output ports

#[define(name = "output-port?", lib = "(rnrs io builtins (6))")]
pub fn output_port_pred(obj: Value) -> bool {
    obj.cast::<Port>().is_some_and(|port| port.is_output_port())
}

#[define(name = "flush-output-port", lib = "(rnrs io builtins (6))")]
pub fn flush_output_port<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    Ok(Known::Slow(apply_outside(
        scope,
        flush_outside as MaybeAsyncBridgePtr,
        port,
        [],
    )))
}

#[maybe_async]
#[define]
fn flush_outside(m: &mut Mutator, #[env] port: RootedPort) -> Result<(), Exception> {
    maybe_await!(port.flush(m))
}

#[define(name = "output-port-buffer-mode", lib = "(rnrs io builtins (6))")]
pub fn output_port_buffer_mode(output_port: Port) -> Symbol {
    output_port.buffer_mode().to_sym()
}

#[maybe_async]
#[define(name = "open-file-output-port", lib = "(rnrs io builtins (6))")]
pub fn open_file_output_port(
    m: &mut Mutator,
    filename: RootedValue,
    file_options: Option<RootedValue>,
    buffer_mode: Option<Symbol>,
    transcoder: Option<RootedValue>,
) -> Result<RootedPort, Exception> {
    maybe_await!(open_file_port(
        m,
        filename,
        file_options,
        buffer_mode,
        transcoder,
        PortKind::Write
    ))
}

#[define(
    name = "make-custom-binary-output-port",
    lib = "(rnrs io builtins (6))"
)]
pub fn make_custom_binary_output_port<'gc>(
    scope: &GcScope<'gc>,
    id: Value<'gc>,
    write: Procedure<'gc>,
    get_position: Value<'gc>,
    set_position: Value<'gc>,
    close: Value<'gc>,
) -> Result<Port<'gc>, Exception> {
    let get_pos = if get_position.is_true() {
        let get_pos: Procedure = get_position.try_into()?;
        Some(get_pos)
    } else {
        None
    };

    let set_pos = if set_position.is_true() {
        let set_pos: Procedure = set_position.try_into()?;
        Some(set_pos)
    } else {
        None
    };

    let close = if close.is_true() {
        let close: Procedure = close.try_into()?;
        Some(close)
    } else {
        None
    };

    Ok(Port::new_custom(
        scope,
        id.to_string(),
        None,
        Some(write),
        get_pos,
        set_pos,
        close,
        BufferMode::Block,
        None,
    ))
}

// 8.2.11. Binary output

#[define(name = "put-u8", lib = "(rnrs io builtins (6))")]
pub fn put_u8<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
    octet: u8,
) -> Result<Known<'gc, ()>, Exception> {
    Ok(
        match buffered!(port, |session| session.put_bytes(&[octet]))? {
            Some(()) => Known::Done(()),
            None => Known::Slow(apply_outside(
                scope,
                put_u8_outside as MaybeAsyncBridgePtr,
                port,
                [Value::immediate_from(octet)],
            )),
        },
    )
}

#[maybe_async]
#[define]
fn put_u8_outside(m: &mut Mutator, #[env] port: RootedPort, octet: u8) -> Result<(), Exception> {
    maybe_await!(port.put_u8(m, octet))
}

#[define(name = "put-bytevector", lib = "(rnrs io builtins (6))")]
pub fn put_bytevector<'gc>(
    port: Port<'gc>,
    bytevector: ByteVector<'gc>,
    start: Option<usize>,
    count: Option<usize>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let slice = {
        let bytevector = bytevector.as_slice();
        match (start, count) {
            (None, _) => bytevector[..].to_vec(),
            (Some(start), None) => {
                if start >= bytevector.len() {
                    return Err(Exception::invalid_index(start, bytevector.len()));
                }
                bytevector[start..].to_vec()
            }
            (Some(start), Some(count)) => {
                if (start + count) >= bytevector.len() {
                    return Err(Exception::invalid_index(start + count, bytevector.len()));
                }
                bytevector[start..(start + count)].to_vec()
            }
        }
    };
    if buffered!(port, |session| session.put_bytes(&slice))?.is_some() {
        return Ok(exec.call_cont([]));
    }
    let scope = &exec.scope();
    let bytes = Value::new(scope, slice);
    Ok(apply_outside(
        scope,
        put_bytes_outside as MaybeAsyncBridgePtr,
        port,
        [bytes],
    ))
}

#[maybe_async]
#[define]
fn put_bytes_outside(
    m: &mut Mutator,
    #[env] port: RootedPort,
    bytes: RootedValue,
) -> Result<(), Exception> {
    let bytes = m.enter(|scope| {
        let bytes: ByteVector = bytes.read(scope).try_into()?;
        Ok::<_, Exception>(bytes.as_slice().to_vec())
    })?;
    maybe_await!(port.put_bytes(m, &bytes))
}

// 8.2.12. Textual output

#[define(name = "put-char", lib = "(rnrs io builtins (6))")]
pub fn put_char<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
    chr: char,
) -> Result<Known<'gc, ()>, Exception> {
    Ok(match buffered!(port, |session| session.put_char(chr))? {
        Some(()) => Known::Done(()),
        None => Known::Slow(apply_outside(
            scope,
            put_char_outside as MaybeAsyncBridgePtr,
            port,
            [Value::immediate_from(chr)],
        )),
    })
}

#[maybe_async]
#[define]
fn put_char_outside(m: &mut Mutator, #[env] port: RootedPort, chr: char) -> Result<(), Exception> {
    maybe_await!(port.put_char(m, chr))
}

#[define(name = "put-string", lib = "(rnrs io builtins (6))")]
pub fn put_string<'gc>(
    port: Port<'gc>,
    string: SchemeString<'gc>,
    start: Option<usize>,
    count: Option<usize>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let string = string.chars().collect::<Vec<_>>();
    let slice = match (start, count) {
        (None, _) => &string[..],
        (Some(start), None) => {
            if start >= string.len() {
                return Err(Exception::invalid_index(start, string.len()));
            }
            &string[start..]
        }
        (Some(start), Some(count)) => {
            if (start + count) >= string.len() {
                return Err(Exception::invalid_index(start + count, string.len()));
            }
            &string[start..(start + count)]
        }
    };
    put_text(port, String::from_iter(slice), exec)
}

/// Writes `text` and returns no values.
fn put_text<'gc>(
    port: Port<'gc>,
    text: String,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    if buffered!(port, |session| session.put_str(&text))?.is_some() {
        return Ok(exec.call_cont([]));
    }
    let scope = &exec.scope();
    let text = Value::new(scope, text);
    Ok(apply_outside(
        scope,
        put_text_outside as MaybeAsyncBridgePtr,
        port,
        [text],
    ))
}

#[maybe_async]
#[define]
fn put_text_outside(
    m: &mut Mutator,
    #[env] port: RootedPort,
    string: RootedValue,
) -> Result<(), Exception> {
    let string = text(m, &string);
    maybe_await!(port.put_str(m, &string))
}

#[define(name = "put-datum", lib = "(rnrs io builtins (6))")]
pub fn put_datum<'gc>(
    scope: &GcScope<'gc>,
    port: Port<'gc>,
    datum: Value<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    let text = format!("{datum:?}");
    if buffered!(port, |session| session.put_str(&text))?.is_some() {
        return Ok(Known::Done(()));
    }
    let text = Value::new(scope, text);
    Ok(Known::Slow(apply_outside(
        scope,
        put_text_outside as MaybeAsyncBridgePtr,
        port,
        [text],
    )))
}

// 8.2.13. Input/output ports

#[maybe_async]
#[define(name = "open-file-input/output-port", lib = "(rnrs io builtins (6))")]
pub fn open_file_input_output_port(
    m: &mut Mutator,
    filename: RootedValue,
    file_options: Option<RootedValue>,
    buffer_mode: Option<Symbol>,
    transcoder: Option<RootedValue>,
) -> Result<RootedPort, Exception> {
    maybe_await!(open_file_port(
        m,
        filename,
        file_options,
        buffer_mode,
        transcoder,
        PortKind::ReadWrite
    ))
}

#[define(
    name = "make-custom-binary-input/output-port",
    lib = "(rnrs io builtins (6))"
)]
pub fn make_custom_binary_input_output_port<'gc>(
    scope: &GcScope<'gc>,
    id: Value<'gc>,
    read: Procedure<'gc>,
    write: Procedure<'gc>,
    get_position: Value<'gc>,
    set_position: Value<'gc>,
    close: Value<'gc>,
) -> Result<Port<'gc>, Exception> {
    let get_pos = if get_position.is_true() {
        let get_pos: Procedure = get_position.try_into()?;
        Some(get_pos)
    } else {
        None
    };

    let set_pos = if set_position.is_true() {
        let set_pos: Procedure = set_position.try_into()?;
        Some(set_pos)
    } else {
        None
    };

    let close = if close.is_true() {
        let close: Procedure = close.try_into()?;
        Some(close)
    } else {
        None
    };

    Ok(Port::new_custom(
        scope,
        id.to_string(),
        Some(read),
        Some(write),
        get_pos,
        set_pos,
        close,
        BufferMode::Block,
        None,
    ))
}

// 8.3. Simple I/O

// eof-object already defined
// eof-object? already defined

/// Applies `open_text_file_outside`. The callers use the port in a continuation, so
/// that an escape can leave their procedure.
fn open_text_file<'gc>(
    filename: Value<'gc>,
    [read, write]: [bool; 2],
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let access = [read, write].map(Value::immediate_from);
    apply_outside(
        scope,
        open_text_file_outside as MaybeAsyncBridgePtr,
        filename,
        access,
    )
}

/// Opens an input port if `read`, else an output port.
#[maybe_async]
#[define]
fn open_text_file_outside(
    m: &mut Mutator,
    #[env] filename: RootedValue,
    read: bool,
    write: bool,
) -> Result<RootedPort, Exception> {
    let filename = text(m, &filename);
    let file = maybe_await!(
        File::options()
            .read(read)
            .write(write)
            .create(!read)
            .truncate(false)
            .open(&filename)
    )
    .map_err(|err| map_io_error_to_condition(&filename, err))?;

    Ok(m.enter(|scope| {
        let port = Port::new_with_flags(
            scope,
            filename,
            file,
            read,
            !read,
            false,
            false,
            true,
            BufferMode::Block,
            Some(Transcoder::native()),
        );
        RootedPort::new(scope, port)
    }))
}

#[define(name = "call-with-input-file", lib = "(rnrs io simple builtins (6))")]
pub fn call_with_input_file<'gc>(
    filename: Value<'gc>,
    proc: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    exec.push_cont([Value::from(proc)], call_with_port_k);
    open_text_file(filename, [true, true], &exec.scope())
}

fn call_with_port_k<'gc>(
    [proc]: [Value<'gc>; 1],
    port: Value<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Result<Application<'gc>, Exception> {
    exec.push_cont([port], close_port_and_call_k);
    Ok(Application::new(proc.try_into()?, [port]))
}

#[define(name = "call-with-output-file", lib = "(rnrs io simple builtins (6))")]
pub fn call_with_output_file<'gc>(
    filename: Value<'gc>,
    proc: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    exec.push_cont([Value::from(proc)], call_with_port_k);
    open_text_file(filename, [false, true], &exec.scope())
}

fn close_port_and_call_k<'gc>(
    env: [Value<'gc>; 1],
    args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [port] = env;

    // Save the values the callee returned so they can be passed to the
    // outer continuation once the port has been closed.
    exec.push_cont([args.0], call_k_with_env);

    Application::new(
        Procedure::new(scope, [], close_port as MaybeAsyncBridgePtr),
        [port],
    )
}

fn call_k_with_env<'gc>(
    env: [Value<'gc>; 1],
    _args: Rest<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Application<'gc> {
    let [args] = env;
    exec.call_cont(Args::from_list(args))
}

// input-port? already defined
// output-port? already defined

#[define(name = "with-input-from-file", lib = "(rnrs io simple builtins (6))")]
pub fn with_input_from_file<'gc>(
    filename: Value<'gc>,
    thunk: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    exec.push_cont([Value::from(thunk)], with_input_from_port_k);
    open_text_file(filename, [true, false], &exec.scope())
}

fn with_input_from_port_k<'gc>(
    [thunk]: [Value<'gc>; 1],
    port: Value<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Result<Application<'gc>, Exception> {
    let port = port.try_into()?;
    with_port(DynStackElem::CurrentInputPort, port, thunk, exec)
}

/// Calls `thunk` with `port` as a current port, and closes the port.
fn with_port<'gc>(
    current: fn(Port<'gc>) -> DynStackElem<'gc>,
    port: Port<'gc>,
    thunk: Value<'gc>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    exec.push_dyn_stack(current(port.clone()));

    // Stack (bottom to top): the outer continuation, pop_dyn_stack (removes the
    // entry of the current port), then close_port_and_call_k (closes the port).
    // The thunk returns to the top.
    exec.push_cont([], pop_dyn_stack);

    exec.push_cont([Value::from(port)], close_port_and_call_k);

    Ok(Application::new(thunk.try_into()?, []))
}

#[define(name = "with-output-to-file", lib = "(rnrs io simple builtins (6))")]
pub fn with_output_to_file<'gc>(
    filename: Value<'gc>,
    thunk: Procedure<'gc>,
    exec: &mut Execution<'gc>,
) -> Application<'gc> {
    exec.push_cont([Value::from(thunk)], with_output_to_port_k);
    open_text_file(filename, [false, true], &exec.scope())
}

fn with_output_to_port_k<'gc>(
    [thunk]: [Value<'gc>; 1],
    port: Value<'gc>,
    exec: &mut Execution<'gc>,
    _scope: &GcScope<'gc>,
) -> Result<Application<'gc>, Exception> {
    let port = port.try_into()?;
    with_port(DynStackElem::CurrentOutputPort, port, thunk, exec)
}

#[maybe_async]
#[define(name = "open-input-file", lib = "(rnrs io simple builtins (6))")]
pub fn open_input_file(m: &mut Mutator, filename: RootedValue) -> Result<RootedPort, Exception> {
    // TODO: This needs to be a text port
    maybe_await!(open_file_port(
        m,
        filename,
        None,
        None,
        None,
        PortKind::Read
    ))
}

#[maybe_async]
#[define(name = "open-output-file", lib = "(rnrs io simple builtins (6))")]
pub fn open_output_file(m: &mut Mutator, filename: RootedValue) -> Result<RootedPort, Exception> {
    maybe_await!(open_file_port(
        m,
        filename,
        None,
        None,
        None,
        PortKind::Write
    ))
}

#[define(name = "read-char", lib = "(rnrs io simple builtins (6))")]
pub fn read_char<'gc>(
    input_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let input_port = input_port.unwrap_or_else(|| exec.current_input_port());
    Ok(match buffered!(input_port, |session| session.get_char())? {
        Some(chr) => exec.call_cont([OrEof(chr).into_value(scope)]),
        None => apply_outside(
            scope,
            get_char_outside as MaybeAsyncBridgePtr,
            input_port,
            [],
        ),
    })
}

#[define(name = "peek-char", lib = "(rnrs io simple builtins (6))")]
pub fn peek_char<'gc>(
    input_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let scope = &exec.scope();
    let input_port = input_port.unwrap_or_else(|| exec.current_input_port());
    Ok(
        match buffered!(input_port, |session| session.peekn_chars(0))? {
            Some(chr) => exec.call_cont([OrEof(chr).into_value(scope)]),
            None => apply_outside(
                scope,
                lookahead_char_outside as MaybeAsyncBridgePtr,
                input_port,
                [],
            ),
        },
    )
}

#[define(name = "read", lib = "(rnrs io simple builtins (6))")]
pub fn read<'gc>(input_port: Option<Port<'gc>>, exec: &mut Execution<'gc>) -> Application<'gc> {
    let input_port = input_port.unwrap_or_else(|| exec.current_input_port());
    let get_datum = Procedure::new(&exec.scope(), [], get_datum as MaybeAsyncBridgePtr);
    Application::new(get_datum, [Value::from(input_port)])
}

#[define(name = "write-char", lib = "(rnrs io simple builtins (6))")]
pub fn write_char<'gc>(
    chr: char,
    output_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let output_port = output_port.unwrap_or_else(|| exec.current_output_port());
    put_text(output_port, chr.to_string(), exec)
}

#[define(name = "newline", lib = "(rnrs io simple builtins (6))")]
pub fn newline<'gc>(
    output_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let output_port = output_port.unwrap_or_else(|| exec.current_output_port());
    put_text(output_port, "\n".to_string(), exec)
}

#[define(name = "display", lib = "(rnrs io simple builtins (6))")]
pub fn display<'gc>(
    obj: Value<'gc>,
    output_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let output_port = output_port.unwrap_or_else(|| exec.current_output_port());
    put_text(output_port, format!("{obj}"), exec)
}

#[define(name = "write", lib = "(rnrs io simple builtins (6))")]
pub fn write<'gc>(
    obj: Value<'gc>,
    output_port: Option<Port<'gc>>,
    exec: &mut Execution<'gc>,
) -> Result<Application<'gc>, Exception> {
    let output_port = output_port.unwrap_or_else(|| exec.current_output_port());
    put_text(output_port, format!("{obj:?}"), exec)
}

// 9. File System

fn text(m: &mut Mutator, value: &RootedValue) -> String {
    m.enter(|scope| value.read(scope).to_string())
}

#[maybe_async]
#[define(name = "file-exists?", lib = "(rnrs files (6))")]
pub fn file_exists_pred(m: &mut Mutator, filename: RootedValue) -> Result<bool, Exception> {
    #[cfg(not(feature = "async"))]
    let try_exists = Path::try_exists;

    #[cfg(feature = "tokio")]
    use tokio::fs::try_exists;

    let filename = text(m, &filename);
    let path = Path::new(&filename);

    maybe_await!(try_exists(path)).map_err(|err| Exception::io_error(format!("{err}")))
}

#[define(name = "delete-file", lib = "(rnrs files (6))")]
pub fn delete_file<'gc>(
    scope: &GcScope<'gc>,
    filename: Value<'gc>,
) -> Result<Known<'gc, ()>, Exception> {
    Ok(Known::Slow(apply_outside(
        scope,
        delete_file_outside as MaybeAsyncBridgePtr,
        filename,
        [],
    )))
}

#[maybe_async]
#[define]
fn delete_file_outside(m: &mut Mutator, #[env] filename: RootedValue) -> Result<(), Exception> {
    #[cfg(not(feature = "async"))]
    use std::fs::remove_file;

    #[cfg(feature = "tokio")]
    use tokio::fs::remove_file;

    let filename = text(m, &filename);
    let path = Path::new(&filename);

    maybe_await!(remove_file(path))
        .map_err(|_| Exception::from((Assertion::new(), IoFilenameError::new(filename))))?;

    Ok(())
}

#[cfg(test)]
#[cfg(not(feature = "async"))]
mod test {
    use super::{Codec, EOF_OBJECT, Execution, FILE_OPTIONS, PortInner, RootedPort};
    use crate::gc::GcScope;
    use crate::runtime::Runtime;
    use crate::{
        gc::{Trace, assert_rooted},
        proc::{BridgePtr, Procedure},
        value::null_pred,
    };
    use scheme_rs::ports::BufferMode;
    use scheme_rs::ports::Cursor;
    use scheme_rs::ports::Port;
    use scheme_rs::ports::Span;
    use scheme_rs::ports::Transcoder;
    use scheme_rs::value::Value;

    #[test]
    fn test_buffer_boundary_eof() {
        Runtime::handle().mutator().enter(|scope| {
            use scheme_rs::syntax::Syntax;

            fn input(mb_char_starts_at: usize) -> String {
                let prefix = "(define x\n  ;; ";
                let mut s = String::from(prefix);
                s.extend(std::iter::repeat_n('A', mb_char_starts_at - prefix.len()));
                s.push('\u{2500}'); // 3 bytes in UTF-8
                s.push_str("\n  1)\n");
                s
            }

            // U+2500 occupies bytes 8190..8193: straddles the 8192 boundary.
            assert!(Syntax::from_str(scope, &input(8190), Some("fail.scm")).is_ok())
        })
    }

    fn line_native_port<'gc>(scope: &GcScope<'gc>, str: &str) -> Port<'gc> {
        Port::new(
            scope,
            "test",
            Cursor::new(str.as_bytes().to_vec()),
            BufferMode::Line,
            Some(Transcoder::native()),
        )
    }

    fn read(text: &str) -> Vec<String> {
        let m = &mut Runtime::handle().mutator();
        let port = m.enter(|scope| RootedPort::new(scope, line_native_port(scope, text)));
        let mut out = Vec::new();
        while let Some((syntax, _)) = port.get_sexpr(m, Span::default()).unwrap() {
            out.push(
                m.enter(|scope| Value::datum_from_syntax(scope, &syntax.read(scope)).to_string()),
            );
        }
        out
    }

    #[test]
    fn line_mode_leading_comment() {
        // Taken from one of the R7RS benches
        assert_eq!(read("; c\n42\n"), ["42"]);
    }

    #[test]
    fn line_mode_no_trailing_newline() {
        assert_eq!(read("42"), ["42"]);
    }

    #[test]
    fn line_mode_several_lines() {
        assert_eq!(read("1\n; c\n2 3\n"), ["1", "2", "3"]);
    }

    #[test]
    fn port_singletons_are_roots() {
        Runtime::handle().mutator().enter(|scope| {
            assert_rooted(scope, "latin-1", Codec::Latin1.to_value(scope));
            assert_rooted(scope, "utf-8", Codec::Utf8.to_value(scope));
            assert_rooted(scope, "utf-16", Codec::Utf16.to_value(scope));
            assert_rooted(scope, "eof", EOF_OBJECT.get(scope));
            assert_rooted(scope, "file options", FILE_OPTIONS.get(scope));
            let stdin = Execution::new(scope).current_input_port();
            assert_rooted(scope, "stdin", stdin);
            let stdout = Execution::new(scope).current_output_port();
            assert_rooted(scope, "stdout", stdout);
        })
    }

    fn custom_port<'gc>(scope: &GcScope<'gc>, read: Procedure<'gc>) -> Port<'gc> {
        let mode = BufferMode::Block;
        Port::new_custom(
            scope,
            "custom",
            Some(read),
            None,
            None,
            None,
            None,
            mode,
            None,
        )
    }

    #[test]
    fn a_port_whose_procedure_refers_to_it_is_collected() {
        use super::Arc;
        use crate::{
            gc::{collect_cycles_outside, init_gc},
            records::{Embeddable, RecordTypeDescriptor, rtd},
            value::Cell,
        };

        #[derive(Trace)]
        struct Canary(#[trace(skip)] Arc<()>);

        unsafe impl Embeddable for Canary {
            type Scoped<'gc> = Self;

            fn rtd<'gc>(scope: &GcScope<'gc>) -> RecordTypeDescriptor<'gc> {
                rtd!(scope, ty: Canary, name: "canary", sealed: true)
            }
        }

        Runtime::handle().mutator().enter(|scope| {
            _ = init_gc();
            let canary = Arc::new(());
            let cell = Cell::new(scope, Value::null());
            let read = Procedure::new(
                scope,
                [
                    cell.clone().into_value(),
                    Value::new(scope, Canary(canary.clone())),
                ],
                null_pred as BridgePtr,
            );
            cell.set(scope, Value::from(custom_port(scope, read)));
            // Promote the cycle to old so backup tracing runs.
            collect_cycles_outside(scope, &cell);
            for _ in 0..3 {
                collect_cycles_outside(scope, &());
            }
            assert_eq!(Arc::strong_count(&canary), 1);
        })
    }

    #[test]
    fn a_port_in_use_traces_its_procedures_and_buffer() {
        Runtime::handle().mutator().enter(|scope| {
            let read = Procedure::new(scope, [], null_pred as BridgePtr);
            let port = custom_port(scope, read.clone());
            let _in_use = port.0.shared.data.lock();
            let mut children = Vec::new();
            unsafe { PortInner::visit_children(&port.0, &mut |child| children.push(child)) };
            assert_eq!(children.len(), 2);
            assert!(children.contains(&unsafe { read.0.as_opaque() }));
        })
    }
}
