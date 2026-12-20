//! R6RS sorting procedures

use std::{mem, ops::ControlFlow};

use crate::{
    Result,
    cps::PrimOp,
    exceptions::Exception,
    lists::List,
    num::{NumberInner, NumberRepr, SimpleNumber},
    proc::{Application, Args, ContBarrier, Procedure},
    records::Embedded,
    registry::define,
    value::{UnpackedValue, Value},
    vectors::Vector,
};

#[define(lib = "(rnrs sorting (6))")]
pub fn list_sort(comparator: Procedure, list: List, barrier: &mut ContBarrier) -> Application {
    barrier.push_cont(
        [],
        |[]: [Value; 0], sorted: Vector, barrier: &mut ContBarrier| {
            // Convert the sorted vector back to a list
            barrier.call_cont(Args::pack([sorted.to_list_mut()]))
        },
    );
    sort(comparator, Vector::mutable(list.into_vec()), barrier)
}

#[define(lib = "(rnrs sorting (6))")]
pub fn vector_sort(comparator: Procedure, vec: Vector, barrier: &mut ContBarrier) -> Application {
    sort(comparator, Vector::mutable(vec.clone_inner_vec()), barrier)
}

#[define(name = "vector-sort!", lib = "(rnrs sorting (6))")]
pub fn vector_sort_bang(
    comparator: Procedure,
    vec: Vector,
    barrier: &mut ContBarrier,
) -> Result<Application> {
    if !vec.0.mutable {
        return Err(Exception::error("vector is immutable"));
    }
    barrier.push_cont([], |[]: [Value; 0], _: Value, barrier: &mut ContBarrier| {
        // Discard the returned vector, we wrote to it in-place
        barrier.call_cont(Args::empty())
    });
    Ok(sort(comparator, vec, barrier))
}

fn sort(comparator: Procedure, vec: Vector, barrier: &mut ContBarrier) -> Application {
    if sort_fast(&comparator, &vec) {
        barrier.call_cont(Args::pack([Value::from(vec)]))
    } else {
        let buf = Vector::mutable(vec.clone_inner_vec());
        sort_k(
            [Value::from(comparator), Value::from(vec), Value::from(buf)],
            1,
            0,
            1,
            None,
            barrier,
        )
    }
}

#[derive(Copy, Clone)]
enum VecKind {
    Fixnums,
    Exactnums,
    NonNanFlonums,
    Strings,
    Unknown,
    Empty,
}

impl VecKind {
    fn new(vals: &[Value]) -> Self {
        vals.iter()
            .try_fold(None, |kind, next| {
                // Check for numbers first:
                if let UnpackedValue::Number(num) = &*next.unpacked_ref() {
                    match &num.0 {
                        NumberRepr::ImmFixnum(_) if matches!(kind, None | Some(Self::Fixnums)) => {
                            ControlFlow::Continue(Some(Self::Fixnums))
                        }
                        NumberRepr::ImmFixnum(_) if matches!(kind, Some(Self::Exactnums)) => {
                            ControlFlow::Continue(Some(Self::Exactnums))
                        }
                        // Immediate flonums cannot be NaN
                        NumberRepr::ImmFlonum(flo)
                            if matches!(kind, None | Some(Self::NonNanFlonums)) =>
                        {
                            ControlFlow::Continue(Some(Self::NonNanFlonums))
                        }
                        NumberRepr::Heap(inner) => match inner.as_ref() {
                            NumberInner::Simple(SimpleNumber::Fixnum(_))
                                if matches!(kind, None | Some(Self::Fixnums)) =>
                            {
                                ControlFlow::Continue(Some(Self::Fixnums))
                            }
                            NumberInner::Simple(SimpleNumber::Fixnum(_))
                                if matches!(kind, Some(Self::Exactnums)) =>
                            {
                                ControlFlow::Continue(Some(Self::Exactnums))
                            }
                            NumberInner::Simple(SimpleNumber::Flonum(flo)) => {
                                if !flo.is_nan() && matches!(kind, None | Some(Self::NonNanFlonums))
                                {
                                    ControlFlow::Continue(Some(Self::NonNanFlonums))
                                } else {
                                    ControlFlow::Break(())
                                }
                            }
                            NumberInner::Simple(_)
                                if matches!(
                                    kind,
                                    None | Some(Self::Fixnums) | Some(Self::Exactnums)
                                ) =>
                            {
                                ControlFlow::Continue(Some(Self::Exactnums))
                            }
                            _ => ControlFlow::Break(()),
                        },
                        _ => ControlFlow::Break(()),
                    }
                } else if next.is_a::<Embedded<String>>()
                    && matches!(kind, None | Some(Self::Strings))
                {
                    ControlFlow::Continue(Some(Self::Strings))
                } else {
                    ControlFlow::Break(())
                }
            })
            .continue_ok()
            .unwrap_or(Some(Self::Unknown))
            .unwrap_or(Self::Empty)
    }
}

/// Call out to Rust's builtin sorting functions if we can; the comparator is
/// well-known (and therefore well behaved), and all of the values are a
/// consistent type that can be compared.
fn sort_fast(comparator: &Procedure, vec: &Vector) -> bool {
    let Some(primop) = comparator.to_primop() else {
        return false;
    };

    let mut vec = vec.0.vec.write();
    let vec_kind = VecKind::new(&vec);

    let ascending = match (primop, vec_kind) {
        (
            PrimOp::Less | PrimOp::LessEqual,
            VecKind::Fixnums | VecKind::Exactnums | VecKind::NonNanFlonums,
        ) => true,
        (
            PrimOp::Greater | PrimOp::GreaterEqual,
            VecKind::Fixnums | VecKind::Exactnums | VecKind::NonNanFlonums,
        ) => false,
        (PrimOp::StrLess | PrimOp::StrLessEqual, VecKind::Strings) => true,
        (PrimOp::StrGreater | PrimOp::StrGreaterEqual, VecKind::Strings) => false,
        _ => return false,
    };

    match vec_kind {
        VecKind::Fixnums => {
            let mut fixnum_vec = vec
                .iter()
                .map(|value| value.cast::<i64>().unwrap())
                .collect::<Vec<_>>();
            fixnum_vec.sort_unstable_by(|a, b| if ascending { a.cmp(b) } else { b.cmp(a) });
            for (slot, new_value) in vec.iter_mut().zip(fixnum_vec) {
                *slot = Value::from(new_value);
            }
            true
        }
        VecKind::Exactnums | VecKind::NonNanFlonums => {
            vec.sort_by(|a, b| {
                let a = a.unpacked_ref();
                let b = b.unpacked_ref();
                let (UnpackedValue::Number(a), UnpackedValue::Number(b)) = (&*a, &*b) else {
                    unreachable!()
                };
                if ascending {
                    a.partial_cmp(b).unwrap()
                } else {
                    b.partial_cmp(a).unwrap()
                }
            });
            true
        }
        VecKind::Strings => {
            vec.sort_by(|a, b| {
                let a = a.cast::<Embedded<String>>().unwrap();
                let b = b.cast::<Embedded<String>>().unwrap();
                if ascending { a.cmp(&*b) } else { b.cmp(&*a) }
            });
            true
        }
        VecKind::Empty => true,
        VecKind::Unknown => false,
    }
}

/// Bottom-up merge sort implemented as a state machine to allow for call/cc to
/// be embedded in the comparator.
fn sort_k(
    env: [Value; 3],
    mut width: usize,
    mut i: usize,
    mut j: usize,
    mut comparison_result: Option<bool>,
    barrier: &mut ContBarrier,
) -> Application {
    let [comparator, vec, buf] = &env;
    let pending_comparison = {
        let vec = vec.cast::<Vector>().unwrap();
        let buf = buf.cast::<Vector>().unwrap();
        let mut vec = vec.0.vec.write();
        let mut buf = buf.0.vec.write();
        let len = vec.len();
        loop {
            let flipped = width.trailing_zeros() % 2 == 1;
            if width >= len {
                if flipped {
                    mem::swap(&mut *vec, &mut *buf);
                }
                break None;
            }
            let (src, dst) = if flipped {
                (&mut *buf, &mut *vec)
            } else {
                (&mut *vec, &mut *buf)
            };
            let low = i - i % (2 * width);
            let mid = (low + width).min(len);
            let hi = (low + 2 * width).min(len);
            let k = i + j - mid;
            match comparison_result.take() {
                Some(true) => {
                    mem::swap(&mut dst[k], &mut src[j]);
                    j += 1;
                }
                Some(false) => {
                    mem::swap(&mut dst[k], &mut src[i]);
                    i += 1;
                }
                None if i < mid && j < hi => {
                    break Some([src[j].clone(), src[i].clone()]);
                }
                None => {
                    let split = k + (mid - i);
                    dst[k..split].swap_with_slice(&mut src[i..mid]);
                    dst[split..hi].swap_with_slice(&mut src[j..hi]);
                    i = hi;
                    if i >= len {
                        i = 0;
                        width *= 2;
                    }
                    j = (i + width).min(len);
                }
            }
        }
    };

    if let Some(pair) = pending_comparison {
        let comparator_proc = comparator.cast::<Procedure>().unwrap();
        let [comparator, vec, buf] = env;
        comparator_proc.call_with_cont(
            Args::pack(pair),
            [
                comparator,
                vec,
                buf,
                Value::from(width),
                Value::from(i),
                Value::from(j),
            ],
            |env: [Value; 6], comparison_result: bool, barrier: &mut ContBarrier| {
                let [comparator, vec, buf, state @ ..] = env;
                let [width, i, j] = state.map(|x| x.cast().unwrap());
                sort_k(
                    [comparator, vec, buf],
                    width,
                    i,
                    j,
                    Some(comparison_result),
                    barrier,
                )
            },
            barrier,
        )
    } else {
        let [_, vec, _] = env;
        barrier.call_cont(Args::pack([vec]))
    }
}
