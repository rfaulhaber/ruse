//! Error objects and the natives around `raise`.
//!
//! `raise`, `raise-continuable`, `with-exception-handler` and `error` are prelude code, since
//! calling a handler needs the dispatch loop; what a native can do is build an error object,
//! read one back, and say what an unhandled object was. `%uncaught` is the end of the line:
//! it is where a raise that no handler took stops the evaluation.

use crate::gc::Heap;
use crate::rt::prims::{NativeCtx, NativeFn, arg};
use crate::rt::write::{self, Style};
use crate::rt::wrong_type;
use crate::value::Value;
use crate::value::object::{ErrorKind, ErrorObject};
use crate::vm::error::{VmError, VmErrorKind};

/// The natives this module installs, after the dynamic-state ones. Order is append-only.
/// The `%` ones are the prelude's own.
pub(crate) const DEFS: &[(&str, usize, Option<usize>, NativeFn)] = &[
    ("error-object?", 1, Some(1), n_error_object_p),
    ("error-object-message", 1, Some(1), n_error_object_message),
    (
        "error-object-irritants",
        1,
        Some(1),
        n_error_object_irritants,
    ),
    ("read-error?", 1, Some(1), n_read_error_p),
    ("file-error?", 1, Some(1), n_file_error_p),
    ("%make-error-object", 2, Some(2), n_make_error_object),
    ("%uncaught", 1, Some(1), n_uncaught),
];

/// What an uncaught `obj` says. An error object: its message in display style, then each
/// irritant in write style, space-separated. Anything else: `uncaught exception: ` and
/// the object in write style.
pub fn describe(heap: &Heap, obj: Value) -> String {
    match heap.get::<ErrorObject>(obj) {
        Some(e) => write::error_description(heap, e),
        None => format!(
            "uncaught exception: {}",
            write::value_to_string(heap, obj, Style::Write)
        ),
    }
}

/// The error object `v` is, or the type error `op` reports.
fn error_object<'h>(
    heap: &'h Heap,
    op: &'static str,
    v: Value,
) -> Result<&'h ErrorObject, VmError> {
    heap.get::<ErrorObject>(v)
        .ok_or_else(|| wrong_type(heap, op, "an error object", v))
}

fn n_error_object_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(
        ctx.heap.get::<ErrorObject>(arg(args, 0)).is_some(),
    ))
}

fn n_error_object_message(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(error_object(ctx.heap, "error-object-message", arg(args, 0))?.message)
}

fn n_error_object_irritants(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(error_object(ctx.heap, "error-object-irritants", arg(args, 0))?.irritants)
}

/// Whether `v` is an error object of `kind`; anything else is simply not.
fn is_kind(heap: &Heap, v: Value, kind: ErrorKind) -> Value {
    Value::boolean(heap.get::<ErrorObject>(v).is_some_and(|e| e.kind == kind))
}

fn n_read_error_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(is_kind(ctx.heap, arg(args, 0), ErrorKind::Read))
}

fn n_file_error_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(is_kind(ctx.heap, arg(args, 0), ErrorKind::File))
}

/// What `error` builds: the irritant list is the one its rest parameter collected.
fn n_make_error_object(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(ctx
        .heap
        .error_object(arg(args, 0), arg(args, 1), ErrorKind::User, None))
}

/// The error object for a VM fault: kind `Vm`, the fault's text as its message, no irritants,
/// and the fault itself as its source, so that one no handler takes reaches the embedder as
/// the error it was.
pub(crate) fn from_vm_error(heap: &mut Heap, e: VmError) -> Value {
    let message = heap.string(e.kind.to_string());
    heap.error_object(message, Value::NIL, ErrorKind::Vm, Some(Box::new(e)))
}

/// A raise no handler took ends the evaluation: as the VM fault the object carries, marked
/// as already offered, or else as `Uncaught` describing the object.
fn n_uncaught(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let obj = arg(args, 0);
    if let Some(source) = ctx
        .heap
        .get::<ErrorObject>(obj)
        .and_then(|e| e.source.as_deref())
    {
        return Err(VmError {
            offered: true,
            ..source.clone()
        });
    }
    VmErrorKind::Uncaught {
        description: describe(ctx.heap, obj),
    }
    .err()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rt::prims::{NativeImpl, PrimTable, install};
    use crate::vm::globals::Globals;

    fn fix(n: i64) -> Value {
        Value::fixnum(n).unwrap()
    }

    fn boot() -> (PrimTable, Heap, Globals) {
        let mut prims = PrimTable::default();
        let mut heap = Heap::new();
        let mut globals = Globals::default();
        install(&mut prims, &mut heap, &mut globals);
        (prims, heap, globals)
    }

    fn call(
        (prims, heap, globals): &mut (PrimTable, Heap, Globals),
        name: &str,
        args: &[Value],
    ) -> Result<Value, VmError> {
        let mut sink = Vec::new();
        let (mut winds, mut handlers) = (Value::NIL, Value::NIL);
        let (_, def) = prims.lookup(name).unwrap();
        let mut ctx = NativeCtx {
            heap,
            out: &mut sink,
            globals,
            winds: &mut winds,
            handlers: &mut handlers,
            dead_winds: Value::NIL,
        };
        let NativeImpl::One(func) = def.func else {
            panic!("{name} returns several values");
        };
        func(&mut ctx, args)
    }

    #[test]
    fn an_error_object_describes_its_message_and_irritants() {
        let mut boot = boot();
        let heap = &mut boot.1;
        let message = heap.string("bad thing:");
        let quoted = heap.string("str");
        let sym = heap.symbol("foo");
        let tail = heap.cons(sym, Value::NIL);
        let mid = heap.cons(quoted, tail);
        let irritants = heap.cons(fix(42), mid);
        let e = call(&mut boot, "%make-error-object", &[message, irritants]).unwrap();

        assert_eq!(describe(&boot.1, e), "bad thing: 42 \"str\" foo");
        let bare = call(&mut boot, "%make-error-object", &[message, Value::NIL]).unwrap();
        assert_eq!(describe(&boot.1, bare), "bad thing:");
        // Anything else is reported by what it is, in write style.
        let s = boot.1.string("s");
        assert_eq!(describe(&boot.1, s), "uncaught exception: \"s\"");
        assert_eq!(describe(&boot.1, fix(7)), "uncaught exception: 7");
    }

    #[test]
    fn accessors_read_an_error_object_and_refuse_anything_else() {
        let mut boot = boot();
        let message = boot.1.string("m");
        let irritants = boot.1.cons(fix(1), Value::NIL);
        let e = call(&mut boot, "%make-error-object", &[message, irritants]).unwrap();

        assert_eq!(call(&mut boot, "error-object?", &[e]).unwrap(), Value::TRUE);
        assert_eq!(
            call(&mut boot, "error-object?", &[fix(1)]).unwrap(),
            Value::FALSE
        );
        assert_eq!(
            call(&mut boot, "error-object-message", &[e]).unwrap(),
            message
        );
        assert_eq!(
            call(&mut boot, "error-object-irritants", &[e]).unwrap(),
            irritants
        );
        let err = call(&mut boot, "error-object-message", &[fix(1)]).unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::WrongType {
                op: "error-object-message",
                expected: "an error object",
                got: "number"
            }
        );
    }

    #[test]
    fn the_kind_predicates_answer_from_the_kind() {
        let mut boot = boot();
        let kinds = [
            ErrorKind::User,
            ErrorKind::File,
            ErrorKind::Read,
            ErrorKind::Vm,
        ];
        for kind in kinds {
            let e = boot.1.error_object(Value::FALSE, Value::NIL, kind, None);
            let read = call(&mut boot, "read-error?", &[e]).unwrap();
            let file = call(&mut boot, "file-error?", &[e]).unwrap();
            assert_eq!(read, Value::boolean(kind == ErrorKind::Read), "{kind:?}");
            assert_eq!(file, Value::boolean(kind == ErrorKind::File), "{kind:?}");
        }
        for not_an_error in [fix(1), Value::NIL] {
            for name in ["read-error?", "file-error?"] {
                assert_eq!(
                    call(&mut boot, name, &[not_an_error]).unwrap(),
                    Value::FALSE
                );
            }
        }
    }

    #[test]
    fn uncaught_always_fails_with_the_description() {
        let mut boot = boot();
        let err = call(&mut boot, "%uncaught", &[fix(42)]).unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::Uncaught {
                description: "uncaught exception: 42".to_string()
            }
        );
        assert_eq!(err.to_string(), "uncaught exception: 42");
    }

    #[test]
    fn a_vm_fault_ends_a_raise_as_itself_and_marked_offered() {
        let mut boot = boot();
        let fault = VmError::new(VmErrorKind::DivisionByZero { op: "/" })
            .with_span(crate::span::Span::new(3, 7));
        let e = from_vm_error(&mut boot.1, fault.clone());

        let obj = boot.1.get::<ErrorObject>(e).unwrap();
        assert_eq!((obj.kind, obj.irritants), (ErrorKind::Vm, Value::NIL));
        assert_eq!(describe(&boot.1, e), "/: division by zero");

        let ended = call(&mut boot, "%uncaught", &[e]).unwrap_err();
        assert_eq!(ended, fault);
        assert!(ended.offered && !fault.offered);
    }

    /// The reason the printer walks an error object rather than recursing into `describe`.
    #[test]
    fn a_deep_chain_of_error_objects_prints_without_recursing() {
        const DEPTH: usize = if cfg!(miri) { 200 } else { 100_000 };
        let mut heap = Heap::new();
        let message = heap.string("m");
        let mut e = heap.error_object(message, Value::NIL, ErrorKind::User, None);
        for _ in 0..DEPTH {
            let irritants = heap.cons(e, Value::NIL);
            e = heap.error_object(message, irritants, ErrorKind::User, None);
        }
        let text = write::value_to_string(&heap, e, Style::Write);
        assert!(text.starts_with("#<error m #<error m #<error m"));
        assert!(text.ends_with(">>"));
        assert_eq!(text.matches("#<error ").count(), DEPTH + 1);
        assert_eq!(text, write::value_to_string(&heap, e, Style::Display));
        assert_eq!(describe(&heap, e).matches("#<error ").count(), DEPTH);
    }
}
