//! The dynamic state: the wind list and the handler list.
//!
//! Both are Scheme lists the VM keeps outside the stack, innermost first. A wind record is
//! `(before after . handlers-at-entry)`, so leaving or entering an extent can restore the
//! handlers that were in effect around its `dynamic-wind` call. `WINDPUSH`/`WINDPOP` and
//! `HANDLERPUSH`/`HANDLERPOP` are thin shells over [`wind_push`], [`handler_push`] and
//! [`pop`]; the natives below read and replace the lists whole, which is all the prelude
//! needs to sequence thunks (a native cannot call one). `%dead-winds` also reports the
//! wind list an error-time unwinding began from, so the prelude can tell the extents of the
//! dead evaluation from those an `after` thunk enters for itself.

use crate::gc::Heap;
use crate::rt::prims::{NativeCtx, NativeFn, arg};
use crate::value::Value;
use crate::value::object::Pair;
use crate::vm::error::{VmError, VmErrorKind};

/// The natives this module installs directly after the cell natives; [`UNWIND_DEFS`] holds
/// the one it installs later, after the error natives. Order is append-only. Their `%`
/// names keep them off the public namespace.
pub(crate) const DEFS: &[(&str, usize, Option<usize>, NativeFn)] = &[
    ("%winds", 0, Some(0), n_winds),
    ("%set-winds!", 1, Some(1), n_set_winds),
    ("%handlers", 0, Some(0), n_handlers),
    ("%set-handlers!", 1, Some(1), n_set_handlers),
];

/// The native that reads the wind list an error-time unwinding began from. It follows the
/// error natives in the table, so it is its own list to keep every earlier index where it
/// was.
pub(crate) const UNWIND_DEFS: &[(&str, usize, Option<usize>, NativeFn)] =
    &[("%dead-winds", 0, Some(0), n_dead_winds)];

/// `winds` with the record `(before after . handlers)` consed on.
pub fn wind_push(
    heap: &mut Heap,
    winds: Value,
    handlers: Value,
    before: Value,
    after: Value,
) -> Value {
    let rest = heap.cons(after, handlers);
    let record = heap.cons(before, rest);
    heap.cons(record, winds)
}

/// `handlers` with `handler` consed on.
pub fn handler_push(heap: &mut Heap, handlers: Value, handler: Value) -> Value {
    heap.cons(handler, handlers)
}

/// The tail of a dynamic-state list. An empty one is a malformed program rather than a ruse
/// fault, since the prelude pairs every push with its pop, so it rejects, naming `op`.
pub fn pop(heap: &Heap, list: Value, op: &'static str) -> Result<Value, VmError> {
    match heap.get::<Pair>(list) {
        Some(pair) => Ok(pair.cdr),
        None => VmErrorKind::Rejected {
            message: format!("{op} with nothing to pop"),
        }
        .err(),
    }
}

fn n_winds(ctx: &mut NativeCtx<'_>, _args: &[Value]) -> Result<Value, VmError> {
    Ok(*ctx.winds)
}

fn n_set_winds(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    *ctx.winds = arg(args, 0);
    Ok(Value::UNSPECIFIED)
}

fn n_handlers(ctx: &mut NativeCtx<'_>, _args: &[Value]) -> Result<Value, VmError> {
    Ok(*ctx.handlers)
}

fn n_set_handlers(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    *ctx.handlers = arg(args, 0);
    Ok(Value::UNSPECIFIED)
}

fn n_dead_winds(ctx: &mut NativeCtx<'_>, _args: &[Value]) -> Result<Value, VmError> {
    Ok(ctx.dead_winds)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rt::pairs::{car, cdr};

    #[test]
    fn a_wind_record_keeps_the_handlers_it_was_made_under() {
        let mut heap = Heap::new();
        let handlers = heap.cons(Value::TRUE, Value::NIL);
        let (before, after) = (Value::fixnum(1).unwrap(), Value::fixnum(2).unwrap());
        let outer = wind_push(&mut heap, Value::NIL, Value::NIL, before, after);
        let winds = wind_push(&mut heap, outer, handlers, after, before);

        let record = car(&heap, winds).unwrap();
        assert_eq!(car(&heap, record).unwrap(), after);
        let rest = cdr(&heap, record).unwrap();
        assert_eq!(car(&heap, rest).unwrap(), before);
        assert_eq!(cdr(&heap, rest).unwrap(), handlers);
        // The list grows at its head and shares the older records, which rewinding relies on
        // to find a common tail by identity.
        assert_eq!(pop(&heap, winds, "WINDPOP").unwrap(), outer);
        assert_eq!(pop(&heap, outer, "WINDPOP").unwrap(), Value::NIL);
    }

    #[test]
    fn pushing_a_handler_conses_it_onto_the_list() {
        let mut heap = Heap::new();
        let (outer, inner) = (Value::fixnum(1).unwrap(), Value::fixnum(2).unwrap());
        let one = handler_push(&mut heap, Value::NIL, outer);
        let two = handler_push(&mut heap, one, inner);
        assert_eq!(car(&heap, two).unwrap(), inner);
        assert_eq!(pop(&heap, two, "HANDLERPOP").unwrap(), one);
        assert_eq!(car(&heap, one).unwrap(), outer);
    }

    #[test]
    fn popping_an_empty_list_rejects_by_name() {
        let heap = Heap::new();
        let err = pop(&heap, Value::NIL, "WINDPOP").unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::Rejected {
                message: "WINDPOP with nothing to pop".to_string()
            }
        );
    }
}
