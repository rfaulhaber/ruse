//! The native-function table: the `PRIMCALL` bridge, and the M3 primitive set.
//!
//! Decision G's three stdlib layers meet here. A primitive is a plain Rust `fn` in a
//! per-VM table; `PRIMCALL C` indexes the table directly for a native that returns one
//! value, and every entry is *also* installed as a global bound to a
//! [`NativeProc`](crate::value::object::NativeProc) value, so primitives are first-class:
//! `((if #f + *) 3 4)` works because `+` and `*` are ordinary values that `CALL` knows how
//! to invoke framelessly. A native that returns several values is reached only through
//! `CALL`, whose result count shapes what it delivers.
//!
//! Natives run entirely between safepoints — nothing a native does can trigger a
//! collection, so plain `Value` locals inside one are safe without pinning. (The pin
//! stack exists for the day that changes.)
//!
//! The table's index order is not frozen: nothing serializes bytecode yet, so `PRIMCALL`
//! operands never outlive the process that compiled them. Freezing becomes necessary the
//! day compiled prototypes are written to disk — noted in the M3 open questions.

use std::collections::HashMap;
use std::io::Write;

use crate::gc::Heap;
use crate::rt;
use crate::rt::write::Style;
use crate::value::Value;
use crate::value::layout::HeapTag;
use crate::value::object::UpvalueCell;
use crate::vm::error::{VmError, VmErrorKind};
use crate::vm::globals::{Globals, alias};

/// What a native runs against: the heap, the VM's output sink, the global table, and the
/// wind and handler lists, which only the prelude's private natives touch.
pub struct NativeCtx<'a> {
    pub heap: &'a mut Heap,
    pub out: &'a mut dyn Write,
    pub globals: &'a mut Globals,
    /// The wind list. Crate-private, like `handlers` and `dead_winds`: error-time unwinding and
    /// `raise` trust these to be the lists the prelude built, so a non-list written from
    /// outside would fault the VM on every offer of that fault to a handler, forever. Only
    /// `rt::dynamic` replaces them.
    pub(crate) winds: &'a mut Value,
    /// The handler stack; see `winds`.
    pub(crate) handlers: &'a mut Value,
    /// The wind list the current error-time unwinding run began from, or `'()` outside one.
    /// Read-only: only the VM sets it.
    pub(crate) dead_winds: Value,
}

/// A native primitive: a plain function pointer, so the table stays `Copy`-cheap and a
/// future JIT can call entries directly.
pub type NativeFn = fn(&mut NativeCtx<'_>, &[Value]) -> Result<Value, VmError>;

/// A native that returns any number of values: `values`, `floor/` and the like. They are
/// delivered the way a Scheme procedure's `RETURN` delivers them.
pub type NativeManyFn = fn(&mut NativeCtx<'_>, &[Value]) -> Result<Vec<Value>, VmError>;

/// A table entry's function, by how many values it returns.
#[derive(Clone, Copy)]
pub enum NativeImpl {
    One(NativeFn),
    Many(NativeManyFn),
}

/// One table entry.
pub struct PrimDef {
    pub name: String,
    pub min_args: usize,
    /// `None` = variadic.
    pub max_args: Option<usize>,
    pub func: NativeImpl,
}

impl PrimDef {
    /// Whether the native may return other than one value. `PRIMCALL` delivers exactly
    /// one, so such a native always compiles to a real `CALL`.
    pub fn returns_many(&self) -> bool {
        matches!(self.func, NativeImpl::Many(_))
    }

    /// Human text for an arity: "2", "at least 1", "1 to 2".
    pub fn expected_text(min: usize, max: Option<usize>) -> String {
        match max {
            Some(max) if max == min => min.to_string(),
            Some(max) => format!("{min} to {max}"),
            None => format!("at least {min}"),
        }
    }
}

/// The per-VM native-function table.
#[derive(Default)]
pub struct PrimTable {
    defs: Vec<PrimDef>,
    by_name: HashMap<String, u32>,
}

impl PrimTable {
    /// Append a definition; its index is stable for the life of the VM.
    pub fn register(&mut self, def: PrimDef) -> u32 {
        let index = u32::try_from(self.defs.len()).unwrap_or(u32::MAX);
        self.by_name.insert(def.name.clone(), index);
        self.defs.push(def);
        index
    }

    /// The entry at `index`.
    pub fn get(&self, index: u32) -> Option<&PrimDef> {
        self.defs.get(index as usize)
    }

    /// The entry named `name`, with its index — the compiler's `PRIMCALL` lookup.
    pub fn lookup(&self, name: &str) -> Option<(u32, &PrimDef)> {
        let index = *self.by_name.get(name)?;
        Some((index, self.defs.get(index as usize)?))
    }

    /// How many entries exist.
    pub fn len(&self) -> usize {
        self.defs.len()
    }

    /// Whether the table is empty.
    pub fn is_empty(&self) -> bool {
        self.defs.is_empty()
    }
}

/// Install the primitive set: register each native and bind it as a pristine global, under
/// its reserved alias for the prelude and under its public name for everyone else.
pub fn install(prims: &mut PrimTable, heap: &mut Heap, globals: &mut Globals) {
    let defs: &[(&str, usize, Option<usize>, NativeFn)] = &[
        ("+", 0, None, n_add),
        ("-", 1, None, n_sub),
        ("*", 0, None, n_mul),
        ("=", 2, None, n_num_eq),
        ("<", 2, None, n_lt),
        ("<=", 2, None, n_le),
        (">", 2, None, n_gt),
        (">=", 2, None, n_ge),
        ("cons", 2, Some(2), n_cons),
        ("car", 1, Some(1), n_car),
        ("cdr", 1, Some(1), n_cdr),
        ("set-car!", 2, Some(2), n_set_car),
        ("set-cdr!", 2, Some(2), n_set_cdr),
        ("list", 0, None, n_list),
        ("eq?", 2, Some(2), n_eq),
        ("eqv?", 2, Some(2), n_eqv),
        ("equal?", 2, Some(2), n_equal),
        ("not", 1, Some(1), n_not),
        ("null?", 1, Some(1), n_null_p),
        ("pair?", 1, Some(1), n_pair_p),
        ("boolean?", 1, Some(1), n_boolean_p),
        ("symbol?", 1, Some(1), n_symbol_p),
        ("string?", 1, Some(1), n_string_p),
        ("char?", 1, Some(1), n_char_p),
        ("number?", 1, Some(1), n_number_p),
        ("integer?", 1, Some(1), n_integer_p),
        ("procedure?", 1, Some(1), n_procedure_p),
        ("vector?", 1, Some(1), n_vector_p),
        ("zero?", 1, Some(1), n_zero_p),
        ("vector-ref", 2, Some(2), n_vector_ref),
        ("vector-set!", 3, Some(3), n_vector_set),
        ("make-vector", 1, Some(2), n_make_vector),
        ("display", 1, Some(1), n_display),
        ("write", 1, Some(1), n_write),
        ("newline", 0, Some(0), n_newline),
        // M4 additions, appended so earlier PRIMCALL indices stay put (the order is not
        // frozen, but stable indices keep snapshot diffs about what actually changed).
        ("append", 0, None, n_append),
        ("list->vector", 1, Some(1), n_list_to_vector),
    ];
    let many_defs: &[(&str, usize, Option<usize>, NativeManyFn)] = &[("values", 0, None, n_values)];
    // M7's list procedures, appended after the multi-valued natives.
    let list_defs: &[(&str, usize, Option<usize>, NativeFn)] = &[
        ("length", 1, Some(1), n_length),
        ("reverse", 1, Some(1), n_reverse),
        ("cadr", 1, Some(1), n_cadr),
        ("cddr", 1, Some(1), n_cddr),
        ("assq", 2, Some(2), n_assq),
    ];
    // The cell natives behind boxed variables. The compiler reaches them by table index;
    // their `%` names keep them off the public namespace.
    let cell_defs: &[(&str, usize, Option<usize>, NativeFn)] = &[
        ("%make-cell", 1, Some(1), n_make_cell),
        ("%cell-ref", 1, Some(1), n_cell_ref),
        ("%cell-set!", 2, Some(2), n_cell_set),
    ];
    // The numeric surface follows the literal table so every earlier index stays put, and
    // the natives that return several values come after it.
    let one = defs
        .iter()
        .chain(rt::numeric::DEFS)
        .map(|&(name, min, max, func)| (name, min, max, NativeImpl::One(func)));
    let many = many_defs
        .iter()
        .chain(rt::numeric::MANY_DEFS)
        .map(|&(name, min, max, func)| (name, min, max, NativeImpl::Many(func)));
    let lists = list_defs
        .iter()
        .map(|&(name, min, max, func)| (name, min, max, NativeImpl::One(func)));
    let cells = cell_defs
        .iter()
        .map(|&(name, min, max, func)| (name, min, max, NativeImpl::One(func)));
    let dynamics = rt::dynamic::DEFS
        .iter()
        .chain(rt::errors::DEFS)
        .chain(rt::dynamic::UNWIND_DEFS)
        .map(|&(name, min, max, func)| (name, min, max, NativeImpl::One(func)));
    for (name, min, max, func) in one.chain(many).chain(lists).chain(cells).chain(dynamics) {
        let index = prims.register(PrimDef {
            name: name.to_string(),
            min_args: min,
            max_args: max,
            func,
        });
        let proc = heap.native_proc(name, index);
        let reserved = heap.symbol(&alias(name));
        globals.define_builtin(reserved, proc);
        // A `%` name is private to the prelude and has only its alias.
        if !name.starts_with('%') {
            let sym = heap.symbol(name);
            globals.define_builtin(sym, proc);
        }
    }
}

// ---------------------------------------------------------------- helpers

/// Argument access that cannot panic: arity was validated before dispatch, so a miss is
/// unreachable, and `undefined` errors loudly downstream if it ever is not.
pub(super) fn arg(args: &[Value], i: usize) -> Value {
    args.get(i).copied().unwrap_or(Value::UNDEFINED)
}

fn chain(
    ctx: &NativeCtx<'_>,
    args: &[Value],
    pred: fn(&Heap, Value, Value) -> Result<bool, VmError>,
) -> Result<Value, VmError> {
    for pair in args.windows(2) {
        if !pred(ctx.heap, arg(pair, 0), arg(pair, 1))? {
            return Ok(Value::FALSE);
        }
    }
    Ok(Value::TRUE)
}

fn emit(ctx: &mut NativeCtx<'_>, text: &str) -> Result<Value, VmError> {
    match ctx.out.write_all(text.as_bytes()) {
        Ok(()) => Ok(Value::UNSPECIFIED),
        Err(e) => VmErrorKind::Io {
            message: e.to_string(),
        }
        .err(),
    }
}

// ---------------------------------------------------------------- arithmetic

/// Folds from the first argument rather than a synthesized identity: seeding with exact
/// 0 would turn `(+ -0.0)` into `0.0` (IEEE: `0 + -0.0` is `+0.0`), disagreeing with the
/// inlined `ADD` path on the same operands. The explicit type check keeps `(+ "a")` an
/// error even though no addition runs.
fn n_add(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let Some((&first, rest)) = args.split_first() else {
        return Ok(ctx.heap.integer(0));
    };
    if !rt::arith::is_number(ctx.heap, first) {
        return Err(rt::wrong_type(ctx.heap, "+", "a number", first));
    }
    let mut acc = first;
    for &x in rest {
        acc = rt::arith::add(ctx.heap, acc, x)?;
    }
    Ok(acc)
}

fn n_sub(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    if args.len() == 1 {
        return rt::arith::neg(ctx.heap, arg(args, 0));
    }
    let mut acc = arg(args, 0);
    for &x in &args[1..] {
        acc = rt::arith::sub(ctx.heap, acc, x)?;
    }
    Ok(acc)
}

/// Folds from the first argument, like `n_add` and for the same reason.
fn n_mul(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let Some((&first, rest)) = args.split_first() else {
        return Ok(ctx.heap.integer(1));
    };
    if !rt::arith::is_number(ctx.heap, first) {
        return Err(rt::wrong_type(ctx.heap, "*", "a number", first));
    }
    let mut acc = first;
    for &x in rest {
        acc = rt::arith::mul(ctx.heap, acc, x)?;
    }
    Ok(acc)
}

fn n_num_eq(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    chain(ctx, args, rt::arith::num_eq)
}

fn n_lt(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    chain(ctx, args, rt::arith::num_lt)
}

fn n_le(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    chain(ctx, args, rt::arith::num_le)
}

fn n_gt(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    chain(ctx, args, |heap, a, b| rt::arith::num_lt(heap, b, a))
}

fn n_ge(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    chain(ctx, args, |heap, a, b| rt::arith::num_le(heap, b, a))
}

fn n_zero_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let x = rt::arith::operand(ctx.heap, "zero?", arg(args, 0))?;
    Ok(Value::boolean(x.is_zero()))
}

// ---------------------------------------------------------------- pairs and lists

fn n_cons(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(ctx.heap.cons(arg(args, 0), arg(args, 1)))
}

fn n_car(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::car(ctx.heap, arg(args, 0))
}

fn n_cdr(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::cdr(ctx.heap, arg(args, 0))
}

fn n_set_car(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::set_car(ctx.heap, arg(args, 0), arg(args, 1))?;
    Ok(Value::UNSPECIFIED)
}

fn n_set_cdr(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::set_cdr(ctx.heap, arg(args, 0), arg(args, 1))?;
    Ok(Value::UNSPECIFIED)
}

fn n_list(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(rt::pairs::list(ctx.heap, args))
}

/// R7RS §6.4 `append`: every argument but the last must be a proper list and is copied;
/// the last is shared as the result's tail, whatever it is.
fn n_append(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let Some((&last, front)) = args.split_last() else {
        return Ok(Value::NIL);
    };
    let mut elems = Vec::new();
    for &l in front {
        elems.extend(rt::pairs::list_elements(ctx.heap, "append", l)?);
    }
    let mut acc = last;
    for &e in elems.iter().rev() {
        acc = ctx.heap.cons(e, acc);
    }
    Ok(acc)
}

fn n_list_to_vector(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let elems = rt::pairs::list_elements(ctx.heap, "list->vector", arg(args, 0))?;
    Ok(ctx.heap.vector(elems))
}

fn n_length(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let n = rt::pairs::length(ctx.heap, arg(args, 0))?;
    Ok(ctx.heap.integer(i64::try_from(n).unwrap_or(i64::MAX)))
}

fn n_reverse(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::reverse(ctx.heap, arg(args, 0))
}

fn n_cadr(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::cadr(ctx.heap, arg(args, 0))
}

fn n_cddr(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::cddr(ctx.heap, arg(args, 0))
}

fn n_assq(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::pairs::assq(ctx.heap, arg(args, 0), arg(args, 1))
}

// ---------------------------------------------------------------- cells

/// A cell a native was handed that is not one. The cell natives are reachable only from
/// compiler output, so this is a compiler bug rather than a user error.
fn not_a_cell(op: &str, v: Value) -> VmError {
    VmError::new(VmErrorKind::Internal {
        detail: format!("{op} reached a non-cell ({v:?})"),
    })
}

fn n_make_cell(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(ctx.heap.upvalue_cell(arg(args, 0)))
}

/// The cell holding `undefined` is a `letrec` binding whose init has not finished.
fn n_cell_ref(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let cell = arg(args, 0);
    match ctx.heap.get::<UpvalueCell>(cell) {
        Some(c) if c.value.is_undefined() => VmErrorKind::UninitializedVariable.err(),
        Some(c) => Ok(c.value),
        None => Err(not_a_cell("%cell-ref", cell)),
    }
}

fn n_cell_set(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let (cell, v) = (arg(args, 0), arg(args, 1));
    match ctx.heap.get_mut::<UpvalueCell>(cell) {
        Some(c) => c.value = v,
        None => return Err(not_a_cell("%cell-set!", cell)),
    }
    ctx.heap.wb(cell, v);
    Ok(Value::UNSPECIFIED)
}

// ---------------------------------------------------------------- equivalence

fn n_eq(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(arg(args, 0) == arg(args, 1)))
}

fn n_eqv(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(rt::equal::eqv(
        ctx.heap,
        arg(args, 0),
        arg(args, 1),
    )))
}

fn n_equal(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(rt::equal::equal(
        ctx.heap,
        arg(args, 0),
        arg(args, 1),
    )))
}

// ---------------------------------------------------------------- predicates

fn n_not(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(!arg(args, 0).truthy()))
}

fn n_null_p(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(arg(args, 0).is_null()))
}

fn tag_is(ctx: &NativeCtx<'_>, v: Value, tag: HeapTag) -> Value {
    Value::boolean(ctx.heap.tag_of(v) == Some(tag))
}

fn n_pair_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(tag_is(ctx, arg(args, 0), HeapTag::Pair))
}

fn n_boolean_p(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(arg(args, 0).is_boolean()))
}

fn n_symbol_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(tag_is(ctx, arg(args, 0), HeapTag::Symbol))
}

fn n_string_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(tag_is(ctx, arg(args, 0), HeapTag::Str))
}

fn n_char_p(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(arg(args, 0).is_char()))
}

fn n_number_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(Value::boolean(rt::arith::is_number(ctx.heap, arg(args, 0))))
}

fn n_integer_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let is_int = rt::arith::unbox(ctx.heap, arg(args, 0)).is_some_and(|n| n.is_integer());
    Ok(Value::boolean(is_int))
}

fn n_procedure_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let tag = ctx.heap.tag_of(arg(args, 0));
    Ok(Value::boolean(matches!(
        tag,
        Some(HeapTag::Closure | HeapTag::NativeProc | HeapTag::Continuation)
    )))
}

fn n_vector_p(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    Ok(tag_is(ctx, arg(args, 0), HeapTag::Vector))
}

// ---------------------------------------------------------------- vectors

fn n_vector_ref(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::vectors::vec_ref(ctx.heap, arg(args, 0), arg(args, 1))
}

fn n_vector_set(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    rt::vectors::vec_set(ctx.heap, arg(args, 0), arg(args, 1), arg(args, 2))?;
    Ok(Value::UNSPECIFIED)
}

fn n_make_vector(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    // R7RS leaves the fill of a one-argument make-vector unspecified; ours says so.
    let fill = if args.len() == 2 {
        arg(args, 1)
    } else {
        Value::UNSPECIFIED
    };
    rt::vectors::make_vector(ctx.heap, arg(args, 0), fill)
}

// ---------------------------------------------------------------- output

fn n_display(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let text = rt::write::value_to_string(ctx.heap, arg(args, 0), Style::Display);
    emit(ctx, &text)
}

fn n_write(ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Value, VmError> {
    let text = rt::write::value_to_string(ctx.heap, arg(args, 0), Style::Write);
    emit(ctx, &text)
}

fn n_newline(ctx: &mut NativeCtx<'_>, _args: &[Value]) -> Result<Value, VmError> {
    emit(ctx, "\n")
}

// ---------------------------------------------------------------- multiple values

fn n_values(_ctx: &mut NativeCtx<'_>, args: &[Value]) -> Result<Vec<Value>, VmError> {
    Ok(args.to_vec())
}

#[cfg(test)]
mod tests {
    use super::*;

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

    fn run(
        prims: &PrimTable,
        heap: &mut Heap,
        globals: &mut Globals,
        name: &str,
        args: &[Value],
    ) -> Result<Value, VmError> {
        let mut sink = Vec::new();
        let (mut winds, mut handlers) = (Value::NIL, Value::NIL);
        let (_, def) = prims.lookup(name).expect("prim registered");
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
    fn every_prim_is_a_pristine_global_procedure() {
        let (prims, mut heap, globals) = boot();
        assert!(prims.len() >= 30);
        for name in ["+", "car", "display", "equal?"] {
            let sym = heap.symbol(name);
            assert!(
                globals.is_pristine_builtin(sym),
                "{name} must boot pristine"
            );
            let v = globals.lookup_value(sym).expect("bound");
            assert_eq!(heap.tag_of(v), Some(HeapTag::NativeProc));
        }
    }

    #[test]
    fn the_list_natives_follow_the_multi_valued_ones() {
        let (prims, ..) = boot();
        let index_of = |name: &str| prims.lookup(name).map(|(index, _)| index);
        assert_eq!(index_of("exact-integer-sqrt"), Some(96));
        for (offset, name) in ["length", "reverse", "cadr", "cddr", "assq"]
            .into_iter()
            .enumerate()
        {
            assert_eq!(index_of(name), Some(97 + offset as u32), "{name}");
        }
    }

    #[test]
    fn the_cell_natives_follow_the_list_ones_and_stay_private() {
        let (prims, mut heap, globals) = boot();
        for (offset, name) in ["%make-cell", "%cell-ref", "%cell-set!"]
            .into_iter()
            .enumerate()
        {
            let index = prims.lookup(name).map(|(index, _)| index);
            assert_eq!(index, Some(102 + offset as u32), "{name}");
            assert!(globals.lookup_value(heap.symbol(name)).is_none(), "{name}");
            assert!(
                globals.lookup_value(heap.symbol(&alias(name))).is_some(),
                "{name}"
            );
        }
    }

    #[test]
    fn the_natives_after_the_dynamic_ones_keep_their_indices_and_their_helpers_private() {
        let (prims, mut heap, globals) = boot();
        assert_eq!(
            prims.lookup("%set-handlers!").map(|(index, _)| index),
            Some(108)
        );
        for (offset, name) in [
            "error-object?",
            "error-object-message",
            "error-object-irritants",
            "read-error?",
            "file-error?",
            "%make-error-object",
            "%uncaught",
            "%dead-winds",
        ]
        .into_iter()
        .enumerate()
        {
            let index = prims.lookup(name).map(|(index, _)| index);
            assert_eq!(index, Some(109 + offset as u32), "{name}");
            let public = globals.lookup_value(heap.symbol(name)).is_some();
            assert_eq!(public, !name.starts_with('%'), "{name}");
            assert!(
                globals.lookup_value(heap.symbol(&alias(name))).is_some(),
                "{name}"
            );
        }
    }

    #[test]
    fn a_cell_holds_a_value_and_refuses_the_black_hole() {
        let (prims, mut heap, mut globals) = boot();
        let mut go = |name: &str, args: &[Value]| run(&prims, &mut heap, &mut globals, name, args);
        let cell = go("%make-cell", &[fix(1)]).unwrap();
        assert_eq!(go("%cell-ref", &[cell]).unwrap(), fix(1));
        assert_eq!(
            go("%cell-set!", &[cell, fix(2)]).unwrap(),
            Value::UNSPECIFIED
        );
        assert_eq!(go("%cell-ref", &[cell]).unwrap(), fix(2));

        let hole = go("%make-cell", &[Value::UNDEFINED]).unwrap();
        assert_eq!(
            go("%cell-ref", &[hole]).unwrap_err().kind,
            VmErrorKind::UninitializedVariable
        );
        go("%cell-set!", &[hole, fix(3)]).unwrap();
        assert_eq!(go("%cell-ref", &[hole]).unwrap(), fix(3));

        // Not a cell: only a compiler bug can get this far.
        for (name, args) in [
            ("%cell-ref", vec![fix(0)]),
            ("%cell-set!", vec![fix(0), fix(0)]),
        ] {
            let err = go(name, &args).unwrap_err();
            assert!(
                matches!(err.kind, VmErrorKind::Internal { .. }),
                "{name}: {err}"
            );
        }
    }

    #[test]
    fn variadic_arithmetic_folds() {
        let (prims, mut heap, mut globals) = boot();
        let mut go = |name: &str, args: &[Value]| {
            run(&prims, &mut heap, &mut globals, name, args).expect(name)
        };
        assert_eq!(go("+", &[]), fix(0));
        assert_eq!(go("*", &[]), fix(1));
        assert_eq!(go("+", &[fix(1), fix(2), fix(3)]), fix(6));
        assert_eq!(go("-", &[fix(10), fix(1), fix(2)]), fix(7));
        assert_eq!(go("-", &[fix(5)]), fix(-5));
        assert_eq!(go("*", &[fix(2), fix(3), fix(4)]), fix(24));
        assert_eq!(go("<", &[fix(1), fix(2), fix(3)]), Value::TRUE);
        assert_eq!(go("<", &[fix(1), fix(3), fix(2)]), Value::FALSE);
        assert_eq!(go(">=", &[fix(3), fix(3), fix(2)]), Value::TRUE);
        assert_eq!(go("=", &[fix(3), fix(3), fix(3)]), Value::TRUE);
        assert_eq!(go("zero?", &[fix(0)]), Value::TRUE);
    }

    #[test]
    fn type_errors_carry_the_scheme_name() {
        let (prims, mut heap, mut globals) = boot();
        let s = heap.string("nope");
        let err = run(&prims, &mut heap, &mut globals, "+", &[s]).unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::WrongType {
                op: "+",
                expected: "a number",
                got: "string"
            }
        );
    }

    #[test]
    fn predicates_answer_over_the_whole_value_space() {
        let (prims, mut heap, mut globals) = boot();
        let s = heap.string("s");
        let sym = heap.symbol("s");
        let pair = heap.cons(Value::NIL, Value::NIL);
        let plus = globals.lookup_value(heap.symbol("+")).expect("+ bound");
        let mut go =
            |name: &str, v: Value| run(&prims, &mut heap, &mut globals, name, &[v]).expect(name);
        assert_eq!(go("null?", Value::NIL), Value::TRUE);
        assert_eq!(go("null?", pair), Value::FALSE);
        assert_eq!(go("pair?", pair), Value::TRUE);
        assert_eq!(go("pair?", Value::NIL), Value::FALSE);
        assert_eq!(go("string?", s), Value::TRUE);
        assert_eq!(go("symbol?", sym), Value::TRUE);
        assert_eq!(go("symbol?", s), Value::FALSE);
        assert_eq!(go("boolean?", Value::FALSE), Value::TRUE);
        assert_eq!(go("char?", Value::char('c')), Value::TRUE);
        assert_eq!(go("number?", Value::flonum(1.5)), Value::TRUE);
        assert_eq!(go("integer?", fix(3)), Value::TRUE);
        assert_eq!(go("integer?", Value::flonum(3.0)), Value::TRUE);
        assert_eq!(go("integer?", Value::flonum(3.5)), Value::FALSE);
        assert_eq!(go("procedure?", plus), Value::TRUE);
        assert_eq!(go("procedure?", s), Value::FALSE);
        assert_eq!(go("not", Value::FALSE), Value::TRUE);
        assert_eq!(go("not", Value::NIL), Value::FALSE);
    }

    #[test]
    fn display_and_write_reach_the_sink() {
        let (prims, mut heap, mut globals) = boot();
        let mut sink = Vec::new();
        let (mut winds, mut handlers) = (Value::NIL, Value::NIL);
        let s = heap.string("hi\n");
        {
            let (_, def) = prims.lookup("write").expect("write");
            let mut ctx = NativeCtx {
                heap: &mut heap,
                out: &mut sink,
                globals: &mut globals,
                winds: &mut winds,
                handlers: &mut handlers,
                dead_winds: Value::NIL,
            };
            let NativeImpl::One(func) = def.func else {
                panic!("write returns several values");
            };
            assert_eq!(func(&mut ctx, &[s]).expect("write"), Value::UNSPECIFIED);
        }
        assert_eq!(String::from_utf8(sink).expect("utf8"), "\"hi\\n\"");
    }

    #[test]
    fn arity_text_reads_like_english() {
        assert_eq!(PrimDef::expected_text(2, Some(2)), "2");
        assert_eq!(PrimDef::expected_text(1, Some(2)), "1 to 2");
        assert_eq!(PrimDef::expected_text(1, None), "at least 1");
    }
}
