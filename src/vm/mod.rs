//! The Ruse register VM (RBC-1).
//!
//! Inspired by Lua's register-based VM
//! (<https://www.mcours.net/cours/pdf/hasclic3/hasssclic818.pdf>). Each call frame owns a
//! window of up to **250** registers (`R0`–`R249`) within a flat per-fiber register array
//! (`VmState::regs`); a callee's window is rebased so its `r0` aliases the caller's
//! `R[A+1]`, which is what makes argument passing free. 8-bit operand fields address
//! registers 0–255; values 250–255 are reserved for future addressing-mode escapes.
//!
//! The instruction set (50 opcodes) is specified in `ruse-bytecode-spec.md`. The dispatch
//! loop trusts the load-time verifier ([`crate::bytecode::verify()`]) for every *static*
//! operand — [`Vm::execute`] runs it before the first instruction — and the semantics of
//! each opcode live in [`crate::rt`] as standalone functions, per habit 2 of
//! `docs/project_plan.org`: the arms here only decode operands and route.
//!
//! # The M3–M4 slice
//!
//! Everything the compiler can emit executes: data movement, fixnum-fast arithmetic,
//! the skip-family comparisons, jumps, pairs and vectors, closures with real captures,
//! global access, `CALL`/`TAILCALL`/`RETURN`/`RETURN1`, and `PRIMCALL`. `TAILCALL`
//! reuses the current frame unconditionally — constant-space tail recursion is R7RS
//! §3.5, not an optimization. The opcodes with no semantics yet (`JMPIDX`, `CADR`,
//! `TYPEP`, `GETLOCALN`) return a typed [`VmErrorKind::Unimplemented`] instead of
//! `unreachable!`, so a hand-assembled prototype degrades into a diagnostic rather than a
//! crash.
//!
//! # Upvalues are cells, open then closed
//!
//! `CLOSURE` resolves its child's [`UpvalDesc`] table into
//! [`UpvalueCell`](crate::value::object::UpvalueCell)s — Lua's design. A capture of a
//! live register is an *open* cell naming that register (by absolute index, on
//! [`VmState::open_upvals`]); reads and writes go through to the register, so the owning
//! frame and every capturing closure share one storage location. The cell *closes* —
//! the value moves into it — when the variable's extent ends: at an explicit
//! `CLOSEUPVALS` or closing `JMP`, and unconditionally when the owning frame returns or
//! is reused by `TAILCALL`.
//!
//! # Multiple values and the open top
//!
//! There are no value registers: a callee's results reach its caller's window through
//! `Vm::deliver`, shaped by the `CALL`'s C operand. `C=0` leaves every result at `R[A]`
//! upward and records one past the last in `VmState::open_top`, where the next
//! instruction — a `CALL`, `TAILCALL`, `PRIMCALL` or `RETURN` with `B=0` — picks the
//! block up as its operands. `APPLY` leaves a block the same way, spreading a list from
//! the register that holds it, and the verifier proves every producer is directly
//! followed by its consumer. The root walk extends the top frame's range over an open
//! block, since one can outgrow the window and a safepoint sits between the two
//! instructions.
//!
//! # Continuations are stack copies
//!
//! `CAPTURECC` copies the registers and frames below the capturing frame into a heap
//! [`Continuation`] and touches nothing else, upvalue cells included. Invoking one closes
//! every open cell, replaces the register file and frame stack with the snapshot's, and
//! delivers the arguments exactly as if the capturing frame had returned them. The copy is
//! sound without recording cells because the compiler keeps every variable that changes
//! after something can observe it in a heap cell, so a register a closure shares holds a
//! value that is fixed from the moment the cell is made.
//!
//! # Dynamic state lives outside the stack
//!
//! The wind list and the handler list are Scheme lists in `VmState`, so they survive the
//! stack being replaced, and every continuation carries both. The VM only reads and writes
//! them (`WINDPUSH`, `WINDPOP`, `HANDLERPUSH`, `HANDLERPOP` and the prelude's private
//! natives); sequencing the `before` and `after` thunks, and calling a handler, is prelude
//! code, because a native cannot call Scheme. An evaluation that ends in an error is torn
//! down to an empty stack, then [`Vm::execute`] runs the prelude's `%unwind-all` on it, one
//! run at a time, until no wind record is left.
//!
//! # The VM's own errors are raised
//!
//! A run that ends in a catchable error ([`VmErrorKind::is_catchable`]) that no handler has
//! been offered is restarted on an empty stack with the prelude's `raise` applied to an error
//! object carrying the fault, exactly as a program's own `(raise obj)` runs. A handler
//! therefore gets the whole frame budget, a stack overflow included, and what no handler
//! takes comes back out of `%uncaught` as the original typed error. `RAISE` enters the same
//! boot-time closures.
//!
//! # Collection happens only at the safepoint
//!
//! The top of the dispatch loop is the one place a collection runs (`roots::safepoint`),
//! where the frame stack plus the live register windows are a complete root set. Windows
//! are cleared to `undefined` at frame entry, so the root walk can report every register
//! of every live window without ever reading a stale word; native primitives run entirely
//! between safepoints and never trigger one.

pub mod error;
pub mod globals;
mod roots;

use std::io::Write;
use std::rc::Rc;

use crate::bytecode::UpvalDesc;
use crate::bytecode::{Insn, Op, Proto, verify};
use crate::gc::Heap;
use crate::rt;
use crate::rt::prims::{NativeCtx, NativeFn, NativeImpl, PrimDef, PrimTable};
use crate::span::Span;
use crate::value::Value;
use crate::value::object::{
    Closure, Continuation, NativeProc, Pair, SavedFrame, Snapshot, Symbol, UpvalueCell,
};

use error::{VmError, VmErrorKind};
use globals::Globals;

/// Default ceiling on non-tail call depth. Deep recursion in non-tail position hits this
/// as a typed error instead of exhausting memory; tail calls never consume frames, which
/// is what the M3 exit criterion measures.
const DEFAULT_FRAME_LIMIT: usize = 10_000;

/// One activation: which code is running, where its window starts, and where its results
/// go in the caller's window.
pub(crate) struct Frame {
    pub(crate) proto: Rc<Proto>,
    /// The callee closure — a heap value the root set keeps alive — or `undefined` for a
    /// top-level chunk, which has no closure object.
    pub(crate) closure: Value,
    /// Absolute index of this frame's `r0` in the flat register file.
    pub(crate) base: usize,
    /// Index of the *next* instruction to execute.
    pub(crate) pc: usize,
    /// Absolute register index in the caller's window where results land (the caller's
    /// `R[A]` of the `CALL`).
    ret_base: usize,
    /// The `CALL`'s C operand, which [`Vm::deliver`] interprets.
    nresults: u8,
    /// The user call this frame runs on behalf of, when its prototype has no span table
    /// (a prelude procedure). A top-level call is a tail call, so the calling frame is
    /// usually gone by the time a prelude procedure faults; the tail call that reuses it
    /// leaves the call's span here. See [`Vm::attribution_span`].
    site: Option<Span>,
}

/// Everything the VM owns besides the heap: the register file, frame stack and globals.
///
/// Split from [`Vm`] so a safepoint can borrow the heap mutably and the state immutably
/// at once — the shape `Heap::collect`'s documentation prescribes for root sets.
pub(crate) struct VmState {
    pub(crate) regs: Vec<Value>,
    pub(crate) frames: Vec<Frame>,
    /// Every *open* upvalue cell, as `(absolute register index, cell value)`. An entry
    /// exists from the `CLOSURE` that captured the register until something closes it —
    /// `CLOSEUPVALS`, a closing `JMP`, or the owning frame's exit — at which point the
    /// register's value moves into the cell and the entry is removed. The list is a GC
    /// root: a cell may be reachable from nothing else once its closure dies, and closing
    /// writes to it.
    pub(crate) open_upvals: Vec<(usize, Value)>,
    pub(crate) globals: Globals,
    /// One past the last value of a pending open block, from the instruction that
    /// produced it (a `CALL` with `C=0`) until the one that consumes it takes it. It is
    /// part of the root set: a block can run past its frame's window.
    pub(crate) open_top: Option<usize>,
    /// The dynamic-wind records in effect, innermost first, as a Scheme list. Both lists
    /// are rooted and captured by every continuation, which reinstates them on invocation.
    pub(crate) winds: Value,
    /// The exception handlers in effect, innermost first, as a Scheme list.
    pub(crate) handlers: Value,
    /// The wind list the current error-time unwinding run began from; `'()` at every other
    /// time. The prelude reads it to tell the extents of the dead evaluation, whose handlers
    /// must not be offered what an `after` thunk raises, from the extents a thunk enters for
    /// itself. Rooted, because the run can replace `winds` and leave this list reachable only
    /// from here.
    pub(crate) dead_winds: Value,
    /// The prelude's `%unwind-all` closure, which runs the pending `after` thunks of an
    /// evaluation that died. Held here rather than looked up by name so a program's
    /// definitions cannot change what unwinding does; `undefined` until boot ends.
    pub(crate) unwind_all: Value,
    /// The prelude's `raise` and `raise-continuable` closures: what the VM's own errors and
    /// the `RAISE` opcode enter. Held here for the same reason as `unwind_all`, so that
    /// redefining the public names cannot hijack a VM error; `undefined` until boot ends.
    pub(crate) raise: Value,
    pub(crate) raise_continuable: Value,
    /// The previous top-level evaluation's values, kept rooted so an embedder-held
    /// [`Value`] from the last execution survives the next one's collections.
    pub(crate) last_results: Vec<Value>,
    /// The prototype [`Vm::compile_only`] most recently handed out, kept rooted so its
    /// constants survive evaluations that run before the embedder executes it. A
    /// prototype on a frame or captured by a closure is rooted through those instead;
    /// this slot is only for the compiled-but-not-yet-running window.
    pub(crate) compiled: Option<Rc<Proto>>,
}

/// How one dispatched instruction left the loop.
enum Flow {
    Continue,
    /// The outermost frame returned; its values are in `VmState::last_results`.
    Done,
}

/// What kind of callable sits in a register.
enum Callee {
    Closure(Rc<Proto>),
    Native(u32),
    Continuation,
    NotCallable,
}

/// What a native returned. One value is by far the common case and stays off the heap.
enum NativeResult {
    One(Value),
    Many(Vec<Value>),
}

impl NativeResult {
    fn values(&self) -> &[Value] {
        match self {
            Self::One(v) => std::slice::from_ref(v),
            Self::Many(vs) => vs,
        }
    }
}

/// The virtual machine: heap, state, native-function table, and output sink.
pub struct Vm {
    pub(crate) heap: Heap,
    pub(crate) state: VmState,
    prims: PrimTable,
    out: Box<dyn Write>,
    frame_limit: usize,
    /// Why the boot prelude failed to load; `None` on a healthy VM.
    boot_error: Option<String>,
}

impl Default for Vm {
    fn default() -> Self {
        Self::new()
    }
}

impl Vm {
    /// A VM with the standard primitives installed, writing to stdout.
    pub fn new() -> Self {
        Self::with_output(Box::new(std::io::stdout()))
    }

    /// A VM writing `display`/`write`/`newline` output to `out`. Tests hand in a buffer.
    pub fn with_output(out: Box<dyn Write>) -> Self {
        let mut vm = Self::without_prelude(out);
        vm.load_prelude();
        vm
    }

    /// A VM with the standard primitives and no prelude, discarding its output. Booting
    /// compiles and runs the prelude inside the interpreter, which dominates a short test's
    /// cost under Miri, so a lib test that calls no prelude procedure builds this instead.
    /// With no boot-time `raise` or `%unwind-all`, a runtime error ends the evaluation as the
    /// fault itself and no `after` thunk runs.
    #[cfg(test)]
    pub(crate) fn bare() -> Self {
        Self::without_prelude(Box::new(Vec::new()))
    }

    fn without_prelude(out: Box<dyn Write>) -> Self {
        let mut heap = Heap::new();
        let mut globals = Globals::default();
        let mut prims = PrimTable::default();
        rt::prims::install(&mut prims, &mut heap, &mut globals);
        Self {
            heap,
            state: VmState {
                regs: Vec::new(),
                frames: Vec::new(),
                open_upvals: Vec::new(),
                globals,
                open_top: None,
                winds: Value::NIL,
                handlers: Value::NIL,
                dead_winds: Value::NIL,
                unwind_all: Value::UNDEFINED,
                raise: Value::UNDEFINED,
                raise_continuable: Value::UNDEFINED,
                last_results: Vec::new(),
                compiled: None,
            },
            prims,
            out,
            frame_limit: DEFAULT_FRAME_LIMIT,
            boot_error: None,
        }
    }

    /// Why the boot prelude failed to load, if it did. A VM whose prelude failed refuses
    /// every evaluation, so a healthy one reports `None`.
    pub fn boot_error(&self) -> Option<&str> {
        self.boot_error.as_deref()
    }

    /// Compile and run `src/prelude.scm`, the Scheme half of the runtime, in prelude mode.
    /// A failure is a ruse bug rather than a user error, so it is recorded for
    /// [`Vm::execute`] to report instead of returned from a constructor with no error
    /// channel.
    fn load_prelude(&mut self) {
        if let Err(e) = self.eval_prelude_str(include_str!("../prelude.scm")) {
            self.boot_error = Some(e.to_string());
        }
        // The prelude's results are not the embedder's: a new VM has no last values.
        self.state.last_results.clear();
        self.state.unwind_all = self.boot_closure("%unwind-all");
        self.state.raise = self.boot_closure("raise");
        self.state.raise_continuable = self.boot_closure("raise-continuable");
    }

    /// The closure the prelude bound to `name`'s reserved alias, or `undefined` when boot
    /// ended before defining it.
    fn boot_closure(&mut self, name: &str) -> Value {
        let alias = self.heap.symbol(&globals::alias(name));
        self.state
            .globals
            .lookup_value(alias)
            .unwrap_or(Value::UNDEFINED)
    }

    /// The heap values live in. Compilation allocates constants here.
    pub fn heap(&self) -> &Heap {
        &self.heap
    }

    /// Mutable heap access, for embedders building values.
    ///
    /// A [`Value`] built here is a root of nothing: it stays valid only until the next
    /// evaluation (`eval_str`/`eval_expr`/`execute`), whose collections free anything
    /// the VM cannot reach. To hold one longer, pin it through [`Vm::pins`] or store it
    /// in a global.
    pub fn heap_mut(&mut self) -> &mut Heap {
        &mut self.heap
    }

    /// The pin stack: the supported way for an embedder to keep a [`Value`] alive across
    /// evaluations. Values pinned through a live scope are GC roots.
    ///
    /// ```
    /// # use ruse::Vm;
    /// let mut vm = Vm::with_output(Box::new(Vec::new()));
    /// let pins = vm.pins();
    /// let scope = pins.scope();
    /// let kept = scope.pin(vm.eval_str("(cons 1 2)").unwrap());
    /// vm.eval_str("(define (burn n) (if (= n 0) 0 (burn (- n 1)))) (burn 1000)")
    ///     .unwrap();
    /// assert!(vm.heap().get::<ruse::value::object::Pair>(kept.get()).is_some());
    /// ```
    pub fn pins(&self) -> std::rc::Rc<crate::gc::PinStack> {
        self.heap.pins()
    }

    /// Cap non-tail call depth. The M3 tail-call test runs a million-iteration loop under
    /// a tiny limit: only genuine frame reuse can pass it.
    pub fn set_frame_limit(&mut self, limit: usize) {
        self.frame_limit = limit;
    }

    /// The current value of the global named `name`, if bound.
    ///
    /// The returned [`Value`] is rooted only for as long as the global still holds it:
    /// once Scheme code rebinds the name, the old value is collectable at the next
    /// evaluation's safepoints. Read what you need from it before evaluating more code,
    /// or pin it through [`Vm::pins`].
    pub fn global(&mut self, name: &str) -> Option<Value> {
        let sym = self.heap.symbol(name);
        self.state.globals.lookup_value(sym)
    }

    /// Every value the most recent top-level evaluation produced, in order. An evaluation
    /// that returned no values leaves this empty, while [`Vm::execute`] and the `eval_*`
    /// methods report the first of them (or the unspecified value) as their result.
    ///
    /// Rooted until the next evaluation completes, like that result.
    pub fn last_values(&self) -> &[Value] {
        &self.state.last_results
    }

    /// Register a native procedure: it gets a table index (usable by `PRIMCALL` while it
    /// fits in a byte) and a global binding under `name`.
    pub fn register_native(
        &mut self,
        name: &str,
        min_args: usize,
        max_args: Option<usize>,
        func: NativeFn,
    ) -> u32 {
        let index = self.prims.register(PrimDef {
            name: name.to_string(),
            min_args,
            max_args,
            func: NativeImpl::One(func),
        });
        let proc = self.heap.native_proc(name, index);
        let sym = self.heap.symbol(name);
        self.state.globals.define_builtin(sym, proc);
        index
    }

    // ---------------------------------------------------------------- evaluation

    /// Read → compile → run every form in `src`; the last form's value comes back.
    ///
    /// Each form is compiled against the globals as the previous forms left them, which
    /// is what gives a `define` in one form effect over the next — including the
    /// primitive-inlining licence being revoked by a redefinition.
    pub fn eval_str(&mut self, src: &str) -> Result<Value, error::RuseError> {
        let exprs = crate::parser::Parser::parse_from_str(src)?;
        let mut last = Value::UNSPECIFIED;
        for expr in &exprs {
            last = self.eval_expr(expr)?;
        }
        Ok(last)
    }

    /// Compile → verify → run one form.
    ///
    /// A top-level `(begin …)` is spliced here, before compilation: R7RS §5.1 makes it
    /// a *sequence* of top-level forms, so each subform must compile against the world
    /// its predecessors left behind — `(begin (define + -) (+ 3 4))` is −1, because the
    /// `define` has revoked `+`'s inlining licence by the time the call compiles.
    ///
    /// The returned value stays rooted until the next execution, like
    /// [`Vm::execute`]'s.
    pub fn eval_expr(&mut self, expr: &crate::ast::Expr) -> Result<Value, error::RuseError> {
        // At top level nothing is lexically bound, so a list headed by the symbol
        // `begin` is always the special form.
        if let crate::ast::Expr::List(elems, _) = expr
            && let Some(crate::ast::Expr::Symbol(head, _)) = elems.first()
            && head == "begin"
        {
            // No subform runs, so nothing would replace the previous evaluation's values.
            if elems.len() == 1 {
                self.state.last_results.clear();
            }
            let mut last = Value::UNSPECIFIED;
            for sub in &elems[1..] {
                last = self.eval_expr(sub)?;
            }
            return Ok(last);
        }
        // Compile and execute back to back: no collection can run in between, so the
        // fresh prototype's constants need no root yet — execute's frame becomes one.
        let proto =
            crate::compiler::compile(&mut self.heap, &self.state.globals, &self.prims, expr)?;
        Ok(self.execute(proto)?)
    }

    /// Read → compile in prelude mode → run every form in `src`: how the boot prelude, and
    /// a test of prelude mode, gets its definitions into the private namespace.
    pub(crate) fn eval_prelude_str(&mut self, src: &str) -> Result<Value, error::RuseError> {
        let exprs = crate::parser::Parser::parse_from_str(src)?;
        let mut last = Value::UNSPECIFIED;
        for expr in &exprs {
            // Compile and execute back to back, as `eval_expr` does.
            let proto = crate::compiler::compile_prelude(
                &mut self.heap,
                &self.state.globals,
                &self.prims,
                expr,
            )?;
            last = self.execute(proto)?;
        }
        Ok(last)
    }

    /// Compile one form against the current globals without running it. What the
    /// disassembler and the compiler's snapshot tests look at.
    ///
    /// The returned prototype's heap constants (quoted data; interned symbols are
    /// permanent anyway) stay rooted **until the next `compile_only` call** replaces
    /// them — the VM retains the most recent compilation as a root, so the
    /// compile-then-eventually-execute pattern survives intervening evaluations. Two
    /// outstanding uncompiled prototypes at once are not supported; execute or drop the
    /// first before compiling the second.
    pub fn compile_only(
        &mut self,
        expr: &crate::ast::Expr,
    ) -> Result<Rc<Proto>, crate::compiler::CompileError> {
        let proto =
            crate::compiler::compile(&mut self.heap, &self.state.globals, &self.prims, expr)?;
        self.state.compiled = Some(Rc::clone(&proto));
        Ok(proto)
    }

    // ---------------------------------------------------------------- execution

    /// Verify `proto`, then run it as a top-level chunk and return its value: the first
    /// of the values the chunk returned, or the unspecified value when it returned none.
    /// [`Vm::last_values`] has all of them. A VM whose prelude failed to load
    /// ([`Vm::boot_error`]) refuses with an `Internal` error instead.
    ///
    /// The returned [`Value`] stays rooted (as one of the VM's last results) until the
    /// next `execute`, so it is safe to hold exactly that long; read anything you need
    /// from it before running more code.
    pub fn execute(&mut self, proto: Rc<Proto>) -> Result<Value, VmError> {
        if let Some(why) = &self.boot_error {
            return VmErrorKind::Internal {
                detail: format!("the prelude failed to load: {why}"),
            }
            .err();
        }
        if !self.state.frames.is_empty() {
            return VmErrorKind::Internal {
                detail: "re-entrant execute".to_string(),
            }
            .err();
        }
        verify(&proto).map_err(|e| {
            VmError::new(VmErrorKind::Rejected {
                message: e.to_string(),
            })
        })?;

        self.state.regs.clear();
        self.state.open_top = None;
        self.state.winds = Value::NIL;
        self.state.handlers = Value::NIL;
        self.state
            .regs
            .resize(usize::from(proto.max_window), Value::UNDEFINED);
        self.state.frames.push(Frame {
            proto,
            closure: Value::UNDEFINED,
            base: 0,
            pc: 0,
            ret_base: 0,
            nresults: 2,
            site: None,
        });

        let result = self.run_offering_errors();
        // Leave nothing behind either way: the next execute starts from a clean frame
        // stack, and no register survives to be misreported by a future root walk.
        self.clear_stack();
        if result.is_err() {
            self.unwind_dead_evaluation();
            // Whatever the unwinding produced is not the failed evaluation's value.
            self.state.last_results.clear();
        }
        self.state.handlers = Value::NIL;
        result.map(|()| {
            self.state
                .last_results
                .first()
                .copied()
                .unwrap_or(Value::UNSPECIFIED)
        })
    }

    /// Close every open cell, then empty the frames, registers and open top; the dynamic-state
    /// lists stay. Open upvalues left by an error unwind are *closed*, not dropped — an
    /// escaped closure (say, stored in a global before the error) must see the values its
    /// registers held at unwind time, not whatever the next execution writes there.
    fn clear_stack(&mut self) {
        self.close_upvals_from(0);
        self.state.frames.clear();
        self.state.regs.clear();
        self.state.open_top = None;
    }

    /// Make `closure`, called on `args`, the bottom frame of an empty stack, ready for
    /// [`Vm::run`]; `site` is the user call it serves, as [`Frame::site`] says. It fails,
    /// leaving the stack as it was, when `closure` is not a closure or `args` do not fit its
    /// parameters, so nothing has run yet.
    fn enter_closure(
        &mut self,
        closure: Value,
        args: &[Value],
        site: Option<Span>,
    ) -> Result<(), VmError> {
        let Some(proto) = self
            .heap
            .get::<Closure>(closure)
            .map(|c| Rc::clone(&c.proto))
        else {
            return internal_res("a run began from a non-closure");
        };
        self.check_scheme_arity(&proto, args.len())?;
        self.enter_bottom_frame(closure, proto, args, site);
        Ok(())
    }

    /// [`Vm::run`], restarted whenever it ends in a catchable error that no handler has been
    /// offered. The stack is emptied first, so even a stack overflow is raised with the whole
    /// frame budget, and the boot-time `raise` becomes the bottom frame on an error object
    /// carrying the fault, serving the call the fault was found at. The wind and handler lists
    /// stay as the fault found them, so the handlers offered the error are the ones in effect
    /// where it happened. An error that ends that run too, such as a handler that overflows,
    /// is offered to the handlers outside it by the next turn of the loop.
    ///
    /// A VM that has not finished booting has no `raise` to enter and returns the error as it
    /// is. The error object sits in the new frame's first register before the loop restarts
    /// and nothing collects in between, so it needs no other root.
    fn run_offering_errors(&mut self) -> Result<(), VmError> {
        loop {
            let e = match self.run() {
                Err(e) if e.kind.is_catchable() && !e.offered => e,
                outcome => return outcome,
            };
            let site = e
                .span
                .map(|span| Span::new(span.offset(), span.offset() + span.len()));
            self.clear_stack();
            let obj = rt::errors::from_vm_error(&mut self.heap, e.clone());
            if self.enter_closure(self.state.raise, &[obj], site).is_err() {
                return Err(e);
            }
        }
    }

    /// An evaluation is dead once an error ended it: run the `after` thunks of the extents it
    /// was still inside, innermost first, each from the stack the previous run left empty.
    /// `%unwind-all` removes a record before running its thunk, so a thunk that fails is
    /// skipped by the next run rather than retried, and an error from a run is dropped in
    /// favor of the one that killed the evaluation. A thunk that keeps re-entering extents
    /// keeps this loop going, like any other infinite loop.
    ///
    /// Two states give up instead, leaving the wind list empty: a list whose head is not a
    /// pair, which `%unwind-all` could not take a record from, and a `%unwind-all` that cannot
    /// be entered. Each would repeat forever with no record removed. Neither a program nor
    /// an embedder's native can cause one ([`NativeCtx::winds`] is crate-private); only a
    /// broken VM invariant can.
    ///
    /// Each run is told the wind list it began from (`dead_winds`), so that when an `after`
    /// thunk leaves through a continuation, the prelude can unwind the dead evaluation's
    /// remaining extents with no handler installed, as `%unwind-all` does.
    fn unwind_dead_evaluation(&mut self) {
        while !self.state.winds.is_null() {
            let unwind_all = self.state.unwind_all;
            let is_pair = self.heap.get::<Pair>(self.state.winds).is_some();
            if !is_pair || self.enter_closure(unwind_all, &[], None).is_err() {
                self.state.winds = Value::NIL;
                break;
            }
            self.state.dead_winds = self.state.winds;
            // Once entered over a pair, the run removes the head record before anything in
            // it can fail, so each run makes progress whatever its outcome.
            let _ = self.run_offering_errors();
            self.clear_stack();
        }
        self.state.dead_winds = Value::NIL;
    }

    fn run(&mut self) -> Result<(), VmError> {
        loop {
            if self.heap.should_collect() {
                roots::safepoint(&mut self.heap, &self.state);
            }

            let Some(frame) = self.state.frames.last_mut() else {
                return VmErrorKind::Internal {
                    detail: "dispatch loop with no frame".to_string(),
                }
                .err();
            };
            let pc = frame.pc;
            let Some(&insn) = frame.proto.code.get(pc) else {
                return VmErrorKind::Internal {
                    detail: format!("pc {pc} ran off the end of verified code"),
                }
                .err();
            };
            // Captured before dispatch: an arm may push, replace or pop the frame, and
            // the error should still point at the instruction that raised it.
            let span = frame.proto.spans.get(pc).copied();
            frame.pc = pc + 1;

            match self.step(insn) {
                Ok(Flow::Continue) => {}
                Ok(Flow::Done) => return Ok(()),
                // An instruction with no span of its own is prelude code, whose faults
                // belong to the user call it runs for.
                Err(e) => return Err(attach(e, span.or_else(|| self.attribution_span()))),
            }
        }
    }

    /// The span a fault in span-less code is reported at: the user call being served.
    /// Walking down from the top frame, a frame with spans answers the span of the
    /// instruction it is executing (a calling frame's `pc` is past its `CALL`); a span-less
    /// frame answers the `site` a tail call left on it; otherwise the walk continues to
    /// its caller. With no such frame an error carries no span rather than a wrong one.
    fn attribution_span(&self) -> Option<Span> {
        for frame in self.state.frames.iter().rev() {
            if !frame.proto.spans.is_empty() {
                return frame
                    .pc
                    .checked_sub(1)
                    .and_then(|at| frame.proto.spans.get(at))
                    .copied();
            }
            if frame.site.is_some() {
                return frame.site;
            }
        }
        None
    }

    /// Execute one instruction. `frame.pc` already points past it.
    fn step(&mut self, insn: Insn) -> Result<Flow, VmError> {
        let Some(op) = insn.opcode() else {
            return VmErrorKind::Internal {
                detail: format!("unverified opcode byte {:#04x}", insn.op()),
            }
            .err();
        };
        let base = match self.state.frames.last() {
            Some(f) => f.base,
            None => 0,
        };
        let (a, b, c) = (
            usize::from(insn.a()),
            usize::from(insn.b()),
            usize::from(insn.c()),
        );

        match op {
            // ------------------------------------------------------ data movement
            Op::Move => {
                let v = self.reg(base + b);
                self.set_reg(base + a, v);
            }
            Op::LoadK => {
                let v = self.konst(usize::from(insn.bx()))?;
                self.set_reg(base + a, v);
            }
            Op::LoadKx => {
                // The verifier guarantees the EXTRAARG is present and never a jump
                // target; consume it here so it is never dispatched.
                let ax = {
                    let Some(f) = self.state.frames.last_mut() else {
                        return internal("LOADKX with no frame");
                    };
                    let Some(&extra) = f.proto.code.get(f.pc) else {
                        return internal("LOADKX without its EXTRAARG");
                    };
                    f.pc += 1;
                    extra.ax()
                };
                let v = self.konst(ax as usize)?;
                self.set_reg(base + a, v);
            }
            Op::LoadImm => {
                let Some(v) = singleton(insn.bx()) else {
                    return internal("unverified LOADIMM ordinal");
                };
                self.set_reg(base + a, v);
            }
            Op::LoadI => {
                let v = self.heap.integer(i64::from(insn.sbx()));
                self.set_reg(base + a, v);
            }

            // ------------------------------------------------------ arithmetic
            Op::Add => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = rt::arith::add(&mut self.heap, x, y)?;
                self.set_reg(base + a, v);
            }
            Op::Sub => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = rt::arith::sub(&mut self.heap, x, y)?;
                self.set_reg(base + a, v);
            }
            Op::Mul => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = rt::arith::mul(&mut self.heap, x, y)?;
                self.set_reg(base + a, v);
            }
            Op::Div => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = rt::arith::div(&mut self.heap, x, y)?;
                self.set_reg(base + a, v);
            }
            Op::Quot => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = rt::arith::quot(&mut self.heap, x, y)?;
                self.set_reg(base + a, v);
            }
            Op::Neg => {
                let x = self.reg(base + b);
                let v = rt::arith::neg(&mut self.heap, x)?;
                self.set_reg(base + a, v);
            }
            Op::AddI => {
                let x = self.reg(base + b);
                let v = rt::arith::addi(&mut self.heap, x, insn.sc())?;
                self.set_reg(base + a, v);
            }

            // ------------------------------------------------------ comparison (skip-next)
            Op::NumEq => {
                let cond = rt::arith::num_eq(&self.heap, self.reg(base + a), self.reg(base + b))?;
                self.skip_if(cond != (c == 1))?;
            }
            Op::NumLt => {
                let cond = rt::arith::num_lt(&self.heap, self.reg(base + a), self.reg(base + b))?;
                self.skip_if(cond != (c == 1))?;
            }
            Op::NumLe => {
                let cond = rt::arith::num_le(&self.heap, self.reg(base + a), self.reg(base + b))?;
                self.skip_if(cond != (c == 1))?;
            }
            Op::Eq => {
                let cond = self.reg(base + a) == self.reg(base + b);
                self.skip_if(cond != (c == 1))?;
            }
            Op::Eqv => {
                let cond = rt::equal::eqv(&self.heap, self.reg(base + a), self.reg(base + b));
                self.skip_if(cond != (c == 1))?;
            }
            Op::Test => {
                let cond = self.reg(base + a).truthy();
                self.skip_if(cond != (c == 1))?;
            }

            // ------------------------------------------------------ control flow
            Op::Jmp => {
                // `A > 0` also closes open upvalues at and above register A-1 — the
                // loop-exit close, Lua-style. `A = 0` closes nothing.
                if a > 0 {
                    self.close_upvals_from(base + a - 1);
                }
                self.jump(insn.sbx())?;
            }
            Op::ExtraArg => {
                // Sequential flow skips it via LOADKX and the verifier bans transfers
                // onto it, so dispatching one means the loop itself is broken.
                return internal("EXTRAARG reached the dispatch loop");
            }
            Op::JmpIdx => return unimplemented_op("computed jumps (JMPIDX)", "M4"),

            // ------------------------------------------------------ pairs
            Op::Cons => {
                let (x, y) = (self.reg(base + b), self.reg(base + c));
                let v = self.heap.cons(x, y);
                self.set_reg(base + a, v);
            }
            Op::Car => {
                let v = rt::pairs::car(&self.heap, self.reg(base + b))?;
                self.set_reg(base + a, v);
            }
            Op::Cdr => {
                let v = rt::pairs::cdr(&self.heap, self.reg(base + b))?;
                self.set_reg(base + a, v);
            }
            Op::SetCar => {
                let (p, v) = (self.reg(base + a), self.reg(base + b));
                rt::pairs::set_car(&mut self.heap, p, v)?;
            }
            Op::SetCdr => {
                let (p, v) = (self.reg(base + a), self.reg(base + b));
                rt::pairs::set_cdr(&mut self.heap, p, v)?;
            }
            Op::Cadr => {
                return unimplemented_op("fused pair paths (CADR)", "the open-question-1 freeze");
            }
            Op::TypeP => {
                return unimplemented_op("type predicates (TYPEP)", "the open-question-2 freeze");
            }

            // ------------------------------------------------------ calls and returns
            Op::Call => return self.call(base, a, insn.b(), insn.c()),
            Op::TailCall => return self.tail_call(base, a, insn.b()),
            Op::Return => {
                let n = match b {
                    0 => self.take_open_block(base + a)?,
                    _ => b - 1,
                };
                return self.return_registers(base + a, n);
            }
            Op::Return1 => {
                let v = self.reg(base + a);
                return self.return_values(&[v]);
            }
            Op::Apply => {
                // The list's own register is where the spread starts, so its elements
                // overwrite it; the block is written exactly as a `C=0` delivery writes one.
                let first = base + a + b - 1;
                let elems = rt::pairs::list_elements(&self.heap, "apply", self.reg(first))?;
                self.deliver(&elems, first, 0)?;
            }

            // ------------------------------------------------------ closures and variables
            Op::Closure => {
                let child = {
                    let Some(f) = self.state.frames.last() else {
                        return internal("CLOSURE with no frame");
                    };
                    match f.proto.protos.get(usize::from(insn.bx())) {
                        Some(child) => Rc::clone(child),
                        None => return internal("unverified CLOSURE child index"),
                    }
                };
                // Resolve each capture per the child's descriptor table: a parent local
                // becomes (or joins) an open cell over that register; a parent upvalue is
                // the running closure's own cell, shared. Cells and the closure are
                // several allocations with no safepoint in between — allocation never
                // collects, and the cells are rooted through the open list (and then the
                // closure) before the next safepoint can run.
                let mut upvals = Vec::with_capacity(child.upvals.len());
                for desc in &child.upvals {
                    let cell = match *desc {
                        UpvalDesc::ParentLocal(reg) => {
                            self.find_or_open_cell(base + usize::from(reg))
                        }
                        UpvalDesc::ParentUpval(u) => self.upval_cell(usize::from(u))?,
                    };
                    upvals.push(cell);
                }
                let v = self.heap.closure(child, upvals);
                self.set_reg(base + a, v);
            }
            Op::GetUpval => {
                let cell = self.upval_cell(b)?;
                let v = match self.heap.get::<UpvalueCell>(cell) {
                    Some(c) => match c.location {
                        Some(abs) => self.reg(abs),
                        None => c.value,
                    },
                    None => return internal("GETUPVAL through a non-cell"),
                };
                // The only way `undefined` reaches an upvalue is the letrec* black hole:
                // a forward reference the compiler could not rule out statically.
                if v.is_undefined() {
                    return VmErrorKind::UninitializedVariable.err();
                }
                self.set_reg(base + a, v);
            }
            Op::SetUpval => {
                let cell = self.upval_cell(b)?;
                let v = self.reg(base + a);
                let location = match self.heap.get::<UpvalueCell>(cell) {
                    Some(c) => c.location,
                    None => return internal("SETUPVAL through a non-cell"),
                };
                match location {
                    // Open: the register is the shared storage.
                    Some(abs) => self.set_reg(abs, v),
                    None => {
                        if let Some(c) = self.heap.get_mut::<UpvalueCell>(cell) {
                            c.value = v;
                        }
                        self.heap.wb(cell, v);
                    }
                }
            }
            Op::CloseUpvals => self.close_upvals_from(base + a),
            Op::GetGlobal => {
                let sym = self.global_key(usize::from(insn.bx()))?;
                let bound = self
                    .state
                    .globals
                    .resolve(sym)
                    .map(|slot| self.state.globals.get(slot))
                    .filter(|v| !v.is_undefined());
                match bound {
                    Some(v) => self.set_reg(base + a, v),
                    None => {
                        return VmErrorKind::UnboundVariable {
                            name: self.symbol_name(sym),
                        }
                        .err();
                    }
                }
            }
            Op::SetGlobal => {
                let sym = self.global_key(usize::from(insn.bx()))?;
                let slot = self.state.globals.intern(sym);
                let v = self.reg(base + a);
                self.state.globals.set(slot, v);
            }
            Op::GetLocalN => return unimplemented_op("GETLOCALN", "a future inliner"),

            // ------------------------------------------------------ vectors and the bridge
            Op::VecRef => {
                let (vec, idx) = (self.reg(base + b), self.reg(base + c));
                let v = rt::vectors::vec_ref(&self.heap, vec, idx)?;
                self.set_reg(base + a, v);
            }
            Op::VecSet => {
                let (vec, idx, v) = (self.reg(base + a), self.reg(base + b), self.reg(base + c));
                rt::vectors::vec_set(&mut self.heap, vec, idx, v)?;
            }
            Op::NewVec => {
                let (len, fill) = (self.reg(base + b), self.reg(base + c));
                let v = rt::vectors::make_vector(&mut self.heap, len, fill)?;
                self.set_reg(base + a, v);
            }
            Op::PrimCall => {
                let nargs = match b {
                    0 => self.take_open_block(base + a + 1)?,
                    _ => b - 1,
                };
                let result = self.run_native(insn.c().into(), base + a + 1, nargs)?;
                self.deliver(result.values(), base + a, 2)?;
            }

            // ------------------------------------------------------ first-class control
            Op::CaptureCc => {
                let k = self.capture()?;
                self.set_reg(base + a, k);
            }
            Op::WindPush => {
                let (before, after) = (self.reg(base + a), self.reg(base + b));
                let (winds, handlers) = (self.state.winds, self.state.handlers);
                self.state.winds =
                    rt::dynamic::wind_push(&mut self.heap, winds, handlers, before, after);
            }
            Op::WindPop => {
                self.state.winds =
                    rt::dynamic::pop(&self.heap, self.state.winds, Op::WindPop.mnemonic())?;
            }
            Op::HandlerPush => {
                let handler = self.reg(base + a);
                self.state.handlers =
                    rt::dynamic::handler_push(&mut self.heap, self.state.handlers, handler);
            }
            Op::HandlerPop => {
                self.state.handlers =
                    rt::dynamic::pop(&self.heap, self.state.handlers, Op::HandlerPop.mnemonic())?;
            }
            Op::Raise => return self.raise(base, a, b == 1),
        }
        Ok(Flow::Continue)
    }

    // ---------------------------------------------------------------- calls

    /// `CALL A B C`: invoke `R[A]` with `B-1` args, or with the open block when `B=0`;
    /// the results reach the caller as [`Vm::deliver`] describes for C.
    fn call(&mut self, base: usize, a: usize, b: u8, c: u8) -> Result<Flow, VmError> {
        let nargs = match b {
            0 => self.take_open_block(base + a + 1)?,
            _ => usize::from(b) - 1,
        };
        let callee = self.reg(base + a);

        match self.callee_kind(callee) {
            Callee::Closure(proto) => {
                self.call_closure(callee, proto, base + a + 1, nargs, base + a, c)
            }
            Callee::Native(index) => {
                let result = self.run_native(index, base + a + 1, nargs)?;
                self.deliver(result.values(), base + a, c)?;
                Ok(Flow::Continue)
            }
            // The calling frame is abandoned along with the rest of the current stack.
            Callee::Continuation => {
                let args = self.arg_block(base + a + 1, nargs)?;
                self.invoke_continuation(callee, &args)
            }
            Callee::NotCallable => VmErrorKind::NotCallable {
                got: rt::type_name(&self.heap, callee),
            }
            .err(),
        }
    }

    /// Call the closure `callee` on the `nargs` arguments already sitting at absolute register
    /// `args_at`, which becomes the new window's `r0`; its results reach the caller as
    /// [`Vm::deliver`] describes for `nresults`, at `ret_base`.
    fn call_closure(
        &mut self,
        callee: Value,
        proto: Rc<Proto>,
        args_at: usize,
        nargs: usize,
        ret_base: usize,
        nresults: u8,
    ) -> Result<Flow, VmError> {
        self.check_scheme_arity(&proto, nargs)?;
        // The callee enters as the bottom frame, so it costs the limit nothing.
        if proto.never_returns {
            let args = self.arg_block(args_at, nargs)?;
            return self.enter_discarding(callee, proto, &args);
        }
        if self.state.frames.len() >= self.frame_limit {
            return VmErrorKind::StackOverflow {
                limit: self.frame_limit,
            }
            .err();
        }
        self.enter_window(&proto, args_at, nargs);
        self.state.frames.push(Frame {
            proto,
            closure: callee,
            base: args_at,
            pc: 0,
            ret_base,
            nresults,
            site: None,
        });
        Ok(Flow::Continue)
    }

    /// `RAISE A B`: call the boot-time `raise` (`B=0`) or `raise-continuable` (`B=1`) on
    /// `R[A]`, as a `CALL` of it would. The argument is already where the callee's `r0` goes,
    /// and a continuable raise's one result lands back in `R[A]`. Whether the stack is
    /// discarded is `raise`'s own declaration, not this instruction's.
    fn raise(&mut self, base: usize, a: usize, continuable: bool) -> Result<Flow, VmError> {
        let callee = if continuable {
            self.state.raise_continuable
        } else {
            self.state.raise
        };
        let Some(proto) = self
            .heap
            .get::<Closure>(callee)
            .map(|c| Rc::clone(&c.proto))
        else {
            return internal("RAISE ran before the prelude defined its raise procedures");
        };
        self.call_closure(callee, proto, base + a, 1, base + a, 2)
    }

    /// `TAILCALL A B`: replace the current frame. Never grows the frame stack — this is
    /// R7RS §3.5's guarantee, and the reason deep tail recursion runs in constant space.
    fn tail_call(&mut self, base: usize, a: usize, b: u8) -> Result<Flow, VmError> {
        let nargs = match b {
            0 => self.take_open_block(base + a + 1)?,
            _ => usize::from(b) - 1,
        };
        let callee = self.reg(base + a);

        match self.callee_kind(callee) {
            Callee::Closure(proto) => {
                self.check_scheme_arity(&proto, nargs)?;
                if proto.never_returns {
                    let args = self.arg_block(base + a + 1, nargs)?;
                    return self.enter_discarding(callee, proto, &args);
                }
                // The reused frame is about to stop saying which call it serves, so the
                // answer is taken first.
                let site = if proto.spans.is_empty() {
                    self.attribution_span()
                } else {
                    None
                };
                // This frame's extent ends here: any variable it still shares with a
                // closure moves into its cell before the slide overwrites the register.
                self.close_upvals_from(base);
                // Slide the arguments down to the head of the reused window; source
                // starts above destination, so a forward copy cannot clobber its input.
                for i in 0..nargs {
                    let v = self.reg(base + a + 1 + i);
                    self.set_reg(base + i, v);
                }
                self.enter_window(&proto, base, nargs);
                let Some(f) = self.state.frames.last_mut() else {
                    return internal("TAILCALL with no frame");
                };
                f.proto = proto;
                f.closure = callee;
                f.pc = 0;
                f.site = site;
                Ok(Flow::Continue)
            }
            // A tail call to a native runs it and returns its values to the caller of the
            // *current* frame, exactly as call-then-return would.
            Callee::Native(index) => {
                let result = self.run_native(index, base + a + 1, nargs)?;
                self.return_values(result.values())
            }
            Callee::Continuation => {
                let args = self.arg_block(base + a + 1, nargs)?;
                self.invoke_continuation(callee, &args)
            }
            Callee::NotCallable => VmErrorKind::NotCallable {
                got: rt::type_name(&self.heap, callee),
            }
            .err(),
        }
    }

    /// Enter `callee`, a procedure that never returns, as the bottom frame: every open cell
    /// is closed, then the frames, registers and open block are emptied. Nothing is left to
    /// return into, so keeping the caller's stack would only spend frame budget and keep
    /// its values reachable. The wind and handler lists live outside the stack and are
    /// untouched.
    ///
    /// `args` is a copy: the register file it came from is emptied here.
    fn enter_discarding(
        &mut self,
        callee: Value,
        proto: Rc<Proto>,
        args: &[Value],
    ) -> Result<Flow, VmError> {
        // The frames that say which user call this serves are about to go, so the new
        // bottom frame keeps the answer.
        let site = self.attribution_span();
        // Clearing closes from register 0, which moves every variable a discarded frame
        // shared with a closure into its cell before the register goes.
        self.clear_stack();
        self.enter_bottom_frame(callee, proto, args, site);
        Ok(Flow::Continue)
    }

    /// Make `callee` the only frame, over a register file holding just `args`. Returning
    /// from the bottom frame ends the evaluation, so its return descriptor is never read.
    fn enter_bottom_frame(
        &mut self,
        callee: Value,
        proto: Rc<Proto>,
        args: &[Value],
        site: Option<Span>,
    ) {
        self.state.regs.clear();
        self.state.regs.extend_from_slice(args);
        self.enter_window(&proto, 0, args.len());
        self.state.frames.push(Frame {
            proto,
            closure: callee,
            base: 0,
            pc: 0,
            ret_base: 0,
            nresults: 2,
            site,
        });
    }

    /// `CAPTURECC`: the continuation of the current frame's call, as a copy of everything
    /// below that frame. Only the frame's callers can read what is saved, because the call
    /// that made the frame is what the continuation resumes; the frame's own registers stay
    /// out of it, and no upvalue cell is touched.
    fn capture(&mut self) -> Result<Value, VmError> {
        let state = &self.state;
        let Some((top, below)) = state.frames.split_last() else {
            return internal_res("CAPTURECC with no frame");
        };
        // Frame entry sizes the register file over every live window, so the capturing
        // frame's base is always inside it.
        let Some(regs) = state.regs.get(..top.base) else {
            return internal_res("a frame's base lies past the register file");
        };
        // The bottom frame's descriptor is a placeholder: returning from it ends the
        // evaluation, so a continuation made there has no frame to deliver to.
        let ret = (!below.is_empty()).then_some((top.ret_base, top.nresults));
        let snapshot = Snapshot {
            regs: regs.to_vec(),
            frames: below
                .iter()
                .map(|f| SavedFrame {
                    proto: Rc::clone(&f.proto),
                    closure: f.closure,
                    base: f.base,
                    pc: f.pc,
                    ret_base: f.ret_base,
                    nresults: f.nresults,
                    site: f.site,
                })
                .collect(),
            ret,
            winds: state.winds,
            handlers: state.handlers,
        };
        Ok(self.heap.continuation(snapshot))
    }

    /// Make `k`'s snapshot the running state and deliver `args` to it, as if the frame that
    /// captured `k` had returned them. The current stack is abandoned.
    ///
    /// Every open cell closes first, at its register's current value: the register file is
    /// about to be overwritten, and a cell left open would read the snapshot's word instead.
    /// Nothing is re-opened afterwards. A closed cell and its register cannot disagree on
    /// anything a program can observe, because the compiler boxes every variable that
    /// changes once a closure can see it.
    fn invoke_continuation(&mut self, k: Value, args: &[Value]) -> Result<Flow, VmError> {
        self.close_upvals_from(0);
        let Some(continuation) = self.heap.get::<Continuation>(k) else {
            return internal("continuation invoked through a non-continuation");
        };
        let snapshot = &continuation.snapshot;
        let state = &mut self.state;
        state.regs.clear();
        state.regs.extend_from_slice(&snapshot.regs);
        state.frames.clear();
        state.frames.extend(snapshot.frames.iter().map(|f| Frame {
            proto: Rc::clone(&f.proto),
            closure: f.closure,
            base: f.base,
            pc: f.pc,
            ret_base: f.ret_base,
            nresults: f.nresults,
            site: f.site,
        }));
        // A live frame's whole window is always inside the register file, and a lower
        // frame's window can reach past the top frame's, so every restored frame is covered.
        // What the snapshot did not save is dead in its owner and reads as `undefined`.
        let window_end = state
            .frames
            .iter()
            .map(|f| f.base + usize::from(f.proto.max_window))
            .max()
            .unwrap_or(0);
        if state.regs.len() < window_end {
            state.regs.resize(window_end, Value::UNDEFINED);
        }
        state.open_top = None;
        state.winds = snapshot.winds;
        state.handlers = snapshot.handlers;
        match snapshot.ret {
            Some((ret_base, nresults)) => {
                self.deliver(args, ret_base, nresults)?;
                Ok(Flow::Continue)
            }
            // Captured in the bottom frame: the evaluation that made it finishes with these.
            None => {
                self.state.last_results.clear();
                self.state.last_results.extend_from_slice(args);
                Ok(Flow::Done)
            }
        }
    }

    /// Return the `n` registers starting at absolute index `first` from the current frame.
    /// Only two or more values are copied out of the register file: delivery writes to it,
    /// and one value needs no allocation.
    fn return_registers(&mut self, first: usize, n: usize) -> Result<Flow, VmError> {
        match n {
            0 => self.return_values(&[]),
            1 => {
                let v = self.reg(first);
                self.return_values(&[v])
            }
            _ => {
                let Some(block) = self.state.regs.get(first..first + n) else {
                    return internal("returned block outside the register file");
                };
                let values = block.to_vec();
                self.return_values(&values)
            }
        }
    }

    /// Pop the current frame, close its cells, then deliver `values` to its caller — or,
    /// for the outermost frame, finish the evaluation with them as its results.
    fn return_values(&mut self, values: &[Value]) -> Result<Flow, VmError> {
        let Some(frame) = self.state.frames.pop() else {
            return internal("RETURN with no frame");
        };
        // The frame's variables reach the end of their extent: close what its closures
        // still share. The registers are untouched by the pop, so their values are here
        // to copy. (The compiler also emits `CLOSEUPVALS` at non-tail scope exits; this
        // is the frame-exit half, which covers tail paths without a trailing instruction.)
        self.close_upvals_from(frame.base);
        if self.state.frames.is_empty() {
            self.state.last_results.clear();
            self.state.last_results.extend_from_slice(values);
            return Ok(Flow::Done);
        }
        self.deliver(values, frame.ret_base, frame.nresults)?;
        Ok(Flow::Continue)
    }

    /// Hand `values` to the receiving context of a `CALL` whose results land at
    /// `ret_base` and whose C operand was `nresults`. Every way a result reaches a
    /// caller — `RETURN`, `RETURN1` and native results alike — goes through here, so the
    /// count rules live in one place.
    fn deliver(&mut self, values: &[Value], ret_base: usize, nresults: u8) -> Result<(), VmError> {
        match nresults {
            // R7RS §6.10: a continuation made for effect takes any number of values.
            1 => {}
            2 => match values {
                // R7RS leaves zero values in a one-value context unspecified, so the
                // unspecified value is delivered rather than an error raised.
                [] => self.set_reg(ret_base, Value::UNSPECIFIED),
                [v] => self.set_reg(ret_base, *v),
                _ => {
                    return VmErrorKind::WrongValueCount {
                        expected: 1,
                        got: values.len(),
                    }
                    .err();
                }
            },
            0 => {
                let end = ret_base + values.len();
                if self.state.regs.len() < end {
                    self.state.regs.resize(end, Value::UNDEFINED);
                }
                self.state.regs[ret_base..end].copy_from_slice(values);
                self.state.open_top = Some(end);
            }
            n => {
                let expected = usize::from(n) - 1;
                if values.len() != expected {
                    return VmErrorKind::WrongValueCount {
                        expected,
                        got: values.len(),
                    }
                    .err();
                }
                for (i, &v) in values.iter().enumerate() {
                    self.set_reg(ret_base + i, v);
                }
            }
        }
        Ok(())
    }

    /// Length of the open block `[first, open_top)`, consuming it.
    ///
    /// An open-ended operand with no block to read comes only from hand-assembled
    /// bytecode (the compiler always pairs producer and consumer), so it rejects rather
    /// than blaming ruse. The calling instruction is the current frame's
    /// last-dispatched one, which names the rejection.
    fn take_open_block(&mut self, first: usize) -> Result<usize, VmError> {
        if let Some(len) = self
            .state
            .open_top
            .take()
            .and_then(|top| top.checked_sub(first))
        {
            return Ok(len);
        }
        let mnemonic = self
            .state
            .frames
            .last()
            .and_then(|f| f.proto.code.get(f.pc.checked_sub(1)?))
            .and_then(|insn| insn.opcode())
            .map_or("an instruction", Op::mnemonic);
        VmErrorKind::Rejected {
            message: format!("{mnemonic} has an open-ended operand but no open block precedes it"),
        }
        .err()
    }

    /// Copy out the `nargs` call arguments starting at absolute register `first`, for a
    /// callee that replaces the register file they sit in.
    fn arg_block(&self, first: usize, nargs: usize) -> Result<Vec<Value>, VmError> {
        match self.state.regs.get(first..first + nargs) {
            Some(block) => Ok(block.to_vec()),
            None => internal_res("call arguments outside the register file"),
        }
    }

    fn callee_kind(&self, callee: Value) -> Callee {
        if let Some(clos) = self.heap.get::<Closure>(callee) {
            return Callee::Closure(Rc::clone(&clos.proto));
        }
        if let Some(native) = self.heap.get::<NativeProc>(callee) {
            return Callee::Native(native.index);
        }
        if self.heap.get::<Continuation>(callee).is_some() {
            return Callee::Continuation;
        }
        Callee::NotCallable
    }

    fn check_scheme_arity(&self, proto: &Proto, nargs: usize) -> Result<(), VmError> {
        let ok = if proto.has_rest {
            nargs >= usize::from(proto.nparams)
        } else {
            nargs == usize::from(proto.nparams)
        };
        if !ok {
            return VmErrorKind::WrongArity {
                name: proto
                    .name
                    .clone()
                    .unwrap_or_else(|| "#<procedure>".to_string()),
                expected: if proto.has_rest {
                    format!("at least {}", proto.nparams)
                } else {
                    proto.nparams.to_string()
                },
                got: nargs,
            }
            .err();
        }
        Ok(())
    }

    /// Set up a callee window at `base` whose arguments are already in place: collect a
    /// rest list when the prototype takes one, size the register file, and clear the
    /// non-argument remainder. Arity was checked, so `nargs >= nparams` under `has_rest`.
    ///
    /// The rest list is consed *before* the window is sized (pure reads plus allocation,
    /// which never collects) and stored after, because with no extra arguments its
    /// register sits above the argument block and may not exist yet. Argument registers
    /// above a callee window smaller than the block are left stale. That is harmless: they
    /// sit above every live window, which is all the root walk reads, and a later frame
    /// clears its window before using it.
    fn enter_window(&mut self, proto: &Proto, base: usize, nargs: usize) {
        if proto.has_rest {
            let nparams = usize::from(proto.nparams);
            let extras: Vec<Value> = (nparams..nargs).map(|i| self.reg(base + i)).collect();
            let rest = rt::pairs::list(&mut self.heap, &extras);
            self.ensure_window(base, proto.max_window, nparams);
            self.set_reg(base + nparams, rest);
        } else {
            self.ensure_window(base, proto.max_window, nargs);
        }
    }

    /// Run native `index` on the `nargs` values starting at absolute register
    /// `args_base`. Runs framelessly: no bytecode frame, no safepoint.
    fn run_native(
        &mut self,
        index: u32,
        args_base: usize,
        nargs: usize,
    ) -> Result<NativeResult, VmError> {
        let (func, min, max, name) = match self.prims.get(index) {
            Some(def) => (def.func, def.min_args, def.max_args, def.name.clone()),
            // Reachable with malformed input, not through a VM bug: PRIMCALL's index is
            // a residual obligation the verifier leaves to the VM, and a NativeProc can
            // be minted against the wrong VM's table through the public heap API.
            None => return VmErrorKind::UnknownNative { index }.err(),
        };
        if nargs < min || max.is_some_and(|max| nargs > max) {
            return VmErrorKind::WrongArity {
                name,
                expected: PrimDef::expected_text(min, max),
                got: nargs,
            }
            .err();
        }
        // Arguments are copied out (Values are one word) so the native can borrow the
        // heap mutably without aliasing the register file.
        let args: Vec<Value> = self
            .state
            .regs
            .get(args_base..args_base + nargs)
            .map(<[Value]>::to_vec)
            .unwrap_or_default();
        let mut ctx = NativeCtx {
            heap: &mut self.heap,
            out: &mut *self.out,
            globals: &mut self.state.globals,
            winds: &mut self.state.winds,
            handlers: &mut self.state.handlers,
            dead_winds: self.state.dead_winds,
        };
        match func {
            NativeImpl::One(f) => f(&mut ctx, &args).map(NativeResult::One),
            NativeImpl::Many(f) => f(&mut ctx, &args).map(NativeResult::Many),
        }
    }

    // ---------------------------------------------------------------- registers

    /// Grow the register file to cover `[base, base + window)` and clear everything above
    /// the `live` already-written prefix (the arguments). A popped deeper frame may have
    /// left dangling values there, and the root walk reports whole windows.
    fn ensure_window(&mut self, base: usize, window: u8, live: usize) {
        let end = base + usize::from(window);
        if self.state.regs.len() < end {
            self.state.regs.resize(end, Value::UNDEFINED);
        }
        let from = (base + live).min(end);
        for slot in &mut self.state.regs[from..end] {
            *slot = Value::UNDEFINED;
        }
    }

    #[inline]
    fn reg(&self, i: usize) -> Value {
        debug_assert!(i < self.state.regs.len(), "register read out of window");
        self.state.regs.get(i).copied().unwrap_or(Value::UNDEFINED)
    }

    #[inline]
    fn set_reg(&mut self, i: usize, v: Value) {
        debug_assert!(i < self.state.regs.len(), "register write out of window");
        if let Some(slot) = self.state.regs.get_mut(i) {
            *slot = v;
        }
    }

    // ---------------------------------------------------------------- upvalues

    /// The open cell over absolute register `abs`, creating and listing one if no
    /// closure has captured that register yet. Sharing the cell is what makes two
    /// closures over one binding see each other's `set!`s.
    fn find_or_open_cell(&mut self, abs: usize) -> Value {
        if let Some(&(_, cell)) = self.state.open_upvals.iter().find(|&&(i, _)| i == abs) {
            return cell;
        }
        let cell = self.heap.open_upvalue_cell(abs);
        self.state.open_upvals.push((abs, cell));
        cell
    }

    /// The running closure's upvalue cell at `index`. The verifier bounds-checked the
    /// index against the prototype's descriptor table, and the allocator asserts a
    /// closure captures exactly that many cells, so a miss here is a VM bug.
    fn upval_cell(&self, index: usize) -> Result<Value, VmError> {
        let Some(f) = self.state.frames.last() else {
            return internal_res("upvalue access with no frame");
        };
        let Some(clos) = self.heap.get::<Closure>(f.closure) else {
            return internal_res("upvalue access in a frame with no closure");
        };
        match clos.upvals.get(index) {
            Some(&cell) => Ok(cell),
            None => internal_res("upvalue index outran the closure's captures"),
        }
    }

    /// Close every open upvalue at absolute register `floor` or above: copy the
    /// register's value into the cell, mark it closed, and drop it from the open list.
    /// Cheap when the list is empty, which is the common case on every return.
    fn close_upvals_from(&mut self, floor: usize) {
        let mut i = 0;
        while i < self.state.open_upvals.len() {
            let (abs, cell) = self.state.open_upvals[i];
            if abs < floor {
                i += 1;
                continue;
            }
            let v = self.reg(abs);
            if let Some(c) = self.heap.get_mut::<UpvalueCell>(cell) {
                c.location = None;
                c.value = v;
            }
            self.heap.wb(cell, v);
            self.state.open_upvals.swap_remove(i);
        }
    }

    // ---------------------------------------------------------------- frame helpers

    fn skip_if(&mut self, skip: bool) -> Result<(), VmError> {
        if skip {
            let Some(f) = self.state.frames.last_mut() else {
                return internal_unit("skip with no frame");
            };
            f.pc += 1;
        }
        Ok(())
    }

    fn jump(&mut self, sbx: i16) -> Result<(), VmError> {
        let Some(f) = self.state.frames.last_mut() else {
            return internal_unit("jump with no frame");
        };
        // `f.pc` already points past the JMP; the verifier proved the target in bounds.
        let target = f.pc as i64 + i64::from(sbx);
        match usize::try_from(target) {
            Ok(target) => {
                f.pc = target;
                Ok(())
            }
            Err(_) => internal_unit("verified jump left the code"),
        }
    }

    fn konst(&self, index: usize) -> Result<Value, VmError> {
        let Some(f) = self.state.frames.last() else {
            return internal_res("constant read with no frame");
        };
        match f.proto.consts.get(index) {
            Some(&v) => Ok(v),
            None => internal_res("unverified constant index"),
        }
    }

    /// A `GETGLOBAL`/`SETGLOBAL` key: the constant must be a symbol. The verifier cannot
    /// check that (it has no heap), so this is the "slot linker" obligation the spec
    /// leaves to the VM, discharged on every access. A miss is a malformed prototype —
    /// hand-assembled, since the compiler only emits symbol keys — so it rejects rather
    /// than claiming a ruse bug.
    fn global_key(&self, index: usize) -> Result<Value, VmError> {
        let sym = self.konst(index)?;
        if self.heap.get::<Symbol>(sym).is_none() {
            return VmErrorKind::Rejected {
                message: format!("global key constant k{index} is not a symbol"),
            }
            .err();
        }
        Ok(sym)
    }

    fn symbol_name(&self, sym: Value) -> String {
        self.heap
            .get::<Symbol>(sym)
            .map_or_else(|| "#<symbol>".to_string(), |s| s.name.to_string())
    }
}

// ---------------------------------------------------------------- small helpers

fn attach(e: VmError, span: Option<Span>) -> VmError {
    match span {
        Some(span) => e.with_span(span),
        None => e,
    }
}

/// The `LOADIMM` operand is the `value::layout` singleton ordinal. Keyed off the layout
/// constants — like the verifier and the disassembler — so a reordering there re-maps
/// this automatically instead of drifting.
fn singleton(bx: u16) -> Option<Value> {
    use crate::value::layout::{
        SINGLETON_EOF, SINGLETON_FALSE, SINGLETON_NULL, SINGLETON_TRUE, SINGLETON_UNDEFINED,
        SINGLETON_UNSPECIFIED,
    };
    match u64::from(bx) {
        SINGLETON_UNDEFINED => Some(Value::UNDEFINED),
        SINGLETON_UNSPECIFIED => Some(Value::UNSPECIFIED),
        SINGLETON_NULL => Some(Value::NIL),
        SINGLETON_EOF => Some(Value::EOF),
        SINGLETON_FALSE => Some(Value::FALSE),
        SINGLETON_TRUE => Some(Value::TRUE),
        _ => None,
    }
}

fn unimplemented_op(what: &'static str, milestone: &'static str) -> Result<Flow, VmError> {
    Err(VmError::new(VmErrorKind::Unimplemented { what, milestone }))
}

fn internal(detail: &str) -> Result<Flow, VmError> {
    Err(VmError::new(VmErrorKind::Internal {
        detail: detail.to_string(),
    }))
}

fn internal_res<T>(detail: &str) -> Result<T, VmError> {
    Err(VmError::new(VmErrorKind::Internal {
        detail: detail.to_string(),
    }))
}

fn internal_unit(detail: &str) -> Result<(), VmError> {
    Err(VmError::new(VmErrorKind::Internal {
        detail: detail.to_string(),
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::Parser;

    fn eval(vm: &mut Vm, src: &str) -> Value {
        let exprs = Parser::parse_from_str(src).unwrap();
        let mut last = Value::UNSPECIFIED;
        for e in &exprs {
            last = vm.eval_expr(e).unwrap();
        }
        last
    }

    fn quiet_vm() -> Vm {
        Vm::with_output(Box::new(Vec::new()))
    }

    #[test]
    fn a_hand_assembled_call_round_trips() {
        // child: (lambda (x) (+ x 1)); main: (child 41).
        let child = Rc::new(Proto {
            name: Some("inc".to_string()),
            code: vec![
                Insn::iabc(Op::AddI, 1, 0, 1),
                Insn::iabc(Op::Return1, 1, 0, 0),
            ],
            nparams: 1,
            max_window: 2,
            ..Proto::default()
        });
        let main = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::Closure, 0, 0),
                Insn::iasbx(Op::LoadI, 1, 41),
                Insn::iabc(Op::Call, 0, 2, 2),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            protos: vec![child],
            max_window: 2,
            ..Proto::default()
        });
        let mut vm = Vm::bare();
        let v = vm.execute(main).unwrap();
        assert_eq!(v.as_fixnum(), Some(42));
    }

    /// The compiler writes captured variables through cells, not `SETUPVAL`, but the
    /// opcode keeps its meaning: through an open cell it writes the owner's register,
    /// through a closed one the cell itself.
    #[test]
    fn setupval_still_writes_through_open_and_closed_cells() {
        let capturing = |code: Vec<Insn>| {
            Rc::new(Proto {
                code,
                upvals: vec![UpvalDesc::ParentLocal(0)],
                max_window: 1,
                ..Proto::default()
            })
        };
        // `(lambda () (set! v (+ v 1)))` over the parent's r0, and a reader of it.
        let bump = capturing(vec![
            Insn::iabc(Op::GetUpval, 0, 0, 0),
            Insn::iabc(Op::AddI, 0, 0, 1),
            Insn::iabc(Op::SetUpval, 0, 0, 0),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ]);
        let get = capturing(vec![
            Insn::iabc(Op::GetUpval, 0, 0, 0),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ]);
        let mut vm = Vm::bare();
        let keys = [vm.heap_mut().symbol("bump"), vm.heap_mut().symbol("get")];
        let main = Rc::new(Proto {
            code: vec![
                Insn::iasbx(Op::LoadI, 0, 1),
                Insn::iabx(Op::Closure, 1, 1),
                Insn::iabx(Op::Closure, 2, 0),
                // The callee's window starts just above it, so both closures sit below.
                Insn::iabc(Op::Call, 2, 1, 1),
                Insn::iabx(Op::SetGlobal, 2, 0),
                Insn::iabx(Op::SetGlobal, 1, 1),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            consts: keys.to_vec(),
            protos: vec![bump, get],
            max_window: 3,
            ..Proto::default()
        });
        // The first bump ran while r0's cell was open, so r0 itself holds its result.
        let open = vm.execute(main).unwrap();
        assert_eq!(open.as_fixnum(), Some(2));
        // `execute` has returned, so the cell is closed: the next bump writes the cell.
        assert_eq!(eval(&mut vm, "(bump) (get)").as_fixnum(), Some(3));
    }

    #[test]
    fn div_and_quot_dispatch_to_the_runtime() {
        let run = |op: Op, x: i16, y: i16| {
            let proto = Rc::new(Proto {
                code: vec![
                    Insn::iasbx(Op::LoadI, 0, x),
                    Insn::iasbx(Op::LoadI, 1, y),
                    Insn::iabc(op, 2, 0, 1),
                    Insn::iabc(Op::Return1, 2, 0, 0),
                ],
                max_window: 3,
                ..Proto::default()
            });
            let mut vm = Vm::bare();
            let result = vm.execute(proto);
            result.map(|v| rt::arith::unbox(&vm.heap, v))
        };

        assert_eq!(
            run(Op::Div, 1, 3).unwrap(),
            Some(crate::num::Num::rational(1.into(), 3.into()).unwrap())
        );
        assert_eq!(
            run(Op::Quot, -13, 4).unwrap(),
            Some(crate::num::Num::int(-3))
        );
        assert_eq!(
            run(Op::Quot, 5, 0).unwrap_err().kind,
            VmErrorKind::DivisionByZero { op: "quotient" }
        );
    }

    #[test]
    fn execute_rejects_a_malformed_prototype_at_the_boundary() {
        let bad = Rc::new(Proto {
            code: vec![Insn::iabc(Op::Return1, 9, 0, 0)],
            max_window: 1,
            ..Proto::default()
        });
        let err = Vm::bare().execute(bad).unwrap_err();
        assert!(matches!(err.kind, VmErrorKind::Rejected { .. }));
    }

    #[test]
    fn unimplemented_opcodes_are_typed_refusals() {
        let proto = Rc::new(Proto {
            code: vec![
                Insn::iabc(Op::JmpIdx, 0, 0, 0),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            max_window: 1,
            ..Proto::default()
        });
        let err = Vm::bare().execute(proto).unwrap_err();
        assert!(matches!(
            err.kind,
            VmErrorKind::Unimplemented {
                milestone: "M4",
                ..
            }
        ));
    }

    /// `RAISE` calls the closures the prelude boot stored, not whatever the public names are
    /// bound to now, and `B` picks between them: only the non-continuable `raise` treats a
    /// handler that returns as an error.
    #[test]
    fn raise_enters_the_boot_procedures() {
        let mut vm = quiet_vm();
        eval(&mut vm, "(define (h e) (* e 2))");
        let handler = vm.global("h").unwrap();
        let uncaught = Rc::new(Proto {
            code: vec![
                Insn::iasbx(Op::LoadI, 0, 7),
                Insn::iabc(Op::Raise, 0, 0, 0),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            max_window: 1,
            ..Proto::default()
        });
        let continuable = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::LoadK, 0, 0),
                Insn::iasbx(Op::HandlerPush, 0, 0),
                Insn::iasbx(Op::LoadI, 1, 21),
                Insn::iabc(Op::Raise, 1, 1, 0),
                Insn::iabc(Op::HandlerPop, 0, 0, 0),
                Insn::iabc(Op::Return1, 1, 0, 0),
            ],
            consts: vec![handler],
            max_window: 3,
            ..Proto::default()
        });
        let returning = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::LoadK, 0, 0),
                Insn::iasbx(Op::HandlerPush, 0, 0),
                Insn::iasbx(Op::LoadI, 1, 21),
                Insn::iabc(Op::Raise, 1, 0, 0),
                Insn::iabc(Op::HandlerPop, 0, 0, 0),
                Insn::iabc(Op::Return1, 1, 0, 0),
            ],
            consts: vec![handler],
            max_window: 3,
            ..Proto::default()
        });
        let check = |vm: &mut Vm| {
            let err = vm.execute(Rc::clone(&uncaught)).unwrap_err();
            assert_eq!(
                err.kind,
                VmErrorKind::Uncaught {
                    description: "uncaught exception: 7".to_string()
                }
            );
            let v = vm.execute(Rc::clone(&continuable)).unwrap();
            assert_eq!(v.as_fixnum(), Some(42));
            let err = vm.execute(Rc::clone(&returning)).unwrap_err();
            assert!(
                matches!(&err.kind, VmErrorKind::Uncaught { description }
                    if description.contains("handler returned")),
                "{err}"
            );
        };
        check(&mut vm);
        eval(&mut vm, "(define (raise x) 'hijacked)");
        eval(&mut vm, "(define (raise-continuable x) 'hijacked)");
        check(&mut vm);
    }

    #[test]
    fn tail_calls_reuse_the_frame_under_a_tiny_limit() {
        const N: i64 = if cfg!(miri) { 300 } else { 20_000 };
        let mut vm = Vm::bare();
        vm.set_frame_limit(4);
        eval(
            &mut vm,
            "(define (loop n) (if (= n 0) 'done (loop (- n 1))))",
        );
        let done = eval(&mut vm, "'done");
        assert_eq!(eval(&mut vm, &format!("(loop {N})")), done);
    }

    /// The safety-critical path under Miri: collections fire at the safepoint while the
    /// register windows, frames and globals are live, and everything reachable survives.
    /// A hole in `VmState`'s `Trace` impl is a use-after-free this test makes loud.
    #[test]
    fn safepoint_collections_keep_every_live_register() {
        let mut vm = quiet_vm();
        // ~0.96 MB kept alive through a global pushes the heap near the 1 MB collection
        // floor, so the churn below crosses it mid-loop with live frames on the stack.
        eval(&mut vm, "(define keep (make-vector 120000 7))");
        let v = eval(
            &mut vm,
            "(define (churn n acc)
               (if (= n 0) acc (churn (- n 1) (car (cons (+ acc 1) '())))))
             (churn 3000 0)",
        );
        assert_eq!(v.as_fixnum(), Some(3000));
        assert!(
            vm.heap().collections() > 0,
            "the churn must have crossed a safepoint"
        );
        // The globally held vector survived the collections intact.
        assert_eq!(
            eval(&mut vm, "(vector-ref keep 119999)").as_fixnum(),
            Some(7)
        );
    }

    /// The adversarial review's reproduced use-after-free: a prototype compiled but not
    /// yet executed must survive intervening evaluations that collect. The `compiled`
    /// slot in `VmState` is the root that makes this hold.
    #[test]
    fn a_compiled_prototype_survives_intervening_collections() {
        const CHURN: i64 = if cfg!(miri) { 2_000 } else { 200_000 };
        let mut vm = quiet_vm();

        let exprs = Parser::parse_from_str("'(\"alpha\" \"beta\" (1 2 3))").unwrap();
        let proto = vm.compile_only(&exprs[0]).unwrap();

        // Enough garbage to cross the collection threshold several times over.
        eval(&mut vm, "(define keep (make-vector 120000 0))");
        eval(
            &mut vm,
            &format!(
                "(define (mk n acc) (if (= n 0) acc (mk (- n 1) (cons (cons n n) '()))))
                 (mk {CHURN} '())"
            ),
        );
        assert!(vm.heap().collections() > 0, "the churn must collect");

        let v = vm.execute(proto).unwrap();
        let text = crate::rt::write::value_to_string(vm.heap(), v, crate::rt::write::Style::Write);
        assert_eq!(text, "(\"alpha\" \"beta\" (1 2 3))");
    }

    /// R7RS §5.1: a top-level begin is a sequence of top-level forms, so a define inside
    /// it must revoke the inlining licence for the forms after it.
    #[test]
    fn a_top_level_begin_sequences_the_inlining_licence() {
        let mut vm = Vm::bare();
        let v = eval(&mut vm, "(begin (define + -) (+ 10 1))");
        assert_eq!(v.as_fixnum(), Some(9));
        // And the redefinition escapes the begin, like any top-level define.
        assert_eq!(eval(&mut vm, "(+ 5 2)").as_fixnum(), Some(3));
    }

    #[test]
    fn malformed_global_keys_and_native_indices_reject_rather_than_blame_ruse() {
        // GETGLOBAL whose key constant is a fixnum: passes the verifier (which only
        // bounds-checks), must reject at the trust boundary.
        let proto = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::GetGlobal, 0, 0),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            consts: vec![Value::fixnum(7).unwrap()],
            max_window: 1,
            ..Proto::default()
        });
        let mut vm = Vm::bare();
        let err = vm.execute(proto).unwrap_err();
        assert!(matches!(err.kind, VmErrorKind::Rejected { .. }), "{err}");

        // A NativeProc naming a table entry that does not exist.
        let bogus = vm.heap.native_proc("ghost", 9_999);
        let sym = vm.heap.symbol("ghost");
        vm.state.globals.define_builtin(sym, bogus);
        let exprs = Parser::parse_from_str("(ghost)").unwrap();
        let err = vm.eval_expr(&exprs[0]).unwrap_err();
        let error::RuseError::Vm(err) = err else {
            panic!("expected a runtime error, got {err}");
        };
        assert_eq!(err.kind, VmErrorKind::UnknownNative { index: 9_999 });
    }

    /// `(lambda () (values 1 2))`, hand-assembled.
    fn two_values() -> Rc<Proto> {
        Rc::new(Proto {
            code: vec![
                Insn::iasbx(Op::LoadI, 0, 1),
                Insn::iasbx(Op::LoadI, 1, 2),
                Insn::iabc(Op::Return, 0, 3, 0),
            ],
            max_window: 2,
            ..Proto::default()
        })
    }

    /// Run `code` as a chunk with a window of 4 whose child p0 is `two_values`.
    fn run_over_two_values(vm: &mut Vm, code: Vec<Insn>) -> Result<Value, VmError> {
        vm.execute(Rc::new(Proto {
            code,
            protos: vec![two_values()],
            max_window: 4,
            ..Proto::default()
        }))
    }

    fn fixnums(vs: &[Value]) -> Vec<i64> {
        vs.iter().filter_map(|v| v.as_fixnum()).collect()
    }

    fn written(vm: &Vm, v: Value) -> String {
        crate::rt::write::value_to_string(vm.heap(), v, crate::rt::write::Style::Write)
    }

    #[test]
    fn value_counts_follow_the_delivery_table() {
        let clo = Insn::iabx(Op::Closure, 0, 0);
        let call = |c| Insn::iabc(Op::Call, 0, 1, c);
        let ret1 = Insn::iabc(Op::Return1, 0, 0, 0);
        let mut vm = Vm::bare();
        // C=0 then RETURN B=0: every value reaches the bottom frame.
        let v = run_over_two_values(&mut vm, vec![clo, call(0), Insn::iabc(Op::Return, 0, 0, 0)])
            .unwrap();
        assert_eq!(v.as_fixnum(), Some(1));
        assert_eq!(fixnums(vm.last_values()), [1, 2]);
        // C=1 discards any number of values.
        let v = run_over_two_values(
            &mut vm,
            vec![clo, call(1), Insn::iasbx(Op::LoadI, 0, 7), ret1],
        )
        .unwrap();
        assert_eq!(v.as_fixnum(), Some(7));
        // C=2 wants exactly one.
        let e = run_over_two_values(&mut vm, vec![clo, call(2), ret1]).unwrap_err();
        assert_eq!(
            e.kind,
            VmErrorKind::WrongValueCount {
                expected: 1,
                got: 2
            }
        );
        // C=3 wants exactly two, C=4 exactly three.
        run_over_two_values(&mut vm, vec![clo, call(3), Insn::iabc(Op::Return, 0, 3, 0)]).unwrap();
        assert_eq!(fixnums(vm.last_values()), [1, 2]);
        let e = run_over_two_values(&mut vm, vec![clo, call(4), ret1]).unwrap_err();
        assert_eq!(
            e.kind,
            VmErrorKind::WrongValueCount {
                expected: 3,
                got: 2
            }
        );
    }

    #[test]
    fn an_open_block_feeds_the_next_call() {
        let mut vm = Vm::bare();
        let list = vm.global("list").unwrap();
        // `(list (values 1 2))`, spread: the open block is the argument list.
        let spread = |rest: &[Insn]| {
            let mut code = vec![
                Insn::iabx(Op::LoadK, 0, 0),
                Insn::iabx(Op::Closure, 1, 0),
                Insn::iabc(Op::Call, 1, 1, 0),
            ];
            code.extend_from_slice(rest);
            Rc::new(Proto {
                code,
                consts: vec![list],
                protos: vec![two_values()],
                max_window: 4,
                ..Proto::default()
            })
        };
        let call = Insn::iabc(Op::Call, 0, 0, 2);
        let ret1 = Insn::iabc(Op::Return1, 0, 0, 0);
        let v = vm.execute(spread(&[call, ret1])).unwrap();
        assert_eq!(written(&vm, v), "(1 2)");

        let tail = Insn::iabc(Op::TailCall, 0, 0, 0);
        let v = vm.execute(spread(&[tail])).unwrap();
        assert_eq!(written(&vm, v), "(1 2)");
    }

    #[test]
    fn a_native_result_in_an_open_context_is_one_value() {
        let mut vm = Vm::bare();
        let list = vm.global("list").unwrap();
        // `(list 5)` with C=0: one value, delivered as an open block of length one.
        let proto = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::LoadK, 0, 0),
                Insn::iasbx(Op::LoadI, 1, 5),
                Insn::iabc(Op::Call, 0, 2, 0),
                Insn::iabc(Op::Return, 0, 0, 0),
            ],
            consts: vec![list],
            max_window: 2,
            ..Proto::default()
        });
        let v = vm.execute(proto).unwrap();
        assert_eq!(written(&vm, v), "(5)");
        assert_eq!(vm.last_values().len(), 1);
    }

    #[test]
    fn zero_values_in_a_one_value_context_are_unspecified() {
        let none = Rc::new(Proto {
            code: vec![Insn::iabc(Op::Return, 0, 1, 0)],
            ..Proto::default()
        });
        let run = |vm: &mut Vm, c: u8, ret: Insn| {
            vm.execute(Rc::new(Proto {
                code: vec![
                    Insn::iabx(Op::Closure, 0, 0),
                    Insn::iabc(Op::Call, 0, 1, c),
                    ret,
                ],
                protos: vec![Rc::clone(&none)],
                max_window: 1,
                ..Proto::default()
            }))
            .unwrap()
        };
        let mut vm = Vm::bare();
        let v = run(&mut vm, 2, Insn::iabc(Op::Return1, 0, 0, 0));
        assert!(v.is_unspecified());
        run(&mut vm, 0, Insn::iabc(Op::Return, 0, 0, 0));
        assert!(vm.last_values().is_empty());
    }

    /// Runs the dispatch loop over hand-built frames, bypassing `execute` and its
    /// verifier: verified code cannot reach an open-ended operand with no block pending,
    /// so this refusal is defense in depth for an unverified entry, and it still has to
    /// name the offending instruction.
    #[test]
    fn an_open_operand_with_nothing_open_is_rejected_by_name() {
        let mut vm = Vm::bare();
        for insn in [
            Insn::iabc(Op::Call, 0, 0, 1),
            Insn::iabc(Op::TailCall, 0, 0, 0),
            Insn::iabc(Op::PrimCall, 0, 0, 0),
            Insn::iabc(Op::Return, 0, 0, 0),
        ] {
            vm.state.regs = vec![Value::UNDEFINED];
            vm.state.frames.push(Frame {
                proto: Rc::new(Proto {
                    code: vec![insn, Insn::iabc(Op::Return1, 0, 0, 0)],
                    max_window: 1,
                    ..Proto::default()
                }),
                closure: Value::UNDEFINED,
                base: 0,
                pc: 0,
                ret_base: 0,
                nresults: 2,
                site: None,
            });
            let err = vm.run().unwrap_err();
            vm.state.frames.clear();
            vm.state.regs.clear();
            let VmErrorKind::Rejected { message } = err.kind else {
                panic!("expected a rejection, got {err}");
            };
            let mnemonic = insn.opcode().unwrap().mnemonic();
            assert!(message.starts_with(mnemonic), "{message}");
        }
    }

    #[test]
    fn execute_refuses_an_open_operand_with_no_producer_at_load() {
        let proto = Rc::new(Proto {
            code: vec![
                Insn::iabc(Op::Call, 0, 0, 1),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            max_window: 1,
            ..Proto::default()
        });
        let verdict = verify(&proto).unwrap_err();
        assert_eq!(
            verdict.kind,
            crate::bytecode::VerifyErrorKind::OpenArgsWithoutProducer {
                mnemonic: Op::Call.mnemonic()
            }
        );
        let err = Vm::bare().execute(proto).unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::Rejected {
                message: verdict.to_string()
            }
        );
    }

    #[test]
    fn an_empty_begin_leaves_no_stale_values() {
        let mut vm = Vm::bare();
        run_over_two_values(
            &mut vm,
            vec![
                Insn::iabx(Op::Closure, 0, 0),
                Insn::iabc(Op::Call, 0, 1, 0),
                Insn::iabc(Op::Return, 0, 0, 0),
            ],
        )
        .unwrap();
        assert_eq!(vm.last_values().len(), 2);
        let v = eval(&mut vm, "(begin)");
        assert!(v.is_unspecified());
        assert!(vm.last_values().is_empty());
    }

    /// Six pairs in `regs[0..6]` under one frame whose window covers only two of them,
    /// then a collection with `open_top` as given. The pairs are returned for the caller
    /// to ask the heap about.
    fn collect_over_six_registers(vm: &mut Vm, open_top: Option<usize>) -> Vec<Value> {
        let pairs: Vec<Value> = (0..6)
            .map(|i| {
                let n = vm.heap.integer(i);
                vm.heap.cons(n, Value::NIL)
            })
            .collect();
        vm.state.regs = pairs.clone();
        vm.state.frames.push(Frame {
            proto: Rc::new(Proto {
                code: vec![Insn::iabc(Op::Return1, 0, 0, 0)],
                max_window: 2,
                ..Proto::default()
            }),
            closure: Value::UNDEFINED,
            base: 0,
            pc: 0,
            ret_base: 0,
            nresults: 2,
            site: None,
        });
        vm.state.open_top = open_top;
        roots::safepoint(&mut vm.heap, &vm.state);
        vm.state.frames.clear();
        vm.state.regs.clear();
        vm.state.open_top = None;
        pairs
    }

    #[test]
    fn an_open_block_past_the_window_is_rooted() {
        let mut vm = quiet_vm();
        let pairs = collect_over_six_registers(&mut vm, Some(6));
        assert!(pairs.iter().all(|&p| vm.heap().contains(p)));

        // Without the open top only the window's two registers are roots.
        let pairs = collect_over_six_registers(&mut vm, None);
        assert!(pairs[..2].iter().all(|&p| vm.heap().contains(p)));
        assert!(pairs[2..].iter().all(|&p| !vm.heap().contains(p)));
    }

    /// `LOADK r0 k0; LOADK r1 k1; APPLY 0 2 0`, then `rest`, in a chunk of `window`
    /// registers: the list `k1` spread into an open block for `rest` to consume, with
    /// `k0` as the callee at r0.
    fn apply_over(callee: Value, list: Value, window: u8, rest: &[Insn]) -> Rc<Proto> {
        let mut code = vec![
            Insn::iabx(Op::LoadK, 0, 0),
            Insn::iabx(Op::LoadK, 1, 1),
            Insn::iabc(Op::Apply, 0, 2, 0),
        ];
        code.extend_from_slice(rest);
        Rc::new(Proto {
            code,
            consts: vec![callee, list],
            max_window: window,
            ..Proto::default()
        })
    }

    fn fixnum_list(vm: &mut Vm, items: &[i64]) -> Value {
        let items: Vec<Value> = items.iter().filter_map(|&n| Value::fixnum(n)).collect();
        rt::pairs::list(&mut vm.heap, &items)
    }

    #[test]
    fn apply_spreads_a_list_into_an_open_block() {
        let mut vm = Vm::bare();
        let plus = vm.global("+").unwrap();
        let call_then_return = [
            Insn::iabc(Op::Call, 0, 0, 2),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ];
        let run = |vm: &mut Vm, list: Value, window: u8| {
            vm.execute(apply_over(plus, list, window, &call_then_return))
        };

        let list = fixnum_list(&mut vm, &[1, 2, 3]);
        assert_eq!(run(&mut vm, list, 2).unwrap().as_fixnum(), Some(6));

        let improper = vm
            .heap
            .cons(Value::fixnum(1).unwrap(), Value::fixnum(2).unwrap());
        let e = run(&mut vm, improper, 2).unwrap_err();
        assert!(
            matches!(e.kind, VmErrorKind::WrongType { op: "apply", .. }),
            "{e}"
        );

        // A cyclic list is as improper as a dotted one, and must return rather than spin.
        let tail = vm.heap.cons(Value::fixnum(2).unwrap(), Value::NIL);
        let cyclic = vm.heap.cons(Value::fixnum(1).unwrap(), tail);
        rt::pairs::set_cdr(&mut vm.heap, tail, cyclic).unwrap();
        let e = run(&mut vm, cyclic, 2).unwrap_err();
        assert!(
            matches!(e.kind, VmErrorKind::WrongType { op: "apply", .. }),
            "{e}"
        );

        // A block of a thousand values in a window of two registers.
        let long = fixnum_list(&mut vm, &[1; 1000]);
        assert_eq!(run(&mut vm, long, 2).unwrap().as_fixnum(), Some(1000));
    }

    #[test]
    fn a_closure_takes_an_open_block_through_call_and_tailcall() {
        let mut vm = Vm::bare();
        eval(&mut vm, "(define (sum3 a b c) (+ a b c))");
        let sum3 = vm.global("sum3").unwrap();
        let list = fixnum_list(&mut vm, &[1, 2, 3]);

        let via_call = [
            Insn::iabc(Op::Call, 0, 0, 2),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ];
        let v = vm.execute(apply_over(sum3, list, 2, &via_call)).unwrap();
        assert_eq!(v.as_fixnum(), Some(6));

        let via_tailcall = [Insn::iabc(Op::TailCall, 0, 0, 0)];
        let v = vm
            .execute(apply_over(sum3, list, 2, &via_tailcall))
            .unwrap();
        assert_eq!(v.as_fixnum(), Some(6));
    }

    #[test]
    fn a_rest_parameter_collects_a_block_longer_than_its_window() {
        let mut vm = Vm::bare();
        // `(lambda (a . rest) (values a rest))` in a window of two registers.
        let split = Rc::new(Proto {
            code: vec![Insn::iabc(Op::Return, 0, 3, 0)],
            nparams: 1,
            has_rest: true,
            max_window: 2,
            ..Proto::default()
        });
        let list = fixnum_list(&mut vm, &[1, 2, 3, 4, 5, 6]);
        // The block runs from r1 to r6, past the callee's window and the chunk's alike.
        let chunk = Rc::new(Proto {
            code: vec![
                Insn::iabx(Op::Closure, 0, 0),
                Insn::iabx(Op::LoadK, 1, 0),
                Insn::iabc(Op::Apply, 0, 2, 0),
                Insn::iabc(Op::Call, 0, 0, 3),
                Insn::iabc(Op::Return, 0, 3, 0),
            ],
            consts: vec![list],
            protos: vec![split],
            max_window: 2,
            ..Proto::default()
        });
        let v = vm.execute(chunk).unwrap();
        assert_eq!(v.as_fixnum(), Some(1));
        let [_, rest] = vm.last_values() else {
            panic!("expected two values, got {}", vm.last_values().len());
        };
        assert_eq!(written(&vm, *rest), "(2 3 4 5 6)");
    }

    #[test]
    fn primcall_takes_an_open_block() {
        let mut vm = Vm::bare();
        let Some((index, _)) = vm.prims.lookup("list") else {
            panic!("list is a core primitive");
        };
        let index = u8::try_from(index).unwrap();
        let list = fixnum_list(&mut vm, &[7, 8, 9]);
        // PRIMCALL names its native by index and ignores r0, so the callee is a filler.
        let proto = apply_over(
            Value::NIL,
            list,
            2,
            &[
                Insn::iabc(Op::PrimCall, 0, 0, index),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
        );
        let v = vm.execute(proto).unwrap();
        assert_eq!(written(&vm, v), "(7 8 9)");
    }

    #[test]
    fn natives_work_through_call_tailcall_and_primcall() {
        let mut vm = Vm::bare();
        // PRIMCALL: licensed direct emission. CALL: through a variable. TAILCALL: a
        // native in tail position of a closure.
        assert_eq!(eval(&mut vm, "(car '(7 8))").as_fixnum(), Some(7));
        assert_eq!(
            eval(&mut vm, "(define f car) (f '(9 8))").as_fixnum(),
            Some(9)
        );
        assert_eq!(
            eval(&mut vm, "(define (g p) (car p)) (define h g) (h '(5))").as_fixnum(),
            Some(5)
        );
    }

    #[test]
    fn the_prelude_loads() {
        assert_eq!(Vm::new().boot_error(), None);
    }

    #[test]
    fn a_failed_prelude_refuses_every_evaluation() {
        let mut vm = Vm::bare();
        vm.boot_error = Some("a stand-in failure".to_string());
        let err = vm.eval_str("1").unwrap_err();
        let error::RuseError::Vm(err) = err else {
            panic!("expected a runtime error, got {err}");
        };
        assert_eq!(
            err.kind,
            VmErrorKind::Internal {
                detail: "the prelude failed to load: a stand-in failure".to_string()
            }
        );
    }

    #[test]
    fn prelude_mode_compiles_intrinsics() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (%t p c) (%call-with-values p c))")
            .unwrap();
        // A private definition has only its alias.
        assert!(vm.global("%t").is_none());
        let Some(closure) = vm.global(&globals::alias("%t")) else {
            panic!("the alias is unbound");
        };
        let Some(closure) = vm.heap.get::<Closure>(closure) else {
            panic!("the alias is not bound to a closure");
        };
        let listing = crate::disasm::disassemble(&vm.heap, &closure.proto);
        let producer = listing
            .lines()
            .position(|l| l.contains("CALL ") && l.contains("all results"));
        let consumer = listing.lines().position(|l| l.contains("TAILCALL"));
        assert!(
            matches!((producer, consumer), (Some(p), Some(c)) if p + 1 == c),
            "{listing}"
        );
    }

    /// The point of the private namespace: prelude code names its helpers through
    /// aliases, so redefining the public name leaves the prelude's own call alone.
    #[test]
    fn a_public_redefinition_leaves_prelude_references_alone() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (helper) 'real) (define (uses-helper) (helper))")
            .unwrap();
        eval(&mut vm, "(define (helper) 'hijacked)");
        let real = eval(&mut vm, "(uses-helper)");
        assert_eq!(written(&vm, real), "real");
        let hijacked = eval(&mut vm, "(helper)");
        assert_eq!(written(&vm, hijacked), "hijacked");
    }

    #[test]
    fn intrinsics_are_ordinary_identifiers_outside_the_prelude() {
        let mut vm = Vm::bare();
        let err = vm.eval_str("(%capture)").unwrap_err();
        let error::RuseError::Vm(err) = err else {
            panic!("expected a runtime error, got {err}");
        };
        assert_eq!(
            err.kind,
            VmErrorKind::UnboundVariable {
                name: "%capture".to_string()
            }
        );
    }

    #[test]
    fn an_intrinsic_with_the_wrong_argument_count_is_bad_syntax() {
        let mut vm = Vm::bare();
        for src in ["(%capture 1)", "(%apply f)", "(%wind-push a b c)"] {
            let err = vm.eval_prelude_str(src).unwrap_err();
            assert!(
                matches!(
                    err,
                    error::RuseError::Compile(crate::compiler::CompileError::BadSyntax { .. })
                ),
                "{src}: {err}"
            );
        }
    }

    #[test]
    fn a_never_returning_procedure_discards_its_callers_stack() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-call f) (%never-returns) (f))")
            .unwrap();
        // Nothing is left to return to, so the procedure's value ends the evaluation.
        assert_eq!(
            eval(&mut vm, "(+ 1 (nr-call (lambda () 5)))").as_fixnum(),
            Some(5)
        );
        assert_eq!(
            eval(&mut vm, "(define (g) (nr-call (lambda () 6))) (+ 1 (g))").as_fixnum(),
            Some(6)
        );
        // A closure made in a discarded frame keeps its captured variable.
        assert_eq!(
            eval(
                &mut vm,
                "(define (h x) (nr-call (lambda () (* x 2)))) (+ 1 (h 21))"
            )
            .as_fixnum(),
            Some(42)
        );
        // The callee gets the whole frame budget: 40 frames down, 40 more would pass a
        // limit of 50.
        vm.set_frame_limit(50);
        eval(
            &mut vm,
            "(define (deep n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))",
        );
        eval(
            &mut vm,
            "(define (down n) (if (= n 0) (nr-call (lambda () (deep 40))) (+ 1 (down (- n 1)))))",
        );
        assert_eq!(eval(&mut vm, "(down 40)").as_fixnum(), Some(40));
    }

    #[test]
    fn a_discard_takes_its_arguments_from_an_open_block() {
        let mut vm = quiet_vm();
        vm.eval_prelude_str("(define (nr-rest . xs) (%never-returns) xs)")
            .unwrap();
        let v = eval(
            &mut vm,
            "(+ 1 (length (call-with-values (lambda () (values 1 2 3)) nr-rest)))",
        );
        assert_eq!(written(&vm, v), "(1 2 3)");
    }

    /// The block outruns both the chunk's window and the discarded callee's, and every value
    /// still arrives, through `CALL` and through `TAILCALL` alike.
    #[test]
    fn a_discard_takes_an_open_block_longer_than_the_callees_window() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-rest . xs) (%never-returns) xs)")
            .unwrap();
        let nr_rest = vm.global("nr-rest").unwrap();
        let items: Vec<i64> = (1..=30).collect();
        let list = fixnum_list(&mut vm, &items);
        let want = format!(
            "({})",
            items
                .iter()
                .map(i64::to_string)
                .collect::<Vec<_>>()
                .join(" ")
        );
        let via_call = [
            Insn::iabc(Op::Call, 0, 0, 2),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ];
        let via_tailcall = [Insn::iabc(Op::TailCall, 0, 0, 0)];
        for rest in [&via_call[..], &via_tailcall[..]] {
            let v = vm.execute(apply_over(nr_rest, list, 2, rest)).unwrap();
            assert_eq!(written(&vm, v), want);
        }
    }

    /// A discarding procedure's values end the evaluation as any bottom frame's do: all of
    /// them, or none.
    #[test]
    fn a_never_returning_procedure_yields_its_values_to_the_bottom_frame() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-two) (%never-returns) (values 1 2))")
            .unwrap();
        vm.eval_prelude_str("(define (nr-none) (%never-returns) (values))")
            .unwrap();
        // Each is called with work still pending, which the discard throws away.
        eval(&mut vm, "(+ 1 (nr-two))");
        assert_eq!(fixnums(vm.last_values()), [1, 2]);
        eval(&mut vm, "(+ 1 (nr-none))");
        assert!(vm.last_values().is_empty());
    }

    /// A never-returning procedure enters as the bottom frame, so the frame limit has nothing
    /// to refuse, even when the caller sits in the last frame the limit allows.
    #[test]
    fn a_never_returning_call_is_exempt_from_the_frame_limit() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-id x) (%never-returns) x)")
            .unwrap();
        vm.set_frame_limit(8);
        eval(
            &mut vm,
            "(define (down n) (if (= n 0) (+ 1 (nr-id 7)) (+ 1 (down (- n 1)))))",
        );
        // The top-level call is a tail call, so the chunk's frame is reused: depth 7 puts the
        // last `down` in the eighth and last frame, and depth 8 overflows on its own.
        for depth in 0..=7 {
            let v = eval(&mut vm, &format!("(down {depth})"));
            assert_eq!(v.as_fixnum(), Some(7), "depth {depth}");
        }
        let Err(error::RuseError::Vm(e)) = vm.eval_str("(down 8)") else {
            panic!("expected a VM error");
        };
        assert!(matches!(e.kind, VmErrorKind::StackOverflow { limit: 8 }));
    }

    #[test]
    fn a_never_returning_procedure_checks_its_arity_before_discarding() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-id x) (%never-returns) x)")
            .unwrap();
        let Err(error::RuseError::Vm(e)) = vm.eval_str("(+ 1 (nr-id 1 2))") else {
            panic!("expected a VM error");
        };
        assert!(matches!(e.kind, VmErrorKind::WrongArity { got: 2, .. }));
    }

    #[test]
    fn an_error_after_a_discard_keeps_the_callers_span() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-car x) (%never-returns) (car x))")
            .unwrap();
        let Err(error::RuseError::Vm(e)) = vm.eval_str("(+ 1 (nr-car 5))") else {
            panic!("expected a VM error");
        };
        assert!(matches!(e.kind, VmErrorKind::WrongType { op: "car", .. }));
        assert_eq!(e.span.map(|s| (s.offset(), s.len())), Some((5, 10)));
    }

    #[test]
    fn the_flag_is_prelude_only_and_shows_in_listings() {
        let mut vm = Vm::bare();
        vm.eval_prelude_str("(define (nr-id x) (%never-returns) x)")
            .unwrap();
        let Some(closure) = vm.global(&globals::alias("nr-id")) else {
            panic!("the alias is unbound");
        };
        let Some(closure) = vm.heap.get::<Closure>(closure) else {
            panic!("the alias is not bound to a closure");
        };
        let listing = crate::disasm::disassemble(&vm.heap, &closure.proto);
        assert!(listing.contains("never_returns"), "{listing}");

        let err = vm.eval_str("((lambda () (%never-returns) 1))").unwrap_err();
        let error::RuseError::Vm(err) = err else {
            panic!("expected a runtime error, got {err}");
        };
        assert_eq!(
            err.kind,
            VmErrorKind::UnboundVariable {
                name: "%never-returns".to_string()
            }
        );
    }

    #[test]
    fn a_live_continuation_survives_a_collection_and_is_reentered() {
        let mut vm = quiet_vm();
        eval(&mut vm, "(define k #f)");
        // After the first evaluation, the continuation's saved registers are the list's only root.
        eval(
            &mut vm,
            "(define (f) (let ((kept (list 'kept))) (cons (call/cc (lambda (c) (set! k c) 1)) kept)))",
        );
        eval(&mut vm, "(f)");
        roots::safepoint(&mut vm.heap, &vm.state);
        let v = eval(&mut vm, "(k 5)");
        assert_eq!(written(&vm, v), "(5 kept)");
    }

    /// `a`'s window is wider than the frame `b` that holds the continuation, so restoring
    /// only the top frame's window would leave the register file too short for `a`'s later
    /// registers.
    #[test]
    fn a_continuation_restores_every_frames_window() {
        let mut vm = quiet_vm();
        eval(&mut vm, "(define k #f)");
        eval(
            &mut vm,
            "(define (b) (+ 1 (call/cc (lambda (c) (set! k c) 1))))",
        );
        eval(&mut vm, "(define (a) (b) (list 1 2 3 4 5 6 7 8 9))");
        eval(&mut vm, "(a)");
        let v = eval(&mut vm, "(k 5)");
        assert_eq!(written(&vm, v), "(1 2 3 4 5 6 7 8 9)");
    }

    /// A broken VM invariant: a native leaving something other than a list in `winds`.
    fn corrupt_winds(ctx: &mut NativeCtx<'_>, _: &[Value]) -> Result<Value, VmError> {
        *ctx.winds = Value::fixnum(5).unwrap();
        internal_res("corrupted winds")
    }

    /// Both states in which unwinding cannot make progress end it with the original error,
    /// an empty wind list, and a VM that still evaluates.
    #[test]
    fn unwinding_gives_up_on_a_wind_list_that_is_not_a_list() {
        let mut vm = quiet_vm();
        vm.register_native("corrupt-winds", 0, Some(0), corrupt_winds);
        let Err(error::RuseError::Vm(e)) = vm.eval_str("(corrupt-winds)") else {
            panic!("expected a VM error");
        };
        assert_eq!(
            e.kind,
            VmErrorKind::Internal {
                detail: "corrupted winds".to_string()
            }
        );
        assert!(vm.state.winds.is_null());
        assert_eq!(eval(&mut vm, "(+ 1 1)").as_fixnum(), Some(2));
    }

    #[test]
    fn unwinding_gives_up_when_the_boot_closure_cannot_be_entered() {
        let mut vm = quiet_vm();
        vm.state.unwind_all = Value::UNDEFINED;
        let Err(error::RuseError::Vm(e)) =
            vm.eval_str("(dynamic-wind (lambda () #f) (lambda () (car '())) (lambda () #f))")
        else {
            panic!("expected a VM error");
        };
        assert!(matches!(e.kind, VmErrorKind::WrongType { op: "car", .. }));
        assert!(vm.state.winds.is_null());
        assert_eq!(eval(&mut vm, "(+ 1 1)").as_fixnum(), Some(2));
    }

    /// `dead_winds` names the wind list only while an unwinding run is under way: whichever
    /// way a dead evaluation's `after` thunks end, nothing of it is left once `execute` returns.
    #[test]
    fn error_time_unwinding_leaves_no_dead_winds_behind() {
        let mut vm = quiet_vm();
        eval(&mut vm, "(define k #f)");
        eval(&mut vm, "(+ 1 (call/cc (lambda (c) (set! k c) 1)))");
        for src in [
            "(dynamic-wind (lambda () #f) (lambda () (car '())) (lambda () #f))",
            // An `after` thunk that fails: the next run takes up the remaining records.
            "(dynamic-wind (lambda () #f)
               (lambda () (dynamic-wind (lambda () #f) (lambda () (car '()))
                                        (lambda () (vector-ref (make-vector 1 0) 5))))
               (lambda () #f))",
            // An `after` thunk that leaves through a continuation of an earlier evaluation.
            "(dynamic-wind (lambda () #f) (lambda () (car '())) (lambda () (k 5)))",
        ] {
            assert!(vm.eval_str(src).is_err(), "{src}");
            assert!(vm.state.dead_winds.is_null(), "{src}");
            assert!(vm.state.winds.is_null(), "{src}");
        }
    }

    /// With no boot-time `raise` or `%unwind-all`, nothing is offered to handlers and nothing
    /// is unwound: a fault ends the evaluation as itself, at its span, and a wind record left
    /// pending is dropped rather than waited on.
    #[test]
    fn a_bare_vm_reports_a_runtime_error_as_the_fault_itself() {
        let mut vm = Vm::bare();
        assert!(vm.state.raise == Value::UNDEFINED && vm.global("raise").is_none());
        let Err(error::RuseError::Vm(e)) = vm.eval_str("(car 1)") else {
            panic!("expected a VM error");
        };
        assert!(matches!(e.kind, VmErrorKind::WrongType { op: "car", .. }));
        assert_eq!(e.span.map(|s| (s.offset(), s.len())), Some((0, 7)));

        let pending_wind = Rc::new(Proto {
            code: vec![
                Insn::iasbx(Op::LoadI, 0, 0),
                Insn::iasbx(Op::LoadI, 1, 0),
                Insn::iabc(Op::WindPush, 0, 1, 0),
                Insn::iabc(Op::Car, 0, 0, 0),
                Insn::iabc(Op::Return1, 0, 0, 0),
            ],
            max_window: 2,
            ..Proto::default()
        });
        let e = vm.execute(pending_wind).unwrap_err();
        assert!(matches!(e.kind, VmErrorKind::WrongType { op: "car", .. }));
        assert!(vm.state.winds.is_null());
        assert_eq!(eval(&mut vm, "(+ 1 1)").as_fixnum(), Some(2));
    }

    #[test]
    fn dropped_continuations_are_collected() {
        let mut vm = quiet_vm();
        let rounds = if cfg!(miri) { 50 } else { 5_000 };
        eval(
            &mut vm,
            "(define (spin n) (if (= n 0) 'done (begin (call/cc (lambda (k) k)) (spin (- n 1)))))",
        );
        eval(&mut vm, "(spin 1)");
        roots::safepoint(&mut vm.heap, &vm.state);
        let baseline = vm.heap.live_objects();
        eval(&mut vm, &format!("(spin {rounds})"));
        roots::safepoint(&mut vm.heap, &vm.state);
        assert!(vm.heap.live_objects() <= baseline + 16);
    }
}
