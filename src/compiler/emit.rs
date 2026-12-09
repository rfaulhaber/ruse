//! The emitter: destination-register + [`Mode`] descent over the Core IR, with a
//! Lua-5-style `Func` register allocator (decision C).
//!
//! Every expression is compiled *into* a destination register its context chose;
//! temporaries live above the active locals and are released by resetting `freereg` to a
//! saved mark. Three-address instructions read their operands before writing A, so an
//! operation's destination may alias an operand register — which is why the fold for
//! `(+ a b c)` keeps intermediates in a temporary accumulator and only its final
//! instruction writes the destination.
//!
//! What the context does with a value is threaded as a [`Mode`]: a call in tail position
//! becomes `TAILCALL`, a call whose value is thrown away asks `CALL` to discard however
//! many values come back, and [`Compiler::tail_value`] closes every other tail expression
//! with `RETURN1`, so the verifier's you-may-not-fall-off-the-end rule holds by
//! construction.
//!
//! Primitive calls compile three ways, best first, all gated on the name being neither
//! lexically bound nor redefined ([`Globals::is_pristine_builtin`]): a dedicated opcode
//! (`ADD`, `CAR`, …), a `PRIMCALL` into the native table, or — for anything shadowed,
//! redefined, or arity-mismatched — an honest `GETGLOBAL` + `CALL`.

use std::collections::HashMap;
use std::rc::Rc;

use num_traits::ToPrimitive;

use crate::ast::Expr;
use crate::bytecode::{Insn, Op, Proto, UpvalDesc};
use crate::gc::Heap;
use crate::num::Num;
use crate::rt::prims::PrimTable;
use crate::span::Span;
use crate::value::Value;
use crate::value::layout::HeapTag;
use crate::vm::globals::{Globals, alias};

use super::ir::{Intrinsic, Ir, IrLambda, lower_toplevel};
use super::{CompileError, ss};

/// Compile one top-level form into a verified-shape chunk prototype. `prelude` selects
/// prelude mode (see [`super::compile_prelude`]).
pub(crate) fn compile_expr(
    heap: &mut Heap,
    globals: &Globals,
    prims: &PrimTable,
    expr: &Expr,
    prelude: bool,
) -> Result<Rc<Proto>, CompileError> {
    let ir = lower_toplevel(expr, prelude)?;
    let mut c = Compiler {
        heap,
        globals,
        prims,
        funcs: vec![Func::default()],
        prelude,
    };
    let dst = c.alloc(expr.span())?;
    let terminated = c.tail_value(&ir, dst, Mode::Tail)?;
    if !terminated {
        // tail_value always terminates in tail mode; belt and braces for the verifier.
        c.emit(Insn::iabc(Op::Return1, dst, 0, 0), expr.span());
    }
    let Some(f) = c.funcs.pop() else {
        return Err(CompileError::Internal {
            detail: "the chunk function vanished during compilation".to_string(),
        });
    };
    Ok(Rc::new(f.into_proto(prelude)))
}

/// What the context does with an expression's value.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// One value is wanted in `dst`.
    Value,
    /// The value is discarded; `dst` is scratch.
    Effect,
    /// The value is the function's result; the code must terminate.
    Tail,
}

/// One named binding in a scope. `initialized` is false only inside a `letrec*` init
/// region, where the register still holds the black hole; a direct (same-function) read
/// of such a binding is the forward reference R7RS calls an error, caught here at
/// compile time. Captures from nested lambdas are exempt — they read at run time,
/// where the VM's black-hole check takes over.
struct Binding {
    name: String,
    reg: u8,
    initialized: bool,
}

/// One lexical scope: its bindings, the first register it owns, and whether any of its
/// bindings has been captured by a nested lambda — the flag that decides if scope exit
/// must emit `CLOSEUPVALS`.
struct Scope {
    base: u8,
    captured: bool,
    bindings: Vec<Binding>,
}

impl Scope {
    fn new(base: u8, names: impl IntoIterator<Item = (String, u8)>) -> Self {
        Self {
            base,
            captured: false,
            bindings: names
                .into_iter()
                .map(|(name, reg)| Binding {
                    name,
                    reg,
                    initialized: true,
                })
                .collect(),
        }
    }
}

/// Per-function compilation state: Lua's `FuncState`.
#[derive(Default)]
struct Func {
    name: Option<String>,
    nparams: u8,
    has_rest: bool,
    code: Vec<Insn>,
    spans: Vec<Span>,
    consts: Vec<Value>,
    /// Dedup for constants compared by bits: immediates and interned symbols.
    const_map: HashMap<u64, u32>,
    protos: Vec<Rc<Proto>>,
    /// Lexical scopes, innermost last.
    scopes: Vec<Scope>,
    /// This function's upvalues in capture order: the name, and where the value comes
    /// from — [`Proto::upvals`] in the making. Name-keyed dedup is sound because a
    /// nested function is compiled at one point in its parent, where each free name
    /// resolves to exactly one binding.
    upvals: Vec<(String, UpvalDesc)>,
    /// First free register; temporaries are allocated here and released by mark.
    freereg: u8,
    max_window: u8,
}

impl Func {
    /// The finished prototype. A prelude prototype carries no span table, so a fault in
    /// it is attributed to the user's call rather than to prelude text.
    fn into_proto(self, prelude: bool) -> Proto {
        Proto {
            name: self.name,
            code: self.code,
            consts: self.consts,
            upvals: self.upvals.into_iter().map(|(_, desc)| desc).collect(),
            protos: self.protos,
            nparams: self.nparams,
            has_rest: self.has_rest,
            // A function that allocated nothing still owns r0 for its result.
            max_window: self.max_window.max(1),
            spans: if prelude { Vec::new() } else { self.spans },
        }
    }

    /// The innermost binding named `name`, together with which scope holds it.
    fn lookup(&self, name: &str) -> Option<(usize, &Binding)> {
        for (si, scope) in self.scopes.iter().enumerate().rev() {
            for b in scope.bindings.iter().rev() {
                if b.name == name {
                    return Some((si, b));
                }
            }
        }
        None
    }
}

enum Resolved {
    Local(u8),
    Upval(u8),
    Global,
}

struct Compiler<'a> {
    heap: &'a mut Heap,
    globals: &'a Globals,
    prims: &'a PrimTable,
    /// The chain of functions being compiled, innermost last.
    funcs: Vec<Func>,
    /// Whether this is the boot prelude: globals go through their reserved alias,
    /// definitions bind it too, and prototypes carry no spans.
    prelude: bool,
}

impl Compiler<'_> {
    /// The innermost function. The vector is never empty while compiling; the push keeps
    /// this total without an unwrap if that invariant ever breaks.
    fn func(&mut self) -> &mut Func {
        if self.funcs.is_empty() {
            self.funcs.push(Func::default());
        }
        let last = self.funcs.len() - 1;
        &mut self.funcs[last]
    }

    fn emit(&mut self, insn: Insn, span: Span) {
        let f = self.func();
        f.code.push(insn);
        f.spans.push(span);
    }

    // ------------------------------------------------------------ registers

    fn alloc(&mut self, span: Span) -> Result<u8, CompileError> {
        let f = self.func();
        if f.freereg >= Proto::MAX_WINDOW {
            return Err(CompileError::WindowOverflow {
                needed: usize::from(f.freereg) + 1,
                max: usize::from(Proto::MAX_WINDOW),
                span: ss(span),
            });
        }
        let r = f.freereg;
        f.freereg += 1;
        f.max_window = f.max_window.max(f.freereg);
        Ok(r)
    }

    fn mark(&mut self) -> u8 {
        self.func().freereg
    }

    fn free_to(&mut self, mark: u8) {
        self.func().freereg = mark;
    }

    // ------------------------------------------------------------ names

    fn resolve(&mut self, name: &str, span: Span) -> Result<Resolved, CompileError> {
        if let Some(f) = self.funcs.last()
            && let Some((_, b)) = f.lookup(name)
        {
            if !b.initialized {
                return Err(CompileError::PrematureReference {
                    name: name.to_string(),
                    span: ss(span),
                });
            }
            return Ok(Resolved::Local(b.reg));
        }
        let top = self.funcs.len().saturating_sub(1);
        match self.find_upval(top, name, span)? {
            Some(u) => Ok(Resolved::Upval(u)),
            None => Ok(Resolved::Global),
        }
    }

    /// An *initialized* binding in the current function, if any — the fast path for
    /// in-place operands and tail returns. Uninitialized `letrec*` bindings are
    /// invisible here so their references route through [`Compiler::resolve`], which
    /// reports them.
    fn peek_local(&mut self, name: &str) -> Option<u8> {
        self.funcs
            .last()?
            .lookup(name)
            .filter(|(_, b)| b.initialized)
            .map(|(_, b)| b.reg)
    }

    /// Resolve `name` as an upvalue of function `fi`, materializing capture descriptors
    /// down the chain (Lua's `singlevaraux`). A binding found in an enclosing function
    /// becomes `ParentLocal` there and `ParentUpval` in every function between; the
    /// scope that owns the register is flagged as captured so its exit closes the cell.
    /// Recursion depth is lexical nesting depth, bounded by the reader's own recursion.
    fn find_upval(
        &mut self,
        fi: usize,
        name: &str,
        span: Span,
    ) -> Result<Option<u8>, CompileError> {
        if let Some(i) = self.funcs[fi].upvals.iter().position(|(n, _)| n == name) {
            return Ok(Some(i as u8));
        }
        if fi == 0 {
            return Ok(None);
        }
        let parent_reg = {
            let parent = &mut self.funcs[fi - 1];
            let mut found = None;
            'scopes: for scope in parent.scopes.iter_mut().rev() {
                for b in scope.bindings.iter().rev() {
                    if b.name == name {
                        scope.captured = true;
                        found = Some(b.reg);
                        break 'scopes;
                    }
                }
            }
            found
        };
        let desc = match parent_reg {
            Some(reg) => UpvalDesc::ParentLocal(reg),
            None => match self.find_upval(fi - 1, name, span)? {
                Some(u) => UpvalDesc::ParentUpval(u),
                None => return Ok(None),
            },
        };
        let f = &mut self.funcs[fi];
        if f.upvals.len() >= 256 {
            return Err(CompileError::TooMany {
                what: "upvalues",
                count: f.upvals.len(),
                span: ss(span),
            });
        }
        f.upvals.push((name.to_string(), desc));
        Ok(Some((f.upvals.len() - 1) as u8))
    }

    /// A binding (initialized or not) in an *enclosing* function — capturable, and
    /// therefore shadowing any like-named global for licensing purposes.
    fn is_enclosing_local(&mut self, name: &str) -> bool {
        let outer = self.funcs.len().saturating_sub(1);
        self.funcs[..outer].iter().any(|f| f.lookup(name).is_some())
    }

    /// Whether `name` may be compiled to its primitive: not a local anywhere, and still
    /// the untouched boot-time global.
    fn primitive_licensed(&mut self, name: &str) -> bool {
        let shadowed = self.funcs.last().is_some_and(|f| f.lookup(name).is_some());
        if shadowed || self.is_enclosing_local(name) {
            return false;
        }
        let sym = self.heap.symbol(name);
        self.globals.is_pristine_builtin(sym)
    }

    // ------------------------------------------------------------ constants

    fn konst(&mut self, v: Value) -> Result<u32, CompileError> {
        let dedup = !v.is_heap() || self.heap.tag_of(v) == Some(HeapTag::Symbol);
        let f = self.func();
        if dedup && let Some(&i) = f.const_map.get(&v.to_bits()) {
            return Ok(i);
        }
        let i = u32::try_from(f.consts.len()).unwrap_or(u32::MAX);
        if i >= 1 << 24 {
            return Err(CompileError::TooMany {
                what: "constants",
                count: f.consts.len(),
                span: ss(Span::new(0, 0)),
            });
        }
        f.consts.push(v);
        if dedup {
            f.const_map.insert(v.to_bits(), i);
        }
        Ok(i)
    }

    fn emit_load_const(&mut self, v: Value, dst: u8, span: Span) -> Result<(), CompileError> {
        let k = self.konst(v)?;
        match u16::try_from(k) {
            Ok(bx) => self.emit(Insn::iabx(Op::LoadK, dst, bx), span),
            Err(_) => {
                self.emit(Insn::iabx(Op::LoadKx, dst, 0), span);
                self.emit(Insn::iax(Op::ExtraArg, k), span);
            }
        }
        Ok(())
    }

    /// Load any value by its cheapest encoding: singleton → `LOADIMM`, small fixnum →
    /// `LOADI`, everything else → the pool.
    fn emit_load_value(&mut self, v: Value, dst: u8, span: Span) -> Result<(), CompileError> {
        if let Some(ordinal) = singleton_ordinal(v) {
            self.emit(Insn::iabx(Op::LoadImm, dst, ordinal), span);
            return Ok(());
        }
        if let Some(n) = v.as_fixnum()
            && let Ok(sbx) = i16::try_from(n)
        {
            self.emit(Insn::iasbx(Op::LoadI, dst, sbx), span);
            return Ok(());
        }
        self.emit_load_const(v, dst, span)
    }

    /// Build the runtime value of a quoted datum. Recursion depth here matches the
    /// reader's own nesting depth, which the parser already recursed to build.
    fn datum_value(&mut self, expr: &Expr) -> Result<Value, CompileError> {
        Ok(match expr {
            Expr::Number(n, _) => self.heap.number(n.clone()),
            Expr::String(s, _) => self.heap.string(s.clone()),
            Expr::Character(c, _) => Value::char(*c),
            Expr::Boolean(b, _) => Value::boolean(*b),
            Expr::Symbol(s, _) => self.heap.symbol(s),
            Expr::List(elems, _) => {
                let mut acc = Value::NIL;
                for e in elems.iter().rev() {
                    let v = self.datum_value(e)?;
                    acc = self.heap.cons(v, acc);
                }
                acc
            }
            Expr::DottedList(elems, tail, _) => {
                let mut acc = self.datum_value(tail)?;
                for e in elems.iter().rev() {
                    let v = self.datum_value(e)?;
                    acc = self.heap.cons(v, acc);
                }
                acc
            }
            // Inside a datum the quote family is ordinary list structure.
            Expr::Quote(inner, _) => self.sugared_datum("quote", inner)?,
            Expr::Quasiquote(inner, _) => self.sugared_datum("quasiquote", inner)?,
            Expr::Unquote(inner, _) => self.sugared_datum("unquote", inner)?,
            Expr::UnquoteSplicing(inner, _) => self.sugared_datum("unquote-splicing", inner)?,
        })
    }

    fn sugared_datum(&mut self, sym: &str, inner: &Expr) -> Result<Value, CompileError> {
        let head = self.heap.symbol(sym);
        let inner = self.datum_value(inner)?;
        let tail = self.heap.cons(inner, Value::NIL);
        Ok(self.heap.cons(head, tail))
    }

    // ------------------------------------------------------------ globals

    /// The constant-pool key of the global `name`: its reserved alias in prelude mode.
    fn global_key(&mut self, name: &str, span: Span) -> Result<u16, CompileError> {
        if self.prelude {
            self.symbol_key(&alias(name), span)
        } else {
            self.symbol_key(name, span)
        }
    }

    fn symbol_key(&mut self, name: &str, span: Span) -> Result<u16, CompileError> {
        let sym = self.heap.symbol(name);
        let k = self.konst(sym)?;
        u16::try_from(k).map_err(|_| CompileError::TooMany {
            what: "global-name constants",
            count: k as usize,
            span: ss(span),
        })
    }

    fn emit_get_global(&mut self, name: &str, dst: u8, span: Span) -> Result<(), CompileError> {
        let k = self.global_key(name, span)?;
        self.emit(Insn::iabx(Op::GetGlobal, dst, k), span);
        Ok(())
    }

    fn emit_set_global(&mut self, name: &str, src: u8, span: Span) -> Result<(), CompileError> {
        let k = self.global_key(name, span)?;
        self.emit(Insn::iabx(Op::SetGlobal, src, k), span);
        Ok(())
    }

    // ------------------------------------------------------------ expressions

    /// Compile `ir` for `mode`, leaving its value in `dst` unless the mode discards it.
    /// Returns whether the emitted code terminated the function (only possible in
    /// [`Mode::Tail`]).
    fn expr(&mut self, ir: &Ir, dst: u8, mode: Mode) -> Result<bool, CompileError> {
        match ir {
            Ir::Datum(e) => {
                let v = self.datum_value(e)?;
                self.emit_load_value(v, dst, e.span())?;
                Ok(false)
            }
            Ir::Var(name, span) => {
                match self.resolve(name, *span)? {
                    Resolved::Local(r) => {
                        if r != dst {
                            self.emit(Insn::iabc(Op::Move, dst, r, 0), *span);
                        }
                    }
                    Resolved::Upval(u) => {
                        self.emit(Insn::iabc(Op::GetUpval, dst, u, 0), *span);
                    }
                    Resolved::Global => self.emit_get_global(name, dst, *span)?,
                }
                Ok(false)
            }
            Ir::Set { name, value, span } => {
                match self.resolve(name, *span)? {
                    Resolved::Local(r) => {
                        self.expr(value, r, Mode::Value)?;
                        // Destinations are allocated below locals, so dst == r cannot
                        // happen; the guard keeps a future refactor from clobbering the
                        // freshly set variable with the unspecified result.
                        if dst != r {
                            self.emit_load_value(Value::UNSPECIFIED, dst, *span)?;
                        }
                    }
                    Resolved::Upval(u) => {
                        let m = self.mark();
                        let tv = self.alloc(*span)?;
                        self.expr(value, tv, Mode::Value)?;
                        self.emit(Insn::iabc(Op::SetUpval, tv, u, 0), *span);
                        self.free_to(m);
                        self.emit_load_value(Value::UNSPECIFIED, dst, *span)?;
                    }
                    Resolved::Global => {
                        let m = self.mark();
                        let tv = self.alloc(*span)?;
                        self.expr(value, tv, Mode::Value)?;
                        // R7RS set! on an unbound variable is an error, and SETGLOBAL
                        // define-creates its slot — so probe with GETGLOBAL first, whose
                        // unbound check is exactly the one we need.
                        let probe = self.alloc(*span)?;
                        self.emit_get_global(name, probe, *span)?;
                        self.emit_set_global(name, tv, *span)?;
                        self.free_to(m);
                        self.emit_load_value(Value::UNSPECIFIED, dst, *span)?;
                    }
                }
                Ok(false)
            }
            Ir::Define { name, value, span } => {
                let m = self.mark();
                let tv = self.alloc(*span)?;
                self.expr(value, tv, Mode::Value)?;
                self.emit_set_global(name, tv, *span)?;
                // A `%` name is private to the prelude, so it has no public binding.
                if self.prelude && !name.starts_with('%') {
                    let k = self.symbol_key(name, *span)?;
                    self.emit(Insn::iabx(Op::SetGlobal, tv, k), *span);
                }
                self.free_to(m);
                self.emit_load_value(Value::UNSPECIFIED, dst, *span)?;
                Ok(false)
            }
            Ir::Begin { body, span } => self.body(body, dst, mode, *span),
            Ir::Let {
                bindings,
                body,
                span,
            } => {
                let m = self.mark();
                let mut names = Vec::with_capacity(bindings.len());
                for (name, init) in bindings {
                    let r = self.alloc(*span)?;
                    self.expr(init, r, Mode::Value)?;
                    names.push((name.clone(), r));
                }
                self.func().scopes.push(Scope::new(m, names));
                let terminated = self.body(body, dst, mode, *span);
                self.exit_scope(&terminated, *span);
                self.free_to(m);
                terminated
            }
            Ir::LetRec {
                bindings,
                body,
                span,
            } => self.letrec(bindings, body, dst, mode, *span),
            Ir::Lambda(l) => {
                let index = self.lambda(l)?;
                self.emit(Insn::iabx(Op::Closure, dst, index), l.span);
                Ok(false)
            }
            Ir::If {
                cond,
                then,
                els,
                span,
            } => self.if_form(cond, then, els.as_deref(), dst, mode, *span),
            Ir::Call { head, args, span } => self.call(head, args, dst, mode, *span),
            Ir::Intrinsic { op, args, span } => self.intrinsic(*op, args, dst, mode, *span),
        }
    }

    /// A body: every form but the last for effect, the last into `dst` in `mode`.
    fn body(&mut self, body: &[Ir], dst: u8, mode: Mode, span: Span) -> Result<bool, CompileError> {
        let Some((last, init)) = body.split_last() else {
            self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
            return Ok(false);
        };
        for stmt in init {
            let m = self.mark();
            let scratch = self.alloc(stmt.span())?;
            self.expr(stmt, scratch, Mode::Effect)?;
            self.free_to(m);
        }
        self.tail_value(last, dst, mode)
    }

    /// Compile a value position that, in tail mode, must terminate the function.
    fn tail_value(&mut self, ir: &Ir, dst: u8, mode: Mode) -> Result<bool, CompileError> {
        if mode == Mode::Tail {
            // A local in tail position returns directly — no MOVE into dst.
            if let Ir::Var(name, span) = ir
                && let Some(r) = self.peek_local(name)
            {
                self.emit(Insn::iabc(Op::Return1, r, 0, 0), *span);
                return Ok(true);
            }
            let terminated = self.expr(ir, dst, Mode::Tail)?;
            if !terminated {
                self.emit(Insn::iabc(Op::Return1, dst, 0, 0), ir.span());
            }
            return Ok(true);
        }
        self.expr(ir, dst, mode)
    }

    // ------------------------------------------------------------ scopes and letrec

    /// Pop the innermost scope and, if a nested lambda captured any of its bindings and
    /// control falls through (non-tail), emit `CLOSEUPVALS` so the cells detach before
    /// the registers are reused. A terminated body needs no instruction: the VM closes a
    /// frame's remaining upvalues on `RETURN`/`TAILCALL`.
    fn exit_scope(&mut self, terminated: &Result<bool, CompileError>, span: Span) {
        let Some(scope) = self.func().scopes.pop() else {
            return;
        };
        if scope.captured && matches!(terminated, Ok(false)) {
            self.emit(Insn::iabc(Op::CloseUpvals, scope.base, 0, 0), span);
        }
    }

    /// `letrec*` (decision: `letrec` compiles identically — every program correct under
    /// unordered `letrec` is also correct left-to-right): allocate all registers, load
    /// the `undefined` black hole into each, then evaluate the inits in order, marking
    /// each binding usable as its init completes. A same-function reference to a
    /// not-yet-marked binding is a compile-time [`CompileError::PrematureReference`];
    /// references from nested lambdas capture the register and are policed at run time
    /// by `GETUPVAL`'s black-hole check.
    fn letrec(
        &mut self,
        bindings: &[(String, Ir)],
        body: &[Ir],
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<bool, CompileError> {
        let m = self.mark();
        let mut regs = Vec::with_capacity(bindings.len());
        for _ in bindings {
            let r = self.alloc(span)?;
            self.emit_load_value(Value::UNDEFINED, r, span)?;
            regs.push(r);
        }
        let scope = Scope {
            base: m,
            captured: false,
            bindings: bindings
                .iter()
                .zip(&regs)
                .map(|((name, _), &reg)| Binding {
                    name: name.clone(),
                    reg,
                    initialized: false,
                })
                .collect(),
        };
        self.func().scopes.push(scope);
        for (i, (_, init)) in bindings.iter().enumerate() {
            let compiled = self.expr(init, regs[i], Mode::Value);
            if let Err(e) = compiled {
                self.func().scopes.pop();
                return Err(e);
            }
            if let Some(scope) = self.func().scopes.last_mut()
                && let Some(b) = scope.bindings.get_mut(i)
            {
                b.initialized = true;
            }
        }
        let terminated = self.body(body, dst, mode, span);
        self.exit_scope(&terminated, span);
        self.free_to(m);
        terminated
    }

    // ------------------------------------------------------------ if

    fn if_form(
        &mut self,
        cond: &Ir,
        then: &Ir,
        els: Option<&Ir>,
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<bool, CompileError> {
        let tail = mode == Mode::Tail;
        // Fall through into the then-branch when the condition holds; the JMP to the
        // else-branch runs only when it does not (skip-family, k=0: "skip if cond").
        self.branch_when_false(cond)?;
        let jmp_else = self.emit_jump_placeholder(cond.span());

        self.tail_value(then, dst, mode)?;
        let jmp_end = if tail {
            None
        } else {
            Some(self.emit_jump_placeholder(span))
        };

        self.patch_jump(jmp_else, span)?;
        match els {
            Some(els) => {
                self.tail_value(els, dst, mode)?;
            }
            None => {
                self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
                if tail {
                    self.emit(Insn::iabc(Op::Return1, dst, 0, 0), span);
                }
            }
        }
        if let Some(jmp) = jmp_end {
            self.patch_jump(jmp, span)?;
        }
        Ok(tail)
    }

    /// Emit a test for `cond` such that the *next* instruction executes exactly when the
    /// condition is false — the caller puts its else-JMP there. Fuses a licensed two-arg
    /// comparison into one skip instruction; anything else goes through `TEST`.
    fn branch_when_false(&mut self, cond: &Ir) -> Result<(), CompileError> {
        let m = self.mark();
        if let Some((op, x, y)) = self.fused_comparison(cond) {
            let rx = self.operand(x)?;
            let ry = self.operand(y)?;
            self.emit(Insn::iabc(op, rx, ry, 0), cond.span());
        } else {
            let t = self.alloc(cond.span())?;
            self.expr(cond, t, Mode::Value)?;
            self.emit(Insn::iabc(Op::Test, t, 0, 0), cond.span());
        }
        self.free_to(m);
        Ok(())
    }

    /// A condition of the shape `(cmp x y)` where `cmp` is a licensed comparison
    /// primitive. `>`/`>=` compile by swapping operands into `NUMLT`/`NUMLE`.
    fn fused_comparison<'i>(&mut self, cond: &'i Ir) -> Option<(Op, &'i Ir, &'i Ir)> {
        let Ir::Call { head, args, .. } = cond else {
            return None;
        };
        let Ir::Var(name, _) = head.as_ref() else {
            return None;
        };
        let [x, y] = args.as_slice() else {
            return None;
        };
        if !self.primitive_licensed(name) {
            return None;
        }
        Some(match name.as_str() {
            "=" => (Op::NumEq, x, y),
            "<" => (Op::NumLt, x, y),
            "<=" => (Op::NumLe, x, y),
            ">" => (Op::NumLt, y, x),
            ">=" => (Op::NumLe, y, x),
            "eq?" => (Op::Eq, x, y),
            "eqv?" => (Op::Eqv, x, y),
            _ => return None,
        })
    }

    /// An operand for a three-address instruction: a local's own register when the
    /// expression is just that local, a fresh temporary otherwise.
    ///
    /// Reading a local in place means a `set!` in a *later* operand is visible to it —
    /// `(+ x (begin (set! x 99) 1))` sees 99. That is a legal R7RS outcome (§4.1.3
    /// leaves operand evaluation order unspecified, and this matches evaluating `x`
    /// last), and it is the same trade Lua's compiler makes for the same win.
    fn operand(&mut self, ir: &Ir) -> Result<u8, CompileError> {
        if let Ir::Var(name, _) = ir
            && let Some(r) = self.peek_local(name)
        {
            return Ok(r);
        }
        let r = self.alloc(ir.span())?;
        self.expr(ir, r, Mode::Value)?;
        Ok(r)
    }

    // ------------------------------------------------------------ jumps

    fn emit_jump_placeholder(&mut self, span: Span) -> usize {
        self.emit(Insn::iasbx(Op::Jmp, 0, 0), span);
        self.func().code.len() - 1
    }

    fn patch_jump(&mut self, at: usize, span: Span) -> Result<(), CompileError> {
        let target = self.func().code.len();
        let distance = target as i64 - (at as i64 + 1);
        let Ok(sbx) = i16::try_from(distance) else {
            return Err(CompileError::JumpTooFar {
                distance,
                span: ss(span),
            });
        };
        if let Some(slot) = self.func().code.get_mut(at) {
            *slot = Insn::iasbx(Op::Jmp, 0, sbx);
        }
        Ok(())
    }

    // ------------------------------------------------------------ lambda

    fn lambda(&mut self, l: &IrLambda) -> Result<u16, CompileError> {
        // The rest parameter, when present, is an ordinary named local in register
        // `nparams` — the VM's call entry puts the collected list there.
        let total = l.params.len() + usize::from(l.rest.is_some());
        let Ok(nregs) = u8::try_from(total) else {
            return Err(CompileError::WindowOverflow {
                needed: total,
                max: usize::from(Proto::MAX_WINDOW),
                span: ss(l.span),
            });
        };
        if nregs >= Proto::MAX_WINDOW {
            return Err(CompileError::WindowOverflow {
                needed: usize::from(nregs) + 1,
                max: usize::from(Proto::MAX_WINDOW),
                span: ss(l.span),
            });
        }
        let names = l
            .params
            .iter()
            .cloned()
            .chain(l.rest.clone())
            .enumerate()
            .map(|(i, p)| (p, i as u8));
        let scope = Scope::new(0, names);
        self.funcs.push(Func {
            name: l.name.clone(),
            nparams: l.params.len() as u8,
            has_rest: l.rest.is_some(),
            scopes: vec![scope],
            freereg: nregs,
            max_window: nregs,
            ..Func::default()
        });

        let dst = self.alloc(l.span)?;
        self.body(&l.body, dst, Mode::Tail, l.span)?;

        let Some(f) = self.funcs.pop() else {
            return Err(CompileError::Internal {
                detail: "lambda function state vanished".to_string(),
            });
        };
        let proto = Rc::new(f.into_proto(self.prelude));
        let parent = self.func();
        let Ok(index) = u16::try_from(parent.protos.len()) else {
            return Err(CompileError::TooMany {
                what: "child prototypes",
                count: parent.protos.len(),
                span: ss(l.span),
            });
        };
        parent.protos.push(proto);
        Ok(index)
    }

    // ------------------------------------------------------------ calls

    fn call(
        &mut self,
        head: &Ir,
        args: &[Ir],
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<bool, CompileError> {
        if args.len() > 254 {
            return Err(CompileError::TooMany {
                what: "arguments",
                count: args.len(),
                span: ss(span),
            });
        }
        if let Ir::Var(name, _) = head {
            let name = name.clone();
            if self.primitive_licensed(&name) {
                if let Some(done) = self.inline_op(&name, args, dst, span)? {
                    return Ok(done);
                }
                if let Some(done) = self.emit_primcall(&name, args, dst, mode, span)? {
                    return Ok(done);
                }
            }
        }

        // The honest general case: callee and arguments in a contiguous block.
        let m = self.mark();
        let rf = self.alloc(span)?;
        self.expr(head, rf, Mode::Value)?;
        for arg in args {
            let r = self.alloc(arg.span())?;
            self.expr(arg, r, Mode::Value)?;
        }
        let b = args.len() as u8 + 1;
        match mode {
            Mode::Tail => {
                self.emit(Insn::iabc(Op::TailCall, rf, b, 0), span);
                self.free_to(m);
                return Ok(true);
            }
            // `C = 1` discards however many values the callee returns.
            Mode::Effect => self.emit(Insn::iabc(Op::Call, rf, b, 1), span),
            Mode::Value => {
                self.emit(Insn::iabc(Op::Call, rf, b, 2), span);
                if dst != rf {
                    self.emit(Insn::iabc(Op::Move, dst, rf, 0), span);
                }
            }
        }
        self.free_to(m);
        Ok(false)
    }

    /// A prelude intrinsic. Lowering has checked the operand count.
    fn intrinsic(
        &mut self,
        op: Intrinsic,
        args: &[Ir],
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<bool, CompileError> {
        match (op, args) {
            (Intrinsic::CallWithValues, [producer, consumer]) => {
                return self.open_call(
                    consumer,
                    producer,
                    |r| Insn::iabc(Op::Call, r + 1, 1, 0),
                    dst,
                    mode,
                    span,
                );
            }
            (Intrinsic::Apply, [f, list]) => {
                return self.open_call(
                    f,
                    list,
                    |r| Insn::iabc(Op::Apply, r, 2, 0),
                    dst,
                    mode,
                    span,
                );
            }
            (Intrinsic::Capture, []) => {
                self.emit(Insn::iabc(Op::CaptureCc, dst, 0, 0), span);
            }
            (Intrinsic::WindPush, [before, after]) => {
                let m = self.mark();
                let rb = self.operand(before)?;
                let ra = self.operand(after)?;
                self.emit(Insn::iabc(Op::WindPush, rb, ra, 0), span);
                self.free_to(m);
                self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
            }
            (Intrinsic::WindPop, []) => {
                self.emit(Insn::iabc(Op::WindPop, 0, 0, 0), span);
                self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
            }
            (Intrinsic::HandlerPush, [handler]) => {
                let m = self.mark();
                let rh = self.operand(handler)?;
                self.emit(Insn::iasbx(Op::HandlerPush, rh, 0), span);
                self.free_to(m);
                self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
            }
            (Intrinsic::HandlerPop, []) => {
                self.emit(Insn::iabc(Op::HandlerPop, 0, 0, 0), span);
                self.emit_load_value(Value::UNSPECIFIED, dst, span)?;
            }
            _ => {
                return Err(CompileError::Internal {
                    detail: format!(
                        "intrinsic {op:?} reached codegen with {} operands",
                        args.len()
                    ),
                });
            }
        }
        Ok(false)
    }

    /// A call that takes its arguments from the open block `produce` leaves, which starts
    /// at the register after the callee's. `callee` goes in `r`, `operand` in `r + 1`, and
    /// `produce(r)` is the instruction that turns them into the block; the consumer
    /// follows it immediately, as the verifier requires.
    fn open_call(
        &mut self,
        callee: &Ir,
        operand: &Ir,
        produce: fn(u8) -> Insn,
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<bool, CompileError> {
        let m = self.mark();
        let r = self.alloc(span)?;
        let r1 = self.alloc(span)?;
        self.expr(callee, r, Mode::Value)?;
        self.expr(operand, r1, Mode::Value)?;
        self.emit(produce(r), span);
        match mode {
            Mode::Tail => {
                self.emit(Insn::iabc(Op::TailCall, r, 0, 0), span);
                self.free_to(m);
                return Ok(true);
            }
            Mode::Effect => self.emit(Insn::iabc(Op::Call, r, 0, 1), span),
            Mode::Value => {
                self.emit(Insn::iabc(Op::Call, r, 0, 2), span);
                if dst != r {
                    self.emit(Insn::iabc(Op::Move, dst, r, 0), span);
                }
            }
        }
        self.free_to(m);
        Ok(false)
    }

    /// Opcode-backed primitives. Returns `None` when the shape doesn't fit (wrong arity
    /// for the opcode), letting the caller fall back to `PRIMCALL` or a real call.
    /// Inline results are plain values, never terminators — the tail machinery wraps
    /// them in `RETURN1` when needed — so this takes no mode.
    fn inline_op(
        &mut self,
        name: &str,
        args: &[Ir],
        dst: u8,
        span: Span,
    ) -> Result<Option<bool>, CompileError> {
        match (name, args) {
            ("+", []) => self.emit(Insn::iasbx(Op::LoadI, dst, 0), span),
            ("*", []) => self.emit(Insn::iasbx(Op::LoadI, dst, 1), span),
            // One-argument `+`/`*` are *not* inlined: folding an identity in would turn
            // `(+ -0.0)` into `0.0` (IEEE: adding a zero normalizes the sign), and the
            // argument still needs its number check — the native does both right.
            ("+" | "*", [_]) => return Ok(None),
            ("-", [x]) => {
                let m = self.mark();
                let r = self.operand(x)?;
                self.emit(Insn::iabc(Op::Neg, dst, r, 0), span);
                self.free_to(m);
            }
            // The ADDI peephole: adding or subtracting a byte-sized literal.
            ("+", [x, y]) if addi_immediate(y).is_some() => {
                self.emit_addi(x, addi_immediate(y), dst, span)?;
            }
            ("+", [x, y]) if addi_immediate(x).is_some() => {
                self.emit_addi(y, addi_immediate(x), dst, span)?;
            }
            ("-", [x, y]) if addi_immediate(y).and_then(|k| k.checked_neg()).is_some() => {
                self.emit_addi(
                    x,
                    addi_immediate(y).and_then(|k| k.checked_neg()),
                    dst,
                    span,
                )?;
            }
            ("+", _) => self.fold(Op::Add, args, dst, span)?,
            ("-", _) if args.len() >= 2 => self.fold(Op::Sub, args, dst, span)?,
            ("*", _) => self.fold(Op::Mul, args, dst, span)?,
            // `(/ x)` is a reciprocal with no opcode of its own; it and the calls longer
            // than two operands run the native.
            ("/", [_, _]) => self.fold(Op::Div, args, dst, span)?,
            ("quotient", [_, _]) => self.fold(Op::Quot, args, dst, span)?,
            ("=" | "<" | "<=" | ">" | ">=" | "eq?" | "eqv?", [x, y]) => {
                let (op, x, y) = match name {
                    "=" => (Op::NumEq, x, y),
                    "<" => (Op::NumLt, x, y),
                    "<=" => (Op::NumLe, x, y),
                    ">" => (Op::NumLt, y, x),
                    ">=" => (Op::NumLe, y, x),
                    "eq?" => (Op::Eq, x, y),
                    _ => (Op::Eqv, x, y),
                };
                // Comparison as a value: the spec §3.2 pattern. k=1 falls through into
                // the JMP when the condition holds, reaching the #t load; the skipped
                // path loads #f and hops over it.
                let m = self.mark();
                let rx = self.operand(x)?;
                let ry = self.operand(y)?;
                self.emit(Insn::iabc(op, rx, ry, 1), span);
                self.emit(Insn::iasbx(Op::Jmp, 0, 2), span);
                self.emit_load_value(Value::FALSE, dst, span)?;
                self.emit(Insn::iasbx(Op::Jmp, 0, 1), span);
                self.emit_load_value(Value::TRUE, dst, span)?;
                self.free_to(m);
            }
            ("car", [x]) => {
                let m = self.mark();
                let r = self.operand(x)?;
                self.emit(Insn::iabc(Op::Car, dst, r, 0), span);
                self.free_to(m);
            }
            ("cdr", [x]) => {
                let m = self.mark();
                let r = self.operand(x)?;
                self.emit(Insn::iabc(Op::Cdr, dst, r, 0), span);
                self.free_to(m);
            }
            ("cons", [x, y]) => {
                let m = self.mark();
                let rx = self.operand(x)?;
                let ry = self.operand(y)?;
                self.emit(Insn::iabc(Op::Cons, dst, rx, ry), span);
                self.free_to(m);
            }
            _ => return Ok(None),
        }
        Ok(Some(false))
    }

    fn emit_addi(
        &mut self,
        x: &Ir,
        imm: Option<i8>,
        dst: u8,
        span: Span,
    ) -> Result<(), CompileError> {
        let Some(imm) = imm else {
            return Err(CompileError::Internal {
                detail: "ADDI peephole chosen without an immediate".to_string(),
            });
        };
        let m = self.mark();
        let r = self.operand(x)?;
        self.emit(Insn::iabc(Op::AddI, dst, r, imm as u8), span);
        self.free_to(m);
        Ok(())
    }

    /// Left fold of a licensed n-ary arithmetic primitive (n ≥ 2). Intermediates
    /// accumulate in a reserved temporary; only the final instruction writes `dst`, so
    /// `dst` may alias an operand register (a local being assigned) without clobbering
    /// it early. The first element is taken in place — a local operand needs no MOVE.
    fn fold(&mut self, op: Op, args: &[Ir], dst: u8, span: Span) -> Result<(), CompileError> {
        let m = self.mark();
        let acc = self.alloc(span)?;
        let mut src = self.operand(&args[0])?;
        for (i, arg) in args.iter().enumerate().skip(1) {
            let inner = self.mark();
            let r = self.operand(arg)?;
            let target = if i == args.len() - 1 { dst } else { acc };
            self.emit(Insn::iabc(op, target, src, r), span);
            self.free_to(inner);
            src = acc;
        }
        self.free_to(m);
        Ok(())
    }

    /// A licensed single-valued native without a dedicated opcode, with statically
    /// compatible arity and a byte-sized table index, compiles to `PRIMCALL`.
    fn emit_primcall(
        &mut self,
        name: &str,
        args: &[Ir],
        dst: u8,
        mode: Mode,
        span: Span,
    ) -> Result<Option<bool>, CompileError> {
        let Some((index, def)) = self.prims.lookup(name) else {
            return Ok(None);
        };
        let Ok(index) = u8::try_from(index) else {
            return Ok(None);
        };
        // `PRIMCALL` delivers one value, so a native that may return several needs the
        // real `CALL`'s receiving context.
        if def.returns_many() {
            return Ok(None);
        }
        let n = args.len();
        if n < def.min_args || def.max_args.is_some_and(|max| n > max) {
            // Compile the honest call instead; the runtime arity error names the prim.
            return Ok(None);
        }
        let m = self.mark();
        let ra = self.alloc(span)?;
        for arg in args {
            let r = self.alloc(arg.span())?;
            self.expr(arg, r, Mode::Value)?;
        }
        self.emit(Insn::iabc(Op::PrimCall, ra, n as u8 + 1, index), span);
        if mode == Mode::Tail {
            self.emit(Insn::iabc(Op::Return1, ra, 0, 0), span);
            self.free_to(m);
            return Ok(Some(true));
        }
        if dst != ra {
            self.emit(Insn::iabc(Op::Move, dst, ra, 0), span);
        }
        self.free_to(m);
        Ok(Some(false))
    }
}

/// The `value::layout` singleton ordinal of `v`, if it is a singleton. Each constant is
/// paired with its own layout ordinal — not a position in a local array — so a
/// reordering in `layout.rs` re-maps this automatically instead of drifting into a
/// second table.
fn singleton_ordinal(v: Value) -> Option<u16> {
    use crate::value::layout::{
        SINGLETON_EOF, SINGLETON_FALSE, SINGLETON_NULL, SINGLETON_TRUE, SINGLETON_UNDEFINED,
        SINGLETON_UNSPECIFIED,
    };
    [
        (Value::UNDEFINED, SINGLETON_UNDEFINED),
        (Value::UNSPECIFIED, SINGLETON_UNSPECIFIED),
        (Value::NIL, SINGLETON_NULL),
        (Value::EOF, SINGLETON_EOF),
        (Value::FALSE, SINGLETON_FALSE),
        (Value::TRUE, SINGLETON_TRUE),
    ]
    .iter()
    .find(|&&(s, _)| s == v)
    .map(|&(_, ordinal)| ordinal as u16)
}

/// A nonzero literal integer that fits `ADDI`'s signed byte. An exact zero is the additive
/// identity, and `ADDI` would turn `-0.0` into `+0.0`, so a zero immediate is never
/// peepholed: `(+ x 0)` and `(- x 0)` are left to the generic opcodes.
fn addi_immediate(ir: &Ir) -> Option<i8> {
    match ir {
        Ir::Datum(Expr::Number(Num::Int(i), _)) => i.to_i8().filter(|&k| k != 0),
        _ => None,
    }
}
