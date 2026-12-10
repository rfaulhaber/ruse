# Ruse Bytecode Specification (RBC-1)

**Version 0.1.0 — DRAFT**
**Target:** R7RS Scheme on a register-based VM, implemented in Rust
**Companion to:** RUVM Specification v0.1.0

---

## 1. Design Philosophy

This document specifies the instruction set architecture (ISA) for the Ruse VM. The design is Lua-inspired — fixed-width 32-bit instructions, a flat register file with per-call register windows, skip-style fused comparisons — but it diverges from Lua wherever Scheme's semantics or performance profile demand it.

### 1.1 Guiding principles

1. **Hot paths get opcodes; cold paths get runtime calls.** Profiled Scheme workloads spend their time in: function calls, pair traversal (`car`/`cdr`), fixnum arithmetic, type dispatch, and closure variable access. Every one of these is a dedicated opcode with an inline fast path. Conversely, `string-upcase`, `assoc`, bignum arithmetic, and port I/O go through the native-function mechanism — adding opcodes for them would bloat the dispatch loop's instruction cache footprint without measurable gain.

2. **Only `#f` is false.** Scheme's truthiness is trivial compared to Lua's (`nil` and `false`). The `TEST` family compares against a single immediate bit pattern — one branch, no type dispatch.

3. **Fixnum fast path, tower slow path.** Arithmetic opcodes check both operands for the fixnum tag (a single mask-and-compare under NaN-boxing), answer on the fast path inside the runtime function if both match, and otherwise call out to the numeric tower runtime (bignums, rationals, flonums, complex). The bytecode never encodes numeric representation — that is a runtime property of the values.

4. **Multiple values are first-class in the calling convention, not bolted on.** Several values travel through ordinary `RETURN`/`CALL` instructions using open-ended operand counts (the Lua `B=0`/`C=0` trick); `values` is a native that returns many and `call-with-values` a prelude procedure over those instructions (§4.7). No separate MV register file, no MV opcodes.

5. **Continuations and tail calls are non-negotiable.** `TAILCALL` reuses the current frame unconditionally — proper tail calls are a correctness requirement (R7RS §3.5), not an optimization. `CAPTURECC` snapshots frames; continuations are *callable objects*, so invoking one is just `CALL`.

6. **The compiler is smart so the VM can be dumb.** No immediate-operand comparison opcodes: a register VM lets the compiler hoist loop constants into registers once, outside the loop. The single exception is `ADDI`, because increment-by-constant is ubiquitous and saving a register in tight loops measurably reduces window pressure.

### 1.2 Known performance traps (flagged, not solved here)

- **Exact division:** `(/ 1 3)` must produce the exact rational `1/3` (R7RS §6.2.6). `DIV` therefore *cannot* have a fixnum-only fast path the way `ADD` can — fixnum ÷ fixnum produces a rational unless the division is exact. The fast path inside `DIV` is "divides evenly"; everything else allocates. Scheme code that wants machine-speed division should use `QUOT` (`truncate/`) or flonums. This is inherent to the language, not a design flaw, but it is worth knowing before benchmarking.
- **Generic arithmetic dispatch:** even the fixnum fast path costs a tag check per operand. A future flonum-specialized opcode tier (`FADD`, `FMUL`, …) driven by compiler type inference is the natural next step, but is **out of scope for RBC-1**. Get correct first.

---

## 2. Execution Model (summary)

Full detail lives in the RUVM spec; this section fixes only what the ISA depends on.

- **Values** are 64-bit NaN-boxed words: f64 flonums immediate, 48-bit payload fixnums, tagged heap pointers, and immediate singletons (`#t`, `#f`, `'()`, eof-object, *unspecified*, *undefined*) plus characters.
- **Registers**: each call frame owns a window of up to **250** registers (`R0`–`R249`) within a flat per-fiber register array. 8-bit operand fields address registers 0–255; values 250–255 are reserved for future addressing-mode escapes.
- **Frames**: a frame records the callee closure, return address, window base, expected result count, and `fiber_id`.
- **Calling convention** (Lua-style): for `CALL A B C`, the callee sits in `R[A]`, arguments in `R[A+1] … R[A+B-1]`. On entry the callee's window is rebased so its `R0` aliases the caller's `R[A+1]` — argument passing is free.
- **Prototypes** (compiled functions) carry: the instruction array, constant pool, upvalue descriptors, child prototypes, arity metadata (`nparams`, `has_rest`), a `never_returns` flag, max window size, and a line-info side table. **Rest-argument collection is driven by prototype metadata at call entry, not by an opcode** — the VM conses extra arguments into a list in `R[nparams]` when `has_rest` is set. **So is the never-returns discard**: `CALL`, `TAILCALL` and `RAISE` entering a closure whose prototype carries `never_returns` check its arity and then discard the caller's whole stack — every open upvalue is closed, and the frames, registers and any open block are emptied — so the callee runs as the bottom frame with the full frame budget. Only the prelude can set the flag (its `(%never-returns)` declaration), and `raise` and the closure that `call/cc` hands out carry it. The disassembler prints it in the prototype header.
- **Per-fiber state**: the frame stack, the wind list (`dynamic-wind` records) and the handler list (exceptions) are fiber-local; the two lists are ordinary Scheme lists the VM holds as roots. `CAPTURECC` snapshots all three.

---

## 3. Instruction Encoding

All instructions are 32 bits, stored little-endian. The opcode occupies the low 8 bits, giving 256 opcode slots (RBC-1 defines 50; see §5 for the frozen assignment). Four formats:

```
 31              24 23              16 15               8 7                0
┌──────────────────┬──────────────────┬──────────────────┬──────────────────┐
│        C : 8     │        B : 8     │        A : 8     │      OP : 8      │  iABC
├──────────────────┴──────────────────┼──────────────────┼──────────────────┤
│              Bx : 16 (unsigned)     │        A : 8     │      OP : 8      │  iABx
├─────────────────────────────────────┼──────────────────┼──────────────────┤
│             sBx : 16 (signed)       │        A : 8     │      OP : 8      │  iAsBx
├─────────────────────────────────────┴──────────────────┼──────────────────┤
│                      Ax : 24 (unsigned)                │      OP : 8      │  iAx
└─────────────────────────────────────────────────────────┴─────────────────┘
```

- **iABC** — three register operands, or registers plus a small immediate/flag.
- **iABx** — register + 16-bit unsigned index (constant pool, global slots, prototype index). Pools larger than 65,536 entries use `LOADKX` + `EXTRAARG`.
- **iAsBx** — register + 16-bit signed offset (jumps, small integer literals). `sBx` is two's complement; jump range is ±32,767 instructions. The compiler is responsible for splitting functions that exceed this (in practice, never).
- **iAx** — single 24-bit operand, used only by `EXTRAARG`.

Some iABC instructions interpret a field as a **signed** byte (written `sC`) or as a **flag** (written `k`, value 0 or 1). This is noted per-instruction. Two conventions are frozen across the set: the skip-family flag `k` always lives in field **C** (including `TEST`), and any field an instruction does not use must encode as **zero** — every instruction has exactly one canonical encoding, which the load-time verifier enforces.

### 3.1 Rust representation

```rust
#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct Insn(pub u32);

impl Insn {
    #[inline(always)] pub fn op(self)  -> u8  { (self.0 & 0xFF) as u8 }
    #[inline(always)] pub fn a(self)   -> u8  { ((self.0 >> 8) & 0xFF) as u8 }
    #[inline(always)] pub fn b(self)   -> u8  { ((self.0 >> 16) & 0xFF) as u8 }
    #[inline(always)] pub fn c(self)   -> u8  { ((self.0 >> 24) & 0xFF) as u8 }
    #[inline(always)] pub fn sc(self)  -> i8  { self.c() as i8 }
    #[inline(always)] pub fn bx(self)  -> u16 { (self.0 >> 16) as u16 }
    #[inline(always)] pub fn sbx(self) -> i16 { (self.0 >> 16) as u16 as i16 }
    #[inline(always)] pub fn ax(self)  -> u32 { self.0 >> 8 }
}
```

The dispatch loop is a `loop { match insn.op() { … } }`. Stable Rust cannot yet guarantee computed-goto/tail-call dispatch; a well-shaped match on a dense `u8` compiles to a jump table, which is acceptable for RBC-1. Revisit with `become` (explicit tail calls) when stabilized.

The canonical implementation is `src/bytecode/insn.rs`, which pairs these accessors with the symmetric encoders `iabc`/`iabx`/`iasbx`/`iax`.

### 3.2 The skip-next convention

Comparison instructions do not produce boolean values or carry jump targets. Instead, following Lua: a comparison evaluates its condition against the `k` flag, and **if the condition ≠ k, the next instruction is skipped**. The next instruction is, by compiler convention, always a `JMP`. This keeps comparisons in iABC format (two full register operands) while allowing 16-bit jump ranges, at the cost of two instruction slots per branch — a good trade, since the not-taken path falls through in one dispatch.

When Scheme source needs a comparison *as a value* — `(define x (< a b))` — the compiler synthesizes it:

```
NUMLT   r1, r2, 1      ; if (< r1 r2), fall into the JMP; otherwise skip it
JMP     +2             ; -> the #t branch
LOADIMM r0, #f
JMP     +1             ; skip the #t branch
LOADIMM r0, #t
```

(or the shorter `LOADIMM`/skip pattern; codegen's choice). This is rarer than branching in real code, which is why branching gets the fast encoding.

---

## 4. The Instruction Set

50 opcodes in ten functional groups. Notation: `R[x]` is register x in the current window; `K[x]` is constant-pool entry x; `U[x]` is upvalue x of the running closure; `G[x]` is the global slot named by `K[x]`; `PC` is the program counter (points at the *next* instruction). `RA`/`RB`/`RC` abbreviate `R[A]`/`R[B]`/`R[C]`.

### 4.1 Data movement (5)

| Op | Format | Effect |
|----|--------|--------|
| `MOVE A B` | iABC | `RA := RB`. Register-to-register copy. |
| `LOADK A Bx` | iABx | `RA := K[Bx]`. Load constant. |
| `LOADKX A` | iABx | `RA := K[Ax]` where Ax comes from a following `EXTRAARG`. For >64K constant pools. |
| `LOADIMM A Bx` | iABx | `RA :=` immediate singleton selected by Bx. The operand **is** the singleton ordinal defined in `src/value/layout.rs` (`0=undefined 1=unspecified 2='() 3=eof 4=#f 5=#t`) — that file is the single source of truth, and there is no second table to drift from it. No constant-pool slot needed for these. |
| `LOADI A sBx` | iAsBx | `RA :=` the fixnum `sBx`. Small integer literals (−32768..32767) without a pool entry. |

`undefined` (slot 5) is the letrec "black hole" — bound but not yet initialized. Referencing it raises an error; this is how RBC-1 detects `(letrec ((x (+ x 1))) x)` at runtime.

### 4.2 Arithmetic (7)

All check operands for the fixnum tag and answer on the fast path; otherwise they dispatch to the numeric-tower runtime, which handles flonum/bignum/rational/complex and signals a non-number error. The check lives in the runtime function the dispatch arm calls (`rt::arith`), not in the arm, so the arm only decodes operands and stores the result. Fixnum overflow promotes to bignum (never wraps — R7RS integers are unbounded).

| Op | Format | Effect |
|----|--------|--------|
| `ADD A B C` | iABC | `RA := RB + RC` |
| `SUB A B C` | iABC | `RA := RB − RC` |
| `MUL A B C` | iABC | `RA := RB × RC` |
| `DIV A B C` | iABC | `RA := RB ÷ RC`. **Exact division** (see §1.2) via `rt::arith::div`: the divides-evenly fast path (fixnum RC divides fixnum RB) is the function's first statement; anything else goes to the tower and allocates a rational. Division by an exact zero is `DivisionByZero`. |
| `QUOT A B C` | iABC | `RA := (truncate/ RB RC)` quotient. Fixnum-fast, integer-only, the "machine division" escape hatch. |
| `NEG A B` | iABC | `RA := −RB` |
| `ADDI A B sC` | iABC | `RA := RB +` (signed byte) `sC`. Loop-counter fast path; sC ∈ −128..127. |

`MOD`/`REM` and the full division family (`floor/`, `round/`, etc.) are runtime calls, not opcodes — they're rare enough relative to `+`/`−`/`×` that the dispatch-table slot isn't worth it.

### 4.3 Comparison (6) — skip-next convention (§3.2)

| Op | Format | Effect |
|----|--------|--------|
| `NUMEQ A B k` | iABC | if `(= RA RB) ≠ k` then `PC++` (skip). Numeric `=`. |
| `NUMLT A B k` | iABC | if `(< RA RB) ≠ k` then skip. |
| `NUMLE A B k` | iABC | if `(<= RA RB) ≠ k` then skip. |
| `EQ A B k`    | iABC | if `(eq? RA RB) ≠ k` then skip. Pointer/immediate identity. |
| `EQV A B k`   | iABC | if `(eqv? RA RB) ≠ k` then skip. eq? plus number/char value equality. |
| `TEST A k`    | iABC | if `(RA is truthy) ≠ k` then skip. The `if`/`and`/`or`/`when`/`cond` primitive. Only `#f` is false. |

`>` and `>=` are compiled by swapping operands into `NUMLT`/`NUMLE`. `equal?` (deep, cyclic-safe) is a runtime call. `NUMEQ`/`NUMLT`/`NUMLE` fixnum-fast, tower-slow like the arithmetic ops.

### 4.4 Control flow (3)

| Op | Format | Effect |
|----|--------|--------|
| `JMP A sBx` | iAsBx | `PC += sBx`. If `A > 0`, also close all open upvalues at and above register `A−1` (loop-exit upvalue closing, Lua-style). `A = 0` means "no upvalues to close." |
| `LOADKX`-pair `EXTRAARG Ax` | iAx | Carries a 24-bit operand for the immediately preceding instruction. Never executed alone. |
| `JMPIDX A B C` | iABC | Computed jump: `PC += RB` if `RA < RC`, else fall through. Compiles `case` dispatch tables to O(1). |

`JMPIDX` is the one structural concession to a common Scheme form: large `case` expressions over small-integer or char keys become a jump table instead of a comparison chain. It is optional codegen — `case` can also lower to `EQV` chains — but having the opcode lets the compiler choose.

### 4.5 Pairs and lists (6)

The traversal hot path. Each fast-paths on the pair tag and signals a wrong-type error otherwise.

| Op | Format | Effect |
|----|--------|--------|
| `CONS A B C` | iABC | `RA := (cons RB RC)`. Allocates. |
| `CAR A B` | iABC | `RA := (car RB)`. Type-checked. |
| `CDR A B` | iABC | `RA := (cdr RB)`. Type-checked. |
| `SETCAR A B` | iABC | `(set-car! RA RB)`. Write barrier for GC. |
| `SETCDR A B` | iABC | `(set-cdr! RA RB)`. Write barrier for GC. |
| `CADR A B C` | iABC | `RA := nth-cdr-then-car (RB)`, path encoded in C's low bits (1=a 0=d, LSB first, length in high nibble). Fuses `caar`…`cddddr` into one instruction. |

`CADR` is worth its slot because `(cadr x)`, `(cddr x)`, `(caddr x)` saturate list-processing code; fusing avoids both the intermediate register and the repeated tag check.

### 4.6 Type predicates (1, fused)

| Op | Format | Effect |
|----|--------|--------|
| `TYPEP A B C` | iABC | Skip-next: if `(type-of RB == C) ≠ k`... — wait, k is needed. |

> **Correction:** `TYPEP` needs both a type selector and the skip flag, which overflows iABC's three byte-fields plus a flag. Resolution: the type selector goes in **C** (an enum: 0=pair? 1=null? 2=number? 3=integer? 4=symbol? 5=string? 6=char? 7=vector? 8=procedure? 9=boolean? 10=eof? …), and the skip is *always against true* — `TYPEP A _ C` skips the next instruction unless `RA` has type `C`. Negated predicates put the `JMP` on the matching side. This keeps it in iABC. So:

| Op | Format | Effect |
|----|--------|--------|
| `TYPEP A C` | iABC | if `RA` does **not** have type-class `C`, skip next. One opcode covers every `*?` predicate; the type enum is extensible without new opcodes. |

### 4.7 Function calls and returns (5)

The calling-convention core. `B` encodes argument count as `B−1`; `B=0` means the arguments are an **open block**, running from `R[A+1]` to the open top that the immediately preceding instruction left (used by `apply` and multiple-value forwarding). `C` encodes the receiving context of the call's results: `C=0` takes all of them as an open block starting at `RA`; `C=1` is a call for effect and accepts, then discards, any number; `C=2` wants one value (zero values yield the unspecified value, two or more are a `WrongValueCount` error); `C=n` for `n≥3` wants exactly `n−1`, and any other count is a `WrongValueCount` error.

| Op | Format | Effect |
|----|--------|--------|
| `CALL A B C` | iABC | Call `RA` with args `R[A+1..A+B-1]`; deliver the results to `RA` and up as `C` says. `B=0`/`C=0` = open-ended (see above). The callee may be a closure (a frame is pushed), a native (run with no frame) or a continuation (invoking it abandons the current stack, §4.10); entering a closure whose prototype is flagged `never_returns` discards the caller's stack first (§2). |
| `TAILCALL A B` | iABC | Proper tail call: close the current frame's open upvalues, replace the frame, call `RA` with `R[A+1..A+B-1]` (the open block when `B=0`). Never returns to current frame. Mandatory for R7RS. |
| `RETURN A B` | iABC | Return `B−1` values from `R[A..A+B-2]`. `B=0` returns the open block from `RA` to the open top — this is how a runtime-variable count of values returns. `B=1` returns zero values. |
| `RETURN1 A` | iABC | Return exactly the single value `RA`. The overwhelmingly common case; avoids the count arithmetic of `RETURN`. |
| `APPLY A B` | iABC | The spread step of `apply`: the proper list in `R[A+B-1]` (the last argument register) is spread into registers from there upward, leaving an open block that ends at the open top. The next instruction must take that block: a `CALL`, `TAILCALL` or `PRIMCALL` with `B=0`, or a `RETURN` with `B=0`. `B` is at least 2 (the callee, then the list) and `B=0` is rejected; an improper or cyclic list is a `WrongType` error. |

**Multiple values and the open top.** There are no value registers: a callee's results reach the caller's window through one delivery routine, shaped by `C`. `C=0` and `APPLY` leave an open block and record one past its last register as the VM's *open top*; the next instruction takes the block as its operands and the open top ceases to exist. The load-time verifier enforces the pairing: every producer (`CALL` with `C=0`, any `APPLY`) is directly followed by a consumer (`CALL`, `TAILCALL` or `PRIMCALL` with `B=0`, `RETURN` with `B=0`), every consumer is directly preceded by a producer, the block starts no lower than the register the consumer reads from, and no jump lands on a consumer. The collector's root walk extends the top frame over a pending open block, since one can outgrow its window.

`values` is a native that returns all its arguments as separate values; a Scheme procedure returns several with `RETURN`'s `B≥3` or `B=0`. `(call-with-values producer consumer)` is the prelude's procedure over an intrinsic: it `CALL`s `producer` with `C=0`, leaving its results as an open block, then `TAILCALL`s `consumer` with `B=0`, so the consumer runs in tail position (R7RS §3.5) on whatever arrived. No dedicated MV machinery — the open-ended counts *are* the mechanism. `PRIMCALL` delivers exactly one value, so a native that returns other than one (`values`, `floor/`, `truncate/`, `exact-integer-sqrt`) is always reached through a real `CALL`, whose `C` shapes what it delivers. A count that disagrees with the receiving context is detected at delivery. Compiling `values` and `call-with-values` directly to `RETURN`/`CALL` at user call sites (the values in consecutive registers, `RETURN A 4`) stays available as a later optimization.

### 4.8 Closures and variables (7)

| Op | Format | Effect |
|----|--------|--------|
| `CLOSURE A Bx` | iABx | `RA :=` new closure over child prototype `Bx`. Each upvalue's capture source is described by the **child prototype's own descriptor table** (`UpvalDesc`: parent-local register or parent upvalue, in upvalue order) — Lua 5.4's pattern, not 5.1's trailing pseudo-instructions. Captures from the enclosing frame become *open* upvalues. |
| `GETUPVAL A B` | iABC | `RA := U[B]`. Read a captured variable. |
| `SETUPVAL A B` | iABC | `U[B] := RA`. Mutate a captured variable (`set!` on a closed-over binding). Write barrier. |
| `GETGLOBAL A Bx` | iABx | `RA := G[K[Bx]]`. Top-level/library binding read. Signals unbound-variable error if the slot is undefined. |
| `SETGLOBAL A Bx` | iABx | `G[K[Bx]] := RA`. Top-level definition / `set!`. |
| `GETLOCALN A B` | iABC | `RA := R[B]` across a known frame boundary — reserved for the inliner; in RBC-1 emitted only as plain `MOVE`. (Slot reserved, semantics frozen.) |
| `CLOSEUPVALS A` | iABC | Close all open upvalues at register ≥ A without jumping. For block scopes (`let` bodies) that capture and then fall through rather than loop. |

Globals are resolved to integer slots at link time; `K[Bx]` holds the symbol for error reporting and late binding (REPL redefinition — R7RS §5.4 requires redefinition to take retroactive effect, so global access is one indirection through a slot table, never inlined to a direct address).

`SETUPVAL` keeps its meaning, but the compiler does not emit it. A variable that is assigned, or a `letrec`-family binding captured before it is initialized, lives in a heap cell reached through three private natives, `%make-cell`, `%cell-ref` and `%cell-set!` (each a `PRIMCALL`), and the register that holds a cell is never rewritten. That is what lets a continuation copy registers without recording upvalue cells (§4.10); §6.2 shows the result.

### 4.9 Vectors, strings, and the runtime bridge (4)

| Op | Format | Effect |
|----|--------|--------|
| `VECREF A B C` | iABC | `RA := (vector-ref RB RC)`. Bounds- and type-checked. Hot enough for an opcode. |
| `VECSET A B C` | iABC | `(vector-set! RA RB RC)`. Bounds-checked, write barrier. |
| `NEWVEC A B C` | iABC | `RA := (make-vector RB RC)` (length, fill). Allocates. |
| `PRIMCALL A B C` | iABC | Call primitive runtime function number `C` (an index into the native-fn table) with `B−1` args from `R[A+1..]` (`B=0` takes the open block from `R[A+1]` to the open top, as `CALL`'s does), result in `RA`. **The escape hatch.** Every R7RS procedure without a dedicated opcode — `string-ref`, `assoc`, `sqrt`, `write`, `gcd`, `make-string`, the entire numeric tower's named operations — is a `PRIMCALL`. Adding a library procedure never requires a new opcode. |

`PRIMCALL` vs `CALL`: `CALL` invokes a Scheme closure (pushes a frame, runs bytecode); `PRIMCALL` invokes Rust code with no new bytecode frame. Keeping them distinct lets the VM skip frame setup for primitives and lets primitives be open-coded by a future JIT.

### 4.10 Continuations, control, and concurrency (6)

| Op | Format | Effect |
|----|--------|--------|
| `CAPTURECC A` | iABC | `RA :=` the continuation of the current frame's call: a heap object holding a copy of the registers and frames *below* the current frame, with the wind list and handler list in effect now. Invoking it with values behaves exactly as if the current frame had returned them, any number of times. The current frame's own registers are not saved, and no upvalue cell is touched. Only the prelude emits it (as the `%capture` intrinsic), to implement `call/cc`. The continuation is an ordinary callable — invoking it is `CALL` — and invoking it closes every open upvalue, replaces the register file and frame stack with the snapshot's, and delivers the arguments. |
| `WINDPUSH A B` | iABC | Push the `dynamic-wind` record `(RA RB . handlers)` onto the wind list: before-thunk `RA`, after-thunk `RB`, and the handler list in effect now, which a rewind reinstates around each thunk. The VM only records the thunks; the prelude's `dynamic-wind` sequences the before-call, this push, the body, a pop and the after-call. |
| `WINDPOP` | iABC | Drop the innermost wind record (normal exit from a `dynamic-wind` body). Rejects when the wind list is empty. |
| `HANDLERPUSH A sBx` | iAsBx | Push exception handler `RA` onto the handler list. `sBx` is unused and must encode zero, which the verifier enforces: `with-exception-handler` is non-transferring (`raise-continuable` returns to the raise point) and `guard` transfers control by capturing a continuation, so no handler has an escape target. The VM only records the handler; `raise` and `raise-continuable`, in the prelude, are what call it. |
| `HANDLERPOP` | iABC | Drop the innermost handler. Rejects when the handler list is empty. |
| `RAISE A B` | iABC | Call the VM's boot-time `raise` (`B=0`) or `raise-continuable` (`B=1`) closure on `RA`, exactly as `CALL` would, with `RA` as the callee's `r0`. `raise` carries the never-returns flag, so it discards the stack; a continuable raise returns its handler's one value into `RA`. The callees are the prelude's own closures, not whatever the public names are bound to now. The compiler never emits it: user code calls the globals. |

Continuation invocation interacts with the wind list exactly as R7RS §6.10 specifies, but the sequencing lives in the prelude, not in the VM or in a native: the closure `call/cc` hands out finds the common tail of the current wind list and the target's, runs the `after` thunks out to it and the `before` thunks back in (outermost first), each in the handler list of its own `dynamic-wind` call, and only then applies the continuation. The VM never calls Scheme: no native calls a procedure, and the dispatch loop is never re-entered from Rust.

The concurrency opcodes from the RUVM spec (`SPAWN`, `YIELD`, `RESUME`, `CHANMAKE`, `CHANSEND`, `CHANRECV`) are **deferred to RBC-2**. They depend on the fiber scheduler, which postdates a working sequential VM. Reserving their opcode numbers now (`0x40`–`0x45`) prevents renumbering churn later.

---

## 5. Opcode Number Assignment

This table is **frozen** — it is the discriminant list of the `Op` enum in `src/bytecode/op.rs`, finalized when the decoder was written. Grouped so related ops share cache lines in the match arms; the gaps (`0x0C`–`0x0F`, `0x1E`–`0x1F`, `0x2A`–`0x2F`, `0x3E`–`0x3F`) are room for each group to grow without renumbering its neighbours.

```
0x00 MOVE        0x10 NUMEQ       0x20 CADR        0x30 GETGLOBAL
0x01 LOADK       0x11 NUMLT       0x21 TYPEP       0x31 SETGLOBAL
0x02 LOADKX      0x12 NUMLE       0x22 CALL        0x32 GETLOCALN
0x03 LOADIMM     0x13 EQ          0x23 TAILCALL    0x33 CLOSEUPVALS
0x04 LOADI       0x14 EQV         0x24 RETURN      0x34 VECREF
0x05 ADD         0x15 TEST        0x25 RETURN1     0x35 VECSET
0x06 SUB         0x16 JMP         0x26 APPLY       0x36 NEWVEC
0x07 MUL         0x17 EXTRAARG    0x27 CLOSURE     0x37 PRIMCALL
0x08 DIV         0x18 JMPIDX      0x28 GETUPVAL    0x38 CAPTURECC
0x09 QUOT        0x19 CONS        0x29 SETUPVAL    0x39 WINDPUSH
0x0A NEG         0x1A CAR         0x2A (reserved)  0x3A WINDPOP
0x0B ADDI        0x1B CDR         ...              0x3B HANDLERPUSH
0x0C (reserved)  0x1C SETCAR      0x2F (reserved)  0x3C HANDLERPOP
...              0x1D SETCDR                       0x3D RAISE
0x0F (reserved)  0x1E (reserved)                   0x3E (reserved)
                 0x1F (reserved)                   0x3F (reserved)

0x40..0x45 reserved for RBC-2 concurrency.
```

Renumbering, should it ever be needed, is deliberately cheap: nothing outside `src/bytecode/op.rs` matches on raw bytes, and every test asserts on disassembly text — never on instruction words.

---

## 6. Worked Compilations

These listings are the disassembler's own output for hand-assembled prototypes, verified by the load-time verifier and frozen as `insta` snapshots in `tests/disasm.rs`. They supersede this spec's earlier schematic sketches, which took liberties (constants in register operands, approximate offsets) that a real encoding cannot. §6.2 and §6.3 are what the compiler emits for their sources; the `PRIMCALL` operands in §6.2 are native-table indices, which are not frozen.

### 6.1 Tail-recursive factorial

```scheme
(define (fact n acc)
  (if (= n 0) acc (fact (- n 1) (* n acc))))
```

```
; proto fact: nparams=2 has_rest=false window=5 consts=2 upvals=0 protos=0
0000  LOADK       r2, k0                ; 0
0001  NUMEQ       r0, r2, 0             ; skip if (= r0 r2)
0002  JMP         +1                    ; -> 0004
0003  RETURN1     r1
0004  GETGLOBAL   r2, k1                ; fact
0005  ADDI        r3, r0, -1
0006  MUL         r4, r0, r1
0007  TAILCALL    r2, 3                 ; 2 args
```

Notes on the derivation: `NUMEQ` compares two registers, so the constant `0` is loaded first; its `k` flag is `0`, so the `JMP` to the recursive arm executes when `(= n 0)` is *false* and is skipped — falling into `RETURN1 acc` — when it is true. `(- n 1)` is `ADDI -1`. The callee and both arguments are laid out contiguously in `r2..r4`, so `TAILCALL` reuses the frame with no shuffling: constant stack space, mandatory, not optional.

### 6.2 A closure capturing a variable

```scheme
(define (make-counter)
  (let ((n 0))
    (lambda () (set! n (+ n 1)) n)))
```

```
; proto make-counter: nparams=0 has_rest=false window=4 consts=0 upvals=0 protos=1
0000  LOADI       r1, 0
0001  MOVE        r3, r1
0002  PRIMCALL    r2, 2, 102            ; prim 102, 1 arg
0003  MOVE        r1, r2
0004  CLOSURE     r0, p0
0005  RETURN1     r0

; proto make-counter.p0: nparams=0 has_rest=false window=8 consts=0 upvals=1 protos=0
;   u0 <- parent local r1
0000  GETUPVAL    r3, u0
0001  GETUPVAL    r7, u0
0002  PRIMCALL    r6, 2, 103            ; prim 103, 1 arg
0003  MOVE        r5, r6
0004  ADDI        r4, r5, 1
0005  PRIMCALL    r2, 3, 104            ; prim 104, 2 args
0006  LOADIMM     r1, unspecified
0007  GETUPVAL    r2, u0
0008  PRIMCALL    r1, 2, 103            ; prim 103, 1 arg
0009  MOVE        r0, r1
0010  RETURN1     r0
```

`n` is assigned, so it lives in a heap cell: the parent makes the cell with `%make-cell` (native 102) and `r1`, `n`'s register, holds it. The closure captures that register, described by the child prototype's descriptor table (`u0 <- parent local r1`), read by `CLOSURE` — there are no trailing pseudo-instructions — and reads and writes the cell through `%cell-ref` (103) and `%cell-set!` (104). Because the register that holds a cell is never rewritten, there is no `SETUPVAL` and no `CLOSEUPVALS`: the upvalue starts *open* on `r1`, and `RETURN1` closes it as the frame exits, copying the register's value, the cell, into the upvalue. The counter persists, and two counters get independent cells because each call to `make-counter` makes its own. The `LOADIMM` is the `set!` expression's own value, discarded.

### 6.3 call/cc escape

```scheme
(+ 1 (call/cc (lambda (k) (k 10))))
```

```
; proto main: nparams=0 has_rest=false window=4 consts=1 upvals=0 protos=1
0000  GETGLOBAL   r2, k0                ; call/cc
0001  CLOSURE     r3, p0
0002  CALL        r2, 2, 2              ; 1 arg, 1 result
0003  MOVE        r1, r2
0004  ADDI        r0, r1, 1
0005  RETURN1     r0

; proto main.p0: nparams=1 has_rest=false window=4 consts=0 upvals=0 protos=0
0000  MOVE        r2, r0
0001  LOADI       r3, 10
0002  TAILCALL    r2, 2                 ; 1 arg
```

`call/cc` is the prelude's procedure, so user code reaches it through an ordinary global call, and `CAPTURECC` appears only in the prelude's own listing:

```
; proto call-with-current-continuation: nparams=1 has_rest=false window=6 consts=1 upvals=0 protos=1
0000  CAPTURECC   r2
0001  GETGLOBAL   r4, k0                ;  %winds
0002  CALL        r4, 1, 2              ; 0 args, 1 result
0003  MOVE        r3, r4
0004  MOVE        r4, r0
0005  CLOSURE     r5, p0
0006  TAILCALL    r4, 2                 ; 1 arg

; proto call-with-current-continuation.p0: nparams=0 has_rest=true never_returns window=5 consts=1 upvals=2 protos=0
;   u0 <- parent local r3
;   u1 <- parent local r2
0000  GETGLOBAL   r3, k0                ;  %rewind!
0001  GETUPVAL    r4, u0
0002  CALL        r3, 2, 1              ; 1 arg, 0 results
0003  GETUPVAL    r2, u1
0004  MOVE        r3, r0
0005  APPLY       r2, 2                 ; 1 arg, last spread, all results
0006  TAILCALL    r2, 0                 ; varargs
```

(The leading space in `%winds` and `%rewind!` is the prelude's private-namespace alias.) `CAPTURECC` captures the continuation of `call/cc`'s own call, copying the stack below `call/cc`'s frame, so invoking it later behaves as if `call/cc` returned there. The user's procedure never sees that continuation: it is handed `p0`, a wrapper that carries the `never_returns` flag. Inside the lambda, `(k 10)` is in tail position, so it is a `TAILCALL` of the wrapper, which discards the stack, runs the wind thunks the jump crosses (`%rewind!`, none here), then spreads its arguments into a call of the real continuation. The VM recognizes that callee as a continuation, restores the snapshot, and delivers 10 as `call/cc`'s result to the `MOVE`, then `ADDI`. Result: 11.

---

## 7. Open Questions for Implementation

1. **`CADR` path encoding** — confirm the C-byte layout (length nibble + direction bits) handles the full `caar`…`cddddr` set (max depth 4 → fits in 4 bits + 4-bit length). It does, but lock the bit layout before the compiler emits it.
2. **`TYPEP` type enum** — finalize the integer assignments and whether disjoint-type fast checks (pair/null/fixnum) get a branch ahead of the general table lookup.
3. **Global slot table growth** — REPL redefinition needs slots to be append-only and stable. Decide whether library boundaries get separate slot namespaces.
4. **`DIV` policy** — resolved in M5: the "divides evenly" fast path is kept, as the first statement of `rt::arith::div`, so the dispatch arm never branches (a decision, not a measurement; M10 measures it); `QUOT` keeps its own integer fast path (see the `DIV` row in §4.2).
5. **Line-info table format** — provisionally answered in M2: `Proto.spans` is a per-instruction table of source byte spans (empty when debug info is stripped), because the reader already produces byte spans and miette consumes them directly. A compressed encoding can replace the representation behind that field if it ever matters; revisit before the compiler emits it at scale.

