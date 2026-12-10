# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

Ruse is "Ryan's Useful Scheme Experiment" - a set of R7RS Scheme implementations written in Rust. This is a language interpreter/compiler project implementing the R7RS specification.

## Architecture

Standard Cargo layout — sources live in `src/`:
- `src/main.rs` - Binary entry point (`ruse` executable); dispatches to the REPL or file evaluation
- `src/lib.rs` - Library crate root; re-exports the public API
- `src/lexer.rs` - Hand-written lexer producing `Token`s with byte spans; a run that starts
  like a number is scanned to the next delimiter and classified whole (`Num::parse`, then
  the peculiar-identifier rule, else `InvalidNumber`)
- `src/parser.rs` - Recursive-descent `Parser`, producing the `Expr` AST
- `src/ast.rs` - `Expr` s-expression AST, span-carrying
- `src/span.rs` - `Span` / `SourceFile` source-location utilities
- `src/value/` - The runtime value representation
  - `src/value/layout.rs` - **The memory map.** Every NaN-box mask, tag constant and heap-object
    field offset is defined here exactly once, with `const` assertions enforcing the layout
  - `src/value/mod.rs` - `Value`, the NaN-boxed 64-bit word
  - `src/value/object.rs` - The `repr(C)` heap objects (including `Closure`, `Ratnum`,
    `Compnum`, and M7's `Continuation`, a copy of the stack below its capturing frame, and
    `ErrorObject`, a message, irritants and a kind, plus the original `VmError` for a VM
    fault) and the `HeapObject` trait
- `src/num/` - The numeric tower (M5): `Num`, heap-free, so the lexer, printer and runtime
  all call the one implementation
  - `src/num/mod.rs` - `Num` (five crate-typed variants), its canonicalising constructors,
    `NumError`, predicates, `exact`/`inexact`
  - `src/num/arith.rs` - Arithmetic with exact/inexact contagion, exact comparison across
    representations, `eqv`, `max`/`min`
  - `src/num/integer.rs` - The integer division family, rounding, `gcd`/`lcm`,
    `numerator`/`denominator`, `rationalize` and the exact integer square root
  - `src/num/parse.rs` - The §7.1.1 number grammar (`Num::parse`)
  - `src/num/print.rs` - `to_string_radix` and the flonum text `write` shares
  - `src/num/transcend.rs` - `exp`/`log`/trigonometry, `sqrt`/`expt` and the complex
    accessors
- `src/gc/` - The heap and collector
  - `src/gc/mod.rs` - `Heap`: allocation, symbol interning, mark-sweep, `Drop`-on-sweep
  - `src/gc/trace.rs` - The `Trace` root trait and the grey worklist `Tracer`
  - `src/gc/handle.rs` - The pin shadow stack for native-procedure temporaries
- `src/bytecode/` - The RBC-1 bytecode layer (M2)
  - `src/bytecode/op.rs` - **The frozen opcode table.** `Op` (`repr(u8)`), 50 opcodes; the
    discriminants are the byte assignments, defined nowhere else
  - `src/bytecode/insn.rs` - `Insn(u32)`: spec §3.1 accessors and the symmetric
    `iabc`/`iabx`/`iasbx`/`iax` encoders
  - `src/bytecode/proto.rs` - `Proto` (code, constants, `UpvalDesc` capture tables, child
    protos, arity/window metadata, provisional span table), shared by `Rc`
  - `src/bytecode/verify.rs` - The load-time verifier; everything the VM will trust is
    checked here once
- `src/vm/` - The register VM (M3)
  - `src/vm/mod.rs` - `Vm`: the flat register file, `Frame` stack, `match`-dispatch loop,
    calling convention (`CALL`/`TAILCALL`/`RETURN`), the delivery routine and open top,
    native invocation, continuation capture and invocation, error-time unwinding, and the
    `eval_str`/`eval_expr`/`execute` public API
  - `src/vm/error.rs` - `VmError`/`VmErrorKind` (typed, miette-rendering, span-carrying)
    and the `RuseError` umbrella
  - `src/vm/globals.rs` - `Globals`: the append-only stable-slot global table, plus the
    pristine-builtin flag that licenses primitive inlining
  - `src/vm/roots.rs` - The VM's `Trace` root set and its one safepoint — the sole caller
    of the unsafe `Heap::collect`
- `src/rt/` - Opcode and primitive semantics as standalone functions (habit 2: dispatch
  arms decode operands and call in here; nothing semantic lives inline in the loop)
  - `src/rt/arith.rs` - The arithmetic and comparison opcodes: a fixnum fast path in front
    of the tower, with `unbox`/`unary`/`binary` carrying everything else through `Num`
    (unbox, compute, box via `Heap::number`)
  - `src/rt/numeric.rs` - The 56 R7RS §6.2.6 numeric natives (predicates, division family,
    rounding, transcendentals, conversions), each a thin shell over `Num`, and the three
    that return two values (`floor/`, `truncate/`, `exact-integer-sqrt`)
  - `src/rt/pairs.rs`, `src/rt/vectors.rs` - Pair and vector opcode semantics
  - `src/rt/equal.rs` - `eqv?` and the worklist-driven non-cyclic `equal?`
  - `src/rt/write.rs` - The printer: `display`/`write` styles, worklist-driven
  - `src/rt/dynamic.rs` - The wind and handler lists' natives and opcode semantics
    (`WINDPUSH`/`WINDPOP`/`HANDLERPUSH`/`HANDLERPOP`, the `%winds` family)
  - `src/rt/errors.rs` - Error objects: construction from a `VmError`, the accessors,
    `%uncaught`, and what an uncaught object says
  - `src/rt/prims.rs` - The `PRIMCALL` native-function table (`PrimTable`, `NativeCtx`)
    and the core primitive set, each also installed as a `NativeProc` global under its
    reserved alias and, unless `%`-named, its public name; the numeric natives follow it in
    the table, then the many-valued ones, the list natives, the cell natives and the
    dynamic-state natives. A native is `NativeImpl::One` or `NativeImpl::Many`
- `src/prelude.scm` - The Scheme half of the runtime (M7): `call-with-values`, `apply`,
  `map`, `for-each`, `call/cc`, `dynamic-wind`, `with-exception-handler`, `raise`,
  `raise-continuable`, `error` and `make-parameter`, compiled in prelude mode into a
  private namespace when a `Vm` is built
- `src/compiler/` - The M3 compiler (decision C: no CPS, no ANF)
  - `src/compiler/ir.rs` - Lowering `Expr` → typed Core IR; owns syntax, form arities, and
    keyword shadowing (a lexical binding hides a special form), including the `guard`,
    `parameterize` and `let-values` lowerings over the prelude's aliases
  - `src/compiler/boxing.rs` - The pass between lowering and codegen that decides which
    variables live in heap cells (assigned, or a `letrec`-family binding captured before
    it is initialized)
  - `src/compiler/emit.rs` - Destination-register + mode codegen (a value, an effect or a
    tail, three ways) over a Lua-style `Func` register allocator; primitive inlining,
    `ADDI` peephole, jump patching
- `src/disasm.rs` - The disassembler; its text output is the frozen test surface for all
  bytecode (tests snapshot it and never assert on raw bytes)
- `src/cli.rs` - clap-derived argument parser
- `src/repl.rs` - The REPL: parse → eval → `write` each form's value
- `tests/gc_drop.rs` - Global-allocator proof that sweeping runs `Drop`, not just `dealloc`
- `tests/disasm.rs` - `insta` snapshots of the spec §6 compilations (§6.2 and §6.3 are the
  compiler's own output, assembled by hand) plus all-opcode and malformed-input listings
  (snapshots in `tests/snapshots/`)
- `tests/compile.rs` - `insta` snapshots of *compiler* output and of the prelude's control
  procedures, as disassembly text
- `tests/eval.rs` - End-to-end tests: the M3 exit criteria in executable form (constant
  frame-depth tail calls, bignum promotion, safepoint survival, typed errors)
- `tests/control.rs` - End-to-end tests of M7: multiple values, continuations and the
  store, `dynamic-wind` and error-time unwinding, exceptions and `guard`, parameters, and
  stack overflow as a catchable error
- `tests/support/` - Helpers the integration test crates share
- `tests/r7rs_progress.rs` - The incremental, error-tolerant conformance driver over the
  suite: splits top-level forms textually, evaluates what compiles, tallies a score, and
  gates on both a passing floor (`MIN_PASSED`) and an exact count of known failures
  (`KNOWN_FAILED`)
- `tests/chibi_diff.rs` - The non-gating proptest differential of the numeric tower against
  `chibi-scheme`; its `DIVERGENCES` table records where chibi is wrong or extends R7RS
- `tests/r7rs_suite/r7rs.scm` - R7RS compliance test suite (driven by `r7rs_progress`)
- `ruse-bytecode-spec.md` - **RBC-1**, the target bytecode ISA (Lua-style register VM); the implementation goal
- Project uses Nix flakes for the development environment

### Current status

M0–M5 and M7 are done: source text goes reader → compiler → verifier → dispatch loop →
value, end to end, with real closures, the full numeric tower and first-class control. The
language slice is `lambda` (fixed, rest-only and dotted parameter lists), `define`
(top-level and internal-as-`letrec*`), `if`, `quote`, `quasiquote` with depth tracking,
`set!` (locals, captures and globals), `begin`, the whole `let` family
(`let`/`let*`/`letrec`/`letrec*`/named `let`/`do`, and `let-values`/`let*-values`/
`define-values` in every formals shape), `and`/`or`/`when`/`unless`/`cond`/`case`, and
117 natives in the `PRIMCALL` table (107 under public names; the 10 `%`-named ones are the
prelude's). Upvalues are Lua-style open→closed cells (`src/value/object.rs::UpvalueCell`,
the VM's open list in `src/vm/mod.rs`); `TAILCALL` reuses frames *and* closes the reused
frame's cells first, so tail recursion — named-`let` and `do` loops included — runs in
constant space with per-iteration captures independent. Fixnum overflow promotes to
bignums, and collections happen only at the dispatch loop's safepoint with the frame
windows, the open-upvalue list, the open block and the wind and handler lists as the root
set. M5 adds the tower in `src/num/`: bignums, reduced rationals, flonums with ±inf/NaN,
and exact and inexact complex numbers, read through the whole §7.1.1 literal grammar
(radix and exactness prefixes, rationals, decimals, polar and rectangular complex),
computed with exact/inexact contagion and printed in radix 2, 8, 10 or 16 (inexact
numbers in radix 10 only); the 56 numeric natives cover R7RS §6.2.6, with `floor/`,
`truncate/` and `exact-integer-sqrt` returning two values since M7. M7 adds multiple
values (`values`, `call-with-values`, `apply`), re-entrant `call/cc`, `dynamic-wind`, the
R7RS exception system (`with-exception-handler`, `raise`, `raise-continuable`, `guard`,
`error` and the error-object procedures, with the VM's own errors catchable, stack overflow
included) and `make-parameter`/`parameterize`, plus `map`, `for-each`, `length`,
`reverse`, `cadr`, `cddr` and `assq`. Still to come: reader breadth (M6), hygienic macros
and libraries (M8), stdlib/ports/conformance (M9). Four opcodes still execute as typed
`Unimplemented` errors, never `unreachable!`: `JMPIDX`, `CADR`, `TYPEP` and `GETLOCALN`.
The suite driver reports 400 passing and 4 failing tests; the four failures are known and
gated exactly. The goal is a bytecode-compiled R7RS implementation targeting the register
VM described in `ruse-bytecode-spec.md`.

### Bytecode invariants (M2)

- **The opcode byte table is frozen** as the `Op` discriminants in `src/bytecode/op.rs`
  (the spec §5 grouped table: `0x00`–`0x3D` with aligned gaps, `0x40`–`0x45` reserved for
  RBC-2). Renumbering is cheap *only* because tests key on disassembly text — never assert
  on raw instruction words.
- **Canonical encodings**: the skip-family `k` flag always lives in field C (including
  `TEST`); fields an opcode does not use must encode as zero; the verifier enforces both.
- **`LOADIMM`'s operand is the `src/value/layout.rs` singleton ordinal** (0=undefined
  1=unspecified 2=`'()` 3=eof 4=`#f` 5=`#t`). There is no second table.
- **Upvalue capture is data, not code**: `CLOSURE` reads the child `Proto`'s `UpvalDesc`
  table (Lua 5.4's pattern); there are no trailing pseudo-instructions.
- **`CADR`'s path byte and `TYPEP`'s selector are deliberately unfrozen** (plan open
  questions 1–2); the verifier passes their C field through unchecked until VM and
  compiler freeze them jointly.
- **A `Proto` is not a heap object.** It is immutable, `Rc`-shared, and acyclic by
  construction; a `Closure` (or, in M3, the VM's root set) is what keeps its constants
  alive, by tracing the whole prototype tree via `Proto::trace_values`.
- The verifier is the trust boundary: the M3 dispatch loop may assume any verified
  prototype's static operands are in bounds, but `JMPIDX`'s computed target is a runtime
  value and must be bounds-checked at execution time.

### Execution invariants (M3)

- **`Heap::collect` is `unsafe fn`** — the ratified answer to the safe-versus-unsafe
  heap-access contract: the *invalidating* operation carries the obligation (the
  `Vec::set_len` shape). The VM's one safepoint (`src/vm/roots.rs`) is its one caller
  inside the interpreter; the contract is that every `Value` read afterwards was
  reachable from the roots, the interner, or the pin stack at the moment of the call.
- **Register windows are complete root sets by construction.** Every register in a
  frame's `[base, base + max_window)` is cleared to `undefined` at frame entry (a frame a
  continuation reinstates takes its registers from the snapshot, which held only words
  live when it was taken, the rest `undefined`), so the root walk traces whole windows
  blindly; stale words from popped deeper frames sit only above every live window,
  unreported and unread. The one thing that can lie past a window is an open block: while
  `VmState::open_top` is set the top frame's range grows to cover it, because a block
  (`(apply + big-list)`) can outgrow the window and a safepoint sits between the
  instruction that leaves it and the one that takes it. Collections happen only at the
  dispatch-loop safepoint; natives run entirely between safepoints and cannot trigger one.
- **Opcode semantics live in `src/rt/`, not in match arms** (habit 2). Dispatch arms
  decode operands, call one `rt::` function, and store the result — nothing more.
- **The dispatch loop never holds a `&mut` slice across a call**: registers are read out
  as `Copy` values by `usize` index and written back after the runtime call returns.
- **Global access is one indirection** through `Globals`' append-only slot vector
  (symbol → slot → value); `GETGLOBAL` never resolves to a direct address (R7RS §5.4).
- **Primitive inlining is licensed, not assumed**: `(+ a b)` compiles to `ADD` (and
  `display` to `PRIMCALL`) only while the name is lexically unbound *and* still the
  pristine boot-time global (`Globals::is_pristine_builtin`). Redefinition revokes the
  licence for every later-compiled form; snapshot `plus_redefined` pins this. So the
  revocation sequences *inside* a top-level `begin` too (R7RS §5.1), `Vm::eval_expr`
  splices one into separate compilation units before compiling.
- **A `NativeProc` heap value names an entry in the per-VM `PrimTable`** — the table owns
  the function pointer and arity, the object just points. `CALL`/`TAILCALL` invoke
  natives framelessly; `PRIMCALL C` indexes the same table, with the index checked at
  execution time (the verifier has no VM to check it against), and delivers exactly one
  value, so a native that returns several (`NativeImpl::Many`) is never `PRIMCALL`-inlined.
  Table order is not frozen while nothing serializes bytecode.
- **Errors are values**: every failure path in the VM, the runtime and the natives is a
  typed `VmErrorKind` (spans attached from `Proto.spans` at the faulting instruction).
  A numeric failure is `DivisionByZero` (an exact zero divisor of `/`, or a zero divisor of
  either exactness for `quotient`/`remainder`/`modulo`; a flonum zero divides the IEEE way
  only under `/`) or `NumericDomain` (an argument outside the function's domain), both
  mapped from `NumError` by `rt::arith::num_err`. Milestone-future opcodes return
  `Unimplemented`; a broken VM invariant returns `Internal` and says it is a ruse bug. No
  `unwrap`, no `unreachable!` — the lint wall makes this a build property.

### Upvalue invariants (M4)

- **An open upvalue names its register by absolute index, never by pointer** — the
  register file is a `Vec` that reallocates. `UpvalueCell.location` is `Some(abs)` while
  open; closing copies the register's value in and clears it. The VM's open list
  (`VmState::open_upvals`) maps index → cell and **is part of the root set**: a cell must
  outlive every closure sharing it, because closing writes to it.
- **Every close point is covered**: explicit `CLOSEUPVALS`/closing `JMP` (emitted only
  where a captured scope falls through non-tail), `RETURN`/`RETURN1` and `TAILCALL`
  (before the argument slide) for frame exit, a never-returning discard and a
  continuation invocation (each closes everything before the stack is replaced), and
  `Vm::execute`'s teardown for error unwinds. No open cell may ever survive its
  register's extent — that is the use-after-free the design exists to prevent.
- **The letrec\* black hole is `undefined` in a cell.** A boxed `letrec`-family binding
  holds `undefined` from scope entry and `%cell-ref` errors as `UninitializedVariable` on
  it; an unboxed one is never captured before it is initialized, and `GETUPVAL` refusing
  `undefined` is the backstop. The compiler statically rejects same-function forward
  references (`PrematureReference`), so the runtime check only fires through captures.
  The compiler does not emit `SETUPVAL`; the VM, verifier and disassembler keep it.
- **Rest arguments are call-entry metadata, not an opcode**: `CALL`/`TAILCALL` cons the
  extras into a list placed in `R[nparams]` after the callee window is sized.

### Numeric tower invariants (M5)

- **`Heap::number` is the one place a `Num` becomes a `Value`**, and `rt::arith::unbox` the
  one way back. It boxes an `Int` through `Heap::integer_from_big`, which demotes to a
  fixnum whenever the integer fits (the fast paths use `Heap::integer` for the same
  reason); `eqv?` and the fast paths key on that canonical representation, and no code
  outside `Heap` allocates a `Bignum`, `Ratnum` or `Compnum`.
- **`Num` constructors canonicalise; only `src/num/` and `rt::arith::unbox` build a variant
  directly.** `Num::rational` and `from_ratio` collapse a ratio over 1 to `Int`,
  `rectangular` collapses an exact-zero imaginary part to a real, and `flo` and
  `inexact_complex` map every NaN to `f64::NAN`'s bits. The structural, bitwise `PartialEq`
  and the heap representation both rely on it.
- **Crate preconditions are guarded in `src/num/`.** The `num-*` crates assert on a zero
  denominator, a radix outside 2..=36, `0 ** -n`; each is checked first and surfaces as a
  `NumError`, so no user datum reaches a crate panic. Ruse itself restricts a radix to 2, 8,
  10 and 16. `num-bigint` stays at 0.4, the release `num-rational` pairs with.
- **One signed-zero convention.** A ±0.0 imaginary part is the real axis for `sqrt`, and
  for `asin` and `acos` where |re| > 1, whatever its sign (on [-1, 1] Kahan's forms run and
  keep it); `atan` follows `num-complex`'s cut, a recorded deviation.
- **An exact zero is the additive identity**: `(+ -0.0 0)` is `-0.0`. `Num::add` and `sub`
  short-circuit an exact zero operand rather than promoting it to `0.0`, and the `ADDI`
  peephole never takes a zero immediate.

### Control invariants (M7)

- **Several values travel as an open block, and every result reaches a caller through
  `Vm::deliver`.** `CALL C=0` and `APPLY` leave a block ending at `VmState::open_top`;
  `CALL`/`TAILCALL`/`PRIMCALL` with `B=0` and `RETURN B=0` consume it, and the verifier
  requires each producer to be followed directly by a consumer and no jump to land on one.
  `deliver` honors the receiving `C`: 0 opens a block, 1 discards any count, 2 wants one
  (none is the unspecified value, two or more is `WrongValueCount`), n≥3 wants exactly
  n−1. A block can run past the top frame's window, so the root walk extends that frame's
  range to `open_top` while one is pending.
- **A variable that is assigned, or a `letrec`-family binding captured before it is
  initialized, lives in a cell.** A continuation copies registers, so a register changed
  after something else could observe it would be rolled back by re-entry; the cell is the
  one place the change is shared. `src/compiler/boxing.rs` decides, `%make-cell`,
  `%cell-ref` and `%cell-set!` (`PRIMCALL`s) do the access, and a register holding a cell
  is never rewritten. Self-recursion, mutually recursive internal procedures, named `let`
  and `do` bind unboxed: when every init from the earliest capture onward is a lambda, no
  call can run between the capture and the initialization.
- **The prelude is compiled into a private namespace, and no native calls Scheme.**
  Definitions and free references in `src/prelude.scm`, and in the lowerings of `guard`,
  `parameterize` and the `let-values` family, go through reserved aliases
  (`globals::alias`: the name behind exactly one space), so redefining `apply` or
  `dynamic-wind` cannot change what control does. The dispatch loop is never re-entered
  from Rust: sequencing a thunk is Scheme, which is what lets a continuation captured
  inside one be copied like any other. **That rests on no reader token producing a symbol
  that starts with a space**; when `|...|` identifiers arrive (M6) the reader or the
  user-mode lowering must refuse one, or user code can name the private aliases.
- **A procedure flagged never-returns discards its caller's stack.** `(%never-returns)` is
  honored in the prelude only; `CALL`/`TAILCALL`/`RAISE` entering such a closure check
  its arity, then close every open cell and empty the frames, registers and open block
  (`Vm::enter_discarding`). `raise` and the closure `call/cc` hands out carry it, so a
  handler or an escape's `after` thunks run with the whole frame budget and
  `StackOverflow` can be raised and caught without reserved headroom.
- **Capture touches no upvalue cell; invocation closes every open cell and re-opens
  none.** `CAPTURECC` copies the registers and frames below the capturing frame plus the
  wind and handler lists. Invoking a continuation closes all open cells, replaces the
  stack, and extends the register file to the widest window end over every restored frame
  (a lower frame can be wider than the one on top). Each `execute` is its own extent: a
  continuation from an earlier top-level form finishes that form, not the program.
- **`winds` and `handlers` are rooted Scheme lists in `VmState`.** A wind record is
  `(before after . handlers-at-entry)`. A failed evaluation is dead but its `after` thunks
  still run: `Vm::unwind_dead_evaluation` loops while the wind list is non-empty,
  entering `%unwind-all` on an empty stack with no handler installed (`VmState::dead_winds`
  holds the list it began from, so `%unwind-to!` can keep the dead evaluation's handlers
  from being offered an `after` thunk's own errors), and gives up only if the list is
  not a pair or `%unwind-all` cannot be entered. The error reported is always the
  original one.
- **A catchable VM error is offered to handlers once.** The VM restarts it on a discarded
  stack through the boot-time `raise`, applied to an error object that carries the
  `VmError`; `VmError::offered` marks the second arrival, which goes straight out.
  `Rejected`, `UnknownNative`, `Unimplemented`, `Internal` and `Uncaught` are never
  offered, so a catch-all `guard` cannot turn a ruse bug into a passing test. `%uncaught`
  returns the original `VmError`, so the embedder sees the kind and span the error had
  before any handler saw it.

### Value and GC invariants (M1)

- `Value` is one 64-bit NaN-boxed word. Doubles are the identity encoding; everything else
  hides under a 3-bit tag in the negative-quiet-NaN region. **Every NaN is canonicalized on
  the way in** — without that, x86-64's indefinite QNaN decodes as a tagged value.
- A `Value` is `!Send`/`!Sync`: it can hold a raw pointer into a thread-local `Heap`.
- `PartialEq` on `Value` is bitwise, which is R7RS `eq?`. It is **not** `eqv?` or `equal?`.
- **Allocation never collects.** A precise collector can only free what a root reports, so a
  collection inside `cons` would reap the caller's un-rooted temporaries. `Heap::collect` is
  called at explicit safepoints; `Heap::should_collect` says when one is due. Native code
  that allocates twice in a row pins across the gap (`src/gc/handle.rs`).
- Roots are declared through the `unsafe trait Trace`. Missing a field there is a
  use-after-free — that is why the trait is `unsafe`.
- Interned symbols are permanent roots, so `eq?` on symbols stays pointer identity.
- Heap objects are reached through `Heap::get`/`get_mut`. The heap borrow gives the returned
  *reference* a correct lifetime — it cannot be held across an allocation or a collection.
  It does **not** prove the `Value` is live: a `Value` is `Copy` with no lifetime, so one
  held across a collection that did not reach it is dangling. Debug builds check that
  against a registry of owned addresses; the permanent fix is an open question in the plan.
- The `GcHeader` tag byte is crate-private and `HeapObject` is sealed. Both guard the same
  thing: the collector decides what an untyped pointer is by reading that tag, so writing it
  from outside would make the sweep reconstruct the wrong `Box`.

## Development Commands

### Build and Run
- `cargo build` - Build the project
- `cargo run` - Run the ruse binary
- `cargo check` - Check code without building

### Testing
- `cargo test` - Run standard tests
- `cargo nextest run` - Run tests with nextest (available in dev environment)
- Disassembly is snapshot-tested with `insta` (`tests/disasm.rs` and `tests/compile.rs`,
  snapshots in `tests/snapshots/`). After an intentional output change, regenerate with
  `INSTA_UPDATE=always cargo test --test disasm --test compile` and review the diff;
  snapshots are committed, so CI and `nix build` fail on drift
- The numeric tower has a non-gating differential against `chibi-scheme`
  (`tests/chibi_diff.rs`). It is `#[ignore]`d and returns early unless `RUSE_CHIBI` is
  set; inside `nix develop`, where `chibi` is on `PATH`, run
  `RUSE_CHIBI=1 cargo test --test chibi_diff -- --ignored --nocapture`. A disagreement
  that no `DIVERGENCES` entry covers is either a ruse bug or a divergence still to be
  justified. CI runs it as an advisory job that never gates a merge

### Code Quality
- `cargo clippy` - Run linting (clippy available in dev environment)
- `cargo fmt` - Format code

### Unsafe code and Miri

`unsafe_code` is **denied for the whole package** in `Cargo.toml`. Five files opt out, and
adding an `unsafe` block anywhere else is a build error rather than a review question:

| File | Why |
|---|---|
| `src/gc/mod.rs` | the collector: raw pointers, tag dispatch, `Box::from_raw` on sweep |
| `src/gc/trace.rs` | the grey worklist, and the `unsafe impl Trace` forwarding impls |
| `src/value/object.rs` | declarations only — `unsafe impl HeapObject`, no unsafe operations |
| `src/vm/roots.rs` | the VM's `unsafe impl Trace` root set, and the safepoint that calls the unsafe `Heap::collect` |
| `tests/gc_drop.rs` | a `GlobalAlloc` implementation is unsafe by definition |

`src/value/mod.rs`, `src/value/layout.rs` and `src/gc/handle.rs` contain no `unsafe` at all;
the latter two say so with `#![forbid(unsafe_code)]`, which cannot be overridden from within.

`clippy::undocumented_unsafe_blocks` is denied, so every `unsafe` block and every
`unsafe impl` must carry a `// SAFETY:` comment justifying it. The comment must begin
literally `SAFETY:` for the lint to see it.

- `nix run .#miri` - Run the library's unit tests (`cargo miri test --lib`; the
  integration tests are not interpreted) under Miri, in **both** aliasing models (Stacked
  Borrows and Tree Borrows), with leak checking on. Extra arguments are forwarded, so
  `nix run .#miri -- gc::tests::cycles` filters. This is what CI's gating Miri job runs.

Miri needs nightly, pinned in `nightly-toolchain.toml`; `flake.nix` and the CI job both read
that file, so a local run and CI use the same compiler. Bump it deliberately alongside the
`rust-overlay` input in `flake.lock`.

Miri reports one *integer-to-pointer cast* advisory at `Value::header_ptr`. That is inherent
to NaN-boxing — strict provenance cannot express packing a pointer into 48 bits of an
integer — so the code uses `expose_provenance`/`with_exposed_provenance_mut` rather than bare
`as` casts, which keeps everything downstream of the cast checkable. `-Zmiri-permissive-provenance`
silences the advisory; do not "fix" it by reaching for strict provenance.

Several tests are Miri-aware: the long-list/deep-chain tests in `gc`, `rt::equal` and
`rt::write` shrink their sizes under `cfg!(miri)` (the full sizes would take hours
interpreted), and the test that deliberately `mem::forget`s a pin scope is
`#[cfg_attr(miri, ignore)]` because Miri's leak checker is correct to flag it. Four
`num::transcend` tests are ignored too: Miri perturbs the results of float transcendentals
(`-Zmiri-deterministic-floats` is not in use), so bitwise assertions on `sin`, `exp` or
`acosh` outputs cannot hold under it. The `num` test that 2^1024 converts to `+inf.0` is
ignored for the same reason: `num-bigint` scales by `powi`, which Miri perturbs as well.
The at-cap `#e1e100000` parse test is ignored because interpreted it takes minutes.

`Vm::new()` compiles and runs `src/prelude.scm` before it returns, which is cheap natively
but dominates a short test interpreted. A lib test that calls no prelude procedure builds
its VM with the test-only `Vm::bare()` instead, which installs the natives and skips the
prelude; a bare VM has no boot-time `raise` or `%unwind-all`, so a runtime error ends the
evaluation as the fault itself and no `after` thunk runs. Keep `Vm::new()` for any test
that needs `map`, `call/cc`, `dynamic-wind`, handlers, `guard`, `parameterize` or the
error-time unwinding, and for the tests that exercise the safepoint, which should see the
real boot-time heap.

### Nix Integration
- `nix develop` - Enter development shell with all dependencies
- `nix build` - Build the project using Nix
- Development shell includes: Rust toolchain, clippy, rust-analyzer, cargo-nextest,
  chibi-scheme (for the numeric differential)

## R7RS Implementation Notes

The project targets the R7RS Scheme specification, compiled to the RBC-1 register
bytecode VM in `ruse-bytecode-spec.md`. The suite in `tests/r7rs_suite/r7rs.scm` is the
conformance target, driven incrementally by `tests/r7rs_progress.rs`: the driver splits
the file into top-level forms textually (the lexer cannot read all of it yet), evaluates
what compiles, skips what errors, and gates on the passing-test tally never going down.

### Roadmap & frozen decisions

The phased implementation plan lives in **`docs/project_plan.org`** (milestones M0–M10, the
eight architecture decisions, and the open spec questions). It supersedes `docs/ROADMAP.md`,
which is kept for the full rationale tables. Ratified decisions that supersede the spec where
they conflict:

- **The opcode set is frozen at 50 real opcodes**, `0x40`–`0x45` reserved for RBC-2. The
  spec's "56 opcodes / nine groups" prose is inconsistent with its own §4 enumeration
  (ten groups, 50 opcodes); §4 is authoritative. Test against disassembly text, not raw
  bytes, so the byte table stays cheap to renumber.
- **R7RS semantics are followed strictly**: exact-rational `DIV` (`(/ 1 3)` ⇒ `1/3`);
  `with-exception-handler` is non-transferring so `raise-continuable` can return (only
  `guard` transfers control — the spec's §4.10 `HANDLERPUSH` control-transfer wording is
  guard-only); inexact `(/ 1.0 0.0)` ⇒ `+inf.0`.

## Error Reporting and Source Tracking

The lexer and parser include comprehensive source span tracking with professional-grade error reporting:

- All tokens and AST nodes track their source spans (byte ranges)
- Errors include precise source locations with beautiful formatting via **miette**
- `SourceFile` provides utilities for line/column mapping and span slicing
- Rich diagnostic output with syntax highlighting, labels, and helpful suggestions
- Spans track byte positions for accurate multi-line error reporting

### Error Types (using thiserror + miette)
- `LexError` - Lexical analysis errors with diagnostic labels and help text
- `ParseError` - Parser errors with contextual information
- Both implement miette's `Diagnostic` trait for rich error display
- Professional error messages with source code highlighting and precise span labeling

### Usage Example
```rust
use ruse::Parser;
use miette::{NamedSource, Result};

fn parse_file(content: &str, filename: &str) -> Result<()> {
    Parser::parse_from_str(content)
        .map_err(|e| miette::Report::new(e)
            .with_source_code(NamedSource::new(filename, content)))?;
    Ok(())
}
```