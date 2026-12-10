//! Snapshot tests for the compiler: source in, disassembly text out.
//!
//! Per the frozen testing doctrine, compiled output is asserted as the disassembler's
//! mnemonic text, never as raw instruction words — so the opcode byte table stays cheap
//! to renumber and a codegen regression reads as a legible diff. Every prototype shown
//! here passed the load-time verifier on its way through `compile_only`'s caller path;
//! the separate `verified` test below pins that explicitly for each snippet.

// Integration tests are separate crates, so the crate-root `cfg_attr(test, allow(...))` in
// the library does not reach them. Asserting with `unwrap` is the point of a test.
#![allow(clippy::unwrap_used)]

use ruse::bytecode::verify;
use ruse::disasm::disassemble;
use ruse::value::object::Closure;
use ruse::{Parser, Vm};

/// Every snapshotted snippet, in one place so the verifier test walks the same list.
const SNIPPETS: &[(&str, &str)] = &[
    (
        "fact_tail_recursive",
        "(define (fact n acc) (if (= n 0) acc (fact (- n 1) (* n acc))))",
    ),
    ("comparison_as_value", "(< (car '(1 2)) 3)"),
    (
        "if_with_else_branches",
        "(if (> 2 1) (display \"yes\") (display \"no\"))",
    ),
    (
        "let_with_local_set",
        "(let ((x 1) (y 2)) (set! x (+ x y)) x)",
    ),
    ("begin_sequences_effects", "(begin (display 1) 2)"),
    (
        "quoted_datum_pool",
        "'(1 2.5 \"s\" #\\c #t (nested . pair))",
    ),
    ("addi_peephole", "(define (inc n) (+ n 1))"),
    ("arith_fold", "(+ 1 2 3 4)"),
    ("primcall_with_result", "(equal? (list 1 2) '(1 2))"),
    ("tail_primcall_returns", "(define (say x) (display x))"),
    ("higher_order_heads_stay_calls", "((if #f + *) 3 4)"),
    ("nested_lambdas", "(lambda (x) (lambda (y) 7))"),
    ("set_global_probes_boundness", "(set! x 1)"),
    // The spec §6.2 exit-criterion program: a capture descriptor on the child, and `n`
    // boxed by the parent and read and written through its cell by the child.
    (
        "make_counter_closure",
        "(define (make-counter) (let ((n 0)) (lambda () (set! n (+ n 1)) n)))",
    ),
    // A grandchild reaches the outer binding through the middle lambda's own upvalue:
    // ParentLocal in the middle prototype, ParentUpval in the innermost.
    (
        "capture_through_two_levels",
        "(lambda (x) (lambda () (lambda () x)))",
    ),
    ("variadic_rest_param", "(define (f a . rest) rest)"),
    (
        "internal_defines_are_letrec",
        "(define (h x) (define y (* x 2)) (define (helper n) (+ n y)) (helper 10))",
    ),
    (
        "named_let_compiles_to_tailcall_loop",
        "(let loop ((i 0)) (if (= i 9) i (loop (+ i 1))))",
    ),
    (
        "cond_with_arrow",
        "(cond ((= 1 2) 'no) ('(7) => car) (else 'else))",
    ),
    ("case_dispatches_on_eqv", "(case 3 ((1 2) 'lo) ((3 4) 'hi))"),
    ("and_or_when", "(and 1 (or #f 2) (when #t 3))"),
    ("quasiquote_splice", "`(a ,x ,@(list 1 2))"),
    (
        "rational_and_complex_constants",
        "(list 1/3 1+2i 1e21 #x-10)",
    ),
    ("div_and_quotient_inline", "(list (/ 6 4) (quotient 7 2))"),
    ("effect_position_call", "(lambda (f) (f 1) (f 2))"),
    (
        "let_values_two_formals",
        "(let-values (((a b) (f))) (+ a b))",
    ),
    // An assigned parameter lives in a cell made by the prologue; the closure captures
    // the register holding the cell and reads and writes through it.
    (
        "boxed_capture",
        "(lambda (n) (lambda () (set! n (+ n 1)) n))",
    ),
    // `x` is captured inside its own init, which is not a lambda: a cell holds the black
    // hole from scope entry and the init stores through it.
    (
        "letrec_capture_before_init",
        "(letrec* ((x (begin (f (lambda () x)) 42))) x)",
    ),
    (
        "guard_one_clause",
        "(guard (e ((symbol? e) 'sym)) (raise 'boom))",
    ),
    ("parameterize_one", "(parameterize ((p 1)) (p))"),
];

fn compile_text(vm: &mut Vm, src: &str) -> String {
    let exprs = Parser::parse_from_str(src).unwrap();
    let proto = vm.compile_only(&exprs[0]).unwrap();
    assert_eq!(verify(&proto), Ok(()), "compiled output must verify: {src}");
    disassemble(vm.heap(), &proto)
}

#[test]
fn snapshots() {
    for &(name, src) in SNIPPETS {
        let mut vm = Vm::with_output(Box::new(Vec::new()));
        insta::assert_snapshot!(name, compile_text(&mut vm, src));
    }
}

/// The inlining licence: redefining `+` makes later forms compile it as an honest
/// global call instead of ADD.
#[test]
fn redefinition_revokes_the_inline_licence() {
    let mut vm = Vm::with_output(Box::new(Vec::new()));
    insta::assert_snapshot!("plus_pristine", compile_text(&mut vm, "(+ 10 1)"));
    vm.eval_str("(define + -)").unwrap();
    insta::assert_snapshot!("plus_redefined", compile_text(&mut vm, "(+ 10 1)"));
}

/// `/` and `quotient` inline to `DIV`/`QUOT` under the same licence as `+`.
#[test]
fn division_redefinition_revokes_the_inline_licence() {
    let mut vm = Vm::with_output(Box::new(Vec::new()));
    insta::assert_snapshot!("div_pristine", compile_text(&mut vm, "(/ 6 4)"));
    vm.eval_str("(define / -)").unwrap();
    insta::assert_snapshot!("div_redefined", compile_text(&mut vm, "(/ 6 4)"));
}

/// The prelude's control procedures, listed from the closures a fresh VM binds.
#[test]
fn prelude_listings() {
    let mut vm = Vm::with_output(Box::new(Vec::new()));
    for (snapshot, name) in [
        ("prelude_dynamic_wind", "dynamic-wind"),
        ("prelude_call_cc", "call-with-current-continuation"),
    ] {
        let closure = vm.global(name).unwrap();
        let closure = vm.heap().get::<Closure>(closure).unwrap();
        insta::assert_snapshot!(snapshot, disassemble(vm.heap(), &closure.proto));
    }
}

/// A locally bound name shadows both keywords and primitives.
#[test]
fn lexical_shadowing_compiles_to_calls() {
    let mut vm = Vm::with_output(Box::new(Vec::new()));
    insta::assert_snapshot!(
        "shadowed_keyword_and_prim",
        compile_text(&mut vm, "(let ((if car) (car cdr)) (if (car '(1 2))))")
    );
}
