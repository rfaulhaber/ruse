//! End-to-end tests of M7's first-class control: multiple values, the prelude, continuations
//! and the store, `dynamic-wind` and error-time unwinding, exceptions and `guard`, and
//! parameters.

// Integration tests are separate crates, so the crate-root `cfg_attr(test, allow(...))` in
// the library does not reach them. Asserting with `unwrap`, and panicking with context in
// the helpers, is the point of a test.
#![allow(clippy::unwrap_used, clippy::panic)]

mod support;
use support::*;

use std::rc::Rc;

use ruse::rt::prims::NativeCtx;
use ruse::{Insn, Op, Proto, RuseError, Value, Vm, VmError, VmErrorKind};

fn fixnums(vm: &Vm) -> Vec<i64> {
    vm.last_values()
        .iter()
        .filter_map(|v| v.as_fixnum())
        .collect()
}

/// `fixnums` drops a non-fixnum, so `(values)` expecting `[]` would also pass for
/// `[unspecified]`; the raw count closes that gap.
fn assert_values(vm: &Vm, want: &[i64], src: &str) {
    assert_eq!(fixnums(vm), want, "{src}");
    assert_eq!(vm.last_values().len(), want.len(), "{src}");
}

#[test]
fn many_valued_natives_deliver_every_value() {
    let mut vm = vm();
    for (src, want) in [
        ("(values 1 2 3)", vec![1, 2, 3]),
        ("(values)", vec![]),
        ("(floor/ 7 2)", vec![3, 1]),
        ("(floor/ -7 2)", vec![-4, 1]),
        ("(truncate/ -7 2)", vec![-3, -1]),
        ("(exact-integer-sqrt 17)", vec![4, 1]),
    ] {
        eval(&mut vm, src);
        assert_values(&vm, &want, src);
    }
    assert!(eval(&mut vm, "(values)").is_unspecified());
}

#[test]
fn many_valued_natives_obey_value_counts_and_keep_their_errors() {
    let mut vm = vm();
    assert_eq!(
        vm_kind(&eval_err(&mut vm, "(+ 1 (values 2 3))")),
        &VmErrorKind::WrongValueCount {
            expected: 1,
            got: 2
        }
    );
    assert_eq!(show(&mut vm, "(+ 1 (values 2))"), "3");
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(floor/ 1 0)")),
        VmErrorKind::DivisionByZero { .. }
    ));
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(exact-integer-sqrt -1)")),
        VmErrorKind::NumericDomain { .. }
    ));
}

#[test]
fn many_valued_natives_deliver_through_every_call_shape() {
    let mut vm = vm();
    // Tail call from a closure: the values pass straight through to its caller.
    eval(&mut vm, "(define (split n) (floor/ n 3))");
    eval(&mut vm, "(split 10)");
    assert_values(&vm, &[3, 1], "(split 10)");
    // Reached from a real caller frame, the same tail call meets that caller's context.
    assert_eq!(
        vm_kind(&eval_err(&mut vm, "(+ 1 (split 10))")),
        &VmErrorKind::WrongValueCount {
            expected: 1,
            got: 2
        }
    );
    assert_eq!(show(&mut vm, "((lambda () (split 10) 'ok))"), "ok");
    // First-class: a native reached through a variable is called, not inlined.
    eval(&mut vm, "(let ((f values)) (f 4 5))");
    assert_values(&vm, &[4, 5], "(let ((f values)) (f 4 5))");
    // For effect: a context that discards its values takes any number of them.
    assert_eq!(show(&mut vm, "(begin (values 1 2 3) 'done)"), "done");
}

#[test]
fn effect_position_accepts_any_number_of_values() {
    let mut vm = vm();
    for (src, want) in [
        ("((lambda () (values 1 2) 'ok))", "ok"),
        ("((lambda () (values) 'ok))", "ok"),
        ("((lambda (p) (if p (values 1 2) (values)) 'ok) #t)", "ok"),
        ("((lambda () (let ((x 1)) (values x x)) 'ok))", "ok"),
        ("((lambda () (define x 1) (values x x) 'ok))", "ok"),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn call_with_values_and_apply() {
    let mut vm = vm();
    for (src, want) in [
        ("(call-with-values (lambda () (values 1 2)) +)", "3"),
        ("(call-with-values * -)", "-1"),
        ("(call-with-values (lambda () (values)) list)", "()"),
        ("(apply + '())", "0"),
        ("(apply + 1 2 '(3 4))", "10"),
        ("(apply apply (list + (list 1 2)))", "3"),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn apply_and_call_with_values_call_in_tail_position() {
    let mut vm = vm();
    vm.set_frame_limit(50);
    eval(
        &mut vm,
        "(define (a n) (if (= n 0) 'done (apply a (list (- n 1)))))",
    );
    eval(
        &mut vm,
        "(define (c n) (if (= n 0) 'done (call-with-values (lambda () (- n 1)) c)))",
    );
    assert_eq!(show(&mut vm, "(a 100000)"), "done");
    assert_eq!(show(&mut vm, "(c 100000)"), "done");
}

#[test]
fn redefining_a_public_name_does_not_reach_into_the_prelude() {
    let mut vm = vm();
    eval(&mut vm, "(define (values . a) 'hijacked)");
    eval(&mut vm, "(define (apply . a) 'hijacked)");
    assert_eq!(
        show(&mut vm, "(call-with-values (lambda () 5) list)"),
        "(5)"
    );
}

#[test]
fn an_error_inside_the_prelude_points_at_the_users_call() {
    let mut vm = vm();
    let src = "(apply car '(1 2))";
    let RuseError::Vm(e) = eval_err(&mut vm, src) else {
        panic!("not a VM error")
    };
    assert!(matches!(&e.kind, VmErrorKind::WrongArity { name, got: 2, .. } if name == "car"));
    let span = e.span.unwrap();
    assert_eq!((span.offset(), span.len()), (0, src.len()));
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(apply + 1)")),
        VmErrorKind::WrongType { op: "apply", .. }
    ));
}

#[test]
fn an_error_in_a_non_tail_prelude_call_points_at_that_call() {
    let mut vm = vm();
    let src = "(+ 1 (apply car '(1 2)))";
    let RuseError::Vm(e) = eval_err(&mut vm, src) else {
        panic!("not a VM error")
    };
    assert!(matches!(&e.kind, VmErrorKind::WrongArity { name, got: 2, .. } if name == "car"));
    let span = e.span.unwrap();
    assert_eq!(
        &src[span.offset()..span.offset() + span.len()],
        "(apply car '(1 2))"
    );
}

#[test]
fn list_procedures() {
    let mut vm = vm();
    for (src, want) in [
        ("(length '(1 2 3))", "3"),
        ("(reverse '(1 2 3))", "(3 2 1)"),
        ("(cadr '(1 2 3))", "2"),
        ("(cddr '(1 2 3))", "(3)"),
        ("(assq 'b '((a 1) (b 2)))", "(b 2)"),
        ("(assq 'z '((a 1)))", "#f"),
        ("(map (lambda (x) (* x x)) '(1 2 3))", "(1 4 9)"),
        ("(map + '(1 2 3) '(10 20 30))", "(11 22 33)"),
        ("(map + '(1 2) '(10 20 30))", "(11 22)"),
        ("(map car '())", "()"),
        (
            "(let ((acc '())) (for-each (lambda (x y) (set! acc (cons (+ x y) acc))) '(1 2) '(10 20)) acc)",
            "(22 11)",
        ),
        // A callback's values are discarded, however many there are.
        (
            "((lambda () (for-each (lambda (x) (values x x)) '(1 2)) 'ok))",
            "ok",
        ),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(length '(1 . 2))")),
        VmErrorKind::WrongType { op: "length", .. }
    ));
}

#[test]
fn list_procedures_refuse_what_is_not_a_list() {
    let mut vm = vm();
    for (src, op) in [
        ("(reverse 5)", "reverse"),
        ("(cadr '(1))", "cadr"),
        ("(cddr '(1 . 2))", "cddr"),
        ("(assq 'a '(1))", "assq"),
        ("(assq 'a '((a 1) . 2))", "assq"),
    ] {
        let err = eval_err(&mut vm, src);
        let VmErrorKind::WrongType { op: got, .. } = vm_kind(&err) else {
            panic!("{src} is not a type error");
        };
        assert_eq!(*got, op, "{src}");
    }
    eval(&mut vm, "(define cyc (list 1 2 3))");
    eval(&mut vm, "(set-cdr! (cddr cyc) cyc)");
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(length cyc)")),
        VmErrorKind::WrongType { op: "length", .. }
    ));
}

#[test]
fn long_lists_do_not_consume_frames() {
    let mut vm = vm();
    eval(
        &mut vm,
        "(define (ones n acc) (if (= n 0) acc (ones (- n 1) (cons 1 acc))))",
    );
    eval(&mut vm, "(define big (ones 100000 '()))");
    assert_eq!(show(&mut vm, "(length (map (lambda (x) x) big))"), "100000");
    assert_eq!(show(&mut vm, "(apply + big)"), "100000");
    assert_eq!(
        show(
            &mut vm,
            "(let ((n 0)) (for-each (lambda (x) (set! n (+ n x))) big) n)"
        ),
        "100000"
    );
}

#[test]
fn a_wrong_call_to_a_prelude_procedure_names_it_and_points_at_the_call() {
    let mut vm = vm();
    let RuseError::Vm(e) = eval_err(&mut vm, "(map)") else {
        panic!("not a VM error")
    };
    assert!(matches!(&e.kind, VmErrorKind::WrongArity { name, got: 0, .. } if name == "map"));
    assert_eq!(e.span.map(|s| (s.offset(), s.len())), Some((0, 5)));
}

#[test]
fn map_does_not_reach_a_redefined_apply() {
    let mut vm = vm();
    eval(&mut vm, "(define (apply . a) 'hijacked)");
    assert_eq!(show(&mut vm, "(map + '(1 2) '(10 20))"), "(11 22)");
}

#[test]
fn the_let_values_family_binds_every_formals_shape() {
    let mut vm = vm();
    for (src, want) in [
        (
            "(let-values (((a b) (values 1 2)) ((c) (values 3))) (list a b c))",
            "(1 2 3)",
        ),
        (
            "(let-values (((a . r) (values 1 2 3))) (list a r))",
            "(1 (2 3))",
        ),
        ("(let-values ((all (values 1 2))) all)", "(1 2)"),
        ("(let-values () 'ok)", "ok"),
        (
            "(let ((a 'a) (b 'b) (x 'x) (y 'y)) (let*-values (((a b) (values x y)) ((x y) (values a b))) (list a b x y)))",
            "(x y x y)",
        ),
        (
            "(let ((a 'a) (b 'b)) (let-values (((a b) (values b a)) ((c) (values a))) (list a b c)))",
            "(b a a)",
        ),
        (
            "(let*-values (((root rem) (exact-integer-sqrt 32))) (* root rem))",
            "35",
        ),
        ("(let () (define-values () (values)) 'ok)", "ok"),
        ("(let () (define-values (x) (values 1)) x)", "1"),
        ("(let () (define-values x (values 1 2)) (apply + x))", "3"),
        (
            "(let () (define-values (x y . z) (values 1 2 3 4)) (+ x y (car z) (cadr z)))",
            "10",
        ),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    eval(&mut vm, "(define-values (p q . r) (values 1 2 3))");
    assert_eq!(show(&mut vm, "(list p q r)"), "(1 2 (3))");
    assert!(matches!(
        vm_kind(&eval_err(&mut vm, "(let-values (((a b) (values 1))) a)")),
        VmErrorKind::WrongArity { got: 1, .. }
    ));
}

/// The consumer a values-binding form lowers to is named after the form, so a count
/// mismatch reads as the form's own error and not an anonymous procedure's.
#[test]
fn a_values_count_mismatch_names_the_form() {
    let mut vm = vm();
    for (src, want) in [
        (
            "(let-values (((a b) (values 1 2 3))) a)",
            "let-values: expected 2 argument(s), got 3",
        ),
        (
            "(let*-values (((a b) (values 1))) a)",
            "let*-values: expected 2 argument(s), got 1",
        ),
        (
            "(define-values (p q) (values 1 2 3))",
            "define-values: expected 2 argument(s), got 3",
        ),
        (
            "(let () (define-values (p q) (values 1)) p)",
            "define-values: expected 2 argument(s), got 1",
        ),
    ] {
        assert_eq!(vm_kind(&eval_err(&mut vm, src)).to_string(), want, "{src}");
    }
}

/// A single-variable binding takes its init's value as `let` does, and the delivery table
/// gives a context that wants one value the unspecified value when it receives none.
#[test]
fn a_single_variable_binding_given_no_values_is_unspecified() {
    let mut vm = vm();
    assert!(eval(&mut vm, "(let-values (((a) (values))) a)").is_unspecified());
}

#[test]
fn the_let_values_family_is_proof_against_user_redefinitions() {
    let mut vm = vm();
    for name in ["call-with-values", "list", "cons", "car", "cdr"] {
        eval(&mut vm, &format!("(define ({name} . a) 'hijacked)"));
    }
    for (src, want) in [
        ("(let-values (((a b) (values 1 2))) (+ a b))", "3"),
        (
            "(let*-values (((a . r) (values 1 2 3))) (+ a (apply + r)))",
            "6",
        ),
        (
            "(let () (define-values (x y . z) (values 1 2 3 4)) (apply + x y z))",
            "10",
        ),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    eval(&mut vm, "(define-values (p q) (values 5 6))");
    assert_eq!(show(&mut vm, "(+ p q)"), "11");
}

#[test]
fn define_values_binds_globals_and_internal_inits_may_close_over_later_definitions() {
    let mut vm = vm();
    eval(&mut vm, "(define-values (u v) (values 1 2))");
    eval(&mut vm, "(define-values (u v) (values v u))");
    assert_eq!(show(&mut vm, "(list u v)"), "(2 1)");
    eval(&mut vm, "(define-values all (values 7 8 9))");
    assert_eq!(show(&mut vm, "all"), "(7 8 9)");
    assert_eq!(
        show(
            &mut vm,
            "(let () (define-values (f g) (values (lambda () later) (lambda () 2))) (define later 5) (+ (f) (g)))"
        ),
        "7"
    );
}

#[test]
fn malformed_values_formals_are_refused_at_compile_time() {
    let mut vm = vm();
    for src in [
        "(let-values (((a a) (values 1 2))) a)",
        "(let-values (((a) 1) ((a) 2)) a)",
        "(let*-values (((a . a) (values 1 2))) a)",
        "(let-values ((1 (values 1))) 1)",
        "(let-values (((a . 1) (values 1))) a)",
        "(define-values (a a) (values 1 2))",
        "(define-values 1 (values 1))",
        "(let () (define-values (a b) (values 1 2)) (define a 3) a)",
    ] {
        assert!(
            matches!(
                eval_err(&mut vm, src),
                RuseError::Compile(ruse::CompileError::BadSyntax { .. })
            ),
            "{src}"
        );
    }
}

#[test]
fn let_values_inits_do_not_see_the_names_being_bound() {
    let mut vm = vm();
    eval(&mut vm, "(define a 'outer)");
    assert_eq!(
        show(
            &mut vm,
            "(let-values (((a b) (values 1 2)) ((c d) (values a 4))) (list a b c d))"
        ),
        "(1 2 outer 4)"
    );
    // A bound name hides a special form of the same spelling, as it does under `let`.
    assert_eq!(
        show(&mut vm, "(let*-values (((if x) (values list 1))) (if x 2))"),
        "(1 2)"
    );
}

#[test]
fn continuations_escape_and_reenter() {
    let mut vm = vm();
    for (src, want) in [
        ("(+ 1 (call/cc (lambda (k) (+ 10 (k 1)))))", "2"),
        ("(call-with-current-continuation (lambda (k) 5))", "5"),
        (
            "(call/cc (lambda (break) (for-each (lambda (x) (if (< x 0) (break x))) '(1 -2 3)) 'none))",
            "-2",
        ),
        // An assigned variable survives re-entry because it lives in a cell.
        (
            "(let ((count 0)) (let ((k (call/cc (lambda (c) c)))) (set! count (+ count 1)) (if (< count 3) (k k) count)))",
            "3",
        ),
        // Value counts are checked on invocation exactly as on return.
        (
            "(call-with-values (lambda () (call/cc (lambda (k) (k 1 2)))) list)",
            "(1 2)",
        ),
        ("((lambda () (call/cc (lambda (k) (k 1 2))) 'ok))", "ok"),
        ("(begin (call/cc (lambda (k) (k 1 2))) 'ok)", "ok"),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    // The count is wrong at the `call/cc` form, the call site the continuation returns to.
    let src = "(+ 1 (call/cc (lambda (k) (k 1 2))))";
    let RuseError::Vm(e) = eval_err(&mut vm, src) else {
        panic!("not a VM error")
    };
    assert_eq!(
        e.kind,
        VmErrorKind::WrongValueCount {
            expected: 1,
            got: 2
        }
    );
    let form = "(call/cc (lambda (k) (k 1 2)))";
    assert_eq!(
        e.span.map(|s| (s.offset(), s.len())),
        Some((src.find(form).unwrap(), form.len()))
    );
}

#[test]
fn a_continuation_from_an_earlier_form_finishes_that_form() {
    let mut vm = vm();
    eval(&mut vm, "(define k #f)");
    assert_eq!(
        show(&mut vm, "(+ 1 (call/cc (lambda (c) (set! k c) 1)))"),
        "2"
    );
    // The current form is abandoned; the earlier form's value is this evaluation's result.
    assert_eq!(show(&mut vm, "(k 10)"), "11");
    assert_eq!(show(&mut vm, "((lambda () (k 20) 'unreached))"), "21");
    // Each form of a top-level begin is its own extent, so evaluation goes on with the next.
    assert_eq!(show(&mut vm, "(begin (k 30) 'next)"), "next");
    assert_eq!(show(&mut vm, "(+ 1 1)"), "2");
}

#[test]
fn call_cc_calls_its_argument_in_tail_position() {
    let mut vm = vm();
    vm.set_frame_limit(50);
    eval(
        &mut vm,
        "(define (loop n) (if (= n 0) 'done (call/cc (lambda (k) (loop (- n 1))))))",
    );
    assert_eq!(show(&mut vm, "(loop 100000)"), "done");
}

#[test]
fn the_store_survives_reentry() {
    for (src, want) in [
        (
            "(define kk #f) (define stash '()) \
             (define (test) \
               (letrec* ((x (begin \
                              (call/cc (lambda (k) (set! kk k))) \
                              (set! stash (cons (lambda () x) stash)) \
                              (if (null? (cdr stash)) (kk #f)) \
                              42))) \
                 (map (lambda (f) (f)) stash))) \
             (test)",
            "(42 42)",
        ),
        (
            "(define k #f) (define log '()) \
             (let ((a 0) (b (call/cc (lambda (c) (set! k c) 0)))) \
               (set! a (+ a 1)) (set! log (cons a log)) \
               (if (< b 2) (k (+ b 1)))) \
             log",
            "(1 1 1)",
        ),
        (
            "(define (t) (let ((x 0) (k #f) (n 0)) (let ((get (lambda () x))) \
               (call/cc (lambda (c) (set! k c))) (set! x (+ x 1)) (set! n (+ n 1)) \
               (if (< n 3) (k #f)) (list x (get))))) (t)",
            "(3 3)",
        ),
        (
            "(define (t) (define k #f) (define n 0) (define (f) (g)) (define (g) n) \
               (call/cc (lambda (c) (set! k c))) (set! n (+ n 1)) (if (< n 3) (k #f)) (f)) (t)",
            "3",
        ),
        (
            "(define kmid #f) (define r1 #f) \
             (let ((r (map (lambda (x) (call/cc (lambda (k) (if (= x 2) (set! kmid k)) x))) '(1 2 3)))) \
               (if r1 (list r1 r) (begin (set! r1 r) (kmid 10))))",
            "((1 2 3) (1 10 3))",
        ),
        (
            "(define k #f) (define n 0) (define log '()) \
             (define (run) \
               (for-each (lambda (x) (call/cc (lambda (c) (if (= x 2) (set! k c)))) (set! log (cons x log))) '(1 2 3)) \
               (set! n (+ n 1)) (if (< n 2) (k #f)) (reverse log)) \
             (run)",
            "(1 2 3 2 3)",
        ),
    ] {
        let mut vm = vm();
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn mondo_bizarro_prints_11213() {
    let sink = Sink::default();
    let mut vm = Vm::with_output(Box::new(sink.clone()));
    eval(
        &mut vm,
        "(define (mondo-bizarro)
           (let ((k (call/cc (lambda (c) c))))
             (display 1)
             (call/cc (lambda (c) (k c)))
             (display 2)
             (call/cc (lambda (c) (k c)))
             (display 3)))
         (mondo-bizarro)",
    );
    assert_eq!(sink.text(), "11213");
}

const NOTE: &str = "(define log '()) (define (note x) (set! log (cons x log)))";

fn internal_fault(_: &mut NativeCtx<'_>, _: &[Value]) -> Result<Value, VmError> {
    Err(VmError::new(VmErrorKind::Internal {
        detail: "test".to_string(),
    }))
}

#[test]
fn after_thunks_run_when_an_evaluation_fails() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    // The inner after thunk fails too: the outer one still runs, and the first error is the
    // one reported.
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () (note 'in1))
           (lambda () (dynamic-wind (lambda () (note 'in2))
                        (lambda () (car '()))
                        (lambda () (note 'out2) (vector-ref (make-vector 1 0) 5))))
           (lambda () (note 'out1)))",
    );
    assert!(matches!(
        vm_kind(&e),
        VmErrorKind::WrongType { op: "car", .. }
    ));
    assert_eq!(show(&mut vm, "(reverse log)"), "(in1 in2 out2 out1)");
    // An error that handlers are never offered unwinds the same way.
    vm.register_native("internal-fault", 0, Some(0), internal_fault);
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () #f) (lambda () (internal-fault)) (lambda () (note 'fault-out)))",
    );
    assert!(matches!(vm_kind(&e), VmErrorKind::Internal { .. }));
    assert_eq!(show(&mut vm, "(car log)"), "fault-out");
    // Nothing stays wound for the next evaluation.
    assert_eq!(
        show(
            &mut vm,
            "(dynamic-wind (lambda () #f) (lambda () 'fine) (lambda () #f))"
        ),
        "fine"
    );
}

/// An after thunk that re-enters the extent through a continuation reinstalls the very same
/// wind list, so a body that fails again meets unwinding with the list it had the first time.
#[test]
fn unwinding_continues_when_an_after_thunk_reenters_the_extent() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    let e = eval_err(
        &mut vm,
        "(define k #f) (define n 0)
         (dynamic-wind (lambda () (note 'in))
                       (lambda () (call/cc (lambda (c) (set! k c))) (car '()))
                       (lambda () (note 'out) (if (= n 0) (begin (set! n 1) (k #f)))))",
    );
    assert!(matches!(
        vm_kind(&e),
        VmErrorKind::WrongType { op: "car", .. }
    ));
    assert_eq!(show(&mut vm, "(reverse log)"), "(in out in out)");
}

/// A dead evaluation's handlers must not be offered what its `after` thunks raise, even when
/// an `after` thunk leaves through a continuation and the extents it passes are unwound by
/// `%rewind!` rather than by `%unwind-all`. The inner thunk escapes to a continuation of an
/// earlier evaluation, which unwinds the outer extent; its raise has no handler left, so it
/// ends that unwinding run, and the evaluation still reports the error that killed it.
#[test]
fn a_dead_evaluations_handlers_do_not_see_what_its_after_thunks_raise() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    eval(
        &mut vm,
        "(define esc #f) (call/cc (lambda (c) (set! esc c)))",
    );
    let e = eval_err(
        &mut vm,
        "(with-exception-handler (lambda (e) (note (list 'handler e)) 0) \
           (lambda () \
             (dynamic-wind (lambda () #f) \
               (lambda () \
                 (dynamic-wind (lambda () #f) \
                   (lambda () (raise-continuable 'boom) (car '())) \
                   (lambda () (esc #f)))) \
               (lambda () (raise-continuable 'in-after)))))",
    );
    // The handler is offered the `car` fault and returns from it, which a non-continuable
    // raise reports as an error nobody handles; that is what kills the evaluation.
    assert!(matches!(vm_kind(&e), VmErrorKind::Uncaught { .. }));
    assert!(vm.last_values().is_empty());
    // It saw `boom` and the fault, and never what an after thunk raised.
    assert_eq!(
        show(
            &mut vm,
            "(map (lambda (entry) (if (error-object? (cadr entry)) 'fault (cadr entry))) (reverse log))"
        ),
        "(boom fault)"
    );
}

/// What an `after` thunk installs for itself keeps working while an evaluation unwinds: here
/// the thunk handles a raise from the `after` of an extent it entered itself, and that extent
/// is left by a continuation, so it is unwound by `%rewind!` under its own recorded handlers
/// and not the empty list a dead extent gets.
#[test]
fn unwinding_lets_an_after_thunk_handle_what_its_own_extents_raise() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () #f) \
           (lambda () (car '())) \
           (lambda () \
             (note 'dead-after) \
             (call/cc (lambda (leave) \
               (with-exception-handler (lambda (e) (note (list 'own-handler e)) 0) \
                 (lambda () \
                   (dynamic-wind (lambda () #f) \
                     (lambda () (leave #f)) \
                     (lambda () (raise-continuable 'raised-in-own-extent))))))) \
             (note 'dead-after-done)))",
    );
    assert!(matches!(
        vm_kind(&e),
        VmErrorKind::WrongType { op: "car", .. }
    ));
    assert_eq!(
        show(&mut vm, "(reverse log)"),
        "(dead-after (own-handler raised-in-own-extent) dead-after-done)"
    );
}

#[test]
fn a_failed_evaluation_leaves_no_values_even_when_unwinding_finishes_another() {
    let mut vm = vm();
    eval(&mut vm, "(values 1 2)");
    eval_err(&mut vm, "(car '())");
    assert!(vm.last_values().is_empty());
    // An after thunk that invokes a continuation of an earlier evaluation runs it to
    // completion, and the failed evaluation still reports its own error and no values.
    eval(&mut vm, "(define k #f)");
    assert_eq!(
        show(&mut vm, "(+ 1 (call/cc (lambda (c) (set! k c) 1)))"),
        "2"
    );
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () #f) (lambda () (car '())) (lambda () (k 5)))",
    );
    assert!(matches!(
        vm_kind(&e),
        VmErrorKind::WrongType { op: "car", .. }
    ));
    assert!(vm.last_values().is_empty());
    assert_eq!(show(&mut vm, "(+ 1 1)"), "2");
}

/// `%unwind-all` returns no values, so a continuation captured in an `after` thunk during
/// error-time unwinding finishes that unwinding when a later evaluation re-enters it, and
/// that evaluation yields nothing of the dead one.
#[test]
fn reentering_a_continuation_captured_during_unwinding_yields_no_values() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    eval(&mut vm, "(define ku #f)");
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () (note 'in1))
           (lambda () (dynamic-wind (lambda () (note 'in2))
                        (lambda () (car '()))
                        (lambda () (call/cc (lambda (k) (set! ku k))) (note 'out2))))
           (lambda () (note 'out1)))",
    );
    assert!(matches!(
        vm_kind(&e),
        VmErrorKind::WrongType { op: "car", .. }
    ));
    assert_eq!(show(&mut vm, "(reverse log)"), "(in1 in2 out2 out1)");
    eval(&mut vm, "(set! log '())");
    eval(&mut vm, "(ku 'again)");
    assert!(vm.last_values().is_empty());
    // Re-entry rewinds into the outer extent, finishes the interrupted thunk, then leaves it.
    assert_eq!(show(&mut vm, "(reverse log)"), "(in1 out2 out1)");
}

#[test]
fn popping_an_empty_wind_list_is_a_rejection() {
    let proto = Proto {
        code: vec![
            Insn::iabc(Op::WindPop, 0, 0, 0),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ],
        max_window: 1,
        ..Proto::default()
    };
    let e = vm().execute(Rc::new(proto)).unwrap_err();
    assert_eq!(
        e.kind,
        VmErrorKind::Rejected {
            message: "WINDPOP with nothing to pop".to_string()
        }
    );
}

#[test]
fn popping_an_empty_handler_list_is_a_rejection() {
    let proto = Proto {
        code: vec![
            Insn::iabc(Op::HandlerPop, 0, 0, 0),
            Insn::iabc(Op::Return1, 0, 0, 0),
        ],
        max_window: 1,
        ..Proto::default()
    };
    let e = vm().execute(Rc::new(proto)).unwrap_err();
    assert_eq!(
        e.kind,
        VmErrorKind::Rejected {
            message: "HANDLERPOP with nothing to pop".to_string()
        }
    );
}

#[test]
fn dynamic_wind_orders_its_thunks() {
    for (src, want) in [
        (
            "(dynamic-wind (lambda () (note 'in)) (lambda () (note 'body)) (lambda () (note 'out))) (reverse log)",
            "(in body out)",
        ),
        (
            "(call-with-values (lambda () (dynamic-wind (lambda () #f) (lambda () (values 1 2)) (lambda () #f))) list)",
            "(1 2)",
        ),
        // Escaping leaves the extents innermost first.
        (
            "(call/cc (lambda (k) (dynamic-wind (lambda () (note 'in1)) \
               (lambda () (dynamic-wind (lambda () (note 'in2)) (lambda () (k 'x)) (lambda () (note 'out2)))) \
               (lambda () (note 'out1))))) (reverse log)",
            "(in1 in2 out2 out1)",
        ),
        // R7RS §6.10: re-entering an extent runs its before thunk again.
        (
            "(let ((path '()) (c #f)) \
               (let ((add (lambda (s) (set! path (cons s path))))) \
                 (dynamic-wind (lambda () (add 'connect)) \
                               (lambda () (add (call/cc (lambda (c0) (set! c c0) 'talk1)))) \
                               (lambda () (add 'disconnect))) \
                 (if (< (length path) 4) (c 'talk2) (reverse path))))",
            "(connect talk1 disconnect connect talk2 disconnect)",
        ),
        // A continuation captured in a before thunk lies outside the extent, so re-entering
        // it enters the whole extent again.
        (
            "(define k #f) (define n 0) \
             (define (run) \
               (dynamic-wind (lambda () (call/cc (lambda (c) (if (not k) (set! k c)))) (note 'before)) \
                             (lambda () (note 'body)) \
                             (lambda () (note 'after))) \
               (set! n (+ n 1)) (if (< n 2) (k #f)) (reverse log)) \
             (run)",
            "(before body after before body after)",
        ),
        // One captured in an after thunk belongs to the outer extent too: re-entering it
        // finishes the thunk without running the before thunk again.
        (
            "(define k #f) (define n 0) \
             (define (run) \
               (dynamic-wind (lambda () (note 'before)) \
                             (lambda () (note 'body)) \
                             (lambda () (call/cc (lambda (c) (if (not k) (set! k c)))) (note 'after))) \
               (set! n (+ n 1)) (if (< n 2) (k #f)) (reverse log)) \
             (run)",
            "(before body after after)",
        ),
        // Jumping between sibling extents that share an outer one leaves only the sibling
        // and enters only the other; the shared extent is never exited.
        (
            "(define k #f) \
             (define (ext name thunk) \
               (dynamic-wind (lambda () (note (list 'in name))) thunk (lambda () (note (list 'out name))))) \
             (ext 'o (lambda () \
               (ext 'a (lambda () (call/cc (lambda (c) (set! k c))))) \
               (ext 'b (lambda () (if k (let ((k2 k)) (set! k #f) (k2 #f))))))) \
             (reverse log)",
            "((in o) (in a) (out a) (in b) (out b) (in a) (out a) (in b) (out b) (out o))",
        ),
    ] {
        let mut vm = vm();
        eval(&mut vm, NOTE);
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn an_uncaught_raise_says_what_was_raised() {
    let mut vm = vm();
    for (src, want) in [
        ("(raise 42)", "uncaught exception: 42"),
        ("(raise 'boom)", "uncaught exception: boom"),
        ("(raise-continuable \"s\")", "uncaught exception: \"s\""),
        ("(error \"bad thing:\" 42 'foo)", "bad thing: 42 foo"),
        ("(error \"no irritants\")", "no irritants"),
        ("(error \"quoted:\" \"str\")", "quoted: \"str\""),
    ] {
        let RuseError::Vm(e) = eval_err(&mut vm, src) else {
            panic!("not a VM error: {src}")
        };
        assert_eq!(e.to_string(), want, "{src}");
        assert_eq!(
            e.span.map(|s| (s.offset(), s.len())),
            Some((0, src.len())),
            "{src}"
        );
    }
    let e = eval_err(
        &mut vm,
        "(with-exception-handler (lambda (e) 0) (lambda () (raise 'boom)))",
    );
    assert!(e.to_string().contains("handler returned"));
    assert_eq!(
        show(
            &mut vm,
            "(call/cc (lambda (k) (with-exception-handler k (lambda () (error \"bad thing:\" 42)))))"
        ),
        "#<error bad thing: 42>"
    );
}

#[test]
fn handlers_and_raises() {
    for (src, want) in [
        (
            "(with-exception-handler (lambda (e) 42) (lambda () (+ (raise-continuable 'oops) 23)))",
            "65",
        ),
        (
            "(with-exception-handler (lambda (e) (values 1 2)) \
               (lambda () (call-with-values (lambda () (raise-continuable 'c)) list)))",
            "(1 2)",
        ),
        // The handler runs with the outer handlers installed.
        (
            "(with-exception-handler (lambda (e) (list 'outer e)) \
               (lambda () (with-exception-handler (lambda (e) (raise-continuable (list 'inner e))) \
                 (lambda () (raise-continuable 'x)))))",
            "(outer (inner x))",
        ),
        (
            "(with-exception-handler (lambda (e) 0) (lambda () 'no-raise))",
            "no-raise",
        ),
        (
            "(call/cc (lambda (k) (with-exception-handler (lambda (e) (k (list 'caught e))) \
               (lambda () (raise 'boom)))))",
            "(caught boom)",
        ),
        // A handler that returns from a non-continuable raise is itself raised to the outer
        // handler.
        (
            "(call/cc (lambda (k) (with-exception-handler (lambda (e) (k (list 'outer (error-object? e)))) \
               (lambda () (with-exception-handler (lambda (e) 0) (lambda () (raise 'boom)))))))",
            "(outer #t)",
        ),
        (
            "(call/cc (lambda (k) (with-exception-handler \
               (lambda (e) (k (list (error-object? e) (error-object-message e) (error-object-irritants e) \
                                    (read-error? e) (file-error? e)))) \
               (lambda () (error \"bad thing:\" 42 'foo)))))",
            "(#t \"bad thing:\" (42 foo) #f #f)",
        ),
        (
            "(list (error-object? 42) (read-error? 42) (file-error? 'x))",
            "(#f #f #f)",
        ),
        // A handler that captures a continuation and is re-entered: the handler list is
        // restored from the raise's own frame, so the second pass sees the same handlers.
        (
            "(define k #f) (define n 0) \
             (define (run) \
               (note (with-exception-handler \
                       (lambda (e) (call/cc (lambda (c) (if (not k) (set! k c)))) (* e 2)) \
                       (lambda () (+ 1 (raise-continuable 5))))) \
               (set! n (+ n 1)) (if (< n 2) (k #f)) (reverse log)) \
             (run)",
            "(11 11)",
        ),
    ] {
        let mut vm = vm();
        eval(&mut vm, NOTE);
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn redefining_the_exception_procedures_does_not_reach_into_the_prelude() {
    let mut vm = vm();
    eval(&mut vm, "(define (raise . a) 'hijacked)");
    eval(&mut vm, "(define (raise-continuable . a) 'hijacked)");
    eval(&mut vm, "(define (with-exception-handler . a) 'hijacked)");
    // `error` still reaches the prelude's own `raise`, not the program's.
    assert_eq!(
        eval_err(&mut vm, "(error \"bad thing:\" 42)").to_string(),
        "bad thing: 42"
    );
}

const CATCH: &str =
    "(define (catch thunk) (call/cc (lambda (k) (with-exception-handler k thunk))))";

#[test]
fn error_objects_are_opaque_values() {
    let mut vm = vm();
    eval(&mut vm, CATCH);
    // `equal?` and `eqv?` on error objects are identity: two raises of the same text are
    // still two raises.
    assert_eq!(
        show(
            &mut vm,
            "(let ((a (catch (lambda () (error \"m\" 1)))) (b (catch (lambda () (error \"m\" 1))))) \
               (list (eq? a a) (equal? a a) (equal? a b) (eqv? a b)))"
        ),
        "(#t #t #f #f)"
    );
    assert_eq!(
        show(&mut vm, "(procedure? (catch (lambda () (error \"m\"))))"),
        "#f"
    );
    // Arithmetic on one is a type error that names it.
    assert_eq!(
        vm_kind(&eval_err(
            &mut vm,
            "(+ 1 (catch (lambda () (error \"m\"))))"
        )),
        &VmErrorKind::WrongType {
            op: "+",
            expected: "a number",
            got: "error object"
        }
    );
    for accessor in ["error-object-message", "error-object-irritants"] {
        let src = format!("({accessor} 42)");
        let err = eval_err(&mut vm, &src);
        let VmErrorKind::WrongType { op, expected, got } = vm_kind(&err) else {
            panic!("{src}: not a type error")
        };
        assert_eq!(
            (*op, *expected, *got),
            (accessor, "an error object", "number")
        );
    }
}

#[test]
fn an_error_object_prints_as_its_description_in_both_styles() {
    let sink = Sink::default();
    let mut vm = Vm::with_output(Box::new(sink.clone()));
    eval(&mut vm, CATCH);
    eval(
        &mut vm,
        "(define e (catch (lambda () (error \"quoted:\" \"str\" 'sym (list 1 \"in\")))))",
    );
    eval(&mut vm, "(display e)");
    eval(&mut vm, "(write e)");
    let want = "#<error quoted: \"str\" sym (1 \"in\")>";
    assert_eq!(sink.text(), format!("{want}{want}"));
    // The description nests: an error object among the irritants prints as itself.
    assert_eq!(
        show(&mut vm, "(catch (lambda () (error \"outer:\" e)))"),
        format!("#<error outer: {want}>")
    );
}

#[test]
fn an_uncaught_raise_inside_dynamic_wind_runs_the_after_thunk_and_is_reported() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () (note 'in)) (lambda () (error \"bad thing:\" 42)) (lambda () (note 'out)))",
    );
    assert_eq!(e.to_string(), "bad thing: 42");
    assert_eq!(show(&mut vm, "(reverse log)"), "(in out)");
}

#[test]
fn with_exception_handler_pops_its_handler_after_a_multi_value_return() {
    let mut vm = vm();
    assert_eq!(
        show(
            &mut vm,
            "(with-exception-handler (lambda (e) 'outer) \
               (lambda () \
                 (call-with-values \
                   (lambda () (with-exception-handler (lambda (e) 'inner) (lambda () (values 1 2)))) \
                   (lambda (a b) (list a b (raise-continuable 'x))))))"
        ),
        "(1 2 outer)"
    );
}

#[test]
fn raise_continuable_restores_the_handler_list_after_a_handler_returns_several_values() {
    let mut vm = vm();
    assert_eq!(
        show(
            &mut vm,
            "(with-exception-handler (lambda (e) (values 1 2)) \
               (lambda () \
                 (call-with-values (lambda () (raise-continuable 'a)) \
                   (lambda (x y) \
                     (list x y (call-with-values (lambda () (raise-continuable 'b)) list))))))"
        ),
        "(1 2 (1 2))"
    );
}

#[test]
fn guard_selects_a_clause_or_reraises() {
    let mut vm = vm();
    for (src, want) in [
        (
            "(guard (e (#t (list 'caught e))) (raise 'boom))",
            "(caught boom)",
        ),
        (
            "(guard (e ((symbol? e) 'sym) ((string? e) 'str)) (raise \"s\"))",
            "str",
        ),
        (
            "(guard (e ((assq 'a e) => cdr) ((assq 'b e))) (raise (list (cons 'a 42))))",
            "42",
        ),
        (
            "(guard (e ((assq 'a e) => cdr) ((assq 'b e))) (raise (list (cons 'b 23))))",
            "(b . 23)",
        ),
        ("(guard (e (else 'other)) (raise 1))", "other"),
        ("(guard (e (#f 'no)) 'fine)", "fine"),
        ("(guard (e) 7)", "7"),
        // A lexical binding of the keyword shadows the form.
        ("((lambda (guard) (guard 1 2)) +)", "3"),
        (
            "(call-with-values (lambda () (guard (e (#t 0)) (values 1 2))) list)",
            "(1 2)",
        ),
        (
            "(guard (e ((error-object? e) (list (error-object-message e) (error-object-irritants e)))) (error \"bad thing:\" 42 'foo))",
            "(\"bad thing:\" (42 foo))",
        ),
        // No clause matches: re-raised to the enclosing guard.
        (
            "(guard (e ((number? e) (* e 2))) (guard (e2 ((string? e2) 'inner)) (raise 21)))",
            "42",
        ),
        // The re-raise is continuable and happens in the dynamic environment of the original raise.
        (
            "(with-exception-handler (lambda (e) 10) (lambda () (guard (e ((string? e) 'no)) (+ 1 (raise-continuable 5)))))",
            "11",
        ),
        // Clause bodies run in the guard's dynamic environment: after thunks first.
        (
            "(let ((log '())) (guard (e (#t (set! log (cons 'handler log)))) (dynamic-wind (lambda () (set! log (cons 'in log))) (lambda () (raise 'x)) (lambda () (set! log (cons 'out log))))) (reverse log))",
            "(in out handler)",
        ),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    let e = eval_err(&mut vm, "(guard (e ((string? e) 'no)) (raise 42))");
    assert_eq!(e.to_string(), "uncaught exception: 42");
    let e = eval_err(&mut vm, "(guard (e) (raise 'x))");
    assert_eq!(e.to_string(), "uncaught exception: x");
}

#[test]
fn a_guard_that_declines_leaves_and_reenters_the_body_extent() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    // Deciding that no clause matches leaves the body's extent, and the re-raise re-enters it.
    assert_eq!(
        show(
            &mut vm,
            "(with-exception-handler (lambda (e) 10) (lambda () (guard (e ((string? e) 'no)) (dynamic-wind (lambda () (note 'in)) (lambda () (+ 1 (raise-continuable 5))) (lambda () (note 'out))))))"
        ),
        "11"
    );
    assert_eq!(show(&mut vm, "(reverse log)"), "(in out in out)");
}

#[test]
fn a_malformed_guard_is_refused_at_compile_time() {
    let mut vm = vm();
    for src in [
        "(guard)",
        "(guard e (#t 1) 2)",
        "(guard () 1)",
        "(guard (1 (#t 1)) 2)",
        "(guard (e (#t 1)))",
        "(guard (e (else 1) (#t 2)) (raise 'x))",
    ] {
        assert!(
            matches!(
                eval_err(&mut vm, src),
                RuseError::Compile(ruse::CompileError::BadSyntax { .. })
            ),
            "{src}"
        );
    }
    // A malformed clause is reported as the guard's, not as a `cond`'s.
    assert!(matches!(
        eval_err(&mut vm, "(guard (e (else 1) (#t 2)) 3)"),
        RuseError::Compile(ruse::CompileError::BadSyntax { form: "guard", .. })
    ));
}

#[test]
fn redefining_the_control_procedures_does_not_reach_into_guard() {
    let mut vm = vm();
    for name in [
        "call/cc",
        "with-exception-handler",
        "raise-continuable",
        "call-with-values",
        "apply",
        "values",
    ] {
        eval(&mut vm, &format!("(define ({name} . a) 'hijacked)"));
    }
    assert_eq!(
        show(
            &mut vm,
            "(guard (e ((symbol? e) (list 'caught e))) (raise 'boom))"
        ),
        "(caught boom)"
    );
    assert_eq!(show(&mut vm, "(guard (e (#t 0)) 1 2)"), "2");
}

#[test]
fn vm_errors_are_error_objects() {
    let mut vm = vm();
    vm.set_frame_limit(200);
    eval(&mut vm, "(define (runaway n) (+ 1 (runaway (+ n 1))))");
    for src in [
        "(no-such-variable)",
        "(car 5)",
        "(/ 1 0)",
        "(exact-integer-sqrt -1)",
        "(5 5)",
        "((lambda (x) x))",
        "(letrec ((x (begin ((lambda () x)) 1))) x)",
        "(vector-ref (make-vector 1 0) 5)",
        "(+ 1 (values 1 2))",
        "(runaway 0)",
    ] {
        // Unhandled, the embedder sees the same typed error as before M7.
        let RuseError::Vm(plain) = eval_err(&mut vm, src) else {
            panic!("{src}")
        };
        assert!(plain.kind.is_catchable() && plain.span.is_some(), "{src}");
        // Declined by every clause, it is still that error.
        let RuseError::Vm(declined) =
            eval_err(&mut vm, &format!("(guard (e ((string? e) 'no)) {src})"))
        else {
            panic!("{src}")
        };
        assert_eq!(declined.kind, plain.kind, "{src}");
        // Caught, it is an error object whose message is the error's text.
        let v = eval(
            &mut vm,
            &format!("(guard (e ((error-object? e) (error-object-message e))) {src})"),
        );
        let got = ruse::rt::write::value_to_string(vm.heap(), v, ruse::rt::write::Style::Display);
        assert_eq!(got, plain.kind.to_string(), "{src}");
    }
}

#[test]
fn stack_overflow_is_catchable() {
    let mut vm = vm();
    vm.set_frame_limit(200);
    eval(&mut vm, NOTE);
    eval(&mut vm, "(define (runaway n) (+ 1 (runaway (+ n 1))))");
    let src = "(guard (e (#t (note 'handler) 'caught))
                 (dynamic-wind (lambda () (note 'in1))
                   (lambda () (dynamic-wind (lambda () (note 'in2)) (lambda () (runaway 0)) (lambda () (note 'out2))))
                   (lambda () (note 'out1))))";
    assert_eq!(show(&mut vm, src), "caught");
    assert_eq!(
        show(&mut vm, "(reverse log)"),
        "(in1 in2 out2 out1 handler)"
    );
    // The same VM overflows and recovers again.
    assert_eq!(
        show(&mut vm, "(guard (e (#t 'again)) (runaway 0))"),
        "again"
    );
    // A handler that overflows is raised to the handler outside it.
    assert_eq!(
        show(
            &mut vm,
            "(guard (outer (#t 'outer)) (with-exception-handler (lambda (e) (runaway 0)) (lambda () (runaway 0))))"
        ),
        "outer"
    );
    // A closure made in a discarded frame still reads its captured variable.
    eval(
        &mut vm,
        "(define saved #f) (define (mk x) (set! saved (lambda () x)) (+ 1 (runaway 0)))",
    );
    assert_eq!(show(&mut vm, "(guard (e (#t (saved))) (mk 42))"), "42");
}

#[test]
fn a_raise_is_caught_at_every_depth() {
    let mut vm = vm();
    vm.set_frame_limit(60);
    // `down` raises in tail position; `down2` raises with work still to do, so its call to
    // `raise` is a non-tail `CALL` that the frame limit must not refuse.
    eval(
        &mut vm,
        "(define (down n) (if (= n 0) (raise 'x) (+ 1 (down (- n 1)))))",
    );
    eval(
        &mut vm,
        "(define (down2 n) (if (= n 0) (+ 1 (raise 'x)) (+ 1 (down2 (- n 1)))))",
    );
    for depth in 0..80 {
        for proc in ["down", "down2"] {
            let src = format!("(guard (e (#t 'caught)) ({proc} {depth}))");
            assert_eq!(show(&mut vm, &src), "caught", "{proc} at depth {depth}");
        }
    }
}

#[test]
fn a_handler_that_returns_from_a_vm_error_reports_at_the_fault() {
    let mut vm = vm();
    let src = "(with-exception-handler (lambda (e) 0) (lambda () (car '())))";
    let RuseError::Vm(e) = eval_err(&mut vm, src) else {
        panic!("not a VM error")
    };
    assert!(matches!(e.kind, VmErrorKind::Uncaught { .. }));
    assert_eq!(
        e.span.map(|s| (s.offset(), s.len())),
        Some((src.find("(car '())").unwrap(), 9))
    );
}

#[test]
fn ruse_faults_are_never_offered_and_unwinding_runs_without_dead_handlers() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    vm.register_native("internal-fault", 0, Some(0), internal_fault);
    for src in [
        "(guard (e (#t 'caught)) (internal-fault))",
        "(with-exception-handler (lambda (e) 'handled) (lambda () (internal-fault)))",
        // The dead evaluation's handler is not offered what an after thunk raises.
        "(with-exception-handler (lambda (e) (note 'dead-handler) 0)
           (lambda () (dynamic-wind (lambda () #f) (lambda () (internal-fault)) (lambda () (raise-continuable 'late)))))",
    ] {
        assert!(
            matches!(vm_kind(&eval_err(&mut vm, src)), VmErrorKind::Internal { .. }),
            "{src}"
        );
    }
    assert_eq!(show(&mut vm, "log"), "()");
    // A guard inside an after thunk works while unwinding, and the original error is reported.
    let e = eval_err(
        &mut vm,
        "(dynamic-wind (lambda () #f) (lambda () (internal-fault))
           (lambda () (note (guard (e (#t 'cleanup-caught)) (vector-ref (make-vector 1 0) 5)))))",
    );
    assert!(matches!(vm_kind(&e), VmErrorKind::Internal { .. }));
    assert_eq!(show(&mut vm, "log"), "(cleanup-caught)");
}

#[test]
fn parameters_bind_convert_and_restore() {
    let mut vm = vm();
    eval(&mut vm, NOTE);
    eval(&mut vm, "(define p (make-parameter 10))");
    eval(
        &mut vm,
        "(define q (make-parameter 5 (lambda (x) (* x 2))))",
    );
    eval(
        &mut vm,
        "(define radix (make-parameter 10 (lambda (x) (if (and (exact-integer? x) (<= 2 x 16)) x (error \"invalid radix\")))))",
    );
    eval(&mut vm, "(define (f n) (number->string n (radix)))");
    for (src, want) in [
        ("(p)", "10"),
        ("(parameterize ((p 20)) (p))", "20"),
        ("(p)", "10"),
        // The converter sees the initial value and each new value, never a restored one.
        ("(list (q) (parameterize ((q 3)) (q)) (q))", "(10 6 10)"),
        (
            "(list (f 12) (parameterize ((radix 2)) (f 12)) (f 12))",
            "(\"12\" \"1100\" \"12\")",
        ),
        // Every value is computed before any parameter changes.
        ("(parameterize ((p 1) (q (p))) (list (p) (q)))", "(1 20)"),
        ("(parameterize () 'empty)", "empty"),
        // Escaping and re-entering a body swaps the binding each way.
        (
            "(define k #f) (define n 0) (define (run) (parameterize ((p 2)) (call/cc (lambda (c) (set! k c))) (note (p))) (note (p)) (set! n (+ n 1)) (if (< n 2) (k #f)) (reverse log)) (run)",
            "(2 10 2 10)",
        ),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    // A body that fails restores its parameter before the next evaluation.
    eval_err(&mut vm, "(parameterize ((p 99)) (car '()))");
    assert_eq!(show(&mut vm, "(p)"), "10");
    assert!(
        eval_err(&mut vm, "(parameterize ((radix 99)) (f 12))")
            .to_string()
            .contains("invalid radix")
    );
    assert_eq!(show(&mut vm, "(radix)"), "10");
}

#[test]
fn a_parameterize_that_fails_part_way_changes_nothing() {
    let mut vm = vm();
    eval(&mut vm, "(define p (make-parameter 10))");
    eval(
        &mut vm,
        "(define radix (make-parameter 10 (lambda (x) (if (and (exact-integer? x) (<= 2 x 16)) x (error \"invalid radix\")))))",
    );
    // A binding whose parameter is not a procedure fails after an earlier one was converted.
    eval_err(&mut vm, "(parameterize ((p 99) (5 1)) 'x)");
    assert_eq!(show(&mut vm, "(p)"), "10");
    assert!(
        eval_err(&mut vm, "(parameterize ((p 1) (radix 99)) 'x)")
            .to_string()
            .contains("invalid radix")
    );
    assert_eq!(show(&mut vm, "(p)"), "10");
    // A body returning several values passes them all through the restore.
    assert_eq!(
        show(
            &mut vm,
            "(call-with-values (lambda () (parameterize ((p 3)) (values 1 2))) list)"
        ),
        "(1 2)"
    );
    assert_eq!(show(&mut vm, "(p)"), "10");
}

#[test]
fn a_parameter_is_restored_at_every_escape_depth() {
    let mut vm = vm();
    vm.set_frame_limit(60);
    eval(&mut vm, "(define p (make-parameter 'outer))");
    eval(
        &mut vm,
        "(define (down n k) (if (= n 0) (k 'escaped) (+ 1 (down (- n 1) k))))",
    );
    for depth in 0..80 {
        let got = show(
            &mut vm,
            &format!(
                "(guard (e (#t 'overflow)) (call/cc (lambda (k) (parameterize ((p 'inner)) (down {depth} k)))))"
            ),
        );
        assert!(
            got == "escaped" || got == "overflow",
            "depth {depth}: {got}"
        );
        assert_eq!(show(&mut vm, "(p)"), "outer", "depth {depth}");
    }
}

#[test]
fn user_redefinitions_do_not_reach_the_prelude_or_the_derived_forms() {
    let mut vm = vm();
    eval(&mut vm, "(define p (make-parameter 1))");
    eval(
        &mut vm,
        "(define real-values values) (define real-raise raise) (define real-wind dynamic-wind)",
    );
    for name in [
        "apply",
        "call-with-values",
        "values",
        "call/cc",
        "call-with-current-continuation",
        "raise",
        "raise-continuable",
        "with-exception-handler",
        "dynamic-wind",
        "error",
        "map",
        "length",
        "reverse",
        "list",
        "car",
        "cdr",
        "cadr",
        "cddr",
    ] {
        eval(&mut vm, &format!("(define ({name} . a) 'hijacked)"));
    }
    for (src, want) in [
        ("(let-values (((a b) (real-values 1 2))) (+ a b))", "3"),
        (
            "(let () (define-values (x y . z) (real-values 1 2 3)) (+ x y))",
            "3",
        ),
        ("(guard (e (#t (+ e 1))) (real-raise 41))", "42"),
        (
            "(guard (e ((string? e) 'no)) (real-values 1 2) 'body)",
            "body",
        ),
        ("(parameterize ((p 2)) (p))", "2"),
        (
            "(real-wind (lambda () #f) (lambda () 'body) (lambda () #f))",
            "body",
        ),
        ("(p)", "1"),
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}

#[test]
fn a_malformed_parameterize_is_refused_at_compile_time() {
    let mut vm = vm();
    for src in [
        "(parameterize)",
        "(parameterize p 1)",
        "(parameterize ((p 1)))",
        "(parameterize (p) 1)",
        "(parameterize ((p)) 1)",
        "(parameterize ((p 1 2)) 3)",
    ] {
        assert!(
            matches!(
                eval_err(&mut vm, src),
                RuseError::Compile(ruse::CompileError::BadSyntax {
                    form: "parameterize",
                    ..
                })
            ),
            "{src}"
        );
    }
}

#[test]
fn a_lexical_binding_shadows_parameterize() {
    let mut vm = vm();
    assert_eq!(
        show(&mut vm, "((lambda (parameterize) (parameterize 1 2)) +)"),
        "3"
    );
}
