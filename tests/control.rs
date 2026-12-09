//! End-to-end tests of M7's first-class control: multiple values, and the natives that
//! return them.

// Integration tests are separate crates, so the crate-root `cfg_attr(test, allow(...))` in
// the library does not reach them. Asserting with `unwrap`, and panicking with context in
// the helpers, is the point of a test.
#![allow(clippy::unwrap_used, clippy::panic)]

mod support;
use support::*;

use ruse::{RuseError, Vm, VmErrorKind};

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
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
    assert_eq!(
        vm_kind(&eval_err(&mut vm, "(+ 1 (call/cc (lambda (k) (k 1 2))))")),
        &VmErrorKind::WrongValueCount {
            expected: 1,
            got: 2
        }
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
