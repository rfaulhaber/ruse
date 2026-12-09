//! End-to-end tests of M7's first-class control: multiple values, and the natives that
//! return them.

// Integration tests are separate crates, so the crate-root `cfg_attr(test, allow(...))` in
// the library does not reach them. Asserting with `unwrap`, and panicking with context in
// the helpers, is the point of a test.
#![allow(clippy::unwrap_used, clippy::panic)]

mod support;
use support::*;

use ruse::{Vm, VmErrorKind};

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
    ] {
        assert_eq!(show(&mut vm, src), want, "{src}");
    }
}
