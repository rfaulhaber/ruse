//! Helpers shared by the integration test crates: a VM over a capture buffer, and thin
//! wrappers that evaluate source text and either panic with context or hand back what a
//! test asserts on. Each test crate uses a different subset.

#![allow(dead_code)]

use std::cell::RefCell;
use std::io::Write;
use std::rc::Rc;

use ruse::{RuseError, Value, Vm, VmErrorKind};

/// A capture buffer the test can read after handing the VM its writer.
#[derive(Clone, Default)]
pub struct Sink(Rc<RefCell<Vec<u8>>>);

impl Write for Sink {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.0.borrow_mut().extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

impl Sink {
    pub fn text(&self) -> String {
        String::from_utf8(self.0.borrow().clone()).unwrap()
    }
}

pub fn vm() -> Vm {
    Vm::with_output(Box::new(Sink::default()))
}

pub fn eval(vm: &mut Vm, src: &str) -> Value {
    match vm.eval_str(src) {
        Ok(v) => v,
        Err(e) => panic!("eval of {src:?} failed: {e}"),
    }
}

/// Evaluate and print with `write`, so a test can assert on the R7RS spelling of a value.
pub fn show(vm: &mut Vm, src: &str) -> String {
    let v = eval(vm, src);
    ruse::rt::write::value_to_string(vm.heap(), v, ruse::rt::write::Style::Write)
}

pub fn eval_err(vm: &mut Vm, src: &str) -> RuseError {
    match vm.eval_str(src) {
        Ok(v) => panic!("eval of {src:?} unexpectedly produced {v:?}"),
        Err(e) => e,
    }
}

pub fn vm_kind(e: &RuseError) -> &VmErrorKind {
    match e {
        RuseError::Vm(e) => &e.kind,
        other => panic!("expected a runtime error, got {other}"),
    }
}

pub fn fix(n: i64) -> Value {
    Value::fixnum(n).unwrap()
}
