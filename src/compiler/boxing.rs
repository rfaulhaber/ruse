//! The boxing pass: which local variables live in a heap cell instead of a register.
//!
//! A continuation copies register windows, so a variable whose register changes after
//! something else can observe it would be rolled back when a copy is re-entered, or would
//! disagree with a closure's own view of it. Such a variable is kept in a cell its register
//! points at, and the register is never rewritten once the cell is in place. Two rules
//! decide which variables qualify; this pass runs once over the lowered IR, between
//! lowering and code generation, and records the answer on each binding site.
//!
//! - **(a) Assigned:** a `set!` anywhere in its scope targets the variable.
//! - **(b) A `letrec`-family binding captured before it is initialized:** some lambda,
//!   at any nesting depth, references the binding `j` inside `j`'s own init or an earlier
//!   init of the group. The exception is a window of pure closure creation: when every
//!   init from the *earliest* one that references `j` through `j`'s own is itself a
//!   lambda, no call can run between the capture and the initialization, so `j` stays in
//!   its register. Mutually recursive internal procedures, self-recursive ones, named
//!   `let` and `do` all fall in the exception. The window is judged from the earliest
//!   referencing init, not the latest: a later lambda init referencing `j` does not
//!   excuse an earlier non-lambda one that did.
//!
//! The pass works on the IR rather than on source because named `let` and `do` are
//! already `Ir::LetRec` there, and a lambda that a derived form introduces is visible as
//! one.

use super::CompileError;
use super::ir::{Ir, IrBinding, IrLambda};

/// Decide rules (a) and (b) for every binding in `ir`. An error is a broken invariant of
/// the pass itself, never a property of the program: carrying on would leave bindings
/// unmarked and emit unboxed code that a continuation re-entry silently rolls back.
pub(crate) fn mark_boxed(ir: &mut Ir) -> Result<(), CompileError> {
    Marker::default().walk(ir)
}

/// One name a frame binds, and whether a `set!` has resolved to it.
struct Slot {
    name: String,
    assigned: bool,
}

/// What a `letrec` group needs to know to apply rule (b).
struct Group {
    /// The init being walked; `None` while walking the group's body.
    current: Option<usize>,
    /// `captured_by[i][j]`: a lambda nested in init `i` references binding `j`.
    captured_by: Vec<Vec<bool>>,
}

impl Group {
    fn new(size: usize) -> Self {
        Self {
            current: None,
            captured_by: vec![vec![false; size]; size],
        }
    }

    /// Whether rule (b) boxes binding `j`, given which inits are lambda expressions.
    fn captured_early(&self, j: usize, lambda_inits: &[bool]) -> Result<bool, CompileError> {
        let earliest = (0..=j).find(|&i| {
            self.captured_by
                .get(i)
                .is_some_and(|row| row.get(j) == Some(&true))
        });
        let Some(i) = earliest else {
            return Ok(false);
        };
        let window = lambda_inits
            .get(i..=j)
            .ok_or_else(|| CompileError::Internal {
                detail: "a letrec init window ran past the group in the boxing pass".to_string(),
            })?;
        Ok(!window.iter().all(|&l| l))
    }
}

/// One lexical scope on the walk's stack: a lambda's parameters, a `let`'s bindings or a
/// `letrec` group.
struct Frame {
    slots: Vec<Slot>,
    /// How many lambdas enclosed the scope's own code when it was entered. A reference
    /// made at a greater depth crosses a lambda boundary: it is a capture.
    lambda_depth: usize,
    group: Option<Group>,
}

#[derive(Default)]
struct Marker {
    frames: Vec<Frame>,
    lambda_depth: usize,
}

impl Marker {
    fn walk(&mut self, ir: &mut Ir) -> Result<(), CompileError> {
        match ir {
            Ir::Datum(_) => {}
            Ir::Var(name, _) => self.reference(name),
            Ir::If {
                cond, then, els, ..
            } => {
                self.walk(cond)?;
                self.walk(then)?;
                if let Some(els) = els {
                    self.walk(els)?;
                }
            }
            Ir::Lambda(l) => self.lambda(l)?,
            Ir::Call { head, args, .. } => {
                self.walk(head)?;
                self.walk_all(args)?;
            }
            Ir::Define { value, .. } => self.walk(value)?,
            Ir::Set { name, value, .. } => {
                self.assign(name);
                self.walk(value)?;
            }
            Ir::Begin { body, .. } => self.walk_all(body)?,
            Ir::Let { bindings, body, .. } => self.let_form(bindings, body)?,
            Ir::LetRec { bindings, body, .. } => self.letrec(bindings, body)?,
            Ir::Intrinsic { args, .. } => self.walk_all(args)?,
        }
        Ok(())
    }

    fn walk_all(&mut self, irs: &mut [Ir]) -> Result<(), CompileError> {
        for ir in irs {
            self.walk(ir)?;
        }
        Ok(())
    }

    fn push(&mut self, names: impl IntoIterator<Item = String>, group: Option<Group>) {
        self.frames.push(Frame {
            slots: names
                .into_iter()
                .map(|name| Slot {
                    name,
                    assigned: false,
                })
                .collect(),
            lambda_depth: self.lambda_depth,
            group,
        });
    }

    fn pop(&mut self) -> Result<Frame, CompileError> {
        self.frames.pop().ok_or_else(|| CompileError::Internal {
            detail: "the boxing pass's scope stack was empty at the end of a scope".to_string(),
        })
    }

    /// The innermost frame binding `name`, and the binding's index in it. Within a frame
    /// the last of two equal names wins, as it does in the emitter's lookup.
    fn resolve(&mut self, name: &str) -> Option<(&mut Frame, usize)> {
        self.frames.iter_mut().rev().find_map(|frame| {
            let index = frame.slots.iter().rposition(|s| s.name == name)?;
            Some((frame, index))
        })
    }

    fn assign(&mut self, name: &str) {
        if let Some((frame, index)) = self.resolve(name)
            && let Some(slot) = frame.slots.get_mut(index)
        {
            slot.assigned = true;
        }
    }

    /// A read of `name`. Only a read from inside a lambda, while a `letrec` group is still
    /// evaluating its inits, can see the binding before it is initialized.
    fn reference(&mut self, name: &str) {
        let depth = self.lambda_depth;
        let Some((frame, index)) = self.resolve(name) else {
            return;
        };
        if depth > frame.lambda_depth
            && let Some(group) = &mut frame.group
            && let Some(init) = group.current
            && let Some(slot) = group
                .captured_by
                .get_mut(init)
                .and_then(|row| row.get_mut(index))
        {
            *slot = true;
        }
    }

    fn lambda(&mut self, l: &mut IrLambda) -> Result<(), CompileError> {
        self.lambda_depth += 1;
        self.push(l.params.iter().chain(&l.rest).cloned(), None);
        self.walk_all(&mut l.body)?;
        l.boxed_params = self.pop()?.slots.iter().map(|s| s.assigned).collect();
        self.lambda_depth -= 1;
        Ok(())
    }

    /// A `let`'s inits are outside its scope, so a `set!` in one never reaches its own
    /// bindings.
    fn let_form(
        &mut self,
        bindings: &mut [IrBinding],
        body: &mut [Ir],
    ) -> Result<(), CompileError> {
        for b in bindings.iter_mut() {
            self.walk(&mut b.init)?;
        }
        self.push(bindings.iter().map(|b| b.name.clone()), None);
        self.walk_all(body)?;
        for (b, slot) in bindings.iter_mut().zip(self.pop()?.slots) {
            b.boxed = slot.assigned;
        }
        Ok(())
    }

    fn letrec(&mut self, bindings: &mut [IrBinding], body: &mut [Ir]) -> Result<(), CompileError> {
        self.push(
            bindings.iter().map(|b| b.name.clone()),
            Some(Group::new(bindings.len())),
        );
        for (i, b) in bindings.iter_mut().enumerate() {
            self.set_current_init(Some(i));
            self.walk(&mut b.init)?;
        }
        self.set_current_init(None);
        self.walk_all(body)?;
        let frame = self.pop()?;
        let group = frame.group.ok_or_else(|| CompileError::Internal {
            detail: "a letrec scope lost its group in the boxing pass".to_string(),
        })?;
        let lambda_inits: Vec<bool> = bindings
            .iter()
            .map(|b| matches!(b.init, Ir::Lambda(_)))
            .collect();
        for (j, (b, slot)) in bindings.iter_mut().zip(frame.slots).enumerate() {
            b.boxed = slot.assigned || group.captured_early(j, &lambda_inits)?;
        }
        Ok(())
    }

    fn set_current_init(&mut self, init: Option<usize>) {
        if let Some(group) = self.frames.last_mut().and_then(|f| f.group.as_mut()) {
            group.current = init;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::compiler::ir::lower_toplevel;
    use crate::parser::Parser;

    /// Every binding of `ir` as `(name, boxed)`, in source order.
    fn collect(ir: &Ir, out: &mut Vec<(String, bool)>) {
        match ir {
            Ir::Datum(_) | Ir::Var(..) => {}
            Ir::If {
                cond, then, els, ..
            } => {
                collect(cond, out);
                collect(then, out);
                if let Some(els) = els {
                    collect(els, out);
                }
            }
            Ir::Lambda(l) => {
                let names = l.params.iter().chain(&l.rest);
                out.extend(names.zip(&l.boxed_params).map(|(n, &b)| (n.clone(), b)));
                l.body.iter().for_each(|ir| collect(ir, out));
            }
            Ir::Call { head, args, .. } => {
                collect(head, out);
                args.iter().for_each(|ir| collect(ir, out));
            }
            Ir::Define { value, .. } | Ir::Set { value, .. } => collect(value, out),
            Ir::Begin { body, .. } => body.iter().for_each(|ir| collect(ir, out)),
            Ir::Let { bindings, body, .. } | Ir::LetRec { bindings, body, .. } => {
                for b in bindings {
                    out.push((b.name.clone(), b.boxed));
                    collect(&b.init, out);
                }
                body.iter().for_each(|ir| collect(ir, out));
            }
            Ir::Intrinsic { args, .. } => args.iter().for_each(|ir| collect(ir, out)),
        }
    }

    fn marked_in(src: &str, prelude: bool) -> Vec<(String, bool)> {
        let exprs = Parser::parse_from_str(src).unwrap();
        let mut ir = lower_toplevel(&exprs[0], prelude).unwrap();
        mark_boxed(&mut ir).unwrap();
        let mut out = Vec::new();
        collect(&ir, &mut out);
        out
    }

    fn marked(src: &str) -> Vec<(String, bool)> {
        marked_in(src, false)
    }

    /// The names of the boxed bindings of `src`, in source order.
    fn boxed(src: &str) -> Vec<String> {
        marked(src)
            .into_iter()
            .filter_map(|(name, boxed)| boxed.then_some(name))
            .collect()
    }

    #[test]
    fn the_two_rules() {
        for (src, want) in [
            // Rule (a).
            ("(lambda (x) (set! x 1) x)", vec!["x"]),
            ("(lambda (x . r) (set! r 1) x)", vec!["r"]),
            ("(let ((a 1) (b 2)) (set! a 3) (lambda () b))", vec!["a"]),
            ("(let ((n 0)) (lambda () (set! n (+ n 1)) n))", vec!["n"]),
            ("(let ((x 1)) (let ((x 2)) (set! x 3)) x)", vec!["x"]),
            // Rule (b): captured before initialization, with a non-lambda in the window.
            ("(letrec* ((x (begin (f (lambda () x)) 42))) x)", vec!["x"]),
            ("(letrec ((x (list (lambda () x)))) x)", vec!["x"]),
            (
                "(letrec* ((f (lambda () y)) (z (g)) (y (lambda () 1))) f)",
                vec!["y"],
            ),
            // The window is judged from the earliest referencing init.
            (
                "(letrec* ((a (list (lambda () x))) (b (lambda () x)) (x (lambda () 1))) x)",
                vec!["x"],
            ),
            // Pure closure-creation windows stay in registers.
            (
                "(letrec ((even? (lambda (n) (odd? n))) (odd? (lambda (n) (even? n)))) even?)",
                vec![],
            ),
            ("(let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i))", vec![]),
            ("(do ((i 0 (+ i 1))) ((= i 3) i))", vec![]),
            ("(lambda () (define (f) (g)) (define (g) 1) (f))", vec![]),
            // A reference from a later init or the body never boxes.
            ("(letrec* ((x 1) (f (lambda () x))) (f))", vec![]),
            // The let-values family binds through lambdas and hidden bindings of its own.
            ("(let-values (((a b) (f))) (set! a 1) b)", vec!["a"]),
            ("(let*-values (((a . r) (f))) (set! r 1) a)", vec!["r"]),
            (
                "(lambda () (define-values (a b) (f)) (set! a 1) b)",
                vec!["a"],
            ),
        ] {
            assert_eq!(boxed(src), want, "{src}");
        }
    }

    /// An intrinsic's operands are ordinary expressions: a lambda or `set!` inside one
    /// counts.
    #[test]
    fn intrinsic_operands_are_walked() {
        let src = "(let ((x 1)) (%wind-push (lambda () (set! x 2)) (lambda () x)))";
        let boxed: Vec<_> = marked_in(src, true)
            .into_iter()
            .filter_map(|(name, boxed)| boxed.then_some(name))
            .collect();
        assert_eq!(boxed, ["x"]);
    }

    /// A broken invariant of the pass is an internal compile error, not a silent "box
    /// nothing".
    #[test]
    fn a_broken_invariant_is_an_internal_error() {
        assert!(matches!(
            Marker::default().pop(),
            Err(CompileError::Internal { .. })
        ));
        let mut group = Group::new(2);
        group.captured_by[0][1] = true;
        assert!(matches!(
            group.captured_early(1, &[true]),
            Err(CompileError::Internal { .. })
        ));
    }

    /// Name resolution is lexical: an assignment marks the innermost binding of its name
    /// and no other.
    #[test]
    fn an_assignment_marks_only_the_innermost_binding() {
        assert_eq!(
            marked("(let ((x 1)) (let ((x 2)) (set! x 3)) x)"),
            [("x".to_string(), false), ("x".to_string(), true)]
        );
    }
}
