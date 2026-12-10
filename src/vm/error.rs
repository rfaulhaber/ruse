//! Typed runtime errors: every way the VM can refuse to continue.
//!
//! The dispatch loop, the runtime functions in [`crate::rt`], and the native primitives
//! all return these rather than panicking — the lint wall (`unwrap_used`, `panic`) makes
//! "no user program can crash the VM" a build property instead of a review question. The
//! one thing an error may not do is lie: [`VmErrorKind::Internal`] exists so that a broken
//! VM invariant surfaces as itself, never as a misleading user-facing message.

use miette::{Diagnostic, SourceSpan};
use thiserror::Error;

use crate::span::Span;

/// Why execution stopped, plus the source span of the faulting instruction when the
/// prototype kept its debug info ([`Proto::spans`](crate::bytecode::Proto::spans)).
#[derive(Debug, Clone, Error, Diagnostic)]
#[error("{kind}")]
pub struct VmError {
    /// What went wrong.
    pub kind: VmErrorKind,
    /// Where in the source, when known.
    #[label("{kind}")]
    pub span: Option<SourceSpan>,
    /// Whether the handlers have already been offered this error. `%uncaught` sets it on the
    /// error it ends a raise with, so the VM does not offer it a second time on its way out.
    /// It records where the error has been, not what it is, so equality ignores it.
    pub(crate) offered: bool,
}

impl PartialEq for VmError {
    fn eq(&self, other: &Self) -> bool {
        self.kind == other.kind && self.span == other.span
    }
}

impl Eq for VmError {}

impl VmError {
    /// An error with no location yet; the dispatch loop attaches one on the way out.
    pub fn new(kind: VmErrorKind) -> Self {
        Self {
            kind,
            span: None,
            offered: false,
        }
    }

    /// Attach `span` unless a more precise one is already present. Runtime functions
    /// return spanless errors; the dispatch loop knows the faulting instruction and calls
    /// this exactly once, so the innermost location wins.
    #[must_use]
    pub fn with_span(mut self, span: Span) -> Self {
        if self.span.is_none() {
            self.span = Some(SourceSpan::new(span.start.into(), span.len()));
        }
        self
    }
}

impl From<VmErrorKind> for VmError {
    fn from(kind: VmErrorKind) -> Self {
        Self::new(kind)
    }
}

/// The individual failure modes.
#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub enum VmErrorKind {
    #[error("unbound variable `{name}`")]
    UnboundVariable { name: String },
    #[error("{op}: expected {expected}, got {got}")]
    WrongType {
        op: &'static str,
        expected: &'static str,
        got: &'static str,
    },
    /// An exact zero divisor reached `/`, or a zero divisor of either exactness reached
    /// `quotient`, `remainder`, `modulo` or one of their relatives. Only `/` divides a flonum
    /// zero the IEEE way.
    #[error("{op}: division by zero")]
    DivisionByZero { op: &'static str },
    /// A numeric operation received numbers it still has no answer for: a non-integer
    /// where an integer is required, a complex number where a real is, an infinity or NaN
    /// with no exact counterpart. `detail` is
    /// [`NumError::detail`](crate::num::NumError::detail).
    #[error("{op}: {detail}")]
    NumericDomain {
        op: &'static str,
        detail: &'static str,
    },
    #[error("cannot call a {got} as a procedure")]
    NotCallable { got: &'static str },
    #[error("{name}: expected {expected} argument(s), got {got}")]
    WrongArity {
        name: String,
        expected: String,
        got: usize,
    },
    /// A `CALL` that wants an exact number of values (C=2 wants one, C=3 and up want
    /// `C-1`) received another count. Zero values in a C=2 context are the unspecified
    /// value, not this error.
    #[error("expected {expected} value(s), got {got}")]
    WrongValueCount { expected: usize, got: usize },
    #[error("call stack overflow ({limit} frames); deep recursion must be in tail position")]
    StackOverflow { limit: usize },
    /// A captured variable was read while it still held the `letrec*` black hole — a
    /// forward reference inside a `letrec`/`letrec*`/internal-define init region.
    #[error("a letrec (or internal define) variable was used before its initialization")]
    UninitializedVariable,
    #[error("vector index {index} is out of bounds for length {len}")]
    IndexOutOfBounds { index: i64, len: usize },
    #[error("output failed: {message}")]
    Io { message: String },
    /// [`Vm::execute`](crate::vm::Vm::execute) refused the prototype at the trust
    /// boundary: the load-time verifier found it malformed, or a residual obligation
    /// the verifier documents as the VM's (a non-symbol global key) failed at run time.
    /// Reachable only with hand-assembled bytecode — the compiler's output always
    /// verifies and always emits symbol keys.
    #[error("prototype rejected: {message}")]
    Rejected { message: String },
    /// A native-function reference named no entry in this VM's table: a `PRIMCALL` index
    /// the verifier deliberately leaves to the VM, or a
    /// [`NativeProc`](crate::value::object::NativeProc) minted against a different VM's
    /// table. Malformed input, not a ruse bug.
    #[error("native-function index {index} names no entry in this VM's primitive table")]
    UnknownNative { index: u32 },
    /// An opcode or calling-convention feature whose milestone has not landed yet.
    /// Typed rather than `unreachable!` so a hand-assembled prototype degrades into a
    /// diagnostic instead of a crash.
    #[error("{what} is not implemented until {milestone}")]
    Unimplemented {
        what: &'static str,
        milestone: &'static str,
    },
    /// A VM invariant the verifier or the dispatch loop should have made impossible.
    /// Reaching this is a bug in ruse, not in the user's program, and the message says so.
    #[error("internal VM error (this is a ruse bug): {detail}")]
    Internal { detail: String },
    /// A raised object that no handler took. `description` is what
    /// [`describe`](crate::rt::errors::describe) says of it, and is the whole message.
    #[error("{description}")]
    Uncaught { description: String },
}

impl VmErrorKind {
    /// Whether a program's handlers are offered this error. `Rejected`, `UnknownNative`,
    /// `Unimplemented` and `Internal` are ruse's own faults, which no correct program compiled
    /// by ruse can cause: a catch-all `guard` clause would turn a ruse bug into a passing test
    /// with no trace, so they end the evaluation and reach the embedder. `Uncaught` is what a
    /// declined raise already became.
    pub fn is_catchable(&self) -> bool {
        match self {
            Self::UnboundVariable { .. }
            | Self::WrongType { .. }
            | Self::DivisionByZero { .. }
            | Self::NumericDomain { .. }
            | Self::NotCallable { .. }
            | Self::WrongArity { .. }
            | Self::WrongValueCount { .. }
            | Self::StackOverflow { .. }
            | Self::UninitializedVariable
            | Self::IndexOutOfBounds { .. }
            | Self::Io { .. } => true,
            Self::Rejected { .. }
            | Self::UnknownNative { .. }
            | Self::Unimplemented { .. }
            | Self::Internal { .. }
            | Self::Uncaught { .. } => false,
        }
    }

    /// Shorthand used by the dispatch loop and natives.
    pub(crate) fn err<T>(self) -> Result<T, VmError> {
        Err(VmError::new(self))
    }
}

/// Everything that can go wrong between source text and a value: the umbrella error of
/// [`Vm::eval_str`](crate::vm::Vm::eval_str). Each stage's diagnostic passes through
/// transparently, so miette renders the innermost report.
#[derive(Debug, Error, Diagnostic)]
pub enum RuseError {
    #[error(transparent)]
    #[diagnostic(transparent)]
    Parse(#[from] crate::parser::ParseError),
    #[error(transparent)]
    #[diagnostic(transparent)]
    Compile(#[from] crate::compiler::CompileError),
    #[error(transparent)]
    #[diagnostic(transparent)]
    Vm(#[from] VmError),
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn errors_render_their_kind() {
        let e = VmError::new(VmErrorKind::UnboundVariable {
            name: "frobnicate".into(),
        });
        assert_eq!(e.to_string(), "unbound variable `frobnicate`");
        assert_eq!(e.span, None);

        let e = VmError::new(VmErrorKind::DivisionByZero { op: "/" });
        assert_eq!(e.to_string(), "/: division by zero");
        let e = VmError::new(VmErrorKind::WrongValueCount {
            expected: 1,
            got: 2,
        });
        assert_eq!(e.to_string(), "expected 1 value(s), got 2");
        let e = VmError::new(VmErrorKind::NumericDomain {
            op: "exact",
            detail: "no exact representation",
        });
        assert_eq!(e.to_string(), "exact: no exact representation");
    }

    #[test]
    fn catchable_kinds_are_the_designs_left_column() {
        use VmErrorKind::*;
        let catchable = [
            UnboundVariable { name: "x".into() },
            WrongType {
                op: "car",
                expected: "a pair",
                got: "number",
            },
            DivisionByZero { op: "/" },
            NumericDomain {
                op: "exact",
                detail: "no exact representation",
            },
            NotCallable { got: "number" },
            WrongArity {
                name: "f".into(),
                expected: "1".into(),
                got: 2,
            },
            UninitializedVariable,
            IndexOutOfBounds { index: 5, len: 1 },
            Io {
                message: "closed".into(),
            },
            WrongValueCount {
                expected: 1,
                got: 2,
            },
            StackOverflow { limit: 8 },
        ];
        let never_offered = [
            Rejected {
                message: "bad".into(),
            },
            UnknownNative { index: 999 },
            Unimplemented {
                what: "CADR",
                milestone: "later",
            },
            Internal {
                detail: "bug".into(),
            },
            Uncaught {
                description: "uncaught exception: 7".into(),
            },
        ];
        for kind in &catchable {
            assert!(kind.is_catchable(), "{kind:?}");
        }
        for kind in &never_offered {
            assert!(!kind.is_catchable(), "{kind:?}");
        }
    }

    #[test]
    fn the_offered_mark_is_not_part_of_an_errors_identity() {
        let fresh = VmError::new(VmErrorKind::UninitializedVariable);
        let offered = VmError {
            offered: true,
            ..fresh.clone()
        };
        assert_eq!(fresh, offered);
    }

    #[test]
    fn the_innermost_span_wins() {
        let e = VmError::new(VmErrorKind::StackOverflow { limit: 8 })
            .with_span(Span::new(3, 7))
            .with_span(Span::new(0, 100));
        assert_eq!(e.span, Some(SourceSpan::new(3.into(), 4)));
    }
}
