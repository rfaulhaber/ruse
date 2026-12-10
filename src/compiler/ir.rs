//! Lowering: the reader's [`Expr`] tree into the typed Core IR.
//!
//! This pass owns *syntax*: special-form recognition, form arity, and the R7RS rule that
//! a lexical binding shadows a syntactic keyword — `(let ((if list)) (if 1 2 3))` calls
//! the variable `if`. To honour that, lowering carries a stack of bound names even though
//! register assignment belongs to the emitter.
//!
//! The core forms are `quote`, `if`, `define`, `set!`, `lambda`, `begin`, `let` and
//! `letrec`/`letrec*`; everything else the M4 slice accepts — `and`, `or`, `when`,
//! `unless`, `cond`, `case`, `let*`, named `let`, `do`, `let-values`/`let*-values`,
//! `define-values`, `guard`, `parameterize`, `quasiquote` — is *derived*: lowered by
//! construction into the core IR, exactly the desugarings R7RS §7.3 writes as macros. M8
//! re-expresses these as a bootstrap `syntax-rules` prelude; until then two hygiene limits
//! are accepted: the generated calls to `cons`/`append`/`list`/`eqv?` resolve like
//! ordinary code (a user rebinding of those names leaks into `quasiquote` and `case`),
//! and `else`/`=>` are matched literally when not lexically bound. Every R7RS keyword of
//! a later milestone is *recognized* and refused with the milestone that will implement
//! it, which reads far better than the unbound-variable error the same head would
//! otherwise produce at runtime.

use crate::ast::Expr;
use crate::span::Span;
use crate::vm::globals::alias;

use super::{CompileError, ss};

/// The typed Core IR (decision C).
pub(crate) enum Ir {
    /// A literal datum: self-evaluating atoms and quoted structure. The emitter builds
    /// the runtime value and pools it.
    Datum(Expr),
    Var(String, Span),
    If {
        cond: Box<Ir>,
        then: Box<Ir>,
        els: Option<Box<Ir>>,
        span: Span,
    },
    Lambda(IrLambda),
    Call {
        head: Box<Ir>,
        args: Vec<Ir>,
        span: Span,
    },
    /// Global definition. Internal definitions become [`Ir::LetRec`]; the one place this
    /// sits inside a lambda is the consumer a top-level `define-values` lowers to.
    Define {
        name: String,
        value: Box<Ir>,
        span: Span,
    },
    Set {
        name: String,
        value: Box<Ir>,
        span: Span,
    },
    Begin {
        body: Vec<Ir>,
        span: Span,
    },
    Let {
        bindings: Vec<IrBinding>,
        body: Vec<Ir>,
        span: Span,
    },
    /// `letrec*` semantics: all names in scope over every init, inits evaluated
    /// left-to-right into black-holed registers. `letrec`, internal defines and the
    /// loops of named `let`/`do` all lower to this.
    LetRec {
        bindings: Vec<IrBinding>,
        body: Vec<Ir>,
        span: Span,
    },
    /// A prelude intrinsic. Only prelude-mode lowering produces one.
    Intrinsic {
        op: Intrinsic,
        args: Vec<Ir>,
        span: Span,
    },
}

/// The forms only the prelude may write: each compiles to an opcode, or to a call shape
/// ordinary application cannot express (a consumer reading the producer's open block).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Intrinsic {
    Capture,
    WindPush,
    WindPop,
    HandlerPush,
    HandlerPop,
    CallWithValues,
    Apply,
}

/// Each intrinsic's spelling in the prelude and its operand count.
const INTRINSICS: &[(&str, Intrinsic, usize)] = &[
    ("%capture", Intrinsic::Capture, 0),
    ("%wind-push", Intrinsic::WindPush, 2),
    ("%wind-pop", Intrinsic::WindPop, 0),
    ("%handler-push", Intrinsic::HandlerPush, 1),
    ("%handler-pop", Intrinsic::HandlerPop, 0),
    ("%call-with-values", Intrinsic::CallWithValues, 2),
    ("%apply", Intrinsic::Apply, 2),
];

/// The prelude-only declaration that opens the body of a procedure that never returns to
/// its caller. It is not an [`Intrinsic`]: it emits nothing, and sets
/// [`Proto::never_returns`](crate::bytecode::Proto::never_returns) instead.
const NEVER_RETURNS: &str = "%never-returns";

/// One binding of a [`Ir::Let`] or [`Ir::LetRec`].
pub(crate) struct IrBinding {
    pub(crate) name: String,
    pub(crate) init: Ir,
    /// Whether the variable lives in a heap cell rather than its register. Lowering leaves
    /// this false; [`boxing::mark_boxed`](super::boxing::mark_boxed) decides.
    pub(crate) boxed: bool,
}

impl IrBinding {
    pub(crate) fn new(name: String, init: Ir) -> Self {
        Self {
            name,
            init,
            boxed: false,
        }
    }
}

pub(crate) struct IrLambda {
    /// The defined name, when `define` sugar supplied one; prototypes carry it for
    /// listings and arity errors.
    pub(crate) name: Option<String>,
    pub(crate) params: Vec<String>,
    /// The rest parameter of a variadic lambda; extra arguments arrive in it as a list.
    pub(crate) rest: Option<String>,
    /// Per parameter, then the rest parameter if any: whether it lives in a heap cell.
    /// Lowering leaves these false; [`boxing::mark_boxed`](super::boxing::mark_boxed)
    /// decides.
    pub(crate) boxed_params: Vec<bool>,
    /// Whether the body opened with the prelude-only `(%never-returns)` declaration.
    pub(crate) never_returns: bool,
    pub(crate) body: Vec<Ir>,
    pub(crate) span: Span,
}

impl IrLambda {
    pub(crate) fn new(
        name: Option<String>,
        params: Vec<String>,
        rest: Option<String>,
        body: Vec<Ir>,
        span: Span,
    ) -> Self {
        let boxed_params = vec![false; params.len() + usize::from(rest.is_some())];
        Self {
            name,
            params,
            rest,
            boxed_params,
            never_returns: false,
            body,
            span,
        }
    }
}

impl Ir {
    pub(crate) fn span(&self) -> Span {
        match self {
            Ir::Datum(e) => e.span(),
            Ir::Var(_, span) => *span,
            Ir::If { span, .. }
            | Ir::Call { span, .. }
            | Ir::Define { span, .. }
            | Ir::Set { span, .. }
            | Ir::Begin { span, .. }
            | Ir::Let { span, .. }
            | Ir::LetRec { span, .. }
            | Ir::Intrinsic { span, .. } => *span,
            Ir::Lambda(l) => l.span,
        }
    }
}

/// Keywords the compiler knows it does not compile yet, and when it will.
fn unsupported_milestone(name: &str) -> Option<&'static str> {
    Some(match name {
        "define-syntax" | "let-syntax" | "letrec-syntax" | "syntax-rules"
        | "define-record-type" | "import" | "include" | "include-ci" | "cond-expand" => "M8",
        "delay" | "delay-force" | "case-lambda" => "M9",
        _ => return None,
    })
}

/// Lower one top-level form. `prelude` is set only for the boot prelude, where the
/// [`Intrinsic`] heads are recognized.
pub(crate) fn lower_toplevel(expr: &Expr, prelude: bool) -> Result<Ir, CompileError> {
    Lowerer {
        prelude,
        ..Lowerer::default()
    }
    .form(expr, true)
}

/// How one internal definition binds, before its value is lowered.
enum DefBody<'a> {
    /// `(define name value)` — also `(define-values (name) value)`.
    Value(&'a Expr),
    /// `(define (name . formals) body...)` sugar.
    Proc {
        params: Vec<String>,
        rest: Option<String>,
        body: &'a [Expr],
    },
    /// The hidden binding a multi-variable `define-values` shares: all the values of
    /// `value`, as one list `(formals... . rest)` — improper when there is a rest formal,
    /// so the rest variable is the list's tail.
    ValuesList {
        formals: Vec<String>,
        rest: Option<String>,
        value: &'a Expr,
    },
    /// One variable of a `define-values`, read out of the hidden list: its `index`th
    /// element, or the tail starting at `index` when `tail` is set.
    ListPick {
        list: String,
        index: usize,
        tail: bool,
    },
}

/// A parsed `define-values`: the variables and the unlowered expression.
struct ValuesDefinition<'a> {
    params: Vec<String>,
    rest: Option<String>,
    value: &'a Expr,
}

impl ValuesDefinition<'_> {
    /// The variable, when there is exactly one: it binds the value directly as `define`
    /// does.
    fn single(&self) -> Option<&String> {
        match (self.params.as_slice(), &self.rest) {
            ([name], None) => Some(name),
            _ => None,
        }
    }
}

/// One parsed `(formals init)` binding of the let-values family, its init not yet lowered.
struct ValuesBinding<'a> {
    params: Vec<String>,
    rest: Option<String>,
    init: &'a Expr,
    span: Span,
}

impl ValuesBinding<'_> {
    /// The variable, when there is exactly one: it binds the init's value directly as
    /// `let` does.
    fn single(&self) -> Option<&String> {
        match (self.params.as_slice(), &self.rest) {
            ([name], None) => Some(name),
            _ => None,
        }
    }

    /// Every variable the formals bind, in order.
    fn names(&self) -> Vec<String> {
        self.params.iter().chain(&self.rest).cloned().collect()
    }
}

struct PendingDef<'a> {
    name: String,
    body: DefBody<'a>,
    span: Span,
}

#[derive(Default)]
struct Lowerer {
    /// Names bound by enclosing binding forms, innermost scope last. Only membership
    /// matters here; the emitter assigns registers.
    scopes: Vec<Vec<String>>,
    /// Counter for compiler-introduced temporaries. Their names start with a space,
    /// which no readable identifier can, so they can never capture user code.
    tmp: usize,
    /// Whether this is the boot prelude, the only source that may use the intrinsics.
    prelude: bool,
}

impl Lowerer {
    fn is_bound(&self, name: &str) -> bool {
        self.scopes
            .iter()
            .any(|scope| scope.iter().any(|n| n == name))
    }

    /// A keyword position: the head is `name`, spelled literally and not shadowed by a
    /// lexical binding. Used for `else` and `=>`, which are auxiliary syntax rather
    /// than special forms.
    fn is_keyword(&self, e: &Expr, name: &str) -> bool {
        matches!(e, Expr::Symbol(s, _) if s == name && !self.is_bound(s))
    }

    fn gensym(&mut self, tag: &str) -> String {
        self.tmp += 1;
        format!(" %{tag}{}", self.tmp)
    }

    fn with_scope<T>(
        &mut self,
        names: Vec<String>,
        f: impl FnOnce(&mut Self) -> Result<T, CompileError>,
    ) -> Result<T, CompileError> {
        self.scopes.push(names);
        let result = f(self);
        self.scopes.pop();
        result
    }

    /// Lower a sequence of expressions (no definitions allowed), each for effect but
    /// the last.
    fn sequence(&mut self, exprs: &[Expr]) -> Result<Vec<Ir>, CompileError> {
        exprs.iter().map(|e| self.form(e, false)).collect()
    }

    /// Lower `expr`. `top` is true only at the top level and inside a top-level `begin`,
    /// the two places R7RS lets `define` create a *global*; body-internal defines are
    /// consumed by [`Lowerer::body_ir`] before this ever sees them.
    fn form(&mut self, expr: &Expr, top: bool) -> Result<Ir, CompileError> {
        match expr {
            Expr::Number(..) | Expr::String(..) | Expr::Character(..) | Expr::Boolean(..) => {
                Ok(Ir::Datum(expr.clone()))
            }
            Expr::Symbol(name, span) => Ok(Ir::Var(name.clone(), *span)),
            Expr::Quote(inner, _) => Ok(Ir::Datum((**inner).clone())),
            Expr::Quasiquote(inner, _) => self.quasi(inner, 1),
            Expr::Unquote(_, span) | Expr::UnquoteSplicing(_, span) => {
                Err(CompileError::BadSyntax {
                    form: "unquote",
                    detail: "unquote is only meaningful inside quasiquote".to_string(),
                    span: ss(*span),
                })
            }
            Expr::DottedList(_, _, span) => Err(CompileError::BadSyntax {
                form: "expression",
                detail: "a dotted list is not an expression".to_string(),
                span: ss(*span),
            }),
            Expr::List(elems, span) => self.list_form(elems, *span, top),
        }
    }

    fn list_form(&mut self, elems: &[Expr], span: Span, top: bool) -> Result<Ir, CompileError> {
        let Some(head) = elems.first() else {
            return Err(CompileError::BadSyntax {
                form: "application",
                detail: "() is not an expression".to_string(),
                span: ss(span),
            });
        };
        if let Expr::Symbol(name, _) = head
            && !self.is_bound(name)
        {
            match name.as_str() {
                "quote" => return self.quote(elems, span),
                "if" => return self.if_form(elems, span),
                "define" => return self.define(elems, span, top),
                "define-values" => return self.define_values(elems, span, top),
                "set!" => return self.set(elems, span),
                "lambda" => return self.lambda(elems, span, None),
                "begin" => return self.begin(elems, span, top),
                "let" => return self.let_form(elems, span),
                "let*" => return self.let_star(elems, span),
                "letrec" | "letrec*" => return self.letrec(elems, span),
                "and" => return self.and_chain(&elems[1..], span),
                "or" => return self.or_chain(&elems[1..], span),
                "when" => return self.when_unless(elems, span, true),
                "unless" => return self.when_unless(elems, span, false),
                "cond" => return self.cond(elems, span),
                "case" => return self.case(elems, span),
                "do" => return self.do_form(elems, span),
                "let-values" => return self.let_values(elems, span, false),
                "let*-values" => return self.let_values(elems, span, true),
                "guard" => return self.guard(elems, span),
                "parameterize" => return self.parameterize(elems, span),
                "quasiquote" => return self.quasiquote_form(elems, span),
                "unquote" | "unquote-splicing" => {
                    return Err(CompileError::BadSyntax {
                        form: "unquote",
                        detail: "unquote is only meaningful inside quasiquote".to_string(),
                        span: ss(span),
                    });
                }
                other => {
                    if self.prelude
                        && let Some(&(form, op, arity)) =
                            INTRINSICS.iter().find(|(spelling, ..)| *spelling == other)
                    {
                        return self.intrinsic(form, op, arity, &elems[1..], span);
                    }
                    if let Some(milestone) = unsupported_milestone(other) {
                        return Err(CompileError::Unsupported {
                            form: other.to_string(),
                            milestone,
                            span: ss(span),
                        });
                    }
                }
            }
        }
        // An ordinary application.
        let head = Box::new(self.form(head, false)?);
        let args = elems[1..]
            .iter()
            .map(|arg| self.form(arg, false))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Ir::Call { head, args, span })
    }

    fn intrinsic(
        &mut self,
        form: &'static str,
        op: Intrinsic,
        arity: usize,
        args: &[Expr],
        span: Span,
    ) -> Result<Ir, CompileError> {
        if args.len() != arity {
            return Err(CompileError::BadSyntax {
                form,
                detail: format!("expected {arity} parts, got {}", args.len()),
                span: ss(span),
            });
        }
        Ok(Ir::Intrinsic {
            op,
            args: self.sequence(args)?,
            span,
        })
    }

    fn quote(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match elems {
            [_, datum] => Ok(Ir::Datum(datum.clone())),
            _ => Err(CompileError::BadSyntax {
                form: "quote",
                detail: format!("expected exactly one datum, got {}", elems.len() - 1),
                span: ss(span),
            }),
        }
    }

    fn if_form(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match elems {
            [_, cond, then] => Ok(Ir::If {
                cond: Box::new(self.form(cond, false)?),
                then: Box::new(self.form(then, false)?),
                els: None,
                span,
            }),
            [_, cond, then, els] => Ok(Ir::If {
                cond: Box::new(self.form(cond, false)?),
                then: Box::new(self.form(then, false)?),
                els: Some(Box::new(self.form(els, false)?)),
                span,
            }),
            _ => Err(CompileError::BadSyntax {
                form: "if",
                detail: format!("expected 2 or 3 parts, got {}", elems.len() - 1),
                span: ss(span),
            }),
        }
    }

    // ------------------------------------------------------------ define

    fn define(&mut self, elems: &[Expr], span: Span, top: bool) -> Result<Ir, CompileError> {
        if !top {
            return Err(CompileError::BadSyntax {
                form: "define",
                detail: "definitions are only allowed at the top level or at the \
                         beginning of a body"
                    .to_string(),
                span: ss(span),
            });
        }
        let pending = self.parse_define(elems, span)?;
        let name = pending.name.clone();
        let value = self.lower_pending(pending)?;
        Ok(Ir::Define {
            name,
            value: Box::new(value),
            span,
        })
    }

    fn define_values(&mut self, elems: &[Expr], span: Span, top: bool) -> Result<Ir, CompileError> {
        if !top {
            return Err(CompileError::BadSyntax {
                form: "define-values",
                detail: "definitions are only allowed at the top level or at the \
                         beginning of a body"
                    .to_string(),
                span: ss(span),
            });
        }
        let def = self.parse_define_values(elems, span)?;
        if let Some(name) = def.single() {
            let name = name.clone();
            let pending = PendingDef {
                name: name.clone(),
                body: DefBody::Value(def.value),
                span,
            };
            let value = self.lower_pending(pending)?;
            return Ok(Ir::Define {
                name,
                value: Box::new(value),
                span,
            });
        }
        // The consumer receives the values in temporaries and defines each global from
        // its own: the definitions are ordinary `Ir::Define`s, evaluated in order.
        let init = self.form(def.value, false)?;
        let names: Vec<String> = def.params.iter().chain(&def.rest).cloned().collect();
        let temps: Vec<String> = names.iter().map(|_| self.gensym("value")).collect();
        let mut body: Vec<Ir> = names
            .into_iter()
            .zip(&temps)
            .map(|(name, temp)| Ir::Define {
                name,
                value: Box::new(Ir::Var(temp.clone(), span)),
                span,
            })
            .collect();
        if body.is_empty() {
            body.push(Ir::Begin {
                body: Vec::new(),
                span,
            });
        }
        let (param_temps, rest_temp) = temps.split_at(def.params.len());
        Ok(values_call(
            init,
            param_temps.to_vec(),
            rest_temp.first().cloned(),
            body,
            span,
            Some("define-values"),
        ))
    }

    /// Structurally parse one `define` form, without lowering its value — internal
    /// defines must collect every bound name before any init is lowered.
    fn parse_define<'a>(
        &mut self,
        elems: &'a [Expr],
        span: Span,
    ) -> Result<PendingDef<'a>, CompileError> {
        match elems {
            // (define name value)
            [_, Expr::Symbol(name, _), value] => Ok(PendingDef {
                name: name.clone(),
                body: DefBody::Value(value),
                span,
            }),
            // (define (name params...) body...) and (define (name . rest) body...)
            [_, Expr::List(header, hspan), ..] if elems.len() >= 3 => {
                let (name, params) = split_proc_header(header, *hspan)?;
                Ok(PendingDef {
                    name,
                    body: DefBody::Proc {
                        params,
                        rest: None,
                        body: &elems[2..],
                    },
                    span,
                })
            }
            [_, Expr::DottedList(header, tail, hspan), ..] if elems.len() >= 3 => {
                let (name, params) = split_proc_header(header, *hspan)?;
                let Expr::Symbol(rest, _) = tail.as_ref() else {
                    return Err(CompileError::BadSyntax {
                        form: "define",
                        detail: "the rest parameter must be a symbol".to_string(),
                        span: ss(*hspan),
                    });
                };
                Ok(PendingDef {
                    name,
                    body: DefBody::Proc {
                        params,
                        rest: Some(rest.clone()),
                        body: &elems[2..],
                    },
                    span,
                })
            }
            _ => Err(CompileError::BadSyntax {
                form: "define",
                detail: "expected (define name value) or (define (name params...) body...)"
                    .to_string(),
                span: ss(span),
            }),
        }
    }

    /// Structurally parse one `define-values` form, without lowering its value.
    fn parse_define_values<'a>(
        &mut self,
        elems: &'a [Expr],
        span: Span,
    ) -> Result<ValuesDefinition<'a>, CompileError> {
        let [_, formals, value] = elems else {
            return Err(CompileError::BadSyntax {
                form: "define-values",
                detail: "expected (define-values formals value)".to_string(),
                span: ss(span),
            });
        };
        let (params, rest) = values_formals(formals, "define-values")?;
        Ok(ValuesDefinition {
            params,
            rest,
            value,
        })
    }

    /// Add the internal definitions one `define-values` makes to `defs`. A single variable
    /// binds like `define`; any other shape binds one hidden name to the list of all the
    /// values, and each variable then picks its share out of that list.
    fn push_values_defs<'a>(
        &mut self,
        def: ValuesDefinition<'a>,
        span: Span,
        defs: &mut Vec<PendingDef<'a>>,
    ) {
        if let Some(name) = def.single() {
            defs.push(PendingDef {
                name: name.clone(),
                body: DefBody::Value(def.value),
                span,
            });
            return;
        }
        let hidden = self.gensym("values");
        defs.push(PendingDef {
            name: hidden.clone(),
            body: DefBody::ValuesList {
                formals: def.params.clone(),
                rest: def.rest.clone(),
                value: def.value,
            },
            span,
        });
        let count = def.params.len();
        let pick = |name: String, index: usize, tail: bool| PendingDef {
            name,
            body: DefBody::ListPick {
                list: hidden.clone(),
                index,
                tail,
            },
            span,
        };
        for (index, name) in def.params.into_iter().enumerate() {
            defs.push(pick(name, index, false));
        }
        if let Some(name) = def.rest {
            defs.push(pick(name, count, true));
        }
    }

    /// Lower a parsed definition's value, in the current scope.
    fn lower_pending(&mut self, pending: PendingDef<'_>) -> Result<Ir, CompileError> {
        let span = pending.span;
        match pending.body {
            DefBody::Value(value) => {
                let mut value = self.form(value, false)?;
                // A lambda defined this way inherits the definition's name, so listings
                // and arity errors can say `fact` instead of `#<procedure>`.
                if let Ir::Lambda(l) = &mut value
                    && l.name.is_none()
                {
                    l.name = Some(pending.name.clone());
                }
                Ok(value)
            }
            DefBody::Proc { params, rest, body } => {
                self.lambda_parts(Some(pending.name), params, rest, body, span)
            }
            DefBody::ValuesList {
                formals,
                rest,
                value,
            } => {
                let init = self.form(value, false)?;
                let list = match &rest {
                    None => Ir::Call {
                        head: Box::new(Ir::Var(alias("list"), span)),
                        args: formals.iter().map(|f| Ir::Var(f.clone(), span)).collect(),
                        span,
                    },
                    Some(rest) => {
                        let mut list = Ir::Var(rest.clone(), span);
                        for f in formals.iter().rev() {
                            list = Ir::Call {
                                head: Box::new(Ir::Var(alias("cons"), span)),
                                args: vec![Ir::Var(f.clone(), span), list],
                                span,
                            };
                        }
                        list
                    }
                };
                Ok(values_call(
                    init,
                    formals,
                    rest,
                    vec![list],
                    span,
                    Some("define-values"),
                ))
            }
            DefBody::ListPick { list, index, tail } => {
                let mut path = Ir::Var(list, span);
                for _ in 0..index {
                    path = Ir::Call {
                        head: Box::new(Ir::Var(alias("cdr"), span)),
                        args: vec![path],
                        span,
                    };
                }
                if !tail {
                    path = Ir::Call {
                        head: Box::new(Ir::Var(alias("car"), span)),
                        args: vec![path],
                        span,
                    };
                }
                Ok(path)
            }
        }
    }

    // ------------------------------------------------------------ bodies

    /// Lower a ⟨body⟩: a define prefix (spliced through all-definition `begin`s)
    /// becomes one `letrec*` around the remaining expressions, per R7RS §5.3.2.
    fn body_ir(&mut self, exprs: &[Expr], span: Span) -> Result<Vec<Ir>, CompileError> {
        let mut defs = Vec::new();
        let mut consumed = 0;
        for e in exprs {
            if !self.append_define(e, &mut defs)? {
                break;
            }
            consumed += 1;
        }
        if defs.is_empty() {
            return self.sequence(exprs);
        }
        let rest = &exprs[consumed..];
        if rest.is_empty() {
            return Err(CompileError::BadSyntax {
                form: "body",
                detail: "a body needs at least one expression after its definitions".to_string(),
                span: ss(span),
            });
        }
        for (i, d) in defs.iter().enumerate() {
            if defs[..i].iter().any(|other| other.name == d.name) {
                return Err(CompileError::BadSyntax {
                    form: "define",
                    detail: format!("`{}` is defined twice in this body", d.name),
                    span: ss(d.span),
                });
            }
        }
        let names: Vec<String> = defs.iter().map(|d| d.name.clone()).collect();
        self.with_scope(names, |me| {
            let mut bindings = Vec::with_capacity(defs.len());
            for d in defs {
                let name = d.name.clone();
                let value = me.lower_pending(d)?;
                bindings.push(IrBinding::new(name, value));
            }
            let body = me.sequence(rest)?;
            Ok(vec![Ir::LetRec {
                bindings,
                body,
                span,
            }])
        })
    }

    /// If `e` is a definition, parse it into `defs` and return true; false ends the
    /// define prefix. A `(begin ...)` holding only definitions splices (it *is* a
    /// definition, grammatically); one holding any expression is an expression.
    fn append_define<'a>(
        &mut self,
        e: &'a Expr,
        defs: &mut Vec<PendingDef<'a>>,
    ) -> Result<bool, CompileError> {
        let Expr::List(elems, span) = e else {
            return Ok(false);
        };
        let Some(Expr::Symbol(head, _)) = elems.first() else {
            return Ok(false);
        };
        if self.is_bound(head) {
            return Ok(false);
        }
        match head.as_str() {
            "define" => {
                defs.push(self.parse_define(elems, *span)?);
                Ok(true)
            }
            "define-values" => {
                let def = self.parse_define_values(elems, *span)?;
                self.push_values_defs(def, *span, defs);
                Ok(true)
            }
            "begin" if elems.len() > 1 && elems[1..].iter().all(|s| self.looks_like_define(s)) => {
                for sub in &elems[1..] {
                    self.append_define(sub, defs)?;
                }
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    fn looks_like_define(&self, e: &Expr) -> bool {
        let Expr::List(elems, _) = e else {
            return false;
        };
        let Some(Expr::Symbol(head, _)) = elems.first() else {
            return false;
        };
        if self.is_bound(head) {
            return false;
        }
        match head.as_str() {
            "define" | "define-values" => true,
            "begin" => elems.len() > 1 && elems[1..].iter().all(|s| self.looks_like_define(s)),
            _ => false,
        }
    }

    // ------------------------------------------------------------ set! and lambda

    fn set(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match elems {
            [_, Expr::Symbol(name, _), value] => Ok(Ir::Set {
                name: name.clone(),
                value: Box::new(self.form(value, false)?),
                span,
            }),
            _ => Err(CompileError::BadSyntax {
                form: "set!",
                detail: "expected (set! name value)".to_string(),
                span: ss(span),
            }),
        }
    }

    fn lambda(
        &mut self,
        elems: &[Expr],
        span: Span,
        name: Option<String>,
    ) -> Result<Ir, CompileError> {
        match elems {
            [_, Expr::List(params, pspan), ..] if elems.len() >= 3 => {
                let params = symbol_names(params, "lambda", *pspan)?;
                self.lambda_parts(name, params, None, &elems[2..], span)
            }
            // (lambda args body...): everything lands in the rest list.
            [_, Expr::Symbol(rest, _), ..] if elems.len() >= 3 => {
                self.lambda_parts(name, Vec::new(), Some(rest.clone()), &elems[2..], span)
            }
            [_, Expr::DottedList(params, tail, pspan), ..] if elems.len() >= 3 => {
                let params = symbol_names(params, "lambda", *pspan)?;
                let Expr::Symbol(rest, _) = tail.as_ref() else {
                    return Err(CompileError::BadSyntax {
                        form: "lambda",
                        detail: "the rest parameter must be a symbol".to_string(),
                        span: ss(*pspan),
                    });
                };
                self.lambda_parts(name, params, Some(rest.clone()), &elems[2..], span)
            }
            _ => Err(CompileError::BadSyntax {
                form: "lambda",
                detail: "expected (lambda (params...) body...)".to_string(),
                span: ss(span),
            }),
        }
    }

    fn lambda_parts(
        &mut self,
        name: Option<String>,
        params: Vec<String>,
        rest: Option<String>,
        body: &[Expr],
        span: Span,
    ) -> Result<Ir, CompileError> {
        let mut all: Vec<String> = params.clone();
        all.extend(rest.clone());
        for (i, p) in all.iter().enumerate() {
            if all[..i].contains(p) {
                return Err(CompileError::BadSyntax {
                    form: "lambda",
                    detail: format!("duplicate parameter `{p}`"),
                    span: ss(span),
                });
            }
        }
        // The declaration is consumed here rather than lowered: it is metadata about the
        // procedure, not code in its body.
        let never_returns = self.prelude
            && matches!(
                body.first(),
                Some(Expr::List(form, _))
                    if matches!(form.as_slice(), [Expr::Symbol(head, _)] if head == NEVER_RETURNS)
            );
        let body = if never_returns { &body[1..] } else { body };
        self.with_scope(all, |me| {
            let body = me.body_ir(body, span)?;
            let mut lambda = IrLambda::new(name, params, rest, body, span);
            lambda.never_returns = never_returns;
            Ok(Ir::Lambda(lambda))
        })
    }

    fn begin(&mut self, elems: &[Expr], span: Span, top: bool) -> Result<Ir, CompileError> {
        if elems.len() == 1 && !top {
            return Err(CompileError::BadSyntax {
                form: "begin",
                detail: "(begin) needs at least one expression".to_string(),
                span: ss(span),
            });
        }
        // A top-level begin's defines are top-level defines (R7RS §5.1). Full splice
        // *sequencing* — each subform compiled only after its predecessors ran, so a
        // define here can revoke a later subform's inlining licence — is Vm::eval_expr's,
        // which splits a top-level begin into separate compilation units before this
        // lowering ever sees one. Compiling a whole begin through this path treats it as
        // one unit: binding visibility is right, licence revocation lags by one form.
        let body = elems[1..]
            .iter()
            .map(|e| self.form(e, top))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Ir::Begin { body, span })
    }

    // ------------------------------------------------------------ the let family

    /// Parse a `((name init) ...)` binding list, rejecting duplicates.
    fn binding_pairs<'a>(
        &mut self,
        forms: &'a [Expr],
        form: &'static str,
    ) -> Result<Vec<(String, &'a Expr)>, CompileError> {
        let mut pairs: Vec<(String, &Expr)> = Vec::with_capacity(forms.len());
        for f in forms {
            let Expr::List(pair, pspan) = f else {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: "each binding must be (name init)".to_string(),
                    span: ss(f.span()),
                });
            };
            let [Expr::Symbol(name, _), init] = pair.as_slice() else {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: "each binding must be (name init)".to_string(),
                    span: ss(*pspan),
                });
            };
            if pairs.iter().any(|(n, _)| n == name) {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: format!("duplicate binding `{name}`"),
                    span: ss(*pspan),
                });
            }
            pairs.push((name.clone(), init));
        }
        Ok(pairs)
    }

    fn let_form(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match elems {
            [_, Expr::Symbol(..), ..] => self.named_let(elems, span),
            [_, Expr::List(binding_forms, _), ..] if elems.len() >= 3 => {
                let pairs = self.binding_pairs(binding_forms, "let")?;
                // Plain let: inits see only the outer scope.
                let mut bindings = Vec::with_capacity(pairs.len());
                for (name, init) in pairs {
                    let init = self.form(init, false)?;
                    bindings.push(IrBinding::new(name, init));
                }
                let names = bindings.iter().map(|b| b.name.clone()).collect();
                let body = self.with_scope(names, |me| me.body_ir(&elems[2..], span))?;
                Ok(Ir::Let {
                    bindings,
                    body,
                    span,
                })
            }
            _ => Err(CompileError::BadSyntax {
                form: "let",
                detail: "expected (let ((name init)...) body...)".to_string(),
                span: ss(span),
            }),
        }
    }

    /// Named `let` is its R7RS §7.3 desugaring: a one-binding `letrec` over a lambda,
    /// applied to the inits (which are lowered first, in the *outer* scope).
    fn named_let(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let [
            _,
            Expr::Symbol(name, nspan),
            Expr::List(binding_forms, _),
            body @ ..,
        ] = elems
        else {
            return Err(CompileError::BadSyntax {
                form: "let",
                detail: "expected (let name ((var init)...) body...)".to_string(),
                span: ss(span),
            });
        };
        if body.is_empty() {
            return Err(CompileError::BadSyntax {
                form: "let",
                detail: "a named let needs a body".to_string(),
                span: ss(span),
            });
        }
        let pairs = self.binding_pairs(binding_forms, "let")?;
        let mut inits = Vec::with_capacity(pairs.len());
        let mut params = Vec::with_capacity(pairs.len());
        for (var, init) in pairs {
            inits.push(self.form(init, false)?);
            params.push(var);
        }
        let lambda = self.with_scope(vec![name.clone()], |me| {
            me.lambda_parts(Some(name.clone()), params, None, body, span)
        })?;
        Ok(Ir::LetRec {
            bindings: vec![IrBinding::new(name.clone(), lambda)],
            body: vec![Ir::Call {
                head: Box::new(Ir::Var(name.clone(), *nspan)),
                args: inits,
                span,
            }],
            span,
        })
    }

    fn let_star(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let [_, Expr::List(binding_forms, _), body @ ..] = elems else {
            return Err(CompileError::BadSyntax {
                form: "let*",
                detail: "expected (let* ((name init)...) body...)".to_string(),
                span: ss(span),
            });
        };
        if body.is_empty() {
            return Err(CompileError::BadSyntax {
                form: "let*",
                detail: "let* needs a body".to_string(),
                span: ss(span),
            });
        }
        // Unlike let, duplicates are legal here — each binding just shadows.
        let mut pairs = Vec::with_capacity(binding_forms.len());
        for f in binding_forms {
            let Expr::List(pair, pspan) = f else {
                return Err(CompileError::BadSyntax {
                    form: "let*",
                    detail: "each binding must be (name init)".to_string(),
                    span: ss(f.span()),
                });
            };
            let [Expr::Symbol(name, _), init] = pair.as_slice() else {
                return Err(CompileError::BadSyntax {
                    form: "let*",
                    detail: "each binding must be (name init)".to_string(),
                    span: ss(*pspan),
                });
            };
            pairs.push((name.clone(), init));
        }
        self.let_star_chain(&pairs, body, span)
    }

    fn let_star_chain(
        &mut self,
        pairs: &[(String, &Expr)],
        body: &[Expr],
        span: Span,
    ) -> Result<Ir, CompileError> {
        let Some(((name, init), rest)) = pairs.split_first() else {
            let body = self.body_ir(body, span)?;
            return Ok(Ir::Let {
                bindings: Vec::new(),
                body,
                span,
            });
        };
        let init = self.form(init, false)?;
        let inner =
            self.with_scope(vec![name.clone()], |me| me.let_star_chain(rest, body, span))?;
        Ok(Ir::Let {
            bindings: vec![IrBinding::new(name.clone(), init)],
            body: vec![inner],
            span,
        })
    }

    fn letrec(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let [_, Expr::List(binding_forms, _), body @ ..] = elems else {
            return Err(CompileError::BadSyntax {
                form: "letrec",
                detail: "expected (letrec ((name init)...) body...)".to_string(),
                span: ss(span),
            });
        };
        if body.is_empty() {
            return Err(CompileError::BadSyntax {
                form: "letrec",
                detail: "letrec needs a body".to_string(),
                span: ss(span),
            });
        }
        let pairs = self.binding_pairs(binding_forms, "letrec")?;
        let names: Vec<String> = pairs.iter().map(|(n, _)| n.clone()).collect();
        self.with_scope(names, |me| {
            let mut bindings = Vec::with_capacity(pairs.len());
            for (name, init) in pairs {
                let mut init = me.form(init, false)?;
                if let Ir::Lambda(l) = &mut init
                    && l.name.is_none()
                {
                    l.name = Some(name.clone());
                }
                bindings.push(IrBinding::new(name, init));
            }
            let body = me.body_ir(body, span)?;
            Ok(Ir::LetRec {
                bindings,
                body,
                span,
            })
        })
    }

    /// The `let-values` family. A binding whose formals are exactly one variable binds the
    /// init's value directly, as `let` does; any other shape receives the init's values
    /// through `call-with-values`, whose consumer takes the formals as its parameters.
    fn let_values(&mut self, elems: &[Expr], span: Span, star: bool) -> Result<Ir, CompileError> {
        let form: &'static str = if star { "let*-values" } else { "let-values" };
        let [_, Expr::List(binding_forms, _), body @ ..] = elems else {
            return Err(CompileError::BadSyntax {
                form,
                detail: "expected (let-values ((formals init)...) body...)".to_string(),
                span: ss(span),
            });
        };
        if body.is_empty() {
            return Err(CompileError::BadSyntax {
                form,
                detail: "let-values needs a body".to_string(),
                span: ss(span),
            });
        }
        let bindings = binding_forms
            .iter()
            .map(|f| values_binding(f, form))
            .collect::<Result<Vec<_>, _>>()?;
        if star {
            return self.let_values_chain(&bindings, body, span);
        }
        let mut seen: Vec<&String> = Vec::new();
        for b in &bindings {
            for name in b.params.iter().chain(&b.rest) {
                if seen.contains(&name) {
                    return Err(CompileError::BadSyntax {
                        form,
                        detail: format!("duplicate binding `{name}`"),
                        span: ss(b.span),
                    });
                }
                seen.push(name);
            }
        }
        self.let_values_parallel(&bindings, body, span)
    }

    /// Plain `let-values`: every init sees only the outer scope. Single-variable bindings
    /// alone are a plain `let`. Otherwise each binding delivers into temporaries — which no
    /// user name can reach — and one innermost `let` binds the user's names to them, so no
    /// name is bound until every init has run.
    fn let_values_parallel(
        &mut self,
        bindings: &[ValuesBinding<'_>],
        body: &[Expr],
        span: Span,
    ) -> Result<Ir, CompileError> {
        if let Some(names) = bindings
            .iter()
            .map(ValuesBinding::single)
            .collect::<Option<Vec<_>>>()
        {
            let mut lowered = Vec::with_capacity(bindings.len());
            for (name, b) in names.into_iter().zip(bindings) {
                lowered.push(IrBinding::new(name.clone(), self.form(b.init, false)?));
            }
            let scope = lowered.iter().map(|b| b.name.clone()).collect();
            let body = self.with_scope(scope, |me| me.body_ir(body, span))?;
            return Ok(Ir::Let {
                bindings: lowered,
                body,
                span,
            });
        }
        let mut stages = Vec::with_capacity(bindings.len());
        let mut renames = Vec::new();
        for b in bindings {
            let init = self.form(b.init, false)?;
            let params: Vec<String> = b.params.iter().map(|_| self.gensym("value")).collect();
            let rest = b.rest.as_ref().map(|_| self.gensym("value"));
            let temps = params.iter().chain(&rest).cloned();
            renames.extend(b.names().into_iter().zip(temps));
            stages.push((init, params, rest, b.span));
        }
        let scope = renames.iter().map(|(name, _)| name.clone()).collect();
        let body = self.with_scope(scope, |me| me.body_ir(body, span))?;
        let mut ir = Ir::Let {
            bindings: renames
                .into_iter()
                .map(|(name, temp)| IrBinding::new(name, Ir::Var(temp, span)))
                .collect(),
            body,
            span,
        };
        for (init, params, rest, stage_span) in stages.into_iter().rev() {
            ir = match (params.as_slice(), &rest) {
                ([temp], None) => Ir::Let {
                    bindings: vec![IrBinding::new(temp.clone(), init)],
                    body: vec![ir],
                    span: stage_span,
                },
                _ => values_call(init, params, rest, vec![ir], stage_span, Some("let-values")),
            };
        }
        Ok(ir)
    }

    /// `let*-values` nesting: each binding's init is lowered with the previous names in
    /// scope, exactly like `let*`.
    fn let_values_chain(
        &mut self,
        bindings: &[ValuesBinding<'_>],
        body: &[Expr],
        span: Span,
    ) -> Result<Ir, CompileError> {
        let Some((first, rest)) = bindings.split_first() else {
            let body = self.body_ir(body, span)?;
            return Ok(Ir::Let {
                bindings: Vec::new(),
                body,
                span,
            });
        };
        let init = self.form(first.init, false)?;
        let inner = self.with_scope(first.names(), |me| me.let_values_chain(rest, body, span))?;
        Ok(match first.single() {
            Some(name) => Ir::Let {
                bindings: vec![IrBinding::new(name.clone(), init)],
                body: vec![inner],
                span,
            },
            None => values_call(
                init,
                first.params.clone(),
                first.rest.clone(),
                vec![inner],
                first.span,
                Some("let*-values"),
            ),
        })
    }

    // ------------------------------------------------------------ guard

    /// `guard`, expanded as R7RS §7.3 writes it over the prelude's reserved names. The
    /// handler leaves the raise through `guard-k` before evaluating any clause, so the
    /// clauses run after the body's `dynamic-wind` after thunks. When none matches it
    /// re-enters the raise through `handler-k` and re-raises there, in the dynamic
    /// environment of the original `raise-continuable`.
    fn guard(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let shape = || CompileError::BadSyntax {
            form: "guard",
            detail: "expected (guard (var clause...) body...)".to_string(),
            span: ss(span),
        };
        let [_, Expr::List(spec, _), body @ ..] = elems else {
            return Err(shape());
        };
        let [Expr::Symbol(var, _), clauses @ ..] = spec.as_slice() else {
            return Err(shape());
        };
        if body.is_empty() {
            return Err(CompileError::BadSyntax {
                form: "guard",
                detail: "guard needs a body".to_string(),
                span: ss(span),
            });
        }
        let guard_k = self.gensym("guard-k");
        let handler_k = self.gensym("handler-k");
        let condition = self.gensym("condition");
        let args = self.gensym("args");
        let local = |name: &str| Ir::Var(name.to_string(), span);

        let reraise = call(
            local(&handler_k),
            vec![lambda_of(
                Vec::new(),
                call(
                    Ir::Var(alias("raise-continuable"), span),
                    vec![local(&condition)],
                    span,
                ),
                span,
            )],
            span,
        );
        let selected = self.with_scope(vec![var.clone()], |me| {
            me.cond_clauses(clauses, reraise, "guard")
        })?;
        let clause_body = Ir::Let {
            bindings: vec![IrBinding::new(var.clone(), local(&condition))],
            body: vec![selected],
            span,
        };
        let escape = lambda_of(
            vec![handler_k],
            call(
                local(&guard_k),
                vec![lambda_of(Vec::new(), clause_body, span)],
                span,
            ),
            span,
        );
        let handler = lambda_of(
            vec![condition],
            call(
                call(Ir::Var(alias("call/cc"), span), vec![escape], span),
                Vec::new(),
                span,
            ),
            span,
        );

        let body = Ir::Begin {
            body: self.body_ir(body, span)?,
            span,
        };
        let deliver = lambda_of(
            Vec::new(),
            call(
                Ir::Var(alias("apply"), span),
                vec![Ir::Var(alias("values"), span), local(&args)],
                span,
            ),
            span,
        );
        let thunk = lambda_of(
            Vec::new(),
            values_call(
                body,
                Vec::new(),
                Some(args),
                vec![call(local(&guard_k), vec![deliver], span)],
                span,
                None,
            ),
            span,
        );
        let install = lambda_of(
            vec![guard_k],
            call(
                Ir::Var(alias("with-exception-handler"), span),
                vec![handler, thunk],
                span,
            ),
            span,
        );
        Ok(call(
            call(Ir::Var(alias("call/cc"), span), vec![install], span),
            Vec::new(),
            span,
        ))
    }

    // ------------------------------------------------------------ parameterize

    /// `parameterize` over the prelude's `dynamic-wind`. Every parameter, old value and
    /// converted new value is computed before any parameter changes; the before thunk then
    /// installs the new values and the after thunk puts the old ones back, so escaping and
    /// re-entering the body swaps the binding each way. A parameter object is driven only
    /// through the prelude's two private keys, never through anything the user can name.
    fn parameterize(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let shape = || CompileError::BadSyntax {
            form: "parameterize",
            detail: "expected (parameterize ((param value)...) body...)".to_string(),
            span: ss(span),
        };
        let [_, Expr::List(binding_forms, _), body @ ..] = elems else {
            return Err(shape());
        };
        if body.is_empty() {
            return Err(shape());
        }
        let local = |name: &str| Ir::Var(name.to_string(), span);

        let mut params = Vec::with_capacity(binding_forms.len());
        let mut olds = Vec::with_capacity(binding_forms.len());
        let mut news = Vec::with_capacity(binding_forms.len());
        let mut param_bindings = Vec::with_capacity(binding_forms.len());
        let mut old_bindings = Vec::with_capacity(binding_forms.len());
        let mut new_bindings = Vec::with_capacity(binding_forms.len());
        for form in binding_forms {
            let Expr::List(pair, pspan) = form else {
                return Err(CompileError::BadSyntax {
                    form: "parameterize",
                    detail: "each binding must be (param value)".to_string(),
                    span: ss(form.span()),
                });
            };
            let [param, value] = pair.as_slice() else {
                return Err(CompileError::BadSyntax {
                    form: "parameterize",
                    detail: "each binding must be (param value)".to_string(),
                    span: ss(*pspan),
                });
            };
            let p = self.gensym("param");
            let old = self.gensym("old");
            let new = self.gensym("new");
            param_bindings.push(IrBinding::new(p.clone(), self.form(param, false)?));
            old_bindings.push(IrBinding::new(
                old.clone(),
                call(local(&p), Vec::new(), span),
            ));
            let convert = call(
                local(&p),
                vec![Ir::Var(alias("%param-convert"), span)],
                span,
            );
            new_bindings.push(IrBinding::new(
                new.clone(),
                call(convert, vec![self.form(value, false)?], span),
            ));
            params.push(p);
            olds.push(old);
            news.push(new);
        }

        // `(lambda () (p %param-set v) ...)`, one call per parameter.
        let rebind = |values: &[String]| {
            let sets = params
                .iter()
                .zip(values)
                .map(|(p, v)| {
                    call(
                        local(p),
                        vec![Ir::Var(alias("%param-set"), span), local(v)],
                        span,
                    )
                })
                .collect();
            lambda_of(Vec::new(), Ir::Begin { body: sets, span }, span)
        };
        let before = rebind(&news);
        let after = rebind(&olds);
        let thunk = lambda_of(
            Vec::new(),
            Ir::Begin {
                body: self.body_ir(body, span)?,
                span,
            },
            span,
        );
        let wind = call(
            Ir::Var(alias("dynamic-wind"), span),
            vec![before, thunk, after],
            span,
        );
        old_bindings.extend(new_bindings);
        Ok(Ir::Let {
            bindings: param_bindings,
            body: vec![Ir::Let {
                bindings: old_bindings,
                body: vec![wind],
                span,
            }],
            span,
        })
    }

    // ------------------------------------------------------------ conditionals

    /// `(and ...)`: `#f` is the only false value, so the R7RS desugaring needs no
    /// temporary — a failing test's value *is* `#f`.
    fn and_chain(&mut self, arms: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match arms {
            [] => Ok(Ir::Datum(Expr::Boolean(true, span))),
            [e] => self.form(e, false),
            [e, rest @ ..] => Ok(Ir::If {
                cond: Box::new(self.form(e, false)?),
                then: Box::new(self.and_chain(rest, span)?),
                els: Some(Box::new(Ir::Datum(Expr::Boolean(false, span)))),
                span,
            }),
        }
    }

    /// `(or ...)`: a passing test's value is returned, so each non-final arm binds a
    /// compiler temporary (unreadable name — no capture possible).
    fn or_chain(&mut self, arms: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match arms {
            [] => Ok(Ir::Datum(Expr::Boolean(false, span))),
            [e] => self.form(e, false),
            [e, rest @ ..] => {
                let t = self.gensym("or");
                let init = self.form(e, false)?;
                let rest = self.or_chain(rest, span)?;
                Ok(Ir::Let {
                    bindings: vec![IrBinding::new(t.clone(), init)],
                    body: vec![Ir::If {
                        cond: Box::new(Ir::Var(t.clone(), span)),
                        then: Box::new(Ir::Var(t, span)),
                        els: Some(Box::new(rest)),
                        span,
                    }],
                    span,
                })
            }
        }
    }

    fn when_unless(&mut self, elems: &[Expr], span: Span, when: bool) -> Result<Ir, CompileError> {
        let [_, test, seq @ ..] = elems else {
            return Err(CompileError::BadSyntax {
                form: if when { "when" } else { "unless" },
                detail: "expected a test and at least one expression".to_string(),
                span: ss(span),
            });
        };
        if seq.is_empty() {
            return Err(CompileError::BadSyntax {
                form: if when { "when" } else { "unless" },
                detail: "expected a test and at least one expression".to_string(),
                span: ss(span),
            });
        }
        let cond = Box::new(self.form(test, false)?);
        let body = Ir::Begin {
            body: self.sequence(seq)?,
            span,
        };
        Ok(if when {
            Ir::If {
                cond,
                then: Box::new(body),
                els: None,
                span,
            }
        } else {
            // The empty Begin is the unspecified value.
            Ir::If {
                cond,
                then: Box::new(Ir::Begin {
                    body: Vec::new(),
                    span,
                }),
                els: Some(Box::new(body)),
                span,
            }
        })
    }

    fn cond(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        if elems.len() < 2 {
            return Err(CompileError::BadSyntax {
                form: "cond",
                detail: "cond needs at least one clause".to_string(),
                span: ss(span),
            });
        }
        // No clause matching leaves the value unspecified.
        let exhausted = Ir::Begin {
            body: Vec::new(),
            span,
        };
        self.cond_clauses(&elems[1..], exhausted, "cond")
    }

    /// The clause chain of `cond` and `guard`. `exhausted` is what the chain evaluates to
    /// when no clause matches; an `else` clause makes it unreachable, so it is dropped.
    /// `form` is the keyword a malformed clause is reported against.
    fn cond_clauses(
        &mut self,
        clauses: &[Expr],
        exhausted: Ir,
        form: &'static str,
    ) -> Result<Ir, CompileError> {
        let Some((clause, rest)) = clauses.split_first() else {
            return Ok(exhausted);
        };
        let Expr::List(parts, cspan) = clause else {
            return Err(CompileError::BadSyntax {
                form,
                detail: "each clause must be (test expr...)".to_string(),
                span: ss(clause.span()),
            });
        };
        if let Some(head) = parts.first()
            && self.is_keyword(head, "else")
        {
            if !rest.is_empty() {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: "else must be the last clause".to_string(),
                    span: ss(*cspan),
                });
            }
            if parts.len() < 2 {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: "an else clause needs at least one expression".to_string(),
                    span: ss(*cspan),
                });
            }
            return Ok(Ir::Begin {
                body: self.sequence(&parts[1..])?,
                span: *cspan,
            });
        }
        match parts.as_slice() {
            [] => Err(CompileError::BadSyntax {
                form,
                detail: "a clause may not be empty".to_string(),
                span: ss(*cspan),
            }),
            // (test): the test's own value when true.
            [test] => {
                let t = self.gensym("cond");
                let test = self.form(test, false)?;
                let rest = self.cond_clauses(rest, exhausted, form)?;
                Ok(Ir::Let {
                    bindings: vec![IrBinding::new(t.clone(), test)],
                    body: vec![Ir::If {
                        cond: Box::new(Ir::Var(t.clone(), *cspan)),
                        then: Box::new(Ir::Var(t, *cspan)),
                        els: Some(Box::new(rest)),
                        span: *cspan,
                    }],
                    span: *cspan,
                })
            }
            [test, arrow, recv] if self.is_keyword(arrow, "=>") => {
                let t = self.gensym("cond");
                let test = self.form(test, false)?;
                let recv = self.form(recv, false)?;
                let rest = self.cond_clauses(rest, exhausted, form)?;
                Ok(Ir::Let {
                    bindings: vec![IrBinding::new(t.clone(), test)],
                    body: vec![Ir::If {
                        cond: Box::new(Ir::Var(t.clone(), *cspan)),
                        then: Box::new(Ir::Call {
                            head: Box::new(recv),
                            args: vec![Ir::Var(t, *cspan)],
                            span: *cspan,
                        }),
                        els: Some(Box::new(rest)),
                        span: *cspan,
                    }],
                    span: *cspan,
                })
            }
            [test, seq @ ..] => Ok(Ir::If {
                cond: Box::new(self.form(test, false)?),
                then: Box::new(Ir::Begin {
                    body: self.sequence(seq)?,
                    span: *cspan,
                }),
                els: Some(Box::new(self.cond_clauses(rest, exhausted, form)?)),
                span: *cspan,
            }),
        }
    }

    fn case(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        if elems.len() < 3 {
            return Err(CompileError::BadSyntax {
                form: "case",
                detail: "expected (case key clause...)".to_string(),
                span: ss(span),
            });
        }
        let key = self.form(&elems[1], false)?;
        let k = self.gensym("case");
        let dispatch = self.case_clauses(&k, &elems[2..], span)?;
        Ok(Ir::Let {
            bindings: vec![IrBinding::new(k, key)],
            body: vec![dispatch],
            span,
        })
    }

    fn case_clauses(&mut self, k: &str, clauses: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let Some((clause, rest)) = clauses.split_first() else {
            return Ok(Ir::Begin {
                body: Vec::new(),
                span,
            });
        };
        let Expr::List(parts, cspan) = clause else {
            return Err(CompileError::BadSyntax {
                form: "case",
                detail: "each clause must be ((datum...) expr...)".to_string(),
                span: ss(clause.span()),
            });
        };
        if let Some(head) = parts.first()
            && self.is_keyword(head, "else")
        {
            if !rest.is_empty() {
                return Err(CompileError::BadSyntax {
                    form: "case",
                    detail: "else must be the last clause".to_string(),
                    span: ss(*cspan),
                });
            }
            return self.case_result(k, &parts[1..], *cspan);
        }
        let Some(Expr::List(datums, _)) = parts.first() else {
            return Err(CompileError::BadSyntax {
                form: "case",
                detail: "each clause must be ((datum...) expr...)".to_string(),
                span: ss(*cspan),
            });
        };
        let matched = self.case_result(k, &parts[1..], *cspan)?;
        let unmatched = self.case_clauses(k, rest, span)?;
        // (eqv? k 'd1) or (eqv? k 'd2) or ... — each test is a boolean, so the or-chain
        // needs no temporaries.
        let mut test = Ir::Datum(Expr::Boolean(false, *cspan));
        for datum in datums.iter().rev() {
            test = Ir::If {
                cond: Box::new(Ir::Call {
                    head: Box::new(Ir::Var("eqv?".to_string(), *cspan)),
                    args: vec![Ir::Var(k.to_string(), *cspan), Ir::Datum(datum.clone())],
                    span: *cspan,
                }),
                then: Box::new(Ir::Datum(Expr::Boolean(true, *cspan))),
                els: Some(Box::new(test)),
                span: *cspan,
            };
        }
        Ok(Ir::If {
            cond: Box::new(test),
            then: Box::new(matched),
            els: Some(Box::new(unmatched)),
            span: *cspan,
        })
    }

    /// A case clause's right-hand side: a sequence, or `=> receiver` applied to the key.
    fn case_result(&mut self, k: &str, parts: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match parts {
            [arrow, recv] if self.is_keyword(arrow, "=>") => Ok(Ir::Call {
                head: Box::new(self.form(recv, false)?),
                args: vec![Ir::Var(k.to_string(), span)],
                span,
            }),
            [] => Err(CompileError::BadSyntax {
                form: "case",
                detail: "a clause needs at least one result expression".to_string(),
                span: ss(span),
            }),
            seq => Ok(Ir::Begin {
                body: self.sequence(seq)?,
                span,
            }),
        }
    }

    // ------------------------------------------------------------ do

    /// `do` is its R7RS §7.3 desugaring: a named-let-shaped loop whose recursive call
    /// passes each variable's step (or the variable itself when no step is given).
    fn do_form(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        let [
            _,
            Expr::List(specs, _),
            Expr::List(test_clause, tspan),
            commands @ ..,
        ] = elems
        else {
            return Err(CompileError::BadSyntax {
                form: "do",
                detail: "expected (do ((var init step)...) (test expr...) command...)".to_string(),
                span: ss(span),
            });
        };
        let [test, results @ ..] = test_clause.as_slice() else {
            return Err(CompileError::BadSyntax {
                form: "do",
                detail: "the test clause may not be empty".to_string(),
                span: ss(*tspan),
            });
        };
        let mut vars: Vec<(String, Span)> = Vec::with_capacity(specs.len());
        let mut init_exprs: Vec<&Expr> = Vec::with_capacity(specs.len());
        let mut step_exprs: Vec<Option<&Expr>> = Vec::with_capacity(specs.len());
        for spec in specs {
            let Expr::List(parts, pspan) = spec else {
                return Err(CompileError::BadSyntax {
                    form: "do",
                    detail: "each variable spec must be (var init) or (var init step)".to_string(),
                    span: ss(spec.span()),
                });
            };
            let (name, nspan, init, step) = match parts.as_slice() {
                [Expr::Symbol(n, ns), init] => (n, ns, init, None),
                [Expr::Symbol(n, ns), init, step] => (n, ns, init, Some(step)),
                _ => {
                    return Err(CompileError::BadSyntax {
                        form: "do",
                        detail: "each variable spec must be (var init) or (var init step)"
                            .to_string(),
                        span: ss(*pspan),
                    });
                }
            };
            if vars.iter().any(|(n, _)| n == name) {
                return Err(CompileError::BadSyntax {
                    form: "do",
                    detail: format!("duplicate variable `{name}`"),
                    span: ss(*pspan),
                });
            }
            vars.push((name.clone(), *nspan));
            init_exprs.push(init);
            step_exprs.push(step);
        }

        let inits = init_exprs
            .iter()
            .map(|e| self.form(e, false))
            .collect::<Result<Vec<_>, _>>()?;
        let loop_name = self.gensym("do");
        let params: Vec<String> = vars.iter().map(|(n, _)| n.clone()).collect();

        let lambda = self.with_scope(vec![loop_name.clone()], |me| {
            me.with_scope(params.clone(), |me| {
                let cond = Box::new(me.form(test, false)?);
                let result = Ir::Begin {
                    body: me.sequence(results)?,
                    span: *tspan,
                };
                let mut els_body = me.sequence(commands)?;
                let steps = vars
                    .iter()
                    .zip(&step_exprs)
                    .map(|((name, nspan), step)| match step {
                        Some(step) => me.form(step, false),
                        None => Ok(Ir::Var(name.clone(), *nspan)),
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                els_body.push(Ir::Call {
                    head: Box::new(Ir::Var(loop_name.clone(), span)),
                    args: steps,
                    span,
                });
                Ok(Ir::Lambda(IrLambda::new(
                    Some("do-loop".to_string()),
                    params.clone(),
                    None,
                    vec![Ir::If {
                        cond,
                        then: Box::new(result),
                        els: Some(Box::new(Ir::Begin {
                            body: els_body,
                            span,
                        })),
                        span,
                    }],
                    span,
                )))
            })
        })?;

        Ok(Ir::LetRec {
            bindings: vec![IrBinding::new(loop_name.clone(), lambda)],
            body: vec![Ir::Call {
                head: Box::new(Ir::Var(loop_name, span)),
                args: inits,
                span,
            }],
            span,
        })
    }

    // ------------------------------------------------------------ quasiquote

    fn quasiquote_form(&mut self, elems: &[Expr], span: Span) -> Result<Ir, CompileError> {
        match elems {
            [_, datum] => self.quasi(datum, 1),
            _ => Err(CompileError::BadSyntax {
                form: "quasiquote",
                detail: format!("expected exactly one datum, got {}", elems.len() - 1),
                span: ss(span),
            }),
        }
    }

    /// Expand one quasiquoted datum at nesting `depth` (the outermost quasiquote is
    /// depth 1). A subtree with no unquotes at all is a plain constant; everything else
    /// builds its structure with `cons`/`append`/`list` calls, R7RS §4.2.8's semantics
    /// with proper depth tracking: an inner `quasiquote` raises the depth, `unquote`
    /// lowers it, and only depth-1 unquotes evaluate.
    fn quasi(&mut self, expr: &Expr, depth: usize) -> Result<Ir, CompileError> {
        if !contains_unquote(expr) {
            return Ok(Ir::Datum(expr.clone()));
        }
        match expr {
            Expr::Unquote(inner, span) => {
                if depth == 1 {
                    self.form(inner, false)
                } else {
                    self.qq_wrap("unquote", inner, depth - 1, *span)
                }
            }
            Expr::UnquoteSplicing(_, span) => Err(CompileError::BadSyntax {
                form: "unquote-splicing",
                detail: "`,@` is only meaningful inside a quasiquoted list".to_string(),
                span: ss(*span),
            }),
            Expr::Quasiquote(inner, span) => self.qq_wrap("quasiquote", inner, depth + 1, *span),
            // Quasiquote pays no attention to quote: `'(,x) is `(quote (,x)).
            Expr::Quote(inner, span) => self.qq_wrap("quote", inner, depth, *span),
            Expr::List(elems, span) => {
                if let [head, payload] = elems.as_slice()
                    && let Expr::Symbol(s, _) = head
                {
                    // The longhand spellings count as the sugar (R7RS §4.2.8).
                    match s.as_str() {
                        "unquote" => {
                            return if depth == 1 {
                                self.form(payload, false)
                            } else {
                                self.qq_wrap("unquote", payload, depth - 1, *span)
                            };
                        }
                        "quasiquote" => {
                            return self.qq_wrap("quasiquote", payload, depth + 1, *span);
                        }
                        _ => {}
                    }
                }
                self.qq_list(elems, None, depth, *span)
            }
            Expr::DottedList(elems, tail, span) => self.qq_list(elems, Some(tail), depth, *span),
            atom => Ok(Ir::Datum(atom.clone())),
        }
    }

    /// Rebuild `(sym payload)` as data: `(list 'sym <expansion of payload at depth>)`.
    fn qq_wrap(
        &mut self,
        sym: &str,
        payload: &Expr,
        depth: usize,
        span: Span,
    ) -> Result<Ir, CompileError> {
        let inner = self.quasi(payload, depth)?;
        Ok(Ir::Call {
            head: Box::new(Ir::Var("list".to_string(), span)),
            args: vec![Ir::Datum(Expr::Symbol(sym.to_string(), span)), inner],
            span,
        })
    }

    /// A quasiquoted (possibly dotted) list, folded right: ordinary elements `cons`
    /// onto the accumulator, depth-1 splices `append` before it.
    fn qq_list(
        &mut self,
        elems: &[Expr],
        tail: Option<&Expr>,
        depth: usize,
        span: Span,
    ) -> Result<Ir, CompileError> {
        let mut acc = match tail {
            Some(tail) => self.quasi(tail, depth)?,
            None => Ir::Datum(Expr::List(Vec::new(), span)),
        };
        for elem in elems.iter().rev() {
            let splice = match elem {
                Expr::UnquoteSplicing(payload, _) => Some(payload.as_ref()),
                Expr::List(sub, _) => match sub.as_slice() {
                    [Expr::Symbol(s, _), payload] if s == "unquote-splicing" => Some(payload),
                    _ => None,
                },
                _ => None,
            };
            acc = match splice {
                Some(payload) if depth == 1 => Ir::Call {
                    head: Box::new(Ir::Var("append".to_string(), span)),
                    args: vec![self.form(payload, false)?, acc],
                    span,
                },
                Some(payload) => Ir::Call {
                    head: Box::new(Ir::Var("cons".to_string(), span)),
                    args: vec![
                        self.qq_wrap("unquote-splicing", payload, depth - 1, span)?,
                        acc,
                    ],
                    span,
                },
                None => Ir::Call {
                    head: Box::new(Ir::Var("cons".to_string(), span)),
                    args: vec![self.quasi(elem, depth)?, acc],
                    span,
                },
            };
        }
        Ok(acc)
    }
}

/// Whether any unquote — sugar or longhand — appears anywhere in `e`. Conservative on
/// purpose: a hit only routes the subtree through the building path, which handles
/// depth correctly; a miss makes it a constant.
fn contains_unquote(e: &Expr) -> bool {
    match e {
        Expr::Unquote(..) | Expr::UnquoteSplicing(..) => true,
        Expr::Quote(inner, _) | Expr::Quasiquote(inner, _) => contains_unquote(inner),
        Expr::List(elems, _) => {
            if let Some(Expr::Symbol(s, _)) = elems.first()
                && (s == "unquote" || s == "unquote-splicing")
            {
                return true;
            }
            elems.iter().any(contains_unquote)
        }
        Expr::DottedList(elems, tail, _) => {
            elems.iter().any(contains_unquote) || contains_unquote(tail)
        }
        _ => false,
    }
}

/// A `(define (name . params) ...)` header: the name, then the fixed parameters.
fn split_proc_header(header: &[Expr], span: Span) -> Result<(String, Vec<String>), CompileError> {
    let Some(Expr::Symbol(name, _)) = header.first() else {
        return Err(CompileError::BadSyntax {
            form: "define",
            detail: "the defined procedure needs a symbol name".to_string(),
            span: ss(span),
        });
    };
    Ok((name.clone(), symbol_names(&header[1..], "define", span)?))
}

fn symbol_names(
    exprs: &[Expr],
    form: &'static str,
    span: Span,
) -> Result<Vec<String>, CompileError> {
    exprs
        .iter()
        .map(|e| match e {
            Expr::Symbol(s, _) => Ok(s.clone()),
            other => Err(CompileError::BadSyntax {
                form,
                detail: format!("parameters must be symbols, got `{other}`"),
                span: ss(span),
            }),
        })
        .collect()
}

/// A `let-values` or `define-values` formals list as its fixed variables and optional
/// rest variable: `(a b)`, `(a . r)` or a bare `r`.
fn values_formals(
    formals: &Expr,
    form: &'static str,
) -> Result<(Vec<String>, Option<String>), CompileError> {
    let (params, rest) = match formals {
        Expr::List(names, span) => (symbol_names(names, form, *span)?, None),
        Expr::DottedList(names, tail, span) => {
            let Expr::Symbol(rest, _) = tail.as_ref() else {
                return Err(CompileError::BadSyntax {
                    form,
                    detail: "the rest formal must be a symbol".to_string(),
                    span: ss(*span),
                });
            };
            (symbol_names(names, form, *span)?, Some(rest.clone()))
        }
        Expr::Symbol(rest, _) => (Vec::new(), Some(rest.clone())),
        other => {
            return Err(CompileError::BadSyntax {
                form,
                detail: format!("formals must be a list or a symbol, got `{other}`"),
                span: ss(other.span()),
            });
        }
    };
    let mut seen: Vec<&String> = Vec::new();
    for name in params.iter().chain(&rest) {
        if seen.contains(&name) {
            return Err(CompileError::BadSyntax {
                form,
                detail: format!("duplicate formal `{name}`"),
                span: ss(formals.span()),
            });
        }
        seen.push(name);
    }
    Ok((params, rest))
}

/// One `(formals init)` binding of the let-values family.
fn values_binding<'a>(
    binding: &'a Expr,
    form: &'static str,
) -> Result<ValuesBinding<'a>, CompileError> {
    let Expr::List(pair, span) = binding else {
        return Err(CompileError::BadSyntax {
            form,
            detail: "each binding must be (formals init)".to_string(),
            span: ss(binding.span()),
        });
    };
    let [formals, init] = pair.as_slice() else {
        return Err(CompileError::BadSyntax {
            form,
            detail: "each binding must be (formals init)".to_string(),
            span: ss(*span),
        });
    };
    let (params, rest) = values_formals(formals, form)?;
    Ok(ValuesBinding {
        params,
        rest,
        init,
        span: *span,
    })
}

/// `(call-with-values (lambda () init) (lambda (params... . rest) body...))`. The head is
/// the reserved alias, so a user redefinition of `call-with-values` cannot reach it. The
/// consumer is named `form` when the call stands for a source form, so a count mismatch
/// is reported against that form.
fn values_call(
    init: Ir,
    params: Vec<String>,
    rest: Option<String>,
    body: Vec<Ir>,
    span: Span,
    form: Option<&'static str>,
) -> Ir {
    let producer = Ir::Lambda(IrLambda::new(None, Vec::new(), None, vec![init], span));
    let consumer = Ir::Lambda(IrLambda::new(
        form.map(str::to_string),
        params,
        rest,
        body,
        span,
    ));
    Ir::Call {
        head: Box::new(Ir::Var(alias("call-with-values"), span)),
        args: vec![producer, consumer],
        span,
    }
}

fn call(head: Ir, args: Vec<Ir>, span: Span) -> Ir {
    Ir::Call {
        head: Box::new(head),
        args,
        span,
    }
}

/// `(lambda (params...) body)`.
fn lambda_of(params: Vec<String>, body: Ir, span: Span) -> Ir {
    Ir::Lambda(IrLambda::new(None, params, None, vec![body], span))
}
