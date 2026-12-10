;; Compiled in prelude mode when a Vm is built. Definitions bind a reserved alias that user
;; code cannot name, and the public name too unless it begins with %, which marks a helper.

(define (call-with-values producer consumer)
  (%call-with-values producer consumer))

;; (apply f a b '(c d)) calls (f a b c d): fold the leading arguments onto the final list.
(define (%apply-args args)
  (if (null? (cdr args))
      (car args)
      (cons (car args) (%apply-args (cdr args)))))

(define (apply f arg . more)
  (%apply f (%apply-args (cons arg more))))

;; The list arguments of an n-ary map or for-each are consumed in lockstep.
(define (%any-null? ls)
  (cond ((null? ls) #f)
        ((null? (car ls)) #t)
        (else (%any-null? (cdr ls)))))

(define (%cars ls)
  (if (null? ls)
      '()
      (cons (car (car ls)) (%cars (cdr ls)))))

(define (%cdrs ls)
  (if (null? ls)
      '()
      (cons (cdr (car ls)) (%cdrs (cdr ls)))))

;; Results accumulate in reverse and are reversed once at the end, so no pair that has
;; been built is ever mutated (R7RS §6.10: a re-entered map must not disturb the values
;; of an earlier return) and the loop runs in constant stack.
(define (map f l . ls)
  (if (null? ls)
      (let loop ((rest l) (acc '()))
        (if (null? rest)
            (reverse acc)
            (loop (cdr rest) (cons (f (car rest)) acc))))
      (let loop ((lists (cons l ls)) (acc '()))
        (if (%any-null? lists)
            (reverse acc)
            (loop (%cdrs lists) (cons (apply f (%cars lists)) acc))))))

(define (for-each f l . ls)
  (if (null? ls)
      (let loop ((rest l))
        (if (null? rest)
            (if #f #f)
            (begin (f (car rest)) (loop (cdr rest)))))
      (let loop ((lists (cons l ls)))
        (if (%any-null? lists)
            (if #f #f)
            (begin (apply f (%cars lists)) (loop (%cdrs lists)))))))

(define (%drop l n) (if (= n 0) l (%drop (cdr l) (- n 1))))

;; The longest tail two wind lists share, by identity.
(define (%common-tail a b)
  (let ((la (length a)) (lb (length b)))
    (let loop ((a (if (> la lb) (%drop a (- la lb)) a))
               (b (if (> lb la) (%drop b (- lb la)) b)))
      (if (eq? a b) a (loop (cdr a) (cdr b))))))

;; Whether a wind list is the one an error-time unwinding began from, or a tail of it. Wind
;; lists are only consed onto, so identity is exact, and outside an unwinding the dead list
;; is empty and this is one comparison.
(define (%dead-wind-list? winds)
  (let loop ((dead (%dead-winds)))
    (cond ((null? dead) #f)
          ((eq? dead winds) #t)
          (else (loop (cdr dead))))))

;; Leave extents innermost first. A record comes off the wind list before its after thunk
;; runs, so a continuation captured in the thunk belongs to the outer extent. An extent of
;; an evaluation being unwound after an error runs its after thunk with no handler, as
;; %unwind-all does, because that evaluation's handlers must not be offered what its thunks
;; raise; any other extent keeps the handlers it was entered under.
(define (%unwind-to! base)
  (let ((winds (%winds)))
    (if (not (eq? winds base))
        (begin
          (%set-winds! (cdr winds))
          (%set-handlers! (if (%dead-wind-list? winds) '() (cddr (car winds))))
          ((cadr (car winds)))
          (%unwind-to! base)))))

;; Enter extents outermost first. A before thunk runs outside its own extent.
(define (%rewind-from! base target)
  (if (not (eq? target base))
      (begin
        (%rewind-from! base (cdr target))
        (%set-handlers! (cddr (car target)))
        ((car (car target)))
        (%set-winds! target))))

(define (%rewind! target)
  (let ((base (%common-tail (%winds) target)))
    (%unwind-to! base)
    (%rewind-from! base target)))

;; The user holds only the wrapper, never the continuation itself. Calling it never
;; returns, so the VM discards the caller's stack instead of keeping frames nothing can
;; return into, and the thunks of the extents it leaves and enters run with the whole frame
;; budget. The wind list is read here, at capture, so the wrapper rewinds to the extent the
;; continuation belongs to.
(define (call-with-current-continuation proc)
  (let ((k (%capture))
        (winds (%winds)))
    (proc (lambda results
            (%never-returns)
            (%rewind! winds)
            (%apply k results)))))

(define call/cc call-with-current-continuation)

;; A wind record is (before after . handlers-at-entry).
(define (dynamic-wind before thunk after)
  (before)
  (%wind-push before after)
  (call-with-values thunk
    (lambda results
      (%wind-pop)
      (after)
      (apply values results))))

;; Run every pending after thunk of a dead evaluation with no handler installed. A record
;; is removed before its thunk runs, so a thunk that fails is skipped by the next run.
(define (%unwind-all)
  (let ((winds (%winds)))
    (if (null? winds)
        (values)
        (begin
          (%set-winds! (cdr winds))
          (%set-handlers! '())
          ((cadr (car winds)))
          (%unwind-all)))))

(define (with-exception-handler handler thunk)
  (%handler-push handler)
  (call-with-values thunk
    (lambda results
      (%handler-pop)
      (apply values results))))

;; The handler runs with the outer handlers installed, and its values are the raise's.
(define (raise-continuable obj)
  (let ((handlers (%handlers)))
    (if (null? handlers)
        (%uncaught obj)
        (begin
          (%set-handlers! (cdr handlers))
          (call-with-values
            (lambda () ((car handlers) obj))
            (lambda results
              (%set-handlers! handlers)
              (apply values results)))))))

;; A handler that returns is itself an error, raised while the outer handlers are still
;; installed. The raise never returns, so the VM discards the caller's stack and the handler
;; runs with the whole frame budget.
(define (raise obj)
  (%never-returns)
  (let ((handlers (%handlers)))
    (if (null? handlers)
        (%uncaught obj)
        (begin
          (%set-handlers! (cdr handlers))
          ((car handlers) obj)
          (raise (%make-error-object "exception handler returned from a non-continuable raise:" (list obj)))))))

(define (error message . irritants)
  (raise (%make-error-object message irritants)))

;; Two objects no source text can name: what a parameter is called with to set it, and to
;; fetch its converter. Only `parameterize`'s lowering names them, but it calls whatever
;; procedure sits in parameter position with both, so a procedure that is not a parameter
;; is handed them without naming them, and can then set a real parameter past its
;; converter. R7RS makes that program erroneous; the reference protocol it transcribes has
;; the same property.
(define %param-set (list 'set))
(define %param-convert (list 'convert))

;; The converter runs on the initial value and on each value `parameterize` binds, never on
;; one it restores.
(define (make-parameter init . o)
  (let* ((converter (if (pair? o) (car o) (lambda (x) x)))
         (value (converter init)))
    (lambda args
      (cond ((null? args) value)
            ((eq? (car args) %param-set) (set! value (cadr args)))
            ((eq? (car args) %param-convert) converter)
            (else (error "bad parameter syntax"))))))
