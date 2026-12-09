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
