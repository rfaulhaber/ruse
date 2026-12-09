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

;; The user holds only the wrapper, never the continuation itself. Calling it never
;; returns, so the VM discards the caller's stack instead of keeping frames nothing can
;; return into.
(define (call-with-current-continuation proc)
  (let ((k (%capture)))
    (proc (lambda results
            (%never-returns)
            (%apply k results)))))

(define call/cc call-with-current-continuation)
