#lang racket/base

;; A Pardinus iterator can evaluate only its current solution. Keep values in
;; Sterling's history, and materialize an exact run only for a past query.
(require racket/lazy-require racket/list
         forge/sigs-structs forge/evaluator
         (prefix-in ast: forge/lang/ast)
         (only-in forge/lang/alloy-syntax/parser parse)
         (only-in forge/lang/alloy-syntax/tokenizer make-tokenizer))

(lazy-require [forge/sigs-functional (call-with-run-predicates)])
(provide evaluate-instance fork-trace)

(define (at n formula)
  (for/fold ([f formula]) ([_ (in-range n)]) (ast:next_state/func f)))

(define (atom a)
  (if (number? a) (ast:sing/func (ast:int/func a)) (ast:atom/func a)))

(define (combine op xs)
  (if (null? (cdr xs)) (car xs) (apply op xs)))

(define (binding rel tuples)
  (if (null? tuples)
      (ast:no/func rel)
      (ast:=/func rel
        (combine ast:+/func (for/list ([row tuples]) (combine ast:->/func (map atom row)))))))

;; Skip the built-in Int and succ (already fixed by the bitwidth), and any
;; solver-introduced Skolem relations, which aren't model declarations.
(define (freeze run data variable?)
  (for/list ([rel (get-all-rels run)]
             #:unless (or (equal? rel Int) (equal? rel succ))
             #:when (eq? variable? (and (ast:node/expr/relation-is-variable rel) #t)))
    (binding rel (hash-ref data (string->symbol (ast:relation-name rel))))))

(define (prefix run states count)
  (append (freeze run (car states) #f)
          (for*/list ([i (in-range count)]
                      [constraint (freeze run (list-ref states i) #t)])
            (at i constraint))))

(define (snapshot run sat)
  (define states (Sat-instances sat))
  (define loop (assq 'loop (Sat-metadata sat)))
  (define fixed (prefix run states (length states)))
  (if (not loop) fixed
      ;; Fix the infinite suffix as well as the displayed finite prefix.
      (let* ([start (second loop)] [period (- (length states) start)])
        (append fixed
          (for/list ([rel (get-all-rels run)] #:when (ast:node/expr/relation-is-variable rel))
            (define shifted (for/fold ([r rel]) ([_ (in-range period)]) (ast:prime/func r)))
            (at start (ast:always/func (ast:=/func rel shifted))))))))

(define (evaluate-instance run sat ns expression state #:current? [current? #f])
  (unless (and (exact-nonnegative-integer? state) (< state (length (Sat-instances sat))))
    (raise-user-error "Select a state in this trace."))
  (define expr
    (case (get-option run 'eval-language)
      [(surface) (parse "/no-name-evaluator" (make-tokenizer (open-input-string (format "eval ~a" expression))))]
      [(core) (read-syntax 'Evaluator (open-input-string expression))]
      [else (raise-user-error "Unknown evaluator language.")]))
  (define bindings (for/list ([a (Run-atoms run)] #:when (symbol? a)) `[,a (atom ',a)]))
  (define command (eval (datum->syntax #f `(let ,bindings ,expr)) ns))
  (define (query r result)
    (unless (Sat? result) (raise-user-error "Could not recover the selected instance."))
    (evaluate r '() command #:state state))
  (if current?
      (query run sat)
      (call-with-run-predicates run (snapshot run sat) query)))

;; Forge's CLI exposes next-P and next-C. For a fork keep the static
;; configuration and the prefix through the selected state, then require
;; a different successor. An empty prefix requests a new initial state.
(define (fork-trace run sat count [previous '()])
  (define states (Sat-instances sat))
  (unless (and (eq? 'temporal (get-option run 'problem_type))
               (exact-nonnegative-integer? count) (<= count (length states)))
    (raise-user-error "Select a state in this trace."))
  (define (successor solution)
    (define xs (Sat-instances solution))
    (define start (second (assq 'loop (Sat-metadata solution))))
    (list-ref xs (if (< count (length xs)) count
                     (+ start (modulo (- count start) (- (length xs) start))))))
  (define different
    (for/list ([seen (cons sat previous)])
      (define constraints (freeze run (successor seen) #t))
      (if (null? constraints) ast:false (at count (ast:!/func (combine ast:&&/func constraints))))))
  (define preds (append (Run-spec-preds (Run-run-spec run)) (prefix run states count) different))
  (call-with-run-predicates run preds (lambda (_ result) result)))
