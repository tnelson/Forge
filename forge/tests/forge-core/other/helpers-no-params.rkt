#lang forge/core

; Helpers with no parameters, in forge/core syntax.

(require (only-in rackunit check-true check-equal? check-exn))
(set-option! 'verbose 0)
(set-option! 'run_sterling 'off)

(sig A)
(relation r (A A))

; `const` binds the value itself; applying it is a box join.
(const kr r)
(check-true (node/expr? kr))
(check-equal? (node/expr-arity (kr A)) 1)

; Both spellings of a predicate with no parameters.
(pred p (some A))
(pred (q) (some A))
(pred #:wheat pw (some A))
(check-true (node/formula? p))
(check-true (node/formula? q))
(check-true (node/formula? (q)))

; A function with no parameters is its body.
(fun (allA) A)
(check-true (node/expr? allA))

; An Int-valued function with no parameters is an integer.
(fun (count) (card A))
(fun (three) 3)
(check-true (node/int? count))
(check-equal? three 3)

; Check wrong argument counts and arguments given when no parameters
(pred (linked x y) (in (-> x y) r))
(fun (succs x) (join x r))
(fun (edges) r)
(check-exn #rx"Predicate linked takes 2 arguments \\(x, y\\), but was given 1" (lambda () (linked A)))
(check-exn #rx"Function succs takes 1 argument \\(x\\), but was given 2" (lambda () (succs A A)))
(check-equal? (node/expr-arity (edges A)) 1)
(check-exn #rx"takes none: allA" (lambda () (allA A)))
(check-exn #rx"takes none: p" (lambda () (p A)))
(check-exn #rx"takes none: three" (lambda () (three A)))

(test const_value #:preds [(= (join A kr) (join A r))] #:expect checked)
(test preds_agree #:preds [(iff p q) (iff p pw)] #:expect checked)
(test fun_value   #:preds [(= allA A)] #:expect checked)
