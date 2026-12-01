#lang forge/core

; Helpers with no parameters, in forge/core syntax.

(require (only-in rackunit check-true check-equal?))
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

(test const_value #:preds [(= (join A kr) (join A r))] #:expect checked)
(test preds_agree #:preds [(iff p q) (iff p pw)] #:expect checked)
(test fun_value   #:preds [(= allA A)] #:expect checked)
