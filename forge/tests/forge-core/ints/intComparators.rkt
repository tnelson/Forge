#lang forge/core

(require (only-in rackunit check-exn))

(set-option! 'verbose 0)

; > < =

(pred EQ
    (all ([i1 Int]
          [i2 Int])
        (iff (= (sum i1) (sum i2))
             (= i1 i2))))

(pred GT
    (all ([i1 Int]
          [i2 Int])
        (iff (int> (sum i1) (sum i2))
             (in i1 (join i2 (^ succ))))))

(pred LT
    (all ([i1 Int]
          [i2 Int])
        (iff (int< (sum i1) (sum i2))
             (in i1 (join (^ succ) i2)))))

; >= <= 

(pred GTE
    (all ([i1 Int]
          [i2 Int])
        (iff (int>= (sum i1) (sum i2))
             (in i1 (join i2 (* succ))))))

(pred LTE
    (all ([i1 Int]
          [i2 Int])
        (iff (int<= (sum i1) (sum i2))
             (in i1 (join (* succ) i2)))))

; != !> !< !>= !<=

(pred NEQ
    (all ([i1 Int]
          [i2 Int])
        (iff (!= (sum i1) (sum i2))
             (! (= (sum i1) (sum i2))))))

(test equal #:preds [EQ] #:expect checked)
(test greaterThan #:preds [GT] #:expect checked)
(test lessThan #:preds [LT] #:expect checked)
(test greaterThanEqual #:preds [GTE] #:expect checked)
(test lessThanEqual #:preds [LTE] #:expect checked)

(test notEqual #:preds [NEQ] #:expect checked)

; + is union not addition
; but because of the semantics of union, this works out without an exception
;(check-exn exn:fail:contract?
;           (lambda ()
;             (pred meow
;                   (= (int 5) (+ (int 3) (int 2))))))

; If a unary relation can't contain integers, using it in integer position is an error or warning.
(require (only-in rackunit check-true))
(sig Node)
(check-exn #rx"Node is used as an integer, but it cannot contain integers \\(possible types: Node\\)"
           (lambda () (run implicit_node #:preds [(int> Node (int 1))])))
(define sum-warning (open-output-string))
(set-option! 'verbose 1)
(parameterize ([current-error-port sum-warning])
  (run explicit_node #:preds [(int> (sum Node) (int 1))]))
(set-option! 'verbose 0)
(check-true (regexp-match? #rx"sum\\[Node\\] is always 0: Node cannot contain integers" (get-output-string sum-warning)))
