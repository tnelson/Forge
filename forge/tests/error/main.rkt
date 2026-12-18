#lang racket/base

;; Error tester
;;
;; How to use:
;;  1. Make a new file* that gives an error at compile- or run-time
;;  2. Add the file's name to the REGISTRY below
;;  3. Also add a regular expression or predicate** to the REGISTRY
;;  4. Run this file (main.rkt) to test
;;
;; ** Works the same way as RackUnit's check-exn <https://docs.racket-lang.org/rackunit/api.html>A

(require
  rackunit
  (only-in rackunit/text-ui run-tests)
  racket/runtime-path
  racket/port)

(define-runtime-path here ".")

;; -----------------------------------------------------------------------------

(define REGISTRY
  (list
    ;;;;;;;;;;;;;;;;;;;;;;;;
    ; Some error tests look at the specific source-location blamed
   
    ; misuse of predicates and helper functions with arguments/no-arguments
    (list "expect-predicate-args.frg" #rx"Element 1 of this block was an ill-formed")
    (list "expect-predicate-no-args.frg" #rx"expect-predicate-no-args.frg:13:45.*Tried to give arguments to a predicate, but it takes none")

    (list "expect-fun-args.frg" #rx".*expect-fun-args.frg:11.*got unknown expression type")
    
    (list "expect-fun-no-args.frg" #rx"expect-fun-no-args.frg:10:30.*Tried to give arguments to a function, but it takes none: xplayer")

    ;;;;;;;;;;;;;;;;;;;;;;;;

    (list "./malformed-test-double.frg" #rx"FOR-TOK") ;; regression
    
    ;;;;;;; Source locations ;;;;;;;
    (list "./loc/sig_use_loc_error.frg" #rx"sig_use_loc_error.frg:7:39") ; vs. reachable
    (list "./loc/field_use_loc_error.frg" #rx"field_use_loc_error.frg:7:29")   ; vs. reachable
    (list "./loc/ifte-error.frg" #rx"ifte-error.frg:9:5.*If-then-else needed consistent types")  
   
    (list "piecewise-bind-repeat.frg" #rx"rebinding detected")
    (list "piecewise-bind-combine.frg" #rx"may not be combined with complete bounds")
    (list "piecewise-bind-sigs.frg" #rx"would create a relation")
    (list "piecewise-bind-mix-ops.frg" #rx"mixed operators not allowed")
    (list "piecewise_domain_too_big.frg" #rx"Field spouse was bounded for atom")
   
    (list "hidden-wheat.frg" #rx"Invalid binding expression")
    (list "unstated_bounds.frg" #rx"Scope for Match was not declared")
    (list "multiple-positive-examples-failing.frg" #rx"Invalid example 'e1'.*?Invalid example 'e2'") 
   
    (list "abstract.frg" #rx"abstract")
    (list "bsl-ast-arrow.frg" #rx"is only used for field declaration in Froglet")
    (list "bsl-ast-intersect.frg" #rx"& operator")
    (list "bsl-ast-minus.frg" #rx"- operator")
    (list "bsl-ast-plus.frg" #rx"\\+ operator")
    (list "bsl-ast-star.frg" #rx"\\* operator")
    (list "bsl-ast-transitive-closure.frg" #rx"\\^ operator")
    (list "bsl-arrow.frg" #rx"is only used for field declaration in Froglet")
    (list "bsl-int-minus.frg" #rx"- operator")
    (list "bsl-join-right.frg" #rx"is not a field")
    (list "bsl-join-right2.frg" #rx"is not a field")
    (list "bsl-join-right3.frg" #rx"is not a field")
    (list "bsl-join-right4.frg" #rx"is not a field")
    (list "bsl-join-right5.frg" #rx"is not a field")
    (list "bsl-join-right6.frg" #rx"is not a field")
    (list "bsl-join.frg" #rx"not a singleton")
    (list "bsl-join2.frg" #rx"did not result in a singleton value")

    (list "bsl-join3.frg" #rx"not a singleton")
    (list "bsl-reachable.frg" #rx"field")
    (list "bsl-reachable2.frg" #rx"not a singleton")
    (list "bsl-set-singleton-equal.frg" #rx"singleton")
    (list "bsl-set.frg" #rx"not a singleton")
    (list "bsl-transpose-ast.frg" #rx"~ operator")

    (list "bsl-reachable-nonfield-varargs.frg" #rx"Field argument given to reachable is not a field")
    (list "bsl-reachable-nonfield.frg" #rx"Field argument given to reachable is not a field")
    (list "bsl-reachable-too-few-arguments.frg" #rx"The reachable predicate expected at least three arguments, given 2")

    (list "froglet-ast-arrow.frg" #rx"is only used for field declaration in Froglet")
    (list "froglet-ast-intersect.frg" #rx"invalid use of the &")
    (list "froglet-ast-minus.frg" #rx"invalid use of the -")
    (list "froglet-ast-plus.frg" #rx"invalid use of the \\+")
    (list "froglet-ast-star.frg" #rx"invalid use of the \\*")
    (list "froglet-ast-transitive-closure.frg" #rx"invalid use of the \\^")
    (list "froglet-ast-transpose.frg" #rx"invalid use of the ~ operator")
    (list "froglet-ast-notimplies.frg" #rx"parsing error")
    (list "froglet-arrow.frg" #rx"->")
    (list "froglet-http.frg" #rx"Field declaration")
    (list "froglet-int-minus.frg" #rx"invalid use of the -")
    (list "froglet-pred.frg" #rx"ill-formed predicate")
    (list "froglet-is-linear0.frg" #rx"was a binding expression")
    (list "froglet-join-right.frg" #rx"is not a field")
    (list "froglet-join-right2.frg" #rx"is not a field")
    (list "froglet-join-right3.frg" #rx"is not a field")
    (list "froglet-join-right4.frg" #rx"is not a field")
    (list "froglet-join-right5.frg" #rx"is not a field")
    (list "froglet-join-right6.frg" #rx"is not a field")
    (list "froglet-join.frg" #rx"not a singleton")
    (list "froglet-join2.frg" #rx"did not result in a singleton") 
    (list "froglet-join3.frg" #rx"not a singleton")
    (list "froglet-set-singleton-equal.frg" #rx"not a singleton")
    (list "froglet-set.frg" #rx"not a singleton")    
    (list "froglet-is-linear1.frg" #rx"Attempted to set or modify bound")

    (list "froglet-reachable-2.frg" #rx"is not a singleton")
    (list "froglet-reachable-3.frg" #rx"ill-formed predicate or helper function call")
    (list "froglet-reachable-4.frg" #rx"expected: at least 2")


; These checks are not implemented in the runtime last-checker
;    (list "froglet-reachable5.frg" #rx"reachable found no path to target")
;    (list "froglet-reachable6.frg" #rx"reachable cannot use field")

; This keyword is unsupported.
;    (list "froglet-ast-bind.frg" #rx"bind is not part of the language")
    
; TODO: shadowing error is being pre-empted by bad join error
;    (list "froglet-field-shadow.frg" #rx"expected a field")

; TODO: this error is bad (? because the join is within the reachable?)
;    (list "froglet-reachable1.frg" #rx"no field match")

    (list "example_electrum.frg" #rx"example foo: .* temporal")
    (list "example_impossible.frg" #rx"Invalid example 'onlyBabies'")
    (list "excluded-extender-value.frg" #rx"Bounds conflict for sig")
    (list "failed_sat.frg" #rx"Failed test")
    (list "failed_theorem.frg" #rx"failed.")
    (list "failed_sat.frg" #rx"Failed test")
    (list "failed_unsat.frg" #rx"Failed test")
    (list "failed_sat.frg" #rx"Failed test") 
    
    ;;; ? after * makes the match lazy, meaning it will match as few characters as 
    ;;; possible while still allowing the remainder of the regular expression to match.

    (list "multiple_test_failures.frg" #rx".*?quantified_necessary_assertion_for_isNotRoot.*? failed.*?Invalid example 'thisIsNotATree'.*?Test t1 failed")
    (list "properties_undirected_tree_underconstraint_multiple_errors.frg" #rx".*?necessary_assertion_for_isUndirectedTree.*? failed.*?quantified_necessary_assertion_for_isUndirectedTree.*?failed")
    (list "properties_undirected_tree_overconstraint_error.frg" #rx"sufficient_assertion_for_isUndirectedTree.*?failed.")
    (list "properties_directed_tree_sufficiency_error.frg" #rx".*?quantified_sufficient_assertion_for_bothRoots.*?failed.")
    (list "consistency-error.frg" #rx"Failed test thisisatestname")
    (list "inconsistency-error.frg" #rx"Failed test inconsistent_assertion_for_q_")
    (list "properties_directed_tree_necessity_error.frg" #rx"tnecc failed.")

    ;;; Parameter name shadowing errors
    (list "pred-param-shadows-field.frg" #rx"Parameter 'age' in predicate 'shadowsField' shadows an existing field")
    (list "pred-param-shadows-sig.frg" #rx"Parameter 'Person' in predicate 'shadowsSig' shadows an existing sig")
    (list "pred-param-shadows-pred.frg" #rx"Parameter 'helper' in predicate 'shadowsPred' shadows an existing predicate")
    (list "pred-param-shadows-fun.frg" #rx"Parameter 'getP' in predicate 'shadowsFun' shadows an existing function")
    (list "fun-param-shadows-field.frg" #rx"Parameter 'age' in function 'shadowsField' shadows an existing field")
    (list "fun-param-shadows-sig.frg" #rx"Parameter 'Person' in function 'shadowsSig' shadows an existing sig")
    (list "fun-param-shadows-pred.frg" #rx"Parameter 'helper' in function 'shadowsPred' shadows an existing predicate")
    (list "fun-param-shadows-fun.frg" #rx"Parameter 'getP' in function 'shadowsFun' shadows an existing function")

    (list "default-scope-raised-bounds.frg" #rx"Sig P must contain at least 3 atoms \\(children A, B, C need 1, 1, 1\\), so")
    (list "default-scope-raised-inst.frg" #rx"Sig A must contain at least 6 atoms, so")
    (list "test-unreferenced-pred.frg" #rx"Test does not reference p")
    (list "default-scope-raised-inst-child.frg" #rx"Sig P must contain at least 5 atoms \\(child C needs 5\\), so")
    (list "missing-scope-warning.frg" #rx"No scope was given for top-level sig\\(s\\) B, P, so the default \\(4\\) is used")

    ;;; And these tests ensure that you cannot have arbitrary expressions on the RHS of assertions
    (list "exp-on-rhs-assert.frg" #rx"parsing error")
    (list "exp-on-rhs-quantified-assert.frg" #rx"parsing error")
    (list "exp-on-rhs-inconsistency.frg" #rx"parsing error")
    (list "exp-on-rhs-consistency.frg" #rx"parsing error")

    (list "formula_comprehension_cardinality.frg" #rx"expected to be given")
    (list "formula_comprehension_multiplicity.frg" #rx"expected to be given")
    (list "hello.frg" #rx"parsing error")
    (list "bsl_multiple_failures.frg" #rx".*?Failed test t1.*?Failed test t2")
    (list "restriction-arity4-warning.frg" #rx"<: on a relation of arity 4 may be slow.*:> on a relation of arity 4 may be slow")
    
    (list "ill_typed_inst_columns_reversed.frg" #rx"age")
    (list "inst-undefined-bound-child-one.frg" #rx"for an ancestor of")
    (list "inst-lower-not-subset-upper.frg" #rx"Bound conflict for")
    (list "./loc/inst-bound-conflict.frg" #rx"inst-bound-conflict.frg:12:.*Bound conflict for")
    ; ni-only bounds are valid (upper derived from scope); tested in bounds-errors.frg
    (list "./loc/inst-bad-atom-inherit.frg" #rx"inst-bad-atom-inherit.frg:13:.*Bounds conflict.*child sig Child")
    (list "./loc/inst-bad-atom-field.frg" #rx"inst-bad-atom-field.frg:13:.*not in bounds for sig")

    (list "invalid-example.frg" #rx"Invalid example 'onlyBabies'")

    (list "no-temporal-ltl.frg" #rx"use of LTL operator without temporal problem_type")
    (list "no-temporal-ltl-evaluator.frg" #rx"use of LTL operator without temporal problem_type")

    (list "expr-in-comprehension-condition.frg" #rx"expected a formula")
    (list "non-expr-in-comprehension-domain.frg" #rx"expected a singleton or relational expression")
    (list "arity-in-comprehension-domain.frg" #rx"expected a singleton or relational expression of arity 1")

    (list "override-wrong-arity.frg" #rx"must have same arity")
    (list "override-no-overlap.frg" #rx"will never override anything")

    (list "run-given-non-formula.frg" #rx"Expected a formula but got something else")

    (list "int_literal_too_big.frg" #rx"could not be represented in the current bitwidth")

    (list "parsing_less_dash.frg" #rx"Negative numbers must not have blank space between the minus")

    ;; Mismatched type tests - pred
    (list "mismatched-arg-type-basic.frg"      #rx"Argument 1 of 1 given to predicate p2 is of incorrect type. Expected type in \\(\\(B\\)\\), but argument was in type \\(\\(A\\)\\)")
    (list "mismatched-arg-type-basic-univ.frg" #rx"Argument 1 of 1 given to predicate p2 is of incorrect type. Expected type in \\(\\(B\\)\\), but argument was in type \\(\\(univ\\)\\)") 
    (list "mismatched-arg-type-arity.frg" #rx"Argument 2 of 2 given to predicate p2 is of incorrect type. Expected type in \\(\\(B\\)\\), but argument was in type \\(\\(A\\)\\)")
    (list "mismatched-arg-type-no-quant.frg" #rx"Argument 1 of 1 given to predicate p1 is of incorrect type. Expected type in \\(\\(A\\)\\), but argument was in type \\(\\(C\\)\\)")
    (list "mismatched-arg-type-no-quant2.frg" #rx"Argument 2 of 2 given to predicate p2 is of incorrect type. Expected type in \\(\\(B\\)\\), but argument was in type \\(\\(A\\)\\)")
    (list "mismatched-arg-type-non-primsig.frg" #rx"Argument 1 of 1 given to predicate p2 is of incorrect type. Expected type in \\(\\(B\\)\\), but argument was in type \\(\\(A\\)\\)")
    (list "mismatched-arg-type-non-primsig2.frg" #rx"Argument 1 of 1 given to predicate p is of incorrect type. Expected type in \\(\\(C\\)\\), but argument was in type \\(\\(B\\)\\)")
    (list "tree-type-error.frg" #rx"Argument 1 of 1 given to predicate p is of incorrect type. Expected type in \\(\\(A\\) \\(B_child1\\)\\), but argument was in type \\(\\(B_child2\\)\\)")
    (list "mismatched-arg-type-int.frg" #rx"Argument 1 of 1 given to predicate p2 is of incorrect type. Expected type in \\(\\(Int\\)\\), but argument was in type \\(\\(A\\)\\)")

    ;; Mismatched type tests - fun
    (list "mismatched-arg-type-fun.frg" #rx"Argument 1 of 1 given to function f is of incorrect type. Expected type in \\(\\(A\\)\\), but argument was in type \\(\\(B\\)\\)")
    (list "mismatched-arg-type-fun-arity.frg" #rx"Argument 2 of 2 given to function f is of incorrect type. Expected type in \\(\\(A\\)\\), but argument was in type \\(\\(B\\)\\)")
    (list "mismatched-arg-type-fun-output.frg" #rx"The output of function f is of incorrect type")
    (list "mismatched-arg-type-fun-codomain.frg" #rx"The output of function f is of incorrect type")
    (list "mismatched-arg-type-fun-codomain-non-primsig.frg" #rx"The output of function f is of incorrect type")
    (list "mismatched-arg-type-fun-output-non-primsig.frg" #rx"The output of function f is of incorrect type")
    (list "mismatched-arg-type-fun-univ-output.frg" #rx"Expression was not a singleton value: univ")
    (list "mismatched-arg-type-fun-output-int.frg" #rx"The output of function f is of incorrect type")
    (list "mismatched-arg-type-fun-codomain-int.frg" #rx"The output of function f is of incorrect type")

    ;; priming error tests
    (list "priming-basic.frg" #rx"Prime operator encloses an expression that can never change over time: parent")
    (list "temporal-repeat-prime.frg" #rx"temporal-repeat-prime.frg:11:.*Prime operator encloses an expression that can never change over time")
    (list "temporal-op-nonvar.frg" #rx"^(?!.*Temporal operator.*Temporal operator).*temporal-op-nonvar.frg:12:[^\n]*Temporal operator `eventually` encloses a formula that can never change over time")
    (list "temporal-prev-nonvar.frg" #rx"^(?!.*Temporal operator.*Temporal operator).*temporal-prev-nonvar.frg:15:[^\n]*Temporal operator `prev_state` encloses a formula that can never change over time")
    
    (list "temporal-binary-nonvar.frg"
          (pregexp (string-append
                    "^(?!(.*Temporal operator){7})"
                    ".*temporal-binary-nonvar.frg:15:[^\n]*Temporal operator `until` has a right-hand side that can never change over time, so its left-hand side has no effect: \\(not \\(some n : Node \\| n in n.\\^next\\)\\)"
                    ".*temporal-binary-nonvar.frg:16:[^\n]*Temporal operator `releases` has a right-hand side"
                    ".*temporal-binary-nonvar.frg:17:[^\n]*Temporal operator `since` has a right-hand side"
                    ".*temporal-binary-nonvar.frg:18:[^\n]*Temporal operator `triggered` has a right-hand side"
                    ".*temporal-binary-nonvar.frg:19:[^\n]*Temporal operator `until` has a right-hand side"
                    ".*temporal-binary-nonvar.frg:20:[^\n]*Temporal operator `until` has a right-hand side")))
    (list "var-one-sig-warning.frg" #rx"var-one-sig-warning.frg:8:12[^\n]*var has no effect when applied to a one sig; Sun cannot vary over time")

    ;; The "is theorem" test construct is temporarily disabled in favor of "is checked";
    ;; it will be re-enabled for complete solver backends only
    (list "is_theorem_disabled.frg" #rx"use 'is checked' instead")

    ;; Bad option names
    (list "bad_option_name.frg" #rx"No such option")
    ;; Bad option types
    (list "bad_option_type.frg" #rx"requires an integer from 0 to 2")
    ;; Bad enum member 
    (list "bad_option_enum.frg" #rx"requires one of")
    (list "target-wrong-solver.frg" #rx"target-wrong-solver.frg:8:[^\n]*option problem_type target requires the CaDiCaL or PMaxSAT4J solver, but option solver was SAT4J")
    (list "target-outside-bounds-lower.frg" #rx"target-outside-bounds-lower.frg:7:[^\n]*The target for Node does not fit the bounds given. The bounds require `Node1, `Node2, which the target excludes")
    (list "target-outside-bounds-atom.frg" #rx"target-outside-bounds-atom.frg:7:[^\n]*The target for Node does not fit the bounds given. The target contains `Node2, which the bounds exclude")
    (list "target-mode-after-minimize.frg" #rx"target-mode-after-minimize.frg:8:39[^\n]*minimize_int does not take a target mode \\(far_noretarget\\)")
    (list "field-too-large-for-solver.frg" #rx"field-too-large-for-solver.frg:8:[^\n]*Field queens of Board has arity 4, with 261 atoms \\(including integers\\) in this run. The solver supports arity 4 only up to 215 atoms in total")
    (list "quant-over-set.frg" #rx"quant-over-set.frg:7:10.*Unsupported use of `set` in the declaration of X.*effectively existential")
    (list "paren-application.frg" #rx"paren-application.frg:5:31.*use square brackets: p\\[x\\], not p\\(x\\)")
    (list "override-empty-join.frg" #rx"override-empty-join.frg:11:[^\n]*Join always results in an empty relation.*Right argument of join \"\\(f \\+\\+ f\\)\"")
    (list "bitwidth-overlap-count.frg" #rx"Upper bound too large for given bit width; Sig: Q, Upper-bound: 9, Max-int: 7. Try a larger bit width")
  ))


;; -----------------------------------------------------------------------------

(define (run-error-tests registry)
  (printf "Error Tester: running ~s tests~n" (length registry))
  (flush-output)
  ; One Rackunit test-case per file (one failure won't stop later files)
  (for/list ((test+pred* (in-list registry)))
    (define test-name (car test+pred*))
    (define pred (cadr test+pred*))
    (test-case test-name
      (with-check-info*
        (list (make-check-name test-name))
        (lambda ()
          (check-exn pred (lambda ()
                            (define mocked-stderr (open-output-string))
                            ; Discard stdout
                            (parameterize ([current-error-port mocked-stderr]
                                           [current-output-port (open-output-nowhere)])
                              ; run test-name, and if a non-exception was raised, raise it as a user-error
                              (re-raise-strings (run-error-test test-name))
                              ; If we reach this point, no exception was raised. Thus, look in mocked stderr
                              (re-raise-strings (raise (get-output-string mocked-stderr)))
                              ; will also fail b/c not exception
                              ))))))))


(define (run-error-test test-name)
  (parameterize ([current-namespace (make-base-empty-namespace)]
                 [current-directory here]
                 ; If the file being tested installs a handler, restore after that file is done.
                 [uncaught-exception-handler (uncaught-exception-handler)])
    (let* ([root-module `(file ,(path->string (build-path here test-name)))])
      (dynamic-require root-module #f)
      (dynamic-require `(submod ,root-module execs) #f))))

(define-syntax-rule (re-raise-strings expr)
  (with-handlers ([string? raise-user-error]) expr))

;; -----------------------------------------------------------------------------

(module+ main
  (unless (zero?
            (run-tests
              (test-suite "error/main.rkt"
                (run-error-tests REGISTRY))))
    (exit 1)))


