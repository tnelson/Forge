#lang racket/base

(require racket/lazy-require racket/list racket/match
         (only-in forge/sigs-structs Run-run-spec Run-command Run-result Run-atoms Run-spec-preds
                  Unsat? Unsat-kind Sat? Relation? Relation-name get-option
                  get-all-rels is-solver-process-alive? is-run-closed?)
         forge/evaluator
         (prefix-in ast: forge/lang/ast)
         (only-in forge/utils/substitutor substitute-formula)
         (prefix-in tree: forge/utils/lazy-tree))

;; sigs-functional also uses the Sterling server. Load the solver entry point
;; on the first diagnostic request, after the model has finished loading.
(lazy-require [forge/sigs-functional (call-with-run-predicates)])
(provide near-miss-available? near-miss-rules find-near-miss find-near-miss/page
         near-miss-clauses (struct-out clause) (struct-out relaxed-formula))

(struct relaxed-formula (formula cases) #:transparent)

(define (near-miss-available? run result)
  (and (Unsat? result) (memq (Unsat-kind result) '(unsat no-counterexample))
       (eq? 'pardinus (get-option run 'backend))
       (eq? 'default (get-option run 'problem_type))
       ;; Reproduce only runs whose source command records its inputs.
       ;; Direct functional callers can supply an opaque or synthetic command.
       (command-option run '#:preds)
       (Unsat? (tree:get-value (Run-result run)))
       (not (is-run-closed? run))
       (is-solver-process-alive? run)))

(define (unfold f)
  (if (ast:node/fmla/pred-spacer? f) (unfold (ast:node/fmla/pred-spacer-expanded f)) f))

(struct clause (formula predicate site) #:transparent)

;; Distribute only through positive conjunctions and universal quantifiers.
;; In particular, two conjuncts under "some" must share a single witness.
;; Keep the source site of each clause even when we reattach outer binders.
(define (conjuncts f source [enclosing #f])
  (define (local? body)
    (define loc (ast:nodeinfo-loc (ast:node-info body)))
    (or (not source) (not (srcloc? loc)) (not (srcloc-source loc))
        (equal? (srcloc-source loc) source)))
  (match f
    [(ast:node/formula/constant _ 'true) '()]
    ;; A call to an imported predicate is a single local requirement.
    [(ast:node/fmla/pred-spacer _ name '() expanded)
     #:when (local? expanded)
     (define parts (conjuncts expanded source name))
     (if (and (= 1 (length parts)) (eq? expanded (clause-formula (car parts))))
         (list (clause f name expanded))
         parts)]
    [(ast:node/formula/op-on-formulas/&& _ children)
     (append-map (lambda (child) (conjuncts child source enclosing)) children)]
    [(ast:node/formula/quantified info 'all decls body)
     (define parts (conjuncts body source enclosing))
     (if (not (= (length parts) 1))
         (for/list ([part parts])
           (struct-copy clause part
             [formula (ast:node/formula/quantified info 'all decls (clause-formula part))]))
         (list (clause f enclosing f)))]
    [_ (list (clause f enclosing f))]))

(define (command-option run keyword)
  (define args (syntax->list (Run-command run)))
  (and (pair? args)
       (for/first ([key args] [value (cdr args)] #:when (eq? keyword (syntax-e key))) value)))

;; Forge expands a check into a run with (! (&& ...)) as its goal.
;; This syntax survives compilation, including when expansion-origin metadata
;; has been stripped from a cached model.
(define (check-command? run)
  (define preds (command-option run '#:preds))
  (and preds (match (syntax->datum preds)
               [(list (list '! (list '&& _ ...))) #t]
               [_ #f])))

(define (near-miss-clauses run)
  (define source (syntax-source (Run-command run)))
  (define (parts f) (conjuncts f source))
  (define preds (Run-spec-preds (Run-run-spec run)))
  (match preds
    [(list (ast:node/formula/op-on-formulas/! _ (list property)))
     #:when (check-command? run)
     ;; A check searches for a counterexample. Never relax the negated goal.
     (match (unfold property)
       [(ast:node/formula/op-on-formulas/=> _ (list assumptions goal))
        (values (list (clause (ast:!/func goal) #f goal)) (parts assumptions))]
       [_ (values (list (clause (car preds) #f property)) '())])]
    [_ (values '() (append-map parts preds))]))

;; The order is shared by the solver, checkboxes, history and evidence.
(define (near-miss-rules run)
  (define-values (fixed rules) (near-miss-clauses run))
  (values (map clause-formula fixed) (map clause-formula rules)))

;; Record the value of an operand and, where it reads a field directly, the
;; underlying field tuples in declaration order. Derived values (e.g. closure)
;; need not be members of any field. Keep that distinction for all arities.
;; Evaluate the ground operand, but display the expression under its bindings.
(define (observation run expr source [mult #f])
  (define value (evaluate run '() expr))
  (define entry (hash 'expression source 'value value))
  (define result (if mult (hash-set entry 'multiplicity mult) entry))
  (define (joined field key prefix?)
    (match (evaluate run '() key)
      [(list (list a))
       (values field (for/list ([row value]) (if prefix? (cons a row) (append row (list a)))))]
      [_ (values #f '())]))
  (define-values (field rows)
    (match expr
      [(? Relation? r) (values r value)]
      [(ast:node/expr/op-on-exprs/join _ _ (list key (? Relation? r))) (joined r key #t)]
      [(ast:node/expr/op-on-exprs/join _ _ (list (? Relation? r) key)) (joined r key #f)]
      [_ (values #f '())]))
  (if field
      (hash-set (hash-set result 'relation (Relation-name field)) 'tuples rows)
      result))

(define (explain run formula)
  (define (walk f original bindings [truth #f])
    (define source (unfold original))
    (define (result observations) (list (hash 'bindings bindings 'evaluations observations)))
    ;; Some evaluators cannot inspect every subexpression. The source formula
    ;; and any bindings already established still belong to the relaxation.
    (with-handlers ([exn:fail? (lambda (_) (result '()))])
      (match (unfold f)
        [(ast:node/formula/quantified _ q decls body)
         (define counterexamples? (eq? q 'all))
         (define query (ast:set/func decls (if counterexamples? (ast:!/func body) body)))
         (define matches (evaluate run '() query))
         (if (null? matches)
             (result (list (hash 'expression query 'value '())))
             (append*
              (for/list ([row matches])
                (define assignment
                  (for/list ([d decls] [a row])
                    (hash 'variable (car d) 'atom a)))
                (define grounded
                  (for/fold ([acc body]) ([d decls] [a row])
                    (substitute-formula run acc (get-all-rels run) (Run-atoms run) '()
                                        (car d) (if (number? a) (ast:sing/func (ast:int/func a))
                                                    (ast:atom/func a)))))
                (walk grounded (ast:node/formula/quantified-formula source)
                      (append bindings assignment) (not counterexamples?)))))]
        [(ast:node/formula/multiplicity _ mult expr)
         (result (list (observation run expr (ast:node/formula/multiplicity-expr source) mult)))]
        [(ast:node/formula/op-on-formulas/! _ (list child))
         (walk child (first (ast:node/formula/op-children source)) bindings (not truth))]
        [(ast:node/formula/op-on-formulas/=> _ (list _ consequent))
         #:when (not truth)
         (walk consequent (second (ast:node/formula/op-children source)) bindings)]
        [(ast:node/formula/op-on-formulas/&& _ children)
         #:when (not truth)
         (append* (for/list ([child children] [operand (ast:node/formula/op-children source)]
                             #:unless (evaluate run '() child))
                    (walk child operand bindings)))]
        [(? ast:node/formula/op? op)
         (result (for/list ([child (ast:node/formula/op-children op)]
                            [operand (ast:node/formula/op-children source)])
                   (observation run child operand)))]
        [_ (result '())])))
  (relaxed-formula formula (walk formula formula '())))

;; Return the Sat witness, relaxed rule indices, and their evidence on this witness.
;; If no correction remains, return #f and two empty lists.
(define (find-near-miss original result pins model-ns [previous '()])
  ;; The original arguments are already evaluated when Forge builds a run.
  ;; Retain the model-ns argument for existing callers.
  (define-values (sat ids evidence _)
    (find-near-miss/page original result pins previous #:lookahead? #f))
  (values sat ids evidence))

;; The fourth result tells the viewer whether to enable Next.
;; Grow a satisfiable subset of the source conjuncts with fixed structure,
;; bounds and pinned rules. Each rejected addition is UNSAT, and stays UNSAT
;; as the retained set grows. Its complement is an inclusion-minimal correction.
(define (find-near-miss/page original result pins previous #:lookahead? [lookahead? #t])
  (unless (near-miss-available? original result) (error 'near-miss "This result cannot be diagnosed."))
  (define-values (fixed rules) (near-miss-rules original))
  (define indexed (list->vector rules))
  (define (rule i) (vector-ref indexed i))
  (define (rule-indices? ids)
    (and (list? ids) (andmap (lambda (i) (and (exact-nonnegative-integer? i) (< i (vector-length indexed)))) ids)))
  (unless (and (rule-indices? pins) (list? previous)
               (andmap (lambda (ids) (and (pair? ids) (rule-indices? ids))) previous))
    (ast:raise-forge-error #:msg "Unknown near-miss rule selection." #:context (Run-command original)))
  ;; Each previous correction set must now have at least one satisfied member.
  ;; Grow the retained set under these disjunctions. At the end it contains a
  ;; member of every disjunction, so the correction is minimal even without
  ;; the blocking clauses. Rule indices distinguish equal-looking source sites.
  (define (block ids) (apply ast:||/func (map rule ids)))
  (define base (append (map block previous) fixed (map rule pins)))
  (define (sat? preds)
    (call-with-run-predicates original preds
      (lambda (_ result)
        (cond [(Sat? result) #t] [(Unsat? result) #f]
              [else (error 'near-miss "Solver returned unknown.")]))))
  (define eligible (for/vector ([i (in-range (vector-length indexed))] #:unless (member i pins)) i))
  (define total (vector-length eligible))

  ;; A satisfiable batch has satisfiable prefixes. Double the batch after
  ;; success, bisect a failing prefix, and drop only its first conflict.
  ;; This makes the same choices as adding one rule at a time in source order.
  (define (grow start kept dropped size [failed-end #f])
    (cond
      [(= start total) (values kept (reverse dropped))]
      ;; The prefix ending here already failed. All earlier rules in
      ;; that prefix were accepted, leaving just this one to reject.
      [(eqv? failed-end (add1 start))
       (grow (add1 start) kept (cons (vector-ref eligible start) dropped) 1)]
      [else
       (define count (if failed-end (quotient (- failed-end start) 2) (min size (- total start))))
       (define end (+ start count))
       (define batch (for/list ([i (in-range start end)]) (rule (vector-ref eligible i))))
       (define candidate (append batch kept))
       (if (sat? candidate)
           (grow end candidate dropped (* count 2) failed-end)
           (grow start kept dropped size end))]))

  (cond [(or (zero? total) (not (sat? base))) (values #f '() '() #f)]
        [else
         (define-values (kept ids) (grow 0 base '() 1))
         (when (null? ids) (error 'near-miss "The original conflict could not be reproduced."))
         ;; Look ahead from the fixed requirements, never the last witness.
         (define more? (and lookahead? (sat? (cons (block ids) base))))
         (call-with-run-predicates original kept
           (lambda (run sat)
             (unless (Sat? sat) (error 'near-miss "Unable to reproduce the witness."))
             (values sat ids (for/list ([i ids]) (explain run (rule i))) more?)))]))
