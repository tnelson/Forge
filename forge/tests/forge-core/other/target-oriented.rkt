#lang forge/core


; These won't define lang checker hash
;#lang racket/base
;#lang racket 
(require syntax/parse/define (only-in racket/set list->set)
         (rename-in (only-in racket/base *) [* @*]))
(require (prefix-in @ rackunit))
(require (for-syntax racket/base racket/syntax))

; Tests for target-oriented interface. The tests in ../forge/target/ test the _forge language_
; for target _types_, but not for providing a specific target. Hence this module.

(sig Node)
(relation edges (Node Node))

; Because the macro below uses forge/functional, not forge/core, stateful option setters have no
; effect; we need to create Options ourselves
(define the-options
  (hash-set (hash-set forge:DEFAULT-OPTIONS 'problem_type 'target) 
            'solver 'CaDiCaL))
; Fallback solver, for a few smoke tests.
(define sat4j-options (hash-set the-options 'solver 'PMaxSAT4J))
  

; Create a Run, but don't open a visualizer
; We cannot use "test" here; we need to view the contents of the instance itself.
; Also, the "run" macro is a bit annoying to use here, so just use forge/functional.
(define-syntax (run-graph-test stx)
  (syntax-parse stx
    [(run-graph-test in-nodes in-edges in-distance in-preds node-scope
                     (~optional options #:defaults ([options #'the-options])))
     (syntax/loc stx
         (begin 
           (define target-run
             (make-run #:name (gensym)
                       #:preds '()
                       #:sigs (list Node)
                       #:relations (list edges)
                       #:scope (list (list Node node-scope))
                       #:options options
                       #:target (forge:Target (hash 'Node in-nodes 
                                                    'edges in-edges)
                                              in-distance)))
           
           (define target-gen (forge:make-model-generator (forge:get-result target-run) 'next))
           (define target-soln (target-gen))
           (define target-inst (first (Sat-instances target-soln)))
           (cond
             [(equal? 'close_noretarget in-distance)
              (@check-equal? (list->set (hash-ref target-inst 'Node)) (list->set in-nodes))
              (@check-equal? (list->set (hash-ref target-inst 'edges)) (list->set in-edges))]
             [else
              (@check-equal? (length (hash-ref target-inst 'Node)) node-scope)
              (@check-equal? (length (hash-ref target-inst 'edges)) (@* node-scope node-scope))])))]))


(run-graph-test '((Node0) (Node1))
                '((Node0 Node1) (Node1 Node0) (Node0 Node0) (Node1 Node1))
                'close_noretarget
                '()
                2)

(run-graph-test '()
                '()
                'close_noretarget
                '()
                3)

(run-graph-test '()
                '()
                'far_noretarget
                '()
                3)


(run-graph-test '((Node0) (Node1) (Node2))
                '((Node0 Node1) (Node1 Node2))
                'close_noretarget
                '()
                3)

(run-graph-test '()
                '()
                'far_noretarget
                '()
                3
                sat4j-options)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; One standalone check for the run macro, since the above all use make-run

(set-option! 'solver 'PMaxSAT4J)
(set-option! 'problem_type 'target)

(run target-oriented-run-macro-test
     #:preds []
     #:scope ([Node 2])
     #:target (hash 'Node '()
                    'edges '())
     #:target-distance close_noretarget)

(define target-gen (forge:make-model-generator (forge:get-result target-oriented-run-macro-test) 'next))
(define target-soln (target-gen))
(define target-inst (first (Sat-instances target-soln)))
(@check-equal? (hash-ref target-inst 'Node) empty)
(@check-equal? (hash-ref target-inst 'edges) empty)

; Invalid #:target-distance values are Forge errors
(@check-exn #rx"Unknown target distance \\(quote far_noretarget\\).*Write the mode without a quote: #:target-distance far_noretarget"
            (lambda ()
              (run quoted_mode #:scope ([Node 3]) #:target (hash 'Node '()) #:target-distance 'far_noretarget)
              (void)))
(@check-exn #rx"Unknown target distance farthest; expected one of: close_noretarget far_noretarget close_retarget far_retarget hamming_cover"
            (lambda ()
              (run unknown_mode #:scope ([Node 3]) #:target (hash 'Node '()) #:target-distance farthest)
              (void)))

; Test "trivial" problems, where just bounds are enough.
(set-option! 'solver 'CaDiCaL)
(define two-nodes '((Node0) (Node1)))
(define all-edges '((Node0 Node0) (Node0 Node1) (Node1 Node0) (Node1 Node1)))
(define swap-edges '((Node0 Node1) (Node1 Node0)))
(define-syntax-rule (first-answer run-form name)
  (let ([err (open-output-string)])
    (define answer
      (parameterize ([current-error-port err])
        run-form
        ((forge:make-model-generator (forge:get-result name) 'next))))
    (values answer (get-output-string err))))
(define (edges-of answer) (list->set (hash-ref (first (Sat-instances answer)) 'edges)))

(define-values (close-answer close-err)
  (first-answer (run t_close #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges swap-edges) #:target-distance close_noretarget) t_close))
(@check-true (forge:Sat? close-answer))
(@check-equal? (edges-of close-answer) (list->set swap-edges))
(@check-false (regexp-match? #rx"is not chosen by" close-err))

(define-values (far-answer far-err)
  (first-answer (run t_far #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges '()) #:target-distance far_noretarget) t_far))
(@check-equal? (edges-of far-answer) (list->set all-edges))

(define-values (far-re-answer far-re-err)
  (first-answer (run t_far_re #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges '()) #:target-distance far_retarget) t_far_re))
(@check-equal? (edges-of far-re-answer) (list->set all-edges))
(@check-false (regexp-match? #rx"is not chosen by" far-re-err))

; Test trivial _unsat_
(define-values (unsat-answer unsat-err)
  (first-answer (run t_unsat #:preds [(no Node)] #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges '()) #:target-distance close_noretarget) t_unsat))
(@check-false (forge:Sat? unsat-answer))

; If the run is untargeted, retargeting anchors on the first instance. 
; This applies even for "trivial" problems, where bounds alone suffice to get SAT.
(define (edge-counts name k)
  (define gen (forge:make-model-generator (forge:get-result name) 'next))
  (for/list ([_ (in-range k)]) (length (hash-ref (first (Sat-instances (gen))) 'edges))))
(set-option! 'target_mode 'close_noretarget)
(run u_close #:scope ([Node 2 2]))
(@check-equal? (edge-counts u_close 3) '(0 1 1))
(set-option! 'target_mode 'far_noretarget)
(run u_far #:scope ([Node 2 2]))
(@check-equal? (edge-counts u_far 3) '(0 4 3))
(set-option! 'target_mode 'close_retarget)
(run u_close_re #:scope ([Node 2 2]))
(define u-re-err (open-output-string))
(@check-equal? (parameterize ([current-error-port u-re-err]) (edge-counts u_close_re 2)) '(0 1))
(@check-false (regexp-match? #rx"is not chosen by" (get-output-string u-re-err)))

(run t_far_re2 #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges '()) #:target-distance far_retarget)
(@check-equal? (edge-counts t_far_re2 2) '(4 0))

; Without #:target-distance, defaults (target_mode from option, int minimized) 
(set-option! 'target_mode 'far_noretarget)
(run d_inst #:scope ([Node 2 2]) #:target (hash 'Node two-nodes 'edges '()))
(@check-equal? (edge-counts d_inst 1) '(4))
(run d_int #:scope ([Node 2 2]) #:target (card edges))
(@check-equal? (edge-counts d_int 1) '(0))

; Run bounds don't get dropped (e.g., #Int = k, affecting bitwidth)
(sig S #:one)
(relation v (S Int))
(inst v3 (= S (atom 'S0)) (= v (-> (atom 'S0) (sing (int 3)))))
(inst i3 (int= (card Int) (int 3)))
(define (first-v name)
  (cadr (first (hash-ref (first (Sat-instances ((forge:make-model-generator (forge:get-result name) 'next)))) 'v))))
(run f6_v3 #:preds [(one (join S v))] #:bounds [v3] #:target (join S v) #:target-distance close_noretarget)
(@check-equal? (first-v f6_v3) 3)
(run f6_i3_max #:preds [(one (join S v))] #:bounds [i3] #:target (join S v) #:target-distance far_noretarget)
(@check-equal? (first-v f6_i3_max) 3)
(run f6_i5_min #:preds [(one (join S v))] #:bounds [(int= (card Int) (int 5))] #:target (join S v) #:target-distance close_noretarget)
(@check-equal? (first-v f6_i5_min) -16)

; Invalid targets = Forge error 
(@check-exn #rx"Expected a partial instance as the target, or an integer-valued expression to optimize, but got \\(some Node\\)"
            (lambda () (run bad_formula #:target (some Node)) (void)))
(@check-exn #rx"Could not treat edges as an integer expression. Expected arity 1, got arity 2"
            (lambda () (run bad_arity #:target edges) (void)))
