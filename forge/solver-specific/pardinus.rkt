#lang racket/base

; Pardinus/Kodkod specific translation functions. Generally called from send-to-solver.rkt.

#| Print to KodKod-CLI order of operations:
    print configure
    declare univ size
    declare ints
    print Int sig (r0)
    print other sigs (r2 ... rm)
    print succ relation (r(m + 1))
    print other relations (r(m + 2) ... rn)
    print formula / assert formula (f0 ... fk)
    print solve
  |#
  


(require forge/sigs-structs
         forge/lang/ast
         forge/shared)
(require (prefix-in pardinus: forge/pardinus-cli/server/kks))
(require forge/solver-specific/translate-to-kodkod-cli
         forge/solver-specific/translate-from-kodkod-cli)

(require (prefix-in @ (only-in racket/base >= not - = and or max > < +))
         (only-in racket match first rest empty empty? set->list list->set set-intersect set-union
                         curry range index-of pretty-print filter-map string-prefix? string-split thunk*
                         remove-duplicates subset? cartesian-product match-define cons? set-subtract)
          racket/hash)

(require forge/solver-specific/pardinus-cores)
(require forge/solver-specific/pardinus-profile)

(provide send-to-kodkod get-next-kodkod-model)
(provide write-kodkod-problem kodkod-solve-raw process-kodkod-raw)

(define (send-to-kodkod run-name run-spec bitwidth all-atoms solverspec total-bounds bound-lower bound-upper run-constraints stdin stdout stderr)
  (define-values (all-rels core-map)
    (write-kodkod-problem run-name run-spec bitwidth all-atoms solverspec total-bounds bound-lower bound-upper run-constraints stdin))
  ; Wait for the acknowledgement before sending more messages.
  (pardinus:read-ack stdout stderr)
  (values all-rels core-map))

; Use lexicographic ordering for tuples of atom indices. 
(define (index-tuple<? t1 t2)
  (cond [(null? t1) #f]
        [(@= (car t1) (car t2)) (index-tuple<? (cdr t1) (cdr t2))]
        [else (@< (car t1) (car t2))]))

; Writes a problem (up to end-of-input) to `port` without waiting for acknowledgement. 
(define (write-kodkod-problem run-name run-spec bitwidth all-atoms solverspec total-bounds bound-lower bound-upper run-constraints port)
  
  ; Print targets
  (define-syntax-rule (pardinus-print lines ...)
    (pardinus:cmd [port] lines ...)) 

  (pardinus-print (pardinus:print-cmd (format "(with ~a" run-name)))
  (pardinus-print
   (pardinus:configure (format ":bitwidth ~a :solver ~a :max-solutions 1 :verbosity ~a :skolem-depth ~a :sb ~a :core-gran ~a :core-minimization ~a :log-trans ~a :no-overflow ~a ~a ~a~a~a"                               
                               bitwidth 
                               solverspec
                               (get-option run-spec 'engine_verbosity) ; see the Wiki for levels
                               (get-option run-spec 'skolem_depth)
                               (get-option run-spec 'sb) 
                               (get-option run-spec 'coregranularity)
                               (get-option run-spec 'core_minimization)
                               (get-option run-spec 'logtranslation)
                               (get-option run-spec 'no_overflow)
                               (if (equal? 'temporal (get-option run-spec 'problem_type))
                                   (format ":min-trace-length ~a" (get-option run-spec 'min_tracelength))
                                   "")
                               (if (equal? 'temporal (get-option run-spec 'problem_type))
                                   (format ":max-trace-length ~a" (get-option run-spec 'max_tracelength))
                                   "")
                               (let ([limit (get-option run-spec 'fol2bool_cache_record_limit)])
                                 (if limit (format " :fol2bool-cache-record-limit ~a" limit) ""))
                               (translation-profile-args run-spec)))
   (pardinus:declare-univ (length all-atoms)))

  ; Declare ints
  (define num-ints (expt 2 bitwidth))
  (pardinus-print
   (pardinus:declare-ints (range (@- (/ num-ints 2)) (/ num-ints 2)) ; ints
                          (range num-ints)))                        ; indexes

  ; to-tupleset :: List<List<int>>, int -> tupleset
  (define (to-tupleset arity eles)
    (if (empty? eles)
        (if (@= arity 1)
            'none
            (pardinus:product 'none (to-tupleset (sub1 arity) eles)))
        (pardinus:tupleset #:tuples eles)))

  ; Helper to map atom to its position in all-atoms; avoids repeated conversion. 
  (define atom-index (for/hash ([atom all-atoms] [idx (in-naturals)]) (values atom idx)))
  
  (define (get-atoms rel atom-names)
    (define atoms 
      (for/list ([tup atom-names])
        (for/list ([atom tup])
          (unless (hash-has-key? atom-index atom)
            (raise-forge-error
              #:msg (format "Atom `~a in bounds for ~a is not a member of any sig. Ensure all atoms in field or relation bounds are also declared in a sig bound. (all-atoms: ~a)"
                            atom (relation-name rel) all-atoms)
              #:context rel))
          (hash-ref atom-index atom))))
    (define ret (to-tupleset (relation-arity rel) (sort atoms index-tuple<?)))
    ret)

  (for ([rel (get-all-rels run-spec)]
        [bound total-bounds])
    (pardinus-print
     (pardinus:declare-rel
      (if (node/expr/relation-is-variable rel)
          (pardinus:x (relation-name rel))
          (pardinus:r (relation-name rel)))
      (get-atoms rel (bound-lower bound))
      (get-atoms rel (bound-upper bound)))))

  ; Declare assertions
  (define all-rels (get-all-rels run-spec))
  
  ; Keep track of which formula corresponds to which CLI assert
  ; for highlighting unsat cores.
  (define core-map (make-hash))
  (register-translation-profile-run! core-map run-name run-spec run-constraints)
  
  (for ([p run-constraints]
        [assertion-number (in-naturals)])
    (hash-set! core-map assertion-number p)
    (pardinus-print
     (pardinus:print-cmd-cont "(~a " (pardinus:f assertion-number))
     (translate-to-kodkod-cli run-spec p all-rels all-atoms '())
     (pardinus:print-cmd ")")
     (pardinus:assert (pardinus:f assertion-number))))
  
  ; target-oriented model finding may not impose an initial target, but might
  ; be used just to implement custom "next" strategies
  (when (equal? 'target (get-option run-spec 'problem_type))
    (define target (Run-spec-target run-spec))    
    (when target
      (for ([(rel-name atoms) (Target-target target)])
        (define relation (hash-ref (get-relation-map run-spec) (symbol->string rel-name)))
        (define sig-or-rel
          (if (@= (relation-arity relation) 1)
              (get-sig run-spec relation)
              (get-relation run-spec relation)))
        
        (pardinus-print
         (pardinus:declare-target 
          (pardinus:r (relation-name relation))
          (get-atoms relation atoms)))))

    ; Always say what mode; admittedly this won't always make sense if untargeted
    ; Conflate "target distance" declared with a concrete target and global mode.
    ;    Note well: the space of possible options should mirror the contract on this field.
    (pardinus-print
     (pardinus:print-cmd "(target-option target-mode ~a)"
                         (if target
                             (Target-distance target)
                             (get-option run-spec 'target_mode)))))

  ; Close the "with" scope.
  (pardinus-print (pardinus:print-cmd ")"))
  (pardinus-print (pardinus:print-eoi))

  ; Done with the problem spec. Return any needed shared data specific to this backend.
  (values all-rels core-map))

(define (format-statistics stats [from-solved-cache? #f])
  (define (stat key) (let ([entry (assoc key stats)]) (and entry (cadr entry))))
  (let* ([vars (stat 'size-variables)]
         [prim (stat 'size-primary)]
         [clauses (stat 'size-clauses)]
         [tt (stat 'time-translation)]
         [ts (stat 'time-solving)]
         [tb (stat 'time-building)]
         [tbstr (if tb (format "Parse (ms): ~a; " tb) "")]
         [tcx (stat 'time-core)]
         [tcstr (if tcx (format "; Core min (ms): ~a" tcx) "")]
         ; FOL2Bool Cache statistics may not be reported
         [hits (stat 'fol2bool-cache-hits)]
         [cachestr (if hits
                       (format "~nFOL2Bool cache: hits ~a; peak entries ~a; largest record ~a; resets ~a" hits
                               (stat 'fol2bool-cache-peak-entries)
                               (stat 'fol2bool-cache-largest-record)
                               (stat 'fol2bool-cache-resets))
                       "")])
    (if from-solved-cache?
        (format "#vars: ~a; #primary: ~a; #clauses: ~a~nVerdict from solve cache (when stored: ~atransl (ms): ~a; solving (ms): ~a)"
                vars prim clauses (if tb (format "parse (ms): ~a; " tb) "") tt ts)
    (format "#vars: ~a; #primary: ~a; #clauses: ~a~n~aTransl (ms): ~a; Solving (ms): ~a~a~a"
            vars prim clauses tbstr tt ts tcstr cachestr))))
  
; Print solve
(define (get-next-kodkod-model is-running? run-name all-rels all-atoms core-map stdin stdout stderr [mode ""])

  ; Print targets
  (define-syntax-rule (pardinus-print lines ...)
    (pardinus:cmd [stdin] lines ...)) 
  
  ; If the solver process isn't running at all, error:
  (unless (is-running?)
    (raise-user-error "KodKod server is not running."))
  ; If the solver is running, but this specific run ID is closed, user error
  (when (is-run-closed? run-name)
    (raise-user-error (format "Run ~a has been closed." run-name)))
    
  (pardinus-print (pardinus:solve run-name mode))
  (process-kodkod-raw (pardinus:read-solution stdout stderr) all-rels all-atoms core-map))

; What is the next result of `run-name`? 
(define (kodkod-solve-raw run-name mode stdin stdout stderr)
  (pardinus:cmd [stdin] (pardinus:solve run-name mode))
  (pardinus:read-solution stdout stderr))

; Converts a response into a result, printing statistics+core (if any).
(define (process-kodkod-raw raw all-rels all-atoms core-map #:from-solved-cache? [from-solved-cache? #f])
  (define result (translate-from-kodkod-cli
                  'run 
                  raw
                  all-rels 
                  all-atoms
                  core-map))
    
  (when (and (Unsat? result) (Unsat-core result)) ; if we have a core
    (when (@>= (get-verbosity) VERBOSITY_DEBUG)
      (printf "core-map: ~a~n" core-map)
      (printf "core: ~a~n" (Unsat-core result)))
    (when (@>= (get-verbosity) VERBOSITY_LOW) 
      (printf "Unsat core available (~a formulas):~n" (length (Unsat-core result))))
    (for ([id (Unsat-core result)]
          [idx (range (length (Unsat-core result)))])
               (pretty-print-core-formula idx (length (Unsat-core result)) id core-map)))
    
  (define stats (if (Sat? result) (Sat-stats result) (Unsat-stats result)))
  (when (@>= (get-verbosity) VERBOSITY_LOW)
    (displayln (format-statistics stats from-solved-cache?)))
  (report-translation-profile stats core-map)
  result)