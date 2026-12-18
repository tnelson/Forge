#lang typed/racket/base/optional

(require forge/types/ast-adapter)
(require forge/types/lazy-tree-adapter)

;; TODO TYPES:
;   Notice that we need to instantiate polymorphic functions often. E.g., 
; (inst map FAtom Tuple) <-- to mean we're mapping tuples to atoms

(define-type PiecewiseBounds (HashTable node/expr/relation PiecewiseBound))

(require/typed forge/last-checker
  [checkFormula (-> Run-spec node/formula (Listof Any) (HashTable Any Any) Void)])

;; Since sigs-structs.rkt is now typed, we can import directly
(require forge/sigs-structs)

(require forge/breaks)
(require forge/lang/bounds)
(require forge/shared
         forge/last-checker
         forge/utils/higher-order-check)
(require (prefix-in @ (only-in racket/base max + - >))
         (only-in racket match first rest empty empty? set->list list->set set-intersect set-union
                         curry range index-of pretty-print filter-map string-prefix? string-split thunk*
                         remove-duplicates subset? cartesian-product match-define cons? set-subtract
                         set-empty? build-list string-join take drop set-member?)
          racket/hash)
(require (only-in syntax/srcloc build-source-location-syntax))

; Solver-specific backend initializer functions. 

(require/typed forge/solver-specific/cvc5-server
  [(start-server smtlib:start-server) (-> Symbol Symbol 
  (Values Output-Port Input-Port Input-Port (-> Void) (-> Boolean)))])
(require/typed forge/pardinus-cli/server/kks
  [(start-server pardinus:start-server ) (-> Symbol Symbol (U False Path-String)
  (Values Output-Port Input-Port Input-Port  (-> Void) (-> Boolean)))]
  [(native-glucose-available? pardinus:native-glucose-available?) (-> Boolean)]
  [(predict-native-glucose-available? pardinus:predict-native-glucose-available?) (-> (U False Path-String) Boolean)]
  [(native-cadical-available? pardinus:native-cadical-available?) (-> Boolean)]
  [(predict-native-cadical-available? pardinus:predict-native-cadical-available?) (-> (U False Path-String) Boolean)]
  [(warning-count pardinus:warning-count) (-> Integer)]
  [(read-ack pardinus:read-ack) (-> Input-Port Input-Port Any)])

(require (only-in forge/solver-specific/solve-cache
                  solve-cache-verify? take-solve-expectation! verdict-meets-expectation? canonicalize-problem
                  jvm-key-properties problem-key solve-cache-lookup solve-cache-store! response-verdict
                  solve-cache-log!))

; Separate solver-specific translation for each solver backend
(require/typed forge/solver-specific/pardinus
  [send-to-kodkod (-> Symbol Run-spec Integer (Listof FAtom) Any Any Any Any 
                      (Listof node/formula) Output-Port Input-Port Input-Port 
                      (Values Any Any))]
  [get-next-kodkod-model (->* ((-> Boolean) Symbol Any (Listof FAtom) Any 
                               Output-Port Input-Port Input-Port)
                         (String) (U Sat Unsat Unknown))]
  [write-kodkod-problem (-> Symbol Run-spec Integer (Listof FAtom) Any Any Any Any
                            (Listof node/formula) Output-Port
                            (Values Any Any))]
  [kodkod-solve-raw (-> Symbol String Output-Port Input-Port Input-Port Any)]
  [process-kodkod-raw (->* (Any Any (Listof FAtom) Any) (#:from-solved-cache? Boolean) (U Sat Unsat Unknown))])

(require/typed forge/solver-specific/cvc5-tor
  [send-to-cvc5-tor (-> Symbol Run-spec Integer (Listof FAtom) Any Any Any Any 
                      (Listof node/formula) Output-Port Input-Port Input-Port 
                      (Values Any Any))]
  [get-next-cvc5-tor-model (->* ((-> Boolean) Symbol Any (Listof FAtom) Any 
                               Output-Port Input-Port Input-Port)
                         (String #:run-command (U False Syntax)) (U Sat Unsat Unknown))])

(provide send-to-solver reset-run-name-history! stop-solver-process!)

(define no-version-printed-yet #t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;    Run Logic    ;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Will be a Server-ports tuple if a server is active.
(: server-state (Boxof (U False Server-ports)))
(define server-state (box #f))

; Record the kind of backend and problem-type the process was started for. 
; If they change, Forge may need to restart its solver process with new parameters.
(: server-kind (Boxof Any))
(define server-kind (box #f))
; The fallback warning is given once per process.
(: cadical-fallback-warned (Boxof Boolean))
(define cadical-fallback-warned (box #f))

; In order to prevent a bad crash, keep track of run-names used in the past, 
; and throw a friendlier error if one is re-used. 
(define run-name-history (box (list)))
(define (reset-run-name-history!)
  (set-box! run-name-history (list)))

; This function is provided for scripting tests, but it is volatile; don't rely on it.
(define (stop-solver-process!)
  (define unboxed (unbox server-state))
  (when unboxed
    ((Server-ports-shutdown unboxed))
    (set-box! server-state #f)))

; Print version number, so students know to update
(define (print-version-number)
  (when (and no-version-printed-yet (>= (get-verbosity) VERBOSITY_LOW))
    (set! no-version-printed-yet #f)
    (printf "Forge version: ~a~n" forge-version)
    (let* ([git-info (forge-git-info)]
          [git-valid (pair? git-info)])
      (when git-valid
        (apply printf " branch: ~a~n commit: ~a~n timestamp: ~a~n" git-info)
      ; Check local forge version vs. latest version on main branch
      (let ([curr-forge-version (curr-forge-version)])
        (cond [(and (not (void? curr-forge-version)) (and git-valid (equal? (car git-info) "main"))) ; git install, main branch, successful retrieve
                  (if (equal? forge-version curr-forge-version)
                      (printf "Forge is up-to-date.~n")
                      (printf "Forge is out-of-date. You are on version ~a, but main is on version ~a.~n"
                              forge-version curr-forge-version))]
              [(or (void? curr-forge-version) (and git-valid (not (equal? (car git-info) "main")))) ; unsucessful git retrieve, or git install, but branched
                  (printf "Skipping version check vs. main branch.~n")]
              [(and (not git-valid) (not (void? curr-forge-version))) ; package install, successful retrieve
                  (if (equal? forge-version curr-forge-version)
                      (printf "Forge is up-to-date.~n")
                      (printf "Forge is out-of-date. You are on version ~a, but main is on version ~a.~n"
                              forge-version curr-forge-version))]))))
    
    (printf "To report issues with Forge, please visit ~a~n"
            "https://report.forge-fm.org")))


; In case of error, highlight an AST node if able. Otherwise, focus on the offending run command.
; Never returns; we don't use the #:raise? #f option of raise-forge-error.
(: raise-run-error (->* (String Syntax) ( (U False node) ) Nothing))
(define (raise-run-error message run-command [node #f])
  (if node
      (raise-forge-error #:msg message
                          #:context (nodeinfo-loc (node-info node)))
      (raise-forge-error #:msg message
                          #:context run-command)))

; The maximum number of tuples per relation (without considering types) that Pardinus supports.
(define KODKOD-MAX-TUPLES 2147483647)
(: max-atoms-at-arity (-> Integer Integer))
(define (max-atoms-at-arity arity)
  (let loop ([n : Integer 1])
    (if (> (expt (add1 n) arity) KODKOD-MAX-TUPLES) n (loop (add1 n)))))

; Pardinus will reject any field declaration that leads to more than MAX_INT (32-bit)
; tuples under the full set of atoms (without considering types).
(: check-field-sizes (-> Run-spec Syntax (Listof FAtom) Void))
(define (check-field-sizes run-spec run-command all-atoms)
  (when (equal? (get-option run-spec 'backend) 'pardinus)
    (define num-atoms (length all-atoms))
    (for ([rel (get-relations run-spec)])
      (define column-sigs (get-sigs run-spec rel))
      (define arity (length column-sigs))
      (when (> (expt num-atoms arity) KODKOD-MAX-TUPLES)
        (raise-forge-error
         #:msg (format "Field ~a of ~a has arity ~a, with ~a atoms (including integers) in this run. The solver supports arity ~a only up to ~a atoms in total. Consider reducing bitwidth, scopes, or reducing the field's arity."
                       (Relation-name rel) (Sig-name (first column-sigs))
                       arity num-atoms
                       arity (max-atoms-at-arity arity))
         #:context run-command)))))

; for each R in target, lower bound ⊆ target ⊆ upper bound
(: check-target-bounds (-> Run-spec (Listof bound) Syntax Void))
(define (check-target-bounds run-spec total-bounds run-command)
  (define target (Run-spec-target run-spec))
  (define tgt (and target (Target-target target)))
  (when (and (equal? 'target (get-option run-spec 'problem_type)) (hash? tgt))
    (: show (-> (Listof Any) String))
    (define (show tups)
      (define shown (for/list : (Listof String) ([t tups] [_ (in-range 5)])
                      (string-join (for/list : (Listof String) ([a (if (list? t) t (list t))])
                                     (if (symbol? a) (format "`~a" a) (format "~a" a)))
                                   "->")))
      (string-append (string-join shown ", ")
                     (if (@> (length tups) 5) (format ", and ~a more" (@- (length tups) 5)) "")))
    (for ([(rel-name tuples) (in-hash tgt)])
      (define b (findf (lambda ([b : bound]) (equal? rel-name (string->symbol (relation-name (bound-relation b)))))
                       total-bounds))
      (when (and b (list? tuples))
        (define missing (filter (lambda (t) (not (member t tuples))) (bound-lower b)))
        (define extra (filter (lambda (t) (not (member t (bound-upper b)))) tuples))
        (unless (and (null? missing) (null? extra))
          (raise-forge-error
           #:msg (format "The target for ~a does not fit the bounds given.~a~a"
                         rel-name
                         (if (null? missing) "" (format " The bounds require ~a, which the target excludes." (show missing)))
                         (if (null? extra) "" (format " The target contains ~a, which the bounds exclude." (show extra))))
           #:context run-command))))))

; Given a Run-spec structure, processes the data and communicates it to KodKod-CLI;
; then produces a stream to produce instances generated by KodKod, 
; along with a list of all of the atom names for sig atoms.
; (values results 
;          all-atoms 
;          (unbox server-state)
;          (Kodkod-current (length run-constraints) 0 0)
;          ; This becomes the "kodkod-bounds" field of the Run that is eventually created.
 ;         total-bounds)
(: send-to-solver (->* (Run-spec Syntax) (#:run-name Symbol)
                       (Values tree:node (Listof FAtom) Server-ports Kodkod-current (Listof bound))))
(define (send-to-solver run-spec run-command #:run-name [run-name (gensym)])
  (do-time "send-to-solver")
  
  (when (member run-name (unbox run-name-history))
    (raise-run-error (format "Run name ~a was re-used; please use a different run name.~n" run-name) run-command))
  (set-box! run-name-history (cons run-name (unbox run-name-history)))

  (print-version-number)

  (let ([min-len (get-option run-spec 'min_tracelength)]
        [max-len (get-option run-spec 'max_tracelength)])
    (when (and (equal? 'temporal (get-option run-spec 'problem_type))
               (exact-integer? min-len) (exact-integer? max-len) (> min-len max-len))
      (raise-forge-error
       #:msg (format "min_tracelength (~a) cannot be greater than max_tracelength (~a)." min-len max-len)
       #:context run-command)))

  ; Set up breakers on each relation. These may arise from declaration multiplicities like "lone"
  ; or from partial-instance annotations like "is linear".
  ; TODO TYPES: really? what about relations declared pfunc / is linear together?
  ; ** THIS MUST BE DONE BEFORE COMPUTING BOUNDS! **
  (for ([relation (get-relations run-spec)])
      ; Built-ins like int successor ("succ") can have #f as their break.
      (define the-breaker (Relation-breaker relation))
      (when the-breaker
        (break-rel relation the-breaker)))

  ; Produce bounds from scopes.
  ; On error, clear breaker state so it doesn't leak into the next run.
  (define-values (sig-to-bound relation-to-bound all-atoms)
    (with-handlers ([exn:fail? (lambda ([e : exn:fail]) (clear-breaker-state) (raise e))])
    (get-bounds run-spec run-command)))
  
  ; Get new bounds and constraints from breaks
  (: total-bounds (Listof bound))
  (define-values (total-bounds break-preds) 
    (let* ([sigs (get-sigs run-spec)]
           [sig-names : (Listof Symbol) (map Sig-name sigs)]
           [sig-bounds : (Listof bound) 
             (map (lambda ([sn : Symbol]) (hash-ref sig-to-bound sn)) 
                  sig-names)]
           [relation-bounds : (Listof bound) 
             (map (lambda ([rel : Relation]) (hash-ref relation-to-bound (Relation-name rel)))
                  (get-relations run-spec))]
           [total-bounds (append sig-bounds relation-bounds)]
           [sig-rels (filter (lambda ([sig : Sig]) (not (equal? (Sig-name sig) 'Int))) sigs)]
           [upper-bounds (for/hash : (Immutable-HashTable Sig (Listof FAtom)) ([sig sigs]) 
                           (values sig
                                   ((inst map FAtom Tuple) car (bound-upper (hash-ref sig-to-bound (Sig-name sig))))))]

           [relations-store (for/hash : (Immutable-HashTable Relation (Listof Sig)) ([relation (get-relations run-spec)]
                                       #:unless (equal? (Relation-name relation) 'succ))
                              (values relation (get-sigs run-spec relation)))]

           [extensions-store (for/hash : (Immutable-HashTable Sig Sig) ([sig sigs]
                                        #:when (Sig-extends sig))
                                (define extend (Sig-extends sig))
                                (define extend-sig (if extend (get-sig run-spec extend) #f))
                                (if extend-sig
                                  (values sig extend-sig)
                                  (raise (format "Internal error building extensions-store. Sig was: ~a" sig))))])
      (constrain-bounds total-bounds sig-rels upper-bounds relations-store extensions-store (named-atoms run-spec))))
  
  (clear-breaker-state)

  (define sigs-and-rels
    (append (State-sig-order (Run-spec-state run-spec))
            (State-relation-order (Run-spec-state run-spec))))
  (set! total-bounds (filter-map (lambda (name) 
                            (findf (lambda ([b : bound]) 
                                     (equal? name (string->symbol (relation-name (bound-relation b)))))
                                   total-bounds)) 
                          sigs-and-rels))

  (when (>= (get-verbosity) VERBOSITY_DEBUG)
    (displayln "--------------------------")
    (printf "Original PBindings: ~n~a~n~n" (Bound-pbindings (Run-spec-bounds run-spec)))
    (printf "sig-to-bound: ~n~a~n~n" sig-to-bound)
    (printf "relation-to-bound: ~n~a~n~n" relation-to-bound)
    (printf "all-atoms: ~n~a~n~n" all-atoms)
    (printf "total-bounds: ~n~a~n~n" total-bounds)
    (displayln "--------------------------"))


  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Prepare backend solver to receive bounded problem
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  ; Initializing our backend process, and getting ports for communication with it.
  ; This was originally just Kodkod; some of that terminology remains.
  (define backend (get-option run-spec 'backend))
  (define kind (list backend (get-option run-spec 'problem_type)))
  
  ; Pardinus will reject any non-MaxSAT solver in target mode.
  (when (and (equal? backend 'pardinus)
             (equal? 'target (get-option run-spec 'problem_type))
             (not (member (get-option run-spec 'solver) '(default CaDiCaL PMaxSAT4J))))
    (raise-forge-error
     #:msg (format "option problem_type target requires the CaDiCaL or PMaxSAT4J solver, but option solver was ~a. Remove the solver option, or set it to CaDiCaL or PMaxSAT4J."
                   (get-option run-spec 'solver))
     #:context run-command))
 
  (unless (equal? (unbox server-kind) kind) (stop-solver-process!))
  (set-box! server-kind kind)
  ; If the solve cache is on, don't start Pardinus unless it's necessary.
  (define use-solve-cache? (and (equal? backend 'pardinus)
                                (equal? (get-option run-spec 'solve_cache) 'on)))
  (define cache-java-exe : (U False Path-String)
    (let ([java-loc (get-option run-spec 'java_exe_location)])
      (and (path-string? java-loc) java-loc)))

  (: start-or-reuse-server! (-> Server-ports))
  (define (start-or-reuse-server!)
  (define unboxed (unbox server-state))
  (define-values (stdin stdout stderr shutdown is-running?)
    (cond
      ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
      ; if there is an active server state, and the server is running
      [(and unboxed ((Server-ports-is-running? unboxed)))
       (define sstate unboxed)
       (when (> (get-verbosity) VERBOSITY_LOW)
        (printf "~a solver process already running. Preparing to start new run with id ~a.~n" backend run-name))
       (values (Server-ports-stdin sstate) (Server-ports-stdout sstate) 
               (Server-ports-stderr sstate) (Server-ports-shutdown sstate)
               (Server-ports-is-running? sstate))]
      ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
      ; Backend=Kodkod; server isn't active/running
      [(equal? backend 'kodkod)
       (raise-forge-error #:msg "Pure Kodkod backend is no longer supported; please use `pardinus` backend instead." #:context run-command)]
      ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
      ; Backend=smtlibtor; server isn't active/running
      [(equal? backend 'smtlibtor)
       (printf "Will use SMT-LIB-v2 output. This is experimental functionality. Please ensure that cvc5 is on your path.~n")
       (define problem-type-smt (get-option run-spec 'problem_type))
       (unless (symbol? problem-type-smt)
         (raise-forge-error #:msg "problem_type option must be a symbol" #:context run-command))
       (smtlib:start-server 'stepper problem-type-smt)]
      ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
      ; Backend=Pardinus; server isn't active/running
      [(equal? backend 'pardinus)
       (when (>= (get-verbosity) VERBOSITY_HIGH)
         (printf "Starting/restarting Pardinus server (prior state=~a)...~n" (unbox server-state)))
       (define problem-type-pard (get-option run-spec 'problem_type))
       (unless (symbol? problem-type-pard)
         (raise-forge-error #:msg "problem_type option must be a symbol" #:context run-command))
       (define java-loc (get-option run-spec 'java_exe_location))
       (define java-exe : (U False Path-String)
         (cond [(not java-loc) #f]
               [(path-string? java-loc) java-loc]
               [else (raise-forge-error #:msg "java_exe_location must be #f or a path" #:context run-command)]))
       (pardinus:start-server
        'stepper ; always a stepper problem (there is a "next" button)
        ; 'default, 'temporal, or 'target (tells Pardinus which solver to load,
        ;  and affects parsing so needs to be known at invocation time)
        problem-type-pard
        ; control version of java used (by path string)
        java-exe)]

      [else (raise-forge-error #:msg (format "Invalid backend: ~a" backend) #:context run-command)]))

  ; Remember the solver process now. If this run fails before sending anything, 
  ; we want to use the existing process, rather than starting a new one.
  (set-box! server-state (Server-ports stdin stdout stderr shutdown is-running?))
  (Server-ports stdin stdout stderr shutdown is-running?))
  (: eager-ports (U False Server-ports))
  (define eager-ports (if use-solve-cache? #f (start-or-reuse-server!)))

  ; Confirm that if the user is invoking a custom solver, that custom solver exists
  (define solver-opt (get-option run-spec 'solver))
  
  ; Use Glucose (or CaDiCaL, if target-oriented) as the default if its native library is present.
  (define (resolve-default-solver) : Symbol
    (define choice
      (cond [(equal? 'target (get-option run-spec 'problem_type))
             (cond [(if use-solve-cache?
                        (pardinus:predict-native-cadical-available? cache-java-exe)
                        (pardinus:native-cadical-available?))
                    'CaDiCaL]
                   [else
                    (unless (unbox cadical-fallback-warned)
                      (set-box! cadical-fallback-warned #t)
                      (raise-forge-warning #:msg "Unable to load CaDiCaL solver; falling back to SAT4J"
                                           #:context run-command))
                    'PMaxSAT4J])]
            [(if use-solve-cache?
                 (pardinus:predict-native-glucose-available? cache-java-exe)
                 (pardinus:native-glucose-available?))
             'Glucose]
            [else 'SAT4J]))
    (when (>= (get-verbosity) VERBOSITY_HIGH)
      (printf "  Available default solver (~a) used.~n" choice))
    choice)

  (define solver-option : (U Symbol String)
    (cond [(equal? solver-opt 'default) (resolve-default-solver)]
          [(symbol? solver-opt) solver-opt]
          [(string? solver-opt) solver-opt]
          [else (raise-forge-error #:msg "solver option must be a symbol or string" #:context run-command)]))
  (define solverspec (cond [(symbol? solver-option)
                            solver-option]
                           [else (string-append "\"" solver-option "\"")]))
  (unless (symbol? solver-option)
    (unless (file-exists? solver-option)
      (raise-user-error (format "option solver specified custom solver (via string): ~a, but file did not exist."
                                solver-option))))
  
  ; Print configure and declare univ size
  ; Note that target mode is passed separately, nearer to the (solve) invocation
  (define bitwidth (get-bitwidth run-spec))


  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Generate top-level constraint for this run, execute last-checker
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  (: maybe-alwaysify (-> node/formula node/formula))
  (define (maybe-alwaysify fmla)
    (if (equal? 'temporal (get-option run-spec 'problem_type))
        ; Annotate the outer `always` to indicate it was added here. 
        (always/func #:info (update-annotation (node-info fmla) 'implicit-always #t) fmla)
        fmla))
  
  ; If in temporal mode, need to always-ify the auto-generated constraints but not the
  ;   predicates that come from users
  (define raw-implicit-constraints
    (append (get-sig-size-preds run-spec run-command sig-to-bound)
            (get-relation-preds run-spec)
            (get-extender-preds run-spec)
            ; Pardinus disregards every sig that doesn't appear in some constraint. 
            ; We want to see possible variations of that sig value, so "mention" everything.
            (for/list : (Listof node/formula) ([s (get-sigs run-spec)]
                                               #:unless (equal? (Sig-name s) 'Int))
              (in/func #:info (nodeinfo (nodeinfo-loc (node-info s)) 'checklangNoCheck #f) s s))
            break-preds))
  (define conjuncts-implicit-constraints
    (apply append (map maybe-and->list raw-implicit-constraints)))
  (define implicit-constraints
    (map maybe-alwaysify conjuncts-implicit-constraints))
  (define explicit-constraints
    (apply append (map maybe-and->list (Run-spec-preds run-spec)))) 
  (define run-constraints 
    (append explicit-constraints implicit-constraints))

  ; Run last-minute checks for errors  
  (for-each (lambda ([c : node/formula])
              (checkFormula run-spec c '() (get-checker-hash)))
            run-constraints)
  ; Finally, ensure that higher-order quantifiers can be Skolemized.
  (let ([skolem-depth (get-option run-spec 'skolem_depth)])
    (check-higher-order-quantifiers run-constraints
                                    (if (exact-integer? skolem-depth) skolem-depth 0)
                                    (if (symbol? backend) backend 'unknown)))
  (check-target-bounds run-spec total-bounds run-command)

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Beginning to send to solver. All type-checking must be complete _before_ this point.
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  
  (: get-next-model (-> String (U Sat Unsat Unknown)))
  (: run-ports Server-ports)
  (define-values (get-next-model run-ports)
    (if (not eager-ports)
        (solve-via-cache run-name run-spec kind bitwidth all-atoms solverspec total-bounds run-constraints
                         cache-java-exe start-or-reuse-server!)
        (let ([stdin (Server-ports-stdin eager-ports)]
              [stdout (Server-ports-stdout eager-ports)]
              [stderr (Server-ports-stderr eager-ports)]
              [is-running? (Server-ports-is-running? eager-ports)])
          (values
    ; If sending fails partway, stop the solver process and let the next run restart.
    (with-handlers ([exn:fail? (lambda ([e : exn:fail]) (stop-solver-process!) (raise e))])
    (cond [(equal? backend 'smtlibtor)
           (begin
             (define-values (all-rels core-map)
               (send-to-cvc5-tor run-name run-spec bitwidth all-atoms solverspec total-bounds bound-lower bound-upper run-constraints stdin stdout stderr))
             (lambda ([mode : String]) (get-next-cvc5-tor-model is-running? run-name all-rels all-atoms core-map stdin stdout stderr mode
                                                     #:run-command run-command)))]        
          [(equal? backend 'pardinus)
           (begin
             (define-values (all-rels core-map)
               (send-to-kodkod run-name run-spec bitwidth all-atoms solverspec total-bounds bound-lower bound-upper run-constraints stdin stdout stderr))
             (lambda ([mode : String]) (get-next-kodkod-model is-running? run-name all-rels all-atoms core-map stdin stdout stderr mode)))]
          [else (raise-forge-error #:msg (format "Invalid backend: ~a" backend) #:context run-command)]))
          eager-ports))))
           
     
  
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; DO NOT ADD MORE MESSAGES TO SOLVER AFTER THIS POINT
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  (define target-distance
    (and (equal? 'target (get-option run-spec 'problem_type))
         (let ([t (Run-spec-target run-spec)])
           (if t (Target-distance t) (get-option run-spec 'target_mode)))))
  (: get-next-model/warn (-> String (U Sat Unsat Unknown)))
  (define (get-next-model/warn mode)
    (define result (get-next-model mode))
    (when (and (memq target-distance '(close_retarget far_retarget hamming_cover))
               (Sat? result)
               (let ([md (Sat-metadata result)]) (and (list? md) (member '(trivial true) md))))
      (raise-forge-warning
       #:msg (format "every instance within this run's bounds satisfies its constraints, so the second instance is not chosen by ~a; instances from the third on are."
                     target-distance)
       #:context run-command))
    result)

  (: next-button (-> String tree:node))
  (define (next-button type)
    (tree:make-node/func get-next-model/warn type next-button))
  (: results tree:node)
  (define results
    (tree:make-node/func get-next-model/warn "start" next-button))

  (values results 
          all-atoms 
          run-ports
          (Kodkod-current (length run-constraints) 0 0)
          ; This becomes the "kodkod-bounds" field of the Run that is eventually created.
          total-bounds))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Pardinus backend for when the solver cache is on. Creates problem text and checks the cache.
; If it's a hit, use the first result. If it's a miss, invoke Pardinus and store its first result.
(: solve-via-cache (-> Symbol Run-spec Any Integer (Listof FAtom) Any (Listof bound)
                       (Listof node/formula) (U False Path-String) (-> Server-ports)
                       (Values (-> String (U Sat Unsat Unknown)) Server-ports)))
(define (solve-via-cache run-name run-spec kind bitwidth all-atoms solverspec total-bounds
                         run-constraints java-exe start-or-reuse-server!)
  (define out (open-output-string))
  (define-values (all-rels core-map)
    (write-kodkod-problem run-name run-spec bitwidth all-atoms solverspec total-bounds
                          bound-lower bound-upper run-constraints out))
  (define text (get-output-string out))
  (define expected (take-solve-expectation! run-name))
  (define canonical (canonicalize-problem text run-name))
  (define key (and canonical (problem-key canonical kind (jvm-properties java-exe))))
  (define cached (and key (solve-cache-lookup key run-name)))
  (define stored-verdict (response-verdict cached))
  ; FORGE_SOLVE_CACHE_VERIFY overrides the default use-cache option
  (define use-cache? (and stored-verdict expected (not (solve-cache-verify?))
                      (verdict-meets-expectation? stored-verdict expected)))
  (when key
    (solve-cache-log! (cond [use-cache? "hit"] [(not stored-verdict) "miss"] [(solve-cache-verify?) "verify"]
                            [expected "mismatch"] [else "no-expectation"])
                      key (format "~a\t~a" run-name (or expected "-"))))
  (cond
    [use-cache?
     ; Since the run's result was loaded from cache, the solver was never started. 
     ; Closing it does nothing, starting it should be an error. 
     (values (lambda ([mode : String])
               (if (equal? mode "start")
                   (process-kodkod-raw cached all-rels all-atoms core-map #:from-solved-cache? #t)
                   ;; *** Why is this a user-error rather than a forge-error?
                   (raise-user-error (format "Run ~a was answered from the solve cache and has no further results." run-name))))
             (Server-ports (open-output-string) (open-input-bytes #"") (open-input-bytes #"") void (lambda () #f)))]
    [else
     (define ports (start-or-reuse-server!))
     (define warnings-before (pardinus:warning-count))
     (with-handlers ([exn:fail? (lambda ([e : exn:fail]) (stop-solver-process!) (raise e))])
       (write-string text (Server-ports-stdin ports))
       (flush-output (Server-ports-stdin ports))
       (pardinus:read-ack (Server-ports-stdout ports) (Server-ports-stderr ports)))
     (values
      (lambda ([mode : String])
        (unless ((Server-ports-is-running? ports))
          (raise-user-error "KodKod server is not running."))
        (when (is-run-closed? run-name)
          (raise-user-error (format "Run ~a has been closed." run-name)))
        (define raw (kodkod-solve-raw run-name mode (Server-ports-stdin ports)
                                      (Server-ports-stdout ports) (Server-ports-stderr ports)))
        (define verdict (response-verdict raw))
        (when (and key verdict (equal? mode "start"))
          ; If verifying the cache (i.e., ignoring it and re-running), error if mismatch.
          (cond [(not stored-verdict)
                 (when (= warnings-before (pardinus:warning-count)) (solve-cache-store! key raw))]
                [(eq? verdict stored-verdict) (solve-cache-log! "verify-ok" key)]
                [else (solve-cache-log! "verify-FAILED" key)
                      (error 'solve-cache "stored verdict ~a differs from solver verdict ~a for run ~a"
                             stored-verdict verdict run-name)]))
        (process-kodkod-raw raw all-rels all-atoms core-map))
      ports)]))

; JVM properties, used as part of solver test-cache key. 
(: jvm-properties (-> (U False Path-String) String))
(define (jvm-properties java-exe)
  (define java (find-java-exe java-exe))
  (if (and java (file-exists? java))
      (jvm-key-properties (java-probe java))
      ""))

(: int-range (-> Integer Integer (Listof Integer)))
(define (int-range start excluded-end)
  (if (< excluded-end start) 
   empty 
   (build-list (@- excluded-end start) (lambda ([idx : Integer]) (@+ idx start)))))

;; The set of atoms named in a partial-instance _field_ bound.
;; (If the instance names an atom in a field, that atom is no longer interchangeable.)
(: named-atoms (-> Run-spec (Setof FAtom)))
(define (named-atoms run-spec)
  (define ub (Run-spec-bounds run-spec))
  (list->set (apply append (append
    (for/list : (Listof (Listof FAtom)) ([(rel sb) (in-hash (Bound-pbindings ub))] #:unless (Sig? rel))
      (define upper (sbound-upper sb))
      (apply append (append (set->list (sbound-lower sb)) (if upper (set->list upper) '()))))
    (for/list : (Listof (Listof FAtom)) ([pw (in-hash-values (Bound-piecewise ub))])
      (append (PiecewiseBound-atoms pw) (apply append (PiecewiseBound-tuples pw))))))))

(: get-bounds (-> Run-spec Syntax
                  (Values (HashTable Symbol bound) (HashTable Symbol bound) (Listof FAtom))))
(define (get-bounds run-spec run-command)
  ; Send user defined partial bindings to breaks
  (map instance (hash-values (Bound-pbindings (Run-spec-bounds run-spec))))
  
  ; Get KodKod names, min sets, and max sets of Sigs and Relations
  (define-values (sig-to-bound all-atoms) ; Map<Symbol, bound>, List<Symbol>
    (get-sig-bounds run-spec run-command))

  ; The check must come before relation bounds.
  (check-field-sizes run-spec run-command all-atoms)

  (define relation-to-bound ; Map<Symbol, bound>
    (get-relation-bounds run-spec run-command sig-to-bound))

  (values sig-to-bound relation-to-bound all-atoms))

; Produce a single AST node to blame for a given relation's bound, or #f if none available
(: get-blame-node (-> Run-spec node (U node False)))
(define (get-blame-node run-spec the-rel)
  (cond [(or (not (node/expr/relation? the-rel))
             (not (Run-spec? run-spec)))
         #f]
        [else        
         (define result (hash-ref (Bound-orig-nodes (Run-spec-bounds run-spec)) the-rel #f))
         (and result (first result))]))

; get-sig-bounds :: Run-spec -> Map<Symbol, bound>, List<Symbol>
; Given a Run-spec, assigns names to each sig, assigns minimum and maximum 
; sets of atoms for each, and find the total number of atoms needed (including ints).
(: get-sig-bounds (-> Run-spec Syntax (Values (HashTable Symbol bound) (Listof FAtom))))
(define (get-sig-bounds run-spec run-command)
  ;;;;; Helpers for extracting declared relational bounds from the run-spec
  (define pbindings (Bound-pbindings (Run-spec-bounds run-spec)))  

  (: get-bound-lower (-> Sig (U (Listof FAtom) False)))
  (define (get-bound-lower [sig : Sig])
    (: pbinding (U False sbound))
    (define pbinding (hash-ref pbindings sig #f))
    (and pbinding ;; !!!
          ((inst map FAtom Tuple) car (set->list (sbound-lower pbinding)))))

  (: get-bound-upper (-> Sig (U (Listof FAtom) False)))
  (define (get-bound-upper [sig : Sig])
    (: pbinding (U False sbound))
    (define pbinding (hash-ref pbindings sig #f))
    (and pbinding
          (sbound-upper pbinding)
          ((inst map FAtom Tuple) car (set->list (sbound-upper pbinding)))))

  ;;;;; Helpers for extracting declared numeric scopes from the run-spec
  (define scopes (Run-spec-scope run-spec))
  
  (: get-scope-lower (-> Sig (U False Integer)))
  (define (get-scope-lower sig)
    (define scope (hash-ref (Scope-sig-scopes scopes) (Sig-name sig) #f))
    (and scope (Range-lower scope)))
  
  (: get-scope-upper (-> Sig (U False Integer)))
  (define (get-scope-upper sig)
    (define scope (hash-ref (Scope-sig-scopes scopes) (Sig-name sig) #f))
    (and scope (Range-upper scope)))
  
  (: get-scope-lower-default (-> Sig Integer))
  (define (get-scope-lower-default sig)
    (let* ([actual (get-scope-lower sig)]
           [local-default (Scope-default-scope scopes)]
           [maybe-default-global-lower (Range-lower DEFAULT-SIG-SCOPE)]
           [maybe-local-default-int (if local-default (Range-lower local-default) #f)])
      (cond [actual actual]
            [maybe-local-default-int maybe-local-default-int]
            [maybe-default-global-lower maybe-default-global-lower]
            [else (raise-run-error (format "Internal error (~a): no lower bound in DEFAULT-SIG-SCOPE" sig) 
                                   run-command
                                   (get-blame-node run-spec sig))])))
  
  (: get-scope-upper-default (-> Sig Integer))
  (define (get-scope-upper-default sig)
    (let* ([actual (get-scope-upper sig)]
          [local-default (Scope-default-scope scopes)]
          [maybe-default-global-upper (Range-upper DEFAULT-SIG-SCOPE)]
          [maybe-local-default-int (if local-default (Range-upper local-default) #f)])
      (cond [actual actual]
            [maybe-local-default-int maybe-local-default-int]
            [maybe-default-global-upper maybe-default-global-upper]
            [else (raise-run-error (format "Internal error (~a): no upper bound in DEFAULT-SIG-SCOPE" sig) 
                                   run-command
                                   (get-blame-node run-spec sig))])))



  ; Map<Symbol, int>; keeps track of what the "next" generated atom ID should be
  (: curr-atom-number (HashTable Symbol Integer))
  (define curr-atom-number (make-hash))

  ; The atom names declared by the user in a partial instance
  (: all-user-atoms (Listof FAtom))
  (define all-user-atoms 
    (apply append (for/list : (Listof (Listof FAtom)) ([sig (get-sigs run-spec)]
                             #:when (hash-has-key? pbindings sig))
      (: the-bound sbound)
      (define the-bound (hash-ref pbindings sig))
      (: the-set (Setof Tuple))
      (define the-set (or (sbound-upper the-bound) (sbound-lower the-bound)))
      ((inst map FAtom Tuple) car (set->list the-set)))))

  ; Generate the "next" atom ID for a given sig, based on what's been generated/declared so far
  (: get-next-name (-> Sig Symbol))
  (define (get-next-name sig)
    (define atom-number (add1 (hash-ref curr-atom-number (Sig-name sig) (lambda () -1))))
    (let loop ([atom-number atom-number])
      (hash-set! curr-atom-number (Sig-name sig) atom-number)
      (define new-name (string->symbol (format "~a~a" (Sig-name sig) atom-number)))
      (if (member new-name all-user-atoms)
          (loop (add1 atom-number))
          new-name)))

  ; Generate <num> new names for sig <sig>
  (: generate-names (-> Sig Integer (Listof Symbol)))
  (define (generate-names sig num)
    (map (lambda (_) (get-next-name sig)) (range num)))

  ; Overall bounds data structures, will be modified as this procedure executes
  (: lower-bounds (HashTable Sig (Listof FAtom)))
  (define lower-bounds (make-hash))
  (: upper-bounds (HashTable Sig (Listof FAtom)))
  (define upper-bounds (make-hash))

  ; Helper to populate a sig's lower bound based on relational bound given
  ;   If any #:one children lack tuple-based lower bounds, there is a risk of inconsistency
  ;   since those children must receive a fresh atom name to denote (and for #:one sigs, LB=UB)
  (: fill-lower-by-bound (-> Sig (Listof FAtom)))
  (define (fill-lower-by-bound sig)
    (define children-lowers
      (apply append (map fill-lower-by-bound (get-children run-spec sig))))
    (define curr-lower (get-bound-lower sig))

    ; Check that Forge isn't be asked to choose atoms ambiguously
    (when (and (not curr-lower) (Sig-one sig))
      ;; TODO: issue here is we would rather report the ancestor too, and ideally the stxloc for the bind
      (raise-run-error (format "Example or inst named members for an ancestor of 'one' sig ~a but no member name was given for ~a. This can result in inconsistency; please give bounds for ~a." (Sig-name sig) (Sig-name sig) (Sig-name sig))
                       run-command
                       (get-blame-node run-spec sig)))
    
    (define true-lower
      (remove-duplicates
        (append children-lowers
                (or curr-lower (list)))))    
    (hash-set! lower-bounds sig true-lower)
    true-lower)

  ; Helper to populate a lower bound based on a numeric scope given
  (: fill-lower-by-scope (-> Sig (Listof FAtom)))
  (define (fill-lower-by-scope sig)
    (define children-lowers
      (apply append (map fill-lower-by-scope (get-children run-spec sig))))
    (define curr-lower-bound (get-bound-lower sig))
    (define curr-lower-scope (get-scope-lower-default sig))
    (define true-lower
      (remove-duplicates
        (if curr-lower-bound
            (append curr-lower-bound children-lowers)
            (append (generate-names sig (@- curr-lower-scope (length children-lowers))) children-lowers))))
    (hash-set! lower-bounds sig true-lower)
    true-lower)

  (: fill-upper-with-bound (->* (Sig) ((U (Listof FAtom) False)) Void))
  (define (fill-upper-with-bound sig [parent-upper #f])
    (define curr-upper (get-bound-upper sig))
    (if curr-upper
        (let ()
          (hash-set! upper-bounds sig curr-upper)
          (for ([child : Sig (get-children run-spec sig)])
            (fill-upper-with-bound child curr-upper)))
        (fill-upper-past-bound sig parent-upper)))
  
  (: fill-upper-past-bound (-> Sig (U (Listof FAtom) False) Void))
  (define (fill-upper-past-bound sig parent-upper)
    (when (get-bound-upper sig)
      (raise-run-error (format "Please specify an upper bound for ancestors of ~a." (Sig-name sig))
                       run-command (get-blame-node run-spec sig)))
    (if parent-upper
        (hash-set! upper-bounds sig parent-upper)
        (raise (format "internal error: parent-upper for ~a was absent" sig)))
    (for ([child : Sig (get-children run-spec sig)])
      (fill-upper-past-bound child parent-upper)))

  ; Atoms referenced in relation bindings or piecewise bounds. If any overlap
  ; with a hierarchy's surplus atoms, partition must be skipped to avoid conflicts.
  ; Checks both Bound-pbindings (complete relation bounds) and Bound-piecewise
  ; (per-atom relation bounds), since piecewise bounds are stored separately.
  (: inst-relation-atoms (Setof FAtom))
  (define pw-bounds (Bound-piecewise (Run-spec-bounds run-spec)))
  (define inst-relation-atoms
    (list->set
      (append
        ; Atoms from complete relation bindings (pbindings)
        (apply append
          (for/list : (Listof (Listof FAtom))
            ([rel (in-list (get-relations run-spec))]
             #:when (hash-has-key? pbindings rel))
            (define rel-bound (hash-ref pbindings rel))
            (define upper-tups
              (if (sbound-upper rel-bound)
                  (set->list (sbound-upper rel-bound))
                  '()))
            (define lower-tups
              (if (sbound-lower rel-bound)
                  (set->list (sbound-lower rel-bound))
                  '()))
            (apply append (append upper-tups lower-tups))))
        ; Atoms from piecewise relation bounds (Bound-piecewise)
        (apply append
          (for/list : (Listof (Listof FAtom))
            ([rel (in-list (get-relations run-spec))]
             #:when (hash-has-key? pw-bounds rel))
            (define pw-bound (hash-ref pw-bounds rel))
            (append (PiecewiseBound-atoms pw-bound)
                    (apply append (PiecewiseBound-tuples pw-bound))))))))

  ; Try to partition `shared` atoms among children to avoid cardinality constraints.
  ; Returns a list of per-child atom slices if partition is feasible, or #f for fallback.
  (: try-partition-shared (-> (Listof Sig) (Listof FAtom) (Listof FAtom) (U (Listof (Listof FAtom)) False)))
  (define (try-partition-shared children shared parent-lower)
    (define children-lower : (Listof FAtom)
      (apply append (map (lambda ([c : Sig]) (ann (hash-ref lower-bounds c) (Listof FAtom))) children)))
    (define child-needs : (Listof Integer)
      (for/list : (Listof Integer)
        ([child (in-list children)])
        (@max 0 (@- (or (get-scope-upper child) 0)
                     (length (ann (hash-ref lower-bounds child) (Listof FAtom)))))))
    (define total-need : Integer
      (foldl (lambda ([n : Integer] [acc : Integer]) (@+ n acc)) 0 child-needs))
    (cond
      ; A child without an explicit scope gets no slice; it may use any of its parent's atoms. 
      [(ormap (lambda ([child : Sig]) (not (get-scope-upper child))) children) #f]
      [(> total-need (length shared)) #f]  ; children need more than available
      ; The parent has atoms in its lower bound that aren't also in a child's lower bound (e.g., from `#Parent >= 3`)
      [(not (andmap (lambda ([a : FAtom]) (member a children-lower)) parent-lower)) #f]
      [(not (set-empty? (set-intersect inst-relation-atoms (list->set shared)))) #f]  ; relation inst conflict
      [else
       ; Build per-child slices via take/drop
       (let loop : (Listof (Listof FAtom))
         ([remaining : (Listof FAtom) shared]
          [ns : (Listof Integer) child-needs]
          [acc : (Listof (Listof FAtom)) '()])
         (if (empty? ns)
             (reverse acc)
             (loop (drop remaining (first ns))
                   (rest ns)
                   (cons (take remaining (first ns)) acc))))]))

  ; For use in situations where there is no existing upper (relational) bound
  ; clean-shared? is #t when `shared` contains only freshly generated atoms
  ; (no lower-bound atoms from any sig). Partition is only safe with clean pools.
  (: fill-upper-no-bound (-> Sig (Listof FAtom) Boolean Void))
  (define (fill-upper-no-bound sig shared clean-shared?)

    ; If the sig has a relational upper bound, don't try to resolve the possible
    ; atom names etc.; ask the user to give an explicit bound on the parent, too.
    (when (get-bound-upper sig)
      (raise-run-error (format "Please specify an upper bound for ancestors of ~a." (Sig-name sig))
                       run-command (get-blame-node run-spec sig)))
            
    (define curr-lower (ann (hash-ref lower-bounds sig) (Listof FAtom)))

    ; Before doing anything else, confirm that if *no* scope was given for this sig,
    ; that the declared scopes for its children, combined, are not bigger than the 
    ; number of available atoms:
    ;   * for a top-level sig: the default raised to fit its lower bound (if needed); and 
    ;   * for other sigs, the atoms passed down from the parent, plus its lower bound.
    ; This is consistent with Alloy, where many `one sig`s can increase the default.
    (when (not (get-scope-upper sig))
      ; A sig's candidate atoms are its curr-lower plus the atoms provided in shared 
      ; (which come from ancestor sigs).  If there's no scope, the sig's upper bound 
      ; just contains its candidates.      
      (define upper-budget
        (length (remove-duplicates (append curr-lower shared))))
      (define child-upper-declared-total
        (foldl (lambda ([curr : Sig] [acc : Integer])
                 (@+ acc (or (get-scope-upper curr) 0)))
               0
               (get-children run-spec sig)))
      (when (< upper-budget child-upper-declared-total)
        (raise-run-error
         (format "Scope for ~a was not declared, so ~a would be used. \
However, the total of declared and inferred child-sig scopes was ~a. \
Please declare a sufficient scope for ~a."
                 (Sig-name sig) upper-budget child-upper-declared-total (Sig-name sig))
          run-command
         (get-blame-node run-spec sig))))
    
    ; If the upper-bound's scope is bigger than the lower bound's current contents
    ;   (which should include child sigs' lower bounds), make room using atoms from parent.
    ; Otherwise, upper = lower, since there is no excess capacity.
    ; If a sig has no scope, it may use all of `shared`. 
    (define declared-upper (get-scope-upper sig))
    (if (or (not declared-upper) (> declared-upper (length curr-lower)))
        (hash-set! upper-bounds sig (append curr-lower shared))
        (hash-set! upper-bounds sig curr-lower))
    ; Recur on children, partitioning atoms when possible to avoid cardinality constraints.
    ; Partition is only attempted when shared is clean (no lower-bound atoms from siblings).
    (let ([children (get-children run-spec sig)])
      (unless (empty? children)
        (define slices (and clean-shared? (try-partition-shared children shared curr-lower)))
        (if slices
            ; PARTITION: each child gets its own clean atom slice
            (for ([child (in-list children)]
                  [slice (in-list slices)])
              (fill-upper-no-bound child slice #t))
            ; FALLBACK: all children share the pool; shared is dirty (includes curr-lower)
            (for ([child (in-list children)])
              (fill-upper-no-bound child (append curr-lower shared) #f))))))

  ; List of all atoms that come from sigs, except Int. Will change as this procedure runs.
  (: sig-atoms (Listof FAtom))
  (define sig-atoms (list))

  ; Start with each top-level sig
  (for ([root (get-top-level-sigs run-spec)]
        #:unless (equal? (Sig-name root) 'Int))
    (if (get-bound-upper root) ; Do we already have a tuple-based upper bound?
        (let ()           
          (fill-lower-by-bound root)
          (fill-upper-with-bound root))           
        (let ()
          (fill-lower-by-scope root) ; No tuple-based bound yet; extrapolate from scope
          (define lower-size (length (hash-ref lower-bounds root)))

          ; The budget for upper-bound atoms is either a declared size (if any) or
          ; the maximum of the lower-bound size and the default numeric bound (4). 
          (define upper-size
            (or (get-scope-upper root)
                (@max lower-size
                      (get-scope-upper-default root))))
          
          ; Handle a `for N` by itself 
          (define local-default (Scope-default-scope scopes))
          (define local-default-upper (and local-default (Range-upper local-default)))

          (when (and local-default-upper
                     (not (get-scope-upper root))
                     (> lower-size local-default-upper))
            ; Name the children, if any, whose lower bounds contribute atoms.
            (define contributing-kids
              (filter (lambda ([c : Sig]) (pair? (hash-ref lower-bounds c)))
                      (get-children run-spec root)))
            (define kid-sizes
              (map (lambda ([c : Sig]) (length (hash-ref lower-bounds c))) contributing-kids))
            (define cause
              (cond [(null? contributing-kids) ""]
                    [(null? (cdr contributing-kids))
                     (format " (child ~a needs ~a)" (Sig-name (car contributing-kids)) (car kid-sizes))]
                    [else
                     (format " (children ~a need ~a)"
                             (string-join (map (lambda ([c : Sig]) (symbol->string (Sig-name c))) contributing-kids) ", ")
                             (string-join (map number->string kid-sizes) ", "))]))
            (raise-forge-warning
             #:msg (format "Sig ~a must contain at least ~a atoms~a, so Forge implicitly raised its scope from the default (`for ~a`) to ~a."
                           (Sig-name root) lower-size cause local-default-upper lower-size)
             #:context run-command))

          ; Generate new names
          (: shared (Listof Symbol))
          (define shared (generate-names root (@- upper-size lower-size)))
          ; This function is also responsible for validating totals (we didn't go over budget)
          (fill-upper-no-bound root shared #t)))  ; root shared is always clean
    (set! sig-atoms (append sig-atoms (hash-ref upper-bounds root))))

  ; Ensure that top-level sigs are disjoint. Throw an error if user-provided bounds (or a bug) 
  ; have broken this invariant. 
  (define atom-owner : (HashTable FAtom Sig) (make-hash))
  (for* ([root (get-top-level-sigs run-spec)]
         #:unless (equal? (Sig-name root) 'Int)
         [a (hash-ref upper-bounds root)])
    (define other (hash-ref atom-owner a #f))
    (when other
      (raise-run-error
       (format "Top-level sigs must be disjoint, but the given bounds allow ~a and ~a to share atom `~a. Use different atom names, if possible."
               (Sig-name other) (Sig-name root) a)
       run-command
       (get-blame-node run-spec root)))
    (hash-set! atom-owner a root))

  ; Sibling sigs must likewise be disjoint. Upper bounds shared are sometimes (often!) necessary
  ; but shared _lower_ bounds should produce an error. 
  (for ([parent (get-sigs run-spec)]
        #:unless (equal? (Sig-name parent) 'Int))
    (define sibling-owner : (HashTable FAtom Sig) (make-hash))
    (for* ([child (get-children run-spec parent)]
           [a (ann (hash-ref lower-bounds child) (Listof FAtom))])
      (define other (hash-ref sibling-owner a #f))
      (when other
        (raise-run-error
         (format "Sibling sigs must be disjoint, but the given bounds require ~a and ~a to share atom `~a."
                 (Sig-name other) (Sig-name child) a)
         run-command
         (get-blame-node run-spec child)))
      (hash-set! sibling-owner a child)))

  ; Requirement: every atom that an abstract sig _must_ contain (i.e., in its lower bound) 
  ; must fit in some child, or else the run is unsat (likely unintentionally).
  (: check-abstract-sigs-covered (-> Void))
  (define (check-abstract-sigs-covered)
    (for ([parent (get-sigs run-spec)]
          #:when (Sig-abstract parent))
      (define children (get-children run-spec parent))
      (define (child-upper [c : Sig]) : (Listof FAtom) (hash-ref upper-bounds c))
      (define all-child-upper (remove-duplicates (apply append (map child-upper children))))
      (define parent-lower : (Listof FAtom) (hash-ref lower-bounds parent))
      (define uncovered (remove* all-child-upper parent-lower))
      ; Were the uncovered atoms named in a partial instance, or generated from a scope?
      (unless (or (empty? children) (empty? uncovered))
        (raise-run-error
         (if (member (first uncovered) all-user-atoms)
             (format "Atom `~a is in abstract sig ~a, but not in any of its children (~a)."
                     (first uncovered) (Sig-name parent)
                     (string-join (map (lambda ([c : Sig]) (symbol->string (Sig-name c))) children) ", "))
             (format "Abstract sig ~a must contain at least ~a atoms, but its children can contain at most ~a in total (~a)."
                     (Sig-name parent) (length parent-lower) (length all-child-upper)
                     (string-join (map (lambda ([c : Sig]) (format "~a: ~a" (Sig-name c) (length (child-upper c)))) children) ", ")))
         run-command
         (get-blame-node run-spec parent)))))
  (check-abstract-sigs-covered)

  ; Set the bounds for the Int built-in sig
  (: int-atoms (Listof FAtom))
  (define int-atoms
    (let* ([bitwidth (get-bitwidth run-spec)]
           [max-int (floor (expt 2 (sub1 bitwidth)))])
      (int-range (@- max-int) max-int)))
  
  ; We have access to Int, but be cautious
  (define int-sig (get-sig run-spec Int))
  (when int-sig
    (hash-set! lower-bounds int-sig int-atoms)
    (hash-set! upper-bounds int-sig int-atoms))

  ; Special case: allow sigs to extend Int.
  (define int-extenders (get-children run-spec Int))
  (for ([sig int-extenders])
    (hash-set! lower-bounds sig '())
    (hash-set! upper-bounds sig int-atoms))  

  (define all-atoms (append int-atoms sig-atoms))

  ; for ease of understanding, just sort by first atom
  (: tuple<? (-> Tuple Tuple Boolean))
  (define (tuple<? t1 t2)
    (define a1 (first t1))
    (define a2 (first t2))
    (cond [(and (symbol? a1) (symbol? a2))
           (symbol<? a1 a2)]
          [(and (number? a1) (number? a2))
           (< a1 a2)]
          [else (symbol? a1)]))  ; symbols sort before numbers

  ; Find the deepest descendant whose lower bound contributed atoms not in a sig's upper.
  ; Returns #f if no descendant is responsible (e.g. the sig's own bound is the issue).
  (: find-blame-descendant (-> Sig (Setof Tuple) (U Sig False)))
  (define (find-blame-descendant sig extra)
    (let loop ([cs : (Listof Sig) (get-children run-spec sig)])
      (cond
        [(empty? cs) #f]
        [else
         (define child (first cs))
         (define child-lower : (Listof FAtom)
           (hash-ref lower-bounds child (lambda () '())))
         (define child-tuples : (Listof Tuple)
           (map (inst list FAtom) child-lower))
         (if (not (set-empty? (set-intersect extra (list->set child-tuples))))
             ;; This child's subtree has extra atoms; recurse to find deeper culprit
             (or (find-blame-descendant child extra) child)
             (loop (rest cs)))])))

  ; Map<Symbol, bound>
  (define bounds-hash
    (for/hash : (HashTable Symbol bound) ([sig (get-sigs run-spec)])
      (let* ([name (Sig-name sig)]
             [rel sig]
             [lower (map (inst list FAtom) (hash-ref lower-bounds sig))]
             ; Override generated upper bounds for #:one sigs, unless they extend Int
             ; (In this case, we cannot generate an arbitrary atom for them, since Int atoms
             ;  have semantic value -- i.e., they are not isomorphic.)
             ; Moreover, if the user gave an upper bound (e.g., `A in `X + `Y`), add size 
             ; constraints that enforce only one of those atoms is used as the constant.
             [upper
              (cond [(and (Sig-one sig) (not (member sig int-extenders)) (not (get-bound-upper sig)))
                     lower]
                    [else
                     (map (inst list FAtom) (hash-ref upper-bounds sig))])])
        (define extra (set-subtract (list->set lower) (list->set upper)))
        (unless (set-empty? extra)
          (define blame (or (find-blame-descendant sig extra) sig))
          (raise-run-error
            (if (equal? blame sig)
                (format "Bounds conflict for sig ~a: lower bound includes ~a, but upper bound only allows ~a."
                        (Sig-name sig) (format-tuple-set extra) (format-tuple-set (list->set upper)))
                (format "Bounds conflict for sig ~a: child sig ~a's bound includes ~a, but ~a's upper bound only allows ~a."
                        (Sig-name sig) (Sig-name blame) (format-tuple-set extra) (Sig-name sig) (format-tuple-set (list->set upper)))    )
            run-command
            (get-blame-node run-spec blame)))
        (values name (bound rel
                            (sort (remove-duplicates lower) tuple<?)
                            (sort (remove-duplicates upper) tuple<?))))))

  (values bounds-hash all-atoms))

; Helper: format atom names with backticks for error messages
(: format-atoms (-> (Listof FAtom) String))
(define (format-atoms atoms)
  (string-join (map (lambda ([a : FAtom]) (format "`~a" a)) atoms) ", "))

; Helper: format atoms for use in a bounds suggestion (joined with +)
(: format-atoms-for-bounds (-> (Listof FAtom) String))
(define (format-atoms-for-bounds atoms)
  (string-join (map (lambda ([a : FAtom]) (format "`~a" a)) atoms) " + "))

; Helper: build detailed error message for bounds inconsistency
; Explains which atoms are missing from which sigs, and whether the sig had explicit bounds
(: bounds-error-detail (-> (Listof Tuple) (Listof Sig) (Listof (Listof FAtom))
                           (HashTable node/expr/relation sbound) String))
(define (bounds-error-detail problem-tuples sigs sig-atoms pbindings)
  (define details
    (for/list : (Listof (U False String)) ([col-idx (in-range (length sigs))])
      (define col-sig (list-ref sigs col-idx))
      (define col-sig-name (Sig-name col-sig))
      (define col-atom-set (list->set (list-ref sig-atoms col-idx)))
      (define atoms-in-col
        (list->set (map (lambda ([tup : Tuple]) (list-ref tup col-idx)) problem-tuples)))
      (define missing (set->list (set-subtract atoms-in-col col-atom-set)))
      (cond
        [(empty? missing) #f]
        [(hash-has-key? pbindings col-sig)
         (define declared (set->list col-atom-set))
         (format "~a not in bounds for sig ~a (has: ~a)"
                 (format-atoms missing) col-sig-name
                 (if (empty? declared) "none" (format-atoms declared)))]
        [else
         (format "~a used but sig ~a has no bounds in this inst/example (using default numeric scope). Add: ~a = ~a + ..."
                 (format-atoms missing) col-sig-name col-sig-name (format-atoms-for-bounds missing))])))
  (string-join (filter-map (lambda ([x : (U False String)]) x) details) "; "))

; get-relation-info :: Run-spec -> Map<Symbol, bound>
; Given a Run-spec, the atoms assigned to each sig, the atoms assigned to each name,
; and the starting relation name, assigns names to each relation
; and minimum and maximum sets of atoms for each relation.
(: get-relation-bounds (-> Run-spec Syntax (HashTable Symbol bound) (HashTable Symbol bound)))
(define (get-relation-bounds run-spec run-command sig-to-bound)  
  (: pbindings (HashTable node/expr/relation sbound))
  (define pbindings (Bound-pbindings (Run-spec-bounds run-spec)))
  (: piecewise PiecewiseBounds)
  (define piecewise (Bound-piecewise (Run-spec-bounds run-spec)))
  (: effective-default Range)
  (define effective-default (or (Scope-default-scope (Run-spec-scope run-spec)) DEFAULT-SIG-SCOPE))
 
  (: get-bound-lower (-> node/expr/relation (U False (Setof Tuple))))
  (define (get-bound-lower rel)
    (define pbinding (hash-ref pbindings rel #f))
    (and pbinding
          (sbound-lower pbinding)))
  
  (: get-bound-upper (-> node/expr/relation (U False (Setof Tuple))))
  (define (get-bound-upper rel)
    (define pbinding (ann (hash-ref pbindings rel #f) (U False sbound)))
    (and pbinding
          (sbound-upper pbinding)))
  (: get-bound-piecewise (-> node/expr/relation (U False PiecewiseBound)))
  (define (get-bound-piecewise rel)
    (hash-ref piecewise rel #f))

  (define without-succ
    (for/hash : (HashTable Symbol bound) ([relation (get-relations run-spec)]
               #:unless (equal? (Relation-name relation) 'succ))
      (: sigs (Listof Sig))
      (define sigs (get-sigs run-spec relation))
      
      (define sig-atoms (map (lambda ([a-sig : Sig]) 
                                  (define sig-name (Sig-name a-sig))
                                  (: upper-tups (Listof Tuple))
                                  (define upper-tups (bound-upper (hash-ref sig-to-bound sig-name)))
                                  (map (lambda ([tup : Tuple]) (car tup))
                                       upper-tups))
                             sigs))
      
      ; in-sig-product checks membership in the product of column types, without first 
      ; building the product itself (which can be performance intensive)
      (define col-sets (map (lambda ([atoms : (Listof FAtom)]) (list->set atoms)) sig-atoms))
      (: in-sig-product? (-> Tuple Boolean))
      (define (in-sig-product? tup)
        (and (= (length tup) (length col-sets))
             (for/and : Boolean ([a : FAtom tup] [cs : (Setof FAtom) col-sets]) (set-member? cs a))))
      (: upper (Listof Tuple))
      (define upper                   
        (let ([upper-bound-value (get-bound-upper relation)]
              [piecewise-bound-value (get-bound-piecewise relation)])
          (cond
            [(and piecewise-bound-value upper-bound-value)
             ; Error condition -- should never have both complete and piecewise on the same relation
             (raise-run-error (format "~a upper-bound had both complete and piecewise components, could not resolve them."
                                   relation) run-command
                              (get-blame-node run-spec relation))]
            [piecewise-bound-value
             ; for each admissible atom (taken from first component of the relation's declaration):
             ;   Where a piecewise entry exists: intersect with cartesian product of restricted universe.
             ;   otherwise: include the full cartesian-product for the restriction outside of that domain
             (define pw-domain (PiecewiseBound-atoms piecewise-bound-value))
             
             ; If the piecewise domain is not contained by the sig atoms, something has gone wrong;
             ; perhaps the sig was defined by numeric scope?
             (unless (subset? (list->set pw-domain) (list->set (first sig-atoms)))
               (define undeclared (set->list (set-subtract (list->set pw-domain) (list->set (first sig-atoms)))))
               (raise-run-error (format "Field ~a was bounded for atom(s): ~a, but the corresponding sig ~a contained only ~a. This might be caused by an inst or example not providing a value or bound for the sig; recall the default scope of ~a through ~a atoms will apply if no scope or bound is given."
                                        (Relation-name relation) undeclared (first sigs) (first sig-atoms) (Range-lower effective-default) (Range-upper effective-default))
                         run-command (get-blame-node run-spec relation)))

             ; Range check:
             (define pw-tuples (PiecewiseBound-tuples piecewise-bound-value))
             (define pw-dropped (filter (lambda ([tup : Tuple]) (not (in-sig-product? tup))) pw-tuples))
             (unless (empty? pw-dropped)
               (raise-run-error (format "For field ~a of ~a: ~a"
                                        (Relation-name relation) (Sig-name (first sigs))
                                        (bounds-error-detail pw-dropped sigs sig-atoms pbindings))
                                run-command
                                (get-blame-node run-spec relation)))

             (define unbounded-firsts
               (filter (lambda ([atom : FAtom]) (not (member atom pw-domain))) (first sig-atoms)))
             (define out-of-domain (apply cartesian-product (cons unbounded-firsts (rest sig-atoms))))
             
             ; Piecewise `ni` gives a lower bound.
             (if (equal? (PiecewiseBound-operator piecewise-bound-value) 'ni)
                 (apply cartesian-product sig-atoms)
                 (set->list (set-union (list->set pw-tuples) (list->set out-of-domain))))]

            [upper-bound-value
             ; When the complete upper bound exists, every tuple it contains must be within the 
             ; product-of-sigs in the relation's declaration.
             (define dropped (filter (lambda ([tup : Tuple]) (not (in-sig-product? tup)))
                                     (set->list upper-bound-value)))
             (unless (empty? dropped)
               (define owner-sig (first sigs))
               (define detail (bounds-error-detail dropped sigs sig-atoms pbindings))
               (raise-run-error (format "For field ~a of ~a: ~a"
                                        (Relation-name relation) (Sig-name owner-sig) detail)
                                run-command
                                (get-blame-node run-spec relation)))
             (set->list upper-bound-value)]
            [else
             ; no upper-bound given, default to cartesian product of universe, restricted
             ; to the sig-sequence in relation's declaration
             (apply cartesian-product sig-atoms)])))
      

      ; Piecewise lower bounds were handled in sigs-functional, before send-to-solver is called.
      (define lower                   
        (let ([bound-lower (get-bound-lower relation)])
            (if bound-lower
                (set->list (set-union bound-lower (list->set empty)))
                empty)))      

      ; Skip building the upper-bound set if we have no lower bound.
      (define problem-tuples
        (if (empty? lower) empty (set->list (set-subtract (list->set lower) (list->set upper)))))
      (unless (empty? problem-tuples)
        (define owner-sig (first sigs))
        (define detail (bounds-error-detail problem-tuples sigs sig-atoms pbindings))
        (raise-run-error (format "For field ~a of ~a: ~a"
                                 (Relation-name relation) (Sig-name owner-sig) detail)
                         run-command
                         (get-blame-node run-spec relation)))
      
      (values (Relation-name relation) 
              (bound relation lower upper))))
  
  (: upper-on-int (Listof Tuple))
  (define upper-on-int (bound-upper (hash-ref sig-to-bound 'Int)))
  (: ints (Listof FAtom))
  (define ints (map (ann car (-> Tuple FAtom)) upper-on-int))
  (: succ-tuples (Listof (Listof FAtom)))
  ;; Int tuples are sorted numerically by tuple<?, so ints is in ascending order.
  (define succ-tuples (map 
                       (inst list FAtom)
                       (reverse (rest (reverse ints))) (rest ints)))
  (hash-set without-succ 'succ (bound succ succ-tuples succ-tuples)))

; get-sig-size-preds :: Run-spec -> List<node/formula>
; Creates assertions for each Sig to restrict
; it to the correct lower/upper bound.
(: get-sig-size-preds (-> Run-spec Syntax (HashTable Symbol bound) (Listof node/formula)))
(define (get-sig-size-preds run-spec run-command sig-to-bound) 
  (define max-int (expt 2 (sub1 (get-bitwidth run-spec))))
  (define lists (for/list : (Listof (Listof node/formula)) ([sig (get-sigs run-spec)]
               #:unless (equal? (Sig-name sig) 'Int))
      (match-define (bound rel bound-lower bound-upper) (hash-ref sig-to-bound (Sig-name sig)))
      (define-values (bound-lower-size bound-upper-size) (values (length bound-lower) (length bound-upper)))
      (match-define (Range int-lower int-upper) 
        (hash-ref (Scope-sig-scopes (Run-spec-scope run-spec)) (Sig-name sig) (lambda () (Range #f #f))))

      ; Sub-optimal, because it points to the sig definition
      (define info (nodeinfo (nodeinfo-loc (node-info sig)) 'checklangNoCheck #f))

      ; Bounds that force more atoms than a provided (i.e., not default) scope are an error.  
      (when (and int-upper (> bound-lower-size int-upper))
        (raise-run-error
         (format "Sig ~a must contain at least ~a atoms, but its scope allows at most ~a."
                 (Sig-name sig) bound-lower-size int-upper)
         run-command
         (get-blame-node run-spec sig)))

      ; Do we need to enforce numeric scope by means other than bounds?
      ; (This can sometimes happen when a sig extends another and there is ambiguity
      ;  in how bounds should be resolved. e.g., sig A {} sig B extends A {}
      ;  run {} for 4 A, 3 B.
      (define need-lower? (and int-lower (> int-lower bound-lower-size)))
      (define need-upper? (and int-upper (< int-upper bound-upper-size)))
      
      ; Guard against overflow when we need to use cardinality constraints for scopes. 
      ; The checks below reject negative counts, but wrapping to exactly 0 would pass
      ; the cardinality constraints produced. Throw an error in this case to avoid silent failure.
      (define may-wrap? (>= bound-upper-size max-int))
      (when (and need-upper?
                 (>= bound-upper-size (+ (* 2 max-int) (if (and need-lower? int-lower) int-lower 0))))
        (raise-run-error (format (string-append "Too many possible atoms for given bit width; "
                                                "Sig: ~a, Possible atoms: ~a, Max-int: ~a")
                                 (Sig-name sig) bound-upper-size (sub1 max-int))
                         run-command
                         (get-blame-node run-spec sig)))
      (define card (card/func #:info info sig))
      (define card-negative (int</func #:info info card (int/func #:info info 0)))
      (append
        (if (and need-lower? int-lower)
            (let ()
              (unless (< int-lower max-int)
                (raise-run-error (format (string-append "Lower bound too large for given bit width; "
                                                        "Sig: ~a, Lower-bound: ~a, Max-int: ~a. "
                                                        "Try a larger bit width (e.g., `for 5 Int`).")
                                         (Sig-name sig) int-lower (sub1 max-int))
                                 run-command
                                 (get-blame-node run-spec sig)))
              (define at-least (||/func #:info info
                                        (int</func #:info info (int/func #:info info int-lower) card)
                                        (int=/func #:info info (int/func #:info info int-lower) card)))
              (list (if may-wrap? (||/func #:info info at-least card-negative) at-least)))
            (list))
        (if (and need-upper? int-upper)
            (let ()
              (unless (< int-upper max-int)
                (raise-run-error (format (string-append "Upper bound too large for given bit width; "
                                                        "Sig: ~a, Upper-bound: ~a, Max-int: ~a. "
                                                        "Try a larger bit width (e.g., `for 5 Int`).")
                                         (Sig-name sig) int-upper (sub1 max-int))
                                 run-command
                                 (get-blame-node run-spec sig)))
              (define at-most (||/func #:info info
                                       (int</func #:info info card (int/func #:info info int-upper))
                                       (int=/func #:info info card (int/func #:info info int-upper))))
              (list (if may-wrap? (&&/func #:info info at-most (!/func #:info info card-negative)) at-most)))
            (list)))))
  (apply append lists))


; TN TODO
; For many implicit constraints, it's either difficult or impossible to
; produce a *single* location to blame the formula on. For instance,
; the constraint that forces two sigs to be disjoint from one another
; can't be blamed solely on one of the two sigs.
; Instead, keep track of lists of sites for each implicit formula.

; get-extender-preds :: Run-spec -> List<node/formula>
; Creates assertions for each Sig which has extending Sigs so that:
; - if it is abstract, then it must equal the sum of its extenders
; -                    else it must contain the sum of its extenders
; - all extenders are pair-wise disjoint.
(: get-extender-preds (-> Run-spec (Listof node/formula)))
(define (get-extender-preds run-spec)
  (: sig-constraints (Listof (Listof node/formula)))
  (define sig-constraints (for/list : (Listof (Listof node/formula)) ([sig (get-sigs run-spec)])
    ; get children information
    (: children-rels (Listof Sig))
    (define children-rels (get-children run-spec sig))
    ; abstract and sig1, ... extend => (= sig (+ sig1 ...))
    ; not abstract and sig is parent of sig1 => (in sig1 sig)
    ; TODO: optimize by identifying abstract sigs as sum of children
    (: abstract (-> Sig (Listof Sig) node/formula))
    (define (abstract sig extenders)
      (let* ([loc (nodeinfo-loc (node-info sig))]
            [info (nodeinfo loc 'checklangNoCheck #f)])

        (if (equal? (length extenders) 1)
            (=/func #:info info sig (car extenders))
            (=/func #:info info sig (app-e +/func info extenders)))))
  
    (: parent (-> Sig Sig node/formula))
    (define (parent sig1 sig2)
      ; loc of sig2?
      (let ([loc (nodeinfo-loc (node-info sig2))])
        (in/func #:info (nodeinfo loc 'checklangNoCheck #f) sig2 sig1)))

    (: extends-constraints (Listof node/formula))
    (define extends-constraints 
      (if (and (Sig-abstract sig) (cons? (get-children run-spec sig)))
          (list (abstract sig children-rels))
          (map (curry parent sig) children-rels)))

    ; sig1 and sig2 extend sig => (no (& sig1 sig2))
    ; (unless both are #:one, in which case exact-bounds should enforce this constraint)
    (: disjoin-pair (-> Sig Sig node/formula))
    (define (disjoin-pair sig1 sig2)
      (let* ([loc (nodeinfo-loc (node-info sig2))]
             [info (nodeinfo loc 'checklangNoCheck #f)])
        (cond [(and (Sig-one sig1) (Sig-one sig2)) true-formula]
              [else (no/func #:info info (&/func #:info info sig1 sig2))])))

    (: disjoin-list (-> Sig (Listof Sig) (Listof node/formula)))
    (define (disjoin-list a-sig a-list)
      (map (curry disjoin-pair a-sig) a-list))

    (: disjoin (-> (Listof Sig) (Listof node/formula)))
    (define (disjoin a-list)
      (if (empty? a-list)
          empty
          (append (disjoin-list (first a-list) (rest a-list))
                  (disjoin (rest a-list)))))
    (: disjoint-constraints (Listof node/formula))
    (define disjoint-constraints (disjoin children-rels))
    (append extends-constraints disjoint-constraints)))

  ; combine all constraints together
  (apply append sig-constraints))

; get-relation-preds :: Run-spec -> List<node/formula>
; Creates assertions for each Relation to ensure that it does not
; contain any atoms which don't populate their Sig.
(: get-relation-preds (-> Run-spec (Listof node/formula)))
(define (get-relation-preds run-spec)
  (for/list : (Listof node/formula) ([relation (get-relations run-spec)])
    (define sig-rels (get-sigs run-spec relation))
    (define info (nodeinfo (nodeinfo-loc (node-info relation)) 'checklangNoCheck #f))
    (in/func #:info info relation (app-e ->/func info sig-rels))))

#|

Algorithm (draft) for bound generation:

lowerBound1(sig)
    (explicit lower bound or {}) union
    union of lowerBound(sig.children)

lowerBound2(sig)
    if sig has lower tuple bound
        lower tuple bound union union of lowerBound(sig.children)
    else
        union of lowerBound(sig.children) + generate names to make lower scope of sig


fillUpper1(current, [parentUpper #f]):
    if partialBounds.upper has current
        current.upper = partialBounds.upper(current)
        map fillUpper1(_, current.upper) onto current.children
    else
        fillUpper2(current, parentUpper)

fillUpper2(current, parentUpper):
    assert partialBounds.upper not has current
    current.upper = parentUpper
    map fillUpper2(_, current.upper) onto current.children

fillUpper3(current, shared):
    assert partialBounds.upper not has current
    current.upper = current.lower + shared
    map fillUpper3(_, shared) onto current.children

for root in root sigs
    if root has tuple upper bound
        fillUpper1(root)

    else (root does not have tuple upper bound)
        upperSize = 
            root's numerical upper bound, if present
            maximum of #root.lower and default upper

        shared = generate(upperSize - #root.lower)
        fillUpper3(root, shared)

|#