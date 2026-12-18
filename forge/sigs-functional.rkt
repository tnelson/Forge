#lang racket/base

; Functional interface to the Forge library and solver. 
;   Formula/expression macros should largely be kept in sigs.rkt instead. 
;   The design intent is:
;     * forge surface languages use ->
;       * forge/core (in sigs.rkt) uses ->
;         * functional forge (this module)

;; TODO: there is still some duplicate logic (+ importing?) between this module + sigs, and possibly
;;   still unused imports...

(require racket/contract)
(require racket/match)
(require (only-in racket/string string-join))
(require (prefix-in @ (only-in racket max min - display set +))
         (only-in racket/function thunk)
         (only-in racket/math nonnegative-integer?)
         (only-in racket/list first second range rest empty flatten partition)
         (only-in racket/set list->set set->list set-union set-intersect subset? set-count)
         (only-in racket/hash hash-union))
(require (only-in syntax/srcloc build-source-location-syntax))

(require (except-in forge/lang/ast ->)
         (rename-in forge/lang/ast [-> ast:->]) ; don't clash with define/contract
         (only-in forge/sigs-structs implies iff <=> ifte int>= int<= ni != !in !ni)
         forge/breaks)
(require (only-in forge/lang/reader [read-syntax read-surface-syntax]))
(require forge/server/eval-model)
(require forge/server/forgeserver) ; v long
(require forge/shared
         forge/sigs-structs
         forge/evaluator
         forge/send-to-solver
         (only-in forge/solver-specific/solve-cache note-solve-expectation!))

(require (only-in forge/lang/alloy-syntax/parser [parse forge-lang:parse])
         (only-in forge/lang/alloy-syntax/tokenizer [make-tokenizer forge-lang:make-tokenizer]))
(require (prefix-in tree: forge/utils/lazy-tree))

; Commands
(provide make-sig make-relation make-inst)
(provide run-from-state
         make-run
         check-from-state
         make-check
         test-from-state
         make-test
         display
         state-set-option)
(provide Int succ)
(provide (prefix-out forge: make-model-generator))
(provide solution-diff)
(provide ;reset-run-name-history! 
         stop-solver-process!)


; ; export AST macros and struct definitions (for matching)
; ; Make sure that nothing is double-provided
(provide (rename-out [ast:-> ->]))
(provide (all-from-out forge/lang/ast))

; ; Racket stuff
(provide let quote)

; ; Technical stuff
(provide set-option!)

; ; Data structures
(provide (prefix-out forge: (struct-out Sig))
         (prefix-out forge: (struct-out Relation))
         (prefix-out forge: (struct-out Range))
         (prefix-out forge: (struct-out Scope))
         (prefix-out forge: (struct-out Bound))
         (prefix-out forge: (struct-out State))
         (prefix-out forge: (struct-out Run-spec))
         (prefix-out forge: (struct-out Run))         
         (prefix-out forge: (struct-out sbound)))

(provide (all-from-out forge/sigs-structs))
; ; Export these from structs without forge: prefix
(provide implies iff <=> ifte int>= int<= ni != !in !ni min max)

; Let forge/core work with the model tree without having to require helpers
; Don't prefix with tree:, that's already been done when importing
(provide (all-from-out forge/utils/lazy-tree))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Language-Specific Checks ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require forge/choose-lang-specific)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;; State Updaters  ;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (set-option! option value)
  (cond [(or (equal? option 'verbosity)
             (equal? option 'verbose))
         (set-verbosity value)]
        [else (raise (format "Can't set ~a in functional mode." option))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;; Forge Commands  ;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Sig declarations are currently hoisted above option lines, so defer issuing warnings 
; until (perhaps) a verbosity has been declared. 
(define pending-sig-warnings (box '()))

(define/contract (make-sig [raw-name #f]
                           #:one [one #f]
                           #:lone [lone #f]
                           #:abstract [abstract #f]
                           #:is-var [is-var #f]
                           #:in [in #f]
                           #:extends [extends #f]
                           #:info [node-info empty-nodeinfo])
  (->* ()
       (symbol?
        #:one boolean?
        #:lone boolean?
        #:abstract boolean?
        #:is-var (or/c string? #t #f)
        #:in (or/c Sig? #f)
        #:extends (or/c Sig? #f)
        #:info (or/c nodeinfo? #f))
       Sig?)
  (define name (or raw-name (gensym 'sig)))
  
  (when (and one lone)
    (raise-user-error (format "Sig ~a cannot be both 'one' and 'lone'." name)))
  
  ; A `one` sig is treated as static, since it is implemented with lower-bounds, not constraints.
  (when (and one is-var)
    (set-box! pending-sig-warnings
              (cons (thunk (raise-forge-warning
                            #:msg (format "var has no effect when applied to a one sig; ~a cannot vary over time" name)
                            #:context node-info))
                    (unbox pending-sig-warnings))))

  (Sig node-info ; info
        
       1 ; arity
       
       (symbol->string name) ; name

       ;see make-relation to see why this is a thunk
       (thunk (list (symbol->string name))) ; typelist 

       (if extends (symbol->string (Sig-name extends)) "univ") ; parent 
       (and (not one) is-var) ; is-variable

       name
       one
       lone
       abstract
       extends))

(define/contract (make-relation name/sigs 
                                [raw-sigs #f] 
                                #:is [breaker #f] 
                                #:is-var [is-var #f] 
                                #:info [node-info empty-nodeinfo])
  (->* ((or/c symbol? (non-empty-listof Sig?)))
       ((non-empty-listof (or/c Sig? (-> Sig?)))
        #:is (or/c node/breaking/break? #f)
        #:is-var (or/c string? #t #f)
        #:info (or/c nodeinfo? #f))
       Relation?)

  (define-values (name sigs)
    (if raw-sigs
        (values name/sigs raw-sigs)
        (values (gensym 'relation) name/sigs)))

  ; sigs can contain sigs or thunks which return sigs
  ; in order to allow mutual references between sigs in forge surface
  ; while still being convenient for scripting in forge/core
  ; this makes sure every element of the sigs list is a thunk
  ; in order to ensure type consistency
  (define sigs-thunks
    (map (lambda (sig-or-thunk)
           (if (Sig? sig-or-thunk)
               (thunk sig-or-thunk)
               sig-or-thunk))
         sigs))

  (Relation node-info ; info
        
            (length sigs-thunks) ; arity
            
            (symbol->string name) ; name

            ; this needs to be a thunk because in order to use Sig-name
            ; you need to execute the thunk which returns a Sig, and
            ; we can't guarantee all Sigs that are used are bound yet
            ; (in mutual references from forge surface,
            ; they won't all be bound yet)
            (thunk (map (compose symbol->string
                                 Sig-name
                                 (lambda (s) (s)))
                        sigs-thunks)) ; typelist-thunk

            ; In forge surface, the parent sig will always be defined
            ; before the relation is created, and it is possible to do that
            ; when scripting as well, so we can assume ((first sigs))
            ; is always bound here, which means this doesn't need to be a thunk
            (symbol->string (Sig-name ((first sigs-thunks)))) ; parent 
            is-var ; is-variable

            name
            sigs-thunks
            breaker))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Handling bounds
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; The eval-model module, which is used to evaluate `inst` block expressions, distinguishes
; between integer atoms and raw integers. This is the right choice for debugging etc. using
; these evaluator functions. However, the bounds pipeline uses only raw integers.
(define/contract (de-integer-atomize tuples)
  (-> (listof (listof (or/c number? symbol? int-atom?)))
      (listof (listof (or/c number? symbol?))))
  (map (lambda (tup)
         (map (lambda (a)
                (cond [(int-atom? a) (int-atom-n a)]
                      [else a])) tup))
       tuples))

; The "safe" flag will cause `eval-exp` to throw an error if there's a reference to
; an expression that `binding` has no value for. 
(define/contract (safe-fast-eval-exp e binding bitwidth [safe #t])
  (->* (node/expr? hash? number?) (boolean?)
       (listof (listof (or/c number? symbol?))))
  (define result
    (parameterize ([undefined-value-message
                    (lambda (name) (format "~a is used before it is bound in this inst. Bind ~a before this line." name name))])
      (eval-exp e binding bitwidth safe)))
  (de-integer-atomize result))

(define (safe-fast-eval-int-expr ie binding bitwidth)
  (-> node/int? hash? number? (listof (listof (or/c number? symbol?))))
  (define result (eval-int-expr ie binding bitwidth))
  (caar (de-integer-atomize `((,result)))))

; Processing bind declarations requires expression evaluation. Thus, we need
; a nominal bitwidth. Since we're speaking of sig cardinalities, assume this suffices.
(define SUFFICIENT-INT-BOUND 8)

; Helper to update provenance information within a Bound struct
(define (new-orig-nodes bound the-relation bind)
  (cond
    [(not bind) (Bound-orig-nodes bound)]
    [(hash-has-key? (Bound-orig-nodes bound) the-relation)
     (hash-set (Bound-orig-nodes bound) the-relation
               (cons bind (hash-ref (Bound-orig-nodes bound) the-relation)))]
    [else (hash-set (Bound-orig-nodes bound) the-relation (list bind))]))


; a helper `fun` application means its body within a bound.
(define (unspace e)
  (match e
    [(node/expr/fun-spacer _ _ _ _ _ expanded) (unspace expanded)]
    [(node/expr/op-on-exprs/join info arity args) (node/expr/op-on-exprs/join info arity (map unspace args))]
    [(node/int/op-on-exprs/card info args) (node/int/op-on-exprs/card info (map unspace args))]
    [_ e]))

; Functionally update "scope" and "bound" based on this "bind" declaration
(define/contract (do-bind bind scope bound)
  (-> (or/c node/formula? node/breaking/op? Inst?)
      Scope?
      Bound?
      (values Scope? Bound?))

  (when (>= (get-verbosity) VERBOSITY_HIGH)
    (printf "  do-bind: ~a~n" bind))

  ; In case of error, highlight an AST node if able. Otherwise, do the best we can:
  (define (fail-unless msg [condition #f])    
    (unless condition            
      (raise-forge-error #:msg msg #:context bind)))  

  ; Narrow the numeric scope of a given sig, based on a cardinality expression. 
  (define (bind-card cmp inclusive?)
    (match (node/formula/op-on-ints-children cmp)
      [(list (app unspace (node/int/op-on-exprs/card _ (list rel))) n-expr)
       (define n (safe-fast-eval-int-expr n-expr (Bound-tbindings bound) SUFFICIENT-INT-BOUND))
       (define-values (min-scope max-scope)
         (if (node/formula/op-on-ints/int<? cmp)
             (values 0 (if inclusive? n (sub1 n)))
             (values (@max 0 (if inclusive? n (add1 n))) #f)))
       (fail-unless (format "Cardinality bound on ~a cannot be satisfied." (relation-name rel))
                    (or (not max-scope) (>= max-scope 0)))
       (values (update-user-scope scope rel (Range min-scope max-scope) bind) bound)]
      [_ (fail-unless "Invalid cardinality bound: expected #name on the left-hand side")]))
  
  ; Lang-specific instance checker
  (define inst-checker-hash (get-inst-checker-hash))
  (define (inst-check formula to-handle)    
    (when (and inst-checker-hash
               (hash-has-key? inst-checker-hash to-handle))
      ((hash-ref inst-checker-hash to-handle) formula)))

  ; Functionally update piecewise-binding dictionary to support per-atom definition of field bounds
  ; Cannot use update-bindings for this; just accumulate and resolve when sending to kodkod.
  ; Implicit assumption: can use "bound" from outer function declaration
  (define/contract (update-piecewise-binds op the-relation the-atom the-rhs-expr)
    (-> symbol?
        node/expr/relation? ; the-relation
        node/expr/atom?     ; the-atom
        node?               ; rhs
        Bound?)

    (define piecewise-binds (Bound-piecewise bound))
    
    ; Add the atom before evaluation, so that (atom ...) will be consistent with non-piecewise bounds.
    ; Evaluate "safely"; if an expression is undefined in the current binding, produce an error. 
    (define the-tuples (safe-fast-eval-exp (ast:-> the-atom the-rhs-expr) (Bound-tbindings bound) SUFFICIENT-INT-BOUND #t))
    (define the-atom-evaluated (first (first (safe-fast-eval-exp the-atom (Bound-tbindings bound) SUFFICIENT-INT-BOUND #t))))
        
    (cond [(hash-has-key? piecewise-binds the-relation)
           (define former-pwb (hash-ref piecewise-binds the-relation))
           (fail-unless (format "mixed operators not allowed in piecewise bounds; prior had ~a, got ~a"
                                (PiecewiseBound-operator former-pwb) op)
                        (equal? op (PiecewiseBound-operator former-pwb)))
           
           ; Consistency check for this combination of atom and relation; disallow re-binding.           
           (fail-unless (format "rebinding detected for ~a.~a; this is not allowed." the-atom the-relation)
                        (not (member the-atom-evaluated (PiecewiseBound-atoms former-pwb))))
           
           (define new-tuples (append (PiecewiseBound-tuples former-pwb) the-tuples))
           (Bound (Bound-pbindings bound) (Bound-tbindings bound)
                  (hash-set piecewise-binds the-relation (PiecewiseBound new-tuples (cons the-atom-evaluated (PiecewiseBound-atoms former-pwb)) op))
                  (new-orig-nodes bound the-relation bind))]
          [else
           (Bound (Bound-pbindings bound) (Bound-tbindings bound)
                  (hash-set piecewise-binds the-relation (PiecewiseBound the-tuples (list the-atom-evaluated) op))
                  (new-orig-nodes bound the-relation bind))]))
  
  (match bind
    
    ; no rel, one rel, two rel, lone rel
    [(node/formula/multiplicity info mult (app unspace rel))
     ; is it safe to use the info from above here?
     (let ([rel-card (node/int/op-on-exprs/card info (list rel))])
       (do-bind
        (match mult
          ['no (node/formula/op-on-exprs/= info (list rel none))]
          ['one (node/formula/op-on-ints/int= info (list rel-card 1))]
          ['two (node/formula/op-on-ints/int= info (list rel-card 2))]
          ['lone
           (node/formula/op-on-formulas/|| info
                                   (list (node/formula/op-on-ints/int< info (list rel-card 1))
                                         (node/formula/op-on-ints/int= info (list rel-card 1))))])
        scope
        bound))]
    
    ; (= (card rel) n)
    [(node/formula/op-on-ints/int= eq-info (list (app unspace left) right))
     (match left
       [(node/int/op-on-exprs/card c-info (list left-rel))
        (let* ([exact (safe-fast-eval-int-expr right (Bound-tbindings bound) SUFFICIENT-INT-BOUND)]
               [int? (equal? (relation-name left-rel) "Int")]
               [new-scope (if int?
                              (update-bitwidth scope exact)
                              (update-user-scope scope left-rel (Range exact exact) bind))]
               ; Later bounding-expressions are evaluated _after_ any `#Int = k` binding. 
               [new-bound (if int?
                              (struct-copy Bound bound
                                           [tbindings (hash-union (Bound-tbindings bound) (int-tbindings exact)
                                                                  #:combine (lambda (old new) new))])
                              bound)])
          (values new-scope new-bound))]
       [_ (fail-unless "int=")])]

    ; Non-equality cardinality bounds, e.g., `#rel <= n`.
    ; `<=` and `>=` desugar to a disjunction of int= and either int< or int>
    [(node/formula/op-on-formulas/|| or-info
                             (list (and cmp (or (? node/formula/op-on-ints/int<?)
                                                (? node/formula/op-on-ints/int>?)))
                                   (node/formula/op-on-ints/int= eq-info eq-args)))
     (fail-unless "Invalid cardinality bound"
                  (equal? (node/formula/op-on-ints-children cmp) eq-args))
     (bind-card cmp #t)]
    [(or (? node/formula/op-on-ints/int<?) (? node/formula/op-on-ints/int>?))
     (bind-card bind #f)]

    ; Strategies
    [(node/breaking/op/is info (list (app unspace left) right))
     (define breaker
       (match right
         [(node/breaking/break _ breaker) breaker]
         [_ (fail-unless "is")]))
     (match left
       [(? node/expr/relation?) (break-rel left right)]
       [_ (fail-unless "is")])
     (values scope bound)]

    ; Other instances (which may add new scope, bound, piecewise-bound information)
    [(Inst func) (func scope bound)]

    ; rel = expr [absolute bound]
    ; (atom . rel) = expr  [partial bound, indexed by atom]
    [(node/formula/op-on-exprs/= info (list (app unspace left) right))
     (inst-check bind node/formula/op-on-exprs/=) 
     (cond [(node/expr/relation? left)
            (let ([tups (safe-fast-eval-exp right (Bound-tbindings bound) SUFFICIENT-INT-BOUND)])
              (define new-scope scope)
              (define new-bound (update-bindings bound left tups tups #:node bind))
              (values new-scope new-bound))]
           [(and (node/expr/op-on-exprs/join? left)
                 (list? (node/expr/op-children left))
                 (equal? 2 (length (node/expr/op-children left)))
                 (node/expr/atom? (first (node/expr/op-children left)))
                 (node/expr/relation? (second (node/expr/op-children left))))
            (define the-atom (first (node/expr/op-children left)))
            (define the-relation (second (node/expr/op-children left)))
            (when (< (node/expr-arity the-relation) 2)
              (raise (error (format "Piecewise bound for ~a: piecewise bounds may only be used for fields, not sigs." the-relation))))
            (values scope (update-piecewise-binds '= the-relation the-atom right))]
           [else
            (fail-unless "rel=")])]     

    ; rel in expr
    ; expr in rel
    ; (atom . rel) in/ni expr  [partial bound, indexed by atom]
    ; note: "ni" is handled by desugaring to "in" with reversed arguments.
    [(node/formula/op-on-exprs/in info (list (app unspace left) (app unspace right)))
     (inst-check bind node/formula/op-on-exprs/in)
     (cond
       ; rel in expr
       [(node/expr/relation? left)
        (let ([tups (safe-fast-eval-exp right (Bound-tbindings bound) SUFFICIENT-INT-BOUND)])
          (define new-bound (update-bindings bound left (@set) tups #:node bind))
          (values scope new-bound))]
       ; atom.rel in expr
       [(and (node/expr/op-on-exprs/join? left)
             (list? (node/expr/op-children left))
             (equal? 2 (length (node/expr/op-children left)))
             (node/expr/atom? (first (node/expr/op-children left)))
             (node/expr/relation? (second (node/expr/op-children left))))
        (define the-atom (first (node/expr/op-children left)))
        (define the-relation (second (node/expr/op-children left)))
        (when (< (node/expr-arity the-relation) 2)
          (raise (error (format "Piecewise bound for ~a: piecewise bounds may only be used for fields, not sigs." the-relation))))
        (values scope (update-piecewise-binds 'in the-relation the-atom right))]
       ; rel ni expr
       [(node/expr/relation? right)
        (let ([tups (safe-fast-eval-exp left (Bound-tbindings bound) SUFFICIENT-INT-BOUND)])
          (define new-bound (update-bindings bound right tups #:node bind))
          (values scope new-bound))]
       ; atom.rel ni expr
       [(and (node/expr/op-on-exprs/join? right)
             (list? (node/expr/op-children right))
             (equal? 2 (length (node/expr/op-children right)))
             (node/expr/atom? (first (node/expr/op-children right)))
             (node/expr/relation? (second (node/expr/op-children right))))
        (define the-atom (first (node/expr/op-children right)))
        (define the-relation (second (node/expr/op-children right)))
        (when (< (node/expr-arity the-relation) 2)
          (raise (error (format "Piecewise bound for ~a: piecewise bounds may only be used for fields, not sigs." the-relation))))
        (values scope (update-piecewise-binds 'ni the-relation the-atom left))]
       ; anything else is unexpected
       [else (fail-unless "rel in/ni")])]    
    
    [_ (fail-unless "Invalid binding expression")]))

; Create a new Inst struct; fold over all bind declarations in "binds".
(define/contract (make-inst binds)
  (-> (listof (or/c node/formula? node/breaking/op? Inst?))
      Inst?)
  
  ; Apply `#Int = k` before any other binding expression.
  (define (bitwidth-bind? bind)
    (match bind
      [(node/formula/op-on-ints/int= _ (list (app unspace (node/int/op-on-exprs/card _ (list (? node/expr/relation? rel)))) _))
       (equal? (relation-name rel) "Int")]
      [_ #f]))

  (define-values (bitwidth-binds other-binds) (partition bitwidth-bind? binds))
  (define (inst-func scope bound)
    (define-values (new-scope new-bound) 
      (for/fold ([scope scope] [bound bound])
                ([bind (append bitwidth-binds other-binds)])
        (do-bind bind scope bound)))
    (values new-scope new-bound)) 

  (Inst inst-func))

; Bindings for Int and succ(essor) at a given bitwidth
(define (int-tbindings bitwidth)
  ; Positive maxint: 2^(bw-1) - 1
  ; Negative minint: 2^(bw-1)
  ; Keep in mind range is *exclusive* of upper, hence adding 1 back.
  (define max-int (sub1 (expt 2 (sub1 bitwidth))))
  (define min-int (@- (expt 2 (sub1 bitwidth))))
  (define ints (map int-atom (range min-int (@+ 1 max-int))))
  (hash Int (map list ints)
        succ (map list (reverse (rest (reverse ints))) (rest ints))))

(define (update-bitwidth base-scope bitwidth)
  (-> Scope? nonnegative-integer?
      Scope?)
  (struct-copy Scope base-scope
               [bitwidth bitwidth]))

; Alloy's policy for abstract sigs without an explicit scope, when all of its children 
; have one. Proceeds recursively, deriving child scopes as needed/possible.  
(define (derive-abstract-scopes scope sigs context)
  (define (max-scope-of sc a-sig)
    (define r (hash-ref (Scope-sig-scopes sc) (Sig-name a-sig) #f))
    (and r (Range-upper r)))
  (define (children-of a-sig)
    (filter (lambda (c) (equal? (Sig-extends c) a-sig)) sigs))

   ; Keeps any min from an inst cardinality.
  (define (set-max sc a-sig n)
    (define prior (hash-ref (Scope-sig-scopes sc) (Sig-name a-sig) #f))
    (define min-scope (if prior (Range-lower prior) 0))
    (when (< n min-scope)
      (raise-forge-error
       #:msg (format (string-append "Bound conflict: numeric max scope on ~a was"
                                    " less than numeric min scope (~a vs. ~a).")
                     (Sig-name a-sig) n min-scope)
       #:context context))
    (struct-copy Scope sc
                 [sig-scopes (hash-set (Scope-sig-scopes sc) (Sig-name a-sig) (Range min-scope n))]))
  (define next
    (for/fold ([sc scope])
              ([a-sig sigs]
               #:when (and (Sig-abstract a-sig)
                           (not (null? (children-of a-sig)))))
      (define kids (children-of a-sig))
      (define parent-max (max-scope-of sc a-sig))
      (define unscoped-kids (filter (lambda (c) (not (max-scope-of sc c))) kids))
      (define scoped-total (apply @+ (filter values (map (lambda (c) (max-scope-of sc c)) kids))))
      (cond [(and (not parent-max) (null? unscoped-kids))
             (set-max sc a-sig scoped-total)]
            ; An abstract sig with an explicit scope, and exactly one unscoped child, 
            ; "gives" that child its max minus its siblings'.
            [(and parent-max (pair? unscoped-kids) (null? (cdr unscoped-kids)))
             (set-max sc (car unscoped-kids) (@max 0 (@- parent-max scoped-total)))]
            [else sc])))
  (if (equal? next scope)
      scope
      (derive-abstract-scopes next sigs context)))

; update-scope :: Scope, node/expr/relation, Range, (U node syntax) -> Scope
; Updates the numeric Scope (min and max size) for a given sig, combining the new (given) 
; scope declaration with any prior declarations. If `given` contains a min-scope only, 
; the prior max-scope is kept. 
(define (update-scope scope sig given context)
  (define name (string->symbol (relation-name sig)))
  (define prior (hash-ref (Scope-sig-scopes scope) name #f))
  (define min-scope (@max (Range-lower given) (if prior (Range-lower prior) 0)))
  (define prior-max (and prior (Range-upper prior)))
  
  ; With no max given or prior, the max stays #f, to be set later.
  (define max-scope
    (if (and prior-max (Range-upper given))
        (@min prior-max (Range-upper given))
        (or prior-max (Range-upper given))))
  (when (and max-scope (< max-scope min-scope))
    (raise-forge-error
     #:msg (format (string-append "Bound conflict: numeric max scope on ~a was"
                                  " less than numeric min scope (~a vs. ~a).")
                   name max-scope min-scope)
     #:context context))
  (struct-copy Scope scope
               [sig-scopes (hash-set (Scope-sig-scopes scope) name (Range min-scope max-scope))]))

; Update numeric scopes in a command and/or cardinalities in an `inst`.
; As in Alloy, when a numeric scope is given for a non-top-level var sig, error. 
(define (update-user-scope scope sig given context)
  (when (and (Sig? sig) (Sig-extends sig) (node/expr/relation-is-variable sig))
    (raise-forge-error
     #:msg (format "Mutable sig ~a is not top-level thus cannot have scopes assigned." (Sig-name sig))
     #:context context))
  (update-scope scope sig given context))

; used by make-run and make-check and make-test
; so that they can call run-from-state and check-from-state and test-from-state
(define/contract (make-state-for-run #:sigs [sigs-input (list)]
                                     #:relations [relations-input (list)]
                                     #:options [options-input #f])
  (->* () 
       (#:sigs (listof Sig?)
        #:relations (listof Relation?)
        #:options (or/c (hash/c symbol? any/c) #f))
       State?)
  
  (define sigs-with-Int (append sigs-input (list Int)))
  (define sigs
    (for/hash ([sig sigs-with-Int])
      (values (Sig-name sig) sig)))
  (define sig-order (map Sig-name sigs-with-Int))

  (define relations-with-succ (append relations-input (list succ)))
  (define relations
    (for/hash ([relation relations-with-succ])
      (values (Relation-name relation) relation)))
  (define relation-order (map Relation-name relations-with-succ))

  (define pred-map (hash))
  (define fun-map (hash))
  (define const-map (hash))
  (define inst-map (hash))
  (define options (or options-input DEFAULT-OPTIONS))
  (define run-map (hash))

  (State sigs
         sig-order
         relations
         relation-order
         pred-map
         fun-map
         const-map
         inst-map
         options
         run-map))

(define (run-from-state state #:name [name 'unnamed-run]
                        #:preds [preds (list)]
                        #:scope [scope-input (list)]
                        #:default-scope [default-scope-input #f]
                        #:bounds [bounds-input (make-inst (list))] 
                        #:solver [solver #f]
                        #:backend [backend #f]
                        #:target [target #f]
                        #:command [command #'(run a b c)])
  (->* (State?)
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:default-scope (or/c nonnegative-integer? #f)
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:solver (or/c symbol? #f)
        #:backend (or/c symbol? #f)
        #:target (or/c Target? #f)
        #:command syntax?)
       Run?)  
  
  ; Avoid breaker state being leaked between consecutive runs when one fails 
  ; before send-to-solver is called. 
  (clear-breaker-state)
  ; For sigs without a scope. If #f, just use DEFAULT-SIG-SCOPE. Otherwise, supports `for N`. 
  (define default-range (and default-scope-input (Range 0 default-scope-input)))

  (define/contract base-scope Scope?
    (cond
      [(Scope? scope-input)
       (if default-range
           (struct-copy Scope scope-input [default-scope default-range])
           scope-input)]
      [(list? scope-input)
       (for/fold ([scope (Scope default-range #f (hash))])
                 ([triple scope-input])
         (match triple
           [(list (app unspace sig) upper)
            (if (equal? sig Int)
                (update-bitwidth scope upper)
                (update-user-scope scope sig (Range 0 upper) command))]
           [(list (app unspace sig) lower upper)
            (define new-scope
              (if (equal? sig Int)
                  (update-bitwidth scope upper)
                  (update-user-scope scope sig (Range lower upper) command)))
            ; As in Alloy, a `var` sig may not have an exact scope.
            (when (and (node/expr/relation-is-variable sig) (equal? lower upper) (> lower 0))
              (raise-forge-error
               #:msg (format "Sig ~a is variable thus its scope cannot be exact." (Sig-name sig))
               #:context command))
            new-scope]
           [_ (raise (format "Invalid scope: ~a" triple))]))]))

  (define/contract scope-with-ones Scope?
    (for/fold ([scope base-scope])
              ([sig (get-sigs state)])
      (cond [(Sig-one sig)
             (update-scope scope sig (Range 1 1) sig)]
            [(Sig-lone sig)
             (update-scope scope sig (Range 0 1) sig)]
            [else
             scope])))

  (define/contract default-bounds Bound?
    (Bound (hash)
           (int-tbindings (or (Scope-bitwidth scope-with-ones) DEFAULT-BITWIDTH))
           (hash)
           (hash)))

  (define/contract wrapped-bounds-inst Inst?
    (if (Inst? bounds-input)
        bounds-input
        (make-inst (flatten bounds-input))))
  
  ; Invoking the Inst func folds over all involved `inst` declarations to produce a final triplet.
  (define-values (scope-before-derivation bounds) 
    ((Inst-func wrapped-bounds-inst) scope-with-ones default-bounds))
  (define scope (derive-abstract-scopes scope-before-derivation (get-sigs state) command))

  (for ([warn (reverse (unbox pending-sig-warnings))]) (warn))
  (set-box! pending-sig-warnings '())

  ; If a command gives scopes for some sigs, but fails to provide one for a top-level sig, 
  ; Forge uses the default size for the top-level sig. Alloy would throw an error here, 
  ; but for now Forge will produce a warning instead. 
  (define command-scopes-sigs?
    (and (list? scope-input)
         (ormap (lambda (entry) (not (equal? (first entry) Int))) scope-input)))
  (when (and command-scopes-sigs? (not default-scope-input))
    (define defaulted-names
      (for/list ([a-sig (get-sigs state)]
                 #:unless (equal? a-sig Int)
                 #:unless (Sig-extends a-sig)
                 #:unless (hash-ref (Scope-sig-scopes scope) (Sig-name a-sig) #f)
                 #:unless (let ([b (hash-ref (Bound-pbindings bounds) a-sig #f)])
                            (and b (sbound-upper b))))
        (Sig-name a-sig)))
    (unless (null? defaulted-names)
      (raise-forge-warning
       #:msg (format (string-append "No scope was given for top-level sig(s) ~a, so the default (~a) is used. "
                                    "When a command gives scopes, give every top-level sig a scope, e.g., `for ~a but ...`. "
                                    "This will become an error in a future version.")
                     (string-join (map symbol->string defaulted-names) ", ")
                     (Range-upper DEFAULT-SIG-SCOPE)
                     (Range-upper DEFAULT-SIG-SCOPE))
       #:context command)))

  ; Piecewise bounds must be resolved. Along the way, confirm that if one relation is bound
  ; piecewise (incomplete), it cannot be bound complete. E.g., we cannot mix "`Alice.father = ..."
  ; and "father = " ...
  ; However, we cannot actually convert 'in/'= piecewise bounds to complete upper bounds until
  ; send-to-solver, when we have created the universe of atoms and can "fill in" missing upper bounds.
  ; (Piecewise 'ni bounds should be fine to convert here.)
  (for/list ([rel (hash-keys (Bound-piecewise bounds))])
    (when (or (hash-has-key? (Bound-tbindings bounds) rel)
              (hash-has-key? (Bound-pbindings bounds) rel))
      (raise-forge-error #:msg (format "Piecewise bounds (on ~a) may not be combined with complete bounds; remove one or the other." rel)
                         #:context command)))
  
  (define bounds-with-piecewise-lower
    (for/fold ([bs bounds])
              ([rel (hash-keys (Bound-piecewise bounds))])
      (define pwb (hash-ref (Bound-piecewise bounds) rel))
      (define tups (PiecewiseBound-tuples pwb))
      (cond [(equal? '= (PiecewiseBound-operator pwb))
             ; update only lower bound, not upper (handled in send-to-solver)
             (update-bindings bs rel tups #f #:node #f)] 
            [(equal? 'in (PiecewiseBound-operator pwb))
             ; do nothing (upper bound handled in send-to-solver)
             bs]
            [(equal? 'ni (PiecewiseBound-operator pwb))
             ; update lower-bound
             (update-bindings bs rel tups #f #:node #f)]
            [else 
             (raise (error (format "unsupported comparison operator; got ~a, expected =, ni, or in" (PiecewiseBound-operator pwb))))])))

  ; Confirm that all preds are actually formulas
  (for ([p preds])
    (unless (node/formula? p)
      (raise-forge-error #:msg (format "Expected a formula but got something else: ~a" (deparse p))
                         #:context command)))

  (define (inst->hash/exact tgt-i)
    (define-values (tgt-scope tgt-bounds) 
      ((Inst-func tgt-i) scope-with-ones default-bounds))

    (unless (hash-empty? (Bound-piecewise tgt-bounds))
      (raise-forge-error #:msg (format "Piecewise bounds are not allowed in target. Use `R = ...`")
                         #:context command))
    (define tbhash
      (for/hash ([rel (hash-keys (Bound-tbindings tgt-bounds))]
                 ; remove built-ins
                 #:unless (member (string->symbol (node/expr/relation-name rel)) '(Int succ)))
        (define val (hash-ref (Bound-tbindings tgt-bounds) rel))
        (define relname (string->symbol (node/expr/relation-name rel)))
        (values relname (map (lambda (tup)
                               (map (lambda (atom)
                                      (if (int-atom? atom)
                                          (int-atom-n atom)
                                          atom))
                                    tup)) val))))
    (define pbhash
      (for/hash ([rel (hash-keys (Bound-pbindings tgt-bounds))])
        (define val (hash-ref (Bound-pbindings tgt-bounds) rel))
        (define relname (string->symbol (node/expr/relation-name rel)))
        (define lower (sbound-lower val))
        (define upper (sbound-upper val))
        (unless (equal? lower upper)
          (raise-forge-error #:msg (format "Non-exact bounds on ~a are not allowed in target. Use `=`, not `in` or `ni`." relname)
                             #:context command))
        (values relname (map (lambda (tup)
                               (map (lambda (atom)
                                      (if (int-atom? atom)
                                          (int-atom-n atom)
                                          atom))
                                    tup)) (set->list lower)))))

    (hash-union tbhash pbhash
                #:combine/key (lambda (k v1 v2)
                                (unless (equal? v1 v2)
                                  (raise-forge-error #:msg (format"Error with the provided target bounds: generation was both total and partial for relation ~a" k)
                                                     #:context command))
                                v1)))

      
  
  (when (and target (not ((hash-ref option-types 'target_mode) (Target-distance target))))
    (define d (Target-distance target))
    (raise-forge-error
     #:msg (format "Unknown target distance ~a; expected ~a.~a" d (hash-ref option-types-names 'target_mode)
                   (if (and (list? d) (equal? (length d) 2) (eq? (first d) 'quote))
                       (format " Write the mode without a quote: #:target-distance ~a" (second d))
                       ""))
     #:context command))

  (define cleaned-target
    (cond [(and target (Inst? (Target-target target)))
           ; Rebuild as a hash-based instance
           (Target
            (inst->hash/exact (Target-target target))
            (Target-distance target))]
          [else
           target]))
  
  (define spec (Run-spec state preds scope bounds-with-piecewise-lower cleaned-target))        
  (define-values (result atoms server-ports kodkod-currents kodkod-bounds) 
                 (send-to-solver spec command #:run-name name))
  
  (Run name command spec result server-ports atoms kodkod-currents kodkod-bounds (box #f)))


;; NOTE WELL: make sure not to re-use run names; this will cause an 
;; error message that might be somewhat confusing ("don't re-use run names")
(define/contract (make-run #:name [name (string->symbol (string-append "unnamed_run" (symbol->string (gensym))))]
                           #:preds [preds (list)]
                           #:scope [scope-input (list)]
                           #:bounds [bounds-input (list)]
                           #:target [target #f]
                           #:sigs [sigs-input (list)]
                           #:relations [relations-input (list)]
                           #:options [options-input #f])
  (->* () 
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:target (or/c Target? #f)
        #:sigs (listof Sig?)
        #:relations (listof Relation?)
        #:options (or/c (hash/c symbol? any/c) #f))
       Run?)

  (define state (make-state-for-run #:sigs sigs-input
                                    #:relations relations-input
                                    #:options options-input))

  ;what about the other arguments to run-from-state?
  (run-from-state state 
                  #:name name
                  #:preds preds
                  #:scope scope-input
                  #:bounds bounds-input
                  ;#:solver solver
                  ;#:backend backend
                  #:target target
                  ;#:command command
                  ))

(define/contract (check-from-state state
                                   #:name [name 'unnamed-check]
                                   #:preds [preds (list)]
                                   #:scope [scope-input (list)]
                                   #:bounds [bounds-input (make-inst (list))] 
                                   #:solver [solver #f]
                                   #:backend [backend #f]
                                   #:target [target #f]
                                   #:command [command #'(run a b c)])
  (->* (State?) ;todo: try this with State? instead of (State?)
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:solver (or/c symbol? #f)
        #:backend (or/c symbol? #f)
        #:target (or/c Target? #f)
        #:command syntax?)
       Run?)
  ;; FIX THIS TO TRACK SOURCE LOCATION
  (let ([new-preds (list (! (apply &&/func preds)))])
    (run-from-state state
                    #:name name
                    #:preds new-preds
                    #:scope scope-input
                    #:bounds bounds-input
                    #:solver solver
                    #:backend backend
                    #:target target
                    #:command command)))

(define/contract (make-check #:name [name 'unnamed-run]
                             #:preds [preds (list)]
                             #:scope [scope-input (list)]
                             #:bounds [bounds-input (list)]
                             #:target [target #f]
                             #:sigs [sigs-input (list)]
                             #:relations [relations-input (list)]
                             #:options [options-input #f])
  (->* () 
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:target (or/c Target? #f)
        #:sigs (listof Sig?)
        #:relations (listof Relation?)
        #:options (or/c (hash/c symbol? any/c) #f))
       Run?)
  (let ([state (make-state-for-run #:sigs sigs-input
                                   #:relations relations-input
                                   #:options options-input)])
    ;what about the other arguments to check-from-state?
    (check-from-state state 
                      #:name name
                      #:preds preds
                      #:scope scope-input
                      #:bounds bounds-input)))

(define/contract (test-from-state state
                                  #:expect expected
                                  #:name [name 'unnamed-check]
                                  #:preds [preds (list)]
                                  #:scope [scope-input (list)]
                                  #:bounds [bounds-input (make-inst (list))] 
                                  #:solver [solver #f]
                                  #:backend [backend #f]
                                  #:target [target #f]
                                  #:command [command #'(run a b c)])
  (->* (State?
        #:expect symbol?)
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:solver (or/c symbol? #f)
        #:backend (or/c symbol? #f)
        #:target (or/c Target? #f)
        #:command syntax?)
       void?)
  ; Start by registering the expectation (in case the solver-cache is being used.)
  (note-solve-expectation! name expected)
  (cond
    [(equal? expected 'checked)
     (let* ([test-check (check-from-state state
                                          #:name name
                                          #:preds preds
                                          #:scope scope-input
                                          #:bounds bounds-input
                                          #:solver solver
                                          #:backend backend
                                          #:target target
                                          #:command command)]
            [first-instance (tree:get-value (Run-result test-check))])
       (if (Sat? first-instance)
           (raise (format "Test ~a failed. Found counterexample instance:~n~a"
                          name first-instance))
           (close-run test-check)))]
    [(or (equal? expected 'sat) (equal? expected 'unsat))
     (let* ([test-run (run-from-state state
                                      #:name name
                                      #:preds preds
                                      #:scope scope-input
                                      #:bounds bounds-input
                                      #:solver solver
                                      #:backend backend
                                      #:target target
                                      #:command command)]
            [first-instance (tree:get-value (Run-result test-run))]
            [actual (cond [(Sat? first-instance) 'sat]
                          [(Unsat? first-instance) 'unsat]
                          [else 'unknown])])
       (if (equal? actual expected)
           (close-run test-run)
           (raise (format "Failed test ~a. Expected ~a, got ~a.~a"
                          name expected actual
                          (cond [(Sat? first-instance)
                                 (format " Found instance ~a" first-instance)]
                                [(and (Unsat? first-instance) (Unsat-core first-instance))
                                 (format " Core: ~a" (Unsat-core first-instance))]
                                [else ""])))))]
    [else (raise (format "Illegal argument to test. Received ~a, expected sat, unsat, or checked."
                         expected))]))

; Creates a new run to use for a test, then calls test-from-run
; to execute the test
(define/contract (make-test #:expect expected
                            #:name [name 'unamed-test]
                            #:preds [preds (list)]
                            #:scope [scope-input (list)]
                            #:bounds [bounds-input (list)]
                            #:target [target #f]
                            #:sigs [sigs-input (list)]
                            #:relations [relations-input (list)]
                            #:options [options-input #f])
  (->* (#:expect symbol?)
       (#:name symbol?
        #:preds (listof node/formula)
        #:scope (or/c Scope? (listof (or/c (list/c Sig? nonnegative-integer?)
                                           (list/c Sig? nonnegative-integer? nonnegative-integer?))))
        #:bounds (or/c Inst? (listof (or/c Inst? node/formula)))
        #:target (or/c Target? #f)
        #:sigs (listof Sig?)
        #:relations (listof Relation?)   
        #:options (or/c (hash/c symbol? any/c) #f))
       void?)
  (let ([state (make-state-for-run #:sigs sigs-input
                                   #:relations relations-input
                                   #:options options-input)])
    ;what about the other arguments to test-from-state?
    (test-from-state state
                     #:name name
                     #:preds preds
                     #:scope scope-input
                     #:bounds bounds-input
                     #:expect expected)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;; Result Functions ;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; make-model-generator :: Stream<model> -> (-> model)
; Creates a thunk which generates a new model on each call.
(define (make-model-generator model-lazy-tree [mode 'next])
  (thunk
   (define ret (tree:get-value model-lazy-tree))
   (set! model-lazy-tree (tree:get-child model-lazy-tree mode))
   ret))

(provide (prefix-out forge: nsa))
(define nsa (make-parameter #f))
; display :: Run -> void
; Lifted function which, when provided a Run,
; generates a Sterling instance for it.
(define (display arg1 [arg2 #f])
  (if (not (Run? arg1))
      (if arg2 (@display arg1 arg2) (@display arg1))
      (let ()
        (define run arg1)
        (define model-lazy-tree (Run-result run))      
        (define (evaluate-str str-command)
          (define pipe1 (open-input-string str-command))
          (define pipe2 (open-input-string (format "eval ~a" str-command)))

          (with-handlers ([(lambda (x) #t) 
                           (lambda (exn) (exn-message exn))])
            ; Read command as syntax from pipe
            (define expr
              (with-handlers ([(lambda (x) #t) (lambda (exn) 
                                                 (read-syntax 'Evaluator pipe1))])
                (forge-lang:parse "/no-name" (forge-lang:make-tokenizer pipe2))))

            ; Evaluate command
            (define full-command (datum->syntax #f `(let
                                                        ,(for/list ([atom (Run-atoms run)]
                                                                    #:when (symbol? atom))
                                                           `[,atom (atom ',atom)])
                                                      ,expr)))
            
            (define ns (namespace-anchor->namespace (nsa)))
            (define command (eval full-command ns))
            
            (evaluate run '() command)))

        (define (get-contrast-model-generator model compare distance)
          (unless (member distance '(close far))
            (raise (format "Contrast model distance expected one of ('close, 'far); got ~a" distance)))
          (unless (member compare '(compare contrast))
            (raise (format "Contrast model compare expected one of ('compare, 'contrast); got ~a" compare)))

          (define new-state 
            (let ([old-state (get-state run)])
              ; Default for target-oriented: CaDiCaL, else PMaxSAT4J
              ; Default for normal mode: Glucose, else SAT4J
              (state-set-option (state-set-option old-state 'backend 'pardinus)
                                'solver 'default)))
          (define new-preds
            (if (equal? compare 'compare)
                (Run-spec-preds (Run-run-spec run))
                (list (! (foldr (lambda (a b) (&& a b))
                                    true
                                    (Run-spec-preds (Run-run-spec run)))))))
          
          (define new-target
            (if (Unsat? model) ; if satisfiable, move target
                (Run-spec-target (Run-run-spec run))
                (Target
                 (for/hash ([(key value) (first (Sat-instances model))]
                            #:when (member key (append (get-sigs new-state)
                                                       (get-relations new-state))))
                   (values key value))
                 distance)))

          (define contrast-run-spec
            (struct-copy Run-spec (Run-run-spec run)
                         [preds new-preds]
                         [target new-target]
                         [state new-state]))
          (define-values (run-result atom-rels server-ports kodkod-currents kodkod-bounds) 
                         (send-to-solver contrast-run-spec))
          (define contrast-run 
            (struct-copy Run run
                         [name (string->symbol (format "~a-contrast" (Run-name run)))]
                         [run-spec contrast-run-spec]
                         [result run-result]
                         [server-ports server-ports]
                         [kodkod-currents kodkod-currents]))
          (make-model-generator (get-result contrast-run)))

        (display-model run
                       model-lazy-tree 
                       (get-relation-map run)
                       evaluate-str
                       (Run-name run) 
                       (Run-command run) 
                       "/no-name.rkt" 
                       (get-bitwidth
                        (Run-run-spec run)) 
                       empty
                       get-contrast-model-generator))))

(define (solution-diff s1 s2)
  (map instance-diff (Sat-instances s1) (Sat-instances s2)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;; Scope/Bound Updaters ;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; set-bitwidth :: Scope, int -> Scope
; Updates the bitwidth for the given Scope.
(define (set-bitwidth scope n)
  (struct-copy Scope scope
               [bitwidth n]))

; Produce a single AST node to blame for a given relation's bound, or #f if none available
(define (get-blame-node bound the-rel)
  (define result (hash-ref (Bound-orig-nodes bound) the-rel #f))
  (and result (first result)))

; update-bindings :: Bound, node/expr/relation, List<Symbol>, List<Symbol>? -> Bound
; Updates the partial binding for a given sig or relation.
; If a binding already exists, takes the intersection.
; If this results in an exact bound, adds it to the total bounds.
(define (update-bindings bound rel lower [upper #f] #:node [node #f])

  (when (>= (get-verbosity) VERBOSITY_HIGH)
    (printf "  update-bindings for ~a; |lower|=~a; |upper|=~a~n"
            rel (if lower (set-count (list->set lower)) #f) 
                (if upper (set-count (list->set upper)) #f)))

  (unless lower
    (raise-forge-error
      #:msg (format "Internal error: update-bindings for ~a expected a lower bound, got #f." rel)
      ;; Use the current bind node, not get-blame-node, which returns
      ;; the *previous* binding (the new one hasn't been stored yet).
      #:context (or node (get-blame-node bound rel))))
  (set! lower (list->set lower))
  (when upper (set! upper (list->set upper)))

  (define old-pbindings (Bound-pbindings bound))
  (define old-tbindings (Bound-tbindings bound))

  ; New bindings can only strengthen old ones
  (when (hash-has-key? old-pbindings rel)
    (let ([old (hash-ref old-pbindings rel)])
      (set! lower (set-union lower (sbound-lower old)))
      (set! upper (cond [(and upper (sbound-upper old))
                         (set-intersect upper (sbound-upper old))]
                        [else (or upper (sbound-upper old))]))))

  (unless (or (not upper) (subset? lower upper))
    (raise-forge-error
      #:msg (format "Bound conflict for ~a: lower bound includes ~a, but upper bound only allows ~a."
                    (relation-name rel) (format-tuple-set lower) (format-tuple-set upper))
      ;; Use the current bind node, not get-blame-node, which returns
      ;; the *previous* binding (the new one hasn't been stored yet).
      #:context (or node (get-blame-node bound rel))))
  
  (define new-pbindings
    (hash-set old-pbindings rel (sbound rel lower upper)))

  ; when exact bounds, put in bindings
  (define new-tbindings 
    (if (equal? lower upper) 
        (hash-set old-tbindings rel (set->list lower))
        old-tbindings))  
  
  ; Functionally update; piecewise bounds are out of scope so keep them the same.
  ; Likewise, original AST nodes haven't changed
  (define new-bound (Bound new-pbindings new-tbindings (Bound-piecewise bound) (new-orig-nodes bound rel node)))  
  new-bound)

; state-set-option :: State, Symbol, Symbol -> State
; Sets option to value for state.
(define/contract (state-set-option state option value #:original-path [original-path #f])
  (->* (State? symbol? any/c) 
       (#:original-path (or/c path-string? #f))
       State?)
  (define options (State-options state))

  (unless (hash-ref option-types option #f)
    (raise-user-error (format "No such option: ~a" option)))
  (unless ((hash-ref option-types option) value)
    (raise-user-error (format "Setting option ~a requires ~a; received ~a"
                              option (hash-ref option-types-names option) value)))

  ; If a path is complete, just use it. Otherwise resolve it against original-path.
  (define (translate-single-path p)
    (define as-path (string->path p))
    (path->string (if (complete-path? as-path) as-path (build-path original-path as-path))))
  
  (define/contract new-options (hash/c symbol? any/c)
    (cond
      [(equal? option 'eval-language)
       (unless (or (equal? value 'surface) (equal? value 'core))
         (raise-user-error (format "Invalid evaluator language ~a; must be surface or core.~n"
                                   value)))
       (hash-set options option value)]
      [(equal? option 'solver)
       (hash-set options 'solver (if (and (string? value) original-path)
                             (translate-single-path value)
                             value))]
      [(equal? option 'run_sterling)
       (hash-set options 'run_sterling (cond
                           [(and (string? value) original-path)
                            (translate-single-path value)]
                           [(and (list? value) original-path)
                            (map translate-single-path value)]
                           [else value]))]
      ; sterling_viz holds a viz-script path (or list of paths) to auto-load in Sterling.
      ; Translate it relative to the model file, exactly like run_sterling's legacy path form.
      [(equal? option 'sterling_viz)
       (hash-set options 'sterling_viz (cond
                           [(and (string? value) original-path)
                            (translate-single-path value)]
                           [(and (list? value) original-path)
                            (map translate-single-path value)]
                           [else value]))]
      [else
       (hash-set options option value)]))

  (struct-copy State state
               [options new-options]))