#lang racket/base

(require 
  forge/sigs-structs
  forge/lang/ast
  forge/lang/bounds
  forge/shared
  racket/syntax
  syntax/srcloc
  (prefix-in @ (only-in racket -> >= - > ->*))
  racket/list
  racket/match
  (only-in racket/string string-join string-trim)
  (except-in racket/set set)
  (only-in racket/contract define/contract or/c listof any))

(require forge/utils/collector)

(provide checkFormula checkExpression checkInt infer-atom-type)

; This function only exists for code-reuse - it's so that we don't
; need to use begin and hash-ref in every single branch of the match
; Given a struct to handle, a hashtable to search for a handler in,
; and an output to return, executes the check in the handler
; then returns the output.
; In the case of an expression, the output is an expression-type struct, which
; the language-specific checking might use to decide whether there is an error.
(define (check-and-output ast-node to-handle checker-hash result [child-types #f])
  (begin
    (when (hash-has-key? checker-hash to-handle)
      ((hash-ref checker-hash to-handle) ast-node result child-types))
    result))

; Fail unless the run is in temporal mode (last-resort check to prevent use of
; temporal operators if temporal engine is not engaged)
(define/contract (check-temporal-mode run-or-state a-node)
  (@-> (or/c Run? State? Run-spec?) 
       node?
       void?)
  (unless (equal? 'temporal 
                  (get-option run-or-state 'problem_type))
          (raise-syntax-error #f (format "Error: use of LTL operator without temporal problem_type declared")
                                 (datum->syntax #f (deparse a-node) (build-source-location-syntax (nodeinfo-loc (node-info a-node)))))))


; Within this run, do the argument types fall inside the domain types?
(define (check-helper-args run-or-state helper-type name args arg-types domain-types)    
  ; These products are not necessarily unary. We'll deprimify if they are, but otherwise
  ; the error may not be very pretty. *NOTE WELL*: if deprimify will be called on the 
  ; success path in the future, it should be memoized. 
  (define (deprimify-if-unary products)
    (if (and (list? products)
             (not (empty? products))
             (list? (car products))
             (equal? 1 (length (car products))))
        (map list (deprimify run-or-state (map car products)))
        products))
  (for-each
   ; Check that each potential type in argument K is contained in the type of parameter K.
   ; These types are represented as a union (list) of products (list).
   ; E.g., ( (A) (B) (C) ) represents A+B+C. 
   (lambda (type)
     (define arg-union-of-products (car type)) ; e.g., ( (A) (B) (C) )
     (define arg-position (cadr type))
     ; A bit early to do this, but make the code more clear
     (define domain-products (list-ref domain-types arg-position))
     
     (for-each
      (lambda (a-product)
        
        (unless (member a-product domain-products)
          (raise-forge-error
           #:msg (format "Argument ~a of ~a given to ~a ~a is of incorrect type. Expected type in ~a, but argument was in type ~a." 
                         (add1 arg-position) (length args) helper-type name
                         (deprimify-if-unary domain-products)
                         ; Don't use a-product here because it is a single product only.
                         (deprimify-if-unary arg-union-of-products))
           #:context (apply-record-arg (list-ref args arg-position)))))
      arg-union-of-products))
   arg-types))

; Memoization for one top-level last-checker call. 
; Keyed by quant env -> node -> result (by reference eq)
(define current-check-memo (make-parameter #f))
(define (check/memo node quantvars compute)
  (define memo (current-check-memo))
  (if memo
      (hash-ref! (hash-ref! memo quantvars make-hasheq) node compute)
      (parameterize ([current-check-memo (make-hasheq)])
        (check/memo node quantvars compute))))

(define (checkFormula run-or-state formula quantvars checker-hash)
  (check/memo formula quantvars
              (lambda () (checkFormula-uncached run-or-state formula quantvars checker-hash))))
(define (checkExpression-mult run-or-state expr quantvars checker-hash)
  (check/memo expr quantvars
              (lambda () (checkExpression-mult-uncached run-or-state expr quantvars checker-hash))))
(define (checkInt run-or-state expr quantvars checker-hash)
  (check/memo expr quantvars
              (lambda () (checkInt-uncached run-or-state expr quantvars checker-hash))))

; Recursive descent for last-minute consistency checking
; Catch potential issues not detected by AST construction + generate warnings
(define/contract (checkFormula-uncached run-or-state formula quantvars checker-hash)
  (@-> (or/c Run? State? Run-spec?)
       (or/c node/formula? node/expr?)
       list?
       hash?
       (or/c boolean? void? (listof (listof symbol?))))

  (when (@>= (get-verbosity) VERBOSITY_DEBUG)
    (printf "last-checker: checkFormula: ~a; quantvars: ~a~n" formula quantvars))
  
  (match formula    
    [(node/formula/constant info type)
     (check-and-output formula node/formula/constant checker-hash #f)]

    [(node/fmla/pred-spacer info name args expanded)
    (define domain-types (for/list ([arg args])
                           (define inferred-param (checkExpression run-or-state (mexpr-expr (apply-record-domain arg)) quantvars checker-hash))
                           (expression-type-type inferred-param)))
    
    (define arg-types (for/list ([arg args]
                                 [acc (range 0 (length args))])
                        (define inferred-arg (checkExpression run-or-state (apply-record-arg arg) quantvars checker-hash))
                        (list (expression-type-type inferred-arg) acc)))
    
    (check-helper-args run-or-state 'predicate name args arg-types domain-types)
    (checkFormula run-or-state expanded quantvars checker-hash)]
    
    [(? node/formula/op? op)
     (check-and-output formula
                       node/formula/op
                       checker-hash
                       (checkFormulaOp run-or-state formula quantvars (node/formula/op-children op) checker-hash))]
        
    [(node/formula/multiplicity info mult expr)
     (define expr-type (checkExpression run-or-state expr quantvars checker-hash))
     (check-and-output formula
                       node/formula/multiplicity
                       checker-hash
                       (void)
                       (list expr-type))]
    
    [(node/formula/quantified info quantifier decls subform)
     (check-and-output formula
                       node/formula/quantified
                       checker-hash
                       (begin
                         ; The new set of quantified variables will be extended by the variables declared here.
                         ; When checking the domains of each, need to make the _prior_ decls available.
                         
                         (let ([new-quantvars
                                (foldl 
                                 (lambda (decl sofar)
                                   (let ([var (car decl)]
                                         [domain (cdr decl)])
                                     ; CHECK: shadowed variables
                                     ; We look only at identity (taking the gensym suffix into account), rather than
                                     ; looking at names. See tests/forge/ast-errors.frg. 
                                     
                                     (when (assoc var quantvars)
                                       (raise-forge-error
                                        #:msg (format "Nested re-use of variable ~a detected. Check for something like \"some x: A | some x : B | ...\"." var)
                                        #:context var))
                                     ; CHECK: recur into domain(s), carrying decls from prior quantifiers
                                     ;   (but not this one!)
                                     (expression-type-type (checkExpression run-or-state domain sofar checker-hash))
                                     ; Add to _end_ of the list, to maintain ordering
                                     (reverse (cons (assocify decl) (reverse sofar)))))
                                 quantvars decls)])
                           ; CHECK: recur into subformula (with extended variable environment)
                           (checkFormula run-or-state subform new-quantvars checker-hash))))]
    [(node/formula/sealed info)
     (checkFormula run-or-state info quantvars checker-hash)]
    [else (error (format "no matching case in checkFormula for ~a" (deparse formula)))]))

; This should probably be called "decl->list"; it's really _de_-associfying since
; an association list is a list of (car cdr) pairs. But "assoc" works with "car", so
; it seems to function to retrieve the entry even if the inner elements are lists,
; not pairs. 
(define (assocify a-pair)  
  (list (car a-pair) (cdr a-pair)))

; Issue a warning if a temporal operator's arguments can't vary over time (i.e., aren't `var`).
; The search needs to exclude some cases, however: the implicit `always` wrapped around implicit constraints, 
; and constants like (literal) true. Only the innermost temporal operator will throw such a warning. 
(define warned-temporal-variance-locs (make-hash))
(define (mentions-user-relation? args)
  (for/or ([arg args])
    (pair? (collect arg (lambda (n ctxt) (and (node/expr/relation? n)
                                              (not (member (node/expr/relation-name n) '("Int" "succ")))))
                    #:order 'pre-order))))
(define (contains-temporal-operator? args)
  (for/or ([arg args])
    (pair? (collect arg (lambda (n ctxt)
                          (or (node/expr/op-on-exprs/prime? n)
                              (node/formula/op-on-formulas/always? n) (node/formula/op-on-formulas/eventually? n)
                              (node/formula/op-on-formulas/until? n) (node/formula/op-on-formulas/releases? n)
                              (node/formula/op-on-formulas/next_state? n) (node/formula/op-on-formulas/historically? n)
                              (node/formula/op-on-formulas/once? n) (node/formula/op-on-formulas/prev_state? n)
                              (node/formula/op-on-formulas/since? n) (node/formula/op-on-formulas/triggered? n)))
                    #:order 'pre-order))))

; For a binary temporal formula to be non-var, it suffices for the RHS alone to be non-var.
(define (warn-if-no-temporal-variance run-or-state formula opname quantvars args checker-hash)
  (define loc-key (or (nodeinfo-loc (node-info formula)) formula))
  (define binary? (equal? (length args) 2))
  (define judged (if binary? (list (second args)) args))
  (unless (or (get-annotation (node-info formula) 'implicit-always)
              (hash-ref warned-temporal-variance-locs loc-key #f)
              (not (mentions-user-relation? judged))
              (contains-temporal-operator? judged)
              (get-temporal-variance run-or-state formula quantvars judged checker-hash))
    (hash-set! warned-temporal-variance-locs loc-key #t)
    (raise-forge-warning
     #:msg (if binary?
               (format "Temporal operator `~a` has a right-hand side that can never change over time, so its left-hand side has no effect: ~a."
                       opname (string-trim (deparse (second args))))
               (format "Temporal operator `~a` encloses a formula that can never change over time: ~a."
                       opname (string-trim (deparse (first args)))))
     #:context formula)))

; This function isn't technically needed at the moment: every branch just recurs
; However, keeping the structure here for easy addition of new checks
(define/contract (checkFormulaOp run-or-state formula quantvars args checker-hash)
  (@-> (or/c Run? State? Run-spec?)
       (or/c node/formula? node/expr?)
       list?
       (listof (or/c node/expr? node/int? node/formula?))
       hash?
       (or/c void? (listof (listof symbol?))))

  (when (@>= (get-verbosity) VERBOSITY_DEBUG)
    (printf "last-checker: checkFormulaOp: ~a~n" formula))

  (match formula
    
    ; TEMPORAL OPERATORS
    [(? node/formula/op-on-formulas/always?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/always
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'always quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/eventually?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/eventually
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'eventually quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/until?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/until
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'until quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/releases?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/releases
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'releases quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/next_state?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/next_state
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'next_state quantvars args checker-hash)]
    
    [(? node/formula/op-on-formulas/historically?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/historically
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'historically quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/once?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/once
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'once quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/prev_state?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/prev_state
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'prev_state quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/since?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/since
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'since quantvars args checker-hash)]
    [(? node/formula/op-on-formulas/triggered?)
     (check-temporal-mode run-or-state formula)
     (check-and-output formula
                       node/formula/op-on-formulas/triggered
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))
     (warn-if-no-temporal-variance run-or-state formula 'triggered quantvars args checker-hash)]
    
    ; AND 
     [(? node/formula/op-on-formulas/&&?)
      (check-and-output formula
                        node/formula/op-on-formulas/&&
                        checker-hash
                        (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))]

    ; OR
    [(? node/formula/op-on-formulas/||?)
     (check-and-output formula
                       node/formula/op-on-formulas/||
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))]
    
    ; IMPLIES
    [(? node/formula/op-on-formulas/=>?)
     (check-and-output formula
                       node/formula/op-on-formulas/=>
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))]
    
    ; IN (atomic fmla)
    [(? node/formula/op-on-exprs/in?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output formula
                       node/formula/op-on-exprs/in
                       checker-hash
                       (void)
                       child-types
                       )]
    
    ; EQUALS 
    [(? node/formula/op-on-exprs/=?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output formula
                       node/formula/op-on-exprs/=
                       checker-hash
                       (void)
                       child-types)]

    ; NEGATION
    [(? node/formula/op-on-formulas/!?)
     (check-and-output formula
                       node/formula/op-on-formulas/!
                       checker-hash
                       (for-each (lambda (x) (checkFormula run-or-state x quantvars checker-hash)) args))]
    
    ; INTEGER >, <, =
    [(or (? node/formula/op-on-ints/int>?)
         (? node/formula/op-on-ints/int<?)
         (? node/formula/op-on-ints/int=?))
      ; descend into the integer-expression within and confirm no literals are unsafe
     (checkInt run-or-state (first (node/formula/op-children formula)) quantvars checker-hash)
     (checkInt run-or-state (second (node/formula/op-children formula)) quantvars checker-hash)]))


; Infer a type for an atom node. 
;   Best data source: the last Sterling instance of this run.
;   Not ideal data source (e.g., sterling hasn't been run): the Kodkod bounds generated for this run,
;     from which we can at least get the top-level sig to use.
;   Fallback data source (e.g., run hasn't been generated): none, just use univ.
(define (infer-atom-type run atom [in-instance #f])

  (define (infer-from-instance)
    (define tlsigs (if (Run? run) (get-top-level-sigs run) '()))
    (define last-matched
      (dfs-sigs run (lambda (s acc)
                      (if (member (list (atom-name atom)) (hash-ref in-instance (Sig-name s)))
                          (values s #f) ; try to find something more specific, don't stop
                          (values acc #t))) ; nothing to find, since this atom isn't in the parent
                (remove Int tlsigs)
                #f))
    (cond
      ; If most-specific sig has no children, just use that sig name
      [(and last-matched (empty? (get-children run last-matched)))
       (list (list (Sig-name last-matched)))]
      ; If most-specific sig has children, just the remainder
      [last-matched
       (list (list (string->symbol (string-append (symbol->string (Sig-name last-matched)) "_remainder"))))]
      ; Otherwise, we can infer nothing
      [else 
        (map list (primify run 'univ))]))
    
  ; Consider top-level sigs only
  (define (infer-from-bounds)
    (define kodkod-bounds (if (Run? run) (Run-kodkod-bounds run) '()))
    (define tlsigs-with-atom-in-bounds
      (filter-map (lambda (tlsig)
                    (define b (findf (lambda (b) (equal? tlsig (bound-relation b))) kodkod-bounds))
                    (if (and b (bound? b) (member (list (atom-name atom)) (bound-upper b)))
                        tlsig
                        #f))
                  (get-top-level-sigs run)))
    (if (empty? tlsigs-with-atom-in-bounds)
        (map list (primify run 'univ)) ; no match, cannot infer anything
        (map list (primify run (Sig-name (first tlsigs-with-atom-in-bounds)))))) ; we have a match
  
  (cond [(and in-instance (hash? in-instance)) (infer-from-instance)]
        [(Run? run) (infer-from-bounds)]
        [else (map list (primify run 'univ))]))
  

; wrap around checkExpression-mult to provide check for multiplicity, 
; while throwing the multiplicity away in output; DO NOT CALL THIS AS PASSTHROUGH!
(define (checkExpression run-or-state expr quantvars checker-hash)
  (match expr 
    ; extra work done on int - adding 1 to a var
    [(? node/int?) (expression-type (list (list 'Int)) 'one #f (list 'Int))]
    [(? integer?) (expression-type (list (list 'Int)) 'one #f (list 'Int))]
    [_ (checkExpression-mult run-or-state expr quantvars checker-hash)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Gets the top levels; i.e. ('Int / 'univ ... arity times)
(define/contract (get-top-levels type-list run-or-state)
  (@-> list? (or/c Run? State? Run-spec?) list?)
  (let ([smt-backend (member (get-option (get-run-spec run-or-state) 'backend) UNBOUNDED_INT_BACKENDS)]) 
  (if (empty? type-list) (list 'univ)
  ; should be passing in a list of lists
  (for/list ([type (car type-list)])
    (if smt-backend (if (equal? type 'Int) 'Int 'univ) 'univ)
  )))
)

; For expressions, this descent does two things:
;   - collects possible typings of expressions
;   - throws syntax errors as needed (using typing info from children)
(define/contract (checkExpression-mult-uncached run-or-state expr quantvars checker-hash)
  (@-> (or/c Run? State? Run-spec?)
       node/expr?
       list?
       hash?
       any)

  (when (@>= (get-verbosity) VERBOSITY_DEBUG)
    (printf "last-checker: checkExpression: ~a~n" expr))
  
  (define (primifyThis n)
    (primify run-or-state n))
  
  (match expr
    
    ; relation name (base case)
    [(node/expr/relation info arity name typelist-thunk parent isvar)
     (check-and-output expr
                       node/expr/relation
                       checker-hash
                       (expression-type (apply cartesian-product (map primifyThis (typelist-thunk))) 
                                        ; TODO refine
                                        ; should only hit the 'else' case if it is a constant skolem relation I think
                                        (cond [(Relation-is? expr '(pfunc)) 'pfunc]
                                              [(Relation-is? expr '(func))  'func]
                                              [(and (equal? 1 (node/expr-arity expr))
                                                    (if (Sig? expr) (Sig-one expr) 1)) 'one]
                                              [else 'set])
                                        isvar
                                        (get-top-levels (apply cartesian-product (map primifyThis (typelist-thunk))) run-or-state))
                       '())]

    ; atom (base case)
    [(node/expr/atom info arity name)
     (check-and-output expr
                       node/expr/atom
                       checker-hash   
                       (expression-type (infer-atom-type run-or-state expr)
                             'one #f (get-top-levels (infer-atom-type run-or-state expr) run-or-state)) '())]

    [(node/expr/fun-spacer info arity name args codomain expanded)
     ; be certain to call the -mult version at the end, or the multiplicity will be thrown away.
     ; additionally, there is no lang-specific check for a predicate spacer
      (define domain-types (for/list ([arg args]) 
                         (expression-type-type (checkExpression run-or-state (mexpr-expr (apply-record-domain arg)) quantvars checker-hash))))
      (define arg-types (for/list ([arg args]  [acc (range 0 (length args))])
                      (list (expression-type-type (checkExpression run-or-state (apply-record-arg arg) quantvars checker-hash)) acc)))

      (check-helper-args run-or-state 'function name args arg-types domain-types)
      
      (define output-type (expression-type-type (checkExpression run-or-state expanded quantvars checker-hash)))
      (define codomain-type (expression-type-type (checkExpression run-or-state (mexpr-expr codomain) quantvars checker-hash)))
      ; Since types are upper bounds, reject a body disjoint from the declared type.
      (when (and (pair? output-type)
                 (not (ormap (lambda (product) (member product codomain-type)) output-type)))
          (raise-forge-error
          #:msg (format "The output of function ~a is of incorrect type. Got ~a, expected in ~a" name output-type codomain-type)
          #:context expanded))
       (checkExpression-mult run-or-state expanded quantvars checker-hash)]
    
    [(node/expr/ite info arity a b c)
     (let ([b-potentials (checkExpression-mult run-or-state b quantvars checker-hash)]
           [c-potentials (checkExpression-mult run-or-state c quantvars checker-hash)])
       
       (check-and-output expr
                         node/expr/ite
                         checker-hash
                         (begin (checkFormula run-or-state a quantvars checker-hash) ; Check condition formula
                                ; Might be a or b, we don't know
                                (expression-type (remove-duplicates (append (expression-type-type b-potentials)
                                                                            (expression-type-type c-potentials)))
                                                 ;; TODO: we can improve this multiplicity inference
                                                 (if (and (member (expression-type-multiplicity b-potentials) '(one lone))
                                                          (member (expression-type-multiplicity c-potentials) '(one lone)))
                                                     'lone
                                                     'set)
                                                 (get-temporal-variance run-or-state expr quantvars (list a b c) checker-hash)
                                                 (get-top-levels (remove-duplicates (append (expression-type-type b-potentials)
                                                                                           (expression-type-type c-potentials)))
                                                                                           run-or-state)
                                                 ))
                         (list b-potentials c-potentials)))]
    
    ; The INT Constant
    [(node/expr/constant info 1 'Int)
     (check-and-output expr
                       node/expr/constant
                       checker-hash
                       (expression-type (list (list 'Int))
                             'set #f (list 'Int)) '())]

    ; other expression constants (e.g., univ)
    [(node/expr/constant info arity type)
     (check-and-output expr
                       node/expr/constant
                       checker-hash
                       (expression-type (let ([prims (primify run-or-state 'univ)])
                              (cond [(equal? arity 1) (map list prims)]
                                    [else (cartesian-product prims prims)]))
                              (if (equal? type 'none) 'lone 'set)
                              ; If any of the sigs are "var", then univ and iden may vary.
                              (if (and (member type '(univ iden))
                                       (ormap (lambda (s) (node/expr/relation-is-variable s)) (get-sigs run-or-state)))
                                  #t #f) 
                              (let ([prims (primify run-or-state 'univ)])
                              (cond [(equal? arity 1) (get-top-levels (map list prims) run-or-state)]
                                    [else (get-top-levels (cartesian-product prims prims) run-or-state)]))) '())]
          
    ; expression w/ operator (union, intersect, ~, etc...)
    [(? node/expr/op? op)
     ; We don't call check-and-output here. That is called for each individual case within checkExpressionOp.
     (checkExpressionOp run-or-state expr quantvars (node/expr/op-children op) checker-hash)]
 
    ; quantifier variable
    [(node/expr/quantifier-var info arity sym name mult)
     (check-and-output expr
                       node/expr/quantifier-var
                       checker-hash
                       ; Look up in quantvars association list, type is type of domain
                       (expression-type (if (assoc expr quantvars) ; expr, not sym (decls are over var nodes)
                                 (expression-type-type (checkExpression run-or-state (second/safe (assoc expr quantvars)) quantvars checker-hash))
                                 (raise-forge-error
                                  #:msg (format "Variable ~a used, but it was unbound at this point.\
 Often, this means that a sig, field, or helper name is being used as a quantifier variable.\
 It might also mean that the variable domain references the variable itself.\
 For help debugging, the bound variables at this point were: ~a" sym (map car quantvars) )
                                  #:context info))
                             'one #f
                             (expression-type-top-level-types (checkExpression run-or-state (second/safe (assoc expr quantvars)) quantvars checker-hash))
                             )
                       ; TODO: technically, this should pass the expression-types of the domains
                       '())]

    ; set comprehension e.g. {n : Node | some n.edges}
    [(node/expr/comprehension info arity decls subform)
     (check-and-output expr
                       node/expr/comprehension
                       checker-hash
                       ; For rationale here, see the quantified-formula case. This differs slightly
                       ; because a comprehension is an expression, and thus needs to report its type.

                       (begin
                         (let ([new-decls-and-child-values
                                (foldl (lambda (decl acc)
                                         (let ([var (car decl)]
                                               [domain (cdr decl)]
                                               [expanded-quantvars (first acc)]
                                               [child-types (second acc)])
                                           ; CHECK: shadowed variables (by identity, not by name)
                                           (when (assoc var quantvars)
                                             (raise-forge-error
                                              #:msg (format "Nested re-use of variable ~a detected. Check for something like \"some x: A | some x : B | ...\"." var)
                                              #:context info))
                                           
                                           ; CHECK: recur into domain(s), aware of prior variables
                                           (let ([next-child-type
                                                  (expression-type-type (checkExpression run-or-state domain expanded-quantvars checker-hash))])
                                             ; Accumulator: add current decl, add type (to end)
                                             (list (cons (assocify decl) expanded-quantvars)
                                                   (reverse (cons next-child-type (reverse child-types)))))))
                                       ; Acc has the form: (quantvars-so-far child-values-in-order)
                                       (list quantvars '())
                                       decls)])
                           ; CHECK: recur into subformula
                           (define new-quantvars (first new-decls-and-child-values))
                           (define child-values (second new-decls-and-child-values))
                           (checkFormula run-or-state subform new-quantvars checker-hash)
                           ; Return type constructed from decls above
                           (expression-type
                            (map flatten (map append (apply cartesian-product child-values)))
                            'set
                            ; need to check temporal variance for both all domains _AND_ the inner formula
                            (get-temporal-variance run-or-state expr quantvars (cons subform (map cdr decls)) checker-hash)
                            (get-top-levels (map flatten (map append (apply cartesian-product child-values))) run-or-state))))
                       ; TODO: technically, this should pass the expression types of the domains
                       '())]

    [else (error (format "no matching case in checkExpression for ~a" (deparse expr)))]))


(define (keep-only keepers pool)
  (filter (lambda (ele) (member ele keepers)) pool))

; can this expression vary with time? I.e., does it involve any var-declared relations?
; Because different expressions might involve different kinds of nodes to check (e.g., comprehensions)
; this function takes the "args" to be checked, rather than using the node itself.
(define (get-temporal-variance run-or-state node quantvars args checker-hash)
  (define var-relations
    ; TODO: this will perform poorly on VERY large formulas, because we aren't caching results and 
    ; thus the linear last-check ends up being quadratic in the worst case. 
    (apply append (map (lambda (arg)
                         (collect arg (lambda (n ctxt) (and (node/expr/relation? n)
                                                            (node/expr/relation-is-variable n))) #:order 'pre-order))
                       args)))
  (not (empty? var-relations)))
  
(define (intersection-multiplicity m1 m2 context)
  (cond
    [(equal? m1 'set) m2]
    [(equal? m2 'set) m1]
    [(or (equal? m1 'pfunc) (equal? m2 'pfunc)) 'set]
    [(or (equal? m1 'func)  (equal? m2 'func)) 'set]
    [(or (equal? m1 'no) (equal? m2 'no)) 'no]
    [(or (equal? m1 'lone) (equal? m2 'lone)) 'lone]
    [(and (equal? m1 'one) (equal? m2 'one)) 'lone]
    [else (raise-forge-error #:msg (format "Inferring multiplicity, unrecognized tags: ~a, ~a" m1 m2)
                             #:context context)]))

(define (join-multiplicity args child-values join-result context)
  ;; TODO: very coarse
  (cond
    ; Do not try to infer anything beyond "set" if the LHS is not a singleton. This is a
    ; "Froglet-centric" perspective and likely could be improved.
    [(not (member (expression-type-multiplicity (first child-values)) '(lone one))) 'set]
    ; If the join is necessarily empty, infer that in the type. 
    [(empty? join-result) 'no]
    ; Otherwise, look at the RHS of the join. 
    [(equal? (expression-type-multiplicity (second child-values)) 'one) 'one]
    [(equal? (expression-type-multiplicity (second child-values)) 'lone) 'lone]
    ; If the RHS is non-nullary functional, and the result is arity 1, the function has been applied.
    [(and (equal? 1 (length (first join-result)))
          (equal? (expression-type-multiplicity (second child-values)) 'func))
     'one]
    [(and (equal? 1 (length (first join-result)))
          (equal? (expression-type-multiplicity (second child-values)) 'pfunc))
     'lone]
    ; If the RHS is non-nullary functional, and the result is arity >1, the singleton result exists in
    ; potential, but is not yet realized. The join result remains functional.
    [(equal? (expression-type-multiplicity (second child-values)) 'func)
     'func]
    [(equal? (expression-type-multiplicity (second child-values)) 'pfunc)
     'pfunc]
    ; Infer "set" as a last resort. 
    [else 'set]))

(define/contract (checkExpressionOp run-or-state expr quantvars args checker-hash)
  (@-> (or/c Run? State? Run-spec?) node/expr/op? list? (listof (or/c node/expr? node/int?)) hash?   
       any)

  (when (@>= (get-verbosity) VERBOSITY_DEBUG)
    (printf "last-checker: checkExpressionOp: ~a~n" expr))

  (define RESULT
  (match expr

    ; prime (temporal mode only)
    [(? node/expr/op-on-exprs/prime?)
     (check-temporal-mode run-or-state expr)
     (let [(expression (checkExpression run-or-state (first args) quantvars checker-hash))]
     (if (expression-type-temporal-variance expression)
         (check-and-output expr
              node/expr/op-on-exprs/prime
              checker-hash
              (expression-type (expression-type-type expression)
                               'set ; TODO: can we re-use the subexpression safely, even if in a different state?
                               (expression-type-temporal-variance expression)
                               (expression-type-top-level-types expression)))
         (raise-forge-error
          #:msg (format "Prime operator encloses an expression that can never change over time: ~a." (string-trim (deparse (first args))))
          #:context expr)))]

    ; UNION
    [(? node/expr/op-on-exprs/+?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/+
                       checker-hash
                       (expression-type
                        (remove-duplicates (apply append
                                                  (map (lambda (x) (expression-type-type x))
                                                       child-types)))
                              'set ; union may produce non-singleton from two singletons
                              (get-temporal-variance run-or-state expr quantvars args checker-hash)
                              (get-top-levels (remove-duplicates (apply append
                                                  (map (lambda (x) (expression-type-type x))
                                                       child-types))) run-or-state))
                       child-types)]

    
    ; SETMINUS 
    [(? node/expr/op-on-exprs/-?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (begin
       ; A-B should have only 2 children. B may not exist; use A as the bound returned regardless. 
       ; However, if B is present, we must /check/ it anyway (and discard non-error results).
       (when (@> (length args) 1)
         (expression-type-type (checkExpression run-or-state (second args) quantvars checker-hash)))
       (check-and-output expr
                         node/expr/op-on-exprs/-
                         checker-hash
                         ; A-B should have only 2 children. B may be empty.
                         (let ([a-type (first child-types)])
                           (expression-type (expression-type-type a-type)
                                            (expression-type-multiplicity a-type) ; minus can't make a singleton non-singleton
                                            (get-temporal-variance run-or-state expr quantvars args checker-hash)
                                            (expression-type-top-level-types a-type)))
                         child-types))]
    
    ; INTERSECTION
    [(? node/expr/op-on-exprs/&?)
     (define sub-results (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/&
                       checker-hash
                       (expression-type
                        (foldl (lambda (x acc) (keep-only (expression-type-type x) acc))
                               (expression-type-type (first sub-results))
                               (rest sub-results))
                        (foldl (lambda (x acc) (intersection-multiplicity acc (expression-type-multiplicity x) expr))
                               (expression-type-multiplicity (first sub-results))
                               (rest sub-results))
                        (get-temporal-variance run-or-state expr quantvars args checker-hash)
                        (foldl (lambda (x acc) (keep-only (expression-type-top-level-types x) acc))
                               (expression-type-top-level-types (first sub-results))
                               (rest sub-results)))
                       sub-results)]
    
    ; PRODUCT
    [(? node/expr/op-on-exprs/->?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/->
                       checker-hash
                       (let* ([child-values (map (lambda (x) (expression-type-type x)) child-types)]
                              [all-singleton (andmap (lambda (x) (equal? 'one (expression-type-multiplicity x))) child-types)]
                              [result (map flatten (map append (apply cartesian-product child-values)))]) 
                         (expression-type  
                          result
                          (if all-singleton 'one 'set) ; TODO: very coarse
                          (get-temporal-variance run-or-state expr quantvars args checker-hash)
                          (get-top-levels result run-or-state)))
                       child-types)]
   
    ; JOIN
    [(? node/expr/op-on-exprs/join?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/join
                       checker-hash
                       (let* ([join-result (check-join (map expression-type-type child-types))]
                              [join-top-level (check-join (map (lambda (x) (list (expression-type-top-level-types x))) child-types))])
                           (when (empty? join-result)
                            ; The last-checker doesn't issue many errors on its own, but this is one such situation.
                            ; Make sure the language doesn't want to produce its own custom error in this case.
                            (if (hash-has-key? checker-hash 'empty-join)
                                ((hash-ref checker-hash 'empty-join) expr child-types #:run-or-state run-or-state)
                              (raise-forge-error
                               #:msg (format "Join always results in an empty relation:\
 Left argument of join \"~a\" is in ~a.\
 Right argument of join \"~a\" is in ~a" 
                                             (deparse (first (node/expr/op-children expr)))  
                                             (map (lambda (lst) (string-join (map (lambda (c) (symbol->string c)) lst) " -> " #:before-first "(" #:after-last ")")) (expression-type-type (first child-types)))
                                             (deparse (second (node/expr/op-children expr)))
                                             (map (lambda (lst) (string-join (map (lambda (c) (symbol->string c)) lst) " -> " #:before-first "(" #:after-last ")")) (expression-type-type (second child-types))))
                               #:context expr)))
                                                  
                         (define join-multip (join-multiplicity args child-types join-result expr))
                         (expression-type
                            join-result
                            join-multip
                            (get-temporal-variance run-or-state expr quantvars args checker-hash)
                            (get-top-levels join-top-level run-or-state)))
                       child-types)]
    
    ; TRANSITIVE CLOSURE
    [(? node/expr/op-on-exprs/^?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/^
                       checker-hash
                       (expression-type (let* ([child-values (map (lambda (x) (expression-type-type x)) child-types)])     
                               (check-closure (first child-values)))
                              'set ; TODO
                              (get-temporal-variance run-or-state expr quantvars args checker-hash)
                              (let* ([child-values (map (lambda (x) (expression-type-type x)) child-types)])    
                              (get-top-levels (check-closure (first child-values)) run-or-state))))]

    ; REFLEXIVE-TRANSITIVE CLOSURE
    [(? node/expr/op-on-exprs/*?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/*
                       checker-hash
                       ; includes iden, so might contain any arity-2 tuple
                       (expression-type (let ([prims (primify run-or-state 'univ)])
                              (cartesian-product prims prims))
                              'set ; TODO
                              (get-temporal-variance run-or-state expr quantvars args checker-hash)
                              (let ([prims (primify run-or-state 'univ)])
                              (get-top-levels (cartesian-product prims prims) run-or-state)))
                       child-types)]

    ; TRANSPOSE: ~(r); r must be arity 2. reverse all types of r
    [(? node/expr/op-on-exprs/~?)
     (define child-types (map (lambda (x) (checkExpression run-or-state x quantvars checker-hash)) args))
     (check-and-output expr
                       node/expr/op-on-exprs/~
                       checker-hash
                       (expression-type (map reverse (expression-type-type (first child-types)))
                              'set ; TODO
                              (get-temporal-variance run-or-state expr quantvars args checker-hash)
                              (get-top-levels (map reverse (expression-type-type (first child-types))) run-or-state)
                              )
                       child-types)]
    

    ; RELATIONAL OVERRIDE
    ; AST already checks that both arguments have the same arity
    ; Need to check that the left sub-expression has arity at least 2
    ; Need to check the the left and right sub-expressions have the same types
    ; (which is much easier thanks to the AST checking that they have the same arity)
    [(? node/expr/op-on-exprs/++?)
     ;; TODO: check-and-output for this case
     (let ([left-arity (node/expr-arity (first args))]
           [left-tuples (expression-type-type (checkExpression run-or-state (first args) quantvars checker-hash))]
           [right-tuples (expression-type-type (checkExpression run-or-state (second args) quantvars checker-hash))]
           [syn-loc (nodeinfo-loc (node-info expr))])
       (let ([src-line (source-location-line syn-loc)]
             [src-col (source-location-column syn-loc)]
             [src-span (source-location-span syn-loc)])
         
         (unless (@>= left-arity 2)
           (raise-forge-error #:msg (format "++: arguments must have arity at least 2: got arity 1")
                              #:context (first args)))
         
         (when (set-empty? (set-intersect (list->set left-tuples)
                                          (list->set right-tuples)))
           (raise-forge-error #:msg (format "++: right argument will never override anything in left argument")
                              #:context (first args)))
         
         ; ++ has a maximum of two arguments so this should get everything
         (expression-type (remove-duplicates (append left-tuples right-tuples))
                'set ; TODO
                (get-temporal-variance run-or-state expr quantvars args checker-hash)
                (get-top-levels (remove-duplicates (append left-tuples right-tuples)) run-or-state))))]

    ; SINGLETON (typecast number to 1x1 relation with that number in it)
    [(? node/expr/op-on-ints/sing?)
     ; descend into the integer-expression within and confirm no literals are unsafe
     (checkInt run-or-state (first (node/expr/op-children expr)) quantvars checker-hash)
     (check-and-output expr
                       node/expr/op-on-ints/sing
                       checker-hash
                       (expression-type (list (list 'Int)) 'one
                        (get-temporal-variance run-or-state expr quantvars args checker-hash) (list 'Int))
                       #f)])) 
  RESULT)

(define/contract (check-closure lst)
  (@-> (listof (listof symbol?)) (listof (listof symbol?)))
  (define one-more (check-join (list lst lst)))
  (define new-candidate (remove-duplicates (append lst one-more)))  
  (if (equal? (list->set new-candidate) (list->set lst))
      new-candidate
      (check-closure new-candidate)))  

; since join is n-ary, pass *list* of typelist
; a typelist is a (listof (listof symbol?)), the outer list denoting a set of options
; a type is a (listof symbol?) denoting a sequence of primsigs
(define/contract (check-join child-values)
  (@-> (listof (listof (listof symbol?))) (listof (listof symbol?)))
  
  (let ([product-of-children (apply cartesian-product child-values)])
    (remove-duplicates    
     (filter-map
      (lambda (l) (foldl
                   (lambda (nxt sofar)
                     (if (and sofar (equal? (first nxt) (last sofar)))
                         (append (drop-right sofar 1) (drop nxt 1))
                         #f))
                   (first l)
                   (rest l)))
      product-of-children))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Integer-expressions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (check-sum-of-non-integers sum-expr child child-type)
  (define types (string-join (map (lambda (t) (string-join (map symbol->string t) "->")) child-type) ", "))
  (define shown (string-trim (deparse child)))
  (if (get-annotation (node-info sum-expr) 'automatic-int-conversion)
      (raise-forge-error
       #:msg (format "~a is used as an integer, but it cannot contain integers (possible types: ~a)." shown types)
       #:context child)
      (raise-forge-warning
       #:msg (format "sum[~a] is always 0: ~a cannot contain integers (possible types: ~a)." shown shown types)
       #:context child)))

; Walk any integer-expressions, seeking bad literal values etc.
(define/contract (checkInt-uncached run-or-state expr quantvars checker-hash)
  (@-> (or/c Run? State? Run-spec?)
       node/int?
       list?
       hash?
       any)

  (when (@>= (get-verbosity) VERBOSITY_DEBUG)
    (printf "last-checker: checkInt: ~a~n" expr))

  (match expr
    [(? node/int/constant?)
     ; Literal: check it!
     (check-int-literal run-or-state expr)]
    [(? node/int/op?)
     ; Integer operator: descend into children (which may be relational) to check them.
     (for ([child (node/int/op-children expr)])
       (cond [(node/int? child)
              (checkInt run-or-state child quantvars checker-hash)]
             [(node/expr? child)
              (define child-type (expression-type-type (checkExpression run-or-state child quantvars checker-hash)))
              ; Summing a set that cannot contain integers is an error, as in Alloy. 
              ; Semantically, such a sum evaluates to 0. 
              (when (and (node/int/op-on-exprs/sum? expr)
                         (pair? child-type)
                         (not (member '(Int) child-type)))
                (check-sum-of-non-integers expr child child-type))]
             [else (void)]))]
    [(? node/int/sum-quant?)
     ; Sum "quantifier": descend into children (one int-expr, multiple decl domains)
     (define decls (node/int/sum-quant-decls expr))
     (let ([new-quantvars (append (map assocify decls) quantvars)])
       (checkInt run-or-state (node/int/sum-quant-int-expr expr) new-quantvars checker-hash))
     (for/fold ([new-quantvars quantvars])
               ([decl decls])
       (define var (car decl))
       (define domain (cdr decl))
       ; Check and throw away result
       (expression-type-type (checkExpression run-or-state domain new-quantvars checker-hash))
       (cons (list var domain) quantvars))
     (void)]))

; Is this integer literal safe under the current bitwidth?
(define/contract (check-int-literal run-or-state expr)
  (@-> (or/c Run? State? Run-spec?)
       node/int/constant?
       any)

  (define run-spec (get-run-spec run-or-state))
  (define backend (get-option run-spec 'backend))
  (unless (member backend UNBOUNDED_INT_BACKENDS)
    (define val (node/int/constant-value expr))
    ; Note: get-scope will return number of int atoms, not the range we want. Hence, compute it ourselves.
    (define max-int (sub1 (expt 2 (sub1 (get-bitwidth run-spec)))))
    (define min-int (@- (expt 2 (sub1 (get-bitwidth run-spec)))))
    (when (or (@> val max-int) (@> min-int val))
      (raise-forge-error
       #:msg (format "Integer literal (~a) could not be represented in the current bitwidth (~a through ~a)"
                   val min-int max-int)
       #:context expr))
    (void)))
  

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Rackunit
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(module+ test
  (require rackunit)
  (check-equal?
   (list->set (check-join '( ((n1 a) (n2 b) (n2 c) (n3 c) (n4 d))
                             ((a x) (k x) (c y) (c z) (e k))
                             ((y n100) (z n200)))))
   (list->set '((n2 n100) (n2 n200) (n3 n100) (n3 n200))))
  
  )
