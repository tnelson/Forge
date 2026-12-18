#lang racket/base

; Expansion-time validation for parsed CPSA protocol and skeleton definitions. 

(require racket/match
         (only-in racket/list first second take)
         "ast.rkt")

(provide check-role-sorts! check-skeleton-sorts!
         check-role-declarations! check-skeleton-declarations!
         role-own-vars)

; variable name -> declared sort
(define (var-sorts vars)
  (for/hash ([d (ast-vars-assoc-decls vars)])
    (values (syntax->datum (first d)) (syntax->datum (second d)))))

; Role variable sorts by (protocol role), for checking skeleton maplets
(define role-var-sorts (make-hash))

; Sorts that are disjoint from one another 
(define base-sorts '(text name skey akey))

; Errors on a key term that can't denote a key. Returns the term's sort or #f. 
(define (term-sort! who where sorts t)
  (define (sort-of id) (hash-ref sorts (syntax->datum id) #f))
  (define (needs-name! id form)
    (define sort (sort-of id))
    (when (member sort '(text skey akey))
      (raise-syntax-error who (format "variable ~a has sort ~a but ~a needs a name variable, in ~a"
                                      (syntax->datum id) sort form where)
                          id)))
  (define (needs-key! id)
    (define sort (sort-of id))
    (when (member sort '(text name))
      (raise-syntax-error who (format "variable ~a has sort ~a but is used as an encryption key in ~a; only skey or akey variables are supported"
                                      (syntax->datum id) sort where)
                          id))
    sort)
  (let check ([t t])
    (match t
      [(ast-text id) (sort-of id)]
      [(ast-enc subterms k)
       (for-each check subterms)
       (match k [(ast-key var 'vark) (needs-key! var)] [_ (check k)])
       'mesg]
      [(ast-key v (and kind (or 'privk 'pubk 'ltk)))
       (define ids (if (eq? kind 'ltk) (syntax->list v) (list v)))
       (define form (format "~a" (cons kind (map syntax->datum ids))))
       (for ([id ids]) (needs-name! id form))
       (if (eq? kind 'ltk) 'skey 'akey)]
      [(ast-key var 'invk) (needs-key! var)]
      [(ast-key var 'vark) (sort-of var)]
      [_ #f])))

; Checks one role and records its variable sorts for skeletons. 
; For each protocol/rule, keep track of traces and variable sorts
(define role-traces (make-hash))

(define (term-datum t)
  (match t
    [(ast-text id) (syntax->datum id)]
    [(ast-key v kind) (list kind (syntax->datum v))]
    [_ #f]))

(define (carries? d t)
  (match t
    [(ast-enc subterms _) (ormap (lambda (s) (carries? d s)) subterms)]
    [(ast-cat subterms) (ormap (lambda (s) (carries? d s)) subterms)]
    [_ (equal? (term-datum t) d)]))

(define (originates-in-events? d events)
  (for/first ([ev events]
              #:when (ormap (lambda (c) (carries? d c)) (ast-event-contents ev)))
    (eq? (ast-event-type ev) 'send)))

; The role's own values: (var . i) for each var that first appears in send event i
(define (role-own-vars vars trace)
  (define events (ast-trace-events trace))
  (for*/list ([d (ast-vars-assoc-decls vars)]
              [i (in-value (for/first ([ev events] [i (in-naturals)]
                                       #:when (ormap (lambda (c) (carries? (syntax->datum (first d)) c)) (ast-event-contents ev)))
                             i))]
              #:when (and i (eq? (ast-event-type (list-ref events i)) 'send)))
    (cons (first d) i)))

(define (term-stx t fallback)
  (match t
    [(ast-text id) id]
    [(ast-key v _) (if (identifier? v) v fallback)]
    [_ fallback]))

(define (check-role-declarations! pname role)
  (define rname-stx (ast-role-rname role))
  (define events (ast-trace-events (ast-role-trace role)))
  (hash-set! role-traces (list (syntax->datum pname) (syntax->datum rname-stx)) events)
  (for ([d (ast-role-declarations role)])
    (for ([t (decl-terms d)])
      (check-atomic! 'defprotocol t rname-stx)
      (when (and (ast-uniq-orig? d) (not (originates-in-events? (term-datum t) events)))
        (raise-syntax-error 'defprotocol
                            (format "uniq-orig ~a in role ~a: the value must originate on the role"
                                    (term-datum t) (syntax->datum rname-stx))
                            (term-stx t rname-stx))))))

(define (check-skeleton-declarations! pname strands decls)
  (for* ([d decls] #:when d [t (decl-terms d)])
    (check-atomic! 'defskeleton t pname)
    (when (and (ast-uniq-orig? d) (ast-text? t))
      (define x (term-datum t))
      (define known-roles? #t)
      (define originates?
        (for/or ([sa strands])
          (define events (hash-ref role-traces (list (syntax->datum pname) (syntax->datum (ast-strand-role sa))) #f))
          (unless events (set! known-roles? #f))
          (and events
               (for/or ([mlt (ast-strand-maplets sa)] #:when (equal? (term-datum (ast-maplet-value mlt)) x))
                 (originates-in-events? (syntax->datum (ast-maplet-var mlt))
                                        (take events (min (length events) (syntax->datum (ast-strand-height sa)))))))))
      (when (and known-roles? (not originates?))
        (raise-syntax-error 'defskeleton
                            (format "uniq-orig ~a in the skeleton for ~a: the value must originate on one of the skeleton's strands"
                                    x (syntax->datum pname))
                            (term-stx t pname))))))

(define (check-atomic! who t fallback)
  (unless (term-datum t)
    (raise-syntax-error who "non-orig and uniq-orig apply only to variables and keys" fallback)))

(define (check-role-sorts! pname role)
  (define sorts (var-sorts (ast-role-vars role)))
  (define rname (syntax->datum (ast-role-rname role)))
  (define where (format "role ~a" rname))
  (hash-set! role-var-sorts (list (syntax->datum pname) rname) sorts)
  (for* ([terms (append (map ast-event-contents (ast-trace-events (ast-role-trace role)))
                        (map decl-terms (ast-role-declarations role)))]
         [t terms])
    (term-sort! 'defprotocol where sorts t)))

; Check sorts for a skeleton. A maplet that binds a role variable to a term of another disjoint sort is 
; unsatisfiable (pre-emptively detect that noisily here).
(define (check-skeleton-sorts! pname vars strands decls)
  (define sorts (var-sorts vars))
  (define where (format "the skeleton for ~a" (syntax->datum pname)))
  (for* ([d decls] #:when d [t (decl-terms d)])
    (term-sort! 'defskeleton where sorts t))
  (for ([sa strands])
    (define role (syntax->datum (ast-strand-role sa)))
    (define role-sorts (hash-ref role-var-sorts (list (syntax->datum pname) role) (hash)))
    (for ([mlt (ast-strand-maplets sa)])
      (define var (ast-maplet-var mlt))
      (when (or (ast-enc? (ast-maplet-value mlt)) (ast-cat? (ast-maplet-value mlt)))
        (raise-syntax-error 'defskeleton
                            (format "role ~a's variable ~a is mapped to a compound term, in the skeleton for ~a; maplet values must be variables or keys"
                                    role (syntax->datum var) (syntax->datum pname))
                            var))
      (define var-sort (hash-ref role-sorts (syntax->datum var) #f))
      (define value-sort (term-sort! 'defskeleton where sorts (ast-maplet-value mlt)))
      (when (and (member var-sort base-sorts) (member value-sort base-sorts) (not (equal? var-sort value-sort)))
        (raise-syntax-error 'defskeleton
                            (format "role ~a's variable ~a has sort ~a but is mapped to a term of sort ~a, in the skeleton for ~a"
                                    role (syntax->datum var) var-sort value-sort (syntax->datum pname))
                            var)))))
