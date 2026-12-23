#lang racket/base

;; Both display-model and the command menu use this Sterling v1 provider.
;; A datum id identifies a particular solution, independently of which
;; command has most recently advanced its Pardinus iterator.

(require json racket/async-channel racket/hash racket/list racket/string
         racket/path
         (prefix-in ast: forge/lang/ast)
         forge/near-miss forge/shared forge/sigs-structs
         forge/server/modelToXML forge/server/instance
         (only-in forge/server/eval-model ->string)
         (prefix-in tree: forge/utils/lazy-tree)
         "../racket-rfc6455/net/rfc6455.rkt" forge/server/serve-sterling-static)

(provide display-model start-sterling-menu)
(module+ test-support (provide menu-runs make-provider near-miss-options near-miss-response))

(define (message type fields)
  (jsexpr->string (hash 'type type 'version 1 'payload fields)))

(define (update-message id fields)
  (message "data" (hash 'update (list (hash-set fields 'id id)))))

(define (make-sterling-meta names)
  (message "meta" (hash 'name "Forge" 'evaluator #t
                        'features '("stateful-evaluation")
                        'views '("graph" "table" "script")
                        'generators (map ->string names))))

(define (make-status-value inst)
  (cond [(Sat? inst) "sat"]
        [(Unsat? inst) "unsat"]
        [(Unknown? inst) "unknown"]
        [else "error"]))

;; Keep native expressions and atom identities until the Sterling boundary.
(define (evidence->json x)
  (cond [(ast:node? x) (ast:deparse x)]
        [(symbol? x) (symbol->string x)]
        [(list? x) (map evidence->json x)]
        [(hash? x) (for/hash ([(k v) (in-hash x)]) (values k (evidence->json v)))]
        [else x]))

(define (describe-clause item files)
  (define f (clause-formula item))
  (define site (clause-site item))
  (define loc (ast:nodeinfo-loc (ast:node-info site)))
  (define path (and (srcloc? loc) (srcloc-source loc)))
  ;; Only read model files. An expansion can also point at a Forge macro.
  (define source
    (and (path? path) (equal? (path-get-extension path) #".frg")
         (model-source files path)))
  (define start (and source (srcloc-position loc) (sub1 (srcloc-position loc))))
  (define end (and start (srcloc-span loc) (+ start (srcloc-span loc))))
  (define text (if (and end (<= 0 start) (< start end) (<= end (string-length source)))
                   (substring source start end)
                   (ast:deparse site)))
  ;; A lifted clause has its own location, but needs the original binders
  ;; to remain meaningful. A check adds a negation without a source span.
  (define (render formula)
    (cond [(or (eq? formula site) (ast:node/fmla/pred-spacer? formula)) text]
          [(ast:node/formula/op-on-formulas/!? formula) (format "not (~a)" text)]
          [(ast:node/formula/quantified? formula)
           (define decls
             (for/list ([d (ast:node/formula/quantified-decls formula)])
               (format "~a: ~a" (ast:deparse (car d)) (ast:deparse (cdr d)))))
           (format "all ~a | ~a" (string-join decls ", ")
                   (render (ast:node/formula/quantified-formula formula)))]
          [else (ast:deparse formula)]))
  (hasheq 'text (render f)
          'predicate (and (clause-predicate item) (symbol->string (clause-predicate item)))
          'file (and path (format "~a" path))
          'line (and (srcloc? loc) (srcloc-line loc))))

(define (near-miss-options run [files (make-hash)])
  (define (describe c) (describe-clause c files))
  (define-values (fixed rules) (near-miss-clauses run))
  (hasheq 'rules (map describe rules) 'fixed (map describe fixed)))

(define (core-value inst files)
  (define core (and (Unsat? inst) (Unsat-core inst)))
  (and core
       (for/list ([part core])
         (cond [(ast:node? part)
                (define desc (describe-clause (clause part #f part) files))
                (define file (hash-ref desc 'file))
                (define line (hash-ref desc 'line))
                (if (and file line (file-name-from-path file))
                    (format "~a:~a  ~a" (file-name-from-path file) line (hash-ref desc 'text))
                    (hash-ref desc 'text))]
               [else (evidence->json part)]))))

(define (action text code hint)
  (hash 'text text 'onClick code 'mouseover hint))
(define static-actions (list (action "Next" "next" "Get the next instance")))
(define trace-actions
  (list (action "Next Trace" "next-P" "Keep this configuration")
        (action "Next Config" "next-C" "Find a different configuration")
        (action "New initial state" "initial-state" "Change the first state in this configuration")
        (action "Fork here" "fork" "Keep the trace through the selected state and change the next state")))

(define (can-evaluate? run inst)
  (and (Sat? inst) (eq? 'pardinus (get-option run 'backend))
       (not (is-run-closed? run)) (is-solver-process-alive? run)))

(define (actions run)
  (if (eq? 'temporal (get-option run 'problem_type)) trace-actions static-actions))

(define (make-sterling-data xml id run inst files #:near-miss [miss #f])
  (define diagnostic-fields
    (cond [miss (hash 'nearMiss miss)]
          [(near-miss-available? run inst) (hash 'nearMissOptions (near-miss-options run files))]
          [else (hash)]))
  (define datum
    (hash-union
     (hash 'id id 'generatorName (->string (Run-name run)) 'format "alloy"
           'data xml
           'status (if (and miss (Sat? inst)) "counterfactual" (make-status-value inst))
           'core (core-value inst files)
           'buttons (if (and (not miss) (Sat? inst)) (actions run) '())
           'evaluator (can-evaluate? run inst))
     diagnostic-fields))
  (message "data" (hash 'enter (list datum))))

;; Pins and blockers belong to the displayed branch, not a shared search cursor.
(define (near-miss-response run original original-id payload get-xml remember! [files (make-hash)])
  (define id (hash-ref payload 'id))
  (define context (hash-ref payload 'context))
  (with-handlers ([exn:fail? (lambda (e) (update-message id (hash 'diagnosticError (exn-message e))))])
    (unless (and original (equal? (hash-ref context 'originalId id) original-id))
      (raise-user-error "Unknown UNSAT result. Run the command again."))
    (define pins (hash-ref context 'keep '()))
    (define previous (hash-ref context 'previous '()))
    (define-values (witness dropped evidence more?)
      (find-near-miss/page run original pins previous))
    (cond [(and (not witness) (pair? previous))
           (update-message id (hash 'nearMiss (hash 'more "exhausted")))]
          [else
           (define rules (hash-ref (near-miss-options run files) 'rules))
           (define report
             (if witness
                 (hash 'violations (for/list ([i dropped] [v evidence])
                                     (hash 'formula (list-ref rules i)
                                           'cases (evidence->json (relaxed-formula-cases v))))
                       'keep pins 'previous (cons dropped previous)
                       'more (if more? "available" "exhausted"))
                 (hash 'reason "fixed-unsat" 'keep pins)))
           (define instance (or witness original))
           (define xml (get-xml instance))
           (define marked (if witness
                              (string-replace xml " command=\"" " command=\"Counterfactual for " #:all? #f)
                              xml))
           (define new-id (symbol->string (gensym 'diagnosis)))
           (when witness (remember! new-id witness))
           (make-sterling-data marked new-id run instance files
                               #:near-miss (hash-set report 'originalId original-id))])))

(define (make-renderer run files
                       [command (Run-command run)] [name (Run-name run)]
                       [relation-map (get-relation-map run)]
                       [bitwidth (get-bitwidth (Run-run-spec run))]
                       [fallback "/no-name.frg"])
  (define path (format "~a" (or (syntax-source command) fallback)))
  (define source (model-source files path))
  (define visualizer (sterling-viz-to-xml (State-options (get-state run)) path))
  (define command-text (format "~a" (syntax->datum command)))
  (lambda (inst)
    (solution-to-XML-string inst relation-map name command-text path bitwidth forge-version
                            #:source source #:visualizer visualizer)))

;; Keep separate command cursors, even when users interleave queries for
;; several commands or revisit an older witness. History contains no trial
;; solver handles. A trial is always closed before the response is sent.
(struct entry (run result) #:transparent)
(define (make-provider runs model-namespace
                       #:initial-tree [initial-tree #f]
                       #:renderer [renderer make-renderer]
                       #:evaluate [evaluate-current #f])
  ;; Capture model text and layouts once, before serving the first click.
  ;; Never force the lazy solver tree while populating the command menu.
  (define files (make-hash))
  (define renderers
    (for/hasheq ([run (in-hash-values runs)])
      (values run (renderer run files))))
  (define (render run inst) ((hash-ref renderers run) inst))
  (define counter 0)
  (define by-id (make-hash))
  (define latest (make-hasheq))
  (define trees (make-hasheq))
  (define current (make-hasheq))
  (define forks (make-hasheq))
  (define witnesses '())

  (define (remember-witness! run id sat)
    (hash-set! by-id id (entry run sat))
    (set! witnesses (cons id witnesses))
    (when (> (length witnesses) 64)
      (hash-remove! by-id (last witnesses))
      (set! witnesses (take witnesses 64))))

  (define (show id)
    (define item (hash-ref by-id id))
    (define run (entry-run item))
    (define inst (entry-result item))
    (make-sterling-data (render run inst) id run inst files))

  (define (enter! run inst)
    (set! counter (add1 counter))
    (define id (number->string counter))
    (hash-set! latest run id)
    (hash-set! by-id id (entry run inst))
    (set-box! (Run-last-sterling-instance run) inst)
    (show id))

  (define (note id run action text hint)
    (define buttons
      (for/list ([button (actions run)])
        (if (equal? action (hash-ref button 'onClick))
            (hash-set (hash-set button 'text text) 'mouseover hint)
            button)))
    (update-message id (hash 'buttons buttons 'diagnosticError hint)))

  (define (advance run id action ctx)
    (define last-id (hash-ref latest run #f))
    (define item (and last-id (hash-ref by-id last-id)))
    (define last-result (and item (entry-result item)))
    (define fork? (member action '("initial-state" "fork")))
    (cond
      ;; A repeated initial click or a stale history button must never
      ;; advance the current solver behind the user's back.
      [(and last-id (or (not (equal? id last-id)) (not (Sat? last-result))))
       (show last-id)]
      [else
       (define (retry e)
         (if last-id
             (note last-id run action "Unable to continue · Retry" (exn-message e))
             (raise e)))
       (with-handlers ([exn:fail? retry])
         (define result
           (cond
             [fork?
              (define count
                (if (equal? action "initial-state") 0
                    (let ([state (hash-ref ctx 'state #f)])
                      (unless (exact-nonnegative-integer? state)
                        (raise-user-error "Select a state in the trace."))
                      (add1 state))))
              ;; Consecutive forks at one prefix must not cycle back to
              ;; earlier successors just because each result gets a new id.
              (define prior (hash-ref forks run #f))
              (define seen (if (and prior (= (car prior) count)) (cdr prior) '()))
              (define new (fork-trace run last-result count seen))
              (when (Sat? new)
                (hash-set! forks run (cons count (cons last-result seen))))
              new]
             [else
              (define root (or initial-tree (Run-result run)))
              (define cursor (hash-ref trees run #f))
              (define mode (case action [("next-C") 'C] [("next-P") 'P] [else 'next]))
              (define next (if cursor (tree:get-child cursor mode) root))
              (hash-remove! current run)
              (define inst (tree:get-value next))
              (when (Sat? inst)
                (hash-remove! forks run)
                (hash-set! trees run next)
                (hash-set! current run inst))
              inst]))
         (cond [(and last-id (Unsat? result))
                (note last-id run action
                      (if (equal? action "next") "No more instances" "No more results")
                      "Search exhausted in this scope. The previous instance is still shown.")]
               [else (enter! run result)]))]))

  (define (click payload)
    (define ctx (hash-ref payload 'context (hash)))
    (define name (if initial-tree (car (hash-keys runs))
                     (string->symbol (hash-ref ctx 'generatorName))))
    (define run (hash-ref runs name))
    (define id (hash-ref payload 'id #f))
    (define action (hash-ref payload 'onClick))
    (cond [(equal? action "near-miss")
           (define origin (hash-ref ctx 'originalId id))
           (define item (hash-ref by-id origin #f))
           (define original (and item (eq? run (entry-run item)) (entry-result item)))
           (near-miss-response run original origin payload
                               (lambda (inst) (render run inst))
                               (lambda (id sat) (remember-witness! run id sat)) files)]
          [(or (equal? action "next")
               (and (eq? 'temporal (get-option run 'problem_type))
                    (member action '("next-C" "next-P" "initial-state" "fork"))))
           (advance run id action ctx)]
          [else (raise-user-error "Unknown Sterling action.")]))

  (define (evaluate-message payload)
    (define value
      (with-handlers ([exn:fail? exn-message])
        (define id (hash-ref payload 'datumId))
        (define item (hash-ref by-id id #f))
        (unless (and item (can-evaluate? (entry-run item) (entry-result item)))
          (raise-user-error "This instance is unavailable. Open the result again."))
        (define run (entry-run item))
        (define inst (entry-result item))
        (define live? (eq? inst (hash-ref current run #f)))
        (define expression (hash-ref payload 'expression))
        (define state (hash-ref payload 'state 0))
        (cond [(and live? evaluate-current (equal? state 0)) (evaluate-current expression)]
              [model-namespace (evaluate-instance run inst (model-namespace) expression state #:current? live?)]
              [else "This instance has no evaluator."])))
    (message "eval" (hash 'id (hash-ref payload 'id) 'result (->string value))))

  (lambda (request)
    (case (hash-ref request 'type)
      [("meta") (make-sterling-meta (hash-keys runs))]
      [("data")
       (if initial-tree
           (advance (car (hash-values runs)) #f "next" (hash))
           (message "data" (hash)))]
      [("click") (click (hash-ref request 'payload))]
      [("eval") (evaluate-message (hash-ref request 'payload))]
      [else (raise-user-error "Unknown Sterling message.")])))

;; Serialize requests across sockets because a single search can issue
;; several commands on the shared solver stream.
(define (serve-provider state respond)
  (define lock (make-semaphore 1))
  (define chan (make-async-channel))
  (define (handle connection _)
    (let loop ()
      (define m (ws-recv connection))
      (unless (eof-object? m)
        (when (>= (get-verbosity) VERBOSITY_STERLING)
          (printf "Message received from Sterling: ~a~n" m))
        (define reply
          (cond [(equal? m "ping") "pong"]
                [else
                 (with-handlers ([exn:fail?
                                  (lambda (e)
                                    (printf "Sterling request failed: ~a~n" (exn-message e))
                                    "BAD REQUEST")])
                   (call-with-semaphore lock respond (string->jsexpr m)))]))
        (when (>= (get-verbosity) VERBOSITY_STERLING)
          (printf "Sending message to Sterling: ~a~n" reply))
        (ws-send! connection reply)
        (loop))))
  (define stop-service
    (ws-serve handle #:port (get-option state 'sterling_port) #:confirmation-channel chan))
  (define port (async-channel-get chan))
  (define mode (get-option state 'run_sterling))
  (dynamic-wind
    void
    (lambda ()
      (cond [(exn? port) (raise-user-error 'Sterling "Could not start provider. ~a" (exn-message port))]
            [(string? port) (raise-user-error 'Sterling "Could not start provider. ~a" port)]
            [(member mode '(serve "serve")) (serve-no-sterling #:provider-port port)]
            [else (serve-sterling-static #:provider-port port
                                         #:static-port (get-option state 'sterling_static_port)
                                         #:open-browser (not (member mode '(headless "headless"))))]))
    stop-service))

;; Preserve the single-result display API used by Forge and Forge/functional.
(define (display-model run orig-lazy-tree relation-map evaluate-func name command
                       filepath bitwidth funs-n-preds get-contrast-model-generator
                       #:model-namespace [model-namespace #f])
  (do-time "forgeserver display-model")
  (define (renderer r files)
    (make-renderer r files command name relation-map bitwidth filepath))
  (unless (member (get-option run 'run_sterling) '(off "off" #f))
    (serve-provider (get-state run)
                    (make-provider (hash name run) model-namespace #:initial-tree orig-lazy-tree
                                   #:renderer renderer #:evaluate evaluate-func))))

(define (menu-runs state)
  ;; Leave unevaluated commands lazy. An already evaluated UNSAT command
  ;; can still have counterfactuals, unlike a completed test or closed run.
  (for/hash ([(name run) (in-hash (State-runmap state))]
             #:when (or (not (tree:is-evaluated? (Run-result run)))
                        (is-sat? run)
                        (near-miss-available? run (tree:get-value (Run-result run)))))
    (values name run)))

(define (start-sterling-menu state nsa)
  (unless (member (get-option state 'run_sterling) '(off "off" #f))
    (define runs (menu-runs state))
    (cond [(hash-empty? runs)
           (printf "There was nothing useful to visualize: all commands were already executed and produced no instances.~n")]
          [else
           (when (> (get-verbosity) VERBOSITY_LOW)
             (printf "Starting Sterling in command-selection mode...~nAvailable commands: ~a~n" (hash-keys runs)))
           (serve-provider state (make-provider runs (lambda () (namespace-anchor->namespace (nsa)))))])))
