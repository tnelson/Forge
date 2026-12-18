#lang racket/base

(require (only-in racket/syntax format-symbol))

(require forge/shared)
(require (only-in forge/lang/ast raise-forge-warning))
(require racket/class racket/match)
(require forge/pardinus-cli/server/pardinus-server
         forge/solver-specific/server-common
         (only-in racket thunk ~a))

(provide configure declare-ints print-cmd print-cmd-cont print-eoi cmd declare-univ
         declare-rel declare-target read-solution solve v r x tupleset (rename-out [-> product])
         pardinus-port)
(provide assert e f i a define-const)
(provide read-evaluation read-ack)
(provide clear)

(define server-name "Pardinus")

(provide start-server native-glucose-available? predict-native-glucose-available?
         native-cadical-available? predict-native-cadical-available?)

; Solver-level warnings should prevent caching for the run yielding the warning.
(provide warning-count)
(define warnings-received 0)
(define (note-warning!) (set! warnings-received (add1 warnings-received)))
(define (warning-count) warnings-received)
(define (start-server [solver-type 'stepper] [solver-subtype 'default] [java-exe #f])
  (when (>= (get-verbosity) VERBOSITY_HIGH)
    (printf "Starting ~a server.~n" server-name))
  (define kks (new server%
                   [name server-name]
                   [initializer (thunk (pardinus-initializer solver-type solver-subtype java-exe))]))
  (send kks initialize)
  (define stdin-val (send kks stdin))
  (define stderr-val (send kks stderr))
  (define stdout-val (send kks stdout))
  (define close-server (thunk 
    (begin 
      (when (>= (get-verbosity) VERBOSITY_HIGH)
        (printf "Shutting down ~a solver process...~n" server-name))
      (send kks shutdown))))
  (define is-running? (thunk (send kks initialized?)))
  (values stdin-val stdout-val stderr-val close-server is-running?))

; Prints all Kodkod commands issued during the dynamic
; extent of the given expressions to the provided port.
(define-syntax-rule (cmd [port] expr ...)
  (parameterize ([pardinus-port port])
    expr ...
    (flush-output port)))


; All command functions from this module (e.g., solve)
; write their Kodkod command to kodkod-port.
(define pardinus-port
  (make-parameter (current-output-port)
                  (lambda (port)
                    (unless (output-port? port)
                      (error 'pardinus-port "expected an output-port?, given ~a" port))
                    port)))

(define-syntax-rule (pardinus-display arg)
  (begin
    (when (>= (get-verbosity) VERBOSITY_HIGH)
      (display arg))
    (display arg [pardinus-port])))

; Prints the given command string to the kodkod-port.
(define-syntax-rule (print-cmd arg ...)
  (begin
    (pardinus-display (format arg ...))
    (pardinus-display #\newline)))

(define-syntax-rule (print-cmd-cont arg ...)
    (pardinus-display (format arg ...)))

(define (print-eoi)
  (pardinus-display #\uFFFF))

; Commands
(define (configure . kvs)
  (print-cmd "(configure ~a)" (keyword-apply ~a '(#:separator) '(" ") kvs)))

(define (assert val)      
  (print-cmd "(assert ~a)" val))

; The solve-type parameter communicates an exploration mode for the next iteration to Pardinus
; The run-name parameter uniquely identifies the run to the engine
(define (solve run-name [solve-type ""])
  (print-cmd (format "(with ~a (solve ~a))" run-name solve-type))
  (print-eoi))

(define (clear run-name)
  (print-cmd (format "(with ~a (clear))" run-name))
  (print-eoi))

;; Declarations and definitions
(define (define-const id val) (print-cmd "(~a ~a)" id val))
(define (declare-univ size)   (print-cmd "(univ ~a)" size))

(define (declare-ints ints idxs)
  (print-cmd-cont "(ints [")
  (for ([int ints][idx idxs])
    (print-cmd-cont "(~a ~a)" int idx))
  (print-cmd "])"))

(define declare-rel
  (case-lambda
    [(id lo hi) (print-cmd "(~a [~a :: ~a])" id lo hi)]
    [(id exact) (print-cmd "(~a [~a])" id exact)]))

(define (declare-target id target)
  (print-cmd "(target ~a [~a])" id target))

(define (declare id val)
  (print-cmd "(~a ~a)" id val))

; Identifiers
(define (r idx) (format-symbol "r:~a" idx))  ; relational constant
(define (x idx) (format-symbol "x:~a" idx))  ; time-variable relational constant (Pardinus)
(define (e idx) (format-symbol "e:~a" idx))  ; relational expression
(define (f idx) (format-symbol "f:~a" idx))  ; boolean expression
(define (i idx) (format-symbol "i:~a" idx))  ; bitvector expression
(define (v idx) (format-symbol "v:~a" idx))  ; bitvector expression
(define (a idx) (format-symbol "a:~a" idx))  ; atom expression

; Built-in constants
(define-values (TRUE FALSE UNIV NONE IDEN INTS)
  (apply values '(true false univ none iden ints)))

; Tuples
(define tuple list)
(define-syntax tupleset
  (syntax-rules ()
    [(_ #:range from to) (format "{~a ... ~a}" from to)]
    [(_ #:area  from to) (format "{~a # ~a}" from to)]
    [(_ #:tuples ts)     (format "{~a}" (keyword-apply ~a '(#:separator) '(" ") ts))]
    [(_ t ...)           (format "{~a}" (~a t ... #:separator " "))]))

; Operators
(define-syntax-rule (define-ops [id symbol] ...)
  (define-values (id ...)
    (values (lambda e `(symbol ,@e)) ...)))

(define-ops
  ; polymorphic
  [ite ite] [= =]

  ; boolean
  [not !] [and &&] [or \|\|] [<=> <=>] [=> =>]

  ; bitvector
  [set set] [bvabs abs] [bvsgn sgn] [bvneg -] [bvnot ~]
  [bvslt <] [bvsle <=] [bvand &] [bvor \|] [bvxor ^]
  [bvshl <<] [bvlshr >>>] [bvashr >>]
  [bvadd +] [bvsub -] [bvmul *] [bvsdiv /] [bvsrem %]

  ; relational
  [no no] [lone lone] [one one] [some some] [sum sum] [-> ->] [in in])

; Quantified constraints
(define (quant-constraint quant id mult expr constraint)
  (print-cmd (format "(~a ([~a : ~a ~a]) ~a)" quant id mult expr constraint)))

; Reads a solution to a Kodkod problem from specified
; input port and returns a hashtable or a list.
;
; If the problem  is satisfiable, the result is a
; hashtable mapping relation identifiers to sets of
; tuples.  A set of tuples is represented as a list of
; lists (of natural numbers), with no duplicates.
;
; If the problem is unsatisfiable, the result is a set
; of formula identifiers, represented as a list with no
; duplicates, which identify the formulas in the problem
; that form a minimal unsatisfiable core.  The produced
; list will be non-empty if the underlying solver was
; instructed to provide cores; it will be empty otherwise.

(define (read-solution port err-port)
  (define result (read port))
  (when (> (get-verbosity) VERBOSITY_LOW)
    (writeln result))  
  (match result
    ;; A message that was put in the buffer for debugging/info. Ignore it.
    ;; (It will be printed above if verbosity is > low.)
    ;; Continue looking for a real solution.
    [(list (== 'info ) _ ...)
     (read-solution port err-port)]
    ; Pardinus reports problems that are recoverable with `(warning "...")`.
    [(list (== 'warning) (? string? msg))
     (note-warning!)
     (raise-forge-warning #:msg msg #:context server-name)
     (read-solution port err-port)]
    
    ;; SAT results. Engine MUST provide statistics, run name, and metadata elements
    ; expect a list of instances now (which may be singleton)
    [(list (== 'sat)
           (== ':name) solver-run-name
           (== ':model) (list (list (list rid val) ...) ...)
           (== ':stats) (list stat ...)
           (== ':metadata) (list md ...))
     (define data (for/list ([rs rid][tupless val])     ; create a list
                    (for/hash ([r rs] [tuples tupless]) ; of hashes
                      (values r tuples))))     
     (list 'sat solver-run-name data stat md)]     ; of rel->tuple-list entries
    
    ;; UNSAT results with and without core
    [(list (== 'unsat)
           (== ':name) solver-run-name
           (== ':core) (list sid ...)
           (== ':stats) (list stat ...))
     (list 'unsat solver-run-name sid stat)]
    [(list (== 'unsat)
           (== ':name) solver-run-name
           (== ':stats) (list stat ...))
     (list 'unsat solver-run-name #f stat)]

    ;; end of instance stream (empty data and empty statistics list)
    [(list (== 'no-more-instances)
           (== ':name) solver-run-name)
     (list 'no-more-instances solver-run-name #f '())]
    [(== eof)
     ; *** FLUSH ERROR OUTPUT FROM WORKER PROCESS ***
     (port-echo err-port (current-error-port) #:title server-name)
     (error (format "~a CLI shut down unexpectedly while running!" server-name))]
    [other (error 'read-solution "Unrecognized solver output: ~a" other)]))

(define (read-evaluation port err-port)
  (define result (read port))
  (when (> (get-verbosity) VERBOSITY_LOW)
    (writeln result))
  (match result
    ;; A message that was put in the buffer for debugging/info. Ignore it.
    ;; (It will be printed above if verbosity is > low.)
    [(list (== 'info ) _ ...)
     (read-evaluation port err-port)]
    [(list (== 'warning) (? string? msg))
     (note-warning!)
     (raise-forge-warning #:msg msg #:context server-name)
     (read-evaluation port err-port)]
    [(list (== 'evaluated) (== ':expression) atoms)
     (cons 'expression atoms)]
    [(list (== 'evaluated) (== ':int-expression) val)
     (cons 'int-expression val)]
    [(list (== 'evaluated) (== ':formula) val)
     (cons 'formula (equal? val 'true))]
    [(list (== 'unsat))
     (error "Current engine ran out of instances; evaluator is untrustworthy.")]
    [(== eof)
     ; *** FLUSH ERROR OUTPUT FROM WORKER PROCESS ***
     (port-echo err-port (current-error-port) #:title server-name)
     (error (format "~a CLI shut down unexpectedly while evaluating!" server-name))]))

; port-echo reads until end-of-file, so use it only after the solver has shut down.
;   While the solver may still be running, use port-echo-available.
; TODO: the solver's error log is only shown when something goes wrong (error path)

(define (read-ack port err-port)
  (define result (read port))
  (when (> (get-verbosity) VERBOSITY_LOW)
    (writeln result))  
  (match result
    ;; A message that was put in the buffer for debugging/info. Ignore it.
    ;; (It will be printed above if verbosity is > low.)
    [(list (== 'info ) _ ...)     
     (read-ack port err-port)]
    [(list (== 'warning) (? string? msg))
     (note-warning!)
     (raise-forge-warning #:msg msg #:context server-name)
     (read-ack port err-port)]
    [(list (== 'ack) id)     
     id]    
    [(== eof)
     ; *** FLUSH ERROR OUTPUT FROM WORKER PROCESS ***
     (port-echo err-port (current-error-port) #:title server-name)
     (error (format "~a CLI shut down unexpectedly while sending problem definition!" server-name))]
    [else
     ; *** FLUSH ERROR OUTPUT FROM WORKER PROCESS ***
     (port-echo-available err-port (current-error-port) #:title server-name)
     (error (format "Bad syntax in response from solver: ~a" result))]))

; Echo what the port holds right now (even if no EOF yet, or ever)
(define (port-echo-available in-port out-port #:title [title #f])
  (define so-far (open-output-bytes))
  (define buffer (make-bytes 4096))
  (let loop ()
    (define n (read-bytes-avail!* buffer in-port))
    (when (exact-positive-integer? n)
      (write-bytes buffer so-far 0 n)
      (loop)))
  (port-echo (open-input-bytes (get-output-bytes so-far)) out-port #:title title))
