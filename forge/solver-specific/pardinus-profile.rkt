#lang typed/racket/base/optional

; Pardinus-specific profiling functionality. Specifically, translation phase: clauses and time taken.

(require forge/types/ast-adapter
         (only-in forge/sigs-structs get-option Run-spec Run-spec-preds Sig? Sig-name)
         (only-in forge/utils/collector collect)
         racket/list
         racket/string
         racket/match
         racket/math
         racket/format
         racket/path
         racket/runtime-path)
(require/typed forge/lang/ast
  [deparse (-> node String)])
(require/typed text-table
  [simple-table->string (-> (Listof (Listof String)) #:align (Listof Symbol) String)])

(provide translation-profile-args register-translation-profile-run! report-translation-profile fmt-count)

; Pardinus reports a formula's position as a string: "f:i,j,..."
(define-type Path String)
; 'preds: one row per predicate
; 'calls: one row per predicate use (as in a code profiler's call tree)
; 'lines: preds, but including each line of the predicate separately
(define-type Mode (U 'preds 'calls 'lines))

(: profile-on? (-> Run-spec Boolean))
(define (profile-on? run-spec)
  (not (equal? (get-option run-spec 'translation_profile) 'off)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where each formula of the problem sits
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Log of a predicate call, with the depth of the call 
(struct call ([spacer : node/fmla/pred-spacer] [depth : Integer]))
; A top-level constraint along with a row label and whether to show its source lines in 'lines mode
(struct unit ([label : String] [lines? : Boolean]) #:transparent)
; A formula with the pred calls around it (innermost first), source line, and its top-level unit.
(struct site ([formula : node/formula] [calls : (Listof call)] [line : String] [unit : unit]))

(: call-name (-> call Symbol))
(define (call-name c) (node/fmla/pred-spacer-name (call-spacer c)))

; Collect formulas for each reported path string, and calls in the order reached
(: index-sites (-> (Listof node/formula) Symbol Integer (Values (HashTable Path site) (Listof call))))
(define (index-sites run-constraints run-name explicit)
  (define sites : (Mutable-HashTable Path site) (make-hash))
  (define calls-reached : (Listof call) '())
  
  (: visit (-> node/formula Path (Listof call) (Option String) unit Void))
  (define (visit f path enclosing-calls enclosing-line u)
    (define line (or (user-line f) enclosing-line))
    (: visit-part (-> node/formula Integer Void))
    (define (visit-part part k)
      (visit part (format "~a,~a" path k) enclosing-calls line u))
    (cond
      [(node/fmla/pred-spacer? f)
       ; Pardinus doesn't see a space, only the call's body. 
       (define c (call f (length enclosing-calls)))
       (set! calls-reached (cons c calls-reached))
       (visit (node/fmla/pred-spacer-expanded f) path (cons c enclosing-calls) line u)]
      [else
       (hash-set! sites path (site f enclosing-calls (line-to-show f enclosing-line) u))
       (cond
         ; Quantifier's declarations come before its body in the path string. 
         [(node/formula/quantified? f)
          (visit-part (node/formula/quantified-formula f) (length (node/formula/quantified-decls f)))]
         [(node/formula/op-on-formulas? f)
          (for ([part (node/formula/op-on-formulas-children f)] [k : Integer (in-naturals)])
            (visit-part part k))])]))

  ; Walk over all top-level constraints, gathering calls          
  (for ([f run-constraints] [i : Integer (in-naturals)])
    (visit f (format "f:~a" i) '() #f (unit-of run-name explicit i f)))
  (values sites (reverse calls-reached)))

(: line-to-show (-> node/formula (Option String) String))
(define (line-to-show f enclosing-line)
  (or (user-line f)
      (and (node/formula/op? f) (ormap user-line (node/formula/op-children f)))
      enclosing-line
      "(no location)"))

; Assign kind (top-level, field declaration, sig declaration, or bounds formula) to non-pred formula
(: unit-of (-> Symbol Integer Integer node/formula unit))
(define (unit-of run-name explicit i f)
  (cond
    [(< i explicit) (unit (format "~a (top-level)" run-name) #t)]
    [else
     (define rels (relations-in f))
     (define field (findf (lambda ([r : node/expr/relation]) (not (Sig? r))) rels))
     (define sig (findf Sig? rels))
     (cond [field (unit (format "field ~a.~a" (node/expr/relation-parent field) (node/expr/relation-name field)) #f)]
           [(Sig? sig) (unit (format "sig ~a" (Sig-name sig)) #f)]
           [else (unit "(bounds)" #f)])]))

(: relations-in (-> node/formula (Listof node/expr/relation)))
(define (relations-in f)
  (filter node/expr/relation?
          (collect f (lambda ([n : node] [ctxt : Any]) (and (node/expr/relation? n) n)) #:order 'pre-order)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Registration of a run
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Pardinus configuration arg for this module's profiling
(: translation-profile-args (-> Run-spec String))
(define (translation-profile-args run-spec)
  (if (profile-on? run-spec) " :profile true" ""))

; Information about a run, including a mix of profiling and Run information.
(struct run-info ([name : Symbol] [mode : Mode] [temporal? : Boolean]
                  [sites : (HashTable Path site)] [calls : (Listof call)]))

; Map (by identity) from a core-map to its run info. 
; We use the core-map as a key for the run; we don't actually care what is in it.
(: registered-runs (Weak-HashTable (Mutable-HashTable Integer node/formula) run-info))
(define registered-runs (make-weak-hasheq))

(: register-translation-profile-run! (-> (Mutable-HashTable Integer node/formula) Symbol Run-spec (Listof node/formula)
                                         Void))
(define (register-translation-profile-run! core-map run-name run-spec run-constraints)
  (when (profile-on? run-spec)
    (define v (get-option run-spec 'translation_profile))
    (define log (get-option run-spec 'logtranslation))
    (cond
      ; If unsat cores are being recorded, profiling is disabled.
      [(and (exact-integer? log) (> log 0))
       (printf "~nTranslation profile for ~a: not available when unsat cores are recorded (option logtranslation).~n"
               run-name)]
      [else
       (define explicit (length (append-map maybe-and->list (Run-spec-preds run-spec))))
       (define-values (sites calls) (index-sites run-constraints run-name explicit))
       (hash-set! registered-runs core-map
                  (run-info run-name
                            (cond [(equal? v 'calls) 'calls] [(equal? v 'lines) 'lines] [else 'preds])
                            (equal? (get-option run-spec 'problem_type) 'temporal)
                            sites calls))])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Pardinus's report, and attribution of its costs to paths
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(struct cost ([ns : Integer] [clauses : Integer]) #:transparent)
(define zero (cost 0 0))
(: cost+ (-> cost cost cost))
(define (cost+ a b) (cost (+ (cost-ns a) (cost-ns b)) (+ (cost-clauses a) (cost-clauses b))))
(: cost-sum (-> (Listof cost) cost))
(define (cost-sum cs) (for/fold ([acc : cost zero]) ([c cs]) (cost+ acc c)))

; Adds c to the cost under k
(: add! (All (K) (-> (Mutable-HashTable K cost) K cost Void)))
(define (add! h k c) (hash-update! h k (lambda ([x : cost]) (cost+ x c)) (lambda () zero)))

; The statistics values from (key value ...) 
(: stat-values (-> Any Symbol (Listof Any)))
(define (stat-values stats key)
  (define found (and (list? stats) (findf (lambda ([s : Any]) (and (pair? s) (eq? (car s) key))) stats)))
  (if (and (pair? found) (list? (cdr found))) (cdr found) '()))

; The cost to translate a formula
(struct entry ([id : Integer] [parent : Integer] [path : Path] [cost : cost]))
; Full profile report from Pardinus
(struct profile ([translations : Integer] [sbp-clauses : Integer] [other-clauses : Integer]
                 [entries : (Listof entry)]))

(: read-profile (-> Any (Option profile)))
(define (read-profile stats)
  (define entries (filter-map read-entry (stat-values stats 'profile)))
  (match (stat-values stats 'profile-other)
    [(list (? exact-integer? translations) (? exact-integer? sbp) (? exact-integer? other))
     #:when (pair? entries)
     (profile translations sbp other entries)]
    [_ #f]))

(: read-entry (-> Any (Option entry)))
(define (read-entry e)
  (match e
    [(list (? exact-integer? id) (? exact-integer? parent) (? string? path)
           (? exact-integer? ns) (? exact-integer? clauses))
     (entry id parent path (cost ns clauses))]
    [_ #f]))

; Raw entries are: (id parent "f:path" ns clauses)
; parent is the formula being translated when the formula was first reached (-1 if none).
(: attribute (-> (Listof entry) (HashTable Path site) (Values (HashTable Path cost) cost)))
(define (attribute entries sites)
  (define home : (Mutable-HashTable Integer Path) (make-hasheqv))
  (define self : (Mutable-HashTable Path cost) (make-hash))
  (define pathless
    (for/fold ([acc : cost zero]) ([e entries])
      (define path (entry-path e))
      (define h (if (hash-has-key? sites path) path (hash-ref home (entry-parent e) #f)))
      (cond [h (hash-set! home (entry-id e) h) (add! self h (entry-cost e)) acc]
            [else (cost+ acc (entry-cost e))])))
  (values self pathless))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Report
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; *** Entry point from caller ***
(: report-translation-profile (-> Any (Mutable-HashTable Integer node/formula) Void))
(define (report-translation-profile stats core-map)
  (define info (hash-ref registered-runs core-map #f))
  (define prof (read-profile stats))
  (when (and info prof)
    (print-table info prof)))

(define-type Row-Key (U Symbol call unit))
; A table row 
(struct row ([label : String] [total : (Option Integer)] [own : cost] [key : (Option Row-Key)]))

(: own-clauses (-> row Integer))
(define (own-clauses r) (cost-clauses (row-own r)))
(: below-share? (-> Integer Integer Integer Boolean))
(define (below-share? part whole denom) (< (* part denom) (max 1 whole)))

; Rows with under 1% of the total clauses or 2% of the total time get folded together
(: fold-rows (-> (Listof row) cost String (Listof row)))
(define (fold-rows rows all more-fmt)
  (define (minor? [r : row])
    (and (below-share? (or (row-total r) (own-clauses r)) (cost-clauses all) 100)
         (below-share? (cost-ns (row-own r)) (cost-ns all) 50)))
  (define-values (rest kept) (partition minor? rows))
  (if (< (length rest) 2)
      rows
      (append kept (list (row (format more-fmt (length rest)) #f (cost-sum (map row-own rest)) #f)))))

(: print-table (-> run-info profile Void))
(define (print-table info prof)
  (define mode (run-info-mode info))
  (define sites (run-info-sites info))
  (define calls (run-info-calls info))
  (define-values (path-costs pathless) (attribute (profile-entries prof) sites))
  ; If the problem is temporal, then the path-less formulas are the temporal encoding.
  (define trace (if (run-info-temporal? info) pathless zero))
  (define sbp (cost 0 (profile-sbp-clauses prof)))
  (define other (cost+ (if (run-info-temporal? info) zero pathless) (cost 0 (profile-other-clauses prof))))
  (define all (cost-sum (list* trace sbp other (hash-values path-costs))))
  (define-values (own total) (tally mode path-costs sites))
  (define lines : (HashTable Row-Key (Listof row))
    (if (equal? mode 'lines) (line-rows mode path-costs sites all) (hash)))
  (: with-lines (-> (Listof row) (Listof row)))
  (define (with-lines rs)
    (append-map (lambda ([r : row])
                  (define k (row-key r))
                  (cons r (if k (hash-ref lines k (lambda () '())) '())))
                rs))
  (define rows
    (append (with-lines (if (equal? mode 'calls)
                            (fold-rows (call-rows calls own total) all "(~a more calls)")
                            (fold-rows (predicate-rows calls own total) all "(~a more predicates)")))
            (with-lines (fold-rows (unit-rows own) all "(~a more declarations)"))
            (extra-rows trace sbp other)
            (list (row "sum of own" #f all #f))))
  (define noun (if (equal? mode 'calls) "call" "predicate"))
  (print-header info prof noun)
  (render-rows noun rows all))

; Determine which report row a call should be under (or, in 'calls mode, itself)
(: call-key (-> Mode call Row-Key))
(define (call-key mode c) (if (equal? mode 'calls) c (call-name c)))

; Determine under which report row a formula's cost should be under
(: owner-key (-> Mode site Row-Key))
(define (owner-key mode s)
  (define calls (site-calls s))
  (if (null? calls) (site-unit s) (call-key mode (first calls))))

;The cost of formulas in a row (reported as direct cost and sub-row cost)
(: tally (-> Mode (HashTable Path cost) (HashTable Path site)
             (Values (HashTable Row-Key cost) (HashTable Row-Key cost))))
(define (tally mode path-costs sites)
  (define own : (Mutable-HashTable Row-Key cost) (make-hash))
  (define total : (Mutable-HashTable Row-Key cost) (make-hash))
  (for ([(p c) path-costs])
    (define s (hash-ref sites p))
    (add! own (owner-key mode s) c)
    (for ([k (remove-duplicates (map (lambda ([cl : call]) (call-key mode cl)) (site-calls s)))])
      (add! total k c)))
  (values own total))

(: key-row (-> String Row-Key (HashTable Row-Key cost) (HashTable Row-Key cost) row))
(define (key-row label k own total)
  (row label (cost-clauses (hash-ref total k (lambda () zero))) (hash-ref own k (lambda () zero)) k))

; One row per call, indented by depth 
(: call-rows (-> (Listof call) (HashTable Row-Key cost) (HashTable Row-Key cost) (Listof row)))
(define (call-rows calls own total)
  (for/list : (Listof row) ([c calls])
    (define indent (make-string (* 2 (call-depth c)) #\space))
    (key-row (format "~a~a  ~a" indent (call-name c) (or (user-line (call-spacer c)) "")) c own total)))

; One row per predicate, with its number of uses if more than one
(: predicate-rows (-> (Listof call) (HashTable Row-Key cost) (HashTable Row-Key cost) (Listof row)))
(define (predicate-rows calls own total)
  (define uses : (Mutable-HashTable Symbol Integer) (make-hasheq))
  (for ([c calls]) (hash-update! uses (call-name c) add1 (lambda () 0)))
  (define by-name
    (for/list : (Listof row) ([name (sort (hash-keys uses) symbol<?)])
      (define n (hash-ref uses name))
      (key-row (format "~a~a" name (if (> n 1) (format " (~a uses)" n) "")) name own total)))
  ((inst sort row Integer) by-name > #:key (lambda ([r : row]) (or (row-total r) 0))))

; One row for top-level formulas outside predicates. (These are called "units" here because
; they correspond to unit clauses in the Pardinus encoding.)
(: unit-rows (-> (HashTable Row-Key cost) (Listof row)))
(define (unit-rows own)
  ((inst sort row Integer)
   (for/list : (Listof row) ([(k c) own] #:when (unit? k))
     (row (unit-label k) (cost-clauses c) c (and (unit-lines? k) k)))
   > #:key own-clauses))

; Rows beyond the formulas that Forge gives 
(: extra-rows (-> cost cost cost (Listof row)))
(define (extra-rows trace sbp other)
  (for/list : (Listof row) ([label '("(trace encoding)" "(symmetry breaking)" "(other)")]
                            [c (list trace sbp other)]
                            #:unless (equal? c zero))
    (row label (cost-clauses c) c #f)))

(: print-header (-> run-info profile String Void))
(define (print-header info prof noun)
  (printf "~nTranslation profile for ~a:~n" (run-info-name info))
  (when (> (profile-translations prof) 1)
    (printf "  (summed over the ~a translations made, one per trace length tried)~n" (profile-translations prof)))
  (printf "  total: clauses built for the ~a, with the predicates it calls (reused clauses not shown);~n" noun)
  (printf "  own: built by its own formulas.~n"))


;;;;;;;;;;;;;;;;;;;;;
; Mode `lines helpers
;;;;;;;;;;;;;;;;;;;;;

; The cost of a constraint on a model source line. (Constraints may spread over multiple lines.)
(struct line-cost ([own : cost] [formula : node/formula] [top : Integer]))

(: add-formula (-> line-cost node/formula cost line-cost))
(define (add-formula lc f c)
  (define costlier? (> (cost-clauses c) (line-cost-top lc)))
  (line-cost (cost+ (line-cost-own lc) c)
             (if costlier? f (line-cost-formula lc))
             (if costlier? (cost-clauses c) (line-cost-top lc))))

; In 'lines mode, for each predicate, one row per line of its body (calls excluded)
(: line-rows (-> Mode (HashTable Path cost) (HashTable Path site) cost (HashTable Row-Key (Listof row))))
(define (line-rows mode path-costs sites all)
  ; row key -> "file:line" -> cost
  (define by-key : (Mutable-HashTable Row-Key (Mutable-HashTable String line-cost)) (make-hash))
  (for ([(p c) path-costs])
    (define s (hash-ref sites p))
    (define lines (hash-ref! by-key (owner-key mode s) (lambda () : (Mutable-HashTable String line-cost) (make-hash))))
    (hash-update! lines (site-line s)
                  (lambda ([lc : line-cost]) (add-formula lc (site-formula s) c))
                  (lambda () (line-cost zero (site-formula s) -1))))
  (for/hash : (HashTable Row-Key (Listof row)) ([(k lines) by-key])
    (values k (fold-rows (sorted-line-rows lines) all "    (~a more lines)"))))

(: sorted-line-rows (-> (HashTable String line-cost) (Listof row)))
(define (sorted-line-rows lines)
  ((inst sort row Integer)
   (for/list : (Listof row) ([(where lc) lines])
     (row (format "    ~a  ~a" where (snippet (line-cost-formula lc) 44)) #f (line-cost-own lc) #f))
   > #:key own-clauses))

; Print column header and rows
(: render-rows (-> String (Listof row) cost Void))
(define (render-rows noun rows all)
  (define table
    (simple-table->string
     (cons (list noun "total" "own" "own %" "own time" "time %")
           (for/list : (Listof (Listof String)) ([r rows])
             (define total (row-total r))
             (define own (row-own r))
             (list (row-label r)
                   (if total (fmt-count total) "")
                   (fmt-count (cost-clauses own))
                   (fmt-pct (cost-clauses own) (cost-clauses all))
                   (format "~ams" (exact-round (/ (cost-ns own) 1e6)))
                   (fmt-pct (cost-ns own) (cost-ns all)))))
     #:align '(left right ...)))
  (for ([line (string-split table "\n")])
    (printf "  ~a~n" line)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Source locations and formatting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Produce truncated formula text for printing with limited horizontal space
(: snippet (-> node Nonnegative-Integer String))
(define (snippet n width)
  (~a (string-normalize-spaces (deparse n)) #:max-width width #:limit-marker "..."))

; Pretty-printing paths
(define-runtime-path forge-dir "..")
(define forge-dir-string (path->string (simplify-path forge-dir)))

; Pretty-printing source locations (handling "locations" that aren't Forge source, such as 
; sealed formula info for wheats)
(: user-line (-> node (Option String)))
(define (user-line n)
  (define loc (and (not (node/formula/sealed? n)) (nodeinfo-loc (node-info n))))
  (define src (and loc (srcloc-source loc)))
  (define line (and loc (srcloc-line loc)))
  (and src line
       (not (and (path? src) (string-suffix? (path->string src) ".rkt")
                 (string-prefix? (path->string (simplify-path src)) forge-dir-string)))
       (format "~a:~a" (if (path? src) (file-name-from-path src) src) line)))

; Pretty-formatting for profile-log lines
(: fmt-count (-> Integer String))
(define (fmt-count n)
  (cond [(>= n 10000000) (format "~aM" (exact-round (/ n 1000000)))]
        [(>= n 1000000) (format "~aM" (/ (exact-round (/ n 100000)) 10.0))]
        [(>= n 10000) (format "~ak" (exact-round (/ n 1000)))]
        [(>= n 1000) (format "~ak" (/ (exact-round (/ n 100)) 10.0))]
        [else (format "~a" n)]))
(: fmt-pct (-> Integer Integer String))
(define (fmt-pct part whole)
  (if (zero? whole) "-" (format "~a%" (/ (exact-round (* 1000.0 (/ part whole))) 10.0))))
