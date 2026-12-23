#lang racket/base

(require forge/lang/ast racket/date xml racket/string
         forge/sigs-structs ; for Sat/Unsat
         forge/shared
         racket/path
         (prefix-in @ (only-in racket > - +))
         (only-in racket/file file->string)
         racket/hash
         (only-in racket first second rest empty empty? remove-duplicates curry
                         mutable-set set-subtract set->list set-union!
                         list->mutable-set filter-not range))

(provide solution-to-XML-string model-source sterling-viz-to-xml)

;; Source locations refer to the model at the start of the session.
;; Share the same text between the XML and the clause descriptions.
(define (model-source files filepath)
  (and (path-string? filepath)
       (hash-ref! files (path->complete-path filepath)
         (lambda ()
           (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
             (regexp-replace* #rx"\r\n?" (file->string filepath) "\n"))))))

(define (atom-to-XML-string atom)
  (string-append "<atom label=\"" (format "~a" atom) "\"/>"))

(define (sig-contents-to-XML-string data sig-rel tuple-annotations)
  ;; TODO annotate: currently nowhere to put metadata at the tuple level
  (apply string-append (map (λ (x) (atom-to-XML-string (first x))) (reverse (hash-ref data sig-rel)))))

(define (sig-to-XML-string data sig-rel sigID ID-hash tuple-annotations)
  (string-append "<sig label=\"" (relation-name sig-rel) "\" ID=\"" (number->string sigID) "\" parentID=\"" (number->string (hash-ref ID-hash (relation-parent sig-rel))) "\">\n"
                 (sig-contents-to-XML-string data sig-rel tuple-annotations)
                 "\n</sig>\n\n"))

(define (skolem-to-XML-string data skolem-rel skolemID ID-hash r-tuple-annotations)
  ; No parent for skolems + use relation-to-xml (set of tuples, not set)
  (string-append "<skolem label=\"" (relation-name skolem-rel) "\" ID=\"" (number->string skolemID) "\">\n"
                 (relation-to-XML-string data skolem-rel r-tuple-annotations)
                 (types-to-XML-string skolem-rel ID-hash)
                 "\n</skolem>\n\n"))

(define (tuple-to-XML-string r-tuple-annotations tuple)  
  ; Tuple is a list of atom symbols
  ; r-tuple-annotations is a map from lists-of-symbols to lists-of-pairs-of-symbols
  (define annotations (if (hash-has-key? r-tuple-annotations tuple)
                          (hash-ref r-tuple-annotations tuple)
                          empty))
  (string-append (format "<tuple~a>" (if (empty? annotations) ""
                                         (string-join (map (lambda (a)
                                                             (format "~a=\"~a\""
                                                                     (symbol->string (car a))
                                                                     (symbol->string (cdr a))))
                                                           annotations) " " #:before-first " ")))
                 (apply string-append (map atom-to-XML-string tuple))
                 "</tuple>\n"))

(define (relation-to-XML-string data rel r-tuple-annotations)
  (define rdata (hash-ref data rel))
  ; *FORCE INCLUSION* of any tuple with an annotation, even if it's not in the instance
  ; TODO: this will not be safe in Electrum, since LN may vary between timeslots.
  (define rdata-plus (remove-duplicates (append rdata (hash-keys r-tuple-annotations))))
  (when (and (@> (get-verbosity) VERBOSITY_LOW)
             (@> (length rdata-plus) (length rdata)))
    (printf "Forcing inclusion of LN- tuples: ~a~n" (remove* rdata rdata-plus)))

  ;(printf "rdata-plus: ~a~n" rdata-plus)
  (apply string-append (map (curry tuple-to-XML-string r-tuple-annotations) rdata-plus)))

(define (type-to-XML-string typestring ID-hash)
  (string-append "<type ID=\"" (number->string (hash-ref ID-hash typestring)) "\"/>"))
  ; Always give univ as parent type, to avoid LN- causing a type error in Sterling (TN Jan 30 '21)
  ;(string-append "<type ID=\"" (number->string 2) "\"/>"))

(define (types-to-XML-string rel ID-hash)  
  (define xml-expected-types
    (map (λ (x) (type-to-XML-string x ID-hash)) ((relation-typelist-thunk rel))))
  
  (string-append "<types>"                                     
                     (apply string-append xml-expected-types)
                 "</types>\n"))

; Jan 30 '21, TN: Currently Sterling supports annotations on tuples (not individual atoms, so only fields for now)
(define (field-to-XML-string data rel fieldID ID-hash tuple-annotations)
  (define r-tuple-annotations (if (hash-has-key? tuple-annotations rel)
                                  (hash-ref tuple-annotations rel)
                                  (hash)))  
  (string-append "<field label=\"" (relation-name rel) "\" ID=\"" (number->string fieldID) "\" parentID=\"" (number->string (hash-ref ID-hash (first ((relation-typelist-thunk rel))))) "\">\n"
                 (relation-to-XML-string data rel r-tuple-annotations)
                 (types-to-XML-string rel ID-hash)
                 "\n</field>\n\n"))

; Possibly annotate the XML with instructions on where to find visualization info.
; The option supports a _list_ of files, so Racket needs to disambiguate. 
(define (sterling-viz-to-xml run-options filepath)
  ; The dedicated 'sterling_viz option holds the viz file(s); it applies regardless of the
  ; Sterling open mode (browser/headless/webview). For backward compatibility, fall back to a
  ; legacy viz path/list left in 'run_sterling (its string/list form).
  (define sv-opt (and run-options (hash-ref run-options 'sterling_viz #f)))
  (define rs-opt (and run-options (hash-ref run-options 'run_sterling #f)))
  ;; Only discover declarative layouts automatically. Executable scripts
  ;; still require an explicit path.
  (define viz-opt
    (or sv-opt
        (and (or (list? rs-opt)
                 (and (string? rs-opt) (not (member rs-opt '("on" "off" "serve" "headless")))))
             rs-opt)
        (and (equal? (path-get-extension filepath) #".frg")
             (file-exists? filepath)
             (let ([layout (path-replace-extension filepath #".cnd")])
               (and (file-exists? layout) (path->string layout))))))
  (define (single-path-to-xml p)
    (cond [(and (string? p) (file-exists? p))
           ; the forge expander makes this an absolute path (see OptionDecl)
           (define vis-text (file->string p))
           (cond [(or (equal? (path-get-extension p) #".js")
                      (equal? (path-get-extension p) #".ts"))
                  (format " <visualizer script=\"~a\" />" (clean vis-text))]
                 [(equal? (path-get-extension p) #".cnd")
                  (format " <visualizer cnd=\"~a\" />" (clean vis-text))]
                 [else
                  (printf "A visualizer filename must end in either .js, .ts, or .cnd. Ignoring: ~a~n" p)
                  ""])]
          [(string? p)
           ; provided a path string, but there is no such file; show a warning but continue to load Sterling
           (printf "A visualizer file (option sterling_viz / run_sterling) could not be found. Ignoring: ~a~n" p)
           ""]
          [else
           ""]))
  (define (load-layout path)
    (with-handlers ([exn:fail:filesystem?
                     (lambda (e) (eprintf "Ignoring visualizer ~a (~a)~n" path (exn-message e)) "")])
      (single-path-to-xml path)))
  (cond
    [(not run-options) ""]
    [(string? viz-opt) (load-layout viz-opt)]
    [(list? viz-opt) (apply string-append (map load-layout viz-opt))]
    [else ""]))

(define (clean ele)
  (cond
    [(string? ele)
     (for/fold ([text ele]) ([c '("&" "\"" ">" "<" "\n" "\r" "\t")]
                             [entity '("&amp;" "&quot;" "&gt;" "&lt;" "&#xA;" "&#xD;" "&#x9;")])
       (string-replace text c entity))]
    [(node? ele) (clean (deparse ele))]
    [else ele]))

(define (agg-lines lines)
  (if (empty? lines)
      ""
      (string-append (first lines) "\r\n" (agg-lines (rest lines)))))
                 

; A Skolem relation may have arity >1, depending on settings and formula.
; When sending to Sterling, we need to declare a type of appropriate arity
(define (build-skolem-rel-for key value)
  (cond [(empty? value) 
         (rel '(univ) 'univ (symbol->string key))]
        [else 
         (rel (map (lambda (a) 'univ) (first value)) 'univ (symbol->string key))]))

(define (solution-to-XML-string soln relation-map name command filepath bitwidth forge-version
                                #:tuple-annotations [tuple-annotations (hash)]
                                #:run-options [run-options #f]
                                #:source [source (model-source (make-hash) filepath)]
                                #:visualizer [visualizer (sterling-viz-to-xml run-options filepath)])
  (define filename (clean (format "~a" filepath)))
  (define (source-xml)
    (define text (or source (format "// Couldn't open source file (~a). Is the file saved?" filepath)))
    (format "<source filename=\"~a\" content=\"~a\"></source>\n" filename (clean text)))
  (define data
    (cond
      [(Sat? soln) ; if satisfiable, can report relations
       (map (lambda (a-subinstance) 
              (for/hash ([(key value) a-subinstance])
                ; If no key, this is a relation that the engine has added by itself (likely a Skolem)
                (if (hash-has-key? relation-map (symbol->string key))
                    (values (hash-ref relation-map (symbol->string key)) value)
                    (values (build-skolem-rel-for key value) value))))
            (Sat-instances soln))]
       [(Unsat? soln)
        (Unsat-core soln)]
       [(Unknown? soln)
        '()]))

  ; The command string is long and elaborate, something like:
  ; (run temporary-name1 #:preds ((Block (Expr (Expr6 (Expr15 (QualName Counter)) . (Expr16 (QualName value))) (CompareOp =) (Expr7 (Const (Number 0)))) (Expr always (Expr5 (Expr6 (Expr15 (QualName Counter)) . (Expr16 (Expr16 (QualName value)) ')) (CompareOp =) (Expr7 (Expr14 (QualName add)) [ (ExprList (Expr (Expr15 (QualName Counter)) . (Expr16 (QualName value))) (Expr (Const (Number 1)))) ]))))) #:scope ((Int 0 3)))
  ; For display, we only want to show the name of the run/test/etc.
  ; We used to do (substring str 9 (@- (string-length str) 1))), but this is brittle in case the first token varies from "(run"

  (define command-for-display (clean (second (string-split command))))

; <instance bitwidth="4" maxseq="3" mintrace="1" maxtrace="10"
  ; command="Run consistent for 3" filename="/Users/atdyer/research/alloy/electrum/Untitled 1.ele"
  ; tracelength="2" backloop="1">

  (define maybe-temporal-metadata
    (if (Sat? soln)
        (string-join 
         (map (lambda (md)
                (format "~a=\"~a\""
                        (first md)
                        (second md)))
              ;; Preserve Forge metadata and supply the Alloy trace length
              ;; used by XML consumers when navigating the loop.
              (let ([metadata (Sat-metadata soln)])
                (if (and (assq 'loop metadata) (not (assq 'tracelength metadata)))
                    (cons (list 'tracelength (length (Sat-instances soln))) metadata)
                    metadata)))
         " ")
        ""))
  
  (define prologue (string-append "<alloy builddate=\"" (date->string (current-date)) "\">\n"))
  (define (instance-prologue idx)
    ;(printf "instance-prologue: ~a~n" idx)
    (string-append 
     "<instance bitwidth=\"" (number->string bitwidth) "\" maxseq=\"-1\" command=\""
     command-for-display "\" filename=\"" filename
     
     "\" version=\"" forge-version "\" "
     maybe-temporal-metadata
     
     " >\n"
     (format #<<here-string-delimiter

<sig label="seq/Int" ID="0" parentID="1" builtin="yes">
</sig>

<sig label="Int" ID="1" parentID="2" builtin="yes">
~a
</sig>

<sig label="univ" ID="2" builtin="yes">
</sig>

<field label="no-field-guard" ID="3" parentID="2">
<types> <type ID="2"/><type ID="2"/> </types>
</field>
here-string-delimiter
             ; Only attempt to fill in a concrete value if one is included, and if we have an instance.
             (if (and idx (hash-has-key? (list-ref data idx) Int))
                 (sig-contents-to-XML-string (list-ref data idx) Int tuple-annotations)
                 ""))))
  ; Note in the above, univ is always ID=2
  (cond [(and (Unknown? soln))
         (string-append prologue (instance-prologue #f)
                        "\n<sig label=\"Unknown\" ID=\"4\" parentID=\"2\">\n"
                        "<atom label=\"Unknown\"/>"
                        "</sig>\n"
                        "\n</instance>\n"
                        (if data
                            (string-append "<source filename=\"Explanation\" content=\""
                                           (agg-lines
                                            (map clean data))
                                           "\"></source>\n") "")
                        "</alloy>")]
        [(and (Unsat? soln) (equal? (Unsat-kind soln) 'unsat))
         (string-append prologue (instance-prologue #f)
                        "\n<sig label=\"UNSAT\" ID=\"4\" parentID=\"2\">\n"
                        "<atom label=\"Unsatisfiable\"/>"
                        "</sig>\n"
                        "\n</instance>\n"
                        (source-xml)
                        "</alloy>")]

        ; ** Special display for "out of instances" vs. "unsat" **
        [(and (Unsat? soln) (equal? (Unsat-kind soln) 'no-more-instances))
         (string-append prologue (instance-prologue #f)
                        "\n<sig label=\"No more instances! Some equivalent instances may have been removed through symmetry breaking.\" ID=\"4\" parentID=\"2\">\n"
                        "<atom label=\"No more instances\"/>\n"
                        "</sig>\n"
                        "</instance>\n</alloy>")]

        ; ** Special display for "no counterexample" vs. "unsat"
        [(and (Unsat? soln) (equal? (Unsat-kind soln) 'no-counterexample))
          (string-append prologue (instance-prologue #f)
                        "\n<sig label=\"No counterexample found. Assertion may be valid.\" ID=\"4\" parentID=\"2\">\n"
                        "<atom label=\"No counterexample found\"/>\n"
                        "</sig>\n"
                        "</instance>\n</alloy>")]
        [else
         ; Sat!
         ; We have a LIST of instances in data
         (define epilogue (string-append
                           "\n"
                           (source-xml)
                           visualizer
                           "</alloy>"))         
         (define message
           (string-append
            prologue
            (apply string-append
                   (map (lambda (ihash idx)
                          (model-to-XML-string idx ihash filepath instance-prologue tuple-annotations))
                        data (build-list (length data) (lambda (i) i))))
            epilogue))
         
         message]))

(define (model-to-XML-string state-idx data filepath instance-prologue tuple-annotations)
  
  ; Do not include unary Skolem relations as sigs! Sterling expects these as <skolem> decls, not <sig> decls          
  ; Remember to use *Racket* not + and here

  ; Don't remove this. Even if we're using a bitwidth-defined Int set, it's unlikely to be large enough
  ; to cause issues if we include it in the XML. 
  ;(set! data (hash-remove data Int))
  ; Instead, it will be added via calling instance-prologue.
  
  
  (define sigs-unsorted (filter
                         (λ (key) (and (equal? (relation-arity key) 1)
                                        (not (equal? (relation-name key) "Int"))
                                        (not (string-prefix? (relation-name key) "$"))
                                        (not (string-prefix? (relation-name key) "__"))))
                         (hash-keys data)))
  
  (define skolems (filter (lambda (key) (string-prefix? (relation-name key) "$")) (hash-keys data)))
  
  (define childrenhash
    (make-hash (map
                (λ (parent)
                  (cons parent (filter
                                (λ (child) (equal? (relation-parent child) (relation-name parent)))
                                sigs-unsorted)))
                sigs-unsorted)))

  (define parentshash
    (make-hash (map
                (λ (child)
                  (cons child (filter
                               (λ (parent) (equal? (relation-parent child) (relation-name parent)))
                               sigs-unsorted)))
                sigs-unsorted)))

  ; We start with leaf children signatures (children in the alloy sense)
  ; So, all the signatures that are not extended by others.
  (define start (filter
                 (λ (parent)
                   (empty? (hash-ref childrenhash parent)))
                 (hash-keys childrenhash)))

  (for ([key start])
    (hash-remove! childrenhash key))

  ; Sort with children first, then reverse later.
  (define sigs-r '())

  (let loop ()
    (unless (empty? start)
      (define parent (first start))
      (set! start (rest start))
      (set! sigs-r (append sigs-r (list parent)))
      ; This gets confusing. In a graph theory sense, the children of a node is everything the node points to.
      ; But in our case, the node points to the things it inherits from. So it points to its sig parents.
      (define graph-children (filter
                              (λ (p2)
                                (member parent (hash-ref childrenhash p2)))
                              (hash-keys childrenhash)))
      (for ([child graph-children])
        (hash-update! childrenhash child (λ (lst) (remove parent lst)))
        (when (empty? (hash-ref childrenhash child))
          (hash-remove! childrenhash child)
          (set! start (cons child start))))
      (loop)))

  (unless (hash-empty? childrenhash)
    (error "CYCLE IN INPUT SIGS"))         
         
  (define atom-tuples (mutable-set))
  (define cleaned-model (make-hash (map (λ (x)
                                          (begin0
                                            (cons x (set-subtract (hash-ref data x) (set->list atom-tuples)))
                                            (set-union! atom-tuples (list->mutable-set (hash-ref data x)))))
                                        sigs-r)))
         
  (define sigs (reverse sigs-r))                  

  ; RACKET "or"
  (define fields (filter-not
                  (λ (key) (or (equal? (relation-arity key) 1)
                                ; Skolem relations (which may have arity >1)
                                (string-prefix? (relation-name key) "$")
                                ; Helper relations added internally
                                (string-prefix? (relation-name key) "__")))
                  (hash-keys data)))  

  (define sigs# (length sigs))

  (define ID-hash (make-hash))
  (hash-set! ID-hash "univ" 2)
  (hash-set! ID-hash "Int" 1)
  (hash-set! ID-hash "seq/Int" 0)
  (hash-set! ID-hash "String" 3)

  (define sig-strings (apply string-append (map
                                            (λ (sig id)
                                              (hash-set! ID-hash (relation-name sig) id)
                                              (sig-to-XML-string cleaned-model sig id ID-hash tuple-annotations))
                                            sigs
                                            (range 4 (@+ 4 sigs#)))))

  
  (define field-strings (apply string-append (map
                                              (λ (field id)
                                                (field-to-XML-string data field id ID-hash tuple-annotations))
                                              fields
                                              (range (@+ 4 sigs#) (@+ 4 sigs# (length fields))))))

  ; Remember to use "data", not "cleaned-model" -- the cleaned model won't have tuples for Skolem relations
  (define skolem-strings (apply string-append (map
                                               (lambda (skolem id) (skolem-to-XML-string data skolem id ID-hash tuple-annotations))
                                               skolems
                                               (range (@+ 4 sigs# (length fields)) (@+ 4 sigs# (length fields) (length skolems))))))
         
  (define epilogue  "\n</instance>\n")
                                           
  (define result (string-append (instance-prologue state-idx)
                                "\n\n"
                                sig-strings
                                field-strings
                                ; Include these only when question about type of Skolem rels in Sterling is resolved.
                                ; including this beforehand will cause Sterling to error on any instance with a Skolem relation.
                                ;   Re-adding because everything has type univ for the moment TN 2/3/21
                                skolem-strings
                                epilogue))         
  result)
