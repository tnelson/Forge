#lang racket/base

; The crypto expander must reject each of these protocols and skeletons. 

; Rackunit provides a helpful utility that we use here:
;   convert-compile-time-error: expansion-time syntax error -> exception for check-exn

(require (only-in rackunit check-exn)
         syntax/macro-testing
         forge/sigs
         forge/domains/crypto/expander)

(module+ test

  ; A role with no events should error.
  (check-exn #rx"a role's trace must have at least one event"
             (lambda ()
               (convert-compile-time-error
                (defprotocol empty basic
                  (defrole init
                    (vars (n text))
                    (trace))))))

  ; text cannot be an encryption key
  (check-exn #rx"variable n has sort text but is used as an encryption key in role init"
             (lambda ()
               (convert-compile-time-error
                (defprotocol noncekey basic
                  (defrole init
                    (vars (n s text))
                    (trace (send n)
                           (send (enc s n))))))))

  ; n is text; (pubk n) has no value.
  (check-exn #rx"variable n has sort text but \\(pubk n\\) needs a name variable, in role init"
             (lambda ()
               (convert-compile-time-error
                (defprotocol pubtext basic
                  (defrole init
                    (vars (n text))
                    (trace (send (enc n (pubk n)))))))))

  ; non-orig and uniq-orig only apply to variables and keys
  (check-exn #rx"non-orig and uniq-orig apply only to variables and keys"
             (lambda ()
               (convert-compile-time-error
                (defprotocol cmp basic
                  (defrole init
                    (vars (n text) (k skey))
                    (trace (send (enc n k)))
                    (non-orig (enc n k)))))))

  ; a role's uniq-orig value must originate on the role, and be a key
  (check-exn #rx"uniq-orig k in role init: the value must originate on the role"
             (lambda ()
               (convert-compile-time-error
                (defprotocol keyonly basic
                  (defrole init
                    (vars (k skey) (n text))
                    (trace (send (enc n k)))
                    (uniq-orig k))))))

  ; helper: skeleton tests below need the protocol's roles
  (defprotocol mapsort basic
    (defrole init
      (vars (n text) (k skey))
      (trace (send (enc n k)))))

  (defprotocol fwd basic
    (defrole resp
      (vars (n text))
      (trace (recv n) (send n))))

  ; The skeleton maps the role's key to a text variable.
  (check-exn #rx"role init's variable k has sort skey but is mapped to a term of sort text"
             (lambda ()
               (convert-compile-time-error
                (defskeleton mapsort
                  (vars (m text))
                  (defstrand init 1 (k m))))))

  ; a maplet value must be a variable or key, not a compound term
  (check-exn #rx"role resp's variable n is mapped to a compound term"
             (lambda ()
               (convert-compile-time-error
                (defskeleton fwd
                  (vars (m text) (k skey))
                  (defstrand resp 2 (n (enc m k)))))))

  ; a skeleton's uniq-orig value must originate on one of its strands
  (check-exn #rx"uniq-orig n in the skeleton for fwd: the value must originate"
             (lambda ()
               (convert-compile-time-error
                (defskeleton fwd
                  (vars (n text))
                  (defstrand resp 2 (n n))
                  (uniq-orig n))))))
