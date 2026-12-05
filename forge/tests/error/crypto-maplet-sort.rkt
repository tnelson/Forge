#lang forge/domains/crypto

; The skeleton maps the role's key to a text variable. 
(defprotocol mapsort basic
  (defrole init
    (vars (n text) (k skey))
    (trace (send (enc n k)))))

(defskeleton mapsort
  (vars (m text))
  (defstrand init 1 (k m)))
