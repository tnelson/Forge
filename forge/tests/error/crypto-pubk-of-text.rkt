#lang forge/domains/crypto

; n is text; (pubk n) has no value.
(defprotocol pubtext basic
  (defrole init
    (vars (n text))
    (trace (send (enc n (pubk n))))))
