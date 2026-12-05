#lang forge/domains/crypto

; A role with no events should error.
(defprotocol empty basic
  (defrole init
    (vars (n text))
    (trace)))
