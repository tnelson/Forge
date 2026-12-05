#lang forge/domains/crypto

; text cannot be an encryption key
(defprotocol noncekey basic
  (defrole init
    (vars (n s text))
    (trace (send n)
           (send (enc s n)))))
