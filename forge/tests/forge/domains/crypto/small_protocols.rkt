#lang forge/domains/crypto

; A one-event role
(defprotocol oneevent basic
  (defrole init
    (vars (n text))
    (trace (send n))))
