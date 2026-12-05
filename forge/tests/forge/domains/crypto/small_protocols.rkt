#lang forge/domains/crypto

; A one-event role
(defprotocol oneevent basic
  (defrole init
    (vars (n text))
    (trace (send n))))

; Both names are sent in clear text
(defprotocol hello basic
  (defrole init
    (vars (a b name) (n text))
    (trace (send (cat a b n))
           (recv (enc n (ltk a b)))))
  (defrole resp
    (vars (a b name) (n text))
    (trace (recv (cat a b n))
           (send (enc n (ltk a b))))))
