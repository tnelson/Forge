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

; a nonce signed by a
(defprotocol sig basic
  (defrole resp
    (vars (a name) (n text))
    (trace (recv (enc n (privk a)))
           (send n))))

(defskeleton sig
  (vars (a name) (n text))
  (defstrand resp 2 (a a) (n n))
  (non-orig (privk a)))

; `init` sends a challenge `n`, 
; `resp` returns (enc n k) with `k` shared by the strands 
(defprotocol chal basic
  (defrole init
    (vars (a b name) (n text))
    (trace (send n)
           (recv (enc n (ltk a b)))))
  (defrole resp
    (vars (a b name) (n text))
    (trace (recv n)
           (send (enc n (ltk a b))))))

(defskeleton chal
  (vars (a b name) (n text))
  (defstrand init 2 (a a) (b b) (n n))
  (non-orig (ltk a b))
  (uniq-orig n))

; no origination constraint; guessable 
(defprotocol guess basic
  (defrole init
    (vars (a name) (s text) (k skey))
    (trace (send (enc s k))
           (recv a))))

; self-shared long-term key 
(defprotocol selfkey basic
  (defrole init
    (vars (a name) (n text))
    (trace (send (enc n (ltk a a))))))

; `resp` receives `x` (which it doesn't use) before sending `n`; the skeleton's `resp` originates `n`
; **By itself**, this protocol would admit a valid run where init and resp `n` have different values.
(defprotocol fwdorig basic
  (defrole init
    (vars (n text))
    (trace (send n)))
  (defrole resp
    (vars (x mesg) (n text))
    (trace (recv x)
           (send n))))

(defskeleton fwdorig
  (vars (n text))
  (defstrand resp 2 (n n))
  (uniq-orig n))
