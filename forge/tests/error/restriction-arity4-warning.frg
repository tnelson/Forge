#lang forge

option run_sterling off

-- <: and :> work at arity 4, but we have a speed warning.
sig A { h: set A -> A -> A }
sig B extends A {}

test expect {
    domainArity4 : { (B <: h) = {w: B, x, y, z: A | w->x->y->z in h} } for 3 A is checked
    rangeArity4 : { (h :> B) = {w, x, y: A, z: B | w->x->y->z in h} } for 3 A is checked
}
