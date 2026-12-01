#lang forge

option run_sterling off
option verbose 0

-- <: and :> on relations that are not binary (perhaps add to binary cases in expressionOperators.frg)
sig A { f: set A -> A }
sig B extends A {}

test expect {
    domainArity1 : { (B <: A) = B } is checked
    rangeArity1 : { (A :> B) = B } is checked
    domainArity3 : { (B <: f) = {x: B, y, z: A | x->y->z in f} } is checked
    rangeArity3 : { (f :> B) = {x, y: A, z: B | x->y->z in f} } is checked
    domainArity3Sat : { some B <: f } is sat
}
