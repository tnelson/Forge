#lang forge

option run_sterling off
option verbose 0

-- <: and :> on relations that are not binary (perhaps add to binary cases in expressionOperators.frg)
sig A { g: set A, f: set A -> A, w: set Int }
sig B extends A {}

test expect {
    domainArity1 : { (B <: A) = B } is checked
    rangeArity1 : { (A :> B) = B } is checked
    domainArity3 : { (B <: f) = {x: B, y, z: A | x->y->z in f} } is checked
    rangeArity3 : { (f :> B) = {x, y: A, z: B | x->y->z in f} } is checked
    domainArity3Sat : { some B <: f } is sat
    
    -- Follow Alloy in forcing the restricting side to be unary
    nonUnaryDomain : { some g <: f } is forge_error "<: requires a set"
    nonUnaryRange : { some f :> g } is forge_error ":> requires a set"

    -- Auto-coercion for integer operands; error for formula operands
    intOperand : { (w :> 1) = {a: A, i: Int | a->i in w and i = 1} } is checked
    formulaOperand : { some ((some A) <: g) } is forge_error "<: operator expected"
}
