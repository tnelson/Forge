#lang forge
option run_sterling off
option verbose 0

-- Helper functions and predicates with no parameters.

sig A { r: set A, nx: lone A, w: one Int }
abstract sig P {}
sig C1, C2 extends P {}
sig Q {}

----------------------------------------------------------------------
-- Use above the definition
fun first: set A { second }
fun second: set A { A }
pred pfirst { psecond }
pred psecond { some A or no A }

----------------------------------------------------------------------
-- Empty brackets mean "no arguments", at the use and in the declaration
fun allA[]: set A { A }
pred triv[] { some A or no A }
fun withParam[a: A]: set A { a.r }

----------------------------------------------------------------------
-- The value is usable wherever the body would be
fun kr: set A->A { r }
fun knx: set A->A { nx }
fun three: one Int { 3 }
fun atoms: set A { `A0 + `A1 }
fun edges: set A->A { `A0->`A1 }

inst boundSig     { A = atoms }
inst boundField   { A = `A0 + `A1
                    r = edges }
inst boundUpper   { A = `A0 + `A1
                    r in atoms->atoms }
inst boundInt     { A = `A0 + `A1
                    w = A->three }
inst boundLinear  { knx is linear }

example exampleBound is { some A } for { A = atoms
                                         no r
                                         no nx
                                         w = A->0 }

----------------------------------------------------------------------
-- Bodies whose inferred type is wider than, or unrelated to, the declared one
fun empty: set P { none }
fun diff: set C2 { P - C1 }
fun star: set A->A { *r }
fun cond: set C1 { (some Q) => none else C1 }

----------------------------------------------------------------------
-- Mutual recursion is reported
fun loopA: set A { loopB }
fun loopB: set A { loopA }

test expect {
  order_fun:   { first = A } is checked
  order_pred:  { pfirst } is checked

  empty_use_fun:   { first[] = first and allA[] = A and allA = A } is checked
  empty_use_pred:  { (pfirst[] iff pfirst) and triv and triv[] } is checked
  empty_use_sig:   { A[] = A and r[][A] = A.r } is checked
  empty_after_args: { all a: A | withParam[a][] = a.r } is checked

  boxjoin:     { all a: A | kr[a] = a.r } is checked
  operators:   { ^kr = ^r and ~kr = ~r and kr.kr = r.r and first <: kr = r and #kr = #r } is checked
  reach:       { all a, b: A | reachable[a, b, kr] iff reachable[a, b, r] } is checked
  int_value:   { add[three, 1] = 4 and three > 2 } is checked

  inst_sig:    { #A = 2 } for boundSig is checked
  inst_field:  { #r = 1 } for boundField is checked
  inst_upper:  { r in A->A } for boundUpper is checked
  inst_int:    { all a: A | a.w = 3 } for boundInt is checked
  inst_linear: { some A } for boundLinear is sat

  types_ok:    { no empty and diff = C2 and star = *r and cond in C1 } is checked

  recursion:   { some loopA } is forge_error "recursive helper function detected"
}
