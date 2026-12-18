#lang forge
option run_sterling off
option verbose 0

-- Helper functions and predicates.

sig A { r: set A, nx: lone A, w: one Int }
abstract sig P { pr: set P }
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
pred linked[x: A, y: A] { x->y in r }

----------------------------------------------------------------------
-- The value is usable wherever the body would be
fun kr: set A->A { r }
fun knx: set A->A { nx }
fun three: one Int { 3 }
fun five: one Int { 5 }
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
inst boundCard    { #A = three }
inst boundAlias   { allA = `A0 + `A1 }
inst boundCardOf  { #allA = 2 }
inst boundBits    { A = `A0
                    w in A->Int
                    #Int = five }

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
-- The declared result type is checked
fun wrongType: one Q { A }
fun wrongArity: set A { A->A }
fun notExpr: set A { some A }

----------------------------------------------------------------------
-- The declared result type of a function with parameters. Inferred types are
-- upper bounds, so a body is rejected only when it cannot produce the declared type.
fun emptyOf[x: P]: set P { none }
fun diffOf[x: P]: set C2 { P - C1 }
fun starOf[x: P]: set P->P { *pr }
fun identityOf[x: P]: set P->P { iden & (P->P) }
fun onlyPOf[x: P]: set P { univ - Q - A - Int }
fun condAOf[x: P]: set C1 { (some Q) => none else C1 }
fun condBOf[x: P]: set C1 { (some Q) => C1 else none }
fun neverOf[x: P]: set C1 { C1 & C2 }
fun wideOf[x: P]: set C1 { P }
fun disjointOf[x: P]: set Q { x.pr }
fun wrongArityOf[x: P]: set P { x->x }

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
  inst_card:   { #A = 3 } for boundCard is checked
  inst_alias:  { #A = 2 } for boundAlias is checked
  inst_card_of: { #A = 2 } for boundCardOf is checked
  inst_bits:   { some a: A | a.w = 10 } for boundBits is sat
  scope_alias: { #A <= 2 } for 2 allA is checked

  types_ok:    { no empty and diff = C2 and star = *r and cond in C1 } is checked

  type_wrong:  { some wrongType } is forge_error "The output of function wrongType is of incorrect type"
  arity_wrong: { some wrongArity } is forge_error "The output of function wrongArity is of incorrect type"
  not_expr:    { some notExpr } is forge_error "The body of function notExpr must be an expression"
  args_given:  { some a: A | some first[a] } is forge_error "Tried to give arguments to a function, but it takes none: first"
  args_too_few:  { some a: A | linked[a] } is forge_error "Predicate linked takes 2 arguments \(x, y\), but was given 1"
  args_too_many: { some a: A | linked[a, a, a] } is forge_error "Predicate linked takes 2 arguments \(x, y\), but was given 3"
  args_fun_too_many: { some a: A | some withParam[a, a] } is forge_error "Function withParam takes 1 argument \(a\), but was given 2"

  param_types_ok: { all x: P | { no emptyOf[x]
                                 diffOf[x] = C2
                                 starOf[x] = *pr
                                 identityOf[x] in iden
                                 onlyPOf[x] = P
                                 condAOf[x] in C1
                                 condBOf[x] in C1
                                 no neverOf[x]
                                 wideOf[x] = P } } is checked
  param_type_wrong:  { some x: P | some disjointOf[x] } is forge_error "The output of function disjointOf is of incorrect type"
  param_arity_wrong: { some x: P | some wrongArityOf[x] } is forge_error "The output of function wrongArityOf is of incorrect type"

  recursion:   { some loopA } is forge_error "recursive helper function detected"
}
