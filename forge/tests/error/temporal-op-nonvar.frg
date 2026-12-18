#lang forge/temporal
option run_sterling off

/*
  Confirm expected warnings for temporal operators enclosing non-temporal formulas.
*/

one sig Counter {
    count: one Int
}
pred init { Counter.count = 0 }
pred reachesOne { eventually {Counter.count = 1} }

test expect {
    eventually_nonvar: { init and reachesOne } for 3 Int is unsat
    eventually_nonvar_again: { reachesOne } for 3 Int is sat
    always_true: { always true } is sat
}
