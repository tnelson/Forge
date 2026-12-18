#lang forge

option backend smtlibtor
option verbose 0

/*
  The constant formulas `true` and `false`.
*/

sig Person {}

test expect {
    constant_false: { false } is unsat
    constant_true: { true } is sat
    not_false: { not false } is sat
    not_true: { not true } is unsat
    false_in_conjunction: { some Person and false } is unsat
    false_in_disjunction: { some Person or false } is sat
    false_implies: { false implies no Person } is checked
}
