#lang forge
option run_sterling off

/*
  An error message that has to print an override (++) expression.
*/

sig A { f: set A }
sig B {}

test expect { override_in_message: { some B.(f ++ f) } is sat }
