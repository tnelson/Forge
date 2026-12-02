#lang forge

/*
  `one` over an expression with many possible tuples (here 65,536).
  Regression: this overflowed the solver's stack.
*/

option verbose 0
option run_sterling off

one sig Board { cells: set Int -> Int }

test expect {
    one_of_many: { one Board.cells } for 8 Int is sat
    none_of_many: { one Board.cells and no Board.cells } for 8 Int is unsat
}
