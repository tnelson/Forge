#lang forge/temporal
option run_sterling off

/*
  prev_state is a special case since at time 0, prev_state F is false for any F. 
  Make sure that the warning is still produced for a non-temporal "init".
*/

one sig Counter {
    count: one Int
}
pred init { Counter.count = 0 }

test expect {
    prev_nonvar: { init and eventually prev_state init } is sat
}
