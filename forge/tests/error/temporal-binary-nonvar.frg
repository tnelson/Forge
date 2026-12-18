#lang forge/temporal
option run_sterling off

/*
  A binary temporal operator whose right-hand side cannot change is equivalent to
  that right-hand side, so it warns whatever its left-hand side is.
*/

sig Node { next: lone Node }
one sig Counter { var count: one Int }
pred wellformed { no n: Node | n in n.^next }
pred zero { Counter.count = 0 }

test expect {
    until_nonvar:     { zero until wellformed } is sat
    releases_nonvar:  { zero releases wellformed } is sat
    since_nonvar:     { zero since wellformed } is sat
    triggered_nonvar: { zero triggered wellformed } is sat
    both_nonvar:      { (some Node) until wellformed } is sat
    nested_left:      { (eventually zero) until wellformed } is sat
    -- No warning: the right-hand side can change.
    left_nonvar:      { wellformed until zero } is sat
    left_nonvar_r:    { wellformed releases zero } is sat
}
