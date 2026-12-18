#lang forge/temporal
open util/temporal
option run_sterling off

/* Confirm that r' with non-temporal r warnings blame the model, not any helper library. */

sig Person {}
one sig Family { parent: one Person }

test expect {
    repeat_prime_nonvar: { some repeat_prime[2, Family.parent] } is sat
}
