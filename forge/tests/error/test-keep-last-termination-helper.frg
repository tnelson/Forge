#lang forge
option run_sterling off
option test_keep last
option verbose 0

sig P {}
sig Q, R extends P {}

test expect { collected_failure: { some P } is unsat }
-- Raise an error instead of failing.
test expect { raises_error: { #Q = 9 } for 10 P, 9 Q, 9 R is sat }
