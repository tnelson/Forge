#lang forge/temporal

option run_sterling off
option verbose 0

-- `univ` and `iden` are derived from sigs. Without a var sig, they never change.
sig Person {}
one sig Family { var parent: one Person }

test expect {
    error_univ_without_var_sig: {some univ'} is forge_error "can never change over time: univ"
    error_iden_without_var_sig: {some iden'} is forge_error "can never change over time: iden"
}
