#lang forge
option run_sterling off
option problem_type target
option solver CaDiCaL

sig Node { edges: set Node }

run {} for 2 Node minimize_int {#Node} far_noretarget
