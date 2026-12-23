#lang forge/temporal
option run_sterling off
option min_tracelength 2
option max_tracelength 3

one sig A { var link: set A }
twoStates: run { no link next_state some link }
freeTrace: run {}
