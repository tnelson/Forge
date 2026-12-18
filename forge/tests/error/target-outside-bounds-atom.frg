#lang forge
option run_sterling off
option problem_type target

sig Node { edges: set Node }

run {} for { Node in `Node0 + `Node1 } target_pi { Node = `Node0 + `Node2  no edges }
