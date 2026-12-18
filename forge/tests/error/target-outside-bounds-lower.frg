#lang forge
option run_sterling off
option problem_type target

sig Node { edges: set Node }

run {} for exactly 3 Node target_pi { Node = `Node0  no edges }
