#lang forge/froglet
option run_sterling off

option verbose 0

sig Node {
    next: one Node,
    field: pfunc Node -> Node
}

one sig A, B extends Node {}

pred leftjoin {
    -- we can always use multiplicity on a _sig_ in Froglet, whether or not it's "one".
    some Node  
    some A
    
    some A.next
    some A.next.next.next
    some A.field[A]
    some a: Node| some a.next
    all a: Node | some a.field[a]
    all a: Node | some a.field[A]
}

fun theA: one Node { A }
fun afterA: one Node { A.next }
fun maybeNode: lone Node { A.field[B] }
fun allNodes: set Node { Node }
fun limit: one Int { 2 }
fun fieldOfA: pfunc Node -> Node { A.field }
fun nextOf[n: Node]: one Node { n.next }
fun same[n: Node]: one Node { n }
fun nodesOf[n: Node]: set Node { Node }
pred hasNext[n: Node] { some n.next }

pred helperjoin {
    some theA.next
    some afterA.next
    some maybeNode.next
    hasNext[afterA]
    some allNodes
    #{n: Node | some n.next} >= limit
    some n: Node | reachable[n, afterA, next]
    some theA[].next
    some fieldOfA[B].next

    some nextOf[A].next
    some same[B].next
    some n: Node | some same[n].next
    hasNext[nextOf[A]]
    some nodesOf[A]
    some n: Node | reachable[n, nextOf[A], next]
}

test expect {
  canRun: {leftjoin} is sat
  canRunHelpers: {helperjoin} is sat
}
