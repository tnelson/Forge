#lang forge/froglet
option run_sterling off
option verbose 0

-- Helper functions with no parameters, under Froglet's checks.

abstract sig Player { score: one Int }
one sig X, O extends Player {}
sig Node { next: lone Node, owner: one Player }
one sig Game { head: lone Node, turn: one Player }

fun xplayer: one Player { X }
fun cur: one Player { Game.turn }
fun hd: lone Node { Game.head }
fun allNodes: set Node { Node }
fun limit: one Int { 2 }
pred hasScore[p: Player] { p.score >= 0 }

test expect {
  field_of_sig:   { xplayer.score = 0 } is sat
  field_of_join:  { cur.score = 0 } is sat
  field_of_lone:  { some hd and hd.owner = X } is sat
  as_argument:    { hasScore[cur] } is sat
  in_set:         { some n: Node | n in allNodes } is sat
  some_set:       { some allNodes } is sat
  int_value:      { cur.score < limit } is sat
  reach:          { some n: Node | reachable[n, hd, next] } is sat
  empty_brackets: { xplayer[] = X and cur[].score = 0 } is sat
}
