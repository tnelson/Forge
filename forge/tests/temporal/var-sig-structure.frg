#lang forge/temporal

option run_sterling off
option verbose 0

/*
   Suite for `var sig`, combined with subsigs, one/lone/abstract, fields, and numeric scope. 
*/

-- ** var child of non-var parent ** --
sig Person {}
var sig Emp extends Person {}

test expect {
    -- TODO: inconsistency with Alloy (which doesn't allow var children of non-var sigs to vary)
    emp_can_change:          { not always (Emp' = Emp) } is sat

    emp_within_person:       { always (Emp in Person) } is checked
    -- For everything in the universe at every state union its successor
    -- We might want to write "always (Person' = Person)" but this is an error.
    person_cannot_change:    { always { all x: univ+univ' | (x in Person) iff (next_state (x in Person)) }} is checked
}

-- ** non-var children of a var parent ** --
var sig Room {}
sig Desk extends Room {}
one sig Lobby extends Room {}

test expect {
    desk_within_room:        { always (Desk in Room) } is checked
    lobby_within_room:       { always (Lobby in Room) } is checked
    room_can_change:         { not always (Room' = Room) } is sat
    univ_can_change:         { not always (univ' = univ) } is sat
    iden_can_change:         { not always (iden' = iden) } is sat
}

-- ** abstract sigs: abstract/var and abstract/non-var, all with children ** --
var abstract sig Vehicle {}
var sig Car, Bike extends Vehicle {}
var abstract sig Tool {}
sig Hammer, Saw extends Tool {}
abstract sig Fruit {}
var sig Apple, Pear extends Fruit {}

test expect {
    vehicle_is_children:     { always (Vehicle = Car + Bike) } is checked
    vehicle_can_change:      { not always (Vehicle' = Vehicle) } is sat
    -- a var abstract sig can't change if none of its children are var
    tool_cannot_change:      { not always (Tool' = Tool) } is unsat
    fruit_is_children:       { always (Fruit = Apple + Pear) } is checked
    apple_can_change:        { not always (Apple' = Apple) } is sat
}

-- ** var sigs with multiplicities ** -- 
var one sig Sun {}
var lone sig Moon {}

test expect {
    sun_always_one:          { always (one Sun) } is checked
    -- `var` has no effect on a one sig; Sun is static, so priming it is an error
    sun_prime_is_error:      { some Sun' } is forge_error "can never change over time"
    sun_cannot_change:       { always { all x: univ+univ' | (x in Sun) iff (next_state (x in Sun)) }} is checked
    moon_always_lone:        { always (lone Moon) } is checked
    moon_can_change:         { not always (Moon' = Moon) } is sat
}

-- ** fields of `var` sigs, numeric scopes on `var` sigs ** -- 
var sig Node { var next: set Node }
var sig Melon {}
sig Grape { mel: set Melon }

test expect {
    next_typed_each_state:   { always (next in Node -> Node) } is checked
    mel_typed_each_state:    { always (Grape.mel in Melon) } is checked
    -- As in Alloy, an exact scope on a var sig is an error
    exact_scope_is_error:    { some Node } for 4 but exactly 2 Node is forge_error "is variable thus its scope cannot be exact"
    -- Scopes bound the set of atoms used across all states, not the number used in each. 
    scope_bounds_all_states: { #Node = 2 and #(Node') = 2 and no (Node & Node') } for 4 but 2 Node is unsat
}

inst exactNode { Node = `N0 + `N1 }
inst upperNode { Node in `N0 + `N1 + `N2 }
inst countNode { #Node = 2 }
inst countCar  { #Car = 2 }
inst exactCar  { Vehicle = `V0 + `V1 + `V2  Car = `V0 + `V1 }

-- Car, Bike extend abstract Vehicle. This pred swaps a car for another. 
pred newcomer {
    (always no Bike) and (#Car = 2) and (#(Car') = 2) and (some (Car' - Car))
}

test expect {
    -- Vehicle = {C$0,C$1} -> {C$1,C$2} -> ...
    newcomer_3_vehicles:     { newcomer } for 4 but 3 Vehicle is sat
    newcomer_4_vehicles:     { newcomer } for 4 but 4 Vehicle is sat
    -- As in Alloy, a var sig that is not top-level cannot be given a scope (or inst bound)
    child_scope_is_error:    { newcomer } for 4 but 4 Vehicle, 2 Car, 2 Bike is forge_error "is not top-level thus cannot have scopes assigned"
    inst_count_child_is_error: { some Car } for countCar is forge_error "is not top-level thus cannot have scopes assigned"

    -- Var sigs with an exact binding fix that constant across all states. This is 
    -- consistent with exact scope behavior. Upper bounds do not fix constant across all states.
    inst_exact_fixes_node:   { not always (Node' = Node) } for exactNode is unsat
    inst_upper_lets_change:  { not always (Node' = Node) } for upperNode is sat
    inst_count_fixes_node:   { not always (Node' = Node) } for countNode is unsat
    inst_exact_fixes_child:  { not always (Car' = Car) } for exactCar is unsat
}

-- ** Derived Scopes ** --
var abstract sig Shape {}
sig Square extends Shape {}
var sig Blob extends Shape {}

/** Blob holds 3 different atoms over two states */
pred blobNewcomer {
    (#Square = 1) and (#Blob = 2) and (#(Blob') = 2) and (some (Blob' - Blob))
}

test expect {
    derived_none:            { blobNewcomer } for 4 but 4 Shape is sat
    -- Blob's scope is derived (4 Shape - 2 Square = 2) and counts atoms over the trace.
    derived_over_trace:      { blobNewcomer } for 4 but 4 Shape, 2 Square is unsat
    derived_larger_parent:   { blobNewcomer } for 4 but 5 Shape, 2 Square is sat
}
