#lang forge

/*
  Regression tests for the crypto domain on small protocols.
*/

open "small_protocols.rkt"

option run_sterling off

test expect {
    -- A single-event role can run. 
    one_event_role: {
        wellformed
        exec_oneevent_init
        oneevent_init.agent != Attacker
    } for exactly 1 Timeslot, exactly 1 KeyPairs, 2 name, 1 text, 0 Key, 0 Ciphertext, 3 mesg,
          exactly 1 oneevent_init, exactly 2 strand, 3 Int
      for {next is linear}
      is sat
}
