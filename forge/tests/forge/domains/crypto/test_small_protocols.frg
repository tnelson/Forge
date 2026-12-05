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

    -- Names are public, so a can name b
    honest_run_names_in_clear: {
        wellformed
        exec_hello_init
        exec_hello_resp
        hello_init.agent = hello_init.hello_init_a
        hello_resp.agent = hello_resp.hello_resp_b
        hello_init.hello_init_a != hello_init.hello_init_b
        no (hello_init.agent + hello_resp.agent) & Attacker
    } for exactly 4 Timeslot, exactly 1 KeyPairs, 3 name, 2 text, 3 skey, 0 akey, 3 Ciphertext, 12 mesg,
          exactly 1 hello_init, exactly 1 hello_resp, 0 oneevent_init, exactly 3 strand, 3 Int
      for {next is linear}
      is sat

    -- If only the agent a holds privk(a) and no role signs anything, no responder can receive a's signature
    -- This is regression test for attackers being able to self-justify knowledge by sending between 2 
    -- of their own strands. 
    no_forged_signature: {
        wellformed
        exec_sig_resp
        constrain_skeleton_sig_0
        some r: sig_resp | r.agent != Attacker and r.sig_resp_a != Attacker
                           and r.sig_resp_a = skeleton_sig_0.skeleton_sig_0_a
    } for exactly 4 Timeslot, exactly 1 KeyPairs, 3 name, 1 text, 0 skey, 6 akey, 3 PrivateKey, 3 PublicKey,
          1 Ciphertext, 12 mesg,
          exactly 2 sig_resp, 0 hello_init, 0 hello_resp, 0 oneevent_init, exactly 3 strand, 3 Int
      for {next is linear}
      is unsat
}
