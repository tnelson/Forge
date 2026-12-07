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

    -- a->b with fresh n; attacker faithfully passes; b->a response.
    reflection_with_uniq_orig: {
        wellformed
        exec_chal_init
        exec_chal_resp
        constrain_skeleton_chal_1
        chal_init.agent = chal_init.chal_init_a
        chal_init.chal_init_b != chal_init.chal_init_a
        no (chal_init.chal_init_a + chal_init.chal_init_b) & Attacker
        chal_resp.agent = chal_init.agent
    } for exactly 4 Timeslot, exactly 1 KeyPairs, 3 name, 1 text, 3 skey, 0 akey, 1 Ciphertext, 8 mesg,
          exactly 1 chal_init, exactly 1 chal_resp, 0 sig_resp, 0 hello_init, 0 hello_resp, 0 oneevent_init,
          exactly 3 strand, 3 Int
      for {next is linear}
      is sat

    -- the attacker guesses k at the first timeslot and decrypts what it receives there
    guessed_key_at_first_timeslot: {
        wellformed
        exec_guess_init
        guess_init.agent != Attacker
        guess_init.guess_init_a = Attacker
        no KeyPairs.ltks.(guess_init.guess_init_k)
        guess_init.guess_init_s not in Attacker.generated_times.Timeslot
        guess_init.guess_init_s in Attacker.learned_times.Timeslot
    } for exactly 2 Timeslot, exactly 1 KeyPairs, 2 name, 1 text, 1 skey, 0 akey, 1 Ciphertext, 6 mesg,
          exactly 1 guess_init, 0 selfkey_init, 0 oneevent_init, 0 hello_init, 0 hello_resp, 0 sig_resp, 0 chal_init, 0 chal_resp, exactly 2 strand, 3 Int
      for {next is linear}
      is sat

    -- an agent knows the long-term key it shares with itself
    self_ltk_known: {
        wellformed
        exec_selfkey_init
        selfkey_init.agent = selfkey_init.selfkey_init_a
        selfkey_init.agent != Attacker
    } for exactly 1 Timeslot, exactly 1 KeyPairs, 2 name, 1 text, 1 skey, 0 akey, 1 Ciphertext, 6 mesg,
          exactly 1 selfkey_init, 0 guess_init, 0 oneevent_init, 0 hello_init, 0 hello_resp, 0 sig_resp, 0 chal_init, 0 chal_resp, exactly 2 strand, 3 Int
      for {next is linear}
      is sat

    -- a skeleton's uniq-orig value originates on the skeleton's strand. 
    -- check that such a strand cannot first receive the value.
    skeleton_uniq_orig_on_skeleton_strand: {
        wellformed
        exec_fwdorig_init
        exec_fwdorig_resp
        constrain_skeleton_fwdorig_2
        some r: fwdorig_resp | r.fwdorig_resp_n = skeleton_fwdorig_2.skeleton_fwdorig_2_n and r.fwdorig_resp_n in r.fwdorig_resp_x
    } for exactly 3 Timeslot, exactly 1 KeyPairs, 2 name, 2 text, 0 Key, 0 Ciphertext, 4 mesg,
          exactly 1 fwdorig_init, exactly 1 fwdorig_resp, 0 selfkey_init, 0 guess_init, 0 oneevent_init, 0 hello_init, 0 hello_resp,
          0 sig_resp, 0 chal_init, 0 chal_resp, exactly 3 strand, 3 Int
      for {next is linear}
      is unsat
}
