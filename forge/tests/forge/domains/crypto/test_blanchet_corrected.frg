#lang forge

/** Corrected Blanchet protocol (b inside the signature) */

open "blanchet_corrected.rkt"
option run_sterling off

pred scenario {
    exec_blanchet_corrected_init
    exec_blanchet_corrected_resp
    constrain_skeleton_blanchet_corrected_2
    wellformed
    no Attacker.(KeyPairs.ltks)
    blanchet_corrected_init.agent != Attacker
    blanchet_corrected_resp.agent != Attacker
    blanchet_corrected_init.blanchet_corrected_init_a in PublicKey
    blanchet_corrected_init.blanchet_corrected_init_b in PublicKey
    no KeyPairs.ltks.(blanchet_corrected_init.blanchet_corrected_init_s)
}

test expect {
    blanchet_corr_noattack: { scenario }
        for exactly 1 KeyPairs, exactly 4 Timeslot, 20 mesg, 9 Key, 6 akey, 3 PrivateKey, 3 PublicKey,
            3 skey, 3 name, 3 text, exactly 5 Ciphertext,
            exactly 1 blanchet_corrected_init, exactly 1 blanchet_corrected_resp, exactly 3 strand,
            6 Int
        for {next is linear}
        is unsat
}
