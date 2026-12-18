#lang forge
/** Blanchet's protocol: the responder's secret leaks (nested encryption) */
open "blanchet.rkt"
option run_sterling off

pred scenario {
    exec_blanchet_init
    exec_blanchet_resp
    constrain_skeleton_blanchet_2
    wellformed
    no Attacker.(KeyPairs.ltks)
    blanchet_init.agent != Attacker
    blanchet_resp.agent != Attacker
    blanchet_init.blanchet_init_a in PublicKey
    blanchet_init.blanchet_init_b in PublicKey
    no KeyPairs.ltks.(blanchet_init.blanchet_init_s)
}

test expect {
    blanchet_attack: { scenario }
        for exactly 1 KeyPairs, exactly 4 Timeslot, 20 mesg, 9 Key, 6 akey, 3 PrivateKey, 3 PublicKey,
            3 skey, 3 name, 3 text, exactly 5 Ciphertext,
            exactly 1 blanchet_init, exactly 1 blanchet_resp, exactly 3 strand,
            6 Int
        for {next is linear}
        is sat
}
