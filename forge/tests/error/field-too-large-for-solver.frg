#lang forge
option run_sterling off
option verbose 0

sig Queen {}
one sig Board { queens: set Int -> Int -> Queen }

test expect { tooLarge: { some queens } for 4 Queen, 8 Int is sat }
