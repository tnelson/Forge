#lang forge/temporal
option run_sterling off

/*
  `var` on a `one` sig has no effect, and Forge says so.
*/

var one sig Sun {}
sig Planet {}

test expect { sun_exists: { some Sun } is sat }
