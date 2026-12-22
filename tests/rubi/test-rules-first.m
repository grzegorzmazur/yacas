(* A rule loaded lazily by tests/rubirules.yts, not one of Rubi's: it
   comes first in the order *)
RubiRule[1, "first", Int[Pattern[c, Blank[]], Pattern[x, Blank[Symbol]]], Condition[first[c], FreeQ[c, x]]]
