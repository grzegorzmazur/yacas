(* A rule loaded lazily by tests/rubirules.yts, not one of Rubi's *)
RubiRule[5000, "sin", Int[Sin[Pattern[x, Blank[]]], Pattern[x, Blank[Symbol]]], Times[-1, Cos[x]]]
