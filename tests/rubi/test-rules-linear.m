(* A hand-written rule section for tests/rubirules.yts: eight of Rubi 4.17.3's
   rules in the engine's FullForm format (cyacas/libyacas/include/yacas/rubirules.h),
   numbered by their place in Rubi's load order. Log is the engine's Ln. *)

(* 1 Algebraic functions/1.1 Binomial products/1.1.1 Linear/1.1.1.1 (a+b x)^m.m *)

RubiRule[14, "1.1.1.1:109",
  Int[Times[Optional[Pattern[a, Blank[]]], Power[Pattern[x, Blank[]], -1]], Pattern[x, Blank[Symbol]]],
  Condition[Times[a, Ln[x]], FreeQ[a, x]]]

RubiRule[15, "1.1.1.1:115",
  Int[Times[Optional[Pattern[a, Blank[]]], Power[Pattern[x, Blank[]], Optional[Pattern[m, Blank[]]]]], Pattern[x, Blank[Symbol]]],
  Condition[Times[a, Power[x, Plus[m, 1]], Power[Plus[m, 1], -1]], And[FreeQ[List[a, m], x], NeQ[m, -1]]]]

RubiRule[16, "1.1.1.1:153",
  Int[Times[Optional[Pattern[c, Blank[]]], Power[Plus[Optional[Pattern[a, Blank[]]], Times[Optional[Pattern[b, Blank[]]], Pattern[x, Blank[]]]], -1]], Pattern[x, Blank[Symbol]]],
  Condition[Times[c, Ln[RemoveContent[Plus[a, Times[b, x]], x]], Power[b, -1]], FreeQ[List[a, b, c], x]]]

RubiRule[17, "1.1.1.1:159",
  Int[Times[Optional[Pattern[c, Blank[]]], Power[Plus[Optional[Pattern[a, Blank[]]], Times[Optional[Pattern[b, Blank[]]], Pattern[x, Blank[]]]], Optional[Pattern[m, Blank[]]]]], Pattern[x, Blank[Symbol]]],
  Condition[Times[c, Power[Plus[a, Times[b, x]], Plus[m, 1]], Power[Times[b, Plus[m, 1]], -1]], And[FreeQ[List[a, b, c, m], x], NeQ[m, -1]]]]

RubiRule[24, "1.1.1.1:201",
  Int[Pattern[a, Blank[]], Pattern[x, Blank[Symbol]]],
  Condition[Times[a, x], FreeQ[a, x]]]

RubiRule[25, "1.1.1.1:207",
  Int[Times[-1, Pattern[Fx, Blank[]]], Pattern[x, Blank[Symbol]]],
  Star[Identity[-1], Int[Fx, x]]]

RubiRule[27, "1.1.1.1:218",
  Int[Times[Pattern[a, Blank[]], Pattern[Fx, Blank[]]], Pattern[x, Blank[Symbol]]],
  Condition[Star[a, Int[Fx, x]], And[FreeQ[a, x], Not[MatchQ[Fx, Condition[Times[Pattern[b, Blank[]], Pattern[Gx, Blank[]]], FreeQ[b, x]]]]]]]

(* 1 Algebraic functions/1.4 Miscellaneous/1.4.1 Algebraic function simplification.m *)

RubiRule[2046, "1.4.1:78",
  Int[Pattern[u, Blank[]], Pattern[x, Blank[Symbol]]],
  Condition[IntSum[u, x], SumQ[u]]]
