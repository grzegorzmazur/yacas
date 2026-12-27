#!/usr/bin/env wolframscript
(* ::Package:: *)

(* The order in which Mathematica tries Rubi's integration rules (#424).

   Mathematica keeps a function's definitions in the order they were made,
   except that it puts a definition before earlier ones whose patterns it
   finds more general, so DownValues[Int] need not be in Rubi.m's load
   order, which the yacas engine follows. This script loads Rubi and prints,
   for each rule in the order Mathematica tries them, its index in load
   order (0 for the first Int definition Rubi.m loads), one per line. The
   indices are the converter's: `RubiRule[index + 1, ...]` in
   scripts/rubi.rep/rules/*.m. utils/rubi/downvalue_order.py reads the
   output.

   Usage, with the Wolfram Engine:

     wolframscript -file utils/rubi/dump_downvalues.wls [RUBI] > order.txt

   RUBI is a Rubi directory with Rubi.m in it, by default third_party/rubi.
   The Wolfram Engine is only needed to make order.txt: the script exports
   nothing but the order of Rubi's own (MIT) definitions. *)

root = If[Length[$ScriptCommandLine] > 1, $ScriptCommandLine[[2]],
  FileNameJoin[{DirectoryName[$InputFileName], "..", "..", "third_party", "rubi"}]];

(* the rules without ShowStep, as the converter reads them *)
Global`$LoadShowSteps = False;
Quiet[Get[FileNameJoin[{root, "Rubi.m"}]]];

(* the order the evaluator uses: Sort -> False, since DownValues sorts its
   output otherwise *)
tried = DownValues[Rubi`Int, Sort -> False];

(* each Int definition made on its own, in load order, as the rule
   Mathematica stores for it: the statement read held, Int replaced by a
   fresh symbol, the statement evaluated, the one DownValue taken *)
files = StringCases[Import[FileNameJoin[{root, "Rubi.m"}], "Text"],
  "LoadRules[FileNameJoin[{" ~~ names : Shortest[__] ~~ "}]]" :>
    FileNameJoin[Join[{root, "IntegrationRules"},
      StringCases[names, "\"" ~~ n : Except["\""] .. ~~ "\"" :> n]]] <> ".m"];

definesInt[h_Hold] := !FreeQ[h, HoldPattern[SetDelayed[Rubi`Int[___], _]]];

loaded = Block[{$Context = "Rubi`Private`", $ContextPath = {"Rubi`", "System`"}},
  Flatten[Map[
    Function[file,
      Map[
        Function[held,
          ClearAll[Rubi`Private`IntDump];
          ReleaseHold[held /. HoldPattern[Rubi`Int] -> Rubi`Private`IntDump];
          DownValues[Rubi`Private`IntDump, Sort -> False] /. HoldPattern[Rubi`Private`IntDump] -> Rubi`Int],
        Select[ReadList[file, Hold[Expression]], definesInt]]],
    files], 1]];

(* load indices of each stored rule; a definition made twice has two *)
index = GroupBy[Transpose[{loaded, Range[0, Length[loaded] - 1]}], First -> Last];
next = AssociationMap[1 &, Keys[index]];

(* the load index of each rule tried, in order; Rubi.m's own definitions of
   Int (definite integrals, lists, old flags) are no rule file's and are
   left out *)
found = 0;
Scan[
  Function[rule,
    If[KeyExistsQ[index, rule],
      Print[index[rule][[next[rule]]]];
      next[rule] += 1;
      found += 1]],
  tried];

If[found =!= Length[loaded],
  WriteString["stderr", "rules of the rule files: ", Length[loaded], ", found among DownValues[Int]: ", found, "\n"];
  Exit[1]];
