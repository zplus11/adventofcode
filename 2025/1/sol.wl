(* ::Package:: *)

input = StringSplit[Import[NotebookDirectory[] <> "input.txt"], "\n"];
input = If[StringTake[#, 1] == "R", 1, -1] ToExpression@StringDrop[#, 1] & /@ input;


a1 = Cases[FoldList[Mod[#1 + #2, 100] &, 50, input], 0] // Length


(* i give up on part 2 *)
input2 = Replace[input, n_ :> Sign[n] Table[1, {Abs@n}], {1}] // Flatten;
a2 = Cases[FoldList[Mod[#1 + #2, 100] &, 50, input2], 0] // Length
