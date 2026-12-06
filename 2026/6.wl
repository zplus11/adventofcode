(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = StringSplit[AdventOfCode[2026, 6], "\n"];


(* ::Section:: *)
(*Part i*)


G = Graph[Flatten[Thread[Rule[First[#], Rest[#]]] & /@ ToExpression@StringSplit[input, {"-", ","}]]];


First @ GraphCenter[UndirectedGraph @ G]


AdventOfCode[2026, 6, 1, %]


(* ::Section:: *)
(*Part ii*)
