(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = AdventOfCode[2026, 3];


(* ::Section:: *)
(*Part i*)


grid = Characters /@ StringSplit[input, "\n"];
pos = Position[grid, "#"];


(* ::Text:: *)
(*We form a graph with trees determining which rows connect to which columns:*)


g = Graph[UndirectedEdge[r[#2], c[#1]] & @@@ pos];


(* ::Text:: *)
(*We find 4-cycles in this graph:*)


cycles = FindCycle[g, {4}, All];


(* ::Text:: *)
(*Select valid squares and count them:*)


squareQ[cycle_] :=
	Module[
		{v = Union @@ List @@@ cycle},
		
		Abs[Subtract @@ Cases[v, c[x_] :> x]] == Abs[Subtract @@ Cases[v, r[y_] :> y]]]


Length @ Select[cycles, squareQ]


AdventOfCode[2026, 3, 1, %]


(* ::Section:: *)
(*Part ii*)


(* ::Text:: *)
(*Given up.*)
