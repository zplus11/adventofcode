(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = {r} ~ Join ~ ToExpression @ Characters[AdventOfCode[2026, 2]];


(* ::Section:: *)
(*Part i*)


G = Graph[{r -> o, o -> y, y -> g, g -> b, b -> v, v -> r}];


dist[e1_, e1_] := 6
dist[e1_, e2_] := dist[e1, e2] = Length[FindShortestPath[G, e1, e2]] - 1


dist @@@ Partition[input, 2, 1] // Total


AdventOfCode[2026, 2, 1, 3743]


(* ::Section:: *)
(*Part ii*)


ord = {o, y, g, b, v, r}


dist @@@ Partition[
	SortBy[input, - FirstPosition[ord, #][[1]] &],
		2, 1] // Total


AdventOfCode[2026, 2, 2, 6241]
