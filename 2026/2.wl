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


AdventOfCode[2026, 2, 1, %]


(* ::Section:: *)
(*Part ii*)


dist @@@ Partition[SortBy[input, dist[#, r] &], 2, 1] // Total


AdventOfCode[2026, 2, 2, %]
