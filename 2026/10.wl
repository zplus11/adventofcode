(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = AdventOfCode[2026, 10];


map = "#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################";


(* ::Section:: *)
(*Part i*)


commute[grid_] :=
	Module[
		{robots, shelters, paths, pos, edges,
		 g, cc, component, pairs},
		
		robots = Position[grid, "@"];
		shelters = Position[grid, "S"];
		paths = Position[grid, "."];
		pos = robots \[Union] shelters \[Union] paths;
		edges = UndirectedEdge @@@ Select[
			Tuples[pos, 2],
				ManhattanDistance[#[[1]], #[[2]]] == 1 &];
		g = Graph[pos, edges];
		cc = ConnectedComponents[g];
		
		component[p_] := SelectFirst[cc, MemberQ[#, p] &];
		pairs = Select[Tuples[{robots, shelters}],
			component[First[#]] === component[Last[#]] &];
		
		GraphDistance[g, ##] & @@@ pairs // Total]


grids = StringSplit[StringSplit[#, "\n"], ""] & /@
	StringSplit[input, "\n\n"];


Times @@ (commute /@ grids)


AdventOfCode[2026, 10, 1, %]


(* ::Section:: *)
(*Part ii*)


(* ::Text:: *)
(*Given up.*)
