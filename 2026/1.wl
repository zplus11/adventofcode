(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


AdventOfCode[2026, 1];
input = FromDigits /@ StringSplit[%, "\n"];


(* ::Section:: *)
(*Part i*)


Times @@ Keys @ TakeLargest[
	Counts[input], 3]


AdventOfCode[2026, 1, 1, %]


(* ::Section:: *)
(*Part ii*)


Times @@ Keys @ TakeSmallest[
	Counts[input], 3]


AdventOfCode[2026, 1, 2, %]
