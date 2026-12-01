(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = AdventOfCode[2026, 1];


(* ::Section:: *)
(*Part i*)


RepeatedTiming[
	Times @@ Keys @ TakeLargest[
	Counts[FromDigits /@ StringSplit[input, "\n"]], 3]]


AdventOfCode[2026, 1, 1, 281965740]


RepeatedTiming[
	Times @@ Keys @ TakeSmallest[
	Counts[FromDigits /@ StringSplit[input, "\n"]], 3]]


AdventOfCode[2026, 1, 2, 143638748]
