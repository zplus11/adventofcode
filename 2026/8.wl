(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = StringSplit[AdventOfCode[2026, 8], {"\n", " "}];


{seed, start, length} = {ToExpression /@ Characters[input[[2]]], ToExpression @ input[[5]], ToExpression @ input[[8]]}


(* ::Section:: *)
(*Part i*)


f[state_, n_] :=
	state ~ Join ~ Reverse[Take[state, {n, 2 n - 1}]]


res = FoldWhile[f, seed, Range[10!],
	Length[#] < start + length - 1 &];


StringRiffle[ToString /@ res[[start ;; start + length - 1]], ""]


AdventOfCode[2026, 8, 1, %]


(* ::Section:: *)
(*Part ii*)


(* ::Text:: *)
(*TB visited later.*)
