(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = Characters /@ StringSplit[AdventOfCode[2026, 5], " "];


(* ::Section:: *)
(*Part i*)


digit = _String?(StringMatchQ[#, DigitCharacter] &);
rule[{a : digit}] :=
	x |-> 10 x + ToExpression[a]
rule[{"*", a : digit}] :=
	x |-> x ToExpression[a]
rule[{"/", a : digit}] :=
	x |-> Floor[x / ToExpression[a]]
rule[{a : digit, "-", ">", b : digit}] :=
	x |-> FromDigits[IntegerDigits[x] /. {ToExpression[a] -> ToExpression[b]}]
rule[{"o", "c", "t"}] :=
	x |-> FromDigits[IntegerDigits[x, 8]]
rule[{"b", "k", "s", "p"}] :=
	x |-> Quotient[x, 10]


rules = rule[#[[2 ;; -2]]] & /@ input;


NestList[Flatten[Outer[#2[#1] &, #, rules]] &, {0}, 3] //
	Flatten // DeleteDuplicates // Total


AdventOfCode[2026, 5, 1, %]


(* ::Section:: *)
(*Part ii*)


bar[f_][x_] := If[f[x] > 9999, x, f[x]]


nrules = bar[#] & /@ rules;


gen[l_List] := Union[l, Flatten[Outer[#2[#1] &, l, nrules]]]


Total @ FixedPoint[gen, {0}]


AdventOfCode[2026, 5, 2, %]
