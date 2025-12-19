(* ::Package:: *)

input = StringSplit[Import[NotebookDirectory[] <> "input.txt"], "\n"];
problems = ToExpression @ StringSplit[#] & /@ input[[;;-2]];
operations = StringSplit@input[[-1]];


map["+"] = Plus;
map["*"] = Times;


a1 = Table[
	map[operations[[i]]]@@problems[[All, i]],
	{i, Length@operations}
] // Total
