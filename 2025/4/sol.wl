(* ::Package:: *)

input = Partition[
	DeleteCases[Characters@Import[NotebookDirectory[] <> "input.txt"], "\n"],
	140, 140];


pos = Position[input, "@"];
validQ[{x_, y_}] := 
	Count[Flatten@input[[Max[1, x-1];;Min[140, x+1], Max[1, y-1];;Min[140, y+1]]],
	"@"] <= 4


a1 = Count[validQ /@ pos, True]


o = Length@pos;
rem = Select[pos, validQ];
While[rem != {},
	pos = Position[input, "@"];
	input = ReplacePart[input, Thread[rem -> "."]];
	rem = Select[pos, validQ];
]
a2 = o - Length@Position[input, "@"]
