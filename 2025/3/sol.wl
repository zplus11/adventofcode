(* ::Package:: *)

input = IntegerDigits /@ ToExpression@StringSplit[Import[NotebookDirectory[] <> "input.txt"], "\n"];


joltage[battery_] := With[{pos = Position[battery, Max@Most[battery]][[1]][[1]]},
	10 battery[[pos]] + Max@battery[[pos + 1;;]]
]


a1 = joltage /@ input // Total


joltage2[a_] := Module[{best = ConstantArray[-\[Infinity], 12]},
	Do[Do[
		best[[i]] = Max[best[[i]], 10 best[[i - 1]] + x],
		{i, 12, 2, -1}];
		best[[1]] = Max[best[[1]], x], {x, a}];
	best[[12]]]


a2 = joltage2 /@ input // Total
