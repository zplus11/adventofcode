(* ::Package:: *)

input = Partition[StringSplit[Import[NotebookDirectory[] <> "input.txt"],
	{",", "-"}], 2, 2] // ToExpression


tocheck = Select[Flatten[Range@@@input], EvenQ @ IntegerLength[#] &];


validQ[n_] := With[{s = IntegerString[n], l = IntegerLength[n]}, StringTake[s, l/2] === StringDrop[s, l/2]]


a1 = Select[tocheck, validQ] // Total


valid2Q[n_] := With[{s = IntegerString[n], l = IntegerLength[n]},
	AnyTrue[
		Most@Divisors[l],
		Function[d, s === StringRepeat[StringTake[s, d], l/d]]
		]]
a2 = Select[Flatten[Range@@@input], valid2Q] // Total
