(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = StringSplit[AdventOfCode[2026, 7], "\n"];


(* ::Section:: *)
(*Part i*)


expr[e_] :=
	With[
		{s = ToExpression[e]},
		{Subscript[e, 1], Subscript[e, 2]}]
rule[s_?StringQ] :=
	With[
		{words = StringSplit[s, " "]},
		
		Which[
			StringContainsQ[s, "is between"],
				expr[words[[1]]] == (expr[words[[4]]] + expr[words[[6]]])/2,
			StringContainsQ[s, "is at"],
				expr[words[[1]]] == ToExpression[StringSplit[words[[4]], ","]],
			StringContainsQ[s, "from"],
				expr[words[[1]]] == expr[words[[-1]]] + ToExpression[StringSplit[words[[3]], ","]]]]


vars = DeleteDuplicates @ Cases[rule /@ input, _Subscript, Infinity];


sol = Solve[rule /@ input, vars];


Subscript["SHOVEL", #] /. sol[[1]] & /@ {1, 2}


(* ::Section:: *)
(*Part ii*)


Subscript["X", #] /. sol[[1]] & /@ {1, 2}
