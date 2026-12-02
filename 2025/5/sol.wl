(* ::Package:: *)

input = StringSplit[Import[NotebookDirectory[] <> "input.txt"], "\n\n"];


recipes = ToExpression[StringSplit[#, "-"] & /@ StringSplit[input[[1]], "\n"]];
ingredients = ToExpression[StringSplit[input[[2]], "\n"]];
freshQ[{a_, b_}, n_] := TrueQ[a <= n <= b]
freshQ[n_] := AnyTrue[recipes, freshQ[#, n] &]


Select[ingredients, freshQ] // Length


a2 = (#2-#1+1) & @@@
	List @@ (IntervalUnion @@ (Interval /@ recipes)) // Total
