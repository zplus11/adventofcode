(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = StringSplit[StringSplit[AdventOfCode[2026, 11], "\n"], " "];


(* ::Section:: *)
(*Part i*)


acc = 2026;


instructions = input /. {
	{"acc", "=", "acc", sgn : ("+" | "-"), x_, rest___} :>
		"If[" <>
			If[
				{rest} === {},
					"True",
					StringRiffle[Rest[{rest}], " "]] <>
			", acc = acc " <> sgn <> " " <> x <> ", acc]",
	
	{"acc", "=", x_, sgn : ("+" | "-"), "acc", rest___} :>
		"If[" <>
			If[
				{rest} === {},
					"True",
					StringRiffle[Rest[{rest}], " "]] <>
			", acc = " <> x <> " " <> sgn <> " acc, acc]"};


steps = Evaluate /@ ToExpression /@ instructions;


steps // Last


AdventOfCode[2026, 11, 1, %]


(* ::Section:: *)
(*Part ii*)


(* ::Text:: *)
(*TB visited later.*)
