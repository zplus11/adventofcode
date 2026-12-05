(* ::Package:: *)

Get[NotebookDirectory[] <> "../AdventOfCode.wl"]


(* ::Section:: *)
(*Input*)


input = Characters /@ StringSplit[AdventOfCode[2026, 4]];


(* ::Section:: *)
(*Part i*)


(* barcode = {r, g, 0, 0, g};
rules = {{a__, a__} :> a, {(a__ | 0 ..), (b__ | 0 ..), (a__ | 0 ..), (c___ | 0 ...)}
	:>Sequence[a, b]}; (* ?? *)
FixedPoint[SequenceReplace[#, rules] &, barcode] *) (* formalised below *)


(* ::Text:: *)
(*For a barcode P = {a1, a2, ..., an}, we consider the following patterns:*)


(* ::Item:: *)
(*P1 := {\[Sigma](x1), \[Sigma](x1), ..., \[Sigma](x1)} where \[Sigma](x) = (x_ | "?")*)


(* ::Item:: *)
(*P2 := {\[Sigma](x1), \[Sigma](x2), \[Sigma](x1), ...}*)


(* ::Item:: *)
(*P3 := {\[Sigma](x1), \[Sigma](x2), \[Sigma](x3), \[Sigma](x1), ...}*)


(* ::Text:: *)
(*and so on upto Pn, and test P against the patterns Pi's. Return the smallest i such that P matches Pi. We memoise the patterns:*)


pat[n_, i_] := pat[n, i] =
	Module[
		{vars = Table[Unique["x"], i]},
		
		Table["?" | Pattern[Evaluate @ vars[[Mod[k - 1, i] + 1]], Blank[]], {k, n}]]


min[barcode_List] :=
	SelectFirst[Range @ Length @ barcode,
		MatchQ[barcode, pat[Length @ barcode, #]] &]


min /@ input // Total


AdventOfCode[2026, 4, 1, %]


(* ::Section:: *)
(*Part ii*)


(* ::Text:: *)
(*Given up.*)
