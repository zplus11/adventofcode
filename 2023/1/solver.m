(* ::Package:: *)

calibration=StringSplit[Import[NotebookDirectory[]<>"\\input.txt"],"\n"];
10#[[1]]+#[[-1]]&/@DeleteCases[Select[
DeleteCases[#,{}],IntegerQ]&/@ToExpression@Characters@calibration,{}]//Total


ClearAll@digits
digits=<|Flatten@Table[{ToString[i]->i,IntegerName[i]->i},{i,0,9}]|>;
10 digits[#[[1]]]+digits[#[[-1]]]&/@StringCases[calibration,Keys@digits]//Total
