(* ::Package:: *)

input=StringSplit[Import[NotebookDirectory[]<>"\\input.txt"],"\n"];
rules=ToExpression[StringSplit[#,"|"]]&/@Select[input,StringLength@#===5&];
updates=ToExpression[StringSplit[#,","]&/@Select[input,StringLength@#>5&]];
