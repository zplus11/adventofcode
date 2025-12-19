(* ::Package:: *)

input=Import[NotebookDirectory[]<>"\\input.txt"];
muls=StringCases[input,"mul("~~n1:NumberString~~","~~n2:NumberString~~")":>ToExpression[{n1,n2}]];
Print[Plus@@Times@@Transpose[muls]]; (*159833790*)
mulsdosdonts=StringCases[input,
{"mul("~~n1:NumberString~~","~~n2:NumberString~~")":>ToExpression[{n1,n2}],
"do()":>1,"don't()":>0}];
Module[{case2,consider},case2=0;consider=True;
For[i=1,i<=Length[mulsdosdonts],i++,
If[mulsdosdonts[[i]]===1,consider=True,
If[mulsdosdonts[[i]]===0,consider=False,
If[consider,case2+=Times@@mulsdosdonts[[i]]]]]];
Print@case2 (*89349241*)]



