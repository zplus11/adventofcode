(* ::Package:: *)

input=StringSplit[Import[NotebookDirectory[]<>"input.txt"],"\n"];
equations=ToExpression@{#[[1]],StringSplit[#[[2]]," "]}&/@(StringSplit[#,":"]&/@input);
trueEqn[list_]:=MemberQ[Fold[Flatten[{#1+#2,#1 #2}]&,list[[2]]],list[[1]]]


list={1,2,3,4,5}
Table[ReplacePart[list,{i->list[[i+1]]+list[[i]]10^Ceiling@Log[10,list[[i+1]]]}]//DeleteCases[#,list[[i+1]]]&,{i,Length[list]-1}]


{a,b}={12,345}
b+a 10^Ceiling@Log[10,b]


trueEqn[


Or@@{True,False}


trueEqn[13,{3,2,4}]
