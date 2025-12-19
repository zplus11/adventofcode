(* ::Package:: *)

discmap=ToExpression@Characters@"2333133121414131402"
image=Flatten[Table[{ConstantArray[discmap[[k]],discmap[[k]]],ConstantArray[Null,discmap[[k+1]]]},{k,1,Length[discmap]-1,2}],2]
indices=Flatten@Position[image,Null]



Count[{1,2,3,"a"},_Integer]


Max[2,3]
