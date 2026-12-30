(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Ordered model tensors versus a native action fixture. No FeynCalc,
   CreateFeynAmp or external-state sign normalization is used here. *)
root=DirectoryName[DirectoryName[$InputFileName]];
Block[{$Context="RGZGhostRead`",$ContextPath={"System`"}},
 Get[FileNameJoin[{root,"Models","RGZ_W2.6.gen"}]];
 Get[FileNameJoin[{root,"Models","RGZ_W2.6.mod"}]]];
raw=If[StringQ[Environment["RGZ_GHOST_RULE_WORK"]],
 Import[FileNameJoin[{Environment["RGZ_GHOST_RULE_WORK"],"Data","RGZ_all_raw.wxf"}],"WXF"],
 Get[FileNameJoin[{root,"Tests","fixtures","GhostVertices.wl"}]]];
name[x_Symbol]:=SymbolName[x];name[_]:="";
positive[x_]:=If[Head[x]===Times,-x,x];
fieldKind[x_]:=First[Cases[x,h_[___]/;MemberQ[{"U","V","S","F"},name[h]]:>name[h],{0,1}],""];
color[i_]:=Symbol["gl"<>ToString[i]];
spectator[i_]:=Symbol["gr"<>ToString[i]];
lorentz[i_]:=Symbol["mu"<>ToString[i]];
momentum[i_]:=Symbol["p"<>ToString[i]];
SetAttributes[{metric,scalar},Orderless];
vector[Times[c_?NumberQ,x_],l_]:=c vector[x,l];
f[a_,a_,_]:=0;f[a_,_,a_]:=0;f[_,a_,a_]:=0;
f[a_,b_,c_]/;!OrderedQ[{a,b,c}]:=Signature[{a,b,c}] f@@Sort[{a,b,c}];
canonical[x_]:=Expand[x /. {
 HoldPattern[h_[t_,e_[i_Integer]]]/;name[h]==="Index"&&name[e]==="Ext":>
   Switch[name[t],"Gluon",color[i],"Gribov",spectator[i],"Lorentz",lorentz[i]],
 HoldPattern[h_[t_,_]]/;name[h]==="Index"&&name[t]==="Gluon":>internalColor} /. {
 HoldPattern[h_[a_,b_,c_,d_]]/;name[h]==="FASUNF":>f[a,b,internalColor] f[c,d,internalColor],
 HoldPattern[h_[a_,b_,c_]]/;MemberQ[{"f","FASUNF"},name[h]]:>f[a,b,c],
 HoldPattern[h_[i_Integer,l_]]/;name[h]==="FV":>vector[momentum[i],l],
 HoldPattern[h_[i_Integer,j_Integer]]/;name[h]==="SP":>scalar[momentum[i],momentum[j]],
 HoldPattern[h_[a_,b_]]/;name[h]==="FAFourVector":>vector[a,b],
 HoldPattern[h_[a_,b_]]/;MemberQ[{"ME","FAMetricTensor"},name[h]]:>metric[a,b],
 HoldPattern[h_[a_,b_]]/;name[h]==="FAScalarProduct":>scalar[a,b],
 HoldPattern[h_[a_,b_]]/;name[h]==="IndexDelta":>delta[a,b],
 s_Symbol/;MemberQ[{"gs","FAGS"},name[s]]:>coupling}];
classes=Select[RGZGhostRead`M$CouplingMatrices,
 Length[First[#]]>=3 && MatchQ[First[First[#]],-RGZGhostRead`U[_,_List]] &&
 fieldKind[First[#][[2]]]==="U"&];
rows=Table[
 fields=List@@First[rule];n=Length[fields];cls=First[positive[fields[[1]]]];
 fieldNames=Join[{Switch[cls,1,"cbar",2,"ωbar",3,"ζbar",4,"etabar"],
   Switch[cls,1,"c",2,"ω",3,"ζ",4,"eta"]},
   (If[fieldKind[#]==="V","A","ξ"]&/@Drop[fields,2])];
 reference=Select[raw,(name /@ #[[1,All,1]])===fieldNames&];
 generic=Select[RGZGhostRead`M$GenericCouplings,
   (fieldKind /@ List@@First[#])===(fieldKind /@ fields)&];
 indices=Flatten[Table[With[{fi=positive[fields[[j]]]},
   Thread[fi[[2]]->If[Length[fi[[2]]]===2,{color[j],spectator[j]},{color[j]}]]],{j,n}],1];
 kinematics=Flatten[Table[{Symbol["RGZGhostRead`mom"<>ToString[j]]->momentum[j],
   Symbol["RGZGhostRead`li"<>ToString[j]]->lorentz[j]},{j,n}],1];
 If[Length[reference]=!=1||Length[generic]=!=1,
  <|"Fields"->fieldNames,"Matched"->False,"DifferenceZero"->False,"OldSignRejected"->False|>,
  tensor=canonical[(Last[rule][[All,1]].Last[First[generic]][[2]])/.indices/.kinematics];
  expected=canonical[reference[[1,2]]];
  <|"Fields"->fieldNames,"Matched"->True,"DifferenceZero"->SameQ[Expand[tensor-expected],0],
    "OldSignRejected"->If[cls===1,True,!SameQ[Expand[-tensor-expected],0]],
    "NonzeroReference"->!SameQ[expected,0],"Difference"->Expand[tensor-expected]|>],
 {rule,classes}];
Print[rows];
fixtureHeader=Import[FileNameJoin[{root,"Tests","fixtures","GhostVertices.wl"}],"Text"];
fixtureHash=StringCases[fixtureHeader,RegularExpression["(?<=Model \\.fr SHA256: )[0-9a-f]{64}"]];
checks=<|"NativeFixtureMatchesActionSource"->
 (fixtureHash==={IntegerString[FileHash[FileNameJoin[{root,"Models","RGZ_W2.6.fr"}],"SHA256"],16,64]}),
 "ThirteenOrderedVertices"->(Length[rows]===13),
 "EveryTensorMatchesAction"->AllTrue[rows,TrueQ[#["DifferenceZero"]]&],
 "OldAuxiliarySignsFail"->AllTrue[rows,TrueQ[#["OldSignRejected"]]&],
 "NoVacuousZeroReference"->AllTrue[rows,TrueQ[#["NonzeroReference"]]&]|>;
Print[checks];Exit[If[And@@Values[checks],0,1]];
