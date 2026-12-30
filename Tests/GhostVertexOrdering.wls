(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* All distinct external orders of the 13 native ghost interaction rules.
   Independent class-tensor validation is in GhostVertexRules.wls. *)
If[$Context =!= "RGZWorkflow`Engine`",With[{script=$InputFileName,project=DirectoryName[DirectoryName[$InputFileName]]},
 Get[FileNameJoin[{project,"RGZWorkflow.wl"}]];
 RGZWorkflow`RGZInitialize[CreateDirectory[],"Display"->"Quiet"];
 Export[FileNameJoin[{RGZWorkflow`Private`dataDirectory[],"RGZ_all_raw.wxf"}],
  Get[FileNameJoin[{project,"Tests","fixtures","GhostVertices.wl"}]],"WXF"];
 If[!AssociationQ[RGZWorkflow`RGZLoadFeynCalc[]],Exit[1]];
 RGZWorkflow`Private`engineGet["Tree/VertexRules.wl",False];
 RGZWorkflow`Private`engineEvaluation[Get[script]]];Exit[1]];
checks=<||>;
vertexRows=rgzCheckOne/@rgzIDs;
AssociateTo[checks,"All13OrderedTreesMatch"->(Length[vertexRows]===13&&AllTrue[vertexRows,#["FA-FR"]===0&])];
AssociateTo[checks,"NoMultiplePairNormalization"->
 (rgzVertexAmplitudeNormalize[test,{"cbar","c","cbar","c"}]===test&&
  rgzVertexAmplitudeNormalize[test,{"etabar","eta","ωbar","ω"}]===test&&
  rgzVertexAmplitudeNormalize[test,{"etabar","eta","Q1bar","Q1"}]===test)];
RGZWorkflow`Private`engineGet["Tree/LegOrdering.wl",False];
rgzOrderResults={};orderPermutations=<||>;
Do[names=rgzFieldName/@rgzRaw[[id,1,All,1]];
 perms=DeleteDuplicatesBy[Permutations[Range[Length[names]]],names[[#]]&];
 AssociateTo[orderPermutations,id->perms];
 Do[AppendTo[rgzOrderResults,rgzOrderOne[id,names[[perm]]]],{perm,perms}];
 Print["Generated ghost orders: vertex ",id," / ",Length[rgzIDs]],{id,rgzIDs}];
RGZWorkflow`Private`engineGet["Tree/Permutations.wl",False];
comparisons=Flatten[Table[rgzPermCompare[id,#]&/@orderPermutations[id],{id,rgzIDs}],1];
AssociateTo[checks,"All150DistinctOrdersMatch"->
 (Length[comparisons]===150&&AllTrue[comparisons,#["Status"]==="Passed"&])];
Print[checks];
If[!And@@Values[checks],Print[KeyTake[#,{"ID","ExternalLegs","Status","FA-FR"}]&/@
 Select[comparisons,#["Status"]=!="Passed"&]]];
Exit[If[And@@Values[checks],0,1]];
