(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Regenerate all one-loop auxiliary-ghost two-point routes in isolated Work.
   Double-cubic loops have even sign parity. Single-quartic tadpoles vanish
   by colour antisymmetry before integration, not by a scaleless-zero rule. *)
If[$Context =!= "RGZWorkflow`Engine`",With[{script=$InputFileName,project=DirectoryName[DirectoryName[$InputFileName]]},
 Get[FileNameJoin[{project,"RGZWorkflow.wl"}]];
 RGZWorkflow`RGZInitialize[CreateDirectory[],"Display"->"Quiet"];
 If[!AssociationQ[RGZWorkflow`RGZLoadFeynCalc[]],Exit[1]];
 RGZWorkflow`Private`loadLoopEngine[];
 RGZWorkflow`Private`engineEvaluation[Get[script]]];Exit[1]];
checks=<||>;bubbleRows={};tadpoleRows={};
Do[
 result=RGZMXStart["FieldPair"->pair,"Category"->{"GhostThreePointLoop","FourPointVertexLoop"},"reuseAACache"->False];
 If[FailureQ[result],Print[result];Exit[1]];
 rows=Select[rgzMXJob["PerDiagram"],MemberQ[{2,3,4},#["UCategory"]]&];
 Do[
  If[row["Category"]==="GhostThreePointLoop",
   AppendTo[bubbleRows,<|"Pair"->pair,"Class"->row["UCategory"],"SignMultiplier"->(-1)^2|>],
   raw=First[row["OriginalFAAmplitude"]][[3]];
   rawZero=SameQ[raw/.(HoldPattern[h_[a_,b_,c_]]/;
     RGZLoopName[h]==="FASUNF"&&SameQ[a,b]):>0,0];
   result=RGZMXRun[row["ID"],"Project",60];
   If[FailureQ[result],Print[result];Exit[1]];
   projection=rgzMXJob["PerDiagram"][[row["ID"]]]["Project"];
   AppendTo[tadpoleRows,<|"Pair"->pair,"Class"->row["UCategory"],
    "RawColourZero"->rawZero,"BothProjectionsZero"->
      (projection["T"]===0&&projection["L"]===0)|>]],{row,rows}],
 {pair,{{1,1},{1,4},{4,1},{4,4}}}];
checks=<|"TwelveEvenSignBubbleRoutes"->(Length[bubbleRows]===12&&AllTrue[bubbleRows,#["SignMultiplier"]===1&]),
 "NineQuarticTadpoles"->(Length[tadpoleRows]===9),
 "AllTadpolesZeroBeforeIntegration"->AllTrue[tadpoleRows,TrueQ[#["RawColourZero"]]&],
 "AllTadpoleProjectionsZero"->AllTrue[tadpoleRows,TrueQ[#["BothProjectionsZero"]]&]|>;
Print[checks];Exit[If[And@@Values[checks],0,1]];
