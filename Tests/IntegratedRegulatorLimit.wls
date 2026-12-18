(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Local mathematical and evaluation tests; no author Work or full-amplitude claim. *)
root=DirectoryName[DirectoryName[$InputFileName]];
Get[FileNameJoin[{root,"RGZWorkflow.wl"}]];
project=CreateDirectory[];CreateDirectory[FileNameJoin[{project,"Work"}]];
RGZWorkflow`RGZInitialize[FileNameJoin[{project,"Work"}],"Display"->"Compact"];
r=RGZWorkflow`RGZLoadFeynCalc[];If[FailureQ[r],Print[r];Exit[1]];
Get[FileNameJoin[{root,"Tools","IntegratedRegulatorLimit.wl"}]];
output=FileNameJoin[{project,"Work","Results","IntegratedLimit"}];CreateDirectory[output];
CreateDirectory[FileNameJoin[{project,"Work","Cache","FiniteMProbe"}]];
checks=<||>;rec[name_,v_]:=(AssociateTo[checks,name->TrueQ[v]];Print[name," ",TrueQ[v]]);
r=rgzRevisionLongitudinalResidue[output];p=Get[FileNameJoin[{output,"LongitudinalResidueOrder.wl"}]];
rec["IndependentConjugateQuotientAndLaurent",AllTrue[Values[p["Checks"]],TrueQ]];
r=rgzRevisionScalelessReadWrite[project];
rec["ScalelessReadConventionDistinguished",TrueQ[r["DisabledReadBecomesZero"]]&&TrueQ[r["EnabledReadRetainsScalelessMaster"]]];
Put[<|"SymbolicJobFile"->"selected-symbolic-job.wxf","NAVDirectory"->"selected-native-NAV"|>,FileNameJoin[{project,"Work","Results","IntegratedLimitInputs.wl"}]];
rec["ExplicitSymbolicJobSelection",rgzRevisionInput[project,"SymbolicJobFile"]==="selected-symbolic-job.wxf"];
rec["ExplicitNAVSelection",rgzRevisionInput[project,"NAVDirectory"]==="selected-native-NAV"];
success=FileNameJoin[{output,"AVGeneralAlphaFiniteMWard.wl"}];Put[<|"HistoricalTestMarker"->1|>,success];before=FileHash[success,"SHA256"];
Internal`InheritedBlock[{RGZWorkflow`Private`loadQuarkEngine},Clear[RGZWorkflow`Private`loadQuarkEngine];RGZWorkflow`Private`loadQuarkEngine[]:=Failure["InjectedMissingEngine",<||>];r=rgzRevisionAVWard[project]];
last=Get[FileNameJoin[{output,"AVWardLastRun.wl"}]];
rec["LoaderFailurePropagates",MatchQ[r,Failure["InjectedMissingEngine",_Association]]];
rec["LatestAttemptStopped",last["Status"]==="Stopped"];
rec["HistoricalEvidenceNotOverwrittenOnFailure",before===FileHash[success,"SHA256"]];
rec["NoCertificateMutation",!AssociationQ[RGZWorkflow`RGZResult["QQCertification"]]];
Print[checks];Exit[If[AllTrue[Values[checks],TrueQ],0,1]];
