(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Pole bookkeeping regression. Synthetic residues test accounting, not physics. *)
root=DirectoryName[DirectoryName[$InputFileName]];
helper=FileNameJoin[{root,"Tools","IntegratedRegulatorLimit.wl"}];If[!FileExistsQ[helper],helper=FileNameJoin[{root,"Tools","PRDRevision.wl"}]];Get[helper];
out=CreateDirectory[];CreateDirectory[FileNameJoin[{out,"Classes"}]];
names={"MixedSelf","AV1","AV2","NAV1","NAV2","Box1","Box2","ExternalResidues"};
checks=<||>;rec[n_,v_]:=(AssociateTo[checks,n->TrueQ[v]];Print[n," ",TrueQ[v]]);
ref=<|"SourceFingerprint"->7,"SpinStructures"->{s1},"Expressions"-><|"RepresentedUVPole"->2/u,"ScalelessUVShift"->1/u,"RepresentedIRPole"->1/i,"ScalelessIRShift"->-1/i,"LocalUVPoleCounterterm"->-3/u|>|>;
Put[ref,FileNameJoin[{out,"RepresentativeOctetSpin1.wl"}]];
Do[f=FileNameJoin[{out,"Classes",n<>"-uv.wxf"}];Export[f,<|"SourceFingerprint"->7|>,"WXF"];Put[<|"Part"->n,"RepresentedUV"->If[n==="MixedSelf",3/u,0],"RepresentedIR"->0,"UVIRFile"->f|>,FileNameJoin[{out,"Classes",n<>"-poles.wl"}]],{n,names}];
Do[Put[<|"Part"->n,"BeforePVUV"->-1/(2u),"BeforePVIR"->1/(2i),"AfterMinusBeforeUV"->1/(2u),"AfterMinusBeforeIR"->-1/(2i),"UVChangeEqualsRawCoreTransfer"->True,"IRChangeEqualsRawCoreTransfer"->True|>,FileNameJoin[{out,"Classes",n<>"-pv-pole-trace.wl"}]],{n,{"NAV1","NAV2"}}];
f=FileNameJoin[{out,"ClassPoleTransfers.wl"}];Put[<|"Rows"->{},"Marker"->"keep"|>,f];before=Import[f,"Text"];
r=rgzRevisionResolvePoleDescriptions[out];rec["EmptyRowsRejected",MatchQ[r,Failure["RevisionPoleTableIncomplete",_]]];rec["RejectedInputNotOverwritten",before===Import[f,"Text"]];
r=rgzRevisionRebuildPoleTable[out];rec["EightClassRecordsReassembled",AssociationQ[r]&&r["Rows"]===8];
p=Get[f];Put[KeyDrop[p,"ProjectionPoleDifference"],f];r=rgzRevisionResolvePoleDescriptions[out];
rec["LegacyMissingDifferenceRecomputed",AssociationQ[r]&&TrueQ[r["ProjectionTransferTraced"]]];rec["ConsistentPoleAccountingPasses",And@@Values[r["Checks"]]];
p=Get[f];rec["DifferenceDerivedFromActualResidues",p["ProjectionPoleDifference"]["UV"]===1/u&&p["ProjectionPoleDifference"]["IR"]===-1/i];
rows=p["Rows"];rows[[1]]=Join[rows[[1]],<|"RepresentedUV"->4/u|>];AssociateTo[p,"Rows"->rows];Put[p,f];r=rgzRevisionResolvePoleDescriptions[out];rec["WrongResidueRemainsNonzero",r["Checks"]["LandauM0UVWithCountertermZero"]===False&&r["ProjectionTransferTraced"]===False];
cache=CreateDirectory[];ld=CreateDirectory[FileNameJoin[{cache,"qq-scaleless-ledger-test"}]];lf=FileNameJoin[{ld,"ledger.wxf"}];Export[lf,<|"SourceFingerprint"->7,"File"->lf|>,"WXF"];before=Import[f,"Text"];r=rgzRevisionPoleTables[cache,out];rec["ProducerRejectsMissingClassProjections",MatchQ[r,Failure["RevisionEightClassesRequired",_]]&&before===Import[f,"Text"]];
DeleteFile[FileNameJoin[{out,"Classes","AV1-poles.wl"}]];before=Import[f,"Text"];r=rgzRevisionRebuildPoleTable[out];rec["IncompleteClassInventoryNotWritten",FailureQ[r]&&before===Import[f,"Text"]];
Quit[If[And@@Values[checks],0,1]];
