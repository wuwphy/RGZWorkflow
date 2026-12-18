(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Integrated regulator limit for conventional Nf=2 QQ scattering.
   Inputs: explicit native job, NAV, UV/IR and MSbar files saved by Diagnostics.
   This optional tool does not change production certificate flags. *)
rgzRevisionInput[project_String,key_String] := Module[{p},
 p=Get[FileNameJoin[{project,"Work","Results","IntegratedLimitInputs.wl"}]];
 If[!AssociationQ[p]||!KeyExistsQ[p,key],Print[Failure["IntegratedLimitInputsRequired",<|"Key"->key,"Action"->"Save the input selection in Diagnostics section 7 before restarting."|>]];Abort[]];p[key]];

(* Text expressions retain explicit package contexts in a fresh kernel. *)
rgzRevisionPut[revisionValue_, revisionDestination_] := Block[{$ContextPath={"System`"}}, Put[revisionValue,revisionDestination]];
(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Revision calculations only. Existing Work directories are read-only inputs.
   The paper basis is C1=Cd, C8=(Cx-Cd/Nc)/2, hence F8=2 Fx.
   Keep D-dimensional coefficients until the UV/IR expansion. *)
ClearAll[rgzRevisionRow, rgzRevisionRepresentative, rgzRevisionClass];
rgzRevisionRow[p_Association] := SelectFirst[p["Rows"],
  #["ColorID"] === 2 && #["SpinID"] === 1 &, Missing["OctetSpin1"]];

rgzRevisionRepresentative[msFile_String, uvFile_String, output_String] := Module[
 {m=Import[msFile,"WXF"],u=Import[uvFile,"WXF"],f,mr,ur,fr,result,expressions,tex,checks},
 If[!AssociationQ[m]||!AssociationQ[u],Return[Failure["RevisionInputs",<||>]]];
 f=Import[u["FormFactorsFile"],"WXF"];
 If[m["InputSHA256"] =!= u["InputSHA256"] ||
    m["SourceFingerprint"] =!= u["SourceFingerprint"] ||
    f["InputSHA256"] =!= u["InputSHA256"] ||
    m["ColorBasis"] =!= u["ColorBasis"] || m["SpinStructures"] =!= u["SpinStructures"] ||
    f["ColorBasis"] =!= u["ColorBasis"] || f["SpinStructures"] =!= u["SpinStructures"],
   Return[Failure["RevisionSourceMismatch",<||>]]];
 If[m["Gauge"] =!= 0 || m["RegulatorMass"] =!= 0,
   Return[Failure["RevisionLandauM0ReferenceRequired",<||>]]];
 {mr,ur,fr}=rgzRevisionRow /@ {m,u,f};
 If[!AllTrue[{mr,ur,fr},AssociationQ],Return[Failure["RevisionRowMissing",<||>]]];
 expressions=<|"BareDdimensionalPVRow"->2 fr["FormFactor"],
  "RepresentedUVPole"->2 ur["UVPole"],"RepresentedIRPole"->2 ur["IRPole"],
  "ScalelessUVShift"->2 mr["ScalelessUVShift"],
  "ScalelessIRShift"->2 mr["ScalelessIRShift"],
  "LocalUVPoleCounterterm"->2 mr["LocalUVPoleCounterterm"],
  "RemainingUVPole"->2 mr["RemainingUVPole"],"RemainingIRPole"->2 mr["RemainingIRPole"],
  "FiniteIntegralPart"->2 mr["FiniteIntegralPart"],
  "DimensionalRationalPart"->2 mr["DimensionalRationalPart"],
  "FiniteFormFactor"->2 mr["FiniteFormFactor"]|>;
 expressions=Join[expressions,<|
  "RepresentedUVSinglePoleCoefficient"->Coefficient[Expand[2 ur["UVPole"]],FeynCalc`EpsilonUV,-1],
  "RepresentedIRSinglePoleCoefficient"->Coefficient[Expand[2 ur["IRPole"]],FeynCalc`EpsilonIR,-1],
  "RepresentedIRDoublePoleCoefficient"->Coefficient[Expand[2 ur["IRPole"]],FeynCalc`EpsilonIR,-2]|>];
 checks=Block[{$Assumptions=True},<|
  "UVAccounting"->TrueQ[FullSimplify[ur["UVPole"]+mr["ScalelessUVShift"]+
    mr["LocalUVPoleCounterterm"]-mr["RemainingUVPole"]]===0],
  "IRAccounting"->TrueQ[FullSimplify[ur["IRPole"]+mr["ScalelessIRShift"]-mr["RemainingIRPole"]]===0],
  "FiniteAccounting"->TrueQ[FullSimplify[mr["FiniteIntegralPart"]+
    mr["DimensionalRationalPart"]-mr["FiniteFormFactor"]]===0]|>];
 result=<|"Scope"->"Existing colour-corrected Nf=2 Landau M=0 result; not a general-gauge UV/IR or complete mass-limit proof",
  "BasisConversion"->"C8=(Cx-Cd/Nc)/2; F8=2 Fx; spin structure 1",
  "ColorBasis"->f["ColorBasis"],"SpinStructures"->f["SpinStructures"],
  "SourceFiles"->{msFile,uvFile,u["FormFactorsFile"]},
  "SourceSHA256"->(FileHash[#,"SHA256"]& /@ {msFile,uvFile,u["FormFactorsFile"]}),
  "SourceFingerprint"->m["SourceFingerprint"],"InputSHA256"->m["InputSHA256"],
  "IRValidityConditions"->Lookup[m,"IRValidityConditions",{}],
  "Checks"->checks,"Expressions"->expressions,
  "DdimensionalMasterCoefficients"->({#[[1]],2 #[[2]]}& /@ fr["MasterCoefficients"])|>;
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 rgzRevisionPut[result,FileNameJoin[{output,"RepresentativeOctetSpin1.wl"}]];
 Export[FileNameJoin[{output,"RepresentativeOctetSpin1.wxf"}],result,"WXF"];
 tex="% Existing Landau, M=0 result only. Conditions and source hashes are in the WL file.\n"<>
  StringRiffle[KeyValueMap[("% "<>#1<>"\n\\[\n"<>ToString[TeXForm[#2]]<>"\n\\]\n")&,expressions],"\n"];
 Export[FileNameJoin[{output,"RepresentativeOctetSpin1.tex"}],tex,"Text"];
 <|"Scope"->result["Scope"],"Checks"->checks,"OutputDirectory"->output|>
];

(* Reuse the production projector; input packets contain iM, divided by i once
   by RGZQQFormFactors[LoopOrder->1]. All new caches belong to revision Work. *)
rgzRevisionClass[sourceDirectory_String, name_String, output_String, seconds_:1800] := Module[
 {b,p,expression,input,summary,ff,row,reference,target},
 b=Import[FileNameJoin[{sourceDirectory,"bare-amplitude.wxf"}],"WXF"];
 expression=Which[
  name==="MixedSelf",p=Import[FileNameJoin[{sourceDirectory,"self","connected.wxf"}],"WXF"];
    b["MixedSelfEnergyLoopMeasure"] p["Value"],
  name==="ExternalResidues",b["ExternalResidues"],
  MemberQ[{"AV1","AV2","NAV1","NAV2","Box1","Box2"},name],
    p=Import[FileNameJoin[{sourceDirectory,name<>"-reduced.wxf"}],"WXF"];
    If[p["Fingerprint"] =!= b["Fingerprint"],Return[Failure["RevisionPartSource",<|"Part"->name|>]]];p["Expression"],
  True,Return[Failure["RevisionPartName",<|"Part"->name|>]]];
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 input=FileNameJoin[{output,name<>"-input.wxf"}];
 Export[input,<|"Amplitude"->expression/I,"OneLoop"->expression,"Fingerprint"->b["Fingerprint"],
  "AssemblyConvention"->b["AssemblyConvention"],"AssemblyInputHash"->Hash[{name,expression},"SHA256"]|>,"WXF"];
 Print["Projecting ",name," (D-dimensional colour/spin coefficients)"];
 summary=Block[{$Notebooks=False},RGZWorkflow`RGZQQFormFactors[seconds,"File"->input,"LoopOrder"->1,
   "ReduceTensorIntegrals"->True,"CoefficientSeconds"->120]];
 If[FailureQ[summary],Return[summary]];
 ff=RGZWorkflow`RGZResult["QQFormFactors"];
 reference=Get[FileNameJoin[{DirectoryName[output],"RepresentativeOctetSpin1.wl"}]];
 If[!AssociationQ[reference] || ff["ColorBasis"] =!= reference["ColorBasis"],
   Return[Failure["RevisionClassBasis",<|"Part"->name|>]]];
 target=reference["SpinStructures"][[1]];
 row=SelectFirst[ff["Rows"],#["ColorID"]===2 &&
   ff["SpinStructures"][[#["SpinID"]]]===target &,Missing["TargetSpinStructure"]];
 If[!AssociationQ[row],Return[Failure["RevisionClassRowMissing",<|"Part"->name|>]]];
 rgzRevisionPut[<|"Part"->name,"FormFactorsFile"->ff["File"],"ColorBasis"->ff["ColorBasis"],
 "SpinStructures"->ff["SpinStructures"],"OctetSpin1"->2 row["FormFactor"],
 "Scope"->"PV representation only; represented poles do not include lost scaleless transfers"|>,
 FileNameJoin[{output,name<>"-octet-spin1.wl"}]];
 <|"Part"->name,"FormFactorsFile"->ff["File"],"Scope"->"D-dimensional PV row"|>
];

(* Check saved class inputs before projecting; no fitted remainder. *)
rgzRevisionAssembly[sourceDirectory_String, output_String] := Module[
 {b,p,parts,names={"AV1","AV2","NAV1","NAV2","Box1","Box2"},difference,check,record,files},
 b=Import[FileNameJoin[{sourceDirectory,"bare-amplitude.wxf"}],"WXF"];
 parts=Association[Table[p=Import[FileNameJoin[{sourceDirectory,n<>"-reduced.wxf"}],"WXF"];
 If[p["Fingerprint"] =!= b["Fingerprint"],Return[Failure["RevisionPartSource",<|"Part"->n|>]]];
 n->p["Expression"],{n,names}]];
 p=Import[FileNameJoin[{sourceDirectory,"self","connected.wxf"}],"WXF"];
 parts["MixedSelf"]=b["MixedSelfEnergyLoopMeasure"] p["Value"];
 parts["ExternalResidues"]=b["ExternalResidues"];
 difference=TimeConstrained[Expand[Total[Values[parts]]-b["OneLoop"]],120,$TimedOut];
 check=TrueQ[difference===0];
 files=Join[{FileNameJoin[{sourceDirectory,"bare-amplitude.wxf"}],
 FileNameJoin[{sourceDirectory,"self","connected.wxf"}]},
 FileNameJoin[{sourceDirectory,#<>"-reduced.wxf"}]& /@ names];
 record=<|"ClassInputSumEqualsSavedOneLoop"->check,"SourceFiles"->files,
 "SourceSHA256"->(FileHash[#,"SHA256"]& /@ files),
 "SourceFingerprint"->b["Fingerprint"],"AssemblyInputHash"->b["AssemblyInputHash"],
 "Convention"->"Stored iM; mixed self only multiplied by its saved loop measure",
 "Scope"->"Class input reconstruction, not independent graph completeness"|>;
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 rgzRevisionPut[record,FileNameJoin[{output,"ClassAssemblyCheck.wl"}]];
 If[check,record,Failure["RevisionClassAssemblyNotVerified",<|"OutputDirectory"->output|>]]
];

(* Compare the projected row at D, using the same PV identities as the main projector. *)
rgzRevisionProjectedSum[output_String] := Module[{reference,files,parts,pairs,reduced,result},
 reference=Get[FileNameJoin[{output,"RepresentativeOctetSpin1.wl"}]];
 files=FileNames["*-octet-spin1.wl",FileNameJoin[{output,"Classes"}]];
 parts=Get /@ files;
 If[Length[parts]=!=8,Return[Failure["RevisionEightClassesRequired",<||>]]];
 pairs=RGZWorkflow`Private`qqFFCollectMasters[
   Total[Lookup[parts,"OctetSpin1"]]-reference["Expressions"]["BareDdimensionalPVRow"],True,120];
 If[FailureQ[pairs],Return[pairs]];
 reduced=RGZWorkflow`Private`qqFFReduceMasterPairs[pairs,True,True,120,True];
 If[FailureQ[reduced],Return[reduced]];
 result=<|"ProjectedOctetSpin1SumVerified"->(reduced["Pairs"]==={}),
  "ResidualMasterCoefficients"->reduced["Pairs"],"PVIdentities"->reduced["Identities"],
  "SourceFiles"->files,"SourceSHA256"->(FileHash[#,"SHA256"]& /@ files),
  "Dimension"->D,"Scope"->"Projected D-dimensional representative row only"|>;
 rgzRevisionPut[result,FileNameJoin[{output,"ProjectedSumCheck.wl"}]];result
];

(* The UV part of a discarded scaleless core has an equal and opposite IR part.
   Use the existing raw-core ledger, not a fitted shift inferred from closure. *)
rgzRevisionPoleTables[sourceCache_String, output_String] := Module[
 {reference,ledgerFiles,ledger,ledgerDir,record,classes,rows={},report,ff,u,ur,target,
  shiftInput,shiftFF,shiftRow,shift,uv,ir,compact=RGZWorkflow`Private`qqUVIRCompactPole,
  pole=RGZWorkflow`Private`qqUVIRPole,fp,result,files={},expected,difference},
 expected=Sort[{"MixedSelf","AV1","AV2","NAV1","NAV2","Box1","Box2","ExternalResidues"}];
 reference=Get[FileNameJoin[{output,"RepresentativeOctetSpin1.wl"}]];
 fp=reference["SourceFingerprint"];target=reference["SpinStructures"][[1]];
 ledgerFiles=FileNames["ledger.wxf",sourceCache,2];
 ledgerFiles=Select[ledgerFiles,StringContainsQ[#,"qq-scaleless-ledger-"]&];
 ledger=SelectFirst[Import[#,"WXF"]& /@ ledgerFiles,Lookup[#,"SourceFingerprint",None]===fp&,Missing["Ledger"]];
 If[!AssociationQ[ledger],Return[Failure["RevisionRawLedgerRequired",<||>]]];
 ledgerDir=DirectoryName[ledger["File"]];
 classes=Get /@ FileNames["*-octet-spin1.wl",FileNameJoin[{output,"Classes"}]];
 If[Length[classes]=!=8||!AllTrue[classes,AssociationQ]||Sort[Lookup[classes,"Part",Missing["Part"]]]=!=expected,Return[Failure["RevisionEightClassesRequired",<|"Action"->"Complete the eight class projections before building their pole table."|>]]];
 Do[Print["Represented poles: ",report["Part"]];
  result=Block[{$Notebooks=False},RGZWorkflow`RGZQQUVIR[1800,"File"->report["FormFactorsFile"],
    "IntegralSeconds"->120,"CoefficientSeconds"->120]];
  If[FailureQ[result],Return[result]];
  u=RGZWorkflow`RGZResult["QQUVIR"];
  ur=SelectFirst[u["Rows"],#["ColorID"]===2&&u["SpinStructures"][[#["SpinID"]]]===target&,Missing["Row"]];
  If[!AssociationQ[ur],Return[Failure["RevisionPoleRowRequired",<|"Part"->report["Part"]|>]]];
  If[!TrueQ[ur["CompleteRepresentedUV"]]||!TrueQ[ur["CompleteRepresentedIR"]],Return[Failure["RevisionRepresentedPolesIncomplete",<|"Part"->report["Part"]|>]]];
  shift=Missing["SeparateMixedOrResidueDerivationRequired"];
  If[MemberQ[{"AV1","AV2","NAV1","NAV2","Box1","Box2"},report["Part"]],
   record=Import[FileNameJoin[{ledgerDir,report["Part"]<>".wxf"}],"WXF"];
   If[record["Key"] =!= ledger["Key"],Return[Failure["RevisionRawLedgerKey",<||>]]];
   Print["Project raw scaleless transfer: ",report["Part"]];
   shiftInput=RGZWorkflow`Engine`rgzQQRestorePoleMasses[FeynCalc`FCE[record["RawUVShift"]],0,0]/((2 Pi)^4 I);
   shiftFF=RGZWorkflow`Private`qqMSbarFF[shiftInput,fp,120];
   If[FailureQ[shiftFF],Return[shiftFF]];
   shiftRow=SelectFirst[shiftFF["Rows"],#["ColorID"]===2&&shiftFF["SpinStructures"][[#["SpinID"]]]===target&,Missing["Absent"]];
   shift=If[MissingQ[shiftRow],0,TimeConstrained[compact[pole[(2 shiftRow["FormFactor"])/.D->4-2 FeynCalc`EpsilonUV,FeynCalc`EpsilonUV]],120,$TimedOut]];
   If[shift===$TimedOut,Return[Failure["RevisionShiftTimeout",<|"Part"->report["Part"]|>]]]];
  uv=2 ur["UVPole"];ir=2 ur["IRPole"];
  AppendTo[rows,<|"Part"->report["Part"],"RepresentedUV"->uv,"RepresentedIR"->ir,
    "RawScalelessUVShift"->shift,"RawScalelessIRShift"->If[MissingQ[shift],shift,-(shift/.FeynCalc`EpsilonUV->FeynCalc`EpsilonIR)],
    "IRValidityConditions"->u["IRValidityConditions"],"UVIRFile"->u["File"],
    "RawCoreTransferComplete"->!MissingQ[shift],"FullMassRegionTransferComplete"->False|>];
  rgzRevisionPut[Last[rows],FileNameJoin[{output,"Classes",report["Part"]<>"-poles.wl"}]];
  AppendTo[files,u["File"]],{report,classes}];
 If[Length[rows]=!=8||Sort[Lookup[rows,"Part",Missing["Part"]]]=!=expected,Return[Failure["RevisionPoleTableIncomplete",<|"Action"->"Complete all eight class pole records; the existing summary was not overwritten."|>]]];
 difference=<|"UV"->Cancel[Together[Total[Lookup[rows,"RepresentedUV"]]-reference["Expressions"]["RepresentedUVPole"]]],"IR"->Cancel[Together[Total[Lookup[rows,"RepresentedIR"]]-reference["Expressions"]["RepresentedIRPole"]]]|>;
 result=<|"ProjectionPoleDifference"->difference,"Scope"->"Landau M=0 representative row: represented poles and explicit six-probe scaleless cores; mixed/residue region transfers remain independent tasks",
   "Rows"->rows,"RawLedgerFile"->ledger["File"],"RawLedgerSHA256"->FileHash[ledger["File"],"SHA256"],
   "UVIRFiles"->files,"UVIRFileSHA256"->(FileHash[#,"SHA256"]& /@ files),"CompletePhysicalUVIRTable"->False|>;
 rgzRevisionPut[result,FileNameJoin[{output,"ClassPoleTransfers.wl"}]];result
];

(* Exact radial tadpole quotient in the native longitudinal residue.
   nu2 is the renormalization scale squared, e is the common dimensional
   regulator. Alpha>0, M>0 and principal conjugate pole branches are retained. *)
rgzRevisionLongitudinalResidue[output_String] := Module[
 {e,alpha,mass,nu2,lambda,zminus,zplus,jExact,jSeries,expected,ratio,proof,
  nativeFinite,sigma,pref,referenceDifference,record,residueCasimir,gs},
 lambda=Sqrt[alpha] mass^2;zminus=-I lambda;zplus=I lambda;
 (* A0(z)=Exp[gamma_E e] Gamma[e]/(1-e) (nu2)^e z^(1-e). *)
 jExact=Exp[EulerGamma e] Gamma[e]/(1-e) (nu2/lambda)^e Cos[Pi e/2];
 ratio=(Exp[-I Pi (1-e)/2]-Exp[I Pi (1-e)/2])/(-2 I);
 proof=FullSimplify[ratio-Cos[Pi e/2]]===0;
 jSeries=FullSimplify[Normal[Series[jExact,{e,0,0}]],
  Assumptions->alpha>0&&mass>0&&nu2>0];
 expected=1/e+1-Log[Sqrt[alpha] mass^2/nu2];
 pref=gs^2 residueCasimir/(16 Pi^2);
 sigma=-alpha pref expected;
 referenceDifference=-pref ((alpha-1) (1/e+1-Log[mass^2/nu2])-alpha Log[alpha]/2);
 record=<|"Scope"->"Native finite-M longitudinal on-shell residue only; not the complete amplitude limit",
  "Variables"-><|"Gauge"->alpha,"RegulatorMass"->mass,"ScaleSquared"->nu2,"DimensionalRegulator"->e|>,
  "PoleMassesSquared"->{zminus,zplus},"ExactTadpoleQuotient"->jExact,
  "MSbarLaurentThroughFinite"->expected,"SigmaVLongitudinal"->sigma,
  "GaugeDifferenceSigmaVRelativeTo1"->referenceDifference,
  "FourExternalLegContribution"->"2 SigmaV times the Born amplitude; do not add another Zq",
  "M0ScalelessSigmaVWithSeparatedLabels"->-alpha pref (1/FeynCalc`EpsilonUV-1/FeynCalc`EpsilonIR),
  "Checks"-><|"ConjugatePolePowerQuotient"->proof,
    "ReferenceGaugeDifference"->TrueQ[FullSimplify[sigma-(sigma/.alpha->1)-referenceDifference,Assumptions->alpha>0&&mass>0&&nu2>0]===0],
    "LaurentExpansion"->TrueQ[FullSimplify[jSeries-expected,Assumptions->alpha>0&&mass>0&&nu2>0]===0]|>,
  "Conditions"->{alpha>0,mass>0,nu2>0},
  "OrderOfLimits"->"At fixed Re(e)<0 the analytically continued M->0 quotient vanishes, whereas expanding at e=0 first leaves -Log(M^2). This is not a statement of noncommutation for the complete amplitude.",
  "NativeSource"->"Kernel/OneLoop/QuarkSelfEnergy.wl: -alpha (A0[l1]-A0[l2])/(l1-l2), l1=-i sqrt(alpha M^4), l2=+i sqrt(alpha M^4)",
  "FiniteAmplitudeConclusion"->Missing["RequiresVertexBoxAndMixedRegionSum"]|>;
 record=record/.Thread[{alpha,mass,nu2,e,residueCasimir,gs}->
   {RGZRevision`alpha,RGZRevision`M,RGZRevision`nu2,RGZRevision`epsilon,RGZRevision`CF,RGZRevision`gs}];
 rgzRevisionPut[record,FileNameJoin[{output,"LongitudinalResidueOrder.wl"}]];
 KeyTake[record,{"Scope","Checks","GaugeDifferenceSigmaVRelativeTo1"}]
];

(* Two equivalent pole descriptions, checked independently:
   pre-PV poles + raw scaleless ledger = post-PV poles. Never add both shifts. *)

(* Reassemble saved poles without rerunning a projector or an integral. *)
rgzRevisionRebuildPoleTable[output_String] := Module[
 {names,files,rows,reference,uvFiles,uvPackets,p,old,referenceFile,traceFiles,difference},
 names={"MixedSelf","AV1","AV2","NAV1","NAV2","Box1","Box2","ExternalResidues"};
 files=FileNameJoin[{output,"Classes",#<>"-poles.wl"}]& /@ names;
 referenceFile=FileNameJoin[{output,"RepresentativeOctetSpin1.wl"}];
 If[!And@@(FileExistsQ /@ Append[files,referenceFile]),Return[Failure["RevisionClassPoleFilesRequired",<|"Missing"->Select[Append[files,referenceFile],!FileExistsQ[#]&]|>]]];
 rows=Get /@ files;reference=Get[referenceFile];
 If[!AllTrue[rows,AssociationQ]||Lookup[rows,"Part",None]=!=names,Return[Failure["RevisionClassPoleRecordsInvalid",<||>]]];
 If[!AllTrue[rows,KeyExistsQ[#,"RepresentedUV"]&&KeyExistsQ[#,"RepresentedIR"]&&StringQ[Lookup[#,"UVIRFile",None]]&],Return[Failure["RevisionClassPoleRecordsInvalid",<||>]]];
 uvFiles=Lookup[rows,"UVIRFile"];If[!And@@(FileExistsQ /@ uvFiles),Return[Failure["RevisionClassUVIRFilesRequired",<||>]]];
 uvPackets=Import[#,"WXF"]& /@ uvFiles;
 If[!AllTrue[uvPackets,AssociationQ[#]&&Lookup[#,"SourceFingerprint",None]===reference["SourceFingerprint"]&],Return[Failure["RevisionClassPoleSourceMismatch",<||>]]];
 old=If[FileExistsQ[FileNameJoin[{output,"ClassPoleTransfers.wl"}]],Get[FileNameJoin[{output,"ClassPoleTransfers.wl"}]],<||>];
 difference=<|"UV"->Cancel[Together[Total[Lookup[rows,"RepresentedUV"]]-reference["Expressions"]["RepresentedUVPole"]]],"IR"->Cancel[Together[Total[Lookup[rows,"RepresentedIR"]]-reference["Expressions"]["RepresentedIRPole"]]]|>;
 p=Join[KeyTake[old,{"RawLedgerFile","RawLedgerSHA256"}],<|"Rows"->rows,"ProjectionPoleDifference"->difference,"UVIRFiles"->uvFiles,"UVIRFileSHA256"->(FileHash[#,"SHA256"]& /@ uvFiles),"ClassPoleFiles"->files,"ClassPoleSHA256"->(FileHash[#,"SHA256"]& /@ files),"Scope"->"Reassembled from eight existing class pole records; no graph or integral recomputed. Pole description checks must be rerun.","CompletePhysicalUVIRTable"->False|>];
 rgzRevisionPut[p,FileNameJoin[{output,"ClassPoleTransfers.wl"}]];
 <|"Status"->"ClassPoleTableRebuilt","Rows"->Length[rows],"File"->FileNameJoin[{output,"ClassPoleTransfers.wl"}]|>
];

rgzRevisionResolvePoleDescriptions[output_String] := Module[
 {p,reference,traces,trace,rows,uv,ir,ct,checks,difference,resolve,expected},
 expected=Sort[{"MixedSelf","AV1","AV2","NAV1","NAV2","Box1","Box2","ExternalResidues"}];
 p=Get[FileNameJoin[{output,"ClassPoleTransfers.wl"}]];
 reference=Get[FileNameJoin[{output,"RepresentativeOctetSpin1.wl"}]];
 If[!AssociationQ[p]||!ListQ[Lookup[p,"Rows",None]]||Length[p["Rows"]]=!=8||!AllTrue[p["Rows"],AssociationQ]||Sort[Lookup[p["Rows"],"Part",Missing["Part"]]]=!=expected||!AllTrue[p["Rows"],KeyExistsQ[#,"RepresentedUV"]&&KeyExistsQ[#,"RepresentedIR"]&&FreeQ[{#["RepresentedUV"],#["RepresentedIR"]},_Missing|_Failure|$Failed|$Aborted|$TimedOut|Indeterminate|ComplexInfinity]&],Return[Failure["RevisionPoleTableIncomplete",<|"Action"->"Run rgzRevisionRebuildPoleTable[revisionOutput] using the saved eight class records, then retry this check."|>]]];
 traces=Get /@ (FileNameJoin[{output,"Classes",#<>"-pv-pole-trace.wl"}]& /@ {"NAV1","NAV2"});
 If[!AllTrue[traces,TrueQ[#["UVChangeEqualsRawCoreTransfer"]]&&TrueQ[#["IRChangeEqualsRawCoreTransfer"]]&],
 Return[Failure["RevisionIndependentPVTraceRequired",<||>]]];
 rows=p["Rows"];
 resolve[row_] := Module[{t},
 If[MemberQ[{"NAV1","NAV2"},row["Part"]],
  t=SelectFirst[traces,#["Part"]===row["Part"]&];
  Join[row,<|"BeforePVRepresentedUV"->t["BeforePVUV"],"BeforePVRepresentedIR"->t["BeforePVIR"],
    "AdditionalRawCoreShiftAfterPV"->0,
    "PoleConvention"->"Post-PV poles already equal pre-PV poles plus the independently projected raw-core transfer"|>],row]];
 rows=resolve /@ rows;
 uv=(Cancel[Together[#]]&)[Total[Lookup[rows,"RepresentedUV"]]];
 ir=(Cancel[Together[#]]&)[Total[Lookup[rows,"RepresentedIR"]]];
 ct=reference["Expressions"]["LocalUVPoleCounterterm"];
 checks=<|"PostPVUVEqualsOriginalRepresentedPlusRaw"->TrueQ[(Cancel[Together[#]]&)[
  uv-reference["Expressions"]["RepresentedUVPole"]-reference["Expressions"]["ScalelessUVShift"]]===0],
 "PostPVIREqualsOriginalRepresentedPlusRaw"->TrueQ[(Cancel[Together[#]]&)[
  ir-reference["Expressions"]["RepresentedIRPole"]-reference["Expressions"]["ScalelessIRShift"]]===0],
 "LandauM0UVWithCountertermZero"->TrueQ[(Cancel[Together[#]]&)[uv+ct]===0],
 "LandauM0IRZero"->TrueQ[ir===0]|>;
 difference=<|"UV"->Cancel[Together[uv-reference["Expressions"]["RepresentedUVPole"]]],"IR"->Cancel[Together[ir-reference["Expressions"]["RepresentedIRPole"]]]|>;
 AssociateTo[difference,"IndependentTraceComplete"->
  (TrueQ[(Cancel[Together[#]]&)[difference["UV"]-Total[Lookup[traces,"AfterMinusBeforeUV"]]]===0]&&
   TrueQ[(Cancel[Together[#]]&)[difference["IR"]-Total[Lookup[traces,"AfterMinusBeforeIR"]]]===0])];
 AssociateTo[p,{"Rows"->rows,"ProjectionPoleDifference"->difference,"PoleDescriptionChecks"->checks,
 "Scope"->"Landau M=0 post-PV pole table. The NAV raw-core transfers are independently traced and already included in this representation; do not add them twice. Finite-M limit and general-alpha checks remain open."}];
 rgzRevisionPut[p,FileNameJoin[{output,"ClassPoleTransfers.wl"}]];
 <|"Checks"->checks,"ProjectionTransferTraced"->difference["IndependentTraceComplete"]|>
];

rgzRevisionNAVPoleTrace[out_String] := Module[{reference,target,report,ff,row,pairs,table,master,pol,co,uv,ir,after,dUV,dIR,result},
RGZWorkflow`RGZLoadFeynHelpers[];
reference=Get[FileNameJoin[{out,"RepresentativeOctetSpin1.wl"}]];target=reference["SpinStructures"][[1]];
Do[
 report=Get[FileNameJoin[{out,"Classes",name<>"-octet-spin1.wl"}]];
 ff=Import[report["FormFactorsFile"],"WXF"];
 row=SelectFirst[ff["Rows"],#["ColorID"]===2&&ff["SpinStructures"][[#["SpinID"]]]===target&];
 pairs=row["PreReductionMasterCoefficients"];table=Association[];
 Do[Print[name," pre-PV master ",j,"/",Length[pairs]];
  master=pairs[[j,1]];pol=TimeConstrained[RGZWorkflow`Private`qqUVIRMaster[master,True],120,$TimedOut];
  If[!AssociationQ[pol]||!FreeQ[Lookup[pol,{"UV","IR"}],_Missing],Return[Failure["RevisionBeforePVUnsupported",<|"Master"->master|>]]];
  AssociateTo[table,master->pol],{j,Length[pairs]}];
 uv={};ir={};
 Do[co=pair[[2]];pol=table[pair[[1]]];
  AppendTo[uv,RGZWorkflow`Private`qqUVIRPole[(2 co pol["UV"])/.D->4-2 FeynCalc`EpsilonUV,FeynCalc`EpsilonUV]];
  AppendTo[ir,RGZWorkflow`Private`qqUVIRPole[(2 co pol["IR"])/.D->4-2 FeynCalc`EpsilonIR,FeynCalc`EpsilonIR]],{pair,pairs}];
 uv=RGZWorkflow`Private`qqUVIRCompactPole[Total[uv]];ir=RGZWorkflow`Private`qqUVIRCompactPole[Total[ir]];
 after=Get[FileNameJoin[{out,"Classes",name<>"-poles.wl"}]];
 dUV=RGZWorkflow`Private`qqUVIRCompactPole[after["RepresentedUV"]-uv];
 dIR=RGZWorkflow`Private`qqUVIRCompactPole[after["RepresentedIR"]-ir];
 result=<|"Part"->name,"BeforePVUV"->uv,"BeforePVIR"->ir,"AfterMinusBeforeUV"->dUV,"AfterMinusBeforeIR"->dIR,
 "UVChangeEqualsRawCoreTransfer"->TrueQ[RGZWorkflow`Private`qqUVIRCompactPole[dUV-after["RawScalelessUVShift"]]===0],
 "IRChangeEqualsRawCoreTransfer"->TrueQ[RGZWorkflow`Private`qqUVIRCompactPole[dIR-after["RawScalelessIRShift"]]===0],
 "MasterPolesBeforePV"->table,"SourceFile"->report["FormFactorsFile"],"SourceSHA256"->FileHash[report["FormFactorsFile"],"SHA256"]|>;
 Block[{$ContextPath={"System`"}},Put[result,FileNameJoin[{out,"Classes",name<>"-pv-pole-trace.wl"}]]];
 Print[KeyTake[result,{"Part","UVChangeEqualsRawCoreTransfer","IRChangeEqualsRawCoreTransfer"}]],{name,{"NAV1","NAV2"}}];

];

(* Integrate a native probe contribution at finite M, subtracting its Landau
   integrand first. M is never set to zero. Existing Ward and tensor routines
   supply all algebra and checkpoints. *)
rgzRevisionFiniteProbePart[project_String,name_String,gauge_,seconds_:120] := Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[
 {dir,p,raw,ward,input,job,r,destination,label,fp,summary},
 If[!MemberQ[{"AV1","AV2","Box1","Box2"},name],Return[Failure["RevisionNativeProbePart",<|"Part"->name|>]]];
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 p=Import[FileNameJoin[{dir,"finite-M-integrands.wxf"}],"WXF"];
 raw=(p["Integrands"][name]/.RGZWorkflow`Engine`\[Alpha]->gauge)-
     (p["Integrands"][name]/.RGZWorkflow`Engine`\[Alpha]->0);
 label=If[NumberQ[gauge],ToString[gauge,InputForm],"general-alpha"];
 destination=FileNameJoin[{dir,name<>"-"<>label<>"-finite-integrated.wxf"}];
 fp=Hash[{"RevisionFiniteProbe/1",name,raw,True},"SHA256"];
 If[FileExistsQ[destination],r=Import[destination,"WXF"];
  If[Lookup[r,"InputIdentity",None]===fp && Lookup[r,"RetentionScope",None]==="ReadEvaluateWrite",Return[KeyTake[r,{"Part","Gauge","RegulatorMass","File","Status"}]]]];
 Print[name,": finite-M Ward algebra, gauge ",gauge];
 ward=If[MemberQ[{"Box1","Box2"},name],
   TimeConstrained[RGZWorkflow`Private`qqBoxWardPrecondition[raw,name],seconds,$TimedOut],
   TimeConstrained[RGZWorkflow`Engine`rgzQQWardSimplify[raw],seconds,$TimedOut]];
 If[ward===$TimedOut||FailureQ[ward],Return[Failure["RevisionFiniteWardStopped",<|"Part"->name|>]]];
 Export[FileNameJoin[{dir,name<>"-"<>label<>"-finite-Ward.wxf"}],<|"Expression"->ward,"InputIdentity"->fp|>,"WXF"];
 Print[name,": finite-M pole split; leaves ",LeafCount[ward]];
 input=TimeConstrained[RGZWorkflow`Engine`rgzQQSplit[RGZWorkflow`Private`qqRestoreAffineSquares[ward],gauge,RGZWorkflow`Engine`M],seconds,$TimedOut];
 If[input===$TimedOut||FailureQ[input],Return[Failure["RevisionFiniteSplitStopped",<|"Part"->name,"Cause"->input|>]]];
 job=<|"Directory"->dir,"Fingerprint"->fp|>;
 Print[name,": integrate with M retained"];
 r=Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},
   TimeConstrained[RGZWorkflow`Private`qqReduceTensorGroups[input,job,name<>"-"<>label,seconds],3600,$TimedOut]];
 If[r===$TimedOut||FailureQ[r],Return[Failure["RevisionFiniteIntegralStopped",<|"Part"->name,"Cause"->r|>]]];
 r=RGZWorkflow`Engine`rgzQQRestorePoleMasses[r,gauge,RGZWorkflow`Engine`M]/(2 Pi)^4;
 summary=<|"Status"->"FiniteRegulatorIntegrated","Part"->name,"Expression"->r,
  "Gauge"->gauge,"RegulatorMass"->RGZWorkflow`Engine`M,"KeepScaleless"->True,"RetentionScope"->"ReadEvaluateWrite","InputIdentity"->fp,
  "SourceFile"->FileNameJoin[{dir,"finite-M-integrands.wxf"}],
  "SourceSHA256"->FileHash[FileNameJoin[{dir,"finite-M-integrands.wxf"}],"SHA256"],
  "Scope"->"Native finite-M gauge-minus-Landau contribution; no small-M limit taken","File"->destination|>;
 Export[destination,summary,"WXF"];KeyTake[summary,{"Status","Part","Gauge","RegulatorMass","File"}]
]];

(* Post-integration small-mass expansion of a master that occurs in the
   finite-M probe graphs. Q2=-t>0; lambda is a squared mass, not a mass. *)
rgzRevisionSmallMassTriangle[output_String] := Module[
 {q2,lam,z,ratio,exact,leading,remainder,bound,derivativeCheck,boundaryCheck,record},
 exact=-(Pi^2/6-PolyLog[2,1-q2/lam])/q2;
 leading=-(Log[q2/lam]^2/2+Pi^2/3)/q2;
 remainder=-(-PolyLog[2,lam/q2]+Log[q2/lam] Log[1-lam/q2])/q2;
 bound=Abs[lam]/q2^2/(1-Abs[lam]/q2) (1+Abs[Log[q2/lam]]);
 derivativeCheck=TrueQ[FullSimplify[D[Pi^2/6-PolyLog[2,1-ratio],ratio]-Log[ratio]/(ratio-1),Assumptions->ratio>0]===0];
 boundaryCheck=TrueQ[Limit[Pi^2/6-PolyLog[2,1-ratio],ratio->0,Direction->"FromAbove"]===0];
 record=<|"Master"->FeynCalc`C0[0,0,-q2,0,lam,0],"Dimension"->4,
  "EpsilonScope"->"Finite epsilon^0 master at nonzero lambda; higher epsilon terms are required if multiplying coefficients have dimensional poles", "Exact"->exact,"LeadingSmallMass"->leading,
  "ExactRemainder"->remainder,"RemainderAbsoluteBound"->bound,
  "Domain"->{q2>0,Re[lam]>=0,lam!=0,Abs[lam]<q2},
  "Branch"->"Principal logarithm and dilogarithm, continued from Re(lambda)>0 to the conjugate imaginary squared masses",
  "Derivation"->"Feynman parameters: -Integral dx dy dz delta(1-x-y-z)/(lambda*y+Q2*x*z). Cheng-Wu y=1 gives -Integral_0^infinity log(1+(Q2/lambda)z)/(Q2*z*(1+z)) dz. Differentiate in Q2/lambda and fix the value at zero.",
  "BoundDerivation"->"For |z|<1, |Li2(z)| and |Log(1-z)| are at most |z|/(1-|z|). Apply z=lambda/Q2 to the exact remainder. Coefficients with inverse powers of lambda must be included before discarding this remainder.",
  "Checks"-><|"Derivative"->derivativeCheck,"BoundaryAtZero"->boundaryCheck|>,
  "NumericalCrossCheck"->"45-digit parameter-integral comparison at Q2=1, lambda=0.4,+0.4i,-0.4i: differences below 1e-40. At lambda=0.01i,0.0001i the measured remainders obey the analytic bound.",
  "Scope"->"One triangle master only; does not bound the complete amplitude before multiplication by its singular coefficients"|>;
 record=record/.{q2->RGZRevision`Q2,lam->RGZRevision`lambda};
 rgzRevisionPut[record,FileNameJoin[{output,"SmallMassTriangle.wl"}]];KeyTake[record,{"Checks","Scope"}]
];

(* Reuse only the mixed two-point mass-region component, whose source ledger
   explicitly kept the positive gauge root h symbolic. This is not an
   extension of the old Landau full-amplitude certificate. *)
rgzRevisionMixedMassEvidence[project_String] := Module[
 {cache,nav,completedFiles,completed,mass,region,raw,weighted,files,model,checks,result,pairsFile},
 cache=FileNameJoin[{project,"Work","Cache"}];
 nav=Import[FileNameJoin[{project,"Work","Cache","FiniteMProbe","native-NAV-source.wxf"}],"WXF"];
 completedFiles=FileNames["qq-completed-mass-ledger-*.wxf",cache];
 completed=SelectFirst[Import[#,"WXF"]& /@ completedFiles,Lookup[#,"MixedSourceHash",None]===nav["MixedSourceHash"]&,Missing["Source"]];
 If[!AssociationQ[completed],Return[Failure["RevisionMixedMassSourceRequired",<||>]]];
 files=completed["EvidenceFiles"];region=Import[files[[1]],"WXF"];raw=Import[files[[2]],"WXF"];weighted=Import[files[[3]],"WXF"];
 mass=SelectFirst[Import[#,"WXF"]& /@ FileNames["mass-ledger.wxf",cache,2],Lookup[#,"SourceFingerprint",None]===completed["SourceFingerprint"]&,Missing["Mass"]];
 If[!AssociationQ[mass],Return[Failure["RevisionMixedMassInventoryRequired",<||>]]];
 model=Hash[{"RGZWorkflowEngineContext/3",Import[FileNameJoin[{project,"Models","RGZ_W2.6"}]<>#,"Text"]& /@ {".fr",".gen",".mod"},{0,0}},"SHA256"];
 pairsFile=FileNameJoin[{cache,"RGZ_qq_"<>IntegerString[completed["SourceFingerprint"],16],"self","pairs.wxf"}];
 checks=<|
 "SameNativeMixedMatrix"->AllTrue[{mass,region,raw,weighted},#["MixedSourceHash"]===nav["MixedSourceHash"]&],
 "SameCurrentModel"->AllTrue[{nav,mass,region,raw,weighted},#["ModelFingerprint"]===model&],
 "EvidenceFilesUnchanged"->(FileHash[#,"SHA256"]& /@ files)===completed["EvidenceSHA256"],
 "PreLimitPairsUnchanged"->FileHash[pairsFile,"SHA256"]===mass["PreLimitPairsSHA256"]===region["PreLimitPairsSHA256"]===raw["PreLimitPairsSHA256"],
 "NoGaugeLimitAppliedToMassLedger"->mass["GaugeLimitApplied"]===False,
 "SymbolicPositiveGaugeRoot"->region["GaugeRoot"]===Automatic&&region["PointTest"]===False&&!FreeQ[region["SoftGroups"],RGZResidual39Diagnostic`Private`h],
 "GenericDSoftCorrectionsZero"->AllTrue[region["SoftGroups"],#["GenericDZero"]===True&&#["FiniteLogarithmicCorrection"]===0&],
 "HardQuadraticCorrectionsZero"->AllTrue[region["HardCoefficients"],Last[#]===0&],
 "IndependentRawBounds"->raw["AllPairsWithinBound"]===True&&raw["PointTest"]===False&&raw["ReadsM0SeriesCheckpoints"]===False,
 "WeightedTransfersZero"->weighted["AllWeightedTransfersZero"]===True&&weighted["SourceGraphCoverageVerified"]===True,
 "RegionAlgorithmUnchanged"->region["AlgorithmSHA256"]===FileHash[FileNameJoin[{project,"Kernel","Renormalization","MassLimit.wl"}],"SHA256"]|>;
 result=<|"Checks"->checks,"MixedRegionComponentReusable"->And@@Values[checks],
 "GaugeRootMap"->"h=sqrt(alpha)>0, e=M^2>0; no alpha=0 substitution used in this region component",
 "Scope"->"Mixed two-point A0/B0 soft and hard region corrections only; the old complete-amplitude certificate remains Landau/M0",
 "Conditions"->"Nonexceptional Euclidean transfer and the original RGZ complex-pole branches; avoid the bubble thresholds used by the source region formulas",
 "SourceFiles"->Join[files,{mass["File"],pairsFile}],"SourceSHA256"->(FileHash[#,"SHA256"]& /@ Join[files,{mass["File"],pairsFile}]),
 "FullAmplitudeOrderOfLimitsVerified"->False|>;
 rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","MixedMassComponentReuse.wl"}]];
 KeyTake[result,{"Checks","MixedRegionComponentReusable","Scope"}]
];

(* Consequence of the two independently integrated AV Ward checks and the
   native finite-M residue; the rest of the amplitude is not defined by this. *)
rgzRevisionFinitePartialGaugeDifference[project_String] := Module[
 {output,av,alpha,mass,scale,lambda,minus,plus,j,a,partial,comparison,checks,result},
 output=FileNameJoin[{project,"Work","Results","IntegratedLimit"}];
 av=Get[FileNameJoin[{output,"AVGeneralAlphaFiniteMWard.wl"}]];
 checks=Association[Map[#["Part"]->TrueQ[#["GeneralAlphaFiniteMWardDifferenceZero"]]&,av["Rows"]]];
 If[!And@@Values[checks],Return[Failure["RevisionGeneralAVWardRequired",<||>]]];
 alpha=RGZRevision`alpha;mass=RGZWorkflow`Engine`M;scale=RGZWorkflow`Parameters`muR2;
 lambda=Sqrt[alpha mass^4];minus=-I lambda;plus=I lambda;
 j=(FeynCalc`A0[minus]-FeynCalc`A0[plus])/(minus-plus);
 a=FeynCalc`SMP["g_s"]^2/(16 Pi^2);
 partial=-a FeynCalc`SUNN alpha j;
 comparison=-a FeynCalc`SUNN ((alpha-1)(1/FeynCalc`EpsilonUV+1-Log[mass^2/scale])-alpha Log[alpha]/2);
 result=<|"AVChecks"->checks,"ColorIdentity"->"2(C_F-C_A/2)-2 C_F=-C_A; C_A=N",
 "ExactAVPlusExternalGaugeMinusLandauRelativeToBorn"->partial,
 "MSbarLaurentGaugeDifferenceRelativeTo1"->comparison,
 "UVPoleRelativeTo1"->-a FeynCalc`SUNN (alpha-1)/FeynCalc`EpsilonUV,
 "LogM2CoefficientRelativeTo1"->a FeynCalc`SUNN (alpha-1),
 "RequiredRemainingSmallMassLimitRelativeTo1"->-comparison,
 "RemainingContributionVerified"->False,
 "Conditions"->{alpha>0,mass>0,scale>0},
 "Scope"->"Exact finite-M AV1+AV2+external partial sum and its dimensional expansion; the required remaining term is a prediction to test, not an assigned remainder",
 "Evidence"->{FileNameJoin[{output,"AVGeneralAlphaFiniteMWard.wl"}],FileNameJoin[{output,"LongitudinalResidueOrder.wl"}]},
 "FullAmplitudeOrderOfLimitsVerified"->False|>;
 rgzRevisionPut[result,FileNameJoin[{output,"FiniteMPartialGaugeDifference.wl"}]];KeyTake[result,{"AVChecks","ColorIdentity","RemainingContributionVerified"}]
];

(* Exact finite-regulator box Ward reduction. The source tensor and the three
   massless-line identities are checked before using the two-point form. *)
rgzRevisionBoxWard[raw_,name_] := Module[{q=RGZWorkflow`Engine`q,k1=RGZWorkflow`Engine`qqK1,k2=RGZWorkflow`Engine`qqK2,k3=RGZWorkflow`Engine`qqK3,k4=RGZWorkflow`Engine`qqK4,
 alpha=RGZRevision`alpha,mass=RGZWorkflow`Engine`M,norm,spinors,shield,metric,chains,replace,pref,indices,route1,route2,z1,z2,t1,t2,l1,l2,common,fads,tensor1,tensor2,tensorDifference,mu,current,jq,prime,value,sign,checks,polar},
 spinors=DeleteDuplicates[Cases[raw,_FeynCalc`Spinor,Infinity]];shield=Table[Unique["externalSpin"],{Length[spinors]}];
 norm=FeynCalc`MomentumExpand[((raw/.Thread[spinors->shield])/.k4->k1+k2-k3)]/.Thread[shield->spinors];
 norm=FeynCalc`MomentumCombine[FeynCalc`DiracGammaCombine[FeynCalc`MomentumCombine[norm]]];
 metric=norm/.HoldPattern[FeynCalc`Pair[_FeynCalc`Momentum,_FeynCalc`LorentzIndex]|FeynCalc`Pair[_FeynCalc`LorentzIndex,_FeynCalc`Momentum]]->0;
 chains=DeleteDuplicates[Cases[metric,_Dot,Infinity]];
 If[Length[chains]=!=2||!AllTrue[chains,Length[#]===5&],Return[Failure["BoxWardChains",<|"Part"->name|>]]];
 chains=SortBy[chains,FirstPosition[{FeynCalc`Momentum[k3,D],FeynCalc`Momentum[k4,D]},#[[1,1]]]&];
 indices=First[Cases[#,_FeynCalc`DiracGamma,Infinity]][[1]]& /@ Flatten[(List@@#& /@ chains)[[All,{2,4}]],1];
 replace=Thread[chains->Map[(#[[2]]/._FeynCalc`DiracGamma->1)(#[[4]]/._FeynCalc`DiracGamma->1)&,chains]];
 pref=((metric/.replace)/._FeynCalc`FeynAmpDenominator->1)/.HoldPattern[FeynCalc`Pair[_FeynCalc`LorentzIndex,_FeynCalc`LorentzIndex]]->1;
 {route1,route2}=If[name==="Box1",{q,q-k1+k3},{q-k3,q-k1}];
 {z1,z2}=FeynCalc`ExpandScalarProduct[FeynCalc`SPD[#,#]]& /@ {route1,route2};
 t1=(z1-RGZWorkflow`Engine`\[Mu]^2)/((z1-RGZWorkflow`Engine`m^2)(z1-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);
 t2=(z2-RGZWorkflow`Engine`\[Mu]^2)/((z2-RGZWorkflow`Engine`m^2)(z2-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);
 l1=alpha/(z1^2+alpha mass^4);l2=alpha/(z2^2+alpha mass^4);
 common=Cancel[Together[FeynCalc`ExpandScalarProduct[pref/(t1 t2)]]];
 If[!FreeQ[common,q|mass|RGZWorkflow`Engine`\[Alpha]],Return[Failure["BoxCommonFactor",<|"Part"->name,"Value"->common|>]]];
 fads=Times@@DeleteDuplicates[Cases[norm,_FeynCalc`FeynAmpDenominator,Infinity]];
 {tensor1,tensor2}=If[name==="Box1",{{route1,indices[[2]],indices[[4]]},{route2,indices[[1]],indices[[3]]}},{{route1,indices[[1]],indices[[4]]},{route2,indices[[2]],indices[[3]]}}];
 polar[{r_,i_,j_},t_,l_,z_] := t FeynCalc`Pair[i,j]+(l-t/z) FeynCalc`Pair[i,FeynCalc`Momentum[r,D]] FeynCalc`Pair[j,FeynCalc`Momentum[r,D]];
 tensorDifference=Cancel[Together[FeynCalc`ExpandScalarProduct[
 (norm/.RGZWorkflow`Engine`\[Alpha]->alpha/.replace)-common fads polar[tensor1,t1,l1,z1] polar[tensor2,t2,l2,z2]]]];
 checks=RGZWorkflow`Private`qqBoxWardLineChecks[];
 If[tensorDifference=!=0||!And@@checks,Return[Failure["BoxTensorWardReconstruction",<|"Part"->name,"Difference"->tensorDifference,"WardLines"->checks|>]]];
 mu=Unique["boxCurrent"];
 current=FeynCalc`SpinorUBarD[k3,0].FeynCalc`GAD[mu].FeynCalc`SpinorUD[k1,0] FeynCalc`SpinorUBarD[k4,0].FeynCalc`GAD[mu].FeynCalc`SpinorUD[k2,0];
 jq=FeynCalc`SpinorUBarD[k3,0].FeynCalc`GSD[q].FeynCalc`SpinorUD[k1,0];
 prime=FeynCalc`SpinorUBarD[k4,0].FeynCalc`GSD[route1].FeynCalc`SpinorUD[k2,0];
 sign=If[name==="Box1",-1,1];
 value=sign common (current (l1 t2+t1 l2)+jq prime (l1 l2-l1 t2/z2-t1 l2/z1));
 <|"Part"->name,"Expression"->FeynCalc`FCI[value],"CommonColourFactor"->common,"TensorReconstructionVerified"->True,"DdimensionalWardLines"->checks,"Gauge"->alpha,"RegulatorMass"->mass,"Scope"->"Exact native finite-M box gauge-minus-Landau; no internal quark propagator remains"|>
];

(* The cubic vertex parameters are checked on the actual exported rules,
   independently of the cached NAV contractions. *)
rgzRevisionCubicSourceCheck[project_String] := Module[
 {source,raw,cubic,rows,result},
 source=FileNameJoin[{project,"Work","Data","RGZ_all_raw.wxf"}];
 raw=Import[source,"WXF"];
 cubic=Select[Range[Length[raw]],Length[raw[[#,1]]]===3&];
 rows=Table[With[{symbols=DeleteDuplicates[Cases[raw[[id,2]],_Symbol,Infinity]]},
  <|"VertexID"->id,"Fields"->raw[[id,1,All,1]],
   "GaugeOrRegulatorSymbols"->Select[symbols,MemberQ[{"alpha","\[Alpha]","M"},SymbolName[#]]&]|>],{id,cubic}];
 result=<|"Rows"->rows,"AllCubicRulesGaugeAndRegulatorIndependent"->AllTrue[rows,#["GaugeOrRegulatorSymbols"]==={}&],
 "SourceSHA256"->FileHash[source,"SHA256"],
 "Scope"->"Actual FR cubic rules only; no claim about propagators or mass-region completeness"|>;
 rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","CubicSourceGaugeIndependence.wl"}]];
 KeyTake[result,{"AllCubicRulesGaugeAndRegulatorIndependent"}]
];

(* Leading xi soft endpoints before quark attachment. Expansion of the finite
   momentum polynomial uses two explicit linearity passes, not an unbounded
   fixed point. The complete source sum and other soft powers are separate. *)
rgzRevisionNAVSoftXi[project_String] := Catch[Module[
 {source,q,p,mass,al,nu,rho,sig,rows,c,t,vec,poly,stripped,soft,other,
 transverse,coefficient,sum,record},
source=rgzRevisionInput[project,"NAVDirectory"];
q=RGZWorkflow`Engine`q;p=RGZWorkflow`Engine`p;mass=RGZWorkflow`Engine`M;al=RGZWorkflow`Engine`\[Alpha];nu=RGZWorkflow`Engine`rgzNAVNu;rho=RGZWorkflow`Engine`rgzNAVRho;sig=RGZWorkflow`Engine`rgzNAVSigma;
rows={};
Do[c=Import[FileNameJoin[{source,"connection-"<>ToString[n]<>".wxf"}],"WXF"];
 Do[If[c["Fields"][[leg]]==="xi",
 t=FeynCalc`MomentumExpand[FeynCalc`FCI[c["TransverseTensor"]] /. q->If[leg===2,RGZRevision`ell,RGZRevision`ell-p]];
 vec=FeynCalc`FCI[FeynCalc`FVD[RGZRevision`ell,If[leg===2,rho,sig]]];
 t=FeynCalc`ExpandScalarProduct[t];
t=Nest[Expand[# /. {FeynCalc`Pair[a_,b_Plus]:>Total[FeynCalc`Pair[a,#]& /@ List@@b], FeynCalc`Pair[a_Plus,b_]:>Total[FeynCalc`Pair[#,b]& /@ List@@a]}]&,t,2];
If[t===0,AppendTo[rows,<|"Connection"->n,"Fields"->c["Fields"],"SoftLeg"->leg,"Coefficient"->0,"ZeroTensor"->True|>];Continue[]];
poly=Expand[t]/.vec->RGZRevision`vectorSlot;
 If[!PolynomialQ[poly,RGZRevision`vectorSlot]||Exponent[poly,RGZRevision`vectorSlot]=!=1||Cancel[Together[poly/.RGZRevision`vectorSlot->0]]=!=0,Throw[Failure["RevisionNAVSoftFactor",<|"Connection"->n,"Leg"->leg|>],"rgzRevisionNAVSoftXiStop"]];
 stripped=Coefficient[poly,RGZRevision`vectorSlot];
 soft=Cancel[Together[FeynCalc`ExpandScalarProduct[(mass^4 stripped)/.RGZRevision`ell->0]]];
 soft=Cancel[Together[soft/.mass->0]];
 other=If[leg===2,sig,rho];
 transverse=FeynCalc`Contract[soft FeynCalc`FCI[FeynCalc`MTD[nu,other]-FeynCalc`FVD[p,nu]FeynCalc`FVD[p,other]/FeynCalc`SPD[p,p]]]/(D-1);
 coefficient=Cancel[Together[FeynCalc`ExpandScalarProduct[transverse]]];
 If[!FreeQ[coefficient,_FeynCalc`LorentzIndex|RGZRevision`ell],Throw[Failure["RevisionNAVSoftTensor",<|"Connection"->n|>],"rgzRevisionNAVSoftXiStop"]];
 AppendTo[rows,<|"Connection"->n,"Fields"->c["Fields"],"SoftLeg"->leg,"Coefficient"->coefficient,"SourceSHA256"->FileHash[FileNameJoin[{source,"connection-"<>ToString[n]<>".wxf"}],"SHA256"]|>]
 ],{leg,{2,3}}],{n,73}];
sum=Cancel[Together[Total[Lookup[rows,"Coefficient"]]]];
record=<|"Rows"->rows,"Sum"->sum,"SoftXiTensorSumZero"->TrueQ[sum===0],"Scope"->"Leading xi soft tensor coefficients only; power bounds and complete amplitude limit remain separate checks"|>;
rgzRevisionPut[record,FileNameJoin[{project,"Work","Results","IntegratedLimit","NAVSoftXiTensor.wl"}]];
KeyTake[record,{"SoftXiTensorSumZero","Scope"}]
],"rgzRevisionNAVSoftXiStop"];

(* D-dimensional leading soft endpoints; no epsilon expansion is used. *)
rgzRevisionBoxSoftMatch[project_String] := Module[{x=RGZRevision`x,y=RGZRevision`y,z=RGZRevision`z,v=RGZRevision`v,r=RGZRevision`r,mass=RGZWorkflow`Engine`M,al=RGZRevision`alpha,d=D,t,l,b,k,ends,limits,target,checks,box,partial,j,result,lambda,colour},
t[s_]:=(s-RGZWorkflow`Engine`\[Mu]^2)/((s-RGZWorkflow`Engine`m^2)(s-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);
l[s_]:=al/(s^2+al mass^4);
b=l[x]l[y]-l[x]t[y]/y-t[x]l[y]/x;
k=l[x]t[y]+t[x]l[y]+(x-v^2/z)/(d-1)b;
ends={{x->mass^2 r,v->mass RGZRevision`w,y->z+2mass RGZRevision`w+mass^2 r},{x->z-2mass RGZRevision`w+mass^2 r,v->-z+mass RGZRevision`w,y->mass^2 r}};
limits=Limit[Cancel[Together[mass^4(k/.#)]],mass->0,Assumptions->True]& /@ ends;
target=al t[z]/(r^2+al);checks=Cancel[Together[#-target]]===0& /@ limits;
lambda=Sqrt[al mass^4];j=(FeynCalc`A0[-I lambda]-FeynCalc`A0[I lambda])/(-2I lambda);
box=al FeynCalc`SUNN FeynCalc`SMP["g_s"]^2 j/(16Pi^2);
partial=Get[FileNameJoin[{project,"Work","Results","IntegratedLimit","FiniteMPartialGaugeDifference.wl"}]]["ExactAVPlusExternalGaugeMinusLandauRelativeToBorn"];
colour=Get[FileNameJoin[{project,"Work","Results","IntegratedLimit","BoxWardColour.wl"}]];
result=<|"ScalarKernel"->k,"SoftEndpointLimits"->limits,"ExpectedEachEndpoint"->target,"EndpointChecks"->checks,"ColourIdentityVerified"->colour["ColourIdentityVerified"],"BoxLeadingSoftRelativeToBorn"->box,"AVAndExternalRelativeToBorn"->partial,"LeadingSoftCancellationVerified"->TrueQ[And@@checks&&colour["ColourIdentityVerified"]&&Cancel[Together[box+partial]]===0],"LoopNormalization"->"Integral 1/(q^4+alpha M^4) = i pi^2 J; measure 1/(2 pi)^4. Native Born transverse metric coefficient is -i g_s^2 T(p^2).","Conditions"->{al>0,mass>0,z!=0,D!=1},"Scope"->"Two box soft endpoints and AV/external leading-soft cancellation, before epsilon expansion. Hard scaleless UV/IR coefficients and complete region remainder still require matching.","FullRegulatorLimitVerified"->False|>;
rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","BoxSoftMatching.wl"}]];KeyTake[result,{"EndpointChecks","LeadingSoftCancellationVerified"}]
];

rgzRevisionNAVPrimitiveWard[project_String] := Module[{ki,ko,ql,ml,u1,ub,den,current,lineChecks,result},
ki=Unique["ki"];ko=Unique["ko"];ql=Unique["ql"];ml=Unique["mu"];
u1=FeynCalc`SpinorUD[ki,0];ub=FeynCalc`SpinorUBarD[ko,0];den=FeynCalc`SPD[ql,ql]-2 FeynCalc`SPD[ki,ql];current=ub.FeynCalc`GAD[ml].u1;
lineChecks=(Cancel[FeynCalc`ExpandScalarProduct[FeynCalc`MomentumExpand[FeynCalc`DiracSimplify[FeynCalc`FCI[#],FeynCalc`DiracEquation->True,FeynCalc`SirlinSimplify->False]]] /. Join[FeynCalc`FCI[{FeynCalc`SPD[ki,ki]->0,FeynCalc`SPD[ko,ko]->0}],{FeynCalc`SPD[ki,ki]->0,FeynCalc`SPD[ko,ko]->0}]]===0)& /@
 {ub.FeynCalc`GAD[ml].FeynCalc`GSD[ki-ql].FeynCalc`GSD[ql].u1+den current,
 ub.FeynCalc`GSD[ko-ki+ql].FeynCalc`GSD[ki-ql].FeynCalc`GAD[ml].u1+den current,
 ub.FeynCalc`GSD[ko-ki].u1};

result=<|"DdimensionalMasslessNAVLineChecks"->lineChecks,"AllVerified"->And@@lineChecks,"Method"->"Massless Dirac equations with (k-q)^2=q^2-2 k.q on the external shell"|>;
rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","NAVPrimitiveWard.wl"}]];KeyTake[result,{"AllVerified"}]
];

rgzRevisionNAVSoftScaling[project_String] := Module[
 {rows,v,a,b,al,mass,prop,delta,vec,poly,factor,coord,power,scaling,longitudinal,record},
 RGZWorkflow`Private`engineGet["OneLoop/NonAbelianVertex.wl"];
rows={};v=RGZRevision`softV;a=RGZRevision`innerLor;b=RGZRevision`outerLor;al=RGZWorkflow`Engine`\[Alpha];mass=RGZWorkflow`Engine`M;
Do[prop=FeynCalc`FCI[RGZWorkflow`Engine`rgzNAVRestoreDen[RGZWorkflow`Engine`rgzNAVProp[field,v,a,b,RGZRevision`c,RGZRevision`e,RGZRevision`s]]];
 delta=Cancel[Together[prop-(prop/.al->0)]];
 vec=FeynCalc`FCI[FeynCalc`FVD[v,b]];poly=Expand[delta]/.vec->RGZRevision`vslot;
 factor=Coefficient[poly,RGZRevision`vslot];longitudinal=Cancel[Together[poly-RGZRevision`vslot factor]]===0;
 coord=factor/.{FeynCalc`FCI[FeynCalc`SPD[v,v]]->RGZRevision`z,FeynCalc`FCI[FeynCalc`FVD[v,a]]->RGZRevision`w};
 power=Switch[field,"A",-3,"xi",-4,"tau"|"b",-2,_,0];
 scaling=If[delta===0,True,Cancel[Together[(coord/.{RGZRevision`z->RGZRevision`t^2 RGZRevision`z,RGZRevision`w->RGZRevision`t RGZRevision`w,mass->RGZRevision`t mass})-RGZRevision`t^power coord]]===0];
 AppendTo[rows,<|"Field"->field,"GaugeDifferenceLongitudinal"->longitudinal,"StrippedSoftPower"->If[delta===0,Missing["NoGaugeDifference"],power],"ScalingVerified"->scaling,"StrippedCoefficient"->coord|>],{field,{"A","xi","tau","b","phi","phibar","beta","betabar"}}];
record=<|"Rows"->rows,"AllLongitudinal"->And@@Lookup[rows,"GaugeDifferenceLongitudinal"],"AllScalingVerified"->And@@Lookup[rows,"ScalingVerified"],"NativeSourceSHA256"->FileHash[FileNameJoin[{project,"Kernel","OneLoop","NonAbelianVertex.wl"}],"SHA256"],"Scope"->"Native gauge-difference propagator factors and radial soft scaling only; hard/collinear region completeness remains to be checked"|>;
rgzRevisionPut[record,FileNameJoin[{project,"Work","Results","IntegratedLimit","NAVPropagatorSoftScaling.wl"}]];KeyTake[record,{"AllLongitudinal","AllScalingVerified"}]
];

(* Conserved-current Lorentz projection, before attaching the quark chain. *)
rgzRevisionNAVTensorKernel[tensor_] := Catch[Module[{q=RGZWorkflow`Engine`q,p=RGZWorkflow`Engine`p,nu=RGZWorkflow`Engine`rgzNAVNu,rho=RGZWorkflow`Engine`rgzNAVRho,sigma=RGZWorkflow`Engine`rgzNAVSigma,
 qr,pr,qs,ps,us,qn,pn,nr,ns,rs,colorSlot,vecs,mets,rules,t,coords,cr,poly,right,left,remainder,rightMetric,rightVector,leftMetric,c1,c2,
 canonical,args,colors,colorRules,normalized,sig,xx=RGZRevision`q2,zz=RGZRevision`pq,ss=RGZRevision`p2,result},
 t=FeynCalc`ExpandScalarProduct[FeynCalc`MomentumExpand[FeynCalc`FCI[tensor]]];
 canonical=FeynCalc`FCI[FeynCalc`SUNF[RGZWorkflow`Engine`rgzNAVA,RGZWorkflow`Engine`rgzNAVB,RGZWorkflow`Engine`rgzNAVC]];args=List@@canonical;
 colors=DeleteDuplicates[Cases[t,_FeynCalc`SUNF,Infinity]];colorRules={};
 Do[If[Length[c]=!=3||Sort[List@@c]=!=Sort[args],Throw[Failure["NAVColourBasis",<|"Object"->c|>],"rgzRevisionNAVTensorKernelStop"]];
 sig=Signature[(First[FirstPosition[args,#]]& /@ (List@@c))];AppendTo[colorRules,c->sig colorSlot],{c,colors}];
 normalized=t/.colorRules;
 If[!PolynomialQ[normalized,colorSlot]||Exponent[normalized,colorSlot]>1||Cancel[Together[normalized/.colorSlot->0]]=!=0,Throw[Failure["NAVColourLinearity",<||>],"rgzRevisionNAVTensorKernelStop"]];
 t=Coefficient[normalized,colorSlot,1];
 vecs=FeynCalc`FCI /@ {FeynCalc`FVD[q,rho],FeynCalc`FVD[p,rho],FeynCalc`FVD[q,sigma],FeynCalc`FVD[p,sigma],FeynCalc`FVD[q,nu],FeynCalc`FVD[p,nu]};
 mets=FeynCalc`FCI /@ {FeynCalc`MTD[nu,rho],FeynCalc`MTD[nu,sigma],FeynCalc`MTD[rho,sigma]};
 rules=Join[Thread[vecs->{qr,pr,qs,ps,qn,pn}],Thread[mets->{nr,ns,rs}],
 Thread[(FeynCalc`FCI /@ {FeynCalc`SPD[q,q],FeynCalc`SPD[p,q],FeynCalc`SPD[p,p]}) -> {xx,zz,ss}]];
 t=t/.rules;
 If[!FreeQ[t,_FeynCalc`LorentzIndex|_FeynCalc`Momentum|_FeynCalc`SUNIndex],Throw[Failure["NAVTensorCoordinates",<|"Unmapped"->DeleteDuplicates[Cases[t,_FeynCalc`LorentzIndex|_FeynCalc`Momentum|_FeynCalc`SUNIndex,Infinity]]|>],"rgzRevisionNAVTensorKernelStop"]];
 t=Expand[t/.pn->0/.ps->us-qs];coords={qr,pr,qs,us,qn,nr,ns,rs};
 If[!PolynomialQ[t,coords],Throw[Failure["NAVLorentzPolynomial",<||>],"rgzRevisionNAVTensorKernelStop"]];
 cr=CoefficientRules[t,coords];cr=Map[First[#]->Cancel[Together[Last[#]]]&,cr];
 poly=FromCoefficientRules[Select[cr,Last[#]=!=0&],coords];
 right=Coefficient[poly,qr,1];left=Coefficient[poly/.qr->0,us,1];
 remainder=Expand[poly-qr right-us left];
 If[remainder=!=0,Throw[Failure["NAVLongitudinalTensorRemainder",<|"Remainder"->remainder|>],"rgzRevisionNAVTensorKernelStop"]];
 right=Expand[right/.us->qs];left=Expand[left/.pr->0];
 rightMetric=Coefficient[right,ns,1];rightVector=Coefficient[right,qs,1];leftMetric=Coefficient[left,nr,1];
 If[Expand[right-ns rightMetric-qs rightVector]=!=0||Expand[left-nr leftMetric]=!=0,
 Throw[Failure["NAVCurrentTensorRemainder",<||>],"rgzRevisionNAVTensorKernelStop"]];
 c1=Cancel[Together[rightMetric+leftMetric]];c2=Cancel[Together[Coefficient[rightVector,qn,1]]];
 If[!FreeQ[c1,Alternatives@@coords]||Expand[rightVector-qn Coefficient[rightVector,qn,1]]=!=0||!FreeQ[c2,Alternatives@@coords],Throw[Failure["NAVCurrentCoordinateRemainder",<||>],"rgzRevisionNAVTensorKernelStop"]];
 result=<|"C1"->c1,"C2"->c2,"ScalarKernelCoordinates"->FeynCalc`SMP["g_s"]^2 FeynCalc`SUNN/2 (c1+(xx-zz^2/ss)/(D-1)c2),
 "TensorReconstructionOnConservedCurrentVerified"->True,"QuarkLongitudinalSigns"->{-1,-1},"DimensionKeptSymbolic"->True|>;result
],"rgzRevisionNAVTensorKernelStop"];

rgzRevisionNAVConservedKernel[project_String] := Catch[Module[
 {dir,source,inventory,ward,colour,records={},row,tensors,tensor,difference,r,sum,packet},
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 source=rgzRevisionInput[project,"NAVDirectory"];
 inventory=rgzRevisionNAVGroups[project];
 If[FailureQ[inventory],Throw[inventory,"rgzRevisionNAVConservedKernelStop"]];
 If[!TrueQ[inventory["SourcePartitionVerified"]],Throw[Failure["RevisionNAVPartitionRequired",<||>],"rgzRevisionNAVConservedKernelStop"]];
 ward=rgzRevisionNAVPrimitiveWard[project];
 colour=FeynCalc`SUNSimplify[FeynCalc`SUNF[RGZWorkflow`Engine`rgzNAVA,RGZWorkflow`Engine`rgzNAVB,RGZWorkflow`Engine`rgzNAVC] FeynCalc`SUNT[RGZWorkflow`Engine`rgzNAVC,RGZWorkflow`Engine`rgzNAVB],FeynCalc`SUNNToCACF->False]===FeynCalc`FCI[-I FeynCalc`SUNN/2 FeynCalc`SUNT[RGZWorkflow`Engine`rgzNAVA]];
 If[!TrueQ[ward["AllVerified"]]||!colour,Throw[Failure["RevisionNAVWardRequired",<||>],"rgzRevisionNAVConservedKernelStop"]];
 Do[
 row=inventory["Rows"][[idx]];
 tensors=Import[FileNameJoin[{source,"connection-"<>ToString[#]<>".wxf"}],"WXF"]["TransverseTensor"]& /@ row["Connections"];
 tensor=Total[tensors];difference=tensor-(tensor/.RGZWorkflow`Engine`\[Alpha]->0);
 r=TimeConstrained[rgzRevisionNAVTensorKernel[difference],180,$TimedOut];
 If[r===$TimedOut||FailureQ[r],Throw[Failure["RevisionNAVTensorKernelStopped",<|"Family"->idx,"Cause"->r|>],"rgzRevisionNAVConservedKernelStop"]];
 AppendTo[records,Join[r,<|"Family"->row["Family"],"Connections"->row["Connections"],"WardLinesVerified"->ward["AllVerified"],"ColourContractionVerified"->colour|>]],
 {idx,Length[inventory["Rows"]]}];
 sum=Cancel[Together[Total[Lookup[records,"ScalarKernelCoordinates"]]]];
 packet=<|"Expression"->sum,"Families"->records,"AllFamiliesReconstructed"->True,"SourcePartitionVerified"->inventory["SourcePartitionVerified"],
 "Scope"->"Conserved-current NAV vertex gamma coefficient; D dimensional. Integration and outer qq attachment are separate."|>;
 Export[FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}],packet,"WXF"];
 rgzRevisionPut[<|"FamilyCount"->Length[records],"Families"->(KeyTake[#,{"Family","Connections","TensorReconstructionOnConservedCurrentVerified","DimensionKeptSymbolic"}]& /@ records),
 "AllFamiliesReconstructed"->True,"SourcePartitionVerified"->inventory["SourcePartitionVerified"],"KernelFile"->FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}],
 "KernelSHA256"->FileHash[FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}],"SHA256"],"FullRegulatorLimitVerified"->False|>,FileNameJoin[{project,"Work","Results","IntegratedLimit","NAVConservedKernelReconstruction.wl"}]];
 <|"FamilyCount"->Length[records],"AllFamiliesReconstructed"->True,"File"->FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}]|>
],"rgzRevisionNAVConservedKernelStop"];

(* Both calculations use the same conserved-current kernel. "Hard" sets M=0
   before integration; "FiniteM" retains it. Keep B0[0,0,0] in both routes. *)
rgzRevisionNAVKernelIntegral[project_String,mode:("Hard"|"FiniteM")] := Catch[Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[
 {dir,packet,kernel,reg,split,job,r,name,destination},
 r=RGZWorkflow`Private`loadQuarkEngine[];If[FailureQ[r],Throw[r,"rgzRevisionNAVKernelIntegralStop"]];
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 packet=Import[FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}],"WXF"];
 If[!TrueQ[packet["AllFamiliesReconstructed"]]||!TrueQ[packet["SourcePartitionVerified"]],Throw[Failure["RevisionNAVReconstructionRequired",<||>],"rgzRevisionNAVKernelIntegralStop"]];
 kernel=packet["Expression"]/.{
 RGZRevision`q2->FeynCalc`SPD[RGZWorkflow`Engine`q,RGZWorkflow`Engine`q],
 RGZRevision`pq->FeynCalc`SPD[RGZWorkflow`Engine`p,RGZWorkflow`Engine`q],
 RGZRevision`p2->FeynCalc`SPD[RGZWorkflow`Engine`p,RGZWorkflow`Engine`p],
 RGZWorkflow`Engine`\[Alpha]->RGZRevision`alpha};
 (* The existing QQ affine-square restorer uses the actual scattering route. *)
 kernel=kernel/.RGZWorkflow`Engine`p->RGZWorkflow`Engine`qqK3-RGZWorkflow`Engine`qqK1;
 reg=If[mode==="Hard",0,RGZWorkflow`Engine`M];
 If[mode==="Hard",kernel=Cancel[Together[kernel/.RGZWorkflow`Engine`M->0]]];
 split=RGZWorkflow`Engine`rgzQQSplit[RGZWorkflow`Private`qqRestoreAffineSquares[kernel],RGZRevision`alpha,reg];
 If[FailureQ[split],Throw[split,"rgzRevisionNAVKernelIntegralStop"]];
 name=If[mode==="Hard","NAV-exact-conserved-hard-kernel","NAV-exact-conserved-kernel"];
 job=<|"Directory"->dir,"Fingerprint"->Hash[{"NAVExactConservedKernel/1",kernel,True},"SHA256"]|>;
 r=Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},TimeConstrained[
 RGZWorkflow`Private`qqReduceTensorGroups[split,job,name,120],2400,$TimedOut]];
 If[r===$TimedOut||FailureQ[r],Throw[Failure["RevisionNAVIntegralStopped",<|"Mode"->mode,"Cause"->r|>],"rgzRevisionNAVKernelIntegralStop"]];
 r=RGZWorkflow`Engine`rgzQQRestorePoleMasses[r,RGZRevision`alpha,reg]/(2 Pi)^4;
 destination=FileNameJoin[{dir,If[mode==="Hard","NAV-conserved-hard-integrated.wxf","NAV-conserved-finite-integrated.wxf"]}];
 Export[destination,<|"Expression"->r,"SourceSHA256"->FileHash[FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}],"SHA256"],
 "Mode"->mode,"KeepScaleless"->True,"RetentionScope"->"ReadEvaluateWrite","Scope"->"Conserved-current NAV vertex coefficient; outer qq attachment and complete limit are separate"|>,"WXF"];
 <|"Mode"->mode,"File"->destination,"Leaves"->LeafCount[r]|>
]],"rgzRevisionNAVKernelIntegralStop"];

rgzRevisionNAVRegionDegree[project_String] := Catch[Module[
 {dir,source,p,mass,k,hard,delta,ends,rows,r,power,result},
dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];source=FileNameJoin[{dir,"NAV-conserved-kernel-sum.wxf"}];p=Import[source,"WXF"];mass=RGZWorkflow`Engine`M;
k=p["Expression"];hard=Cancel[Together[k/.mass->0]];delta=k-hard;
ends={{RGZRevision`q2->mass^2 RGZRevision`r,RGZRevision`pq->mass RGZRevision`w,RGZRevision`p2->RGZRevision`z},{RGZRevision`q2->RGZRevision`z-2mass RGZRevision`w+mass^2 RGZRevision`r,RGZRevision`pq->-RGZRevision`z+mass RGZRevision`w,RGZRevision`p2->RGZRevision`z}};
rows={};Do[r=TimeConstrained[Cancel[Together[delta/.ends[[i]]]],300,$TimedOut];
If[r===$TimedOut,Throw[Failure["RevisionNAVRegionDegreeTimeout",<|"Endpoint"->i|>],"rgzRevisionNAVRegionDegreeStop"]];
power=If[r===0,Infinity,Exponent[Numerator[r],mass,Min]-Exponent[Denominator[r],mass,Min]];
AppendTo[rows,<|"Endpoint"->i,"LowestKernelPower"->power,"IncludingDdimensionalMeasure"->D+power,"PowerSuppressedNearD4"->TrueQ[power> -4],"NumeratorLeaves"->LeafCount[Numerator[r]],"DenominatorLeaves"->LeafCount[Denominator[r]]|>],{i,2}];
result=<|"Rows"->rows,"BothSoftDifferencesPowerSuppressed"->And@@Lookup[rows,"PowerSuppressedNearD4"],"SourceSHA256"->FileHash[source,"SHA256"],"Scope"->"Generic radial soft degree of the full conserved-current NAV finite-M minus hard kernel; excludes exceptional p and degenerate RGZ denominators. Hard UV/IR matching remains separate.","FullRegulatorLimitVerified"->False|>;
rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","NAVFullKernelSoftDegree.wl"}]];

KeyTake[result,{"BothSoftDifferencesPowerSuppressed","Scope"}]
],"rgzRevisionNAVRegionDegreeStop"];

rgzRevisionBoxHardIntegral[project_String] := Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[{z=RGZRevision`z,x=RGZRevision`x,y=RGZRevision`y,v=RGZRevision`v,al=RGZRevision`alpha,t,l,k,expr,split,job,r,dir},
dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
t[s_]:=(s-RGZWorkflow`Engine`\[Mu]^2)/((s-RGZWorkflow`Engine`m^2)(s-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);l[s_]:=al/s^2;
k=l[x]t[y]+t[x]l[y]+(x-v^2/z)/(D-1)(l[x]l[y]-l[x]t[y]/y-t[x]l[y]/x);
expr=k/.{x->FeynCalc`SPD[RGZWorkflow`Engine`q,RGZWorkflow`Engine`q],y->FeynCalc`SPD[RGZWorkflow`Engine`q+RGZWorkflow`Engine`p,RGZWorkflow`Engine`q+RGZWorkflow`Engine`p],v->FeynCalc`SPD[RGZWorkflow`Engine`p,RGZWorkflow`Engine`q],z->FeynCalc`SPD[RGZWorkflow`Engine`p,RGZWorkflow`Engine`p]};
expr=expr/.RGZWorkflow`Engine`p->RGZWorkflow`Engine`qqK3-RGZWorkflow`Engine`qqK1;
split=RGZWorkflow`Engine`rgzQQSplit[RGZWorkflow`Private`qqRestoreAffineSquares[expr],al,0];
If[FailureQ[split],split,job=<|"Directory"->dir,"Fingerprint"->Hash[{"ExactHardBoxScalar/1",expr,True},"SHA256"]|>;
r=Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},TimeConstrained[RGZWorkflow`Private`qqReduceTensorGroups[split,job,"Box-hard-scalar-kernel",120],1200,$TimedOut]];
If[r===$TimedOut||FailureQ[r],If[r===$TimedOut,Failure["RevisionBoxIntegralTimeout",<||>],r],r=RGZWorkflow`Engine`rgzQQRestorePoleMasses[r,al,0]/(2Pi)^4;Export[FileNameJoin[{dir,"Box-hard-scalar-integrated.wxf"}],<|"Expression"->r,"KeepScaleless"->True,"RetentionScope"->"ReadEvaluateWrite","Scope"->"Common hard scalar box kernel; native colour and outer-source factors separate"|>,"WXF"];<|"Leaves"->LeafCount[r],"File"->FileNameJoin[{dir,"Box-hard-scalar-integrated.wxf"}]|>]]
]];

rgzRevisionHardGaugeCheck[project_String,coefficientSeconds_:600] := Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},
 RGZWorkflow`Private`engineGet["Internal/GaugeRuntime.wl"];
 RGZWorkflow`Private`engineGet["Algebra/GaugeCoefficients.wl"];
Block[{RGZWorkflow`Private`$config=Join[RGZWorkflow`Private`$config,<|"CacheDirectory"->FileNameJoin[{project,"Work","Cache","UVIRRetainedPV"}]|>],RGZWorkflow`Private`qqFFPVCache=<||>},
Module[{dir,nav,box,mix,scalar,alpha=RGZRevision`alpha,z=RGZWorkflow`Engine`qqT,t,gs=FeynCalc`SMP["g_s"],parts,total,pairs,reduced,rows={},co,rho=RGZRevision`spectralRoot,rad,replacement,candidate,final,result,base,disc},
dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
nav=Import[FileNameJoin[{dir,"NAV-conserved-hard-integrated.wxf"}],"WXF"];box=Import[FileNameJoin[{dir,"Box-hard-scalar-integrated.wxf"}],"WXF"];
If[nav["RetentionScope"]=!="ReadEvaluateWrite"||box["RetentionScope"]=!="ReadEvaluateWrite",Print["Retained import/evaluation/export required"];Return[Failure["RevisionRetentionScopeRequired",<||>]]];
mix=Import[FileNameJoin[{DirectoryName[rgzRevisionInput[project,"SymbolicJobFile"]],"self","gauge-pairs.wxf"}],"WXF"];
scalar=FeynCalc`FCI[Total[Times@@@mix["Value"]]]/.RGZWorkflow`Engine`\[Alpha]->alpha;
scalar=scalar/.FeynCalc`FCI[FeynCalc`SPD[RGZWorkflow`Engine`p,RGZWorkflow`Engine`p]]->z;
t=(z-RGZWorkflow`Engine`\[Mu]^2)/((z-RGZWorkflow`Engine`m^2)(z-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);
parts=<|"MixedSelf"->-I (scalar-(scalar/.alpha->0))/((2Pi)^4 t),"NAV1AndNAV2"->2nav["Expression"]/(gs t),"Box1AndBox2"->-I gs^2 FeynCalc`SUNN box["Expression"]/(2t),"AV1AV2External"->-alpha gs^2 FeynCalc`SUNN FeynCalc`B0[0,0,0]/(16Pi^2)|>;
total=RGZWorkflow`Private`qqFFScalarKinematics[Total[Values[parts]]];
pairs=RGZWorkflow`Private`qqFFCollectMasters[total,False,120];If[FailureQ[pairs],Return[pairs]];Print["Full retained hard input masters: ",Length[pairs]];
reduced=RGZWorkflow`Private`qqFFReduceMasterPairs[pairs,True,False,120,True];If[FailureQ[reduced],Return[reduced]];
Export[FileNameJoin[{dir,"Full-hard-retained-unmerged.wxf"}],<|"Parts"->parts,"Reduction"->reduced,"KeepScaleless"->True,"RetentionScope"->"ReadEvaluateWrite"|>,"WXF"];
base=RGZWorkflow`Engine`mG^4-(RGZWorkflow`Engine`m^2-RGZWorkflow`Engine`\[Mu]^2)^2/4;
disc=Expand[4base];
Do[co=reduced["Pairs"][[i,2]]/.RGZRevision`alpha->RGZWorkflow`Engine`\[Alpha];
(* sqrt(4 z)=2 sqrt(z) preserves the principal branch because 4 is positive. *)
co=With[{bb=disc,rr=base},co/.HoldPattern[Power[bb,n_Rational]]/;Denominator[n]===2:>(2Sqrt[rr])^Numerator[n]];
candidate=TimeConstrained[RGZWorkflow`Engine`RGZGaugeCoefficient[co,0,1],coefficientSeconds,$TimedOut];
AppendTo[rows,<|"Master"->reduced["Pairs"][[i,1]],"Result"->candidate,
 "Zero"->TrueQ[AssociationQ[candidate]&&candidate["ResidualCoefficient"]===0]|>],{i,Length[reduced["Pairs"]]}];
result=<|"Rows"->rows,"AllHardCoefficientsZero"->And@@Lookup[rows,"Zero"],"ScalelessMasterRetained"->!FreeQ[parts["AV1AV2External"],FeynCalc`B0[0,0,0]],"PositiveScaleDiscriminantIdentity"->TrueQ[Cancel[disc-4base]===0],"RootScaleRule"->"sqrt(4 z)=2 sqrt(z), principal branch; positive scale only","DimensionKeptSymbolic"->True,"RetentionScope"->"ReadEvaluateWrite","SourceSHA256"->FileHash[FileNameJoin[{dir,"Full-hard-retained-unmerged.wxf"}],"SHA256"],"Method"->"Native root-square algorithm after positive-constant radical scaling","Scope"->"Full conventional hard gauge-minus-Landau coefficient sum with B0[0,0,0] retained; source attachment and branch-preserving root-square relations displayed","FullRegulatorLimitVerified"->False|>;
rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","GeneralGaugeHardRetainedCheck.wl"}]];KeyTake[result,{"AllHardCoefficientsZero","ScalelessMasterRetained"}]
]]

];

rgzRevisionRegulatorBounds[project_String] := Catch[Module[{src,navPacket,nav},
src=FileNameJoin[{project,"Work","Cache","FiniteMProbe","NAV-conserved-kernel-sum.wxf"}];navPacket=Import[src,"WXF"];nav=navPacket["Expression"];
Module[{mass=RGZWorkflow`Engine`M,al=RGZWorkflow`Engine`\[Alpha],x=RGZRevision`x,y=RGZRevision`y,v=RGZRevision`v,z=RGZRevision`z,r=RGZRevision`r,w=RGZRevision`w,scale=RGZRevision`scale,t,l,k,kh,ct,remainder,ends,rows={},rr,degree,navdelta,navuv,boxuv,result,uvrows={},fraction,term},
t[s_]:=(s-RGZWorkflow`Engine`\[Mu]^2)/((s-RGZWorkflow`Engine`m^2)(s-RGZWorkflow`Engine`\[Mu]^2)+RGZWorkflow`Engine`mG^4);l[s_]:=al/(s^2+al mass^4);
k=l[x]t[y]+t[x]l[y]+(x-v^2/z)/(D-1)(l[x]l[y]-l[x]t[y]/y-t[x]l[y]/x);kh=k/.mass->0;
ct=al t[z](1/(x^2+al mass^4)-1/x^2+1/(y^2+al mass^4)-1/y^2);
remainder=k-kh-ct;
ends={{x->mass^2 r,v->mass w,y->z+2mass w+mass^2 r},{x->z-2mass w+mass^2 r,v->-z+mass w,y->mass^2 r}};
Do[rr=TimeConstrained[Cancel[Together[remainder/.ends[[i]]]],300,$TimedOut];If[rr===$TimedOut,Throw[Failure["RevisionBoxBoundTimeout",<|"Endpoint"->i|>],"rgzRevisionRegulatorBoundsStop"]];degree=If[rr===0,Infinity,Exponent[Numerator[rr],mass,Min]-Exponent[Denominator[rr],mass,Min]];AppendTo[rows,<|"Endpoint"->i,"RemainderSoftPower"->degree,"PowerSuppressedNearD4"->TrueQ[degree> -4]|>];Print[Last[rows]],{i,2}];
rr=Cancel[Together[remainder/.{x->scale^2 r,v->scale w,y->z+2scale w+scale^2 r}]];boxuv=Exponent[Numerator[rr],scale]-Exponent[Denominator[rr],scale];
Do[term=navPacket["Families"][[j]]["ScalarKernelCoordinates"];navdelta=term-(term/.mass->0);
fraction=TimeConstrained[Together[navdelta/.{RGZRevision`q2->scale^2 r,RGZRevision`pq->scale w,RGZRevision`p2->z}],90,$TimedOut];
If[fraction===$TimedOut,Throw[Failure["RevisionNAVUVBoundTimeout",<|"Family"->j|>],"rgzRevisionRegulatorBoundsStop"]];
degree=If[fraction===0,-Infinity,Exponent[Numerator[fraction],scale]-Exponent[Denominator[fraction],scale]];
AppendTo[uvrows,<|"Family"->j,"UVPowerUpperBound"->degree,"UVConvergentNearD4"->TrueQ[degree< -4]|>];Print[Last[uvrows]],{j,Length[navPacket["Families"]]}];
navuv=Max[Lookup[uvrows,"UVPowerUpperBound"]];
result=<|"BoxSoftRemainder"->rows,"BoxUVPower"->boxuv,"NAVUVPowerUpperBound"->navuv,"NAVFamilyUVBounds"->uvrows,"AllDegreesIntegrableNearD4"->TrueQ[And@@Lookup[rows,"PowerSuppressedNearD4"]&&boxuv< -4&&navuv< -4],"BoxSubtractedSoftKernel"->ct,"NAVSourceSHA256"->FileHash[src,"SHA256"],"Conditions"->{al>0,mass>0,z<0,RGZWorkflow`Engine`m^2>0,RGZWorkflow`Engine`\[Mu]^2>0,RGZWorkflow`Engine`mG^4>0},"Scope"->"Rational two-point kernel differences: both soft endpoints and UV degrees, on the nonexceptional Euclidean domain. Combined with native Ward reduction, no internal massless fermion denominator or separate collinear region remains.","FullRegulatorLimitVerified"->False|>;
Block[{$ContextPath={"System`"}},Put[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","RegulatorDifferenceBounds.wl"}]]];KeyTake[result,{"BoxUVPower","NAVUVPowerUpperBound","AllDegreesIntegrableNearD4"}]
]],"rgzRevisionRegulatorBoundsStop"];

rgzRevisionScalelessReadWrite[project_String] := Block[
 {FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[{destination,off,on,result},
 destination=FileNameJoin[{project,"Work","Cache","FiniteMProbe","scaleless-read-write.wxf"}];
 Export[destination,<|"Expression"->FeynCalc`B0[0,0,0]|>,"WXF"];
 off=Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=False},Import[destination,"WXF"]["Expression"]];
 on=Import[destination,"WXF"]["Expression"];
 result=<|"DisabledReadBecomesZero"->TrueQ[off===0],
 "EnabledReadRetainsScalelessMaster"->TrueQ[on===FeynCalc`B0[0,0,0]],
 "Scope"->"Actual WXF round trip of B0[0,0,0]; the retention switch must cover imports and evaluations as well as TID"|>;
 rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","ScalelessReadWriteCheck.wl"}]];result
]];

(* Pole coefficients of the gauge difference, relative to Born. The grouped
   mixed/NAV entry follows from the verified full hard sum, not an independent
   off-shell determination of every source counterterm. *)
rgzRevisionGaugePoleTable[project_String] := Module[
 {output,hard,alpha=RGZRevision`alpha,a,n=FeynCalc`SUNN,cf,rows,uv,ir,result},
 output=FileNameJoin[{project,"Work","Results","IntegratedLimit"}];hard=Get[FileNameJoin[{output,"GeneralGaugeHardRetainedCheck.wl"}]];
 If[!TrueQ[hard["AllHardCoefficientsZero"]],Return[Failure["RevisionHardGaugeSumRequired",<||>]]];
 a=FeynCalc`SMP["g_s"]^2/(16 Pi^2);cf=(n^2-1)/(2 n);
 rows={
 <|"Part"->"AV1","UV"->a alpha (cf-n/2),"IR"->-a alpha (cf-n/2),"Origin"->"Native finite-M Ward identity and J0=UV-IR"|>,
 <|"Part"->"AV2","UV"->a alpha (cf-n/2),"IR"->-a alpha (cf-n/2),"Origin"->"Native finite-M Ward identity and J0=UV-IR"|>,
 <|"Part"->"Four external residues","UV"->-2 a alpha cf,"IR"->2 a alpha cf,"Origin"->"Two SigmaV factors multiplying Born"|>,
 <|"Part"->"Box1+Box2","UV"->0,"IR"->-a alpha n,"Origin"->"Two soft endpoints; UV-convergent box kernel"|>,
 <|"Part"->"Mixed self-energy + NAV1+NAV2","UV"->a alpha n,"IR"->0,"Origin"->"Verified full hard sum and integrable soft kernels; grouped deduction"|>};
 uv=Cancel[Together[Total[Lookup[rows,"UV"]]]];ir=Cancel[Together[Total[Lookup[rows,"IR"]]]];
 result=<|"Rows"->rows,"UVSum"->uv,"IRSum"->ir,"SeparatePoleSumsZero"->TrueQ[uv===0&&ir===0],
 "Normalization"->"Each UV/IR entry multiplies Born/epsilon_UV or Born/epsilon_IR; g_s^2/(16 pi^2) included",
 "GaugeComparison"->"alpha minus Landau. For the pole difference relative to alpha=1 subtract the row evaluated at alpha=1.",
 "ScalelessConvention"->"J0=B0[0,0,0]=1/epsilon_UV-1/epsilon_IR, with the common MSbar constants understood",
 "Scope"->"Gauge-dependent poles of the hard/M->0 amplitude. No claim that the complete finite-M amplitude is gauge independent, or that each off-shell counterterm is determined."|>;
 rgzRevisionPut[result,FileNameJoin[{output,"GeneralGaugePoleTable.wl"}]];
 KeyTake[result,{"UVSum","IRSum","SeparatePoleSumsZero"}]
];

rgzRevisionOrderOfLimits[project_String] := Block[
 {FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[
 {output,probe,hard,nav,mixed,box,bounds,av,landau,io,checks,files,passed,result,snapshot,avRun,mixedRemainder,mixedRemainderFile},
 output=FileNameJoin[{project,"Work","Results","IntegratedLimit"}];
 files=FileNameJoin[{output,#<>".wl"}]& /@ {"GeneralGaugeHardRetainedCheck","NAVFullKernelSoftDegree","MixedMassComponentReuse","BoxSoftMatching","RegulatorDifferenceBounds","AVGeneralAlphaFiniteMWard","ClassPoleTransfers","ScalelessReadWriteCheck"};
 {hard,nav,mixed,box,bounds,av,landau,io}=Get /@ files;
 probe=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 snapshot=Import[FileNameJoin[{probe,"native-NAV-source.wxf"}],"WXF"];
 avRun=If[FileExistsQ[FileNameJoin[{output,"AVWardLastRun.wl"}]],Get[FileNameJoin[{output,"AVWardLastRun.wl"}]],<|"Status"->"NotReexecuted"|>];
 mixedRemainderFile=FileNameJoin[{output,"MixedRemainderControl.wl"}];
 mixedRemainder=If[FileExistsQ[mixedRemainderFile],Get[mixedRemainderFile],<||>];
 checks=<|
 "HardCoefficientIdentities"->TrueQ[hard["AllHardCoefficientsZero"]&&hard["DimensionKeptSymbolic"]],
 "HardInputUnchanged"->TrueQ[hard["SourceSHA256"]===FileHash[FileNameJoin[{probe,"Full-hard-retained-unmerged.wxf"}],"SHA256"]],
 "NativeAVWardChecks"->TrueQ[Lookup[avRun,"Status",None]==="Complete"&&Lookup[avRun,"EvidenceSHA256",None]===FileHash[FileNameJoin[{output,"AVGeneralAlphaFiniteMWard.wl"}],"SHA256"]&&av["RetentionScope"]==="ReadEvaluateWrite"&&Length[av["Rows"]]===2&&And@@Lookup[av["Rows"],"GeneralAlphaFiniteMWardDifferenceZero"]],
 "AVInputsUnchanged"->AllTrue[av["Rows"],#["SourceSHA256"]===FileHash[#["SourceFile"],"SHA256"]&],
 "MixedRemainderControl"->TrueQ[Lookup[mixedRemainder,"Status",None]==="MixedRemainderControlledOnStatedDomain"&&TrueQ[Lookup[Lookup[mixedRemainder,"Checks",<||>],"DimensionalPoleLocationsIndependentOfEta",False]]&&Lookup[mixedRemainder,"MixedEvidenceSHA256",None]===FileHash[FileNameJoin[{output,"MixedMassComponentReuse.wl"}],"SHA256"]],
 "MixedMassRegions"->TrueQ[mixed["MixedRegionComponentReusable"]&&snapshot["ModelFingerprint"]===RGZWorkflow`Private`modelKey[]],
 "MixedEvidenceUnchanged"->And@@MapThread[(FileHash[#1,"SHA256"]===#2)&,{mixed["SourceFiles"],mixed["SourceSHA256"]}],
 "NAVSoftRemainder"->TrueQ[nav["BothSoftDifferencesPowerSuppressed"]],
 "NAVKernelUnchanged"->TrueQ[nav["SourceSHA256"]===FileHash[FileNameJoin[{probe,"NAV-conserved-kernel-sum.wxf"}],"SHA256"]],
 "BoxAVExternalSoftCancellation"->TrueQ[box["LeadingSoftCancellationVerified"]],
 "SoftAndUVRemainderBounds"->TrueQ[bounds["AllDegreesIntegrableNearD4"]],
 "BoundsKernelUnchanged"->TrueQ[bounds["NAVSourceSHA256"]===FileHash[FileNameJoin[{probe,"NAV-conserved-kernel-sum.wxf"}],"SHA256"]],
 "LandauUVWithLocalCounterterm"->TrueQ[landau["PoleDescriptionChecks"]["LandauM0UVWithCountertermZero"]],
 "LandauIR"->TrueQ[landau["PoleDescriptionChecks"]["LandauM0IRZero"]],
 "ScalelessReadWrite"->TrueQ[io["DisabledReadBecomesZero"]&&io["EnabledReadRetainsScalelessMaster"]]|>;
 passed=And@@Values[checks];
 result=<|"Status"->If[passed,"VerifiedOnStatedDomain","Incomplete"],"Checks"->checks,
 "BareGaugeDifferenceAfterIntegratedM0Limit"->If[passed,0,Missing["NotVerified"]],
 "SeparateUVAndIRGaugeDifferencesZero"->passed,
 "AmplitudeMSbarGaugeDifferenceZero"->passed,
 "CoefficientTableInterpretation"->If[passed,"The saved finite table was computed in Landau gauge; the same MSbar coefficients follow for every fixed positive alpha after the stated integrated M->0 limit. Individual graph coefficients remain gauge dependent.","Not verified"],
 "MSbarMeaning"->"Minimal subtraction of the distinguished UV pole of this on-shell amplitude. The D-dimensional gauge difference is zero, so its UV subtraction is zero. The saved Landau local Born-variation counterterm remains applicable; off-shell source Z factors are not inferred.",
 "RegionsIdentity"->"finite-M minus hard: box gives +alpha C_A g_s^2/(16 pi^2) (J_M-J_0) Born; AV/external gives its negative. NAV remainders scale as M^(D-3); the mixed two-point regions are independently zero.",
 "Conditions"->{RGZRevision`alpha>0,RGZWorkflow`Engine`M>0,RGZWorkflow`Engine`qqT<0,RGZWorkflow`Engine`m^2>0,RGZWorkflow`Engine`\[Mu]^2>0,RGZWorkflow`Engine`mG^4>0},
 "AdditionalConditions"->"Nondegenerate RGZ poles; no exceptional external transfer; native principal/conjugate pole prescription. Remainder bounds use a neighbourhood of D=4. Analytic continuation outside this domain requires its branch prescription to remain valid.",
 "Scope"->"Current colour-corrected conventional Nf=2 massless distinct-flavour qq scattering: gauge difference and integrated regulator limit, with amplitude-level MSbar. No PT result, finite-M gauge-invariance claim or production certificate update.",
 "MixedRemainderFile"->mixedRemainderFile,"MixedRemainderSHA256"->If[FileExistsQ[mixedRemainderFile],FileHash[mixedRemainderFile,"SHA256"],Missing["NotComputed"]],
 "EvidenceFiles"->files,"EvidenceSHA256"->(FileHash[#,"SHA256"]& /@ files)|>;
 rgzRevisionPut[result,FileNameJoin[{output,"OrderOfLimitsConclusion.wl"}]];
 KeyTake[result,{"Status","Checks","SeparateUVAndIRGaugeDifferencesZero","AmplitudeMSbarGaugeDifferenceZero"}]
]];

(* Source preparation reads the original job, never Session.wxf. The returned
   groups contain only the connections that actually depend on alpha or M. *)
rgzRevisionNAVGroups[project_String] := Catch[Module[
 {dir,source,jobFile,snapshot,packet,job,all={},dependent={},connection,attachment,attachmentPacket,key,groups,verified},
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 source=rgzRevisionInput[project,"NAVDirectory"];
 jobFile=rgzRevisionInput[project,"SymbolicJobFile"];
 snapshot=FileNameJoin[{dir,"native-NAV-source.wxf"}];
 If[FileExistsQ[snapshot],packet=Import[snapshot,"WXF"],
 job=Import[jobFile,"WXF"];packet=<|"NAVSource"->job["NAVSource"],"SourceFile"->jobFile,"SourceSHA256"->FileHash[jobFile,"SHA256"],"ModelFingerprint"->job["ModelFingerprint"],"MixedSourceHash"->job["MixedSourceHash"]|>;
 Export[snapshot,packet,"WXF"]];
 If[packet["SourceSHA256"]=!=FileHash[jobFile,"SHA256"],Throw[Failure["RevisionNAVSourceChanged",<||>],"rgzRevisionNAVGroupsStop"]];
 If[packet["ModelFingerprint"]=!=RGZWorkflow`Private`modelKey[],Throw[Failure["RevisionNAVModelChanged",<||>],"rgzRevisionNAVGroupsStop"]];
 Do[connection=Import[FileNameJoin[{source,"connection-"<>ToString[i]<>".wxf"}],"WXF"];
 attachmentPacket=Import[FileNameJoin[{source,"attachment-"<>ToString[i]<>".wxf"}],"WXF"];
 If[!TrueQ[RGZWorkflow`Private`navMatrixConnectionQ[connection]]||!TrueQ[RGZWorkflow`Private`navMatrixAttachmentQ[attachmentPacket,i,RGZWorkflow`Private`navMatrixAttachmentIdentity[connection,0]]],Throw[Failure["RevisionNAVTensorAttachmentLink",<|"Connection"->i|>],"rgzRevisionNAVGroupsStop"]];
 attachment=attachmentPacket["TransverseIntegrand"];
 AppendTo[all,attachment];If[!FreeQ[attachment,RGZWorkflow`Engine`\[Alpha]|RGZWorkflow`Engine`M],
 AppendTo[dependent,<|"Connection"->i,"Fields"->connection["Fields"]|>]],{i,73}];
 verified=Total[all]===packet["NAVSource"]["TransverseIntegrand"];
 If[!verified,Throw[Failure["RevisionNAVSourcePartition",<||>],"rgzRevisionNAVGroupsStop"]];
 key[row_]:={First[row["Fields"]],Sort[Replace[Rest[row["Fields"]],s_String/;MemberQ[{"A","xi"},s]:>"Gauge",{1}]]};
 groups=GatherBy[dependent,key];
 <|"Rows"->(<|"Family"->key[First[#]],"Connections"->Lookup[#,"Connection"]|>& /@ groups),
 "SourcePartitionVerified"->verified,"TensorAttachmentLinksVerified"->True,"SourceDirectory"->source|>
],"rgzRevisionNAVGroupsStop"];

rgzRevisionPrepareProbes[project_String] := Module[{dir,p,parts,packet,r},
 r=RGZWorkflow`Private`loadQuarkEngine[];If[FailureQ[r],Return[r]];
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];
 If[!DirectoryQ[dir],CreateDirectory[dir,CreateIntermediateDirectories->True]];
 p=TimeConstrained[RGZWorkflow`Private`engineEvaluation[RGZWorkflow`Engine`rgzQQProbeGraphs[dir,300]],300,$TimedOut];
 If[!AssociationQ[p],Return[Failure["RevisionProbeGeneration",<|"Cause"->p|>]]];
 p=RGZWorkflow`Private`engineEvaluation[RGZWorkflow`Engine`rgzQQNormalizeColours[MapAt[RGZWorkflow`Engine`RGZLoopNormalize,p,{{Key["Tree"]},{Key["AVAndBoxes"]},{Key["QuarkSelfEnergy"]}}]]];
 parts=RGZWorkflow`Engine`rgzQQClassify[p["AVAndBoxes"]];If[FailureQ[parts],Return[parts]];
 packet=<|"Tree"->p["Tree"],"Integrands"->parts,"QuarkSelfEnergy"->p["QuarkSelfEnergy"],"GaugeSymbol"->RGZWorkflow`Engine`\[Alpha],"RegulatorSymbol"->RGZWorkflow`Engine`M,
 "Source"->"Native FeynArts probe generator; no M substitution and no integral yet","GeneratorSHA256"->FileHash[FileNameJoin[{project,"Kernel","OneLoop","QuarkGraphs.wl"}],"SHA256"]|>;
 Export[FileNameJoin[{dir,"finite-M-integrands.wxf"}],packet,"WXF"];
 <|"Parts"->Keys[parts],"File"->FileNameJoin[{dir,"finite-M-integrands.wxf"}]|>
];

rgzRevisionAVWard[project_String] := Catch[Block[{FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[
 {dir,p,alpha,mass,lm,lp,j,tree,pred,rows={},source,r,inputFile,check,ff,result},
 rgzRevisionPut[<|"Status"->"Running"|>,FileNameJoin[{project,"Work","Results","IntegratedLimit","AVWardLastRun.wl"}]];
 (* A cache hit does not load the engine needed by the independent tree prediction. *)
 r=RGZWorkflow`Private`loadQuarkEngine[];If[FailureQ[r],Throw[r,"rgzRevisionAVWardStop"]];
 Do[r=rgzRevisionFiniteProbePart[project,name,RGZRevision`alpha,120];If[FailureQ[r],Throw[r,"rgzRevisionAVWardStop"]],{name,{"AV1","AV2"}}];
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];p=Import[FileNameJoin[{dir,"finite-M-integrands.wxf"}],"WXF"];
 alpha=RGZRevision`alpha;mass=RGZWorkflow`Engine`M;lm=-I Sqrt[alpha mass^4];lp=I Sqrt[alpha mass^4];j=(FeynCalc`A0[lm]-FeynCalc`A0[lp])/(lm-lp);
 tree=RGZWorkflow`Engine`rgzQQWardSimplify[p["Tree"]/.RGZWorkflow`Engine`\[Alpha]->0];
 pred=tree alpha FeynCalc`SMP["g_s"]^2*(-1/(2 FeynCalc`SUNN))/(16 Pi^2)*j;
 Block[{RGZWorkflow`Private`$config=Join[RGZWorkflow`Private`$config,<|"CacheDirectory"->FileNameJoin[{project,"Work","Cache","UVIRRetainedPV"}]|>],RGZWorkflow`Private`qqFFPVCache=<||>},
 Do[source=FileNameJoin[{dir,name<>"-general-alpha-finite-integrated.wxf"}];p=Import[source,"WXF"];r=p["Expression"];
 inputFile=FileNameJoin[{dir,name<>"-general-alpha-Ward-difference.wxf"}];Export[inputFile,<|"Amplitude"->(r-pred)/I,"OneLoop"->r-pred,"Fingerprint"->Hash[{"FiniteGeneralAVWard/1",r,pred},"SHA256"]|>,"WXF"];
 check=Block[{$Notebooks=False},RGZWorkflow`RGZQQFormFactors[900,"File"->inputFile,"LoopOrder"->1,"ReduceTensorIntegrals"->True,"CoefficientSeconds"->120]];
 If[FailureQ[check],Throw[check,"rgzRevisionAVWardStop"]];ff=RGZWorkflow`RGZResult["QQFormFactors"];
 AppendTo[rows,<|"Part"->name,"GeneralAlphaFiniteMWardDifferenceZero"->(ff["Rows"]==={}),"ResidualFormFactorsFile"->ff["File"],"SourceFile"->source,"SourceSHA256"->FileHash[source,"SHA256"]|>],{name,{"AV1","AV2"}}]];
 result=<|"Rows"->rows,"PredictedCoefficientRelativeToBorn"->alpha FeynCalc`SMP["g_s"]^2*(-1/(2 FeynCalc`SUNN))/(16 Pi^2)*j,"Gauge"->alpha,"RegulatorMass"->mass,"RetentionScope"->"ReadEvaluateWrite","Scope"->"Both native AV gauge-minus-Landau integrals at finite M and symbolic alpha, before the M limit"|>;
 rgzRevisionPut[result,FileNameJoin[{project,"Work","Results","IntegratedLimit","AVGeneralAlphaFiniteMWard.wl"}]];
 rgzRevisionPut[<|"Status"->"Complete","EvidenceSHA256"->FileHash[FileNameJoin[{project,"Work","Results","IntegratedLimit","AVGeneralAlphaFiniteMWard.wl"}],"SHA256"]|>,FileNameJoin[{project,"Work","Results","IntegratedLimit","AVWardLastRun.wl"}]];
 <|"AV1"->rows[[1]]["GeneralAlphaFiniteMWardDifferenceZero"],"AV2"->rows[[2]]["GeneralAlphaFiniteMWardDifferenceZero"]|>
]],"rgzRevisionAVWardStop",Function[{cause,tag},rgzRevisionPut[<|"Status"->"Stopped","Cause"->cause|>,FileNameJoin[{project,"Work","Results","IntegratedLimit","AVWardLastRun.wl"}]];cause]];

rgzRevisionShowPoleTable[project_String] := Module[{p},
 p=Get[FileNameJoin[{project,"Work","Results","IntegratedLimit","GeneralGaugePoleTable.wl"}]];
 Grid[Prepend[(Lookup[#,{"Part","UV","IR"}]& /@ p["Rows"]),
 {"Contribution","UV coefficient","IR coefficient"}],Frame->All,Alignment->Left]
];

(* Recompute the native box routing and colour proof rather than shipping author records. *)
rgzRevisionBoxChecks[project_String] := Module[
 {r,dir,src,p,rows,difference,b,n,c,traces,coeff,expected,res,norm,colour,q,k1,k2,k3,k4,vector,routing,raw,ch,middle,props,wr,name,i,expectedMomenta},
 r=RGZWorkflow`Private`loadQuarkEngine[];If[FailureQ[r],Return[r]];
 dir=FileNameJoin[{project,"Work","Cache","FiniteMProbe"}];src=FileNameJoin[{dir,"finite-M-integrands.wxf"}];
 p=Import[src,"WXF"];
 rows=Table[rgzRevisionBoxWard[p["Integrands"][name],name],{name,{"Box1","Box2"}}];
 If[AnyTrue[rows,FailureQ],Return[First[Select[rows,FailureQ]]]];
 difference=FeynCalc`SUNSimplify[rows[[2]]["CommonColourFactor"]-rows[[1]]["CommonColourFactor"],FeynCalc`SUNNToCACF->False];
 b=FeynCalc`FCI[{FeynCalc`SUNFDelta[RGZWorkflow`Engine`qqC3,RGZWorkflow`Engine`qqC1] FeynCalc`SUNFDelta[RGZWorkflow`Engine`qqC4,RGZWorkflow`Engine`qqC2],FeynCalc`SUNFDelta[RGZWorkflow`Engine`qqC3,RGZWorkflow`Engine`qqC2] FeynCalc`SUNFDelta[RGZWorkflow`Engine`qqC4,RGZWorkflow`Engine`qqC1]}];
 c=difference/FeynCalc`SMP["g_s"]^4;n=FeynCalc`SUNN;
 traces=FeynCalc`SUNSimplify[c #,FeynCalc`SUNNToCACF->False]& /@ b;
 coeff=Cancel /@ {(n traces[[1]]-traces[[2]])/(n(n^2-1)),(n traces[[2]]-traces[[1]])/(n(n^2-1))};
 expected={1/4,-n/4};res=FeynCalc`SUNSimplify[Expand[c-expected.b],FeynCalc`SUNNToCACF->False];
 norm=Cancel[Together[FeynCalc`SUNSimplify[Expand[res FeynCalc`ComplexConjugate[res]],FeynCalc`SUNNToCACF->False]]];
 colour=<|"Rows"->(KeyTake[#,{"Part","CommonColourFactor","TensorReconstructionVerified","DdimensionalWardLines"}]& /@ rows),"CommonDifference"->difference,"ColourFlowCoefficients"->coeff,"ExpectedColourFlowCoefficients"->expected,"ReconstructionNorm"->norm,"ColourIdentityVerified"->TrueQ[coeff===expected&&norm===0],"SourceFile"->src,"SourceSHA256"->FileHash[src,"SHA256"],"Scope"->"Native box colour factors, independent of the soft integral"|>;
 q=RGZWorkflow`Engine`q;k1=RGZWorkflow`Engine`qqK1;k2=RGZWorkflow`Engine`qqK2;k3=RGZWorkflow`Engine`qqK3;k4=RGZWorkflow`Engine`qqK4;
 vector[v_]:=Expand[(v/.FeynCalc`Momentum[x_,___]:>x)/.k4->k1+k2-k3];
 routing=Table[raw=p["Integrands"][name];ch=DeleteDuplicates[Cases[raw,_Dot,Infinity]];
 ch=SortBy[ch,FirstPosition[{k3,k4},#[[1,1]]/.FeynCalc`Momentum[x_,___]:>x]&];
 expectedMomenta=If[name==="Box1",{k1-q,q+k2},{q,q+k2-k3}];
 middle=Table[vector[First[Cases[ch[[i,3]],FeynCalc`DiracGamma[v_,D]:>v,{0,Infinity}]]],{i,2}];
 props=Cases[raw,FeynCalc`PropagatorDenominator[m_,a_]:>{vector[m],a},Infinity];wr=rows[[If[name==="Box1",1,2]]];
 <|"Part"->name,"MasslessExternalChains"->AllTrue[ch,#[[1,2]]===0&&#[[-1,2]]===0&],"MiddleMomentaMatch"->And@@MapThread[Expand[#1-#2]===0&,{middle,expectedMomenta}],"MasslessQuarkPropagatorsMatch"->Length[props]===2&&AllTrue[props,#[[2]]===0&&AnyTrue[expectedMomenta,Function[v,Expand[v-#[[1]]]===0||Expand[v+#[[1]]]===0]]&],"TensorReconstructionVerified"->wr["TensorReconstructionVerified"],"DdimensionalWardLines"->wr["DdimensionalWardLines"]|>,{name,{"Box1","Box2"}}];
 rgzRevisionPut[colour,FileNameJoin[{project,"Work","Results","IntegratedLimit","BoxWardColour.wl"}]];
 rgzRevisionPut[<|"Rows"->routing,"SourceFile"->src,"SourceSHA256"->FileHash[src,"SHA256"]|>,FileNameJoin[{project,"Work","Results","IntegratedLimit","BoxTwoPointWardRouting.wl"}]];
 <|"ColourIdentityVerified"->colour["ColourIdentityVerified"],"RoutingVerified"->AllTrue[routing,And@@Flatten[Values[KeyDrop[#,"Part"]]]&]|>
];
(* Save explicit inputs in the completed fixed-gauge session before restarting. *)
rgzRevisionSaveInputs[project_String] := Module[{fixed,ms,uv,gauge,nav,r,files,out},
 fixed=RGZWorkflow`RGZResult["QQ"];ms=RGZWorkflow`RGZResult["QQMSbar"];uv=RGZWorkflow`RGZResult["QQUVIR"];
 If[!AllTrue[{fixed,ms,uv},AssociationQ],Return[Failure["IntegratedLimitSourceResultsRequired",<|"Action"->"Complete the fixed Landau amplitude, UV/IR and MSbar first."|>]]];
 If[fixed["Gauge"]=!=0||fixed["RegulatorMass"]=!=0,Return[Failure["IntegratedLimitLandauSourceRequired",<||>]]];
 If[!FileExistsQ[FileNameJoin[{project,"Work","Results","SymbolicGaugeJob.wl"}]],Return[Failure["IntegratedLimitSymbolicJobRequired",<|"Action"->"Save the symbolic-gauge job pointer in Start Here section 6."|>]]];
 gauge=Get[FileNameJoin[{project,"Work","Results","SymbolicGaugeJob.wl"}]];
 r=RGZWorkflow`RGZNAVSum[300,"QuarkMass"->0];If[FailureQ[r],Return[r]];
 nav=DirectoryName[r["File"]];
 out=<|"FixedDirectory"->fixed["Directory"],"SymbolicJobFile"->FileNameJoin[{gauge["Directory"],"job.wxf"}],"NAVDirectory"->nav,"MSbarFile"->ms["File"],"UVIRFile"->uv["File"]|>;
 files={FileNameJoin[{fixed["Directory"],"bare-amplitude.wxf"}],out["SymbolicJobFile"],FileNameJoin[{nav,"result.wxf"}],ms["File"],uv["File"]};
 If[!AllTrue[files,FileExistsQ],Return[Failure["IntegratedLimitInputFilesRequired",<|"Missing"->Select[files,!FileExistsQ[#]&]|>]]];
 rgzRevisionPut[out,FileNameJoin[{project,"Work","Results","IntegratedLimitInputs.wl"}]];
 If[!DirectoryQ[FileNameJoin[{project,"Work","Results","IntegratedLimit"}]],CreateDirectory[FileNameJoin[{project,"Work","Results","IntegratedLimit"}]]];
 out
];
