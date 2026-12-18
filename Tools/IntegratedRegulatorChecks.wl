(* SPDX-License-Identifier: GPL-3.0-or-later *)
(* Supplementary checks for the manuscript. Explicit source directories; no Session restore.
   Run after the native Ward kernels and retained hard integrals have been computed.
   These checks do not update the production certificate. *)
Begin["RGZRevisionChecks`"];

Global`rgzRevisionUniformBounds[probe_String,output_String] := Block[{$Assumptions=True},Module[{source,p,k,nav,t,l,b,ct,box,rows,f,rule,n,den,exps,local,result,name,end,x,y,z,h,a,m2,u2,g4,P,r,c,h0,D,other,delta,ratio,factorVerified},
source=FileNameJoin[{probe,"NAV-conserved-kernel-sum.wxf"}];
If[!FileExistsQ[source],Return[Failure["NAVConservedKernelRequired",<|"File"->source|>]]];
If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
p=Import[source,"WXF"]; p=p/.(s_Symbol /; SymbolName[Unevaluated[s]]==="D"):>D;
k=p["Expression"]/.{RGZRevision`q2->x,RGZRevision`pq->v,RGZRevision`p2->z,RGZWorkflow`Engine`M^4->h,RGZWorkflow`Engine`\[Alpha]->a,RGZWorkflow`Engine`m^2->m2,RGZWorkflow`Engine`\[Mu]^2->u2,RGZWorkflow`Engine`mG^4->g4};
k=Cancel[Together[k/.v->(y-z-x)/2]];
nav=Cancel[Together[k-(k/.h->0)]];

t[w_]:=(w-u2)/((w-m2)(w-u2)+g4);l[w_]:=a/(w^2+a h);
b=l[x]t[y]+t[x]l[y]+(x-((y-z-x)/2)^2/z)/(D-1)(l[x]l[y]-l[x]t[y]/y-t[x]l[y]/x);
ct=a t[z](1/(x^2+a h)-1/x^2+1/(y^2+a h)-1/y^2);
box=Cancel[Together[b-(b/.h->0)-ct]];
rows={};
Do[
 f=If[name==="NAV",nav,box];
 Do[
 rule=If[end===1,{x->-r^2,y->-P^2-r^2-2P r c,z->-P^2},{y->-r^2,x->-P^2-r^2-2P r c,z->-P^2}];
 n=Expand[Numerator[f]/.rule];den=Factor[Denominator[f]/.rule];
 exps=First/@CoefficientRules[n,{r,h}];
 local=Simplify[Cancel[den/(r^4(r^4+a h))]];
 other=P^2+r^2+2P r c; delta[w_]:=w^2+(m2+u2)w+m2 u2+g4;
 ratio=Cancel[local/((D-1)P^2 other^2(other^2+a h)delta[P^2]delta[r^2]delta[other])];
 factorVerified=NumberQ[ratio]&&TrueQ[ratio!=0];
 AppendTo[rows,<|"Sector"->name,"Endpoint"->end,"NumeratorDivisibleByRH"->TrueQ[And@@(#[[1]]>=1&&#[[2]]>=1&/@exps)],"LowestRPower"->Min[exps[[All,1]]],"LowestHPower"->Min[exps[[All,2]]],"DenominatorLocalRemainingFactor"->local,"PositiveDenominatorFactorsVerified"->factorVerified,"DenominatorFactorPrefactor"->ratio,"ScaledNumerator"->Cancel[n/(r h)],"Domain"->{0<=r<=P/4,-1<=c<=1,0<=h<=h0,P>0,a>0,m2>0,u2>0,g4>0},"UniformLocalBound"->"C h/[r^3(r^4+a h)] <= C/(a r^3); remaining denominator factors bounded away from zero"|>];
 Print[name," endpoint ",end," r,h >= ",Min[exps[[All,1]]],",",Min[exps[[All,2]]]];
 ,{end,2}];
 n=Expand[Numerator[f]/.{x->-r^2,y->-P^2-r^2-2P r c,z->-P^2}];den=Expand[Denominator[f]/.{x->-r^2,y->-P^2-r^2-2P r c,z->-P^2}];
 AppendTo[rows,<|"Sector"->name,"Region"->"UVTail","NumeratorRMax"->Exponent[n,r],"DenominatorRMax"->Exponent[den,r],"KernelDegree"->Exponent[n,r]-Exponent[den,r],"NumeratorDivisibleByH"->TrueQ[Min[(First/@CoefficientRules[n,{h}])[[All,1]]]>=1],"UniformTailBound"->"C h/r^8 <= C h0/r^8 for r>=R>2P, with R also larger than fixed mass scales"|>];
 Print[name," UV degree ",Exponent[n,r]-Exponent[den,r]];
,{name,{"NAV","BoxSubtracted"}}];
result=<|"Rows"->rows,"AllLocalNumeratorFactorsVerified"->And@@Cases[rows,a_Association/;KeyExistsQ[a,"NumeratorDivisibleByRH"]:>a["NumeratorDivisibleByRH"]],"SourceFile"->source,"SourceSHA256"->FileHash[source,"SHA256"],"Majorant"->"C[1_{|q|<P/4}/|q|^3 + 1_{|q+p|<P/4}/|q+p|^3 + 1_compact + 1_{|q|>R}/|q|^8]","IntegrableDimensionStrip"->"3<Re D<8 (locally near D=4)","MiddleRegion"->"Compact set excluding both endpoint balls; Euclidean denominators strictly positive, numerator divisible by h, hence uniformly O(h)","Conditions"->"Fixed positive a,m2,u2,g4,P; compact D-neighborhood avoiding D=1; no physical-threshold continuation asserted","NotCovered"->{"Mixed self-energy tadpole/bubble uniform bounds","Full amplitude rather than gauge difference","Unrestricted physical threshold/branch continuation"}|>;
result=Append[result,"Status"->If[TrueQ[result["AllLocalNumeratorFactorsVerified"]] && And@@Lookup[Select[rows,KeyExistsQ[#,"Endpoint"]&],"PositiveDenominatorFactorsVerified"] && And@@(TrueQ[#["KernelDegree"]<=-8 && #["NumeratorDivisibleByH"]]& /@ Select[rows,KeyExistsQ[#,"KernelDegree"]&]),"VerifiedOnStatedDomain","Incomplete"]];
Put[result,FileNameJoin[{output,"UniformKernelBounds.wl"}]];
KeyTake[result,{"Status","AllLocalNumeratorFactorsVerified","IntegrableDimensionStrip","NotCovered"}]

]];

Global`rgzRevisionIndependentPoles[probe_String,output_String] := Block[
 {$Assumptions=True,FeynCalc`$KeepLogDivergentScalelessIntegrals=True},Module[
 {hard,source,p,expr,masters,uv,ep,dim,coeff,k,x,y,z,h,a,m2,u2,g4,P,c,vv,r,lead,avg,t,gs,navuv,ir,rows,result,normalization,rm,rp,mixedIR},
 source=FileNameJoin[{probe,"NAV-conserved-kernel-sum.wxf"}];
 hard=FileNameJoin[{probe,"Full-hard-retained-unmerged.wxf"}];
 If[!And@@(FileExistsQ /@ {source,hard}),Return[Failure["RetainedHardInputsRequired",<|"Files"->{source,hard}|>]]];
 If[!MemberQ[$Packages,"FeynCalc`"],Return[Failure["FeynCalcRequired",<||>]]];
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 p=Import[hard,"WXF"];expr=p["Parts"]["MixedSelf"];
 masters=DeleteDuplicates[Cases[expr,v_/;MemberQ[{FeynCalc`A0,FeynCalc`B0,FeynCalc`C0,FeynCalc`D0,FeynCalc`PaVe},Head[v]]:>v,Infinity]];
 normalization=FeynCalc`PaVeUVPart[FeynCalc`B0[Global`t,1,2]]/.(s_Symbol/;SymbolName[Unevaluated[s]]==="D"):>4-2ep;
 If[!TrueQ[Limit[ep normalization,ep->0]===1],Return[Failure["UVNormalizationProbeFailed",<||>]]];
 uv=TimeConstrained[FeynCalc`PaVeUVPart /@ masters,180,$TimedOut];
 If[!FreeQ[uv,$TimedOut|FeynCalc`PaVeUVPart],Return[Failure["MixedUVUnresolved",<||>]]];
 coeff=expr/.Thread[masters->uv];
 coeff=coeff/.(s_Symbol/;SymbolName[Unevaluated[s]]==="D"):>4-2ep;
 coeff=TimeConstrained[FullSimplify[Limit[ep coeff,ep->0]],180,$TimedOut];
 p=Import[source,"WXF"];k=p["Expression"]/.{RGZRevision`q2->x,RGZRevision`pq->(y-z-x)/2,RGZRevision`p2->z,RGZWorkflow`Engine`M^4->h,RGZWorkflow`Engine`\[Alpha]->a,RGZWorkflow`Engine`m^2->m2,RGZWorkflow`Engine`\[Mu]^2->u2,RGZWorkflow`Engine`mG^4->g4};
 k=k/.(s_Symbol/;SymbolName[Unevaluated[s]]==="D"):>dim;
 k=Cancel[Together[k/.h->0]];
 lead=TimeConstrained[FullSimplify[Limit[(k/.{x->-1/vv^2,y->-P^2-1/vv^2-2P c/vv,z->-P^2})/vv^4,vv->0]],180,$TimedOut];
 If[!FreeQ[{coeff,lead},$TimedOut|_Limit],Return[Failure["IndependentPoleExtractionIncomplete",<||>]]];
 avg=Expand[lead]/.{c^4->3/(dim(dim+2)),c^2->1/dim,c->0};
 t=(-P^2-u2)/((P^2+m2)(P^2+u2)+g4);gs=FeynCalc`SMP["g_s"];
 navuv=FullSimplify[2 I avg/(16Pi^2 gs t)/.dim->4];
 ir=Table[expr=Cancel[Together[k/.If[i===1,{x->-r^2,y->-P^2-r^2-2P r c,z->-P^2},{y->-r^2,x->-P^2-r^2-2P r c,z->-P^2}]]];Exponent[Numerator[expr],r,Min]-Exponent[Denominator[expr],r,Min],{i,2}];
 rm=(RGZWorkflow`Engine`m^2+RGZWorkflow`Engine`\[Mu]^2)/2-I Sqrt[RGZWorkflow`Engine`mG^4-(RGZWorkflow`Engine`m^2-RGZWorkflow`Engine`\[Mu]^2)^2/4];
 rp=(RGZWorkflow`Engine`m^2+RGZWorkflow`Engine`\[Mu]^2)/2+I Sqrt[RGZWorkflow`Engine`mG^4-(RGZWorkflow`Engine`m^2-RGZWorkflow`Engine`\[Mu]^2)^2/4];
 mixedIR=Sort[masters]===Sort[{FeynCalc`A0[rm],FeynCalc`A0[rp],FeynCalc`B0[RGZWorkflow`Engine`qqT,0,0],FeynCalc`B0[RGZWorkflow`Engine`qqT,0,rm],FeynCalc`B0[RGZWorkflow`Engine`qqT,0,rp]}];
 rows={<|"Part"->"MixedSelf","UVRelativeToBorn"->coeff,"ExpectedUV"->-RGZRevision`alpha FeynCalc`SUNN gs^2/(32Pi^2),"UVVerified"->TrueQ[FullSimplify[coeff+RGZRevision`alpha FeynCalc`SUNN gs^2/(32Pi^2)]===0],"MasterInventory"->masters,"IRFiniteMasterInventoryVerified"->mixedIR,"IR"->If[mixedIR,0,Missing["UnverifiedInventory"]]|>,
 <|"Part"->"NAV1AndNAV2","UVRelativeToBorn"->navuv,"SinglePlacementUV"->navuv/2,"UVVerified"->TrueQ[FullSimplify[navuv-3 a FeynCalc`SUNN gs^2/(32Pi^2)]===0],"HardEndpointDegrees"->ir,"IRLocallyIntegrable"->And@@(TrueQ[#> -4]& /@ ir)|>};
 result=<|"Status"->If[And@@Lookup[rows,"UVVerified"]&&TrueQ[mixedIR]&&TrueQ[rows[[2]]["IRLocallyIntegrable"]],"VerifiedOnStatedDomain","Incomplete"],"Rows"->rows,"AngularLogCoefficient"->lead,"AngularAverage"->avg,"SourceFiles"->{hard,source},"SourceSHA256"->(FileHash[#,"SHA256"]& /@ {hard,source}),"PlacementScope"->"Opposite NAV placement uses exchange of the two massless external currents, not a second native graph generation.","IRScope"->"NAV endpoint integrability and exact mixed inventory {A0(r-),A0(r+),B0(t,0,0),B0(t,0,r-),B0(t,0,r+)} at t<0, positive RGZ parameters, nondegenerate prescribed poles. No exceptional/threshold continuation asserted.","NotCovered"->"A uniform finite-M mixed-sector remainder bound or physical-threshold continuation."|>;
 result=result/.a->RGZRevision`alpha; Put[result,FileNameJoin[{output,"IndependentClassPoles.wl"}]];KeyTake[result,{"Status","Rows","PlacementScope","IRScope"}]
]];

Global`rgzRevisionLandauReference[project_String,probe_String,navdir_String,output_String] := Block[{$Assumptions=True},Module[
 {model,probeFile,attachments,mod,couplings,vertices,fieldQ,bVertices,tauVertices,tauChecks,regQ,landau,vertexM,probeRows,probePacket,navRows,packet,v,result,inventory,inventoryFile},
 model=FileNameJoin[{project,"Models","RGZ_W2.6.mod"}];probeFile=FileNameJoin[{probe,"finite-M-integrands.wxf"}];
 If[!And@@(FileExistsQ /@ {model,probeFile})||!DirectoryQ[navdir],Return[Failure["LandauReferenceInputsRequired",<||>]]];
 inventoryFile=FileNameJoin[{navdir,"result.wxf"}];
 If[!FileExistsQ[inventoryFile],Return[Failure["NativeNAVInventoryRequired",<||>]]];
 inventory=Import[inventoryFile,"WXF"];
 If[!IntegerQ[inventory["ConnectionCount"]]||inventory["ConnectionCount"]<=0,Return[Failure["NativeNAVInventoryRequired",<||>]]];
 attachments=Table[FileNameJoin[{navdir,"attachment-"<>ToString[i]<>".wxf"}],{i,inventory["ConnectionCount"]}];
 If[!And@@(FileExistsQ /@ attachments),Return[Failure["NativeNAVAttachmentsRequired",<|"Missing"->Select[attachments,!FileExistsQ[#]&]|>]]];
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
mod=ToExpression[Import[model,"Text"],InputForm,HoldComplete];
couplings=Cases[mod,HoldPattern[Equal[lhs_,rhs_]]/;SymbolName[Head[lhs]]==="C":>{List@@lhs,rhs},Infinity];
vertices=Select[couplings,Length[First[#]]>=3&];
fieldQ[expr_,index_]:=MatchQ[expr,Global`S[index,___]|-Global`S[index,___]];
bVertices=Select[vertices,AnyTrue[First[#],fieldQ[#,3]&]&];
tauVertices=Select[vertices,AnyTrue[First[#],fieldQ[#,2]&]&];
tauChecks=Map[Function[v,<|"Fields"->First[v],"TauCount"->Count[First[v],x_/;fieldQ[x,2]],"XiCount"->Count[First[v],x_/;fieldQ[x,1]],"ExactlyOneTauAtLeastOneXi"->(Count[First[v],x_/;fieldQ[x,2]]===1&&Count[First[v],x_/;fieldQ[x,1]]>=1)|>],tauVertices];
regQ[e_]:=!FreeQ[e,s_Symbol/;MemberQ[{"M","M4"},SymbolName[Unevaluated[s]]]];
landau[e_]:=e/.{s_Symbol/;MemberQ[{"\[Alpha]","alpha","xiGauge"},SymbolName[Unevaluated[s]]]:>0,s_Symbol/;MemberQ[{"\[Rho]","rho"},SymbolName[Unevaluated[s]]]:>0};
vertexM=Select[vertices,regQ[Last[#]]&];
probePacket=Import[probeFile,"WXF"];
probeRows=Map[Function[key,v=landau[probePacket["Integrands"][key]];<|"Part"->key,"RegulatorPresentAfterLandau"->regQ[v],"Leaves"->LeafCount[v]|>],Keys[probePacket["Integrands"]]];
AppendTo[probeRows,<|"Part"->"QuarkSelfEnergy","RegulatorPresentAfterLandau"->regQ[landau[probePacket["QuarkSelfEnergy"]]]|>];
AppendTo[probeRows,<|"Part"->"Tree","RegulatorPresentAfterLandau"->regQ[landau[probePacket["Tree"]]]|>];
navRows=Table[packet=Import[attachments[[i]],"WXF"];v=landau[packet["TransverseIntegrand"]];<|"Connection"->i,"RegulatorPresentAfterLandau"->regQ[v]|>,{i,Length[attachments]}];
result=<|"VertexCount"->Length[vertices],"BInteractionVertices"->Length[bVertices],"TauVertices"->tauChecks,"AllTauInteractionsSupplyXi"->(Length[tauChecks]>0&&And@@Lookup[tauChecks,"ExactlyOneTauAtLeastOneXi"]),"RegulatorDependentInteractionVertices"->Length[vertexM],"ProbeRows"->probeRows,"AllProbeIntegrandsMIndependent"->AllTrue[probeRows,!#["RegulatorPresentAfterLandau"]&],"NAVRows"->navRows,"AllNAVAttachmentsMIndependent"->AllTrue[navRows,!#["RegulatorPresentAfterLandau"]&],"PropagatorScope"->"At alpha=0 M-dependent covariances can remain in bb, b-tau, tau-tau; b has no interaction vertex. Xi connects only to b/tau. Physical external quarks have no b,tau,xi endpoints.","CountingArgument"->"Every tau interaction supplies >=1 xi but only one tau. With no b interactions, every xi endpoint needs a tau endpoint. A tau-tau line would require N_tau>=N_xi+2I_tautau (tau-to-other-field lines add nonnegative endpoints), incompatible with N_xi>=N_tau. Thus I_tautau=0 in any graph with physical external quarks. All remaining propagators and vertices are M-independent at alpha=0.","Conditions"->{"Physical source rho=0","No external b,tau,xi","The local model vertices and mixed covariance specified in RGZ_W2.6","No change to UV/IR and branch prescription"},"NotAsserted"->"Individual unphysical propagators are all M-independent; reference-gauge equality alone supplies no new proof of the general-gauge difference limit"|>;
result=Append[result,"Status"->If[result["BInteractionVertices"]===0&&TrueQ[result["AllTauInteractionsSupplyXi"]]&&result["RegulatorDependentInteractionVertices"]===0&&TrueQ[result["AllProbeIntegrandsMIndependent"]]&&TrueQ[result["AllNAVAttachmentsMIndependent"]],"VerifiedOnStatedDomain","Incomplete"]];
result=Join[result,<|"NAVAttachmentCount"->Length[attachments],"SourceFiles"->Join[{model,probeFile,inventoryFile},attachments],"SourceSHA256"->(FileHash[#,"SHA256"]& /@ Join[{model,probeFile,inventoryFile},attachments])|>];
Put[result,FileNameJoin[{output,"LandauRegulatorIndependence.wl"}]];
KeyTake[result,{"Status","VertexCount","BInteractionVertices","AllTauInteractionsSupplyXi","RegulatorDependentInteractionVertices","AllProbeIntegrandsMIndependent","AllNAVAttachmentsMIndependent","NAVAttachmentCount"}]

]];

(* Read only the supplementary evidence just computed; check its actual sources. *)
Global`rgzRevisionSupplementaryConclusion[output_String] := Module[{names,records,checks,sources,hashes,result},
 names={"IndependentClassPoles.wl","UniformKernelBounds.wl","LandauRegulatorIndependence.wl","MixedRemainderControl.wl"};
 If[!And@@(FileExistsQ[FileNameJoin[{output,#}]]& /@ names),Return[Failure["SupplementaryChecksRequired",<|"Files"->names|>]]];
 records=Get[FileNameJoin[{output,#}]]& /@ names;
 checks=AssociationThread[names,Map[Function[p,
 sources=If[KeyExistsQ[p,"SourceFiles"],p["SourceFiles"],{p["SourceFile"]}];
 hashes=If[ListQ[p["SourceSHA256"]],p["SourceSHA256"],{p["SourceSHA256"]}];
 MemberQ[{"VerifiedOnStatedDomain","MixedRemainderControlledOnStatedDomain"},p["Status"]]&&If[KeyExistsQ[p,"RemainderTheorem"],TrueQ[Lookup[p["Checks"],"DimensionalPoleLocationsIndependentOfEta",False]],True]&&And@@(FileExistsQ /@ sources)&&TrueQ[(FileHash[#,"SHA256"]& /@ sources)===hashes]],records]];
 result=<|"Status"->If[And@@Values[checks],"SupplementaryChecksVerifiedOnStatedDomain","Incomplete"],"Checks"->checks,"Scope"->"Independent mixed/NAV poles; NAV/subtracted-box uniform majorant; Landau reference regulator independence; exact mixed-master remainder control. Read together with the original Ward, mixed-region, hard-sum and UV/IR checks.","StillNotEstablishedHere"->"Unrestricted threshold continuation; uniform alpha or singular-mass limits; a new full-amplitude recomputation or production certification."|>;
 Put[result,FileNameJoin[{output,"SupplementaryConclusion.wl"}]];result
];


(* Exact two-point endpoint representation. For s=-T<0,
 F(x)=b+(a-b+T)x-T x^2=T L^2 u(1-u), u=(x-rMinus)/L.
 The branches are continued from positive masses, not split by PowerExpand.
 B=Gamma[eps] L (T L^2)^(-eps) [Beta[1-eps,1-eps]
       -Beta[u0,1-eps,1-eps]-Beta[v1,1-eps,1-eps]].
 Endpoint tails are eta^(1-eps) times analytic functions. Keeping hard
 order 2 and endpoint-analytic order 1 leaves O(eta^(3-Re eps)) before
 multiplication by a coefficient bounded by eta^-2. *)
(* Check that the dimensional singularities of the actual raw coefficients
   do not move toward epsilon=0 as eta->0. No coefficient expansion is used. *)
rgzMixedDimensionPoles[raw_Association,cache_String,output_String] := Module[
 {key,indexFile,index,item,packet,co,candidates,rows={},file,sha,result,dimensionQ},
 key=Hash[{"QQRawMassInputs/1",raw["SourceFingerprint"],raw["MixedSourceHash"],raw["PreLimitPairsSHA256"]},"SHA256"];
 indexFile=FileNameJoin[{cache,"qq-raw-mass-inputs-"<>IntegerString[key,16,64],"index.wxf"}];
 If[!FileExistsQ[indexFile],Return[Failure["RawMixedInputIndexRequired",<|"File"->indexFile|>]]];
 index=Import[indexFile,"WXF"];
 If[index["Key"]=!=key||index["SourceSHA256"]=!=raw["PreLimitPairsSHA256"]||Length[index["Items"]]=!=raw["ExpectedPairs"],Return[Failure["RawMixedInputIndexMismatch",<||>]]];
 dimensionQ[e_]:=!FreeQ[e,s_Symbol/;MemberQ[{"D","dim"},SymbolName[Unevaluated[s]]]];
 Do[file=item["File"];Print["Mixed dimensional poles: pair ",item["Index"]," / ",Length[index["Items"]]];
 If[!FileExistsQ[file],Return[Failure["RawMixedPairRequired",<|"File"->file|>]]];
 sha=FileHash[file,"SHA256"];If[sha=!=item["SHA256"],Return[Failure["RawMixedPairChanged",<|"File"->file|>]]];
 packet=Import[file,"WXF"];
 If[packet["Key"]=!=Hash[{key,item["Index"]},"SHA256"],Return[Failure["RawMixedPairKeyMismatch",<||>]]];
 co=packet["Pair"][[2]];
 candidates=DeleteDuplicates[Cases[co,Power[b_,n:(_Integer|_Rational)]/;(!(IntegerQ[n]&&n>=0)&&dimensionQ[b]&&!FreeQ[b,RGZWorkflow`Engine`M]):>HoldForm[Power[b,n]],Infinity]];
 AppendTo[rows,<|"Index"->item["Index"],"MixedDimensionalMassDenominators"->candidates,"DimensionalPoleLocationsIndependentOfEta"->(candidates==={}),"SourceFile"->file,"SourceSHA256"->sha|>];
 Clear[packet,co],{item,index["Items"]}];
 result=<|"Status"->If[And@@Lookup[rows,"DimensionalPoleLocationsIndependentOfEta"],"DimensionalPoleSeparationVerified","Incomplete"],"Rows"->rows,"IndexFile"->indexFile,"IndexSHA256"->FileHash[indexFile,"SHA256"],"SourceFiles"->Prepend[Lookup[rows,"SourceFile"],indexFile],"SourceSHA256"->Prepend[Lookup[rows,"SourceSHA256"],FileHash[indexFile,"SHA256"]],"Method"->"Inspect all denominator and fractional-power bases of each original coefficient for simultaneous D and regulator-mass dependence. Such dependence is not assumed absent."|>;
 Put[result,FileNameJoin[{output,"MixedDimensionalPoles.wl"}]];result
];

Global`rgzRevisionMixedRemainder[mixedFile_String,output_String,dimensionalFile_:Automatic] := Block[{$Assumptions=True},Module[
 {reuse,files,region,raw,rows,masters,smallIDs,checkpointFiles,checkpoints,ids,eta,hh,xx,yy,zz,tt,bb,ll,kk,ep,dd,u,v,x,L,rMinus,rPlus,F,tail,tailDerivative,
 logDerivative,g0,g1,expected,oneChecks,bothChecks,algebra,inventory,checks,result,sourceFiles,sourceHashes,convert,classify,smallQ,fixedQ,canonical,rm,rp,kind,point,
 checkpointIndices,coefficientChecks,dimensionPoles},
 If[!FileExistsQ[mixedFile],Return[Failure["MixedRegionEvidenceRequired",<|"File"->mixedFile|>]]];
 reuse=Get[mixedFile];
 If[!TrueQ[reuse["MixedRegionComponentReusable"]],Return[Failure["MixedRegionEvidenceIncomplete",<||>]]];
 files=reuse["SourceFiles"];
 If[!ListQ[files]||Length[files]<3||!And@@(FileExistsQ /@ files),Return[Failure["MixedRegionSourceFilesRequired",<||>]]];
 Print["Mixed remainder: checking the original source files"];
 If[!TrueQ[(FileHash[#,"SHA256"]& /@ files)===reuse["SourceSHA256"]],Return[Failure["MixedRegionSourcesChanged",<||>]]];
 region=Import[files[[1]],"WXF"];raw=Import[files[[2]],"WXF"];rows=raw["Rows"];
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 dimensionPoles=If[dimensionalFile===Automatic,rgzMixedDimensionPoles[raw,DirectoryName[DirectoryName[files[[2]]]],output],If[StringQ[dimensionalFile]&&FileExistsQ[dimensionalFile],Get[dimensionalFile],Failure["MixedDimensionalEvidenceRequired",<||>]]];
 If[FailureQ[dimensionPoles],Return[dimensionPoles]];
 If[dimensionalFile=!=Automatic,
 If[!TrueQ[dimensionPoles["Status"]==="DimensionalPoleSeparationVerified"]||!TrueQ[(FileHash[#,"SHA256"]& /@ dimensionPoles["SourceFiles"])===dimensionPoles["SourceSHA256"]]||!TrueQ[Import[dimensionPoles["IndexFile"],"WXF"]["SourceSHA256"]===raw["PreLimitPairsSHA256"]],Return[Failure["MixedDimensionalEvidenceChanged",<||>]]]];
 If[!ListQ[rows]||rows==={},Return[Failure["RawMixedPoleInventoryRequired",<||>]]];
 rm=(xx+yy)/2-I Sqrt[zz-(xx-yy)^2/4];rp=(xx+yy)/2+I Sqrt[zz-(xx-yy)^2/4];
 convert[e_]:=e/.{
 HoldPattern[FeynCalc`Pair[FeynCalc`Momentum[RGZWorkflow`Engine`p,___],FeynCalc`Momentum[RGZWorkflow`Engine`p,___]]]->-tt,
 HoldPattern[RGZWorkflow`Engine`qqT]->-tt,
 HoldPattern[Power[RGZWorkflow`Engine`M^4 RGZWorkflow`Engine`\[Alpha],Rational[1,2]]]->eta hh,
 HoldPattern[RGZWorkflow`Engine`m^2]->xx,HoldPattern[RGZWorkflow`Engine`\[Mu]^2]->yy,HoldPattern[RGZWorkflow`Engine`mG^4]->zz};
 masters=convert /@ Lookup[rows,"Master"];
 smallQ[e_]:=MemberQ[{0,-I eta hh,I eta hh},e];fixedQ[e_]:=MemberQ[{yy,rm,rp},e];
 classify[e_]:=Which[
 MatchQ[e,FeynCalc`A0[_]],Which[smallQ[e[[1]]]&&e[[1]]=!=0,"SmallTadpole",fixedQ[e[[1]]],"FixedTadpole",True,"Unsupported"],
 MatchQ[e,FeynCalc`B0[_,_,_]]&&e[[1]]===-tt,
 Which[smallQ[e[[2]]]&&smallQ[e[[3]]],If[FreeQ[e,eta],"MasslessHardBubble","TwoEndpointBubble"],
 (smallQ[e[[2]]]&&fixedQ[e[[3]]])||(fixedQ[e[[2]]]&&smallQ[e[[3]]]),If[FreeQ[e,eta],"FixedHardBubble","OneEndpointBubble"],
 fixedQ[e[[2]]]&&fixedQ[e[[3]]],"FixedHardBubble",True,"Unsupported"],True,"Unsupported"];
 inventory=MapThread[<|"Index"->#1["Index"],"Master"->#2,"Class"->classify[#2],"CoefficientPoleBound"->#1["AllowedMinimumPower"]|>&,{rows,masters}];
 smallIDs=Lookup[Select[inventory,MemberQ[{"OneEndpointBubble","TwoEndpointBubble"},#["Class"]]&],"Index"];
 checkpointFiles=FileNames["bubble-*.wxf",DirectoryName[files[[1]]]];
 checkpoints=Import[#,"WXF"]& /@ checkpointFiles;
 checkpoints=If[AssociationQ[#]&&KeyExistsQ[#,"Value"],#["Value"],#]& /@ checkpoints;
 checkpointIndices=Lookup[checkpoints,"Index",Missing["Index"]];
 (* Polynomial identities and the first two analytic endpoint coefficients. *)
 F=bb+(ll eta-bb+tt)x-tt x^2;
 L=(tt+bb)/tt Sqrt[1+(2ll(tt-bb)eta+ll^2 eta^2)/(tt+bb)^2];
 rMinus=(ll eta-bb+tt-tt L)/(2tt);rPlus=(ll eta-bb+tt+tt L)/(2tt);
 algebra=<|"OneMassFactorization"->TrueQ[FullSimplify[F+tt(x-rMinus)(x-rPlus)]===0],
 "FixedRootSum"->TrueQ[FullSimplify[rm+rp-xx-yy]===0],"FixedRootProduct"->TrueQ[FullSimplify[rm rp-xx yy-zz]===0],
 "IncompleteBetaDerivative"->TrueQ[D[Beta[u,1-ep,1-ep],u]===u^(-ep)(1-u)^(-ep)]|>;
 v=Cancel[(rPlus-1)/L];
 tail=Normal[Series[v/(ll eta),{eta,0,1}]];
 logDerivative=FullSimplify[((1-2ep)D[L,eta]/L+(1-ep)D[tail,eta]/tail+ep(1-ep)/(2-ep)D[v,eta])/.eta->0];
 g0=-1/(tt+bb);g1=FullSimplify[g0 logDerivative];
 expected=ll(-1/(tt+bb)^2+4tt/((4-2ep)(tt+bb)^3));
 oneChecks=<|"EndpointLinearCoefficient"->TrueQ[FullSimplify[Limit[v/eta,eta->0]-ll tt/(tt+bb)^2]===0],"SoftCoefficientG1"->TrueQ[FullSimplify[g1-expected]===0],"G0"->g0,"G1"->g1|>;
 L=Sqrt[1+2(ll+kk)eta/tt+(ll-kk)^2 eta^2/tt^2];
 rMinus=(tt+(ll-kk)eta-tt L)/(2tt);rPlus=(tt+(ll-kk)eta+tt L)/(2tt);
 algebra=Append[algebra,"TwoSmallMassFactorization"->TrueQ[FullSimplify[(kk eta+(ll eta-kk eta+tt)x-tt x^2)+tt(x-rMinus)(x-rPlus)]===0]];
 v=Cancel[(rPlus-1)/L];tail=Normal[Series[v/(ll eta),{eta,0,1}]];
 logDerivative=FullSimplify[((1-2ep)D[L,eta]/L+(1-ep)D[tail,eta]/tail+ep(1-ep)/(2-ep)D[v,eta])/.eta->0];
 g0=-1/tt;g1=FullSimplify[g0 logDerivative];expected=(kk-ll+4ll/(4-2ep))/tt^2;
 bothChecks=<|"EndpointLinearCoefficient"->TrueQ[FullSimplify[Limit[v/eta,eta->0]-ll/tt]===0],"SoftCoefficientG1"->TrueQ[FullSimplify[g1-expected]===0],"OppositeEndpointLinearCoefficient"->TrueQ[FullSimplify[Limit[-rMinus/(L eta),eta->0]-kk/tt]===0],"G0"->g0,"G1"->g1|>;
 coefficientChecks=And@@(TrueQ[#["PoleBoundVerified"]]&&#["AllowedMinimumPower"]===-2&&TrueQ[#["ReadsM0SeriesCheckpoints"]===False]&&AllTrue[#["BelowBoundChecks"],TrueQ[#["Zero"]]&&#["Coefficient"]===0&]& /@ rows);
 checks=<|"DimensionalPoleLocationsIndependentOfEta"->TrueQ[dimensionPoles["Status"]==="DimensionalPoleSeparationVerified"],
 "AllActualMastersClassified"->FreeQ[Lookup[inventory,"Class"],"Unsupported"],
 "IndependentRawCoefficientBound"->TrueQ[raw["AllPairsWithinBound"]&&raw["PointTest"]===False&&raw["ReadsM0SeriesCheckpoints"]===False&&coefficientChecks],
 "CompleteRawInventory"->(Length[rows]===raw["ExpectedPairs"]===raw["PairsAudited"]&&Sort[Lookup[rows,"Index"]]===Range[Length[rows]]),
 "SamePreLimitSource"->(raw["PreLimitPairsSHA256"]===region["PreLimitPairsSHA256"]&&raw["MixedSourceHash"]===region["MixedSourceHash"]&&raw["SourceFingerprint"]===region["SourceFingerprint"]),
 "AllSmallBubbleCheckpointsPresent"->(Sort[checkpointIndices]===Sort[smallIDs]&&Length[smallIDs]===region["BubblesAudited"]===region["BubblesExpected"]&&AllTrue[checkpoints,TrueQ[#["NegativePowerReconstruction"]]&]),
 "GenericDSoftTermsCancel"->TrueQ[region["GeneralParameterRegionCancellation"]&&region["PointTest"]===False&&AllTrue[region["SoftGroups"],#["InverseM2UVNumerator"]===0&&#["FiniteUVNumerator"]===0&&#["FiniteLogarithmicCorrection"]===0&]],
 "HardQuadraticTermsCancel"->AllTrue[region["HardCoefficients"],Last[#]===0&],
 "ExactParameterIdentities"->And@@Values[algebra],
 "OneEndpointSoftExpansion"->TrueQ[oneChecks["EndpointLinearCoefficient"]&&oneChecks["SoftCoefficientG1"]],
 "TwoEndpointSoftExpansion"->TrueQ[bothChecks["EndpointLinearCoefficient"]&&bothChecks["SoftCoefficientG1"]&&bothChecks["OppositeEndpointLinearCoefficient"]]|>;
 sourceFiles=Join[{mixedFile},files,checkpointFiles,dimensionPoles["SourceFiles"]];sourceHashes=Join[{FileHash[mixedFile,"SHA256"]},reuse["SourceSHA256"],FileHash[#,"SHA256"]& /@ checkpointFiles,dimensionPoles["SourceSHA256"]];
 result=<|"Status"->If[And@@Values[checks],"MixedRemainderControlledOnStatedDomain","Incomplete"],"Checks"->checks,"Inventory"->inventory,"AlgebraicIdentities"->algebra,"OneEndpointExpansion"->oneChecks,"TwoEndpointExpansion"->bothChecks,
 "RemainderTheorem"->"The exact incomplete-beta representation splits into an eta-analytic hard part and eta^(1-eps) times eta-analytic endpoint parts. Hard order 2 and endpoint-analytic order 1 give O(eta^3)+O(eta^(3-Re eps)). The independently verified coefficient pole bound eta^-2 leaves O(eta^(1-rho)) uniformly on a sufficiently small fixed epsilon circle |eps|=rho<1, avoiding other dimensional poles. Cauchy's formula then bounds every fixed Laurent coefficient by the same vanishing power. Regulator tadpoles are exact endpoint powers and add no master-integral truncation error.",
 "BranchAndAnalyticityConditions"->"Fixed spacelike T=-t>0, fixed alpha=h^2>0, positive m^2,mu^2,mG^4, nondegenerate native poles of positive real part. Continue the beta factors and logs together from positive masses on the native sheet. Choose the eta disc small enough to avoid discriminant/denominator zeros. No arbitrary splitting of complex powers. Constants depend on this fixed point; no uniform alpha->0 or threshold assertion.",
 "Conclusion"->"Mixed finite-regulator correction beyond the retained hard mass-first expression vanishes after the matched soft/hard coefficients cancel, for its poles and finite Laurent coefficients on the stated domain.","MixedEvidenceFile"->mixedFile,"MixedEvidenceSHA256"->First[sourceHashes],"SourceFiles"->sourceFiles,"SourceSHA256"->sourceHashes,"FullAmplitudeRecomputed"->False|>;
 If[!DirectoryQ[output],CreateDirectory[output,CreateIntermediateDirectories->True]];
 Put[result,FileNameJoin[{output,"MixedRemainderControl.wl"}]];KeyTake[result,{"Status","Checks","RemainderTheorem","BranchAndAnalyticityConditions"}]
]];


(* Static notebook presentation only. No simplification, evaluation rerun,
   cache write or inference of a verification status. *)
briefValue[x_] := Which[MatchQ[x,_Missing|_Failure],x,LeafCount[x]<=80,x,True,"Stored; inspect the full record"];
Global`rgzRevisionBrief[result_] := Module[{view=<||>,details={},rows,columns,rowView},
 If[!AssociationQ[result],Return[If[MatchQ[result,_Failure|$Failed|$Aborted|$TimedOut|_TerminatedEvaluation|True|False|Null|_Integer],result,<|"Result"->"Expression retained in revisionResult"|>]]];
 KeyValueMap[Function[{key,value},
 If[StringQ[key]&&StringContainsQ[key,{"SHA256","Fingerprint","Hash"}]||MemberQ[{"Key","Schema","SourceFiles","EvidenceFiles","Rows","Inventory","MasterInventory"},key],Return[]];
 Which[key==="Checks"&&AssociationQ[value],AssociateTo[view,key->Map[briefValue,value]],
 StringQ[key]&&StringEndsQ[key,{"File","Directory"}]&&StringQ[value],AssociateTo[view,key->FileNameTake[value]],
 StringQ[value]&&StringLength[value]>140,AppendTo[details,key],
 LeafCount[value]<=80,AssociateTo[view,key->value],True,AppendTo[details,key]]],result];
 rows=Lookup[result,"Rows",None]; If[IntegerQ[rows],AssociateTo[view,"Rows"->rows]];
 If[ListQ[rows],AssociateTo[view,"RowCount"->Length[rows]];
 If[0<Length[rows]<=16&&AllTrue[rows,AssociationQ],
 columns=Select[{"Part","Sector","Endpoint","UVRelativeToBorn","IR","UVVerified","Zero","KernelDegree","HardEndpointDegrees","IRLocallyIntegrable","RemainderSoftPower"},Function[key,AnyTrue[rows,KeyExistsQ[#,key]&]]];
 (* Keep row tables small; complete rows remain in the stored result. *)
 columns=Take[columns,UpTo[6]];
 If[columns=!={},rowView=(briefValue /@ Lookup[#,columns,"\[LongDash]"]& /@ rows);AssociateTo[view,"Rows"->Grid[Prepend[rowView,columns],Frame->All,Alignment->Left]]]]];
 If[details=!={},AssociateTo[view,"AdditionalFields"->details]];view
];
Global`rgzRevisionRowOverview[row_Association] := Column[{
 <|"Row"->"C8 S1","IR conditions"->"row[\"IRValidityConditions\"]"|>,
 Grid[Prepend[KeyValueMap[{#1,briefValue[#2]}&,row["Expressions"]],{"Object","Value / location"}],Frame->All,Alignment->Left],
 "Full expressions: row[\"Expressions\"][\"name\"]. Stored in RepresentativeOctetSpin1.wl."}];
Global`rgzRevisionPoleOverview[packet_Association] := Module[{keys={"Part","RepresentedUV","RepresentedIR","RawScalelessUVShift","RawScalelessIRShift"}},
 Grid[Prepend[(briefValue /@ Lookup[#,keys,Missing["NotAvailable"]]& /@ packet["Rows"]),{"Class","UV","IR","UV transfer","IR transfer"}],Frame->All,Alignment->Left]];

End[];
