# PRD revision: distinguished poles and the integrated regulator limit

The current colour-corrected, two-flavour calculation passes the checks recorded in `Work/Results/IntegratedLimit/OrderOfLimitsConclusion.wl`, with status **VerifiedOnStatedDomain**. The conclusion is

\[
\lim_{M\to0^+}\bigl[\mathcal M^{(1)}_\alpha(M)-\mathcal M^{(1)}_0(M)\bigr]=0.
\]

Here delta_{alpha0} means gauge alpha minus Landau gauge at the **same regulator M**; the subscript 0 denotes alpha=0, not M=0.

The finite coefficient table was computed in Landau gauge. The new identity establishes equality to those MSbar coefficients for every fixed positive alpha after the stated integrated regulator limit; individual graph coefficients are still gauge dependent.

The gauge-dependent UV and IR poles cancel separately. Minimal subtraction of the distinguished UV pole therefore preserves the zero gauge difference. Comparing with reference gauge 1 gives the same conclusion by subtracting the Landau differences at alpha and at 1.

This is the conventional massless distinct-flavour QQ amplitude with the existing Nf=2 model. It is not a claim of gauge independence at finite regulator M, an off-shell determination of all source counterterms, or a PT calculation. The historical 1.1.2 archive is unchanged. This optional calculation does not modify production certification flags.

## Domain and prescription

The proof uses alpha>0, M>0 tending to zero, nonexceptional spacelike transfer t<0, positive m², mu_RGZ² and m_G⁴, nondegenerate RGZ poles, and the native principal/conjugate pole prescription. The mixed-region evidence also excludes its stated bubble thresholds. Analytic continuation beyond this domain must preserve the branch and IR prescription; it is not established merely by plotting a curve.

D is retained symbolically. After the explicit soft subtraction, the box and NAV remainders have soft degree M^-3, hence integrated scaling M^(D-3)=M^(1-2 epsilon). Their UV degree is at most -8. On the stated Euclidean domain the rational kernels have no additional singular region: the native Ward identities remove the internal massless fermion denominators, leaving two-point kernels. A compact region away from their two endpoints has a regular M expansion; the soft and UV bounds control its complements. The remainder thus vanishes uniformly near D=4. No four-dimensional Fierz reduction is used.

## Calculation in physical order

1. **Landau reference.** Eight projected contributions reconstruct the saved D-dimensional octet/first-spin row. The paper colour convention is C8=(Cx-Cd/N)/2, so F8=2 Fx. The UV pole plus its local Born-variation counterterm is zero; the IR pole is zero. Independent pre-PV/post-PV NAV traces resolve the scaleless transfer: post-PV poles already contain the raw-core shift. Adding the raw ledger again would double count it.

2. **AV vertices and external residues.** Both actual finite-M AV integrals agree with the independent massless Ward prediction. Put a=g_s²/(16 pi²), C_A=N and C_F=(N²-1)/(2N). Each AV contributes a alpha (C_F-C_A/2) J_M relative to Born, while the four external residues contribute -2 a alpha C_F J_M. Their sum is -a alpha C_A J_M. Here

   \[
   J_M=\frac{A_0(-i\lambda)-A_0(i\lambda)}{-2i\lambda},\qquad
   \lambda=\sqrt\alpha\,M^2,
   \]

   with MSbar Laurent form 1/epsilon_UV+1-log(lambda/mu_R²). Its finite alpha log(alpha)/2 term is retained. J_0=B0[0,0,0]=1/epsilon_UV-1/epsilon_IR is retained as a distinguished scaleless master.

3. **Boxes.** Native tensor reconstruction, quark momentum routes and D-dimensional line identities are checked. The colour difference is -g_s⁴ C_A/2 times T^a_31 T^a_42. Including the native Born sign, both soft endpoints together give +a alpha C_A J_M. For the finite-minus-hard kernel, the explicit subtraction is

   \[
   \alpha T(t)\left[
   \frac1{x^2+\alpha M^4}-\frac1{x^2}
   +\frac1{y^2+\alpha M^4}-\frac1{y^2}\right],
   \]

   where x=q², y=(q+p)² and T is the native transverse scalar propagator. Its integral is +a alpha C_A (J_M-J_0) relative to Born. The AV/external difference is exactly its negative **before epsilon expansion**. The subtracted box remainder has soft degree -3 at both endpoints and UV degree -8.

4. **NAV and mixed self-energy.** All 73 native attachments reconstruct the saved NAV source; the 14 gauge-dependent field families admit an exact conserved-current scalar-kernel reconstruction. All three massless-line Ward checks pass. The 52 xi soft endpoints sum to zero only after their auxiliary partners are included. Directly on the full kernel, finite-M minus hard has soft degree -3 at both endpoints. Each family is UV convergent in this difference, with worst UV degree -8. The mixed two-point regions are reused only after checking the identical native source, current model, symbolic positive gauge root, independent raw bounds and unchanged evidence files. That component never imposed alpha=0.

5. **Hard sum with scaleless information.** The complete hard gauge difference reduces to eight scalar-master coefficients. All eight are exactly zero at symbolic D, N, alpha and mass parameters. The existing branch-preserving root-square algorithm is used after the positive-scale identity sqrt(4 z)=2 sqrt(z); no PowerExpand or numerical mass assumptions are used. A numerical point was only a diagnostic. One coefficient required a longer symbolic time limit; a timeout was never counted as a mismatch or a pass.

Consequently the integrated finite-minus-hard difference is

\[
+a\alpha C_A(J_M-J_0)\,\mathcal M_{\rm Born}
-a\alpha C_A(J_M-J_0)\,\mathcal M_{\rm Born}+o(1)=o(1),
\]

and the hard gauge difference itself is zero. This establishes the integrated M->0 version of the gauge cancellation on the stated domain. The independent Landau-reference check then establishes M_alpha(M) -> M_0(0): physical connected graphs at alpha=rho=0 cannot contain the regulator-dependent auxiliary lines. There is no b interaction vertex; each interacting tau vertex supplies at least one xi, while xi connects only to b or tau. The resulting endpoint count excludes an internal tau–tau line. This additional step, rather than gauge cancellation alone, identifies the common amplitude limit.

## Gauge-dependent pole table

Entries below multiply a alpha times Born/epsilon_UV or Born/epsilon_IR. They describe the hard/M->0 amplitude, not the full finite-M amplitude.

| Contribution | UV coefficient | IR coefficient |
|---|---:|---:|
| AV1 | C_F-C_A/2 | -C_F+C_A/2 |
| AV2 | C_F-C_A/2 | -C_F+C_A/2 |
| Four external residues | -2 C_F | +2 C_F |
| Box1+Box2 | 0 | -C_A |
| Mixed self-energy | -C_A/2 | 0 |
| NAV1 | 3 C_A/4 | 0 |
| NAV2 | 3 C_A/4 | 0 |
| Sum | 0 | 0 |

The mixed and NAV residues are extracted independently in `IndependentClassPoles.wl`: mixed from its retained PV expression, NAV from the native hard kernel. The second NAV placement uses exchange of the two massless external currents. `GeneralGaugePoleTable.wl` retains the compact combined mixed+NAV entry as an accounting summary; it is not a determination of off-shell source Z factors.

MSbar is used here at the on-shell amplitude level: subtract only the distinguished UV pole. Since the D-dimensional gauge difference and its UV part vanish, its minimal subtraction also vanishes. The independently checked Landau local counterterm remains applicable. The production Landau-only RGZQQMSbar interface has not been extended or bypassed.

## Notebook and evidence

Use Start Here followed by Diagnostics. Sections 1–7 of Diagnostics save the fixed-gauge task and explicit input selection. Restart the kernel before sections 8–12. Both calculations use `Work/`; the optional integrated-limit results are written to `Work/Results/IntegratedLimit/` and their caches to `Work/Cache/FiniteMProbe/` and `Work/Cache/UVIRRetainedPV/`. No historical cache, Session or research-result record is distributed.

The source-selecting cell saves the actual fixed and symbolic QQ jobs, native NAV directory, UV/IR file and MSbar file. These pointers are inputs, not verification flags. The ordered calculations independently reconstruct and check the contributions. Missing prerequisites remain missing; they are not replaced by the author's old success records.

The December 18 calculation passes all 15 source-linked integrated-limit checks, including the mixed-master remainder requirement, and all four supplementary checks. The earlier December 17 14-check record remains historical. Release validation distinguishes these calculation checks from process regressions and from a full-amplitude recomputation performed by packaging.

## Scaleless retention fix

The integrated-limit commands retain `$KeepLogDivergentScalelessIntegrals=True` through **reading, evaluation, pole restoration and export**. Enabling it only around TID is insufficient. An actual WXF round trip confirms that reading B0[0,0,0] with the switch disabled yields zero, while reading it enabled retains the master. The relevant retained-PV integrals and AV comparisons were replayed with the corrected scope.

Retained PV work uses `Work/Cache/UVIRRetainedPV`, separate from earlier coefficient caches. Enable the switch before manually opening retained PV expressions. No additional raw transfer is added to already transferred post-PV poles.

For the distinction between composite/horizon sources and elementary field renormalization, see [Capri et al., arXiv:1708.01543](https://arxiv.org/abs/1708.01543), Eqs. (113), (120)–(124). The [Nielsen-identity study, arXiv:1611.10077](https://arxiv.org/abs/1611.10077), is background context; the regulated scattering-limit statement above follows from the native calculation and its regions checks, not from that reference alone.

The integrated-limit stop paths were also checked by injecting a failure into the first NAV-family projection: the expected failure was returned, the completed kernel file was unchanged, and the mathematical definition was restored. This tests stopping behaviour, not another physical identity.

## Evaluation and checkpoint corrections

A cached AV integral can be read before the quark engine has been loaded. The AV Ward command now loads that dependency explicitly before constructing its independent Born prediction. Otherwise an unevaluated `rgzQQWardSimplify[...]` can reach the colour/spin splitter and produce `QQFFEntangledColorSpin`. This is a missing evaluation dependency, not a nonzero physical residual.

`Work/Results/IntegratedLimit/AVWardLastRun.wl` records the latest attempt as Running, Stopped or Complete. The final summary requires a Complete attempt bound to the current AV evidence hash; an earlier successful AV file alone no longer masks a failed rerun. The hard-check command also returns its summary after writing it, instead of returning Null because of a trailing semicolon.


## Supplementary checks added after the original revision run

Diagnostics section 11 now also loads `Tools/IntegratedRegulatorChecks.wl`.
The calls use the current `Work/Cache/FiniteMProbe`, `revisionOutput`, and
the explicitly selected native NAV directory. They do not read an author cache
identifier or restore a Session.

- `rgzRevisionIndependentPoles[probe, output]`: extracts the mixed UV residue
  from its own retained PV expression and the NAV UV residue directly from
  the native hard kernel's angular average. It checks the exact five-master
  mixed IR-finite inventory and the two NAV hard endpoint degrees. The opposite
  massless NAV placement uses current exchange, not independent graph generation.
- `rgzRevisionUniformBounds[probe, output]`: verifies the numerator factors
  and exact positive Euclidean denominator factorization for both endpoint
  balls, keeping the full angular cosine. It checks the UV degree and records
  the polynomial expressions needed for the majorant for 3 < Re D < 8.
- `rgzRevisionLandauReference[project, probe, navDirectory, output]`: reads the
  model's interaction inventory, finite-M probes and every attachment required
  by the native NAV result inventory. Checks no b interaction, the tau/xi count,
  and absence of M after setting alpha=rho=0 in the physical probes.
- `rgzRevisionSupplementaryConclusion[output]`: summarizes these three checks
  and verifies that their recorded source files have not changed.

The second check strengthens the original radial degree test; it is not merely
a renamed `AllDegreesIntegrableNearD4` flag. These three checks alone do not provide the mixed remainder step or
continuation through physical thresholds. The exact-master mixed remainder
check described below supplies the former on its stated domain. The original mixed-region matching
and its stated conditions remain required. No full amplitude is recomputed
by these three supplementary checks, and saved source hashes are provenance,
not a substitute for the algebra.

## Mixed two-point remainder control

Put eta=M^2>0 and D=4-2 epsilon. The actual raw inventory contains only A0 and B0. The independent raw audit bounds each complete coefficient by eta^-2, after exact cancellation of any more singular terms; it does not read the M0-series checkpoints. The new check reads that audit, the corresponding source-linked region record and every small-mass bubble checkpoint. Unsupported masters or a missing checkpoint leave the conclusion incomplete.

For t=-T<0 the bubble's dimensional Feynman parameter integral, apart from eta-independent normalization factors, is

B(eta,epsilon)=Gamma(epsilon) integral_0^1 F(x,eta)^(-epsilon) dx,
F=b+(a-b+T)x-T x^2=T L^2 u(1-u),
u=(x-rMinus)/L, L=rPlus-rMinus.

Consequently its exact representation is

B=Gamma(epsilon) L (T L^2)^(-epsilon)
  [Beta(1-epsilon,1-epsilon)-Beta(u0;1-epsilon,1-epsilon)
                              -Beta(v1;1-epsilon,1-epsilon)],
u0=-rMinus/L, v1=(rPlus-1)/L.

These factors and their logarithms are analytically continued together from positive masses on the native sheet. No independent principal-power factorization or PowerExpand is used. With fixed spacelike T, positive RGZ parameters and nondegenerate prescribed poles, all fixed masses b have positive real part. The transverse roots have positive sum and product: they are either positive real roots or a conjugate pair with positive real part.

For a=lambda eta, b fixed and nonzero, choose the discriminant root analytic at eta=0:

L=(T+b)/T sqrt[1+(2 lambda(T-b)eta+lambda^2 eta^2)/(T+b)^2].

Then u0(0)=b/(T+b), which has modulus less than one and is neither zero nor one; v1=lambda T eta/(T+b)^2+O(eta^2). Thus the complete beta term minus its u0 tail is eta-analytic, meromorphic in epsilon. The v1 tail is eta^(1-epsilon) times an eta-analytic function. For two small masses a=lambda eta, b=kappa eta,

L=sqrt[1+2(lambda+kappa)eta/T+(lambda-kappa)^2 eta^2/T^2],
u0=kappa eta/T+O(eta^2), v1=lambda eta/T+O(eta^2).

Both tails have the same endpoint structure. An exactly zero mass has an identically zero corresponding tail, not a division by that mass. Fixed-mass bubbles and tadpoles add no master-integral eta truncation; small-mass tadpoles are exact powers eta^(1-epsilon).

The endpoint series follows from integrating
(1-u)^(-epsilon)=sum_n (epsilon)_n u^n/n!:

Beta(v;1-epsilon,1-epsilon)
 =sum_{n>=0} (epsilon)_n v^(n+1-epsilon)/[n!(n+1-epsilon)].

The callable check also inspects the original source-bound coefficient shards for denominator or fractional-power bases that depend simultaneously on D and M. Such a coupled denominator could produce a dimensional pole approaching epsilon=0 and invalidate a fixed-circle Laurent argument; it must not be assumed absent. All shards must pass this check before the conclusion is available.

On a sufficiently small eta disc, the discriminants and the nonzero analytic factors stay away from zero. On a fixed epsilon circle |epsilon|=delta_eps, with 0<delta_eps<1 chosen small enough to avoid other dimensional poles, the hard and endpoint-analytic functions admit uniform Taylor remainder bounds. Keeping the hard part through eta^2 and each endpoint-analytic part through eta^1 leaves

R_B=O(eta^3)+O(eta^(3-Re epsilon)).

Multiplication by the independently bounded coefficient eta^-2 leaves O(eta^(1-delta_eps)), uniformly on that circle. This tends to zero. Cauchy's formula on the same circle controls each fixed Laurent coefficient, including UV poles and the finite part; D is not set to four before this step. A rational/algebraic coefficient with the audited pole bound is locally meromorphic in eta on the specified branch, with its other denominator zeros excluded. Its higher analytic terms obey the same local estimate. Constants depend on the fixed parameters; this is not uniform as alpha->0, t->0 or poles collide.

The hard Taylor coefficients are the same generic-D coefficients used by the original mass-first calculation: in the open dimensional domain Re(epsilon)<-1, the endpoint contribution and its first two eta derivatives vanish at eta=0. Equality with the hard derivatives there extends meromorphically in epsilon. Thus the remainder argument does not replace the saved hard coefficients by a new finite prescription.

The two soft coefficients obtained from this exact representation agree, at symbolic epsilon, with the existing region formulas:

one small mass: g0=-1/(T+b),
 g1=lambda[-1/(T+b)^2+4T/(D(T+b)^3)];

two small masses at the lambda endpoint: g0=-1/T,
 g1=(kappa-lambda+4lambda/D)/T^2.

The other endpoint is obtained by exchange. The saved generic-D soft sums cancel both potentially surviving terms. The independent hard quadratic correction also cancels. The new estimate therefore supplies the missing remainder step linking those cancellations to the mixed integrated limit. It is an exact-master remainder argument, not a newly proved pointwise bound on every original mixed graph.

Run `rgzRevisionMixedRemainder[mixedEvidenceFile,outputDirectory]` after `rgzRevisionMixedMassEvidence`. The final order-of-limits summary now also requires the new source-linked result. Numerical beta/parameter-integral comparisons are a cross-check of the representation, not the proof of the remainder bound. No full amplitude or production certificate is recomputed or upgraded by this check.

The optional third argument to `rgzRevisionMixedRemainder` selects an existing `MixedDimensionalPoles.wl` record. Its index and all coefficient-shard hashes are rechecked before reuse. The default `Automatic` performs the raw-dimensional audit.

## Reading notebook output

Diagnostics 9–12 use static overviews. The representative row lists its objects instead of printing every full PV expression. `revisionResult` retains the complete latest returned packet; `.wl` and `.wxf` results remain unchanged. `row["Expressions"][name]` and `poleTable["Rows"][[i]]` expose selected details. The final compact gauge-pole table remains fully displayed. Fingerprints and long provenance lists are omitted from the default view; missing checks and failures remain visible. No Dynamic panel is required by these display helpers.

## Repairing a partial class-pole summary

The pole-table producer now requires all eight distinct classes and explicitly records `ProjectionPoleDifference`. The resolver also computes that difference from the residues, so a complete older table without the field remains usable. Empty or partial tables return `RevisionPoleTableIncomplete` before any pole checks or writes. `rgzRevisionRebuildPoleTable[revisionOutput]` reassembles the eight saved per-class pole records, checking their UV/IR source fingerprints against the representative row; it does not recompute diagrams or infer a missing contribution from closure. Reload `Tools/IntegratedRegulatorLimit.wl` in an existing release kernel before retrying.
