# Reproducing the 1.1.3 calculation

Use the two input-only notebooks in order: [Start Here](<../Examples/RGZWorkflow — Start Here.nb>), then [Diagnostics](<../Examples/RGZWorkflow — Diagnostics.nb>). The source distribution contains no computed Work data. Begin a new release calculation with an empty `Work/`; do not import an earlier release's caches or `Session.wxf`.

## From the action to the bare amplitude

| Notebook stage | Mathematical object and check |
| --- | --- |
| Start Here 1 | Export the actual FeynRules model; extract the quadratic action and vertices. |
| Start Here 2 | Restart in a separate FeynCalc kernel. Verify corrected colour contractions, propagators, vertices and orderings. |
| Start Here 3–5 | Compute the mixed two-point matrix, conventional QQ contributions and external residues; assemble the bare amplitude and D-dimensional form factors. |
| Start Here 6 | Independently calculate the symbolic M=0 gauge difference relative to gauge 1. |
| Start Here 7 | Preserve the gauge evidence and restore the fixed Landau/M=0 task. |

Keep FeynRules and FeynCalc in separate fresh kernels. `RGZLoadFeynCalc[]` automatically verifies the four corrected colour identities; see [the colour correction](ColourCorrection.md). Keep D symbolic through the prescribed reductions. A zero gauge difference tests the complete supplied sum, not an independent hand enumeration of every graph.

## Poles, subtraction and the integrated regulator limit

Diagnostics 1–7 operates on the completed fixed-gauge calculation. It distinguishes UV and IR poles, tracks scaleless/PV transfers, constructs local MSbar counterterms, and checks mass regions, coefficient bounds, graph-weighted coverage and finite results. Production certification requires its linked evidence; do not edit verification flags.

Save the explicit input selection in section 7, then **quit the kernel**. Start Diagnostics 8–12 in a fresh FeynCalc kernel, initialize the same `Work/`, and use the saved selection. Do not restore `Session.wxf` across this boundary. The selection points to this run's fixed and symbolic jobs, native NAV calculation, UV/IR result and MSbar result; it is not an author-specific cache path.

| Diagnostics stage | Purpose |
| --- | --- |
| 8–9 | Select actual inputs and reconstruct the representative octet/first-spin row from eight diagram classes, including its Landau pole accounting. |
| 10–11 | Check native finite-M Ward relations, retained hard coefficients, soft matching, independent class poles, all-angle bounds and the Landau reference. |
| 12 | Control the mixed-master remainder and assemble the source-linked integrated-limit conclusion. |

See [the derivation and commands](IntegratedRegulatorLimit.md) for the exact order within these sections. Generated expressions and evidence remain in `Work/Results/IntegratedLimit/`; retained-PV and finite-M caches are separate inside Work. Static notebook summaries omit long expressions from display, not from saved data.

The result is for the Nf=2 conventional amplitude at fixed alpha>0, nonexceptional spacelike t<0, positive RGZ parameters and nondegenerate poles on the stated branch. The gauge-dependent UV and IR residues vanish separately. The integrated gauge difference tends to zero; regulator independence of the Landau reference then identifies the common limit with the M=0 amplitude. This does not assert gauge independence at finite M, uniformity across singular mass surfaces, or unrestricted threshold continuation. The amplitude-level MSbar statement does not determine every off-shell field/source constant.

## Resuming a calculation

Run each stage only after its prerequisites succeed. A timeout or abort is incomplete evidence. Repeat the same command to reuse completed, matching checkpoints; the requested limits are ceilings, not runtime predictions. The self-preparation adapter is loaded automatically by the release. An already stopped kernel can explicitly load `Tools/SelfPreparationResume.wl` before resuming.

Cache reuse requires the matching model, source, assumptions, integral policy and kinematics. Changing `$KeepLogDivergentScalelessIntegrals` changes the integral environment. When manually reading retained PV expressions, enable it **before reading**, since B0[0,0,0] can otherwise evaluate to zero. Do not add a raw transfer again to post-PV poles that already contain it.

A task fingerprint alone does not identify a newly assembled amplitude. `AssemblyInputHash` also binds its actual contributions; after recomputing a contribution, rerun `RGZQQAmplitude[]` before automatic form-factor extraction. A rejected historical packet is not repaired by changing its status.

## What the available records establish

The December 18 integrated-limit calculation passes 15 source-linked conclusion checks, four supplementary requirements and 11 mixed-remainder requirements on the stated domain. The sets overlap in their dependencies. The final release also passed targeted accounting/integrated-limit regressions, Python release checks, source syntax and notebook validation. The earlier complete 31-process regression belongs to its recorded earlier snapshot; it was not rerun in full during packaging. See the release's validation attachment and [remaining physics checks](OpenChecks.md).

Packaging did not recompute the full amplitude or upgrade its production certificate. No third-party independent full reproduction is claimed. For an independent run, retain the empty-start record, software/dependency versions, manifests, source identities, generated evidence and final certificate. Historical results remain evidence for their own source versions.

The 1.1.1 ghost convention and 1.1.2 colour correction are retained in 1.1.3. Their distinct effects are summarized in the [README](../README.md); implementation history belongs in the [changelog](../CHANGELOG.md). New PT/background-field and effective-charge research is outside this reproduction route.
