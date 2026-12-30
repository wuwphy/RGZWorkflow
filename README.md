# RGZWorkflow 1.1.4

Wolfram Language source package for tree-level and one-loop quark scattering in the refined Gribov–Zwanziger (RGZ) framework at zero temperature. The implemented process is distinct-flavour scattering with massless external quarks, including the complete mixed-field self-energy insertion, vertex corrections, box diagrams and external-leg residues.

Companion paper: [*Gauge-parameter cancellation and finite form factors in one-loop quark scattering in the refined Gribov-Zwanziger framework* — arXiv:2610.38463](https://arxiv.org/abs/2610.38463).

[![All versions DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23724291.svg)](https://doi.org/10.5281/zenodo.23724291)

*If you use RGZWorkflow in your research, please cite the accompanying paper and the Zenodo DOI.* [Copy BibTeX](#citation).

**[Project website](https://rgzworkflow.pages.dev)** — physics overview, reproduction guide, results and citation information.

## Physical calculation

```text
actual RGZ action -> tree kernels, propagators and vertices
                  -> complete mixed-field one-loop self energies
                  -> quark vertices, boxes and external-leg residues
                  -> conventional qqprime amplitude and form factors
                  -> gauge, UV/IR, MSbar, mass-limit and finite-part checks
```

The calculation retains general D until the dimensional expansions. The final comparison concerns two dynamical flavours, massless external quarks, Landau gauge and M -> 0+, within the declared complex-mass and IR domain. The symbolic general-gauge comparison is a separate check. Branches are continued from the declared Euclidean domain with a common +i0 prescription; no all-parameter or inclusive-cross-section claim is made.

The [calculation guide](Documentation/Calculation.md) explains the physical sum and normalization; [model and scope](Documentation/ModelAndScope.md) states its assumptions. The [Kernel map](Kernel/README.md) follows the tree, one-loop, algebra, renormalization and identity chapters. The conventional scattering route is separate from the optional PT candidate workflow.

## Reproduce the calculation

Install the [external dependencies](Documentation/Installation.md), then use the two input-only notebooks:

1. **[Start Here](<Examples/RGZWorkflow — Start Here.nb>)**: export the actual model in a fresh FeynRules kernel; restart in a separate FeynCalc kernel for tree checks, mixed matrices, the bare amplitude and form factors. Continue with the independent general-gauge check and restore/save the fixed-gauge task.
2. **[Diagnostics](<Examples/RGZWorkflow — Diagnostics.nb>)**: sections 1–7 recover the fixed-gauge task and run UV/IR, MSbar, mass/coverage and finite checks. Save its explicit source selection, then restart before sections 8–12 for the finite-M Ward, hard/soft-region and integrated-limit derivation. Stop if a prerequisite fails.

Use a fresh kernel and a separate Work directory for a new release calculation. The [reproduction instructions](Documentation/Reproducibility.md) and [renormalization conventions](Documentation/QuarkRenormalization.md) give the order of operations, limit prescriptions and interpretation of the results.

For a small derivation before the full run, follow the [quark-bubble walkthrough](Documentation/QuarkBubbleWalkthrough.md) and [runnable example](Examples/QuarkBubble.wls). Independent [ghost and mixed-field examples](Documentation/GhostAndMixedExamples.md) cover further tensor, colour, projection and integral conventions.

## Citation

| Citation scope | DOI |
| --- | --- |
| RGZWorkflow, all versions (concept DOI) | [10.5281/zenodo.23724291](https://doi.org/10.5281/zenodo.23724291) |
| Version 1.1.4 | Version DOI not yet assigned; the concept DOI above covers the project |
| Version 1.1.3 | [10.5281/zenodo.25383339](https://doi.org/10.5281/zenodo.25383339) |
| Version 1.1.2 | [10.5281/zenodo.24564596](https://doi.org/10.5281/zenodo.24564596) |
| Version 1.1.1 | [10.5281/zenodo.24470745](https://doi.org/10.5281/zenodo.24470745) |
| Version 1.1.0 | [10.5281/zenodo.24212586](https://doi.org/10.5281/zenodo.24212586) |

Cite the version actually used for the calculation. The concept DOI identifies the project across releases; the 1.1.3 DOI identifies the historical 1.1.3 release. A new version-specific DOI for 1.1.4 must be assigned after deposit; it is not the 1.1.3 DOI.

```bibtex
@article{Wu2026RGZ,
  author        = {Wu, Wan},
  title         = {Gauge-parameter cancellation and finite form factors in one-loop quark scattering in the refined Gribov-Zwanziger framework},
  journal       = {arXiv preprint arXiv:2610.38463},
  year          = {2026},
  eprint        = {2610.38463},
  archivePrefix = {arXiv},
  url           = {https://arxiv.org/abs/2610.38463}
}

@software{Wu2026RGZWorkflow,
  author    = {Wu, Wan},
  title     = {RGZWorkflow},
  version   = {1.1.4},
  year      = {2026},
  publisher = {Zenodo},
  doi       = {10.5281/zenodo.23724291},
  note      = {Concept DOI; version-specific DOI for 1.1.4 pending},
  url       = {https://github.com/wuwphy/RGZWorkflow/releases/tag/v1.1.4}
}
```

## New in 1.1.4

The eta, omega and zeta three-/four-point class couplings now match the ordered action and an independent native FeynRules export. Twelve interaction coefficients reverse sign; the FP rule corrected in 1.1.1, the quadratic action and all propagators are retained. The single external ghost-pair ordering sign is handled separately in tree comparisons.

**This isolated correction leaves the ordinary one-loop physical QQ amplitude unchanged.** Each of the twelve affected ghost bubbles contains two cubic vertices; the nine affected quartic ghost tadpoles vanish by colour antisymmetry before integration. AV, boxes, external quark residues and the ordinary bosonic NAV have no additional affected ghost vertex. This does not extend to open ghost/source amplitudes or higher loops, and it is distinct from the amplitude-changing FeynCalc colour correction in 1.1.2.

Independent tests compare all thirteen ordered ghost rules directly with the actual class/generic tensors, reject the old signs, check 150 distinct external orders and regenerate the affected ghost routes. The fresh two-kernel example now covers all thirteen interactions. Earlier four-vertex comparisons reused the ordering normalization and did not independently validate it; two-cubic ghost bubbles alone cannot reveal a uniform sign error. See [the derivation and tests](Documentation/GhostAndMixedExamples.md#independent-signs-and-external-ordering) and [release notes](Documentation/Release-1.1.4.md).

### Where the new checks run

The new ghost-specific checks are **not additional executable cells in Start Here or Diagnostics**. Start Here's `RGZCheckVertices[..., "IDs" -> All]` and `RGZCheckOrders[..., "IDs" -> All]` use the corrected model and external-ordering rules, but they do not replace the independent ordered-tensor and graph-sign tests below.

```sh
WolframKernel -noinit -noprompt -script Tests/GhostVertexRules.wls
WolframKernel -noinit -noprompt -script Tests/GhostVertexOrdering.wls
WolframKernel -noinit -noprompt -script Tests/GhostAmplitudeSigns.wls
```

Run these from the project directory in separate fresh kernels. The first checks all thirteen ordered class/generic tensors independently of the tree normalization; the second checks 150 distinct external orders; the third regenerates the affected ghost routes in temporary Work. They are registered in `Tools/run_tests.py --suite algebra` and `--suite all`. For a fresh FeynRules action export, follow the [two-kernel example](Documentation/GhostAndMixedExamples.md#from-the-action-to-the-ghost-model-rules).

Start Here and Diagnostics retain the full-amplitude calculation and gauge/UV/IR/MSbar/regulator-limit workflow. This release did **not** recompute that full amplitude: its invariance under this isolated sign correction follows from the explicit graph-level argument and tests above.

The package also includes the revised colour-corrected electronic paper reference synchronized on main after 1.1.3. It is reference data, not a new live-task certificate. The two main notebooks and integrated-regulator-limit checks are inherited from 1.1.3. No new PT continuation research is included. Restart in a fresh kernel and use an empty `Work/` for a new source-bound run; historical Work, releases and certification flags are not rewritten.

## Inherited from 1.1.3

The two notebooks now separate the physical calculation from its independent integrated-regulator-limit derivation. Start Here obtains the conventional bare amplitude and D-dimensional form factors. Diagnostics 1–7 handles the fixed-gauge poles, MSbar and audits; Diagnostics 8–12 continues, in a fresh kernel, through a representative analytic row, eight diagram classes, native finite-M Ward checks, retained hard coefficients, soft-region cancellation and the general-gauge amplitude-level MSbar conclusion.

The optional [integrated-limit tool](Tools/IntegratedRegulatorLimit.wl) uses the actual job and result paths saved by this run. It recomputes box colour/routing evidence rather than relying on undistributed author records. All generated files remain inside `Work/`. There is no third required revision notebook, no saved notebook output in this source distribution, and no new PT/background-field or effective-charge continuation research.

The checked Nf=2 calculation establishes the gauge-difference result on its stated domain, including separately distinguished UV/IR gauge poles and integration before M→0. The mixed-master remainder is controlled using the exact dimensional two-point representation and independently audited coefficient bounds; the final source-linked summary passes all 15 checks. Together with the independently checked regulator independence of the Landau reference, this identifies the common integrated-limit amplitude with the M=0 reference. It does not establish finite-M gauge independence or determine every off-shell counterterm. These derivation checks remain separate from the production certificate; release packaging did not recompute the full amplitude. See [the derivation and domain](Documentation/IntegratedRegulatorLimit.md), [release notes](Documentation/Release-1.1.3.md) and the validation report attached to the GitHub release.

## Corrections inherited from 1.1.1 and 1.1.2

Version 1.1.4 retains both corrections introduced in 1.1.1 and 1.1.2. They have different effects on the conventional one-loop QQ amplitude, as summarized below.

| Version | What was corrected | Effect on the QQ amplitude |
| --- | --- | --- |
| [1.1.1](Documentation/Release-1.1.1.md) | The ordered FP ghost–gluon FeynArts class coefficient (`+gs f` to `-gs f`) and the compensating external-ghost ordering normalization in the tree comparison. This was a model/comparison convention error, not the FeynCalc bug below. | The inspected ordinary closed-FP one-loop QQ contribution is unchanged: the AA ghost bubble contains two cubic vertices, so reversing both signs leaves its integrand unchanged. This does not extend to open ghost chains or arbitrary source amplitudes. |
| [1.1.2](Documentation/Release-1.1.2.md) | A duplicated pattern in FeynCalc `SUNSimplify` can give wrong signs in four-/five-structure-constant contractions. RGZWorkflow verifies and, if needed, corrects the rule in memory before calculation. | The affected mixed-self-energy contributions change the finite QQ amplitude. In the recorded coefficient comparison, 14 of 144 coefficients change, all in the octet first-spin row; the other seven rows remain unchanged. The corrected calculation independently verifies that the complete M=0 gauge difference vanishes. |

Version 1.1.3 introduced the additional checks of separately distinguished gauge-dependent UV/IR poles and integration before the regulator limit.

The 1.1.1 general-gauge ghost-sector UV check agrees with the native FeynRules rule after the correction; it is not a proof of every off-shell mixed RGZ Slavnov–Taylor identity. See [the FP convention review](Documentation/Release-1.1.1.md) for the counterterms, permutations and scope.

The tested FeynCalc **10.1.0 and 10.2.1 release archives** contain the duplicated rule. The official upstream code fix is [1c5d2d8](https://github.com/FeynCalc/feyncalc/commit/1c5d2d88e9bd08738732486e45b97240ceca808c); [1ee4800](https://github.com/FeynCalc/feyncalc/commit/1ee480093293a01a82b3e365d026808f1d4e1c17) adds regression tests. The checked `hotfix-stable` snapshot contains the fix. A version number alone is insufficient: verify the actual contractions. `RGZLoadFeynCalc[]` automatically calls [the helper](Tools/FeynCalcColourCorrection.wl); four identities must pass. Installed FeynCalc files are never edited. Keep dependencies fixed during an ongoing corrected run; update and verify in a fresh kernel for a subsequent run. Details and mathematical identities are in [ColourCorrection.md](Documentation/ColourCorrection.md).

**The finite amplitude changes, while the gauge difference remains zero.** Some individual gauge-dependent diagrams do change: their correction cancels only after the physical external-leg-weighted sum. This is not an assertion that every gauge-dependent diagram is unaffected, nor a full PT/background-field proof. The historical colour-corrected author run passes **24/24 certification checks** within the declared IR conditions and branch prescription, with no outstanding checks. See [completed validation and source correspondence](Documentation/ColourCorrectedValidation.md).

For the colour-corrected calculation, the author confirmed recomputation and validation with **RGZWorkflow 1.1.2**, starting from an empty `Work/`. That calculation is associated with the 1.1.2 DOI; cite 1.1.4 when using the present source, and 1.1.3 when using that historical release. The archived validation package attached to the release records the earlier corrected calculation and its exact source correspondence; it is retained unchanged and is not relabelled as evidence from this subsequent release-version run. Historical paper-table equality predates the finite correction and is not claimed for the corrected result.

### Other implementation changes in 1.1.2

- **Self-preparation and resumption:** [SelfPreparationResume.wl](Tools/SelfPreparationResume.wl) selects one checkpoint input before hashing, reuses verified completed mass-limit sums, and correctly reads the `QQBeforeGauge["QQ"]` snapshot. Read/validation failures propagate, and fallback shares the remaining total time budget. These changes avoid unnecessary matrix replay without changing physical formulas or declaring unfinished results complete.
- **Progress display:** self-preparation removes a nested `Dynamic` and reports selection, hashing, cache reads and result checks separately. The root loader loads the adapter automatically; existing stopped sessions can load the helper explicitly and resume.
- **Examples:** Start Here and Diagnostics cover the ordinary QQ calculation. Newly developed PT/effective-charge tools and the PT Ward notebook are excluded from this source revision; existing PT interfaces inherited from 1.1.1 remain available.

### Historical validation records through 1.1.3

| Record | What it establishes |
| --- | --- |
| Current integrated-limit calculation | 15 source-linked conclusion checks, four supplementary checks and 11 mixed-remainder checks pass on the stated domain. These are related sets of requirements, not 30 independent physical results. |
| Final 1.1.3 release checks | Nine pole-accounting assertions, eight integrated-limit assertions, three Python release-tool tests, syntax checks of 115 source files and validation of both input-only notebooks pass. |
| Earlier complete regression | 31 process checks passed on the earlier recorded snapshot. This is historical evidence, not a complete regression rerun against the final 1.1.3 snapshot. |

The [release validation attachment](https://github.com/wuwphy/RGZWorkflow/releases/tag/v1.1.3) records these scopes separately. A loading, packaging or targeted regression check does not substitute for a complete physical calculation.


Use an **empty `Work/`** for a new release run. Do not copy earlier caches or `Session.wxf`; rerun Start Here sections 1–7 and Diagnostics. Keep FeynRules and FeynCalc in separate kernels. Start Here no longer contains section 8, the author-electronic-reference comparison. The main-branch [electronic table and provenance](Paper/README.md) now identify the completed colour-corrected author calculation; the pre-correction table remains in tagged releases and Git history. The reader still returns reference-only data and does not certify a live task. See [the complete 1.1.2 notes](Documentation/Release-1.1.2.md) and [change history](CHANGELOG.md).

## Required files

| Location | Purpose |
| --- | --- |
| `RGZWorkflow.wl`, `Kernel/`, `PacletInfo.wl` | Entry point and calculation source snapshot |
| `Models/` | The matching `.fr`, `.gen` and `.mod` model companions |
| `Examples/` | Main calculation and diagnostics notebooks and small physical examples |
| `Tools/` | Required audit adapters, notebook builder, comparison and validation tools |
| `Documentation/` | Installation, scope, main API and reproduction sequence |
| `Paper/` | Revised colour-corrected reference coefficient table and provenance |
| `Evidence/` | Compact record of the completed author's run |
| `Tests/` | Essential loading, audit, reconstruction and filesystem checks |

`Work/` contains local results and resumable caches. It is retained in the working project and excluded from the source ZIP. It is separate from the calculation source; no local results are deleted by the source reorganization.

## Use

Install the [dependencies](Documentation/Installation.md), then load the root entry point in its own input cell:

```wl
Get[FileNameJoin[{project,"RGZWorkflow.wl"}]];
```

Evaluate initialization and subsequent commands in later cells. The notebooks supply `project` and the complete sequence. Loading never starts a calculation.

See [reproduction](Documentation/Reproducibility.md), [renormalization](Documentation/QuarkRenormalization.md), [scope](Documentation/ModelAndScope.md) and [main API](Documentation/API.md).

## Validation and source ZIP

```sh
python3 Tests/ReleaseTools.py
python3 Tools/run_tests.py --kernel /path/to/WolframKernel --suite all
python3 Tools/check_release.py
python3 Tools/build_release.py
```

Checks use isolated work directories. `--suite core` needs no external physics packages; `--suite algebra` additionally needs FeynCalc/FeynArts. The release builder targets `artifacts/RGZWorkflow-1.1.4.zip`; preserve the published archive when packaging unreleased changes.

[GPL-3.0-or-later](LICENSE); full text in [COPYING](COPYING). External software is installed separately; see [attribution](THIRD_PARTY.md) and [citation](CITATION.cff).

## License and attribution

The author confirmed on 2026-10-28 that the included code, models and electronic reference table may be distributed under GPL-3.0-or-later, with necessary permissions obtained. This confirmation does not apply the code license to the manuscript or external software. Machine-readable citation metadata are in [CITATION.cff](CITATION.cff).

## Packaging correction — 26 November 2026

The initial 1.1.2 package inadvertently included new experimental PT material. The corrected QQ distribution removes those five research files and related references. Ordinary QQ calculation formulas, model rules and both sign corrections are unchanged. GitHub release assets, source tag and SHA256SUMS identify the corrected package. The initial source commit `834ca40b569efeb5f5f4f7c6aa9b6a4112a4c905` remains in Git history. Zenodo file replacement is a separate archival operation; check the deposited file checksum when identifying the package.
