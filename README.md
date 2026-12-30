# RGZWorkflow 1.1.4

Wolfram Language source package for tree-level and one-loop quark scattering in the refined Gribov–Zwanziger (RGZ) framework at zero temperature. The implemented process is distinct-flavour scattering with massless external quarks, including the complete mixed-field self-energy insertion, vertex corrections, box diagrams and external-leg residues.

Companion paper: [*Gauge-parameter cancellation and finite form factors in one-loop quark scattering in the refined Gribov-Zwanziger framework* — arXiv:2610.38463](https://arxiv.org/abs/2610.38463).

[![Version 1.1.4 DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25795519.svg)](https://doi.org/10.5281/zenodo.25795519)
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

Use a fresh kernel and an empty `Work/` inside the new release folder for a new calculation. The [reproduction instructions](Documentation/Reproducibility.md) and [renormalization conventions](Documentation/QuarkRenormalization.md) give the order of operations, limit prescriptions and interpretation of the results.

For a small derivation before the full run, follow the [quark-bubble walkthrough](Documentation/QuarkBubbleWalkthrough.md) and [runnable example](Examples/QuarkBubble.wls). Independent [ghost and mixed-field examples](Documentation/GhostAndMixedExamples.md) cover further tensor, colour, projection and integral conventions.

## Citation

| Citation scope | DOI |
| --- | --- |
| RGZWorkflow, all versions (concept DOI) | [10.5281/zenodo.23724291](https://doi.org/10.5281/zenodo.23724291) |
| Version 1.1.4 | [10.5281/zenodo.25795519](https://doi.org/10.5281/zenodo.25795519) |
| Version 1.1.3 | [10.5281/zenodo.25383339](https://doi.org/10.5281/zenodo.25383339) |
| Version 1.1.2 | [10.5281/zenodo.24564596](https://doi.org/10.5281/zenodo.24564596) |
| Version 1.1.1 | [10.5281/zenodo.24470745](https://doi.org/10.5281/zenodo.24470745) |
| Version 1.1.0 | [10.5281/zenodo.24212586](https://doi.org/10.5281/zenodo.24212586) |

Cite the version actually used. The 1.1.4 DOI is `10.5281/zenodo.25795519`; the concept DOI `10.5281/zenodo.23724291` covers the project across releases. Earlier version DOIs retain their original scope.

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
  doi       = {10.5281/zenodo.25795519},
  url       = {https://github.com/wuwphy/RGZWorkflow/releases/tag/v1.1.4}
}
```

## New in 1.1.4

The eta, omega and zeta three-/four-point class couplings now match the ordered action and an independent native FeynRules export. Twelve interaction coefficients reverse sign; the FP rule corrected in 1.1.1, the quadratic action and all propagators are retained. The single external ghost-pair ordering sign is handled separately in tree comparisons.

**This isolated correction leaves the ordinary one-loop physical QQ amplitude unchanged.** Each of the twelve affected ghost bubbles contains two cubic vertices; the nine affected quartic ghost tadpoles vanish by colour antisymmetry before integration. AV, boxes, external quark residues and the ordinary bosonic NAV have no additional affected ghost vertex. This does not extend to open ghost/source amplitudes or higher loops, and it is distinct from the amplitude-changing FeynCalc colour correction in 1.1.2.

Independent tests compare all thirteen ordered ghost rules directly with the actual class/generic tensors, reject the old signs, check 150 distinct external orders and regenerate the affected ghost routes. The fresh two-kernel example now covers all thirteen interactions. Earlier four-vertex comparisons reused the ordering normalization and did not independently validate it; two-cubic ghost bubbles alone cannot reveal a uniform sign error. See [the derivation and tests](Documentation/GhostAndMixedExamples.md#independent-signs-and-external-ordering) and [release notes](Documentation/Release-1.1.4.md).

### Validation of 1.1.4

All **35 registered regression items completed successfully, with no unrun items**. Three Python release-tool tests and a fresh ghost-rule comparison in separate FeynRules/FeynCalc kernels also passed. The [regression report](https://github.com/wuwphy/RGZWorkflow/releases/download/v1.1.4/regression-report.json) and [validation attachment](https://github.com/wuwphy/RGZWorkflow/releases/download/v1.1.4/RGZWorkflow-1.1.4-validation.zip) retain kernel-startup retry records and source correspondence, including the documentation-only changes made before publication.

These are software and local-physics checks. The complete QQ amplitude was **not recomputed for 1.1.4**, and no new full-amplitude certificate is claimed. Its invariance under this isolated ghost correction follows from the graph-level argument above.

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

## Version history and physical scope

| Version | Main change | Effect on the ordinary one-loop QQ amplitude |
| --- | --- | --- |
| [1.1.1](Documentation/Release-1.1.1.md) | Correct the FP ghost cubic coefficient and its external-ordering comparison. | The inspected closed-FP bubble is unchanged because both vertices reverse sign. |
| [1.1.2](Documentation/Release-1.1.2.md) | Correct the FeynCalc structure-constant contraction error. | **14 of 144 finite coefficients change**, all in the octet first-spin row; the complete M=0 gauge difference still vanishes. |
| [1.1.3](Documentation/Release-1.1.3.md) | Add separated general-gauge UV/IR poles and integration-before-regulator-removal checks to the two notebooks. | Retain the colour-corrected amplitude and establish the integrated-limit statement on the declared domain. |
| [1.1.4](Documentation/Release-1.1.4.md) | Correct eta/omega/zeta vertices and add independent ordered-tensor, permutation and graph-sign checks. | This isolated correction leaves the ordinary one-loop physical amplitude unchanged; open ghost/source amplitudes and higher loops are outside that statement. |

**The finite-amplitude change belongs to the 1.1.2 FeynCalc colour correction.** `RGZLoadFeynCalc[]` checks four colour identities and, if needed, corrects the rule in the current kernel without editing the installed dependency. A version label alone does not establish that the rule is correct. See [the identities, affected versions and upstream fix](Documentation/ColourCorrection.md).

The 1.1.3 integrated-limit derivation uses finite-M Ward identities, retained hard coefficients, soft-region matching and the regulator-independent Landau reference. Its conclusions concern the stated Nf=2 spacelike, mass and branch domain; they do not establish gauge independence at finite M or across singular mass limits. See [the derivation and assumptions](Documentation/IntegratedRegulatorLimit.md).

The historical colour-corrected author calculation, confirmed with 1.1.2 and an initially empty Work, passed 24/24 certification checks on its declared domain. That evidence and earlier regression records retain their original source identities; they are not a fresh complete 1.1.4 calculation. See [completed validation and source correspondence](Documentation/ColourCorrectedValidation.md), the linked version notes and [change history](CHANGELOG.md). The [current electronic coefficient table](Paper/README.md) is reference-only data; it does not certify a live Work directory.

Historical packaging details, self-preparation/resumption changes and earlier validation counts are documented in the version notes rather than repeated here. Published tags and release attachments are preserved.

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

Checks use isolated work directories. The test runner records the FeynCalc/FeynArts environment before **either** `--suite core` or `--suite algebra`, so both runner invocations require those dependencies. The Python release-tool tests and distribution checker need only Python. A fresh action export additionally requires FeynRules in a separate kernel. The release builder targets `artifacts/RGZWorkflow-1.1.4.zip`; preserve the published archive when packaging unreleased changes.

[GPL-3.0-or-later](LICENSE); full text in [COPYING](COPYING). External software is installed separately; see [attribution](THIRD_PARTY.md) and [citation](CITATION.cff).

## License and attribution

The author confirmed on 2026-10-28 that the included code, models and electronic reference table may be distributed under GPL-3.0-or-later, with necessary permissions obtained. This confirmation does not apply the code license to the manuscript or external software. Machine-readable citation metadata are in [CITATION.cff](CITATION.cff).
