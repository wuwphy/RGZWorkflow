# Two calculation notebooks

- [Start Here](<RGZWorkflow — Start Here.nb>): action and rules, tree checks, mixed matrix, conventional bare QQ amplitude and D-dimensional form factors. Sections 6–7 independently check the M=0 bare gauge difference and restore the fixed-gauge job.
- [Diagnostics](<RGZWorkflow — Diagnostics.nb>): sections 1–7 cover the fixed-gauge UV/IR, MSbar, mass/coverage and finite checks. Save the explicit input selection, then restart before sections 8–12: representative row and diagram classes → finite-M Ward relations → hard coefficients → soft regions → integrated M→0 and distinguished-pole conclusion.

Both notebooks are input-only, use Work, and load FeynRules and FeynCalc in separate kernels. See [the integrated-limit derivation](../Documentation/IntegratedRegulatorLimit.md) for scope and source selection. A zero hard gauge difference alone is insufficient to justify integration before the regulator limit. The integrated-limit derivation does not upgrade production certificate flags.

Start with the [quark bubble](../Documentation/QuarkBubbleWalkthrough.md) or the [ghost and mixed examples](../Documentation/GhostAndMixedExamples.md) for small independent tensor and integral checks. No new PT continuation research is included in this release.

The step-by-step [reproduction guide](../Documentation/Reproducibility.md) explains the kernel boundaries and evidence scope. Diagnostics uses static summaries: complete expressions remain in result files. For a partial pole summary, reload the helper and use `rgzRevisionRebuildPoleTable[revisionOutput]`; see the [recovery instructions](../Documentation/IntegratedRegulatorLimit.md#repairing-a-partial-class-pole-summary).
