# Tools

- `DiagnosticsCompatibility.wl`, `WeightedAuditResume.wl`: required runtime audit adapters, loaded by the root entry point. Their bytes are preserved to retain existing audit identities.
- `build_examples.wls`, `notebook_cells.json`: rebuild the two clean input-only notebooks. Back up evaluated notebooks before using the builder.
- `compare_paper_result.wls`: exact comparison of the computed scalar result with the inert paper table.
- `run_tests.py`: essential fresh-kernel checks in isolated work directories.
- `check_sources.wls`, `check_notebooks.wls`: source syntax and clean notebook validation.
- `check_release.py`, `update_manifest.py --write`, `build_release.py`: validate files and create the source ZIP. Work, artifacts and generated run logs are excluded.


- `SelfPreparationResume.wl`: select indexed checkpoint data before hashing, preserve verified legacy identities and resume completed source-checked mass-limit sums. Loaded by the root entry point; can be loaded into a stopped existing kernel. It also removes nested Dynamic from self-preparation monitoring.

- `IntegratedRegulatorLimit.wl`: optional native Ward, hard/soft-region and distinguished-pole derivation used in Diagnostics 8–12. Source paths are saved from the current calculation in section 7; results remain inside Work. See [the derivation](../Documentation/IntegratedRegulatorLimit.md).

- `IntegratedRegulatorChecks.wl`: independent mixed/NAV pole extraction, exact all-angle NAV/subtracted-box denominator and numerator checks, and the Landau-reference regulator check. Called explicitly in Diagnostics after the original soft-region calculations; no production certificate is changed.

`rgzRevisionMixedRemainder` in the same helper completes the mixed-master remainder step by an exact incomplete-beta representation, source-linked raw pole bounds and generic-D region matching. The original conclusion now requires this additional check.

`rgzRevisionBrief`, `rgzRevisionRowOverview` and `rgzRevisionPoleOverview` provide static displays only. They do not simplify formulas, write verification flags or discard full results.
