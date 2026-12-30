# Paper companion

Wan Wu, *Gauge-parameter cancellation and finite form factors in one-loop quark scattering in the refined Gribov-Zwanziger framework*, [arXiv:2610.38463](https://arxiv.org/abs/2610.38463).

## Current colour-corrected electronic table

The main-branch [electronic table](data/form-factors.wl) now corresponds to the **colour-corrected author calculation completed on 26 November 2026**. It contains eight colour-spin rows and 144 coefficients over 31 functions (the rational term and 30 scalar-integral functions). The author's revised export is preserved exactly apart from the SPDX/copyright header. Function indices are zero based; row prefactors already include the common loop normalization.

[provenance.json](provenance.json) records the distributed table hash, the original revised-export hash, the colour-corrected manuscript snapshot PDF hashes, the coefficient-block hash, and the original 144-check export record with its calculation-file hashes. The source fingerprint matches the [completed colour-corrected run](../Evidence/colour-corrected-run-2026-11-26.json). Relative to the historical table, 14 coefficients change, all in the octet first-spin row; the other seven rows and integral catalogue are unchanged. The PDFs and Work caches are not bundled. A later manuscript revision must be checked against this corrected export; a directory name alone does not establish correspondence.

Load the table with `RGZPaperResult[]`. It remains inert reference data: `ReferenceOnly -> True` and `CurrentTaskCertified -> False`. Synchronizing the table does not independently regenerate all Feynman graphs or create a new calculation certificate. See [verification scope](../Documentation/OpenChecks.md).

## Historical releases

The pre-correction electronic table remains available in [the v1.1.3 tagged snapshot](https://github.com/wuwphy/RGZWorkflow/tree/v1.1.3/Paper) and earlier Git history. Existing GitHub/Zenodo release attachments are unchanged by this main-branch data update. Their old paper-table equality records retain their original scope and must not be interpreted as checks of the corrected result.

The colour correction changes the finite amplitude; its checked gauge difference remains zero. See [colour correction](../Documentation/ColourCorrection.md), [calculation provenance](../Documentation/ColourCorrectedValidation.md) and [reproduction](../Documentation/Reproducibility.md).
