# Verification scope and remaining checks

## Established on the stated domain

The December 18 colour-corrected Nf=2 calculation passes the 15 source-linked [integrated-limit requirements](IntegratedRegulatorLimit.md). The hard gauge difference vanishes at symbolic D; explicit soft terms cancel before Laurent expansion; NAV/subtracted-box bounds and the exact-master mixed remainder control the remaining regions. Independent class extraction distinguishes the UV and IR residues. Together with the Landau-reference check, this establishes the common integrated-limit amplitude and its amplitude-level MSbar gauge independence on the declared positive-parameter, spacelike, nondegenerate branch domain.

These checks do not alter production certificate flags. Targeted regressions, historical full regressions and the physical calculation have different scopes; see [reproducibility](Reproducibility.md).

## Still separate physics tasks

- Independently enumerate and match every graph in the complete mixed-field sum, including symmetry factors, auxiliary colour multiplicities and ghost signs. The small quark, ghost and mixed examples provide local independent checks, not this complete enumeration.
- Extend the gauge/region argument beyond its fixed positive-alpha, positive-parameter spacelike domain, including degenerate poles, threshold crossings or uniform singular limits. Finite-M gauge independence is not claimed.
- Independently audit absolute finite parts and their branch/IR continuation beyond the established gauge-difference identities. Equality of gauge differences alone does not determine a common gauge-independent contribution.
- Perform and document a third-party full reproduction from an empty cache. Author-run and source-linked evidence must retain their original provenance.

New PT/background-field kernels, mass/kinetic separation, effective charges, Nf=3 evolution and lattice comparisons are research tasks outside the 1.1.3 release. They are not prerequisites for the conventional Nf=2 calculation documented here.

## Resolved implementation findings

Mass-restoration caches now bind actual physical substitutions and validate master/coefficient rows. Graph evaluation validates the loop measure and incomplete results. Amplitude reads bind assembly inputs; prepared self energies validate their source and value. Empty vertex selections return `NotChecked`, and headless startup avoids the diagnosed frontend-only message. The eight-class pole reader rejects partial tables and reconstructs the projection transfer from actual residues. These fixes have targeted regressions; they do not replace the remaining physics work above. Historical details are in the [changelog](../CHANGELOG.md).

The 1.1.4 auxiliary-ghost correction resolves the eta/omega/zeta
ordered-vertex sign discrepancy through four legs. Direct ordered class/generic
versus action tests are independent of the external-state normalization; the
updated examples also cover all thirteen ghost vertices. The earlier four-A-vertex
comparison reused that normalization and does not independently establish its
correctness. The double-cubic QQ bubbles are unchanged and the single-quartic
ones vanish before integration. See [the scoped checks](GhostAndMixedExamples.md#independent-signs-and-external-ordering).
This does not close the independent complete-graph correspondence or the
source/off-shell Slavnov–Taylor identity listed above.
