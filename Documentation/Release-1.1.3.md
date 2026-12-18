# RGZWorkflow 1.1.3 — 18 December 2026

This release adds reproducible checks of integration before removal of the Stueckelberg regulator in the conventional Nf=2, massless distinct-flavour quark-scattering calculation. It retains the 1.1.1 ghost convention and 1.1.2 colour corrections. The production amplitude formulas are unchanged relative to 1.1.2.

## Calculation route

- **Start Here:** action and model rules, tree checks, mixed matrix, bare amplitude, D-dimensional form factors and the independent M=0 gauge difference.
- **Diagnostics 1–7:** UV/IR accounting, MSbar, mass and graph-weighted audits.
- **Diagnostics 8–12:** the representative octet/spin row, eight diagram classes, finite-M Ward identities, retained hard integrals, soft matching and integrated regulator-limit checks.

Both notebooks are clean, input-only files. Generated data stay in `Work/`. The saved fixed/symbolic input selection is used across the documented fresh-kernel boundary. No author cache identifier is required.

## New verification

- Independent mixed/NAV pole extraction, with the second NAV placement obtained by exchange of the two massless external currents.
- All-angle numerator and denominator checks supporting the NAV/subtracted-box Euclidean bound.
- Landau-reference regulator independence checked against the local model and all native NAV attachments.
- Exact dimensional mixed-master remainder control, including all 26 raw coefficient shards and 11 small-mass bubble checkpoints. The 11 required mixed checks pass; the final integrated-limit summary passes all 15 source-linked checks on the stated domain.

These results apply at fixed positive alpha, nonexceptional spacelike transfer, positive RGZ parameters, nondegenerate poles and the stated branch/IR prescription. They establish the vanishing integrated gauge difference and its separately distinguished UV/IR and amplitude-level MSbar statements on that domain. They do not assert finite-M gauge independence, uniform alpha-to-zero or singular-mass limits, unrestricted threshold continuation, or determine all off-shell source counterterms.

## Notebook and accounting fixes

- Static summaries replace unbounded formula/provenance dumps; complete expressions remain in result files.
- The eight-class pole-table producer records its projection difference and rejects incomplete inventories before writing.
- Older complete tables without that field remain readable: the difference is recomputed from actual residues. Empty tables return an explicit incomplete-input failure.
- `rgzRevisionRebuildPoleTable` reconstructs a summary from eight existing source-matched records without recomputing diagrams. Nine targeted regressions include an intentionally wrong residue, which remains a failed check.
- Scaleless retention, current-source AV checks, explicit input selection and the self-preparation resume fixes remain in the calculation route.

## Validation and scope

The release assets include the source ZIP, checksums and a validation summary distinguishing current targeted/source checks, the checked calculation records, and the earlier 31-process regression snapshot. That earlier complete regression is not presented as a fresh run on the final snapshot. No full-amplitude recomputation or production-certificate upgrade was performed by the release-packaging operation.

No new PT/background-field continuation, effective-charge, Nf=3 or lattice-fitting research, computed Work data or third-party packages is included. Historical releases are preserved. The published version DOI is [10.5281/zenodo.25383339](https://doi.org/10.5281/zenodo.25383339). The 1.1.2 DOI identifies the preceding release.
