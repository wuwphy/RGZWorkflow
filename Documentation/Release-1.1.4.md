# RGZWorkflow 1.1.4

Prepared: 30 December 2026.

## Ordered auxiliary-ghost vertices

The twelve eta, omega and zeta interaction coefficients in `.mod` now match the
antighost-first rules derived from the unchanged `.fr` action and independently
exported by FeynRules. For each class these are the A, xi, xi-xi and A-xi vertices.
The quadratic action, ghost covariances, generic tensor basis and FP coupling
corrected in 1.1.1 are retained.

The tree comparison separates the external-state ordering sign for a single
matching ghost pair in a three-/four-point tree. It does not apply that rule to
multiple ghost pairs or mixed quark/ghost inputs. Previously the comparison could
hide an incorrect class sign behind the external-state sign. The 1.1.1 correction
was explicitly limited to FP; the auxiliary rules were never corrected there.
They were retained through 1.1.2 and 1.1.3, rather than regressing after a fix.

## Consequence for the ordinary one-loop QQ amplitude

**This isolated correction does not change that amplitude, including its finite
coefficients and gauge difference.** The affected mixed two-point contributions
have two possible one-loop topologies:

- Twelve ghost bubbles contain two corrected cubic vertices. Their sign product
  is unchanged: `(-1)^2=1`, before projection or integration.
- Nine single-quartic-vertex ghost tadpoles, in A-xi, xi-A and xi-xi, contain the
  colour factor `f[a,a,e]=0`. Their original integrands and both projections
  vanish before integration. No scaleless UV/IR information is discarded here.

The minimal quark AV, boxes and external residues have no auxiliary ghost
vertex; the ordinary NAV uses cubic bosonic field-matrix connections. Thus no
other affected vertex enters this physical one-loop amplitude. The argument is
not a claim about open ghost chains, source amplitudes or higher loops.

This is separate from the FeynCalc `SUNSimplify` contraction correction in 1.1.2,
which changed 14 of 144 finite coefficients in the octet first-spin row. Those
corrected amplitude formulas and all integrated-limit tools from 1.1.3 remain.

## Independent validation

- `Tests/GhostVertexRules.wls` reconstructs all thirteen ordered tensors directly
  from the actual class coefficients and generic bases, independently of
  `CreateFeynAmp` and the comparison normalization. It checks the native action
  fixture's source hash, rejects the old auxiliary signs and excludes vacuous
  zero references. A fresh action export can replace the fixture at runtime.
- `Tests/GhostVertexOrdering.wls` checks all 150 distinct external orders against
  actual FeynArts amplitudes with Grassmann permutation parity. The historical
  `Tests/FPGhostConvention.wls` entry point now invokes this expanded check.
- `Tests/GhostAmplitudeSigns.wls` regenerates the twelve affected bubbles and
  nine quartic tadpoles in temporary Work, checking the raw colour zeros and
  both projections. `Examples/GhostBubble.wls` retains independent tensor,
  projection and integral comparisons for all four U classes.
- `GhostActionRules.wls` and `GhostModelRules.wls` now compare all thirteen
  supported ghost interactions in separate fresh FeynRules/FeynCalc kernels.

### Notebook coverage and commands

The new ghost-specific tests are included in the distribution and registered in
both the algebra and all-test suites. They are **not extra executable cells in
the two main notebooks**. Start Here's existing all-vertex and all-order checks
use the corrected rules, but do not independently replace these tests:

```sh
WolframKernel -noinit -noprompt -script Tests/GhostVertexRules.wls
WolframKernel -noinit -noprompt -script Tests/GhostVertexOrdering.wls
WolframKernel -noinit -noprompt -script Tests/GhostAmplitudeSigns.wls
```

Run from the project directory, in separate fresh kernels. Diagnostics retains
the UV/IR, MSbar, finite-part and regulator-limit checks; neither notebook was
fully rerun for this release. The separate action/model example requires fresh
FeynRules and FeynCalc kernels as described in the ghost walkthrough.

Release regressions launch fresh kernels with `-noinit -noprompt` so local
Wolfram initialization files do not alter the test environment.

The accompanying release regression report records the checks actually run on
this source snapshot. It is not a fresh complete-amplitude calculation or a new
S-matrix/source-identity certificate. Historical certificates and Work are not
rewritten or relabelled.

## Reference data, notebooks and distribution

This release includes the revised colour-corrected electronic paper table already
synchronized on main after 1.1.3. Its 14 coefficient differences relative to the
historical table originate from 1.1.2's colour correction, not this ghost patch.
The reader remains reference-only and does not certify a live calculation.

The two input-only notebooks keep the main calculation and integrated-limit
sequence from 1.1.3. Their version labels are updated; there is no third required
notebook and no new PT/background-field/effective-charge continuation research.
The default working directory remains `Work/`. The source ZIP includes no Work
caches, sessions, saved notebook outputs or third-party dependencies.

Start in a fresh kernel and use an empty Work for a new source-bound run. Do not
reuse or relabel a historical session as a newly verified 1.1.4 calculation.

## Citation

A version-specific DOI for 1.1.4 has not yet been assigned. The project concept
DOI is [10.5281/zenodo.23724291](https://doi.org/10.5281/zenodo.23724291).
The 1.1.3 DOI remains attached to 1.1.3 and is not reassigned to this release.
The version-specific DOI is assigned by the Zenodo deposit; check the GitHub
release page for its eventual identifier. The concept DOI above is not a
version-specific DOI.
