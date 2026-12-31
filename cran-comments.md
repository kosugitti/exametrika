## Submission of 2.4.0

This is a feature release. The previous version, 2.3.1, was accepted on
2026-11-30.

* Bug fix: the order-restricted (isotonic) estimator for ordinal data, the
  default of `LRA()` and of `Biclustering(method = "R")`, could return ranks
  that violate the order it is meant to impose, and counted too many
  parameters. Estimates and fit indices of these models can differ from 2.3.1.
* Bug fix: the degrees of freedom of the benchmark model in ordinal
  `Biclustering()` were wrong.
* Binary `Biclustering()` now tries several starting points and keeps the best
  fit, so its results differ from 2.3.1 on many data sets.
  `init = "legacy"` reproduces the earlier results.
* New functions: `BNM_exact()` (exact structure learning for Bayesian network
  models under an item order) and `OrderCheck()` (violations of the stochastic
  order of the ranks in an ordinal biclustering).
* Ordinal biclustering fits also report fit indices against a benchmark model
  based on total-score groups.
* The `mixing` argument of `Biclustering()` can now estimate the weights of
  the fields as well as those of the classes or ranks. The former value
  `"estimate"`, also in `LCA()` and `LRA()`, is deprecated: it still works,
  with a warning.
* Polytomous biclustering fits return the reference matrices under new names
  (`BCRM`, and `BBRM` for ordinal data); the existing `FRP` is kept.

All changes are described in NEWS.md.

## Test environments

* local macOS (aarch64-apple-darwin), R 4.6.2: 1 NOTE (see below)
* R-hub v2 (GitHub Actions), R-devel: linux, macos-arm64, windows, nold: OK
* win-builder R-devel: [PENDING]

## R CMD check results

0 errors | 0 warnings | 1 note

The note appears only on the local macOS machine: the HTML version of the
manual was not validated because the installed HTML Tidy is too old. It does not
appear on R-hub or win-builder.

## Reverse dependencies

ggExametrika is the only reverse dependency on CRAN. All tests of its current
version (1.3.0) pass with this version of exametrika.
