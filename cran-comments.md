## Submission of 2.4.0

This is a feature release. The previous version, 2.3.1, was accepted on
2026-11-30.

* New functions: `BNM_exact()` (exact structure learning for Bayesian network
  models under an item order) and `OrderCheck()` (violations of the stochastic
  order of the ranks in an ordinal biclustering).
* Binary `Biclustering()` now tries several starting points and keeps the best
  fit, so its results differ from 2.3.1 on many data sets.
  `init = "legacy"` reproduces the earlier results. The change is described at
  the top of NEWS.md.
* Polytomous biclustering fits return the reference matrices under new names
  (`BCRM`, and `BBRM` for ordinal data); the existing `FRP` is kept. The
  return values on the help pages were checked against the objects returned.

## Test environments

* local macOS (aarch64-apple-darwin), R 4.6.2: [TO BE FILLED]
* R-hub v2 (GitHub Actions): [TO BE FILLED]
* win-builder R-devel: [TO BE FILLED]

## R CMD check results

[TO BE FILLED]

## Reverse dependencies

ggExametrika is the only reverse dependency on CRAN. All tests of its current
version (1.3.0) pass with this version of exametrika.
