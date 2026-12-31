# Biclustering and Ranklustering Analysis

Performs biclustering, ranklustering, or their confirmatory variants on
binary response data. These methods simultaneously cluster both
examinees and items into homogeneous groups (or ordered ranks for
ranklustering). The analysis reveals latent structures and patterns in
the data by creating a matrix with rows and columns arranged to
highlight block structures.

## Usage

``` r
Biclustering(U, ...)

# Default S3 method
Biclustering(U, na = NULL, Z = NULL, w = NULL, ...)

# S3 method for class 'binary'
Biclustering(
  U,
  ncls = 2,
  nfld = 2,
  method = "B",
  estimation = "isotonic",
  conf = NULL,
  conf_class = NULL,
  mic = FALSE,
  maxiter = 1000,
  verbose = FALSE,
  beta1 = 1,
  beta2 = 1,
  init = c("auto", "quantile", "ward", "dual", "legacy"),
  nstart = 10,
  seed = 1,
  mixing = c("equal", "estimate"),
  mixing_field = c("equal", "estimate"),
  ...
)

# S3 method for class 'nominal'
Biclustering(
  U,
  ncls = 2,
  nfld = 2,
  method = "B",
  conf = NULL,
  conf_class = NULL,
  mic = FALSE,
  maxiter = 1000,
  verbose = FALSE,
  alpha = 1,
  mixing = c("equal", "estimate"),
  mixing_field = c("equal", "estimate"),
  ...
)

# S3 method for class 'ordinal'
Biclustering(
  U,
  ncls = 2,
  nfld = 2,
  method = "B",
  estimation = "isotonic",
  conf = NULL,
  conf_class = NULL,
  mic = FALSE,
  maxiter = 1000,
  verbose = FALSE,
  alpha = 1,
  init = c("auto", "quantile", "ward", "legacy"),
  nstart = 10,
  seed = 1,
  mixing = c("equal", "estimate"),
  mixing_field = c("equal", "estimate"),
  ...
)

# S3 method for class 'rated'
Biclustering(
  U,
  ncls = 2,
  nfld = 2,
  method = "R",
  conf = NULL,
  conf_class = NULL,
  maxiter = 1000,
  verbose = FALSE,
  alpha = 1,
  mixing = c("equal", "estimate"),
  mixing_field = c("equal", "estimate"),
  ...
)
```

## Arguments

- U:

  Either an object of class "exametrika" or raw data. When raw data is
  given, it is converted to the exametrika class with the
  [`dataFormat`](https://kosugitti.github.io/exametrika/reference/dataFormat.md)
  function.

- ...:

  Additional arguments passed to specific methods.

- na:

  Values to be treated as missing values.

- Z:

  Missing indicator matrix of type matrix or data.frame. Values of 1
  indicate observed responses, while 0 indicates missing data.

- w:

  Item weight vector specifying the relative importance of each item.

- ncls:

  Number of latent classes/ranks to identify (between 2 and 20).

- nfld:

  Number of latent fields (item clusters) to identify.

- method:

  Analysis method to use (character string):

  - "B" or "Biclustering": Standard biclustering (default for binary and
    ordinal data)

  - "R" or "Ranklustering": Ranklustering with ordered class structure
    (default for rated data, where classes are sorted by correct
    response rate)

- estimation:

  Estimation method for the Field Reference Profiles under Ranklustering
  (`method = "R"`); ignored for plain Biclustering, whose classes are
  unordered:

  - "isotonic": order-restricted estimation, imposing the rank ordering
    directly in the M-step (default). For binary data this is a weighted
    pool-adjacent-violators step, which under the default flat prior is
    the exact order-restricted MLE (Ayer et al. 1955); for ordinal data
    it is the stochastic-order-restricted multinomial MAP, reduced to an
    MLE by treating counts plus Dirichlet pseudocounts as data (El Barmi
    & Dykstra 1994) and solved by an interior point method. Ranks pooled
    by the restriction get exactly the same boundary probability, and
    AIC, BIC and the other indices count each pooled block once.

  - "GTM": the original filter-based smoothing of Shojima (2012).

- conf:

  Confirmatory parameter for pre-specified field assignments. Can be
  either:

  - A vector with items and corresponding fields in sequence

  - A field membership profile matrix (items x fields) with 0/1 values

  - NULL (default) for exploratory analysis where field memberships are
    estimated

- conf_class:

  Confirmatory parameter for pre-specified class assignments on the
  respondent side. Mirrors `conf` but operates on classes. Can be:

  - A vector with respondents and corresponding class indices

  - A class membership profile matrix (respondents x classes) with 0/1
    values

  - NULL (default) for exploratory class estimation When supplied, class
    memberships are held fixed during EM. For Ranklustering
    (`method = "R"`), the neighbour-smoothing step is skipped because
    smoothing pre-specified labels would defeat the purpose of fixing
    them.

- mic:

  Logical; if TRUE, forces Field Reference Profiles to be monotonically
  increasing. Default is FALSE.

- maxiter:

  Maximum number of EM algorithm iterations. Default is 1000.

- verbose:

  Logical; if TRUE, displays progress during estimation. Default is
  FALSE.

- beta1:

  Beta distribution parameter 1 for prior density of field reference
  matrix. Default is 1.

- beta2:

  Beta distribution parameter 2 for prior density of field reference
  matrix. Default is 1.

- init:

  Starting values of the EM (character string), for binary and ordinal
  data. The EM is deterministic but converges to a local optimum, so the
  start matters:

  - "auto" (default): run several starts and keep the fit with the
    largest ELBO. For ordinal data these are "quantile", "ward" and
    `nstart` random starts; for binary data also "legacy" and "dual"
    (since 2.4.0)

  - "quantile": classes from equal-count bins of the respondent score

  - "ward": classes from Ward clustering of the respondent score (does
    not assume equal class sizes)

  - "dual": binary data only. Fields from dual scaling of the
    correct/incorrect indicator matrix: the items are grouped by k-means
    on the coordinates of their correct and incorrect columns in the
    first two dimensions, which separates fields that differ in where
    along the score they rise as well as in their difficulty. Classes as
    in "quantile". Not used with `conf`

  - "legacy": the start used before the starts above existed (ordinal:
    up to 2.2.0, fields by item median and a common class ladder;
    binary: up to 2.3.1, equal blocks of items in order of the correct
    response rate and a common ladder of probabilities); reproduces
    earlier results

  In "quantile" and "ward" the fields start from a Ward clustering of
  the items' class-mean profiles; with `conf` the fields are the given
  ones, and with `conf_class` the classes are the given ones (a single
  data-based start). No single start of "auto" reaches the largest ELBO
  on every data set, which is why all of them are run.

- nstart:

  Number of random starts added to `init = "auto"` (ignored for the
  other `init` values and with `conf_class`). The classes of a random
  start are random; its fields are `conf` if given, and otherwise those
  of the "quantile" start for half of the starts and random for the
  other half. Every random start is first run for 100 EM cycles (at most
  `maxiter`) and only the best 3 by ELBO are run to convergence. Set 0
  for the data-based starts only. With many classes (say `ncls` of 7 or
  more) the default often stops short of the largest ELBO, so raise it
  (e.g. 50 or 100) for such fits and for other data with many local
  optima; this costs time roughly in proportion.

- seed:

  Seed of the random starts (and of the k-means of "dual"). The random
  number stream of the session is left untouched, so the fit is
  reproducible.

- mixing:

  How the class (rank) weights are treated, for binary, ordinal, nominal
  and rated data (the polytomous fits since 2.3.0). `"equal"` (default)
  fixes every class at \\1/C\\, the model of Shojima (2022).
  `"estimate"` updates the weights in the M-step as the mean class
  membership, adds \\C - 1\\ parameters to the test fit indices, and
  returns them in `ClassWeight`. The field weights have their own
  argument, `mixing_field`. See
  [`LCA`](https://kosugitti.github.io/exametrika/reference/LCA.md) for
  when this matters.
  [`M2()`](https://kosugitti.github.io/exametrika/reference/M2.md)
  counts the estimated weights as parameters.

- mixing_field:

  How the field weights are treated, for every response type. `"equal"`
  (default) fixes every field at \\1/F\\, the model of Shojima (2022).
  `"estimate"` updates them as the mean field membership and returns
  them in `FieldWeight`; it can be combined freely with `mixing`. It
  matters when the fields are likely to hold very different numbers of
  items. The \\F - 1\\ weights are parameters, but they are estimated
  from the \\J\\ items however many respondents there are, so BIC, CAIC,
  `BIC_elbo` and `ICL` charge them \\\log J\\ each and every other
  parameter \\\log n\\. A field that runs empty keeps a weight near zero
  and rarely fills again; compare fits with
  [`GridSearch()`](https://kosugitti.github.io/exametrika/reference/GridSearch.md),
  which sets such solutions aside. With `conf` the weights are the given
  shares of the items.
  [`M2()`](https://kosugitti.github.io/exametrika/reference/M2.md) takes
  the field partition as given and does not count the field weights.

- alpha:

  Dirichlet distribution concentration parameter for prior density of
  field reference probabilities. Default is 1.

## Value

An object of class "exametrika" and "Biclustering" containing:

- model:

  Model type indicator (1 for biclustering, 2 for ranklustering)

- msg:

  A character string indicating the model type.

- mic:

  Logical value indicating whether monotonicity constraint was applied

- estimation:

  Binary and ordinal data. The estimator of the Ranklustering,
  `"isotonic"` or `"GTM"`; `NA` for plain Biclustering.

- testlength:

  Number of items in the test

- nobs:

  Number of examinees in the dataset

- n_class:

  Number of latent classes/ranks specified

- n_field:

  Number of latent fields specified

- n_cycle:

  Number of EM iterations performed

- converge:

  Logical value indicating whether the algorithm converged within
  maxiter iterations

- LFD:

  Latent Field Distribution - counts of items assigned to each field

- LRD/LCD:

  Latent Rank/Class Distribution - counts of examinees assigned to each
  class/rank

- FRP:

  For binary data, the Bicluster (Rankluster) Reference Matrix of
  Shojima (2022), an nfld x ncls matrix of correct-response
  probabilities; each row, read along the classes/ranks, is the Field
  Reference Profile of that field. For ordinal, nominal and rated data,
  the same array as `BCRM`, kept for compatibility; use `BCRM`. See
  Details.

- BCRM:

  Ordinal, nominal and rated data (since 2.4.0). The Bicluster Category
  Reference Matrix, an nfld x ncls x maxQ array: element \[f, c, q\] is
  the probability that a member of class/rank c chooses category q on an
  item of field f, and it sums to 1 over q. For ordinal data it is the
  difference of the `BBRM`.

- FieldFRP:

  Rated data only. The binary Field Reference Profile of the correct
  responses (nfld x ncls), the counterpart of `FRP` for binary data.

- BBRM:

  Ordinal data only (since 2.4.0). The Bicluster Boundary Reference
  Matrix, an nfld x ncls x (maxQ + 1) array of upper-cumulative
  probabilities \\P_f(X \ge q \mid c)\\; the first slice is 1 and the
  last is 0, and `FRP[f, c, q] = BBRM[f, c, q] - BBRM[f, c, q + 1]`. The
  order restriction of `estimation = "isotonic"` is imposed on it. The
  third dimension is named by the raw response codes, as in
  `RankUpShift`.

- CategoryShift:

  Nominal and ordinal data only. The amount added to every category code
  to make the codes start at 1; used by
  [`predict.exametrika()`](https://kosugitti.github.io/exametrika/reference/predict.exametrika.md).

- FRPIndex:

  Field Reference Profile indices (Kumagai, 2007) – data.frame with 6
  columns:

  Alpha

  :   Maximum-slope location: class transition where the largest
      increase occurs

  A

  :   Maximum slope: largest consecutive-class difference in the profile

  Beta

  :   Location parameter: class whose FRP value is closest to 0.5

  B

  :   FRP value at the Beta position

  Gamma

  :   Non-monotonicity ratio: proportion of class transitions that
      decrease

  C

  :   Monotonicity violation: sum of negative consecutive-class
      differences (C=0 means perfectly monotone)

  For binary data, computed directly from the FRP matrix (correct
  response rates). For ordinal data, computed from normalized expected
  scores: (E\[score\]-1)/(maxQ-1), which maps expected scores from \[1,
  maxQ\] to \[0, 1\] for comparability with the binary case. Not
  computed for nominal data (no natural category ordering).

- TRP:

  Test Reference Profile - expected score for examinees in each
  class/rank. For ordinal data it is computed from the model since 2.2.0
  (the sum over fields of field size times the field expected score), as
  for binary data, so SOAC and WOAC judge the estimates.

- TRP_empirical:

  Ordinal data only. The same profile from the data: the mean observed
  score of the members of each class/rank, summed over fields. Its
  departure from `TRP` shows how far the model is from the data. Since
  2.2.0.

- RankUpShift:

  Ordinal Ranklustering only (since 2.3.0). An array of rank step x
  field x category boundary: for the step from rank c to rank c + 1, the
  increase of the probability of answering category b or above in the
  field, \\P_f(X \ge b \mid c + 1) - P_f(X \ge b \mid c)\\ (the step of
  `BBRM` between adjacent ranks). It shows which boundary of which field
  moves when a respondent goes up one rank. The boundaries are named by
  the raw response codes. Non-negative under the isotonic estimation
  (values within the solver's tolerance of 1e-6 below zero are set to
  0); a negative entry under GTM is an order violation. Drawn by
  `plot(type = "RankUpShift")`.

- CMD/RMD:

  Class/Rank Membership Distribution - sum of membership probabilities
  across examinees

- FieldMembership:

  Matrix showing the probabilities of each item belonging to each field

- ClassMembership:

  Matrix showing the probabilities of each examinee belonging to each
  class/rank

- mixing:

  `"equal"` or `"estimate"`.

- ClassWeight:

  The class weights used in the fit: \\1/C\\ each, or the estimated
  mixing proportions.

- mixing_field:

  `"equal"` or `"estimate"`. Since 2.4.0.

- FieldWeight:

  The field weights used in the fit: \\1/F\\ each, or the estimated
  mixing proportions. Since 2.4.0.

- SmoothedMembership:

  Matrix of smoothed class membership probabilities after filtering

- FieldEstimated:

  Vector of the most likely field assignments for each item

- ClassEstimated:

  Vector of the most likely class/rank assignments for each examinee

- Students:

  Data frame containing membership probabilities and classification
  information for each examinee. For Ranklustering (binary, rated, and
  ordinal since 2.3.0) it also holds the rank-up odds (membership of the
  next rank up over that of the estimated rank) and the rank-down odds;
  `plot(type = "RankOdds")` draws them for ordinal data.

- FieldAnalysis:

  Matrix showing field analysis results with item-level information

- BFRP:

  Ordinal data only. The expected score of each field in each class/rank
  (nfld x ncls), a list of `Weighted` (membership-weighted) and
  `Observed` (mean observed score of the members).

- quasiFRP:

  Rated data only. The correct response rate of each item in each
  class/rank (nitems x ncls).

- TestFitIndices:

  Model fit indices for evaluating the quality of the clustering
  solution. For rated data this is the binary (correct/incorrect) layer.
  For ordinal data the benchmark has one group per response pattern;
  when almost every pattern is unique it is no yardstick, and NFI to
  RMSEA are `NA`. AIC, BIC and CAIC still compare models on the same
  data.

- TestFitIndicesScore:

  Ordinal data only. Fit indices against a benchmark that groups the
  respondents by total score, as for binary data; see the section on
  total-score groups in Details. Since 2.4.0.

- TestFitIndices_nominal:

  Rated data only. The fit indices of the nominal layer (AIC/BIC/CAIC
  only). The variational quantities of that layer are returned as
  `log_lik_nominal`, `elbo_nominal`, `log_lik_marginal_nominal`,
  `entropy_nominal` and `ICL_nominal`; rated fits do not return the
  plain `elbo`, `log_lik_marginal`, `entropy` and `ICL`, and because `$`
  matches names partially, `fit$elbo` silently returns `elbo_nominal`.

- log_lik:

  Log-likelihood the fit indices are built on. For binary data this is
  the expected log-likelihood of the reference implementation; for
  nominal and ordinal data it is the evidence lower bound (`elbo`) since
  2.2.0. Rated data report the binary layer here and the nominal layer
  with the suffix `_nominal`.

- elbo:

  Evidence lower bound of the observed-data log-likelihood under the
  posterior memberships the EM produced. Exact (equal to the
  observed-data log-likelihood) for a one-mode model; a lower bound for
  biclustering, where the respondent and item posteriors are taken
  independent. Since 2.2.0.

- log_lik_marginal:

  Observed-data log-likelihood of the respondent-side mixture with the
  items fixed at their MAP field assignment. Equal to `elbo` for a
  one-mode model.

- entropy:

  Posterior entropy of the memberships (named: `class`, and `field` for
  biclustering). `elbo` minus this is the expected complete-data
  log-likelihood.

- ICL:

  Integrated completed likelihood criterion (Biernacki, Celeux and
  Govaert, 2000) in its BIC-type approximation, on the same scale as AIC
  and BIC (-2 log scale, smaller is better).

- BIC_elbo:

  `-2 * elbo + k * log(nobs)`, a BIC built on the evidence lower bound
  (smaller is better). Since 2.3.0.

- ICL_exact, ICL_exact_se, ICL_exact_status:

  The exact ICL (since 2.3.0), see
  [`LCA`](https://kosugitti.github.io/exametrika/reference/LCA.md):
  block parameters integrated out under the Dirichlet (Beta) prior,
  memberships at the hard assignment, class weights of the model and
  field weights 1/F. For isotonic Ranklustering the rank order of every
  field enters as its posterior-to-prior probability ratio (Monte
  Carlo); `NA` for the GTM estimation.

- init, init_selected, init_elbo:

  Binary and ordinal data. The `init` requested, the start whose fit is
  returned, and the ELBO reached from each start that was run (`NA` for
  a random start dropped after its short run). Since 2.2.0 for ordinal
  data and 2.4.0 for binary data.

- SOACflg:

  Logical flag indicating whether Strongly Ordinal Alignment Condition
  is satisfied

- WOACflg:

  Logical flag indicating whether Weakly Ordinal Alignment Condition is
  satisfied

## Details

Biclustering simultaneously clusters both rows (examinees) and columns
(items) of a data matrix. Unlike traditional clustering that groups
either rows or columns, biclustering identifies submatrices with similar
patterns. Ranklustering is a variant that imposes an ordinal structure
on the classes, making it suitable for proficiency scaling.

The algorithm uses an Expectation-Maximization approach to iteratively
estimate:

1.  Field membership of items (which items belong to which fields)

2.  Class/rank membership of examinees (which examinees belong to which
    classes)

3.  Field Reference Profiles (probability patterns for each field-class
    combination)

**Reference matrices for binary and polytomous data.** The estimated
probabilities form a reference matrix; a row of it, read along the
classes/ranks, is a profile. For binary data these are the terms of
Shojima (2022): the Bicluster (Rankluster) Reference Matrix, returned as
`FRP`, whose rows are the Field Reference Profiles. Polytomous data are
not covered by the book; exametrika extends the reference matrix in its
own terms:

|  |  |  |  |
|----|----|----|----|
| **Data** | **Element** | **Size** | **Content** |
| binary | `FRP` (Bicluster Reference Matrix) | F x C | P(correct) |
| ordinal, nominal, rated | `BCRM` (Bicluster Category Reference Matrix) | F x C x Q | P(X = q) |
| ordinal | `BBRM` (Bicluster Boundary Reference Matrix) | F x C x (Q + 1) | P(X \>= q) |

For polytomous data a field gives a C x Q table, not a single line, so
its profiles are drawn from the BCRM: `plot(type = "FRP")` shows the
expected score of each field along the classes/ranks and
`plot(type = "FCRP")` the category probabilities. `FRP` is returned for
polytomous data only for compatibility (the same array as `BCRM`).

**Fit against total-score groups (ordinal data).** For binary data the
benchmark model groups the respondents by total score, at most J + 1
groups for J items, and gives every item a free response rate in each
group. `TestFitIndicesScore` carries this over to ordinal data. Category
k of an item with Q categories scores k/Q, so that items with different
numbers of categories weigh the same (with five categories, 0.2, 0.4,
..., 1). The sum of these scores is cut into J + 1 groups (up to 0, up
to 1, ..., up to J), and every item has free category probabilities in
each group. The lowest category scores 1/Q rather than 0, so the lowest
groups are always empty; empty groups are not counted (`n_group`). Q is
the highest category observed on the item. With missing responses the
sum is J times the mean score of the items answered. As for binary data,
the model enters with its expected log-likelihood given the memberships,
not with the ELBO, because the benchmark is told the group of every
respondent. The indices describe how well one model fits. They keep
rising as classes and fields are added, so they must not be used to
choose their numbers; use `BIC_elbo` or `ICL` for that. Nor do the usual
cutoffs apply: with few items, or classes that lie close together, CFI
stays below 1 even for the true model (about .70 to .86 with 6 items and
.85 to .94 with 20 in simulated four-category data; lower still for
binary data and its `TestFitIndices`). Compare models fitted to the same
data.
[`add_M2`](https://kosugitti.github.io/exametrika/reference/add_M2.md)
gives a fit that needs no benchmark.

The confirmatory option allows for pre-specified field assignments,
which is useful when there is prior knowledge about item groupings or
for testing hypothesized structures.

## References

Shojima, K. (2012). Biclustering of binary data matrices using bilinear
models. Behaviormetrika, 39(2), 161-178.

## Examples

``` r
# \donttest{
# Perform Biclustering with Binary method (B)
# Analyze data with 5 fields and 6 classes
result.Bi <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "B")

# Perform Biclustering with Rank method (R)
# Store results for further analysis and visualization
result.Rank <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "R")

# Display the Bicluster Reference Matrix (BRM) as a heatmap
plot(result.Rank, type = "Array")


# Plot Field Reference Profiles (FRP) in a 2x3 grid
# Shows the probability patterns for each field
plot(result.Rank, type = "FRP", nc = 2, nr = 3)


# Plot Rank Membership Profiles (RMP) for students 1-9 in a 3x3 grid
# Shows posterior probability distribution of rank membership
plot(result.Rank, type = "RMP", students = 1:9, nc = 3, nr = 3)


# Example of confirmatory analysis with pre-specified fields
# Assign items 1-10 to field 1, 11-20 to field 2, etc.
field_assignments <- c(rep(1, 10), rep(2, 10), rep(3, 15))
result.Conf <- Biclustering(J35S515, nfld = 3, ncls = 5, conf = field_assignments)
# }
# \donttest{
# Perform Biclustering for nominal sample data()
# Analyze data with 5 fields and 6 classes
result.Bi <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "B")
# }
# \donttest{
# Perform Biclustering for rated sample data
# Analyze data with 5 fields and 6 classes
result.Bi <- Biclustering(J35S5000, nfld = 5, ncls = 6, method = "R")
# }
```
