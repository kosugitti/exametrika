# Exact Structure Learning for BNM under an Item Order

Finds the DAG with the smallest BIC among all DAGs whose edges point
from earlier to later items in a given item order, with at most
`maxParents` parents per item. The result is the exact optimum over the
same search space that
[`BNM_GA()`](https://kosugitti.github.io/exametrika/reference/BNM_GA.md)
and
[`BNM_PBIL()`](https://kosugitti.github.io/exametrika/reference/BNM_PBIL.md)
explore by random search.

## Usage

``` r
BNM_exact(
  U,
  na = NULL,
  Z = NULL,
  w = NULL,
  maxParents = 2,
  order = NULL,
  precedence = NULL,
  n_alt = 1,
  beta1 = 1,
  beta2 = 1,
  verbose = FALSE
)
```

## Arguments

- U:

  U is either a data class of exametrika, or raw data. When raw data is
  given, it is converted to the exametrika class with the
  [dataFormat](https://kosugitti.github.io/exametrika/reference/dataFormat.md)
  function.

- na:

  na argument specifies the numbers or characters to be treated as
  missing values.

- Z:

  Z is a missing indicator matrix of the type matrix or data.frame

- w:

  w is item weight vector

- maxParents:

  Maximum number of parents per item. The default is 2. `Inf` removes
  the limit (every subset of the earlier items is tried, which is
  feasible only for a small number of items).

- order:

  Item order that fixes the edge directions, root side first: a vector
  of item labels or column numbers containing every item exactly once.
  The default `NULL` uses the correct response rate in decreasing order,
  as
  [`BNM_GA()`](https://kosugitti.github.io/exametrika/reference/BNM_GA.md)
  and
  [`BNM_PBIL()`](https://kosugitti.github.io/exametrika/reference/BNM_PBIL.md)
  do.

- precedence:

  Optional pairwise constraints on the order: a two-column matrix or
  data frame of item labels or column numbers, each row meaning "the
  first item comes before the second". See Details.

- n_alt:

  Number of parent sets to report per item in `alternatives`, the best
  one included. The default is 1 (only the selected set).

- beta1:

  Beta distribution parameter 1 for the conditional correct response
  rates, as in
  [`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md).
  The default is 1.

- beta2:

  Beta distribution parameter 2, as in
  [`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md).
  The default is 1.

- verbose:

  verbose output Flag. default is FALSE

## Value

An object of class `c("exametrika", "BNM")`, the
[`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md) fit
of the selected DAG, with these additional elements:

- item_order:

  The item order that was used (item labels, root side first).

- maxParents:

  The parent limit that was used.

- n_sets:

  The number of parent sets evaluated.

- alternatives:

  A data frame with one row per item and rank: `Item`, `Rank`, `Parents`
  (comma-separated, `"No Parents"` for the empty set), `n_parents` and
  `delta_BIC` (BIC increase over the item's best set; 0 for rank 1).

All elements of
[`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md)
(`adj`, `param`, `CCRR_table`, `TestFitIndices`, ...) are present as
well, so [`print()`](https://rdrr.io/r/base/print.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) and the
ggExametrika functions work as for
[`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md).

## Details

**What is searched.**
[`BNM_GA()`](https://kosugitti.github.io/exametrika/reference/BNM_GA.md)
and
[`BNM_PBIL()`](https://kosugitti.github.io/exametrika/reference/BNM_PBIL.md)
sort the items by their correct response rate (easiest first) and only
consider edges from an earlier item to a later one (the upper triangle
of the adjacency matrix), with at most `maxParents` parents per item.
`BNM_exact()` searches the same space, but exhaustively instead of by a
genetic algorithm.

**Why the exhaustive search is exact and cheap.** Two facts make the
problem split into one small problem per item:

1.  The BIC of a BNM is a constant (depending on the data only) plus a
    sum of item-wise terms, and the term of an item depends only on that
    item and its own parents.

2.  Since parents are always taken from earlier items, no choice of
    parent sets can create a cycle.

Hence, for each item, every parent set of size `0, ..., maxParents`
drawn from the earlier items is tried, and the one with the smallest
item-wise term is kept. Putting the item-wise winners together gives the
DAG with the smallest BIC in the search space. No random numbers are
used, so the result does not depend on a seed. The returned BIC is the
one [`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md)
computes for the selected DAG.

**Computational cost.** With `J` items the number of parent sets tried
is \\\sum\_{m=0}^{M} \binom{J}{m+1}\\ for `maxParents = M`, i.e.
`J + choose(J, 2) + choose(J, 3)` for the default `M = 2` (20,875 sets
for 50 items, 166,750 for 100 items) and one more term, `choose(J, 4)`,
for `M = 3` (251,175 and 4,087,975). Each set costs one pass over the
data, so the time grows linearly in the number of respondents. As a
rough guide, 100 items with 5,000 respondents take tens of seconds with
`maxParents = 2` and several minutes with `maxParents = 3`;
`maxParents = 4` with 100 items is a matter of hours. A message reports
the number of sets before a long search starts.

**The item order matters.** Edge directions are fixed by the item order,
not learned from the data. The default order is the correct response
rate, which depends on how the responses were scored: when a polytomous
scale is dichotomized, changing the cut-off of a single item can move it
from the end to the top of the order and reverse all of its edges. Use
`order` to give a substantively justified order, or `precedence` to
impose only some pairwise constraints.

**Partial orders (`precedence`).** Each row `(from, to)` of `precedence`
requires `from` to be placed before `to`. The order actually used is the
base order (`order`, or the correct response rate if `order` is `NULL`)
changed as little as possible: items are taken one at a time, each time
choosing, among the items whose required predecessors are already
placed, the one that comes first in the base order. A constraint only
fixes the direction an edge would have; it does not force the edge to
exist. Constraints that contradict each other (a cycle) are an error.
Searching over all orders compatible with a partial order is not done
here: it would no longer split into item-wise problems (its cost grows
as \\2^J\\), and BIC cannot tell the directions of Markov-equivalent
DAGs apart anyway.

**Runners-up (`n_alt`).** With `n_alt > 1` the best `n_alt` parent sets
of every item are returned in `alternatives`, with the BIC difference
from the item's best set. Because the BIC splits into item-wise terms,
the difference is exactly how much the total BIC would rise if only that
item's parent set were swapped. Items whose best and second-best sets
differ by little (for example less than 2) have parents that the data do
not pin down.

## References

Shojima, K. (2022). Test Data Engineering: Latent Rank Analysis,
Biclustering, and Bayesian Network (Behaviormetrics: Quantitative
Approaches to Human Behavior, 13), Springer.

## See also

[`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md),
[`BNM_GA()`](https://kosugitti.github.io/exametrika/reference/BNM_GA.md),
[`BNM_PBIL()`](https://kosugitti.github.io/exametrika/reference/BNM_PBIL.md)

## Examples

``` r
# Exact search over the correct-response-rate order (the space BNM_GA() searches)
fit <- BNM_exact(J5S10)
fit
#> Adjacency Matrix
#>        Item01 Item02 Item03 Item04 Item05
#> Item01      0      0      0      1      0
#> Item02      0      0      0      0      0
#> Item03      0      0      0      0      0
#> Item04      0      0      0      0      0
#> Item05      0      0      0      0      0
#> [1] "Your graph is an acyclic graph."

#> 
#> Parameter Learning
#>        PIRP 1 PIRP 2
#> Item01    0.6       
#> Item02    0.4       
#> Item03    0.9       
#> Item04    0.0    0.5
#> Item05    0.4       
#> 
#> Conditional Correct Response Rate
#>   Child Item N of Parents Parent Items       PIRP Conditional CRR
#> 1     Item01            0   No Parents No Pattern           0.600
#> 2     Item02            0   No Parents No Pattern           0.400
#> 3     Item03            0   No Parents No Pattern           0.900
#> 4     Item04            1       Item01          0           0.000
#> 5     Item04            1       Item01          1           0.500
#> 6     Item05            0   No Parents No Pattern           0.400
#> 
#> Model Fit Indices
#>                  value
#> model_log_like -27.600
#> bench_log_like  -8.935
#> null_log_like  -28.882
#> model_Chi_sq    37.330
#> null_Chi_sq     39.894
#> model_df        24.000
#> null_df         25.000
#> NFI              0.064
#> RFI              0.025
#> IFI              0.161
#> TLI              0.068
#> CFI              0.105
#> RMSEA            0.248
#> AIC            -10.670
#> CAIC           -41.932
#> BIC            -17.932

# Item02 must precede Item03; report the best three parent sets per item
fit2 <- BNM_exact(J5S10,
  precedence = data.frame(from = "Item02", to = "Item03"),
  n_alt = 3
)
fit2$item_order
#> [1] "Item01" "Item02" "Item03" "Item05" "Item04"
fit2$alternatives
#>      Item Rank        Parents n_parents delta_BIC
#> 1  Item01    1     No Parents         0 0.0000000
#> 2  Item02    1     No Parents         0 0.0000000
#> 3  Item02    2         Item01         1 1.6587991
#> 4  Item03    1     No Parents         0 0.0000000
#> 5  Item03    2         Item01         1 0.2996068
#> 6  Item03    3         Item02         1 1.2076601
#> 7  Item05    1     No Parents         0 0.0000000
#> 8  Item05    2         Item03         1 1.2076601
#> 9  Item05    3         Item01         1 2.0256992
#> 10 Item04    1         Item01         1 0.0000000
#> 11 Item04    2 Item01, Item05         2 0.7860852
#> 12 Item04    3     No Parents         0 1.5969348
```
