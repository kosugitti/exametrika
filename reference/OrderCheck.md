# Check the Stochastic Order of the Ranks in an Ordinal Biclustering

Counts the places where the probability of answering category b or
above, \\P_f(X \ge b)\\, goes down from one rank to the next in a fitted
ordinal
[`Biclustering`](https://kosugitti.github.io/exametrika/reference/Biclustering.md).
When there is none, every field satisfies the stochastic order: a higher
rank is at least as likely to pass every category boundary.

## Usage

``` r
OrderCheck(fit, tol = 1e-06)
```

## Arguments

- fit:

  A fitted
  [`Biclustering`](https://kosugitti.github.io/exametrika/reference/Biclustering.md)
  on ordinal data.

- tol:

  Non-negative number. Decreases up to this size are not counted.
  Default 1e-6.

## Value

An object of class `c("exametrika", "OrderCheck")` with

- ordered:

  TRUE if there is no violation.

- n_viol:

  Number of violations over all fields.

- max_viol:

  Size of the largest violation (0 if none).

- sum_viol:

  Sum of the sizes of the violations.

- fields:

  Data frame, one row per field: `Field`, `n_viol`, `max_viol` and
  `sum_viol`.

- violations:

  Data frame, one row per violation, the largest first: `Field`, `from`
  and `to` (the two ranks or classes), `boundary` (named by the raw
  response codes) and `increment` (negative).

- increment:

  Array of all increments, rank step x field x boundary, arranged as
  `RankUpShift` of the fit.

- class_order:

  The classes or ranks in the order used.

- SOACflg, WOACflg:

  The flags of the fit, for comparison. For `method = "B"` they refer to
  the classes before the sorting.

- tol:

  The tolerance used.

## Details

For every field f, every step from a rank c to the next and every
category boundary b, the increment \$\$P_f(X \ge b \mid c + 1) - P_f(X
\ge b \mid c)\$\$ is taken from the estimated `BBRM`. A negative
increment is a violation, and its size is the absolute value of the
increment. Increments between `-tol` and 0 are set to 0, because the
isotonic estimation stops at a tolerance of 1e-6.

**Difference from SOAC and WOAC.** The strongly and weakly ordinal
alignment conditions of the fit judge expected scores: SOAC looks at the
expected score of each field, WOAC at that of the whole test. An
expected score can rise while the probability of passing one of the
boundaries falls, so a fit with `SOACflg = TRUE` may still have
violations here. The reverse does not happen beyond the tolerances:
without violations every expected score is non-decreasing.

**Which fits.** Ranklustering with `estimation = "isotonic"` imposes the
order, so it has no violation. `estimation = "GTM"` does not impose it.
The classes of `method = "B"` have no order; they are first sorted by
their expected test score (`TRP`), and `class_order` gives the order
used. Other response types and
[`Biclustering_IRM`](https://kosugitti.github.io/exametrika/reference/Biclustering_IRM.md)
are not supported.

The function describes the estimated probabilities. It is not a test:
whether a violation is larger than sampling error is not judged.

## See also

[`Biclustering`](https://kosugitti.github.io/exametrika/reference/Biclustering.md);
`plot(fit, type = "RankUpShift")` draws the increments of a
Ranklustering.
[`MonotonicityCheck`](https://kosugitti.github.io/exametrika/reference/MonotonicityCheck.md)
examines the items before a model is fitted.

## Examples

``` r
# \donttest{
fit <- Biclustering(J35S500, ncls = 5, nfld = 4, method = "R", estimation = "GTM")
OrderCheck(fit)
#> Stochastic order of the ranks: P(X >= b) from one rank to the next
#> Ordered: FALSE   Violations: 12 of 64 steps   (tolerance 1e-06)
#> SOAC: FALSE   WOAC: TRUE   (these judge expected scores, not P(X >= b))
#> 
#> By field
#>   Field n_viol max_viol sum_viol
#>  Field1      6    0.015    0.043
#>  Field2      0    0.000    0.000
#>  Field3      2    0.006    0.011
#>  Field4      4    0.020    0.029
#> 
#> Largest violations
#>   Field  from    to boundary increment
#>  Field4 Rank4 Rank5      >=5    -0.020
#>  Field1 Rank1 Rank2      >=5    -0.015
#>  Field1 Rank1 Rank2      >=2    -0.009
#>  Field1 Rank1 Rank2      >=4    -0.008
#>  Field1 Rank1 Rank2      >=3    -0.007
#>  Field3 Rank1 Rank2      >=4    -0.006
#>  Field4 Rank3 Rank4      >=3    -0.006
#>  Field3 Rank1 Rank2      >=2    -0.005
#>  Field4 Rank4 Rank5      >=4    -0.003
#>  Field1 Rank3 Rank4      >=4    -0.003
#> ... 2 more in $violations
# }
```
