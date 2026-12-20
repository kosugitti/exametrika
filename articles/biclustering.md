# Biclustering and Ranklustering

> **Note**: Some computationally intensive examples below are shown with
> `eval=FALSE` to keep CRAN build times short. For full rendered output,
> see the [pkgdown
> site](https://kosugitti.github.io/exametrika/articles/biclustering.html).

``` r

library(exametrika)
```

## Biclustering and Ranklustering

Biclustering and Ranklustering simultaneously cluster items into fields
and examinees into classes/ranks. The difference is specified via the
`method` option:

- `method = "B"`: Biclustering (no filtering matrix)
- `method = "R"`: Ranklustering (with filtering matrix for ordered
  ranks)

### Biclustering

``` r

Biclustering(J35S515, nfld = 5, ncls = 6, method = "B")
#> Biclustering Analysis
#> 
#> Bicluster Reference Matrix (FRP)
#>        Class1 Class2 Class3 Class4 Class5 Class6
#> Field1 0.2029 0.2181  0.532 0.4447  0.696  1.000
#> Field2 0.5898 0.8500  0.877 0.8893  0.949  1.000
#> Field3 0.0226 0.0266  0.053 0.0398  0.154  0.983
#> Field4 0.0523 0.0608  0.245 0.2065  0.633  0.983
#> Field5 0.0516 0.2922  0.376 0.9032  0.989  1.000
#> 
#> Field Reference Profile Indices
#>        Alpha     A Beta     B Gamma       C
#> Field1     2 0.314    3 0.532   0.2 -0.0871
#> Field2     1 0.260    1 0.590   0.0  0.0000
#> Field3     5 0.829    5 0.154   0.2 -0.0132
#> Field4     4 0.426    5 0.633   0.2 -0.0389
#> Field5     3 0.527    3 0.376   0.0  0.0000
#> 
#>                               Class 1 Class 2 Class 3 Class 4 Class 5 Class 6
#> Test Reference Profile          4.284   7.209  12.185  15.350  23.039   34.71
#> Latent Class Distribution     135.000  89.000  72.000 106.000  96.000   17.00
#> Class Membership Distribution 122.565  96.419  77.899 107.542  93.596   16.98
#> 
#> Field Membership Profile
#>          CRR LFE Field1 Field2 Field3 Field4 Field5
#> Item07 0.573   1  1.000  0.000  0.000  0.000  0.000
#> Item03 0.458   1  1.000  0.000  0.000  0.000  0.000
#> Item33 0.437   1  1.000  0.000  0.000  0.000  0.000
#> Item02 0.392   1  1.000  0.000  0.000  0.000  0.000
#> Item09 0.390   1  1.000  0.000  0.000  0.000  0.000
#> Item10 0.353   1  1.000  0.000  0.000  0.000  0.000
#> Item08 0.350   1  1.000  0.000  0.000  0.000  0.000
#> Item01 0.850   2  0.000  1.000  0.000  0.000  0.000
#> Item31 0.812   2  0.000  1.000  0.000  0.000  0.000
#> Item32 0.808   2  0.000  1.000  0.000  0.000  0.000
#> Item35 0.155   3  0.000  0.000  1.000  0.000  0.000
#> Item14 0.126   3  0.000  0.000  1.000  0.000  0.000
#> Item15 0.087   3  0.000  0.000  1.000  0.000  0.000
#> Item30 0.085   3  0.000  0.000  1.000  0.000  0.000
#> Item20 0.054   3  0.000  0.000  1.000  0.000  0.000
#> Item19 0.052   3  0.000  0.000  1.000  0.000  0.000
#> Item18 0.049   3  0.000  0.000  1.000  0.000  0.000
#> Item12 0.340   4  0.000  0.000  0.000  1.000  0.000
#> Item04 0.303   4  0.000  0.000  0.000  1.000  0.000
#> Item17 0.276   4  0.000  0.000  0.000  1.000  0.000
#> Item05 0.250   4  0.000  0.000  0.000  1.000  0.000
#> Item13 0.237   4  0.000  0.000  0.000  1.000  0.000
#> Item34 0.229   4  0.000  0.000  0.000  1.000  0.000
#> Item29 0.227   4  0.000  0.000  0.000  1.000  0.000
#> Item28 0.221   4  0.000  0.000  0.000  1.000  0.000
#> Item06 0.216   4  0.000  0.000  0.000  1.000  0.000
#> Item16 0.216   4  0.000  0.000  0.000  1.000  0.000
#> Item21 0.616   5  0.000  0.000  0.000  0.000  1.000
#> Item23 0.600   5  0.000  0.000  0.000  0.000  1.000
#> Item22 0.586   5  0.000  0.000  0.000  0.000  1.000
#> Item24 0.567   5  0.000  0.000  0.000  0.000  1.000
#> Item25 0.491   5  0.000  0.000  0.000  0.000  1.000
#> Item11 0.476   5  0.000  0.000  0.000  0.000  1.000
#> Item26 0.452   5  0.000  0.000  0.000  0.000  1.000
#> Item27 0.414   5  0.000  0.000  0.000  0.000  1.000
#> Latent Field Distribution
#>            Field 1 Field 2 Field 3 Field 4 Field 5
#> N of Items       7       3       7      10       8
#> 
#> Model Fit Indices
#> Number of Latent Class : 6
#> Number of Latent Field: 5
#> Number of EM cycle: 114 
#>                    value
#> model_log_like -6896.900
#> bench_log_like -5891.314
#> null_log_like  -9862.114
#> model_Chi_sq    2011.172
#> null_Chi_sq     7941.601
#> model_df        1160.000
#> null_df         1155.000
#> NFI                0.747
#> RFI                0.748
#> IFI                0.874
#> TLI                0.875
#> CFI                0.875
#> RMSEA              0.038
#> AIC             -308.828
#> CAIC           -6392.061
#> BIC            -5232.061
#> 
#> Variational Fit
#>                      value
#> ELBO             -7699.722
#> log_lik_marginal -7643.392
#> entropy_class      176.263
#> entropy_field        0.001
#> ICL              15758.819
#> BIC_elbo         15586.769
#> ICL_exact        15775.223
#> Weakly Ordinal Alignment Condition is Satisfied.
```

### Ranklustering

``` r

result.Ranklustering <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "R")
```

``` r

plot(result.Ranklustering, type = "Array")
```

![](biclustering_files/figure-html/plot-ranklustering-1.png)

``` r

plot(result.Ranklustering, type = "FRP", nc = 2, nr = 3)
```

![](biclustering_files/figure-html/plot-ranklustering-2.png)

``` r

plot(result.Ranklustering, type = "RRV")
```

![](biclustering_files/figure-html/plot-ranklustering-3.png)

``` r

plot(result.Ranklustering, type = "RMP", students = 1:9, nc = 3, nr = 3)
```

![](biclustering_files/figure-html/plot-ranklustering-4.png)

``` r

plot(result.Ranklustering, type = "LRD")
```

![](biclustering_files/figure-html/plot-ranklustering-5.png)

## Finding Optimal Number of Classes and Fields

### Grid Search

[`GridSearch()`](https://kosugitti.github.io/exametrika/reference/GridSearch.md)
systematically evaluates multiple parameter combinations and selects the
best-fitting model:

``` r

result <- GridSearch(J35S515, method = "R", max_ncls = 10, max_nfld = 10, index = "BIC")
result$optimal_ncls
result$optimal_nfld
result$optimal_result
```

### Infinite Relational Model (IRM)

The IRM uses the Chinese Restaurant Process to automatically determine
the optimal number of fields and classes:

``` r

result.IRM <- Biclustering_IRM(J35S515, gamma_c = 1, gamma_f = 1, verbose = TRUE)
plot(result.IRM, type = "Array")
plot(result.IRM, type = "FRP", nc = 3)
plot(result.IRM, type = "TRP")
```

## Biclustering for Polytomous Data

### Reference matrices: binary and polytomous

The estimated probabilities of a biclustering form a *reference matrix*;
a row of it, read along the classes or ranks, is a *profile*. For binary
data these are the terms of Shojima (2022): the Bicluster (Rankluster)
Reference Matrix, returned as `FRP`, whose rows are the Field Reference
Profiles. The book does not cover polytomous data, and exametrika
extends the reference matrix in its own terms:

| Data | Element | Size | Content |
|----|----|----|----|
| binary | `FRP` (Bicluster Reference Matrix) | F x C | P(correct) |
| ordinal, nominal, rated | `BCRM` (Bicluster Category Reference Matrix) | F x C x Q | P(X = q) |
| ordinal | `BBRM` (Bicluster Boundary Reference Matrix) | F x C x (Q + 1) | P(X \>= q) |

The BCRM is the difference of the BBRM:
`BCRM[f, c, q] = BBRM[f, c, q] - BBRM[f, c, q + 1]`. The order
restriction of the isotonic Ranklustering is imposed on the BBRM. A
field of polytomous data gives a C x Q table rather than a single line,
so its profiles are drawn from the BCRM, as below. For polytomous data
`FRP` is still returned, as the same array as `BCRM`, only for
compatibility.

### Ordinal Data

``` r

result.B.ord <- Biclustering(J35S500, ncls = 5, nfld = 5, method = "R")
result.B.ord
plot(result.B.ord, type = "Array")
```

`type = "FRP"` draws, for polytomous data, the expected score of each
field across the latent ranks, computed from the BCRM:

``` r

plot(result.B.ord, type = "FRP", nc = 3, nr = 2)
```

FCRP (Field Category Response Profile) shows category probabilities
across ranks. The `style` parameter can be `"line"` or `"bar"`:

``` r

plot(result.B.ord, type = "FCRP", nc = 3, nr = 2)
plot(result.B.ord, type = "FCRP", style = "bar", nc = 3, nr = 2)
```

FCBR (Field Cumulative Boundary Reference) shows cumulative boundary
probabilities (ordinal only):

``` r

plot(result.B.ord, type = "FCBR", nc = 3, nr = 2)
```

ScoreField and RRV plots:

``` r

plot(result.B.ord, type = "ScoreField")
plot(result.B.ord, type = "RRV")
```

### Nominal Data

``` r

result.B.nom <- Biclustering(J20S600, ncls = 5, nfld = 4)
result.B.nom
plot(result.B.nom, type = "Array")
```

Nominal Biclustering supports FRP, FCRP, ScoreField, and RRV (but not
FCBR):

``` r

plot(result.B.nom, type = "FRP", nc = 2, nr = 2)
plot(result.B.nom, type = "FCRP", nc = 2, nr = 2)
plot(result.B.nom, type = "FCRP", style = "bar", nc = 2, nr = 2)
plot(result.B.nom, type = "ScoreField")
plot(result.B.nom, type = "RRV")
```

### Rated Data (Multiple-Choice with Correct Answers)

Rated data has both multiple response categories and correct answers.
[`Biclustering.rated()`](https://kosugitti.github.io/exametrika/reference/Biclustering.md)
internally runs nominal Biclustering, then sorts classes by correct
response rate:

``` r

result.B.rated <- Biclustering(J21S300, ncls = 5, nfld = 3, method = "R", maxiter = 300)
result.B.rated
#> Ranklustering Analysis (Rated) [MIC]
#> 
#> Bicluster Category Reference Matrix (BCRM)
#> For category 1 
#>         Rank 1 Rank 2 Rank 3 Rank 4  Rank 5
#> Field 1  0.106  0.348 0.2844 0.6616 0.70854
#> Field 2  0.257  0.243 0.1832 0.0718 0.07513
#> Field 3  0.267  0.221 0.0966 0.1617 0.00454
#> For category 2 
#>         Rank 1 Rank 2 Rank 3 Rank 4 Rank 5
#> Field 1  0.283  0.257  0.228 0.1223 0.0973
#> Field 2  0.118  0.290  0.416 0.7988 0.7767
#> Field 3  0.308  0.216  0.129 0.0695 0.0600
#> For category 3 
#>         Rank 1 Rank 2 Rank 3 Rank 4 Rank 5
#> Field 1  0.315  0.183  0.236 0.1163 0.1030
#> Field 2  0.300  0.258  0.190 0.0666 0.0775
#> Field 3  0.121  0.409  0.557 0.7034 0.8295
#> For category 4 
#>         Rank 1 Rank 2 Rank 3 Rank 4 Rank 5
#> Field 1  0.297  0.212  0.252 0.0998 0.0911
#> Field 2  0.325  0.210  0.211 0.0628 0.0707
#> Field 3  0.304  0.154  0.218 0.0654 0.1060
#> 
#> Field Reference Profile of correct responses (FieldFRP)
#>         Rank 1 Rank 2 Rank 3 Rank 4 Rank 5
#> Field 1  0.102  0.387  0.252  0.658  0.702
#> Field 2  0.115  0.275  0.424  0.798  0.775
#> Field 3  0.121  0.389  0.574  0.655  0.835
#> 
#> Field Reference Profile Indices
#>        Alpha     A Beta     B Gamma       C
#> Field1     3 0.407    2 0.387  0.25 -0.1347
#> Field2     3 0.374    3 0.424  0.25 -0.0235
#> Field3     1 0.268    3 0.574  0.00  0.0000
#> 
#>                              Rank 1 Rank 2 Rank 3 Rank 4 Rank 5
#> Test Reference Profile        2.370  7.353  8.746 14.783 16.183
#> Latent Rank Distribution     73.000 51.000 59.000 46.000 71.000
#> Rank Membership Distribution 69.314 57.806 59.078 57.798 56.005
#> 
#> Field Membership Profile
#>          CRR LFE Field1 Field2 Field3
#> Item01 0.440   1  1.000  0.000  0.000
#> Item02 0.430   1  1.000  0.000  0.000
#> Item07 0.417   1  1.000  0.000  0.000
#> Item06 0.407   1  1.000  0.000  0.000
#> Item03 0.400   1  1.000  0.000  0.000
#> Item04 0.380   1  1.000  0.000  0.000
#> Item05 0.377   1  1.000  0.000  0.000
#> Item09 0.510   2  0.000  1.000  0.000
#> Item13 0.473   2  0.000  1.000  0.000
#> Item12 0.470   2  0.000  1.000  0.000
#> Item14 0.463   2  0.000  1.000  0.000
#> Item11 0.460   2  0.000  1.000  0.000
#> Item08 0.450   2  0.000  1.000  0.000
#> Item10 0.420   2  0.000  1.000  0.000
#> Item18 0.530   3  0.000  0.000  1.000
#> Item21 0.527   3  0.000  0.000  1.000
#> Item16 0.520   3  0.000  0.000  1.000
#> Item15 0.510   3  0.000  0.000  1.000
#> Item19 0.500   3  0.000  0.000  1.000
#> Item20 0.497   3  0.000  0.000  1.000
#> Item17 0.463   3  0.000  0.000  1.000
#> Latent Field Distribution
#>            Field 1 Field 2 Field 3
#> N of Items       7       7       7
#> 
#> Model Fit Indices (Binary)
#> Number of Latent Rank : 5
#> Number of Latent Field: 3
#> Number of EM cycle: 142 
#>                    value
#> model_log_like -3294.183
#> bench_log_like -3079.142
#> null_log_like  -4318.046
#> model_Chi_sq     430.082
#> null_Chi_sq     2477.806
#> model_df         336.000
#> null_df          420.000
#> NFI                0.826
#> RFI                0.783
#> IFI                0.956
#> TLI                0.943
#> CFI                0.954
#> RMSEA              0.031
#> AIC             -241.918
#> CAIC           -1822.389
#> BIC            -1486.389
#> 
#> Model Fit Indices (Nominal)
#>                    value
#> model_log_like -7478.122
#> AIC            15046.245
#> CAIC           15257.915
#> BIC            15212.915
#> 
#> Variational Fit (Nominal layer)
#>                      value
#> ELBO             -7478.122
#> log_lik_marginal -7455.051
#> entropy_class      154.843
#> entropy_field        0.000
#> ICL              15369.416
#> Weakly Ordinal Alignment Condition is Satisfied.
plot(result.B.rated, type = "Array")
```

![](biclustering_files/figure-html/bic-rated-1.png)

``` r

plot(result.B.rated, type = "FRP", nc = 3, nr = 1)
```

![](biclustering_files/figure-html/bic-rated-2.png)

Two layers of fit indices are reported: binary (with CFI/RMSEA) and
nominal (AIC/BIC/CAIC only). Access them via `result$TestFitIndices` and
`result$TestFitIndices_nominal`.

### Rated IRM

The IRM also supports rated data:

``` r

result.IRM.rated <- Biclustering_IRM(J21S300, gamma_c = 1, gamma_f = 1, verbose = FALSE)
plot(result.IRM.rated, type = "Array")
```

![](biclustering_files/figure-html/irm-rated-1.png)

``` r

plot(result.IRM.rated, type = "FRP", nc = 3, nr = 1)
```

![](biclustering_files/figure-html/irm-rated-2.png)

## Distractor Analysis

[`DistractorAnalysis()`](https://kosugitti.github.io/exametrika/reference/DistractorAnalysis.md)
examines how examinees in each rank/class respond to each item’s
categories. It computes observed frequencies, proportions, chi-square
statistics, p-values, and Cramer’s V (effect size) for each item-by-rank
cell.

``` r

result.B.rated <- Biclustering(J21S300, ncls = 5, nfld = 3, method = "R", maxiter = 300)
da <- DistractorAnalysis(result.B.rated)

# Full output (grouped by field for Biclustering)
print(da)

# Filter by items and/or ranks
print(da, items = 1:7, ranks = c(1, 5))

# Plot distractor bar charts
plot(da, items = 1:6, nc = 3, nr = 2)
```

[`DistractorAnalysis()`](https://kosugitti.github.io/exametrika/reference/DistractorAnalysis.md)
also works with
[`LRA()`](https://kosugitti.github.io/exametrika/reference/LRA.md)
results for rated data:

``` r

result.LRA.rated <- LRA(J21S300, nrank = 5, mic = TRUE)
da_lra <- DistractorAnalysis(result.LRA.rated)
print(da_lra, items = 1:3)
plot(da_lra, items = 1:6, nc = 3, nr = 2)
```

## Reference

Shojima, K. (2022). *Test Data Engineering*. Springer.
