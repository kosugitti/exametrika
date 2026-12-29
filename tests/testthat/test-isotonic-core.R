library(exametrika)

test_that("pava_up produces a monotone non-decreasing fit", {
  y <- c(0.4865860, 0.4462450, 0.7924433, 0.6189676, 0.2194694)
  fit <- pava_up(y)$fitted
  expect_true(all(diff(fit) >= -1e-12))
  # mass is preserved (unweighted pooling = block means)
  expect_equal(sum(fit), sum(y), tolerance = 1e-12)
})

test_that("pava_up handles a backtracking case", {
  # [5,1,2,3,4] -> pooling ranks 1..3 to their mean, then 3,4 free
  fit <- pava_up(c(5, 1, 2, 3, 4))$fitted
  expect_equal(fit, c(8 / 3, 8 / 3, 8 / 3, 3, 4), tolerance = 1e-10)
  expect_equal(pava_up(c(5, 1, 2, 3, 4))$nblock, 3)
})

test_that("pava_up weighting matches Ayer weighted mean on a pooled block", {
  y <- c(0.8, 0.2)
  w <- c(3, 1)
  fit <- pava_up(y, w)$fitted
  expect_equal(fit, c(0.65, 0.65), tolerance = 1e-12) # (0.8*3 + 0.2*1)/4
})

test_that("iso_dual_map returns a valid, order-restricted category matrix", {
  set.seed(42)
  M <- matrix(sample(2:40, 15, replace = TRUE), 3, 5) # 3 ranks x 5 categories
  P <- iso_dual_map(M)
  # each row a distribution
  expect_true(all(abs(rowSums(P) - 1) < 1e-8))
  expect_true(all(P > 0))
  # stochastic order: each boundary column non-decreasing across ranks
  S <- iso_upper_cum(P)
  expect_true(max(S[-nrow(S), , drop = FALSE] - S[-1, , drop = FALSE]) < 1e-6)
  # nesting: each row's boundary is non-increasing across thresholds
  expect_true(all(apply(S, 1, function(r) all(diff(r) <= 1e-9))))
})

test_that("iso_dual_map (KL) beats per-threshold PAVA (L2) on likelihood", {
  set.seed(42)
  M <- matrix(sample(2:40, 15, replace = TRUE), 3, 5)
  ll <- function(P) sum(M * log(pmax(P, 1e-12)))
  P_dual <- iso_dual_map(M)
  Sraw <- t(apply(M, 1, function(m) rev(cumsum(rev(m))) / sum(m)))
  Sp <- Sraw
  for (q in 2:5) Sp[, q] <- pava_up(Sraw[, q], rowSums(M))$fitted
  P_L2 <- cbind(Sp[, 1:4] - Sp[, 2:5], Sp[, 5])
  expect_gt(ll(P_dual), ll(P_L2))
})

test_that("iso_dual_map reduces to weighted PAVA for binary (ncat = 2)", {
  set.seed(1)
  M <- matrix(sample(5:50, 8, replace = TRUE), 4, 2) # 4 ranks x 2 categories
  P <- iso_dual_map(M)
  # P(>= cat 2) across ranks == weighted PAVA of the raw proportion
  ref <- pava_up(M[, 2] / rowSums(M), rowSums(M))$fitted
  expect_equal(P[, 2], ref, tolerance = 1e-6)
})

### Theory-value checks (independent of Mathematica/GTM) -----------------------

test_that("pava_up equals base-R isoreg (unweighted)", {
  set.seed(3)
  for (n in c(1, 2, 5, 20)) {
    y <- runif(n)
    expect_equal(pava_up(y)$fitted, isoreg(y)$yf, tolerance = 1e-12)
  }
})

test_that("weighted pava_up equals isoreg on weight-replicated data", {
  y <- c(0.9, 0.2, 0.5, 0.3)
  w <- c(2, 3, 1, 4)
  expect_equal(
    rep(pava_up(y, w)$fitted, w),
    isoreg(rep(y, w))$yf,
    tolerance = 1e-12
  )
})

test_that("pava_up leaves an already-monotone vector unchanged", {
  y <- c(0.1, 0.1, 0.4, 0.7, 0.9)
  res <- pava_up(y, w = c(3, 1, 2, 5, 1))
  expect_equal(res$fitted, y, tolerance = 1e-12)
  expect_equal(res$nblock, 5)
})

test_that("pava_up preserves the weighted mean", {
  set.seed(5)
  y <- runif(10)
  w <- sample(1:6, 10, replace = TRUE)
  expect_equal(sum(w * pava_up(y, w)$fitted), sum(w * y), tolerance = 1e-10)
})

test_that("iso_dual_map returns the unconstrained MLE when input is already ordered", {
  # rank 1 concentrated on low categories, rank 2 on high -> order already holds
  M <- rbind(c(8, 1, 1), c(1, 1, 8))
  P <- iso_dual_map(M)
  expect_equal(P, M / rowSums(M), tolerance = 1e-8)
})

test_that("iso_dual_map pools to the combined MLE under full reversal", {
  # Fully reversed counts violate the order at every threshold, so the
  # constrained MLE ties all boundaries -> both ranks collapse to the single
  # combined-count distribution colSums(M)/sum(M). This is the closed-form
  # optimum (and the case that exposed a stopping-criterion bug: convergence
  # must be judged on the likelihood, not the residual violation).
  M <- rbind(c(1, 1, 8), c(8, 1, 1))
  P <- iso_dual_map(M)
  pooled <- colSums(M) / sum(M) # c(0.45, 0.1, 0.45)
  expect_equal(P[1, ], pooled, tolerance = 1e-5)
  expect_equal(P[2, ], pooled, tolerance = 1e-5)
})

test_that("the interior point method agrees with the dual coordinate ascent", {
  # iso_dual_map_ref() is the method used up to 2.3.1. The two methods share
  # nothing but the problem, so agreement on tables without zero counts checks
  # both.
  cases <- list(
    rbind(c(1, 1, 8), c(8, 1, 1)), # full reversal, all boundaries pooled
    rbind(c(5, 25, 20), c(20, 5, 25)), # one boundary violated, one slack
    rbind(c(8, 1, 1), c(1, 1, 8)), # already ordered -> theta stays 0
    rbind(c(3, 4, 5), c(4, 4, 4), c(5, 4, 3)), # 3 ranks
    rbind(c(2, 2, 2, 2), c(1, 3, 3, 1), c(4, 1, 1, 4)) # 4 categories
  )
  for (M in cases) {
    expect_equal(
      iso_dual_map(M),
      iso_dual_map_ref(M, tol = 1e-12, viol_tol = 1e-9),
      tolerance = 1e-6
    )
  }
})

test_that("tables with zero counts reach the maximum", {
  # Maxima found by an unrelated optimiser (nloptr 2.x, SLSQP) with zero counts
  # set to 1e-10. The coordinate ascent of 2.3.1 stopped at -79.43 on the
  # second and -25.10 on the third, breaching the order by 0.37 and 0.44.
  tables <- list(
    rbind(c(12, 0, 3, 0), c(0, 7, 0, 9), c(5, 0, 0, 11), c(0, 0, 8, 2)),
    rbind(
      c(0, 0, 0, 6, 14), c(9, 0, 4, 0, 0), c(0, 11, 0, 0, 3),
      c(3, 0, 0, 2, 0), c(0, 0, 10, 0, 8)
    ),
    rbind(c(0, 0, 20), c(15, 0, 0), c(0, 18, 0))
  )
  target <- c(-43.95252297, -81.98338393, -35.12607643)
  for (i in seq_along(tables)) {
    M <- tables[[i]]
    fit <- iso_fit(M)
    expect_true(fit$converged)
    # The probabilities on zero counts need not be unique; the maximum is
    expect_equal(sum((M * log(fit$P))[M > 0]), target[i], tolerance = 1e-8)
    expect_true(all(diff(fit$S) >= 0))
    expect_true(all(fit$P >= 0))
  }
})

test_that("pooled ranks are equal to the last bit and counted from the constraints", {
  # Full reversal: every boundary is one block
  fit <- iso_fit(rbind(c(1, 1, 8), c(4, 3, 3), c(8, 1, 1)))
  expect_true(all(fit$tie))
  expect_identical(fit$n_free, 2)
  expect_identical(fit$S[1, ], fit$S[3, ])
  # Already ordered: nothing is pooled
  fit <- iso_fit(rbind(c(8, 1, 1), c(1, 1, 8)))
  expect_false(any(fit$tie))
  expect_identical(fit$n_free, 4)
  # In between: exact comparison (no rounding) gives the same number
  set.seed(20261228)
  for (i in 1:30) {
    M <- matrix(stats::rgamma(24, shape = 0.7, scale = 15), nrow = 6, ncol = 4)
    fit <- iso_fit(M)
    expect_true(fit$converged)
    expect_true(all(diff(fit$S) >= 0))
    expect_true(all(diff(fit$S)[fit$tie] == 0))
    expect_equal(fit$n_free, sum(apply(fit$S, 2, function(s) length(unique(s)))))
    # A tenfold looser stopping rule must not change the count
    expect_identical(iso_fit(M, tol = 1e-9)$n_free, fit$n_free)
  }
})

test_that("the solver converges on sparse tables with uneven rank sizes", {
  set.seed(20261229)
  for (i in 1:100) {
    C <- sample(2:15, 1)
    Q <- sample(3:7, 1)
    M <- matrix(rgamma(C * Q, 1) * 8 * rbinom(C * Q, 1, runif(1, 0.1, 1)), C, Q)
    M <- M * 10^-runif(C, 0, sample(c(0, 9), 1))
    fit <- iso_fit(M)
    expect_true(fit$converged)
    expect_true(all(diff(fit$S) >= 0) && all(fit$P >= 0))
    expect_true(all(diff(fit$S)[fit$tie] == 0))
  }
})

test_that("degenerate shapes are handled", {
  one_rank <- iso_fit(matrix(c(2, 3, 5), nrow = 1))
  expect_equal(one_rank$P, matrix(c(0.2, 0.3, 0.5), nrow = 1))
  expect_equal(one_rank$n_free, 2)
  # A rank and a category nobody uses
  M <- rbind(c(5, 0, 3), c(0, 0, 0), c(2, 0, 6))
  fit <- iso_fit(M)
  expect_true(fit$converged)
  expect_equal(rowSums(fit$P), rep(1, 3), tolerance = 1e-12)
  expect_true(all(diff(fit$S) >= 0))
})

test_that("a breakdown of the solver is reported, never returned as NaN", {
  # Nearly empty ranks around one large count; the solver may give up here
  M <- rbind(
    c(0, 0, 0), c(0, 0, 0), c(0, 0, 15), c(0, 0, 0),
    c(1.6e-06, 0, 0), c(0, 0, 0), c(9.4e-09, 0, 0)
  )
  fit <- iso_fit(M)
  expect_false(anyNA(fit$P))
  expect_true(all(diff(fit$S) >= 0))
  expect_equal(rowSums(fit$P), rep(1, 7), tolerance = 1e-12)
})

test_that("a solver that runs out of iterations says so", {
  M <- rbind(c(1, 1, 8), c(8, 1, 1))
  expect_false(iso_fit(M, maxiter = 2)$converged)
  expect_warning(iso_warn_unconverged(c(TRUE, FALSE), "field"), "field 2")
  expect_silent(iso_warn_unconverged(c(TRUE, TRUE), "field"))
})

test_that("Biclustering() and LRA() count the parameters from the constraints", {
  # n_free of the models against an exact comparison of the reported profiles
  blocks <- function(S) sum(apply(S, 2, function(s) length(unique(s)))) # ranks x boundaries
  bic <- suppressMessages(Biclustering(J5S1000,
    ncls = 3, nfld = 2, method = "R", estimation = "isotonic"
  ))
  Q <- dim(bic$BCRM)[3]
  k <- sum(sapply(1:2, function(f) blocks(bic$BBRM[f, , 2:Q])))
  expect_equal((bic$BIC_elbo + 2 * bic$elbo) / log(1000), k)
  oc <- OrderCheck(bic, tol = 0)
  expect_equal(oc$n_viol, 0)

  lra <- suppressMessages(LRA(J5S1000, nrank = 4, method = "isotonic"))
  icbr <- as.matrix(lra$ICBR[vapply(lra$ICBR, is.numeric, logical(1))])
  # The first row of an item is P(>= lowest category) = 1
  item <- factor(lra$ICBR$ItemLabel, levels = unique(lra$ICBR$ItemLabel))
  k <- vapply(split(seq_along(item), item), function(r) {
    blocks(t(icbr[r[-1], , drop = FALSE]))
  }, numeric(1))
  ncat <- as.vector(table(item))
  expect_equal(lra$ItemFitIndices$model_df, unname(5 * (ncat - 1) - k))
})

test_that("the solver returns rows that are probability distributions", {
  # The multiplier's whole job is to make each row sum to one, so the row sums
  # are the sharpest available check on the inner solve. Bisection left an
  # error of about 2e-6 on real tables; Newton brings it to 3e-11.
  set.seed(20260728)
  for (i in 1:20) {
    M <- matrix(stats::rgamma(30, shape = 2, scale = 40), nrow = 6, ncol = 5)
    P <- iso_dual_map(M)
    expect_equal(rowSums(P), rep(1, 6), tolerance = 1e-9)
    expect_true(all(P >= 0))
  }
})

test_that("the C++ solution is a valid order-restricted solution on a larger table", {
  skip_on_cran()
  set.seed(20260721)
  M <- matrix(stats::runif(120, 1, 100), nrow = 20, ncol = 6)
  P <- iso_dual_map(M)
  expect_equal(rowSums(P), rep(1, 20), tolerance = 1e-8)
  expect_true(all(P > 0))
  S <- iso_upper_cum(P)
  # Ranks must be non-decreasing at every boundary.
  expect_lt(max(S[-nrow(S), , drop = FALSE] - S[-1, , drop = FALSE]), 1e-6)
})

test_that("an expected-count table with a nearly empty rank keeps the order", {
  # Expected counts captured from a real EM run; the first and last ranks hold
  # almost nobody.
  M <- structure(c(
    0.036522, 22.276696, 44.354879, 218.191657, 91.140243, 3e-06,
    0.370879, 46.030882, 69.993962, 22.48066, 36.123551, 6.7e-05,
    0.000588, 33.602129, 118.580456, 12.411839, 53.404966, 2.1e-05,
    0, 16.967987, 83.060792, 2.972278, 74.78479, 0.214151,
    0, 3.72494, 166.932302, 8.084405, 73.686986, 0.571367
  ), dim = 6:5)
  fit <- iso_fit(M)
  expect_true(fit$converged)
  expect_true(all(diff(fit$S) >= 0))
  expect_equal(rowSums(fit$P), rep(1, 6), tolerance = 1e-12)
})
