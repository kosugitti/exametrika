# Fit of ordinal biclustering against total-score groups (R/30_ScoreGroupFit.R)

# 150 respondents x 8 items x 4 categories, 3 ordered classes, 2 fields
sim_ordinal <- function(n = 150, seed = 1) {
  set.seed(seed)
  z <- rep(1:3, length.out = n)
  shift <- rbind(c(-1.5, 0, 1.5), c(-0.5, 0, 0.5))
  fld <- rep(1:2, each = 4)
  X <- sapply(1:8, function(j) {
    return(findInterval(shift[fld[j], z] + stats::rnorm(n), c(-1, 0, 1)) + 1)
  })
  return(X)
}

.fit <- NULL
fit_small <- function() {
  if (is.null(.fit)) {
    d <- suppressMessages(dataFormat(as.data.frame(sim_ordinal()), response.type = "ordinal"))
    .fit <<- suppressWarnings(suppressMessages(
      Biclustering(d, ncls = 3, nfld = 2, method = "R", init = "quantile")
    ))
  }
  return(.fit)
}

test_that("groups are the number-right score on complete binary data", {
  set.seed(2)
  U <- matrix(stats::rbinom(200 * 11, 1, 0.5), 200)
  g <- exametrika:::score_group_id(U + 1, matrix(1, 200, 11))
  expect_identical(g, as.integer(rowSums(U)))
})

test_that("groups use the proportion of the points available", {
  # 2 items with 3 and 5 categories: at most 2 + 4 points, J + 1 = 3 groups
  Q <- rbind(c(1, 1), c(2, 1), c(3, 2), c(3, 5), c(3, -1), c(-1, 1))
  Z <- rbind(c(1, 1), c(1, 1), c(1, 1), c(1, 1), c(1, 0), c(0, 1))
  expect_identical(exametrika:::score_group_id(Q, Z), c(0L, 1L, 1L, 2L, 2L, 0L))
})

test_that("the benchmark agrees with the binary TestFit()", {
  set.seed(3)
  ability <- stats::rnorm(120)
  U <- sapply(1:25, function(j) as.numeric(stats::runif(120) < stats::plogis(ability + j / 10 - 1)))
  Z <- matrix(1, 120, 25)
  ref <- TestFit(U, Z, ell_A = -1700, nparam = 20)
  new <- exametrika:::score_group_fit(U + 1, Z, expected_log_lik = -1700, nparam = 20)
  for (nm in c("model_Chi_sq", "null_Chi_sq", "model_df", "null_df", "CFI", "TLI", "RMSEA")) {
    # the reference adds exp(-J) inside the logarithm, negligible at J = 25
    expect_equal(new[[nm]], ref[[nm]], tolerance = 1e-6, info = nm)
  }
})

test_that("chi-square and degrees of freedom match a direct count", {
  fit <- fit_small()
  s <- fit$TestFitIndicesScore
  Q <- fit$Q
  g <- ceiling(round(8 * rowSums(Q - 1) / (8 * 3), 8))
  bench <- 0
  for (j in 1:8) {
    for (h in unique(g)) {
      n <- table(Q[g == h, j])
      bench <- bench + sum(n * log(n / sum(n)))
    }
  }
  expect_equal(s$bench_log_like, bench)
  expect_equal(s$n_group, length(unique(g)))
  expect_equal(s$min_group_size, min(table(g)))
  expect_equal(s$null_df, (length(unique(g)) - 1) * 8 * 3)
  nparam <- (fit$BIC_elbo + 2 * fit$elbo) / log(fit$nobs)
  expect_equal(s$model_df, length(unique(g)) * 8 * 3 - nparam)
  # expected log-likelihood = ELBO without the membership terms
  expect_equal(
    s$model_log_like,
    fit$elbo - sum(fit$entropy) + 150 * log(3) + 8 * log(2)
  )
  expect_equal(s$CFI, 1 - max(s$model_Chi_sq - s$model_df, 0) / (s$null_Chi_sq - s$null_df))
  expect_false(any(c("AIC", "BIC", "CAIC") %in% names(s)))
})

test_that("the model log-likelihood does not carry the class weights", {
  d <- suppressMessages(dataFormat(as.data.frame(sim_ordinal()), response.type = "ordinal"))
  fit <- suppressWarnings(suppressMessages(Biclustering(d,
    ncls = 3, nfld = 2, method = "B", init = "quantile", mixing = "estimate"
  )))
  weights <- sum(fit$ClassMembership %*% fit$LogPrior)
  expect_equal(
    fit$TestFitIndicesScore$model_log_like,
    fit$elbo - sum(fit$entropy) - weights + 8 * log(2)
  )
  # C - 1 class weights are not charged: 3 x 2 x 3 block parameters
  s <- fit$TestFitIndicesScore
  expect_equal(s$model_df, s$n_group * 24 - 18)
})

test_that("missing responses are left out", {
  X <- sim_ordinal()
  X[cbind(1:20, rep(1:4, 5))] <- NA
  d <- suppressMessages(dataFormat(as.data.frame(X), response.type = "ordinal"))
  fit <- suppressWarnings(suppressMessages(
    Biclustering(d, ncls = 3, nfld = 2, method = "R", init = "quantile")
  ))
  expect_true(is.finite(fit$TestFitIndicesScore$CFI))
  p <- lapply(1:8, function(j) table(X[, j]))
  expect_equal(
    fit$TestFitIndicesScore$null_log_like,
    sum(vapply(p, function(n) sum(n * log(n / sum(n))), numeric(1)))
  )
})

test_that("an unusable benchmark gives NA, not a perfect RMSEA", {
  fit <- fit_small()
  if (fit$TestFitIndices$null_Chi_sq <= fit$TestFitIndices$null_df) {
    expect_true(is.na(fit$TestFitIndices$CFI))
    expect_true(is.na(fit$TestFitIndices$RMSEA))
  }
  expect_true(is.finite(fit$TestFitIndices$BIC))
  low <- exametrika:::blank_unusable_fit(list(null_Chi_sq = 5, null_df = 10, CFI = 0, RMSEA = 0, BIC = 1))
  expect_true(is.na(low$CFI) && is.na(low$RMSEA) && low$BIC == 1)
  ok <- list(null_Chi_sq = 20, null_df = 10, CFI = 0.9, RMSEA = 0.1)
  expect_identical(exametrika:::blank_unusable_fit(ok), ok)
})

test_that("print() shows the block, and only where asked", {
  fit <- fit_small()
  expect_output(print(fit), "total-score groups")
  expect_false(any(grepl("total-score groups", utils::capture.output(print(fit, fit_indices = "margin")))))
})

test_that("a model short of classes fits worse than the true one", {
  # CFI of the true model is below 1 here because the test has only 8 items
  # (see the Details of ?Biclustering), so models are compared with each other.
  skip_on_cran()
  d <- suppressMessages(dataFormat(as.data.frame(sim_ordinal(900, 5)), response.type = "ordinal"))
  cfi <- function(C, F) {
    f <- suppressWarnings(suppressMessages(Biclustering(d, ncls = C, nfld = F, method = "R")))
    return(f$TestFitIndicesScore$CFI)
  }
  true <- cfi(3, 2)
  expect_gt(true, 0.8)
  expect_lt(cfi(2, 2), true - 0.05)
})

test_that("ordinal IRM returns the block", {
  skip_on_cran()
  d <- suppressMessages(dataFormat(as.data.frame(sim_ordinal()), response.type = "ordinal"))
  fit <- suppressWarnings(suppressMessages(Biclustering_IRM(d, seed = 1)))
  s <- fit$TestFitIndicesScore
  expect_s3_class(s, "ModelFit")
  expect_equal(s$model_df, s$n_group * 24 - fit$n_class * fit$n_field * 3)
})
