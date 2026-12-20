# Starting values of the binary Biclustering / Ranklustering (2.4.0)
#
# Up to 2.3.1 the binary EM started from one deterministic point (fields =
# equal blocks of items by correct response rate) and fell into local optima
# (develop/20261220_bicl_binary_init_compare.R). `init = "auto"` now runs
# that start together with the data-based starts shared with the ordinal fit,
# a dual-scaling start and random starts, and keeps the largest ELBO.

tiny_common_init <- dataFormat(read.csv(
  test_path("fixtures", "tiny_data", "tinyCommon.csv"),
  check.names = FALSE
))

fit_tiny <- function(...) {
  return(suppressMessages(Biclustering(tiny_common_init,
    ncls = 3, nfld = 3, verbose = FALSE, ...
  )))
}

test_that("init = 'legacy' runs the single start used up to 2.3.1", {
  fit <- fit_tiny(method = "R", init = "legacy")
  expect_equal(fit$init, "legacy")
  expect_equal(fit$init_selected, "legacy")
  expect_named(fit$init_elbo, "legacy")
  expect_equal(unname(fit$init_elbo), fit$elbo)
})

test_that("init = 'auto' keeps the start with the largest ELBO", {
  fit <- fit_tiny(method = "R")
  legacy <- fit_tiny(method = "R", init = "legacy")
  expect_equal(fit$init, "auto")
  expect_true(all(c("legacy", "quantile", "dual", "random01") %in% names(fit$init_elbo)))
  expect_equal(fit$init_selected, names(which.max(fit$init_elbo)))
  expect_equal(fit$elbo, max(fit$init_elbo, na.rm = TRUE))
  # "legacy" is one of the starts, so the fit can only improve on it
  expect_gte(fit$elbo, legacy$elbo - 1e-8)
})

test_that("the binary starts are reproducible and leave the session RNG alone", {
  set.seed(5)
  before <- .Random.seed
  a <- fit_tiny(method = "B", seed = 3)
  expect_identical(.Random.seed, before)
  b <- fit_tiny(method = "B", seed = 3)
  expect_identical(a$FRP, b$FRP)
  expect_identical(a$init_elbo, b$init_elbo)
})

test_that("no start runs past maxiter", {
  # A data-based start may genuinely converge within 3 cycles here, so only
  # the cap is checked (including the screened-and-continued random starts)
  fit <- suppressWarnings(fit_tiny(method = "B", maxiter = 3))
  expect_lte(fit$n_cycle, 3L)
  fit <- suppressWarnings(fit_tiny(method = "B", maxiter = 3, nstart = 4))
  expect_lte(fit$n_cycle, 3L)
})

test_that("conf drops the dual start and conf_class the random ones", {
  conf <- rep(1:3, length.out = NCOL(tiny_common_init$U))
  fc <- fit_tiny(method = "R", conf = conf)
  expect_false("dual" %in% names(fc$init_elbo))
  expect_equal(as.numeric(fc$FieldEstimated), conf)
  cc <- rep(1:3, length.out = NROW(tiny_common_init$U))
  fk <- fit_tiny(method = "B", conf_class = cc)
  expect_false(any(startsWith(names(fk$init_elbo), "random")))
})

test_that("a single named start runs only that start", {
  for (st in c("quantile", "ward", "dual")) {
    fit <- fit_tiny(method = "R", init = st)
    expect_named(fit$init_elbo, st)
  }
})

test_that("the dual-scaling fields separate items by the shape of their profile", {
  # Two fields of equal difficulty (mean correct rate 0.5) that rise at
  # different ranks: the correct-rate order cannot tell them apart
  set.seed(11)
  n <- 400
  cls <- rep(1:4, length.out = n)
  p <- rbind(c(.1, .7, .7, .5), c(.3, .3, .5, .9))
  fld <- rep(1:2, each = 4)
  U <- (matrix(stats::runif(n * 8), n) < t(p[fld, cls])) * 1
  Z <- matrix(1, n, 8)
  got <- bicl_init_field_dual(U, Z, 2, seed = 1)
  # the same partition up to the labels
  expect_equal(sum(table(got, fld) > 0), 2)
  # fewer distinct items than fields
  expect_null(bicl_init_field_dual(U[, c(1, 1)], Z[, 1:2], 3, seed = 1))
})

test_that("init = 'auto' escapes the local optimum of the legacy start", {
  skip_on_cran()
  # Five fields that differ in where they rise, not in difficulty (the D2
  # design of the comparison, scaled down). The legacy start leaves three
  # fields empty here.
  frp <- rbind(
    c(.1, .6, .6, .6, .6), c(.1, .3, .5, .7, .9), c(.2, .2, .7, .7, .7),
    c(.3, .3, .3, .8, .8), c(.4, .4, .4, .4, .9)
  )
  set.seed(1)
  n <- 200
  cls <- rep(1:5, length.out = n)
  fld <- rep(1:5, each = 2)
  U <- (matrix(stats::runif(n * 10), n) < t(frp[fld, cls])) * 1
  colnames(U) <- paste0("I", 1:10)
  dat <- suppressMessages(dataFormat(U))
  legacy <- suppressMessages(suppressWarnings(
    Biclustering(dat, ncls = 5, nfld = 5, method = "R", init = "legacy")
  ))
  auto <- suppressMessages(suppressWarnings(
    Biclustering(dat, ncls = 5, nfld = 5, method = "R")
  ))
  expect_lt(length(unique(legacy$FieldEstimated)), 5)
  expect_equal(length(unique(auto$FieldEstimated)), 5)
  expect_gt(auto$elbo - legacy$elbo, 5)
})
