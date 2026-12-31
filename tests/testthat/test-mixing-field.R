# mixing = "field" / "both" for Biclustering() (2.4.0): binary,
# ordinal, nominal and rated. The equal-weight fits are pinned elsewhere, so
# the equal path is only checked for the new fields it returns.

# 200 respondents x 12 items x 4 categories, 3 ordered classes, fields of 8,
# 3 and 1 items. Fitted lazily (no estimation at file scope).
mf_raw <- function() {
  set.seed(21)
  z <- rep(1:3, length.out = 200)
  shift <- rbind(c(-1.5, 0, 1.5), c(-0.2, 0.2, 0.4), c(-2, -1.5, 0.5))
  fld <- rep(1:3, c(8, 3, 1))
  U <- sapply(1:12, function(j) {
    return(findInterval(shift[fld[j], z] + stats::rnorm(200), c(-1, 0, 1)) + 1)
  })
  colnames(U) <- paste0("Item", 1:12)
  return(U)
}
mf_data <- function(type) {
  U <- mf_raw()
  if (type == "binary") {
    U <- (U >= 3) * 1
  }
  if (type == "rated") {
    return(suppressMessages(dataFormat(U, response.type = "rated", CA = rep(4, 12))))
  }
  return(suppressMessages(dataFormat(U, response.type = type)))
}
mf_fit <- function(...) suppressWarnings(suppressMessages(Biclustering(...)))
.mf <- new.env()
mf_get <- function(type, mixing) {
  key <- paste(type, mixing)
  if (is.null(.mf[[key]])) {
    args <- list(mf_data(type), ncls = 3, nfld = 3, mixing = mixing)
    if (type %in% c("binary", "ordinal")) {
      args <- c(args, method = "R", init = "quantile")
    }
    .mf[[key]] <- do.call(mf_fit, args)
  }
  return(.mf[[key]])
}
# log(respondents) and log(items) penalties, recovered from the fit
block_params <- function(f) {
  n_w <- if (f$mixing == "both") f$n_class - 1 else 0
  return((f$BIC_elbo + 2 * f$elbo - (f$n_field - 1) * log(12)) / log(200) - n_w)
}

test_that("equal is the default and returns 1/F", {
  for (type in c("binary", "ordinal", "nominal")) {
    f <- mf_fit(mf_data(type), ncls = 2, nfld = 2, maxiter = 3)
    expect_equal(f$mixing, "equal")
    expect_equal(unname(f$FieldWeight), c(0.5, 0.5))
    expect_no_match(paste(capture.output(print(f)), collapse = "\n"), "Field Weight")
  }
  expect_error(mf_fit(mf_data("binary"), ncls = 2, nfld = 2, mixing = "free"), "should be one of")
})

test_that("the estimated weights are the mean field membership", {
  for (type in c("binary", "ordinal", "nominal")) {
    f <- mf_get(type, "field")
    expect_equal(sum(f$FieldWeight), 1)
    expect_equal(unname(f$FieldWeight), unname(colMeans(f$FieldMembership)), tolerance = 1e-10)
    expect_output(print(f), "Field Weight \\(estimated\\)")
    # the class side is untouched
    expect_equal(unname(f$ClassWeight), rep(1 / 3, 3))
    p <- predict(f, mf_data(type))
    expect_equal(unname(as.matrix(p$Membership)), unname(f$ClassMembership), tolerance = 1e-10)
  }
})

test_that("the ELBO, BIC and ICL match a direct count", {
  for (mixing in c("field", "both")) {
    f <- mf_get("ordinal", mixing)
    logP <- log(pmax(f$BCRM, 0) + exp(-12))
    M <- f$ClassMembership
    G <- f$FieldMembership
    ll <- function(M, G) {
      s <- 0
      for (q in 1:4) {
        s <- s + sum((t(G) %*% t(f$Q == q) %*% M) * logP[, , q])
      }
      return(s)
    }
    hard <- function(X) (X == apply(X, 1, max)) * 1
    lw <- log(f$ClassWeight)
    lv <- log(f$FieldWeight)
    expect_equal(
      f$elbo,
      ll(M, G) + sum(f$entropy) + sum(colSums(M) * lw) + sum(colSums(G) * lv)
    )
    k <- block_params(f)
    expect_equal(k, round(k))
    completed <- ll(hard(M), hard(G)) + sum(colSums(hard(M)) * lw) + sum(colSums(hard(G)) * lv)
    n_w <- if (mixing == "both") 2 else 0
    expect_equal(f$ICL, -2 * completed + (k + n_w) * log(200) + 2 * log(12))
  }
})

test_that("the field weights cost one df each and log(J) in BIC and CAIC", {
  f <- mf_get("binary", "field")
  t <- f$TestFitIndices
  # df if the two weights had not been counted
  df0 <- t$model_df + 2
  expect_equal(t$AIC, t$model_Chi_sq - 2 * t$model_df)
  expect_equal(t$BIC, t$model_Chi_sq - df0 * log(200) + 2 * log(12))
  expect_equal(t$CAIC, t$model_Chi_sq - df0 * (log(200) + 1) + 2 * (log(12) + 1))

  f <- mf_get("nominal", "both")
  t <- f$TestFitIndices
  k <- 3 * 3 * 3 + 2
  expect_equal(block_params(f), 27)
  expect_equal(t$AIC, -2 * f$elbo + 2 * (k + 2))
  expect_equal(t$BIC, -2 * f$elbo + k * log(200) + 2 * log(12))
  expect_equal(t$BIC, f$BIC_elbo)
  expect_equal(t$CAIC, -2 * f$elbo + k * (log(200) + 1) + 2 * (log(12) + 1))
})

test_that("ICL_exact uses the estimated field weights", {
  Q <- mf_raw()
  ZU <- array(0, c(200, 12, 4))
  ZU[cbind(rep(1:200, 12), rep(1:12, each = 200), as.vector(Q))] <- 1
  M <- diag(2)[rep(1:2, 100), ]
  G <- diag(2)[rep(1:2, c(9, 3)), ]
  lp <- log(c(0.5, 0.5))
  eq <- exametrika:::icl_exact(ZU, M, G, ncat = c(4, 4), log_prior_cls = lp)
  es <- exametrika:::icl_exact(ZU, M, G,
    ncat = c(4, 4), log_prior_cls = lp,
    log_prior_fld = log(c(0.75, 0.25))
  )
  expect_equal(
    es$ICL_exact - eq$ICL_exact,
    -2 * (9 * log(0.75) + 3 * log(0.25) + 12 * log(2))
  )
})

test_that("estimated weights cannot lower the bound from the same start", {
  for (type in c("ordinal", "nominal")) {
    expect_gte(mf_get(type, "field")$elbo, mf_get(type, "equal")$elbo - 1e-6)
  }
})

test_that("every cycle raises the monitored bound", {
  log <- capture.output(
    suppressWarnings(Biclustering(mf_data("nominal"),
      ncls = 3, nfld = 3, mixing = "both", verbose = TRUE
    )),
    type = "message"
  )
  v <- as.numeric(sub(".*elbo +(\\S+).*", "\\1", grep("elbo", log, value = TRUE)))
  expect_gt(length(v), 3)
  expect_true(all(diff(v) >= 0))
})

test_that("with conf the weights are the given shares of the items", {
  g <- rep(1:3, c(6, 4, 2))
  for (type in c("binary", "ordinal", "nominal")) {
    f <- mf_fit(mf_data(type), ncls = 2, conf = g, mixing = "field", maxiter = 5)
    expect_equal(unname(f$FieldWeight), c(6, 4, 2) / 12)
  }
})

test_that("GTM, mic, random starts and an empty field run", {
  skip_on_cran()
  d <- mf_data("ordinal")
  for (args in list(
    list(method = "R", estimation = "GTM", nstart = 2),
    list(method = "B", mic = TRUE, nstart = 0),
    list(method = "R", nfld = 6, nstart = 2)
  )) {
    base <- list(d, ncls = 3, nfld = 3, mixing = "both")
    base[names(args)] <- args
    f <- do.call(mf_fit, base)
    expect_true(is.finite(f$elbo) && is.finite(f$BIC_elbo))
    expect_equal(unname(f$FieldWeight), unname(colMeans(f$FieldMembership)), tolerance = 1e-10)
  }
  b <- mf_fit(mf_data("binary"), ncls = 3, nfld = 3, method = "R", mixing = "field", nstart = 4)
  expect_equal(sum(b$FieldWeight), 1)
})

test_that("rated data pass the argument on", {
  skip_on_cran()
  f <- mf_fit(mf_data("rated"), ncls = 3, nfld = 3, mixing = "field")
  expect_equal(f$mixing, "field")
  expect_equal(unname(f$FieldWeight), unname(colMeans(f$FieldMembership)), tolerance = 1e-10)
  expect_output(print(f), "Field Weight \\(estimated\\)")
})

test_that("GridSearch() passes the argument on", {
  skip_on_cran()
  g <- suppressWarnings(suppressMessages(GridSearch(mf_data("nominal"),
    fun = "Biclustering", index = "BIC_elbo", max_ncls = 3, max_nfld = 3,
    mixing = "field", verbose = FALSE
  )))
  expect_equal(g$optimal_result$mixing, "field")
})

test_that("equate() places new items under the field weights of the fit", {
  f <- mf_get("nominal", "field")
  X <- mf_raw()
  colnames(X)[11:12] <- c("New1", "New2")
  e <- suppressWarnings(suppressMessages(equate(f, X)))
  # the field posterior of a new item, at the converged class membership
  logP <- log(pmax(f$BCRM, 0) + exp(-12))
  ll <- sapply(1:3, function(k) {
    s <- 0
    for (q in 1:4) {
      s <- s + sum(t(X[, "New1"] == q) %*% e$Membership * logP[k, , q])
    }
    return(s)
  }) + log(f$FieldWeight)
  G <- exp(ll - max(ll)) / sum(exp(ll - max(ll)))
  expect_equal(unname(e$FieldMembership["New1", ]), unname(G), tolerance = 1e-6)
  # against the same fit read with equal weights, the diagnostic moves by the
  # weight of the field the item sits in
  f0 <- f
  f0$mixing <- "equal"
  e0 <- suppressWarnings(suppressMessages(equate(f0, X)))
  k <- e$FieldEstimated[["New1"]]
  expect_equal(k, e0$FieldEstimated[["New1"]])
  expect_equal(
    e0$NewFieldLogBF[["New1"]] - e$NewFieldLogBF[["New1"]],
    log(3 * f$FieldWeight[[k]]),
    tolerance = 0.05
  )
})

test_that("class and rank name the same side, and estimate is deprecated", {
  for (type in c("binary", "ordinal")) {
    d <- mf_data(type)
    a <- mf_fit(d, ncls = 2, nfld = 2, method = "R", init = "quantile", mixing = "rank")
    b <- mf_fit(d, ncls = 2, nfld = 2, method = "R", init = "quantile", mixing = "class")
    expect_identical(a, b)
    expect_equal(a$mixing, "rank")
    # other warnings (stanine cut points of these small data) may come along
    w <- capture_warnings(old <- suppressMessages(Biclustering(d,
      ncls = 2, nfld = 2, method = "R", init = "quantile", mixing = "estimate"
    )))
    expect_match(w, "deprecated.*mixing = \"rank\"", all = FALSE)
    expect_identical(old, a)
  }
  n <- mf_fit(mf_data("nominal"), ncls = 2, nfld = 2, mixing = "rank")
  expect_equal(n$mixing, "class")
  expect_output(print(n), "Class Weight \\(estimated\\)")
})

test_that("a rated fit warns once and passes estimate on as rank", {
  w <- capture_warnings(suppressMessages(
    f <- Biclustering(mf_data("rated"), ncls = 2, nfld = 2, mixing = "estimate", maxiter = 5)
  ))
  expect_equal(sum(grepl("deprecated", w)), 1)
  expect_equal(f$mixing, "rank")
})

test_that("fits of 2.3.x are still read as having estimated class weights", {
  f <- mf_fit(mf_data("nominal"), ncls = 2, nfld = 2, mixing = "class")
  p <- predict(f, mf_data("nominal"))
  f$mixing <- "estimate"
  expect_output(print(f), "Class Weight \\(estimated\\)")
  expect_equal(predict(f, mf_data("nominal")), p)
})
