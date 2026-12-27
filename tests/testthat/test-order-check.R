# OrderCheck(): decreases of P(X >= b) from one rank to the next (2.4.0)

# A minimal fit with known boundary probabilities. Field1 raises its expected
# score at every step while P(X >= 2) falls once (0.60 -> 0.55).
order_fit <- function(model = 2, TRP = 1:3) {
  B <- array(0, c(2, 3, 4), dimnames = list(
    paste0("Field", 1:2), paste0(if (model == 1) "Class" else "Rank", 1:3),
    paste0(">=", 0:3)
  ))
  B[, , 1] <- 1
  B[1, , 2] <- c(0.60, 0.55, 0.80)
  B[1, , 3] <- c(0.20, 0.40, 0.50)
  B[2, , 2] <- c(0.30, 0.50, 0.70)
  B[2, , 3] <- c(0.10, 0.10, 0.30)
  return(structure(
    list(BBRM = B, TRP = TRP, model = model, SOACflg = TRUE, WOACflg = TRUE),
    class = c("exametrika", "ordinalBiclustering")
  ))
}

test_that("OrderCheck() finds a violation that SOAC does not see", {
  oc <- OrderCheck(order_fit())
  expect_s3_class(oc, c("exametrika", "OrderCheck"), exact = TRUE)
  expect_false(oc$ordered)
  expect_true(oc$SOACflg)
  expect_equal(oc$n_viol, 1)
  expect_equal(oc$max_viol, 0.05)
  expect_equal(oc$sum_viol, 0.05)
  expect_equal(oc$fields$n_viol, c(1, 0))
  expect_equal(oc$violations, data.frame(
    Field = "Field1", from = "Rank1", to = "Rank2", boundary = ">=1",
    increment = -0.05
  ))
  expect_equal(dim(oc$increment), c(2, 2, 2))
  expect_equal(oc$increment["Rank2->Rank3", "Field2", ">=2"], 0.2)
})

test_that("OrderCheck() does not count decreases within tol", {
  oc <- OrderCheck(order_fit(), tol = 0.06)
  expect_true(oc$ordered)
  expect_equal(oc$max_viol, 0)
  expect_equal(nrow(oc$violations), 0)
  expect_equal(min(oc$increment), 0)
})

test_that("OrderCheck() sorts the classes of method B by TRP", {
  oc <- OrderCheck(order_fit(model = 1, TRP = c(2, 1, 3)))
  expect_equal(oc$class_order, c("Class2", "Class1", "Class3"))
  expect_equal(dimnames(oc$increment)[[1]], c("Class2->Class1", "Class1->Class3"))
  # Class2 -> Class1: Field1 >=2 falls by 0.2, Field2 >=1 falls by 0.2
  expect_equal(oc$n_viol, 2)
  expect_equal(oc$sum_viol, 0.4)
})

test_that("OrderCheck() agrees with RankUpShift on fitted models", {
  set.seed(29)
  cls <- rep(1:4, each = 40)
  U <- sapply(1:6, function(j) {
    return(as.integer(cut((cls - 2.5) * 0.5 + rnorm(160), c(-Inf, -1, 0, 1, Inf))) - 1L)
  })
  dat <- suppressMessages(dataFormat(U, response.type = "ordinal"))
  fit_one <- function(...) {
    return(suppressMessages(suppressWarnings(
      Biclustering(dat, ncls = 4, nfld = 2, nstart = 0, verbose = FALSE, ...)
    )))
  }
  gtm <- fit_one(method = "R", estimation = "GTM")
  oc <- OrderCheck(gtm)
  expect_equal(dimnames(oc$increment), dimnames(gtm$RankUpShift))
  expect_equal(oc$n_viol, sum(gtm$RankUpShift < -1e-6))
  expect_equal(oc$increment, gtm$RankUpShift, tolerance = 1e-5)
  iso <- OrderCheck(fit_one(method = "R", estimation = "isotonic"))
  expect_true(iso$ordered)
  b <- fit_one(method = "B")
  expect_equal(OrderCheck(b)$class_order, paste0("Class", order(b$TRP)))
})

test_that("OrderCheck() prints its summary", {
  expect_output(print(OrderCheck(order_fit())), "Violations: 1 of 8")
  expect_output(print(OrderCheck(order_fit())), "Rank1 +Rank2 +>=1")
  expect_output(print(OrderCheck(order_fit(), tol = 0.06)), "Ordered: TRUE")
})

test_that("OrderCheck() refuses what it does not support", {
  expect_error(OrderCheck(J35S500), "ordinal data")
  irm <- order_fit()
  irm$model <- NULL
  expect_error(OrderCheck(irm), "Biclustering_IRM")
  old <- order_fit()
  old$BBRM <- NULL
  expect_error(OrderCheck(old), "2.4.0")
  expect_error(OrderCheck(order_fit(), tol = -1), "non-negative")
})
