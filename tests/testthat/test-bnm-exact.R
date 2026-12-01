# BNM_exact(): exhaustive structure search under an item order

# small binary data with a planted chain and some missing cells
make_bnm_data <- function(n = 150, seed = 11) {
  set.seed(seed)
  a <- rbinom(n, 1, 0.7)
  b <- rbinom(n, 1, ifelse(a == 1, 0.75, 0.25))
  c <- rbinom(n, 1, ifelse(b == 1, 0.6, 0.2))
  d <- rbinom(n, 1, 0.4)
  dat <- data.frame(V1 = a, V2 = b, V3 = c, V4 = d)
  dat$V3[c(3, 17)] <- NA
  dat$V2[40] <- NA
  return(dat)
}

test_that("BNM_exact matches the minimum over every DAG in its search space", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  fit <- BNM_exact(tmp, maxParents = 2)
  bench <- BNM_bench_stats(tmp$U, tmp$Z)

  # all upper-triangular DAGs in the used order with at most 2 parents per item
  ord <- fit$item_order
  J <- length(ord)
  ut <- which(upper.tri(diag(J)))
  best <- Inf
  for (code in 0:(2^length(ut) - 1)) {
    a <- matrix(0, J, J, dimnames = list(ord, ord))
    a[ut] <- as.integer(intToBits(code))[seq_along(ut)]
    if (any(colSums(a) > 2)) next
    best <- min(best, BNM_fit_BIC(tmp, a, bench))
  }
  expect_equal(fit$TestFitIndices$BIC, best, tolerance = 1e-10)
})

test_that("the GA/PBIL BIC kernel agrees with BNM() when responses are missing", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  expect_true(any(tmp$Z == 0))
  a <- matrix(0, 4, 4, dimnames = list(tmp$ItemLabel, tmp$ItemLabel))
  a["V1", "V2"] <- a["V2", "V3"] <- a["V1", "V4"] <- 1
  expect_equal(
    BNM_fit_BIC(tmp, a, BNM_bench_stats(tmp$U, tmp$Z)),
    BNM(tmp, adj_matrix = a)$TestFitIndices$BIC,
    tolerance = 1e-10
  )
})

test_that("BNM_exact returns the BNM() fit of its DAG and respects the order", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  fit <- BNM_exact(tmp)
  ref <- BNM(tmp, adj_matrix = fit$adj)
  expect_equal(fit$TestFitIndices, ref$TestFitIndices)
  expect_s3_class(fit, "BNM")

  # default order = decreasing correct response rate
  expect_equal(fit$item_order, tmp$ItemLabel[order(crr(tmp), decreasing = TRUE)])
  # every edge points forward in the order
  rk <- match(tmp$ItemLabel, fit$item_order)
  e <- which(fit$adj == 1, arr.ind = TRUE)
  expect_true(all(rk[e[, 1]] < rk[e[, 2]]))
  # the planted chain V1 -> V2 -> V3 is found
  expect_equal(fit$adj["V1", "V2"], 1)
  expect_equal(fit$adj["V2", "V3"], 1)
})

test_that("BNM_exact uses a user order and limits the number of parents", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  fit <- BNM_exact(tmp, order = c("V3", "V2", "V1", "V4"))
  expect_equal(fit$item_order, c("V3", "V2", "V1", "V4"))
  rk <- match(tmp$ItemLabel, fit$item_order)
  e <- which(fit$adj == 1, arr.ind = TRUE)
  expect_true(all(rk[e[, 1]] < rk[e[, 2]]))
  # column numbers give the same result
  expect_equal(BNM_exact(tmp, order = c(3, 2, 1, 4))$adj, fit$adj)

  expect_equal(sum(BNM_exact(tmp, maxParents = 0)$adj), 0)
  expect_true(all(colSums(BNM_exact(tmp, maxParents = 1)$adj) <= 1))
  expect_equal(BNM_exact(tmp, maxParents = Inf)$maxParents, 3L)
})

test_that("precedence changes the base order as little as possible", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  base <- BNM_exact(tmp)$item_order
  # move the last item in front of the first
  fit <- BNM_exact(tmp, precedence = data.frame(from = base[4], to = base[1]))
  expect_equal(fit$item_order, c(base[2], base[3], base[4], base[1]))
  # a constraint that already holds changes nothing
  expect_equal(BNM_exact(tmp, precedence = cbind(base[1], base[2]))$item_order, base)
  # repeated rows are harmless
  expect_equal(
    BNM_exact(tmp, precedence = rbind(c(base[4], base[1]), c(base[4], base[1])))$item_order,
    fit$item_order
  )
  # precedence also applies on top of a user order
  fit2 <- BNM_exact(tmp, order = c("V1", "V2", "V3", "V4"), precedence = cbind("V4", "V2"))
  expect_equal(fit2$item_order, c("V1", "V3", "V4", "V2"))
})

test_that("BNM_exact rejects bad orders and constraints", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  expect_error(BNM_exact(tmp, order = c("V1", "V2", "V3")), "Missing: V4")
  expect_error(BNM_exact(tmp, order = c("V1", "V2", "V2", "V4")), "Duplicated: V2")
  expect_error(BNM_exact(tmp, order = c("V1", "V2", "V3", "X")), "not items: X")
  expect_error(BNM_exact(tmp, precedence = rbind(c("V1", "V2"), c("V2", "V1"))), "cycle")
  expect_error(BNM_exact(tmp, precedence = cbind("V1", "V1")), "precede itself")
  expect_error(BNM_exact(tmp, maxParents = -1), "maxParents")
  expect_error(BNM_exact(tmp, n_alt = 0), "n_alt")
})

test_that("alternatives list the best n_alt parent sets per item", {
  tmp <- suppressMessages(dataFormat(make_bnm_data()))
  fit1 <- BNM_exact(tmp)
  expect_equal(nrow(fit1$alternatives), 4)
  expect_true(all(fit1$alternatives$delta_BIC == 0))

  fit <- BNM_exact(tmp, n_alt = 3)
  alt <- fit$alternatives
  # the first item has only the empty set; the others are capped at 3
  expect_equal(as.vector(table(alt$Item)[fit$item_order]), c(1, 2, 3, 3))
  for (it in unique(alt$Item)) {
    d <- alt$delta_BIC[alt$Item == it]
    expect_equal(d[1], 0)
    expect_false(is.unsorted(d))
    # rank 1 is the parent set in the selected DAG
    pa <- tmp$ItemLabel[fit$adj[, it] == 1]
    expect_equal(alt$Parents[alt$Item == it][1], if (length(pa)) paste(pa, collapse = ", ") else "No Parents")
  }
  # swapping one item's parent set changes the total BIC by exactly delta_BIC
  it <- fit$item_order[3]
  second <- strsplit(alt$Parents[alt$Item == it][2], ", ")[[1]]
  a <- fit$adj
  a[, it] <- 0
  if (!identical(second, "No Parents")) a[second, it] <- 1
  expect_equal(
    BNM(tmp, adj_matrix = a)$TestFitIndices$BIC - fit$TestFitIndices$BIC,
    alt$delta_BIC[alt$Item == it][2],
    tolerance = 1e-8
  )
})

test_that("BNM_exact is at least as good as BNM_GA on J15S500", {
  skip_on_cran()
  ex <- BNM_exact(J15S500)
  ga <- BNM_GA(J15S500, seed = 1)
  expect_lte(ex$TestFitIndices$BIC, ga$TestFitIndices$BIC + 1e-8)
  expect_equal(ex$item_order, J15S500$ItemLabel[order(crr(J15S500), decreasing = TRUE)])
})
