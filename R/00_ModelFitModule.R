#' @title Group respondents by total score for the EM starting values
#' @description
#' Cutting at score quantiles is what the reference implementation does and is
#' kept unchanged. It can leave a group empty when the score distribution is
#' lumpy -- few categories with a strong ceiling or floor is enough -- and the
#' caller then divides by a zero count.
#' @param score numeric vector of total scores
#' @param ngroup number of groups (equal to the number of latent ranks)
#' @noRd
score_groups <- function(score, ngroup) {
  cuts <- stats::quantile(score, probs = (seq_len(ngroup - 1)) / ngroup)
  return(rowSums(outer(score, cuts, ">")) + 1)
}

#' @title Repair score groups that came out empty
#' @description
#' An empty score group has no respondents to average, so its starting values are
#' 0/0. Left alone the NaN propagates: `sort()` drops it, the result no longer
#' fills the array slice it is assigned to, and the run dies with a message about
#' replacement lengths that says nothing about scores. These are starting values,
#' and an empty group means the data have nothing to say about that stretch of
#' the scale, so the nearest group that does have respondents is borrowed.
#'
#' Groups are ordered by score, which is what makes the nearest one the sensible
#' donor. Repairing the values rather than changing how the groups are cut keeps
#' the quantile rule identical to the reference implementation on every dataset.
#' @param arr array whose last margin indexes the score groups
#' @noRd
fill_empty_groups <- function(arr) {
  ngroup <- dim(arr)[length(dim(arr))]
  usable <- vapply(seq_len(ngroup), function(q) {
    all(is.finite(asub_last(arr, q)))
  }, logical(1))
  if (all(usable)) {
    return(arr)
  }
  if (!any(usable)) {
    return(arr)
  }
  donors <- which(usable)
  for (q in which(!usable)) {
    nearest <- donors[which.min(abs(donors - q))]
    arr <- assign_last(arr, q, asub_last(arr, nearest))
  }
  return(arr)
}

#' @noRd
asub_last <- function(arr, q) {
  d <- length(dim(arr))
  if (d == 2) {
    return(arr[, q])
  }
  return(arr[, , q])
}

#' @noRd
assign_last <- function(arr, q, value) {
  d <- length(dim(arr))
  if (d == 2) {
    arr[, q] <- value
  } else {
    arr[, , q] <- value
  }
  return(arr)
}

#' @title Charge test-level parameters to the test fit indices
#' @description
#' `ItemFit()` counts parameters per item, so a parameter that belongs to the
#' test as a whole (the C - 1 free class weights when `mixing = "estimate"`)
#' has no item to sit on. This takes it off the test degrees of freedom and
#' recomputes the indices that depend on them; the item indices are untouched.
#' @param test A `ModelFit` list as returned in `ItemFit()$test`
#' @param extra Number of extra parameters
#' @param nobs Sample size
#' @return The updated `ModelFit` list
#' @noRd
charge_test_params <- function(test, extra, nobs) {
  if (extra == 0) {
    return(test)
  }
  df_A <- test$model_df - extra
  idx <- calcFitIndices(test$model_Chi_sq, test$null_Chi_sq, df_A, test$null_df, nobs)
  test$model_df <- df_A
  for (nm in names(idx)) {
    test[[nm]] <- idx[[nm]]
  }
  return(test)
}

#' Charge estimated field weights to a test fit
#'
#' They cost a degree of freedom each, but their sample is the J items, so the
#' BIC and CAIC penalties use log(J) instead of log(n) for them (see
#' R/00_VariationalFit.R).
#' @param test ModelFit list
#' @param extra number of estimated field weights (F - 1, or 0)
#' @param nobs,nitems respondents and items
#' @noRd
charge_field_params <- function(test, extra, nobs, nitems) {
  if (extra == 0) {
    return(test)
  }
  test <- charge_test_params(test, extra, nobs)
  shift <- extra * (log(nobs) - log(nitems))
  test$BIC <- test$BIC - shift
  test$CAIC <- test$CAIC - shift
  return(test)
}

#' @title Model Fit Functions for Items
#' @description
#' A general function that returns the model fit indices.
#' @param U U is either a data class of exametrika, or raw data. When raw data is given,
#' it is converted to the exametrika class with the [dataFormat] function.
#' @param Z Z is a missing indicator matrix of the type matrix or data.frame
#' @param ell_A log likelihood of this model
#' @param nparam number of parameters for this model
#' @return
#' \describe{
#' \item{model_log_like}{log likelihood of analysis model}
#' \item{bench_log_like}{log likelihood of benchmark model}
#' \item{null_log_like}{log likelihood of null model}
#' \item{model_Chi_sq}{Chi-Square statistics for analysis model}
#' \item{null_Chi_sq}{Chi-Square statistics for null model}
#' \item{model_df}{degrees of freedom of analysis model}
#' \item{null_df}{degrees of freedom of null model}
#' \item{NFI}{Normed Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RFI}{Relative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{IFI}{Incremental Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{TLI}{Tucker-Lewis Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{CFI}{Comparative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RMSEA}{Root Mean Square Error of Approximation. Smaller values closer to 0.0 indicate a better fit.}
#' \item{AIC}{Akaike Information Criterion. A lower value indicates a better fit.}
#' \item{CAIC}{Consistent AIC.A lower value indicates a better fit.}
#' \item{BIC}{Bayesian Information Criterion. A lower value indicates a better fit.}
#' }
#' @note This is an internal helper that the model functions call with their
#' own log-likelihood and parameter count. It will no longer be exported in
#' exametrika 3.0.0; the fit indices of a fitted model are available in its
#' `TestFitIndices` and `ItemFitIndices` elements.
#' @keywords internal
#' @export
ItemFit <- function(U, Z, ell_A, nparam) {
  ## Item Fit Indices
  testlength <- ncol(U)
  nobs <- NROW(U)
  nrs <- colSums(Z)
  crr <- colSums(Z * U) / nrs
  const <- exp(-testlength)
  # Null model
  # Observed responses only: nrs, not nobs, weights the null model (2.2.0).
  ell_N <- nrs * crr * log(crr + const) + nrs * (1 - crr) * log(1 - crr + const)
  # Benchmark model
  total <- rowSums(Z * U)
  totalList <- sort(unique(total))
  # totalDist <- as.vector(table(total))
  ntotal <- length(totalList)
  ## Group Membership Profile Matrix
  MsG <- matrix(0, ncol = ntotal, nrow = nobs)
  for (i in 1:nobs) {
    MsG[i, which(totalList == total[i])] <- 1
  }
  ## PjG. Incorrect counts come from Z * (1 - U), not from the group size, so
  ## that a missing cell is neither a correct nor an incorrect response (2.2.0).
  U1gj <- t(MsG) %*% (Z * U)
  U0gj <- t(MsG) %*% (Z * (1 - U))
  PjG <- ifelse(U1gj + U0gj > 0, U1gj / (U1gj + U0gj), 0)
  ell_B <- colSums(U1gj * log(PjG + const) + U0gj * log(1 - PjG + const))

  # chisquares
  chi_A <- 2 * (ell_B - ell_A)
  chi_B <- 2 * (ell_B - ell_N)

  # dfs
  df_B <- rep(ntotal - 1, testlength)
  # nparam may be a scalar (shared across items) or a per-item vector
  # (e.g. shape-restricted block counts from the isotonic core)
  df_A <- ntotal - nparam
  if (length(df_A) == 1L) {
    df_A <- rep(df_A, testlength)
  }

  ItemFitIndices <- calcFitIndices(
    chi_A,
    chi_B,
    df_A,
    df_B,
    nobs
  )
  ItemFitIndices <- structure(
    c(list(
      model_log_like = ell_A,
      bench_log_like = ell_B,
      null_log_like = ell_N,
      model_Chi_sq = chi_A,
      null_Chi_sq = chi_B,
      model_df = df_A,
      null_df = df_B
    ), ItemFitIndices),
    class = c("exametrika", "ModelFit")
  )

  TestFitIndices <- calcFitIndices(
    sum(chi_A),
    sum(chi_B),
    sum(df_A),
    sum(df_B),
    nobs
  )
  TestFitIndices <- structure(
    c(list(
      model_log_like = sum(ell_A),
      bench_log_like = sum(ell_B),
      null_log_like = sum(ell_N),
      model_Chi_sq = sum(chi_A),
      null_Chi_sq = sum(chi_B),
      model_df = sum(df_A),
      null_df = sum(df_B)
    ), TestFitIndices),
    class = c("exametrika", "ModelFit")
  )

  ret <- list(
    item = ItemFitIndices,
    test = TestFitIndices
  )
  return(ret)
}

#' @title Model Fit Functions for test whole
#' @description
#' A general function that returns the model fit indices.
#' @param U U is either a data class of exametrika, or raw data. When raw data is given,
#' it is converted to the exametrika class with the [dataFormat] function.
#' @param Z Z is a missing indicator matrix of the type matrix or data.frame
#' @param ell_A log likelihood of this model
#' @param nparam number of parameters for this model
#' @return
#' \describe{
#' \item{model_log_like}{log likelihood of analysis model}
#' \item{bench_log_like}{log likelihood of benchmark model}
#' \item{null_log_like}{log likelihood of null model}
#' \item{model_Chi_sq}{Chi-Square statistics for analysis model}
#' \item{null_Chi_sq}{Chi-Square statistics for null model}
#' \item{model_df}{degrees of freedom of analysis model}
#' \item{null_df}{degrees of freedom of null model}
#' \item{NFI}{Normed Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RFI}{Relative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{IFI}{Incremental Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{TLI}{Tucker-Lewis Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{CFI}{Comparative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RMSEA}{Root Mean Square Error of Approximation. Smaller values closer to 0.0 indicate a better fit.}
#' \item{AIC}{Akaike Information Criterion. A lower value indicates a better fit.}
#' \item{CAIC}{Consistent AIC.A lower value indicates a better fit.}
#' \item{BIC}{Bayesian Information Criterion. A lower value indicates a better fit.}
#' }
#' @note This is an internal helper that the model functions call with their
#' own log-likelihood and parameter count. It will no longer be exported in
#' exametrika 3.0.0; the fit indices of a fitted model are available in its
#' `TestFitIndices` and `ItemFitIndices` elements.
#' @keywords internal
#' @export

TestFit <- function(U, Z, ell_A, nparam) {
  nres <- colSums(Z)
  nitem <- NCOL(U)
  nobs <- NROW(U)
  crr <- colSums(Z * U) / nres
  const <- exp(-nitem)
  # Benchmark model
  total <- rowSums(Z * U)
  totalList <- sort(unique(total))
  # totalDist <- as.vector(table(total))
  ntotal <- length(totalList)
  ## Group Membership Profile Matrix
  MsG <- matrix(0, ncol = nobs, nrow = ntotal)
  for (i in 1:nobs) {
    MsG[which(total[i] == totalList), i] <- 1
  }
  ## PjG
  U1gj <- MsG %*% (Z * U)
  U0gj <- MsG %*% (Z * (1 - U))
  PjG <- ifelse(U1gj + U0gj > 0, U1gj / (U1gj + U0gj), 0)
  ell_B <- colSums(U1gj * log(PjG + const) + U0gj * log(1 - PjG + const))
  ell_B <- sum(ell_B)
  bench_nparm <- ntotal * nitem
  # Null model, on observed responses only (2.2.0)
  ell_N <- nres * crr * log(crr + const) + nres * (1 - crr) * log(1 - crr + const)
  ell_N <- sum(ell_N)
  null_nparam <- nitem
  df_B <- bench_nparm - null_nparam
  chi_B <- 2 * (ell_B - ell_N)
  # Analysis model
  chi_A <- 2 * (ell_B - ell_A)
  df_A <- bench_nparm - nparam

  indices <- calcFitIndices(chi_A, chi_B, df_A, df_B, nobs)
  TestFitIndices <- structure(
    c(list(
      model_log_like = ell_A,
      bench_log_like = ell_B,
      null_log_like = ell_N,
      model_Chi_sq = chi_A,
      null_Chi_sq = chi_B,
      model_df = df_A,
      null_df = df_B
    ), indices),
    class = c("exametrika", "ModelFit")
  )
  return(TestFitIndices)
}

#' @title Model Fit Functions for saturated model
#' @description
#' A general function that returns the model fit indices.
#' @param U U is either a data class of exametrika, or raw data. When raw data is given,
#' it is converted to the exametrika class with the [dataFormat] function.
#' @param Z Z is a missing indicator matrix of the type matrix or data.frame
#' @param ell_A log likelihood of this model
#' @param nparam number of parameters for this model
#' @return
#' \describe{
#' \item{model_log_like}{log likelihood of analysis model}
#' \item{bench_log_like}{log likelihood of benchmark model}
#' \item{null_log_like}{log likelihood of null model}
#' \item{model_Chi_sq}{Chi-Square statistics for analysis model}
#' \item{null_Chi_sq}{Chi-Square statistics for null model}
#' \item{model_df}{degrees of freedom of analysis model}
#' \item{null_df}{degrees of freedom of null model}
#' \item{NFI}{Normed Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RFI}{Relative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{IFI}{Incremental Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{TLI}{Tucker-Lewis Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{CFI}{Comparative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RMSEA}{Root Mean Square Error of Approximation. Smaller values closer to 0.0 indicate a better fit.}
#' \item{AIC}{Akaike Information Criterion. A lower value indicates a better fit.}
#' \item{CAIC}{Consistent AIC.A lower value indicates a better fit.}
#' \item{BIC}{Bayesian Information Criterion. A lower value indicates a better fit.}
#' }
#' @note This is an internal helper that the model functions call with their
#' own log-likelihood and parameter count. It will no longer be exported in
#' exametrika 3.0.0; the fit indices of a fitted model are available in its
#' `TestFitIndices` and `ItemFitIndices` elements.
#' @keywords internal
#' @export

TestFitSaturated <- function(U, Z, ell_A, nparam) {
  nres <- colSums(Z)
  nitem <- NCOL(U)
  nobs <- NROW(U)
  crr <- colSums(Z * U) / nres
  const <- exp(-nitem)
  # Benchmark model
  ell_B <- 0
  npattern <- length(as.numeric(table(apply(ifelse(Z == 1, U, NA), 1, paste, collapse = ""))))
  bench_nparm <- npattern * nitem
  # Null model, on observed responses only (2.2.0)
  ell_N <- nres * crr * log(crr + const) + nres * (1 - crr) * log(1 - crr + const)
  ell_N <- sum(ell_N)
  null_nparam <- nitem
  df_B <- bench_nparm - null_nparam
  chi_B <- 2 * (ell_B - ell_N)
  # Analysis model
  chi_A <- 2 * (ell_B - ell_A)
  df_A <- bench_nparm - nparam

  indices <- calcFitIndices(chi_A, chi_B, df_A, df_B, nobs)
  TestFitIndices <- structure(
    c(list(
      model_log_like = ell_A,
      bench_log_like = ell_B,
      null_log_like = ell_N,
      model_Chi_sq = chi_A,
      null_Chi_sq = chi_B,
      model_df = df_A,
      null_df = df_B
    ), indices),
    class = c("exametrika", "ModelFit")
  )
  return(TestFitIndices)
}

#' @title calc Fit Indices
#' @description
#' A general function that returns the model fit indices.
#' @param chi_A chi-squares for this model
#' @param chi_B chi-squares for compared model
#' @param df_A degrees of freedom for this model
#' @param df_B degrees of freedom for compared model
#' @param nobs number of observations for Information criteria
#' @return
#' \describe{
#' \item{NFI}{Normed Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RFI}{Relative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{IFI}{Incremental Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{TLI}{Tucker-Lewis Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{CFI}{Comparative Fit Index. Lager values closer to 1.0 indicate a better fit.}
#' \item{RMSEA}{Root Mean Square Error of Approximation. Smaller values closer to 0.0 indicate a better fit.}
#' \item{AIC}{Akaike Information Criterion. A lower value indicates a better fit.}
#' \item{CAIC}{Consistent AIC.A lower value indicates a better fit.}
#' \item{BIC}{Bayesian Information Criterion. A lower value indicates a better fit.}
#' }
#' @note This is an internal helper that turns the chi-square statistics of
#' the analysis and benchmark models into fit indices. It will no longer be
#' exported in exametrika 3.0.0; use the `TestFitIndices` element of a fitted
#' model, or `M2()`, instead.
#' @keywords internal
#' @export
#'

calcFitIndices <- function(chi_A, chi_B, df_A, df_B, nobs) {
  corrected_values <- pmax(chi_A - df_A, 0)
  # RMSEA is undefined for df <= 0 (set to NaN below); taking the square root
  # of a negative ratio there only raised a warning per item (2.3.0).
  RMSEA <- ifelse(df_A > 0, sqrt(corrected_values / (pmax(df_A, 1) * (nobs - 1))), NaN)

  AIC <- chi_A - 2 * df_A
  CAIC <- chi_A - df_A * (log(nobs) + 1)
  BIC <- chi_A - df_A * log(nobs)

  NFI <- (chi_A / chi_B)
  RFI <- ((chi_A / df_A) / (chi_B / df_B))
  IFI <- ((chi_A - df_A) / (chi_B - df_A))
  TLI <- ((chi_A / df_A) - 1) / ((chi_B / df_B) - 1)
  CFI <- ((chi_A - df_A) / (chi_B - df_B))

  ## Clip Function
  vars <- list(NFI, RFI, IFI, TLI, CFI)
  names <- c("NFI", "RFI", "IFI", "TLI", "CFI")

  for (i in seq_along(vars)) {
    assign(names[i], 1 - pmin(pmax(vars[[i]], 0), 1))
  }

  for (i in seq_along(chi_A)) {
    if (df_A[i] <= 0) {
      RFI[i] <- NaN
      TLI[i] <- NaN
      RMSEA[i] <- NaN
    }
  }

  return(list(
    NFI = NFI, RFI = RFI, IFI = IFI, TLI = TLI, CFI = CFI,
    RMSEA = RMSEA, AIC = AIC, CAIC = CAIC, BIC = BIC
  ))
}
