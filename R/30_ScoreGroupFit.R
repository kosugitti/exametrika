# Fit indices against total-score groups for ordinal data ------------------
#
# The benchmark model of Shojima (2022) for binary data groups the respondents
# by total score (at most J + 1 groups) and gives every item a free correct
# response rate in each group. On ordinal data the total score takes too many
# values, and grouping by response pattern, as TestFitIndices does, puts almost
# every respondent in a group of one. Here every response is first turned into
# the share k/Q of its item (category k of Q), and the sum of the shares, which
# runs up to J, is cut at 0, 1, ..., J.

#' Assign respondents to J + 1 groups by their total score
#'
#' Category k of an item with Q categories scores k/Q, so that items with
#' different numbers of categories weigh the same. The lowest category is an
#' ordered response like the others and scores 1/Q, not 0. The groups are
#' sum <= 0, (0, 1], ..., (J-1, J]; the lowest ones are always empty, since the
#' sum is at least sum(1/Q). With missing responses the sum is J times the
#' mean share of the items answered.
#' @param Q response matrix coded from 1 (entries with Z == 0 are ignored)
#' @param Z 1 = observed, 0 = missing
#' @return integer vector of group numbers from 0 to J
#' @noRd
score_group_id <- function(Q, Z) {
  codes <- Q * Z
  n_cat <- pmax(apply(codes, 2, max), 1)
  share <- sweep(codes, 2, n_cat, "/")
  answered <- rowSums(Z)
  total <- ifelse(answered > 0, ncol(Q) * rowSums(share) / answered, 0)
  # round() keeps a sum of exactly 3 from being pushed up to group 4
  return(as.integer(ceiling(round(total, 8))))
}

#' Number of free category probabilities of one group: sum over items of
#' (number of categories observed on the item - 1)
#' @noRd
n_free_categories <- function(Q, Z) {
  n_cat <- vapply(seq_len(ncol(Q)), function(j) {
    return(length(unique(Q[Z[, j] == 1, j])))
  }, integer(1))
  return(sum(pmax(n_cat - 1, 0)))
}

#' Log-likelihood of free category probabilities per item within groups
#' @noRd
grouped_log_lik <- function(Q, Z, group) {
  ll <- vapply(seq_len(ncol(Q)), function(j) {
    ok <- Z[, j] == 1
    n <- table(group[ok], Q[ok, j])
    p <- n / rowSums(n)
    return(sum(n[n > 0] * log(p[n > 0])))
  }, numeric(1))
  return(sum(ll))
}

#' Fit indices of an ordinal biclustering against total-score groups
#'
#' The model enters with its expected log-likelihood given the memberships, as
#' the binary Biclustering() does, not with the ELBO: the benchmark is told the
#' group of every respondent, so charging only the model for the uncertainty of
#' the memberships would keep CFI well below 1 even for the true model. For the
#' same reason the class weights are not counted as parameters. AIC and the
#' like are left out on purpose: this log-likelihood is not penalised for
#' splitting classes, so it must not be used to choose the number of classes.
#' @param Q,Z responses coded from 1, and the observation indicator
#' @param expected_log_lik expected log-likelihood given the memberships
#' @param nparam number of block parameters
#' @noRd
score_group_fit <- function(Q, Z, expected_log_lik, nparam) {
  nobs <- nrow(Q)
  group <- score_group_id(Q, Z)
  size <- tabulate(match(group, unique(group)))
  n_group <- length(size)
  n_free <- n_free_categories(Q, Z)
  ell_B <- grouped_log_lik(Q, Z, group)
  ell_N <- grouped_log_lik(Q, Z, rep(1L, nobs))
  chi_A <- 2 * (ell_B - expected_log_lik)
  chi_B <- 2 * (ell_B - ell_N)
  df_A <- n_group * n_free - nparam
  df_B <- (n_group - 1) * n_free
  idx <- calcFitIndices(chi_A, chi_B, df_A, df_B, nobs)
  out <- structure(
    c(
      list(
        n_group = n_group,
        min_group_size = min(size),
        model_log_like = expected_log_lik,
        bench_log_like = ell_B,
        null_log_like = ell_N,
        model_Chi_sq = chi_A,
        null_Chi_sq = chi_B,
        model_df = df_A,
        null_df = df_B
      ),
      idx[c("NFI", "RFI", "IFI", "TLI", "CFI", "RMSEA")]
    ),
    class = c("exametrika", "ModelFit")
  )
  return(blank_unusable_fit(out))
}

#' Blank the indices that need a usable benchmark
#'
#' When the chi-square of the null model does not even exceed its degrees of
#' freedom, the benchmark has more parameters than the data can support (one
#' group per response pattern, typically). CFI would come out as 0 and RMSEA as
#' 0 whatever the model, so both are reported as NA, as nominal data do. AIC,
#' BIC and CAIC only compare models with each other and are kept.
#' @noRd
blank_unusable_fit <- function(fit) {
  if (is.finite(fit$null_Chi_sq) && fit$null_Chi_sq > fit$null_df) {
    return(fit)
  }
  for (nm in c("NFI", "RFI", "IFI", "TLI", "CFI", "RMSEA")) {
    fit[[nm]] <- NA_real_
  }
  return(fit)
}

#' Print helper: fit indices against total-score groups
#' @noRd
print_score_group_block <- function(fit, digits) {
  cat("\nFit against total-score groups (J + 1 groups)\n")
  y <- t(as.data.frame(unclass(fit)))
  colnames(y) <- "value"
  print(round(y, digits))
  cat("  not for choosing the number of classes or fields; use BIC_elbo or ICL\n")
  return(invisible(NULL))
}
