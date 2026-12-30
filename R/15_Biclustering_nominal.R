#' @rdname Biclustering
#' @param ncls Number of latent classes/ranks to identify (between 2 and 20).
#' @param nfld Number of latent fields (item clusters) to identify.
#' @param Z Missing indicator matrix of type matrix or data.frame. Values of 1 indicate
#' observed responses, while 0 indicates missing data.
#' @param w Item weight vector specifying the relative importance of each item.
#' @param na Values to be treated as missing values.
#' @param method Analysis method to use (character string):
#'   * For nominal data, only "Biclustering" is available.
#' @param conf Confirmatory parameter for pre-specified field assignments. Can be either:
#'   * A vector with items and corresponding fields in sequence
#'   * A field membership profile matrix (items x fields) with 0/1 values
#'   * NULL (default) for exploratory analysis where field memberships are estimated
#' @param maxiter Maximum number of EM algorithm iterations. Default is 1000.
#' @param verbose Logical; if TRUE, displays progress during estimation. Default is FALSE.
#' @param alpha Dirichlet distribution concentration parameter for prior density of field reference probabilities. Default is 1.
#' @param ... Additional arguments passed to specific methods.
#' #'
#' @examples
#' \donttest{
#' # Perform Biclustering for nominal sample data()
#' # Analyze data with 5 fields and 6 classes
#' result.Bi <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "B")
#' }
#' @export
Biclustering.nominal <- function(U,
                                 ncls = 2, nfld = 2,
                                 method = "B",
                                 conf = NULL,
                                 conf_class = NULL,
                                 mic = FALSE,
                                 maxiter = 1000,
                                 verbose = FALSE,
                                 alpha = 1,
                                 mixing = c("equal", "estimate"),
                                 mixing_field = c("equal", "estimate"), ...) {
  warn_unused_dots(list(...), "Biclustering")
  mixing <- match.arg(mixing)
  estimate_w <- mixing == "estimate"
  mixing_field <- match.arg(mixing_field)
  estimate_v <- mixing_field == "estimate"
  # Nominal categories have no order, so there is no Ranklustering: accept
  # the spelling of the other methods and refuse "R" by name
  if (!method %in% c("B", "Biclustering")) {
    stop(
      "Nominal data have no rank order, so Ranklustering (method = \"", method,
      "\") is not available; use method = \"B\", or ordinal data.",
      call. = FALSE
    )
  }
  tmp <- U
  # Codes are shifted, not renumbered per item: a field's items share the
  # block probabilities, so category q must mean the same on every item.
  cat_shift <- category_shift(tmp$Q)
  tmp$Q <- shift_category_codes(tmp$Q)
  nobs <- NROW(tmp$Q)
  nitems <- NCOL(tmp$Q)
  const <- exp(-nitems)
  # -Inf, not -1/const = -exp(J): the old sentinel sits above the real
  # log-likelihood on short tests with many respondents, which ended the
  # loop after one cycle while reporting convergence. The first pass skips
  # the comparison instead (emt == 0).
  test_log_lik <- -Inf
  old_test_log_lik <- -Inf
  emt <- 0
  maxemt <- maxiter

  # ncat <- as.vector(tmp$categories)
  maxQ <- max(tmp$Q[tmp$Z == 1])

  ## confirmatory
  # set conf_mat for confirmatory clustering
  if (!is.null(conf)) {
    if (verbose) {
      message("Confirmatory Clustering is chosen.")
    }
    conf_mat <- build_conf_mat(conf, NCOL(U$Q))
    nfld <- NCOL(conf_mat)
  } else {
    conf_mat <- NULL
  }

  # set conf_class_mat for class-side confirmatory clustering
  if (!is.null(conf_class)) {
    if (verbose) {
      message("Class-side Confirmatory Clustering is chosen.")
    }
    if (is.vector(conf_class)) {
      if (length(conf_class) != nobs) {
        stop("conf_class vector size does NOT match with the number of respondents.")
      }
      conf_class_mat <- matrix(0, nrow = nobs, ncol = max(conf_class))
      for (i in seq_len(NROW(conf_class_mat))) {
        conf_class_mat[i, conf_class[i]] <- 1
      }
    } else if (is.matrix(conf_class) || is.data.frame(conf_class)) {
      if (NROW(conf_class) != nobs) {
        stop("conf_class matrix size does NOT match with the number of respondents.")
      }
      if (any(!conf_class %in% c(0, 1))) {
        stop("The conf_class matrix should only contain 0s and 1s.")
      }
      if (any(rowSums(conf_class) > 1)) {
        stop("The row sums of the conf_class matrix must be equal to 1.")
      }
      conf_class_mat <- as.matrix(conf_class)
    } else {
      stop("conf_class is not set properly.")
    }
    ncls <- NCOL(conf_class_mat)
  } else {
    conf_class_mat <- NULL
  }

  if (ncls < 2 || ncls > 20) {
    stop("Please set the number of classes to a number between 2 and less than 20.")
  }

  if (alpha <= 0) {
    stop("alpha must be positive (alpha > 0)")
  }

  ##
  fld0 <- pmin(ceiling(1:nitems / (nitems / nfld)), nfld)
  med_order <- order(apply(tmp$Q, 2, median), decreasing = TRUE)
  fld <- fld0[match(1:nitems, med_order)]
  fldmemb <- matrix(0, nrow = nitems, ncol = nfld)
  clsmemb <- matrix(1 / ncls, nrow = nobs, ncol = ncls)
  for (i in 1:nitems) {
    fldmemb[i, fld[i]] <- 1
  }
  ## Confirmatory Biclustering
  if (!any(is.null(conf_mat))) {
    fldmemb <- conf_mat
  }

  ## 3-dimensiona allay(nfld x ncls x Q)
  BCRM <- array(NA, dim = c(nfld, ncls, maxQ))
  for (i in 1:nfld) {
    for (j in 1:ncls) {
      class_effect <- j / ncls
      field_effect <- (nfld - i + 1) / nfld
      BCRM[i, j, ] <- init_field_membership_probs(maxQ, class_effect, field_effect)
    }
  }

  # One-hot encode tmp$Q into Uq[i, j, tmp$Q[i,j]] = 1 using matrix indexing.
  # Replaces a nobs*nitems R-level double loop with a single C-level write
  # into the flat backing storage of the 3-D array.
  # Missing entries (tmp$Z == 0) are left at zero; every downstream use of
  # Uq is masked by tmp$Z so the missing-cell values are never read.
  Uq <- array(0, dim = c(nobs, nitems, maxQ))
  valid <- as.vector(tmp$Z) == 1
  Uq[cbind(
    rep(seq_len(nobs), times = nitems)[valid],
    rep(seq_len(nitems), each = nobs)[valid],
    as.vector(tmp$Q)[valid]
  )] <- 1

  # Class weights: 1/C (Shojima, 2022), or estimated in the M-step as the mean
  # class membership (mixing = "estimate", 2.3.0), as in the binary
  # Biclustering. Field weights: 1/F, or the mean field membership
  # (mixing_field = "estimate", 2.4.0). With equal weights none of the lines
  # that touch log_w or log_v runs, so the fit is unchanged to the bit.
  log_w <- rep(-log(ncls), ncls)
  log_v <- rep(-log(nfld), nfld)

  # iteration -------------------------------------------------------
  converge <- TRUE
  FLG <- TRUE
  while (FLG) {
    if (emt > 0 && (!is.finite(test_log_lik) ||
      test_log_lik - old_test_log_lik < 1e-8 * abs(old_test_log_lik))) {
      if (!is.finite(test_log_lik)) converge <- FALSE
      FLG <- FALSE
      break
    }
    if (emt >= maxemt) {
      message("\nReached the maximum number of iterations (", maxemt, ").")
      message("Warning: Algorithm may not have converged. Interpret results with caution.")
      converge <- FALSE
      FLG <- FALSE
      break
    }

    emt <- emt + 1
    old_test_log_lik <- test_log_lik
    old_clsmemb <- clsmemb
    old_fldmemb <- fldmemb
    old_log_w <- log_w
    old_log_v <- log_v

    tmpL <- matrix(0, nrow = nobs, ncol = ncls)
    for (q in 1:maxQ) {
      tmpL <- tmpL + (tmp$Z * Uq[, , q]) %*% fldmemb %*% log(BCRM[, , q] + const)
    }
    if (estimate_w) {
      tmpL <- sweep(tmpL, 2, log_w, "+")
    }

    clsmemb <- row_softmax(tmpL)

    if (!is.null(conf_class_mat)) {
      clsmemb <- conf_class_mat
    }
    if (estimate_w) {
      # Floored at const so that log(w) stays finite
      w_new <- pmax(colMeans(clsmemb), const)
      log_w <- log(w_new / sum(w_new))
    }

    tmpH <- matrix(0, nrow = nitems, ncol = nfld)
    for (q in 1:maxQ) {
      tmpH <- tmpH + (t(tmp$Z * Uq[, , q]) %*% clsmemb) %*% t(log(BCRM[, , q] + const))
    }

    # Sums over examinees; see the note in row_softmax() for why the row maximum
    # is the only safe reference point here.
    if (estimate_v) {
      tmpH <- sweep(tmpH, 2, log_v, "+")
    }
    fldmemb <- row_softmax(tmpH)

    if (!any(is.null(conf_mat))) {
      fldmemb <- conf_mat
    }
    if (estimate_v) {
      log_v <- log_mean_membership(fldmemb)
    }

    ## Maximization
    oldBCRM <- BCRM
    Ufcq <- array(0, dim = c(nfld, ncls, maxQ))
    for (q in 1:maxQ) {
      Ufcq[, , q] <- (t(fldmemb) %*% t(tmp$Z * Uq[, , q])) %*% clsmemb
    }

    # Apply Dirichlet prior (alpha parameter).
    # rowSums(Ufcq, dims=2) sums over the 3rd dim (categories), replacing
    # apply(Ufcq, c(1,2), sum) at C-level instead of per-cell apply.
    # Clamp the MAP numerator (negative for alpha < 1) and renormalise, as the
    # ordinal M-step does; otherwise the ELBO turns NaN and the EM stops early.
    numer <- pmax(Ufcq + alpha - 1, 1e-10)
    BCRM <- numer / array(rowSums(numer, dims = 2), dim = dim(BCRM))

    # Monitor the evidence lower bound at the current (clsmemb, fldmemb, BCRM),
    # plus the Dirichlet log-prior the M-step maximised (zero when alpha = 1).
    # Each E-step and the M-step is an exact coordinate ascent on this quantity,
    # so it cannot decrease on a healthy iteration. The posterior-weighted
    # per-cell predictive used before 2.2.0 had no such guarantee and, being a
    # classification-type quantity, inflated with the number of blocks.
    # See R/00_VariationalFit.R.
    logP <- log(BCRM + const)
    # The class prior term: -n log C with equal weights (kept in this form so
    # that the stopping rule is unchanged), sum_c n_c log w_c otherwise
    cls_prior_term <- if (estimate_w) {
      sum(sweep(clsmemb, 2, log_w, "*"))
    } else {
      -nobs * log(ncls)
    }
    # The field prior term, in the same way
    fld_prior_term <- if (estimate_v) {
      sum(colSums(fldmemb) * log_v)
    } else {
      -nitems * log(nfld)
    }
    test_log_lik <- sum(Ufcq * logP) +
      membership_entropy(clsmemb) + membership_entropy(fldmemb) +
      cls_prior_term + fld_prior_term +
      (alpha - 1) * sum(logP)

    if (verbose) {
      message(
        sprintf(
          "\n%-80s",
          paste0(
            "iter ", emt, " elbo ", format(test_log_lik, digits = 6)
          )
        ),
        appendLF = FALSE
      )
    }

    if (!is.finite(test_log_lik) || test_log_lik - old_test_log_lik <= 0) {
      # Roll back the memberships together with BCRM
      BCRM <- oldBCRM
      clsmemb <- old_clsmemb
      fldmemb <- old_fldmemb
      log_w <- old_log_w
      log_v <- old_log_v
      if (!is.finite(test_log_lik)) converge <- FALSE
      break
    }
  }

  # Return the class posterior under the final BCRM and field memberships
  # (one more exact E-step, so the ELBO cannot fall; predict() on the same
  # data reproduces it)
  if (is.null(conf_class_mat)) {
    tmpL <- matrix(0, nrow = nobs, ncol = ncls)
    for (q in 1:maxQ) {
      tmpL <- tmpL + (tmp$Z * Uq[, , q]) %*% fldmemb %*% log(BCRM[, , q] + const)
    }
    if (estimate_w) {
      tmpL <- sweep(tmpL, 2, log_w, "+")
    }
    clsmemb <- row_softmax(tmpL)
  }
  w <- if (estimate_w) exp(log_w) else rep(1 / ncls, ncls)
  # Estimated class weights are C - 1 parameters of the test
  n_weight_params <- if (estimate_w) ncls - 1 else 0
  # Estimated field weights are F - 1, on the scale of the items
  n_field_params <- if (estimate_v) nfld - 1 else 0


  # output ----------------------------------------------------------
  cls <- apply(clsmemb, 1, which.max)
  fld <- apply(fldmemb, 1, which.max)
  check_empty_fields(fld, nfld)
  flddist <- map_count(fldmemb)
  clsdist <- map_count(clsmemb)
  StudentRank <- cbind(clsmemb, Estimate = cls)
  rownames(StudentRank) <- tmp$ID
  colnames(StudentRank) <- c(paste("Membership", 1:ncls), "Estimate")


  # model fit -------------------------------------------------------
  # The reported log-likelihood is the evidence lower bound (see the EM loop
  # and R/00_VariationalFit.R); the same helper also returns the
  # respondent-side marginal, the posterior entropies and ICL.
  nparam <- ncls * nfld * (maxQ - 1)
  # Zrep * Uq = Z * Uq[,,q] elementwise; compute via column-major recycling
  # (Uq * as.vector(Z)) which avoids the replicate() allocation.
  ZU <- Uq * as.vector(tmp$Z)
  vb <- vb_fit_block(ZU, clsmemb, fldmemb, log(BCRM + const), nparam,
    log_prior = if (estimate_w) log_w else NULL, n_weight_params = n_weight_params,
    log_prior_field = if (estimate_v) log_v else NULL, n_field_params = n_field_params
  )
  testell <- vb$elbo
  # Exact ICL from the hard assignments (see R/00_ExactICL.R); every block
  # holds a maxQ-category Dirichlet(alpha), as in the estimation.
  icl_ex <- icl_exact(ZU, clsmemb, fldmemb,
    alpha = alpha, ncat = rep(maxQ, nfld),
    log_prior_cls = if (estimate_w) log_w else rep(-log(ncls), ncls),
    log_prior_fld = if (estimate_v) log_v else NULL
  )

  # Null model.
  # colSums(X, dims=1) sums over the 1st dim, replacing apply(X, c(2,3), sum).
  ZU_col_sums <- colSums(ZU, dims = 1)
  NullFRQ <- ZU_col_sums / colSums(tmp$Z)
  ell_N <- sum(ZU_col_sums * log(NullFRQ + const))

  # Fit indices: For nominal data, no meaningful benchmark (saturated) model exists
  # because response patterns are almost always unique with many items and categories.
  # Only information criteria (AIC, BIC, CAIC) are reported.
  # The estimated class weights count as C - 1 further parameters, the
  # estimated field weights as F - 1 on the scale of the items
  k_all <- nparam + n_weight_params
  AIC <- -2 * testell + 2 * (k_all + n_field_params)
  CAIC <- -2 * testell + k_all * (log(nobs) + 1) + n_field_params * (log(nitems) + 1)
  BIC <- -2 * testell + k_all * log(nobs) + n_field_params * log(nitems)

  FitIndices <- structure(
    list(
      model_log_like = testell,
      bench_log_like = NA,
      null_log_like = ell_N,
      model_Chi_sq = NA,
      null_Chi_sq = NA,
      model_df = NA,
      null_df = NA,
      NFI = NA,
      RFI = NA,
      IFI = NA,
      TLI = NA,
      CFI = NA,
      RMSEA = NA,
      AIC = AIC,
      CAIC = CAIC,
      BIC = BIC
    ),
    class = c("exametrika", "ModelFit")
  )

  msg <- "Class"
  # Field x class/rank x category, named as the rated fits name theirs
  dimnames(BCRM) <- list(paste0("Field", 1:nfld), paste0(msg, 1:ncls), paste0("Cat", 1:maxQ))
  ret <- structure(list(
    Q = tmp$Q,
    Z = tmp$Z,
    testlength = nitems,
    msg = msg,
    converge = converge,
    nobs = nobs,
    n_class = ncls,
    n_field = nfld,
    n_cycle = emt,
    LFD = flddist,
    LRD = clsdist,
    LCD = clsdist,
    FRP = BCRM,
    BCRM = BCRM,
    CategoryShift = cat_shift,
    CMD = colSums(clsmemb),
    RMD = colSums(clsmemb),
    FieldMembership = fldmemb,
    ClassMembership = clsmemb,
    mixing = mixing,
    ClassWeight = w,
    # log class weights, read by predict() (see pred_ll_bicl_poly)
    LogPrior = log(w),
    mixing_field = mixing_field,
    FieldWeight = if (estimate_v) exp(log_v) else rep(1 / nfld, nfld),
    FieldEstimated = fld,
    ClassEstimated = cls,
    Students = StudentRank,
    TestFitIndices = FitIndices,
    log_lik = testell, # the evidence lower bound; identical to elbo
    elbo = vb$elbo,
    log_lik_marginal = vb$log_lik_marginal,
    entropy = vb$entropy,
    ICL = vb$ICL,
    BIC_elbo = vb$BIC_elbo,
    ICL_exact = icl_ex$ICL_exact,
    ICL_exact_se = icl_ex$ICL_exact_se,
    ICL_exact_status = icl_ex$ICL_exact_status
  ), class = c("exametrika", "nominalBiclustering"))

  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = msg)
  return(ret)
}
