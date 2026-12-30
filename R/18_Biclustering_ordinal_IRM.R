#' @rdname Biclustering_IRM
#' @param mic Logical; if TRUE, relabels the classes in ascending order of their
#' total expected score, summed over all fields (ordinal IRM only). Default is
#' FALSE. Note that this is a cosmetic reordering of class labels: it makes the
#' Test Reference Profile monotone (WOAC) but does not impose the per-field
#' stochastic order (SOAC), and it leaves the estimates themselves unchanged.
#' IRM classes come from a CRP prior and are exchangeable, so there is no rank
#' axis for an order restriction to act on; use ordinal Ranklustering
#' (\code{Biclustering(method = "R", estimation = "isotonic")}) when a genuine
#' order restriction is wanted.
#' @return
#' For ordinal data, the returned list includes:
#' \describe{
#'  \item{Q}{Response matrix.}
#'  \item{Z}{Missing indicator matrix.}
#'  \item{testlength}{Number of items.}
#'  \item{nobs}{Sample size.}
#'  \item{n_class}{Optimal number of classes.}
#'  \item{n_field}{Optimal number of fields.}
#'  \item{n_cycle}{Number of EM algorithm iterations.}
#'  \item{FRP}{The same array as \code{BCRM}, kept for compatibility.}
#'  \item{BCRM}{Bicluster Category Reference Matrix, a 3D array (nfld x ncls x maxQ)
#'    of category probabilities. Since 2.4.0.}
#'  \item{BBRM}{Bicluster Boundary Reference Matrix, a 3D array
#'    (nfld x ncls x (maxQ + 1)) of upper-cumulative probabilities
#'    \eqn{P(X \ge q)}, of which \code{BCRM} is the difference; boundaries
#'    named by the raw response codes. Since 2.4.0.}
#'  \item{FRPIndex}{Index of FRP includes the item location parameters B and Beta,
#'  the slope parameters A and Alpha, and the monotonicity indices C and Gamma.}
#'  \item{TRP}{Test Reference Profile, computed from the model (since 2.2.0).}
#'  \item{TRP_empirical}{The same profile from the data (mean observed scores
#'    of the class members). Since 2.2.0.}
#'  \item{BFRP}{Bicluster Field Reference Profile (expected scores), a list with
#'  Weighted and Observed components.}
#'  \item{LFD}{Latent Field Distribution.}
#'  \item{LCD, LRD}{Latent Class/Rank Distribution.}
#'  \item{CMD, RMD}{Class/Rank Membership Distribution: column sums of the
#'    membership probabilities.}
#'  \item{mic}{Logical: whether the monotonic increasing constraint was applied.}
#'  \item{BIC_elbo}{\code{-2 * elbo + k * log(nobs)}, a BIC built on the evidence
#'    lower bound (smaller is better). Since 2.3.0.}
#'  \item{FieldMembership}{Field membership probability matrix.}
#'  \item{ClassMembership}{Class membership probability matrix.}
#'  \item{FieldEstimated}{Estimated field assignment for each item.}
#'  \item{ClassEstimated}{Estimated class assignment for each student.}
#'  \item{Students}{Rank Membership Profile matrix with estimated class.}
#'  \item{TestFitIndices}{Overall fit index for the test.}
#'  \item{TestFitIndicesScore}{Fit indices against total-score groups, see
#'    \code{\link{Biclustering}}. Since 2.4.0.}
#'  \item{log_lik}{Evidence lower bound of the model (equal to \code{elbo}).}
#'  \item{elbo}{Evidence lower bound of the observed-data log-likelihood under the
#'    posterior memberships the EM produced. Exact (equal to the observed-data
#'    log-likelihood) for a one-mode model; a lower bound for biclustering, where
#'    the respondent and item posteriors are taken independent. Since 2.2.0.}
#'  \item{log_lik_marginal}{Observed-data log-likelihood of the respondent-side
#'    mixture with the items fixed at their MAP field assignment. Equal to
#'    \code{elbo} for a one-mode model.}
#'  \item{entropy}{Posterior entropy of the memberships (named: \code{class},
#'    and \code{field} for biclustering). \code{elbo} minus this is the expected
#'    complete-data log-likelihood.}
#'  \item{ICL}{Integrated completed likelihood criterion (Biernacki, Celeux and
#'    Govaert, 2000) in its BIC-type approximation, on the same scale as AIC and
#'    BIC (-2 log scale, smaller is better).}
#'  \item{SOACflg}{Logical; TRUE if Strongly Ordinal Alignment Condition is satisfied.}
#'  \item{WOACflg}{Logical; TRUE if Weakly Ordinal Alignment Condition is satisfied.}
#' }
#' @examples
#' \donttest{
#' # Fit an ordinal Biclustering IRM model
#' result <- Biclustering_IRM(J35S500, gamma_c = 1, gamma_f = 1, verbose = TRUE)
#' plot(result, type = "Array")
#' }
#' @export
Biclustering_IRM.ordinal <- function(U,
                                     gamma_c = 1, gamma_f = 1, alpha = 1,
                                     mic = FALSE,
                                     maxiter = 100, stable_limit = 5,
                                     minSize = 20, EM_limit = 20,
                                     seed = 123, verbose = FALSE, ...) {
  warn_unused_dots(list(...), "Biclustering_IRM", allowed = "max_iter")
  maxiter <- resolve_deprecated_max_iter(maxiter, list(...))
  tmp <- U
  # Codes are shifted, not renumbered per item: a field's items share the
  # block probabilities, so category q must mean the same on every item.
  # offset of the raw codes, to name the BBRM boundaries by them
  cat_shift <- category_shift(tmp$Q)
  tmp$Q <- shift_category_codes(tmp$Q)

  nitems <- NCOL(tmp$Q)
  nobs <- NROW(tmp$Q)
  const <- exp(-nitems)
  maxQ <- max(tmp$Q[tmp$Z == 1])
  alpha_vec <- rep(alpha, maxQ)

  if (alpha <= 0) {
    stop("alpha must be positive (alpha > 0)")
  }

  # One-hot encoding of response matrix: Uq[s, j, q] = 1 if student s chose
  # category q on item j. Missing cells (tmp$Z == 0) are left at zero; a raw
  # -1 sentinel written directly as an array index would otherwise corrupt
  # the array via R's negative-index semantics.
  Uq <- array(0, dim = c(nobs, nitems, maxQ))
  valid <- as.vector(tmp$Z) == 1
  Uq[cbind(
    rep(seq_len(nobs), times = nitems)[valid],
    rep(seq_len(nitems), each = nobs)[valid],
    as.vector(tmp$Q)[valid]
  )] <- 1

  # Initialize -------------------------------------------------------------
  if (!is.null(seed)) {
    set.seed(seed)
  }

  ## Initial Class: assign by mean response score (missing cells excluded)
  Q_masked <- tmp$Q
  Q_masked[tmp$Z == 0] <- NA
  means <- apply(Q_masked, 1, mean, na.rm = TRUE)
  unique_vec <- unique(sort(means))
  ncls <- length(unique_vec)
  cls01 <- matrix(0, ncol = ncls, nrow = nobs)
  for (i in 1:nobs) {
    cls01[i, which(unique_vec == means[i])] <- 1
  }
  colnames(cls01) <- paste("Rank", 1:ncls)
  rownames(cls01) <- tmp$ID

  ## Initial Field: one item per field
  nfld <- nitems
  fld01 <- matrix(0, nrow = nitems, ncol = nfld)
  for (i in 1:nitems) {
    fld01[i, i] <- 1
  }

  # Phase 1: Collapsed Gibbs Sampler (shared core) --------------------------
  gibbs <- irm_gibbs_core(
    Uq = Uq, Z = tmp$Z, cls01 = cls01, fld01 = fld01,
    gamma_c = gamma_c, gamma_f = gamma_f, alpha_vec = alpha_vec,
    max_iter = maxiter, stable_limit = stable_limit, verbose = verbose
  )

  cls01 <- gibbs$cls01
  fld01 <- gibbs$fld01
  ncls <- gibbs$ncls
  nfld <- gibbs$nfld

  # Phase 2: Initial BCRM/BBRM estimation ----------------------------------
  U_fcq <- irm_calc_Ufcq(Uq, tmp$Z, cls01, fld01, maxQ)
  BCRM <- sweep(U_fcq, 3, alpha_vec, "+")
  denom <- apply(BCRM, c(1, 2), sum)
  BCRM <- sweep(BCRM, c(1, 2), denom, "/")

  # Bicluster Boundary Reference Matrix (FxCxQ+1)
  BBRM <- array(NA, dim = c(nfld, ncls, maxQ + 1))
  BBRM[, , 1] <- 1
  BBRM[, , maxQ + 1] <- 0
  for (q in maxQ:2) {
    BBRM[, , q] <- BCRM[, , q] + BBRM[, , q + 1]
  }

  # Phase 3: EM refinement with ordering + small-class adjustment -----------
  bic <- irm_bic_calc(Uq, tmp$Z, fld01, cls01, BCRM, maxQ, const)
  n_cycle <- 0

  ConstFLG <- TRUE
  while (ConstFLG) {
    EMt <- 1
    EMrepFLG <- TRUE
    bestfit <- 10^10

    while (EMrepFLG) {
      # E-step
      V_scq <- array(0, dim = c(nobs, ncls, maxQ))
      for (q in 1:maxQ) {
        V_scq[, , q] <- (Uq[, , q] %*% fld01) %*% log(BCRM[, , q])
      }
      log_S <- apply(V_scq, c(1, 2), sum)
      prob_S <- matrix(0, nrow = nobs, ncol = ncls)
      for (i in seq_len(nobs)) {
        prob_S[i, ] <- irm_log_to_prob(log_S[i, ])
      }
      cls <- apply(prob_S, 1, which.max)
      cls01 <- matrix(0, ncol = ncls, nrow = nobs)
      for (i in 1:nobs) {
        cls01[i, cls[i]] <- 1
      }
      U_fcq <- irm_calc_Ufcq(Uq, tmp$Z, cls01, fld01, maxQ)

      # M-step: cumulative normalization (ordinal)
      Ufcq_prior <- U_fcq + alpha - 1
      Ufcq_prior <- pmax(Ufcq_prior, 1e-10)
      cUfcq <- array(0, dim = c(nfld, ncls, maxQ))
      for (f in seq_len(nfld)) {
        for (cc in seq_len(ncls)) {
          cUfcq[f, cc, ] <- rev(cumsum(rev(Ufcq_prior[f, cc, ])))
        }
      }

      for (q in 1:maxQ) {
        BBRM[, , q] <- cUfcq[, , q] / cUfcq[, , 1]
      }

      # Forced ordering (monotonicity constraint)
      if (mic) {
        overall_order <- array(0, dim = ncls)
        for (i in 1:ncls) {
          total_expected <- 0
          for (j in 1:nfld) {
            field_expected <- sum(BBRM[j, i, 1:maxQ])
            total_expected <- total_expected + field_expected
          }
          overall_order[i] <- total_expected
        }
        overall_order <- order(overall_order)
        # relabel the memberships with the profiles, or the BIC below compares
        # old labels against reordered profiles (2.2.0)
        BBRM <- BBRM[, overall_order, , drop = FALSE]
        cls01 <- cls01[, overall_order, drop = FALSE]
      }
      for (q in 1:maxQ) {
        BCRM[, , q] <- BBRM[, , q] - BBRM[, , q + 1]
      }

      # Model fit
      bic <- irm_bic_calc(Uq, tmp$Z, fld01, cls01, BCRM, maxQ, const)

      # Converge check
      if (bic < bestfit) {
        EMt <- EMt + 1
        bestfit <- bic
      } else {
        EMrepFLG <- FALSE
      }

      if (EMt >= EM_limit) {
        EMrepFLG <- FALSE
      }
    }

    n_cycle <- n_cycle + EMt

    # Small-class adjustment
    AdjustFLG <- FALSE
    Nc <- colSums(cls01)
    NcTable <- matrix(Nc)
    minclass <- NcTable[order(NcTable[, 1]), ]
    if (minclass[1] < minSize && ncls <= 1) {
      warning("Every class is smaller than minSize (", minSize, ") and only one class is left; returning the current solution.")
    } else if (minclass[1] < minSize) {
      AdjustFLG <- TRUE
      if (verbose) {
        message(
          sprintf(
            "Adjusting classes: BIC=%.1f ncls=%d (min size < %d)",
            bic, ncls, minSize
          )
        )
      }
      ncls <- ncls - 1
      del_class <- which.min(NcTable)
      BCRM <- BCRM[, -del_class, , drop = FALSE]
      # Rebuild BBRM from BCRM
      BBRM <- array(NA, dim = c(nfld, ncls, maxQ + 1))
      BBRM[, , 1] <- 1
      BBRM[, , maxQ + 1] <- 0
      for (q in maxQ:2) {
        BBRM[, , q] <- BCRM[, , q] + BBRM[, , q + 1]
      }
      cls01 <- cls01[, -del_class, drop = FALSE]
    }

    if (!AdjustFLG) {
      ConstFLG <- FALSE
    }
  }

  # Output -----------------------------------------------------------------

  ## Class membership
  V_scq <- array(0, dim = c(nobs, ncls, maxQ))
  for (q in 1:maxQ) {
    V_scq[, , q] <- (Uq[, , q] %*% fld01) %*% log(BCRM[, , q])
  }
  log_S <- apply(V_scq, c(1, 2), sum)
  clsmemb <- matrix(0, nrow = nobs, ncol = ncls)
  for (i in seq_len(nobs)) {
    clsmemb[i, ] <- irm_log_to_prob(log_S[i, ])
  }
  cls <- apply(clsmemb, 1, which.max)
  cls01 <- matrix(0, ncol = ncls, nrow = nobs)
  for (i in 1:nobs) {
    cls01[i, cls[i]] <- 1
  }

  ## Field membership
  V_jfq <- array(0, dim = c(nitems, nfld, maxQ))
  for (q in 1:maxQ) {
    V_jfq[, , q] <- (t(Uq[, , q]) %*% cls01) %*% log(t(BCRM[, , q]))
  }
  log_J <- apply(V_jfq, c(1, 2), sum)
  fldmemb <- matrix(0, nrow = nitems, ncol = nfld)
  for (i in seq_len(nitems)) {
    fldmemb[i, ] <- irm_log_to_prob(log_J[i, ])
  }
  fld <- apply(fldmemb, 1, which.max)
  check_empty_fields(fld, nfld)
  fld01 <- matrix(0, ncol = nfld, nrow = nitems)
  for (i in 1:nitems) {
    fld01[i, fld[i]] <- 1
  }

  flddist <- map_count(fldmemb)
  clsdist <- map_count(clsmemb)
  StudentRank <- cbind(clsmemb, Estimate = cls)
  rownames(StudentRank) <- tmp$ID
  colnames(StudentRank) <- c(paste("Membership", 1:ncls), "Estimate")

  ## Expected score
  BFRP1 <- BFRP2 <- matrix(0, nrow = nfld, ncol = ncls)
  weights <- matrix(0, nrow = nfld, ncol = ncls)

  for (q in 1:maxQ) {
    contrib <- (t(fldmemb) %*% t(tmp$Z * Uq[, , q]) %*% clsmemb) * (BCRM[, , q])
    BFRP1 <- BFRP1 + q * contrib
    weights <- weights + contrib
  }
  BFRP1 <- BFRP1 / weights

  for (i in 1:ncls) {
    for (j in 1:nfld) {
      zz <- tmp$Z[cls == i, fld == j]
      BFRP2[j, i] <- if (sum(zz) > 0) sum(zz * tmp$Q[cls == i, fld == j]) / sum(zz) else NA_real_
    }
  }


  ## FRPIndex: normalized expected score -> IRPindex
  model_esp <- matrix(0, nrow = nfld, ncol = ncls)
  for (f in 1:nfld) {
    for (cc in 1:ncls) {
      model_esp[f, cc] <- sum((1:maxQ) * BCRM[f, cc, ])
    }
  }
  norm_frp <- (model_esp - 1) / (maxQ - 1)
  FRPIndex <- IRPindex(norm_frp)
  # The isotonic step stops at a feasibility tolerance of 1e-6 on the
  # cumulative probabilities, so allow that much in the alignment checks
  FRPmic <- sum(FRPIndex$C < -1e-6)
  # TRP from the model, as in the binary and rated fits: the expected test
  # score of each class/rank, sum over fields of (field size x field expected
  # score). Monotone FRPs give a monotone TRP, so SOAC and WOAC judge the
  # estimates and not the sampling noise in the data.
  TRP <- colSums(model_esp * flddist)
  # The same profile from the data: mean observed score of the class members on
  # each field, summed over fields (NA where a class has no member)
  TRP_empirical <- colSums(BFRP2 * flddist)
  TRPlag <- TRP[2:ncls]
  TRPmic <- sum(TRPlag[1:(ncls - 1)] - TRP[1:(ncls - 1)] < -1e-6 * nitems * (maxQ - 1), na.rm = TRUE)

  SOACflg <- WOACflg <- FALSE
  if (TRPmic == 0) {
    WOACflg <- TRUE
    if (FRPmic == 0) {
      SOACflg <- TRUE
    }
  }
  if (verbose) {
    if (SOACflg && WOACflg) {
      message("Strongly ordinal alignment condition was satisfied.")
    }
    if (!SOACflg && WOACflg) {
      message("Weakly ordinal alignment condition was satisfied.")
    }
  }

  # Model fit ---------------------------------------------------------------
  # Evidence lower bound at the final memberships, as in Biclustering.ordinal();
  # see R/00_VariationalFit.R.
  nparam <- ncls * nfld * (maxQ - 1)
  vb <- vb_fit_block(
    Uq * as.vector(tmp$Z), clsmemb, fldmemb,
    log(pmax(BCRM, 0) + const), nparam
  )
  testell <- vb$elbo

  # Full model
  ptn <- apply(tmp$Q, 1, function(x) paste(x, collapse = ""))
  benchG <- as.numeric(as.factor(ptn))
  fullG <- length(unique(benchG))
  benchmemb <- matrix(0, nrow = nobs, ncol = fullG)
  for (i in 1:nobs) {
    benchmemb[i, benchG[i]] <- 1
  }

  BenchFRQ <- array(NA, dim = c(nitems, fullG, maxQ))
  Bfcq <- array(0, dim = c(nitems, fullG, maxQ))
  for (q in 1:maxQ) {
    Bfcq[, , q] <- (t(tmp$Z * Uq[, , q])) %*% benchmemb
  }

  BenchFRQ <- Bfcq / array(apply(Bfcq, c(1, 2), sum), dim = dim(BenchFRQ))
  BenchFRQ[is.nan(BenchFRQ)] <- const

  ell_B <- 0
  for (q in 1:maxQ) {
    ell_B <- ell_B + sum(t(tmp$Z * Uq[, , q]) %*% benchmemb * log(BenchFRQ[, , q] + const))
  }
  # (categories - 1) free probabilities per item and group (2.4.0)
  n_free <- n_free_categories(tmp$Q, tmp$Z)
  bench_nparam <- n_free * fullG

  # Null model
  Zrep <- replicate(maxQ, tmp$Z)
  NullFRQ <- apply(Zrep * Uq, c(2, 3), sum) / apply(tmp$Z, 2, sum)
  ell_N <- sum(apply(Zrep * Uq, c(2, 3), sum) * log(NullFRQ + const))
  null_nparam <- n_free

  df_B <- bench_nparam - null_nparam
  chi_B <- 2 * (ell_B - ell_N)
  chi_A <- 2 * (ell_B - testell)
  df_A <- bench_nparam - nparam
  FitIndices <- structure(
    c(list(
      model_log_like = testell,
      bench_log_like = ell_B,
      null_log_like = ell_N,
      model_Chi_sq = chi_A,
      null_Chi_sq = chi_B,
      model_df = df_A,
      null_df = df_B
    ), calcFitIndices(chi_A, chi_B, df_A, df_B, nobs)),
    class = c("exametrika", "ModelFit")
  )
  FitIndices <- blank_unusable_fit(FitIndices)
  ScoreFit <- score_group_fit(tmp$Q, tmp$Z, vb$expected_log_lik, nparam)

  # Return ------------------------------------------------------------------
  msg <- "Rank"
  # Field x class/rank x category, named as the rated fits name theirs
  dimnames(BCRM) <- list(paste0("Field", 1:nfld), paste0(msg, 1:ncls), paste0("Cat", 1:maxQ))
  # Bicluster Boundary Reference Matrix, P(X >= q), from the final BCRM;
  # boundaries named by the raw codes as in the ordinal Biclustering
  BBRM_out <- array(0, dim = c(nfld, ncls, maxQ + 1))
  for (q in maxQ:1) {
    BBRM_out[, , q] <- BCRM[, , q] + BBRM_out[, , q + 1]
  }
  BBRM_out[, , 1] <- 1
  dimnames(BBRM_out) <- list(
    paste0("Field", 1:nfld), paste0(msg, 1:ncls),
    paste0(">=", seq_len(maxQ + 1) - cat_shift)
  )
  ret <- structure(list(
    Q = tmp$Q,
    Z = tmp$Z,
    testlength = nitems,
    msg = msg,
    mic = mic,
    nobs = nobs,
    n_class = ncls,
    n_field = nfld,
    n_cycle = n_cycle,
    LFD = flddist,
    LRD = clsdist,
    LCD = clsdist,
    FRP = BCRM,
    BCRM = BCRM,
    BBRM = BBRM_out,
    FRPIndex = FRPIndex,
    TRP = TRP,
    TRP_empirical = TRP_empirical,
    CMD = colSums(clsmemb),
    RMD = colSums(clsmemb),
    FieldMembership = fldmemb,
    ClassMembership = clsmemb,
    FieldEstimated = fld,
    ClassEstimated = cls,
    Students = StudentRank,
    BFRP = list(Weighted = BFRP1, Observed = BFRP2),
    TestFitIndices = FitIndices,
    TestFitIndicesScore = ScoreFit,
    log_lik = testell, # the evidence lower bound; identical to elbo
    elbo = vb$elbo,
    log_lik_marginal = vb$log_lik_marginal,
    entropy = vb$entropy,
    ICL = vb$ICL,
    BIC_elbo = vb$BIC_elbo,
    SOACflg = SOACflg,
    WOACflg = WOACflg
  ), class = c("exametrika", "ordinalBiclustering"))

  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = msg)
  return(ret)
}
