#' @rdname Biclustering
#' @param ncls Number of latent classes/ranks to identify (between 2 and 20).
#' @param nfld Number of latent fields (item clusters) to identify.
#' @param Z Missing indicator matrix of type matrix or data.frame. Values of 1 indicate
#' observed responses, while 0 indicates missing data.
#' @param w Item weight vector specifying the relative importance of each item.
#' @param na Values to be treated as missing values.
#' @param method Analysis method to use (character string):
#'   * "B" or "Biclustering": Standard biclustering (default)
#'   * "R" or "Ranklustering": Ranklustering with ordered class structure
#' @param conf Confirmatory parameter for pre-specified field assignments. Can be either:
#'   * A vector with items and corresponding fields in sequence
#'   * A field membership profile matrix (items x fields) with 0/1 values
#'   * NULL (default) for exploratory analysis where field memberships are estimated
#' @param mic Logical; if TRUE, forces Field Reference Profiles to be monotonically
#' increasing. Default is FALSE.
#' @param maxiter Maximum number of EM algorithm iterations. Default is 1000.
#' @param verbose Logical; if TRUE, displays progress during estimation. Default is FALSE.
#' @param alpha Dirichlet distribution concentration parameter for prior density of field reference probabilities. Default is 1.
#' @param init Starting values of the EM (character string), for binary and
#'   ordinal data. The EM is deterministic but converges to a local optimum,
#'   so the start matters:
#'   * "auto" (default): run several starts and keep the fit with the largest
#'     ELBO. For ordinal data these are "quantile", "ward" and `nstart`
#'     random starts; for binary data also "legacy" and "dual" (since 2.4.0)
#'   * "quantile": classes from equal-count bins of the respondent score
#'   * "ward": classes from Ward clustering of the respondent score (does not
#'     assume equal class sizes)
#'   * "dual": binary data only. Fields from dual scaling of the
#'     correct/incorrect indicator matrix: the items are grouped by k-means on
#'     the coordinates of their correct and incorrect columns in the first two
#'     dimensions, which separates fields that differ in where along the
#'     score they rise as well as in their difficulty. Classes as in
#'     "quantile". Not used with `conf`
#'   * "legacy": the start used before the starts above existed (ordinal: up
#'     to 2.2.0, fields by item median and a common class ladder; binary: up
#'     to 2.3.1, equal blocks of items in order of the correct response rate
#'     and a common ladder of probabilities); reproduces earlier results
#'
#'   In "quantile" and "ward" the fields start from a Ward clustering of the
#'   items' class-mean profiles; with `conf` the fields are the given ones, and
#'   with `conf_class` the classes are the given ones (a single data-based
#'   start). No single start of "auto" reaches the largest ELBO on every data
#'   set, which is why all of them are run.
#' @param nstart Number of random starts added to `init = "auto"` (ignored for
#'   the other `init` values and with `conf_class`). The classes of a random
#'   start are random; its fields are `conf` if given, and otherwise those of
#'   the "quantile" start for half of the starts and random for the other
#'   half. Every random start is first run for 100 EM cycles (at most
#'   `maxiter`) and only the best 3 by ELBO are run to convergence. Set 0 for
#'   the data-based starts only. With many classes (say `ncls` of 7 or more)
#'   the default often stops short of the largest ELBO, so raise it (e.g. 50
#'   or 100) for such fits and for other data with many local optima; this
#'   costs time roughly in proportion.
#' @param seed Seed of the random starts (and of the k-means of "dual"). The
#'   random number stream of the session is left untouched, so the fit is
#'   reproducible.
#' @param ... Additional arguments passed to specific methods.
#' @export
Biclustering.ordinal <- function(U,
                                 ncls = 2, nfld = 2,
                                 method = "B",
                                 estimation = "isotonic",
                                 conf = NULL,
                                 conf_class = NULL,
                                 mic = FALSE,
                                 maxiter = 1000,
                                 verbose = FALSE,
                                 alpha = 1,
                                 init = c("auto", "quantile", "ward", "legacy"),
                                 nstart = 10,
                                 seed = 1,
                                 mixing = c("equal", "estimate"),
                                 mixing_field = c("equal", "estimate"),
                                 ...) {
  warn_unused_dots(list(...), "Biclustering")
  mixing <- match.arg(mixing)
  estimate_w <- mixing == "estimate"
  mixing_field <- match.arg(mixing_field)
  estimate_v <- mixing_field == "estimate"
  tmp <- U
  # Codes are shifted, not renumbered per item: a field's items share the
  # block probabilities, so category q must mean the same on every item.
  cat_shift <- category_shift(tmp$Q)
  tmp$Q <- shift_category_codes(tmp$Q)
  nobs <- NROW(tmp$Q)
  nitems <- NCOL(tmp$Q)
  const <- exp(-nitems)
  maxemt <- maxiter
  # ncat <- as.vector(tmp$categories)
  maxQ <- max(tmp$Q[tmp$Z == 1])
  # if (length(unique(ncat)) > 1) {
  #   stop("Error: Variables have different numbers of categories. Nominal data processing requires the same number of categories for all variables.")
  # }

  if (method == "B" || method == "Biclustering") {
    if (verbose) {
      message("Biclustering is chosen.")
    }
    model <- 1
  } else if (method == "R" || method == "Ranklustering") {
    if (verbose) {
      message("Ranklustering is chosen.")
    }
    model <- 2
  } else {
    stop("The method must be selected as either Biclustering or Ranklustering.")
  }

  estimation <- match.arg(estimation, c("isotonic", "GTM"))
  # The isotonic (stochastic-order) restriction is meaningful only for the
  # ordered-rank model (Ranklustering); plain Biclustering classes are
  # unordered, so the estimation argument is ignored there.
  use_isotonic <- (model == 2) && (estimation == "isotonic")
  init <- match.arg(init)

  if (alpha <= 0) {
    stop("alpha must be positive (alpha > 0)")
  }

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

  ## Legacy start (init = "legacy")
  fld0 <- pmin(ceiling(1:nitems / (nitems / nfld)), nfld)
  med_order <- order(apply(tmp$Q, 2, median), decreasing = TRUE)
  fld <- fld0[match(1:nitems, med_order)]
  fldmemb <- matrix(0, nrow = nitems, ncol = nfld)
  for (i in 1:nitems) {
    fldmemb[i, fld[i]] <- 1
  }
  ## Confirmatory Biclustering
  if (!any(is.null(conf_mat))) {
    fldmemb <- conf_mat
  }

  # Bicluster Category Reference Matrix(FxCxQ)
  BCRM <- array(NA, dim = c(nfld, ncls, maxQ))
  for (i in 1:nfld) {
    for (j in 1:ncls) {
      class_effect <- j / ncls
      field_effect <- (nfld - i + 1) / nfld
      BCRM[i, j, ] <- init_field_membership_probs(maxQ, class_effect, field_effect)
    }
  }

  # Bicluster Boundary Reference Matrix(FxCxQ+1)
  BBRM <- array(NA, dim = c(nfld, ncls, maxQ + 1))
  BBRM[, , 1] <- 1
  BBRM[, , maxQ + 1] <- 0
  for (q in maxQ:2) {
    BBRM[, , q] <- BCRM[, , q] + BBRM[, , q + 1]
  }

  # One-hot encode tmp$Q into Uq[i, j, tmp$Q[i,j]] = 1 using matrix indexing.
  # Replaces a nobs*nitems R-level double loop with a single C-level write
  # into the flat backing storage of the 3-D array.
  # Missing entries (tmp$Z == 0, flagged as tmp$Q == -1 by dataFormat) are
  # left at zero; every downstream use of Uq is masked by tmp$Z so the
  # missing-cell values are never read.
  Uq <- array(0, dim = c(nobs, nitems, maxQ))
  valid <- as.vector(tmp$Z) == 1
  Uq[cbind(
    rep(seq_len(nobs), times = nitems)[valid],
    rep(seq_len(nitems), each = nobs)[valid],
    as.vector(tmp$Q)[valid]
  )] <- 1

  # Precompute Z * Uq[,,q] once; neither Z nor Uq changes after this point.
  # Uq is stored column-major with dim1 (nobs) varying fastest, so multiplying
  # by as.vector(Z) recycles Z across the maxQ slices, giving ZU[i,j,q] =
  # Z[i,j] * Uq[i,j,q]. This replaces repeated elementwise products inside
  # the EM loop and the post-EM fit blocks.
  ZU <- Uq * as.vector(tmp$Z)

  if (model != 2) {
    Fil <- diag(rep(1, ncls))
  } else {
    Fil <- create_filter_matrix(ncls)
  }
  # The GTM filter feeds the M-step a smoothed membership; the bound monitored
  # below is evaluated at the posterior itself, so those counts are recomputed.
  use_smoothing <- (model == 2) && !use_isotonic && is.null(conf_class_mat)

  # The EM from one set of starting values (field membership and block
  # probabilities); run once per start requested by `init`.
  # Class weights: 1/C (Shojima, 2022), or estimated in the M-step as the mean
  # class membership (mixing = "estimate", 2.3.0), as in the binary
  # Biclustering. Field weights: 1/F, or the mean field membership
  # (mixing_field = "estimate", 2.4.0). With equal weights none of the lines
  # below that touch log_w or log_v runs, so the fit is unchanged to the bit.
  run_em <- function(fldmemb, BCRM, BBRM, maxit = maxemt, quiet = FALSE,
                     log_w = rep(-log(ncls), ncls),
                     log_v = rep(-log(nfld), nfld)) {
    # Free boundary levels of each field and whether its M-step converged
    # (isotonic only); they belong to BBRM and are rolled back with it
    iso_free <- rep(NA_real_, nfld)
    iso_ok <- rep(TRUE, nfld)
    # -Inf, not -1/const = -exp(J): the old sentinel sits above the real
    # log-likelihood on short tests with many respondents, which ended the
    # loop after one cycle while reporting convergence. The first pass skips
    # the comparison instead (emt == 0).
    test_log_lik <- -Inf
    old_test_log_lik <- -Inf
    emt <- 0
    # Initialize smoothed_memb so that it is defined even when the EM loop
    # exits before reaching the smoothing step (e.g. immediate convergence).
    smoothed_memb <- matrix(0, nrow = nobs, ncol = ncls)
    clsmemb <- matrix(1 / ncls, nrow = nobs, ncol = ncls)
    # iteration start ---------------------------------------------------------
    converge <- TRUE
    FLG <- TRUE
    while (FLG) {
      if (emt > 0 && (!is.finite(test_log_lik) ||
        test_log_lik - old_test_log_lik < 1e-8 * abs(old_test_log_lik))) {
        if (!is.finite(test_log_lik)) converge <- FALSE
        FLG <- FALSE
        break
      }
      if (emt >= maxit) {
        converge <- FALSE
        FLG <- FALSE
        if (!quiet) {
          message("\nReached the maximum number of iterations.")
          message("Warning: Algorithm may not have converged. Interpret results with caution.")
        }
        break
      }

      emt <- emt + 1
      old_test_log_lik <- test_log_lik
      old_clsmemb <- clsmemb
      old_fldmemb <- fldmemb
      old_smoothed <- smoothed_memb
      old_log_w <- log_w
      old_log_v <- log_v

      # Precompute log(BBRM[,,q] - BBRM[,,q+1] + const) once per EM iteration.
      # Both E-steps (class and field) use the same values across all q; the old
      # code recomputed this 2*maxQ times per iteration. Using drop=FALSE on
      # array slicing keeps the 3D shape even when nfld == 1.
      #
      # The difference of two upper-cumulative probabilities is a category
      # probability, so it cannot be negative -- except by rounding. The
      # order-restricted M-step pools adjacent categories, which makes exact ties
      # common (11 of 30 differences on a 72-item fit), and a tie computed as a
      # subtraction lands anywhere within a few ulp of zero. `const` cannot absorb
      # that: it is exp(-nitems), which falls below double precision noise once the
      # test passes about 37 items (exp(-72) is 5e-32 against errors of 1e-14), so
      # log() of a negative difference returned NaN, the NaN reached the field
      # posterior, and every item came back unassigned. Clamping at zero repairs
      # only the rounding; a difference that is genuinely zero still becomes
      # log(const), exactly as before, and every value that was already positive is
      # unchanged to the bit.
      log_delta <- log(pmax(
        BBRM[, , seq_len(maxQ), drop = FALSE] -
          BBRM[, , seq_len(maxQ) + 1, drop = FALSE],
        0
      ) + const)

      ## Msc <- Pi, Mjf
      tmpL <- matrix(0, nrow = nobs, ncol = ncls)
      for (q in 1:maxQ) {
        log_probs <- matrix(log_delta[, , q], nrow = nfld, ncol = ncls)
        tmpL <- tmpL + ZU[, , q] %*% fldmemb %*% log_probs
      }
      if (estimate_w) {
        tmpL <- sweep(tmpL, 2, log_w, "+")
      }
      clsmemb <- row_softmax(tmpL)

      if (estimate_w) {
        # Weight update from the new class posterior (with conf_class, from
        # the given classes). Floored at const so that log(w) stays finite.
        w_new <- pmax(colMeans(if (is.null(conf_class_mat)) clsmemb else conf_class_mat), const)
        log_w <- log(w_new / sum(w_new))
      }

      if (!is.null(conf_class_mat)) {
        clsmemb <- conf_class_mat
        smoothed_memb <- clsmemb
      } else if (use_isotonic) {
        # No filter smoothing; the rank ordering is imposed in the M-step by the
        # per-field stochastic-order MAP.
        smoothed_memb <- clsmemb
      } else {
        # For Ranklustering
        smoothed_memb <- clsmemb %*% Fil
      }

      ## Mjf <- Pi, Msc
      # Use the (filter-)smoothed class membership, matching Biclustering.binary
      # and LRA.ordinal. For plain Biclustering (model 1) Fil is the identity so
      # smoothed_memb == clsmemb; for Ranklustering (model 2) this applies the GTM
      # neighbour smoothing that induces the rank ordering.
      tmpH <- matrix(0, nrow = nitems, ncol = nfld)
      for (q in 1:maxQ) {
        log_probs <- matrix(log_delta[, , q], nrow = nfld, ncol = ncls)
        tmpH <- tmpH + (t(ZU[, , q]) %*% smoothed_memb) %*% t(log_probs)
      }

      # The field posterior sums over examinees, so its rows spread far wider than
      # the class posterior's (which sums over items). This is where the old
      # min-subtraction bit first: from about 700 examinees the exponents passed
      # the clip and adjacent fields merged.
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
      # BBRM is saved alongside BCRM: the rollback below must restore both.
      # nparam is counted from BBRM while test_log_lik comes from BCRM, so
      # restoring only BCRM leaves the two one iteration apart.
      oldBCRM <- BCRM
      oldBBRM <- BBRM
      old_iso_free <- iso_free
      old_iso_ok <- iso_ok
      Ufcq <- array(0, dim = c(nfld, ncls, maxQ))
      cUfcq <- array(0, dim = c(nfld, ncls, maxQ))
      for (q in 1:maxQ) {
        Ufcq[, , q] <- (t(fldmemb) %*% t(ZU[, , q])) %*% smoothed_memb
      }
      # Apply Dirichlet prior (alpha parameter)
      Ufcq_prior <- Ufcq + alpha - 1
      Ufcq_prior <- pmax(Ufcq_prior, 1e-10)

      if (use_isotonic) {
        # Order-restricted MAP per field: the stochastic-order-restricted
        # multinomial MAP across ranks, imposing that each field's
        # upper-cumulative (boundary) probabilities are monotone non-decreasing
        # across ranks at every threshold. The MAP is reduced to an MLE by
        # treating counts plus Dirichlet pseudocounts (U + alpha - 1) as data,
        # and that MLE is solved by iso_fit() in
        # R/00_isotonic_CORE.R (El Barmi & Dykstra 1994, who treat the MLE only
        # under general convex constraints). This replaces
        # the independent per-cell boundary MLE plus the crude `mic` relabelling.
        for (f in 1:nfld) {
          Mcount <- matrix(Ufcq_prior[f, , ], nrow = ncls, ncol = maxQ)
          # The settings live in iso_control(). BBRM takes the boundary
          # probabilities as solved, so pooled ranks stay equal to the last bit.
          fit_f <- iso_fit(Mcount)
          BCRM[f, , ] <- fit_f$P
          BBRM[f, , 1] <- 1
          BBRM[f, , 2:maxQ] <- fit_f$S
          iso_free[f] <- fit_f$n_free
          iso_ok[f] <- fit_f$converged
          BBRM[f, , maxQ + 1] <- 0
        }
      } else {
        # Reverse cumulative sum along the 3rd axis:
        # cUfcq[, , q] = sum over k >= q of Ufcq_prior[, , k].
        # Equivalent to aperm(apply(., c(1,2), function(x) rev(cumsum(rev(x)))), c(2,3,1))
        # but vectorized: O(maxQ) array additions instead of nfld*ncls R-level calls.
        cUfcq <- Ufcq_prior
        for (q in rev(seq_len(maxQ - 1))) {
          cUfcq[, , q] <- cUfcq[, , q] + cUfcq[, , q + 1]
        }

        for (q in 1:maxQ) {
          BBRM[, , q] <- cUfcq[, , q] / cUfcq[, , 1]
        }

        ## Forced Ordering. The same permutation is applied to the memberships so
        ## that column c of the reference array and column c of the membership
        ## keep describing the same respondents (before 2.2.0 only the profiles
        ## moved). With conf_class the classes are fixed, so nothing is reordered.
        if (mic && is.null(conf_class_mat)) {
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
          BBRM <- BBRM[, overall_order, , drop = FALSE]
          clsmemb <- clsmemb[, overall_order, drop = FALSE]
          smoothed_memb <- smoothed_memb[, overall_order, drop = FALSE]
          log_w <- log_w[overall_order]
        }
        for (q in 1:maxQ) {
          BCRM[, , q] <- BBRM[, , q] - BBRM[, , q + 1]
        }
      }

      # Monitor the evidence lower bound at the current (clsmemb, fldmemb, BCRM),
      # plus the Dirichlet log-prior the M-step maximised (zero when alpha = 1).
      # For plain Biclustering and for the isotonic Ranklustering every step is an
      # exact coordinate ascent on this quantity, so it cannot decrease on a
      # healthy iteration; the GTM filter and `mic` are not ascent steps, and
      # there the rule below is a stopping rule only. The posterior-weighted
      # per-cell predictive used before 2.2.0 had no such guarantee and, being a
      # classification-type quantity, inflated with the number of blocks.
      # See R/00_VariationalFit.R.
      logP <- log(pmax(BCRM, 0) + const)
      if (use_smoothing) {
        Ufcq_post <- array(0, dim = c(nfld, ncls, maxQ))
        for (q in 1:maxQ) {
          Ufcq_post[, , q] <- (t(fldmemb) %*% t(ZU[, , q])) %*% clsmemb
        }
      } else {
        Ufcq_post <- Ufcq
      }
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
      test_log_lik <- sum(Ufcq_post * logP) +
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
        # Roll back the memberships together with the profiles
        BCRM <- oldBCRM
        BBRM <- oldBBRM
        iso_free <- old_iso_free
        iso_ok <- old_iso_ok
        clsmemb <- old_clsmemb
        fldmemb <- old_fldmemb
        smoothed_memb <- old_smoothed
        log_w <- old_log_w
        log_v <- old_log_v
        if (!is.finite(test_log_lik)) converge <- FALSE
        break
      }
    }
    # Return the class posterior under the final profiles and field
    # memberships (the last E-step used the previous cycle's values)
    if (is.null(conf_class_mat)) {
      log_delta <- log(pmax(
        BBRM[, , seq_len(maxQ), drop = FALSE] -
          BBRM[, , seq_len(maxQ) + 1, drop = FALSE],
        0
      ) + const)
      tmpL <- matrix(0, nrow = nobs, ncol = ncls)
      for (q in 1:maxQ) {
        tmpL <- tmpL + ZU[, , q] %*% fldmemb %*% matrix(log_delta[, , q], nrow = nfld, ncol = ncls)
      }
      if (estimate_w) {
        tmpL <- sweep(tmpL, 2, log_w, "+")
      }
      clsmemb <- row_softmax(tmpL)
      smoothed_memb <- if (use_isotonic) clsmemb else clsmemb %*% Fil
    }
    return(list(
      clsmemb = clsmemb, fldmemb = fldmemb, smoothed_memb = smoothed_memb,
      BCRM = BCRM, BBRM = BBRM, emt = emt, converge = converge, log_w = log_w,
      log_v = log_v,
      iso_free = iso_free, iso_ok = iso_ok
    ))
  }

  if (init == "legacy") {
    starts <- list(legacy = list(fldmemb = fldmemb, BCRM = BCRM, BBRM = BBRM))
  } else {
    starts <- bicl_init_starts(
      tmp$Q, tmp$Z, ncls, nfld, maxQ, init, conf_mat, conf_class_mat
    )
  }
  if (init == "auto" && nstart > 0 && is.null(conf_class_mat)) {
    starts <- c(starts, bicl_init_random_starts(
      tmp$Q, tmp$Z, ncls, nfld, maxQ, nstart, seed, conf_mat
    ))
  }
  fit_elbo <- function(f) {
    e <- vb_fit_block(ZU, f$clsmemb, f$fldmemb, log(pmax(f$BCRM, 0) + const), 0,
      log_prior = if (estimate_w) f$log_w else NULL,
      log_prior_field = if (estimate_v) f$log_v else NULL
    )$elbo
    return(if (is.finite(e)) e else -Inf)
  }
  # The data-based starts always run to convergence, so adding random starts
  # can only raise the ELBO. The random starts are screened: each runs for a
  # few cycles and only the best few continue; the dropped ones report NA in
  # init_elbo.
  short_iter <- getOption("exametrika.bicl_short_iter", 100L)
  nkeep <- getOption("exametrika.bicl_nkeep", 3L)
  is_random <- startsWith(names(starts), "random")
  init_elbo <- stats::setNames(rep(NA_real_, length(starts)), names(starts))
  fits <- vector("list", length(starts))
  for (i in which(!is_random)) {
    fits[[i]] <- run_em(starts[[i]]$fldmemb, starts[[i]]$BCRM, starts[[i]]$BBRM)
  }
  if (any(is_random)) {
    ri <- which(is_random)
    short <- lapply(starts[ri], function(s) {
      return(run_em(s$fldmemb, s$BCRM, s$BBRM, maxit = short_iter, quiet = TRUE))
    })
    top <- order(-vapply(short, fit_elbo, numeric(1)))[seq_len(min(nkeep, length(ri)))]
    for (k in top) {
      f <- short[[k]]
      g <- run_em(f$fldmemb, f$BCRM, f$BBRM, maxit = max(maxemt - f$emt, 1), log_w = f$log_w, log_v = f$log_v)
      g$emt <- g$emt + f$emt
      fits[[ri[k]]] <- g
    }
  }
  keep <- which(!vapply(fits, is.null, logical(1)))
  init_elbo[keep] <- vapply(fits[keep], fit_elbo, numeric(1))
  # Keep the start with the largest ELBO (ties to the first listed)
  best <- fits[[which.max(init_elbo)]]
  clsmemb <- best$clsmemb
  fldmemb <- best$fldmemb
  smoothed_memb <- best$smoothed_memb
  BCRM <- best$BCRM
  BBRM <- best$BBRM
  emt <- best$emt
  converge <- best$converge
  log_w <- best$log_w
  log_v <- best$log_v
  w <- if (estimate_w) exp(log_w) else rep(1 / ncls, ncls)
  # Estimated class weights are C - 1 parameters of the test
  n_weight_params <- if (estimate_w) ncls - 1 else 0
  # Estimated field weights are F - 1, on the scale of the items
  n_field_params <- if (estimate_v) nfld - 1 else 0


  cls <- max.col(clsmemb, ties.method = "first")
  fld <- max.col(fldmemb, ties.method = "first")


  ### Model Fit
  if (use_isotonic) {
    # Shape-restricted df: pooled blocks of ranks at each boundary, read from
    # the active constraints (see iso_n_free()). P(>= 1) = 1 is not counted.
    nparam <- sum(best$iso_free)
    iso_warn_unconverged(best$iso_ok, "field")
  } else if (model == 2) {
    nparam <- sum(diag(Fil)) * nfld * (maxQ - 1)
  } else {
    nparam <- ncls * nfld * (maxQ - 1)
  }

  # The reported log-likelihood is the evidence lower bound at the final state
  # (see the EM loop and R/00_VariationalFit.R); the same helper also returns
  # the respondent-side marginal, the posterior entropies and ICL.
  vb <- vb_fit_block(ZU, clsmemb, fldmemb, log(pmax(BCRM, 0) + const), nparam,
    log_prior = if (estimate_w) log_w else NULL, n_weight_params = n_weight_params,
    log_prior_field = if (estimate_v) log_v else NULL, n_field_params = n_field_params
  )
  testell <- vb$elbo
  # Exact ICL (see R/00_ExactICL.R): Biclustering blocks are unordered;
  # isotonic Ranklustering carries the rank order as its prior; GTM has none.
  # The assignment term uses the model's weights (-n log C, or sum n_c log w_c).
  if (model == 1 || use_isotonic) {
    icl_ex <- icl_exact(ZU, clsmemb, fldmemb,
      alpha = alpha, ncat = rep(maxQ, nfld),
      log_prior_cls = if (estimate_w) log_w else rep(-log(ncls), ncls),
      ordered = use_isotonic, seed = seed,
      log_prior_fld = if (estimate_v) log_v else NULL
    )
  } else {
    icl_ex <- list(ICL_exact = NA_real_, ICL_exact_se = NA_real_, ICL_exact_status = NA_character_)
  }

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
    Bfcq[, , q] <- t(ZU[, , q]) %*% benchmemb
  }

  # rowSums(X, dims=2) sums over the 3rd dim, replacing apply(X, c(1,2), sum)
  BenchFRQ <- Bfcq / array(rowSums(Bfcq, dims = 2), dim = dim(BenchFRQ))
  BenchFRQ[is.nan(BenchFRQ)] <- const

  ell_B <- 0
  for (q in 1:maxQ) {
    ell_B <- ell_B + sum(t(ZU[, , q]) %*% benchmemb * log(BenchFRQ[, , q] + const))
  }
  # Every group has (categories - 1) free probabilities per item (2.4.0; up to
  # 2.3.1 one per item, while the model was charged with all of its own)
  n_free <- n_free_categories(tmp$Q, tmp$Z)
  bench_nparam <- n_free * fullG

  # Zrep * Uq == ZU elementwise; avoid the replicate() allocation by reusing ZU.
  # colSums(X, dims=1) sums over the 1st dim, replacing apply(X, c(2,3), sum).
  ZU_col_sums <- colSums(ZU, dims = 1)
  NullFRQ <- ZU_col_sums / colSums(tmp$Z)
  ell_N <- sum(ZU_col_sums * log(NullFRQ + const))
  null_nparam <- n_free


  df_B <- bench_nparam - null_nparam
  chi_B <- 2 * (ell_B - ell_N)
  # Analysis model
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
  FitIndices <- charge_test_params(FitIndices, n_weight_params, nobs)
  FitIndices <- charge_field_params(FitIndices, n_field_params, nobs, nitems)
  FitIndices <- blank_unusable_fit(FitIndices)
  ScoreFit <- score_group_fit(tmp$Q, tmp$Z, vb$expected_log_lik, nparam)

  # output ----------------------------------------------------------
  cls <- max.col(clsmemb, ties.method = "first")
  fld <- max.col(fldmemb, ties.method = "first")
  check_empty_fields(fld, nfld)
  flddist <- map_count(fldmemb)
  clsdist <- map_count(clsmemb)
  StudentRank <- cbind(clsmemb, Estimate = cls)
  rownames(StudentRank) <- tmp$ID
  colnames(StudentRank) <- c(paste("Membership", 1:ncls), "Estimate")
  if (model == 2) {
    # Rank-up / rank-down odds, as in the binary Ranklustering and LRA:
    # membership of the next rank up (down) over that of the estimated rank;
    # NA at the top (bottom) rank (2.3.0)
    RU <- ifelse(cls + 1 > ncls, NA, cls + 1)
    RD <- ifelse(cls - 1 < 1, NA, cls - 1)
    RUO <- clsmemb[cbind(1:nobs, RU)] / clsmemb[cbind(1:nobs, cls)]
    RDO <- clsmemb[cbind(1:nobs, RD)] / clsmemb[cbind(1:nobs, cls)]
    StudentRank <- cbind(StudentRank, RUO, RDO)
    colnames(StudentRank) <- c(
      paste("Membership", 1:ncls), "Estimate",
      "Rank-Up Odds", "Rank-Down Odds"
    )
  }
  ## Expected score
  BFRP1 <- BFRP2 <- matrix(0, nrow = nfld, ncol = ncls)
  weights <- matrix(0, nrow = nfld, ncol = ncls)

  for (q in 1:maxQ) {
    contrib <- (t(fldmemb) %*% t(ZU[, , q]) %*% clsmemb) * (BCRM[, , q])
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


  msg <- ifelse(model == 1, "Class", "Rank")
  # Field x class/rank x category, named as the rated fits name theirs
  dimnames(BCRM) <- list(paste0("Field", 1:nfld), paste0(msg, 1:ncls), paste0("Cat", 1:maxQ))
  # Bicluster Boundary Reference Matrix: P(X >= q | field, class/rank),
  # boundaries named by the raw codes as in RankUpShift
  dimnames(BBRM) <- list(
    paste0("Field", 1:nfld), paste0(msg, 1:ncls),
    paste0(">=", seq_len(maxQ + 1) - cat_shift)
  )
  # How the upper-cumulative probabilities move from one rank to the next
  # (Ranklustering only; plain Biclustering classes have no order)
  rank_up <- if (model == 2) rank_up_shift(BCRM, cat_shift, use_isotonic) else NULL
  ret <- structure(list(
    Q = tmp$Q,
    Z = tmp$Z,
    testlength = nitems,
    msg = msg,
    model = model,
    mic = mic,
    estimation = if (model == 2) estimation else NA_character_,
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
    BBRM = BBRM,
    CategoryShift = cat_shift,
    FRPIndex = FRPIndex,
    TRP = TRP,
    TRP_empirical = TRP_empirical,
    RankUpShift = rank_up,
    CMD = colSums(clsmemb),
    RMD = colSums(clsmemb),
    FieldMembership = fldmemb,
    ClassMembership = clsmemb,
    SmoothedMembership = smoothed_memb,
    mixing = mixing,
    ClassWeight = w,
    # log class weights, read by predict() (see pred_ll_bicl_poly)
    LogPrior = log(w),
    mixing_field = mixing_field,
    FieldWeight = if (estimate_v) exp(log_v) else rep(1 / nfld, nfld),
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
    ICL_exact = icl_ex$ICL_exact,
    ICL_exact_se = icl_ex$ICL_exact_se,
    ICL_exact_status = icl_ex$ICL_exact_status,
    init = init,
    init_selected = names(starts)[which.max(init_elbo)],
    init_elbo = init_elbo,
    SOACflg = SOACflg,
    WOACflg = WOACflg
  ), class = c("exametrika", "ordinalBiclustering"))

  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = msg)
  return(ret)
}

#' Change of the upper-cumulative probabilities from one rank to the next
#'
#' For every step from rank c to rank c + 1, every field and every category
#' boundary b (the probability of answering b or above), the increase
#' P_f(X >= b | c + 1) - P_f(X >= b | c). It shows which boundary of which
#' field moves when a respondent goes up one rank -- the polytomous
#' counterpart of reading the binary field reference profile rank by rank.
#' Under the isotonic estimation every entry is non-negative; the solver stops
#' at a feasibility tolerance of 1e-6, so values between -1e-6 and 0 on its
#' flat stretches are set to 0. Under GTM the order is not imposed and negative
#' entries are kept: they are order violations.
#' @param BCRM field x rank x category probabilities (with dimnames)
#' @param cat_shift offset added to the raw codes before the fit
#'   (\code{category_shift()}), so that the boundaries carry the raw codes
#' @param isotonic TRUE for the order-restricted fit
#' @return (ncls - 1) x nfld x (maxQ - 1) array with dimnames
#'   \code{Rank1->Rank2}, \code{Field1}, \code{>=2} (raw codes)
#' @noRd
rank_up_shift <- function(BCRM, cat_shift, isotonic) {
  nfld <- dim(BCRM)[1]
  ncls <- dim(BCRM)[2]
  maxQ <- dim(BCRM)[3]
  out <- array(0, dim = c(ncls - 1, nfld, maxQ - 1))
  for (f in seq_len(nfld)) {
    P <- matrix(BCRM[f, , ], nrow = ncls, ncol = maxQ)
    # upper[c, b - 1] = P(X >= b | rank c), b = 2..maxQ
    upper <- t(apply(P, 1, function(p) rev(cumsum(rev(p)))))[, -1, drop = FALSE]
    out[, f, ] <- upper[-1, , drop = FALSE] - upper[-ncls, , drop = FALSE]
  }
  if (isotonic) {
    out[out < 0 & out > -1e-6] <- 0
  }
  dimnames(out) <- list(
    paste0("Rank", seq_len(ncls - 1), "->Rank", seq_len(ncls - 1) + 1),
    paste0("Field", seq_len(nfld)),
    paste0(">=", seq(2, maxQ) - cat_shift)
  )
  return(out)
}
