#' @title Weighted pool-adjacent-violators algorithm (PAVA)
#' @description
#' Weighted isotonic (monotone non-decreasing) regression by the
#' pool-adjacent-violators algorithm. Pools adjacent blocks whose fitted
#' values violate the ordering, using the block-mean weighted by \code{w},
#' and backtracks after each merge. Returns the fitted (monotone) vector and
#' the number of resulting blocks, the latter serving as the shape-restricted
#' degrees of freedom (Meyer & Woodroofe 2000).
#' @param y numeric vector to be monotonized (non-decreasing).
#' @param w non-negative weight vector, same length as \code{y}.
#' @return A list with \code{fitted} (monotone vector, same length as \code{y})
#'   and \code{nblock} (number of distinct level blocks).
#' @noRd
pava_up <- function(y, w = rep(1, length(y))) {
  val <- y
  wt <- w
  len <- rep(1, length(y))
  i <- 1
  while (i < length(val)) {
    if (val[i] > val[i + 1]) {
      val[i] <- (val[i] * wt[i] + val[i + 1] * wt[i + 1]) / (wt[i] + wt[i + 1])
      wt[i] <- wt[i] + wt[i + 1]
      len[i] <- len[i] + len[i + 1]
      val <- val[-(i + 1)]
      wt <- wt[-(i + 1)]
      len <- len[-(i + 1)]
      if (i > 1) {
        i <- i - 1
      }
    } else {
      i <- i + 1
    }
  }
  return(list(fitted = rep(val, len), nblock = length(val)))
}


#' @title Isotonic (order-restricted) EM for binary Latent Rank Analysis
#' @description
#' EM estimation for binary LRA under the order restriction that each item's
#' correct-response probability is monotonically non-decreasing across ranks.
#' Unlike the GTM core (\code{emclus}), no filter matrix is applied in the
#' E-step; the rank ordering is instead imposed in the M-step by a weighted
#' PAVA down each item column (weights are the per-rank expected counts). For
#' the default flat prior (\code{beta1 = beta2 = 1}) this weighted PAVA is the
#' exact order-restricted MLE (Ayer et al. 1955); with an informative prior it
#' applies the same weighted pooling to the MAP proportions.
#' @param U response matrix U of the examData class.
#' @param Z missing indicator matrix Z of the examData class.
#' @param ncls number of latent ranks.
#' @param beta1 beta distribution parameter1 (prior successes) for the rank reference matrix.
#' @param beta2 beta distribution parameter2 (prior failures) for the rank reference matrix.
#' @param maxiter Maximum number of iterations.
#' @param mic retained for interface compatibility; the isotonic core is always
#'   monotone, so this argument has no effect.
#' @param verbose verbose output flag. default is FALSE.
#' @param conf Confirmatory IRP matrix (ncls x testlength). Non-NA values are
#'   fixed (applied after the PAVA step), NA values are freely estimated.
#'   NULL means fully exploratory.
#' @return A list with \code{iter}, \code{converge}, \code{postDist},
#'   \code{classRefMat}, and \code{item_nparam} (per-item block count = the
#'   shape-restricted degrees of freedom), matching the \code{emclus} structure
#'   plus \code{item_nparam}.
#' @noRd
emclus_isotonic <- function(U, Z, ncls, beta1, beta2, maxiter = 100, mic = FALSE,
                            verbose = FALSE, conf = NULL, tol = 1e-8, mixing = "equal") {
  # Initialize
  testlength <- NCOL(U)
  const <- exp(-testlength)
  # Rank weights: 1/C, or estimated in the M-step (see emclus()).
  w <- rep(1 / ncls, ncls)
  log_w <- log(w)
  # The starting value must be below any attainable log-likelihood. The old
  # sentinel -1/const = -exp(J) is not: for a short test with many
  # respondents it sits ABOVE the real log-likelihood, so the first cycle
  # looked like a decrease and the loop exited after one iteration while
  # still reporting convergence. -Inf is unconditionally below, and the
  # comparisons are skipped on the first pass instead.
  test_log_lik <- -Inf
  old_test_log_lik <- -Inf
  classRefMat <- matrix(rep(1:ncls / (ncls + 1), testlength), ncol = testlength)

  # Prepare confirmatory constraints
  if (!is.null(conf)) {
    fixed <- !is.na(conf)
    classRefMat[fixed] <- conf[fixed]
  }

  ## EM algorithm
  emt <- 0
  converge <- TRUE
  FLG <- TRUE

  while (FLG) {
    emt <- emt + 1
    old_test_log_lik <- test_log_lik

    # E-step (no filter smoothing)
    llmat <- U %*% t(log(classRefMat + const)) + (Z * (1 - U)) %*% t(log(1 - classRefMat + const))
    postDist <- row_softmax(sweep(llmat, 2, log_w, "+"))

    # M-step (posterior used directly; no filter)
    correct_cls <- t(postDist) %*% U
    incorrect_cls <- t(postDist) %*% (Z * (1 - U))
    old_classRefMat <- classRefMat
    classRefMat <- (correct_cls + beta1 - 1) / (correct_cls + incorrect_cls + beta1 + beta2 - 2)
    classRefMat <- pmax(pmin(classRefMat, 1 - const), const)

    # Order restriction: weighted PAVA down each item column across ranks
    nmat <- correct_cls + incorrect_cls
    for (j in 1:testlength) {
      classRefMat[, j] <- pava_up(classRefMat[, j], nmat[, j])$fitted
    }

    # Apply confirmatory constraints after PAVA (fixed cells win)
    if (!is.null(conf)) {
      classRefMat[fixed] <- conf[fixed]
    }

    old_log_w <- log_w
    if (mixing == "estimate") {
      w <- pmax(colMeans(postDist), const)
      w <- w / sum(w)
      log_w <- log(w)
    }

    # item_log_lik <- colSums(correct_cls * log(classRefMat + const) + incorrect_cls * log(1 - classRefMat + const))
    # Observed-data log-likelihood, for the same reason as in emclus(): the
    # expected log-posterior is not monotone across cycles, so a decrease in it
    # is not evidence of trouble. With equal weights the prior term is the
    # former -N log(C).
    llmat_new <- sweep(
      U %*% t(log(classRefMat + const)) +
        (Z * (1 - U)) %*% t(log(1 - classRefMat + const)),
      2, log_w, "+"
    )
    row_max <- apply(llmat_new, 1, max)
    test_log_lik <- sum(row_max + log(rowSums(exp(llmat_new - row_max))))
    if (verbose) {
      message(
        sprintf(
          "\n%-80s",
          paste0("iter ", emt, " log_lik ", format(test_log_lik, digits = 6))
        ),
        appendLF = FALSE
      )
    }
    if (is.finite(old_test_log_lik)) {
      if (test_log_lik - old_test_log_lik <= 0) {
        classRefMat <- old_classRefMat
        log_w <- old_log_w
        w <- exp(log_w)
        FLG <- FALSE
      }
      if ((test_log_lik - old_test_log_lik) <= tol * abs(old_test_log_lik)) {
        FLG <- FALSE
      }
    }
    if (emt == maxiter) {
      message("\nReached the maximum number of iterations.")
      message("Warning: Algorithm may not have converged. Interpret results with caution.")
      converge <- FALSE
      FLG <- FALSE
    }
  }

  # Return the posterior under the final parameters. The one from the last
  # E-step above was computed from the previous cycle's parameters, so it did
  # not match them (and predict() on the same data could not reproduce it).
  llmat <- U %*% t(log(classRefMat + const)) + (Z * (1 - U)) %*% t(log(1 - classRefMat + const))
  postDist <- row_softmax(sweep(llmat, 2, log_w, "+"))

  # Shape-restricted df per item = number of PAVA blocks in the final matrix
  item_nparam <- apply(classRefMat, 2, function(col) length(unique(round(col, 10))))

  ret <- list(
    iter = emt,
    converge = converge,
    postDist = postDist,
    classRefMat = classRefMat,
    item_nparam = item_nparam,
    w = w,
    mixing = mixing
  )
  return(ret)
}


#' @title One rank's category probabilities from its dual offsets
#' @description
#' Solves the per-rank normalizer of the stationarity form \eqn{\pi_q = m_q /
#' (\lambda + d_q)} and returns the resulting probability row.
#'
#' Three things about the parameterisation matter more than the choice of root
#' finder, and getting them wrong costs several digits (or all of them).
#'
#' First, categories with \eqn{m_q = 0} are dropped up front. Their probability
#' is zero whatever \eqn{\lambda} is, so they carry no information about it --
#' but if one of them happens to attain \eqn{\min_q d_q}, it drags the lower end
#' of the domain to a place the root is nowhere near.
#'
#' Second, the shifted variable \eqn{u = \lambda + d_{\min}} (so denominators
#' read \eqn{u + d'_q} with \eqn{d' = d - d_{\min} \ge 0}) has a bracket in
#' closed form. From \eqn{1 = \sum_q m_q/(u + d'_q) \ge m_0/u} with \eqn{m_0 =
#' \sum_{q: d'_q = 0} m_q} we get \eqn{u \ge m_0}; from \eqn{d' \ge 0} we get
#' \eqn{u \le \sum_q m_q}. No widening search is needed.
#'
#' Third -- and this is what forces the log scale -- the two ends of that
#' bracket can sit thirteen orders of magnitude apart. On a rank holding almost
#' no weight, \eqn{m_0} is of the order of the smallest surviving count while
#' the upper end is of the order of the row total. Bisecting in \eqn{u} would
#' need roughly eighty halvings to resolve the root, and Newton's method started
#' from the right end steps clean past zero. In \eqn{t = \log u} the bracket is
#' about thirty wide and both behave.
#'
#' The probabilities are formed from \eqn{u + d'_q} rather than \eqn{\lambda +
#' d_q}. Written the second way the sum cancels the shift back out, which throws
#' away digits when \eqn{d_{\min}} is large.
#'
#' @param m one row of the count matrix
#' @param d the rank's offsets, \code{c(0, cumsum(theta_lower - theta_upper))}
#' @return the rank's category probabilities (same length as \code{m})
#' @noRd
iso_row_probs <- function(m, d) {
  pos <- m > 0
  # A rank with no weight gives an all-zero row.
  if (!any(pos)) {
    return(rep(0, length(m)))
  }
  dmin <- min(d[pos])
  dsh <- d - dmin
  total <- sum(m[pos])
  m0 <- sum(m[pos & dsh == 0])
  if (m0 >= total) {
    # every surviving category shares the same offset: u* = total exactly
    u <- total
  } else {
    f_at <- function(u) {
      return(sum(m[pos] / (u + dsh[pos])) - 1)
    }
    t_lo <- log(m0)
    t_hi <- log(total)
    t <- t_hi
    for (k in 1:200) {
      u <- exp(t)
      f <- f_at(u)
      if (f > 0) {
        t_lo <- t
      } else {
        t_hi <- t
      }
      if (abs(f) <= 1e-14) {
        break
      }
      # -df/dt, kept positive so the step reads as an addition
      den <- u + dsh[pos]
      fp <- sum(m[pos] * u / (den * den))
      t_new <- if (fp > 0) t + f / fp else (t_lo + t_hi) / 2
      if (!is.finite(t_new) || t_new <= t_lo || t_new >= t_hi) {
        t_new <- (t_lo + t_hi) / 2
      }
      if (abs(t_new - t) <= 1e-15 * max(1, abs(t))) {
        t <- t_new
        break
      }
      t <- t_new
    }
    u <- exp(t)
  }
  out <- numeric(length(m))
  out[pos] <- m[pos] / (u + dsh[pos])
  return(out)
}

#' @title Category probabilities from dual multipliers (ordinal isotonic)
#' @description
#' Internal helper for the order-restricted ordinal M-step. Builds the
#' (nrank x ncat) category-probability matrix from the Fenchel dual variables
#' \code{theta} by solving each rank separately with \code{iso_row_probs()}.
#' @param Mcount (nrank x ncat) expected counts plus Dirichlet pseudocounts
#'   (\eqn{U_{ck} + \alpha_{ck} - 1}).
#' @param theta ((ncat-1) x (nrank-1)) non-negative dual multipliers, one per
#'   (boundary, adjacent-rank-pair).
#' @return (nrank x ncat) category-probability matrix.
#' @noRd
iso_build_pi <- function(Mcount, theta) {
  nrank <- nrow(Mcount)
  nc <- ncol(Mcount)
  P <- matrix(0, nrank, nc)
  for (r in 1:nrank) {
    if (r <= nrank - 1) {
      theta_lower <- theta[, r]
    } else {
      theta_lower <- rep(0, nc - 1)
    }
    if (r >= 2) {
      theta_upper <- theta[, r - 1]
    } else {
      theta_upper <- rep(0, nc - 1)
    }
    d <- c(0, cumsum(theta_lower - theta_upper))
    P[r, ] <- iso_row_probs(Mcount[r, ], d)
  }
  return(P)
}


#' @title Upper-cumulative (boundary) probabilities from category probabilities
#' @description
#' Internal helper. Converts a (nrank x ncat) category-probability matrix to the
#' (nrank x (ncat-1)) boundary matrix \eqn{S_{cb} = P(\ge \text{category } b+1)}.
#' @param P (nrank x ncat) category-probability matrix.
#' @return (nrank x (ncat-1)) boundary (upper-cumulative) matrix.
#' @noRd
iso_upper_cum <- function(P) {
  nrank <- nrow(P)
  nc <- ncol(P)
  S <- matrix(0, nrank, nc - 1)
  for (r in 1:nrank) {
    cum <- rev(cumsum(rev(P[r, ])))
    S[r, ] <- cum[-1]
  }
  return(S)
}


#' @title Order-restricted MAP for one ordinal item (Fenchel dual, R reference)
#' @description
#' The dual coordinate ascent used up to 2.3.1, in plain R. Models use
#' \code{iso_fit()} instead; this one is kept so that the tests can compare two
#' unrelated methods on tables without zero counts. With counts near zero it
#' can stall away from the optimum, so do not call it from model code.
#'
#' Solves the stochastic-order-restricted multinomial MAP for a single item's
#' expected-count matrix by dual coordinate ascent. The MAP is reduced to a
#' maximum-likelihood problem by treating \code{Mcount} (\eqn{U + \alpha - 1},
#' expected counts plus Dirichlet pseudocounts; valid for \eqn{\alpha \ge 1})
#' as data. The restricted multinomial MLE is then solved within the Fenchel-dual
#' framework of El Barmi & Dykstra (1994), which covers multinomial MLE under
#' general convex constraints; our constraints are an intersection of
#' half-spaces, the type of their Example 3. That paper treats the MLE only, not
#' the MAP. Each constraint (boundary \eqn{b}, adjacent rank pair \eqn{(c,c+1)}:
#' \eqn{S_{cb} \le S_{c+1,b}}) carries a non-negative dual multiplier; on each
#' cyclic visit it is reset to zero and, if the constraint is then violated,
#' raised until its boundary ties (otherwise it stays at zero). Nesting (each row a
#' valid distribution) is automatic from the rational form when counts are
#' positive, so no separate projection is needed. For a single boundary
#' (\eqn{ncat=2}) this reduces to weighted PAVA (Ayer et al. 1955).
#'
#' Convergence is judged by the per-sweep change in the log-likelihood, NOT by
#' the residual order violation: each sweep ties the last-processed constraint,
#' so the violation looks negligible while the multipliers are still drifting
#' toward the optimum over many sweeps (fully rank-reversed inputs need dozens of
#' sweeps to pool all boundaries).
#' @param Mcount (nrank x ncat) expected counts plus Dirichlet pseudocounts.
#' @param maxiter maximum dual sweeps.
#' @param tol stop when the relative change in the log-likelihood between sweeps
#'   falls below this.
#' @param viol_tol stop only once the largest violation of the stochastic order
#'   is also below this. The log-likelihood alone goes flat several sweeps
#'   before the restriction is met, so without this the returned probabilities
#'   can breach the ordering by around 1e-3.
#' @return (nrank x ncat) order-restricted category-probability matrix.
#' @noRd
iso_dual_map_ref <- function(Mcount, maxiter = 1000, tol = 1e-7,
                             viol_tol = 1e-6) {
  nrank <- nrow(Mcount)
  nc <- ncol(Mcount)
  theta <- matrix(0, nc - 1, nrank - 1)
  theta_prev <- matrix(0, nc - 1, nrank - 1) # values from the previous sweep
  emt <- 0
  old_loglik <- -Inf
  FLG <- TRUE
  while (FLG) {
    emt <- emt + 1
    for (b in 1:(nc - 1)) {
      for (r in 1:(nrank - 1)) {
        theta[b, r] <- 0
        S <- iso_upper_cum(iso_build_pi(Mcount, theta))
        if (S[r, b] - S[r + 1, b] > 1e-12) {
          # Bracket from the previous sweep's value (see the note on the C++ side).
          # The check that theta = 0 already satisfies the constraint stays above:
          # it is the complementary slackness condition itself.
          lo <- 0
          hi <- 1
          warm <- theta_prev[b, r]
          if (warm > 0) {
            theta[b, r] <- warm
            S <- iso_upper_cum(iso_build_pi(Mcount, theta))
            if (S[r, b] - S[r + 1, b] > 0) {
              lo <- warm
              hi <- warm * 2
            } else {
              hi <- warm
            }
          }
          theta[b, r] <- hi
          S <- iso_upper_cum(iso_build_pi(Mcount, theta))
          while (S[r, b] - S[r + 1, b] > 0 && hi < 1e8) {
            hi <- hi * 2
            theta[b, r] <- hi
            S <- iso_upper_cum(iso_build_pi(Mcount, theta))
          }
          # Illinois method (an improved regula falsi). g(theta) = S[r,b] - S[r+1,b]
          # decreases in theta, and the doubling search above already gave two
          # points of opposite sign. Linear interpolation inside a kept bracket is
          # faster than bisection and never leaves the bracket. When the same end
          # survives twice in a row its function value is halved -- this removes
          # plain regula falsi's flaw of moving one side only and converging slowly.
          g_at <- function(x) {
            theta[b, r] <<- x
            S <- iso_upper_cum(iso_build_pi(Mcount, theta))
            return(S[r, b] - S[r + 1, b])
          }
          g_lo <- g_at(lo)
          g_hi <- g_at(hi)
          # Remember the point with the smallest residual and take it at the end.
          # Do not return the midpoint of the bracket: when the loop stops on the
          # residual the root sits at one end and the midpoint is away from it. The
          # check against weighted PAVA in the binary case caught this.
          root <- if (abs(g_lo) <= abs(g_hi)) lo else hi
          best <- min(abs(g_lo), abs(g_hi))
          side <- 0L
          # The bracket-width stop is relative, and the loop ends once the midpoint
          # rounds to an end. For an empty rank the end reaches 1e8, where the
          # spacing of doubles (about 3e-8) is coarser than an absolute tolerance,
          # which would loop forever (see the note on the C++ side).
          while (hi - lo > 1e-12 * max(1, abs(hi)) && best > 1e-14) {
            mid <- (lo * g_hi - hi * g_lo) / (g_hi - g_lo)
            if (!is.finite(mid) || mid <= lo || mid >= hi) {
              mid <- (lo + hi) / 2
            }
            if (mid <= lo || mid >= hi) break # no representable midpoint left
            g_mid <- g_at(mid)
            if (abs(g_mid) < best) {
              best <- abs(g_mid)
              root <- mid
            }
            if (g_mid > 0) {
              lo <- mid
              g_lo <- g_mid
              if (side == 1L) g_hi <- g_hi / 2
              side <- 1L
            } else {
              hi <- mid
              g_hi <- g_mid
              if (side == -1L) g_lo <- g_lo / 2
              side <- -1L
            }
          }
          theta[b, r] <- root
          theta_prev[b, r] <- root
        }
      }
    }
    # Convergence needs both halves of the KKT picture. The log-likelihood
    # goes flat well before the order restriction is actually satisfied --
    # near the optimum it moves quadratically while the violation is still
    # shrinking geometrically -- so on its own it stops the sweeps with a
    # residual violation around 1e-3. Require primal feasibility as well.
    P_now <- iso_build_pi(Mcount, theta)
    loglik <- sum(Mcount * log(pmax(P_now, 1e-300)))
    S_now <- iso_upper_cum(P_now)
    viol <- if (nrow(S_now) < 2) {
      0
    } else {
      max(0, max(S_now[-nrow(S_now), , drop = FALSE] -
        S_now[-1, , drop = FALSE]))
    }
    if (abs(loglik - old_loglik) <= tol * (abs(loglik) + tol) &&
      viol <= viol_tol) {
      FLG <- FALSE
    }
    old_loglik <- loglik
    if (emt >= maxiter) {
      FLG <- FALSE
    }
  }
  return(iso_build_pi(Mcount, theta))
}


#' @title Settings of the order-restricted M-step
#' @description
#' The one place that holds the numerical settings of \code{iso_fit()}.
#' \code{tol} bounds the duality gap and the residuals of the optimality
#' conditions, with the counts scaled so that a rank holds one response on
#' average. It decides how clearly the active constraints separate from the
#' others: at 1e-10 the multiplier and the slack of a constraint typically
#' differ by four orders of magnitude or more. \code{feas_tol} is the error
#' allowed in the row sums and slacks before \code{iso_fit()} makes them exact.
#' @noRd
iso_control <- function() {
  return(list(tol = 1e-10, feas_tol = 1e-8, maxiter = 200L, min_count = 1e-10))
}

#' @title Order-restricted MAP for one ordinal item or field
#' @description
#' Solves the stochastic-order-restricted multinomial MAP across ranks with a
#' primal-dual interior point method (\code{src/isotonic_ipm.cpp}). The MAP is
#' an MLE with the counts plus Dirichlet pseudocounts as data; the restriction
#' is that of El Barmi & Dykstra (1994).
#'
#' Which ranks are pooled is read from the constraints, not from how close two
#' probabilities are: a constraint is active when its multiplier exceeds its
#' slack. Ranks joined by active constraints then get the same boundary
#' probability to the last bit, so the order holds exactly.
#'
#' Where a rank has no count in several categories and the order forces
#' probability on them, the likelihood does not say how to share it out; the
#' value returned there is one of many maximisers.
#' @param Mcount (nrank x ncat) expected counts plus Dirichlet pseudocounts.
#' @param tol,maxiter see \code{iso_control()}.
#' @return A list: \code{P} (nrank x ncat), the boundary probabilities
#'   \code{S} (nrank x (ncat - 1)), \code{tie} ((nrank - 1) x (ncat - 1),
#'   TRUE where ranks c and c + 1 are pooled at the boundary), \code{n_free}
#'   (see \code{iso_n_free()}), \code{converged} and \code{iter}.
#' @noRd
iso_fit <- function(Mcount, tol = iso_control()$tol,
                    maxiter = iso_control()$maxiter) {
  M <- pmax(as.matrix(Mcount), iso_control()$min_count)
  dimnames(M) <- NULL
  C <- nrow(M)
  B <- ncol(M) - 1
  if (C == 1 || B == 0) {
    P <- M / rowSums(M)
    S <- if (B == 0) matrix(0, C, 0) else iso_upper_cum(P)
    tie <- matrix(FALSE, C - 1, B)
    return(list(P = P, S = S, tie = tie, n_free = iso_n_free(tie), converged = TRUE, iter = 0L))
  }
  fit <- iso_ipm_cpp(M, eps = tol, feas = iso_control()$feas_tol, maxit = as.integer(maxiter))
  S <- fit$S
  # One value per pooled block. Going down from the highest boundary, taking
  # the block maximum and the running maximum keeps three things at once:
  # equal values within a block, the order across ranks, and P(>= b) no
  # smaller than P(>= b + 1).
  for (b in rev(seq_len(B))) {
    v <- if (b < B) pmax(S[, b], S[, b + 1]) else pmax(S[, b], 0)
    block <- cumsum(c(1, !fit$tie[, b]))
    S[, b] <- pmin(cummax(as.vector(tapply(v, block, max))[block]), 1)
  }
  P <- cbind(1, S) - cbind(S, 0)
  return(list(
    P = P, S = S, tie = fit$tie, n_free = iso_n_free(fit$tie),
    converged = fit$converged, iter = fit$iter
  ))
}

#' @title Number of free parameters of an order-restricted table
#' @description
#' The one place that defines the count behind AIC, BIC and the other indices:
#' the number of pooled blocks of ranks, summed over the category boundaries.
#' A table with C ranks and B boundaries has C * B boundary probabilities and
#' loses one for every active order constraint. Probabilities that happen to be
#' (almost) zero are still counted, as they are without the restriction.
#' @param tie the \code{tie} matrix of \code{iso_fit()}.
#' @noRd
iso_n_free <- function(tie) {
  return((nrow(tie) + 1) * ncol(tie) - sum(tie))
}

#' @title Category probabilities of the order-restricted MAP
#' @description \code{iso_fit()} for callers that need the probabilities only.
#' @inheritParams iso_fit
#' @noRd
iso_dual_map <- function(Mcount, tol = iso_control()$tol,
                         maxiter = iso_control()$maxiter) {
  return(iso_fit(Mcount, tol = tol, maxiter = maxiter)$P)
}

#' @title Warn when the order-restricted M-step of the final cycle failed
#' @noRd
iso_warn_unconverged <- function(converged, what) {
  if (!all(converged)) {
    warning(
      "The order-restricted estimate did not converge for ", what, " ",
      paste(which(!converged), collapse = ", "),
      "; its probabilities and the fit indices may be off.",
      call. = FALSE
    )
  }
  return(invisible(all(converged)))
}
