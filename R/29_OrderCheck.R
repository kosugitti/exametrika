#' @title Check the Stochastic Order of the Ranks in an Ordinal Biclustering
#' @description
#' Counts the places where the probability of answering category b or above,
#' \eqn{P_f(X \ge b)}, goes down from one rank to the next in a fitted ordinal
#' \code{\link{Biclustering}}. When there is none, every field satisfies the
#' stochastic order: a higher rank is at least as likely to pass every
#' category boundary.
#' @details
#' For every field f, every step from a rank c to the next and every category
#' boundary b, the increment
#' \deqn{P_f(X \ge b \mid c + 1) - P_f(X \ge b \mid c)}
#' is taken from the estimated \code{BBRM}. A negative increment is a
#' violation, and its size is the absolute value of the increment. Increments
#' between \code{-tol} and 0 are set to 0, because the isotonic estimation
#' stops at a tolerance of 1e-6.
#'
#' \strong{Difference from SOAC and WOAC.} The strongly and weakly ordinal
#' alignment conditions of the fit judge expected scores: SOAC looks at the
#' expected score of each field, WOAC at that of the whole test. An expected
#' score can rise while the probability of passing one of the boundaries
#' falls, so a fit with \code{SOACflg = TRUE} may still have violations here.
#' The reverse does not happen beyond the tolerances: without violations every
#' expected score is non-decreasing.
#'
#' \strong{Which fits.} Ranklustering with \code{estimation = "isotonic"}
#' imposes the order, so it has no violation. \code{estimation = "GTM"} does
#' not impose it. The classes of \code{method = "B"} have no order; they are
#' first sorted by their expected test score (\code{TRP}), and
#' \code{class_order} gives the order used. Other response types and
#' \code{\link{Biclustering_IRM}} are not supported.
#'
#' The function describes the estimated probabilities. It is not a test:
#' whether a violation is larger than sampling error is not judged.
#'
#' @param fit A fitted \code{\link{Biclustering}} on ordinal data.
#' @param tol Non-negative number. Decreases up to this size are not counted.
#'   Default 1e-6.
#'
#' @return An object of class \code{c("exametrika", "OrderCheck")} with
#' \describe{
#'   \item{ordered}{TRUE if there is no violation.}
#'   \item{n_viol}{Number of violations over all fields.}
#'   \item{max_viol}{Size of the largest violation (0 if none).}
#'   \item{sum_viol}{Sum of the sizes of the violations.}
#'   \item{fields}{Data frame, one row per field: \code{Field},
#'     \code{n_viol}, \code{max_viol} and \code{sum_viol}.}
#'   \item{violations}{Data frame, one row per violation, the largest first:
#'     \code{Field}, \code{from} and \code{to} (the two ranks or classes),
#'     \code{boundary} (named by the raw response codes) and
#'     \code{increment} (negative).}
#'   \item{increment}{Array of all increments, rank step x field x boundary,
#'     arranged as \code{RankUpShift} of the fit.}
#'   \item{class_order}{The classes or ranks in the order used.}
#'   \item{SOACflg, WOACflg}{The flags of the fit, for comparison. For
#'     \code{method = "B"} they refer to the classes before the sorting.}
#'   \item{tol}{The tolerance used.}
#' }
#'
#' @seealso \code{\link{Biclustering}}; \code{plot(fit, type = "RankUpShift")}
#'   draws the increments of a Ranklustering. \code{\link{MonotonicityCheck}}
#'   examines the items before a model is fitted.
#'
#' @examples
#' \donttest{
#' fit <- Biclustering(J35S500, ncls = 5, nfld = 4, method = "R", estimation = "GTM")
#' OrderCheck(fit)
#' }
#'
#' @export
OrderCheck <- function(fit, tol = 1e-6) {
  if (!inherits(fit, "ordinalBiclustering")) {
    stop("OrderCheck() needs a Biclustering() fit on ordinal data.")
  }
  # The ordinal IRM shares the class but carries no `model`
  if (is.null(fit[["model"]])) {
    stop("OrderCheck() does not support Biclustering_IRM().")
  }
  if (!is.numeric(tol) || length(tol) != 1 || !is.finite(tol) || tol < 0) {
    stop("tol must be a single non-negative number.")
  }
  BBRM <- fit[["BBRM"]]
  if (is.null(BBRM)) {
    stop("The fit has no BBRM; refit it with exametrika 2.4.0 or later.")
  }
  nfld <- dim(BBRM)[1]
  ncls <- dim(BBRM)[2]
  # The outer boundaries are 1 and 0 for every rank
  inner <- seq(2, dim(BBRM)[3] - 1)

  class_order <- seq_len(ncls)
  if (fit[["model"]] == 1) {
    class_order <- order(fit$TRP)
  }
  cls_names <- dimnames(BBRM)[[2]][class_order]
  fld_names <- dimnames(BBRM)[[1]]
  upper <- BBRM[, class_order, inner, drop = FALSE]
  increment <- upper[, -1, , drop = FALSE] - upper[, -ncls, , drop = FALSE]
  increment <- aperm(increment, c(2, 1, 3))
  increment[increment < 0 & increment >= -tol] <- 0
  dimnames(increment) <- list(
    paste0(cls_names[-ncls], "->", cls_names[-1]),
    fld_names,
    dimnames(BBRM)[[3]][inner]
  )

  size <- pmax(-increment, 0)
  fields <- data.frame(
    Field = fld_names,
    n_viol = unname(apply(size > 0, 2, sum)),
    max_viol = unname(apply(size, 2, max)),
    sum_viol = unname(apply(size, 2, sum)),
    stringsAsFactors = FALSE
  )
  idx <- which(size > 0, arr.ind = TRUE)
  violations <- data.frame(
    Field = fld_names[idx[, 2]],
    from = cls_names[idx[, 1]],
    to = cls_names[idx[, 1] + 1],
    boundary = dimnames(increment)[[3]][idx[, 3]],
    increment = increment[idx],
    stringsAsFactors = FALSE
  )
  violations <- violations[order(violations$increment), ]
  rownames(violations) <- NULL

  ret <- structure(
    list(
      ordered = nrow(violations) == 0,
      n_viol = nrow(violations),
      max_viol = max(size),
      sum_viol = sum(size),
      fields = fields,
      violations = violations,
      increment = increment,
      class_order = cls_names,
      SOACflg = fit$SOACflg,
      WOACflg = fit$WOACflg,
      tol = tol
    ),
    class = c("exametrika", "OrderCheck")
  )
  return(ret)
}
