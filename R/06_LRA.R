#' @title Latent Rank Analysis
#' @description
#' A general function for estimating Latent Rank Analysis across different response types.
#' This function automatically dispatches to the appropriate method based on the response type:
#'
#' \itemize{
#'   \item For binary data (\code{LRA.binary}): Analysis using either SOM or GTM method
#'   \item For ordinal data (\code{LRA.ordinal}): Analysis using the GTM method with category thresholds
#'   \item For rated data (\code{LRA.rated}): Analysis using the GTM method with rating categories
#' }
#'
#' Latent Rank Analysis identifies underlying rank structures in test data and assigns
#' examinees to these ranks based on their response patterns.
#'
#' @param U Either an object of class "exametrika" or raw data. When raw data is given,
#' it is converted to the exametrika class with the \code{\link{dataFormat}} function.
#' @param ... Additional arguments passed to specific methods.
#'
#' @return
#' A list of class "exametrika" and the specific subclass (e.g., "LRA", "LRAordinal", "LRArated")
#' containing the following common elements:
#' \describe{
#'  \item{msg}{A character string indicating the model type. }
#'  \item{testlength}{Length of the test (number of items).}
#'  \item{nobs}{Sample size (number of rows in the dataset).}
#'  \item{n_rank}{Number of latent ranks specified.}
#'  \item{n_cycle}{Number of EM algorithm iterations performed.}
#'  \item{converge}{Logical value indicating whether the algorithm converged within maxiter
#'  iterations. The SOM method has no convergence criterion and runs its annealing schedule
#'  to completion, so this is TRUE unless BIC.check early stopping failed to trigger.}
#'  \item{method}{Binary and ordinal data. The estimation method used
#'    (\code{"isotonic"}, \code{"GTM"} or \code{"SOM"}).}
#'  \item{mic}{Logical: whether the monotonic increasing constraint was applied.}
#'  \item{mixing, RankWeight}{Binary data only. \code{"equal"} or
#'    \code{"rank"}, and the rank weights used in the fit (\eqn{1/R} each,
#'    or the estimated mixing proportions).}
#'  \item{TRP}{Test Reference Profile vector showing expected scores at each rank.}
#'  \item{LRD}{Latent Rank Distribution vector showing the number of examinees at each rank.}
#'  \item{RMD}{Rank Membership Distribution vector showing the sum of probabilities for each rank.}
#'  \item{Students}{Rank Membership Profile matrix showing the posterior probabilities of
#'       examinees belonging to each rank, along with their estimated ranks and odds ratios.}
#'  \item{ItemFitIndices}{Fit indices for each item. See also \code{\link{ItemFit}}.}
#'  \item{TestFitIndices}{Overall fit indices for the test. See also \code{\link{TestFit}}.}
#'  \item{log_lik}{Log-likelihood the fit indices are built on.}
#'  \item{BIC_elbo}{\code{-2 * elbo + k * log(nobs)}, a BIC built on the evidence
#'    lower bound (smaller is better). Since 2.3.0.}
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
#'  \item{ICL_exact, ICL_exact_se, ICL_exact_status}{The exact ICL (since 2.3.0), see
#'    \code{\link{LCA}}. For the isotonic method the order restriction enters
#'    as the posterior-to-prior probability ratio of the rank order (Monte
#'    Carlo, \code{seed} if given); \code{NA} for GTM and SOM.}
#' }
#'
#' Each subclass returns additional specific elements, detailed in their respective documentation.
#'
#' @seealso \code{\link{plot.exametrika}} for visualizing LRA results.
#' @export
#'
LRA <- function(U, ...) {
  UseMethod("LRA")
}

#' @rdname LRA
#' @param na Values to be treated as missing values.
#' @param Z Missing indicator matrix of type matrix or data.frame. 1 indicates observed values, 0 indicates missing values.
#' @param w Item weight vector.
#' @export
LRA.default <- function(U, na = NULL, Z = NULL, w = NULL, ...) {
  if (inherits(U, "exametrika")) {
    if (U$response.type == "binary") {
      return(LRA.binary(U, ...))
    } else if (U$response.type == "ordinal") {
      return(LRA.ordinal(U, ...))
    } else if (U$response.type == "rated") {
      return(LRA.rated(U, ...))
    } else if (U$response.type == "nominal") {
      # A rank ordering has to come from somewhere: in LRA it comes from the
      # categories being ordered (higher ranks favour higher categories).
      # Nominal categories give it nothing to attach to, so the model is not
      # defined here -- hand the data to its unordered counterpart instead of
      # stopping.
      message(
        "Latent ranks require ordered categories, so they are not defined for ",
        "nominal data; analysing it with LCA() instead."
      )
      # nrank is the LRA spelling of the same argument; carry it over rather
      # than letting it disappear into ... and silently leaving ncls at 2.
      args <- list(...)
      if (!is.null(args$nrank)) {
        args$ncls <- args$nrank
        args$nrank <- NULL
      }
      return(do.call(LCA.nominal, c(list(U), args)))
    } else {
      response_type_error(U$response.type, "LRA")
    }
  }

  U <- dataFormat(U, na = na, Z = Z, w = w)
  LRA(U, ...)
}

#' @rdname LRA
#' @section Binary Data Method:
#' \code{LRA.binary} analyzes dichotomous (0/1) response data using either Self-Organizing Maps (SOM)
#' or Gaussian Topographic Mapping (GTM).
#'
#' @param nrank Number of latent ranks to estimate. Must be between 2 and 20.
#' @param method For binary data only. One of "isotonic" (order-restricted EM;
#'   rank ordering imposed by weighted PAVA in the M-step, no filter),
#'   "GTM" (Gaussian Topographic Mapping; filter smoothing), or
#'   "SOM" (Self-Organizing Maps). Default is "isotonic". SOM is retained for
#'   correspondence with the textbook; its results depend on the annealing schedule
#'   set by maxiter, and "isotonic" is recommended for practical use.
#' @param mic Logical; if TRUE, forces Item Reference Profiles to be monotonically increasing. Default is FALSE.
#' @param maxiter Maximum number of iterations for estimation. Default is 1000. For the SOM
#'   method this also sets the length of the annealing schedule, so changing it changes the
#'   solution rather than merely allowing more iterations.
#' @param BIC.check For binary data with SOM method only. If TRUE, estimation stops early
#'   once the change in BIC falls below a threshold. This is an early-stopping option, not a
#'   convergence test: SOM has no convergence criterion. Default is FALSE.
#' @param seed For binary data with SOM method only. Random seed for reproducibility.
#'   It affects only which presentation orders are drawn, not the algorithm itself.
#' @param verbose Logical; if TRUE, displays detailed progress during estimation. Default is FALSE.
#' @param beta1 Beta distribution parameter 1 for prior density of rank reference matrix (GTM method only). Default is 1.
#' @param beta2 Beta distribution parameter 2 for prior density of rank reference matrix (GTM method only). Default is 1.
#' @param mixing Binary data with the isotonic or GTM method only. How the
#'   rank weights (mixing proportions) are treated. \code{"equal"} (default)
#'   fixes every rank at \eqn{1/R}, the model of Shojima (2022).
#'   \code{"rank"} (or \code{"class"}, the same thing) updates the weights in the M-step as the mean posterior
#'   membership, adds \eqn{R - 1} parameters to the test fit indices, and
#'   returns them in \code{RankWeight}. See \code{\link{LCA}} for when this
#'   matters. The value \code{"estimate"} of 2.3.0 means \code{"rank"}; it is
#'   deprecated and will be removed in 3.0.0.
#' @param conf Confirmatory IRP matrix (items x nrank) for test equating.
#'   Same format as the IRP output. Non-NA values are fixed throughout estimation,
#'   NA values are freely estimated. Fixed values must be in the open interval (0, 1).
#'   When row names are present, items are matched by label; otherwise by position.
#'   Default is NULL (fully exploratory).
#'
#' @return
#' For binary data (\code{LRA.binary}), the returned list additionally includes:
#' \describe{
#'  \item{IRP}{Item Reference Profile matrix showing the probability of correct response for each item across different ranks.}
#'  \item{IRPIndex}{Item Response Profile indices including the location parameters B and Beta,
#'    slope parameters A and Alpha, and monotonicity indices C and Gamma.}
#' }
#'
#' @examples
#' \donttest{
#' # Binary data example
#' # Fit a Latent Rank Analysis model with 6 ranks to binary data
#' result.LRA <- LRA(J15S500, nrank = 6)
#'
#' # Display the first few rows of student rank membership profiles
#' head(result.LRA$Students)
#'
#' # Plot Item Reference Profiles (IRP) for the first 6 items
#' plot(result.LRA, type = "IRP", items = 1:6, nc = 2, nr = 3)
#'
#' # Plot Test Reference Profile (TRP) showing expected scores at each rank
#' plot(result.LRA, type = "TRP")
#' }
#'
#' @importFrom stats runif
#' @export
LRA.binary <- function(U,
                       nrank = 2,
                       method = "isotonic",
                       mic = FALSE,
                       maxiter = 1000,
                       BIC.check = FALSE,
                       seed = NULL,
                       verbose = FALSE,
                       beta1 = 1,
                       beta2 = 1,
                       conf = NULL,
                       mixing = c("equal", "class", "rank"), ...) {
  warn_unused_dots(list(...), "LRA")
  mixing <- resolve_mixing(mixing, model = "LRA")
  tmp <- U
  testlength <- NCOL(tmp$U)
  # samplesize <- NROW(tmp$U)
  const <- exp(-testlength)
  ncls <- nrank

  if (method != "SOM" && method != "GTM" && method != "isotonic") {
    stop("The method must be selected as one of SOM, GTM, or isotonic.")
  }

  if (ncls < 2 || ncls > 20) {
    stop("Please set the number of classes to a number between 2 and less than 20.")
  }

  # Validate and align confirmatory IRP matrix
  if (!is.null(conf)) {
    conf <- validate_conf(conf, ncls, tmp$ItemLabel)
  }

  if (method == "SOM") {
    if (mixing != "equal") {
      stop("mixing = \"rank\" is available for the isotonic and GTM methods only.")
    }
    fit <- somclus(tmp$U, tmp$Z, ncls,
      mic = mic, maxiter = maxiter,
      BIC.check = BIC.check, seed = seed, verbose = verbose,
      conf = conf
    )
    fit$w <- rep(1 / ncls, ncls)
  } else if (method == "isotonic") {
    fit <- emclus_isotonic(tmp$U, tmp$Z,
      ncls = ncls,
      beta1, beta2, maxiter = maxiter, mic = mic, verbose = verbose,
      conf = conf, mixing = mixing
    )
  } else {
    # GTM.
    Filter <- create_filter_matrix(ncls)

    fit <- emclus(tmp$U, tmp$Z,
      ncls = ncls,
      Fil = Filter, beta1, beta2, maxiter = maxiter, mic = mic,
      verbose = verbose, conf = conf, mixing = mixing
    )
  }

  ## Returns
  testlength <- NCOL(tmp$U)
  nobs <- NROW(tmp$U)
  #### Class Information
  TRP <- fit$classRefMat %*% tmp$w
  clsNum <- apply(fit$postDist, 1, which.max)
  LRD <- map_count(fit$postDist)
  RMD <- colSums(fit$postDist)
  StudentClass <- fit$postDist
  RU <- ifelse(clsNum + 1 > ncls, NA, clsNum + 1)
  RD <- ifelse(clsNum - 1 < 1, NA, clsNum - 1)
  RUO <- StudentClass[cbind(1:nobs, RU)] / StudentClass[cbind(1:nobs, clsNum)]
  RDO <- StudentClass[cbind(1:nobs, RD)] / StudentClass[cbind(1:nobs, clsNum)]
  StudentClass <- cbind(StudentClass, clsNum, RUO, RDO)
  colnames(StudentClass) <- c(
    paste("Membership", 1:ncls), "Estimate",
    "Rank-Up Odds", "Rank-Down Odds"
  )
  rownames(StudentClass) <- tmp$ID
  ### Item Information
  IRP <- t(fit$classRefMat)
  colnames(IRP) <- paste0("IRP", 1:ncls)
  rownames(IRP) <- tmp$ItemLabel

  IRPIndex <- IRPindex(IRP)

  if (sum(IRPIndex$C) == 0) {
    if (verbose) {
      message("Strongly ordinal alignment condition was satisfied.")
    }
  }

  ### Model Fit
  # each Items
  ell_A <- item_log_lik(tmp$U, tmp$Z, fit$postDist, fit$classRefMat)
  if (method == "GTM") {
    nparam <- sum(diag(Filter))
  } else if (method == "isotonic") {
    # shape-restricted df: per-item PAVA block count
    nparam <- fit$item_nparam
  } else {
    nparam <- ncls
  }
  FitIndices <- ItemFit(tmp$U, tmp$Z, ell_A, nparam)
  # Estimated rank weights are C - 1 parameters of the test, not of an item
  n_weight_params <- if (mixing != "equal") ncls - 1 else 0
  FitIndices$test <- charge_test_params(FitIndices$test, n_weight_params, nobs)
  # Observed-data log-likelihood, posterior entropy and ICL (see
  # R/00_VariationalFit.R). nparam is per item (scalar or vector); ICL needs
  # the total, and its formula already carries (C - 1) log(N) for the mixing
  # term.
  L_vb <- tmp$U %*% t(log(fit$classRefMat + const)) +
    (tmp$Z * (1 - tmp$U)) %*% t(log(1 - fit$classRefMat + const))
  vb <- vb_fit_single(L_vb, fit$postDist, sum(rep(nparam, length.out = testlength)),
    log_prior = log(fit$w), n_weight_params = n_weight_params
  )
  # Exact ICL (see R/00_ExactICL.R). The isotonic fit carries the order
  # restriction as its prior; GTM and SOM have no prior model.
  if (method == "isotonic") {
    icl_ex <- icl_exact(binary_indicator_array(tmp$U, tmp$Z), fit$postDist,
      alpha = c(beta2, beta1), ncat = rep(2, testlength),
      log_prior_cls = log(fit$w), ordered = TRUE,
      seed = if (is.null(seed)) 1 else seed
    )
  } else {
    icl_ex <- list(ICL_exact = NA_real_, ICL_exact_se = NA_real_, ICL_exact_status = NA_character_)
  }

  ret <- structure(list(
    method = method,
    mic = mic,
    msg = "Rank",
    converge = fit$converge,
    testlength = testlength,
    nobs = nobs,
    n_rank = ncls, # New naming convention
    n_cycle = fit$iter, # New naming convention
    TRP = as.vector(TRP),
    LRD = as.vector(LRD),
    RMD = as.vector(RMD),
    Students = StudentClass,
    IRP = IRP,
    IRPIndex = IRPIndex,
    mixing = mixing,
    RankWeight = fit$w,
    # log rank weights, read by predict() (see pred_ll_irp)
    LogPrior = log(fit$w),
    ItemFitIndices = FitIndices$item,
    TestFitIndices = FitIndices$test,
    log_lik = FitIndices$test$model_log_like,
    elbo = vb$elbo,
    log_lik_marginal = vb$log_lik_marginal,
    entropy = vb$entropy,
    ICL = vb$ICL,
    BIC_elbo = vb$BIC_elbo,
    ICL_exact = icl_ex$ICL_exact,
    ICL_exact_se = icl_ex$ICL_exact_se,
    ICL_exact_status = icl_ex$ICL_exact_status
  ), class = c("exametrika", "LRA"))
  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = "Rank")
  return(ret)
}
