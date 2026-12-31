#' @title softmax function
#' @description
#' to avoid overflow
#' @param x numeric vector
#'

softmax <- function(x) {
  x_max <- max(x)
  x <- x - x_max
  return(exp(x) / sum(exp(x)))
}

#' @title Count members per class/rank/field from a membership matrix
#' @description
#' Number of respondents (or items) whose largest membership probability is in
#' each column, i.e. the size of each class under the MAP assignment. Ties go
#' to the first column, as `which.max()` does for the `Estimate` column. The
#' former `sign(memb - rowmax) + 1` construction counted a tied row once in
#' every tied column, so the sizes could sum to more than the sample (2.3.0).
#' @param memb Numeric matrix of membership probabilities, one row per unit
#' @return Integer vector of length `ncol(memb)`
#' @noRd
map_count <- function(memb) {
  memb <- as.matrix(memb)
  return(tabulate(max.col(memb, ties.method = "first"), ncol(memb)))
}

#' @title Row-wise softmax
#' @description
#' `softmax()` applied to every row, without an R-level loop. Subtracting the
#' row maximum is what makes this safe: every exponent is then at most 0, so
#' `exp()` cannot overflow and the largest entry is exactly 1, which also rules
#' out a row underflowing to all zeros.
#'
#' Subtracting the row *minimum* instead -- as several E-steps used to do --
#' pushes every exponent positive. The spread of these log-likelihood rows grows
#' with whatever is being summed over (items for a class posterior, examinees for
#' a field posterior), so on real data the exponents run into thousands, and
#' clipping them at `exp(700)` silently collapses every entry above the clip onto
#' the same value. Two fields differing by a factor of `exp(400)` came out equally
#' likely (fixed 2026-07-27).
#'
#' @param x numeric matrix; rows are normalised independently
#' @return matrix of the same shape whose rows sum to 1
#' @noRd
row_softmax <- function(x) {
  x_max <- do.call(pmax.int, as.data.frame(x))
  e <- exp(x - x_max)
  return(e / rowSums(e))
}

#' @title Build a field/rank confirmatory membership matrix
#' @description
#' Shared parser for the `conf` argument used by Biclustering()/
#' Biclustering.nominal()/Biclustering.ordinal()/LDB() for confirmatory
#' (test-equating) analysis. Accepts either a vector of per-item field
#' assignments (converted to a 0/1 membership matrix) or an already-built
#' 0/1 membership matrix/data.frame (validated and coerced to a plain
#' matrix). Any other input, including `NULL`, is treated as an error;
#' callers for which `conf = NULL` is a valid "exploratory" mode must
#' check `is.null(conf)` themselves before calling this.
#' @param conf A vector or matrix/data.frame describing field/rank
#' membership; see the `conf` parameter of [Biclustering].
#' @param nitems Number of items, used to validate `conf`'s size.
#' @return A 0/1 membership matrix (items x fields)
#' @noRd
build_conf_mat <- function(conf, nitems) {
  if (is.vector(conf)) {
    # check size
    if (length(conf) != nitems) {
      stop("conf vector size does NOT match with data.")
    }
    conf_mat <- matrix(0, nrow = nitems, ncol = max(conf))
    for (i in seq_len(NROW(conf_mat))) {
      conf_mat[i, conf[i]] <- 1
    }
  } else if (is.matrix(conf) || is.data.frame(conf)) {
    if (NROW(conf) != nitems) {
      stop("conf matrix size does NOT match with data.")
    }
    # coerce before validating: `%in%` on a data.frame compares whole
    # columns, so a valid 0/1 data.frame would be rejected otherwise
    conf <- as.matrix(conf)
    if (any(!conf %in% c(0, 1))) {
      stop("The conf matrix should only contain 0s and 1s.")
    }
    if (any(rowSums(conf) > 1)) {
      stop("The row sums of the conf matrix must be equal to 1.")
    }
    conf_mat <- as.matrix(conf)
  } else {
    stop("conf matrix is not set properly.")
  }
  conf_mat
}

#' @title Biclustering and Ranklustering Analysis
#' @description
#' Performs biclustering, ranklustering, or their confirmatory variants on binary response data.
#' These methods simultaneously cluster both examinees and items into homogeneous groups
#' (or ordered ranks for ranklustering). The analysis reveals latent structures and patterns
#' in the data by creating a matrix with rows and columns arranged to highlight block structures.
#' @param U Either an object of class "exametrika" or raw data. When raw data is given,
#' it is converted to the exametrika class with the \code{\link{dataFormat}} function.
#' @param ... Additional arguments passed to specific methods.
#'
#' @return An object of class "exametrika" and "Biclustering" containing:
#' \describe{
#'  \item{model}{Model type indicator (1 for biclustering, 2 for ranklustering)}
#'  \item{msg}{A character string indicating the model type. }
#'  \item{mic}{Logical value indicating whether monotonicity constraint was applied}
#'  \item{estimation}{Binary and ordinal data. The estimator of the Ranklustering,
#'    \code{"isotonic"} or \code{"GTM"}; \code{NA} for plain Biclustering.}
#'  \item{testlength}{Number of items in the test}
#'  \item{nobs}{Number of examinees in the dataset}
#'  \item{n_class}{Number of latent classes/ranks specified}
#'  \item{n_field}{Number of latent fields specified}
#'  \item{n_cycle}{Number of EM iterations performed}
#'  \item{converge}{Logical value indicating whether the algorithm converged within maxiter iterations}
#'  \item{LFD}{Latent Field Distribution - counts of items assigned to each field}
#'  \item{LRD/LCD}{Latent Rank/Class Distribution - counts of examinees assigned to each class/rank}
#'  \item{FRP}{For binary data, the Bicluster (Rankluster) Reference Matrix of
#'    Shojima (2022), an nfld x ncls matrix of correct-response probabilities;
#'    each row, read along the classes/ranks, is the Field Reference Profile
#'    of that field. For ordinal, nominal and rated data, the same array as
#'    \code{BCRM}, kept for compatibility; use \code{BCRM}. See Details.}
#'  \item{BCRM}{Ordinal, nominal and rated data (since 2.4.0). The Bicluster
#'    Category Reference Matrix, an nfld x ncls x maxQ array: element
#'    \[f, c, q\] is the probability that a member of class/rank c chooses
#'    category q on an item of field f, and it sums to 1 over q. For ordinal
#'    data it is the difference of the \code{BBRM}.}
#'  \item{FieldFRP}{Rated data only. The binary Field Reference Profile of the
#'    correct responses (nfld x ncls), the counterpart of \code{FRP} for binary
#'    data.}
#'  \item{BBRM}{Ordinal data only (since 2.4.0). The Bicluster Boundary
#'    Reference Matrix, an nfld x ncls x (maxQ + 1) array of upper-cumulative
#'    probabilities \eqn{P_f(X \ge q \mid c)}; the first slice is 1 and the
#'    last is 0, and \code{FRP[f, c, q] = BBRM[f, c, q] - BBRM[f, c, q + 1]}.
#'    The order restriction of \code{estimation = "isotonic"} is imposed on
#'    it. The third dimension is named by the raw response codes, as in
#'    \code{RankUpShift}.}
#'  \item{CategoryShift}{Nominal and ordinal data only. The amount added to
#'    every category code to make the codes start at 1; used by
#'    [predict.exametrika()].}
#'  \item{FRPIndex}{Field Reference Profile indices (Kumagai, 2007) -- data.frame with 6 columns:
#'    \describe{
#'      \item{Alpha}{Maximum-slope location: class transition where the largest increase occurs}
#'      \item{A}{Maximum slope: largest consecutive-class difference in the profile}
#'      \item{Beta}{Location parameter: class whose FRP value is closest to 0.5}
#'      \item{B}{FRP value at the Beta position}
#'      \item{Gamma}{Non-monotonicity ratio: proportion of class transitions that decrease}
#'      \item{C}{Monotonicity violation: sum of negative consecutive-class differences (C=0 means perfectly monotone)}
#'    }
#'    For binary data, computed directly from the FRP matrix (correct response rates).
#'    For ordinal data, computed from normalized expected scores: (E\[score\]-1)/(maxQ-1),
#'    which maps expected scores from \[1, maxQ\] to \[0, 1\] for comparability with the binary case.
#'    Not computed for nominal data (no natural category ordering).}
#'  \item{TRP}{Test Reference Profile - expected score for examinees in each class/rank.
#'    For ordinal data it is computed from the model since 2.2.0 (the sum over
#'    fields of field size times the field expected score), as for binary data,
#'    so SOAC and WOAC judge the estimates.}
#'  \item{TRP_empirical}{Ordinal data only. The same profile from the data: the
#'    mean observed score of the members of each class/rank, summed over fields.
#'    Its departure from \code{TRP} shows how far the model is from the data.
#'    Since 2.2.0.}
#'  \item{RankUpShift}{Ordinal Ranklustering only (since 2.3.0). An array of
#'    rank step x field x category boundary: for the step from rank c to rank
#'    c + 1, the increase of the probability of answering category b or above
#'    in the field, \eqn{P_f(X \ge b \mid c + 1) - P_f(X \ge b \mid c)} (the
#'    step of \code{BBRM} between adjacent ranks). It shows
#'    which boundary of which field moves when a respondent goes up one rank.
#'    The boundaries are named by the raw response codes. Non-negative under
#'    the isotonic estimation (values within the solver's tolerance of 1e-6
#'    below zero are set to 0); a negative entry under GTM is an order
#'    violation. Drawn by \code{plot(type = "RankUpShift")}.}
#'  \item{CMD/RMD}{Class/Rank Membership Distribution - sum of membership probabilities across examinees}
#'  \item{FieldMembership}{Matrix showing the probabilities of each item belonging to each field}
#'  \item{ClassMembership}{Matrix showing the probabilities of each examinee belonging to each class/rank}
#'  \item{mixing}{Which weights were estimated: \code{"equal"} (none), \code{"class"} or \code{"rank"}, \code{"field"}, or \code{"both"}.}
#'  \item{ClassWeight}{The class weights used in the fit: \eqn{1/C} each, or the estimated mixing proportions.}
#'  \item{FieldWeight}{The field weights used in the fit: \eqn{1/F} each, or the estimated mixing proportions. Since 2.4.0.}
#'  \item{SmoothedMembership}{Matrix of smoothed class membership probabilities after filtering}
#'  \item{FieldEstimated}{Vector of the most likely field assignments for each item}
#'  \item{ClassEstimated}{Vector of the most likely class/rank assignments for each examinee}
#'  \item{Students}{Data frame containing membership probabilities and classification information for each examinee.
#'    For Ranklustering (binary, rated, and ordinal since 2.3.0) it also holds the
#'    rank-up odds (membership of the next rank up over that of the estimated rank)
#'    and the rank-down odds; \code{plot(type = "RankOdds")} draws them for ordinal data.}
#'  \item{FieldAnalysis}{Matrix showing field analysis results with item-level information}
#'  \item{BFRP}{Ordinal data only. The expected score of each field in each
#'    class/rank (nfld x ncls), a list of \code{Weighted} (membership-weighted)
#'    and \code{Observed} (mean observed score of the members).}
#'  \item{quasiFRP}{Rated data only. The correct response rate of each item in
#'    each class/rank (nitems x ncls).}
#'  \item{TestFitIndices}{Model fit indices for evaluating the quality of the clustering solution.
#'    For rated data this is the binary (correct/incorrect) layer. For ordinal
#'    data the benchmark has one group per response pattern; when almost every
#'    pattern is unique it is no yardstick, and NFI to RMSEA are \code{NA}.
#'    AIC, BIC and CAIC still compare models on the same data.}
#'  \item{TestFitIndicesScore}{Ordinal data only. Fit indices against a benchmark
#'    that groups the respondents by total score, as for binary data; see the
#'    section on total-score groups in Details. Since 2.4.0.}
#'  \item{TestFitIndices_nominal}{Rated data only. The fit indices of the nominal
#'    layer (AIC/BIC/CAIC only). The variational quantities of that layer are
#'    returned as \code{log_lik_nominal}, \code{elbo_nominal},
#'    \code{log_lik_marginal_nominal}, \code{entropy_nominal} and
#'    \code{ICL_nominal}; rated fits do not return the plain \code{elbo},
#'    \code{log_lik_marginal}, \code{entropy} and \code{ICL}, and because
#'    \code{$} matches names partially, \code{fit$elbo} silently returns
#'    \code{elbo_nominal}.}
#'  \item{log_lik}{Log-likelihood the fit indices are built on. For binary data this is
#'    the expected log-likelihood of the reference implementation; for nominal and
#'    ordinal data it is the evidence lower bound (\code{elbo}) since 2.2.0. Rated
#'    data report the binary layer here and the nominal layer with the suffix
#'    \code{_nominal}.}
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
#'  \item{BIC_elbo}{\code{-2 * elbo + k * log(nobs)}, a BIC built on the evidence
#'    lower bound (smaller is better). Since 2.3.0.}
#'  \item{ICL_exact, ICL_exact_se, ICL_exact_status}{The exact ICL (since 2.3.0), see
#'    \code{\link{LCA}}: block parameters integrated out under the
#'    Dirichlet (Beta) prior, memberships at the hard assignment, class
#'    weights of the model and field weights 1/F. For isotonic Ranklustering
#'    the rank order of every field enters as its posterior-to-prior
#'    probability ratio (Monte Carlo); \code{NA} for the GTM estimation.}
#'  \item{init, init_selected, init_elbo}{Binary and ordinal data. The
#'    \code{init} requested, the start whose fit is returned, and the ELBO
#'    reached from each start that was run (\code{NA} for a random start
#'    dropped after its short run). Since 2.2.0 for ordinal data and 2.4.0
#'    for binary data.}
#'  \item{SOACflg}{Logical flag indicating whether Strongly Ordinal Alignment Condition is satisfied}
#'  \item{WOACflg}{Logical flag indicating whether Weakly Ordinal Alignment Condition is satisfied}
#' }
#'
#' @details
#' Biclustering simultaneously clusters both rows (examinees) and columns (items) of a data matrix.
#' Unlike traditional clustering that groups either rows or columns, biclustering identifies
#' submatrices with similar patterns. Ranklustering is a variant that imposes an ordinal
#' structure on the classes, making it suitable for proficiency scaling.
#'
#' The algorithm uses an Expectation-Maximization approach to iteratively estimate:
#' 1. Field membership of items (which items belong to which fields)
#' 2. Class/rank membership of examinees (which examinees belong to which classes)
#' 3. Field Reference Profiles (probability patterns for each field-class combination)
#'
#' \strong{Reference matrices for binary and polytomous data.} The estimated
#' probabilities form a reference matrix; a row of it, read along the
#' classes/ranks, is a profile. For binary data these are the terms of
#' Shojima (2022): the Bicluster (Rankluster) Reference Matrix, returned as
#' \code{FRP}, whose rows are the Field Reference Profiles. Polytomous data
#' are not covered by the book; exametrika extends the reference matrix in
#' its own terms:
#' \tabular{llll}{
#'   \strong{Data} \tab \strong{Element} \tab \strong{Size} \tab \strong{Content} \cr
#'   binary \tab \code{FRP} (Bicluster Reference Matrix) \tab F x C \tab P(correct) \cr
#'   ordinal, nominal, rated \tab \code{BCRM} (Bicluster Category Reference Matrix) \tab F x C x Q \tab P(X = q) \cr
#'   ordinal \tab \code{BBRM} (Bicluster Boundary Reference Matrix) \tab F x C x (Q + 1) \tab P(X >= q) \cr
#' }
#' For polytomous data a field gives a C x Q table, not a single line, so its
#' profiles are drawn from the BCRM: \code{plot(type = "FRP")} shows the
#' expected score of each field along the classes/ranks and
#' \code{plot(type = "FCRP")} the category probabilities. \code{FRP} is
#' returned for polytomous data only for compatibility (the same array as
#' \code{BCRM}).
#'
#' \strong{Fit against total-score groups (ordinal data).} For binary data the
#' benchmark model groups the respondents by total score, at most J + 1 groups
#' for J items, and gives every item a free response rate in each group.
#' \code{TestFitIndicesScore} carries this over to ordinal data. Category k of
#' an item with Q categories scores k/Q, so that items with different numbers of
#' categories weigh the same (with five categories, 0.2, 0.4, ..., 1). The sum
#' of these scores is cut into J + 1 groups (up to 0, up to 1, ..., up to J), and
#' every item has free category probabilities in each group. The lowest category
#' scores 1/Q rather than 0, so the lowest groups are always empty; empty groups
#' are not counted (\code{n_group}). Q is the highest category observed on the
#' item. With missing responses the sum is J times the mean score of the items
#' answered. As for binary data, the model enters
#' with its expected log-likelihood given the memberships, not with the ELBO,
#' because the benchmark is told the group of every respondent. The indices
#' describe how well one model fits. They keep rising as classes and fields are
#' added, so they must not be used to choose their numbers; use
#' \code{BIC_elbo} or \code{ICL} for that. Nor do the usual cutoffs apply: with
#' few items, or classes that lie close together, CFI stays below 1 even for
#' the true model (about .70 to .86 with 6 items and .85 to .94 with 20 in
#' simulated four-category data; lower still for binary data and its
#' \code{TestFitIndices}). Compare models fitted to the same data.
#' \code{\link{add_M2}} gives a fit that needs no benchmark.
#'
#' The confirmatory option allows for pre-specified field assignments, which is useful
#' when there is prior knowledge about item groupings or for testing hypothesized structures.
#'
#' @references
#' Shojima, K. (2012). Biclustering of binary data matrices using bilinear models.
#' Behaviormetrika, 39(2), 161-178.
#'
#' @export

Biclustering <- function(U, ...) {
  UseMethod("Biclustering")
}

#' @rdname Biclustering
#' @param na Values to be treated as missing values.
#' @param Z Missing indicator matrix of type matrix or data.frame. 1 indicates observed values, 0 indicates missing values.
#' @param w Item weight vector.
#' @param ... Additional arguments passed to specific methods.
#'
#' @export
#'
Biclustering.default <- function(U, na = NULL, Z = NULL, w = NULL, ...) {
  if (inherits(U, "exametrika")) {
    if (U$response.type == "binary") {
      return(Biclustering.binary(U, ...))
    } else if (U$response.type == "ordinal") {
      return(Biclustering.ordinal(U, ...))
    } else if (U$response.type == "rated") {
      return(Biclustering.rated(U, ...))
    } else if (U$response.type == "nominal") {
      return(Biclustering.nominal(U, ...))
    }
  }

  U <- dataFormat(U, na = na, Z = Z, w = w)
  Biclustering(U, ...)
}


#' @rdname Biclustering
#' @param ncls Number of latent classes/ranks to identify (between 2 and 20).
#' @param nfld Number of latent fields (item clusters) to identify.
#' @param method Analysis method to use (character string):
#'   * "B" or "Biclustering": Standard biclustering (default)
#'   * "R" or "Ranklustering": Ranklustering with ordered class structure
#' @param estimation Estimation method for the Field Reference Profiles under
#'   Ranklustering (`method = "R"`); ignored for plain Biclustering, whose
#'   classes are unordered:
#'   * "isotonic": order-restricted estimation, imposing the rank ordering
#'     directly in the M-step (default). For binary data this is a weighted
#'     pool-adjacent-violators step, which under the default flat prior is the
#'     exact order-restricted MLE (Ayer et al. 1955); for ordinal data it is
#'     the stochastic-order-restricted multinomial MAP, reduced to an MLE by
#'     treating counts plus Dirichlet pseudocounts as data (El Barmi &
#'     Dykstra 1994) and solved by an interior point method. Ranks pooled by
#'     the restriction get exactly the same boundary probability, and AIC,
#'     BIC and the other indices count each pooled block once.
#'   * "GTM": the original filter-based smoothing of Shojima (2012).
#' @param conf Confirmatory parameter for pre-specified field assignments. Can be either:
#'   * A vector with items and corresponding fields in sequence
#'   * A field membership profile matrix (items x fields) with 0/1 values
#'   * NULL (default) for exploratory analysis where field memberships are estimated
#' @param conf_class Confirmatory parameter for pre-specified class assignments
#'   on the respondent side. Mirrors `conf` but operates on classes. Can be:
#'   * A vector with respondents and corresponding class indices
#'   * A class membership profile matrix (respondents x classes) with 0/1 values
#'   * NULL (default) for exploratory class estimation
#'   When supplied, class memberships are held fixed during EM. For Ranklustering
#'   (`method = "R"`), the neighbour-smoothing step is skipped because smoothing
#'   pre-specified labels would defeat the purpose of fixing them.
#' @param mic Logical; if TRUE, forces Field Reference Profiles to be monotonically
#' increasing. Default is FALSE.
#' @param maxiter Maximum number of EM algorithm iterations. Default is 1000.
#' @param verbose Logical; if TRUE, displays progress during estimation. Default is FALSE.
#' @param mixing Which mixing weights are estimated from the data. The weights
#'   not named are fixed at equal shares, the model of Shojima (2022).
#'   \describe{
#'     \item{\code{"equal"}}{(default) none: every class at \eqn{1/C} and
#'       every field at \eqn{1/F}.}
#'     \item{\code{"class"}, \code{"rank"}}{the shares of the respondents in
#'       the classes or ranks. The two names mean the same; the fit reports
#'       the one that suits \code{method}.}
#'     \item{\code{"field"}}{the shares of the items in the fields (since
#'       2.4.0).}
#'     \item{\code{"both"}}{classes or ranks, and fields (since 2.4.0).}
#'   }
#'   An estimated weight is the mean membership of its class or field, and is
#'   returned in \code{ClassWeight} or \code{FieldWeight}. It matters when the
#'   classes, or the fields, are likely to differ much in size; see
#'   \code{\link{LCA}}. The \eqn{C - 1} class weights are penalised with
#'   \eqn{\log n} like every other parameter. The \eqn{F - 1} field weights
#'   are estimated from the \eqn{J} items however many respondents there are,
#'   so BIC, CAIC, \code{BIC_elbo} and \code{ICL} charge them \eqn{\log J}. A
#'   field that runs empty keeps a weight near zero and rarely fills again;
#'   \code{GridSearch()} sets such solutions aside. With \code{conf} or
#'   \code{conf_class} the weights are the given shares. \code{M2()} counts
#'   the class weights as parameters, but takes the field partition as given
#'   and does not count the field weights. The value \code{"estimate"} of
#'   2.3.0 means \code{"class"} or \code{"rank"}; it is deprecated and will be
#'   removed in 3.0.0.
#' @param beta1 Beta distribution parameter 1 for prior density of field reference matrix. Default is 1.
#' @param beta2 Beta distribution parameter 2 for prior density of field reference matrix. Default is 1.
#' @param ... Additional arguments passed to specific methods.
#'
#' @examples
#' \donttest{
#' # Perform Biclustering with Binary method (B)
#' # Analyze data with 5 fields and 6 classes
#' result.Bi <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "B")
#'
#' # Perform Biclustering with Rank method (R)
#' # Store results for further analysis and visualization
#' result.Rank <- Biclustering(J35S515, nfld = 5, ncls = 6, method = "R")
#'
#' # Display the Bicluster Reference Matrix (BRM) as a heatmap
#' plot(result.Rank, type = "Array")
#'
#' # Plot Field Reference Profiles (FRP) in a 2x3 grid
#' # Shows the probability patterns for each field
#' plot(result.Rank, type = "FRP", nc = 2, nr = 3)
#'
#' # Plot Rank Membership Profiles (RMP) for students 1-9 in a 3x3 grid
#' # Shows posterior probability distribution of rank membership
#' plot(result.Rank, type = "RMP", students = 1:9, nc = 3, nr = 3)
#'
#' # Example of confirmatory analysis with pre-specified fields
#' # Assign items 1-10 to field 1, 11-20 to field 2, etc.
#' field_assignments <- c(rep(1, 10), rep(2, 10), rep(3, 15))
#' result.Conf <- Biclustering(J35S515, nfld = 3, ncls = 5, conf = field_assignments)
#' }
#' @export
Biclustering.binary <- function(U,
                                ncls = 2, nfld = 2,
                                method = "B",
                                estimation = "isotonic",
                                conf = NULL,
                                conf_class = NULL,
                                mic = FALSE,
                                maxiter = 1000,
                                verbose = FALSE,
                                beta1 = 1,
                                beta2 = 1,
                                init = c("auto", "quantile", "ward", "dual", "legacy"),
                                nstart = 10,
                                seed = 1,
                                mixing = c("equal", "class", "rank", "field", "both"),
                                ...) {
  warn_unused_dots(list(...), "Biclustering")
  mixing <- resolve_mixing(mixing, method)
  estimate_w <- mixing %in% c("class", "rank", "both")
  estimate_v <- mixing %in% c("field", "both")
  init <- match.arg(init)
  tmp <- U
  U <- tmp$U * tmp$Z
  testlength <- NCOL(tmp$U)
  nobs <- NROW(tmp$U)
  const <- .Machine$double.eps
  ret.TS <- TestStatistics(tmp)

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
  } else if (method == "BINET") {
    if (verbose) {
      message("BINET is chosen.")
    }
    model <- 3
  } else {
    stop("The method must be selected as either Biclustering or Ranklustering.")
  }

  estimation <- match.arg(estimation, c("isotonic", "GTM"))
  # The isotonic (PAVA) order restriction is meaningful only for the
  # ordered-rank model (Ranklustering); plain Biclustering classes are
  # unordered, so the estimation argument is ignored there.
  use_isotonic <- (model == 2) && (estimation == "isotonic")

  # set conf_mat for confirmatory clustering
  if (!is.null(conf)) {
    if (verbose) {
      message("Confirmatory Clustering is chosen.")
    }
    conf_mat <- build_conf_mat(conf, NCOL(tmp$U))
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

  if (model == 3) {
    zero_scorer <- ifelse(ret.TS$Min == 0, 1, 0)
    full_scorer <- ifelse(ret.TS$Max == testlength, 1, 0)
    if (ncls < zero_scorer + full_scorer + 1) {
      stop(paste(
        "The number of class must be more than ",
        zero_scorer + full_scorer + 1, "."
      ))
    }
  }

  ### Algorithm
  maxemt <- maxiter

  if (model != 2) {
    Fil <- diag(rep(1, ncls))
  } else {
    Fil <- create_filter_matrix(ncls)
  }

  # One EM run from a start (field memberships and PiFR). The cycle is the
  # reference implementation's; only the start comes from outside, so the
  # "legacy" start reproduces the fits up to 2.3.1 exactly.
  # -Inf, not -1/const = -exp(J): the old sentinel sits above the real
  # log-likelihood on short tests with many respondents, which ended the
  # loop after one cycle while reporting convergence. The first pass skips
  # the comparison instead (emt == 0).
  run_em <- function(fldmemb, PiFR, maxit = maxemt, quiet = FALSE, log_w0 = NULL,
                     log_v = rep(-log(nfld), nfld)) {
    test_log_lik <- -Inf
    old_test_log_lik <- -Inf
    emt <- 0
    ## Confirmatory Biclustering
    if (!any(is.null(conf_mat))) {
      fldmemb <- conf_mat
    }
    # For BINET
    if (model == 3) {
      if (zero_scorer == 1) {
        PiFR[, 1] <- 0
      }
      if (full_scorer == 1) {
        PiFR[, ncls] <- 1
      }
    }
    # Class weights: 1/C (Shojima, 2022), or estimated in the M-step as the
    # mean class membership (mixing = "class" or "rank", 2.3.0). Field weights
    # (log_v): 1/F, or the mean field membership (mixing = "field", 2.4.0),
    # or both. With equal weights the lines that touch log_v do not run.
    # A continued run (after a short screening run) keeps its weights.
    w <- rep(1 / ncls, ncls)
    if (!is.null(log_w0)) {
      w <- exp(log_w0)
    }
    log_w <- log(w)
    old_log_w <- log_w
    smoothed_memb <- NULL
    FLG <- TRUE
    converge <- TRUE
    while (FLG) {
      if (emt > 0 && test_log_lik - old_test_log_lik < 1e-8 * abs(old_test_log_lik)) {
        FLG <- FALSE
        break
      }
      if (emt >= maxit) {
        FLG <- FALSE
        converge <- FALSE
        break
      }
      emt <- emt + 1
      old_test_log_lik <- test_log_lik
      csr <- (tmp$Z * tmp$U) %*% fldmemb
      fsr <- (tmp$Z * (1 - tmp$U)) %*% fldmemb
      # Apply pmax only when necessary to avoid NaN/Inf
      if (any(is.nan(csr)) || any(is.infinite(csr)) || any(csr <= 0)) {
        csr <- pmax(csr, const)
      }
      if (any(is.nan(fsr)) || any(is.infinite(fsr)) || any(fsr <= 0)) {
        fsr <- pmax(fsr, const)
      }
      llsr <- csr %*% log(PiFR + const) + fsr %*% log(1 - PiFR + const)
      # minllsr <- apply(llsr, 1, min)
      # expllsr <- exp(llsr - minllsr)
      # clsmemb <- round(expllsr / rowSums(expllsr), 1e8)
      clsmemb <- row_softmax(sweep(llsr, 2, log_w, "+"))

      if (!is.null(conf_class_mat)) {
        clsmemb <- conf_class_mat
        smoothed_memb <- clsmemb
      } else if (use_isotonic) {
        # No filter smoothing; the rank ordering is imposed in the M-step by PAVA.
        smoothed_memb <- clsmemb
      } else {
        smoothed_memb <- clsmemb %*% Fil
      }

      old_log_w <- log_w
      if (estimate_w) {
        # Floor at const so that log(w) stays finite
        w <- pmax(colMeans(clsmemb), const)
        w <- w / sum(w)
        log_w <- log(w)
      }

      cjr <- t(tmp$Z * tmp$U) %*% smoothed_memb
      fjr <- t(tmp$Z * (1 - tmp$U)) %*% smoothed_memb
      # Apply pmax only when necessary to avoid NaN/Inf
      if (any(is.nan(cjr)) || any(is.infinite(cjr)) || any(cjr <= 0)) {
        cjr <- pmax(cjr, const)
      }
      if (any(is.nan(fjr)) || any(is.infinite(fjr)) || any(fjr <= 0)) {
        fjr <- pmax(fjr, const)
      }
      lljf <- cjr %*% log(t(PiFR) + const) + fjr %*% log(t(1 - PiFR) + const)

      # max_log_lljf <- apply(lljf, 1, max)
      # log_lljf_adj <- lljf - max_log_lljf
      # log_fldmemb <- log_lljf_adj - log(rowSums(exp(log_lljf_adj)))
      old_fldmemb_cycle <- fldmemb
      old_log_v <- log_v
      if (estimate_v) {
        lljf <- sweep(lljf, 2, log_v, "+")
      }
      fldmemb <- row_softmax(lljf)

      if (!any(is.null(conf_mat))) {
        fldmemb <- conf_mat
      }
      if (estimate_v) {
        log_v <- log_mean_membership(fldmemb)
      }

      cfr <- t(fldmemb) %*% t(tmp$Z * tmp$U) %*% smoothed_memb
      ffr <- t(fldmemb) %*% t(tmp$Z * (1 - tmp$U)) %*% smoothed_memb
      # Apply pmax only when necessary to avoid NaN/Inf
      if (any(is.nan(cfr)) || any(is.infinite(cfr)) || any(cfr <= 0)) {
        cfr <- pmax(cfr, const)
      }
      if (any(is.nan(ffr)) || any(is.infinite(ffr)) || any(ffr <= 0)) {
        ffr <- pmax(ffr, const)
      }
      oldPiFR <- PiFR
      oldfldmemb <- old_fldmemb_cycle
      PiFR <- (cfr + beta1 - 1) / (cfr + ffr + beta1 + beta2 - 2)
      PiFR[is.nan(PiFR)] <- 1e-16
      PiFR[is.infinite(PiFR)] <- 1e-16
      PiFR <- pmax(pmin(PiFR, 1 - 1e-16), 1e-16)
      if (model == 3) {
        if (zero_scorer == 1) {
          PiFR[, 1] <- 0
        }
        if (full_scorer == 1) {
          PiFR[, ncls] <- 1
        }
      }
      if (use_isotonic) {
        # Order restriction: weighted PAVA along the class axis of each field row,
        # weighted by the per-cell expected counts. This is the exact monotone MLE
        # under the flat prior (Ayer et al. 1955) and makes the crude `mic` sort
        # unnecessary.
        nmat_fr <- cfr + ffr
        for (f in 1:nfld) {
          PiFR[f, ] <- pava_up(PiFR[f, ], nmat_fr[f, ])$fitted
        }
      } else if (mic) {
        PiFR <- t(apply(PiFR, 1, sort))
      }
      if (any(is.nan(cfr))) {
        stop("The calculation diverged during the process. Please adjust your settings appropriately")
      }

      test_log_lik <- sum(cfr * log(PiFR + const) + ffr * log(1 - PiFR + const))
      if (estimate_w) {
        # The monitored quantity is the expected complete-data log-likelihood;
        # with estimated weights their term is added so that the weight update
        # is part of what has to increase. With equal weights the term is a
        # constant and is left out, so the stopping rule is unchanged.
        test_log_lik <- test_log_lik + sum(colSums(clsmemb) * log_w)
      }
      if (estimate_v) {
        test_log_lik <- test_log_lik + sum(colSums(fldmemb) * log_v)
      }
      if (verbose && !quiet) {
        message(
          sprintf(
            "\n%-80s",
            paste0(
              "iter ", emt, " log_lik ", format(test_log_lik, digits = 6)
            )
          ),
          appendLF = FALSE
        )
      }
      if (test_log_lik - old_test_log_lik <= 0) {
        # Roll back the field memberships together with PiFR, so the pair that
        # is returned belongs together
        PiFR <- oldPiFR
        fldmemb <- oldfldmemb
        log_w <- old_log_w
        w <- exp(log_w)
        log_v <- old_log_v
        break
      }
    }

    # Return the class posterior under the final PiFR and field memberships
    # (the last E-step used the previous cycle's values)
    if (is.null(conf_class_mat)) {
      csr <- (tmp$Z * tmp$U) %*% fldmemb
      fsr <- (tmp$Z * (1 - tmp$U)) %*% fldmemb
      if (any(is.nan(csr)) || any(is.infinite(csr)) || any(csr <= 0)) {
        csr <- pmax(csr, const)
      }
      if (any(is.nan(fsr)) || any(is.infinite(fsr)) || any(fsr <= 0)) {
        fsr <- pmax(fsr, const)
      }
      llsr <- csr %*% log(PiFR + const) + fsr %*% log(1 - PiFR + const)
      clsmemb <- row_softmax(sweep(llsr, 2, log_w, "+"))
      smoothed_memb <- if (use_isotonic) clsmemb else clsmemb %*% Fil
    }
    return(list(
      clsmemb = clsmemb, fldmemb = fldmemb, smoothed_memb = smoothed_memb,
      PiFR = PiFR, emt = emt, converge = converge, w = w, log_w = log_w,
      log_v = log_v
    ))
  }

  # The start used up to 2.3.1: fields are equal blocks of items in order of
  # the correct response rate, and PiFR a ladder common to every field.
  legacy_start <- function() {
    fld0 <- pmin(ceiling(1:testlength / (testlength / nfld)), nfld)
    crr_order <- order(crr(tmp), decreasing = TRUE)
    fld <- fld0[match(1:testlength, crr_order)]
    fldmemb <- matrix(0, nrow = testlength, ncol = nfld)
    for (i in 1:testlength) {
      fldmemb[i, fld[i]] <- 1
    }
    PiFR <- matrix(NA, nrow = nfld, ncol = ncls)
    for (i in 1:nfld) {
      for (j in 1:ncls) {
        PiFR[i, j] <- (nfld - i + j) / (nfld + ncls)
      }
    }
    return(list(fldmemb = fldmemb, PiFR = PiFR))
  }

  # Starts built from the data, shared with the polytomous fits
  # (R/00_BiclusterInit.R): a binary response is category 2 of 2, so PiFR is
  # the second slice of the block probabilities.
  Qbin <- tmp$U + 1
  Qbin[tmp$Z == 0] <- -1
  to_binary_start <- function(s) {
    PiFR <- matrix(s$BCRM[, , 2], nrow = nfld, ncol = ncls)
    if (use_isotonic) {
      for (f in 1:nfld) {
        PiFR[f, ] <- pava_up(PiFR[f, ], rep(1, ncls))$fitted
      }
    }
    return(list(fldmemb = s$fldmemb, PiFR = PiFR))
  }

  # BINET keeps the reference start (cross-validated against Mathematica)
  if (model == 3) {
    init <- "legacy"
  }
  starts <- list()
  if (init %in% c("auto", "legacy")) {
    starts$legacy <- legacy_start()
  }
  if (init %in% c("auto", "quantile", "ward")) {
    starts <- c(starts, lapply(
      bicl_init_starts(Qbin, tmp$Z, ncls, nfld, 2, init, conf_mat, conf_class_mat),
      to_binary_start
    ))
  }
  if (init %in% c("auto", "dual")) {
    # With conf the fields are given, and this start would repeat "quantile"
    fld_dual <- if (is.null(conf_mat)) {
      bicl_init_field_dual(tmp$U, tmp$Z, nfld, seed)
    } else {
      NULL
    }
    if (!is.null(fld_dual)) {
      cls_dual <- if (!is.null(conf_class_mat)) {
        max.col(conf_class_mat, ties.method = "first")
      } else {
        bicl_init_class_quantile(Qbin, tmp$Z, ncls)
      }
      starts$dual <- to_binary_start(bicl_init_from_partition(
        Qbin, tmp$Z, cls_dual, fld_dual, ncls, nfld, 2
      ))
    } else if (init == "dual") {
      message("init = \"dual\": not available for these data or with conf; using \"quantile\".")
      starts <- lapply(
        bicl_init_starts(Qbin, tmp$Z, ncls, nfld, 2, "quantile", conf_mat, conf_class_mat),
        to_binary_start
      )
    }
  }
  if (init == "auto" && nstart > 0 && is.null(conf_class_mat)) {
    starts <- c(starts, lapply(
      bicl_init_random_starts(Qbin, tmp$Z, ncls, nfld, 2, nstart, seed, conf_mat),
      to_binary_start
    ))
  }

  fit_elbo <- function(f) {
    e <- vb_fit_block_binary(tmp$U, tmp$Z, f$clsmemb, f$fldmemb, f$PiFR, 0, const,
      log_prior = f$log_w, log_prior_field = if (estimate_v) f$log_v else NULL
    )$elbo
    return(if (is.finite(e)) e else -Inf)
  }
  # As in the ordinal fit: the data-based starts run to convergence, the
  # random ones are screened by a short run and only the best few continue
  # (the dropped ones report NA in init_elbo).
  short_iter <- getOption("exametrika.bicl_short_iter", 100L)
  nkeep <- getOption("exametrika.bicl_nkeep", 3L)
  is_random <- startsWith(names(starts), "random")
  init_elbo <- stats::setNames(rep(NA_real_, length(starts)), names(starts))
  fits <- vector("list", length(starts))
  for (i in which(!is_random)) {
    if (verbose && length(starts) > 1) {
      message("\nStart: ", names(starts)[i])
    }
    fits[[i]] <- run_em(starts[[i]]$fldmemb, starts[[i]]$PiFR)
  }
  if (any(is_random)) {
    ri <- which(is_random)
    # Neither the screening run nor its continuation may exceed maxiter
    short_cap <- min(short_iter, maxemt)
    short <- lapply(starts[ri], function(s) {
      return(run_em(s$fldmemb, s$PiFR, maxit = short_cap, quiet = TRUE))
    })
    top <- order(-vapply(short, fit_elbo, numeric(1)))[seq_len(min(nkeep, length(ri)))]
    for (k in top) {
      f <- short[[k]]
      if (f$converge || f$emt >= maxemt) {
        fits[[ri[k]]] <- f
        next
      }
      g <- run_em(f$fldmemb, f$PiFR,
        maxit = maxemt - f$emt, quiet = TRUE,
        log_w0 = f$log_w, log_v = f$log_v
      )
      g$emt <- g$emt + f$emt
      fits[[ri[k]]] <- g
    }
  }
  keep <- which(!vapply(fits, is.null, logical(1)))
  init_elbo[keep] <- vapply(fits[keep], fit_elbo, numeric(1))
  # Keep the start with the largest ELBO (ties to the first listed, so that
  # "legacy" wins a tie and the earlier fit is kept)
  init_selected <- names(starts)[which.max(init_elbo)]
  best <- fits[[which.max(init_elbo)]]
  clsmemb <- best$clsmemb
  fldmemb <- best$fldmemb
  smoothed_memb <- best$smoothed_memb
  PiFR <- best$PiFR
  emt <- best$emt
  converge <- best$converge
  w <- best$w
  log_w <- best$log_w
  log_v <- best$log_v
  if (!converge) {
    message("\nReached the maximum number of iterations.")
    message("Warning: Algorithm may not have converged. Interpret results with caution.")
  }


  # Ensure proper line termination after verbose output
  if (verbose) {
    message("")
  }

  #### OUTPUT

  cls <- apply(clsmemb, 1, which.max)
  fld <- apply(fldmemb, 1, which.max)
  check_empty_fields(fld, nfld)
  flddist <- map_count(fldmemb)
  clsdist <- map_count(clsmemb)
  TRP <- colSums(PiFR * flddist)
  StudentRank <- clsmemb
  rownames(StudentRank) <- tmp$ID
  if (model == 2) {
    RU <- ifelse(cls + 1 > ncls, NA, cls + 1)
    RD <- ifelse(cls - 1 < 1, NA, cls - 1)
    RUO <- StudentRank[cbind(1:nobs, RU)] / StudentRank[cbind(1:nobs, cls)]
    RDO <- StudentRank[cbind(1:nobs, RD)] / StudentRank[cbind(1:nobs, cls)]
    StudentRank <- cbind(StudentRank, cls, RUO, RDO)
    colnames(StudentRank) <- c(
      paste("Membership", 1:ncls), "Estimate",
      "Rank-Up Odds", "Rank-Down Odds"
    )
  } else {
    StudentRank <- cbind(StudentRank, cls)
    colnames(StudentRank) <- c(
      paste("Membership", 1:ncls), "Estimate"
    )
  }

  if (model == 2) {
    msg1 <- "Rank"
  } else {
    msg1 <- "Class"
  }
  FRP <- PiFR
  colnames(FRP) <- paste0(msg1, 1:ncls)
  rownames(FRP) <- paste0("Field", 1:nfld)
  colnames(fldmemb) <- paste0("Field", 1:nfld)
  rownames(clsmemb) <- tmp$ID
  colnames(clsmemb) <- paste0(msg1, 1:ncls)

  FRPIndex <- IRPindex(FRP)

  TRPlag <- TRP[2:ncls]
  TRPmic <- sum(TRPlag[1:(ncls - 1)] - TRP[1:(ncls - 1)] < 0, na.rm = TRUE)
  FRPmic <- sum(abs(FRPIndex$C))
  SOACflg <- WOACflg <- FALSE
  if (TRPmic == 0) {
    WOACflg <- TRUE
    if (FRPmic == 0) {
      SOACflg <- TRUE
    }
  }
  if (verbose) {
    if (SOACflg && WOACflg) {
      message("\nStrongly ordinal alignment condition was satisfied.")
    }
    if (!SOACflg && WOACflg) {
      message("\nWeakly ordinal alignment condition was satisfied.")
    }
  }

  ### Model Fit
  cfr <- t(fldmemb) %*% t(tmp$Z * tmp$U) %*% clsmemb
  ffr <- t(fldmemb) %*% t(tmp$Z * (1 - tmp$U)) %*% clsmemb
  test_log_lik <- sum(cfr * log(PiFR + const) + ffr * log(1 - PiFR + const))
  if (use_isotonic) {
    # Shape-restricted df = total number of PAVA blocks across field rows.
    nparam <- sum(apply(PiFR, 1, function(r) length(unique(round(r, 10)))))
  } else {
    nparam <- ifelse(model == 1, ncls * nfld, sum(diag(Fil)) * nfld)
  }
  FitIndices <- TestFit(tmp$U, tmp$Z, test_log_lik, nparam)
  # Estimated class weights are C - 1 parameters of the test
  n_weight_params <- if (estimate_w) ncls - 1 else 0
  FitIndices <- charge_test_params(FitIndices, n_weight_params, nobs)
  # and estimated field weights F - 1, on the scale of the items
  n_field_params <- if (estimate_v) nfld - 1 else 0
  FitIndices <- charge_field_params(FitIndices, n_field_params, nobs, testlength)
  # Variational quantities, reported alongside. The log_lik above and the fit
  # indices built on it keep the reference implementation's expected
  # log-likelihood; elbo adds the posterior entropies and the class/field
  # prior constants to it. See R/00_VariationalFit.R.
  vb <- vb_fit_block_binary(tmp$U, tmp$Z, clsmemb, fldmemb, PiFR, nparam, const,
    log_prior = log_w, n_weight_params = n_weight_params,
    log_prior_field = if (estimate_v) log_v else NULL, n_field_params = n_field_params
  )
  # Exact ICL (see R/00_ExactICL.R): Biclustering blocks are unordered;
  # isotonic Ranklustering carries the rank order as its prior; GTM has none.
  if (model == 1 || use_isotonic) {
    icl_ex <- icl_exact(binary_indicator_array(tmp$U, tmp$Z), clsmemb, fldmemb,
      alpha = c(beta2, beta1), ncat = rep(2, nfld), log_prior_cls = log_w,
      ordered = use_isotonic, log_prior_fld = if (estimate_v) log_v else NULL
    )
  } else {
    icl_ex <- list(ICL_exact = NA_real_, ICL_exact_se = NA_real_, ICL_exact_status = NA_character_)
  }

  ### Field Analysis
  crr <- crr(tmp)
  fieldAnalysis <- as.data.frame(fldmemb)
  fieldAnalysis <- cbind(crr, fld, fieldAnalysis)
  colnames(fieldAnalysis) <- c("CRR", "LFE", paste0("Field", 1:nfld))
  fieldAnalysis <- fieldAnalysis[order(fieldAnalysis$CRR, decreasing = TRUE), ]
  fieldAnalysis <- fieldAnalysis[order(fieldAnalysis$LFE), ]
  rownames_tmp <- rownames(fieldAnalysis)
  fieldAnalysis <- matrix(as.numeric(as.matrix(fieldAnalysis)), ncol = NCOL(fieldAnalysis), nrow = NROW(fieldAnalysis))
  colnames(fieldAnalysis) <- c("CRR", "LFE", paste0("Field", 1:nfld))
  rownames(fieldAnalysis) <- rownames_tmp

  msg <- ifelse(model == 1, "Class", "Rank")
  ret <- structure(list(
    model = model,
    mic = mic,
    estimation = if (model == 2) estimation else NA_character_,
    msg = msg,
    converge = converge,
    U = U,
    testlength = testlength,
    nobs = nobs,
    n_class = ncls, # New naming convention
    n_field = nfld, # New naming convention
    n_cycle = emt, # New naming convention
    LFD = flddist,
    LRD = clsdist,
    LCD = clsdist,
    FRP = FRP,
    FRPIndex = FRPIndex,
    TRP = TRP,
    CMD = colSums(clsmemb),
    RMD = colSums(clsmemb),
    FieldMembership = fldmemb,
    ClassMembership = clsmemb,
    SmoothedMembership = smoothed_memb,
    mixing = mixing,
    ClassWeight = w,
    # log class weights, read by predict() (see pred_ll_bicl_binary)
    LogPrior = log_w,
    FieldWeight = if (estimate_v) exp(log_v) else rep(1 / nfld, nfld),
    FieldEstimated = fld,
    ClassEstimated = cls,
    Students = StudentRank,
    FieldAnalysis = fieldAnalysis,
    TestFitIndices = FitIndices,
    log_lik = test_log_lik,
    elbo = vb$elbo,
    log_lik_marginal = vb$log_lik_marginal,
    entropy = vb$entropy,
    ICL = vb$ICL,
    BIC_elbo = vb$BIC_elbo,
    ICL_exact = icl_ex$ICL_exact,
    ICL_exact_se = icl_ex$ICL_exact_se,
    ICL_exact_status = icl_ex$ICL_exact_status,
    init = init,
    init_selected = init_selected,
    init_elbo = init_elbo,
    SOACflg = SOACflg,
    WOACflg = WOACflg
  ), class = c("exametrika", "Biclustering"))
  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = msg)
  return(ret)
}
