#' @title Exact Structure Learning for BNM under an Item Order
#' @description
#' Finds the DAG with the smallest BIC among all DAGs whose edges point from
#' earlier to later items in a given item order, with at most `maxParents`
#' parents per item. The result is the exact optimum over the same search
#' space that [BNM_GA()] and [BNM_PBIL()] explore by random search.
#' @details
#' **What is searched.** [BNM_GA()] and [BNM_PBIL()] sort the items by their
#' correct response rate (easiest first) and only consider edges from an
#' earlier item to a later one (the upper triangle of the adjacency matrix),
#' with at most `maxParents` parents per item. `BNM_exact()` searches the same
#' space, but exhaustively instead of by a genetic algorithm.
#'
#' **Why the exhaustive search is exact and cheap.** Two facts make the
#' problem split into one small problem per item:
#' 1. The BIC of a BNM is a constant (depending on the data only) plus a sum
#'    of item-wise terms, and the term of an item depends only on that item and
#'    its own parents.
#' 2. Since parents are always taken from earlier items, no choice of parent
#'    sets can create a cycle.
#'
#' Hence, for each item, every parent set of size `0, ..., maxParents` drawn
#' from the earlier items is tried, and the one with the smallest item-wise
#' term is kept. Putting the item-wise winners together gives the DAG with the
#' smallest BIC in the search space. No random numbers are used, so the
#' result does not depend on a seed. The returned BIC is the one [BNM()]
#' computes for the selected DAG.
#'
#' **Computational cost.** With `J` items the number of parent sets tried is
#' \eqn{\sum_{m=0}^{M} \binom{J}{m+1}} for `maxParents = M`, i.e.
#' `J + choose(J, 2) + choose(J, 3)` for the default `M = 2`
#' (20,875 sets for 50 items, 166,750 for 100 items) and one more term,
#' `choose(J, 4)`, for `M = 3` (251,175 and 4,087,975). Each set costs one
#' pass over the data, so the time grows linearly in the number of
#' respondents. As a rough guide, 100 items with 5,000 respondents take tens of
#' seconds with `maxParents = 2` and several minutes with `maxParents = 3`;
#' `maxParents = 4` with 100 items is a matter of hours. A message reports the
#' number of sets before a long search starts.
#'
#' **The item order matters.** Edge directions are fixed by the item order,
#' not learned from the data. The default order is the correct response rate,
#' which depends on how the responses were scored: when a polytomous scale is
#' dichotomized, changing the cut-off of a single item can move it from the
#' end to the top of the order and reverse all of its edges. Use `order` to
#' give a substantively justified order, or `precedence` to impose only some
#' pairwise constraints.
#'
#' **Partial orders (`precedence`).** Each row `(from, to)` of `precedence`
#' requires `from` to be placed before `to`. The order actually used is the
#' base order (`order`, or the correct response rate if `order` is `NULL`)
#' changed as little as possible: items are taken one at a time, each time
#' choosing, among the items whose required predecessors are already placed,
#' the one that comes first in the base order. A constraint only fixes the
#' direction an edge would have; it does not force the edge to exist.
#' Constraints that contradict each other (a cycle) are an error. Searching
#' over all orders compatible with a partial order is not done here: it would
#' no longer split into item-wise problems (its cost grows as \eqn{2^J}), and
#' BIC cannot tell the directions of Markov-equivalent DAGs apart anyway.
#'
#' **Runners-up (`n_alt`).** With `n_alt > 1` the best `n_alt` parent sets of
#' every item are returned in `alternatives`, with the BIC difference from the
#' item's best set. Because the BIC splits into item-wise terms, the
#' difference is exactly how much the total BIC would rise if only that item's
#' parent set were swapped. Items whose best and second-best sets differ by
#' little (for example less than 2) have parents that the data do not pin
#' down.
#' @param U U is either a data class of exametrika, or raw data. When raw data is given,
#' it is converted to the exametrika class with the [dataFormat] function.
#' @param na na argument specifies the numbers or characters to be treated as missing values.
#' @param Z Z is a missing indicator matrix of the type matrix or data.frame
#' @param w w is item weight vector
#' @param maxParents Maximum number of parents per item. The default is 2.
#' `Inf` removes the limit (every subset of the earlier items is tried, which
#' is feasible only for a small number of items).
#' @param order Item order that fixes the edge directions, root side first:
#' a vector of item labels or column numbers containing every item exactly
#' once. The default `NULL` uses the correct response rate in decreasing
#' order, as [BNM_GA()] and [BNM_PBIL()] do.
#' @param precedence Optional pairwise constraints on the order: a two-column
#' matrix or data frame of item labels or column numbers, each row meaning
#' "the first item comes before the second". See Details.
#' @param n_alt Number of parent sets to report per item in `alternatives`,
#' the best one included. The default is 1 (only the selected set).
#' @param beta1 Beta distribution parameter 1 for the conditional correct
#' response rates, as in [BNM()]. The default is 1.
#' @param beta2 Beta distribution parameter 2, as in [BNM()]. The default is 1.
#' @param verbose verbose output Flag. default is FALSE
#' @return An object of class `c("exametrika", "BNM")`, the [BNM()] fit of
#' the selected DAG, with these additional elements:
#' \describe{
#'  \item{item_order}{The item order that was used (item labels, root side first).}
#'  \item{maxParents}{The parent limit that was used.}
#'  \item{n_sets}{The number of parent sets evaluated.}
#'  \item{alternatives}{A data frame with one row per item and rank:
#'   `Item`, `Rank`, `Parents` (comma-separated, `"No Parents"` for the empty
#'   set), `n_parents` and `delta_BIC` (BIC increase over the item's best set;
#'   0 for rank 1).}
#' }
#' All elements of [BNM()] (`adj`, `param`, `CCRR_table`, `TestFitIndices`,
#' ...) are present as well, so `print()`, `plot()` and the ggExametrika
#' functions work as for [BNM()].
#' @references Shojima, K. (2022). Test Data Engineering: Latent Rank Analysis,
#' Biclustering, and Bayesian Network (Behaviormetrics: Quantitative Approaches to
#' Human Behavior, 13), Springer.
#' @seealso [BNM()], [BNM_GA()], [BNM_PBIL()]
#' @importFrom utils combn
#' @examples
#' # Exact search over the correct-response-rate order (the space BNM_GA() searches)
#' fit <- BNM_exact(J5S10)
#' fit
#'
#' # Item02 must precede Item03; report the best three parent sets per item
#' fit2 <- BNM_exact(J5S10,
#'   precedence = data.frame(from = "Item02", to = "Item03"),
#'   n_alt = 3
#' )
#' fit2$item_order
#' fit2$alternatives
#' @export

BNM_exact <- function(U, na = NULL, Z = NULL, w = NULL,
                      maxParents = 2, order = NULL, precedence = NULL,
                      n_alt = 1, beta1 = 1, beta2 = 1, verbose = FALSE) {
  # data format
  if (!inherits(U, "exametrika")) {
    tmp <- dataFormat(data = U, na = na, Z = Z, w = w)
  } else {
    tmp <- U
  }
  if (tmp$response.type != "binary") {
    response_type_error(tmp$response.type, "BNM_exact")
  }

  # arguments -------------------------------------------------------------
  testlength <- NCOL(tmp$U)
  nobs <- NROW(tmp$U)
  if (length(maxParents) != 1 || is.na(maxParents) || maxParents < 0) {
    stop("maxParents must be a single non-negative number (Inf for no limit).")
  }
  maxParents <- min(maxParents, testlength - 1)
  if (maxParents != round(maxParents)) {
    stop("maxParents must be a whole number.")
  }
  maxParents <- as.integer(maxParents)
  if (length(n_alt) != 1 || is.na(n_alt) || n_alt < 1 || n_alt != round(n_alt)) {
    stop("n_alt must be a single whole number of at least 1.")
  }

  item_order <- bnm_resolve_order(tmp, order, precedence)

  # cost check
  n_sets <- sum(vapply(seq_len(testlength), function(k) {
    return(sum(choose(k - 1, 0:min(maxParents, k - 1))))
  }, numeric(1)))
  if (n_sets > 1e6) {
    message(
      "BNM_exact: evaluating ", format(n_sets, big.mark = ","),
      " parent sets (", testlength, " items, maxParents = ", maxParents,
      ", ", nobs, " respondents). This may take a while."
    )
  }

  # data for the item-wise score -------------------------------------------
  # Same counting as BNM(): a parent counts as 1 only when it is observed and
  # correct; a child cell counts as correct when U == 1 and as incorrect when
  # it is observed (Z == 1) and U == 0.
  P <- matrix(as.integer(tmp$U == 1), nrow = nobs)
  child1 <- lapply(seq_len(testlength), function(j) which(tmp$U[, j] == 1))
  child0 <- lapply(seq_len(testlength), function(j) which(tmp$Z[, j] == 1 & tmp$U[, j] != 1))
  const <- min(exp(-testlength), 1e-10)
  log_n <- log(nobs)

  # item-wise BIC term: -2 * log-likelihood + (number of observed parent patterns) * log N
  local_score <- function(j, pa) {
    m <- length(pa)
    if (m == 0) {
      code <- integer(nobs)
    } else {
      code <- as.vector(P[, pa, drop = FALSE] %*% as.integer(2^((m - 1):0)))
    }
    n1 <- tabulate(code[child1[[j]]] + 1L, nbins = 2^m)
    n0 <- tabulate(code[child0[[j]]] + 1L, nbins = 2^m)
    seen <- (n1 + n0) > 0
    n1 <- n1[seen]
    n0 <- n0[seen]
    param <- beta_posterior_mode(n1, n0 + n1, beta1, beta2)
    bounded <- pmax(pmin(param + const, 1 - const), const)
    ll <- sum(n1 * log(bounded) + n0 * log(1 - bounded), na.rm = TRUE)
    return(-2 * ll + sum(seen) * log_n)
  }

  # exhaustive search per item ---------------------------------------------
  pos <- match(item_order, tmp$ItemLabel) # column numbers in search order
  adj <- matrix(0, ncol = testlength, nrow = testlength)
  colnames(adj) <- rownames(adj) <- tmp$ItemLabel
  alt_rows <- vector("list", testlength)
  evaluated <- 0

  for (k in seq_len(testlength)) {
    j <- pos[k]
    earlier <- pos[seq_len(k - 1)]
    sets <- list(integer(0))
    for (m in seq_len(min(maxParents, k - 1))) {
      cand <- utils::combn(length(earlier), m)
      sets <- c(sets, lapply(seq_len(ncol(cand)), function(s) earlier[cand[, s]]))
    }
    scores <- vapply(sets, function(pa) local_score(j, pa), numeric(1))
    evaluated <- evaluated + length(sets)

    # ties: the smaller parent set wins (sets are generated by size)
    rank_idx <- base::order(scores, seq_along(scores))
    best <- sets[[rank_idx[1]]]
    if (length(best) > 0) {
      adj[best, j] <- 1
    }
    keep <- rank_idx[seq_len(min(n_alt, length(rank_idx)))]
    alt_rows[[k]] <- data.frame(
      Item = tmp$ItemLabel[j],
      Rank = seq_along(keep),
      Parents = vapply(sets[keep], function(pa) {
        if (length(pa) == 0) {
          return("No Parents")
        }
        return(paste(tmp$ItemLabel[sort(pa)], collapse = ", "))
      }, character(1)),
      n_parents = lengths(sets[keep]),
      delta_BIC = scores[keep] - scores[rank_idx[1]],
      stringsAsFactors = FALSE
    )
    if (verbose) {
      message(sprintf(
        "%3d/%d %s: %d parent sets, parents = %s",
        k, testlength, tmp$ItemLabel[j], length(sets), alt_rows[[k]]$Parents[1]
      ))
    }
  }

  alternatives <- do.call(rbind, alt_rows)
  rownames(alternatives) <- NULL

  ret <- BNM(tmp, adj_matrix = adj, beta1 = beta1, beta2 = beta2)
  ret$item_order <- item_order
  ret$maxParents <- maxParents
  ret$n_sets <- evaluated
  ret$alternatives <- alternatives
  return(ret)
}

#' Item order for BNM_exact(): base order plus pairwise precedence constraints
#'
#' The base order is `order` (labels or column numbers) or, if `NULL`, the
#' correct response rate in decreasing order (ties keep the column order, as
#' in BNM_GA()). Constraints are applied by a topological sort that, at every
#' step, takes the available item that comes first in the base order, so the
#' base order is changed as little as possible.
#' @return character vector of item labels, root side first
#' @noRd
bnm_resolve_order <- function(tmp, order, precedence) {
  labels <- tmp$ItemLabel
  J <- length(labels)

  to_index <- function(x, what) {
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) {
      idx <- match(x, labels)
      if (anyNA(idx)) {
        stop(what, " contains labels that are not items: ",
          paste(unique(x[is.na(idx)]), collapse = ", "), ".",
          call. = FALSE
        )
      }
    } else if (is.numeric(x)) {
      if (any(is.na(x)) || any(x != round(x)) || any(x < 1 | x > J)) {
        stop(what, " contains column numbers outside 1..", J, ".", call. = FALSE)
      }
      idx <- as.integer(x)
    } else {
      stop(what, " must be item labels or column numbers.", call. = FALSE)
    }
    return(idx)
  }

  if (is.null(order)) {
    base <- base::order(crr(tmp), decreasing = TRUE)
  } else {
    base <- to_index(order, "order")
    dup <- labels[base[duplicated(base)]]
    miss <- labels[setdiff(seq_len(J), base)]
    if (length(dup) > 0 || length(miss) > 0) {
      stop("order must contain every item exactly once.",
        if (length(dup) > 0) paste0(" Duplicated: ", paste(unique(dup), collapse = ", "), "."),
        if (length(miss) > 0) paste0(" Missing: ", paste(miss, collapse = ", "), "."),
        call. = FALSE
      )
    }
  }

  if (is.null(precedence)) {
    return(labels[base])
  }

  precedence <- as.data.frame(precedence, stringsAsFactors = FALSE)
  if (ncol(precedence) != 2) {
    stop("precedence must have two columns (from, to).", call. = FALSE)
  }
  from <- to_index(precedence[[1]], "precedence")
  to <- to_index(precedence[[2]], "precedence")
  if (any(from == to)) {
    stop("precedence has an item that must precede itself: ",
      paste(unique(labels[from[from == to]]), collapse = ", "), ".",
      call. = FALSE
    )
  }

  # repeated rows would be counted twice in indeg but released once
  pair <- unique(data.frame(from = from, to = to))
  from <- pair$from
  to <- pair$to

  # topological sort, ties broken by the base order
  rank_base <- integer(J)
  rank_base[base] <- seq_len(J)
  indeg <- tabulate(to, nbins = J)
  placed <- logical(J)
  out <- integer(0)
  for (step in seq_len(J)) {
    avail <- which(!placed & indeg == 0)
    if (length(avail) == 0) {
      stop("precedence contains a cycle among: ",
        paste(labels[which(!placed)], collapse = ", "), ".",
        call. = FALSE
      )
    }
    nxt <- avail[which.min(rank_base[avail])]
    out <- c(out, nxt)
    placed[nxt] <- TRUE
    hit <- to[from == nxt]
    indeg[hit] <- indeg[hit] - 1L
  }
  return(labels[out])
}
