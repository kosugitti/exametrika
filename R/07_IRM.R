#' @title Biclustering with Infinite Relational Model
#' @description
#'  This function performs Biclustering structure learning using the Infinite Relational Model (IRM)
#'  to automatically determine the optimal number of classes C and optimal number of
#'  fields F. It dispatches to the appropriate method based on the data type:
#'  binary, ordinal, or nominal. For binary data, see Section 7.8 in Shojima(2022).
#'  For nominal data, a Dirichlet-Multinomial collapsed Gibbs sampler is used.
#' @details
#' The classes of an IRM carry no order restriction. The number of classes is
#' given a Chinese restaurant process prior, under which classes are
#' exchangeable, so there is no counterpart of Ranklustering here
#' (\code{method = "R"} of \code{\link{Biclustering}}). For binary data the
#' classes are only relabelled after estimation, in ascending order of the
#' unweighted sum of their field probabilities, and labelled \code{Rank1},
#' \code{Rank2}, ...; this is a sorting, not a constraint, and the Test
#' Reference Profile (which weights the fields by their size) need not be
#' monotone. For ordinal data \code{mic = TRUE} relabels the classes in the
#' same cosmetic way.
#' @param U U is either a data class of exametrika, or raw data. When raw data is given,
#' it is converted to the exametrika class with the [dataFormat] function.
#' @param ... Additional arguments passed to specific methods.
#' @return An object of class "exametrika" containing the IRM results.
#' See \code{Biclustering_IRM.binary} or \code{Biclustering_IRM.nominal} for details.
#' @importFrom stats rmultinom
#' @examples
#' \donttest{
#' # Fit a Biclustering model with automatic structure learning using IRM
#' # gamma_c and gamma_f are concentration parameters for the Chinese Restaurant Process
#' result <- Biclustering_IRM(J15S500, gamma_c = 1, gamma_f = 1)
#'
#' # Display the data sorted by the estimated classes and fields
#' plot(result, type = "Array")
#'
#' # Plot Field Reference Profiles (FRP) in a 3-column grid
#' plot(result, type = "FRP", nc = 3)
#' }
#'
#' @export

Biclustering_IRM <- function(U, ...) {
  UseMethod("Biclustering_IRM")
}

#' @title Resolve the deprecated max_iter argument
#' @description
#' `Biclustering_IRM` methods took `max_iter` until v1.14.0 while the
#' `Biclustering` methods took `maxiter`. The argument was renamed to
#' `maxiter` for consistency; a `max_iter` passed through `...` is still
#' honored with a deprecation warning.
#' @param maxiter The value of the current `maxiter` argument
#' @param dots `list(...)` of the calling method
#' @return The iteration limit to use
#' @noRd
resolve_deprecated_max_iter <- function(maxiter, dots) {
  if (!is.null(dots[["max_iter"]])) {
    warning("`max_iter` is deprecated; use `maxiter` instead.", call. = FALSE)
    maxiter <- dots[["max_iter"]]
  }
  maxiter
}

#' @rdname Biclustering_IRM
#' @param na na argument specifies the numbers or characters to be treated as missing values.
#' @param Z Z is a missing indicator matrix of the type matrix or data.frame
#' @param w w is item weight vector
#' @export
Biclustering_IRM.default <- function(U, na = NULL, Z = NULL, w = NULL, ...) {
  if (inherits(U, "exametrika")) {
    if (U$response.type == "binary") {
      return(Biclustering_IRM.binary(U, ...))
    } else if (U$response.type == "ordinal") {
      return(Biclustering_IRM.ordinal(U, ...))
    } else if (U$response.type == "rated") {
      return(Biclustering_IRM.rated(U, ...))
    } else if (U$response.type == "nominal") {
      return(Biclustering_IRM.nominal(U, ...))
    }
  }

  U <- dataFormat(U, na = na, Z = Z, w = w)
  Biclustering_IRM(U, ...)
}

#' Gibbs phase of the binary IRM (R reference implementation)
#'
#' This is the original R loop of `Biclustering_IRM.binary()`, kept as the
#' reference for `irm_binary_gibbs_cpp()`. Both consume the RNG in the same
#' order, so with the same `set.seed()` they give bit-identical results.
#' The C++ version is what `Biclustering_IRM.binary()` runs; this one is
#' only called from the tests.
#'
#' @param tmp exametrika data object with `U` already masked by `Z`
#' @param cls01,fld01 initial membership matrices
#' @param cls,fld initial assignment vectors
#' @param Nc,Nf class and field sizes
#' @param Ccf,Fcf,Ncf initial correct / incorrect / total counts (class x field)
#' @param gamma_c,gamma_f CRP concentration parameters
#' @param gamp beta prior parameter
#' @param const small constant added inside the logs
#' @param maxiter,stable_limit stopping rule
#' @param verbose print progress
#' @return list with `cls01`, `fld01`, `ncls`, `nfld`, `iter`
#' @noRd
irm_binary_gibbs_r <- function(tmp, cls01, fld01, cls, fld, Nc, Nf, Ccf, Fcf, Ncf,
                               gamma_c, gamma_f, gamp, const,
                               maxiter, stable_limit, verbose) {
  nobs <- NROW(tmp$U)
  testlength <- NCOL(tmp$U)
  ncls <- NCOL(cls01)
  nfld <- NCOL(fld01)
  limit_count <- 0
  iter <- 1
  # IRM Iteration ------------------------------------------------------
  IRM_FLG <- TRUE
  while (IRM_FLG) {
    ### Gibbs sampler i
    Cif <- tmp$U %*% fld01 # SxF. number of correct response Studet S in Field f
    Fif <- (tmp$Z * (1 - tmp$U)) %*% fld01 # SxF. number of incorrect response Studet S in Field f
    iRand <- sample(1:nobs, nobs, replace = FALSE)
    for (loop in 1:nobs) {
      target <- iRand[loop]
      if (cls[target] >= 2 && cls[target] <= ncls - 1) {
        # delete selected member
        Nc[cls[target]] <- Nc[cls[target]] - 1
        Ncf[cls[target], ] <- Ncf[cls[target], ] - Nf
        Ccf[cls[target], ] <- Ccf[cls[target], ] - Cif[target, ]
        Fcf[cls[target], ] <- Fcf[cls[target], ] - Fif[target, ]
        CcfPlus <- Ccf + matrix(rep(Cif[target, ], ncls), nrow = ncls, byrow = TRUE)
        FcfPlus <- Fcf + matrix(rep(Fif[target, ], ncls), nrow = ncls, byrow = TRUE)
        if (Nc[cls[target]] == 0) {
          ## if the class disappeared...
          ncls <- ncls - 1
          delCls <- cls[target]
          cls01 <- cls01[, -delCls]
          cls <- cls01 %*% (1:ncls)
          Nc <- Nc[-delCls]
          Ncf <- Ncf[-delCls, ]
          Ccf <- Ccf[-delCls, ]
          Fcf <- Fcf[-delCls, ]
          CcfPlus <- CcfPlus[-delCls, ]
          FcfPlus <- FcfPlus[-delCls, ]
        }
        # Table Choice!
        ## Likelihood for Existing Table
        Nc_tmp <- Nc[-1]
        Nc_tmp <- Nc_tmp[-(length(Nc_tmp))]
        exist_tab_tmp <- log((Nc_tmp / (nobs - 1 + gamma_c)) + const)
        vec1 <- numeric(ncls - 2)
        vec2 <- numeric(ncls - 2)
        vec3 <- numeric(ncls - 2)
        for (i in 2:(ncls - 1)) {
          Ctmp <- 0
          Ftmp <- 0
          den <- 0
          for (j in 1:nfld) {
            ct1 <- (CcfPlus[i, j] - Ccf[i, j] - 1)
            if (ct1 >= 0) {
              for (s in 0:ct1) {
                Ctmp <- Ctmp + log(CcfPlus[i, j] + gamp - 1 - s + const)
              }
            }
            ct2 <- (FcfPlus[i, j] - Fcf[i, j] - 1)
            if (ct2 >= 0) {
              for (s in 0:ct2) {
                Ftmp <- Ftmp + log(FcfPlus[i, j] + gamp - 1 - s + const)
              }
            }
            ct3 <- CcfPlus[i, j] + FcfPlus[i, j] - Ccf[i, j] - Fcf[i, j] - 1
            if (ct3 >= 0) {
              for (s in 0:ct3) {
                den <- den +
                  (log(CcfPlus[i, j] + FcfPlus[i, j] + 2 * gamp - 1 - s + const))
              }
            }
          }
          vec1[i - 1] <- Ctmp
          vec2[i - 1] <- Ftmp
          vec3[i - 1] <- den
        }
        exist_tab <- exist_tab_tmp + vec1 + vec2 - vec3
        ## Likelihood for New Table
        new_tab_tmp <- log((gamma_c / (nobs - 1 + gamma_c)) + const)
        num <- 0
        den <- 0
        for (j in 1:nfld) {
          maxS <- Cif[target, j] - 1
          if (maxS >= 0) {
            for (s in 0:maxS) {
              num <- num + log(Cif[target, j] + gamp - 1 - s + const)
            }
          }
          maxS <- Nf[j] - Cif[target, j] - 1
          if (maxS >= 0) {
            for (s in 0:maxS) {
              num <- num + log(Nf[j] - Cif[target, j] + gamp - 1 - s + const)
            }
          }
          maxS <- Nf[j] - 1
          if (maxS >= 0) {
            for (s in 0:maxS) {
              den <- den + log(Nf[j] + 2 * gamp - 1 - s + const)
            }
          }
        }
        new_tab <- num - den + new_tab_tmp
        # Likelihood to Probability
        ptab <- c(exist_tab, new_tab)
        maxtab <- max(ptab)
        exptab <- exp(ptab - maxtab)
        ptab <- exptab / sum(exptab)
        ptab <- round(ptab + const, digits = -log10(const))
        sampled_value <- rmultinom(1, 1, ptab)
        newclass01 <- c(0, sampled_value, 0)
        delpos <- length(newclass01) - 1
        if (newclass01[delpos] == 0) {
          # Student s belongs an other class
          cls01[target, ] <- newclass01[-delpos]
          cls[target] <- which.max(cls01[target, ])
        } else {
          # Student s belongs to a new class
          ncls <- ncls + 1
          # new_class <- which.max(newclass01)
          cls01_left <- cls01[, 1:(ncls - 2)]
          cls01_right <- cls01[, (ncls - 1)]
          zeros <- rep(0, nrow(cls01))
          cls01 <- cbind(cls01_left, zeros, cls01_right)
          cls01[target, ] <- newclass01
          cls <- cls01 %*% (1:ncls)
          # insert an empty row for the new class, as the Mathematica original
          # does; the member's counts are added once below. (Until 2.3.0 the
          # tables were rebuilt with the member already in, so the row was
          # double-counted.)
          # Ccf <- t(cls01) %*% tmp$U %*% fld01
          # Fcf <- t(cls01) %*% (tmp$Z * (1 - tmp$U)) %*% fld01
          Ccf <- rbind(Ccf[seq_len(ncls - 2), , drop = FALSE], 0, Ccf[ncls - 1, , drop = FALSE])
          Fcf <- rbind(Fcf[seq_len(ncls - 2), , drop = FALSE], 0, Fcf[ncls - 1, , drop = FALSE])
          Ncf <- Ccf + Fcf
        }
        # Update Number of Correct/Incorrect response
        Nc <- colSums(cls01)
        Ccf[cls[target], ] <- Ccf[cls[target], ] + Cif[target, ]
        Fcf[cls[target], ] <- Fcf[cls[target], ] + Fif[target, ]
        Ncf[cls[target], ] <- Ccf[cls[target], ] + Fcf[cls[target], ]
      }
    }
    # Gibbs sampler j
    oldField <- fld # J x C
    Cjc <- t(tmp$U) %*% cls01
    Fjc <- t(tmp$Z * (1 - tmp$U)) %*% cls01
    jRand <- sample(1:testlength, testlength, replace = FALSE)
    for (loop in 1:testlength) {
      target <- jRand[loop]
      # delete selected item
      Nf[fld[target]] <- Nf[fld[target]] - 1
      Ccf[, fld[target]] <- Ccf[, fld[target]] - t(Cjc[target, ])
      Fcf[, fld[target]] <- Fcf[, fld[target]] - t(Fjc[target, ])
      Ncf <- Ccf + Fcf
      CcfPlus <- Ccf + matrix(rep(Cjc[target, ], nfld), nrow = ncls, byrow = FALSE)
      FcfPlus <- Fcf + matrix(rep(Fjc[target, ], nfld), nrow = ncls, byrow = FALSE)
      ## ## if the field disappeared...
      if (Nf[fld[target]] == 0) {
        nfld <- nfld - 1
        delFld <- fld[target]
        fld01 <- fld01[, -delFld]
        fld <- fld01 %*% (1:nfld)
        Nf <- Nf[-delFld]
        Ncf <- Ncf[, -delFld]
        Ccf <- Ccf[, -delFld]
        Fcf <- Fcf[, -delFld]
        CcfPlus <- CcfPlus[, -delFld]
        FcfPlus <- FcfPlus[, -delFld]
      }
      # Table Choice!
      ## Likelihood for each field
      log_tab_tmp <- log((Nf / (testlength - 1 + gamma_f)) + const)
      vec1 <- rep(0, nfld)
      vec2 <- rep(0, nfld)
      vec3 <- rep(0, nfld)
      for (j in 1:nfld) {
        Ctmp <- 0
        Ftmp <- 0
        den <- 0
        for (i in 1:ncls) {
          ct1 <- CcfPlus[i, j] - Ccf[i, j] - 1
          if (ct1 >= 0) {
            for (s in 0:ct1) {
              Ctmp <- Ctmp + log(CcfPlus[i, j] + gamp - 1 - s + const)
            }
          }
          ct2 <- FcfPlus[i, j] - Fcf[i, j] - 1
          if (ct2 >= 0) {
            for (s in 0:ct2) {
              Ftmp <- Ftmp + log(FcfPlus[i, j] + gamp - 1 - s + const)
            }
          }
          ct3 <- CcfPlus[i, j] + FcfPlus[i, j] - Ccf[i, j] - Fcf[i, j] - 1
          if (ct3 >= 0) {
            for (s in 0:ct3) {
              den <- den + (log(CcfPlus[i, j] + FcfPlus[i, j] + 2 * gamp - 1 - s + const))
            }
          }
        }
        vec1[j] <- Ctmp
        vec2[j] <- Ftmp
        vec3[j] <- den
      }
      log_tab <- log_tab_tmp + vec1 + vec2 - vec3
      maxtab <- max(log_tab)
      exptab <- exp(log_tab - maxtab)
      ptab <- exptab / sum(exptab)
      ptab <- round(ptab + const, digits = -log10(const))
      selected_fld <- rmultinom(1, 1, ptab)
      fld01[target, ] <- selected_fld
      fld[target] <- which.max(selected_fld)
      Nf[fld[target]] <- Nf[fld[target]] + 1
      Ccf[, fld[target]] <- Ccf[, fld[target]] + t(Cjc[target, ])
      Fcf[, fld[target]] <- Fcf[, fld[target]] + t(Fjc[target, ])
      Ncf[, fld[target]] <- Ccf[, fld[target]] + Fcf[, fld[target]]
    }
    limit_count <- if (sum(abs(oldField - fld)) == 0) {
      limit_count <- limit_count + 1
    } else {
      limit_count <- 0
    }
    if (verbose) {
      message(
        sprintf(
          "iter %d: match=%d nfld=%d ncls=%d",
          iter, limit_count, nfld, ncls
        )
      )
    }
    if (limit_count == stable_limit || iter == maxiter) {
      IRM_FLG <- FALSE
    } else {
      iter <- iter + 1
    }
  }
  return(list(cls01 = cls01, fld01 = fld01, ncls = ncls, nfld = nfld, iter = iter))
}

#' @rdname Biclustering_IRM
#' @param gamma_c \eqn{\gamma_C} is the hyperparameter of the CRP and represents the
#' attractiveness of a new Class. As \eqn{\gamma_C} increases, the student is more likely
#' to be seated at a vacant class. The default is 1.
#' @param gamma_f \eqn{\gamma_F} is the hyperparameter of the CRP and represents the
#' attractiveness of a new Field. The greater this value it more likely to be classified
#' in the new field. The default is 1.
#' @param maxiter A maximum iteration number of IRM process. The default is 100.
#'  (Renamed from \code{max_iter} in v1.15.0; the old name is still accepted
#'  with a deprecation warning.)
#' @param stable_limit The IRM process exits the loop when the FRM stabilizes and no longer
#'  changes significantly. This option sets the maximum number of stable iterations,
#'  with a default of 5.
#' @param minSize A value used for readjusting the number of classes.If the size of each
#' class is less than \code{minSize}, the number of classes will be reduced. Note that this
#' under limit of size is not used for either all correct or all incorrect class.
#' @param EM_limit After IRM process, resizing the number of classes process will starts.
#' This process using EM algorithm,\code{EM_limit} is the maximum number of iteration with
#' default of 20.
#' @param seed Random seed for reproducibility. When a numeric value is provided,
#' \code{set.seed(seed)} is called before the Gibbs sampling begins, ensuring
#' reproducible results. The default is \code{123}, which guarantees deterministic
#' output. Set to \code{NULL} to disable seed setting and let the results depend
#' on the current state of the random number generator.
#' @param verbose verbose output Flag. default is FALSE
#' @return
#' \describe{
#'  \item{nobs}{Sample size. The number of rows in the dataset.}
#'  \item{msg}{A character string indicating the model type. }
#'  \item{testlength}{Length of the test. The number of items included in the test.}
#'  \item{n_class}{Optimal number of classes.}
#'  \item{n_field}{Optimal number of fields.}
#'  \item{n_cycle, em_cycle}{Number of EM algorithm iterations.}
#'  \item{EM_Cycle}{Number of EM algorithm iterations (deprecated, use \code{n_cycle}).}
#'  \item{FRP}{The Bicluster Reference Matrix (nfld x ncls) of correct-response
#'    probabilities, as in \code{\link{Biclustering}}; each row is the Field
#'    Reference Profile of that field.}
#'  \item{FRPIndex}{Index of FRP includes the item location parameters B and Beta,
#'  the slope parameters A and Alpha, and the monotonicity indices C and Gamma.}
#'  \item{TRP}{Test Reference Profile}
#'  \item{LRD, LCD}{Latent Rank/Class Distribution: the number of examinees
#'    assigned to each class. see also [plot.exametrika]}
#'  \item{LFD}{Latent Field Distribution. see also [plot.exametrika]}
#'  \item{FieldEstimated}{Estimated field assignment for each item.}
#'  \item{ClassEstimated}{Estimated class assignment for each examinee.}
#'  \item{TestFitIndices}{Overall fit index for the test.See also [TestFit]}
#'  \item{log_lik}{Log-likelihood the fit indices are built on.}
#'  \item{elbo, log_lik_marginal, entropy, ICL}{Variational fit quantities on the
#'    final assignment, as for \code{\link{Biclustering}}. Since 2.2.0.}
#'  \item{BIC_elbo}{\code{-2 * elbo + k * log(nobs)}, a BIC built on the evidence
#'    lower bound (smaller is better). Since 2.3.0.}
#' }
#' @examples
#' \donttest{
#' result <- Biclustering_IRM(J15S500, gamma_c = 1, gamma_f = 1)
#' plot(result, type = "Array")
#' }
#' @export
Biclustering_IRM.binary <- function(U, na = NULL, Z = NULL, w = NULL,
                                    gamma_c = 1, gamma_f = 1,
                                    maxiter = 100, stable_limit = 5, minSize = 20, EM_limit = 20,
                                    seed = 123, verbose = FALSE, ...) {
  warn_unused_dots(list(...), "Biclustering_IRM", allowed = "max_iter")
  maxiter <- resolve_deprecated_max_iter(maxiter, list(...))
  # data format
  if (!inherits(U, "exametrika")) {
    tmp <- dataFormat(data = U, na = na, Z = Z, w = w)
  } else {
    tmp <- U
  }
  tmp$U <- tmp$U * tmp$Z
  testlength <- NCOL(tmp$U)
  nobs <- NROW(tmp$U)
  const <- 1e-100
  gamp <- 1

  # Initialize
  if (!is.null(seed)) {
    set.seed(seed)
  }
  # limit_count <- 0  # now kept inside irm_binary_gibbs_cpp()
  # iter <- 1
  pattern <- sort(unique(nrs(tmp)))
  zeroG <- ifelse(pattern[1] == 0, 1, 0)
  fullG <- ifelse(pattern[length(pattern)] == testlength, 1, 0)

  ## Initial Class
  ncls <- length(pattern)
  cls01 <- matrix(0, ncol = length(pattern), nrow = nobs)
  for (i in 1:nobs) {
    cls01[i, which((pattern == nrs(tmp)[i]))] <- 1
  }
  colnames(cls01) <- paste("Rank", 1:ncls)
  rownames(cls01) <- tmp$ID
  cls <- cls01 %*% (1:ncls)
  Nc <- colSums(cls01)

  ## Initial Field
  nfld <- testlength
  fld <- 1:testlength
  crr <- crr(tmp)
  df_tmp <- data.frame(fld, crr)
  df_tmp <- df_tmp[order(crr, decreasing = TRUE), ]
  sorted_list <- df_tmp$fld
  fld <- order(sorted_list)
  fld01 <- matrix(0, nrow = testlength, ncol = nfld)
  for (i in 1:testlength) {
    fld01[i, fld[i]] <- 1
  }
  colnames(fld01) <- paste("Field", 1:nfld)
  rownames(fld01) <- tmp$ItemLabel
  # Nf <- colSums(fld01)  # now kept inside irm_binary_gibbs_cpp()

  ## Inner Function for Ccf/Fcf/Ncf/Pcf
  Ccf_Fcf_Pcf <- function(U, Z, cls01, fld01, gamp, zeroG, fullG, type = 1) {
    Ccf <- t(cls01) %*% tmp$U %*% fld01
    Fcf <- t(cls01) %*% (tmp$Z * (1 - tmp$U)) %*% fld01
    Ncf <- Ccf + Fcf
    Pcf <- (Ccf + gamp - 1) / (Ncf + 2 * gamp - (type * 2))
    if (zeroG == 1) {
      Pcf[1, ] <- 0
    }
    if (fullG == 1) {
      Pcf[nrow(Pcf), ] <- 1
    }
    return(list(Ccf = Ccf, Fcf = Fcf, Ncf = Ncf, Pcf = Pcf))
  }
  ## Inner Function for Sorting PCF
  Pcf_sort <- function(Pcf, cls01, fld01, ncls, nfld) {
    sort_list <- order(colSums(Pcf), decreasing = TRUE)
    Pcf <- Pcf[, sort_list]
    fld01 <- fld01[, sort_list]
    colnames(fld01) <- paste("Field", 1:nfld)
    fld <- t((1:nfld) %*% t(fld01))

    sort_list2 <- order(rowSums(Pcf), decreasing = FALSE)
    Pcf <- Pcf[sort_list2, ]
    cls01 <- cls01[, sort_list2]
    colnames(cls01) <- paste("Rank", 1:ncls)
    cls <- cls01 %*% (1:ncls)
    return(list(Pcf = Pcf, cls01 = cls01, fld01 = fld01, cls = cls, fld = fld))
  }

  ### Initial value for parameter set and the model fit
  ret <- Ccf_Fcf_Pcf(tmp$U, tmp$Z, cls01, fld01, gamp, zeroG, fullG, type = 1)
  Ccf <- ret$Ccf
  Fcf <- ret$Fcf
  # Ncf <- ret$Ncf  # now kept inside irm_binary_gibbs_cpp()
  Pcf <- ret$Pcf

  # IRM Iteration ------------------------------------------------------
  # The Gibbs phase runs in C++ (src/irm_binary_gibbs.cpp); the random draws
  # are delegated to R so the results are identical to the R reference
  # irm_binary_gibbs_r() for the same seed.
  draw_one <- function(ptab) {
    ptab <- round(ptab + const, digits = -log10(const))
    return(which(rmultinom(1, 1, ptab) == 1))
  }
  gibbs <- irm_binary_gibbs_cpp(
    U = tmp$U, Z = tmp$Z, cls01_init = cls01, fld01_init = fld01,
    gamma_c = gamma_c, gamma_f = gamma_f, gamp = gamp, konst = const,
    maxiter = maxiter, stable_limit = stable_limit, verbose = verbose,
    draw = draw_one, sample_int = sample.int
  )
  cls01 <- gibbs$cls01
  rownames(cls01) <- tmp$ID
  fld01 <- gibbs$fld01
  rownames(fld01) <- tmp$ItemLabel
  ncls <- gibbs$ncls
  nfld <- gibbs$nfld

  # Pcf update
  ret <- Ccf_Fcf_Pcf(tmp$U, tmp$Z, cls01, fld01, gamp, zeroG, fullG, type = 1)
  Ccf <- ret$Ccf
  Fcf <- ret$Fcf
  # Ncf <- ret$Ncf
  Pcf <- ret$Pcf

  # model Fit
  llm <- sum(Ccf * log(Pcf + const) + Fcf * log(1 - Pcf + const))
  df <- nobs * testlength - ncls * nfld
  bic <- -2 * llm - df * log(nobs)
  # indices <- c(llm, df, bic)

  # sort
  ret <- Pcf_sort(Pcf, cls01, fld01, ncls, nfld)
  Pcf <- ret$Pcf
  cls01 <- ret$cls01
  fld01 <- ret$fld01
  cls <- ret$cls
  fld <- ret$fld

  ### Pcf Update
  Cif <- tmp$U %*% fld01
  Fif <- (tmp$Z * (1 - tmp$U)) %*% fld01
  ret <- Ccf_Fcf_Pcf(tmp$U, tmp$Z, cls01, fld01, gamp, zeroG, fullG, type = 0)
  Ccf <- ret$Ccf
  Fcf <- ret$Fcf
  # Ncf <- ret$Ncf
  Pcf <- ret$Pcf


  # Reorganizing small-sized classses -------------------------------
  zero_position <- which(rowSums(tmp$Z * tmp$U, na.rm = TRUE) == 0)
  full_position <- which(rowSums(tmp$Z * tmp$U, na.rm = TRUE) == testlength)
  delt <- 0
  # delrep <- ncls
  EMt <- 0 # stays 0 when no class falls below minSize (2.2.0)

  DelRepFLG <- TRUE
  while (DelRepFLG) {
    bestfit <- 10^10
    Nc <- colSums(cls01)
    NcTable <- matrix(Nc)
    NcTable <- cbind(NcTable, 1:ncls)
    if (zeroG == 1) {
      NcTable <- NcTable[-1, ]
    }
    if (fullG == 1) {
      NcTable <- NcTable[-nrow(NcTable), ]
    }
    minclass <- NcTable[order(NcTable[, 1]), ][1, ]
    if (minclass[1] < minSize) {
      delt <- delt + 1
      if (verbose) {
        message(
          sprintf(
            "Adjusting classes: BIC=%.1f ncls=%d (min size < %d)",
            bic, ncls, minSize
          )
        )
      }
    } else {
      DelRepFLG <- FALSE
      break
    }

    if (ncls <= 1) {
      warning("Every class is smaller than minSize (", minSize, ") and only one class is left; returning the current solution.")
      break
    }
    ncls <- ncls - 1
    delc <- minclass[2]
    Pcf <- Pcf[-delc, ]

    EMt <- 1
    zeta <- log(rep(1, ncls) / ncls)

    EMrepFLG <- TRUE
    while (EMrepFLG) {
      log_num_Zic <- Cif %*% t(log(Pcf + const)) + Fif %*% t(log(1 - Pcf + const)) + matrix(rep(zeta, nobs), nrow = nobs)
      numeZic <- exp(log_num_Zic)
      if (zeroG == 1) {
        numeZic[, 1] <- rep(0, nobs)
      }
      if (fullG == 1) {
        numeZic[, ncol(numeZic)] <- rep(0, nobs)
      }
      denomZi <- rowSums(numeZic)

      Zic <- numeZic / denomZi
      Zic_max_list <- apply(Zic, 1, max)

      cls01 <- sign(Zic - Zic_max_list) + 1
      zero_scorer <- rep(0, ncls)
      zero_scorer[1] <- 1
      full_scorer <- rep(0, ncls)
      full_scorer[ncls] <- 1
      cls01[zero_position, ] <- matrix(rep(zero_scorer, length(zero_position)), nrow = length(zero_position), byrow = TRUE)
      cls01[full_position, ] <- matrix(rep(full_scorer, length(full_position)), nrow = length(full_position), byrow = TRUE)

      cls <- cls01 %*% (1:ncls)

      ret <- Ccf_Fcf_Pcf(tmp$U, tmp$Z, cls01, fld01, gamp, zeroG, fullG, type = 0)
      Ccf <- ret$Ccf
      Fcf <- ret$Fcf
      # Ncf <- ret$Ncf
      Pcf <- ret$Pcf

      llm <- sum(Ccf * log(Pcf + const) + Fcf * log(1 - Pcf + const))
      df <- nobs * testlength - ncls * nfld
      bic <- -2 * llm - df * log(nobs)
      # indices <- c(llm, df, bic)
      fit <- bic
      if (fit < bestfit) {
        EMt <- EMt + 1
        bestfit <- fit
        # best_index <- indices
        bestPcf <- Pcf
        bestcls <- cls
      } else {
        Pcf <- bestPcf
        cls <- bestcls
        EMrepFLG <- FALSE
        break
      }
      if (EMt >= EM_limit) {
        stop("The EM algorithm has reached its limit. It may not have converged.")
      }
    }
  }


  # Model Fit Finally -----------------------------------------------
  ncls <- max(cls)
  nfld <- max(fld)
  cls01 <- matrix(0, ncol = ncls, nrow = nobs)
  for (i in 1:nobs) {
    cls01[i, cls[i]] <- 1
  }
  colnames(cls01) <- paste("Rank", 1:ncls)
  rownames(cls01) <- tmp$ID

  fld01 <- matrix(0, nrow = testlength, ncol = nfld)
  for (i in 1:testlength) {
    fld01[i, fld[i]] <- 1
  }
  colnames(fld01) <- paste("Field", 1:nfld)
  rownames(fld01) <- tmp$ItemLabel

  ret <- Ccf_Fcf_Pcf(tmp$U, tmp$Z, cls01, fld01, gamp, zeroG, fullG, type = 1)
  Ccf <- ret$Ccf
  Fcf <- ret$Fcf
  # Ncf <- ret$Ncf
  Pcf <- ret$Pcf

  llm <- sum(Ccf * log(Pcf + const) + Fcf * log(1 - Pcf + const))
  FitIndices <- TestFit(tmp$U, tmp$Z, llm, ncls * nfld)
  # Variational quantities on the final (hard) assignment; see
  # R/00_VariationalFit.R. Pcf is classes x fields, the helper wants
  # fields x classes.
  vb <- vb_fit_block_binary(tmp$U, tmp$Z, cls01, fld01, t(Pcf), ncls * nfld, const)

  # Sort ------------------------------------------------------------
  ret <- Pcf_sort(Pcf, cls01, fld01, ncls, nfld)
  Pcf <- ret$Pcf
  cls01 <- ret$cls01
  fld01 <- ret$fld01
  cls <- ret$cls
  fld <- ret$fld


  # Output ---------------------------------------------------------
  check_empty_fields(fld, nfld)
  pifr <- t(Pcf)
  rownames(pifr) <- paste0("Field", 1:nfld)
  colnames(pifr) <- paste0("Rank", 1:ncls)
  FRPIndex <- IRPindex(pifr)
  flddist <- colSums(fld01)
  clsdist <- colSums(cls01)
  TRP <- colSums(pifr * flddist)

  ret <- structure(list(
    U = tmp$U, # masked binary matrix (was using dead `U` variable before v1.14.0)
    testlength = testlength,
    msg = "Rank",
    nobs = nobs,
    n_class = ncls, # New naming convention
    n_field = nfld, # New naming convention
    n_cycle = EMt, # New naming convention
    em_cycle = EMt, # IRM-specific naming
    LFD = flddist,
    LRD = clsdist,
    LCD = clsdist,
    FRP = pifr,
    FRPIndex = FRPIndex,
    TRP = TRP,
    FieldEstimated = fld,
    ClassEstimated = cls,
    TestFitIndices = FitIndices,
    log_lik = llm,
    elbo = vb$elbo,
    log_lik_marginal = vb$log_lik_marginal,
    entropy = vb$entropy,
    ICL = vb$ICL,
    BIC_elbo = vb$BIC_elbo,
    # Deprecated fields (for backward compatibility)
    EM_Cycle = EMt
  ), class = c("exametrika", "IRM"))
  ret <- label_result(ret, id = tmp$ID, item = tmp$ItemLabel, class_prefix = "Rank")
  return(ret)
}
