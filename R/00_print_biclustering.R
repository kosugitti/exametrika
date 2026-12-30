# print.exametrika() case bodies for Biclustering family classes
# (Biclustering, ratedBiclustering, nominalBiclustering,
# ordinalBiclustering, IRM).
# Split out of R/00_exametrikaPrint.R (2026-07-01) for maintainability;
# no logic changed, only moved into named functions called from the
# print.exametrika() switch() in R/00_exametrikaPrint.R.

#' @title Print helper: Biclustering
#' @noRd
print_biclustering_case <- function(x, digits) {
  model_name <- ifelse(x$model == 1, "Biclustering", "Ranklustering")
  mic_suffix <- if (x$mic) " [MIC]" else ""

  cat(sprintf("%s Analysis%s\n\n", model_name, mic_suffix))

  # Shojima (2022), Section 7.4.1: the matrix as a whole; its rows are the FRPs
  cat(ifelse(x$model == 1, "Bicluster", "Rankluster"), "Reference Matrix (FRP)\n")
  print(x$FRP, digits = digits)

  cat("\nField Reference Profile Indices\n")
  print(x$FRPIndex, digits = digits)
  cat("\n")

  y <- rbind(x$TRP, x$LRD, x$CMD)
  rownames(y) <- c(
    "Test Reference Profile",
    paste("Latent", x$msg, "Distribution"),
    paste(x$msg, "Membership Distribution")
  )
  if (identical(x$mixing, "estimate")) {
    y <- rbind(y, x$ClassWeight)
    rownames(y)[nrow(y)] <- paste(x$msg, "Weight (estimated)")
  }
  colnames(y) <- paste(x$msg, 1:x$n_class)
  print(round(y, digits))

  cat("\nField Membership Profile\n")
  y <- as.data.frame(x$FieldAnalysis)
  y$LFE <- as.integer(y$LFE)
  num_cols <- setdiff(names(y), "LFE")
  y[num_cols] <- lapply(y[num_cols], function(v) format(round(v, digits), nsmall = digits))
  print(y)

  cat("Latent Field Distribution\n")
  y <- matrix(x$LFD, byrow = TRUE, nrow = 1)
  rownames(y) <- "N of Items"
  colnames(y) <- paste("Field", 1:x$n_field)
  y <- add_field_weight(y, x)
  print(round(y, digits))
  cat("\nModel Fit Indices\n")
  cat(paste("Number of Latent", x$msg, ":", x$n_class))
  cat(paste("\nNumber of Latent Field:", x$n_field))
  cat(paste("\nNumber of EM cycle:", x$n_cycle, "\n"))
  y <- unclass(x$TestFitIndices)
  y <- t(as.data.frame(y))
  colnames(y) <- "value"
  print(round(y, digits))
  print_variational_block(x, digits)
  if (x$SOACflg) {
    cat("Strongly Ordinal Alignment Condition is Satisfied.\n")
  }
  if (x$WOACflg) {
    cat("Weakly Ordinal Alignment Condition is Satisfied.\n")
  }
}

#' @title Print helper: ratedBiclustering
#' @noRd
print_rated_biclustering_case <- function(x, digits) {
  model_name <- ifelse(x$model == 1, "Biclustering", "Ranklustering")
  mic_suffix <- if (x$mic) " [MIC]" else ""

  cat(sprintf("%s Analysis (Rated)%s\n\n", model_name, mic_suffix))

  cat("Bicluster Category Reference Matrix (BCRM)\n")
  for (q in seq_len(dim(x$FRP)[3])) {
    cat(paste("For category", q, "\n"))
    y <- x$FRP[, , q]
    colnames(y) <- paste(x$msg, 1:x$n_class)
    rownames(y) <- paste("Field", 1:x$n_field)
    print(y, digits = digits)
  }

  cat("\nField Reference Profile of correct responses (FieldFRP)\n")
  y <- x$FieldFRP
  colnames(y) <- paste(x$msg, 1:x$n_class)
  rownames(y) <- paste("Field", 1:x$n_field)
  print(round(y, digits))

  cat("\nField Reference Profile Indices\n")
  print(x$FRPIndex, digits = digits)
  cat("\n")

  y <- rbind(x$TRP, x$LRD, x$CMD)
  rownames(y) <- c(
    "Test Reference Profile",
    paste("Latent", x$msg, "Distribution"),
    paste(x$msg, "Membership Distribution")
  )
  if (identical(x$mixing, "estimate")) {
    y <- rbind(y, x$ClassWeight)
    rownames(y)[nrow(y)] <- paste(x$msg, "Weight (estimated)")
  }
  colnames(y) <- paste(x$msg, 1:x$n_class)
  print(round(y, digits))

  cat("\nField Membership Profile\n")
  y <- as.data.frame(x$FieldAnalysis)
  y$LFE <- as.integer(y$LFE)
  num_cols <- setdiff(names(y), "LFE")
  y[num_cols] <- lapply(y[num_cols], function(v) format(round(v, digits), nsmall = digits))
  print(y)

  cat("Latent Field Distribution\n")
  y <- matrix(x$LFD, byrow = TRUE, nrow = 1)
  rownames(y) <- "N of Items"
  colnames(y) <- paste("Field", 1:x$n_field)
  y <- add_field_weight(y, x)
  print(round(y, digits))

  # Layer 1: Binary fit indices
  cat("\nModel Fit Indices (Binary)\n")
  cat(paste("Number of Latent", x$msg, ":", x$n_class))
  cat(paste("\nNumber of Latent Field:", x$n_field))
  cat(paste("\nNumber of EM cycle:", x$n_cycle, "\n"))
  y <- unclass(x$TestFitIndices)
  y <- t(as.data.frame(y))
  colnames(y) <- "value"
  print(round(y, digits))
  print_variational_block(x, digits)

  # Layer 2: Nominal fit indices (AIC/BIC/CAIC/LogLik only)
  cat("\nModel Fit Indices (Nominal)\n")
  nom <- x$TestFitIndices_nominal
  y <- data.frame(value = c(
    nom$model_log_like,
    nom$AIC,
    nom$CAIC,
    nom$BIC
  ))
  rownames(y) <- c("model_log_like", "AIC", "CAIC", "BIC")
  print(round(y, digits))
  print_variational_block(x, digits, suffix = "_nominal")

  if (x$SOACflg) {
    cat("Strongly Ordinal Alignment Condition is Satisfied.\n")
  }
  if (x$WOACflg) {
    cat("Weakly Ordinal Alignment Condition is Satisfied.\n")
  }
}

#' @title Print helper: nominalBiclustering
#' @noRd
print_nominal_biclustering_case <- function(x, digits, fit_indices = "both") {
  cat("Bicluster Category Reference Matrix (BCRM)\n")
  for (q in seq_len(dim(x$FRP)[3])) {
    cat(paste("For category", q, "\n"))
    y <- x$FRP[, , q]
    colnames(y) <- paste(x$msg, 1:x$n_class)
    rownames(y) <- paste("Field", 1:x$n_field)
    print(y, digits = digits)
  }

  y <- rbind(x$LRD, x$CMD)
  rownames(y) <- c(
    paste("Latent", x$msg, "Distribution"),
    paste(x$msg, "Membership Distribution")
  )
  if (identical(x$mixing, "estimate")) {
    y <- rbind(y, x$ClassWeight)
    rownames(y)[nrow(y)] <- paste(x$msg, "Weight (estimated)")
  }
  colnames(y) <- paste(x$msg, 1:x$n_class)
  print(round(y, digits))

  cat("Latent Field Distribution\n")
  y <- matrix(x$LFD, byrow = TRUE, nrow = 1)
  rownames(y) <- "N of Items"
  colnames(y) <- paste("Field", 1:x$n_field)
  y <- add_field_weight(y, x)
  print(round(y, digits))

  cat("\nModel Fit Indices\n")
  cat(paste("Number of Latent", x$msg, ":", x$n_class))
  cat(paste("\nNumber of Latent Field:", x$n_field))
  cat(paste("\nNumber of EM cycle:", x$n_cycle, "\n"))
  y <- unclass(x$TestFitIndices)
  y$log_lik <- x$log_lik
  y <- t(as.data.frame(y))
  colnames(y) <- "value"
  print(round(y, digits))
  print_variational_block(x, digits)
  if (!is.null(x$TestFitIndicesM2) && fit_indices %in% c("both", "margin")) {
    print_margin_block(x$TestFitIndicesM2, digits)
  }
}

#' @title Print helper: ordinalBiclustering
#' @noRd
print_ordinal_biclustering_case <- function(x, digits, fit_indices = "both") {
  model_name <- ifelse(x$model == 1, "Biclustering", "Ranklustering")
  mic_suffix <- if (x$mic) " [MIC]" else ""

  cat(sprintf("%s Analysis%s\n\n", model_name, mic_suffix))

  cat("Bicluster Category Reference Matrix (BCRM)\n")
  for (q in seq_len(dim(x$FRP)[3])) {
    cat(paste("For category", q, "\n"))
    y <- x$FRP[, , q]
    colnames(y) <- paste(x$msg, 1:x$n_class)
    rownames(y) <- paste("Field", 1:x$n_field)
    print(y, digits = digits)
  }
  if (!is.null(x$BBRM)) {
    # the first (all 1) and last (all 0) boundaries carry no information
    cat("\nBicluster Boundary Reference Matrix (BBRM)\n")
    nb <- dim(x$BBRM)[3]
    for (b in seq(2, nb - 1)) {
      cat(paste("For boundary", dimnames(x$BBRM)[[3]][b], "\n"))
      y <- x$BBRM[, , b]
      colnames(y) <- paste(x$msg, 1:x$n_class)
      rownames(y) <- paste("Field", 1:x$n_field)
      print(y, digits = digits)
    }
  }
  y <- rbind(x$TRP, x$LRD, x$CMD)
  rownames(y) <- c(
    "Test Reference Profile",
    paste("Latent", x$msg, "Distribution"),
    paste(x$msg, "Membership Distribution")
  )
  if (identical(x$mixing, "estimate")) {
    y <- rbind(y, x$ClassWeight)
    rownames(y)[nrow(y)] <- paste(x$msg, "Weight (estimated)")
  }
  colnames(y) <- paste(x$msg, 1:x$n_class)
  print(round(y, digits))
  cat("Latent Field Distribution\n")
  y <- matrix(x$LFD, byrow = TRUE, nrow = 1)
  rownames(y) <- "N of Items"
  colnames(y) <- paste("Field", 1:x$n_field)
  y <- add_field_weight(y, x)
  print(round(y, digits))

  cat("Expected score of each field (BFRP)\n")
  cat("Weighted\n")
  y <- x$BFRP$Weighted
  colnames(y) <- paste(x$msg, 1:x$n_class)
  rownames(y) <- paste("Field", 1:x$n_field)
  print(round(y, digits))
  cat("Observed\n")
  y <- x$BFRP$Observed
  colnames(y) <- paste(x$msg, 1:x$n_class)
  rownames(y) <- paste("Field", 1:x$n_field)
  print(round(y, digits))

  cat("\nField Reference Profile Indices\n")
  cat("(Based on normalized expected scores: (E[score]-1)/(maxQ-1))\n")
  print(x$FRPIndex, digits = digits)

  cat("\nModel Fit Indices\n")
  cat(paste("Number of Latent", x$msg, ":", x$n_class))
  cat(paste("\nNumber of Latent Field:", x$n_field))
  cat(paste("\nNumber of EM cycle:", x$n_cycle, "\n"))
  y <- unclass(x$TestFitIndices)
  y$log_lik <- x$log_lik
  y <- t(as.data.frame(y))
  colnames(y) <- "value"
  print(round(y, digits))
  if (!is.null(x$TestFitIndicesScore) && fit_indices %in% c("both", "pattern")) {
    print_score_group_block(x$TestFitIndicesScore, digits)
  }
  print_variational_block(x, digits)
  if (x$WOACflg) {
    cat("Weakly Ordinal Alignment Condition is Satisfied.\n")
  }
  if (!is.null(x$TestFitIndicesM2) && fit_indices %in% c("both", "margin")) {
    print_margin_block(x$TestFitIndicesM2, digits)
  }
}

#' @title Print helper: IRM
#' @noRd
print_irm_case <- function(x, digits) {
  cat("Bicluster Reference Matrix (FRP)\n")
  print(x$FRP, digits = digits)

  y <- rbind(x$TRP, x$LCD)
  rownames(y) <- c(
    "Test Reference Profile",
    "Latent class Distribution"
  )
  colnames(y) <- paste("class", 1:x$n_class)
  print(round(y, digits))

  cat("Latent Field Distribution\n")
  y <- matrix(x$LFD, byrow = TRUE, nrow = 1)
  rownames(y) <- "N of Items"
  colnames(y) <- paste("Field", 1:x$n_field)
  y <- add_field_weight(y, x)
  print(round(y, digits))

  cat("\nModel Fit Indices\n")
  cat(paste("Number of Latent Class :", x$n_class))
  cat(paste("\nNumber of Latent Field:", x$n_field))
  cat(paste("\nNumber of EM cycle:", x$n_cycle, "\n"))
  y <- unclass(x$TestFitIndices)
  y <- t(as.data.frame(y))
  colnames(y) <- "value"
  print(round(y, digits))
  print_variational_block(x, digits)
}

#' Add the estimated field weights to the field distribution, if there are any
#' @param y one-row matrix with the number of items per field
#' @param x fitted biclustering
#' @noRd
add_field_weight <- function(y, x) {
  if (!identical(x$mixing_field, "estimate")) {
    return(y)
  }
  y <- rbind(y, x$FieldWeight)
  rownames(y)[nrow(y)] <- "Field Weight (estimated)"
  return(y)
}
