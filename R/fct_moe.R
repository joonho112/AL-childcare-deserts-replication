# P01 -- ACS margin-of-error (MOE) validation and combination
#
# WHAT: moe_sum_rss() combines independent count margins of error by
#       root-sum-of-squares; moe_cv() turns an estimate + MOE into a coefficient
#       of variation; flag_high_cv() flags unreliable estimates.
# WHY:  Under-5 demand comes from American Community Survey (ACS) count estimates,
#       which carry sampling error. These helpers propagate and summarize that
#       error so the paper can report and screen out unreliable tracts.
# KEY:  ACS MOEs are published at 90% confidence, so SE = MOE / 1.645 (the default
#       z). Independent components combine in quadrature: MOE = sqrt(sum(MOE_i^2)).
#       A missing component yields a missing combined MOE (na.rm = FALSE) so
#       uncertainty is never silently understated. CV = SE / estimate; zero or NA
#       estimates get CV = NA; CV > 0.40 is the standard "unreliable" flag.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

validate_moe_pair <- function(estimate, moe) {
  # Shared gate: numeric; equal length; non-negative counts; non-negative MOEs.
  if (!is.numeric(estimate) || !is.numeric(moe)) {
    stop("estimate and moe must be numeric vectors.", call. = FALSE)
  }
  if (length(estimate) != length(moe)) {
    stop("estimate and moe must have equal length.", call. = FALSE)
  }
  if (any(estimate < 0, na.rm = TRUE)) {
    stop("Count estimates must be non-negative.", call. = FALSE)
  }
  if (any(moe < 0, na.rm = TRUE)) {
    stop("Margins of error must be non-negative.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Combine independent count margins of error by root-sum-of-squares.
#'
#' Missing components propagate to a missing combined MOE. This avoids silently
#' understating uncertainty when one component is unavailable.
moe_sum_rss <- function(...) {
  components <- list(...)
  if (length(components) == 0L) {
    stop("At least one MOE vector is required.", call. = FALSE)
  }
  if (!all(vapply(components, is.numeric, logical(1)))) {
    stop("All MOE components must be numeric vectors.", call. = FALSE)
  }

  lengths <- vapply(components, length, integer(1))
  if (length(unique(lengths)) != 1L) {
    stop("All MOE components must have equal length.", call. = FALSE)
  }

  # Stack the component MOEs column-wise, then combine in quadrature across each
  # row: sqrt(sum of squares). na.rm = FALSE means any NA component propagates to
  # an NA result -- a deliberate choice never to understate combined uncertainty.
  matrix_moe <- do.call(cbind, components)
  if (any(matrix_moe < 0, na.rm = TRUE)) {
    stop("Margins of error must be non-negative.", call. = FALSE)
  }
  sqrt(rowSums(matrix_moe^2, na.rm = FALSE))
}

#' Convert a 90-percent ACS margin of error to a coefficient of variation.
#'
#' ACS MOEs are reported at 90 percent confidence, so the standard error is
#' MOE / 1.645. Zero estimates are deliberately assigned NA.
moe_cv <- function(estimate, moe, z = 1.645) {
  validate_moe_pair(estimate, moe)
  if (length(z) != 1L || is.na(z) || !is.numeric(z) || z <= 0) {
    stop("z must be one positive numeric value.", call. = FALSE)
  }

  # Default NA; fill only where estimate and MOE are present and estimate > 0.
  # SE = MOE / z (z = 1.645 for ACS's 90% MOEs); CV = SE / estimate. CV is left
  # NA at a zero estimate, where it would be undefined.
  result <- rep(NA_real_, length(estimate))
  valid <- !is.na(estimate) & !is.na(moe) & estimate > 0
  result[valid] <- (moe[valid] / z) / estimate[valid]
  result
}

#' Flag coefficients of variation above a reliability threshold.
flag_high_cv <- function(cv, threshold = 0.40) {
  if (!is.numeric(cv)) {
    stop("cv must be numeric.", call. = FALSE)
  }
  if (length(threshold) != 1L || is.na(threshold) ||
      !is.numeric(threshold) || threshold < 0) {
    stop("threshold must be one non-negative numeric value.", call. = FALSE)
  }
  # NA stays NA; otherwise flag TRUE when the CV exceeds the reliability
  # threshold (default 0.40, the conventional ACS "unreliable estimate" cutoff).
  ifelse(is.na(cv), NA, cv > threshold)
}
