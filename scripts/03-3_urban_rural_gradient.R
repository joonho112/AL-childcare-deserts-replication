#!/usr/bin/env Rscript

# Step 3.3 — Urban/rural accessibility and desert gradients
#
# WHAT: Measures the urban-rural gap in access and desert rates under two
#       classifications, with risk ratios, confidence intervals, and effect
#       sizes, plus descriptive boundary-crossing (spillover) diagnostics.
# WHY:  The rural penalty is a headline result -- the rural E2SFCA desert rate
#       (~72.2%) is roughly 4.24x the urban rate (~17.0%). Supports the paper's
#       geography-of-access argument.
# INPUTS / OUTPUTS:
#   in : data/analytic/01_analytic_master_tract.rds, 02_deserts_classified.rds
#   out: data/analytic/03_urban_rural.rds + outputs/tables/03_urban_rural_*.csv
# KEY:  Two urban definitions run in parallel -- PRIMARY (Urban when >=50% of
#       tract area overlaps a 2020 urban-area polygon) and a density>=386/km2
#       SENSITIVITY check. All uncertainty is descriptive for THIS tract frame,
#       not survey-design inference: Wilson intervals for rate proportions,
#       t intervals for means, Hedges' g for standardized mean gaps, and
#       uncorrected Katz log intervals for risk ratios (reported only when both
#       event cells are positive; zero cells keep exact 0/Inf semantics).
#       Boundary-crossing columns are proxies for cross-tract catchment
#       spillover, NOT causal identification. Legacy targets are diagnostic only.
#
# Run from the codebase-P01 root after Step 2.4:
#   Rscript scripts/03-3_urban_rural_gradient.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c("dplyr", "readr", "sf", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Missing required packages: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}
if (!file.exists(file.path("R", "fct_io.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_CHILDREN <- 294417
# 95% intervals throughout; Z_CRITICAL is the two-sided standard-normal quantile
# (~1.96) shared by the Wilson-proportion and Katz-risk-ratio helpers below.
CONFIDENCE_LEVEL <- 0.95
Z_CRITICAL <- stats::qnorm(1 - (1 - CONFIDENCE_LEVEL) / 2)
NUMERIC_TOLERANCE <- 1e-12

MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "03_urban_rural.rds")
GROUP_PATH <- p01_path("outputs", "tables", "03_urban_rural_group_summary.csv")
GAP_PATH <- p01_path("outputs", "tables", "03_urban_rural_gaps.csv")
BOUNDARY_PATH <- p01_path(
  "outputs", "tables", "03_urban_rural_boundary_crossing.csv"
)
BOUNDARY_CONTRAST_PATH <- p01_path(
  "outputs", "tables", "03_urban_rural_boundary_crossing_contrast.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "03_urban_rural_legacy_comparison.csv"
)
QA_PATH <- p01_path("outputs", "tables", "03_urban_rural_qa.csv")

atomic_save_rds <- function(object, path) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  saveRDS(object, temporary_path, compress = "xz", version = 3)
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

atomic_write_csv <- function(object, path) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  readr::write_csv(object, temporary_path, na = "")
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

# Zero-safe ratio: 0/0 returns NA (genuinely undefined) rather than NaN, so an
# empty-over-empty comparison never masquerades as a number. The companion
# safe_ratio_status labels each cell: both-zero, denominator-zero (infinite),
# numerator-zero, or finite -- keeping the point estimate free of hidden fixes.
safe_ratio <- function(numerator, denominator) {
  stopifnot(length(numerator) == length(denominator) ||
              length(numerator) == 1L || length(denominator) == 1L)
  output <- numerator / denominator
  output[is.na(numerator) | is.na(denominator)] <- NA_real_
  output[!is.na(numerator) & !is.na(denominator) &
           numerator == 0 & denominator == 0] <- NA_real_
  output
}

safe_ratio_status <- function(numerator, denominator) {
  dplyr::case_when(
    is.na(numerator) | is.na(denominator) ~ "missing",
    denominator == 0 & numerator == 0 ~ "both_zero_undefined",
    denominator == 0 ~ "denominator_zero_infinite",
    numerator == 0 ~ "numerator_zero",
    TRUE ~ "finite"
  )
}

# Wilson score interval for a proportion (events out of n). Unlike the textbook
# normal interval it stays inside [0,1] and behaves well for small n and rates
# near 0 or 1 -- the right choice for sparse rural desert counts.
wilson_interval <- function(events, n, z = Z_CRITICAL) {
  if (is.na(events) || is.na(n) || n <= 0) return(c(NA_real_, NA_real_))
  probability <- events / n
  denominator <- 1 + z^2 / n
  center <- (probability + z^2 / (2 * n)) / denominator
  half_width <- z * sqrt(
    probability * (1 - probability) / n + z^2 / (4 * n^2)
  ) / denominator
  pmax(0, pmin(1, c(center - half_width, center + half_width)))
}

# Student-t confidence interval for a mean access score; degenerate cases
# (n <= 1 or zero variance) collapse safely to the point estimate.
mean_interval <- function(x, confidence_level = CONFIDENCE_LEVEL) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n == 0L) return(c(NA_real_, NA_real_))
  observed_mean <- mean(x)
  if (n == 1L || stats::sd(x) == 0) return(c(observed_mean, observed_mean))
  critical <- stats::qt(1 - (1 - confidence_level) / 2, df = n - 1)
  observed_mean + c(-1, 1) * critical * stats::sd(x) / sqrt(n)
}

# Risk ratio (here rural desert rate divided by urban desert rate) with an
# uncorrected Katz log-transform confidence interval. The note below explains
# why zero event cells keep exact 0/Inf point semantics instead of receiving an
# arbitrary continuity correction.
risk_ratio_interval <- function(
    rural_events, rural_n, urban_events, urban_n, z = Z_CRITICAL) {
  rural_rate <- if (rural_n > 0) rural_events / rural_n else NA_real_
  urban_rate <- if (urban_n > 0) urban_events / urban_n else NA_real_
  estimate <- safe_ratio(rural_rate, urban_rate)
  status <- safe_ratio_status(rural_rate, urban_rate)

  # The uncorrected Katz log interval is reported only when both event cells
  # are positive. Zero cells retain exact zero/infinite point semantics rather
  # than receiving an arbitrary continuity correction.
  if (status == "finite" && rural_events > 0 && urban_events > 0) {
    standard_error <- sqrt(
      1 / rural_events - 1 / rural_n +
        1 / urban_events - 1 / urban_n
    )
    interval <- exp(log(estimate) + c(-1, 1) * z * standard_error)
  } else {
    interval <- c(NA_real_, NA_real_)
  }

  list(
    estimate = estimate,
    low = interval[[1L]],
    high = interval[[2L]],
    status = status
  )
}

# Hedges' g: the standardized rural-minus-urban mean access gap in pooled-SD
# units -- Cohen's d with the small-sample bias correction applied.
hedges_g <- function(rural_values, urban_values) {
  rural_values <- rural_values[is.finite(rural_values)]
  urban_values <- urban_values[is.finite(urban_values)]
  n_rural <- length(rural_values)
  n_urban <- length(urban_values)
  if (n_rural < 2L || n_urban < 2L) return(NA_real_)

  pooled_variance <- (
    (n_rural - 1) * stats::var(rural_values) +
      (n_urban - 1) * stats::var(urban_values)
  ) / (n_rural + n_urban - 2)
  if (!is.finite(pooled_variance) || pooled_variance <= 0) return(NA_real_)

  cohen_d <- (mean(rural_values) - mean(urban_values)) /
    sqrt(pooled_variance)
  small_sample_correction <- 1 - 3 / (4 * (n_rural + n_urban) - 9)
  small_sample_correction * cohen_d
}

qa_rows <- list()
add_qa <- function(check_id, expected, observed, tolerance, passed, note = "") {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    tolerance = as.character(tolerance),
    passed = isTRUE(passed),
    note = as.character(note)
  )
  invisible(passed)
}

master <- readRDS(MASTER_PATH)
classified <- readRDS(CLASSIFIED_PATH)

stop_unless(inherits(master, "sf"), "Tract master must be an sf object.")
stop_unless(inherits(classified, "sf"), "Classified tracts must be an sf object.")
stop_unless(sf::st_crs(master)$epsg == 26930L, "Master CRS must be EPSG:26930.")
stop_unless(
  sf::st_crs(classified)$epsg == 26930L,
  "Classified tract CRS must be EPSG:26930."
)
stop_unless(nrow(master) == EXPECTED_TRACTS, "Master tract count changed.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Classified tract count changed.")

required_master <- c(
  "GEOID", "urban_rural", "urban_rural_density386",
  "urban_overlap_share", "population_density_km2",
  "is_urban_overlap50", "is_urban_density386"
)
required_classified <- c(
  "GEOID", "total_under5E", "high_cv_flag", "is_zero_demand",
  "urban_rural", "desert_reporting_eligible",
  "access_ppr", "access_2sfca", "access_e2sfca",
  "is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca",
  "is_no_access_ppr", "is_no_access_2sfca", "is_no_access_e2sfca"
)
stop_unless(
  all(required_master %in% names(master)),
  "Master is missing required urban--rural fields."
)
stop_unless(
  all(required_classified %in% names(classified)),
  "Classified input is missing required access or reporting fields."
)

master_tab <- sf::st_drop_geometry(master)
classified_tab <- sf::st_drop_geometry(classified)
stop_unless(!anyNA(master_tab$GEOID), "Master GEOIDs contain missing values.")
stop_unless(!anyDuplicated(master_tab$GEOID), "Master GEOIDs are duplicated.")
stop_unless(!anyNA(classified_tab$GEOID), "Classified GEOIDs contain missing values.")
stop_unless(!anyDuplicated(classified_tab$GEOID), "Classified GEOIDs are duplicated.")
stop_unless(
  identical(as.character(master_tab$GEOID), as.character(classified_tab$GEOID)),
  "Master and classified GEOID order differs."
)
stop_unless(
  identical(as.character(master_tab$urban_rural), as.character(classified_tab$urban_rural)),
  "Canonical overlap-based urban--rural flags differ across inputs."
)

tract_level <- classified_tab |>
  dplyr::select(dplyr::all_of(required_classified)) |>
  dplyr::mutate(
    urban_overlap_share = as.numeric(master_tab$urban_overlap_share),
    population_density_km2 = as.numeric(master_tab$population_density_km2),
    is_urban_overlap50 = as.logical(master_tab$is_urban_overlap50),
    is_urban_density386 = as.logical(master_tab$is_urban_density386),
    urban_rural_overlap50 = factor(
      as.character(.data$urban_rural), levels = c("Urban", "Rural")
    ),
    urban_rural_density386 = factor(
      as.character(master_tab$urban_rural_density386),
      levels = c("Urban", "Rural")
    ),
    ppr_desert_e2sfca_not = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$is_desert_ppr & !.data$is_desert_e2sfca,
      NA
    ),
    ppr_not_e2sfca_desert = dplyr::if_else(
      .data$desert_reporting_eligible,
      !.data$is_desert_ppr & .data$is_desert_e2sfca,
      NA
    ),
    ppr_e2sfca_disagree = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$is_desert_ppr != .data$is_desert_e2sfca,
      NA
    ),
    local_no_access_e2sfca_positive = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$is_no_access_ppr & .data$access_e2sfca > 0,
      NA
    ),
    e2sfca_minus_ppr = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$access_e2sfca - .data$access_ppr,
      NA_real_
    )
  ) |>
  dplyr::select(-urban_rural) |>
  dplyr::arrange(.data$GEOID)

stop_unless(nrow(tract_level) == EXPECTED_TRACTS, "Tract-level rows were lost.")
eligible <- tract_level$desert_reporting_eligible
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE, "Eligible universe changed.")
stop_unless(sum(!eligible) == EXPECTED_ZERO_DEMAND, "Zero-demand count changed.")
stop_unless(
  sum(tract_level$total_under5E) == EXPECTED_CHILDREN,
  "Statewide under-5 total changed."
)

method_specs <- tibble::tribble(
  ~method, ~access_field, ~desert_field, ~no_access_field,
  "ppr", "access_ppr", "is_desert_ppr", "is_no_access_ppr",
  "2sfca", "access_2sfca", "is_desert_2sfca", "is_no_access_2sfca",
  "e2sfca", "access_e2sfca", "is_desert_e2sfca", "is_no_access_e2sfca"
)
# The two urban/rural definitions, run side by side so every gap below can be
# checked for robustness to how "urban" is drawn (overlap vs. density).
scheme_specs <- tibble::tribble(
  ~classification_scheme, ~scheme_role, ~group_field, ~definition,
  "urban_overlap50", "primary", "urban_rural_overlap50",
  "Urban when 2020 Census urban-area polygon overlap is at least 50% of tract area",
  "population_density386", "sensitivity", "urban_rural_density386",
  "Urban when tract population density is at least 386 persons per square kilometer"
)

# Group summaries: for each scheme x method x {Urban, Rural}, compute mean access
# (with t interval), median, child-weighted mean, the desert rate (with Wilson
# interval), and the no-access rate. One row per cell feeds the group table.
group_rows <- list()
for (scheme_index in seq_len(nrow(scheme_specs))) {
  scheme <- scheme_specs[scheme_index, ]
  group_values <- tract_level[[scheme$group_field]]
  for (method_index in seq_len(nrow(method_specs))) {
    method <- method_specs[method_index, ]
    access <- tract_level[[method$access_field]]
    desert <- tract_level[[method$desert_field]]
    no_access <- tract_level[[method$no_access_field]]

    stop_unless(
      all(is.finite(access[eligible])),
      paste(method$method, "access is non-finite in the reporting universe.")
    )
    stop_unless(
      !anyNA(desert[eligible]),
      paste(method$method, "desert status is missing in the reporting universe.")
    )

    for (group_name in c("Urban", "Rural")) {
      in_group <- eligible & !is.na(group_values) & group_values == group_name
      n_tracts <- sum(in_group)
      n_children <- sum(tract_level$total_under5E[in_group])
      n_desert <- sum(desert[in_group])
      n_children_desert <- sum(
        tract_level$total_under5E[in_group & desert], na.rm = TRUE
      )
      n_no_access <- sum(no_access[in_group])
      access_values <- access[in_group]
      access_ci <- mean_interval(access_values)
      desert_ci <- wilson_interval(n_desert, n_tracts)
      no_access_ci <- wilson_interval(n_no_access, n_tracts)

      group_rows[[length(group_rows) + 1L]] <- tibble::tibble(
        classification_scheme = scheme$classification_scheme,
        scheme_role = scheme$scheme_role,
        urban_rural = group_name,
        method = method$method,
        n_tracts = n_tracts,
        n_children = n_children,
        mean_access = mean(access_values),
        sd_access = stats::sd(access_values),
        se_access = stats::sd(access_values) / sqrt(n_tracts),
        mean_access_ci_low = access_ci[[1L]],
        mean_access_ci_high = access_ci[[2L]],
        median_access = stats::median(access_values),
        child_weighted_mean_access = stats::weighted.mean(
          access_values, tract_level$total_under5E[in_group]
        ),
        n_desert_tracts = n_desert,
        desert_tract_rate = n_desert / n_tracts,
        desert_tract_ci_low = desert_ci[[1L]],
        desert_tract_ci_high = desert_ci[[2L]],
        n_children_in_desert_tracts = n_children_desert,
        desert_child_rate = n_children_desert / n_children,
        n_no_access_tracts = n_no_access,
        no_access_tract_rate = n_no_access / n_tracts,
        no_access_tract_ci_low = no_access_ci[[1L]],
        no_access_tract_ci_high = no_access_ci[[2L]],
        n_high_cv_tracts = sum(tract_level$high_cv_flag[in_group]),
        high_cv_tract_rate = mean(tract_level$high_cv_flag[in_group])
      )
    }
  }
}
group_summary <- dplyr::bind_rows(group_rows) |>
  dplyr::arrange(
    factor(.data$classification_scheme, levels = scheme_specs$classification_scheme),
    factor(.data$method, levels = method_specs$method),
    factor(.data$urban_rural, levels = c("Urban", "Rural"))
  )

# Gap table: the rural-minus-urban contrasts themselves -- mean differences,
# mean ratios, Hedges' g, and the desert-rate risk ratio with its Katz interval.
# Child-rate columns carry a note that they are descriptive only, because ACS
# child counts are exposure weights, not independent Bernoulli trials.
gap_rows <- list()
for (scheme_index in seq_len(nrow(scheme_specs))) {
  scheme <- scheme_specs[scheme_index, ]
  group_values <- tract_level[[scheme$group_field]]
  rural <- eligible & group_values == "Rural"
  urban <- eligible & group_values == "Urban"

  for (method_index in seq_len(nrow(method_specs))) {
    method <- method_specs[method_index, ]
    access <- tract_level[[method$access_field]]
    desert <- tract_level[[method$desert_field]]
    rural_events <- sum(desert[rural])
    urban_events <- sum(desert[urban])
    rural_n <- sum(rural)
    urban_n <- sum(urban)
    tract_rr <- risk_ratio_interval(rural_events, rural_n, urban_events, urban_n)
    rural_child_n <- sum(tract_level$total_under5E[rural])
    urban_child_n <- sum(tract_level$total_under5E[urban])
    rural_child_events <- sum(tract_level$total_under5E[rural & desert])
    urban_child_events <- sum(tract_level$total_under5E[urban & desert])
    rural_child_rate <- rural_child_events / rural_child_n
    urban_child_rate <- urban_child_events / urban_child_n
    rural_mean <- mean(access[rural])
    urban_mean <- mean(access[urban])

    gap_rows[[length(gap_rows) + 1L]] <- tibble::tibble(
      classification_scheme = scheme$classification_scheme,
      scheme_role = scheme$scheme_role,
      method = method$method,
      n_rural_tracts = rural_n,
      n_urban_tracts = urban_n,
      n_rural_children = rural_child_n,
      n_urban_children = urban_child_n,
      rural_mean_access = rural_mean,
      urban_mean_access = urban_mean,
      rural_minus_urban_mean_access = rural_mean - urban_mean,
      rural_to_urban_mean_access_ratio = safe_ratio(rural_mean, urban_mean),
      mean_access_ratio_status = safe_ratio_status(rural_mean, urban_mean),
      hedges_g_rural_minus_urban = hedges_g(access[rural], access[urban]),
      rural_desert_tract_rate = rural_events / rural_n,
      urban_desert_tract_rate = urban_events / urban_n,
      rural_minus_urban_desert_tract_rate =
        rural_events / rural_n - urban_events / urban_n,
      rural_to_urban_desert_tract_risk_ratio = tract_rr$estimate,
      desert_tract_risk_ratio_ci_low = tract_rr$low,
      desert_tract_risk_ratio_ci_high = tract_rr$high,
      desert_tract_risk_ratio_status = tract_rr$status,
      rural_desert_child_rate = rural_child_rate,
      urban_desert_child_rate = urban_child_rate,
      rural_minus_urban_desert_child_rate = rural_child_rate - urban_child_rate,
      rural_to_urban_desert_child_rate_ratio = safe_ratio(
        rural_child_rate, urban_child_rate
      ),
      desert_child_rate_ratio_status = safe_ratio_status(
        rural_child_rate, urban_child_rate
      ),
      child_rate_inference_note = paste(
        "Descriptive only: ACS child counts are exposure weights,",
        "not independent Bernoulli trials; no binomial CI is reported."
      )
    )
  }
}
gaps <- dplyr::bind_rows(gap_rows) |>
  dplyr::arrange(
    factor(.data$classification_scheme, levels = scheme_specs$classification_scheme),
    factor(.data$method, levels = method_specs$method)
  )

# Boundary-crossing diagnostics: how often a PPR desert is reclassified non-desert
# by routed E2SFCA (capacity just across the tract line), and how often a tract
# with zero contained supply still has positive E2SFCA. These are descriptive
# proxies for cross-tract catchment spillover, not a causal boundary mechanism.
boundary_rows <- list()
for (scheme_index in seq_len(nrow(scheme_specs))) {
  scheme <- scheme_specs[scheme_index, ]
  group_values <- tract_level[[scheme$group_field]]
  for (group_name in c("Urban", "Rural")) {
    in_group <- eligible & group_values == group_name
    n_tracts <- sum(in_group)
    ppr_desert_n <- sum(tract_level$is_desert_ppr[in_group])
    rescued_n <- sum(tract_level$ppr_desert_e2sfca_not[in_group])
    reverse_n <- sum(tract_level$ppr_not_e2sfca_desert[in_group])
    local_no_access_n <- sum(tract_level$is_no_access_ppr[in_group])
    local_no_access_positive_n <- sum(
      tract_level$local_no_access_e2sfca_positive[in_group]
    )
    rescued_ci <- wilson_interval(rescued_n, ppr_desert_n)
    disagreement_n <- sum(tract_level$ppr_e2sfca_disagree[in_group])

    boundary_rows[[length(boundary_rows) + 1L]] <- tibble::tibble(
      classification_scheme = scheme$classification_scheme,
      scheme_role = scheme$scheme_role,
      urban_rural = group_name,
      n_tracts = n_tracts,
      n_ppr_desert = ppr_desert_n,
      n_e2sfca_desert = sum(tract_level$is_desert_e2sfca[in_group]),
      n_ppr_desert_e2sfca_not = rescued_n,
      share_ppr_deserts_reclassified_non_desert = safe_ratio(
        rescued_n, ppr_desert_n
      ),
      share_ppr_deserts_reclassified_non_desert_ci_low = rescued_ci[[1L]],
      share_ppr_deserts_reclassified_non_desert_ci_high = rescued_ci[[2L]],
      n_ppr_not_e2sfca_desert = reverse_n,
      n_ppr_e2sfca_disagree = disagreement_n,
      ppr_e2sfca_disagreement_rate = disagreement_n / n_tracts,
      n_local_no_access_ppr = local_no_access_n,
      n_local_no_access_but_e2sfca_positive = local_no_access_positive_n,
      share_local_no_access_with_e2sfca_positive = safe_ratio(
        local_no_access_positive_n, local_no_access_n
      ),
      mean_e2sfca_minus_ppr = mean(tract_level$e2sfca_minus_ppr[in_group]),
      median_e2sfca_minus_ppr = stats::median(
        tract_level$e2sfca_minus_ppr[in_group]
      ),
      interpretation = paste(
        "Reclassification and positive E2SFCA despite zero within-tract PPR",
        "are descriptive proxies for cross-tract catchment effects; they do",
        "not identify a causal boundary-crossing mechanism."
      )
    )
  }
}
boundary_crossing <- dplyr::bind_rows(boundary_rows) |>
  dplyr::arrange(
    factor(.data$classification_scheme, levels = scheme_specs$classification_scheme),
    factor(.data$urban_rural, levels = c("Urban", "Rural"))
  )

boundary_contrast_rows <- list()
for (scheme_name in scheme_specs$classification_scheme) {
  scheme_boundary <- boundary_crossing |>
    dplyr::filter(.data$classification_scheme == scheme_name)
  urban_boundary <- scheme_boundary |>
    dplyr::filter(.data$urban_rural == "Urban")
  rural_boundary <- scheme_boundary |>
    dplyr::filter(.data$urban_rural == "Rural")

  contrast_specs <- tibble::tribble(
    ~metric, ~urban_events, ~urban_n, ~rural_events, ~rural_n,
    "ppr_desert_reclassified_non_desert",
    urban_boundary$n_ppr_desert_e2sfca_not,
    urban_boundary$n_ppr_desert,
    rural_boundary$n_ppr_desert_e2sfca_not,
    rural_boundary$n_ppr_desert,
    "local_no_access_but_e2sfca_positive",
    urban_boundary$n_local_no_access_but_e2sfca_positive,
    urban_boundary$n_local_no_access_ppr,
    rural_boundary$n_local_no_access_but_e2sfca_positive,
    rural_boundary$n_local_no_access_ppr,
    "ppr_e2sfca_binary_disagreement",
    urban_boundary$n_ppr_e2sfca_disagree,
    urban_boundary$n_tracts,
    rural_boundary$n_ppr_e2sfca_disagree,
    rural_boundary$n_tracts
  )

  for (contrast_index in seq_len(nrow(contrast_specs))) {
    contrast <- contrast_specs[contrast_index, ]
    # Reuse the zero-safe Katz implementation with the first group treated as
    # the numerator; here the requested contrast is explicitly Urban / Rural.
    ratio_interval <- risk_ratio_interval(
      contrast$urban_events, contrast$urban_n,
      contrast$rural_events, contrast$rural_n
    )
    urban_rate <- contrast$urban_events / contrast$urban_n
    rural_rate <- contrast$rural_events / contrast$rural_n
    boundary_contrast_rows[[length(boundary_contrast_rows) + 1L]] <-
      tibble::tibble(
        classification_scheme = scheme_name,
        scheme_role = scheme_specs$scheme_role[
          scheme_specs$classification_scheme == scheme_name
        ],
        metric = contrast$metric,
        urban_events = contrast$urban_events,
        urban_denominator = contrast$urban_n,
        rural_events = contrast$rural_events,
        rural_denominator = contrast$rural_n,
        urban_rate = urban_rate,
        rural_rate = rural_rate,
        urban_minus_rural_rate = urban_rate - rural_rate,
        urban_to_rural_risk_ratio = ratio_interval$estimate,
        risk_ratio_ci_low = ratio_interval$low,
        risk_ratio_ci_high = ratio_interval$high,
        risk_ratio_status = ratio_interval$status,
        interpretation = paste(
          "Urban/rural contrast for a descriptive proxy of cross-tract",
          "catchment effects; no causal boundary effect is asserted."
        )
      )
  }
}
boundary_contrast <- dplyr::bind_rows(boundary_contrast_rows) |>
  dplyr::arrange(
    factor(.data$classification_scheme, levels = scheme_specs$classification_scheme),
    .data$metric
  )

# Legacy Paper 1 targets, retained only as directional diagnostics. The fresh
# routed origin-destination results are authoritative and are never coerced
# toward these values; the comparison simply documents any drift.
legacy_targets <- tibble::tribble(
  ~metric, ~urban_rural, ~legacy_target, ~legacy_source_note,
  "desert_tract_rate", "Rural", 0.731,
  "Master-plan diagnostic target from prior Paper 1 assets",
  "desert_tract_rate", "Urban", 0.082,
  "Master-plan diagnostic target from prior Paper 1 assets",
  "mean_access", "Rural", 0.265,
  "Master-plan diagnostic target from prior Paper 1 assets",
  "mean_access", "Urban", 0.733,
  "Master-plan diagnostic target from prior Paper 1 assets",
  "desert_risk_ratio_rural_to_urban", "Rural/Urban", 0.731 / 0.082,
  "Master-plan diagnostic target from prior Paper 1 assets"
)
fresh_e2sfca <- group_summary |>
  dplyr::filter(
    .data$classification_scheme == "urban_overlap50",
    .data$method == "e2sfca"
  ) |>
  dplyr::select(
    dplyr::all_of(c("urban_rural", "desert_tract_rate", "mean_access"))
  )

fresh_rural <- fresh_e2sfca |>
  dplyr::filter(.data$urban_rural == "Rural")
fresh_urban <- fresh_e2sfca |>
  dplyr::filter(.data$urban_rural == "Urban")

legacy_comparison <- legacy_targets |>
  dplyr::mutate(
    fresh_value = dplyr::case_when(
      .data$metric == "desert_tract_rate" & .data$urban_rural == "Rural" ~
        fresh_rural$desert_tract_rate,
      .data$metric == "desert_tract_rate" & .data$urban_rural == "Urban" ~
        fresh_urban$desert_tract_rate,
      .data$metric == "mean_access" & .data$urban_rural == "Rural" ~
        fresh_rural$mean_access,
      .data$metric == "mean_access" & .data$urban_rural == "Urban" ~
        fresh_urban$mean_access,
      .data$metric == "desert_risk_ratio_rural_to_urban" ~ safe_ratio(
        fresh_rural$desert_tract_rate, fresh_urban$desert_tract_rate
      ),
      TRUE ~ NA_real_
    ),
    fresh_minus_legacy = .data$fresh_value - .data$legacy_target,
    fresh_to_legacy_ratio = safe_ratio(.data$fresh_value, .data$legacy_target),
    comparison_role = "diagnostic_only",
    interpretation = paste(
      "Fresh routed-OD results are authoritative; legacy values are not",
      "acceptance criteria and differences are not forced to zero."
    )
  ) |>
  dplyr::select(
    dplyr::all_of(c(
      "metric", "urban_rural", "legacy_target", "fresh_value",
      "fresh_minus_legacy", "fresh_to_legacy_ratio", "comparison_role",
      "legacy_source_note", "interpretation"
    ))
  )

for (scheme_index in seq_len(nrow(scheme_specs))) {
  scheme <- scheme_specs[scheme_index, ]
  group_values <- tract_level[[scheme$group_field]]
  classified_eligible <- eligible & !is.na(group_values)
  add_qa(
    paste0("eligible_group_sum_", scheme$classification_scheme),
    EXPECTED_ELIGIBLE,
    sum(classified_eligible),
    "exact",
    sum(classified_eligible) == EXPECTED_ELIGIBLE,
    "All eligible tracts must be assigned Urban or Rural."
  )
  add_qa(
    paste0("eligible_child_sum_", scheme$classification_scheme),
    EXPECTED_CHILDREN,
    sum(tract_level$total_under5E[classified_eligible]),
    "exact",
    sum(tract_level$total_under5E[classified_eligible]) == EXPECTED_CHILDREN,
    "All under-5 children must be represented in the reporting universe."
  )
}

add_qa(
  "tract_rows_retained", EXPECTED_TRACTS, nrow(tract_level), "exact",
  nrow(tract_level) == EXPECTED_TRACTS,
  "Zero-demand tracts are retained with reporting flags."
)
add_qa(
  "eligible_tracts", EXPECTED_ELIGIBLE, sum(eligible), "exact",
  sum(eligible) == EXPECTED_ELIGIBLE
)
add_qa(
  "zero_demand_tracts", EXPECTED_ZERO_DEMAND, sum(!eligible), "exact",
  sum(!eligible) == EXPECTED_ZERO_DEMAND
)
add_qa(
  "under5_total", EXPECTED_CHILDREN, sum(tract_level$total_under5E), "exact",
  sum(tract_level$total_under5E) == EXPECTED_CHILDREN
)
add_qa(
  "canonical_overlap_groups", "Rural|Urban",
  paste(
    sort(unique(as.character(tract_level$urban_rural_overlap50))),
    collapse = "|"
  ),
  "exact",
  !anyNA(tract_level$urban_rural_overlap50) &&
    setequal(as.character(tract_level$urban_rural_overlap50), c("Urban", "Rural")),
  "The overlap >=50% classification is the primary urban--rural definition."
)
add_qa(
  "rucc_not_invented", "absent", "absent", "exact",
  !any(grepl("rucc", names(tract_level), ignore.case = TRUE)),
  "No RUCC field is present in the canonical input, so no RUCC analysis was fabricated."
)
add_qa(
  "group_summary_rows", 12L, nrow(group_summary), "exact",
  nrow(group_summary) == 12L,
  "Two classifications x three methods x two groups."
)
add_qa(
  "gap_rows", 6L, nrow(gaps), "exact", nrow(gaps) == 6L,
  "Two classifications x three methods."
)
add_qa(
  "boundary_rows", 4L, nrow(boundary_crossing), "exact",
  nrow(boundary_crossing) == 4L,
  "Two classifications x two groups."
)
add_qa(
  "boundary_contrast_rows", 6L, nrow(boundary_contrast), "exact",
  nrow(boundary_contrast) == 6L,
  "Two classifications x three cross-tract-effect proxy contrasts."
)
add_qa(
  "transition_partition", 0L,
  sum(
    xor(
      tract_level$ppr_e2sfca_disagree[eligible],
      tract_level$ppr_desert_e2sfca_not[eligible] |
        tract_level$ppr_not_e2sfca_desert[eligible]
    )
  ),
  "exact",
  all(
    tract_level$ppr_e2sfca_disagree[eligible] ==
      (tract_level$ppr_desert_e2sfca_not[eligible] |
         tract_level$ppr_not_e2sfca_desert[eligible])
  ),
  "Every PPR--E2SFCA binary disagreement has exactly one direction."
)

# Synthetic self-test of the zero-safe ratio semantics: 0/0=NA, 1/0=Inf, 0/1=0,
# 2/1=2, with matching status labels. This guards against a silent continuity
# correction ever slipping into a reported point estimate.
zero_safe_demo <- safe_ratio(c(0, 1, 0, 2), c(0, 0, 1, 1))
zero_safe_status_demo <- safe_ratio_status(c(0, 1, 0, 2), c(0, 0, 1, 1))
add_qa(
  "zero_safe_ratio_semantics", "NA|Inf|0|2",
  paste(zero_safe_demo, collapse = "|"), "exact",
  identical(zero_safe_demo, c(NA_real_, Inf, 0, 2)),
  paste(
    "0/0 is undefined; positive/0 is infinite; 0/positive is zero;",
    "no continuity correction is hidden in point estimates."
  )
)
add_qa(
  "zero_safe_ratio_statuses",
  "both_zero_undefined|denominator_zero_infinite|numerator_zero|finite",
  paste(zero_safe_status_demo, collapse = "|"), "exact",
  identical(
    zero_safe_status_demo,
    c(
      "both_zero_undefined", "denominator_zero_infinite",
      "numerator_zero", "finite"
    )
  )
)
eligible_access_complete <- vapply(
  method_specs$access_field,
  function(field) all(is.finite(tract_level[[field]][eligible])),
  logical(1)
)
add_qa(
  "eligible_access_complete", "ppr=TRUE|2sfca=TRUE|e2sfca=TRUE",
  paste0(method_specs$method, "=", eligible_access_complete, collapse = "|"),
  "exact", all(eligible_access_complete),
  "All three access measures are finite in the nonzero-demand universe."
)

prohibited_pii_fields <- c(
  "first_name", "last_name", "owner_name", "director_name",
  "provider_name", "program_name", "street_address", "address",
  "email", "phone", "telephone", "contact"
)
observed_pii_fields <- intersect(tolower(names(tract_level)), prohibited_pii_fields)
add_qa(
  "no_provider_pii_fields", "0", length(observed_pii_fields), "exact",
  length(observed_pii_fields) == 0L,
  if (length(observed_pii_fields) == 0L) {
    "No known provider/contact PII fields are present."
  } else {
    paste(observed_pii_fields, collapse = "|")
  }
)

# Fail-closed gate: abort before writing any output if any QA row failed.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "One or more Step 3.3 QA checks failed.")

result <- list(
  metadata = list(
    step = "3.3",
    primary_classification = "urban_overlap50",
    sensitivity_classification = "population_density386",
    reporting_universe = "Nonzero under-5 demand tracts",
    confidence_level = CONFIDENCE_LEVEL,
    inferential_scope = paste(
      "Tract-rate Wilson intervals, mean t intervals, Hedges g, and",
      "uncorrected Katz risk-ratio intervals are descriptive uncertainty",
      "summaries for this census-tract frame, not survey-design inference."
    ),
    rucc_analysis = "not_run_no_rucc_field_in_canonical_inputs"
  ),
  classification_definitions = scheme_specs,
  tract_level = tract_level,
  group_summary = group_summary,
  gaps = gaps,
  boundary_crossing = boundary_crossing,
  boundary_contrast = boundary_contrast,
  legacy_comparison = legacy_comparison,
  qa = qa
)

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(GROUP_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(result, OUTPUT_PATH)
atomic_write_csv(group_summary, GROUP_PATH)
atomic_write_csv(gaps, GAP_PATH)
atomic_write_csv(boundary_crossing, BOUNDARY_PATH)
atomic_write_csv(boundary_contrast, BOUNDARY_CONTRAST_PATH)
atomic_write_csv(legacy_comparison, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

cat("Step 3.3 completed successfully.\n")
cat("Primary urban/rural definition: overlap >=50%\n")
cat("Eligible tracts:", sum(eligible), "\n")
cat("Output:", OUTPUT_PATH, "\n")
