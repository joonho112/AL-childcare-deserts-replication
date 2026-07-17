#!/usr/bin/env Rscript

# ============================================================================
# Step 5.1 — Bivariate associations of E2SFCA access and desert status
#            with tract socioeconomic and geographic covariates
#
# WHAT: For the 1,409 nonzero-demand tracts, measures how the primary E2SFCA
#       access score (and the binary desert flag) co-varies with 15 tract
#       covariates -- 12 ACS socioeconomic/demographic measures and 3 geographic
#       measures. Reports Pearson/Spearman correlations, HC3 standardized OLS
#       slopes, robust MM slopes, desert-minus-non-desert Hedges g, and HC3
#       logistic odds ratios, with Benjamini-Hochberg FDR control.
# WHY:  This is the paper's first look at which community characteristics track
#       child-care access -- the empirical backbone of the equity discussion.
#       Everything here is descriptive/associational, never causal.
# INPUTS / OUTPUTS:
#       01_analytic_master_tract.rds + 01_covariates_tracts.rds +
#       02_deserts_classified.rds  ->  05_bivariate.rds and CSV tables under
#       outputs/tables/05_bivariate_*.csv.
# KEY:  (1) ROBUST_SEED fixes the random resampling inside the robust MM
#       estimator so slopes reproduce exactly. (2) FDR is applied ONLY to the 15
#       prespecified primary predictors; legacy-scale rows are diagnostic and
#       sit outside the inferential family. (3) ACS E/M/CV are kept distinct --
#       the point estimate E is analyzed; the margin of error M and coefficient
#       of variation CV are retained as quality metadata, not predictors.
#       (4) stop_unless()/add_qa() gates are intentional guardrails: they halt
#       the run if the canonical universe, CRS, or counts ever drift.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 5.1: descriptive bivariate associations between E2SFCA access,
# E2SFCA desert classification, and tract socioeconomic/geographic measures.
#
# Run from the codebase-P01 root after Steps 1.3, 1.5, and 2.4:
#   Rscript scripts/05-1_bivariate_associations.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "readr", "robustbase", "sandwich", "sf", "tibble"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Missing required packages: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}
if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_bivariate.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_bivariate.R"))

# Frozen expectations that gate this step. 1,436 = the full 2020 Census tract
# universe; 1,409 = tracts with a positive ACS under-5 estimate (the reporting
# universe for every access/desert rate). ROBUST_SEED fixes the resampling RNG
# used by the robust MM regression; NUMERIC_TOLERANCE is the floating-point
# slack the QA equality checks are allowed.
EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
ROBUST_SEED <- 51012026L
NUMERIC_TOLERANCE <- 1e-10

MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
COVARIATE_PATH <- p01_path("data", "analytic", "01_covariates_tracts.rds")
CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
OUTPUT_PATH <- p01_path(
  "data", "analytic", "05_bivariate.rds"
)
CONTINUOUS_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_continuous.csv"
)
DESERT_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_desert_effects.csv"
)
DICTIONARY_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_variable_dictionary.csv"
)
QUALITY_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_quality.csv"
)
RANKING_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_ranking.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "05_bivariate_legacy_diagnostic.csv"
)
QA_PATH <- p01_path("outputs", "tables", "05_bivariate_qa.csv")

# Atomic writers: serialize to a per-process temp file, then rename into place.
# A rename is atomic on the same filesystem, so an interrupted run can never
# leave a half-written canonical artifact that a later step might trust.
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

# QA ledger. Every acceptance check appends one row here; at the end the script
# refuses to write outputs unless all rows passed. This is what makes the step
# self-verifying rather than trusting that the numbers "look right".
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

# Load the three canonical upstream artifacts and confirm they still describe
# the exact universe this analysis was frozen against: simple-features spatial
# tables, 1,436 tracts each, all in the analysis CRS EPSG:26930 (Alabama
# State Plane East, meters). Any drift stops the run before a single statistic
# is computed.
master <- readRDS(MASTER_PATH)
covariates <- readRDS(COVARIATE_PATH)
classified <- readRDS(CLASSIFIED_PATH)
for (object in list(master, covariates, classified)) {
  stop_unless(inherits(object, "sf"), "Every canonical Step 5.1 input must be sf.")
  stop_unless(nrow(object) == EXPECTED_TRACTS, "Canonical tract count changed.")
  stop_unless(sf::st_crs(object)$epsg == 26930L, "Canonical CRS changed.")
}

master_tab <- sf::st_drop_geometry(master)
covariate_tab <- sf::st_drop_geometry(covariates)
classified_tab <- sf::st_drop_geometry(classified)
for (object in list(master_tab, covariate_tab, classified_tab)) {
  stop_unless(!anyNA(object$GEOID), "A canonical input has missing GEOIDs.")
  stop_unless(!anyDuplicated(object$GEOID), "A canonical input has duplicate GEOIDs.")
}
stop_unless(
  setequal(as.character(master_tab$GEOID), as.character(covariate_tab$GEOID)) &&
    setequal(as.character(master_tab$GEOID), as.character(classified_tab$GEOID)),
  "Canonical tract universes do not match."
)
stop_unless(
  identical(as.character(master_tab$GEOID), sort(as.character(master_tab$GEOID))) &&
    identical(as.character(classified_tab$GEOID), sort(as.character(classified_tab$GEOID))),
  "Master or classified canonical GEOID order changed."
)
covariate_tab_ordered <- covariate_tab[
  match(master_tab$GEOID, covariate_tab$GEOID), , drop = FALSE
]

# The 12 primary ACS socioeconomic/demographic predictors. Each has an E
# (estimate), M (margin of error) and CV (coefficient of variation) column in
# the covariate input; only E is analyzed here, M and CV travel alongside as
# reliability metadata.
ses_base <- c(
  "poverty_rate", "snap_rate", "children_assistance_rate",
  "unemployment_rate", "female_lfp_rate", "minority_rate",
  "hispanic_rate", "median_hh_income", "no_vehicle_rate",
  "commute_60plus_rate", "no_internet_rate",
  "rent_burden_30plus_rate"
)
ses_labels <- c(
  "Population below poverty", "Households receiving SNAP",
  "Children in households receiving public assistance",
  "Civilian labor force unemployed",
  "Female labor-force participation, age 16+",
  "Population not White alone", "Hispanic or Latino population",
  "Median household income", "Households with no vehicle",
  "Workers commuting at least 60 minutes",
  "Households without internet access",
  "Renter households paying at least 30% of computed income"
)
ses_units <- c(rep("proportion", 7L), "USD", rep("proportion", 4L))

dictionary_ses <- tibble::tibble(
  variable = ses_base,
  label = ses_labels,
  domain = "socioeconomic_demographic",
  analysis_role = "primary",
  model_candidate = TRUE,
  analysis_column = ses_base,
  estimate_column = paste0(ses_base, "E"),
  moe_column = paste0(ses_base, "M"),
  cv_column = paste0(ses_base, "_cv"),
  high_cv_column = paste0(ses_base, "_high_cv"),
  unit = ses_units,
  transformation = "none",
  uncertainty_treatment = paste(
    "E is the point estimate; M and CV are not predictors;",
    "CV <= 0.40 sensitivity excludes high or unknown CV."
  )
)

dictionary_geography <- tibble::tibble(
  variable = c(
    "log_tract_area_km2", "log_population_density_km2",
    "urban_overlap_share"
  ),
  label = c(
    "Log tract total polygon area", "Log(1 + population density)",
    "Share of tract land overlapping 2020 urban areas"
  ),
  domain = "geography",
  analysis_role = "primary",
  model_candidate = TRUE,
  analysis_column = c(
    "log_tract_area_km2", "log_population_density_km2",
    "urban_overlap_share"
  ),
  estimate_column = c(
    "log_tract_area_km2", "population_density_km2", "urban_overlap_share"
  ),
  moe_column = NA_character_,
  cv_column = NA_character_,
  high_cv_column = NA_character_,
  unit = c("log square kilometers", "log people per square kilometer", "share"),
  transformation = c("natural log", "log1p", "none"),
  uncertainty_treatment = "Not an ACS sampling-error estimate; M/CV not applicable."
)

# Legacy-scale diagnostic comparators only. These raw-scale variables (and the
# reachable-provider count, which is mechanically tied to accessibility) are
# reported for continuity with earlier drafts but are NOT modeled as community
# predictors and are excluded from the FDR family below.
dictionary_diagnostic <- tibble::tibble(
  variable = c(
    "tract_area_km2", "population_density_km2",
    "reachable_providers_15min"
  ),
  label = c(
    "Tract total polygon area", "Population density",
    "Providers reachable within 15 routed minutes"
  ),
  domain = c("geography", "geography", "service_environment"),
  analysis_role = "legacy_scale_diagnostic",
  model_candidate = FALSE,
  analysis_column = c(
    "tract_area_km2", "population_density_km2",
    "reachable_providers_15min"
  ),
  estimate_column = c(
    "tract_area_km2", "population_density_km2",
    "n_reachable_providers_within_15min"
  ),
  moe_column = NA_character_,
  cv_column = NA_character_,
  high_cv_column = NA_character_,
  unit = c("square kilometers", "people per square kilometer", "providers"),
  transformation = "none",
  uncertainty_treatment = paste(
    "Diagnostic comparator only; service environment is mechanically related",
    "to accessibility and is not a community SES predictor."
  )
)

dictionary <- dplyr::bind_rows(
  dictionary_ses, dictionary_geography, dictionary_diagnostic
) |>
  dplyr::mutate(variable_order = dplyr::row_number()) |>
  dplyr::select("variable_order", dplyr::everything())

required_covariate_columns <- unique(c(
  "GEOID", dictionary_ses$estimate_column, dictionary_ses$moe_column,
  dictionary_ses$cv_column, dictionary_ses$high_cv_column
))
required_master_columns <- unique(c(
  "GEOID", dictionary_geography$estimate_column,
  dictionary_diagnostic$estimate_column
))
required_classified_columns <- c(
  "GEOID", "desert_reporting_eligible", "access_e2sfca", "is_desert_e2sfca"
)
stop_unless(
  all(required_covariate_columns %in% names(covariate_tab)),
  "The covariate input lacks required E/M/CV/high-CV fields."
)
stop_unless(
  all(required_master_columns %in% names(master_tab)),
  "The master input lacks required geographic/service fields."
)
stop_unless(
  all(required_classified_columns %in% names(classified_tab)),
  "The classified input lacks required E2SFCA fields."
)

analysis <- classified_tab[, required_classified_columns, drop = FALSE] |>
  dplyr::left_join(
    master_tab[, required_master_columns, drop = FALSE], by = "GEOID"
  ) |>
  dplyr::left_join(
    covariate_tab[, required_covariate_columns, drop = FALSE], by = "GEOID"
  )
for (base in ses_base) {
  analysis[[base]] <- analysis[[paste0(base, "E")]]
}
analysis$log_population_density_km2 <- log1p(analysis$population_density_km2)
analysis$reachable_providers_15min <-
  analysis$n_reachable_providers_within_15min

# Restrict every association to the reporting universe: tracts with positive
# under-5 demand, where an access score and a desert rating are actually
# defined. This must be exactly the 1,409 tracts used everywhere else.
eligible <- analysis$desert_reporting_eligible %in% TRUE
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE,
            "Nonzero-demand reporting universe changed.")
stop_unless(all(is.finite(analysis$access_e2sfca[eligible])),
            "Eligible E2SFCA scores must be finite.")
stop_unless(!anyNA(analysis$is_desert_e2sfca[eligible]),
            "Eligible E2SFCA desert ratings must be complete.")
stop_unless(length(unique(analysis$is_desert_e2sfca[eligible])) == 2L,
            "Eligible desert ratings must contain both categories.")

# The robust MM algorithm uses subsampling; fix its RNG stream explicitly.
set.seed(
  ROBUST_SEED,
  kind = "Mersenne-Twister",
  normal.kind = "Inversion",
  sample.kind = "Rejection"
)

continuous_rows <- vector("list", nrow(dictionary))
desert_rows <- vector("list", nrow(dictionary))
quality_rows <- vector("list", nrow(dictionary))

# One pass per covariate. For each we compute, against E2SFCA access:
#   correlation_statistics()   -- Pearson (linear) and Spearman (rank) r.
#   standardized_lm_hc3()      -- OLS slope on standardized x/y with HC3
#     standard errors. "HC3" is a heteroskedasticity-consistent SE that stays
#     valid when residual spread varies across tracts; it does not change the
#     slope, only its uncertainty.
#   standardized_robust_mm()   -- the same slope from a robust MM regression,
#     which down-weights outlying tracts so a few extreme values cannot drive
#     the association (this is the estimator that needs the fixed seed).
# The desert-status block below adds Hedges g (a small-sample-corrected
# standardized mean difference, desert minus non-desert) and an HC3 logistic
# odds ratio per one-SD increase in the covariate.
for (i in seq_len(nrow(dictionary))) {
  specification <- dictionary[i, , drop = FALSE]
  variable <- specification$variable[[1L]]
  x <- as.numeric(analysis[[variable]])
  full <- eligible & finite_complete(x, analysis$access_e2sfca) &
    !is.na(analysis$is_desert_e2sfca)

  # ACS covariates carry sampling error. Alongside the primary estimate we also
  # compute a "low-CV" sensitivity that keeps only tracts whose covariate is
  # reliably measured (CV <= 0.40), to check the association is not an artifact
  # of noisy estimates. Geographic covariates have no ACS CV, so they skip this.
  has_sampling_quality <- !is.na(specification$cv_column[[1L]])
  if (has_sampling_quality) {
    moe <- analysis[[specification$moe_column[[1L]]]]
    cv <- analysis[[specification$cv_column[[1L]]]]
    high_cv <- analysis[[specification$high_cv_column[[1L]]]]
    low_cv <- full & !is.na(high_cv) & !high_cv & is.finite(cv)
    n_moe_complete <- sum(full & is.finite(moe))
    n_cv_complete <- sum(full & is.finite(cv))
    n_cv_unknown <- sum(full & !is.finite(cv))
    n_high_cv <- sum(full & high_cv %in% TRUE)
  } else {
    low_cv <- rep(FALSE, nrow(analysis))
    n_moe_complete <- NA_integer_
    n_cv_complete <- NA_integer_
    n_cv_unknown <- NA_integer_
    n_high_cv <- NA_integer_
  }

  correlation <- correlation_statistics(
    x[full], analysis$access_e2sfca[full]
  )
  standardized <- standardized_lm_hc3(
    x[full], analysis$access_e2sfca[full]
  )
  robust_mm <- standardized_robust_mm(
    x[full], analysis$access_e2sfca[full]
  )

  if (has_sampling_quality && sum(low_cv) >= 4L) {
    low_correlation <- correlation_statistics(
      x[low_cv], analysis$access_e2sfca[low_cv]
    )
    low_standardized <- standardized_lm_hc3(
      x[low_cv], analysis$access_e2sfca[low_cv]
    )
    low_robust <- standardized_robust_mm(
      x[low_cv], analysis$access_e2sfca[low_cv]
    )
  } else {
    low_correlation <- c(n = NA, pearson = NA, spearman = NA)
    low_standardized <- c(beta = NA)
    low_robust <- c(beta = NA)
  }

  continuous_rows[[i]] <- tibble::tibble(
    variable_order = specification$variable_order,
    variable = variable,
    label = specification$label,
    domain = specification$domain,
    analysis_role = specification$analysis_role,
    unit = specification$unit,
    n_complete = as.integer(correlation[["n"]]),
    pearson_r = correlation[["pearson"]],
    pearson_ci_low = correlation[["pearson_ci_low"]],
    pearson_ci_high = correlation[["pearson_ci_high"]],
    pearson_p = correlation[["pearson_p"]],
    spearman_rho = correlation[["spearman"]],
    spearman_p = correlation[["spearman_p"]],
    standardized_beta_hc3 = standardized[["beta"]],
    standardized_beta_hc3_se = standardized[["se"]],
    standardized_beta_hc3_ci_low = standardized[["ci_low"]],
    standardized_beta_hc3_ci_high = standardized[["ci_high"]],
    standardized_beta_hc3_p = standardized[["p"]],
    robust_mm_beta = robust_mm[["beta"]],
    robust_mm_se = robust_mm[["se"]],
    robust_mm_ci_low = robust_mm[["ci_low"]],
    robust_mm_ci_high = robust_mm[["ci_high"]],
    robust_mm_p = robust_mm[["p"]],
    robust_mm_converged = as.logical(robust_mm[["converged"]]),
    low_cv_n = if (has_sampling_quality) as.integer(sum(low_cv)) else NA_integer_,
    low_cv_pearson_r = low_correlation[["pearson"]],
    low_cv_spearman_rho = low_correlation[["spearman"]],
    low_cv_standardized_beta_hc3 = low_standardized[["beta"]],
    low_cv_robust_mm_beta = low_robust[["beta"]]
  )

  group_effect <- hedges_g_statistics(x[full], analysis$is_desert_e2sfca[full])
  odds_ratio <- standardized_logistic_or_hc3(
    x[full], analysis$is_desert_e2sfca[full]
  )
  if (has_sampling_quality && sum(low_cv) >= 10L) {
    low_group <- hedges_g_statistics(
      x[low_cv], analysis$is_desert_e2sfca[low_cv]
    )
    low_odds <- standardized_logistic_or_hc3(
      x[low_cv], analysis$is_desert_e2sfca[low_cv]
    )
  } else {
    low_group <- c(n = NA, hedges_g = NA)
    low_odds <- c(odds_ratio = NA, ci_low = NA, ci_high = NA)
  }

  desert_rows[[i]] <- tibble::tibble(
    variable_order = specification$variable_order,
    variable = variable,
    label = specification$label,
    domain = specification$domain,
    analysis_role = specification$analysis_role,
    unit = specification$unit,
    n_complete = as.integer(group_effect[["n"]]),
    n_not_desert = as.integer(group_effect[["n_not_desert"]]),
    n_desert = as.integer(group_effect[["n_desert"]]),
    mean_not_desert = group_effect[["mean_not_desert"]],
    sd_not_desert = group_effect[["sd_not_desert"]],
    median_not_desert = group_effect[["median_not_desert"]],
    mean_desert = group_effect[["mean_desert"]],
    sd_desert = group_effect[["sd_desert"]],
    median_desert = group_effect[["median_desert"]],
    mean_difference_desert_minus_not = group_effect[["mean_difference"]],
    hedges_g_desert_minus_not = group_effect[["hedges_g"]],
    hedges_g_se = group_effect[["hedges_g_se"]],
    hedges_g_ci_low = group_effect[["hedges_g_ci_low"]],
    hedges_g_ci_high = group_effect[["hedges_g_ci_high"]],
    welch_t = group_effect[["welch_t"]],
    welch_df = group_effect[["welch_df"]],
    welch_p = group_effect[["welch_p"]],
    raw_x_sd_for_or = odds_ratio[["raw_x_sd"]],
    log_odds_per_sd = odds_ratio[["log_odds"]],
    log_odds_per_sd_hc3_se = odds_ratio[["robust_se"]],
    odds_ratio_per_sd = odds_ratio[["odds_ratio"]],
    odds_ratio_per_sd_ci_low = odds_ratio[["ci_low"]],
    odds_ratio_per_sd_ci_high = odds_ratio[["ci_high"]],
    odds_ratio_per_sd_p = odds_ratio[["p"]],
    logistic_converged = as.logical(odds_ratio[["converged"]]),
    low_cv_n = if (has_sampling_quality) as.integer(sum(low_cv)) else NA_integer_,
    low_cv_hedges_g_desert_minus_not = low_group[["hedges_g"]],
    low_cv_odds_ratio_per_sd = low_odds[["odds_ratio"]],
    low_cv_odds_ratio_per_sd_ci_low = low_odds[["ci_low"]],
    low_cv_odds_ratio_per_sd_ci_high = low_odds[["ci_high"]]
  )

  quality_rows[[i]] <- tibble::tibble(
    variable_order = specification$variable_order,
    variable = variable,
    label = specification$label,
    domain = specification$domain,
    analysis_role = specification$analysis_role,
    estimate_column = specification$estimate_column,
    moe_column = specification$moe_column,
    cv_column = specification$cv_column,
    high_cv_column = specification$high_cv_column,
    n_reporting_universe = EXPECTED_ELIGIBLE,
    n_estimate_complete = sum(full),
    n_estimate_missing = EXPECTED_ELIGIBLE - sum(full),
    n_moe_complete = n_moe_complete,
    n_cv_complete = n_cv_complete,
    n_cv_unknown = n_cv_unknown,
    n_high_cv = n_high_cv,
    pct_high_cv_among_cv = if (has_sampling_quality && n_cv_complete > 0L) {
      n_high_cv / n_cv_complete
    } else {
      NA_real_
    },
    n_low_cv_sensitivity = if (has_sampling_quality) sum(low_cv) else NA_integer_,
    quality_rule = if (has_sampling_quality) {
      "Primary uses finite E; sensitivity requires finite CV and high_cv == FALSE (CV <= 0.40)."
    } else {
      "M/CV not applicable."
    }
  )
}

# Benjamini-Hochberg false-discovery-rate (FDR) adjustment. Testing 15
# predictors inflates the chance of a spurious "significant" result; BH rescales
# p-values so that, among those called significant, the expected false-positive
# share is controlled. It is applied ONLY within the 15 primary predictors of
# each test family -- diagnostic rows get NA and never enter the correction.
adjust_primary_bh <- function(p_value, analysis_role) {
  adjusted <- rep(NA_real_, length(p_value))
  primary <- analysis_role == "primary" & is.finite(p_value)
  adjusted[primary] <- stats::p.adjust(p_value[primary], method = "BH")
  adjusted
}

continuous <- dplyr::bind_rows(continuous_rows) |>
  dplyr::mutate(
    pearson_p_fdr = adjust_primary_bh(.data$pearson_p, .data$analysis_role),
    spearman_p_fdr = adjust_primary_bh(.data$spearman_p, .data$analysis_role),
    standardized_beta_hc3_p_fdr = adjust_primary_bh(
      .data$standardized_beta_hc3_p, .data$analysis_role
    ),
    robust_mm_p_fdr = adjust_primary_bh(
      .data$robust_mm_p, .data$analysis_role
    )
  ) |>
  dplyr::arrange(.data$variable_order)

desert_effects <- dplyr::bind_rows(desert_rows) |>
  dplyr::mutate(
    welch_p_fdr = adjust_primary_bh(.data$welch_p, .data$analysis_role),
    odds_ratio_per_sd_p_fdr = adjust_primary_bh(
      .data$odds_ratio_per_sd_p, .data$analysis_role
    )
  ) |>
  dplyr::arrange(.data$variable_order)

quality <- dplyr::bind_rows(quality_rows) |>
  dplyr::arrange(.data$variable_order)

primary_continuous <- continuous |>
  dplyr::filter(.data$analysis_role == "primary")
primary_desert <- desert_effects |>
  dplyr::filter(.data$analysis_role == "primary")

ranking <- dplyr::bind_rows(
  primary_continuous |>
    dplyr::transmute(
      outcome = "E2SFCA continuous", statistic = "Spearman rho",
      variable, label, domain, estimate = .data$spearman_rho,
      display_estimate = .data$spearman_rho,
      adjusted_p = .data$spearman_p_fdr,
      direction = vapply(
        .data$spearman_rho, association_direction, character(1),
        positive = "higher_covariate_higher_access",
        negative = "higher_covariate_lower_access"
      ),
      magnitude = vapply(.data$spearman_rho, effect_magnitude, character(1))
    ),
  primary_continuous |>
    dplyr::transmute(
      outcome = "E2SFCA continuous", statistic = "Robust MM standardized beta",
      variable, label, domain, estimate = .data$robust_mm_beta,
      display_estimate = .data$robust_mm_beta,
      adjusted_p = .data$robust_mm_p_fdr,
      direction = vapply(
        .data$robust_mm_beta, association_direction, character(1),
        positive = "higher_covariate_higher_access",
        negative = "higher_covariate_lower_access"
      ),
      magnitude = vapply(.data$robust_mm_beta, effect_magnitude, character(1))
    ),
  primary_desert |>
    dplyr::transmute(
      outcome = "E2SFCA desert", statistic = "Hedges g (desert minus not)",
      variable, label, domain,
      estimate = .data$hedges_g_desert_minus_not,
      display_estimate = .data$hedges_g_desert_minus_not,
      adjusted_p = .data$welch_p_fdr,
      direction = vapply(
        .data$hedges_g_desert_minus_not, association_direction, character(1),
        positive = "desert_tracts_higher_covariate",
        negative = "desert_tracts_lower_covariate"
      ),
      magnitude = vapply(
        .data$hedges_g_desert_minus_not, effect_magnitude, character(1)
      )
    ),
  primary_desert |>
    dplyr::transmute(
      outcome = "E2SFCA desert", statistic = "Log OR per 1 SD",
      variable, label, domain, estimate = .data$log_odds_per_sd,
      display_estimate = .data$odds_ratio_per_sd,
      adjusted_p = .data$odds_ratio_per_sd_p_fdr,
      direction = vapply(
        .data$log_odds_per_sd, association_direction, character(1),
        positive = "higher_covariate_higher_desert_odds",
        negative = "higher_covariate_lower_desert_odds"
      ),
      magnitude = NA_character_
    )
) |>
  dplyr::group_by(.data$outcome, .data$statistic) |>
  dplyr::mutate(rank_absolute_strength = dplyr::min_rank(dplyr::desc(abs(.data$estimate)))) |>
  dplyr::ungroup() |>
  dplyr::arrange(.data$outcome, .data$statistic, .data$rank_absolute_strength)

# Frozen Paper 1 associations are diagnostic comparators only. They use old
# inputs/routing and all 1,436 tracts; they are not acceptance targets.
legacy_diagnostic <- tibble::tibble()
if (file.exists(PATH_PAPER1_CLASSIFIED)) {
  legacy <- readRDS(PATH_PAPER1_CLASSIFIED)
  if (inherits(legacy, "sf")) legacy <- sf::st_drop_geometry(legacy)
  legacy_map <- tibble::tibble(
    characteristic = c(
      "accessible_providers", "population_density", "tract_area"
    ),
    fresh_variable = c(
      "reachable_providers_15min", "population_density_km2",
      "tract_area_km2"
    ),
    legacy_variable = c(
      "n_providers_accessible", "pop_density", "area_sqkm"
    ),
    plan_reported_d = c(1.51, 1.32, -1.03)
  )
  legacy_rows <- lapply(seq_len(nrow(legacy_map)), function(i) {
    specification <- legacy_map[i, , drop = FALSE]
    old <- hedges_g_statistics(
      legacy[[specification$legacy_variable]], legacy$is_desert_e2sfca
    )
    fresh <- desert_effects |>
      dplyr::filter(.data$variable == specification$fresh_variable)
    tibble::tibble(
      characteristic = specification$characteristic,
      fresh_variable = specification$fresh_variable,
      fresh_n_nonzero_demand = fresh$n_complete,
      fresh_hedges_g_desert_minus_not = fresh$hedges_g_desert_minus_not,
      legacy_variable = specification$legacy_variable,
      legacy_n_all_tracts = as.integer(old[["n"]]),
      legacy_hedges_g_desert_minus_not = old[["hedges_g"]],
      plan_reported_d = specification$plan_reported_d,
      plan_value_orientation = "copied_from_plan; group orientation not assumed",
      interpretation = paste(
        "diagnostic_only; fresh uses nonzero-demand reporting universe and",
        "new inputs/routing; computed g columns are desert minus not-desert"
      )
    )
  })
  legacy_diagnostic <- dplyr::bind_rows(legacy_rows)
}

master_covariate_max_difference <- max(vapply(
  unlist(lapply(ses_base, function(base) {
    c(paste0(base, "E"), paste0(base, "M"), paste0(base, "_cv"))
  })),
  function(column) {
    values_master <- master_tab[[column]]
    values_covariate <- covariate_tab_ordered[[column]]
    differences <- abs(values_master - values_covariate)
    if (all(is.na(differences))) 0 else max(differences, na.rm = TRUE)
  },
  numeric(1)
))

add_qa("canonical_tracts", EXPECTED_TRACTS, nrow(analysis), "exact",
       nrow(analysis) == EXPECTED_TRACTS)
add_qa("eligible_tracts", EXPECTED_ELIGIBLE, sum(eligible), "exact",
       sum(eligible) == EXPECTED_ELIGIBLE)
add_qa("unique_sorted_geoids", TRUE,
       !anyDuplicated(analysis$GEOID) && identical(analysis$GEOID, sort(analysis$GEOID)),
       "exact",
       !anyDuplicated(analysis$GEOID) && identical(analysis$GEOID, sort(analysis$GEOID)))
add_qa("covariate_master_numeric_match", 0, master_covariate_max_difference,
       NUMERIC_TOLERANCE,
       master_covariate_max_difference < NUMERIC_TOLERANCE)
add_qa("reported_variables", nrow(dictionary), nrow(continuous), "exact",
       nrow(continuous) == nrow(dictionary) && nrow(desert_effects) == nrow(dictionary))
add_qa("primary_variables", 15, sum(dictionary$analysis_role == "primary"), "exact",
       sum(dictionary$analysis_role == "primary") == 15L)
add_qa("acs_quality_variables", 12, sum(!is.na(dictionary$cv_column)), "exact",
       sum(!is.na(dictionary$cv_column)) == 12L)
add_qa("complete_case_n_bounds", "[1,1409]",
       paste(range(continuous$n_complete), collapse = "|"), "inclusive",
       all(continuous$n_complete > 0 & continuous$n_complete <= EXPECTED_ELIGIBLE))
add_qa("quality_counts_coherent", TRUE,
       all(quality$n_estimate_complete + quality$n_estimate_missing == EXPECTED_ELIGIBLE) &&
         all(quality$n_high_cv[!is.na(quality$n_high_cv)] <=
               quality$n_cv_complete[!is.na(quality$n_high_cv)]) &&
         all(quality$n_low_cv_sensitivity[!is.na(quality$n_low_cv_sensitivity)] <=
               quality$n_estimate_complete[!is.na(quality$n_low_cv_sensitivity)]),
       "exact",
       all(quality$n_estimate_complete + quality$n_estimate_missing == EXPECTED_ELIGIBLE) &&
         all(quality$n_high_cv[!is.na(quality$n_high_cv)] <=
               quality$n_cv_complete[!is.na(quality$n_high_cv)]) &&
         all(quality$n_low_cv_sensitivity[!is.na(quality$n_low_cv_sensitivity)] <=
               quality$n_estimate_complete[!is.na(quality$n_low_cv_sensitivity)]))
standardized_pearson_difference <- max(abs(
  continuous$standardized_beta_hc3 - continuous$pearson_r
), na.rm = TRUE)
add_qa("standardized_lm_beta_equals_pearson", 0,
       standardized_pearson_difference, NUMERIC_TOLERANCE,
       standardized_pearson_difference < NUMERIC_TOLERANCE,
       "With one standardized predictor, the OLS beta equals Pearson r; inference uses HC3.")
add_qa("robust_mm_converged", TRUE, all(continuous$robust_mm_converged), "exact",
       all(continuous$robust_mm_converged))
add_qa("logistic_converged", TRUE, all(desert_effects$logistic_converged), "exact",
       all(desert_effects$logistic_converged))
add_qa(
  "desert_group_counts_sum_to_complete",
  TRUE,
  all(desert_effects$n_not_desert + desert_effects$n_desert ==
        desert_effects$n_complete),
  "exact",
  all(desert_effects$n_not_desert + desert_effects$n_desert ==
        desert_effects$n_complete)
)
core_estimates <- c(
  continuous$pearson_r, continuous$spearman_rho,
  continuous$standardized_beta_hc3, continuous$robust_mm_beta,
  desert_effects$hedges_g_desert_minus_not,
  desert_effects$odds_ratio_per_sd,
  desert_effects$odds_ratio_per_sd_ci_low,
  desert_effects$odds_ratio_per_sd_ci_high
)
add_qa(
  "core_estimates_finite",
  length(core_estimates),
  sum(is.finite(core_estimates)),
  "exact",
  all(is.finite(core_estimates)) &&
    all(desert_effects$odds_ratio_per_sd > 0) &&
    all(desert_effects$odds_ratio_per_sd_ci_low > 0)
)
add_qa(
  "confidence_interval_order",
  TRUE,
  all(continuous$pearson_ci_low <= continuous$pearson_r &
        continuous$pearson_r <= continuous$pearson_ci_high) &&
    all(continuous$standardized_beta_hc3_ci_low <=
          continuous$standardized_beta_hc3 &
          continuous$standardized_beta_hc3 <=
          continuous$standardized_beta_hc3_ci_high) &&
    all(desert_effects$hedges_g_ci_low <=
          desert_effects$hedges_g_desert_minus_not &
          desert_effects$hedges_g_desert_minus_not <=
          desert_effects$hedges_g_ci_high) &&
    all(desert_effects$odds_ratio_per_sd_ci_low <=
          desert_effects$odds_ratio_per_sd &
          desert_effects$odds_ratio_per_sd <=
          desert_effects$odds_ratio_per_sd_ci_high),
  "inclusive",
  all(continuous$pearson_ci_low <= continuous$pearson_r &
        continuous$pearson_r <= continuous$pearson_ci_high) &&
    all(continuous$standardized_beta_hc3_ci_low <=
          continuous$standardized_beta_hc3 &
          continuous$standardized_beta_hc3 <=
          continuous$standardized_beta_hc3_ci_high) &&
    all(desert_effects$hedges_g_ci_low <=
          desert_effects$hedges_g_desert_minus_not &
          desert_effects$hedges_g_desert_minus_not <=
          desert_effects$hedges_g_ci_high) &&
    all(desert_effects$odds_ratio_per_sd_ci_low <=
          desert_effects$odds_ratio_per_sd &
          desert_effects$odds_ratio_per_sd <=
          desert_effects$odds_ratio_per_sd_ci_high)
)
fdr_values <- c(
  continuous$pearson_p_fdr, continuous$spearman_p_fdr,
  continuous$standardized_beta_hc3_p_fdr, continuous$robust_mm_p_fdr,
  desert_effects$welch_p_fdr, desert_effects$odds_ratio_per_sd_p_fdr
)
finite_fdr_values <- fdr_values[is.finite(fdr_values)]
add_qa(
  "fdr_bounds_and_scope",
  "90 primary adjusted p-values in [0,1]; diagnostic rows NA",
  paste(
    length(finite_fdr_values), paste(range(finite_fdr_values), collapse = "|"),
    sep = ";"
  ),
  "exact and inclusive",
  length(finite_fdr_values) == 6L * 15L &&
    all(finite_fdr_values >= 0 & finite_fdr_values <= 1) &&
    all(is.na(continuous$pearson_p_fdr[continuous$analysis_role != "primary"])) &&
    all(is.na(continuous$spearman_p_fdr[continuous$analysis_role != "primary"])) &&
    all(is.na(continuous$standardized_beta_hc3_p_fdr[
      continuous$analysis_role != "primary"
    ])) &&
    all(is.na(continuous$robust_mm_p_fdr[
      continuous$analysis_role != "primary"
    ])) &&
    all(is.na(desert_effects$welch_p_fdr[
      desert_effects$analysis_role != "primary"
    ])) &&
    all(is.na(desert_effects$odds_ratio_per_sd_p_fdr[
      desert_effects$analysis_role != "primary"
    ])),
  "Benjamini-Hochberg adjustment is limited to the 15 primary predictors within each test family."
)
result_names <- c(
  "metadata", "variable_dictionary", "continuous_associations",
  "desert_group_effects", "quality", "ranking", "legacy_diagnostic", "qa"
)
aggregate_field_names <- unique(c(
  names(dictionary), names(continuous), names(desert_effects), names(quality),
  names(ranking), names(legacy_diagnostic)
))
# Privacy gate for a public release: scan every output column name and assert
# none looks like a person/provider identifier or a coordinate. Everything this
# step emits is tract-level aggregate statistics.
pii_fields <- grep(
  "provider_name|address|phone|email|contact|latitude|longitude",
  aggregate_field_names, value = TRUE, ignore.case = TRUE
)
add_qa("aggregate_output_pii_fields", 0, length(pii_fields), "exact",
       length(pii_fields) == 0L,
       "Provider counts are aggregate service measures, not provider identifiers or PII.")
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "One or more Step 5.1 QA checks failed.")

# Assemble the canonical bundle. metadata records the exact definitions and the
# SHA-256 of every input so downstream steps can prove they consumed this build.
result <- list(
  metadata = list(
    analysis_scope = "descriptive bivariate associations; not causal",
    reporting_universe = "tracts with total_under5E > 0",
    n_tracts_total = EXPECTED_TRACTS,
    n_tracts_eligible = EXPECTED_ELIGIBLE,
    outcome_continuous = "access_e2sfca",
    outcome_binary = "is_desert_e2sfca (access_e2sfca < 0.33)",
    group_effect_orientation = "desert minus not-desert",
    hedges_g_definition = paste(
      "pooled-SD Cohen d times J = 1 - 3/(4*(n_desert+n_not-2)-1);",
      "CI uses the conventional large-sample normal approximation"
    ),
    odds_ratio_scale = "per one complete-case SD higher covariate",
    odds_ratio_inference = "univariate logistic regression with HC3 robust SE",
    standardized_linear_inference = "HC3 heteroskedasticity-robust SE",
    robust_association = "robustbase lmrob MM, KS2014 setting",
    fdr_method = paste(
      "Benjamini-Hochberg across 15 primary predictors within each test",
      "family; legacy-scale diagnostic rows are not in the inferential family"
    ),
    acs_uncertainty = paste(
      "E is analyzed as the point estimate; M and CV are retained as distinct",
      "quality metadata; low-CV sensitivity requires CV <= 0.40"
    ),
    robust_seed = ROBUST_SEED,
    source_sha256 = c(
      master = digest::digest(file = MASTER_PATH, algo = "sha256"),
      covariates = digest::digest(file = COVARIATE_PATH, algo = "sha256"),
      classified = digest::digest(file = CLASSIFIED_PATH, algo = "sha256")
    )
  ),
  variable_dictionary = dictionary,
  continuous_associations = continuous,
  desert_group_effects = desert_effects,
  quality = quality,
  ranking = ranking,
  legacy_diagnostic = legacy_diagnostic,
  qa = qa
)
stop_unless(identical(names(result), result_names), "Result schema changed.")

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(CONTINUOUS_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(result, OUTPUT_PATH)
atomic_write_csv(continuous, CONTINUOUS_PATH)
atomic_write_csv(desert_effects, DESERT_PATH)
atomic_write_csv(dictionary, DICTIONARY_PATH)
atomic_write_csv(quality, QUALITY_PATH)
atomic_write_csv(ranking, RANKING_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

message("Step 5.1 complete.")
message("Eligible tracts: ", EXPECTED_ELIGIBLE)
message(
  "Largest absolute primary Spearman rho: ",
  ranking$variable[
    ranking$outcome == "E2SFCA continuous" &
      ranking$statistic == "Spearman rho" &
      ranking$rank_absolute_strength == 1L
  ]
)
message(
  "Largest absolute primary Hedges g: ",
  ranking$variable[
    ranking$outcome == "E2SFCA desert" &
      ranking$statistic == "Hedges g (desert minus not)" &
      ranking$rank_absolute_strength == 1L
  ]
)
message("Output SHA-256: ", digest::digest(file = OUTPUT_PATH, algo = "sha256"))
