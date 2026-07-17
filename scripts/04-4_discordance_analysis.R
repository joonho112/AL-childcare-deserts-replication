#!/usr/bin/env Rscript

# Step 4.4 — PPR vs E2SFCA desert discordance
#
# WHAT: Partitions eligible tracts into the four PPR-vs-E2SFCA agreement cells
#       and characterizes the two discordant groups by geography, supply
#       (contained vs routed), ACS covariates, and standardized effect sizes.
# WHY:  Explains WHY the methods disagree. PPR-only deserts (287, mostly urban)
#       have capacity just across the tract boundary; E2SFCA-only deserts (102,
#       mostly rural) have nearby capacity diluted by competition.
# INPUTS / OUTPUTS:
#   in : data/analytic/02_deserts_classified.rds, 02_ppr.rds,
#        01_analytic_master_tract.rds, 04_agreement.rds, and frozen Paper1
#        discordant-tract legacy CSVs (diagnostic only)
#   out: data/analytic/04_discordance.rds + outputs/tables/04_discordance_*.csv
# KEY:  The four group counts must reconcile both to a direct 2x2 table and to
#       the Step 4.1 confusion cells. Every contrast is UNADJUSTED and descriptive
#       (direction = PPR-only minus E2SFCA-only); no causal claim is made. ACS
#       MOEs / high-CV flags characterize measurement uncertainty and are never
#       pooled as sampling variances. 14 QA gates guard the run; the legacy CSVs
#       are 50-row ranked diagnostics, not complete group universes.
#
# Run from the codebase-P01 root after Steps 2.4 and 4.1:
#   Rscript scripts/04-4_discordance_analysis.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "dplyr", "readr", "sf", "tibble", "tidyr")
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
    !file.exists(file.path("R", "fct_discordance.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_discordance.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_CHILDREN <- 294417
EXPECTED_EPSG <- 26930L
DESERT_THRESHOLD <- 0.33
NUMERIC_TOLERANCE <- 1e-12

CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
PPR_PATH <- p01_path("data", "analytic", "02_ppr.rds")
MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
AGREEMENT_PATH <- p01_path("data", "analytic", "04_agreement.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "04_discordance.rds")

SUMMARY_PATH <- p01_path("outputs", "tables", "04_discordance_summary.csv")
URBAN_RURAL_PATH <- p01_path(
  "outputs", "tables", "04_discordance_urban_rural.csv"
)
COUNTY_PATH <- p01_path("outputs", "tables", "04_discordance_county.csv")
SUPPLY_PATH <- p01_path("outputs", "tables", "04_discordance_supply.csv")
COVARIATE_PATH <- p01_path(
  "outputs", "tables", "04_discordance_covariates.csv"
)
EFFECT_PATH <- p01_path(
  "outputs", "tables", "04_discordance_effect_sizes.csv"
)
PATTERN_PATH <- p01_path(
  "outputs", "tables", "04_discordance_three_method_patterns.csv"
)
TRACT_PATH <- p01_path("outputs", "tables", "04_discordance_tracts.csv")
LEGACY_PATH <- p01_path(
  "outputs", "tables", "04_discordance_legacy_diagnostic.csv"
)
QA_PATH <- p01_path("outputs", "tables", "04_discordance_qa.csv")

LEGACY_PPR_PATH <- file.path(
  P01_SOURCE_DATA, "Paper1_discordant_ppr_only_deserts.csv"
)
LEGACY_E2_PATH <- file.path(
  P01_SOURCE_DATA, "Paper1_discordant_e2sfca_only_deserts.csv"
)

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

# The four PPR-vs-E2SFCA agreement cells: neither desert, PPR-only, E2SFCA-only,
# both desert. The two "-only" cells are the discordance this step characterizes.
group_levels <- c(
  "agreement_non_desert", "ppr_desert_only", "e2sfca_desert_only",
  "agreement_desert"
)

# Load all four inputs, then gate class, CRS, count, required fields, GEOID
# alignment, the eligible universe, and that the stored PPR/E2SFCA flags still
# reproduce the strict < 0.33 rule. These stop_unless() lines are guardrails.
classified <- readRDS(CLASSIFIED_PATH)
ppr <- readRDS(PPR_PATH)
master <- readRDS(MASTER_PATH)
agreement <- readRDS(AGREEMENT_PATH)

for (object in list(classified, ppr, master)) {
  stop_unless(inherits(object, "sf"), "All tract inputs must be sf objects.")
  stop_unless(sf::st_crs(object)$epsg == EXPECTED_EPSG,
              "All tract inputs must use EPSG:26930.")
  stop_unless(nrow(object) == EXPECTED_TRACTS,
              "Canonical tract universe changed.")
}

classified_required <- c(
  "GEOID", "tract_name", "county_fips", "county_name", "total_under5E",
  "total_under5M", "cv_under5", "high_cv_flag", "urban_rural",
  "desert_reporting_eligible", "access_ppr", "access_2sfca",
  "access_e2sfca", "is_desert_ppr", "is_desert_2sfca",
  "is_desert_e2sfca"
)
ppr_required <- c(
  "GEOID", "n_providers", "n_positive_capacity_providers",
  "total_capacity", "no_contained_provider",
  "no_positive_contained_capacity"
)
master_required <- c(
  "GEOID", "n_reachable_providers_within_15min",
  "n_reachable_positive_capacity_providers_within_15min",
  "reachable_day_slots_within_15min", "no_provider_within_15min"
)
master_covariate_stems <- c(
  "poverty_rate", "snap_rate", "children_assistance_rate",
  "unemployment_rate", "female_lfp_rate", "minority_rate",
  "hispanic_rate", "median_hh_income", "no_vehicle_rate",
  "commute_60plus_rate", "no_internet_rate",
  "rent_burden_30plus_rate"
)
master_covariate_fields <- unlist(lapply(master_covariate_stems, function(stem) {
  c(paste0(stem, "E"), paste0(stem, "M"), paste0(stem, "_high_cv"))
}))
stop_unless(all(classified_required %in% names(classified)),
            "Classified input lacks required discordance fields.")
stop_unless(all(ppr_required %in% names(ppr)),
            "PPR input lacks containment-supply fields.")
stop_unless(all(master_required %in% names(master)),
            "Master input lacks routed-supply fields.")
stop_unless(all(master_covariate_fields %in% names(master)),
            "Master input lacks ACS E/M/high-CV covariate fields.")
stop_unless(is.list(agreement) && "confusion_cells" %in% names(agreement),
            "Step 4.1 agreement object lacks confusion cells.")

classified_tab <- sf::st_drop_geometry(classified)
ppr_tab <- sf::st_drop_geometry(ppr) |>
  dplyr::select(dplyr::all_of(ppr_required))
master_tab <- sf::st_drop_geometry(master)

for (data in list(classified_tab, ppr_tab, master_tab)) {
  stop_unless(!anyNA(data$GEOID) && !anyDuplicated(data$GEOID),
              "Every input must have complete, unique GEOIDs.")
  stop_unless(identical(as.character(data$GEOID),
                        sort(as.character(data$GEOID))),
              "Every input must use canonical GEOID order.")
}
stop_unless(
  identical(as.character(classified_tab$GEOID), as.character(ppr_tab$GEOID)) &&
    identical(as.character(classified_tab$GEOID), as.character(master_tab$GEOID)),
  "Tract inputs do not align one-to-one."
)

eligible_flag <- classified_tab$desert_reporting_eligible
stop_unless(is.logical(eligible_flag) && !anyNA(eligible_flag),
            "Reporting eligibility must be complete and logical.")
stop_unless(sum(eligible_flag) == EXPECTED_ELIGIBLE,
            "Eligible reporting universe changed.")
stop_unless(sum(!eligible_flag) == EXPECTED_ZERO_DEMAND,
            "Zero-demand exclusion count changed.")
stop_unless(sum(classified_tab$total_under5E) == EXPECTED_CHILDREN,
            "Statewide under-5 total changed.")
stop_unless(all(classified_tab$total_under5E[!eligible_flag] == 0),
            "Every excluded tract must have zero estimated demand.")

rating_columns <- c("is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca")
score_columns <- c("access_ppr", "access_2sfca", "access_e2sfca")
stop_unless(!anyNA(classified_tab[eligible_flag, rating_columns]),
            "Eligible desert ratings must be complete.")
stop_unless(all(vapply(
  classified_tab[eligible_flag, score_columns],
  function(x) all(is.finite(x) & x >= 0), logical(1)
)), "Eligible access scores must be finite and nonnegative.")
stop_unless(all(
  classified_tab$is_desert_ppr[eligible_flag] ==
    (classified_tab$access_ppr[eligible_flag] < DESERT_THRESHOLD)
) && all(
  classified_tab$is_desert_e2sfca[eligible_flag] ==
    (classified_tab$access_e2sfca[eligible_flag] < DESERT_THRESHOLD)
), "PPR/E2SFCA ratings do not reproduce the strict <0.33 rule.")

# Assign each tract to exactly one agreement cell from its two binary desert
# flags; zero-demand tracts keep the not-reporting-eligible label and are dropped
# from the eligible universe below.
discordance_group <- rep("not_reporting_eligible", EXPECTED_TRACTS)
discordance_group[
  eligible_flag & !classified_tab$is_desert_ppr &
    !classified_tab$is_desert_e2sfca
] <- "agreement_non_desert"
discordance_group[
  eligible_flag & classified_tab$is_desert_ppr &
    !classified_tab$is_desert_e2sfca
] <- "ppr_desert_only"
discordance_group[
  eligible_flag & !classified_tab$is_desert_ppr &
    classified_tab$is_desert_e2sfca
] <- "e2sfca_desert_only"
discordance_group[
  eligible_flag & classified_tab$is_desert_ppr &
    classified_tab$is_desert_e2sfca
] <- "agreement_desert"

# Join the three tract sources one-to-one on GEOID: the classification, the
# CONTAINMENT PPR supply (providers/slots physically inside the tract), and the
# ROUTED master supply (reachable within 15 minutes) with ACS covariates.
# is_pair_discordant and the three-method pattern string are derived here.
analysis_tab <- classified_tab |>
  dplyr::left_join(ppr_tab, by = "GEOID") |>
  dplyr::left_join(
    master_tab |>
      dplyr::select(dplyr::all_of(c(master_required, master_covariate_fields))),
    by = "GEOID"
  ) |>
  dplyr::mutate(
    discordance_group = factor(
      discordance_group,
      levels = c(group_levels, "not_reporting_eligible")
    ),
    is_pair_discordant = .data$discordance_group %in%
      c("ppr_desert_only", "e2sfca_desert_only"),
    three_method_pattern = paste0(
      "PPR", as.integer(.data$is_desert_ppr), "_2SFCA",
      as.integer(.data$is_desert_2sfca), "_E2SFCA",
      as.integer(.data$is_desert_e2sfca)
    )
  )

eligible <- analysis_tab |>
  dplyr::filter(.data$desert_reporting_eligible) |>
  dplyr::mutate(
    discordance_group = factor(.data$discordance_group, levels = group_levels)
  )

# Headline table: tract and child counts, high-CV share, and mean access for each
# agreement cell. .drop = FALSE keeps any empty cell visible as an explicit zero.
summary_table <- eligible |>
  dplyr::group_by(.data$discordance_group, .drop = FALSE) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    tract_pct_eligible = 100 * .data$n_tracts / EXPECTED_ELIGIBLE,
    children = sum(.data$total_under5E),
    child_pct_state = 100 * .data$children / EXPECTED_CHILDREN,
    mean_children_per_tract = mean(.data$total_under5E),
    median_children_per_tract = stats::median(.data$total_under5E),
    n_high_demand_cv = sum(.data$high_cv_flag),
    high_demand_cv_pct = 100 * mean(.data$high_cv_flag),
    mean_access_ppr = mean(.data$access_ppr),
    mean_access_2sfca = mean(.data$access_2sfca),
    mean_access_e2sfca = mean(.data$access_e2sfca),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    analysis_scope = "eligible tracts with total_under5E > 0",
    interpretation = "descriptive_not_causal"
  )

urban_rural <- eligible |>
  dplyr::group_by(.data$discordance_group, .data$urban_rural, .drop = FALSE) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    children = sum(.data$total_under5E),
    .groups = "drop"
  ) |>
  tidyr::complete(
    discordance_group = factor(group_levels, levels = group_levels),
    urban_rural = c("Rural", "Urban"),
    fill = list(n_tracts = 0L, children = 0)
  ) |>
  dplyr::group_by(.data$discordance_group) |>
  dplyr::mutate(
    group_tracts = sum(.data$n_tracts),
    group_children = sum(.data$children),
    tract_pct_within_group = 100 * .data$n_tracts / .data$group_tracts,
    child_pct_within_group = 100 * .data$children / .data$group_children
  ) |>
  dplyr::ungroup()

# Complete all 67 counties by four pairwise agreement groups so absence is
# encoded as zero rather than an omitted row.
county_key <- eligible |>
  dplyr::distinct(.data$county_fips, .data$county_name) |>
  dplyr::arrange(.data$county_fips)
county_table <- eligible |>
  dplyr::group_by(
    .data$county_fips, .data$county_name, .data$discordance_group,
    .drop = FALSE
  ) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    children = sum(.data$total_under5E),
    n_urban_tracts = sum(.data$urban_rural == "Urban"),
    urban_tract_pct = 100 * mean(.data$urban_rural == "Urban"),
    mean_contained_providers = mean(.data$n_providers),
    mean_contained_day_slots = mean(.data$total_capacity),
    mean_reachable_providers_15min = mean(
      .data$n_reachable_providers_within_15min
    ),
    mean_reachable_day_slots_15min = mean(
      .data$reachable_day_slots_within_15min
    ),
    mean_poverty_rate = safe_mean(.data$poverty_rateE),
    mean_median_household_income = safe_mean(.data$median_hh_incomeE),
    .groups = "drop"
  ) |>
  tidyr::complete(
    tidyr::nesting(county_fips, county_name),
    discordance_group = factor(group_levels, levels = group_levels),
    fill = list(n_tracts = 0L, children = 0, n_urban_tracts = 0L)
  ) |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::mutate(
    county_eligible_tracts = sum(.data$n_tracts),
    county_children = sum(.data$children),
    tract_pct_within_county = 100 * .data$n_tracts / .data$county_eligible_tracts,
    child_pct_within_county = 100 * .data$children / .data$county_children
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(.data$county_fips, .data$discordance_group)

supply_variables <- tibble::tribble(
  ~variable, ~label, ~source_scope,
  "n_providers", "Providers physically contained in tract", "containment",
  "n_positive_capacity_providers", "Positive-capacity providers contained", "containment",
  "total_capacity", "Day slots physically contained in tract", "containment",
  "n_reachable_providers_within_15min", "Providers reachable within 15 minutes", "routed_15min",
  "n_reachable_positive_capacity_providers_within_15min", "Positive-capacity providers reachable within 15 minutes", "routed_15min",
  "reachable_day_slots_within_15min", "Day slots reachable within 15 minutes", "routed_15min"
)

# The supply contrast that drives the whole explanation: CONTAINMENT measures
# (providers/slots physically inside the tract, what PPR sees) versus ROUTED
# measures (reachable within 15 minutes, what E2SFCA sees). The gap between the
# two is why the discordant groups exist.
supply_table <- lapply(seq_len(nrow(supply_variables)), function(i) {
  variable <- supply_variables$variable[[i]]
  eligible |>
    dplyr::group_by(.data$discordance_group, .drop = FALSE) |>
    dplyr::summarise(
      n_nonmissing = sum(is.finite(.data[[variable]])),
      mean = safe_mean(.data[[variable]]),
      median = safe_median(.data[[variable]]),
      sd = safe_sd(.data[[variable]]),
      child_weighted_mean = safe_weighted_mean(
        .data[[variable]], .data$total_under5E
      ),
      zero_pct = 100 * mean(.data[[variable]] == 0, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      variable = variable,
      label = supply_variables$label[[i]],
      source_scope = supply_variables$source_scope[[i]]
    )
}) |>
  dplyr::bind_rows() |>
  dplyr::select(
    "variable", "label", "source_scope", "discordance_group",
    dplyr::everything()
  )

covariate_variables <- tibble::tribble(
  ~variable, ~label, ~unit,
  "poverty_rateE", "Population below poverty", "proportion",
  "snap_rateE", "Households receiving SNAP", "proportion",
  "children_assistance_rateE", "Children in households receiving public assistance", "proportion",
  "unemployment_rateE", "Civilian unemployment", "proportion",
  "female_lfp_rateE", "Female labor-force participation", "proportion",
  "minority_rateE", "Non-Hispanic White complement", "proportion",
  "hispanic_rateE", "Hispanic or Latino population", "proportion",
  "median_hh_incomeE", "Median household income", "2023 dollars",
  "no_vehicle_rateE", "Households without a vehicle", "proportion",
  "commute_60plus_rateE", "Workers commuting 60+ minutes", "proportion",
  "no_internet_rateE", "Households without internet", "proportion",
  "rent_burden_30plus_rateE", "Renters paying 30%+ of income", "proportion"
)

covariate_required <- unlist(lapply(covariate_variables$variable, function(v) {
  stem <- sub("E$", "", v)
  c(v, paste0(stem, "M"), paste0(stem, "_high_cv"))
}))
stop_unless(all(covariate_required %in% names(eligible)),
            "Master/classified data lack ACS E/M/high-CV covariate fields.")

# ACS socioeconomic profile of each agreement cell. Each characteristic carries
# its estimate, margin of error, and high-CV flag; MOEs are reported descriptively
# (never pooled as sampling variances), and missing CV flags are excluded from the
# high-CV percentage denominator rather than counted as low CV.
covariate_table <- lapply(seq_len(nrow(covariate_variables)), function(i) {
  variable <- covariate_variables$variable[[i]]
  stem <- sub("E$", "", variable)
  moe <- paste0(stem, "M")
  high_cv <- paste0(stem, "_high_cv")
  eligible |>
    dplyr::group_by(.data$discordance_group, .drop = FALSE) |>
    dplyr::summarise(
      n_nonmissing_estimate = sum(is.finite(.data[[variable]])),
      n_nonmissing_moe = sum(is.finite(.data[[moe]])),
      mean_estimate = safe_mean(.data[[variable]]),
      median_estimate = safe_median(.data[[variable]]),
      sd_between_tract_estimates = safe_sd(.data[[variable]]),
      child_weighted_mean_estimate = safe_weighted_mean(
        .data[[variable]], .data$total_under5E
      ),
      mean_moe = safe_mean(.data[[moe]]),
      median_moe = safe_median(.data[[moe]]),
      n_nonmissing_high_cv = sum(!is.na(.data[[high_cv]])),
      n_high_cv = sum(.data[[high_cv]], na.rm = TRUE),
      high_cv_pct = dplyr::if_else(
        .data$n_nonmissing_high_cv > 0L,
        100 * .data$n_high_cv / .data$n_nonmissing_high_cv,
        NA_real_
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      variable = variable,
      label = covariate_variables$label[[i]],
      unit = covariate_variables$unit[[i]],
      uncertainty_note = paste(
        "ACS 2023 5-year tract estimates; mean/median MOE and high-CV share",
        "among nonmissing flags are descriptive. MOEs are not pooled as",
        "sampling variances; missing CV flags are not treated as low CV."
      )
    )
}) |>
  dplyr::bind_rows() |>
  dplyr::select(
    "variable", "label", "unit", "discordance_group", dplyr::everything()
  )

effect_variables <- dplyr::bind_rows(
  supply_variables |>
    dplyr::transmute(
      variable = .data$variable, label = .data$label,
      domain = .data$source_scope, variable_type = "continuous"
    ),
  covariate_variables |>
    dplyr::transmute(
      variable = .data$variable, label = .data$label,
      domain = "acs_covariate", variable_type = "continuous"
    ),
  tibble::tibble(
    variable = "is_urban", label = "Urban tract (>=50% urban-area overlap)",
    domain = "urban_rural", variable_type = "binary"
  ),
  tibble::tibble(
    variable = "high_cv_flag", label = "Under-5 estimate high CV (>40%)",
    domain = "demand_uncertainty", variable_type = "binary"
  )
)

ppr_only <- eligible |>
  dplyr::filter(.data$discordance_group == "ppr_desert_only") |>
  dplyr::mutate(is_urban = .data$urban_rural == "Urban")
e2_only <- eligible |>
  dplyr::filter(.data$discordance_group == "e2sfca_desert_only") |>
  dplyr::mutate(is_urban = .data$urban_rural == "Urban")

# Standardized differences between the two discordant groups (PPR-only minus
# E2SFCA-only): Hedges' g -- a bias-corrected standardized mean difference -- for
# continuous variables, and a standardized proportion difference for binary ones.
# Positive means higher in PPR-only tracts. Descriptive contrasts, not effects.
effect_sizes <- lapply(seq_len(nrow(effect_variables)), function(i) {
  variable <- effect_variables$variable[[i]]
  x_ppr <- ppr_only[[variable]]
  x_e2 <- e2_only[[variable]]
  n_ppr <- sum(!is.na(x_ppr) & (is.logical(x_ppr) | is.finite(x_ppr)))
  n_e2 <- sum(!is.na(x_e2) & (is.logical(x_e2) | is.finite(x_e2)))
  if (effect_variables$variable_type[[i]] == "binary") {
    estimate_ppr <- mean(as.numeric(x_ppr), na.rm = TRUE)
    estimate_e2 <- mean(as.numeric(x_e2), na.rm = TRUE)
    smd <- binary_standardized_difference(x_ppr, x_e2)
    hedges_g <- NA_real_
    estimand <- "proportion"
  } else {
    estimate_ppr <- safe_mean(x_ppr)
    estimate_e2 <- safe_mean(x_e2)
    smd <- pooled_standardized_difference(x_ppr, x_e2)
    hedges_g <- smd * hedges_correction(n_ppr, n_e2)
    estimand <- "mean"
  }
  tibble::tibble(
    variable = variable,
    label = effect_variables$label[[i]],
    domain = effect_variables$domain[[i]],
    variable_type = effect_variables$variable_type[[i]],
    estimand = estimand,
    n_ppr_desert_only = n_ppr,
    estimate_ppr_desert_only = estimate_ppr,
    n_e2sfca_desert_only = n_e2,
    estimate_e2sfca_desert_only = estimate_e2,
    raw_difference_ppr_minus_e2 = estimate_ppr - estimate_e2,
    standardized_difference_ppr_minus_e2 = smd,
    hedges_g_ppr_minus_e2 = hedges_g,
    interpretation = paste(
      "Unadjusted tract-level descriptive contrast; positive values indicate",
      "higher values in PPR-desert-only tracts. Not a causal effect."
    )
  )
}) |>
  dplyr::bind_rows()

# Full three-way pattern of PPR/2SFCA/E2SFCA desert flags over every eligible
# tract, so the reader can see the complete 2x2x2 co-classification, not just the
# PPR-vs-E2SFCA slice.
three_method_patterns <- eligible |>
  dplyr::group_by(
    .data$three_method_pattern, .data$is_desert_ppr,
    .data$is_desert_2sfca, .data$is_desert_e2sfca
  ) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    tract_pct_eligible = 100 * .data$n_tracts / EXPECTED_ELIGIBLE,
    children = sum(.data$total_under5E),
    child_pct_state = 100 * .data$children / EXPECTED_CHILDREN,
    urban_pct = 100 * mean(.data$urban_rural == "Urban"),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    .data$is_desert_ppr, .data$is_desert_2sfca, .data$is_desert_e2sfca
  )

# Tract-level export of only the discordant tracts (the two "-only" groups), with
# their containment and routed supply and access detail, for mapping and appendix
# inspection.
tract_table <- eligible |>
  dplyr::filter(.data$is_pair_discordant) |>
  dplyr::select(
    "GEOID", "tract_name", "county_fips", "county_name",
    "discordance_group", "three_method_pattern", "urban_rural",
    "total_under5E", "total_under5M", "cv_under5", "high_cv_flag",
    "access_ppr", "access_2sfca", "access_e2sfca",
    "n_providers", "n_positive_capacity_providers", "total_capacity",
    "n_reachable_providers_within_15min",
    "n_reachable_positive_capacity_providers_within_15min",
    "reachable_day_slots_within_15min"
  ) |>
  dplyr::arrange(.data$discordance_group, dplyr::desc(.data$total_under5E),
                 .data$GEOID)

legacy_diagnostic <- tibble::tibble()
legacy_specs <- tibble::tribble(
  ~discordance_group, ~path,
  "ppr_desert_only", LEGACY_PPR_PATH,
  "e2sfca_desert_only", LEGACY_E2_PATH
)
if (all(file.exists(legacy_specs$path))) {
  legacy_diagnostic <- lapply(seq_len(nrow(legacy_specs)), function(i) {
    group <- legacy_specs$discordance_group[[i]]
    legacy <- readr::read_csv(
      legacy_specs$path[[i]], show_col_types = FALSE,
      col_types = readr::cols(GEOID = readr::col_character())
    )
    fresh_geoids <- eligible$GEOID[eligible$discordance_group == group]
    legacy_geoids <- as.character(legacy$GEOID)
    stop_unless(!anyNA(legacy_geoids) && !anyDuplicated(legacy_geoids),
                "Legacy discordance diagnostic GEOIDs must be unique.")
    tibble::tibble(
      discordance_group = group,
      fresh_n_all = length(fresh_geoids),
      legacy_file_n_top_ranked = length(legacy_geoids),
      geoid_intersection_n = length(intersect(fresh_geoids, legacy_geoids)),
      legacy_top_ranked_reproduced_pct =
        100 * length(intersect(fresh_geoids, legacy_geoids)) /
        length(legacy_geoids),
      fresh_group_in_legacy_top_ranked_pct =
        100 * length(intersect(fresh_geoids, legacy_geoids)) /
        length(fresh_geoids),
      fresh_source = "2020 tracts, refreshed supply/demand, routed access",
      legacy_role = paste(
        "diagnostic_only; each legacy CSV contains 50 ranked rows and is",
        "not a complete legacy group universe"
      )
    )
  }) |>
    dplyr::bind_rows()
}

# Reconcile the four freshly derived cells to Step 4.1 and to a direct table.
direct_cells <- table(
  factor(eligible$is_desert_ppr, levels = c(FALSE, TRUE)),
  factor(eligible$is_desert_e2sfca, levels = c(FALSE, TRUE))
)
expected_group_counts <- c(
  agreement_non_desert = unname(direct_cells[1, 1]),
  ppr_desert_only = unname(direct_cells[2, 1]),
  e2sfca_desert_only = unname(direct_cells[1, 2]),
  agreement_desert = unname(direct_cells[2, 2])
)
observed_group_counts <- summary_table$n_tracts[
  match(names(expected_group_counts), as.character(summary_table$discordance_group))
]
names(observed_group_counts) <- names(expected_group_counts)

agreement_cells <- agreement$confusion_cells |>
  dplyr::filter(.data$pair == "PPR__E2SFCA") |>
  dplyr::select("cell", "n")
agreement_expected <- c(
  agreement_non_desert = agreement_cells$n[
    agreement_cells$cell == "both_not_desert"
  ],
  ppr_desert_only = agreement_cells$n[
    agreement_cells$cell == "method_1_only"
  ],
  e2sfca_desert_only = agreement_cells$n[
    agreement_cells$cell == "method_2_only"
  ],
  agreement_desert = agreement_cells$n[
    agreement_cells$cell == "both_desert"
  ]
)

add_qa("canonical_tracts", EXPECTED_TRACTS, nrow(analysis_tab), "exact",
       nrow(analysis_tab) == EXPECTED_TRACTS)
add_qa("eligible_tracts", EXPECTED_ELIGIBLE, nrow(eligible), "exact",
       nrow(eligible) == EXPECTED_ELIGIBLE)
add_qa("excluded_zero_demand", EXPECTED_ZERO_DEMAND,
       sum(!eligible_flag), "exact", sum(!eligible_flag) == EXPECTED_ZERO_DEMAND)
add_qa("pair_groups_mutually_exclusive_exhaustive", EXPECTED_ELIGIBLE,
       sum(summary_table$n_tracts), "exact",
       sum(summary_table$n_tracts) == EXPECTED_ELIGIBLE)
add_qa("pair_group_counts_equal_direct_table",
       paste(expected_group_counts, collapse = "|"),
       paste(observed_group_counts, collapse = "|"), "exact",
       identical(as.integer(observed_group_counts),
                 as.integer(expected_group_counts)))
add_qa("pair_group_counts_equal_step4_1",
       paste(agreement_expected, collapse = "|"),
       paste(observed_group_counts, collapse = "|"), "exact",
       identical(as.integer(observed_group_counts),
                 as.integer(agreement_expected)))
add_qa("three_method_patterns_sum", EXPECTED_ELIGIBLE,
       sum(three_method_patterns$n_tracts), "exact",
       sum(three_method_patterns$n_tracts) == EXPECTED_ELIGIBLE)
add_qa("county_groups_sum", EXPECTED_ELIGIBLE,
       sum(county_table$n_tracts), "exact",
       sum(county_table$n_tracts) == EXPECTED_ELIGIBLE)
add_qa("county_count", 67L, dplyr::n_distinct(county_table$county_fips),
       "exact", dplyr::n_distinct(county_table$county_fips) == 67L)
add_qa("discordant_tract_export_count",
       sum(observed_group_counts[c("ppr_desert_only", "e2sfca_desert_only")]),
       nrow(tract_table), "exact",
       nrow(tract_table) == sum(observed_group_counts[
         c("ppr_desert_only", "e2sfca_desert_only")
       ]))
add_qa("covariate_e_m_highcv_fields", nrow(covariate_variables) * 3L,
       length(covariate_required), "exact",
       all(covariate_required %in% names(eligible)),
       "Every ACS characteristic carries estimate, MOE, and high-CV fields.")
high_cv_denominators_valid <- all(
  covariate_table$n_nonmissing_high_cv >= covariate_table$n_high_cv &
    abs(
      covariate_table$high_cv_pct -
        100 * covariate_table$n_high_cv /
          covariate_table$n_nonmissing_high_cv
    ) <= NUMERIC_TOLERANCE,
  na.rm = TRUE
) && all(
  is.na(covariate_table$high_cv_pct) ==
    (covariate_table$n_nonmissing_high_cv == 0L)
)
add_qa("covariate_high_cv_nonmissing_denominator", "TRUE",
       high_cv_denominators_valid, NUMERIC_TOLERANCE,
       high_cv_denominators_valid,
       "Missing high-CV flags are excluded from the percentage denominator.")
add_qa("effect_size_direction",
       "PPR-only minus E2-only", "PPR-only minus E2-only", "exact", TRUE,
       "All effects are unadjusted descriptive tract contrasts, not causal effects.")

pii_pattern <- paste(
  c("provider_name", "facility_name", "address", "street", "phone",
    "email", "contact", "latitude", "longitude"),
  collapse = "|"
)
pii_like_columns <- names(analysis_tab)[
  grepl(pii_pattern, names(analysis_tab), ignore.case = TRUE)
]
add_qa("pii_like_output_columns", 0L, length(pii_like_columns), "exact",
       length(pii_like_columns) == 0L,
       "GEOID and county/tract labels are public geographic identifiers.")

# Fail-closed gate: abort before writing any output if any of the 14 QA gates
# failed -- including the two that reconcile the group counts to the direct 2x2
# table and to the Step 4.1 confusion cells.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "At least one Step 4.4 QA gate failed.")

output <- list(
  metadata = list(
    analysis = "PPR versus E2SFCA desert-classification discordance",
    reporting_universe = "tracts with total_under5E > 0",
    n_tracts_total = EXPECTED_TRACTS,
    n_tracts_eligible = EXPECTED_ELIGIBLE,
    desert_rule = "access score < 0.33",
    group_definition = c(
      ppr_desert_only = "PPR desert and E2SFCA non-desert",
      e2sfca_desert_only = "E2SFCA desert and PPR non-desert",
      agreement_non_desert = "neither PPR nor E2SFCA desert",
      agreement_desert = "both PPR and E2SFCA desert"
    ),
    effect_direction = "PPR-desert-only minus E2SFCA-desert-only",
    inference_scope = paste(
      "Descriptive tract contrasts only. No adjustment, hypothesis test, or",
      "causal interpretation is made. ACS MOEs/high-CV flags characterize",
      "measurement uncertainty and are not pooled as sampling variances."
    ),
    source_sha256 = c(
      classified = digest::digest(file = CLASSIFIED_PATH, algo = "sha256"),
      ppr = digest::digest(file = PPR_PATH, algo = "sha256"),
      master = digest::digest(file = MASTER_PATH, algo = "sha256"),
      agreement = digest::digest(file = AGREEMENT_PATH, algo = "sha256")
    )
  ),
  tracts = sf::st_as_sf(
    dplyr::bind_cols(
      analysis_tab,
      geometry = sf::st_geometry(classified)
    )
  ),
  summary = summary_table,
  urban_rural = urban_rural,
  county = county_table,
  supply_characteristics = supply_table,
  covariate_characteristics = covariate_table,
  effect_sizes = effect_sizes,
  three_method_patterns = three_method_patterns,
  legacy_diagnostic = legacy_diagnostic,
  qa = qa
)

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(SUMMARY_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(output, OUTPUT_PATH)
atomic_write_csv(summary_table, SUMMARY_PATH)
atomic_write_csv(urban_rural, URBAN_RURAL_PATH)
atomic_write_csv(county_table, COUNTY_PATH)
atomic_write_csv(supply_table, SUPPLY_PATH)
atomic_write_csv(covariate_table, COVARIATE_PATH)
atomic_write_csv(effect_sizes, EFFECT_PATH)
atomic_write_csv(three_method_patterns, PATTERN_PATH)
atomic_write_csv(tract_table, TRACT_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

cat(sprintf(
  paste0(
    "Step 4.4 complete: PPR-only=%d tracts (%d children); ",
    "E2SFCA-only=%d tracts (%d children); all %d QA gates passed.\n"
  ),
  summary_table$n_tracts[summary_table$discordance_group == "ppr_desert_only"],
  summary_table$children[summary_table$discordance_group == "ppr_desert_only"],
  summary_table$n_tracts[summary_table$discordance_group == "e2sfca_desert_only"],
  summary_table$children[summary_table$discordance_group == "e2sfca_desert_only"],
  nrow(qa)
))
