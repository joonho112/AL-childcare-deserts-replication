#!/usr/bin/env Rscript

# Step 3.2 — Descriptive-table (Table 1) components
#
# WHAT: Builds every supply, demand, access, and desert-classification piece
#       of Table 1 (overall / urban / rural), the render-ready Table 1 body,
#       and diagnostic reconciliations to Step 3.1 and to legacy Paper 1 CSVs.
# WHY:  Table 1 is the paper's descriptive backbone -- the licensed supply,
#       under-5 demand, and spatial accessibility of child care statewide.
# INPUTS / OUTPUTS:
#   in : data/analytic/01_analytic_master_provider.rds, 01_analytic_master_tract.rds,
#        02_deserts_classified.rds, 03_eda_summaries.rds, and three frozen
#        Paper1_supply_summary_by_* legacy CSVs (diagnostic only)
#   out: data/analytic/03_table1_components.rds, outputs/tables/T1_descriptives.rds,
#        + outputs/tables/03_table1_*.csv
# KEY:  Two QRIS views are kept deliberately separate. ORIGINAL missingness
#       (422 providers with no source tier, cause unknown) is retained as its
#       own category; the ANALYTIC tier instead assigns those 422 to Star 1 for
#       quality-adjusted access. Legacy Paper 1 summaries are diagnostic cross-
#       checks, never targets. Frozen totals: 2,164 providers / 117,062 day
#       slots / 1,436 tracts / 1,409 reporting / 294,417 children / 605 high-CV.
#
# Run from the codebase-P01 root after Steps 2.4 and 3.1:
#   Rscript scripts/03-2_descriptive_tables.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "dplyr", "readr", "sf", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_tables.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_tables.R"))

# Reproducibility guardrails: frozen totals re-asserted in the QA block so any
# drift in the provider, slot, tract, or demand universe aborts the run.
EXPECTED_PROVIDERS <- 2164L
EXPECTED_DAY_SLOTS <- 117062
EXPECTED_TRACTS <- 1436L
EXPECTED_REPORTING_TRACTS <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_TOTAL_UNDER5 <- 294417
EXPECTED_HIGH_CV_REPORTING <- 605L
DESERT_THRESHOLD <- 0.33

PROVIDER_PATH <- p01_path("data", "analytic", "01_analytic_master_provider.rds")
TRACT_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
EDA_PATH <- p01_path("data", "analytic", "03_eda_summaries.rds")
COMPONENT_PATH <- p01_path("data", "analytic", "03_table1_components.rds")
TABLE_PATH <- p01_path("outputs", "tables", "T1_descriptives.rds")
TABLE_DIR <- p01_path("outputs", "tables")

LEGACY_TYPE_PATH <- file.path(P01_SOURCE_DATA, "Paper1_supply_summary_by_type.csv")
LEGACY_TIER_PATH <- file.path(P01_SOURCE_DATA, "Paper1_supply_summary_by_tier.csv")
LEGACY_COUNTY_PATH <- file.path(P01_SOURCE_DATA, "Paper1_supply_summary_by_county.csv")

dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

# Atomic writers: write to a temp file then rename, so an interrupted run cannot
# leave a partially written table or RDS in the outputs.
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

# QA ledger: add_qa() appends a pass/fail row; the run aborts before writing if
# any check failed, so the published tables never reflect a failed reconciliation.
qa_rows <- list()
add_qa <- function(check_id, expected, observed, passed, note = "") {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    passed = isTRUE(passed),
    note = as.character(note)
  )
  invisible(passed)
}

input_paths <- c(PROVIDER_PATH, TRACT_PATH, CLASSIFIED_PATH, EDA_PATH,
                 LEGACY_TYPE_PATH, LEGACY_TIER_PATH, LEGACY_COUNTY_PATH)
stop_unless(all(file.exists(input_paths)),
            paste("Missing Step 3.2 input:", paste(input_paths[!file.exists(input_paths)],
                                                   collapse = ", ")))

# Load inputs, then gate class, CRS, row counts, required fields, GEOID order,
# and demand agreement between master and classified. These stop_unless() lines
# are intentional guardrails that keep Table 1 anchored to the canonical data.
providers_sf <- readRDS(PROVIDER_PATH)
tracts_sf <- readRDS(TRACT_PATH)
classified_sf <- readRDS(CLASSIFIED_PATH)
eda <- readRDS(EDA_PATH)

stop_unless(inherits(providers_sf, "sf"), "Provider master must be sf.")
stop_unless(inherits(tracts_sf, "sf"), "Tract master must be sf.")
stop_unless(inherits(classified_sf, "sf"), "Classified tracts must be sf.")
stop_unless(sf::st_crs(providers_sf)$epsg == 26930L, "Provider CRS changed.")
stop_unless(sf::st_crs(tracts_sf)$epsg == 26930L, "Tract CRS changed.")
stop_unless(sf::st_crs(classified_sf) == sf::st_crs(tracts_sf),
            "Classified tract CRS changed.")
stop_unless(nrow(providers_sf) == EXPECTED_PROVIDERS, "Provider universe changed.")
stop_unless(nrow(tracts_sf) == EXPECTED_TRACTS, "Tract universe changed.")
stop_unless(nrow(classified_sf) == EXPECTED_TRACTS, "Classified universe changed.")

required_provider <- c(
  "facility_id", "county", "facility_type", "day_capacity",
  "facility_tier_original", "facility_tier", "was_originally_rated",
  "is_high_quality", "capacity_qa_linear"
)
required_tract <- c(
  "GEOID", "county_fips", "county_name", "total_under5E", "total_under5M",
  "cv_under5", "high_cv_flag", "is_zero_demand", "urban_rural"
)
required_classified <- c(
  "GEOID", "total_under5E", "desert_reporting_eligible", "access_ppr",
  "access_2sfca", "access_e2sfca", "is_desert_ppr", "is_desert_2sfca",
  "is_desert_e2sfca", "desert_category_ppr", "desert_category_2sfca",
  "desert_category_e2sfca"
)
stop_unless(all(required_provider %in% names(providers_sf)),
            "Provider master lacks required table fields.")
stop_unless(all(required_tract %in% names(tracts_sf)),
            "Tract master lacks required table fields.")
stop_unless(all(required_classified %in% names(classified_sf)),
            "Classified input lacks required table fields.")

providers <- sf::st_drop_geometry(providers_sf)
tracts <- sf::st_drop_geometry(tracts_sf)
classified <- sf::st_drop_geometry(classified_sf)

stop_unless(!anyNA(providers$facility_id) && !anyDuplicated(providers$facility_id),
            "Provider IDs are incomplete or duplicated.")
stop_unless(!anyNA(tracts$GEOID) && !anyDuplicated(tracts$GEOID),
            "Tract GEOIDs are incomplete or duplicated.")
stop_unless(identical(as.character(tracts$GEOID), as.character(classified$GEOID)),
            "Classified rows are not in canonical GEOID order.")
stop_unless(max(abs(tracts$total_under5E - classified$total_under5E)) == 0,
            "Demand estimates differ between master and classified data.")
stop_unless(identical(!tracts$is_zero_demand,
                      classified$desert_reporting_eligible),
            "Reporting eligibility differs from the nonzero-demand rule.")
stop_unless(all(is.finite(providers$day_capacity)) &&
              all(providers$day_capacity >= 0), "Day capacity is invalid.")
stop_unless(all(is.finite(tracts$total_under5E)) &&
              all(tracts$total_under5E >= 0), "Demand estimates are invalid.")
stop_unless(is.list(eda) && !is.null(eda$distribution_summary),
            "Step 3.1 EDA bundle is malformed.")

# Privacy gate: the provider master must carry no direct-identifier field before
# any aggregate is derived from it; the aggregate pattern additionally forbids
# facility_id from surviving into the shared table objects.
privacy_pattern <- paste(
  c("facility_name", "address", "phone", "director", "consultant", "contact",
    "licensee", "pastor", "license_number", "provider_id"),
  collapse = "|"
)
aggregate_privacy_pattern <- paste(
  c(privacy_pattern, "facility_id"),
  collapse = "|"
)
stop_unless(!any(grepl(privacy_pattern, names(providers), ignore.case = TRUE)),
            "Provider master unexpectedly contains a PII-like field.")

# One row per access method maps a short key to its display label and to the
# access, desert-flag, and category columns, so every downstream summary loops
# over the three measures identically.
method_dictionary <- tibble::tribble(
  ~method, ~method_label, ~access_field, ~desert_field, ~category_field,
  "ppr", "Provider-to-population ratio (PPR)", "access_ppr", "is_desert_ppr", "desert_category_ppr",
  "2sfca", "Two-step floating catchment area (2SFCA)", "access_2sfca", "is_desert_2sfca", "desert_category_2sfca",
  "e2sfca", "Enhanced two-step floating catchment area (E2SFCA)", "access_e2sfca", "is_desert_e2sfca", "desert_category_e2sfca"
)

# Supply components ---------------------------------------------------------
supply_by_type <- providers |>
  dplyr::mutate(facility_type = as.character(.data$facility_type)) |>
  dplyr::group_by(.data$facility_type) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    pct_providers = 100 * .data$n_providers / nrow(providers),
    total_day_slots = sum(.data$day_capacity),
    pct_day_slots = 100 * .data$total_day_slots / sum(providers$day_capacity),
    mean_day_slots = mean(.data$day_capacity),
    median_day_slots = stats::median(.data$day_capacity),
    n_zero_day_slots = sum(.data$day_capacity == 0),
    n_high_quality = sum(.data$is_high_quality),
    pct_high_quality = 100 * .data$n_high_quality / .data$n_providers,
    n_originally_unrated = sum(!.data$was_originally_rated),
    total_qa_linear = sum(.data$capacity_qa_linear),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$total_day_slots), .data$facility_type)

# ORIGINAL QRIS view. 422 providers have no source tier; because the source does
# not establish why, missingness is kept as its own labeled category here and is
# NOT folded into Star 1. (The analytic tier below makes the opposite choice.)
qris_original_levels <- c(
  "Star 1", "Star 2", "Star 3", "Star 4", "Star 5",
  "Original QRIS tier missing"
)
supply_by_qris_original <- providers |>
  dplyr::mutate(
    qris_original = dplyr::if_else(
      is.na(.data$facility_tier_original),
      "Original QRIS tier missing",
      as.character(.data$facility_tier_original)
    ),
    qris_original = factor(.data$qris_original, levels = qris_original_levels)
  ) |>
  dplyr::group_by(.data$qris_original, .drop = FALSE) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    pct_providers = 100 * .data$n_providers / nrow(providers),
    total_day_slots = sum(.data$day_capacity),
    pct_day_slots = 100 * .data$total_day_slots / sum(providers$day_capacity),
    mean_day_slots = mean(.data$day_capacity),
    median_day_slots = stats::median(.data$day_capacity),
    n_high_quality_analytic = sum(.data$is_high_quality),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    qris_original = as.character(.data$qris_original),
    field_definition = dplyr::if_else(
      .data$qris_original == "Original QRIS tier missing",
      "Original QRIS tier is missing; the source does not establish why, so missingness is retained as a separate category.",
      "Observed original QRIS tier."
    )
  )

# ANALYTIC tier view. The same 422 originally unrated providers are assigned
# Star 1 here (per the project's QRIS-unrated = Star 1 decision) so they enter
# the quality-adjusted access calculation; kept separate from the view above.
supply_by_analytic_tier <- providers |>
  dplyr::mutate(analytic_tier = as.character(.data$facility_tier)) |>
  dplyr::group_by(.data$analytic_tier) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    pct_providers = 100 * .data$n_providers / nrow(providers),
    total_day_slots = sum(.data$day_capacity),
    pct_day_slots = 100 * .data$total_day_slots / sum(providers$day_capacity),
    mean_day_slots = mean(.data$day_capacity),
    median_day_slots = stats::median(.data$day_capacity),
    n_originally_unrated = sum(!.data$was_originally_rated),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    field_definition = "Analytic tier; 422 providers with missing original QRIS tier are assigned Star 1 for quality adjustment."
  )

county_universe <- tracts |>
  dplyr::distinct(.data$county_fips, .data$county_name) |>
  dplyr::mutate(county = strip_county_suffix(.data$county_name)) |>
  dplyr::arrange(.data$county_fips)

# Supply aggregated by REGISTRY county (the administrative county on the license),
# not the routed/coordinate county. right_join to the 67-county universe so every
# county appears even when it has zero providers.
supply_by_county <- providers |>
  dplyr::mutate(
    county = dplyr::recode(as.character(.data$county), "Dekalb" = "DeKalb")
  ) |>
  dplyr::group_by(.data$county) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    total_day_slots = sum(.data$day_capacity),
    mean_day_slots = mean(.data$day_capacity),
    median_day_slots = stats::median(.data$day_capacity),
    n_high_quality = sum(.data$is_high_quality),
    n_originally_unrated = sum(!.data$was_originally_rated),
    total_qa_linear = sum(.data$capacity_qa_linear),
    .groups = "drop"
  ) |>
  dplyr::right_join(county_universe, by = "county") |>
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(c("n_providers", "total_day_slots", "n_high_quality",
                      "n_originally_unrated", "total_qa_linear")),
      ~ tidyr::replace_na(.x, 0)
    ),
    mean_day_slots = dplyr::if_else(.data$n_providers > 0,
                                    .data$mean_day_slots, NA_real_),
    median_day_slots = dplyr::if_else(.data$n_providers > 0,
                                      .data$median_day_slots, NA_real_)
  ) |>
  dplyr::select(dplyr::all_of(c("county_fips", "county_name", "county")),
                dplyr::everything()) |>
  dplyr::arrange(.data$county_fips)

# Demand components ---------------------------------------------------------
demand_universes <- tibble::tibble(
  universe = c(
    "All census tracts",
    "Reporting: positive under-5 estimate",
    "Reporting: CV <= 0.40",
    "Reporting: CV > 0.40"
  ),
  include = list(
    rep(TRUE, nrow(tracts)),
    !tracts$is_zero_demand,
    !tracts$is_zero_demand & !tracts$high_cv_flag,
    !tracts$is_zero_demand & tracts$high_cv_flag
  )
)

# Demand by universe. total_under5_estimate is a plain arithmetic sum; the RSS
# of tract MOEs is a descriptive propagated margin (root of summed squared tract
# MOEs), NOT a substitute for a published state-level ACS margin of error.
demand_summary <- dplyr::bind_rows(lapply(seq_len(nrow(demand_universes)), function(i) {
  keep <- demand_universes$include[[i]]
  d <- tracts[keep, , drop = FALSE]
  dist <- numeric_distribution(d$total_under5E)
  tibble::tibble(
    universe = demand_universes$universe[[i]],
    n_tracts = nrow(d),
    total_under5_estimate = sum(d$total_under5E),
    rss_of_tract_moe = sqrt(sum(d$total_under5M^2)),
    n_zero_demand = sum(d$is_zero_demand),
    n_high_cv = sum(d$high_cv_flag, na.rm = TRUE),
    mean_under5 = dist$mean,
    sd_under5 = dist$sd,
    min_under5 = dist$min,
    p25_under5 = dist$p25,
    median_under5 = dist$median,
    p75_under5 = dist$p75,
    max_under5 = dist$max,
    median_moe = stats::median(d$total_under5M),
    median_cv = stats::median(d$cv_under5, na.rm = TRUE),
    weighting = "Unweighted tract distribution; statewide count is an arithmetic sum",
    moe_note = "RSS of tract MOEs is a descriptive propagated quantity, not a replacement for a published state-level ACS MOE."
  )
}))

demand_distribution <- dplyr::bind_rows(
  numeric_distribution(tracts$total_under5E) |>
    dplyr::mutate(variable = "Under-5 estimate", unit = "children"),
  numeric_distribution(tracts$total_under5M) |>
    dplyr::mutate(variable = "Under-5 90% MOE", unit = "children"),
  numeric_distribution(tracts$cv_under5) |>
    dplyr::mutate(variable = "Under-5 coefficient of variation", unit = "ratio")
) |>
  dplyr::select(dplyr::all_of(c("variable", "unit")), dplyr::everything())

# Access, category, urban/rural, and county components ----------------------
analysis <- tracts |>
  dplyr::select(dplyr::all_of(c(
    "GEOID", "county_fips", "county_name", "total_under5E", "total_under5M",
    "cv_under5", "high_cv_flag", "is_zero_demand", "urban_rural"
  ))) |>
  dplyr::left_join(
    classified |>
      dplyr::select(dplyr::all_of(c("GEOID", "desert_reporting_eligible")),
                    dplyr::starts_with("access_"), dplyr::starts_with("is_desert_"),
                    dplyr::starts_with("desert_category_")),
    by = "GEOID"
  )

eligible <- analysis |>
  dplyr::filter(.data$desert_reporting_eligible)

# Access and desert rates per method within the 1,409 reporting tracts. Each
# quantity is reported both unweighted (equal weight per tract) and child-
# weighted (by ACS under-5 count): the two answer different policy questions --
# "what share of places" versus "what share of children".
access_summary <- dplyr::bind_rows(lapply(seq_len(nrow(method_dictionary)), function(i) {
  m <- method_dictionary[i, ]
  score <- eligible[[m$access_field]]
  desert <- eligible[[m$desert_field]]
  dist <- numeric_distribution(score)
  tibble::tibble(
    method = m$method,
    method_label = m$method_label,
    n_eligible_tracts = nrow(eligible),
    n_defined = dist$n_defined,
    mean_unweighted = dist$mean,
    sd_unweighted = dist$sd,
    min = dist$min,
    p25 = dist$p25,
    median = dist$median,
    p75 = dist$p75,
    max = dist$max,
    mean_child_weighted = weighted_mean_safe(score, eligible$total_under5E),
    n_desert_tracts = sum(desert),
    desert_tract_rate_unweighted = mean(desert),
    children_in_desert_tracts = sum(eligible$total_under5E[desert]),
    desert_child_rate_weighted = weighted_share_safe(desert, eligible$total_under5E),
    threshold = DESERT_THRESHOLD,
    universe = "1,409 positive-demand tracts",
    access_weighting_note = "Distribution statistics are unweighted across tracts; mean_child_weighted weights by total_under5E.",
    desert_weighting_note = "desert_tract_rate is unweighted; desert_child_rate weights the binary tract label by total_under5E."
  )
}))

category_levels <- c("No Access", "Severe Desert", "Desert", "Shortage",
                     "Adequate", "Excess Supply")
access_category_distribution <- dplyr::bind_rows(lapply(seq_len(nrow(method_dictionary)), function(i) {
  m <- method_dictionary[i, ]
  eligible |>
    dplyr::mutate(
      category = factor(as.character(.data[[m$category_field]]),
                        levels = category_levels)
    ) |>
    dplyr::group_by(.data$category, .drop = FALSE) |>
    dplyr::summarise(
      n_tracts = dplyr::n(),
      tract_rate_unweighted = .data$n_tracts / nrow(eligible),
      n_children = sum(.data$total_under5E),
      child_rate_weighted = .data$n_children / sum(eligible$total_under5E),
      .groups = "drop"
    ) |>
    dplyr::mutate(method = m$method, method_label = m$method_label, .before = 1L)
}))

# Urban vs rural under the PRIMARY definition (Urban when >=50% of tract area is
# covered by a 2020 Census urban-area polygon); feeds the urban/rural columns of
# Table 1.
urban_rural_summary <- dplyr::bind_rows(lapply(seq_len(nrow(method_dictionary)), function(i) {
  m <- method_dictionary[i, ]
  eligible |>
    dplyr::group_by(.data$urban_rural, .drop = FALSE) |>
    dplyr::summarise(
      n_tracts = dplyr::n(),
      total_under5 = sum(.data$total_under5E),
      mean_access_unweighted = mean(.data[[m$access_field]]),
      median_access_unweighted = stats::median(.data[[m$access_field]]),
      mean_access_child_weighted = weighted_mean_safe(
        .data[[m$access_field]], .data$total_under5E
      ),
      n_desert_tracts = sum(.data[[m$desert_field]]),
      desert_tract_rate_unweighted = mean(.data[[m$desert_field]]),
      children_in_desert_tracts = sum(
        .data$total_under5E[.data[[m$desert_field]]]
      ),
      desert_child_rate_weighted = weighted_share_safe(
        .data[[m$desert_field]], .data$total_under5E
      ),
      n_high_cv_tracts = sum(.data$high_cv_flag),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      method = m$method,
      method_label = m$method_label,
      universe = "Positive-demand tracts",
      urban_definition = "Primary 2020 urban-area overlap: Urban if overlap share >= 0.50",
      .before = 1L
    )
}))

county_demand <- analysis |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    n_reporting_tracts = sum(.data$desert_reporting_eligible),
    total_under5 = sum(.data$total_under5E),
    n_high_cv_reporting_tracts = sum(.data$high_cv_flag &
                                       .data$desert_reporting_eligible),
    .groups = "drop"
  )

county_access <- dplyr::bind_rows(lapply(seq_len(nrow(method_dictionary)), function(i) {
  m <- method_dictionary[i, ]
  eligible |>
    dplyr::group_by(.data$county_fips, .data$county_name) |>
    dplyr::summarise(
      mean_access_unweighted = mean(.data[[m$access_field]]),
      median_access_unweighted = stats::median(.data[[m$access_field]]),
      mean_access_child_weighted = weighted_mean_safe(
        .data[[m$access_field]], .data$total_under5E
      ),
      n_desert_tracts = sum(.data[[m$desert_field]]),
      desert_tract_rate_unweighted = mean(.data[[m$desert_field]]),
      children_in_desert_tracts = sum(
        .data$total_under5E[.data[[m$desert_field]]]
      ),
      desert_child_rate_weighted = weighted_share_safe(
        .data[[m$desert_field]], .data$total_under5E
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(method = m$method, .before = 1L)
}))

county_access_wide <- county_access |>
  tidyr::pivot_wider(
    id_cols = dplyr::all_of(c("county_fips", "county_name")),
    names_from = dplyr::all_of("method"),
    values_from = dplyr::all_of(c(
      "mean_access_unweighted", "median_access_unweighted",
      "mean_access_child_weighted", "n_desert_tracts",
      "desert_tract_rate_unweighted", "children_in_desert_tracts",
      "desert_child_rate_weighted"
    )),
    names_glue = "{method}_{.value}"
  )

county_components <- county_demand |>
  dplyr::left_join(
    supply_by_county |>
      dplyr::select(dplyr::all_of(c(
        "county_fips", "n_providers", "total_day_slots", "n_high_quality",
        "n_originally_unrated"
      ))),
    by = "county_fips"
  ) |>
  dplyr::left_join(county_access_wide,
                   by = c("county_fips", "county_name")) |>
  dplyr::mutate(
    slots_per_child_county_total = dplyr::if_else(
      .data$total_under5 > 0,
      .data$total_day_slots / .data$total_under5,
      NA_real_
    )
  ) |>
  dplyr::arrange(.data$county_fips)

# Render-ready core Table 1 body -------------------------------------------
ur_value <- function(method, group, field) {
  value <- urban_rural_summary[
    urban_rural_summary$method == method &
      as.character(urban_rural_summary$urban_rural) == group,
    field,
    drop = TRUE
  ]
  stop_unless(length(value) == 1L, paste("Missing urban/rural cell:", method, group, field))
  as.numeric(value)
}

t1_table_body <- dplyr::bind_rows(
  make_metric_row("Supply", 1, "Licensed providers", "count", "None",
                  nrow(providers), denominator_note = "Coordinate-complete analytic provider universe"),
  make_metric_row("Supply", 2, "Licensed day slots", "slots", "None",
                  sum(providers$day_capacity), denominator_note = "Zero-day licensed records retained"),
  make_metric_row("Supply", 3, "Original QRIS tier missing", "providers", "None",
                  sum(!providers$was_originally_rated),
                  denominator_note = "Original QRIS field; distinct from analytic Star 1 imputation"),
  make_metric_row("Demand", 10, "Census tracts", "count", "None", nrow(tracts),
                  sum(tracts$urban_rural == "Urban"), sum(tracts$urban_rural == "Rural"),
                  "All canonical 2020 tracts with positive land area or population"),
  make_metric_row("Demand", 11, "Reporting-eligible tracts", "count", "None", nrow(eligible),
                  sum(eligible$urban_rural == "Urban"), sum(eligible$urban_rural == "Rural"),
                  "Positive under-5 ACS estimate"),
  make_metric_row("Demand", 12, "Children under age 5", "children", "None",
                  sum(tracts$total_under5E),
                  sum(tracts$total_under5E[tracts$urban_rural == "Urban"]),
                  sum(tracts$total_under5E[tracts$urban_rural == "Rural"]),
                  "ACS 2019-2023 five-year tract estimates, summed"),
  make_metric_row("Demand", 13, "High-CV reporting tracts", "count", "None",
                  sum(eligible$high_cv_flag),
                  sum(eligible$high_cv_flag[eligible$urban_rural == "Urban"]),
                  sum(eligible$high_cv_flag[eligible$urban_rural == "Rural"]),
                  "CV > 0.40; zero-demand tracts excluded")
)

for (i in seq_len(nrow(method_dictionary))) {
  m <- method_dictionary[i, ]
  a <- access_summary[access_summary$method == m$method, ]
  t1_table_body <- dplyr::bind_rows(
    t1_table_body,
    make_metric_row(
      "Access", 20 + i, paste0("Mean ", toupper(m$method), " access"),
      "slots per child", "Unweighted tracts", a$mean_unweighted,
      ur_value(m$method, "Urban", "mean_access_unweighted"),
      ur_value(m$method, "Rural", "mean_access_unweighted"),
      "Positive-demand reporting universe"
    ),
    make_metric_row(
      "Access", 30 + i, paste0("Child-weighted mean ", toupper(m$method), " access"),
      "slots per child", "Children under age 5", a$mean_child_weighted,
      ur_value(m$method, "Urban", "mean_access_child_weighted"),
      ur_value(m$method, "Rural", "mean_access_child_weighted"),
      "Weights are total_under5E within the reporting universe"
    ),
    make_metric_row(
      "Desert classification", 40 + i,
      paste0(toupper(m$method), " desert rate"), "proportion",
      "Unweighted tracts", a$desert_tract_rate_unweighted,
      ur_value(m$method, "Urban", "desert_tract_rate_unweighted"),
      ur_value(m$method, "Rural", "desert_tract_rate_unweighted"),
      "Access < 0.33; positive-demand reporting universe"
    ),
    make_metric_row(
      "Desert classification", 50 + i,
      paste0(toupper(m$method), " child-weighted desert rate"), "proportion",
      "Children under age 5", a$desert_child_rate_weighted,
      ur_value(m$method, "Urban", "desert_child_rate_weighted"),
      ur_value(m$method, "Rural", "desert_child_rate_weighted"),
      "Binary tract classification weighted by total_under5E"
    )
  )
}
t1_table_body <- t1_table_body |>
  dplyr::arrange(.data$row_order)

display_spec <- tibble::tribble(
  ~unit, ~suggested_digits, ~suggested_gt_format,
  "count", 0L, "fmt_number(sep_mark = ',', decimals = 0)",
  "providers", 0L, "fmt_number(sep_mark = ',', decimals = 0)",
  "slots", 0L, "fmt_number(sep_mark = ',', decimals = 0)",
  "children", 0L, "fmt_number(sep_mark = ',', decimals = 0)",
  "slots per child", 3L, "fmt_number(decimals = 3)",
  "proportion", 1L, "fmt_percent(decimals = 1)"
)

# Legacy supply summaries are diagnostic only ------------------------------
legacy_type <- readr::read_csv(LEGACY_TYPE_PATH, show_col_types = FALSE) |>
  dplyr::mutate(
    facility_type = dplyr::recode(
      as.character(.data$facility_type),
      "University/Other" = "Excepted (University/Other)"
    )
  )
legacy_tier <- readr::read_csv(LEGACY_TIER_PATH, show_col_types = FALSE)
legacy_county <- readr::read_csv(LEGACY_COUNTY_PATH, show_col_types = FALSE)

comparison_rows <- list()
add_comparison <- function(component, group, metric, fresh, legacy,
                           tolerance = 1e-10, note = "") {
  comparison_rows[[length(comparison_rows) + 1L]] <<- tibble::tibble(
    component = component,
    group = as.character(group),
    metric = metric,
    fresh_value = as.numeric(fresh),
    legacy_value = as.numeric(legacy),
    difference_fresh_minus_legacy = as.numeric(fresh) - as.numeric(legacy),
    tolerance = tolerance,
    matched = isTRUE(abs(as.numeric(fresh) - as.numeric(legacy)) <= tolerance),
    comparison_role = "diagnostic_only",
    note = note
  )
}

type_compare <- supply_by_type |>
  dplyr::left_join(legacy_type, by = "facility_type", suffix = c("_fresh", "_legacy"))
for (i in seq_len(nrow(type_compare))) {
  add_comparison("supply_by_type", type_compare$facility_type[[i]], "n_providers",
                 type_compare$n_providers_fresh[[i]], type_compare$n_providers_legacy[[i]])
  add_comparison("supply_by_type", type_compare$facility_type[[i]], "day_slots",
                 type_compare$total_day_slots[[i]], type_compare$total_capacity[[i]],
                 note = "Fresh label is day slots; legacy label was total_capacity but used the same day-capacity field.")
}
tier_compare <- supply_by_analytic_tier |>
  dplyr::left_join(legacy_tier, by = c("analytic_tier" = "facility_tier"),
                   suffix = c("_fresh", "_legacy"))
for (i in seq_len(nrow(tier_compare))) {
  add_comparison("supply_by_analytic_tier", tier_compare$analytic_tier[[i]], "n_providers",
                 tier_compare$n_providers_fresh[[i]], tier_compare$n_providers_legacy[[i]])
  add_comparison("supply_by_analytic_tier", tier_compare$analytic_tier[[i]], "day_slots",
                 tier_compare$total_day_slots[[i]], tier_compare$total_capacity[[i]],
                 note = "Legacy tier summary also used the analytic tier with originally missing values assigned Star 1.")
}
county_compare <- supply_by_county |>
  dplyr::left_join(legacy_county, by = "county", suffix = c("_fresh", "_legacy"))
for (i in seq_len(nrow(county_compare))) {
  add_comparison("supply_by_county", county_compare$county[[i]], "n_providers",
                 county_compare$n_providers_fresh[[i]], county_compare$n_providers_legacy[[i]])
  add_comparison("supply_by_county", county_compare$county[[i]], "day_slots",
                 county_compare$total_day_slots[[i]], county_compare$total_capacity[[i]],
                 note = "Fresh label is day slots; legacy total_capacity was generated from the same day-capacity source field.")
}
legacy_supply_comparison <- dplyr::bind_rows(comparison_rows)

# QA and deterministic bundles ---------------------------------------------
# Reconcile the freshly counted deserts to the Step 2.4 headline counts
# (PPR 875 / 2SFCA 647 / E2SFCA 690) and every reporting-universe access
# statistic back to Step 3.1 within numeric tolerance -- see the QA rows below.
desert_expected <- c(ppr = 875L, `2sfca` = 647L, e2sfca = 690L)
desert_observed <- stats::setNames(access_summary$n_desert_tracts,
                                   access_summary$method)
eda_reporting <- eda$access_universe_sensitivity |>
  dplyr::filter(.data$universe == "reporting_nonzero_demand") |>
  dplyr::select(dplyr::all_of(c(
    "method", "n_tracts", "mean", "median", "child_weighted_mean",
    "n_below_desert_threshold"
  )))
eda_reconciliation <- access_summary |>
  dplyr::select(dplyr::all_of(c(
    "method", "n_eligible_tracts", "mean_unweighted", "median",
    "mean_child_weighted", "n_desert_tracts"
  ))) |>
  dplyr::left_join(eda_reporting, by = "method", suffix = c("_table1", "_eda"))
eda_numeric_differences <- c(
  eda_reconciliation$n_eligible_tracts - eda_reconciliation$n_tracts,
  eda_reconciliation$mean_unweighted - eda_reconciliation$mean,
  eda_reconciliation$median_table1 - eda_reconciliation$median_eda,
  eda_reconciliation$mean_child_weighted - eda_reconciliation$child_weighted_mean,
  eda_reconciliation$n_desert_tracts - eda_reconciliation$n_below_desert_threshold
)

add_qa("provider_rows", EXPECTED_PROVIDERS, nrow(providers),
       nrow(providers) == EXPECTED_PROVIDERS)
add_qa("provider_day_slots", EXPECTED_DAY_SLOTS, sum(providers$day_capacity),
       sum(providers$day_capacity) == EXPECTED_DAY_SLOTS)
add_qa("supply_type_provider_reconciliation", EXPECTED_PROVIDERS,
       sum(supply_by_type$n_providers),
       sum(supply_by_type$n_providers) == EXPECTED_PROVIDERS)
add_qa("supply_type_slot_reconciliation", EXPECTED_DAY_SLOTS,
       sum(supply_by_type$total_day_slots),
       sum(supply_by_type$total_day_slots) == EXPECTED_DAY_SLOTS)
add_qa("qris_original_provider_reconciliation", EXPECTED_PROVIDERS,
       sum(supply_by_qris_original$n_providers),
       sum(supply_by_qris_original$n_providers) == EXPECTED_PROVIDERS)
add_qa("qris_original_missing_na", 422L,
       supply_by_qris_original$n_providers[
         supply_by_qris_original$qris_original == "Original QRIS tier missing"
       ],
       supply_by_qris_original$n_providers[
         supply_by_qris_original$qris_original == "Original QRIS tier missing"
       ] == 422L,
       "Original QRIS tier NA is retained without assigning a cause; analytic tier separately assigns these providers Star 1.")
add_qa("analytic_tier_provider_reconciliation", EXPECTED_PROVIDERS,
       sum(supply_by_analytic_tier$n_providers),
       sum(supply_by_analytic_tier$n_providers) == EXPECTED_PROVIDERS)
add_qa("county_provider_reconciliation", EXPECTED_PROVIDERS,
       sum(supply_by_county$n_providers),
       sum(supply_by_county$n_providers) == EXPECTED_PROVIDERS)
add_qa("county_slot_reconciliation", EXPECTED_DAY_SLOTS,
       sum(supply_by_county$total_day_slots),
       sum(supply_by_county$total_day_slots) == EXPECTED_DAY_SLOTS)
add_qa("canonical_tract_rows", EXPECTED_TRACTS, nrow(tracts),
       nrow(tracts) == EXPECTED_TRACTS)
add_qa("reporting_tract_rows", EXPECTED_REPORTING_TRACTS, nrow(eligible),
       nrow(eligible) == EXPECTED_REPORTING_TRACTS)
add_qa("zero_demand_tracts", EXPECTED_ZERO_DEMAND, sum(tracts$is_zero_demand),
       sum(tracts$is_zero_demand) == EXPECTED_ZERO_DEMAND)
add_qa("total_under5", EXPECTED_TOTAL_UNDER5, sum(tracts$total_under5E),
       sum(tracts$total_under5E) == EXPECTED_TOTAL_UNDER5)
add_qa("high_cv_reporting_tracts", EXPECTED_HIGH_CV_REPORTING,
       sum(eligible$high_cv_flag),
       sum(eligible$high_cv_flag) == EXPECTED_HIGH_CV_REPORTING)
add_qa("county_rows", 67L, nrow(county_components),
       nrow(county_components) == 67L)
add_qa("classified_headline_desert_counts",
       paste(desert_expected, collapse = "/"),
       paste(desert_observed[names(desert_expected)], collapse = "/"),
       identical(as.integer(desert_observed[names(desert_expected)]),
                 as.integer(desert_expected)),
       "PPR/2SFCA/E2SFCA, respectively; reconciles directly to Step 2.4.")
add_qa("step31_access_reconciliation", "maximum absolute difference 0",
       max(abs(eda_numeric_differences)),
       max(abs(eda_numeric_differences)) < 1e-12,
       "Reporting-universe n, mean, median, child-weighted mean, and desert count reconcile to Step 3.1.")
add_qa("legacy_supply_core_metrics", "all matched", sum(legacy_supply_comparison$matched),
       all(legacy_supply_comparison$matched),
       "Legacy summaries are diagnostic; fresh day-slot terminology is authoritative.")
add_qa("render_body_weighting_labeled", "no blank weighting labels",
       sum(t1_table_body$weighting == ""),
       all(t1_table_body$weighting != ""))

aggregate_objects <- list(
  supply_by_type, supply_by_qris_original, supply_by_analytic_tier,
  supply_by_county, demand_summary, demand_distribution, access_summary,
  access_category_distribution, urban_rural_summary, county_components,
  t1_table_body, legacy_supply_comparison
)
aggregate_names <- unique(unlist(lapply(aggregate_objects, names)))
add_qa("aggregate_outputs_exclude_pii_fields", "0 PII-like field names",
       sum(grepl(aggregate_privacy_pattern, aggregate_names, ignore.case = TRUE)),
       !any(grepl(aggregate_privacy_pattern, aggregate_names, ignore.case = TRUE)))

# Fail-closed gate: if any reconciliation or privacy check failed, abort and name
# the failing checks before a single table object is written to disk.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed),
            paste("Step 3.2 QA failed:", paste(qa$check_id[!qa$passed], collapse = ", ")))

metadata <- list(
  script = "scripts/03-2_descriptive_tables.R",
  script_version = "1.0.0",
  universes = c(
    providers = nrow(providers), day_slots = sum(providers$day_capacity),
    tracts = nrow(tracts), reporting_tracts = nrow(eligible),
    total_under5 = sum(tracts$total_under5E)
  ),
  desert_threshold = DESERT_THRESHOLD,
  access_universe = "Positive-demand tracts (total_under5E > 0)",
  weighting_policy = c(
    unweighted = "Every reporting tract receives equal weight.",
    child_weighted = "Weights are ACS total_under5E estimates; zero-demand tracts do not affect weighted results."
  ),
  county_component_policy = c(
    supply_geography = "Provider and day-slot totals use registry county; Step 3.4 records 16 providers/1,152 slots whose coordinate county differs.",
    access_geography = "Demand and access use tract geography and routed provider coordinates.",
    slots_per_child_county_total = "Administrative registry-county total slots divided by tract-based county under-five demand; this is not routed access."
  ),
  qris_policy = c(
    original = "facility_tier_original retains 422 NA values as Original QRIS tier missing; the source does not establish the cause.",
    analytic = "facility_tier assigns those 422 providers Star 1 for quality-adjusted access calculations."
  ),
  input_sha256 = stats::setNames(
    vapply(input_paths, digest::digest, character(1), algo = "sha256", file = TRUE),
    basename(input_paths)
  )
)

components <- list(
  metadata = metadata,
  method_dictionary = method_dictionary,
  supply_by_type = supply_by_type,
  supply_by_qris_original = supply_by_qris_original,
  supply_by_analytic_tier = supply_by_analytic_tier,
  supply_by_county = supply_by_county,
  demand_summary = demand_summary,
  demand_distribution = demand_distribution,
  access_summary = access_summary,
  access_category_distribution = access_category_distribution,
  urban_rural_summary = urban_rural_summary,
  county_components = county_components,
  legacy_supply_comparison = legacy_supply_comparison,
  qa = qa
)

render_bundle <- list(
  table_id = "T1_descriptives",
  title = "Supply, demand, and child care accessibility in Alabama",
  subtitle = "Analytic provider universe and 2020 census tracts; reporting access excludes zero-demand tracts",
  table_body = t1_table_body,
  display_spec = display_spec,
  source_components = c(
    "supply_by_type", "supply_by_qris_original", "demand_summary",
    "access_summary", "urban_rural_summary", "county_components"
  ),
  notes = c(
    "Unweighted access statistics describe the distribution of reporting tracts.",
    "Child-weighted statistics weight each tract by its ACS under-five estimate.",
    "Desert means an access score below 0.33; all three methods use the same threshold.",
    "Original QRIS missingness is displayed without assigning a cause; the analytic tier separately assigns those providers Star 1.",
    "County provider and slot totals use registry county, while demand and routed access use tract geography and provider coordinates; county slots per child is an administrative total ratio, not routed access.",
    "Excess Supply is an inherited category reserved for positive-infinite scores; no fresh observation is positive infinity, so the category may be omitted from the publication display while retained in analytic outputs."
  ),
  metadata = metadata
)

atomic_save_rds(components, COMPONENT_PATH)
atomic_save_rds(render_bundle, TABLE_PATH)

csv_outputs <- list(
  "03_table1_supply_by_type.csv" = supply_by_type,
  "03_table1_supply_by_qris_original.csv" = supply_by_qris_original,
  "03_table1_supply_by_analytic_tier.csv" = supply_by_analytic_tier,
  "03_table1_supply_by_county.csv" = supply_by_county,
  "03_table1_demand_summary.csv" = demand_summary,
  "03_table1_demand_distribution.csv" = demand_distribution,
  "03_table1_access_summary.csv" = access_summary,
  "03_table1_access_categories.csv" = access_category_distribution,
  "03_table1_urban_rural.csv" = urban_rural_summary,
  "03_table1_county_components.csv" = county_components,
  "03_table1_render_body.csv" = t1_table_body,
  "03_table1_display_spec.csv" = display_spec,
  "03_table1_legacy_supply_comparison.csv" = legacy_supply_comparison,
  "03_table1_qa.csv" = qa
)
for (filename in names(csv_outputs)) {
  atomic_write_csv(csv_outputs[[filename]], file.path(TABLE_DIR, filename))
}

message(
  "Step 3.2 complete: ", nrow(providers), " providers / ",
  format(sum(providers$day_capacity), big.mark = ",", scientific = FALSE),
  " day slots; ", nrow(tracts), " tracts / ", nrow(eligible),
  " reporting tracts / ", format(sum(tracts$total_under5E), big.mark = ",",
                                  scientific = FALSE),
  " children; PPR/2SFCA/E2SFCA deserts = ",
  paste(desert_observed[names(desert_expected)], collapse = "/"), "."
)
