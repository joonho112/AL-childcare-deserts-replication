#!/usr/bin/env Rscript

# Step 3.4 — County profiles (all 67 counties)
#
# WHAT: Aggregates supply, demand, access, and desert measures to each of the
#       67 counties; flags the four 100%-E2SFCA-desert counties and the
#       aggregate-vs-spatial discordance that Greene County exemplifies.
# WHY:  Provides the county-scale policy picture and shows that an adequate
#       county-wide slot-to-child ratio can still conceal a county whose tracts
#       are majority desert (within-county maldistribution).
# INPUTS / OUTPUTS:
#   in : data/analytic/01_analytic_master_tract.rds, 01_analytic_master_provider.rds,
#        02_deserts_classified.rds, and frozen Paper1 county legacy assets
#   out: data/analytic/03_county_profiles.rds, outputs/tables/county_summary.csv,
#        + outputs/tables/03_county_*.csv
# KEY:  Supply is aggregated by REGISTRY county (the administrative county on the
#       license). A coordinate/spatial county assignment is computed as a
#       DIAGNOSTIC ONLY and never replaces the registry total (16 providers /
#       1,152 slots differ). "day_slots_per_child" is an administrative ratio,
#       NOT a routed spatial-access measure. Fresh 100%-desert counties: Lowndes,
#       Marshall, Pickens, Wilcox. Legacy rates use ALL tracts while fresh rates
#       use the 1,409 positive-demand tracts, so those difference columns are not
#       like-for-like. Frozen totals: 67 / 2,164 / 117,062 / 294,417.
#
# Run from the codebase-P01 root after Step 2.4:
#   Rscript scripts/03-4_county_profiles.R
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

# Reproducibility guardrails: every one of these frozen totals is re-asserted as
# a conservation check in the QA block, so any upstream drift aborts the run.
EXPECTED_COUNTIES <- 67L
EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE_TRACTS <- 1409L
EXPECTED_ZERO_DEMAND_TRACTS <- 27L
EXPECTED_PROVIDERS <- 2164L
EXPECTED_DAY_SLOTS <- 117062
EXPECTED_CHILDREN <- 294417
DESERT_THRESHOLD <- 0.33
NUMERIC_TOLERANCE <- 1e-12

MASTER_TRACT_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_tract.rds"
)
MASTER_PROVIDER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_provider.rds"
)
CLASSIFIED_PATH <- p01_path(
  "data", "analytic", "02_deserts_classified.rds"
)
OUTPUT_PATH <- p01_path("data", "analytic", "03_county_profiles.rds")
COUNTY_SUMMARY_PATH <- p01_path("outputs", "tables", "county_summary.csv")
STATEWIDE_PATH <- p01_path(
  "outputs", "tables", "03_county_statewide_totals.csv"
)
FULL_DESERT_PATH <- p01_path(
  "outputs", "tables", "03_county_100pct_e2sfca_desert.csv"
)
DISCORDANCE_PATH <- p01_path(
  "outputs", "tables", "03_county_discordance.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "03_county_legacy_comparison.csv"
)
PROVIDER_ASSIGNMENT_PATH <- p01_path(
  "outputs", "tables", "03_county_provider_assignment_diagnostic.csv"
)
DICTIONARY_PATH <- p01_path(
  "outputs", "tables", "03_county_metric_dictionary.csv"
)
QA_PATH <- p01_path("outputs", "tables", "03_county_qa.csv")

LEGACY_PROFILE_PATH <- file.path(
  P01_SOURCE_DATA, "Paper1_county_profiles.rds"
)
LEGACY_DESERT_PATH <- file.path(
  P01_SOURCE_DATA, "Paper1_county_desert_summary_all_methods.csv"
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

# Normalize a county name into a join key: lowercase, drop a trailing " county",
# and strip punctuation/spaces, so "St. Clair", "St Clair", and "St Clair County"
# all collapse to the same key when matching providers to the county dimension.
county_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("[[:space:]]+county$", "", x)
  gsub("[^a-z0-9]", "", x)
}

# Zero-safe aggregation helpers: division by zero and all-missing inputs return
# NA instead of NaN/Inf, so a county with no providers or no demand never yields
# a spurious rate or mean.
safe_ratio <- function(numerator, denominator) {
  output <- numerator / denominator
  output[is.na(numerator) | is.na(denominator) | denominator == 0] <- NA_real_
  output
}

safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) NA_real_ else mean(x)
}

safe_median <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) NA_real_ else stats::median(x)
}

safe_weighted_mean <- function(x, weight) {
  keep <- is.finite(x) & is.finite(weight) & weight > 0
  if (!any(keep)) return(NA_real_)
  sum(x[keep] * weight[keep]) / sum(weight[keep])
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

master_tract <- readRDS(MASTER_TRACT_PATH)
master_provider <- readRDS(MASTER_PROVIDER_PATH)
classified <- readRDS(CLASSIFIED_PATH)

stop_unless(inherits(master_tract, "sf"), "Tract master must be an sf object.")
stop_unless(inherits(master_provider, "sf"), "Provider master must be an sf object.")
stop_unless(inherits(classified, "sf"), "Classified tracts must be an sf object.")
stop_unless(
  sf::st_crs(master_tract)$epsg == 26930L,
  "Tract master CRS must be EPSG:26930."
)
stop_unless(
  sf::st_crs(master_provider)$epsg == 26930L,
  "Provider master CRS must be EPSG:26930."
)
stop_unless(
  sf::st_crs(classified)$epsg == 26930L,
  "Classified tract CRS must be EPSG:26930."
)

required_tract <- c("GEOID", "county_fips", "county_name", "total_under5E")
required_provider <- c("facility_id", "county", "day_capacity")
required_classified <- c(
  "GEOID", "county_fips", "county_name", "total_under5E",
  "high_cv_flag", "is_zero_demand", "desert_reporting_eligible",
  "access_ppr", "access_2sfca", "access_e2sfca",
  "is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca",
  "is_no_access_ppr", "is_no_access_2sfca", "is_no_access_e2sfca"
)
stop_unless(
  all(required_tract %in% names(master_tract)),
  "Tract master is missing county or demand fields."
)
stop_unless(
  all(required_provider %in% names(master_provider)),
  "Provider master is missing county or day-capacity fields."
)
stop_unless(
  all(required_classified %in% names(classified)),
  "Classified tracts are missing county, access, or desert fields."
)

tract_tab <- sf::st_drop_geometry(master_tract)
provider_tab <- sf::st_drop_geometry(master_provider)
classified_tab <- sf::st_drop_geometry(classified)

stop_unless(!anyNA(tract_tab$GEOID), "Tract GEOIDs contain missing values.")
stop_unless(!anyDuplicated(tract_tab$GEOID), "Tract GEOIDs are duplicated.")
stop_unless(!anyNA(provider_tab$facility_id), "Provider IDs contain missing values.")
stop_unless(!anyDuplicated(provider_tab$facility_id), "Provider IDs are duplicated.")
stop_unless(!anyNA(classified_tab$GEOID), "Classified GEOIDs contain missing values.")
stop_unless(!anyDuplicated(classified_tab$GEOID), "Classified GEOIDs are duplicated.")
stop_unless(
  identical(as.character(tract_tab$GEOID), as.character(classified_tab$GEOID)),
  "Tract master and classified GEOID order differs."
)
stop_unless(
  identical(as.character(tract_tab$county_fips), as.character(classified_tab$county_fips)) &&
    identical(as.character(tract_tab$county_name), as.character(classified_tab$county_name)),
  "Tract master and classified county assignments differ."
)
stop_unless(
  identical(as.numeric(tract_tab$total_under5E), as.numeric(classified_tab$total_under5E)),
  "Tract master and classified demand values differ."
)
stop_unless(
  all(substr(as.character(tract_tab$GEOID), 1L, 5L) ==
        as.character(tract_tab$county_fips)),
  "A tract county FIPS does not match its GEOID prefix."
)

county_dimension <- tract_tab |>
  dplyr::transmute(
    county_fips = as.character(.data$county_fips),
    county_name = as.character(.data$county_name),
    county_key = county_key(.data$county_name)
  ) |>
  dplyr::distinct() |>
  dplyr::arrange(.data$county_fips)

stop_unless(
  nrow(county_dimension) == EXPECTED_COUNTIES,
  "County dimension does not contain 67 counties."
)
stop_unless(
  !anyDuplicated(county_dimension$county_fips) &&
    !anyDuplicated(county_dimension$county_name) &&
    !anyDuplicated(county_dimension$county_key),
  "County dimension is not one-to-one."
)

# Registry county is the canonical supply aggregation field. The normalized
# key is used only to make punctuation and the word "County" immaterial.
provider_county_assignment <- provider_tab |>
  dplyr::transmute(
    facility_id = as.character(.data$facility_id),
    registry_county = as.character(.data$county),
    county_key = county_key(.data$county),
    day_capacity = as.numeric(.data$day_capacity)
  ) |>
  dplyr::left_join(county_dimension, by = "county_key")

stop_unless(
  !anyNA(provider_county_assignment$county_fips),
  "At least one provider registry county did not map to the county dimension."
)
stop_unless(
  nrow(provider_county_assignment) == nrow(provider_tab),
  "Provider county join changed the provider row count."
)
stop_unless(
  all(is.finite(provider_county_assignment$day_capacity)) &&
    all(provider_county_assignment$day_capacity >= 0),
  "Provider day capacity must be finite and nonnegative."
)

# A geometry-based county assignment is diagnostic only. Accessibility uses
# the provider coordinates, while policy supply profiles retain the registry
# county. Mismatches are aggregated and contain no provider identifiers.
county_polygons <- master_tract |>
  dplyr::select(dplyr::all_of(c("county_fips", "county_name"))) |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::summarise(.groups = "drop")

provider_spatial_assignment <- sf::st_join(
  master_provider |>
    dplyr::select(
      dplyr::all_of(c("facility_id", "day_capacity")),
      registry_county = dplyr::all_of("county")
    ),
  county_polygons,
  join = sf::st_within,
  left = TRUE
) |>
  sf::st_drop_geometry() |>
  dplyr::mutate(
    registry_county = as.character(.data$registry_county),
    spatial_county = as.character(.data$county_name),
    assignment_status = dplyr::case_when(
      is.na(.data$county_fips) ~ "outside_all_county_polygons",
      county_key(.data$registry_county) == county_key(.data$spatial_county) ~
        "registry_matches_spatial",
      TRUE ~ "registry_spatial_mismatch"
    )
  )

stop_unless(
  nrow(provider_spatial_assignment) == nrow(master_provider),
  "Spatial county diagnostic produced duplicate or missing provider rows."
)

provider_assignment_diagnostic <- provider_spatial_assignment |>
  dplyr::group_by(
    .data$assignment_status, .data$registry_county, .data$spatial_county
  ) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    total_day_slots = sum(as.numeric(.data$day_capacity)),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    .data$assignment_status, .data$registry_county, .data$spatial_county
  )

# Tract table driving all demand, access, and desert aggregation: columns coerced
# to plain types and ordered by GEOID so joins and group sums are deterministic.
tract_base <- classified_tab |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    county_fips = as.character(.data$county_fips),
    county_name = as.character(.data$county_name),
    total_under5E = as.numeric(.data$total_under5E),
    high_cv_flag = as.logical(.data$high_cv_flag),
    is_zero_demand = as.logical(.data$is_zero_demand),
    desert_reporting_eligible = as.logical(.data$desert_reporting_eligible),
    access_ppr = as.numeric(.data$access_ppr),
    access_2sfca = as.numeric(.data$access_2sfca),
    access_e2sfca = as.numeric(.data$access_e2sfca),
    is_desert_ppr = as.logical(.data$is_desert_ppr),
    is_desert_2sfca = as.logical(.data$is_desert_2sfca),
    is_desert_e2sfca = as.logical(.data$is_desert_e2sfca),
    is_no_access_ppr = as.logical(.data$is_no_access_ppr),
    is_no_access_2sfca = as.logical(.data$is_no_access_2sfca),
    is_no_access_e2sfca = as.logical(.data$is_no_access_e2sfca)
  ) |>
  dplyr::arrange(.data$GEOID)

demand_summary <- tract_base |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    n_reporting_eligible_tracts = sum(.data$desert_reporting_eligible),
    n_zero_demand_tracts = sum(.data$is_zero_demand),
    n_high_cv_tracts = sum(.data$high_cv_flag, na.rm = TRUE),
    total_under5 = sum(.data$total_under5E),
    mean_under5_per_tract = mean(.data$total_under5E),
    median_under5_per_tract = stats::median(.data$total_under5E),
    .groups = "drop"
  )

supply_summary <- provider_county_assignment |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    n_positive_day_slot_providers = sum(.data$day_capacity > 0),
    n_zero_day_slot_providers = sum(.data$day_capacity == 0),
    total_day_slots = sum(.data$day_capacity),
    mean_day_slots_per_provider = mean(.data$day_capacity),
    median_day_slots_per_provider = stats::median(.data$day_capacity),
    .groups = "drop"
  )

method_specs <- tibble::tribble(
  ~method, ~access_field, ~desert_field, ~no_access_field,
  "ppr", "access_ppr", "is_desert_ppr", "is_no_access_ppr",
  "2sfca", "access_2sfca", "is_desert_2sfca", "is_no_access_2sfca",
  "e2sfca", "access_e2sfca", "is_desert_e2sfca", "is_no_access_e2sfca"
)

# Per-method county access and desert summaries over the reporting-eligible
# tracts. Each output column is suffixed with the method name (_ppr/_2sfca/
# _e2sfca) so the three method tables can be joined side by side.
method_summaries <- lapply(seq_len(nrow(method_specs)), function(index) {
  spec <- method_specs[index, ]
  method <- spec$method[[1L]]
  access_field <- spec$access_field[[1L]]
  desert_field <- spec$desert_field[[1L]]
  no_access_field <- spec$no_access_field[[1L]]

  result <- tract_base |>
    dplyr::filter(.data$desert_reporting_eligible) |>
    dplyr::group_by(.data$county_fips, .data$county_name) |>
    dplyr::summarise(
      n_access_nonmissing = sum(is.finite(.data[[access_field]])),
      mean_access_eligible_tract_unweighted = safe_mean(.data[[access_field]]),
      median_access_eligible_tract_unweighted = safe_median(.data[[access_field]]),
      mean_access_child_weighted = safe_weighted_mean(
        .data[[access_field]], .data$total_under5E
      ),
      n_desert_eligible_tracts = sum(.data[[desert_field]], na.rm = TRUE),
      desert_rate_eligible_tract = mean(.data[[desert_field]], na.rm = TRUE),
      children_in_desert_tracts = sum(
        .data$total_under5E[.data[[desert_field]] %in% TRUE]
      ),
      desert_rate_child_weighted = safe_weighted_mean(
        as.numeric(.data[[desert_field]]), .data$total_under5E
      ),
      n_no_access_eligible_tracts = sum(
        .data[[no_access_field]], na.rm = TRUE
      ),
      no_access_rate_eligible_tract = mean(
        .data[[no_access_field]], na.rm = TRUE
      ),
      children_in_no_access_tracts = sum(
        .data$total_under5E[.data[[no_access_field]] %in% TRUE]
      ),
      no_access_rate_child_weighted = safe_weighted_mean(
        as.numeric(.data[[no_access_field]]), .data$total_under5E
      ),
      .groups = "drop"
    )

  names(result)[-(1:2)] <- paste0(names(result)[-(1:2)], "_", method)
  result
})

county_profiles <- county_dimension |>
  dplyr::select(-dplyr::all_of("county_key")) |>
  dplyr::left_join(demand_summary, by = c("county_fips", "county_name")) |>
  dplyr::left_join(supply_summary, by = c("county_fips", "county_name"))
for (method_summary in method_summaries) {
  county_profiles <- county_profiles |>
    dplyr::left_join(method_summary, by = c("county_fips", "county_name"))
}

# Derived county indicators. day_slots_per_child and the supply-gap shares are
# ADMINISTRATIVE aggregate ratios (county total slots vs county total children),
# not routed spatial access. e2sfca_desert_minus_supply_gap_pp then contrasts the
# spatial E2SFCA desert rate against that aggregate gap: a large positive value
# marks a county with enough total slots yet many spatially deserted tracts.
county_profiles <- county_profiles |>
  dplyr::mutate(
    providers_per_1000_children = 1000 * safe_ratio(
      .data$n_providers, .data$total_under5
    ),
    day_slots_per_child = safe_ratio(.data$total_day_slots, .data$total_under5),
    supply_gap_slots_to_full_coverage = pmax(
      .data$total_under5 - .data$total_day_slots, 0
    ),
    supply_surplus_slots_above_full_coverage = pmax(
      .data$total_day_slots - .data$total_under5, 0
    ),
    supply_gap_share_to_full_coverage = safe_ratio(
      .data$supply_gap_slots_to_full_coverage, .data$total_under5
    ),
    slots_needed_to_desert_threshold = pmax(
      DESERT_THRESHOLD * .data$total_under5 - .data$total_day_slots, 0
    ),
    aggregate_meets_desert_threshold =
      .data$day_slots_per_child >= DESERT_THRESHOLD,
    e2sfca_desert_minus_supply_gap_pp = 100 * (
      .data$desert_rate_eligible_tract_e2sfca -
        .data$supply_gap_share_to_full_coverage
    ),
    aggregate_threshold_spatial_majority_desert =
      .data$aggregate_meets_desert_threshold &
        .data$desert_rate_eligible_tract_e2sfca >= 0.5,
    low_full_gap_spatial_majority_desert =
      .data$supply_gap_share_to_full_coverage < 0.5 &
        .data$desert_rate_eligible_tract_e2sfca >= 0.5
  ) |>
  dplyr::arrange(.data$county_fips)

# Counties where every reporting-eligible tract is an E2SFCA desert (rate == 1).
# The fresh routed rebuild yields Lowndes, Marshall, Pickens, and Wilcox.
full_desert_counties <- county_profiles |>
  dplyr::filter(
    .data$n_reporting_eligible_tracts > 0,
    abs(.data$desert_rate_eligible_tract_e2sfca - 1) < NUMERIC_TOLERANCE
  ) |>
  dplyr::transmute(
    county_fips = .data$county_fips,
    county_name = .data$county_name,
    n_reporting_eligible_tracts = .data$n_reporting_eligible_tracts,
    n_desert_e2sfca = .data$n_desert_eligible_tracts_e2sfca,
    total_under5 = .data$total_under5,
    total_day_slots = .data$total_day_slots,
    day_slots_per_child = .data$day_slots_per_child,
    supply_gap_share_to_full_coverage =
      .data$supply_gap_share_to_full_coverage
  ) |>
  dplyr::arrange(.data$county_fips)

# Aggregate-vs-spatial discordance table, sorted so the largest positive gaps
# (adequate county-wide supply yet a high spatial desert rate) surface first.
# Greene County is the within-county maldistribution exemplar the paper features.
discordance <- county_profiles |>
  dplyr::select(dplyr::all_of(c(
    "county_fips", "county_name", "n_reporting_eligible_tracts",
    "total_under5", "total_day_slots", "day_slots_per_child",
    "supply_gap_share_to_full_coverage",
    "desert_rate_eligible_tract_e2sfca",
    "desert_rate_child_weighted_e2sfca",
    "e2sfca_desert_minus_supply_gap_pp",
    "aggregate_meets_desert_threshold",
    "aggregate_threshold_spatial_majority_desert",
    "low_full_gap_spatial_majority_desert"
  ))) |>
  dplyr::arrange(
    dplyr::desc(.data$e2sfca_desert_minus_supply_gap_pp),
    .data$county_fips
  )

statewide <- tibble::tibble(
  n_counties = nrow(county_profiles),
  n_tracts = sum(county_profiles$n_tracts),
  n_reporting_eligible_tracts = sum(
    county_profiles$n_reporting_eligible_tracts
  ),
  n_zero_demand_tracts = sum(county_profiles$n_zero_demand_tracts),
  n_providers = sum(county_profiles$n_providers),
  total_day_slots = sum(county_profiles$total_day_slots),
  total_under5 = sum(county_profiles$total_under5),
  day_slots_per_child = safe_ratio(
    sum(county_profiles$total_day_slots), sum(county_profiles$total_under5)
  ),
  supply_gap_slots_to_full_coverage = pmax(
    sum(county_profiles$total_under5) - sum(county_profiles$total_day_slots), 0
  ),
  supply_gap_share_to_full_coverage = safe_ratio(
    pmax(sum(county_profiles$total_under5) -
           sum(county_profiles$total_day_slots), 0),
    sum(county_profiles$total_under5)
  )
)
for (index in seq_len(nrow(method_specs))) {
  method <- method_specs$method[[index]]
  access_field <- method_specs$access_field[[index]]
  desert_field <- method_specs$desert_field[[index]]
  no_access_field <- method_specs$no_access_field[[index]]
  eligible <- tract_base$desert_reporting_eligible
  statewide[[paste0("mean_access_eligible_tract_unweighted_", method)]] <-
    safe_mean(tract_base[[access_field]][eligible])
  statewide[[paste0("mean_access_child_weighted_", method)]] <-
    safe_weighted_mean(
      tract_base[[access_field]][eligible], tract_base$total_under5E[eligible]
    )
  statewide[[paste0("n_desert_eligible_tracts_", method)]] <-
    sum(tract_base[[desert_field]][eligible], na.rm = TRUE)
  statewide[[paste0("desert_rate_eligible_tract_", method)]] <-
    mean(tract_base[[desert_field]][eligible], na.rm = TRUE)
  statewide[[paste0("desert_rate_child_weighted_", method)]] <-
    safe_weighted_mean(
      as.numeric(tract_base[[desert_field]][eligible]),
      tract_base$total_under5E[eligible]
    )
  statewide[[paste0("n_no_access_eligible_tracts_", method)]] <-
    sum(tract_base[[no_access_field]][eligible], na.rm = TRUE)
}

# Tier-B legacy assets are diagnostics only; fresh routed results are never
# replaced or coerced to match them.
legacy_profile <- readRDS(LEGACY_PROFILE_PATH) |>
  dplyr::mutate(
    county_fips = as.character(.data$county_fips),
    county_name = as.character(.data$county_name)
  )
legacy_desert <- readr::read_csv(
  LEGACY_DESERT_PATH, show_col_types = FALSE, col_types = readr::cols()
)

legacy_comparison <- county_profiles |>
  dplyr::transmute(
    .data$county_fips, .data$county_name,
    fresh_n_tracts = .data$n_tracts,
    fresh_n_reporting_eligible_tracts = .data$n_reporting_eligible_tracts,
    fresh_total_under5 = .data$total_under5,
    fresh_n_providers = .data$n_providers,
    fresh_total_day_slots = .data$total_day_slots,
    fresh_day_slots_per_child = .data$day_slots_per_child,
    fresh_supply_gap_pct = 100 * .data$supply_gap_share_to_full_coverage,
    fresh_mean_ppr = .data$mean_access_eligible_tract_unweighted_ppr,
    fresh_mean_2sfca = .data$mean_access_eligible_tract_unweighted_2sfca,
    fresh_mean_e2sfca = .data$mean_access_eligible_tract_unweighted_e2sfca,
    fresh_pct_desert_eligible_ppr =
      100 * .data$desert_rate_eligible_tract_ppr,
    fresh_pct_desert_eligible_2sfca =
      100 * .data$desert_rate_eligible_tract_2sfca,
    fresh_pct_desert_eligible_e2sfca =
      100 * .data$desert_rate_eligible_tract_e2sfca
  ) |>
  dplyr::left_join(
    legacy_profile |>
      dplyr::transmute(
        .data$county_fips,
        legacy_n_tracts = .data$n_tracts,
        legacy_total_under5 = .data$total_children,
        legacy_n_providers = .data$n_providers,
        legacy_total_day_slots = .data$total_capacity,
        legacy_day_slots_per_child = .data$capacity_per_child,
        legacy_supply_gap_pct = .data$supply_gap_pct,
        legacy_mean_ppr = .data$mean_PPR,
        legacy_mean_2sfca = .data$mean_2SFCA,
        legacy_mean_e2sfca = .data$mean_E2SFCA
      ),
    by = "county_fips"
  ) |>
  dplyr::left_join(
    legacy_desert |>
      dplyr::transmute(
        county_name = as.character(.data$county_name),
        legacy_desert_denominator_all_tracts = as.integer(.data$n_tracts),
        legacy_pct_desert_all_tracts_ppr = as.numeric(.data$pct_desert_ppr),
        legacy_pct_desert_all_tracts_2sfca =
          as.numeric(.data$pct_desert_2sfca),
        legacy_pct_desert_all_tracts_e2sfca =
          as.numeric(.data$pct_desert_e2sfca)
      ),
    by = "county_name"
  ) |>
  dplyr::mutate(
    diff_n_tracts = .data$fresh_n_tracts - .data$legacy_n_tracts,
    diff_total_under5 = .data$fresh_total_under5 - .data$legacy_total_under5,
    diff_n_providers = .data$fresh_n_providers - .data$legacy_n_providers,
    diff_total_day_slots = .data$fresh_total_day_slots -
      .data$legacy_total_day_slots,
    diff_day_slots_per_child = .data$fresh_day_slots_per_child -
      .data$legacy_day_slots_per_child,
    diff_supply_gap_pp = .data$fresh_supply_gap_pct -
      .data$legacy_supply_gap_pct,
    diff_mean_ppr = .data$fresh_mean_ppr - .data$legacy_mean_ppr,
    diff_mean_2sfca = .data$fresh_mean_2sfca - .data$legacy_mean_2sfca,
    diff_mean_e2sfca = .data$fresh_mean_e2sfca - .data$legacy_mean_e2sfca,
    desert_rate_denominators_equal =
      .data$fresh_n_reporting_eligible_tracts ==
        .data$legacy_desert_denominator_all_tracts,
    diff_pct_desert_noncomparable_ppr =
      .data$fresh_pct_desert_eligible_ppr -
        .data$legacy_pct_desert_all_tracts_ppr,
    diff_pct_desert_noncomparable_2sfca =
      .data$fresh_pct_desert_eligible_2sfca -
        .data$legacy_pct_desert_all_tracts_2sfca,
    diff_pct_desert_noncomparable_e2sfca =
      .data$fresh_pct_desert_eligible_e2sfca -
        .data$legacy_pct_desert_all_tracts_e2sfca,
    desert_rate_universe_note = paste0(
      "Fresh rates use positive-demand reporting-eligible tracts; ",
      "legacy rates use all tracts. Difference columns are diagnostic, ",
      "not like-for-like where denominators differ."
    )
  ) |>
  dplyr::arrange(.data$county_fips)

# Reader-facing data dictionary shipped alongside the county outputs: it names
# each derived field, its universe/weighting, and -- importantly -- which legacy
# comparisons are NOT like-for-like because the denominators differ.
metric_dictionary <- tibble::tribble(
  ~field_pattern, ~universe_or_weight, ~definition,
  "n_reporting_eligible_tracts", "tract count", "Positive-demand tracts eligible for desert reporting.",
  "mean_access_eligible_tract_unweighted_*", "equal weight per eligible tract", "Arithmetic mean access among positive-demand tracts.",
  "median_access_eligible_tract_unweighted_*", "equal weight per eligible tract", "Median access among positive-demand tracts.",
  "mean_access_child_weighted_*", "ACS under-5 estimate", "Mean access weighted by tract under-5 population; zero-demand tracts carry zero weight.",
  "desert_rate_eligible_tract_*", "equal weight per eligible tract", "Desert tracts divided by positive-demand reporting-eligible tracts.",
  "desert_rate_child_weighted_*", "ACS under-5 estimate", "Children in desert tracts divided by all children in the county.",
  "no_access_rate_eligible_tract_*", "equal weight per eligible tract", "No-access tracts divided by positive-demand reporting-eligible tracts.",
  "no_access_rate_child_weighted_*", "ACS under-5 estimate", "Children in no-access tracts divided by all children in the county.",
  "day_slots_per_child", "county aggregate", "Licensed day slots divided by ACS under-5 estimate; this is not a spatial-access measure.",
  "supply_gap_share_to_full_coverage", "county aggregate", "max(under-5 minus day slots, 0) divided by under-5; target is one slot per child.",
  "aggregate_meets_desert_threshold", "county aggregate", "County day slots per child is at least the tract desert threshold of 0.33.",
  "e2sfca_desert_minus_supply_gap_pp", "diagnostic percentage points", "E2SFCA eligible-tract desert rate minus aggregate full-coverage supply-gap share.",
  "aggregate_threshold_spatial_majority_desert", "diagnostic flag", "Aggregate slots per child is at least 0.33 while at least half of eligible tracts are E2SFCA deserts.",
  "fresh_pct_desert_eligible_* vs legacy_pct_desert_all_tracts_*", "legacy comparison only", "Fresh rates use positive-demand eligible tracts; legacy rates use all tracts, so difference fields are not like-for-like when denominator counts differ."
)

add_qa(
  "county_count", EXPECTED_COUNTIES, nrow(county_profiles), 0,
  nrow(county_profiles) == EXPECTED_COUNTIES
)
add_qa(
  "county_fips_unique", EXPECTED_COUNTIES,
  dplyr::n_distinct(county_profiles$county_fips), 0,
  !anyDuplicated(county_profiles$county_fips)
)
add_qa(
  "tract_count_conservation", EXPECTED_TRACTS,
  sum(county_profiles$n_tracts), 0,
  sum(county_profiles$n_tracts) == EXPECTED_TRACTS
)
add_qa(
  "eligible_tract_conservation", EXPECTED_ELIGIBLE_TRACTS,
  sum(county_profiles$n_reporting_eligible_tracts), 0,
  sum(county_profiles$n_reporting_eligible_tracts) == EXPECTED_ELIGIBLE_TRACTS
)
add_qa(
  "zero_demand_tract_conservation", EXPECTED_ZERO_DEMAND_TRACTS,
  sum(county_profiles$n_zero_demand_tracts), 0,
  sum(county_profiles$n_zero_demand_tracts) == EXPECTED_ZERO_DEMAND_TRACTS
)
add_qa(
  "under5_conservation", EXPECTED_CHILDREN,
  sum(county_profiles$total_under5), 0,
  sum(county_profiles$total_under5) == EXPECTED_CHILDREN
)
add_qa(
  "provider_registry_county_join", EXPECTED_PROVIDERS,
  nrow(provider_county_assignment), 0,
  nrow(provider_county_assignment) == EXPECTED_PROVIDERS &&
    !anyNA(provider_county_assignment$county_fips),
  "All providers map exactly once through the normalized registry-county key."
)
add_qa(
  "provider_count_conservation", EXPECTED_PROVIDERS,
  sum(county_profiles$n_providers), 0,
  sum(county_profiles$n_providers) == EXPECTED_PROVIDERS
)
add_qa(
  "day_slot_conservation", EXPECTED_DAY_SLOTS,
  sum(county_profiles$total_day_slots), 0,
  abs(sum(county_profiles$total_day_slots) - EXPECTED_DAY_SLOTS) <
    NUMERIC_TOLERANCE
)
add_qa(
  "provider_spatial_assignment_complete", EXPECTED_PROVIDERS,
  nrow(provider_spatial_assignment), 0,
  nrow(provider_spatial_assignment) == EXPECTED_PROVIDERS &&
    sum(provider_spatial_assignment$assignment_status ==
          "outside_all_county_polygons") == 0,
  paste0(
    sum(provider_spatial_assignment$assignment_status ==
          "registry_spatial_mismatch"),
    " coordinate-based county assignments (",
    sum(provider_spatial_assignment$day_capacity[
      provider_spatial_assignment$assignment_status ==
        "registry_spatial_mismatch"
    ]),
    " day slots) differ from registry county; ",
    "registry county remains canonical for supply profiles."
  )
)
# Confirm each method's desert flag is NA on exactly the 27 zero-demand tracts --
# i.e. missingness aligns one-to-one with reporting-ineligibility and nowhere else.
desert_na_counts <- vapply(
  c("is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca"),
  function(field) sum(is.na(tract_base[[field]])), integer(1)
)
add_qa(
  "desert_reporting_na_rule", "27 NA values per method",
  paste(desert_na_counts, collapse = ","), 0,
  all(vapply(
    c("is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca"),
    function(field) {
      identical(is.na(tract_base[[field]]),
                !tract_base$desert_reporting_eligible)
    }, logical(1)
  ))
)
rate_fields <- grep(
  "^(desert|no_access)_rate_", names(county_profiles), value = TRUE
)
add_qa(
  "county_rates_in_unit_interval", "all finite rates in [0,1]",
  length(rate_fields), 0,
  all(vapply(county_profiles[rate_fields], function(x) {
    all(is.na(x) | (is.finite(x) & x >= 0 & x <= 1))
  }, logical(1)))
)
add_qa(
  "county_output_has_no_geometry", "data.frame without geometry",
  paste(class(county_profiles), collapse = ","), 0,
  !inherits(county_profiles, "sf") && !"geometry" %in% names(county_profiles)
)
pii_pattern <- "name|address|phone|email|latitude|longitude|facility_id"
pii_fields <- setdiff(
  grep(pii_pattern, names(county_profiles), value = TRUE, ignore.case = TRUE),
  "county_name"
)
add_qa(
  "county_output_has_no_provider_pii", "0 provider-level PII fields",
  length(pii_fields), 0, length(pii_fields) == 0L
)
add_qa(
  "legacy_join_complete", EXPECTED_COUNTIES,
  sum(!is.na(legacy_comparison$legacy_n_tracts)), 0,
    nrow(legacy_comparison) == EXPECTED_COUNTIES &&
    !anyNA(legacy_comparison$legacy_n_tracts) &&
    !anyNA(legacy_comparison$legacy_pct_desert_all_tracts_e2sfca),
  paste0(
    "Tier-B legacy values are diagnostic only; fresh eligible and legacy ",
    "all-tract denominators differ in ",
    sum(!legacy_comparison$desert_rate_denominators_equal), " counties."
  )
)

# Fail-closed gate: on any failed check, print the offending rows for the reader
# and abort before a single county output is written.
qa <- dplyr::bind_rows(qa_rows)
if (!all(qa$passed)) {
  print(qa |>
          dplyr::filter(!.data$passed))
  stop("County-profile QA failed; no outputs were written.", call. = FALSE)
}

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(COUNTY_SUMMARY_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(county_profiles, OUTPUT_PATH)
atomic_write_csv(county_profiles, COUNTY_SUMMARY_PATH)
atomic_write_csv(statewide, STATEWIDE_PATH)
atomic_write_csv(full_desert_counties, FULL_DESERT_PATH)
atomic_write_csv(discordance, DISCORDANCE_PATH)
atomic_write_csv(legacy_comparison, LEGACY_PATH)
atomic_write_csv(provider_assignment_diagnostic, PROVIDER_ASSIGNMENT_PATH)
atomic_write_csv(metric_dictionary, DICTIONARY_PATH)
atomic_write_csv(qa, QA_PATH)

greene <- county_profiles |>
  dplyr::filter(.data$county_name == "Greene County")
legacy_full_desert <- legacy_desert |>
  dplyr::filter(abs(.data$pct_desert_e2sfca - 100) < NUMERIC_TOLERANCE) |>
  dplyr::pull(.data$county_name) |>
  sort()

cat("Step 3.4 complete.\n")
cat("Counties:", nrow(county_profiles), "\n")
cat("Providers / day slots / under-5:",
    sum(county_profiles$n_providers), "/",
    sum(county_profiles$total_day_slots), "/",
    sum(county_profiles$total_under5), "\n")
cat("Fresh 100% E2SFCA-desert counties:",
    if (nrow(full_desert_counties) == 0L) "none" else
      paste(full_desert_counties$county_name, collapse = "; "), "\n")
cat("Legacy 100% E2SFCA-desert counties:",
    paste(legacy_full_desert, collapse = "; "), "\n")
cat(sprintf(
  paste0(
    "Greene diagnostic: slots/child=%.6f, full-coverage gap=%.2f%%, ",
    "E2SFCA eligible-tract desert=%.2f%%, child-weighted desert=%.2f%%, ",
    "discordance=%.2f pp.\n"
  ),
  greene$day_slots_per_child,
  100 * greene$supply_gap_share_to_full_coverage,
  100 * greene$desert_rate_eligible_tract_e2sfca,
  100 * greene$desert_rate_child_weighted_e2sfca,
  greene$e2sfca_desert_minus_supply_gap_pp
))
cat("Registry/spatial county-coordinate mismatches:",
    sum(provider_spatial_assignment$assignment_status ==
          "registry_spatial_mismatch"), "\n")
cat("Analytic output:", OUTPUT_PATH, "\n")
cat("County table:", COUNTY_SUMMARY_PATH, "\n")
