#!/usr/bin/env Rscript

# P01 Step 2.2 — 15-minute two-step floating catchment area (2SFCA).
#
# WHAT: 2SFCA (Luo & Wang 2003) on a binary 15-minute catchment. Step 1: each
#       provider's slots divided by the under-5 demand within 15 minutes. Step 2:
#       each tract sums the provider-ratios reachable within 15 minutes. Computed
#       with the IPEA `accessibility` package (pinned v1.5.0).
# WHY:  2SFCA is the middle rung of the comparison: it adds cross-boundary reach
#       and supply-demand COMPETITION that PPR ignores, but still uses a flat
#       (all-or-nothing) 15-minute window -- the foil for E2SFCA's stepped decay.
# INPUTS / OUTPUTS: 01_analytic_master_tract + 01_analytic_master_provider +
#       01_od_matrix -> data/analytic/02_2sfca_15min.rds
#       (+ summary, legacy-comparison, and package-validation CSVs).
# KEY:  The package version is hard-checked. A hand-calculable toy network proves
#       the catchment is RIGHT-CLOSED at 15 (decay_binary uses cost <= cutoff, so
#       15.000001 min is excluded). Zero access exactly identifies "no
#       positive-capacity provider within 15 min". Opportunity is conserved
#       (sum_i demand_i x access_i == reachable slots) to 1e-10. The legacy
#       isochrone-band comparison is DIAGNOSTIC only, and the output carries a
#       deterministic SHA-256 fingerprint (no serialized timestamp).
#
# Run from the codebase-P01 root after Step 1.5:
#   Rscript scripts/02-2_compute_2sfca.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c(
  "accessibility", "digest", "dplyr", "readr", "sf", "tibble"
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
    !file.exists(file.path("R", "fct_access.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_access.R"))

set.seed(20260715)

EXPECTED_PACKAGE_VERSION <- "1.5.0"
EXPECTED_TRACTS <- 1436L
EXPECTED_PROVIDERS <- 2164L
EXPECTED_DEMAND <- 294417
EXPECTED_DAY_SLOTS <- 117062
EXPECTED_OD_PAIRS <- 1430357L
EXPECTED_15MIN_PAIRS <- 47670L
CUTOFF_MINUTES <- 15
NUMERIC_TOLERANCE <- 1e-10

TRACT_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
PROVIDER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_provider.rds"
)
OD_PATH <- p01_path("data", "analytic", "01_od_matrix.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "02_2sfca_15min.rds")
SUMMARY_PATH <- p01_path("outputs", "tables", "02_2sfca_summary.csv")
LEGACY_PATH <- p01_path(
  "outputs", "tables", "02_2sfca_legacy_comparison.csv"
)
VALIDATION_PATH <- p01_path(
  "outputs", "tables", "02_2sfca_package_validation.csv"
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

validation_rows <- list()
add_validation <- function(check_id, expected, observed, tolerance, passed, note) {
  validation_rows[[length(validation_rows) + 1L]] <<- tibble::tibble(
    check_id = check_id,
    expected = as.character(expected),
    observed = as.character(observed),
    tolerance = as.character(tolerance),
    passed = isTRUE(passed),
    note = note
  )
  invisible(passed)
}

# Package/source contract and a complete hand-calculable example. The example
# deliberately places one pair at 15 and one just above 15 to test <= semantics.
package_version <- as.character(utils::packageVersion("accessibility"))
add_validation(
  "accessibility_package_version",
  EXPECTED_PACKAGE_VERSION,
  package_version,
  "exact",
  identical(package_version, EXPECTED_PACKAGE_VERSION),
  "IPEA accessibility is the primary computation engine."
)
stop_unless(
  identical(package_version, EXPECTED_PACKAGE_VERSION),
  paste0("Expected accessibility ", EXPECTED_PACKAGE_VERSION, ", found ", package_version, ".")
)

toy_travel <- data.frame(
  from_id = c("T1", "T1", "T2", "T2"),
  to_id = c("P1", "P2", "P1", "P2"),
  minutes = c(10, 15.000001, 15, 5)
)
toy_land_use <- data.frame(
  id = c("T1", "T2", "P1", "P2"),
  under5 = c(100, 50, 0, 0),
  slots = c(0, 0, 30, 10)
)
toy_package <- compute_2sfca(
  toy_travel,
  toy_land_use,
  cutoff = CUTOFF_MINUTES,
  fill_missing_ids = TRUE
) |>
  as.data.frame() |>
  dplyr::arrange(.data$id)

# Independent textbook calculation:
# P1: 30 / (100 + 50) = 0.2; P2: 10 / 50 = 0.2.
# Therefore T1 = 0.2 and T2 = 0.2 + 0.2 = 0.4.
toy_expected <- c(T1 = 0.2, T2 = 0.4)
toy_observed <- stats::setNames(toy_package$slots, toy_package$id)
toy_decay <- accessibility::decay_binary(CUTOFF_MINUTES)(
  c(15, 15.000001)
)[[as.character(CUTOFF_MINUTES)]]
add_validation(
  "decay_boundary_at_15_minutes",
  1,
  toy_decay[[1]],
  "exact",
  identical(toy_decay[[1]], 1L),
  "decay_binary uses travel_cost <= cutoff."
)
add_validation(
  "decay_just_above_15_minutes",
  0,
  toy_decay[[2]],
  "exact",
  identical(toy_decay[[2]], 0L),
  "15.000001 minutes is outside the 15-minute catchment."
)
for (toy_id in names(toy_expected)) {
  observed <- unname(toy_observed[[toy_id]])
  expected <- unname(toy_expected[[toy_id]])
  add_validation(
    paste0("toy_2sfca_", toy_id),
    expected,
    format(observed, digits = 15),
    NUMERIC_TOLERANCE,
    abs(observed - expected) <= NUMERIC_TOLERANCE,
    "Package result matches an independent complete 2SFCA calculation."
  )
}

# Canonical production inputs.
tract_master <- readRDS(TRACT_PATH)
provider_master <- readRDS(PROVIDER_PATH)
od_matrix <- readRDS(OD_PATH)

stop_unless(inherits(tract_master, "sf"), "Tract master must be sf.")
stop_unless(inherits(provider_master, "sf"), "Provider master must be sf.")
stop_unless(sf::st_crs(tract_master)$epsg == 26930L, "Tract CRS must be EPSG:26930.")
stop_unless(sf::st_crs(provider_master)$epsg == 26930L, "Provider CRS must be EPSG:26930.")

tract_data <- sf::st_drop_geometry(tract_master)
provider_data <- sf::st_drop_geometry(provider_master)
stop_unless(nrow(tract_data) == EXPECTED_TRACTS, "Unexpected tract count.")
stop_unless(nrow(provider_data) == EXPECTED_PROVIDERS, "Unexpected provider count.")
stop_unless(nrow(od_matrix) == EXPECTED_OD_PAIRS, "Unexpected OD-pair count.")
stop_unless(dplyr::n_distinct(tract_data$GEOID) == EXPECTED_TRACTS, "Duplicate GEOID.")
stop_unless(
  dplyr::n_distinct(provider_data$facility_id) == EXPECTED_PROVIDERS,
  "Duplicate facility_id."
)
stop_unless(
  !anyDuplicated(od_matrix[c("tract_geoid", "provider_id")]),
  "Duplicate routed OD pair."
)
stop_unless(
  all(od_matrix$routing_status == "ok"),
  "Production 2SFCA requires successfully routed OD pairs."
)
stop_unless(
  setequal(unique(od_matrix$tract_geoid), tract_data$GEOID),
  "OD tract ids differ from the canonical tract universe."
)
stop_unless(
  setequal(unique(od_matrix$provider_id), provider_data$facility_id),
  "OD provider ids differ from the canonical provider universe."
)
stop_unless(
  sum(tract_data$total_under5E) == EXPECTED_DEMAND,
  "Canonical demand total changed."
)
stop_unless(
  sum(provider_data$day_capacity) == EXPECTED_DAY_SLOTS,
  "Canonical day-slot total changed."
)

# The accessibility package expects one long "land use" table keyed by id, so
# tracts (carrying under-5 demand, zero slots) and providers (carrying slots,
# zero demand) are stacked into a single frame; the travel matrix links them.
travel_matrix <- od_matrix |>
  dplyr::transmute(
    from_id = as.character(.data$tract_geoid),
    to_id = as.character(.data$provider_id),
    minutes = as.numeric(.data$minutes)
  )
land_use_data <- dplyr::bind_rows(
  tract_data |>
    dplyr::transmute(
      id = as.character(.data$GEOID),
      under5 = as.numeric(.data$total_under5E),
      slots = 0
    ),
  provider_data |>
    dplyr::transmute(
      id = as.character(.data$facility_id),
      under5 = 0,
      slots = as.numeric(.data$day_capacity)
    )
)
stop_unless(!anyDuplicated(land_use_data$id), "Tract/provider ids overlap.")

within_15 <- od_matrix |>
  dplyr::filter(.data$minutes <= CUTOFF_MINUTES) |>
  dplyr::left_join(
    provider_data |>
      dplyr::select("facility_id", "day_capacity"),
    by = c("provider_id" = "facility_id")
  )
stop_unless(
  nrow(within_15) == EXPECTED_15MIN_PAIRS,
  "The fixed routed OD matrix no longer has 47,670 pairs at <=15 minutes."
)

provider_denominators <- within_15 |>
  dplyr::left_join(
    tract_data |>
      dplyr::select("GEOID", "total_under5E"),
    by = c("tract_geoid" = "GEOID")
  ) |>
  dplyr::group_by(.data$provider_id) |>
  dplyr::summarise(
    catchment_demand = sum(.data$total_under5E),
    .groups = "drop"
  )
stop_unless(
  all(provider_denominators$catchment_demand > 0),
  "A provider inside the 15-minute catchment has a zero demand denominator."
)

# Primary result: the published package call, not a hand-rolled production FCA.
package_result <- compute_2sfca(
  travel_matrix,
  land_use_data,
  cutoff = CUTOFF_MINUTES,
  fill_missing_ids = TRUE
) |>
  as.data.frame() |>
  dplyr::transmute(
    GEOID = as.character(.data$id),
    A_2SFCA = as.numeric(.data$slots)
  )

stop_unless(nrow(package_result) == EXPECTED_TRACTS, "Package omitted tract rows.")
stop_unless(!anyNA(package_result$A_2SFCA), "Package result contains NA.")
stop_unless(all(is.finite(package_result$A_2SFCA)), "Package result is non-finite.")
stop_unless(all(package_result$A_2SFCA >= 0), "Package result is negative.")

reach_by_tract <- within_15 |>
  dplyr::group_by(.data$tract_geoid) |>
  dplyr::summarise(
    n_providers_accessible_15min = dplyr::n_distinct(.data$provider_id),
    n_positive_capacity_providers_accessible_15min = dplyr::n_distinct(
      .data$provider_id[.data$day_capacity > 0]
    ),
    reachable_day_slots_15min = sum(.data$day_capacity),
    .groups = "drop"
  )

tract_access <- tract_master |>
  dplyr::select(
    "GEOID",
    "total_under5E",
    "is_zero_demand",
    geometry
  ) |>
  dplyr::left_join(package_result, by = "GEOID") |>
  dplyr::left_join(reach_by_tract, by = c("GEOID" = "tract_geoid")) |>
  dplyr::mutate(
    n_providers_accessible_15min = dplyr::coalesce(
      as.integer(.data$n_providers_accessible_15min), 0L
    ),
    n_positive_capacity_providers_accessible_15min = dplyr::coalesce(
      as.integer(.data$n_positive_capacity_providers_accessible_15min), 0L
    ),
    reachable_day_slots_15min = dplyr::coalesce(
      as.numeric(.data$reachable_day_slots_15min), 0
    ),
    no_provider_within_15min = .data$n_providers_accessible_15min == 0L,
    no_positive_capacity_provider_within_15min =
      .data$n_positive_capacity_providers_accessible_15min == 0L
  ) |>
  dplyr::arrange(.data$GEOID) |>
  dplyr::select(
    "GEOID",
    "total_under5E",
    "is_zero_demand",
    "A_2SFCA",
    "n_providers_accessible_15min",
    "n_positive_capacity_providers_accessible_15min",
    "reachable_day_slots_15min",
    "no_provider_within_15min",
    "no_positive_capacity_provider_within_15min",
    geometry
  )

stop_unless(nrow(tract_access) == EXPECTED_TRACTS, "Output row count changed.")
stop_unless(
  identical(as.character(tract_access$GEOID), sort(as.character(tract_data$GEOID))),
  "Output GEOID order/key integrity failed."
)
stop_unless(
  all(
    (tract_access$A_2SFCA == 0) ==
      tract_access$no_positive_capacity_provider_within_15min
  ),
  "Zero access must exactly identify no positive-capacity provider reachability."
)

reachable_provider_rows <- within_15 |>
  dplyr::distinct(.data$provider_id, .keep_all = TRUE)
reachable_slots <- sum(reachable_provider_rows$day_capacity)
# Opportunity conservation: summing access weighted by demand must recover the
# total slots of providers reachable within 15 min. This is an accounting
# identity of correct 2SFCA -- no slot is created or lost -- so a mismatch flags
# a join or weighting bug before anything is written.
demand_weighted_access <- sum(
  tract_access$total_under5E * tract_access$A_2SFCA
)
stop_unless(
  abs(demand_weighted_access - reachable_slots) <= NUMERIC_TOLERANCE,
  "2SFCA opportunity-conservation check failed."
)

atomic_save_rds(tract_access, OUTPUT_PATH)
output_sha256 <- digest::digest(
  file = OUTPUT_PATH,
  algo = "sha256",
  serialize = FALSE
)

# Legacy comparison is diagnostic only. Its isochrone-band impedance and older
# centroids are intentionally different from the continuous routed OD input.
legacy <- readRDS(PATH_PAPER1_2SFCA_15) |>
  dplyr::transmute(
    GEOID = as.character(.data$tract_GEOID),
    legacy_total_under5E = as.numeric(.data$total_under5E),
    legacy_A_2SFCA = as.numeric(.data$A_2SFCA),
    legacy_is_isolated = as.logical(.data$is_isolated)
  )
legacy_join <- sf::st_drop_geometry(tract_access) |>
  dplyr::left_join(legacy, by = "GEOID")
stop_unless(!anyNA(legacy_join$legacy_A_2SFCA), "Legacy GEOID coverage changed.")
stop_unless(
  max(abs(legacy_join$total_under5E - legacy_join$legacy_total_under5E)) == 0,
  "Legacy and canonical demand estimates differ."
)

positive_both <- legacy_join |>
  dplyr::filter(.data$A_2SFCA > 0, .data$legacy_A_2SFCA > 0)
legacy_comparison <- tibble::tibble(
  comparison = "fresh_routed_continuous_vs_legacy_isochrone_band",
  matched_tracts = nrow(legacy_join),
  demand_max_abs_difference = max(abs(
    legacy_join$total_under5E - legacy_join$legacy_total_under5E
  )),
  fresh_mean = mean(legacy_join$A_2SFCA),
  legacy_mean = mean(legacy_join$legacy_A_2SFCA),
  fresh_median = stats::median(legacy_join$A_2SFCA),
  legacy_median = stats::median(legacy_join$legacy_A_2SFCA),
  pearson_r = stats::cor(legacy_join$A_2SFCA, legacy_join$legacy_A_2SFCA),
  spearman_rho = stats::cor(
    legacy_join$A_2SFCA,
    legacy_join$legacy_A_2SFCA,
    method = "spearman"
  ),
  positive_both_n = nrow(positive_both),
  positive_both_pearson_r = stats::cor(
    positive_both$A_2SFCA,
    positive_both$legacy_A_2SFCA
  ),
  positive_both_spearman_rho = stats::cor(
    positive_both$A_2SFCA,
    positive_both$legacy_A_2SFCA,
    method = "spearman"
  ),
  mean_difference_fresh_minus_legacy = mean(
    legacy_join$A_2SFCA - legacy_join$legacy_A_2SFCA
  ),
  mean_absolute_difference = mean(abs(
    legacy_join$A_2SFCA - legacy_join$legacy_A_2SFCA
  )),
  root_mean_squared_difference = sqrt(mean(
    (legacy_join$A_2SFCA - legacy_join$legacy_A_2SFCA)^2
  )),
  max_absolute_difference = max(abs(
    legacy_join$A_2SFCA - legacy_join$legacy_A_2SFCA
  )),
  fresh_zero_access_tracts = sum(legacy_join$A_2SFCA == 0),
  legacy_zero_access_tracts = sum(legacy_join$legacy_A_2SFCA == 0),
  both_zero_access_tracts = sum(
    legacy_join$A_2SFCA == 0 & legacy_join$legacy_A_2SFCA == 0
  ),
  fresh_positive_legacy_zero = sum(
    legacy_join$A_2SFCA > 0 & legacy_join$legacy_A_2SFCA == 0
  ),
  fresh_zero_legacy_positive = sum(
    legacy_join$A_2SFCA == 0 & legacy_join$legacy_A_2SFCA > 0
  ),
  legacy_isolated_tracts = sum(legacy_join$legacy_is_isolated),
  interpretation = paste(
    "A correlation below 1 is expected: the fresh result uses continuous OSRM",
    "drive times from 2020 tract population centers, whereas the legacy result",
    "used 5/10/15-minute isochrone-band containment and an older centroid input."
  )
)

score_quantiles <- stats::quantile(
  tract_access$A_2SFCA,
  probs = c(0.25, 0.5, 0.75, 0.95, 0.99),
  names = FALSE
)
summary_table <- tibble::tibble(
  method = "2sfca",
  cutoff_minutes = CUTOFF_MINUTES,
  travel_time_source = "OSRM routed continuous minutes",
  package = "accessibility",
  package_version = package_version,
  r_version = paste(R.version$major, R.version$minor, sep = "."),
  n_tracts = nrow(tract_access),
  n_nonzero_demand_tracts = sum(!tract_access$is_zero_demand),
  n_zero_demand_tracts = sum(tract_access$is_zero_demand),
  n_providers = nrow(provider_data),
  total_under5 = sum(tract_access$total_under5E),
  total_day_slots = sum(provider_data$day_capacity),
  n_od_pairs_total = nrow(od_matrix),
  n_od_pairs_within_15min = nrow(within_15),
  n_reachable_providers_15min = dplyr::n_distinct(within_15$provider_id),
  n_reachable_positive_capacity_providers_15min = dplyr::n_distinct(
    within_15$provider_id[within_15$day_capacity > 0]
  ),
  reachable_day_slots_15min = reachable_slots,
  n_no_provider_tracts = sum(tract_access$no_provider_within_15min),
  n_nonzero_demand_no_provider_tracts = sum(
    !tract_access$is_zero_demand & tract_access$no_provider_within_15min
  ),
  n_no_positive_capacity_provider_tracts = sum(
    tract_access$no_positive_capacity_provider_within_15min
  ),
  n_nonzero_demand_no_positive_capacity_provider_tracts = sum(
    !tract_access$is_zero_demand &
      tract_access$no_positive_capacity_provider_within_15min
  ),
  n_zero_access_tracts = sum(tract_access$A_2SFCA == 0),
  n_nonzero_demand_zero_access_tracts = sum(
    !tract_access$is_zero_demand & tract_access$A_2SFCA == 0
  ),
  access_min = min(tract_access$A_2SFCA),
  access_q25 = score_quantiles[[1]],
  access_median = score_quantiles[[2]],
  access_mean = mean(tract_access$A_2SFCA),
  access_sd = stats::sd(tract_access$A_2SFCA),
  access_q75 = score_quantiles[[3]],
  access_q95 = score_quantiles[[4]],
  access_q99 = score_quantiles[[5]],
  access_max = max(tract_access$A_2SFCA),
  demand_weighted_access_sum = demand_weighted_access,
  output_sha256 = output_sha256
)

add_validation(
  "canonical_tract_rows", EXPECTED_TRACTS, nrow(tract_access), "exact",
  nrow(tract_access) == EXPECTED_TRACTS,
  "All 2020 Alabama tracts are retained, including 27 zero-demand tracts."
)
add_validation(
  "canonical_provider_rows", EXPECTED_PROVIDERS, nrow(provider_data), "exact",
  nrow(provider_data) == EXPECTED_PROVIDERS,
  "All geocoded licensed providers remain in the opportunity universe."
)
add_validation(
  "canonical_total_under5", EXPECTED_DEMAND, sum(tract_access$total_under5E), "exact",
  sum(tract_access$total_under5E) == EXPECTED_DEMAND,
  "Zero-demand tracts contribute zero to FCA denominators but retain rows."
)
add_validation(
  "canonical_total_day_slots", EXPECTED_DAY_SLOTS, sum(provider_data$day_capacity), "exact",
  sum(provider_data$day_capacity) == EXPECTED_DAY_SLOTS,
  "Zero-day-capacity licensed providers are retained with opportunity=0."
)
add_validation(
  "routed_od_pairs_total", EXPECTED_OD_PAIRS, nrow(od_matrix), "exact",
  nrow(od_matrix) == EXPECTED_OD_PAIRS,
  "Continuous routed OD superset supplied to the package decay function."
)
add_validation(
  "routed_od_pairs_at_or_below_15", EXPECTED_15MIN_PAIRS, nrow(within_15), "exact",
  nrow(within_15) == EXPECTED_15MIN_PAIRS,
  "Includes the 16 pairs exactly at 15 minutes."
)
add_validation(
  "provider_denominators_positive",
  "all > 0",
  paste0("minimum=", min(provider_denominators$catchment_demand)),
  "exact",
  all(provider_denominators$catchment_demand > 0),
  "Providers outside every 15-minute catchment receive zero decay weight; no included provider divides by zero."
)
add_validation(
  "output_missing_or_nonfinite_access",
  0,
  sum(!is.finite(tract_access$A_2SFCA) | is.na(tract_access$A_2SFCA)),
  "exact",
  all(is.finite(tract_access$A_2SFCA)) && !anyNA(tract_access$A_2SFCA),
  "Package output is defined for all mapped tracts."
)
add_validation(
  "output_negative_access",
  0,
  sum(tract_access$A_2SFCA < 0),
  "exact",
  all(tract_access$A_2SFCA >= 0),
  "2SFCA cannot be negative."
)
add_validation(
  "zero_access_matches_no_positive_capacity",
  sum(tract_access$no_positive_capacity_provider_within_15min),
  sum(tract_access$A_2SFCA == 0),
  "exact",
  all(
    (tract_access$A_2SFCA == 0) ==
      tract_access$no_positive_capacity_provider_within_15min
  ),
  "No-provider/nonzero-demand tracts are genuine zero access, not missing."
)
add_validation(
  "nonzero_demand_zero_access_rows_retained",
  203,
  sum(!tract_access$is_zero_demand & tract_access$A_2SFCA == 0),
  "exact",
  sum(!tract_access$is_zero_demand & tract_access$A_2SFCA == 0) == 203L,
  "These tracts remain in the 1,409-tract primary FCA/desert denominator with access=0."
)
add_validation(
  "opportunity_conservation",
  reachable_slots,
  format(demand_weighted_access, digits = 15),
  NUMERIC_TOLERANCE,
  abs(demand_weighted_access - reachable_slots) <= NUMERIC_TOLERANCE,
  "Sum_i(D_i*A_i) equals capacity of providers with positive 15-minute catchment demand."
)
add_validation(
  "output_rds_sha256",
  "64 hexadecimal characters",
  output_sha256,
  "format",
  grepl("^[0-9a-f]{64}$", output_sha256),
  "Deterministic artifact fingerprint; no timestamp is serialized."
)

validation_table <- dplyr::bind_rows(validation_rows)
stop_unless(all(validation_table$passed), "One or more package validations failed.")

atomic_write_csv(summary_table, SUMMARY_PATH)
atomic_write_csv(legacy_comparison, LEGACY_PATH)
atomic_write_csv(validation_table, VALIDATION_PATH)

cat(
  "Step 2.2 complete: ", nrow(tract_access), " tracts; ",
  nrow(within_15), " routed pairs <=15 minutes; mean A_2SFCA=",
  format(mean(tract_access$A_2SFCA), digits = 8), "; SHA256=",
  output_sha256, "\n",
  sep = ""
)
