#!/usr/bin/env Rscript

# P01 Step 1.5 — Canonical tract/provider master frames and universe rules.
#
# WHAT: Joins the four Step-1 outputs (demand, covariates, supply, routed OD)
#       into two canonical analytic frames: a 1,436-row tract master (with
#       15/30/60/90-minute reachability summaries) and a 2,164-row provider
#       master (with 30/60/90-minute reach). Also emits a join audit, a
#       missingness ledger, and an explicit universe/denominator rulebook.
# WHY:  Every Phase 2+ measure and every regression reads these frames. The
#       universe_rules table is the single source of truth for WHICH N each
#       analysis uses, so denominators never drift silently between tables.
# INPUTS / OUTPUTS: 01_demand_tracts / 01_covariates_tracts / 01_supply_providers
#       / 01_od_matrix -> 01_analytic_master_tract.rds,
#       01_analytic_master_provider.rds, 01_canonical_summary.rds
#       (+ universe-rules, missingness, and join-audit CSVs).
# KEY:  The three canonical denominators are 1,436 (all spatial tracts) ->
#       1,409 (nonzero-demand, the primary desert/regression base) -> 804
#       (also non-high-CV, a labeled sensitivity). Rules deliberately separate an
#       UNDEFINED score (zero demand) from a genuine ZERO-supply outcome. The OD
#       is filtered to <=90 min once (od_90) and reused. No-provider counts at
#       15/30/60/90 min must equal the audited Step 1.4 values, a PII/blank-string
#       scan must pass, Step 1.4's prefilter proof is required, and every artifact
#       is written atomically only after all gates pass.
#
# Run from the codebase-P01 root after Steps 1.1--1.4:
#   Rscript scripts/01-5_build_master_frames.R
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

set.seed(20260715)

EXPECTED_TRACTS <- 1436L
EXPECTED_PROVIDERS <- 2164L
EXPECTED_DEMAND <- 294417
EXPECTED_DAY_SLOTS <- 117062
EXPECTED_OD_PAIRS <- 1430357L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_DEFINED_CV <- 1409L
EXPECTED_HIGH_CV <- 605L
THRESHOLDS_TRACT <- c(15L, 30L, 60L, 90L)
THRESHOLDS_PROVIDER <- c(30L, 60L, 90L)

TRACT_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
PROVIDER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_provider.rds"
)
UNIVERSE_PATH <- p01_path("outputs", "tables", "01_universe_rules.csv")
MISSINGNESS_PATH <- p01_path(
  "outputs", "tables", "01_master_missingness.csv"
)
JOIN_AUDIT_PATH <- p01_path(
  "outputs", "tables", "01_master_join_audit.csv"
)
SUMMARY_PATH <- p01_path("data", "analytic", "01_canonical_summary.rds")

# Write to a PID-scoped temp file then atomically rename into place, so a canonical
# artifact is only ever replaced by a fully written one -- an interrupted run can
# never leave a half-written master frame that a later step would silently consume.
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

assert_unique_key <- function(object, key, expected_n, label) {
  if (!key %in% names(object)) {
    stop(label, " is missing key column ", key, ".", call. = FALSE)
  }
  values <- as.character(object[[key]])
  if (length(values) != expected_n || anyNA(values) || any(!nzchar(values)) ||
      dplyr::n_distinct(values) != expected_n) {
    stop(label, " failed the unique ", key, " gate.", call. = FALSE)
  }
  invisible(TRUE)
}

assert_canonical_sf <- function(object, expected_n, key, geometry_type, label) {
  if (!inherits(object, "sf") || sf::st_crs(object)$epsg != 26930L) {
    stop(label, " must be an EPSG:26930 sf object.", call. = FALSE)
  }
  assert_unique_key(object, key, expected_n, label)
  observed_types <- unique(as.character(sf::st_geometry_type(object)))
  if (!all(observed_types %in% geometry_type) ||
      any(sf::st_is_empty(object)) || any(!sf::st_is_valid(object))) {
    stop(label, " failed geometry integrity checks.", call. = FALSE)
  }
  invisible(TRUE)
}

make_join_audit_row <- function(
    stage,
    left_table,
    right_table,
    join_key,
    left_rows,
    right_rows,
    left_keys,
    right_keys,
    output_rows,
    output_keys,
    cardinality,
    note) {
  left_keys <- unique(as.character(left_keys))
  right_keys <- unique(as.character(right_keys))
  output_keys <- unique(as.character(output_keys))
  tibble::tibble(
    stage = stage,
    left_table = left_table,
    right_table = right_table,
    join_key = join_key,
    left_rows = as.integer(left_rows),
    right_rows = as.integer(right_rows),
    left_unique_keys = length(left_keys),
    right_unique_keys = length(right_keys),
    matched_left_keys = sum(left_keys %in% right_keys),
    unmatched_left_keys = sum(!left_keys %in% right_keys),
    unmatched_right_keys = sum(!right_keys %in% left_keys),
    output_rows = as.integer(output_rows),
    output_unique_keys = length(output_keys),
    join_cardinality = cardinality,
    status = ifelse(
      all(left_keys %in% right_keys) &&
        all(right_keys %in% left_keys) &&
        length(output_keys) == length(left_keys),
      "pass",
      "review"
    ),
    note = note
  )
}

summarise_tract_threshold <- function(od_90, cutoff, tract_ids) {
  threshold_rows <- od_90 |>
    dplyr::filter(.data$minutes <= cutoff) |>
    dplyr::group_by(.data$tract_geoid) |>
    dplyr::summarise(
      n_reachable_providers = dplyr::n_distinct(.data$provider_id),
      n_reachable_positive_capacity_providers = dplyr::n_distinct(
        .data$provider_id[.data$day_capacity > 0]
      ),
      reachable_day_slots = sum(.data$day_capacity),
      .groups = "drop"
    )

  complete <- tibble::tibble(tract_geoid = tract_ids) |>
    dplyr::left_join(threshold_rows, by = "tract_geoid") |>
    dplyr::mutate(
      n_reachable_providers = dplyr::coalesce(
        as.integer(.data$n_reachable_providers), 0L
      ),
      n_reachable_positive_capacity_providers = dplyr::coalesce(
        as.integer(.data$n_reachable_positive_capacity_providers), 0L
      ),
      reachable_day_slots = dplyr::coalesce(
        as.numeric(.data$reachable_day_slots), 0
      ),
      no_provider = .data$n_reachable_providers == 0L,
      no_positive_capacity_provider =
        .data$n_reachable_positive_capacity_providers == 0L
    )

  names(complete)[names(complete) != "tract_geoid"] <- paste0(
    names(complete)[names(complete) != "tract_geoid"],
    "_within_", cutoff, "min"
  )
  complete
}

summarise_provider_threshold <- function(od_90, cutoff, provider_ids) {
  threshold_rows <- od_90 |>
    dplyr::filter(.data$minutes <= cutoff) |>
    dplyr::group_by(.data$provider_id) |>
    dplyr::summarise(
      n_reachable_tracts = dplyr::n_distinct(.data$tract_geoid),
      n_reachable_nonzero_demand_tracts = sum(.data$total_under5E > 0),
      reachable_under5 = sum(.data$total_under5E),
      mean_minutes_to_reachable_tracts = mean(.data$minutes),
      median_minutes_to_reachable_tracts = stats::median(.data$minutes),
      max_minutes_to_reachable_tracts = max(.data$minutes),
      .groups = "drop"
    )

  complete <- tibble::tibble(provider_id = provider_ids) |>
    dplyr::left_join(threshold_rows, by = "provider_id") |>
    dplyr::mutate(
      n_reachable_tracts = dplyr::coalesce(
        as.integer(.data$n_reachable_tracts), 0L
      ),
      n_reachable_nonzero_demand_tracts = dplyr::coalesce(
        as.integer(.data$n_reachable_nonzero_demand_tracts), 0L
      ),
      reachable_under5 = dplyr::coalesce(
        as.numeric(.data$reachable_under5), 0
      ),
      no_reachable_tract = .data$n_reachable_tracts == 0L
    )

  names(complete)[names(complete) != "provider_id"] <- paste0(
    names(complete)[names(complete) != "provider_id"],
    "_within_", cutoff, "min"
  )
  complete
}

# Give every missing value a documented REASON and a downstream rule, so no NA is
# ever imputed away silently. Each branch names why a field is legitimately NA
# (e.g. CV undefined at zero demand; duration summaries NA when a provider reaches
# no tract; structural NA for inapplicable night/age/QRIS fields).
classify_missingness <- function(dataset, variable, n_missing) {
  if (n_missing == 0L) {
    return(c("complete", "No missing-value rule required."))
  }
  if (dataset == "tract_master" &&
      variable %in% c("cv_under5", "high_cv_flag")) {
    return(c(
      "expected_zero_denominator",
      "Undefined only for the 27 zero-demand tracts; never recode to zero."
    ))
  }
  if (dataset == "tract_master" &&
      grepl("(_rate|median_hh_income)(E|M|_cv|_high_cv)$", variable)) {
    return(c(
      "reviewed_acs_sparsity",
      "Retain NA; later models use documented complete cases and report N."
    ))
  }
  if (dataset == "tract_master" &&
      variable %in% c(
        "population_density_km2", "is_urban_density386",
        "urban_rural_density386"
      )) {
    return(c(
      "expected_zero_land_area",
      "One zero-land-area tract remains NA for density-based comparisons."
    ))
  }
  if (dataset == "provider_master" &&
      grepl("minutes_to_reachable_tracts_within_30min$", variable)) {
    return(c(
      "expected_no_reachable_tract",
      "Duration summaries remain NA when a provider reaches no tract in 30 minutes."
    ))
  }
  if (dataset == "provider_master" &&
      grepl("^(night_|day_age_|facility_tier_original)", variable)) {
    return(c(
      "source_structural",
      "Preserve source NA for inapplicable operation/age/QRIS fields."
    ))
  }
  c("source_missing_reviewed", "Preserve source NA; do not silently impute.")
}

profile_missingness <- function(object, dataset) {
  attributes <- if (inherits(object, "sf")) sf::st_drop_geometry(object) else object
  rows <- lapply(names(attributes), function(variable) {
    values <- attributes[[variable]]
    n_missing <- sum(is.na(values))
    n_blank <- if (is.character(values)) {
      sum(!is.na(values) & trimws(values) == "")
    } else {
      0L
    }
    missingness_rule <- classify_missingness(dataset, variable, n_missing)
    tibble::tibble(
      dataset = dataset,
      variable = variable,
      storage_class = paste(class(values), collapse = "/"),
      n_rows = nrow(attributes),
      n_missing = n_missing,
      pct_missing = 100 * n_missing / nrow(attributes),
      n_blank = n_blank,
      interpretation = missingness_rule[[1L]],
      downstream_rule = missingness_rule[[2L]]
    )
  })
  dplyr::bind_rows(rows)
}

# Read and gate all four canonical Step 1 inputs ----------------------------
demand <- readRDS(p01_path("data", "analytic", "01_demand_tracts.rds"))
covariates <- readRDS(
  p01_path("data", "analytic", "01_covariates_tracts.rds")
)
supply <- readRDS(p01_path("data", "analytic", "01_supply_providers.rds"))
od <- readRDS(p01_path("data", "analytic", "01_od_matrix.rds"))

assert_canonical_sf(
  demand, EXPECTED_TRACTS, "GEOID", "MULTIPOLYGON", "Demand tracts"
)
assert_canonical_sf(
  covariates, EXPECTED_TRACTS, "GEOID", "MULTIPOLYGON", "Covariates"
)
assert_canonical_sf(
  supply, EXPECTED_PROVIDERS, "facility_id", "POINT", "Supply providers"
)

if (!is.data.frame(od) || nrow(od) != EXPECTED_OD_PAIRS) {
  stop("The canonical routed OD matrix has an unexpected class/row count.", call. = FALSE)
}
required_od <- c(
  "tract_geoid", "provider_id", "minutes", "euclid_km", "route_km",
  "routing_status"
)
if (!all(required_od %in% names(od)) ||
    anyDuplicated(od[c("tract_geoid", "provider_id")]) ||
    any(!od$routing_status %in% c("ok", "unreachable")) ||
    any((od$routing_status == "ok") !=
          (is.finite(od$minutes) & is.finite(od$route_km))) ||
    any(od$minutes < 0, na.rm = TRUE) ||
    any(od$euclid_km > 165 + 1e-9, na.rm = TRUE) ||
    dplyr::n_distinct(od$minutes) < 1000L) {
  stop("The routed OD matrix failed integrity/continuity checks.", call. = FALSE)
}

demand_ids <- as.character(demand$GEOID)
covariate_ids <- as.character(covariates$GEOID)
provider_ids <- as.character(supply$facility_id)
if (!setequal(demand_ids, covariate_ids) ||
    !setequal(unique(od$tract_geoid), demand_ids) ||
    !setequal(unique(od$provider_id), provider_ids)) {
  stop("Demand, covariate, supply, and OD key universes differ.", call. = FALSE)
}

covariate_order <- match(demand_ids, covariate_ids)
if (anyNA(covariate_order)) {
  stop("Demand-to-covariate GEOID matching is incomplete.", call. = FALSE)
}
covariates_aligned <- covariates[covariate_order, ]
geometry_area_demand <- as.numeric(sf::st_area(demand))
geometry_area_covariates <- as.numeric(sf::st_area(covariates_aligned))
geometry_relative_area_difference <- abs(
  geometry_area_demand - geometry_area_covariates
) / geometry_area_demand
geometry_representative_distance_m <- as.numeric(sf::st_distance(
  suppressWarnings(sf::st_point_on_surface(demand)),
  suppressWarnings(sf::st_point_on_surface(covariates_aligned)),
  by_element = TRUE
))
if (!identical(as.character(covariates_aligned$GEOID), demand_ids) ||
    !identical(demand$county_fips, covariates_aligned$county_fips) ||
    !isTRUE(all.equal(demand$total_popE, covariates_aligned$total_popE)) ||
    !isTRUE(all.equal(demand$total_popM, covariates_aligned$total_popM)) ||
    max(geometry_relative_area_difference) > 2e-6 ||
    max(geometry_representative_distance_m) > 0.01 ||
    max(abs(unclass(sf::st_bbox(demand)) -
            unclass(sf::st_bbox(covariates_aligned)))) > 1e-6) {
  stop("Demand/covariate duplicate fields or geometry disagree.", call. = FALSE)
}

if (sum(demand$total_under5E) != EXPECTED_DEMAND ||
    sum(supply$day_capacity) != EXPECTED_DAY_SLOTS ||
    sum(demand$is_zero_demand) != EXPECTED_ZERO_DEMAND ||
    sum(!is.na(demand$cv_under5)) != EXPECTED_DEFINED_CV ||
    sum(demand$high_cv_flag, na.rm = TRUE) != EXPECTED_HIGH_CV) {
  stop("Upstream supply/demand canonical totals changed.", call. = FALSE)
}

required_tract_fields <- c(
  "GEOID", "county_fips", "county_name", "total_under5E",
  "total_under5M", "cv_under5", "high_cv_flag", "is_zero_demand"
)
required_covariate_fields <- c(
  "urban_rural", "is_urban_overlap50", "is_urban_density386",
  "urban_rural_density386", "tract_land_area_km2",
  "population_density_km2"
)
if (!all(required_tract_fields %in% names(demand)) ||
    !all(required_covariate_fields %in% names(covariates))) {
  stop("Required county, uncertainty, or urban/rural fields are missing.", call. = FALSE)
}

# Require Step 1.4's exhaustive proof that the persisted <=165-km OD contains
# every routed pair needed at the 90-minute analysis ceiling.
prefilter_qa_path <- p01_path(
  "outputs", "tables", "01_routing_qa_prefilter.csv"
)
if (!file.exists(prefilter_qa_path)) {
  stop("Step 1.4 prefilter QA is required before master-frame assembly.", call. = FALSE)
}
prefilter_qa <- readr::read_csv(
  prefilter_qa_path, show_col_types = FALSE, col_types = "ccc"
)
prefilter_values <- stats::setNames(prefilter_qa$value, prefilter_qa$check)
if (!identical(prefilter_values[["proof_status"]], "pass") ||
    as.numeric(prefilter_values[["outer_annulus_pairs_le_90_minutes"]]) != 0) {
  stop("Step 1.4 did not prove complete routed coverage through 90 minutes.", call. = FALSE)
}

# Create one-to-one tract master --------------------------------------------
duplicate_covariate_fields <- c("county_fips", "total_popE", "total_popM")
covariate_attributes <- sf::st_drop_geometry(covariates) |>
  dplyr::select(-dplyr::any_of(duplicate_covariate_fields))

tract_master <- demand |>
  dplyr::left_join(
    covariate_attributes,
    by = "GEOID",
    relationship = "one-to-one"
  )

# Filter the OD to reachable pairs at or under the 90-minute analysis ceiling
# once, then enrich with day capacity and demand. Every threshold summary below
# (15/30/60/90) reuses this single frame, keeping all reach counts mutually
# consistent and avoiding repeated joins over the ~1.43M-row matrix.
od_90 <- od |>
  dplyr::filter(
    .data$routing_status == "ok", is.finite(.data$minutes),
    .data$minutes <= 90
  ) |>
  dplyr::left_join(
    sf::st_drop_geometry(supply) |>
      dplyr::select(provider_id = "facility_id", "day_capacity"),
    by = "provider_id",
    relationship = "many-to-one"
  ) |>
  dplyr::left_join(
    sf::st_drop_geometry(demand) |>
      dplyr::select(
        tract_geoid = "GEOID", "total_under5E",
        "is_zero_demand", "high_cv_flag"
      ),
    by = "tract_geoid",
    relationship = "many-to-one"
  )

if (anyNA(od_90$day_capacity) || anyNA(od_90$total_under5E) ||
    anyDuplicated(od_90[c("tract_geoid", "provider_id")])) {
  stop("OD enrichment introduced an unmatched or duplicate pair.", call. = FALSE)
}

tract_thresholds <- lapply(
  THRESHOLDS_TRACT,
  summarise_tract_threshold,
  od_90 = od_90,
  tract_ids = demand_ids
)
for (summary_table in tract_thresholds) {
  tract_master <- tract_master |>
    dplyr::left_join(
      summary_table,
      by = c("GEOID" = "tract_geoid"),
      relationship = "one-to-one"
    )
}
tract_master <- tract_master |>
  dplyr::arrange(.data$GEOID)

# Create provider master with explicit 30/60/90-minute routed summaries -----
provider_master <- supply
provider_thresholds <- lapply(
  THRESHOLDS_PROVIDER,
  summarise_provider_threshold,
  od_90 = od_90,
  provider_ids = provider_ids
)
for (summary_table in provider_thresholds) {
  provider_master <- provider_master |>
    dplyr::left_join(
      summary_table,
      by = c("facility_id" = "provider_id"),
      relationship = "one-to-one"
    )
}
provider_master <- provider_master |>
  dplyr::arrange(.data$facility_id)

# Universe and denominator rules -------------------------------------------
n_nonzero <- sum(!tract_master$is_zero_demand)
n_defined_nonhigh_cv <- sum(
  !tract_master$is_zero_demand & !tract_master$high_cv_flag,
  na.rm = TRUE
)
n_no_provider <- vapply(
  THRESHOLDS_TRACT,
  function(cutoff) {
    sum(tract_master[[paste0("no_provider_within_", cutoff, "min")]])
  },
  integer(1)
)
names(n_no_provider) <- as.character(THRESHOLDS_TRACT)
n_no_provider_nonzero <- vapply(
  THRESHOLDS_TRACT,
  function(cutoff) {
    sum(
      tract_master[[paste0("no_provider_within_", cutoff, "min")]] &
        !tract_master$is_zero_demand
    )
  },
  integer(1)
)
names(n_no_provider_nonzero) <- as.character(THRESHOLDS_TRACT)
n_no_positive_capacity <- vapply(
  THRESHOLDS_TRACT,
  function(cutoff) {
    sum(tract_master[[paste0(
      "no_positive_capacity_provider_within_", cutoff, "min"
    )]])
  },
  integer(1)
)
names(n_no_positive_capacity) <- as.character(THRESHOLDS_TRACT)

# The denominator rulebook: one row per analysis component, stating its base N,
# its analysis N, and exactly how zero-demand, high-CV, and no-provider tracts
# are handled. This is the contract every later step follows so that, e.g., the
# primary desert rate always uses 1,409 nonzero-demand tracts and a no-provider
# tract counts as inaccessible (access 0) rather than as a missing observation.
universe_rules <- tibble::tribble(
  ~analysis_component, ~entity, ~canonical_base_n, ~analysis_n,
  ~denominator_label, ~zero_demand_rule, ~high_cv_rule, ~no_provider_rule,
  ~fixed_counts, ~rationale,
  "spatial_base_and_maps", "tract", EXPECTED_TRACTS, EXPECTED_TRACTS,
  "all_2020_spatial_tracts",
  "Retain all 27 and flag; demand-normalized score may be NA/unclassified.",
  "Retain and display high-CV flag; do not silently drop.",
  "Retain and display the method/catchment-specific no-provider flag.",
  paste0(
    "zero-demand=", EXPECTED_ZERO_DEMAND,
    "; high-CV=", EXPECTED_HIGH_CV, "/", EXPECTED_DEFINED_CV
  ),
  "The canonical spatial frame never changes; analytical denominators are labeled separately.",
  "statewide_slots_per_child", "children", EXPECTED_TRACTS, EXPECTED_TRACTS,
  "statewide_under5_sum_294417",
  "Retain zero-demand tracts; they contribute zero children to the summed denominator.",
  "Retain; this descriptive ratio uses the summed estimate, not tract exclusion.",
  "Not applicable to the statewide supply/demand sum.",
  paste0(
    "slots=", EXPECTED_DAY_SLOTS, "; children=", EXPECTED_DEMAND,
    "; ratio=", format(EXPECTED_DAY_SLOTS / EXPECTED_DEMAND, digits = 12)
  ),
  "This is a ratio of statewide totals, not an average of tract ratios.",
  "ppr_primary", "tract", EXPECTED_TRACTS, n_nonzero,
  "nonzero_demand_tracts",
  "PPR is undefined when under-5 demand is zero; store NA and exclude 27 from primary desert rates.",
  "Retain high-CV demand in primary estimates; report a non-high-CV sensitivity separately.",
  "For nonzero-demand tracts with no in-polygon positive-capacity provider, set PPR=0 and classify No Access.",
  paste0("primary N=", n_nonzero, "; in-polygon no-supply count determined in Step 2.1"),
  "Separates an undefined 0-demand denominator from a genuine zero-supply outcome.",
  "2sfca_e2sfca_15min_primary", "tract", EXPECTED_TRACTS, n_nonzero,
  "nonzero_demand_tracts",
  "Keep zero-demand rows in the land-use input with demand=0, but exclude them from headline tract desert rates.",
  "Retain high-CV demand in primary scores; uncertainty/high-CV sensitivity must be labeled.",
  "Retain nonzero-demand no-provider tracts with access=0/No Access; distinguish no facility from no positive-capacity facility.",
  paste0(
    "no facility=", n_no_provider[["15"]], " all/",
    n_no_provider_nonzero[["15"]], " nonzero; no positive capacity=",
    n_no_positive_capacity[["15"]], " all"
  ),
  "A no-provider tract is substantively inaccessible, not a missing observation.",
  "catchment_sensitivity_30min", "tract", EXPECTED_TRACTS, n_nonzero,
  "nonzero_demand_tracts",
  "Exclude zero-demand rows only from reported desert-rate denominators.",
  "Retain in the primary sensitivity grid; label any high-CV-restricted result.",
  "Retain nonzero-demand no-provider tracts with access=0/No Access.",
  paste0(
    "no facility=", n_no_provider[["30"]], " all/",
    n_no_provider_nonzero[["30"]], " nonzero; no positive capacity=",
    n_no_positive_capacity[["30"]], " all"
  ),
  "Keeps catchment changes from silently changing the tract denominator.",
  "catchment_sensitivity_60min", "tract", EXPECTED_TRACTS, n_nonzero,
  "nonzero_demand_tracts",
  "Exclude zero-demand rows only from reported desert-rate denominators.",
  "Retain in the primary sensitivity grid; label any high-CV-restricted result.",
  "Retain no-provider tracts with access=0, although the fixed routed data yield none at 60 minutes.",
  paste0(
    "no facility=", n_no_provider[["60"]], " all/",
    n_no_provider_nonzero[["60"]], " nonzero; no positive capacity=",
    n_no_positive_capacity[["60"]], " all"
  ),
  "The 60-minute specification has full facility and positive-capacity reachability.",
  "demand_high_cv_sensitivity", "tract", EXPECTED_TRACTS,
  n_defined_nonhigh_cv,
  "nonzero_demand_and_cv_le_0.40",
  "Exclude because CV is undefined at zero demand.",
  "Exclude the 605 high-CV tracts only in this explicitly labeled sensitivity analysis.",
  "Retain method-specific no-provider outcomes among the remaining tracts.",
  paste0("N=", n_defined_nonhigh_cv, "=", EXPECTED_DEFINED_CV, "-", EXPECTED_HIGH_CV),
  "Prevents a high-CV sensitivity restriction from being mistaken for the primary universe.",
  "regression_primary", "tract", EXPECTED_TRACTS, n_nonzero,
  "nonzero_demand_then_model_complete_cases",
  "Start from 1,409 nonzero-demand tracts; each model must report its exact complete-case N.",
  "Do not automatically exclude high-CV rows; add a labeled sensitivity model if used.",
  "Retain genuine zero-access/no-provider outcomes; transformations must preserve zeros.",
  "maximum primary N=1409; covariate missingness can reduce model-specific N",
  "Avoids denominator drift across nested geographic and SES models.",
  "provider_descriptives_and_fca_opportunity", "provider",
  EXPECTED_PROVIDERS, EXPECTED_PROVIDERS,
  "all_geocoded_licensed_providers",
  "Not applicable.",
  "Not applicable.",
  "Retain providers with no tract within a threshold and set count/demand summaries to zero; keep duration summaries NA.",
  paste0(
    "zero-day-capacity=", sum(provider_master$day_capacity == 0),
    "; no tract at 30min=",
    sum(provider_master$no_reachable_tract_within_30min)
  ),
  "All 2,164 geocoded licensed records remain in the provider universe; zero capacity contributes zero opportunity."
)

# Join audit ---------------------------------------------------------------
join_audit <- dplyr::bind_rows(
  make_join_audit_row(
    "demand_covariate_one_to_one",
    "01_demand_tracts.rds", "01_covariates_tracts.rds", "GEOID",
    nrow(demand), nrow(covariates), demand_ids, covariate_ids,
    nrow(tract_master), tract_master$GEOID, "one-to-one",
    paste0(
      "Exact GEOID/county/population agreement; geometry round-trip difference ",
      "is below 0.01 m representative-point and 2e-6 relative-area tolerances."
    )
  ),
  make_join_audit_row(
    "tract_od_coverage",
    "01_demand_tracts.rds", "01_od_matrix.rds", "GEOID=tract_geoid",
    nrow(demand), nrow(od), demand_ids, od$tract_geoid,
    nrow(tract_master), tract_master$GEOID, "one-to-many summarized to one",
    paste0(
      "All tract keys occur in OD; ", nrow(od_90),
      " routed pairs are at or below 90 minutes."
    )
  ),
  make_join_audit_row(
    "provider_od_coverage",
    "01_supply_providers.rds", "01_od_matrix.rds",
    "facility_id=provider_id",
    nrow(supply), nrow(od), provider_ids, od$provider_id,
    nrow(provider_master), provider_master$facility_id,
    "one-to-many summarized to one",
    "All provider keys occur in OD; 30/60/90-minute summaries preserve zero-reach providers."
  ),
  make_join_audit_row(
    "final_tract_master",
    "canonical demand GEOIDs", "assembled tract attributes", "GEOID",
    nrow(demand), nrow(tract_master), demand_ids, tract_master$GEOID,
    nrow(tract_master), tract_master$GEOID, "one-to-one",
    "Final tract frame preserves exactly 1,436 canonical 2020 GEOIDs."
  ),
  make_join_audit_row(
    "final_provider_master",
    "canonical provider IDs", "assembled provider summaries", "facility_id",
    nrow(supply), nrow(provider_master), provider_ids,
    provider_master$facility_id, nrow(provider_master),
    provider_master$facility_id, "one-to-one",
    "Final provider frame preserves exactly 2,164 licensed-provider IDs."
  )
)

# Final validation ---------------------------------------------------------
assert_canonical_sf(
  tract_master, EXPECTED_TRACTS, "GEOID", "MULTIPOLYGON", "Tract master"
)
assert_canonical_sf(
  provider_master, EXPECTED_PROVIDERS, "facility_id", "POINT",
  "Provider master"
)
if (!identical(tract_master$GEOID, sort(demand_ids)) ||
    !identical(provider_master$facility_id, sort(provider_ids))) {
  stop("Master-frame row order is not deterministic by canonical key.", call. = FALSE)
}

required_complete_tract <- c(
  "GEOID", "county_fips", "county_name", "total_under5E",
  "total_under5M", "is_zero_demand", "urban_rural",
  "is_urban_overlap50"
)
required_complete_tract <- c(
  required_complete_tract,
  unlist(lapply(
    THRESHOLDS_TRACT,
    function(cutoff) c(
      paste0("n_reachable_providers_within_", cutoff, "min"),
      paste0("no_provider_within_", cutoff, "min"),
      paste0("reachable_day_slots_within_", cutoff, "min")
    )
  ))
)
required_complete_provider <- c(
  "facility_id", "county", "facility_type", "day_capacity",
  unlist(lapply(
    THRESHOLDS_PROVIDER,
    function(cutoff) c(
      paste0("n_reachable_tracts_within_", cutoff, "min"),
      paste0("n_reachable_nonzero_demand_tracts_within_", cutoff, "min"),
      paste0("reachable_under5_within_", cutoff, "min"),
      paste0("no_reachable_tract_within_", cutoff, "min")
    )
  ))
)
if (anyNA(sf::st_drop_geometry(tract_master)[required_complete_tract]) ||
    anyNA(sf::st_drop_geometry(provider_master)[required_complete_provider])) {
  stop("A required master-frame field contains missing values.", call. = FALSE)
}

# Cross-check reachability against the independently audited Step 1.4 counts.
# The no-provider tract counts at 15/30/60/90 min (and their nonzero-demand and
# no-positive-capacity variants) must match exactly, tying these frames back to
# the frozen routed OD; any divergence means the OD or a join changed.
expected_no_provider <- c(`15` = 198L, `30` = 22L, `60` = 0L, `90` = 0L)
if (!identical(n_no_provider, expected_no_provider) ||
    !identical(n_no_provider_nonzero, c(
      `15` = 193L, `30` = 19L, `60` = 0L, `90` = 0L
    )) ||
    !identical(n_no_positive_capacity, c(
      `15` = 208L, `30` = 25L, `60` = 0L, `90` = 0L
    ))) {
  stop("Routed threshold coverage differs from the audited Step 1.4 values.", call. = FALSE)
}
if (any(join_audit$status != "pass") || nrow(universe_rules) != 9L ||
    n_nonzero != EXPECTED_DEFINED_CV || n_defined_nonhigh_cv != 804L) {
  stop("Universe/join-rule validation failed.", call. = FALSE)
}

# Final privacy scan over BOTH master frames: no column name may match an
# identifying concept. The master frames are the most-reused artifacts in the
# package, so this guard runs again here even though supply was already minimized.
pii_pattern <- paste(
  c("facility_name", "program_name", "address", "street", "phone", "email",
    "director", "owner", "contact", "license_number", "person"),
  collapse = "|"
)
pii_fields <- unique(c(
  names(tract_master)[grepl(pii_pattern, names(tract_master), ignore.case = TRUE)],
  names(provider_master)[grepl(
    pii_pattern, names(provider_master), ignore.case = TRUE
  )]
))
if (length(pii_fields) > 0L) {
  stop(
    "Master frames contain prohibited PII-like columns: ",
    paste(pii_fields, collapse = ", "),
    call. = FALSE
  )
}

missingness <- dplyr::bind_rows(
  profile_missingness(tract_master, "tract_master"),
  profile_missingness(provider_master, "provider_master")
) |>
  dplyr::arrange(.data$dataset, dplyr::desc(.data$n_missing), .data$variable)
if (any(missingness$n_blank > 0L)) {
  stop("Master-frame character fields contain undocumented blank strings.", call. = FALSE)
}

canonical_summary <- list(
  schema_version = "P01-step1.5-v1",
  tract_universe = list(
    n_all = EXPECTED_TRACTS,
    n_nonzero_demand = n_nonzero,
    n_zero_demand = EXPECTED_ZERO_DEMAND,
    n_high_cv = EXPECTED_HIGH_CV,
    n_demand_cv_le_0.40 = n_defined_nonhigh_cv
  ),
  provider_universe = list(
    n_all = EXPECTED_PROVIDERS,
    n_zero_day_capacity = sum(provider_master$day_capacity == 0)
  ),
  statewide_totals = list(
    under5 = EXPECTED_DEMAND,
    licensed_day_slots = EXPECTED_DAY_SLOTS,
    slots_per_child = EXPECTED_DAY_SLOTS / EXPECTED_DEMAND
  ),
  routed_od = list(
    n_pairs_le_165km = EXPECTED_OD_PAIRS,
    n_distinct_minutes = dplyr::n_distinct(od$minutes),
    n_unreachable = sum(od$routing_status == "unreachable"),
    n_no_provider_by_minutes = n_no_provider,
    n_no_provider_nonzero_demand_by_minutes = n_no_provider_nonzero,
    n_no_positive_capacity_provider_by_minutes = n_no_positive_capacity,
    n_provider_no_reachable_tract_by_minutes = vapply(
      THRESHOLDS_PROVIDER,
      function(cutoff) sum(provider_master[[paste0(
        "no_reachable_tract_within_", cutoff, "min"
      )]]),
      integer(1)
    )
  ),
  universe_rules = universe_rules,
  join_audit = join_audit
)

# Persist only after all gates pass ----------------------------------------
atomic_save_rds(tract_master, TRACT_PATH)
atomic_save_rds(provider_master, PROVIDER_PATH)
atomic_save_rds(canonical_summary, SUMMARY_PATH)
atomic_write_csv(universe_rules, UNIVERSE_PATH)
atomic_write_csv(missingness, MISSINGNESS_PATH)
atomic_write_csv(join_audit, JOIN_AUDIT_PATH)

message(
  "Step 1.5 complete: 1,436 tract and 2,164 provider master frames; ",
  "1,430,357 continuous routed OD pairs validated; no-provider tracts ",
  "at 15/30/60/90 minutes = ", paste(n_no_provider, collapse = "/"),
  "; statewide slots/child = ",
  format(EXPECTED_DAY_SLOTS / EXPECTED_DEMAND, digits = 12), "."
)
