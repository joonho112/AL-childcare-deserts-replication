#!/usr/bin/env Rscript

# P01 Step 2.1 — Containment-based provider-to-population ratios (PPR).
#
# WHAT: PPR = licensed day slots located INSIDE a tract, divided by that tract's
#       under-5 demand. Providers are assigned to the tract that contains them by
#       point-in-polygon; capacity is summed per tract and normalized by demand
#       (plus quality-weighted variants).
# WHY:  PPR is the simplest "container" measure -- it ignores cross-boundary
#       travel entirely. It is the baseline the paper contrasts against 2SFCA and
#       E2SFCA to quantify how much desert geography is an artifact of the
#       measurement choice rather than of real access.
# INPUTS / OUTPUTS: 01_analytic_master_tract + 01_supply_providers (+ legacy PPR
#       for a diagnostic) -> data/analytic/02_ppr.rds
#       (+ summary, legacy-comparison, and assignment-QA CSVs).
# KEY:  PPR is UNDEFINED (NA) for the 27 zero-demand tracts -- never recoded to 0
#       -- while a nonzero-demand tract with no in-polygon capacity is a genuine
#       PPR=0 "No Access". Assignment is a closed-set containment with a
#       deterministic minimum-GEOID tie-break (here 0 unassigned / 0 multiple /
#       0 boundary). Capacity is conserved through assignment to 1e-9. A legacy
#       diagnostic isolates the geometry-vintage effect (unpinned tigris vs
#       pinned 2020) by holding provider points fixed, and PII guards run on both
#       the input and the output columns.
#
# Run from the codebase-P01 root after Step 1.5:
#   Rscript scripts/02-1_compute_ppr.R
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

if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_access.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_access.R"))

set.seed(20260715)

EXPECTED_TRACTS <- 1436L
EXPECTED_PROVIDERS <- 2164L
EXPECTED_DEMAND <- 294417
EXPECTED_DAY_CAPACITY <- 117062
EXPECTED_QA_LINEAR <- 33903.4
EXPECTED_QA_BINARY <- 15612
EXPECTED_QA_EXP <- 21438.9
EXPECTED_EPSG <- 26930L
NUMERIC_TOLERANCE <- 1e-9

OUTPUT_RDS <- p01_path("data", "analytic", "02_ppr.rds")
SUMMARY_CSV <- p01_path("outputs", "tables", "02_ppr_summary.csv")
LEGACY_CSV <- p01_path(
  "outputs", "tables", "02_ppr_legacy_comparison.csv"
)
ASSIGNMENT_CSV <- p01_path(
  "outputs", "tables", "02_ppr_assignment_qa.csv"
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

assert_unique <- function(values, expected_n, label) {
  if (length(values) != expected_n || anyNA(values) ||
      dplyr::n_distinct(values) != expected_n) {
    stop(label, " failed the expected unique-key gate.", call. = FALSE)
  }
  invisible(TRUE)
}

assert_close <- function(observed, expected, label, tolerance = NUMERIC_TOLERANCE) {
  if (length(observed) != 1L || !is.finite(observed) ||
      abs(observed - expected) > tolerance) {
    stop(
      label, " mismatch: observed ", format(observed, digits = 16),
      "; expected ", format(expected, digits = 16), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

tracts <- readRDS(
  p01_path("data", "analytic", "01_analytic_master_tract.rds")
)
providers <- readRDS(
  p01_path("data", "analytic", "01_supply_providers.rds")
)
legacy <- read_src(PATH_PAPER1_PPR)

if (!inherits(tracts, "sf") || nrow(tracts) != EXPECTED_TRACTS ||
    sf::st_crs(tracts)$epsg != EXPECTED_EPSG ||
    any(sf::st_is_empty(tracts)) || any(!sf::st_is_valid(tracts))) {
  stop("Canonical tract input failed its sf integrity gate.", call. = FALSE)
}
if (!inherits(providers, "sf") || nrow(providers) != EXPECTED_PROVIDERS ||
    sf::st_crs(providers)$epsg != EXPECTED_EPSG ||
    any(sf::st_is_empty(providers))) {
  stop("Canonical provider input failed its sf integrity gate.", call. = FALSE)
}
assert_unique(as.character(tracts$GEOID), EXPECTED_TRACTS, "Tract GEOID")
assert_unique(
  as.character(providers$facility_id), EXPECTED_PROVIDERS, "Provider ID"
)
assert_close(sum(tracts$total_under5E), EXPECTED_DEMAND, "Statewide demand")
assert_close(
  sum(providers$day_capacity), EXPECTED_DAY_CAPACITY, "Statewide day capacity"
)
assert_close(
  sum(providers$capacity_qa_linear), EXPECTED_QA_LINEAR,
  "Statewide linear quality capacity"
)
assert_close(
  sum(providers$capacity_qa_binary), EXPECTED_QA_BINARY,
  "Statewide binary quality capacity"
)
assert_close(
  sum(providers$capacity_qa_exp), EXPECTED_QA_EXP,
  "Statewide exponential quality capacity"
)

# The canonical provider file is deliberately PII-minimized. Guard the PPR
# output against accidentally inheriting common identifying fields later.
pii_pattern <- paste(
  c("provider_name", "facility_name", "address", "street", "phone", "email",
    "contact", "latitude", "longitude"),
  collapse = "|"
)
if (any(grepl(pii_pattern, names(providers), ignore.case = TRUE))) {
  stop("Provider input contains a prohibited PII-like column.", call. = FALSE)
}

ppr_result <- compute_ppr(tracts = tracts, providers = providers)
ppr <- ppr_result$tract_ppr
assignment <- ppr_result$provider_assignment

# Assignment must be clean and total: every provider lands in exactly one tract.
# For this fixed 2020 geometry the gate expects zero ambiguous cases -- none
# outside all polygons, none needing the tie-break, none on a shared boundary --
# so a future geometry change that introduces ambiguity fails loudly here.
n_unassigned <- sum(is.na(assignment$GEOID))
n_multiple <- sum(assignment$assignment_candidate_count > 1L)
n_boundary <- sum(assignment$assignment_is_boundary)
n_assigned <- sum(!is.na(assignment$GEOID))

if (n_unassigned != 0L || n_multiple != 0L || n_boundary != 0L) {
  stop(
    "Canonical assignment gate failed: unassigned=", n_unassigned,
    ", multiple=", n_multiple, ", boundary=", n_boundary, ".",
    call. = FALSE
  )
}
assert_unique(as.character(assignment$facility_id), EXPECTED_PROVIDERS,
              "Assigned provider ID")

assignment_capacity <- c(
  total = sum(assignment$day_capacity),
  linear = sum(assignment$capacity_qa_linear),
  binary = sum(assignment$capacity_qa_binary),
  exp = sum(assignment$capacity_qa_exp)
)
assert_close(assignment_capacity[["total"]], EXPECTED_DAY_CAPACITY,
             "Assigned day capacity")
assert_close(assignment_capacity[["linear"]], EXPECTED_QA_LINEAR,
             "Assigned linear quality capacity")
assert_close(assignment_capacity[["binary"]], EXPECTED_QA_BINARY,
             "Assigned binary quality capacity")
assert_close(assignment_capacity[["exp"]], EXPECTED_QA_EXP,
             "Assigned exponential quality capacity")

required_ppr <- c(
  "GEOID", "total_under5E", "n_providers",
  "n_positive_capacity_providers", "n_high_quality", "total_capacity",
  "total_capacity_qa_linear", "total_capacity_qa_binary",
  "total_capacity_qa_exp", "PPR", "PPR_qa_linear", "PPR_qa_binary",
  "PPR_qa_exp", "ppr_defined", "no_contained_provider",
  "no_positive_contained_capacity"
)
if (!inherits(ppr, "sf") || nrow(ppr) != EXPECTED_TRACTS ||
    sf::st_crs(ppr)$epsg != EXPECTED_EPSG ||
    !all(required_ppr %in% names(ppr)) || any(sf::st_is_empty(ppr))) {
  stop("PPR result failed its sf/schema gate.", call. = FALSE)
}
assert_unique(as.character(ppr$GEOID), EXPECTED_TRACTS, "PPR GEOID")
if (!identical(as.character(ppr$GEOID), as.character(tracts$GEOID)) ||
    !identical(sf::st_as_binary(sf::st_geometry(ppr)),
               sf::st_as_binary(sf::st_geometry(tracts)))) {
  stop("PPR result did not preserve canonical tract order/geometry.", call. = FALSE)
}
# Enforce the two-sided rule that distinguishes "undefined" from "no access":
#   zero DEMAND  -> PPR is NA (no denominator; excluded from desert rates), and
#   zero SUPPLY with positive demand -> PPR is exactly 0 (a real No-Access tract).
# Every positive-demand tract must have a defined (non-NA) PPR.
if (any(!is.na(ppr$PPR[ppr$total_under5E == 0])) ||
    anyNA(ppr$PPR[ppr$total_under5E > 0]) ||
    any(ppr$PPR[ppr$total_under5E > 0 &
                  ppr$total_capacity == 0] != 0)) {
  stop("PPR zero-demand/zero-capacity rule failed.", call. = FALSE)
}

numerator_totals <- c(
  total_capacity = sum(ppr$total_capacity),
  total_capacity_qa_linear = sum(ppr$total_capacity_qa_linear),
  total_capacity_qa_binary = sum(ppr$total_capacity_qa_binary),
  total_capacity_qa_exp = sum(ppr$total_capacity_qa_exp)
)
expected_totals <- c(
  total_capacity = EXPECTED_DAY_CAPACITY,
  total_capacity_qa_linear = EXPECTED_QA_LINEAR,
  total_capacity_qa_binary = EXPECTED_QA_BINARY,
  total_capacity_qa_exp = EXPECTED_QA_EXP
)
if (any(abs(numerator_totals - expected_totals) > NUMERIC_TOLERANCE)) {
  stop("Aggregated PPR numerators do not reproduce provider totals.", call. = FALSE)
}

new_columns <- setdiff(names(ppr), names(tracts))
if (any(grepl(pii_pattern, new_columns, ignore.case = TRUE))) {
  stop("PPR result contains a prohibited PII-like output column.", call. = FALSE)
}

measure_map <- tibble::tribble(
  ~measure, ~numerator,
  "PPR", "total_capacity",
  "PPR_qa_linear", "total_capacity_qa_linear",
  "PPR_qa_binary", "total_capacity_qa_binary",
  "PPR_qa_exp", "total_capacity_qa_exp"
)

summary_rows <- lapply(seq_len(nrow(measure_map)), function(i) {
  measure <- measure_map$measure[[i]]
  numerator <- measure_map$numerator[[i]]
  values <- ppr[[measure]]
  finite_values <- values[is.finite(values)]
  numerator_zero_demand <- sum(
    ppr[[numerator]][ppr$total_under5E == 0]
  )
  tibble::tibble(
    measure = measure,
    numerator = numerator,
    n_tracts = nrow(ppr),
    n_defined = length(finite_values),
    n_zero_demand = sum(ppr$total_under5E == 0),
    n_zero_numerator_nonzero_demand = sum(
      ppr$total_under5E > 0 & ppr[[numerator]] == 0
    ),
    statewide_numerator = sum(ppr[[numerator]]),
    statewide_demand = sum(ppr$total_under5E),
    statewide_supply_demand_ratio =
      sum(ppr[[numerator]]) / sum(ppr$total_under5E),
    numerator_in_zero_demand_tracts = numerator_zero_demand,
    demand_weighted_mean_defined_tracts = stats::weighted.mean(
      values[ppr$total_under5E > 0],
      w = ppr$total_under5E[ppr$total_under5E > 0]
    ),
    mean = mean(finite_values),
    sd = stats::sd(finite_values),
    min = min(finite_values),
    p25 = as.numeric(stats::quantile(finite_values, 0.25, names = FALSE)),
    median = stats::median(finite_values),
    p75 = as.numeric(stats::quantile(finite_values, 0.75, names = FALSE)),
    max = max(finite_values)
  )
})
ppr_summary <- dplyr::bind_rows(summary_rows)

assert_close(
  ppr_summary$statewide_supply_demand_ratio[ppr_summary$measure == "PPR"],
  EXPECTED_DAY_CAPACITY / EXPECTED_DEMAND,
  "Statewide slots-per-child ratio",
  tolerance = 1e-12
)

assignment_qa <- tibble::tribble(
  ~metric, ~observed, ~expected, ~unit, ~status, ~note,
  "tracts_input", nrow(tracts), EXPECTED_TRACTS, "tracts", "pass",
  "Canonical 2020 tract universe.",
  "providers_input", nrow(providers), EXPECTED_PROVIDERS, "providers", "pass",
  "PII-minimized provider universe.",
  "provider_ids_unique", dplyr::n_distinct(assignment$facility_id),
  EXPECTED_PROVIDERS, "providers", "pass", "One row per facility_id.",
  "providers_assigned", n_assigned, EXPECTED_PROVIDERS, "providers", "pass",
  "All providers assigned by closed-set point-in-polygon containment.",
  "providers_unassigned", n_unassigned, 0, "providers", "pass",
  "No provider falls outside the canonical Alabama tract polygons.",
  "providers_multiple_intersections", n_multiple, 0, "providers", "pass",
  "No provider requires the deterministic minimum-GEOID tie-break.",
  "providers_on_boundary", n_boundary, 0, "providers", "pass",
  "Boundary is defined as intersects but not strictly within.",
  "assigned_day_capacity", assignment_capacity[["total"]],
  EXPECTED_DAY_CAPACITY, "slots", "pass", "Matches source provider total.",
  "assigned_quality_capacity_linear", assignment_capacity[["linear"]],
  EXPECTED_QA_LINEAR, "weighted slots", "pass", "Matches source total.",
  "assigned_quality_capacity_binary", assignment_capacity[["binary"]],
  EXPECTED_QA_BINARY, "weighted slots", "pass", "Matches source total.",
  "assigned_quality_capacity_exp", assignment_capacity[["exp"]],
  EXPECTED_QA_EXP, "weighted slots", "pass", "Matches source total."
)

legacy_data <- if (inherits(legacy, "sf")) {
  sf::st_drop_geometry(legacy)
} else {
  legacy
}
legacy_required <- c(
  "GEOID", "total_under5E", "total_capacity", "total_capacity_qa_linear",
  "total_capacity_qa_binary", "total_capacity_qa_exp", "PPR",
  "PPR_qa_linear", "PPR_qa_binary", "PPR_qa_exp"
)
if (!all(legacy_required %in% names(legacy_data)) ||
    anyNA(legacy_data$GEOID) || anyDuplicated(legacy_data$GEOID)) {
  stop("Legacy PPR comparison asset failed its key/schema gate.", call. = FALSE)
}

comparison <- sf::st_drop_geometry(ppr) |>
  dplyr::select(
    "GEOID", "total_under5E",
    dplyr::all_of(measure_map$numerator),
    dplyr::all_of(measure_map$measure)
  ) |>
  dplyr::rename(fresh_total_under5E = "total_under5E") |>
  dplyr::inner_join(
    legacy_data |>
      dplyr::select(dplyr::all_of(legacy_required)) |>
      dplyr::rename_with(
        ~ paste0("legacy_", .x),
        .cols = -"GEOID"
      ),
    by = "GEOID"
  )

n_common <- nrow(comparison)
fresh_only <- sum(!as.character(ppr$GEOID) %in% as.character(legacy_data$GEOID))
legacy_only <- sum(!as.character(legacy_data$GEOID) %in% as.character(ppr$GEOID))
max_demand_difference <- max(abs(
  comparison$fresh_total_under5E - comparison$legacy_total_under5E
))

# Diagnose the geometry-vintage component explicitly. The legacy pipeline used
# its saved cartographic-boundary polygons after calling tigris::tracts(cb=TRUE)
# without a pinned year; the canonical pipeline pins year=2020. Provider points
# and IDs are held fixed here so the count isolates containment changes.
legacy_tracts <- read_src(PATH_PAPER1_DEMAND)
legacy_assignment <- assign_providers_to_tracts(
  providers = sf::st_transform(providers, sf::st_crs(legacy_tracts)),
  tracts = legacy_tracts,
  provider_id = "facility_id",
  tract_id = "GEOID"
) |>
  dplyr::select("facility_id", legacy_GEOID = "GEOID")
fresh_assignment <- assignment |>
  dplyr::select("facility_id", fresh_GEOID = "GEOID")
assignment_geometry_comparison <- dplyr::inner_join(
  fresh_assignment, legacy_assignment, by = "facility_id"
)
n_provider_tract_changes_vs_legacy_geometry <- sum(
  assignment_geometry_comparison$fresh_GEOID !=
    assignment_geometry_comparison$legacy_GEOID,
  na.rm = TRUE
)

legacy_rows <- lapply(seq_len(nrow(measure_map)), function(i) {
  measure <- measure_map$measure[[i]]
  numerator <- measure_map$numerator[[i]]
  fresh_value <- comparison[[measure]]
  legacy_value <- comparison[[paste0("legacy_", measure)]]
  finite_pair <- is.finite(fresh_value) & is.finite(legacy_value)
  difference <- fresh_value[finite_pair] - legacy_value[finite_pair]
  legacy_numerator <- comparison[[paste0("legacy_", numerator)]]
  n_numerator_differences <- sum(
    abs(comparison[[numerator]] - legacy_numerator) > 1e-12
  )
  exact_finite <- all(abs(difference) <= 1e-12)
  universe_exact <- n_common == EXPECTED_TRACTS &&
    fresh_only == 0L && legacy_only == 0L
  interpretation <- if (universe_exact && exact_finite) {
    paste0(
      "No detectable vintage/universe effect on finite ratios: all 1,436 ",
      "GEOIDs coincide and fresh 2025-09-12 supply reproduces legacy values. ",
      "Fresh output makes every zero-demand ratio NA by policy; the corrected ",
      "MOE does not enter the PPR point estimate."
    )
  } else {
    paste0(
      "The 1,436-GEOID universe, demand estimates, provider IDs, and statewide ",
      "numerator total agree. The legacy pipeline used unpinned ",
      "tigris::tracts(cb=TRUE) geometry, whereas fresh containment pins 2020 ",
      "tract polygons; holding provider points fixed reassigns ",
      n_provider_tract_changes_vs_legacy_geometry, " providers and changes ",
      "numerators in ", n_numerator_differences,
      " tracts. Zero-demand differences also reflect the ",
      "explicit fresh NA rule."
    )
  }
  tibble::tibble(
    measure = measure,
    n_fresh_tracts = nrow(ppr),
    n_legacy_tracts = nrow(legacy_data),
    n_common_tracts = n_common,
    n_fresh_only_geoids = fresh_only,
    n_legacy_only_geoids = legacy_only,
    max_abs_demand_difference = max_demand_difference,
    n_provider_tract_changes_vs_legacy_geometry =
      n_provider_tract_changes_vs_legacy_geometry,
    n_finite_pairs = sum(finite_pair),
    n_fresh_na = sum(is.na(fresh_value)),
    n_legacy_na = sum(is.na(legacy_value)),
    n_legacy_infinite = sum(is.infinite(legacy_value)),
    fresh_numerator_total = sum(comparison[[numerator]]),
    legacy_numerator_total = sum(legacy_numerator),
    pearson_r = stats::cor(fresh_value[finite_pair], legacy_value[finite_pair]),
    spearman_rho = stats::cor(
      fresh_value[finite_pair], legacy_value[finite_pair], method = "spearman"
    ),
    mean_difference = mean(difference),
    rmse = sqrt(mean(difference^2)),
    max_abs_difference = max(abs(difference)),
    n_abs_difference_gt_1e_minus_12 = sum(abs(difference) > 1e-12),
    n_tracts_with_numerator_difference = n_numerator_differences,
    interpretation = interpretation
  )
})
legacy_comparison <- dplyr::bind_rows(legacy_rows)

atomic_save_rds(ppr, OUTPUT_RDS)
atomic_write_csv(ppr_summary, SUMMARY_CSV)
atomic_write_csv(legacy_comparison, LEGACY_CSV)
atomic_write_csv(assignment_qa, ASSIGNMENT_CSV)

output_md5 <- unname(tools::md5sum(c(
  OUTPUT_RDS, SUMMARY_CSV, LEGACY_CSV, ASSIGNMENT_CSV
)))
cat(
  "Step 2.1 complete: ", nrow(ppr), " tracts; ", nrow(providers),
  " providers; statewide PPR ratio=",
  format(EXPECTED_DAY_CAPACITY / EXPECTED_DEMAND, digits = 15), ".\n",
  sep = ""
)
cat("Output MD5: ", paste(output_md5, collapse = ", "), "\n", sep = "")
