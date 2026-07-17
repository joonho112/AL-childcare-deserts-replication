#!/usr/bin/env Rscript

# P01 Step 2.3 — Primary enhanced two-step floating catchment area (E2SFCA).
#
# WHAT: E2SFCA (Luo & Qi 2009) on the 47,670 routed pairs within 15 minutes,
#       using a stepped distance decay: weight 1.00 over 0-5 min, 0.68 over
#       5-10, 0.22 over 10-15, and 0 beyond. This is the paper's PRIMARY access
#       measure and the basis of its desert definition.
# WHY:  The stepped decay encodes that nearer providers count more than distant
#       ones -- the key refinement over 2SFCA's flat 15-minute window -- so
#       E2SFCA is the headline measure against which PPR and 2SFCA are compared.
# INPUTS / OUTPUTS: 01_od_matrix + 01_analytic_master_tract +
#       01_analytic_master_provider -> data/analytic/02_e2sfca.rds
#       (+ summary, legacy-comparison, and decay-validation CSVs).
# KEY:  The ULP shift. accessibility 1.5.0's decay_stepped switches weight when
#       travel_cost >= step (LEFT-closed bands), which would put an exact 5/10/15
#       -minute time in the FARTHER band. Nudging each break up by one
#       representable double (p01_next_double_up) makes exact-boundary times fall
#       in the intended nearer band -- i.e. RIGHT-closed 0-5/5-10/10-15 intervals.
#       The decay_validation table deliberately shows the UNCORRECTED "literal"
#       call failing and the corrected spec passing; observed boundary pairs
#       (4 at 5 min, 8 at 10, 16 at 15) are checked; the package result is
#       cross-verified against an independent hand formula to < 1e-12; and a
#       separate 4-pair toy network validates both FCA stages exactly.
#
# Run from the codebase-P01 root after Step 1.5:
#   Rscript scripts/02-3_compute_e2sfca.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c(
  "accessibility", "dplyr", "readr", "sf", "tibble", "tidyr"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!identical(as.character(utils::packageVersion("accessibility")), "1.5.0")) {
  stop("Step 2.3 is validated against accessibility 1.5.0.", call. = FALSE)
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
EXPECTED_OD_PAIRS_15 <- 47670L
# Luo-Qi stepped decay: three right-closed drive-time bands (0-5, 5-10, 10-15
# min) with weights 1.00 / 0.68 / 0.22 and 0 beyond 15 min.
BREAKS <- c(5, 10, 15)
BAND_WEIGHTS <- c(1.00, 0.68, 0.22)

OD_PATH <- p01_path("data", "analytic", "01_od_matrix.rds")
TRACT_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
PROVIDER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_provider.rds"
)
OUTPUT_PATH <- p01_path("data", "analytic", "02_e2sfca.rds")
SUMMARY_PATH <- p01_path("outputs", "tables", "02_e2sfca_summary.csv")
LEGACY_PATH <- p01_path(
  "outputs", "tables", "02_e2sfca_legacy_comparison.csv"
)
DECAY_PATH <- p01_path(
  "outputs", "tables", "02_e2sfca_decay_validation.csv"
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

metric_row <- function(metric, value, unit, note = "") {
  tibble::tibble(
    metric = as.character(metric),
    value = as.character(value),
    unit = as.character(unit),
    note = as.character(note)
  )
}

od <- readRDS(OD_PATH)
tracts <- readRDS(TRACT_PATH)
providers <- readRDS(PROVIDER_PATH)

if (nrow(tracts) != EXPECTED_TRACTS || dplyr::n_distinct(tracts$GEOID) != EXPECTED_TRACTS ||
    nrow(providers) != EXPECTED_PROVIDERS ||
    dplyr::n_distinct(providers$facility_id) != EXPECTED_PROVIDERS) {
  stop("Canonical tract/provider universes failed Step 2.3 gates.", call. = FALSE)
}
if (!all(c("tract_geoid", "provider_id", "minutes", "routing_status") %in%
         names(od)) || anyDuplicated(od[c("tract_geoid", "provider_id")])) {
  stop("Routed OD matrix failed schema or uniqueness gates.", call. = FALSE)
}

od_15 <- od |>
  dplyr::filter(
    .data$routing_status == "ok",
    is.finite(.data$minutes),
    .data$minutes >= 0,
    .data$minutes <= 15
  ) |>
  dplyr::transmute(
    from_id = as.character(.data$tract_geoid),
    to_id = as.character(.data$provider_id),
    minutes = as.numeric(.data$minutes)
  ) |>
  dplyr::arrange(.data$from_id, .data$to_id)

if (nrow(od_15) != EXPECTED_OD_PAIRS_15 || anyDuplicated(od_15[c("from_id", "to_id")])) {
  stop("Expected exactly 47,670 unique routed OD pairs at <=15 minutes.",
       call. = FALSE)
}
if (!all(od_15$from_id %in% tracts$GEOID) ||
    !all(od_15$to_id %in% providers$facility_id)) {
  stop("OD IDs are not contained in the canonical universes.", call. = FALSE)
}

tract_land_use <- sf::st_drop_geometry(tracts) |>
  dplyr::transmute(
    id = as.character(.data$GEOID),
    slots = 0,
    under5 = as.numeric(.data$total_under5E)
  )
provider_land_use <- sf::st_drop_geometry(providers) |>
  dplyr::transmute(
    id = as.character(.data$facility_id),
    slots = as.numeric(.data$day_capacity),
    under5 = 0
  )
land_use <- dplyr::bind_rows(tract_land_use, provider_land_use)
if (anyDuplicated(land_use$id) || anyNA(land_use[c("id", "slots", "under5")]) ||
    any(land_use$slots < 0) || any(land_use$under5 < 0)) {
  stop("FCA land-use data failed ID, completeness, or nonnegativity gates.",
       call. = FALSE)
}

# Prove the package's literal plan example is not the requested Luo-Qi bands,
# then prove the corrected ULP-shifted specification at and around boundaries.
test_minutes <- c(
  0, 4.999999, 5, p01_next_double_up(5), 7.5,
  9.999999, 10, p01_next_double_up(10), 12.5,
  14.999999, 15, p01_next_double_up(15), 15.000001, 16
)
expected_weights <- luo_qi_weight_reference(test_minutes, BREAKS, BAND_WEIGHTS)
literal_decay <- accessibility::decay_stepped(
  steps = BREAKS,
  weights = BAND_WEIGHTS
)
literal_weights <- literal_decay(test_minutes)[[1L]]
corrected_spec <- luo_qi_decay_spec(BREAKS, BAND_WEIGHTS)
corrected_weights <- corrected_spec$decay_function(test_minutes)[[1L]]

# This table is EVIDENCE of the ULP problem and its fix, side by side. The
# "plan_literal" rows use the naive package call and are EXPECTED to fail at the
# boundaries; the "corrected_right_closed" rows use the ULP-shifted spec and must
# pass. The gate just below asserts exactly that asymmetric outcome.
decay_validation <- dplyr::bind_rows(
  tibble::tibble(
    validation = "plan_literal_v1.5.0",
    minutes = test_minutes,
    expected_weight = expected_weights,
    actual_weight = literal_weights,
    pass = literal_weights == expected_weights,
    note = paste0(
      "Uncorrected plan call; package prepends weight 1 and changes at each ",
      "step, so this is intentionally expected to fail some test points."
    )
  ),
  tibble::tibble(
    validation = "corrected_right_closed",
    minutes = test_minutes,
    expected_weight = expected_weights,
    actual_weight = corrected_weights,
    pass = corrected_weights == expected_weights,
    note = paste0(
      "Package steps shifted one representable double upward; package ",
      "weights are 0.68/0.22/0."
    )
  )
)
if (all(decay_validation$pass[decay_validation$validation ==
                              "plan_literal_v1.5.0"]) ||
    !all(decay_validation$pass[decay_validation$validation ==
                               "corrected_right_closed"])) {
  stop("Decay boundary validation did not produce the expected result.",
       call. = FALSE)
}

boundary_observed <- lapply(BREAKS, function(boundary) {
  observed <- od_15$minutes[od_15$minutes == boundary]
  actual <- corrected_spec$decay_function(observed)[[1L]]
  expected <- luo_qi_weight_reference(observed, BREAKS, BAND_WEIGHTS)
  tibble::tibble(
    validation = paste0("observed_exact_boundary_", boundary),
    minutes = observed,
    expected_weight = expected,
    actual_weight = actual,
    pass = actual == expected,
    note = paste(length(observed), "observed routed OD pairs exactly at boundary")
  )
}) |>
  dplyr::bind_rows()
if (!identical(vapply(BREAKS, function(x) sum(od_15$minutes == x), integer(1)),
               c(4L, 8L, 16L)) || !all(boundary_observed$pass)) {
  stop("Observed 5/10/15-minute boundary-pair validation failed.",
       call. = FALSE)
}
decay_validation <- dplyr::bind_rows(decay_validation, boundary_observed)

# Primary result: accessibility::floating_catchment_area(method = "2sfca").
e2sfca_core <- compute_e2sfca(
  travel_matrix = od_15,
  land_use_data = land_use,
  origin_ids = tracts$GEOID,
  cutoff = 15,
  breaks = BREAKS,
  band_weights = BAND_WEIGHTS
)

# Add transparent catchment counts while preserving all 1,436 canonical tracts.
band_counts <- od_15 |>
  dplyr::mutate(
    band = dplyr::case_when(
      .data$minutes <= 5 ~ "n_providers_0_5",
      .data$minutes <= 10 ~ "n_providers_5_10",
      TRUE ~ "n_providers_10_15"
    )
  ) |>
  dplyr::count(.data$from_id, .data$band, name = "n") |>
  tidyr::pivot_wider(names_from = "band", values_from = "n",
                     values_fill = 0)

for (column in c("n_providers_0_5", "n_providers_5_10", "n_providers_10_15")) {
  if (!column %in% names(band_counts)) band_counts[[column]] <- 0L
}

result <- e2sfca_core |>
  dplyr::left_join(band_counts, by = c("GEOID" = "from_id")) |>
  dplyr::mutate(
    dplyr::across(
      dplyr::starts_with("n_providers_"),
      ~ dplyr::coalesce(as.integer(.x), 0L)
    ),
    n_providers_within_15min = .data$n_providers_0_5 +
      .data$n_providers_5_10 + .data$n_providers_10_15,
    no_provider_within_15min = .data$n_providers_within_15min == 0L
  ) |>
  dplyr::select(
    "GEOID", "e2sfca",
    "n_providers_0_5", "n_providers_5_10",
    "n_providers_10_15", "n_providers_within_15min",
    "no_provider_within_15min"
  )

if (nrow(result) != EXPECTED_TRACTS || anyDuplicated(result$GEOID) ||
    anyNA(result) || any(!is.finite(result$e2sfca)) ||
    any(result$e2sfca < 0) ||
    sum(result$n_providers_within_15min) != EXPECTED_OD_PAIRS_15) {
  stop("Final E2SFCA result failed universe or numeric integrity gates.",
       call. = FALSE)
}

# Independent full-formula QA. This is a cross-check only; package output above
# remains primary. Positive weights are assigned by the explicit intended rule.
qa_pairs <- od_15 |>
  dplyr::mutate(
    weight = luo_qi_weight_reference(.data$minutes, BREAKS, BAND_WEIGHTS)
  ) |>
  dplyr::left_join(
    sf::st_drop_geometry(tracts) |>
      dplyr::transmute(from_id = as.character(.data$GEOID),
                       under5 = as.numeric(.data$total_under5E)),
    by = "from_id"
  ) |>
  dplyr::left_join(
    sf::st_drop_geometry(providers) |>
      dplyr::transmute(to_id = as.character(.data$facility_id),
                       slots = as.numeric(.data$day_capacity)),
    by = "to_id"
  )

provider_ratios <- qa_pairs |>
  dplyr::group_by(.data$to_id) |>
  dplyr::summarise(
    slots = dplyr::first(.data$slots),
    weighted_demand = sum(.data$under5 * .data$weight),
    ratio = dplyr::if_else(
      .data$weighted_demand > 0,
      .data$slots / .data$weighted_demand,
      0
    ),
    .groups = "drop"
  )

if (anyNA(provider_ratios) || any(!is.finite(provider_ratios$ratio)) ||
    any(provider_ratios$weighted_demand < 0) ||
    any(provider_ratios$ratio < 0)) {
  stop("Independent provider-ratio QA found NA/Inf/negative values.",
       call. = FALSE)
}

independent <- qa_pairs |>
  dplyr::left_join(provider_ratios[c("to_id", "ratio")], by = "to_id") |>
  dplyr::group_by(.data$from_id) |>
  dplyr::summarise(e2sfca_independent = sum(.data$ratio * .data$weight),
                   .groups = "drop")
independent_complete <- tibble::tibble(GEOID = as.character(tracts$GEOID)) |>
  dplyr::left_join(independent, by = c("GEOID" = "from_id")) |>
  dplyr::mutate(
    e2sfca_independent = dplyr::coalesce(.data$e2sfca_independent, 0)
  )
# Cross-check: the package E2SFCA must match a from-scratch two-stage
# implementation (provider ratios, then origin sums, using the reference weight
# function) to < 1e-12. Agreement means the package call and the intended Luo-Qi
# formula are the same computation -- the package is not a black box here.
package_formula_max_abs_diff <- max(abs(
  result$e2sfca - independent_complete$e2sfca_independent
))
if (package_formula_max_abs_diff > 1e-12) {
  stop("Package result differs from the independent full formula by >1e-12.",
       call. = FALSE)
}

# A separate four-pair toy network validates the two FCA stages exactly.
toy_tm <- data.frame(
  from_id = c("T1", "T1", "T2", "T2"),
  to_id = c("P1", "P2", "P1", "P2"),
  minutes = c(5, 12, 8, 16),
  stringsAsFactors = FALSE
)
toy_land <- data.frame(
  id = c("T1", "T2", "P1", "P2"),
  slots = c(0, 0, 10, 20),
  under5 = c(100, 50, 0, 0),
  stringsAsFactors = FALSE
)
toy_package <- compute_e2sfca(
  toy_tm, toy_land, origin_ids = c("T1", "T2"),
  cutoff = 15, breaks = BREAKS, band_weights = BAND_WEIGHTS
)
toy_expected <- c(
  T1 = 10 / (100 * 1 + 50 * 0.68) * 1 + 20 / (100 * 0.22) * 0.22,
  T2 = 10 / (100 * 1 + 50 * 0.68) * 0.68
)
toy_max_abs_diff <- max(abs(
  toy_package$e2sfca - unname(toy_expected[toy_package$GEOID])
))
if (toy_max_abs_diff > 1e-12) {
  stop("Toy-network package E2SFCA did not match the hand calculation.",
       call. = FALSE)
}

# A package-based 15-minute 2SFCA calculation supplies the planned same-input
# rank/correlation diagnostic without depending on the concurrently built 2.2 file.
sfca2_package <- accessibility::floating_catchment_area(
  travel_matrix = as.data.frame(od_15),
  land_use_data = as.data.frame(land_use),
  opportunity = "slots",
  travel_cost = "minutes",
  demand = "under5",
  method = "2sfca",
  decay_function = accessibility::decay_binary(cutoff = 15),
  fill_missing_ids = TRUE
) |>
  as.data.frame()
sfca2_complete <- tibble::tibble(GEOID = as.character(tracts$GEOID)) |>
  dplyr::left_join(
    sfca2_package |>
      dplyr::transmute(GEOID = as.character(.data$id),
                       sfca2_15min = as.numeric(.data$slots)),
    by = "GEOID"
  ) |>
  dplyr::mutate(sfca2_15min = dplyr::coalesce(.data$sfca2_15min, 0))

# Legacy hand-roll comparison is diagnostic because it used isochrone bands,
# legacy supply/demand processing, and a different impedance definition.
legacy <- read_src(PATH_PAPER1_E2SFCA) |>
  dplyr::transmute(
    GEOID = as.character(.data$tract_GEOID),
    e2sfca_legacy = as.numeric(.data$A_E2SFCA)
  )
legacy_join <- result |>
  dplyr::select("GEOID", "e2sfca") |>
  dplyr::inner_join(legacy, by = "GEOID") |>
  dplyr::mutate(difference_fresh_minus_legacy =
                  .data$e2sfca - .data$e2sfca_legacy)
if (nrow(legacy_join) != EXPECTED_TRACTS || anyNA(legacy_join)) {
  stop("Legacy E2SFCA comparison does not cover all canonical tracts.",
       call. = FALSE)
}

legacy_comparison <- dplyr::bind_rows(
  metric_row("n_joined_tracts", nrow(legacy_join), "tracts"),
  metric_row("pearson_r", stats::cor(legacy_join$e2sfca,
                                      legacy_join$e2sfca_legacy), "correlation",
             paste0("Diagnostic only: fresh uses continuous routed OD; legacy ",
                    "uses isochrone bands and legacy inputs.")),
  metric_row("spearman_rho", stats::cor(legacy_join$e2sfca,
                                         legacy_join$e2sfca_legacy,
                                         method = "spearman"), "correlation"),
  metric_row("mean_fresh", mean(legacy_join$e2sfca), "slots_per_child"),
  metric_row("mean_legacy", mean(legacy_join$e2sfca_legacy), "slots_per_child"),
  metric_row("mean_difference", mean(legacy_join$difference_fresh_minus_legacy),
             "slots_per_child"),
  metric_row("median_difference", stats::median(
    legacy_join$difference_fresh_minus_legacy), "slots_per_child"),
  metric_row("mean_absolute_difference", mean(abs(
    legacy_join$difference_fresh_minus_legacy)), "slots_per_child"),
  metric_row("max_absolute_difference", max(abs(
    legacy_join$difference_fresh_minus_legacy)), "slots_per_child"),
  metric_row("n_both_zero", sum(legacy_join$e2sfca == 0 &
                                  legacy_join$e2sfca_legacy == 0), "tracts"),
  metric_row("n_fresh_zero_legacy_positive", sum(legacy_join$e2sfca == 0 &
                                                   legacy_join$e2sfca_legacy > 0),
             "tracts"),
  metric_row("n_fresh_positive_legacy_zero", sum(legacy_join$e2sfca > 0 &
                                                   legacy_join$e2sfca_legacy == 0),
             "tracts")
)

atomic_save_rds(result, OUTPUT_PATH)
output_md5 <- unname(tools::md5sum(OUTPUT_PATH))

weighted_capacity_recovered <- sum(
  result$e2sfca * sf::st_drop_geometry(tracts)$total_under5E
)
capacity_with_positive_denominator <- sum(
  provider_ratios$slots[provider_ratios$weighted_demand > 0]
)
summary_table <- dplyr::bind_rows(
  metric_row("accessibility_package_version",
             as.character(utils::packageVersion("accessibility")), "version"),
  metric_row("n_tracts", nrow(result), "tracts"),
  metric_row("n_od_pairs_le_15", nrow(od_15), "pairs"),
  metric_row("n_origins_with_pair_le_15", dplyr::n_distinct(od_15$from_id),
             "tracts"),
  metric_row("n_providers_with_pair_le_15", dplyr::n_distinct(od_15$to_id),
             "providers"),
  metric_row("n_exactly_5min", sum(od_15$minutes == 5), "pairs"),
  metric_row("n_exactly_10min", sum(od_15$minutes == 10), "pairs"),
  metric_row("n_exactly_15min", sum(od_15$minutes == 15), "pairs"),
  metric_row("n_zero_demand_tracts",
             sum(sf::st_drop_geometry(tracts)$total_under5E == 0), "tracts",
             "Retained in the full analysis universe; origin demand is not an E2SFCA divisor."),
  metric_row("n_zero_demand_tracts_with_positive_access",
             sum(sf::st_drop_geometry(tracts)$total_under5E == 0 &
                   result$e2sfca > 0), "tracts"),
  metric_row("n_zero_access_tracts", sum(result$e2sfca == 0), "tracts"),
  metric_row("minimum", min(result$e2sfca), "slots_per_child"),
  metric_row("p05", unname(stats::quantile(result$e2sfca, 0.05)),
             "slots_per_child"),
  metric_row("p25", unname(stats::quantile(result$e2sfca, 0.25)),
             "slots_per_child"),
  metric_row("median", stats::median(result$e2sfca), "slots_per_child"),
  metric_row("mean", mean(result$e2sfca), "slots_per_child"),
  metric_row("p75", unname(stats::quantile(result$e2sfca, 0.75)),
             "slots_per_child"),
  metric_row("p95", unname(stats::quantile(result$e2sfca, 0.95)),
             "slots_per_child"),
  metric_row("maximum", max(result$e2sfca), "slots_per_child"),
  metric_row("under5_weighted_mean",
             stats::weighted.mean(result$e2sfca,
                                  sf::st_drop_geometry(tracts)$total_under5E),
             "slots_per_child"),
  metric_row("pearson_r_with_package_2sfca15",
             stats::cor(result$e2sfca, sfca2_complete$sfca2_15min),
             "correlation"),
  metric_row("spearman_rho_with_package_2sfca15",
             stats::cor(result$e2sfca, sfca2_complete$sfca2_15min,
                        method = "spearman"), "correlation"),
  metric_row("n_provider_denominator_zero",
             sum(provider_ratios$weighted_demand == 0), "providers_in_od15"),
  metric_row("n_positive_slot_provider_denominator_zero",
             sum(provider_ratios$weighted_demand == 0 & provider_ratios$slots > 0),
             "providers_in_od15"),
  metric_row("n_infinite_provider_ratios", sum(!is.finite(provider_ratios$ratio)),
             "providers_in_od15"),
  metric_row("weighted_capacity_recovered", weighted_capacity_recovered,
             "licensed_day_slots"),
  metric_row("capacity_with_positive_denominator",
             capacity_with_positive_denominator, "licensed_day_slots"),
  metric_row("capacity_conservation_abs_diff",
             abs(weighted_capacity_recovered - capacity_with_positive_denominator),
             "licensed_day_slots"),
  metric_row("package_formula_max_abs_diff", package_formula_max_abs_diff,
             "slots_per_child"),
  metric_row("toy_formula_max_abs_diff", toy_max_abs_diff, "slots_per_child"),
  metric_row("output_md5", output_md5, "md5")
)

atomic_write_csv(summary_table, SUMMARY_PATH)
atomic_write_csv(legacy_comparison, LEGACY_PATH)
atomic_write_csv(decay_validation, DECAY_PATH)

message(
  "Step 2.3 complete: ", nrow(result), " tracts; ",
  nrow(od_15), " routed pairs <=15 min; median E2SFCA=",
  format(stats::median(result$e2sfca), digits = 8),
  "; package/formula max diff=", format(package_formula_max_abs_diff,
                                         scientific = TRUE), "."
)
