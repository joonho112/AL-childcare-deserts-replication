#!/usr/bin/env Rscript

# P01 Step 2.5 — Catchment size, urban/rural rule, and decay sensitivity.
#
# WHAT: Recomputes access and desert status under 24 specifications: 7 uniform
#       cutoffs (5/10/15/20/30/45/60 min) x 3 decay families (binary, stepped,
#       exponential), plus 3 variable "Urban 15 / Rural 45" scenarios. Each is
#       compared to the primary spec and within its own decay family, with
#       urban/rural reclassification broken out.
# WHY:  This is the robustness backbone of the paper's argument: it shows how far
#       desert geography moves as the catchment size and decay shape change, i.e.
#       how much of the desert map is an artifact of those modeling choices.
# INPUTS / OUTPUTS: 01_analytic_master_tract + 01_analytic_master_provider +
#       01_od_matrix + the Step 2.2/2.3 baselines ->
#       data/analytic/02_catchment_sensitivity.rds (+ scenario-summary,
#       primary/family comparison, reclassification, variable-map, QA, and
#       prefilter-proof CSVs).
# KEY:  The 15-min binary and stepped scenarios must REPRODUCE Steps 2.2 and 2.3
#       to 1e-12, anchoring the whole grid to the primary results. The variable
#       rule scales cost by reference/origin cutoff and feeds BOTH provider
#       denominators and origin sums -- no invented urban/rural provider class,
#       and no RUCC field is assumed (only the canonical binary urban_rural).
#       No-provider counts are mathematically monotone as a uniform cutoff grows
#       (asserted), but desert status is NOT monotone because larger catchments
#       add competing demand too -- so that direction is REPORTED, not imposed.
#       Exponential decay is normalized with lambda = -log(0.22)/cutoff; the
#       Step 1.4 60-minute prefilter proof is required; output is round-trip and
#       SHA-256 verified.
#
# Run from the codebase-P01 root after Steps 2.2 and 2.3.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c(
  "accessibility", "digest", "dplyr", "readr", "sf", "tibble", "tidyr"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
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
EXPECTED_OD_PAIRS <- 1430357L
EXPECTED_PACKAGE_VERSION <- "1.5.0"
CUTOFFS <- c(5, 10, 15, 20, 30, 45, 60)
DECAYS <- c("binary", "stepped", "exponential")
DESERT_THRESHOLD <- 0.33
URBAN_CUTOFF <- 15
RURAL_CUTOFF <- 45
REFERENCE_CUTOFF <- 15
NUMERIC_TOLERANCE <- 1e-12

TRACT_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
PROVIDER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_provider.rds"
)
OD_PATH <- p01_path("data", "analytic", "01_od_matrix.rds")
BASE_2SFCA_PATH <- p01_path("data", "analytic", "02_2sfca_15min.rds")
BASE_E2SFCA_PATH <- p01_path("data", "analytic", "02_e2sfca.rds")
OUTPUT_PATH <- p01_path(
  "data", "analytic", "02_catchment_sensitivity.rds"
)
SUMMARY_PATH <- p01_path(
  "outputs", "tables", "02_catchment_scenario_summary.csv"
)
PRIMARY_COMPARISON_PATH <- p01_path(
  "outputs", "tables", "02_catchment_comparison_to_primary.csv"
)
FAMILY_COMPARISON_PATH <- p01_path(
  "outputs", "tables", "02_catchment_family_comparisons.csv"
)
RECLASSIFICATION_PATH <- p01_path(
  "outputs", "tables", "02_catchment_urban_rural_reclassification.csv"
)
VARIABLE_MAP_PATH <- p01_path(
  "outputs", "tables", "02_catchment_variable_reclassification_tracts.csv"
)
QA_PATH <- p01_path("outputs", "tables", "02_catchment_qa.csv")
PREFILTER_PATH <- p01_path(
  "outputs", "tables", "02_catchment_prefilter_proof.csv"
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

cohen_kappa <- function(x, y) {
  x <- as.logical(x)
  y <- as.logical(y)
  stopifnot(length(x) == length(y), !anyNA(x), !anyNA(y))
  observed <- mean(x == y)
  expected <- mean(x) * mean(y) + mean(!x) * mean(!y)
  if (abs(1 - expected) < .Machine$double.eps) return(NA_real_)
  (observed - expected) / (1 - expected)
}

qa_rows <- list()
add_qa <- function(check_id, expected, observed, passed, note) {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    passed = isTRUE(passed),
    note = as.character(note)
  )
}

package_version <- as.character(utils::packageVersion("accessibility"))
stop_unless(
  identical(package_version, EXPECTED_PACKAGE_VERSION),
  paste0("Expected accessibility ", EXPECTED_PACKAGE_VERSION,
         ", found ", package_version, ".")
)
add_qa(
  "accessibility_package_version", EXPECTED_PACKAGE_VERSION, package_version,
  identical(package_version, EXPECTED_PACKAGE_VERSION),
  "All sensitivity FCA scores use accessibility::floating_catchment_area()."
)

tracts_sf <- readRDS(TRACT_PATH)
providers_sf <- readRDS(PROVIDER_PATH)
od <- readRDS(OD_PATH)
base_2sfca <- readRDS(BASE_2SFCA_PATH)
base_e2sfca <- readRDS(BASE_E2SFCA_PATH)
stop_unless(inherits(tracts_sf, "sf"), "Tract master must be sf.")
stop_unless(inherits(providers_sf, "sf"), "Provider master must be sf.")
tracts <- sf::st_drop_geometry(tracts_sf)
providers <- sf::st_drop_geometry(providers_sf)

stop_unless(nrow(tracts) == EXPECTED_TRACTS, "Unexpected tract count.")
stop_unless(nrow(providers) == EXPECTED_PROVIDERS, "Unexpected provider count.")
stop_unless(nrow(od) == EXPECTED_OD_PAIRS, "Unexpected OD-pair count.")
stop_unless(!anyDuplicated(tracts$GEOID), "Duplicate tract GEOID.")
stop_unless(!anyDuplicated(providers$facility_id), "Duplicate provider id.")
stop_unless(!anyDuplicated(od[c("tract_geoid", "provider_id")]),
            "Duplicate OD pair.")
stop_unless(all(od$routing_status == "ok"), "Sensitivity requires routed pairs.")
stop_unless(all(c("GEOID", "total_under5E", "is_zero_demand",
                  "urban_rural") %in% names(tracts)),
            "Tract master lacks required demand/urban-rural fields.")
stop_unless(setequal(unique(tracts$urban_rural), c("Urban", "Rural")),
            "urban_rural must contain exactly Urban and Rural.")

rucc_fields <- names(tracts)[grepl("rucc|rural.urban.continuum", names(tracts),
                                   ignore.case = TRUE)]
add_qa(
  "rucc_field_audit", "no RUCC assumed", paste(rucc_fields, collapse = ";"),
  length(rucc_fields) == 0L,
  paste0(
    "No RUCC field exists. Variable catchment therefore uses the canonical ",
    "binary urban_rural field; no suburban/RUCC category was invented."
  )
)

land_use <- dplyr::bind_rows(
  tracts |>
    dplyr::transmute(
      id = as.character(.data$GEOID),
      under5 = as.numeric(.data$total_under5E),
      slots = 0
    ),
  providers |>
    dplyr::transmute(
      id = as.character(.data$facility_id),
      under5 = 0,
      slots = as.numeric(.data$day_capacity)
    )
)
stop_unless(!anyDuplicated(land_use$id), "Tract/provider IDs overlap.")

travel_base <- od |>
  dplyr::transmute(
    from_id = as.character(.data$tract_geoid),
    to_id = as.character(.data$provider_id),
    minutes = as.numeric(.data$minutes)
  ) |>
  dplyr::arrange(.data$from_id, .data$to_id)

scenario_results <- list()
scenario_qas <- list()

run_scenario <- function(
    scenario_id,
    catchment_rule,
    decay_type,
    uniform_cutoff = NA_real_) {
  if (catchment_rule == "uniform") {
    scenario_matrix <- travel_base |>
      dplyr::filter(.data$minutes <= uniform_cutoff) |>
      dplyr::transmute(
        from_id = .data$from_id,
        to_id = .data$to_id,
        analysis_minutes = .data$minutes
      )
    reference_cutoff <- uniform_cutoff
    origin_cutoffs <- rep(uniform_cutoff, nrow(tracts))
    rule_description <- paste0(
      "All tract-provider pairs eligible when routed minutes <= ",
      uniform_cutoff, "."
    )
  } else {
    origin_rule <- tracts |>
      dplyr::transmute(
        from_id = as.character(.data$GEOID),
        origin_cutoff = dplyr::if_else(
          .data$urban_rural == "Urban", URBAN_CUTOFF, RURAL_CUTOFF
        )
      )
    scenario_matrix <- travel_base |>
      dplyr::inner_join(origin_rule, by = "from_id") |>
      dplyr::filter(.data$minutes <= .data$origin_cutoff) |>
      # Rescale each pair's time onto the common 15-minute decay scale so a rural
      # origin's 45-minute window maps into the same 0-5/5-10/10-15 bands as an
      # urban origin's 15-minute window. The scaled cost then drives BOTH the
      # provider denominator and the origin sum -- the rule is origin-based, so
      # no provider is ever assigned an invented urban/rural class.
      dplyr::transmute(
        from_id = .data$from_id,
        to_id = .data$to_id,
        analysis_minutes = .data$minutes *
          REFERENCE_CUTOFF / .data$origin_cutoff
      )
    reference_cutoff <- REFERENCE_CUTOFF
    origin_cutoffs <- origin_rule$origin_cutoff[
      match(tracts$GEOID, origin_rule$from_id)
    ]
    rule_description <- paste0(
      "Origin-based asymmetric FCA: Urban origins admit providers <=15 ",
      "minutes and Rural origins <=45. The same origin-specific eligibility ",
      "and scaled cost enters provider denominators and origin sums; providers ",
      "are not assigned an invented urban/rural class."
    )
  }

  result <- p01_compute_fca_scenario(
    travel_matrix = as.data.frame(scenario_matrix),
    land_use_data = as.data.frame(land_use),
    origin_ids = as.character(tracts$GEOID),
    decay_type = decay_type,
    reference_cutoff = reference_cutoff,
    scenario_id = scenario_id
  )
  qa <- attr(result, "scenario_qa")
  attr(result, "scenario_qa") <- NULL
  result <- result |>
    dplyr::mutate(
      scenario_id = scenario_id,
      catchment_rule = catchment_rule,
      decay_type = decay_type,
      uniform_cutoff_applicable = catchment_rule == "uniform",
      uniform_cutoff_minutes = ifelse(
        catchment_rule == "uniform", as.numeric(uniform_cutoff), 0
      ),
      urban_cutoff_minutes = ifelse(
        catchment_rule == "uniform", uniform_cutoff, URBAN_CUTOFF
      ),
      rural_cutoff_minutes = ifelse(
        catchment_rule == "uniform", uniform_cutoff, RURAL_CUTOFF
      ),
      origin_cutoff_minutes = as.numeric(origin_cutoffs),
      rule_description = rule_description,
      desert_threshold = DESERT_THRESHOLD,
      is_desert = .data$access < DESERT_THRESHOLD
    ) |>
    dplyr::left_join(
      tracts |>
        dplyr::transmute(
          GEOID = as.character(.data$GEOID),
          urban_rural = as.character(.data$urban_rural),
          total_under5E = as.numeric(.data$total_under5E),
          is_zero_demand = as.logical(.data$is_zero_demand)
        ),
      by = "GEOID"
    ) |>
    dplyr::select(
      "scenario_id", "GEOID", "catchment_rule", "decay_type",
      "uniform_cutoff_applicable",
      "uniform_cutoff_minutes", "urban_cutoff_minutes",
      "rural_cutoff_minutes", "origin_cutoff_minutes",
      "rule_description", "desert_threshold", "access", "is_desert",
      "n_providers", "n_fca_eligible_providers", "no_provider",
      "urban_rural", "total_under5E", "is_zero_demand"
    )
  list(result = result, qa = qa)
}

for (cutoff in CUTOFFS) {
  for (decay_type in DECAYS) {
    scenario_id <- sprintf("uniform_%s_%02d", decay_type, cutoff)
    calculated <- run_scenario(
      scenario_id, "uniform", decay_type, uniform_cutoff = cutoff
    )
    scenario_results[[scenario_id]] <- calculated$result
    scenario_qas[[scenario_id]] <- calculated$qa
  }
}
for (decay_type in DECAYS) {
  scenario_id <- paste0("variable_", decay_type, "_u15_r45")
  calculated <- run_scenario(scenario_id, "variable_urban15_rural45",
                             decay_type)
  scenario_results[[scenario_id]] <- calculated$result
  scenario_qas[[scenario_id]] <- calculated$qa
}

sensitivity <- dplyr::bind_rows(scenario_results) |>
  dplyr::arrange(.data$scenario_id, .data$GEOID)
scenario_qa <- dplyr::bind_rows(scenario_qas) |>
  dplyr::arrange(.data$scenario_id)

expected_rows <- EXPECTED_TRACTS * length(scenario_results)
stop_unless(nrow(sensitivity) == expected_rows, "Sensitivity row count failed.")
stop_unless(dplyr::n_distinct(sensitivity$scenario_id) == 24L,
            "Expected 24 sensitivity scenarios.")
stop_unless(!anyDuplicated(sensitivity[c("scenario_id", "GEOID")]),
            "Duplicate scenario-tract key.")
stop_unless(!anyNA(sensitivity), "Sensitivity output contains NA.")
stop_unless(all(is.finite(sensitivity$access)),
            "Sensitivity output contains non-finite access.")
stop_unless(all(sensitivity$access >= 0), "Sensitivity output is negative.")

baseline_binary <- sensitivity |>
  dplyr::filter(.data$scenario_id == "uniform_binary_15") |>
  dplyr::arrange(.data$GEOID)
baseline_stepped <- sensitivity |>
  dplyr::filter(.data$scenario_id == "uniform_stepped_15") |>
  dplyr::arrange(.data$GEOID)
base_2sfca_plain <- sf::st_drop_geometry(base_2sfca) |>
  dplyr::arrange(.data$GEOID)
base_e2sfca_plain <- base_e2sfca |>
  dplyr::arrange(.data$GEOID)

binary_max_diff <- max(abs(
  baseline_binary$access -
    base_2sfca_plain$A_2SFCA[match(baseline_binary$GEOID,
                                   base_2sfca_plain$GEOID)]
))
stepped_max_diff <- max(abs(
  baseline_stepped$access -
    base_e2sfca_plain$e2sfca[match(baseline_stepped$GEOID,
                                   base_e2sfca_plain$GEOID)]
))
# Anchor the grid to the primary results: the 15-min binary scenario must equal
# Step 2.2's 2SFCA and the 15-min stepped scenario must equal Step 2.3's E2SFCA,
# both to 1e-12. If these tie points drift, the whole sensitivity surface is
# untrustworthy, so the run aborts here.
stop_unless(binary_max_diff <= NUMERIC_TOLERANCE,
            "15-minute binary baseline differs from Step 2.2.")
stop_unless(stepped_max_diff <= NUMERIC_TOLERANCE,
            "15-minute stepped baseline differs from Step 2.3.")
add_qa("baseline_2sfca_max_abs_diff", "<=1e-12", binary_max_diff,
       binary_max_diff <= NUMERIC_TOLERANCE,
       "uniform_binary_15 exactly reproduces Step 2.2 within tolerance.")
add_qa("baseline_e2sfca_max_abs_diff", "<=1e-12", stepped_max_diff,
       stepped_max_diff <= NUMERIC_TOLERANCE,
       "uniform_stepped_15 exactly reproduces Step 2.3 within tolerance.")

# Recompute the primary baseline with the same package path to verify deterministic
# package calculation independently of serialization.
baseline_repeat <- run_scenario(
  "uniform_stepped_15", "uniform", "stepped", uniform_cutoff = 15
)$result |>
  dplyr::arrange(.data$GEOID)
repeat_max_diff <- max(abs(baseline_repeat$access - baseline_stepped$access))
stop_unless(repeat_max_diff == 0, "Repeated baseline package call changed.")
add_qa("baseline_package_recompute_max_abs_diff", "0", repeat_max_diff,
       repeat_max_diff == 0,
       "Repeated accessibility package computation was bit-identical.")

# Validate the custom variable-catchment transformation with an independent
# complete E2SFCA formula. This cross-check does not replace the package result.
variable_rule_qa <- tracts |>
  dplyr::transmute(
    from_id = as.character(.data$GEOID),
    origin_cutoff = dplyr::if_else(
      .data$urban_rural == "Urban", URBAN_CUTOFF, RURAL_CUTOFF
    ),
    under5 = as.numeric(.data$total_under5E)
  )
variable_pairs_qa <- travel_base |>
  dplyr::inner_join(variable_rule_qa, by = "from_id") |>
  dplyr::filter(.data$minutes <= .data$origin_cutoff) |>
  dplyr::mutate(
    analysis_minutes = .data$minutes *
      REFERENCE_CUTOFF / .data$origin_cutoff,
    weight = dplyr::case_when(
      .data$analysis_minutes <= 5 ~ 1,
      .data$analysis_minutes <= 10 ~ 0.68,
      TRUE ~ 0.22
    )
  ) |>
  dplyr::left_join(
    providers |>
      dplyr::transmute(
        to_id = as.character(.data$facility_id),
        slots = as.numeric(.data$day_capacity)
      ),
    by = "to_id"
  )
variable_ratios_qa <- variable_pairs_qa |>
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
variable_independent_qa <- variable_pairs_qa |>
  dplyr::left_join(
    variable_ratios_qa |>
      dplyr::select("to_id", "ratio"),
    by = "to_id"
  ) |>
  dplyr::group_by(.data$from_id) |>
  dplyr::summarise(
    independent_access = sum(.data$ratio * .data$weight),
    .groups = "drop"
  )
variable_package_qa <- scenario_results[["variable_stepped_u15_r45"]] |>
  dplyr::select("GEOID", "access") |>
  dplyr::left_join(
    variable_independent_qa,
    by = c("GEOID" = "from_id")
  ) |>
  dplyr::mutate(
    independent_access = dplyr::coalesce(.data$independent_access, 0)
  )
variable_formula_max_diff <- max(abs(
  variable_package_qa$access - variable_package_qa$independent_access
))
stop_unless(variable_formula_max_diff <= NUMERIC_TOLERANCE,
            "Variable stepped package result failed independent formula QA.")
add_qa("variable_stepped_independent_formula_max_abs_diff", "<=1e-12",
       variable_formula_max_diff,
       variable_formula_max_diff <= NUMERIC_TOLERANCE,
       paste0(
         "Independent two-stage formula confirms that origin-specific scaled ",
         "costs enter both provider denominators and origin sums."
       ))

stepped_decay_qa <- p01_sensitivity_decay("stepped", 15)
stepped_test_minutes <- c(0, 5, p01_next_double_up_sensitivity(5),
                          10, p01_next_double_up_sensitivity(10),
                          15, p01_next_double_up_sensitivity(15))
stepped_expected <- c(1, 1, 0.68, 0.68, 0.22, 0.22, 0)
stepped_observed <- stepped_decay_qa$decay_function(
  stepped_test_minutes
)[[1L]]
stepped_boundary_pass <- identical(stepped_observed, stepped_expected)
stop_unless(stepped_boundary_pass, "Stepped sensitivity boundary QA failed.")
add_qa("stepped_right_closed_boundary_weights", "1/1/.68/.68/.22/.22/0",
       paste(stepped_observed, collapse = "/"), stepped_boundary_pass,
       "Tests exact boundaries and the next representable double above each.")

exponential_decay_qa <- p01_sensitivity_decay("exponential", 15)
exponential_endpoints <- exponential_decay_qa$decay_function(c(0, 15))[[1L]]
exponential_endpoint_pass <- max(abs(exponential_endpoints - c(1, 0.22))) <=
  NUMERIC_TOLERANCE
stop_unless(exponential_endpoint_pass,
            "Exponential endpoint normalization QA failed.")
add_qa("exponential_endpoint_weights", "1/0.22",
       paste(format(exponential_endpoints, digits = 15), collapse = "/"),
       exponential_endpoint_pass,
       "lambda=-log(0.22)/cutoff normalizes weights at 0 and the cutoff.")

summary_table <- sensitivity |>
  dplyr::group_by(
    .data$scenario_id, .data$catchment_rule, .data$decay_type,
    .data$uniform_cutoff_minutes, .data$urban_cutoff_minutes,
    .data$rural_cutoff_minutes
  ) |>
  dplyr::summarise(
    n_tracts_all = dplyr::n(),
    n_tracts_nonzero_demand = sum(!.data$is_zero_demand),
    mean_access_all = mean(.data$access),
    median_access_all = stats::median(.data$access),
    mean_access_nonzero_demand = mean(.data$access[!.data$is_zero_demand]),
    desert_tracts_all = sum(.data$is_desert),
    desert_rate_all = mean(.data$is_desert),
    desert_tracts_nonzero_demand = sum(
      .data$is_desert & !.data$is_zero_demand
    ),
    desert_rate_nonzero_demand = mean(
      .data$is_desert[!.data$is_zero_demand]
    ),
    children_in_desert_tracts = sum(
      .data$total_under5E[.data$is_desert]
    ),
    children_desert_rate = sum(
      .data$total_under5E[.data$is_desert]
    ) / sum(.data$total_under5E),
    no_provider_tracts_all = sum(.data$no_provider),
    no_provider_tracts_nonzero_demand = sum(
      .data$no_provider & !.data$is_zero_demand
    ),
    n_zero_denominator_providers_excluded = dplyr::first(
      scenario_qa$n_zero_denominator_providers_excluded[
        match(.data$scenario_id[[1L]], scenario_qa$scenario_id)
      ]
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(.data$scenario_id)

compare_vectors <- function(candidate, baseline, baseline_id) {
  joined <- candidate |>
    dplyr::select("GEOID", "access", "is_desert", "urban_rural") |>
    dplyr::inner_join(
      baseline |>
        dplyr::select("GEOID", "access", "is_desert") |>
        dplyr::rename(
          baseline_access = "access",
          baseline_is_desert = "is_desert"
        ),
      by = "GEOID"
    )
  tibble::tibble(
    baseline_id = baseline_id,
    pearson_r = stats::cor(joined$access, joined$baseline_access),
    spearman_rho = stats::cor(joined$access, joined$baseline_access,
                              method = "spearman"),
    cohen_kappa = cohen_kappa(joined$is_desert,
                              joined$baseline_is_desert),
    n_reclassified = sum(joined$is_desert != joined$baseline_is_desert),
    n_desert_to_non_desert = sum(
      joined$baseline_is_desert & !joined$is_desert
    ),
    n_non_desert_to_desert = sum(
      !joined$baseline_is_desert & joined$is_desert
    ),
    mean_access_difference = mean(joined$access - joined$baseline_access),
    max_absolute_access_difference = max(abs(
      joined$access - joined$baseline_access
    ))
  )
}

primary_comparison <- lapply(names(scenario_results), function(scenario_id) {
  dplyr::bind_cols(
    tibble::tibble(scenario_id = scenario_id),
    compare_vectors(
      scenario_results[[scenario_id]], baseline_stepped,
      "uniform_stepped_15_primary"
    )
  )
}) |>
  dplyr::bind_rows() |>
  dplyr::arrange(.data$scenario_id)

family_comparison <- lapply(names(scenario_results), function(scenario_id) {
  candidate <- scenario_results[[scenario_id]]
  decay_type <- candidate$decay_type[[1L]]
  family_baseline_id <- paste0("uniform_", decay_type, "_15")
  dplyr::bind_cols(
    tibble::tibble(scenario_id = scenario_id, decay_type = decay_type),
    compare_vectors(candidate, scenario_results[[family_baseline_id]],
                    family_baseline_id)
  )
}) |>
  dplyr::bind_rows() |>
  dplyr::arrange(.data$scenario_id)

urban_rural_reclassification <- lapply(names(scenario_results), function(id) {
  candidate <- scenario_results[[id]]
  decay_type <- candidate$decay_type[[1L]]
  baseline_id <- paste0("uniform_", decay_type, "_15")
  candidate |>
    dplyr::select("GEOID", "urban_rural", "access", "is_desert") |>
    dplyr::inner_join(
      scenario_results[[baseline_id]] |>
        dplyr::select("GEOID", "access", "is_desert") |>
        dplyr::rename(
          baseline_access = "access",
          baseline_is_desert = "is_desert"
        ),
      by = "GEOID"
    ) |>
    dplyr::group_by(.data$urban_rural) |>
    dplyr::summarise(
      scenario_id = id,
      baseline_id = baseline_id,
      n_tracts = dplyr::n(),
      baseline_desert_tracts = sum(.data$baseline_is_desert),
      scenario_desert_tracts = sum(.data$is_desert),
      n_reclassified = sum(.data$is_desert != .data$baseline_is_desert),
      n_desert_to_non_desert = sum(
        .data$baseline_is_desert & !.data$is_desert
      ),
      n_non_desert_to_desert = sum(
        !.data$baseline_is_desert & .data$is_desert
      ),
      mean_access_difference = mean(.data$access - .data$baseline_access),
      .groups = "drop"
    )
}) |>
  dplyr::bind_rows() |>
  dplyr::select("scenario_id", "baseline_id", dplyr::everything()) |>
  dplyr::arrange(.data$scenario_id, .data$urban_rural)

variable_map <- sensitivity |>
  dplyr::filter(.data$catchment_rule == "variable_urban15_rural45") |>
  dplyr::select(
    "scenario_id", "GEOID", "decay_type", "urban_rural",
    "origin_cutoff_minutes", "access", "is_desert", "total_under5E"
  ) |>
  dplyr::left_join(
    sensitivity |>
      dplyr::filter(
        .data$catchment_rule == "uniform",
        .data$uniform_cutoff_minutes == 15
      ) |>
      dplyr::select(
        "GEOID", "decay_type", "access", "is_desert"
      ) |>
      dplyr::rename(
        baseline_uniform15_access = "access",
        baseline_uniform15_is_desert = "is_desert"
      ),
    by = c("GEOID", "decay_type")
  ) |>
  dplyr::mutate(
    access_difference = .data$access - .data$baseline_uniform15_access,
    reclassification = dplyr::case_when(
      .data$baseline_uniform15_is_desert & !.data$is_desert ~
        "desert_to_non_desert",
      !.data$baseline_uniform15_is_desert & .data$is_desert ~
        "non_desert_to_desert",
      TRUE ~ "unchanged"
    )
  ) |>
  dplyr::arrange(.data$scenario_id, .data$GEOID)

# No-provider counts must be nonincreasing as a uniform catchment expands.
for (decay_name in DECAYS) {
  ordered <- summary_table |>
    dplyr::filter(
      .data$catchment_rule == "uniform", .data$decay_type == decay_name
    ) |>
    dplyr::arrange(.data$uniform_cutoff_minutes)
  no_provider_pass <- all(diff(ordered$no_provider_tracts_all) <= 0)
  add_qa(
    paste0("no_provider_monotonic_", decay_name), "nonincreasing",
    paste(ordered$no_provider_tracts_all, collapse = "/"),
    no_provider_pass,
    "Mathematically required because larger uniform cutoffs contain all smaller-cutoff pairs."
  )
  desert_observed <- all(diff(ordered$desert_tracts_nonzero_demand) <= 0)
  add_qa(
    paste0("desert_direction_observed_", decay_name),
    "reported; not imposed", paste(ordered$desert_tracts_nonzero_demand,
                                    collapse = "/"),
    TRUE,
    paste0(
      "Observed nonincreasing=", desert_observed,
      ". FCA tract scores/desert status are not mathematically monotone because ",
      "larger catchments add both opportunities and competing demand."
    )
  )
}

variable_rural <- urban_rural_reclassification |>
  dplyr::filter(
    grepl("^variable_", .data$scenario_id), .data$urban_rural == "Rural"
  )
for (row_index in seq_len(nrow(variable_rural))) {
  row <- variable_rural[row_index, ]
  add_qa(
    paste0("variable_rural_direction_", gsub(
      "variable_|_u15_r45", "", row$scenario_id
    )),
    "reported; not imposed",
    paste0(
      "baseline=", row$baseline_desert_tracts,
      ";variable=", row$scenario_desert_tracts,
      ";to_non_desert=", row$n_desert_to_non_desert,
      ";to_desert=", row$n_non_desert_to_desert
    ),
    TRUE,
    paste0(
      "The rural-45 rule expands reach relative to rural-15, but FCA ",
      "competition means tract-level desert improvement is empirical, not guaranteed."
    )
  )
}

add_qa("full_scenario_tract_schema", expected_rows, nrow(sensitivity),
       nrow(sensitivity) == expected_rows &&
         !anyDuplicated(sensitivity[c("scenario_id", "GEOID")]),
       "24 scenarios x 1,436 tracts; unique composite key.")
add_qa("no_na_inf_negative_access", "0", sum(
  is.na(sensitivity$access) | !is.finite(sensitivity$access) |
    sensitivity$access < 0
), all(!is.na(sensitivity$access) & is.finite(sensitivity$access) &
         sensitivity$access >= 0),
"Every scenario score is finite and nonnegative.")
add_qa("zero_demand_reporting_denominator", "1409 nonzero-demand tracts",
       sum(!tracts$is_zero_demand), sum(!tracts$is_zero_demand) == 1409L,
       "Summary reports all-tract and nonzero-demand denominators separately.")

pii_pattern <- paste(
  c("address", "street", "phone", "email", "contact", "director",
    "licensee", "owner", "first_name", "last_name"),
  collapse = "|"
)
pii_columns <- names(sensitivity)[grepl(pii_pattern, names(sensitivity),
                                       ignore.case = TRUE)]
add_qa("pii_column_scan", "0", length(pii_columns),
       length(pii_columns) == 0L,
       "Sensitivity output contains tract IDs and aggregates only.")

routing_prefilter <- readr::read_csv(
  p01_path("outputs", "tables", "01_routing_qa_prefilter.csv"),
  show_col_types = FALSE
)
prefilter_lookup <- stats::setNames(
  routing_prefilter$value, routing_prefilter$check
)
prefilter_proof <- tibble::tibble(
  check = c(
    "maximum_sensitivity_cutoff_minutes",
    "outer_annulus_pairs_le_60_minutes",
    "outer_annulus_minimum_minutes",
    "proof_status"
  ),
  value = c(
    max(CUTOFFS),
    prefilter_lookup[["outer_annulus_pairs_le_60_minutes"]],
    prefilter_lookup[["outer_annulus_minimum_minutes"]],
    prefilter_lookup[["proof_status"]]
  ),
  note = c(
    "Largest Step 2.5 cutoff.",
    "All >165-km pairs were routed in Step 1.4; none was <=60 minutes.",
    "Minimum routed time among all pairs beyond the 165-km prefilter.",
    "Step 1.4 prefilter proof status copied for the sensitivity audit."
  )
)
prefilter_pass <- identical(
  as.character(prefilter_lookup[["outer_annulus_pairs_le_60_minutes"]]), "0"
) && identical(as.character(prefilter_lookup[["proof_status"]]), "pass")
stop_unless(prefilter_pass, "Step 1.4 does not prove complete 60-minute coverage.")
add_qa("od_prefilter_complete_through_60", "pass", prefilter_pass,
       prefilter_pass,
       "Step 1.4 routed the full outer annulus and found zero pairs <=60 minutes.")

all_qa <- dplyr::bind_rows(qa_rows, scenario_qa |>
  dplyr::transmute(
    check_id = paste0("scenario_zero_denominator_", .data$scenario_id),
    expected = "reported",
    observed = paste0(
      .data$n_zero_denominator_providers_excluded, " providers; ",
      .data$n_zero_denominator_pairs_excluded, " pairs"
    ),
    passed = TRUE,
    note = paste0(
      .data$decay_description,
      ". Undefined zero-demand provider ratios are excluded before package call."
    )
  ))
stop_unless(all(all_qa$passed), "One or more mandatory QA checks failed.")

# Write, then immediately read back and require bit-identical content before
# fingerprinting -- proof the serialized artifact matches the in-memory result.
atomic_save_rds(sensitivity, OUTPUT_PATH)
roundtrip <- readRDS(OUTPUT_PATH)
stop_unless(identical(sensitivity, roundtrip),
            "RDS serialization roundtrip changed the output.")
output_sha256 <- digest::digest(
  file = OUTPUT_PATH, algo = "sha256", serialize = FALSE
)
all_qa <- dplyr::bind_rows(
  all_qa,
  tibble::tibble(
    check_id = "rds_roundtrip_and_sha256",
    expected = "identical",
    observed = output_sha256,
    passed = TRUE,
    note = "In-memory object and immediate read-back are identical."
  )
)

atomic_write_csv(summary_table, SUMMARY_PATH)
atomic_write_csv(primary_comparison, PRIMARY_COMPARISON_PATH)
atomic_write_csv(family_comparison, FAMILY_COMPARISON_PATH)
atomic_write_csv(urban_rural_reclassification, RECLASSIFICATION_PATH)
atomic_write_csv(variable_map, VARIABLE_MAP_PATH)
atomic_write_csv(all_qa, QA_PATH)
atomic_write_csv(prefilter_proof, PREFILTER_PATH)

message("Step 2.5 complete: ", nrow(sensitivity), " scenario-tract rows.")
message("Scenarios: ", dplyr::n_distinct(sensitivity$scenario_id),
        "; accessibility package version: ", package_version, ".")
message("Output SHA-256: ", output_sha256)
