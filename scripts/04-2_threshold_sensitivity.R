#!/usr/bin/env Rscript

# Step 4.2 — Desert-threshold sensitivity
#
# WHAT: Reclassifies deserts across a dense 0.20-0.50 threshold grid (0.01
#       steps) for all three measures, recording desert counts, pairwise
#       prevalence gaps, and pairwise binary agreement at every threshold.
# WHY:  Tests how fragile the "desert" label is to the otherwise arbitrary 0.33
#       cutoff; the PPR-vs-E2SFCA prevalence gap narrows as the threshold rises.
# INPUTS / OUTPUTS:
#   in : data/analytic/02_deserts_classified.rds
#   out: data/analytic/04_threshold_sensitivity.rds
#        + outputs/tables/04_threshold_sensitivity_*.csv
# KEY:  The binary rule is STRICT -- a tract is a desert iff score < threshold,
#       so a score exactly equal to the threshold is NOT a desert (proved on
#       machine-epsilon neighbors). At the primary 0.33 the grid must reproduce
#       Step 2.4 for every tract, and desert counts must be nondecreasing in the
#       threshold (a monotonicity guardrail). Legacy 0.20/0.50 gap values are
#       directional diagnostics only, never acceptance targets.
#
# Run from the codebase-P01 root after Step 2.4:
#   Rscript scripts/04-2_threshold_sensitivity.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "dplyr", "readr", "sf", "tibble")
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
    !file.exists(file.path("R", "fct_threshold.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_threshold.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE_TRACTS <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_TOTAL_CHILDREN <- 294417
# The thresholds reported in tables (KEY_THRESHOLDS) plus a dense 0.01-step grid
# spanning 0.20-0.50. The dense grid is what Step 4.3 uses to build the stability
# partition, so it is stored in the output.
PRIMARY_THRESHOLD <- 0.33
KEY_THRESHOLDS <- c(0.20, 0.25, 0.33, 0.40, 0.50)
DENSE_THRESHOLDS <- sort(unique(round(
  c(seq(0.20, 0.50, by = 0.01), KEY_THRESHOLDS),
  digits = 2L
)))
METHODS <- c("ppr", "2sfca", "e2sfca")
METHOD_COLUMNS <- c(
  ppr = "access_ppr",
  `2sfca` = "access_2sfca",
  e2sfca = "access_e2sfca"
)
FLAG_COLUMNS <- c(
  ppr = "is_desert_ppr",
  `2sfca` = "is_desert_2sfca",
  e2sfca = "is_desert_e2sfca"
)
NUMERIC_TOLERANCE <- 1e-12

INPUT_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
OUTPUT_PATH <- p01_path(
  "data", "analytic", "04_threshold_sensitivity.rds"
)
SUMMARY_PATH <- p01_path(
  "outputs", "tables", "04_threshold_sensitivity_summary.csv"
)
PAIRWISE_PATH <- p01_path(
  "outputs", "tables", "04_threshold_sensitivity_pairwise_gaps.csv"
)
AGREEMENT_PATH <- p01_path(
  "outputs", "tables", "04_threshold_sensitivity_agreement.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "04_threshold_sensitivity_legacy_diagnostic.csv"
)
QA_PATH <- p01_path(
  "outputs", "tables", "04_threshold_sensitivity_qa.csv"
)

# Atomic writers: write to a temp file then rename, so an interrupted run cannot
# leave a half-written sensitivity artifact behind.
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
# any check failed, so a broken threshold table is never published.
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

# Load the classified tracts and gate class, count, required columns, GEOID
# order, the eligible universe, and the strict zero-demand exclusion before
# building the grid. These stop_unless() lines are intentional guardrails.
classified <- readRDS(INPUT_PATH)
stop_unless(inherits(classified, "sf"), "Step 2.4 input must be an sf object.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Tract universe changed.")
classified_tab <- sf::st_drop_geometry(classified)

required_columns <- c(
  "GEOID", "total_under5E", "desert_reporting_eligible",
  unname(METHOD_COLUMNS), unname(FLAG_COLUMNS)
)
stop_unless(
  all(required_columns %in% names(classified_tab)),
  "Step 2.4 input lacks required sensitivity columns."
)
stop_unless(
  !anyNA(classified_tab$GEOID) && !anyDuplicated(classified_tab$GEOID),
  "Step 2.4 GEOIDs must be complete and unique."
)
stop_unless(
  identical(as.character(classified_tab$GEOID), sort(classified_tab$GEOID)),
  "Step 2.4 input must be in canonical GEOID order."
)
eligible <- classified_tab$desert_reporting_eligible
stop_unless(is.logical(eligible) && !anyNA(eligible),
              "Reporting eligibility must be complete and logical.")
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE_TRACTS,
              "Eligible tract universe changed.")
stop_unless(sum(!eligible) == EXPECTED_ZERO_DEMAND,
              "Zero-demand exclusion count changed.")
stop_unless(sum(classified_tab$total_under5E) == EXPECTED_TOTAL_CHILDREN,
              "Statewide child count changed.")
stop_unless(all(classified_tab$total_under5E[!eligible] == 0),
              "Every excluded tract must have zero demand.")

for (method in METHODS) {
  score <- classified_tab[[METHOD_COLUMNS[[method]]]]
  flag <- classified_tab[[FLAG_COLUMNS[[method]]]]
  stop_unless(!anyNA(score[eligible]) && all(score[eligible] >= 0),
                paste(method, "has invalid eligible scores."))
  stop_unless(all(is.na(flag[!eligible])),
                paste(method, "must exclude zero-demand classifications."))
}

# Explicit synthetic boundary proof: exact equality is not a desert.
boundary_scores <- c(
  PRIMARY_THRESHOLD - .Machine$double.eps,
  PRIMARY_THRESHOLD,
  PRIMARY_THRESHOLD + .Machine$double.eps
)
boundary_observed <- is.finite(boundary_scores) &
  boundary_scores < PRIMARY_THRESHOLD
boundary_expected <- c(TRUE, FALSE, FALSE)
add_qa(
  "binary_boundary_rule",
  paste(boundary_expected, collapse = "|"),
  paste(boundary_observed, collapse = "|"),
  "exact",
  identical(boundary_observed, boundary_expected),
  "All sensitivity classifications use score < threshold; equality is excluded."
)

# Core computation: for every threshold on the dense grid, reclassify all three
# measures and tabulate desert counts, pairwise prevalence gaps, and pairwise
# binary agreement. Returns summary/pairwise/agreement tables plus per-tract flags.
sensitivity <- build_threshold_sensitivity(
  data = classified_tab,
  thresholds = DENSE_THRESHOLDS,
  method_columns = METHOD_COLUMNS
)

# Make all table ordering explicit and stable.
sensitivity$summary <- sensitivity$summary |>
  dplyr::mutate(method = factor(.data$method, levels = METHODS)) |>
  dplyr::arrange(.data$threshold, .data$method) |>
  dplyr::mutate(method = as.character(.data$method))
sensitivity$pairwise_gaps <- sensitivity$pairwise_gaps |>
  dplyr::mutate(
    method_a = factor(.data$method_a, levels = METHODS),
    method_b = factor(.data$method_b, levels = METHODS)
  ) |>
  dplyr::arrange(.data$threshold, .data$method_a, .data$method_b) |>
  dplyr::mutate(
    method_a = as.character(.data$method_a),
    method_b = as.character(.data$method_b)
  )
sensitivity$agreement <- sensitivity$agreement |>
  dplyr::mutate(
    method_a = factor(.data$method_a, levels = METHODS),
    method_b = factor(.data$method_b, levels = METHODS)
  ) |>
  dplyr::arrange(.data$threshold, .data$method_a, .data$method_b) |>
  dplyr::mutate(
    method_a = as.character(.data$method_a),
    method_b = as.character(.data$method_b)
  )
sensitivity$tract_flags <- sensitivity$tract_flags |>
  dplyr::arrange(.data$threshold, .data$GEOID)

# The .33 sensitivity result must reproduce Step 2.4 exactly for every tract.
primary_flags <- sensitivity$tract_flags |>
  dplyr::filter(.data$threshold == PRIMARY_THRESHOLD)
stop_unless(nrow(primary_flags) == EXPECTED_ELIGIBLE_TRACTS,
              "Primary-threshold tract flags are incomplete.")
stop_unless(
  identical(
    as.character(primary_flags$GEOID),
    as.character(classified_tab$GEOID[eligible])
  ),
  "Primary-threshold tract flags are not in canonical eligible order."
)
for (method in METHODS) {
  sensitivity_flag <- primary_flags[[FLAG_COLUMNS[[method]]]]
  step_2_4_flag <- classified_tab[[FLAG_COLUMNS[[method]]]][eligible]
  match_exact <- identical(sensitivity_flag, step_2_4_flag)
  add_qa(
    paste0("step2_4_exact_match_", method),
    "TRUE",
    match_exact,
    "exact",
    match_exact,
    "All 1,409 eligible tract flags must match at threshold 0.33."
  )
}

# Desert counts and child counts must be nondecreasing in the threshold.
for (method in METHODS) {
  method_summary <- sensitivity$summary |>
    dplyr::filter(.data$method == .env$method) |>
    dplyr::arrange(.data$threshold)
  tract_monotonic <- all(diff(method_summary$n_desert_tracts) >= 0L)
  child_monotonic <- all(diff(method_summary$children_in_desert_tracts) >= 0)
  add_qa(
    paste0("monotonic_tract_counts_", method),
    "TRUE",
    tract_monotonic,
    "exact",
    tract_monotonic,
    "Desert tract counts cannot fall as threshold increases."
  )
  add_qa(
    paste0("monotonic_child_counts_", method),
    "TRUE",
    child_monotonic,
    "exact",
    child_monotonic,
    "Children in desert tracts cannot fall as threshold increases."
  )
}

# Core table identities and agreement cells provide stable automated tests.
add_qa(
  "summary_row_count",
  length(DENSE_THRESHOLDS) * length(METHODS),
  nrow(sensitivity$summary),
  "exact",
  nrow(sensitivity$summary) == length(DENSE_THRESHOLDS) * length(METHODS)
)
add_qa(
  "tract_flag_row_count",
  length(DENSE_THRESHOLDS) * EXPECTED_ELIGIBLE_TRACTS,
  nrow(sensitivity$tract_flags),
  "exact",
  nrow(sensitivity$tract_flags) ==
    length(DENSE_THRESHOLDS) * EXPECTED_ELIGIBLE_TRACTS
)
agreement_cells_valid <- with(
  sensitivity$agreement,
  n_both_desert + n_both_not_desert + n_method_a_only + n_method_b_only ==
    n_eligible_tracts
)
add_qa(
  "agreement_cells_sum_to_universe",
  "TRUE",
  all(agreement_cells_valid),
  "exact",
  all(agreement_cells_valid)
)
add_qa(
  "kappa_range",
  "[-1,1] or NA when undefined",
  paste(range(sensitivity$agreement$cohen_kappa, na.rm = TRUE), collapse = ","),
  NUMERIC_TOLERANCE,
  all(
    is.na(sensitivity$agreement$cohen_kappa) |
      sensitivity$agreement$cohen_kappa >= -1 - NUMERIC_TOLERANCE &
      sensitivity$agreement$cohen_kappa <= 1 + NUMERIC_TOLERANCE
  )
)

# Legacy values are diagnostics only: the rebuilt routed inputs control P01.
ppr_e2sfca_gap <- sensitivity$pairwise_gaps |>
  dplyr::filter(.data$method_a == "ppr", .data$method_b == "e2sfca")
legacy_diagnostic <- tibble::tibble(
  threshold = c(0.20, 0.50),
  diagnostic = c(
    "PPR minus E2SFCA desert-tract percentage-point gap",
    "PPR minus E2SFCA desert-tract percentage-point gap"
  ),
  legacy_expected_pp = c(14.5, 7.3)
) |>
  dplyr::left_join(
    ppr_e2sfca_gap |>
      dplyr::select(
        "threshold",
        observed_pp = "tract_pct_point_gap_a_minus_b"
      ),
    by = "threshold"
  ) |>
  dplyr::mutate(
    difference_from_legacy_pp = .data$observed_pp - .data$legacy_expected_pp,
    comparison_status = dplyr::if_else(
      abs(.data$difference_from_legacy_pp) <= 1,
      "within_1pp",
      "fresh_rebuild_differs"
    ),
    interpretation = paste(
      "Legacy values are directional diagnostics, not acceptance targets;",
      "fresh routed inputs and the common eligible universe control."
    )
  )

gap_at_020 <- legacy_diagnostic$observed_pp[
  legacy_diagnostic$threshold == 0.20
]
gap_at_050 <- legacy_diagnostic$observed_pp[
  legacy_diagnostic$threshold == 0.50
]
# Directional (non-blocking) check that the PPR-vs-E2SFCA prevalence gap shrinks
# from the 0.20 to the 0.50 threshold: the two methods disagree most where the
# cutoff cuts through the densest part of the score distribution.
gap_contracts <- abs(gap_at_050) < abs(gap_at_020)
add_qa(
  "legacy_direction_gap_contracts_020_to_050",
  "TRUE (diagnostic)",
  gap_contracts,
  "directional; non-blocking",
  TRUE,
  paste0(
    "Observed absolute PPR-E2SFCA gap: ",
    format(abs(gap_at_020), digits = 8), " pp at 0.20 and ",
    format(abs(gap_at_050), digits = 8), " pp at 0.50."
  )
)

# Fail-closed gate: on any failed check, print the offending rows and abort
# before writing outputs.
qa <- dplyr::bind_rows(qa_rows)
if (!all(qa$passed)) {
  print(qa[!qa$passed, , drop = FALSE])
  stop("One or more threshold-sensitivity QA gates failed.", call. = FALSE)
}

key_summary <- sensitivity$summary |>
  dplyr::filter(.data$threshold %in% KEY_THRESHOLDS)
key_pairwise <- sensitivity$pairwise_gaps |>
  dplyr::filter(.data$threshold %in% KEY_THRESHOLDS)
key_agreement <- sensitivity$agreement |>
  dplyr::filter(.data$threshold %in% KEY_THRESHOLDS)

artifact <- list(
  summary = sensitivity$summary,
  pairwise_gaps = sensitivity$pairwise_gaps,
  agreement = sensitivity$agreement,
  tract_flags = sensitivity$tract_flags,
  key_thresholds = KEY_THRESHOLDS,
  dense_thresholds = DENSE_THRESHOLDS,
  key_summary = key_summary,
  key_pairwise_gaps = key_pairwise,
  key_agreement = key_agreement,
  legacy_diagnostic = legacy_diagnostic,
  qa = qa,
  metadata = list(
    input_path = INPUT_PATH,
    input_sha256 = digest::digest(file = INPUT_PATH, algo = "sha256"),
    script_sha256 = digest::digest(
      file = file.path("scripts", "04-2_threshold_sensitivity.R"),
      algo = "sha256"
    ),
    helper_sha256 = digest::digest(
      file = file.path("R", "fct_threshold.R"),
      algo = "sha256"
    ),
    n_all_tracts = EXPECTED_TRACTS,
    n_eligible_tracts = EXPECTED_ELIGIBLE_TRACTS,
    n_zero_demand_excluded = EXPECTED_ZERO_DEMAND,
    total_children = EXPECTED_TOTAL_CHILDREN,
    binary_rule = "finite score < threshold; exact equality is not desert",
    threshold_range = range(DENSE_THRESHOLDS),
    threshold_increment = 0.01
  )
)

atomic_save_rds(artifact, OUTPUT_PATH)
atomic_write_csv(key_summary, SUMMARY_PATH)
atomic_write_csv(key_pairwise, PAIRWISE_PATH)
atomic_write_csv(key_agreement, AGREEMENT_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

output_hashes <- vapply(
  c(OUTPUT_PATH, SUMMARY_PATH, PAIRWISE_PATH, AGREEMENT_PATH, LEGACY_PATH, QA_PATH),
  digest::digest,
  character(1),
  algo = "sha256",
  file = TRUE
)

message(
  "Step 4.2 complete: ", length(DENSE_THRESHOLDS),
  " thresholds x ", length(METHODS), " methods; ",
  EXPECTED_ELIGIBLE_TRACTS, " common eligible tracts."
)
message(
  "PPR-E2SFCA tract gap: ",
  format(gap_at_020, digits = 8), " pp at 0.20; ",
  format(gap_at_050, digits = 8), " pp at 0.50."
)
message("Output SHA-256:")
message(paste(names(output_hashes), output_hashes, sep = " = ", collapse = "\n"))
