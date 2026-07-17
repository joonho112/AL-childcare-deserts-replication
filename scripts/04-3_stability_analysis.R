#!/usr/bin/env Rscript

# Step 4.3 — E2SFCA threshold-stability partition
#
# WHAT: Classifies every eligible tract's E2SFCA desert status over the
#       prespecified 0.20-0.50 threshold range into always-desert,
#       threshold-sensitive, or never-desert, and summarizes the partition
#       overall, by urban/rural, by county, and across all three methods.
# WHY:  This 519 / 370 / 520 partition is the study's central policy display --
#       it separates unambiguous deserts from cutoff-dependent ones so that
#       investment can be prioritized where the label is not an artifact.
# INPUTS / OUTPUTS:
#   in : data/analytic/02_deserts_classified.rds, 04_threshold_sensitivity.rds
#   out: data/analytic/04_stability.rds + outputs/tables/04_stability_*.csv
# KEY:  The strict score < threshold rule means a score of exactly 0.20 is
#       threshold-sensitive and exactly 0.50 is never-desert. always-desert =
#       E2SFCA < 0.20 (a desert even at the strictest cutoff); never-desert =
#       E2SFCA >= 0.50. The continuous-interval classification is independently
#       reconciled against all 31 Step 4.2 grid flags and against Step 2.4 at
#       0.33. Legacy plan targets (598 tracts / 120,775 children) are historical
#       diagnostics only, never acceptance targets.
#
# Run from the codebase-P01 root after Step 4.2:
#   Rscript scripts/04-3_stability_analysis.R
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
    !file.exists(file.path("R", "fct_stability.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_stability.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE_TRACTS <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_TOTAL_CHILDREN <- 294417
LOW_THRESHOLD <- 0.20
PRIMARY_THRESHOLD <- 0.33
HIGH_THRESHOLD <- 0.50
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

CLASSIFIED_PATH <- p01_path(
  "data", "analytic", "02_deserts_classified.rds"
)
SENSITIVITY_PATH <- p01_path(
  "data", "analytic", "04_threshold_sensitivity.rds"
)
OUTPUT_PATH <- p01_path(
  "data", "analytic", "04_stability.rds"
)
SUMMARY_PATH <- p01_path(
  "outputs", "tables", "04_stability_summary.csv"
)
URBAN_RURAL_PATH <- p01_path(
  "outputs", "tables", "04_stability_urban_rural.csv"
)
COUNTY_PATH <- p01_path(
  "outputs", "tables", "04_stability_county.csv"
)
TRACT_PATH <- p01_path(
  "outputs", "tables", "04_stability_tracts.csv"
)
METHOD_PATH <- p01_path(
  "outputs", "tables", "04_stability_method_comparison.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "04_stability_legacy_diagnostic.csv"
)
QA_PATH <- p01_path(
  "outputs", "tables", "04_stability_qa.csv"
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

# Shared summarizer: counts tracts and children in each stability class within
# any grouping (overall, urban/rural, or county) and adds the within-group tract
# and child percentages, so every grouped table is built the same way.
summarise_stability <- function(data, grouping_columns = character()) {
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grouping_columns)),
                    .data$stability_class, .drop = FALSE) |>
    dplyr::summarise(
      n_tracts = dplyr::n(),
      children = sum(.data$total_under5E),
      mean_access_e2sfca = mean(.data$access_e2sfca),
      median_access_e2sfca = stats::median(.data$access_e2sfca),
      .groups = "drop"
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grouping_columns))) |>
    dplyr::mutate(
      total_tracts = sum(.data$n_tracts),
      total_children = sum(.data$children),
      tract_pct = 100 * .data$n_tracts / .data$total_tracts,
      child_pct = 100 * .data$children / .data$total_children
    ) |>
    dplyr::ungroup()
}

# Load the Step 2.4 classification and the Step 4.2 grid, then gate class, count,
# CRS, universe sizes, and that the grid spans exactly 0.20-0.50. These
# stop_unless() lines are intentional guardrails tying this step to its inputs.
classified <- readRDS(CLASSIFIED_PATH)
sensitivity <- readRDS(SENSITIVITY_PATH)

stop_unless(inherits(classified, "sf"),
              "Step 2.4 classified input must be an sf object.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Tract universe changed.")
stop_unless(sf::st_crs(classified)$epsg == 26930L,
              "Classified tract CRS must be EPSG:26930.")
stop_unless(is.list(sensitivity),
              "Step 4.2 threshold-sensitivity input must be a list.")
stop_unless(all(c("summary", "tract_flags", "dense_thresholds", "metadata") %in%
                  names(sensitivity)),
              "Step 4.2 input lacks required components.")

classified_tab <- sf::st_drop_geometry(classified)
required_columns <- c(
  "GEOID", "county_fips", "county_name", "total_under5E",
  "desert_reporting_eligible", "urban_rural", unname(METHOD_COLUMNS),
  unname(FLAG_COLUMNS)
)
stop_unless(all(required_columns %in% names(classified_tab)),
              "Step 2.4 input lacks required stability fields.")
stop_unless(!anyNA(classified_tab$GEOID) &&
              !anyDuplicated(classified_tab$GEOID),
              "GEOIDs must be complete and unique.")
stop_unless(identical(as.character(classified_tab$GEOID),
                      sort(as.character(classified_tab$GEOID))),
              "Step 2.4 input must be in canonical GEOID order.")

eligible <- classified_tab$desert_reporting_eligible
stop_unless(is.logical(eligible) && !anyNA(eligible),
              "Eligibility must be complete and logical.")
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE_TRACTS,
              "Eligible reporting universe changed.")
stop_unless(sum(!eligible) == EXPECTED_ZERO_DEMAND,
              "Zero-demand exclusion count changed.")
stop_unless(sum(classified_tab$total_under5E) == EXPECTED_TOTAL_CHILDREN,
              "Statewide under-5 total changed.")
stop_unless(all(classified_tab$total_under5E[!eligible] == 0),
              "Every excluded tract must have zero demand.")

dense_thresholds <- as.numeric(sensitivity$dense_thresholds)
stop_unless(
  identical(dense_thresholds, sort(unique(dense_thresholds))),
  "Step 4.2 dense thresholds must be unique and sorted."
)
stop_unless(
  min(dense_thresholds) == LOW_THRESHOLD &&
    max(dense_thresholds) == HIGH_THRESHOLD,
  "Step 4.2 threshold range must be exactly 0.20--0.50."
)

# A synthetic proof fixes all strict-inequality boundary behavior.
boundary_scores <- c(
  LOW_THRESHOLD - .Machine$double.eps,
  LOW_THRESHOLD,
  PRIMARY_THRESHOLD,
  HIGH_THRESHOLD - .Machine$double.eps,
  HIGH_THRESHOLD
)
boundary_observed <- as.character(classify_threshold_stability(
  boundary_scores,
  low = LOW_THRESHOLD,
  high = HIGH_THRESHOLD
))
boundary_expected <- c(
  "always_desert", "threshold_sensitive", "threshold_sensitive",
  "threshold_sensitive", "never_desert"
)
add_qa(
  "continuous_boundary_rule",
  paste(boundary_expected, collapse = "|"),
  paste(boundary_observed, collapse = "|"),
  "exact",
  identical(boundary_observed, boundary_expected),
  paste(
    "Rule is score < threshold: score==0.20 is sensitive and",
    "score==0.50 is never desert."
  )
)

e2_score <- as.numeric(classified_tab$access_e2sfca)
stop_unless(!anyNA(e2_score[eligible]) && all(e2_score[eligible] >= 0),
              "Eligible E2SFCA scores must be nonmissing and nonnegative.")
# Assign each tract its stability class straight from the continuous E2SFCA score:
# always-desert (score < 0.20, desert even at the strictest cutoff),
# threshold-sensitive (0.20 <= score < 0.50), never-desert (score >= 0.50).
stability_class <- classify_threshold_stability(
  e2_score,
  eligible = eligible,
  low = LOW_THRESHOLD,
  high = HIGH_THRESHOLD
)
# Also record, per eligible tract, the first grid threshold at which it flips to
# desert -- a compact pointer to exactly where on the 0.20-0.50 grid it switches.
next_grid_threshold <- rep(NA_real_, EXPECTED_TRACTS)
next_grid_threshold[eligible] <- first_grid_desert_threshold(
  e2_score[eligible], dense_thresholds
)

primary <- classified |>
  dplyr::select(
    "GEOID", "county_fips", "county_name", "total_under5E",
    "desert_reporting_eligible", "urban_rural", "access_e2sfca", "geometry"
  ) |>
  dplyr::mutate(
    stability_class = stability_class,
    low_threshold = LOW_THRESHOLD,
    primary_threshold = PRIMARY_THRESHOLD,
    high_threshold = HIGH_THRESHOLD,
    desert_at_primary = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$access_e2sfca < PRIMARY_THRESHOLD,
      NA
    ),
    continuous_switch_point = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$access_e2sfca,
      NA_real_
    ),
    next_grid_desert_threshold = next_grid_threshold,
    signed_margin_to_0_33 = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$access_e2sfca - PRIMARY_THRESHOLD,
      NA_real_
    ),
    absolute_margin_to_0_33 = abs(.data$signed_margin_to_0_33)
  )
primary_eligible <- primary |>
  dplyr::filter(.data$desert_reporting_eligible)
primary_tab <- sf::st_drop_geometry(primary_eligible)

# Derive the same classification independently from all Step 4.2 grid flags.
e2_grid <- sensitivity$tract_flags |>
  dplyr::select("GEOID", "threshold", "is_desert_e2sfca") |>
  dplyr::arrange(.data$GEOID, .data$threshold) |>
  dplyr::group_by(.data$GEOID) |>
  dplyr::summarise(
    n_grid_thresholds = dplyr::n(),
    n_grid_desert = sum(.data$is_desert_e2sfca),
    grid_always = all(.data$is_desert_e2sfca),
    grid_never = !any(.data$is_desert_e2sfca),
    grid_class = dplyr::case_when(
      .data$grid_always ~ "always_desert",
      .data$grid_never ~ "never_desert",
      TRUE ~ "threshold_sensitive"
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(.data$GEOID)
stop_unless(nrow(e2_grid) == EXPECTED_ELIGIBLE_TRACTS,
              "Step 4.2 grid does not cover all eligible tracts.")
stop_unless(all(e2_grid$n_grid_thresholds == length(dense_thresholds)),
              "Step 4.2 grid is incomplete for one or more tracts.")
stop_unless(identical(as.character(e2_grid$GEOID),
                      as.character(primary_tab$GEOID)),
              "Step 4.2 and Step 2.4 eligible GEOID order differs.")
grid_exact_match <- identical(
  e2_grid$grid_class,
  as.character(primary_tab$stability_class)
)
add_qa(
  "continuous_class_matches_dense_grid",
  "TRUE",
  grid_exact_match,
  "exact",
  grid_exact_match,
  paste(
    "Continuous interval classification must equal all/none/mixed status",
    "across all 31 Step 4.2 thresholds."
  )
)

# Reconcile endpoint and primary counts exactly to Step 4.2 and Step 2.4.
for (threshold in c(LOW_THRESHOLD, PRIMARY_THRESHOLD, HIGH_THRESHOLD)) {
  step_4_2_count <- sensitivity$summary |>
    dplyr::filter(
      .data$method == "e2sfca",
      .data$threshold == .env$threshold
    ) |>
    dplyr::pull(.data$n_desert_tracts)
  direct_count <- sum(e2_score[eligible] < threshold)
  exact_match <- length(step_4_2_count) == 1L &&
    identical(as.integer(step_4_2_count), as.integer(direct_count))
  add_qa(
    paste0("step4_2_e2sfca_count_at_", gsub("\\.", "_", threshold)),
    direct_count,
    if (length(step_4_2_count)) step_4_2_count else NA,
    "exact",
    exact_match,
    "Direct score classification must reproduce Step 4.2."
  )
}
primary_exact_match <- identical(
  as.logical(primary_tab$desert_at_primary),
  as.logical(classified_tab$is_desert_e2sfca[eligible])
)
add_qa(
  "step2_4_primary_flags_exact_match",
  "TRUE",
  primary_exact_match,
  "exact",
  primary_exact_match,
  "The 0.33 flags must reproduce Step 2.4 for all 1,409 eligible tracts."
)

summary_table <- summarise_stability(primary_tab) |>
  dplyr::mutate(
    analysis_role = "primary_e2sfca",
    threshold_interval = "[0.20, 0.50]",
    binary_rule = "score < threshold"
  ) |>
  dplyr::select(
    "analysis_role", "stability_class", "n_tracts", "total_tracts",
    "tract_pct", "children", "total_children", "child_pct",
    "mean_access_e2sfca", "median_access_e2sfca",
    "threshold_interval", "binary_rule"
  )

urban_rural_table <- summarise_stability(primary_tab, "urban_rural") |>
  dplyr::mutate(
    urban_rural = as.character(.data$urban_rural),
    analysis_role = "primary_e2sfca"
  ) |>
  dplyr::arrange(.data$urban_rural, .data$stability_class) |>
  dplyr::select(
    "analysis_role", "urban_rural", "stability_class", "n_tracts",
    "total_tracts", "tract_pct", "children", "total_children", "child_pct",
    "mean_access_e2sfca", "median_access_e2sfca"
  )

county_table <- summarise_stability(
  primary_tab,
  c("county_fips", "county_name")
) |>
  dplyr::mutate(
    county_name = as.character(.data$county_name),
    analysis_role = "primary_e2sfca"
  ) |>
  dplyr::arrange(.data$county_fips, .data$stability_class) |>
  dplyr::select(
    "analysis_role", "county_fips", "county_name", "stability_class",
    "n_tracts", "total_tracts", "tract_pct", "children", "total_children",
    "child_pct", "mean_access_e2sfca", "median_access_e2sfca"
  )

# Secondary extension: apply the identical interval definition to all three
# primary access methods. It is clearly separated from the E2SFCA policy target.
method_rows <- lapply(METHODS, function(method) {
  score <- as.numeric(classified_tab[[METHOD_COLUMNS[[method]]]])
  stop_unless(!anyNA(score[eligible]) && all(score[eligible] >= 0),
                paste(method, "has invalid eligible scores."))
  class <- classify_threshold_stability(
    score,
    eligible = eligible,
    low = LOW_THRESHOLD,
    high = HIGH_THRESHOLD
  )
  tibble::tibble(
    method = method,
    stability_class = class[eligible],
    total_under5E = classified_tab$total_under5E[eligible],
    score = score[eligible]
  ) |>
    dplyr::group_by(.data$method, .data$stability_class, .drop = FALSE) |>
    dplyr::summarise(
      n_tracts = dplyr::n(),
      children = sum(.data$total_under5E),
      mean_access_score = mean(.data$score),
      median_access_score = stats::median(.data$score),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      total_tracts = sum(.data$n_tracts),
      total_children = sum(.data$children),
      tract_pct = 100 * .data$n_tracts / .data$total_tracts,
      child_pct = 100 * .data$children / .data$total_children,
      analysis_role = dplyr::if_else(
        .data$method == "e2sfca",
        "primary_e2sfca_reconciliation",
        "secondary_method_comparison"
      )
    )
})
method_table <- dplyr::bind_rows(method_rows) |>
  dplyr::mutate(method = factor(.data$method, levels = METHODS)) |>
  dplyr::arrange(.data$method, .data$stability_class) |>
  dplyr::mutate(method = as.character(.data$method)) |>
  dplyr::select(
    "analysis_role", "method", "stability_class", "n_tracts",
    "total_tracts", "tract_pct", "children", "total_children", "child_pct",
    "mean_access_score", "median_access_score"
  )

# Structural identities: each grouped table must preserve tract and child totals.
add_qa(
  "primary_partition_tracts",
  EXPECTED_ELIGIBLE_TRACTS,
  sum(summary_table$n_tracts),
  "exact",
  sum(summary_table$n_tracts) == EXPECTED_ELIGIBLE_TRACTS
)
add_qa(
  "primary_partition_children",
  EXPECTED_TOTAL_CHILDREN,
  sum(summary_table$children),
  "exact",
  sum(summary_table$children) == EXPECTED_TOTAL_CHILDREN
)
add_qa(
  "urban_rural_partition_tracts",
  EXPECTED_ELIGIBLE_TRACTS,
  sum(urban_rural_table$n_tracts),
  "exact",
  sum(urban_rural_table$n_tracts) == EXPECTED_ELIGIBLE_TRACTS
)
add_qa(
  "urban_rural_partition_children",
  EXPECTED_TOTAL_CHILDREN,
  sum(urban_rural_table$children),
  "exact",
  sum(urban_rural_table$children) == EXPECTED_TOTAL_CHILDREN
)
add_qa(
  "county_partition_tracts",
  EXPECTED_ELIGIBLE_TRACTS,
  sum(county_table$n_tracts),
  "exact",
  sum(county_table$n_tracts) == EXPECTED_ELIGIBLE_TRACTS
)
add_qa(
  "county_partition_children",
  EXPECTED_TOTAL_CHILDREN,
  sum(county_table$children),
  "exact",
  sum(county_table$children) == EXPECTED_TOTAL_CHILDREN
)
method_partitions_valid <- method_table |>
  dplyr::group_by(.data$method) |>
  dplyr::summarise(
    valid = sum(.data$n_tracts) == EXPECTED_ELIGIBLE_TRACTS &&
      sum(.data$children) == EXPECTED_TOTAL_CHILDREN,
    .groups = "drop"
  ) |>
  dplyr::pull(.data$valid) |>
  all()
add_qa(
  "all_method_partitions",
  "TRUE",
  method_partitions_valid,
  "exact",
  method_partitions_valid
)

e2_method_summary <- method_table |>
  dplyr::filter(.data$method == "e2sfca") |>
  dplyr::select("stability_class", "n_tracts", "children")
e2_primary_summary <- summary_table |>
  dplyr::select("stability_class", "n_tracts", "children")
method_primary_exact <- identical(e2_method_summary, e2_primary_summary)
add_qa(
  "e2sfca_method_extension_reconciles_primary",
  "TRUE",
  method_primary_exact,
  "exact",
  method_primary_exact
)

grid_desert_total <- sum(e2_grid$n_grid_desert)
step_4_2_desert_total <- sensitivity$summary |>
  dplyr::filter(.data$method == "e2sfca") |>
  dplyr::summarise(value = sum(.data$n_desert_tracts)) |>
  dplyr::pull(.data$value)
add_qa(
  "grid_flag_totals_reconcile_summary",
  step_4_2_desert_total,
  grid_desert_total,
  "exact",
  identical(as.integer(grid_desert_total),
            as.integer(step_4_2_desert_total))
)

tract_table <- primary_tab |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    county_fips = as.character(.data$county_fips),
    county_name = as.character(.data$county_name),
    urban_rural = as.character(.data$urban_rural),
    total_under5E = .data$total_under5E,
    access_e2sfca = .data$access_e2sfca,
    stability_class = as.character(.data$stability_class),
    desert_at_primary = .data$desert_at_primary,
    continuous_switch_point = .data$continuous_switch_point,
    next_grid_desert_threshold = .data$next_grid_desert_threshold,
    signed_margin_to_0_33 = .data$signed_margin_to_0_33,
    absolute_margin_to_0_33 = .data$absolute_margin_to_0_33
  ) |>
  dplyr::arrange(.data$GEOID)

# No provider record or direct-contact fields may enter this tract artifact.
pii_pattern <- paste(
  c("provider", "license", "email", "phone", "address", "contact",
    "first_name", "last_name"),
  collapse = "|"
)
pii_fields <- names(tract_table)[grepl(
  pii_pattern,
  names(tract_table),
  ignore.case = TRUE
)]
add_qa(
  "no_pii_fields",
  "0",
  length(pii_fields),
  "exact",
  length(pii_fields) == 0L,
  if (length(pii_fields)) paste(pii_fields, collapse = "|") else ""
)
add_qa(
  "canonical_tract_order",
  "TRUE",
  identical(tract_table$GEOID, sort(tract_table$GEOID)),
  "exact",
  identical(tract_table$GEOID, sort(tract_table$GEOID))
)

# Historical plan values are retained only as transparent diagnostics. The
# fresh routed E2SFCA scores and common 1,409-tract reporting universe are the
# canonical evidence and must not be forced to reproduce the legacy pipeline.
always_fresh <- summary_table |>
  dplyr::filter(.data$stability_class == "always_desert")
stop_unless(nrow(always_fresh) == 1L,
              "Primary summary must contain one always-desert row.")
legacy_diagnostic <- tibble::tibble(
  metric = c("always_desert_tracts", "children_in_always_desert_tracts"),
  legacy_plan_target = c(598, 120775),
  fresh_canonical_value = c(always_fresh$n_tracts, always_fresh$children)
) |>
  dplyr::mutate(
    fresh_minus_legacy = .data$fresh_canonical_value -
      .data$legacy_plan_target,
    comparison_status = "fresh_rebuild_differs",
    acceptance_role = "historical_diagnostic_only_non_acceptance",
    methodological_note = paste(
      "Legacy plan target reflects the historical data/method pipeline;",
      "fresh routed E2SFCA scores, strict score < threshold boundaries, and",
      "the common 1,409 eligible-tract universe control the canonical result."
    )
  )
add_qa(
  "legacy_targets_are_diagnostic_only",
  "historical diagnostic; fresh values canonical",
  paste(
    always_fresh$n_tracts, "tracts and", always_fresh$children,
    "children versus legacy 598 and 120775"
  ),
  "diagnostic; non-blocking",
  TRUE,
  paste(
    "Differences are reported rather than used as acceptance targets because",
    "the rebuilt routed inputs and common eligible universe control."
  )
)

# Fail-closed gate: on any failed check, print the offending rows and abort
# before writing outputs.
qa <- dplyr::bind_rows(qa_rows)
if (!all(qa$passed)) {
  print(qa[!qa$passed, , drop = FALSE])
  stop("One or more Step 4.3 QA gates failed.", call. = FALSE)
}

artifact <- list(
  primary_stability = primary,
  primary_summary = summary_table,
  urban_rural_summary = urban_rural_table,
  county_summary = county_table,
  tract_table = tract_table,
  secondary_method_comparison = method_table,
  legacy_diagnostic = legacy_diagnostic,
  step4_2_grid_classification = e2_grid,
  qa = qa,
  metadata = list(
    analysis_role = "primary E2SFCA threshold stability",
    classified_input_path = CLASSIFIED_PATH,
    classified_input_sha256 = digest::digest(
      file = CLASSIFIED_PATH,
      algo = "sha256"
    ),
    sensitivity_input_path = SENSITIVITY_PATH,
    sensitivity_input_sha256 = digest::digest(
      file = SENSITIVITY_PATH,
      algo = "sha256"
    ),
    script_sha256 = digest::digest(
      file = file.path("scripts", "04-3_stability_analysis.R"),
      algo = "sha256"
    ),
    helper_sha256 = digest::digest(
      file = file.path("R", "fct_stability.R"),
      algo = "sha256"
    ),
    n_all_tracts = EXPECTED_TRACTS,
    n_eligible_tracts = EXPECTED_ELIGIBLE_TRACTS,
    n_zero_demand_excluded = EXPECTED_ZERO_DEMAND,
    total_children = EXPECTED_TOTAL_CHILDREN,
    canonical_fresh_result = list(
      always_desert_tracts = always_fresh$n_tracts,
      children_in_always_desert_tracts = always_fresh$children
    ),
    historical_legacy_targets = list(
      always_desert_tracts = 598,
      children_in_always_desert_tracts = 120775,
      acceptance_role = "diagnostic only; not an acceptance target",
      methodological_note = paste(
        "The legacy plan values describe the historical pipeline; the fresh",
        "routed E2SFCA rebuild and common eligible universe are canonical."
      )
    ),
    threshold_interval = c(LOW_THRESHOLD, HIGH_THRESHOLD),
    primary_threshold = PRIMARY_THRESHOLD,
    binary_rule = paste(
      "score < threshold; low equality is sensitive;",
      "high equality is never desert"
    ),
    switch_point_definition = paste(
      "The continuous score is the infimum threshold at which status switches;",
      "at equality the tract is still not desert."
    )
  )
)

atomic_save_rds(artifact, OUTPUT_PATH)
atomic_write_csv(summary_table, SUMMARY_PATH)
atomic_write_csv(urban_rural_table, URBAN_RURAL_PATH)
atomic_write_csv(county_table, COUNTY_PATH)
atomic_write_csv(tract_table, TRACT_PATH)
atomic_write_csv(method_table, METHOD_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

output_paths <- c(
  OUTPUT_PATH, SUMMARY_PATH, URBAN_RURAL_PATH, COUNTY_PATH, TRACT_PATH,
  METHOD_PATH, LEGACY_PATH, QA_PATH
)
output_hashes <- vapply(
  output_paths,
  digest::digest,
  character(1),
  algo = "sha256",
  file = TRUE
)

message(
  "Step 4.3 complete: ", always_fresh$n_tracts,
  " always-desert tracts (", format(always_fresh$tract_pct, digits = 6),
  "%) containing ", always_fresh$children, " children."
)
message("Output SHA-256:")
message(paste(names(output_hashes), output_hashes, sep = " = ", collapse = "\n"))
