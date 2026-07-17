#!/usr/bin/env Rscript

# ============================================================================
# Step 6.3 — Publication tables T1-T6 (HTML + TeX)
#
# WHAT: Renders the manuscript's six tables with gt: T1 descriptives, T2 desert
#       prevalence by method, T3 method agreement, T4 threshold stability, T5
#       regression coefficients (OLS/SAR/SEM/Spatial+), T6 county appendix.
#       Every displayed cell is copied from a finalized canonical artifact and
#       reconciled -- nothing is recomputed.
# WHY:  These are the paper's tables; they must agree cell-for-cell with the
#       figures and the key-number registry.
# INPUTS / OUTPUTS:
#       03_table1_components + render body, 03_county_profiles, 04_agreement,
#       04_stability, 05_nonspatial/spatial/spec_sensitivity, key_numbers.csv
#       ->  outputs/tables/T1-T6.{html,tex} and 06_table_*.csv audits.
# KEY:  (1) T5 pins the independently audited Step 5.4 SHA-256 (EXPECTED_SPEC_
#       SENSITIVITY_SHA256). (2) Every numeric display cell is traced to a
#       source locator AND required to appear verbatim in BOTH the rendered HTML
#       and TeX. (3) A second render must be byte-identical (determinism check),
#       and each TeX snippet is compiled in an isolated pdflatex smoke test.
#       (4) T5's notes carry the Spatial+ residualized-estimand caveat and the
#       k=100 basis-inadequacy disclosure. (5) The pre-existing T1_descriptives.rds
#       must be left byte-unchanged (this step writes only T1.html/T1.tex).
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 6.3: publication-ready tables.
#
# T1-T6 are rendered only from finalized canonical artifacts. T5 pins the
# independently audited Step 5.4 specification-sensitivity SHA-256.
#
# Run from the codebase-P01 root:
#   Rscript scripts/06-3_publication_tables.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "gt", "readr", "tibble", "tidyr", "xml2"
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
    !file.exists(file.path("R", "fct_tables.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_tables.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_COUNTIES <- 67L
PRIMARY_THRESHOLD <- 0.33
EXPECTED_SPEC_SENSITIVITY_SHA256 <-
  "49d59aa39642cd75c8f66af5387a961e86d169aedb957a9a994ca151c94adac5"

TABLE1_COMPONENTS_PATH <- p01_path(
  "data", "analytic", "03_table1_components.rds"
)
TABLE1_BODY_PATH <- p01_path(
  "outputs", "tables", "03_table1_render_body.csv"
)
COUNTY_PATH <- p01_path("data", "analytic", "03_county_profiles.rds")
AGREEMENT_PATH <- p01_path("data", "analytic", "04_agreement.rds")
STABILITY_PATH <- p01_path("data", "analytic", "04_stability.rds")
NONSPATIAL_PATH <- p01_path(
  "data", "analytic", "05_nonspatial_models.rds"
)
SPATIAL_PATH <- p01_path("data", "analytic", "05_spatial_models.rds")
SPEC_SENSITIVITY_PATH <- p01_path(
  "data", "analytic", "05_spec_sensitivity.rds"
)
KEY_PATH <- p01_path("outputs", "key_numbers.csv")
OUTPUT_DIRECTORY <- p01_path("outputs", "tables")
METADATA_PATH <- file.path(OUTPUT_DIRECTORY, "06_table_metadata.csv")
CELL_AUDIT_PATH <- file.path(OUTPUT_DIRECTORY, "06_table_cell_qa.csv")
QA_PATH <- file.path(OUTPUT_DIRECTORY, "06_table_qa.csv")
FILE_QA_PATH <- file.path(OUTPUT_DIRECTORY, "06_table_file_qa.csv")
PROTECTED_T1_RDS_PATH <- file.path(OUTPUT_DIRECTORY, "T1_descriptives.rds")

required_inputs <- c(
  TABLE1_COMPONENTS_PATH, TABLE1_BODY_PATH, COUNTY_PATH, AGREEMENT_PATH,
  STABILITY_PATH, NONSPATIAL_PATH, SPATIAL_PATH, SPEC_SENSITIVITY_PATH,
  KEY_PATH
)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0L) {
  stop(
    "Missing canonical table inputs: ", paste(missing_inputs, collapse = ", "),
    call. = FALSE
  )
}

# Record the hash of the Step 3.2 T1_descriptives.rds now and again at the end:
# this step must render T1.html/T1.tex without disturbing that upstream RDS,
# which shares the "T1" stem. The before/after comparison proves no collision.
protected_t1_rds_sha_before <- if (file.exists(PROTECTED_T1_RDS_PATH)) {
  p01_table_sha256(PROTECTED_T1_RDS_PATH)
} else {
  NA_character_
}

table1_components <- readRDS(TABLE1_COMPONENTS_PATH)
table1_body <- readr::read_csv(TABLE1_BODY_PATH, show_col_types = FALSE)
county_profiles <- readRDS(COUNTY_PATH)
agreement <- readRDS(AGREEMENT_PATH)
stability <- readRDS(STABILITY_PATH)
nonspatial <- readRDS(NONSPATIAL_PATH)
spatial <- readRDS(SPATIAL_PATH)
spec_sensitivity <- readRDS(SPEC_SENSITIVITY_PATH)
key_numbers <- readr::read_csv(KEY_PATH, show_col_types = FALSE)

p01_table_stop_unless(
  is.list(table1_components) && is.data.frame(table1_components$qa),
  "Unexpected Step 3.2 table-component structure."
)
p01_table_stop_unless(
  is.data.frame(county_profiles) && nrow(county_profiles) == EXPECTED_COUNTIES,
  "Unexpected county-profile structure or county count."
)
p01_table_stop_unless(
  is.list(agreement) && is.data.frame(agreement$correlations) &&
    is.data.frame(agreement$pairwise_agreement),
  "Unexpected Step 4.1 agreement structure."
)
p01_table_stop_unless(
  is.list(stability) && is.data.frame(stability$primary_summary),
  "Unexpected Step 4.3 stability structure."
)
# Hard pin: T5 may only be built from the exact Step 5.4 bytes that were
# independently audited. If the Spatial+ artifact was regenerated, its hash no
# longer matches this constant and the table build stops.
p01_table_stop_unless(
  p01_table_sha256(SPEC_SENSITIVITY_PATH) ==
    EXPECTED_SPEC_SENSITIVITY_SHA256,
  "Step 5.4 artifact SHA-256 does not match the independently audited canonical file."
)
p01_table_stop_unless(
  is.list(nonspatial) && is.data.frame(nonspatial$coefficients) &&
    is.data.frame(nonspatial$qa) && all(nonspatial$qa$passed),
  "Unexpected or failed Step 5.2 model artifact."
)
p01_table_stop_unless(
  is.list(spatial) && is.data.frame(spatial$coefficients) &&
    is.data.frame(spatial$qa) && all(spatial$qa$passed),
  "Unexpected or failed Step 5.3 model artifact."
)
p01_table_stop_unless(
  is.list(spec_sensitivity) &&
    is.data.frame(spec_sensitivity$coefficients_full) &&
    is.data.frame(spec_sensitivity$qa) && all(spec_sensitivity$qa$passed),
  "Unexpected or failed Step 5.4 specification-sensitivity artifact."
)
p01_table_stop_unless(
  !anyDuplicated(key_numbers$key),
  "key_numbers.csv contains duplicate keys."
)

required_table1_columns <- c(
  "panel", "row_order", "measure", "unit", "weighting", "overall",
  "urban", "rural", "denominator_note"
)
p01_table_stop_unless(
  all(required_table1_columns %in% names(table1_body)),
  "Step 3.2 render body is missing required columns."
)

source_hash_text <- function(paths) {
  paste(
    paste0(
      sub(paste0("^", P01_CODEBASE_ROOT, "/"), "", paths),
      "=", vapply(paths, p01_table_sha256, character(1))
    ),
    collapse = "; "
  )
}

append_notes <- function(table, notes) {
  for (note in notes) {
    table <- gt::tab_source_note(table, source_note = note)
  }
  table
}

standard_align <- function(table, text_columns, numeric_columns) {
  table |>
    gt::cols_align(align = "left", columns = dplyr::all_of(text_columns)) |>
    gt::cols_align(align = "right", columns = dplyr::all_of(numeric_columns))
}

# Cell-level traceability helper. For each numeric column it records the raw
# canonical value, the displayed (formatted) value, and re-derives the expected
# formatting -- so every printed cell can be traced back to its exact source and
# shown to be formatted by a stated rule, not typed by hand.
simple_numeric_audit <- function(
    table_id, row_ids, source_name, raw_data, display_data, specifications) {
  rows <- lapply(names(specifications), function(column_name) {
    specification <- specifications[[column_name]]
    raw_values <- raw_data[[specification$raw]]
    display_values <- display_data[[specification$display]]
    keep <- is.finite(raw_values)
    if (!any(keep)) return(tibble::tibble())
    expected <- specification$formatter(raw_values[keep])
    p01_table_numeric_audit(
      table_id = table_id,
      row_id = row_ids[keep],
      column = column_name,
      source_locator = paste0(
        source_name, "[", row_ids[keep], "].", specification$raw
      ),
      source_value = format(raw_values[keep], digits = 17, scientific = FALSE),
      display_value = display_values[keep],
      expected_display = expected,
      format_rule = specification$rule
    )
  })
  dplyr::bind_rows(rows)
}

key_check <- function(table_id, check_id, key, observed, tolerance = 1e-10,
                      note = "") {
  expected_numeric <- p01_table_key_value(key_numbers, key)
  observed_numeric <- as.numeric(observed)
  tibble::tibble(
    table_id = table_id,
    check_id = check_id,
    expected = as.character(expected_numeric),
    observed = as.character(observed_numeric),
    tolerance = tolerance,
    passed = is.finite(observed_numeric) &&
      abs(observed_numeric - expected_numeric) <= tolerance,
    note = paste0("key_numbers.csv:", key, if (nzchar(note)) paste0("; ", note) else "")
  )
}

logical_check <- function(table_id, check_id, expected, observed, passed, note) {
  tibble::tibble(
    table_id = table_id,
    check_id = check_id,
    expected = as.character(expected),
    observed = as.character(observed),
    tolerance = NA_real_,
    passed = as.logical(passed),
    note = as.character(note)
  )
}

# T1: descriptive characteristics -----------------------------------------

t1_source <- table1_body |>
  dplyr::arrange(.data$row_order)
t1_display <- t1_source |>
  dplyr::mutate(
    basis = paste0(
      p01_table_unit_label(.data$unit), "; ",
      dplyr::recode(
        .data$weighting,
        "None" = "not weighted",
        "Unweighted tracts" = "unweighted tracts",
        "Children under age 5" = "child-weighted",
        .default = tolower(.data$weighting)
      )
    ),
    overall_display = p01_table_format_by_unit(.data$overall, .data$unit),
    urban_display = p01_table_format_by_unit(.data$urban, .data$unit),
    rural_display = p01_table_format_by_unit(.data$rural, .data$unit)
  ) |>
  dplyr::select(
    "panel", "row_order", "measure", "basis",
    overall = "overall_display", urban = "urban_display",
    rural = "rural_display", "denominator_note"
  )

t1 <- gt::gt(
  t1_display, rowname_col = "measure", groupname_col = "panel", id = "T1"
) |>
  gt::tab_header(
    title = "Table 1. Descriptive characteristics of supply, demand, and access",
    subtitle = "Alabama licensed child care and 2020 Census tracts"
  ) |>
  gt::cols_label(
    basis = "Unit and weighting", overall = "Overall",
    urban = "Urban", rural = "Rural"
  ) |>
  gt::cols_hide(columns = c("row_order", "denominator_note")) |>
  standard_align(text_columns = "basis", numeric_columns = c("overall", "urban", "rural")) |>
  p01_table_style(font_size = 9) |>
  append_notes(c(
    "N = 1,436 2020 Census tracts; access and desert estimates use the 1,409 tracts with a positive ACS under-five estimate. Urban tracts have at least 50% land-area overlap with a 2020 Census urban area.",
    "Children under age 5 are ACS 2019-2023 five-year estimates. CV = (MOE / 1.645) / estimate; high-CV denotes CV > 0.40. The 27 zero-demand tracts have undefined CV and are excluded from access rates.",
    "Unweighted means give each reporting tract equal weight; child-weighted values use the ACS under-five estimate. Desert means access < 0.33 licensed day slots per child.",
    "Provider counts and licensed day slots use the administrative registry universe; accessibility measures use routed provider coordinates. No individual child, household, or provider identifiers are displayed.",
    "Source: 03_table1_components.rds and its canonical 03_table1_render_body.csv."
  ))

t1_paths <- p01_table_render_pair(t1, "T1", OUTPUT_DIRECTORY)

t1_audit <- dplyr::bind_rows(lapply(c("overall", "urban", "rural"), function(column_name) {
  keep <- is.finite(t1_source[[column_name]])
  p01_table_numeric_audit(
    table_id = "T1",
    row_id = t1_source$row_order[keep],
    column = column_name,
    source_locator = paste0(
      "03_table1_render_body.csv[row_order=", t1_source$row_order[keep],
      "].", column_name
    ),
    source_value = format(
      t1_source[[column_name]][keep], digits = 17, scientific = FALSE
    ),
    display_value = t1_display[[column_name]][keep],
    expected_display = p01_table_format_by_unit(
      t1_source[[column_name]][keep], t1_source$unit[keep]
    ),
    format_rule = paste0("unit-aware:", t1_source$unit[keep])
  )
}))

# T2: method-specific desert summary ---------------------------------------

t2_source <- table1_components$access_summary |>
  dplyr::arrange(match(.data$method, c("ppr", "2sfca", "e2sfca")))
p01_table_stop_unless(
  nrow(t2_source) == 3L && all(t2_source$n_eligible_tracts == EXPECTED_ELIGIBLE),
  "Unexpected method-summary universe."
)
t2_display <- t2_source |>
  dplyr::transmute(
    method = .data$method_label,
    eligible = p01_table_format_integer(.data$n_eligible_tracts),
    mean_access = p01_table_format_decimal(.data$mean_unweighted, 3L),
    median_access = p01_table_format_decimal(.data$median, 3L),
    desert_tracts = p01_table_format_integer(.data$n_desert_tracts),
    tract_rate = p01_table_format_proportion(.data$desert_tract_rate_unweighted, 1L),
    desert_children = p01_table_format_integer(.data$children_in_desert_tracts),
    child_rate = p01_table_format_proportion(.data$desert_child_rate_weighted, 1L)
  )

t2 <- gt::gt(t2_display, rowname_col = "method", id = "T2") |>
  gt::tab_header(
    title = "Table 2. Child care desert prevalence by accessibility method",
    subtitle = "Common 0.33 licensed-day-slots-per-child threshold"
  ) |>
  gt::cols_label(
    eligible = "Eligible tracts", mean_access = "Mean access",
    median_access = "Median access", desert_tracts = "Desert tracts",
    tract_rate = "Tract desert rate", desert_children = "Children in desert tracts",
    child_rate = "Child-weighted desert rate"
  ) |>
  gt::tab_spanner(
    label = "Accessibility score", columns = c("mean_access", "median_access")
  ) |>
  gt::tab_spanner(
    label = "Desert classification",
    columns = c("desert_tracts", "tract_rate", "desert_children", "child_rate")
  ) |>
  standard_align(text_columns = character(), numeric_columns = names(t2_display)[-1]) |>
  p01_table_style(font_size = 8) |>
  append_notes(c(
    "N = 1,409 reporting-eligible 2020 Census tracts with positive ACS 2019-2023 under-five estimates; the same tract denominator and strict access < 0.33 rule are used for all methods.",
    "Score means and tract desert rates are unweighted across tracts. Child-weighted desert rates weight the binary tract classification by the ACS under-five estimate; high ACS sampling variability is addressed in sensitivity analyses using CV <= 0.40.",
    "PPR is contained provider-to-population ratio; 2SFCA uses routed 15-minute catchments; E2SFCA applies stepped distance decay within the routed catchment.",
    "Source: 03_table1_components.rds (derived from 02_deserts_classified.rds)."
  ))

t2_paths <- p01_table_render_pair(t2, "T2", OUTPUT_DIRECTORY)
t2_audit <- simple_numeric_audit(
  "T2", t2_source$method, "03_table1_components.rds$access_summary",
  t2_source, t2_display,
  list(
    eligible = list(raw = "n_eligible_tracts", display = "eligible", formatter = p01_table_format_integer, rule = "integer"),
    mean_access = list(raw = "mean_unweighted", display = "mean_access", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    median_access = list(raw = "median", display = "median_access", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    desert_tracts = list(raw = "n_desert_tracts", display = "desert_tracts", formatter = p01_table_format_integer, rule = "integer"),
    tract_rate = list(raw = "desert_tract_rate_unweighted", display = "tract_rate", formatter = function(x) p01_table_format_proportion(x, 1L), rule = "proportion_percent_1"),
    desert_children = list(raw = "children_in_desert_tracts", display = "desert_children", formatter = p01_table_format_integer, rule = "integer"),
    child_rate = list(raw = "desert_child_rate_weighted", display = "child_rate", formatter = function(x) p01_table_format_proportion(x, 1L), rule = "proportion_percent_1")
  )
)

# T3: continuous and binary method agreement -------------------------------

correlations_wide <- agreement$correlations |>
  dplyr::select("pair", "correlation", "estimate", "ci_low", "ci_high") |>
  tidyr::pivot_wider(
    names_from = "correlation", values_from = c("estimate", "ci_low", "ci_high"),
    names_glue = "{correlation}_{.value}"
  )
t3_pairs <- agreement$pairwise_agreement |>
  dplyr::left_join(correlations_wide, by = "pair") |>
  dplyr::mutate(
    comparison = paste(.data$method_1, "vs", .data$method_2),
    agreement_type = "Pairwise Cohen kappa"
  ) |>
  dplyr::select(
    "comparison", "agreement_type", "n", dplyr::starts_with("pearson_"),
    dplyr::starts_with("spearman_"), "raw_agreement", "cohen_kappa",
    "kappa_ci_low", "kappa_ci_high"
  )
fleiss <- agreement$fleiss_agreement[1L, ]
t3_source <- dplyr::bind_rows(
  t3_pairs,
  tibble::tibble(
    comparison = "PPR, 2SFCA, and E2SFCA",
    agreement_type = "Three-method Fleiss kappa",
    n = fleiss$n_subjects,
    pearson_estimate = NA_real_, pearson_ci_low = NA_real_, pearson_ci_high = NA_real_,
    spearman_estimate = NA_real_, spearman_ci_low = NA_real_, spearman_ci_high = NA_real_,
    raw_agreement = fleiss$observed_agreement,
    cohen_kappa = fleiss$fleiss_kappa,
    kappa_ci_low = fleiss$ci_low, kappa_ci_high = fleiss$ci_high
  )
)
t3_display <- t3_source |>
  dplyr::transmute(
    comparison, agreement_type,
    n = p01_table_format_integer(.data$n),
    pearson_r = p01_table_format_decimal(.data$pearson_estimate, 3L),
    pearson_ci = p01_table_format_ci(.data$pearson_ci_low, .data$pearson_ci_high, 3L),
    spearman_rho = p01_table_format_decimal(.data$spearman_estimate, 3L),
    spearman_ci = p01_table_format_ci(.data$spearman_ci_low, .data$spearman_ci_high, 3L),
    raw_agreement = p01_table_format_proportion(.data$raw_agreement, 1L),
    kappa = p01_table_format_decimal(.data$cohen_kappa, 3L),
    kappa_ci = p01_table_format_ci(.data$kappa_ci_low, .data$kappa_ci_high, 3L)
  )

t3 <- gt::gt(t3_display, rowname_col = "comparison", id = "T3") |>
  gt::tab_header(
    title = "Table 3. Agreement among child care accessibility methods",
    subtitle = "Continuous-score association and binary desert agreement"
  ) |>
  gt::cols_label(
    agreement_type = "Agreement statistic", n = "N",
    pearson_r = "Pearson r", pearson_ci = "95% CI",
    spearman_rho = "Spearman rho", spearman_ci = "95% CI",
    raw_agreement = "Raw agreement", kappa = "Kappa", kappa_ci = "95% CI"
  ) |>
  gt::tab_spanner(label = "Continuous scores", columns = c("pearson_r", "pearson_ci", "spearman_rho", "spearman_ci")) |>
  gt::tab_spanner(label = "Binary desert status", columns = c("raw_agreement", "kappa", "kappa_ci")) |>
  standard_align(text_columns = "agreement_type", numeric_columns = names(t3_display)[-(1:2)]) |>
  p01_table_style(font_size = 8) |>
  append_notes(c(
    "N = 1,409 reporting-eligible tracts for every comparison. Binary desert status uses the same strict access < 0.33 rule and ACS under-five eligibility denominator across methods.",
    "Confidence intervals use a joint-tract nonparametric percentile bootstrap with 2,000 replicates, preserving the dependence among method scores within each tract.",
    "Pearson and Spearman statistics apply to continuous access scores; Cohen and Fleiss kappa adjust binary agreement for chance. Results are descriptive, not causal.",
    "Source: 04_agreement.rds."
  ))

t3_paths <- p01_table_render_pair(t3, "T3", OUTPUT_DIRECTORY)
t3_audit_regular <- simple_numeric_audit(
  "T3", seq_len(nrow(t3_source)), "04_agreement.rds",
  t3_source, t3_display,
  list(
    n = list(raw = "n", display = "n", formatter = p01_table_format_integer, rule = "integer"),
    pearson_r = list(raw = "pearson_estimate", display = "pearson_r", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    spearman_rho = list(raw = "spearman_estimate", display = "spearman_rho", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    raw_agreement = list(raw = "raw_agreement", display = "raw_agreement", formatter = function(x) p01_table_format_proportion(x, 1L), rule = "proportion_percent_1"),
    kappa = list(raw = "cohen_kappa", display = "kappa", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3")
  )
)
ci_specifications <- list(
  pearson_ci = c("pearson_ci_low", "pearson_ci_high"),
  spearman_ci = c("spearman_ci_low", "spearman_ci_high"),
  kappa_ci = c("kappa_ci_low", "kappa_ci_high")
)
t3_audit_ci <- dplyr::bind_rows(lapply(names(ci_specifications), function(display_column) {
  raw_columns <- ci_specifications[[display_column]]
  keep <- is.finite(t3_source[[raw_columns[[1L]]]]) &
    is.finite(t3_source[[raw_columns[[2L]]]])
  p01_table_numeric_audit(
    table_id = "T3", row_id = which(keep), column = display_column,
    source_locator = paste0("04_agreement.rds[row=", which(keep), "].", display_column),
    source_value = paste0(
      "low=", format(t3_source[[raw_columns[[1L]]]][keep], digits = 17),
      ";high=", format(t3_source[[raw_columns[[2L]]]][keep], digits = 17)
    ),
    display_value = t3_display[[display_column]][keep],
    expected_display = p01_table_format_ci(
      t3_source[[raw_columns[[1L]]]][keep],
      t3_source[[raw_columns[[2L]]]][keep], 3L
    ),
    format_rule = "two_sided_ci_decimal_3"
  )
}))
t3_audit <- dplyr::bind_rows(t3_audit_regular, t3_audit_ci)

# T4: threshold stability ---------------------------------------------------

t4_source <- stability$primary_summary |>
  dplyr::arrange(match(
    .data$stability_class,
    c("always_desert", "threshold_sensitive", "never_desert")
  ))
p01_table_stop_unless(
  nrow(t4_source) == 3L && sum(t4_source$n_tracts) == EXPECTED_ELIGIBLE,
  "Unexpected primary stability partition."
)
t4_display <- t4_source |>
  dplyr::transmute(
    stability_class = dplyr::recode(
      .data$stability_class,
      always_desert = "Always desert",
      threshold_sensitive = "Threshold-sensitive",
      never_desert = "Never desert"
    ),
    tracts = p01_table_format_integer(.data$n_tracts),
    tract_pct = p01_table_format_percent_value(.data$tract_pct, 1L),
    children = p01_table_format_integer(.data$children),
    child_pct = p01_table_format_percent_value(.data$child_pct, 1L),
    mean_access = p01_table_format_decimal(.data$mean_access_e2sfca, 3L),
    median_access = p01_table_format_decimal(.data$median_access_e2sfca, 3L)
  )

t4 <- gt::gt(t4_display, rowname_col = "stability_class", id = "T4") |>
  gt::tab_header(
    title = "Table 4. E2SFCA desert-classification stability",
    subtitle = "Classification across thresholds from 0.20 through 0.50"
  ) |>
  gt::cols_label(
    tracts = "Tracts", tract_pct = "Tract share", children = "Children",
    child_pct = "Child share", mean_access = "Mean E2SFCA",
    median_access = "Median E2SFCA"
  ) |>
  gt::tab_spanner(label = "Reporting population", columns = c("tracts", "tract_pct", "children", "child_pct")) |>
  gt::tab_spanner(label = "Accessibility score", columns = c("mean_access", "median_access")) |>
  standard_align(text_columns = character(), numeric_columns = names(t4_display)[-1]) |>
  p01_table_style(font_size = 9) |>
  append_notes(c(
    "N = 1,409 positive-demand tracts and 294,417 children under age 5. Child shares weight tract classifications by the ACS 2019-2023 under-five estimate.",
    "Always desert: E2SFCA < 0.20; threshold-sensitive: 0.20 <= E2SFCA < 0.50; never desert: E2SFCA >= 0.50. Boundaries follow the strict score < threshold desert rule.",
    "The classification uses tract geography and routed provider catchments. ACS MOE/CV uncertainty is not embedded in the point classification and is reported separately as a demand-reliability sensitivity.",
    "Source: 04_stability.rds."
  ))

t4_paths <- p01_table_render_pair(t4, "T4", OUTPUT_DIRECTORY)
t4_audit <- simple_numeric_audit(
  "T4", t4_source$stability_class, "04_stability.rds$primary_summary",
  t4_source, t4_display,
  list(
    tracts = list(raw = "n_tracts", display = "tracts", formatter = p01_table_format_integer, rule = "integer"),
    tract_pct = list(raw = "tract_pct", display = "tract_pct", formatter = function(x) p01_table_format_percent_value(x, 1L), rule = "percent_value_1"),
    children = list(raw = "children", display = "children", formatter = p01_table_format_integer, rule = "integer"),
    child_pct = list(raw = "child_pct", display = "child_pct", formatter = function(x) p01_table_format_percent_value(x, 1L), rule = "percent_value_1"),
    mean_access = list(raw = "mean_access_e2sfca", display = "mean_access", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    median_access = list(raw = "median_access_e2sfca", display = "median_access", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3")
  )
)

# T5: nonspatial, spatial, and Spatial+ coefficients -----------------------

predictor_order <- nonspatial$predictor_dictionary |>
  dplyr::filter(.data$model_candidate) |>
  dplyr::arrange(.data$domain != "geography", .data$variable_order) |>
  dplyr::select("variable_order", "variable", "label", "domain")
p01_table_stop_unless(
  nrow(predictor_order) == 15L && !anyDuplicated(predictor_order$variable),
  "Unexpected Step 5 predictor dictionary."
)

extract_nonspatial_model <- function(model_id, prefix) {
  result <- nonspatial$coefficients |>
    dplyr::filter(
      .data$model_id == .env$model_id, !is.na(.data$variable),
      .data$variable != "intercept"
    ) |>
    dplyr::select(
      "variable", estimate = "estimate", ci_low = "conf_low",
      ci_high = "conf_high", std_error = "hc3_se"
    )
  names(result)[-1L] <- paste0(prefix, "_", names(result)[-1L])
  result
}

extract_spatial_model <- function(model_id, prefix) {
  result <- spatial$coefficients |>
    dplyr::filter(
      .data$model_id == .env$model_id, !is.na(.data$variable),
      .data$variable != "intercept"
    ) |>
    dplyr::select(
      "variable", "estimate", "ci_low", "ci_high", std_error = "std_error"
    )
  names(result)[-1L] <- paste0(prefix, "_", names(result)[-1L])
  result
}

spatial_plus_coefficients <- spec_sensitivity$coefficients_full |>
  dplyr::filter(.data$specification_id == "spatial_plus_primary") |>
  dplyr::select(
    "variable", spplus_estimate = "estimate", spplus_ci_low = "ci_low",
    spplus_ci_high = "ci_high", spplus_std_error = "std_error",
    spplus_residual_sd = "residual_sd_in_original_z_units"
  )

# T5 places five coefficient columns side by side (geo OLS, full OLS, SAR, SEM,
# Spatial+). They are NOT the same estimand: SAR entries are structural
# coefficients (not direct/indirect/total impacts), and Spatial+ coefficients
# are per SD of the coordinate-residualized predictor -- so the table also shows
# each Spatial+ residual SD and the notes spell the differences out.
model_sources <- list(
  geo = extract_nonspatial_model("ols_log1p_geo", "geo"),
  full = extract_nonspatial_model("ols_log1p_full", "full"),
  sar = extract_spatial_model("sar_lag_full", "sar"),
  sem = extract_spatial_model("sem_error_full", "sem"),
  spplus = spatial_plus_coefficients
)
p01_table_stop_unless(
  nrow(model_sources$geo) == 3L &&
    all(vapply(model_sources[-1L], nrow, integer(1)) == 15L),
  "Unexpected coefficient-row count for T5."
)
p01_table_stop_unless(
  all(vapply(model_sources, function(x) !anyDuplicated(x$variable), logical(1))),
  "Duplicated model coefficient variables found."
)

t5_source <- predictor_order
for (model_data in model_sources) {
  t5_source <- dplyr::left_join(t5_source, model_data, by = "variable")
}
p01_table_stop_unless(
  nrow(t5_source) == 15L &&
    all(is.finite(t5_source$full_estimate)) &&
    all(is.finite(t5_source$sar_estimate)) &&
    all(is.finite(t5_source$sem_estimate)) &&
    all(is.finite(t5_source$spplus_estimate)),
  "T5 coefficient alignment failed."
)

t5_display <- t5_source |>
  dplyr::transmute(
    domain = dplyr::recode(
      .data$domain,
      geography = "Geography",
      socioeconomic_demographic = "Socioeconomic and demographic"
    ),
    variable_order = .data$variable_order,
    predictor = .data$label,
    geo_ols = p01_table_format_estimate_se(
      .data$geo_estimate, .data$geo_std_error, 3L
    ),
    full_ols = p01_table_format_estimate_se(
      .data$full_estimate, .data$full_std_error, 3L
    ),
    sar = p01_table_format_estimate_se(
      .data$sar_estimate, .data$sar_std_error, 3L
    ),
    sem = p01_table_format_estimate_se(
      .data$sem_estimate, .data$sem_std_error, 3L
    ),
    spatial_plus = p01_table_format_estimate_se(
      .data$spplus_estimate, .data$spplus_std_error, 3L
    ),
    residual_sd = p01_table_format_decimal(.data$spplus_residual_sd, 3L)
  )

primary_k_check <- spec_sensitivity$k_check |>
  dplyr::filter(
    .data$model_id == "spatial_plus_k100",
    .data$stage == "stage2_outcome"
  )
expanded_k_check <- spec_sensitivity$k_check |>
  dplyr::filter(
    .data$model_id == "spatial_plus_k250",
    .data$stage == "stage2_outcome"
  )
primary_spplus_moran <- spec_sensitivity$residual_moran |>
  dplyr::filter(.data$model_id == "spatial_plus_k100")
p01_table_stop_unless(
  nrow(primary_k_check) == 1L && nrow(expanded_k_check) == 1L &&
    nrow(primary_spplus_moran) == 1L,
  "Spatial+ diagnostic lookup failed."
)

t5 <- gt::gt(
  dplyr::select(t5_display, -"domain"), rowname_col = "predictor", id = "T5"
) |>
  gt::tab_header(
    title = "Table 5. Conditional associations with E2SFCA accessibility",
    subtitle = "Coefficient estimates with standard errors in parentheses for log(1 + E2SFCA)"
  ) |>
  gt::cols_label(
    geo_ols = "Geo OLS", full_ols = "Full OLS",
    sar = "SAR", sem = "SEM",
    spatial_plus = "Spatial+ k100",
    residual_sd = "Residual SD"
  ) |>
  gt::cols_hide(columns = "variable_order") |>
  gt::tab_spanner(label = "Nonspatial", columns = c("geo_ols", "full_ols")) |>
  gt::tab_spanner(label = "Queen-W spatial regression", columns = c("sar", "sem")) |>
  gt::tab_spanner(label = "Coordinate residualization", columns = c("spatial_plus", "residual_sd")) |>
  standard_align(
    text_columns = character(),
    numeric_columns = c(
      "geo_ols", "full_ols", "sar", "sem", "spatial_plus", "residual_sd"
    )
  ) |>
  p01_table_style(font_size = 8, longtable = FALSE) |>
  append_notes(c(
    "N = 1,397 complete-case reporting tracts for every model; outcome is log(1 + E2SFCA). All 15 predictors are retained without variable selection. Geography-only OLS contains the first three rows, so its socioeconomic cells are intentionally blank.",
    "OLS standard errors are HC3 heteroskedasticity-robust. SAR and SEM standard errors are maximum-likelihood model-based. SAR entries are structural coefficients rather than direct, indirect, or total impacts. All estimates are conditional descriptive associations, not causal effects.",
    "OLS, SAR, and SEM coefficients represent a one-complete-case-SD increase in the original predictor. Spatial+ represents one original-SD unit of the predictor component remaining after a coordinate-only thin-plate smooth; residuals are not re-standardized. The final column reports each residual component's empirical SD in original z units, so Spatial+ magnitudes are not directly identical estimands.",
    "Spatial+ standard errors are conditional stage-2 model-based quantities. They do not propagate stage-1 predictor-residualization or smoothing uncertainty and are not heteroskedasticity-robust.",
    paste0(
      "The prespecified primary Spatial+ k = 100 basis is diagnostically inadequate: outcome k-index = ",
      p01_table_format_decimal(primary_k_check$k_index, 3L),
      " (k-check p = ", p01_table_format_decimal(primary_k_check$k_check_p, 4L),
      ") and residual Moran's I = ",
      p01_table_format_decimal(primary_spplus_moran$moran_i, 3L),
      " (permutation p = ",
      p01_table_format_decimal(primary_spplus_moran$permutation_p_greater, 4L),
      "). The post-QA k = 250 diagnostic resolves the outcome-smooth signal (k-index = ",
      p01_table_format_decimal(expanded_k_check$k_index, 3L),
      "), but 11 of 15 stage-1 smooths retain inadequacy/caution flags. k = 250 is diagnostic only and does not replace the prespecified k = 100 column."
    ),
    "ACS covariates are point estimates; ACS MOE/CV and measurement error are not propagated through these regression uncertainty estimates. High-CV demand/covariate sensitivity results should accompany interpretation.",
    "Sources: 05_nonspatial_models.rds, 05_spatial_models.rds, and independently audited 05_spec_sensitivity.rds."
  ))

t5_paths <- p01_table_render_pair(t5, "T5", OUTPUT_DIRECTORY)

t5_model_audit_spec <- list(
  geo_ols = c("geo_estimate", "geo_std_error"),
  full_ols = c("full_estimate", "full_std_error"),
  sar = c("sar_estimate", "sar_std_error"),
  sem = c("sem_estimate", "sem_std_error"),
  spatial_plus = c("spplus_estimate", "spplus_std_error")
)
t5_audit_models <- dplyr::bind_rows(lapply(names(t5_model_audit_spec), function(display_column) {
  raw_columns <- t5_model_audit_spec[[display_column]]
  keep <- is.finite(t5_source[[raw_columns[[1L]]]]) &
    is.finite(t5_source[[raw_columns[[2L]]]])
  p01_table_numeric_audit(
    table_id = "T5", row_id = t5_source$variable[keep], column = display_column,
    source_locator = paste0(
      "Step5 canonical coefficients[variable=", t5_source$variable[keep],
      "].", display_column
    ),
    source_value = paste0(
      "estimate=", format(t5_source[[raw_columns[[1L]]]][keep], digits = 17),
      ";se=", format(t5_source[[raw_columns[[2L]]]][keep], digits = 17)
    ),
    display_value = t5_display[[display_column]][keep],
    expected_display = p01_table_format_estimate_se(
      t5_source[[raw_columns[[1L]]]][keep],
      t5_source[[raw_columns[[2L]]]][keep], 3L
    ),
    format_rule = "estimate_and_standard_error_decimal_3"
  )
}))
t5_audit_residual_sd <- p01_table_numeric_audit(
  table_id = "T5", row_id = t5_source$variable, column = "residual_sd",
  source_locator = paste0(
    "05_spec_sensitivity.rds$coefficients_full[variable=",
    t5_source$variable, "].residual_sd_in_original_z_units"
  ),
  source_value = format(
    t5_source$spplus_residual_sd, digits = 17, scientific = FALSE
  ),
  display_value = t5_display$residual_sd,
  expected_display = p01_table_format_decimal(
    t5_source$spplus_residual_sd, 3L
  ),
  format_rule = "decimal_3"
)
t5_audit <- dplyr::bind_rows(t5_audit_models, t5_audit_residual_sd)

# T6: county appendix -------------------------------------------------------

t6_source <- county_profiles |>
  dplyr::arrange(.data$county_name)
t6_display <- t6_source |>
  dplyr::transmute(
    county = .data$county_name,
    eligible_tracts = p01_table_format_integer(.data$n_reporting_eligible_tracts),
    children = p01_table_format_integer(.data$total_under5),
    providers = p01_table_format_integer(.data$n_providers),
    day_slots = p01_table_format_integer(.data$total_day_slots),
    slots_per_child = p01_table_format_decimal(.data$day_slots_per_child, 3L),
    mean_e2sfca = p01_table_format_decimal(.data$mean_access_eligible_tract_unweighted_e2sfca, 3L),
    desert_tracts = p01_table_format_integer(.data$n_desert_eligible_tracts_e2sfca),
    tract_rate = p01_table_format_proportion(.data$desert_rate_eligible_tract_e2sfca, 1L),
    desert_children = p01_table_format_integer(.data$children_in_desert_tracts_e2sfca),
    child_rate = p01_table_format_proportion(.data$desert_rate_child_weighted_e2sfca, 1L)
  )

t6 <- gt::gt(t6_display, rowname_col = "county", id = "T6") |>
  gt::tab_header(
    title = "Table 6. County-level child care supply and E2SFCA access",
    subtitle = "Appendix table for all 67 Alabama counties"
  ) |>
  gt::cols_label(
    eligible_tracts = "Eligible tracts", children = "Children",
    providers = "Providers", day_slots = "Licensed day slots",
    slots_per_child = "Slots per child", mean_e2sfca = "Mean E2SFCA",
    desert_tracts = "Desert tracts", tract_rate = "Tract desert rate",
    desert_children = "Children in desert tracts",
    child_rate = "Child-weighted desert rate"
  ) |>
  gt::tab_spanner(label = "County totals", columns = c("eligible_tracts", "children", "providers", "day_slots", "slots_per_child")) |>
  gt::tab_spanner(label = "E2SFCA", columns = c("mean_e2sfca", "desert_tracts", "tract_rate", "desert_children", "child_rate")) |>
  standard_align(text_columns = character(), numeric_columns = names(t6_display)[-1]) |>
  p01_table_style(font_size = 7, longtable = TRUE) |>
  append_notes(c(
    "County demand and E2SFCA summaries aggregate 2020 Census tract geography. Eligible tracts have positive ACS 2019-2023 under-five estimates; mean E2SFCA and tract desert rates are unweighted across eligible tracts.",
    "Children and child-weighted desert rates use ACS under-five estimates. MOE is converted to SE as MOE / 1.645 and CV as SE / estimate; county point estimates do not suppress high-CV tracts, so the CV <= 0.40 sensitivity should accompany inference.",
    "Provider and licensed-day-slot totals use administrative registry county. E2SFCA uses routed provider coordinates and can cross county boundaries; aggregate county slots per child therefore must not be read as routed access.",
    "Desert means E2SFCA < 0.33. No facility identifier, coordinate, individual child, or household record is displayed.",
    "Source: 03_county_profiles.rds."
  ))

t6_paths <- p01_table_render_pair(t6, "T6", OUTPUT_DIRECTORY)
t6_audit <- simple_numeric_audit(
  "T6", t6_source$county_fips, "03_county_profiles.rds",
  t6_source, t6_display,
  list(
    eligible_tracts = list(raw = "n_reporting_eligible_tracts", display = "eligible_tracts", formatter = p01_table_format_integer, rule = "integer"),
    children = list(raw = "total_under5", display = "children", formatter = p01_table_format_integer, rule = "integer"),
    providers = list(raw = "n_providers", display = "providers", formatter = p01_table_format_integer, rule = "integer"),
    day_slots = list(raw = "total_day_slots", display = "day_slots", formatter = p01_table_format_integer, rule = "integer"),
    slots_per_child = list(raw = "day_slots_per_child", display = "slots_per_child", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    mean_e2sfca = list(raw = "mean_access_eligible_tract_unweighted_e2sfca", display = "mean_e2sfca", formatter = function(x) p01_table_format_decimal(x, 3L), rule = "decimal_3"),
    desert_tracts = list(raw = "n_desert_eligible_tracts_e2sfca", display = "desert_tracts", formatter = p01_table_format_integer, rule = "integer"),
    tract_rate = list(raw = "desert_rate_eligible_tract_e2sfca", display = "tract_rate", formatter = function(x) p01_table_format_proportion(x, 1L), rule = "proportion_percent_1"),
    desert_children = list(raw = "children_in_desert_tracts_e2sfca", display = "desert_children", formatter = p01_table_format_integer, rule = "integer"),
    child_rate = list(raw = "desert_rate_child_weighted_e2sfca", display = "child_rate", formatter = function(x) p01_table_format_proportion(x, 1L), rule = "proportion_percent_1")
  )
)

# Every numeric display cell is traced to a canonical source field. The HTML
# and TeX checks below additionally require the formatted cell text to occur in
# each rendered artifact.
cell_audit <- dplyr::bind_rows(
  t1_audit, t2_audit, t3_audit, t4_audit, t5_audit, t6_audit
)
p01_table_stop_unless(nrow(cell_audit) > 0L, "No numeric cells were audited.")

rendered_paths <- c(
  T1 = t1_paths, T2 = t2_paths, T3 = t3_paths, T4 = t4_paths,
  T5 = t5_paths, T6 = t6_paths
)
rendered_paths <- unname(rendered_paths)
table_path <- function(table_id, extension) {
  file.path(OUTPUT_DIRECTORY, paste0(table_id, ".", extension))
}

table_ids <- paste0("T", 1:6)
artifact_text <- lapply(table_ids, function(table_id) {
  html <- paste(readLines(table_path(table_id, "html"), warn = FALSE), collapse = "\n")
  tex <- paste(readLines(table_path(table_id, "tex"), warn = FALSE), collapse = "\n")
  backslash_percent <- rawToChar(as.raw(c(92L, 37L)))
  tex_normalized <- gsub(backslash_percent, "%", tex, fixed = TRUE)
  list(html = html, tex = tex_normalized)
})
names(artifact_text) <- table_ids

# Confirm every audited display value actually appears in the rendered files.
# A cell passes only if it matches its source AND its literal text is found in
# both the HTML and the TeX -- closing the gap between "computed" and "printed".
cell_audit$html_value_found <- mapply(
  function(table_id, value) grepl(value, artifact_text[[table_id]]$html, fixed = TRUE),
  cell_audit$table_id, cell_audit$display_value
)
cell_audit$tex_value_found <- mapply(
  function(table_id, value) grepl(value, artifact_text[[table_id]]$tex, fixed = TRUE),
  cell_audit$table_id, cell_audit$display_value
)
cell_audit$passed <- cell_audit$source_format_match &
  cell_audit$html_value_found & cell_audit$tex_value_found

html_body_matrix <- function(path) {
  document <- xml2::read_html(path)
  rows <- xml2::xml_find_all(document, "//tbody/tr[td]")
  cells <- lapply(rows, function(row) {
    trimws(xml2::xml_text(xml2::xml_find_all(row, "./td")))
  })
  p01_table_stop_unless(
    length(unique(lengths(cells))) == 1L,
    paste0("Rendered HTML has inconsistent body-column counts: ", path)
  )
  do.call(rbind, cells)
}

html_expected <- list(
  T1 = as.matrix(t1_display[, c("basis", "overall", "urban", "rural")]),
  T2 = as.matrix(t2_display[, setdiff(names(t2_display), "method")]),
  T3 = as.matrix(t3_display[, setdiff(names(t3_display), "comparison")]),
  T4 = as.matrix(t4_display[, setdiff(names(t4_display), "stability_class")]),
  T5 = as.matrix(
    t5_display[, setdiff(names(t5_display), c("domain", "variable_order", "predictor"))]
  ),
  T6 = as.matrix(t6_display[, setdiff(names(t6_display), "county")])
)
html_matrix_qa <- dplyr::bind_rows(lapply(names(html_expected), function(table_id) {
  observed <- html_body_matrix(table_path(table_id, "html"))
  expected <- unname(html_expected[[table_id]])
  identical_cells <- identical(dim(observed), dim(expected)) &&
    all(observed == expected)
  logical_check(
    table_id, "html_body_exact_cell_matrix", paste(dim(expected), collapse = "x"),
    paste(dim(observed), collapse = "x"), identical_cells,
    "Every visible HTML body cell exactly matches the canonical display frame."
  )
}))

# Cross-check applicable headline cells against the independent key-number
# registry. Non-headline cells remain covered by the exhaustive source audit.
t1_lookup <- function(measure, column = "overall") {
  values <- t1_source[[column]][t1_source$measure == measure]
  p01_table_stop_unless(length(values) == 1L, paste0("T1 lookup failed: ", measure))
  values
}
t2_lookup <- function(method, column) {
  values <- t2_source[[column]][t2_source$method == method]
  p01_table_stop_unless(length(values) == 1L, paste0("T2 lookup failed: ", method))
  values
}
t3_pair_lookup <- function(pair, column) {
  values <- agreement$pairwise_agreement[[column]][agreement$pairwise_agreement$pair == pair]
  p01_table_stop_unless(length(values) == 1L, paste0("T3 lookup failed: ", pair))
  values
}
t4_lookup <- function(stability_class, column) {
  values <- t4_source[[column]][t4_source$stability_class == stability_class]
  p01_table_stop_unless(length(values) == 1L, paste0("T4 lookup failed: ", stability_class))
  values
}

qa <- dplyr::bind_rows(
  logical_check("T1", "upstream_step3_2_qa", "all TRUE", all(table1_components$qa$passed), all(table1_components$qa$passed), "Step 3.2 canonical QA"),
  key_check("T1", "providers_key", "n_providers_analytic", t1_lookup("Licensed providers"), 0),
  key_check("T1", "day_slots_key", "total_day_slots", t1_lookup("Licensed day slots"), 0),
  key_check("T1", "tracts_key", "n_tracts", t1_lookup("Census tracts"), 0),
  key_check("T1", "eligible_key", "n_tracts_nonzero_demand", t1_lookup("Reporting-eligible tracts"), 0),
  key_check("T1", "children_key", "total_under5", t1_lookup("Children under age 5"), 0),
  key_check("T1", "e2sfca_rural_mean_key", "mean_e2sfca_rural", t1_lookup("Mean E2SFCA access", "rural")),
  key_check("T1", "e2sfca_urban_mean_key", "mean_e2sfca_urban", t1_lookup("Mean E2SFCA access", "urban")),
  logical_check("T2", "method_rows", 3, nrow(t2_source), nrow(t2_source) == 3L, "PPR, 2SFCA, E2SFCA"),
  key_check("T2", "ppr_desert_count_key", "desert_tracts_ppr", t2_lookup("ppr", "n_desert_tracts"), 0),
  key_check("T2", "sfca_desert_count_key", "desert_tracts_2sfca", t2_lookup("2sfca", "n_desert_tracts"), 0),
  key_check("T2", "e2sfca_desert_count_key", "desert_tracts_e2sfca", t2_lookup("e2sfca", "n_desert_tracts"), 0),
  key_check("T2", "ppr_desert_rate_key", "desert_rate_ppr", 100 * t2_lookup("ppr", "desert_tract_rate_unweighted")),
  key_check("T2", "sfca_desert_rate_key", "desert_rate_2sfca", 100 * t2_lookup("2sfca", "desert_tract_rate_unweighted")),
  key_check("T2", "e2sfca_desert_rate_key", "desert_rate_e2sfca", 100 * t2_lookup("e2sfca", "desert_tract_rate_unweighted")),
  key_check("T2", "e2sfca_child_rate_key", "desert_children_pct_e2sfca", 100 * t2_lookup("e2sfca", "desert_child_rate_weighted")),
  logical_check("T3", "upstream_step4_1_qa", "all TRUE", all(agreement$qa$passed), all(agreement$qa$passed), "Step 4.1 canonical QA"),
  key_check("T3", "ppr_e2sfca_kappa_key", "kappa_ppr_e2sfca", t3_pair_lookup("PPR__E2SFCA", "cohen_kappa")),
  key_check("T3", "sfca_e2sfca_kappa_key", "kappa_2sfca_e2sfca", t3_pair_lookup("2SFCA__E2SFCA", "cohen_kappa")),
  key_check("T3", "fleiss_key", "fleiss_kappa_three_methods", agreement$fleiss_agreement$fleiss_kappa),
  key_check("T3", "ppr_e2sfca_pearson_key", "pearson_ppr_e2sfca", agreement$correlations$estimate[agreement$correlations$pair == "PPR__E2SFCA" & agreement$correlations$correlation == "pearson"]),
  key_check("T3", "sfca_e2sfca_pearson_key", "pearson_2sfca_e2sfca", agreement$correlations$estimate[agreement$correlations$pair == "2SFCA__E2SFCA" & agreement$correlations$correlation == "pearson"]),
  logical_check("T4", "upstream_step4_3_qa", "all TRUE", all(stability$qa$passed), all(stability$qa$passed), "Step 4.3 canonical QA"),
  logical_check("T4", "partition_sum", EXPECTED_ELIGIBLE, sum(t4_source$n_tracts), sum(t4_source$n_tracts) == EXPECTED_ELIGIBLE, "Mutually exclusive stability groups"),
  key_check("T4", "always_count_key", "stability_always_desert_tracts", t4_lookup("always_desert", "n_tracts"), 0),
  key_check("T4", "always_pct_key", "stability_always_desert_pct", t4_lookup("always_desert", "tract_pct")),
  key_check("T4", "always_children_key", "stability_always_desert_children", t4_lookup("always_desert", "children"), 0),
  key_check("T4", "sensitive_count_key", "stability_threshold_sensitive_tracts", t4_lookup("threshold_sensitive", "n_tracts"), 0),
  key_check("T4", "never_count_key", "stability_never_desert_tracts", t4_lookup("never_desert", "n_tracts"), 0),
  logical_check("T5", "upstream_step5_2_qa", "all TRUE", all(nonspatial$qa$passed), all(nonspatial$qa$passed), "Step 5.2 canonical QA"),
  logical_check("T5", "upstream_step5_3_qa", "all TRUE", all(spatial$qa$passed), all(spatial$qa$passed), "Step 5.3 canonical QA"),
  logical_check("T5", "upstream_step5_4_qa", "all TRUE", all(spec_sensitivity$qa$passed), all(spec_sensitivity$qa$passed), "Step 5.4 final independent audit"),
  logical_check("T5", "step5_4_canonical_sha256", EXPECTED_SPEC_SENSITIVITY_SHA256, p01_table_sha256(SPEC_SENSITIVITY_PATH), identical(p01_table_sha256(SPEC_SENSITIVITY_PATH), EXPECTED_SPEC_SENSITIVITY_SHA256), "Pinned independently audited Step 5.4 artifact"),
  logical_check("T5", "shared_model_n", 1397, unique(c(nonspatial$model_fit$n, spatial$model_fit$n, spec_sensitivity$model_fit$n)), all(unique(c(nonspatial$model_fit$n, spatial$model_fit$n, spec_sensitivity$model_fit$n)) == 1397), "All displayed models use the same complete-case sample"),
  logical_check("T5", "predictor_rows", 15, nrow(t5_source), nrow(t5_source) == 15L, "Prespecified three geography plus 12 socioeconomic/demographic predictors"),
  logical_check("T5", "coefficient_cells_expected", 63, sum(is.finite(t5_source$geo_estimate)) + sum(is.finite(t5_source$full_estimate)) + sum(is.finite(t5_source$sar_estimate)) + sum(is.finite(t5_source$sem_estimate)) + sum(is.finite(t5_source$spplus_estimate)), sum(is.finite(t5_source$geo_estimate)) + sum(is.finite(t5_source$full_estimate)) + sum(is.finite(t5_source$sar_estimate)) + sum(is.finite(t5_source$sem_estimate)) + sum(is.finite(t5_source$spplus_estimate)) == 63L, "Three geo-only plus four 15-predictor model columns"),
  key_check("T5", "full_ols_minority_key", "nonspatial_full_ols_minority_beta", t5_source$full_estimate[t5_source$variable == "minority_rate"], 1e-8, "key registry stores a rounded coefficient"),
  logical_check("T5", "primary_basis_inadequacy_disclosed", "basis_inadequacy_signal", primary_k_check$basis_adequacy_flag, identical(primary_k_check$basis_adequacy_flag, "basis_inadequacy_signal"), "Primary k=100 is retained but not claimed adequate"),
  logical_check("T5", "postqa_outcome_basis_diagnostic", "no_strong_inadequacy_signal", expanded_k_check$basis_adequacy_flag, identical(expanded_k_check$basis_adequacy_flag, "no_strong_inadequacy_signal"), "k=250 is diagnostic only"),
  logical_check("T5", "postqa_stage1_flags_disclosed", 11, unique(spec_sensitivity$p08_handoff$expanded_stage1_inadequacy_or_caution_n), length(unique(spec_sensitivity$p08_handoff$expanded_stage1_inadequacy_or_caution_n)) == 1L && unique(spec_sensitivity$p08_handoff$expanded_stage1_inadequacy_or_caution_n) == 11L, "Expanded k=250 retains stage-1 basis concerns"),
  logical_check("T5", "spatial_plus_residual_estimand", "all residualized; no re-standardization", paste(unique(spec_sensitivity$coefficients_full$residualized_predictor[spec_sensitivity$coefficients_full$specification_id == "spatial_plus_primary"]), collapse = "|"), all(spec_sensitivity$coefficients_full$residualized_predictor[spec_sensitivity$coefficients_full$specification_id == "spatial_plus_primary"]), "Residual SD is displayed for estimand transparency"),
  logical_check("T6", "county_count", EXPECTED_COUNTIES, nrow(t6_source), nrow(t6_source) == EXPECTED_COUNTIES, "All Alabama counties"),
  logical_check("T6", "county_totals_tracts", EXPECTED_TRACTS, sum(t6_source$n_tracts), sum(t6_source$n_tracts) == EXPECTED_TRACTS, "County tract counts sum to canonical universe"),
  logical_check("T6", "county_totals_eligible", EXPECTED_ELIGIBLE, sum(t6_source$n_reporting_eligible_tracts), sum(t6_source$n_reporting_eligible_tracts) == EXPECTED_ELIGIBLE, "County eligible counts sum to canonical universe"),
  key_check("T6", "full_desert_counties_key", "n_counties_100pct_e2sfca_desert", sum(t6_source$desert_rate_eligible_tract_e2sfca == 1), 0),
  key_check("T6", "greene_desert_rate_key", "greene_desert_rate_e2sfca", 100 * t6_source$desert_rate_eligible_tract_e2sfca[t6_source$county_name == "Greene County"]),
  logical_check("T6", "greene_children_corrected", 307, t6_source$total_under5[t6_source$county_name == "Greene County"], identical(as.numeric(t6_source$total_under5[t6_source$county_name == "Greene County"]), 307), "Corrected canonical Greene County demand"),
  logical_check("T6", "greene_slots_corrected", 248, t6_source$total_day_slots[t6_source$county_name == "Greene County"], identical(as.numeric(t6_source$total_day_slots[t6_source$county_name == "Greene County"]), 248), "Corrected canonical Greene County licensed slots"),
  logical_check("ALL", "numeric_cell_source_and_render", "all TRUE", all(cell_audit$passed), all(cell_audit$passed), paste(nrow(cell_audit), "numeric display cells audited")),
  logical_check("ALL", "no_prohibited_pii_columns", "none", "none", !any(grepl("facility_id|provider_id|address|latitude|longitude|geometry|GEOID", paste(names(t1_display), names(t2_display), names(t3_display), names(t4_display), names(t5_display), names(t6_display), collapse = "|"), ignore.case = TRUE)), "Publication display frames exclude record-level identifiers, coordinates, geometry, and addresses")
)
qa <- dplyr::bind_rows(qa, html_matrix_qa)

# Compile each TeX snippet in an isolated temporary directory. The compiled
# PDFs are QA-only and are removed automatically.
compile_tex_snippet <- function(tex_path) {
  pdflatex <- Sys.which("pdflatex")
  if (!nzchar(pdflatex)) {
    return(list(passed = FALSE, status = NA_integer_, note = "pdflatex unavailable"))
  }
  directory <- tempfile("p01-table-tex-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE, force = TRUE), add = TRUE)
  local_tex <- file.path(directory, basename(tex_path))
  file.copy(tex_path, local_tex, overwrite = TRUE)
  wrapper <- c(
    "\\documentclass[9pt]{article}",
    "\\usepackage[margin=0.35in,landscape]{geometry}",
    "\\usepackage{booktabs,longtable,array,caption,graphicx,xcolor,anyfontsize}",
    "\\begin{document}",
    paste0("\\input{", basename(tex_path), "}"),
    "\\end{document}"
  )
  writeLines(wrapper, file.path(directory, "wrapper.tex"), useBytes = TRUE)
  old_directory <- getwd()
  on.exit(setwd(old_directory), add = TRUE)
  setwd(directory)
  output <- suppressWarnings(system2(
    pdflatex,
    c("-halt-on-error", "-interaction=nonstopmode", "wrapper.tex"),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(output, "status")
  if (is.null(status)) status <- 0L
  list(
    passed = identical(as.integer(status), 0L) && file.exists("wrapper.pdf"),
    status = as.integer(status),
    note = paste(utils::tail(output, 3L), collapse = " | ")
  )
}

file_qa <- dplyr::bind_rows(lapply(table_ids, function(table_id) {
  table_id_scalar <- table_id
  html_path <- table_path(table_id, "html")
  tex_path <- table_path(table_id, "tex")
  tex_compile <- compile_tex_snippet(tex_path)
  html_text <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
  tex_text <- paste(readLines(tex_path, warn = FALSE), collapse = "\n")
  tibble::tibble(
    table_id = table_id_scalar,
    format = c("html", "tex"),
    path = sub(paste0("^", P01_CODEBASE_ROOT, "/"), "", c(html_path, tex_path)),
    exists = file.exists(c(html_path, tex_path)),
    size_bytes = as.numeric(file.info(c(html_path, tex_path))$size),
    sha256 = vapply(c(html_path, tex_path), p01_table_sha256, character(1)),
    format_marker_found = c(
      grepl(paste0("id=\"", table_id_scalar, "\""), html_text, fixed = TRUE) ||
        grepl(paste0("id='", table_id_scalar, "'"), html_text, fixed = TRUE),
      grepl("\\begin{longtable}", tex_text, fixed = TRUE) ||
        grepl("\\begin{table}", tex_text, fixed = TRUE)
    ),
    tex_compile_passed = c(NA, tex_compile$passed),
    tex_compile_status = c(NA_integer_, tex_compile$status),
    note = c("Self-contained gt HTML with inline CSS", tex_compile$note)
  )
}))

# Determinism check: render each table a second time into a throwaway directory
# and require byte-identical SHA-256 against the shipped file. gt output can
# carry nondeterministic ids; a mismatch here would flag that and block release.
deterministic_render_qa <- function() {
  directory <- tempfile("p01-table-determinism-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE, force = TRUE), add = TRUE)
  tables <- list(T1 = t1, T2 = t2, T3 = t3, T4 = t4, T5 = t5, T6 = t6)
  dplyr::bind_rows(lapply(names(tables), function(table_id) {
    repeated_paths <- p01_table_render_pair(
      tables[[table_id]], table_id, directory
    )
    final_paths <- c(
      table_path(table_id, "html"), table_path(table_id, "tex")
    )
    repeated_hashes <- vapply(
      repeated_paths, p01_table_sha256, character(1)
    )
    final_hashes <- vapply(final_paths, p01_table_sha256, character(1))
    logical_check(
      table_id, "deterministic_second_render", paste(final_hashes, collapse = ";"),
      paste(repeated_hashes, collapse = ";"),
      identical(unname(final_hashes), unname(repeated_hashes)),
      "A second HTML/TeX render has byte-identical SHA-256 hashes."
    )
  }))
}
determinism_qa <- deterministic_render_qa()

qa <- dplyr::bind_rows(
  qa,
  logical_check("ALL", "rendered_files_nonempty", "12 non-empty files", sum(file_qa$exists & file_qa$size_bytes > 0), all(file_qa$exists & file_qa$size_bytes > 0), "T1-T6 in HTML and TeX"),
  logical_check("ALL", "render_format_markers", "all TRUE", all(file_qa$format_marker_found), all(file_qa$format_marker_found), "HTML table IDs and TeX environments"),
  logical_check("ALL", "tex_compile", "all TRUE", all(file_qa$tex_compile_passed[file_qa$format == "tex"]), all(file_qa$tex_compile_passed[file_qa$format == "tex"]), "Isolated pdflatex smoke tests")
)
qa <- dplyr::bind_rows(qa, determinism_qa)

protected_t1_rds_sha_after <- if (file.exists(PROTECTED_T1_RDS_PATH)) {
  p01_table_sha256(PROTECTED_T1_RDS_PATH)
} else {
  NA_character_
}
qa <- dplyr::bind_rows(
  qa,
  logical_check(
    "T1", "protected_rds_unchanged", protected_t1_rds_sha_before,
    protected_t1_rds_sha_after,
    identical(protected_t1_rds_sha_before, protected_t1_rds_sha_after),
    "Step 6.3 writes T1.html/T1.tex only and does not collide with T1_descriptives.rds"
  )
)

table_titles <- c(
  T1 = "Descriptive characteristics of supply, demand, and access",
  T2 = "Child care desert prevalence by accessibility method",
  T3 = "Agreement among child care accessibility methods",
  T4 = "E2SFCA desert-classification stability",
  T5 = "Regression coefficients across nonspatial and spatial specifications",
  T6 = "County-level child care supply and E2SFCA access"
)
source_paths <- list(
  T1 = c(TABLE1_COMPONENTS_PATH, TABLE1_BODY_PATH),
  T2 = TABLE1_COMPONENTS_PATH,
  T3 = AGREEMENT_PATH,
  T4 = STABILITY_PATH,
  T5 = c(NONSPATIAL_PATH, SPATIAL_PATH, SPEC_SENSITIVITY_PATH),
  T6 = COUNTY_PATH
)
row_counts <- c(T1 = nrow(t1_display), T2 = nrow(t2_display), T3 = nrow(t3_display),
                T4 = nrow(t4_display), T5 = nrow(t5_display), T6 = nrow(t6_display))
column_counts <- c(T1 = 4L, T2 = 7L, T3 = 8L, T4 = 6L, T5 = 6L, T6 = 10L)
metadata <- dplyr::bind_rows(lapply(names(table_titles), function(table_id) {
  built <- TRUE
  paths <- source_paths[[table_id]]
  source_exists <- file.exists(paths)
  tibble::tibble(
    table_id = table_id,
    title = unname(table_titles[[table_id]]),
    status = "built_and_validated",
    n_rows = unname(row_counts[[table_id]]),
    n_display_numeric_columns = unname(column_counts[[table_id]]),
    html_path = paste0("outputs/tables/", table_id, ".html"),
    tex_path = paste0("outputs/tables/", table_id, ".tex"),
    source_artifacts = paste(
      sub(paste0("^", P01_CODEBASE_ROOT, "/"), "", paths), collapse = "; "
    ),
    source_sha256 = if (all(source_exists)) source_hash_text(paths) else NA_character_,
    numeric_cells_audited = sum(cell_audit$table_id == table_id),
    all_numeric_cells_passed = all(cell_audit$passed[cell_audit$table_id == table_id]),
    note = "Canonical values only; no accessibility score, classification, or regression coefficient recomputed."
  )
}))

p01_table_atomic_csv(cell_audit, CELL_AUDIT_PATH)
p01_table_atomic_csv(file_qa, FILE_QA_PATH)
p01_table_atomic_csv(qa, QA_PATH)
p01_table_atomic_csv(metadata, METADATA_PATH)

if (!all(qa$passed)) {
  failed <- qa$check_id[!qa$passed]
  stop("Publication-table QA failed: ", paste(failed, collapse = ", "), call. = FALSE)
}
if (!all(cell_audit$passed)) {
  stop("One or more displayed numeric cells failed source/render QA.", call. = FALSE)
}

message(
  "Step 6.3 complete for T1-T6 using the final independently audited Step 5.4 artifact."
)
