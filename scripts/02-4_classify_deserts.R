#!/usr/bin/env Rscript

# P01 Step 2.4 — Classify PPR, 2SFCA, and E2SFCA accessibility scores.
#
# WHAT: Applies the child-care-desert threshold (access < 0.33 slots per child)
#       to all three measures on ONE common denominator (the 1,409 nonzero-demand
#       tracts), assigns ordered severity categories, and tabulates how much the
#       three measures agree and how they disagree.
# WHY:  This is where the paper's central question is operationalized: how many
#       tracts each measure labels a desert, and how sensitive that label is to
#       the measurement choice. The shared denominator is what makes the counts
#       comparable across measures.
# INPUTS / OUTPUTS: 01_analytic_master_tract + 02_ppr + 02_2sfca_15min +
#       02_e2sfca -> data/analytic/02_deserts_classified.rds
#       (+ summary, categories, agreement, legacy, and QA CSVs).
# KEY:  The binary rule is STRICTLY score < 0.33 (right-open), not <=, proven by
#       an explicit boundary table; +Inf is "Excess Supply", a DEFINED non-desert
#       (FALSE), not missing. The 27 zero-demand tracts keep their continuous
#       scores but are left UNCLASSIFIED (NA category/binary) and excluded from
#       every desert rate. Categories use fixed ordered factor levels, each
#       measure's demand column must be identical to the master, and the legacy
#       comparison is diagnostic only.
#
# Run from the codebase-P01 root after Steps 2.1--2.3:
#   Rscript scripts/02-4_classify_deserts.R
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
    !file.exists(file.path("R", "fct_access.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_access.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_NONZERO_DEMAND <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_TOTAL_CHILDREN <- 294417
# Severity cut points on slots-per-child. Desert is the headline binary
# (< 0.33); the finer categories partition the line as No Access (0),
# Severe Desert (0,0.20), Desert [0.20,0.33), Shortage [0.33,0.50),
# Adequate [0.50,Inf), and Excess Supply (+Inf).
SEVERE_THRESHOLD <- 0.20
DESERT_THRESHOLD <- 0.33
SHORTAGE_THRESHOLD <- 0.50
NUMERIC_TOLERANCE <- 1e-12

MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
PPR_PATH <- p01_path("data", "analytic", "02_ppr.rds")
SFCA_PATH <- p01_path("data", "analytic", "02_2sfca_15min.rds")
E2SFCA_PATH <- p01_path("data", "analytic", "02_e2sfca.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
SUMMARY_PATH <- p01_path("outputs", "tables", "02_desert_summary.csv")
CATEGORY_PATH <- p01_path("outputs", "tables", "02_desert_categories.csv")
AGREEMENT_PATH <- p01_path("outputs", "tables", "02_desert_agreement.csv")
LEGACY_PATH <- p01_path(
  "outputs", "tables", "02_desert_legacy_comparison.csv"
)
QA_PATH <- p01_path("outputs", "tables", "02_desert_qa.csv")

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

assert_key_contract <- function(data, key, expected_ids, label) {
  stop_unless(is.data.frame(data), paste(label, "must be tabular."))
  stop_unless(key %in% names(data), paste(label, "is missing", key, "."))
  observed <- as.character(data[[key]])
  stop_unless(length(observed) == EXPECTED_TRACTS, paste(label, "row count changed."))
  stop_unless(!anyNA(observed) && !anyDuplicated(observed),
              paste(label, "keys are incomplete or duplicated."))
  stop_unless(identical(observed, expected_ids),
              paste(label, "is not in canonical GEOID order."))
  invisible(TRUE)
}

master <- readRDS(MASTER_PATH)
ppr <- readRDS(PPR_PATH)
sfca <- readRDS(SFCA_PATH)
e2sfca <- readRDS(E2SFCA_PATH)

stop_unless(inherits(master, "sf"), "Canonical tract master must be sf.")
stop_unless(sf::st_crs(master)$epsg == 26930L, "Canonical CRS must be EPSG:26930.")
stop_unless(nrow(master) == EXPECTED_TRACTS, "Canonical tract count changed.")
canonical_ids <- as.character(master$GEOID)
stop_unless(!anyNA(canonical_ids) && !anyDuplicated(canonical_ids),
              "Canonical GEOIDs are incomplete or duplicated.")
stop_unless(identical(canonical_ids, sort(canonical_ids)),
              "Canonical tract master is not sorted by GEOID.")

assert_key_contract(ppr, "GEOID", canonical_ids, "PPR input")
assert_key_contract(sfca, "GEOID", canonical_ids, "2SFCA input")
assert_key_contract(e2sfca, "GEOID", canonical_ids, "E2SFCA input")

required_master <- c(
  "GEOID", "tract_name", "county_fips", "county_name", "total_under5E",
  "total_under5M", "cv_under5", "high_cv_flag", "is_zero_demand",
  "urban_rural", "geometry"
)
stop_unless(all(required_master %in% names(master)),
              "Canonical master lacks required classification context.")
stop_unless("PPR" %in% names(ppr), "PPR input lacks PPR.")
stop_unless("A_2SFCA" %in% names(sfca), "2SFCA input lacks A_2SFCA.")
stop_unless("e2sfca" %in% names(e2sfca), "E2SFCA input lacks e2sfca.")

master_tab <- sf::st_drop_geometry(master)
# `eligible` is the shared reporting denominator: the 1,409 nonzero-demand
# tracts. Every desert rate below is computed over exactly these rows, so the
# three measures are compared on identical ground and the 27 zero-demand tracts
# never dilute a rate.
eligible <- !master_tab$is_zero_demand
stop_unless(sum(eligible) == EXPECTED_NONZERO_DEMAND,
              "Nonzero-demand reporting universe changed.")
stop_unless(sum(!eligible) == EXPECTED_ZERO_DEMAND,
              "Zero-demand exclusion count changed.")
stop_unless(sum(master_tab$total_under5E) == EXPECTED_TOTAL_CHILDREN,
              "Statewide under-5 total changed.")
stop_unless(identical(as.numeric(master_tab$total_under5E),
                      as.numeric(sf::st_drop_geometry(ppr)$total_under5E)),
              "PPR demand is not identical to the canonical master.")
stop_unless(identical(as.numeric(master_tab$total_under5E),
                      as.numeric(sf::st_drop_geometry(sfca)$total_under5E)),
              "2SFCA demand is not identical to the canonical master.")

scores <- list(
  ppr = as.numeric(sf::st_drop_geometry(ppr)$PPR),
  `2sfca` = as.numeric(sf::st_drop_geometry(sfca)$A_2SFCA),
  e2sfca = as.numeric(e2sfca$e2sfca)
)
for (method in names(scores)) {
  score <- scores[[method]]
  stop_unless(!any(score[eligible] < 0, na.rm = TRUE),
              paste(method, "contains negative access scores."))
  stop_unless(!anyNA(score[eligible]),
              paste(method, "has undefined scores in the reporting universe."))
}
stop_unless(all(is.na(scores$ppr[!eligible])),
              "PPR must be NA for every zero-demand tract.")

# Boundary proof for the exact, right-open binary and category rules.
boundary_score <- c(0, .Machine$double.eps, 0.20, 0.33 - 1e-12,
                    0.33, 0.50 - 1e-12, 0.50, Inf, NA_real_)
boundary_expected_category <- c(
  "No Access", "Severe Desert", "Desert", "Desert", "Shortage",
  "Shortage", "Adequate", "Excess Supply", NA_character_
)
boundary_expected_binary <- c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE,
                              FALSE, FALSE, NA)
boundary_result <- classify_desert_measure(boundary_score)
add_qa(
  "threshold_category_boundaries",
  paste(boundary_expected_category, collapse = "|"),
  paste(as.character(boundary_result$desert_category), collapse = "|"),
  "exact",
  identical(as.character(boundary_result$desert_category),
            boundary_expected_category),
  "Cuts: 0; (0,.20); [.20,.33); [.33,.50); [.50,Inf); +Inf."
)
add_qa(
  "binary_threshold_exactly_0.33",
  FALSE,
  boundary_result$is_desert[[5L]],
  "exact",
  identical(boundary_result$is_desert[[5L]], FALSE),
  "Binary CAP rule is score < 0.33, not <= 0.33."
)

classifications <- lapply(scores, classify_desert_measure, eligible = eligible)

classified <- master |>
  dplyr::select(dplyr::all_of(required_master)) |>
  dplyr::mutate(
    desert_reporting_eligible = eligible,
    access_ppr = scores$ppr,
    access_2sfca = scores$`2sfca`,
    access_e2sfca = scores$e2sfca,
    desert_category_ppr = classifications$ppr$desert_category,
    desert_category_2sfca = classifications$`2sfca`$desert_category,
    desert_category_e2sfca = classifications$e2sfca$desert_category,
    is_desert_ppr = classifications$ppr$is_desert,
    is_desert_2sfca = classifications$`2sfca`$is_desert,
    is_desert_e2sfca = classifications$e2sfca$is_desert,
    is_no_access_ppr = classifications$ppr$is_no_access,
    is_no_access_2sfca = classifications$`2sfca`$is_no_access,
    is_no_access_e2sfca = classifications$e2sfca$is_no_access,
    n_methods_desert = dplyr::if_else(
      .data$desert_reporting_eligible,
      as.integer(.data$is_desert_ppr) + as.integer(.data$is_desert_2sfca) +
        as.integer(.data$is_desert_e2sfca),
      NA_integer_
    ),
    all_agree_desert = dplyr::if_else(
      .data$desert_reporting_eligible,
      .data$is_desert_ppr == .data$is_desert_2sfca &
        .data$is_desert_2sfca == .data$is_desert_e2sfca,
      NA
    ),
    agreement_category = factor(
      dplyr::case_when(
        !.data$desert_reporting_eligible ~ NA_character_,
        .data$n_methods_desert == 0L ~ "All: Not Desert",
        .data$n_methods_desert == 1L ~ "1 of 3: Desert",
        .data$n_methods_desert == 2L ~ "2 of 3: Desert",
        .data$n_methods_desert == 3L ~ "All: Desert"
      ),
      levels = c(
        "All: Not Desert", "1 of 3: Desert", "2 of 3: Desert",
        "All: Desert"
      ),
      ordered = TRUE
    ),
    disagree_pattern = factor(
      dplyr::case_when(
        !.data$desert_reporting_eligible ~ NA_character_,
        .data$all_agree_desert ~ "Agreement",
        .data$is_desert_ppr & !.data$is_desert_2sfca &
          !.data$is_desert_e2sfca ~ "PPR only",
        !.data$is_desert_ppr & .data$is_desert_2sfca &
          .data$is_desert_e2sfca ~ "2SFCA+E2SFCA only",
        .data$is_desert_ppr & .data$is_desert_2sfca &
          !.data$is_desert_e2sfca ~ "PPR+2SFCA only",
        .data$is_desert_ppr & !.data$is_desert_2sfca &
          .data$is_desert_e2sfca ~ "PPR+E2SFCA only",
        !.data$is_desert_ppr & .data$is_desert_2sfca &
          !.data$is_desert_e2sfca ~ "2SFCA only",
        !.data$is_desert_ppr & !.data$is_desert_2sfca &
          .data$is_desert_e2sfca ~ "E2SFCA only"
      ),
      levels = c(
        "Agreement", "PPR only", "2SFCA+E2SFCA only",
        "PPR+2SFCA only", "PPR+E2SFCA only", "2SFCA only",
        "E2SFCA only"
      )
    )
  )

# Long representation supports method-consistent summaries without silently
# changing the denominator or treating excluded zero-demand rows as non-deserts.
classified_tab <- sf::st_drop_geometry(classified)
method_long <- dplyr::bind_rows(lapply(names(scores), function(method) {
  method_score <- scores[[method]]
  method_classification <- classifications[[method]]
  tibble::tibble(
    GEOID = canonical_ids,
    method = method,
    total_under5E = master_tab$total_under5E,
    eligible = eligible,
    score = method_score,
    is_desert = method_classification$is_desert,
    category = method_classification$desert_category
  )
}))

desert_summary <- method_long |>
  dplyr::filter(.data$eligible) |>
  dplyr::group_by(.data$method) |>
  dplyr::summarise(
    n_all_tracts = EXPECTED_TRACTS,
    n_zero_demand_excluded = EXPECTED_ZERO_DEMAND,
    n_eligible_tracts = dplyr::n(),
    n_desert_tracts = sum(.data$is_desert),
    desert_tract_pct = 100 * mean(.data$is_desert),
    children_in_desert_tracts = sum(.data$total_under5E[.data$is_desert]),
    total_children = sum(.data$total_under5E),
    desert_children_pct = 100 * .data$children_in_desert_tracts /
      .data$total_children,
    n_no_access_tracts = sum(.data$category == "No Access"),
    mean_access = mean(.data$score),
    median_access = stats::median(.data$score),
    threshold = DESERT_THRESHOLD,
    binary_rule = "score < 0.33",
    .groups = "drop"
  ) |>
  dplyr::mutate(
    method = factor(.data$method, levels = c("ppr", "2sfca", "e2sfca"))
  ) |>
  dplyr::arrange(.data$method) |>
  dplyr::mutate(method = as.character(.data$method))

desert_categories <- method_long |>
  dplyr::filter(.data$eligible) |>
  dplyr::mutate(category = factor(
    as.character(.data$category), levels = P01_DESERT_LEVELS, ordered = TRUE
  )) |>
  dplyr::group_by(.data$method, .data$category, .drop = FALSE) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    tract_pct = 100 * dplyr::n() / EXPECTED_NONZERO_DEMAND,
    children = sum(.data$total_under5E),
    child_pct = 100 * sum(.data$total_under5E) / EXPECTED_TOTAL_CHILDREN,
    .groups = "drop"
  ) |>
  dplyr::mutate(
    method = factor(.data$method, levels = c("ppr", "2sfca", "e2sfca"))
  ) |>
  dplyr::arrange(.data$method, .data$category) |>
  dplyr::mutate(method = as.character(.data$method))

desert_agreement <- classified_tab |>
  dplyr::filter(.data$desert_reporting_eligible) |>
  dplyr::group_by(.data$agreement_category, .data$disagree_pattern,
                  .drop = FALSE) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    tract_pct = 100 * dplyr::n() / EXPECTED_NONZERO_DEMAND,
    children = sum(.data$total_under5E),
    child_pct = 100 * sum(.data$total_under5E) / EXPECTED_TOTAL_CHILDREN,
    .groups = "drop"
  ) |>
  dplyr::filter(.data$n_tracts > 0L) |>
  dplyr::arrange(.data$agreement_category, .data$disagree_pattern)

# Read-only legacy comparison. Fresh values are authoritative; this diagnostic
# quantifies the combined effects of corrected demand, routed OD, package FCA,
# and explicit common-universe rules.
legacy_comparison <- tibble::tibble(
  method = character(), n_common_nonzero_demand = integer(),
  fresh_desert_tracts = integer(), legacy_desert_tracts = integer(),
  desert_status_agreement_pct = double(), score_pearson_r = double(),
  score_spearman_rho = double(), fresh_mean = double(), legacy_mean = double(),
  mean_difference = double(), diagnostic_only = logical(), note = character()
)
if (file.exists(PATH_PAPER1_CLASSIFIED)) {
  legacy <- readRDS(PATH_PAPER1_CLASSIFIED)
  legacy <- if (inherits(legacy, "sf")) sf::st_drop_geometry(legacy) else legacy
  legacy_maps <- tibble::tribble(
    ~method, ~score_column, ~desert_column,
    "ppr", "PPR", "is_desert_ppr",
    "2sfca", "A_2SFCA", "is_desert_2sfca",
    "e2sfca", "A_E2SFCA", "is_desert_e2sfca"
  )
  legacy_comparison <- dplyr::bind_rows(lapply(seq_len(nrow(legacy_maps)), function(i) {
    method <- legacy_maps$method[[i]]
    score_column <- legacy_maps$score_column[[i]]
    desert_column <- legacy_maps$desert_column[[i]]
    stop_unless(all(c("GEOID", score_column, desert_column) %in% names(legacy)),
                "Legacy classified asset does not match its expected schema.")
    index <- match(canonical_ids[eligible], as.character(legacy$GEOID))
    stop_unless(!anyNA(index), "Legacy classified asset lacks a canonical GEOID.")
    fresh_score <- scores[[method]][eligible]
    legacy_score <- as.numeric(legacy[[score_column]][index])
    fresh_desert <- classifications[[method]]$is_desert[eligible]
    legacy_desert <- as.logical(legacy[[desert_column]][index])
    finite_pair <- is.finite(fresh_score) & is.finite(legacy_score)
    status_pair <- !is.na(fresh_desert) & !is.na(legacy_desert)
    tibble::tibble(
      method = method,
      n_common_nonzero_demand = length(index),
      fresh_desert_tracts = sum(fresh_desert),
      legacy_desert_tracts = sum(legacy_desert, na.rm = TRUE),
      desert_status_agreement_pct = 100 * mean(
        fresh_desert[status_pair] == legacy_desert[status_pair]
      ),
      score_pearson_r = stats::cor(
        fresh_score[finite_pair], legacy_score[finite_pair]
      ),
      score_spearman_rho = stats::cor(
        fresh_score[finite_pair], legacy_score[finite_pair], method = "spearman"
      ),
      fresh_mean = mean(fresh_score[finite_pair]),
      legacy_mean = mean(legacy_score[finite_pair]),
      mean_difference = mean(fresh_score[finite_pair] - legacy_score[finite_pair]),
      diagnostic_only = TRUE,
      note = paste0(
        "Legacy hand-rolled/unpinned-vintage result is diagnostic only; fresh ",
        "routed/package-backed measure and 1,409-tract denominator are primary."
      )
    )
  }))
}

# Structural, denominator, category, threshold, geometry, and disclosure gates.
category_columns <- paste0("desert_category_", c("ppr", "2sfca", "e2sfca"))
binary_columns <- paste0("is_desert_", c("ppr", "2sfca", "e2sfca"))
score_columns <- paste0("access_", c("ppr", "2sfca", "e2sfca"))
add_qa("output_row_count", EXPECTED_TRACTS, nrow(classified), "exact",
       nrow(classified) == EXPECTED_TRACTS)
add_qa("output_unique_geoids", EXPECTED_TRACTS,
       dplyr::n_distinct(classified$GEOID), "exact",
       dplyr::n_distinct(classified$GEOID) == EXPECTED_TRACTS)
add_qa("canonical_geoid_order", TRUE,
       identical(classified$GEOID, canonical_ids), "exact",
       identical(classified$GEOID, canonical_ids))
add_qa("canonical_crs", 26930L, sf::st_crs(classified)$epsg, "exact",
       sf::st_crs(classified)$epsg == 26930L)
add_qa("reporting_denominator", EXPECTED_NONZERO_DEMAND,
       sum(classified$desert_reporting_eligible), "exact",
       sum(classified$desert_reporting_eligible) == EXPECTED_NONZERO_DEMAND,
       "All methods use nonzero-demand tracts; scores remain stored for all rows.")
add_qa("zero_demand_exclusions", EXPECTED_ZERO_DEMAND,
       sum(!classified$desert_reporting_eligible), "exact",
       sum(!classified$desert_reporting_eligible) == EXPECTED_ZERO_DEMAND)
add_qa("eligible_classifications_complete", 0L,
       sum(is.na(classified_tab[eligible, c(category_columns, binary_columns)])),
       "exact",
       sum(is.na(classified_tab[eligible, c(category_columns, binary_columns)])) == 0L)
add_qa("excluded_classifications_all_na", 6L * EXPECTED_ZERO_DEMAND,
       sum(is.na(classified_tab[!eligible, c(category_columns, binary_columns)])),
       "exact",
       sum(is.na(classified_tab[!eligible, c(category_columns, binary_columns)])) ==
         6L * EXPECTED_ZERO_DEMAND)

for (method in c("ppr", "2sfca", "e2sfca")) {
  score <- classified_tab[[paste0("access_", method)]]
  category <- classified_tab[[paste0("desert_category_", method)]]
  binary <- classified_tab[[paste0("is_desert_", method)]]
  expected_binary <- score < DESERT_THRESHOLD
  # +Inf is Excess Supply and therefore a defined non-desert (FALSE).
  # Only ineligible or missing scores have undefined binary classification.
  expected_binary[!eligible | is.na(score)] <- NA
  add_qa(
    paste0(method, "_binary_rule_consistency"), TRUE,
    identical(binary, expected_binary), "exact",
    identical(binary, expected_binary),
    "Exact rule among eligible tracts: score < 0.33; +Inf is FALSE."
  )
  add_qa(
    paste0(method, "_category_factor_levels"),
    paste(P01_DESERT_LEVELS, collapse = "|"),
    paste(levels(category), collapse = "|"), "exact",
    identical(levels(category), P01_DESERT_LEVELS)
  )
}

pii_pattern <- paste(
  c("facility_name", "program_name", "address", "street", "phone", "email",
    "director", "owner", "contact", "license_number", "person"),
  collapse = "|"
)
pii_fields <- names(classified)[
  grepl(pii_pattern, names(classified), ignore.case = TRUE)
]
add_qa("pii_like_output_columns", 0L, length(pii_fields), "exact",
       length(pii_fields) == 0L,
       if (length(pii_fields)) paste(pii_fields, collapse = "|") else
         "Classification output contains tract aggregates only.")

add_qa("summary_methods", "ppr|2sfca|e2sfca",
       paste(desert_summary$method, collapse = "|"), "exact",
       identical(desert_summary$method, c("ppr", "2sfca", "e2sfca")))
add_qa("category_counts_sum_per_method", EXPECTED_NONZERO_DEMAND,
       paste(tapply(desert_categories$n_tracts, desert_categories$method, sum),
             collapse = "|"), "exact",
       all(tapply(desert_categories$n_tracts, desert_categories$method, sum) ==
             EXPECTED_NONZERO_DEMAND))
add_qa("agreement_counts_sum", EXPECTED_NONZERO_DEMAND,
       sum(desert_agreement$n_tracts), "exact",
       sum(desert_agreement$n_tracts) == EXPECTED_NONZERO_DEMAND)

# Aggregate gate: every accumulated QA row (boundary rules, denominator counts,
# per-method binary consistency, factor levels, PII scan, category/agreement
# totals) must pass, or classification aborts naming the failed checks.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), paste(
  "Step 2.4 QA failed:", paste(qa$check_id[!qa$passed], collapse = ", ")
))

stop_unless(identical(classified$GEOID, canonical_ids),
              "Output order changed before persistence.")
stop_unless(identical(sf::st_geometry(classified), sf::st_geometry(master)),
              "Output geometry is not the canonical tract geometry.")

atomic_save_rds(classified, OUTPUT_PATH)
atomic_write_csv(desert_summary, SUMMARY_PATH)
atomic_write_csv(desert_categories, CATEGORY_PATH)
atomic_write_csv(desert_agreement, AGREEMENT_PATH)
atomic_write_csv(legacy_comparison, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

output_paths <- c(
  OUTPUT_PATH, SUMMARY_PATH, CATEGORY_PATH, AGREEMENT_PATH, LEGACY_PATH, QA_PATH
)
cat(
  "Step 2.4 complete: ", EXPECTED_NONZERO_DEMAND,
  " nonzero-demand tracts classified across three methods; ",
  EXPECTED_ZERO_DEMAND, " zero-demand tracts retained with NA classes.\n",
  sep = ""
)
print(desert_summary[, c(
  "method", "n_desert_tracts", "desert_tract_pct",
  "children_in_desert_tracts", "desert_children_pct"
)])
cat("Output MD5: ", paste(unname(tools::md5sum(output_paths)), collapse = ", "),
    "\n", sep = "")
