#!/usr/bin/env Rscript

# Step 4.1 — Continuous correlation and binary desert-status agreement
#
# WHAT: Compares the three access measures continuously (Pearson r, Spearman
#       rho) and as binary desert labels (pairwise Cohen's kappa, three-method
#       Fleiss' kappa), with a joint-tract bootstrap for every confidence band.
# WHY:  This is the study's central question -- how much desert geography is a
#       measurement artifact. Headlines: PPR vs E2SFCA r=0.127, kappa=0.451;
#       2SFCA vs E2SFCA r=0.962, kappa=0.828; three-method Fleiss kappa=0.556.
# INPUTS / OUTPUTS:
#   in : data/analytic/02_deserts_classified.rds (1,436 tracts; 1,409 eligible)
#   out: data/analytic/04_agreement.rds + outputs/tables/04_agreement_*.csv
# KEY:  kappa is observed agreement corrected for the agreement expected by
#       chance (0 = chance-level, 1 = perfect). Every manually coded statistic is
#       cross-checked against the irr package in the QA block. The 2,000-replicate
#       bootstrap resamples TRACTS (not method cells) jointly -- all measures are
#       recomputed on the same resampled tracts, preserving within-tract
#       dependence -- and each CI is the 2.5th-97.5th percentile band. Legacy
#       Paper 1 correlations are diagnostic only.
#
# Run from the codebase-P01 root after Step 2.4:
#   Rscript scripts/04-1_correlation_agreement.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "irr", "readr", "sf", "tibble", "tidyr"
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
    !file.exists(file.path("R", "fct_agreement.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_agreement.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
# 2,000 bootstrap replicates under this fixed seed make every reported CI exactly
# reproducible from run to run.
BOOTSTRAP_REPLICATES <- 2000L
BOOTSTRAP_SEED <- 41012026L
NUMERIC_TOLERANCE <- 1e-12

INPUT_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "04_agreement.rds")
CORRELATION_PATH <- p01_path("outputs", "tables", "04_agreement_correlations.csv")
PAIRWISE_PATH <- p01_path("outputs", "tables", "04_agreement_pairwise.csv")
FLEISS_PATH <- p01_path("outputs", "tables", "04_agreement_fleiss.csv")
CONFUSION_PATH <- p01_path("outputs", "tables", "04_agreement_confusion.csv")
LEGACY_PATH <- p01_path("outputs", "tables", "04_agreement_legacy_diagnostic.csv")
QA_PATH <- p01_path("outputs", "tables", "04_agreement_qa.csv")

# Atomic writers: write to a temp file then rename, so an interrupted run cannot
# leave a half-written agreement artifact behind.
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

# Load the classified tracts and gate class, count, CRS, required fields, GEOID
# order, and the eligible universe before anything is computed.
classified <- readRDS(INPUT_PATH)
stop_unless(inherits(classified, "sf"), "Step 2.4 input must be sf.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Canonical tract count changed.")
stop_unless(sf::st_crs(classified)$epsg == 26930L, "Canonical CRS changed.")

required_columns <- c(
  "GEOID", "desert_reporting_eligible",
  "access_ppr", "access_2sfca", "access_e2sfca",
  "is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca"
)
stop_unless(
  all(required_columns %in% names(classified)),
  "Step 2.4 input lacks required agreement fields."
)

tab <- sf::st_drop_geometry(classified)
stop_unless(!anyNA(tab$GEOID) && !anyDuplicated(tab$GEOID),
            "Canonical GEOIDs are incomplete or duplicated.")
stop_unless(identical(as.character(tab$GEOID), sort(as.character(tab$GEOID))),
            "Canonical GEOID order changed.")
eligible <- tab$desert_reporting_eligible %in% TRUE
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE,
            "Nonzero-demand reporting universe changed.")

# Restrict to the 1,409 eligible tracts, then split into continuous access
# scores and binary desert ratings -- one column per method, aligned row-for-row
# so the two views describe the same tracts in the same order.
score_names <- c("PPR", "2SFCA", "E2SFCA")
scores <- as.data.frame(tab[eligible, c(
  "access_ppr", "access_2sfca", "access_e2sfca"
)])
names(scores) <- score_names
ratings <- as.data.frame(tab[eligible, c(
  "is_desert_ppr", "is_desert_2sfca", "is_desert_e2sfca"
)])
names(ratings) <- score_names

stop_unless(all(vapply(scores, function(x) all(is.finite(x)), logical(1))),
            "Eligible continuous measures must all be finite.")
stop_unless(all(vapply(scores, function(x) length(unique(x)) > 1L, logical(1))),
            "Every continuous measure must vary in the reporting universe.")
stop_unless(all(vapply(ratings, function(x) !anyNA(x), logical(1))),
            "Eligible binary ratings must be complete.")
stop_unless(all(vapply(ratings, function(x) length(unique(x)) == 2L, logical(1))),
            "Every binary rating must contain both categories.")

pairs <- list(c("PPR", "2SFCA"), c("PPR", "E2SFCA"), c("2SFCA", "E2SFCA"))
pair_id <- vapply(pairs, paste, collapse = "__", FUN.VALUE = character(1))

# Continuous agreement. Pearson measures linear co-movement; Spearman measures
# rank co-movement and is robust to the heavy right tail of the access scores.
pearson_matrix <- stats::cor(scores, method = "pearson")
spearman_matrix <- stats::cor(scores, method = "spearman")

# Binary agreement per method pair. pair_agreement_manual returns the 2x2
# confusion cells, raw agreement, and Cohen's kappa; irr::kappa2 recomputes kappa
# independently, and the two must match to numeric tolerance (QA gate below).
pairwise_rows <- lapply(seq_along(pairs), function(i) {
  first <- pairs[[i]][1L]
  second <- pairs[[i]][2L]
  components <- pair_agreement_manual(ratings[[first]], ratings[[second]])
  package_fit <- irr::kappa2(
    data.frame(ratings[[first]], ratings[[second]]),
    weight = "unweighted"
  )
  tibble::tibble(
    pair = pair_id[[i]],
    method_1 = first,
    method_2 = second,
    n = as.integer(components[["n"]]),
    both_not_desert = as.integer(components[["both_not_desert"]]),
    method_2_only = as.integer(components[["first_only"]]),
    method_1_only = as.integer(components[["second_only"]]),
    both_desert = as.integer(components[["both_desert"]]),
    raw_agreement = components[["raw_agreement"]],
    expected_agreement = components[["expected_agreement"]],
    cohen_kappa = components[["cohen_kappa"]],
    package_cohen_kappa = unname(package_fit$value),
    prevalence_index = components[["prevalence_index"]],
    bias_index = components[["bias_index"]]
  )
}) |>
  dplyr::bind_rows()

# Fleiss' kappa extends chance-corrected agreement to more than two raters -- here
# the three methods jointly rating each tract. Conger's exact kappa is retained
# as a labeled diagnostic, not the primary statistic.
fleiss_components <- fleiss_components_manual(ratings)
fleiss_package <- irr::kappam.fleiss(ratings, exact = FALSE, detail = TRUE)
conger_package <- irr::kappam.fleiss(ratings, exact = TRUE, detail = FALSE)

# Nonparametric tract bootstrap. All measures are recomputed jointly on the
# same sampled tracts, preserving their within-tract dependence.
bootstrap_columns <- c(
  paste0("pearson__", pair_id),
  paste0("spearman__", pair_id),
  paste0("kappa__", pair_id),
  paste0("agreement__", pair_id),
  "fleiss"
)
bootstrap <- matrix(
  NA_real_,
  nrow = BOOTSTRAP_REPLICATES,
  ncol = length(bootstrap_columns),
  dimnames = list(NULL, bootstrap_columns)
)
# Pin the RNG kind as well as the seed so the resampled tract indices -- and
# therefore every bootstrap CI -- are identical across machines and R versions.
set.seed(
  BOOTSTRAP_SEED,
  kind = "Mersenne-Twister",
  normal.kind = "Inversion",
  sample.kind = "Rejection"
)
for (b in seq_len(BOOTSTRAP_REPLICATES)) {
  index <- sample.int(EXPECTED_ELIGIBLE, EXPECTED_ELIGIBLE, replace = TRUE)
  sampled_scores <- scores[index, , drop = FALSE]
  sampled_ratings <- ratings[index, , drop = FALSE]
  for (i in seq_along(pairs)) {
    first <- pairs[[i]][1L]
    second <- pairs[[i]][2L]
    bootstrap[b, paste0("pearson__", pair_id[[i]])] <- safe_cor(
      sampled_scores[[first]], sampled_scores[[second]], "pearson"
    )
    bootstrap[b, paste0("spearman__", pair_id[[i]])] <- safe_cor(
      sampled_scores[[first]], sampled_scores[[second]], "spearman"
    )
    agreement <- pair_agreement_manual(
      sampled_ratings[[first]], sampled_ratings[[second]]
    )
    bootstrap[b, paste0("kappa__", pair_id[[i]])] <-
      agreement[["cohen_kappa"]]
    bootstrap[b, paste0("agreement__", pair_id[[i]])] <-
      agreement[["raw_agreement"]]
  }
  bootstrap[b, "fleiss"] <- fleiss_kappa_manual(sampled_ratings)
}

# Assemble the correlation table: the point estimate is the full-sample r/rho,
# while ci_low/ci_high are the 2.5th and 97.5th percentiles of the same pair's
# bootstrap distribution.
correlation_rows <- lapply(seq_along(pairs), function(i) {
  first <- pairs[[i]][1L]
  second <- pairs[[i]][2L]
  dplyr::bind_rows(lapply(c("pearson", "spearman"), function(kind) {
    estimates <- bootstrap[, paste0(kind, "__", pair_id[[i]])]
    ci <- percentile_ci(estimates)
    tibble::tibble(
      pair = pair_id[[i]],
      method_1 = first,
      method_2 = second,
      correlation = kind,
      n = EXPECTED_ELIGIBLE,
      estimate = if (kind == "pearson") {
        pearson_matrix[first, second]
      } else {
        spearman_matrix[first, second]
      },
      ci_low = unname(ci[["low"]]),
      ci_high = unname(ci[["high"]]),
      ci_method = paste0(
        "nonparametric percentile bootstrap, B=", BOOTSTRAP_REPLICATES
      )
    )
  }))
}) |>
  dplyr::bind_rows()

pairwise_rows <- pairwise_rows |>
  dplyr::rowwise() |>
  dplyr::mutate(
    kappa_ci_low = percentile_ci(
      bootstrap[, paste0("kappa__", .data$pair)]
    )[["low"]],
    kappa_ci_high = percentile_ci(
      bootstrap[, paste0("kappa__", .data$pair)]
    )[["high"]],
    agreement_ci_low = percentile_ci(
      bootstrap[, paste0("agreement__", .data$pair)]
    )[["low"]],
    agreement_ci_high = percentile_ci(
      bootstrap[, paste0("agreement__", .data$pair)]
    )[["high"]],
    ci_method = paste0(
      "nonparametric percentile bootstrap, B=", BOOTSTRAP_REPLICATES
    )
  ) |>
  dplyr::ungroup()

fleiss_ci <- percentile_ci(bootstrap[, "fleiss"])
fleiss_row <- tibble::tibble(
  n_subjects = as.integer(fleiss_components[["n_subjects"]]),
  n_raters = as.integer(fleiss_components[["n_raters"]]),
  observed_agreement = fleiss_components[["observed_agreement"]],
  expected_agreement = fleiss_components[["expected_agreement"]],
  fleiss_kappa = fleiss_components[["fleiss_kappa"]],
  package_fleiss_kappa = unname(fleiss_package$value),
  package_conger_exact_kappa_diagnostic = unname(conger_package$value),
  prevalence_desert_ratings = fleiss_components[["prevalence_desert_ratings"]],
  ci_low = unname(fleiss_ci[["low"]]),
  ci_high = unname(fleiss_ci[["high"]]),
  ci_method = paste0(
    "nonparametric percentile bootstrap, B=", BOOTSTRAP_REPLICATES
  )
)

confusion_rows <- pairwise_rows |>
  dplyr::select(
    "pair", "method_1", "method_2", "both_not_desert",
    "method_2_only", "method_1_only", "both_desert"
  ) |>
  tidyr::pivot_longer(
    cols = c(
      "both_not_desert", "method_2_only", "method_1_only", "both_desert"
    ),
    names_to = "cell",
    values_to = "n"
  ) |>
  dplyr::mutate(
    method_1_desert = .data$cell %in% c("method_1_only", "both_desert"),
    method_2_desert = .data$cell %in% c("method_2_only", "both_desert"),
    percent = .data$n / EXPECTED_ELIGIBLE
  )

# Frozen Paper 1 values are diagnostic comparisons only, never targets.
legacy_rows <- tibble::tibble()
if (file.exists(PATH_PAPER1_METHOD_CORRELATIONS)) {
  legacy <- readRDS(PATH_PAPER1_METHOD_CORRELATIONS)
  legacy_names <- c(PPR = "PPR", `2SFCA` = "A_2SFCA", E2SFCA = "A_E2SFCA")
  legacy_rows <- lapply(seq_along(pairs), function(i) {
    first <- pairs[[i]][1L]
    second <- pairs[[i]][2L]
    dplyr::bind_rows(lapply(c("pearson", "spearman"), function(kind) {
      matrix_legacy <- as.matrix(legacy[[kind]])
      estimate_legacy <- matrix_legacy[
        match(legacy_names[[first]], rownames(matrix_legacy)),
        match(legacy_names[[second]], colnames(matrix_legacy))
      ]
      estimate_fresh <- if (kind == "pearson") {
        pearson_matrix[first, second]
      } else {
        spearman_matrix[first, second]
      }
      tibble::tibble(
        pair = pair_id[[i]],
        correlation = kind,
        fresh_estimate = estimate_fresh,
        legacy_estimate = estimate_legacy,
        fresh_minus_legacy = estimate_fresh - estimate_legacy,
        interpretation = "diagnostic_only_different_inputs_and_routing"
      )
    }))
  }) |>
    dplyr::bind_rows()
}

add_qa("canonical_tracts", EXPECTED_TRACTS, nrow(tab), "exact",
       nrow(tab) == EXPECTED_TRACTS)
add_qa("eligible_tracts", EXPECTED_ELIGIBLE, nrow(scores), "exact",
       nrow(scores) == EXPECTED_ELIGIBLE)
add_qa("eligible_score_missing", 0, sum(!is.finite(as.matrix(scores))), "exact",
       sum(!is.finite(as.matrix(scores))) == 0L)
add_qa("eligible_rating_missing", 0, sum(is.na(as.matrix(ratings))), "exact",
       sum(is.na(as.matrix(ratings))) == 0L)
add_qa(
  "cohen_manual_equals_irr",
  0,
  max(abs(pairwise_rows$cohen_kappa - pairwise_rows$package_cohen_kappa)),
  NUMERIC_TOLERANCE,
  max(abs(pairwise_rows$cohen_kappa - pairwise_rows$package_cohen_kappa)) <
    NUMERIC_TOLERANCE,
  "irr::kappa2 with unweighted nominal ratings."
)
add_qa(
  "fleiss_manual_equals_irr",
  0,
  abs(fleiss_row$fleiss_kappa - fleiss_row$package_fleiss_kappa),
  NUMERIC_TOLERANCE,
  abs(fleiss_row$fleiss_kappa - fleiss_row$package_fleiss_kappa) <
    NUMERIC_TOLERANCE,
  paste(
    "Primary is Fleiss (1971), irr exact=FALSE; Conger exact is retained",
    "as a labeled diagnostic and is not substituted."
  )
)
add_qa(
  "pairwise_counts_sum_to_n",
  EXPECTED_ELIGIBLE,
  paste(
    pairwise_rows$both_not_desert + pairwise_rows$method_2_only +
      pairwise_rows$method_1_only + pairwise_rows$both_desert,
    collapse = "|"
  ),
  "exact",
  all(
    pairwise_rows$both_not_desert + pairwise_rows$method_2_only +
      pairwise_rows$method_1_only + pairwise_rows$both_desert ==
      EXPECTED_ELIGIBLE
  )
)
add_qa(
  "bootstrap_finite",
  nrow(bootstrap) * ncol(bootstrap),
  sum(is.finite(bootstrap)),
  "exact",
  all(is.finite(bootstrap)),
  paste("Fixed seed", BOOTSTRAP_SEED, "and joint tract resampling.")
)
add_qa(
  "correlation_bounds",
  "[-1,1]",
  paste(range(c(pearson_matrix, spearman_matrix)), collapse = "|"),
  "inclusive",
  all(abs(c(pearson_matrix, spearman_matrix)) <= 1 + NUMERIC_TOLERANCE)
)
add_qa(
  "agreement_bounds",
  "raw:[0,1]; kappa:[-1,1]",
  paste(
    range(c(pairwise_rows$raw_agreement, pairwise_rows$cohen_kappa,
            fleiss_row$fleiss_kappa)),
    collapse = "|"
  ),
  "inclusive",
  all(pairwise_rows$raw_agreement >= 0 & pairwise_rows$raw_agreement <= 1) &&
    all(abs(c(pairwise_rows$cohen_kappa, fleiss_row$fleiss_kappa)) <= 1)
)
# Fail-closed gate: abort before writing any output if any QA row failed. Two of
# these rows verify the manual kappa/Fleiss values equal the irr package's.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "One or more Step 4.1 QA checks failed.")

result <- list(
  metadata = list(
    reporting_universe = "tracts with total_under5E > 0",
    n_tracts_total = EXPECTED_TRACTS,
    n_tracts_eligible = EXPECTED_ELIGIBLE,
    binary_desert_rule = "access score < 0.33",
    bootstrap_replicates = BOOTSTRAP_REPLICATES,
    bootstrap_seed = BOOTSTRAP_SEED,
    source_sha256 = digest::digest(file = INPUT_PATH, algo = "sha256")
  ),
  pearson_matrix = pearson_matrix,
  spearman_matrix = spearman_matrix,
  correlations = correlation_rows,
  pairwise_agreement = pairwise_rows,
  fleiss_agreement = fleiss_row,
  confusion_cells = confusion_rows,
  legacy_diagnostic = legacy_rows,
  qa = qa
)

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(CORRELATION_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(result, OUTPUT_PATH)
atomic_write_csv(correlation_rows, CORRELATION_PATH)
atomic_write_csv(pairwise_rows, PAIRWISE_PATH)
atomic_write_csv(fleiss_row, FLEISS_PATH)
atomic_write_csv(confusion_rows, CONFUSION_PATH)
atomic_write_csv(legacy_rows, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

message("Step 4.1 complete.")
message("Eligible tracts: ", EXPECTED_ELIGIBLE)
message(
  "Pearson PPR--E2SFCA: ",
  format(pearson_matrix["PPR", "E2SFCA"], digits = 8)
)
message(
  "Cohen kappa PPR--E2SFCA: ",
  format(pairwise_rows$cohen_kappa[pairwise_rows$pair == "PPR__E2SFCA"],
         digits = 8)
)
message(
  "Cohen kappa 2SFCA--E2SFCA: ",
  format(pairwise_rows$cohen_kappa[pairwise_rows$pair == "2SFCA__E2SFCA"],
         digits = 8)
)
message("Fleiss kappa: ", format(fleiss_row$fleiss_kappa, digits = 8))
message("Output SHA-256: ", digest::digest(file = OUTPUT_PATH, algo = "sha256"))
