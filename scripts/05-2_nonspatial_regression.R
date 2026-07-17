#!/usr/bin/env Rscript

# ============================================================================
# Step 5.2 — Nonspatial nested regressions for E2SFCA access and desert status
#
# WHAT: On ONE shared 1,397-tract complete-case sample, fits nested models:
#       geography-only (3 predictors) vs full (adds the 12 ACS SES predictors),
#       for both a linear outcome (OLS on log(1+E2SFCA)) and a binary outcome
#       (logistic on desert status). Reports HC3-robust coefficients on
#       standardized predictors, fit statistics (R2, AUC, Brier, Tjur/McFadden),
#       collinearity (VIF), nested block tests, and decile calibration.
# WHY:  Answers "how much does tract socioeconomic composition explain about
#       access beyond geography?" R2 rises 0.382 -> 0.449 and logistic AUC
#       0.835 -> 0.863. This is the paper's core non-spatial regression evidence.
# INPUTS / OUTPUTS:
#       05_bivariate.rds + 01_covariates_tracts.rds + 02_deserts_classified.rds
#       ->  05_nonspatial_models.rds and outputs/tables/05_nonspatial_*.csv.
# KEY:  (1) N = 1,397 = 1,409 nonzero-demand tracts minus 12 with a missing
#       model covariate; using ONE frozen complete-case frame is what makes the
#       nested geo-vs-full comparison strictly valid. (2) Geography VIF is high
#       by construction (area, density, urban overlap are collinear) -- this is
#       reported and interpreted jointly, not "fixed" by dropping variables.
#       (3) The joint all-12 low-CV refit is deliberately NOT fit (only 21
#       tracts qualify -- too few for 15 predictors). (4) log(1+access) is the
#       primary outcome; raw-scale OLS is a sensitivity. (5) Input SHA-256 pins
#       tie this build to the exact Step 5.1 artifacts.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 5.2: prespecified nonspatial nested regressions for E2SFCA access
# and E2SFCA desert status.
#
# Run from the codebase-P01 root after Step 5.1:
#   Rscript scripts/05-2_nonspatial_regression.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "pROC", "readr", "sandwich", "sf", "tibble"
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
    !file.exists(file.path("R", "fct_nonspatial_models.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_nonspatial_models.R"))

# Frozen universe sizes the QA gates enforce: 1,436 all tracts -> 1,409 with
# positive demand -> 1,397 complete-case regression sample, of which exactly 686
# are E2SFCA deserts. These numbers must not move in a reproduction.
EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_MODEL_N <- 1397L
EXPECTED_DESERT_N <- 686L
NUMERIC_TOLERANCE <- 1e-10

BIVARIATE_PATH <- p01_path("data", "analytic", "05_bivariate.rds")
COVARIATE_PATH <- p01_path("data", "analytic", "01_covariates_tracts.rds")
CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "05_nonspatial_models.rds")
COEFFICIENT_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_coefficients.csv"
)
SPECIFICATION_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_model_specification.csv"
)
DICTIONARY_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_predictor_dictionary.csv"
)
FIT_PATH <- p01_path("outputs", "tables", "05_nonspatial_model_fit.csv")
COMPARISON_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_nested_comparison.csv"
)
VIF_PATH <- p01_path("outputs", "tables", "05_nonspatial_vif.csv")
COLLINEARITY_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_collinearity.csv"
)
RANK_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_rank_diagnostics.csv"
)
SCALING_PATH <- p01_path("outputs", "tables", "05_nonspatial_scaling.csv")
OUTCOME_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_outcome_diagnostics.csv"
)
COMPLETE_CASE_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_complete_case_audit.csv"
)
CALIBRATION_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_logistic_calibration.csv"
)
QUALITY_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_quality_sensitivity.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "05_nonspatial_legacy_diagnostic.csv"
)
QA_PATH <- p01_path("outputs", "tables", "05_nonspatial_qa.csv")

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

bivariate <- readRDS(BIVARIATE_PATH)
covariates <- readRDS(COVARIATE_PATH)
classified <- readRDS(CLASSIFIED_PATH)
stop_unless(inherits(covariates, "sf") && inherits(classified, "sf"),
            "Canonical covariate and classified inputs must be sf.")
stop_unless(nrow(covariates) == EXPECTED_TRACTS &&
              nrow(classified) == EXPECTED_TRACTS,
            "Canonical tract count changed.")
stop_unless(sf::st_crs(covariates)$epsg == 26930L &&
              sf::st_crs(classified)$epsg == 26930L,
            "Canonical CRS changed.")
stop_unless(
  identical(bivariate$metadata$n_tracts_eligible, EXPECTED_ELIGIBLE),
  "Step 5.1 reporting universe changed."
)

covariate_tab <- sf::st_drop_geometry(covariates)
classified_tab <- sf::st_drop_geometry(classified)
for (object in list(covariate_tab, classified_tab)) {
  stop_unless(!anyNA(object$GEOID) && !anyDuplicated(object$GEOID),
              "A canonical input has missing or duplicated GEOIDs.")
}
stop_unless(
  setequal(as.character(covariate_tab$GEOID), as.character(classified_tab$GEOID)),
  "Canonical tract universes do not match."
)
covariate_tab <- covariate_tab[
  match(classified_tab$GEOID, covariate_tab$GEOID), , drop = FALSE
]
stop_unless(
  identical(as.character(classified_tab$GEOID), sort(as.character(classified_tab$GEOID))),
  "Classified canonical GEOID order changed."
)

# Hash pins: recompute the SHA-256 of each input and confirm it matches the
# hashes Step 5.1 recorded for the same files. This proves the whole chain
# (covariates, classifications, bivariate build) is internally consistent and
# that nobody swapped an upstream artifact between steps.
input_hashes <- c(
  bivariate = digest::digest(file = BIVARIATE_PATH, algo = "sha256"),
  covariates = digest::digest(file = COVARIATE_PATH, algo = "sha256"),
  classified = digest::digest(file = CLASSIFIED_PATH, algo = "sha256")
)
stop_unless(
  identical(
    unname(bivariate$metadata$source_sha256[["covariates"]]),
    unname(input_hashes[["covariates"]])
  ) && identical(
    unname(bivariate$metadata$source_sha256[["classified"]]),
    unname(input_hashes[["classified"]])
  ),
  "Step 5.1 source hashes do not match current canonical inputs."
)

dictionary <- bivariate$variable_dictionary |>
  dplyr::filter(.data$analysis_role == "primary") |>
  dplyr::arrange(.data$variable_order)
stop_unless(nrow(dictionary) == 15L,
            "Step 5.1 primary predictor battery changed.")
geo_variables <- dictionary$variable[dictionary$domain == "geography"]
ses_variables <- dictionary$variable[
  dictionary$domain == "socioeconomic_demographic"
]
stop_unless(length(geo_variables) == 3L && length(ses_variables) == 12L,
            "Expected three geography and twelve SES predictors.")
full_variables <- c(geo_variables, ses_variables)

analysis <- data.frame(
  GEOID = classified_tab$GEOID,
  eligible = classified_tab$desert_reporting_eligible %in% TRUE,
  y_access_raw = as.numeric(classified_tab$access_e2sfca),
  y_desert = as.integer(classified_tab$is_desert_e2sfca),
  stringsAsFactors = FALSE
)
for (i in seq_len(nrow(dictionary))) {
  variable <- dictionary$variable[[i]]
  source_column <- dictionary$estimate_column[[i]]
  stop_unless(source_column %in% names(covariate_tab),
              paste("Missing predictor source column:", source_column))
  source_value <- as.numeric(covariate_tab[[source_column]])
  analysis[[variable]] <- if (variable == "log_population_density_km2") {
    log1p(source_value)
  } else {
    source_value
  }
}

# Build the single shared complete-case sample: a tract is kept only if it is
# demand-eligible, has a finite outcome, and has all 15 predictors observed.
# Both the geography-only and full models are fit on exactly this frame, so any
# fit gain from adding SES cannot be an artifact of a changing sample.
complete_predictors <- stats::complete.cases(analysis[, full_variables]) &
  vapply(seq_len(nrow(analysis)), function(index) {
    all(is.finite(as.numeric(analysis[index, full_variables])))
  }, logical(1))
model_keep <- analysis$eligible & complete_predictors &
  is.finite(analysis$y_access_raw) & !is.na(analysis$y_desert)
stop_unless(sum(analysis$eligible) == EXPECTED_ELIGIBLE,
            "Nonzero-demand reporting universe changed.")
stop_unless(sum(model_keep) == EXPECTED_MODEL_N,
            "Full-battery complete-case model universe changed.")

model_frame_unscaled <- analysis[model_keep, c(
  "GEOID", "y_access_raw", "y_desert", full_variables
), drop = FALSE]
# Primary linear outcome is log(1 + access): access is right-skewed with a
# floor at zero, and log1p is defined at zero, preserves ordering, and tames
# the skew without dropping or winsorizing tracts. Predictors are standardized
# (mean 0, SD 1) so each coefficient reads as "per one SD higher covariate".
model_frame_unscaled$y_access_log1p <- log1p(model_frame_unscaled$y_access_raw)
scaling_result <- standardize_frame(model_frame_unscaled, full_variables)
model_frame <- scaling_result$data

complete_case_audit <- dplyr::bind_rows(
  dplyr::bind_rows(lapply(full_variables, function(variable) {
    complete <- analysis$eligible & is.finite(as.numeric(analysis[[variable]]))
    tibble::tibble(
      scope = "predictor",
      variable = variable,
      n_eligible = EXPECTED_ELIGIBLE,
      n_complete = sum(complete),
      n_excluded = EXPECTED_ELIGIBLE - sum(complete),
      universe_decision = "contributes to shared all-15-predictor complete case"
    )
  })),
  tibble::tibble(
    scope = c("outcome", "outcome", "joint_model", "geography_available"),
    variable = c(
      "access_e2sfca", "is_desert_e2sfca", "all_15_predictors_and_outcomes",
      "three_geography_predictors_before_shared_restriction"
    ),
    n_eligible = EXPECTED_ELIGIBLE,
    n_complete = c(
      sum(analysis$eligible & is.finite(analysis$y_access_raw)),
      sum(analysis$eligible & !is.na(analysis$y_desert)),
      sum(model_keep),
      sum(analysis$eligible & stats::complete.cases(
        analysis[, geo_variables, drop = FALSE]
      ))
    ),
    n_excluded = EXPECTED_ELIGIBLE - c(
      sum(analysis$eligible & is.finite(analysis$y_access_raw)),
      sum(analysis$eligible & !is.na(analysis$y_desert)),
      sum(model_keep),
      sum(analysis$eligible & stats::complete.cases(
        analysis[, geo_variables, drop = FALSE]
      ))
    ),
    universe_decision = c(
      "required outcome", "required outcome",
      "canonical shared universe for every Step 5.2 model",
      "available N shown only; geography models are intentionally restricted to shared N=1397"
    )
  )
)
scaling <- scaling_result$parameters |>
  dplyr::left_join(
    dictionary |>
      dplyr::select("variable", "label", "domain", "unit"),
    by = "variable"
  ) |>
  dplyr::mutate(
    n = nrow(model_frame),
    minimum = vapply(.data$variable, function(variable) {
      min(model_frame[[variable]])
    }, numeric(1)),
    maximum = vapply(.data$variable, function(variable) {
      max(model_frame[[variable]])
    }, numeric(1)),
    scale_interpretation = paste0(
      "Coefficient is per one complete-case SD higher ", .data$label,
      " (SD = ", format(.data$scale, digits = 8), " ", .data$unit, ")."
    )
  )

geo_terms <- paste0("z_", geo_variables)
ses_terms <- paste0("z_", ses_variables)
full_terms <- c(geo_terms, ses_terms)
term_dictionary <- dictionary |>
  dplyr::transmute(
    term = paste0("z_", .data$variable),
    variable = .data$variable,
    label = .data$label,
    domain = .data$domain,
    scale_interpretation = paste0(
      "per one complete-case SD higher ", .data$label
    )
  )

make_formula <- function(outcome, terms) {
  stats::as.formula(
    paste(outcome, "~", paste(terms, collapse = " + ")),
    env = baseenv()
  )
}

# Six prespecified models: log1p-OLS and logistic, each in a geography-only and
# a full (geography + SES) form, plus two raw-scale OLS sensitivities. The
# predictor battery is fixed in advance -- there is no stepwise or data-driven
# variable selection anywhere in this step.
formulas <- list(
  ols_log1p_geo = make_formula("y_access_log1p", geo_terms),
  ols_log1p_full = make_formula("y_access_log1p", full_terms),
  ols_raw_geo_sensitivity = make_formula("y_access_raw", geo_terms),
  ols_raw_full_sensitivity = make_formula("y_access_raw", full_terms),
  logit_geo = make_formula("y_desert", geo_terms),
  logit_full = make_formula("y_desert", full_terms)
)

models <- list(
  ols_log1p_geo = stats::lm(formulas$ols_log1p_geo, data = model_frame),
  ols_log1p_full = stats::lm(formulas$ols_log1p_full, data = model_frame),
  ols_raw_geo_sensitivity = stats::lm(
    formulas$ols_raw_geo_sensitivity, data = model_frame
  ),
  ols_raw_full_sensitivity = stats::lm(
    formulas$ols_raw_full_sensitivity, data = model_frame
  )
)
# Fit the logistic models while capturing (not silencing) any glm warnings, so
# convergence or fitted-probability problems surface in the QA table instead of
# scrolling past. A clean run records zero logistic warnings.
glm_warnings <- list()
fit_logistic <- function(formula, model_id) {
  warnings <- character()
  fit <- withCallingHandlers(
    stats::glm(
      formula, data = model_frame, family = stats::binomial(link = "logit"),
      control = stats::glm.control(epsilon = 1e-10, maxit = 100)
    ),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  glm_warnings[[model_id]] <<- unique(warnings)
  fit
}
models$logit_geo <- fit_logistic(formulas$logit_geo, "logit_geo")
models$logit_full <- fit_logistic(formulas$logit_full, "logit_full")

model_specification <- tibble::tibble(
  model_id = names(models),
  model_role = c(
    "primary_geo", "primary_full", "raw_outcome_sensitivity_geo",
    "raw_outcome_sensitivity_full", "primary_geo", "primary_full"
  ),
  model_family = c(rep("ols", 4L), rep("logistic", 2L)),
  outcome = c(
    rep("log1p(access_e2sfca)", 2L), rep("access_e2sfca_raw", 2L),
    rep("is_desert_e2sfca", 2L)
  ),
  predictor_block = c("geography", "geography_plus_SES", "geography",
                      "geography_plus_SES", "geography", "geography_plus_SES"),
  n_predictors = c(3L, 15L, 3L, 15L, 3L, 15L),
  formula = vapply(formulas, function(formula) {
    paste(deparse(formula, width.cutoff = 500L), collapse = "")
  }, character(1)),
  prespecification = paste(
    "No data-driven selection; 3 Step-5.1 geography predictors are retained",
    "and the full model adds all 12 Step-5.1 ACS SES point estimates."
  )
)

coefficient_rows <- lapply(seq_along(models), function(i) {
  model_id <- names(models)[[i]]
  specification <- model_specification[
    model_specification$model_id == model_id, , drop = FALSE
  ]
  robust_coefficient_table(
    models[[model_id]], model_id, specification$outcome,
    specification$model_family, term_dictionary
  )
})
coefficients <- dplyr::bind_rows(coefficient_rows) |>
  dplyr::left_join(
    model_specification |>
      dplyr::select("model_id", "model_role", "predictor_block"),
    by = "model_id"
  )

logistic_statistics <- dplyr::bind_rows(lapply(
  c("logit_geo", "logit_full"),
  function(model_id) logistic_fit_statistics(
    models[[model_id]], model_id, model_frame$y_desert
  )
))

fit_rows <- lapply(seq_along(models), function(i) {
  model_id <- names(models)[[i]]
  fit <- models[[model_id]]
  specification <- model_specification[
    model_specification$model_id == model_id, , drop = FALSE
  ]
  is_ols <- specification$model_family == "ols"
  logistic_row <- logistic_statistics[
    logistic_statistics$model_id == model_id, , drop = FALSE
  ]
  predicted <- stats::predict(
    fit, type = if (is_ols) "response" else "response"
  )
  data.frame(
    model_id = model_id,
    model_role = specification$model_role,
    model_family = specification$model_family,
    outcome = specification$outcome,
    predictor_block = specification$predictor_block,
    n = stats::nobs(fit),
    n_predictors = specification$n_predictors,
    n_parameters = length(stats::coef(fit)),
    residual_df = stats::df.residual(fit),
    log_likelihood = as.numeric(stats::logLik(fit)),
    aic = stats::AIC(fit),
    bic = stats::BIC(fit),
    r_squared = if (is_ols) summary(fit)$r.squared else NA_real_,
    adjusted_r_squared = if (is_ols) summary(fit)$adj.r.squared else NA_real_,
    rmse = if (is_ols) sqrt(mean(stats::residuals(fit)^2)) else NA_real_,
    auc = if (!is_ols) logistic_row$auc else NA_real_,
    auc_ci_low = if (!is_ols) logistic_row$auc_ci_low else NA_real_,
    auc_ci_high = if (!is_ols) logistic_row$auc_ci_high else NA_real_,
    brier_score = if (!is_ols) logistic_row$brier_score else NA_real_,
    tjur_r2 = if (!is_ols) logistic_row$tjur_r2 else NA_real_,
    mcfadden_r2 = if (!is_ols) logistic_row$mcfadden_r2 else NA_real_,
    calibration_intercept = if (!is_ols) {
      logistic_row$calibration_intercept
    } else NA_real_,
    calibration_slope = if (!is_ols) logistic_row$calibration_slope else NA_real_,
    converged = if (!is_ols) isTRUE(fit$converged) else TRUE,
    boundary = if (!is_ols) isTRUE(fit$boundary) else FALSE,
    iterations = if (!is_ols) fit$iter else NA_integer_,
    warning_count = if (!is_ols) length(glm_warnings[[model_id]]) else 0L,
    warnings = if (!is_ols) paste(glm_warnings[[model_id]], collapse = " | ") else "",
    fitted_min = min(predicted),
    fitted_max = max(predicted),
    max_absolute_coefficient = max(abs(stats::coef(fit))),
    complete_score_separation = if (!is_ols) {
      linear_predictor <- stats::predict(fit, type = "link")
      max(linear_predictor[model_frame$y_desert == 0L]) <
        min(linear_predictor[model_frame$y_desert == 1L])
    } else FALSE,
    events_per_predictor = if (!is_ols) {
      sum(model_frame$y_desert == 1L) / specification$n_predictors
    } else NA_real_,
    stringsAsFactors = FALSE
  )
})
model_fit <- dplyr::bind_rows(fit_rows)

# Variance inflation factor (VIF) measures how much a predictor's coefficient
# variance is inflated by collinearity with the others. The three geography
# terms are structurally related, so VIF >= 10 is expected here; the code flags
# this and keeps them (as prespecified) rather than dropping any -- the geography
# block is interpreted jointly, and its individual coefficients cautiously.
vif <- dplyr::bind_rows(
  design_vif(model_frame, geo_terms, "geography_design"),
  design_vif(model_frame, full_terms, "full_design")
) |>
  dplyr::mutate(
    variable = sub("^z_", "", .data$term),
    label = dictionary$label[match(.data$variable, dictionary$variable)],
    domain = dictionary$domain[match(.data$variable, dictionary$variable)],
    retention_decision = ifelse(
      .data$vif >= 10,
      paste(
        "retained as prespecified; area, population density, and urban overlap",
        "are structurally related; interpret the geography block jointly and",
        "treat individual coefficients as collinearity-sensitive"
      ),
      "retained as prespecified"
    )
  )

correlation_matrix <- stats::cor(model_frame[, full_variables])
correlation_index <- which(
  abs(correlation_matrix) >= 0.70 & upper.tri(correlation_matrix),
  arr.ind = TRUE
)
collinearity <- tibble::tibble(
  variable_1 = rownames(correlation_matrix)[correlation_index[, 1L]],
  variable_2 = colnames(correlation_matrix)[correlation_index[, 2L]],
  correlation = correlation_matrix[correlation_index],
  absolute_correlation = abs(.data$correlation),
  status = "high_pairwise_correlation",
  handling = paste(
    "No data-driven deletion; report VIF and joint nested block tests;",
    "individual coefficients are descriptive and collinearity-sensitive."
  )
) |>
  dplyr::arrange(dplyr::desc(.data$absolute_correlation))

rank_diagnostics <- dplyr::bind_rows(lapply(names(models), function(model_id) {
  matrix_rank_diagnostics(models[[model_id]], model_id)
}))

# Nested comparison: does adding the 12 SES predictors improve the model over
# geography alone? Reports the change in R2/AUC and AIC, the classical nested
# F/likelihood-ratio test, AND an HC3 robust block Wald test on the SES terms
# jointly (robust to heteroskedasticity). All on the identical N=1,397 sample.
ols_nested_comparison <- function(geo_id, full_id, comparison_id) {
  geo_fit <- models[[geo_id]]
  full_fit <- models[[full_id]]
  nested <- stats::anova(geo_fit, full_fit)
  robust <- robust_block_wald(full_fit, ses_terms, "ols")
  data.frame(
    comparison_id = comparison_id,
    outcome = model_specification$outcome[
      model_specification$model_id == full_id
    ],
    model_family = "ols",
    geo_model = geo_id,
    full_model = full_id,
    same_n = stats::nobs(geo_fit) == stats::nobs(full_fit),
    n = stats::nobs(full_fit),
    ses_terms_added = length(ses_terms),
    geo_fit_statistic = summary(geo_fit)$r.squared,
    full_fit_statistic = summary(full_fit)$r.squared,
    fit_statistic_name = "R_squared",
    delta_fit_full_minus_geo = summary(full_fit)$r.squared -
      summary(geo_fit)$r.squared,
    geo_adjusted_r_squared = summary(geo_fit)$adj.r.squared,
    full_adjusted_r_squared = summary(full_fit)$adj.r.squared,
    delta_adjusted_r_squared_full_minus_geo = summary(full_fit)$adj.r.squared -
      summary(geo_fit)$adj.r.squared,
    geo_aic = stats::AIC(geo_fit),
    full_aic = stats::AIC(full_fit),
    delta_aic_full_minus_geo = stats::AIC(full_fit) - stats::AIC(geo_fit),
    classical_nested_statistic = nested$F[[2L]],
    classical_nested_df = nested$Df[[2L]],
    classical_nested_p = nested$`Pr(>F)`[[2L]],
    robust_block_statistic = as.numeric(robust[["statistic"]]),
    robust_block_distribution = as.character(robust[["distribution"]]),
    robust_block_numerator_df = as.numeric(robust[["numerator_df"]]),
    robust_block_denominator_df = as.numeric(robust[["denominator_df"]]),
    robust_block_p = as.numeric(robust[["p_value"]]),
    inference_note = paste(
      "Full minus geography-only on identical complete cases; robust block",
      "test uses HC3; descriptive/noncausal."
    ),
    stringsAsFactors = FALSE
  )
}

nested_comparison <- dplyr::bind_rows(
  ols_nested_comparison("ols_log1p_geo", "ols_log1p_full", "ols_log1p_SES_increment"),
  ols_nested_comparison(
    "ols_raw_geo_sensitivity", "ols_raw_full_sensitivity",
    "ols_raw_SES_increment_sensitivity"
  )
)
logit_geo_statistics <- logistic_statistics[
  logistic_statistics$model_id == "logit_geo", , drop = FALSE
]
logit_full_statistics <- logistic_statistics[
  logistic_statistics$model_id == "logit_full", , drop = FALSE
]
logit_lr <- stats::anova(models$logit_geo, models$logit_full, test = "LRT")
logit_robust <- robust_block_wald(models$logit_full, ses_terms, "logistic")
logit_comparison <- data.frame(
  comparison_id = "logit_SES_increment",
  outcome = "is_desert_e2sfca",
  model_family = "logistic",
  geo_model = "logit_geo",
  full_model = "logit_full",
  same_n = stats::nobs(models$logit_geo) == stats::nobs(models$logit_full),
  n = stats::nobs(models$logit_full),
  ses_terms_added = length(ses_terms),
  geo_fit_statistic = logit_geo_statistics$auc,
  full_fit_statistic = logit_full_statistics$auc,
  fit_statistic_name = "AUC",
  delta_fit_full_minus_geo = logit_full_statistics$auc - logit_geo_statistics$auc,
  geo_adjusted_r_squared = NA_real_,
  full_adjusted_r_squared = NA_real_,
  delta_adjusted_r_squared_full_minus_geo = NA_real_,
  geo_aic = stats::AIC(models$logit_geo),
  full_aic = stats::AIC(models$logit_full),
  delta_aic_full_minus_geo = stats::AIC(models$logit_full) -
    stats::AIC(models$logit_geo),
  classical_nested_statistic = logit_lr$Deviance[[2L]],
  classical_nested_df = logit_lr$Df[[2L]],
  classical_nested_p = logit_lr$`Pr(>Chi)`[[2L]],
  robust_block_statistic = as.numeric(logit_robust[["statistic"]]),
  robust_block_distribution = as.character(logit_robust[["distribution"]]),
  robust_block_numerator_df = as.numeric(logit_robust[["numerator_df"]]),
  robust_block_denominator_df = as.numeric(logit_robust[["denominator_df"]]),
  robust_block_p = as.numeric(logit_robust[["p_value"]]),
  inference_note = paste(
    "Full minus geography-only on identical complete cases; likelihood-ratio",
    "and HC3 robust SES-block Wald tests; descriptive/noncausal."
  ),
  stringsAsFactors = FALSE
)
nested_comparison <- dplyr::bind_rows(nested_comparison, logit_comparison)

# Decile calibration: sort tracts by predicted desert probability into 10 bins
# and compare predicted vs observed desert rates in each. These, together with
# AUC/Brier/Tjur, are apparent in-sample diagnostics -- they describe fit on the
# data used, not out-of-sample or cross-validated predictive performance.
logistic_calibration <- dplyr::bind_rows(lapply(
  c("logit_geo", "logit_full"),
  function(model_id) calibration_deciles(
    models[[model_id]], model_id, model_frame$y_desert, n_groups = 10L
  )
))

# ACS E/M/CV remain distinct. A joint all-12 low-CV regression would retain
# only 21 tracts, so it is deliberately not fit; variable-level counts and the
# exact joint decision are retained for audit.
quality_variable_rows <- lapply(ses_variables, function(variable) {
  high_column <- dictionary$high_cv_column[dictionary$variable == variable]
  cv_column <- dictionary$cv_column[dictionary$variable == variable]
  high <- covariate_tab[[high_column]][model_keep]
  cv <- covariate_tab[[cv_column]][model_keep]
  low <- !is.na(high) & !high & is.finite(cv)
  data.frame(
    scope = "variable",
    variable = variable,
    n_model_complete = nrow(model_frame),
    n_cv_observed = sum(is.finite(cv)),
    n_high_cv = sum(high %in% TRUE),
    n_low_cv = sum(low),
    n_desert_low_cv = sum(model_frame$y_desert[low] == 1L),
    n_not_desert_low_cv = sum(model_frame$y_desert[low] == 0L),
    sensitivity_decision = "reported descriptively; no variable-wise refit",
    caveat = paste(
      "E is the predictor point estimate; M/CV are quality fields and are not",
      "entered as independent predictors."
    ),
    stringsAsFactors = FALSE
  )
})
quality_sensitivity <- dplyr::bind_rows(quality_variable_rows)
all_low <- rep(TRUE, nrow(model_frame))
for (variable in ses_variables) {
  high_column <- dictionary$high_cv_column[dictionary$variable == variable]
  cv_column <- dictionary$cv_column[dictionary$variable == variable]
  high <- covariate_tab[[high_column]][model_keep]
  cv <- covariate_tab[[cv_column]][model_keep]
  all_low <- all_low & !is.na(high) & !high & is.finite(cv)
}
quality_sensitivity <- dplyr::bind_rows(
  quality_sensitivity,
  tibble::tibble(
    scope = "joint_all_12_ACS",
    variable = "all_12_ACS_predictors",
    n_model_complete = nrow(model_frame),
    n_cv_observed = sum(all_low),
    n_high_cv = NA_integer_,
    n_low_cv = sum(all_low),
    n_desert_low_cv = sum(model_frame$y_desert[all_low] == 1L),
    n_not_desert_low_cv = sum(model_frame$y_desert[all_low] == 0L),
    sensitivity_decision = "not_fit_incoherent_sample_size",
    caveat = paste(
      "Only 21 tracts satisfy finite CV <= 0.40 for all 12 ACS predictors;",
      "with 15 predictors and 9 desert events this cannot support the full",
      "OLS/logistic battery. Step 5.1 variable-wise low-CV associations remain",
      "the appropriate quality sensitivity."
    )
  )
)

# Diagnostic-only comparison to the frozen Paper 1/TWP specification. Fresh
# diagnostic models copy its cap and density-defined rural indicator, but new
# routing/input values remain different and are never forced to legacy targets.
legacy_diagnostic <- tibble::tibble()
legacy_hash <- NA_character_
if (file.exists(PATH_PAPER1_REGRESSION_MODELS)) {
  legacy_hash <- digest::digest(
    file = PATH_PAPER1_REGRESSION_MODELS, algo = "sha256"
  )
  legacy <- readRDS(PATH_PAPER1_REGRESSION_MODELS)
  diagnostic_frame <- data.frame(
    y_access_capped3 = pmin(classified_tab$access_e2sfca[analysis$eligible], 3),
    y_desert = as.integer(classified_tab$is_desert_e2sfca[analysis$eligible]),
    x_log_pop_density = log1p(
      covariate_tab$population_density_km2[analysis$eligible]
    ),
    x_log_area = log(covariate_tab$tract_area_km2[analysis$eligible] + 0.1),
    x_rural = as.integer(
      !covariate_tab$is_urban_density386[analysis$eligible]
    )
  )
  fresh_legacy_ols <- stats::lm(
    y_access_capped3 ~ x_log_pop_density + x_log_area + x_rural,
    data = diagnostic_frame
  )
  fresh_legacy_logit <- stats::glm(
    y_desert ~ x_log_pop_density + x_log_area + x_rural,
    data = diagnostic_frame, family = stats::binomial()
  )
  frozen_logit_auc <- function(fit) {
    observed <- stats::model.response(stats::model.frame(fit))
    predicted <- stats::predict(fit, type = "response")
    auc_rank_manual(observed, predicted)
  }
  legacy_diagnostic <- tibble::tribble(
    ~source, ~model, ~metric, ~value, ~plan_benchmark, ~interpretation,
    "fresh_legacy_compatible", "ols_basic", "r_squared",
    summary(fresh_legacy_ols)$r.squared, 0.355,
    "diagnostic_only_new_inputs_and_routing",
    "frozen_Paper1", "ols_basic", "r_squared",
    summary(legacy$ols_basic)$r.squared, 0.355,
    "diagnostic_only_frozen_model",
    "fresh_legacy_compatible", "logit_basic", "auc",
    auc_rank_manual(diagnostic_frame$y_desert,
                    stats::predict(fresh_legacy_logit, type = "response")),
    0.89, "diagnostic_only_new_inputs_and_routing",
    "frozen_Paper1", "logit_basic", "auc",
    frozen_logit_auc(legacy$logit_basic), 0.89,
    "diagnostic_only_frozen_model",
    "primary_fresh", "ols_log1p_geo", "r_squared",
    summary(models$ols_log1p_geo)$r.squared, 0.355,
    "not_directly_comparable_log1p_outcome_and_urban_overlap_geography",
    "primary_fresh", "logit_geo", "auc",
    logistic_statistics$auc[logistic_statistics$model_id == "logit_geo"],
    0.89,
    "not_directly_comparable_urban_overlap_geography_and_new_routing"
  ) |>
    dplyr::mutate(difference_from_plan_benchmark = .data$value - .data$plan_benchmark)
}

raw_skewness <- function(x) {
  n <- length(x)
  centered <- x - mean(x)
  sample_sd <- stats::sd(x)
  n / ((n - 1) * (n - 2)) * sum((centered / sample_sd)^3)
}
outcome_diagnostics <- tibble::tibble(
  outcome = c("access_e2sfca_raw", "log1p(access_e2sfca)"),
  n = nrow(model_frame),
  minimum = c(min(model_frame$y_access_raw), min(model_frame$y_access_log1p)),
  median = c(stats::median(model_frame$y_access_raw),
             stats::median(model_frame$y_access_log1p)),
  maximum = c(max(model_frame$y_access_raw), max(model_frame$y_access_log1p)),
  sample_skewness = c(raw_skewness(model_frame$y_access_raw),
                      raw_skewness(model_frame$y_access_log1p)),
  role = c("raw_outcome_sensitivity", "primary_OLS_outcome"),
  transformation_decision = c(
    "Retained as sensitivity; right-skew and a maximum of 5.29 make raw OLS outlier-sensitive.",
    "Primary: log1p is defined at zero, preserves ordering, and reduces skew without winsorizing."
  )
)

add_qa("canonical_tracts", EXPECTED_TRACTS, nrow(analysis), "exact",
       nrow(analysis) == EXPECTED_TRACTS)
add_qa("eligible_tracts", EXPECTED_ELIGIBLE, sum(analysis$eligible), "exact",
       sum(analysis$eligible) == EXPECTED_ELIGIBLE)
add_qa("complete_case_model_n", EXPECTED_MODEL_N, nrow(model_frame), "exact",
       nrow(model_frame) == EXPECTED_MODEL_N)
add_qa("model_desert_n", EXPECTED_DESERT_N, sum(model_frame$y_desert), "exact",
       sum(model_frame$y_desert) == EXPECTED_DESERT_N)
add_qa("prespecified_predictor_counts", "3 geo;12 SES;15 full",
       paste(length(geo_terms), length(ses_terms), length(full_terms), sep = "|"),
       "exact",
       length(geo_terms) == 3L && length(ses_terms) == 12L &&
         length(full_terms) == 15L)
add_qa("all_models_same_n", EXPECTED_MODEL_N,
       paste(vapply(models, stats::nobs, integer(1)), collapse = "|"), "exact",
       all(vapply(models, stats::nobs, integer(1)) == EXPECTED_MODEL_N))
add_qa(
  "complete_case_audit",
  "joint=1397;geography_available=1409;shared geography model=1397",
  paste(
    complete_case_audit$n_complete[
      complete_case_audit$scope == "joint_model"
    ],
    complete_case_audit$n_complete[
      complete_case_audit$scope == "geography_available"
    ],
    stats::nobs(models$ols_log1p_geo),
    sep = "|"
  ),
  "exact",
  complete_case_audit$n_complete[
    complete_case_audit$scope == "joint_model"
  ] == EXPECTED_MODEL_N &&
    complete_case_audit$n_complete[
      complete_case_audit$scope == "geography_available"
    ] == EXPECTED_ELIGIBLE &&
    stats::nobs(models$ols_log1p_geo) == EXPECTED_MODEL_N
)
scaled_means <- vapply(full_terms, function(term) mean(model_frame[[term]]), numeric(1))
scaled_sds <- vapply(full_terms, function(term) stats::sd(model_frame[[term]]), numeric(1))
add_qa("predictor_standardization", "mean=0;sd=1",
       paste(max(abs(scaled_means)), max(abs(scaled_sds - 1)), sep = "|"),
       NUMERIC_TOLERANCE,
       max(abs(scaled_means)) < NUMERIC_TOLERANCE &&
         max(abs(scaled_sds - 1)) < NUMERIC_TOLERANCE)
add_qa("full_column_rank_no_alias", TRUE,
       all(rank_diagnostics$full_column_rank) && all(rank_diagnostics$n_aliased == 0L),
       "exact",
       all(rank_diagnostics$full_column_rank) && all(rank_diagnostics$n_aliased == 0L))
add_qa("hc3_coefficients_finite", nrow(coefficients),
       sum(is.finite(coefficients$estimate) & is.finite(coefficients$hc3_se) &
             is.finite(coefficients$p_hc3)), "exact",
       all(is.finite(coefficients$estimate) & is.finite(coefficients$hc3_se) &
             is.finite(coefficients$p_hc3)))
add_qa("logistic_convergence", TRUE,
       all(model_fit$converged[model_fit$model_family == "logistic"]), "exact",
       all(model_fit$converged[model_fit$model_family == "logistic"]))
add_qa("logistic_no_boundary_or_warning", "0 boundary;0 warnings",
       paste(
         sum(model_fit$boundary[model_fit$model_family == "logistic"]),
         sum(model_fit$warning_count[model_fit$model_family == "logistic"]),
         sep = "|"
       ), "exact",
       !any(model_fit$boundary[model_fit$model_family == "logistic"]) &&
         all(model_fit$warning_count[model_fit$model_family == "logistic"] == 0L))
add_qa("logistic_no_complete_score_separation", FALSE,
       any(model_fit$complete_score_separation[
         model_fit$model_family == "logistic"
       ]), "exact",
       !any(model_fit$complete_score_separation[
         model_fit$model_family == "logistic"
       ]),
       "Both outcome classes overlap on each fitted linear-predictor scale; finite MLEs and convergence also pass.")
auc_difference <- max(abs(
  logistic_statistics$auc - logistic_statistics$auc_manual
))
add_qa("auc_package_equals_rank_manual", 0, auc_difference,
       NUMERIC_TOLERANCE, auc_difference < NUMERIC_TOLERANCE)
add_qa("calibration_groups", "10 per logistic model",
       paste(table(logistic_calibration$model_id), collapse = "|"), "exact",
       all(table(logistic_calibration$model_id) == 10L))
add_qa("nested_same_sample", TRUE, all(nested_comparison$same_n), "exact",
       all(nested_comparison$same_n))
add_qa("ses_fit_increment", "positive R2/AUC and lower AIC",
       paste(
         paste(nested_comparison$delta_fit_full_minus_geo, collapse = "|"),
         paste(nested_comparison$delta_aic_full_minus_geo, collapse = "|"),
         sep = ";"
       ), "directional",
       all(nested_comparison$delta_fit_full_minus_geo > 0) &&
         all(nested_comparison$delta_aic_full_minus_geo < 0))
add_qa("prespecified_collinearity_documented", "max VIF >=10 and retained with caveat",
       max(vif$vif), "documented",
       max(vif$vif) >= 10 && all(nzchar(vif$retention_decision)),
       "High structural geography VIF is a finding, not a failed fit; block inference is primary.")
add_qa("joint_low_cv_not_overfit", "N=21;not fit",
       paste(sum(all_low), quality_sensitivity$sensitivity_decision[
         quality_sensitivity$scope == "joint_all_12_ACS"
       ], sep = "|"), "exact",
       sum(all_low) == 21L &&
         quality_sensitivity$sensitivity_decision[
           quality_sensitivity$scope == "joint_all_12_ACS"
         ] == "not_fit_incoherent_sample_size")
aggregate_field_names <- unique(c(
  names(model_specification), names(coefficients), names(model_fit), names(vif),
  names(collinearity), names(rank_diagnostics), names(scaling),
  names(logistic_calibration), names(quality_sensitivity), names(legacy_diagnostic),
  names(model_frame), names(dictionary), names(complete_case_audit)
))
pii_fields <- grep(
  "provider_name|address|phone|email|contact|latitude|longitude",
  aggregate_field_names, value = TRUE, ignore.case = TRUE
)
add_qa("output_pii_fields", 0, length(pii_fields), "exact",
       length(pii_fields) == 0L,
       "GEOID is a tract identifier required to align Step 5.3 residuals; no person/provider PII is retained.")
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "One or more Step 5.2 QA checks failed.")

result <- list(
  metadata = list(
    analysis_scope = "prespecified descriptive associations; not causal",
    reporting_universe = "tracts with total_under5E > 0",
    complete_case_rule = paste(
      "one shared universe with finite outcomes and all 15 primary predictor",
      "point estimates; geography-only and full models use identical tracts"
    ),
    n_tracts_total = EXPECTED_TRACTS,
    n_tracts_eligible = EXPECTED_ELIGIBLE,
    n_model_complete = EXPECTED_MODEL_N,
    n_desert = EXPECTED_DESERT_N,
    primary_ols_outcome = "log1p(access_e2sfca)",
    raw_ols_role = "sensitivity only",
    predictor_scaling = "all continuous predictors standardized on the shared complete-case universe",
    inference = "HC3 heteroskedasticity-robust SE and 95% Wald intervals",
    logistic_validation = paste(
      "AUC with DeLong CI, Brier/Tjur/McFadden, convergence/separation checks,",
      "and decile calibration are apparent in-sample diagnostics, not external",
      "or cross-validated performance"
    ),
    predictor_battery = paste(
      "3 Step-5.1 geography variables; full adds all 12 Step-5.1 ACS SES E",
      "point estimates; no data-driven selection"
    ),
    collinearity_policy = paste(
      "Prespecified geography variables retained despite structural VIF;",
      "interpret geography jointly and individual coefficients cautiously"
    ),
    acs_uncertainty_policy = paste(
      "E/M/CV are distinct; E enters models; M/CV are quality fields; joint",
      "all-12 low-CV model skipped because N=21 is incoherent"
    ),
    source_sha256 = input_hashes,
    legacy_model_source_sha256 = legacy_hash
  ),
  model_specification = model_specification,
  predictor_dictionary = dictionary,
  model_frame = model_frame,
  complete_case_audit = complete_case_audit,
  scaling = scaling,
  models = models,
  coefficients = coefficients,
  model_fit = model_fit,
  nested_comparison = nested_comparison,
  vif = vif,
  collinearity = collinearity,
  rank_diagnostics = rank_diagnostics,
  logistic_statistics = logistic_statistics,
  logistic_calibration = logistic_calibration,
  quality_sensitivity = quality_sensitivity,
  legacy_diagnostic = legacy_diagnostic,
  outcome_diagnostics = outcome_diagnostics,
  qa = qa
)

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(COEFFICIENT_PATH), recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(result, OUTPUT_PATH)
atomic_write_csv(coefficients, COEFFICIENT_PATH)
atomic_write_csv(model_specification, SPECIFICATION_PATH)
atomic_write_csv(dictionary, DICTIONARY_PATH)
atomic_write_csv(model_fit, FIT_PATH)
atomic_write_csv(nested_comparison, COMPARISON_PATH)
atomic_write_csv(vif, VIF_PATH)
atomic_write_csv(collinearity, COLLINEARITY_PATH)
atomic_write_csv(rank_diagnostics, RANK_PATH)
atomic_write_csv(scaling, SCALING_PATH)
atomic_write_csv(outcome_diagnostics, OUTCOME_PATH)
atomic_write_csv(complete_case_audit, COMPLETE_CASE_PATH)
atomic_write_csv(logistic_calibration, CALIBRATION_PATH)
atomic_write_csv(quality_sensitivity, QUALITY_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

message("Step 5.2 complete.")
message("Shared complete-case tracts: ", EXPECTED_MODEL_N)
message(
  "Primary OLS R2 geo/full: ",
  format(summary(models$ols_log1p_geo)$r.squared, digits = 8), " / ",
  format(summary(models$ols_log1p_full)$r.squared, digits = 8)
)
message(
  "Logistic AUC geo/full: ",
  format(logit_geo_statistics$auc, digits = 8), " / ",
  format(logit_full_statistics$auc, digits = 8)
)
message("Output SHA-256: ", digest::digest(file = OUTPUT_PATH, algo = "sha256"))
