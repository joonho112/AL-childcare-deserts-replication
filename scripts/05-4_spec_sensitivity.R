#!/usr/bin/env Rscript

# ============================================================================
# Step 5.4 — Spatial+ specification-confounding audit (OLS vs SEM vs Spatial+)
#
# WHAT: A "Spatial+" analysis (Dupont, Marra & Wood 2022). Before the outcome
#       model, each of the 15 predictors is separately residualized on a
#       thin-plate spline smooth of its tract-centroid coordinates (an mgcv GAM),
#       removing the part of the predictor explained by smooth spatial position.
#       The outcome model is then refit on those residuals. Compares OLS, Queen-W
#       SEM, and Spatial+ across basis sizes k = 50/100/150 (primary k = 100),
#       plus a post-QA k = 250 diagnostic and a naive spatial-GAM bridge.
# WHY:  Access and its community correlates are both spatially structured, so an
#       association could reflect shared geography rather than the covariate.
#       Spatial+ probes how sensitive the coefficients are to that confounding.
# INPUTS / OUTPUTS:
#       05_nonspatial_models.rds + 05_spatial_models.rds +
#       05_spatial_weights.rds + 01_analytic_master_tract.rds  ->
#       05_spec_sensitivity.rds and outputs/tables/05_spec_sensitivity_*.csv.
# KEY (honest limitation -- read before citing any number here):
#       The prespecified PRIMARY k = 100 basis FAILS its adequacy checks
#       (outcome k-index < 0.90, small k-check p-value, and still-significant
#       residual Moran). Therefore Spatial+ COEFFICIENT-level claims are NOT
#       robust -- only the qualitative pattern is reportable. The post-QA k = 250
#       basis clears the outcome smooth but 11 of 15 stage-1 predictor smooths
#       stay flagged, so k = 250 is a diagnostic, never a selected replacement.
#       Stage-1 residualization/smoothing uncertainty is NOT propagated into the
#       stage-2 standard errors. All results are descriptive, not causal; a
#       fuller treatment is deferred to the P08 follow-up.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 5.4: OLS vs Queen-W SEM vs Spatial+ specification sensitivity.
#
# Run from the codebase-P01 root after Step 5.3:
#   Rscript scripts/05-4_spec_sensitivity.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "mgcv", "readr", "sf", "spdep", "tibble"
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
    !file.exists(file.path("R", "fct_spatial_plus.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_spatial_plus.R"))

# These choices are frozen before fitting. They are not selected from results.
EXPECTED_TRACTS <- 1436L
EXPECTED_MODEL_N <- 1397L
EXPECTED_EFFECTIVE_N <- 1396L
EXPECTED_PREDICTORS <- 15L
EXPECTED_EPSG <- 26930L
# k = the number of basis functions in the coordinate smooth: larger k = a more
# flexible spatial surface that can soak up finer-scale position. k=100 is the
# prespecified primary; 50 and 150 are prespecified sensitivities; 250 is added
# ONLY after QA to diagnose the k=100 basis inadequacy (never a selection).
PRIMARY_BASIS_K <- 100L
BASIS_SENSITIVITY_K <- c(50L, 150L)
PRESPECIFIED_BASIS_K <- sort(c(PRIMARY_BASIS_K, BASIS_SENSITIVITY_K))
DIAGNOSTIC_EXPANSION_K <- 250L
ALL_BASIS_K <- sort(c(PRESPECIFIED_BASIS_K, DIAGNOSTIC_EXPANSION_K))
SMOOTH_BASIS <- "thin-plate regression spline, two projected coordinates"
SMOOTH_METHOD <- "REML"
MORAN_NSIM <- 9999L
MORAN_SEED_BASE <- 54052026L
NUMERIC_TOLERANCE <- 1e-10

NONSPATIAL_PATH <- p01_path(
  "data", "analytic", "05_nonspatial_models.rds"
)
SPATIAL_PATH <- p01_path("data", "analytic", "05_spatial_models.rds")
WEIGHTS_PATH <- p01_path("data", "analytic", "05_spatial_weights.rds")
MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "05_spec_sensitivity.rds")

TABLE_DIR <- p01_path("outputs", "tables")
SPECIFICATION_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_model_specification.csv"
)
COEFFICIENT_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_coefficients_full.csv"
)
FOCUS_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_focus_stability.csv"
)
STABILITY_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_full_stability.csv"
)
BASIS_COEFFICIENT_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_basis_coefficients.csv"
)
BASIS_SUMMARY_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_basis_summary.csv"
)
RESIDUALIZATION_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_residualization.csv"
)
SMOOTH_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_smooth_diagnostics.csv"
)
K_CHECK_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_k_check.csv"
)
CONCURVITY_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_concurvity.csv"
)
MORAN_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_residual_moran.csv"
)
FIT_PATH <- file.path(TABLE_DIR, "05_spec_sensitivity_model_fit.csv")
SCALING_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_estimand_scaling.csv"
)
HANDOFF_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_p08_handoff.csv"
)
LEGACY_PATH <- file.path(
  TABLE_DIR, "05_spec_sensitivity_legacy_diagnostic.csv"
)
QA_PATH <- file.path(TABLE_DIR, "05_spec_sensitivity_qa.csv")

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

nonspatial <- readRDS(NONSPATIAL_PATH)
spatial <- readRDS(SPATIAL_PATH)
weights <- readRDS(WEIGHTS_PATH)
master <- readRDS(MASTER_PATH)

stop_unless(is.list(nonspatial) &&
              all(c("metadata", "model_frame", "models", "scaling",
                    "predictor_dictionary") %in% names(nonspatial)),
            "Step 5.2 bundle is incomplete.")
stop_unless(is.list(spatial) &&
              all(c("metadata", "models", "coefficients", "model_fit",
                    "residual_moran") %in% names(spatial)),
            "Step 5.3 model bundle is incomplete.")
stop_unless(is.list(weights) &&
              all(c("metadata", "model_nb", "model_listw", "summary") %in%
                    names(weights)),
            "Step 5.3 weights bundle is incomplete.")
stop_unless(inherits(master, "sf") && nrow(master) == EXPECTED_TRACTS &&
              sf::st_crs(master)$epsg == EXPECTED_EPSG,
            "Canonical master geometry changed.")

input_hashes <- c(
  nonspatial = digest::digest(file = NONSPATIAL_PATH, algo = "sha256"),
  spatial_models = digest::digest(file = SPATIAL_PATH, algo = "sha256"),
  spatial_weights = digest::digest(file = WEIGHTS_PATH, algo = "sha256"),
  master = digest::digest(file = MASTER_PATH, algo = "sha256")
)
stop_unless(
  identical(
    unname(spatial$metadata$source_sha256[["nonspatial"]]),
    unname(input_hashes[["nonspatial"]])
  ) && identical(
    unname(spatial$metadata$source_sha256[["weights"]]),
    unname(input_hashes[["spatial_weights"]])
  ) && identical(
    unname(spatial$metadata$source_sha256[["master"]]),
    unname(input_hashes[["master"]])
  ),
  "Step 5.3 source hashes do not match current canonical inputs."
)

model_frame <- nonspatial$model_frame
model_ids <- as.character(model_frame$GEOID)
model_listw <- weights$model_listw
stop_unless(nrow(model_frame) == EXPECTED_MODEL_N &&
              !anyNA(model_ids) && !anyDuplicated(model_ids) &&
              identical(model_ids, sort(model_ids)),
            "Step 5.2 shared complete-case frame changed.")
stop_unless(identical(attr(model_listw, "region.id"), model_ids) &&
              identical(model_listw$style, "W") &&
              isTRUE(attr(model_listw, "zero.policy")),
            "Step 5.3 Queen-W weights do not align to the model frame.")

full_formula <- stats::formula(nonspatial$models$ols_log1p_full)
predictor_terms <- attr(stats::terms(full_formula), "term.labels")
variables <- sub("^z_", "", predictor_terms)
stop_unless(length(predictor_terms) == EXPECTED_PREDICTORS &&
              all(predictor_terms %in% names(model_frame)),
            "Prespecified 15-predictor battery changed.")

master_index <- match(model_ids, as.character(master$GEOID))
stop_unless(!anyNA(master_index), "A model GEOID is absent from tract geometry.")
model_geometry <- master[master_index, ]
centroids <- suppressWarnings(sf::st_centroid(sf::st_geometry(model_geometry)))
coordinates_m <- sf::st_coordinates(centroids)
stop_unless(nrow(coordinates_m) == EXPECTED_MODEL_N &&
              all(is.finite(coordinates_m)),
            "Projected tract centroids are incomplete.")
coordinate_center_m <- colMeans(coordinates_m)
# The coordinate smooth is built on projected tract centroids, centered on the
# state and converted to kilometers. Centering/kilometer scaling only improves
# the numerics; no axis is standardized or stretched (isotropic space is kept).
model_frame$easting_centered_km <-
  (coordinates_m[, "X"] - coordinate_center_m[["X"]]) / 1000
model_frame$northing_centered_km <-
  (coordinates_m[, "Y"] - coordinate_center_m[["Y"]]) / 1000

scaled_means <- vapply(
  predictor_terms, function(term) mean(model_frame[[term]]), numeric(1)
)
scaled_sds <- vapply(
  predictor_terms, function(term) stats::sd(model_frame[[term]]), numeric(1)
)
stop_unless(max(abs(scaled_means)) < NUMERIC_TOLERANCE &&
              max(abs(scaled_sds - 1)) < NUMERIC_TOLERANCE,
            "Step 5.2 standardized predictors changed.")

# Fit three frozen Spatial+ bases. Each predictor is residualized separately
# on coordinates, and those stage-1 residuals are frozen before the stage-2
# outcome fit. Residuals remain in the upstream z-predictor units.
basis_fits <- stats::setNames(vector("list", length(ALL_BASIS_K)), ALL_BASIS_K)
for (basis_k in ALL_BASIS_K) {
  basis_fits[[as.character(basis_k)]] <- fit_spatial_plus_basis(
    data = model_frame,
    predictor_terms = predictor_terms,
    basis_k = basis_k,
    method = SMOOTH_METHOD,
    seed_base = 54000000L,
    keep_stage1_models = basis_k == PRIMARY_BASIS_K
  )
}

# Matched naive spatial GAM: same response, original z predictors, coordinates,
# primary k, REML, and N. It is diagnostic only and isolates the effect of
# Spatial+'s predictor-residualization stage.
naive_formula <- make_tp_formula(
  "y_access_log1p", linear_terms = predictor_terms, k = PRIMARY_BASIS_K
)
naive_capture <- capture_gam_warnings(mgcv::gam(
  formula = naive_formula,
  data = model_frame,
  family = stats::gaussian(link = "identity"),
  method = SMOOTH_METHOD,
  select = FALSE,
  gamma = 1,
  na.action = stats::na.fail,
  control = mgcv::gam.control(nthreads = 1)
))
naive_gam <- naive_capture$value
naive_smooth <- extract_gam_smooth_row(
  naive_gam, "naive_spatial_gam_k100", "outcome_naive_comparator",
  "y_access_log1p", PRIMARY_BASIS_K, naive_capture$warnings
)
naive_k_check <- extract_k_check_row(
  naive_gam, "naive_spatial_gam_k100", "outcome_naive_comparator",
  "y_access_log1p", PRIMARY_BASIS_K, seed = 54019999L
)

residualization <- dplyr::bind_rows(lapply(
  basis_fits, function(x) x$residualization
)) |>
  dplyr::arrange(.data$basis_k, match(.data$variable, variables))

smooth_parts <- unname(lapply(basis_fits, function(x) {
    dplyr::bind_rows(
      x$stage1_smooth_diagnostics, x$outcome_smooth_diagnostics
    )
  }))
smooth_parts[[length(smooth_parts) + 1L]] <- naive_smooth
smooth_diagnostics <- dplyr::bind_rows(smooth_parts) |>
  dplyr::arrange(.data$basis_k, .data$stage, .data$variable)

k_check_parts <- unname(lapply(basis_fits, function(x) {
    dplyr::bind_rows(x$stage1_k_check, x$outcome_k_check)
  }))
k_check_parts[[length(k_check_parts) + 1L]] <- naive_k_check
k_check <- dplyr::bind_rows(k_check_parts) |>
  dplyr::arrange(.data$basis_k, .data$stage, .data$variable)

concurvity <- dplyr::bind_rows(
  extract_concurvity_long(
    naive_gam, "naive_spatial_gam_k100", "diagnostic_bridge",
    PRIMARY_BASIS_K
  ),
  dplyr::bind_rows(lapply(ALL_BASIS_K, function(basis_k) {
    extract_concurvity_long(
      basis_fits[[as.character(basis_k)]]$outcome_model,
      paste0("spatial_plus_k", basis_k),
      if (basis_k == PRIMARY_BASIS_K) "primary_spatial_plus" else
        "basis_sensitivity",
      basis_k
    )
  }))
) |>
  dplyr::arrange(.data$model_id, .data$diagnostic, .data$term)

dictionary <- nonspatial$predictor_dictionary |>
  dplyr::select("variable", "label", "domain", "unit", "transformation")

reference_coefficients <- spatial$coefficients |>
  dplyr::filter(
    .data$model_id %in% c("ols_log1p_full_reference", "sem_error_full"),
    .data$term != "(Intercept)"
  ) |>
  dplyr::transmute(
    specification_id = dplyr::if_else(
      .data$model_id == "ols_log1p_full_reference", "ols_full", "sem_full"
    ),
    model_id = .data$model_id,
    model_role = "core_comparison",
    model_family = .data$model_family,
    variable = .data$variable,
    term = .data$term,
    estimate = .data$estimate,
    std_error = .data$std_error,
    statistic = .data$statistic,
    statistic_name = .data$statistic_name,
    p_value = .data$p_value,
    ci_low = .data$ci_low,
    ci_high = .data$ci_high,
    confidence_level = .data$confidence_level,
    confidence_method = .data$confidence_method,
    inference_scope = .data$inference_scope,
    basis_k = NA_integer_,
    residualized_predictor = FALSE,
    residual_sd_in_original_z_units = 1,
    coefficient_estimand = paste(
      "one complete-case SD higher original predictor, conditional on all",
      "other prespecified predictors"
    )
  )

spatial_plus_coefficients <- dplyr::bind_rows(lapply(
  ALL_BASIS_K, function(basis_k) {
    extracted <- extract_gam_parametric(
      basis_fits[[as.character(basis_k)]]$outcome_model,
      paste0("spatial_plus_k", basis_k),
      if (basis_k == PRIMARY_BASIS_K) {
        "primary_spatial_plus"
      } else if (basis_k == DIAGNOSTIC_EXPANSION_K) {
        "post_qa_basis_diagnostic"
      } else {
        "basis_sensitivity"
      }
    )
    extracted$specification_id <- if (basis_k == PRIMARY_BASIS_K) {
      "spatial_plus_primary"
    } else if (basis_k == DIAGNOSTIC_EXPANSION_K) {
      paste0("spatial_plus_k", basis_k, "_postqa_diagnostic")
    } else {
      paste0("spatial_plus_k", basis_k, "_sensitivity")
    }
    extracted$basis_k <- basis_k
    extracted$residualized_predictor <- TRUE
    extracted |>
      dplyr::left_join(
        residualization |>
          dplyr::filter(.data$basis_k == .env$basis_k) |>
          dplyr::select(
            "variable", "residual_sd_in_original_z_units",
            "coefficient_estimand"
          ),
        by = "variable"
      ) |>
      dplyr::select(
        "specification_id", dplyr::everything()
      )
  }
))

naive_coefficients <- extract_gam_parametric(
  naive_gam, "naive_spatial_gam_k100", "diagnostic_bridge",
  term_prefix = "", model_family = "NaiveSpatial_GAM"
) |>
  dplyr::mutate(
    specification_id = "naive_spatial_gam_diagnostic",
    basis_k = PRIMARY_BASIS_K,
    residualized_predictor = FALSE,
    residual_sd_in_original_z_units = 1,
    coefficient_estimand = paste(
      "one complete-case SD higher original predictor with a simultaneous",
      "coordinate smooth; diagnostic bridge, not a core stability model"
    )
  ) |>
  dplyr::select("specification_id", dplyr::everything())

coefficients_full <- dplyr::bind_rows(
  reference_coefficients,
  spatial_plus_coefficients |>
    dplyr::filter(.data$basis_k == PRIMARY_BASIS_K),
  naive_coefficients
) |>
  dplyr::left_join(dictionary, by = "variable") |>
  dplyr::mutate(
    rurality_interpretation = dplyr::if_else(
      .data$variable == "urban_overlap_share",
      paste(
        "Higher values mean more urban land overlap; this is an",
        "inverse-direction proxy for rurality, not RUCC and not a binary",
        "rural indicator."
      ),
      "not applicable"
    )
  ) |>
  dplyr::arrange(
    match(.data$specification_id, c(
      "ols_full", "sem_full", "spatial_plus_primary",
      "naive_spatial_gam_diagnostic"
    )),
    match(.data$variable, variables)
  )

# For each predictor, classify how "stable" its coefficient is across the three
# core specifications (OLS, SEM, Spatial+ k=100): do the sign and significance
# hold up? This is the substantive read of the audit -- but see the basis
# caveats below before trusting the Spatial+ leg quantitatively.
core_coefficients <- coefficients_full |>
  dplyr::filter(.data$specification_id %in% c(
    "ols_full", "sem_full", "spatial_plus_primary"
  ))
stability_classification <- classify_specification_stability(core_coefficients)

wide_metric_rows <- lapply(variables, function(variable) {
  x <- core_coefficients[core_coefficients$variable == variable, ]
  get_value <- function(specification, field) {
    x[[field]][x$specification_id == specification]
  }
  tibble::tibble(
    variable = variable,
    ols_p_model_based = get_value("ols_full", "p_value"),
    ols_ci_low = get_value("ols_full", "ci_low"),
    ols_ci_high = get_value("ols_full", "ci_high"),
    sem_p_model_based = get_value("sem_full", "p_value"),
    sem_ci_low = get_value("sem_full", "ci_low"),
    sem_ci_high = get_value("sem_full", "ci_high"),
    spatial_plus_p_model_based = get_value(
      "spatial_plus_primary", "p_value"
    ),
    spatial_plus_ci_low = get_value("spatial_plus_primary", "ci_low"),
    spatial_plus_ci_high = get_value("spatial_plus_primary", "ci_high"),
    spatial_plus_residual_sd_in_original_z_units = get_value(
      "spatial_plus_primary", "residual_sd_in_original_z_units"
    )
  )
})

stability_full <- stability_classification |>
  dplyr::left_join(dplyr::bind_rows(wide_metric_rows), by = "variable") |>
  dplyr::left_join(dictionary, by = "variable") |>
  dplyr::mutate(
    estimand_caveat = paste(
      "OLS/SEM use the original z predictor. Spatial+ uses the",
      "coordinate-residualized component in the same original-z units; its",
      "stage-1 uncertainty is not propagated."
    ),
    rurality_interpretation = dplyr::if_else(
      .data$variable == "urban_overlap_share",
      paste(
        "Urban overlap is inverse-direction evidence about rurality; no RUCC",
        "or binary rural covariate is introduced."
      ),
      "not applicable"
    )
  ) |>
  dplyr::arrange(match(.data$variable, variables))

focus_variables <- c(
  "poverty_rate", "minority_rate", "log_population_density_km2",
  "urban_overlap_share"
)
focus_stability <- stability_full |>
  dplyr::filter(.data$variable %in% focus_variables) |>
  dplyr::arrange(match(.data$variable, focus_variables))
stop_unless(nrow(focus_stability) == 4L,
            paste0(
              "The prespecified four-variable focus table is incomplete: n=",
              nrow(focus_stability), "; available=",
              paste(stability_full$variable, collapse = "|")
            ))

basis_coefficients <- spatial_plus_coefficients |>
  dplyr::left_join(dictionary, by = "variable") |>
  dplyr::arrange(.data$basis_k, match(.data$variable, variables))
basis_summary <- basis_coefficients |>
  dplyr::group_by(.data$variable, .data$label, .data$domain) |>
  dplyr::summarise(
    n_bases = dplyr::n(),
    minimum_estimate = min(.data$estimate),
    maximum_estimate = max(.data$estimate),
    maximum_pairwise_absolute_difference =
      max(.data$estimate) - min(.data$estimate),
    sign_consistent_across_k = length(unique(sign(.data$estimate))) == 1L &&
      all(sign(.data$estimate) != 0),
    n_intervals_excluding_zero = sum(
      .data$ci_low > 0 | .data$ci_high < 0
    ),
    primary_k_estimate = .data$estimate[.data$basis_k == PRIMARY_BASIS_K],
    basis_sensitivity_scope = paste(
      paste(
        "Prespecified k=50/100/150 plus post-QA k=250 basis-adequacy",
        "diagnostic; no k selected from coefficient results."
      )
    ),
    .groups = "drop"
  ) |>
  dplyr::arrange(match(.data$variable, variables))

residual_vectors <- list(
  list(
    model_id = "ols_full", role = "OLS regression residual",
    value = stats::residuals(spatial$models$ols_log1p_full_reference)
  ),
  list(
    model_id = "sem_full", role = "SEM filtered innovation residual",
    value = stats::residuals(spatial$models$sem_error_full)
  ),
  list(
    model_id = "naive_spatial_gam_k100",
    role = "naive spatial GAM response residual",
    value = stats::residuals(naive_gam, type = "response")
  )
)
for (basis_k in ALL_BASIS_K) {
  residual_vectors[[length(residual_vectors) + 1L]] <- list(
    model_id = paste0("spatial_plus_k", basis_k),
    role = paste0("Spatial+ response residual, frozen k=", basis_k),
    value = stats::residuals(
      basis_fits[[as.character(basis_k)]]$outcome_model, type = "response"
    )
  )
}
# Residual Moran's I for every specification. The point of Spatial+ is to leave
# residuals spatially clean; the primary k=100 does NOT (its permutation p stays
# <= .05, checked in the QA below), which is the core evidence that k=100 is an
# inadequate basis and its coefficients should not be over-interpreted.
residual_moran <- dplyr::bind_rows(lapply(
  seq_along(residual_vectors), function(i) {
    spec <- residual_vectors[[i]]
    residual_moran_plus(
      spec$value, model_listw, model_ids, spec$model_id, spec$role,
      seed = MORAN_SEED_BASE + i, nsim = MORAN_NSIM
    )
  }
))

gam_fit_row <- function(model, model_id, model_role, basis_k, warning_count) {
  model_summary <- summary(model)
  likelihood <- stats::logLik(model)
  residual <- stats::residuals(model, type = "response")
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    model_family = if (grepl("spatial_plus", model_id)) {
      "SpatialPlus_GAM"
    } else "NaiveSpatial_GAM",
    n = length(residual),
    basis_k = as.integer(basis_k),
    total_effective_df = sum(model$edf),
    residual_df = stats::df.residual(model),
    log_likelihood = as.numeric(likelihood),
    aic = stats::AIC(model),
    bic = stats::BIC(model),
    adjusted_r_squared = unname(model_summary$r.sq),
    deviance_explained = unname(model_summary$dev.expl),
    residual_rmse = sqrt(mean(residual^2)),
    converged = isTRUE(model$converged),
    warning_count = as.integer(warning_count),
    comparison_scope = paste(
      "Same log1p outcome and N=1397; GAM AIC and residualized-predictor",
      "estimands are descriptive only and not used for winner selection."
    )
  )
}

reference_fit <- spatial$model_fit |>
  dplyr::filter(.data$model_id %in% c(
    "ols_log1p_full_reference", "sem_error_full"
  )) |>
  dplyr::transmute(
    model_id = dplyr::if_else(
      .data$model_id == "ols_log1p_full_reference", "ols_full", "sem_full"
    ),
    model_role = "core_comparison",
    model_family = .data$model_family,
    n = .data$n,
    basis_k = NA_integer_,
    total_effective_df = as.numeric(.data$n_parameters_loglik - 1L),
    residual_df = NA_real_,
    log_likelihood = .data$log_likelihood,
    aic = .data$aic,
    bic = .data$bic,
    adjusted_r_squared = dplyr::if_else(
      .data$model_family == "OLS",
      summary(spatial$models$ols_log1p_full_reference)$adj.r.squared,
      NA_real_
    ),
    deviance_explained = NA_real_,
    residual_rmse = .data$residual_rmse,
    converged = TRUE,
    warning_count = .data$warning_count,
    comparison_scope = paste(
      "Same log1p outcome, N=1397, and original standardized predictors;",
      "reference models from finalized Step 5.3."
    )
  )

model_fit <- dplyr::bind_rows(
  reference_fit,
  gam_fit_row(
    naive_gam, "naive_spatial_gam_k100", "diagnostic_bridge",
    PRIMARY_BASIS_K, length(naive_capture$warnings)
  ),
  dplyr::bind_rows(lapply(ALL_BASIS_K, function(basis_k) {
    gam_fit_row(
      basis_fits[[as.character(basis_k)]]$outcome_model,
      paste0("spatial_plus_k", basis_k),
      if (basis_k == PRIMARY_BASIS_K) {
        "primary_spatial_plus"
      } else if (basis_k == DIAGNOSTIC_EXPANSION_K) {
        "post_qa_basis_diagnostic"
      } else {
        "basis_sensitivity"
      },
      basis_k, basis_fits[[as.character(basis_k)]]$warning_count
    )
  }))
) |>
  dplyr::left_join(
    residual_moran |>
      dplyr::select(
        "model_id", residual_moran_i = "moran_i",
        residual_moran_analytic_p_greater = "analytic_p_greater",
        residual_moran_permutation_p_greater = "permutation_p_greater"
      ),
    by = "model_id"
  )

model_specification <- tibble::tibble(
  specification_id = c(
    "ols_full", "sem_full", "naive_spatial_gam_diagnostic",
    paste0("spatial_plus_k", ALL_BASIS_K)
  ),
  comparison_role = c(
    "core", "core", "diagnostic_bridge",
    ifelse(
      ALL_BASIS_K == PRIMARY_BASIS_K, "core",
      ifelse(
        ALL_BASIS_K == DIAGNOSTIC_EXPANSION_K,
        "post_qa_basis_diagnostic", "basis_sensitivity"
      )
    )
  ),
  outcome = "log1p(access_e2sfca)",
  n = EXPECTED_MODEL_N,
  predictors = c(
    rep("15 original Step5.2 standardized predictors", 3L),
    rep("15 separately coordinate-residualized Step5.2 z predictors",
        length(ALL_BASIS_K))
  ),
  spatial_component = c(
    "none", "Queen-W spatial error, snap=1m, zero.policy=TRUE",
    paste0(SMOOTH_BASIS, ", k=100"),
    paste0(SMOOTH_BASIS, ", k=", ALL_BASIS_K)
  ),
  stage1_residualization = c(
    "none", "none", "none",
    paste0(
      "each z predictor ~ s(projected coordinates, tp, k=", ALL_BASIS_K,
      "), REML; residual not rescaled"
    )
  ),
  stage2 = c(
    "lm", "spatialreg SEM maximum likelihood", "mgcv GAM REML",
    rep("mgcv GAM REML on frozen stage-1 residuals", length(ALL_BASIS_K))
  ),
  tuning_policy = c(
    "prespecified", "prespecified", "primary k frozen before results",
    vapply(ALL_BASIS_K, function(basis_k) {
      if (basis_k == DIAGNOSTIC_EXPANSION_K) {
        paste(
          "post-QA basis-adequacy diagnostic added after k=100/150 showed",
          "inadequacy; never a selection or inferential target"
        )
      } else {
        "k frozen before results; no variable or k selection"
      }
    }, character(1))
  ),
  inference_scope = c(
    rep("descriptive/model-based, not causal", 3L),
    rep(paste(
      "descriptive/model-based, not causal; stage-1 residualization",
      "uncertainty not propagated"
    ), length(ALL_BASIS_K))
  )
)

primary_residualization <- residualization |>
  dplyr::filter(.data$basis_k == PRIMARY_BASIS_K)
estimand_scaling <- nonspatial$scaling |>
  dplyr::select(
    "variable", "standardized_column", upstream_center = "center",
    upstream_scale = "scale", "unit"
  ) |>
  dplyr::left_join(
    primary_residualization |>
      dplyr::select(
        "variable", "residual_term", "residual_mean",
        "residual_sd_in_original_z_units", "variance_remaining_share",
        "residual_rescaled", "coefficient_estimand"
      ),
    by = "variable"
  ) |>
  dplyr::mutate(
    upstream_standardization = paste(
      "(raw point estimate - upstream center) / upstream scale on N=1397"
    ),
    spatial_plus_scaling = paste(
      "Stage-1 residual is retained in original upstream-z units; no",
      "post-residualization scaling."
    )
  )

legacy_diagnostic <- tibble::tibble(
  source = "legacy Paper1_regression_models.rds / TWP benchmark",
  role = "diagnostic context only; never a fit target or validation truth",
  fresh_authority = paste(
    "Step5.2/5.3/5.4 use fresh N=1397, log1p E2SFCA, 15 prespecified",
    "predictors, projected-coordinate smooths, and exact Queen-W weights."
  ),
  noncomparability = paste(
    "Legacy outcome, sample, geography covariates, and spatial weights differ;",
    "raw AIC or rural-coefficient attenuation is not reproduced as a target."
  )
)

focus_basis <- basis_summary |>
  dplyr::filter(.data$variable %in% focus_variables)
primary_basis_diagnostic <- k_check |>
  dplyr::filter(
    .data$model_id == paste0("spatial_plus_k", PRIMARY_BASIS_K),
    .data$stage == "stage2_outcome"
  )
expanded_basis_diagnostic <- k_check |>
  dplyr::filter(
    .data$model_id == paste0("spatial_plus_k", DIAGNOSTIC_EXPANSION_K),
    .data$stage == "stage2_outcome"
  )
primary_spatial_plus_moran <- residual_moran |>
  dplyr::filter(.data$model_id == paste0("spatial_plus_k", PRIMARY_BASIS_K))
expanded_spatial_plus_moran <- residual_moran |>
  dplyr::filter(
    .data$model_id == paste0("spatial_plus_k", DIAGNOSTIC_EXPANSION_K)
  )
# Handoff table for the four focus predictors: it carries the stability class
# AND the basis-adequacy/residual-Moran diagnostics forward, plus an explicit
# written warning (canonical_basis_warning) and the follow-up agenda for P08.
# Anyone reusing these coefficients inherits the caveat with the numbers.
p08_handoff <- focus_stability |>
  dplyr::select(
    "variable", "label", "stability_class", "sign_consistent",
    "n_intervals_excluding_zero", "ols_estimate", "sem_estimate",
    "spatial_plus_estimate"
  ) |>
  dplyr::left_join(
    focus_basis |>
      dplyr::select(
        "variable", "sign_consistent_across_k",
        "maximum_pairwise_absolute_difference"
      ),
    by = "variable"
  ) |>
  dplyr::mutate(
    primary_basis_k = PRIMARY_BASIS_K,
    primary_outcome_k_index = primary_basis_diagnostic$k_index,
    primary_outcome_k_check_p = primary_basis_diagnostic$k_check_p,
    primary_basis_adequacy_flag =
      primary_basis_diagnostic$basis_adequacy_flag,
    primary_residual_moran_i = primary_spatial_plus_moran$moran_i,
    primary_residual_moran_permutation_p =
      primary_spatial_plus_moran$permutation_p_greater,
    post_qa_diagnostic_k = DIAGNOSTIC_EXPANSION_K,
    expanded_outcome_k_index = expanded_basis_diagnostic$k_index,
    expanded_outcome_k_check_p = expanded_basis_diagnostic$k_check_p,
    expanded_basis_adequacy_flag =
      expanded_basis_diagnostic$basis_adequacy_flag,
    expanded_stage1_inadequacy_or_caution_n = sum(
      k_check$basis_k == DIAGNOSTIC_EXPANSION_K &
        k_check$stage == "stage1_predictor_residualization" &
        k_check$basis_adequacy_flag != "no_strong_inadequacy_signal"
    ),
    expanded_residual_moran_i = expanded_spatial_plus_moran$moran_i,
    expanded_residual_moran_permutation_p =
      expanded_spatial_plus_moran$permutation_p_greater,
    canonical_basis_warning = paste(
      "Primary k=100 is retained because it was prespecified, but its k-check",
      "and residual Moran diagnostics indicate unresolved spatial basis",
      "inadequacy. The k=250 outcome smooth resolves its outcome-level signal,",
      "but multiple stage-1 predictor smooths remain flagged; k=250 is a",
      "post-QA diagnostic, not a selected replacement."
    ),
    p08_followup = paste(
      "Audit alternative spatial bases/priors and explicitly propagate",
      "stage-1 Spatial+ uncertainty; investigate scale-dependent spatial",
      "confounding without treating this descriptive screen as causal."
    ),
    rurality_note = dplyr::if_else(
      .data$variable == "urban_overlap_share",
      "Higher urban overlap is the inverse-direction proxy for rurality; no RUCC was invented.",
      "not applicable"
    )
  )

add_qa("canonical_model_n", EXPECTED_MODEL_N, nrow(model_frame), "exact",
       nrow(model_frame) == EXPECTED_MODEL_N)
add_qa("model_effective_nonisland", EXPECTED_EFFECTIVE_N,
       EXPECTED_MODEL_N - sum(spdep::card(weights$model_nb) == 0L), "exact",
       EXPECTED_MODEL_N - sum(spdep::card(weights$model_nb) == 0L) ==
         EXPECTED_EFFECTIVE_N)
add_qa("weights_model_order", "exact Step5.2 GEOID order",
       if (identical(attr(model_listw, "region.id"), model_ids)) {
         "exact Step5.2 GEOID order"
       } else "mismatch", "exact",
       identical(attr(model_listw, "region.id"), model_ids))
add_qa("predictor_battery", EXPECTED_PREDICTORS,
       length(predictor_terms), "exact",
       length(predictor_terms) == EXPECTED_PREDICTORS)
add_qa("prespecified_basis_values", "50|100|150",
       paste(PRESPECIFIED_BASIS_K, collapse = "|"), "exact",
       identical(PRESPECIFIED_BASIS_K, c(50L, 100L, 150L)))
add_qa("post_qa_diagnostic_expansion", DIAGNOSTIC_EXPANSION_K,
       DIAGNOSTIC_EXPANSION_K, "exact", TRUE,
       paste(
         "k=250 was added only after basis QA identified inadequacy at",
         "prespecified k=100/150; it is not a selection/inference target."
       ))
add_qa("primary_basis", PRIMARY_BASIS_K, PRIMARY_BASIS_K, "exact", TRUE,
       "k=100 was frozen before results; k=50 and k=150 are sensitivities.")
add_qa("stage1_no_rescaling", FALSE,
       any(residualization$residual_rescaled), "exact",
       !any(residualization$residual_rescaled))
add_qa("stage1_residual_means", 0,
       max(abs(residualization$residual_mean)), "1e-8",
       max(abs(residualization$residual_mean)) < 1e-8)
add_qa("stage1_residual_variance_finite", TRUE,
       all(is.finite(residualization$residual_sd_in_original_z_units) &
             residualization$residual_sd_in_original_z_units > 0),
       "all finite positive",
       all(is.finite(residualization$residual_sd_in_original_z_units) &
             residualization$residual_sd_in_original_z_units > 0))
add_qa("spatial_plus_coefficient_rows", EXPECTED_PREDICTORS * 4L,
       nrow(basis_coefficients), "exact",
       nrow(basis_coefficients) == EXPECTED_PREDICTORS * 4L)
add_qa("core_coefficient_rows", EXPECTED_PREDICTORS * 3L,
       nrow(core_coefficients), "exact",
       nrow(core_coefficients) == EXPECTED_PREDICTORS * 3L)
add_qa("focus_variables", paste(focus_variables, collapse = "|"),
       paste(focus_stability$variable, collapse = "|"), "exact",
       identical(focus_stability$variable, focus_variables))
add_qa("gam_convergence", TRUE,
       all(smooth_diagnostics$converged), "all TRUE",
       all(smooth_diagnostics$converged))
add_qa("gam_warning_count", 0,
       sum(smooth_diagnostics$warning_count), "exact",
       sum(smooth_diagnostics$warning_count) == 0L)
add_qa("smooth_diagnostics_finite", TRUE,
       all(is.finite(smooth_diagnostics$smooth_edf) &
             is.finite(smooth_diagnostics$deviance_explained)),
       "all finite",
       all(is.finite(smooth_diagnostics$smooth_edf) &
             is.finite(smooth_diagnostics$deviance_explained)))
add_qa("k_check_complete", EXPECTED_PREDICTORS * 4L + 5L,
       nrow(k_check), "exact",
       nrow(k_check) == EXPECTED_PREDICTORS * 4L + 5L)
add_qa("basis_adequacy_flags_complete", TRUE,
       all(nzchar(k_check$basis_adequacy_flag)), "all nonempty",
       all(nzchar(k_check$basis_adequacy_flag)))
# NOTE: this QA check passes when the primary basis is flagged INADEQUATE. It
# certifies that the limitation was detected and recorded -- it is not a check
# that the model is adequate. The honest finding is the failure itself.
add_qa("primary_basis_inadequacy_flagged", "basis_inadequacy_signal",
       primary_basis_diagnostic$basis_adequacy_flag, "exact",
       identical(
         primary_basis_diagnostic$basis_adequacy_flag,
         "basis_inadequacy_signal"
       ),
       "This validates detection/documentation of a limitation, not adequacy.")
add_qa("primary_residual_spatial_signal_flagged", "permutation p <= .05",
       primary_spatial_plus_moran$permutation_p_greater, "directional",
       primary_spatial_plus_moran$permutation_p_greater <= .05,
       "Primary Spatial+ does not eliminate residual spatial autocorrelation.")
add_qa("expanded_outcome_basis_diagnostic", "no_strong_inadequacy_signal",
       expanded_basis_diagnostic$basis_adequacy_flag, "diagnostic",
       identical(
         expanded_basis_diagnostic$basis_adequacy_flag,
         "no_strong_inadequacy_signal"
       ),
       "k=250 resolves the outcome-smooth diagnostic but is not selected.")
expanded_stage1_flag_n <- sum(
  k_check$basis_k == DIAGNOSTIC_EXPANSION_K &
    k_check$stage == "stage1_predictor_residualization" &
    k_check$basis_adequacy_flag != "no_strong_inadequacy_signal"
)
add_qa("expanded_stage1_inadequacy_retained", ">0 flagged stage1 smooths",
       expanded_stage1_flag_n, "diagnostic", expanded_stage1_flag_n > 0L,
       paste(
         "Even k=250 does not cure all predictor-smooth diagnostics;",
         "alternative bases/areal methods are deferred to P08."
       ))
add_qa("concurvity_finite", TRUE, all(is.finite(concurvity$value)),
       "all finite", all(is.finite(concurvity$value)))
add_qa("moran_statistic_match", TRUE,
       all(residual_moran$statistic_match), "1e-12",
       all(residual_moran$statistic_match))
upstream_ols_moran <- spatial$residual_moran$moran_i[
  spatial$residual_moran$model_id == "ols_log1p_full_reference"
]
upstream_sem_moran <- spatial$residual_moran$moran_i[
  spatial$residual_moran$model_id == "sem_error_full"
]
add_qa("ols_moran_reproduces_step5_3", 0,
       abs(residual_moran$moran_i[residual_moran$model_id == "ols_full"] -
             upstream_ols_moran), NUMERIC_TOLERANCE,
       abs(residual_moran$moran_i[residual_moran$model_id == "ols_full"] -
             upstream_ols_moran) < NUMERIC_TOLERANCE)
add_qa("sem_moran_reproduces_step5_3", 0,
       abs(residual_moran$moran_i[residual_moran$model_id == "sem_full"] -
             upstream_sem_moran), NUMERIC_TOLERANCE,
       abs(residual_moran$moran_i[residual_moran$model_id == "sem_full"] -
             upstream_sem_moran) < NUMERIC_TOLERANCE)
add_qa("source_hashes_current", TRUE,
       identical(input_hashes, c(
         nonspatial = digest::digest(file = NONSPATIAL_PATH, algo = "sha256"),
         spatial_models = digest::digest(file = SPATIAL_PATH, algo = "sha256"),
         spatial_weights = digest::digest(file = WEIGHTS_PATH, algo = "sha256"),
         master = digest::digest(file = MASTER_PATH, algo = "sha256")
       )), "exact",
       identical(input_hashes, c(
         nonspatial = digest::digest(file = NONSPATIAL_PATH, algo = "sha256"),
         spatial_models = digest::digest(file = SPATIAL_PATH, algo = "sha256"),
         spatial_weights = digest::digest(file = WEIGHTS_PATH, algo = "sha256"),
         master = digest::digest(file = MASTER_PATH, algo = "sha256")
       )))

pii_pattern <- paste(
  c("provider_name", "facility_name", "address", "street", "phone",
    "email", "contact", "latitude", "longitude", "child_name",
    "household_id"),
  collapse = "|"
)
output_field_names <- unique(c(
  names(model_specification), names(coefficients_full), names(focus_stability),
  names(stability_full), names(basis_coefficients), names(residualization),
  names(smooth_diagnostics), names(k_check), names(concurvity),
  names(residual_moran), names(model_fit), names(estimand_scaling),
  names(p08_handoff), names(legacy_diagnostic)
))
pii_like_fields <- output_field_names[
  grepl(pii_pattern, output_field_names, ignore.case = TRUE)
]
add_qa("pii_like_output_fields", 0L, length(pii_like_fields), "exact",
       length(pii_like_fields) == 0L,
       paste(
         "GEOID and projected aggregate-tract centroids are public geography;",
         "no person/provider records are retained."
       ))

qa <- dplyr::bind_rows(qa_rows)
if (!all(qa$passed)) {
  print(qa[!qa$passed, ], n = Inf, width = Inf)
  stop("At least one Step 5.4 QA gate failed.", call. = FALSE)
}

primary_fit <- basis_fits[[as.character(PRIMARY_BASIS_K)]]
primary_residual_terms <- primary_fit$residual_terms
primary_residualized_frame <- primary_fit$residualized_data |>
  dplyr::select("GEOID", dplyr::all_of(primary_residual_terms))
coordinate_frame <- tibble::tibble(
  GEOID = model_ids,
  easting_centered_km = model_frame$easting_centered_km,
  northing_centered_km = model_frame$northing_centered_km
)

result <- list(
  metadata = list(
    analysis_scope = paste(
      "Specification sensitivity for descriptive associations with",
      "log1p E2SFCA access; not causal."
    ),
    sample = paste(
      "Exact Step5.2 shared complete-case N=1397, sorted GEOID order;",
      "Queen-W has one retained island and effective Moran N=1396."
    ),
    outcome = "log1p(access_e2sfca)",
    core_models = c(
      "nonspatial OLS full", "Queen-W SEM full", "Spatial+ primary k=100"
    ),
    diagnostic_bridge = paste(
      "Naive spatial GAM uses original z predictors plus the same k=100",
      "coordinate smooth to isolate the residualization-stage difference."
    ),
    spatial_plus = paste(
      "For each predictor separately, fit z_x ~ s(centered projected tract",
      "centroid coordinates, tp, k), REML; freeze residuals without",
      "re-standardization; then fit y ~ all frozen residuals + the same",
      "coordinate smooth and k, REML."
    ),
    two_stage_uncertainty = paste(
      "Reported Spatial+ parametric SE/CI/p are conditional model-based",
      "stage-2 quantities. Stage-1 residualization and smoothing uncertainty",
      "is not propagated; P08 should audit this limitation."
    ),
    basis_adequacy_warning = paste(
      "The prespecified primary k=100 has an outcome k-index below 0.90 with",
      "a small k-check p-value and significant residual Moran signal; it is",
      "not claimed adequate. Post-QA k=250 resolves the outcome-smooth signal",
      "but several stage-1 predictor smooths remain flagged. k=250 is",
      "diagnostic only; alternative bases/areal models are deferred to P08."
    ),
    frozen_tuning = list(
      basis = SMOOTH_BASIS,
      method = SMOOTH_METHOD,
      primary_k = PRIMARY_BASIS_K,
      sensitivity_k = BASIS_SENSITIVITY_K,
      prespecified_k = PRESPECIFIED_BASIS_K,
      post_qa_diagnostic_expansion_k = DIAGNOSTIC_EXPANSION_K,
      select = FALSE,
      gamma = 1,
      nthreads = 1,
      selection_policy = paste(
        "No variable selection; primary remains prespecified k=100; k=250",
        "was added only to diagnose a failed adequacy check, never to replace",
        "the primary or select inference."
      )
    ),
    coordinate_definition = list(
      source = "geometric tract centroids in canonical EPSG:26930",
      centered_easting_m = unname(coordinate_center_m[["X"]]),
      centered_northing_m = unname(coordinate_center_m[["Y"]]),
      model_units = paste(
        "common meter-to-kilometer conversion after centering; no axis",
        "standardization or anisotropic rescaling"
      )
    ),
    predictor_estimand = paste(
      "OLS/SEM use one original complete-case SD. Spatial+ residuals remain",
      "in that original z unit; their empirical residual SD is recorded."
    ),
    rurality_proxy = paste(
      "urban_overlap_share is retained canonically; higher means more urban",
      "and is interpreted inversely for rurality. RUCC is not introduced."
    ),
    residual_moran = paste(
      "Exact Step5.3 Queen-W; analytic randomization plus", MORAN_NSIM,
      "fixed-seed one-sided greater permutations; zero.policy/adjust.n TRUE."
    ),
    source_sha256 = input_hashes,
    software = c(
      R = as.character(getRversion()),
      mgcv = as.character(utils::packageVersion("mgcv")),
      spdep = as.character(utils::packageVersion("spdep"))
    )
  ),
  model_specification = model_specification,
  predictor_dictionary = dictionary,
  coordinate_frame = coordinate_frame,
  estimand_scaling = estimand_scaling,
  primary_residualized_frame = primary_residualized_frame,
  models = list(
    naive_spatial_gam_k100 = naive_gam,
    spatial_plus_k50 = basis_fits[["50"]]$outcome_model,
    spatial_plus_k100 = basis_fits[["100"]]$outcome_model,
    spatial_plus_k150 = basis_fits[["150"]]$outcome_model,
    spatial_plus_k250_postqa_diagnostic =
      basis_fits[["250"]]$outcome_model,
    primary_stage1_models = primary_fit$stage1_models
  ),
  coefficients_full = coefficients_full,
  stability_focus = focus_stability,
  stability_full = stability_full,
  basis_coefficients = basis_coefficients,
  basis_summary = basis_summary,
  residualization = residualization,
  smooth_diagnostics = smooth_diagnostics,
  k_check = k_check,
  concurvity = concurvity,
  residual_moran = residual_moran,
  model_fit = model_fit,
  p08_handoff = p08_handoff,
  legacy_diagnostic = legacy_diagnostic,
  qa = qa
)

dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
atomic_save_rds(result, OUTPUT_PATH)
atomic_write_csv(model_specification, SPECIFICATION_PATH)
atomic_write_csv(coefficients_full, COEFFICIENT_PATH)
atomic_write_csv(focus_stability, FOCUS_PATH)
atomic_write_csv(stability_full, STABILITY_PATH)
atomic_write_csv(basis_coefficients, BASIS_COEFFICIENT_PATH)
atomic_write_csv(basis_summary, BASIS_SUMMARY_PATH)
atomic_write_csv(residualization, RESIDUALIZATION_PATH)
atomic_write_csv(smooth_diagnostics, SMOOTH_PATH)
atomic_write_csv(k_check, K_CHECK_PATH)
atomic_write_csv(concurvity, CONCURVITY_PATH)
atomic_write_csv(residual_moran, MORAN_PATH)
atomic_write_csv(model_fit, FIT_PATH)
atomic_write_csv(estimand_scaling, SCALING_PATH)
atomic_write_csv(p08_handoff, HANDOFF_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

primary_moran <- residual_moran |>
  dplyr::filter(.data$model_id == "spatial_plus_k100")
cat(sprintf(
  paste0(
    "Step 5.4 complete: N=%d; frozen Spatial+ k=%d; focus classes=%s; ",
    "Spatial+ residual Moran I=%.6f (permutation p=%.6g); QA=%d/%d passed.\n"
  ),
  EXPECTED_MODEL_N,
  PRIMARY_BASIS_K,
  paste(focus_stability$stability_class, collapse = "|"),
  primary_moran$moran_i,
  primary_moran$permutation_p_greater,
  sum(qa$passed),
  nrow(qa)
))
