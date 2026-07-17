# Spatial+ audit: separating spatially-smooth from local variation.
#
# WHAT: The Step 5.4 Spatial+ procedure (Dupont, Wood & Augustin 2022) built on
#       mgcv thin-plate coordinate smooths -- formula/warning helpers, GAM
#       smooth and k-check extractors, the two-stage residualize-then-refit
#       engine, parametric-term and concurvity extractors, residual Moran's I,
#       and a cross-specification stability screen.
# WHY:  Probes whether the covariate-access associations are confounded by
#       spatial structure. If a covariate only looks important because it shares
#       a smooth spatial trend with access, Spatial+ removes that shared trend
#       and shows what local variation remains.
# KEY:  Stage 1 regresses each predictor on a coordinate-only 2-D thin-plate
#       smooth and keeps the RESIDUAL (the predictor's local, non-smooth part).
#       Stage 2 regresses the (log1p) outcome on the same smooth plus those
#       residuals, so both sides are purged of the common spatial field. k = 100
#       is the primary basis size; residuals are NOT re-standardized, so a
#       coefficient is per 1 SD of the predictor's post-smooth component.
#       Diagnostics (k-check, concurvity) are reported but never drive selection.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Build a GAM formula whose spatial term is a 2-D thin-plate regression spline
# over the centered easting/northing coordinates (basis size k), plus any linear
# terms. baseenv() gives the formula a clean, deterministic environment.
make_tp_formula <- function(response, linear_terms = character(), k = 100L) {
  smooth_term <- sprintf(
    "s(easting_centered_km, northing_centered_km, bs = 'tp', k = %d)",
    as.integer(k)
  )
  rhs <- paste(c(smooth_term, linear_terms), collapse = " + ")
  stats::as.formula(paste(response, "~", rhs), env = baseenv())
}

# Evaluate a GAM fit while collecting (and muffling) its warnings, so basis or
# convergence messages are recorded rather than printed.
capture_gam_warnings <- function(expr) {
  messages <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = unique(messages))
}

# Pull the single spatial-smooth row from a GAM summary: its effective degrees
# of freedom (edf, i.e. how wiggly the fitted surface is), reference df, the
# F/Chi.sq statistic and model-based p, and overall fit (adjusted R-squared,
# deviance explained, scale). Errors unless exactly one smooth is present.
extract_gam_smooth_row <- function(
    model, model_id, stage, variable, basis_k, warning_messages = character()) {
  model_summary <- summary(model)
  smooth_table <- model_summary$s.table
  if (is.null(smooth_table) || nrow(smooth_table) != 1L) {
    stop("Expected exactly one spatial smooth in GAM.", call. = FALSE)
  }
  statistic_column <- intersect(c("F", "Chi.sq"), colnames(smooth_table))
  p_column <- grep("p-value", colnames(smooth_table), value = TRUE)
  if (length(statistic_column) != 1L || length(p_column) != 1L) {
    stop("Could not identify GAM smooth statistic columns.", call. = FALSE)
  }
  data.frame(
    model_id = model_id,
    stage = stage,
    variable = variable,
    basis = "thin_plate_regression_spline_2d",
    basis_k = as.integer(basis_k),
    method = model$method,
    smooth_edf = as.numeric(smooth_table[1L, "edf"]),
    smooth_ref_df = as.numeric(smooth_table[1L, "Ref.df"]),
    smooth_statistic = as.numeric(smooth_table[1L, statistic_column]),
    smooth_p_model_based = as.numeric(smooth_table[1L, p_column]),
    adjusted_r_squared = unname(model_summary$r.sq),
    deviance_explained = unname(model_summary$dev.expl),
    scale_estimate = unname(model_summary$scale),
    converged = isTRUE(model$converged),
    warning_count = length(warning_messages),
    warnings = paste(warning_messages, collapse = " | "),
    stringsAsFactors = FALSE
  )
}

# Basis-adequacy diagnostic (mgcv::k.check): compares the smooth's edf to its
# basis dimension k'. A low k-index with a small permutation p can indicate the
# basis is too small. Reported as a flag only -- it never drives model selection
# (the interpretation string says as much).
extract_k_check_row <- function(
    model, model_id, stage, variable, basis_k, seed, n_rep = 400L) {
  set.seed(seed)
  checked <- mgcv::k.check(
    model, subsample = nrow(model$model) + 1L, n.rep = as.integer(n_rep)
  )
  if (is.null(dim(checked)) || nrow(checked) != 1L) {
    stop("Expected one k-check row for one spatial smooth.", call. = FALSE)
  }
  k_prime <- as.numeric(checked[1L, "k'"])
  edf <- as.numeric(checked[1L, "edf"])
  k_index <- as.numeric(checked[1L, "k-index"])
  k_check_p <- as.numeric(checked[1L, "p-value"])
  edf_fraction_of_k_prime <- edf / k_prime
  basis_adequacy_flag <- if (
      k_check_p <= .05 &&
        (k_index < .90 || edf_fraction_of_k_prime >= .90)) {
    "basis_inadequacy_signal"
  } else if (k_check_p <= .05) {
    "basis_caution_signal"
  } else {
    "no_strong_inadequacy_signal"
  }
  data.frame(
    model_id = model_id,
    stage = stage,
    variable = variable,
    basis_k = as.integer(basis_k),
    k_prime = k_prime,
    edf = edf,
    edf_fraction_of_k_prime = edf_fraction_of_k_prime,
    k_index = k_index,
    k_check_p = k_check_p,
    basis_adequacy_flag = basis_adequacy_flag,
    k_check_n_rep = as.integer(n_rep),
    k_check_seed = as.integer(seed),
    interpretation = paste(
      "Low k-index with small permutation p can indicate inadequate basis",
      "dimension; it is a diagnostic, not a selection rule."
    ),
    stringsAsFactors = FALSE
  )
}

# The two-stage Spatial+ engine. Stage 1: regress each predictor on a
# coordinate-only thin-plate smooth and keep the residual -- the predictor's
# local component after removing smooth spatial trend -- recording how much
# variance survives. Stage 2: regress the log1p access outcome on the same
# smooth plus those predictor residuals, so both sides are purged of the shared
# spatial field. Residuals are NOT re-standardized, so a coefficient is per 1 SD
# of the predictor's post-smooth component. REML smoothing; basis size = basis_k.
fit_spatial_plus_basis <- function(
    data, predictor_terms, basis_k, method = "REML", seed_base = 54000000L,
    keep_stage1_models = FALSE) {
  stage_data <- data
  residual_terms <- paste0("spplus_", predictor_terms)
  residualization_rows <- vector("list", length(predictor_terms))
  smooth_rows <- vector("list", length(predictor_terms))
  k_check_rows <- vector("list", length(predictor_terms))
  stage1_models <- if (keep_stage1_models) {
    stats::setNames(vector("list", length(predictor_terms)), predictor_terms)
  } else {
    NULL
  }
  stage1_warning_count <- 0L

  # Stage 1: residualize each predictor on its coordinate-only spatial smooth.
  for (i in seq_along(predictor_terms)) {
    predictor <- predictor_terms[[i]]
    formula <- make_tp_formula(predictor, k = basis_k)
    captured <- capture_gam_warnings(mgcv::gam(
      formula = formula,
      data = stage_data,
      family = stats::gaussian(link = "identity"),
      method = method,
      select = FALSE,
      gamma = 1,
      na.action = stats::na.fail,
      control = mgcv::gam.control(nthreads = 1)
    ))
    fit <- captured$value
    stage1_warning_count <- stage1_warning_count + length(captured$warnings)
    residual <- as.numeric(stats::residuals(fit, type = "response"))
    residual_term <- residual_terms[[i]]
    stage_data[[residual_term]] <- residual
    original <- as.numeric(stage_data[[predictor]])
    residualization_rows[[i]] <- data.frame(
      basis_k = as.integer(basis_k),
      variable = sub("^z_", "", predictor),
      original_term = predictor,
      residual_term = residual_term,
      n = length(residual),
      original_mean = mean(original),
      original_sd = stats::sd(original),
      residual_mean = mean(residual),
      residual_sd_in_original_z_units = stats::sd(residual),
      variance_remaining_share = stats::var(residual) / stats::var(original),
      original_residual_correlation = stats::cor(original, residual),
      residual_rescaled = FALSE,
      coefficient_estimand = paste(
        "one original complete-case SD unit of the predictor's component",
        "remaining after its coordinate-only thin-plate smooth; residuals",
        "are not re-standardized"
      ),
      stringsAsFactors = FALSE
    )
    model_id <- paste0("stage1_", predictor, "_k", basis_k)
    smooth_rows[[i]] <- extract_gam_smooth_row(
      fit, model_id, "stage1_predictor_residualization",
      sub("^z_", "", predictor), basis_k, captured$warnings
    )
    k_check_rows[[i]] <- extract_k_check_row(
      fit, model_id, "stage1_predictor_residualization",
      sub("^z_", "", predictor), basis_k,
      seed = seed_base + basis_k * 100L + i
    )
    if (keep_stage1_models) stage1_models[[predictor]] <- fit
  }

  # Stage 2: refit the outcome on the shared smooth plus the stage-1 residuals.
  outcome_formula <- make_tp_formula(
    "y_access_log1p", linear_terms = residual_terms, k = basis_k
  )
  outcome_capture <- capture_gam_warnings(mgcv::gam(
    formula = outcome_formula,
    data = stage_data,
    family = stats::gaussian(link = "identity"),
    method = method,
    select = FALSE,
    gamma = 1,
    na.action = stats::na.fail,
    control = mgcv::gam.control(nthreads = 1)
  ))
  outcome_model <- outcome_capture$value
  outcome_model_id <- paste0("spatial_plus_k", basis_k)
  outcome_smooth <- extract_gam_smooth_row(
    outcome_model, outcome_model_id, "stage2_outcome", "y_access_log1p",
    basis_k, outcome_capture$warnings
  )
  outcome_k_check <- extract_k_check_row(
    outcome_model, outcome_model_id, "stage2_outcome", "y_access_log1p",
    basis_k, seed = seed_base + basis_k * 100L + 99L
  )

  list(
    basis_k = as.integer(basis_k),
    method = method,
    residual_terms = residual_terms,
    residualized_data = stage_data,
    residualization = do.call(rbind, residualization_rows),
    stage1_smooth_diagnostics = do.call(rbind, smooth_rows),
    stage1_k_check = do.call(rbind, k_check_rows),
    stage1_models = stage1_models,
    outcome_model = outcome_model,
    outcome_smooth_diagnostics = outcome_smooth,
    outcome_k_check = outcome_k_check,
    warning_count = stage1_warning_count + length(outcome_capture$warnings),
    warnings = unique(c(
      unlist(lapply(smooth_rows, function(x) x$warnings), use.names = FALSE),
      outcome_capture$warnings
    ))
  )
}

# Parametric (linear) coefficients of the residualized predictors from the
# stage-2 GAM, with t inference conditional on the REML smoothing parameters.
# Stage-1 residualization uncertainty is not propagated; not robust, not causal.
extract_gam_parametric <- function(
    model, model_id, model_role, term_prefix = "spplus_",
    model_family = "SpatialPlus_GAM") {
  table <- summary(model)$p.table
  keep <- rownames(table) != "(Intercept)"
  table <- table[keep, , drop = FALSE]
  residual_df <- stats::df.residual(model)
  critical <- stats::qt(.975, df = residual_df)
  data.frame(
    model_id = model_id,
    model_role = model_role,
    model_family = model_family,
    term = rownames(table),
    variable = sub(paste0("^", term_prefix, "z_"), "", rownames(table)),
    estimate = as.numeric(table[, 1L]),
    std_error = as.numeric(table[, 2L]),
    statistic = as.numeric(table[, 3L]),
    statistic_name = "t_model_based_conditional_on_smoothing",
    p_value = as.numeric(table[, 4L]),
    ci_low = as.numeric(table[, 1L]) - critical * as.numeric(table[, 2L]),
    ci_high = as.numeric(table[, 1L]) + critical * as.numeric(table[, 2L]),
    confidence_level = .95,
    confidence_method = paste0(
      "95% t interval conditional on smoothing parameters; residual df=",
      format(residual_df, digits = 10)
    ),
    inference_scope = paste(
      "Model-based descriptive association conditional on REML smoothing;",
      "stage-1 covariate residualization/smoothing uncertainty is not",
      "propagated; not causal and not heteroskedasticity-robust."
    ),
    stringsAsFactors = FALSE
  )
}

# Concurvity (mgcv::concurvity) in long form: the smooth-model analogue of
# collinearity, measuring how far the spatial smooth and each linear term can
# mimic one another. High concurvity warns that the smooth and a covariate
# compete to explain the same variation -- central to reading a Spatial+ fit.
extract_concurvity_long <- function(model, model_id, model_role, basis_k) {
  values <- mgcv::concurvity(model, full = TRUE)
  rows <- expand.grid(
    diagnostic = rownames(values),
    term = colnames(values),
    stringsAsFactors = FALSE
  )
  rows$value <- as.numeric(values[cbind(
    match(rows$diagnostic, rownames(values)),
    match(rows$term, colnames(values))
  )])
  rows$model_id <- model_id
  rows$model_role <- model_role
  rows$basis_k <- as.integer(basis_k)
  rows[, c("model_id", "model_role", "basis_k", "diagnostic", "term", "value")]
}

# Moran's I on the Spatial+ residuals (analytic plus permutation), checking
# whether spatial autocorrelation remains after the smooth-plus-residuals fit.
residual_moran_plus <- function(
    residual, listw, geoid, model_id, residual_role, seed, nsim = 9999L) {
  residual <- as.numeric(residual)
  names(residual) <- as.character(geoid)
  analytic <- spdep::moran.test(
    residual, listw, randomisation = TRUE, zero.policy = TRUE,
    alternative = "greater", spChk = TRUE, adjust.n = TRUE
  )
  set.seed(seed)
  permutation <- spdep::moran.mc(
    residual, listw, nsim = nsim, zero.policy = TRUE,
    alternative = "greater", spChk = TRUE, adjust.n = TRUE,
    return_boot = FALSE
  )
  n_islands <- sum(spdep::card(listw$neighbours) == 0L)
  data.frame(
    model_id = model_id,
    residual_role = residual_role,
    n = length(residual),
    n_islands = n_islands,
    n_effective_adjust_n = length(residual) - n_islands,
    moran_i = unname(analytic$estimate[["Moran I statistic"]]),
    expectation = unname(analytic$estimate[["Expectation"]]),
    variance = unname(analytic$estimate[["Variance"]]),
    analytic_z = unname(analytic$statistic),
    analytic_p_greater = analytic$p.value,
    permutation_i = unname(permutation$statistic),
    permutation_p_greater = permutation$p.value,
    permutation_nsim = as.integer(nsim),
    permutation_seed = as.integer(seed),
    statistic_match = abs(
      unname(analytic$estimate[["Moran I statistic"]]) -
        unname(permutation$statistic)
    ) < 1e-12,
    zero_policy = TRUE,
    adjust_n = TRUE,
    stringsAsFactors = FALSE
  )
}

# Cross-specification robustness screen: for each predictor, compare its
# coefficient across OLS, Queen-W SEM, and the primary Spatial+ fit. A sign flip
# marks the estimate as a "specification hostage"; otherwise it is direction-
# and-interval robust or direction-stable but interval-sensitive. A cautious
# DESCRIPTIVE screen -- not evidence of causal robustness.
classify_specification_stability <- function(coefficient_table) {
  split_rows <- split(coefficient_table, coefficient_table$variable)
  rows <- lapply(split_rows, function(x) {
    x <- x[match(c("ols_full", "sem_full", "spatial_plus_primary"),
                 x$specification_id), , drop = FALSE]
    if (anyNA(x$specification_id)) {
      stop("Core specification is missing from coefficient comparison.",
           call. = FALSE)
    }
    signs <- sign(x$estimate)
    same_sign <- length(unique(signs)) == 1L && all(signs != 0)
    excludes_zero <- x$ci_low > 0 | x$ci_high < 0
    stability <- if (!same_sign) {
      "specification_hostage_sign_change"
    } else if (all(excludes_zero)) {
      "direction_and_interval_robust"
    } else {
      "direction_stable_interval_sensitive"
    }
    data.frame(
      variable = x$variable[[1L]],
      ols_estimate = x$estimate[x$specification_id == "ols_full"],
      sem_estimate = x$estimate[x$specification_id == "sem_full"],
      spatial_plus_estimate = x$estimate[
        x$specification_id == "spatial_plus_primary"
      ],
      spatial_plus_minus_ols = x$estimate[
        x$specification_id == "spatial_plus_primary"
      ] - x$estimate[x$specification_id == "ols_full"],
      spatial_plus_minus_sem = x$estimate[
        x$specification_id == "spatial_plus_primary"
      ] - x$estimate[x$specification_id == "sem_full"],
      max_pairwise_absolute_difference = max(x$estimate) - min(x$estimate),
      sign_consistent = same_sign,
      n_intervals_excluding_zero = sum(excludes_zero),
      stability_class = stability,
      classification_scope = paste(
        "Cautious descriptive screen across OLS, Queen-W SEM, and primary",
        "Spatial+ only; not evidence of causal robustness."
      ),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}
