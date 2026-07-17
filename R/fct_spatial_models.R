# Spatial diagnostics and models: neighbor summaries, SAR/SEM, impacts.
#
# WHAT: The Step 5.3 spatial toolkit -- warning capture, neighbor-graph and
#       connected-component summaries, residual Moran's I, Rao score (LM)
#       specification tests, coefficient/parameter extractors for OLS and
#       spatialreg Sarlm fits, exact SAR impact decomposition, fit and
#       numerical-convergence rows, and a storage sanitizer.
# WHY:  Fits and audits the spatial-lag (SAR) and spatial-error (SEM) models on
#       Queen-contiguity, row-standardized weights, testing whether the
#       covariate-access associations survive accounting for spatial structure.
# KEY:  SAR (lag): y = rho*W*y + X*beta + e, where a tract's outcome depends on
#       its neighbors' outcomes. SEM (error): y = X*beta + u, u = lambda*W*u + e,
#       where only the disturbance is spatially correlated. rho/lambda are the
#       spatial parameters. Reported "parameter-space bounds" are the optimizer's
#       feasibility interval, NOT confidence intervals. Islands (zero neighbors)
#       are kept via zero.policy; SAR impacts use the exact dense inverse so a
#       zero-weight row is handled correctly.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Evaluate an expression while collecting (and muffling) any warnings instead of
# letting them abort or print. Lets the pipeline record spatialreg convergence
# and asymptotic messages alongside the result while keeping scripted runs quiet.
capture_warnings <- function(expr) {
  warning_messages <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(condition) {
      warning_messages <<- c(warning_messages, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = unique(warning_messages))
}

# One-row summary of the neighbor graph and its weights: degree distribution,
# directed/undirected link counts, islands, connected components, symmetry, the
# weights style and zero.policy, and checks that non-island rows are row-
# standardized to 1 while island rows sum to 0.
spatial_nb_summary <- function(nb, listw, universe) {
  degrees <- spdep::card(nb)
  row_sums <- vapply(listw$weights, sum, numeric(1))
  components <- spdep::n.comp.nb(nb)
  tibble::tibble(
    universe = universe,
    n_tracts = length(nb),
    n_effective_nonisland = length(nb) - sum(degrees == 0L),
    n_directed_links = sum(degrees),
    n_undirected_links = sum(degrees) / 2,
    min_neighbors = min(degrees),
    median_neighbors = stats::median(degrees),
    mean_neighbors = mean(degrees),
    max_neighbors = max(degrees),
    n_islands = sum(degrees == 0L),
    n_components = components$nc,
    topology_symmetric = spdep::is.symmetric.nb(nb, verbose = FALSE),
    weights_style = listw$style,
    zero_policy = isTRUE(attr(listw, "zero.policy")),
    row_standardized_nonislands = all(
      abs(row_sums[degrees > 0L] - 1) < 1e-12
    ),
    island_row_sums_zero = all(abs(row_sums[degrees == 0L]) < 1e-12)
  )
}

# Per-tract neighbor count, connected-component id, and island flag.
spatial_nb_membership <- function(nb, geoid, universe) {
  components <- spdep::n.comp.nb(nb)
  degrees <- spdep::card(nb)
  tibble::tibble(
    universe = universe,
    GEOID = as.character(geoid),
    n_neighbors = as.integer(degrees),
    component_id = as.integer(components$comp.id),
    is_island = degrees == 0L
  )
}

# Collapse the membership table to one row per connected component (tract and
# island counts, plus the GEOID range) to report the graph's structure.
spatial_component_summary <- function(membership) {
  membership |>
    dplyr::group_by(.data$universe, .data$component_id) |>
    dplyr::summarise(
      n_tracts = dplyr::n(),
      n_islands = sum(.data$is_island),
      first_geoid = min(.data$GEOID),
      last_geoid = max(.data$GEOID),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$universe, .data$component_id)
}

# Moran's I on model residuals -- the key check for spatial autocorrelation
# LEFT OVER after fitting. Runs the analytic test and a permutation test (fixed
# seed), one-sided "greater"; strong residual clustering signals that spatial
# structure remains unmodeled.
residual_moran_diagnostic <- function(
    residual, listw, geoid, model_id, residual_role, seed, nsim = 9999L) {
  residual <- as.numeric(residual)
  names(residual) <- as.character(geoid)
  analytic <- spdep::moran.test(
    residual,
    listw,
    randomisation = TRUE,
    zero.policy = TRUE,
    alternative = "greater",
    spChk = TRUE,
    adjust.n = TRUE
  )
  set.seed(seed)
  permutation <- spdep::moran.mc(
    residual,
    listw,
    nsim = nsim,
    zero.policy = TRUE,
    alternative = "greater",
    spChk = TRUE,
    adjust.n = TRUE,
    return_boot = FALSE
  )
  n_islands <- sum(spdep::card(listw$neighbours) == 0L)
  tibble::tibble(
    model_id = model_id,
    residual_role = residual_role,
    n = length(residual),
    n_islands = n_islands,
    n_effective_adjust_n = length(residual) - n_islands,
    zero_policy = TRUE,
    analytic_adjust_n = TRUE,
    alternative = "greater",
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
    ) < 1e-12
  )
}

# Rao score (Lagrange multiplier) specification tests that distinguish spatial-
# lag from spatial-error dependence: RSlag/RSerr, their robust adjusted forms
# (which stay valid in the presence of the other kind of dependence), and the
# joint SARMA test. These guide whether to prefer a SAR or SEM specification.
extract_rs_tests <- function(test_list, model_id, model_role) {
  dplyr::bind_rows(lapply(names(test_list), function(test_name) {
    test_result <- test_list[[test_name]]
    tibble::tibble(
      model_id = model_id,
      model_role = model_role,
      test = test_name,
      statistic = unname(test_result$statistic),
      df = unname(test_result$parameter),
      p_value = test_result$p.value,
      robust_adjusted = grepl("^adj", test_name),
      interpretation = dplyr::case_when(
        test_name == "RSerr" ~ "unadjusted Rao score spatial-error diagnostic",
        test_name == "RSlag" ~ "unadjusted Rao score spatial-lag diagnostic",
        test_name == "adjRSerr" ~ "adjusted/robust Rao score spatial-error diagnostic",
        test_name == "adjRSlag" ~ "adjusted/robust Rao score spatial-lag diagnostic",
        test_name == "SARMA" ~ "joint lag/error Rao score diagnostic",
        TRUE ~ "Rao score spatial-dependence diagnostic"
      )
    )
  }))
}

# Coefficient table for either an OLS lm (t statistic, model-based SE) or a
# spatialreg Sarlm fit (asymptotic z). Inference is explicitly labeled as
# descriptive and model-based -- not heteroskedasticity-robust and not causal.
extract_model_coefficients <- function(
    model, model_id, model_role, model_family) {
  if (inherits(model, "lm") && !inherits(model, "Sarlm")) {
    matrix <- summary(model)$coefficients
    statistic_name <- "t"
    inference <- "ordinary OLS model-based SE"
    critical_value <- stats::qt(.975, df = stats::df.residual(model))
    confidence_method <- paste0(
      "95% t interval, residual df=", stats::df.residual(model)
    )
  } else if (inherits(model, "Sarlm")) {
    # spatialreg emits an informational message that the response is treated
    # as known when producing asymptotic summaries. The assumption is stated
    # explicitly in the output metadata, so keep scripted runs quiet here.
    matrix <- suppressMessages(summary(model))$Coef
    statistic_name <- "z"
    inference <- "spatialreg asymptotic model-based SE"
    critical_value <- stats::qnorm(.975)
    confidence_method <- "95% asymptotic normal interval"
  } else {
    stop("Unsupported model class for coefficient extraction.", call. = FALSE)
  }
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    model_family = model_family,
    term = rownames(matrix),
    estimate = as.numeric(matrix[, 1L]),
    std_error = as.numeric(matrix[, 2L]),
    statistic = as.numeric(matrix[, 3L]),
    statistic_name = statistic_name,
    p_value = as.numeric(matrix[, 4L]),
    ci_low = as.numeric(matrix[, 1L]) - critical_value *
      as.numeric(matrix[, 2L]),
    ci_high = as.numeric(matrix[, 1L]) + critical_value *
      as.numeric(matrix[, 2L]),
    confidence_level = .95,
    confidence_method = confidence_method,
    inference = inference,
    inference_scope = paste(
      "Model-based descriptive association; not heteroskedasticity-robust,",
      "not causal, and individual terms may be collinearity-sensitive."
    )
  )
}

# Extract the spatial parameter -- rho for a lag model, lambda for an error
# model -- with its SE, z, and p, plus a likelihood-ratio test against the OLS
# reference. The reported interval is the optimizer's feasible parameter space,
# NOT a confidence interval.
extract_spatial_parameter <- function(
    model, ols_reference, model_id, model_role) {
  if (!inherits(model, "Sarlm")) {
    stop("Spatial parameter extraction requires a Sarlm object.", call. = FALSE)
  }
  parameter <- if (identical(model$type, "lag")) "rho" else "lambda"
  estimate <- if (parameter == "rho") model$rho else model$lambda
  std_error <- if (parameter == "rho") model$rho.se else model$lambda.se
  likelihood_ratio <- 2 * (
    as.numeric(stats::logLik(model)) -
      as.numeric(stats::logLik(ols_reference))
  )
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    parameter = parameter,
    estimate = unname(estimate),
    std_error = unname(std_error),
    z_value = unname(estimate / std_error),
    p_value = 2 * stats::pnorm(abs(estimate / std_error), lower.tail = FALSE),
    parameter_space_lower = model$interval[[1L]],
    parameter_space_upper = model$interval[[2L]],
    distance_to_nearest_parameter_space_bound = min(
      estimate - model$interval[[1L]], model$interval[[2L]] - estimate
    ),
    interval_role = paste(
      "Feasible optimization/parameter-space bounds from spatialreg;",
      "not a confidence interval."
    ),
    likelihood_ratio_vs_ols = likelihood_ratio,
    likelihood_ratio_df = 1L,
    likelihood_ratio_p = stats::pchisq(
      likelihood_ratio, df = 1L, lower.tail = FALSE
    ),
    inference_scope = paste(
      "Maximum-likelihood model-based spatial parameter; descriptive and",
      "conditional on the prespecified Queen-W specification."
    )
  )
}

# Decompose a SAR lag model's marginal effects into direct (own-tract),
# indirect (spillover through neighbors), and total impacts. See the note below
# on why these effects use the exact dense spatial multiplier rather than the
# row-standardized shortcut.
extract_sar_impacts <- function(model, listw, model_id, model_role) {
  if (!inherits(model, "Sarlm") || !identical(model$type, "lag")) {
    stop("Impacts are defined here only for SAR lag models.", call. = FALSE)
  }
  # spatialreg's default total multiplier for row-standardized weights is
  # 1 / (1 - rho). That identity assumes every row sums to one and therefore
  # slightly overstates average total effects when zero.policy retains an
  # island with a zero row. Compute S = (I - rho W)^-1 on the actual matrix so
  # direct, indirect, and total effects include the island exactly.
  impact_reference <- spatialreg::impacts(model, listw = listw)
  variables <- sub(" dy/dx$", "", attr(impact_reference, "bnames"))
  coefficients <- unname(model$coefficients[variables])
  if (length(coefficients) != length(variables) ||
      any(!is.finite(coefficients))) {
    stop("Could not align SAR coefficients to impact variables.", call. = FALSE)
  }
  weights_matrix <- spdep::listw2mat(listw)
  n <- nrow(weights_matrix)
  if (n != ncol(weights_matrix) || n != length(model$residuals)) {
    stop("SAR impact matrix/model dimensions do not align.", call. = FALSE)
  }
  spatial_multiplier <- solve(diag(n) - model$rho * weights_matrix)
  direct_multiplier <- mean(diag(spatial_multiplier))
  total_multiplier <- mean(rowSums(spatial_multiplier))
  direct <- coefficients * direct_multiplier
  total <- coefficients * total_multiplier
  indirect <- total - direct
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    variable = variables,
    direct = direct,
    indirect = indirect,
    total = total,
    additivity_error = as.numeric(
      direct + indirect - total
    ),
    direct_multiplier = direct_multiplier,
    total_multiplier = total_multiplier,
    n_zero_weight_rows = sum(rowSums(abs(weights_matrix)) == 0),
    impact_method = "exact_dense_inverse_including_zero_rows",
    inference_scope = paste(
      "Exact point impacts for the fitted row-standardized W matrix; no",
      "simulation-based impact SE is claimed. SEM has no lag spillover impact."
    )
  )
}

# One-row fit summary: log-likelihood, AIC/BIC, residual sigma and RMSE, the
# spatial parameter (NA for OLS), and any captured warnings.
model_fit_row <- function(
    model, model_id, model_role, model_family, n_effective_nonisland,
    warning_messages = character()) {
  likelihood <- stats::logLik(model)
  residual <- stats::residuals(model)
  spatial_parameter <- if (inherits(model, "Sarlm")) {
    if (identical(model$type, "lag")) unname(model$rho) else unname(model$lambda)
  } else {
    NA_real_
  }
  sigma <- if (inherits(model, "Sarlm")) {
    sqrt(model$s2)
  } else {
    summary(model)$sigma
  }
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    model_family = model_family,
    n = length(residual),
    n_effective_nonisland = n_effective_nonisland,
    n_parameters_loglik = attr(likelihood, "df"),
    log_likelihood = as.numeric(likelihood),
    aic = stats::AIC(model),
    bic = stats::BIC(model),
    sigma = sigma,
    residual_rmse = sqrt(mean(residual^2)),
    spatial_parameter = spatial_parameter,
    warning_count = length(warning_messages),
    warnings = paste(warning_messages, collapse = " | ")
  )
}

# Numerical-convergence audit for an ML spatial fit: optimizer metadata,
# whether the spatial parameter lies strictly inside its feasible interval, and
# whether every SE, coefficient, covariance, residual, fitted value, and the
# log-likelihood is finite. numerical_passed is the all-clear gate combining
# these with a zero-warning requirement.
spatial_convergence_row <- function(
    model, model_id, model_role, warning_messages = character()) {
  parameter <- if (identical(model$type, "lag")) model$rho else model$lambda
  standard_error <- if (identical(model$type, "lag")) {
    model$rho.se
  } else {
    model$lambda.se
  }
  coefficient_matrix <- suppressMessages(summary(model))$Coef
  covariance <- model$resvar
  residual_values <- stats::residuals(model)
  fitted_values <- suppressMessages(stats::fitted(model))
  log_likelihood <- as.numeric(stats::logLik(model))
  tibble::tibble(
    model_id = model_id,
    model_role = model_role,
    model_type = model$type,
    method = model$method,
    asymptotic_se = isTRUE(model$ase),
    optimizer_calls = as.integer(model$f_calls),
    optimizer_maximum = unname(model$opt$maximum),
    optimizer_objective = as.numeric(model$opt$objective),
    parameter_space_lower = model$interval[[1L]],
    parameter_space_upper = model$interval[[2L]],
    interval_role = paste(
      "Feasible optimization/parameter-space bounds from spatialreg;",
      "not a confidence interval."
    ),
    parameter_within_parameter_space =
      parameter > model$interval[[1L]] && parameter < model$interval[[2L]],
    spatial_parameter_se_finite = is.finite(standard_error) && standard_error > 0,
    coefficients_finite = all(is.finite(coefficient_matrix[, 1L])),
    coefficient_se_finite = all(is.finite(coefficient_matrix[, 2L])) &&
      all(coefficient_matrix[, 2L] > 0),
    covariance_finite = all(is.finite(covariance)),
    residuals_finite = all(is.finite(residual_values)),
    fitted_finite = all(is.finite(fitted_values)),
    loglik_finite = is.finite(log_likelihood),
    warning_count = length(warning_messages),
    warnings = paste(warning_messages, collapse = " | "),
    numerical_passed =
      parameter > model$interval[[1L]] && parameter < model$interval[[2L]] &&
      is.finite(standard_error) && standard_error > 0 &&
      all(is.finite(coefficient_matrix)) && all(is.finite(covariance)) &&
      all(is.finite(residual_values)) &&
      all(is.finite(fitted_values)) &&
      is.finite(log_likelihood) &&
      length(warning_messages) == 0L
  )
}

# Prepare a fitted Sarlm object for on-disk storage: drop volatile timings and
# pin the formula so the saved model is stable and reproducible.
sanitize_sarlm_for_storage <- function(model, formula) {
  model$timings <- NULL
  model$call$formula <- formula
  model
}
