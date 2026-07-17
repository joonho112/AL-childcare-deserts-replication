# Nonspatial model helpers: standardization, HC3 inference, fit, calibration.
#
# WHAT: OLS/logistic building blocks for Step 5.2 -- predictor standardization
#       with stored centers/scales, an HC3 robust coefficient table with BH-
#       adjusted p-values, VIF collinearity diagnostics, discrimination and
#       calibration statistics for logistic fits, a robust block Wald test, and
#       a design-matrix rank/conditioning check.
# WHY:  Provides the aspatial regression evidence -- how covariates predict
#       access and desert status -- and the baseline the spatial models extend.
# KEY:  HC3 is the MacKinnon-White heteroskedasticity-consistent (robust) SE;
#       it does not assume constant error variance and behaves well in moderate
#       samples. p-values across the non-intercept terms are BH-adjusted to
#       control the false discovery rate. For logistic fits, AUC is cross-checked
#       against the Mann-Whitney rank identity, and calibration is summarized by
#       the intercept-in-the-large, the slope, and decile tables.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Standardize the chosen predictors (z-scores with the given prefix), storing
# each variable's center and scale so standardized coefficients can be mapped
# back to native units. Stops on a constant or non-finite predictor.
standardize_frame <- function(data, variables, prefix = "z_") {
  transformed <- data
  parameters <- vector("list", length(variables))
  for (i in seq_along(variables)) {
    variable <- variables[[i]]
    values <- as.numeric(data[[variable]])
    center <- mean(values)
    scale <- stats::sd(values)
    if (!is.finite(scale) || scale <= 0) {
      stop("Cannot standardize constant/nonfinite predictor: ", variable,
           call. = FALSE)
    }
    transformed[[paste0(prefix, variable)]] <- (values - center) / scale
    parameters[[i]] <- data.frame(
      variable = variable,
      standardized_column = paste0(prefix, variable),
      center = center,
      scale = scale,
      stringsAsFactors = FALSE
    )
  }
  list(
    data = transformed,
    parameters = do.call(rbind, parameters)
  )
}

# Coefficient table with HC3 heteroskedasticity-robust standard errors. OLS
# terms get a t statistic on the residual df; logistic terms get a normal z and,
# additionally, odds ratios (exp of the estimate and interval). Non-intercept
# p-values are Benjamini-Hochberg (BH) adjusted to control the false discovery
# rate, and a term dictionary supplies human labels; the intercept row is
# annotated to note it holds all continuous predictors at their sample means.
robust_coefficient_table <- function(
    fit, model_id, outcome, model_family, term_dictionary) {
  covariance <- sandwich::vcovHC(fit, type = "HC3")
  estimates <- stats::coef(fit)
  standard_errors <- sqrt(diag(covariance))
  if (identical(model_family, "ols")) {
    critical <- stats::qt(0.975, df = stats::df.residual(fit))
    statistic <- estimates / standard_errors
    p_values <- 2 * stats::pt(
      abs(statistic), df = stats::df.residual(fit), lower.tail = FALSE
    )
    statistic_name <- "t_HC3"
  } else {
    critical <- stats::qnorm(0.975)
    statistic <- estimates / standard_errors
    p_values <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
    statistic_name <- "z_HC3"
  }
  result <- data.frame(
    model_id = model_id,
    outcome = outcome,
    model_family = model_family,
    term = names(estimates),
    estimate = unname(estimates),
    hc3_se = unname(standard_errors),
    conf_low = unname(estimates - critical * standard_errors),
    conf_high = unname(estimates + critical * standard_errors),
    statistic = unname(statistic),
    statistic_name = statistic_name,
    p_hc3 = unname(p_values),
    stringsAsFactors = FALSE
  )
  result$odds_ratio <- if (identical(model_family, "logistic")) {
    exp(result$estimate)
  } else {
    NA_real_
  }
  result$odds_ratio_conf_low <- if (identical(model_family, "logistic")) {
    exp(result$conf_low)
  } else {
    NA_real_
  }
  result$odds_ratio_conf_high <- if (identical(model_family, "logistic")) {
    exp(result$conf_high)
  } else {
    NA_real_
  }
  result$p_hc3_bh <- NA_real_
  non_intercept <- result$term != "(Intercept)" & is.finite(result$p_hc3)
  result$p_hc3_bh[non_intercept] <- stats::p.adjust(
    result$p_hc3[non_intercept], method = "BH"
  )
  dictionary_index <- match(result$term, term_dictionary$term)
  result$variable <- term_dictionary$variable[dictionary_index]
  result$label <- term_dictionary$label[dictionary_index]
  result$domain <- term_dictionary$domain[dictionary_index]
  result$scale_interpretation <- term_dictionary$scale_interpretation[
    dictionary_index
  ]
  intercept <- result$term == "(Intercept)"
  result$variable[intercept] <- "intercept"
  result$label[intercept] <- "Intercept (all continuous predictors at sample mean)"
  result$domain[intercept] <- "intercept"
  result$scale_interpretation[intercept] <- if (
    identical(model_family, "logistic")
  ) {
    "log odds at average predictor values"
  } else {
    "outcome value at average predictor values"
  }
  result
}

# Collinearity diagnostics: regress each predictor on the others and turn the
# auxiliary R-squared into a variance inflation factor, vif = 1 / (1 - R^2).
# VIF >= 10 flags severe structural collinearity; >= 5 is a caution.
design_vif <- function(data, variables, model_id) {
  rows <- lapply(variables, function(variable) {
    others <- setdiff(variables, variable)
    fit <- stats::lm(
      stats::reformulate(others, response = variable), data = data
    )
    r_squared <- summary(fit)$r.squared
    vif <- 1 / (1 - r_squared)
    data.frame(
      model_id = model_id,
      term = variable,
      tolerance = 1 / vif,
      vif = vif,
      vif_status = if (vif >= 10) {
        "high_structural_collinearity"
      } else if (vif >= 5) {
        "concerning_collinearity"
      } else {
        "below_5"
      },
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# AUC computed directly from the Mann-Whitney rank-sum identity: the
# probability that a random desert tract has a higher predicted risk than a
# random non-desert tract. Serves as an independent cross-check on pROC's AUC.
auc_rank_manual <- function(observed, predicted) {
  observed <- as.integer(observed)
  keep <- !is.na(observed) & is.finite(predicted)
  observed <- observed[keep]
  predicted <- predicted[keep]
  n_case <- sum(observed == 1L)
  n_control <- sum(observed == 0L)
  if (n_case == 0L || n_control == 0L) return(NA_real_)
  ranks <- rank(predicted, ties.method = "average")
  (sum(ranks[observed == 1L]) - n_case * (n_case + 1) / 2) /
    (n_case * n_control)
}

# Discrimination and calibration for a logistic fit: AUC with a DeLong CI (and
# the manual rank AUC as a check), the Brier score (mean squared prediction
# error), Tjur's R-squared (mean predicted risk among events minus non-events),
# McFadden's pseudo-R-squared, and calibration-in-the-large (an intercept fit
# with the linear predictor as an offset) plus the calibration slope.
logistic_fit_statistics <- function(fit, model_id, observed) {
  predicted <- stats::predict(fit, type = "response")
  roc <- pROC::roc(
    response = observed,
    predictor = predicted,
    levels = c(0, 1),
    direction = "<",
    quiet = TRUE
  )
  auc_ci <- as.numeric(pROC::ci.auc(roc, method = "delong"))
  linear_predictor <- stats::predict(fit, type = "link")
  calibration_intercept_fit <- stats::glm(
    observed ~ 1 + offset(linear_predictor), family = stats::binomial()
  )
  calibration_slope_fit <- stats::glm(
    observed ~ linear_predictor, family = stats::binomial()
  )
  data.frame(
    model_id = model_id,
    auc = as.numeric(pROC::auc(roc)),
    auc_manual = auc_rank_manual(observed, predicted),
    auc_ci_low = auc_ci[[1L]],
    auc_ci_high = auc_ci[[3L]],
    brier_score = mean((as.numeric(observed) - predicted)^2),
    tjur_r2 = mean(predicted[observed == 1L]) -
      mean(predicted[observed == 0L]),
    mcfadden_r2 = 1 - fit$deviance / fit$null.deviance,
    calibration_intercept = unname(stats::coef(calibration_intercept_fit)[[1L]]),
    calibration_slope = unname(stats::coef(calibration_slope_fit)[[2L]]),
    stringsAsFactors = FALSE
  )
}

# Calibration table by predicted-risk decile: within each tenth of fitted risk,
# compare the mean predicted probability against the observed desert rate.
calibration_deciles <- function(fit, model_id, observed, n_groups = 10L) {
  predicted <- as.numeric(stats::predict(fit, type = "response"))
  ordering <- order(predicted, seq_along(predicted))
  group <- integer(length(predicted))
  group[ordering] <- ceiling(seq_along(ordering) * n_groups / length(ordering))
  rows <- lapply(seq_len(n_groups), function(index) {
    in_group <- group == index
    data.frame(
      model_id = model_id,
      calibration_group = index,
      n = sum(in_group),
      predicted_min = min(predicted[in_group]),
      predicted_max = max(predicted[in_group]),
      mean_predicted = mean(predicted[in_group]),
      observed_desert_rate = mean(observed[in_group]),
      observed_minus_predicted = mean(observed[in_group]) -
        mean(predicted[in_group]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Joint (block) Wald test that a set of terms is simultaneously zero, using the
# HC3 covariance. Reported as an F test (with residual df) for OLS and a
# chi-square test for logistic models.
robust_block_wald <- function(fit, terms, model_family) {
  estimates <- stats::coef(fit)[terms]
  covariance <- sandwich::vcovHC(fit, type = "HC3")[terms, terms, drop = FALSE]
  statistic_chisq <- as.numeric(
    t(estimates) %*% solve(covariance, estimates)
  )
  degrees_freedom <- length(terms)
  if (identical(model_family, "ols")) {
    statistic <- statistic_chisq / degrees_freedom
    p_value <- stats::pf(
      statistic, degrees_freedom, stats::df.residual(fit), lower.tail = FALSE
    )
    distribution <- "F_HC3"
    denominator_df <- stats::df.residual(fit)
  } else {
    statistic <- statistic_chisq
    p_value <- stats::pchisq(
      statistic, degrees_freedom, lower.tail = FALSE
    )
    distribution <- "chi_square_HC3"
    denominator_df <- NA_real_
  }
  c(
    statistic = statistic,
    numerator_df = degrees_freedom,
    denominator_df = denominator_df,
    p_value = p_value,
    distribution = distribution
  )
}

# Design-matrix conditioning check: column rank, whether it is full rank, any
# aliased (linearly dependent) terms, and the condition number -- an early
# warning for numerical identifiability problems.
matrix_rank_diagnostics <- function(fit, model_id) {
  design <- stats::model.matrix(fit)
  aliased <- is.na(stats::coef(fit))
  data.frame(
    model_id = model_id,
    n = nrow(design),
    n_columns = ncol(design),
    rank = qr(design)$rank,
    full_column_rank = qr(design)$rank == ncol(design),
    n_aliased = sum(aliased),
    aliased_terms = paste(names(aliased)[aliased], collapse = "|"),
    condition_number = kappa(design, exact = TRUE),
    stringsAsFactors = FALSE
  )
}
