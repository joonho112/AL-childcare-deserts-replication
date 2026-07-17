# Bivariate-association helpers: standardization, correlation, effect sizes.
#
# WHAT: Building blocks for Step 5.1 -- z-scoring, Pearson/Spearman correlation
#       with intervals, standardized OLS and MM-robust slopes with HC3 robust
#       SEs, Hedges' g for the desert-vs-not-desert gap, and a standardized
#       logistic odds ratio.
# WHY:  Quantifies how each socioeconomic covariate relates to access and to
#       desert status one predictor at a time, before the multivariable models.
# KEY:  Predictors and outcomes are z-scored, so a slope reads as the change in
#       SDs of the outcome per 1 SD of the predictor. HC3 is the MacKinnon-White
#       heteroskedasticity-consistent (robust) SE that does not assume constant
#       error variance. Hedges' g is Cohen's d with a small-sample bias
#       correction; the odds ratio is exp(logistic coefficient) per 1 SD of x.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Row-wise complete-case mask across any number of vectors: TRUE where every
# argument is non-missing and finite. Used to align samples before each test.
finite_complete <- function(...) {
  values <- list(...)
  if (length(values) == 0L) return(logical())
  Reduce(
    `&`,
    lapply(values, function(x) !is.na(x) & is.finite(as.numeric(x)))
  )
}

# Standardize to mean 0, SD 1. Returns all-NA (instead of dividing by zero)
# when the SD is non-finite or not positive, i.e. a constant input.
z_score <- function(x) {
  x <- as.numeric(x)
  scale_value <- stats::sd(x)
  if (!is.finite(scale_value) || scale_value <= 0) {
    return(rep(NA_real_, length(x)))
  }
  (x - mean(x)) / scale_value
}

# Pearson and Spearman correlations with sample size. Pearson carries a
# parametric confidence interval and p-value (Fisher z transform); Spearman is
# the rank correlation (exact = FALSE skips the exact-permutation p-value, which
# is unreliable with ties). Needs >= 4 complete pairs and variation in both.
correlation_statistics <- function(x, y) {
  keep <- finite_complete(x, y)
  x <- as.numeric(x[keep])
  y <- as.numeric(y[keep])
  if (length(x) < 4L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(c(
      n = length(x), pearson = NA_real_, pearson_ci_low = NA_real_,
      pearson_ci_high = NA_real_, pearson_p = NA_real_,
      spearman = NA_real_, spearman_p = NA_real_
    ))
  }
  pearson <- stats::cor.test(x, y, method = "pearson")
  spearman <- suppressWarnings(
    stats::cor.test(x, y, method = "spearman", exact = FALSE)
  )
  c(
    n = length(x),
    pearson = unname(pearson$estimate),
    pearson_ci_low = unname(pearson$conf.int[[1L]]),
    pearson_ci_high = unname(pearson$conf.int[[2L]]),
    pearson_p = pearson$p.value,
    spearman = unname(spearman$estimate),
    spearman_p = spearman$p.value
  )
}

# Standardized simple regression: regress z(y) on z(x), so the slope is a
# correlation-scale effect (SDs of outcome per SD of predictor). SEs are HC3
# heteroskedasticity-consistent (robust to non-constant error variance), with a
# t-based interval on the residual degrees of freedom. raw_x_sd is retained so
# the standardized slope can later be mapped back to the predictor's units.
standardized_lm_hc3 <- function(x, y) {
  keep <- finite_complete(x, y)
  x <- as.numeric(x[keep])
  y <- as.numeric(y[keep])
  if (length(x) < 4L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(c(
      n = length(x), beta = NA_real_, se = NA_real_, ci_low = NA_real_,
      ci_high = NA_real_, p = NA_real_, raw_x_sd = NA_real_
    ))
  }
  frame <- data.frame(y_z = z_score(y), x_z = z_score(x))
  fit <- stats::lm(y_z ~ x_z, data = frame)
  covariance <- sandwich::vcovHC(fit, type = "HC3")
  estimate <- stats::coef(fit)[["x_z"]]
  standard_error <- sqrt(covariance["x_z", "x_z"])
  degrees_freedom <- stats::df.residual(fit)
  critical <- stats::qt(0.975, df = degrees_freedom)
  p_value <- 2 * stats::pt(
    abs(estimate / standard_error), df = degrees_freedom, lower.tail = FALSE
  )
  c(
    n = length(x), beta = estimate, se = standard_error,
    ci_low = estimate - critical * standard_error,
    ci_high = estimate + critical * standard_error, p = p_value,
    raw_x_sd = stats::sd(x)
  )
}

# Same standardized slope, but fit with an MM-estimator (robustbase::lmrob,
# KS2014 tuning) that downweights outlying tracts instead of assuming Gaussian
# errors. Inference uses a normal approximation; a non-converging fit returns
# NA with converged = 0 rather than stopping the pipeline.
standardized_robust_mm <- function(x, y) {
  keep <- finite_complete(x, y)
  x <- as.numeric(x[keep])
  y <- as.numeric(y[keep])
  if (length(x) < 4L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(c(
      n = length(x), beta = NA_real_, se = NA_real_, ci_low = NA_real_,
      ci_high = NA_real_, p = NA_real_, converged = NA_real_
    ))
  }
  frame <- data.frame(y_z = z_score(y), x_z = z_score(x))
  fit <- tryCatch(
    robustbase::lmrob(
      y_z ~ x_z,
      data = frame,
      control = robustbase::lmrob.control(setting = "KS2014")
    ),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    return(c(
      n = length(x), beta = NA_real_, se = NA_real_, ci_low = NA_real_,
      ci_high = NA_real_, p = NA_real_, converged = 0
    ))
  }
  coefficients <- summary(fit)$coefficients
  estimate <- coefficients["x_z", "Estimate"]
  standard_error <- coefficients["x_z", "Std. Error"]
  statistic <- estimate / standard_error
  p_value <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
  c(
    n = length(x), beta = estimate, se = standard_error,
    ci_low = estimate - stats::qnorm(0.975) * standard_error,
    ci_high = estimate + stats::qnorm(0.975) * standard_error,
    p = p_value,
    converged = as.numeric(isTRUE(fit$converged))
  )
}

# Standardized mean difference in a covariate between desert and non-desert
# tracts. d is the pooled-SD-scaled gap; Hedges' g multiplies d by the
# small-sample correction 1 - 3/(4*df - 1) to remove d's upward bias in small
# samples. The interval uses the large-sample variance of d, and a Welch
# (unequal-variance) t-test accompanies the raw mean difference.
hedges_g_statistics <- function(x, desert) {
  keep <- finite_complete(x) & !is.na(desert)
  x <- as.numeric(x[keep])
  desert <- as.logical(desert[keep])
  x_desert <- x[desert]
  x_not_desert <- x[!desert]
  n_desert <- length(x_desert)
  n_not_desert <- length(x_not_desert)
  if (n_desert < 2L || n_not_desert < 2L) {
    return(c(
      n = length(x), n_not_desert = n_not_desert, n_desert = n_desert,
      mean_not_desert = NA_real_, sd_not_desert = NA_real_,
      median_not_desert = NA_real_, mean_desert = NA_real_,
      sd_desert = NA_real_, median_desert = NA_real_,
      mean_difference = NA_real_, hedges_g = NA_real_,
      hedges_g_se = NA_real_, hedges_g_ci_low = NA_real_,
      hedges_g_ci_high = NA_real_, welch_t = NA_real_,
      welch_df = NA_real_, welch_p = NA_real_
    ))
  }
  mean_desert <- mean(x_desert)
  mean_not_desert <- mean(x_not_desert)
  sd_desert <- stats::sd(x_desert)
  sd_not_desert <- stats::sd(x_not_desert)
  degrees_freedom <- n_desert + n_not_desert - 2
  pooled_sd <- sqrt(
    ((n_desert - 1) * sd_desert^2 +
       (n_not_desert - 1) * sd_not_desert^2) /
      degrees_freedom
  )
  d <- if (is.finite(pooled_sd) && pooled_sd > 0) {
    (mean_desert - mean_not_desert) / pooled_sd
  } else {
    NA_real_
  }
  # Small-sample bias correction that turns Cohen's d into Hedges' g.
  correction <- 1 - 3 / (4 * degrees_freedom - 1)
  g <- correction * d
  variance_d <- (n_desert + n_not_desert) /
    (n_desert * n_not_desert) + d^2 / (2 * degrees_freedom)
  standard_error_g <- correction * sqrt(variance_d)
  welch <- stats::t.test(x_desert, x_not_desert, var.equal = FALSE)
  c(
    n = length(x), n_not_desert = n_not_desert, n_desert = n_desert,
    mean_not_desert = mean_not_desert, sd_not_desert = sd_not_desert,
    median_not_desert = stats::median(x_not_desert),
    mean_desert = mean_desert, sd_desert = sd_desert,
    median_desert = stats::median(x_desert),
    mean_difference = mean_desert - mean_not_desert,
    hedges_g = g, hedges_g_se = standard_error_g,
    hedges_g_ci_low = g - stats::qnorm(0.975) * standard_error_g,
    hedges_g_ci_high = g + stats::qnorm(0.975) * standard_error_g,
    welch_t = unname(welch$statistic), welch_df = unname(welch$parameter),
    welch_p = welch$p.value
  )
}

# Standardized logistic regression of desert status on z(x). The odds ratio is
# exp(coefficient): the multiplicative change in the odds of being a desert per
# 1 SD increase in the predictor. SEs are HC3-robust; the Wald interval is
# formed on the log-odds scale and exponentiated. Requires >= 10 observations
# and variation in both predictor and outcome.
standardized_logistic_or_hc3 <- function(x, desert) {
  keep <- finite_complete(x) & !is.na(desert)
  x <- as.numeric(x[keep])
  desert <- as.logical(desert[keep])
  if (length(x) < 10L || length(unique(x)) < 2L ||
      length(unique(desert)) < 2L) {
    return(c(
      n = length(x), raw_x_sd = NA_real_, log_odds = NA_real_,
      robust_se = NA_real_, odds_ratio = NA_real_, ci_low = NA_real_,
      ci_high = NA_real_, p = NA_real_, converged = NA_real_
    ))
  }
  frame <- data.frame(desert = as.integer(desert), x_z = z_score(x))
  fit <- suppressWarnings(
    stats::glm(desert ~ x_z, data = frame, family = stats::binomial())
  )
  covariance <- tryCatch(
    sandwich::vcovHC(fit, type = "HC3"),
    error = function(e) NULL
  )
  if (is.null(covariance)) {
    return(c(
      n = length(x), raw_x_sd = stats::sd(x), log_odds = NA_real_,
      robust_se = NA_real_, odds_ratio = NA_real_, ci_low = NA_real_,
      ci_high = NA_real_, p = NA_real_, converged = as.numeric(fit$converged)
    ))
  }
  estimate <- stats::coef(fit)[["x_z"]]
  standard_error <- sqrt(covariance["x_z", "x_z"])
  c(
    n = length(x), raw_x_sd = stats::sd(x), log_odds = estimate,
    robust_se = standard_error, odds_ratio = exp(estimate),
    ci_low = exp(estimate - stats::qnorm(0.975) * standard_error),
    ci_high = exp(estimate + stats::qnorm(0.975) * standard_error),
    p = 2 * stats::pnorm(abs(estimate / standard_error), lower.tail = FALSE),
    converged = as.numeric(isTRUE(fit$converged))
  )
}

# Turn the sign of a statistic into a readable direction label, treating values
# within a small tolerance of zero as approximately null.
association_direction <- function(value, positive, negative) {
  if (!is.finite(value) || abs(value) < .Machine$double.eps^0.5) {
    return("approximately_null")
  }
  if (value > 0) positive else negative
}

# Bin an absolute effect size into negligible/small/moderate/large using the
# conventional 0.10 / 0.30 / 0.50 cutoffs.
effect_magnitude <- function(value) {
  value <- abs(as.numeric(value))
  if (!is.finite(value)) return(NA_character_)
  if (value < 0.10) return("negligible")
  if (value < 0.30) return("small")
  if (value < 0.50) return("moderate")
  "large"
}
