# Discordance summaries: describing tracts where the methods disagree.
#
# WHAT: Finite-safe summary statistics (mean, median, SD, weighted mean) plus
#       standardized differences comparing the two discordant subgroups --
#       tracts flagged desert by PPR only versus by E2SFCA only.
# WHY:  Supports Step 4.4 (discordance). A "discordant" tract is a desert under
#       one measure but not another; characterizing these tracts shows where,
#       and for whom, the choice of measure changes the answer.
# KEY:  Every summary drops non-finite values first, so a single NA or Inf never
#       silently poisons a mean. The continuous standardized difference uses a
#       pooled SD (Cohen's-d style); the binary version standardizes a
#       difference in proportions by the average Bernoulli SD.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Keep only the finite entries of a vector (drops NA, NaN, +/-Inf). Shared by
# the finite-safe reducers below so summaries never propagate a stray NA/Inf.
finite_values <- function(x) {
  x[is.finite(x)]
}

# Finite-safe mean/median/SD: reduce over the finite values, returning NA when
# nothing usable remains (the SD additionally requires at least two values).
safe_mean <- function(x) {
  x <- finite_values(x)
  if (length(x) == 0L) NA_real_ else mean(x)
}

safe_median <- function(x) {
  x <- finite_values(x)
  if (length(x) == 0L) NA_real_ else stats::median(x)
}

safe_sd <- function(x) {
  x <- finite_values(x)
  if (length(x) < 2L) NA_real_ else stats::sd(x)
}

# Weighted mean over observations with finite values and positive finite
# weights -- e.g. averaging a covariate weighted by tract child counts.
safe_weighted_mean <- function(x, weight) {
  keep <- is.finite(x) & is.finite(weight) & weight > 0
  if (!any(keep)) return(NA_real_)
  sum(x[keep] * weight[keep]) / sum(weight[keep])
}

# Standardized mean difference between the two discordant subgroups (PPR-only
# vs E2SFCA-only), scaling the raw mean gap by the pooled SD (Cohen's-d form).
# Returns NA unless each group has at least two finite values.
pooled_standardized_difference <- function(x_ppr_only, x_e2_only) {
  x_ppr_only <- finite_values(x_ppr_only)
  x_e2_only <- finite_values(x_e2_only)
  n_ppr <- length(x_ppr_only)
  n_e2 <- length(x_e2_only)
  if (n_ppr < 2L || n_e2 < 2L) return(NA_real_)
  pooled_variance <- (
    (n_ppr - 1) * stats::var(x_ppr_only) +
      (n_e2 - 1) * stats::var(x_e2_only)
  ) / (n_ppr + n_e2 - 2)
  if (!is.finite(pooled_variance) || pooled_variance <= 0) return(NA_real_)
  (mean(x_ppr_only) - mean(x_e2_only)) / sqrt(pooled_variance)
}

# Hedges' small-sample multiplier 1 - 3/(4*df - 1) for converting a pooled-SD
# standardized difference (d) into the less-biased g.
hedges_correction <- function(n_ppr_only, n_e2_only) {
  degrees_freedom <- n_ppr_only + n_e2_only - 2
  if (!is.finite(degrees_freedom) || degrees_freedom <= 1) return(NA_real_)
  1 - 3 / (4 * degrees_freedom - 1)
}

# Standardized difference between two proportions, scaling p_ppr - p_e2 by the
# average Bernoulli SD sqrt((p(1-p) + q(1-q)) / 2). This is the absolute
# standardized difference used to gauge balance on a binary covariate.
binary_standardized_difference <- function(x_ppr_only, x_e2_only) {
  x_ppr_only <- as.numeric(x_ppr_only[!is.na(x_ppr_only)])
  x_e2_only <- as.numeric(x_e2_only[!is.na(x_e2_only)])
  if (length(x_ppr_only) == 0L || length(x_e2_only) == 0L) return(NA_real_)
  p_ppr <- mean(x_ppr_only)
  p_e2 <- mean(x_e2_only)
  denominator <- sqrt((p_ppr * (1 - p_ppr) + p_e2 * (1 - p_e2)) / 2)
  if (!is.finite(denominator) || denominator <= 0) return(NA_real_)
  (p_ppr - p_e2) / denominator
}

