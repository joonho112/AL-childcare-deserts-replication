# Exploratory helpers: distribution shape and global spatial autocorrelation.
#
# WHAT: Summaries used before modeling -- adjusted Fisher-Pearson skewness, a
#       numeric distribution profile, a safe weighted mean, neighbor-graph
#       diagnostics, and Global Moran's I (analytic plus permutation).
# WHY:  Backs the exploratory data analysis. It documents how skewed the access
#       distributions are (motivating the log1p transform) and how strongly
#       access clusters in space (motivating the spatial models later).
# KEY:  Moran's I measures spatial autocorrelation -- whether nearby tracts have
#       similar access; under no autocorrelation its expectation is -1/(n-1),
#       not 0. The neighbor object is spdep's Queen-contiguity list; islands
#       (tracts with zero neighbors) are retained via zero.policy = TRUE and
#       contribute a zero row, while adjust.n discounts them from the effective n.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Adjusted Fisher-Pearson skewness (the sample-size-corrected g1, matching the
# "type 2" / spreadsheet SKEW definition). Returns 0 for a constant vector and
# NA with fewer than three finite values.
adjusted_skewness <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L) return(NA_real_)

  centered <- x - mean(x)
  m2 <- mean(centered^2)
  if (!is.finite(m2) || m2 == 0) return(0)
  g1 <- mean(centered^3) / (m2^(3 / 2))
  sqrt(n * (n - 1)) / (n - 2) * g1
}

# One-row distribution profile: counts of missing / non-finite / zero values,
# the zero share, mean and SD, min/max, a spread of percentiles (type-7
# quantiles), and adjusted skewness. Characterizes each access measure's shape.
summarize_numeric_distribution <- function(x) {
  x <- as.numeric(x)
  finite <- x[is.finite(x)]
  probabilities <- c(.01, .05, .25, .50, .75, .95, .99)
  quantiles <- if (length(finite) > 0L) {
    stats::quantile(finite, probs = probabilities, names = FALSE, type = 7)
  } else {
    rep(NA_real_, length(probabilities))
  }

  tibble::tibble(
    n_total = length(x),
    n_nonmissing = sum(!is.na(x)),
    n_missing = sum(is.na(x)),
    n_nonfinite = sum(!is.na(x) & !is.finite(x)),
    n_finite = length(finite),
    n_zero = sum(finite == 0),
    zero_share_finite = if (length(finite)) mean(finite == 0) else NA_real_,
    mean = if (length(finite)) mean(finite) else NA_real_,
    sd = if (length(finite) > 1L) stats::sd(finite) else NA_real_,
    min = if (length(finite)) min(finite) else NA_real_,
    p01 = quantiles[[1L]],
    p05 = quantiles[[2L]],
    p25 = quantiles[[3L]],
    median = quantiles[[4L]],
    p75 = quantiles[[5L]],
    p95 = quantiles[[6L]],
    p99 = quantiles[[7L]],
    max = if (length(finite)) max(finite) else NA_real_,
    skewness_adjusted_fisher_pearson = adjusted_skewness(finite)
  )
}

# Weighted mean over entries with finite values and positive finite weights.
weighted_mean_safe <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (!any(keep)) return(NA_real_)
  stats::weighted.mean(x[keep], w[keep])
}

# Neighbor-graph diagnostics for a spatial weights object. Reports the degree
# distribution (spdep::card = neighbors per tract), directed/undirected link
# counts, islands (zero neighbors), connected components (n.comp.nb), graph
# symmetry, and whether non-island rows are row-standardized to sum to 1 while
# island rows sum to 0. Returns a summary row plus a per-tract membership table
# (component id and island flag).
nb_diagnostics <- function(nb, listw, geoid, universe, weights_id) {
  degrees <- spdep::card(nb)
  row_sums <- vapply(listw$weights, sum, numeric(1))
  components <- spdep::n.comp.nb(nb)

  list(
    summary = tibble::tibble(
      universe = universe,
      weights_id = weights_id,
      n_tracts = length(nb),
      n_directed_links = sum(degrees),
      n_undirected_links = sum(degrees) / 2,
      min_neighbors = min(degrees),
      median_neighbors = stats::median(degrees),
      mean_neighbors = mean(degrees),
      max_neighbors = max(degrees),
      n_islands = sum(degrees == 0L),
      n_components = components$nc,
      topology_symmetric = spdep::is.symmetric.nb(nb, verbose = FALSE),
      row_standardized_nonislands = all(abs(row_sums[degrees > 0L] - 1) < 1e-12),
      island_row_sums_zero = all(abs(row_sums[degrees == 0L]) < 1e-12)
    ),
    membership = tibble::tibble(
      universe = universe,
      weights_id = weights_id,
      GEOID = as.character(geoid),
      n_neighbors = as.integer(degrees),
      component_id = as.integer(components$comp.id),
      is_island = degrees == 0L
    )
  )
}

# Global Moran's I: a single index of spatial autocorrelation in x. Computes
# both the analytic test (randomisation null, adjust.n for islands, one-sided
# "greater") and a Monte-Carlo permutation test (moran.mc, nsim draws) under a
# fixed seed for reproducibility. zero.policy = TRUE lets islands contribute a
# zero rather than erroring. Reports I, its null expectation and variance, the
# z-score, and both p-values.
global_moran_result <- function(x, listw, universe, weights_id, seed,
                                nsim = 999L, zero_policy = TRUE) {
  n_islands <- sum(spdep::card(listw$neighbours) == 0L)
  analytic <- spdep::moran.test(
    x,
    listw,
    alternative = "greater",
    zero.policy = zero_policy,
    randomisation = TRUE,
    adjust.n = TRUE
  )
  set.seed(seed)
  permutation <- spdep::moran.mc(
    x,
    listw,
    nsim = nsim,
    alternative = "greater",
    zero.policy = zero_policy,
    return_boot = FALSE
  )

  tibble::tibble(
    universe = universe,
    weights_id = weights_id,
    n = length(x),
    n_islands = n_islands,
    n_effective_adjust_n = length(x) - n_islands,
    analytic_adjust_n = TRUE,
    zero_policy = zero_policy,
    moran_i = unname(analytic$estimate[["Moran I statistic"]]),
    expectation = unname(analytic$estimate[["Expectation"]]),
    variance = unname(analytic$estimate[["Variance"]]),
    analytic_z = unname(analytic$statistic),
    analytic_p_greater = analytic$p.value,
    permutation_i = unname(permutation$statistic),
    permutation_p_greater = permutation$p.value,
    permutation_nsim = as.integer(nsim),
    permutation_seed = as.integer(seed)
  )
}
