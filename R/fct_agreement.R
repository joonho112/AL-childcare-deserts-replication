# Method-agreement helpers: correlations and chance-corrected kappa.
#
# WHAT: Dependency-light statistics for comparing the three desert classifiers
#       to one another -- a guarded Pearson/Spearman correlation, hand-coded
#       two-rater Cohen's kappa (a point value and a full 2x2 profile), a
#       three-rater Fleiss' kappa, and a percentile bootstrap interval.
# WHY:  Supports Step 4.1 (agreement). The paper asks how much desert geography
#       is a measurement artifact, which first requires quantifying how far the
#       PPR, 2SFCA, and E2SFCA classifications actually agree.
# KEY:  Kappa measures agreement BEYOND chance, so it can be low even when raw
#       percent agreement is high -- the "kappa paradox" that arises when
#       deserts are rare. The kappas are written out by hand (not a package) so
#       the exact chance correction is transparent and reproducible.
#       percentile_ci() only takes quantiles of replicates the caller supplies;
#       honest coverage requires the caller to resample whole tracts, which
#       preserves the within-tract dependence across the three methods.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Pearson or Spearman correlation with guardrails: drop non-finite pairs, then
# return NA (instead of erroring) when fewer than three usable pairs remain or
# either variable is constant, since correlation is undefined without variation.
safe_cor <- function(x, y, method = c("pearson", "spearman")) {
  method <- match.arg(method)
  keep <- is.finite(x) & is.finite(y)
  if (sum(keep) < 3L) return(NA_real_)
  x <- x[keep]
  y <- y[keep]
  if (length(unique(x)) < 2L || length(unique(y)) < 2L) return(NA_real_)
  stats::cor(x, y, method = method)
}

# Cohen's kappa for two binary raters (here, two desert classifiers), coded by
# hand so the chance correction is fully visible. kappa = (observed agreement
# - agreement expected by chance) / (1 - expected). Expected agreement assumes
# the two methods' desert rates are independent. When expected is ~1 there is no
# room for chance disagreement and kappa is undefined, so return NA.
cohen_kappa_manual <- function(x, y) {
  keep <- !is.na(x) & !is.na(y)
  x <- as.logical(x[keep])
  y <- as.logical(y[keep])
  n <- length(x)
  if (n == 0L) return(NA_real_)
  observed <- mean(x == y)
  p_x <- mean(x)
  p_y <- mean(y)
  # Agreement expected if the two methods' desert calls were independent.
  expected <- p_x * p_y + (1 - p_x) * (1 - p_y)
  if (!is.finite(expected) || abs(1 - expected) <= .Machine$double.eps) {
    return(NA_real_)
  }
  (observed - expected) / (1 - expected)
}

# Full 2x2 agreement profile for two binary classifiers: cell counts, raw and
# chance-expected agreement, Cohen's kappa, plus the prevalence and bias indices
# of Byrt, Bishop & Carlin (1993). Those indices explain the kappa paradox --
# kappa can be low despite high raw agreement when deserts are rare (large
# prevalence index) or when the two methods have very different desert rates
# (large bias index).
pair_agreement_manual <- function(x, y) {
  keep <- !is.na(x) & !is.na(y)
  x <- as.logical(x[keep])
  y <- as.logical(y[keep])
  n <- length(x)
  if (n == 0L) {
    return(c(
      n = 0, both_not_desert = NA, first_only = NA, second_only = NA,
      both_desert = NA, raw_agreement = NA, expected_agreement = NA,
      cohen_kappa = NA, prevalence_index = NA, bias_index = NA
    ))
  }
  # Four cells of the method-vs-method table (x = first, y = second method):
  # a = neither calls desert, b/c = exactly one calls desert, d = both do.
  a <- sum(!x & !y)
  b <- sum(!x & y)
  c <- sum(x & !y)
  d <- sum(x & y)
  observed <- (a + d) / n
  # Chance agreement built from the row and column marginals (kappa denominator).
  expected <- ((a + b) * (a + c) + (c + d) * (b + d)) / n^2
  kappa <- if (abs(1 - expected) <= .Machine$double.eps) {
    NA_real_
  } else {
    (observed - expected) / (1 - expected)
  }
  c(
    n = n,
    both_not_desert = a,
    first_only = b,
    second_only = c,
    both_desert = d,
    raw_agreement = observed,
    expected_agreement = expected,
    cohen_kappa = kappa,
    prevalence_index = abs(a - d) / n,
    bias_index = abs(b - c) / n
  )
}

# Fleiss' kappa for m raters per subject -- here the three methods (m = 3)
# each rating every tract desert / not desert. Generalizes chance-corrected
# agreement beyond two raters. For binary ratings, per-subject observed
# agreement is the share of agreeing rater pairs, (T^2 + F^2 - m) / (m(m-1)),
# where T and F count desert / not-desert ratings; expected agreement is
# p^2 + (1-p)^2 for the overall desert-rating share p.
fleiss_kappa_manual <- function(ratings) {
  ratings <- as.matrix(ratings)
  if (nrow(ratings) == 0L || ncol(ratings) < 2L) return(NA_real_)
  keep <- stats::complete.cases(ratings)
  ratings <- ratings[keep, , drop = FALSE]
  if (nrow(ratings) == 0L) return(NA_real_)
  ratings <- apply(ratings, 2L, as.logical)
  if (is.null(dim(ratings))) ratings <- matrix(ratings, ncol = 1L)
  n <- nrow(ratings)
  m <- ncol(ratings)
  counts_true <- rowSums(ratings)
  counts_false <- m - counts_true
  subject_agreement <- (
    counts_true^2 + counts_false^2 - m
  ) / (m * (m - 1))
  observed <- mean(subject_agreement)
  p_true <- sum(counts_true) / (n * m)
  expected <- p_true^2 + (1 - p_true)^2
  if (abs(1 - expected) <= .Machine$double.eps) return(NA_real_)
  (observed - expected) / (1 - expected)
}

# Same Fleiss computation as above, but returning the intermediate pieces
# (subject and rater counts, observed and expected agreement, kappa, and the
# overall prevalence of desert ratings) for reporting and QA.
fleiss_components_manual <- function(ratings) {
  ratings <- as.matrix(ratings)
  ratings <- ratings[stats::complete.cases(ratings), , drop = FALSE]
  ratings <- apply(ratings, 2L, as.logical)
  if (is.null(dim(ratings))) ratings <- matrix(ratings, ncol = 1L)
  n <- nrow(ratings)
  m <- ncol(ratings)
  counts_true <- rowSums(ratings)
  counts_false <- m - counts_true
  subject_agreement <- (
    counts_true^2 + counts_false^2 - m
  ) / (m * (m - 1))
  p_true <- sum(counts_true) / (n * m)
  expected <- p_true^2 + (1 - p_true)^2
  observed <- mean(subject_agreement)
  c(
    n_subjects = n,
    n_raters = m,
    observed_agreement = observed,
    expected_agreement = expected,
    fleiss_kappa = if (abs(1 - expected) <= .Machine$double.eps) {
      NA_real_
    } else {
      (observed - expected) / (1 - expected)
    },
    prevalence_desert_ratings = p_true
  )
}

# Percentile bootstrap confidence interval: the low/high endpoints are just the
# alpha and 1-alpha quantiles (type 6) of the bootstrap replicate distribution
# the caller passes in. Coverage is only honest if those replicates come from
# resampling whole tracts, so the three methods' dependence is preserved.
percentile_ci <- function(x, level = 0.95) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(c(low = NA_real_, high = NA_real_))
  alpha <- (1 - level) / 2
  stats::quantile(
    x,
    probs = c(alpha, 1 - alpha),
    na.rm = TRUE,
    names = FALSE,
    type = 6
  ) |>
    stats::setNames(c("low", "high"))
}
