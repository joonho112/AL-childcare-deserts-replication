# Threshold-stability partition: always / sensitive / never a desert.
#
# WHAT: Classifies each tract by how its desert status behaves as the access
#       threshold is swept across a window [low, high]: always a desert, a
#       desert only for some thresholds (threshold-sensitive), or never one.
# WHY:  Supports Step 4.3 and produces the study's CENTRAL POLICY DISPLAY. The
#       stability partition -- not any single desert rate at one cutoff -- is
#       what the paper foregrounds, because it separates tracts whose status is
#       an artifact of the threshold from tracts robust to it.
# KEY:  The desert rule is strict: score < threshold. Equality is handled
#       deliberately -- score == low is threshold-sensitive, while score == high
#       is never a desert (equality is excluded from the desert definition). The
#       stop() calls are intentional guardrails: eligible tracts must carry
#       non-missing, nonnegative scores and the window must satisfy low < high.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Ordered partition classes, from robust-desert to robust-non-desert.
STABILITY_LEVELS <- c(
  "always_desert",
  "threshold_sensitive",
  "never_desert"
)

# Under the binary rule score < threshold:
#   score < low   -> desert at every threshold in [low, high]
#   score >= high -> desert at no threshold in [low, high]
#   otherwise     -> classification changes within the interval
# Equality is intentional: score == low is sensitive, while score == high is
# never desert because equality is excluded from the desert definition.
classify_threshold_stability <- function(
    score,
    eligible = rep(TRUE, length(score)),
    low = 0.20,
    high = 0.50) {
  # Input guardrails (intentional hard stops): the eligibility mask must match
  # score, the window must satisfy low < high, and every eligible tract must
  # carry a non-missing, nonnegative score before any tract is classified.
  if (!is.numeric(score)) stop("score must be numeric.", call. = FALSE)
  if (!is.logical(eligible) || length(eligible) != length(score) ||
      anyNA(eligible)) {
    stop("eligible must be a complete logical vector matching score.",
         call. = FALSE)
  }
  if (length(low) != 1L || length(high) != 1L ||
      !is.finite(low) || !is.finite(high) || low >= high) {
    stop("low and high must be finite scalars with low < high.",
         call. = FALSE)
  }
  if (anyNA(score[eligible]) || any(score[eligible] < 0)) {
    stop("Eligible scores must be nonmissing and nonnegative.",
         call. = FALSE)
  }

  label <- rep(NA_character_, length(score))
  label[eligible & score < low] <- "always_desert"
  label[eligible & score >= low & score < high] <- "threshold_sensitive"
  label[eligible & score >= high] <- "never_desert"

  factor(label, levels = STABILITY_LEVELS, ordered = TRUE)
}

# First observed grid value that classifies each score as desert. Because the
# rule is strict, a grid value exactly equal to the score does not qualify.
first_grid_desert_threshold <- function(score, thresholds) {
  if (!is.numeric(score) || !is.numeric(thresholds)) {
    stop("score and thresholds must be numeric.", call. = FALSE)
  }
  thresholds <- sort(unique(thresholds))
  if (!length(thresholds) || anyNA(thresholds) ||
      any(!is.finite(thresholds))) {
    stop("thresholds must contain finite, nonmissing values.", call. = FALSE)
  }

  vapply(score, function(value) {
    if (is.na(value)) return(NA_real_)
    candidates <- thresholds[value < thresholds]
    if (length(candidates)) candidates[[1L]] else NA_real_
  }, numeric(1))
}
