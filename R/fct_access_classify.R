# P01 -- child-care "desert" classification
#
# WHAT: classify_desert() bins a continuous access score (slots per child) into an
#       ordered six-level factor; classify_desert_measure() adds the binary
#       is_desert / is_no_access flags used for the headline counts.
# WHY:  Converts each measure's continuous score into the desert geography the
#       paper compares across PPR, 2SFCA, and E2SFCA.
# KEY:  The desert cutoff is EXACT: a tract is a desert when score < 0.33 slots per
#       child (the Center for American Progress rule). A score of exactly 0.33 is a
#       Shortage, NOT a desert. Ordered levels (worst -> best): No Access (score 0),
#       Severe Desert (<0.20), Desert ([0.20,0.33)), Shortage ([0.33,0.50)),
#       Adequate (>=0.50), Excess Supply (score = +Inf, i.e. supply but zero
#       demand path). Only `eligible` (positive-demand) tracts are classified;
#       everything else is NA so all three measures share one reporting universe.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Ordered worst -> best access; these are the factor levels classify_desert()
# assigns to.
P01_DESERT_LEVELS <- c(
  "No Access",
  "Severe Desert",
  "Desert",
  "Shortage",
  "Adequate",
  "Excess Supply"
)

validate_desert_classification_inputs <- function(
    score,
    eligible,
    severe_threshold,
    desert_threshold,
    shortage_threshold) {
  # Gate: score numeric; `eligible` a complete logical aligned to score; the
  # three thresholds finite, positive, strictly increasing; and every eligible
  # score is non-negative, NA, or +Inf (Inf = supply present with zero-demand
  # path). Fails loudly so a malformed score can never be silently classified.
  if (!is.numeric(score)) {
    stop("score must be numeric.", call. = FALSE)
  }
  if (length(eligible) != length(score) || !is.logical(eligible) ||
      anyNA(eligible)) {
    stop("eligible must be a complete logical vector aligned with score.",
         call. = FALSE)
  }
  thresholds <- c(severe_threshold, desert_threshold, shortage_threshold)
  if (length(thresholds) != 3L || anyNA(thresholds) ||
      any(!is.finite(thresholds)) || any(thresholds <= 0) ||
      !all(diff(thresholds) > 0)) {
    stop(
      "Thresholds must be finite, positive, and strictly increasing.",
      call. = FALSE
    )
  }
  invalid_score <- eligible & (
    is.nan(score) | (!is.na(score) & score < 0)
  )
  if (any(invalid_score)) {
    stop("Eligible access scores must be nonnegative, NA, or +Inf.",
         call. = FALSE)
  }
  invisible(TRUE)
}

# Apply the legacy six-category cuts while making analytic eligibility explicit.
# The CAP binary rule is exact: score < 0.33. A score exactly equal to 0.33 is
# Shortage and is not a desert. Zero-demand tracts retain their continuous score
# elsewhere but receive NA classifications so every method uses the same
# nonzero-demand reporting universe.
classify_desert <- function(
    score,
    eligible = rep(TRUE, length(score)),
    severe_threshold = 0.20,
    desert_threshold = 0.33,
    shortage_threshold = 0.50) {
  validate_desert_classification_inputs(
    score,
    eligible,
    severe_threshold,
    desert_threshold,
    shortage_threshold
  )

  # Everything starts NA; only `defined` (eligible AND non-NA score) tracts get a
  # class, so ineligible / missing tracts stay out of the reporting universe.
  category <- rep(NA_character_, length(score))
  defined <- eligible & !is.na(score)
  # +Inf score = slots present but the demand ratio diverges -> Excess Supply.
  category[defined & score == Inf] <- "Excess Supply"
  # Finite bands follow. Exactly zero reachable slots per child -> No Access.
  category[defined & is.finite(score) & score == 0] <- "No Access"
  # 0 < score < 0.20 (severe_threshold): the worst positive-access band.
  category[
    defined & is.finite(score) & score > 0 & score < severe_threshold
  ] <- "Severe Desert"
  # 0.20 <= score < 0.33 (desert_threshold): still classified a desert.
  category[
    defined & is.finite(score) & score >= severe_threshold &
      score < desert_threshold
  ] <- "Desert"
  # 0.33 <= score < 0.50: at or above the exact desert cutoff, so NOT a desert.
  category[
    defined & is.finite(score) & score >= desert_threshold &
      score < shortage_threshold
  ] <- "Shortage"
  # score >= 0.50 (shortage_threshold): adequate finite access.
  category[
    defined & is.finite(score) & score >= shortage_threshold
  ] <- "Adequate"

  # Return as an ordered factor (levels run worst -> best).
  factor(category, levels = P01_DESERT_LEVELS, ordered = TRUE)
}

classify_desert_measure <- function(
    score,
    eligible = rep(TRUE, length(score)),
    severe_threshold = 0.20,
    desert_threshold = 0.33,
    shortage_threshold = 0.50) {
  # Reuse the six-level classifier, then derive the two binary indicators the
  # headline desert counts are built on.
  category <- classify_desert(
    score = score,
    eligible = eligible,
    severe_threshold = severe_threshold,
    desert_threshold = desert_threshold,
    shortage_threshold = shortage_threshold
  )
  defined <- eligible & !is.na(score)
  # is_desert mirrors the exact CAP rule: a finite score < 0.33 (NA where the
  # score is undefined for a tract).
  is_desert <- rep(NA, length(score))
  is_desert[defined] <- is.finite(score[defined]) &
    score[defined] < desert_threshold
  # is_no_access: a finite score of exactly zero (no reachable slots at all).
  is_no_access <- rep(NA, length(score))
  is_no_access[defined] <- is.finite(score[defined]) & score[defined] == 0

  data.frame(
    desert_category = category,
    is_desert = is_desert,
    is_no_access = is_no_access,
    stringsAsFactors = FALSE
  )
}
