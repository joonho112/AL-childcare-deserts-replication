# Threshold-sensitivity engine: reclassify deserts across a cutoff grid.
#
# WHAT: Validates inputs, then recomputes every method's desert classification
#       at each threshold on a grid and tabulates tract- and child-level desert
#       burdens, pairwise gaps between methods, and per-pair Cohen's kappa.
# WHY:  Supports the threshold-sensitivity analysis: it shows how the counts of
#       desert tracts and affected children move as the 0.33 slots-per-child
#       cutoff is varied, and how closely the three methods track each other.
# KEY:  The desert rule is strict, score < threshold -- a tract exactly at the
#       threshold is NOT a desert (n_exactly_threshold records how many sit
#       there). Rates and gaps are reported both per tract and child-weighted by
#       under-5 counts. validate_threshold_inputs() is an intentional guardrail
#       wall that runs before any classification.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Canonical method order used throughout the threshold outputs.
P01_ACCESS_METHODS <- c("ppr", "2sfca", "e2sfca")

# Guardrail wall run before any reclassification. It checks that required
# columns exist, that method_columns is a uniquely named map, that thresholds
# are unique/finite/positive/sorted, that IDs are complete and unique, that
# eligibility is a complete logical, and that child counts and every eligible
# tract's scores are present and nonnegative. Any violation is a hard stop --
# reproducible tables must never silently reclassify malformed input.
validate_threshold_inputs <- function(
    data,
    thresholds,
    method_columns,
    id_column = "GEOID",
    eligible_column = "desert_reporting_eligible",
    children_column = "total_under5E") {
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }
  required <- c(
    id_column, eligible_column, children_column, unname(method_columns)
  )
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      "Threshold input is missing columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  if (is.null(names(method_columns)) || any(names(method_columns) == "") ||
      anyDuplicated(names(method_columns)) || anyDuplicated(method_columns)) {
    stop("method_columns must be a uniquely named character vector.",
         call. = FALSE)
  }
  if (!is.numeric(thresholds) || length(thresholds) == 0L ||
      anyNA(thresholds) || any(!is.finite(thresholds)) ||
      any(thresholds <= 0) || anyDuplicated(thresholds) ||
      !identical(thresholds, sort(thresholds))) {
    stop("thresholds must be unique, finite, positive, and sorted.",
         call. = FALSE)
  }

  ids <- as.character(data[[id_column]])
  eligible <- data[[eligible_column]]
  children <- data[[children_column]]
  if (anyNA(ids) || anyDuplicated(ids)) {
    stop("Threshold input IDs must be complete and unique.", call. = FALSE)
  }
  if (!is.logical(eligible) || anyNA(eligible)) {
    stop("Eligibility must be a complete logical vector.", call. = FALSE)
  }
  if (!is.numeric(children) || anyNA(children) || any(children < 0)) {
    stop("Child counts must be complete and nonnegative.", call. = FALSE)
  }

  for (method in names(method_columns)) {
    score <- data[[method_columns[[method]]]]
    if (!is.numeric(score)) {
      stop(method, " scores must be numeric.", call. = FALSE)
    }
    if (anyNA(score[eligible]) || any(score[eligible] < 0)) {
      stop(
        method,
        " scores must be defined and nonnegative for every eligible tract.",
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}

# Cohen's kappa for two aligned, complete binary rating vectors (two methods'
# desert flags). Compares observed agreement with the agreement expected if the
# methods' desert rates were independent; kappa is NA when there is no room for
# chance disagreement (expected agreement ~ 1).
cohen_kappa_binary <- function(a, b, tolerance = 1e-15) {
  if (!is.logical(a) || !is.logical(b) || length(a) != length(b) ||
      length(a) == 0L || anyNA(a) || anyNA(b)) {
    stop("a and b must be aligned, complete logical vectors.", call. = FALSE)
  }
  observed_agreement <- mean(a == b)
  prevalence_a <- mean(a)
  prevalence_b <- mean(b)
  expected_agreement <- prevalence_a * prevalence_b +
    (1 - prevalence_a) * (1 - prevalence_b)
  denominator <- 1 - expected_agreement
  kappa <- if (abs(denominator) <= tolerance) {
    NA_real_
  } else {
    (observed_agreement - expected_agreement) / denominator
  }

  c(
    observed_agreement = observed_agreement,
    expected_agreement = expected_agreement,
    kappa = kappa
  )
}

# Main driver. For every threshold on the grid and every method it recomputes
# the desert flags, then assembles four tables: `summary` (per method: desert
# tract and child counts, rates, percentages), `pairwise_gaps` (signed method-
# minus-method differences in tract and child burden), `agreement` (2x2 counts
# and Cohen's kappa for each method pair), and `tract_flags` (raw per-tract
# indicators). Child figures are weighted by under-5 counts.
build_threshold_sensitivity <- function(
    data,
    thresholds,
    method_columns = c(
      ppr = "access_ppr",
      `2sfca` = "access_2sfca",
      e2sfca = "access_e2sfca"
    ),
    id_column = "GEOID",
    eligible_column = "desert_reporting_eligible",
    children_column = "total_under5E") {
  validate_threshold_inputs(
    data = data,
    thresholds = thresholds,
    method_columns = method_columns,
    id_column = id_column,
    eligible_column = eligible_column,
    children_column = children_column
  )

  eligible <- data[[eligible_column]]
  eligible_data <- data[eligible, , drop = FALSE]
  ids <- as.character(eligible_data[[id_column]])
  children <- as.numeric(eligible_data[[children_column]])
  total_children <- sum(children)
  n_tracts <- nrow(eligible_data)
  method_names <- names(method_columns)
  # All unordered method pairs, for the pairwise gap and agreement tables.
  method_pairs <- utils::combn(method_names, 2L, simplify = FALSE)

  summary_rows <- list()
  pairwise_rows <- list()
  agreement_rows <- list()
  tract_rows <- list()
  summary_index <- 0L
  pairwise_index <- 0L
  agreement_index <- 0L
  tract_index <- 0L

  for (threshold in thresholds) {
    # Desert flag under the strict rule score < threshold, computed per method.
    classifications <- lapply(method_columns, function(column) {
      score <- eligible_data[[column]]
      is.finite(score) & score < threshold
    })

    for (method in method_names) {
      score <- eligible_data[[method_columns[[method]]]]
      flag <- classifications[[method]]
      desert_children <- sum(children[flag])
      summary_index <- summary_index + 1L
      summary_rows[[summary_index]] <- data.frame(
        threshold = threshold,
        method = method,
        n_eligible_tracts = n_tracts,
        n_desert_tracts = sum(flag),
        desert_tract_rate = mean(flag),
        desert_tract_pct = 100 * mean(flag),
        children_in_desert_tracts = desert_children,
        total_children = total_children,
        desert_child_rate = desert_children / total_children,
        desert_child_pct = 100 * desert_children / total_children,
        n_exactly_threshold = sum(is.finite(score) & score == threshold),
        binary_rule = "score < threshold",
        stringsAsFactors = FALSE
      )
    }

    tract_index <- tract_index + 1L
    tract_rows[[tract_index]] <- data.frame(
      GEOID = ids,
      threshold = threshold,
      total_under5E = children,
      is_desert_ppr = classifications$ppr,
      is_desert_2sfca = classifications$`2sfca`,
      is_desert_e2sfca = classifications$e2sfca,
      stringsAsFactors = FALSE
    )

    for (pair in method_pairs) {
      method_a <- pair[[1L]]
      method_b <- pair[[2L]]
      flag_a <- classifications[[method_a]]
      flag_b <- classifications[[method_b]]
      children_a <- sum(children[flag_a])
      children_b <- sum(children[flag_b])
      kappa_result <- cohen_kappa_binary(flag_a, flag_b)

      pairwise_index <- pairwise_index + 1L
      pairwise_rows[[pairwise_index]] <- data.frame(
        threshold = threshold,
        method_a = method_a,
        method_b = method_b,
        tract_count_gap_a_minus_b = sum(flag_a) - sum(flag_b),
        tract_rate_gap_a_minus_b = mean(flag_a) - mean(flag_b),
        tract_pct_point_gap_a_minus_b = 100 * (mean(flag_a) - mean(flag_b)),
        abs_tract_pct_point_gap = 100 * abs(mean(flag_a) - mean(flag_b)),
        child_count_gap_a_minus_b = children_a - children_b,
        child_rate_gap_a_minus_b =
          (children_a - children_b) / total_children,
        child_pct_point_gap_a_minus_b =
          100 * (children_a - children_b) / total_children,
        abs_child_pct_point_gap =
          100 * abs(children_a - children_b) / total_children,
        stringsAsFactors = FALSE
      )

      a_only <- flag_a & !flag_b
      b_only <- !flag_a & flag_b
      agreement_index <- agreement_index + 1L
      agreement_rows[[agreement_index]] <- data.frame(
        threshold = threshold,
        method_a = method_a,
        method_b = method_b,
        n_eligible_tracts = n_tracts,
        n_both_desert = sum(flag_a & flag_b),
        n_both_not_desert = sum(!flag_a & !flag_b),
        n_method_a_only = sum(a_only),
        n_method_b_only = sum(b_only),
        n_agree = sum(flag_a == flag_b),
        agreement_rate = unname(kappa_result[["observed_agreement"]]),
        agreement_pct = 100 * unname(kappa_result[["observed_agreement"]]),
        expected_agreement_rate =
          unname(kappa_result[["expected_agreement"]]),
        cohen_kappa = unname(kappa_result[["kappa"]]),
        children_in_discordant_tracts = sum(children[a_only | b_only]),
        stringsAsFactors = FALSE
      )
    }
  }

  list(
    summary = do.call(rbind, summary_rows),
    pairwise_gaps = do.call(rbind, pairwise_rows),
    agreement = do.call(rbind, agreement_rows),
    tract_flags = do.call(rbind, tract_rows)
  )
}
