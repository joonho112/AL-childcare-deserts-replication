# P01 Step 2.5 -- catchment / decay sensitivity analysis
#
# WHAT: p01_compute_fca_scenario() runs one floating-catchment scenario under a
#       chosen decay shape and cutoff; p01_sensitivity_decay() builds the matching
#       accessibility decay function plus an independent pair-weight function.
# WHY:  Tests how sensitive the desert geography is to the modeling choices behind
#       the primary E2SFCA measure -- decay shape and catchment size -- so the paper
#       can show how much "desert" status is an artifact of those choices.
# KEY:  Three decay shapes: binary (flat weight 1 to cutoff), stepped (right-closed
#       thirds of the cutoff weighted 1/0.68/0.22/0 -- the E2SFCA family), and
#       exponential (exp(-lambda*t), calibrated so weight = 0.22 at the cutoff).
#       Cutoffs sweep roughly 5-60 minutes and may vary by urban/rural context via
#       analysis_minutes. Stepped breaks use the same one-ULP shift as the main
#       E2SFCA module so exact-boundary times land in the band ending at the
#       boundary. Providers whose weighted catchment demand is zero are dropped
#       (their supply/demand ratio is undefined) and counted in scenario QA.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

p01_next_double_up_sensitivity <- function(x) {
  # Same one-ULP-up shim as the main E2SFCA module, kept local so this step's
  # code is self-contained. Moves a breakpoint to the next representable double so
  # an exact-boundary travel time stays in the band that ends at the boundary.
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x <= 0)) {
    stop("x must contain finite, positive numeric values.", call. = FALSE)
  }
  spacing <- 2^(floor(log2(x)) - (.Machine$double.digits - 1L))
  shifted <- x + spacing
  if (any(shifted <= x)) {
    stop("Could not shift every boundary upward by one ULP.", call. = FALSE)
  }
  shifted
}

p01_sensitivity_decay <- function(decay_type, reference_cutoff = 15) {
  # For the requested decay shape, return BOTH the package decay_function and a
  # matching pair_weight(minutes) that reproduces the weights independently (used
  # to verify the package and to compute the zero-demand denominators below).
  if (!requireNamespace("accessibility", quietly = TRUE)) {
    stop("Package 'accessibility' is required.", call. = FALSE)
  }
  if (length(reference_cutoff) != 1L || is.na(reference_cutoff) ||
      !is.finite(reference_cutoff) || reference_cutoff <= 0) {
    stop("reference_cutoff must be one finite, positive number.", call. = FALSE)
  }
  decay_type <- match.arg(decay_type, c("binary", "stepped", "exponential"))

  # Binary: flat weight 1 within cutoff, 0 beyond (the 2SFCA catchment shape).
  if (decay_type == "binary") {
    return(list(
      decay_function = accessibility::decay_binary(cutoff = reference_cutoff),
      pair_weight = function(x) as.numeric(x <= reference_cutoff),
      description = paste0("binary; weight 1 through ", reference_cutoff,
                           " minutes and 0 beyond")
    ))
  }

  if (decay_type == "stepped") {
    # Compute the intended boundaries with the same arithmetic used by the
    # reference specification. Multiplying by the already-rounded literal 1/3
    # can land one ULP above cutoff / 3 for some cutoffs; shifting that value
    # again would move an exact boundary observation into the next band.
    breaks <- c(
      reference_cutoff / 3,
      2 * reference_cutoff / 3,
      reference_cutoff
    )
    shifted <- p01_next_double_up_sensitivity(breaks)
    # Package weights name the value starting AT each shifted step; accessibility
    # prepends (step 0, weight 1), so the leading 1.00 band is implicit and only
    # 0.68 / 0.22 / 0 are listed here.
    weights <- c(0.68, 0.22, 0)
    return(list(
      decay_function = accessibility::decay_stepped(
        steps = shifted,
        weights = weights
      ),
      pair_weight = function(x) {
        ifelse(x <= breaks[[1L]], 1,
               ifelse(x <= breaks[[2L]], 0.68,
                      ifelse(x <= breaks[[3L]], 0.22, 0)))
      },
      description = paste0(
        "right-closed thirds of cutoff; weights 1/0.68/0.22/0; ",
        "package steps shifted upward one ULP"
      )
    ))
  }

  # Exponential: pick lambda so exp(-lambda*cutoff) = 0.22, matching the stepped
  # family's weight at the outer edge; pairs are still truncated at the cutoff.
  lambda <- -log(0.22) / reference_cutoff
  list(
    decay_function = accessibility::decay_exponential(decay_value = lambda),
    pair_weight = function(x) exp(-lambda * x),
    description = paste0(
      "exponential exp(-lambda*t); lambda=", format(lambda, digits = 15),
      "; weight at cutoff=0.22; pairs truncated at cutoff"
    )
  )
}

p01_compute_fca_scenario <- function(
    travel_matrix,
    land_use_data,
    origin_ids,
    decay_type,
    reference_cutoff,
    scenario_id) {
  # The cost column here is analysis_minutes (which may be urban/rural-adjusted),
  # not the raw 'minutes' used elsewhere; it is renamed to 'minutes' just before
  # the package call.
  required_travel <- c("from_id", "to_id", "analysis_minutes")
  required_land <- c("id", "under5", "slots")
  # Strict gates: required columns; unique OD pairs; costs finite, non-negative,
  # and within cutoff; unique + complete land-use ids and origins; and full id
  # coverage of the matrix and origins by the land-use table.
  if (!all(required_travel %in% names(travel_matrix)) ||
      !all(required_land %in% names(land_use_data))) {
    stop("Sensitivity FCA inputs are missing required columns.", call. = FALSE)
  }
  if (anyDuplicated(travel_matrix[c("from_id", "to_id")]) ||
      anyNA(travel_matrix[required_travel]) ||
      any(!is.finite(travel_matrix$analysis_minutes)) ||
      any(travel_matrix$analysis_minutes < 0) ||
      any(travel_matrix$analysis_minutes > reference_cutoff)) {
    stop("Travel matrix failed uniqueness or cost gates.", call. = FALSE)
  }
  if (anyDuplicated(land_use_data$id) || anyNA(land_use_data[required_land]) ||
      any(!is.finite(land_use_data$under5)) ||
      any(!is.finite(land_use_data$slots)) ||
      any(land_use_data$under5 < 0) || any(land_use_data$slots < 0)) {
    stop("Land-use data failed ID or nonnegativity gates.", call. = FALSE)
  }
  if (anyDuplicated(origin_ids) || anyNA(origin_ids)) {
    stop("origin_ids must be complete and unique.", call. = FALSE)
  }
  matrix_ids <- unique(c(as.character(travel_matrix$from_id),
                         as.character(travel_matrix$to_id)))
  if (!all(matrix_ids %in% as.character(land_use_data$id)) ||
      !all(as.character(origin_ids) %in% as.character(land_use_data$id))) {
    stop("Land-use data does not cover every matrix/origin id.", call. = FALSE)
  }

  # Build the decay (and its independent pair-weight function) for this scenario.
  decay <- p01_sensitivity_decay(decay_type, reference_cutoff)
  # FCA step 1, done explicitly here so zero-demand catchments can be detected:
  # weight each origin's under-5 demand by the decay, then sum per provider to get
  # the provider's catchment demand (the denominator of its supply/demand ratio).
  demand_lookup <- stats::setNames(land_use_data$under5, land_use_data$id)
  pair_weights <- decay$pair_weight(travel_matrix$analysis_minutes)
  weighted_demand <- pair_weights * demand_lookup[travel_matrix$from_id]
  denominator_by_provider <- rowsum(
    weighted_demand,
    group = travel_matrix$to_id,
    reorder = FALSE,
    na.rm = FALSE
  )[, 1]
  zero_denominator_providers <- names(denominator_by_provider)[
    !is.finite(denominator_by_provider) | denominator_by_provider <= 0
  ]

  # The FCA opportunity/demand ratio is undefined when a provider's weighted
  # catchment demand is zero. Such providers cannot contribute to access for a
  # positive-demand origin in this scenario, so remove their pairs before the
  # package call and retain their count in QA metadata.
  package_matrix <- travel_matrix[
    !travel_matrix$to_id %in% zero_denominator_providers,
    required_travel,
    drop = FALSE
  ]
  # Rename the cost column to the 'minutes' name the accessibility package expects.
  names(package_matrix)[names(package_matrix) == "analysis_minutes"] <-
    "minutes"
  if (nrow(package_matrix) == 0L) {
    stop("No positive-denominator provider remains in scenario ", scenario_id,
         ".", call. = FALSE)
  }

  # Hand the surviving pairs to the package to compute the two-step access score.
  package_result <- accessibility::floating_catchment_area(
    travel_matrix = as.data.frame(package_matrix),
    land_use_data = as.data.frame(land_use_data),
    opportunity = "slots",
    travel_cost = "minutes",
    demand = "under5",
    method = "2sfca",
    decay_function = decay$decay_function,
    fill_missing_ids = TRUE
  )
  package_result <- as.data.frame(package_result, stringsAsFactors = FALSE)
  value_columns <- setdiff(names(package_result), "id")
  if (length(value_columns) != 1L) {
    stop("Expected one FCA value column in scenario ", scenario_id, ".",
         call. = FALSE)
  }

  # Align to the requested origin order; origins the package dropped (no reachable
  # slots) are filled with access 0.
  output <- data.frame(
    GEOID = as.character(origin_ids),
    access = as.numeric(package_result[[value_columns]][
      match(as.character(origin_ids), as.character(package_result$id))
    ]),
    stringsAsFactors = FALSE
  )
  output$access[is.na(output$access)] <- 0
  if (any(!is.finite(output$access)) || any(output$access < 0)) {
    stop("FCA output is NA/Inf/negative in scenario ", scenario_id, ".",
         call. = FALSE)
  }

  # QA counts: how many providers each origin could reach at all (raw, before the
  # zero-denominator filter)...
  raw_counts <- table(travel_matrix$from_id)
  output$n_providers <- as.integer(raw_counts[output$GEOID])
  output$n_providers[is.na(output$n_providers)] <- 0L
  output$no_provider <- output$n_providers == 0L

  # ...versus how many providers survived the zero-denominator filter and could
  # actually contribute access (FCA-eligible).
  reachability <- travel_matrix[
    !travel_matrix$to_id %in% zero_denominator_providers,
    c("from_id", "to_id"),
    drop = FALSE
  ]
  eligible_counts <- table(reachability$from_id)
  output$n_fca_eligible_providers <- as.integer(
    eligible_counts[output$GEOID]
  )
  output$n_fca_eligible_providers[
    is.na(output$n_fca_eligible_providers)
  ] <- 0L

  # Attach per-scenario QA metadata (pair counts, excluded providers, decay text)
  # so the sensitivity sweep is fully auditable.
  attr(output, "scenario_qa") <- data.frame(
    scenario_id = scenario_id,
    n_input_pairs = nrow(travel_matrix),
    n_package_pairs = nrow(package_matrix),
    n_zero_denominator_providers_excluded = length(zero_denominator_providers),
    n_zero_denominator_pairs_excluded = nrow(travel_matrix) - nrow(package_matrix),
    decay_description = decay$description,
    stringsAsFactors = FALSE
  )
  output
}
