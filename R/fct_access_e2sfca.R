# P01 Step 2.3 -- Enhanced Two-Step Floating Catchment Area (E2SFCA); PRIMARY measure
#
# WHAT: compute_e2sfca() wraps accessibility::floating_catchment_area() with a
#       STEPPED distance decay (Luo & Qi 2009). Helpers build the decay
#       specification (luo_qi_decay_spec), an independent reference weight function
#       (luo_qi_weight_reference) that cross-checks the package's weights, and a
#       floating-point boundary shim (p01_next_double_up).
# WHY:  E2SFCA is the paper's PRIMARY access measure and headline desert count.
#       Same two steps as 2SFCA, but providers are down-weighted by drive time.
# KEY:  Stepped weights are 1.00 on (0,5], 0.68 on (5,10], 0.22 on (10,15], and 0
#       beyond 15 minutes -- RIGHT-CLOSED bands. The `accessibility` package's step
#       decay is LEFT-OPEN (the weight changes once travel_cost >= step), which
#       would push a pair sitting EXACTLY on 5/10/15 minutes into the wrong (lower)
#       band. To fix this WITHOUT changing any weight, each breakpoint is nudged up
#       by one representable double (a "ULP shift"; see p01_next_double_up) so an
#       exact-boundary travel time stays in the band ending at that boundary.
#       luo_qi_weight_reference re-derives the intended right-closed weights in
#       plain R as an independent check that the package returns the same numbers.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

p01_next_double_up <- function(x) {
  # Return the next representable double above each x -- the moral equivalent of
  # C's nextafter(x, +Inf) for positive x. Used to nudge each decay breakpoint up
  # by one ULP so a travel time sitting EXACTLY on 5/10/15 min stays in the band
  # that ends at the boundary (see luo_qi_decay_spec for why this is needed).
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x <= 0)) {
    stop("x must contain finite, positive numeric values.", call. = FALSE)
  }

  # For positive normal doubles, spacing in the current binary binade is
  # 2^(floor(log2(x)) - 52). Adding that spacing yields the next representable
  # value (base R does not expose C's nextafter()).
  spacing <- 2^(floor(log2(x)) - (.Machine$double.digits - 1L))
  shifted <- x + spacing
  if (any(shifted <= x)) {
    stop("Could not move every boundary to its next representable value.", call. = FALSE)
  }
  shifted
}

luo_qi_decay_spec <- function(
    breaks = c(5, 10, 15),
    band_weights = c(1.00, 0.68, 0.22)) {
  # Validate the requested design: exactly three strictly increasing positive
  # breakpoints (default 5/10/15 min) and three weights in [0,1], with the first
  # equal to 1.00 (full weight in the nearest band).
  if (length(breaks) != 3L || length(band_weights) != 3L ||
      anyNA(breaks) || anyNA(band_weights) ||
      any(diff(breaks) <= 0) || any(breaks <= 0) ||
      any(band_weights < 0 | band_weights > 1) || band_weights[[1L]] != 1) {
    stop(paste0(
      "Expected three strictly increasing positive breaks and three weights ",
      "in [0, 1], with the first weight equal to 1."
    ),
         call. = FALSE)
  }

  # accessibility 1.5.0 prepends (step=0, weight=1) and changes weight when
  # travel_cost >= step. Moving each requested right-closed boundary up one
  # representable double makes exact 5/10/15-minute observations remain in the
  # preceding band. The terminal zero is required because package weights name
  # the value starting at each step, not the value of the interval ending there.
  package_steps <- p01_next_double_up(as.numeric(breaks))
  package_weights <- c(as.numeric(band_weights[-1L]), 0)

  # Return BOTH the intended right-closed design (for reference/QA) and the
  # package-facing shifted steps + trimmed weights actually fed to decay_stepped.
  list(
    intended_breaks = as.numeric(breaks),
    intended_band_weights = as.numeric(band_weights),
    package_steps = package_steps,
    package_weights = package_weights,
    decay_function = accessibility::decay_stepped(
      steps = package_steps,
      weights = package_weights
    )
  )
}

luo_qi_weight_reference <- function(
    minutes,
    breaks = c(5, 10, 15),
    band_weights = c(1.00, 0.68, 0.22)) {
  # Independent, package-free implementation of the stepped weights. Using `<=`
  # at each break makes the bands right-closed exactly as intended; this is the
  # cross-check that the accessibility package reproduces these same weights.
  ifelse(
    minutes <= breaks[[1L]], band_weights[[1L]],
    ifelse(
      minutes <= breaks[[2L]], band_weights[[2L]],
      ifelse(minutes <= breaks[[3L]], band_weights[[3L]], 0)
    )
  )
}

compute_e2sfca <- function(
    travel_matrix,
    land_use_data,
    origin_ids,
    cutoff = 15,
    breaks = c(5, 10, 15),
    band_weights = c(1.00, 0.68, 0.22)) {
  # Contract checks mirror the other measures: required columns present; unique
  # OD pairs; unique + complete land-use ids; unique + complete origin ids.
  required_travel <- c("from_id", "to_id", "minutes")
  required_land <- c("id", "slots", "under5")
  if (!all(required_travel %in% names(travel_matrix))) {
    stop("travel_matrix is missing required columns.", call. = FALSE)
  }
  if (!all(required_land %in% names(land_use_data))) {
    stop("land_use_data is missing required columns.", call. = FALSE)
  }
  if (anyDuplicated(travel_matrix[c("from_id", "to_id")])) {
    stop("travel_matrix contains duplicate origin-destination pairs.", call. = FALSE)
  }
  if (anyDuplicated(land_use_data$id) || anyNA(land_use_data$id) ||
      anyNA(land_use_data$slots) || anyNA(land_use_data$under5)) {
    stop("land_use_data IDs must be unique and analysis columns complete.",
         call. = FALSE)
  }
  if (anyNA(origin_ids) || anyDuplicated(origin_ids)) {
    stop("origin_ids must be complete and unique.", call. = FALSE)
  }

  # Keep only routable OD pairs within the 15-min cutoff before the package call.
  # Pairs beyond cutoff would get weight 0 anyway; dropping them is cheaper and
  # makes the terminal-zero band explicit.
  included <- is.finite(travel_matrix$minutes) &
    travel_matrix$minutes >= 0 & travel_matrix$minutes <= cutoff
  travel_15 <- travel_matrix[included, required_travel, drop = FALSE]
  if (nrow(travel_15) == 0L) {
    stop("No routed OD pairs fall within the E2SFCA cutoff.", call. = FALSE)
  }

  # Build the ULP-shifted stepped decay (right-closed 5/10/15-min bands).
  spec <- luo_qi_decay_spec(breaks, band_weights)
  # Two-step floating catchment with the stepped decay = E2SFCA.
  package_result <- accessibility::floating_catchment_area(
    travel_matrix = travel_15,
    land_use_data = land_use_data,
    opportunity = "slots",
    travel_cost = "minutes",
    demand = "under5",
    method = "2sfca",
    decay_function = spec$decay_function,
    fill_missing_ids = TRUE
  )

  package_result <- as.data.frame(package_result, stringsAsFactors = FALSE)
  # Align the package output back to the requested origin order; ids the package
  # dropped (no reachable slots) are filled with access 0, not NA.
  output <- data.frame(
    GEOID = as.character(origin_ids),
    e2sfca = as.numeric(package_result$slots[
      match(as.character(origin_ids), as.character(package_result$id))
    ]),
    stringsAsFactors = FALSE
  )
  output$e2sfca[is.na(output$e2sfca)] <- 0
  output
}
