# P01 Step 2.2 -- Two-Step Floating Catchment Area (2SFCA)
#
# WHAT: compute_2sfca() wraps accessibility::floating_catchment_area() to produce
#       the classic Luo & Wang (2003) 2SFCA access score, in slots per child.
# WHY:  2SFCA is the paper's second measure. Unlike PPR, demand and supply may
#       cross tract boundaries within a drive-time catchment; but it treats every
#       provider inside the catchment equally, with no distance weighting.
# KEY:  Decay is BINARY -- weight 1 for travel time <= cutoff (default 15 min) and
#       0 beyond: a hard 15-minute catchment with no within-catchment decay. This
#       is the deliberate contrast to E2SFCA's stepped decay. Travel times are
#       OSRM drive-time minutes. Inputs are validated strictly (required columns;
#       complete, finite, non-negative costs; unique origin-destination pairs;
#       unique land-use ids; and full id coverage of the travel matrix).
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

validate_2sfca_inputs <- function(travel_matrix, land_use_data) {
  # travel_matrix = long OD table (origin tract -> provider, drive-time minutes).
  # land_use_data = per-id demand (under5) and opportunity (slots).
  required_travel <- c("from_id", "to_id", "minutes")
  required_land_use <- c("id", "under5", "slots")

  if (!is.data.frame(travel_matrix) ||
      !all(required_travel %in% names(travel_matrix))) {
    stop(
      "travel_matrix must contain from_id, to_id, and minutes.",
      call. = FALSE
    )
  }
  if (!is.data.frame(land_use_data) ||
      !all(required_land_use %in% names(land_use_data))) {
    stop(
      "land_use_data must contain id, under5, and slots.",
      call. = FALSE
    )
  }
  if (anyNA(travel_matrix[required_travel]) ||
      any(!is.finite(travel_matrix$minutes)) ||
      any(travel_matrix$minutes < 0)) {
    stop("Travel matrix values must be complete, finite, and nonnegative.", call. = FALSE)
  }
  if (anyDuplicated(travel_matrix[c("from_id", "to_id")])) {
    stop("travel_matrix has duplicate origin-destination pairs.", call. = FALSE)
  }
  if (anyNA(land_use_data[required_land_use]) ||
      any(!is.finite(land_use_data$under5)) ||
      any(!is.finite(land_use_data$slots)) ||
      any(land_use_data$under5 < 0) ||
      any(land_use_data$slots < 0)) {
    stop("Land-use ids, demand, and opportunity must be complete and nonnegative.", call. = FALSE)
  }
  if (anyDuplicated(land_use_data$id)) {
    stop("land_use_data$id must be unique.", call. = FALSE)
  }

  # Every id that appears in the travel matrix must have demand/supply data.
  matrix_ids <- unique(c(
    as.character(travel_matrix$from_id),
    as.character(travel_matrix$to_id)
  ))
  if (!all(matrix_ids %in% as.character(land_use_data$id))) {
    stop("land_use_data does not cover every travel-matrix id.", call. = FALSE)
  }
  invisible(TRUE)
}

compute_2sfca <- function(
    travel_matrix,
    land_use_data,
    cutoff = 15,
    fill_missing_ids = TRUE) {
  # The 2SFCA arithmetic is delegated to the peer-reviewed 'accessibility'
  # package rather than re-implemented, so the measure matches its published spec.
  if (!requireNamespace("accessibility", quietly = TRUE)) {
    stop("Package 'accessibility' is required.", call. = FALSE)
  }
  if (length(cutoff) != 1L || is.na(cutoff) ||
      !is.finite(cutoff) || cutoff < 0) {
    stop("cutoff must be one finite, nonnegative number.", call. = FALSE)
  }
  validate_2sfca_inputs(travel_matrix, land_use_data)

  # method = "2sfca" with decay_binary(cutoff): step 1 gives each provider a
  # supply/demand ratio over all children within `cutoff` minutes; step 2 sums
  # the reachable providers' ratios within `cutoff` minutes of each tract. Binary
  # decay = equal weight inside the catchment, 0 outside (no distance falloff).
  # fill_missing_ids keeps ids with no reachable pair at an access score of 0.
  accessibility::floating_catchment_area(
    travel_matrix = travel_matrix,
    land_use_data = land_use_data,
    opportunity = "slots",
    travel_cost = "minutes",
    demand = "under5",
    method = "2sfca",
    decay_function = accessibility::decay_binary(cutoff = cutoff),
    fill_missing_ids = fill_missing_ids
  )
}
