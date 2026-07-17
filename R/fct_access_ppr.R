# P01 Step 2.1 -- containment-based Provider-to-Population Ratio (PPR)
#
# WHAT: assign_providers_to_tracts() places each licensed provider in exactly one
#       census tract by point-in-polygon containment; compute_ppr() then divides
#       the day-care slots located INSIDE each tract by that tract's children
#       under 5 to produce the PPR access score (plus quality-weighted variants).
# WHY:  PPR is the simplest of the paper's three measures -- a "container" model
#       that assumes families never cross tract boundaries. It is the baseline the
#       two floating-catchment measures (2SFCA, E2SFCA) are compared against.
# KEY:  PPR is in the same "slots per child" units as 2SFCA/E2SFCA. Providers that
#       fall on a shared tract boundary are broken deterministically (strict
#       interior first, then the lexicographically smallest GEOID) so the rare tie
#       is reproducible and auditable. Zero-demand tracts get PPR = NA so every
#       measure reports on the same nonzero-demand universe (1,409 tracts). Input
#       validation is intentionally strict and fails loudly.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Assign every provider to exactly one tract by point-in-polygon containment.
# Returns the provider table (geometry dropped) with the chosen GEOID plus audit
# columns recording how each assignment was made.
assign_providers_to_tracts <- function(
    providers,
    tracts,
    provider_id = "facility_id",
    tract_id = "GEOID") {
  # Guardrails: both inputs sf; identical CRS (analysis CRS is EPSG:26930);
  # required id columns present; ids complete and unique; geometries non-empty.
  # Any violation stops the run rather than silently mis-assigning a provider.
  if (!inherits(providers, "sf") || !inherits(tracts, "sf")) {
    stop("providers and tracts must both be sf objects.", call. = FALSE)
  }
  if (sf::st_crs(providers) != sf::st_crs(tracts)) {
    stop("providers and tracts must use the same CRS.", call. = FALSE)
  }
  if (!provider_id %in% names(providers) || !tract_id %in% names(tracts)) {
    stop("Provider or tract identifier column is missing.", call. = FALSE)
  }
  if (anyNA(providers[[provider_id]]) || anyDuplicated(providers[[provider_id]])) {
    stop("Provider identifiers must be complete and unique.", call. = FALSE)
  }
  if (anyNA(tracts[[tract_id]]) || anyDuplicated(tracts[[tract_id]])) {
    stop("Tract identifiers must be complete and unique.", call. = FALSE)
  }
  if (any(sf::st_is_empty(providers)) || any(sf::st_is_empty(tracts))) {
    stop("Provider and tract geometries must be non-empty.", call. = FALSE)
  }

  # st_intersects is a closed-set, boundary-inclusive point-in-polygon rule.
  # st_within is evaluated separately so boundary cases can be counted. If a
  # boundary point intersects more than one tract, the lexicographically first
  # GEOID is selected. This makes the rare tie reproducible and auditable.
  candidates <- sf::st_intersects(providers, tracts, sparse = TRUE)
  strict_interior <- sf::st_within(providers, tracts, sparse = TRUE)
  tract_values <- as.character(tracts[[tract_id]])

  # Deterministic pick: prefer a tract that STRICTLY contains the point; if the
  # point only touches shared boundaries, fall back to any intersected tract.
  # Within either set choose the smallest GEOID so the rare tie is reproducible.
  choose_tract <- function(candidate_index, interior_index) {
    if (length(interior_index) > 0L) {
      interior_index[order(tract_values[interior_index])][[1L]]
    } else if (length(candidate_index) > 0L) {
      candidate_index[order(tract_values[candidate_index])][[1L]]
    } else {
      NA_integer_
    }
  }

  # Resolve one winning tract index per provider (NA if the point lies outside
  # every tract -- e.g. a geocode nudged just off the state boundary).
  chosen_index <- vapply(
    seq_along(candidates),
    function(i) choose_tract(candidates[[i]], strict_interior[[i]]),
    integer(1)
  )
  candidate_count <- lengths(candidates)
  interior_count <- lengths(strict_interior)
  # A boundary case = the point intersects >=1 tract but is strictly interior to
  # none (it sits exactly on one or more shared tract edges).
  is_boundary <- candidate_count > 0L & interior_count == 0L

  assignment <- sf::st_drop_geometry(providers)
  assignment[[tract_id]] <- ifelse(
    is.na(chosen_index),
    NA_character_,
    tract_values[chosen_index]
  )
  assignment$assignment_candidate_count <- as.integer(candidate_count)
  assignment$assignment_interior_count <- as.integer(interior_count)
  assignment$assignment_is_boundary <- is_boundary
  # Label WHY each provider landed where it did, so the assignment is auditable.
  assignment$assignment_rule <- dplyr::case_when(
    candidate_count == 0L ~ "unassigned",
    is_boundary & candidate_count > 1L ~ "boundary_min_geoid_tiebreak",
    is_boundary ~ "boundary_single_intersection",
    interior_count > 1L ~ "multiple_interior_min_geoid_tiebreak",
    TRUE ~ "strict_interior"
  )
  assignment
}

compute_ppr <- function(
    tracts,
    providers,
    demand_col = "total_under5E",
    provider_id = "facility_id",
    tract_id = "GEOID",
    capacity_col = "day_capacity",
    quality_capacity_cols = c(
      linear = "capacity_qa_linear",
      binary = "capacity_qa_binary",
      exp = "capacity_qa_exp"
    ),
    high_quality_col = "is_high_quality") {
  # The caller must map all three quality-weighted capacity columns (linear,
  # binary, exp weightings of slots by provider quality/QRIS star).
  if (!all(c("linear", "binary", "exp") %in% names(quality_capacity_cols))) {
    stop(
      "quality_capacity_cols must name linear, binary, and exp columns.",
      call. = FALSE
    )
  }
  required_tract <- c(tract_id, demand_col)
  required_provider <- c(
    provider_id, capacity_col, unname(quality_capacity_cols), high_quality_col
  )
  if (!all(required_tract %in% names(tracts))) {
    stop("The tract input is missing required PPR columns.", call. = FALSE)
  }
  if (!all(required_provider %in% names(providers))) {
    stop("The provider input is missing required PPR columns.", call. = FALSE)
  }

  # Demand = children under 5 per tract; must be finite and non-negative.
  demand <- as.numeric(tracts[[demand_col]])
  if (any(!is.finite(demand)) || any(demand < 0)) {
    stop("Demand must be finite and non-negative.", call. = FALSE)
  }
  # Supply = licensed day slots (raw plus the three quality-adjusted versions);
  # every capacity column must be numeric, finite, and non-negative.
  capacity_values <- sf::st_drop_geometry(providers)[
    c(capacity_col, unname(quality_capacity_cols))
  ]
  if (any(!vapply(capacity_values, is.numeric, logical(1))) ||
      any(!is.finite(as.matrix(capacity_values))) ||
      any(as.matrix(capacity_values) < 0)) {
    stop("All capacity inputs must be numeric, finite, and non-negative.", call. = FALSE)
  }
  # The high-quality flag must be a complete, clean binary indicator.
  high_quality <- providers[[high_quality_col]]
  if (anyNA(high_quality) ||
      any(!as.character(high_quality) %in% c("TRUE", "FALSE", "0", "1"))) {
    stop("The high-quality indicator must be complete and binary.", call. = FALSE)
  }

  # Step 1: assign every provider to its containing tract.
  assignment <- assign_providers_to_tracts(
    providers = providers,
    tracts = tracts,
    provider_id = provider_id,
    tract_id = tract_id
  )

  # Step 2: for each tract that received >=1 provider, sum the contained slots
  # (raw and each quality weighting) and count providers / high-quality providers.
  assigned <- assignment |>
    dplyr::filter(!is.na(.data[[tract_id]])) |>
    dplyr::group_by(.data[[tract_id]]) |>
    dplyr::summarise(
      n_providers = dplyr::n_distinct(.data[[provider_id]]),
      n_positive_capacity_providers = dplyr::n_distinct(
        .data[[provider_id]][.data[[capacity_col]] > 0]
      ),
      n_high_quality = sum(.data[[high_quality_col]], na.rm = TRUE),
      total_capacity = sum(.data[[capacity_col]]),
      total_capacity_qa_linear = sum(
        .data[[unname(quality_capacity_cols[["linear"]])]]
      ),
      total_capacity_qa_binary = sum(
        .data[[unname(quality_capacity_cols[["binary"]])]]
      ),
      total_capacity_qa_exp = sum(
        .data[[unname(quality_capacity_cols[["exp"]])]]
      ),
      .groups = "drop"
    )

  # Step 3: join tract totals back onto the full tract frame (tracts with no
  # contained provider coalesce to 0 slots), then form the ratios. PPR =
  # contained slots / under-5 demand, left NA where demand is 0 so zero-demand
  # tracts drop out of the shared desert-reporting universe.
  result <- tracts |>
    dplyr::left_join(assigned, by = tract_id) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c(
          "n_providers", "n_positive_capacity_providers", "n_high_quality"
        )),
        ~ dplyr::coalesce(as.integer(.x), 0L)
      ),
      dplyr::across(
        dplyr::all_of(c(
          "total_capacity", "total_capacity_qa_linear",
          "total_capacity_qa_binary", "total_capacity_qa_exp"
        )),
        ~ dplyr::coalesce(as.numeric(.x), 0)
      ),
      PPR = dplyr::if_else(
        .data[[demand_col]] > 0,
        .data$total_capacity / .data[[demand_col]],
        NA_real_
      ),
      PPR_qa_linear = dplyr::if_else(
        .data[[demand_col]] > 0,
        .data$total_capacity_qa_linear / .data[[demand_col]],
        NA_real_
      ),
      PPR_qa_binary = dplyr::if_else(
        .data[[demand_col]] > 0,
        .data$total_capacity_qa_binary / .data[[demand_col]],
        NA_real_
      ),
      PPR_qa_exp = dplyr::if_else(
        .data[[demand_col]] > 0,
        .data$total_capacity_qa_exp / .data[[demand_col]],
        NA_real_
      ),
      ppr_defined = .data[[demand_col]] > 0,
      no_contained_provider = .data$n_providers == 0L,
      no_positive_contained_capacity =
        .data$n_positive_capacity_providers == 0L
    )

  # Return the tract-level PPR table plus the provider-level assignment audit.
  list(
    tract_ppr = result,
    provider_assignment = assignment
  )
}
