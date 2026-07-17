#!/usr/bin/env Rscript

# Step 1.1 — Build the canonical, privacy-minimized provider supply layer.
#
# WHAT: Turns the DHR licensed-provider registry into the analytic supply sf:
#       one POINT per provider carrying only non-identifying attributes plus
#       day/night capacity and QRIS quality weights, in EPSG:26930.
# WHY:  Supply is one half of every accessibility measure in the paper, and
#       this is a PUBLIC replication package -- so the layer must reproduce the
#       exact provider universe and slot totals while carrying no PII.
# INPUTS / OUTPUTS: canonical registry (programs_all.rds) + curated geocoded
#       provider sf -> data/analytic/01_supply_providers.rds
#       (+ exclusion-flow and by-type summary CSVs).
# KEY:  (1) 2,167 registry rows -> 2,164 providers; the 3 dropped lack usable
#       coordinates (155 day slots), leaving 117,062 analytic day slots.
#       (2) The registry is authoritative for ATTRIBUTES but the curated sf is
#       authoritative for COORDINATES: 119 providers have missing registry
#       lat/long that the curated geometry recovers, so a naive NA filter would
#       wrongly discard them. (3) Unrated QRIS tiers are coalesced to "Star 1"
#       (Alabama's unrated facilities are a structural Faith-Based/Excepted
#       exemption, not non-participation). (4) A hard PII column scan and a
#       capacity-conservation stopifnot() fail loudly before anything is saved.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

source(file.path("R", "fct_io.R"))

required_packages <- c("dplyr", "readr", "sf", "tibble")
missing_packages <- required_packages[!vapply(
  required_packages, requireNamespace, logical(1), quietly = TRUE
)]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "))
}

set.seed(20260715)

registry_wrapper <- read_src(PATH_PROGRAMS_ALL)
if (!inherits(registry_wrapper, "alccdf_program_deduped") ||
    !is.data.frame(registry_wrapper$data)) {
  stop("programs_all.rds does not contain the expected canonical registry wrapper.")
}
registry <- registry_wrapper$data
curated_sf <- read_src(PATH_PROGRAMS_SF)

stopifnot(
  inherits(curated_sf, "sf"),
  nrow(registry) == 2167L,
  dplyr::n_distinct(registry$facility_id) == 2167L,
  nrow(curated_sf) == 2164L,
  dplyr::n_distinct(curated_sf$facility_id) == 2164L,
  all(as.character(curated_sf$facility_id) %in% as.character(registry$facility_id))
)

registry <- registry |>
  dplyr::mutate(facility_id = as.character(.data$facility_id))
curated_sf <- curated_sf |>
  dplyr::mutate(facility_id = as.character(.data$facility_id))

# The registry is authoritative for attributes. The curated sf object is
# authoritative only for coordinates: 119 usable points are absent from the
# registry latitude/longitude columns and would be lost by a naive NA filter.
coordinate_match <- match(registry$facility_id, curated_sf$facility_id)
has_curated_coordinate <- !is.na(coordinate_match)
registry_coordinate_missing <- is.na(registry$latitude) | is.na(registry$longitude)
recovered_by_curated <- has_curated_coordinate & registry_coordinate_missing

excluded <- registry[!has_curated_coordinate, , drop = FALSE]
included <- registry[has_curated_coordinate, , drop = FALSE]
included_geometry <- sf::st_geometry(curated_sf)[coordinate_match[has_curated_coordinate]]

# QRIS quality tier. Unrated providers are coalesced to "Star 1": in Alabama an
# unrated status is a structural Faith-Based/Excepted exemption, not a choice to
# opt out, so it is treated as the lowest rated rung rather than as missing.
# `facility_tier_original` is kept alongside so the rated-vs-unrated split stays
# recoverable for any quality-adjusted sensitivity.
qris_original <- as.character(included$facility_tier_original)
qris_tier <- dplyr::coalesce(qris_original, "Star 1")
qris_levels <- paste("Star", 1:5)
if (any(!qris_tier %in% qris_levels)) {
  stop("Unexpected QRIS tier values in the canonical registry.")
}

# Three prebuilt quality-weight schemes (linear / binary high-quality /
# convex exponential). They let a downstream quality-adjusted analysis reweight
# capacity without recomputing tiers; the primary desert measures use raw slots.
tier_weight_linear <- unname(c(
  "Star 1" = 0.2, "Star 2" = 0.4, "Star 3" = 0.6,
  "Star 4" = 0.8, "Star 5" = 1.0
)[qris_tier])
tier_weight_binary <- as.numeric(qris_tier %in% c("Star 3", "Star 4", "Star 5"))
tier_weight_exp <- unname(c(
  "Star 1" = 0.1, "Star 2" = 0.2, "Star 3" = 0.4,
  "Star 4" = 0.7, "Star 5" = 1.0
)[qris_tier])

# Deliberate allowlist: facility_id is the only row identifier retained.
# Names, addresses, phone numbers, staff/contact fields, and license numbers
# never enter the analytic object.
supply_data <- tibble::tibble(
  facility_id = included$facility_id,
  region = included$region,
  county = included$county,
  facility_type = included$facility_type,
  operation_type = included$operation_type,
  day_capacity = as.numeric(included$day_capacity),
  night_capacity = as.numeric(included$night_capacity),
  total_capacity = as.numeric(included$total_capacity),
  has_day_capacity = included$has_day_capacity,
  has_night_capacity = included$has_night_capacity,
  night_to_day_ratio = as.numeric(included$night_to_day_ratio),
  day_oper_hours = as.numeric(included$day_oper_hours),
  night_oper_hours = as.numeric(included$night_oper_hours),
  day_age_range = included$day_age_range,
  day_age_min = as.numeric(included$day_age_min),
  day_age_max = as.numeric(included$day_age_max),
  day_age_range_num = as.numeric(included$day_age_range_num),
  day_age_infants_toddlers = included$day_age_infants_toddlers,
  day_age_preschool = included$day_age_preschool,
  day_age_school_aged = included$day_age_school_aged,
  night_age_range = included$night_age_range,
  night_age_min = as.numeric(included$night_age_min),
  night_age_max = as.numeric(included$night_age_max),
  night_age_range_num = as.numeric(included$night_age_range_num),
  night_age_infants_toddlers = included$night_age_infants_toddlers,
  night_age_preschool = included$night_age_preschool,
  night_age_school_aged = included$night_age_school_aged,
  facility_tier_original = factor(qris_original, levels = qris_levels, ordered = TRUE),
  facility_tier = factor(qris_tier, levels = qris_levels, ordered = TRUE),
  was_originally_rated = !is.na(qris_original),
  is_high_quality = qris_tier %in% c("Star 3", "Star 4", "Star 5"),
  tier_weight_linear = tier_weight_linear,
  tier_weight_binary = tier_weight_binary,
  tier_weight_exp = tier_weight_exp,
  capacity_qa_linear = .data$day_capacity * .data$tier_weight_linear,
  capacity_qa_binary = .data$day_capacity * .data$tier_weight_binary,
  capacity_qa_exp = .data$day_capacity * .data$tier_weight_exp,
  snapshot_date = included$snapshot_date
)

# Attach the recovered coordinates and project to EPSG:26930 (NAD83 / Alabama
# East, meters) -- the single analysis CRS shared by every P01 spatial layer so
# distances, areas, and point-in-polygon tests are all in consistent meters.
supply_sf <- sf::st_sf(supply_data, geometry = included_geometry) |>
  sf::st_transform(26930)

type_summary <- supply_sf |>
  sf::st_drop_geometry() |>
  dplyr::group_by(.data$facility_type) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    pct_providers = 100 * .data$n_providers / nrow(supply_sf),
    total_day_slots = sum(.data$day_capacity),
    pct_day_slots = 100 * .data$total_day_slots / sum(supply_sf$day_capacity),
    mean_day_slots = mean(.data$day_capacity),
    median_day_slots = stats::median(.data$day_capacity),
    total_qa_linear = sum(.data$capacity_qa_linear),
    total_qa_binary = sum(.data$capacity_qa_binary),
    total_qa_exp = sum(.data$capacity_qa_exp),
    n_high_quality = sum(.data$is_high_quality),
    n_originally_unrated = sum(!.data$was_originally_rated),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$total_day_slots), .data$facility_type)

exclusion_flow <- tibble::tibble(
  stage = c(
    "Canonical licensed-provider registry",
    "Attach curated coordinates by facility_id",
    "Exclude records without curated coordinates",
    "Review zero-day and No Operation records",
    "Final analytic provider universe"
  ),
  criterion = c(
    "No exclusion",
    "Retain every registry record matched to the curated sf coordinate layer",
    "Curated coordinate unavailable",
    "Retain licensed records with zero day capacity as zero supply",
    "Coordinate-complete, privacy-minimized provider sf"
  ),
  n_input = c(2167L, 2167L, 2167L, 2164L, 2164L),
  n_excluded = c(0L, 0L, 3L, 0L, 0L),
  n_remaining = c(2167L, 2167L, 2164L, 2164L, 2164L),
  day_slots_input = c(117217, 117217, 117217, 117062, 117062),
  day_slots_excluded = c(0, 0, 155, 0, 0),
  day_slots_remaining = c(117217, 117217, 117062, 117062, 117062),
  n_registry_coordinate_missing_recovered = c(0L, sum(recovered_by_curated), 0L, 0L, sum(recovered_by_curated)),
  note = c(
    "Canonical attributes come from programs_all.rds.",
    "Curated geometry preserves registry rows whose embedded latitude/longitude are missing.",
    "All three excluded records lack both registry coordinates and curated geometry.",
    paste0(
      sum(supply_sf$day_capacity == 0), " zero-day records (including ",
      sum(supply_sf$operation_type == "No Operation"),
      " labeled No Operation) remain licensed records and contribute zero slots."
    ),
    "Facility names, addresses, phones, people, and license identifiers are omitted."
  )
)

expected_type_counts <- c(
  "Center" = 1384L,
  "Family Home" = 299L,
  "Group Home" = 215L,
  "Faith-Based" = 234L,
  "Excepted (University/Other)" = 32L
)
observed_type_counts <- table(as.character(supply_sf$facility_type))
# Column-name blocklist for the PII scan below. If any analytic column name
# matches one of these identifying concepts, the gate aborts before saving.
privacy_pattern <- paste(
  c("facility_name", "address", "phone", "director", "consultant", "contact",
    "licensee", "pastor", "license_number", "provider_id"),
  collapse = "|"
)

# Master safety gate: fails loudly if any assumption breaks. It certifies the
# 2,164/3-provider split, exact 119 recovered coordinates, the 155 excluded and
# 117,062 retained day slots (capacity conservation), the frozen facility-type
# counts, that every quality-adjusted capacity equals slots x weight, the
# EPSG:26930 point geometry -- and, critically, that NO column name matches a
# PII pattern. Nothing is written unless all of this holds.
stopifnot(
  sum(has_curated_coordinate) == 2164L,
  sum(!has_curated_coordinate) == 3L,
  sum(recovered_by_curated) == 119L,
  sum(excluded$day_capacity) == 155,
  nrow(supply_sf) == 2164L,
  dplyr::n_distinct(supply_sf$facility_id) == 2164L,
  !anyDuplicated(supply_sf$facility_id),
  sum(supply_sf$day_capacity) == 117062,
  identical(as.integer(observed_type_counts[names(expected_type_counts)]), unname(expected_type_counts)),
  all(!is.na(supply_sf$facility_tier)),
  all(!is.na(supply_sf$tier_weight_linear)),
  all(abs(supply_sf$capacity_qa_linear - supply_sf$day_capacity * supply_sf$tier_weight_linear) < 1e-10),
  all(abs(supply_sf$capacity_qa_binary - supply_sf$day_capacity * supply_sf$tier_weight_binary) < 1e-10),
  all(abs(supply_sf$capacity_qa_exp - supply_sf$day_capacity * supply_sf$tier_weight_exp) < 1e-10),
  sf::st_crs(supply_sf)$epsg == 26930L,
  all(sf::st_geometry_type(supply_sf) == "POINT"),
  !any(sf::st_is_empty(supply_sf)),
  all(sf::st_is_valid(supply_sf)),
  !any(grepl(privacy_pattern, names(supply_sf), ignore.case = TRUE))
)

analytic_path <- p01_path("data", "analytic", "01_supply_providers.rds")
flow_path <- p01_path("outputs", "tables", "01_supply_exclusion_flow.csv")
type_path <- p01_path("outputs", "tables", "01_supply_summary_by_type.csv")

saveRDS(supply_sf, analytic_path)
readr::write_csv(exclusion_flow, flow_path, na = "")
readr::write_csv(type_summary, type_path, na = "")

message(
  "Step 1.1 complete: 2,167 registry records -> 2,164 providers; ",
  "119 registry-coordinate gaps preserved; 3 records/155 slots excluded; ",
  "117,062 analytic day slots."
)
