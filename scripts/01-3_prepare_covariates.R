#!/usr/bin/env Rscript

# Step 1.3 — Reconstruct tract covariates from raw ACS E/M components.
#
# WHAT: Derives 12 socioeconomic covariates (poverty, SNAP, child public
#       assistance, unemployment, female labor-force participation, minority,
#       Hispanic, median household income, no-vehicle, 60+ min commute, no
#       internet, 30%+ rent burden) plus geographic covariates (log tract area,
#       population density, urban-overlap share) for the 1,436 tracts.
# WHY:  These are the SES and geography controls the Phase 5 regressions use to
#       ask whether desert geography survives adjustment. Rebuilding them from
#       raw estimate/MOE (E/M) components -- rather than reusing legacy derived
#       columns -- guarantees correct proportions and margins of error.
# INPUTS / OUTPUTS: Tier A ACS full extract + a fresh 2023 ACS5 API supplement +
#       2020 TIGER tracts + 2020 UAC20 urban areas ->
#       data/analytic/01_covariates_tracts.rds (+ dictionary, quality, and
#       correlation artifacts).
# KEY:  Ratios use the Census subset-ratio MOE formula, with the documented
#       fall-back to the sum-MOE form when the radicand goes negative
#       (proportion case). Minority rate is the exact complement of the
#       White-alone share, so its MOE is taken from ONE subset-ratio rather than
#       assuming independence between a total and its subset. Urban overlap is
#       computed in equal-area EPSG:5070 and clamped to [0,1]. A tigris 2.2.1
#       quirk forces criteria="2020" (cb=TRUE wrongly targets a ua10 URL). Fresh
#       API cells must reconcile exactly with the frozen extract, and the
#       ACS-only 9900 water tract is excluded before any rate is formed.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

required_packages <- c(
  "dplyr", "readr", "sf", "tibble", "tidycensus", "tigris"
)
missing_packages <- required_packages[!vapply(
  required_packages, requireNamespace, logical(1), quietly = TRUE
)]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "))
}

if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_moe.R"))) {
  stop("Run from the codebase root with shared IO and MOE helpers.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_moe.R"))

set.seed(20260715)

# Census "derived proportion" estimate and MOE for a subset ratio (numerator is
# a subset of the denominator). MOE(p) = sqrt(MOE_num^2 - p^2 * MOE_den^2)/den.
# When that radicand is negative (the proportion form breaks down), the Census
# guidance falls back to the SUM form sqrt(MOE_num^2 + p^2 * MOE_den^2)/den;
# `plus_fallback` records exactly which tracts used that safer branch so the
# choice is auditable rather than silent.
subset_ratio <- function(numerator_e, denominator_e, numerator_m, denominator_m) {
  valid <- !is.na(numerator_e) & !is.na(denominator_e) &
    !is.na(numerator_m) & !is.na(denominator_m) & denominator_e > 0
  estimate <- rep(NA_real_, length(denominator_e))
  moe <- rep(NA_real_, length(denominator_e))
  plus_fallback <- rep(FALSE, length(denominator_e))

  estimate[valid] <- numerator_e[valid] / denominator_e[valid]
  radicand <- numerator_m[valid]^2 -
    estimate[valid]^2 * denominator_m[valid]^2
  fallback_valid <- radicand < 0
  plus_fallback[which(valid)[fallback_valid]] <- TRUE
  radicand[fallback_valid] <- numerator_m[valid][fallback_valid]^2 +
    estimate[valid][fallback_valid]^2 * denominator_m[valid][fallback_valid]^2
  moe[valid] <- sqrt(radicand) / denominator_e[valid]

  list(estimate = estimate, moe = moe, plus_fallback = plus_fallback)
}

cv_from_em <- function(estimate, moe) {
  moe_cv(estimate, moe)
}

read_protected_census_key <- function(path) {
  if (!file.exists(path)) {
    stop("Protected Census API key file is missing.", call. = FALSE)
  }
  if (.Platform$OS.type != "windows") {
    permission_bits <- as.integer(file.info(path)$mode)
    if (is.na(permission_bits) ||
        bitwAnd(permission_bits, strtoi("077", base = 8L)) != 0L) {
      stop(
        "Protected Census API key must not be group/other readable; use mode 0600.",
        call. = FALSE
      )
    }
  }
  raw_key <- trimws(paste(readLines(path, warn = FALSE), collapse = ""))
  key <- gsub("^[[:space:]`'\"]+|[[:space:]`'\"]+$", "", raw_key)
  rm(raw_key)
  if (length(key) != 1L || !nzchar(key) ||
      !grepl("^[[:alnum:]]+$", key) || nchar(key) != 40L) {
    stop("Protected Census API key has an unexpected format.", call. = FALSE)
  }
  key
}

acs <- read_src(PATH_ACS_FULL)
tiger_path <- p01_path("data", "interim", "00-2_tiger2020_tracts_audit.rds")
if (!file.exists(tiger_path)) {
  stop("Explicit 2020 TIGER tract audit is missing: ", tiger_path)
}
tiger_2020 <- readRDS(tiger_path)

stopifnot(
  is.data.frame(acs),
  nrow(acs) == 1437L,
  !anyDuplicated(acs$GEOID),
  inherits(tiger_2020, "sf"),
  nrow(tiger_2020) == 1436L,
  !anyDuplicated(tiger_2020$GEOID)
)

acs_only <- setdiff(as.character(acs$GEOID), as.character(tiger_2020$GEOID))
tiger_only <- setdiff(as.character(tiger_2020$GEOID), as.character(acs$GEOID))
stopifnot(
  length(acs_only) == 1L,
  length(tiger_only) == 0L,
  grepl("990000$", acs_only),
  acs$total_popE[match(acs_only, acs$GEOID)] == 0
)

# Fix the spatial universe before deriving any rate: the ACS-only 9900.00
# zero-population water tract is intentionally excluded.
acs <- acs[match(tiger_2020$GEOID, acs$GEOID), , drop = FALSE]
stopifnot(nrow(acs) == 1436L, identical(as.character(acs$GEOID), as.character(tiger_2020$GEOID)))

# The full extract abbreviates three concepts in ways that are insufficient for
# the intended definitions: its B08303 "60plus" field is only 60--89 minutes;
# its female-labor numerator stops at age 44; and its B25070 total includes
# "not computed" households. Fetch the missing published cells and verify all
# overlapping E/M values against the frozen extract before deriving rates.
census_key <- read_protected_census_key(PATH_CENSUS_KEY)
suppressMessages(
  tidycensus::census_api_key(census_key, install = FALSE, overwrite = TRUE)
)
rm(census_key)

female_labor_codes <- c(
  "090", "097", "104", "111", "118", "125", "132",
  "139", "146", "153", "160", "165", "170"
)
female_labor_names <- c(
  "female_labor_16_19", "female_labor_20_21", "female_labor_22_24",
  "female_labor_25_29", "female_labor_30_34", "female_labor_35_44",
  "female_labor_45_54", "female_labor_55_59", "female_labor_60_61",
  "female_labor_62_64", "female_labor_65_69", "female_labor_70_74",
  "female_labor_75plus"
)
rent_category_names <- c(
  "rent_less10", "rent_10_14", "rent_15_19", "rent_20_24",
  "rent_25_29", "rent_30_34", "rent_35_39", "rent_40_49",
  "rent_50plus"
)

supplement_variables <- c(
  commute_total_api = "B08303_001",
  commute_60_89 = "B08303_012",
  commute_90plus = "B08303_013",
  female_16plus_total_api = "B23001_088",
  stats::setNames(paste0("B23001_", female_labor_codes), female_labor_names),
  rent_total_api = "B25070_001",
  stats::setNames(paste0("B25070_", sprintf("%03d", 2:10)),
                  rent_category_names),
  rent_not_computed = "B25070_011"
)

acs_supplement_raw <- tryCatch(
  suppressMessages(
    tidycensus::get_acs(
      geography = "tract",
      variables = supplement_variables,
      state = "AL",
      year = 2023,
      survey = "acs5",
      output = "wide",
      geometry = FALSE,
      moe_level = 90,
      cache_table = FALSE,
      show_call = FALSE
    )
  ),
  error = function(e) {
    stop(
      "ACS supplement extraction failed; protected response omitted.",
      call. = FALSE
    )
  }
)
if (nrow(acs_supplement_raw) != 1437L ||
    dplyr::n_distinct(acs_supplement_raw$GEOID) != 1437L) {
  stop("ACS supplement did not return the expected 1,437 tracts.", call. = FALSE)
}
acs_supplement <- acs_supplement_raw[
  match(acs$GEOID, acs_supplement_raw$GEOID), , drop = FALSE
]
if (anyNA(acs_supplement$GEOID) ||
    !identical(as.character(acs_supplement$GEOID), as.character(acs$GEOID))) {
  stop("ACS supplement does not match the canonical tract universe.", call. = FALSE)
}

overlap_pairs <- list(
  c("commute_total_api", "travel_total"),
  c("commute_60_89", "travel_60plus_min"),
  c("female_16plus_total_api", "female_16plus_total"),
  c("female_labor_16_19", "female_16_19_labor"),
  c("female_labor_20_21", "female_20_21_labor"),
  c("female_labor_22_24", "female_22_24_labor"),
  c("female_labor_25_29", "female_25_29_labor"),
  c("female_labor_30_34", "female_30_34_labor"),
  c("female_labor_35_44", "female_35_44_labor"),
  c("rent_total_api", "rent_total"),
  c("rent_30_34", "rent_30_34_percent"),
  c("rent_35_39", "rent_35_39_percent"),
  c("rent_40_49", "rent_40_49_percent"),
  c("rent_50plus", "rent_50plus_percent")
)
for (pair in overlap_pairs) {
  for (suffix in c("E", "M")) {
    fresh <- acs_supplement[[paste0(pair[[1L]], suffix)]]
    frozen <- acs[[paste0(pair[[2L]], suffix)]]
    if (anyNA(fresh) || anyNA(frozen) ||
        max(abs(as.numeric(fresh) - as.numeric(frozen))) != 0) {
      stop(
        "Fresh ACS supplement does not reconcile with frozen E/M cells.",
        call. = FALSE
      )
    }
  }
}

female_labor_e_cols <- paste0(female_labor_names, "E")
female_labor_m_cols <- paste0(female_labor_names, "M")
rent_computed_e_cols <- paste0(rent_category_names, "E")
rent_computed_m_cols <- paste0(rent_category_names, "M")
rent_burden_names <- rent_category_names[6:9]
rent_burden_e_cols <- paste0(rent_burden_names, "E")
rent_burden_m_cols <- paste0(rent_burden_names, "M")

female_labor_e <- rowSums(
  acs_supplement[, female_labor_e_cols, drop = FALSE]
)
female_labor_m <- do.call(
  moe_sum_rss,
  unname(acs_supplement[, female_labor_m_cols, drop = FALSE])
)
commute_60plus_e <- acs_supplement$commute_60_89E +
  acs_supplement$commute_90plusE
commute_60plus_m <- moe_sum_rss(
  acs_supplement$commute_60_89M,
  acs_supplement$commute_90plusM
)
rent_computed_e <- rowSums(
  acs_supplement[, rent_computed_e_cols, drop = FALSE]
)
rent_computed_m <- do.call(
  moe_sum_rss,
  unname(acs_supplement[, rent_computed_m_cols, drop = FALSE])
)
rent_burden_e <- rowSums(
  acs_supplement[, rent_burden_e_cols, drop = FALSE]
)
rent_burden_m <- do.call(
  moe_sum_rss,
  unname(acs_supplement[, rent_burden_m_cols, drop = FALSE])
)
if (any(
  rent_computed_e + acs_supplement$rent_not_computedE !=
    acs_supplement$rent_total_apiE
)) {
  stop(
    "B25070 computed and not-computed categories do not sum to total.",
    call. = FALSE
  )
}
saveRDS(
  acs_supplement_raw,
  p01_path("data", "interim", "01_covariate_acs_supplement.rds")
)

derived <- list(
  poverty_rate = subset_ratio(
    acs$below_povertyE, acs$total_for_povertyE,
    acs$below_povertyM, acs$total_for_povertyM
  ),
  snap_rate = subset_ratio(
    acs$receive_snapE, acs$total_for_snapE,
    acs$receive_snapM, acs$total_for_snapM
  ),
  children_assistance_rate = subset_ratio(
    acs$children_with_assistanceE, acs$total_children_for_assistanceE,
    acs$children_with_assistanceM, acs$total_children_for_assistanceM
  ),
  unemployment_rate = subset_ratio(
    acs$unemployedE, acs$labor_force_civilianE,
    acs$unemployedM, acs$labor_force_civilianM
  ),
  female_lfp_rate = subset_ratio(
    female_labor_e, acs_supplement$female_16plus_total_apiE,
    female_labor_m, acs_supplement$female_16plus_total_apiM
  ),
  minority_rate = NULL,
  hispanic_rate = subset_ratio(
    acs$total_hispanic_latinoE, acs$total_popE,
    acs$total_hispanic_latinoM, acs$total_popM
  ),
  median_hh_income = list(
    estimate = as.numeric(acs$median_hh_incomeE),
    moe = as.numeric(acs$median_hh_incomeM),
    plus_fallback = rep(FALSE, nrow(acs))
  ),
  no_vehicle_rate = subset_ratio(
    acs$hh_no_vehicleE, acs$hh_total_vehiclesE,
    acs$hh_no_vehicleM, acs$hh_total_vehiclesM
  ),
  commute_60plus_rate = subset_ratio(
    commute_60plus_e, acs_supplement$commute_total_apiE,
    commute_60plus_m, acs_supplement$commute_total_apiM
  ),
  no_internet_rate = subset_ratio(
    acs$no_internetE, acs$internet_total_hhE,
    acs$no_internetM, acs$internet_total_hhM
  ),
  rent_burden_30plus_rate = subset_ratio(
    rent_burden_e, rent_computed_e,
    rent_burden_m, rent_computed_m
  )
)

# Minority is the complement of the White-alone share. The estimate and MOE
# therefore come from one Census subset-ratio calculation, avoiding an
# independence assumption between total population and its White subset.
white_share <- subset_ratio(
  acs$race_white_aloneE, acs$total_popE,
  acs$race_white_aloneM, acs$total_popM
)
derived$minority_rate <- list(
  estimate = 1 - white_share$estimate,
  moe = white_share$moe,
  plus_fallback = white_share$plus_fallback
)

variable_names <- names(derived)
rate_variables <- setdiff(variable_names, "median_hh_income")

covariates <- tibble::tibble(
  GEOID = as.character(acs$GEOID),
  county_fips = substr(.data$GEOID, 1L, 5L),
  tract_fips = substr(.data$GEOID, 6L, 11L),
  total_popE = as.numeric(acs$total_popE),
  total_popM = as.numeric(acs$total_popM)
)

fallback_counts <- integer(length(variable_names))
names(fallback_counts) <- variable_names
for (variable in variable_names) {
  estimate <- derived[[variable]]$estimate
  moe <- derived[[variable]]$moe
  cv <- cv_from_em(estimate, moe)
  covariates[[paste0(variable, "E")]] <- estimate
  covariates[[paste0(variable, "M")]] <- moe
  covariates[[paste0(variable, "_cv")]] <- cv
  covariates[[paste0(variable, "_high_cv")]] <- dplyr::if_else(
    is.na(cv), NA, cv > 0.40
  )
  fallback_counts[[variable]] <- sum(derived[[variable]]$plus_fallback)
}

# Explicit full-resolution 2020 UAC20 geometry. In tigris 2.2.1,
# criteria='2020' is required; cb=TRUE incorrectly targets a ua10 URL. Freeze
# the retrieved layer inside the codebase so a clean rerun is not dependent on
# an opaque user-level tigris cache.
urban_source_path <- p01_path("data", "interim", "01_urban_areas_2020.rds")
if (file.exists(urban_source_path)) {
  urban_2020 <- readRDS(urban_source_path)
} else {
  options(tigris_use_cache = TRUE, timeout = 600)
  urban_2020 <- tigris::urban_areas(
    cb = FALSE, year = 2020, criteria = "2020",
    class = "sf", progress_bar = FALSE
  )
  saveRDS(urban_2020, urban_source_path)
}
if (!inherits(urban_2020, "sf") || nrow(urban_2020) != 2645L ||
    !"GEOID20" %in% names(urban_2020)) {
  stop("Frozen 2020 UAC20 source failed its vintage/schema gate.", call. = FALSE)
}

# Urban-overlap share is an AREA computation, so it is done in EPSG:5070 (CONUS
# Albers equal-area) where square meters are meaningful, not in the local
# projection. Tracts and the 2020 urban-area polygons are intersected here; the
# per-tract urbanized fraction is later clamped to [0,1] and thresholded at 0.50
# to label a tract Urban vs Rural.
tracts_equal_area <- tiger_2020 |>
  dplyr::select("GEOID", "ALAND", "AWATER") |>
  sf::st_make_valid() |>
  sf::st_transform(5070)
tracts_output <- tiger_2020 |>
  dplyr::select("GEOID") |>
  sf::st_make_valid() |>
  sf::st_transform(26930)
urban_equal_area <- urban_2020 |>
  sf::st_make_valid() |>
  sf::st_transform(5070)
urban_alabama <- sf::st_filter(
  urban_equal_area,
  tracts_equal_area,
  .predicate = sf::st_intersects
)

tract_area_km2 <- as.numeric(sf::st_area(tracts_equal_area)) / 1e6
tract_land_area_km2 <- as.numeric(tracts_equal_area$ALAND) / 1e6
tract_water_area_km2 <- as.numeric(tracts_equal_area$AWATER) / 1e6
urban_intersections <- suppressWarnings(sf::st_intersection(
  tracts_equal_area |> dplyr::select("GEOID"),
  urban_alabama |> dplyr::select("GEOID20")
))
urban_intersections$overlap_km2 <-
  as.numeric(sf::st_area(urban_intersections)) / 1e6
urban_area_by_tract <- urban_intersections |>
  sf::st_drop_geometry() |>
  dplyr::group_by(.data$GEOID) |>
  dplyr::summarise(urban_area_km2 = sum(.data$overlap_km2), .groups = "drop")
urban_area_km2 <- urban_area_by_tract$urban_area_km2[
  match(tracts_equal_area$GEOID, urban_area_by_tract$GEOID)
]
urban_area_km2[is.na(urban_area_km2)] <- 0
raw_urban_overlap_share <- urban_area_km2 / tract_area_km2
if (max(raw_urban_overlap_share) > 1 + 1e-10) {
  stop("Urban overlap exceeds tract area beyond numerical tolerance.",
       call. = FALSE)
}
urban_overlap_share <- pmin(1, pmax(0, raw_urban_overlap_share))

urban_overlap_cutoff <- 0.50
covariates <- covariates |>
  dplyr::mutate(
    tract_area_km2 = tract_area_km2,
    tract_land_area_km2 = tract_land_area_km2,
    tract_water_area_km2 = tract_water_area_km2,
    log_tract_area = log(.data$tract_area_km2),
    log_tract_area_km2 = .data$log_tract_area,
    population_density_km2 = dplyr::if_else(
      .data$tract_land_area_km2 > 0,
      .data$total_popE / .data$tract_land_area_km2,
      NA_real_
    ),
    urban_area_km2 = urban_area_km2,
    urban_overlap_share = urban_overlap_share,
    urban_overlap_cutoff = urban_overlap_cutoff,
    is_urban_overlap50 = .data$urban_overlap_share >= .data$urban_overlap_cutoff,
    urban_rural = factor(
      dplyr::if_else(.data$is_urban_overlap50, "Urban", "Rural"),
      levels = c("Urban", "Rural")
    ),
    is_urban_density386 = .data$population_density_km2 >= 386,
    urban_rural_density386 = factor(
      dplyr::if_else(.data$is_urban_density386, "Urban", "Rural"),
      levels = c("Urban", "Rural")
    )
  )

covariates_sf <- sf::st_sf(
  covariates,
  geometry = sf::st_geometry(tracts_output)
)

dictionary <- tibble::tribble(
  ~variable, ~label, ~measure_type, ~source_table, ~numerator_source, ~denominator_source, ~moe_method, ~unit,
  "poverty_rate", "Population below poverty", "subset rate", "B17001", "below_poverty", "total_for_poverty", "Census subset-ratio", "proportion",
  "snap_rate", "Households receiving SNAP", "subset rate", "B22003", "receive_snap", "total_for_snap", "Census subset-ratio", "proportion",
  "children_assistance_rate", "Children in households receiving public assistance", "subset rate", "B09010", "children_with_assistance", "total_children_for_assistance", "Census subset-ratio", "proportion",
  "unemployment_rate", "Civilian labor force unemployed", "subset rate", "B23025", "unemployed", "labor_force_civilian", "Census subset-ratio", "proportion",
  "female_lfp_rate", "Female labor-force participation, age 16+", "derived subset rate", "B23001", paste0("B23001_", paste(female_labor_codes, collapse = "+")), "B23001_088", "Thirteen age-specific numerator MOEs RSS, then Census subset-ratio", "proportion",
  "minority_rate", "Population not White alone", "complement rate", "B02001", "1 - race_white_alone share", "total_pop", "Complement of Census White subset-ratio", "proportion",
  "hispanic_rate", "Hispanic or Latino population", "subset rate", "B03002", "total_hispanic_latino", "total_pop", "Census subset-ratio", "proportion",
  "median_hh_income", "Median household income", "continuous estimate", "B19013", "median_hh_income", NA_character_, "Published ACS MOE", "USD",
  "no_vehicle_rate", "Households with no vehicle", "subset rate", "B08201", "hh_no_vehicle", "hh_total_vehicles", "Census subset-ratio", "proportion",
  "commute_60plus_rate", "Workers commuting at least 60 minutes", "derived subset rate", "B08303", "B08303_012+B08303_013", "B08303_001", "Two numerator MOEs RSS, then Census subset-ratio", "proportion",
  "no_internet_rate", "Households without internet access", "subset rate", "B28002", "no_internet", "internet_total_hh", "Census subset-ratio", "proportion",
  "rent_burden_30plus_rate", "Renter households paying at least 30% of computed income", "derived subset rate", "B25070", "B25070_007+B25070_008+B25070_009+B25070_010", "B25070_002 through B25070_010", "Numerator and computed-denominator MOEs RSS, then Census subset-ratio", "proportion"
) |>
  dplyr::mutate(
    estimate_column = paste0(.data$variable, "E"),
    moe_column = paste0(.data$variable, "M"),
    cv_column = paste0(.data$variable, "_cv"),
    high_cv_column = paste0(.data$variable, "_high_cv"),
    high_cv_cutoff = 0.40,
    ratio_moe_plus_fallback_n = unname(fallback_counts[.data$variable]),
    note = dplyr::case_when(
      .data$variable == "female_lfp_rate" ~ "All thirteen female age-16+ labor-force cells are summed; six overlap the frozen extract and seven are fresh API cells.",
      .data$variable == "minority_rate" ~ "MOE equals the White-share MOE because this is its exact complement.",
      .data$variable == "commute_60plus_rate" ~ "Includes both 60–89 minutes and 90+ minutes; the frozen field labeled 60plus contains only B08303_012.",
      .data$variable == "rent_burden_30plus_rate" ~ "The denominator excludes B25070_011 not-computed households and sums B25070_002:010.",
      TRUE ~ "Derived from raw ACS E/M columns; legacy derived rate and aggregate-MOE columns are not reused."
    )
  )

quality <- dplyr::bind_rows(lapply(variable_names, function(variable) {
  estimate <- covariates_sf[[paste0(variable, "E")]]
  moe <- covariates_sf[[paste0(variable, "M")]]
  cv <- covariates_sf[[paste0(variable, "_cv")]]
  high_cv <- covariates_sf[[paste0(variable, "_high_cv")]]
  is_rate <- variable %in% rate_variables
  tibble::tibble(
    variable = variable,
    n_tracts = length(estimate),
    n_estimate_nonmissing = sum(!is.na(estimate)),
    n_estimate_missing = sum(is.na(estimate)),
    estimate_min = min(estimate, na.rm = TRUE),
    estimate_median = stats::median(estimate, na.rm = TRUE),
    estimate_max = max(estimate, na.rm = TRUE),
    n_out_of_range = if (is_rate) sum(estimate < 0 | estimate > 1, na.rm = TRUE) else sum(estimate < 0, na.rm = TRUE),
    n_moe_nonmissing = sum(!is.na(moe)),
    moe_min = min(moe, na.rm = TRUE),
    moe_median = stats::median(moe, na.rm = TRUE),
    moe_max = max(moe, na.rm = TRUE),
    n_cv_nonmissing = sum(!is.na(cv)),
    n_high_cv = sum(high_cv, na.rm = TRUE),
    pct_high_cv_among_cv = 100 * mean(high_cv, na.rm = TRUE),
    ratio_moe_plus_fallback_n = fallback_counts[[variable]]
  )
}))

estimate_columns <- paste0(variable_names, "E")
correlation_data <- sf::st_drop_geometry(covariates_sf)[estimate_columns]
pearson <- stats::cor(correlation_data, use = "pairwise.complete.obs", method = "pearson")
spearman <- stats::cor(correlation_data, use = "pairwise.complete.obs", method = "spearman")
upper <- upper.tri(pearson)
high_correlation_pairs <- tibble::tibble(
  variable_1 = rownames(pearson)[row(pearson)[upper]],
  variable_2 = colnames(pearson)[col(pearson)[upper]],
  pearson_r = pearson[upper],
  spearman_rho = spearman[upper]
) |>
  dplyr::filter(abs(.data$pearson_r) >= 0.70 | abs(.data$spearman_rho) >= 0.70) |>
  dplyr::arrange(dplyr::desc(pmax(abs(.data$pearson_r), abs(.data$spearman_rho))))

correlation_output <- list(
  variables = variable_names,
  pearson = pearson,
  spearman = spearman,
  high_correlation_threshold = 0.70,
  high_correlation_pairs = high_correlation_pairs
)

# Final gate. Beyond the universe/CRS/geometry invariants, it enforces that
# every RATE stays within [0,1] (no proportion escaped its bounds), that MOEs
# are finite and non-negative, that exactly one tract has zero land area (hence
# NA density), and that the frozen urban/high-CV counts are unchanged. Any drift
# aborts before the covariate layer is written.
stopifnot(
  nrow(covariates_sf) == 1436L,
  !anyDuplicated(covariates_sf$GEOID),
  setequal(covariates_sf$GEOID, tiger_2020$GEOID),
  sf::st_crs(covariates_sf)$epsg == 26930L,
  all(sf::st_is_valid(covariates_sf)),
  !any(sf::st_is_empty(covariates_sf)),
  all(vapply(rate_variables, function(variable) {
    value <- covariates_sf[[paste0(variable, "E")]]
    all(is.na(value) | (value >= 0 & value <= 1))
  }, logical(1))),
  all(covariates_sf$median_hh_incomeE >= 0, na.rm = TRUE),
  all(vapply(variable_names, function(variable) {
    moe <- covariates_sf[[paste0(variable, "M")]]
    all(is.na(moe) | (is.finite(moe) & moe >= 0))
  }, logical(1))),
  all(covariates_sf$tract_area_km2 > 0),
  sum(covariates_sf$tract_land_area_km2 == 0) == 1L,
  sum(is.na(covariates_sf$population_density_km2)) == 1L,
  all(covariates_sf$urban_overlap_share >= 0 & covariates_sf$urban_overlap_share <= 1),
  sum(covariates_sf$is_urban_overlap50) == 611L,
  sum(covariates_sf$is_urban_density386, na.rm = TRUE) == 496L,
  sum(is.na(covariates_sf$is_urban_density386)) == 1L,
  sum(covariates_sf$female_lfp_rate_high_cv, na.rm = TRUE) == 6L,
  sum(covariates_sf$commute_60plus_rate_high_cv, na.rm = TRUE) == 932L,
  sum(covariates_sf$rent_burden_30plus_rate_high_cv, na.rm = TRUE) == 419L,
  all(quality$n_out_of_range == 0L),
  nrow(dictionary) == 12L
)

analytic_path <- p01_path("data", "analytic", "01_covariates_tracts.rds")
dictionary_path <- p01_path("outputs", "tables", "01_covariate_dictionary.csv")
quality_path <- p01_path("outputs", "tables", "01_covariate_quality.csv")
correlation_path <- p01_path("data", "interim", "01_covariate_correlations.rds")
source_metadata_path <- p01_path(
  "provenance", "01_covariate_sources.csv"
)

saveRDS(covariates_sf, analytic_path)
readr::write_csv(dictionary, dictionary_path, na = "")
readr::write_csv(quality, quality_path, na = "")
saveRDS(correlation_output, correlation_path)

source_metadata <- tibble::tibble(
  source = c(
    "Tier A ACS full extract",
    "2023 ACS5 API supplement",
    "2020 Census TIGER/Line UAC20",
    "Explicit 2020 cartographic tracts"
  ),
  source_url = c(
    NA_character_,
    "https://api.census.gov/data/2023/acs/acs5",
    paste0(
      "https://www2.census.gov/geo/tiger/TIGER2020/UAC20/",
      "tl_2020_us_uac20.zip"
    ),
    "https://www2.census.gov/geo/tiger/GENZ2020/shp/cb_2020_01_tract_500k.zip"
  ),
  vintage = c("2023 ACS5", "2023 ACS5", "2020 UAC20", "2020 TIGER"),
  local_path = c(
    PATH_ACS_FULL,
    p01_path("data", "interim", "01_covariate_acs_supplement.rds"),
    urban_source_path,
    tiger_path
  ),
  local_md5 = unname(tools::md5sum(c(
    PATH_ACS_FULL,
    p01_path("data", "interim", "01_covariate_acs_supplement.rds"),
    urban_source_path,
    tiger_path
  ))),
  upstream_sha256 = c(
    NA_character_,
    NA_character_,
    "dbd0e57862580d32c1e76139edb4a641333f8a7c8a983c4e58ab4d5ada72a35b",
    NA_character_
  ),
  method = c(
    "Frozen raw E/M reuse",
    "Key-authenticated API; key removed before any write",
    "tigris 2.2.1, cb=FALSE, year=2020, criteria=2020; frozen RDS",
    "Step 0.2 audited explicit-vintage geometry"
  ),
  note = c(
    "Primary source for variables already present.",
    paste(
      "Adds complete female age-16+ labor force, B08303 90+ minutes,",
      "and B25070 computed-rent categories; overlapping E/M cells reconcile exactly."
    ),
    "National full-resolution archive; HTTP Last-Modified 2024-05-14; 2,645 features.",
    "Provides GEOID, ALAND/AWATER, and canonical polygon geometry."
  )
)
readr::write_csv(source_metadata, source_metadata_path, na = "")

message(
  "Step 1.3 complete: 12 ACS covariates for 1,436 explicit 2020 tracts; ",
  "ACS-only 9900.00 zero-population tract excluded; urban overlap cutoff=0.50."
)
