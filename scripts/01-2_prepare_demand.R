# P01 Step 1.2 — Construct the 2020-tract under-five demand table and repair D8.
#
# WHAT: Pulls under-5 counts from ACS 2019-2023 (B01001_003 male + B01001_027
#       female), places them on the explicit 2020 TIGER cartographic tracts,
#       and derives the correct tract-level margin of error, CV, and high-CV
#       flag, plus area and density fields.
# WHY:  Under-5 children are the demand denominator of every accessibility
#       measure in the paper. Getting the uncertainty right (D8 fix) is what
#       makes the later high-CV robustness check meaningful rather than cosmetic.
# INPUTS / OUTPUTS: ACS5 API (tidycensus) + 2020 TIGER tracts + Tier A ACS
#       households + legacy demand (comparison only) ->
#       data/analytic/01_demand_tracts.rds (+ MOE-fix and universe-
#       reconciliation CSVs).
# KEY:  D8 fix = combine the two sex-specific 90% MOEs by root-sum-of-squares
#       (moe_sum_rss), replacing the legacy single broadcast scalar; the result
#       varies across tracts. Totals reconcile exactly to the legacy estimate
#       (294,417 children). Exactly one ACS-only "9900" zero-population water
#       tract is excluded so the universe is precisely 1,436 tracts. Zero-demand
#       count is 27 (this fresh audit corrects the plan/TWP value of 23), and
#       CV is NA exactly at those zero-demand tracts.
#
# Run from the codebase-P01 root:
#   Rscript scripts/01-2_prepare_demand.R
#
# The protected Census key is read only into this R process, registered with
# tidycensus using install = FALSE, and never printed or serialized.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c("dplyr", "readr", "sf", "tibble", "tidycensus", "tigris")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Missing required packages: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_moe.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_moe.R"))

set.seed(20260715)
ACS_YEAR <- 2023L
TIGER_YEAR <- 2020L
CV_THRESHOLD <- 0.40
TARGET_CRS <- 26930L
EXPECTED_TRACTS <- 1436L
EXPECTED_TOTAL_UNDER5 <- 294417
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_MOE_DISTINCT <- 1246L
EXPECTED_HIGH_CV <- 605L

# Read the Census API key defensively. It refuses to proceed if the key file is
# group/other-readable (must be mode 0600), and it never echoes the token into
# an error message. The key lives only in this process's memory (see below).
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
  # The local markdown file wraps the token as inline code. Strip only wrappers
  # and whitespace; never include the token in an error or diagnostic message.
  key <- gsub("^[[:space:]`'\"]+|[[:space:]`'\"]+$", "", raw_key)
  rm(raw_key)
  if (length(key) != 1L || !nzchar(key) ||
      !grepl("^[[:alnum:]]+$", key) || nchar(key) != 40L) {
    stop("Protected Census API key has an unexpected format.", call. = FALSE)
  }
  key
}

# install = FALSE keeps the key in-session only (never written to .Renviron);
# rm() drops it from memory immediately after registration. No artifact carries it.
census_key <- read_protected_census_key(PATH_CENSUS_KEY)
suppressMessages(
  tidycensus::census_api_key(census_key, install = FALSE, overwrite = TRUE)
)
rm(census_key)

# B01001_003 and B01001_027 are the validated male/female under-five counts.
# B09001_001 is an under-18 universe and is intentionally not used.
acs_raw <- tryCatch(
  suppressMessages(
    tidycensus::get_acs(
      geography = "tract",
      variables = c(
        total_pop = "B01001_001",
        under5_male = "B01001_003",
        under5_female = "B01001_027"
      ),
      state = "AL",
      year = ACS_YEAR,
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
      "ACS API extraction failed; the protected response is intentionally omitted.",
      call. = FALSE
    )
  }
)

required_acs_columns <- c(
  "GEOID", "NAME", "total_popE", "total_popM",
  "under5_maleE", "under5_maleM", "under5_femaleE", "under5_femaleM"
)
if (!all(required_acs_columns %in% names(acs_raw))) {
  stop("ACS response is missing required B01001 columns.", call. = FALSE)
}

acs_demand <- acs_raw |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    acs_name = .data$NAME,
    total_popE = as.numeric(.data$total_popE),
    total_popM = as.numeric(.data$total_popM),
    under5_maleE = as.numeric(.data$under5_maleE),
    under5_maleM = as.numeric(.data$under5_maleM),
    under5_femaleE = as.numeric(.data$under5_femaleE),
    under5_femaleM = as.numeric(.data$under5_femaleM),
    # Under-5 = male + female counts; the combined 90% MOE is the RSS of the two
    # component MOEs (the Census-recommended rule for a sum of estimates). This
    # is the actual D8 repair: a real tract-specific MOE, not a broadcast scalar.
    total_under5E = .data$under5_maleE + .data$under5_femaleE,
    total_under5M = moe_sum_rss(.data$under5_maleM, .data$under5_femaleM)
  )

if (nrow(acs_demand) != dplyr::n_distinct(acs_demand$GEOID) ||
    anyNA(acs_demand$GEOID)) {
  stop("ACS tract GEOID is not a complete unique key.", call. = FALSE)
}

options(tigris_use_cache = FALSE)
tiger_2020 <- tryCatch(
  suppressMessages(
    tigris::tracts(
      state = "AL",
      cb = TRUE,
      year = TIGER_YEAR,
      class = "sf",
      progress_bar = FALSE
    )
  ),
  error = function(e) {
    stop("Explicit 2020 TIGER tract retrieval failed.", call. = FALSE)
  }
)
tiger_2020$GEOID <- as.character(tiger_2020$GEOID)

if (nrow(tiger_2020) != EXPECTED_TRACTS ||
    dplyr::n_distinct(tiger_2020$GEOID) != EXPECTED_TRACTS ||
    any(!grepl("^01[0-9]{9}$", tiger_2020$GEOID))) {
  stop("Explicit 2020 TIGER universe is not 1,436 unique Alabama tracts.", call. = FALSE)
}

# Cross-check the fresh TIGER set against the independently frozen Step 0.2 set.
tiger_audit_path <- p01_path("data", "interim", "00-2_tiger2020_tracts_audit.rds")
if (!file.exists(tiger_audit_path)) {
  stop("Step 0.2 explicit 2020 TIGER audit input is missing.", call. = FALSE)
}
tiger_audit <- readRDS(tiger_audit_path)
if (!inherits(tiger_audit, "sf") ||
    !setequal(as.character(tiger_audit$GEOID), tiger_2020$GEOID)) {
  stop("Fresh and Step 0.2 explicit 2020 TIGER GEOID sets differ.", call. = FALSE)
}
rm(tiger_audit)

# Reconcile the ACS tabular universe against the cartographic tract universe.
# ACS returns one extra tract that TIGER's cartographic boundary omits: the
# "9900"-suffixed zero-population water tract. The gate below insists the only
# discrepancy is exactly that single zero-population, zero-under-5 record, so it
# can be dropped without touching any populated tract.
acs_only <- dplyr::anti_join(
  acs_demand,
  sf::st_drop_geometry(tiger_2020)["GEOID"],
  by = "GEOID"
)
tiger_only <- dplyr::anti_join(
  sf::st_drop_geometry(tiger_2020)["GEOID"],
  acs_demand,
  by = "GEOID"
)

if (nrow(acs_only) != 1L || nrow(tiger_only) != 0L ||
    acs_only$total_popE[[1]] != 0 || acs_only$total_under5E[[1]] != 0) {
  stop(
    "ACS/TIGER reconciliation did not isolate one zero-population ACS-only tract.",
    call. = FALSE
  )
}

# Keep raw household counts from the Tier A ACS extract; none of the known D8
# aggregate-MOE defects affect these directly extracted B11001 fields.
acs_full <- read_src(PATH_ACS_FULL)
households <- acs_full |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    total_hhE = as.numeric(.data$total_hhE),
    total_hhM = as.numeric(.data$total_hhM)
  )
if (nrow(households) != dplyr::n_distinct(households$GEOID)) {
  stop("Tier A ACS household GEOID is not unique.", call. = FALSE)
}

legacy_demand <- read_src(PATH_PAPER1_DEMAND)
if (!inherits(legacy_demand, "sf")) {
  stop("Legacy demand comparison asset is not an sf object.", call. = FALSE)
}
legacy_tab <- legacy_demand |>
  sf::st_drop_geometry() |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    legacy_total_under5E = as.numeric(.data$total_under5E),
    legacy_total_under5M = as.numeric(.data$total_under5M)
  )

fresh_vs_legacy <- acs_demand |>
  dplyr::semi_join(sf::st_drop_geometry(tiger_2020)["GEOID"], by = "GEOID") |>
  dplyr::left_join(legacy_tab, by = "GEOID")
if (anyNA(fresh_vs_legacy$legacy_total_under5E) ||
    max(abs(
      fresh_vs_legacy$total_under5E - fresh_vs_legacy$legacy_total_under5E
    )) != 0) {
  stop("Fresh and legacy under-five estimates do not match exactly.", call. = FALSE)
}

demand_tracts <- tiger_2020 |>
  dplyr::transmute(
    GEOID = as.character(.data$GEOID),
    tract_name = .data$NAMELSAD,
    county_fips = paste0(.data$STATEFP, .data$COUNTYFP),
    county_name = .data$NAMELSADCO,
    geometry = .data$geometry
  ) |>
  dplyr::left_join(acs_demand, by = "GEOID") |>
  dplyr::left_join(households, by = "GEOID") |>
  dplyr::mutate(
    # CV = standard error / estimate, with SE = MOE / 1.645 (90% ACS MOEs).
    # By construction CV is NA exactly where demand is zero (no denominator), so
    # is_zero_demand and the high-CV flag stay cleanly separated concepts.
    cv_under5 = moe_cv(.data$total_under5E, .data$total_under5M),
    high_cv_flag = flag_high_cv(.data$cv_under5, threshold = CV_THRESHOLD),
    is_zero_demand = .data$total_under5E == 0
  ) |>
  sf::st_transform(TARGET_CRS) |>
  dplyr::mutate(
    area_sqm = as.numeric(sf::st_area(.data$geometry)),
    area_sqkm = .data$area_sqm / 1e6,
    pop_density = .data$total_popE / .data$area_sqkm,
    child_density = .data$total_under5E / .data$area_sqkm
  ) |>
  dplyr::select(
    GEOID, tract_name, county_fips, county_name,
    under5_maleE, under5_maleM,
    under5_femaleE, under5_femaleM,
    total_under5E, total_under5M,
    total_popE, total_popM, total_hhE, total_hhM,
    cv_under5, high_cv_flag, is_zero_demand,
    area_sqm, area_sqkm, pop_density, child_density, geometry
  ) |>
  dplyr::arrange(.data$GEOID)

fresh_tab <- sf::st_drop_geometry(demand_tracts)
fresh_moe_distinct <- dplyr::n_distinct(fresh_tab$total_under5M)
fresh_high_cv <- sum(fresh_tab$high_cv_flag, na.rm = TRUE)
fresh_high_cv_pct_all <- 100 * fresh_high_cv / nrow(fresh_tab)
fresh_high_cv_pct_nonzero <- 100 * mean(
  fresh_tab$high_cv_flag,
  na.rm = TRUE
)
moe_estimate_correlation <- stats::cor(
  fresh_tab$total_under5E,
  fresh_tab$total_under5M,
  use = "complete.obs"
)

# All-or-nothing validation gate. Every expected invariant -- 1,436 tracts, the
# 294,417 statewide total, 27 zero-demand tracts, tract-varying MOEs (>1,000
# distinct, so the D8 broadcast is provably gone), 605 high-CV tracts, and exact
# agreement with the legacy estimate -- must hold, or no output is written.
validation_checks <- c(
  inherits(demand_tracts, "sf"),
  nrow(demand_tracts) == EXPECTED_TRACTS,
  dplyr::n_distinct(demand_tracts$GEOID) == EXPECTED_TRACTS,
  all(grepl("^01[0-9]{9}$", demand_tracts$GEOID)),
  identical(sf::st_crs(demand_tracts)$epsg, TARGET_CRS),
  all(sf::st_is_valid(demand_tracts)),
  !anyNA(fresh_tab$total_under5E),
  !anyNA(fresh_tab$total_under5M),
  sum(fresh_tab$total_under5E) == EXPECTED_TOTAL_UNDER5,
  sum(fresh_tab$is_zero_demand) == EXPECTED_ZERO_DEMAND,
  sum(is.na(fresh_tab$cv_under5)) == EXPECTED_ZERO_DEMAND,
  sum(is.na(fresh_tab$high_cv_flag)) == EXPECTED_ZERO_DEMAND,
  all(fresh_tab$total_under5M > 0),
  fresh_moe_distinct == EXPECTED_MOE_DISTINCT,
  fresh_moe_distinct > 1000L,
  fresh_high_cv == EXPECTED_HIGH_CV,
  sum(fresh_tab$cv_under5 == CV_THRESHOLD, na.rm = TRUE) == 0L,
  moe_estimate_correlation > 0,
  nrow(acs_only) == 1L,
  nrow(tiger_only) == 0L,
  dplyr::n_distinct(fresh_vs_legacy$legacy_total_under5M) == 1L,
  max(abs(
    fresh_vs_legacy$total_under5E - fresh_vs_legacy$legacy_total_under5E
  )) == 0
)
if (!all(validation_checks)) {
  stop("Step 1.2 validation gate failed; outputs were not written.", call. = FALSE)
}

legacy_cv_comparable <- moe_cv(
  fresh_vs_legacy$legacy_total_under5E,
  fresh_vs_legacy$legacy_total_under5M
)
legacy_high_cv_comparable <- flag_high_cv(
  legacy_cv_comparable,
  threshold = CV_THRESHOLD
)

moe_fix <- tibble::tibble(
  metric = c(
    "spatial_tracts", "total_under5", "zero_demand_tracts",
    "under5_estimate_max_abs_difference", "moe_distinct",
    "moe_min", "moe_median", "moe_max", "cv_missing",
    "high_cv_count_at_0.40", "high_cv_percent_all_tracts",
    "moe_estimate_pearson_correlation"
  ),
  legacy_value = c(
    nrow(fresh_vs_legacy),
    sum(fresh_vs_legacy$legacy_total_under5E),
    sum(fresh_vs_legacy$legacy_total_under5E == 0),
    max(abs(
      fresh_vs_legacy$total_under5E - fresh_vs_legacy$legacy_total_under5E
    )),
    dplyr::n_distinct(fresh_vs_legacy$legacy_total_under5M),
    min(fresh_vs_legacy$legacy_total_under5M),
    stats::median(fresh_vs_legacy$legacy_total_under5M),
    max(fresh_vs_legacy$legacy_total_under5M),
    sum(is.na(legacy_cv_comparable)),
    sum(legacy_high_cv_comparable, na.rm = TRUE),
    100 * sum(legacy_high_cv_comparable, na.rm = TRUE) / nrow(fresh_vs_legacy),
    NA_real_
  ),
  fresh_value = c(
    nrow(fresh_tab), sum(fresh_tab$total_under5E),
    sum(fresh_tab$is_zero_demand), 0, fresh_moe_distinct,
    min(fresh_tab$total_under5M), stats::median(fresh_tab$total_under5M),
    max(fresh_tab$total_under5M), sum(is.na(fresh_tab$cv_under5)),
    fresh_high_cv, fresh_high_cv_pct_all, moe_estimate_correlation
  ),
  difference_fresh_minus_legacy = fresh_value - legacy_value,
  unit = c(
    "tracts", "children", "tracts", "children", "distinct values",
    "children (90% MOE)", "children (90% MOE)", "children (90% MOE)",
    "tracts", "tracts", "percent", "correlation"
  ),
  note = c(
    "Explicit 2020 TIGER cartographic universe.",
    "Fresh B01001 sex-specific estimates exactly preserve the legacy total.",
    "Fresh audit corrects the plan/TWP value of 23 to 27.",
    "Exact GEOID-level reconciliation.",
    "Legacy scalar broadcast is replaced by tract-level RSS.",
    "Legacy value is the same statewide scalar in every tract.",
    "Legacy value is the same statewide scalar in every tract.",
    "Legacy value is the same statewide scalar in every tract.",
    "CV is NA exactly when total_under5E is zero.",
    "Both columns use CV=(MOE/1.645)/estimate and threshold 0.40.",
    "Denominator is all 1,436 spatial tracts; nonzero-only percent is separate.",
    "Legacy correlation is undefined because its MOE is constant."
  )
)

universe_reconciliation <- tibble::tibble(
  source = c(
    "ACS 2023 ACS5 tabular",
    "TIGER 2020 cartographic",
    "ACS-only excluded water tract",
    "P01 final spatial demand"
  ),
  n_rows = c(nrow(acs_demand), nrow(tiger_2020), nrow(acs_only), nrow(fresh_tab)),
  n_unique_geoids = c(
    dplyr::n_distinct(acs_demand$GEOID),
    dplyr::n_distinct(tiger_2020$GEOID),
    dplyr::n_distinct(acs_only$GEOID),
    dplyr::n_distinct(fresh_tab$GEOID)
  ),
  total_population = c(
    sum(acs_demand$total_popE),
    NA_real_,
    acs_only$total_popE[[1]],
    sum(fresh_tab$total_popE)
  ),
  total_under5 = c(
    sum(acs_demand$total_under5E),
    NA_real_,
    acs_only$total_under5E[[1]],
    sum(fresh_tab$total_under5E)
  ),
  zero_under5_tracts = c(
    sum(acs_demand$total_under5E == 0),
    NA_real_,
    1,
    sum(fresh_tab$is_zero_demand)
  ),
  geoid_vintage = c("2020", "2020", "2020 ACS tabular only", "2020"),
  crs = c(NA_character_, "EPSG:4269 source", NA_character_, "EPSG:26930"),
  rule = c(
    "API extraction before spatial-universe filter.",
    "Canonical P01 base universe.",
    paste0(
      "Excluded because GEOID ", acs_only$GEOID[[1]],
      " is absent from cartographic TIGER and has zero total population."
    ),
    "All and only explicit 2020 cartographic tracts; zero-demand tracts retained."
  )
)

save_analytic(demand_tracts, "01_demand_tracts.rds")
readr::write_csv(
  moe_fix,
  p01_path("outputs", "tables", "01_demand_moe_fix.csv"),
  na = ""
)
readr::write_csv(
  universe_reconciliation,
  p01_path("outputs", "tables", "01_demand_universe_reconciliation.csv"),
  na = ""
)

message(
  "Step 1.2 complete: 1,436 tracts; total under-five 294,417; ",
  "27 zero-demand; ", fresh_moe_distinct, " distinct MOEs; ",
  fresh_high_cv, " high-CV tracts (",
  format(round(fresh_high_cv_pct_all, 4), nsmall = 4), "% of all tracts; ",
  format(round(fresh_high_cv_pct_nonzero, 4), nsmall = 4),
  "% of nonzero-demand tracts)."
)
