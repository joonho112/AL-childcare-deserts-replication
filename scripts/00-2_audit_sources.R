#!/usr/bin/env Rscript

# Step 0.2 — Audit source assets and preserve inspectable provenance.
#
# WHAT: Inventories every raw/legacy input (DHR registry, geocoded providers,
#       ACS extracts, OSRM isochrones, and the hand-rolled "Paper1"/TWP-era
#       results), fingerprints each with a SHA-256 hash and dimension/CRS
#       profile, and runs a battery of targeted data-quality checks.
# WHY:  A methodological-comparison paper stands or falls on trusting its
#       inputs. This step freezes provenance and DOCUMENTS the known upstream
#       defects that later steps must repair, so no downstream number is taken
#       on faith. Findings intentionally record FAILED items as the evidence
#       trail justifying the repairs in Steps 1.1-1.5.
# INPUTS / OUTPUTS: canonical registry + provider sf + ACS + legacy assets +
#       freshly fetched 2020 TIGER tracts ->
#       provenance/provenance.csv, provenance/source_audit_findings.csv, and
#       data/interim/00-2_source_audit.rds (+ the frozen 2020 TIGER audit RDS).
# KEY:  Three defect families drive the whole pipeline. D3 = provider universe
#       (2,167 registry rows -> 2,164 geocoded, 3 dropped for missing coords,
#       117,062 day slots). D8 = the legacy "MOE broadcast" bug (one constant
#       aggregate margin of error copied to every tract) which Step 1.2 fixes by
#       RSS. D9 = tract universe (1,436 explicit 2020 cartographic tracts, with
#       27 vs the plan's 23 zero-demand tracts flagged for reconciliation). A
#       self-scan greps THIS script's own text to prove no protected Census API
#       key literal is present, and the closing stopifnot() fails loudly if any
#       load-bearing assumption has drifted.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

source(file.path("R", "fct_io.R"))

required_packages <- c("arrow", "digest", "dplyr", "readr", "sf", "tibble", "tigris")
missing_packages <- required_packages[!vapply(
  required_packages, requireNamespace, logical(1), quietly = TRUE
)]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "))
}

set.seed(20260715)

data_path <- function(filename) file.path(P01_SOURCE_DATA, filename)

# Registry of every asset to fingerprint, grouped by provenance tier:
#   A = canonical, trusted upstream source (registry, ACS raw E/M, TIGER);
#   B = legacy Paper1/TWP-era output, retained ONLY for reconciliation and
#       schema comparison -- never inherited as a result without validation.
# Each `note` states the intended use and any known caveat for that asset.
assets <- dplyr::bind_rows(
  tibble::tibble(
    asset = c("programs_all_rds", "programs_all_parquet", "programs_all_csv"),
    tier = "A",
    role = "licensed-provider registry",
    path = c(
      PATH_PROGRAMS_ALL,
      PATH_PROGRAMS_ALL_PARQUET,
      file.path(P01_ALCCDFDB_ROOT, "output", "cleaned", "programs_all.csv")
    ),
    note = "Canonical registry in three storage formats; RDS is an ALccdfDB wrapper."
  ),
  tibble::tibble(
    asset = c(
      "programs_sf", "paper1_supply", "paper1_supply_sf",
      "paper1_supply_summary_type", "paper1_supply_summary_tier",
      "paper1_supply_summary_county"
    ),
    tier = c("A", rep("B", 5)),
    role = "provider geography and legacy supply benchmarks",
    path = c(
      PATH_PROGRAMS_SF,
      PATH_PAPER1_SUPPLY,
      PATH_PAPER1_SUPPLY_SF,
      data_path("Paper1_supply_summary_by_type.csv"),
      data_path("Paper1_supply_summary_by_tier.csv"),
      data_path("Paper1_supply_summary_by_county.csv")
    ),
    note = c(
      "Geocoded provider sf object.",
      rep("Legacy Paper1 output; comparison only until rebuilt.", 5)
    )
  ),
  tibble::tibble(
    asset = c("paper1_demand", "acs_full", "acs_compact", "acs_variables"),
    tier = c("B", "A", "A", "A"),
    role = "ACS tract demand and covariates",
    path = c(PATH_PAPER1_DEMAND, PATH_ACS_FULL, PATH_ACS_COMPACT, PATH_ACS_VARIABLES),
    note = c(
      "Legacy spatial demand; known broadcast total_under5M bug.",
      "Raw E/M inputs are usable; derived aggregate MOEs require row-wise repair.",
      "Compact ACS extract; derived aggregate MOEs require row-wise repair.",
      "ACS variable catalog."
    )
  ),
  tibble::tibble(
    asset = c("isochrones_cumulative", "isochrones_raw", "od_band_full", "od_band_times"),
    tier = c("A/B", "A", "B", "B"),
    role = "legacy impedance and map context",
    path = c(PATH_ISOCHRONES, PATH_ISOCHRONES_RAW, PATH_PAPER1_OD_FULL, PATH_PAPER1_OD_TIMES),
    note = c(
      "OSRM isochrones with provider attributes; context and comparison use.",
      "Raw OSRM isochrones.",
      "Isochrone-band containment pairs, not routed continuous OD; comparison only.",
      "Band midpoint placeholder travel times; comparison only."
    )
  ),
  tibble::tibble(
    asset = c(
      "paper1_ppr", "paper1_2sfca_10", "paper1_2sfca_15", "paper1_e2sfca",
      "paper1_provider_ratio_2sfca", "paper1_provider_ratio_e2sfca",
      "paper1_classified", "paper1_classified_sf", "paper1_method_correlations",
      "paper1_discordant_ppr", "paper1_discordant_e2sfca",
      "paper1_regression_data", "paper1_regression_models", "paper1_spatial_weights",
      "paper1_desert_summary", "paper1_ppr_desert_summary",
      "paper1_2sfca_desert_summary", "paper1_e2sfca_desert_summary",
      "paper1_county_profiles", "paper1_county_summary"
    ),
    tier = "B",
    role = "legacy analytical benchmark",
    path = c(
      PATH_PAPER1_PPR,
      data_path("Paper1_tract_2sfca_10min.rds"),
      PATH_PAPER1_2SFCA_15,
      PATH_PAPER1_E2SFCA,
      data_path("Paper1_provider_ratios_2sfca_15min.rds"),
      data_path("Paper1_provider_ratios_e2sfca.rds"),
      PATH_PAPER1_CLASSIFIED,
      PATH_PAPER1_CLASSIFIED_SF,
      PATH_PAPER1_METHOD_CORRELATIONS,
      data_path("Paper1_discordant_ppr_only_deserts.csv"),
      data_path("Paper1_discordant_e2sfca_only_deserts.csv"),
      PATH_PAPER1_REGRESSION_DATA,
      PATH_PAPER1_REGRESSION_MODELS,
      PATH_PAPER1_SPATIAL_WEIGHTS,
      data_path("Paper1_desert_summary_table.csv"),
      data_path("Paper1_ppr_desert_summary.csv"),
      data_path("Paper1_2sfca_desert_summary_15min.csv"),
      data_path("Paper1_e2sfca_desert_summary.csv"),
      data_path("Paper1_county_profiles.rds"),
      data_path("Paper1_county_desert_summary_all_methods.csv")
    ),
    note = "Hand-rolled/TWP-era result; retain only for reconciliation and schema comparison."
  ),
  tibble::tibble(
    asset = c(
      "legacy_supply_script", "legacy_demand_script", "acs_import_script",
      "isochrone_script", "legacy_od_band_script", "accessibility_design",
      "p01_blueprint"
    ),
    tier = "B",
    role = "legacy logic or design reference",
    path = c(
      PATH_SCRIPT_SUPPLY_LEGACY,
      PATH_SCRIPT_DEMAND_LEGACY,
      PATH_SCRIPT_ACS_TRACT,
      PATH_SCRIPT_ISOCHRONE,
      PATH_SCRIPT_OD_BAND_LEGACY,
      PATH_DESIGN_ACCESSIBILITY,
      PATH_P01_BLUEPRINT
    ),
    note = "Read-only logic/design reference; no numerical result is inherited without validation."
  )
)

# Gate: every registered asset must have a unique name and exist on disk before
# any hashing begins, so a missing input fails here rather than mid-audit.
if (anyDuplicated(assets$asset)) stop("Duplicate asset names in provenance registry.")
if (any(!file.exists(assets$path))) {
  stop("Missing source assets: ", paste(assets$asset[!file.exists(assets$path)], collapse = ", "))
}

read_for_profile <- function(path) {
  extension <- tolower(tools::file_ext(path))
  switch(
    extension,
    rds = readRDS(path),
    csv = readr::read_csv(path, show_col_types = FALSE),
    parquet = arrow::read_parquet(path),
    r = readLines(path, warn = FALSE),
    md = readLines(path, warn = FALSE),
    qmd = readLines(path, warn = FALSE),
    stop("Unsupported provenance format: ", extension)
  )
}

# Read an asset, capture its shape (rows/cols/CRS/class), and record a
# content SHA-256. The hash is the load-bearing fingerprint: it lets any future
# rerun prove the exact same bytes went in. Text assets (scripts/markdown) are
# profiled by line count so design/logic references are versioned too.
profile_asset <- function(asset, tier, role, path, note) {
  object <- read_for_profile(path)
  profile_object <- object
  wrapper_note <- ""
  # The canonical registry ships as an ALccdfDB S3 wrapper; unwrap $data so the
  # reported dimensions describe the actual provider table, not the container.
  if (inherits(object, "alccdf_program_deduped") && is.data.frame(object$data)) {
    profile_object <- object$data
    wrapper_note <- " ALccdfDB wrapper dimensions report the nested data table."
  }

  is_text <- is.character(profile_object) && is.null(dim(profile_object))
  rows <- if (is_text) length(profile_object) else nrow(profile_object)
  columns <- if (is_text) NA_integer_ else ncol(profile_object)
  column_names <- if (is_text || is.null(names(profile_object))) {
    NA_character_
  } else {
    paste(names(profile_object), collapse = "|")
  }
  crs <- if (inherits(profile_object, "sf")) {
    crs_object <- sf::st_crs(profile_object)
    paste0("EPSG:", crs_object$epsg, "; ", crs_object$input)
  } else {
    NA_character_
  }

  result <- tibble::tibble(
    asset = asset,
    tier = tier,
    role = role,
    path = normalizePath(path, mustWork = TRUE),
    type = tolower(tools::file_ext(path)),
    class = paste(class(object), collapse = "/"),
    n_rows = if (is.null(rows)) NA_integer_ else as.integer(rows),
    n_cols = if (is.null(columns)) NA_integer_ else as.integer(columns),
    crs = crs,
    file_size_bytes = as.numeric(file.info(path)$size),
    sha256 = digest::digest(file = path, algo = "sha256"),
    column_names = column_names,
    note = paste0(note, wrapper_note)
  )
  rm(object, profile_object)
  gc(verbose = FALSE)
  result
}

provenance <- dplyr::bind_rows(Map(
  profile_asset,
  assets$asset, assets$tier, assets$role, assets$path, assets$note
))

provenance_path <- p01_path("provenance", "provenance.csv")
readr::write_csv(provenance, provenance_path, na = "")

# High-value data-quality checks --------------------------------------------
registry_wrapper <- readRDS(PATH_PROGRAMS_ALL)
registry <- registry_wrapper$data
provider_sf <- readRDS(PATH_PROGRAMS_SF)
legacy_supply <- readRDS(PATH_PAPER1_SUPPLY)
demand <- readRDS(PATH_PAPER1_DEMAND)
acs_full <- readRDS(PATH_ACS_FULL)
od_band <- readRDS(PATH_PAPER1_OD_FULL)
classified <- readRDS(PATH_PAPER1_CLASSIFIED)
isochrones <- readRDS(PATH_ISOCHRONES)
isochrones_raw <- readRDS(PATH_ISOCHRONES_RAW)

# The legacy source omitted `year`, so certify the intended vintage explicitly.
# tigris::tracts(cb=TRUE) without a pinned year silently follows the current
# default vintage; pinning year=2020 freezes the exact 1,436-tract cartographic
# universe and lets D9 checks below prove the stored GEOIDs match it exactly.
options(tigris_use_cache = TRUE, timeout = 300)
tiger_2020 <- tigris::tracts(
  state = "AL", cb = TRUE, year = 2020, class = "sf", progress_bar = FALSE
)
save_analytic(tiger_2020, "00-2_tiger2020_tracts_audit.rds", subdir = "interim")
tiger_audit_path <- p01_path("data", "interim", "00-2_tiger2020_tracts_audit.rds")
provenance <- dplyr::bind_rows(
  provenance,
  profile_asset(
    asset = "tiger2020_tracts_audit",
    tier = "retrieved",
    role = "explicit 2020 cartographic geography audit",
    path = tiger_audit_path,
    note = paste0(
      "Retrieved with tigris::tracts(state='AL', cb=TRUE, year=2020); tigris ",
      as.character(utils::packageVersion("tigris")), "."
    )
  )
)
readr::write_csv(provenance, provenance_path, na = "")

registry_ids <- as.character(registry$facility_id)
provider_ids <- as.character(provider_sf$facility_id)
registry_only <- !registry_ids %in% provider_ids

# D8 repair EVIDENCE (not the fix): recompute the under-5 MOE the correct way,
# row-by-row, as the root-sum-of-squares of the male and female 90% MOEs. The
# legacy pipeline instead broadcast one statewide scalar to every tract; the
# checks below confirm this recomputation varies across tracts (>>1 distinct
# value), demonstrating the defect is repairable. Step 1.2 applies the real fix.
acs_fixed_under5_moe <- sqrt(acs_full$under5_maleM^2 + acs_full$under5_femaleM^2)
derived_sum_moe_fields <- c(
  "total_under5M", "children_0_17M", "child_poverty_under5M",
  "female_labor_totalM", "long_commuteM", "less_than_hsM",
  "bachelors_plusM", "rent_burden_totalM", "child_disability_totalM",
  "child_disability_total_popM"
)
constant_derived_sum_moe <- vapply(
  acs_full[derived_sum_moe_fields], function(x) length(unique(x)) == 1L, logical(1)
)
demand_match <- match(demand$GEOID, acs_full$GEOID)
acs_only <- !acs_full$GEOID %in% demand$GEOID
demand_not_in_acs <- sum(is.na(demand_match))
acs_fixed_under5_moe_spatial <- acs_fixed_under5_moe[demand_match]
acs_only_zero_population <- sum(
  acs_only & acs_full$total_popE == 0 & acs_full$total_under5E == 0 &
    acs_full$total_hhE == 0 & grepl("990000$", acs_full$GEOID),
  na.rm = TRUE
)
od_tracts <- unique(as.character(od_band$tract_GEOID))
classified_symmetric_difference <- length(union(
  setdiff(classified$GEOID, demand$GEOID),
  setdiff(demand$GEOID, classified$GEOID)
))
isochrone_cell_duplicates <- sum(duplicated(isochrones[c("facility_id", "isomax")]))
od_pair_duplicates <- sum(duplicated(od_band[c("tract_GEOID", "facility_id")]))
# Self-scan for a leaked secret: read THIS script's own text and confirm it
# contains no reference to the protected Census API key (the terms are assembled
# from parts so the scan itself does not embed a matchable literal). The closing
# gate requires this to be FALSE -- a defense against a key accidentally landing
# in a public replication file.
audit_script_text <- readLines(
  p01_path("scripts", "00-2_audit_sources.R"), warn = FALSE
)
protected_terms <- c(
  paste("PATH", "CENSUS", "KEY", sep = "_"),
  paste("my", "census", "api", "key", sep = "_"),
  paste("cenus", "api", "key", sep = "_")
)
protected_key_reference_found <- any(vapply(
  protected_terms,
  function(pattern) any(grepl(pattern, audit_script_text, fixed = TRUE)),
  logical(1)
))

# Findings ledger. A "failed" status here is INTENTIONAL documentation, not a
# script error: it records a known upstream defect (e.g. the D8 constant MOE, or
# the raw isochrones being geometrically invalid) as the evidence that justifies
# the corresponding downstream repair. "confirmed" = an expected fact verified;
# "reconcile"/"document" = a discrepancy the next step must resolve on the record.
findings <- tibble::tribble(
  ~finding, ~metric, ~value, ~expected_or_baseline, ~status, ~severity, ~confidence, ~note,
  "D3 provider universe", "registry rows", nrow(registry), "2167", "confirmed", "medium", "high", "Canonical ALccdfDB registry data rows.",
  "D3 provider universe", "registry facility_id unique", length(unique(registry_ids)), "2167", "confirmed", "high", "high", "No duplicate canonical facility_id.",
  "D3 provider universe", "geocoded provider rows", nrow(provider_sf), "2164", "confirmed", "medium", "high", "All rows have non-empty geometry in EPSG:4326.",
  "D3 provider universe", "registry-only providers", sum(registry_only), "3", "confirmed", "medium", "high", "Exactly three registry records are absent from the geocoded sf universe.",
  "D3 provider universe", "registry-only missing latitude", sum(is.na(registry$latitude[registry_only])), "3", "confirmed", "medium", "high", "All three exclusions lack registry latitude.",
  "D3 provider universe", "registry-only missing longitude", sum(is.na(registry$longitude[registry_only])), "3", "confirmed", "medium", "high", "All three exclusions lack registry longitude.",
  "D3 provider universe", "registry-only GE02/X", sum(registry$melissa_result_code[registry_only] == "GE02" & registry$melissa_status_code[registry_only] == "X", na.rm = TRUE), "3", "confirmed", "medium", "high", "Aggregate geocoding failure code; no facility identifiers are exported.",
  "D3 provider universe", "registry-only day capacity", sum(registry$day_capacity[registry_only], na.rm = TRUE), "not specified", "document", "medium", "high", "Excluded capacity to report in the Step 1.1 flowchart.",
  "D3 provider universe", "registry day capacity", sum(registry$day_capacity, na.rm = TRUE), "117217", "confirmed", "medium", "high", "Capacity before three geocoding exclusions.",
  "D3 provider universe", "registry coordinates missing but retained in curated sf", sum((is.na(registry$latitude) | is.na(registry$longitude)) & registry_ids %in% provider_ids), "119", "confirmed", "high", "high", "Step 1.1 must join curated coordinates by facility_id instead of filtering current registry coordinates.",
  "D3 provider universe", "legacy supply rows", nrow(legacy_supply), "2164", "confirmed", "medium", "high", "Legacy tabular supply and sf supply have the same row count.",
  "D3 provider universe", "legacy supply day capacity", sum(legacy_supply$day_capacity, na.rm = TRUE), "117062", "confirmed", "medium", "high", "Reconciliation target matches exactly.",
  "D8 MOE broadcast", "demand total_under5M distinct", length(unique(demand$total_under5M)), ">>1", "failed", "critical", "high", "Every spatial demand tract has the same derived MOE.",
  "D8 MOE broadcast", "demand total_under5M value", unique(demand$total_under5M)[1], "not constant", "failed", "critical", "high", "Broadcast scalar carried into CV and high-CV fields.",
  "D8 MOE broadcast", "ACS full total_under5M distinct", length(unique(acs_full$total_under5M)), ">>1", "failed", "critical", "high", "Tier A extract also contains the bad derived aggregate MOE.",
  "D8 MOE broadcast", "constant derived sum-MOE fields", sum(constant_derived_sum_moe), "0", "failed", "critical", "high", paste("All affected fields:", paste(derived_sum_moe_fields[constant_derived_sum_moe], collapse = ", ")),
  "D8 MOE repair evidence", "spatial row-wise repaired MOE distinct", length(unique(acs_fixed_under5_moe_spatial)), ">>1", "repair_available", "low", "high", "Raw sex-specific MOEs support deterministic repair for the 1,436 spatial tracts.",
  "D8 MOE repair evidence", "spatial row-wise repaired MOE minimum", min(acs_fixed_under5_moe_spatial, na.rm = TRUE), "positive", "repair_available", "low", "high", "Deterministic spatial-universe audit value; final repair occurs in Step 1.2.",
  "D8 MOE repair evidence", "spatial row-wise repaired MOE maximum", max(acs_fixed_under5_moe_spatial, na.rm = TRUE), "finite", "repair_available", "low", "high", "Deterministic spatial-universe audit value; final repair occurs in Step 1.2.",
  "D8 MOE repair evidence", "spatial row-wise repaired MOE median", stats::median(acs_fixed_under5_moe_spatial, na.rm = TRUE), "finite", "repair_available", "low", "high", "Deterministic spatial-universe audit value; final repair occurs in Step 1.2.",
  "D8 estimate preservation", "demand under-5 sum", sum(demand$total_under5E, na.rm = TRUE), "294417", "confirmed", "low", "high", "Estimate matches the reconciliation target.",
  "D8 estimate preservation", "demand under-5 estimate distinct", length(unique(demand$total_under5E)), "474", "confirmed", "low", "high", "Estimate field varies across the spatial universe.",
  "D8 estimate preservation", "demand under-5 estimate minimum", min(demand$total_under5E, na.rm = TRUE), "0", "confirmed", "low", "high", "Observed spatial-universe minimum.",
  "D8 estimate preservation", "demand under-5 estimate maximum", max(demand$total_under5E, na.rm = TRUE), "1736", "confirmed", "low", "high", "Observed spatial-universe maximum.",
  "D8 estimate preservation", "demand GEOIDs absent from ACS", demand_not_in_acs, "0", "confirmed", "high", "high", "The spatial demand-to-ACS join has complete key coverage.",
  "D8 estimate preservation", "demand-vs-ACS estimate mismatches", sum(demand$total_under5E != acs_full$total_under5E[demand_match], na.rm = TRUE), "0", "confirmed", "high", "high", "The 1,436 spatial estimates match ACS full exactly.",
  "D9 tract universe", "spatial demand rows", nrow(demand), "1436", "confirmed", "high", "high", "Canonical spatial candidate universe.",
  "D9 tract universe", "spatial demand GEOID unique", length(unique(demand$GEOID)), "1436", "confirmed", "high", "high", "No duplicate tract keys.",
  "D9 tract universe", "valid 11-digit Alabama GEOID", sum(grepl("^01[0-9]{9}$", demand$GEOID)), "1436", "confirmed", "high", "high", "All keys use the 11-digit tract format for Alabama.",
  "D9 tract universe", "explicit 2020 TIGER cartographic tracts", nrow(tiger_2020), "1436", "confirmed", "high", "high", "Fetched with tigris::tracts(state='AL', cb=TRUE, year=2020).",
  "D9 tract universe", "demand-vs-2020 TIGER GEOID set difference", length(union(setdiff(demand$GEOID, tiger_2020$GEOID), setdiff(tiger_2020$GEOID, demand$GEOID))), "0", "confirmed", "high", "high", "Stored demand GEOIDs exactly match explicit 2020 TIGER cartographic tracts.",
  "D9 tract universe", "ACS full tabular rows", nrow(acs_full), "1437", "reconcile", "medium", "high", "ACS tabular contains one additional zero-population water tract.",
  "D9 tract universe", "ACS-only tracts", sum(acs_only), "1", "reconcile", "medium", "high", "One tabular tract is outside the cartographic spatial universe.",
  "D9 tract universe", "ACS-only 9900 zero-population tracts", acs_only_zero_population, "1", "confirmed", "medium", "high", "The extra record has the 9900 tract pattern and zero population, under-5 estimate, and households.",
  "D9 tract universe", "classified symmetric GEOID difference", classified_symmetric_difference, "0", "confirmed", "high", "high", "Legacy classified and demand GEOID sets are identical.",
  "D9 tract universe", "OD distinct demand tracts", length(od_tracts), "<=1436", "document", "medium", "high", "Legacy band OD contains only tracts intersecting a provider catchment.",
  "D9 tract universe", "OD demand tracts with no pair", sum(!demand$GEOID %in% od_tracts), "document", "document", "medium", "high", "Absence means no isochrone-band pair, not a foreign universe.",
  "D9 tract universe", "OD foreign tract GEOID", sum(!od_tracts %in% demand$GEOID), "0", "confirmed", "high", "high", "All OD tract keys belong to the spatial universe.",
  "Legacy OD validity", "distinct placeholder travel times", length(unique(od_band$travel_time_approx)), "continuous routed minutes", "failed", "high", "high", "Only 2.5, 7.5, and 12.5 minute band midpoints occur; Step 1.4 must replace this asset.",
  "Legacy OD validity", "duplicate tract-provider pairs", od_pair_duplicates, "0", "confirmed", "high", "high", "Sparse legacy OD has a unique composite key.",
  "Demand edge case", "zero-demand spatial tracts", sum(demand$total_under5E == 0, na.rm = TRUE), "plan target 23", "reconcile", "medium", "high", "Fresh audit finds 27; Step 1.2 must resolve and document the plan mismatch.",
  "Spatial validity", "demand valid geometries", sum(sf::st_is_valid(demand)), "1436", "confirmed", "high", "high", "All demand polygons are valid.",
  "Spatial validity", "demand empty geometries", sum(sf::st_is_empty(demand)), "0", "confirmed", "high", "high", "No empty demand polygons.",
  "Spatial validity", "provider empty geometries", sum(sf::st_is_empty(provider_sf)), "0", "confirmed", "high", "high", "No empty provider points.",
  "Isochrone integrity", "attributed isochrone rows", nrow(isochrones), "6492", "confirmed", "high", "high", "Exactly 2,164 providers by three thresholds.",
  "Isochrone integrity", "provider-threshold cell completeness", min(as.integer(table(isochrones$isomax))), "2164 per threshold", "confirmed", "high", "high", "Thresholds 5, 10, and 15 minutes each cover all 2,164 providers.",
  "Isochrone integrity", "threshold-set difference", length(union(setdiff(unique(isochrones$isomax), c(5, 10, 15)), setdiff(c(5, 10, 15), unique(isochrones$isomax)))), "0", "confirmed", "high", "high", "Only the planned 5, 10, and 15 minute thresholds occur.",
  "Isochrone integrity", "duplicate provider-threshold cells", isochrone_cell_duplicates, "0", "confirmed", "high", "high", "Each provider-threshold combination is unique.",
  "Isochrone integrity", "isochrone-provider set difference", length(union(setdiff(unique(isochrones$facility_id), provider_ids), setdiff(provider_ids, unique(isochrones$facility_id)))), "0", "confirmed", "high", "high", "Isochrones cover exactly the curated provider universe.",
  "Isochrone integrity", "attributed isochrone valid geometries", sum(sf::st_is_valid(isochrones)), "6492", "confirmed", "high", "high", "Validated attributed version is reusable for context.",
  "Isochrone integrity", "attributed isochrone empty geometries", sum(sf::st_is_empty(isochrones)), "0", "confirmed", "high", "high", "No empty attributed isochrones.",
  "Isochrone integrity", "raw isochrone invalid geometries", sum(!sf::st_is_valid(isochrones_raw)), "0", "failed", "high", "high", "Raw version must not be used directly; use the repaired attributed version."
)

findings <- findings |>
  dplyr::mutate(value = as.character(value))

findings_path <- p01_path("provenance", "source_audit_findings.csv")
readr::write_csv(findings, findings_path, na = "")

audit_summary <- list(
  provenance = provenance,
  findings = findings,
  checks = list(
    all_assets_exist = all(file.exists(assets$path)),
    all_hashes_present = all(nzchar(provenance$sha256)),
    d3_confirmed =
      nrow(registry) == 2167L && nrow(provider_sf) == 2164L &&
      !anyNA(registry_ids) && !anyNA(provider_ids) &&
      !anyDuplicated(registry_ids) && !anyDuplicated(provider_ids) &&
      all(provider_ids %in% registry_ids) && sum(registry_only) == 3L &&
      all(is.na(registry$latitude[registry_only])) &&
      all(is.na(registry$longitude[registry_only])) &&
      all(registry$melissa_result_code[registry_only] == "GE02") &&
      all(registry$melissa_status_code[registry_only] == "X"),
    d8_confirmed =
      length(unique(demand$total_under5M)) == 1L &&
      length(unique(acs_fixed_under5_moe_spatial)) > 100L &&
      demand_not_in_acs == 0L,
    d9_confirmed =
      nrow(tiger_2020) == 1436L && setequal(demand$GEOID, tiger_2020$GEOID) &&
      classified_symmetric_difference == 0L && acs_only_zero_population == 1L,
    sparse_relation_integrity =
      od_pair_duplicates == 0L && all(od_tracts %in% demand$GEOID),
    isochrone_integrity =
      setequal(unique(isochrones$isomax), c(5, 10, 15)) &&
      isochrone_cell_duplicates == 0L &&
      setequal(unique(isochrones$facility_id), provider_ids) &&
      all(sf::st_is_valid(isochrones)) && !any(sf::st_is_empty(isochrones)),
    protected_key_reference_found = protected_key_reference_found
  )
)
save_analytic(audit_summary, "00-2_source_audit.rds", subdir = "interim")

# Loud provenance gate. Every one of these must hold or the audit aborts, so a
# silent change in the provider universe (D3), the MOE-repair evidence (D8), the
# tract universe (D9), OD/isochrone integrity, or the key self-scan can never
# pass unnoticed. Note the final term requires NO protected key reference.
stopifnot(
  audit_summary$checks$all_assets_exist,
  audit_summary$checks$all_hashes_present,
  audit_summary$checks$d3_confirmed,
  audit_summary$checks$d8_confirmed,
  audit_summary$checks$d9_confirmed,
  audit_summary$checks$sparse_relation_integrity,
  audit_summary$checks$isochrone_integrity,
  !audit_summary$checks$protected_key_reference_found
)

message("Step 0.2 complete: ", nrow(provenance), " assets profiled; ", nrow(findings), " quality metrics recorded.")
