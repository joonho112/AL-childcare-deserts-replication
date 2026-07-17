#!/usr/bin/env Rscript

# ============================================================================
# Step 7.2 — Deterministic rebuild of the headline key-number registry
#
# WHAT: Reconstructs all 109 rows of outputs/key_numbers.csv from the canonical
#       RDS/QA artifacts using explicit per-key selectors, WITHOUT reading the
#       registry's own values. Frozen non-value metadata and decimal
#       serialization come from 07_repro_key_rebuild_spec.csv. The rebuilt file
#       is then compared byte-for-byte against the existing registry.
# WHY:  key_numbers.csv is the single source of truth for every headline number
#       in the paper. Proving it can be regenerated from scratch and is exactly
#       reproducible is the backbone of the reproducibility claim.
# INPUTS / OUTPUTS:
#       data/analytic/*.rds + outputs/tables/*.csv + frozen spec  ->
#       07_repro_key_numbers_rebuilt.csv + 07_repro_key_rebuild_map.csv;
#       validates (or, if absent, installs) outputs/key_numbers.csv.
# KEY:  (1) Two modes: `--bootstrap-spec` freezes metadata/serialization once
#       from the audited registry; the normal run rebuilds values and compares.
#       (2) If the rebuilt registry differs from the existing one, the existing
#       file is LEFT UNTOUCHED and the run fails, pointing at the rebuilt file --
#       it never silently overwrites the frozen truth. (3) Exactly 109 unique
#       keys; add() rejects any non-finite value.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 7.2: deterministic headline-registry rebuild.
#
# Normal mode does not read outputs/key_numbers.csv to produce values. Values
# are reconstructed from canonical RDS/QA tables through the explicit selectors
# below; frozen non-value metadata and decimal serialization live in
# outputs/tables/07_repro_key_rebuild_spec.csv. The current registry is read only
# after reconstruction for byte-for-byte validation. If it is absent, the
# reconstructed registry is installed automatically.
#
# One-time metadata bootstrap used to create the frozen spec in this codebase:
#   Rscript scripts/07-2_rebuild_key_numbers.R --bootstrap-spec
# Normal rebuild/validation:
#   Rscript scripts/07-2_rebuild_key_numbers.R

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "readr", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!file.exists(file.path("R", "fct_io.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))

KEY_PATH <- p01_path("outputs", "key_numbers.csv")
SPEC_PATH <- p01_path("outputs", "tables", "07_repro_key_rebuild_spec.csv")
MAP_PATH <- p01_path("outputs", "tables", "07_repro_key_rebuild_map.csv")
REBUILT_PATH <- p01_path("outputs", "tables", "07_repro_key_numbers_rebuilt.csv")

atomic_write_csv <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary), add = TRUE)
  readr::write_csv(object, temporary, na = "")
  if (!file.rename(temporary, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

atomic_write_lines <- function(lines, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary), add = TRUE)
  writeLines(lines, temporary, useBytes = TRUE)
  if (!file.rename(temporary, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

sha256_file <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256")
}

# Bootstrap mode (run once, by hand): read the audited registry and freeze its
# non-value metadata -- units, source labels, notes, decimal precision, and even
# the exact CSV token quoting -- into the spec file. This lets the normal run
# reproduce the CSV byte-for-byte while sourcing only the numeric VALUES afresh.
args <- commandArgs(trailingOnly = TRUE)
if (identical(args, "--bootstrap-spec")) {
  if (!file.exists(KEY_PATH)) {
    stop("Metadata bootstrap requires the audited existing registry.", call. = FALSE)
  }
  frozen <- readr::read_csv(
    KEY_PATH, show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  )
  required <- c("key", "value", "unit", "source_script", "computed_at", "note")
  if (!identical(names(frozen), required) || nrow(frozen) != 109L ||
      anyDuplicated(frozen$key)) {
    stop("Existing registry is not the audited 109-key schema.", call. = FALSE)
  }
  decimal_digits <- vapply(frozen$value, function(value) {
    if (!grepl("\\.", value)) return(0L)
    nchar(sub("^[^.]*\\.", "", value))
  }, integer(1))
  split_csv_raw <- function(line) {
    characters <- strsplit(line, "", fixed = TRUE)[[1L]]
    fields <- character()
    current <- character()
    in_quotes <- FALSE
    i <- 1L
    while (i <= length(characters)) {
      character <- characters[[i]]
      if (character == '"') {
        current <- c(current, character)
        if (in_quotes && i < length(characters) && characters[[i + 1L]] == '"') {
          current <- c(current, characters[[i + 1L]])
          i <- i + 1L
        } else {
          in_quotes <- !in_quotes
        }
      } else if (character == "," && !in_quotes) {
        fields <- c(fields, paste0(current, collapse = ""))
        current <- character()
      } else {
        current <- c(current, character)
      }
      i <- i + 1L
    }
    c(fields, paste0(current, collapse = ""))
  }
  raw_lines <- readLines(KEY_PATH, warn = FALSE, encoding = "UTF-8")[-1L]
  raw_fields <- lapply(raw_lines, split_csv_raw)
  if (length(raw_fields) != 109L || any(lengths(raw_fields) != 6L)) {
    stop("Could not preserve frozen CSV token serialization.", call. = FALSE)
  }
  spec <- tibble::tibble(
    order = seq_len(nrow(frozen)),
    key = frozen$key,
    unit = frozen$unit,
    source_script = frozen$source_script,
    computed_at = frozen$computed_at,
    note = frozen$note,
    value_decimal_digits = decimal_digits,
    unit_csv_token = vapply(raw_fields, `[[`, character(1), 3L),
    source_script_csv_token = vapply(raw_fields, `[[`, character(1), 4L),
    computed_at_csv_token = vapply(raw_fields, `[[`, character(1), 5L),
    note_csv_token = vapply(raw_fields, `[[`, character(1), 6L)
  )
  atomic_write_csv(spec, SPEC_PATH)
  cat("Bootstrapped frozen non-value key metadata spec: 109/109 rows.\n")
  quit(save = "no", status = 0L)
}
if (length(args) > 0L) stop("Unknown argument.", call. = FALSE)
if (!file.exists(SPEC_PATH)) {
  stop("Missing frozen metadata spec: ", SPEC_PATH, call. = FALSE)
}

spec <- readr::read_csv(
  SPEC_PATH, show_col_types = FALSE,
  col_types = readr::cols(
    order = readr::col_integer(), key = readr::col_character(),
    unit = readr::col_character(), source_script = readr::col_character(),
    computed_at = readr::col_character(), note = readr::col_character(),
    value_decimal_digits = readr::col_integer(),
    unit_csv_token = readr::col_character(),
    source_script_csv_token = readr::col_character(),
    computed_at_csv_token = readr::col_character(),
    note_csv_token = readr::col_character()
  )
)
if (nrow(spec) != 109L || !identical(spec$order, 1:109) ||
    anyDuplicated(spec$key)) {
  stop("Frozen key metadata spec must contain ordered unique rows 1:109.",
       call. = FALSE)
}

read_csv_base <- function(path) {
  utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
}
one <- function(data, condition, column, label) {
  rows <- which(condition)
  if (length(rows) != 1L) {
    stop(label, " selector returned ", length(rows), " rows.", call. = FALSE)
  }
  as.numeric(data[[column]][rows])
}

# one() = "select exactly one value from a table by an explicit condition".
# add() appends a rebuilt key with the source artifact and the human-readable
# extraction rule that produced it, plus that source's hash. Together they make
# every headline number traceable to a named field in a named canonical file.
rebuilt_rows <- list()
add <- function(key, value, source_artifact, extraction_rule) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
    stop("Non-finite rebuilt value for ", key, call. = FALSE)
  }
  rebuilt_rows[[length(rebuilt_rows) + 1L]] <<- tibble::tibble(
    key = key,
    rebuilt_numeric = as.numeric(value),
    canonical_source_artifact = source_artifact,
    extraction_rule = extraction_rule,
    source_sha256 = sha256_file(source_artifact)
  )
  invisible(value)
}

# Steps 1.1-1.5 -------------------------------------------------------------
supply <- readRDS("data/analytic/01_supply_providers.rds")
add("n_providers_analytic", nrow(supply),
    "data/analytic/01_supply_providers.rds", "nrow(canonical provider sf)")
add("total_day_slots", sum(supply$day_capacity),
    "data/analytic/01_supply_providers.rds", "sum(day_capacity)")

demand <- readRDS("data/analytic/01_demand_tracts.rds")
high_cv_n <- sum(demand$high_cv_flag, na.rm = TRUE)
high_cv_defined_n <- sum(!is.na(demand$high_cv_flag))
add("n_tracts", nrow(demand), "data/analytic/01_demand_tracts.rds", "nrow(canonical tract sf)")
add("total_under5", sum(demand$total_under5E), "data/analytic/01_demand_tracts.rds", "sum(total_under5E)")
add("n_tracts_zero_demand", sum(demand$total_under5E == 0), "data/analytic/01_demand_tracts.rds", "sum(total_under5E == 0)")
add("pct_tracts_high_cv", 100 * high_cv_n / high_cv_defined_n, "data/analytic/01_demand_tracts.rds", "100 * sum(high_cv_flag) / n_defined_high_cv")
add("pct_tracts_high_cv_all", 100 * high_cv_n / nrow(demand), "data/analytic/01_demand_tracts.rds", "100 * sum(high_cv_flag) / n_all_tracts")

master <- readRDS("data/analytic/01_canonical_summary.rds")
add("slots_per_child_state", master$statewide_totals$slots_per_child, "data/analytic/01_canonical_summary.rds", "statewide_totals$slots_per_child")
add("n_od_pairs", master$routed_od$n_pairs_le_165km, "data/analytic/01_canonical_summary.rds", "routed_od$n_pairs_le_165km")
for (minutes in c(15L, 30L, 60L, 90L)) {
  add(
    paste0("n_tracts_no_provider_", minutes, "min"),
    unname(master$routed_od$n_no_provider_by_minutes[as.character(minutes)]),
    "data/analytic/01_canonical_summary.rds",
    paste0("routed_od$n_no_provider_by_minutes['", minutes, "']")
  )
}
add("n_tracts_nonzero_demand", master$tract_universe$n_nonzero_demand, "data/analytic/01_canonical_summary.rds", "tract_universe$n_nonzero_demand")
add("n_tracts_demand_cv_le_040", master$tract_universe[["n_demand_cv_le_0.40"]], "data/analytic/01_canonical_summary.rds", "tract_universe$n_demand_cv_le_0.40")
for (minutes in c(15L, 30L)) {
  add(
    paste0("n_tracts_no_positive_capacity_provider_", minutes, "min"),
    unname(master$routed_od$n_no_positive_capacity_provider_by_minutes[as.character(minutes)]),
    "data/analytic/01_canonical_summary.rds",
    paste0("routed_od$n_no_positive_capacity_provider_by_minutes['", minutes, "']")
  )
}

# Steps 2.4-2.5 -------------------------------------------------------------
desert <- read_csv_base("outputs/tables/02_desert_summary.csv")
for (method in c("ppr", "2sfca", "e2sfca")) {
  add(
    paste0("desert_tracts_", method),
    one(desert, desert$method == method, "n_desert_tracts", paste("desert", method)),
    "outputs/tables/02_desert_summary.csv",
    paste0("method='", method, "': n_desert_tracts")
  )
  add(
    paste0("desert_rate_", method),
    one(desert, desert$method == method, "desert_tract_pct", paste("desert", method)),
    "outputs/tables/02_desert_summary.csv",
    paste0("method='", method, "': desert_tract_pct")
  )
}
add(
  "desert_children_pct_e2sfca",
  one(desert, desert$method == "e2sfca", "desert_children_pct", "E2SFCA children"),
  "outputs/tables/02_desert_summary.csv",
  "method='e2sfca': desert_children_pct"
)

catchment <- read_csv_base("outputs/tables/02_catchment_scenario_summary.csv")
for (minutes in c(5L, 10L, 15L, 20L, 30L, 45L, 60L)) {
  scenario <- sprintf("uniform_stepped_%02d", minutes)
  add(
    sprintf("desert_rate_stepped_%02dmin", minutes),
    100 * one(catchment, catchment$scenario_id == scenario,
              "desert_rate_nonzero_demand", scenario),
    "outputs/tables/02_catchment_scenario_summary.csv",
    paste0("scenario_id='", scenario, "': 100 * desert_rate_nonzero_demand")
  )
}
add(
  "desert_rate_exponential_15min",
  100 * one(catchment, catchment$scenario_id == "uniform_exponential_15",
            "desert_rate_nonzero_demand", "uniform exponential 15"),
  "outputs/tables/02_catchment_scenario_summary.csv",
  "scenario_id='uniform_exponential_15': 100 * desert_rate_nonzero_demand"
)
add(
  "desert_rate_variable_stepped_u15_r45",
  100 * one(catchment, catchment$scenario_id == "variable_stepped_u15_r45",
            "desert_rate_nonzero_demand", "variable stepped"),
  "outputs/tables/02_catchment_scenario_summary.csv",
  "scenario_id='variable_stepped_u15_r45': 100 * desert_rate_nonzero_demand"
)
catchment_compare <- read_csv_base("outputs/tables/02_catchment_comparison_to_primary.csv")
add(
  "n_reclassified_variable_stepped_u15_r45",
  one(catchment_compare,
      catchment_compare$scenario_id == "variable_stepped_u15_r45",
      "n_reclassified", "variable stepped comparison"),
  "outputs/tables/02_catchment_comparison_to_primary.csv",
  "scenario_id='variable_stepped_u15_r45': n_reclassified"
)

# Steps 3.1, 3.3, 3.4 ------------------------------------------------------
urban <- read_csv_base("outputs/tables/03_urban_rural_group_summary.csv")
urban_sel <- function(group, column) one(
  urban,
  urban$classification_scheme == "urban_overlap50" &
    urban$scheme_role == "primary" & urban$urban_rural == group &
    urban$method == "e2sfca",
  column, paste("urban/rural", group, column)
)
add("mean_e2sfca_rural", urban_sel("Rural", "mean_access"), "outputs/tables/03_urban_rural_group_summary.csv", "primary/e2sfca/Rural: mean_access")
add("mean_e2sfca_urban", urban_sel("Urban", "mean_access"), "outputs/tables/03_urban_rural_group_summary.csv", "primary/e2sfca/Urban: mean_access")
add("desert_rate_e2sfca_rural", 100 * urban_sel("Rural", "desert_tract_rate"), "outputs/tables/03_urban_rural_group_summary.csv", "primary/e2sfca/Rural: 100 * desert_tract_rate")
add("desert_rate_e2sfca_urban", 100 * urban_sel("Urban", "desert_tract_rate"), "outputs/tables/03_urban_rural_group_summary.csv", "primary/e2sfca/Urban: 100 * desert_tract_rate")
urban_gaps <- read_csv_base("outputs/tables/03_urban_rural_gaps.csv")
gap_condition <- urban_gaps$classification_scheme == "urban_overlap50" &
  urban_gaps$scheme_role == "primary" & urban_gaps$method == "e2sfca"
add("desert_rr_e2sfca_rural_vs_urban", one(urban_gaps, gap_condition, "rural_to_urban_desert_tract_risk_ratio", "E2SFCA RR"), "outputs/tables/03_urban_rural_gaps.csv", "primary/e2sfca: rural_to_urban_desert_tract_risk_ratio")
add("desert_children_pct_e2sfca_rural", 100 * one(urban_gaps, gap_condition, "rural_desert_child_rate", "rural child rate"), "outputs/tables/03_urban_rural_gaps.csv", "primary/e2sfca: 100 * rural_desert_child_rate")
add("desert_children_pct_e2sfca_urban", 100 * one(urban_gaps, gap_condition, "urban_desert_child_rate", "urban child rate"), "outputs/tables/03_urban_rural_gaps.csv", "primary/e2sfca: 100 * urban_desert_child_rate")
boundary <- read_csv_base("outputs/tables/03_urban_rural_boundary_crossing_contrast.csv")
add("ppr_desert_rescue_rr_urban_vs_rural", one(boundary, boundary$classification_scheme == "urban_overlap50" & boundary$scheme_role == "primary" & boundary$metric == "ppr_desert_reclassified_non_desert", "urban_to_rural_risk_ratio", "PPR rescue RR"), "outputs/tables/03_urban_rural_boundary_crossing_contrast.csv", "primary/ppr_desert_reclassified_non_desert: urban_to_rural_risk_ratio")

moran <- read_csv_base("outputs/tables/03_eda_moran_global.csv")
add("moran_i_e2sfca_queen", one(moran, moran$universe == "all_tracts" & moran$weights_id == "queen_contiguity", "moran_i", "Queen Moran"), "outputs/tables/03_eda_moran_global.csv", "all_tracts/queen_contiguity: moran_i")
add("moran_i_e2sfca_knn4", one(moran, moran$universe == "all_tracts" & moran$weights_id == "symmetric_knn4", "moran_i", "kNN Moran"), "outputs/tables/03_eda_moran_global.csv", "all_tracts/symmetric_knn4: moran_i")

all_desert_counties <- read_csv_base("outputs/tables/03_county_100pct_e2sfca_desert.csv")
add("n_counties_100pct_e2sfca_desert", nrow(all_desert_counties), "outputs/tables/03_county_100pct_e2sfca_desert.csv", "nrow(100%-desert county list)")
county <- read_csv_base("outputs/tables/county_summary.csv")
greene <- county$county_name == "Greene County"
add("greene_supply_gap_pct", 100 * one(county, greene, "supply_gap_share_to_full_coverage", "Greene supply gap"), "outputs/tables/county_summary.csv", "county_name='Greene County': 100 * supply_gap_share_to_full_coverage")
add("greene_desert_rate_e2sfca", 100 * one(county, greene, "desert_rate_eligible_tract_e2sfca", "Greene tract rate"), "outputs/tables/county_summary.csv", "county_name='Greene County': 100 * desert_rate_eligible_tract_e2sfca")
add("greene_desert_children_pct_e2sfca", 100 * one(county, greene, "desert_rate_child_weighted_e2sfca", "Greene child rate"), "outputs/tables/county_summary.csv", "county_name='Greene County': 100 * desert_rate_child_weighted_e2sfca")
provider_assignment <- read_csv_base("outputs/tables/03_county_provider_assignment_diagnostic.csv")
add("n_provider_registry_spatial_county_mismatch", sum(provider_assignment$n_providers[provider_assignment$assignment_status == "registry_spatial_mismatch"]), "outputs/tables/03_county_provider_assignment_diagnostic.csv", "sum(n_providers where assignment_status='registry_spatial_mismatch')")

# Steps 4.1-4.4 -------------------------------------------------------------
correlations <- read_csv_base("outputs/tables/04_agreement_correlations.csv")
for (pair in list(c("ppr", "e2sfca"), c("2sfca", "e2sfca"))) {
  first <- pair[[1L]]; second <- pair[[2L]]
  add(
    paste0("pearson_", first, "_", second),
    one(correlations, tolower(correlations$method_1) == first &
          tolower(correlations$method_2) == second & correlations$correlation == "pearson",
        "estimate", paste("Pearson", first, second)),
    "outputs/tables/04_agreement_correlations.csv",
    paste0("method_a='", first, "', method_b='", second, "', correlation='pearson': estimate")
  )
}
pairwise <- read_csv_base("outputs/tables/04_agreement_pairwise.csv")
for (pair in list(c("ppr", "e2sfca"), c("2sfca", "e2sfca"))) {
  first <- pair[[1L]]; second <- pair[[2L]]
  add(
    paste0("kappa_", first, "_", second),
    one(pairwise, tolower(pairwise$method_1) == first &
          tolower(pairwise$method_2) == second,
        "cohen_kappa", paste("kappa", first, second)),
    "outputs/tables/04_agreement_pairwise.csv",
    paste0("method_a='", first, "', method_b='", second, "': cohen_kappa")
  )
}
fleiss <- read_csv_base("outputs/tables/04_agreement_fleiss.csv")
add("fleiss_kappa_three_methods", fleiss$fleiss_kappa[[1L]], "outputs/tables/04_agreement_fleiss.csv", "single row: fleiss_kappa")

threshold_gaps <- read_csv_base("outputs/tables/04_threshold_sensitivity_pairwise_gaps.csv")
for (threshold in c(0.20, 0.50)) {
  add(
    paste0("desert_rate_gap_ppr_minus_e2sfca_t", sprintf("%03d", round(100 * threshold))),
    one(threshold_gaps, threshold_gaps$threshold == threshold &
          threshold_gaps$method_a == "ppr" & threshold_gaps$method_b == "e2sfca",
        "tract_pct_point_gap_a_minus_b", paste("threshold gap", threshold)),
    "outputs/tables/04_threshold_sensitivity_pairwise_gaps.csv",
    paste0("threshold=", sprintf("%.2f", threshold), ", ppr-e2sfca: tract_pct_point_gap_a_minus_b")
  )
}

stability <- read_csv_base("outputs/tables/04_stability_summary.csv")
stability_value <- function(class_name, column) one(
  stability, stability$stability_class == class_name, column,
  paste("stability", class_name, column)
)
add("stability_always_desert_tracts", stability_value("always_desert", "n_tracts"), "outputs/tables/04_stability_summary.csv", "always_desert: n_tracts")
add("stability_always_desert_pct", stability_value("always_desert", "tract_pct"), "outputs/tables/04_stability_summary.csv", "always_desert: tract_pct")
add("stability_always_desert_children", stability_value("always_desert", "children"), "outputs/tables/04_stability_summary.csv", "always_desert: children")
add("stability_threshold_sensitive_tracts", stability_value("threshold_sensitive", "n_tracts"), "outputs/tables/04_stability_summary.csv", "threshold_sensitive: n_tracts")
add("stability_never_desert_tracts", stability_value("never_desert", "n_tracts"), "outputs/tables/04_stability_summary.csv", "never_desert: n_tracts")
stability_ur <- read_csv_base("outputs/tables/04_stability_urban_rural.csv")
for (group in c("Rural", "Urban")) {
  add(
    paste0("stability_always_desert_pct_", tolower(group)),
    one(stability_ur, stability_ur$urban_rural == group &
          stability_ur$stability_class == "always_desert", "tract_pct",
        paste("stability", group)),
    "outputs/tables/04_stability_urban_rural.csv",
    paste0("urban_rural='", group, "', always_desert: tract_pct")
  )
}

discordance <- read_csv_base("outputs/tables/04_discordance_summary.csv")
for (group in c("ppr_desert_only", "e2sfca_desert_only")) {
  add(
    paste0(group, "_tracts"),
    one(discordance, discordance$discordance_group == group, "n_tracts", group),
    "outputs/tables/04_discordance_summary.csv",
    paste0("discordance_group='", group, "': n_tracts")
  )
}
discordance_ur <- read_csv_base("outputs/tables/04_discordance_urban_rural.csv")
for (group in c("ppr_desert_only", "e2sfca_desert_only")) {
  add(
    paste0(group, "_urban_pct"),
    one(discordance_ur, discordance_ur$discordance_group == group &
          discordance_ur$urban_rural == "Urban", "tract_pct_within_group",
        paste(group, "urban")),
    "outputs/tables/04_discordance_urban_rural.csv",
    paste0("discordance_group='", group, "', Urban: tract_pct_within_group")
  )
}
discordance_supply <- read_csv_base("outputs/tables/04_discordance_supply.csv")
for (group in c("ppr_desert_only", "e2sfca_desert_only")) {
  add(
    paste0(group, "_mean_reachable_slots_15min"),
    one(discordance_supply,
        discordance_supply$discordance_group == group &
          discordance_supply$variable == "reachable_day_slots_within_15min",
        "mean", paste(group, "reachable slots")),
    "outputs/tables/04_discordance_supply.csv",
    paste0("discordance_group='", group, "', reachable_day_slots_within_15min: mean")
  )
}

# Steps 5.1-5.2 -------------------------------------------------------------
biv_cont <- read_csv_base("outputs/tables/05_bivariate_continuous.csv")
biv_effect <- read_csv_base("outputs/tables/05_bivariate_desert_effects.csv")
add("bivariate_spearman_log_tract_area_e2sfca", one(biv_cont, biv_cont$variable == "log_tract_area_km2", "spearman_rho", "bivariate log area"), "outputs/tables/05_bivariate_continuous.csv", "variable='log_tract_area_km2': spearman_rho")
add("bivariate_spearman_log_density_e2sfca", one(biv_cont, biv_cont$variable == "log_population_density_km2", "spearman_rho", "bivariate density"), "outputs/tables/05_bivariate_continuous.csv", "variable='log_population_density_km2': spearman_rho")
add("bivariate_spearman_urban_overlap_e2sfca", one(biv_cont, biv_cont$variable == "urban_overlap_share", "spearman_rho", "bivariate urban overlap"), "outputs/tables/05_bivariate_continuous.csv", "variable='urban_overlap_share': spearman_rho")
add("bivariate_hedges_g_log_area_desert", one(biv_effect, biv_effect$variable == "log_tract_area_km2", "hedges_g_desert_minus_not", "area Hedges g"), "outputs/tables/05_bivariate_desert_effects.csv", "variable='log_tract_area_km2': hedges_g_desert_minus_not")
add("bivariate_spearman_minority_e2sfca", one(biv_cont, biv_cont$variable == "minority_rate", "spearman_rho", "bivariate minority"), "outputs/tables/05_bivariate_continuous.csv", "variable='minority_rate': spearman_rho")
add("bivariate_or_minority_e2sfca_desert", one(biv_effect, biv_effect$variable == "minority_rate", "odds_ratio_per_sd", "minority OR"), "outputs/tables/05_bivariate_desert_effects.csv", "variable='minority_rate': odds_ratio_per_sd")
add("bivariate_spearman_poverty_e2sfca", one(biv_cont, biv_cont$variable == "poverty_rate", "spearman_rho", "bivariate poverty"), "outputs/tables/05_bivariate_continuous.csv", "variable='poverty_rate': spearman_rho")
add("bivariate_or_commute60_e2sfca_desert", one(biv_effect, biv_effect$variable == "commute_60plus_rate", "odds_ratio_per_sd", "commute OR"), "outputs/tables/05_bivariate_desert_effects.csv", "variable='commute_60plus_rate': odds_ratio_per_sd")

nonspatial <- readRDS("data/analytic/05_nonspatial_models.rds")
add("nonspatial_model_complete_tracts", nonspatial$metadata$n_model_complete, "data/analytic/05_nonspatial_models.rds", "metadata$n_model_complete")
model_fit <- read_csv_base("outputs/tables/05_nonspatial_model_fit.csv")
add("nonspatial_ols_geo_r2", one(model_fit, model_fit$model_id == "ols_log1p_geo", "r_squared", "OLS geo R2"), "outputs/tables/05_nonspatial_model_fit.csv", "model_id='ols_log1p_geo': r_squared")
add("nonspatial_ols_full_r2", one(model_fit, model_fit$model_id == "ols_log1p_full", "r_squared", "OLS full R2"), "outputs/tables/05_nonspatial_model_fit.csv", "model_id='ols_log1p_full': r_squared")
nested <- read_csv_base("outputs/tables/05_nonspatial_nested_comparison.csv")
add("nonspatial_ols_ses_delta_r2", one(nested, nested$comparison_id == "ols_log1p_SES_increment", "delta_fit_full_minus_geo", "OLS delta R2"), "outputs/tables/05_nonspatial_nested_comparison.csv", "ols_log1p_SES_increment: delta_fit_full_minus_geo")
add("nonspatial_ols_ses_delta_aic", one(nested, nested$comparison_id == "ols_log1p_SES_increment", "delta_aic_full_minus_geo", "OLS delta AIC"), "outputs/tables/05_nonspatial_nested_comparison.csv", "ols_log1p_SES_increment: delta_aic_full_minus_geo")
add("nonspatial_logit_geo_auc", one(model_fit, model_fit$model_id == "logit_geo", "auc", "logit geo AUC"), "outputs/tables/05_nonspatial_model_fit.csv", "model_id='logit_geo': auc")
add("nonspatial_logit_full_auc", one(model_fit, model_fit$model_id == "logit_full", "auc", "logit full AUC"), "outputs/tables/05_nonspatial_model_fit.csv", "model_id='logit_full': auc")
add("nonspatial_logit_ses_delta_aic", one(nested, nested$comparison_id == "logit_SES_increment", "delta_aic_full_minus_geo", "logit delta AIC"), "outputs/tables/05_nonspatial_nested_comparison.csv", "logit_SES_increment: delta_aic_full_minus_geo")
coefficients <- read_csv_base("outputs/tables/05_nonspatial_coefficients.csv")
add("nonspatial_full_ols_minority_beta", one(coefficients, coefficients$model_id == "ols_log1p_full" & coefficients$variable == "minority_rate", "estimate", "OLS minority"), "outputs/tables/05_nonspatial_coefficients.csv", "ols_log1p_full/minority_rate: estimate")
for (variable in c("minority_rate", "hispanic_rate", "median_hh_income")) {
  key_stub <- c(minority_rate = "minority", hispanic_rate = "hispanic", median_hh_income = "income")[[variable]]
  add(
    paste0("nonspatial_full_logit_", key_stub, "_or"),
    one(coefficients, coefficients$model_id == "logit_full" &
          coefficients$variable == variable, "odds_ratio", paste("logit", variable)),
    "outputs/tables/05_nonspatial_coefficients.csv",
    paste0("logit_full/", variable, ": odds_ratio")
  )
}

# Steps 5.3-5.4 -------------------------------------------------------------
spatial <- readRDS("data/analytic/05_spatial_models.rds")
add("spatial_model_complete_tracts", spatial$metadata$n_model, "data/analytic/05_spatial_models.rds", "metadata$n_model")
spatial_fit <- read_csv_base("outputs/tables/05_spatial_model_fit.csv")
add("spatial_ols_residual_moran_i", one(spatial_fit, spatial_fit$model_id == "ols_log1p_full_reference", "residual_moran_i", "spatial OLS Moran"), "outputs/tables/05_spatial_model_fit.csv", "ols_log1p_full_reference: residual_moran_i")
rao <- read_csv_base("outputs/tables/05_spatial_rao_score.csv")
add("spatial_adjusted_rao_error", one(rao, rao$model_id == "ols_log1p_full_reference" & rao$test == "adjRSerr", "statistic", "adjusted Rao error"), "outputs/tables/05_spatial_rao_score.csv", "ols_log1p_full_reference/adjRSerr: statistic")
add("spatial_adjusted_rao_lag", one(rao, rao$model_id == "ols_log1p_full_reference" & rao$test == "adjRSlag", "statistic", "adjusted Rao lag"), "outputs/tables/05_spatial_rao_score.csv", "ols_log1p_full_reference/adjRSlag: statistic")
for (model in c("ols_log1p_full_reference", "sar_lag_full", "sem_error_full")) {
  key_stub <- c(ols_log1p_full_reference = "ols", sar_lag_full = "sar", sem_error_full = "sem")[[model]]
  add(paste0("spatial_", key_stub, "_aic"), one(spatial_fit, spatial_fit$model_id == model, "aic", paste(model, "AIC")), "outputs/tables/05_spatial_model_fit.csv", paste0("model_id='", model, "': aic"))
}
parameters <- read_csv_base("outputs/tables/05_spatial_parameters.csv")
add("spatial_sar_rho", one(parameters, parameters$model_id == "sar_lag_full" & parameters$parameter == "rho", "estimate", "SAR rho"), "outputs/tables/05_spatial_parameters.csv", "sar_lag_full/rho: estimate")
add("spatial_sem_lambda", one(parameters, parameters$model_id == "sem_error_full" & parameters$parameter == "lambda", "estimate", "SEM lambda"), "outputs/tables/05_spatial_parameters.csv", "sem_error_full/lambda: estimate")
add("spatial_sar_residual_moran_i", one(spatial_fit, spatial_fit$model_id == "sar_lag_full", "residual_moran_i", "SAR Moran"), "outputs/tables/05_spatial_model_fit.csv", "sar_lag_full: residual_moran_i")
add("spatial_sem_residual_moran_i", one(spatial_fit, spatial_fit$model_id == "sem_error_full", "residual_moran_i", "SEM Moran"), "outputs/tables/05_spatial_model_fit.csv", "sem_error_full: residual_moran_i")

focus <- read_csv_base("outputs/tables/05_spec_sensitivity_focus_stability.csv")
focus_variables <- c(
  poverty = "poverty_rate", minority = "minority_rate",
  log_density = "log_population_density_km2", urban_overlap = "urban_overlap_share"
)
for (stub in names(focus_variables)) {
  variable <- focus_variables[[stub]]
  add(
    paste0("spec_sensitivity_spatial_plus_", stub, "_beta"),
    one(focus, focus$variable == variable, "spatial_plus_estimate", paste("Spatial+", variable)),
    "outputs/tables/05_spec_sensitivity_focus_stability.csv",
    paste0("variable='", variable, "': spatial_plus_estimate")
  )
}
spec_moran <- read_csv_base("outputs/tables/05_spec_sensitivity_residual_moran.csv")
add("spec_sensitivity_primary_residual_moran_i", one(spec_moran, spec_moran$model_id == "spatial_plus_k100", "moran_i", "Spatial+ k100 Moran"), "outputs/tables/05_spec_sensitivity_residual_moran.csv", "spatial_plus_k100: moran_i")
spec_k <- read_csv_base("outputs/tables/05_spec_sensitivity_k_check.csv")
add("spec_sensitivity_primary_outcome_k_index", one(spec_k, spec_k$model_id == "spatial_plus_k100" & spec_k$stage == "stage2_outcome", "k_index", "Spatial+ k100 k-index"), "outputs/tables/05_spec_sensitivity_k_check.csv", "spatial_plus_k100/stage2_outcome: k_index")
add("spec_sensitivity_expanded_residual_moran_i", one(spec_moran, spec_moran$model_id == "spatial_plus_k250", "moran_i", "Spatial+ k250 Moran"), "outputs/tables/05_spec_sensitivity_residual_moran.csv", "spatial_plus_k250: moran_i")
add("spec_sensitivity_expanded_outcome_k_index", one(spec_k, spec_k$model_id == "spatial_plus_k250" & spec_k$stage == "stage2_outcome", "k_index", "Spatial+ k250 k-index"), "outputs/tables/05_spec_sensitivity_k_check.csv", "spatial_plus_k250/stage2_outcome: k_index")
add("spec_sensitivity_expanded_stage1_flag_count", sum(spec_k$basis_k == 250 & spec_k$stage == "stage1_predictor_residualization" & spec_k$basis_adequacy_flag %in% c("basis_caution_signal", "basis_inadequacy_signal")), "outputs/tables/05_spec_sensitivity_k_check.csv", "count k=250 stage1 rows flagged basis_caution_signal or basis_inadequacy_signal")

# The selectors above must reconstruct exactly the 109 frozen keys -- no more,
# no fewer, no duplicates. Then reorder to the spec's canonical row order and
# serialize each value to its frozen decimal precision so the bytes can match.
mapping <- do.call(rbind, rebuilt_rows)
if (nrow(mapping) != 109L || anyDuplicated(mapping$key) ||
    !setequal(mapping$key, spec$key)) {
  stop("Canonical rebuild mapping must cover exactly 109 unique frozen keys.",
       call. = FALSE)
}
mapping <- mapping[match(spec$key, mapping$key), , drop = FALSE]

format_value <- function(value, digits) {
  formatC(value, format = "f", digits = digits, big.mark = "", decimal.mark = ".")
}
serialized_values <- mapply(
  format_value, mapping$rebuilt_numeric, spec$value_decimal_digits,
  USE.NAMES = FALSE
)
rebuilt <- tibble::tibble(
  key = spec$key,
  value = serialized_values,
  unit = spec$unit,
  source_script = spec$source_script,
  computed_at = spec$computed_at,
  note = spec$note
)

rebuilt_lines <- c(
  "key,value,unit,source_script,computed_at,note",
  paste(
    spec$key, serialized_values, spec$unit_csv_token,
    spec$source_script_csv_token, spec$computed_at_csv_token,
    spec$note_csv_token, sep = ","
  )
)
atomic_write_lines(rebuilt_lines, REBUILT_PATH)
mapping$order <- spec$order
mapping$value_decimal_digits <- spec$value_decimal_digits
mapping$serialized_value <- serialized_values
mapping <- mapping[, c(
  "order", "key", "canonical_source_artifact", "extraction_rule",
  "source_sha256", "rebuilt_numeric", "value_decimal_digits",
  "serialized_value"
)]
atomic_write_csv(mapping, MAP_PATH)

# Decision point. If a registry already exists, the rebuilt file must hash-match
# it exactly; a mismatch is a hard failure and the existing frozen file is never
# touched. If no registry exists yet, install the freshly reconstructed one.
rebuilt_sha <- sha256_file(REBUILT_PATH)
if (file.exists(KEY_PATH)) {
  existing_sha <- sha256_file(KEY_PATH)
  if (!identical(existing_sha, rebuilt_sha)) {
    stop(
      "Rebuilt registry differs from the frozen registry. Existing file was not touched; inspect ",
      REBUILT_PATH, call. = FALSE
    )
  }
  action <- "validated_existing_registry_preserved"
} else {
  if (!file.copy(REBUILT_PATH, KEY_PATH, overwrite = FALSE)) {
    stop("Could not install reconstructed key registry.", call. = FALSE)
  }
  if (!identical(sha256_file(KEY_PATH), rebuilt_sha)) {
    stop("Installed registry hash differs from reconstructed registry.", call. = FALSE)
  }
  action <- "installed_missing_registry_from_canonical_sources"
}

cat(sprintf(
  "Key registry rebuild complete: mapping=109/109; exact SHA-256=%s; action=%s.\n",
  rebuilt_sha, action
))
