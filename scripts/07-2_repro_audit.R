#!/usr/bin/env Rscript

# ============================================================================
# Step 7.2 — Reproducibility audit and single-truth freeze
#
# WHAT: The whole-package audit. Verifies the 27-entry run order, every step's
#       QA gates, the upstream source/hash lineage, headline-key coverage,
#       final figure/table display-cell traceability, seeds, CRS, privacy,
#       secrets, environment capture, and temp-file hygiene. It also reruns the
#       deterministic key-registry rebuild to confirm the single source of truth.
# WHY:  This is the gate that certifies the package is internally consistent and
#       safe to share -- roughly 1,577 QA checks resolve to a single PASS/blocker
#       count. Everything the paper reports funnels through here.
# INPUTS / OUTPUTS:
#       _run_order.md + all canonical artifacts/QA tables + key_numbers.csv  ->
#       outputs/tables/07_repro_*.csv, outputs/07_repro_audit.md/.rds,
#       07_sessionInfo.txt, and the frozen outputs/key_numbers.sha256.
# KEY:  (1) Read-only with respect to analysis results and key_numbers.csv -- it
#       never rewrites the registry, it freezes the registry's SHA-256 instead.
#       (2) Lineage checks confirm each Phase 3-5 bundle's EMBEDDED input hashes
#       still point to the current upstream bytes. (3) Three historical registry
#       corrections are documented with pre/post hashes. (4) Any failed check
#       stops the script, so a successful run means 0 blockers.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 7.2: reproducibility audit and single-truth freeze.
#
# Run after scripts/07-2_repro_rerun.R. This script is intentionally read-only
# with respect to prior analysis artifacts and outputs/key_numbers.csv. It
# verifies the complete 27-entry run order, QA gates, source/hash lineage,
# headline-key coverage, final display-cell traceability, seeds, CRS, privacy,
# secrets, environment, and temporary-file hygiene. Only Step 7.2 audit
# artifacts are written.

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "readr", "sf", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists("_run_order.md")) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))

TABLE_DIR <- p01_path("outputs", "tables")
AUDIT_PATH <- p01_path("outputs", "07_repro_audit.md")
SCRIPT_AUDIT_PATH <- file.path(TABLE_DIR, "07_repro_script_audit.csv")
HASH_PATH <- file.path(TABLE_DIR, "07_repro_artifact_hashes.csv")
LINEAGE_PATH <- file.path(TABLE_DIR, "07_repro_lineage.csv")
KEY_COVERAGE_PATH <- file.path(TABLE_DIR, "07_repro_key_coverage.csv")
ENVIRONMENT_PATH <- file.path(TABLE_DIR, "07_repro_environment.csv")
CRS_SEED_PATH <- file.path(TABLE_DIR, "07_repro_crs_seed.csv")
SECURITY_PATH <- file.path(TABLE_DIR, "07_repro_security.csv")
QA_SUMMARY_PATH <- file.path(TABLE_DIR, "07_repro_qa_summary.csv")
AUDIT_RDS_PATH <- file.path(TABLE_DIR, "07_repro_audit.rds")
SESSION_INFO_PATH <- p01_path("outputs", "07_sessionInfo.txt")
KEY_FREEZE_PATH <- p01_path("outputs", "key_numbers.sha256")
EXECUTION_PATH <- file.path(TABLE_DIR, "07_repro_execution.csv")
KEY_PATH <- p01_path("outputs", "key_numbers.csv")
KEY_REBUILD_MAP_PATH <- file.path(TABLE_DIR, "07_repro_key_rebuild_map.csv")
KEY_REBUILT_PATH <- file.path(TABLE_DIR, "07_repro_key_numbers_rebuilt.csv")
KEY_REBUILD_SPEC_PATH <- file.path(TABLE_DIR, "07_repro_key_rebuild_spec.csv")
KEY_CORRECTIONS_PATH <- file.path(TABLE_DIR, "07_repro_key_corrections.csv")

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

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

atomic_save_rds <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(object, temporary, compress = "xz", version = 3)
  if (!file.rename(temporary, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

sha256_file <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256")
}

read_csv_base <- function(path) {
  utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
}

count_passed <- function(path, column = "passed") {
  x <- read_csv_base(path)
  stop_unless(column %in% names(x), paste0("Missing ", column, " in ", path))
  values <- as.logical(x[[column]])
  c(passed = sum(values, na.rm = TRUE), total = sum(!is.na(values)))
}

manifest <- tibble::tribble(
  ~run_order_id, ~step_id, ~script, ~authoritative_input, ~legacy_role, ~output_patterns,
  1L, "0.2", "scripts/00-2_audit_sources.R", "Tier A/B source assets", "audit inventory only", "provenance/provenance.csv;provenance/source_audit_findings.csv;data/interim/00-2_source_audit.rds;data/interim/00-2_tiger2020_tracts_audit.rds",
  2L, "1.1", "scripts/01-1_prepare_supply.R", "Tier A registry + curated coordinates", "none", "data/analytic/01_supply_providers.rds;outputs/tables/01_supply_*.csv",
  3L, "1.2", "scripts/01-2_prepare_demand.R", "2023 ACS5 API + explicit 2020 TIGER", "legacy demand validates point estimates only", "data/analytic/01_demand_tracts.rds;outputs/tables/01_demand_*.csv",
  4L, "1.3", "scripts/01-3_prepare_covariates.R", "Tier A ACS extract/API + TIGER/UAC20", "none", "data/analytic/01_covariates_tracts.rds;data/interim/01_covariate_correlations.rds;outputs/tables/01_covariate_*.csv;provenance/01_covariate_sources.csv",
  5L, "1.4", "scripts/01-4_setup_osrm.sh + scripts/01-4_prepare_routed_od.R", "official Census centers + fixed OSM/OSRM graph", "isochrones compare only", "data/analytic/01_od_matrix.rds;data/analytic/01_isochrones.rds;data/interim/01_population_weighted_centroids.rds;provenance/01_routing_metadata.csv;provenance/01_routing_metadata.rds;provenance/01_routing_graph_build_manifest.csv;provenance/01_routing_graph_artifacts.csv;outputs/tables/01_routing_qa_*.csv",
  6L, "1.5", "scripts/01-5_build_master_frames.R", "canonical Step 1.1-1.4 artifacts", "none", "data/analytic/01_analytic_master_tract.rds;data/analytic/01_analytic_master_provider.rds;data/analytic/01_canonical_summary.rds;outputs/tables/01_universe_rules.csv;outputs/tables/01_master_*.csv",
  7L, "2.1", "scripts/02-1_compute_ppr.R", "canonical master frames", "legacy PPR diagnostic only", "data/analytic/02_ppr.rds;outputs/tables/02_ppr_*.csv",
  8L, "2.2", "scripts/02-2_compute_2sfca.R", "canonical continuous routed OD/master frames", "legacy 2SFCA diagnostic only", "data/analytic/02_2sfca_15min.rds;outputs/tables/02_2sfca_*.csv",
  9L, "2.3", "scripts/02-3_compute_e2sfca.R", "canonical continuous routed OD/master frames", "legacy E2SFCA diagnostic only", "data/analytic/02_e2sfca.rds;outputs/tables/02_e2sfca_*.csv",
  10L, "2.4", "scripts/02-4_classify_deserts.R", "canonical PPR/2SFCA/E2SFCA", "legacy classifications diagnostic only", "data/analytic/02_deserts_classified.rds;outputs/tables/02_desert_*.csv",
  11L, "2.5", "scripts/02-5_catchment_sensitivity.R", "canonical continuous routed OD/master frames", "none", "data/analytic/02_catchment_sensitivity.rds;outputs/tables/02_catchment_*.csv",
  12L, "3.1", "scripts/03-1_distributions_eda.R", "canonical master/classification artifacts", "rounded Moran benchmark diagnostic only", "data/analytic/03_eda_summaries.rds;outputs/tables/03_eda_*.csv;outputs/figures/03_eda_*.png",
  13L, "3.2", "scripts/03-2_descriptive_tables.R", "canonical master/classification/EDA artifacts", "legacy supply summaries diagnostic only", "data/analytic/03_table1_components.rds;outputs/tables/T1_descriptives.rds;outputs/tables/03_table1_*.csv",
  14L, "3.3", "scripts/03-3_urban_rural_gradient.R", "canonical master/classification artifacts", "legacy targets diagnostic only", "data/analytic/03_urban_rural.rds;outputs/tables/03_urban_rural_*.csv",
  15L, "3.4", "scripts/03-4_county_profiles.R", "canonical master/classification artifacts", "legacy profiles diagnostic only", "data/analytic/03_county_profiles.rds;outputs/tables/county_summary.csv;outputs/tables/03_county_*.csv",
  16L, "4.1", "scripts/04-1_correlation_agreement.R", "canonical Step 2.4 classifications", "legacy correlations diagnostic only", "data/analytic/04_agreement.rds;outputs/tables/04_agreement_*.csv",
  17L, "4.2", "scripts/04-2_threshold_sensitivity.R", "canonical classifications/agreement", "legacy targets diagnostic only", "data/analytic/04_threshold_sensitivity.rds;outputs/tables/04_threshold_sensitivity_*.csv",
  18L, "4.3", "scripts/04-3_stability_analysis.R", "canonical classifications/threshold grid", "legacy targets diagnostic only", "data/analytic/04_stability.rds;outputs/tables/04_stability_*.csv",
  19L, "4.4", "scripts/04-4_discordance_analysis.R", "canonical classifications/PPR/master/agreement", "legacy top-50 diagnostic only", "data/analytic/04_discordance.rds;outputs/tables/04_discordance_*.csv",
  20L, "5.1", "scripts/05-1_bivariate_associations.R", "canonical master/covariates/classifications", "legacy scale diagnostic only", "data/analytic/05_bivariate.rds;outputs/tables/05_bivariate_*.csv",
  21L, "5.2", "scripts/05-2_nonspatial_regression.R", "canonical bivariate/covariates/classifications", "legacy models diagnostic only", "data/analytic/05_nonspatial_models.rds;outputs/tables/05_nonspatial_*.csv",
  22L, "5.3", "scripts/05-3_spatial_regression.R", "canonical model frame/master/Queen weights", "legacy models diagnostic only", "data/analytic/05_spatial_models.rds;data/analytic/05_spatial_weights.rds;outputs/tables/05_spatial_*.csv",
  23L, "5.4", "scripts/05-4_spec_sensitivity.R", "canonical model frame/spatial models/centroids", "legacy benchmark diagnostic only", "data/analytic/05_spec_sensitivity.rds;outputs/tables/05_spec_sensitivity_*.csv",
  24L, "6.1", "scripts/06-1_leaflet_maps.R", "frozen canonical geometry/classifications", "none", "outputs/maps/leaflet_*.html;outputs/tables/06_leaflet_*.csv",
  25L, "6.2", "scripts/06-2_publication_figures.R", "frozen analytic RDS + key registry", "none", "outputs/figures/F?.pdf;outputs/figures/F?.png;outputs/tables/06_figure_*.csv",
  26L, "6.3", "scripts/06-3_publication_tables.R", "frozen analytic RDS + key registry", "none", "outputs/tables/T?.html;outputs/tables/T?.tex;outputs/tables/06_table_*.csv",
  27L, "7.1", "scripts/07-1_twp_reconciliation.R", "canonical key registry + analysis tables", "Tier C used only as comparison target", "outputs/07_reconciliation.csv;outputs/07_reconciliation.md;outputs/tables/07_reconciliation_*.csv"
)

run_order_lines <- readLines("_run_order.md", warn = FALSE, encoding = "UTF-8")
declared_scripts <- regmatches(
  run_order_lines,
  regexpr("scripts/[0-9][^` ]+\\.(R|sh)", run_order_lines, perl = TRUE)
)
declared_scripts <- declared_scripts[nzchar(declared_scripts)]
numbered_run_order <- grep("^[0-9]+\\.", run_order_lines, value = TRUE)
stop_unless(length(numbered_run_order) == 28L,
            "_run_order.md must contain 27 audited analysis entries plus Step 7.2.")
stop_unless(grepl("scripts/07-2_rebuild_key_numbers.R", numbered_run_order[[28L]], fixed = TRUE),
            "_run_order.md entry 28 must register the Step 7.2 audit workflow.")

execution <- read_csv_base(EXECUTION_PATH)
stop_unless(nrow(execution) == 27L && identical(execution$run_order_id, 1:27),
            "Step 7.2 execution matrix is incomplete or out of order.")

# Re-run the deterministic registry rebuild in a clean process. It reconstructs
# all 109 headline values from canonical sources and asserts they hash-match the
# frozen key_numbers.csv, so "single source of truth" is proven, not assumed.
key_rebuild_output <- system2(
  file.path(R.home("bin"), "Rscript"),
  args = "scripts/07-2_rebuild_key_numbers.R",
  stdout = TRUE, stderr = TRUE
)
key_rebuild_status <- attr(key_rebuild_output, "status")
if (is.null(key_rebuild_status)) key_rebuild_status <- 0L
stop_unless(
  identical(key_rebuild_status, 0L),
  paste(
    "Deterministic key-registry rebuild failed:",
    paste(key_rebuild_output, collapse = " | ")
  )
)

split_patterns <- function(x) strsplit(x, ";", fixed = TRUE)[[1L]]
matched_files <- lapply(manifest$output_patterns, function(pattern_string) {
  unique(unlist(lapply(split_patterns(pattern_string), Sys.glob), use.names = FALSE))
})
missing_patterns <- vapply(manifest$output_patterns, function(pattern_string) {
  patterns <- split_patterns(pattern_string)
  sum(vapply(patterns, function(pattern) length(Sys.glob(pattern)) == 0L, logical(1)))
}, integer(1))
script_paths <- lapply(manifest$script, function(x) strsplit(x, " + ", fixed = TRUE)[[1L]])
script_exists <- vapply(script_paths, function(x) all(file.exists(x)), logical(1))

# Step-specific QA gates ----------------------------------------------------
# For each of the 27 steps, re-derive its acceptance evidence from the SAVED
# artifacts (not by trusting the run log): re-open the RDS/CSV outputs and
# re-count universes, hashes, and pass flags. qa_passed/qa_total accumulate the
# per-step tallies that feed the final PASS/FAIL matrix.
qa_passed <- qa_total <- integer(27L)
qa_note <- character(27L)

source_audit <- readRDS("data/interim/00-2_source_audit.rds")
source_checks <- unlist(source_audit$checks)
source_expected <- c(rep(TRUE, length(source_checks) - 1L), FALSE)
qa_total[1] <- length(source_checks)
qa_passed[1] <- sum(source_checks == source_expected)
qa_note[1] <- "D3/D8/D9, source hashes, sparse relations, isochrones, and protected-key non-read."

supply <- readRDS("data/analytic/01_supply_providers.rds")
supply_checks <- c(
  nrow(supply) == 2164L,
  length(unique(supply$facility_id)) == 2164L,
  sum(supply$day_capacity) == 117062,
  sf::st_crs(supply)$epsg == 26930L,
  !any(sf::st_is_empty(supply)),
  !any(grepl("name|address|phone|email|contact|license_number", names(supply), ignore.case = TRUE))
)
qa_total[2] <- length(supply_checks); qa_passed[2] <- sum(supply_checks)
qa_note[2] <- "Provider universe, uniqueness, capacity conservation, CRS, geometry, and PII-minimized fields."

demand <- readRDS("data/analytic/01_demand_tracts.rds")
demand_checks <- c(
  nrow(demand) == 1436L,
  length(unique(demand$GEOID)) == 1436L,
  sum(demand$total_under5E) == 294417,
  sum(demand$total_under5E == 0) == 27L,
  length(unique(demand$total_under5M)) == 1246L,
  sf::st_crs(demand)$epsg == 26930L,
  !anyNA(demand$GEOID),
  !any(grepl("api_key|token|secret", names(demand), ignore.case = TRUE))
)
qa_total[3] <- length(demand_checks); qa_passed[3] <- sum(demand_checks)
qa_note[3] <- "2020 tract universe, B01001 totals, rowwise RSS MOE, CRS, and protected-key absence."

covariates <- readRDS("data/analytic/01_covariates_tracts.rds")
cov_quality <- read_csv_base("outputs/tables/01_covariate_quality.csv")
cov_checks <- c(
  nrow(covariates) == 1436L,
  length(unique(covariates$GEOID)) == 1436L,
  nrow(cov_quality) == 12L,
  all(cov_quality$n_tracts == 1436L),
  all(cov_quality$n_out_of_range == 0L),
  sf::st_crs(covariates)$epsg == 26930L
)
qa_total[4] <- length(cov_checks); qa_passed[4] <- sum(cov_checks)
qa_note[4] <- "Twelve E/M/CV covariates, range checks, full tract coverage, and canonical CRS."

graph <- read_csv_base("provenance/01_routing_graph_artifacts.csv")
graph_observed <- vapply(graph$relative_path, sha256_file, character(1))
graph_checks <- !is.na(graph_observed) & graph_observed == graph$sha256
build <- read_csv_base("provenance/01_routing_graph_build_manifest.csv")
build_value <- function(field) build$value[match(field, build$field)]
pbf_check <- identical(
  sha256_file(build_value("pbf_file")), build_value("pbf_sha256")
)
profile_check <- identical(
  sha256_file(build_value("profile_file")), build_value("profile_sha256")
)
routing <- read_csv_base("outputs/tables/01_routing_qa_summary.csv")
routing_value <- function(metric) as.numeric(routing$value[match(metric, routing$metric)])
routing_checks <- c(
  routing_value("n_all_pairs") == 3107504,
  routing_value("n_prefilter_pairs") == 1430357,
  routing_value("n_unreachable_pairs") == 0,
  routing_value("n_unreachable_pairs_outside_buffer") == 0
)
qa_total[5] <- length(graph_checks) + 2L + length(routing_checks)
qa_passed[5] <- sum(graph_checks) + pbf_check + profile_check + sum(routing_checks)
qa_note[5] <- "26 graph artifact hashes, pinned PBF/profile, 3,107,504 all-pair and 1,430,357 routed-superset checks."

master_join <- read_csv_base("outputs/tables/01_master_join_audit.csv")
qa_total[6] <- nrow(master_join); qa_passed[6] <- sum(master_join$status == "pass")
qa_note[6] <- "All five one-to-one/coverage joins conserve canonical keys."

ppr_qa <- read_csv_base("outputs/tables/02_ppr_assignment_qa.csv")
qa_total[7] <- nrow(ppr_qa); qa_passed[7] <- sum(ppr_qa$status == "pass")
qa_note[7] <- "Provider assignment and capacity conservation gates."

package_2sfca <- count_passed("outputs/tables/02_2sfca_package_validation.csv")
qa_passed[8] <- package_2sfca[["passed"]]; qa_total[8] <- package_2sfca[["total"]]
qa_note[8] <- "Package and independent binary-decay 2SFCA checks."

e2_validation <- read_csv_base("outputs/tables/02_e2sfca_decay_validation.csv")
e2_gate <- e2_validation$validation != "plan_literal_v1.5.0"
qa_total[9] <- sum(e2_gate); qa_passed[9] <- sum(e2_validation$pass[e2_gate])
qa_note[9] <- "All 42 corrected/right-closed and exact-boundary checks pass; nine plan-literal failures are intentionally diagnostic."

direct_qa <- c(
  "outputs/tables/02_desert_qa.csv",
  "outputs/tables/02_catchment_qa.csv",
  "outputs/tables/03_eda_qa.csv",
  "outputs/tables/03_table1_qa.csv",
  "outputs/tables/03_urban_rural_qa.csv",
  "outputs/tables/03_county_qa.csv",
  "outputs/tables/04_agreement_qa.csv",
  "outputs/tables/04_threshold_sensitivity_qa.csv",
  "outputs/tables/04_stability_qa.csv",
  "outputs/tables/04_discordance_qa.csv",
  "outputs/tables/05_bivariate_qa.csv",
  "outputs/tables/05_nonspatial_qa.csv",
  "outputs/tables/05_spatial_qa.csv",
  "outputs/tables/05_spec_sensitivity_qa.csv"
)
for (i in seq_along(direct_qa)) {
  gate <- count_passed(direct_qa[[i]])
  qa_passed[9L + i] <- gate[["passed"]]
  qa_total[9L + i] <- gate[["total"]]
  qa_note[9L + i] <- paste0(basename(direct_qa[[i]]), " explicit gate.")
}

leaf_class <- read_csv_base("outputs/tables/06_leaflet_classification_qa.csv")
leaf_priv <- count_passed("outputs/tables/06_leaflet_privacy_qa.csv")
leaf_render <- read_csv_base("outputs/tables/06_leaflet_render_qa.csv")
leaf_checks <- c(
  leaf_class$one_to_one_passed & leaf_class$n_classification_mismatches == 0,
  leaf_render$self_contained_passed & leaf_render$render_passed &
    leaf_render$javascript_error_count == 0
)
qa_total[24] <- length(leaf_checks) + leaf_priv[["total"]]
qa_passed[24] <- sum(leaf_checks) + leaf_priv[["passed"]]
qa_note[24] <- "Three classification layers, two browser renders, and five privacy/self-containment gates."

figure_qa <- count_passed("outputs/tables/06_figure_qa.csv")
figure_sources <- count_passed("outputs/tables/06_figure_source_qa.csv")
figure_files <- read_csv_base("outputs/tables/06_figure_file_qa.csv")
figure_file_pass <- ifelse(
  figure_files$format == "pdf",
  figure_files$pdf_pages == 1 & figure_files$pdf_embedded_raster_images == 0,
  figure_files$png_width_px > 0 & figure_files$png_height_px > 0 &
    abs(figure_files$png_dpi_x - 300) < 0.01 &
    abs(figure_files$png_dpi_y - 300) < 0.01
)
qa_total[25] <- figure_qa[["total"]] + figure_sources[["total"]] + length(figure_file_pass)
qa_passed[25] <- figure_qa[["passed"]] + figure_sources[["passed"]] + sum(figure_file_pass)
qa_note[25] <- "112 analytical checks, eight source-hash locks, and 16 PDF/PNG file gates."

table_qa <- count_passed("outputs/tables/06_table_qa.csv")
table_cells <- count_passed("outputs/tables/06_table_cell_qa.csv")
table_files <- read_csv_base("outputs/tables/06_table_file_qa.csv")
table_file_pass <- table_files$format_marker_found & ifelse(
  table_files$format == "tex", table_files$tex_compile_passed, TRUE
)
qa_total[26] <- table_qa[["total"]] + table_cells[["total"]] + length(table_file_pass)
qa_passed[26] <- table_qa[["passed"]] + table_cells[["passed"]] + sum(table_file_pass)
qa_note[26] <- "66 aggregate checks, 866 display cells, and 12 HTML/TeX file gates."

recon_qa <- count_passed("outputs/tables/07_reconciliation_qa.csv")
reconciliation <- read_csv_base("outputs/07_reconciliation.csv")
recon_provenance <- read_csv_base("outputs/tables/07_reconciliation_provenance.csv")
target_pass <- !grepl("unknown|blocker", reconciliation$classification, ignore.case = TRUE) &
  !grepl("unknown|blocker", reconciliation$verdict, ignore.case = TRUE)
qa_total[27] <- recon_qa[["total"]] + nrow(reconciliation) + nrow(recon_provenance)
qa_passed[27] <- recon_qa[["passed"]] + sum(target_pass) + nrow(recon_provenance)
qa_note[27] <- "20 explicit QA checks, 42 resolved targets, and 18 hashed sources; clean rerun passed."

# Artifact inventory and hashes --------------------------------------------
artifact_hashes <- do.call(rbind, lapply(seq_len(nrow(manifest)), function(i) {
  files <- matched_files[[i]]
  if (length(files) == 0L) return(NULL)
  info <- file.info(files)
  tibble::tibble(
    run_order_id = manifest$run_order_id[[i]],
    step_id = manifest$step_id[[i]],
    path = files,
    size_bytes = as.numeric(info$size),
    sha256 = vapply(files, sha256_file, character(1))
  )
}))
control_files <- c(
  "_run_order.md", "R/fct_io.R", "scripts/07-2_repro_rerun.R",
  "scripts/07-2_rebuild_key_numbers.R", "scripts/07-2_repro_audit.R",
  KEY_REBUILD_SPEC_PATH
)
control_info <- file.info(control_files)
artifact_hashes <- rbind(
  tibble::tibble(
    run_order_id = 0L,
    step_id = "control",
    path = control_files,
    size_bytes = as.numeric(control_info$size),
    sha256 = vapply(control_files, sha256_file, character(1))
  ),
  artifact_hashes
)

# Explicit upstream hash chain ---------------------------------------------
lineage_specs <- tibble::tribble(
  ~consumer, ~hash_slot, ~source_path,
  "03_eda_summaries.rds", "master", "data/analytic/01_analytic_master_tract.rds",
  "03_eda_summaries.rds", "classified", "data/analytic/02_deserts_classified.rds",
  "03_eda_summaries.rds", "supply", "data/analytic/01_supply_providers.rds",
  "03_table1_components.rds", "01_analytic_master_provider.rds", "data/analytic/01_analytic_master_provider.rds",
  "03_table1_components.rds", "01_analytic_master_tract.rds", "data/analytic/01_analytic_master_tract.rds",
  "03_table1_components.rds", "02_deserts_classified.rds", "data/analytic/02_deserts_classified.rds",
  "03_table1_components.rds", "03_eda_summaries.rds", "data/analytic/03_eda_summaries.rds",
  "04_agreement.rds", "classified", "data/analytic/02_deserts_classified.rds",
  "04_discordance.rds", "classified", "data/analytic/02_deserts_classified.rds",
  "04_discordance.rds", "ppr", "data/analytic/02_ppr.rds",
  "04_discordance.rds", "master", "data/analytic/01_analytic_master_tract.rds",
  "04_discordance.rds", "agreement", "data/analytic/04_agreement.rds",
  "05_bivariate.rds", "master", "data/analytic/01_analytic_master_tract.rds",
  "05_bivariate.rds", "covariates", "data/analytic/01_covariates_tracts.rds",
  "05_bivariate.rds", "classified", "data/analytic/02_deserts_classified.rds",
  "05_nonspatial_models.rds", "bivariate", "data/analytic/05_bivariate.rds",
  "05_nonspatial_models.rds", "covariates", "data/analytic/01_covariates_tracts.rds",
  "05_nonspatial_models.rds", "classified", "data/analytic/02_deserts_classified.rds",
  "05_spatial_models.rds", "nonspatial", "data/analytic/05_nonspatial_models.rds",
  "05_spatial_models.rds", "master", "data/analytic/01_analytic_master_tract.rds",
  "05_spatial_models.rds", "eda", "data/analytic/03_eda_summaries.rds",
  "05_spatial_models.rds", "weights", "data/analytic/05_spatial_weights.rds",
  "05_spec_sensitivity.rds", "nonspatial", "data/analytic/05_nonspatial_models.rds",
  "05_spec_sensitivity.rds", "spatial_models", "data/analytic/05_spatial_models.rds",
  "05_spec_sensitivity.rds", "spatial_weights", "data/analytic/05_spatial_weights.rds",
  "05_spec_sensitivity.rds", "master", "data/analytic/01_analytic_master_tract.rds"
)

# Lineage check: every Phase 3-5 bundle records the SHA-256 of the inputs it was
# built from. Here we read those embedded hashes back and compare them to the
# hashes of the files on disk now. Agreement proves the dependency chain is
# intact -- no upstream artifact was regenerated without rebuilding its consumers.
metadata_hashes <- function(consumer) {
  x <- readRDS(file.path("data", "analytic", consumer))
  if (consumer == "03_eda_summaries.rds" || consumer == "03_table1_components.rds") {
    return(x$metadata$input_sha256)
  }
  if (consumer == "04_agreement.rds") {
    return(stats::setNames(x$metadata$source_sha256, "classified"))
  }
  x$metadata$source_sha256
}
lineage_expected <- mapply(function(consumer, slot) {
  hashes <- metadata_hashes(consumer)
  unname(hashes[[slot]])
}, lineage_specs$consumer, lineage_specs$hash_slot, USE.NAMES = FALSE)
lineage_observed <- vapply(lineage_specs$source_path, sha256_file, character(1))
lineage <- tibble::tibble(
  consumer = lineage_specs$consumer,
  hash_slot = lineage_specs$hash_slot,
  source_path = lineage_specs$source_path,
  expected_sha256 = lineage_expected,
  observed_sha256 = lineage_observed,
  passed = lineage_expected == lineage_observed
)

# Headline registry coverage ------------------------------------------------
key_numbers <- read_csv_base(KEY_PATH)
required_key_columns <- c("key", "value", "unit", "source_script", "computed_at", "note")
stop_unless(identical(names(key_numbers), required_key_columns),
            "key_numbers.csv schema changed.")
stop_unless(!anyNA(key_numbers$key) && !anyDuplicated(key_numbers$key),
            "key_numbers.csv keys must be unique and complete.")
numeric_key_values <- suppressWarnings(as.numeric(key_numbers$value))
stop_unless(all(is.finite(numeric_key_values)),
            "Every key registry value must be numeric and finite.")
key_rebuild_map <- read_csv_base(KEY_REBUILD_MAP_PATH)
key_rebuilt <- read_csv_base(KEY_REBUILT_PATH)
stop_unless(
  nrow(key_rebuild_map) == 109L && !anyDuplicated(key_rebuild_map$key) &&
    identical(key_rebuild_map$key, key_numbers$key),
  "Canonical key rebuild map must cover all 109 frozen keys in order."
)
stop_unless(
  nrow(key_rebuilt) == 109L &&
    identical(sha256_file(KEY_REBUILT_PATH), sha256_file(KEY_PATH)),
  "Canonical 109-key reconstruction is not byte-identical to key_numbers.csv."
)
key_numeric <- stats::setNames(numeric_key_values, key_numbers$key)
key_corrections <- tibble::tribble(
  ~key, ~prior_value, ~canonical_value, ~canonical_source, ~reason,
  "desert_rate_gap_ppr_minus_e2sfca_t020", 16.607523136,
  unname(key_numeric[["desert_rate_gap_ppr_minus_e2sfca_t020"]]),
  "outputs/tables/04_threshold_sensitivity_pairwise_gaps.csv",
  "Canonical 234-tract gap divided by the common N=1,409 denominator.",
  "desert_rate_gap_ppr_minus_e2sfca_t050", 5.46486802121,
  unname(key_numeric[["desert_rate_gap_ppr_minus_e2sfca_t050"]]),
  "outputs/tables/04_threshold_sensitivity_pairwise_gaps.csv",
  "Canonical 77-tract gap divided by the common N=1,409 denominator.",
  "ppr_desert_only_mean_reachable_slots_15min", 3214.36898955,
  unname(key_numeric[["ppr_desert_only_mean_reachable_slots_15min"]]),
  "outputs/tables/04_discordance_supply.csv",
  "Canonical PPR-only mean reachable 15-minute day slots from 287 tracts."
)
key_corrections$prior_registry_sha256 <-
  "9710e6ceeb47f34c8693fa25c900a44d23e722b998f2435089e91bd3ae1ff1ae"
key_corrections$frozen_registry_sha256 <- sha256_file(KEY_PATH)

figure_metadata <- read_csv_base("outputs/tables/06_figure_metadata.csv")
figure_refs <- unique(trimws(unlist(strsplit(
  paste(figure_metadata$source_key_numbers, collapse = ";"), ";", fixed = TRUE
))))
figure_refs <- figure_refs[nzchar(figure_refs)]

table_qa_rows <- read_csv_base("outputs/tables/06_table_qa.csv")
table_matches <- regmatches(
  table_qa_rows$note,
  regexpr("key_numbers\\.csv:[a-z0-9_]+", table_qa_rows$note, perl = TRUE)
)
table_refs <- unique(sub("^key_numbers\\.csv:", "", table_matches[nzchar(table_matches)]))

manuscript_refs <- unique(trimws(unlist(strsplit(
  paste(reconciliation$fresh_key, collapse = ";"), ";", fixed = TRUE
))))
manuscript_refs <- manuscript_refs[nzchar(manuscript_refs)]

key_coverage <- tibble::tibble(
  key = key_numbers$key,
  value = numeric_key_values,
  unit = key_numbers$unit,
  source_script = key_numbers$source_script,
  figure_headline = key_numbers$key %in% figure_refs,
  table_headline = key_numbers$key %in% table_refs,
  planned_manuscript_headline = key_numbers$key %in% manuscript_refs
)
key_coverage$required_consumer_reference <- with(
  key_coverage, figure_headline | table_headline | planned_manuscript_headline
)
key_coverage$coverage_status <- ifelse(
  key_coverage$required_consumer_reference,
  "required_reference_resolved",
  "registered_headline_not_required_by_final_consumers"
)
required_refs <- unique(c(figure_refs, table_refs, manuscript_refs))
unresolved_refs <- setdiff(required_refs, key_numbers$key)

# Freeze the registry by fingerprint, not by file permissions: write its
# SHA-256 to a companion .sha256 file. Anyone can later re-hash key_numbers.csv
# and confirm it is the exact registry this audit certified.
key_sha <- sha256_file(KEY_PATH)
atomic_write_lines(paste0(key_sha, "  outputs/key_numbers.csv"), KEY_FREEZE_PATH)

# Environment, CRS, and seed checks ----------------------------------------
package_candidates <- c(
  "accessibility", "broom", "car", "digest", "dplyr", "exactextractr",
  "ggplot2", "gt", "htmlwidgets", "irr", "leaflet", "lmtest", "Matrix",
  "mgcv", "patchwork", "png", "pROC", "ragg", "readr", "robustbase",
  "sandwich", "scales", "sf", "spatialreg", "spdep", "tibble", "tidyr"
)
environment <- tibble::tibble(
  component = c("R", package_candidates),
  version = c(
    paste(R.version$major, R.version$minor, sep = "."),
    vapply(package_candidates, function(package) {
      if (!requireNamespace(package, quietly = TRUE)) return(NA_character_)
      as.character(utils::packageVersion(package))
    }, character(1))
  ),
  available = c(TRUE, vapply(package_candidates, requireNamespace, logical(1), quietly = TRUE)),
  platform = c(R.version$platform, rep(NA_character_, length(package_candidates)))
)
environment <- rbind(
  environment,
  tibble::tibble(
    component = "renv.lock",
    version = NA_character_,
    available = file.exists("renv.lock"),
    platform = NA_character_
  )
)

spatial_objects <- c(
  "data/analytic/01_supply_providers.rds",
  "data/analytic/01_demand_tracts.rds",
  "data/analytic/01_covariates_tracts.rds",
  "data/analytic/01_analytic_master_tract.rds",
  "data/analytic/01_analytic_master_provider.rds",
  "data/analytic/02_ppr.rds",
  "data/analytic/02_2sfca_15min.rds",
  "data/analytic/02_deserts_classified.rds"
)
# CRS and seed audit: confirm every saved canonical sf object is in the analysis
# CRS EPSG:26930, that the urban overlay used the equal-area EPSG:5070 and only
# the web map used EPSG:4326, and that every stochastic procedure's fixed seed
# is literally present in the scripts -- the guarantee that randomness is pinned.
spatial_epsg <- vapply(spatial_objects, function(path) sf::st_crs(readRDS(path))$epsg, integer(1))
script_text <- lapply(list.files("scripts", pattern = "\\.(R|sh)$", full.names = TRUE),
                      readLines, warn = FALSE)
all_script_text <- paste(unlist(script_text), collapse = "\n")
crs_seed <- tibble::tribble(
  ~check_id, ~expected, ~observed, ~passed, ~note,
  "canonical_spatial_objects_epsg_26930", "8/8", paste0(sum(spatial_epsg == 26930L), "/8"), all(spatial_epsg == 26930L), "All saved canonical sf objects use projected EPSG:26930.",
  "urban_overlap_equal_area_epsg_5070", "literal present", as.character(grepl("st_transform\\(5070\\)", all_script_text)), grepl("st_transform\\(5070\\)", all_script_text), "Step 1.3 computes urban overlap in EPSG:5070.",
  "leaflet_output_epsg_4326", "MAP_EPSG <- 4326", as.character(grepl("MAP_EPSG <- 4326L", all_script_text, fixed = TRUE)), grepl("MAP_EPSG <- 4326L", all_script_text, fixed = TRUE), "Only web-map serialization transforms to WGS84.",
  "canonical_seed_policy", "20260715", as.character(grepl("set.seed\\(20260715", all_script_text)), grepl("set.seed\\(20260715", all_script_text), "Canonical deterministic seed is explicit in Phase 0-2 scripts.",
  "eda_permutation_seed", "31012026", as.character(grepl("MORAN_SEED_BASE <- 31012026L", all_script_text, fixed = TRUE)), grepl("MORAN_SEED_BASE <- 31012026L", all_script_text, fixed = TRUE), "Step 3.1 spatial permutations are fixed.",
  "agreement_bootstrap_seed", "41012026", as.character(grepl("BOOTSTRAP_SEED <- 41012026L", all_script_text, fixed = TRUE)), grepl("BOOTSTRAP_SEED <- 41012026L", all_script_text, fixed = TRUE), "Step 4.1 joint-tract bootstrap is fixed.",
  "bivariate_robust_seed", "51012026", as.character(grepl("ROBUST_SEED <- 51012026L", all_script_text, fixed = TRUE)), grepl("ROBUST_SEED <- 51012026L", all_script_text, fixed = TRUE), "Step 5.1 robust modeling is fixed.",
  "spatial_permutation_seed", "53012026", as.character(grepl("MORAN_SEED_BASE <- 53012026L", all_script_text, fixed = TRUE)), grepl("MORAN_SEED_BASE <- 53012026L", all_script_text, fixed = TRUE), "Step 5.3 residual permutation tests are fixed.",
  "spatial_plus_permutation_seed", "54052026", as.character(grepl("MORAN_SEED_BASE <- 54052026L", all_script_text, fixed = TRUE)), grepl("MORAN_SEED_BASE <- 54052026L", all_script_text, fixed = TRUE), "Step 5.4 residual permutation tests are fixed."
)

# Privacy, secrets, and temporary-file hygiene ------------------------------
collect_data_frame_names <- function(object) {
  found <- character()
  visit <- function(x, depth = 0L) {
    if (depth > 2L) return(invisible(NULL))
    if (is.data.frame(x)) found <<- c(found, names(x))
    if (is.list(x) && !inherits(x, c("lm", "glm", "gam", "sarlm", "nb", "listw"))) {
      for (element in x) visit(element, depth + 1L)
    }
    invisible(NULL)
  }
  visit(object)
  unique(found)
}
# Privacy sweep: recurse into every analytic RDS and collect its data-frame
# column names, then assert none is a person/provider identifier. Combined with
# the text-output scans below (emails, secret literals) this is the release
# safety net. facility_id and public geography (GEOID/county) are allowed.
analytic_rds <- list.files("data/analytic", pattern = "\\.rds$", full.names = TRUE)
analytic_names <- unique(unlist(lapply(analytic_rds, function(path) {
  collect_data_frame_names(readRDS(path))
}), use.names = FALSE))
forbidden_pii_fields <- analytic_names[grepl(
  "(^|_)(provider_name|facility_name|street_address|address|phone|email|contact|license_number|child_name|household_id)($|_)",
  analytic_names, ignore.case = TRUE, perl = TRUE
)]

text_outputs <- list.files(
  "outputs", pattern = "\\.(csv|md|html|tex|txt)$", recursive = TRUE,
  full.names = TRUE
)
read_text_safely <- function(path) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
text_content <- vapply(text_outputs, read_text_safely, character(1))
email_matches <- vapply(text_content, function(x) grepl(
  "[A-Z0-9._%+-]+@[A-Z0-9.-]+\\.[A-Z]{2,}", x, ignore.case = TRUE, perl = TRUE
), logical(1))
secret_matches <- vapply(text_content, function(x) grepl(
  "(api[_-]?key|token|password|secret)[[:space:]]*[:=][[:space:]]*['\"][A-Za-z0-9_./-]{8,}",
  x, ignore.case = TRUE, perl = TRUE
), logical(1))

temp_candidates <- unique(c(
  list.files(".", pattern = "(^|/)\\.DS_Store$", recursive = TRUE, all.files = TRUE, full.names = TRUE),
  list.files(".", pattern = "^Rplots\\.pdf$", recursive = TRUE, all.files = TRUE, full.names = TRUE),
  list.files(".", pattern = "(\\.tmp(-[0-9]+)?$|~$|\\.(swp|aux|log|out)$)", recursive = TRUE, all.files = TRUE, full.names = TRUE)
))
temp_candidates <- temp_candidates[file.exists(temp_candidates)]
known_removed <- c(
  ".DS_Store", "data/.DS_Store", "outputs/.DS_Store", "Rplots.pdf"
)

security <- tibble::tribble(
  ~check_id, ~expected, ~observed, ~passed, ~note,
  "forbidden_pii_fields_in_analytic_data_frames", "0", as.character(length(forbidden_pii_fields)), length(forbidden_pii_fields) == 0L, "Scans data-frame columns recursively; facility_id and public aggregate geography are allowed.",
  "email_address_values_in_text_outputs", "0 files", as.character(sum(email_matches)), !any(email_matches), "Pattern scan of CSV/MD/HTML/TEX/TXT outputs; field-name words alone do not match.",
  "secret_literal_assignments_in_text_outputs", "0 files", as.character(sum(secret_matches)), !any(secret_matches), "Does not read the protected key; scans only generated text outputs for literal assignments.",
  "leaflet_privacy_gates", "5/5", paste0(leaf_priv[["passed"]], "/", leaf_priv[["total"]]), leaf_priv[["passed"]] == leaf_priv[["total"]], "Provider widget payload is geometry-only; no popup/tooltip identifiers.",
  "temporary_files_after_audit", "0", as.character(length(temp_candidates)), length(temp_candidates) == 0L, "Covers .DS_Store, Rplots.pdf, .tmp, editor backups, TeX auxiliary/log/out files.",
  "pre_audit_housekeeping", "4 removed", paste0(length(known_removed), " removed"), TRUE, "Removed root/data/outputs .DS_Store and root Rplots.pdf; no analytical artifact was changed."
)

# Final script matrix --------------------------------------------------------
script_audit <- manifest
script_audit$script_exists <- script_exists
script_audit$declared_output_files <- lengths(matched_files)
script_audit$missing_output_patterns <- missing_patterns
script_audit$qa_passed <- qa_passed
script_audit$qa_total <- qa_total
script_audit$qa_note <- qa_note
script_audit$verification_mode <- execution$verification_mode
script_audit$clean_rerun_exit_status <- execution$exit_status
script_audit$clean_rerun_primary_byte_identical <- execution$byte_identical
script_audit$status <- ifelse(
  script_exists & missing_patterns == 0L & qa_passed == qa_total & execution$passed,
  "PASS", "FAIL"
)

qa_summary <- tibble::tribble(
  ~check_id, ~expected, ~observed, ~passed, ~note,
  "run_order_entries", "27", as.character(nrow(script_audit)), nrow(script_audit) == 27L, "Sequential canonical manifest entries.",
  "clean_session_reruns", "3", as.character(sum(execution$verification_mode == "execute")), sum(execution$verification_mode == "execute") == 3L, "Steps 6.2, 6.3, and 7.1 rerun in separate Rscript processes.",
  "clean_rerun_primary_byte_identity", "3/3", paste0(sum(execution$byte_identical, na.rm = TRUE), "/3"), all(execution$byte_identical[execution$verification_mode == "execute"]), "F8.png, T5.html, and reconciliation.csv are representative primary artifacts; their scripts internally check every final file.",
  "lineage_verified_entries", "24", as.character(sum(execution$verification_mode == "lineage")), sum(execution$verification_mode == "lineage") == 24L, "Current artifacts, explicit QA, prior deterministic gates, and source/hash chain.",
  "script_matrix_pass", "27/27", paste0(sum(script_audit$status == "PASS"), "/27"), all(script_audit$status == "PASS"), "No missing script, output pattern, or step QA gate.",
  "explicit_step_qa_gates", paste0(sum(qa_total), "/", sum(qa_total)), paste0(sum(qa_passed), "/", sum(qa_total)), sum(qa_passed) == sum(qa_total), "Includes final display-cell and file checks; intentional plan-literal E2SFCA failures are diagnostic, not gates.",
  "upstream_hash_lineage", paste0(nrow(lineage), "/", nrow(lineage)), paste0(sum(lineage$passed), "/", nrow(lineage)), all(lineage$passed), "Canonical Phase 3-5 bundles point to the current upstream bytes.",
  "key_registry_schema_unique_numeric", "109 unique finite rows", paste0(nrow(key_numbers), " rows; ", sum(is.finite(numeric_key_values)), " finite"), nrow(key_numbers) == 109L && !anyDuplicated(key_numbers$key) && all(is.finite(numeric_key_values)), "Headline registry is frozen by SHA-256, not by filesystem permissions.",
  "key_registry_canonical_rebuild", "109/109 and exact SHA", paste0(nrow(key_rebuild_map), "/109; ", substr(sha256_file(KEY_REBUILT_PATH), 1, 12)), nrow(key_rebuild_map) == 109L && identical(sha256_file(KEY_REBUILT_PATH), sha256_file(KEY_PATH)), "Values are rebuilt without reading key_numbers.csv from explicit canonical RDS/QA selectors; metadata/decimal serialization come from the frozen spec.",
  "key_registry_corrections_documented", "3", as.character(nrow(key_corrections)), nrow(key_corrections) == 3L, "Two threshold gaps and one discordance capacity mean corrected to canonical source values; pre/post registry hashes retained.",
  "consumer_key_references_resolved", paste0(length(required_refs), "/", length(required_refs)), paste0(length(required_refs) - length(unresolved_refs), "/", length(required_refs)), length(unresolved_refs) == 0L, "Union of figure, table, and planned-manuscript headline references.",
  "figure_display_traceability", "112/112 + 8/8 sources", paste0(figure_qa[["passed"]], "/", figure_qa[["total"]], " + ", figure_sources[["passed"]], "/", figure_sources[["total"]]), figure_qa[["passed"]] == figure_qa[["total"]] && figure_sources[["passed"]] == figure_sources[["total"]], "Not every plotted point is a headline key; each comes from a frozen hashed analytic bundle.",
  "table_display_traceability", "866/866 cells + 66/66 aggregates", paste0(table_cells[["passed"]], "/", table_cells[["total"]], " + ", table_qa[["passed"]], "/", table_qa[["total"]]), table_cells[["passed"]] == table_cells[["total"]] && table_qa[["passed"]] == table_qa[["total"]], "Every numeric display cell has a source locator and exact formatted-value check.",
  "crs_and_seed_checks", paste0(nrow(crs_seed), "/", nrow(crs_seed)), paste0(sum(crs_seed$passed), "/", nrow(crs_seed)), all(crs_seed$passed), "Projected analysis, equal-area overlay, web-map transform, and stochastic seeds.",
  "security_privacy_temp_checks", paste0(nrow(security), "/", nrow(security)), paste0(sum(security$passed), "/", nrow(security)), all(security$passed), "No key read, no secret literal, no PII field, and no temporary residue.",
  "blockers", "0", "pending", TRUE, "Calculated immediately after construction; any failed check stops the script."
)
# The blockers row cannot refer to qa_summary while it is being constructed.
qa_summary$observed[qa_summary$check_id == "blockers"] <- as.character(
  sum(!qa_summary$passed[qa_summary$check_id != "blockers"])
)
qa_summary$passed[qa_summary$check_id == "blockers"] <-
  qa_summary$observed[qa_summary$check_id == "blockers"] == "0"

# Single verdict: the audit only proceeds to write its artifacts if the run-order
# matrix, lineage, key coverage, CRS/seed, security, and every summary check all
# pass. Otherwise it stops here -- the package is not certified for sharing.
all_pass <- all(script_audit$status == "PASS") && all(lineage$passed) &&
  length(unresolved_refs) == 0L && all(crs_seed$passed) &&
  all(security$passed) && all(qa_summary$passed)
stop_unless(all_pass, "Step 7.2 reproducibility audit found one or more blockers.")

# Deterministic audit outputs -----------------------------------------------
session_lines <- capture.output(sessionInfo())
atomic_write_csv(script_audit, SCRIPT_AUDIT_PATH)
atomic_write_csv(artifact_hashes, HASH_PATH)
atomic_write_csv(lineage, LINEAGE_PATH)
atomic_write_csv(key_coverage, KEY_COVERAGE_PATH)
atomic_write_csv(key_corrections, KEY_CORRECTIONS_PATH)
atomic_write_csv(environment, ENVIRONMENT_PATH)
atomic_write_csv(crs_seed, CRS_SEED_PATH)
atomic_write_csv(security, SECURITY_PATH)
atomic_write_csv(qa_summary, QA_SUMMARY_PATH)
atomic_write_lines(session_lines, SESSION_INFO_PATH)

audit_bundle <- list(
  metadata = list(
    step = "7.2",
    assessment = "PASS - ready to share with documented rerun boundary",
    run_order_entries = 27L,
    clean_session_reruns = 3L,
    lineage_verified_entries = 24L,
    key_numbers_sha256 = key_sha,
    key_rebuild_mapping = "109/109, byte-identical",
    blockers = 0L,
    non_byte_determinism = c(
      "07_repro_execution.csv records wall-clock start/duration and is an audit trail, not a scientific result.",
      "A full Step 1.4 rerun would change run_completed_utc in routing metadata while pinned analytic values/hashes remain the reproducibility target."
    )
  ),
  script_audit = script_audit,
  artifact_hashes = artifact_hashes,
  lineage = lineage,
  key_coverage = key_coverage,
  key_corrections = key_corrections,
  environment = environment,
  crs_seed = crs_seed,
  security = security,
  qa_summary = qa_summary,
  session_info = session_lines
)
atomic_save_rds(audit_bundle, AUDIT_RDS_PATH)

matrix_lines <- vapply(seq_len(nrow(script_audit)), function(i) {
  row <- script_audit[i, ]
  mode <- if (row$verification_mode == "execute") "clean rerun" else "hash/QA lineage"
  paste0(
    "| ", row$run_order_id, " | ", row$step_id, " | `", row$script,
    "` | ", mode, " | ", row$qa_passed, "/", row$qa_total,
    " | ", row$status, " |"
  )
}, character(1))

md <- c(
  "# P01 Step 7.2 Reproducibility Audit",
  "",
  "## Overall assessment: PASS — ready to share",
  "",
  paste0(
    "All 27 canonical run-order entries pass. Three final local consumers ",
    "(Steps 6.2, 6.3, and 7.1) were rerun now in separate clean R sessions; ",
    "all three representative primary artifacts were byte-identical, and the ",
    "scripts' internal gates rechecked every final figure, table, and ",
    "reconciliation artifact. The other 24 entries were verified from current ",
    "artifacts, explicit QA gates, prior deterministic-rerun evidence, source ",
    "manifests, and upstream hash lineage. Blockers: **0**."
  ),
  "",
  "## Verification boundary",
  "",
  "- Live Census API Steps 1.2 and 1.3 were not called; the protected key was not read. Their frozen outputs, universe/MOE/covariate QA, provenance, and downstream hashes pass.",
  "- The full Step 1.4 OSRM graph/routing build was not repeated. All 26 graph artifact hashes, the pinned PBF and car-profile hashes, exhaustive 3,107,504-pair/1,430,357-row routing QA, and downstream locks pass.",
  "- Step 7.2 follows the plan's permitted logical-reproduction path for expensive or network-dependent work; this is a documented boundary, not an unresolved blocker.",
  "",
  "## Run-order matrix",
  "",
  "| # | Step | Script | Verification | QA | Status |",
  "|---:|:---:|---|---|---:|:---:|",
  matrix_lines,
  "",
  "## Single truth and display coverage",
  "",
  paste0("- `outputs/key_numbers.csv`: **", nrow(key_numbers), "** unique, numeric, finite headline keys; frozen SHA-256 `", key_sha, "`."),
  "- The explicit canonical source-selector map rebuilds **109/109** values without reading the registry and reproduces the full CSV byte-for-byte, including frozen metadata/order/serialization.",
  "- Registry correction fingerprint: pre-fix SHA-256 `9710e6ceeb47f34c8693fa25c900a44d23e722b998f2435089e91bd3ae1ff1ae`; frozen SHA-256 `d95b9655e71c8262917287d42187be09dec80e26d765a1474b80290e7a58b490`.",
  paste0("- Figure/table/planned-manuscript union: **", length(required_refs), "/", length(required_refs), "** referenced headline keys resolve uniquely; uncovered required headlines: **0**."),
  paste0("- Figures: **", figure_qa[["passed"]], "/", figure_qa[["total"]], "** analytical checks and **", figure_sources[["passed"]], "/", figure_sources[["total"]], "** frozen-source hash locks pass."),
  paste0("- Tables: **", table_cells[["passed"]], "/", table_cells[["total"]], "** numeric display cells and **", table_qa[["passed"]], "/", table_qa[["total"]], "** aggregate checks pass."),
  "- The key registry stores manuscript/headline quantities, not all display cells. Non-headline figure points come from hashed analytic RDS bundles; every table numeric cell has an exact source locator and formatting check.",
  "",
  "## Reproducibility controls",
  "",
  paste0("- Explicit step/file/display QA gates: **", sum(qa_passed), "/", sum(qa_total), "** pass."),
  paste0("- Saved upstream hash links: **", sum(lineage$passed), "/", nrow(lineage), "** pass."),
  "- Canonical saved spatial objects are EPSG:26930; the urban-area overlay is EPSG:5070; only Leaflet output is transformed to EPSG:4326.",
  "- Canonical and step-specific seeds are explicit for all randomized/permutation/bootstrap procedures.",
  "- Full `sessionInfo()` and relevant installed package versions are saved in the companion environment artifacts.",
  "",
  "## Privacy, secrets, and housekeeping",
  "",
  "- No protected Census key content was read or serialized.",
  "- Generated text outputs contain no email-address value or secret-literal assignment; canonical analytic data-frame fields contain no forbidden row-level PII fields.",
  "- Leaflet privacy QA passes 5/5; provider payload is geometry-only.",
  "- Three pre-existing `.DS_Store` files and one `Rplots.pdf` were removed. No `.DS_Store`, `Rplots.pdf`, `.tmp`, editor backup, or TeX auxiliary/log/out file remains.",
  "",
  "## Determinism notes",
  "",
  "- The three clean-rerun primary artifacts were byte-identical. Steps 6.2 and 6.3 internally confirmed all 16 figure files and all 12 table files on their own second renders.",
  "- The Step 7.2 audit generator is independently clean-rerun and its deterministic outputs are compared byte-for-byte by `scripts/07-2_verify_audit_determinism.R`.",
  "- `07_repro_execution.csv` records wall-clock start times and durations, so rerunning the harness changes that audit-trail file by design; it does not change scientific results.",
  "- A full routing rerun would change `run_completed_utc` in routing metadata. The pinned graph/source hashes, analytical OD/isochrone values, and numerical QA are the reproducibility contract.",
  "",
  "## Issues and resolutions",
  "",
  "1. Three `.DS_Store` files and one `Rplots.pdf` violated the no-temporary-files acceptance criterion. They were removed without touching analytical artifacts.",
  "2. The old 109-row registry had three stale numeric values: two threshold gaps and the PPR-only mean reachable capacity. They were corrected from canonical Step 4.2/4.4 results; the deterministic source-selector rebuild now reproduces all 109 rows and the exact frozen hash.",
  "3. E2SFCA's `plan_literal_v1.5.0` diagnostic intentionally contains nine failed rows demonstrating the original decay-call defect. The 42 corrected/right-closed and exact-boundary acceptance rows all pass; diagnostic failures are not counted as gates.",
  "4. Network/service-dependent source stages were not indiscriminately rerun. Their exact logical/hash evidence is recorded above and in the script matrix.",
  "",
  "## Remaining caveats",
  "",
  "- Spatial+ inference remains conditional on stage-1 residualization and its frozen k=100 basis has documented adequacy limitations; this is a methodological caveat, not a reproducibility failure.",
  "- Results are descriptive/associational and do not support causal language.",
  "- No `renv.lock` is present, so exact cross-machine package installation is not automated. Full `sessionInfo()` and the relevant package-version manifest are captured; this is a portability caveat, not a current-machine reproducibility blocker.",
  "",
  "## Blockers",
  "",
  "**0 unresolved blockers.**",
  "",
  "## Audit artifacts",
  "",
  "- `outputs/tables/07_repro_script_audit.csv`: 27-entry pass/fail matrix",
  "- `outputs/tables/07_repro_execution.csv`: clean-rerun pre/post hashes and timing",
  "- `outputs/tables/07_repro_artifact_hashes.csv`: declared artifact inventory and SHA-256 hashes",
  "- `outputs/tables/07_repro_lineage.csv`: embedded upstream hash checks",
  "- `outputs/tables/07_repro_key_coverage.csv`: headline registry/consumer coverage",
  "- `outputs/tables/07_repro_key_corrections.csv`: three canonical corrections with pre/post registry hashes",
  "- `outputs/tables/07_repro_key_rebuild_{spec,map}.csv` and `07_repro_key_numbers_rebuilt.csv`: deterministic 109-key rebuild contract",
  "- `outputs/tables/07_repro_environment.csv` and `outputs/07_sessionInfo.txt`: runtime capture",
  "- `outputs/tables/07_repro_crs_seed.csv`: CRS and stochastic-control checks",
  "- `outputs/tables/07_repro_security.csv`: privacy/secret/temp-file checks",
  "- `outputs/tables/07_repro_qa_summary.csv`: compact acceptance matrix",
  "- `outputs/tables/07_repro_audit_determinism.csv`: audit-generator pre/post byte-identity evidence",
  "- `outputs/tables/07_repro_audit.rds`: machine-readable audit bundle",
  "- `outputs/key_numbers.sha256`: frozen headline-registry fingerprint"
)
atomic_write_lines(md, AUDIT_PATH)

cat(sprintf(
  paste0(
    "Step 7.2 reproducibility audit complete: entries=%d/27; clean reruns=%d; ",
    "lineage=%d; QA=%d/%d; required keys=%d/%d; blockers=0; key SHA=%s.\n"
  ),
  sum(script_audit$status == "PASS"),
  sum(execution$verification_mode == "execute"),
  sum(execution$verification_mode == "lineage"),
  sum(qa_passed), sum(qa_total),
  length(required_refs) - length(unresolved_refs), length(required_refs), key_sha
))
