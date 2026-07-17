# ===========================================================================
# Shared paths and I/O helpers for the P01 replication package.
#
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison"
# JoonHo Lee.  Public replication package.
#
# WHAT THIS FILE DOES
#   Defines (1) where the pipeline reads its restricted source inputs, (2) where
#   it writes analytic objects and results, and (3) the small I/O helpers used
#   throughout scripts/.  Every numbered script sources this file first.
#
# PATH RESOLUTION -- read this before you run anything
#   In the maintainer's working copy these constants pointed at one specific
#   machine.  In this PUBLIC package every path instead resolves relative to the
#   repository root, with environment-variable overrides so you may keep the
#   (restricted) source data wherever you like.  Nothing here touches a location
#   outside the repository unless you deliberately point an override at one.
#
#     P01_REPO_ROOT        The replication-package root.  Auto-detected with
#                          here::here(); override with the P01_REPO_ROOT env var.
#     P01_RESTRICTED_ROOT  Where the restricted DHR/Melissa source assets live
#                          once you have obtained them (see data/DATA_ACCESS.md
#                          and restricted-data/README.md).  Defaults to
#                          <repo>/restricted-data; override with P01_RESTRICTED_ROOT.
#     P01_CENSUS_KEY_PATH  Optional file holding a U.S. Census API key.  You can
#                          instead export CENSUS_API_KEY in your environment.
#
#   Sourcing this file NEVER fails just because the restricted data is absent:
#   the "read & verify" workflow (Track A) reads only the shipped results and
#   never needs these source paths to exist.
# ===========================================================================

# --- Repository root --------------------------------------------------------
# Prefer an explicit override, then here::here(), then the working directory.
# Never hard-fails, so `source("R/fct_io.R")` is always safe to run.
.p01_resolve_repo_root <- function() {
  override <- Sys.getenv("P01_REPO_ROOT", unset = "")
  if (nzchar(override)) {
    return(normalizePath(override, mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) {
    detected <- tryCatch(here::here(), error = function(e) NA_character_)
    if (!is.na(detected)) {
      return(normalizePath(detected, mustWork = FALSE))
    }
  }
  normalizePath(getwd(), mustWork = FALSE)
}

P01_REPO_ROOT <- .p01_resolve_repo_root()

# The pipeline reads its own analytic objects and writes outputs under the repo.
# Retained name: scripts and helpers address the working tree as P01_CODEBASE_ROOT.
P01_CODEBASE_ROOT <- P01_REPO_ROOT

# Retained names for scripts that still reference the historical lab/project
# roots (e.g. Step 0.2's source audit and Step 7.1's reconciliation).  In this
# package they all resolve to the repository root -- none points at a personal
# machine, and none is required by the shipped "read & verify" workflow.
P01_LAB_ROOT     <- P01_REPO_ROOT
P01_PROJECT_ROOT <- P01_REPO_ROOT

# --- Restricted source assets ----------------------------------------------
# NOT distributed with this package.  Obtain them per data/DATA_ACCESS.md and
# place them under restricted-data/ (or point P01_RESTRICTED_ROOT elsewhere).
# The two definitions below preserve the historical variable names the pipeline
# uses to address source data; both resolve under restricted-data/.
P01_RESTRICTED_ROOT <- normalizePath(
  Sys.getenv(
    "P01_RESTRICTED_ROOT",
    unset = file.path(P01_REPO_ROOT, "restricted-data")
  ),
  mustWork = FALSE
)
P01_SOURCE_DATA   <- P01_RESTRICTED_ROOT
P01_ALCCDFDB_ROOT <- P01_RESTRICTED_ROOT
P01_SPATIAL_ROOT  <- file.path(P01_RESTRICTED_ROOT, "legacy")

# Tier A source assets -------------------------------------------------------
PATH_PROGRAMS_ALL <- file.path(
  P01_ALCCDFDB_ROOT, "output", "cleaned", "programs_all.rds"
)
PATH_PROGRAMS_ALL_PARQUET <- file.path(
  P01_ALCCDFDB_ROOT, "output", "cleaned", "programs_all.parquet"
)
PATH_PROGRAMS_SF <- file.path(
  P01_SOURCE_DATA, "2025-10-17_all_programs_sf_object.rds"
)
PATH_ACS_FULL <- file.path(
  P01_SOURCE_DATA,
  "2025-10-18_AL_census_tracts_ACS5_2023_childcare_full_with_moe.rds"
)
PATH_ACS_COMPACT <- file.path(
  P01_SOURCE_DATA,
  "2025-10-18_AL_census_tracts_ACS5_2023_childcare_compact_with_moe.rds"
)
PATH_ACS_VARIABLES <- file.path(
  P01_SOURCE_DATA, "2025-10-18_ACS 5-year Tract Variable List.rds"
)
PATH_ISOCHRONES <- file.path(
  P01_SOURCE_DATA,
  "2025-10-17_childcare_cumulative_isochrones_with_attributes.rds"
)
PATH_ISOCHRONES_RAW <- file.path(
  P01_SOURCE_DATA, "2025-10-17_isochrone_all_childcare_raw.rds"
)

# Tier B comparison assets --------------------------------------------------
PATH_PAPER1_SUPPLY <- file.path(P01_SOURCE_DATA, "Paper1_supply_providers.rds")
PATH_PAPER1_SUPPLY_SF <- file.path(
  P01_SOURCE_DATA, "Paper1_supply_providers_sf.rds"
)
PATH_PAPER1_DEMAND <- file.path(
  P01_SOURCE_DATA, "Paper1_demand_tract_polygons.rds"
)
PATH_PAPER1_OD_FULL <- file.path(P01_SOURCE_DATA, "Paper1_od_matrix_full.rds")
PATH_PAPER1_OD_TIMES <- file.path(
  P01_SOURCE_DATA, "Paper1_od_matrix_travel_times.rds"
)
PATH_PAPER1_PPR <- file.path(P01_SOURCE_DATA, "Paper1_tract_ppr.rds")
PATH_PAPER1_2SFCA_15 <- file.path(
  P01_SOURCE_DATA, "Paper1_tract_2sfca_15min.rds"
)
PATH_PAPER1_E2SFCA <- file.path(
  P01_SOURCE_DATA, "Paper1_tract_e2sfca.rds"
)
PATH_PAPER1_CLASSIFIED <- file.path(
  P01_SOURCE_DATA, "Paper1_tract_classified_final.rds"
)
PATH_PAPER1_CLASSIFIED_SF <- file.path(
  P01_SOURCE_DATA, "Paper1_tract_classified_sf.rds"
)
PATH_PAPER1_METHOD_CORRELATIONS <- file.path(
  P01_SOURCE_DATA, "Paper1_method_correlations.rds"
)
PATH_PAPER1_REGRESSION_DATA <- file.path(
  P01_SOURCE_DATA, "Paper1_regression_data.rds"
)
PATH_PAPER1_REGRESSION_MODELS <- file.path(
  P01_SOURCE_DATA, "Paper1_regression_models.rds"
)
PATH_PAPER1_SPATIAL_WEIGHTS <- file.path(
  P01_SOURCE_DATA, "Paper1_spatial_weights.rds"
)

# Legacy logic is read-only and must be validated before being ported.
PATH_SCRIPT_SUPPLY_LEGACY <- file.path(
  P01_SPATIAL_ROOT, "2026-01-05_02_prepare_supply_data.R"
)
PATH_SCRIPT_DEMAND_LEGACY <- file.path(
  P01_SPATIAL_ROOT, "2026-01-04_01_prepare_demand_data.R"
)
PATH_SCRIPT_ACS_TRACT <- file.path(
  P01_SPATIAL_ROOT,
  "2025-10-18_Import and prepare Alabama census ACS 5-year dataset_01_tract.R"
)
PATH_SCRIPT_ISOCHRONE <- file.path(
  P01_SPATIAL_ROOT, "2025-10-15_Compute isochrones.R"
)
PATH_SCRIPT_OD_BAND_LEGACY <- file.path(
  P01_SPATIAL_ROOT, "2026-01-05_02_compute_travel_time_matrix_.R"
)
PATH_DESIGN_ACCESSIBILITY <- file.path(
  P01_SPATIAL_ROOT, "01_Accessibility_Analysis_Blueprint.md"
)

# Tooling and protected configuration. Never log or serialize key contents.
# The `accessibility` engine (v1.5.0) installs from CRAN; the source-tree paths
# below are retained only as provenance references and are not read at runtime.
PATH_ACCESSIBILITY_SOURCE <- file.path(P01_PROJECT_ROOT, "accessibility-main")
PATH_CATCHMENTACS_SOURCE <- file.path(P01_LAB_ROOT, "catchmentACS-R-package")
PATH_P01_BLUEPRINT <- file.path(
  P01_PROJECT_ROOT,
  "dev",
  "blueprint-ECE-papers-brainstorming",
  "08-tier-a-application.qmd"
)
# Census API key. Preferred: export CENSUS_API_KEY in your environment (tidycensus
# reads it directly). Alternatively point P01_CENSUS_KEY_PATH at a local file that
# holds the key. The default below is an in-repo path that is git-ignored and
# never distributed; the key itself must never be committed. See data/DATA_ACCESS.md.
PATH_CENSUS_KEY <- Sys.getenv(
  "P01_CENSUS_KEY_PATH",
  unset = file.path(P01_RESTRICTED_ROOT, "census_api_key.txt")
)

p01_path <- function(...) {
  file.path(P01_CODEBASE_ROOT, ...)
}

read_src <- function(path) {
  if (!file.exists(path)) {
    stop("Source asset does not exist: ", path, call. = FALSE)
  }

  extension <- tolower(tools::file_ext(path))
  switch(
    extension,
    rds = readRDS(path),
    csv = readr::read_csv(path, show_col_types = FALSE),
    parquet = arrow::read_parquet(path),
    stop("Unsupported source format: ", extension, call. = FALSE)
  )
}

save_analytic <- function(object, filename, subdir = c("analytic", "interim")) {
  subdir <- match.arg(subdir)
  if (length(filename) != 1L || is.na(filename) || basename(filename) != filename) {
    stop("filename must be one basename without directory traversal.", call. = FALSE)
  }
  if (tools::file_ext(filename) != "rds") {
    stop("Analytic objects must use an .rds filename.", call. = FALSE)
  }

  destination <- p01_path("data", subdir, filename)
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  saveRDS(object, destination)
  invisible(destination)
}

append_key_number <- function(key, value, unit, source_script, note = "") {
  key_file <- p01_path("outputs", "key_numbers.csv")
  required <- c("key", "value", "unit", "source_script", "computed_at", "note")

  existing <- if (file.exists(key_file)) {
    readr::read_csv(key_file, show_col_types = FALSE, col_types = "cccccc")
  } else {
    tibble::as_tibble(stats::setNames(replicate(6, character(), simplify = FALSE), required))
  }

  if (!identical(names(existing), required)) {
    stop("key_numbers.csv does not match the required schema.", call. = FALSE)
  }
  if (length(key) != 1L || is.na(key) || !nzchar(key)) {
    stop("key must be one non-empty value.", call. = FALSE)
  }
  if (any(existing$key == key)) {
    stop("Duplicate key_numbers key: ", key, call. = FALSE)
  }

  new_row <- tibble::tibble(
    key = as.character(key),
    value = as.character(value),
    unit = as.character(unit),
    source_script = as.character(source_script),
    computed_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    note = as.character(note)
  )
  readr::write_csv(dplyr::bind_rows(existing, new_row), key_file, na = "")
  invisible(new_row)
}

source_asset_paths <- function() {
  definition_env <- environment(source_asset_paths)
  constants <- ls(envir = definition_env, pattern = "^PATH_")
  stats::setNames(mget(constants, envir = definition_env), constants)
}
