#!/usr/bin/env Rscript
# ===========================================================================
# 00_setup.R -- entry point for the P01 replication package.
#
# Paper:  JoonHo Lee, "Mapping Child Care Deserts in Alabama:
#         A Methodological Comparison." (arXiv preprint [identifier forthcoming])
# Author: JoonHo Lee (jlee296@ua.edu)
# License: MIT (code). Data are restricted -- see data/DATA_ACCESS.md.
#
# WHAT THIS DOES
#   1. Selects a reproduction TRACK, 2. enforces an R-version floor,
#   3. installs + loads only the packages that track needs, 4. resolves paths
#   via R/fct_io.R, 5. sets the default seed, 6. prints the next step.
#
# TRACKS
#   A  Read & verify (DEFAULT).  No restricted data. Study the annotated code,
#      read the guide, and check the shipped results:
#        Rscript manifest/verify_outputs.R
#   B  Full reproduction.  Requires the restricted DHR + Melissa inputs and the
#      public sources (see data/DATA_ACCESS.md), then runs the 28-step pipeline
#      in scripts/ (order in _run_order.md).
#
#   Choose a track by setting the P01_TRACK environment variable before sourcing,
#   e.g.  Sys.setenv(P01_TRACK = "B"); source("00_setup.R")
# ===========================================================================

## --- 1. Track selection ----------------------------------------------------
TRACK <- toupper(Sys.getenv("P01_TRACK", unset = "A"))
if (!TRACK %in% c("A", "B")) {
  stop("P01_TRACK must be 'A' (read & verify) or 'B' (full reproduction); got '",
       TRACK, "'.", call. = FALSE)
}
NEEDS_PIPELINE <- identical(TRACK, "B")

cat(strrep("=", 72), "\n", sep = "")
cat("P01 replication package -- setup\n")
cat("  Track ", TRACK, ": ",
    if (NEEDS_PIPELINE) "full reproduction (needs restricted data)"
    else "read & verify (no data required)", "\n", sep = "")
cat(strrep("=", 72), "\n", sep = "")

## --- 2. R-version floor ----------------------------------------------------
# The study ran under R 4.6.0. We require >= 4.3.0 for the tidyverse/sf stack.
if (getRversion() < "4.3.0") {
  stop("R >= 4.3.0 is required (the study used 4.6.0); found ",
       as.character(getRversion()), ".", call. = FALSE)
}

## --- 3. Packages (idempotent, track-scoped) --------------------------------
# Track A needs only a tiny reporting/verification stack. Track B additionally
# needs the full spatial-analysis stack. Nothing is reinstalled if present.
cran_verify <- c(
  here   = "resolve the repository root",
  readr  = "read key_numbers.csv and result tables",
  digest = "SHA-256 fallback for manifest/verify_outputs.R"
)
cran_pipeline <- c(
  sf          = "vector geography / projections",
  spdep       = "spatial weights + Moran's I",
  spatialreg  = "SAR / SEM spatial regression",
  mgcv        = "thin-plate smooths for the Spatial+ audit",
  dplyr = "", tidyr = "", stringr = "", tibble = "", purrr = "",
  ggplot2 = "", patchwork = "", scales = "", ragg = "", png = "",
  ggrepel     = "non-overlapping figure labels (build_figures.R)",
  ggspatial   = "map scale bars / north arrows (build_figures.R)",
  sandwich    = "HC3 robust standard errors",
  car         = "regression diagnostics (VIF)",
  pROC        = "logistic AUC (Step 5.2 discrimination headline numbers)",
  robustbase  = "robust MM regression (Step 5.1 bivariate)",
  irr         = "kappa cross-checks",
  psych = "", arrow = "",
  tidycensus  = "ACS demand + covariates via the Census API",
  tigris      = "TIGER geography",
  osrm        = "road-network routing client",
  data.table  = "routed OD-matrix assembly (Step 1.4)",
  curl        = "OSRM health check / requests (Step 1.4)",
  jsonlite    = "OSRM response parsing (Step 1.4)",
  tmap = "", leaflet = "", gt = "", digest = ""
)

# Step 6.1 additionally builds interactive Leaflet maps (NOT shipped in the public
# package -- they plot provider coordinates). Reproducing that optional step needs
# these plus a local Chrome for the self-containment screenshot QA. They are only
# required if you choose to run scripts/06-1_leaflet_maps.R.
cran_leaflet_optional <- c(
  htmltools = "", htmlwidgets = "", xml2 = "",
  chromote  = "headless-browser QA for the (non-shipped) interactive maps"
)

cran_needed <- names(cran_verify)
if (NEEDS_PIPELINE) cran_needed <- unique(c(cran_needed, names(cran_pipeline)))

to_install <- setdiff(cran_needed, rownames(installed.packages()))
if (length(to_install)) {
  cat("Installing missing CRAN packages: ", paste(to_install, collapse = ", "), "\n")
  install.packages(to_install, repos = "https://cloud.r-project.org")
}
invisible(lapply(cran_needed, function(p) {
  suppressPackageStartupMessages(library(p, character.only = TRUE))
  cat(sprintf("[OK] %-12s %s\n", p, as.character(packageVersion(p))))
}))

# The floating-catchment engine is version-sensitive. The pipeline hard-checks
# `accessibility` 1.5.0; warn (do not force-reinstall) if a different version is
# present so a full rerun resolves to the intended engine.
if (NEEDS_PIPELINE) {
  if (!requireNamespace("accessibility", quietly = TRUE)) {
    cat("Installing 'accessibility' (CRAN)...\n")
    install.packages("accessibility", repos = "https://cloud.r-project.org")
  }
  av <- tryCatch(as.character(packageVersion("accessibility")), error = function(e) NA)
  if (!is.na(av) && av != "1.5.0") {
    warning("accessibility ", av, " is installed; the study used 1.5.0. ",
            "Install 1.5.0 for exact reproduction (see sessioninfo.txt).",
            call. = FALSE)
  } else if (!is.na(av)) {
    cat("[OK] accessibility  1.5.0 (matches the study)\n")
  }
}

## --- 4. Paths + seed -------------------------------------------------------
ROOT <- tryCatch(here::here(), error = function(e) getwd())
source(file.path(ROOT, "R", "fct_io.R"))   # sets P01_REPO_ROOT and all PATH_* constants
set.seed(20260715)                          # default preparation seed (see sessioninfo.txt)
cat("[OK] paths resolved; repo root = ", P01_REPO_ROOT, "\n", sep = "")

## --- 5. Next step ----------------------------------------------------------
cat(strrep("-", 72), "\n", sep = "")
if (NEEDS_PIPELINE) {
  cat("Next (Track B): place the restricted + public inputs under restricted-data/\n")
  cat("  (see data/DATA_ACCESS.md and restricted-data/README.md), then run the\n")
  cat("  numbered scripts in scripts/ following _run_order.md, e.g.:\n")
  cat("    source(\"scripts/00-2_audit_sources.R\")\n")
  cat("    source(\"scripts/01-1_prepare_supply.R\")\n")
  cat("  (Optional Step 6.1 interactive maps -- not shipped -- also need: ",
      paste(names(cran_leaflet_optional), collapse = ", "), " + a local Chrome.)\n",
      sep = "")
} else {
  cat("Next (Track A): verify the shipped results and read the guide:\n")
  cat("    Rscript manifest/verify_outputs.R\n")
  cat("    (render guide/ with `quarto render guide` for the full walkthrough)\n")
}
cat(strrep("=", 72), "\n", sep = "")
invisible(NULL)
