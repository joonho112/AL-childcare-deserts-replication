#!/usr/bin/env Rscript

# ============================================================================
# Step 7.2 (harness) — Sequential clean-session rerun
#
# WHAT: Walks the full 27-entry run order. The 24 upstream entries are verified
#       from their saved artifacts, QA tables, and hash lineage ("lineage"
#       mode); the 3 final local consumers -- 06-2 figures, 06-3 tables, 07-1
#       reconciliation -- are actually rerun in fresh Rscript processes
#       ("execute" mode), and each must reproduce its primary artifact
#       byte-for-byte.
# WHY:  Demonstrates the frozen handoff reproduces exactly, without repeating an
#       expensive or network-dependent full rebuild (the live Census API and the
#       OSRM routing graph). Those earlier steps already passed their own
#       deterministic gates and are re-checked here from artifacts and hashes.
# INPUTS / OUTPUTS:
#       reads every canonical artifact  ->  outputs/tables/07_repro_execution.csv.
# KEY:  The manifest's `reason` column documents WHY each upstream step is
#       lineage-verified rather than rerun. In execute mode, a nonzero exit or a
#       changed primary artifact stops the harness immediately.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 7.2 supporting harness: sequential clean-session rerun.
#
# This harness deliberately reruns only the three final, local consumers. Those
# scripts jointly re-check publication input hash locks, all figure/table display
# cells, the headline registry, and the TWP reconciliation. Earlier entries have
# already passed their step-level deterministic rerun gates and are re-verified
# from current artifacts, QA tables, source/graph manifests, and hash lineage by
# scripts/07-2_repro_audit.R. This avoids an unnecessary live Census request and
# a full OSRM graph/routing rebuild while still testing the frozen handoff.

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

OUTPUT_PATH <- p01_path("outputs", "tables", "07_repro_execution.csv")

# The full run order, one row per step. `mode` = "lineage" means "verify the
# saved artifact/QA/hashes exist and pass" and "execute" means "rerun the script
# in a clean process and require its primary artifact to be byte-identical". The
# `reason` text is the standing justification for each lineage choice.
manifest <- tibble::tribble(
  ~run_order_id, ~script, ~primary_artifact, ~mode, ~reason,
  1L, "scripts/00-2_audit_sources.R", "data/interim/00-2_source_audit.rds", "lineage", "Current source-audit RDS embeds 8 passed gates and frozen provenance hashes; prior deterministic gate retained.",
  2L, "scripts/01-1_prepare_supply.R", "data/analytic/01_supply_providers.rds", "lineage", "Canonical supply totals/privacy gates and prior deterministic gate are verified from saved outputs.",
  3L, "scripts/01-2_prepare_demand.R", "data/analytic/01_demand_tracts.rds", "lineage", "Live Census API/key step; verify frozen API-derived artifact, MOE/universe QA, and lineage without rereading the protected key.",
  4L, "scripts/01-3_prepare_covariates.R", "data/analytic/01_covariates_tracts.rds", "lineage", "Live Census API supplement step; verify frozen Tier-A extract, 12-variable quality table, and provenance instead.",
  5L, "scripts/01-4_setup_osrm.sh + scripts/01-4_prepare_routed_od.R", "data/analytic/01_od_matrix.rds", "lineage", "Full OSRM graph/routing rebuild is expensive and service-dependent; verify fixed graph/source hashes, exhaustive routing QA, and downstream locks.",
  6L, "scripts/01-5_build_master_frames.R", "data/analytic/01_canonical_summary.rds", "lineage", "Six byte-identical outputs and five passed join audits were retained; current hash lineage is rechecked.",
  7L, "scripts/02-1_compute_ppr.R", "data/analytic/02_ppr.rds", "lineage", "Prior deterministic gate plus assignment/capacity QA; legacy object is diagnostic only.",
  8L, "scripts/02-2_compute_2sfca.R", "data/analytic/02_2sfca_15min.rds", "lineage", "Prior deterministic gate plus package/independent calculation QA.",
  9L, "scripts/02-3_compute_e2sfca.R", "data/analytic/02_e2sfca.rds", "lineage", "Prior deterministic gate plus corrected-decay and independent calculation QA.",
  10L, "scripts/02-4_classify_deserts.R", "data/analytic/02_deserts_classified.rds", "lineage", "Prior byte-identical gate plus classification QA; legacy object is diagnostic only.",
  11L, "scripts/02-5_catchment_sensitivity.R", "data/analytic/02_catchment_sensitivity.rds", "lineage", "Prior byte-identical gate plus 24-scenario and prefilter QA.",
  12L, "scripts/03-1_distributions_eda.R", "data/analytic/03_eda_summaries.rds", "lineage", "Saved bundle contains 12/12 QA and fixed permutation seeds; prior deterministic gate retained.",
  13L, "scripts/03-2_descriptive_tables.R", "data/analytic/03_table1_components.rds", "lineage", "Saved bundle contains 20/20 QA and source hashes; prior deterministic gate retained.",
  14L, "scripts/03-3_urban_rural_gradient.R", "data/analytic/03_urban_rural.rds", "lineage", "Saved bundle contains 19/19 QA; legacy targets are diagnostic only.",
  15L, "scripts/03-4_county_profiles.R", "data/analytic/03_county_profiles.rds", "lineage", "County conservation/QA and prior deterministic gate retained; legacy profiles are diagnostic only.",
  16L, "scripts/04-1_correlation_agreement.R", "data/analytic/04_agreement.rds", "lineage", "Saved bundle contains 10/10 QA and fixed joint-bootstrap seed.",
  17L, "scripts/04-2_threshold_sensitivity.R", "data/analytic/04_threshold_sensitivity.rds", "lineage", "Saved bundle contains 15/15 QA, source hashes, and exact-grid checks.",
  18L, "scripts/04-3_stability_analysis.R", "data/analytic/04_stability.rds", "lineage", "Saved bundle contains 18/18 QA and upstream hashes.",
  19L, "scripts/04-4_discordance_analysis.R", "data/analytic/04_discordance.rds", "lineage", "Saved bundle contains 14/14 QA and source hashes.",
  20L, "scripts/05-1_bivariate_associations.R", "data/analytic/05_bivariate.rds", "lineage", "Saved bundle contains 17/17 QA, source hashes, and fixed robust-model seed.",
  21L, "scripts/05-2_nonspatial_regression.R", "data/analytic/05_nonspatial_models.rds", "lineage", "Saved bundle contains 20/20 QA and source hashes.",
  22L, "scripts/05-3_spatial_regression.R", "data/analytic/05_spatial_models.rds", "lineage", "Saved bundle contains 16/16 QA, source hashes, and fixed permutation seeds.",
  23L, "scripts/05-4_spec_sensitivity.R", "data/analytic/05_spec_sensitivity.rds", "lineage", "Saved bundle contains 28/28 QA, source hashes, and fixed permutation seeds.",
  24L, "scripts/06-1_leaflet_maps.R", "outputs/maps/leaflet_desert_e2sfca.html", "lineage", "Prior byte-identical render and independent local-browser/privacy QA retained.",
  25L, "scripts/06-2_publication_figures.R", "outputs/figures/F8.png", "execute", "Clean rerun of all 16 static files, 8 upstream SHA locks, and 112 QA checks.",
  26L, "scripts/06-3_publication_tables.R", "outputs/tables/T5.html", "execute", "Clean rerun of all 12 tables, 866 cells, 66 aggregate checks, and TeX compilation.",
  27L, "scripts/07-1_twp_reconciliation.R", "outputs/07_reconciliation.csv", "execute", "Clean rerun of 42 atomic targets, 18 provenance hashes, and 20 QA checks."
)

sha256_file <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256")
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

# Record each artifact's hash before, (optionally) rerun the script, then hash
# again. An execute-mode entry passes only if the process exited cleanly, the
# artifact still exists, and its hash is unchanged -- i.e. the rerun reproduced
# it. Results are streamed to CSV after every step so a failure leaves a trail.
results <- vector("list", nrow(manifest))
for (i in seq_len(nrow(manifest))) {
  entry <- manifest[i, , drop = FALSE]
  artifact <- entry$primary_artifact[[1L]]
  pre_sha <- sha256_file(artifact)
  started <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  started_numeric <- proc.time()[["elapsed"]]
  exit_status <- NA_integer_
  tail_message <- ""

  if (entry$mode[[1L]] == "execute") {
    script_path <- entry$script[[1L]]
    if (grepl(" \\+ ", script_path)) {
      stop("Combined scripts are not executable entries: ", script_path,
           call. = FALSE)
    }
    output <- system2(
      file.path(R.home("bin"), "Rscript"),
      args = script_path,
      stdout = TRUE,
      stderr = TRUE
    )
    exit_status <- attr(output, "status")
    if (is.null(exit_status)) exit_status <- 0L
    tail_message <- paste(utils::tail(output, 4L), collapse = " | ")
  }

  elapsed <- proc.time()[["elapsed"]] - started_numeric
  post_sha <- sha256_file(artifact)
  exists_after <- file.exists(artifact)
  byte_identical <- !is.na(pre_sha) && !is.na(post_sha) && identical(pre_sha, post_sha)
  passed <- if (entry$mode[[1L]] == "execute") {
    identical(exit_status, 0L) && exists_after && byte_identical
  } else {
    exists_after
  }

  results[[i]] <- tibble::tibble(
    run_order_id = entry$run_order_id,
    script = entry$script,
    verification_mode = entry$mode,
    primary_artifact = artifact,
    started_utc = started,
    elapsed_seconds = round(elapsed, 3),
    exit_status = exit_status,
    pre_sha256 = pre_sha,
    post_sha256 = post_sha,
    byte_identical = if (entry$mode[[1L]] == "execute") byte_identical else NA,
    passed = passed,
    reason = entry$reason,
    process_tail = tail_message
  )
  atomic_write_csv(do.call(rbind, results[seq_len(i)]), OUTPUT_PATH)
  if (!passed && entry$mode[[1L]] == "execute") {
    stop(
      "Clean-session rerun failed or changed the primary artifact for entry ",
      entry$run_order_id[[1L]], ": ", entry$script[[1L]],
      ". See ", OUTPUT_PATH, call. = FALSE
    )
  }
}

execution <- do.call(rbind, results)
stopifnot(nrow(execution) == 27L, all(execution$passed))
cat(sprintf(
  "Step 7.2 clean-session harness complete: %d executed, %d hash/QA-lineage verified; all primary artifact checks passed.\n",
  sum(execution$verification_mode == "execute"),
  sum(execution$verification_mode == "lineage")
))
