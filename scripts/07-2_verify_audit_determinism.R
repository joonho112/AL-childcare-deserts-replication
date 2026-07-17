#!/usr/bin/env Rscript

# ============================================================================
# Step 7.2 (harness) — Byte-determinism check for the audit generator
#
# WHAT: Hashes the audit's deterministic outputs, reruns 07-2_repro_audit.R in a
#       clean process, and requires every one of those output hashes to be
#       unchanged and the key registry to be untouched.
# WHY:  The Step 7.2 audit certifies the whole package, so the audit itself must
#       be proven reproducible and non-mutating -- otherwise "PASS" would depend
#       on when or how it was run.
# INPUTS / OUTPUTS:
#       reads the audit's output files  ->
#       outputs/tables/07_repro_audit_determinism.csv.
# KEY:  07_repro_execution.csv (wall-clock timing, an audit trail rather than a
#       result) is intentionally excluded from the determinism set. A changed
#       output hash OR any change to key_numbers.csv is a hard failure.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# Independent byte-determinism check for the Step 7.2 audit generator.

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "readr", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!file.exists("scripts/07-2_repro_audit.R")) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}

OUTPUT_PATH <- "outputs/tables/07_repro_audit_determinism.csv"
AUDIT_OUTPUTS <- c(
  "outputs/07_repro_audit.md",
  "outputs/07_sessionInfo.txt",
  "outputs/key_numbers.sha256",
  "outputs/tables/07_repro_script_audit.csv",
  "outputs/tables/07_repro_artifact_hashes.csv",
  "outputs/tables/07_repro_lineage.csv",
  "outputs/tables/07_repro_key_coverage.csv",
  "outputs/tables/07_repro_key_corrections.csv",
  "outputs/tables/07_repro_environment.csv",
  "outputs/tables/07_repro_crs_seed.csv",
  "outputs/tables/07_repro_security.csv",
  "outputs/tables/07_repro_qa_summary.csv",
  "outputs/tables/07_repro_audit.rds",
  "outputs/tables/07_repro_key_rebuild_map.csv",
  "outputs/tables/07_repro_key_numbers_rebuilt.csv"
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

missing <- AUDIT_OUTPUTS[!file.exists(AUDIT_OUTPUTS)]
if (length(missing) > 0L) {
  stop("Missing audit output(s): ", paste(missing, collapse = ", "),
       call. = FALSE)
}
# Snapshot the output hashes (and the registry hash) before rerunning, then
# rerun the audit generator in a clean R session and snapshot again. Identical
# hashes prove the generator is deterministic; an unchanged registry proves it
# is read-only with respect to the single source of truth.
pre <- vapply(AUDIT_OUTPUTS, sha256_file, character(1))
key_pre <- sha256_file("outputs/key_numbers.csv")

process_output <- system2(
  file.path(R.home("bin"), "Rscript"),
  args = "scripts/07-2_repro_audit.R",
  stdout = TRUE, stderr = TRUE
)
status <- attr(process_output, "status")
if (is.null(status)) status <- 0L
if (!identical(status, 0L)) {
  stop(
    "Audit generator clean rerun failed: ",
    paste(process_output, collapse = " | "), call. = FALSE
  )
}

post <- vapply(AUDIT_OUTPUTS, sha256_file, character(1))
key_post <- sha256_file("outputs/key_numbers.csv")
result <- tibble::tibble(
  path = AUDIT_OUTPUTS,
  pre_sha256 = unname(pre),
  post_sha256 = unname(post),
  byte_identical = unname(pre == post),
  generator_exit_status = status,
  key_registry_unchanged = identical(key_pre, key_post)
)
atomic_write_csv(result, OUTPUT_PATH)
if (!all(result$byte_identical) || !all(result$key_registry_unchanged)) {
  stop("Audit generator is not byte-deterministic or changed the key registry.",
       call. = FALSE)
}

cat(sprintf(
  "Audit determinism verification complete: %d/%d outputs byte-identical; key registry unchanged.\n",
  sum(result$byte_identical), nrow(result)
))
