#!/usr/bin/env Rscript
# ===========================================================================
# verify_outputs.R -- integrity check for the shipped results.
#
# Recomputes the SHA-256 of every committed result and compares it against the
# ledger in manifest/pipeline_manifest.csv. Rows marked "restricted" or
# "public-fetch" are source inputs that this package does not ship; they are
# skipped unless you have placed them locally.
#
# Usage (from the repository root):
#   Rscript manifest/verify_outputs.R
# Exit status is 0 if every committed file matches, 1 otherwise -- so this can
# gate a build or a release. Base R only; no external packages required.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ===========================================================================

# --- Resolve the repository root (works from anywhere) ----------------------
resolve_root <- function() {
  if (requireNamespace("here", quietly = TRUE)) {
    r <- tryCatch(here::here(), error = function(e) NA_character_)
    if (!is.na(r)) return(r)
  }
  getwd()
}
root <- resolve_root()

manifest_path <- file.path(root, "manifest", "pipeline_manifest.csv")
if (!file.exists(manifest_path)) {
  stop("Cannot find manifest/pipeline_manifest.csv under ", root, call. = FALSE)
}

# --- SHA-256 with a three-tier backend --------------------------------------
# Prefer base R's tools::sha256sum; fall back to the digest package, then to a
# command-line shasum / sha256sum. Returns a lowercase 64-hex string.
sha256_file <- function(path) {
  val <- tryCatch(unname(tools::sha256sum(path)), error = function(e) NA_character_)
  if (!is.na(val)) return(val)
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(file = path, algo = "sha256"))
  }
  for (bin in c("sha256sum", "shasum")) {
    exe <- Sys.which(bin)
    if (nzchar(exe)) {
      args <- if (bin == "shasum") c("-a", "256", path) else path
      out <- suppressWarnings(system2(exe, shQuote(args), stdout = TRUE, stderr = TRUE))
      if (length(out)) return(sub("\\s.*$", "", out[1]))
    }
  }
  stop("No SHA-256 backend available (tools/digest/shasum).", call. = FALSE)
}

# --- Read and validate the ledger -------------------------------------------
ledger <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
required <- c("layer", "path", "sha256", "bytes", "availability", "role")
if (!all(required %in% names(ledger))) {
  stop("pipeline_manifest.csv is missing required columns: ",
       paste(setdiff(required, names(ledger)), collapse = ", "), call. = FALSE)
}

n_ok <- 0L; n_fail <- 0L; n_skip <- 0L
cat("Verifying shipped results against manifest/pipeline_manifest.csv\n")
cat(strrep("-", 72), "\n", sep = "")

for (i in seq_len(nrow(ledger))) {
  path <- ledger$path[i]
  availability <- ledger$availability[i]
  expected <- tolower(trimws(ledger$sha256[i]))
  full <- file.path(root, path)

  # Source inputs are not shipped; skip unless present locally.
  if (availability != "committed") {
    if (!file.exists(full)) {
      n_skip <- n_skip + 1L
      cat(sprintf("[skip] %-58s (%s, not present)\n", path, availability))
      next
    }
  }

  if (!file.exists(full)) {
    n_fail <- n_fail + 1L
    cat(sprintf("[FAIL] %-58s MISSING\n", path))
    next
  }

  actual <- tolower(sha256_file(full))
  if (identical(actual, expected)) {
    n_ok <- n_ok + 1L
    cat(sprintf("[ ok ] %s\n", path))
  } else {
    n_fail <- n_fail + 1L
    cat(sprintf("[FAIL] %-58s HASH MISMATCH\n", path))
    cat(sprintf("        expected %s\n        actual   %s\n", expected, actual))
  }
}

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d OK, %d FAIL, %d skipped (source inputs not shipped)\n",
            n_ok, n_fail, n_skip))

if (n_fail > 0L) {
  quit(status = 1L)
}
invisible(NULL)
