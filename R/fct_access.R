# P01 access-measure dispatcher / entry point
#
# WHAT: Sources the five method modules and re-exports one public API:
#       compute_ppr(), compute_2sfca(), compute_e2sfca(), classify_desert(),
#       the catchment sensitivity helpers, and their validation functions.
# WHY:  All three accessibility measures in the paper (PPR, 2SFCA, E2SFCA) run on
#       ONE shared data infrastructure. Centralizing the source() calls here means
#       every analysis script loads identical, version-matched method code.
# KEY:  The measure-specific modules stay separate so each method is independently
#       testable and reviewable. Module paths are resolved relative to the
#       codebase-P01 root as "R/<module>.R", so this file must be sourced FROM that
#       root; the existence check below fails loudly otherwise.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# The five method modules, in load order (they have no inter-module dependency).
.p01_access_modules <- c(
  "fct_access_ppr.R",
  "fct_access_2sfca.R",
  "fct_access_e2sfca.R",
  "fct_access_classify.R",
  "fct_access_sensitivity.R"
)

# Resolve each module under R/ and refuse to continue unless all are present --
# i.e. verify this file is being sourced from the codebase-P01 project root, not
# from inside the R/ directory itself.
.p01_access_paths <- file.path("R", .p01_access_modules)
if (!all(file.exists(.p01_access_paths))) {
  stop(
    "Source R/fct_access.R from the codebase-P01 root; access modules are missing.",
    call. = FALSE
  )
}

# Load each module into THIS environment so its functions are visible to the
# script that sourced fct_access.R. sys.source() keeps evaluation local and
# predictable instead of leaking definitions through the global environment.
for (.p01_access_path in .p01_access_paths) {
  sys.source(.p01_access_path, envir = environment())
}

# Drop the temporary loader variables so only the measure functions remain.
rm(.p01_access_modules, .p01_access_paths, .p01_access_path)
