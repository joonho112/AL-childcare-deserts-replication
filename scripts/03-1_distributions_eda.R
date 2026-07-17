#!/usr/bin/env Rscript

# Step 3.1 — Score distributions and spatial exploratory data analysis
#
# WHAT: Summarizes the distribution of every supply, demand, and access
#       variable across the reconciled tract universes, then builds spatial
#       weights and computes global Moran's I for the primary E2SFCA score.
# WHY:  Grounds the descriptive results and demonstrates that access is
#       spatially clustered rather than randomly scattered -- the empirical
#       premise for mapping deserts at all.
# INPUTS / OUTPUTS:
#   in : data/analytic/01_analytic_master_tract.rds (canonical 1,436 tracts),
#        data/analytic/02_deserts_classified.rds  (access scores + flags),
#        data/analytic/01_supply_providers.rds    (2,164 providers)
#   out: data/analytic/03_eda_summaries.rds
#        + outputs/tables/03_eda_*.csv + outputs/figures/03_eda_*.png
# KEY:  Four universes are reconciled and must stay fixed -- 1,436 all tracts,
#       1,409 reporting (nonzero under-5 demand), 804 low-CV, 605 high-CV.
#       Global Moran's I is a single number measuring whether tracts near one
#       another carry similar access values (positive = spatial clustering,
#       0 = no spatial pattern). It is reported under two neighbor definitions:
#       first-order Queen contiguity (primary; tracts sharing any boundary
#       point are neighbors) and a symmetrized 4-nearest-neighbor graph
#       (fallback that keeps island tracts connected). The legacy 0.39 value
#       is a directional diagnostic only, never a reproduction target.
#
# Run from the codebase-P01 root after Step 2.4:
#   Rscript scripts/03-1_distributions_eda.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "ggplot2", "readr", "sf", "spdep", "tibble", "tidyr"
)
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
    !file.exists(file.path("R", "fct_eda.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_eda.R"))

# Reproducibility guardrails. These frozen counts are re-asserted throughout the
# script, so any upstream change to the tract, provider, or demand universe fails
# loudly here instead of silently shifting a published number.
EXPECTED_TRACTS <- 1436L
EXPECTED_REPORTING_TRACTS <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_PROVIDERS <- 2164L
# Spatial-weights and Moran settings. Queen contiguity snaps boundaries within
# 1 m to absorb sliver gaps; the kNN fallback links each tract to its 4 nearest.
# MORAN_NSIM permutations under the fixed MORAN_SEED_BASE make the Monte Carlo
# p-value exactly reproducible from run to run.
QUEEN_SNAP_METERS <- 1
K_NEIGHBORS <- 4L
MORAN_NSIM <- 999L
MORAN_SEED_BASE <- 31012026L

MASTER_PATH <- p01_path("data", "analytic", "01_analytic_master_tract.rds")
CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
SUPPLY_PATH <- p01_path("data", "analytic", "01_supply_providers.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "03_eda_summaries.rds")
TABLE_DIR <- p01_path("outputs", "tables")
FIGURE_DIR <- p01_path("outputs", "figures")

dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)

# Atomic writers: serialize to a temp file, then rename into place, so a run
# interrupted mid-write can never leave a half-written analytic artifact behind.
atomic_save_rds <- function(object, path) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  saveRDS(object, temporary_path, compress = "xz", version = 3)
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

atomic_write_csv <- function(object, path) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  readr::write_csv(object, temporary_path, na = "")
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

# Lightweight QA ledger: each add_qa() call appends one pass/fail row, and the
# run aborts near the end if any row failed, so nothing is written on a bad check.
qa_rows <- list()
add_qa <- function(check_id, expected, observed, passed, note = "") {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    passed = isTRUE(passed),
    note = as.character(note)
  )
  invisible(passed)
}

# Load the canonical inputs, then gate them hard: correct class, projected CRS
# (EPSG:26930), exact row counts, required columns, unique GEOIDs, valid
# non-empty geometry, and byte-identical geometry between master and classified.
# The stop_unless() gates below are intentional guardrails, not boilerplate.
master <- readRDS(MASTER_PATH)
classified <- readRDS(CLASSIFIED_PATH)
supply <- readRDS(SUPPLY_PATH)

stop_unless(inherits(master, "sf"), "Canonical tract master must be sf.")
stop_unless(inherits(classified, "sf"), "Classified tract input must be sf.")
stop_unless(inherits(supply, "sf"), "Supply input must be sf.")
stop_unless(sf::st_crs(master)$epsg == 26930L, "Master CRS must be EPSG:26930.")
stop_unless(sf::st_crs(classified) == sf::st_crs(master),
            "Classified and master CRS differ.")
stop_unless(sf::st_crs(supply) == sf::st_crs(master), "Supply and master CRS differ.")
stop_unless(nrow(master) == EXPECTED_TRACTS, "Canonical tract count changed.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Classified tract count changed.")
stop_unless(nrow(supply) == EXPECTED_PROVIDERS, "Provider count changed.")

required_master <- c(
  "GEOID", "tract_name", "county_fips", "county_name", "total_under5E",
  "cv_under5", "high_cv_flag", "is_zero_demand",
  "reachable_day_slots_within_15min", "geometry"
)
required_classified <- c(
  "GEOID", "desert_reporting_eligible", "access_ppr", "access_2sfca",
  "access_e2sfca", "geometry"
)
required_supply <- c("facility_id", "day_capacity", "geometry")
stop_unless(all(required_master %in% names(master)), "Master lacks EDA fields.")
stop_unless(all(required_classified %in% names(classified)),
            "Classified input lacks access fields.")
stop_unless(all(required_supply %in% names(supply)), "Supply lacks EDA fields.")

canonical_ids <- as.character(master$GEOID)
stop_unless(!anyNA(canonical_ids) && !anyDuplicated(canonical_ids),
            "Canonical GEOIDs are incomplete or duplicated.")
stop_unless(identical(canonical_ids, as.character(classified$GEOID)),
            "Classified input is not in canonical GEOID order.")
stop_unless(!anyNA(supply$facility_id) && !anyDuplicated(supply$facility_id),
            "Provider identifiers are incomplete or duplicated.")
stop_unless(all(sf::st_is_valid(master)) && all(sf::st_is_valid(classified)),
            "Tract geometries must be valid.")
stop_unless(!any(sf::st_is_empty(master)) && !any(sf::st_is_empty(supply)),
            "Input geometries cannot be empty.")
stop_unless(identical(as.character(sf::st_as_binary(sf::st_geometry(master), EWKB = TRUE)),
                      as.character(sf::st_as_binary(sf::st_geometry(classified), EWKB = TRUE))),
            "Classified geometry changed from canonical master.")

master_tab <- sf::st_drop_geometry(master)
classified_tab <- sf::st_drop_geometry(classified)
supply_tab <- sf::st_drop_geometry(supply)

# Universe reconciliation. Exactly 27 zero-demand tracts are carved out, leaving
# the 1,409 reporting tracts; PPR is undefined (NA) where demand is zero, while
# the routed 2SFCA/E2SFCA scores remain finite everywhere.
stop_unless(sum(master_tab$is_zero_demand) == EXPECTED_ZERO_DEMAND,
            "Zero-demand count changed.")
stop_unless(sum(!master_tab$is_zero_demand) == EXPECTED_REPORTING_TRACTS,
            "Reporting-universe count changed.")
stop_unless(identical(!master_tab$is_zero_demand,
                      classified_tab$desert_reporting_eligible),
            "Reporting-universe flag differs from zero-demand rule.")
stop_unless(all(is.finite(classified_tab$access_e2sfca)),
            "E2SFCA must be finite for Moran analysis.")
stop_unless(all(is.finite(classified_tab$access_2sfca)),
            "2SFCA must be finite.")
stop_unless(all(is.na(classified_tab$access_ppr[master_tab$is_zero_demand])),
            "PPR must be undefined for zero-demand tracts.")
stop_unless(all(is.finite(classified_tab$access_ppr[!master_tab$is_zero_demand])),
            "PPR must be finite in the reporting universe.")
stop_unless(all(is.finite(supply_tab$day_capacity)) &&
              all(supply_tab$day_capacity >= 0),
            "Provider day capacity must be finite and nonnegative.")

# Assign each provider to exactly one tract, then derive contained supply without
# relying on a downstream PPR object.
provider_hits <- sf::st_intersects(supply, master)
hit_counts <- lengths(provider_hits)
stop_unless(all(hit_counts == 1L),
            "Each provider must intersect exactly one canonical tract.")
provider_tract_index <- vapply(provider_hits, `[[`, integer(1), 1L)
contained_provider_count <- tabulate(provider_tract_index, nbins = EXPECTED_TRACTS)
contained_day_slots_observed <- rowsum(
  supply_tab$day_capacity,
  group = provider_tract_index,
  reorder = FALSE
)
contained_day_slots <- numeric(EXPECTED_TRACTS)
contained_day_slots[as.integer(rownames(contained_day_slots_observed))] <-
  contained_day_slots_observed[, 1]
stop_unless(sum(contained_provider_count) == EXPECTED_PROVIDERS,
            "Tract provider counts do not reconcile to provider input.")
stop_unless(sum(contained_day_slots) == sum(supply_tab$day_capacity),
            "Tract slots do not reconcile to provider input.")

reporting <- !master_tab$is_zero_demand
low_cv_reporting <- reporting & !master_tab$high_cv_flag
high_cv_reporting <- reporting & master_tab$high_cv_flag

# Assemble every distribution to summarize: provider- and tract-level supply,
# under-5 demand, and (added below) each access score. Access is summarized
# within each universe so the reader can see how the reporting screen reshapes
# the tails.
variable_specs <- list(
  list(domain = "supply_provider", variable = "provider_day_capacity",
       universe = "all_providers", x = supply_tab$day_capacity),
  list(domain = "supply_tract", variable = "contained_provider_count",
       universe = "all_tracts", x = contained_provider_count),
  list(domain = "supply_tract", variable = "contained_day_slots",
       universe = "all_tracts", x = contained_day_slots),
  list(domain = "supply_tract", variable = "reachable_day_slots_15min",
       universe = "all_tracts", x = master_tab$reachable_day_slots_within_15min),
  list(domain = "demand", variable = "under5_children",
       universe = "all_tracts", x = master_tab$total_under5E),
  list(domain = "demand", variable = "under5_children",
       universe = "reporting_nonzero_demand", x = master_tab$total_under5E[reporting])
)

access_vectors <- list(
  ppr = classified_tab$access_ppr,
  `2sfca` = classified_tab$access_2sfca,
  e2sfca = classified_tab$access_e2sfca
)
universe_masks <- list(
  all_tracts = rep(TRUE, EXPECTED_TRACTS),
  reporting_nonzero_demand = reporting,
  reporting_low_cv = low_cv_reporting,
  reporting_high_cv = high_cv_reporting
)
for (method in names(access_vectors)) {
  for (universe in names(universe_masks)) {
    keep <- universe_masks[[universe]]
    variable_specs[[length(variable_specs) + 1L]] <- list(
      domain = "access",
      variable = method,
      universe = universe,
      x = access_vectors[[method]][keep]
    )
  }
}

distribution_summary <- dplyr::bind_rows(lapply(variable_specs, function(spec) {
  summarize_numeric_distribution(spec$x) |>
    dplyr::mutate(
      domain = spec$domain,
      variable = spec$variable,
      universe = spec$universe,
      .before = 1L
    )
}))

# Same access scores, recomputed across all four universes side by side, so the
# desert-relevant statistics (means, zero share, share below the 0.33 threshold)
# can be read directly against one another as the universe is widened or narrowed.
access_universe_sensitivity <- dplyr::bind_rows(lapply(names(access_vectors), function(method) {
  dplyr::bind_rows(lapply(names(universe_masks), function(universe) {
    keep <- universe_masks[[universe]]
    x <- access_vectors[[method]][keep]
    w <- master_tab$total_under5E[keep]
    finite <- is.finite(x)
    tibble::tibble(
      method = method,
      universe = universe,
      n_tracts = sum(keep),
      n_defined = sum(finite),
      mean = mean(x[finite]),
      median = stats::median(x[finite]),
      child_weighted_mean = weighted_mean_safe(x, w),
      n_zero = sum(x[finite] == 0),
      zero_share_defined = mean(x[finite] == 0),
      n_below_desert_threshold = sum(x[finite] < .33),
      share_below_desert_threshold = mean(x[finite] < .33),
      skewness_adjusted_fisher_pearson = adjusted_skewness(x)
    )
  }))
}))

# Preliminary global Moran's I for E2SFCA. Queen contiguity is the substantive
# primary choice. Symmetrized 4-nearest-neighbor (points on tract surfaces) is a
# connected fallback that retains every tract and tests sensitivity to islands.
moran_universes <- list(
  all_tracts = rep(TRUE, EXPECTED_TRACTS),
  reporting_nonzero_demand = reporting,
  reporting_low_cv = low_cv_reporting,
  reporting_high_cv = high_cv_reporting
)
moran_rows <- list()
weights_rows <- list()
membership_rows <- list()
seed_counter <- 0L

# For each universe, build both neighbor graphs and run Moran's I twice. The
# permutation ("Monte Carlo") test reshuffles the access values across tracts
# MORAN_NSIM times and asks how often a reshuffle clusters at least as strongly
# as the real map; a small p means the observed clustering is unlikely by chance.
for (universe in names(moran_universes)) {
  keep <- moran_universes[[universe]]
  spatial_data <- classified[keep, ]
  x <- spatial_data$access_e2sfca
  ids <- as.character(spatial_data$GEOID)

  queen_nb <- suppressWarnings(spdep::poly2nb(
    spatial_data,
    queen = TRUE,
    snap = QUEEN_SNAP_METERS,
    row.names = ids
  ))
  queen_lw <- spdep::nb2listw(
    queen_nb, style = "W", zero.policy = TRUE
  )

  surface_points <- suppressWarnings(sf::st_point_on_surface(spatial_data))
  point_coordinates <- sf::st_coordinates(surface_points)
  knn_nb <- spdep::knn2nb(
    spdep::knearneigh(point_coordinates, k = K_NEIGHBORS),
    row.names = ids,
    sym = TRUE
  )
  knn_lw <- spdep::nb2listw(knn_nb, style = "W", zero.policy = TRUE)

  for (weights_id in c("queen_contiguity", "symmetric_knn4")) {
    nb <- if (weights_id == "queen_contiguity") queen_nb else knn_nb
    lw <- if (weights_id == "queen_contiguity") queen_lw else knn_lw
    seed_counter <- seed_counter + 1L
    diagnostics <- nb_diagnostics(nb, lw, ids, universe, weights_id)
    weights_rows[[length(weights_rows) + 1L]] <- diagnostics$summary
    membership_rows[[length(membership_rows) + 1L]] <- diagnostics$membership
    moran_rows[[length(moran_rows) + 1L]] <- global_moran_result(
      x,
      lw,
      universe = universe,
      weights_id = weights_id,
      seed = MORAN_SEED_BASE + seed_counter,
      nsim = MORAN_NSIM,
      zero_policy = TRUE
    )
  }
}

# Attach the legacy 0.39 Moran benchmark purely as a directional cross-check.
# The freshly rebuilt geometries and weights are authoritative; the delta column
# documents the gap rather than tuning anything to close it.
moran_global <- dplyr::bind_rows(moran_rows) |>
  dplyr::mutate(
    legacy_diagnostic_moran_i = .39,
    delta_from_legacy_diagnostic = .data$moran_i - .data$legacy_diagnostic_moran_i
  )
spatial_weights_qa <- dplyr::bind_rows(weights_rows)
weights_membership <- dplyr::bind_rows(membership_rows)
spatial_components <- weights_membership |>
  dplyr::group_by(.data$universe, .data$weights_id, .data$component_id) |>
  dplyr::summarise(
    n_tracts = dplyr::n(),
    n_islands = sum(.data$is_island),
    first_geoid = min(.data$GEOID),
    last_geoid = max(.data$GEOID),
    .groups = "drop"
  ) |>
  dplyr::arrange(.data$universe, .data$weights_id, .data$component_id)
spatial_islands <- weights_membership |>
  dplyr::filter(.data$is_island) |>
  dplyr::left_join(
    master_tab |>
      dplyr::select(dplyr::all_of(c(
        "GEOID", "tract_name", "county_fips", "county_name"
      ))),
    by = "GEOID"
  ) |>
  dplyr::arrange(.data$universe, .data$weights_id, .data$GEOID)

# Compact diagnostic plots. Log1p makes the PPR upper tail visible without
# discarding extreme values; all tables retain the untransformed scores.
access_plot_data <- tibble::tibble(
  ppr = classified_tab$access_ppr,
  `2SFCA` = classified_tab$access_2sfca,
  E2SFCA = classified_tab$access_e2sfca,
  reporting = reporting
) |>
  dplyr::filter(.data$reporting) |>
  tidyr::pivot_longer(
    cols = c("ppr", "2SFCA", "E2SFCA"),
    names_to = "method",
    values_to = "score"
  )

access_plot <- ggplot2::ggplot(
  access_plot_data,
  ggplot2::aes(x = log1p(.data$score), fill = .data$method)
) +
  ggplot2::geom_histogram(bins = 50, color = "white", linewidth = .15) +
  ggplot2::facet_wrap(~method, scales = "free_y", ncol = 1) +
  ggplot2::scale_fill_manual(values = c("ppr" = "#6A3D9A", "2SFCA" = "#1F78B4",
                                        "E2SFCA" = "#33A02C"), guide = "none") +
  ggplot2::labs(
    x = "log(1 + access score)",
    y = "Tracts",
    title = "Access-score distributions in the reporting universe",
    subtitle = "N = 1,409 nonzero-demand tracts; original-scale statistics are in CSV/RDS"
  ) +
  ggplot2::theme_minimal(base_size = 11)

supply_demand_plot_data <- dplyr::bind_rows(
  tibble::tibble(variable = "Provider day capacity", value = supply_tab$day_capacity),
  tibble::tibble(variable = "Contained tract day slots", value = contained_day_slots),
  tibble::tibble(variable = "Children under 5", value = master_tab$total_under5E)
)
supply_demand_plot <- ggplot2::ggplot(
  supply_demand_plot_data,
  ggplot2::aes(x = log1p(.data$value), fill = .data$variable)
) +
  ggplot2::geom_histogram(bins = 50, color = "white", linewidth = .15) +
  ggplot2::facet_wrap(~variable, scales = "free_y", ncol = 1) +
  ggplot2::scale_fill_manual(
    values = c("Provider day capacity" = "#E31A1C",
               "Contained tract day slots" = "#FF7F00",
               "Children under 5" = "#1F78B4"),
    guide = "none"
  ) +
  ggplot2::labs(
    x = "log(1 + value)", y = "Observations",
    title = "Supply and demand distributions"
  ) +
  ggplot2::theme_minimal(base_size = 11)

access_figure_path <- file.path(FIGURE_DIR, "03_eda_access_distributions.png")
supply_figure_path <- file.path(FIGURE_DIR, "03_eda_supply_demand_distributions.png")
ggplot2::ggsave(access_figure_path, access_plot, width = 7.2, height = 8.5,
                units = "in", dpi = 180, bg = "white")
ggplot2::ggsave(supply_figure_path, supply_demand_plot, width = 7.2, height = 8.5,
                units = "in", dpi = 180, bg = "white")

# Privacy gate: confirm the supply input carries no name/address/phone/email/
# contact field before any derived summary is written to the public package.
pii_pattern <- "(^|_)(name|address|phone|email|contact)(_|$)"
pii_fields <- grep(pii_pattern, names(supply), value = TRUE, ignore.case = TRUE)

add_qa("canonical_tract_rows", EXPECTED_TRACTS, nrow(master),
       nrow(master) == EXPECTED_TRACTS)
add_qa("reporting_rows", EXPECTED_REPORTING_TRACTS, sum(reporting),
       sum(reporting) == EXPECTED_REPORTING_TRACTS,
       "Reporting excludes only 27 zero-demand tracts.")
add_qa("provider_rows", EXPECTED_PROVIDERS, nrow(supply),
       nrow(supply) == EXPECTED_PROVIDERS)
add_qa("provider_one_tract_assignment", "all providers", sum(hit_counts == 1L),
       all(hit_counts == 1L))
add_qa("provider_capacity_reconciliation", sum(supply_tab$day_capacity),
       sum(contained_day_slots),
       identical(as.numeric(sum(supply_tab$day_capacity)),
                 as.numeric(sum(contained_day_slots))))
add_qa("canonical_geometry_valid", TRUE, all(sf::st_is_valid(master)),
       all(sf::st_is_valid(master)))
add_qa("access_finite_reporting", "all methods", "all methods",
       all(is.finite(classified_tab$access_ppr[reporting])) &&
         all(is.finite(classified_tab$access_2sfca[reporting])) &&
         all(is.finite(classified_tab$access_e2sfca[reporting])))
add_qa("queen_topology_symmetric", TRUE,
       all(spatial_weights_qa$topology_symmetric[
         spatial_weights_qa$weights_id == "queen_contiguity"
       ]),
       all(spatial_weights_qa$topology_symmetric[
         spatial_weights_qa$weights_id == "queen_contiguity"
       ]))
add_qa("knn4_topology_symmetric", TRUE,
       all(spatial_weights_qa$topology_symmetric[
         spatial_weights_qa$weights_id == "symmetric_knn4"
       ]),
       all(spatial_weights_qa$topology_symmetric[
         spatial_weights_qa$weights_id == "symmetric_knn4"
       ]))
add_qa("row_standardization_nonislands", TRUE,
       all(spatial_weights_qa$row_standardized_nonislands),
       all(spatial_weights_qa$row_standardized_nonislands),
       "Every non-island row sums to one; Queen islands have zero rows.")
add_qa("knn4_connected", "1 component in each universe",
       paste(spatial_weights_qa$n_components[
         spatial_weights_qa$weights_id == "symmetric_knn4"
       ], collapse = ","),
       all(spatial_weights_qa$n_components[
         spatial_weights_qa$weights_id == "symmetric_knn4"
       ] == 1L))
add_qa("no_pii_fields_in_supply_input", "none", paste(pii_fields, collapse = ","),
       length(pii_fields) == 0L,
       "Regex checks name/address/phone/email/contact field names.")

# Fail-closed gate: abort before writing any artifact if a single QA row failed.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "One or more Step 3.1 QA checks failed.")

# Provenance metadata travels with the RDS: universe sizes, the exact spatial-
# weights and inference recipe, the legacy-benchmark caveat, the skewness
# definition, and SHA-256 hashes of all three inputs so a rerun can prove it
# consumed byte-identical inputs.
metadata <- list(
  script = "scripts/03-1_distributions_eda.R",
  script_version = "1.0.0",
  universes = c(
    all_tracts = EXPECTED_TRACTS,
    reporting_nonzero_demand = EXPECTED_REPORTING_TRACTS,
    reporting_low_cv = sum(low_cv_reporting),
    reporting_high_cv = sum(high_cv_reporting)
  ),
  spatial_weights = list(
    primary = paste0(
      "First-order Queen polygon contiguity, snap=", QUEEN_SNAP_METERS,
      " meter, row-standardized W, zero.policy=TRUE"
    ),
    connectivity_sensitivity = paste0(
      "Symmetrized ", K_NEIGHBORS,
      "-nearest-neighbor graph using projected tract point-on-surface coordinates, ",
      "row-standardized W"
    ),
    inference = paste0(
      "Randomization analytic test plus ", MORAN_NSIM,
      " fixed-seed Monte Carlo permutations; one-sided positive autocorrelation"
    )
  ),
  legacy_moran_diagnostic = list(
    benchmark = .39,
    interpretation = paste(
      "Approximate legacy value used only as a directional diagnostic;",
      "fresh geometries, accessibility scores, and explicitly rebuilt weights",
      "are authoritative and are not tuned to reproduce it."
    )
  ),
  skewness_definition = paste(
    "Bias-adjusted Fisher-Pearson sample coefficient:",
    "sqrt(n(n-1))/(n-2) times the third standardized central moment."
  ),
  input_sha256 = c(
    master = digest::digest(file = MASTER_PATH, algo = "sha256"),
    classified = digest::digest(file = CLASSIFIED_PATH, algo = "sha256"),
    supply = digest::digest(file = SUPPLY_PATH, algo = "sha256")
  )
)

eda_summaries <- list(
  metadata = metadata,
  distribution_summary = distribution_summary,
  access_universe_sensitivity = access_universe_sensitivity,
  moran_global = moran_global,
  spatial_weights_qa = spatial_weights_qa,
  spatial_components = spatial_components,
  spatial_islands = spatial_islands,
  spatial_weights_membership = weights_membership,
  supply_assignment = tibble::tibble(
    GEOID = canonical_ids,
    n_contained_providers = contained_provider_count,
    contained_day_slots = contained_day_slots
  ),
  qa = qa
)

atomic_save_rds(eda_summaries, OUTPUT_PATH)
atomic_write_csv(distribution_summary,
                 file.path(TABLE_DIR, "03_eda_distribution_summary.csv"))
atomic_write_csv(access_universe_sensitivity,
                 file.path(TABLE_DIR, "03_eda_access_universe_sensitivity.csv"))
atomic_write_csv(moran_global,
                 file.path(TABLE_DIR, "03_eda_moran_global.csv"))
atomic_write_csv(spatial_weights_qa,
                 file.path(TABLE_DIR, "03_eda_spatial_weights_qa.csv"))
atomic_write_csv(spatial_components,
                 file.path(TABLE_DIR, "03_eda_components.csv"))
atomic_write_csv(spatial_islands,
                 file.path(TABLE_DIR, "03_eda_islands.csv"))
atomic_write_csv(qa, file.path(TABLE_DIR, "03_eda_qa.csv"))

message("Step 3.1 complete.")
message("  Tracts: ", EXPECTED_TRACTS, " (reporting: ",
        EXPECTED_REPORTING_TRACTS, "; low-CV: ", sum(low_cv_reporting), ")")
message("  Providers: ", EXPECTED_PROVIDERS,
        "; day slots: ", sum(contained_day_slots))
primary_moran <- moran_global |>
  dplyr::filter(.data$universe == "all_tracts",
                .data$weights_id == "queen_contiguity")
message("  E2SFCA Moran's I (all tracts, Queen): ",
        format(primary_moran$moran_i, digits = 7),
        "; permutation p = ", primary_moran$permutation_p_greater)
message("  Output: ", OUTPUT_PATH)
