#!/usr/bin/env Rscript

# ============================================================================
# Step 5.3 — Spatial regression: residual dependence, then SAR vs SEM
#
# WHAT: (1) Tests whether the Step 5.2 full OLS leaves spatial structure in its
#       residuals -- Moran's I plus adjusted Rao score tests that point toward a
#       lag or an error specification. (2) Fits a spatial lag model (SAR) and a
#       spatial error model (SEM) by maximum likelihood with identical terms,
#       sample, and Queen weights, and compares them by AIC. SEM is preferred
#       (AIC -750.4); SAR rho = 0.380, SEM lambda = 0.464.
# WHY:  Child-care access is strongly clustered across tracts, so ordinary OLS
#       standard errors are untrustworthy. This step confirms the clustering and
#       reports spatially-informed associations for the paper.
# INPUTS / OUTPUTS:
#       05_nonspatial_models.rds + 01_analytic_master_tract.rds +
#       03_eda_summaries.rds  ->  05_spatial_weights.rds + 05_spatial_models.rds
#       and outputs/tables/05_spatial_*.csv.
# KEY:  (1) The Queen-contiguity graph (tracts sharing any boundary point are
#       neighbors) is built on ALL 1,436 polygons then SUBSET -- never rebuilt --
#       to the 1,397 model order, so its topology reproduces Step 3.1 exactly.
#       (2) The lone island tract is kept via zero.policy = TRUE (it contributes
#       zero spatial lag). (3) Moran tests use fixed-seed permutations.
#       (4) SAR = "outcome depends on neighbors' outcome" (parameter rho);
#       SEM = "unobserved spatial nuisance in the errors" (parameter lambda).
#       (5) Runtime timing matrices are stripped before saving so the model RDS
#       hashes are deterministic across reruns; legacy targets are diagnostic.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 5.3: Queen-contiguity residual diagnostics and SAR/SEM models.
#
# Run from the codebase-P01 root after Step 5.2:
#   Rscript scripts/05-3_spatial_regression.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "readr", "sf", "spdep", "spatialreg", "tibble"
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
    !file.exists(file.path("R", "fct_spatial_models.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_spatial_models.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_MODEL_N <- 1397L
EXPECTED_PREDICTORS_FULL <- 15L
EXPECTED_PREDICTORS_GEO <- 3L
EXPECTED_EPSG <- 26930L
# Spatial-weight settings, all frozen: snap=1 m tolerates sliver gaps between
# polygons when deciding contiguity; style "W" row-standardizes weights so each
# tract's neighbors sum to 1; zero.policy=TRUE keeps islands (0 neighbors)
# instead of erroring. Moran significance uses 9,999 permutations off a fixed
# seed base so the reported p-values reproduce exactly.
QUEEN_SNAP_METERS <- 1
WEIGHTS_STYLE <- "W"
ZERO_POLICY <- TRUE
MORAN_NSIM <- 9999L
MORAN_SEED_BASE <- 53012026L
NUMERIC_TOLERANCE <- 1e-10

NONSPATIAL_PATH <- p01_path(
  "data", "analytic", "05_nonspatial_models.rds"
)
MASTER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_tract.rds"
)
EDA_PATH <- p01_path("data", "analytic", "03_eda_summaries.rds")
WEIGHTS_PATH <- p01_path("data", "analytic", "05_spatial_weights.rds")
OUTPUT_PATH <- p01_path("data", "analytic", "05_spatial_models.rds")

WEIGHTS_SUMMARY_PATH <- p01_path(
  "outputs", "tables", "05_spatial_weights_summary.csv"
)
MEMBERSHIP_PATH <- p01_path(
  "outputs", "tables", "05_spatial_weights_membership.csv"
)
COMPONENT_PATH <- p01_path(
  "outputs", "tables", "05_spatial_components.csv"
)
ISLAND_PATH <- p01_path("outputs", "tables", "05_spatial_islands.csv")
TOPOLOGY_PATH <- p01_path(
  "outputs", "tables", "05_spatial_topology_reconciliation.csv"
)
MORAN_PATH <- p01_path(
  "outputs", "tables", "05_spatial_residual_moran.csv"
)
RS_PATH <- p01_path("outputs", "tables", "05_spatial_rao_score.csv")
SPECIFICATION_PATH <- p01_path(
  "outputs", "tables", "05_spatial_model_specification.csv"
)
FIT_PATH <- p01_path("outputs", "tables", "05_spatial_model_fit.csv")
COEFFICIENT_PATH <- p01_path(
  "outputs", "tables", "05_spatial_coefficients.csv"
)
PARAMETER_PATH <- p01_path(
  "outputs", "tables", "05_spatial_parameters.csv"
)
IMPACTS_PATH <- p01_path("outputs", "tables", "05_spatial_impacts.csv")
CONVERGENCE_PATH <- p01_path(
  "outputs", "tables", "05_spatial_convergence.csv"
)
LEGACY_PATH <- p01_path(
  "outputs", "tables", "05_spatial_legacy_diagnostic.csv"
)
QA_PATH <- p01_path("outputs", "tables", "05_spatial_qa.csv")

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

qa_rows <- list()
add_qa <- function(check_id, expected, observed, tolerance, passed, note = "") {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    tolerance = as.character(tolerance),
    passed = isTRUE(passed),
    note = as.character(note)
  )
  invisible(passed)
}

nonspatial <- readRDS(NONSPATIAL_PATH)
master <- readRDS(MASTER_PATH)
eda <- readRDS(EDA_PATH)

stop_unless(is.list(nonspatial) &&
              all(c("metadata", "model_frame", "models",
                    "predictor_dictionary") %in% names(nonspatial)),
            "Step 5.2 canonical bundle is incomplete.")
stop_unless(inherits(master, "sf") && nrow(master) == EXPECTED_TRACTS,
            "Canonical tract master changed.")
stop_unless(sf::st_crs(master)$epsg == EXPECTED_EPSG,
            "Canonical tract CRS must be EPSG:26930.")
stop_unless(all(sf::st_is_valid(master)) && !any(sf::st_is_empty(master)),
            "Canonical tract geometries must be valid and nonempty.")
stop_unless(is.list(eda) &&
              all(c("metadata", "spatial_weights_qa",
                    "spatial_weights_membership") %in% names(eda)),
            "Step 3.1 spatial diagnostics are unavailable.")

input_hashes <- c(
  nonspatial = digest::digest(file = NONSPATIAL_PATH, algo = "sha256"),
  master = digest::digest(file = MASTER_PATH, algo = "sha256"),
  eda = digest::digest(file = EDA_PATH, algo = "sha256")
)
stop_unless(
  identical(unname(eda$metadata$input_sha256[["master"]]),
            unname(input_hashes[["master"]])),
  "Step 3.1 and current master hashes differ."
)

canonical_ids <- as.character(master$GEOID)
model_frame <- nonspatial$model_frame
model_ids <- as.character(model_frame$GEOID)
stop_unless(!anyNA(canonical_ids) && !anyDuplicated(canonical_ids) &&
              identical(canonical_ids, sort(canonical_ids)),
            "Canonical master GEOIDs are invalid or unsorted.")
stop_unless(nrow(model_frame) == EXPECTED_MODEL_N &&
              !anyNA(model_ids) && !anyDuplicated(model_ids) &&
              identical(model_ids, sort(model_ids)),
            "Step 5.2 model-frame GEOIDs changed or are not canonical order.")
stop_unless(all(model_ids %in% canonical_ids),
            "Step 5.2 contains a GEOID outside the canonical master.")

# Rebuild the exact Step 3.1 first-order Queen graph on all 1,436 polygons,
# then subset it (without reconstructing adjacency on a different universe) to
# the Step 5.2 complete-case order.
full_nb <- suppressWarnings(spdep::poly2nb(
  master,
  queen = TRUE,
  snap = QUEEN_SNAP_METERS,
  row.names = canonical_ids
))
full_lw <- spdep::nb2listw(
  full_nb, style = WEIGHTS_STYLE, zero.policy = ZERO_POLICY
)
model_keep <- canonical_ids %in% model_ids
stop_unless(identical(canonical_ids[model_keep], model_ids),
            "Logical subset does not preserve Step 5.2 model order.")
model_nb <- spdep::subset.nb(full_nb, subset = model_keep)
model_lw <- spdep::nb2listw(
  model_nb, style = WEIGHTS_STYLE, zero.policy = ZERO_POLICY
)
stop_unless(identical(attr(model_nb, "region.id"), model_ids) &&
              identical(attr(model_lw, "region.id"), model_ids),
            "Model spatial weights do not align to Step 5.2 GEOID order.")

weights_summary <- dplyr::bind_rows(
  spatial_nb_summary(full_nb, full_lw, "canonical_all_tracts"),
  spatial_nb_summary(model_nb, model_lw, "step5_2_shared_complete_case")
) |>
  dplyr::mutate(
    contiguity = "first_order_queen",
    queen_snap_meters = QUEEN_SNAP_METERS,
    construction = dplyr::if_else(
      .data$universe == "canonical_all_tracts",
      "poly2nb on canonical 1436 EPSG:26930 polygons",
      "subset.nb from canonical graph to Step 5.2 GEOID order"
    )
  )

full_membership <- spatial_nb_membership(
  full_nb, canonical_ids, "canonical_all_tracts"
)
model_membership <- spatial_nb_membership(
  model_nb, model_ids, "step5_2_shared_complete_case"
)
membership <- dplyr::bind_rows(full_membership, model_membership)
components <- spatial_component_summary(membership)
islands <- membership |>
  dplyr::filter(.data$is_island) |>
  dplyr::left_join(
    sf::st_drop_geometry(master) |>
      dplyr::select("GEOID", "tract_name", "county_fips", "county_name",
                    "total_under5E", "is_zero_demand"),
    by = "GEOID"
  ) |>
  dplyr::arrange(.data$universe, .data$GEOID)

upstream_membership <- eda$spatial_weights_membership |>
  dplyr::filter(
    .data$universe == "all_tracts",
    .data$weights_id == "queen_contiguity"
  ) |>
  dplyr::arrange(match(.data$GEOID, canonical_ids))
stop_unless(nrow(upstream_membership) == EXPECTED_TRACTS,
            "Step 3.1 full Queen membership is incomplete.")

membership_mismatch <- c(
  GEOID = sum(full_membership$GEOID != upstream_membership$GEOID),
  n_neighbors = sum(
    full_membership$n_neighbors != upstream_membership$n_neighbors
  ),
  component_id = sum(
    full_membership$component_id != upstream_membership$component_id
  ),
  is_island = sum(full_membership$is_island != upstream_membership$is_island)
)
upstream_summary <- eda$spatial_weights_qa |>
  dplyr::filter(
    .data$universe == "all_tracts",
    .data$weights_id == "queen_contiguity"
  )
stop_unless(nrow(upstream_summary) == 1L,
            "Step 3.1 full Queen summary is not unique.")
fresh_full_summary <- weights_summary |>
  dplyr::filter(.data$universe == "canonical_all_tracts")
summary_fields <- c(
  "n_tracts", "n_directed_links", "n_undirected_links", "min_neighbors",
  "median_neighbors", "mean_neighbors", "max_neighbors", "n_islands",
  "n_components", "topology_symmetric", "row_standardized_nonislands",
  "island_row_sums_zero"
)
# Prove the freshly built graph is byte-for-byte the same topology Step 3.1
# recorded (neighbor counts, components, islands, symmetry). If any field
# differs the run stops -- the spatial models must sit on the canonical graph.
topology_reconciliation <- dplyr::bind_rows(
  lapply(summary_fields, function(field) {
    observed <- fresh_full_summary[[field]][[1L]]
    expected <- upstream_summary[[field]][[1L]]
    tibble::tibble(
      scope = "Step3.1 full Queen summary",
      field = field,
      expected = as.character(expected),
      observed = as.character(observed),
      mismatch_count = as.integer(!identical(observed, expected)),
      passed = identical(observed, expected)
    )
  }),
  tibble::tibble(
    scope = "Step3.1 full Queen membership",
    field = names(membership_mismatch),
    expected = "0 mismatches",
    observed = paste0(membership_mismatch, " mismatches"),
    mismatch_count = as.integer(membership_mismatch),
    passed = membership_mismatch == 0L
  )
)
stop_unless(all(topology_reconciliation$passed),
            "Fresh Queen topology differs from Step 3.1.")

model_membership <- model_membership |>
  dplyr::left_join(
    full_membership |>
      dplyr::select(
        "GEOID", full_graph_neighbors = "n_neighbors",
        full_graph_island = "is_island"
      ),
    by = "GEOID"
  ) |>
  dplyr::mutate(
    lost_neighbors_after_complete_case_subset =
      .data$full_graph_neighbors - .data$n_neighbors,
    newly_isolated_after_complete_case_subset =
      .data$is_island & !.data$full_graph_island
  )

weights_qa <- tibble::tribble(
  ~check_id, ~expected, ~observed, ~tolerance, ~passed, ~note,
  "full_topology_matches_step3_1", "all fields", "all fields", "exact",
  all(topology_reconciliation$passed),
  "Fresh full graph reproduces Step 3.1 membership and summary.",
  "model_region_id_order", "Step5.2 GEOID order",
  if (identical(attr(model_nb, "region.id"), model_ids)) "Step5.2 GEOID order" else "mismatch",
  "exact", identical(attr(model_nb, "region.id"), model_ids),
  "Weights were subset from the canonical graph, not rebuilt on selected polygons.",
  "model_weight_style", "W", model_lw$style, "exact",
  identical(model_lw$style, "W"), "Row-standardized weights.",
  "model_zero_policy", "TRUE", as.character(attr(model_lw, "zero.policy")),
  "exact", isTRUE(attr(model_lw, "zero.policy")),
  "Island rows are retained with zero spatial lag.",
  "model_n", as.character(EXPECTED_MODEL_N), as.character(length(model_nb)),
  "exact", length(model_nb) == EXPECTED_MODEL_N,
  "Exact shared complete-case sample.",
  "new_islands_after_subset", "0",
  as.character(sum(model_membership$newly_isolated_after_complete_case_subset)),
  "exact", !any(model_membership$newly_isolated_after_complete_case_subset),
  "The sole model island was already an island in the full graph.",
  "model_row_standardization", "TRUE",
  as.character(weights_summary$row_standardized_nonislands[
    weights_summary$universe == "step5_2_shared_complete_case"
  ]), "1e-12",
  weights_summary$row_standardized_nonislands[
    weights_summary$universe == "step5_2_shared_complete_case"
  ], "Every non-island row sums to one."
)
stop_unless(all(weights_qa$passed), "Spatial-weight QA failed.")

weights_bundle <- list(
  metadata = list(
    contiguity = "first-order Queen polygon contiguity",
    construction_crs = "EPSG:26930",
    queen_snap_meters = QUEEN_SNAP_METERS,
    style = WEIGHTS_STYLE,
    zero_policy = ZERO_POLICY,
    model_subset_rule = paste(
      "Build on canonical 1436 polygons, then subset.nb to the exact",
      "Step 5.2 N=1397 sorted GEOID order."
    ),
    model_n = EXPECTED_MODEL_N,
    model_n_islands = sum(spdep::card(model_nb) == 0L),
    model_n_effective_nonisland =
      EXPECTED_MODEL_N - sum(spdep::card(model_nb) == 0L),
    source_sha256 = input_hashes
  ),
  full_nb = full_nb,
  full_listw = full_lw,
  model_nb = model_nb,
  model_listw = model_lw,
  summary = weights_summary,
  membership = dplyr::bind_rows(full_membership, model_membership),
  components = components,
  islands = islands,
  topology_reconciliation = topology_reconciliation,
  qa = weights_qa
)
dir.create(dirname(WEIGHTS_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(WEIGHTS_SUMMARY_PATH), recursive = TRUE,
           showWarnings = FALSE)
atomic_save_rds(weights_bundle, WEIGHTS_PATH)
weights_hash <- digest::digest(file = WEIGHTS_PATH, algo = "sha256")

# The canonical model frame and exact Step 5.2 formulas are reused. Row names
# are changed only to public GEOIDs so spChk can prove listw/model alignment.
spatial_data <- model_frame
rownames(spatial_data) <- model_ids
full_formula <- stats::formula(nonspatial$models$ols_log1p_full)
geo_formula <- stats::formula(nonspatial$models$ols_log1p_geo)
environment(full_formula) <- baseenv()
environment(geo_formula) <- baseenv()
full_terms <- attr(stats::terms(full_formula), "term.labels")
geo_terms <- attr(stats::terms(geo_formula), "term.labels")
stop_unless(length(full_terms) == EXPECTED_PREDICTORS_FULL &&
              length(geo_terms) == EXPECTED_PREDICTORS_GEO,
            "Step 5.2 predictor battery changed.")

ols_full <- stats::lm(full_formula, data = spatial_data, na.action = stats::na.fail)
ols_geo <- stats::lm(geo_formula, data = spatial_data, na.action = stats::na.fail)
stop_unless(
  max(abs(stats::coef(ols_full) -
            stats::coef(nonspatial$models$ols_log1p_full))) <
    NUMERIC_TOLERANCE &&
    max(abs(stats::residuals(ols_full) -
            stats::residuals(nonspatial$models$ols_log1p_full))) <
    NUMERIC_TOLERANCE,
  "Refitted full OLS does not reproduce Step 5.2."
)

# Rao score (Lagrange multiplier) tests: applied to the OLS residuals, they ask
# which spatial form the data favor without having to fit it first. The
# "adjusted" RSerr/RSlag variants each guard against the other alternative, so
# they discriminate a lag process from an error process. spChk=TRUE forces a
# check that the weights and model rows are aligned by GEOID.
rs_full_capture <- capture_warnings(spdep::lm.RStests(
  ols_full,
  model_lw,
  zero.policy = ZERO_POLICY,
  test = "all",
  spChk = TRUE,
  naSubset = FALSE
))
rs_geo_capture <- capture_warnings(spdep::lm.RStests(
  ols_geo,
  model_lw,
  zero.policy = ZERO_POLICY,
  test = "all",
  spChk = TRUE,
  naSubset = FALSE
))
stop_unless(length(rs_full_capture$warnings) == 0L &&
              length(rs_geo_capture$warnings) == 0L,
            "Rao score diagnostics emitted warnings.")
rao_score <- dplyr::bind_rows(
  extract_rs_tests(
    rs_full_capture$value, "ols_log1p_full_reference", "primary_full"
  ),
  extract_rs_tests(
    rs_geo_capture$value, "ols_log1p_geo_reference", "geo_only_sensitivity"
  )
)

# Fit the two competing spatial models by maximum likelihood (exact "eigen"
# method). lagsarlm = SAR (spatial lag of the outcome); errorsarlm = SEM
# (spatially correlated errors). Both use the identical formula, sample, and
# weights as the OLS so the only difference is the spatial structure. Warnings
# are captured rather than printed, then checked in the convergence QA below.
sar_full_capture <- capture_warnings(spatialreg::lagsarlm(
  full_formula,
  data = spatial_data,
  listw = model_lw,
  method = "eigen",
  zero.policy = ZERO_POLICY,
  na.action = stats::na.fail,
  quiet = TRUE
))
sem_full_capture <- capture_warnings(spatialreg::errorsarlm(
  full_formula,
  data = spatial_data,
  listw = model_lw,
  method = "eigen",
  zero.policy = ZERO_POLICY,
  na.action = stats::na.fail,
  quiet = TRUE
))
sar_geo_capture <- capture_warnings(spatialreg::lagsarlm(
  geo_formula,
  data = spatial_data,
  listw = model_lw,
  method = "eigen",
  zero.policy = ZERO_POLICY,
  na.action = stats::na.fail,
  quiet = TRUE
))
sem_geo_capture <- capture_warnings(spatialreg::errorsarlm(
  geo_formula,
  data = spatial_data,
  listw = model_lw,
  method = "eigen",
  zero.policy = ZERO_POLICY,
  na.action = stats::na.fail,
  quiet = TRUE
))

sar_full <- sar_full_capture$value
sem_full <- sem_full_capture$value
sar_geo <- sar_geo_capture$value
sem_geo <- sem_geo_capture$value
sar_full$call$formula <- full_formula
sem_full$call$formula <- full_formula
sar_geo$call$formula <- geo_formula
sem_geo$call$formula <- geo_formula

convergence <- dplyr::bind_rows(
  spatial_convergence_row(
    sar_full, "sar_lag_full", "primary_full", sar_full_capture$warnings
  ),
  spatial_convergence_row(
    sem_full, "sem_error_full", "primary_full", sem_full_capture$warnings
  ),
  spatial_convergence_row(
    sar_geo, "sar_lag_geo_sensitivity", "geo_only_sensitivity",
    sar_geo_capture$warnings
  ),
  spatial_convergence_row(
    sem_geo, "sem_error_geo_sensitivity", "geo_only_sensitivity",
    sem_geo_capture$warnings
  )
)
stop_unless(all(convergence$numerical_passed),
            "At least one spatial model failed numerical QA.")

residual_vectors <- list(
  list(
    model_id = "ols_log1p_full_reference",
    role = "OLS regression residual",
    value = stats::residuals(ols_full)
  ),
  list(
    model_id = "sar_lag_full",
    role = "SAR innovation residual",
    value = stats::residuals(sar_full)
  ),
  list(
    model_id = "sem_error_full",
    role = "SEM filtered innovation residual returned by spatialreg",
    value = stats::residuals(sem_full)
  ),
  list(
    model_id = "sem_error_full_structural_error_context",
    role = "SEM spatially structured error u; context only, not innovation QA",
    value = as.numeric(
      sem_full$y - sem_full$X %*% sem_full$coefficients
    )
  )
)
# Global Moran's I on each model's residuals: near 0 means the model has
# absorbed the spatial signal; clearly positive means clustering remains. The
# OLS residual is expected to be strongly positive (motivating the spatial
# models); SAR/SEM innovations should be much closer to 0.
residual_moran <- dplyr::bind_rows(lapply(
  seq_along(residual_vectors),
  function(i) {
    spec <- residual_vectors[[i]]
    residual_moran_diagnostic(
      spec$value,
      model_lw,
      model_ids,
      spec$model_id,
      spec$role,
      seed = MORAN_SEED_BASE + i,
      nsim = MORAN_NSIM
    )
  }
))

coefficients <- dplyr::bind_rows(
  extract_model_coefficients(
    ols_full, "ols_log1p_full_reference", "primary_full", "OLS"
  ),
  extract_model_coefficients(
    sar_full, "sar_lag_full", "primary_full", "SAR_lag"
  ),
  extract_model_coefficients(
    sem_full, "sem_error_full", "primary_full", "SEM_error"
  ),
  extract_model_coefficients(
    ols_geo, "ols_log1p_geo_reference", "geo_only_sensitivity", "OLS"
  ),
  extract_model_coefficients(
    sar_geo, "sar_lag_geo_sensitivity", "geo_only_sensitivity", "SAR_lag"
  ),
  extract_model_coefficients(
    sem_geo, "sem_error_geo_sensitivity", "geo_only_sensitivity", "SEM_error"
  )
) |>
  dplyr::mutate(variable = dplyr::if_else(
    .data$term == "(Intercept)", "intercept", sub("^z_", "", .data$term)
  )) |>
  dplyr::left_join(
    dplyr::bind_rows(
      tibble::tibble(
        variable = "intercept", label = "Intercept", domain = "intercept"
      ),
      nonspatial$predictor_dictionary |>
        dplyr::select("variable", "label", "domain")
    ),
    by = "variable"
  )

spatial_parameters <- dplyr::bind_rows(
  extract_spatial_parameter(
    sar_full, ols_full, "sar_lag_full", "primary_full"
  ),
  extract_spatial_parameter(
    sem_full, ols_full, "sem_error_full", "primary_full"
  ),
  extract_spatial_parameter(
    sar_geo, ols_geo, "sar_lag_geo_sensitivity", "geo_only_sensitivity"
  ),
  extract_spatial_parameter(
    sem_geo, ols_geo, "sem_error_geo_sensitivity", "geo_only_sensitivity"
  )
)

# In a SAR model a predictor's effect ripples through neighbors, so the raw
# coefficient is not the marginal effect. "Impacts" decompose it into direct
# (own-tract), indirect (spillover), and total effects using the exact dense
# (I - rho*W)^-1 on the actual N=1,397 weights, keeping the island's zero row.
impacts <- dplyr::bind_rows(
  extract_sar_impacts(
    sar_full, model_lw, "sar_lag_full", "primary_full"
  ),
  extract_sar_impacts(
    sar_geo, model_lw, "sar_lag_geo_sensitivity", "geo_only_sensitivity"
  )
) |>
  dplyr::mutate(variable = sub("^z_", "", .data$variable)) |>
  dplyr::left_join(
    nonspatial$predictor_dictionary |>
      dplyr::select("variable", "label", "domain"),
    by = "variable"
  )

# Effective N for the Moran test excludes the island (1,396), because a tract
# with no neighbors carries no spatial information. The models themselves still
# use all 1,397 rows. model_fit below ranks OLS/SAR/SEM by AIC within each role
# so the lowest-AIC (best-fitting) family is identified -- here SEM.
n_effective <- weights_summary$n_effective_nonisland[
  weights_summary$universe == "step5_2_shared_complete_case"
]
model_fit <- dplyr::bind_rows(
  model_fit_row(
    ols_full, "ols_log1p_full_reference", "primary_full", "OLS",
    n_effective
  ),
  model_fit_row(
    sar_full, "sar_lag_full", "primary_full", "SAR_lag", n_effective,
    sar_full_capture$warnings
  ),
  model_fit_row(
    sem_full, "sem_error_full", "primary_full", "SEM_error", n_effective,
    sem_full_capture$warnings
  ),
  model_fit_row(
    ols_geo, "ols_log1p_geo_reference", "geo_only_sensitivity", "OLS",
    n_effective
  ),
  model_fit_row(
    sar_geo, "sar_lag_geo_sensitivity", "geo_only_sensitivity", "SAR_lag",
    n_effective, sar_geo_capture$warnings
  ),
  model_fit_row(
    sem_geo, "sem_error_geo_sensitivity", "geo_only_sensitivity", "SEM_error",
    n_effective, sem_geo_capture$warnings
  )
) |>
  dplyr::group_by(.data$model_role) |>
  dplyr::mutate(
    aic_rank_within_role = rank(.data$aic, ties.method = "min"),
    delta_aic_from_best_within_role = .data$aic - min(.data$aic),
    bic_rank_within_role = rank(.data$bic, ties.method = "min"),
    delta_bic_from_best_within_role = .data$bic - min(.data$bic)
  ) |>
  dplyr::ungroup() |>
  dplyr::left_join(
    residual_moran |>
      dplyr::filter(!grepl("structural_error_context", .data$model_id)) |>
      dplyr::select(
        "model_id", residual_moran_i = "moran_i",
        residual_moran_analytic_p_greater = "analytic_p_greater",
        residual_moran_permutation_p_greater = "permutation_p_greater"
      ),
    by = "model_id"
  ) |>
  dplyr::mutate(
    comparison_scope = dplyr::if_else(
      .data$model_role == "primary_full",
      "primary exact Step5.2 full formula/sample",
      "prespecified geography-only sensitivity on same N=1397"
    )
  )

model_specification <- tibble::tribble(
  ~model_id, ~model_role, ~model_family, ~formula, ~n_predictors,
  ~weights, ~selection_policy,
  "ols_log1p_full_reference", "primary_full", "OLS",
  paste(deparse(full_formula), collapse = " "), EXPECTED_PREDICTORS_FULL,
  "none", "exact Step5.2 prespecified formula; no variable selection",
  "sar_lag_full", "primary_full", "SAR_lag",
  paste(deparse(full_formula), collapse = " "), EXPECTED_PREDICTORS_FULL,
  "Queen snap=1m; W; zero.policy=TRUE",
  "exact Step5.2 prespecified formula; no variable selection",
  "sem_error_full", "primary_full", "SEM_error",
  paste(deparse(full_formula), collapse = " "), EXPECTED_PREDICTORS_FULL,
  "Queen snap=1m; W; zero.policy=TRUE",
  "exact Step5.2 prespecified formula; no variable selection",
  "ols_log1p_geo_reference", "geo_only_sensitivity", "OLS",
  paste(deparse(geo_formula), collapse = " "), EXPECTED_PREDICTORS_GEO,
  "none", "exact Step5.2 geography formula; sensitivity only",
  "sar_lag_geo_sensitivity", "geo_only_sensitivity", "SAR_lag",
  paste(deparse(geo_formula), collapse = " "), EXPECTED_PREDICTORS_GEO,
  "Queen snap=1m; W; zero.policy=TRUE",
  "exact Step5.2 geography formula; sensitivity only",
  "sem_error_geo_sensitivity", "geo_only_sensitivity", "SEM_error",
  paste(deparse(geo_formula), collapse = " "), EXPECTED_PREDICTORS_GEO,
  "Queen snap=1m; W; zero.policy=TRUE",
  "exact Step5.2 geography formula; sensitivity only"
)

legacy_diagnostic <- tibble::tibble()
legacy_hashes <- c(weights = NA_character_, models = NA_character_)
if (file.exists(PATH_PAPER1_SPATIAL_WEIGHTS) &&
    file.exists(PATH_PAPER1_REGRESSION_MODELS)) {
  legacy_hashes <- c(
    weights = digest::digest(
      file = PATH_PAPER1_SPATIAL_WEIGHTS, algo = "sha256"
    ),
    models = digest::digest(
      file = PATH_PAPER1_REGRESSION_MODELS, algo = "sha256"
    )
  )
  legacy_weights <- readRDS(PATH_PAPER1_SPATIAL_WEIGHTS)
  legacy_models <- readRDS(PATH_PAPER1_REGRESSION_MODELS)
  legacy_current <- tibble::tribble(
    ~metric, ~fresh_value, ~legacy_value,
    "n_model", EXPECTED_MODEL_N, length(legacy_weights$neighbours),
    "queen_snap", QUEEN_SNAP_METERS,
    as.numeric(attr(legacy_weights$neighbours, "snap")),
    "ols_aic", model_fit$aic[
      model_fit$model_id == "ols_log1p_full_reference"
    ], stats::AIC(legacy_models$ols_full),
    "sar_aic", model_fit$aic[model_fit$model_id == "sar_lag_full"],
    stats::AIC(legacy_models$sar),
    "sem_aic", model_fit$aic[model_fit$model_id == "sem_error_full"],
    stats::AIC(legacy_models$sem),
    "sar_rho", spatial_parameters$estimate[
      spatial_parameters$model_id == "sar_lag_full"
    ], legacy_models$sar$rho,
    "sem_lambda", spatial_parameters$estimate[
      spatial_parameters$model_id == "sem_error_full"
    ], legacy_models$sem$lambda
  )
  legacy_diagnostic <- legacy_current |>
    dplyr::mutate(
      fresh_minus_legacy = .data$fresh_value - .data$legacy_value,
      comparison_role = paste(
        "diagnostic_only: fresh uses log1p outcome, 15-predictor Step5.2",
        "formula, N=1397, EPSG:26930 snap=1m graph; legacy uses raw outcome,",
        "different geography covariates, N=1409, and different weights."
      ),
      legacy_rural_attenuation_status = paste(
        "Not reproduced as a target: the prespecified fresh formula replaces",
        "binary rural with continuous urban_overlap_share; no post hoc rural",
        "term was added."
      )
    )
}

add_qa("canonical_tracts", EXPECTED_TRACTS, nrow(master), "exact",
       nrow(master) == EXPECTED_TRACTS)
add_qa("step5_2_shared_model_n", EXPECTED_MODEL_N, nrow(spatial_data), "exact",
       nrow(spatial_data) == EXPECTED_MODEL_N)
add_qa("step5_2_order_equals_weights", "exact GEOID order",
       if (identical(model_ids, attr(model_nb, "region.id"))) {
         "exact GEOID order"
       } else "mismatch", "exact",
       identical(model_ids, attr(model_nb, "region.id")))
add_qa("full_queen_topology_upstream", 0,
       sum(topology_reconciliation$mismatch_count), "exact",
       all(topology_reconciliation$passed))
add_qa("model_islands", 1L,
       sum(spdep::card(model_nb) == 0L), "exact",
       sum(spdep::card(model_nb) == 0L) == 1L,
       paste("Retained island:", paste(model_ids[spdep::card(model_nb) == 0L],
                                       collapse = "|")))
add_qa("model_effective_nonisland", EXPECTED_MODEL_N - 1L, n_effective,
       "exact", n_effective == EXPECTED_MODEL_N - 1L,
       "Models retain N=1397; Moran adjust.n effective N is 1396.")
add_qa("ols_refit_step5_2_coefficients", 0,
       max(abs(stats::coef(ols_full) -
                 stats::coef(nonspatial$models$ols_log1p_full))),
       NUMERIC_TOLERANCE,
       max(abs(stats::coef(ols_full) -
                 stats::coef(nonspatial$models$ols_log1p_full))) <
         NUMERIC_TOLERANCE)
add_qa("rao_score_complete", "RSerr|RSlag|adjRSerr|adjRSlag|SARMA",
       paste(unique(rao_score$test[rao_score$model_role == "primary_full"]),
             collapse = "|"), "exact",
       setequal(
         unique(rao_score$test[rao_score$model_role == "primary_full"]),
         c("RSerr", "RSlag", "adjRSerr", "adjRSlag", "SARMA")
       ))
add_qa("spatial_models_same_n", EXPECTED_MODEL_N,
       paste(model_fit$n, collapse = "|"), "exact",
       all(model_fit$n == EXPECTED_MODEL_N))
add_qa("spatial_numerics", TRUE,
       all(convergence$numerical_passed), "all TRUE",
       all(convergence$numerical_passed))
add_qa("moran_analytic_permutation_statistic_match", TRUE,
       all(residual_moran$statistic_match), "1e-12",
       all(residual_moran$statistic_match))
add_qa("sar_impacts_complete", EXPECTED_PREDICTORS_FULL +
         EXPECTED_PREDICTORS_GEO, nrow(impacts), "exact",
       nrow(impacts) == EXPECTED_PREDICTORS_FULL + EXPECTED_PREDICTORS_GEO &&
         max(abs(impacts$additivity_error)) < NUMERIC_TOLERANCE)
add_qa("sar_impacts_include_zero_row", "one zero row; exact dense inverse",
       paste(
         paste(unique(impacts$n_zero_weight_rows), collapse = "|"),
         paste(unique(impacts$impact_method), collapse = "|"), sep = ";"
       ), "exact",
       all(impacts$n_zero_weight_rows == 1L) &&
         all(impacts$impact_method ==
               "exact_dense_inverse_including_zero_rows"),
       paste(
         "Average effects use the actual N=1397 W. The island's zero row",
         "is retained rather than assuming every row sums to one."
       ))
add_qa("primary_aic_best", "SEM_error",
       model_fit$model_family[
         model_fit$model_role == "primary_full" &
           model_fit$aic_rank_within_role == 1
       ], "exact",
       identical(
         model_fit$model_family[
           model_fit$model_role == "primary_full" &
             model_fit$aic_rank_within_role == 1
         ],
         "SEM_error"
       ),
       "Directional reconciliation with legacy only; fresh estimates are authoritative.")
add_qa("weights_hash_current", weights_hash,
       digest::digest(file = WEIGHTS_PATH, algo = "sha256"), "exact",
       identical(weights_hash,
                 digest::digest(file = WEIGHTS_PATH, algo = "sha256")))

pii_pattern <- paste(
  c("provider_name", "facility_name", "address", "street", "phone",
    "email", "contact", "latitude", "longitude", "child_name",
    "household_id"),
  collapse = "|"
)
output_field_names <- unique(c(
  names(weights_summary), names(membership), names(components), names(islands),
  names(residual_moran), names(rao_score), names(model_fit),
  names(coefficients), names(spatial_parameters), names(impacts),
  names(convergence), names(legacy_diagnostic)
))
pii_like_fields <- output_field_names[
  grepl(pii_pattern, output_field_names, ignore.case = TRUE)
]
add_qa("pii_like_output_fields", 0L, length(pii_like_fields), "exact",
       length(pii_like_fields) == 0L,
       "GEOID/county/tract labels are public aggregate-geography identifiers.")

qa <- dplyr::bind_rows(qa_rows)
stop_unless(all(qa$passed), "At least one Step 5.3 QA gate failed.")

# Remove run-time timing matrices before serialization so canonical model RDS
# hashes remain deterministic across otherwise identical reruns.
sar_full <- sanitize_sarlm_for_storage(sar_full, full_formula)
sem_full <- sanitize_sarlm_for_storage(sem_full, full_formula)
sar_geo <- sanitize_sarlm_for_storage(sar_geo, geo_formula)
sem_geo <- sanitize_sarlm_for_storage(sem_geo, geo_formula)

spatial_models <- list(
  metadata = list(
    analysis_scope = "prespecified descriptive spatial associations; not causal",
    outcome = "log1p(access_e2sfca)",
    primary_formula = paste(deparse(full_formula), collapse = " "),
    sensitivity_formula = paste(deparse(geo_formula), collapse = " "),
    sample_rule = "exact Step 5.2 shared complete-case GEOID order",
    n_model = EXPECTED_MODEL_N,
    n_islands = sum(spdep::card(model_nb) == 0L),
    n_effective_nonisland = n_effective,
    weights = paste(
      "First-order Queen on full 1436 EPSG:26930 polygons, snap=1 meter;",
      "subset.nb to N=1397; row-standardized W; zero.policy=TRUE."
    ),
    moran = paste(
      "Analytic randomization Moran test plus", MORAN_NSIM,
      "fixed-seed one-sided greater permutations; adjust.n=TRUE."
    ),
    rao_score = paste(
      "spdep::lm.RStests current Rao-score diagnostics including adjusted",
      "RSerr and adjusted RSlag; no deprecated test naming substituted."
    ),
    model_estimation = "spatialreg maximum likelihood, eigen method",
    inference = paste(
      "Ordinary OLS and spatialreg asymptotic coefficient SEs are",
      "model-based descriptive quantities; not causal."
    ),
    impacts = paste(
      "Exact SAR point impacts from dense (I-rho W)^-1 on the actual N=1397",
      "matrix including one zero row; no simulation-based impact SE claimed."
    ),
    source_sha256 = c(input_hashes, weights = weights_hash),
    legacy_source_sha256 = legacy_hashes,
    legacy_role = "diagnostic only; never a target"
  ),
  model_frame_membership = model_membership |>
    dplyr::select(
      "GEOID", "n_neighbors", "component_id", "is_island",
      "full_graph_neighbors", "lost_neighbors_after_complete_case_subset",
      "newly_isolated_after_complete_case_subset"
    ),
  model_specification = model_specification,
  models = list(
    ols_log1p_full_reference = ols_full,
    sar_lag_full = sar_full,
    sem_error_full = sem_full,
    ols_log1p_geo_reference = ols_geo,
    sar_lag_geo_sensitivity = sar_geo,
    sem_error_geo_sensitivity = sem_geo
  ),
  model_fit = model_fit,
  coefficients = coefficients,
  spatial_parameters = spatial_parameters,
  impacts = impacts,
  residual_moran = residual_moran,
  rao_score_tests = rao_score,
  convergence = convergence,
  legacy_diagnostic = legacy_diagnostic,
  qa = qa
)

atomic_save_rds(spatial_models, OUTPUT_PATH)
atomic_write_csv(weights_summary, WEIGHTS_SUMMARY_PATH)
atomic_write_csv(dplyr::bind_rows(full_membership, model_membership),
                 MEMBERSHIP_PATH)
atomic_write_csv(components, COMPONENT_PATH)
atomic_write_csv(islands, ISLAND_PATH)
atomic_write_csv(topology_reconciliation, TOPOLOGY_PATH)
atomic_write_csv(residual_moran, MORAN_PATH)
atomic_write_csv(rao_score, RS_PATH)
atomic_write_csv(model_specification, SPECIFICATION_PATH)
atomic_write_csv(model_fit, FIT_PATH)
atomic_write_csv(coefficients, COEFFICIENT_PATH)
atomic_write_csv(spatial_parameters, PARAMETER_PATH)
atomic_write_csv(impacts, IMPACTS_PATH)
atomic_write_csv(convergence, CONVERGENCE_PATH)
atomic_write_csv(legacy_diagnostic, LEGACY_PATH)
atomic_write_csv(qa, QA_PATH)

primary_fit <- model_fit |>
  dplyr::filter(.data$model_role == "primary_full") |>
  dplyr::arrange(.data$aic)
primary_moran <- residual_moran |>
  dplyr::filter(.data$model_id == "ols_log1p_full_reference")
cat(sprintf(
  paste0(
    "Step 5.3 complete: model N=%d (effective non-island=%d); ",
    "OLS residual Moran I=%.6f (permutation p=%.6g); ",
    "AIC OLS/SAR/SEM=%.3f/%.3f/%.3f; best=%s; QA=%d/%d passed.\n"
  ),
  EXPECTED_MODEL_N,
  n_effective,
  primary_moran$moran_i,
  primary_moran$permutation_p_greater,
  model_fit$aic[model_fit$model_id == "ols_log1p_full_reference"],
  model_fit$aic[model_fit$model_id == "sar_lag_full"],
  model_fit$aic[model_fit$model_id == "sem_error_full"],
  primary_fit$model_family[[1L]],
  sum(qa$passed),
  nrow(qa)
))
