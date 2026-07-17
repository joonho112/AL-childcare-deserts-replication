#!/usr/bin/env Rscript

# ============================================================================
# Step 6.2 — Publication figures F1-F8 (vector PDF + 300-dpi PNG)
#
# WHAT: Renders the manuscript's eight figures: F1 E2SFCA category map, F2 three-
#       method binary desert maps, F3 access-score distributions, F4 PPR-vs-
#       E2SFCA agreement scatter, F5 threshold-sensitivity curves, F6 discordance
#       geography, F7 urban/rural desert gap, F8 regression-coefficient forest.
#       It recomputes NOTHING -- every value is read from a finalized upstream
#       artifact and only drawn.
# WHY:  These are the exhibits in the paper; they must match the tables and the
#       key-number registry to the last digit.
# INPUTS / OUTPUTS:
#       hash-pinned analytic RDS (02_deserts_classified, 03_urban_rural,
#       04_agreement/threshold/discordance, 05_nonspatial/spatial/spec_sensitivity)
#       + outputs/key_numbers.csv  ->  outputs/figures/F1-F8.{pdf,png} and
#       outputs/tables/06_figure_*.csv.
# KEY:  (1) Every input RDS is SHA-256 hash-pinned in EXPECTED_INPUT_SHA256, so
#       a figure can only be built from the exact audited bytes -- the Step 5.4
#       hash is the explicit final handoff. (2) Heavy QA reconciles plotted
#       counts/rates back to key_numbers.csv. (3) F8 keeps the OLS/SEM (original
#       standardized) and Spatial+ (coordinate-residualized) estimands visibly
#       distinct and prints the primary k=100 basis-inadequacy warning in its
#       caption -- no causal comparison is implied. (4) PDFs are verified pure
#       vector (poppler finds no embedded raster) and PNGs are checked at 300 dpi.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 6.2: publication-ready static figures.
#
# F1-F8 consume only finalized canonical analytic artifacts from Phases 2-5.
# F8 keeps the original-standardized OLS/SEM estimands visibly distinct from
# the coordinate-residualized Spatial+ estimand and makes no causal comparison.
# Run from the codebase-P01 root:
#   Rscript scripts/06-2_publication_figures.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "ggplot2", "patchwork", "png", "ragg", "readr",
  "scales", "sf", "tibble", "tidyr"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop("Missing required packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (!file.exists(file.path("R", "fct_io.R")) ||
    !file.exists(file.path("R", "fct_viz.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_viz.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_EPSG <- 26930L
PRIMARY_THRESHOLD <- 0.33

CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
URBAN_RURAL_PATH <- p01_path("data", "analytic", "03_urban_rural.rds")
AGREEMENT_PATH <- p01_path("data", "analytic", "04_agreement.rds")
THRESHOLD_PATH <- p01_path(
  "data", "analytic", "04_threshold_sensitivity.rds"
)
DISCORDANCE_PATH <- p01_path("data", "analytic", "04_discordance.rds")
NONSPATIAL_MODELS_PATH <- p01_path(
  "data", "analytic", "05_nonspatial_models.rds"
)
SPATIAL_MODELS_PATH <- p01_path("data", "analytic", "05_spatial_models.rds")
SPEC_SENSITIVITY_PATH <- p01_path(
  "data", "analytic", "05_spec_sensitivity.rds"
)
KEY_PATH <- p01_path("outputs", "key_numbers.csv")
FIGURE_DIRECTORY <- p01_path("outputs", "figures")
METADATA_PATH <- p01_path("outputs", "tables", "06_figure_metadata.csv")
QA_PATH <- p01_path("outputs", "tables", "06_figure_qa.csv")
FILE_QA_PATH <- p01_path("outputs", "tables", "06_figure_file_qa.csv")
DATA_COUNT_PATH <- p01_path("outputs", "tables", "06_figure_data_counts.csv")
SOURCE_QA_PATH <- p01_path("outputs", "tables", "06_figure_source_qa.csv")
F1_CATEGORY_COUNT_PATH <- p01_path(
  "outputs", "tables", "06_figure_f1_category_counts.csv"
)

# Publication-lock hashes. These are the finalized upstream artifacts audited
# in Steps 2.4, 3.3, 4.1/4.2/4.4, and 5.2/5.3/5.4. The Step 5.4 hash is the
# explicit final handoff for this step.
EXPECTED_INPUT_SHA256 <- c(
  "02_deserts_classified.rds" = "3342d7d5b6abcdaf2bae4ac108603910494ee18435b94598c076611e46281a18",
  "03_urban_rural.rds" = "d5a26b81ba1c5c25e1101bd7efa6e9a924d0f1be4b1a1dc0bc2b05e3d4154417",
  "04_agreement.rds" = "db9e4b051c54e6e46399e3248a2a2ea612b890a02e8e7ff5d83a5da0f22cd840",
  "04_threshold_sensitivity.rds" = "bf510ef450dfe133ed07f18dd624f5619aa1ff9e55979521bba41933cf46b9c8",
  "04_discordance.rds" = "36d100d30e5cb9f73028175db217d14a6c9b7cbe18cb72475d5c0cfc60013a88",
  "05_nonspatial_models.rds" = "4c1c5ac81e0a301b759aa31bef5710f96dcd1ea53543eb01c04d540a006bf561",
  "05_spatial_models.rds" = "bf6e85683ec188477ea34c087f6ed012d055961f5a01085af769b19b1b06b865",
  "05_spec_sensitivity.rds" = "49d59aa39642cd75c8f66af5387a961e86d169aedb957a9a994ca151c94adac5"
)

input_paths <- c(
  CLASSIFIED_PATH, URBAN_RURAL_PATH, AGREEMENT_PATH, THRESHOLD_PATH,
  DISCORDANCE_PATH, NONSPATIAL_MODELS_PATH, SPATIAL_MODELS_PATH,
  SPEC_SENSITIVITY_PATH, KEY_PATH
)
missing_inputs <- input_paths[!file.exists(input_paths)]
if (length(missing_inputs) > 0L) {
  stop("Missing canonical figure inputs: ", paste(missing_inputs, collapse = ", "),
       call. = FALSE)
}

classified <- readRDS(CLASSIFIED_PATH)
urban_rural <- readRDS(URBAN_RURAL_PATH)
agreement <- readRDS(AGREEMENT_PATH)
threshold <- readRDS(THRESHOLD_PATH)
discordance <- readRDS(DISCORDANCE_PATH)
nonspatial_models <- readRDS(NONSPATIAL_MODELS_PATH)
spatial_models <- readRDS(SPATIAL_MODELS_PATH)
spec_sensitivity <- readRDS(SPEC_SENSITIVITY_PATH)
key_numbers <- readr::read_csv(KEY_PATH, show_col_types = FALSE)

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}
key_value <- function(key) {
  values <- key_numbers$value[key_numbers$key == key]
  stop_unless(length(values) == 1L, paste0("Missing or duplicated key number: ", key))
  as.numeric(values)
}

# Recompute each input's SHA-256 and compare to the pinned publication-lock
# hashes above. If any upstream artifact was regenerated or edited, its hash
# changes and this step refuses to build figures from unaudited inputs.
analytic_input_paths <- input_paths[grepl("\\.rds$", input_paths)]
input_sha256 <- vapply(
  analytic_input_paths, digest::digest, character(1),
  algo = "sha256", file = TRUE
)
names(input_sha256) <- basename(analytic_input_paths)
source_qa <- tibble::tibble(
  source_file = names(EXPECTED_INPUT_SHA256),
  expected_sha256 = unname(EXPECTED_INPUT_SHA256),
  observed_sha256 = unname(input_sha256[names(EXPECTED_INPUT_SHA256)]),
  passed = unname(input_sha256[names(EXPECTED_INPUT_SHA256)]) ==
    unname(EXPECTED_INPUT_SHA256),
  role = c(
    "canonical classified tracts", "canonical urban-rural summary",
    "canonical agreement statistics", "canonical threshold grid",
    "canonical discordance analysis", "finalized Step 5.2 models",
    "finalized Step 5.3 models", "finalized Step 5.4 handoff"
  )
)
stop_unless(all(source_qa$passed), "One or more canonical input hashes changed.")
stop_unless(
  identical(
    unname(spatial_models$metadata$source_sha256[["nonspatial"]]),
    unname(input_sha256[["05_nonspatial_models.rds"]])
  ),
  "Step 5.3 no longer points to the current Step 5.2 artifact."
)
stop_unless(
  identical(
    unname(spec_sensitivity$metadata$source_sha256[["spatial_models"]]),
    unname(input_sha256[["05_spatial_models.rds"]])
  ) && identical(
    unname(spec_sensitivity$metadata$source_sha256[["nonspatial"]]),
    unname(input_sha256[["05_nonspatial_models.rds"]])
  ),
  "Step 5.4 source-hash chain does not match finalized Steps 5.2/5.3."
)

p01_require_columns(
  classified,
  c(
    "GEOID", "county_fips", "desert_reporting_eligible",
    "access_ppr", "access_2sfca", "access_e2sfca",
    "desert_category_ppr", "desert_category_2sfca",
    "desert_category_e2sfca", "is_desert_ppr", "is_desert_2sfca",
    "is_desert_e2sfca", "geometry"
  ),
  "02_deserts_classified.rds"
)
stop_unless(inherits(classified, "sf"), "Classified tract artifact must be sf.")
stop_unless(nrow(classified) == EXPECTED_TRACTS, "Unexpected tract count.")
stop_unless(
  sum(classified$desert_reporting_eligible) == EXPECTED_ELIGIBLE,
  "Unexpected eligible-tract count."
)
stop_unless(
  sf::st_crs(classified)$epsg == EXPECTED_EPSG,
  "Unexpected classified tract CRS."
)
stop_unless(!any(sf::st_is_empty(classified)), "Empty tract geometries found.")

# Use the exact public tract polygons; county outlines are dissolved from those
# same public geometries and contain no provider or child-level coordinates.
county_outline <- classified |>
  dplyr::select("county_fips", geometry) |>
  dplyr::group_by(.data$county_fips) |>
  dplyr::summarise(do_union = TRUE, .groups = "drop")

eligible <- classified$desert_reporting_eligible
method_specs <- tibble::tribble(
  ~method, ~method_label, ~access_column, ~category_column, ~desert_column,
  "ppr", "PPR", "access_ppr", "desert_category_ppr", "is_desert_ppr",
  "2sfca", "2SFCA", "access_2sfca", "desert_category_2sfca", "is_desert_2sfca",
  "e2sfca", "E2SFCA", "access_e2sfca", "desert_category_e2sfca", "is_desert_e2sfca"
)

# F1: detailed E2SFCA category map.
f1_data <- classified
f1_data$map_status <- p01_detailed_status(
  f1_data$desert_category_e2sfca,
  f1_data$desert_reporting_eligible
)
f1_category_counts <- sf::st_drop_geometry(f1_data) |>
  dplyr::count(.data$map_status, .drop = FALSE, name = "n_tracts") |>
  dplyr::transmute(
    category = as.character(.data$map_status),
    n_tracts = .data$n_tracts,
    shown_in_legend = .data$n_tracts > 0
  )
f1_legend_levels <- f1_category_counts$category[
  f1_category_counts$shown_in_legend
]
f1 <- ggplot2::ggplot(f1_data) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = .data$map_status), color = "white", linewidth = 0.06
  ) +
  ggplot2::geom_sf(
    data = county_outline, fill = NA, color = "#4D4D4D", linewidth = 0.18
  ) +
  ggplot2::scale_fill_manual(
    values = P01_DETAILED_COLORS, breaks = f1_legend_levels,
    drop = FALSE, name = "E2SFCA category"
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Child care access under E2SFCA",
    subtitle = "Alabama census tracts; primary 15-minute stepped-decay specification",
    caption = paste(
      strwrap(
        paste0(
          "Desert is defined as fewer than 0.33 licensed day slots per child. ",
          "Gray tracts have zero estimated children under age 5. No reporting-",
          "eligible tracts met the Excess Supply category."
        ),
        width = 112
      ),
      collapse = "\n"
    )
  ) +
  p01_map_theme(10) +
  ggplot2::theme(legend.position = "right")

# F2: identical binary scale across the three methods.
f2_parts <- lapply(seq_len(nrow(method_specs)), function(index) {
  specification <- method_specs[index, ]
  data <- classified
  data$method_label <- specification$method_label
  data$map_status <- p01_binary_status(
    data[[specification$desert_column]], data$desert_reporting_eligible
  )
  data[, c("GEOID", "method_label", "map_status", "geometry")]
})
f2_data <- do.call(rbind, f2_parts)
f2_data$method_label <- factor(
  f2_data$method_label, levels = unname(P01_METHOD_LABELS)
)
f2 <- ggplot2::ggplot(f2_data) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = .data$map_status), color = "white", linewidth = 0.035
  ) +
  ggplot2::geom_sf(
    data = county_outline, fill = NA, color = "#4D4D4D", linewidth = 0.13
  ) +
  ggplot2::facet_wrap(~method_label, ncol = 1) +
  ggplot2::scale_fill_manual(
    values = P01_BINARY_COLORS, breaks = P01_BINARY_LEVELS,
    drop = FALSE, name = "Status"
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Child care desert classifications differ by method",
    subtitle = "A common 0.33 slots-per-child threshold is applied to PPR, 2SFCA, and E2SFCA",
    caption = "All panels use the same 1,409 reporting-eligible tracts and categorical scale."
  ) +
  p01_map_theme(9) +
  ggplot2::theme(legend.position = "bottom")

# Long-form exact score data for F3.
score_data <- sf::st_drop_geometry(classified[eligible, ]) |>
  dplyr::select(
    "GEOID",
    PPR = "access_ppr",
    `2SFCA` = "access_2sfca",
    E2SFCA = "access_e2sfca"
  ) |>
  tidyr::pivot_longer(
    cols = c("PPR", "2SFCA", "E2SFCA"),
    names_to = "method", values_to = "access"
  ) |>
  dplyr::mutate(method = factor(.data$method, levels = unname(P01_METHOD_LABELS)))
score_breaks <- p01_log1p_axis(max(score_data$access, na.rm = TRUE))
f3 <- ggplot2::ggplot(
  score_data, ggplot2::aes(x = .data$access, color = .data$method)
) +
  ggplot2::geom_density(linewidth = 0.9, adjust = 1.05, na.rm = TRUE) +
  ggplot2::geom_vline(
    xintercept = PRIMARY_THRESHOLD, linetype = "22", color = "#333333",
    linewidth = 0.55
  ) +
  ggplot2::facet_wrap(~method, ncol = 1, scales = "free_y") +
  ggplot2::scale_x_continuous(
    trans = scales::transform_log1p(), breaks = score_breaks,
    labels = scales::label_number(accuracy = 0.01)
  ) +
  ggplot2::scale_color_manual(values = P01_METHOD_COLORS, guide = "none") +
  ggplot2::labs(
    title = "Accessibility-score distributions",
    subtitle = "The dashed line marks the 0.33 desert threshold; the x-axis uses log(1 + access) spacing",
    x = "Licensed day slots per child (original scale)", y = "Density",
    caption = "N = 1,409 reporting-eligible tracts per method. No observations are trimmed or winsorized."
  ) +
  p01_publication_theme(10)

# F4: tract-level PPR versus E2SFCA agreement and disagreement.
f4_data <- sf::st_drop_geometry(discordance$tracts) |>
  dplyr::filter(.data$desert_reporting_eligible) |>
  dplyr::transmute(
    GEOID = .data$GEOID,
    PPR = .data$access_ppr,
    E2SFCA = .data$access_e2sfca,
    group = p01_discordance_status(.data$discordance_group)
  )
agreement_r <- agreement$correlations |>
  dplyr::filter(
    .data$pair == "PPR__E2SFCA", .data$correlation == "pearson"
  ) |>
  dplyr::pull(.data$estimate)
agreement_kappa <- agreement$pairwise_agreement |>
  dplyr::filter(.data$pair == "PPR__E2SFCA") |>
  dplyr::pull(.data$cohen_kappa)
f4 <- ggplot2::ggplot(
  f4_data,
  ggplot2::aes(x = .data$PPR, y = .data$E2SFCA, color = .data$group)
) +
  ggplot2::geom_vline(
    xintercept = PRIMARY_THRESHOLD, linetype = "22", color = "#555555",
    linewidth = 0.45
  ) +
  ggplot2::geom_hline(
    yintercept = PRIMARY_THRESHOLD, linetype = "22", color = "#555555",
    linewidth = 0.45
  ) +
  ggplot2::geom_point(alpha = 0.58, size = 1.35) +
  ggplot2::scale_x_continuous(
    trans = scales::transform_log1p(),
    breaks = p01_log1p_axis(max(f4_data$PPR)),
    labels = scales::label_number(accuracy = 0.01)
  ) +
  ggplot2::scale_y_continuous(
    trans = scales::transform_log1p(),
    breaks = p01_log1p_axis(max(f4_data$E2SFCA)),
    labels = scales::label_number(accuracy = 0.01)
  ) +
  ggplot2::scale_color_manual(
    values = P01_DISCORDANCE_COLORS[P01_DISCORDANCE_LEVELS[1:4]],
    breaks = P01_DISCORDANCE_LEVELS[1:4], name = "Classification"
  ) +
  ggplot2::labs(
    title = "PPR and E2SFCA agree weakly on continuous access",
    subtitle = sprintf(
      "Pearson r = %.3f; binary desert agreement kappa = %.3f",
      agreement_r, agreement_kappa
    ),
    x = "PPR slots per child", y = "E2SFCA slots per child",
    caption = "N = 1,409 reporting-eligible tracts. Dashed lines mark the 0.33 threshold; both axes use log(1 + access) spacing."
  ) +
  p01_publication_theme(10) +
  ggplot2::theme(legend.position = "bottom")

# F5: exact dense-grid threshold sensitivity.
f5_data <- threshold$summary |>
  dplyr::mutate(
    method = factor(
      unname(P01_METHOD_LABELS[.data$method]),
      levels = unname(P01_METHOD_LABELS)
    )
  )
f5 <- ggplot2::ggplot(
  f5_data,
  ggplot2::aes(
    x = .data$threshold, y = .data$desert_tract_rate,
    color = .data$method, linetype = .data$method
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::geom_point(
    data = dplyr::filter(f5_data, .data$threshold == PRIMARY_THRESHOLD),
    size = 2.3
  ) +
  ggplot2::geom_vline(
    xintercept = PRIMARY_THRESHOLD, linetype = "22", color = "#555555",
    linewidth = 0.45
  ) +
  ggplot2::scale_color_manual(values = P01_METHOD_COLORS, name = "Method") +
  ggplot2::scale_linetype_manual(
    values = c(PPR = "solid", `2SFCA` = "longdash", E2SFCA = "dotdash"),
    name = "Method"
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(0.20, 0.25, 0.30, 0.33, 0.40, 0.45, 0.50),
    labels = scales::label_number(accuracy = 0.01)
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(accuracy = 1), limits = c(0, NA),
    expand = ggplot2::expansion(mult = c(0, 0.05))
  ) +
  ggplot2::labs(
    title = "Desert prevalence is threshold-sensitive",
    subtitle = "Method differences narrow as the slots-per-child threshold rises",
    x = "Desert threshold (access score below)",
    y = "Share of reporting-eligible tracts classified as desert",
    caption = "Exact thresholds from 0.20 to 0.50 in 0.01 increments; points mark the prespecified 0.33 threshold."
  ) +
  p01_publication_theme(10) +
  ggplot2::theme(legend.position = "bottom")

# F6: tract geography of PPR/E2SFCA agreement and discordance.
f6_data <- discordance$tracts
f6_data$map_status <- p01_discordance_status(f6_data$discordance_group)
f6 <- ggplot2::ggplot(f6_data) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = .data$map_status), color = "white", linewidth = 0.05
  ) +
  ggplot2::geom_sf(
    data = county_outline, fill = NA, color = "#4D4D4D", linewidth = 0.17
  ) +
  ggplot2::scale_fill_manual(
    values = P01_DISCORDANCE_COLORS, breaks = P01_DISCORDANCE_LEVELS,
    drop = FALSE, name = "PPR vs E2SFCA"
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Where PPR and E2SFCA disagree",
    subtitle = paste0(
      "PPR-only deserts are consistent with low contained supply; ",
      "E2SFCA-only deserts with routed competition"
    ),
    caption = "At the 0.33 threshold, 287 tracts are PPR-only deserts and 102 are E2SFCA-only deserts."
  ) +
  p01_map_theme(10) +
  ggplot2::theme(legend.position = "right")

# F7: primary urban-overlap classification and Wilson intervals.
f7_data <- urban_rural$group_summary |>
  dplyr::filter(.data$classification_scheme == "urban_overlap50") |>
  dplyr::mutate(
    method = factor(
      unname(P01_METHOD_LABELS[.data$method]),
      levels = unname(P01_METHOD_LABELS)
    ),
    urban_rural = factor(.data$urban_rural, levels = c("Urban", "Rural"))
  )
stop_unless(nrow(f7_data) == 6L, "Unexpected primary urban-rural summary size.")
f7 <- ggplot2::ggplot(
  f7_data,
  ggplot2::aes(
    x = .data$method, y = .data$desert_tract_rate,
    ymin = .data$desert_tract_ci_low, ymax = .data$desert_tract_ci_high,
    color = .data$urban_rural, shape = .data$urban_rural,
    group = .data$urban_rural
  )
) +
  ggplot2::geom_line(
    position = ggplot2::position_dodge(width = 0.18), linewidth = 0.55
  ) +
  ggplot2::geom_pointrange(
    position = ggplot2::position_dodge(width = 0.18), linewidth = 0.55,
    size = 1.6
  ) +
  ggplot2::scale_color_manual(
    values = c(Urban = "#0072B2", Rural = "#D55E00"), name = "Tract context"
  ) +
  ggplot2::scale_shape_manual(
    values = c(Urban = 16, Rural = 17), name = "Tract context"
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(accuracy = 1), limits = c(0, 1),
    expand = ggplot2::expansion(mult = c(0, 0.02))
  ) +
  ggplot2::labs(
    title = "Rural tracts face higher desert prevalence",
    subtitle = "Primary urban/rural definition: at least 50% of tract land overlaps Census urban areas",
    x = NULL, y = "Share of reporting-eligible tracts classified as desert",
    caption = "Points show tract rates; bars are Wilson 95% confidence intervals. Urban N = 593; rural N = 816."
  ) +
  p01_publication_theme(10) +
  ggplot2::theme(legend.position = "bottom")

# F8 chart contract: compare coefficients for the same log1p E2SFCA outcome
# and N=1,397 sample across the prespecified geo-only OLS, SES-full OLS,
# Queen-W SEM, and primary Spatial+ k=100 specifications. OLS/SEM coefficients
# are per original-predictor SD; Spatial+ coefficients are per original-SD unit
# of the coordinate-residualized component. Color and shape jointly distinguish
# models; the zero line is the shared reference. These are descriptive, non-
# causal estimands, and the primary Spatial+ basis warning remains visible.
ols_forest <- nonspatial_models$coefficients |>
  dplyr::filter(
    .data$model_id %in% c("ols_log1p_geo", "ols_log1p_full"),
    .data$term != "(Intercept)"
  ) |>
  dplyr::mutate(
    model_label = dplyr::recode(
      .data$model_id,
      ols_log1p_geo = "Geo-only OLS",
      ols_log1p_full = "SES-full OLS"
    ),
    estimand_group = "Original standardized predictor",
    interval_method = "OLS HC3 robust 95% interval"
  ) |>
  dplyr::select(
    "model_label", "variable", "label", "domain", "estimate",
    "conf_low", "conf_high", "estimand_group", "interval_method"
  )
sem_forest <- spatial_models$coefficients |>
  dplyr::filter(
    .data$model_id == "sem_error_full", .data$term != "(Intercept)"
  ) |>
  dplyr::mutate(
    model_label = "SES-full SEM",
    estimand_group = "Original standardized predictor",
    interval_method = "SEM asymptotic model-based 95% interval"
  ) |>
  dplyr::select(
    "model_label", "variable", "label", "domain", "estimate",
    conf_low = "ci_low", conf_high = "ci_high", "estimand_group",
    "interval_method"
  )
spatial_plus_forest <- spec_sensitivity$coefficients_full |>
  dplyr::filter(.data$specification_id == "spatial_plus_primary") |>
  dplyr::mutate(
    model_label = "Spatial+ (k=100)",
    estimand_group = "Coordinate-residualized predictor, original-SD units",
    interval_method = paste0(
      "Spatial+ conditional model-based 95% interval; stage-1 uncertainty ",
      "not propagated"
    )
  ) |>
  dplyr::select(
    "model_label", "variable", "label", "domain", "estimate",
    conf_low = "ci_low", conf_high = "ci_high", "estimand_group",
    "interval_method"
  )
# Stack the four specifications into one forest data set: 3 geo-only OLS rows +
# 15 SES-full OLS + 15 SEM + 15 Spatial+ = 48 rows. OLS point estimates are
# later cross-checked against the Step 5.3 refit to prove the two builds agree.
forest_data <- dplyr::bind_rows(ols_forest, sem_forest, spatial_plus_forest)
forest_model_levels <- c(
  "Geo-only OLS", "SES-full OLS", "SES-full SEM", "Spatial+ (k=100)"
)
forest_variable_order <- spec_sensitivity$predictor_dictionary$variable
forest_label_lookup <- stats::setNames(
  spec_sensitivity$predictor_dictionary$label,
  spec_sensitivity$predictor_dictionary$variable
)
forest_wrapped_labels <- vapply(
  forest_label_lookup[forest_variable_order],
  function(value) paste(strwrap(value, width = 36), collapse = "\n"),
  character(1)
)
forest_data <- forest_data |>
  dplyr::mutate(
    model_label = factor(.data$model_label, levels = forest_model_levels),
    variable = factor(.data$variable, levels = rev(forest_variable_order)),
    plot_label = factor(
      unname(forest_wrapped_labels[as.character(.data$variable)]),
      levels = rev(unname(forest_wrapped_labels))
    ),
    domain_label = factor(
      dplyr::recode(
        .data$domain,
        geography = "Geography",
        socioeconomic_demographic = "SES & demographic"
      ),
      levels = c("Geography", "SES & demographic")
    )
  )
stop_unless(
  nrow(forest_data) == 48L && !anyNA(forest_data$model_label) &&
    !anyNA(forest_data$plot_label) &&
    all(is.finite(forest_data$estimate)) &&
    all(is.finite(forest_data$conf_low)) &&
    all(is.finite(forest_data$conf_high)),
  "F8 coefficient extraction did not produce the expected 48 finite rows."
)
f8_model_counts <- table(forest_data$model_label)
stop_unless(
  identical(as.integer(f8_model_counts), c(3L, 15L, 15L, 15L)),
  "F8 model-by-predictor counts are not 3/15/15/15."
)
spatial_ols_reference <- spatial_models$coefficients |>
  dplyr::filter(
    .data$model_id %in% c(
      "ols_log1p_geo_reference", "ols_log1p_full_reference"
    ),
    .data$term != "(Intercept)"
  ) |>
  dplyr::transmute(
    model_label = dplyr::recode(
      .data$model_id,
      ols_log1p_geo_reference = "Geo-only OLS",
      ols_log1p_full_reference = "SES-full OLS"
    ),
    variable = .data$variable,
    step53_point_estimate = .data$estimate
  )
ols_point_reconciliation <- ols_forest |>
  dplyr::select("model_label", "variable", step52_point_estimate = "estimate") |>
  dplyr::left_join(
    spatial_ols_reference, by = c("model_label", "variable")
  )
ols_point_max_abs_difference <- max(
  abs(
    ols_point_reconciliation$step52_point_estimate -
      ols_point_reconciliation$step53_point_estimate
  )
)
formula_for <- function(specifications, model_id) {
  formula <- specifications$formula[specifications$model_id == model_id]
  stop_unless(length(formula) == 1L, paste0("Missing formula for ", model_id, "."))
  unname(gsub("[[:space:]]+", "", formula))
}
ols_formula_reconciled <- identical(
  formula_for(nonspatial_models$model_specification, "ols_log1p_geo"),
  formula_for(spatial_models$model_specification, "ols_log1p_geo_reference")
) && identical(
  formula_for(nonspatial_models$model_specification, "ols_log1p_full"),
  formula_for(spatial_models$model_specification, "ols_log1p_full_reference")
)
model_n_reconciled <- identical(
  as.integer(nonspatial_models$metadata$n_model_complete),
  as.integer(spatial_models$metadata$n_model)
)
primary_basis_flag <- unique(spec_sensitivity$p08_handoff$primary_basis_adequacy_flag)
primary_outcome_k <- unique(spec_sensitivity$p08_handoff$primary_outcome_k_index)
primary_outcome_k_p <- unique(spec_sensitivity$p08_handoff$primary_outcome_k_check_p)
primary_residual_moran_p <- unique(
  spec_sensitivity$p08_handoff$primary_residual_moran_permutation_p
)
stop_unless(
  identical(primary_basis_flag, "basis_inadequacy_signal") &&
    length(primary_outcome_k) == 1L && length(primary_outcome_k_p) == 1L &&
    length(primary_residual_moran_p) == 1L,
  "F8 could not reconcile the primary Spatial+ basis diagnostics."
)
f8_caption <- paste(
  strwrap(
    paste0(
      "Outcome: log(1 + E2SFCA access); N = 1,397. 95% intervals: OLS HC3 ",
      "robust; SEM asymptotic model-based; Spatial+ conditional model-based ",
      "(stage-1 uncertainty not propagated). ",
      "OLS/SEM use original standardized predictors. Spatial+ uses ",
      "coordinate-residualized components in original-SD units."
    ),
    width = 112
  ),
  collapse = "\n"
)
f8_caption <- paste0(
  f8_caption, "\n",
  paste(
    strwrap(
      sprintf(
        paste0(
          "Primary Spatial+ k=100 retains a basis-inadequacy signal ",
          "(outcome k-index = %.3f, k-check p < .001; residual Moran ",
          "permutation p < .001). Associations are descriptive, not causal."
        ),
        primary_outcome_k
      ),
      width = 112
    ),
    collapse = "\n"
  )
)
f8 <- ggplot2::ggplot(
  forest_data,
  ggplot2::aes(
    x = .data$estimate, y = .data$plot_label,
    xmin = .data$conf_low, xmax = .data$conf_high,
    color = .data$model_label, shape = .data$model_label
  )
) +
  ggplot2::geom_vline(
    xintercept = 0, color = "#4D4D4D", linetype = "22", linewidth = 0.5
  ) +
  ggplot2::geom_errorbar(
    width = 0, orientation = "y",
    position = ggplot2::position_dodge(width = 0.62), linewidth = 0.55
  ) +
  ggplot2::geom_point(
    position = ggplot2::position_dodge(width = 0.62), size = 2.1,
    stroke = 0.75
  ) +
  ggplot2::facet_grid(
    rows = ggplot2::vars(.data$domain_label), scales = "free_y", space = "free_y"
  ) +
  ggplot2::scale_color_manual(
    values = c(
      "Geo-only OLS" = "#6F6F6F", "SES-full OLS" = "#0072B2",
      "SES-full SEM" = "#D55E00", "Spatial+ (k=100)" = "#009E73"
    ),
    drop = FALSE, name = "Specification"
  ) +
  ggplot2::scale_shape_manual(
    values = c(
      "Geo-only OLS" = 1, "SES-full OLS" = 16,
      "SES-full SEM" = 17, "Spatial+ (k=100)" = 15
    ),
    drop = FALSE, name = "Specification"
  ) +
  ggplot2::scale_x_continuous(
    breaks = seq(-0.25, 0.15, 0.05),
    labels = scales::label_number(accuracy = 0.01),
    expand = ggplot2::expansion(mult = c(0.04, 0.06))
  ) +
  ggplot2::labs(
    title = "Community-characteristic coefficients across specifications",
    subtitle = paste0(
      "Original standardized predictors (OLS/SEM) versus coordinate-",
      "residualized predictors (Spatial+): estimands differ"
    ),
    x = "Coefficient for log(1 + E2SFCA access) (95% CI)", y = NULL,
    caption = f8_caption
  ) +
  p01_publication_theme(9.3) +
  ggplot2::theme(
    legend.position = "bottom",
    legend.box = "vertical",
    panel.spacing.y = grid::unit(0.35, "cm"),
    strip.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
    strip.placement = "outside",
    plot.caption = ggplot2::element_text(lineheight = 0.95)
  )

figure_specs <- list(
  F1 = list(plot = f1, width = 7.2, height = 7.8),
  F2 = list(plot = f2, width = 7.2, height = 10.5),
  F3 = list(plot = f3, width = 7.2, height = 7.8),
  F4 = list(plot = f4, width = 7.2, height = 6.2),
  F5 = list(plot = f5, width = 7.2, height = 5.6),
  F6 = list(plot = f6, width = 7.2, height = 7.8),
  F7 = list(plot = f7, width = 7.2, height = 5.4),
  F8 = list(plot = f8, width = 7.2, height = 9.8)
)

file_qa <- dplyr::bind_rows(lapply(names(figure_specs), function(figure_id) {
  specification <- figure_specs[[figure_id]]
  p01_save_figure(
    plot = specification$plot, figure_id = figure_id,
    directory = FIGURE_DIRECTORY, width = specification$width,
    height = specification$height, dpi = 300
  )
}))
# File-level QA uses poppler: pdfinfo confirms each PDF is a single page and
# pdfimages confirms it embeds no raster image (i.e., the figure is fully
# vector, so it stays crisp at any zoom). PNG width/height/dpi are checked too.
pdfinfo_binary <- Sys.which("pdfinfo")
pdfimages_binary <- Sys.which("pdfimages")
stop_unless(
  nzchar(pdfinfo_binary) && nzchar(pdfimages_binary),
  "Poppler pdfinfo and pdfimages are required for final PDF QA."
)
file_qa$pdf_pages <- NA_integer_
file_qa$pdf_embedded_raster_images <- NA_integer_
file_qa$png_width_px <- NA_integer_
file_qa$png_height_px <- NA_integer_
file_qa$png_dpi_x <- NA_real_
file_qa$png_dpi_y <- NA_real_
for (row_index in seq_len(nrow(file_qa))) {
  if (file_qa$format[[row_index]] == "pdf") {
    pdf_info <- system2(
      pdfinfo_binary, shQuote(file_qa$path[[row_index]]), stdout = TRUE
    )
    page_line <- grep("^Pages:[[:space:]]+", pdf_info, value = TRUE)
    stop_unless(length(page_line) == 1L, "Could not parse PDF page count.")
    file_qa$pdf_pages[[row_index]] <- as.integer(
      sub("^Pages:[[:space:]]+", "", page_line)
    )
    pdf_image_info <- system2(
      pdfimages_binary,
      c("-list", shQuote(file_qa$path[[row_index]])),
      stdout = TRUE
    )
    file_qa$pdf_embedded_raster_images[[row_index]] <- sum(
      grepl("^[[:space:]]*[0-9]+[[:space:]]+[0-9]+[[:space:]]+", pdf_image_info)
    )
  } else {
    png_image <- png::readPNG(
      file_qa$path[[row_index]], native = TRUE, info = TRUE
    )
    png_info <- attr(png_image, "info")
    file_qa$png_width_px[[row_index]] <- dim(png_image)[[2L]]
    file_qa$png_height_px[[row_index]] <- dim(png_image)[[1L]]
    file_qa$png_dpi_x[[row_index]] <- png_info$dpi[[1L]]
    file_qa$png_dpi_y[[row_index]] <- png_info$dpi[[2L]]
  }
}

metadata <- tibble::tribble(
  ~figure_id, ~title, ~source_analytic_files, ~source_key_numbers, ~caption, ~status, ~note,
  "F1", "E2SFCA desert map", "02_deserts_classified.rds", "desert_tracts_e2sfca; desert_rate_e2sfca", "E2SFCA access category by Alabama census tract under the primary 15-minute stepped-decay specification.", "rendered", "Public tract polygons only; county boundaries are dissolved from the same public geography. Excess Supply has zero tracts and is omitted from the legend; the caption states this explicitly.",
  "F2", "Three-method desert maps", "02_deserts_classified.rds", "desert_tracts_ppr; desert_tracts_2sfca; desert_tracts_e2sfca", "Parallel tract maps apply the same 0.33 threshold to PPR, 2SFCA, and E2SFCA.", "rendered", "All panels use the identical reporting universe and legend.",
  "F3", "Accessibility distributions", "02_deserts_classified.rds", "", "Distributions of tract accessibility scores under the three methods.", "rendered", "Log1p axis spacing preserves all observations and labels the original access scale.",
  "F4", "PPR-E2SFCA agreement", "02_deserts_classified.rds; 04_agreement.rds; 04_discordance.rds", "pearson_ppr_e2sfca; kappa_ppr_e2sfca", "PPR and E2SFCA scores and binary desert agreement among reporting-eligible tracts.", "rendered", "Both axes retain exact scores with log1p spacing.",
  "F5", "Threshold sensitivity", "04_threshold_sensitivity.rds", "desert_rate_gap_ppr_minus_e2sfca_t020; desert_rate_gap_ppr_minus_e2sfca_t050", "Desert-tract prevalence over thresholds from 0.20 to 0.50.", "rendered", "All 31 exact dense-grid thresholds are plotted.",
  "F6", "Discordance geography", "04_discordance.rds", "ppr_desert_only_tracts; e2sfca_desert_only_tracts", "Spatial distribution of agreement and disagreement between PPR and E2SFCA classifications.", "rendered", "Public tract polygons only.",
  "F7", "Urban-rural desert gap", "03_urban_rural.rds", "desert_rate_e2sfca_rural; desert_rate_e2sfca_urban; desert_rr_e2sfca_rural_vs_urban", "Urban and rural desert-tract prevalence by method under the primary overlap-50 definition.", "rendered", "Wilson 95% intervals are drawn from the canonical group summary.",
  "F8", "Regression coefficient forest", "05_nonspatial_models.rds; 05_spatial_models.rds; 05_spec_sensitivity.rds", "nonspatial_model_complete_tracts; nonspatial_full_ols_minority_beta; spatial_model_complete_tracts", "Geo-only OLS, SES-full OLS, Queen-W SEM, and primary Spatial+ coefficient comparison.", "rendered", "OLS uses Step 5.2 HC3 intervals; SEM uses Step 5.3 asymptotic intervals; Spatial+ uses Step 5.4 conditional intervals without propagated stage-1 uncertainty. Original-standardized and coordinate-residualized estimands, primary k=100 basis inadequacy, and non-causal scope are explicit."
)

data_counts <- tibble::tribble(
  ~figure_id, ~data_scope, ~n_rows_or_features, ~reconciliation,
  "F1", "all tract polygons", nrow(f1_data), "1,436 public census tracts",
  "F2", "tract-method polygon panels", nrow(f2_data), "1,436 tracts x 3 methods",
  "F3", "eligible tract-method scores", nrow(score_data), "1,409 tracts x 3 methods",
  "F4", "eligible tract pairs", nrow(f4_data), "1,409 paired PPR/E2SFCA scores",
  "F5", "threshold-method summaries", nrow(f5_data), "31 thresholds x 3 methods",
  "F6", "all tract polygons", nrow(f6_data), "1,436 public census tracts",
  "F7", "primary group-method summaries", nrow(f7_data), "2 groups x 3 methods",
  "F8", "finalized regression coefficients", nrow(forest_data), "3 geo-only + 15 SES-full OLS + 15 SEM + 15 Spatial+ rows"
)

qa_rows <- list()
add_qa <- function(check_id, expected, observed, tolerance = 0, note = "") {
  difference <- if (is.numeric(expected) && is.numeric(observed)) {
    observed - expected
  } else {
    NA_real_
  }
  passed <- if (is.numeric(expected) && is.numeric(observed)) {
    is.finite(difference) && abs(difference) <= tolerance
  } else {
    identical(as.character(observed), as.character(expected))
  }
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = check_id, expected = as.character(expected),
    observed = as.character(observed), difference = difference,
    tolerance = tolerance, passed = passed, note = note
  )
}

add_qa("classified_tracts", EXPECTED_TRACTS, nrow(classified))
add_qa("reporting_eligible_tracts", EXPECTED_ELIGIBLE, sum(eligible))
add_qa("public_geography_epsg", EXPECTED_EPSG, sf::st_crs(classified)$epsg)
add_qa("empty_public_geometries", 0, sum(sf::st_is_empty(classified)))
expected_f1_category_counts <- c(
  "No Access" = 203, "Severe Desert" = 316, "Desert" = 171,
  "Shortage" = 199, "Adequate" = 520, "Excess Supply" = 0,
  "Not reportable" = 27
)
for (category_name in names(expected_f1_category_counts)) {
  add_qa(
    paste0(
      "F1_category_count_",
      gsub("[^a-z0-9]+", "_", tolower(category_name))
    ),
    unname(expected_f1_category_counts[[category_name]]),
    f1_category_counts$n_tracts[f1_category_counts$category == category_name],
    note = if (category_name == "Excess Supply") {
      "Zero-count category is stated in the caption and omitted from the legend."
    } else {
      "Canonical E2SFCA category count."
    }
  )
}
add_qa("F1_positive_count_legend_entries", 6, length(f1_legend_levels))
add_qa(
  "F1_zero_count_legend_entries", 0,
  sum(
    f1_category_counts$shown_in_legend & f1_category_counts$n_tracts == 0
  ),
  note = "Prevents a blank legend key for an absent category."
)
for (method_index in seq_len(nrow(method_specs))) {
  specification <- method_specs[method_index, ]
  observed_count <- sum(classified[[specification$desert_column]][eligible])
  expected_count <- key_value(paste0("desert_tracts_", specification$method))
  add_qa(
    paste0("F2_desert_count_", specification$method),
    expected_count, observed_count,
    note = "Classification map exactly reconciles to key_numbers.csv."
  )
  threshold_count <- f5_data |>
    dplyr::filter(
      .data$threshold == PRIMARY_THRESHOLD,
      .data$method == specification$method_label
    ) |>
    dplyr::pull(.data$n_desert_tracts)
  add_qa(
    paste0("F5_primary_threshold_count_", specification$method),
    observed_count, threshold_count,
    note = "Threshold curve at 0.33 equals the canonical classification."
  )
}
add_qa("F4_pearson_ppr_e2sfca", key_value("pearson_ppr_e2sfca"), agreement_r, 1e-12)
add_qa("F4_kappa_ppr_e2sfca", key_value("kappa_ppr_e2sfca"), agreement_kappa, 1e-12)
discordance_summary <- discordance$summary
add_qa(
  "F6_ppr_only_count", key_value("ppr_desert_only_tracts"),
  discordance_summary$n_tracts[discordance_summary$discordance_group == "ppr_desert_only"]
)
add_qa(
  "F6_e2sfca_only_count", key_value("e2sfca_desert_only_tracts"),
  discordance_summary$n_tracts[discordance_summary$discordance_group == "e2sfca_desert_only"]
)
f7_e2 <- dplyr::filter(f7_data, .data$method == "E2SFCA")
add_qa(
  "F7_e2sfca_rural_rate_pct", key_value("desert_rate_e2sfca_rural"),
  100 * f7_e2$desert_tract_rate[f7_e2$urban_rural == "Rural"], 1e-10
)
add_qa(
  "F7_e2sfca_urban_rate_pct", key_value("desert_rate_e2sfca_urban"),
  100 * f7_e2$desert_tract_rate[f7_e2$urban_rural == "Urban"], 1e-10
)
add_qa(
  "F8_nonspatial_model_n", key_value("nonspatial_model_complete_tracts"),
  nrow(spec_sensitivity$coordinate_frame)
)
add_qa(
  "F8_spatial_model_n", key_value("spatial_model_complete_tracts"),
  nrow(spec_sensitivity$coordinate_frame)
)
f8_minority_ols <- forest_data |>
  dplyr::filter(
    .data$model_label == "SES-full OLS", .data$variable == "minority_rate"
  ) |>
  dplyr::pull(.data$estimate)
add_qa(
  "F8_full_ols_minority_beta",
  key_value("nonspatial_full_ols_minority_beta"), f8_minority_ols, 1e-9,
  note = "Step 5.3 model-based point estimate equals the Step 5.2 key number."
)
add_qa("F8_coefficient_rows", 48, nrow(forest_data))
for (model_index in seq_along(forest_model_levels)) {
  expected_rows <- c(3, 15, 15, 15)[[model_index]]
  add_qa(
    paste0("F8_rows_", gsub("[^a-z0-9]+", "_", tolower(forest_model_levels[[model_index]]))),
    expected_rows,
    sum(forest_data$model_label == forest_model_levels[[model_index]])
  )
}
add_qa(
  "F8_unique_model_variable_rows", 48,
  nrow(dplyr::distinct(forest_data, .data$model_label, .data$variable))
)
add_qa(
  "F8_step52_step53_model_n_reconciled", TRUE, model_n_reconciled,
  note = "All four specifications use the same finalized N=1,397 frame."
)
add_qa(
  "F8_step52_step53_ols_formula_reconciled", TRUE, ols_formula_reconciled,
  note = "Whitespace-normalized geo-only and SES-full OLS formulas match."
)
add_qa(
  "F8_step52_step53_ols_point_estimate_max_abs_diff", 0,
  ols_point_max_abs_difference, tolerance = 1e-14,
  note = "F8 takes HC3 intervals from Step 5.2; its OLS point estimates reconcile to Step 5.3."
)
add_qa(
  "F8_interval_methods_explicit", 3,
  dplyr::n_distinct(forest_data$interval_method),
  note = paste(
    "OLS HC3; SEM asymptotic model-based; Spatial+ conditional model-based",
    "without propagated stage-1 uncertainty."
  )
)
add_qa(
  "F8_primary_spatialplus_basis", "basis_inadequacy_signal",
  primary_basis_flag,
  note = "The basis warning is retained in the visible F8 caption."
)
add_qa(
  "F8_spatialplus_estimand_explicit", TRUE,
  all(
    forest_data$estimand_group[forest_data$model_label == "Spatial+ (k=100)"] ==
      "Coordinate-residualized predictor, original-SD units"
  ),
  note = "Spatial+ is not presented as the same estimand as OLS/SEM."
)
for (source_index in seq_len(nrow(source_qa))) {
  add_qa(
    paste0("source_sha256_", sub("\\.rds$", "", source_qa$source_file[[source_index]])),
    source_qa$expected_sha256[[source_index]],
    source_qa$observed_sha256[[source_index]],
    note = source_qa$role[[source_index]]
  )
}
for (figure_id in paste0("F", 1:8)) {
  for (format in c("pdf", "png")) {
    file_row <- file_qa[
      file_qa$figure_id == figure_id & file_qa$format == format, , drop = FALSE
    ]
    add_qa(
      paste0(figure_id, "_", format, "_nonempty"),
      TRUE, nrow(file_row) == 1L && file_row$file_size_bytes > 1000,
      note = "Rendered artifact exists and exceeds 1,000 bytes."
    )
    if (format == "pdf") {
      add_qa(
        paste0(figure_id, "_pdf_one_page"), 1L, file_row$pdf_pages,
        note = "Poppler reports exactly one PDF page."
      )
      add_qa(
        paste0(figure_id, "_pdf_vector_no_raster"), 0L,
        file_row$pdf_embedded_raster_images,
        note = "Poppler pdfimages finds no embedded raster image; marks remain vector."
      )
    } else {
      add_qa(
        paste0(figure_id, "_png_width_px"),
        round(file_row$width_in * 300), file_row$png_width_px
      )
      add_qa(
        paste0(figure_id, "_png_height_px"),
        round(file_row$height_in * 300), file_row$png_height_px
      )
      add_qa(paste0(figure_id, "_png_dpi_x"), 300, file_row$png_dpi_x, 0.01)
      add_qa(paste0(figure_id, "_png_dpi_y"), 300, file_row$png_dpi_y, 0.01)
    }
  }
}
# The run only writes its metadata/QA sidecars if every figure check passed, so
# a figure whose plotted numbers drift from the canonical artifacts or the key
# registry stops the build rather than shipping a mismatched exhibit.
qa <- dplyr::bind_rows(qa_rows)
stop_unless(
  all(qa$passed),
  paste0(
    "Publication-figure QA failed: ",
    paste(qa$check_id[!qa$passed], collapse = ", "), "."
  )
)

p01_atomic_write_csv(metadata, METADATA_PATH)
p01_atomic_write_csv(qa, QA_PATH)
p01_atomic_write_csv(file_qa, FILE_QA_PATH)
p01_atomic_write_csv(data_counts, DATA_COUNT_PATH)
p01_atomic_write_csv(source_qa, SOURCE_QA_PATH)
p01_atomic_write_csv(f1_category_counts, F1_CATEGORY_COUNT_PATH)

message("Step 6.2 rendered F1-F8 (deterministic vector PDF + 300-dpi PNG).")
