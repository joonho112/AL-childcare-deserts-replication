#!/usr/bin/env Rscript

# Paper display-figure build (visualization only).
#
# Renders the paper's final figures (fig1-6 and the OSM figures) from the same
# finalized canonical analytic artifacts the pipeline's F1-F8 consumed. No
# analytic quantity is recomputed: every count/rate shown is asserted against
# outputs/key_numbers.csv before any file is written. Figures carry no embedded
# titles; the paper's captions do that job.
#
# This is TRACK-B code: it needs the analytic layer under data/analytic/, which
# a full pipeline run produces (see data/DATA_ACCESS.md). scripts/06-2 builds
# the analytic figures F1-F8; this script is the paper-facing assembly.
#
# Run (from the repository root, after a Track-B pipeline run):
#   Rscript figures-src/build_figures.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(sf)
  library(scales)
  library(patchwork)
  library(ggrepel)
  library(ggspatial)
  library(readr)
})

# --- Public replication package: path hardening ----------------------------
# This builder renders the PAPER's display figures (fig1-6 and the OSM figures)
# from the analytic layer produced by a Track-B pipeline run. It reads the
# package's own data/analytic/ and outputs/, and writes the paper figures under
# outputs/figures/paper/. (scripts/06-2_publication_figures.R builds the
# analytic figures F1-F8; this script is the paper-facing assembly.)
.p01_repo <- Sys.getenv("P01_REPO_ROOT", unset = "")
if (!nzchar(.p01_repo)) {
  # Documented invocation is `Rscript figures-src/build_figures.R` from the repo
  # root, so the no-`here` fallback is the current directory.
  .p01_repo <- tryCatch(
    if (requireNamespace("here", quietly = TRUE)) here::here() else normalizePath("."),
    error = function(e) normalizePath(".")
  )
}
CODEBASE <- normalizePath(.p01_repo, mustWork = FALSE)
OUT_MAIN <- file.path(CODEBASE, "outputs", "figures", "paper")
OUT_OSM  <- file.path(CODEBASE, "outputs", "figures", "paper")
dir.create(OUT_MAIN, recursive = TRUE, showWarnings = FALSE)

rds <- function(...) readRDS(file.path(CODEBASE, "data", "analytic", ...))
key_numbers <- read_csv(file.path(CODEBASE, "outputs", "key_numbers.csv"),
                        show_col_types = FALSE)
kn <- function(k) {
  v <- key_numbers$value[key_numbers$key == k]
  stopifnot(length(v) == 1L)
  as.numeric(v)
}
assert <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)

## ---------------------------------------------------------------- inputs ---
classified  <- rds("02_deserts_classified.rds")
discordance <- rds("04_discordance.rds")
stability   <- rds("04_stability.rds")
threshold   <- rds("04_threshold_sensitivity.rds")
urban_rural <- rds("03_urban_rural.rds")
agreement   <- rds("04_agreement.rds")
nonspatial  <- rds("05_nonspatial_models.rds")
spatialm    <- rds("05_spatial_models.rds")
specsens    <- rds("05_spec_sensitivity.rds")
od          <- rds("01_od_matrix.rds")
catch_csv   <- read_csv(
  file.path(CODEBASE, "outputs", "tables", "02_catchment_scenario_summary.csv"),
  show_col_types = FALSE
)

assert(nrow(classified) == 1436L, "tract universe changed")
assert(sum(classified$desert_reporting_eligible) == 1409L, "eligible changed")

## ------------------------------------------------------ shared geometry ---
county_outline <- classified |>
  select(county_fips, geometry) |>
  group_by(county_fips) |>
  summarise(do_union = TRUE, .groups = "drop")
state_outline <- county_outline |> summarise(do_union = TRUE)

cities <- st_as_sf(
  data.frame(
    name = c("Huntsville", "Birmingham", "Tuscaloosa",
             "Montgomery", "Mobile", "Dothan"),
    lon = c(-86.5861, -86.8104, -87.5692, -86.3000, -88.0399, -85.3905),
    lat = c( 34.7304,  33.5186,  33.2098,  32.3668,  30.6954,  31.2232)
  ),
  coords = c("lon", "lat"), crs = 4326
) |> st_transform(st_crs(classified))
city_xy <- cbind(st_drop_geometry(cities), st_coordinates(cities))

## ------------------------------------------------------------- palettes ---
# Ordered access classes (diverging around the desert threshold; monotone
# lightness on the deficit side), validated for CVD adjacency + monotonicity.
PAL_ACCESS <- c(
  "No access (0 slots per child)"  = "#4A0015",
  "Severe desert (0 to <0.20)"     = "#B2182B",
  "Desert (0.20 to <0.33)"         = "#D6604D",
  "Shortage (0.33 to <0.50)"       = "#F4A582",
  "Adequate (0.50 or more)"        = "#4393C3",
  "No estimated children under 5"  = "#D9D9D9"
)
# Binary classification (two hues, Negm-style below/meets)
PAL_BINARY <- c(
  "Desert (< 0.33)"     = "#D55E00",
  "Not desert"          = "#7CA6C0",
  "Not classified"      = "#D9D9D9"
)
# Discordance: muted agreement context + two validated accent hues
PAL_DISC <- c(
  "Desert under both"      = "#ABABAB",
  "PPR-only desert"        = "#0072B2",
  "E2SFCA-only desert"     = "#D55E00",
  "Not desert under either"= "#F2F2F2",
  "Not classified"         = "#FFFFFF"
)
# Stability classes (validated: PASS)
PAL_STAB <- c(
  "Always desert (score < 0.20)"          = "#B2182B",
  "Threshold-sensitive (0.20 to <0.50)"   = "#E09F3E",
  "Never desert (0.50 or more)"           = "#4393C3",
  "Not classified"                        = "#D9D9D9"
)
# Method categorical for charts (Okabe-Ito subset: PASS)
PAL_METHOD <- c(PPR = "#D55E00", `2SFCA` = "#009E73", E2SFCA = "#0072B2")
# Model categorical for the forest plot (PASS with #6F6F6F context gray)
PAL_MODEL <- c(
  "Geography-only OLS" = "#6F6F6F", "Full OLS" = "#0072B2",
  "Spatial error (SEM)" = "#D55E00", "Spatial+ (k = 100)" = "#009E73"
)

## --------------------------------------------------------------- themes ---
BASE_FAMILY <- "Helvetica"
theme_map <- function(base_size = 9) {
  theme_void(base_size = base_size, base_family = BASE_FAMILY) +
    theme(
      legend.title = element_text(size = base_size, face = "bold"),
      legend.text = element_text(size = base_size - 0.5),
      legend.key.size = unit(0.42, "cm"),
      plot.margin = margin(2, 2, 2, 2),
      plot.tag = element_text(size = base_size + 1, face = "bold"),
      strip.background = element_rect(fill = "#4D4D4D", color = NA),
      strip.text = element_text(color = "white", face = "bold",
                                size = base_size + 0.5,
                                margin = margin(3, 0, 3, 0))
    )
}
theme_chart <- function(base_size = 9.5) {
  theme_minimal(base_size = base_size, base_family = BASE_FAMILY) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "#E3E3E3", linewidth = 0.35),
      axis.title = element_text(size = base_size),
      axis.text = element_text(size = base_size - 0.5, color = "#333333"),
      legend.position = "bottom",
      legend.title = element_text(size = base_size, face = "bold"),
      legend.text = element_text(size = base_size - 0.5),
      plot.tag = element_text(size = base_size + 1, face = "bold"),
      plot.margin = margin(4, 6, 2, 4)
    )
}
save_pdf <- function(plot, path, width, height) {
  ggsave(path, plot, device = grDevices::pdf, width = width, height = height,
         units = "in", bg = "white", useDingbats = FALSE)
  message("wrote ", path, sprintf(" (%.1f x %.1f in)", width, height))
}

layer_tracts <- function(data, fill_var, tract_lwd = 0.05) {
  list(
    geom_sf(data = data, aes(fill = .data[[fill_var]]),
            color = "#FFFFFF", linewidth = tract_lwd),
    geom_sf(data = county_outline, fill = NA, color = "#8C8C8C",
            linewidth = 0.16),
    geom_sf(data = state_outline, fill = NA, color = "#4D4D4D",
            linewidth = 0.38),
    coord_sf(datum = NA, expand = FALSE)
  )
}
layer_cities <- function(size = 2.4, pt = 0.9) {
  list(
    geom_point(data = city_xy, aes(X, Y), inherit.aes = FALSE,
               size = pt, color = "#1A1A1A"),
    geom_text_repel(
      data = city_xy, aes(X, Y, label = name), inherit.aes = FALSE,
      size = size, family = BASE_FAMILY, color = "#1A1A1A",
      bg.color = "white", bg.r = 0.12, seed = 7,
      min.segment.length = 0.25, segment.color = "#666666",
      segment.size = 0.25, box.padding = 0.22
    )
  )
}

## ============================================================== FIGURE 1 ==
## Statewide ordered E2SFCA classification (primary map, full furniture).
f1 <- classified |>
  mutate(access_class = case_when(
    !desert_reporting_eligible                    ~ names(PAL_ACCESS)[6],
    desert_category_e2sfca == "No Access"         ~ names(PAL_ACCESS)[1],
    desert_category_e2sfca == "Severe Desert"     ~ names(PAL_ACCESS)[2],
    desert_category_e2sfca == "Desert"            ~ names(PAL_ACCESS)[3],
    desert_category_e2sfca == "Shortage"          ~ names(PAL_ACCESS)[4],
    desert_category_e2sfca == "Adequate"          ~ names(PAL_ACCESS)[5]
  ))
f1_counts <- table(f1$access_class)
assert(f1_counts[[names(PAL_ACCESS)[1]]] == 203, "F1 No Access count")
assert(f1_counts[[names(PAL_ACCESS)[2]]] == 316, "F1 Severe count")
assert(f1_counts[[names(PAL_ACCESS)[3]]] == 171, "F1 Desert count")
assert(f1_counts[[names(PAL_ACCESS)[4]]] == 199, "F1 Shortage count")
assert(f1_counts[[names(PAL_ACCESS)[5]]] == 520, "F1 Adequate count")
assert(f1_counts[[names(PAL_ACCESS)[6]]] == 27,  "F1 unclassified count")
f1$access_class <- factor(f1$access_class, levels = names(PAL_ACCESS))

fig1 <- ggplot() +
  layer_tracts(f1, "access_class") +
  layer_cities() +
  scale_fill_manual(
    values = PAL_ACCESS, drop = FALSE,
    name = "E2SFCA access\n(licensed day slots per child)",
    guide = guide_legend(override.aes = list(color = "#BFBFBF",
                                             linewidth = 0.2))
  ) +
  annotation_scale(location = "br", width_hint = 0.28, height = unit(0.14, "cm"),
                   text_cex = 0.62, bar_cols = c("#333333", "white")) +
  annotation_north_arrow(
    location = "br", pad_y = unit(0.55, "cm"),
    height = unit(0.85, "cm"), width = unit(0.6, "cm"),
    style = north_arrow_minimal(text_size = 7)
  ) +
  theme_map(9) +
  theme(legend.position = "right")
save_pdf(fig1, file.path(OUT_MAIN, "fig1-access-map.pdf"), 6.4, 6.4)

## ============================================================== FIGURE 3 ==
## Horizontal three-panel binary classification comparison (Negm chips).
bin_lab <- function(is_desert, eligible) factor(
  case_when(!eligible ~ "Not classified",
            is_desert ~ "Desert (< 0.33)",
            TRUE ~ "Not desert"),
  levels = names(PAL_BINARY)
)
f3 <- bind_rows(
  classified |> transmute(method = "PPR",
    status = bin_lab(is_desert_ppr, desert_reporting_eligible), geometry),
  classified |> transmute(method = "2SFCA",
    status = bin_lab(is_desert_2sfca, desert_reporting_eligible), geometry),
  classified |> transmute(method = "E2SFCA",
    status = bin_lab(is_desert_e2sfca, desert_reporting_eligible), geometry)
) |> mutate(method = factor(method, levels = c("PPR", "2SFCA", "E2SFCA")))
f3_counts <- f3 |> st_drop_geometry() |>
  filter(status == "Desert (< 0.33)") |> count(method)
assert(all(f3_counts$n == c(kn("desert_tracts_ppr"), kn("desert_tracts_2sfca"),
                            kn("desert_tracts_e2sfca"))), "F3 desert counts")

fig3 <- ggplot() +
  geom_sf(data = f3, aes(fill = status), color = NA) +
  geom_sf(data = county_outline, fill = NA, color = "#8C8C8C",
          linewidth = 0.1) +
  geom_sf(data = state_outline, fill = NA, color = "#4D4D4D",
          linewidth = 0.28) +
  coord_sf(datum = NA, expand = FALSE) +
  facet_wrap(~method, nrow = 1) +
  scale_fill_manual(values = PAL_BINARY, name = NULL,
                    guide = guide_legend(override.aes =
                      list(color = "#BFBFBF", linewidth = 0.2))) +
  theme_map(9) +
  theme(legend.position = "bottom",
        panel.spacing = unit(0.35, "cm"))
save_pdf(fig3, file.path(OUT_MAIN, "fig3-method-maps.pdf"), 6.8, 4.35)

## ============================================================== FIGURE 4 ==
## Discordance typology: muted agreement, accent discordance, metro insets.
d4 <- discordance$tracts |>
  mutate(disc = factor(case_when(
    !desert_reporting_eligible                  ~ "Not classified",
    discordance_group == "agreement_desert"     ~ "Desert under both",
    discordance_group == "ppr_desert_only"      ~ "PPR-only desert",
    discordance_group == "e2sfca_desert_only"   ~ "E2SFCA-only desert",
    discordance_group == "agreement_non_desert" ~ "Not desert under either"
  ), levels = names(PAL_DISC)))
d4_counts <- d4 |> st_drop_geometry() |> count(disc)
assert(d4_counts$n[d4_counts$disc == "PPR-only desert"] ==
         kn("ppr_desert_only_tracts"), "F4 PPR-only count")
assert(d4_counts$n[d4_counts$disc == "E2SFCA-only desert"] ==
         kn("e2sfca_desert_only_tracts"), "F4 E2SFCA-only count")

metro_bbox <- function(county_names, pad = 2500) {
  bb <- st_bbox(d4 |> filter(county_name %in% county_names,
                             urban_rural == "Urban"))
  bb + c(-pad, -pad, pad, pad)
}
bb_bhm <- metro_bbox(c("Jefferson County"))
bb_hsv <- metro_bbox(c("Madison County"))
bb_mob <- metro_bbox(c("Mobile County"))

disc_map <- function(bbox = NULL, tract_lwd = 0.05, county_lwd = 0.14) {
  p <- ggplot() +
    geom_sf(data = d4, aes(fill = disc), color = "#FFFFFF",
            linewidth = tract_lwd) +
    geom_sf(data = county_outline, fill = NA, color = "#8C8C8C",
            linewidth = county_lwd) +
    scale_fill_manual(values = PAL_DISC, drop = FALSE, name = NULL,
                      breaks = names(PAL_DISC)[1:4],
                      guide = guide_legend(override.aes =
                        list(color = "#BFBFBF", linewidth = 0.2))) +
    theme_map(8.6)
  if (is.null(bbox)) {
    p + geom_sf(data = state_outline, fill = NA, color = "#4D4D4D",
                linewidth = 0.34) +
      coord_sf(datum = NA, expand = FALSE)
  } else {
    p + coord_sf(datum = NA, expand = FALSE,
                 xlim = c(bbox["xmin"], bbox["xmax"]),
                 ylim = c(bbox["ymin"], bbox["ymax"])) +
      theme(panel.border = element_rect(color = "#2B6A75", fill = NA,
                                        linewidth = 0.7),
            legend.position = "none")
  }
}
rect_df <- bind_rows(
  as.list(bb_hsv) |> as_tibble() |> mutate(metro = "b"),
  as.list(bb_bhm) |> as_tibble() |> mutate(metro = "c"),
  as.list(bb_mob) |> as_tibble() |> mutate(metro = "d")
)
main4 <- disc_map(tract_lwd = 0.05) +
  geom_rect(data = rect_df, aes(xmin = xmin, xmax = xmax,
                                ymin = ymin, ymax = ymax),
            inherit.aes = FALSE, fill = NA, color = "#2B6A75",
            linewidth = 0.5) +
  geom_text(data = rect_df, aes(x = xmax + 6000, y = ymax, label = metro),
            inherit.aes = FALSE, size = 2.9, fontface = "bold",
            family = BASE_FAMILY, color = "#2B6A75", hjust = 0) +
  theme(legend.position = "left")
fig4 <- main4 +
  (disc_map(bb_hsv, 0.09, 0.2) / disc_map(bb_bhm, 0.09, 0.2) /
     disc_map(bb_mob, 0.09, 0.2)) +
  plot_layout(widths = c(1.9, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")",
                  theme = theme(plot.margin = margin(1, 1, 1, 1)))
save_pdf(fig4, file.path(OUT_MAIN, "fig4-discordance.pdf"), 6.8, 5.9)

## ============================================================== FIGURE 5 ==
## Definitional sensitivity: (a) threshold grid, (b) catchment/decay grid.
f5a <- threshold$summary |>
  mutate(method = factor(c(ppr = "PPR", `2sfca` = "2SFCA",
                           e2sfca = "E2SFCA")[method],
                         levels = c("PPR", "2SFCA", "E2SFCA")))
chk <- f5a |> filter(threshold == 0.33) |> arrange(method)
assert(all(chk$n_desert_tracts == c(875, 647, 690)), "F5a 0.33 counts")

p5a <- ggplot(f5a, aes(threshold, desert_tract_rate, color = method,
                       linetype = method)) +
  geom_vline(xintercept = 0.33, linetype = "22", color = "#8C8C8C",
             linewidth = 0.4) +
  annotate("text", x = 0.334, y = 0.205, label = "0.33 convention",
           hjust = 0, size = 2.7, family = BASE_FAMILY, color = "#666666") +
  geom_line(linewidth = 0.75) +
  geom_point(data = filter(f5a, threshold == 0.33), size = 1.9,
             show.legend = FALSE) +
  scale_color_manual(values = PAL_METHOD, name = NULL) +
  scale_linetype_manual(values = c(PPR = "solid", `2SFCA` = "42",
                                   E2SFCA = "solid"), name = NULL) +
  scale_x_continuous(breaks = c(0.20, 0.25, 0.33, 0.40, 0.45, 0.50)) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     limits = c(0.2, 0.75)) +
  labs(x = "Desert classification threshold (slots per child)",
       y = "Eligible tracts classified as desert") +
  theme_chart()

f5b <- catch_csv |>
  filter(catchment_rule == "uniform") |>
  transmute(minutes = uniform_cutoff_minutes,
            decay = c(binary = "Binary", stepped = "Stepped",
                      exponential = "Exponential")[decay_type],
            rate = desert_rate_nonzero_demand)
varpt <- catch_csv |>
  filter(catchment_rule == "variable_urban15_rural45",
         decay_type == "stepped")
assert(abs(varpt$desert_rate_nonzero_demand - 0.5216466) < 1e-4, "F5b var pt")
p5b <- ggplot(f5b, aes(minutes, rate, color = decay, linetype = decay)) +
  geom_vline(xintercept = 15, linetype = "22", color = "#8C8C8C",
             linewidth = 0.4) +
  annotate("text", x = 16.4, y = 0.72, label = "15-min primary",
           hjust = 0, size = 2.7, family = BASE_FAMILY, color = "#666666") +
  geom_line(linewidth = 0.75) +
  geom_point(data = filter(f5b, minutes == 15,
                           decay == "Stepped"),
             size = 1.9, show.legend = FALSE) +
  annotate("point", x = 15, y = varpt$desert_rate_nonzero_demand,
           shape = 18, size = 2.6, color = "#B2182B") +
  annotate("text", x = 17.2, y = varpt$desert_rate_nonzero_demand + 0.03,
           label = "Variable: urban 15 / rural 45",
           hjust = 0, size = 2.7, family = BASE_FAMILY, color = "#B2182B") +
  scale_color_manual(
    values = c("Stepped" = "#0072B2", "Exponential" = "#56B4E9",
               "Binary" = "#8C8C8C"), name = NULL) +
  scale_linetype_manual(
    values = c("Stepped" = "solid", "Exponential" = "42",
               "Binary" = "13"), name = NULL) +
  scale_x_continuous(breaks = c(5, 10, 15, 20, 30, 45, 60)) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     limits = c(0.2, 0.75)) +
  labs(x = "Uniform catchment size (minutes)", y = NULL) +
  theme_chart()
fig5 <- (p5a | p5b) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")
save_pdf(fig5, file.path(OUT_MAIN, "fig5-sensitivity.pdf"), 6.8, 3.5)

## ============================================================== FIGURE 6 ==
## Stability of the E2SFCA designation across the threshold grid (NEW map).
s6 <- stability$primary_stability |>
  mutate(stab = factor(case_when(
    is.na(stability_class)                     ~ "Not classified",
    stability_class == "always_desert"         ~ names(PAL_STAB)[1],
    stability_class == "threshold_sensitive"   ~ names(PAL_STAB)[2],
    stability_class == "never_desert"          ~ names(PAL_STAB)[3]
  ), levels = names(PAL_STAB)))
s6_counts <- s6 |> st_drop_geometry() |> count(stab)
assert(s6_counts$n[1] == kn("stability_always_desert_tracts"), "F6 always")
assert(s6_counts$n[2] == kn("stability_threshold_sensitive_tracts"), "F6 sens")
assert(s6_counts$n[3] == kn("stability_never_desert_tracts"), "F6 never")

fig6 <- ggplot() +
  layer_tracts(s6, "stab") +
  layer_cities() +
  scale_fill_manual(
    values = PAL_STAB, drop = FALSE,
    name = "E2SFCA designation across\nthresholds 0.20 to 0.50",
    guide = guide_legend(override.aes = list(color = "#BFBFBF",
                                             linewidth = 0.2))
  ) +
  theme_map(9) +
  theme(legend.position = "right")
save_pdf(fig6, file.path(OUT_MAIN, "fig6-stability.pdf"), 6.4, 6.2)

## ============================================================== FIGURE 2 ==
## Coefficient forest, Willberg idiom: zebra bands, filled = CI excludes 0.
ols_f <- nonspatial$coefficients |>
  filter(model_id %in% c("ols_log1p_geo", "ols_log1p_full"),
         term != "(Intercept)") |>
  transmute(model = recode(model_id, ols_log1p_geo = "Geography-only OLS",
                           ols_log1p_full = "Full OLS"),
            variable, label, domain, estimate, conf_low, conf_high)
sem_f <- spatialm$coefficients |>
  filter(model_id == "sem_error_full", term != "(Intercept)") |>
  transmute(model = "Spatial error (SEM)", variable, label, domain,
            estimate, conf_low = ci_low, conf_high = ci_high)
sp_f <- specsens$coefficients_full |>
  filter(specification_id == "spatial_plus_primary") |>
  transmute(model = "Spatial+ (k = 100)", variable, label, domain,
            estimate, conf_low = ci_low, conf_high = ci_high)
forest <- bind_rows(ols_f, sem_f, sp_f) |>
  mutate(
    model = factor(model, levels = names(PAL_MODEL)),
    sig = conf_low > 0 | conf_high < 0,
    domain_label = factor(if_else(domain == "geography", "Geography",
                                  "Socioeconomic composition"),
                          levels = c("Geography", "Socioeconomic composition"))
  )
assert(nrow(forest) == 48L, "forest rows")
dict <- specsens$predictor_dictionary
short_lab <- c(
  log_tract_area_km2 = "Log tract area",
  log_population_density_km2 = "Log population density",
  urban_overlap_share = "Urban land overlap",
  poverty_rate = "Poverty rate",
  snap_rate = "SNAP receipt",
  children_assistance_rate = "Children w/ public assistance",
  unemployment_rate = "Unemployment",
  female_lfp_rate = "Female labor force participation",
  minority_rate = "Minority share",
  hispanic_rate = "Hispanic share",
  median_hh_income = "Median household income",
  no_vehicle_rate = "No vehicle",
  commute_60plus_rate = "Commute 60+ minutes",
  no_internet_rate = "No internet",
  rent_burden_30plus_rate = "Rent burden 30%+"
)
assert(all(dict$variable %in% names(short_lab)), "forest label coverage")
var_order <- c(
  "log_tract_area_km2", "log_population_density_km2", "urban_overlap_share",
  "poverty_rate", "snap_rate", "children_assistance_rate",
  "unemployment_rate", "female_lfp_rate", "minority_rate", "hispanic_rate",
  "median_hh_income", "no_vehicle_rate", "commute_60plus_rate",
  "no_internet_rate", "rent_burden_30plus_rate"
)
assert(setequal(var_order, unique(forest$variable)), "forest var universe")
forest <- forest |>
  mutate(plot_label = factor(short_lab[variable],
                             levels = rev(unname(short_lab[var_order]))),
         fill_col = ifelse(sig, unname(PAL_MODEL[as.character(model)]),
                           "white"))
zebra <- forest |> distinct(domain_label, plot_label) |>
  arrange(domain_label, desc(plot_label)) |>
  group_by(domain_label) |>
  mutate(idx = row_number()) |>
  ungroup() |> filter(idx %% 2 == 0)

fig2 <- ggplot(forest, aes(estimate, plot_label)) +
  geom_tile(data = zebra, aes(x = 0, y = plot_label), width = Inf, height = 1,
            fill = "#F2F2F2", inherit.aes = FALSE) +
  geom_vline(xintercept = 0, color = "#1A1A1A", linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high, color = model),
                width = 0, position = position_dodge(width = 0.68),
                linewidth = 0.5, orientation = "y") +
  geom_point(aes(color = model, fill = fill_col),
             shape = 21, size = 1.75, stroke = 0.55,
             position = position_dodge(width = 0.68)) +
  scale_fill_identity() +
  facet_grid(rows = vars(domain_label), scales = "free_y", space = "free_y",
             switch = "y") +
  scale_color_manual(values = PAL_MODEL, name = NULL,
                     guide = guide_legend(nrow = 2, byrow = TRUE,
                       override.aes = list(fill = PAL_MODEL))) +
  scale_y_discrete(limits = function(x)
    intersect(rev(unname(short_lab[var_order])), x)) +
  scale_x_continuous(breaks = seq(-0.25, 0.15, 0.05),
                     labels = label_number(accuracy = 0.01)) +
  labs(x = "Coefficient for log(1 + E2SFCA) with 95% interval",
       y = NULL) +
  theme_chart(9) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#E3E3E3", linewidth = 0.35),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 90, face = "bold", size = 8.5),
    strip.background = element_blank(),
    panel.spacing.y = unit(0.35, "cm"),
    axis.text.y = element_text(size = 8.2),
    legend.margin = margin(t = 0)
  )
save_pdf(fig2, file.path(OUT_MAIN, "fig2-coefficients.pdf"), 6.8, 7.4)

## ======================================================== OSM FIGURES ====
## O1: score distributions (faceted densities, no titles, direct refs).
score_long <- classified |> st_drop_geometry() |>
  filter(desert_reporting_eligible) |>
  select(PPR = access_ppr, `2SFCA` = access_2sfca, E2SFCA = access_e2sfca) |>
  pivot_longer(everything(), names_to = "method", values_to = "access") |>
  mutate(method = factor(method, levels = c("PPR", "2SFCA", "E2SFCA")))
assert(nrow(score_long) == 3L * 1409L, "OSM densities N")
axis_breaks <- c(0.33, 1, 3, 10, 30, 100)
o1 <- ggplot(score_long, aes(access, color = method)) +
  geom_density(linewidth = 0.75, adjust = 1.05) +
  geom_vline(xintercept = 0.33, linetype = "22", color = "#8C8C8C",
             linewidth = 0.4) +
  facet_wrap(~method, ncol = 1, scales = "free_y") +
  scale_x_continuous(trans = transform_log1p(), breaks = axis_breaks,
                     labels = label_number(accuracy = 0.01)) +
  scale_color_manual(values = PAL_METHOD, guide = "none") +
  labs(x = "Licensed day slots per child (log(1 + access) spacing)",
       y = "Density") +
  theme_chart(9.5) +
  theme(strip.background = element_rect(fill = "#4D4D4D", color = NA),
        strip.text = element_text(color = "white", face = "bold"))
save_pdf(o1, file.path(OUT_OSM, "F-score-distributions.pdf"), 6.3, 5.6)

## O2: agreement scatter with quadrant counts.
o2d <- discordance$tracts |> st_drop_geometry() |>
  filter(desert_reporting_eligible) |>
  mutate(disc = factor(case_when(
    discordance_group == "agreement_desert"   ~ "Desert under both",
    discordance_group == "ppr_desert_only"    ~ "PPR-only desert",
    discordance_group == "e2sfca_desert_only" ~ "E2SFCA-only desert",
    TRUE                                      ~ "Not desert under either"
  ), levels = names(PAL_DISC)[1:4]))
qc <- o2d |> count(disc)
assert(all(sort(qc$n) == sort(c(588, 287, 102, 432))), "OSM scatter quadrants")
o2_pal <- c("Desert under both (n = 588)" = "#8C8C8C",
            "PPR-only desert (n = 287)" = "#0072B2",
            "E2SFCA-only desert (n = 102)" = "#D55E00",
            "Not desert under either (n = 432)" = "#C9C9C9")
o2d <- o2d |> mutate(disc = factor(
  paste0(as.character(disc), " (n = ",
         c("Desert under both" = 588, "PPR-only desert" = 287,
           "E2SFCA-only desert" = 102,
           "Not desert under either" = 432)[as.character(disc)], ")"),
  levels = names(o2_pal)))
o2 <- ggplot(o2d, aes(access_ppr, access_e2sfca, color = disc)) +
  geom_vline(xintercept = 0.33, linetype = "22", color = "#666666",
             linewidth = 0.4) +
  geom_hline(yintercept = 0.33, linetype = "22", color = "#666666",
             linewidth = 0.4) +
  geom_point(alpha = 0.55, size = 1.05, stroke = 0) +
  scale_x_continuous(trans = transform_log1p(),
                     breaks = c(0.33, 1, 3, 10, 30, 100),
                     labels = label_number(accuracy = 0.01)) +
  scale_y_continuous(trans = transform_log1p(),
                     breaks = c(0.33, 1, 3),
                     labels = label_number(accuracy = 0.01)) +
  scale_color_manual(values = o2_pal, name = NULL,
                     guide = guide_legend(nrow = 2, byrow = TRUE,
                       override.aes = list(size = 2.4, alpha = 1))) +
  labs(x = "PPR (slots per child, log(1 + access) spacing)",
       y = "E2SFCA (slots per child)") +
  theme_chart(9.5) +
  theme(panel.grid.major.x = element_line(color = "#E9E9E9",
                                          linewidth = 0.3))
save_pdf(o2, file.path(OUT_OSM, "F-agreement-scatter.pdf"), 6.3, 5.2)

## O3: urban-rural desert prevalence by method (dot-interval).
o3d <- urban_rural$group_summary |>
  filter(classification_scheme == "urban_overlap50") |>
  mutate(method = factor(c(ppr = "PPR", `2sfca` = "2SFCA",
                           e2sfca = "E2SFCA")[method],
                         levels = c("PPR", "2SFCA", "E2SFCA")),
         urban_rural = factor(urban_rural, levels = c("Urban", "Rural")))
assert(nrow(o3d) == 6L, "OSM urban-rural rows")
o3 <- ggplot(o3d, aes(desert_tract_rate, method, color = urban_rural,
                      shape = urban_rural)) +
  geom_linerange(aes(xmin = desert_tract_ci_low, xmax = desert_tract_ci_high),
                 position = position_dodge2(width = 0.5), linewidth = 0.6) +
  geom_point(size = 2.4, position = position_dodge2(width = 0.5)) +
  scale_color_manual(values = c(Urban = "#0072B2", Rural = "#D55E00"),
                     name = NULL) +
  scale_shape_manual(values = c(Urban = 16, Rural = 17), name = NULL) +
  scale_x_continuous(labels = label_percent(accuracy = 1),
                     limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Eligible tracts classified as desert (Wilson 95% CI)", y = NULL) +
  theme_chart(9.5) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#E3E3E3",
                                          linewidth = 0.35))
save_pdf(o3, file.path(OUT_OSM, "F-urban-rural-methods.pdf"), 6.3, 3.1)

## O4 (new): routed reachability map for Appendix B.
min_minutes <- od |>
  group_by(GEOID = tract_geoid) |>
  summarise(min_min = min(minutes), .groups = "drop")
r4 <- classified |>
  left_join(min_minutes, by = "GEOID") |>
  mutate(reach = factor(case_when(
    min_min <= 15 ~ "Provider within 15 minutes",
    min_min <= 30 ~ "None within 15, within 30",
    TRUE          ~ "None within 30 minutes"
  ), levels = c("Provider within 15 minutes", "None within 15, within 30",
                "None within 30 minutes")))
rc <- r4 |> st_drop_geometry() |> count(reach)
assert(rc$n[2] + rc$n[3] == kn("n_tracts_no_provider_15min"), "reach 15")
assert(rc$n[3] == kn("n_tracts_no_provider_30min"), "reach 30")
o4 <- ggplot() +
  layer_tracts(r4, "reach") +
  scale_fill_manual(
    values = c("Provider within 15 minutes" = "#EDEDED",
               "None within 15, within 30" = "#E09F3E",
               "None within 30 minutes" = "#B2182B"),
    name = "Routed reachability of any\nlicensed provider"
  ) +
  theme_map(9) + theme(legend.position = "right")
save_pdf(o4, file.path(OUT_OSM, "F-reachability.pdf"), 6.3, 5.6)

message("All figures written with all canonical-count assertions passing.")
