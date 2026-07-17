#!/usr/bin/env Rscript

# ============================================================================
# Step 7.1 — Reconcile fresh results to the technical-working-paper (TWP)
#
# WHAT: Compares 42 atomic headline results from the fresh pipeline against the
#       frozen Tier-C TWP / master-plan targets. Each row is classified as
#       confirmed (matches), corrected (fresh supersedes a drifted/obsolete
#       target), or not_comparable (different estimand), with a cause code:
#       a = D8 MOE bug, b = universe/denominator label, c = SES regression
#       change, d = TWP/Tier-C error or obsolete method, e = unexplained.
# WHY:  It is the audit trail that lets a reader trust the new numbers -- every
#       divergence from the earlier working paper is explained, with 0 remaining
#       unexplained (`e`) differences the acceptance gate.
# INPUTS / OUTPUTS:
#       outputs/key_numbers.csv + Step 2-5 CSV tables + the TWP/plan markdown
#       sources  ->  outputs/07_reconciliation.csv, .md memo, and
#       outputs/tables/07_reconciliation_{provenance,qa}.csv.
# KEY:  (1) The TWP is a COMPARISON target only, never a fit target -- fresh
#       estimates are authoritative. (2) "not_comparable" is used honestly when
#       estimands genuinely differ (routed OD vs isochrone bands; log1p vs raw
#       AIC). (3) The TWP's density-vs-desert-probability contradiction is
#       resolved as sign-inverted. (4) Plan/TWP anchor strings are grep-verified
#       against the actual source files, so the contradiction is quoted, not
#       recalled. (5) Every fresh_key reference must resolve in key_numbers.csv.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 7.1: reconcile fresh canonical results to Tier-C TWP targets.
#
# Run from the codebase-P01 root after all Phase 1--6 analysis outputs exist:
#   Rscript scripts/07-1_twp_reconciliation.R

options(stringsAsFactors = FALSE)

required_packages <- c("digest", "readr", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Missing required packages: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}
if (!file.exists(file.path("R", "fct_io.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))

TABLE_DIR <- p01_path("outputs", "tables")
RECONCILIATION_PATH <- p01_path("outputs", "07_reconciliation.csv")
MEMO_PATH <- p01_path("outputs", "07_reconciliation.md")
QA_PATH <- file.path(TABLE_DIR, "07_reconciliation_qa.csv")
PROVENANCE_PATH <- file.path(TABLE_DIR, "07_reconciliation_provenance.csv")

TARGET_PLAN_PATH <- file.path(
  P01_PROJECT_ROOT, "log", "log-P01",
  "001_plan-master-P01-child-care-deserts", "02-assets-and-debts.qmd"
)
PHASE7_PLAN_PATH <- file.path(
  P01_PROJECT_ROOT, "log", "log-P01",
  "001_plan-master-P01-child-care-deserts", "10-phase7-verification.qmd"
)
TWP_ROOT <- file.path(
  P01_LAB_ROOT,
  "2024-09-17_CCDF Capacity-Building Planning Grant",
  "2026-01-06_DHR Spatial Paper Projects"
)
TWP_REGRESSION_PATH <- file.path(
  TWP_ROOT,
  "10_section-7_results_regression-analyses-f266aada-f194-4dba-b0db-96f32bcacf71.md"
)

INPUT_PATHS <- c(
  key_numbers = p01_path("outputs", "key_numbers.csv"),
  desert_summary = file.path(TABLE_DIR, "02_desert_summary.csv"),
  desert_legacy = file.path(TABLE_DIR, "02_desert_legacy_comparison.csv"),
  decay_validation = file.path(TABLE_DIR, "02_e2sfca_decay_validation.csv"),
  routing_legacy_comparison = file.path(
    TABLE_DIR, "01_routing_qa_legacy_comparison.csv"
  ),
  urban_rural = file.path(TABLE_DIR, "03_urban_rural_group_summary.csv"),
  moran_global = file.path(TABLE_DIR, "03_eda_moran_global.csv"),
  county_all_desert = file.path(
    TABLE_DIR, "03_county_100pct_e2sfca_desert.csv"
  ),
  moe_fix = file.path(TABLE_DIR, "01_demand_moe_fix.csv"),
  bivariate_continuous = file.path(
    TABLE_DIR, "05_bivariate_continuous.csv"
  ),
  bivariate_desert = file.path(TABLE_DIR, "05_bivariate_desert_effects.csv"),
  nonspatial_coefficients = file.path(
    TABLE_DIR, "05_nonspatial_coefficients.csv"
  ),
  nonspatial_fit = file.path(TABLE_DIR, "05_nonspatial_model_fit.csv"),
  nonspatial_legacy = file.path(
    TABLE_DIR, "05_nonspatial_legacy_diagnostic.csv"
  ),
  spatial_fit = file.path(TABLE_DIR, "05_spatial_model_fit.csv"),
  target_plan = TARGET_PLAN_PATH,
  phase7_plan = PHASE7_PLAN_PATH,
  twp_regression = TWP_REGRESSION_PATH
)

missing_inputs <- INPUT_PATHS[!file.exists(INPUT_PATHS)]
if (length(missing_inputs) > 0L) {
  stop(
    "Missing Step 7.1 input(s): ",
    paste(names(missing_inputs), collapse = ", "),
    call. = FALSE
  )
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

atomic_write_lines <- function(lines, path) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  writeLines(lines, temporary_path, useBytes = TRUE)
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

fmt_int <- function(x) {
  format(round(as.numeric(x)), scientific = FALSE, big.mark = ",", trim = TRUE)
}

fmt_num <- function(x, digits = 3L) {
  formatC(as.numeric(x), format = "f", digits = digits)
}

fmt_pct <- function(x, digits = 2L) {
  paste0(fmt_num(x, digits), "%")
}

read_csv_base <- function(path) {
  utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
}

key_numbers <- read_csv_base(INPUT_PATHS[["key_numbers"]])
required_key_columns <- c(
  "key", "value", "unit", "source_script", "computed_at", "note"
)
stop_unless(
  identical(names(key_numbers), required_key_columns),
  "key_numbers.csv schema changed."
)
stop_unless(
  !anyNA(key_numbers$key) && !anyDuplicated(key_numbers$key),
  "key_numbers.csv keys must be complete and unique."
)

# kn() is the single accessor for a fresh headline value: it looks a key up in
# the frozen registry, requires exactly one match, and requires it to be a
# finite number. Every "fresh" side of a reconciliation flows through here.
kn <- function(key) {
  index <- which(key_numbers$key == key)
  stop_unless(length(index) == 1L, paste0("Missing or duplicate key: ", key))
  value <- suppressWarnings(as.numeric(key_numbers$value[[index]]))
  stop_unless(is.finite(value), paste0("Non-numeric key value: ", key))
  value
}

desert <- read_csv_base(INPUT_PATHS[["desert_summary"]])
desert_legacy <- read_csv_base(INPUT_PATHS[["desert_legacy"]])
decay <- read_csv_base(INPUT_PATHS[["decay_validation"]])
routing <- read_csv_base(INPUT_PATHS[["routing_legacy_comparison"]])
urban_rural <- read_csv_base(INPUT_PATHS[["urban_rural"]])
moran <- read_csv_base(INPUT_PATHS[["moran_global"]])
counties <- read_csv_base(INPUT_PATHS[["county_all_desert"]])
moe <- read_csv_base(INPUT_PATHS[["moe_fix"]])
biv_cont <- read_csv_base(INPUT_PATHS[["bivariate_continuous"]])
biv_desert <- read_csv_base(INPUT_PATHS[["bivariate_desert"]])
nonspatial_coef <- read_csv_base(INPUT_PATHS[["nonspatial_coefficients"]])
nonspatial_fit <- read_csv_base(INPUT_PATHS[["nonspatial_fit"]])
nonspatial_legacy <- read_csv_base(INPUT_PATHS[["nonspatial_legacy"]])
spatial_fit <- read_csv_base(INPUT_PATHS[["spatial_fit"]])

one_row <- function(data, condition, label) {
  result <- data[condition, , drop = FALSE]
  stop_unless(nrow(result) == 1L, paste0("Expected one row: ", label))
  result
}

desert_ppr <- one_row(desert, desert$method == "ppr", "PPR desert")
desert_2sfca <- one_row(desert, desert$method == "2sfca", "2SFCA desert")
desert_e2sfca <- one_row(desert, desert$method == "e2sfca", "E2SFCA desert")
ur_e2 <- urban_rural[
  urban_rural$classification_scheme == "urban_overlap50" &
    urban_rural$scheme_role == "primary" & urban_rural$method == "e2sfca",
  , drop = FALSE
]
ur_rural <- one_row(ur_e2, ur_e2$urban_rural == "Rural", "rural E2SFCA")
ur_urban <- one_row(ur_e2, ur_e2$urban_rural == "Urban", "urban E2SFCA")
moran_all_queen <- one_row(
  moran,
  moran$universe == "all_tracts" & moran$weights_id == "queen_contiguity",
  "all-tract Queen Moran"
)

routing_value <- function(metric) {
  row <- one_row(routing, routing$metric == metric, paste0("routing ", metric))
  as.numeric(row$value)
}

moe_value <- function(metric, column = "fresh_value") {
  row <- one_row(moe, moe$metric == metric, paste0("MOE ", metric))
  as.numeric(row[[column]])
}

legacy_desert_count <- function(method) {
  row <- one_row(
    desert_legacy, desert_legacy$method == method,
    paste0("legacy desert ", method)
  )
  as.numeric(row$legacy_desert_tracts)
}

density_cont <- one_row(
  biv_cont,
  biv_cont$variable == "log_population_density_km2" &
    biv_cont$analysis_role == "primary",
  "primary density continuous association"
)
density_desert <- one_row(
  biv_desert,
  biv_desert$variable == "log_population_density_km2" &
    biv_desert$analysis_role == "primary",
  "primary density desert association"
)
full_density_logit <- one_row(
  nonspatial_coef,
  nonspatial_coef$model_id == "logit_full" &
    nonspatial_coef$term == "z_log_population_density_km2",
  "full-model density logistic coefficient"
)
geo_density_logit <- one_row(
  nonspatial_coef,
  nonspatial_coef$model_id == "logit_geo" &
    nonspatial_coef$term == "z_log_population_density_km2",
  "geo-model density logistic coefficient"
)

fit_value <- function(model_id, column) {
  row <- one_row(
    nonspatial_fit, nonspatial_fit$model_id == model_id,
    paste0("nonspatial fit ", model_id)
  )
  as.numeric(row[[column]])
}

legacy_model_value <- function(source, model, metric) {
  row <- one_row(
    nonspatial_legacy,
    nonspatial_legacy$source == source &
      nonspatial_legacy$model == model &
      nonspatial_legacy$metric == metric,
    paste(source, model, metric)
  )
  as.numeric(row$value)
}

spatial_primary <- spatial_fit[spatial_fit$model_role == "primary_full", ]
spatial_best <- one_row(
  spatial_primary,
  spatial_primary$aic == min(spatial_primary$aic),
  "best primary spatial model"
)

corrected_decay <- decay[decay$validation == "corrected_right_closed", ]
decay_weights <- c(
  corrected_decay$actual_weight[which.min(abs(corrected_decay$minutes - 4.999999))],
  corrected_decay$actual_weight[which.min(abs(corrected_decay$minutes - 7.5))],
  corrected_decay$actual_weight[which.min(abs(corrected_decay$minutes - 12.5))]
)

target_text <- readLines(TARGET_PLAN_PATH, warn = FALSE, encoding = "UTF-8")
phase7_text <- readLines(PHASE7_PLAN_PATH, warn = FALSE, encoding = "UTF-8")
twp_regression_text <- readLines(
  TWP_REGRESSION_PATH, warn = FALSE, encoding = "UTF-8"
)

# Each add_row() records one reconciliation: the fresh value, the TWP target,
# their difference, the cause classification, the verdict, and a plain-language
# explanation, plus the fresh key(s) and source file(s) it was drawn from. The
# blocks below walk the paper's headline numbers in reporting order.
reconciliation_rows <- list()
add_row <- function(
  metric_id, metric, fresh, twp, difference, classification, verdict,
  explanation, fresh_key = "", fresh_source, twp_source =
    "master plan §3 reconciliation targets"
) {
  reconciliation_rows[[length(reconciliation_rows) + 1L]] <<- tibble::tibble(
    metric_id = as.character(metric_id),
    metric = as.character(metric),
    fresh = as.character(fresh),
    twp = as.character(twp),
    difference = as.character(difference),
    classification = as.character(classification),
    verdict = as.character(verdict),
    explanation = as.character(explanation),
    fresh_key = as.character(fresh_key),
    fresh_source = as.character(fresh_source),
    twp_source = as.character(twp_source)
  )
}

# Stable source/data totals -------------------------------------------------
add_row(
  "tract_universe", "2020 Census tract universe",
  fmt_int(kn("n_tracts")), "1,436", "0 tracts", "match", "confirmed",
  "The pinned 2020 TIGER cartographic universe exactly reproduces the TWP target.",
  "n_tracts", "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)
add_row(
  "zero_demand_tracts", "Zero-demand tracts",
  fmt_int(kn("n_tracts_zero_demand")), "23", "+4 tracts", "b", "corrected",
  "Fresh GEOID-level B01001 estimates identify 27 zero-demand tracts. This resolves the plan/TWP denominator drift; the old count of 23 is not retained.",
  "n_tracts_zero_demand", "outputs/key_numbers.csv; outputs/tables/01_demand_moe_fix.csv"
)
add_row(
  "denominator_policy", "Canonical denominator policy",
  "1,436 spatial base; 1,409 nonzero-demand access/desert denominator; 1,397 regression complete cases",
  "1,436 and 1,409 coexist without consistent labels",
  "27 zero-demand exclusions; then 12 model-variable incomplete cases", "b+c", "corrected",
  "Maps and all-tract spatial summaries retain 1,436 tracts. Demand-normalized access/desert rates use 1,409 (=1,436-27). Models use the prespecified 1,397 complete-case frame. These are distinct, labeled estimands rather than competing denominators.",
  "n_tracts;n_tracts_nonzero_demand;nonspatial_model_complete_tracts",
  "outputs/key_numbers.csv; outputs/tables/05_nonspatial_complete_case_audit.csv",
  "master plan D10 denominator note; TWP sections 5 and 7"
)
add_row(
  "under5_total", "Children age 0--4, statewide total",
  fmt_int(kn("total_under5")), "294,417", "0 children", "match", "confirmed",
  "Fresh sex-specific ACS estimates exactly preserve the verified TWP point-estimate total.",
  "total_under5", "outputs/key_numbers.csv; outputs/tables/01_demand_moe_fix.csv"
)
add_row(
  "provider_total", "Analytic licensed providers",
  fmt_int(kn("n_providers_analytic")), "2,164 (registry 2,167)", "0 analytic providers", "match", "confirmed",
  "The audited exclusion flow removes only three registry records without curated coordinates.",
  "n_providers_analytic", "outputs/key_numbers.csv; outputs/tables/01_supply_exclusion_flow.csv"
)
add_row(
  "slot_total", "Licensed day slots",
  fmt_int(kn("total_day_slots")), "117,062", "0 slots", "match", "confirmed",
  "The fresh analytic provider universe conserves the target licensed day-slot total.",
  "total_day_slots", "outputs/key_numbers.csv; outputs/tables/01_supply_summary_by_type.csv"
)
add_row(
  "slots_per_child", "Statewide licensed day slots per child",
  fmt_num(kn("slots_per_child_state"), 6L), "0.398", 
  paste0(fmt_num(kn("slots_per_child_state") - 0.398, 6L), " (rounding)"),
  "match", "confirmed",
  "The ratio is computed from statewide totals (117,062/294,417), not as an average of tract ratios.",
  "slots_per_child_state", "outputs/key_numbers.csv"
)

# Access inputs and classification -----------------------------------------
add_row(
  "od_pairs_15min", "Tract-provider pairs at or below 15 minutes",
  paste0(
    fmt_int(routing_value("fresh_routed_pairs_le_15")),
    " routed pairs (", fmt_int(kn("n_od_pairs")), "-row <=165 km routed OD superset)"
  ),
  "45,825 isochrone-containment band pairs",
  paste0(
    "+", fmt_int(routing_value("fresh_routed_pairs_le_15") -
                    routing_value("legacy_isochrone_band_pairs_le_15")),
    " if naively subtracted; estimands are not interchangeable"
  ),
  "d", "not_comparable",
  paste0(
    "The TWP value is an obsolete containment-band input, not routed travel time. Fresh OSRM has ",
    fmt_int(routing_value("pair_overlap")), " overlapping pairs, ",
    fmt_int(routing_value("legacy_only")), " legacy-only, and ",
    fmt_int(routing_value("routed_only")), " routed-only pairs (Jaccard ",
    fmt_num(routing_value("jaccard_pair_agreement"), 3L),
    "). Treating 45,825 as a routed-OD target would be a TWP/Tier-C method error."
  ),
  "n_od_pairs", "outputs/tables/01_routing_qa_legacy_comparison.csv; outputs/key_numbers.csv"
)
add_row(
  "e2sfca_decay", "E2SFCA right-closed decay weights",
  paste(fmt_num(decay_weights, 2L), collapse = " / "),
  "1.00 / 0.68 / 0.22 (0--5 / 5--10 / 10--15 min)", "0 at all three bands",
  "match", "confirmed",
  "The corrected accessibility-package step boundaries reproduce the intended right-closed weights, including exact 5/10/15-minute cases.",
  "", "outputs/tables/02_e2sfca_decay_validation.csv"
)
add_row(
  "desert_threshold", "Child-care-desert threshold and rule",
  paste0(fmt_num(unique(desert$threshold), 2L), ", score < threshold"),
  "0.33", "0", "match", "confirmed",
  "All three measures use the same strict score < 0.33 rule on the 1,409-tract eligible universe.",
  "", "outputs/tables/02_desert_summary.csv"
)

# Headline desert estimates -------------------------------------------------
add_row(
  "e2sfca_desert_count", "E2SFCA desert tracts",
  fmt_int(kn("desert_tracts_e2sfca")), "733", "-43 tracts", "d", "corrected",
  paste0(
    "Fresh continuous routed times, corrected decay boundaries, and the package-backed two-stage computation replace the Tier-C result. The frozen legacy object itself contains ",
    fmt_int(legacy_desert_count("e2sfca")),
    ", not the TWP's 733, confirming internal TWP drift."
  ),
  "desert_tracts_e2sfca", "outputs/key_numbers.csv; outputs/tables/02_desert_legacy_comparison.csv"
)
add_row(
  "e2sfca_desert_rate", "E2SFCA tract desert rate",
  paste0(fmt_pct(kn("desert_rate_e2sfca"), 2L), " of 1,409"),
  "51.0% (733 of 1,436)",
  paste0(fmt_num(kn("desert_rate_e2sfca") - 51.0, 2L), " percentage points; count -43"),
  "b+d", "corrected",
  "The count changes under routed E2SFCA and the rate is now labeled against the nonzero-demand denominator. Zero-demand tracts are not silently classified as non-deserts.",
  "desert_rate_e2sfca;desert_tracts_e2sfca;n_tracts_nonzero_demand",
  "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)
add_row(
  "e2sfca_desert_child_rate", "Children in E2SFCA-desert tracts",
  paste0(fmt_pct(kn("desert_children_pct_e2sfca"), 2L), " (", fmt_int(desert_e2sfca$children_in_desert_tracts), " children)"),
  "52.8%", paste0(fmt_num(kn("desert_children_pct_e2sfca") - 52.8, 2L), " percentage points"),
  "d", "corrected",
  "Point demand totals are unchanged; the child-weighted difference follows the routed E2SFCA reclassification, not the MOE repair.",
  "desert_children_pct_e2sfca", "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)
add_row(
  "ppr_desert_count", "PPR desert tracts",
  fmt_int(kn("desert_tracts_ppr")), "875", "0 tracts", "match", "confirmed",
  "The PPR headline count is exactly reproduced on the eligible universe.",
  "desert_tracts_ppr", "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)
add_row(
  "ppr_desert_rate", "PPR tract desert rate",
  paste0(fmt_pct(kn("desert_rate_ppr"), 2L), " of 1,409"),
  "60.9% (=875/1,436)", paste0("+", fmt_num(kn("desert_rate_ppr") - 60.9, 2L), " percentage points"),
  "b", "corrected",
  "The numerator is unchanged. The fresh rate divides by 1,409 eligible tracts; the TWP rate divided the same 875 by all 1,436 tracts.",
  "desert_rate_ppr;desert_tracts_ppr;n_tracts_nonzero_demand",
  "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)
add_row(
  "two_sfca_desert_count", "2SFCA desert tracts",
  fmt_int(kn("desert_tracts_2sfca")), "689", "-42 tracts", "d", "corrected",
  paste0(
    "Fresh continuous routed catchments replace isochrone bands. The frozen legacy classification contains ",
    fmt_int(legacy_desert_count("2sfca")),
    ", not 689, so the TWP target also drifted from its underlying asset."
  ),
  "desert_tracts_2sfca", "outputs/key_numbers.csv; outputs/tables/02_desert_legacy_comparison.csv"
)
add_row(
  "two_sfca_desert_rate", "2SFCA tract desert rate",
  paste0(fmt_pct(kn("desert_rate_2sfca"), 2L), " of 1,409"),
  "48.0% (689 of 1,436)", paste0(fmt_num(kn("desert_rate_2sfca") - 48.0, 2L), " percentage points; count -42"),
  "b+d", "corrected",
  "Both routed reclassification and the explicit nonzero-demand denominator explain the difference.",
  "desert_rate_2sfca;desert_tracts_2sfca;n_tracts_nonzero_demand",
  "outputs/key_numbers.csv; outputs/tables/02_desert_summary.csv"
)

# Urban-rural and stability -------------------------------------------------
add_row(
  "rural_desert_rate", "Rural E2SFCA desert rate",
  paste0(fmt_pct(kn("desert_rate_e2sfca_rural"), 2L), " (589/816)"),
  "73.1%", paste0(fmt_num(kn("desert_rate_e2sfca_rural") - 73.1, 2L), " percentage points"),
  "b+d", "corrected",
  "Fresh primary geography is land-area urban overlap <50%, combined with routed E2SFCA and the eligible denominator; the rural estimate remains close to the Tier-C value.",
  "desert_rate_e2sfca_rural", "outputs/key_numbers.csv; outputs/tables/03_urban_rural_group_summary.csv"
)
add_row(
  "urban_desert_rate", "Urban E2SFCA desert rate",
  paste0(fmt_pct(kn("desert_rate_e2sfca_urban"), 2L), " (101/593)"),
  "8.2%", paste0("+", fmt_num(kn("desert_rate_e2sfca_urban") - 8.2, 2L), " percentage points"),
  "b+d", "corrected",
  "The TWP's urban estimate used legacy geography/access inputs. The canonical overlap-50 definition and routed E2SFCA yield 17.03%; the old 8.2% is not reproduced by the frozen, prespecified workflow.",
  "desert_rate_e2sfca_urban", "outputs/key_numbers.csv; outputs/tables/03_urban_rural_group_summary.csv"
)
add_row(
  "rural_urban_desert_rr", "Rural-to-urban E2SFCA desert risk ratio",
  fmt_num(kn("desert_rr_e2sfca_rural_vs_urban"), 3L),
  "approximately 8.915 (approximately 9x)",
  fmt_num(kn("desert_rr_e2sfca_rural_vs_urban") - 8.914634, 3L),
  "b+d", "corrected",
  "The fresh numerator/denominator rates imply a 4.238 risk ratio. Rural disadvantage remains large, but the TWP's approximately ninefold claim is rejected.",
  "desert_rr_e2sfca_rural_vs_urban", "outputs/key_numbers.csv; outputs/tables/03_urban_rural_gaps.csv"
)
add_row(
  "always_desert_count", "Always-desert tracts (E2SFCA <0.20)",
  fmt_int(kn("stability_always_desert_tracts")), "598", "-79 tracts", "d", "corrected",
  "Fresh routed E2SFCA with strict score <0.20 yields 519. The legacy value is retained only as a diagnostic and is not an acceptance target.",
  "stability_always_desert_tracts", "outputs/key_numbers.csv; outputs/tables/04_stability_legacy_diagnostic.csv"
)
add_row(
  "always_desert_rate", "Always-desert tract rate",
  paste0(fmt_pct(kn("stability_always_desert_pct"), 2L), " of 1,409"),
  "41.6% (=598/1,436)", paste0(fmt_num(kn("stability_always_desert_pct") - 41.6, 2L), " percentage points"),
  "b+d", "corrected",
  "The fresh count and the eligible denominator both differ from the TWP construction.",
  "stability_always_desert_pct;stability_always_desert_tracts;n_tracts_nonzero_demand",
  "outputs/key_numbers.csv; outputs/tables/04_stability_summary.csv"
)

# Method agreement and spatial clustering ---------------------------------
add_row(
  "ppr_e2sfca_pearson", "PPR versus E2SFCA Pearson correlation",
  fmt_num(kn("pearson_ppr_e2sfca"), 3L), "approximately 0.11",
  paste0("+", fmt_num(kn("pearson_ppr_e2sfca") - 0.11, 3L)),
  "match", "confirmed",
  "The fresh estimate remains consistent with the TWP's approximate conclusion that contained PPR and floating-catchment access are weakly correlated.",
  "pearson_ppr_e2sfca", "outputs/key_numbers.csv; outputs/tables/04_agreement_correlations.csv"
)
add_row(
  "ppr_e2sfca_kappa", "PPR versus E2SFCA Cohen kappa",
  fmt_num(kn("kappa_ppr_e2sfca"), 3L), "approximately 0.40",
  paste0("+", fmt_num(kn("kappa_ppr_e2sfca") - 0.40, 3L)),
  "d", "corrected",
  "The exact eligible-universe classification estimate is 0.451. It supports only moderate agreement but supersedes the rounded Tier-C value.",
  "kappa_ppr_e2sfca", "outputs/key_numbers.csv; outputs/tables/04_agreement_pairwise.csv"
)
add_row(
  "two_e2sfca_pearson", "2SFCA versus E2SFCA Pearson correlation",
  fmt_num(kn("pearson_2sfca_e2sfca"), 3L), "approximately 0.967",
  fmt_num(kn("pearson_2sfca_e2sfca") - 0.967, 3L),
  "match", "confirmed",
  "The difference is five thousandths; the substantive conclusion of very high score correlation is reproduced under routed OD.",
  "pearson_2sfca_e2sfca", "outputs/key_numbers.csv; outputs/tables/04_agreement_correlations.csv"
)
add_row(
  "two_e2sfca_kappa", "2SFCA versus E2SFCA Cohen kappa",
  fmt_num(kn("kappa_2sfca_e2sfca"), 3L), "approximately 0.866",
  fmt_num(kn("kappa_2sfca_e2sfca") - 0.866, 3L),
  "d", "corrected",
  "Routed classifications yield kappa 0.828. Agreement remains strong, while the exact Tier-C value is not inherited.",
  "kappa_2sfca_e2sfca", "outputs/key_numbers.csv; outputs/tables/04_agreement_pairwise.csv"
)
add_row(
  "e2sfca_moran", "Global Moran I for E2SFCA",
  paste0(fmt_num(kn("moran_i_e2sfca_queen"), 3L), " (1,436 tracts; Queen, 2 islands)"),
  "0.39", fmt_num(kn("moran_i_e2sfca_queen") - 0.39, 3L),
  "d", "corrected",
  "The exact fresh statistic uses the pinned all-tract Queen graph, zero-policy, and explicit island adjustment. It confirms strong positive clustering but replaces the rounded legacy value.",
  "moran_i_e2sfca_queen", "outputs/key_numbers.csv; outputs/tables/03_eda_moran_global.csv"
)

# Regression reconciliation ------------------------------------------------
add_row(
  "regression_n", "Regression analysis sample",
  fmt_int(kn("nonspatial_model_complete_tracts")), "1,409 (geography-only legacy)", "-12 tracts", "b+c", "corrected",
  "The 15-predictor geography-plus-SES battery is fit on one frozen 1,397-tract complete-case frame. The 12 additional exclusions are missing model covariates, not zero-demand tracts.",
  "nonspatial_model_complete_tracts", "outputs/key_numbers.csv; outputs/tables/05_nonspatial_complete_case_audit.csv"
)
add_row(
  "geo_ols_r2", "Geography-only OLS R-squared",
  fmt_num(kn("nonspatial_ols_geo_r2"), 3L), "0.355",
  paste0("+", fmt_num(kn("nonspatial_ols_geo_r2") - 0.355, 3L)),
  "d", "not_comparable",
  paste0(
    "Fresh geography-only OLS uses log1p(E2SFCA), continuous urban overlap, the 1,397 shared sample, and routed access. The diagnostic legacy-compatible fresh raw model is R-squared ",
    fmt_num(legacy_model_value("fresh_legacy_compatible", "ols_basic", "r_squared"), 3L),
    "; no fresh model is forced to reproduce the TWP specification."
  ),
  "nonspatial_ols_geo_r2", "outputs/key_numbers.csv; outputs/tables/05_nonspatial_legacy_diagnostic.csv"
)
add_row(
  "full_ols_r2", "Primary geography-plus-SES OLS R-squared",
  fmt_num(kn("nonspatial_ols_full_r2"), 3L), "0.355 (legacy geography-only)",
  paste0("+", fmt_num(kn("nonspatial_ols_full_r2") - 0.355, 3L)),
  "c+d", "not_comparable",
  paste0(
    "Adding the prespecified SES battery on the same fresh sample raises R-squared from ",
    fmt_num(kn("nonspatial_ols_geo_r2"), 3L), " to ",
    fmt_num(kn("nonspatial_ols_full_r2"), 3L),
    ". The TWP is geography-only and uses a different outcome scale/specification."
  ),
  "nonspatial_ols_full_r2;nonspatial_ols_geo_r2;nonspatial_ols_ses_delta_r2",
  "outputs/key_numbers.csv; outputs/tables/05_nonspatial_nested_comparison.csv"
)
add_row(
  "geo_logit_auc", "Geography-only logistic AUC",
  fmt_num(kn("nonspatial_logit_geo_auc"), 3L), "0.89",
  fmt_num(kn("nonspatial_logit_geo_auc") - 0.89, 3L),
  "d", "not_comparable",
  paste0(
    "Fresh routed outcomes and continuous urban overlap yield in-sample AUC ",
    fmt_num(kn("nonspatial_logit_geo_auc"), 3L),
    ". The frozen legacy model reproduces ",
    fmt_num(legacy_model_value("frozen_Paper1", "logit_basic", "auc"), 3L),
    ", showing that the TWP value belongs to the old inputs/specification."
  ),
  "nonspatial_logit_geo_auc", "outputs/key_numbers.csv; outputs/tables/05_nonspatial_legacy_diagnostic.csv"
)
add_row(
  "full_logit_auc", "Primary geography-plus-SES logistic AUC",
  fmt_num(kn("nonspatial_logit_full_auc"), 3L), "0.89 (legacy geography-only)",
  fmt_num(kn("nonspatial_logit_full_auc") - 0.89, 3L),
  "c+d", "not_comparable",
  paste0(
    "The prespecified SES battery raises fresh in-sample AUC from ",
    fmt_num(kn("nonspatial_logit_geo_auc"), 3L), " to ",
    fmt_num(kn("nonspatial_logit_full_auc"), 3L),
    "; neither is external validation."
  ),
  "nonspatial_logit_full_auc;nonspatial_logit_geo_auc",
  "outputs/key_numbers.csv; outputs/tables/05_nonspatial_nested_comparison.csv"
)
add_row(
  "sem_aic", "Primary SEM AIC",
  fmt_num(kn("spatial_sem_aic"), 3L), "969.7", "AIC scales not comparable", "c+d", "not_comparable",
  "Fresh spatial models use log1p(E2SFCA), 15 predictors, N=1,397, and a pinned Queen-W graph. The TWP used raw E2SFCA, geography-only predictors, N=1,409, and different weights, so its positive AIC cannot be numerically compared to the fresh negative AIC.",
  "spatial_sem_aic", "outputs/key_numbers.csv; outputs/tables/05_spatial_legacy_diagnostic.csv"
)
add_row(
  "spatial_best_family", "AIC-preferred primary spatial family",
  as.character(spatial_best$model_family), "SEM", "same model family", "match", "confirmed",
  "Although raw AIC values are noncomparable across outcome/specification changes, SEM is the lowest-AIC spatial family in both workflows.",
  "spatial_ols_aic;spatial_sar_aic;spatial_sem_aic",
  "outputs/key_numbers.csv; outputs/tables/05_spatial_model_fit.csv"
)

# County signatures ---------------------------------------------------------
fresh_county_list <- paste(sub(" County$", "", counties$county_name), collapse = ", ")
add_row(
  "all_desert_counties_n", "Counties with 100% eligible-tract E2SFCA desert rate",
  fmt_int(kn("n_counties_100pct_e2sfca_desert")), "5", "-1 county", "b+d", "corrected",
  "Fresh county rates use only nonzero-demand tracts and routed E2SFCA. The legacy list is not an acceptance criterion.",
  "n_counties_100pct_e2sfca_desert", "outputs/key_numbers.csv; outputs/tables/03_county_100pct_e2sfca_desert.csv"
)
add_row(
  "all_desert_counties_list", "100% E2SFCA-desert county names",
  fresh_county_list, "Clay, Coosa, Lowndes, Washington, Wilcox",
  "Retained: Lowndes and Wilcox; added: Marshall and Pickens; removed: Clay, Coosa, Washington",
  "b+d", "corrected",
  "The list is regenerated from the canonical county profile after eligible-denominator and routed-access corrections.",
  "n_counties_100pct_e2sfca_desert", "outputs/tables/03_county_100pct_e2sfca_desert.csv"
)
add_row(
  "greene_supply_gap", "Greene County aggregate supply gap",
  paste0(fmt_pct(kn("greene_supply_gap_pct"), 2L), " (248 slots / 307 children)"),
  "approximately 19%", paste0("+", fmt_num(kn("greene_supply_gap_pct") - 19, 2L), " percentage points"),
  "match", "confirmed",
  "The corrected county profile preserves the TWP's aggregate-sufficiency signature.",
  "greene_supply_gap_pct", "outputs/key_numbers.csv; outputs/tables/county_summary.csv"
)
add_row(
  "greene_desert_rate", "Greene County E2SFCA desert rate",
  paste0(fmt_pct(kn("greene_desert_rate_e2sfca"), 2L), " (3/4 eligible tracts; 231/307 children)"),
  "75%", "0 percentage points", "match", "confirmed",
  "Greene remains the clearest example of a modest aggregate slot gap coexisting with spatial maldistribution.",
  "greene_desert_rate_e2sfca;greene_desert_children_pct_e2sfca",
  "outputs/key_numbers.csv; outputs/tables/county_summary.csv"
)

# MOE repair and the density/probability contradiction ---------------------
add_row(
  "moe_distinct", "Distinct tract-level under-5 MOEs",
  fmt_int(moe_value("moe_distinct")), "1 (all tracts = 5,267.295)",
  paste0("+", fmt_int(moe_value("moe_distinct") - 1), " distinct values"),
  "a", "corrected",
  "The scalar-broadcast D8 bug is removed by rowwise root-sum-of-squares of sex-specific 90% MOEs.",
  "", "outputs/tables/01_demand_moe_fix.csv"
)
add_row(
  "moe_distribution", "Under-5 tract MOE distribution",
  paste0(
    "median ", fmt_num(moe_value("moe_median"), 3L),
    "; range ", fmt_num(moe_value("moe_min"), 3L), "--",
    fmt_num(moe_value("moe_max"), 3L)
  ),
  "5,267.295 in every tract", "The legacy scalar is outside the fresh tract-level range",
  "a", "corrected",
  "The repair changes uncertainty diagnostics but not the verified 294,417 point-estimate total or point-estimate access measures.",
  "", "outputs/tables/01_demand_moe_fix.csv"
)
add_row(
  "high_cv_count", "High-CV nonzero-demand tracts (CV >0.40)",
  paste0(fmt_int(moe_value("high_cv_count_at_0.40")), "/1,409"),
  "1,409/1,409 under the broadcast MOE", "-804 high-CV tracts", "a+b", "corrected",
  "Corrected tract-specific MOEs and the labeled nonzero-demand denominator replace the artifact that marked every defined-CV tract high-CV.",
  "pct_tracts_high_cv", "outputs/key_numbers.csv; outputs/tables/01_demand_moe_fix.csv"
)
add_row(
  "density_probability_direction", "Density--desert probability direction (§7.4.5 contradiction)",
  paste0(
    "Marginal evidence decreases desert risk: density--access Spearman ",
    fmt_num(density_cont$spearman_rho, 3L), ", univariate desert OR ",
    fmt_num(density_desert$odds_ratio_per_sd, 3L),
    "; SES-full conditional OR ", fmt_num(full_density_logit$odds_ratio, 3L)
  ),
  "Table 14 OR=0.60 (decreasing), but §7.4.5 says probability rises from ~20% at low density to ~90% at high density",
  "The §7.4.5 curve direction contradicts the TWP's own coefficient table and descriptive results",
  "d", "corrected",
  paste0(
    "The §7.4.5 statement is sign-inverted and is not inherited. Fresh marginal and SES-full evidence both point toward lower desert risk at higher density. The fresh geography-only conditional OR is ",
    fmt_num(geo_density_logit$odds_ratio, 3L),
    " after jointly controlling for tract area and urban overlap; this suppression estimate is not a marginal density curve and does not rescue the TWP's unlabeled 20%→90% claim."
  ),
  "bivariate_spearman_log_density_e2sfca",
  "outputs/tables/05_bivariate_continuous.csv; outputs/tables/05_bivariate_desert_effects.csv; outputs/tables/05_nonspatial_coefficients.csv",
  "TWP §7.4.2 Table 14 and §7.4.5 Figure 14 interpretation"
)

reconciliation <- do.call(rbind, reconciliation_rows)
reconciliation$order <- seq_len(nrow(reconciliation))
reconciliation <- reconciliation[, c(
  "order", "metric_id", "metric", "fresh", "twp", "difference",
  "classification", "verdict", "explanation", "fresh_key",
  "fresh_source", "twp_source"
)]

# QA -----------------------------------------------------------------------
qa_rows <- list()
add_qa <- function(check_id, expected, observed, passed, note = "") {
  qa_rows[[length(qa_rows) + 1L]] <<- tibble::tibble(
    check_id = as.character(check_id),
    expected = as.character(expected),
    observed = as.character(observed),
    passed = isTRUE(passed),
    note = as.character(note)
  )
}

expected_metric_ids <- c(
  "tract_universe", "zero_demand_tracts", "denominator_policy",
  "under5_total", "provider_total", "slot_total", "slots_per_child",
  "od_pairs_15min", "e2sfca_decay", "desert_threshold",
  "e2sfca_desert_count", "e2sfca_desert_rate", "e2sfca_desert_child_rate",
  "ppr_desert_count", "ppr_desert_rate", "two_sfca_desert_count",
  "two_sfca_desert_rate", "rural_desert_rate", "urban_desert_rate",
  "rural_urban_desert_rr", "always_desert_count", "always_desert_rate",
  "ppr_e2sfca_pearson", "ppr_e2sfca_kappa", "two_e2sfca_pearson",
  "two_e2sfca_kappa", "e2sfca_moran", "regression_n", "geo_ols_r2",
  "full_ols_r2", "geo_logit_auc", "full_logit_auc", "sem_aic",
  "spatial_best_family", "all_desert_counties_n",
  "all_desert_counties_list", "greene_supply_gap", "greene_desert_rate",
  "moe_distinct", "moe_distribution", "high_cv_count",
  "density_probability_direction"
)

add_qa(
  "target_coverage", length(expected_metric_ids), nrow(reconciliation),
  identical(reconciliation$metric_id, expected_metric_ids),
  "Every plan §3 target plus the required denominator, routing, regression, MOE, and density-contradiction resolutions is represented once and in fixed order."
)
add_qa(
  "metric_ids_unique", nrow(reconciliation),
  length(unique(reconciliation$metric_id)),
  !anyDuplicated(reconciliation$metric_id)
)
add_qa(
  "no_missing_reconciliation_cells", 0,
  sum(is.na(reconciliation) | !nzchar(as.matrix(reconciliation))),
  !anyNA(reconciliation) &&
    all(nzchar(reconciliation$metric_id)) && all(nzchar(reconciliation$metric)) &&
    all(nzchar(reconciliation$fresh)) && all(nzchar(reconciliation$twp)) &&
    all(nzchar(reconciliation$difference)) &&
    all(nzchar(reconciliation$classification)) &&
    all(nzchar(reconciliation$verdict)) && all(nzchar(reconciliation$explanation)),
  "fresh_key is intentionally allowed to be empty for table-derived metrics."
)

# Enforce the controlled cause vocabulary and, crucially, that NO row is coded
# `e` (unexplained). A single unexplained difference would be a blocker: it
# would mean the fresh pipeline diverges from the TWP for a reason nobody traced.
allowed_tokens <- c("match", "a", "b", "c", "d", "e")
classification_tokens <- unlist(strsplit(reconciliation$classification, "+", fixed = TRUE))
add_qa(
  "classification_vocabulary", paste(allowed_tokens, collapse = ","),
  paste(sort(unique(classification_tokens)), collapse = ","),
  all(classification_tokens %in% allowed_tokens),
  "a=D8 MOE; b=universe/denominator; c=SES regression; d=TWP/Tier-C error or obsolete-method correction; e=unknown blocker; match=confirmed target."
)
add_qa(
  "unknown_blockers", 0, sum(classification_tokens == "e"),
  !any(classification_tokens == "e"),
  "No difference remains unexplained."
)
add_qa(
  "verdict_vocabulary", "confirmed,corrected,not_comparable",
  paste(sort(unique(reconciliation$verdict)), collapse = ","),
  all(reconciliation$verdict %in% c("confirmed", "corrected", "not_comparable"))
)

referenced_keys <- unique(unlist(strsplit(
  reconciliation$fresh_key[nzchar(reconciliation$fresh_key)], ";", fixed = TRUE
)))
add_qa(
  "fresh_key_references", length(referenced_keys),
  sum(referenced_keys %in% key_numbers$key),
  all(referenced_keys %in% key_numbers$key),
  "Every declared key reference resolves uniquely in outputs/key_numbers.csv."
)
add_qa(
  "canonical_denominators", "1436/27/1409/1397",
  paste(
    kn("n_tracts"), kn("n_tracts_zero_demand"),
    kn("n_tracts_nonzero_demand"), kn("nonspatial_model_complete_tracts"),
    sep = "/"
  ),
  kn("n_tracts") - kn("n_tracts_zero_demand") ==
    kn("n_tracts_nonzero_demand") &&
    kn("n_tracts_nonzero_demand") - kn("nonspatial_model_complete_tracts") == 12
)
add_qa(
  "desert_denominator_consistency", 1409,
  paste(unique(desert$n_eligible_tracts), collapse = ","),
  length(unique(desert$n_eligible_tracts)) == 1L &&
    isTRUE(all.equal(
      as.numeric(unique(desert$n_eligible_tracts)),
      kn("n_tracts_nonzero_demand")
    ))
)
add_qa(
  "desert_count_rate_crosscheck", "all key values match Step 2.4 table", "checked",
  isTRUE(all.equal(kn("desert_tracts_ppr"), desert_ppr$n_desert_tracts)) &&
    isTRUE(all.equal(kn("desert_rate_ppr"), desert_ppr$desert_tract_pct)) &&
    isTRUE(all.equal(kn("desert_tracts_2sfca"), desert_2sfca$n_desert_tracts)) &&
    isTRUE(all.equal(kn("desert_rate_2sfca"), desert_2sfca$desert_tract_pct)) &&
    isTRUE(all.equal(kn("desert_tracts_e2sfca"), desert_e2sfca$n_desert_tracts)) &&
    isTRUE(all.equal(kn("desert_rate_e2sfca"), desert_e2sfca$desert_tract_pct))
)
add_qa(
  "legacy_asset_target_drift", "2SFCA=681; E2SFCA=724",
  paste(
    legacy_desert_count("2sfca"), legacy_desert_count("e2sfca"), sep = "/"
  ),
  legacy_desert_count("2sfca") == 681 &&
    legacy_desert_count("e2sfca") == 724,
  "The TWP targets 689/733 do not reproduce the frozen legacy classification asset, independently confirming Tier-C drift."
)
add_qa(
  "urban_rural_crosscheck", "816+593=1409 and 589+101=690",
  paste(
    ur_rural$n_tracts, ur_urban$n_tracts,
    ur_rural$n_desert_tracts, ur_urban$n_desert_tracts,
    sep = "/"
  ),
  ur_rural$n_tracts + ur_urban$n_tracts == 1409 &&
    ur_rural$n_desert_tracts + ur_urban$n_desert_tracts ==
      desert_e2sfca$n_desert_tracts
)
add_qa(
  "moe_bug_removed", ">>1 distinct and no 5267.295 fresh MOE",
  paste0(moe_value("moe_distinct"), " distinct; max=", moe_value("moe_max")),
  moe_value("moe_distinct") == 1246 && moe_value("moe_max") < 5267.295
)
add_qa(
  "routed_vs_band_explicit", "47670 routed; 45825 band",
  paste(
    routing_value("fresh_routed_pairs_le_15"),
    routing_value("legacy_isochrone_band_pairs_le_15"), sep = "/"
  ),
  routing_value("fresh_routed_pairs_le_15") == 47670 &&
    routing_value("legacy_isochrone_band_pairs_le_15") == 45825 &&
    reconciliation$verdict[reconciliation$metric_id == "od_pairs_15min"] ==
      "not_comparable"
)
add_qa(
  "regression_change_explicit", "geo and SES-full estimates both shown", "present",
  all(c("geo_ols_r2", "full_ols_r2", "geo_logit_auc", "full_logit_auc",
        "sem_aic") %in% reconciliation$metric_id)
)
add_qa(
  "density_contradiction_resolved", "one explicit correction", 
  sum(reconciliation$metric_id == "density_probability_direction"),
  sum(reconciliation$metric_id == "density_probability_direction") == 1L &&
    reconciliation$classification[
      reconciliation$metric_id == "density_probability_direction"
    ] == "d" &&
    reconciliation$verdict[
      reconciliation$metric_id == "density_probability_direction"
    ] == "corrected"
)

# Verify the TWP/plan targets against the ACTUAL source documents: each anchor
# string must be found verbatim in the plan or TWP markdown. This is what lets
# the reconciliation quote the original figures (including the sign-inverted
# density-probability claim) rather than relying on memory of them.
target_anchors <- c(
  "| Tract 수 | 1,436",
  "| **E2SFCA desert** | 51.0% (733 tract; 아동 52.8%)",
  "| PPR desert | 60.9% (875 tract)",
  "| 2SFCA desert | 48.0% (689 tract)",
  "| **MOE=5,267 (D8)**"
)
twp_density_anchors <- c(
  "| Log Population Density | 0.60",
  "At low density (log = 2.5): ~20% desert probability",
  "At high density (log = 7.5): ~90% desert probability"
)
add_qa(
  "plan_target_anchors", length(target_anchors),
  sum(vapply(target_anchors, function(x) any(grepl(x, target_text, fixed = TRUE)), logical(1))),
  all(vapply(target_anchors, function(x) any(grepl(x, target_text, fixed = TRUE)), logical(1)))
)
add_qa(
  "twp_density_anchors", length(twp_density_anchors),
  sum(vapply(
    twp_density_anchors,
    function(x) any(grepl(x, twp_regression_text, fixed = TRUE)), logical(1)
  )),
  all(vapply(
    twp_density_anchors,
    function(x) any(grepl(x, twp_regression_text, fixed = TRUE)), logical(1)
  )),
  "The contradiction is verified against the Tier-C source, not recalled from prose."
)
add_qa(
  "phase7_required_checks", 3,
  sum(vapply(
    c("미설명 차이 0", "밀도-확률 모순", "두 분모"),
    function(x) any(grepl(x, phase7_text, fixed = TRUE)), logical(1)
  )),
  all(vapply(
    c("미설명 차이 0", "밀도-확률 모순", "두 분모"),
    function(x) any(grepl(x, phase7_text, fixed = TRUE)), logical(1)
  ))
)

output_text <- paste(
  c(
    unlist(reconciliation[c(
      "metric_id", "metric", "fresh", "twp", "difference", "classification",
      "verdict", "explanation", "fresh_key", "fresh_source", "twp_source"
    )]),
    names(INPUT_PATHS)
  ),
  collapse = "\n"
)
# Privacy gate for the public reconciliation: scan the assembled text for any
# email address, phone number, or secret/key literal before writing outputs.
pii_patterns <- c(
  email = "[[:alnum:]._%+-]+@[[:alnum:].-]+\\.[[:alpha:]]{2,}",
  us_phone = "(^|[^0-9])[0-9]{3}[-. )]+[0-9]{3}[-. ]+[0-9]{4}([^0-9]|$)",
  protected_secret = "(api[_ -]?key|census[_ -]?key)[[:space:]]*[:=][[:space:]]*[[:alnum:]]{8,}"
)
pii_hits <- vapply(
  pii_patterns, function(pattern) grepl(pattern, output_text, perl = TRUE,
                       ignore.case = TRUE), logical(1)
)
add_qa(
  "aggregate_output_pii_scan", 0, sum(pii_hits), !any(pii_hits),
  "The reconciliation contains aggregate metrics and portable source labels only."
)

qa <- do.call(rbind, qa_rows)
stop_unless(all(qa$passed), paste0(
  "Step 7.1 QA failed: ", paste(qa$check_id[!qa$passed], collapse = ", ")
))

# Deterministic input provenance -------------------------------------------
portable_path <- function(path) {
  normalized <- normalizePath(path, mustWork = TRUE)
  if (startsWith(normalized, paste0(P01_CODEBASE_ROOT, .Platform$file.sep))) {
    return(paste0(
      "codebase-P01/",
      substring(normalized, nchar(P01_CODEBASE_ROOT) + 2L)
    ))
  }
  if (startsWith(normalized, paste0(P01_PROJECT_ROOT, .Platform$file.sep))) {
    return(paste0(
      "project/", substring(normalized, nchar(P01_PROJECT_ROOT) + 2L)
    ))
  }
  if (startsWith(normalized, paste0(P01_LAB_ROOT, .Platform$file.sep))) {
    return(paste0(
      "$P01_LAB_ROOT/", substring(normalized, nchar(P01_LAB_ROOT) + 2L)
    ))
  }
  basename(normalized)
}

input_roles <- c(
  key_numbers = "canonical headline registry",
  desert_summary = "canonical classifications",
  desert_legacy = "frozen legacy classification diagnostic",
  decay_validation = "decay-boundary validation",
  routing_legacy_comparison = "routed-versus-band reconciliation",
  urban_rural = "canonical primary geography comparison",
  moran_global = "canonical spatial clustering",
  county_all_desert = "canonical county result",
  moe_fix = "D8 correction evidence",
  bivariate_continuous = "density-access evidence",
  bivariate_desert = "density-desert marginal evidence",
  nonspatial_coefficients = "conditional density and regression evidence",
  nonspatial_fit = "fresh model fit",
  nonspatial_legacy = "legacy model diagnostic",
  spatial_fit = "fresh spatial model fit",
  target_plan = "Tier-C target registry",
  phase7_plan = "Step 7.1 acceptance criteria",
  twp_regression = "Tier-C density contradiction source"
)
trust_tier <- ifelse(
  names(INPUT_PATHS) %in% c("target_plan", "phase7_plan", "twp_regression"),
  "Tier C / planning", "fresh canonical output"
)
# Provenance ledger: for every input, record its trust tier (fresh canonical
# output vs Tier-C planning source), its role, a portable relative path, and its
# SHA-256, so the reconciliation is auditable and machine-reproducible.
provenance <- tibble::tibble(
  source_id = names(INPUT_PATHS),
  trust_tier = trust_tier,
  role = unname(input_roles[names(INPUT_PATHS)]),
  path = vapply(INPUT_PATHS, portable_path, character(1)),
  sha256 = vapply(
    INPUT_PATHS, digest::digest, character(1), file = TRUE, algo = "sha256"
  )
)

# Concise durable memo ------------------------------------------------------
classification_counts <- sort(table(reconciliation$classification))
classification_lines <- paste0(
  "- `", names(classification_counts), "`: ",
  as.integer(classification_counts), " row(s)"
)
memo <- c(
  "# P01 Step 7.1 — TWP reconciliation memo",
  "",
  paste0(
    "The fresh pipeline resolves all ", nrow(reconciliation),
    " atomic headline checks. There are **0 unexplained (`e`) differences** and no blocker."
  ),
  "",
  "## Canonical denominators",
  "",
  "- `1,436`: pinned 2020 spatial universe for maps and all-tract summaries.",
  "- `1,409`: nonzero-demand universe (`1,436 - 27`) for demand-normalized access and desert rates.",
  "- `1,397`: one frozen complete-case frame for the 15-predictor regression battery (`1,409 - 12`).",
  "",
  "The TWP's 1,436/1,409 conflict is therefore resolved by labeling the estimand and exclusion rule, not by forcing one denominator onto every analysis.",
  "",
  "## Main reconciliations",
  "",
  paste0(
    "- E2SFCA deserts: **", fmt_int(kn("desert_tracts_e2sfca")),
    "/1,409 (", fmt_pct(kn("desert_rate_e2sfca"), 2L),
    ")**, replacing 733/1,436 (51.0%)."
  ),
  paste0(
    "- PPR deserts: the count remains **875**, while the labeled eligible-denominator rate is **",
    fmt_pct(kn("desert_rate_ppr"), 2L), "**, not 60.9% of all tracts."
  ),
  paste0(
    "- 2SFCA deserts: **", fmt_int(kn("desert_tracts_2sfca")),
    "/1,409 (", fmt_pct(kn("desert_rate_2sfca"), 2L),
    ")**, replacing 689/1,436 (48.0%)."
  ),
  paste0(
    "- Rural/urban E2SFCA desert rates are **",
    fmt_pct(kn("desert_rate_e2sfca_rural"), 2L), " / ",
    fmt_pct(kn("desert_rate_e2sfca_urban"), 2L),
    "** (risk ratio ", fmt_num(kn("desert_rr_e2sfca_rural_vs_urban"), 3L),
    "), so the TWP's approximately ninefold claim is not retained."
  ),
  paste0(
    "- Always-desert tracts are **", fmt_int(kn("stability_always_desert_tracts")),
    " (", fmt_pct(kn("stability_always_desert_pct"), 2L),
    ")**, not 598 (41.6%)."
  ),
  "- The TWP's 45,825 pairs are isochrone-containment bands. Fresh OSRM yields 47,670 actual <=15-minute pairs inside a 1,430,357-row routed prefilter; these are not the same estimand.",
  "- The MOE broadcast bug is removed: 1,246 distinct tract MOEs replace one statewide scalar, while the 294,417 child point total remains unchanged.",
  "",
  "## Density–probability contradiction",
  "",
  paste0(
    "TWP §7.4.2 reports density OR=0.60 (lower desert odds), but §7.4.5 says predicted desert probability increases from about 20% to 90% as density rises. The latter is sign-inverted. Fresh marginal evidence (Spearman ",
    fmt_num(density_cont$spearman_rho, 3L), "; univariate OR ",
    fmt_num(density_desert$odds_ratio_per_sd, 3L),
    ") and the SES-full conditional OR (", fmt_num(full_density_logit$odds_ratio, 3L),
    ") do not support inheriting that unlabeled curve."
  ),
  "",
  "## Regression comparability",
  "",
  "The TWP regression is geography-only, raw-outcome, N=1,409, and uses legacy weights. Fresh primary models use log1p(E2SFCA), 15 geography-plus-SES predictors, N=1,397, and pinned Queen-W weights. Consequently, raw AIC values are not comparable. SEM remains the preferred family in both workflows; fresh OLS R² and logistic AUC are reported for both the nested geography-only and SES-full models.",
  "",
  "## Classification counts",
  "",
  classification_lines,
  "",
  "Full row-level evidence and source labels are in `outputs/07_reconciliation.csv`; input hashes and QA are in `outputs/tables/07_reconciliation_{provenance,qa}.csv`."
)

atomic_write_csv(reconciliation, RECONCILIATION_PATH)
atomic_write_lines(memo, MEMO_PATH)
atomic_write_csv(provenance, PROVENANCE_PATH)
atomic_write_csv(qa, QA_PATH)

message(
  "Step 7.1 complete: ", nrow(reconciliation), " reconciliations; ",
  nrow(qa), "/", nrow(qa), " QA checks passed; 0 unknown blockers."
)
