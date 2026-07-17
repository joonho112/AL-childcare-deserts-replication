# Canonical run order

This manifest is the authoritative execution order for P01. Numbered scripts will be added here as implementation steps are completed.

## Execution rules

- Run scripts from the `codebase-P01/` root with a clean R session.
- Confirm every script's declared inputs exist before running it.
- Stop when a validation gate fails; document and resolve the issue before downstream execution.
- Read large source assets in place through constants in `R/fct_io.R`.
- Write canonical analysis objects only under `data/analytic/` and rebuildable objects under `data/interim/`.
- Freeze the complete headline registry through the deterministic Step 7.2 canonical-source rebuild; `append_key_number()` is retained only for incremental development. Downstream artifacts read `outputs/key_numbers.csv` instead of recomputing headline values.
- Use explicit procedure-specific fixed seeds and record them in the producing artifact. `20260715` is the default for non-inferential preparation; bootstrap, permutation, spatial-model, and GAM diagnostics use their separately documented fixed seeds.

## Scripts

1. `scripts/00-2_audit_sources.R`
   - Inputs: Tier A/B source assets registered in `R/fct_io.R` and the legacy datasets directory.
   - Outputs: `provenance/provenance.csv`, `provenance/source_audit_findings.csv`, `data/interim/00-2_source_audit.rds`, and `data/interim/00-2_tiger2020_tracts_audit.rds`.
   - Gate: D3, D8, and D9 must be directly confirmed; the protected Census key must not be read.

2. `scripts/01-1_prepare_supply.R`
   - Inputs: canonical `programs_all.rds` attributes and the curated provider sf coordinate layer.
   - Outputs: `data/analytic/01_supply_providers.rds`, `outputs/tables/01_supply_exclusion_flow.csv`, and `outputs/tables/01_supply_summary_by_type.csv`.
   - Gate: 2,167 registry records become 2,164 unique EPSG:26930 provider points by excluding only three records without curated coordinates; day slots sum to 117,062 and row-level PII fields are absent.

3. `scripts/01-2_prepare_demand.R`
   - Inputs: Census API 2023 ACS5 `B01001_003`/`B01001_027`, explicit 2020 TIGER cartographic tracts, the protected Census key, and Step 0.2 audit assets.
   - Outputs: `data/analytic/01_demand_tracts.rds`, `outputs/tables/01_demand_moe_fix.csv`, and `outputs/tables/01_demand_universe_reconciliation.csv`.
   - Gate: the explicit 2020 spatial universe contains 1,436 unique tracts; under-5 estimates sum to 294,417; the sex-specific 90% MOEs combine rowwise by RSS to 1,246 distinct tract values; the protected key is never written to an artifact.

4. `scripts/01-3_prepare_covariates.R`
   - Inputs: the Tier A 2023 ACS5 full E/M extract, a protected-key 2023 ACS5 supplement, Step 0.2 explicit 2020 tract geometry, and full-resolution 2020 Census UAC20 geometry.
   - Outputs: `data/analytic/01_covariates_tracts.rds`, `outputs/tables/01_covariate_dictionary.csv`, `outputs/tables/01_covariate_quality.csv`, `data/interim/01_covariate_correlations.rds`, and `provenance/01_covariate_sources.csv`.
   - Gate: 12 E/M/CV covariates cover exactly 1,436 unique tracts; rates remain in [0,1]; female LFP spans all age-16+ groups, commute >=60 includes 60–89 and 90+ minutes, rent burden excludes not-computed households, urban overlap is calculated in EPSG:5070, and population density uses Census land area.

5. `scripts/01-4_setup_osrm.sh` then `scripts/01-4_prepare_routed_od.R`
   - Inputs: fixed Geofabrik Alabama OSM PBF, fixed OSRM car profile and graph manifests, official 2020 Census tract mean centers of population, canonical supply/demand, and the legacy context isochrones.
   - Outputs: `data/analytic/01_od_matrix.rds`, `data/analytic/01_isochrones.rds`, `data/interim/01_population_weighted_centroids.rds`, `provenance/01_routing_metadata.{csv,rds}`, graph build/artifact manifests, and `outputs/tables/01_routing_qa_*.csv`.
   - Gate: every one of the 3,107,504 state OD pairs is routed by fixed OSRM MLD v26.7.3; the canonical <=165-km matrix has 1,430,357 unique continuous-time rows; exhaustive outside-buffer QA contains no route <=90 minutes; graph, cache, source, and profile hashes match; nulls remain explicit and are never assigned a fallback time.

6. `scripts/01-5_build_master_frames.R`
   - Inputs: canonical Step 1.1 supply, Step 1.2 demand, Step 1.3 covariates, Step 1.4 continuous OD, and Step 1.4 prefilter proof.
   - Outputs: `data/analytic/01_analytic_master_tract.rds`, `data/analytic/01_analytic_master_provider.rds`, `data/analytic/01_canonical_summary.rds`, `outputs/tables/01_universe_rules.csv`, `outputs/tables/01_master_missingness.csv`, and `outputs/tables/01_master_join_audit.csv`.
   - Gate: exact 1,436-tract and 2,164-provider universes survive with no key loss or PII; all five join audits pass; threshold summaries reproduce routed OD; zero-demand, high-CV, and no-provider denominator rules are explicit; six outputs rerun byte-identically.

7. `scripts/02-1_compute_ppr.R`
   - Inputs: canonical tract/provider master frames and the legacy PPR object for diagnostic reconciliation.
   - Outputs: `data/analytic/02_ppr.rds` and `outputs/tables/02_ppr_{summary,legacy_comparison,assignment_qa}.csv`.
   - Gate: every one of 2,164 providers is assigned once to a pinned 2020 tract; capacity totals are conserved; PPR is `NA` only for the 27 zero-demand tracts and is zero for nonzero-demand tracts without positive contained capacity; quality-adjusted numerators remain P02-only context.

8. `scripts/02-2_compute_2sfca.R`
   - Inputs: canonical continuous routed OD, tract/provider master frames, and the legacy 15-minute 2SFCA object for diagnostic reconciliation.
   - Outputs: `data/analytic/02_2sfca_15min.rds` and `outputs/tables/02_2sfca_{summary,legacy_comparison,package_validation}.csv`.
   - Gate: `accessibility` 1.5.0 is the primary engine; the binary decay includes exact 15-minute pairs; package and independent two-stage calculations agree; all 1,436 tracts are retained; reachable opportunity is conserved; no access score is missing or non-finite.

9. `scripts/02-3_compute_e2sfca.R`
   - Inputs: canonical continuous routed OD, tract/provider master frames, and the legacy E2SFCA object for diagnostic reconciliation.
   - Outputs: `data/analytic/02_e2sfca.rds` and `outputs/tables/02_e2sfca_{summary,legacy_comparison,decay_validation}.csv`.
   - Gate: `accessibility` 1.5.0 is the primary engine; corrected package steps implement the intended right-closed 0–5/5–10/10–15-minute weights exactly; package and independent weighted two-stage calculations agree; opportunity is conserved; all 1,436 scores are finite and non-negative.

Steps 7–9 source the shared `R/fct_access.R` entry point. Its measure-specific modules remain separate reviewable units under `R/fct_access_*.R`.

10. `scripts/02-4_classify_deserts.R`
    - Inputs: canonical Step 2.1 PPR, Step 2.2 2SFCA, Step 2.3 E2SFCA, and the tract master reporting-eligibility fields.
    - Outputs: `data/analytic/02_deserts_classified.rds` and `outputs/tables/02_desert_{summary,categories,agreement,legacy_comparison,qa}.csv`.
    - Gate: all three methods use the exact `score < 0.33` binary rule and common 1,409 nonzero-demand denominator; six ordered categories use explicit boundaries; 27 zero-demand tracts retain continuous scores but have undefined classifications; child-weighted and tract counts reconcile; canonical geometry/order and PII minimization survive; reruns are byte-identical.

11. `scripts/02-5_catchment_sensitivity.R`
    - Inputs: canonical continuous routed OD, tract/provider master frames, primary 15-minute 2SFCA/E2SFCA, and the Step 1.4 outer-annulus prefilter proof.
    - Outputs: `data/analytic/02_catchment_sensitivity.rds` and `outputs/tables/02_catchment_{scenario_summary,comparison_to_primary,family_comparisons,urban_rural_reclassification,variable_reclassification_tracts,qa,prefilter_proof}.csv`.
    - Gate: 24 specifications equal 34,464 unique scenario-tract rows; all scores use `accessibility` 1.5.0 and match independent full two-stage formulas; 15-minute baselines exactly reproduce Steps 2.2/2.3; stepped right-closed boundaries and exponential endpoints are exact; no-provider counts are nested; 60-minute prefilter completeness passes; outputs contain no NA/Inf/negative access or PII and rerun byte-identically.

Optional Step 2.6 (Monte Carlo demand uncertainty) is not in the canonical run order because the master plan requires explicit user opt-in. No opt-in was provided, so the required path proceeds directly to Phase 3.

12. `scripts/03-1_distributions_eda.R`
    - Inputs: canonical tract/provider frames and Step 2.4 classified access measures.
    - Outputs: `data/analytic/03_eda_summaries.rds`, `outputs/tables/03_eda_*.csv`, and two diagnostic PNGs under `outputs/figures/`.
    - Gate: the 1,436/1,409/804/605 all/reporting/low-CV/high-CV universes reconcile; supply totals remain 2,164 providers and 117,062 slots; Queen and symmetric-kNN4 weights have audited links/islands/components and W row sums; fixed-seed analytic/permutation Moran results reproduce independently; PII is absent and diagnostic figures render.

13. `scripts/03-2_descriptive_tables.R`
    - Inputs: analytic master frames, Step 2.4 classifications, and Step 3.1 EDA bundle.
    - Outputs: `data/analytic/03_table1_components.rds`, `outputs/tables/T1_descriptives.rds`, and 14 `outputs/tables/03_table1_*.csv` components.
    - Gate: supply, demand, access, urban/rural, and county components reconcile to canonical totals and upstream results; original QRIS missingness is distinct from analytic Star-1 fallback; every weighting/geography definition is labeled; aggregate PII fields are absent; legacy supply cells reconcile and outputs regenerate byte-identically.

14. `scripts/03-3_urban_rural_gradient.R`
    - Inputs: tract master and Step 2.4 classified access measures.
    - Outputs: `data/analytic/03_urban_rural.rds` and `outputs/tables/03_urban_rural_*.csv`.
    - Gate: primary overlap-50 and density-386 groups both conserve 1,409 tracts/294,417 children; all three method group statistics, risk ratios/CIs/effect sizes, and PPR-to-E2SFCA transition proxies reproduce independently; RUCC is not fabricated; PII is absent and reruns are deterministic.

15. `scripts/03-4_county_profiles.R`
    - Inputs: tract/provider masters and Step 2.4 classified access measures; legacy county profiles are diagnostic only.
    - Outputs: `data/analytic/03_county_profiles.rds`, `outputs/tables/county_summary.csv`, and `outputs/tables/03_county_*.csv`.
    - Gate: 67 counties conserve all tract/provider/demand/supply totals; registry-county supply and coordinate-based routing are explicitly distinguished; weighted/unweighted metrics are labeled; fresh 100%-desert and discordance results reproduce independently; legacy denominator differences are explicit; PII/geometry are excluded and outputs rerun deterministically.

16. `scripts/04-1_correlation_agreement.R`
    - Inputs: Step 2.4 classified continuous scores and binary desert labels.
    - Outputs: `data/analytic/04_agreement.rds` and `outputs/tables/04_agreement_*.csv`.
    - Gate: N=1,409 complete tract subjects; continuous correlations and pairwise confusion/Cohen kappa reproduce manually and with `irr`; Fleiss input is 1,409 subjects × 3 method raters; 2,000 fixed-seed joint-tract bootstrap CIs preserve within-tract dependence; legacy is diagnostic, PII is absent, and shadow reruns are byte-identical.

17. `scripts/04-2_threshold_sensitivity.R`
    - Inputs: Step 2.4 classified continuous scores and Step 4.1 agreement baseline.
    - Outputs: `data/analytic/04_threshold_sensitivity.rds` and `outputs/tables/04_threshold_sensitivity_*.csv`.
    - Gate: exact rounded grid 0.20–0.50 by 0.01, common N=1,409, strict `< threshold` semantics including equality cases, monotone tract/child counts, exact Step 2.4 flags and Step 4.1 kappa at 0.33, unique composite keys, no PII, and deterministic output.

18. `scripts/04-3_stability_analysis.R`
    - Inputs: Step 2.4 E2SFCA scores and the Step 4.2 threshold grid.
    - Outputs: `data/analytic/04_stability.rds` and `outputs/tables/04_stability_*.csv`.
    - Gate: strict score bands `<0.20`, `[0.20,0.50)`, and `>=0.50` partition the same 1,409 reporting tracts and 294,417 children; threshold-grid equivalence, urban/rural reconciliation, diagnostic-only legacy comparison, PII exclusion, and deterministic reruns all pass.

19. `scripts/04-4_discordance_analysis.R`
    - Inputs: Step 2.4 classifications, Step 2.1 PPR containment data, tract master covariates, and Step 4.1 agreement cells; legacy top-50 files are diagnostic only.
    - Outputs: `data/analytic/04_discordance.rds` and `outputs/tables/04_discordance_*.csv`.
    - Gate: the four PPR/E2SFCA groups exhaust the 1,409-tract/294,417-child universe and exactly reproduce Step 4.1 orientation; containment and routed-access mechanisms, urban/rural and county totals, ACS E/M/nonmissing-CV summaries, three-method patterns, PII exclusion, and deterministic reruns pass all 14 QA checks.

20. `scripts/05-1_bivariate_associations.R`
    - Inputs: canonical tract master, covariate E/M/CV bundle, and Step 2.4 E2SFCA scores/classifications.
    - Outputs: `data/analytic/05_bivariate.rds` and seven `outputs/tables/05_bivariate_*.csv` tables.
    - Gate: the 1,409 reporting tracts support 12 ACS SES and 3 primary geographic associations; Pearson/Spearman, HC3 standardized OLS, robust MM, desert-minus-non-desert Hedges g, and HC3 logistic ORs reproduce independently; BH-FDR is limited to primary predictors; low-CV sensitivities, legacy diagnostics, PII exclusion, and deterministic reruns pass all 17 QA checks.

21. `scripts/05-2_nonspatial_regression.R`
    - Inputs: Step 5.1 variable dictionary/associations, canonical covariates, and Step 2.4 E2SFCA outcomes.
    - Outputs: `data/analytic/05_nonspatial_models.rds` and 15 `outputs/tables/05_nonspatial_*.csv` tables.
    - Gate: all six geo-only/SES-full models share the prespecified 1,397-tract complete-case universe; log1p OLS primary and raw-outcome sensitivity, HC3 coefficient/block inference, logistic fit/discrimination, rank/VIF/separation diagnostics, nested fit increments, ACS quality constraints, legacy diagnostics, PII exclusion, and deterministic reruns pass all 20 QA checks.

22. `scripts/05-3_spatial_regression.R`
    - Inputs: Step 5.2 shared model frame/formula, canonical tract polygons, and Step 3.1 Queen-weight specification/QA.
    - Outputs: `data/analytic/05_spatial_models.rds`, `data/analytic/05_spatial_weights.rds`, and 15 `outputs/tables/05_spatial_*.csv` tables.
    - Gate: full and N=1,397 subset Queen graphs reconcile exactly; OLS residual Moran and Rao diagnostics, same-sample SAR/SEM maximum-likelihood fits, AIC/BIC, filtered innovation Moran, zero-row-aware exact SAR impacts, explicit parameter-space bounds, legacy isolation, PII exclusion, and deterministic reruns pass all 16 QA checks.

23. `scripts/05-4_spec_sensitivity.R`
    - Inputs: Step 5.2 common model frame/formula, Step 5.3 Queen weights and reference OLS/SEM estimates, and canonical projected tract centroids.
    - Outputs: `data/analytic/05_spec_sensitivity.rds` and 16 `outputs/tables/05_spec_sensitivity_*.csv` tables.
    - Gate: all 15 predictors are separately residualized against a two-dimensional thin-plate coordinate smooth without restandardization; primary k=100 and prespecified k=50/150 sensitivities use the identical N=1,397 frame; focus-variable OLS/SEM/Spatial+ comparisons, residual Moran tests, smooth diagnostics, conditional-inference caveats, P08 handoff, PII exclusion, and deterministic reruns pass all 28 QA checks. Post-QA k=250 is diagnostic only.

24. `scripts/06-1_leaflet_maps.R`
    - Inputs: canonical tract/county geometry, geometry-only provider coordinates, and stored Step 2.4 PPR/2SFCA/E2SFCA classifications.
    - Outputs: `outputs/maps/leaflet_desert_e2sfca.html`, `outputs/maps/leaflet_method_compare.html`, and four `outputs/tables/06_leaflet_*.csv` QA/metadata tables.
    - Gate: each 1,436-feature method layer matches Step 2.4 exactly; provider payload contains coordinates only; self-contained widgets have no remote runtime resources or sidecars; local browser initialization/toggle counts pass with zero JavaScript errors; clean reruns are byte-identical.

25. `scripts/06-2_publication_figures.R`
    - Inputs: frozen analytic RDS artifacts from Steps 2.4, 3.3, 4.1–4.4, and 5.2–5.4 plus `outputs/key_numbers.csv`; no access score, classification, or regression coefficient is recomputed.
    - Outputs: `outputs/figures/F1..F8.{pdf,png}` and six `outputs/tables/06_figure_*.csv` metadata/QA tables.
    - Gate: F1–F8 reconcile to pinned upstream hashes and canonical counts/coefficients; PDFs are one-page vector-only, PNGs are 300 dpi, legends/captions expose absent categories and inferential caveats, 112 QA checks pass, all images pass independent visual review, and a clean second render is byte-identical for all 16 files.

26. `scripts/06-3_publication_tables.R`
    - Inputs: frozen Step 3.2 descriptive components, Steps 4.1/4.3 comparison bundles, Steps 5.2–5.4 model bundles, county profiles, and `outputs/key_numbers.csv`.
    - Outputs: `outputs/tables/T1..T6.{html,tex}` and four `outputs/tables/06_table_*.csv` metadata/QA tables.
    - Gate: 866 numeric cells reconcile to canonical artifacts; six HTML body matrices are exact; all six TeX fragments compile without overfull boxes; T5 distinguishes HC3, ML model-based, and conditional Spatial+ inference; T1 protected RDS is unchanged; 66 aggregate checks and deterministic rerenders pass.

27. `scripts/07-1_twp_reconciliation.R`
    - Inputs: `outputs/key_numbers.csv`, 16 canonical analysis/QA tables, the master-plan target table, Phase 7 instructions, and the Tier-C TWP regression section.
    - Outputs: `outputs/07_reconciliation.csv`, `outputs/07_reconciliation.md`, `outputs/tables/07_reconciliation_qa.csv`, and `outputs/tables/07_reconciliation_provenance.csv`.
    - Gate: 42 atomic targets cover every plan headline and required denominator/routing/MOE/regression/density resolution; all differences are classified as confirmed, corrected, or not comparable with no unknown blocker; 18 input hashes are recorded; 20 QA checks, PII scan, and deterministic rerun pass.

28. `scripts/07-2_rebuild_key_numbers.R`, `scripts/07-2_repro_rerun.R`, `scripts/07-2_repro_audit.R`, and `scripts/07-2_verify_audit_determinism.R`
    - Inputs: all 27 canonical run-order entries and their declared artifacts/QA; the 109-key frozen metadata specification; figure/table/manuscript key references; saved spatial objects and source/hash manifests.
    - Outputs: `outputs/07_repro_audit.md`, `outputs/07_sessionInfo.txt`, `outputs/key_numbers.sha256`, `outputs/tables/07_repro_*.csv`, `outputs/tables/07_repro_audit.rds`, and a byte-identical canonical rebuild of `outputs/key_numbers.csv`.
    - Gate: all 27 audited analysis entries pass; Steps 6.2, 6.3, and 7.1 rerun in clean R sessions with byte-identical primary artifacts; 1,577/1,577 explicit QA checks and 26/26 upstream hash links pass; all 109 registry rows rebuild from canonical sources to exact bytes; 52/52 required consumer keys resolve; CRS/seed/privacy/security checks pass; the audit generator reproduces 15/15 controlled outputs byte-for-byte; unresolved blockers are zero.
