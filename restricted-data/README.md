# `restricted-data/` — the data contract

This directory is **empty in the public repository** and is git-ignored (except
this file). It is where you place the restricted and public source inputs *once
you have obtained them* (see [`../data/DATA_ACCESS.md`](../data/DATA_ACCESS.md)).
Nothing here is ever distributed.

The pipeline resolves source paths through `R/fct_io.R`. By default it looks under
this directory; to keep the data elsewhere, set the `P01_RESTRICTED_ROOT`
environment variable to that location. The expected layout and object contract
are below. File names match the `PATH_*` constants in `R/fct_io.R`, so if you use
these exact names the scripts run unmodified.

## Expected layout

```
restricted-data/
├── output/cleaned/
│   └── programs_all.rds                 # DHR licensed-provider registry (RESTRICTED)
├── 2025-10-17_all_programs_sf_object.rds # Melissa-geocoded provider points (RESTRICTED)
├── 2025-10-17_childcare_cumulative_isochrones_with_attributes.rds  # (RESTRICTED)
├── 2025-10-17_isochrone_all_childcare_raw.rds                      # (RESTRICTED)
├── 2025-10-18_AL_census_tracts_ACS5_2023_childcare_full_with_moe.rds     # ACS frozen extract (PUBLIC)
├── 2025-10-18_AL_census_tracts_ACS5_2023_childcare_compact_with_moe.rds  # (PUBLIC)
├── 2025-10-18_ACS 5-year Tract Variable List.rds                         # (PUBLIC)
├── census_api_key.txt                   # optional; or set CENSUS_API_KEY (PUBLIC signup)
├── Paper1_*.rds / Paper1_*.csv          # optional Tier-B reconciliation files (RESTRICTED; diagnostic only)
└── legacy/                              # optional legacy scripts referenced for provenance
```

The frozen ACS extracts are public data; you may substitute a live pull from the
Census API (`tidycensus`) instead of placing the frozen files. The Geofabrik OSM
extract and OSRM graph are built by `scripts/01-4_setup_osrm.sh` into
`data/interim/osrm/`, not placed here. Checksums for every source file are in
[`../provenance/source_manifest.csv`](../provenance/source_manifest.csv).

## Object contract for the two restricted inputs

If you are rebuilding these layers yourself (e.g. from a licensing export in
another state, or from a fresh Melissa geocode), match the fields the pipeline
actually reads. You do **not** need to reproduce any direct-identifier column;
Step 1.1 drops all of them.

### `programs_all.rds` — provider registry (≈ 2,167 rows)

A data frame with one row per licensed / license-exempt program. The analysis
uses only these non-identifying fields (plus a stable `facility_id` key):

| Field (role) | Description |
|---|---|
| `facility_id` | Stable unique key for each program. |
| facility type | Program type (center, family/group home, faith-based/exempt, …). |
| licensed capacity / day slots | Licensed capacity; the "slots" numerator (state total = 117,062). |
| ages served | Age range served (used to scope the under-5 supply). |
| hours of operation | Operating hours (context; not required for the core measures). |
| QRIS tier | Quality rating; unrated programs are coded Star 1 (a structural exemption, not non-participation). |
| latitude / longitude | Provider coordinates — but the authoritative coordinates come from the geocoded `sf` object below. |

Direct identifiers present in the raw registry (facility name, street address,
phone, personnel names, license number, and geocoder metadata) are **dropped in
Step 1.1** and never used downstream.

### `2025-10-17_all_programs_sf_object.rds` — provider points (2,164 rows)

An `sf` object of `POINT` geometry in **EPSG:4326** (longitude/latitude), keyed by
`facility_id`, giving the authoritative rooftop coordinate for each analytic
provider. These coordinates are the Melissa geocoding product and are the single
input that most tightly governs every travel-time and catchment calculation.
Step 1.1 keeps geometry + `facility_id` only.

## The universe the pipeline expects to reconstruct

When correctly assembled, the inputs yield: **2,164** analytic providers,
**117,062** licensed day slots, **1,436** census tracts (**1,409** with positive
under-5 demand), and **294,417** children under 5. If your rebuild does not hit
these totals, the Step 1.x validation gates will stop the run — by design.
