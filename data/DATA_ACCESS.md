# Data access

This is the data guide for the replication package of

> **Mapping Child Care Deserts in Alabama: A Methodological Comparison.**
> JoonHo Lee (2026).
> arXiv preprint [identifier forthcoming].
> <!-- TODO(author): replace with the arXiv identifier / DOI once posted. -->

It states what data the analysis uses, which inputs are **restricted** and cannot
be redistributed, which are **public** and can be re-fetched, exactly how a
legitimate researcher would obtain each one, and the object/column contract your
extracts must satisfy for the pipeline to run without modification.

**This package ships code and results, not data.** No provider records, no
geocoded coordinates, and no analytic data objects are included. That is a
deliberate constraint of a confidential-data study, not an oversight — see
[What is, and is not, shipped](#5-what-is-and-is-not-shipped).

---

## 1. Who needs this, and who does not

**If you only want to read the code, understand the methods, or verify the
results, you need nothing here.** The annotated pipeline in `scripts/` and `R/`,
the rendered [guide](../guide/), and the shipped results in `outputs/` (the
frozen `key_numbers.csv` registry, tables `T1`–`T6`, figures `F1`–`F8`) are all
in the repository. `Rscript manifest/verify_outputs.R` confirms their integrity.
This is **Track A** in the guide.

**If you want to re-run the analysis end to end (Track B), you need the source
data.** The pipeline consumes one restricted administrative dataset, one
restricted commercial dataset, and several public datasets. The restricted two
are the reason this package cannot ship data:

- **Alabama DHR licensed-provider records** — the *supply* side (who is licensed,
  where, capacity, ages served, hours, quality rating). Confidential
  administrative data under a data use agreement. See [Section 2](#2-the-restricted-dhr-provider-data).
- **Melissa geocoding** — the rooftop coordinates that place each provider for
  travel-time routing. A commercial, single-use product. See [Section 3](#3-the-restricted-melissa-geocoding).

Everything else the pipeline reads is public and re-fetchable
([Section 4](#4-the-public-data-acs-tiger-osm)).

---

## 2. The restricted DHR provider data

**What it is.** The study's provider universe is the Alabama Department of Human
Resources (DHR) administrative registry of licensed and license-exempt child care
programs — a statewide snapshot (the study used one dated 2025-09-12) giving each
program's type, licensed capacity, ages served, hours of operation, and quality
(QRIS) rating. In the pipeline this is `programs_all` (2,167 records → 2,164
analytic providers, 117,062 licensed day slots). **Step 1.1 drops every direct
identifier** (facility name, street address, phone, personnel names, license
number) at the very first step; no identifier enters any analytic or published
file.

**Why it is restricted.** The data were shared with the University of Alabama
under a Federal Demonstration Partnership one-way Data Transfer and Use
Agreement. They are confidential under Alabama law (Ala. Code § 38-2-6). The
agreement bars redistribution: the recipient "shall not disclose, release, sell,
rent, lease, loan, or otherwise grant access to the Data to any third party"
without DHR's prior written consent, and personally identifiable information
"shall not be disclosed or released for any purpose." No third-party
collaborators are permitted on the data. This package therefore cannot include
the registry, and neither may you redistribute it if you obtain it.

**How to request it.** Access is not open; it is granted case by case by the data
owner under a formal agreement. A researcher seeking equivalent data would:

1. Contact the **Alabama DHR Child Care Services Division** (the CCDF Lead Agency
   program office) to ask about administrative data access for research, and
   contact the corresponding author, **JoonHo Lee** (jlee296@ua.edu), who can
   describe the arrangement. *(This guide does not publish DHR staff contact
   details; the author can route you to the current data steward.)*
2. Execute a **data use / data transfer agreement** with DHR naming an
   institutional principal investigator as the recipient scientist, mirroring the
   agreement above (single project, no redistribution, secure transfer).
3. Obtain **human-subjects (IRB) approval** at your institution before receiving
   any records; the University of Alabama IRB governed this study.
4. Receive the data by **secure transfer** (the study used institutional Box).

DHR is the source of the data; its provision does not imply endorsement of any
analysis or conclusion.

**Note on licensing data more broadly.** Some states publish licensed-provider
lists (name, address, capacity) as open records. If you are replicating the
*method* in another state, a public licensing export plus a geocoder (Section 3)
may be enough to build a comparable supply layer without a restricted agreement.
In Alabama, the DHR administrative file used here is not an open dataset.

---

## 3. The restricted Melissa geocoding

**What it is.** Provider street addresses were geocoded to rooftop latitude /
longitude by **Melissa** (melissa.com), a commercial data vendor, so that each
provider could be placed on the road network for OSRM travel-time routing (about
97% matched automatically; the remainder were placed manually). In the pipeline
these coordinates arrive as `programs_sf` (2,164 provider points) and drive every
distance and catchment calculation. **The provider coordinates are the Melissa
product**, which is why even the "privacy-minimized" derived objects (which keep
geometry but drop names) and the interactive maps are not shipped.

**Why it is restricted.** The Melissa data were obtained under a **commercial,
single-use license**. The delivered list "is for one-time rental use only" and
"may not be used for building or integrating into any other databases." That
term forbids redistributing the coordinates or publishing them as a derived map
layer, so they are excluded from this package entirely.

**How to obtain equivalent coordinates.** You have two paths:

- **Purchase geocoding from Melissa** (melissa.com) under your own commercial
  license and geocode your provider address list. This reproduces the study's
  precision most closely. Redistribution remains governed by Melissa's terms, not
  by this package's license.
- **Substitute a free geocoder.** The US Census Geocoder
  (<https://geocoding.geo.census.gov>) or a Nominatim/OpenStreetMap geocoder will
  place most provider addresses at no cost. Expect a **lower match rate and
  coarser precision** than a commercial rooftop geocoder — the authors moved to
  Melissa precisely because an open-geocoder pass left roughly 15% of addresses
  unmatched or low-confidence. Document your geocoder and match rate; access
  scores near a catchment boundary can shift with coordinate precision.

Either way, feed the resulting provider points into the pipeline as the
`programs_sf` layer described in
[`restricted-data/README.md`](../restricted-data/README.md).

---

## 4. The public data (ACS, TIGER, OSM)

Everything below is public and re-fetchable. The pipeline reads frozen local
copies for exact reproducibility, but each is re-derivable from its source. Exact
versions, URLs, and checksums are in
[`provenance/source_manifest.csv`](../provenance/source_manifest.csv) and
[`provenance/routing_metadata.csv`](../provenance/routing_metadata.csv).

| Input | Source | Used for |
|---|---|---|
| **ACS 2019–2023 5-year estimates** (table `B01001` under-5 counts + 12 socioeconomic covariates, with margins of error) | US Census Bureau API, `https://api.census.gov/data/2023/acs/acs5` (via `tidycensus`) | Demand (294,417 children under 5) and covariates |
| **2020 Census tracts** (cartographic, `cb_2020_01_tract_500k`) | `https://www2.census.gov/geo/tiger/GENZ2020/` | The 1,436-tract spatial universe |
| **2020 Census urban areas** (`UAC20`) | `https://www2.census.gov/geo/tiger/TIGER2020/UAC20/` | The ≥50%-overlap urban/rural definition |
| **2020 Census tract mean centers of population** (`CenPop2020_Mean_TR01`) | `https://www2.census.gov/geo/docs/reference/cenpop2020/tract/` | Routing origins |
| **OpenStreetMap Alabama extract** (`alabama-260701.osm.pbf`, OSM data 2026-07-01) | Geofabrik, `https://download.geofabrik.de/north-america/us/` | The road network, routed with **OSRM v26.7.3** (MLD) |

**Census API key.** Steps 1.2–1.3 authenticate to the Census API. Set your own
key (free, from <https://api.census.gov/data/key_signup.html>) either as the
`CENSUS_API_KEY` environment variable (which `tidycensus` reads) or in a local
file pointed to by `P01_CENSUS_KEY_PATH`. The key is never written to any output
and must never be committed.

**OSRM.** The road-network routing runs against a local OSRM server built from
the pinned PBF with the car profile in `provenance/` (see `scripts/01-4_setup_osrm.sh`
and `provenance/routing_metadata.csv` for the exact backend version, algorithm,
and hashes).

---

## 5. What is, and is not, shipped

**Shipped in this package (committed to git):**

- All analysis **code** — `R/` (helper functions) and `scripts/` (the 28-step
  numbered pipeline), richly annotated.
- All **results** — `outputs/key_numbers.csv` (the frozen headline registry),
  publication tables `T1`–`T6`, figures `F1`–`F8`, and aggregate result tables.
  Every one is a tract-level or coarser aggregate with no provider coordinates.
- **Documentation and integrity tooling** — the `guide/` book, `manifest/`
  (SHA-256 ledger + `verify_outputs.R`), `verification/` (the reproduction map),
  and scrubbed `provenance/`.

**Never shipped, and never to be committed:**

- The **DHR provider registry** (`programs_all`) and any file derived from it that
  retains provider-level detail (Section 2).
- The **Melissa-geocoded provider coordinates** (`programs_sf`), the isochrone
  layers, the origin–destination travel-time matrix, and the interactive leaflet
  maps — all of which reveal provider locations (Section 3).
- Any **analytic data object** (`.rds` / `.parquet`) or the **Census API key**.
- Any file that would place a provider at sub-tract resolution.

Redistribution of the restricted inputs is governed by the DHR agreement and the
Melissa license, not by this package's MIT code license.

**A forthcoming derived deposit.** The paper commits to depositing a
**de-identified, tract-level derived dataset** (accessibility scores,
classifications, and stability categories by census tract) sufficient to
reproduce the downstream results, once DHR has reviewed it. That review has not
yet occurred, so the deposit is not included here. When it is posted, its DOI
will be added to this file and to `README.md`, enabling a middle
"reproduce-downstream-only" path that needs neither the DHR registry nor the
Melissa coordinates.
<!-- TODO(author): add the derived-data deposit DOI (Zenodo/OSF/ICPSR) after DHR review. -->

---

## 6. Reproducing, once you have the data

With the restricted and public inputs obtained and placed under `restricted-data/`
per [`restricted-data/README.md`](../restricted-data/README.md):

```r
# From the repository root, in a clean R session:
source("00_setup.R")                 # checks R version, installs/loads packages, sets paths

# Then run the numbered pipeline in scripts/ in the order given by
# _run_order.md, e.g.:
source("scripts/00-2_audit_sources.R")   # inventory + provenance
source("scripts/01-1_prepare_supply.R")  # provider supply layer (drops all PII)
# ... 01-2 through 07-2, in order ...
```

Each script declares its inputs, writes canonical objects under `data/analytic/`,
and enforces heavy validation gates; stop and resolve any gate failure before
continuing. `outputs/key_numbers.csv` is the single source of truth — the final
Phase-7 scripts rebuild it deterministically and check it byte-for-byte. When the
pipeline completes, `Rscript manifest/verify_outputs.R` should reproduce the
shipped result hashes. The [guide](../guide/) walks through every phase.

---

## 7. Questions

Questions about **this package or its reproduction** go to JoonHo Lee
(jlee296@ua.edu). Questions about **obtaining the DHR administrative data** should
go through the authors to the Alabama DHR Child Care Services Division under an
appropriate data use agreement. Questions about **Melissa data** go to the vendor
(melissa.com). Redistribution of any restricted input is governed by the terms of
its provider, not by this package's license.
