# Replication package: Mapping Child Care Deserts in Alabama

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![R >= 4.3](https://img.shields.io/badge/R-%3E%3D%204.3-1f65b7.svg)](https://www.r-project.org/)

This repository is the replication package for

> **Mapping Child Care Deserts in Alabama: A Methodological Comparison.**
> JoonHo Lee (2026).
> arXiv preprint [identifier forthcoming].
> <!-- TODO(author): replace with the arXiv identifier / DOI once posted. -->

It contains the fully annotated analysis code, the shipped results (every
published figure and table plus the frozen registry of headline numbers), a
step-by-step guide to the methods, and an integrity layer that lets any reader
confirm the results are exactly what the paper reports. A rendered walkthrough is
the [replication guide](https://joonho112.github.io/AL-childcare-deserts-replication/)
(source in `guide/`, built with `quarto render guide`).

**A note on data.** This study analyzes **confidential** administrative records
(Alabama DHR licensed-provider data) and **commercial, single-use** geocoding
(Melissa). Neither may be redistributed, so **this package ships code and
results, not data.** You can read every line of the analysis and verify every
result without any data; re-running the pipeline end to end requires obtaining
the restricted inputs yourself (see [Data availability](#data-availability)).

---

## Overview

"Child care deserts" are usually reported from a single accessibility measure and
a single threshold, then treated as fact. This paper asks how much of that desert
geography is an artifact of the **measurement choice**. Holding supply, demand,
travel, and threshold fixed, it computes three standard measures of potential
spatial access to licensed child care across Alabama's census tracts and compares
the desert maps they produce:

- **PPR** — the provider-to-population ratio: licensed day slots located *inside*
  a tract, per child under 5. A "container" measure.
- **2SFCA** — the two-step floating catchment area (Luo & Wang 2003): capacity
  reachable within a 15-minute drive, with competition, no distance decay.
- **E2SFCA** — the enhanced 2SFCA (Luo & Qi 2009): the same, with stepped
  distance decay (weights 1.00 / 0.68 / 0.22 over 0–5 / 5–10 / 10–15 minutes).
  This is the **primary** measure.

A tract is a "desert" when access is below **0.33 slots per child**. Travel times
come from routing the road network (OpenStreetMap via OSRM); demand and covariates
come from the ACS.

**What the paper finds.** Across the **1,409** reporting-eligible tracts (of 1,436;
**294,417** children under 5; **2,164** providers, **117,062** licensed day slots),
the three measures classify **875 (62.1%)**, **647 (45.9%)**, and **690 (49.0%)**
tracts as deserts — the same state, the same threshold, over 50,000 children moved
in or out of "underserved" by the measure choice alone. The measures agree far
less than their shared label implies (three-method Fleiss κ = **0.556**; PPR vs
E2SFCA Pearson r = **0.13**). Under the primary measure the rural desert rate is
**72.2%** versus **17.0%** urban. Partitioning tracts by how robust their
designation is — **519** always deserts, **370** threshold-sensitive, **520**
never — is offered as the policy-useful display, because *which* places are
deserts is far more stable than *how many*.

## What is reproduced

Everything the paper reports, from the shipped results:

- **`outputs/key_numbers.csv`** — the frozen registry of **109** headline values,
  the single source of truth every number in the paper is drawn from.
- **`outputs/tables/T1`–`T6`** (`.tex` + `.html`) — the publication tables.
- **`outputs/figures/F1`–`F8`** (`.pdf` + `.png`) — the pipeline's analytic figures,
  and **`outputs/figures/paper/`** — the paper's final display figures (fig 1–6
  plus the supplement figures), rendered by `figures-src/build_figures.R`.
- The full 28-step analysis pipeline (`scripts/` + `R/`) that produces them from
  the source data, richly annotated so you can follow every methodological choice.

## Reproduction tracks

| | Track A — read & verify | Track B — full reproduction |
|---|---|---|
| **Starts from** | this repository (nothing else) | the restricted DHR + Melissa inputs and the public sources |
| **You can** | read the annotated code, follow the guide, and verify every shipped result against the SHA-256 ledger | regenerate every analytic object, table, and figure from scratch |
| **Requires** | R and a tiny reporting stack | R + the spatial stack, an executed DHR data agreement, Melissa (or a substitute geocoder), and the public ACS/TIGER/OSM data |
| **Data** | none | restricted (see below) |

Track A is the default and needs no data. Track B is for readers who obtain the
inputs and want to rebuild the analysis.

## Quick start (Track A)

From the repository root, or after opening
`AL-childcare-deserts-replication.Rproj` in RStudio:

```r
source("00_setup.R")               # checks R, loads a small reporting stack, sets paths
```

```sh
Rscript manifest/verify_outputs.R  # recompute + check every shipped result's SHA-256
```

`verify_outputs.R` should report `83 OK, 0 FAIL`. Then read the
[guide](https://joonho112.github.io/AL-childcare-deserts-replication/) (or
render it locally with `quarto render guide`) for a chapter-by-chapter walkthrough
of the methods and the code.

## Requirements

- **R ≥ 4.3** (the study used 4.6.0). `00_setup.R` enforces the floor and installs
  only what the selected track needs.
- **Track A: a small CRAN stack** (`here`, `readr`, `digest`) — no spatial
  packages, no data.
- **Track B: the spatial-analysis stack** — `sf`, `spdep`, `spatialreg`, `mgcv`,
  `accessibility` (pinned to **1.5.0**, the floating-catchment engine),
  `tidycensus`, `osrm`, and the tidyverse/reporting packages. `00_setup.R`
  installs them and warns if `accessibility` is not 1.5.0. Track B also needs a
  local **OSRM v26.7.3** server (see `scripts/01-4_setup_osrm.sh`).

```r
Sys.setenv(P01_TRACK = "B"); source("00_setup.R")   # opt into the full stack
```

## Repository structure

```
AL-childcare-deserts-replication/
├── README.md                 # this file
├── LICENSE                   # MIT (code); data governed separately
├── CITATION.cff              # paper + software metadata
├── 00_setup.R                # track-aware entry point (packages, paths, seed)
├── _run_order.md             # canonical run order for the 28-step pipeline
├── sessioninfo.txt           # the frozen R 4.6.0 environment
├── R/                        # 20 annotated helper modules (fct_*.R)
├── scripts/                  # the 28-step numbered pipeline
├── figures-src/              # build_figures.R — renders the paper's display figures
├── restricted-data/          # EMPTY; README = the data contract (git-ignored otherwise)
├── data/
│   └── DATA_ACCESS.md        # how to obtain the restricted + public inputs
├── outputs/                  # the shipped results (no data)
│   ├── key_numbers.csv       # frozen 109-value headline registry (+ .sha256)
│   ├── tables/               # T1–T6 (tex+html) + aggregate result tables
│   └── figures/              # F1–F8 (analytic) + paper/ (the paper's fig 1–6) + diagnostics
├── manifest/                 # SHA-256 ledger + verify_outputs.R
├── verification/             # reproduction map + reader-facing expected values
├── provenance/               # scrubbed source inventory + routing metadata
└── guide/                    # Quarto book → GitHub Pages
```

## Data availability

The analysis depends on two **restricted** inputs that this package cannot ship,
and several **public** inputs that it can point you to. Full detail, including the
object/column contract and how a legitimate researcher obtains each one, is in
[`data/DATA_ACCESS.md`](data/DATA_ACCESS.md).

- **Restricted — Alabama DHR licensed-provider registry** (the supply side).
  Confidential administrative data shared under a Federal Demonstration
  Partnership data use agreement and protected by Alabama law (Ala. Code
  § 38-2-6); it may not be redistributed. Access requires a data use agreement
  with DHR and institutional IRB approval. Direct identifiers are dropped at the
  first pipeline step and never appear in any output.
- **Restricted — Melissa geocoding** (provider coordinates). A commercial,
  single-use product ("may not be used for building or integrating into any other
  databases"); the provider coordinates — and therefore the interactive maps,
  the travel-time matrix, and the provider point layer — are **not** shipped.
  Reproduce them by purchasing geocoding from Melissa or by substituting a free
  geocoder (Census/Nominatim) at a lower match rate.
- **Public — ACS, TIGER, OpenStreetMap.** The 2019–2023 ACS 5-year estimates
  (via the Census API), 2020 Census tract and urban-area geography, 2020 tract
  population centers, and the Geofabrik Alabama OSM extract are all re-fetchable.
  Exact versions, URLs, and checksums are in `provenance/`.

A **de-identified, tract-level derived dataset** (accessibility scores,
classifications, and stability categories by tract) sufficient to reproduce the
downstream results will be deposited once DHR has reviewed it; its DOI will be
added here when posted.

## Reproducibility

- **Nothing is hard-typed.** Every number in the paper and this repository traces
  to `outputs/key_numbers.csv`. `Rscript manifest/verify_outputs.R` checks every
  shipped result against the SHA-256 ledger in `manifest/pipeline_manifest.csv`
  and exits non-zero on any mismatch.
- **Seeds are fixed.** The default preparation seed is `20260715`; bootstrap,
  permutation, spatial-model, and GAM procedures use separately documented seeds
  recorded in the producing scripts.
- **Projections are explicit.** Distance and area use EPSG:26930; urban overlap
  uses EPSG:5070; web maps use EPSG:4326.
- **The engine is pinned.** E2SFCA uses `accessibility` 1.5.0, with a documented
  one-ULP breakpoint shift so exact 5/10/15-minute travel times fall in the
  intended right-closed decay bands; the code cross-checks the package result
  against an independent hand formula.
- **The honest caveat.** Track A verifies the shipped results exactly. A full
  Track-B rerun reproduces them given the same restricted inputs and the pinned
  environment; travel times additionally depend on the exact OSRM v26.7.3 build
  and OSM extract recorded in `provenance/routing_metadata.csv`.
- `sessioninfo.txt` records the full R 4.6.0 environment used for the study.

## Citation

If you use this replication package, please cite the paper:

```bibtex
@article{lee2026deserts,
  author  = {Lee, JoonHo},
  title   = {Mapping Child Care Deserts in {Alabama}: A Methodological Comparison},
  year    = {2026},
  journal = {arXiv preprint},
  note    = {arXiv preprint [identifier forthcoming]}
}
% TODO(author): add the arXiv identifier and DOI once the preprint is posted.
```

Machine-readable metadata is in [`CITATION.cff`](CITATION.cff).

## Authors

- **JoonHo Lee**, The University of Alabama — corresponding author and package
  maintainer ([jlee296@ua.edu](mailto:jlee296@ua.edu), ORCID
  [0009-0006-4019-8703](https://orcid.org/0009-0006-4019-8703)).

We thank the Alabama Department of Human Resources for providing the
administrative child care licensing records used in this study. DHR's provision
of data does not imply endorsement of the analyses or conclusions, which are the
author's sole responsibility. This project was supported by cooperative agreement
90YE0348 from the Office of Planning, Research, and Evaluation (OPRE),
Administration for Children and Families, U.S. Department of Health and Human
Services.

## License

The **code** is released under the MIT License (© 2026 JoonHo Lee). It does
**not** grant rights to the underlying data, which are governed
by the DHR data use agreement and the Melissa license. See [`LICENSE`](LICENSE)
and [`data/DATA_ACCESS.md`](data/DATA_ACCESS.md).
