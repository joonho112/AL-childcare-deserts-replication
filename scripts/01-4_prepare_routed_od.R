#!/usr/bin/env Rscript

# P01 Step 1.4 — Population-weighted tract centroids and continuous routed OD.
#
# WHAT: Sets 2020 Census population-weighted tract centers as origins and the
#       provider points as destinations, routes the tract x provider pairs
#       through the local OSRM server, and persists the continuous drive-time
#       origin-destination matrix (~1.43M rows within a 165-km prefilter).
# WHY:  Continuous routed drive time is the impedance behind 2SFCA and E2SFCA.
#       Using ROUTED minutes from population-weighted centers -- not geometric
#       centroids or the legacy isochrone bands -- is the methodological
#       backbone that makes the three measures comparable on one infrastructure.
# INPUTS / OUTPUTS: local OSRM (car.lua, v26.7.3) + CenPop2020 tract centers +
#       canonical demand/supply -> data/analytic/01_od_matrix.rds (canonical) and
#       01_isochrones.rds (context/map only) + routing metadata and QA tables.
# KEY:  Null durations stay EXPLICIT "unreachable" -- no fallback speed is ever
#       substituted, because a fabricated speed would invent access that the road
#       network does not support. The 165-km prefilter is PROVEN conservative:
#       every pair outside 165 km is still routed for QA and none is <=90 min
#       (165 km = 90 min x 110 km/h), so no needed pair is dropped. A per-chunk
#       routing cache is fingerprinted on all inputs, so a stale cache aborts
#       rather than mixing runs. Snap distances and a snap-adjusted geodesic
#       bound separate expected OSRM road-snapping from indexing/unit errors, and
#       the Alabama-only-extract boundary limitation is documented, not masked.
#
# Before running, start the fixed local OSRM MLD graph on port 5001:
#   bash scripts/01-4_setup_osrm.sh
# Then, from the codebase-P01 root:
#   Rscript scripts/01-4_prepare_routed_od.R
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

options(stringsAsFactors = FALSE, timeout = 300)

required_packages <- c(
  "curl", "data.table", "digest", "dplyr", "jsonlite", "readr", "sf",
  "tibble"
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

if (!file.exists(file.path("R", "fct_io.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))

set.seed(20260715)

EXPECTED_TRACTS <- 1436L
EXPECTED_PROVIDERS <- 2164L
# Prefilter geometry, chosen so no analysis-relevant pair is ever dropped:
# the largest catchment tested anywhere is 60 min; QA preserves out to 90 min;
# at a generous 110 km/h ceiling, 90 min covers 165 km. Persisting every pair
# within 165 km therefore guarantees coverage of the full 90-minute envelope.
PREFILTER_KM <- 165
CATCHMENT_MAX_MINUTES <- 60
MAX_REQUIRED_MINUTES <- 90
MAX_SPEED_BOUND_KMH <- 110
OSRM_BASE_URL <- Sys.getenv(
  "P01_OSRM_URL",
  unset = "http://127.0.0.1:5001"
)
OSRM_SERVER_THREADS <- as.integer(Sys.getenv(
  "P01_OSRM_THREADS",
  unset = "12"
))
OSRM_PROFILE_NAME <- "car.lua"
OSRM_PROFILE_PATH <- Sys.getenv(
  "P01_OSRM_PROFILE",
  unset = "/opt/homebrew/opt/osrm-backend/share/osrm/profiles/car.lua"
)
OSRM_VERSION_EXPECTED <- "v26.7.3"
OSRM_PROFILE_SHA256 <-
  "48bbb716c2b68ce6803a11a4151fcac050c6ea8240295e7dde111f15f8bd3984"
PBF_MD5 <- "04347a351cbf464e507978720d61a797"
PBF_SHA256 <-
  "7a570fa1db7c5d9ce83cad9c02f9ed1f9093beef0d9738d4d9f5a9c5c6b2477c"
PBF_OSM_TIMESTAMP_UTC <- "2026-07-01T20:22:00Z"
PBF_SOURCE_PAGE <- "https://download.geofabrik.de/north-america/us/alabama.html"
PBF_DIRECT_URL <- paste0(
  "https://download.geofabrik.de/north-america/us/",
  "alabama-260701.osm.pbf"
)

CENPOP_URL <- paste0(
  "https://www2.census.gov/geo/docs/reference/cenpop2020/tract/",
  "CenPop2020_Mean_TR01.txt"
)
CENPOP_PAGE <- paste0(
  "https://www.census.gov/geographies/reference-files/2020/geo/",
  "2020-centers-population.html"
)
CENPOP_SHA256 <-
  "fbd40485769237cfa65343bda3b667eca39692b9f31252ba1b79ccb540561e2c"
CENPOP_MD5 <- "19c82ddf4dccdeabd9aa9c5a33d64a34"
CENPOP_LAST_MODIFIED_UTC <- "2021-11-16T14:38:39Z"

PBF_PATH <- p01_path(
  "data", "interim", "osrm", "alabama-260701.osm.pbf"
)
CENPOP_TXT_PATH <- p01_path(
  "data", "interim", "01_population_weighted_centroids_census2020_al.txt"
)
CENPOP_RDS_PATH <- p01_path(
  "data", "interim", "01_population_weighted_centroids.rds"
)
ROUTING_CACHE_DIR <- p01_path(
  "data", "interim", "01_population_weighted_centroids_routing_chunks"
)
OD_PATH <- p01_path("data", "analytic", "01_od_matrix.rds")
ISOCHRONE_PATH <- p01_path("data", "analytic", "01_isochrones.rds")
METADATA_CSV_PATH <- p01_path("provenance", "01_routing_metadata.csv")
METADATA_RDS_PATH <- p01_path("provenance", "01_routing_metadata.rds")
PROFILE_FROZEN_PATH <- p01_path(
  "provenance", "01_routing_metadata_car.lua"
)
GRAPH_BUILD_MANIFEST_PATH <- p01_path(
  "provenance", "01_routing_graph_build_manifest.csv"
)
GRAPH_ARTIFACT_MANIFEST_PATH <- p01_path(
  "provenance", "01_routing_graph_artifacts.csv"
)
GRAPH_BUILD_MANIFEST_SHA256 <-
  "d2292aa5e9a102146a3791d22e8dcaf168648157652807ccefc1edfc205dbd6f"
GRAPH_ARTIFACT_MANIFEST_SHA256 <-
  "05eb5e09630ce96fe4fea41ace38f0521dee7f80ec080c907a4f15da3c12e871"
QA_SUMMARY_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_summary.csv"
)
QA_THRESHOLD_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_by_threshold.csv"
)
QA_DISTRIBUTION_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_minutes_distribution.csv"
)
QA_PREFILTER_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_prefilter.csv"
)
QA_COMPARISON_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_legacy_comparison.csv"
)
QA_DISTANCE_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_distance_time.csv"
)
QA_BOUNDARY_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_boundary_unreachable.csv"
)
QA_SNAP_OUTLIER_PATH <- p01_path(
  "outputs", "tables", "01_routing_qa_snap_outliers.csv"
)

dir.create(ROUTING_CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

sha256_file <- function(path) {
  digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
}

md5_file <- function(path) {
  unname(tools::md5sum(path))
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

atomic_save_rds <- function(object, path, compress = TRUE) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path), add = TRUE)
  saveRDS(object, temporary_path, compress = compress, version = 3)
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

# Refuse any routing input whose bytes are not the exact frozen version. This is
# what makes the OD matrix reproducible: a changed PBF or centroid file aborts
# here instead of producing subtly different travel times downstream.
assert_file_hash <- function(path, expected_md5, expected_sha256, label) {
  if (!file.exists(path)) {
    stop(label, " is missing: ", path, call. = FALSE)
  }
  if (!identical(md5_file(path), expected_md5) ||
      !identical(sha256_file(path), expected_sha256)) {
    stop(label, " hash mismatch; refusing a non-frozen input.", call. = FALSE)
  }
  invisible(TRUE)
}

if (!file.exists(CENPOP_TXT_PATH)) {
  temporary_download <- paste0(CENPOP_TXT_PATH, ".download")
  on.exit(unlink(temporary_download), add = TRUE)
  utils::download.file(CENPOP_URL, temporary_download, mode = "wb", quiet = TRUE)
  if (!file.rename(temporary_download, CENPOP_TXT_PATH)) {
    stop("Could not freeze the Census center-of-population file.", call. = FALSE)
  }
}
assert_file_hash(CENPOP_TXT_PATH, CENPOP_MD5, CENPOP_SHA256, "Census file")
assert_file_hash(PBF_PATH, PBF_MD5, PBF_SHA256, "OSM PBF")

if (!file.exists(OSRM_PROFILE_PATH)) {
  stop("OSRM car profile is missing: ", OSRM_PROFILE_PATH, call. = FALSE)
}
if (!identical(sha256_file(OSRM_PROFILE_PATH), OSRM_PROFILE_SHA256)) {
  stop("OSRM car profile hash differs from the graph-build profile.", call. = FALSE)
}
if (!file.exists(PROFILE_FROZEN_PATH) ||
    !identical(sha256_file(PROFILE_FROZEN_PATH), OSRM_PROFILE_SHA256)) {
  if (!file.copy(OSRM_PROFILE_PATH, PROFILE_FROZEN_PATH, overwrite = TRUE)) {
    stop("Could not freeze the exact OSRM car profile.", call. = FALSE)
  }
}

if (!file.exists(GRAPH_BUILD_MANIFEST_PATH) ||
    sha256_file(GRAPH_BUILD_MANIFEST_PATH) != GRAPH_BUILD_MANIFEST_SHA256 ||
    !file.exists(GRAPH_ARTIFACT_MANIFEST_PATH) ||
    sha256_file(GRAPH_ARTIFACT_MANIFEST_PATH) !=
      GRAPH_ARTIFACT_MANIFEST_SHA256) {
  stop("OSRM graph build provenance manifest is missing or changed.",
       call. = FALSE)
}
graph_build_manifest <- readr::read_csv(
  GRAPH_BUILD_MANIFEST_PATH,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
graph_build_values <- stats::setNames(
  graph_build_manifest$value,
  graph_build_manifest$field
)
if (graph_build_values[["pbf_sha256"]] != PBF_SHA256 ||
    graph_build_values[["profile_sha256"]] != OSRM_PROFILE_SHA256 ||
    graph_build_values[["osrm_backend_version"]] != OSRM_VERSION_EXPECTED ||
    graph_build_values[["algorithm"]] != "MLD") {
  stop("OSRM graph build manifest does not match fixed routing inputs.",
       call. = FALSE)
}
graph_artifacts <- readr::read_csv(
  GRAPH_ARTIFACT_MANIFEST_PATH,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
if (!identical(names(graph_artifacts), c("relative_path", "sha256")) ||
    nrow(graph_artifacts) != 26L ||
    any(!file.exists(graph_artifacts$relative_path)) ||
    any(vapply(
      graph_artifacts$relative_path,
      sha256_file,
      character(1)
    ) != graph_artifacts$sha256)) {
  stop(
    "Served OSRM graph artifacts do not match the fixed build manifest.",
    call. = FALSE
  )
}

osrm_version_output <- tryCatch(
  system2("osrm-routed", "--version", stdout = TRUE, stderr = TRUE),
  error = function(e) character()
)
osrm_version <- if (length(osrm_version_output) > 0L) {
  trimws(osrm_version_output[[1L]])
} else {
  ""
}
if (!identical(osrm_version, OSRM_VERSION_EXPECTED)) {
  stop(
    "OSRM backend version mismatch: expected ", OSRM_VERSION_EXPECTED,
    ", observed ", osrm_version,
    call. = FALSE
  )
}

# Confirm the local router is actually up and answering (probe near Birmingham)
# before sending ~1.4M pair requests, so a down server fails immediately with a
# clear message instead of mid-run.
health_url <- paste0(
  OSRM_BASE_URL,
  "/nearest/v1/driving/-86.8025,33.5207?number=1"
)
health <- tryCatch(
  curl::curl_fetch_memory(health_url),
  error = function(e) NULL
)
if (is.null(health) || health$status_code != 200L) {
  stop(
    "Local OSRM is unavailable. Start scripts/01-4_setup_osrm.sh on port 5001.",
    call. = FALSE
  )
}
health_json <- jsonlite::fromJSON(rawToChar(health$content), simplifyVector = TRUE)
if (!identical(health_json$code, "Ok")) {
  stop("Local OSRM health response was not Ok.", call. = FALSE)
}

demand <- readRDS(p01_path("data", "analytic", "01_demand_tracts.rds"))
supply <- readRDS(p01_path("data", "analytic", "01_supply_providers.rds"))
if (!inherits(demand, "sf") || !inherits(supply, "sf")) {
  stop("Canonical demand and supply inputs must both be sf objects.", call. = FALSE)
}
if (nrow(demand) != EXPECTED_TRACTS ||
    dplyr::n_distinct(demand$GEOID) != EXPECTED_TRACTS ||
    nrow(supply) != EXPECTED_PROVIDERS ||
    dplyr::n_distinct(supply$facility_id) != EXPECTED_PROVIDERS) {
  stop("Canonical 1,436-tract / 2,164-provider universe is not intact.", call. = FALSE)
}
if (any(sf::st_is_empty(supply)) || any(!sf::st_is_valid(supply))) {
  stop("Provider point geometry contains an empty or invalid record.", call. = FALSE)
}

cenpop_raw <- readr::read_csv(
  CENPOP_TXT_PATH,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  progress = FALSE
)
required_cenpop_columns <- c(
  "STATEFP", "COUNTYFP", "TRACTCE", "POPULATION", "LATITUDE", "LONGITUDE"
)
if (!identical(names(cenpop_raw), required_cenpop_columns)) {
  stop("Official Census center-of-population schema changed.", call. = FALSE)
}
cenpop_raw <- cenpop_raw |>
  dplyr::transmute(
    GEOID = paste0(.data$STATEFP, .data$COUNTYFP, .data$TRACTCE),
    population_2020 = as.numeric(.data$POPULATION),
    latitude = as.numeric(.data$LATITUDE),
    longitude = as.numeric(.data$LONGITUDE)
  )
if (nrow(cenpop_raw) != 1437L ||
    dplyr::n_distinct(cenpop_raw$GEOID) != 1437L ||
    anyNA(cenpop_raw)) {
  stop("Official Census Alabama tract-center file failed integrity checks.", call. = FALSE)
}

cenpop_only <- dplyr::anti_join(
  cenpop_raw,
  sf::st_drop_geometry(demand)["GEOID"],
  by = "GEOID"
)
if (nrow(cenpop_only) != 1L ||
    cenpop_only$GEOID[[1L]] != "01003990000" ||
    cenpop_only$population_2020[[1L]] != 0) {
  stop(
    "Center-of-population/TIGER reconciliation did not isolate the expected ",
    "zero-population ACS-only tract.",
    call. = FALSE
  )
}

# Align the official population centers to the canonical tract order, one center
# per tract. Origins are population-WEIGHTED centers (not geometric centroids)
# so travel time reflects where children actually live within a tract.
cenpop_matched <- cenpop_raw[match(demand$GEOID, cenpop_raw$GEOID), ]
if (anyNA(cenpop_matched) || !identical(cenpop_matched$GEOID, demand$GEOID)) {
  stop("Every canonical tract must match exactly one Census population center.", call. = FALSE)
}

population_centers <- sf::st_as_sf(
  cenpop_matched,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)
atomic_save_rds(population_centers, CENPOP_RDS_PATH)

supply_wgs84 <- sf::st_transform(supply, 4326)
origin_xy <- sf::st_coordinates(population_centers)
provider_xy <- sf::st_coordinates(supply_wgs84)
origin_ids <- as.character(population_centers$GEOID)
provider_ids <- as.character(supply_wgs84$facility_id)

sf::sf_use_s2(TRUE)
distance_started <- proc.time()[[3L]]
euclid_m <- sf::st_distance(population_centers, supply_wgs84)
euclid_m <- matrix(
  as.numeric(euclid_m),
  nrow = length(origin_ids),
  ncol = length(provider_ids)
)
distance_seconds <- proc.time()[[3L]] - distance_started

prefilter_mask <- euclid_m <= PREFILTER_KM * 1000
qa_outer_mask <- !prefilter_mask
# Route the complete state pair universe once. This makes the prefilter-loss QA
# exhaustive; only the <=165-km superset is persisted in the canonical OD file.
route_qa_mask <- matrix(TRUE, nrow = nrow(euclid_m), ncol = ncol(euclid_m))
n_prefilter_pairs <- sum(prefilter_mask)
n_outer_pairs <- sum(qa_outer_mask)
n_all_pairs <- length(euclid_m)
max_euclid_km <- max(euclid_m) / 1000

# One fingerprint over every input that could change a travel time: origin and
# provider IDs/coordinates, the prefilter, and all router hashes/version. It is
# stored in each cache chunk; if any of these change, the cached chunk no longer
# matches and the run refuses to reuse it (see the stale-cache guard below).
routing_fingerprint <- digest::digest(
  list(
    origin_ids = origin_ids,
    origin_xy = round(origin_xy, 7),
    provider_ids = provider_ids,
    provider_xy = round(provider_xy, 7),
    prefilter_km = PREFILTER_KM,
    qa_scope = "all 1,436 x 2,164 state pairs",
    pbf_sha256 = PBF_SHA256,
    profile_sha256 = OSRM_PROFILE_SHA256,
    graph_build_manifest_sha256 = GRAPH_BUILD_MANIFEST_SHA256,
    graph_artifact_manifest_sha256 = GRAPH_ARTIFACT_MANIFEST_SHA256,
    osrm_version = OSRM_VERSION_EXPECTED
  ),
  algo = "sha256",
  serialize = TRUE
)

route_table <- function(origin_index, provider_index, max_attempts = 4L) {
  coordinates <- rbind(origin_xy[origin_index, , drop = FALSE],
                       provider_xy[provider_index, , drop = FALSE])
  coordinate_text <- apply(
    coordinates,
    1L,
    function(z) sprintf("%.7f,%.7f", z[[1L]], z[[2L]])
  )
  n_origins <- length(origin_index)
  n_providers <- length(provider_index)
  source_indexes <- seq_len(n_origins) - 1L
  destination_indexes <- n_origins + seq_len(n_providers) - 1L
  request_url <- paste0(
    OSRM_BASE_URL, "/table/v1/driving/",
    paste(coordinate_text, collapse = ";"),
    "?sources=", paste(source_indexes, collapse = ";"),
    "&destinations=", paste(destination_indexes, collapse = ";"),
    "&annotations=duration,distance"
  )

  last_error <- "unknown routing error"
  for (attempt in seq_len(max_attempts)) {
    response <- tryCatch(
      curl::curl_fetch_memory(request_url),
      error = function(e) e
    )
    if (!inherits(response, "error") && response$status_code == 200L) {
      parsed <- tryCatch(
        jsonlite::fromJSON(
          rawToChar(response$content),
          simplifyVector = TRUE,
          simplifyMatrix = TRUE
        ),
        error = function(e) e
      )
      if (!inherits(parsed, "error") && identical(parsed$code, "Ok")) {
        durations <- as.matrix(parsed$durations)
        distances <- as.matrix(parsed$distances)
        if (identical(dim(durations), c(n_origins, n_providers)) &&
            identical(dim(distances), c(n_origins, n_providers))) {
          return(list(
            fingerprint = routing_fingerprint,
            origin_index = origin_index,
            provider_index = provider_index,
            durations_s = durations,
            route_distances_m = distances,
            source_snap_m = as.numeric(parsed$sources$distance),
            destination_snap_m = as.numeric(parsed$destinations$distance),
            attempts = attempt
          ))
        }
        last_error <- "OSRM returned matrices with unexpected dimensions"
      } else {
        last_error <- if (inherits(parsed, "error")) {
          "OSRM JSON parse failure"
        } else {
          paste0("OSRM response code ", parsed$code %||% "missing")
        }
      }
    } else {
      last_error <- if (inherits(response, "error")) {
        conditionMessage(response)
      } else {
        paste0("HTTP ", response$status_code)
      }
    }
    Sys.sleep(0.25 * attempt)
  }
  stop("OSRM table failed after retries: ", last_error, call. = FALSE)
}

origin_blocks <- split(
  seq_along(origin_ids),
  ceiling(seq_along(origin_ids) / 50L)
)
route_rows <- vector("list", 0L)
origin_snap_rows <- vector("list", 0L)
provider_snap_rows <- vector("list", 0L)
cache_hits <- 0L
cache_misses <- 0L
retry_count <- 0L
request_count <- 0L
routing_started <- proc.time()[[3L]]

for (origin_block_number in seq_along(origin_blocks)) {
  origin_index <- origin_blocks[[origin_block_number]]
  provider_index_all <- which(colSums(
    route_qa_mask[origin_index, , drop = FALSE]
  ) > 0L)
  provider_blocks <- split(
    provider_index_all,
    ceiling(seq_along(provider_index_all) / 50L)
  )

  for (provider_block_number in seq_along(provider_blocks)) {
    provider_index <- provider_blocks[[provider_block_number]]
    request_count <- request_count + 1L
    cache_path <- file.path(
      ROUTING_CACHE_DIR,
      sprintf(
        "chunk_o%03d_p%03d.rds",
        origin_block_number,
        provider_block_number
      )
    )

    # Reuse a cached chunk only if it carries the current fingerprint AND the
    # same origin/provider indices and matrix dimensions. Anything else is
    # treated as stale/corrupt and aborts, so cached routes can never silently
    # belong to a different input configuration.
    cached <- NULL
    if (file.exists(cache_path)) {
      cached <- tryCatch(readRDS(cache_path), error = function(e) NULL)
      cache_valid <- !is.null(cached) &&
        identical(cached$fingerprint, routing_fingerprint) &&
        identical(cached$origin_index, origin_index) &&
        identical(cached$provider_index, provider_index) &&
        identical(dim(cached$durations_s),
                  c(length(origin_index), length(provider_index))) &&
        identical(dim(cached$route_distances_m),
                  c(length(origin_index), length(provider_index)))
      if (!cache_valid) {
        stop(
          "Routing cache is stale or corrupt: ", cache_path,
          ". Remove this Step 1.4 cache directory before changing inputs.",
          call. = FALSE
        )
      }
      cache_hits <- cache_hits + 1L
    } else {
      cached <- route_table(origin_index, provider_index)
      atomic_save_rds(cached, cache_path, compress = TRUE)
      cache_misses <- cache_misses + 1L
      retry_count <- retry_count + cached$attempts - 1L
    }

    local_mask <- route_qa_mask[origin_index, provider_index, drop = FALSE]
    local_positions <- which(local_mask, arr.ind = TRUE)
    if (nrow(local_positions) > 0L) {
      origin_global <- origin_index[local_positions[, "row"]]
      provider_global <- provider_index[local_positions[, "col"]]
      route_rows[[length(route_rows) + 1L]] <- data.table::data.table(
        origin_index = origin_global,
        provider_index = provider_global,
        duration_s = cached$durations_s[local_positions],
        route_distance_m = cached$route_distances_m[local_positions],
        euclid_m = euclid_m[cbind(origin_global, provider_global)]
      )
    }

    origin_snap_rows[[length(origin_snap_rows) + 1L]] <- data.table::data.table(
      origin_index = origin_index,
      snap_m = cached$source_snap_m
    )
    provider_snap_rows[[length(provider_snap_rows) + 1L]] <-
      data.table::data.table(
        provider_index = provider_index,
        snap_m = cached$destination_snap_m
      )
  }

  if (origin_block_number %% 5L == 0L ||
      origin_block_number == length(origin_blocks)) {
    message(
      "Routed origin block ", origin_block_number, "/", length(origin_blocks),
      "; requests=", request_count,
      "; cache hits=", cache_hits,
      "; new requests=", cache_misses
    )
  }
}
routing_seconds <- proc.time()[[3L]] - routing_started

routed_qa <- data.table::rbindlist(route_rows, use.names = TRUE)
data.table::setorder(routed_qa, origin_index, provider_index)
if (nrow(routed_qa) != sum(route_qa_mask) ||
    anyDuplicated(routed_qa, by = c("origin_index", "provider_index"))) {
  stop("Routed QA universe is incomplete or duplicated.", call. = FALSE)
}

routed_qa[, `:=`(
  tract_geoid = origin_ids[origin_index],
  provider_id = provider_ids[provider_index],
  minutes = duration_s / 60,
  route_km = route_distance_m / 1000,
  euclid_km = euclid_m / 1000,
  # A null OSRM result is labeled "unreachable" and kept as NA minutes -- never
  # back-filled with an assumed speed. Downstream measures then treat it as
  # genuinely no-access rather than as a fabricated long trip.
  routing_status = data.table::fifelse(
    is.na(duration_s) | is.na(route_distance_m),
    "unreachable",
    "ok"
  )
)]

od <- routed_qa[euclid_km <= PREFILTER_KM, .(
  tract_geoid,
  provider_id,
  minutes,
  euclid_km,
  route_km,
  routing_status
)]
data.table::setorder(od, tract_geoid, provider_id)

# Integrity gate on the canonical OD before it is trusted: exact prefilter row
# count, a unique tract-provider key, only ok/unreachable statuses, minutes
# present iff ok, no negative times/distances, and nothing beyond 165 km.
if (nrow(od) != n_prefilter_pairs ||
    data.table::uniqueN(od, by = c("tract_geoid", "provider_id")) != nrow(od) ||
    any(!od$routing_status %in% c("ok", "unreachable")) ||
    any((od$routing_status == "ok") !=
          (!is.na(od$minutes) & !is.na(od$route_km))) ||
    any(od$minutes < 0, na.rm = TRUE) ||
    any(od$route_km < 0, na.rm = TRUE) ||
    max(od$euclid_km) > PREFILTER_KM + 1e-9) {
  stop("Canonical routed OD matrix failed integrity checks.", call. = FALSE)
}

# Proof that the 165-km prefilter drops nothing that matters. Every pair BEYOND
# 165 km was still routed above; if even one such pair came in at <=90 minutes,
# the prefilter would be discarding a potentially in-catchment pair and the run
# aborts. Zero such pairs => the persisted <=165-km OD is complete through 90 min.
outer_qa <- routed_qa[euclid_km > PREFILTER_KM]
n_outer_le_60 <- outer_qa[routing_status == "ok" & minutes <= 60, .N]
n_outer_le_90 <- outer_qa[routing_status == "ok" & minutes <= 90, .N]
if (n_outer_le_60 != 0L || n_outer_le_90 != 0L) {
  stop(
    "The exhaustive outside-buffer QA contains a routed pair at or below 90 minutes; ",
    "the prefilter is not conservative.",
    call. = FALSE
  )
}

atomic_save_rds(as.data.frame(od), OD_PATH, compress = TRUE)

# Preserve the independently validated attributed isochrones only as a
# privacy-minimized map/context layer. They are not the analysis impedance.
legacy_isochrones <- read_src(PATH_ISOCHRONES)
isochrones <- legacy_isochrones |>
  dplyr::transmute(
    provider_id = as.character(.data$facility_id),
    isomin = as.numeric(.data$isomin),
    isomax = as.numeric(.data$isomax),
    source_role = "legacy_osrm_map_context_only",
    geometry = .data$geometry
  ) |>
  dplyr::arrange(.data$provider_id, .data$isomax)
if (nrow(isochrones) != EXPECTED_PROVIDERS * 3L ||
    !setequal(isochrones$provider_id, provider_ids) ||
    !setequal(isochrones$isomax, c(5, 10, 15)) ||
    any(sf::st_is_empty(isochrones)) ||
    any(!sf::st_is_valid(isochrones))) {
  stop("Context isochrone layer failed validated reuse checks.", call. = FALSE)
}
atomic_save_rds(isochrones, ISOCHRONE_PATH, compress = TRUE)

origin_snap <- data.table::rbindlist(origin_snap_rows)[
  , .(snap_m = max(snap_m, na.rm = TRUE)), by = origin_index
]
provider_snap <- data.table::rbindlist(provider_snap_rows)[
  , .(snap_m = max(snap_m, na.rm = TRUE)), by = provider_index
]
if (nrow(origin_snap) != EXPECTED_TRACTS ||
    nrow(provider_snap) != EXPECTED_PROVIDERS ||
    any(!is.finite(origin_snap$snap_m)) ||
    any(!is.finite(provider_snap$snap_m))) {
  stop("OSRM snapping QA is incomplete.", call. = FALSE)
}

# OSRM reports network distance between snapped road locations, whereas
# euclid_km is measured between the original Census/provider coordinates. A
# small number of routes can therefore be shorter than the unsnapped geodesic.
# The snap-adjusted triangle bound distinguishes this expected behavior from a
# matrix indexing or unit error.
od_origin_index <- match(od$tract_geoid, origin_ids)
od_provider_index <- match(od$provider_id, provider_ids)
od_origin_snap_m <- origin_snap$snap_m[
  match(od_origin_index, origin_snap$origin_index)
]
od_provider_snap_m <- provider_snap$snap_m[
  match(od_provider_index, provider_snap$provider_index)
]
route_shorter_unsnapped <- od$routing_status == "ok" &
  od$route_km < od$euclid_km
snap_adjusted_bound_violation <- od$routing_status == "ok" &
  od$route_km + (od_origin_snap_m + od_provider_snap_m) / 1000 + 1e-6 <
    od$euclid_km
max_unsnapped_deficit_km <- max(
  od$euclid_km[route_shorter_unsnapped] -
    od$route_km[route_shorter_unsnapped]
)
if (sum(snap_adjusted_bound_violation) != 0L) {
  stop("A routed distance violates the snap-adjusted geodesic bound.",
       call. = FALSE)
}

# The fixed Alabama extract can theoretically truncate a shortest path that
# briefly exits and re-enters the state. Quantify boundary and snapping
# anomalies; never silently recode a null duration as a long trip.
state_boundary <- sf::st_boundary(sf::st_union(sf::st_transform(demand, 26930)))
population_centers_26930 <- sf::st_transform(population_centers, 26930)
origin_border_km <- as.numeric(sf::st_distance(
  population_centers_26930, state_boundary
)) / 1000
provider_border_km <- as.numeric(sf::st_distance(
  sf::st_transform(supply_wgs84, 26930), state_boundary
)) / 1000
own_tract_intersections <- sf::st_intersects(
  population_centers_26930,
  sf::st_transform(demand, 26930)
)
center_inside_own_tract <- vapply(
  seq_along(own_tract_intersections),
  function(i) i %in% own_tract_intersections[[i]],
  logical(1)
)
center_to_own_tract_km <- as.numeric(sf::st_distance(
  population_centers_26930,
  sf::st_transform(demand, 26930),
  by_element = TRUE
)) / 1000
origin_snap[, border_km := origin_border_km[origin_index]]
provider_snap[, border_km := provider_border_km[provider_index]]

unreachable_pairs <- od[routing_status == "unreachable"]
unreachable_origin_index <- match(
  unique(unreachable_pairs$tract_geoid), origin_ids
)
unreachable_provider_index <- match(
  unique(unreachable_pairs$provider_id), provider_ids
)
boundary_qa <- tibble::tibble(
  metric = c(
    "unreachable_candidate_pairs",
    "unreachable_candidate_tracts",
    "unreachable_candidate_providers",
    "unreachable_tracts_within_10km_state_boundary",
    "unreachable_providers_within_10km_state_boundary",
    "origin_points_within_10km_state_boundary",
    "provider_points_within_10km_state_boundary",
    "origin_snap_over_500m",
    "provider_snap_over_500m",
    "origin_snap_over_1000m",
    "provider_snap_over_1000m",
    "origin_snap_over_5000m",
    "provider_snap_over_5000m",
    "maximum_origin_snap_m",
    "maximum_provider_snap_m",
    "route_shorter_than_unsnapped_geodesic_pairs",
    "route_shorter_zero_demand_pairs",
    "route_shorter_extreme_origin_snap_pairs",
    "maximum_unsnapped_geodesic_deficit_km",
    "snap_adjusted_bound_violations",
    "official_centers_outside_own_tract",
    "maximum_center_to_own_tract_km",
    "maximum_populated_center_to_own_tract_km",
    "alabama_extract_boundary_limitation"
  ),
  value = as.character(c(
    nrow(unreachable_pairs),
    data.table::uniqueN(unreachable_pairs$tract_geoid),
    data.table::uniqueN(unreachable_pairs$provider_id),
    sum(origin_border_km[unreachable_origin_index] <= 10, na.rm = TRUE),
    sum(provider_border_km[unreachable_provider_index] <= 10, na.rm = TRUE),
    sum(origin_border_km <= 10),
    sum(provider_border_km <= 10),
    sum(origin_snap$snap_m > 500),
    sum(provider_snap$snap_m > 500),
    sum(origin_snap$snap_m > 1000),
    sum(provider_snap$snap_m > 1000),
    sum(origin_snap$snap_m > 5000),
    sum(provider_snap$snap_m > 5000),
    max(origin_snap$snap_m),
    max(provider_snap$snap_m),
    sum(route_shorter_unsnapped),
    sum(route_shorter_unsnapped & demand$is_zero_demand[od_origin_index]),
    sum(route_shorter_unsnapped & od_origin_snap_m > 5000),
    max_unsnapped_deficit_km,
    sum(snap_adjusted_bound_violation),
    sum(!center_inside_own_tract),
    max(center_to_own_tract_km),
    max(center_to_own_tract_km[population_centers$population_2020 > 0]),
    "unresolved_pending_multistate_graph"
  )),
  note = c(
    "Null OSRM duration/distance inside the <=165-km canonical universe.",
    "Distinct tract origins participating in a null candidate pair.",
    "Distinct providers participating in a null candidate pair.",
    "Potential boundary-related unreachable origins; not recoded as travel time.",
    "Potential boundary-related unreachable destinations; not recoded as travel time.",
    "All tract population centers near the unioned tract boundary.",
    "All provider points near the unioned tract boundary.",
    "OSRM nearest-road snap diagnostic.",
    "OSRM nearest-road snap diagnostic.",
    "OSRM nearest-road snap diagnostic.",
    "OSRM nearest-road snap diagnostic.",
    "Extreme snap diagnostic.",
    "Extreme snap diagnostic.",
    "Maximum over deterministic repeated table responses.",
    "Maximum over deterministic repeated table responses.",
    paste0(
      "Expected snap semantics: route_km connects road-snapped coordinates; ",
      "euclid_km connects the original coordinates."
    ),
    "Subset involving ACS zero-demand origins.",
    "Subset driven by an origin road snap above 5 km.",
    "Largest euclid_km minus route_km before accounting for endpoint snaps.",
    paste0(
      "Must be zero after allowing origin_snap_m + provider_snap_m under ",
      "the triangle bound."
    ),
    "Official Census mean centers are balance points and need not lie inside their own polygon.",
    "Largest offset, including a zero-population offshore tract.",
    "Largest offset among official centers with positive 2020 population.",
    paste0(
      "The fixed Geofabrik Alabama extract may truncate a shortest path that ",
      "briefly leaves and re-enters Alabama. Zero nulls do not rule out an ",
      "in-state detour; a buffered multistate graph sensitivity remains pending."
    )
  )
)

origin_outliers <- origin_snap[snap_m > 1000, .(
  source_type = "tract_population_center",
  source_id = origin_ids[origin_index],
  snap_m,
  border_km,
  population_2020 = population_centers$population_2020[origin_index],
  analysis_demand = demand$total_under5E[origin_index],
  note = data.table::fifelse(
    population_centers$population_2020[origin_index] == 0,
    "zero-population Census center",
    "reviewed rural/network snap"
  )
)]
provider_outliers <- provider_snap[snap_m > 1000, .(
  source_type = "provider",
  source_id = provider_ids[provider_index],
  snap_m,
  border_km,
  population_2020 = NA_real_,
  analysis_demand = NA_real_,
  note = "reviewed provider/network snap"
)]
snap_outliers <- data.table::rbindlist(
  list(origin_outliers, provider_outliers),
  use.names = TRUE
)
data.table::setorder(snap_outliers, -snap_m, source_type, source_id)

thresholds <- c(5, 10, 15, 20, 30, 45, 60, 90)
threshold_qa <- data.table::rbindlist(lapply(thresholds, function(cutoff) {
  pairs <- od[routing_status == "ok" & minutes <= cutoff]
  provider_counts <- pairs[, .N, by = tract_geoid]
  all_counts <- provider_counts[
    data.table::data.table(tract_geoid = origin_ids),
    on = "tract_geoid"
  ]
  all_counts[is.na(N), N := 0L]
  data.table::data.table(
    threshold_minutes = cutoff,
    n_pairs = nrow(pairs),
    n_tracts_no_provider = sum(all_counts$N == 0L),
    median_providers_per_tract = stats::median(all_counts$N),
    mean_providers_per_tract = mean(all_counts$N),
    max_providers_per_tract = max(all_counts$N)
  )
}))

minute_probs <- c(0, 0.01, 0.05, 0.25, 0.50, 0.75, 0.95, 0.99, 1)
minute_distribution <- data.table::data.table(
  probability = minute_probs,
  minutes = as.numeric(stats::quantile(
    od[routing_status == "ok", minutes],
    probs = minute_probs,
    names = FALSE,
    type = 7
  ))
)

demand_density <- data.table::data.table(
  tract_geoid = as.character(demand$GEOID),
  density_group = ifelse(
    demand$pop_density >= 386,
    "density_ge_386_per_sqkm",
    "density_lt_386_per_sqkm"
  )
)
distance_time <- merge(
  od[routing_status == "ok" & route_km > 0],
  demand_density,
  by = "tract_geoid",
  all.x = TRUE,
  sort = FALSE
)[
  , .(
    n_pairs = .N,
    pearson_euclid_minutes = stats::cor(euclid_km, minutes),
    spearman_euclid_minutes = stats::cor(
      euclid_km, minutes, method = "spearman"
    ),
    median_minutes_per_euclid_km = stats::median(minutes / euclid_km),
    median_route_circuity = stats::median(route_km / euclid_km),
    median_routed_speed_kmh = stats::median(route_km / (minutes / 60))
  ),
  by = density_group
]
distance_time <- data.table::rbindlist(list(
  od[routing_status == "ok" & route_km > 0,
     .(
       density_group = "all_tracts",
       n_pairs = .N,
       pearson_euclid_minutes = stats::cor(euclid_km, minutes),
       spearman_euclid_minutes = stats::cor(
         euclid_km, minutes, method = "spearman"
       ),
       median_minutes_per_euclid_km = stats::median(minutes / euclid_km),
       median_route_circuity = stats::median(route_km / euclid_km),
       median_routed_speed_kmh = stats::median(route_km / (minutes / 60))
     )],
  distance_time
), use.names = TRUE)

legacy_band <- data.table::as.data.table(read_src(PATH_PAPER1_OD_TIMES))[
  , .(
    tract_geoid = as.character(tract_GEOID),
    provider_id = as.character(facility_id),
    legacy_band_minutes = as.numeric(travel_time_approx)
  )
]
legacy_band <- unique(legacy_band, by = c("tract_geoid", "provider_id"))
routed_15 <- od[routing_status == "ok" & minutes <= 15,
                .(tract_geoid, provider_id)]
overlap_15 <- merge(
  legacy_band[, .(tract_geoid, provider_id)],
  routed_15,
  by = c("tract_geoid", "provider_id")
)
legacy_comparison <- data.table::data.table(
  metric = c(
    "legacy_isochrone_band_pairs_le_15",
    "fresh_routed_pairs_le_15",
    "pair_overlap",
    "legacy_only",
    "routed_only",
    "jaccard_pair_agreement"
  ),
  value = c(
    nrow(legacy_band),
    nrow(routed_15),
    nrow(overlap_15),
    nrow(legacy_band) - nrow(overlap_15),
    nrow(routed_15) - nrow(overlap_15),
    nrow(overlap_15) /
      (nrow(legacy_band) + nrow(routed_15) - nrow(overlap_15))
  ),
  note = c(
    "Legacy containment layer; placeholder band midpoints, not routed OD.",
    "Continuous OSRM durations at or below 15 minutes.",
    "Same tract-provider pair in both definitions.",
    "Legacy containment only.",
    "Fresh continuous routing only.",
    "Intersection divided by union; not expected to equal one."
  )
)

prefilter_qa <- tibble::tibble(
  check = c(
    "uniform_prefilter_km",
    "step2.5_maximum_catchment_minutes",
    "qa_long_tail_minutes",
    "assumed_conservative_speed_bound_kmh",
    "step2.5_distance_at_speed_bound_km",
    "step2.5_prefilter_margin_km",
    "qa_long_tail_distance_at_bound_km",
    "qa_long_tail_margin_km",
    "candidate_pairs",
    "candidate_share_pct",
    "full_outer_annulus_min_km",
    "full_outer_annulus_max_km",
    "full_outer_annulus_pairs",
    "outer_annulus_pairs_le_60_minutes",
    "outer_annulus_pairs_le_90_minutes",
    "outer_annulus_minimum_minutes",
    "proof_status"
  ),
  value = as.character(c(
    PREFILTER_KM,
    CATCHMENT_MAX_MINUTES,
    MAX_REQUIRED_MINUTES,
    MAX_SPEED_BOUND_KMH,
    MAX_SPEED_BOUND_KMH * CATCHMENT_MAX_MINUTES / 60,
    PREFILTER_KM - MAX_SPEED_BOUND_KMH * CATCHMENT_MAX_MINUTES / 60,
    MAX_SPEED_BOUND_KMH * MAX_REQUIRED_MINUTES / 60,
    PREFILTER_KM - MAX_SPEED_BOUND_KMH * MAX_REQUIRED_MINUTES / 60,
    n_prefilter_pairs,
    100 * n_prefilter_pairs / n_all_pairs,
    PREFILTER_KM,
    max_euclid_km,
    n_outer_pairs,
    n_outer_le_60,
    n_outer_le_90,
    min(outer_qa$minutes, na.rm = TRUE),
    "pass"
  )),
  note = c(
    "Same threshold for every tract and provider; no urban/rural differential.",
    "Largest catchment tested in Step 2.5.",
    "Additional long-tail preservation target used for prefilter QA.",
    "Engineering bound specified in the master plan.",
    "Straight-line distance covered in 60 minutes at the speed bound.",
    "The 165-km prefilter extends 55 km beyond the Step 2.5 requirement.",
    "Straight-line distance covered in 90 minutes at the speed bound.",
    "Nonnegative margin; the 165-km buffer exactly meets the 90-minute bound.",
    "All pairs at or within 165 km are explicitly represented in the OD output.",
    "Candidate pairs divided by all 1,436 x 2,164 pairs.",
    "Strict lower boundary; the annulus itself uses >165 km.",
    "Observed maximum geodesic separation across all state pairs.",
    "Every pair outside 165 km was routed, not sampled.",
    "Must be zero.",
    "Must be zero.",
    "Observed minimum continuous routed duration outside the buffer.",
    paste0(
      "165 km equals the 90-minute x 110 km/h bound; every state pair outside ",
      "the buffer was routed and none is <=90 minutes. Therefore the 60-minute ",
      "catchment is even more conservatively covered."
    )
  )
)

cache_files <- list.files(
  ROUTING_CACHE_DIR,
  pattern = "[.]rds$",
  full.names = TRUE
)
cache_file_info <- file.info(cache_files)
if (length(cache_files) != request_count) {
  stop(
    "Routing cache file count differs from the deterministic request plan.",
    call. = FALSE
  )
}
cache_build_span_seconds <- as.numeric(difftime(
  max(cache_file_info$mtime),
  min(cache_file_info$mtime),
  units = "secs"
))

qa_summary <- tibble::tibble(
  metric = c(
    "n_tracts",
    "n_providers",
    "n_all_pairs",
    "n_prefilter_pairs",
    "pct_pairs_retained",
    "n_reachable_pairs",
    "n_unreachable_pairs",
    "n_unreachable_pairs_outside_buffer",
    "minimum_minutes",
    "median_minutes",
    "maximum_minutes",
    "max_origin_snap_m",
    "max_provider_snap_m",
    "routing_requests",
    "routing_cache_hits",
    "routing_cache_misses",
    "routing_retries",
    "geodesic_distance_seconds",
    "routing_current_run_seconds",
    "routing_chunk_cache_build_span_seconds",
    "routing_chunk_cache_bytes",
    "od_file_bytes",
    "isochrone_rows"
  ),
  value = c(
    EXPECTED_TRACTS,
    EXPECTED_PROVIDERS,
    n_all_pairs,
    n_prefilter_pairs,
    100 * n_prefilter_pairs / n_all_pairs,
    sum(od$routing_status == "ok"),
    sum(od$routing_status == "unreachable"),
    sum(outer_qa$routing_status == "unreachable"),
    min(od$minutes, na.rm = TRUE),
    stats::median(od$minutes, na.rm = TRUE),
    max(od$minutes, na.rm = TRUE),
    max(origin_snap$snap_m),
    max(provider_snap$snap_m),
    request_count,
    cache_hits,
    cache_misses,
    retry_count,
    distance_seconds,
    routing_seconds,
    cache_build_span_seconds,
    sum(cache_file_info$size),
    file.info(OD_PATH)$size,
    nrow(isochrones)
  ),
  unit = c(
    "tracts", "providers", "pairs", "pairs", "percent", "pairs", "pairs",
    "pairs", "minutes", "minutes", "minutes", "meters", "meters", "requests",
    "requests", "requests", "retries", "seconds", "seconds", "seconds",
    "bytes", "bytes", "rows"
  )
)

run_completed_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
metadata <- tibble::tibble(
  field = c(
    "routing_engine",
    "routing_backend_version",
    "routing_algorithm",
    "routing_service",
    "routing_server_url",
    "routing_server_bind",
    "routing_server_threads",
    "routing_profile",
    "routing_profile_sha256",
    "routing_profile_frozen_path",
    "graph_build_manifest",
    "graph_build_manifest_sha256",
    "graph_artifact_manifest",
    "graph_artifact_manifest_sha256",
    "pbf_source",
    "pbf_source_page",
    "pbf_direct_file",
    "pbf_file",
    "pbf_md5",
    "pbf_sha256",
    "pbf_osm_data_timestamp_utc",
    "census_source_page",
    "census_direct_file",
    "census_file_last_modified_utc",
    "census_file_md5",
    "census_file_sha256",
    "origin_definition",
    "destination_definition",
    "coordinate_reference_system_routing",
    "coordinate_reference_system_distance",
    "uniform_prefilter_km",
    "step2.5_maximum_catchment_minutes",
    "qa_outside_buffer_range_km",
    "qa_long_tail_minutes",
    "osrm_table_fallback_speed",
    "extract_boundary_limitation",
    "routing_fingerprint_sha256",
    "batch_locations",
    "retry_policy",
    "cache_directory",
    "run_completed_utc"
  ),
  value = c(
    "Open Source Routing Machine (OSRM)",
    osrm_version,
    "MLD",
    "table/v1/driving; annotations=duration,distance",
    OSRM_BASE_URL,
    "127.0.0.1 only",
    OSRM_SERVER_THREADS,
    OSRM_PROFILE_NAME,
    OSRM_PROFILE_SHA256,
    PROFILE_FROZEN_PATH,
    GRAPH_BUILD_MANIFEST_PATH,
    GRAPH_BUILD_MANIFEST_SHA256,
    GRAPH_ARTIFACT_MANIFEST_PATH,
    GRAPH_ARTIFACT_MANIFEST_SHA256,
    "Geofabrik Alabama fixed extract",
    PBF_SOURCE_PAGE,
    PBF_DIRECT_URL,
    PBF_PATH,
    PBF_MD5,
    PBF_SHA256,
    PBF_OSM_TIMESTAMP_UTC,
    CENPOP_PAGE,
    CENPOP_URL,
    CENPOP_LAST_MODIFIED_UTC,
    CENPOP_MD5,
    CENPOP_SHA256,
    "2020 Census tract mean center of population",
    "DHR licensed-provider curated point",
    "EPSG:4326 longitude/latitude supplied to OSRM",
    "s2 geodesic distance on EPSG:4326",
    PREFILTER_KM,
    CATCHMENT_MAX_MINUTES,
    paste0("(", PREFILTER_KM, ", ", format(max_euclid_km, digits = 10), "]"),
    MAX_REQUIRED_MINUTES,
    "not used; null durations remain explicit unreachable records",
    paste0(
      "Alabama-only extract can truncate a route that leaves and re-enters ",
      "the state; no undocumented Geofabrik boundary buffer is assumed."
    ),
    routing_fingerprint,
    "50 origins + up to 50 destinations (OSRM max-table-size=100)",
    "Up to 4 attempts with deterministic 0.25,0.50,0.75 second backoff",
    ROUTING_CACHE_DIR,
    run_completed_utc
  )
)

readr::write_csv(qa_summary, QA_SUMMARY_PATH, na = "")
readr::write_csv(threshold_qa, QA_THRESHOLD_PATH, na = "")
readr::write_csv(minute_distribution, QA_DISTRIBUTION_PATH, na = "")
readr::write_csv(prefilter_qa, QA_PREFILTER_PATH, na = "")
readr::write_csv(legacy_comparison, QA_COMPARISON_PATH, na = "")
readr::write_csv(distance_time, QA_DISTANCE_PATH, na = "")
readr::write_csv(boundary_qa, QA_BOUNDARY_PATH, na = "")
readr::write_csv(snap_outliers, QA_SNAP_OUTLIER_PATH, na = "")
readr::write_csv(metadata, METADATA_CSV_PATH, na = "")
atomic_save_rds(
  list(
    metadata = metadata,
    qa_summary = qa_summary,
    threshold_qa = threshold_qa,
    minute_distribution = minute_distribution,
    prefilter_qa = prefilter_qa,
    legacy_comparison = legacy_comparison,
    distance_time = distance_time,
    boundary_qa = boundary_qa,
    snap_outliers = snap_outliers,
    origin_snap = origin_snap,
    provider_snap = provider_snap,
    session_info = utils::sessionInfo()
  ),
  METADATA_RDS_PATH,
  compress = TRUE
)

message(
  "Step 1.4 complete: ", format(nrow(od), big.mark = ","),
  " routed candidate pairs (", sum(od$routing_status == "unreachable"),
  " unreachable); exhaustive outside-buffer QA confirms zero routes <=",
  MAX_REQUIRED_MINUTES,
  " minutes; ", request_count, " deterministic OSRM table requests."
)
