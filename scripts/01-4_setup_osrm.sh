#!/usr/bin/env bash

# P01 Step 1.4 (routing engine) — Deterministically prepare and serve the fixed
# Alabama OSRM graph that produces every travel time in the paper.
#
# WHAT: Hash-verifies the frozen routing inputs (OSM PBF extract, car profile,
#       build/artifact manifests), rebuilds the MLD graph with the pinned
#       osrm-backend ONLY if the on-disk graph artifacts no longer match their
#       recorded hashes, then serves osrm-routed on 127.0.0.1:5001.
# WHY:  2SFCA and E2SFCA impedance is drive time. If the routing engine, the
#       road network, or the profile differed between machines, the travel-time
#       matrix -- and therefore every desert count -- would silently drift. This
#       script makes the router byte-reproducible before 01-4_prepare_routed_od.R
#       queries it.
# INPUTS / OUTPUTS: data/interim/osrm/alabama-260701.osm.pbf + car profile +
#       provenance manifests -> a running local OSRM server (and, if needed, a
#       rebuilt *.osrm graph re-verified against the fixed artifact manifest).
# KEY:  Everything is gated by content hash (MD5 + SHA-256 for the PBF; SHA-256
#       for the profile and both manifests) and by the exact backend version
#       string (v26.7.3). A rebuilt graph must reproduce the fixed artifact
#       manifest exactly or the script aborts. The server binds to localhost
#       only and uses port 5001 because macOS Control Center commonly holds 5000.
#
# Run from the codebase-P01 root.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Fail fast: abort on any error, unset variable, or failed pipe stage so a
# missing input or hash mismatch can never be silently skipped.
set -euo pipefail

PBF="data/interim/osrm/alabama-260701.osm.pbf"
GRAPH="${PBF%.osm.pbf}.osrm"
PORT="${P01_OSRM_PORT:-5001}"
THREADS="${P01_OSRM_THREADS:-12}"
PROFILE="${P01_OSRM_PROFILE:-provenance/01_routing_metadata_car.lua}"
BUILD_MANIFEST="provenance/01_routing_graph_build_manifest.csv"
ARTIFACT_MANIFEST="provenance/01_routing_graph_artifacts.csv"
EXPECTED_PBF_MD5="04347a351cbf464e507978720d61a797"
EXPECTED_PBF_SHA256="7a570fa1db7c5d9ce83cad9c02f9ed1f9093beef0d9738d4d9f5a9c5c6b2477c"
EXPECTED_PROFILE_SHA256="48bbb716c2b68ce6803a11a4151fcac050c6ea8240295e7dde111f15f8bd3984"
EXPECTED_BUILD_MANIFEST_SHA256="d2292aa5e9a102146a3791d22e8dcaf168648157652807ccefc1edfc205dbd6f"
EXPECTED_ARTIFACT_MANIFEST_SHA256="05eb5e09630ce96fe4fea41ace38f0521dee7f80ec080c907a4f15da3c12e871"
EXPECTED_PROFILE_SHA256="48bbb716c2b68ce6803a11a4151fcac050c6ea8240295e7dde111f15f8bd3984"
EXPECTED_OSRM_VERSION="v26.7.3"

# The full OSRM MLD toolchain must be on PATH before we attempt any build.
for executable in osrm-extract osrm-partition osrm-customize osrm-routed; do
  command -v "${executable}" >/dev/null 2>&1 || {
    echo "Missing executable: ${executable}" >&2
    exit 1
  }
done

[[ -f "${PBF}" ]] || {
  echo "Missing fixed PBF: ${PBF}" >&2
  exit 1
}
[[ -f "${PROFILE}" ]] || {
  echo "Missing OSRM car profile: ${PROFILE}" >&2
  exit 1
}
[[ -f "${BUILD_MANIFEST}" && -f "${ARTIFACT_MANIFEST}" ]] || {
  echo "Missing fixed OSRM graph provenance manifests." >&2
  exit 1
}

# Content gate on the road network. The PBF must match BOTH the expected MD5 and
# SHA-256, so an updated or corrupted Alabama extract cannot quietly change routes.
actual_md5="$(md5 -q "${PBF}")"
actual_sha256="$(shasum -a 256 "${PBF}" | awk '{print $1}')"
[[ "${actual_md5}" == "${EXPECTED_PBF_MD5}" ]] || {
  echo "Fixed PBF MD5 mismatch." >&2
  exit 1
}
[[ "${actual_sha256}" == "${EXPECTED_PBF_SHA256}" ]] || {
  echo "Fixed PBF SHA-256 mismatch." >&2
  exit 1
}
actual_profile_sha256="$(shasum -a 256 "${PROFILE}" | awk '{print $1}')"
actual_osrm_version="$(osrm-routed --version)"
[[ "${actual_profile_sha256}" == "${EXPECTED_PROFILE_SHA256}" ]] || {
  echo "OSRM car profile SHA-256 mismatch." >&2
  exit 1
}
[[ "${actual_osrm_version}" == "${EXPECTED_OSRM_VERSION}" ]] || {
  echo "OSRM backend version mismatch." >&2
  exit 1
}
actual_profile_sha256="$(shasum -a 256 "${PROFILE}" | awk '{print $1}')"
actual_build_manifest_sha256="$(shasum -a 256 "${BUILD_MANIFEST}" | awk '{print $1}')"
actual_artifact_manifest_sha256="$(shasum -a 256 "${ARTIFACT_MANIFEST}" | awk '{print $1}')"
[[ "${actual_profile_sha256}" == "${EXPECTED_PROFILE_SHA256}" ]] || {
  echo "Fixed OSRM profile SHA-256 mismatch." >&2
  exit 1
}
[[ "${actual_build_manifest_sha256}" == "${EXPECTED_BUILD_MANIFEST_SHA256}" ]] || {
  echo "OSRM build manifest SHA-256 mismatch." >&2
  exit 1
}
[[ "${actual_artifact_manifest_sha256}" == "${EXPECTED_ARTIFACT_MANIFEST_SHA256}" ]] || {
  echo "OSRM artifact manifest SHA-256 mismatch." >&2
  exit 1
}

# True only when every prebuilt *.osrm artifact still matches its recorded
# SHA-256 in the manifest -- i.e. the frozen graph is present and intact.
verify_graph_artifacts() {
  awk -F, 'NR > 1 {print $2 "  " $1}' "${ARTIFACT_MANIFEST}" |
    shasum -a 256 -c - >/dev/null 2>&1
}

# Rebuild only if the frozen graph is missing or altered. A fresh build must
# reproduce the exact artifact hashes, so the rebuild path is deterministic too;
# otherwise abort rather than serve an unverified graph.
if ! verify_graph_artifacts; then
  rm -f "${GRAPH}" "${GRAPH}."*
  osrm-extract -t "${THREADS}" -p "${PROFILE}" "${PBF}"
  osrm-partition -t "${THREADS}" "${GRAPH}"
  osrm-customize -t "${THREADS}" "${GRAPH}"
  verify_graph_artifacts || {
    echo "Rebuilt graph differs from the fixed artifact manifest." >&2
    exit 1
  }
fi

# Hand off to the router (exec replaces this shell). Bound to localhost only;
# max-table-size 100 matches the 50-origin x 50-destination request batches.
exec osrm-routed \
  --algorithm mld \
  --ip 127.0.0.1 \
  --port "${PORT}" \
  --threads "${THREADS}" \
  --max-table-size 100 \
  "${GRAPH}"
