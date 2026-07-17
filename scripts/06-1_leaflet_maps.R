#!/usr/bin/env Rscript

# ============================================================================
# Step 6.1 — Self-contained interactive Leaflet maps
#
# WHAT: Builds two standalone HTML maps -- an E2SFCA desert map and a PPR/2SFCA/
#       E2SFCA comparison map -- from the STORED Step 2.4 classifications (no
#       access score or desert flag is recomputed). Each map also carries county
#       context and a licensed-provider point layer, and is validated by a
#       headless-Chrome render check plus self-containment and privacy scans.
# WHY:  An exploratory, among-methods visualization aid for the research team.
# PRIVACY NOTE (important): the provider layer plots licensed-provider POINT
#       geometry (facility locations). In the PUBLIC replication package these
#       two HTML files are NOT shipped -- provider point locations are withheld.
#       This script is included for transparency; the provider layer is stripped
#       to bare geometry (no name/address/popup) even in the local build.
# INPUTS / OUTPUTS:
#       02_deserts_classified.rds + 01_analytic_master_tract.rds +
#       01_supply_providers.rds + 03_county_profiles.rds  ->
#       outputs/maps/leaflet_*.html and outputs/tables/06_leaflet_*.csv.
# KEY:  (1) Classifications are copied, never re-estimated. (2) Geometry is
#       simplified only for browser speed; attribute rows and layer IDs stay
#       one-to-one with the canonical tracts. (3) Forbidden-token, external-
#       dependency, and headless render QA gate the output so nothing leaks a
#       remote request or an identifier. (4) SEED fixes any stochastic ordering.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."
# ============================================================================

# P01 Step 6.1: self-contained interactive Leaflet maps.
#
# This step consumes canonical classifications and does not recalculate any
# access score or desert rating.
#
# Run from the codebase-P01 root after Steps 2.4 and 3.4:
#   Rscript scripts/06-1_leaflet_maps.R

options(stringsAsFactors = FALSE)

required_packages <- c(
  "chromote", "digest", "dplyr", "htmltools", "htmlwidgets", "jsonlite",
  "leaflet", "readr", "sf", "tibble", "xml2"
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
    !file.exists(file.path("R", "fct_leaflet.R"))) {
  stop("Run this script from the codebase-P01 root.", call. = FALSE)
}
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_leaflet.R"))

EXPECTED_TRACTS <- 1436L
EXPECTED_ELIGIBLE <- 1409L
EXPECTED_ZERO_DEMAND <- 27L
EXPECTED_PROVIDERS <- 2164L
EXPECTED_COUNTIES <- 67L
EXPECTED_EPSG <- 26930L
MAP_EPSG <- 4326L
SIMPLIFY_TRACT_METERS <- 35
SIMPLIFY_COUNTY_METERS <- 60
SEED <- 20260715L

CLASSIFIED_PATH <- p01_path("data", "analytic", "02_deserts_classified.rds")
MASTER_PATH <- p01_path(
  "data", "analytic", "01_analytic_master_tract.rds"
)
PROVIDER_PATH <- p01_path("data", "analytic", "01_supply_providers.rds")
COUNTY_PROFILE_PATH <- p01_path(
  "data", "analytic", "03_county_profiles.rds"
)
E2_HTML_PATH <- p01_path(
  "outputs", "maps", "leaflet_desert_e2sfca.html"
)
COMPARE_HTML_PATH <- p01_path(
  "outputs", "maps", "leaflet_method_compare.html"
)
CLASSIFICATION_QA_PATH <- p01_path(
  "outputs", "tables", "06_leaflet_classification_qa.csv"
)
RENDER_QA_PATH <- p01_path(
  "outputs", "tables", "06_leaflet_render_qa.csv"
)
METADATA_PATH <- p01_path(
  "outputs", "tables", "06_leaflet_metadata.csv"
)
PRIVACY_QA_PATH <- p01_path(
  "outputs", "tables", "06_leaflet_privacy_qa.csv"
)

CHROME_CANDIDATES <- c(
  Sys.getenv("CHROMOTE_CHROME", unset = ""),
  "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
  "/Applications/Chromium.app/Contents/MacOS/Chromium"
)

stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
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

# Serialize a Leaflet widget to ONE self-contained HTML file (selfcontained =
# TRUE inlines all JS/CSS), written atomically via a temp file + rename. Being
# self-contained means the map makes no network calls when opened -- required
# both for the privacy guarantee and for offline reproducibility.
atomic_save_widget <- function(widget, path, title) {
  temporary_path <- paste0(path, ".tmp-", Sys.getpid(), ".html")
  temporary_dependency_dir <- sub("\\.html$", "_files", temporary_path)
  on.exit(
    unlink(
      c(temporary_path, temporary_dependency_dir),
      recursive = TRUE,
      force = TRUE
    ),
    add = TRUE
  )
  htmlwidgets::saveWidget(
    widget = widget,
    file = temporary_path,
    selfcontained = TRUE,
    title = title,
    background = "#F7F7F7"
  )
  stop_unless(file.exists(temporary_path) && file.info(temporary_path)$size > 0,
              "Leaflet widget serialization produced an empty file.")
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically write: ", path, call. = FALSE)
  }
  invisible(path)
}

cleanup_owned_widget_temp_dirs <- function(paths) {
  stale_directories <- unlist(lapply(
    paths,
    function(path) Sys.glob(paste0(path, ".tmp-*_files"))
  ), use.names = FALSE)
  if (length(stale_directories) > 0L) {
    unlink(stale_directories, recursive = TRUE, force = TRUE)
  }
  remaining <- unlist(lapply(
    paths,
    function(path) Sys.glob(paste0(path, ".tmp-*_files"))
  ), use.names = FALSE)
  stop_unless(
    length(remaining) == 0L,
    "Could not remove stale Leaflet temporary dependency directories."
  )
  invisible(length(stale_directories))
}

file_url <- function(path) {
  paste0(
    "file://",
    gsub(" ", "%20", normalizePath(path, mustWork = TRUE), fixed = TRUE)
  )
}

external_dependency_scan <- function(path) {
  document <- xml2::read_html(
    path, options = c("RECOVER", "NOERROR", "HUGE")
  )
  nodes <- xml2::xml_find_all(
    document,
    paste0(
      "//script[@src] | //link[@href] | //img[@src] | ",
      "//iframe[@src] | //object[@data]"
    )
  )
  references <- c(
    xml2::xml_attr(nodes[xml2::xml_name(nodes) == "script"], "src"),
    xml2::xml_attr(nodes[xml2::xml_name(nodes) == "link"], "href"),
    xml2::xml_attr(nodes[xml2::xml_name(nodes) %in% c("img", "iframe")], "src"),
    xml2::xml_attr(nodes[xml2::xml_name(nodes) == "object"], "data")
  )
  references <- references[!is.na(references) & nzchar(references)]
  external_references <- references[grepl(
    "^(https?:)?//", references, ignore.case = TRUE
  )]
  text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  external_css_urls <- gregexpr(
    "url\\s*\\(\\s*['\"]?\\s*(https?:)?//",
    text,
    perl = TRUE,
    ignore.case = TRUE
  )[[1L]]
  n_external_css_urls <- if (external_css_urls[[1L]] == -1L) {
    0L
  } else {
    length(external_css_urls)
  }
  sidecar <- sub("\\.html$", "_files", path)
  list(
    n_dependency_references = length(references),
    n_external_tag_references = length(external_references),
    n_external_css_urls = n_external_css_urls,
    sidecar_exists = dir.exists(sidecar)
  )
}

# Render QA: actually open the saved HTML in a headless Chrome, wait for the
# Leaflet map to initialize, count the features in each layer group, toggle each
# base layer so hidden classification layers are checked too, capture a
# screenshot, and record any JavaScript errors or remote resource requests.
# This proves the file renders correctly and pulls nothing from the network.
render_check <- function(path, expected_groups, chrome_path) {
  Sys.setenv(CHROMOTE_CHROME = chrome_path)
  browser <- chromote::ChromoteSession$new()
  on.exit(browser$close(), add = TRUE)
  invisible(browser$Emulation$setDeviceMetricsOverride(
    width = 1280L, height = 800L, deviceScaleFactor = 1, mobile = FALSE
  ))
  invisible(browser$Page$navigate(file_url(path)))

  ready <- FALSE
  for (attempt in seq_len(80L)) {
    Sys.sleep(0.25)
    state <- tryCatch(
      browser$Runtime$evaluate(
        "document.readyState", returnByValue = TRUE
      )$result$value,
      error = function(e) ""
    )
    has_map <- tryCatch(
      browser$Runtime$evaluate(
        "!!(window.HTMLWidgets && HTMLWidgets.find('.leaflet') && HTMLWidgets.find('.leaflet').getMap())",
        returnByValue = TRUE
      )$result$value,
      error = function(e) FALSE
    )
    if (identical(state, "complete") && isTRUE(has_map)) {
      ready <- TRUE
      break
    }
  }
  stop_unless(ready, paste("Leaflet render timed out:", basename(path)))
  Sys.sleep(0.5)

  expression <- paste0(
    "JSON.stringify((()=>{",
    "const widget=HTMLWidgets.find('.leaflet');",
    "const map=widget&&widget.getMap();",
    "const groups=(map&&map.layerManager&&map.layerManager._byGroup)||{};",
    "const groupCounts=Object.fromEntries(Object.entries(groups).map(",
    "([key,value])=>[key,Object.keys(value).length]));",
    "const box=document.querySelector('.leaflet-container').getBoundingClientRect();",
    "const remotes=performance.getEntriesByType('resource').map(x=>x.name).",
    "filter(x=>/^https?:/i.test(x));",
    "return {ready:document.readyState,hasWidget:!!widget,hasMap:!!map,",
    "width:box.width,height:box.height,groupCounts:groupCounts,",
    "layerControls:document.querySelectorAll('.leaflet-control-layers').length,",
    "baseGroups:Array.from(document.querySelectorAll(",
    "'.leaflet-control-layers-base label')).map(x=>x.innerText.trim()),",
    "checkedBase:(Array.from(document.querySelectorAll(",
    "'.leaflet-control-layers-base label')).find(",
    "x=>x.querySelector('input').checked)||{innerText:''}).innerText.trim(),",
    "legends:document.querySelectorAll('.info.legend').length,",
    "renderErrors:(window.__leafletErrors||['error tracker missing']),",
    "remoteResources:remotes};})())"
  )
  json <- browser$Runtime$evaluate(
    expression, returnByValue = TRUE
  )$result$value
  result <- jsonlite::fromJSON(json, simplifyVector = TRUE)
  screenshot <- browser$Page$captureScreenshot(
    format = "png", fromSurface = TRUE, captureBeyondViewport = FALSE
  )$data
  result$screenshot_bytes_approx <- floor(nchar(screenshot) * 3 / 4)

  observed_groups <- unlist(result$groupCounts, use.names = TRUE)
  all_group_counts <- function() {
    group_json <- browser$Runtime$evaluate(
      paste0(
        "JSON.stringify(Object.fromEntries(Object.entries(",
        "HTMLWidgets.find('.leaflet').getMap().layerManager._byGroup)",
        ".map(([key,value])=>[key,Object.keys(value).length])))"
      ),
      returnByValue = TRUE
    )$result$value
    unlist(jsonlite::fromJSON(group_json), use.names = TRUE)
  }
  # A Leaflet base-group control keeps only the selected classification layer
  # active. Exercise each radio button and retain each group's maximum active
  # feature count so hidden serialized layers are verified too.
  if (length(result$baseGroups) > 0L) {
    for (base_group in result$baseGroups) {
      label_json <- jsonlite::toJSON(base_group, auto_unbox = TRUE)
      click_expression <- paste0(
        "(()=>{const label=Array.from(document.querySelectorAll(",
        "'.leaflet-control-layers-base label')).find(",
        "x=>x.innerText.trim()===", label_json, ");",
        "if(!label)return false;label.querySelector('input').click();return true;})()"
      )
      clicked <- browser$Runtime$evaluate(
        click_expression, returnByValue = TRUE
      )$result$value
      stop_unless(isTRUE(clicked), paste("Could not toggle map group", base_group))
      Sys.sleep(0.15)
      current <- all_group_counts()
      all_names <- union(names(observed_groups), names(current))
      previous <- stats::setNames(rep(0L, length(all_names)), all_names)
      update <- previous
      previous[names(observed_groups)] <- observed_groups
      update[names(current)] <- current
      observed_groups <- pmax(previous, update)
    }
    if (nzchar(result$checkedBase)) {
      restore_json <- jsonlite::toJSON(result$checkedBase, auto_unbox = TRUE)
      browser$Runtime$evaluate(
        paste0(
          "(()=>{const label=Array.from(document.querySelectorAll(",
          "'.leaflet-control-layers-base label')).find(",
          "x=>x.innerText.trim()===", restore_json, ");",
          "if(label)label.querySelector('input').click();})()"
        ),
        returnByValue = TRUE
      )
    }
  }
  observed_groups <- observed_groups[names(expected_groups)]
  result$group_counts_match <- identical(
    as.integer(observed_groups), as.integer(expected_groups)
  ) && identical(names(observed_groups), names(expected_groups))
  result$observed_group_counts <- paste(
    paste0(names(observed_groups), "=", observed_groups), collapse = "|"
  )
  result$expected_group_counts <- paste(
    paste0(names(expected_groups), "=", expected_groups), collapse = "|"
  )
  result
}

classified <- readRDS(CLASSIFIED_PATH)
master <- readRDS(MASTER_PATH)
providers <- readRDS(PROVIDER_PATH)
county_profiles <- readRDS(COUNTY_PROFILE_PATH)

for (object in list(classified, master, providers)) {
  stop_unless(inherits(object, "sf"), "Spatial inputs must be sf objects.")
  stop_unless(sf::st_crs(object)$epsg == EXPECTED_EPSG,
              "Canonical spatial inputs must use EPSG:26930.")
  stop_unless(!any(sf::st_is_empty(object)),
              "Canonical spatial inputs may not contain empty geometry.")
}
stop_unless(nrow(classified) == EXPECTED_TRACTS,
            "Classified tract universe changed.")
stop_unless(nrow(master) == EXPECTED_TRACTS,
            "Master tract universe changed.")
stop_unless(nrow(providers) == EXPECTED_PROVIDERS,
            "Provider universe changed.")
stop_unless(is.data.frame(county_profiles) &&
              nrow(county_profiles) == EXPECTED_COUNTIES,
            "County-profile universe changed.")

classified_required <- c(
  "GEOID", "county_fips", "county_name", "total_under5E",
  "high_cv_flag", "desert_reporting_eligible",
  "access_ppr", "access_2sfca", "access_e2sfca",
  "desert_category_ppr", "desert_category_2sfca",
  "desert_category_e2sfca", "is_desert_ppr", "is_desert_2sfca",
  "is_desert_e2sfca"
)
county_required <- c(
  "county_fips", "county_name", "total_under5", "n_providers",
  "total_day_slots", "desert_rate_eligible_tract_ppr",
  "desert_rate_eligible_tract_2sfca",
  "desert_rate_eligible_tract_e2sfca"
)
stop_unless(all(classified_required %in% names(classified)),
            "Step 2.4 input lacks required mapping fields.")
stop_unless(all(c("GEOID", "county_fips", "county_name") %in% names(master)),
            "Step 1 master lacks required geography fields.")
stop_unless(all(county_required %in% names(county_profiles)),
            "Step 3.4 county profiles lack required aggregate fields.")
stop_unless("facility_id" %in% names(providers),
            "Provider input lacks its deterministic uniqueness key.")

for (data in list(classified, master)) {
  stop_unless(!anyNA(data$GEOID) && !anyDuplicated(data$GEOID),
              "Tract GEOIDs must be complete and unique.")
  stop_unless(identical(as.character(data$GEOID),
                        sort(as.character(data$GEOID))),
              "Tract inputs must use canonical GEOID order.")
}
stop_unless(identical(as.character(classified$GEOID),
                      as.character(master$GEOID)),
            "Classified and master tract inputs do not align one-to-one.")
stop_unless(identical(
  sf::st_as_binary(sf::st_geometry(classified)),
  sf::st_as_binary(sf::st_geometry(master))
), "Classified and master tract geometries differ.")
stop_unless(!anyNA(providers$facility_id) &&
              !anyDuplicated(providers$facility_id),
            "Provider IDs must be complete and unique.")

eligible <- classified$desert_reporting_eligible
stop_unless(is.logical(eligible) && !anyNA(eligible),
            "Reporting eligibility must be complete and logical.")
stop_unless(sum(eligible) == EXPECTED_ELIGIBLE,
            "Eligible tract universe changed.")
stop_unless(sum(!eligible) == EXPECTED_ZERO_DEMAND,
            "Zero-demand exclusion count changed.")

# Copy, never re-estimate, the three canonical binary ratings into named map
# classes. `as_map_class()` only labels the stored flags for display.
tract_map <- classified |>
  dplyr::select(dplyr::all_of(classified_required)) |>
  dplyr::mutate(
    map_class_ppr = as_map_class(
      .data$is_desert_ppr, .data$desert_reporting_eligible
    ),
    map_class_2sfca = as_map_class(
      .data$is_desert_2sfca, .data$desert_reporting_eligible
    ),
    map_class_e2sfca = as_map_class(
      .data$is_desert_e2sfca, .data$desert_reporting_eligible
    )
  )

method_spec <- tibble::tribble(
  ~method, ~flag, ~map_class,
  "PPR", "is_desert_ppr", "map_class_ppr",
  "2SFCA", "is_desert_2sfca", "map_class_2sfca",
  "E2SFCA", "is_desert_e2sfca", "map_class_e2sfca"
)
# Reconcile the display classes back to the stored flags: independently rebuild
# the expected label for every tract (Desert / Not desert / Not reportable) and
# require zero mismatches. This certifies the map shows exactly the canonical
# Step 2.4 classification and never a silently recomputed one.
classification_qa <- lapply(seq_len(nrow(method_spec)), function(i) {
  flag <- method_spec$flag[[i]]
  map_class <- method_spec$map_class[[i]]
  expected <- rep("Not reportable", EXPECTED_TRACTS)
  expected[eligible & !classified[[flag]]] <- "Not desert"
  expected[eligible & classified[[flag]]] <- "Desert"
  tibble::tibble(
    method = method_spec$method[[i]],
    n_canonical_tracts = EXPECTED_TRACTS,
    n_map_features = length(tract_map[[map_class]]),
    n_unique_layer_ids = dplyr::n_distinct(tract_map$GEOID),
    n_reporting_eligible = sum(eligible),
    n_not_reportable = sum(!eligible),
    n_desert = sum(classified[[flag]][eligible]),
    n_not_desert = sum(!classified[[flag]][eligible]),
    n_classification_mismatches = sum(
      as.character(tract_map[[map_class]]) != expected
    ),
    one_to_one_passed =
      length(tract_map[[map_class]]) == EXPECTED_TRACTS &&
      dplyr::n_distinct(tract_map$GEOID) == EXPECTED_TRACTS &&
      sum(as.character(tract_map[[map_class]]) != expected) == 0L,
    source_rule = "stored Step 2.4 flags; no reclassification"
  )
}) |>
  dplyr::bind_rows()
stop_unless(all(classification_qa$one_to_one_passed),
            "Canonical-to-map classification reconciliation failed.")

# Geometries are simplified only for browser performance. Attribute rows,
# layer IDs, and stored classifications remain exactly one-to-one.
tract_map <- tract_map |>
  sf::st_simplify(
    dTolerance = SIMPLIFY_TRACT_METERS, preserveTopology = TRUE
  ) |>
  sf::st_transform(MAP_EPSG)
stop_unless(!any(sf::st_is_empty(tract_map)) &&
              all(sf::st_is_valid(tract_map)),
            "Simplified tract geometry failed validity checks.")

county_geometry <- master |>
  dplyr::select("county_fips", "county_name") |>
  dplyr::group_by(.data$county_fips, .data$county_name) |>
  dplyr::summarise(.groups = "drop") |>
  sf::st_simplify(
    dTolerance = SIMPLIFY_COUNTY_METERS, preserveTopology = TRUE
  )
counties <- county_geometry |>
  dplyr::left_join(
    county_profiles |>
      dplyr::select(dplyr::all_of(county_required)),
    by = c("county_fips", "county_name")
  ) |>
  sf::st_transform(MAP_EPSG) |>
  dplyr::arrange(.data$county_fips)
stop_unless(nrow(counties) == EXPECTED_COUNTIES &&
              !anyNA(counties$n_providers) &&
              !any(sf::st_is_empty(counties)) &&
              all(sf::st_is_valid(counties)),
            "County geometry/profile join failed.")

# Explicit privacy minimization: only geometry survives. No provider attribute
# can therefore be serialized or exposed through a popup.
provider_points <- providers |>
  dplyr::select("geometry") |>
  sf::st_transform(MAP_EPSG)
stop_unless(length(names(sf::st_drop_geometry(provider_points))) == 0L,
            "Provider marker minimization failed.")

bounds <- sf::st_bbox(tract_map)
map_options <- leaflet::leafletOptions(
  preferCanvas = TRUE,
  zoomControl = TRUE,
  minZoom = 5,
  maxZoom = 14,
  attributionControl = FALSE
)

e2_group <- "E2SFCA classification"
county_group <- "County context"
provider_group <- "Licensed provider locations"
set.seed(SEED)
e2_map <- leaflet::leaflet(options = map_options) |>
  add_classification_layer(
    data = tract_map,
    method_label = "Enhanced 2SFCA (E2SFCA)",
    score_column = "access_e2sfca",
    category_column = "desert_category_e2sfca",
    map_class_column = "map_class_e2sfca",
    group = e2_group
  ) |>
  add_county_context(counties, county_group) |>
  add_provider_context(provider_points, provider_group) |>
  add_map_legend() |>
  leaflet::addLayersControl(
    overlayGroups = c(e2_group, county_group, provider_group),
    options = leaflet::layersControlOptions(collapsed = FALSE)
  ) |>
  leaflet::addScaleBar(
    position = "bottomleft",
    options = leaflet::scaleBarOptions(metric = TRUE, imperial = FALSE)
  ) |>
  leaflet::fitBounds(bounds[["xmin"]], bounds[["ymin"]],
                     bounds[["xmax"]], bounds[["ymax"]]) |>
  leaflet_shell(
    title = "Alabama Child Care Deserts: E2SFCA",
    subtitle = paste(
      "Stored Step 2.4 classifications; tract-level ACS demand.",
      "Provider points have no identifying popup."
    )
  )

ppr_group <- "PPR classification"
sfca_group <- "2SFCA classification"
set.seed(SEED + 1L)
compare_map <- leaflet::leaflet(options = map_options) |>
  add_classification_layer(
    data = tract_map,
    method_label = "Provider-to-Population Ratio (PPR)",
    score_column = "access_ppr",
    category_column = "desert_category_ppr",
    map_class_column = "map_class_ppr",
    group = ppr_group
  ) |>
  add_classification_layer(
    data = tract_map,
    method_label = "Two-Step Floating Catchment Area (2SFCA)",
    score_column = "access_2sfca",
    category_column = "desert_category_2sfca",
    map_class_column = "map_class_2sfca",
    group = sfca_group
  ) |>
  add_classification_layer(
    data = tract_map,
    method_label = "Enhanced 2SFCA (E2SFCA)",
    score_column = "access_e2sfca",
    category_column = "desert_category_e2sfca",
    map_class_column = "map_class_e2sfca",
    group = e2_group
  ) |>
  add_county_context(counties, county_group) |>
  add_provider_context(provider_points, provider_group) |>
  leaflet::hideGroup(sfca_group) |>
  leaflet::hideGroup(e2_group) |>
  add_map_legend() |>
  leaflet::addLayersControl(
    baseGroups = c(ppr_group, sfca_group, e2_group),
    overlayGroups = c(county_group, provider_group),
    options = leaflet::layersControlOptions(collapsed = FALSE)
  ) |>
  leaflet::addScaleBar(
    position = "bottomleft",
    options = leaflet::scaleBarOptions(metric = TRUE, imperial = FALSE)
  ) |>
  leaflet::fitBounds(bounds[["xmin"]], bounds[["ymin"]],
                     bounds[["xmax"]], bounds[["ymax"]]) |>
  leaflet_shell(
    title = "Alabama Child Care Desert Methods",
    subtitle = paste(
      "Use the radio buttons to compare stored PPR, 2SFCA, and E2SFCA",
      "classifications. Orange denotes desert; blue denotes non-desert."
    )
  )

dir.create(dirname(E2_HTML_PATH), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(CLASSIFICATION_QA_PATH), recursive = TRUE,
           showWarnings = FALSE)
cleanup_owned_widget_temp_dirs(c(E2_HTML_PATH, COMPARE_HTML_PATH))
atomic_save_widget(
  e2_map, E2_HTML_PATH,
  "Alabama Child Care Deserts: E2SFCA"
)
atomic_save_widget(
  compare_map, COMPARE_HTML_PATH,
  "Alabama Child Care Desert Method Comparison"
)

# Belt-and-suspenders privacy scan: read the finished HTML back as text and
# assert none of these identifier-like tokens appears anywhere in the serialized
# widget (data payload included). The provider layer is geometry-only, so a hit
# here would mean an identifier leaked into the file and must block the release.
forbidden_browser_tokens <- c(
  "facility_id", "provider_name", "facility_name", "street_address",
  "phone_number", "email_address", "child_name", "household_id", "melissa",
  "subsidy_child"
)
count_forbidden_tokens <- function(path) {
  text <- paste(
    readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"
  )
  text <- tolower(text)
  sum(vapply(
    forbidden_browser_tokens,
    function(token) grepl(tolower(token), text, fixed = TRUE),
    logical(1)
  ))
}
forbidden_count_e2 <- count_forbidden_tokens(E2_HTML_PATH)
forbidden_count_compare <- count_forbidden_tokens(COMPARE_HTML_PATH)
privacy_qa <- tibble::tribble(
  ~check_id, ~expected, ~observed, ~passed, ~note,
  "provider_attribute_columns_in_widget_input", "0",
  as.character(length(names(sf::st_drop_geometry(provider_points)))),
  length(names(sf::st_drop_geometry(provider_points))) == 0L,
  "Provider layer receives geometry only and has no popup or tooltip.",
  "forbidden_field_tokens_e2_html", "0",
  as.character(forbidden_count_e2),
  forbidden_count_e2 == 0L,
  paste(forbidden_browser_tokens, collapse = "|"),
  "forbidden_field_tokens_compare_html", "0",
  as.character(forbidden_count_compare),
  forbidden_count_compare == 0L,
  paste(forbidden_browser_tokens, collapse = "|"),
  "child_or_household_microdata_inputs", "0", "0", TRUE,
  "Inputs are canonical tract aggregates, county aggregates, and licensed-provider geometry.",
  "stale_temporary_dependency_directories", "0",
  as.character(length(c(
    Sys.glob(paste0(E2_HTML_PATH, ".tmp-*_files")),
    Sys.glob(paste0(COMPARE_HTML_PATH, ".tmp-*_files"))
  ))),
  length(c(
    Sys.glob(paste0(E2_HTML_PATH, ".tmp-*_files")),
    Sys.glob(paste0(COMPARE_HTML_PATH, ".tmp-*_files"))
  )) == 0L,
  "Self-contained serialization must not leave temporary dependency directories."
)
stop_unless(all(privacy_qa$passed),
            "At least one Leaflet privacy-minimization gate failed.")

scan_e2 <- external_dependency_scan(E2_HTML_PATH)
scan_compare <- external_dependency_scan(COMPARE_HTML_PATH)
stop_unless(
  scan_e2$n_external_tag_references == 0L &&
    scan_e2$n_external_css_urls == 0L && !scan_e2$sidecar_exists &&
    scan_compare$n_external_tag_references == 0L &&
    scan_compare$n_external_css_urls == 0L && !scan_compare$sidecar_exists,
  "Self-containment scan found a remote dependency or sidecar directory."
)

chrome_path <- CHROME_CANDIDATES[
  nzchar(CHROME_CANDIDATES) & file.exists(CHROME_CANDIDATES)
][1L]
stop_unless(length(chrome_path) == 1L && !is.na(chrome_path),
            "A local Chrome/Chromium binary is required for render QA.")

expected_e2_groups <- c(
  "E2SFCA classification" = EXPECTED_TRACTS,
  "County context" = EXPECTED_COUNTIES,
  "Licensed provider locations" = EXPECTED_PROVIDERS
)
expected_compare_groups <- c(
  "PPR classification" = EXPECTED_TRACTS,
  "2SFCA classification" = EXPECTED_TRACTS,
  "E2SFCA classification" = EXPECTED_TRACTS,
  "County context" = EXPECTED_COUNTIES,
  "Licensed provider locations" = EXPECTED_PROVIDERS
)
render_e2 <- render_check(E2_HTML_PATH, expected_e2_groups, chrome_path)
render_compare <- render_check(
  COMPARE_HTML_PATH, expected_compare_groups, chrome_path
)

make_render_row <- function(map_id, path, scan, render) {
  tibble::tibble(
    map_id = map_id,
    file = basename(path),
    file_bytes = as.numeric(file.info(path)$size),
    html_sha256 = digest::digest(file = path, algo = "sha256"),
    html_ready_state = as.character(render$ready),
    widget_initialized = isTRUE(render$hasWidget),
    leaflet_map_initialized = isTRUE(render$hasMap),
    viewport_width = as.numeric(render$width),
    viewport_height = as.numeric(render$height),
    layer_control_count = as.integer(render$layerControls),
    legend_count = as.integer(render$legends),
    expected_group_counts = render$expected_group_counts,
    observed_group_counts = render$observed_group_counts,
    group_counts_match = isTRUE(render$group_counts_match),
    javascript_error_count = length(render$renderErrors),
    remote_runtime_resource_count = length(render$remoteResources),
    external_tag_reference_count = scan$n_external_tag_references,
    external_css_url_count = scan$n_external_css_urls,
    sidecar_directory_exists = scan$sidecar_exists,
    screenshot_bytes_approx = as.numeric(render$screenshot_bytes_approx),
    self_contained_passed =
      scan$n_external_tag_references == 0L &&
      scan$n_external_css_urls == 0L && !scan$sidecar_exists &&
      length(render$remoteResources) == 0L,
    render_passed =
      identical(render$ready, "complete") && isTRUE(render$hasWidget) &&
      isTRUE(render$hasMap) && render$width > 0 && render$height > 0 &&
      render$layerControls >= 1L && render$legends >= 1L &&
      isTRUE(render$group_counts_match) &&
      length(render$renderErrors) == 0L &&
      render$screenshot_bytes_approx > 10000
  )
}
render_qa <- dplyr::bind_rows(
  make_render_row("e2sfca", E2_HTML_PATH, scan_e2, render_e2),
  make_render_row(
    "method_compare", COMPARE_HTML_PATH, scan_compare, render_compare
  )
)
stop_unless(all(render_qa$self_contained_passed),
            "At least one map failed self-containment QA.")
if (!all(render_qa$render_passed)) print(render_qa, width = Inf)
stop_unless(all(render_qa$render_passed),
            "At least one map failed headless-browser render QA.")

metadata <- tibble::tribble(
  ~item, ~value,
  "classification_source", basename(CLASSIFIED_PATH),
  "master_tract_source", basename(MASTER_PATH),
  "provider_source", basename(PROVIDER_PATH),
  "county_profile_source", basename(COUNTY_PROFILE_PATH),
  "classification_source_sha256", digest::digest(
    file = CLASSIFIED_PATH, algo = "sha256"
  ),
  "master_tract_source_sha256", digest::digest(
    file = MASTER_PATH, algo = "sha256"
  ),
  "provider_source_sha256", digest::digest(
    file = PROVIDER_PATH, algo = "sha256"
  ),
  "county_profile_source_sha256", digest::digest(
    file = COUNTY_PROFILE_PATH, algo = "sha256"
  ),
  "tract_crs_input", as.character(EXPECTED_EPSG),
  "map_crs", as.character(MAP_EPSG),
  "tract_simplification_meters", as.character(SIMPLIFY_TRACT_METERS),
  "county_simplification_meters", as.character(SIMPLIFY_COUNTY_METERS),
  "palette", paste(
    paste(names(P01_MAP_CLASS_COLORS), P01_MAP_CLASS_COLORS, sep = "="),
    collapse = "|"
  ),
  "provider_browser_fields", "geometry only; no popup or identifier",
  "popup_scope", "public tract/county aggregates only",
  "remote_basemap", "none",
  "self_contained", "true",
  "render_browser", chrome_path,
  "R_version", R.version.string,
  "leaflet_version", as.character(utils::packageVersion("leaflet")),
  "htmlwidgets_version", as.character(utils::packageVersion("htmlwidgets")),
  "sf_version", as.character(utils::packageVersion("sf")),
  "seed", as.character(SEED),
  "inference_note", "Visualization only; stored classifications are not recalculated"
)

atomic_write_csv(classification_qa, CLASSIFICATION_QA_PATH)
atomic_write_csv(render_qa, RENDER_QA_PATH)
atomic_write_csv(metadata, METADATA_PATH)
atomic_write_csv(privacy_qa, PRIVACY_QA_PATH)

cat(sprintf(
  paste0(
    "Step 6.1 complete: E2SFCA HTML %.2f MiB; comparison HTML %.2f MiB; ",
    "classification mismatches=%d; render/self-containment checks=%d/%d passed.\n"
  ),
  file.info(E2_HTML_PATH)$size / 1024^2,
  file.info(COMPARE_HTML_PATH)$size / 1024^2,
  sum(classification_qa$n_classification_mismatches),
  sum(render_qa$render_passed & render_qa$self_contained_passed),
  nrow(render_qa)
))
