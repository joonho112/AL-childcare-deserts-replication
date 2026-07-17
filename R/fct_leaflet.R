# Self-contained Leaflet map helpers: classes, popups, layers, HTML shell.
#
# WHAT: Builders for the Step 6.1 interactive maps -- desert-class factors and
#       colors, popup formatters, tract/county/provider layers, a legend, and a
#       standalone HTML shell with an in-page JS error tracker.
# WHY:  Produces the public, self-contained web maps of desert status by method,
#       the study's most legible way to show where the three measures agree and
#       disagree.
# KEY:  Colors reuse the Okabe-Ito palette; "Not reportable" marks tracts
#       excluded from reporting. Two deliberate details: layer IDs are prefixed
#       with the method group so the three method layers coexist (Leaflet shape
#       IDs are global), and the provider layer is geometry-only -- no name,
#       address, phone, capacity, child, or household field is ever serialized
#       into the browser widget. All popup text is HTML-escaped.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Desert-status classes and their Okabe-Ito colors, shared by every map layer.
P01_MAP_CLASS_LEVELS <- c("Desert", "Not desert", "Not reportable")
P01_MAP_CLASS_COLORS <- c(
  "Desert" = "#D55E00",
  "Not desert" = "#0072B2",
  "Not reportable" = "#BDBDBD"
)

# Build the ordered desert-status factor from a desert flag and a reporting-
# eligibility flag: ineligible tracts become "Not reportable". Inputs must be
# aligned logical vectors.
as_map_class <- function(is_desert, reporting_eligible) {
  if (!is.logical(is_desert) || !is.logical(reporting_eligible) ||
      length(is_desert) != length(reporting_eligible) ||
      anyNA(reporting_eligible)) {
    stop("Classification flags must be aligned logical vectors.", call. = FALSE)
  }
  output <- rep("Not reportable", length(is_desert))
  output[reporting_eligible & !is_desert] <- "Not desert"
  output[reporting_eligible & is_desert] <- "Desert"
  factor(output, levels = P01_MAP_CLASS_LEVELS)
}

# Popup value formatters: format finite numbers (with a thousands separator)
# and label any non-finite value "Not reported". The integer variant rounds.
format_map_number <- function(x, digits = 3L) {
  output <- rep("Not reported", length(x))
  finite <- is.finite(x)
  output[finite] <- formatC(
    x[finite], format = "f", digits = digits, big.mark = ","
  )
  output
}

format_map_integer <- function(x) {
  output <- rep("Not reported", length(x))
  finite <- is.finite(x)
  output[finite] <- formatC(
    round(x[finite]), format = "d", big.mark = ","
  )
  output
}

# HTML-escape any text before it is injected into popup markup.
map_html_escape <- function(x) {
  as.character(htmltools::htmlEscape(as.character(x)))
}

# Compose the per-tract popup HTML: method, GEOID, county, under-5 estimate,
# access score, classification, and detailed category. The uncertainty line is
# driven by high_cv_flag (under-5 CV > 40%), tying the display to the MOE
# handling done upstream.
make_tract_popup <- function(
    data, method_label, score_column, category_column, map_class_column) {
  score <- format_map_number(data[[score_column]], digits = 3L)
  category <- map_html_escape(data[[category_column]])
  uncertainty <- ifelse(
    data$high_cv_flag %in% TRUE,
    "High uncertainty (under-5 CV &gt; 40%)",
    "Under-5 CV &le; 40%"
  )
  paste0(
    "<strong>", map_html_escape(method_label), "</strong><br>",
    "Tract: ", map_html_escape(data$GEOID), "<br>",
    "County: ", map_html_escape(data$county_name), "<br>",
    "Under-5 estimate: ", format_map_integer(data$total_under5E), "<br>",
    "Access score: ", score, "<br>",
    "Classification: ", map_html_escape(data[[map_class_column]]), "<br>",
    "Detailed category: ", category, "<br>",
    "<span class='popup-note'>", uncertainty, "</span>"
  )
}

# Compose the county-level popup HTML, including each method's desert-tract rate.
make_county_popup <- function(data) {
  paste0(
    "<strong>", map_html_escape(data$county_name), "</strong><br>",
    "Under-5 estimate: ", format_map_integer(data$total_under5), "<br>",
    "Licensed providers: ", format_map_integer(data$n_providers), "<br>",
    "Licensed day slots: ", format_map_integer(data$total_day_slots), "<br>",
    "PPR desert tracts: ",
    format_map_number(100 * data$desert_rate_eligible_tract_ppr, 1L), "%<br>",
    "2SFCA desert tracts: ",
    format_map_number(100 * data$desert_rate_eligible_tract_2sfca, 1L), "%<br>",
    "E2SFCA desert tracts: ",
    format_map_number(100 * data$desert_rate_eligible_tract_e2sfca, 1L), "%"
  )
}

# Add one method's tract polygons, colored by desert status. See the note below
# on why the layer IDs are prefixed with the group name.
add_classification_layer <- function(
    map, data, method_label, score_column, category_column,
    map_class_column, group) {
  popup <- make_tract_popup(
    data = data,
    method_label = method_label,
    score_column = score_column,
    category_column = category_column,
    map_class_column = map_class_column
  )
  leaflet::addPolygons(
    map,
    data = data,
    # Leaflet's shape layer IDs are global across groups. Prefix the canonical
    # GEOID so the three method layers coexist instead of later methods
    # replacing earlier methods that share the same tract identifier.
    layerId = paste0(group, "::", data$GEOID),
    group = group,
    stroke = TRUE,
    color = "#FFFFFF",
    weight = 0.35,
    opacity = 0.65,
    fillColor = unname(P01_MAP_CLASS_COLORS[
      as.character(data[[map_class_column]])
    ]),
    fillOpacity = 0.82,
    smoothFactor = 0.4,
    popup = popup,
    highlightOptions = leaflet::highlightOptions(
      weight = 1.7, color = "#222222", fillOpacity = 0.95,
      bringToFront = TRUE
    ),
    options = leaflet::pathOptions(pane = "overlayPane")
  )
}

add_county_context <- function(map, counties, group = "County context") {
  leaflet::addPolygons(
    map,
    data = counties,
    layerId = counties$county_fips,
    group = group,
    fill = FALSE,
    color = "#303030",
    weight = 1.15,
    opacity = 0.9,
    popup = make_county_popup(counties),
    options = leaflet::pathOptions(pane = "shadowPane")
  )
}

# Add the licensed-provider point layer. See the note below: this layer is
# geometry-only and carries no identifying provider attributes into the browser.
add_provider_context <- function(
    map, providers, group = "Licensed provider locations") {
  # `providers` is intentionally a geometry-only/minimal object. No facility
  # name, identifier, address, phone, capacity, child, or household field is
  # serialized into the browser widget.
  leaflet::addCircleMarkers(
    map,
    data = providers,
    group = group,
    radius = 2.2,
    stroke = TRUE,
    color = "#3A3A3A",
    weight = 0.45,
    opacity = 0.7,
    fillColor = "#F0E442",
    fillOpacity = 0.72,
    options = leaflet::pathOptions(interactive = FALSE, pane = "markerPane")
  )
}

add_map_legend <- function(map, position = "bottomright") {
  leaflet::addLegend(
    map,
    position = position,
    colors = unname(P01_MAP_CLASS_COLORS[P01_MAP_CLASS_LEVELS]),
    labels = P01_MAP_CLASS_LEVELS,
    title = "Desert status",
    opacity = 0.9
  )
}

# Wrap the map in a self-contained HTML shell: an in-page JavaScript error
# tracker, the CSS, and the title/subtitle control, keeping the widget standalone.
leaflet_shell <- function(map, title, subtitle) {
  error_tracker <- paste0(
    "window.__leafletErrors=[];",
    "window.addEventListener('error',function(e){",
    "window.__leafletErrors.push(String(e.message||e.error||'window error'));",
    "});",
    "window.addEventListener('unhandledrejection',function(e){",
    "window.__leafletErrors.push(String(e.reason||'unhandled rejection'));",
    "});"
  )
  style <- paste0(
    ".leaflet-container{background:#F7F7F7;font-family:-apple-system,",
    "BlinkMacSystemFont,'Segoe UI',sans-serif;}",
    ".map-title{background:rgba(255,255,255,.94);padding:8px 11px;",
    "border-radius:3px;box-shadow:0 1px 5px rgba(0,0,0,.35);",
    "max-width:390px;color:#1F1F1F;}",
    ".map-title strong{font-size:16px;}.map-subtitle{font-size:11px;",
    "line-height:1.35;margin-top:3px;color:#444;}",
    ".leaflet-popup-content{font-size:12px;line-height:1.45;}",
    ".popup-note{color:#555;font-size:10.5px;}",
    ".leaflet-control-layers{font-size:12px;}"
  )
  title_html <- paste0(
    "<div class='map-title'><strong>", map_html_escape(title),
    "</strong><div class='map-subtitle'>", map_html_escape(subtitle),
    "</div></div>"
  )
  map <- leaflet::addControl(map, html = title_html, position = "topleft")
  htmlwidgets::prependContent(
    map,
    htmltools::tags$script(htmltools::HTML(error_tracker)),
    htmltools::tags$style(htmltools::HTML(style))
  )
}
