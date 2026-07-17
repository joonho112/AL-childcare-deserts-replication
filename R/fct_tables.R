# Descriptive-table components: weighted summaries and deterministic rendering.
#
# WHAT: The presentation and QA layer for the paper's tables -- weighted means
#       and shares, a compact numeric distribution, value formatters (counts,
#       decimals, percents, CIs), gt styling, atomic CSV/HTML/LaTeX writers,
#       SHA-256 hashing, and a numeric-integrity audit.
# WHY:  Assembles Table 1 (and the other descriptive tables) reproducibly, so
#       every displayed number can be traced back to and re-derived from its
#       source value.
# KEY:  These functions are deliberately confined to presentation and QA -- they
#       never recompute an accessibility score, desert classification, or model.
#       Writes are atomic (temp file then rename) so an interrupted run cannot
#       leave a half-written table, and p01_table_numeric_audit() flags any
#       displayed value that does not match its formatted source.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Weighted mean guarded to finite values with positive finite weights.
weighted_mean_safe <- function(x, weight) {
  keep <- is.finite(x) & is.finite(weight) & weight > 0
  if (!any(keep)) return(NA_real_)
  sum(x[keep] * weight[keep]) / sum(weight[keep])
}

# Weighted proportion of a 0/1 (or logical) indicator, with the same guards.
weighted_share_safe <- function(indicator, weight) {
  keep <- !is.na(indicator) & is.finite(weight) & weight > 0
  if (!any(keep)) return(NA_real_)
  sum(as.numeric(indicator[keep]) * weight[keep]) / sum(weight[keep])
}

# Compact finite-safe distribution: n, mean, SD, min, quartiles, and max.
numeric_distribution <- function(x) {
  finite <- x[is.finite(x)]
  if (length(finite) == 0L) {
    return(tibble::tibble(
      n_total = length(x), n_defined = 0L, n_missing = sum(is.na(x)),
      mean = NA_real_, sd = NA_real_, min = NA_real_, p25 = NA_real_,
      median = NA_real_, p75 = NA_real_, max = NA_real_
    ))
  }
  q <- stats::quantile(finite, c(0.25, 0.50, 0.75), names = FALSE)
  tibble::tibble(
    n_total = length(x),
    n_defined = length(finite),
    n_missing = sum(!is.finite(x)),
    mean = mean(finite),
    sd = if (length(finite) > 1L) stats::sd(finite) else NA_real_,
    min = min(finite),
    p25 = q[[1L]],
    median = q[[2L]],
    p75 = q[[3L]],
    max = max(finite)
  )
}

strip_county_suffix <- function(x) {
  sub(" County$", "", as.character(x))
}

# Assemble one typed row of the descriptive table: panel, measure, unit,
# weighting, the overall / urban / rural values, and a denominator note.
make_metric_row <- function(panel, row_order, measure, unit, weighting,
                            overall, urban = NA_real_, rural = NA_real_,
                            denominator_note = "") {
  tibble::tibble(
    panel = as.character(panel),
    row_order = as.integer(row_order),
    measure = as.character(measure),
    unit = as.character(unit),
    weighting = as.character(weighting),
    overall = as.numeric(overall),
    urban = as.numeric(urban),
    rural = as.numeric(rural),
    denominator_note = as.character(denominator_note)
  )
}

# Publication-table helpers -------------------------------------------------

# The functions below are deliberately limited to presentation and QA. They
# never recompute an accessibility score, desert classification, or model.

p01_table_stop_unless <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
  invisible(TRUE)
}

# Value formatters for the tables. Each returns an em dash (—) for any
# non-finite input; the integer / decimal / percent variants differ only in
# rounding and suffix, and integers use a thousands separator.
p01_table_format_integer <- function(x) {
  ifelse(
    is.finite(x),
    formatC(round(x), format = "f", digits = 0L, big.mark = ","),
    "\u2014"
  )
}

p01_table_format_decimal <- function(x, digits = 3L) {
  ifelse(
    is.finite(x),
    formatC(x, format = "f", digits = digits, big.mark = ","),
    "\u2014"
  )
}

# Input is a proportion in [0, 1]; multiplied by 100 and suffixed with "%".
p01_table_format_proportion <- function(x, digits = 1L) {
  ifelse(
    is.finite(x),
    paste0(formatC(100 * x, format = "f", digits = digits), "%"),
    "\u2014"
  )
}

# Input is already on a percent scale (0-100); only suffixed with "%".
p01_table_format_percent_value <- function(x, digits = 1L) {
  ifelse(
    is.finite(x),
    paste0(formatC(x, format = "f", digits = digits), "%"),
    "\u2014"
  )
}

p01_table_format_ci <- function(low, high, digits = 3L) {
  ifelse(
    is.finite(low) & is.finite(high),
    paste0(
      "[", p01_table_format_decimal(low, digits), ", ",
      p01_table_format_decimal(high, digits), "]"
    ),
    "\u2014"
  )
}

p01_table_format_estimate_ci <- function(estimate, low, high, digits = 3L) {
  ifelse(
    is.finite(estimate) & is.finite(low) & is.finite(high),
    paste0(
      p01_table_format_decimal(estimate, digits), " ",
      p01_table_format_ci(low, high, digits)
    ),
    "\u2014"
  )
}

p01_table_format_estimate_se <- function(estimate, std_error, digits = 3L) {
  ifelse(
    is.finite(estimate) & is.finite(std_error),
    paste0(
      p01_table_format_decimal(estimate, digits), " (",
      p01_table_format_decimal(std_error, digits), ")"
    ),
    "\u2014"
  )
}

# Dispatch formatting by a value's unit label (counts as integers, slots-per-
# child as decimals, proportions as percents); an unrecognized unit is a stop.
p01_table_format_by_unit <- function(value, unit) {
  if (length(value) != length(unit)) {
    stop("value and unit must have the same length.", call. = FALSE)
  }
  output <- rep("\u2014", length(value))
  count_units <- unit %in% c("count", "providers", "slots", "children")
  decimal_units <- unit == "slots per child"
  proportion_units <- unit == "proportion"
  output[count_units] <- p01_table_format_integer(value[count_units])
  output[decimal_units] <- p01_table_format_decimal(value[decimal_units], 3L)
  output[proportion_units] <- p01_table_format_proportion(
    value[proportion_units], 1L
  )
  unknown <- !(count_units | decimal_units | proportion_units)
  if (any(unknown)) {
    stop(
      "Unsupported descriptive-table unit(s): ",
      paste(unique(unit[unknown]), collapse = ", "),
      call. = FALSE
    )
  }
  output
}

# Map a unit code to its human-readable column label; unknown units stop.
p01_table_unit_label <- function(unit) {
  labels <- c(
    count = "Count",
    providers = "Providers",
    slots = "Licensed day slots",
    children = "Children under age 5",
    `slots per child` = "Slots per child",
    proportion = "Percent"
  )
  output <- unname(labels[unit])
  if (anyNA(output)) {
    stop("Unsupported unit label encountered.", call. = FALSE)
  }
  output
}

p01_table_style <- function(table, font_size = 9, longtable = FALSE) {
  table |>
    gt::opt_row_striping() |>
    gt::tab_options(
      table.width = gt::pct(100),
      table.layout = "auto",
      table.font.names = c("Arial", "Helvetica", "sans-serif"),
      table.font.size = gt::px(font_size),
      heading.title.font.size = gt::px(font_size + 3),
      heading.title.font.weight = "bold",
      heading.subtitle.font.size = gt::px(font_size),
      column_labels.font.weight = "bold",
      column_labels.background.color = "#E8EEF4",
      row_group.background.color = "#F4F6F8",
      row_group.font.weight = "bold",
      table_body.hlines.color = "#D9D9D9",
      source_notes.font.size = gt::px(max(7, font_size - 2)),
      container.overflow.x = TRUE,
      latex.use_longtable = longtable,
      latex.header_repeat = longtable,
      page.orientation = if (longtable) "landscape" else "portrait"
    )
}

# Write a CSV atomically: fill a temp file in the target directory, then rename
# over the destination, so an interrupted run never leaves a partial table.
p01_table_atomic_csv <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(
    pattern = paste0(".", basename(path), "-"),
    tmpdir = dirname(path), fileext = ".tmp"
  )
  on.exit(unlink(temporary, force = TRUE), add = TRUE)
  readr::write_csv(data, temporary, na = "")
  if (!file.rename(temporary, path)) {
    stop("Could not atomically replace ", path, call. = FALSE)
  }
  invisible(path)
}

# Render a gt table to paired HTML and LaTeX files atomically, validating that
# each output is non-empty before the rename. table_id must be T1 through T6.
p01_table_render_pair <- function(table, table_id, output_directory) {
  if (!grepl("^T[1-6]$", table_id)) {
    stop("table_id must be T1 through T6.", call. = FALSE)
  }
  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  final_paths <- file.path(
    output_directory,
    paste0(table_id, c(".html", ".tex"))
  )
  temporary_paths <- c(
    tempfile(paste0(".", table_id, "-"), output_directory, ".html"),
    tempfile(paste0(".", table_id, "-"), output_directory, ".tex")
  )
  on.exit(unlink(temporary_paths, force = TRUE), add = TRUE)
  html_fragment <- as.character(gt::as_raw_html(table, inline_css = TRUE))
  html_document <- c(
    "<!DOCTYPE html>",
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", table_id, "</title>"),
    "</head>",
    "<body>",
    html_fragment,
    "</body>",
    "</html>"
  )
  writeLines(html_document, temporary_paths[[1L]], useBytes = TRUE)
  writeLines(
    as.character(gt::as_latex(table)), temporary_paths[[2L]], useBytes = TRUE
  )
  if (!all(file.exists(temporary_paths)) ||
      any(file.info(temporary_paths)$size <= 0)) {
    stop("Table rendering returned a missing or empty file: ", table_id,
         call. = FALSE)
  }
  for (index in seq_along(final_paths)) {
    if (!file.rename(temporary_paths[[index]], final_paths[[index]])) {
      stop("Could not atomically replace ", final_paths[[index]], call. = FALSE)
    }
  }
  final_paths
}

# SHA-256 of a file, recorded for provenance / reproducibility manifests.
p01_table_sha256 <- function(path) {
  unname(digest::digest(path, algo = "sha256", file = TRUE))
}

# Numeric-integrity gate: for each displayed cell, record its source value and
# whether the displayed string matches the expected formatting of that source
# (source_format_match). Field lengths must be scalar or a common length.
p01_table_numeric_audit <- function(
    table_id, row_id, column, source_locator, source_value, display_value,
    expected_display, format_rule) {
  lengths <- c(
    length(table_id), length(row_id), length(column), length(source_locator),
    length(source_value), length(display_value), length(expected_display),
    length(format_rule)
  )
  maximum_length <- max(lengths)
  if (!all(lengths %in% c(1L, maximum_length))) {
    stop("Numeric-audit fields cannot be recycled safely.", call. = FALSE)
  }
  display_value <- rep(as.character(display_value), length.out = maximum_length)
  expected_display <- rep(
    as.character(expected_display), length.out = maximum_length
  )
  tibble::tibble(
    table_id = as.character(table_id),
    row_id = as.character(row_id),
    column = as.character(column),
    source_locator = as.character(source_locator),
    source_value = as.character(source_value),
    display_value = as.character(display_value),
    expected_display = as.character(expected_display),
    format_rule = as.character(format_rule),
    source_format_match = display_value == expected_display
  )
}

# Look up exactly one "key number" by name from the key_numbers table, erroring
# if the key is missing or duplicated -- a guard against silent mis-wiring.
p01_table_key_value <- function(key_numbers, key) {
  values <- key_numbers$value[key_numbers$key == key]
  if (length(values) != 1L) {
    stop("Missing or duplicated key number: ", key, call. = FALSE)
  }
  as.numeric(values)
}
