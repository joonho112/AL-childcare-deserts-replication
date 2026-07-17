# Publication-figure helpers: palettes, status factors, themes, saving.
#
# WHAT: Shared figure infrastructure -- Okabe-Ito method/status color palettes,
#       fixed factor level orders, ggplot publication and map themes, status-
#       factor constructors, a log1p axis-break helper, and deterministic
#       PDF+PNG figure saving with atomic writes and content hashes.
# WHY:  Produces every P01 figure (F1-F8) with a consistent, accessible, and
#       byte-reproducible look.
# KEY:  Colors come from the Okabe-Ito colorblind-safe palette; as the inline
#       note says, shape, ordering, and direct labels back up color so no
#       inference relies on distinguishing red from green. "Not reportable" is a
#       distinct level for tracts excluded from desert reporting (e.g. no under-5
#       demand). Figure PDFs are normalized through Ghostscript so identical
#       data and code yield identical bytes.
#
# Part of the replication package for JoonHo Lee,
# "Mapping Child Care Deserts in Alabama: A Methodological Comparison."

# Display labels for the three access methods. The color vectors below use the
# Okabe-Ito colorblind-safe palette, and the *_LEVELS vectors fix the factor
# order in which categories appear in every legend.
P01_METHOD_LABELS <- c(
  ppr = "PPR",
  `2sfca` = "2SFCA",
  e2sfca = "E2SFCA"
)

# Okabe-Ito colors. Shape, ordering, and direct labels supplement color in the
# figures; no inference depends on red-versus-green discrimination.
P01_METHOD_COLORS <- c(
  PPR = "#D55E00",
  `2SFCA` = "#0072B2",
  E2SFCA = "#009E73"
)

P01_BINARY_LEVELS <- c("Desert", "Not desert", "Not reportable")
P01_BINARY_COLORS <- c(
  "Desert" = "#D55E00",
  "Not desert" = "#0072B2",
  "Not reportable" = "#BDBDBD"
)

P01_DETAILED_LEVELS <- c(
  "No Access", "Severe Desert", "Desert", "Shortage", "Adequate",
  "Excess Supply", "Not reportable"
)
P01_DETAILED_COLORS <- c(
  "No Access" = "#000000",
  "Severe Desert" = "#CC79A7",
  "Desert" = "#D55E00",
  "Shortage" = "#E69F00",
  "Adequate" = "#0072B2",
  "Excess Supply" = "#009E73",
  "Not reportable" = "#BDBDBD"
)

P01_DISCORDANCE_LEVELS <- c(
  "Agreement: not desert",
  "PPR desert only",
  "E2SFCA desert only",
  "Agreement: desert",
  "Not reportable"
)
P01_DISCORDANCE_COLORS <- c(
  "Agreement: not desert" = "#0072B2",
  "PPR desert only" = "#E69F00",
  "E2SFCA desert only" = "#CC79A7",
  "Agreement: desert" = "#6A3D9A",
  "Not reportable" = "#BDBDBD"
)

p01_publication_theme <- function(base_size = 10, base_family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = base_size * 1.25),
      plot.subtitle = ggplot2::element_text(
        color = "#3F3F3F", margin = ggplot2::margin(b = 7)
      ),
      plot.caption = ggplot2::element_text(
        color = "#555555", size = base_size * 0.78, hjust = 0,
        margin = ggplot2::margin(t = 7)
      ),
      axis.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E8E8E8", linewidth = 0.3),
      legend.title = ggplot2::element_text(face = "bold"),
      legend.key.height = grid::unit(0.42, "cm"),
      strip.text = ggplot2::element_text(face = "bold"),
      strip.background = ggplot2::element_rect(fill = "#F2F2F2", color = NA),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

# Map variant of the publication theme: drops axes, ticks, and grid lines.
p01_map_theme <- function(base_size = 10) {
  p01_publication_theme(base_size = base_size) +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
}

# Guardrail: stop with a clear message if a data frame is missing any required
# column, so a figure never renders from silently incomplete input.
p01_require_columns <- function(data, columns, object_name = deparse(substitute(data))) {
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      object_name, " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Status-factor constructors for the maps. Each builds an ordered factor from a
# desert (or category) field plus an eligibility flag, marking ineligible tracts
# -- e.g. those with no under-5 demand -- as "Not reportable". Lengths must align.
p01_binary_status <- function(is_desert, eligible) {
  if (length(is_desert) != length(eligible) || anyNA(eligible)) {
    stop("Desert and eligibility flags must be aligned.", call. = FALSE)
  }
  status <- rep("Not reportable", length(eligible))
  status[eligible & !is_desert] <- "Not desert"
  status[eligible & is_desert] <- "Desert"
  factor(status, levels = P01_BINARY_LEVELS)
}

p01_detailed_status <- function(category, eligible) {
  if (length(category) != length(eligible) || anyNA(eligible)) {
    stop("Category and eligibility fields must be aligned.", call. = FALSE)
  }
  status <- as.character(category)
  status[!eligible] <- "Not reportable"
  factor(status, levels = P01_DETAILED_LEVELS)
}

# Map the internal discordance group codes to their legend labels; an
# unexpected code is a hard stop.
p01_discordance_status <- function(group) {
  lookup <- c(
    agreement_non_desert = "Agreement: not desert",
    ppr_desert_only = "PPR desert only",
    e2sfca_desert_only = "E2SFCA desert only",
    agreement_desert = "Agreement: desert",
    not_reporting_eligible = "Not reportable"
  )
  output <- unname(lookup[as.character(group)])
  if (anyNA(output)) {
    stop("Unexpected discordance group encountered.", call. = FALSE)
  }
  factor(output, levels = P01_DISCORDANCE_LEVELS)
}

p01_log1p_axis <- function(maximum = 300) {
  # Sparse low-end breaks prevent labels around zero and the 0.33 policy
  # threshold from colliding after the log1p transformation.
  candidates <- c(0, 0.33, 1, 3, 10, 30, 100, 300)
  candidates[candidates <= maximum]
}

# Deterministic figure save: write a vector PDF and a raster PNG, normalize the
# PDF through Ghostscript (see note below) so repeat runs are byte-identical,
# write both atomically, and return md5/sha256 hashes. figure_id must be F1-F8.
p01_save_figure <- function(
    plot, figure_id, directory, width, height, dpi = 300) {
  if (!grepl("^F[1-8]$", figure_id)) {
    stop("figure_id must be F1 through F8.", call. = FALSE)
  }
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  pdf_path <- file.path(directory, paste0(figure_id, ".pdf"))
  png_path <- file.path(directory, paste0(figure_id, ".png"))
  token <- paste0(".tmp-", Sys.getpid(), "-", figure_id)
  pdf_source_tmp <- file.path(directory, paste0(token, "-source.pdf"))
  pdf_tmp <- file.path(directory, paste0(token, ".pdf"))
  png_tmp <- file.path(directory, paste0(token, ".png"))
  on.exit(unlink(c(pdf_source_tmp, pdf_tmp, png_tmp), force = TRUE), add = TRUE)

  ggplot2::ggsave(
    filename = pdf_source_tmp, plot = plot, width = width, height = height,
    units = "in", device = grDevices::pdf, bg = "white",
    limitsize = FALSE
  )
  # R's PDF device writes wall-clock CreationDate/ModDate metadata. Normalize
  # the file with Ghostscript so identical chart data and code produce the same
  # byte-level PDF while retaining vector paths and text.
  ghostscript <- Sys.which("gs")
  if (!nzchar(ghostscript)) {
    stop("Ghostscript is required for deterministic PDF normalization.",
         call. = FALSE)
  }
  ghostscript_status <- system2(
    ghostscript,
    args = c(
      "-q", "-dBATCH", "-dNOPAUSE", "-sDEVICE=pdfwrite",
      "-dOmitInfoDate=true", "-dOmitID=true", "-dOmitXMP=true",
      "-dFastWebView=false",
      shQuote(paste0("-sOutputFile=", pdf_tmp)),
      shQuote(pdf_source_tmp)
    )
  )
  if (!identical(ghostscript_status, 0L) || !file.exists(pdf_tmp)) {
    stop("Ghostscript PDF normalization failed: ", figure_id, call. = FALSE)
  }
  ggplot2::ggsave(
    filename = png_tmp, plot = plot, width = width, height = height,
    units = "in", device = ragg::agg_png, dpi = dpi, bg = "white",
    limitsize = FALSE
  )
  if (!all(file.exists(c(pdf_tmp, png_tmp))) ||
      any(file.info(c(pdf_tmp, png_tmp))$size <= 0)) {
    stop("Figure rendering produced a missing or empty file: ", figure_id,
         call. = FALSE)
  }

  if (!file.rename(pdf_tmp, pdf_path)) {
    stop("Could not atomically replace ", pdf_path, call. = FALSE)
  }
  if (!file.rename(png_tmp, png_path)) {
    stop("Could not atomically replace ", png_path, call. = FALSE)
  }
  data.frame(
    figure_id = figure_id,
    format = c("pdf", "png"),
    path = c(pdf_path, png_path),
    width_in = width,
    height_in = height,
    dpi = c(NA_integer_, as.integer(dpi)),
    file_size_bytes = as.numeric(file.info(c(pdf_path, png_path))$size),
    md5 = unname(tools::md5sum(c(pdf_path, png_path))),
    sha256 = vapply(
      c(pdf_path, png_path), digest::digest, character(1),
      algo = "sha256", file = TRUE
    ),
    stringsAsFactors = FALSE
  )
}

# Write a CSV atomically (temp file then rename) so an interrupted run never
# leaves a partial file.
p01_atomic_write_csv <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary_path <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary_path, force = TRUE), add = TRUE)
  readr::write_csv(data, temporary_path, na = "")
  if (!file.rename(temporary_path, path)) {
    stop("Could not atomically replace ", path, call. = FALSE)
  }
  invisible(path)
}
