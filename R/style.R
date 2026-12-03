#' Colour palettes for the charts
#'
#' Each palette gives one colour per chart sector. Wedges within a sector are
#' drawn as shades of that colour. "Total" and "Growth" colour the start and end
#' bars and the reference growth bar of the waterfall.
#'
#' @param name A palette name, or `NULL` for all of them.
#' @return A named character vector of colours, or a list of them.
#' @export
#' @examples
#' names(chart_palettes())
#' chart_palettes("colour-blind")
chart_palettes <- function(name = NULL) {
  palettes <- list(
    default = .group_colours,
    # Okabe-Ito colours, distinguishable with the common forms of colour blindness.
    `colour-blind` = c(Total = "#4A5560", Growth = "#9AA5B1", Power = "#E69F00", Buildings = "#009E73",
                       Industry = "#0072B2", Transport = "#CC79A7", LUC = "#56B4E9",
                       `Other GHGs` = "#D55E00", `Resource Production` = "#8C6D46", CDR = "#7A7A00"),
    greyscale = c(Total = "#3A3A3A", Growth = "#BDBDBD", Power = "#2B2B2B", Buildings = "#5C5C5C",
                  Industry = "#444444", Transport = "#6E6E6E", LUC = "#7F7F7F",
                  `Other GHGs` = "#525252", `Resource Production` = "#8F8F8F", CDR = "#333333"),
    muted = c(Total = "#4A5560", Growth = "#A7B1BB", Power = "#C49A5A", Buildings = "#6FA79C",
              Industry = "#6F8FB8", Transport = "#9483B3", LUC = "#8DAA78",
              `Other GHGs` = "#B07A86", `Resource Production` = "#A08E73", CDR = "#6FAFC2")
  )
  if (is.null(name)) return(palettes)
  if (!name %in% names(palettes)) {
    stop("Unknown palette '", name, "'. Choose from: ", paste(names(palettes), collapse = ", "), call. = FALSE)
  }
  palettes[[name]]
}

# Full set of sector colours from a palette name, or from a named vector that
# overrides some of the default colours.
.resolve_colours <- function(colours = NULL) {
  base <- .group_colours
  if (is.null(colours)) return(base)
  if (is.character(colours) && length(colours) == 1 && is.null(names(colours))) {
    return(chart_palettes(colours))
  }
  unknown <- setdiff(names(colours), names(base))
  if (length(unknown)) {
    stop("Unknown sector(s) in colours: ", paste(unknown, collapse = ", "),
         ". Use: ", paste(names(base), collapse = ", "), call. = FALSE)
  }
  bad <- !vapply(colours, .is_colour, logical(1))
  if (any(bad)) stop("Not a colour: ", paste(colours[bad], collapse = ", "), call. = FALSE)
  base[names(colours)] <- colours
  base
}

.is_colour <- function(x) {
  !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
}

#' Save or load chart colours
#'
#' Saves sector colours to a small CSV file with columns `sector` and `colour`,
#' so the same colours can be reused across charts and reports.
#'
#' @param colours A palette name or a named vector of colours, as accepted by the
#'   `colours` argument of [plot_waterfall()].
#' @param file Path to the CSV file.
#' @return `save_palette()` returns the file path invisibly. `read_palette()`
#'   returns a named vector of colours.
#' @export
#' @examples
#' file <- tempfile(fileext = ".csv")
#' save_palette("colour-blind", file)
#' read_palette(file)
save_palette <- function(colours, file) {
  colours <- .resolve_colours(colours)
  utils::write.csv(data.frame(sector = names(colours), colour = unname(colours)), file, row.names = FALSE)
  invisible(file)
}

#' @rdname save_palette
#' @export
read_palette <- function(file) {
  data <- utils::read.csv(file, stringsAsFactors = FALSE)
  if (!all(c("sector", "colour") %in% names(data))) {
    stop("A palette file needs the columns 'sector' and 'colour'.", call. = FALSE)
  }
  colours <- stats::setNames(trimws(data$colour), trimws(data$sector))
  .resolve_colours(colours)
}

# Display names: any wedge, sector or bar name found in `labels` is replaced.
.relabel <- function(x, labels) {
  if (is.null(labels) || length(labels) == 0) return(as.character(x))
  x <- as.character(x)
  hit <- x %in% names(labels)
  x[hit] <- unname(labels[x[hit]])
  x
}

#' Read wedge and sector renames from text
#'
#' Turns lines such as `Renewables & Turbine Efficiency = Renewables` into the
#' named vector taken by the `labels` argument of the plot functions. Blank lines
#' and lines without `=` are ignored.
#'
#' @param text A character string, or lines of text.
#' @return A named character vector: names are current names, values new ones.
#' @export
#' @examples
#' parse_labels("Renewables & Turbine Efficiency = Renewables\nCDR = Removals")
parse_labels <- function(text) {
  lines <- unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE))
  lines <- lines[grepl("=", lines, fixed = TRUE)]
  if (!length(lines)) return(stats::setNames(character(0), character(0)))
  split <- regexpr("=", lines, fixed = TRUE)
  from <- trimws(substr(lines, 1, split - 1))
  to <- trimws(substr(lines, split + 1, nchar(lines)))
  keep <- nzchar(from) & nzchar(to)
  stats::setNames(to[keep], from[keep])
}

#' Save a chart
#'
#' Saves a chart as PNG, SVG or PDF, chosen from the file extension.
#'
#' @param plot A chart from [plot_waterfall()] or [plot_wedges()].
#' @param file Path ending in `.png`, `.svg` or `.pdf`.
#' @param width,height Size in inches.
#' @param dpi Resolution for PNG files.
#' @return The file path, invisibly.
#' @export
save_chart <- function(plot, file, width = 13, height = 7.5, dpi = 200) {
  format <- tolower(sub("^.*\\.", "", basename(file)))
  device <- switch(format,
    png = "png",
    pdf = "pdf",
    svg = .svg_device(),
    stop("Save as .png, .svg or .pdf.", call. = FALSE)
  )
  ggplot2::ggsave(file, plot, device = device, width = width, height = height, dpi = dpi, bg = "white")
  invisible(file)
}

# svglite gives the cleanest SVG files; base R's Cairo device works where Cairo is
# available. Returns NULL when neither is.
.svg_device <- function() {
  if (requireNamespace("svglite", quietly = TRUE)) return("svg")
  if (.cairo_svg_works()) return(grDevices::svg)
  stop("Saving SVG needs the svglite package: install.packages('svglite')", call. = FALSE)
}

# capabilities("cairo") can say TRUE when the Cairo library still fails to load
# (on macOS without XQuartz, for example), so try drawing a tiny file.
.cairo_svg_works <- function() {
  file <- tempfile(fileext = ".svg")
  on.exit(unlink(file))
  before <- grDevices::dev.cur()
  opened <- tryCatch({
    suppressWarnings(grDevices::svg(file, width = 1, height = 1))
    grDevices::dev.cur() != before
  }, error = function(e) FALSE)
  if (!opened) return(FALSE)
  grDevices::dev.off()
  file.exists(file) && file.size(file) > 0
}
