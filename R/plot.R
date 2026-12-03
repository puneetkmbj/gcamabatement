.group_colours <- c(
  Total = "#4A5560", Growth = "#9AA5B1", Power = "#D98A1F", Buildings = "#2A9D8F",
  Industry = "#3B6FB6", Transport = "#7B4FB5", LUC = "#6A994E",
  `Other GHGs` = "#B5546A", `Resource Production` = "#8C6D46", CDR = "#17A2C7"
)

# n distinguishable shades of a sector colour, from darker to lighter.
.wedge_shades <- function(base, n) {
  if (n == 1) return(base)
  mix <- function(colour, with, amount) {
    a <- grDevices::col2rgb(colour)
    b <- grDevices::col2rgb(with)
    grDevices::rgb(t(a * (1 - amount) + b * amount), maxColorValue = 255)
  }
  ramp <- grDevices::colorRampPalette(c(mix(base, "#000000", 0.5), base, mix(base, "#FFFFFF", 0.72)))(101)
  # Few shades start near the sector colour; many use the full dark-to-light range.
  start <- max(1, 51 - 12 * (n - 1))
  ramp[round(seq(start, 101, length.out = n))]
}

# A colour mixed with white, for increases drawn next to reductions.
.wedge_shades_mix <- function(colour, amount) {
  a <- grDevices::col2rgb(colour)
  grDevices::rgb(t(a * (1 - amount) + 255 * amount), maxColorValue = 255)
}

# Shades within a bar, one per segment.
.segment_fill <- function(segments, colours = .group_colours) {
  fill <- character(nrow(segments))
  for (bar in unique(segments$bar)) {
    rows <- which(segments$bar == bar)
    fill[rows] <- .wedge_shades(colours[[segments$group[rows[1]]]], length(rows))
  }
  fill
}

.text_on <- function(fill) {
  rgb <- grDevices::col2rgb(fill) / 255
  ifelse(0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ] > 0.6, "#1F2933", "#FFFFFF")
}

.wrap_label <- function(x, width = 14) {
  vapply(lapply(x, strwrap, width = width), paste, character(1), collapse = "\n")
}

# Rounded number with a sign: "+12", "-12", "0".
.signed <- function(x) {
  rounded <- round(x)
  ifelse(rounded == 0, "0", paste0(ifelse(rounded > 0, "+", "-"), scales::comma(abs(rounded), accuracy = 1)))
}

# Wedges too thin to hold a label are listed next to their bar: below it if there
# is room, otherwise above it. Returns one row per list line, and the bar tops.
.layout_lists <- function(listed, bars, floor, line, top_gap) {
  rows <- list()
  bars$label_y <- bars$top
  if (nrow(listed) == 0) return(list(rows = NULL, bars = bars))
  for (i in unique(listed$x)) {
    part <- listed[listed$x == i, ]
    lines <- lengths(strsplit(part$list_label, "\n"))
    bar <- bars[bars$x == i, ]
    bottom <- min(bar$start, bar$end, part$ymin)
    needed <- sum(lines) * line + nrow(part) * line * 0.25
    below <- bottom - floor >= needed + line
    y <- if (below) bottom - line * 0.6 else bar$top + top_gap + needed
    if (!below) bars$label_y[bars$x == i] <- bar$top
    for (j in seq_len(nrow(part))) {
      rows[[length(rows) + 1]] <- data.frame(x = i, y = y, label = part$list_label[j], fill = part$fill[j],
                                             swatch_y = y)
      y <- y - (lines[j] + 0.25) * line
    }
  }
  list(rows = do.call(rbind, rows), bars = bars)
}

# In a bar with both rises and falls, the two overlap vertically: the falls start
# from the top of the rises. Rises therefore get a narrow strip on the right.
.assign_columns <- function(segments, half, strip = 0.2) {
  rises <- segments$kind == "increase" | (segments$kind == "growth" & segments$value > 0)
  segments$xmin <- segments$x - half
  segments$xmax <- segments$x + half
  for (i in unique(segments$x)) {
    rows <- segments$x == i
    if (any(rises[rows]) && any(!rises[rows])) {
      segments$xmin[rows & rises] <- i + half - strip
      segments$xmax[rows & !rises] <- i + half - strip
    }
  }
  segments
}

#' Plot the abatement waterfall
#'
#' @param wedges A `gcam_wedges` object from [compute_wedges()], or a
#'   `gcam_cumulative` object from [cumulative_wedges()] for a waterfall of
#'   cumulative abatement over a period (then `year` and `base_year` are not used).
#' @param year Target year. `NULL` uses the latest year.
#' @param base_year Starting year. `NULL` uses 2015, or the earliest available.
#' @param title Chart title. `NULL` builds one from the scenario names.
#' @param min_value Wedges smaller than this (MtCO2e) are left unlabelled. They
#'   remain in the bar and in [wedge_table()].
#' @param colours A palette name from [chart_palettes()], or a named vector of
#'   colours for some sectors (for example `c(Power = "#E69F00")`); the rest keep
#'   their default colours. `NULL` uses the default palette.
#' @param labels A named vector to rename wedges, sectors or bars on the chart,
#'   such as `c("Renewables & Turbine Efficiency" = "Renewables")`. See
#'   [parse_labels()]. Only the display changes.
#' @param subtitle Subtitle text. `NULL` builds one; `FALSE` or `""` leaves it out.
#' @param text_size Scales all text on the chart, for example `1.2` for slides.
#' @return A ggplot object.
#' @export
plot_waterfall <- function(wedges, year = NULL, base_year = NULL, title = NULL, min_value = 0.5,
                           colours = NULL, labels = NULL, subtitle = NULL, text_size = 1) {
  colours <- .resolve_colours(colours)
  ts <- text_size
  data <- waterfall_data(wedges, year, base_year)
  bars <- data$bars
  segments <- data$segments[abs(data$segments$value) > 1e-9, ]
  segments$fill <- .segment_fill(segments, colours)
  segments$text <- .text_on(segments$fill)
  segments$height <- segments$ymax - segments$ymin
  segments$segment <- .relabel(segments$segment, labels)
  bars$bar <- .relabel(bars$bar, labels)

  span <- max(segments$ymax, 0) - min(segments$ymin, 0)
  line <- span * 0.0235 * ts
  half <- 0.42
  segments <- .assign_columns(segments, half)

  # Reductions and totals show their size; growth and increases show their sign.
  size <- scales::comma(abs(round(segments$value)), accuracy = 1)
  shown <- ifelse(segments$kind == "increase", paste0("+", size),
                  ifelse(segments$kind == "growth", .signed(segments$value),
                         ifelse(segments$kind == "total" & round(segments$value) < 0, paste0("-", size), size)))
  inside_label <- paste0(.wrap_label(segments$segment, round(15 / ts)), "\n", shown)
  inside <- segments$height >= (lengths(strsplit(inside_label, "\n")) + 0.4) * line
  labelled <- abs(segments$value) >= min_value
  segments$inside_label <- inside_label
  segments$list_label <- .wrap_label(paste(segments$segment, shown), round(19 / ts))

  bars$top <- vapply(bars$x, function(i) {
    max(segments$ymax[segments$x == i], bars$start[bars$x == i], bars$end[bars$x == i])
  }, numeric(1))
  bars$top_label <- ifelse(is.na(bars$change), scales::comma(round(bars$end), accuracy = 1), .signed(bars$change))

  floor <- min(segments$ymin, 0)
  layout <- .layout_lists(segments[!inside & labelled, ], bars, floor, line, line * 1.6)
  bars <- layout$bars
  listed <- layout$rows

  connectors <- data.frame(x = bars$x[-nrow(bars)] + half, xend = bars$x[-1] - half,
                           y = bars$end[-nrow(bars)])
  hidden <- sum(!labelled & segments$kind %in% c("abatement", "increase"))
  caption <- if (hidden > 0) sprintf("%d wedge(s) under %s MtCO2e are not labelled.", hidden, format(min_value)) else NULL

  cumulative <- inherits(wedges, "gcam_cumulative")
  if (is.null(title)) {
    title <- if (cumulative) {
      sprintf("%s vs %s, cumulative %d-%d", wedges$meta$reference, wedges$meta$scenario, data$base_year, data$year)
    } else {
      sprintf("%s vs %s in %d", wedges$meta$reference, wedges$meta$scenario, data$year)
    }
  }
  if (is.null(subtitle)) {
    subtitle <- sprintf("%s. %s. Sector bars show the change from the reference; dashed strips are increases in emissions.",
                        wedges$meta$region,
                        if (cumulative) sprintf("Cumulative MtCO2e, %d to %d", data$base_year, data$year) else "MtCO2e")
  }
  if (isFALSE(subtitle) || identical(subtitle, "")) subtitle <- NULL

  plot <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 0, colour = "#52606D", linewidth = 0.4) +
    ggplot2::geom_segment(data = connectors,
                          ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y),
                          colour = "#7B8794", linewidth = 0.35) +
    ggplot2::geom_rect(data = segments,
                       ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                                    ymin = .data$ymin, ymax = .data$ymax, fill = I(.data$fill)),
                       colour = "#FFFFFF", linewidth = 0.25) +
    ggplot2::geom_rect(data = segments[segments$kind == "increase", ],
                       ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                                    ymin = .data$ymin, ymax = .data$ymax),
                       fill = NA, colour = "#323F4B", linetype = "22", linewidth = 0.3) +
    ggplot2::geom_text(data = segments[inside & labelled, ],
                       ggplot2::aes(x = (.data$xmin + .data$xmax) / 2, y = (.data$ymin + .data$ymax) / 2,
                                    label = .data$inside_label, colour = I(.data$text)),
                       size = 2.6 * ts, lineheight = 0.9) +
    ggplot2::geom_text(data = bars, ggplot2::aes(x = .data$x, y = .data$top, label = .data$top_label),
                       vjust = -0.45, size = 3.3 * ts, fontface = "bold", colour = "#1F2933") +
    ggplot2::scale_x_continuous(breaks = bars$x, labels = .wrap_label(bars$bar, round(13 / ts)),
                                expand = ggplot2::expansion(add = 0.55)) +
    ggplot2::scale_y_continuous(labels = scales::comma, expand = ggplot2::expansion(mult = c(0.03, 0.08))) +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption, x = NULL, y = "MtCO2e") +
    ggplot2::theme_minimal(base_size = 11 * ts) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_line(colour = "#E4E7EB", linewidth = 0.3),
                   plot.title = ggplot2::element_text(face = "bold", size = 14 * ts),
                   plot.subtitle = ggplot2::element_text(colour = "#52606D", size = 9.5 * ts),
                   plot.caption = ggplot2::element_text(colour = "#7B8794", size = 8 * ts),
                   axis.text.x = ggplot2::element_text(colour = "#1F2933", size = 9 * ts),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA))

  if (!is.null(listed)) {
    plot <- plot +
      ggplot2::geom_point(data = listed,
                          ggplot2::aes(x = .data$x - half + 0.03, y = .data$swatch_y - line * 0.5, colour = I(.data$fill)),
                          shape = 15, size = 1.9 * ts) +
      ggplot2::geom_text(data = listed,
                         ggplot2::aes(x = .data$x - half + 0.09, y = .data$y, label = .data$label),
                         hjust = 0, vjust = 1, size = 2.35 * ts, lineheight = 0.9, colour = "#323F4B")
  }
  plot
}

#' Create an abatement chart from a project file in one call
#'
#' @param project An rgcam project, or the path to a `.dat` file.
#' @param reference,scenario Scenario names.
#' @param type `"waterfall"` for one target year, `"wedge"` for the full time
#'   series, or `"cumulative"` for a waterfall of abatement added up over
#'   `period`.
#' @param year Target year for a waterfall. `NULL` uses the latest year. Not used
#'   by a wedge chart.
#' @param base_year Starting year. `NULL` uses 2015, or the earliest available.
#' @param period First and last year of a cumulative waterfall, such as
#'   `c(2025, 2050)`. `NULL` uses all model years.
#' @param region Regions to include. `NULL` sums all regions.
#' @param file Optional path to save the chart, ending in `.png`, `.svg` or
#'   `.pdf`. See [save_chart()].
#' @param colours,labels,title,subtitle,text_size Chart appearance, as in
#'   [plot_waterfall()].
#' @param width,height,dpi Size in inches and PNG resolution, used with `file`.
#' @param ... Passed to [compute_wedges()].
#' @return A ggplot object.
#' @export
abatement_chart <- function(project, reference, scenario, type = c("waterfall", "wedge", "cumulative"),
                            year = NULL, base_year = NULL, period = NULL, region = NULL, file = NULL,
                            colours = NULL, labels = NULL, title = NULL, subtitle = NULL, text_size = 1,
                            width = 13, height = 7.5, dpi = 200, ...) {
  type <- match.arg(type)
  wedges <- compute_wedges(project, reference, scenario, region = region, ...)
  style <- list(colours = colours, labels = labels, title = title, subtitle = subtitle, text_size = text_size)
  plot <- switch(type,
    waterfall = do.call(plot_waterfall, c(list(wedges, year = year, base_year = base_year), style)),
    wedge = do.call(plot_wedges, c(list(wedges, base_year = base_year), style)),
    cumulative = do.call(plot_waterfall, c(list(cumulative_wedges(wedges, period[1], period[2])), style))
  )
  if (!is.null(file)) save_chart(plot, file, width = width, height = height, dpi = dpi)
  plot
}
