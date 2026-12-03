#' Wedge chart geometry for the full time series
#'
#' Stacks the wedges between the reference and scenario emissions in every year.
#' Reductions hang down from the reference line and reach the scenario line.
#' Increases in emissions stack upward from the reference line, so in years with
#' increases the reductions extend below the scenario line by the same amount:
#' reductions minus increases always equal the gap between the two lines.
#'
#' @param wedges A `gcam_wedges` object from [compute_wedges()].
#' @param base_year First year shown. `NULL` uses 2015, or the earliest available.
#' @return A list with `ribbons` (one row per wedge, year and direction), `lines`
#'   (reference and scenario totals) and `order` (wedges from top to bottom).
#' @export
wedge_series_data <- function(wedges, base_year = NULL) {
  years <- sort(unique(wedges$wedges$year))
  if (is.null(base_year)) base_year <- if (2015 %in% years) 2015 else min(years)
  if (!base_year %in% years) {
    stop("Base year ", base_year, " is not available. Choose from: ", paste(years, collapse = ", "), call. = FALSE)
  }
  years <- years[years >= base_year]
  if (length(years) < 2) stop("A wedge chart needs at least two years.", call. = FALSE)

  data <- wedges$wedges[wedges$wedges$year %in% years, ]
  # Top-to-bottom order: Power first and CDR last, as in the waterfall.
  order <- unique(data[order(data$group), c("group", "wedge")])
  order$key <- paste(order$group, order$wedge, sep = " | ")
  data$key <- paste(data$group, data$wedge, sep = " | ")

  totals <- wedges$totals
  reference_total <- function(y) totals$total[totals$role == "reference" & totals$year == y]

  # Everything is measured from the selected reference: reductions go down from
  # its line (Power first, CDR last) and increases go up from it.
  rows <- list()
  for (y in years) {
    down <- reference_total(y)
    up <- down
    for (key in order$key) {
      value <- sum(data$abatement[data$year == y & data$key == key])
      gain <- max(value, 0)
      loss <- -min(value, 0)
      rows[[length(rows) + 1]] <- data.frame(year = y, key = key, side = c("reduction", "increase"),
                                             ymin = c(down - gain, up), ymax = c(down, up + loss))
      down <- down - gain
      up <- up + loss
    }
  }
  ribbons <- do.call(rbind, rows)
  ribbons$group <- order$group[match(ribbons$key, order$key)]
  ribbons$wedge <- order$wedge[match(ribbons$key, order$key)]

  lines <- totals[totals$year %in% years, c("year", "role", "total")]
  list(ribbons = dplyr::as_tibble(ribbons), lines = dplyr::as_tibble(lines),
       order = dplyr::as_tibble(order), years = years)
}

#' Plot the abatement wedges over time
#'
#' Shows the reference and scenario emissions as lines, with the wedges that
#' explain the gap stacked between them for every year.
#'
#' @param wedges A `gcam_wedges` object from [compute_wedges()].
#' @param base_year First year shown. `NULL` uses 2015, or the earliest available.
#' @param title Chart title. `NULL` builds one from the scenario names.
#' @param min_value Wedges that never reach this size (MtCO2e) are left out of the
#'   legend. They stay in the chart and in [wedge_table()].
#' @inheritParams plot_waterfall
#' @return A ggplot object.
#' @export
plot_wedges <- function(wedges, base_year = NULL, title = NULL, min_value = 0.5,
                        colours = NULL, labels = NULL, subtitle = NULL, text_size = 1) {
  colours <- .resolve_colours(colours)
  ts <- text_size
  data <- wedge_series_data(wedges, base_year)
  ribbons <- data$ribbons
  order <- data$order
  years <- data$years

  # Colours: the sector colour, shaded per wedge, matching the waterfall chart.
  order$fill <- NA_character_
  for (group in unique(order$group)) {
    rows <- which(order$group == group)
    order$fill[rows] <- .wedge_shades(colours[[as.character(group)]], length(rows))
  }
  ribbons$fill <- order$fill[match(ribbons$key, order$key)]
  increase <- ribbons$side == "increase"
  ribbons$fill[increase] <- vapply(ribbons$fill[increase], function(f) .wedge_shades_mix(f, 0.45), character(1))

  size <- vapply(order$key, function(k) max(abs(wedges$wedges$abatement[
    paste(wedges$wedges$group, wedges$wedges$wedge, sep = " | ") == k & wedges$wedges$year %in% years])), numeric(1))
  legend_rows <- order[size >= min_value, ]

  ymax <- max(ribbons$ymax, data$lines$total)
  ymin <- min(ribbons$ymin, data$lines$total, 0)
  span <- ymax - ymin
  first <- min(years)
  last <- max(years)
  xspan <- last - first

  # The legend is drawn inside the plot area, to the right of the last year, so it
  # can group wedges by sector with brackets.
  x_label <- last + xspan * 0.13
  x_bracket <- last + xspan * 0.145
  x_swatch <- last + xspan * 0.175
  x_text <- last + xspan * 0.205
  step <- span * 0.034 * ts
  gap <- step * 0.45
  y <- ymax
  legend <- list()
  brackets <- list()
  for (group in unique(legend_rows$group)) {
    rows <- legend_rows[legend_rows$group == group, ]
    top <- y
    for (i in seq_len(nrow(rows))) {
      legend[[length(legend) + 1]] <- data.frame(y = y, label = .relabel(rows$wedge[i], labels), fill = rows$fill[i])
      y <- y - step
    }
    bottom <- y + step
    # A sector with a single wedge needs no bracket: its wedge name says enough.
    if (nrow(rows) > 1) {
      brackets[[length(brackets) + 1]] <- data.frame(group = .relabel(group, labels), top = top, bottom = bottom)
    }
    y <- y - gap
  }
  legend <- do.call(rbind, legend)
  brackets <- do.call(rbind, brackets)
  if (is.null(brackets)) brackets <- data.frame(group = character(0), top = numeric(0), bottom = numeric(0))
  brackets$mid <- (brackets$top + brackets$bottom) / 2
  tick <- xspan * 0.008
  line_keys <- data.frame(y = y - step * c(0.6, 1.6),
                          label = c(wedges$meta$reference, wedges$meta$scenario),
                          colour = c("#323F4B", "#1B7F4D"))

  increases <- any(ribbons$side == "increase" & ribbons$ymax - ribbons$ymin > 1e-9)
  increase_edge <- if (increases) {
    edge <- stats::aggregate(ymax ~ year, ribbons[increase, ], max)
    data.frame(year = edge$year, y = edge$ymax)
  } else {
    data.frame(year = numeric(0), y = numeric(0))
  }
  if (is.null(subtitle)) {
    subtitle <- sprintf("%s. MtCO2e. Wedges are measured from the reference line down to the scenario.",
                        wedges$meta$region)
  }
  if (isFALSE(subtitle) || identical(subtitle, "")) subtitle <- NULL
  caption <- if (increases) {
    paste0("Lighter areas above the reference line, under the dashed edge, are increases in emissions. ",
           "Reductions reach below the scenario line by the same amount.")
  } else {
    NULL
  }
  if (is.null(title)) title <- sprintf("%s vs %s, %d to %d", wedges$meta$reference, wedges$meta$scenario, first, last)

  breaks <- scales::breaks_pretty(6)(c(ymin, ymax))
  breaks <- breaks[breaks >= ymin & breaks <= ymax]
  grid <- data.frame(y = breaks)

  ggplot2::ggplot() +
    ggplot2::geom_segment(data = grid, ggplot2::aes(x = first, xend = last, y = .data$y, yend = .data$y),
                          colour = "#E4E7EB", linewidth = 0.3) +
    ggplot2::geom_ribbon(data = ribbons,
                         ggplot2::aes(x = .data$year, ymin = .data$ymin, ymax = .data$ymax,
                                      group = interaction(.data$key, .data$side), fill = I(.data$fill)),
                         colour = NA) +
    # Dashed edge on top of the increases, when there are any.
    ggplot2::geom_line(data = increase_edge, ggplot2::aes(x = .data$year, y = .data$y),
                       colour = "#323F4B", linetype = "22", linewidth = 0.35) +
    ggplot2::geom_line(data = data$lines[data$lines$role == "reference", ],
                       ggplot2::aes(x = .data$year, y = .data$total), colour = "#323F4B", linewidth = 0.7) +
    ggplot2::geom_line(data = data$lines[data$lines$role == "scenario", ],
                       ggplot2::aes(x = .data$year, y = .data$total), colour = "#1B7F4D", linewidth = 0.9) +
    ggplot2::annotate("segment", x = first, xend = last, y = 0, yend = 0, colour = "#52606D", linewidth = 0.35) +
    # Legend
    ggplot2::geom_tile(data = legend, ggplot2::aes(x = x_swatch, y = .data$y, fill = I(.data$fill)),
                       width = xspan * 0.035, height = step * 0.78) +
    ggplot2::geom_text(data = legend, ggplot2::aes(x = x_text, y = .data$y, label = .data$label),
                       hjust = 0, size = 3 * ts, colour = "#1F2933") +
    ggplot2::geom_segment(data = brackets, ggplot2::aes(x = x_bracket, xend = x_bracket,
                                                        y = .data$top + step * 0.35, yend = .data$bottom - step * 0.35),
                          colour = "#323F4B", linewidth = 0.4) +
    ggplot2::geom_segment(data = brackets, ggplot2::aes(x = x_bracket, xend = x_bracket + tick,
                                                        y = .data$top + step * 0.35, yend = .data$top + step * 0.35),
                          colour = "#323F4B", linewidth = 0.4) +
    ggplot2::geom_segment(data = brackets, ggplot2::aes(x = x_bracket, xend = x_bracket + tick,
                                                        y = .data$bottom - step * 0.35, yend = .data$bottom - step * 0.35),
                          colour = "#323F4B", linewidth = 0.4) +
    ggplot2::geom_segment(data = brackets, ggplot2::aes(x = x_bracket - tick, xend = x_bracket,
                                                        y = .data$mid, yend = .data$mid),
                          colour = "#323F4B", linewidth = 0.4) +
    ggplot2::geom_text(data = brackets, ggplot2::aes(x = x_label, y = .data$mid, label = .data$group),
                       hjust = 1, size = 3.1 * ts, colour = "#1F2933") +
    ggplot2::geom_segment(data = line_keys, ggplot2::aes(x = x_swatch - xspan * 0.018, xend = x_swatch + xspan * 0.018,
                                                         y = .data$y, yend = .data$y, colour = I(.data$colour)),
                          linewidth = 0.9) +
    ggplot2::geom_text(data = line_keys, ggplot2::aes(x = x_text, y = .data$y, label = .data$label),
                       hjust = 0, size = 3 * ts, colour = "#1F2933") +
    ggplot2::scale_x_continuous(breaks = years, expand = ggplot2::expansion(add = c(xspan * 0.02, 0))) +
    ggplot2::scale_y_continuous(breaks = breaks, labels = scales::comma) +
    ggplot2::coord_cartesian(xlim = c(first, last + xspan * 0.52), ylim = c(min(ymin, y - step * 2), ymax), clip = "off") +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption, x = NULL, y = "GHG emissions (MtCO2e)") +
    ggplot2::theme_minimal(base_size = 11 * ts) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.line.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_line(colour = "#7B8794"),
                   axis.text.x = ggplot2::element_text(colour = "#1F2933", size = 9 * ts),
                   plot.title = ggplot2::element_text(face = "bold", size = 14 * ts),
                   plot.subtitle = ggplot2::element_text(colour = "#52606D", size = 9.5 * ts),
                   plot.caption = ggplot2::element_text(colour = "#52606D", size = 8.5 * ts, hjust = 0),
                   plot.caption.position = "plot",
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}
