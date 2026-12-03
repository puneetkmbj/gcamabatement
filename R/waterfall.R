# Stacks signed changes from a starting level. Increases go up first, then
# reductions come down from the top, so the bar ends at start + sum(values).
.float_segments <- function(start, values) {
  order_up <- which(values > 0)
  order_down <- which(values <= 0)
  ymin <- numeric(length(values))
  ymax <- numeric(length(values))
  level <- start
  for (i in order_up) {
    ymin[i] <- level
    ymax[i] <- level + values[i]
    level <- ymax[i]
  }
  for (i in order_down) {
    ymax[i] <- level
    ymin[i] <- level + values[i]
    level <- ymin[i]
  }
  list(ymin = ymin, ymax = ymax, end = level)
}

#' Waterfall geometry for one year or a period
#'
#' @param wedges A `gcam_wedges` object, or a `gcam_cumulative` object from
#'   [cumulative_wedges()] (then `year` and `base_year` are not used).
#' @param year Target year. `NULL` uses the latest year.
#' @param base_year Starting year of the reference bar. `NULL` uses 2015, or the
#'   earliest available year.
#' @return A list with `segments`, `bars` and the two years.
#' @export
waterfall_data <- function(wedges, year = NULL, base_year = NULL) {
  if (inherits(wedges, "gcam_cumulative")) {
    period <- sprintf("%d-%d", wedges$meta$from, wedges$meta$to)
    ref <- wedges$totals[wedges$totals$role == "reference", ]
    final <- wedges$totals[wedges$totals$role == "scenario", ]
    out <- .waterfall_geometry(
      opening = ref, opening_label = sprintf("%s, %s", wedges$meta$reference, period),
      growth = NULL, growth_label = NULL,
      sector_rows = wedges$wedges,
      final = final, final_label = sprintf("%s, %s", wedges$meta$scenario, period))
    out$year <- wedges$meta$to
    out$base_year <- wedges$meta$from
    return(out)
  }

  available <- unique(wedges$wedges$year)
  if (is.null(year)) year <- max(available)
  if (!year %in% available) {
    stop("Year ", year, " is not available. Choose from: ", paste(available, collapse = ", "), call. = FALSE)
  }
  ref_rows <- wedges$totals[wedges$totals$role == "reference", ]
  if (is.null(base_year)) base_year <- if (2015 %in% ref_rows$year) 2015 else min(ref_rows$year)
  if (!base_year %in% ref_rows$year) stop("Base year ", base_year, " is not available.", call. = FALSE)
  if (base_year >= year) stop("The base year must be before the target year.", call. = FALSE)

  base <- ref_rows[ref_rows$year == base_year, ]
  end_ref <- ref_rows[ref_rows$year == year, ]
  final <- wedges$totals[wedges$totals$role == "scenario" & wedges$totals$year == year, ]
  out <- .waterfall_geometry(
    opening = base, opening_label = sprintf("GHG emissions in %d", base_year),
    growth = c(end_ref$co2 - base$co2, end_ref$other - base$other),
    growth_label = sprintf("Reference growth to %d", year),
    sector_rows = wedges$wedges[wedges$wedges$year == year, ],
    final = final, final_label = sprintf("%s in %d", wedges$meta$scenario, year))
  out$year <- year
  out$base_year <- base_year
  out
}

# Bars: an opening total, optional reference growth, one bar per sector, and a
# closing total. `opening` and `final` have co2, other and total.
.waterfall_geometry <- function(opening, opening_label, growth, growth_label, sector_rows, final, final_label) {
  rows <- list()
  bars <- list()
  add <- function(bar, label, group, ymin, ymax, value, kind) {
    rows[[length(rows) + 1]] <<- data.frame(bar = bar, segment = label, group = group,
                                            ymin = ymin, ymax = ymax, value = value, kind = kind)
  }
  labels <- character(0)

  label <- opening_label
  labels <- c(labels, label)
  stack <- .float_segments(0, c(opening$co2, opening$other))
  add(label, "CO2", "Total", stack$ymin[1], stack$ymax[1], opening$co2, "total")
  add(label, "Other GHGs", "Total", stack$ymin[2], stack$ymax[2], opening$other, "total")
  bars[[label]] <- list(start = 0, end = opening$total, change = NA)
  level <- opening$total

  if (!is.null(growth)) {
    label <- growth_label
    labels <- c(labels, label)
    stack <- .float_segments(level, growth)
    add(label, "CO2 growth", "Growth", stack$ymin[1], stack$ymax[1], growth[1], "growth")
    add(label, "Other GHG growth", "Growth", stack$ymin[2], stack$ymax[2], growth[2], "growth")
    bars[[label]] <- list(start = level, end = stack$end, change = sum(growth))
    level <- stack$end
  }

  for (group in levels(sector_rows$group)) {
    part <- sector_rows[sector_rows$group == group, ]
    if (nrow(part) == 0) next
    label <- group
    labels <- c(labels, label)
    stack <- .float_segments(level, -part$abatement)
    for (i in seq_len(nrow(part))) {
      add(label, part$wedge[i], group, stack$ymin[i], stack$ymax[i], part$abatement[i],
          if (part$abatement[i] < 0) "increase" else "abatement")
    }
    bars[[label]] <- list(start = level, end = stack$end, change = -sum(part$abatement))
    level <- stack$end
  }

  label <- final_label
  labels <- c(labels, label)
  positive <- 0
  negative <- 0
  for (item in list(list("CO2", final$co2), list("Other GHGs", final$other))) {
    if (item[[2]] >= 0) {
      add(label, item[[1]], "Total", positive, positive + item[[2]], item[[2]], "total")
      positive <- positive + item[[2]]
    } else {
      add(label, item[[1]], "Total", negative + item[[2]], negative, item[[2]], "total")
      negative <- negative + item[[2]]
    }
  }
  bars[[label]] <- list(start = 0, end = final$total, change = NA)

  segments <- do.call(rbind, rows)
  segments$x <- match(segments$bar, labels)
  bar_table <- data.frame(
    bar = labels, x = seq_along(labels),
    start = vapply(labels, function(l) bars[[l]]$start, numeric(1)),
    end = vapply(labels, function(l) bars[[l]]$end, numeric(1)),
    change = vapply(labels, function(l) as.numeric(bars[[l]]$change), numeric(1)),
    row.names = NULL
  )
  list(segments = dplyr::as_tibble(segments), bars = dplyr::as_tibble(bar_table),
       closure = level - final$total)
}
