#' Cumulative abatement over a period
#'
#' Adds up each wedge, and the reference and scenario emissions, over every
#' calendar year of a period. Values between model years are linearly
#' interpolated, so a period from 2025 to 2050 counts 26 years of emissions.
#'
#' @param wedges A `gcam_wedges` object from [compute_wedges()].
#' @param from,to First and last year of the period, both included. `NULL` uses
#'   the first and last model years.
#' @return A `gcam_cumulative` object, a list with `wedges` (group, wedge and
#'   cumulative abatement in MtCO2e), `totals` (cumulative reference and scenario
#'   emissions) and `meta`. Use it with [plot_waterfall()] or [wedge_table()].
#' @export
#' @examples
#' w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
#' cumulative <- cumulative_wedges(w, 2025, 2050)
#' plot_waterfall(cumulative)
cumulative_wedges <- function(wedges, from = NULL, to = NULL) {
  years <- sort(unique(wedges$wedges$year))
  if (is.null(from)) from <- min(years)
  if (is.null(to)) to <- max(years)
  if (from < min(years) || to > max(years)) {
    stop("The period must lie within ", min(years), " to ", max(years), ".", call. = FALSE)
  }
  if (from >= to) stop("The first year must be before the last year.", call. = FALSE)
  annual <- seq(from, to)
  # Sum of linearly interpolated annual values.
  total_over <- function(year, value) sum(stats::approx(year, value, xout = annual)$y)

  data <- wedges$wedges
  keys <- unique(data[, c("group", "wedge")])
  keys$abatement <- vapply(seq_len(nrow(keys)), function(i) {
    rows <- data$group == keys$group[i] & data$wedge == keys$wedge[i]
    total_over(data$year[rows], data$abatement[rows])
  }, numeric(1))

  totals <- do.call(rbind, lapply(c("reference", "scenario"), function(role) {
    rows <- wedges$totals[wedges$totals$role == role, ]
    data.frame(role = role, co2 = total_over(rows$year, rows$co2),
               other = total_over(rows$year, rows$other), total = total_over(rows$year, rows$total))
  }))

  structure(
    list(wedges = dplyr::as_tibble(keys), totals = dplyr::as_tibble(totals),
         notes = wedges$notes, meta = c(wedges$meta, list(from = from, to = to))),
    class = "gcam_cumulative"
  )
}

#' @export
print.gcam_cumulative <- function(x, ...) {
  cat(sprintf("Cumulative abatement: %s vs %s (%s), %d to %d\n", x$meta$reference, x$meta$scenario,
              x$meta$region, x$meta$from, x$meta$to))
  cat(sprintf("Reference %.0f, scenario %.0f, abatement %.0f MtCO2e\n",
              x$totals$total[1], x$totals$total[2], sum(x$wedges$abatement)))
  invisible(x)
}
