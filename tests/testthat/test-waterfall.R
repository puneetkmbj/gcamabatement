test_that("floating segments end at start plus the signed changes", {
  stack <- .float_segments(100, c(-10, 5, -20))
  expect_equal(stack$end, 75)
  expect_equal(stack$ymax[2], 105)  # the increase goes up first
  expect_equal(stack$ymax[1], 105)  # reductions come down from the top
  expect_equal(stack$ymin[3], 75)
})

test_that("the waterfall ends exactly at the scenario total", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  d <- waterfall_data(w, 2040, 2015)
  expect_lt(abs(d$closure), 1e-8)
  final <- w$totals$total[w$totals$role == "scenario" & w$totals$year == 2040]
  expect_equal(d$bars$end[nrow(d$bars)], final)
})

test_that("waterfall years are validated", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  expect_error(waterfall_data(w, 2040, 2040), "before the target")
  expect_error(waterfall_data(w, 2099), "not available")
})

test_that("the chart and the wide table build", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  expect_s3_class(plot_waterfall(w, 2040), "ggplot")
  expect_true(all(c("group", "wedge", "2040") %in% names(wedge_table(w))))
})

test_that("an increase in emissions lifts the running level before the sector ends", {
  w <- compute_wedges(fake_project(optional = FALSE), "Base", "Policy")
  d <- waterfall_data(w, 2040, 2015)
  industry <- d$bars[d$bars$bar == "Industry", ]
  expect_gt(industry$end, industry$start)
})

test_that("rises and falls in the same bar do not overlap", {
  segments <- data.frame(x = 3, kind = c("abatement", "increase", "abatement"), value = c(10, -5, 20))
  out <- .assign_columns(segments, half = 0.42)
  expect_true(all(out$xmax[out$kind == "abatement"] <= out$xmin[out$kind == "increase"]))
  # Bars with only one direction keep their full width.
  whole <- .assign_columns(data.frame(x = 1, kind = "abatement", value = 10), half = 0.42)
  expect_equal(whole$xmax - whole$xmin, 0.84)
})

test_that("a negative closing total is drawn below zero", {
  w <- compute_wedges(fake_project(), "Base", "Policy", years = c(2015, 2040))
  w$totals$co2[w$totals$role == "scenario" & w$totals$year == 2040] <- -50
  w$totals$other[w$totals$role == "scenario" & w$totals$year == 2040] <- 20
  d <- waterfall_data(w, 2040, 2015)
  last <- d$segments[d$segments$x == max(d$segments$x), ]
  expect_equal(last$ymin[last$segment == "CO2"], -50)
  expect_equal(last$ymin[last$segment == "Other GHGs"], 0)
})

test_that("wedges hang from the selected reference line in every year", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  d <- wedge_series_data(w)
  for (y in d$years) {
    rows <- d$ribbons[d$ribbons$year == y, ]
    reference <- d$lines$total[d$lines$role == "reference" & d$lines$year == y]
    scenario <- d$lines$total[d$lines$role == "scenario" & d$lines$year == y]
    # Reductions start at the reference line; increases start there too, going up.
    expect_equal(max(c(rows$ymax[rows$side == "reduction"], reference)), reference)
    expect_true(all(rows$ymin[rows$side == "increase"] >= reference - 1e-9))
    # Reductions minus increases equal the gap.
    size <- function(side) sum(rows$ymax[rows$side == side] - rows$ymin[rows$side == side])
    expect_equal(size("reduction") - size("increase"), reference - scenario)
  }
})

test_that("changing the reference moves the wedges with it", {
  p <- example_project()
  for (reference in c("Reference", "Moderate Policy")) {
    w <- compute_wedges(p, reference, "Deep Mitigation")
    d <- wedge_series_data(w)
    rows <- d$ribbons[d$ribbons$year == 2050 & d$ribbons$side == "reduction", ]
    expect_equal(max(rows$ymax), w$totals$total[w$totals$role == "reference" & w$totals$year == 2050])
  }
})

test_that("increases sit above the reference line, reductions below it", {
  w <- compute_wedges(fake_project(optional = FALSE), "Base", "Policy")
  d <- wedge_series_data(w)
  reference <- d$lines$total[d$lines$role == "reference" & d$lines$year == 2040]
  rows <- d$ribbons[d$ribbons$year == 2040, ]
  expect_true(all(rows$ymin[rows$side == "increase"] >= reference - 1e-9))
  expect_true(all(rows$ymax[rows$side == "reduction"] <= reference + 1e-9))
  # Industry rises in this project, so it appears as an increase.
  industry <- rows[rows$group == "Industry" & rows$side == "increase", ]
  expect_gt(sum(industry$ymax - industry$ymin), 0)
})

test_that("wedge years are validated and both chart types build", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  expect_error(wedge_series_data(w, base_year = 2099), "not available")
  expect_error(wedge_series_data(w, base_year = 2040), "at least two years")
  expect_s3_class(plot_wedges(w), "ggplot")
  expect_equal(length(.wedge_shades("#3B6FB6", 6)), 6)
  expect_equal(length(unique(.wedge_shades("#3B6FB6", 6))), 6)
})
