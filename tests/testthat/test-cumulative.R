test_that("cumulative abatement adds up interpolated annual values", {
  w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
  cum <- cumulative_wedges(w, 2025, 2050)
  expect_s3_class(cum, "gcam_cumulative")
  # Reference minus scenario equals the sum of the wedges.
  expect_equal(cum$totals$total[1] - cum$totals$total[2], sum(cum$wedges$abatement))
  # One wedge by hand: model years every 5 years, linear in between.
  rows <- w$wedges[w$wedges$wedge == "Nuclear", ]
  by_hand <- sum(approx(rows$year, rows$abatement, xout = 2025:2050)$y)
  expect_equal(cum$wedges$abatement[cum$wedges$wedge == "Nuclear"], by_hand)
  expect_error(cumulative_wedges(w, 2050, 2025), "before")
  expect_error(cumulative_wedges(w, 2000, 2050), "within")
})

test_that("the cumulative waterfall closes and has no growth bar", {
  w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
  data <- waterfall_data(cumulative_wedges(w, 2030, 2060))
  expect_lt(abs(data$closure), 1e-6)
  expect_false(any(data$segments$kind == "growth"))
  expect_equal(data$bars$bar[1], "Reference, 2030-2060")
  expect_s3_class(plot_waterfall(cumulative_wedges(w)), "ggplot")
  expect_named(wedge_table(cumulative_wedges(w, 2030, 2060)), c("group", "wedge", "2030-2060"))
})

test_that("sectors are listed with their chart sector and can be moved", {
  p <- example_project()
  sectors <- list_sectors(p)
  expect_equal(sectors$group[sectors$sector == "refining"], "Industry")
  expect_equal(sectors$group[sectors$sector == "airCO2"], "CDR")
  moved <- list_sectors(p, c(refining = "Power"))
  expect_equal(moved$group[moved$sector == "refining"], "Power")
  w <- compute_wedges(p, "Reference", "Deep Mitigation", sector_overrides = c(refining = "Power"))
  expect_lt(max(abs(w$checks$gap)), 1e-8)
  expect_error(compute_wedges(p, "Reference", "Deep Mitigation", sector_overrides = c(refining = "LUC")), "Unknown chart sector")
})
