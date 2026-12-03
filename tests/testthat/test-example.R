test_that("the example project has the expected shape", {
  p <- example_project()
  expect_equal(list_scenarios(p), c("Reference", "Moderate Policy", "Deep Mitigation"))
  expect_equal(list_regions(p), "Example Region")
  expect_true(all(required_queries()$query %in% names(p$Reference) | !required_queries()$required))
})

test_that("the example closes, uses every query and gives sensible wedges", {
  p <- example_project()
  for (scenario in c("Moderate Policy", "Deep Mitigation")) {
    w <- compute_wedges(p, "Reference", scenario)
    expect_lt(max(abs(w$checks$gap)), 1e-8)
    expect_length(w$notes, 0)   # no missing queries, no CO2 mismatch
    # Removals start after 2030 and the example has no desalination sector.
    later <- w$wedges[w$wedges$year >= 2040 & w$wedges$wedge != "Desalination", ]
    expect_true(all(later$abatement > 0))
  }
})

test_that("both charts build from the example", {
  w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
  expect_s3_class(plot_waterfall(w, year = 2050), "ggplot")
  expect_s3_class(plot_wedges(w), "ggplot")
})
