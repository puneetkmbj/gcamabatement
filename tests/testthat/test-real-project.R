# Real project files are tested only when listed in GCAMABATEMENT_TEST_FILES,
# separated by ";". Each file's scenarios are compared with its first scenario.
test_files <- strsplit(Sys.getenv("GCAMABATEMENT_TEST_FILES"), ";", fixed = TRUE)[[1]]

test_that("listed project files close and match GCAM's own CO2 total", {
  skip_if(length(test_files) == 0, "no project files listed in GCAMABATEMENT_TEST_FILES")
  for (path in test_files) {
    p <- read_gcam_project(path)
    reference <- list_scenarios(p)[1]
    for (scenario in setdiff(list_scenarios(p), reference)) {
      w <- compute_wedges(p, reference, scenario)
      expect_lt(max(abs(w$checks$gap)), 1e-8)
      expect_false(any(grepl("differs from", w$notes)))
      expect_false(any(grepl("resource production' is missing", w$notes)))
    }
  }
})
