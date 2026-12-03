test_that("wedges add up to the scenario difference in every year", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  expect_lt(max(abs(w$checks$gap)), 1e-8)
  expect_equal(w$checks$reference - w$checks$scenario, w$checks$wedge_sum)
})

test_that("totals convert units and ignore gases without a GWP", {
  w <- compute_wedges(fake_project(), "Base", "Policy", years = 2015)
  row <- w$totals[w$totals$role == "reference" & w$totals$year == 2015, ]
  # F-gases are reported in Gg; BC has no GWP and must not count.
  expect_equal(row$other, 3 * 28 + 10 * 1e-3 * 1300)
  expect_equal(row$co2, (50 + 5 + 30 + 20 + 1 + 0 + 2 + 1) * 44 / 12)
})

test_that("LUC is interpolated onto years it does not report", {
  facts <- list(year = c(2020, 2030), value = c(0, 10))
  expect_equal(.luc_at(facts, 2025), 5)
})

test_that("a sector that increases emissions shows as a negative wedge", {
  w <- compute_wedges(fake_project(optional = FALSE), "Base", "Policy", years = 2040)
  industry <- w$wedges[w$wedges$group == "Industry", ]
  expect_lt(sum(industry$abatement), 0)
  expect_equal(sum(industry$abatement), (30 - 35) * 2 * 44 / 12)
})

test_that("missing optional queries still close and leave a note", {
  w <- compute_wedges(fake_project(optional = FALSE), "Base", "Policy")
  expect_lt(max(abs(w$checks$gap)), 1e-8)
  expect_true(any(grepl("elec gen by gen tech", w$notes)))
  expect_true("Power Sector" %in% w$wedges$wedge)
})

test_that("required queries and bad inputs give clear errors", {
  p <- fake_project()
  p$Base[["nonCO2 emissions by region"]] <- NULL
  expect_error(compute_wedges(p, "Base", "Policy"), "nonCO2 emissions by region")
  expect_error(compute_wedges(fake_project(), "Base", "Nope"), "not in the project")
  expect_error(compute_wedges(fake_project(), "Base", "Base"), "two different")
  expect_error(compute_wedges(fake_project(), "Base", "Policy", years = 2099), "not in both")
})

test_that("sector classification covers the main GCAM sectors", {
  sectors <- c("elec_gas (CC)", "electricity", "resid cooling modern_d1", "comm others",
               "trn_freight", "airCO2", "process heat dac", "cement", "refining", "H2 industrial")
  expect_equal(.classify_sector(sectors),
               c("Power", "Power", "Buildings", "Buildings", "Transport", "CDR", "CDR",
                 "Industry", "Industry", "Industry"))
  expect_equal(.classify_sector("desalinated water", c("desalinated water" = "Power")), "Power")
})

test_that("transport modes group correctly and exclude international", {
  expect_equal(.mode_group(c("Large Car and Truck", "Heavy truck", "Bus", "HSR", "International Ship")),
               c("4W", "Trucks", "Bus", "Passenger Rail", NA))
})

test_that("query names with stray spaces are still found", {
  p <- fake_project()
  for (s in names(p)) names(p[[s]]) <- sub("^CO2 emissions by resource production$", "CO2 emissions by resource production ", names(p[[s]]))
  w <- compute_wedges(p, "Base", "Policy", years = 2015)
  expect_false(any(grepl("resource production", w$notes)))
  row <- w$totals[w$totals$role == "reference" & w$totals$year == 2015, ]
  expect_equal(row$co2, (50 + 5 + 30 + 20 + 1 + 0 + 2 + 1) * 44 / 12)
})

test_that("industry activity falls back to product queries, and says so", {
  p <- fake_project()
  product <- function(s, v) data.frame(Units = "Mt", scenario = s, region = "R1", sector = "cement",
                                       year = c(2015, 2030, 2040), value = v)
  p$Base[["cement production by region"]] <- product("Base", c(10, 10, 10))
  p$Policy[["cement production by region"]] <- product("Policy", c(10, 10, 5))
  w <- compute_wedges(p, "Base", "Policy", years = 2040)
  activity <- w$wedges$abatement[w$wedges$wedge == "Industrial Activity Optimization"]
  expect_equal(activity, 0.5 * 30 * 2 * 44 / 12)   # half the output × reference cement CO2
  expect_true(any(grepl("covers cement", w$notes)))
  expect_lt(max(abs(w$checks$gap)), 1e-8)
})

test_that("hydrogen vehicles count whichever label the version uses", {
  add_transport <- function(project, tech) {
    service <- function(s, v) data.frame(Units = "million pass-km", scenario = s, region = "R1", sector = "trn_pass_road_LDV_4W",
                                         subsector = "Car", technology = c("Liquids", tech), year = 2040, value = v)
    energy <- function(s, v) data.frame(Units = "EJ", scenario = s, region = "R1", sector = "trn_pass_road_LDV_4W",
                                        mode = "Car", input = "refined liquids enduse", year = 2040, value = v)
    project$Base[["transport service output by tech"]] <- service("Base", c(100, 0))
    project$Policy[["transport service output by tech"]] <- service("Policy", c(90, 10))
    project$Base[["transport final energy by mode and fuel"]] <- energy("Base", 1)
    project$Policy[["transport final energy by mode and fuel"]] <- energy("Policy", 0.9)
    project
  }
  value <- function(tech) {
    w <- compute_wedges(add_transport(fake_project(), tech), "Base", "Policy", years = 2040)
    w$wedges$abatement[w$wedges$wedge == "Fuel Cell Vehicles"]
  }
  expect_gt(value("FCEV"), 0)
  expect_equal(value("Hydrogen"), value("FCEV"))
})

test_that("the CO2 cross-check accepts both version conventions, with one note", {
  facts <- function(region) list(
    co2 = data.frame(year = c(2030, 2040), value = c(100, 100)),
    resource = data.frame(year = c(2030, 2040), value = c(10, 10)),
    co2_region = data.frame(year = c(2030, 2040), value = region))
  expect_length(.co2_crosscheck(facts(c(110, 110)), "S", c(2030, 2040)), 0)
  excluded <- .co2_crosscheck(facts(c(100, 100)), "S", c(2030, 2040))
  expect_length(excluded, 1)
  expect_match(excluded, "leaves out resource production")
  expect_match(.co2_crosscheck(facts(c(150, 150)), "S", c(2030, 2040)), "differs from")
})

test_that("a project with no product queries does not trip on missing output", {
  w <- compute_wedges(fake_project(), "Base", "Policy")
  expect_false("Industrial Activity Optimization" %in% w$wedges$wedge)
})

test_that("service effects separate modal shift from avoided travel", {
  intensity <- c("4W" = 2, "Bus" = 0.5)
  # A pure shift: everything is Public Transport.
  shift <- .service_effects(c("4W" = -20, "Bus" = 20), intensity)
  expect_equal(shift[["public"]], 20 * (2 - 0.5))
  expect_equal(shift[["avoided"]], 0)
  # Travel falls with no public growth: everything is Avoided Travel.
  avoided <- .service_effects(c("4W" = -20, "Bus" = 0), intensity)
  expect_equal(avoided[["public"]], 0)
  expect_equal(avoided[["avoided"]], 40)
  # Bus grows beyond the fall in cars: only 20 replaces cars, the rest adds emissions.
  excess <- .service_effects(c("4W" = -20, "Bus" = 40), intensity)
  expect_equal(excess[["public"]], 20 * 2 - 40 * 0.5)
  expect_equal(excess[["avoided"]], 0)
  # Bus growth with no fall in private travel is simply extra emissions.
  growth <- .service_effects(c("4W" = 10, "Bus" = 10), intensity)
  expect_equal(growth[["public"]], -5)
  expect_equal(growth[["avoided"]], -20)
})

test_that("passenger growth does not offset freight, and the parts sum to the total", {
  intensity <- c("Trucks" = 1, "Freight Rail" = 0.2, "4W" = 2, "Bus" = 0.5)
  change <- c("Trucks" = 0, "Freight Rail" = 10, "4W" = -5, "Bus" = 0)
  out <- .service_effects(change, intensity)
  expect_equal(out[["public"]], -2)  # no trucks fell, so rail replaces nothing
  expect_equal(out[["public"]] + out[["avoided"]], -sum(change * intensity[names(change)]))
})

test_that("industry activity uses only the sectors in the file", {
  p <- fake_project()
  output <- function(s, v) data.frame(Units = "Mt", scenario = s, region = "R1",
                                      sector = "cement", output = "cement", year = 2040, value = v)
  p$Base[["industry primary output by sector"]] <- output("Base", 10)
  p$Policy[["industry primary output by sector"]] <- output("Policy", 5)
  w <- compute_wedges(p, "Base", "Policy", years = 2040)
  activity <- w$wedges$abatement[w$wedges$wedge == "Industrial Activity Optimization"]
  expect_equal(activity, 0.5 * 30 * 2 * 44 / 12)   # no paper or food sectors needed
  expect_false(any(grepl("covers cement", w$notes)))
  expect_lt(max(abs(w$checks$gap)), 1e-8)
})

test_that("transport service sums vintages and ignores new-vintage-only queries", {
  service <- function(s, technology, v, name_year = 2040) {
    data.frame(Units = "million pass-km", scenario = s, region = "R1", sector = "trn_pass_road_LDV_4W",
               subsector = "Car", technology = technology, year = name_year, value = v)
  }
  p <- fake_project()
  p$Base[["transport service output by tech and vintage"]] <-
    service("Base", c("Liquids,year=2030", "Liquids,year=2040"), c(60, 40))
  # The "(new)" query holds only the latest vintage and must not be used.
  p$Base[["transport service output by tech (new)"]] <- service("Base", "Liquids", 40)
  facts <- .build_facts(p, "Base", NULL, NULL, default_gwp())
  expect_equal(.value_at(facts$service, 2040, facts$service$technology == "Liquids"), 100)

  q <- fake_project()
  q$Base[["transport service output by tech (new)"]] <- service("Base", "Liquids", 40)
  expect_null(.build_facts(q, "Base", NULL, NULL, default_gwp())$service)
})
