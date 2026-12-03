test_that("sequestering technologies are sorted into removal kinds", {
  sector <- c("elec_biomass (conv CCS)", "refining", "refining", "H2 central production", "biochar",
              "CO2 removal", "CO2 removal", "desalinated water", "cement", "other industrial feedstocks")
  technology <- c("biomass (conv CCS) (recirculating)", "cellulosic ethanol CCS level 1", "FT biofuels CCS level 2",
                  "biomass to H2 CCS", "slow pyrolysis biochar", "hightemp DAC NG",
                  "direct ocean capture (stand-alone)", "direct ocean capture (co-located with desal)",
                  "cement CCS", "refined liquids")
  expect_equal(.removal_kind(sector, technology),
               c("BECCS", "BECCS", "BECCS", "BECCS", "Biochar", "DAC", "Ocean", "Ocean", "Fossil CCS", "Product"))
})

test_that("BECCS and biochar move to CDR without changing totals", {
  p <- example_project()
  w <- compute_wedges(p, "Reference", "Deep Mitigation")
  y2050 <- w$wedges[w$wedges$year == 2050, ]
  cdr <- setNames(y2050$abatement[y2050$group == "CDR"], y2050$wedge[y2050$group == "CDR"])

  scn <- p[["Deep Mitigation"]]
  seq <- scn[["CO2 sequestration by tech"]]
  stored <- function(tech) sum(seq$value[seq$year == 2050 & seq$technology %in% tech]) * 44 / 12
  expect_equal(cdr[["BECCS"]], stored(c("biomass (conv CCS)", "cellulosic ethanol CCS level 1")))
  expect_equal(cdr[["Direct Ocean Capture"]], stored("direct ocean capture (stand-alone)"))
  # The biochar sector's no-bio CO2 is its process emissions less what it stores,
  # so its whole (negative) emission is the Biochar wedge.
  biochar_sector <- scn[[1]]$value[scn[[1]]$sector == "biochar" & scn[[1]]$year == 2050] * 44 / 12
  expect_equal(cdr[["Biochar"]], -biochar_sector)
  expect_lt(cdr[["Biochar"]], stored("slow pyrolysis biochar"))
  expect_lt(max(abs(w$checks$gap)), 1e-8)
})

test_that("biomass CCS generation is not counted as Power CCS", {
  p <- example_project()
  w <- compute_wedges(p, "Reference", "Deep Mitigation")
  gen <- p[["Deep Mitigation"]][["elec gen by gen tech"]]
  ref_gen <- p[["Reference"]][["elec gen by gen tech"]]
  ref_co2 <- p[["Reference"]][[1]]
  factor <- sum(ref_co2$value[ref_co2$year == 2050 & grepl("^elec", ref_co2$sector)]) * 44 / 12 /
    (sum(ref_gen$value[ref_gen$year == 2050]) * 277.778)
  gas_ccs <- sum(gen$value[gen$year == 2050 & gen$technology == "gas (CC CCS)"]) * 277.778
  power_ccs <- w$wedges$abatement[w$wedges$year == 2050 & w$wedges$wedge == "Power CCS"]
  expect_equal(power_ccs, gas_ccs * factor)
})

test_that("other sectors moved into CDR get their own wedge", {
  p <- example_project()
  w <- compute_wedges(p, "Reference", "Deep Mitigation", sector_overrides = c("refining" = "CDR"))
  expect_true("refining" %in% w$wedges$wedge[w$wedges$group == "CDR"])
  expect_lt(max(abs(w$checks$gap)), 1e-8)
})
