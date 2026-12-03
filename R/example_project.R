#' Illustrative example project
#'
#' Builds a small project with invented numbers, in the same structure as an
#' rgcam project read from a `.dat` file, so the package can be tried without a
#' GCAM run. It has one fictional region, "Example Region", and three scenarios:
#' "Reference", "Moderate Policy" and "Deep Mitigation".
#'
#' **All values are made up for demonstration.** They follow simple smooth
#' trajectories chosen to look plausible, and do not represent any real
#' country, model run or study.
#'
#' @return A list in rgcam project form: scenario, then query, then data frame.
#' @export
#' @examples
#' project <- example_project()
#' wedges <- compute_wedges(project, "Reference", "Deep Mitigation")
#' plot_waterfall(wedges, year = 2050)
#' plot_wedges(wedges)
example_project <- function() {
  scenarios <- c("Reference" = 0, "Moderate Policy" = 0.5, "Deep Mitigation" = 1)
  project <- lapply(names(scenarios), function(name) .example_scenario(name, scenarios[[name]]))
  names(project) <- names(scenarios)
  project
}

# One scenario. `strength` scales every policy effect: 0 is the reference.
.example_scenario <- function(name, strength) {
  years <- seq(2015, 2060, by = 5)
  s <- (years - 2015) / 45
  lin <- function(a, b) a + (b - a) * s
  # Policy effects start in 2020 and reach full strength by 2060.
  pol <- strength * pmin(1, pmax(0, (years - 2020) / 40))
  co2_per_c <- 44 / 12
  twh <- 277.778
  region <- "Example Region"

  frame <- function(units, columns, value) {
    data.frame(Units = units, scenario = name, region = region, columns,
               year = years, value = value, stringsAsFactors = FALSE, row.names = NULL)
  }
  stack <- function(...) do.call(rbind, list(...))

  # Buildings ------------------------------------------------------------------
  floor_comm <- lin(0.40, 0.75)
  floor_resid <- lin(1.20, 2.10)
  cool_comm <- floor_comm * lin(0.30, 0.27) * (1 - 0.35 * pol)
  cool_resid <- floor_resid * lin(0.20, 0.18) * (1 - 0.35 * pol)
  other_comm <- floor_comm * lin(0.25, 0.28) * (1 - 0.20 * pol)
  other_resid <- floor_resid * lin(0.15, 0.17) * (1 - 0.20 * pol)
  heat_resid_co2 <- lin(3.6, 5.0) * (1 - 0.8 * pol)
  other_comm_co2 <- lin(2.9, 4.0) * (1 - 0.8 * pol)
  # Fuel replaced by electricity in buildings (EJ).
  switched <- (lin(3.6, 5.0) + lin(2.9, 4.0)) * 0.8 * pol / 56 * 0.4
  other_resid <- other_resid + switched
  building_elec <- cool_comm + cool_resid + other_comm + other_resid
  ref_building_elec <- floor_comm * lin(0.30, 0.27) + floor_resid * lin(0.20, 0.18) +
    floor_comm * lin(0.25, 0.28) + floor_resid * lin(0.15, 0.17)

  # Industry -------------------------------------------------------------------
  industry <- data.frame(
    sector = c("cement", "iron and steel", "chemical energy use", "other industrial energy use", "refining", "H2 industrial"),
    co2_start = c(25, 20, 30, 35, 15, 3), co2_end = c(40, 35, 50, 55, 18, 6),
    output_units = c("Mt", "Mt", "EJ", "EJ", NA, NA),
    output_start = c(40, 20, 0.50, 0.60, NA, NA), output_end = c(65, 35, 0.85, 0.95, NA, NA),
    activity_cut = c(0.08, 0.08, 0.05, 0.06, 0, 0),
    elec_start = c(0.02, 0.05, 0.08, 0.10, 0.01, 0), elec_end = c(0.03, 0.09, 0.12, 0.16, 0.01, 0),
    switch_share = c(0, 0.25, 0.25, 0.25, 0, 0), h2_share = c(0, 0.10, 0, 0, 0, 0),
    ccs_share = c(0.45, 0.25, 0, 0, 0, 0), other_cut = c(0.12, 0.12, 0.12, 0.12, 0.50, 0.60),
    stringsAsFactors = FALSE
  )
  co2_rows <- list(); fe_rows <- list(); output_rows <- list(); seq_rows <- list()
  industry_elec_added <- 0
  for (i in seq_len(nrow(industry))) {
    row <- industry[i, ]
    ref_co2 <- lin(row$co2_start, row$co2_end)             # MtCO2
    ref_fossil <- ref_co2 / 70                              # EJ
    output_ratio <- 1 - row$activity_cut * pol
    elec_added <- row$switch_share * pol * ref_fossil
    h2_added <- row$h2_share * pol * ref_fossil
    captured <- row$ccs_share * pol * ref_co2
    co2 <- ref_co2 * output_ratio * (1 - row$other_cut * pol) - captured - (elec_added + h2_added) * 70
    co2 <- pmax(co2, 0.05 * ref_co2)
    industry_elec_added <- industry_elec_added + elec_added
    co2_rows[[i]] <- frame("MTC", data.frame(sector = row$sector), co2 / co2_per_c)
    fossil <- pmax(ref_fossil * output_ratio - elec_added - h2_added, 0)
    fe_rows[[i]] <- stack(
      frame("EJ", data.frame(sector = row$sector, input = "gas"), fossil * 0.6),
      frame("EJ", data.frame(sector = row$sector, input = "refined liquids"), fossil * 0.4),
      frame("EJ", data.frame(sector = row$sector, input = "electricity"), lin(row$elec_start, row$elec_end) + elec_added),
      frame("EJ", data.frame(sector = row$sector, input = "hydrogen"), h2_added)
    )
    if (!is.na(row$output_units)) {
      output_rows[[length(output_rows) + 1]] <- frame(row$output_units, data.frame(sector = row$sector, output = row$sector),
                                                      lin(row$output_start, row$output_end) * output_ratio)
    }
    if (row$ccs_share > 0) {
      technology <- if (row$sector == "cement") "cement CCS" else "EAF with DRI CCS"
      seq_rows[[length(seq_rows) + 1]] <- frame("MTC", data.frame(sector = row$sector, subsector = row$sector,
                                                                 technology = technology, ghg = "CO2"),
                                                captured / co2_per_c)
    }
  }

  # Transport ------------------------------------------------------------------
  modes <- data.frame(
    mode = c("Car", "Large Car and Truck", "2W and 3W", "Bus", "Passenger Rail", "Domestic Aviation",
             "Heavy truck", "Light truck", "Freight Rail", "International Aviation", "International Ship"),
    sector = c("trn_pass_road_LDV_4W", "trn_pass_road_LDV_4W", "trn_pass_road_LDV", "trn_pass_road", "trn_pass", "trn_pass",
               "trn_freight_road", "trn_freight_road", "trn_freight", "trn_aviation_intl", "trn_shipping_intl"),
    units = c(rep("million pass-km", 6), rep("million ton-km", 3), "million pass-km", "million ton-km"),
    start = c(300, 100, 20, 80, 20, 20, 300, 60, 50, 40, 800) * 1000,
    end = c(600, 220, 35, 140, 40, 55, 600, 110, 90, 100, 1500) * 1000,
    intensity = c(2.0, 2.6, 0.6, 0.7, 0.3, 1.9, 1.2, 3.0, 0.25, 1.8, 0.12) * 1e-6,  # EJ per million pkm or tkm
    demand_change = c(-0.12, -0.12, -0.05, 0.35, 0.60, -0.10, -0.06, -0.06, 0.40, -0.10, -0.10),
    bev = c(0.65, 0.65, 0.65, 0.50, 0, 0, 0.25, 0.25, 0, 0, 0),
    fcev = c(0.03, 0.03, 0, 0, 0, 0, 0.10, 0.10, 0, 0, 0),
    hybrid = c(0.12, 0.12, 0, 0, 0, 0, 0, 0, 0, 0, 0),
    electric = c(0, 0, 0, 0, 0.60, 0, 0, 0, 0.40, 0, 0),
    stringsAsFactors = FALSE
  )
  service_rows <- list(); energy_rows <- list(); tech_rows <- list()
  transport_co2 <- list(); transport_elec <- 0
  for (i in seq_len(nrow(modes))) {
    m <- modes[i, ]
    service <- lin(m$start, m$end) * (1 + m$demand_change * pol)
    shares <- list(BEV = m$bev * pol, FCEV = m$fcev * pol, `Hybrid Liquids` = m$hybrid * pol, Electric = m$electric * pol)
    shares$Liquids <- 1 - Reduce(`+`, shares)
    conventional <- m$intensity * lin(1, 0.9) * (1 - 0.15 * pol)
    per_tech <- list(Liquids = conventional, `Hybrid Liquids` = conventional * 0.65,
                     BEV = m$intensity * 0.35, Electric = m$intensity * 0.35, FCEV = m$intensity * 0.5)
    fuel <- c(Liquids = "refined liquids enduse", `Hybrid Liquids` = "refined liquids enduse",
              BEV = "elect_td_trn", Electric = "elect_td_trn", FCEV = "H2 retail dispensing")
    liquids <- 0; elec <- 0; h2 <- 0
    for (tech in names(shares)) {
      if (all(shares[[tech]] == 0)) next
      tech_service <- service * shares[[tech]]
      tech_energy <- tech_service * per_tech[[tech]]
      service_rows[[length(service_rows) + 1]] <- frame(m$units, data.frame(sector = m$sector, subsector = m$mode, technology = tech), tech_service)
      tech_rows[[length(tech_rows) + 1]] <- frame("EJ", data.frame(sector = m$sector, subsector = m$mode, technology = tech, input = fuel[[tech]]), tech_energy)
      if (fuel[[tech]] == "refined liquids enduse") liquids <- liquids + tech_energy
      if (fuel[[tech]] == "elect_td_trn") elec <- elec + tech_energy
      if (fuel[[tech]] == "H2 retail dispensing") h2 <- h2 + tech_energy
    }
    energy_rows[[length(energy_rows) + 1]] <- stack(
      frame("EJ", data.frame(sector = m$sector, mode = m$mode, input = "refined liquids enduse"), liquids),
      frame("EJ", data.frame(sector = m$sector, mode = m$mode, input = "elect_td_trn"), elec),
      frame("EJ", data.frame(sector = m$sector, mode = m$mode, input = "H2 retail dispensing"), h2)
    )
    transport_co2[[m$sector]] <- (if (is.null(transport_co2[[m$sector]])) 0 else transport_co2[[m$sector]]) + liquids * 72 / co2_per_c
    transport_elec <- transport_elec + elec
  }

  # Power ----------------------------------------------------------------------
  ref_generation <- lin(280, 620)
  generation <- ref_generation - (ref_building_elec - building_elec) * twh +
    industry_elec_added * twh + transport_elec * twh
  fossil_share <- (lin(0.30, 0.20) + 0.62) * (1 - pol)
  coal <- generation * lin(0.30, 0.20) * (1 - pol)
  gas <- generation * 0.62 * (1 - pol)
  nuclear <- generation * 0.12 * pol
  gas_ccs <- generation * 0.10 * pol
  biomass_ccs <- generation * 0.04 * pol
  renewables <- generation - coal - gas - nuclear - gas_ccs - biomass_ccs
  solar <- renewables * 0.7
  wind <- renewables * 0.3
  power_co2 <- (coal * 0.95 + gas * 0.40 + gas_ccs * 0.04) / co2_per_c
  # BECCS: the biogenic CO2 captured is a negative emission of the plant.
  beccs_power <- biomass_ccs * 0.9 / co2_per_c                     # MtC stored
  gen_frame <- function(subsector, technology, value) {
    frame("EJ", data.frame(subsector = subsector, technology = technology, output = "electricity"), value / twh)
  }

  # CDR, other gases, LUC and resources ----------------------------------------
  capture <- strength * pmax(0, (years - 2035) / 25)^1.5 * 12      # MtC removed
  ramp <- strength * pmax(0, (years - 2030) / 30)
  beccs_fuel <- ramp * 1.0                                          # MtC, biofuels with CCS
  biochar <- ramp * 1.5                                             # MtC stored as biochar
  removal_seq <- function(sector, technology, value) {
    frame("MTC", data.frame(sector = sector, subsector = sector, technology = technology, ghg = "CO2"), value)
  }
  seq_rows <- c(seq_rows, list(
    removal_seq("elec_biomass (conv CCS)", "biomass (conv CCS)", beccs_power),
    removal_seq("refining", "cellulosic ethanol CCS level 1", beccs_fuel),
    removal_seq("biochar", "slow pyrolysis biochar", biochar),
    removal_seq("CO2 removal", "lowtemp DAC heatpump", capture * 0.75),
    removal_seq("CO2 removal", "direct ocean capture (stand-alone)", capture * 0.25)
  ))
  co2_rows <- lapply(co2_rows, function(rows) {
    if (rows$sector[1] == "refining") rows$value <- rows$value - beccs_fuel
    rows
  })
  sector_co2 <- stack(
    frame("MTC", data.frame(sector = "electricity"), power_co2),
    frame("MTC", data.frame(sector = "elec_biomass (conv CCS)"), -beccs_power),
    frame("MTC", data.frame(sector = "biochar"), biochar * 0.1 - biochar),
    frame("MTC", data.frame(sector = "resid heating"), heat_resid_co2 / co2_per_c),
    frame("MTC", data.frame(sector = "comm others"), other_comm_co2 / co2_per_c),
    do.call(rbind, co2_rows),
    do.call(rbind, lapply(names(transport_co2), function(sec) frame("MTC", data.frame(sector = sec), transport_co2[[sec]]))),
    frame("MTC", data.frame(sector = "airCO2"), -capture),
    frame("MTC", data.frame(sector = "process heat dac"), capture * 0.1)
  )
  resource <- stack(
    frame("MTC", data.frame(resource = "crude oil", subresource = "crude oil", ghg = "CO2"), lin(1.5, 2.0) * (1 - 0.6 * pol)),
    frame("MTC", data.frame(resource = "natural gas", subresource = "natural gas", ghg = "CO2"), lin(0.8, 1.2) * (1 - 0.3 * pol))
  )
  region_total <- stats::aggregate(value ~ year, rbind(sector_co2[, c("year", "value")], resource[, c("year", "value")]), sum)

  queries <- list()
  queries[["CO2 emissions by sector (no bio) (excluding resource production)"]] <- sector_co2
  queries[["CO2 emissions by resource production"]] <- resource
  queries[["CO2 emissions by region"]] <- data.frame(Units = "MTC", scenario = name, region = region,
                                                     year = region_total$year, value = region_total$value)
  queries[["LUC emissions by region"]] <- stack(
    frame("MtC/yr", data.frame(landleaf = "Cropland"), lin(0.3, 0.5)),
    frame("MtC/yr", data.frame(landleaf = "Forest"), lin(-0.8, -0.5) - 1.0 * pol)
  )
  queries[["nonCO2 emissions by region"]] <- stack(
    frame("Tg", data.frame(ghg = "CH4"), lin(1.8, 2.5) * (1 - 0.45 * pol)),
    frame("Tg", data.frame(ghg = "N2O"), lin(0.025, 0.035) * (1 - 0.25 * pol)),
    frame("Gg", data.frame(ghg = "HFC134a"), lin(8, 25) * (1 - 0.8 * pol)),
    frame("Gg", data.frame(ghg = "SF6"), lin(0.04, 0.07) * (1 - 0.6 * pol)),
    frame("Tg", data.frame(ghg = "BC"), lin(0.010, 0.012))
  )
  queries[["elec gen by gen tech"]] <- stack(
    gen_frame("coal", "coal (conv pul)", coal), gen_frame("gas", "gas (CC)", gas),
    gen_frame("gas", "gas (CC CCS)", gas_ccs), gen_frame("nuclear", "Gen_III", nuclear),
    gen_frame("biomass", "biomass (conv CCS)", biomass_ccs),
    gen_frame("solar", "PV", solar), gen_frame("wind", "wind", wind)
  )
  queries[["final energy consumption by sector and fuel"]] <- stack(
    frame("EJ", data.frame(sector = "comm cooling", input = "electricity"), cool_comm),
    frame("EJ", data.frame(sector = "comm others", input = "electricity"), other_comm),
    frame("EJ", data.frame(sector = "comm others", input = "gas"), other_comm_co2 / 56),
    frame("EJ", data.frame(sector = "resid cooling", input = "electricity"), cool_resid),
    frame("EJ", data.frame(sector = "resid others", input = "electricity"), other_resid),
    frame("EJ", data.frame(sector = "resid heating", input = "gas"), heat_resid_co2 / 56),
    do.call(rbind, fe_rows)
  )
  queries[["building floorspace"]] <- stack(
    frame("billion m^2", data.frame(building = "comm", nodeinput = "comm", `building-node-input` = "comm_building", check.names = FALSE), floor_comm),
    frame("billion m^2", data.frame(building = "resid", nodeinput = "resid", `building-node-input` = "resid_building", check.names = FALSE), floor_resid)
  )
  queries[["CO2 sequestration by tech"]] <- do.call(rbind, seq_rows)
  queries[["industry primary output by sector"]] <- do.call(rbind, output_rows)
  queries[["transport final energy by mode and fuel"]] <- do.call(rbind, energy_rows)
  queries[["transport service output by tech"]] <- do.call(rbind, service_rows)
  queries[["transport final energy by tech and vintage"]] <- do.call(rbind, tech_rows)
  queries
}
