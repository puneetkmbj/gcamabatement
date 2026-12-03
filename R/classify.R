#' Default global warming potentials
#'
#' 100-year GWPs used to convert non-CO2 gases to CO2 equivalent. Agricultural
#' (`_AGR`) and burning (`_AWB`) variants use the value of their parent gas.
#' Pass a modified copy to [compute_wedges()] to use other values.
#'
#' @return A data frame with columns `ghg`, `family` and `gwp`.
#' @export
default_gwp <- function() {
  f_gases <- c(HFC125 = 3170, HFC134a = 1300, HFC143a = 4800, HFC152a = 138,
               HFC227ea = 3350, HFC23 = 12400, HFC236fa = 8060, HFC245fa = 858,
               HFC32 = 677, HFC365mfc = 804, HFC43 = 1650, SF6 = 23500,
               CF4 = 6630, C2F6 = 11100)
  rbind(
    data.frame(ghg = c("CH4", "CH4_AGR", "CH4_AWB"), family = "CH4", gwp = 28),
    data.frame(ghg = c("N2O", "N2O_AGR", "N2O_AWB"), family = "N2O", gwp = 265),
    data.frame(ghg = names(f_gases), family = "F-Gases", gwp = unname(f_gases))
  )
}

# Assigns a GCAM sector to a chart sector. Anything not recognised is Industry,
# which also holds refining, hydrogen and desalination.
.classify_sector <- function(sector, overrides = NULL) {
  group <- rep("Industry", length(sector))
  group[grepl("^(elec|backup_electricity|csp_backup)", sector)] <- "Power"
  group[grepl("^(comm|resid) ", sector)] <- "Buildings"
  group[grepl("^trn_", sector)] <- "Transport"
  group[sector %in% .dac_sectors | grepl("biochar", sector, ignore.case = TRUE)] <- "CDR"
  if (!is.null(overrides)) {
    hit <- sector %in% names(overrides)
    group[hit] <- unname(overrides[sector[hit]])
  }
  group
}

# GCAM sectors that report direct air and ocean capture. "airCO2" carries the
# negative emissions of all of them, including ocean capture co-located with
# desalination.
.dac_sectors <- c("airCO2", "CO2 removal", "process heat dac")

# Prefix of the CDR rows that hold biogenic removals moved out of other sectors.
.removal_prefix <- "CDR: "

# Kind of carbon each sequestering technology stores: "BECCS" (biomass with CCS),
# "Biochar", "Ocean" (direct ocean capture), "DAC", "Fossil CCS" (any other CCS
# technology), or "Product" (carbon kept in products, such as feedstocks).
.removal_kind <- function(sector, technology) {
  label <- paste(sector, technology)
  kind <- rep("Product", length(technology))
  kind[grepl("CCS", technology)] <- "Fossil CCS"
  kind[grepl("CCS", technology) & grepl("biomass|cellulosic|FT biofuels|bioenergy|BECCS", label, ignore.case = TRUE)] <- "BECCS"
  kind[grepl("biochar|pyrolysis", label, ignore.case = TRUE)] <- "Biochar"
  kind[grepl("DAC|air capture", technology, ignore.case = TRUE) | sector %in% .dac_sectors] <- "DAC"
  kind[grepl("ocean capture", technology, ignore.case = TRUE)] <- "Ocean"
  kind
}

# Groups transport modes so that shifts within a group (for example between car
# sizes) do not count as avoided travel. International modes return NA.
.mode_group <- function(mode) {
  group <- rep(NA_character_, length(mode))
  group[grepl("truck", mode, ignore.case = TRUE)] <- "Trucks"
  group[grepl("car|suv", mode, ignore.case = TRUE)] <- "4W"
  group[grepl("^2W|moped|motorcycle", mode, ignore.case = TRUE)] <- "2W"
  group[grepl("^bus", mode, ignore.case = TRUE)] <- "Bus"
  group[grepl("passenger rail|hsr", mode, ignore.case = TRUE)] <- "Passenger Rail"
  group[grepl("freight rail", mode, ignore.case = TRUE)] <- "Freight Rail"
  group[grepl("domestic aviation", mode, ignore.case = TRUE)] <- "Domestic Aviation"
  group[grepl("domestic ship", mode, ignore.case = TRUE)] <- "Domestic Ship"
  group
}
