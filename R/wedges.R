.group_order <- c("Power", "Buildings", "Industry", "Transport", "LUC",
                  "Other GHGs", "Resource Production", "CDR")

.wedge_rows <- function(group, values) {
  data.frame(group = group, wedge = names(values), abatement = unname(values))
}

# In every function below, abatement is positive when the scenario emits less
# than the reference. Each sector ends with a remainder wedge, so a sector's
# wedges always add up to its full change in emissions.

.grid_factor <- function(ref, year) {
  if (is.null(ref$gen)) return(NA_real_)
  generation <- .value_at(ref$gen, year)
  if (generation <= 0) return(0)
  .value_at(ref$co2, year, ref$co2$group == "Power") / generation
}

.electricity_at <- function(facts, year, group, sector_pattern = NULL) {
  data <- facts$final_energy
  if (is.null(data)) return(0)
  keep <- data$group == group & grepl("^elect", data$input)
  if (!is.null(sector_pattern)) keep <- keep & grepl(sector_pattern, data$sector)
  .value_at(data, year, keep) * .twh_per_ej
}

.building_electricity_saving <- function(ref, scn, year, factor, credit) {
  if (!credit || is.na(factor) || is.null(ref$final_energy) || is.null(scn$final_energy)) return(NA_real_)
  (.electricity_at(ref, year, "Buildings") - .electricity_at(scn, year, "Buildings")) * factor
}

.power_wedges <- function(ref, scn, year, factor, building_saving) {
  keep <- function(f) f$co2$group == "Power"
  total <- .value_at(ref$co2, year, keep(ref)) - .value_at(scn$co2, year, keep(scn))
  if (!is.na(building_saving)) total <- total - building_saving
  if (is.na(factor) || is.null(scn$gen)) return(.wedge_rows("Power", c("Power Sector" = total)))
  delta_gen <- function(pattern) {
    .value_at(scn$gen, year, grepl(pattern, scn$gen$technology) | grepl(pattern, scn$gen$subsector)) -
      .value_at(ref$gen, year, grepl(pattern, ref$gen$technology) | grepl(pattern, ref$gen$subsector))
  }
  nuclear <- delta_gen("nuclear|^Gen_") * factor
  # Fossil CCS only: biomass CCS is a removal and is counted in CDR.
  ccs <- (delta_gen("CCS") - delta_gen("biomass.*CCS|CCS.*biomass")) * factor
  .wedge_rows("Power", c("Renewables & Turbine Efficiency" = total - nuclear - ccs,
                         "Nuclear" = nuclear, "Power CCS" = ccs))
}

.cooling_saving_twh <- function(ref, scn, year) {
  if (is.null(ref$floorspace) || is.null(scn$floorspace)) return(NA_real_)
  saving <- 0
  for (node in c("comm", "resid")) {
    pattern <- paste0("^", node, " cooling")
    area <- function(f) .value_at(f$floorspace, year, f$floorspace$node == node)
    ref_area <- area(ref)
    scn_area <- area(scn)
    if (ref_area <= 0 || scn_area <= 0) next
    ref_use <- .electricity_at(ref, year, "Buildings", pattern) / ref_area
    scn_use <- .electricity_at(scn, year, "Buildings", pattern) / scn_area
    saving <- saving + (ref_use - scn_use) * ref_area
  }
  saving
}

.buildings_wedges <- function(ref, scn, year, factor, building_saving) {
  keep <- function(f) f$co2$group == "Buildings"
  direct <- .value_at(ref$co2, year, keep(ref)) - .value_at(scn$co2, year, keep(scn))
  if (is.na(building_saving)) return(.wedge_rows("Buildings", c("Electrification" = direct)))
  cooling_twh <- .cooling_saving_twh(ref, scn, year)
  if (is.na(cooling_twh)) {
    return(.wedge_rows("Buildings", c("Energy Conservation" = building_saving, "Electrification" = direct)))
  }
  cooling <- cooling_twh * factor
  .wedge_rows("Buildings", c("Cooling Technical EE" = cooling,
                             "Energy Conservation" = building_saving - cooling,
                             "Electrification" = direct))
}

# MtCO2 per TWh-equivalent of fossil fuel used for energy in industry. Feedstocks,
# process emissions and water supply are left out, since they are not displaced
# by electricity or hydrogen.
.industry_fuel_factor <- function(ref, year) {
  fe <- ref$final_energy
  if (is.null(fe)) return(NA_real_)
  excluded <- "feedstocks|^cement$|water"
  rows <- fe$group == "Industry" & fe$year == year &
    grepl("refined liquids|gas|coal", fe$input) & !grepl(excluded, fe$sector)
  sectors <- unique(fe$sector[rows])
  fossil <- sum(fe$value[rows], na.rm = TRUE) * .twh_per_ej
  if (fossil <= 0) return(0)
  .value_at(ref$co2, year, ref$co2$sector %in% sectors) / fossil
}

.industry_wedges <- function(ref, scn, year) {
  keep <- function(f) f$co2$group == "Industry"
  total <- .value_at(ref$co2, year, keep(ref)) - .value_at(scn$co2, year, keep(scn))
  values <- c()

  desal <- function(f) .value_at(f$co2, year, f$co2$sector == "desalinated water")
  values["Desalination"] <- desal(ref) - desal(scn)

  if (!is.null(ref$sequestration) && !is.null(scn$sequestration)) {
    stored <- function(f) .value_at(f$sequestration, year, f$sequestration$group == "Industry")
    values["Industry CCS"] <- stored(scn) - stored(ref)
  }

  fuel_factor <- .industry_fuel_factor(ref, year)
  if (!is.na(fuel_factor) && !is.null(scn$final_energy)) {
    excluded <- "water"
    energy <- function(f, pattern) {
      fe <- f$final_energy
      .value_at(fe, year, fe$group == "Industry" & grepl(pattern, fe$input) & !grepl(excluded, fe$sector)) * .twh_per_ej
    }
    values["Electrification"] <- (energy(scn, "^elect") - energy(ref, "^elect")) * fuel_factor
    values["Hydrogen"] <- (energy(scn, "hydrogen|^H2") - energy(ref, "hydrogen|^H2")) * fuel_factor
  }

  if (!is.null(ref$output) && !is.null(scn$output)) {
    excluded <- "feedstocks|other industrial|dac|water|paper|biomass|CCS$"
    sectors <- unique(ref$co2$sector[ref$co2$group == "Industry"])
    sectors <- sectors[!grepl(excluded, sectors)]
    activity <- 0
    for (sector in sectors) {
      product <- sector
      if (!product %in% ref$output$sector && product %in% names(.output_proxy)) {
        product <- .output_proxy[[product]]
      }
      if (!product %in% ref$output$sector) next
      ref_out <- .value_at(ref$output, year, ref$output$sector == product)
      scn_out <- .value_at(scn$output, year, scn$output$sector == product)
      if (ref_out > 0) {
        activity <- activity + (ref_out - scn_out) / ref_out *
          .value_at(ref$co2, year, ref$co2$sector == sector)
      }
    }
    values["Industrial Activity Optimization"] <- activity
  }

  remainder <- total - sum(values)
  name <- if (length(values) > 1) "Energy Conservation" else "Industry (other)"
  values[name] <- remainder
  .wedge_rows("Industry", values)
}

# Splits the emissions effect of changes in transport service, by mode group, into
# modal shift and avoided travel. Their sum is always the full service effect.
#
# Growth in public modes replaces falling private travel of the same kind (people
# or freight), up to the amount that fell. Public Transport is credited with the
# intensity of the travel it replaces, less the emissions of the added service.
# Avoided Travel is what remains: private travel that fell without being replaced.
.service_effects <- function(change, intensity) {
  kinds <- list(list(private = c("4W", "2W", "Domestic Aviation"), public = c("Bus", "Passenger Rail")),
                list(private = c("Trucks", "Domestic Ship"), public = "Freight Rail"))
  public <- 0
  for (kind in kinds) {
    private_modes <- intersect(kind$private, names(change))
    public_modes <- intersect(kind$public, names(change))
    falls <- pmax(-change[private_modes], 0)
    gains <- pmax(change[public_modes], 0)
    replaced <- min(sum(falls), sum(gains))
    replaced_intensity <- if (sum(falls) > 0) sum(falls * intensity[private_modes]) / sum(falls) else 0
    public <- public + replaced * replaced_intensity - sum(change[public_modes] * intensity[public_modes])
  }
  total <- -sum(change * intensity[names(change)])
  c(public = public, avoided = total - public)
}

.transport_wedges <- function(ref, scn, year) {
  intl <- function(f) f$co2$sector %in% c("trn_aviation_intl", "trn_shipping_intl")
  keep <- function(f) f$co2$group == "Transport"
  total <- .value_at(ref$co2, year, keep(ref)) - .value_at(scn$co2, year, keep(scn))
  international <- .value_at(ref$co2, year, intl(ref)) - .value_at(scn$co2, year, intl(scn))
  domestic <- total - international

  has_detail <- !is.null(ref$service) && !is.null(scn$service) && !is.null(ref$transport_energy)
  if (!has_detail) {
    return(.wedge_rows("Transport", c("Domestic Transport" = domestic, "International" = international)))
  }

  # Emissions per unit of service for liquid-fuelled vehicles in the reference.
  energy <- ref$transport_energy
  liquids <- energy$year == year & grepl("liquids", energy$input) & !is.na(energy$group)
  liquid_ej <- sum(energy$value[liquids], na.rm = TRUE)
  fuel_factor <- if (liquid_ej > 0) (.value_at(ref$co2, year, keep(ref) & !intl(ref))) / liquid_ej else 0

  groups <- unique(ref$service$group)
  intensity <- stats::setNames(numeric(length(groups)), groups)
  for (group in groups) {
    service <- .value_at(ref$service, year, ref$service$group == group & grepl("Liquids", ref$service$technology))
    fuel <- sum(energy$value[liquids & energy$group == group], na.rm = TRUE)
    if (service > 0) intensity[group] <- fuel * fuel_factor / service
  }

  delta <- function(group, tech = NULL) {
    pick <- function(f) {
      rows <- f$service$group == group
      if (!is.null(tech)) rows <- rows & grepl(tech, f$service$technology)
      .value_at(f$service, year, rows)
    }
    pick(scn) - pick(ref)
  }
  road <- intersect(c("4W", "2W", "Trucks", "Bus"), groups)
  # Domestic aviation can also switch to electricity or hydrogen in some versions.
  switching <- intersect(c(road, "Domestic Aviation"), groups)
  shifted <- function(tech) sum(vapply(switching, function(g) delta(g, tech) * intensity[[g]], numeric(1)))

  # Hybrids still burn liquids, so they are credited only with the difference
  # in intensity from conventional vehicles. Without fuel use by technology they
  # get full credit, and Fuel Efficiency absorbs the difference.
  hybrid_intensity <- function(group) {
    if (is.null(scn$tech_energy)) return(0)
    picks <- function(data) data$group == group & grepl("Hybrid", data$technology)
    service <- .value_at(scn$service, year, picks(scn$service))
    if (service <= 0) return(0)
    .value_at(scn$tech_energy, year, picks(scn$tech_energy)) * fuel_factor / service
  }
  hybrid_value <- sum(vapply(road, function(g) {
    delta(g, "Hybrid") * (intensity[[g]] - hybrid_intensity(g))
  }, numeric(1)))

  change <- vapply(groups, function(g) delta(g), numeric(1))
  service <- .service_effects(change, intensity)

  values <- c("Electric Vehicles" = shifted("^BEV$|^Electric$"),
              "Fuel Cell Vehicles" = shifted("^FCEV$|^Hydrogen$"),
              "ICE Hybrid Vehicles" = hybrid_value,
              "Public Transport" = service[["public"]],
              "Avoided Travel" = service[["avoided"]])
  values["Fuel Efficiency Standards (ICE)"] <- domestic - sum(values)
  values["International"] <- international
  .wedge_rows("Transport", values)
}

.other_gas_wedges <- function(ref, scn, year) {
  values <- vapply(c("CH4", "N2O", "F-Gases"), function(family) {
    .value_at(ref$nonco2, year, ref$nonco2$family == family) -
      .value_at(scn$nonco2, year, scn$nonco2$family == family)
  }, numeric(1))
  .wedge_rows("Other GHGs", values)
}

# Removals. DAC and ocean capture come from the CDR sectors, split by their
# sequestration; BECCS and biochar are the biogenic carbon moved out of the
# sectors that store it (see .build_facts), plus the emissions of any biochar
# sector itself. Any other sector moved into CDR with
# sector_overrides gets a wedge named after it.
.cdr_wedges <- function(ref, scn, year) {
  cut <- function(f, keep) .value_at(f$co2, year, f$co2$group == "CDR" & keep(f$co2$sector))
  reduction <- function(keep) cut(ref, keep) - cut(scn, keep)
  capture <- reduction(function(s) s %in% .dac_sectors)
  ocean <- .value_at(scn$ocean_capture, year) - .value_at(ref$ocean_capture, year)
  values <- c("Direct Air Capture (DAC)" = capture - ocean,
              "Direct Ocean Capture" = ocean,
              "BECCS" = reduction(function(s) s == paste0(.removal_prefix, "BECCS")),
              "Biochar" = reduction(function(s) s == paste0(.removal_prefix, "Biochar") | grepl("biochar", s, ignore.case = TRUE)))
  others <- setdiff(unique(c(ref$co2$sector[ref$co2$group == "CDR"], scn$co2$sector[scn$co2$group == "CDR"])),
                    c(.dac_sectors, paste0(.removal_prefix, c("BECCS", "Biochar"))))
  others <- others[!grepl("biochar", others, ignore.case = TRUE)]
  for (sector in sort(others)) values[sector] <- reduction(function(s) s == sector)
  .wedge_rows("CDR", values)
}

.year_wedges <- function(ref, scn, year, credit) {
  factor <- .grid_factor(ref, year)
  saving <- .building_electricity_saving(ref, scn, year, factor, credit)
  out <- rbind(
    .power_wedges(ref, scn, year, factor, saving),
    .buildings_wedges(ref, scn, year, factor, saving),
    .industry_wedges(ref, scn, year),
    .transport_wedges(ref, scn, year),
    .wedge_rows("LUC", c("Land Use Change" = .luc_at(ref$luc, year) - .luc_at(scn$luc, year))),
    .other_gas_wedges(ref, scn, year),
    .wedge_rows("Resource Production", c("Resource Production" = .value_at(ref$resource, year) - .value_at(scn$resource, year))),
    .cdr_wedges(ref, scn, year)
  )
  out$year <- year
  out
}

.missing_notes <- function(ref, scn) {
  checks <- c(gen = "elec_gen", final_energy = "final_energy", floorspace = "floorspace",
              sequestration = "sequestration", output = "industry_output",
              transport_energy = "transport_energy", service = "transport_service",
              tech_energy = "transport_tech_energy",
              resource = "co2_resource")
  notes <- character(0)
  for (part in names(checks)) {
    if (is.null(ref[[part]]) || is.null(scn[[part]])) {
      role <- checks[[part]]
      notes <- c(notes, sprintf("Query '%s' is missing, so this detail is not split out: %s.",
                                .query_aliases[[role]][1], .query_purpose[[role]]))
    }
  }
  if (isTRUE(ref$co2_with_bio) || isTRUE(scn$co2_with_bio)) {
    notes <- c(notes, paste0("The CO2 by sector query includes biomass carbon: biomass growth counts as negative ",
                             "emissions of supply sectors (such as 'regional biomass', in Industry) and its combustion ",
                             "as emissions of the sectors burning it. Totals are right, but the split between sectors ",
                             "is not. Add 'CO2 emissions by sector (no bio) (excluding resource production)' to the ",
                             "project for a correct split."))
  }
  if (isTRUE(ref$partial_industry_output) || isTRUE(scn$partial_industry_output)) {
    notes <- c(notes, paste0("This project has no 'industry primary output by sector' query, so the Industrial Activity ",
                             "wedge covers cement, fertilizer, iron and steel, and aluminum only. ",
                             "Other sectors' activity changes fall into Energy Conservation."))
  }
  notes
}

#' Compute abatement wedges between two scenarios
#'
#' Splits the difference in greenhouse gas emissions between a reference and a
#' scenario into sector and measure wedges. Positive values are reductions
#' relative to the reference. See the README for how each wedge is calculated.
#'
#' @param project An rgcam project, or the path to a `.dat` file.
#' @param reference,scenario Scenario names.
#' @param region Regions to include. `NULL` sums all regions in the project.
#' @param years Years to compute. `NULL` uses all model years from 2015 that are
#'   common to both scenarios.
#' @param gwp GWP table, see [default_gwp()].
#' @param sector_overrides Named character vector moving GCAM sectors to another
#'   chart sector, for example `c("desalinated water" = "Power")`.
#' @param credit_building_electricity If `TRUE`, emissions from electricity
#'   saved in buildings count towards Buildings rather than Power.
#'
#' @return A `gcam_wedges` object: a list with `wedges`, `totals`, `checks`,
#'   `notes` and `meta`.
#' @export
compute_wedges <- function(project, reference, scenario, region = NULL, years = NULL,
                           gwp = default_gwp(), sector_overrides = NULL,
                           credit_building_electricity = TRUE) {
  project <- .as_project(project)
  for (name in c(reference, scenario)) {
    if (!name %in% names(project)) {
      stop("Scenario '", name, "' is not in the project. Available: ",
           paste(names(project), collapse = ", "), call. = FALSE)
    }
  }
  if (identical(reference, scenario)) stop("Choose two different scenarios.", call. = FALSE)
  if (!is.null(sector_overrides)) {
    bad <- setdiff(sector_overrides, chart_sectors())
    if (length(bad)) stop("Unknown chart sector in sector_overrides: ", paste(bad, collapse = ", "), call. = FALSE)
  }

  ref <- .build_facts(project, reference, region, sector_overrides, gwp)
  scn <- .build_facts(project, scenario, region, sector_overrides, gwp)
  if (nrow(ref$co2) == 0 || nrow(scn$co2) == 0) {
    stop("No emissions data for the selected region.", call. = FALSE)
  }

  common <- sort(intersect(ref$co2$year, scn$co2$year))
  if (is.null(years)) {
    years <- common[common >= 2015]
  } else {
    absent <- setdiff(years, common)
    if (length(absent)) {
      stop("Year(s) not in both scenarios: ", paste(absent, collapse = ", "),
           ". Available: ", paste(common, collapse = ", "), call. = FALSE)
    }
  }

  wedges <- do.call(rbind, lapply(years, function(y) .year_wedges(ref, scn, y, credit_building_electricity)))
  wedges$group <- factor(wedges$group, levels = .group_order)
  wedges <- dplyr::as_tibble(wedges[, c("year", "group", "wedge", "abatement")])

  totals <- do.call(rbind, lapply(common[common >= min(years, 2015)], function(y) {
    data.frame(year = y,
               role = c("reference", "scenario"),
               co2 = c(.totals_at(ref, y)[["co2"]], .totals_at(scn, y)[["co2"]]),
               other = c(.totals_at(ref, y)[["other"]], .totals_at(scn, y)[["other"]]))
  }))
  totals$total <- totals$co2 + totals$other

  checks <- do.call(rbind, lapply(years, function(y) {
    ref_total <- .totals_at(ref, y)[["total"]]
    scn_total <- .totals_at(scn, y)[["total"]]
    wedge_sum <- sum(wedges$abatement[wedges$year == y])
    data.frame(year = y, reference = ref_total, scenario = scn_total,
               wedge_sum = wedge_sum, gap = ref_total - wedge_sum - scn_total)
  }))

  notes <- .missing_notes(ref, scn)
  notes <- c(notes, .co2_crosscheck(ref, reference, years), .co2_crosscheck(scn, scenario, years))

  structure(
    list(wedges = wedges, totals = dplyr::as_tibble(totals), checks = dplyr::as_tibble(checks),
         notes = notes,
         meta = list(reference = reference, scenario = scenario,
                     region = if (is.null(region)) "All regions" else paste(region, collapse = ", "))),
    class = "gcam_wedges"
  )
}

# Compares our CO2 with GCAM's own regional total. Depending on the version, that
# total may or may not include resource production, so both are accepted. Returns
# at most one note per scenario.
.co2_crosscheck <- function(facts, name, years) {
  if (is.null(facts$co2_region)) return(character(0))
  sector <- vapply(years, function(y) .value_at(facts$co2, y), numeric(1))
  resource <- vapply(years, function(y) .value_at(facts$resource, y), numeric(1))
  gcam <- vapply(years, function(y) .value_at(facts$co2_region, y), numeric(1))
  allowed <- pmax(abs(gcam) * 0.01, 0.1)

  if (all(abs(sector + resource - gcam) <= allowed)) return(character(0))
  if (all(abs(sector - gcam) <= allowed)) {
    return(sprintf(paste0("%s: GCAM's 'CO2 emissions by region' leaves out resource production in this file. ",
                          "The chart includes it (%.1f MtCO2 in %d)."),
                   name, resource[length(years)], years[length(years)]))
  }
  worst <- which.max(abs(sector + resource - gcam))
  note <- sprintf("%s %d: sector and resource CO2 (%.1f Mt) differs from 'CO2 emissions by region' (%.1f Mt) by more than 1%%.",
                  name, years[worst], sector[worst] + resource[worst], gcam[worst])
  if (is.null(facts$resource) && all(gcam - sector >= -allowed)) {
    note <- paste(note, "The resource production query is missing, which likely accounts for the difference,",
                  "so the totals leave out resource production emissions.")
  }
  note
}

#' Wedges as a table with one column per year
#' @param wedges A `gcam_wedges` object, or a `gcam_cumulative` object (one
#'   column for the period).
#' @return A tibble with `group`, `wedge` and one column per year (MtCO2e).
#' @export
wedge_table <- function(wedges) {
  if (inherits(wedges, "gcam_cumulative")) {
    out <- wedges$wedges
    names(out)[names(out) == "abatement"] <- sprintf("%d-%d", wedges$meta$from, wedges$meta$to)
    return(dplyr::arrange(out, .data$group))
  }
  out <- tidyr::pivot_wider(wedges$wedges, names_from = "year", values_from = "abatement")
  dplyr::arrange(out, .data$group)
}

#' @export
print.gcam_wedges <- function(x, ...) {
  cat(sprintf("GCAM wedges: %s vs %s (%s)\n", x$meta$reference, x$meta$scenario, x$meta$region))
  cat("Years:", paste(unique(x$wedges$year), collapse = ", "), "\n")
  cat(sprintf("Largest closure gap: %.2e MtCO2e\n", max(abs(x$checks$gap))))
  if (length(x$notes)) cat("Notes:\n", paste0("  - ", x$notes, "\n"), sep = "")
  invisible(x)
}
