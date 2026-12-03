.co2_per_c <- 44 / 12
.twh_per_ej <- 277.778

.sum_by <- function(data, by) {
  dplyr::summarise(dplyr::group_by(data, dplyr::across(dplyr::all_of(by))),
                   value = sum(.data$value, na.rm = TRUE), .groups = "drop")
}

# Tidy, unit-converted inputs for one scenario. Optional parts are NULL when the
# query is not in the project.
.build_facts <- function(project, scenario, region, overrides, gwp) {
  get <- function(role) .get_query(project, scenario, role, region)
  facts <- list()

  co2 <- get("co2_sector")
  co2$value <- co2$value * .co2_per_c
  co2 <- .sum_by(co2, c("sector", "year"))
  co2$group <- .classify_sector(co2$sector, overrides)
  facts$co2 <- co2
  facts$co2_with_bio <- !grepl("no bio", .find_query(project, scenario, "co2_sector"), fixed = TRUE)

  resource <- get("co2_resource")
  if (!is.null(resource)) {
    resource$value <- resource$value * .co2_per_c
    facts$resource <- .sum_by(resource, "year")
  }

  region_total <- get("co2_region")
  if (!is.null(region_total)) {
    region_total$value <- region_total$value * .co2_per_c
    facts$co2_region <- .sum_by(region_total, "year")
  }

  # LUC can be on a different time step, so missing years are interpolated later.
  luc <- get("luc")
  luc$value <- luc$value * .co2_per_c
  facts$luc <- .sum_by(luc, "year")

  nonco2 <- get("nonco2")
  nonco2 <- merge(nonco2, gwp, by = "ghg")
  # Most gases are reported in Tg (= Mt); F-gases are usually reported in Gg.
  to_mt <- ifelse(nonco2$Units == "Gg", 1e-3, 1)
  nonco2$value <- nonco2$value * to_mt * nonco2$gwp
  facts$nonco2 <- .sum_by(nonco2, c("family", "year"))

  gen <- get("elec_gen")
  if (!is.null(gen)) {
    gen$value <- gen$value * ifelse(gen$Units == "EJ", .twh_per_ej, 1)
    facts$gen <- .sum_by(gen, c("subsector", "technology", "year"))
  }

  final_energy <- get("final_energy")
  if (!is.null(final_energy)) {
    final_energy <- .sum_by(final_energy, c("sector", "input", "year"))
    final_energy$group <- .classify_sector(final_energy$sector, overrides)
    facts$final_energy <- final_energy
  }

  floorspace <- get("floorspace")
  if (!is.null(floorspace)) {
    floorspace$node <- ifelse(grepl("^comm", floorspace$building), "comm", "resid")
    facts$floorspace <- .sum_by(floorspace, c("node", "year"))
  }

  sequestration <- get("sequestration")
  if (!is.null(sequestration)) {
    sequestration$value <- sequestration$value * .co2_per_c
    sequestration$kind <- .removal_kind(sequestration$sector, sequestration$technology)

    # Biogenic carbon stored by BECCS or biochar is netted into the emissions of
    # the sector that stores it. It is moved to CDR: added back to that sector and
    # counted as a negative emission of its own, so totals do not change.
    biogenic <- sequestration[sequestration$kind %in% c("BECCS", "Biochar"), , drop = FALSE]
    if (nrow(biogenic)) {
      origin <- .sum_by(biogenic, c("sector", "year"))
      origin$group <- .classify_sector(origin$sector, overrides)
      removal <- .sum_by(biogenic, c("kind", "year"))
      removal <- data.frame(sector = paste0(.removal_prefix, removal$kind), year = removal$year,
                            value = -removal$value, group = "CDR")
      co2 <- rbind(facts$co2, origin[, names(facts$co2)], removal[, names(facts$co2)])
      groups <- unique(co2[, c("sector", "group")])
      co2 <- merge(.sum_by(co2, c("sector", "year")), groups, by = "sector")
      facts$co2 <- dplyr::as_tibble(co2[, c("sector", "year", "value", "group")])
    }

    ocean <- sequestration[sequestration$kind == "Ocean", , drop = FALSE]
    facts$ocean_capture <- .sum_by(ocean, "year")

    # Fossil and process CCS only. Technologies without "CCS" (for example
    # "refined liquids" in feedstocks) are carbon stored in products, not capture.
    ccs <- sequestration[sequestration$kind == "Fossil CCS", , drop = FALSE]
    ccs <- .sum_by(ccs, c("sector", "year"))
    ccs$group <- .classify_sector(ccs$sector, overrides)
    facts$sequestration <- ccs
  }

  output <- get("industry_output")
  if (is.null(output)) {
    output <- .get_industry_products(project, scenario, region)
    facts$partial_industry_output <- !is.null(output)
  }
  if (!is.null(output)) facts$output <- .sum_by(output, c("sector", "year"))

  energy <- get("transport_energy")
  if (!is.null(energy)) {
    energy$group <- .mode_group(energy$mode)
    facts$transport_energy <- .sum_by(energy, c("group", "input", "year"))
  }

  service <- get("transport_service")
  if (!is.null(service)) {
    # Technology names can carry a vintage, as in "BEV,year=2030".
    service$technology <- sub(",year=.*$", "", service$technology)
    # "road", "LDV" and "4W" are nesting levels that repeat the modes below them.
    service <- service[!service$technology %in% c("road", "LDV", "4W", "Cycle", "Walk"), , drop = FALSE]
    service$group <- .mode_group(service$subsector)
    service <- service[!is.na(service$group), , drop = FALSE]
    facts$service <- .sum_by(service, c("group", "technology", "year"))
  }

  tech_energy <- get("transport_tech_energy")
  if (!is.null(tech_energy)) {
    # Technology names can carry a vintage, as in "BEV,year=2030".
    tech_energy$technology <- sub(",year=.*$", "", tech_energy$technology)
    # The mode column is "subsector" or "mode", depending on the GCAM version.
    mode_column <- if ("subsector" %in% names(tech_energy)) "subsector" else "mode"
    tech_energy$group <- .mode_group(tech_energy[[mode_column]])
    tech_energy <- tech_energy[!is.na(tech_energy$group), , drop = FALSE]
    facts$tech_energy <- .sum_by(tech_energy, c("group", "technology", "year"))
  }

  facts
}

.value_at <- function(data, year, keep = NULL) {
  if (is.null(data)) return(0)
  rows <- data$year == year
  if (!is.null(keep)) rows <- rows & keep
  sum(data$value[rows], na.rm = TRUE)
}

.luc_at <- function(luc, year) {
  stats::approx(luc$year, luc$value, xout = year, rule = 2)$y
}

# Total emissions by gas group for one scenario and year.
.totals_at <- function(facts, year) {
  co2 <- .value_at(facts$co2, year) + .value_at(facts$resource, year)
  luc <- .luc_at(facts$luc, year)
  nonco2 <- .value_at(facts$nonco2, year)
  c(co2 = co2 + luc, other = nonco2, total = co2 + luc + nonco2)
}
