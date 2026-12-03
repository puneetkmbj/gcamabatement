# GCAM query names differ slightly between versions, so each role lists the
# names to try, in order of preference.
.query_aliases <- list(
  co2_sector = c(
    # "no bio" first: in the other queries biomass growth shows up as negative
    # emissions of supply sectors such as "regional biomass", and its combustion
    # as emissions of the sectors burning it, which distorts the sector split.
    "CO2 emissions by sector (no bio) (excluding resource production)",
    "CO2 emissions by sector (no bio)",
    "CO2 emissions by assigned sector (no bio)",
    "CO2 emissions by sector (excluding resource production)",
    "CO2 emissions by sector"
  ),
  co2_region = "CO2 emissions by region",
  co2_resource = "CO2 emissions by resource production",
  luc = c("LUC emissions by region", "LUC emissions by LUT"),
  nonco2 = c("nonCO2 emissions by region", "nonCO2 emissions by sector"),
  elec_gen = "elec gen by gen tech",
  final_energy = "final energy consumption by sector and fuel",
  floorspace = "building floorspace",
  sequestration = "CO2 sequestration by tech",
  industry_output = "industry primary output by sector",
  transport_energy = "transport final energy by mode and fuel",
  # Not the "(new)" queries: those count only what was built in that period, not
  # the whole fleet or plant stock.
  transport_service = c(
    "transport service output by tech",
    "transport service output by tech and vintage"
  ),
  transport_tech_energy = c(
    "transport final energy by tech and vintage",
    "transport final energy by tech and fuel",
    "transport final energy by tech"
  )
)

.query_purpose <- c(
  co2_sector = "Sector CO2 totals",
  co2_region = "Cross-check of total CO2",
  co2_resource = "Resource Production bar",
  luc = "LUC bar",
  nonco2 = "CH4, N2O and F-Gases",
  elec_gen = "Grid emissions factor; Nuclear and Power CCS wedges",
  final_energy = "Building and industry electricity and hydrogen wedges",
  floorspace = "Cooling efficiency wedge",
  sequestration = "Industry CCS wedge, and the BECCS, biochar and ocean capture wedges in CDR",
  industry_output = "Industrial Activity wedge",
  transport_energy = "Transport emissions intensities",
  transport_service = "EV, hybrid, public transport and avoided travel wedges",
  transport_tech_energy = "Fuel actually saved by hybrids"
)

.required_roles <- c("co2_sector", "luc", "nonco2")

#' GCAM queries used by the package
#'
#' Queries marked as required must be in the project file. If an optional query
#' is missing, the wedges that depend on it are folded into their sector's
#' total and a note is added to the result.
#'
#' @return A data frame with one row per query role.
#' @export
required_queries <- function() {
  data.frame(
    role = names(.query_aliases),
    query = vapply(.query_aliases, `[`, character(1), 1),
    required = names(.query_aliases) %in% .required_roles,
    used_for = unname(.query_purpose[names(.query_aliases)]),
    row.names = NULL
  )
}

#' Read a GCAM project file
#'
#' @param path Path to a `.dat` project file written by rgcam.
#' @return An rgcam project.
#' @export
read_gcam_project <- function(path) {
  if (!file.exists(path)) stop("Project file not found: ", path, call. = FALSE)
  rgcam::loadProject(path)
}

#' List the scenarios in a project
#' @param project An rgcam project.
#' @return A character vector of scenario names.
#' @export
list_scenarios <- function(project) names(project)

#' List the regions in a project
#' @param project An rgcam project.
#' @return A sorted character vector of region names.
#' @export
list_regions <- function(project) {
  for (scenario in names(project)) {
    query <- .find_query(project, scenario, "co2_sector")
    if (!is.na(query)) return(sort(unique(project[[scenario]][[query]]$region)))
  }
  character(0)
}

#' List the GCAM sectors in a project and their chart sector
#'
#' Shows which chart sector each GCAM sector with CO2 emissions is assigned to,
#' to help choose `sector_overrides` in [compute_wedges()].
#'
#' @param project An rgcam project, or the path to a `.dat` file.
#' @param sector_overrides Optional overrides to apply, as in [compute_wedges()].
#' @return A data frame with `sector` and `group`, sorted by group and sector.
#' @export
#' @examples
#' head(list_sectors(example_project()))
list_sectors <- function(project, sector_overrides = NULL) {
  project <- .as_project(project)
  sectors <- character(0)
  for (scenario in names(project)) {
    query <- .find_query(project, scenario, "co2_sector")
    if (!is.na(query)) sectors <- union(sectors, unique(project[[scenario]][[query]]$sector))
  }
  out <- data.frame(sector = sectors, group = .classify_sector(sectors, sector_overrides), stringsAsFactors = FALSE)
  out$group <- factor(out$group, levels = intersect(.group_order, unique(out$group)))
  out <- out[order(out$group, out$sector), ]
  out$group <- as.character(out$group)
  rownames(out) <- NULL
  out
}

#' Chart sectors that GCAM sectors can be moved to
#' @return A character vector.
#' @export
chart_sectors <- function() c("Power", "Buildings", "Industry", "Transport", "CDR")

.as_project <- function(project) {
  if (is.character(project) && length(project) == 1) return(read_gcam_project(project))
  project
}

# Some query files have stray spaces in query names, so names are compared trimmed.
.match_query <- function(project, scenario, names_wanted) {
  available <- names(project[[scenario]])
  hits <- match(names_wanted, trimws(available))
  available[hits[!is.na(hits)]][1]
}

.find_query <- function(project, scenario, role) {
  .match_query(project, scenario, .query_aliases[[role]])
}

# Used when a database was queried without the single industry output query.
.industry_product_queries <- c(
  "cement production by region",
  "fertilizer production by region",
  "iron and steel production by region",
  "aluminum production by region"
)

# Sectors whose output follows another sector's product.
.output_proxy <- c("process heat cement" = "cement", "alumina" = "aluminum")

.get_industry_products <- function(project, scenario, region) {
  parts <- lapply(.industry_product_queries, function(name) {
    query <- .match_query(project, scenario, name)
    if (is.na(query)) return(NULL)
    data <- as.data.frame(project[[scenario]][[query]])
    if (!is.null(region)) data <- data[data$region %in% region, , drop = FALSE]
    data[, c("sector", "year", "value")]
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) return(NULL)
  do.call(rbind, parts)
}

.get_query <- function(project, scenario, role, region = NULL) {
  query <- .find_query(project, scenario, role)
  if (is.na(query)) {
    if (role %in% .required_roles) {
      stop("Scenario '", scenario, "' is missing a required query: '",
           .query_aliases[[role]][1], "'.", call. = FALSE)
    }
    return(NULL)
  }
  data <- as.data.frame(project[[scenario]][[query]])
  if (!is.null(region)) data <- data[data$region %in% region, , drop = FALSE]
  data
}
