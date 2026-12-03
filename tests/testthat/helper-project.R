# A small two-scenario project with made-up numbers, for tests that need no file.
fake_scenario <- function(name, power, bld, ind, trn, ch4, luc = 1, optional = TRUE) {
  years <- c(2015, 2030, 2040)
  grow <- function(v) v * c(1, 1.5, 2)
  base <- function(extra) {
    do.call(rbind, lapply(seq_len(nrow(extra)), function(i) {
      data.frame(Units = extra$Units[i], scenario = name, region = "R1", extra[i, setdiff(names(extra), c("Units", "v")), drop = FALSE],
                 year = years, value = grow(extra$v[i]), row.names = NULL)
    }))
  }
  q <- list()
  q[["CO2 emissions by sector (no bio) (excluding resource production)"]] <- base(data.frame(
    Units = "MTC", sector = c("electricity", "comm cooling", "cement", "trn_pass_road", "trn_shipping_intl", "airCO2"),
    v = c(power, bld, ind, trn, 1, 0), stringsAsFactors = FALSE))
  q[["CO2 emissions by resource production"]] <- base(data.frame(
    Units = "MTC", resource = "crude oil", v = 2, stringsAsFactors = FALSE))
  q[["CO2 emissions by region"]] <- transform(
    aggregate(value ~ year, rbind(q[[1]][, c("year", "value")], q[[2]][, c("year", "value")]), sum),
    Units = "MTC", scenario = name, region = "R1")
  q[["LUC emissions by region"]] <- data.frame(
    Units = "MtC/yr", scenario = name, region = "R1", landleaf = "All",
    year = c(2015, 2020, 2030, 2040, 2100), value = luc)
  q[["nonCO2 emissions by region"]] <- base(data.frame(
    Units = c("Tg", "Gg", "Tg"), ghg = c("CH4", "HFC134a", "BC"), v = c(ch4, 10, 99), stringsAsFactors = FALSE))
  if (optional) {
    q[["elec gen by gen tech"]] <- base(data.frame(
      Units = "EJ", subsector = c("gas", "nuclear"), technology = c("gas (CC)", "Gen_III"), v = c(1, 0.1), stringsAsFactors = FALSE))
    q[["final energy consumption by sector and fuel"]] <- base(data.frame(
      Units = "EJ", sector = c("comm cooling", "cement"), input = c("electricity", "gas"), v = c(0.5 * bld / 5, 1), stringsAsFactors = FALSE))
  }
  q
}

fake_project <- function(optional = TRUE) {
  list(
    Base = fake_scenario("Base", power = 50, bld = 5, ind = 30, trn = 20, ch4 = 3, optional = optional),
    Policy = fake_scenario("Policy", power = 20, bld = 4, ind = 35, trn = 15, ch4 = 2, luc = -2, optional = optional)
  )
}
