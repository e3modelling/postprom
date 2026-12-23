#' Report investments
#'
#' This function reports a first electricity-focused set of investments and system costs
#' variables from OPEN-PROM output. Investment is calculated from gross new
#' nominal electricity capacity additions and overnight power generation capital
#' cost. Capital cost reuses the model's annualized CAPEX and fixed-cost variable.
#' Policy cost reports active economy-module subsidy spending.
#'
#' @param path Character string specifying the file path to the GDX data file.
#' @param regions Character vector of region names used to subset the data.
#' @param years Character vector of years to include in the report.
#'
#' @return A magpie object with IAMC-style investment, capital-cost, and policy-cost variables.
#'
#' @examples
#' \dontrun{
#' result <- reportInvestments(
#'   system.file("extdata", "blabla.gdx", package = "postprom"),
#'   regions = c("MEA"),
#'   years = c("y2030", "y2040", "y2050")
#' )
#' }
#'
#' @importFrom gdx readGDX
#' @importFrom magclass getItems add_dimension mbind
#' @importFrom dplyr %>% rename
#' @importFrom gdxrrw rgdx.set
#' @export
reportInvestments <- function(path, regions, years) {
  newCapacity <- readGDX(path, "V04NewCapElec", field = "l")[regions, years, ]
  availability <- readGDX(path, "i04AvailRate", field = "l")[regions, years, ]
  overnightCost <- readGDX(path, "i04GrossCapCosSubRen", field = "l")[regions, years, ]
  i05CostCapH2Prod <- readGDX(path, "i05CostCapH2Prod", field = "l")[regions, years, ]
  VmCapH2 <- readGDX(path, "VmCapH2", field = "l")[regions, years, ]
  i05AvailH2Prod <- readGDX(path, "i05AvailH2Prod", field = "l")[regions, years, ]
  H2TECH <- rgdx.set(path, "H2TECH", te = TRUE)
  capitalCost <- readGDX(path, "i04GrossCapCosSubRen", field = "l")[regions, years, ] * 1000 #kUS$2015 to US$2015

  nominalNewCapacity <- newCapacity / availability
  nominalNewCapacity[!is.finite(nominalNewCapacity)] <- 0

  investment <- nominalNewCapacity * overnightCost
  imCGI <- try(readGDX(path, "imCGI", field = "l")[regions, years, ], silent = TRUE)
  if (!inherits(imCGI, "try-error")) {
    investment <- investment * imCGI
  }
  investment[!is.finite(investment)] <- 0
  investment <- RenametoTECH(path, investment)
  getItems(investment, 3) <- paste0("Investment|Energy Supply|Electricity|", getItems(investment, 3))
  investment <- add_dimension(investment, dim = 3.2, add = "unit", nm = "billion US$2015/yr")

  capitalCost <- RenametoTECH(path, capitalCost)
  getItems(capitalCost, 3) <- paste0("Capital Cost|Electricity|", getItems(capitalCost, 3))
  capitalCost <- add_dimension(capitalCost, dim = 3.2, add = "unit", nm = "US$2015/kW")

  subsidyTotal <- readGDX(path, "V11SubsiTot", field = "l")[regions, years, ]
  netSubsidyTax <- readGDX(path, "VmNetSubsiTax", field = "l")[regions, years, ]
  policyCost <- subsidyTotal - netSubsidyTax
  policyCost[!is.finite(policyCost)] <- 0
  getItems(policyCost, 3) <- "Policy Cost|Energy System"
  policyCost <- add_dimension(policyCost, dim = 3.2, add = "unit", nm = "million US$2015/yr")
  
  
  ###Investment Energy Supply Hydrogen
  InvestmentH2 <- i05CostCapH2Prod * VmCapH2 / i05AvailH2Prod
  InvestmentH2 <- toolAggregate(InvestmentH2, dim = 3, rel = H2TECH, from = "STECH", to = ".te")
  getItems(InvestmentH2, 3) <- paste0("Investment|Energy Supply|Hydrogen|", getItems(InvestmentH2, 3))
  InvestmentH2 <- InvestmentH2 * 10^-6
  InvestmentH2 <- add_dimension(InvestmentH2, dim = 3.2, add = "unit", nm = "million US$2015/yr")
  
  return(mbind(investment, capitalCost, policyCost, InvestmentH2))
}

# Helper ----------------------------------------------------------------------------------------
RenametoTECH <- function(path, prod) {
  mapSEC <- data.frame(
    i = c("ATHLGN", "ATHCOAL", "ATHGAS", "ATHBMSWAS", "ATHBMSCCS", "ATHOIL",
          "PGLHYD", "PGSHYD", "PGAWND", "PGSOL", "PGCSP", "PGOTHREN",
          "PGANUC", "ATHCOALCCS", "ATHLGNCCS", "ATHGASCCS", "PGAWNO", "PGH2F"),
    
    te = c("Lignite|w/o CCS", "Coal|w/o CCS","Gas|w/o CCS", "Biomass|w/o CCS","Biomass|w/ CCS", "Oil",
           "Hydro|Large", "Hydro|Small", "Wind|Onshore", "Solar|PV","Solar|CSP", "Geothermal",
           "Nuclear","Coal|w/ CCS", "Lignite|w/ CCS","Gas|w/ CCS", "Wind|Offshore","Hydrogen"))
  
  prod <- toolAggregate(prod, dim = 3, rel = mapSEC, from = "i", to = "te")
  return(prod)
}