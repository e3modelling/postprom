#' Process and Aggregate Cost Abatement Data
#'
#' This function processes and aggregates cost abatement data from a GDX file,
#' converting it to a standardized format and attaching proper units.
#'
#' @param path The file path to the GDX data file.
#' @param regions A character vector of region names to filter data.
#' @return A magpie object containing processed cost abatement data with proper units.
#'
#' @examples
#' \dontrun{
#' result <- reportCostAbate(path_gdx, c("MEA"))
#' }
#' @importFrom gdx readGDX
#' @importFrom magclass getItems add_dimension
#' @export
#' Process and Aggregate Cost Abatement Data
#'
#' This function processes and aggregates cost abatement data from a GDX file,
#' converting it to a standardized format and attaching proper units.
#'
#' @param path The file path to the GDX data file.
#' @param regions A character vector of region names to filter data.
#' @return A magpie object containing processed cost abatement data with proper units.
#'
#' @examples
#' \dontrun{
#' result <- reportCostAbate(path_gdx, c("MEA"))
#' }
#' @importFrom gdx readGDX
#' @importFrom magclass getItems add_dimension
#' @export
reportCostAbate <- function(path, regions, years) {

  CostAbate <- readGDX(path, "V07CostAbateBySrcRegTim",field = "l")[regions, years, ]

  # Sum across all abatement sources for each country and year
  CostAbate <- dimSums(CostAbate, dim = 3)
  
  usd2015to2010 <- 1 / 1.087  # 1.087 is from calcIEnvPolicies.R (line 61) in mrprom, used to convert 2010 to 2015 USD
  CostAbate <- CostAbate * usd2015to2010

  # Assign variable name
  getItems(CostAbate, 3) <- "Policy Cost|Area under MAC Curve"

  # Add unit
  CostAbate <- add_dimension(
    CostAbate,
    dim = 3.2,
    add = "unit",
    nm = "billion USD_2010/yr"
  )

  return(CostAbate)
}