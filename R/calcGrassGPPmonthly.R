#' @title calcGrassGPPmonthly
#'
#' @description Calculates monthly gross primary production (GPP) of grassland
#'              under irrigated and rainfed conditions based on LPJmL inputs.
#'
#' @param selectyears   Years to be returned
#' @param lpjml         LPJmL version required for respective inputs: natveg or crop
#' @param climatetype   Switch between different climate scenarios or
#'                      historical baseline "GSWP3-W5E5:historical"
#' @param interannual   FALSE: smoothed and harmonized grass GPP (default);
#'                      TRUE: smoothed and harmonized grass GPP plus the year-to-year
#'                      deviations of the raw LPJmL data from their own smoothed trend
#'                      (keeps interannual variability consistent with the harmonized trend)
#'
#' @return magpie object in cellular resolution
#' @author Felicitas Beier, Jens Heinke
#'
#' @examples
#' \dontrun{
#' calcOutput("GrassGPPmonthly", aggregate = FALSE)
#' }
#'
#' @importFrom madrat calcOutput
#' @importFrom magclass dimSums getItems new.magpie getSets add_dimension

calcGrassGPPmonthly <- function(selectyears, lpjml, climatetype, interannual = FALSE) {

  ####################
  ### Read in data ###
  ####################
  # To Do: discuss with Jens:
  # Jens: is monthly grass GPP the same for cropsIr and cropsRf runs? (i.e., is separation not necessary?)
  # maybe this function is not necessary then... (only calcGrassGPPyearly)

  .monthlyGPP <- function(subtype) {
    # smoothed and harmonized monthly grass GPP (in tDM/ha)
    x <- calcOutput("LPJmLHarmonize", subtype = subtype,
                    years = selectyears, monthly = TRUE,
                    lpjmlversion = lpjml, climatetype = climatetype,
                    aggregate = FALSE)
    if (interannual) {
      # year-to-year deviation of the raw data from their own smoothed trend (in tDM/ha)
      raw      <- calcOutput("LPJmLTransform", subtype = subtype, stage = "raw:cut",
                             years = selectyears, monthly = TRUE,
                             lpjmlversion = lpjml, climatetype = climatetype,
                             aggregate = FALSE)
      smoothed <- calcOutput("LPJmLTransform", subtype = subtype, stage = "smoothed:cut",
                             years = selectyears, monthly = TRUE,
                             lpjmlversion = lpjml, climatetype = climatetype,
                             aggregate = FALSE)
      x <- x + (raw - smoothed)[, , getItems(x, dim = 3)]
      x[x < 0] <- 0
    }
    return(x)
  }
  # monthly irrigated and rainfed grass GPP (in tDM/ha)
  monthlyIrrigated <- .monthlyGPP("cropsIR:gpp_grass_ir")
  monthlyRainfed   <- .monthlyGPP("cropsRF:gpp_grass_rf")

  ####################
  ### Calculations ###
  ####################
  # Monthly grass GPP
  monthlyRainfed   <- add_dimension(monthlyRainfed,
                                    add = "irrigation", nm = "rainfed")
  monthlyIrrigated <- add_dimension(monthlyIrrigated,
                                    add = "irrigation", nm = "irrigated")

  ##############
  ### Return ###
  ##############
  unit        <- "tDM per ha"
  description <- "irrigated and rainfed gross primary production (GPP) of grass"

  out                  <- mbind(monthlyRainfed, monthlyIrrigated)
  getSets(out)["d3.2"] <- "month"
  description          <- paste0(description, " per month")

  ##############
  ### Checks ###
  ##############
  if (any(is.na(out))) {
    stop("calcGrassGPPmonthly produced NA values")
  }
  if (any(out < 0)) {
    stop("calcGrassGPPmonthly produced negative values")
  }

  return(list(x            = out,
              weight       = NULL,
              unit         = unit,
              description  = description,
              isocountries = FALSE))
}
