#' @title calcGrowingPeriodMonths
#'
#' @description Calculates which gridcell-specific months in which
#'              growing conditions are favorable for crop growth
#'              based on monthly grass GPP
#'
#' @param selectyears    Years to be returned
#' @param lpjml          LPJmL version required for respective inputs: natveg or crop
#' @param climatetype    Switch between different climate scenarios or
#'                       historical baseline "GSWP3-W5E5:historical"
#' @param minThreshold   Threshold of monthly grass GPP to be classified as
#'                       growing period month
#'                       Unit of the threshold is gC/m^2.
#'                       Default: 140gC/m^2
#'                       Note: the default value is calibrated for LPJmL version 5.10.0-m5
#'                             to reflect the multiple cropping suitability of GAEZ v5
#'                             (historical period 2001-2020) on current cropland.
#'                             Monthly grass GPP of LPJmL 5.10.0-m5 is about 40% higher than
#'                             in LPJmL 5.9.16, for which 100gC/m^2 reproduced GAEZ v4.
#'                             Other LPJmL versions may require an adjustment of the threshold.
#' @param interannual    FALSE: based on smoothed grass GPP (default);
#'                       TRUE: based on grass GPP including interannual variability
#'                       (see calcGrassGPPmonthly)
#'
#' @return magpie object in cellular resolution
#' @author Felicitas Beier, Jens Heinke
#'
#' @examples
#' \dontrun{
#' calcOutput("GrowingPeriodMonths", aggregate = FALSE)
#' }
#'
#' @importFrom madrat calcOutput
#' @importFrom magclass setYears getSets mbind getItems new.magpie
#'

calcGrowingPeriodMonths <- function(selectyears, lpjml, climatetype,
                                    minThreshold = 140, interannual = FALSE) {
  ####################
  ### Definitions  ###
  ####################
  # Transformation factor for grass (gC/m^2 -> tDM/ha)
  yieldTransform <- 0.01 / 0.45

  ####################
  ### Read in data ###
  ####################
  # monthly grass GPP (in tDM/ha)
  grassGPPmonth <- setYears(calcOutput("GrassGPPmonthly",
                                       lpjml = lpjml, climatetype = climatetype,
                                       selectyears = selectyears, interannual = interannual,
                                       aggregate = FALSE),
                            selectyears)

  ####################
  ### Calculations ###
  ####################
  # Calculate growing period
  grper       <- grassGPPmonth
  grper[, , ] <- 0
  # Classification as growing period month when monthly grass GPP > 100gC/m^2
  thresholdLGP <- minThreshold * yieldTransform
  grper[grassGPPmonth >= thresholdLGP] <- 1

  ##############
  ### Checks ###
  ##############
  if (any(is.na(grper))) {
    stop("mrland::calcGrowingPeriodMonths produced NA values")
  }
  if (any(grper < 0)) {
    stop("mrland::calcGrowingPeriodMonths produced negative values")
  }
  if (!all(grper %in% c(0, 1))) {
    stop("Problem in mrland::calcGrowingPeriodMonths: Value should be 0 or 1!")
  }

  ##############
  ### Return ###
  ##############
  unit        <- "boolean"
  description <- paste0("Classification of months as growing period month ",
                        "under irrigated and rainfed conditions. ",
                        "1 = suitable for crop growth, 0 = not suitable for crop growth")

  return(list(x            = grper,
              weight       = NULL,
              unit         = unit,
              description  = description,
              isocountries = FALSE))
}
