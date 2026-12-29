#' @title calcMulticroppingReliability
#'
#' @description Share of years in which a grid cell is suitable for multiple cropping
#'              under rainfed and irrigated conditions. The suitability of each year is
#'              based on grass GPP including interannual variability
#'              (see calcMulticroppingSuitability with interannual = TRUE).
#'              For each selected year, the share is calculated over a window of years
#'              ending window/2 years after the selected year
#'              (e.g. window = 30: 2056-2085 for 2070).
#'
#' @param selectyears   Years to be returned
#' @param lpjml         LPJmL version required for respective inputs: natveg or crop
#' @param climatetype   Switch between different climate scenarios or
#'                      historical baseline "GSWP3-W5E5:historical"
#' @param window        Number of years over which the share is calculated
#' @param sectoral      "kcr" MAgPIE crops, and "lpj" LPJmL crops
#'
#' @return magpie object in cellular resolution
#' @author Felicitas Beier
#'
#' @examples
#' \dontrun{
#' calcOutput("MulticroppingReliability", selectyears = c(2010, 2050, 2070),
#'            lpjml = "lpjml5.10.0-m5", climatetype = "MRI-ESM2-0:ssp370",
#'            aggregate = FALSE)
#' }
#'
#' @importFrom madrat calcOutput
#' @importFrom magclass mbind setYears dimSums

calcMulticroppingReliability <- function(selectyears, lpjml, climatetype,
                                         window = 30, sectoral = "kcr") {

  if (window %% 2 != 0) {
    stop("calcMulticroppingReliability: window must be an even number of years")
  }
  years <- as.integer(gsub("y", "", selectyears))
  # years of the window for each selected year
  windowYears <- lapply(years, function(y) seq(y - window / 2 + 1, y + window / 2))

  # yearly multiple cropping suitability including interannual variability (boolean)
  suitYearly <- calcOutput("MulticroppingSuitability",
                           selectyears = paste0("y", sort(unique(unlist(windowYears)))),
                           lpjml = lpjml, climatetype = climatetype,
                           suitability = "endogenous", sectoral = sectoral,
                           interannual = TRUE, aggregate = FALSE)

  # share of suitable years in the window
  out <- mbind(lapply(seq_along(years), function(i) {
    setYears(dimSums(suitYearly[, paste0("y", windowYears[[i]]), ], dim = 2) / window,
             paste0("y", years[i]))
  }))

  ##############
  ### Checks ###
  ##############
  if (any(is.na(out))) {
    stop("calcMulticroppingReliability produced NA values")
  }
  if (any(out < 0) || any(out > 1)) {
    stop("calcMulticroppingReliability produced values outside 0-1")
  }

  return(list(x            = out,
              weight       = NULL,
              unit         = "1",
              description  = paste0("Share of years (window of ", window, " years) in which ",
                                    "multiple cropping is suitable under rainfed and irrigated conditions"),
              isocountries = FALSE))
}
