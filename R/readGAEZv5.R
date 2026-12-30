#' @title readGAEZv5
#' @description Read GAEZ version 5 data (20-year averages) and aggregate it
#'              from 5 arcmin to 0.5 degree. Class variables (multi-cropping classes MCR, MCI)
#'              are aggregated with the most frequent class (modal), all other variables with
#'              the mean. Cells without data are set to 0.
#'              The year of the returned object is the centre of the 20-year period.
#'              Future periods are masked with the land mask of the historical file (HP0120).
#' @param subtype Data set as "<variable>:<period>:<climate>:<scenario>",
#'                e.g. "MCR:FP6180:MRI-ESM2-0:SSP370" (see downloadGAEZv5)
#' @return MAgPIE object at 0.5 degree cellular level
#' @author Felicitas Beier
#'
#' @examples
#' \dontrun{
#' readSource("GAEZv5", subtype = "MCR:FP6180:MRI-ESM2-0:SSP370", convert = "onlycorrect")
#' }
#'
#' @importFrom magclass as.magpie getCells getNames getYears getSets
#' @importFrom terra rast aggregate extract mask

readGAEZv5 <- function(subtype = "MCR:HP0120:AGERA5:HIST") {

  x <- toolSplitSubtype(subtype, list(variable = NULL, period = NULL, climate = NULL, scenario = NULL))
  # centre year of the 20-year periods
  periodYear <- c(HP8100 = 1990, HP0120 = 2010, FP2140 = 2030,
                  FP4160 = 2050, FP6180 = 2070, FP8100 = 2090)

  file <- paste("GAEZ-V5", paste0("RES01-", x$variable), x$period, x$climate, x$scenario, "tif", sep = ".")
  r    <- rast(file)

  classVar <- x$variable %in% c("MCR", "MCI")
  # class values outside 0-8 mark missing data (some files use 128 instead of the declared 255)
  if (classVar) {
    r[r > 8] <- NA
  }
  # Future files have values over the ocean (e.g. class 0): land mask of the historical file
  if (startsWith(x$period, "FP")) {
    landMask <- rast(paste("GAEZ-V5", paste0("RES01-", x$variable), "HP0120", "AGERA5", "HIST", "tif", sep = "."))
    if (classVar) {
      landMask[landMask > 8] <- NA
    }
    r <- terra::mask(r, landMask)
  }

  # aggregate from 5 arcmin to 0.5 degree
  r <- terra::aggregate(r, fact = 6, fun = ifelse(classVar, "modal", "mean"), na.rm = TRUE)

  # transform to MAgPIE object on the 0.5 degree land cells
  map <- toolGetMappingCoord2Country(pretty = TRUE)
  out <- as.magpie(terra::extract(r, map[c("lon", "lat")])[, -1], spatial = 1)
  getCells(out) <- paste(map$coords, map$iso, sep = ".")
  getYears(out) <- periodYear[[x$period]]
  getNames(out) <- x$variable
  getSets(out)  <- c("x.y.iso", "year", "data")
  out[is.na(out)] <- 0

  return(out)
}
