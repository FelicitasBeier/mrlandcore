#' @title calcCropCalendar
#'
#' @description Returns sowing date, harvest date and growing season length
#'              of LPJmL crop types under rainfed and irrigated conditions.
#'              Rainfed dates come from the LPJmL rainfed crop run,
#'              irrigated dates from the LPJmL irrigated crop run.
#'              Dates are raw (not smoothed, not harmonized) annual LPJmL outputs.
#'
#' @param selectyears   Years to be returned
#' @param lpjml         LPJmL version required for respective inputs: natveg or crop
#' @param climatetype   Switch between different climate scenarios or
#'                      historical baseline "GSWP3-W5E5:historical"
#'
#' @return magpie object in cellular resolution
#' @author Felicitas Beier
#'
#' @examples
#' \dontrun{
#' calcOutput("CropCalendar", aggregate = FALSE)
#' }
#'
#' @importFrom madrat calcOutput
#' @importFrom magclass mbind collapseNames add_dimension

calcCropCalendar <- function(selectyears, lpjml, climatetype) {

  ####################
  ### Read in data ###
  ####################
  .readDate <- function(run, variable, irrigation) {
    x <- calcOutput("LPJmLTransform", subtype = paste(run, variable, sep = ":"),
                    lpjmlversion = lpjml, climatetype = climatetype,
                    stage = "raw:cut", monthly = FALSE,
                    years = selectyears, aggregate = FALSE)
    return(x[, , irrigation])
  }
  # sowing and harvest dates (day of year)
  sdate <- mbind(.readDate("cropsRF", "sdate", "rainfed"),
                 .readDate("cropsIR", "sdate", "irrigated"))
  hdate <- mbind(.readDate("cropsRF", "hdate", "rainfed"),
                 .readDate("cropsIR", "hdate", "irrigated"))

  ####################
  ### Calculations ###
  ####################
  # Growing season length (in days)
  # Seasons crossing the turn of the year (hdate < sdate) wrap around 365 days.
  # Where sowing or harvest date is 0 (no sowing or no harvest), the length is 0.
  gslength <- (hdate - sdate) %% 365
  gslength[sdate == 0 | hdate == 0] <- 0

  out <- mbind(add_dimension(sdate,    dim = 3.1, add = "calendar", nm = "sdate"),
               add_dimension(hdate,    dim = 3.1, add = "calendar", nm = "hdate"),
               add_dimension(gslength, dim = 3.1, add = "calendar", nm = "length"))

  ##############
  ### Checks ###
  ##############
  if (any(is.na(out))) {
    stop("mrlandcore::calcCropCalendar produced NA values")
  }
  if (any(out < 0)) {
    stop("mrlandcore::calcCropCalendar produced negative values")
  }

  ##############
  ### Return ###
  ##############
  return(list(x            = out,
              weight       = NULL,
              unit         = "day of year (sdate, hdate); days (length)",
              description  = paste0("Sowing date, harvest date and growing season length ",
                                    "of LPJmL crop types under rainfed and irrigated conditions"),
              isocountries = FALSE))
}
