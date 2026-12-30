#' @title downloadGAEZv5
#' @description Download GAEZ version 5 data (20-year averages, ~10 km)
#'              from the public FAO Google Cloud storage
#' @param subtype Data set to be downloaded as "<variable>:<period>:<climate>:<scenario>",
#'                e.g. "MCR:FP6180:MRI-ESM2-0:SSP370".
#'                variable: GAEZ v5 variable code (e.g. MCR: multi-cropping class rain-fed,
#'                MCI: multi-cropping class irrigated);
#'                period: HP8100 (1981-2000), HP0120 (2001-2020), FP2140 (2021-2040),
#'                FP4160 (2041-2060), FP6180 (2061-2080), FP8100 (2081-2100);
#'                climate: AGERA5 (historical periods) or GFDL-ESM4, IPSL-CM6A-LR, MPI-ESM1-2-HR,
#'                MRI-ESM2-0, UKESM1-0-LL (future periods);
#'                scenario: HIST (historical periods) or SSP126, SSP370, SSP585 (future periods).
#'                For future periods, the historical file (HP0120) of the same variable is
#'                downloaded as well (land mask).
#' @author Felicitas Beier
#'
#' @examples
#' \dontrun{
#' readSource("GAEZv5", subtype = "MCR:FP6180:MRI-ESM2-0:SSP370", convert = "onlycorrect")
#' }
#'
#' @importFrom utils download.file

downloadGAEZv5 <- function(subtype = "MCR:HP0120:AGERA5:HIST") {

  x <- toolSplitSubtype(subtype, list(variable = NULL,
                                      period   = c("HP8100", "HP0120", "FP2140", "FP4160", "FP6180", "FP8100"),
                                      climate  = c("AGERA5", "GFDL-ESM4", "IPSL-CM6A-LR", "MPI-ESM1-2-HR",
                                                   "MRI-ESM2-0", "UKESM1-0-LL"),
                                      scenario = c("HIST", "SSP126", "SSP370", "SSP585")))
  if (grepl("^HP", x$period) != (x$climate == "AGERA5" && x$scenario == "HIST")) {
    stop("Historical periods (HP*) require climate AGERA5 and scenario HIST, ",
         "future periods (FP*) a GCM and an SSP.")
  }

  mapset   <- paste0("RES01-", x$variable)
  mainlink <- paste0("https://storage.googleapis.com/fao-gismgr-gaez-v5-data/DATA/GAEZ-V5/MAPSET/", mapset)
  file     <- paste("GAEZ-V5", mapset, x$period, x$climate, x$scenario, "tif", sep = ".")
  download.file(file.path(mainlink, file), destfile = file, mode = "wb")
  # Future files have no missing values over the ocean. The historical file of the same
  # variable is downloaded as well and used as land mask in readGAEZv5.
  if (grepl("^FP", x$period)) {
    maskFile <- paste("GAEZ-V5", mapset, "HP0120", "AGERA5", "HIST", "tif", sep = ".")
    download.file(file.path(mainlink, maskFile), destfile = maskFile, mode = "wb")
  }

  return(list(url          = file.path(mainlink, file),
              doi          = NULL,
              title        = "GAEZ v5 (Global Agro-ecological Zones version 5)",
              author       = "Food and Agriculture Organization of the United Nations (FAO)",
              version      = "v5",
              release_date = "2025-04-14",
              description  = paste0("GAEZ v5 variable ", x$variable, " for period ", x$period,
                                    ", climate ", x$climate, ", scenario ", x$scenario,
                                    ". Documentation: https://github.com/un-fao/gaezv5/wiki"),
              license      = "Creative Commons Attribution 4.0 International (CC BY 4.0)",
              reference    = "FAO & IIASA (2025): Global Agro-ecological Zones version 5 (GAEZ v5)",
              unit         = NULL))
}
