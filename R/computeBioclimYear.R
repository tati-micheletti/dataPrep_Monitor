#' Compute a rolling-window BIO1-19 bioclim raster for one target year
#'
#' Window = (targetYear - windowLength + 1) to targetYear. Sources monthly
#' tasmin/tasmax/prec for every year/month in the window, averages each
#' calendar month across the window, reprojects, and computes BIO1-19.
#'
#' @param targetYear Integer.
#' @param windowLength Integer. Number of years in the rolling window.
#' @param climateOutputDir Character. Directory to save the output raster in.
#' @param chelsaMonthlyDir Character. Directory to cache monthly rasters in.
#' @param europeBbox A `terra::ext` object to crop to.
#' @param chelsaBase Character. Base URL of the CHELSA archive.
#' @param targetCRS Character. Output CRS, e.g. "EPSG:3035".
#' @param climateResolutionM Numeric. Output resolution in metres.
#' @param monthlyMaxYr Integer. Last year with a CHELSA monthly source.
#' @param climateLastYear Integer or NA. Last year with CHELSA data (2025: daily data end 30 Sep 2025). A `targetYear` after it gets an explicit, flagged copy
#'   of the layer of `climateLastYear` (see `carryForwardBioclim()`); NA (default) = no limit, nothing changes.
#' @return Invisibly, the path to the saved bioclim raster.
computeBioclimYear <- function(targetYear, windowLength, climateOutputDir,
                                chelsaMonthlyDir, europeBbox, chelsaBase,
                                targetCRS, climateResolutionM,
                                monthlyMaxYr = 2021L, climateLastYear = NA_integer_) {

  # 2026-11-25: a year after the last year with climate data is a flagged copy of the last real layer (not a silently thinner window average)
  cf <- carryForwardBioclim(targetYear, climateLastYear, windowLength, climateOutputDir)
  if (cf$carried) {
    if (!isValidRasterFile(cf$source))
      computeBioclimYear(climateLastYear, windowLength, climateOutputDir, chelsaMonthlyDir, europeBbox, chelsaBase,
                         targetCRS, climateResolutionM, monthlyMaxYr, climateLastYear = NA_integer_)
    writeCarriedForwardBioclim(cf, targetYear, climateLastYear)
    return(invisible(cf$file))
  }

  windowStart <- targetYear - (windowLength - 1)
  windowYears <- windowStart:targetYear
  startYr <- min(windowYears)
  endYr <- max(windowYears)

  # Resolution appended to the filename itself (second safety layer beyond
  # the containing scaleLabel()-named folder) -- see aggregateAndSave.R.
  outFile <- file.path(climateOutputDir,
                        paste0("bioclim_", startYr, "-", endYr, "_", basename(climateOutputDir), ".tif"))

  if (isValidRasterFile(outFile)) {
    r <- terra::rast(outFile)
    if (terra::nlyr(r) == 19) {
      message("Cache hit: ", basename(outFile))
      return(invisible(outFile))
    }
    message("Cache found but incomplete, recomputing...")
  }

  # 2026-12-21: terra keeps the big Europe rasters in C++ memory that R's garbage collector frees late; without this the prep job of v7 was killed (out of memory, 64 GB) in the third window
  gc(verbose = FALSE)
  message("Target year: ", targetYear, "| Window: ", startYr, "-", endYr)
  message("Sources: tasmin/tasmax monthly <=", monthlyMaxYr,
          ", daily >", monthlyMaxYr, "; prec daily throughout")

  message("Getting monthly files for window years: ",
          paste(windowYears, collapse = ", "), "...")

  for (yr in windowYears) {
    for (m in 1:12) {
      getMonthlyFile("tasmin", yr, m, chelsaMonthlyDir, europeBbox, chelsaBase, monthlyMaxYr)
      getMonthlyFile("tasmax", yr, m, chelsaMonthlyDir, europeBbox, chelsaBase, monthlyMaxYr)
      getMonthlyFile("prec", yr, m, chelsaMonthlyDir, europeBbox, chelsaBase, monthlyMaxYr)
    }
  }

  message("Averaging each month across ", windowLength, "-year window...")

  tminMonths <- lapply(1:12, function(m)
    averageMonthAcrossYears("tasmin", m, windowYears, chelsaMonthlyDir,
                             europeBbox, chelsaBase, monthlyMaxYr))
  tmaxMonths <- lapply(1:12, function(m)
    averageMonthAcrossYears("tasmax", m, windowYears, chelsaMonthlyDir,
                             europeBbox, chelsaBase, monthlyMaxYr))
  precMonths <- lapply(1:12, function(m)
    averageMonthAcrossYears("prec", m, windowYears, chelsaMonthlyDir,
                             europeBbox, chelsaBase, monthlyMaxYr))

  tminStack <- terra::rast(tminMonths)
  tmaxStack <- terra::rast(tmaxMonths)
  precStack <- terra::rast(precMonths)

  # Temperature: Kelvin -> Celsius
  tminCelsius <- tminStack - 273.15
  tmaxCelsius <- tmaxStack - 273.15
  # prec: already in mm/month from daily aggregation

  # v7b (2026-12-21, direct grid): the ~1 km source cells are AVERAGED into the 50 km cells (weighted by overlap) instead of being read at the cell centre by bilinear interpolation
  # (`directGrid.R`); the 50 km grid is the same one (its origin comes from the extent of the source, not from the method).
  message("Reprojecting to ", targetCRS, " at ", climateResolutionM / 1000, "km (", if (directGridOn()) "average, on the fixed 50 km grid" else "bilinear", ")...")
  if (directGridOn()) {
    tmpl <- referenceGridFor(climateResolutionM, targetCRS)                       # the same 50 km grid as v6 (data/referenceGrids.csv)
    tminProj <- projectToGrid(tminCelsius, tmpl, "average")
    tmaxProj <- projectToGrid(tmaxCelsius, tmpl, "average")
    precProj <- projectToGrid(precStack, tmpl, "average")
  } else {
    tminProj <- terra::project(tminCelsius, targetCRS, res = climateResolutionM, method = "bilinear")
    tmaxProj <- terra::project(tmaxCelsius, targetCRS, res = climateResolutionM, method = "bilinear")
    precProj <- terra::project(precStack, targetCRS, res = climateResolutionM, method = "bilinear")
  }

  rm(tminMonths, tmaxMonths, precMonths, tminStack, tmaxStack, precStack, tminCelsius, tmaxCelsius); gc(verbose = FALSE)   # the Europe-wide monthly maps are not needed any more
  message("Computing BIO1-19 at ", climateResolutionM / 1000, "km resolution...")
  bv <- dismo::biovars(prec = raster::stack(precProj),
                        tmin = raster::stack(tminProj),
                        tmax = raster::stack(tmaxProj))
  names(bv) <- paste0("bio", 1:19)
  result <- terra::rast(bv)
  terra::crs(result) <- targetCRS

  terra::writeRaster(result, outFile, overwrite = TRUE)
  message("Saved: ", basename(outFile))
  rm(result, bv, tminProj, tmaxProj, precProj); gc(verbose = FALSE)
  invisible(outFile)
}
