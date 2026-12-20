#' Direct grid (v7b, 2026-12-21): every predictor straight from the raw pixels onto ONE fixed grid per scale, no block aggregation, no bilinear regrid, no resampling at load time
#'
#' Up to v7 (block method) a layer went: raw pixels -> blocks of `round(res / pixel)` pixels (`terra::aggregate`) -> bilinear regrid onto a grid that was anchored at the corner of that
#' source map -> (at load time) bilinear again onto the grid of the land-use layer. Every source had its own grid origin (CTM 10 m, HCTM 30 m, CORINE 100 m, DEM 30 m), so the layers of one
#' scale were never on the same cells, and a 30 m source could not be cut into exact 200 m cells (7 pixels = 210 m).
#'
#' Now: ONE reference grid per scale (`data/referenceGrids.csv`: the grid of the delivered v6 maps, so v6 and v7 are comparable cell by cell), and each cell value is computed from the raw pixels
#' inside the cell's own square: the mean of the non-NA pixels, weighted by how much of each pixel lies in the cell (GDAL "average"). A 0/1 layer gives the SHARE of the class among the pixels that
#' exist; a continuous layer (elevation, slope, distance to woodland) gives the average value. Raw pixels outside the outline are NA before the average (`maskRasterToOutlineShare()`,
#' `germanInsideRaster()`), so a border cell is described by its German part only and a cell wholly outside is NA.
#' @name directGrid
NULL

#' Is the direct grid on? (option `birdMonitor.directGrid`, set from the environment variable BIRDMONITOR_DIRECT_GRID=1 in runMe.R / the task runners)
directGridOn <- function() isTRUE(getOption("birdMonitor.directGrid", FALSE))

#' Stamp for the sidecar/scheme files of layers made by the direct grid (a file made another way is recomputed)
directGridTag <- function() "direct=v1(25pct-pixel-rule)"

#' Reference grid of one scale
#' @param targetRes Numeric. Cell size (m); must be a row of the reference-grid file. @param targetCRS Character.
#' @param file Character. CSV with res_m, xmin, ymin, ncol, nrow (EPSG:3035; origin = lower-left corner).
#' @return Empty SpatRaster (the grid).
referenceGridFor <- function(targetRes, targetCRS = "EPSG:3035", file = getOption("birdMonitor.referenceGridFile", file.path("data", "referenceGrids.csv"))) {
  if (!file.exists(file)) stop("referenceGridFor(): reference-grid file not found: ", file)
  g <- utils::read.csv(file, stringsAsFactors = FALSE)
  g <- g[abs(g$res_m - targetRes) < 1e-9, , drop = FALSE]
  if (nrow(g) != 1) stop("referenceGridFor(): no reference grid for ", targetRes, " m in ", file, " (scales with a grid: ", paste(utils::read.csv(file)$res_m, collapse = ", "), " m)")
  terra::rast(nrows = g$nrow, ncols = g$ncol, xmin = g$xmin, xmax = g$xmin + g$ncol * g$res_m, ymin = g$ymin, ymax = g$ymin + g$nrow * g$res_m, crs = targetCRS)
}

#' Raw pixels -> the reference grid of the scale: mean of the non-NA pixels inside each cell, weighted by overlap
#' @param x SpatRaster in the target CRS (a 0/1 class layer, or a continuous layer); NA = not there (outside the outline, no data).
#' @param targetRes Numeric. Cell size (m). @param targetCRS Character.
#' @return SpatRaster on the reference grid; NA where every pixel of the cell is NA.
directToGrid <- function(x, targetRes, targetCRS = "EPSG:3035") {
  if (!crsIsTarget(x, targetCRS)) stop("directToGrid(): the raster must already be in ", targetCRS, " (project the categorical map first, method 'near')")
  ref <- referenceGridFor(targetRes, targetCRS)
  e <- terra::ext(ref)
  x <- terra::crop(x, e, snap = "out")                       # only the pixels that overlap the grid (the raw maps are larger than Germany)
  x <- terra::extend(x, e, snap = "out")                     # a raw map that ends inside the grid (the HCTM maps end at the bounding box of Germany): the missing pixels are NA = not there, as for the cells they never overlap
  terra::resample(x, ref, method = "average")
}

#' Pixels of a raster that lie inside the outline by the 25% rule (share of the PIXEL inside >= `minShare`) -> others NA
#'
#' Tati, 2026-12-20: a pixel is NA only if more than 75% of it lies outside Germany, whatever its centre does. With grids that fit (a cell is a whole number of pixels) every cell that is
#' >= 25% inside holds at least one such pixel. For pixels of 100 m (CORINE) and the derived distance layer the share is computed exactly (`rasterize(cover = TRUE)`).
#' @param r SpatRaster (EPSG:3035). @param studyArea SpatVector, the outline. @param minShare Numeric. @param marginM Numeric. The raster is cropped to the outline plus this margin first (m); NULL = no crop.
maskRasterToOutlineShare <- function(r, studyArea, minShare = 0.25, marginM = 5000) {
  if (!is.null(marginM)) {
    e <- as.vector(terra::ext(studyArea))
    r <- terra::crop(r, terra::ext(e[1] - marginM, e[2] + marginM, e[3] - marginM, e[4] + marginM))
  }
  cov <- terra::rasterize(studyArea, terra::rast(r[[1]]), cover = TRUE, background = 0)
  keep <- terra::ifel(cov >= minShare, 1, NA)
  terra::mask(r, keep)
}

#' Extent (xmin, xmax, ymin, ymax) that holds the reference grids of the given resolutions; used to cut a big raw raster (the 30 m DEM covers all of Europe) before anything is computed from it
referenceExtent <- function(resolutions, targetCRS = "EPSG:3035") {
  es <- lapply(unique(resolutions), function(r) as.vector(terra::ext(referenceGridFor(r, targetCRS))))
  terra::ext(min(vapply(es, `[`, 0, 1)), max(vapply(es, `[`, 0, 2)), min(vapply(es, `[`, 0, 3)), max(vapply(es, `[`, 0, 4)))
}
