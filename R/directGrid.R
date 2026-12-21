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

#' Pixels of a raw map that lie inside the outline by the 25% rule, exact only where the outline cuts a pixel (Tati, 2026-12-21)
#'
#' A pixel is inside (1) if at least `minShare` of its area lies inside the outline, otherwise 0 (later NA). Pixels the outline does not touch are decided by their centre, which is exact for them
#' (wholly inside = 100%, wholly outside = 0%). Only the pixels that the boundary lines touch need the exact share: the map is cut into blocks of `blockPx` x `blockPx` pixels, only the blocks the
#' boundary touches are looked at, and in them the share of every pixel is computed with `rasterize(cover = TRUE)`. The result is the centre-rule raster with the changed pixels written over it
#' (`rasterize(..., update = TRUE)`), so the huge 10 m / 30 m maps are never rasterized with `cover = TRUE` as a whole.
#' @param map SpatRaster (EPSG:3035), only its grid is used. @param studyArea SpatVector, the outline. @param minShare Numeric. @param blockPx Integer. @return SpatRaster 0/1 (file-backed temporary file).
insideByPixelShare <- function(map, studyArea, minShare = 0.25, blockPx = 100L) {
  tmpl <- terra::rast(map[[1]])
  inside0 <- terra::rasterize(studyArea, tmpl, field = 1, background = 0, touches = FALSE, filename = tempfile(fileext = ".tif"), overwrite = TRUE, wopt = list(datatype = "INT1U"))
  coarse <- terra::aggregate(tmpl, fact = blockPx)
  bl <- terra::rasterize(terra::as.lines(studyArea), coarse, field = 1, touches = TRUE)
  cells <- which(!is.na(terra::values(bl)[, 1]))
  rs <- terra::res(tmpl); bw <- blockPx * rs[1]; bh <- blockPx * rs[2]; e0 <- as.vector(terra::ext(tmpl))
  flips <- vector("list", length(cells))
  for (k in seq_along(cells)) {
    rc <- terra::rowColFromCell(coarse, cells[k])
    xmin <- e0[1] + (rc[2] - 1) * bw; ymax <- e0[4] - (rc[1] - 1) * bh
    eb <- terra::ext(xmin, min(xmin + bw, e0[2]), max(ymax - bh, e0[3]), ymax)
    sa <- terra::crop(studyArea, eb)
    if (nrow(sa) == 0) next
    t <- terra::rast(eb, resolution = rs, crs = terra::crs(tmpl))
    cov <- terra::rasterize(sa, t, cover = TRUE, background = 0)
    cen <- terra::rasterize(sa, t, field = 1, background = 0, touches = FALSE)
    keep <- as.integer(terra::values(cov)[, 1] >= minShare); cv <- as.integer(terra::values(cen)[, 1])
    ch <- which(keep != cv)
    if (length(ch)) { xy <- terra::xyFromCell(t, ch); flips[[k]] <- data.frame(x = xy[, 1], y = xy[, 2], v = keep[ch]) }
  }
  flips <- do.call(rbind, flips)
  if (is.null(flips) || nrow(flips) == 0) return(inside0)
  pts <- terra::vect(flips, geom = c("x", "y"), crs = terra::crs(tmpl))
  terra::rasterize(pts, inside0, field = "v", update = TRUE, filename = tempfile(fileext = ".tif"), overwrite = TRUE, wopt = list(datatype = "INT1U"))
}

#' Project a raster onto a given grid with GDAL "average", block by block (Tati, 2026-12-21)
#'
#' `terra::project(x, grid, method = "average")` of a Europe-wide lon/lat raster onto the 50 km EPSG:3035 grid stops on EVE with "area of interest not accepted" (GDAL/PROJ cannot work out
#' the area of the whole target grid; the corners of the grid lie outside the area where EPSG:3035 is defined). Block by block it works; a block that still fails is split in four, down to one
#' cell, and a cell that cannot be projected (it lies far outside the source data anyway) stays NA. The cell values are the same as those of one big call.
#' @param x SpatRaster (source, e.g. lon/lat). @param tmpl SpatRaster, the target grid (EPSG:3035). @param method Character. @param blockCells Integer. Start size of a block (cells per side).
#' @return SpatRaster on the geometry of `tmpl`, NA where nothing could be projected.
projectToGrid <- function(x, tmpl, method = "average", blockCells = 15L) {
  rs <- terra::res(tmpl); e0 <- as.vector(terra::ext(tmpl)); blocks <- list()
  one <- function(rr, cc) {
    eb <- terra::ext(e0[1] + (min(cc) - 1) * rs[1], e0[1] + max(cc) * rs[1], e0[4] - max(rr) * rs[2], e0[4] - (min(rr) - 1) * rs[2])
    tb <- terra::rast(eb, resolution = rs, crs = terra::crs(tmpl))
    p <- tryCatch(terra::project(x, tb, method = method), error = function(e) NULL)
    if (!is.null(p)) { blocks[[length(blocks) + 1L]] <<- p; return(invisible()) }
    if (length(rr) == 1L && length(cc) == 1L) return(invisible())
    rh <- if (length(rr) > 1L) list(rr[seq_len(length(rr) %/% 2L)], rr[-seq_len(length(rr) %/% 2L)]) else list(rr)
    ch <- if (length(cc) > 1L) list(cc[seq_len(length(cc) %/% 2L)], cc[-seq_len(length(cc) %/% 2L)]) else list(cc)
    for (a in rh) for (b in ch) one(a, b)
  }
  for (i in seq(1L, terra::nrow(tmpl), by = blockCells)) for (j in seq(1L, terra::ncol(tmpl), by = blockCells))
    one(i:min(i + blockCells - 1L, terra::nrow(tmpl)), j:min(j + blockCells - 1L, terra::ncol(tmpl)))
  if (!length(blocks)) stop("projectToGrid(): no block could be projected")
  m <- if (length(blocks) == 1L) blocks[[1]] else do.call(terra::merge, blocks)
  names(m) <- names(x)
  terra::extend(m, tmpl)
}

#' Extent (xmin, xmax, ymin, ymax) that holds the reference grids of the given resolutions; used to cut a big raw raster (the 30 m DEM covers all of Europe) before anything is computed from it
referenceExtent <- function(resolutions, targetCRS = "EPSG:3035") {
  es <- lapply(unique(resolutions), function(r) as.vector(terra::ext(referenceGridFor(r, targetCRS))))
  terra::ext(min(vapply(es, `[`, 0, 1)), max(vapply(es, `[`, 0, 2)), min(vapply(es, `[`, 0, 3)), max(vapply(es, `[`, 0, 4)))
}
