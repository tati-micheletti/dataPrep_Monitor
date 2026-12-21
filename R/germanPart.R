#' Border cells: proportions over the part of the cell that lies inside the study area (v7, 2026-12-18)
#'
#' Problem (found 2026-12-18, Petra Jacobs' report from the monitor): the habitat (200 m) and landscape (1 km) predictors are class proportions per cell. The crop
#' type maps exist only for Germany, so in a cell cut by the border the foreign part counted as "no crop" (0 for every class) and, through `unmapped_other`, as unmapped land.
#' Border cells therefore got predictor values that exist almost nowhere in the training data (their predictions are lower, their intervals wider, up to about 1.6 km inside).
#' Inside Germany "no data" must stay 0 (the crop maps cover only the agricultural area, DECISIONS 2026-10-20), so the two kinds of "no data" can only be told apart by the outline.
#'
#' Fix: only pixels outside the outline are "not there". The proportions are taken over the pixels inside it.
#'   * land cover (CORINE, 100 m): pixels outside the outline are set to NA before the proportions are computed (`maskToOutlinePixels()`, `makeCategoryProportionLayer(keepNA = TRUE)`).
#'   * land use (crop map, 10-30 m, huge): the proportions are computed over the whole cell as before and divided by the share of the cell inside the outline
#'     (`germanShareLayer()`, `renormalizeToGermanPart()`). Same result as masking the pixels, without a pass over the full crop map.
#' No cell inside the outline becomes NA (every such cell has at least one pixel inside); cells wholly outside the outline become NA.
#' The outline is the official border (BKG VG250), including inland water and the German sea areas, so that coastal cells keep their sea share exactly as before.
#' @name germanPart
NULL

# files of the inside rasters made in this R session (direct grid), keyed by grid + outline
.insideCache <- new.env(parent = emptyenv())

#' Pixels of a raw map that lie inside the outline (1) or outside it (0), at the map's own resolution (v7 method B, 2026-12-19)
#'
#' Exact share instead of the estimate of `germanShareLayer()`: the pixels of the raw map are counted, and the count goes through the SAME aggregate + regrid steps as the class proportions
#' (`germanShareFromInside()`), so numerator and denominator of the border correction carry exactly the same blur, whatever the pixel size (10 m, 30 m).
#' @param map SpatRaster (EPSG:3035), the raw crop map. @param studyArea SpatVector, the outline (pixel centres decide). @return SpatRaster 0/1 (file-backed temporary file).
germanInsideRaster <- function(map, studyArea) {
  if (directGridOn()) {                                                                      # v7: exact 25% rule where the outline cuts a pixel (directGrid.R)
    # the same grid and outline give the same answer for every year: made once per R session (the 10 m map of one year takes a while)
    key <- paste(c(format(as.vector(terra::ext(map)), digits = 15), terra::res(map), terra::nrow(map), terra::ncol(map), format(as.vector(terra::ext(studyArea)), digits = 15), terra::nrow(studyArea),
                   getOption("birdMonitor.minPixelShare", 0.25)), collapse = "_")
    f <- .insideCache[[key]]
    if (!is.null(f) && file.exists(f)) return(terra::rast(f))
    out <- insideByPixelShare(map, studyArea, minShare = getOption("birdMonitor.minPixelShare", 0.25))
    .insideCache[[key]] <- terra::sources(out)[1]
    return(out)
  }
  tmpl <- terra::rast(map[[1]])
  terra::rasterize(studyArea, tmpl, field = 1, background = 0, touches = FALSE, filename = tempfile(fileext = ".tif"), overwrite = TRUE, wopt = list(datatype = "INT1U"))
}

#' Share (0..1) of each target cell that lies inside the outline, from `germanInsideRaster()`; same aggregate + regrid as `makeCategoryProportionLayer()`
germanShareFromInside <- function(inside, targetRes, targetCRS) {
  fact <- round(targetRes / terra::res(inside)[1])
  g <- regridToResolution(terra::aggregate(inside, fact = fact, fun = "mean", na.rm = TRUE), targetRes, targetCRS, method = "bilinear")
  names(g) <- "germanShare"
  g
}

#' Share (0..1) of each cell of `template` that lies inside `studyArea`
#' @param template SpatRaster (grid of the proportion layers). @param studyArea SpatVector polygons in the CRS of `template`.
#' @return SpatRaster, one layer `germanShare`.
germanShareLayer <- function(template, studyArea) {
  g <- terra::rasterize(studyArea, terra::rast(template[[1]]), cover = TRUE, background = 0)
  names(g) <- "germanShare"
  g
}

#' Proportion layer(s) over the German part of the cell: `x / germanShare`, limited to 0..1; NA where the cell is wholly outside.
#' @param x SpatRaster of proportions computed over the WHOLE cell (outside = 0). @param share SpatRaster from `germanShareLayer()` on the same grid.
renormalizeToGermanPart <- function(x, share) {
  if (!isTRUE(terra::compareGeom(x, share, stopOnError = FALSE))) share <- terra::resample(share, x, method = "bilinear")      # same pipeline gives the same grid; this is only a guard
  out <- terra::clamp(x / share, lower = 0, upper = 1)
  out <- terra::mask(out, terra::ifel(share > 0, 1, NA))
  names(out) <- names(x)
  out
}

#' Raw categorical raster -> cropped to the outline (plus a margin) and NA outside the outline (pixels the outline touches are kept)
#'
#' v7 (2026-12-20): a pixel is kept when the outline touches it (`touches = TRUE`), not only when its centre lies inside. The reporting rule is "a cell counts when >= 25% of it lies inside the outline"
#' (`sharedMinCoverShare`); with the centre rule a 200 m cell that is 25-50% inside could hold no 100 m pixel centre inside the outline and came out NA although it is reported (Tati, 2026-12-19).
#' The price is that a kept border pixel can carry up to about half a pixel of foreign land; pixels without data in the raw map (sea) stay NA either way.
#'
#' The crop extent is snapped to 1000 m steps counted from the raster's own origin, so that the 200 m and 1 km grids made from the cropped raster are the same grids as the ones
#' made from the whole raster (`regridToResolution()` anchors its grid at the lower-left corner of the aggregated raster).
#' @param r SpatRaster (EPSG:3035). @param studyArea SpatVector. @param snapM Numeric. @param marginM Numeric. Margin beyond the outline (m).
maskToOutlinePixels <- function(r, studyArea, snapM = 1000, marginM = 5000) {
  e <- as.vector(terra::ext(studyArea)); o <- as.vector(terra::ext(r))
  lo <- function(v, o0) o0 + floor((v - o0) / snapM) * snapM
  hi <- function(v, o0) o0 + ceiling((v - o0) / snapM) * snapM
  ex <- terra::ext(max(o[1], lo(e[1] - marginM, o[1])), min(o[2], hi(e[2] + marginM, o[1])),
                   max(o[3], lo(e[3] - marginM, o[3])), min(o[4], hi(e[4] + marginM, o[3])))
  terra::mask(terra::crop(r, ex), studyArea, touches = TRUE)
}
