#' Compute a proportion-of-category layer at one target resolution
#'
#' Shared by land use and land cover processing: binary mask for pixels
#' matching `codes`, aggregated to `targetRes` by mean (= proportion).
#'
#' @param categoricalMap SpatRaster, a reprojected categorical raster.
#' @param codes Numeric vector of raw category codes to include.
#' @param targetRes Numeric. Target resolution in metres.
#' @param catName Character. Output layer name.
#' @param targetCRS Character. Output CRS, e.g. "EPSG:3035".
#' @param keepNA Logical. FALSE (default, all versions up to v6): a pixel without data counts as "not in these codes" (0) and stays in the cell's denominator.
#'   TRUE (v7, `germanPart.R`): a pixel without data is left out of the mean, so the proportion is taken over the pixels that exist (used for land cover masked to the outline).
#' @param inside SpatRaster 0/1 on the grid of `categoricalMap` or NULL. Direct grid only (v7b): pixels with 0 are NA before the average, so the share is over the pixels inside the outline.
#' @return SpatRaster, one proportion layer named `catName`.
makeCategoryProportionLayer <- function(categoricalMap, codes, targetRes, catName, targetCRS, keepNA = FALSE, inside = NULL) {
  binary <- if (isTRUE(keepNA)) terra::app(categoricalMap, function(x) ifelse(is.na(x), NA_integer_, as.integer(x %in% codes)))
            else terra::app(categoricalMap, function(x) as.integer(x %in% codes))
  if (directGridOn()) {                                                       # v7b: share of the non-NA pixels inside each cell of the reference grid (directGrid.R)
    if (!is.null(inside)) binary <- terra::mask(binary, inside, maskvalues = 0)
    prop <- directToGrid(binary, targetRes, targetCRS)
  } else {
    fact <- round(targetRes / terra::res(categoricalMap)[1])
    prop <- terra::aggregate(binary, fact = fact, fun = "mean", na.rm = TRUE)
    prop <- regridToResolution(prop, targetRes, targetCRS, method = "bilinear")
  }
  names(prop) <- catName
  prop
}
