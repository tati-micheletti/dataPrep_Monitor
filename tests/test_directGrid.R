# Unit test of the direct grid (directGrid.R), v7b 2026-12-21. Run from the repository root:  Rscript modules/dataPrep_Monitor/tests/test_directGrid.R
# Synthetic rasters only; nothing of the real inputs is read or written.
suppressMessages(library(terra))
R <- "modules/dataPrep_Monitor/R"
for (f in c("regridToResolution.R", "directGrid.R", "makeCategoryProportionLayer.R")) source(file.path(R, f))
ok <- 0L; bad <- 0L
check <- function(name, cond) { if (isTRUE(cond)) { ok <<- ok + 1L; cat("ok   ", name, "\n") } else { bad <<- bad + 1L; cat("FAIL ", name, "\n") } }
options(birdMonitor.directGrid = TRUE)
CRS <- "EPSG:3035"

# reference grid: 200 m cells, 6 x 5, odd origin like the real one
gx <- 1000.5; gy <- 2000.25
gf <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(res_m = 200, xmin = gx, ymin = gy, ncol = 6, nrow = 5, crs = CRS), gf, row.names = FALSE)
options(birdMonitor.referenceGridFile = gf)
ref <- referenceGridFor(200)
check("reference grid read from file", all(dim(ref)[1:2] == c(5, 6)) && abs(xmin(ref) - gx) < 1e-9 && abs(ymin(ref) - gy) < 1e-9 && res(ref)[1] == 200)

# expected value by brute force: overlap-weighted mean of the non-NA pixels of every cell
expectedMean <- function(src, ref) {
  out <- matrix(NA_real_, nrow(ref), ncol(ref))
  rs <- res(src)[1]; sv <- as.matrix(src, wide = TRUE); ex <- as.vector(ext(src))
  for (i in seq_len(nrow(ref))) for (j in seq_len(ncol(ref))) {
    cx0 <- xmin(ref) + (j - 1) * 200; cx1 <- cx0 + 200; cy1 <- ymax(ref) - (i - 1) * 200; cy0 <- cy1 - 200
    num <- 0; den <- 0
    for (a in seq_len(nrow(src))) for (b in seq_len(ncol(src))) {
      px0 <- ex[1] + (b - 1) * rs; px1 <- px0 + rs; py1 <- ex[4] - (a - 1) * rs; py0 <- py1 - rs
      w <- max(0, min(px1, cx1) - max(px0, cx0)) * max(0, min(py1, cy1) - max(py0, cy0))
      if (w > 0 && !is.na(sv[a, b])) { num <- num + w * sv[a, b]; den <- den + w }
    }
    if (den > 0) out[i, j] <- num / den
  }
  out
}

# 1. pixels that do NOT fit the cells (10 m pixels, origin shifted by 4.5 m / 7.25 m), random 0/1, a patch of NA
set.seed(1)
src <- rast(nrows = 130, ncols = 130, xmin = gx - 40 + 4.5, xmax = gx - 40 + 4.5 + 1300, ymin = gy - 100 + 7.25, ymax = gy - 100 + 7.25 + 1300, crs = CRS)
values(src) <- rbinom(ncell(src), 1, 0.35)
src[40:70, 50:90] <- NA
got <- as.matrix(directToGrid(src, 200, CRS), wide = TRUE); exp <- expectedMean(src, ref)
check("shares = overlap-weighted mean of the non-NA pixels (partial pixels, NA patch)", all(is.na(got) == is.na(exp)) && max(abs(got - exp), na.rm = TRUE) < 1e-5)

# 2. continuous layer, 30 m pixels (7 pixels = 210 m: no whole number per cell)
src2 <- rast(nrows = 44, ncols = 44, xmin = gx - 60 + 11, xmax = gx - 60 + 11 + 1320, ymin = gy - 60 + 3, ymax = gy - 60 + 3 + 1320, crs = CRS)      # larger than the grid, like the real maps
values(src2) <- runif(ncell(src2), 0, 500)
got2 <- as.matrix(directToGrid(src2, 200, CRS), wide = TRUE); exp2 <- expectedMean(src2, ref)
check("continuous 30 m layer = overlap-weighted mean", max(abs(got2 - exp2), na.rm = TRUE) < 1e-3)

# 2b. a raw map that ends INSIDE the grid (like the HCTM maps): cells it only partly covers average the pixels that exist, cells it does not cover are NA
src2b <- crop(src2, ext(gx + 40, gx + 1000, gy + 30, gy + 900))
got2b <- as.matrix(directToGrid(src2b, 200, CRS), wide = TRUE); exp2b <- expectedMean(src2b, ref)
check("map smaller than the grid: partial cells use the existing pixels", all(is.na(got2b) == is.na(exp2b)) && max(abs(got2b - exp2b), na.rm = TRUE) < 1e-3)

# 3. pixels that fit exactly: same as terra::aggregate
src3 <- rast(nrows = 100, ncols = 120, xmin = gx, xmax = gx + 1200, ymin = gy, ymax = gy + 1000, crs = CRS); values(src3) <- rbinom(ncell(src3), 1, 0.5)
check("aligned 10 m pixels = aggregate(mean)", max(abs(as.matrix(directToGrid(src3, 200, CRS), wide = TRUE) - as.matrix(aggregate(src3, 20, "mean"), wide = TRUE))) < 1e-6)

# 4. a cell with only NA pixels is NA; a cell with a few valid pixels gets the share of those
src4 <- src3; src4[] <- NA; src4[1:3, 1:3] <- c(1, 0, 1, 1, 1, 0, 1, 0, 0)    # 9 valid pixels in the top-left cell
g4 <- directToGrid(src4, 200, CRS)
check("cell without any valid pixel is NA, cell with 9 valid pixels = their share", sum(!is.na(values(g4))) == 1 && abs(values(g4)[!is.na(values(g4))] - 5 / 9) < 1e-6)

# 5. 25% pixel rule: outline edge through the middle of 100 m pixels at x = 1500.5 + 20 (pixel [1500.5+..])
px <- rast(nrows = 10, ncols = 10, xmin = 1000, xmax = 2000, ymin = 2000, ymax = 3000, crs = CRS); values(px) <- 1
for (inside in c(0.20, 0.30)) {
  xe <- 1500 + inside * 100                                           # outline = everything left of xe; the pixel column [1500,1600] has `inside` of its width inside
  poly <- vect(matrix(c(0, 0, xe, 0, xe, 5000, 0, 5000, 0, 0), ncol = 2, byrow = TRUE), type = "polygons", crs = CRS)
  m <- maskRasterToOutlineShare(px, poly, minShare = 0.25, marginM = NULL)
  col <- as.matrix(m, wide = TRUE)[5, ]
  check(sprintf("pixel with %d%% inside is %s", round(inside * 100), if (inside < 0.25) "NA" else "kept"), if (inside < 0.25) is.na(col[6]) && !is.na(col[5]) else !is.na(col[6]))
}

# 6. class share with `inside`: pixels outside are left out of the share, not counted as 0
map <- rast(nrows = 100, ncols = 120, xmin = gx, xmax = gx + 1200, ymin = gy, ymax = gy + 1000, crs = CRS); values(map) <- 5
ins <- map; values(ins) <- 1; ins[, 61:120] <- 0                                         # right half outside
p <- makeCategoryProportionLayer(map, 5, 200, "x", CRS, inside = ins); pv <- as.matrix(p, wide = TRUE)
check("share over the inside pixels only (=1 where any pixel is inside), NA where none is", all(pv[1:5, 1:3] == 1) && all(is.na(pv[1:5, 4:6])))

# 7. exact 25% rule only where the outline cuts a pixel: same as rasterize(cover = TRUE) >= 0.25 on the whole raster; pixels the boundary does not touch keep the centre rule
set.seed(2)
pg <- rast(nrows = 150, ncols = 200, xmin = 1000, xmax = 3000, ymin = 2000, ymax = 3500, crs = CRS)
wk <- function(m) paste0("(", paste(apply(m, 1, function(r) paste(r, collapse = " ")), collapse = ", "), ")")
ring <- cbind(c(1213, 2468, 2760, 2210, 1090, 1213), c(2150, 2310, 3040, 3390, 3100, 2150)); hole <- cbind(c(1700, 1900, 1900, 1700, 1700), c(2600, 2640, 2900, 2860, 2600))
poly <- vect(paste0("POLYGON(", wk(ring), ", ", wk(hole), ")"), crs = CRS)
covv <- values(rasterize(poly, pg, cover = TRUE, background = 0))[, 1]; full <- as.integer(covv >= 0.25); tie <- abs(covv - 0.25) < 1e-3     # pixels cut at exactly 25% are a floating-point tie, left out of the comparison
for (bp in c(7L, 16L, 50L)) {
  ex <- insideByPixelShare(pg, poly, 0.25, blockPx = bp)
  check(sprintf("exact rule on boundary blocks (%d px) = cover >= 25%% on the whole raster", bp), all(as.integer(values(ex)[, 1])[!tie] == full[!tie]))
}
cen <- as.integer(values(rasterize(poly, pg, field = 1, background = 0, touches = FALSE))[, 1])
tch <- values(rasterize(as.lines(poly), pg, field = 1, touches = TRUE))[, 1]
check("only pixels touched by the boundary differ from the centre rule", all(is.na(tch[full != cen])) == FALSE && all(!is.na(tch[full != cen])))
check("the exact rule changes some pixels (the test is not trivial)", sum(full != cen) > 5)
cat(sprintf("\n%d ok, %d failed\n", ok, bad)); if (bad > 0) quit(status = 1)
