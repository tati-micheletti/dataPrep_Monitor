# Unit test of the border-cell rule of v7 (R/germanPart.R, R/makeCategoryProportionLayer.R, models_Monitor uncInsideMask()) on a synthetic map. No input data needed.
#   Rscript modules/dataPrep_Monitor/tests/test_germanPart.R        (from the repository root)
suppressMessages(library(terra))
for (f in c("regridToResolution.R", "makeCategoryProportionLayer.R", "germanPart.R")) source(file.path("modules/dataPrep_Monitor/R", f))
for (e in parse("modules/models_Monitor/R/uncRegional.R")) if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) == "uncInsideMask") eval(e)     # only this function
ok <- 0L; fail <- 0L; check <- function(what, cond) { if (isTRUE(cond)) { ok <<- ok + 1L; message("ok   ", what) } else { fail <<- fail + 1L; message("FAIL ", what) } }
crs <- "EPSG:3035"; x0 <- 4000000; y0 = 2800000
## a 4 km x 4 km crop map at 10 m; every pixel is "crop class 1", but only where Germany is (the map has no data outside, as the real one); Germany = x <= x0 + 1070 m (a vertical border through the middle of a 200 m cell column)
cm <- rast(xmin = x0, xmax = x0 + 4000, ymin = y0, ymax = y0 + 4000, resolution = 10, crs = crs); values(cm) <- 1L
outline <- vect(rbind(c(x0 - 500, y0 - 500), c(x0 + 1070, y0 - 500), c(x0 + 1070, y0 + 4500), c(x0 - 500, y0 + 4500)), type = "polygons", crs = crs)
cm <- mask(cm, outline, touches = FALSE)                                          # NA outside, as the real map
inside <- germanInsideRaster(cm, outline)
check("inside raster: 107 of 400 pixel columns inside (pixel centres), 0/1", all(unique(values(inside, mat = FALSE)) %in% c(0, 1)) && sum(values(inside, mat = FALSE)) == 107 * 400)
for (res in c(200, 1000)) {
  prop <- makeCategoryProportionLayer(cm, 1, res, "c", crs)                       # as in v6: the foreign part counts as 0
  share <- germanShareFromInside(inside, res, crs)
  fixed <- renormalizeToGermanPart(prop, share)
  nc <- ncol(prop); v6 <- as.matrix(prop, wide = TRUE)[1, ]; fx <- as.matrix(fixed, wide = TRUE)[1, ]; sh <- as.matrix(share, wide = TRUE)[1, ]
  b <- floor(1070 / res) + 1                                                        # column of the border cell (1-based)
  want <- (1070 - (b - 1) * res) / res
  check(sprintf("%d m: interior cells are 1 before and after", res), all(abs(v6[seq_len(b - 1)] - 1) < 1e-5) && all(abs(fx[seq_len(b - 1)] - 1) < 1e-5))
  check(sprintf("%d m: border cell: v6 proportion = German share (%.2f), fixed = 1", res, want), abs(v6[b] - want) < 1e-5 && abs(sh[b] - want) < 1e-5 && abs(fx[b] - 1) < 1e-5)
  check(sprintf("%d m: cells wholly outside are NA after the fix (0 before)", res), all(is.na(fx[(b + 1):nc])) && all(v6[(b + 1):nc] == 0))
  check(sprintf("%d m: no value above 1", res), max(values(fixed), na.rm = TRUE) <= 1 + 1e-5)
}
## a crop class that fills half of the German pixels of the border cell: its share stays 0.5 over the German part (not 0.5 x 0.35)
cm2 <- cm; v <- values(cm2, mat = FALSE); xs <- xFromCell(cm2, seq_along(v)); v[!is.na(v) & xs > x0 + 1030] <- 2L; values(cm2) <- v      # the last 4 German pixel columns of the border cell are class 2
p2 <- renormalizeToGermanPart(makeCategoryProportionLayer(cm2, 2, 200, "c", crs), germanShareFromInside(inside, 200, crs))
check("200 m: class 2 covers 4 of the 7 German pixel columns of the border cell -> 4/7 after the fix", abs(as.matrix(p2, wide = TRUE)[1, 6] - 4 / 7) < 1e-5)
## the reporting mask: a cell counts when at least 25% of it is inside the outline
tm <- rast(xmin = x0, xmax = x0 + 2000, ymin = y0, ymax = y0 + 200, resolution = 200, crs = crs)
m <- uncInsideMask(outline, tm, 0.25); mv <- as.matrix(m, wide = TRUE)[1, ]
check("cover rule: border cell with 35% inside is kept at 25%, dropped at 50%; cell with 0% is NA", !is.na(mv[6]) && is.na(as.matrix(uncInsideMask(outline, tm, 0.5), wide = TRUE)[1, 6]) && is.na(mv[7]))
outline2 <- vect(rbind(c(x0 - 500, y0 - 500), c(x0 + 1040, y0 - 500), c(x0 + 1040, y0 + 4500), c(x0 - 500, y0 + 4500)), type = "polygons", crs = crs)       # 20% of cell 6 inside
check("cover rule: border cell with 20% inside is dropped (v6 'touches' rule would have kept it)", is.na(as.matrix(uncInsideMask(outline2, tm, 0.25), wide = TRUE)[1, 6]) && !is.na(as.matrix(rasterize(outline2, tm, field = 1, touches = TRUE), wide = TRUE)[1, 6]))
message(ok, " ok, ", fail, " failed"); if (fail) quit(status = 1)
