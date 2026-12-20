# Unit test of the structural hedge-gap check (v7, 2026-12-20; R/completeHedges.R fillHedgeGaps(area = )) on a synthetic land-use file. No input data needed.
#   Rscript modules/dataPrep_Monitor/tests/test_hedgeGapsRim.R        (from the repository root)
suppressMessages(library(terra))
source("modules/dataPrep_Monitor/R/completeHedges.R")
ok <- 0L; fail <- 0L; check <- function(what, cond) { if (isTRUE(cond)) { ok <<- ok + 1L; message("ok   ", what) } else { fail <<- fail + 1L; message("FAIL ", what) } }
options(birdMonitor.minCoverShare = 0.25)
crs <- "EPSG:3035"; x0 <- 4000000; y0 <- 2800000
# 20 x 20 cells of 200 m; the outline covers x <= x0 + 2900 m, i.e. columns 1-14 wholly, column 15 for 100 m of its 200 m (cover 0.5), column 16 not at all
outline <- vect(rbind(c(x0 - 500, y0 - 500), c(x0 + 2900, y0 - 500), c(x0 + 2900, y0 + 4500), c(x0 - 500, y0 + 4500)), type = "polygons", crs = crs)
mk <- function(gaps) {                                                                  # gaps = list of (row, col) cells that get no hedge value
  d <- file.path(tempfile("hg"), "scale_02"); dir.create(d, recursive = TRUE); f <- file.path(d, "landuse_2005_habitat_scale_02.tif")
  g <- rast(xmin = x0, xmax = x0 + 4000, ymin = y0, ymax = y0 + 4000, resolution = 200, crs = crs); values(g) <- 0.3; names(g) <- "grassland"
  h <- g; values(h) <- 0.05; names(h) <- "hedges"
  for (rc in gaps) h[rc[1], rc[2]] <- NA
  writeRaster(c(g, h), f, overwrite = TRUE, datatype = "FLT4S"); f }
# (1) a gap in the margin beyond the outline (col 18), a gap on the rim (col 15, half inside) and no deep-interior gap: the rim cell is filled, the margin cell is left alone, nothing stops
f <- mk(list(c(5, 18), c(7, 15)))
res <- fillHedgeGaps(f, area = outline)
h <- rast(f)[["hedges"]]
check("rim cell (50% inside) is filled", !is.na(h[7, 15][1, 1]) && abs(h[7, 15][1, 1] - 0.05) < 1e-6)
check("margin cell (outside the outline) is left empty and not counted", is.na(h[5, 18][1, 1]))
check("one cell reported as filled", !is.null(res) && res$from == 1)
check("sidecar names the margin cells", grepl("1 empty margin cells", readLines(paste0(f, ".hedgegaps"))))
# (2) many margin gaps do not stop (the count is no check any more)
gaps <- lapply(1:20, function(i) c(i, 19)); f2 <- mk(gaps)
check("20 margin gaps: no stop, nothing filled", is.null(fillHedgeGaps(f2, area = outline)))
# (3) a gap in the deep interior (row 10, col 5) is not a rim effect and stops
f3 <- mk(list(c(10, 5)))
msg <- tryCatch({ fillHedgeGaps(f3, area = outline); "" }, error = function(e) conditionMessage(e))
check("deep-interior gap stops", grepl("deep interior", msg))
# (4) without an outline the old count limit still applies
f4 <- mk(lapply(1:6, function(i) c(i, 2)))
msg <- tryCatch({ fillHedgeGaps(f4, maxCells = 5L); "" }, error = function(e) conditionMessage(e))
check("no outline: the old count limit still stops", grepl("not a rim effect", msg))
message(ok, " ok, ", fail, " failed"); if (fail) quit(status = 1)
