# Build web map tiles of the Grunnkart land cover for the results explorer:
# explorer/tiles/{z}/{x}/{y}.png, zoom levels 5-10, in the standard web map
# (EPSG:3857) tiling. The land cover classes and colours are the same as in the
# notebook's case-area maps. The tiles depend only on the Grunnkart, not on the
# model results, so they only need to be built once.
# Run from the repository root:
#   Rscript explorer/build_tiles.R          (all of Norway, takes a while)
#   Rscript explorer/build_tiles.R test     (a small area around Gardermoen, for checking)

suppressMessages(library(terra))
setGDALconfig("GDAL_PAM_ENABLED", "NO")                          # no .aux.xml files next to the tiles
terraOptions(progress = 0)
args <- commandArgs(trailingOnly = TRUE)
test <- length(args) > 0 && args[1] == "test"

od  <- file.path("C:/Users/muk", paste0("OneDrive - Statistisk sentralbyr", "\u00e5"), "data")
lcm <- rast(file.path(od, "INCA", "Norway_files", "Grunnkart", "Grunnkart_OT.tif"))
levels(lcm) <- NULL

# Classes: 1 forest, 2 cropland, 3 grassland, 4 heath and shrub, 5 existing artificial,
# 6 other unavailable land (bare ground, glaciers, wetland), 7 lakes and rivers.
# The sea (1200, marine ecosystems) is left transparent so the base map shows through.
art_codes <- c(100,111,112,121,130,131,132,133,134,135,141,142,152)
rcl <- rbind(cbind(c(400,410,420,440), 1), cbind(200, 2), cbind(320, 3), cbind(520, 4), cbind(art_codes, 5),
             cbind(c(810, 910), 7), cbind(1200, NA))
lc  <- classify(lcm, rcl, others = 6)
lc  <- mask(lc, lcm)                                             # "others" also catches NA (open sea): keep it NA
if (test) lc <- crop(lc, ext(4290000, 4330000, 4080000, 4120000))

cols <- data.frame(value = 0:7,
                   col = c("#00000000", "#1b7837", "#ffd92f", "#a6d96a", "#a6611a", "#000000", "#9e9e9e", "#6baed6"))

# Web map tile grid
O    <- 20037508.342789244                                       # half the width of the world in EPSG:3857
zmax <- 10; zmin <- 5
res_z <- function(z) 2 * O / (256 * 2^z)
bb   <- ext(project(as.polygons(ext(lc), crs = crs(lc)), "EPSG:3857"))
tile_rng <- function(z) {                                        # tile columns and rows covering Norway
  t <- 256 * res_z(z)
  list(x = floor((xmin(bb) + O) / t):floor((xmax(bb) + O) / t),
       y = floor((O - ymax(bb)) / t):floor((O - ymin(bb)) / t))
}
grid_z <- function(z) {                                          # raster aligned with the tiles at zoom z
  t <- 256 * res_z(z); r <- tile_rng(z)
  rast(ext(min(r$x) * t - O, (max(r$x) + 1) * t - O, O - (max(r$y) + 1) * t, O - min(r$y) * t),
       resolution = res_z(z), crs = "EPSG:3857")
}

out <- file.path("explorer", "tiles")
write_tiles <- function(r, z) {
  rng <- tile_rng(z); n <- 0
  for (iy in seq_along(rng$y)) {
    block <- values(r, row = (iy - 1) * 256 + 1, nrows = 256, mat = FALSE)
    if (all(is.na(block))) next
    m <- matrix(block, nrow = 256, byrow = TRUE)
    for (ix in seq_along(rng$x)) {
      v <- m[, (ix - 1) * 256 + 1:256]
      if (all(is.na(v))) next
      v[is.na(v)] <- 0
      t <- rast(nrows = 256, ncols = 256, vals = as.vector(t(v)), ext = ext(0, 256, 0, 256))
      coltab(t) <- cols
      d <- file.path(out, z, rng$x[ix]); dir.create(d, recursive = TRUE, showWarnings = FALSE)
      suppressWarnings(writeRaster(t, file.path(d, paste0(rng$y[iy], ".png")), filetype = "PNG",
                                   datatype = "INT1U", overwrite = TRUE, NAflag = NA))
      n <- n + 1
    }
  }
  cat("zoom", z, ":", n, "tiles\n")
}

# Highest zoom: reproject with nearest neighbour; lower zooms: most common class of each 2 x 2 block
t0 <- Sys.time()
r  <- project(lc, grid_z(zmax), method = "near",
              filename = tempfile(fileext = ".tif"), datatype = "INT1U", overwrite = TRUE)
cat("projected in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
for (z in zmax:zmin) {
  if (z < zmax) {
    g <- grid_z(z)
    r <- aggregate(r, fact = 2, fun = "modal", na.rm = TRUE,
                   filename = tempfile(fileext = ".tif"), datatype = "INT1U", overwrite = TRUE)
    r <- extend(r, g)                                            # the coarser tile grid may reach a bit further
    r <- crop(r, g)
    ext(r) <- ext(g)
  }
  write_tiles(r, z)
}
cat("done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
