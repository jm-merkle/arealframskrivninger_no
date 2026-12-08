# Download OSM roads (motorway, trunk, primary) for the three case areas once,
# and save them to ancillary/ as GeoPackages. Same query as osm_get_streets() in
# the notebook. Run from the repository root.
suppressMessages({library(terra); library(sf); library(osmdata); library(dplyr)})
od  <- file.path("C:/Users/muk", paste0("OneDrive - Statistisk sentralbyr", "\u00e5"), "data")
lcm <- rast(file.path(od, "INCA", "Norway_files", "Grunnkart", "Grunnkart_OT.tif"))
areas <- list(oslo       = ext(4300000, 4400000, 4020000, 4120000),
              hallingdal = ext(4200000, 4350000, 4100000, 4250000),
              alta       = ext(4806000, 4856000, 5228000, 5278000))
dir.create("ancillary", showWarnings = FALSE)
# public Overpass servers, tried in turn
servers <- c("https://overpass-api.de/api/interpreter",
             "https://overpass.kumi.systems/api/interpreter",
             "https://overpass.private.coffee/api/interpreter",
             "https://maps.mail.ru/osm/tools/overpass/api/interpreter")
for (nm in names(areas)) {
  f <- file.path("ancillary", paste0("roads_", nm, ".gpkg"))
  if (file.exists(f)) { cat(nm, ": already cached\n"); next }
  bb <- st_bbox(project(as.polygons(areas[[nm]], crs = crs(lcm)), "EPSG:4326"))
  res <- NULL
  for (i in seq_along(servers)) {
    res <- tryCatch({ set_overpass_url(servers[i]); opq(bb, timeout = 120) } %>%
                      add_osm_feature(key = "highway", value = c("motorway","trunk","primary")) %>%
                      osmdata_sf(),
                    error = function(e) { cat(nm, ":", servers[i], "failed:", conditionMessage(e), "\n"); NULL })
    if (!is.null(res)) { cat(nm, ": downloaded from", servers[i], "\n"); break }
    Sys.sleep(5)
  }
  if (is.null(res) || is.null(res$osm_lines) || !nrow(res$osm_lines)) { cat(nm, ": no roads\n"); next }
  v <- project(vect(res$osm_lines[, c("osm_id","highway")]), crs(lcm))
  writeVector(v, f, overwrite = TRUE)
  cat(nm, ":", nrow(v), "road segments saved to", f, "\n")
  Sys.sleep(10)
}
