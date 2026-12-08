# Build a standalone HTML page to explore the model results by scenario and
# municipality: explorer/arealframsk_explorer.html.
# Reads the result files that arealframsk_norge_v4.Rmd writes to results/,
# plus the Grunnkart and the municipality borders. Run from the repository root
# after each knit:
#   Rscript explorer/build_explorer.R
# The page needs an internet connection for the Leaflet library and the map tiles;
# all model data is embedded in the file.

suppressMessages({library(terra); library(sf); library(readxl); library(jsonlite)})
od <- file.path("C:/Users/muk", paste0("OneDrive - Statistisk sentralbyr", "\u00e5"), "data")

scen <- c(baseline = "Baseline", no_forest = "No forest", no_agri = "No agric. land")

# Municipal results
dfd <- as.data.frame(read_excel(file.path("results", "calculationdf.xlsx")))
dfd$kommunenummer <- sprintf("%04d", as.integer(dfd$kommunenummer))
dfd <- dfd[order(dfd$munic), ]

# Municipality borders: simplified, in lon/lat, joined to the results by kommunenummer
mm  <- vect(file.path(od, "Norway", "Basisdata_0000_Norge_3035_Kommune_GeoJSON.geojson"))
mm$kommunenummer <- sprintf("%04d", as.integer(mm$kommunenummer))
mun <- st_as_sf(mm[, "kommunenummer"])
mun <- st_simplify(mun, dTolerance = 300, preserveTopology = TRUE)
mun <- st_transform(mun, 4326)
mun$i <- match(mun$kommunenummer, dfd$kommunenummer) - 1          # 0-based index into the municipality table
mun <- mun[!is.na(mun$i), "i"]
gj <- tempfile(fileext = ".geojson")
st_write(mun, gj, layer_options = c("COORDINATE_PRECISION=4", "RFC7946=YES"), quiet = TRUE)
geo <- paste(readLines(gj, warn = FALSE, encoding = "UTF-8"), collapse = "")

# New artificial cells: union over the scenarios, with a bit per scenario
newart <- lapply(names(scen), function(nm) rast(file.path("results", paste0("newartif_", nm, ".tif"))))
cl  <- lapply(newart, function(r) as.vector(cells(r)))             # non-NA cells = new artificial
all <- sort(unique(unlist(cl)))
bits <- Reduce(`+`, lapply(seq_along(cl), function(i) (all %in% cl[[i]]) * 2^(i - 1)))
cat("New cells per scenario:", sapply(cl, length), " union:", length(all), "\n")

xy  <- xyFromCell(newart[[1]], all)
pts <- vect(xy, crs = "EPSG:3035")

# Land cover before development (plain codes), grouped: 1 forest, 2 cropland, 3 grassland, 4 heath/shrub, 0 other
lcm <- rast(file.path(od, "INCA", "Norway_files", "Grunnkart", "Grunnkart_OT.tif"))
levels(lcm) <- NULL
lcv <- extract(lcm, project(pts, crs(lcm)), ID = FALSE)[[1]]
lcg <- ifelse(lcv %in% c(400,410,420,440), 1, ifelse(lcv == 200, 2, ifelse(lcv == 320, 3, ifelse(lcv == 520, 4, 0))))

# Reserve cells have suitability above 0.5 (suitability = (percentile + reserve)/2)
suit <- rast(file.path("results", "eligtif.tif"))
res  <- as.integer(extract(suit, all)[[1]] > 0.5)

# Municipality of each cell
mi <- extract(mm[, "kommunenummer"], pts)
mi <- mi[!duplicated(mi$id.y), ]                                   # a point on a shared border: keep one
mix <- match(mi$kommunenummer, dfd$kommunenummer) - 1

# Cell centres in lon/lat, stored as integers (1e-5 degrees)
ll <- crds(project(pts, "EPSG:4326"))
keep <- !is.na(mix)
cat("Cells outside any municipality:", sum(!keep), "\n")
o  <- order(mix[keep])
cells_df <- data.frame(m = mix[keep], lat = round(ll[keep, 2] * 1e5), lon = round(ll[keep, 1] * 1e5),
                       lc = lcg[keep], res = res[keep], s = bits[keep])[o, ]
off <- c(0, cumsum(tabulate(cells_df$m + 1, nbins = nrow(dfd))))  # cells of municipality i: off[i] .. off[i+1]-1

# Municipality table
col <- function(x) if (x %in% names(dfd)) round(dfd[[x]]) else rep(NA, nrow(dfd))
munt <- list(k = dfd$kommunenummer, n = enc2utf8(dfd$munic), dem = col("artif_chg"),
             res = col("res_cells"), elig = col("elig_cells"), pop = col("pop"), pop50 = col("pop_2050"))
for (nm in names(scen)) {
  munt[[paste0("alloc_", nm)]] <- col(paste0("alloc_", nm))
  munt[[paste0("sin_", nm)]]   <- col(paste0("spill_in_", nm))
  munt[[paste0("sout_", nm)]]  <- col(paste0("spill_out_", nm))
}

data <- list(
  scen  = list(key = names(scen), label = unname(scen)),
  built = format(Sys.Date()),
  mun   = munt,
  cells = list(lat = cells_df$lat, lon = cells_df$lon, lc = cells_df$lc, res = cells_df$res,
               s = cells_df$s, off = off)
)
js <- toJSON(data, auto_unbox = TRUE, digits = NA, na = "null")

tpl  <- paste(readLines(file.path("explorer", "template.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
parts <- strsplit(tpl, "/*__DATA__*/", fixed = TRUE)[[1]]
html <- paste0(parts[1], "const D = ", js, ";\nconst GEO = ", geo, ";", parts[2])
out  <- file.path("explorer", "arealframsk_explorer.html")
con  <- file(out, open = "w", encoding = "UTF-8"); writeLines(html, con); close(con)
cat("Written", out, round(file.size(out) / 1e6, 1), "MB\n")
