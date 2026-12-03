# Sample the Global Aridity Index (v3.1) at every study site in MetaAnalysis_data_v2.xlsx.
# Run from the repo root:  Rscript scripts/02_extract_aridity.R [path/to/ai_v31_yr.tif]
#
# Source: Global Aridity Index and Potential Evapotranspiration Database v3.1,
# ANNUAL layer (Zomer, Xu & Trabucco 2022, Scientific Data 9:409,
# doi 10.1038/s41597-022-01493-1; data on figshare, doi 10.6084/m9.figshare.7504448).
# This is the same raster, version and extraction as the soil_transplants
# meta-analysis (resolve_aridity() in its functions.R).
#
# By default the GeoTIFF is read straight out of the zip on figshare over HTTP
# (a GDAL /vsizip/ + /vsicurl/ virtual path), so the ~1 GB zip is never
# downloaded in full; only the tiles under the sites are fetched (~2-3 min).
# To use a local copy instead, pass the path to the unzipped ai_v31_yr.tif.
# Use v3.1, NOT v3.0 (ai_v3_yr.tif): v3.0 under-estimates the index (too dry).
#
# Aridity index = mean annual precipitation / mean annual reference ET0
# (1970-2000). It INCREASES as conditions get WETTER, so a positive slope on
# aridity means a larger effect at wetter sites. The raster stores the index
# x 10,000 as integers; the raw integer is cached and scaled by 1e-4 here.
#
# Each unique Study_ID x (lat, lon) is a point. Sites with no coordinates in the
# data, or with coordinates known to be wrong (BAD_COORDS), get no value and are
# excluded from the aridity analysis. Sea cells in this layer hold 0 (no land
# site has AI = 0 to four decimals), so a site on a sea cell (coastal or island
# sites, rounded coordinates) takes the nearest land cell within 25 km - the same
# rule scripts/01_extract_biomes.R uses for sites just off an ecoregion polygon.
# Writes data/study_aridity.csv, read by add_aridity() in R/00_functions.R.

suppressPackageStartupMessages({ library(terra); library(readxl); library(dplyr) })

ARIDITY_RASTER <- paste0("/vsizip/{/vsicurl/https://ndownloader.figshare.com/files/56300327}",
                         "/Global-AI_ET0__annual_v3_1/ai_v31_yr.tif")
ARIDITY_SCALE <- 1e-4          # published integers -> aridity index
ARIDITY_NODATA <- 65535        # uint16 fill value (no data)
NEAREST_KM <- 25               # max distance to borrow a land cell for sites on sea cells
# coordinates in the data known to be wrong: excluded rather than guessed
BAD_COORDS <- c("#1609" = "coordinates (32.31, 63.918) are in Afghanistan, study is in Spain")

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[1] else ARIDITY_RASTER

# UNEP (1997) classes, as in the Global Aridity Index documentation
aridity_class <- function(ai) {
  as.character(cut(ai, breaks = c(-Inf, 0.03, 0.2, 0.5, 0.65, Inf),
                   labels = c("Hyper-arid", "Arid", "Semi-arid", "Dry sub-humid", "Humid"), right = FALSE))
}

raw <- read_excel("MetaAnalysis_data_v2.xlsx", sheet = "Invertebrates", guess_max = 5000, .name_repair = "unique_quiet")
sites <- tibble(Study_ID = trimws(raw$Study_ID), Author_Year = trimws(raw$Author_Year), Country = trimws(raw$Country),
                Latitude_decimal = suppressWarnings(as.numeric(raw$Latitude_decimal)),
                Longitude_decimal = suppressWarnings(as.numeric(raw$Longitude_decimal))) |>
  filter(!is.na(Study_ID)) |>
  distinct(Study_ID, Latitude_decimal, Longitude_decimal, .keep_all = TRUE) |>
  arrange(Study_ID)

no_xy <- is.na(sites$Latitude_decimal) | is.na(sites$Longitude_decimal)
bad <- sites$Study_ID %in% names(BAD_COORDS)
if (any(no_xy)) message("No coordinates (excluded from the aridity analysis): ",
                        paste(sites$Study_ID[no_xy], collapse = ", "))
if (any(bad)) message("Wrong coordinates (excluded from the aridity analysis): ",
                      paste(sites$Study_ID[bad], collapse = ", "))

# sample each distinct coordinate once
xy <- sites |> filter(!no_xy, !bad) |> distinct(Latitude_decimal, Longitude_decimal)
message(sprintf("Sampling aridity at %d distinct coordinates from\n  %s", nrow(xy), src))
r <- rast(src)
pts <- vect(as.data.frame(xy), geom = c("Longitude_decimal", "Latitude_decimal"), crs = "EPSG:4326")
xy$aridity_raw <- as.numeric(extract(r, pts, ID = FALSE)[[1]])
xy$aridity_raw[xy$aridity_raw %in% c(0, ARIDITY_NODATA)] <- NA
xy$match <- ifelse(is.na(xy$aridity_raw), NA, "point sample")

# sites on sea / no-data cells: nearest land cell within NEAREST_KM
for (i in which(is.na(xy$aridity_raw))) {
  lat <- xy$Latitude_decimal[i]; lon <- xy$Longitude_decimal[i]
  dlat <- NEAREST_KM / 111 * 1.2; dlon <- dlat / cos(lat * pi / 180)
  w <- as.data.frame(crop(r, ext(lon - dlon, lon + dlon, lat - dlat, lat + dlat)), xy = TRUE, na.rm = TRUE)
  names(w)[3] <- "v"
  w <- w[w$v > 0 & w$v != ARIDITY_NODATA, ]
  if (!nrow(w)) { xy$match[i] <- sprintf("no land cell within %d km", NEAREST_KM); next }
  km <- as.numeric(distance(cbind(lon, lat), as.matrix(w[, c("x", "y")]), lonlat = TRUE)) / 1000
  j <- which.min(km)
  if (km[j] <= NEAREST_KM) {
    xy$aridity_raw[i] <- w$v[j]; xy$match[i] <- sprintf("nearest land cell, ~%.1f km", km[j])
  } else xy$match[i] <- sprintf("no land cell within %d km (nearest ~%.0f km)", NEAREST_KM, km[j])
}

out <- sites |> left_join(xy, by = c("Latitude_decimal", "Longitude_decimal")) |>
  mutate(aridity_raw = ifelse(Study_ID %in% names(BAD_COORDS), NA, aridity_raw),
         aridity_index = aridity_raw * ARIDITY_SCALE,
         aridity_class = aridity_class(aridity_index),
         match = case_when(is.na(Latitude_decimal) | is.na(Longitude_decimal) ~ "no coordinates",
                           Study_ID %in% names(BAD_COORDS) ~ paste("excluded:", BAD_COORDS[Study_ID]),
                           TRUE ~ match),
         aridity_source = basename(src))

# sanity checks: the index is never negative, and no real site exceeds ~20
bad <- !is.na(out$aridity_index) & (out$aridity_index < 0 | out$aridity_index > 20)
if (any(bad)) stop("Implausible aridity values (check the x10,000 scaling / NoData): ",
                   paste(out$Study_ID[bad], collapse = ", "))
if (any(grepl("^no land", out$match)))
  warning("No aridity value for: ", paste(out$Study_ID[grepl("^no land", out$match)], collapse = ", "))

dir.create("data", showWarnings = FALSE)
write.csv(out, "data/study_aridity.csv", row.names = FALSE)
message(sprintf("wrote data/study_aridity.csv: %d study-sites, %d with an aridity value (range %.3f - %.3f)",
                nrow(out), sum(!is.na(out$aridity_index)),
                min(out$aridity_index, na.rm = TRUE), max(out$aridity_index, na.rm = TRUE)))
# country check: a "Hyper-arid" site in a temperate country points to a bad coordinate
print(as.data.frame(out |> filter(!is.na(aridity_index)) |> count(aridity_class, name = "study_sites")), row.names = FALSE)
print(as.data.frame(out |> filter(match != "point sample") |> select(Study_ID, Country, match, aridity_index)), row.names = FALSE)
