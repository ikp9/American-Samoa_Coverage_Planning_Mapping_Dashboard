# Run from the project root after scripts/fetch_vpd_sources.ps1.
# This script reads public Census/SPC files only; no IIS records are joined.
raw <- file.path("data", "vpd", "raw")
destination <- file.path("data", "vpd")
unzip(file.path(raw, "as2020.dhc.zip"), exdir = file.path(raw, "dhc"))
unzip(file.path(raw, "as2020.h1.dhc.zip"), exdir = file.path(raw, "h1"))
read_pipe <- function(path) read.delim(path, sep = "|", header = FALSE,
  colClasses = "character", quote = "", comment.char = "", na.strings = c("", "."),
  fileEncoding = "latin1", check.names = FALSE)
layout <- readxl::read_excel(file.path(raw, "geo_layout.xlsx"), col_names = FALSE,
  col_types = "text", .name_repair = "minimal")
fields <- layout[[2]][!is.na(suppressWarnings(as.numeric(layout[[3]])))]
read_geo <- function(path) {
  x <- read_pipe(path)
  stopifnot(ncol(x) == length(fields))
  names(x) <- fields
  x[x$GEOCOMP == "00" & x$GEOVAR == "00" & x$CHARITER == "000", ]
}
geo <- read_geo(file.path(raw, "dhc", "asgeo2020.dhc"))
complete_geo <- read_geo(file.path(raw, "h1", "asgeo2020.h1.dhc"))
places <- complete_geo[complete_geo$SUMLEV == "160", ]
places$LOGRECNO <- geo$LOGRECNO[match(places$GEOCODE, geo$GEOCODE)]
districts <- complete_geo[complete_geo$SUMLEV == "050", ]
counties <- complete_geo[complete_geo$SUMLEV == "060", ]
parts <- complete_geo[complete_geo$SUMLEV == "070", ]
parts$district <- districts$NAME[match(parts$COUNTY, districts$COUNTY)]
parts$county <- sub(" county$", "", counties$NAME[match(paste0(parts$STATE, parts$COUNTY, parts$COUSUB), counties$GEOCODE)])
collapse_parts <- function(field) vapply(places$PLACE, function(id) {
  paste(sort(unique(na.omit(parts[[field]][parts$PLACE == id]))), collapse = "; ")
}, character(1))
out <- data.frame(geoid = places$GEOCODE, village = sub(" village$", "", places$NAME),
  district = collapse_parts("district"), county = collapse_parts("county"),
  land_km2 = as.numeric(places$AREALAND) / 1e6, census_year = 2020L)
# Island is used only for map navigation; preserve cross-district village labels.
out$island_atoll <- ifelse(grepl("Manu'a", out$district),
  ifelse(out$county == "Ofu", "Ofu Island", ifelse(out$county == "Olosega", "Olosega Island", "Ta'u Island")),
  ifelse(out$district %in% c("Rose Island", "Swains Island"), out$district,
    ifelse(out$village == "Aunu'u", "Aunu'u Island", "Tutuila Island")))
stopifnot(!anyDuplicated(out$geoid), all(nzchar(out$district)), all(nzchar(out$county)))
matrix <- readxl::read_excel(file.path(raw, "matrix.xlsx"), sheet = "All Other Tables Matrixes",
  col_names = FALSE, col_types = "text", .name_repair = "minimal")
dict <- data.frame(table = matrix[[2]], label = matrix[[3]], variable = matrix[[4]],
  segment = suppressWarnings(as.integer(matrix[[5]])))
dict <- dict[!is.na(dict$variable) & grepl("^[PH][A-Z0-9]+$", dict$variable) & !is.na(dict$segment), ]
# Use the American Samoa matrix as published (its segmentation differs from CNMI).
dict$column <- ave(seq_len(nrow(dict)), dict$segment, FUN = seq_along) + 5L
wanted <- c("P0010001", "HBG0010001", "HBG0010006", "HBG0010007", "HBG0010008",
  "HBG0070001", sprintf("HBG007%04d", c(5:7, 11:13)), "HBG0080001",
  "HBG0260001", "HBG0260003", "HBG0260010", "PBG0730001", "PBG0730002",
  "PCT0020001", "PCT0020003", "PCT0020027", "HBG0420001", "HBG0420013")
stopifnot(all(wanted %in% dict$variable))
for (segment in unique(dict$segment[dict$variable %in% wanted])) {
  tab <- read_pipe(file.path(raw, "dhc", sprintf("as%05d2020.dhc", segment)))
  stopifnot(ncol(tab) == sum(dict$segment == segment) + 5L, !anyDuplicated(tab[[5]]))
  rows <- match(places$LOGRECNO, tab[[5]])
  spec <- dict[dict$segment == segment & dict$variable %in% wanted, ]
  for (i in seq_len(nrow(spec))) {
    value <- suppressWarnings(as.numeric(tab[[spec$column[i]]][rows]))
    value[value < 0] <- NA_real_
    out[[spec$variable[i]]] <- value
  }
}
pct <- function(n, d) ifelse(is.na(d) | d <= 0, NA_real_, 100 * n / d)
out$population <- out$P0010001
out$density <- ifelse(out$land_km2 > 0, out$population / out$land_km2, NA_real_)
out$large_households_n <- out$HBG0010006 + out$HBG0010007 + out$HBG0010008
out$large_households_pct <- pct(out$large_households_n, out$HBG0010001)
out$crowded_households_n <- rowSums(out[sprintf("HBG007%04d", c(5:7, 11:13))])
out$crowded_households_pct <- pct(out$crowded_households_n, out$HBG0070001)
out$no_vehicle_n <- out$HBG0260003 + out$HBG0260010
out$no_vehicle_pct <- pct(out$no_vehicle_n, out$HBG0260001)
out$poverty_pct <- pct(out$PBG0730002, out$PBG0730001)
out$under5_households_n <- out$PCT0020003 + out$PCT0020027
out$under5_households_pct <- pct(out$under5_households_n, out$PCT0020001)
out$no_internet_pct <- pct(out$HBG0420013, out$HBG0420001)
for (field in c("HBG0070001", "HBG0080001", "HBG0260001", "HBG0420001")) {
  stopifnot(isTRUE(all.equal(out$HBG0010001, out[[field]])))
}
for (name in grep("_pct$", names(out), value = TRUE)) {
  stopifnot(all(is.na(out[[name]]) | (out[[name]] >= 0 & out[[name]] <= 100)))
}
population_spec <- dict[dict$variable == "P0010001", ]
population_tab <- read_pipe(file.path(raw, "dhc", sprintf("as%05d2020.dhc", population_spec$segment)))
totals <- geo[geo$SUMLEV %in% c("040", "050"), c("SUMLEV", "GEOCODE", "NAME", "LOGRECNO")]
totals$population <- as.numeric(population_tab[[population_spec$column]][match(totals$LOGRECNO, population_tab[[5]])])
stopifnot(totals$population[totals$SUMLEV == "040"] == 49710,
  sum(totals$population[totals$SUMLEV == "050"]) == 49710)
write.csv(totals, file.path(destination, "census_district_totals.csv"), row.names = FALSE)
# Census cartographic boundaries follow a generalized shoreline. Full TIGER/Line
# places include extensive coastal water, which obscures the islands on this map.
# Keep the same 77 GEOIDs and all published values; geometry is for display only.
boundaries <- sf::st_transform(sf::st_read(paste0("/vsizip/", normalizePath(file.path(raw, "places_cartographic.zip"), winslash = "/")), quiet = TRUE), 4326)
stopifnot(setequal(boundaries$GEOID, out$geoid))
boundaries <- boundaries[match(out$geoid, boundaries$GEOID), c("GEOID", "NAME")]
names(boundaries)[1:2] <- c("geoid", "name")
stopifnot(all(sf::st_is_valid(boundaries)))
display_km2 <- sum(as.numeric(sf::st_area(sf::st_transform(boundaries, 32702)))) / 1e6
stopifnot(display_km2 > .85 * sum(out$land_km2), display_km2 < 1.15 * sum(out$land_km2))
sf::st_write(boundaries, file.path(destination, "villages_2020.geojson"), delete_dsn = TRUE, quiet = TRUE)
write.csv(out, file.path(destination, "census_villages_2020.csv"), row.names = FALSE, na = "")
write.csv(dict[dict$variable %in% wanted, ], file.path(destination, "census_variables.csv"), row.names = FALSE)
invisible(file.copy(file.path(raw, c("spc_population_2020.tif", "spc_population_README.txt", "downloads.csv")),
  destination, overwrite = TRUE))
cat("Prepared", nrow(out), "Census villages; detailed values unavailable for", sum(is.na(out$population)), "\n")
cat("Sum of available village populations:", sum(out$population, na.rm = TRUE), "\n")
