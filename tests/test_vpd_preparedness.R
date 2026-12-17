# Run from project root: Rscript tests/vpd_preparedness.R
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
Sys.setenv(R_USER_CACHE_DIR = tempdir())
source("app.R", encoding = "UTF-8")
stopifnot(grepl("VPD Preparedness", as.character(ui), fixed = TRUE))

# Independently reconcile every age/region/vaccine to the existing IIS flags.
for (region in region_choices) for (age in names(age_ranges)) for (vaccine in c("dtap", "mmr")) {
  reference <- filter_age(patient, age)
  if (region != "American Samoa") reference <- reference[reference$island_atoll == region, ]
  x <- vpd_scope(patient, region, age_ranges[[age]])
  summary <- vpd_summarise(x, vaccine)
  flag <- reference[[paste0(vaccine, "_utd")]]
  stopifnot(nrow(x) == nrow(reference), sum(summary$children) == nrow(reference),
    sum(summary$eligible_children) == sum(!is.na(flag)),
    sum(summary$children_utd) == sum(flag == 1, na.rm = TRUE),
    sum(summary$reminder_children) == sum(reference$onreminder == 1 &
      reference[[paste0("need_", vaccine)]] == 1, na.rm = TRUE),
    sum(summary$eligible_children[summary$mapped]) + sum(summary$eligible_children[!summary$mapped]) == sum(!is.na(flag)))
}

# ROUTINE membership AND selected vaccine need are required. Unknown and off-island
# records remain in totals even if an erroneous coordinate is present.
fixture <- data.frame(patient_id = 1:5, community_id = letters[1:5], island_atoll = "Tutuila Island", district = "Eastern District", village = "Example", coordinate_basis = "Village point",
  county = c("A", "B", "Unknown", "Off Island", "E"), age_months = c(6, 18, 48, 60, 24),
  dtap_utd = c(1, 0, 0, 0, 1), mmr_utd = c(NA, 1, 0, 0, 1),
  onreminder = c(1, 0, 1, 1, 1), need_dtap = c(0, 1, 1, 1, 0), need_mmr = c(0, 0, 1, 1, 0),
  latitude = c(-14.3, -14.3, -14.3, -14.3, NA), longitude = -170.7)
s <- vpd_summarise(fixture, "mmr")
stopifnot(sum(s$eligible_children) == 4L, sum(s$children_utd) == 2L,
  sum(s$reminder_children) == 2L, sum(s$reminder_children[!s$mapped]) == 2L,
  sum(s$eligible_children[!s$mapped]) == 3L)
stopifnot(inherits(try(vpd_scope(rbind(fixture, fixture[1, ])), silent = TRUE), "try-error"))
for (counts in list(numeric(), 7, c(7, 7, 7), 1:9, c(1, 1, 2))) {
  scale <- vpd_count_scale(counts)
  stopifnot(length(scale$labels) == length(scale$colors), !anyNA(vpd_count_colors(counts, scale)))
}

# Public context joins and table-specific denominators, including missing villages.
census <- vpd_context$census
stopifnot(nrow(census) == 77L, !anyDuplicated(census$geoid), sum(is.na(census$population)) == 14L,
  sum(census$population, na.rm = TRUE) == 47300,
  sum(subset(read.csv("data/vpd/census_district_totals.csv"), SUMLEV == 50)$population) == 49710,
  nrow(vpd_context$polygons) == 77L, !is.null(vpd_context$grid), length(vpd_context$notes) == 0L,
  isTRUE(all.equal(census$large_households_n, census$HBG0010006 + census$HBG0010007 + census$HBG0010008)),
  isTRUE(all.equal(census$no_vehicle_n, census$HBG0260003 + census$HBG0260010)),
  isTRUE(all.equal(census$under5_households_n, census$PCT0020003 + census$PCT0020027)))
for (col in grep("_pct$", names(census), value = TRUE)) stopifnot(all(is.na(census[[col]]) | dplyr::between(census[[col]], 0, 100)))
# Prevent replacement with full coastal-water TIGER polygons. Display geometry
# should approximate the published land area, retaining every village and value.
display_km2 <- sum(as.numeric(sf::st_area(sf::st_transform(vpd_context$polygons, 32702)))) / 1e6
stopifnot(setequal(vpd_context$polygons$geoid, census$geoid),
  all(sf::st_is_valid(vpd_context$polygons)), !any(sf::st_is_empty(vpd_context$polygons)),
  display_km2 > .85 * sum(census$land_km2), display_km2 < 1.15 * sum(census$land_km2))
stopifnot(isTRUE(all.equal(census$crowded_households_n,
    rowSums(census[sprintf("HBG007%04d", c(5:7, 11:13))]))),
  isTRUE(all.equal(census$no_internet_pct, ifelse(census$HBG0420001 > 0,
    100 * census$HBG0420013 / census$HBG0420001, NA_real_))),
  all(vpd_summarise(fixture[1, ], "mmr")$eligible_children == 0),
  all(is.na(vpd_summarise(fixture[1, ], "mmr")$coverage)))
missing_context <- suppressWarnings(vpd_load_context(tempfile()))
stopifnot(is.null(missing_context$census), is.null(missing_context$polygons), is.null(missing_context$grid))

shiny::testServer(vpd_server, args = list(patient = patient, context = vpd_context,
  age_ranges = age_ranges, age_labels = age_labels, analysis_date = dashboard_dates), {
  session$setInputs(region = "American Samoa", mode = "coverage", vaccine = "dtap", age = "2_83",
    context = "population", grid = FALSE, basemap = FALSE)
  stopifnot(nrow(scope()) == nrow(patient), output$children == vpd_fmt(nrow(patient)),
    nchar(output$map) > 0, nchar(output$table) > 0)
  session$setInputs(vaccine = "mmr", age = "2_3")
  stopifnot(output$metric_value == "No eligible children", sum(summary()$eligible_children) == 0L,
    nchar(output$map) > 0)
  session$setInputs(mode = "reminder", region = "Ofu Island")
  expected <- patient |> dplyr::filter(island_atoll == "Ofu Island", onreminder == 1, need_mmr == 1)
  stopifnot(sum(summary()$reminder_children) == nrow(expected),
    nrow(scope()) == sum(patient$island_atoll == "Ofu Island"), age_label() == "2-83 months",
    !"patient_id" %in% names(export_data()), nchar(output$map) > 0)
  for (metric in c("none", names(VPD_CONTEXT_LABELS))) {
    session$setInputs(context = metric)
    stopifnot(nchar(output$map) > 0, nchar(output$census_table) > 0)
  }
  session$setInputs(grid = TRUE, context = "none")
  stopifnot(nchar(output$map) > 0)
  # Exercise actual download handlers and check local HTML dependencies are bundled.
  csv <- read.csv(output$download_data)
  stopifnot(sum(csv$reminder_children) == nrow(expected), !"patient_id" %in% names(csv),
    all(csv$analysis_date == paste(as.character(dashboard_dates), collapse = "; ")))
  archive <- unzip(output$download_map, list = TRUE)$Name
  stopifnot(all(c("map.html", "vaccination_summary.csv", "census_context.csv", "README.txt") %in% archive),
    any(grepl("map_files/.+[.]js$", archive)))
})

shiny::testServer(vpd_server, args = list(patient = patient[FALSE, ], context = missing_context,
  age_ranges = age_ranges, age_labels = age_labels, analysis_date = dashboard_dates), {
  session$setInputs(region = "American Samoa", mode = "reminder", vaccine = "mmr", age = "2_83",
    context = "population", grid = TRUE, basemap = FALSE)
  stopifnot(output$children == "0", output$metric_value == "0", output$unmapped == "0", nchar(output$map) > 0)
})
cat("VPD checks passed: all IIS age/island/vaccine combinations, context, empty states, and downloads.\n")

# Match runApp's isolated app environment; source(app.R) alone can hide missing
# dependencies when helpers accidentally close over .GlobalEnv.
app_env <- new.env(parent = globalenv())
sys.source("app.R", envir = app_env)
stopifnot(identical(environment(app_env$vpd_make_map), app_env))
isolated_map <- app_env$vpd_make_map(app_env$vpd_summarise(app_env$patient),
  app_env$vpd_context, "American Samoa", "coverage", "dtap", "population",
  FALSE, TRUE, app_env$vpd_count_scale(1:3), app_env$dashboard_dates)
stopifnot(inherits(isolated_map, "leaflet"))
cat("PASS: isolated Shiny startup and street basemap\n")
