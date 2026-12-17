# Existing IIS flags remain the sole source of vaccination eligibility/status.
VPD_CONTEXT_LABELS <- c(
  population = "Population (2020)", density = "Population per land km² (2020)",
  under5_households_n = "Children under 5 in households (2020)",
  under5_households_pct = "Under 5 (% of household population)",
  large_households_pct = "Households with 5+ people (%)",
  no_vehicle_pct = "Households without a vehicle (%)",
  poverty_pct = "Household population below poverty level (%)",
  crowded_households_pct = "Households with >1 person per room (%)",
  no_internet_pct = "Households with no internet access (%)"
)
VPD_CONTEXT_NOTES <- c(
  population = "P1: total resident population in 2020.",
  density = "P1 population / Census land area in km². This describes residential density, not contact rates.",
  under5_households_n = "PCT2: males + females under 5 in households; excludes group quarters. This age range differs from the IIS cohort.",
  under5_households_pct = "PCT2: children under 5 in households / all people in households; excludes group quarters.",
  large_households_pct = "HBG1: households with 5, 6, or 7+ people / occupied housing units. Household size does not establish crowding.",
  no_vehicle_pct = "HBG26: owner + renter households with no vehicle / occupied housing units. A potential access barrier, not a travel-time measure.",
  poverty_pct = "PBG73: people in households below the 2019 poverty level / household population for whom poverty status is determined; excludes group quarters. The income reference year is 2019.",
  crowded_households_pct = "HBG7: owner + renter households with more than 1 occupant per room / occupied housing units. Describes household crowding, not measured disease transmission.",
  no_internet_pct = "HBG42: households reporting no internet access / occupied housing units. Supports planning for outreach beyond online communication; does not measure phone access."
)
VPD_CENSUS_URL <- "https://www.census.gov/data/tables/2020/dec/2020-american-samoa.html"
VPD_SPC_URL <- "https://pacificdata.org/data/dataset/asm_population_grid_2020"
VPD_GRID_NOTE <- paste("SPC modeled population, nominal 100 m cells (2020):",
  "Source metadata describes 2011 enumeration-area population and Facebook settlement footprints, projected at 0.23% annual growth.",
  "Not a 2020 Census enumeration or an IIS denominator. Source: SPC Statistics for Development, CC Attribution.")

vpd_load_context <- function(path) {
  result <- list(census = NULL, polygons = NULL, grid = NULL, notes = character())
  tryCatch({
    result$census <- read.csv(file.path(path, "census_villages_2020.csv"),
      colClasses = c(geoid = "character"), na.strings = "", check.names = FALSE)
    stopifnot(!anyDuplicated(result$census$geoid),
      all(names(VPD_CONTEXT_LABELS) %in% names(result$census)))
  }, error = function(e) {
    result$census <<- NULL
    result$notes <<- c(result$notes, "Census context is unavailable; vaccination data remain available.")
  })
  if (!is.null(result$census)) {
    tryCatch({
      if (!requireNamespace("sf", quietly = TRUE)) stop("sf unavailable")
      shapes <- sf::st_read(file.path(path, "villages_2020.geojson"), quiet = TRUE)
      stopifnot(!anyDuplicated(shapes$geoid), setequal(shapes$geoid, result$census$geoid))
      result$polygons <- dplyr::left_join(shapes[, "geoid"], result$census, by = "geoid")
    }, error = function(e) result$notes <<- c(result$notes, "Census boundaries are unavailable. Census values remain in the table."))
  }
  tryCatch({
    if (!requireNamespace("raster", quietly = TRUE)) stop("raster unavailable")
    grid <- raster::raster(file.path(path, "spc_population_2020.tif"))
    # Zero and no-data cells are transparent; preserve positive source values.
    grid[grid <= 0] <- NA_real_
    result$grid <- leaflet::projectRasterForLeaflet(grid, method = "ngb")
  }, error = function(e) result$notes <<- c(result$notes, "The optional SPC population grid is unavailable."))
  result
}

vpd_scope <- function(patient, region = "American Samoa", age_range = c(2, 83)) {
  stopifnot(!anyDuplicated(patient$patient_id), !anyNA(patient$patient_id))
  x <- dplyr::filter(patient, age_months >= age_range[1], age_months <= age_range[2])
  if (region != "American Samoa") x <- dplyr::filter(x, .data$island_atoll == .env$region)
  x
}

vpd_summarise <- function(x, vaccine = "dtap") {
  stopifnot(vaccine %in% c("dtap", "mmr"))
  x |>
    dplyr::mutate(selected_utd = .data[[paste0(vaccine, "_utd")]],
      selected_reminder = !is.na(onreminder) & onreminder == 1 &
        !is.na(.data[[paste0("need_", vaccine)]]) & .data[[paste0("need_", vaccine)]] == 1) |>
    dplyr::group_by(community_id, island_atoll, district, county, village, coordinate_basis) |>
    dplyr::summarise(children = dplyr::n_distinct(patient_id),
      eligible_children = sum(!is.na(selected_utd)),
      children_utd = sum(selected_utd == 1, na.rm = TRUE),
      reminder_children = sum(selected_reminder),
      latitude = median(latitude, na.rm = TRUE), longitude = median(longitude, na.rm = TRUE),
      .groups = "drop") |>
    dplyr::mutate(coverage = dplyr::if_else(eligible_children > 0,
      100 * children_utd / eligible_children, NA_real_),
      mapped = is.finite(latitude) & is.finite(longitude) &
        dplyr::between(latitude, -90, 90) & dplyr::between(longitude, -180, 180) &
        dplyr::between(latitude, -15, -10) & dplyr::between(longitude, -172, -168) &
        !is.na(county) & !county %in% c("Unknown", "Off Island", ""))
}

vpd_count_scale <- function(counts) {
  counts <- counts[is.finite(counts) & counts > 0]
  cuts <- if (length(counts)) unique(floor(as.numeric(stats::quantile(counts, c(1/3, 2/3), type = 1)))) else numeric()
  cuts <- cuts[cuts < max(c(0, counts))]
  lower <- c(1, cuts + 1)
  upper <- c(cuts, Inf)
  labels <- ifelse(is.infinite(upper), paste0(lower, "+"),
    ifelse(lower == upper, as.character(lower), paste(lower, upper, sep = "–")))
  colors <- c("#69B34C", "#FAB733", "#D73027")[seq_along(labels)]
  list(cuts = cuts, labels = labels, colors = colors)
}

vpd_count_colors <- function(counts, scale) scale$colors[findInterval(counts, scale$cuts + 0.5) + 1L]
vpd_fmt <- function(x, digits = 0) ifelse(is.finite(x), format(round(x, digits), trim = TRUE, big.mark = ","), "Unavailable")
vpd_escape <- function(x) as.character(htmltools::htmlEscape(as.character(x)))

vpd_make_map <- function(summary, context, region, mode, vaccine, metric, show_grid, basemap, count_scale, analysis_date) {
  map <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) |>
    leaflet::addMapPane("vpd_census", zIndex = 410) |>
    leaflet::addMapPane("vpd_vaccination", zIndex = 430)
  if (basemap) map <- leaflet::addTiles(map, urlTemplate = dashboard_tile_url,
    attribution = dashboard_tile_attribution, options = leaflet::tileOptions(noWrap = TRUE))
  if (show_grid && !is.null(context$grid)) {
    grid_pal <- leaflet::colorBin("YlOrBr", domain = c(0, 90), bins = c(0, 10, 25, 50, 75, Inf), na.color = "transparent")
    map <- leaflet::addRasterImage(map, context$grid, colors = grid_pal, opacity = .65,
      project = FALSE, group = "SPC modeled population") |>
      leaflet::addLegend(position = "topright", pal = grid_pal, values = c(1, 90),
        title = "SPC modeled people/cell", opacity = .65)
  }
  areas <- context$polygons
  if (!is.null(areas) && region != "American Samoa") {
    areas <- areas[areas$island_atoll %in% region, ]
  }
  if (metric != "none" && !is.null(areas) && nrow(areas)) {
    domain <- context$census[[metric]]
    pal <- leaflet::colorNumeric("Purples", domain = domain, na.color = "#BDBDBD")
    popup <- paste0("<b>", vpd_escape(areas$village), "</b><br>", vpd_escape(areas$island_atoll),
      "<br>", vpd_escape(areas$district), " / ", vpd_escape(areas$county),
      "<br>", vpd_escape(VPD_CONTEXT_LABELS[[metric]]), ": ", vpd_fmt(areas[[metric]], 1),
      "<br>", vpd_escape(VPD_CONTEXT_NOTES[[metric]]))
    map <- leaflet::addPolygons(map, data = areas, fillColor = pal(areas[[metric]]),
      fillOpacity = .5, color = "#716279", weight = 1, opacity = .7,
      popup = popup, label = paste(areas$village, vpd_fmt(areas[[metric]], 1), sep = ": "),
      options = leaflet::pathOptions(pane = "vpd_census"), group = "Census 2020") |>
      leaflet::addLegend(position = "bottomleft", pal = pal, values = domain,
        title = VPD_CONTEXT_LABELS[[metric]], opacity = .6, na.label = "Unavailable")
  }
  mapped <- summary[summary$mapped & if (mode == "coverage") summary$eligible_children > 0 else summary$reminder_children > 0, ]
  vaccine_label <- if (vaccine == "dtap") "DTaP" else "MMR"
  if (nrow(mapped)) {
    colors <- if (mode == "coverage") coverage_color(mapped$coverage) else vpd_count_colors(mapped$reminder_children, count_scale)
    location <- ifelse(mapped$village == "Unknown", paste(mapped$county, "(village unknown)"), mapped$village)
    popup <- paste0("<b>", vpd_escape(location), "</b><br>", vpd_escape(mapped$island_atoll),
      "<br>", vpd_escape(mapped$district), " / ", vpd_escape(mapped$county), "<br>",
      if (mode == "coverage") paste0(vaccine_label, " UTD: ", vpd_fmt(mapped$coverage, 1), "%<br>",
        vpd_fmt(mapped$children_utd), " of ", vpd_fmt(mapped$eligible_children), " eligible children") else
        paste0(vaccine_label, " routine reminder/recall: ", vpd_fmt(mapped$reminder_children), " children"),
      "<br>", vpd_escape(mapped$coordinate_basis), "; not a household location")
    map <- leaflet::addCircleMarkers(map, data = mapped, lng = ~longitude, lat = ~latitude,
      radius = 9, color = "#243746", fillColor = colors, weight = 1.5, fillOpacity = .95,
      label = paste(location, if (mode == "coverage") paste0(vpd_fmt(mapped$coverage, 1), "%") else
        paste(vpd_fmt(mapped$reminder_children), "children"), sep = ": "), popup = popup,
      options = leaflet::pathOptions(pane = "vpd_vaccination"), group = "Vaccination")
  } else {
    map <- leaflet::addControl(map, if (mode == "coverage") "No mapped eligible children in this selection." else
      "No mapped children on the selected vaccine's reminder/recall.", position = "topleft")
  }
  map <- leaflet::addLegend(map, position = "bottomright",
    colors = if (mode == "coverage") coverage_colors else count_scale$colors,
    labels = if (mode == "coverage") coverage_legend_labels else count_scale$labels,
    title = paste(vaccine_label, if (mode == "coverage") "UTD" else "reminder count"), opacity = 1)
  map <- leaflet::addControl(map, htmltools::tags$div(style = "max-width:190px; white-space:normal; font-size:12px;",
    htmltools::tags$strong("VPD Preparedness"), htmltools::tags$br(),
    paste("Data as of", paste(format(as.Date(analysis_date), "%B %d, %Y"), collapse = "; ")),
    htmltools::tags$br(), paste(vaccine_label, if (mode == "coverage") "coverage" else "reminder/recall"),
    htmltools::tags$br(), "Census context: 2020 | Historical cases: unavailable"), position = "topleft")
  bounds <- switch(region, "Tutuila Island" = c(-170.85, -14.39, -170.53, -14.23),
    "Aunu'u Island" = c(-170.565, -14.295, -170.54, -14.275),
    "Ofu Island" = c(-169.70, -14.20, -169.65, -14.15),
    "Olosega Island" = c(-169.66, -14.20, -169.60, -14.15),
    "Ta'u Island" = c(-169.53, -14.27, -169.40, -14.20),
    "Swains Island" = c(-171.10, -11.08, -171.06, -11.04),
    c(-170.88, -14.40, -169.40, -14.10))
  leaflet::fitBounds(map, bounds[1], bounds[2], bounds[3], bounds[4])
}

vpd_ui <- function(id, age_choices, islands) {
  ns <- shiny::NS(id)
  bslib::nav_panel("VPD Preparedness",
    bslib::layout_sidebar(fillable = FALSE,
      sidebar = bslib::sidebar(width = 300,
        shiny::selectInput(ns("region"), "Island/Atoll", c("American Samoa", islands), "American Samoa"),
        shiny::radioButtons(ns("mode"), "Vaccination view", c("Vaccination coverage" = "coverage",
          "Reminder/recall" = "reminder"), "coverage"),
        shiny::radioButtons(ns("vaccine"), "Vaccine", c("DTaP" = "dtap", "MMR" = "mmr"), "dtap", inline = TRUE),
        shiny::conditionalPanel(sprintf("input['%s'] == 'coverage'", ns("mode")),
          shiny::selectInput(ns("age"), "Coverage age group", age_choices, "2_83")),
        shiny::tags$p(class = "small-note", "Reminder/recall includes children aged 2–83 months on ROUTINE with the selected vaccine's need flag."),
        shiny::tags$hr(),
        shiny::selectInput(ns("context"), "Census context", c("No census shading" = "none",
          stats::setNames(names(VPD_CONTEXT_LABELS), VPD_CONTEXT_LABELS)), "population"),
        shiny::checkboxInput(ns("grid"), "SPC modeled population grid (2020)", FALSE),
        shiny::checkboxInput(ns("basemap"), "Street basemap", TRUE),
        shiny::tags$p(class = "small-note", "Census and SPC layers provide planning context. Vaccination coverage uses eligible IIS children only."),
        shiny::downloadButton(ns("download_data"), "Download village summary"),
        shiny::downloadButton(ns("download_map"), "Download map package")
      ),
      shiny::tags$p(class = "small-note", "Historical VPD cases: unavailable. This page uses existing child vaccination data and public population context; it does not estimate outbreak risk or imply zero cases."),
      bslib::layout_columns(
        bslib::value_box("Children in selection", shiny::textOutput(ns("children")), theme = "primary"),
        bslib::value_box(shiny::textOutput(ns("metric_title")), shiny::textOutput(ns("metric_value")), theme = "primary"),
        bslib::value_box("Children without a map location", shiny::textOutput(ns("unmapped")), theme = "secondary"),
        col_widths = c(4, 4, 4)),
      bslib::card(bslib::card_header("VPD preparedness map"),
        shiny::uiOutput(ns("map_note")), leaflet::leafletOutput(ns("map"), height = "610px")),
      bslib::card(bslib::card_header("Vaccination by village"), DT::DTOutput(ns("table"))),
      bslib::accordion(open = FALSE,
        bslib::accordion_panel("Census values and definitions", shiny::uiOutput(ns("context_note")), DT::DTOutput(ns("census_table"))),
        bslib::accordion_panel("Sources and limitations",
          shiny::tags$p(shiny::tags$a(href = VPD_CENSUS_URL, target = "_blank", "U.S. Census Bureau: 2020 American Samoa Census"),
            ". DHC village values and shoreline-clipped 2020 Census cartographic boundaries. The generalized coastlines are for map display; published Census values and land-area denominators are unchanged. 14 of 77 boundaries have no row in the detailed file; their values remain unavailable."),
          shiny::tags$p(shiny::tags$a(href = VPD_SPC_URL, target = "_blank", "SPC Pacific Data Hub population grid"), ". ", VPD_GRID_NOTE),
          shiny::tags$p("A current American Samoa-specific PopGIS layer could not be verified. The SPC grid is an available related source, not a PopGIS census table. Sources checked December 17, 2026."),
          shiny::tags$p("Vaccination markers use the existing IIS village/combined-geography reference coordinates, or county centroids when only the county is known. Popups identify the coordinate basis. Census villages and combined IIS localities are not joined to Census denominators. Unmapped records remain in totals."),
          shiny::tags$p("The territory view centers Tutuila and Manu'a. Select Swains Island to view its boundary. Census villages crossing district/county lines are retained once with their combined labels."),
          shiny::tags$p("Coverage reuses existing age-specific DTaP/MMR UTD flags. MMR has no eligible denominator under 12 months. Reminder colors are relative American Samoa count bands, not outbreak-risk scores."),
          shiny::tags$p("Historical VPD case data have not been supplied. The map does not imply zero cases. Public context is cached locally; only the street basemap requires internet.")
        )
      )
    )
  )
}

vpd_server <- function(id, patient, context, age_ranges, age_labels, analysis_date) {
  shiny::moduleServer(id, function(input, output, session) {
    scope <- shiny::reactive({
      shiny::req(input$region, input$mode, input$vaccine)
      ages <- if (input$mode == "coverage") { shiny::req(input$age); age_ranges[[input$age]] } else c(2, 83)
      vpd_scope(patient, input$region, ages)
    })
    summary <- shiny::reactive(vpd_summarise(scope(), input$vaccine))
    count_scale <- shiny::reactive({
      all <- vpd_summarise(vpd_scope(patient), input$vaccine)
      vpd_count_scale(all$reminder_children[all$mapped])
    })
    age_label <- shiny::reactive(if (input$mode == "coverage") age_labels[[input$age]] else "2-83 months")
    export_data <- shiny::reactive({
      x <- summary()
      x$analysis_date <- paste(as.character(analysis_date), collapse = "; ")
      x$vaccine <- if (input$vaccine == "dtap") "DTaP" else "MMR"
      x$view <- input$mode
      x$age_group <- age_label()
      x
    })
    census_scope <- shiny::reactive({
      x <- context$census
      if (is.null(x)) return(NULL)
      if (input$region == "American Samoa") x else x[x$island_atoll %in% input$region, ]
    })
    map_widget <- shiny::reactive({
      shiny::req(input$context)
      vpd_make_map(summary(), context, input$region, input$mode, input$vaccine,
        input$context, isTRUE(input$grid), isTRUE(input$basemap), count_scale(), analysis_date)
    })
    output$children <- shiny::renderText(vpd_fmt(nrow(scope())))
    output$metric_title <- shiny::renderText(if (input$mode == "coverage") "Up to date for age" else "On vaccine reminder/recall")
    output$metric_value <- shiny::renderText({
      x <- summary()
      if (input$mode == "reminder") return(vpd_fmt(sum(x$reminder_children)))
      eligible <- sum(x$eligible_children)
      if (!eligible) return("No eligible children")
      paste0(vpd_fmt(100 * sum(x$children_utd) / eligible, 1), "% (", vpd_fmt(sum(x$children_utd)), "/", vpd_fmt(eligible), ")")
    })
    output$unmapped <- shiny::renderText({
      x <- summary()
      count <- if (input$mode == "coverage") x$eligible_children else x$reminder_children
      vpd_fmt(sum(count[!x$mapped]))
    })
    output$map_note <- shiny::renderUI({
      x <- summary()
      shiny::tags$div(class = "small-note map-note",
        shiny::tags$p(paste(if (input$vaccine == "dtap") "DTaP" else "MMR", "·", age_label(), "·",
          "IIS assessment", paste(format(analysis_date, "%B %d, %Y"), collapse = "; "), "· Census context 2020")),
        shiny::tags$p(if (input$mode == "coverage")
          "Fixed-size circles show age-specific coverage. Unmapped counts refer to eligible children." else
          "Fixed-size circles show routine reminder counts. Color bands use American Samoa-wide village counts for this vaccine and stay fixed across regions."),
        if (isTRUE(input$grid)) shiny::tags$p(VPD_GRID_NOTE),
        lapply(context$notes, shiny::tags$p))
    })
    output$map <- leaflet::renderLeaflet(map_widget())
    output$table <- DT::renderDT({
      x <- summary()
      if (input$mode == "coverage") {
        x <- x[c("island_atoll", "district", "county", "village", "children", "eligible_children", "children_utd", "coverage", "mapped", "coordinate_basis")]
        names(x) <- c("Island/Atoll", "District", "County", "Village", "Children", "Eligible", "UTD", "Coverage (%)", "Mapped", "Coordinate basis")
        DT::formatRound(DT::datatable(x, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE)), "Coverage (%)", 1)
      } else {
        x <- x[c("island_atoll", "district", "county", "village", "children", "reminder_children", "mapped", "coordinate_basis")]
        names(x) <- c("Island/Atoll", "District", "County", "Village", "Children", "On reminder/recall", "Mapped", "Coordinate basis")
        DT::datatable(x, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE))
      }
    })
    output$context_note <- shiny::renderUI({
      shiny::req(input$context)
      shiny::tags$p(class = "small-note", if (input$context == "none") "Select a census layer to view its definition." else
        VPD_CONTEXT_NOTES[[input$context]], " Missing or suppressed values and zero denominators remain unavailable.")
    })
    output$census_table <- DT::renderDT({
      x <- census_scope()
      shiny::validate(shiny::need(!is.null(x), "Census context is unavailable."))
      x <- x[c("geoid", "island_atoll", "district", "county", "village", names(VPD_CONTEXT_LABELS))]
      names(x) <- c("Census GEOID", "Island/Atoll", "District", "County", "Census village", VPD_CONTEXT_LABELS)
      DT::formatRound(DT::datatable(x, rownames = FALSE, filter = "top",
        options = list(pageLength = 10, scrollX = TRUE)), unname(VPD_CONTEXT_LABELS), 1)
    })
    output$download_data <- shiny::downloadHandler(
      filename = function() paste0("American_Samoa_VPD_", input$vaccine, "_", input$mode, "_", paste(analysis_date, collapse = "_"), ".csv"),
      content = function(file) write.csv(export_data(), file, row.names = FALSE, na = ""))
    output$download_map <- shiny::downloadHandler(
      filename = function() paste0("American_Samoa_VPD_map_", paste(analysis_date, collapse = "_"), ".zip"),
      content = function(file) {
        folder <- tempfile("as-vpd-")
        dir.create(folder)
        on.exit(unlink(folder, recursive = TRUE), add = TRUE)
        htmlwidgets::saveWidget(map_widget(), file.path(folder, "map.html"), selfcontained = FALSE, libdir = "map_files")
        write.csv(export_data(), file.path(folder, "vaccination_summary.csv"), row.names = FALSE, na = "")
        if (!is.null(census_scope())) write.csv(census_scope(), file.path(folder, "census_context.csv"), row.names = FALSE, na = "")
        writeLines(c(paste("American Samoa VPD Preparedness; assessment", analysis_date),
          paste("Selection:", input$region, input$vaccine, input$mode, age_label()),
          paste("Census layer:", input$context),
          if (input$context != "none") VPD_CONTEXT_NOTES[[input$context]],
          paste("SPC grid displayed:", isTRUE(input$grid)), VPD_GRID_NOTE,
          "IIS vaccination denominators are independent of census/SPC populations.",
          "Census shading uses shoreline-clipped 2020 cartographic boundaries (1:500,000). Published values and land-area denominators are unchanged.",
          "14 of 77 Census village boundaries have no detailed-file row. Missing data are not zeros.",
          "Unmapped vaccination records remain in summary totals. Coordinates are village reference points.",
          "No historical case data supplied. Reminder count bands are relative counts, not outbreak-risk categories.",
          "Extract the full ZIP and open map.html. Local layers work offline; street tiles require internet.",
          VPD_CENSUS_URL, VPD_SPC_URL, context$notes), file.path(folder, "README.txt"))
        zip::zipr(file, files = list.files(folder, full.names = TRUE), root = folder)
      })
    list(scope = scope, summary = summary, export_data = export_data, map = map_widget)
  })
}
