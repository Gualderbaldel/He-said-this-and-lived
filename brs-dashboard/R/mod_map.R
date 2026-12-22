# R/mod_map.R ----------------------------------------------------------------------------
# Needs: leaflet, leaflet.extras (heat map), sf. Install: install.packages("leaflet.extras")

# Pure data step (no leaflet). One row per map spot.
# For a time measure, only calls with a value between 0 and max_minutes are used.
map_spots <- function(d, value_col = "calls", stat = c("median", "p90"),
                      digits = 5, min_calls = 1, max_minutes = 1000) {
  stat <- match.arg(stat)
  agg  <- function(x) if (stat == "median") median(x, na.rm = TRUE) else q90(x)
  
  d <- d |> filter(!is.na(lat), !is.na(lng))
  if (value_col != "calls") {
    d <- d |> filter(!is.na(.data[[value_col]]),
                     .data[[value_col]] > 0, .data[[value_col]] < max_minutes)
  }
  
  d |>
    mutate(lat_r = round(lat, digits), lng_r = round(lng, digits)) |>
    group_by(lat_r, lng_r) |>
    summarise(calls = n(),
              value = if (value_col == "calls") n() else agg(.data[[value_col]]),
              .groups = "drop") |>
    filter(calls >= min_calls, !is.na(value), is.finite(value))
}

HEAT_COLORS <- c("blue", "cyan", "green", "yellow", "red")   # leaflet.heat's default gradient

mod_map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      card_header("Map Settings"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 2, 2, 2),
          radioButtons(ns("view"), "View",
                       choices = c("Individual locations" = "points", "Heat map" = "heat")),
          selectInput(ns("color_by"), "Measure",
                      choices = c("Number of calls" = "calls", INTERVAL_COLS)),
          selectInput(ns("stat"), "Statistic (time measures)",
                      choices = c("Median" = "median", "90th percentile" = "p90")),
          sliderInput(ns("min_calls"), "Minimum calls per spot",
                      min = 1, max = 20, value = 1, step = 1),
          uiOutput(ns("coverage"))
        ),
        conditionalPanel(
          condition = "input.view == 'heat'", ns = ns,
          layout_columns(
            col_widths = c(4, 8),
            sliderInput(ns("heat_radius"), "Heat radius (pixels)",
                        min = 5, max = 50, value = 18, step = 1),
            p(class = "text-muted small",
              "For \"Number of calls\" the heat shows where calls are concentrated. For a time ",
              "measure it is weighted by that measure, so busy areas can look hotter just from volume; ",
              "raise \"Minimum calls per spot\" to ignore one-off locations.")
          )
        )
      )
    ),
    card(card_header("Incident Map"),
         card_body(leaflet::leafletOutput(ns("map"), height = "620px")))
  )
}

# state_outline: pass it in once from app.R (see below) so it isn't recomputed per session.
mod_map_server <- function(id, data, period, towns, counties, state_outline = NULL) {
  moduleServer(id, function(input, output, session) {
    
    if (is.null(state_outline)) {
      state_outline <- sf::st_sf(geometry = sf::st_union(sf::st_geometry(towns)))
    }
    
    mapped <- reactive({
      d <- data()
      validate(need(all(c("lat", "lng") %in% names(d)) && any(!is.na(d$lat)),
                    "No coordinates yet. Build the E911 lookup, then re-upload the data."))
      d
    })
    
    digits <- reactive(if (SHOW_PHI) 5 else 3)    # 5 = every address its own spot; 3 = ~100 m
    
    spots <- reactive({
      req(input$color_by, input$stat, input$min_calls)
      s <- map_spots(mapped(), input$color_by, input$stat, digits(), input$min_calls)
      validate(need(nrow(s) > 0, "No spots meet the current settings."))
      s
    })
    
    output$coverage <- renderUI({
      d <- mapped()
      div(class = "field", div(class = "field-label", "Calls on map"),
          div(class = "field-value", sprintf("%.1f%%", 100 * mean(!is.na(d$lat) & !is.na(d$lng)))))
    })
    
    # Base map: tiles and boundaries only. Calls are added by the observer below.
    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addTiles(
          urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
          attribution = "&copy; OpenStreetMap contributors"
        ) |>
        leaflet::addPolygons(data = state_outline, fill = FALSE, color = "#172B3A",
                             weight = 3, group = "State boundary") |>
        leaflet::addPolygons(data = counties, fill = FALSE, color = "#D18B35", weight = 2,
                             group = "County boundaries", label = ~CNTYNAME) |>
        leaflet::addPolygons(data = towns, fill = FALSE, color = "#8295A5", weight = 0.8,
                             group = "Town boundaries", label = ~TOWNNAME) |>
        leaflet::addLayersControl(
          overlayGroups = c("State boundary", "County boundaries", "Town boundaries"),
          options = leaflet::layersControlOptions(collapsed = FALSE)
        )
    })
    
    # THE BUG FIX. Shiny doesn't render a map in a tab you haven't opened, and anything sent to
    # it through leafletProxy() before then is silently dropped. That's why the calls only
    # appeared after you touched a setting. Leaflet reports input$map_bounds once the map really
    # exists, so we wait for that (once) before drawing anything.
    map_ready <- reactiveVal(FALSE)
    observeEvent(input$map_bounds, map_ready(TRUE), once = TRUE)
    
    # Zoom to the data when the map first appears or the filtered data changes
    observe({
      req(map_ready())
      d <- mapped() |> filter(!is.na(lat), !is.na(lng))
      req(nrow(d) > 0)
      leaflet::leafletProxy("map") |>
        leaflet::fitBounds(min(d$lng) - 0.005, min(d$lat) - 0.005,
                           max(d$lng) + 0.005, max(d$lat) + 0.005)
    })
    
    # Draw the calls (re-runs on any setting change, once the map is ready)
    observe({
      req(map_ready(), input$view)
      s   <- spots()
      lab <- if (input$color_by == "calls") "Calls" else
        paste(if (input$stat == "median") "Median" else "90th pct",
              names(INTERVAL_COLS)[INTERVAL_COLS == input$color_by])
      
      proxy <- leaflet::leafletProxy("map", data = s) |>
        leaflet::clearGroup("calls") |>
        leaflet.extras::clearHeatmap() |>
        leaflet::removeControl("legend")
      
      if (input$view == "heat") {
        req(input$heat_radius)
        proxy |>
          leaflet.extras::addHeatmap(
            lng = ~lng_r, lat = ~lat_r, intensity = ~value,
            max = max(stats::quantile(s$value, 0.95, names = FALSE), 1e-9),
            radius = input$heat_radius, blur = max(5, round(input$heat_radius * 0.8)),
            minOpacity = 0.25, group = "calls"
          ) |>
          leaflet::addLegend("bottomright", colors = HEAT_COLORS,
                             labels = c("Low", "", "", "", "High"),
                             title = lab, layerId = "legend")
      } else {
        pal <- leaflet::colorNumeric("YlOrRd", s$value)
        proxy |>
          leaflet::addCircleMarkers(
            lng = ~lng_r, lat = ~lat_r, group = "calls",
            radius = ~pmin(4 + sqrt(calls) * 2, 28), color = ~pal(value),
            stroke = FALSE, fillOpacity = 0.7,
            label = ~paste0(calls, " calls | ", lab, ": ", round(value, 1))
          ) |>
          leaflet::addLegend("bottomright", pal = pal, values = ~value,
                             title = lab, layerId = "legend")
      }
    })
  })
}