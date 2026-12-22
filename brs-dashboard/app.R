# app.R -----------------------------------------------------------------------
# Shiny auto-sources every file in R/ (alphabetically) before this file runs,
# so constants, prep, filters, and the modules are already available here.

library(shiny)
library(bslib)
library(tidyverse)
library(lubridate)
library(plotly)
library(sf)

options(shiny.maxRequestSize = 500 * 1024^2)

VCGI_BASE <- paste0(
  "https://maps.vcgi.vermont.gov/arcgis/rest/services/",
  "VCGI_services/VCGI_BASEMAP_WM_CACHE_v2/MapServer"
)

towns <- st_read(
  paste0(
    VCGI_BASE,
    "/20/query?where=1%3D1&outFields=TOWNNAME&",
    "returnGeometry=true&outSR=4326&f=geojson"
  ),
  quiet = TRUE
)

counties <- st_read(
  paste0(
    VCGI_BASE,
    "/22/query?where=1%3D1&outFields=CNTYNAME&",
    "returnGeometry=true&outSR=4326&f=geojson"
  ),
  quiet = TRUE
)

state_outline <- sf::st_sf(geometry = sf::st_union(sf::st_geometry(towns)))

ui <- page_navbar(
  title = tags$span(class = "brand", "BRISTOL RESCUE"),
  window_title = "EMS Operations Analytics",
  theme = app_theme,
  id = "main_nav",
  fillable = FALSE,                       # let long tabs scroll
  header = tags$head(tags$link(rel = "stylesheet", href = "styles.css")),

  sidebar = sidebar(
    width = 280,

    h6("Data"),
    fileInput("file", NULL, buttonLabel = "Browse...", placeholder = "Upload .csv, .rds or .parquet",
              accept = c(".csv", ".rds", ".parquet"), width = "100%"),
    hr(),

    h6("Filters"),
    radioButtons(
      "time_filter", "Time Period",
      choices = c("All Time" = "all", "Filter by Year" = "year", "Last X Months" = "months")
    ),
    conditionalPanel(
      "input.time_filter == 'year'",
      selectInput("year", "Select Year", choices = NULL)
    ),
    conditionalPanel(
      "input.time_filter == 'months'",
      sliderInput("months", "Number of Months", min = 1, max = 24, value = 6, step = 1),
      div(style = "font-size: 10px;", textOutput("date_range"))
    ),
    hr(),
    radioButtons(
      "call_type", "Call Type",
      choices = c("911 Response" = "911", "Transfer" = "transfer")
    ),
    hr(),
    uiOutput("view_summary")
  ),

  nav_panel("Overview",          mod_overview_ui("overview")),
  nav_panel("Event",             mod_event_ui("event")),
  nav_panel("Destinations",      mod_destinations_ui("dest")),
  nav_panel("Mutual Aid",        mod_mutual_aid_ui("ma")),
  nav_panel("Turnovers",         mod_turnovers_ui("turn")),
  nav_panel("Map",               mod_map_ui("map")),
  nav_panel("Search",            mod_search_ui("search")),
  nav_panel("Data Quality",      mod_quality_ui("dq"))
)

server <- function(input, output, session) {

  # ---- Data ----------------------------------------------------------------
  master <- reactiveVal(NULL)             # the prepped dataset, set once per upload

  observeEvent(input$file, {
    res <- tryCatch(
      withProgress(
        message = "Loading and preparing data...", value = 0.5,
        load_ems(input$file$datapath, input$file$name)
      ),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      }
    )
    req(res)

    master(res)

    yrs <- year_choices(res)
    updateSelectInput(session, "year", choices = yrs, selected = max(yrs))

    showNotification(paste0("Loaded ", format(nrow(res), big.mark = ","), " calls."),
                     type = "message")
    missing_cols <- attr(res, "missing_optional")
    if (length(missing_cols)) {
      showNotification(
        paste0(length(missing_cols), " optional column(s) not found; related charts may be empty."),
        type = "warning", duration = 10
      )
    }
  })

  # ---- Filters: plain row filters, no heavy computation ------------------------
  by_type <- reactive({
    validate(need(master(), "Upload a dataset in the sidebar to begin."))
    filter_call_type(master(), input$call_type)
  })

  filtered_data <- reactive({
    apply_time_filter(by_type(), input$time_filter, input$year, input$months)
  })

  period_txt <- reactive(period_label(input$time_filter, input$year, input$months))

  output$date_range <- renderText({
    d <- by_type()
    req(nrow(d) > 0, input$months)
    latest   <- max(d$date, na.rm = TRUE)
    earliest <- latest %m-% lubridate::period(input$months, units = "months")
    paste(format(earliest, "%B %d, %Y"), "-", format(latest, "%B %d, %Y"))
  })

  output$view_summary <- renderUI({
    req(master())
    scope <- switch(input$time_filter,
                    all = "All time",
                    year = input$year,
                    months = paste("Last", input$months, "months"))
    div(class = "view-summary",
        div(class = "vs-n", format(nrow(filtered_data()), big.mark = ",")),
        div(class = "vs-label",
            paste(if (input$call_type == "911") "911 response calls" else "transfer calls",
                  "\u00b7", scope)))
  })

  # ---- Tabs ------------------------------------------------------------------
  #mod_overview_geocode("geocode", filtered_data)
  mod_overview_server("overview", filtered_data, by_type)
  mod_event_server("event", filtered_data, period_txt)
  mod_destinations_server("dest", filtered_data, period_txt)
  mod_mutual_aid_server("ma", filtered_data, period_txt)
  mod_turnovers_server("turn", filtered_data, period_txt)
  mod_map_server("map", filtered_data, period_txt, towns, counties, state_outline)
  mod_search_server("search", master)
  mod_quality_server("dq", master, filtered_data)
}

shinyApp(ui, server)
