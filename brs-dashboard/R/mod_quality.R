# R/mod_quality.R ------------------------------------------------------------------------------
# Looks at the FULL uploaded dataset (master), plus the size of the current view.

mod_quality_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("kpis")),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Missing Values by Column"),
           card_body(plotlyOutput(ns("missing"), height = "460px"))),
      card(card_header("Data Checks"),
           card_body(tableOutput(ns("checks")),
                     p(class = "text-muted small mb-0",
                       "Rows with problems are still included in charts unless a tab's own duration limits exclude them.")))
    )
  )
}

mod_quality_server <- function(id, master, data) {
  moduleServer(id, function(input, output, session) {

    ready <- reactive(validate(need(master(), "Upload a dataset to see data quality checks.")))

    output$kpis <- renderUI({
      if (is.null(master())) {
        return(
          card(
            card_header("Dataset Requirements"),
            card_body(
              p("Upload an EMS dataset to begin. Your file must contain the following columns:"),
              tags$ul(
                lapply(COLS, tags$li)
              )
            )
          )
        )
      }
      
      d <- master()
      rng <- range(d$date, na.rm = TRUE)
      kpi_row(
        kpi_box("Rows Loaded", fmt_int(nrow(d)), sub = paste(ncol(d) - length(intersect(DERIVED_COLS, names(d))), "source columns"),
                icon_name = "chart-bar"),
        kpi_box("Date Range", paste(format(rng[1], "%b %Y"), "\u2013", format(rng[2], "%b %Y")),
                sub = paste(fmt_int(as.numeric(diff(as.Date(rng))) + 1), "days"), icon_name = "calendar"),
        kpi_box("Rows in Current View", fmt_int(nrow(data())),
                sub = "after sidebar filters", icon_name = "phone")
      )
    })

    missing_pct <- reactive({
      ready()
      d <- master()[setdiff(names(master()), DERIVED_COLS)]
      tibble(column = names(d), pct = vapply(d, function(x) mean(is.na(x)), numeric(1)))
    })

    output$missing <- renderPlotly({
      m <- missing_pct() |> filter(pct > 0) |> arrange(desc(pct)) |> slice_head(n = 20)
      validate(need(nrow(m) > 0, "No missing values found in the source columns."))

      m <- m |> mutate(column = factor(column, levels = rev(column)),
                       hover = paste0(column, ": ", sprintf("%.1f%%", 100 * pct), " missing"))
      p <- ggplot(m, aes(column, pct, text = hover)) +
        geom_col(fill = EMS_COLORS[1], width = 0.7) +
        coord_flip() +
        scale_x_discrete(labels = function(x) stringr::str_trunc(x, 42)) +
        scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
        labs(x = NULL, y = "Share of rows missing",
             title = "Columns with the most missing values (top 20)") +
        theme_ems()
      ems_plotly(p)
    })

    output$checks <- renderTable({
      ready()
      d <- master()
      n <- nrow(d)
      chk <- function(label, rows) tibble(Check = label, Rows = rows)
      inc <- d[[INCIDENT_COL]]

      bind_rows(
        chk("Missing call date", sum(is.na(d$date))),
        chk("Missing unit-notified time", sum(is.na(d$notified))),
        chk("Missing back-in-service time", sum(is.na(d$back_in_service))),
        chk("Back in service before notified", sum(d$back_in_service < d$notified, na.rm = TRUE)),
        chk("Missing total event duration", sum(is.na(d$total_event_duration))),
        chk("Negative total event duration", sum(d$total_event_duration < 0, na.rm = TRUE)),
        chk("Total event duration over 24 hours", sum(d$total_event_duration > 1440, na.rm = TRUE)),
        chk("Negative dispatch-to-destination time", sum(d$dispatch_destination < 0, na.rm = TRUE)),
        chk("Negative unit reset time", sum(d$ready < 0, na.rm = TRUE)),
        chk("Rows sharing an incident number (multi-unit)",
            sum(duplicated(inc) | duplicated(inc, fromLast = TRUE)))
      ) |>
        mutate(`% of rows` = sprintf("%.2f%%", 100 * Rows / n),
               Rows = fmt_int(Rows))
    }, striped = TRUE, width = "100%")
  })
}
