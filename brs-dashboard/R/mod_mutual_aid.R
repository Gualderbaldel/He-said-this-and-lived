# R/mod_mutual_aid.R --------------------------------------------------------------------

mod_mutual_aid_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("kpis")),
    card(
      card_header("Mutual-Aid Calendar"),
      card_body(
        layout_columns(
          col_widths = c(10, 2),
          plotlyOutput(ns("calendar"), height = "480px"),
          selectInput(ns("year"), "Select Year", choices = NULL)
        )
      )
    ),
    layout_columns(
      col_widths = c(7,5),
      card(
        card_header("Mutual-Aid Calls by Day of Week"),
        card_body(
            plotlyOutput(ns("weekday"), height = "360px")
        )
      ),
      card(
        card_header("Mutual-Aid Calls by Day of Week and Hour"),
        card_body(
            plotlyOutput(ns("heatmap"), height = "360px"),
        )
      )
    ),
    card(
      card_header("Event Duration: Mutual Aid vs. Other Calls"),
      card_body(
        layout_columns(
          col_widths = c(8, 4),
          plotlyOutput(ns("density"), height = "360px"),
          div(
            sliderInput(ns("max_min"), "Maximum duration shown (minutes)",
                        min = 100, max = 1500, value = 600, step = 50),
            tableOutput(ns("duration_table"))
          )
        )
      )
    )
  )
}

mod_mutual_aid_server <- function(id, data, period) {
  moduleServer(id, function(input, output, session) {

    # Year dropdown follows the data, keeping the current choice when possible
    observe({
      yrs <- year_choices(data())
      current <- isolate(input$year)
      updateSelectInput(
        session, "year", choices = yrs,
        selected = if (isTruthy(current) && current %in% yrs) current else
          if (length(yrs)) max(yrs) else character(0)
      )
    })

    output$kpis <- renderUI({
      d <- data()
      need_rows(d)
      ma  <- d |> filter(mutual_aid == "YES")
      non <- d |> filter(mutual_aid == "NO")
      med <- function(x) median(x$total_event_duration[x$total_event_duration >= 0], na.rm = TRUE)

      kpi_row(
        kpi_box("Mutual-Aid Calls", fmt_int(nrow(ma)), sub = period(), icon_name = "handshake"),
        kpi_box("Share of All Calls", sprintf("%.1f%%", 100 * nrow(ma) / nrow(d)),
                sub = paste(fmt_int(nrow(d)), "calls in view"), icon_name = "chart-bar"),
        kpi_box("Median Duration (Mutual-Aid)", fmt_min(med(ma)), icon_name = "clock"),
        kpi_box("Median Duration (Non-MA)", fmt_min(med(non)), icon_name = "clock")
      )
    })

    output$calendar <- renderPlotly({
      req(input$year)
      yr <- as.integer(input$year)

      counts <- data() |>
        filter(mutual_aid == "YES", lubridate::year(date) == yr) |>
        count(day)

      # Full-year grid, so every month shows all of its days
      plot_d <- tibble(day = seq(lubridate::ymd(paste0(yr, "-01-01")),
                                 lubridate::ymd(paste0(yr, "-12-31")), by = "day")) |>
        left_join(counts, by = "day") |>
        mutate(
          n       = tidyr::replace_na(n, 0),
          weekday = lubridate::wday(day, week_start = 1),
          first   = lubridate::wday(lubridate::floor_date(day, "month"), week_start = 1),
          week    = ceiling((lubridate::mday(day) + first - 1) / 7),
          month   = factor(month.abb[lubridate::month(day)], levels = month.abb),
          hover   = paste0(format(day, "%a %b %d, %Y"), ": ", n,
                           " mutual-aid call", if_else(n == 1, "", "s"))
        )

      p <- ggplot(plot_d, aes(weekday, week, fill = n, text = hover)) +
        geom_tile(colour = "white", linewidth = 0.5) +
        facet_wrap(~month, ncol = 4) +
        scale_x_continuous(breaks = 1:7, labels = c("M", "T", "W", "T", "F", "S", "S")) +
        scale_y_reverse(breaks = 1:6) +
        scale_fill_gradient(low = "#EEF2F4", high = EMS_COLORS[2], limits = c(0, max(1, max(plot_d$n)))) +
        labs(title = paste("Mutual-Aid Calls Taken in", yr), x = NULL, y = NULL, fill = "Calls") +
        theme_ems(base_size = 11) +
        theme(panel.grid = element_blank())
      ems_plotly(p)
    })

    output$weekday <- renderPlotly({
      var <- "None"
      
      d <- data() |> filter(mutual_aid == "YES")
      need_rows(d, "No mutual-aid calls for the current filters.")

      d <- d |> mutate(wd = factor(WD_LABELS[lubridate::wday(date, week_start = 1)], levels = WD_LABELS))

      if (var == "None") {
        plot_d <- d |> count(wd, .drop = FALSE) |>
          mutate(hover = paste0(wd, ": ", n, " calls"))
        p <- ggplot(plot_d, aes(wd, n, text = hover)) +
          geom_col(fill = EMS_COLORS[1], width = 0.7)
      } else {
        plot_d <- d |>
          mutate(group = lump_top(.data[[var]], n = 12)) |>
          count(wd, group, .drop = FALSE) |>
          mutate(hover = paste0(wd, "<br>", pretty_label(input$var), ": ", group, "<br>Calls: ", n))
        p <- ggplot(plot_d, aes(wd, n, fill = group, text = hover)) +
          geom_col(width = 0.7) +
          scale_fill_ems(levels(plot_d$group)) +
          labs(fill = pretty_label(input$var))
      }

      p <- p +
        labs(title = paste("Mutual-Aid Calls by Day of Week,", period()),
             x = NULL, y = "Number of Calls") +
        theme_ems()
      ems_plotly(p)
    })
    
    output$heatmap <- renderPlotly({
      d <- data() |> 
        filter(!is.na(date), mutual_aid == "YES")
      need_rows(d)
      
      counts <- d |>
        mutate(wd = factor(WD_LABELS[lubridate::wday(date, week_start = 1)], levels = WD_LABELS),
               hr = lubridate::hour(date)) |>
        count(wd, hr)
      
      plot_d <- tidyr::expand_grid(wd = factor(WD_LABELS, levels = WD_LABELS), hr = 0:23) |>
        left_join(counts, by = c("wd", "hr")) |>
        mutate(n = tidyr::replace_na(n, 0),
               hover = paste0(wd, " ", sprintf("%02d:00", hr), "<br>", n, " calls"))
      
      p <- ggplot(plot_d, aes(hr, wd, fill = n, text = hover)) +
        geom_tile(colour = "white", linewidth = 0.4) +
        scale_fill_gradient(low = "#EAF2F4", high = EMS_COLORS[1]) +
        scale_x_continuous(breaks = seq(0, 23, 3), expand = c(0, 0)) +
        scale_y_discrete(limits = rev) +
        labs(x = "Hour of day", y = NULL, fill = "Calls") +
        theme_ems() +
        theme(panel.grid = element_blank())
      ems_plotly(p)
    })

    duration_data <- reactive({
      req(input$max_min)
      data() |>
        filter(!is.na(total_event_duration),
               between(total_event_duration, 0, input$max_min),
               mutual_aid %in% c("YES", "NO")) |>
        mutate(type = factor(if_else(mutual_aid == "YES", "Mutual Aid", "Non-Mutual Aid"),
                             levels = c("Mutual Aid", "Non-Mutual Aid")))
    })

    output$density <- renderPlotly({
      d <- duration_data()
      validate(need(sum(d$type == "Mutual Aid") >= 2 && sum(d$type == "Non-Mutual Aid") >= 2,
                    "Need at least two calls of each kind to compare distributions."))

      p <- ggplot(d, aes(total_event_duration, fill = type, colour = type)) +
        geom_density(alpha = 0.35, linewidth = 0.9) +
        scale_fill_manual(values = c("Mutual Aid" = EMS_COLORS[2], "Non-Mutual Aid" = EMS_COLORS[1])) +
        scale_colour_manual(values = c("Mutual Aid" = EMS_COLORS[2], "Non-Mutual Aid" = EMS_COLORS[1])) +
        labs(title = "Distribution of Total Event Duration",
             x = "Total Event Duration (minutes)", y = "Density",
             fill = NULL, colour = NULL) +
        theme_ems()
      ems_plotly(p, tooltip = c("x", "fill"))
    })

    output$duration_table <- renderTable({
      d <- duration_data()
      req(nrow(d) > 0)
      d |>
        group_by(Type = type) |>
        summarise(Calls = n(),
                  Median = median(total_event_duration),
                  `90th pct` = quantile(total_event_duration, 0.9, names = FALSE),
                  .groups = "drop") |>
        mutate(Type = as.character(Type), Calls = fmt_int(Calls))
    }, digits = 0, striped = TRUE, width = "100%")
  })
}
