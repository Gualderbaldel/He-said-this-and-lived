# R/mod_overview.R --------------------------------------------------------------------
# data    = filtered_data (call type + time filter)
# by_type = call-type filter only (used for the "last 7 days" chart)

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("kpis")),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Calls per Day \u2014 Last 7 Days"),
           card_body(plotlyOutput(ns("last7"), height = "320px"))),
      card(card_header("Call Volume by Weekday and Hour"),
           card_body(plotlyOutput(ns("heatmap"), height = "320px")))
    ),
    card(card_header("Monthly Call Volume"),
         card_body(plotlyOutput(ns("monthly"), height = "320px")))
  )
}

mod_overview_server <- function(id, data, by_type) {
  moduleServer(id, function(input, output, session) {

    output$kpis <- renderUI({
      d <- data()
      need_rows(d)

      days   <- as.numeric(diff(range(d$day, na.rm = TRUE))) + 1
      daily  <- count(d, day)
      busy   <- daily[which.max(daily$n), ]
      dur    <- d$total_event_duration[!is.na(d$total_event_duration) & d$total_event_duration >= 0]
      ma_pct <- mean(d$mutual_aid == "YES", na.rm = TRUE)

      kpi_row(
        kpi_box("Total Calls", fmt_int(nrow(d)),
                sub = paste(fmt_int(days), "days in range"), icon_name = "phone"),
        kpi_box("Avg Calls / Day", sprintf("%.1f", nrow(d) / days),
                sub = "across all calendar days", icon_name = "chart-bar"),
        kpi_box("Busiest Day", paste(busy$n, "calls"),
                sub = format(busy$day, "%b %d, %Y"), icon_name = "calendar"),
        kpi_box("Median Event Time", fmt_min(median(dur)),
                sub = "dispatch to back in service", icon_name = "clock"),
        kpi_box("90th Pct Event Time", fmt_min(quantile(dur, 0.9, names = FALSE)),
                sub = "9 in 10 calls finish within", icon_name = "hourglass-half")
      )
    })

    output$last7 <- renderPlotly({
      d <- by_type()
      need_rows(d)

      latest <- max(d$day, na.rm = TRUE)
      plot_d <- d |>
        filter(day >= latest - 6) |>
        count(day) |>
        tidyr::complete(day = seq(latest - 6, latest, by = "day"), fill = list(n = 0)) |>
        mutate(hover = paste0(format(day, "%a %b %d"), ": ", n, " calls"))

      p <- ggplot(plot_d, aes(day, n, text = hover)) +
        geom_col(fill = EMS_COLORS[1], width = 0.75) +
        scale_x_date(date_labels = "%a\n%b %d", date_breaks = "1 day") +
        labs(x = NULL, y = "Number of Calls") +
        theme_ems()
      ems_plotly(p)
    })

    output$heatmap <- renderPlotly({
      d <- data() |> filter(!is.na(date))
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

    output$monthly <- renderPlotly({
      d <- data() |> filter(!is.na(day))
      need_rows(d)

      plot_d <- d |>
        mutate(month = lubridate::floor_date(day, "month")) |>
        count(month) |>
        tidyr::complete(month = seq(min(month), max(month), by = "month"), fill = list(n = 0)) |>
        mutate(avg3 = as.numeric(stats::filter(n, rep(1 / 3, 3), sides = 1)),
               hover = paste0(format(month, "%B %Y"), ": ", n, " calls"))

      p <- ggplot(plot_d, aes(month, n, text = hover)) +
        geom_col(fill = EMS_COLORS[1], alpha = 0.85, width = 25) +
        geom_line(aes(y = avg3, group = 1), colour = EMS_COLORS[2], linewidth = 1, na.rm = TRUE) +
        scale_x_date(date_labels = "%b %Y") +
        labs(x = NULL, y = "Number of Calls",
             caption = "Orange line: 3-month moving average") +
        theme_ems()
      ems_plotly(p)
    })
  })
}
