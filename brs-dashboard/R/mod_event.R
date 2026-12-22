# R/mod_event.R -----------------------------------------------------------------------

mod_event_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      card_header("Time Interval Summary"),
      card_body(
        tableOutput(ns("intervals")),
        layout_columns(
          col_widths = c(5, 3, 4),
          selectInput(ns("target_int"), "Target interval", choices = INTERVAL_COLS,
                      selected = "Total event duration", width = "100%"),
          numericInput(ns("target_min"), "Target (minutes)", value = 80, min = 0, step = 1),
          uiOutput(ns("target_result"))
        ),
        p(class = "text-muted small mb-0",
          "Intervals come from the NEMSIS time stamps. Missing or out-of-order time stamps are ",
          "left out, so \"Calls\" can differ between rows.")
      )
    ),
    card(
      card_header("Visualization Settings"),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          selectInput(ns("var"), "Fill by:", choices = FILL_CHOICES_EVENT,
                      selected = FILL_CHOICES_EVENT[1],
                      selectize = FALSE, size = 6, width = "100%"),
          sliderInput(ns("minutes"), "Maximum duration shown (minutes)",
                      min = 0, max = 800, value = 300, step = 10)
        )
      )
    ),
    card(card_header("Overall Event Duration"),
         card_body(plotlyOutput(ns("total"), height = "400px"))),
    card(card_header("Overall Event Duration"),
         card_body(plotlyOutput(ns("scene"), height = "400px"))),
    card(card_header("Event Duration by Event Type"),
         card_body(plotlyOutput(ns("dispatch"), height = "400px"))),
    card(card_header("Event Duration by Readiness"),
         card_body(plotlyOutput(ns("ready"), height = "400px")))
  )
}

mod_event_server <- function(id, data, period) {
  moduleServer(id, function(input, output, session) {
    
    interval_stats <- reactive({
      d <- data()
      need_rows(d)
      
      rows <- lapply(setdiff(names(INTERVAL_COLS), "Dispatch to destination")
                     , function(nm) {
        x <- d[[INTERVAL_COLS[[nm]]]]
        x <- x[!is.na(x) & x <= 1000 & x >= 0]
        if (!length(x)) return(NULL)
        tibble(Interval = nm, Calls = length(x),
               Mean = mean(x), Median = median(x), `90th percentile` = q90(x))
      })
      out <- bind_rows(rows)
      validate(need(nrow(out) > 0,
                    "No interval time stamps found. The eTimes columns (en route, on scene, ...) may be missing from this file."))
      out
    })
    
    output$intervals <- renderTable({
      interval_stats() |> mutate(Calls = fmt_int(Calls))
    }, striped = TRUE, width = "100%", digits = 1)
    
    output$target_result <- renderUI({
      req(input$target_int, input$target_min)
      
      x <- data()[[input$target_int]]
      x <- x[!is.na(x)]
      
      validate(need(length(x) > 0, "No data for this interval."))
      
      div(
        div(class = "field-label", "Within target"),
        div(
          style = "font-size: 1.6rem; font-weight: 700;",
          sprintf("%.1f%%", 100 * mean(x <= input$target_min))
        ),
        div(
          class = "text-muted small",
          paste0(fmt_int(length(x)), " calls, at or under ", input$target_min, " min")
        )
      )
    })

    safe_utf8 <- function(x) {
      x <- as.character(x)
      
      iconv(
        x,
        from = "",
        to = "UTF-8",
        sub = ""
      )
    }
    
    duration_plot <- function(col, title) {
      req(input$var, input$minutes)
      
      d <- data() |>
        filter(
          !is.na(.data[[col]]),
          between(.data[[col]], 0, input$minutes)
        )
      
      need_rows(d, "No calls in this duration range.")
      
      d <- d |>
        mutate(bin = floor(.data[[col]] / 5))
      
      if (input$var == "None") {
        
        d <- d |>
          group_by(bin) |>
          summarise(
            calls = n(),
            incidents = paste(
              head(`Dispatch Assigned Incident Number (eResponse.03)`, 5),
              collapse = ", "
            ),
            .groups = "drop"
          ) |>
          mutate(
            hover = paste0(
              "Duration: ", bin * 5, "-", bin * 5 + 5, " minutes",
              "<br>Number of Calls: ", calls,
              "<br>Incidents: ", incidents,
              if_else(calls > 5, paste0(" +", calls - 5, " more"), "")
            )
          )
        
        d$hover <- safe_utf8(d$hover)
        
        p <- ggplot(d, aes(
          x = bin * 5 + 2.5,
          y = calls,
          text = hover
        )) +
          geom_col(fill = EMS_COLORS[1], width = 5)
        
      } else {
        
        d <- d |>
          mutate(
            group = lump_top(.data[[input$var]], n = 12)
          )
        
        # Clean factor levels and generated group labels
        levels(d$group) <- safe_utf8(levels(d$group))
        
        d <- d |>
          group_by(bin, group) |>
          summarise(
            calls = n(),
            incidents = paste(
              head(`Dispatch Assigned Incident Number (eResponse.03)`, 5),
              collapse = ", "
            ),
            .groups = "drop"
          ) |>
          mutate(
            hover = paste0(
              pretty_label(input$var), ": ", group,
              "<br>Duration: ", bin * 5, "-", bin * 5 + 5, " minutes",
              "<br>Number of Calls: ", calls,
              "<br>Incidents: ", incidents,
              if_else(calls > 5, paste0(" +", calls - 5, " more"), "")
            )
          )
        
        d$hover <- safe_utf8(d$hover)
        
        p <- ggplot(d, aes(
          x = bin * 5 + 2.5,
          y = calls,
          fill = group,
          text = hover
        )) +
          geom_col(width = 5) +
          scale_fill_ems(levels(d$group)) +
          labs(fill = safe_utf8(pretty_label(input$var)))
      }
      
      plot_title <- safe_utf8(
        paste0(title, ", ", period())
      )
      
      p <- p +
        scale_x_continuous(limits = c(0, input$minutes)) +
        labs(
          title = plot_title,
          x = "Duration (mins)",
          y = "Number of Calls"
        ) +
        theme_ems()
      
      ems_plotly(p)
    }

    output$total <- renderPlotly(duration_plot("total_event_duration", "Entire Event Duration"))
    output$scene <- renderPlotly(duration_plot("to_scene", "dispatch to scene"))
    output$dispatch <- renderPlotly(duration_plot("patient_destination", "Event Duration (patient to Destination)"))
    output$ready <- renderPlotly(duration_plot("ready", "Unit Readiness Duration"))
    
    
  })
}
