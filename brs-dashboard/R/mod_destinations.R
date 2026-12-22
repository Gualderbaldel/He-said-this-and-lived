# R/mod_destinations.R ------------------------------------------------------------------
# The address chart and the city chart share one plotting function.

dest_plot <- function(d, dest_col, fill_var, position, n_top, entity, period) {
  d <- d |>
    filter(!is.na(.data[[dest_col]]), nzchar(.data[[dest_col]]))
  
  need_rows(d, "No destination data for the current filters.")
  
  top <- d |>
    count(dest = .data[[dest_col]], sort = TRUE, name = "total") |>
    slice_head(n = n_top)
  
  plot_d <- d |>
    mutate(dest = .data[[dest_col]]) |>
    filter(dest %in% top$dest)
  
  if (fill_var == "None") {
    
    plot_d <- plot_d |>
      count(dest, name = "calls") |>
      mutate(
        dest = factor(dest, levels = rev(top$dest)),
        hover = paste0(dest, "<br>Calls: ", calls)
      )
    
    p <- ggplot(plot_d, aes(dest, calls, text = hover)) +
      geom_col(fill = EMS_COLORS[1], position = position)
    
  } else {
    
    plot_d <- plot_d |>
      mutate(group = lump_top(.data[[fill_var]], n = 12)) |>
      count(dest, group, name = "calls") |>
      mutate(
        dest = factor(dest, levels = rev(top$dest)),
        hover = paste0(
          dest, "<br>",
          pretty_label(fill_var), ": ", group,
          "<br>Calls: ", calls
        )
      )
    
    p <- ggplot(plot_d, aes(dest, calls, fill = group, text = hover)) +
      geom_col(position = position) +
      scale_fill_ems(levels(plot_d$group)) +
      labs(fill = pretty_label(fill_var))
  }
  
  p <- p +
    coord_flip() +
    scale_x_discrete(labels = function(x) stringr::str_trunc(x, 38)) +
    labs(
      title = paste0("Top ", n_top, " ", entity,
                     " by ", if (fill_var == "None") "call volume" else pretty_label(fill_var),
                     ", ", period),
      x = NULL,
      y = if (position == "stack") "Number of Calls" else "Proportion of Calls"
    ) +
    theme_ems()
  
  ems_plotly(p)
}
mod_destinations_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      card_header("Visualization Settings"),
      card_body(
        layout_columns(
          col_widths = c(6, 3, 3),
          selectInput(ns("var"), "Fill by:", choices = FILL_CHOICES_DEST,
                      selected = FILL_CHOICES_DEST[1],
                      selectize = FALSE, size = 6, width = "100%"),
          radioButtons(ns("bars"), "Bar Settings",
                       choices = c("Stack" = "stack", "Proportion" = "fill"),
                       selected = "stack"),
          sliderInput(ns("top_n"), "Destinations shown", min = 5, max = 20, value = 10, step = 1)
        )
      )
    ),
    card(card_header("Destination Address"),
         card_body(plotlyOutput(ns("address"), height = "520px"))),
    card(
      card_header("Statistical Tests"),
      card_body(
        layout_columns(
          width = c(8,4),
        navset_tab(
          id = ns("type"),
          nav_panel(
            "Overlaps",
            value = "isBeforeOverlap",
            p(
              "Is a call's transport destination associated with the next call being sent to a ",
              "different unit within ", OVERLAP_MINUTES,
              " minutes of this unit going back in service?"
            )
          ),
          nav_panel(
            "Turnovers",
            value = "isBeforeTurnover",
            p(
              "Is a call's transport destination associated with whether the call occurred before ",
              "a turnover?"
            )
          )
        ),
        card_body(sliderInput(ns("top_n"), "Destinations to compare (the rest are pooled)",
                              min = 3, max = 30, value = 10, step = 1))
      ))
    ),
    uiOutput(ns("summary")),
    card(card_header("Destinations driving the result"),
         card_body(tableOutput(ns("drivers"))))
  )
}

mod_destinations_server <- function(id, data, period) {
  moduleServer(id, function(input, output, session) {

    output$address <- renderPlotly({
      req(input$var, input$bars, input$top_n)
      dest_plot(data(), "Disposition Destination Full Address",
                input$var, input$bars, input$top_n, "Destination Addresses", period())
    })
    
    test <- reactive({
      req(input$top_n)
      req(input$type)
      
      d <- data() |>
        mutate(dest = `Disposition Destination Full Address`) |>
        filter(!is.na(.data[[input$type]]), !is.na(dest), nzchar(dest))
      validate(need(nrow(d) > 0, "No calls with both a destination and an overlap result."))
      
      top <- d |> count(dest, sort = TRUE) |> slice_head(n = input$top_n) |> pull(dest)
      d <- d |> mutate(dest = if_else(dest %in% top, dest, "Other (pooled)"))
      
      tbl <- table(group = d[[input$type]], Destination = d$dest)
      
      all_dest <- colnames(tbl)
      
      tbl <- tbl[, colSums(tbl >= 5) == nrow(tbl), drop = FALSE]
      
      dropped_destinations <- setdiff(all_dest, colnames(tbl))
      
      validate(need(nrow(tbl) >= 2 && ncol(tbl) >= 2,
                    "Not enough categories for a chi-square test (need both calls from both groups, and 2+ destinations)."))
      
      ct <- suppressWarnings(chisq.test(tbl))
      
      v <- sqrt(
        unname(ct$statistic) /
          (sum(tbl) * (min(dim(tbl)) - 1))
      )
      
      list(tbl = tbl, ct = ct, v = v, n = sum(tbl), dropped = dropped_destinations)
    })
    
    output$summary <- renderUI({
      t <- test()
      p <- t$ct$p.value
      effect <- cut(t$v, c(-Inf, 0.1, 0.3, 0.5, Inf),
                    labels = c("negligible", "small", "medium", "large"))
      verdict <- if (p < 0.05) {
        if(input$type == "isBeforeOverlap"){"There is statistical evidence that destination and next-call overlap are associated."}
        else {"There is statistical evidence that destination and next-call turnover are associated."}
      } else {
        if(input$type == "isBeforeOverlap"){"No statistically significant association was found between destination and next-call overlap."}
        else {"No statistically significant association was found between destination and next-call turnover"}
      }
      
      tagList(
        kpi_row(
          kpi_box("p-value", if (p < 0.001) "< 0.001" else sprintf("%.3f", p),
                  icon_name = "chart-bar"),
          kpi_box("Calls Analysed", fmt_int(t$n), sub = paste(ncol(t$tbl), "destination groups"),
                  icon_name = "phone")
        ),
        card(card_body(p(class = "mb-0", strong("Result: "), verdict)))
      )
    })
    
    output$drivers <- renderTable({
      t <- test()
      tibble(
        Destination = colnames(t$tbl),
        Calls = as.integer(colSums(t$tbl)),
        `Followed by overlap` = as.integer(t$tbl["YES", ]),
        `% overlap` = round(100 * t$tbl["YES", ] / colSums(t$tbl), 1),
        `Std. residual` = round(t$ct$stdres["YES", ], 2)
      ) |>
        arrange(desc(`Std. residual`))
    }, striped = TRUE, width = "100%", digits = 1)
  })
}
