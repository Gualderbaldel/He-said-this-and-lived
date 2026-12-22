# R/helpers.R -------------------------------------------------------------------
# Shared look-and-feel and small utilities used by every tab.

EMS_COLORS <- c(
  "#00538F", # Navy blue
  "#C44E52", # Muted red
  "#2A7F9E", # Teal blue
  "#8F2D3F", # Deep burgundy
  "#E3A018", # Gold
  "#5B4B8A", # Muted purple
  "#6FA8C5", # Light blue
  "#8AB17D", # Sage
  "#B76E79", # Dusty rose
  "#6D597A", # Slate purple
  "#E07A2D", # Burnt orange
  "#264653"  # Dark blue-gray
)
EMS_OTHER  <- "#9AA5B1"
WD_LABELS  <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

# ggplot theme -----------------------------------------------------------------
theme_ems <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.title.position = "plot",
      axis.title = ggplot2::element_text(colour = "#5C6B7A", size = base_size - 1),
      axis.text  = ggplot2::element_text(colour = "#3E4C59"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E4E7EB"),
      strip.text = ggplot2::element_text(face = "bold", colour = "#1F2933"),
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 2),
      legend.text  = ggplot2::element_text(size = base_size - 3)
    )
}

# Keep the biggest `n` categories, pool the rest into "Other", label NAs.
# Stops charts with 40 legend entries and recycled colours.
lump_top <- function(x, n = 10, other = "Other", missing = "Unknown") {
  x <- as.character(x)
  x[is.na(x) | !nzchar(x)] <- missing
  if (length(x) == 0) return(factor(character()))
  tab  <- sort(table(x), decreasing = TRUE)
  keep <- names(tab)[seq_len(min(n, length(tab)))]
  x    <- ifelse(x %in% keep, x, other)
  lv   <- c(keep, if (other %in% x && !other %in% keep) other)
  factor(x, levels = lv)
}

# Fill scale matching a lumped factor's levels; "Other"/"Unknown" are grey
scale_fill_ems <- function(levels) {
  cols <- rep_len(EMS_COLORS, length(levels))
  names(cols) <- levels
  cols[levels %in% c("Other", "Unknown")] <- EMS_OTHER
  ggplot2::scale_fill_manual(values = cols, drop = FALSE)
}

ems_plotly <- function(p, tooltip = "text") {
  plotly::ggplotly(p, tooltip = tooltip) |>
    plotly::layout(
      legend = list(font = list(size = 10), itemsizing = "constant"),
      margin = list(t = 50)
    ) |>
    plotly::config(displaylogo = FALSE,
                   modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# Show a friendly message in place of an empty chart
need_rows <- function(d, msg = "No calls match the current filters.") {
  shiny::validate(shiny::need(nrow(d) > 0, msg))
}

# Number formatting ------------------------------------------------------------
fmt_int <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
fmt_min <- function(x) ifelse(is.na(x), "\u2014", paste0(round(x), " min"))

# KPI cards ----------------------------------------------------------------------
kpi_box <- function(title, value, sub = NULL, icon_name = "chart-bar") {
  bslib::value_box(
    title = title,
    value = value,
    showcase = shiny::icon(icon_name),
    class = "kpi",
    if (!is.null(sub)) shiny::p(class = "kpi-sub", sub)
  )
}

kpi_row <- function(...) {
  bslib::layout_column_wrap(width = "190px", fill = FALSE, ...)
}

q90 <- function(x) quantile(x, 0.9, na.rm = TRUE, names = FALSE)

load_e911_lookup <- function() {
  if (!file.exists(GEOCODE_LOOKUP)) {
    stop("E911 lookup not found at ", GEOCODE_LOOKUP,
         ". Run the lookup build script (scripts/e911_lookup.R) first.")
  }
  
  lookup <- readRDS(GEOCODE_LOOKUP)
  lookup$address_key <- sub(",\\s*VT$", "", lookup$address_key)   # old lookups carry a ", VT" suffix
  
  dplyr::distinct(lookup, address_key, .keep_all = TRUE)
}
